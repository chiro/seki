{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.IPCClient (
  runClient,
  Response (..),
  Exchange (..),
  consume,
  initialReconnectDelayMicroseconds,
  maxReconnectDelayMicroseconds,
  replyTimeoutMicroseconds,
  nextReconnectDelay,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Control.Monad (unless, when)
import Data.Aeson (Value (..), eitherDecodeStrict', toJSON)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as Char8
import GHC.Clock (getMonotonicTimeNSec)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Seki.Run.IPC (ipcPath)
import Seki.Run.IPCSchema (Operation (Subscribe), Request (..), cliUsage, encodeLine, maxLineBytes, parseCLI)
import Seki.Wire.Transport (unixSocketAddress)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import System.Timeout (timeout)

initialReconnectDelayMicroseconds :: Int
initialReconnectDelayMicroseconds = 50 * 1000

maxReconnectDelayMicroseconds :: Int
maxReconnectDelayMicroseconds = 1000 * 1000

{- | Longer than the server's own 5 s waits, so its @unavailable@ reply
normally arrives first.
-}
replyTimeoutMicroseconds :: Int
replyTimeoutMicroseconds = 10 * 1000 * 1000

nextReconnectDelay :: Int -> Int
nextReconnectDelay delay =
  min maxReconnectDelayMicroseconds (max initialReconnectDelayMicroseconds delay * 2)

runClient :: [String] -> IO ()
runClient args = do
  hSetBuffering stdout LineBuffering
  when (args == ["--help"]) (putStrLn cliUsage >> exitSuccess)
  operation <- either (\message -> hPutStrLn stderr message >> exitWith (ExitFailure 64)) pure (parseCLI args)
  let subscription = operation == Subscribe
      exchange = if subscription then Subscription else OneShot replyTimeoutMicroseconds
  line <-
    either
      (\message -> hPutStrLn stderr message >> exitWith (ExitFailure 64))
      pure
      (encodeLine (toJSON (Request "sekictl" operation)))
  let attempt = do
        address <- ipcPath >>= unixSocketAddress
        bracket (socket AF_UNIX Stream defaultProtocol) close $ \client -> do
          connect client address
          sendAll client line
          consume client exchange $ \case
            Reply reply -> Char8.putStrLn reply
            ErrorReply reply -> Char8.hPutStrLn stderr reply >> unless subscription (exitWith (ExitFailure 1))
      run delay =
        try @IOException attempt >>= \case
          Right _ | not subscription -> pure ()
          outcome -> do
            let sleepDelay = case outcome of
                  Right True -> initialReconnectDelayMicroseconds
                  _ -> delay
            case outcome of
              Left e -> hPutStrLn stderr ("sekictl: " <> show e)
              Right _ -> hPutStrLn stderr "sekictl: subscription disconnected"
            if subscription
              then threadDelay sleepDelay >> run (nextReconnectDelay sleepDelay)
              else exitWith (ExitFailure 69)
  run initialReconnectDelayMicroseconds

-- | One reply line, kept byte for byte as the server sent it.
data Response = Reply BS.ByteString | ErrorReply BS.ByteString
  deriving (Eq, Show)

-- | What a connection reads after its request.
data Exchange
  = -- | The first reply, within this many microseconds, then return.
    OneShot Int
  | -- | Every reply until EOF.
    Subscription

{- | Pass each framed reply to the handler. A one-shot request returns after
its first reply; a subscription returns at EOF, reporting whether any reply
arrived. Malformed or oversized replies, and EOF or the deadline before a
one-shot reply, raise an 'IOException'.
-}
consume :: Socket -> Exchange -> (Response -> IO ()) -> IO Bool
consume client exchange emit = do
  receive <- case exchange of
    Subscription -> pure (recv client)
    OneShot micros -> do
      deadline <- (+ fromIntegral micros * 1000) <$> getMonotonicTimeNSec
      pure $ \size -> do
        now <- getMonotonicTimeNSec
        received <- if now >= deadline then pure Nothing else timeout (fromIntegral ((deadline - now) `div` 1000)) (recv client size)
        maybe (fail ("no IPC reply within " <> show (micros `div` 1000) <> " ms; command application is unknown")) pure received
  go receive False BS.empty
 where
  go receive received pending = case BS.elemIndex 10 pending of
    Just n -> do
      let (line, rest) = BS.splitAt n pending
      unless (n <= maxLineBytes) (fail "oversized IPC response")
      response <- case eitherDecodeStrict' line of
        Left message -> fail ("invalid IPC response: " <> message)
        Right (Object value)
          | KeyMap.lookup "version" value /= Just (Number 1) || KeyMap.lookup "id" value /= Just (String "sekictl") -> fail "invalid IPC response version or request ID"
          | KeyMap.member "error" value -> pure (ErrorReply line)
          | Just Object{} <- KeyMap.lookup "result" value -> pure (Reply line)
          | otherwise -> fail "missing IPC response result"
        Right _ -> fail "IPC response must be an object"
      emit response
      case exchange of
        OneShot _ -> pure True
        Subscription -> go receive True (BS.drop 1 rest)
    Nothing
      | BS.length pending > maxLineBytes -> fail "oversized IPC response"
      | otherwise -> do
          chunk <- receive (min 4096 (maxLineBytes + 1 - BS.length pending))
          if BS.null chunk
            then case exchange of
              OneShot _ -> fail "disconnected before reply; command application is unknown"
              Subscription -> pure received
            else go receive received (pending <> chunk)
