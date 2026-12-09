{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.IPCClientTest (tests) where

import Control.Concurrent (forkIO)
import Control.Exception (IOException, bracket, try)
import Control.Monad (void)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as Char8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Network.Socket (Family (AF_UNIX), ShutdownCmd (ShutdownSend), SocketType (Stream), close, defaultProtocol, shutdown, socketPair)
import Network.Socket.ByteString (sendAll)
import Seki.Run.IPCClient (Exchange (..), Response (..), consume)
import Seki.Run.IPCSchema (maxLineBytes)
import System.IO.Error (ioeGetErrorString)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

data Peer = CloseAfter | StayOpen

tests :: TestTree
tests =
  testGroup
    "IPC client replies"
    [ testCase "one-shot result is printed as received" $
        replies oneShot CloseAfter [line result] >>= (@?= (Right True, [Reply result]))
    , testCase "one-shot error reply is reported" $
        replies oneShot CloseAfter [line failure] >>= (@?= (Right True, [ErrorReply failure]))
    , testCase "one-shot stops at its first reply" $
        replies oneShot StayOpen [line result <> line failure] >>= (@?= (Right True, [Reply result]))
    , testCase "subscription passes results and errors through until EOF" $
        replies Subscription CloseAfter [line result <> line failure <> line result]
          >>= (@?= (Right True, [Reply result, ErrorReply failure, Reply result]))
    , testCase "subscription EOF before any reply reports nothing received" $
        replies Subscription CloseAfter [] >>= (@?= (Right False, []))
    , testCase "subscription EOF drops an unterminated trailing line" $
        replies Subscription CloseAfter [line result <> result] >>= (@?= (Right True, [Reply result]))
    , testCase "one-shot EOF before a reply is an error" $ do
        replies oneShot CloseAfter [] >>= failsWith "disconnected before reply" []
        replies oneShot CloseAfter [result] >>= failsWith "disconnected before reply" []
    , testCase "one-shot with no reply before its deadline is an error" $ do
        replies (OneShot 200000) StayOpen [] >>= failsWith "no IPC reply within" []
        replies (OneShot 200000) StayOpen [result] >>= failsWith "no IPC reply within" []
    , testCase "a reply fragmented across many reads is reassembled" $ do
        let long = sized 20000
        replies oneShot CloseAfter (chunksOf 1000 (line long)) >>= (@?= (Right True, [Reply long]))
    , testCase "a reply of exactly the line limit is accepted" $ do
        let limit = sized maxLineBytes
        BS.length limit @?= maxLineBytes
        replies oneShot CloseAfter [line limit] >>= (@?= (Right True, [Reply limit]))
    , testCase "a terminated reply over the line limit is rejected" $
        replies oneShot CloseAfter [line (sized (maxLineBytes + 1))] >>= failsWith "oversized IPC response" []
    , testCase "an unterminated reply over the line limit is rejected without waiting for EOF" $
        replies Subscription StayOpen [sized (maxLineBytes + 1)] >>= failsWith "oversized IPC response" []
    , testCase "malformed envelopes are rejected before printing" $ do
        let malformed message body = replies oneShot CloseAfter [line body] >>= failsWith message []
        malformed "invalid IPC response:" "{\"version\":1,"
        malformed "IPC response must be an object" "[]"
        malformed "invalid IPC response version or request ID" "{\"version\":2,\"id\":\"sekictl\",\"result\":{}}"
        malformed "invalid IPC response version or request ID" "{\"id\":\"sekictl\",\"result\":{}}"
        malformed "invalid IPC response version or request ID" "{\"version\":1,\"id\":\"other\",\"result\":{}}"
        malformed "missing IPC response result" "{\"version\":1,\"id\":\"sekictl\"}"
        malformed "missing IPC response result" "{\"version\":1,\"id\":\"sekictl\",\"result\":[]}"
    , testCase "a malformed subscription reply ends the connection" $
        replies Subscription StayOpen [line result <> line "[]"] >>= failsWith "IPC response must be an object" [Reply result]
    ]

oneShot :: Exchange
oneShot = OneShot 2000000

result, failure :: BS.ByteString
result = "{\"version\":1,\"id\":\"sekictl\",\"result\":{\"focused\":\"\\u754c\"}}"
failure = "{\"version\":1,\"id\":\"sekictl\",\"error\":{\"code\":\"invalid_request\"}}"

line :: BS.ByteString -> BS.ByteString
line = (<> "\n")

-- | A valid result reply exactly @n@ bytes long, without its newline.
sized :: Int -> BS.ByteString
sized n = prefix <> Char8.replicate (n - BS.length prefix - BS.length suffix) 'x' <> suffix
 where
  prefix = "{\"version\":1,\"id\":\"sekictl\",\"result\":{\"pad\":\""
  suffix = "\"}}"

chunksOf :: Int -> BS.ByteString -> [BS.ByteString]
chunksOf n bytes
  | BS.null bytes = []
  | otherwise = BS.take n bytes : chunksOf n (BS.drop n bytes)

{- | Run 'consume' against a stub server that writes each chunk in its own
send, then either half-closes or keeps the socket open.
-}
replies :: Exchange -> Peer -> [BS.ByteString] -> IO (Either String Bool, [Response])
replies exchange peerEnd chunks =
  bracket (socketPair AF_UNIX Stream defaultProtocol) (\(a, b) -> close a >> close b) $ \(client, server) -> do
    void . forkIO $ do
      mapM_ (sendAll server) chunks
      case peerEnd of
        CloseAfter -> shutdown server ShutdownSend
        StayOpen -> pure ()
    seen <- newIORef []
    outcome <- timeout 5000000 (try @IOException (consume client exchange (\r -> modifyIORef' seen (r :))))
    emitted <- reverse <$> readIORef seen
    case outcome of
      Nothing -> assertFailure "consume did not return within 5s"
      Just ended -> pure (either (Left . ioeGetErrorString) Right ended, emitted)

-- | The connection failed with @expected@ after printing exactly @printed@.
failsWith :: String -> [Response] -> (Either String Bool, [Response]) -> Assertion
failsWith expected printed (ended, emitted) = do
  case ended of
    Left message -> assertBool ("expected " <> show expected <> " in " <> show message) (expected `isInfixOf` message)
    Right received -> assertFailure ("expected failure " <> show expected <> ", got " <> show received)
  emitted @?= printed
