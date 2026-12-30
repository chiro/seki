{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE TypeApplications #-}

module Seki.Wire.TransportTest (tests, fdLeakTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, SomeException, bracket, onException, try)
import Control.Monad (replicateM, void)
import Data.ByteString qualified as ByteString
import Data.Either (isLeft)
import Data.Maybe (isNothing)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr)
import Foreign.Storable (sizeOf)
import Network.Socket (
  Family (AF_UNIX),
  SockAddr (SockAddrUnix),
  Socket,
  SocketType (Datagram, Stream),
  accept,
  bind,
  close,
  defaultProtocol,
  listen,
  socket,
  socketPair,
  withFdSocket,
 )
import Network.Socket.ByteString (recv)
import Seki.TestSupport (ProcessLock, assertNoFdLeak, orderedTestGroup, withProcessExclusive, withSocketTempDirectory)
import Seki.Wire.Transport (
  AncillaryError (..),
  ConnectionDiscoveryError (..),
  ConnectionTarget (..),
  OwnedFdError (..),
  ReceivedChunk (..),
  Transport,
  TransportError (..),
  adoptFd,
  closeOwnedFd,
  closeTransport,
  discoverConnectionTarget,
  maxDescriptorsPerMessage,
  maxUnixSocketPathBytes,
  openTransport,
  receiveChunk,
  releaseOwnedFd,
  resolveConnectionTarget,
  sendMessage,
  withOwnedFd,
 )
import Seki.Wire.Transport.Syscall (RawReceiveError (..), RawReceiveResult (..), receiveRaw, sendRaw)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Mem (performGC)
import System.Posix.IO (FdOption (CloseOnExec, NonBlockingRead), closeFd, createPipe, dup, queryFdOption, setFdOption)
import System.Posix.IO.ByteString (fdRead, fdWrite)
import System.Posix.Types (Fd (..))
import System.Process (readProcess, spawnProcess, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Test.Tasty (DependencyType (AllFinish), TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

tests :: IO ProcessLock -> TestTree
tests lock =
  testGroup
    "Wayland Unix transport"
    [ testCase "inherited socket takes precedence" testInheritedSocket
    , testCase "rejects malformed inherited sockets" testMalformedInheritedSocket
    , testCase "a child spawned after discovery does not inherit WAYLAND_SOCKET" (withProcessExclusive lock testInheritedSocketConsumed)
    , testCase "uses the default display name" testDefaultDisplay
    , testCase "resolves a named display beneath the runtime directory" testNamedDisplay
    , testCase "uses an absolute display without a runtime directory" testAbsoluteDisplay
    , testCase "rejects missing or relative runtime directories" testInvalidRuntimeDirectory
    , testCase "rejects empty and overlong display paths" testInvalidDisplay
    , testCase "counts an undecodable path byte as one byte" testUndecodableDisplay
    , testCase "borrows and releases descriptor ownership once" testReleaseOwnedFd
    , testCase "closes descriptor ownership idempotently" testCloseOwnedFd
    , testCase "opens inherited Unix stream sockets" testOpenInheritedSocket
    , testCase "rejects invalid inherited descriptors without mutating flags or closing them" testRejectInvalidInheritedSocket
    , testCase "connects to Unix socket paths" testOpenSocketPath
    , testCase "connects to a non-ASCII socket path by its encoded bytes" testOpenNonAsciiSocketPath
    , testCase "a child spawned after connecting does not keep the connection open" (withProcessExclusive lock testSocketPathNotInherited)
    , testCase "sends and receives stream bytes" testByteTransfer
    ]

fdLeakTests :: TestTree
fdLeakTests =
  orderedTestGroup
    "Wayland Unix transport descriptor lifecycle"
    AllFinish
    [ testCase "transfers multiple descriptors in order with FD_CLOEXEC enforced" (assertNoFdLeak testDescriptorTransfer)
    , testCase "consumes descriptors rejected before sending" (assertNoFdLeak testRejectedDescriptorSend)
    , testCase "rejects sending more descriptors than maxDescriptorsPerMessage and closes them" (assertNoFdLeak testDescriptorLimitExceeded)
    , testCase "interrupts a blocked send and disposes attached descriptors" (assertNoFdLeak testBlockedSendInterruptible)
    , testCase "rejects receiving more descriptors than capacity (SEKI_RECV_TOO_MANY_FDS)" (assertNoFdLeak testReceiveTooManyFds)
    , testCase "rejects truncated ancillary control messages (SEKI_RECV_CONTROL_TRUNCATED)" (assertNoFdLeak testReceiveControlTruncated)
    , testCase "rejects unsupported ancillary control messages (SEKI_RECV_UNSUPPORTED_CONTROL)" (assertNoFdLeak testReceiveUnsupportedControl)
    ]

testInheritedSocket :: IO ()
testInheritedSocket =
  assertEqual
    "WAYLAND_SOCKET wins"
    (Right (InheritedSocket (Fd 12)))
    =<< resolveConnectionTarget (Just "12") (Just "ignored") Nothing

testInheritedSocketConsumed :: IO ()
testInheritedSocketConsumed =
  bracket (lookupEnv "WAYLAND_SOCKET") (maybe (unsetEnv "WAYLAND_SOCKET") (setEnv "WAYLAND_SOCKET")) $ \_ -> do
    setEnv "WAYLAND_SOCKET" "12"
    target <- discoverConnectionTarget
    assertEqual "discovery takes the inherited socket" (Right (InheritedSocket (Fd 12))) target
    childValue <- readProcess "/bin/sh" ["-c", "printf %s \"${WAYLAND_SOCKET-unset}\""] ""
    assertEqual "child environment" "unset" childValue

testMalformedInheritedSocket :: IO ()
testMalformedInheritedSocket = do
  assertEqual
    "empty"
    (Left WaylandSocketEmpty)
    =<< resolveConnectionTarget (Just "") Nothing Nothing
  assertEqual
    "negative"
    (Left (WaylandSocketNotDecimal "-1"))
    =<< resolveConnectionTarget (Just "-1") Nothing Nothing
  assertEqual
    "non-decimal"
    (Left (WaylandSocketNotDecimal "2x"))
    =<< resolveConnectionTarget (Just "2x") Nothing Nothing
  let tooLarge = toInteger (maxBound :: CInt) + 1
  assertEqual
    "outside CInt"
    (Left (WaylandSocketOutOfRange tooLarge))
    =<< resolveConnectionTarget (Just (show tooLarge)) Nothing Nothing

testDefaultDisplay :: IO ()
testDefaultDisplay =
  assertEqual
    "default"
    (Right (UnixSocketPath "/run/user/1000/wayland-0"))
    =<< resolveConnectionTarget Nothing Nothing (Just "/run/user/1000")

testNamedDisplay :: IO ()
testNamedDisplay =
  assertEqual
    "named display"
    (Right (UnixSocketPath "/run/user/1000/wayland-2"))
    =<< resolveConnectionTarget Nothing (Just "wayland-2") (Just "/run/user/1000")

testAbsoluteDisplay :: IO ()
testAbsoluteDisplay =
  assertEqual
    "absolute display"
    (Right (UnixSocketPath "/tmp/nested-river"))
    =<< resolveConnectionTarget Nothing (Just "/tmp/nested-river") Nothing

testInvalidRuntimeDirectory :: IO ()
testInvalidRuntimeDirectory = do
  assertEqual
    "missing"
    (Left XdgRuntimeDirMissing)
    =<< resolveConnectionTarget Nothing Nothing Nothing
  assertEqual
    "relative"
    (Left (XdgRuntimeDirNotAbsolute "run/user/1000"))
    =<< resolveConnectionTarget Nothing Nothing (Just "run/user/1000")

testInvalidDisplay :: IO ()
testInvalidDisplay = do
  assertEqual
    "empty display"
    (Left WaylandDisplayEmpty)
    =<< resolveConnectionTarget Nothing (Just "") (Just "/run/user/1000")
  let path = "/" <> replicate maxUnixSocketPathBytes 'a'
      pathBytes = length path
  assertEqual
    "overlong absolute path"
    (Left (UnixSocketPathTooLong pathBytes))
    =<< resolveConnectionTarget Nothing (Just path) Nothing

testUndecodableDisplay :: IO ()
testUndecodableDisplay = do
  -- GHC decodes the raw byte 0xFF, which is not UTF-8, to the Char U+DCFF.
  let path = "/" <> replicate (maxUnixSocketPathBytes - 1) '\xdcff'
  assertEqual
    "path that fits exactly"
    (Right (UnixSocketPath path))
    =<< resolveConnectionTarget Nothing (Just path) Nothing

testReleaseOwnedFd :: IO ()
testReleaseOwnedFd = withPipe $ \readDescriptor _ -> do
  ownedDescriptor <- dup readDescriptor
  owned <- adoptFd ownedDescriptor
  borrowed <- withOwnedFd owned pure
  assertEqual "borrowed descriptor" (Right ownedDescriptor) borrowed
  released <- releaseOwnedFd owned
  assertEqual "released descriptor" (Right ownedDescriptor) released
  releasedAgain <- releaseOwnedFd owned
  assertEqual "released only once" (Left OwnedFdAlreadyReleased) releasedAgain
  closed <- closeOwnedFd owned
  assertBool "released descriptor is not closed by the wrapper" (not closed)
  closeFd ownedDescriptor

testCloseOwnedFd :: IO ()
testCloseOwnedFd = withPipe $ \readDescriptor _ -> do
  ownedDescriptor <- dup readDescriptor
  owned <- adoptFd ownedDescriptor
  closed <- closeOwnedFd owned
  assertBool "first close owns the descriptor" closed
  closedAgain <- closeOwnedFd owned
  assertBool "second close is a no-op" (not closedAgain)
  borrowed <- withOwnedFd owned pure
  assertEqual "closed descriptor cannot be borrowed" (Left OwnedFdAlreadyReleased) borrowed
  readResult <- try @IOException (fdRead ownedDescriptor 1)
  assertBool "kernel descriptor is closed" (isLeft readResult)

testOpenInheritedSocket :: IO ()
testOpenInheritedSocket =
  withTransportPair $ \_ _ -> pure ()

testRejectInvalidInheritedSocket :: IO ()
testRejectInvalidInheritedSocket = do
  -- Non-socket FD (pipe): rejected without changing FD_CLOEXEC/O_NONBLOCK or closing it (including after GC).
  withPipe $ \readFd writeFd -> do
    setFdOption readFd CloseOnExec False
    setFdOption readFd NonBlockingRead False
    result <- openTransport (InheritedSocket readFd)
    assertEqual "pipe rejected as non-unix-stream" (Left TransportSocketIsNotUnixStream) (fmap (const ()) result)
    performGC
    threadDelay 10000
    assertEqual "pipe CloseOnExec unchanged" False =<< queryFdOption readFd CloseOnExec
    assertEqual "pipe NonBlockingRead unchanged" False =<< queryFdOption readFd NonBlockingRead
    void (fdWrite writeFd (ByteString.singleton 0x42))
    assertEqual "pipe remains open and readable" (ByteString.singleton 0x42) =<< fdRead readFd 1

  -- Connected AF_UNIX SOCK_DGRAM socket: rejected without mutating flags or attaching a Socket finalizer.
  bracket (socketPair AF_UNIX Datagram defaultProtocol) closeSocketPair $ \(firstDgram, _) ->
    bracket (duplicateSocket firstDgram) closeFd $ \dgramFd -> do
      setFdOption dgramFd CloseOnExec False
      setFdOption dgramFd NonBlockingRead False
      result <- openTransport (InheritedSocket dgramFd)
      assertEqual "dgram socket rejected" (Left TransportSocketIsNotUnixStream) (fmap (const ()) result)
      performGC
      threadDelay 10000
      assertEqual "dgram CloseOnExec unchanged" False =<< queryFdOption dgramFd CloseOnExec
      assertEqual "dgram NonBlockingRead unchanged" False =<< queryFdOption dgramFd NonBlockingRead

  -- Unconnected AF_UNIX SOCK_STREAM socket: rejected without mutating flags or attaching a Socket finalizer.
  bracket (socket AF_UNIX Stream defaultProtocol) close $ \unconnected ->
    bracket (duplicateSocket unconnected) closeFd $ \streamFd -> do
      setFdOption streamFd CloseOnExec False
      setFdOption streamFd NonBlockingRead False
      result <- openTransport (InheritedSocket streamFd)
      case result of
        Left (TransportOpenFailed _) -> pure ()
        other -> fail ("expected TransportOpenFailed for unconnected socket, got: " <> show (fmap (const ()) other))
      performGC
      threadDelay 10000
      assertEqual "unconnected stream CloseOnExec unchanged" False =<< queryFdOption streamFd CloseOnExec
      assertEqual "unconnected stream NonBlockingRead unchanged" False =<< queryFdOption streamFd NonBlockingRead

  -- Invalid FD: rejected cleanly without racing on reused FD numbers.
  invalidResult <- openTransport (InheritedSocket (Fd (-1)))
  case invalidResult of
    Left (TransportOpenFailed _) -> pure ()
    other -> fail ("expected TransportOpenFailed for invalid fd, got: " <> show (fmap (const ()) other))

testOpenSocketPath :: IO ()
testOpenSocketPath =
  withSocketTempDirectory "seki-transport" $ \temporaryDirectory ->
    bracket (socket AF_UNIX Stream defaultProtocol) close $ \listener -> do
      let socketPath = temporaryDirectory <> "/wayland-test"
      bind listener (SockAddrUnix socketPath)
      listen listener 1
      bracket
        (expectTransport =<< openTransport (UnixSocketPath socketPath))
        closeTransport
        (\_ -> bracket (accept listener) (close . fst) (const (pure ())))

testOpenNonAsciiSocketPath :: IO ()
testOpenNonAsciiSocketPath =
  withSocketTempDirectory "seki-transport" $ \temporaryDirectory ->
    bracket (socket AF_UNIX Stream defaultProtocol) close $ \listener -> do
      -- network writes one byte per Char, so this binds the UTF-8 bytes of "ü".
      bind listener (SockAddrUnix (temporaryDirectory <> "/wayland-\xc3\xbc"))
      listen listener 1
      bracket
        (expectTransport =<< openTransport (UnixSocketPath (temporaryDirectory <> "/wayland-ü")))
        closeTransport
        (\_ -> bracket (accept listener) (close . fst) (const (pure ())))

testSocketPathNotInherited :: IO ()
testSocketPathNotInherited =
  withSocketTempDirectory "seki-transport" $ \temporaryDirectory ->
    bracket (socket AF_UNIX Stream defaultProtocol) close $ \listener -> do
      let socketPath = temporaryDirectory <> "/wayland-test"
      bind listener (SockAddrUnix socketPath)
      listen listener 1
      transport <- expectTransport =<< openTransport (UnixSocketPath socketPath)
      bracket (accept listener) (close . fst) $ \(server, _) ->
        bracket (spawnProcess "sleep" ["30"]) (\child -> terminateProcess child >> void (waitForProcess child)) $ \_ -> do
          closeTransport transport
          received <- timeout 2000000 (recv server 1)
          assertEqual "server reads end of stream" (Just ByteString.empty) received

testByteTransfer :: IO ()
testByteTransfer =
  withTransportPair $ \sender receiver -> do
    let payload = ByteString.pack [1, 2, 3, 4]
    assertEqual "send" (Right ()) =<< sendMessage sender payload []
    received <- receiveChunk receiver 1024
    case received of
      Right (Just chunk) -> do
        assertEqual "payload" payload (receivedBytes chunk)
        assertEqual "no descriptors" 0 (length (receivedFds chunk))
      other -> fail ("unexpected receive result: " <> showReceiveResult other)

testDescriptorTransfer :: IO ()
testDescriptorTransfer =
  withTwoPipes $ \firstRead firstWrite secondRead secondWrite ->
    withTransportPair $ \sender receiver -> do
      void (fdWrite firstWrite (ByteString.singleton 0x11))
      void (fdWrite secondWrite (ByteString.singleton 0x22))
      firstOwned <- dup firstRead >>= adoptFd
      secondOwned <- dup secondRead >>= adoptFd
      assertEqual
        "send descriptors"
        (Right ())
        =<< sendMessage sender (ByteString.singleton 0xaa) [firstOwned, secondOwned]
      assertEqual
        "sender relinquished first descriptor"
        (Left OwnedFdAlreadyReleased)
        =<< withOwnedFd firstOwned pure
      received <- receiveChunk receiver 1024
      case received of
        Right (Just chunk) -> do
          assertEqual "payload" (ByteString.singleton 0xaa) (receivedBytes chunk)
          case receivedFds chunk of
            [receivedFirst, receivedSecond] -> do
              firstCloexec <- withOwnedFd receivedFirst (`queryFdOption` CloseOnExec)
              secondCloexec <- withOwnedFd receivedSecond (`queryFdOption` CloseOnExec)
              assertEqual "first descriptor has FD_CLOEXEC" (Right True) firstCloexec
              assertEqual "second descriptor has FD_CLOEXEC" (Right True) secondCloexec
              firstValue <- withOwnedFd receivedFirst (`fdRead` 1)
              secondValue <- withOwnedFd receivedSecond (`fdRead` 1)
              assertEqual "first descriptor" (Right (ByteString.singleton 0x11)) firstValue
              assertEqual "second descriptor" (Right (ByteString.singleton 0x22)) secondValue
              void (closeOwnedFd receivedFirst)
              void (closeOwnedFd receivedSecond)
            descriptors -> fail ("unexpected descriptor count: " <> show (length descriptors))
        other -> fail ("unexpected receive result: " <> showReceiveResult other)

testDescriptorLimitExceeded :: IO ()
testDescriptorLimitExceeded =
  withPipe $ \readDescriptor _ ->
    withTransportPair $ \sender _ -> do
      let count = maxDescriptorsPerMessage + 1
      owned <- replicateM count (dup readDescriptor >>= adoptFd)
      assertEqual
        "over-limit descriptors rejected"
        (Left (TransportDescriptorLimitExceeded count))
        =<< sendMessage sender (ByteString.singleton 0x01) owned
      mapM_
        (\fd -> assertEqual "rejected descriptor closed" (Left OwnedFdAlreadyReleased) =<< withOwnedFd fd pure)
        owned

testReceiveTooManyFds :: IO ()
testReceiveTooManyFds =
  withPipe $ \readDescriptor _ ->
    bracket (socketPair AF_UNIX Stream defaultProtocol) closeSocketPair $ \(senderSocket, receiverSocket) -> do
      sent <-
        withFdSocket senderSocket $ \senderFd ->
          sendRaw (Fd senderFd) (ByteString.singleton 0xaa) [readDescriptor, readDescriptor]
      assertEqual "raw send of 2 fds" (Right 1) sent
      received <-
        withFdSocket receiverSocket $ \receiverFd ->
          receiveRaw (Fd receiverFd) 1024 1
      assertEqual "odd capacity 1 rejects 2 fds with RawTooManyFds" (RawReceiveRejected RawTooManyFds) received

testReceiveControlTruncated :: IO ()
testReceiveControlTruncated =
  withPipe $ \readDescriptor _ ->
    bracket (socketPair AF_UNIX Stream defaultProtocol) closeSocketPair $ \(senderSocket, receiverSocket) -> do
      receiverFd <- duplicateSocket receiverSocket
      bracket (expectTransport =<< openTransport (InheritedSocket receiverFd)) closeTransport $ \receiver -> do
        let overLimit = replicate (maxDescriptorsPerMessage + 1) readDescriptor
        sent <-
          withFdSocket senderSocket $ \senderFd ->
            sendRaw (Fd senderFd) (ByteString.singleton 0xbb) overLimit
        assertEqual "raw send of 65 fds" (Right 1) sent
        received <- receiveChunk receiver 1024
        assertEqual
          "MSG_CTRUNC mapped to ControlTruncated"
          (Left (TransportReceiveRejected ControlTruncated))
          (fmap (const ()) received)

testReceiveUnsupportedControl :: IO ()
testReceiveUnsupportedControl =
  withPipe $ \readDescriptor writeDescriptor ->
    bracket (socketPair AF_UNIX Stream defaultProtocol) closeSocketPair $ \(senderSocket, receiverSocket) -> do
      enablePassCred receiverSocket
      bracket (openTransportPair (senderSocket, receiverSocket)) closeTransportPair $ \(sender, receiver) -> do
        assertEqual "send bytes only" (Right ()) =<< sendMessage sender (ByteString.pack [1, 2, 3]) []
        receivedBytesOnly <- receiveChunk receiver 1024
        assertEqual
          "SCM_CREDENTIALS rejected as UnsupportedControl"
          (Left (TransportReceiveRejected UnsupportedControl))
          (fmap (const ()) receivedBytesOnly)
        firstOwned <- dup readDescriptor >>= adoptFd
        secondOwned <- dup writeDescriptor >>= adoptFd
        assertEqual "send bytes and fds" (Right ()) =<< sendMessage sender (ByteString.pack [4, 5, 6]) [firstOwned, secondOwned]
        receivedWithFds <- receiveChunk receiver 1024
        assertEqual
          "SCM_CREDENTIALS with SCM_RIGHTS rejected and fds closed"
          (Left (TransportReceiveRejected UnsupportedControl))
          (fmap (const ()) receivedWithFds)

enablePassCred :: Socket -> IO ()
enablePassCred sock =
  withFdSocket sock $ \fd ->
    with (1 :: CInt) $ \onePtr -> do
      rc <- cSetSockOpt fd solSocket soPassCred onePtr (fromIntegral (sizeOf (1 :: CInt)))
      assertEqual "enable SO_PASSCRED" 0 rc
 where
  solSocket = 1
  soPassCred = 16

foreign import ccall unsafe "setsockopt"
  cSetSockOpt :: CInt -> CInt -> CInt -> Ptr CInt -> CInt -> IO CInt

testRejectedDescriptorSend :: IO ()
testRejectedDescriptorSend =
  withPipe $ \readDescriptor _ ->
    withTransportPair $ \sender _ -> do
      owned <- dup readDescriptor >>= adoptFd
      assertEqual
        "empty payload"
        (Left TransportEmptyPayloadWithDescriptors)
        =<< sendMessage sender ByteString.empty [owned]
      assertEqual
        "ownership consumed"
        (Left OwnedFdAlreadyReleased)
        =<< withOwnedFd owned pure

testBlockedSendInterruptible :: IO ()
testBlockedSendInterruptible =
  withPipe $ \readDescriptor writeDescriptor ->
    withTransportPair $ \sender _ -> do
      let chunk = ByteString.replicate 32768 0x55
          fillBuffer = do
            step <- timeout 50000 (sendMessage sender chunk [])
            case step of
              Just (Right ()) -> fillBuffer
              Just (Left err) -> fail ("unexpected fill error: " <> show err)
              Nothing -> pure ()
      fillBuffer
      owned <- dup readDescriptor >>= adoptFd
      closeFd readDescriptor
      finished <- newEmptyMVar
      tid <- forkIO (try @SomeException (sendMessage sender chunk [owned]) >>= putMVar finished)
      stalled <- timeout 50000 (takeMVar finished)
      assertBool "send blocks on full socket buffer" (isNothing stalled)
      killThread tid
      outcome <- timeout 2000000 (takeMVar finished)
      case outcome of
        Nothing -> fail "killThread did not interrupt blocked sendMessage"
        Just (Left _) -> pure ()
        Just (Right other) -> fail ("expected async interruption, got: " <> show other)
      assertEqual "descriptor ownership transferred" (Left OwnedFdAlreadyReleased) =<< withOwnedFd owned pure
      written <- try @IOException (fdWrite writeDescriptor (ByteString.singleton 0x01))
      assertBool "attached descriptor closed on interruption" (isLeft written)

withPipe :: (Fd -> Fd -> IO value) -> IO value
withPipe action = bracket createPipe closePipe (uncurry action)

withTwoPipes :: (Fd -> Fd -> Fd -> Fd -> IO value) -> IO value
withTwoPipes action =
  withPipe $ \firstRead firstWrite ->
    withPipe $ \secondRead secondWrite ->
      action firstRead firstWrite secondRead secondWrite

withTransportPair :: (Transport -> Transport -> IO value) -> IO value
withTransportPair action =
  bracket
    (socketPair AF_UNIX Stream defaultProtocol)
    closeSocketPair
    (\sockets -> bracket (openTransportPair sockets) closeTransportPair (uncurry action))

openTransportPair :: (Socket, Socket) -> IO (Transport, Transport)
openTransportPair (firstSocket, secondSocket) = do
  firstDescriptor <- duplicateSocket firstSocket
  secondDescriptor <- duplicateSocket secondSocket `onException` closeFd firstDescriptor
  firstTransport <- expectTransport =<< openTransport (InheritedSocket firstDescriptor)
  secondTransport <-
    (expectTransport =<< openTransport (InheritedSocket secondDescriptor))
      `onException` closeTransport firstTransport
  pure (firstTransport, secondTransport)

duplicateSocket :: Socket -> IO Fd
duplicateSocket connection = withFdSocket connection (dup . Fd)

expectTransport :: Either TransportError Transport -> IO Transport
expectTransport result = case result of
  Left errorValue -> fail ("unexpected transport-open error: " <> show errorValue)
  Right transport -> pure transport

closeSocketPair :: (Socket, Socket) -> IO ()
closeSocketPair (firstSocket, secondSocket) = do
  close firstSocket
  close secondSocket

closeTransportPair :: (Transport, Transport) -> IO ()
closeTransportPair (firstTransport, secondTransport) = do
  closeTransport firstTransport
  closeTransport secondTransport

showReceiveResult :: Either TransportError (Maybe ReceivedChunk) -> String
showReceiveResult result = case result of
  Left errorValue -> "error " <> show errorValue
  Right Nothing -> "EOF"
  Right (Just chunk) ->
    "chunk with "
      <> show (ByteString.length (receivedBytes chunk))
      <> " bytes and "
      <> show (length (receivedFds chunk))
      <> " descriptors"

closePipe :: (Fd, Fd) -> IO ()
closePipe (readDescriptor, writeDescriptor) = do
  closeIgnoringErrors readDescriptor
  closeIgnoringErrors writeDescriptor

closeIgnoringErrors :: Fd -> IO ()
closeIgnoringErrors descriptor = void (try @IOException (closeFd descriptor))
