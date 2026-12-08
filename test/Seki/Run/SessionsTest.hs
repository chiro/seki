{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.SessionsTest (tests) where

import Control.Exception (bracket, onException, throwIO)
import Control.Monad (when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Text (Text)
import Seki.Internal.Config (Config (..), def)
import Seki.Internal.Core.Action (restart)
import Seki.Internal.Core.ManageHook (doShift, idHook)
import Seki.Internal.Core.Scene (defaultSceneStyle)
import Seki.Internal.Layout.Full (Full (..))
import Seki.Run.Config (SekiArgs (..), parseSekiArgs, runConfig, runSessions, runSessionsWith)
import Seki.Run.ConfigBuild (Resources (..), resourceVariables)
import Seki.Run.IPC (withIPCAt)
import Seki.Run.MockRiver (FrameReader, encodedPayload, event, expectMockSuccess, handshake, newFrameReader, openRuntimePair, readUntil, receiveFrame, receiveLayerShellOutputRequest, receiveNewIdRequest, requests, requireObjectId, runMock, sendFrames)
import Seki.Run.Policy (PolicyConfig (..), newPolicy)
import Seki.Run.Restart (Launch (..), RestartRefusal (..))
import Seki.TestSupport (ProcessLock, withProcessExclusive)
import Seki.Wire.Arguments (putInt, putNewId, putString, putUint)
import Seki.Wire.Transport (ConnectionTarget (..), ReceivedChunk (..), Transport, closeTransport, receiveChunk)
import Seki.Wire.Types (ObjectId, Opcode (..), RawFrame (..))
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import System.Posix.Types (Fd (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

tests :: IO ProcessLock -> TestTree
tests lock =
  testGroup
    "restart sessions"
    [ testCase "no arguments start fresh" $ parseSekiArgs [] @?= Right Run
    , testCase "--startup-build selects startup build mode" $ parseSekiArgs ["--startup-build"] @?= Right RunStartupBuild
    , testCase "--restore names the state file" $ parseSekiArgs ["--restore", "/run/seki/x.state"] @?= Right (Restore "/run/seki/x.state")
    , testCase "--check selects candidate validation" $ parseSekiArgs ["--check"] @?= Right Check
    , testCase "any other arguments are a usage error" $ mapM_ (either (const (pure ())) (assertFailure . show) . parseSekiArgs) [["--restore"], ["--restore", "--check"], ["--restore", "--startup-build"], ["--startup-build", "--check"], ["-v"], ["--restore", "a", "b"], ["--check", "--restore", "a"], ["--restore", "a", "--check"], ["--check", "--check"], ["--check", "extra"]]
    , testCase "a failed exec reconnects on the socket path and restores in the same process" (withProcessExclusive lock testFallback)
    , testCase "failed exec reconnects when diagnostic logging fails" (withProcessExclusive lock (fallbackSession True))
    , testCase "unavailable at startup retries on the socket path" (withProcessExclusive lock testUnavailableRetry)
    , testCase "a state file of an unknown version starts fresh and is deleted" (withProcessExclusive lock testUnknownVersion)
    , testCase "startup build hands over once and does not repeat on fallback reconnect" (withProcessExclusive lock testStartupBuildHandover)
    ]

-- | A window with this identifier on an output named 56, then manage_start; returns the requests of that manage sequence.
enumerate :: FrameReader -> Transport -> (ObjectId, ObjectId, ObjectId) -> Word -> Text -> IO [RawFrame]
enumerate reader peer (manager, _, layerShell) raw identifier = do
  window <- requireObjectId (fromIntegral raw)
  output <- requireObjectId (fromIntegral raw + 1)
  sendFrames peer [event manager 6 (putNewId window), event manager 7 (putNewId output)]
  _ <- receiveNewIdRequest reader peer window (Opcode 2)
  ls <- receiveLayerShellOutputRequest reader peer layerShell output
  sendFrames peer [event window 17 (putString identifier), event output 1 (putUint 56), event output 2 (putInt 0 >> putInt 0), event output 3 (putInt 200 >> putInt 100), event ls 0 (putInt 0 >> putInt 0 >> putInt 200 >> putInt 100), event manager 2 (pure ())]
  readUntil reader peer manager 2

expectClosed :: Transport -> Assertion
expectClosed peer =
  receiveChunk peer 8 >>= \case
    Right Nothing -> pure ()
    other -> assertFailure ("expected the runtime to close the connection, got " <> show (fmap (fmap receivedBytes) other))

{- | Workspace 1 under Full. A fresh session restarts at once and keeps new
windows on workspace 1. A restored session refuses to restart and sends new
windows to workspace 2, so only a restored window is proposed a tile there.
-}
sessionConfig :: IORef [String] -> Maybe a -> PolicyConfig String Full
sessionConfig logged restored =
  PolicyConfig [] [] Full ["1", "2"] [] defaultSceneStyle (\_ -> pure ()) hook restart [] Nothing check (\line -> modifyIORef' logged (line :))
 where
  hook = maybe idHook (const (doShift "2")) restored
  check = const (pure (maybe (Right ()) (const (Left TargetUnrecorded)) restored))

testFallback :: Assertion
testFallback = fallbackSession False

fallbackSession :: Bool -> Assertion
fallbackSession brokenLog = withSystemTempDirectory "seki-sessions" $ \dir -> do
  (first, firstPeer) <- openRuntimePair
  (second, secondPeer) <- openRuntimePair
  logged <- newIORef []
  execs <- newIORef []
  firstDone <- runMock $ flip onException (closeTransport firstPeer) $ do
    reader <- newFrameReader
    globals@(manager, _, _) <- handshake reader firstPeer
    _ <- enumerate reader firstPeer globals 0xff000010 "w1"
    stop <- receiveFrame reader firstPeer
    (rawFrameSender stop, rawFrameOpcode stop) @?= (manager, Opcode 0)
    window <- requireObjectId 0xff000010
    -- River closes every window when it processes stop, before finished.
    sendFrames firstPeer [event window 0 (pure ()), event manager 1 (pure ())]
    _ <- readUntil reader firstPeer manager 1
    expectClosed firstPeer
  secondDone <- runMock $ flip onException (closeTransport secondPeer) $ do
    reader <- newFrameReader
    globals <- handshake reader secondPeer
    frames <- enumerate reader secondPeer globals 0xff000020 "w1"
    window <- requireObjectId 0xff000020
    tile <- encodedPayload (putInt 196 >> putInt 96)
    requests window 3 frames @?= [tile]
    closeTransport secondPeer
  let launch =
        Launch
          { launchFirstTarget = Right first
          , launchReconnectTarget = Right second
          , launchTarget = Right "/opt/seki"
          , launchStateDir = Right (dir </> "seki")
          , launchExec = \path args _ -> modifyIORef' execs ((path, args) :) >> throwIO (userError "exec refused in tests")
          }
  let configFor restored =
        (sessionConfig logged restored)
          { policyLog = \line -> do
              modifyIORef' logged (line :)
              when (brokenLog && "restart: exec of " `isPrefixOf` line) (throwIO (userError "diagnostic logging unavailable"))
          }
  result <- withVariables [("XDG_RUNTIME_DIR", dir)] [("SEKI_CONFIG_GHC", Nothing)] (runSessions launch configFor Nothing)
  expectMockSuccess firstDone
  expectMockSuccess secondDone
  result @?= Right ()
  calls <- readIORef execs
  case calls of
    [("/opt/seki", ["--restore", file])] -> assertBool "the state file was in the state directory" (take (length dir) file == dir)
    other -> assertFailure ("expected one exec, got " <> show other)
  listDirectory (dir </> "seki") >>= (@?= [])
  lines' <- reverse <$> readIORef logged
  assertBool ("the fallback is logged: " <> show lines') ("restart: exec of /opt/seki failed (user error (exec refused in tests)); restoring in this process" `elem` lines')
  assertBool ("the restored session refuses its own restart: " <> show lines') ("restart refused: no executable path was recorded at startup" `elem` lines')

testUnavailableRetry :: Assertion
testUnavailableRetry = withSystemTempDirectory "seki-retry-ipc" $ \dir -> do
  (first, firstPeer) <- openRuntimePair
  (second, secondPeer) <- openRuntimePair
  logged <- newIORef []
  firstDone <- runMock $ flip onException (closeTransport firstPeer) $ do
    reader <- newFrameReader
    (manager, _, _) <- handshake reader firstPeer
    sendFrames firstPeer [event manager 0 (pure ())]
    expectClosed firstPeer
  secondDone <- runMock $ flip onException (closeTransport secondPeer) $ do
    reader <- newFrameReader
    globals <- handshake reader secondPeer
    _ <- enumerate reader secondPeer globals 0xff000030 "w1"
    closeTransport secondPeer
  let launch = Launch (Right first) (Right second) (Right "/opt/seki") (Left NoStateDirectory) (\_ _ _ -> throwIO (userError "unused"))
  owner <- newPolicy (sessionConfig logged (Just ())) >>= either (assertFailure . show) pure
  result <-
    withVariables [("XDG_RUNTIME_DIR", dir)] [("SEKI_CONFIG_GHC", Nothing)] $
      withIPCAt (dir </> "seki" </> "ipc.sock") owner $
        runSessions launch (const (sessionConfig logged (Just ())){policyStartupHook = pure ()}) Nothing
  expectMockSuccess firstDone
  expectMockSuccess secondDone
  result @?= Right ()
  readIORef logged >>= \lines' -> do
    assertBool ("the retry is logged: " <> show lines') ("window management unavailable, retrying" `elem` lines')
    assertBool "occupied IPC endpoint is diagnosed" (any ((== "IPC unavailable") . take 15) lines')

testUnknownVersion :: Assertion
testUnknownVersion = withSystemTempDirectory "seki-sessions" $ \dir -> withSystemTempDirectory "seki-runtime" $ \runtime -> do
  (target, peer) <- openRuntimePair
  let file = dir </> "restore.state"
      fd = case target of
        InheritedSocket (Fd n) -> show n
        UnixSocketPath _ -> error "expected an inherited socket"
  setFileMode runtime 0o700
  writeFile file "seki-restore 99\nRestoreState {}"
  done <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    globals <- handshake reader peer
    frames <- enumerate reader peer globals 0xff000040 "w1"
    window <- requireObjectId 0xff000040
    requests window 3 frames @?= []
    closeTransport peer
  result <- withVariables [("WAYLAND_SOCKET", fd), ("XDG_RUNTIME_DIR", runtime)] [("SEKI_CONFIG_GHC", Nothing)] (runConfig ["--restore", file] def{workspaces = ["1", "2"], manageHook = doShift "2"})
  expectMockSuccess done
  either (assertFailure . show) pure result
  listDirectory dir >>= (@?= [])

testStartupBuildHandover :: Assertion
testStartupBuildHandover = withSystemTempDirectory "seki-startup-build" $ \dir -> do
  let templatesDir = dir </> "templates"
      configHome = dir </> "config"
      stateHome = dir </> "state"
      runtimeDir = dir </> "runtime"
      image = dir </> "image"
      wrapper = dir </> "env"
      buildsFile = dir </> "builds"
  createDirectoryIfMissing True templatesDir
  createDirectoryIfMissing True runtimeDir
  setFileMode runtimeDir 0o700
  mapM_ (\name -> writeFile (templatesDir </> name) "") ["Main.hs", "seki-user.cabal", "cabal.project"]
  writeFile image "#!/bin/sh\nexit 0\n"
  setFileMode image 0o700
  writeFile wrapper ("#!/bin/sh\nfor arg do\ncase \"$arg\" in\nbuild) echo build >> '" <> buildsFile <> "'; exit 0;;\nlist-bin) printf '%s\\n' '" <> image <> "'; exit 0;;\nesac\ndone\nexit 2\n")
  setFileMode wrapper 0o700
  (first, firstPeer) <- openRuntimePair
  (second, secondPeer) <- openRuntimePair
  execs <- newIORef []
  firstDone <- runMock $ flip onException (closeTransport firstPeer) $ do
    reader <- newFrameReader
    globals@(manager, _, _) <- handshake reader firstPeer
    _ <- enumerate reader firstPeer globals 0xff000010 "w1"
    -- River requires a render sequence after manage_finish before the next manage_start.
    sendFrames firstPeer [event manager 3 (pure ())]
    _ <- readUntil reader firstPeer manager 4
    -- Build logging and completion each wake the owner with manage_dirty (opcode 3);
    -- serve manage+render sequences until the validated target stops the session (opcode 0).
    let waitForStop = do
          frame <- receiveFrame reader firstPeer
          case (rawFrameSender frame == manager, rawFrameOpcode frame) of
            (True, Opcode 3) -> do
              sendFrames firstPeer [event manager 2 (pure ())]
              _ <- readUntil reader firstPeer manager 2
              next <- receiveFrame reader firstPeer
              case (rawFrameSender next == manager, rawFrameOpcode next) of
                (True, Opcode 0) -> pure ()
                (True, Opcode 3) -> do
                  sendFrames firstPeer [event manager 3 (pure ())]
                  _ <- readUntil reader firstPeer manager 4
                  sendFrames firstPeer [event manager 2 (pure ())]
                  _ <- readUntil reader firstPeer manager 2
                  waitForStop
                other -> assertFailure ("expected stop or manage_dirty, got " <> show other)
            (True, Opcode 0) -> pure ()
            other -> assertFailure ("expected manage_dirty or stop, got " <> show other)
    waitForStop
    window <- requireObjectId 0xff000010
    sendFrames firstPeer [event window 0 (pure ()), event manager 1 (pure ())]
    _ <- readUntil reader firstPeer manager 1
    expectClosed firstPeer
  secondDone <- runMock $ flip onException (closeTransport secondPeer) $ do
    reader <- newFrameReader
    globals <- handshake reader secondPeer
    _ <- enumerate reader secondPeer globals 0xff000020 "w1"
    closeTransport secondPeer
  let resources = Resources "/store/ghc" "/store/cabal" wrapper templatesDir
      launch =
        Launch
          { launchFirstTarget = Right first
          , launchReconnectTarget = Right second
          , launchTarget = Right "/opt/seki-default"
          , launchStateDir = Right (runtimeDir </> "seki")
          , launchExec = \path args _ -> modifyIORef' execs ((path, args) :) >> throwIO (userError "exec refused in tests")
          }
      configFor _ = PolicyConfig [] [] Full ["1", "2"] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ())
      vars =
        [ ("XDG_CONFIG_HOME", configHome)
        , ("XDG_STATE_HOME", stateHome)
        , ("XDG_RUNTIME_DIR", runtimeDir)
        ]
          <> resourceVariables resources
  result <- withVariables vars [("SEKI_CONFIG_LAUNCHER", Nothing)] (runSessionsWith launch configFor True Nothing)
  expectMockSuccess firstDone
  expectMockSuccess secondDone
  result @?= Right ()
  readFile buildsFile >>= (@?= "build\n")
  calls <- readIORef execs
  case calls of
    [(path, ["--restore", _])] -> path @?= (stateHome </> "seki" </> "profile")
    other -> assertFailure ("expected one validated handover exec, got " <> show other)

withVariables :: [(String, String)] -> [(String, Maybe String)] -> IO a -> IO a
withVariables sets clears action = do
  let names = map fst sets <> map fst clears
  bracket
    (mapM (\n -> (n,) <$> lookupEnv n) names)
    (mapM_ (\(n, v) -> maybe (unsetEnv n) (setEnv n) v))
    (const (mapM_ (uncurry setEnv) sets >> mapM_ (\(n, v) -> maybe (unsetEnv n) (setEnv n) v) clears >> action))
