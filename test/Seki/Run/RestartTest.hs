{-# LANGUAGE LambdaCase #-}

module Seki.Run.RestartTest (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, bracket, throwIO, try)
import Data.Bits ((.&.))
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Seki.Internal.Core.Restore (RestoreError (..), RestoreState (..), SavedFloat (..), SavedWorkspace (..), WindowKey (..), encodeRestoreState)
import Seki.Internal.Core.StackSet (Stack (..))
import Seki.Run.Restart
import Seki.TestSupport (ProcessLock, withProcessExclusive)
import Seki.Wire.Transport (ConnectionDiscoveryError (..), ConnectionTarget (..))
import System.Directory (createDirectory, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Directory.ByteString qualified as ByteStringDirectory
import System.Posix.Files (createNamedPipe, createSymbolicLink, fileMode, getFileStatus, setFileMode)
import System.Process (createProcess, getPid, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

tests :: IO ProcessLock -> TestTree
tests lock =
  testGroup
    "restart supervisor"
    [ testGroup
        "the restart check"
        [ testCase "refuses a missing target" $ checked $ \dir -> pure (dir </> "absent", Left (TargetMissing (dir </> "absent")))
        , testCase "refuses a directory" $ checked $ \dir -> createDirectory (dir </> "d") >> pure (dir </> "d", Left (TargetNotRegularFile (dir </> "d")))
        , testCase "refuses a file without the execute bit" $ checked $ \dir -> file dir "plain" 0o644 >>= \p -> pure (p, Left (TargetNotExecutable p))
        , testCase "accepts an executable file" $ checked $ \dir -> file dir "seki" 0o755 >>= \p -> pure (p, Right ())
        , testCase "accepts a symlink to an executable file" $ checked $ \dir -> do
            target <- file dir "seki-new" 0o755
            createSymbolicLink target (dir </> "current")
            pure (dir </> "current", Right ())
        , testCase "refuses a dangling symlink as missing" $ checked $ \dir -> do
            createSymbolicLink (dir </> "gone") (dir </> "current")
            pure (dir </> "current", Left (TargetMissing (dir </> "current")))
        , testCase "refuses when no socket path can be reconnected to" $ withSystemTempDirectory "seki-restart" $ \dir -> do
            p <- file dir "seki" 0o755
            checkRestart (launchAt dir p){launchReconnectTarget = Left XdgRuntimeDirMissing} >>= (@?= Left (NoReconnectTarget XdgRuntimeDirMissing))
        , testCase "refuses when there is no state directory" $ withSystemTempDirectory "seki-restart" $ \dir -> do
            p <- file dir "seki" 0o755
            checkRestart (launchAt dir p){launchStateDir = Left NoStateDirectory} >>= (@?= Left NoStateDirectory)
        , testCase "refuses when no target was recorded" $ withSystemTempDirectory "seki-restart" $ \dir ->
            checkRestart (launchAt dir ""){launchTarget = Left TargetUnrecorded} >>= (@?= Left TargetUnrecorded)
        ]
    , testGroup
        "the restart target"
        [ testCase "an absolute argv[0] is kept as given" $ targetFromArgv0 "/home/u" noPath "/nix/profile/bin/seki" >>= (@?= Just "/nix/profile/bin/seki")
        , testCase "a relative argv[0] is made absolute against the startup directory" $ targetFromArgv0 "/home/u" noPath "./bin/seki" >>= (@?= Just "/home/u/bin/seki")
        , testCase "a bare argv[0] is looked up on PATH" $ targetFromArgv0 "/home/u" (\n -> pure (if n == "seki" then Just "/usr/bin/seki" else Nothing)) "seki" >>= (@?= Just "/usr/bin/seki")
        , testCase "a bare argv[0] found through a relative PATH entry is made absolute" $ targetFromArgv0 "/home/u" (\_ -> pure (Just "bin/seki")) "seki" >>= (@?= Just "/home/u/bin/seki")
        , testCase "a bare argv[0] missing from PATH gives nothing" $ targetFromArgv0 "/home/u" noPath "seki" >>= (@?= Nothing)
        , testCase "an empty argv[0] gives nothing" $ targetFromArgv0 "/home/u" noPath "" >>= (@?= Nothing)
        , testCase "an argv[0] outside ASCII names the file the process started from" $ withSystemTempDirectory "seki-restart" $ \dir -> do
            let directory = Char8.pack (dir <> "/\227\129\130")
            ByteStringDirectory.createDirectory directory 0o700
            target <- targetFromCmdline "/" noPath (directory <> Char8.pack "/seki\0--restore\0state")
            path <- maybe (assertFailure "no target") pure target
            doesDirectoryExist (takeDirectory path) >>= assertBool ("the target's directory exists: " <> show path)
        ]
    , testGroup
        "the state file"
        [ testCase "is written privately, read back, and deleted by the reader" testStateFileRoundTrip
        , testCase "of an unknown version is deleted and refused by version" testUnknownVersionFile
        , testCase "is not written through a state directory that is a symlink" $ withSystemTempDirectory "seki-restart" $ \dir -> do
            createDirectory (dir </> "elsewhere")
            setFileMode (dir </> "elsewhere") 0o755
            createSymbolicLink (dir </> "elsewhere") (dir </> "seki")
            writeRestoreFile (dir </> "seki") sample >>= either (const (pure ())) (assertFailure . ("written to " <>))
            listDirectory (dir </> "elsewhere") >>= (@?= [])
            mode <- fileMode <$> getFileStatus (dir </> "elsewhere")
            mode .&. 0o777 @?= 0o755
        , testCase "leaves no temporary file when the write fails" $ withSystemTempDirectory "seki-restart" $ \dir -> do
            let stateDir = dir </> "seki"
                unwritable = sample{savedSpawnedOnce = Set.fromList [error "unwritable"]}
            outcome <- try @SomeException (writeRestoreFile stateDir unwritable >>= either throwIO pure)
            either (const (pure ())) (assertFailure . ("written to " <>)) outcome
            listDirectory stateDir >>= (@?= [])
        , testCase "without the state header is refused and left in place" $ withSystemTempDirectory "seki-restart" $ \dir -> do
            let path = dir </> "Main.hs"
            writeFile path "main = seki def\n"
            loadRestoreFile path >>= \case
              Left e -> e @?= RestoreNotStateFile
              Right _ -> assertFailure "expected a refusal"
            readFile path >>= (@?= "main = seki def\n")
        , testCase "that is not a regular file is refused without reading it" $ withSystemTempDirectory "seki-restart" $ \dir -> do
            let path = dir </> "fifo"
            createNamedPipe path 0o600
            timeout 2000000 (loadRestoreFile path) >>= \case
              Just (Left e) -> e @?= RestoreNotRegularFile
              other -> assertFailure ("expected a prompt refusal, got " <> show other)
            doesPathExist path >>= assertBool "the pipe stays"
        , testCase "over the size limit is refused and deleted" $ withSystemTempDirectory "seki-restart" $ \dir -> do
            let path = dir </> "restore.state"
            ByteString.writeFile path (Char8.pack "seki-restore 2\n" <> ByteString.replicate restoreFileLimit 32)
            loadRestoreFile path >>= \case
              Left e -> e @?= RestoreFileTooLarge
              Right _ -> assertFailure "expected a refusal"
            doesFileExist path >>= assertBool "the reader deletes the file" . not
        , testCase "edited by hand reads its UTF-8 text as characters" $ withSystemTempDirectory "seki-restart" $ \dir -> do
            let path = dir </> "restore.state"
                edited = Text.replace (Text.pack "\\12354") (Text.pack "\12354") (Text.pack (encodeRestoreState sample))
            ByteString.writeFile path (encodeUtf8 edited)
            loadRestoreFile path >>= (@?= Right sample)
        , testCase "that cannot be read is refused" $ withSystemTempDirectory "seki-restart" $ \dir ->
            loadRestoreFile (dir </> "absent") >>= \case
              Left (RestoreFileUnreadable _) -> pure ()
              other -> assertFailure ("expected an unreadable file, got " <> show other)
        ]
    , testCase "exec passes --restore and the environment without WAYLAND_SOCKET, and returns its failure" (withProcessExclusive lock testExecRestart)
    , testCase "reaping collects an exited child" (withProcessExclusive lock testReap)
    , testCase "reaping waits briefly for an inherited child that exits shortly after startup" (withProcessExclusive lock testReapLateExit)
    , testCase "reaping stops at its budget when a live child does not exit" (withProcessExclusive lock testReapBudgetBound)
    ]
 where
  noPath _ = pure Nothing

checked :: (FilePath -> IO (FilePath, Either RestartRefusal ())) -> Assertion
checked prepare = withSystemTempDirectory "seki-restart" $ \dir -> do
  (path, expected) <- prepare dir
  checkRestart (launchAt dir path) >>= (@?= expected)

file :: FilePath -> FilePath -> Int -> IO FilePath
file dir name mode = do
  let path = dir </> name
  writeFile path "#!/bin/sh\n"
  setFileMode path (fromIntegral mode)
  pure path

launchAt :: FilePath -> FilePath -> Launch
launchAt dir target =
  Launch
    { launchFirstTarget = Right (UnixSocketPath (dir </> "wayland-1"))
    , launchReconnectTarget = Right (UnixSocketPath (dir </> "wayland-1"))
    , launchTarget = Right target
    , launchStateDir = Right (dir </> "seki")
    , launchExec = \_ _ _ -> throwIO (userError "exec disabled in tests")
    }

sample :: RestoreState String
sample =
  RestoreState
    [SavedWorkspace "1" Nothing "Full" (Just (Stack (WindowKey (Text.pack "c68415ce")) [] [WindowKey (Text.pack "\12354")]))]
    [(WindowKey (Text.pack "c68415ce"), SavedFloatAt 1 2 3 4)]
    Set.empty
    (Set.fromList ["foot"])
    []

testStateFileRoundTrip :: Assertion
testStateFileRoundTrip = withSystemTempDirectory "seki-restart" $ \dir -> do
  let stateDir = dir </> "seki"
  path <- writeRestoreFile stateDir sample >>= either (assertFailure . show) pure
  dirMode <- fileMode <$> getFileStatus stateDir
  fileMode' <- fileMode <$> getFileStatus path
  (dirMode .&. 0o777, fileMode' .&. 0o777) @?= (0o700, 0o600)
  listDirectory stateDir >>= (@?= [drop (length stateDir + 1) path])
  loadRestoreFile path >>= (@?= Right sample)
  doesFileExist path >>= assertBool "the reader deletes the file" . not

testUnknownVersionFile :: Assertion
testUnknownVersionFile = withSystemTempDirectory "seki-restart" $ \dir -> do
  let path = dir </> "restore.state"
  writeFile path "seki-restore 99\nRestoreState {}"
  result <- loadRestoreFile path
  case result of
    Left e -> do
      e @?= RestoreDecodeError (RestoreUnknownVersion "99")
      describeLoadError e @?= "unknown state version 99, starting fresh"
    Right _ -> assertFailure "expected an unknown version"
  doesFileExist path >>= assertBool "the reader deletes the file" . not

testExecRestart :: Assertion
testExecRestart = withSystemTempDirectory "seki-restart" $ \dir ->
  bracket (lookupEnv "WAYLAND_SOCKET") (maybe (unsetEnv "WAYLAND_SOCKET") (setEnv "WAYLAND_SOCKET")) $ \_ -> do
    calls <- newIORef Nothing
    setEnv "WAYLAND_SOCKET" "7"
    let launch = (launchAt dir "/opt/seki"){launchExec = \p a e -> writeIORef calls (Just (p, a, lookup "WAYLAND_SOCKET" e)) >> throwIO (userError "no such file")}
    failure <- execRestart launch (dir </> "restore.state")
    show failure @?= show (userError "no such file")
    readIORef calls >>= (@?= Just ("/opt/seki", ["--restore", dir </> "restore.state"], Nothing))

testReap :: Assertion
testReap = do
  (_, _, _, handle) <- createProcess (proc "true" [])
  pid <- getPid handle >>= maybe (assertFailure "the child has no pid") pure
  let statPath = "/proc/" <> show pid <> "/stat"
      isZombie = do
        raw <- try @IOException (readFile statPath)
        pure $ case raw of
          Right contents -> take 1 (words (reverse (takeWhile (/= ')') (reverse contents)))) == ["Z"]
          Left _ -> False
      awaitZombie = isZombie >>= \ready -> if ready then pure () else threadDelay 1000 >> awaitZombie
  timeout 2000000 awaitZombie >>= assertEqual "child reached zombie state" (Just ())
  reapInheritedChildren
  doesFileExist statPath >>= assertBool "the exited child is reaped" . not

testReapLateExit :: Assertion
testReapLateExit = do
  (_, _, _, handle) <- createProcess (proc "/bin/sh" ["-c", "sleep 0.05"])
  pid <- getPid handle >>= maybe (assertFailure "the child has no pid") pure
  let statPath = "/proc/" <> show pid <> "/stat"
  reapInheritedChildren
  doesFileExist statPath >>= assertBool "the late-exiting child is reaped" . not

testReapBudgetBound :: Assertion
testReapBudgetBound =
  bracket
    (createProcess (proc "/bin/sh" ["-c", "sleep 10"]))
    (\(_, _, _, handle) -> terminateProcess handle >> waitForProcess handle)
    $ \_ ->
      timeout 1000000 (reapInheritedChildrenFor 50000) >>= assertEqual "reaping returned within its budget" (Just ())
