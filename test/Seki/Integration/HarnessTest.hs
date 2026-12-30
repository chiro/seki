module Seki.Integration.HarnessTest (tests) where

import Control.Concurrent (forkFinally, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, newMVar, putMVar, readMVar)
import Control.Exception (AsyncException (UserInterrupt), IOException, bracket, fromException, try)
import Control.Monad (forM_, void)
import Data.Bits ((.&.))
import Data.Either (isLeft)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (nub, sort)
import Seki.Integration.Harness (
  ScenarioTier (FunctionalTier),
  fixtureEnvironment,
  installSigTermHandlerFor,
  managedProcessPid,
  prepareFixtureDirectories,
  runParallel,
  runScenario,
  selectShard,
  startManagedProcess,
  stopManagedProcess,
 )
import Seki.TestSupport (ProcessLock, withProcessExclusive)
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus)
import System.Posix.Signals (installHandler, raiseSignal, sigTERM, signalProcess)
import System.Process (proc)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

tests :: IO ProcessLock -> TestTree
tests processLock =
  testGroup
    "integration harness"
    [ testCase "fixtureEnvironment isolates host display/X11/home/XDG state and defaults headless wlroots settings" $ do
        let host =
              [ ("PATH", "/nix/store/bin:/usr/bin:/bin")
              , ("XDG_DATA_DIRS", "/nix/store/share:/usr/share")
              , ("FONTCONFIG_FILE", "/nix/store/fonts.conf")
              , ("HOME", "/home/host-user")
              , ("XAUTHORITY", "/run/user/1000/Xauthority")
              , ("WAYLAND_DISPLAY", "wayland-0")
              , ("WAYLAND_SOCKET", "42")
              , ("DISPLAY", ":0")
              , ("DBUS_SESSION_BUS_ADDRESS", "unix:path=/run/user/1000/bus")
              , ("GTK_IM_MODULE", "ibus")
              , ("QT_IM_MODULE", "ibus")
              , ("XMODIFIERS", "@im=ibus")
              , ("SDL_IM_MODULE", "ibus")
              , ("XDG_RUNTIME_DIR", "/run/user/1000")
              , ("XDG_CONFIG_HOME", "/home/host-user/.config")
              , ("XDG_STATE_HOME", "/home/host-user/.local/state")
              , ("XDG_CACHE_HOME", "/home/host-user/.cache")
              , ("XDG_DATA_HOME", "/home/host-user/.local/share")
              , ("LD_PRELOAD", "/host/preload.so")
              , ("WLR_BACKENDS", "drm")
              , ("WLR_HEADLESS_OUTPUTS", "4")
              , ("SEKI_CONFIG_GHC", "/host/ghc")
              ]
            env = fixtureEnvironment host "/tmp/fixture-root/runtime" "/tmp/fixture-root/config"
        assertEqual "no duplicate keys" (length (nub (map fst env))) (length env)
        forM_
          [ "XAUTHORITY"
          , "WAYLAND_DISPLAY"
          , "WAYLAND_SOCKET"
          , "DISPLAY"
          , "DBUS_SESSION_BUS_ADDRESS"
          , "GTK_IM_MODULE"
          , "QT_IM_MODULE"
          , "XMODIFIERS"
          , "SDL_IM_MODULE"
          , "LD_PRELOAD"
          , "WLR_BACKENDS"
          , "WLR_HEADLESS_OUTPUTS"
          , "SEKI_CONFIG_GHC"
          ]
          $ \stripped ->
            assertEqual (stripped <> " is stripped") Nothing (lookup stripped env)
        assertEqual "PATH preserved" (Just "/nix/store/bin:/usr/bin:/bin") (lookup "PATH" env)
        assertEqual "XDG_DATA_DIRS preserved" (Just "/nix/store/share:/usr/share") (lookup "XDG_DATA_DIRS" env)
        assertEqual "FONTCONFIG_FILE preserved" (Just "/nix/store/fonts.conf") (lookup "FONTCONFIG_FILE" env)
        assertEqual "HOME isolated" (Just "/tmp/fixture-root/home") (lookup "HOME" env)
        assertEqual "XDG_RUNTIME_DIR isolated" (Just "/tmp/fixture-root/runtime") (lookup "XDG_RUNTIME_DIR" env)
        assertEqual "XDG_CONFIG_HOME isolated" (Just "/tmp/fixture-root/config") (lookup "XDG_CONFIG_HOME" env)
        assertEqual "XDG_STATE_HOME isolated" (Just "/tmp/fixture-root/state") (lookup "XDG_STATE_HOME" env)
        assertEqual "XDG_CACHE_HOME isolated" (Just "/tmp/fixture-root/cache") (lookup "XDG_CACHE_HOME" env)
        assertEqual "XDG_DATA_HOME isolated" (Just "/tmp/fixture-root/data") (lookup "XDG_DATA_HOME" env)
        assertEqual "WLR_RENDERER defaulted" (Just "pixman") (lookup "WLR_RENDERER" env)
        assertEqual "WLR_LIBINPUT_NO_DEVICES defaulted" (Just "1") (lookup "WLR_LIBINPUT_NO_DEVICES" env)
    , testCase "fixtureEnvironment replaces empty wlroots settings and preserves explicit non-empty overrides" $ do
        let emptyReplaced =
              fixtureEnvironment
                [("WLR_RENDERER", ""), ("WLR_LIBINPUT_NO_DEVICES", "")]
                "/tmp/f/runtime"
                "/tmp/f/config"
            explicitKept =
              fixtureEnvironment
                [("WLR_RENDERER", "gles2"), ("WLR_LIBINPUT_NO_DEVICES", "0")]
                "/tmp/f/runtime"
                "/tmp/f/config"
        assertEqual "no duplicates when replacing empty" (length (nub (map fst emptyReplaced))) (length emptyReplaced)
        assertEqual "empty WLR_RENDERER replaced" (Just "pixman") (lookup "WLR_RENDERER" emptyReplaced)
        assertEqual "empty WLR_LIBINPUT_NO_DEVICES replaced" (Just "1") (lookup "WLR_LIBINPUT_NO_DEVICES" emptyReplaced)
        assertEqual "no duplicates when keeping explicit" (length (nub (map fst explicitKept))) (length explicitKept)
        assertEqual "explicit WLR_RENDERER kept" (Just "gles2") (lookup "WLR_RENDERER" explicitKept)
        assertEqual "explicit WLR_LIBINPUT_NO_DEVICES kept" (Just "0") (lookup "WLR_LIBINPUT_NO_DEVICES" explicitKept)
    , testCase "prepareFixtureDirectories creates private 0700 isolated directories" $
        withSystemTempDirectory "seki-harness-dirs" $ \root -> do
          (runtimeDir, configDir) <- prepareFixtureDirectories root
          assertEqual "runtime path" (root </> "runtime") runtimeDir
          assertEqual "config path" (root </> "config") configDir
          forM_ ["runtime", "config", "home", "state", "cache", "data"] $ \name -> do
            let dir = root </> name
            exists <- doesDirectoryExist dir
            assertBool (name <> " exists") exists
            mode <- fileMode <$> getFileStatus dir
            assertEqual (name <> " permissions are 0700") 0o700 (mode .&. 0o777)
    , testCase "selectShard splits the scenarios so that each one runs in exactly one shard" $ do
        let scenarios = [1 :: Int .. 69]
        assertEqual "no shard selects everything" (Right scenarios) (selectShard Nothing scenarios)
        assertEqual "an empty shard selects everything" (Right scenarios) (selectShard (Just "") scenarios)
        forM_ [1 .. 12 :: Int] $ \count -> do
          let shards = [selectShard (Just (show index <> "/" <> show count)) scenarios | index <- [1 .. count]]
          assertEqual (show count <> " shards cover every scenario once") (Right scenarios) (sort . concat <$> sequence shards)
        assertEqual "a shard keeps every nth scenario in order" (Right "beh") (selectShard (Just "2/3") "abcdefgh")
    , testCase "selectShard rejects a shard that would run nothing or name no share" $
        forM_ ["0/3", "4/3", "1/0", "-1/3", "1", "/", "1/", "a/3", "1/3/5"] $ \raw ->
          assertBool (raw <> " is rejected") (isLeft (selectShard (Just raw) "abc"))
    , testCase "SIGTERM unwinds parallel managed process groups without starting queued scenarios" $
        withProcessExclusive processLock $ do
          outputLock <- newMVar ()
          spawnedPids <- newIORef []
          queuedRan <- newIORef False
          workerOneReady <- newEmptyMVar
          workerTwoReady <- newEmptyMVar
          runnerDone <- newEmptyMVar
          let blockingScenario label ready =
                bracket
                  (startManagedProcess label [("PATH", "/usr/bin:/bin")] (proc "/bin/sh" ["-c", "sleep 60"]))
                  stopManagedProcess
                  $ \child -> do
                    maybePid <- managedProcessPid child
                    case maybePid of
                      Nothing -> assertFailure ("missing child pid for " <> label)
                      Just pid -> atomicModifyIORef' spawnedPids (\pids -> (pid : pids, ()))
                    putMVar ready ()
                    threadDelay (60 * 1000 * 1000)
              queuedScenario = atomicModifyIORef' queuedRan (const (True, ()))
              scenarios =
                [ (0, ("active-1", blockingScenario "active-1" workerOneReady))
                , (1, ("active-2", blockingScenario "active-2" workerTwoReady))
                , (2, ("queued-3", queuedScenario))
                , (3, ("queued-4", queuedScenario))
                ]
          runnerThread <-
            forkFinally
              ( runParallel 2 scenarios $ \(index, (name, action)) ->
                  runScenario outputLock FunctionalTier index name action
              )
              (putMVar runnerDone)
          _ <- timeout (5 * 1000 * 1000) (readMVar workerOneReady >> readMVar workerTwoReady) >>= maybe (assertFailure "workers did not start") pure
          outcome <-
            bracket
              (installSigTermHandlerFor runnerThread)
              (\previous -> void (installHandler sigTERM previous Nothing))
              $ \_ -> do
                raiseSignal sigTERM
                timeout (10 * 1000 * 1000) (readMVar runnerDone)
                  >>= maybe (assertFailure "runner hung after SIGTERM") pure
          case outcome of
            Right _ -> assertFailure "expected runner to abort with UserInterrupt"
            Left err -> assertEqual "runner received UserInterrupt" (Just UserInterrupt) (fromException err)
          ranQueued <- readIORef queuedRan
          assertEqual "queued scenarios did not start after SIGTERM" False ranQueued
          pids <- readIORef spawnedPids
          assertEqual "two managed process groups spawned" 2 (length pids)
          forM_ pids $ \pid -> do
            alive <- processAlive (fromIntegral pid)
            assertEqual ("managed process " <> show pid <> " terminated") False alive
    ]
 where
  processAlive pid = do
    probe <- try @IOException (signalProcess 0 pid)
    case probe of
      Left _ -> pure False
      Right () -> pure True
