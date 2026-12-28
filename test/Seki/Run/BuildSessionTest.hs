{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.BuildSessionTest (tests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM (atomically, tryTakeTMVar)
import Control.Exception (IOException, bracket, finally, onException, throwIO, try)
import Control.Monad (unless, void, when)
import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bits ((.&.))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.IORef
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Maybe (isJust)
import Data.Text qualified as Text
import Seki.Internal.Core.Action (restart)
import Seki.Internal.Core.ManageHook (idHook)
import Seki.Internal.Core.Scene (defaultSceneStyle)
import Seki.Internal.Layout.Full qualified as Layout
import Seki.Run.BuildSession
import Seki.Run.ConfigBuild
import Seki.Run.External
import Seki.Run.Inventory (emptyRiverInventory)
import Seki.Run.Policy (ExternalInput (..), Policy, PolicyConfig (..), closePolicy, configureBuild, configureStartupBuild, newPolicy, policyBuildStatus, policyIngress, policyRuntimeHandlers, policyValidatedTarget)
import Seki.Run.Restart
import Seki.Run.Runtime (RiverInputSnapshot (..), RiverRuntimeHandlers (..), RiverRuntimeSnapshot (..))
import Seki.TestSupport (ProcessLock, withProcessExclusive, withProcessShared)
import Seki.Wire.Transport (ConnectionDiscoveryError (..), ConnectionTarget (..))
import System.Directory
import System.Environment (getExecutablePath, lookupEnv, setEnv, unsetEnv)
import System.FilePath (takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink, fileMode, getFileStatus, readSymbolicLink, setFileMode, setFileTimes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, dup, dupTo, openFd)
import System.Posix.IO.ByteString (fdRead, fdWrite)
import System.Posix.Types (Fd (..))
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit

tests :: IO ProcessLock -> TestTree
tests lock =
  testGroup
    "session config builds"
    [ testCase "duplicate requests bound queue and invalidate older failure" $ do
        let running = transitionBuild BuildIdle BuildRequested
            queued = foldl (\state _ -> transitionBuild state BuildRequested) running [1 .. 1000 :: Int]
        queued @?= BuildRunning 1 True Nothing
        transitionBuild queued (BuildFinished (Left ("obsolete", Nothing))) @?= BuildRunning 2 False Nothing
    , testCase "refusing a ready target marks the build failed and stops repeating the check" $
        lockedFixture "exit 0" $ \context _ -> do
          checks <- newIORef (0 :: Int)
          policy <- newPolicy (PolicyConfig [] [] Layout.Full [1 :: Int] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (\_ -> modifyIORef' checks (+ 1) >> pure (Left NoStateDirectory)) (\_ -> pure ())) >>= either (assertFailure . show) pure
          configureBuild policy context
          let handlers = policyRuntimeHandlers policy
              snapshot = RiverRuntimeSnapshot emptyRiverInventory (InputUnavailable []) []
          ( do
              submitExternal (policyIngress policy) (ExternalInput restart Nothing) >>= (@?= Accepted)
              void (prepareRiverManagePlan handlers snapshot)
              awaitPolicyReady policy
              void (prepareRiverManagePlan handlers snapshot)
              void (prepareRiverManagePlan handlers snapshot)
              readIORef checks >>= assertEqual "restart check ran once" 1
              policyValidatedTarget policy >>= (@?= Nothing)
              status <- policyBuildStatus policy >>= maybe (assertFailure "missing build status") pure
              field "state" status @?= Just (String "failed")
              case field "error" status of
                Just (String message) -> assertBool ("refusal recorded: " <> show message) ("restart refused:" `Text.isPrefixOf` message)
                other -> assertFailure ("expected refusal error, got " <> show other)
            )
            `finally` closePolicy policy
    , testCase "startup build starts on the first manage sequence, runs once, and coalesces with recompile" $
        lockedFixture "exit 0" $ \context@(BuildContext resources _ _ _) directory -> do
          writeScript (environment resources) ("#!/bin/sh\nfor arg do\ncase \"$arg\" in\nbuild) echo run >> '" <> directory </> "builds'; while [ ! -f '" <> directory </> "release' ]; do sleep 0.02; done; exit 0;;\nlist-bin) printf '%s\\n' '" <> directory </> "image'; exit 0;;\nesac\ndone\nexit 2\n")
          policy <- newPolicy (PolicyConfig [] [] Layout.Full [1 :: Int] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ())) >>= either (assertFailure . show) pure
          configureBuild policy context
          configureStartupBuild policy
          let handlers = policyRuntimeHandlers policy
              snapshot = RiverRuntimeSnapshot emptyRiverInventory (InputUnavailable []) []
          ( do
              threadDelay 20000
              doesFileExist (directory </> "builds") >>= assertBool "startup build waits for first manage" . not
              void (prepareRiverManagePlan handlers snapshot)
              await (doesFileExist (directory </> "builds"))
              -- A second manage sequence does not queue another startup build.
              void (prepareRiverManagePlan handlers snapshot)
              status <- policyBuildStatus policy >>= maybe (assertFailure "missing build status") pure
              field "state" status @?= Just (String "building")
              field "queued" status @?= Just Null
              -- An explicit restart during the startup build coalesces into generation 2.
              submitExternal (policyIngress policy) (ExternalInput restart Nothing) >>= (@?= Accepted)
              void (prepareRiverManagePlan handlers snapshot)
              writeFile (directory </> "release") ""
              awaitPolicyReady policy
              final <- policyBuildStatus policy >>= maybe (assertFailure "missing build status") pure
              (field "state" final, field "generation" final) @?= (Just (String "validated"), Just (Number 2))
              length . lines <$> readFile (directory </> "builds") >>= (@?= 2)
            )
            `finally` closePolicy policy
    , testCase "build records the delivery resources next to the candidate, including non-ASCII paths" $
        lockedFixture "exit 0" $ \(BuildContext resources _ config state) directory -> do
          let unicodeDir = directory </> "\12354"
              installed = resources{compiler = unicodeDir </> "ghc"}
          createDirectory unicodeDir
          target <- buildQuiet installed config state
          readCandidateResources (validatedPath target) >>= (@?= Just installed)
          names <- listDirectory state
          assertBool "resources sidecar does not match candidate* prefix" (not (any (\name -> "candidate" `isPrefixOf` name && "resources" `isPrefixOf` name) names))
    , testCase "policy build completion wakes the owner through a full command queue" $
        lockedFixture "exit 0" $ \context@(BuildContext resources _ _ _) directory -> do
          writeScript (environment resources) ("#!/bin/sh\nfor arg do\ncase \"$arg\" in\nbuild) touch '" <> directory </> "started'; while [ ! -f '" <> directory </> "release' ]; do sleep 0.02; done; exit 0;;\nlist-bin) printf '%s\\n' '" <> directory </> "image'; exit 0;;\nesac\ndone\nexit 2\n")
          policy <- newPolicy (PolicyConfig [] [] Layout.Full [1 :: Int] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ())) >>= either (assertFailure . show) pure
          configureBuild policy context
          let handlers = policyRuntimeHandlers policy
              ingress = policyIngress policy
              snapshot = RiverRuntimeSnapshot emptyRiverInventory (InputUnavailable []) []
          handle <- maybe (assertFailure "missing ingress") pure (riverExternalIngress handlers)
          let takeWake = isJust <$> atomically (tryTakeTMVar (ingressWake handle))
          ( do
              submitExternal ingress (ExternalInput restart Nothing) >>= (@?= Accepted)
              _ <- prepareRiverManagePlan handlers snapshot
              await (doesFileExist (directory </> "started"))
              mapM_ (\_ -> submitExternal ingress (ExternalInput (pure ()) Nothing)) [1 .. 256 :: Int]
              submitExternal ingress (ExternalInput (pure ()) Nothing) >>= (@?= Full)
              _ <- takeWake
              writeFile (directory </> "release") ""
              awaitPolicyReady policy
              await takeWake
            )
            `finally` closePolicy policy
    , testCase "a restart requested while a target is ready builds again instead of stopping" $
        lockedFixture "exit 0" $ \context _ -> do
          checks <- newIORef (0 :: Int)
          policy <- newPolicy (PolicyConfig [] [] Layout.Full [1 :: Int] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (\_ -> modifyIORef' checks (+ 1) >> pure (Right ())) (\_ -> pure ())) >>= either (assertFailure . show) pure
          configureBuild policy context
          let handlers = policyRuntimeHandlers policy
              snapshot = RiverRuntimeSnapshot emptyRiverInventory (InputUnavailable []) []
              manageAfter action = do
                submitExternal (policyIngress policy) (ExternalInput action Nothing) >>= (@?= Accepted)
                void (prepareRiverManagePlan handlers snapshot)
          ( do
              manageAfter restart
              awaitPolicyReady policy
              manageAfter restart
              readIORef checks >>= assertEqual "no restart check while the requested build runs" 0
              awaitPolicyReady policy
              manageAfter (pure ())
              readIORef checks >>= assertEqual "the next manage checks the new target" 1
            )
            `finally` closePolicy policy
    , testCase "existing user files do not open template resources" $
        fixture "exit 0" $ \(BuildContext resources _ config _) _ -> do
          generateQuiet resources config
          writeFile (config </> "Main.hs") "user content"
          generateQuiet resources{templates = "/missing/templates"} config
          readFile (config </> "Main.hs") >>= (@?= "user content")
    , testCase "an existing cabal.project follows the installed compiler and strips legacy seki archive paths" $
        fixture "exit 0" $ \(BuildContext resources _ config _) _ -> do
          let project = config </> "cabal.project"
              installed = resources{compiler = "/store/new-ghc/bin/ghc"}
          writeFile project "packages: . \"/store/old-seki-config-source/seki-0.1.0.0.tar.gz\" \"../mine/mine-1.0.tar.gz\"\nwith-compiler: /store/old-ghc/bin/ghc\noptimization: 1\n"
          generateQuiet installed config
          readFile project >>= (@?= "packages: . \"../mine/mine-1.0.tar.gz\"\nwith-compiler: /store/new-ghc/bin/ghc\noptimization: 1\n")
    , testCase "following the installed resources replaces cabal.project in one step and keeps its mode" $
        fixture "exit 0" $ \(BuildContext resources _ config _) _ -> do
          let project = config </> "cabal.project"
              old = "packages: . \"/store/old/seki-0.1.0.0.tar.gz\"\nwith-compiler: /store/old-ghc/bin/ghc\n"
          writeFile project old
          setFileMode project 0o644
          bracket (openFd project ReadOnly defaultFileFlags) closeFd $ \reader -> do
            generateQuiet resources{compiler = "/store/new-ghc/bin/ghc"} config
            fdRead reader 4096 >>= (@?= ByteString.Char8.pack old)
          readFile project >>= (@?= "packages: .\nwith-compiler: /store/new-ghc/bin/ghc\n")
          mode <- fileMode <$> getFileStatus project
          mode .&. 0o777 @?= 0o644
    , testCase "a cabal.project symlink stays a link, and its target follows the installed resources" $
        fixture "exit 0" $ \(BuildContext resources _ config _) directory -> do
          let project = config </> "cabal.project"
              target = directory </> "dotfiles" </> "cabal.project"
          createDirectory (directory </> "dotfiles")
          writeFile target "packages: . \"/store/old/seki-0.1.0.0.tar.gz\"\nwith-compiler: /store/old-ghc/bin/ghc\n"
          createSymbolicLink target project
          generateQuiet resources{compiler = "/store/new-ghc/bin/ghc"} config
          readSymbolicLink project >>= (@?= target)
          readFile target >>= (@?= "packages: .\nwith-compiler: /store/new-ghc/bin/ghc\n")
    , testCase "a cabal.project that names the installed resources stays byte for byte" $
        fixture "exit 0" $ \(BuildContext resources _ config _) _ -> do
          let project = config </> "cabal.project"
              installed = resources{compiler = "/store/ghc/bin/ghc"}
              current = "-- mine\npackages: .\nwith-compiler: /store/ghc/bin/ghc"
          writeFile project current
          generateQuiet installed config
          readFile project >>= (@?= current)
    , testCase "a with-compiler path to another kind of compiler stays" $
        fixture "exit 0" $ \(BuildContext resources _ config _) _ -> do
          let project = config </> "cabal.project"
              chosen = "with-compiler: /opt/compilers/ghc-9.10.3\n"
          writeFile project chosen
          generateQuiet resources{compiler = "/store/ghc/bin/ghc"} config
          readFile project >>= (@?= chosen)
    , testCase "the launcher's answer reads back as the resources it was rendered from" $
        parseResources (renderResources delivery) @?= Right delivery
    , testCase "an answer may carry lines that this seki does not know" $
        parseResources ("bash: warning: setlocale\nSEKI_CONFIG_DEFAULT=/store/seki/bin/seki-default\n" <> renderResources delivery) @?= Right delivery
    , testCase "an answer that lacks a resource names the missing variable" $
        parseResources (unlines (filter (not . isPrefixOf "SEKI_CONFIG_GHC=") (lines (renderResources delivery)))) @?= Left "SEKI_CONFIG_GHC must name an absolute installed resource"
    , testCase "an answer with a relative path is refused" $
        parseResources (renderResources delivery{templates = "share/templates"}) @?= Left "SEKI_CONFIG_TEMPLATES must name an absolute installed resource"
    , testCase "each build asks the launcher again and follows the delivery installed now" $
        lockedFixture "exit 0" $ \(BuildContext started _ config state) directory -> do
          let first = started{compiler = "/store/first-ghc/bin/ghc"}
              second = started{compiler = "/store/second-ghc/bin/ghc"}
              project = config </> "cabal.project"
              launcher = directory </> "launcher"
              projectFor resources = "packages: .\nwith-compiler: " <> compiler resources <> "\n"
          writeScript (directory </> "first-launcher") (answering first)
          writeScript (directory </> "second-launcher") (answering second)
          pointAt launcher (directory </> "first-launcher")
          writeFile project (projectFor started{compiler = "/store/started-ghc/bin/ghc"})
          session <- newBuildSessionQuiet (pure ()) (BuildContext started (Just (Right launcher)) config state)
          ( do
              requestBuild session
              awaitStatus session "validated" 1
              readFile project >>= (@?= projectFor first)
              pointAt launcher (directory </> "second-launcher")
              requestBuild session
              awaitStatus session "validated" 2
              readFile project >>= (@?= projectFor second)
              target <- awaitReady session
              readFile (validatedLog target) >>= assertBool "the build log names the compiler" . isPrefixOf "seki: building against /store/second-ghc/bin/ghc\n"
            )
            `finally` closeBuildSession session
    , testCase "a launcher that cannot answer leaves the build on the resources the session runs, and the build log says so" $
        lockedFixture "exit 0" $ \(BuildContext started _ config state) directory -> do
          let running = started{compiler = "/store/running-ghc/bin/ghc"}
              project = config </> "cabal.project"
              launcher = directory </> "launcher"
          writeScript launcher "#!/bin/sh\necho 'usage: seki [--check | --recompile | --restore FILE]' >&2\nexit 1\n"
          writeFile project "packages: .\nwith-compiler: /store/older-ghc/bin/ghc\n"
          session <- newBuildSessionQuiet (pure ()) (BuildContext running (Just (Right launcher)) config state)
          ( do
              requestBuild session
              target <- awaitReady session
              readFile project >>= (@?= "packages: .\nwith-compiler: /store/running-ghc/bin/ghc\n")
              logged <- lines <$> readFile (validatedLog target)
              take 1 logged @?= ["seki: building against /store/running-ghc/bin/ghc"]
              assertBool ("the log says why the build keeps the session's resources: " <> show (take 2 logged)) (any (isPrefixOf ("seki: cannot read the installed delivery through " <> launcher)) (take 2 logged))
            )
            `finally` closeBuildSession session
    , testCase "a launcher setting that is not an absolute path leaves builds on the resources the session runs, with a warning" $
        exclusiveFixture "exit 0" $ \(BuildContext started _ _ _) _ ->
          withVariables (("SEKI_CONFIG_LAUNCHER", "bin/seki") : resourceVariables started) $ do
            context <- installedContext >>= maybe (assertFailure "no build context") pure
            Resolution resources warning <- resolve context
            resources @?= started
            warning @?= Just ("SEKI_CONFIG_LAUNCHER must name an absolute installed resource; builds use " <> compiler started <> ", which this session runs")
    , testCase "a launcher that does not answer by its deadline is stopped and reaped" $
        lockedFixture "exit 0" $ \(BuildContext _ _ _ state) directory -> do
          let launcher = directory </> "hanging-launcher"
              pidFile = directory </> "launcher.pid"
          writeScript launcher ("#!/bin/sh\necho $$ > '" <> pidFile <> ".tmp' && mv '" <> pidFile <> ".tmp' '" <> pidFile <> "'\nexec sleep 600\n")
          outcome <- timeout 10000000 (try (installedResourcesMs 150 state launcher) :: IO (Either IOException Resources))
          case outcome of
            Just (Left e) -> assertBool ("the lookup ends with a deadline error: " <> show e) ("subprocess time/output limit exceeded" `isInfixOf` show e)
            other -> assertFailure ("expected a deadline error, got: " <> show other)
          pid <- takeWhile (/= '\n') <$> readFile pidFile
          doesPathExist ("/proc/" <> pid) >>= assertBool ("launcher " <> pid <> " is gone") . not
    , testCase "launcher invocation retries transient text-file-busy errors" $
        lockedFixture "exit 0" $ \(BuildContext started _ _ state) directory -> do
          let launcher = directory </> "busy-launcher"
          writeScript launcher (answering started)
          writer <- openFd launcher WriteOnly defaultFileFlags{cloexec = True}
          closed <- newIORef False
          let closeOnce = do
                already <- atomicModifyIORef' closed (True,)
                unless already (closeFd writer)
          ( do
              void (forkIO (threadDelay 15000 >> closeOnce))
              resources <- installedResourcesMs 3000 state launcher
              resources @?= started
            )
            `finally` closeOnce
    , testCase "a launcher that only repeats the asking session's variables has not answered" $
        exclusiveFixture "exit 0" $ \(BuildContext started _ config state) directory -> do
          let launcher = directory </> "launcher"
          writeScript launcher "#!/bin/sh\nenv | grep '^SEKI_CONFIG_'\n"
          session <- newBuildSessionQuiet (pure ()) (BuildContext started (Just (Right launcher)) config state)
          withVariables (resourceVariables started{compiler = "/store/echo-ghc/bin/ghc"}) $
            ( do
                requestBuild session
                target <- awaitReady session
                logged <- lines <$> readFile (validatedLog target)
                take 1 logged @?= ["seki: building against /compiler"]
                assertBool ("the log reports the launcher: " <> show (take 2 logged)) (any (isPrefixOf ("seki: cannot read the installed delivery through " <> launcher)) (take 2 logged))
            )
              `finally` closeBuildSession session
    , testCase "the status warns that the launcher cannot answer, before any build and after one" $
        lockedFixture "exit 0" $ \(BuildContext started _ config state) directory -> do
          let launcher = directory </> "missing-launcher"
              warned status = case field "warning" status of
                Just (String message) -> ("cannot read the installed delivery through " <> Text.pack launcher) `Text.isPrefixOf` message
                _ -> False
          wakes <- newIORef (0 :: Int)
          session <- newBuildSessionQuiet (modifyIORef' wakes (+ 1)) (BuildContext started (Just (Right launcher)) config state)
          ( do
              await (warned <$> buildStatus session)
              exe <- getExecutablePath
              idle <- buildStatus session
              (field "state" idle, field "generation" idle, field "active_image" idle)
                @?= (Just (String "idle"), Just (Number 0), Just (String (Text.pack exe)))
              await ((>= 1) <$> readIORef wakes)
              requestBuild session
              void (awaitReady session)
              buildStatus session >>= assertBool "the warning stays after the build" . warned
            )
            `finally` closeBuildSession session
    , testCase "the status warns while the session does not run the installed delivery, and not once it does" $
        lockedFixture "exit 0" $ \(BuildContext started _ config state) directory -> do
          let running = started{compiler = "/store/running-ghc/bin/ghc"}
              installed = started{compiler = "/store/installed-ghc/bin/ghc"}
              launcher = directory </> "launcher"
          writeScript (directory </> "installed-launcher") (answering installed)
          writeScript (directory </> "running-launcher") (answering running)
          pointAt launcher (directory </> "installed-launcher")
          session <- newBuildSessionQuiet (pure ()) (BuildContext running (Just (Right launcher)) config state)
          ( do
              await ((== Just (String "this session does not run the installed delivery (installed compiler /store/installed-ghc/bin/ghc, session compiler /store/running-ghc/bin/ghc); a recompile builds against the installed delivery")) . field "warning" <$> buildStatus session)
              pointAt launcher (directory </> "running-launcher")
              requestBuild session
              void (awaitReady session)
              buildStatus session >>= (@?= Just Null) . field "warning"
            )
            `finally` closeBuildSession session
    , testCase "a launcher answer that names a path outside ASCII reads back as that path" $
        lockedFixture "exit 0" $ \(BuildContext started _ _ state) directory -> do
          let launcher = directory </> "launcher"
              others = unlines (filter (not . isPrefixOf "SEKI_CONFIG_TEMPLATES=") (lines (renderResources started)))
          writeScript launcher ("#!/bin/sh\nd='" <> directory <> "'/\"$(printf '\\343\\201\\202')\"\nmkdir \"$d\"\ncat <<'ANSWER'\n" <> others <> "ANSWER\nprintf 'SEKI_CONFIG_TEMPLATES=%s\\n' \"$d\"\n")
          resources <- installedResources 30 state launcher
          doesDirectoryExist (templates resources) >>= assertBool ("the answer names the directory the launcher made: " <> show (templates resources))
    , testCase "a Cabal executable path outside ASCII is copied and validated" $
        lockedFixture "exit 0" $ \(BuildContext resources _ config state) directory -> do
          writeScript (environment resources) ("#!/bin/sh\nd='" <> directory <> "'/\"$(printf '\\343\\201\\202')\"\nfor arg do\ncase \"$arg\" in\nbuild) exit 0;;\nlist-bin) mkdir -p \"$d\"; cp '" <> directory </> "image' \"$d/image\"; printf '%s\\n' \"$d/image\"; exit 0;;\nesac\ndone\nexit 2\n")
          session <- newBuildSessionQuiet (pure ()) (BuildContext resources Nothing config state)
          (requestBuild session >> void (awaitReady session)) `finally` closeBuildSession session
    , testCase "worker validates immutable copy, reports full log and wakes the owner" $
        lockedFixture "exit 0" $ \context directory -> do
          wakes <- newIORef (0 :: Int)
          session <- newBuildSessionQuiet (modifyIORef' wakes (+ 1)) context
          ( do
              requestBuild session
              target <- awaitReady session
              validatedPath target /= directory </> "image" @? "candidate copied away from Cabal output"
              writeFile (directory </> "image") "overwritten"
              readFile (validatedPath target) >>= assertBool "immutable candidate retained" . (/= "overwritten")
              doesFileExist (validatedLog target) >>= assertBool "full disk log exists"
              await ((>= 2) <$> readIORef wakes)
            )
            `finally` closeBuildSession session
    , testCase "the cabal.config a build writes is private" $
        lockedFixture "exit 0" $ \context@(BuildContext _ _ _ state) _ -> do
          session <- newBuildSessionQuiet (pure ()) context
          (requestBuild session >> void (awaitReady session)) `finally` closeBuildSession session
          mode <- fileMode <$> getFileStatus (state </> "cabal.config")
          mode .&. 0o777 @?= 0o600
    , testCase "a successful build leaves no list-bin log" $
        lockedFixture "exit 0" $ \context@(BuildContext _ _ _ state) _ -> do
          session <- newBuildSessionQuiet (pure ()) context
          (requestBuild session >> void (awaitReady session)) `finally` closeBuildSession session
          listDirectory state >>= (@?= []) . filter ("list-bin" `isPrefixOf`)
    , testCase "a build keeps only the newest logs of each kind" $
        lockedFixture "exit 0" $ \context@(BuildContext _ _ _ state) _ -> do
          let old :: String -> Int -> FilePath
              old kind n = state </> (kind <> "1-" <> show n <> ".log")
              kinds = ["build", "list-bin", "resources"]
          mapM_ (\(kind, n) -> writeFile (old kind n) "" >> setFileTimes (old kind n) (fromIntegral n) (fromIntegral n)) [(kind, n) | kind <- kinds, n <- [1 .. 20 :: Int]]
          session <- newBuildSessionQuiet (pure ()) context
          target <- (requestBuild session >> awaitReady session) `finally` closeBuildSession session
          names <- listDirectory state
          let logsOf kind = sort [state </> name | name <- names, (kind <> "1-") `isPrefixOf` name]
          logsOf "build" @?= sort (map (old "build") [12 .. 20])
          doesFileExist (validatedLog target) >>= assertBool "the new build log stays"
          logsOf "list-bin" @?= sort (map (old "list-bin") [11 .. 20])
          logsOf "resources" @?= sort (map (old "resources") [11 .. 20])
    , testCase "a build prunes unreachable candidates and their resource records" $
        lockedFixture "exit 0" $ \context@(BuildContext _ _ _ state) _ -> do
          let profileCandidate = state </> "candidate-profile"
              staleWithRecord = state </> "candidate-stale1"
              staleWithoutRecord = state </> "candidate-stale2"
              orphanRecord = state </> "resources-candidate-orphan"
              resourcesLog = state </> "resources1-0.log"
              sessionLog = state </> "session.log"
          mapM_ (`writeFile` "") [profileCandidate, candidateResourcesPath profileCandidate, staleWithRecord, candidateResourcesPath staleWithRecord, staleWithoutRecord, orphanRecord, resourcesLog, sessionLog]
          createSymbolicLink profileCandidate (state </> "profile")
          session <- newBuildSessionQuiet (pure ()) context
          target <- (requestBuild session >> awaitReady session) `finally` closeBuildSession session
          names <- sort <$> listDirectory state
          let candidateEntries = filter (\name -> "candidate" `isPrefixOf` name || "resources-candidate" `isPrefixOf` name) names
              newName = takeFileName (validatedPath target)
          candidateEntries @?= sort ["candidate-profile", "resources-candidate-profile", newName, "resources-" <> newName]
          doesFileExist resourcesLog >>= assertBool "resources log stays"
          doesFileExist sessionLog >>= assertBool "unrelated state file stays"
    , testCase "candidate pruning keeps the running session image and relative profile targets" $
        fixture "exit 0" $ \(BuildContext _ _ _ state) directory -> do
          let stateLink = directory </> "state-link"
              profileCandidate = state </> "candidate-profile"
              runningCandidate = state </> "candidate-running"
              validatedCandidate = state </> "candidate-new"
              staleCandidate = state </> "candidate-stale"
              orphanRecord = state </> "resources-candidate-orphan"
          createSymbolicLink state stateLink
          mapM_
            (\p -> writeFile p "" >> writeFile (candidateResourcesPath p) "")
            [profileCandidate, runningCandidate, validatedCandidate, staleCandidate]
          writeFile orphanRecord ""
          createSymbolicLink "candidate-profile" (state </> "profile")
          pruneCandidates stateLink [runningCandidate, stateLink </> "candidate-new"]
          names <- sort <$> listDirectory state
          let candidateEntries = filter (\name -> "candidate" `isPrefixOf` name || "resources-candidate" `isPrefixOf` name) names
          candidateEntries
            @?= sort
              [ "candidate-new"
              , "candidate-profile"
              , "candidate-running"
              , "resources-candidate-new"
              , "resources-candidate-profile"
              , "resources-candidate-running"
              ]
    , testCase "a failed candidate check removes its unvalidated copy" $
        lockedFixture "exit 78" $ \context@(BuildContext _ _ _ state) _ -> do
          session <- newBuildSessionQuiet (pure ()) context
          ( do
              requestBuild session
              awaitStatus session "failed" 1
            )
            `finally` closeBuildSession session
          names <- listDirectory state
          filter (\name -> "candidate" `isPrefixOf` name || "resources-candidate" `isPrefixOf` name) names @?= []
    , testCase "compile success and invalid checker never become ready" $
        lockedFixture "exit 78" $ \context _ -> do
          session <- newBuildSessionQuiet (pure ()) context
          ( do
              requestBuild session
              awaitStatus session "failed" 1
              readyTarget session >>= (@?= Nothing)
            )
            `finally` closeBuildSession session
    , testCase "the status reports a compiler diagnostic in the characters the compiler wrote" $
        lockedFixture "exit 0" $ \(BuildContext resources _ config state) _ -> do
          writeScript (environment resources) "#!/bin/sh\nprintf '\\342\\200\\242 Couldn\\342\\200\\231t match\\n' >&2\nexit 1\n"
          session <- newBuildSessionQuiet (pure ()) (BuildContext resources Nothing config state)
          ( do
              requestBuild session
              awaitStatus session "failed" 1
              status <- buildStatus session
              case field "error" status of
                Just (String message) -> assertBool ("the error keeps the diagnostic: " <> show message) ("\8226 Couldn\8217t match" `Text.isInfixOf` message)
                other -> assertFailure ("expected an error message, got " <> show other)
            )
            `finally` closeBuildSession session
    , testCase "diagnostic write failure does not abort the owner or future builds" $
        exclusiveFixture "exit 78" $ \context directory -> do
          session <- newBuildSession (pure ()) context
          ( do
              bracket (dup (Fd 2)) closeFd $ \saved -> do
                bracket (openFd "/dev/full" WriteOnly defaultFileFlags) closeFd $ \full ->
                  ( do
                      void (dupTo full (Fd 2))
                      requestBuild session
                      awaitStatus session "failed" 1
                      requestBuild session
                      awaitStatus session "failed" 2
                  )
                    `finally` void (dupTo saved (Fd 2))
                readyTarget session >>= (@?= Nothing)
                writeScript (directory </> "image") "#!/bin/sh\nexit 0\n"
                bracket (openFd "/dev/null" WriteOnly defaultFileFlags) closeFd $ \devNull ->
                  ( do
                      void (dupTo devNull (Fd 2))
                      requestBuild session
                      void (awaitReady session)
                  )
                    `finally` void (dupTo saved (Fd 2))
            )
            `finally` closeBuildSession session
    , testCase "validated promotion precedes exec and immediate failure rolls back" $
        lockedFixture "exit 0" $ \(BuildContext resources _ config state) directory -> do
          target <- buildQuiet resources config state
          let profile = directory </> "profile"
              old = directory </> "old-image"
              saved = directory </> "saved-state"
              launch =
                Launch
                  { launchFirstTarget = Left XdgRuntimeDirMissing
                  , launchReconnectTarget = Left XdgRuntimeDirMissing
                  , launchTarget = Right profile
                  , launchStateDir = Right directory
                  , launchExec = \path args _ -> do
                      path @?= profile
                      args @?= ["--restore", saved]
                      readSymbolicLink profile >>= (@?= validatedPath target)
                      readFile saved >>= (@?= "serialized before promotion")
                      throwIO (userError "injected exec failure")
                  }
          writeFile old "old"
          writeFile saved "serialized before promotion"
          createSymbolicLink old profile
          _ <- execValidatedRestart launch target saved
          readSymbolicLink profile >>= (@?= old)
    , testCase "a restart hands the next image the resources its candidate was built from" $
        exclusiveFixture "exit 0" $ \(BuildContext started _ config state) directory -> do
          let installedEnvironment = directory </> "installed-environment"
              installedTemplates = directory </> "installed-templates"
              installed = Resources "/store/installed/ghc" "/store/installed/cabal" installedEnvironment installedTemplates
          createSymbolicLink (environment started) installedEnvironment
          createSymbolicLink (templates started) installedTemplates
          target <- buildQuiet installed config state
          handed <- newIORef []
          let launch =
                Launch
                  { launchFirstTarget = Left XdgRuntimeDirMissing
                  , launchReconnectTarget = Left XdgRuntimeDirMissing
                  , launchTarget = Right (directory </> "profile")
                  , launchStateDir = Right directory
                  , launchExec = \_ _ env -> writeIORef handed env >> throwIO (userError "injected exec failure")
                  }
          _ <-
            withVariables
              ( ("SEKI_CONFIG_LAUNCHER", "/installed/bin/seki")
                  : ("SEKI_CONFIG_DEFAULT", "/store/old/bin/seki-default")
                  : ("SEKI_CONFIG_ARCHIVE", "/store/old/seki-0.1.0.0.tar.gz")
                  : ("SEKI_CONFIG_CABAL_CONFIG", "/store/old/cabal.config")
                  : resourceVariables started
              )
              (execValidatedRestart launch target (directory </> "saved"))
          env <- readIORef handed
          sort [variable | variable@(name, _) <- env, "SEKI_CONFIG_" `isPrefixOf` name]
            @?= sort (("SEKI_CONFIG_LAUNCHER", "/installed/bin/seki") : resourceVariables installed)
    , testCase "a checked replacement does not depend on the old executable still existing" $
        lockedFixture "exit 0" $ \(BuildContext resources _ config state) directory -> do
          target <- buildQuiet resources config state
          let old = directory </> "missing-old-image"
              launch =
                Launch
                  { launchFirstTarget = Right (UnixSocketPath "/unused")
                  , launchReconnectTarget = Right (UnixSocketPath "/unused")
                  , launchTarget = Right old
                  , launchStateDir = Right directory
                  , launchExec = \_ _ _ -> throwIO (userError "must not exec during preflight")
                  }
          checkRestartTarget launch RecordedTarget >>= (@?= Left (TargetMissing old))
          checkRestartTarget launch (CheckedTarget target) >>= (@?= Right ())
          doesPathExist (validatedProfile target) >>= (@?= False)
    , testCase "direct fallback promotes canonical profile and removes it on exec failure" $
        lockedFixture "exit 0" $ \(BuildContext resources _ config state) directory -> do
          target <- buildQuiet resources config state
          let raw = directory </> "raw-default"
              profile = directory </> "profile"
              launch =
                Launch
                  { launchFirstTarget = Left XdgRuntimeDirMissing
                  , launchReconnectTarget = Left XdgRuntimeDirMissing
                  , launchTarget = Right raw
                  , launchStateDir = Right directory
                  , launchExec = \path _ _ -> do
                      path @?= profile
                      readSymbolicLink profile >>= (@?= validatedPath target)
                      throwIO (userError "injected fallback exec failure")
                  }
          writeFile raw "raw default stays intact"
          _ <- execValidatedRestart launch target (directory </> "saved")
          doesPathExist profile >>= (@?= False)
          readFile raw >>= (@?= "raw default stays intact")
    , testCase "close cancels and reaps held compiler process group" $
        lockedFixture "exit 0" $ \(BuildContext resources _ config state) directory -> do
          writeScript (environment resources) ("#!/bin/sh\necho started >> '" <> directory </> "started'\nwhile [ ! -f '" <> directory </> "release' ]; do sleep 0.02; done\ntouch '" <> directory </> "escaped'\n")
          wakes <- newIORef (0 :: Int)
          session <- newBuildSessionQuiet (modifyIORef' wakes (+ 1)) (BuildContext resources Nothing config state)
          ( do
              requestBuild session
              await (doesFileExist (directory </> "started"))
              held <- buildStatus session
              assertEqual "held build state" (Just (String "building")) (field "state" held)
              assertBool "held build shows its log path" (maybe False isString (field "log_path" held))
              readIORef wakes >>= assertEqual "owner woken for the log path" 1
            )
            `finally` closeBuildSession session
          closeBuildSession session
          requestBuild session
          writeFile (directory </> "release") ""
          threadDelay 30000
          doesFileExist (directory </> "escaped") >>= (@?= False)
          readFile (directory </> "started") >>= assertEqual "closed session starts no compiler" "started\n"
    ]
 where
  lockedFixture check body = withProcessShared lock (fixture check body)
  exclusiveFixture check body = withProcessExclusive lock (fixture check body)
  generateQuiet = generateWith silentBuildOutput
  buildQuiet = buildWith silentBuildOutput
  newBuildSessionQuiet = newBuildSessionWith silentBuildOutput

delivery :: Resources
delivery = Resources "/store/ghc/bin/ghc" "/store/cabal/bin/cabal" "/store/env/bin/seki-config-env" "/store/templates"

fixture :: String -> (BuildContext -> FilePath -> IO ()) -> IO ()
fixture check body = withSystemTempDirectory "seki-build-test" $ \directory -> do
  let wrapper = directory </> "environment"
      image = directory </> "image"
      templatesPath = directory </> "templates"
  createDirectory templatesPath
  mapM_ (\name -> writeFile (templatesPath </> name) "") ["Main.hs", "seki-user.cabal", "cabal.project"]
  writeScript image ("#!/bin/sh\n" <> check <> "\n")
  writeScript wrapper ("#!/bin/sh\nfor arg do\ncase \"$arg\" in\nbuild) echo compiler-output; exit 0;;\nlist-bin) printf '%s\\n' '" <> image <> "'; exit 0;;\nesac\ndone\nexit 2\n")
  body (BuildContext (Resources "/compiler" "/cabal" wrapper templatesPath) Nothing directory directory) directory

answering :: Resources -> String
answering resources = "#!/bin/sh\n[ \"$1\" = --resources ] || exit 64\ncat <<'ANSWER'\n" <> renderResources resources <> "ANSWER\n"

writeScript :: FilePath -> String -> IO ()
writeScript path script = do
  let temporary = path <> ".tmp"
  bytes <- pathBytes script
  ( bracket
      (openFd temporary WriteOnly defaultFileFlags{creat = Just 0o700, trunc = True, cloexec = True})
      closeFd
      (`writeAll` bytes)
      >> setFileMode temporary 0o700
      >> renameFile temporary path
    )
    `onException` void (try @IOException (removeFile temporary))
 where
  writeAll fd bs = unless (BS.null bs) $ do
    written <- fdWrite fd bs
    writeAll fd (BS.drop (fromIntegral written) bs)

pointAt :: FilePath -> FilePath -> IO ()
pointAt link target = createSymbolicLink target (link <> ".next") >> renameFile (link <> ".next") link

withVariables :: [(String, String)] -> IO a -> IO a
withVariables variables action =
  bracket
    (mapM (\(k, _) -> (k,) <$> lookupEnv k) variables)
    (mapM_ (\(k, v) -> maybe (unsetEnv k) (setEnv k) v))
    (const (mapM_ (uncurry setEnv) variables >> action))

awaitReady :: BuildSession -> IO ValidatedTarget
awaitReady session = do
  result <- timeout 10000000 loop
  case result of
    Just target -> pure target
    Nothing -> do
      status <- buildStatus session
      assertFailure ("timed out waiting for validated target; build status: " <> show status)
 where
  loop =
    readyTarget session >>= \case
      Just target -> pure target
      Nothing -> do
        status <- buildStatus session
        when (field "state" status == Just (String "failed")) $
          assertFailure ("build failed while waiting for validated target: " <> describeBuildFailure status)
        threadDelay 1000
        loop

awaitPolicyReady :: Policy i l -> IO ()
awaitPolicyReady policy = do
  result <- timeout 10000000 loop
  case result of
    Just () -> pure ()
    Nothing -> do
      status <- policyBuildStatus policy
      assertFailure ("timed out waiting for policy validated target; build status: " <> show status)
 where
  loop =
    policyValidatedTarget policy >>= \case
      Just _ -> pure ()
      Nothing -> do
        status <- policyBuildStatus policy
        case status of
          Just s
            | field "state" s == Just (String "failed") ->
                assertFailure ("build failed while waiting for policy validated target: " <> describeBuildFailure s)
          _ -> threadDelay 1000 >> loop

awaitStatus :: BuildSession -> String -> Integer -> IO ()
awaitStatus session state generation = do
  result <- timeout 10000000 loop
  case result of
    Just () -> pure ()
    Nothing -> do
      actual <- buildStatus session
      assertFailure ("timed out waiting for build status (" <> state <> ", generation " <> show generation <> "); last status: " <> show actual)
 where
  loop = do
    actual <- buildStatus session
    if field "state" actual == Just (String (Text.pack state)) && field "generation" actual == Just (Number (fromInteger generation))
      then pure ()
      else do
        when (state == "validated" && field "state" actual == Just (String "failed") && field "generation" actual == Just (Number (fromInteger generation))) $
          assertFailure ("build generation " <> show generation <> " failed while waiting for validated status: " <> describeBuildFailure actual)
        threadDelay 1000
        loop

describeBuildFailure :: Value -> String
describeBuildFailure status = case field "error" status of
  Just (String message) -> Text.unpack message
  other -> show other <> " (status: " <> show status <> ")"

field :: KeyMap.Key -> Value -> Maybe Value
field name = \case
  Object fields -> KeyMap.lookup name fields
  _ -> Nothing

isString :: Value -> Bool
isString = \case
  String _ -> True
  _ -> False

await :: IO Bool -> IO ()
await predicate = do
  result <- timeout 10000000 loop
  result @?= Just ()
 where
  loop = predicate >>= \ready -> if ready then pure () else threadDelay 1000 >> loop
