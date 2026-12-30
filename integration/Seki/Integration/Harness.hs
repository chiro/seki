{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Integration.Harness (
  mainWith,
  installSigTermHandler,
  installSigTermHandlerFor,
  ScenarioTier (..),
  ScenarioResult (..),
  runParallel,
  runScenario,
  selectShard,
  DisplayNames (..),
  requireExecutables,
  createPrivateDirectory,
  prepareFixtureDirectories,
  loggingStub,
  writeExecutable,
  fixtureEnvironment,
  withUnixListener,
  ManagedProcess,
  startManagedProcess,
  withPrivateDbus,
  withSekictlSubscription,
  prepareFcitxEnvironment,
  preflightFootIme,
  withFcitxVirtualKeyboardOwner,
  commitMozcText,
  withImeFootProbe,
  queryX11FocusedWindowName,
  waitForProcessWithTimeout,
  renderManagedProcessLogs,
  managedProcessPid,
  processArguments,
  waitForRestoreExec,
  assertNoProcessPreload,
  stopManagedProcess,
  riverArguments,
  waitForRiverInit,
  requireRight,
  waitForRuntimeExit,
  requireRuntimeExit,
  assertEqual,
  announce,
  runProcessCapture,
  runProcessCaptureWithin,
  runProcessOutcome,
  runInputDriver,
  modKeys,
  modShiftKeys,
  shellQuote,
  waitUntil,
  waitUntilEvery,
  assertionTimeoutMicroseconds,
  pollIntervalMicroseconds,
  waitForMVar,
  failIntegration,
  requireSetting,
  IntegrationFailure,
  socketQueuedBytes,
  ipcSocketIn,
  connectUnix,
  bufferedLine,
  bufferedLineWithoutDeadline,
  appliedRevision,
  withSnapshotPump,
  module Seki.Integration.Snapshot,
) where

import Control.Concurrent (ThreadId, forkFinally, forkIO, killThread, myThreadId, threadDelay, throwTo)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (
  MVar,
  isEmptyMVar,
  modifyMVar,
  newEmptyMVar,
  newMVar,
  putMVar,
  readMVar,
  withMVar,
 )
import Control.Exception (
  AsyncException (UserInterrupt),
  Exception,
  IOException,
  SomeAsyncException,
  SomeException,
  bracket,
  catch,
  displayException,
  finally,
  fromException,
  onException,
  throwIO,
  try,
 )
import Control.Monad (filterM, forM, forM_, forever, replicateM, unless, void, when, (>=>))
import Data.Aeson (FromJSON (parseJSON), eitherDecodeStrict', withObject, (.:))
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as ByteString8
import Data.Char (ord)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (intercalate, isPrefixOf, nub, sort, sortOn)
import Data.Maybe (fromMaybe, isJust)
import Data.Ord (Down (..))
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TextEncoding
import Data.Word (Word16, Word32, Word64)
import Foreign.C.Types (CInt (..), CULong (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peekByteOff)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (getNumProcessors)
import Network.Socket (
  Family (AF_UNIX),
  SockAddr (SockAddrUnix),
  Socket,
  SocketType (Stream),
  accept,
  bind,
  close,
  connect,
  defaultProtocol,
  listen,
  socket,
  socketToHandle,
  withFdSocket,
 )
import Network.Socket.ByteString qualified as SocketByteString
import Seki.Integration.Snapshot
import Seki.Internal.Core.Action (kill, spawn)
import Seki.Internal.Core.ManageHook (idHook)
import Seki.Internal.Core.Scene (SceneStyle (..), defaultSceneStyle)
import Seki.Internal.Core.StackSet qualified as StackSet
import Seki.Internal.Core.State (CoreState (..), Workspaces (..))
import Seki.Internal.Layout.Full (Full (..))
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Run.IPCSchema (maxLineBytes)
import Seki.Run.Inventory (
  RiverInventory,
  RiverOutputState (..),
  RiverRectangle (..),
  RiverSize (..),
  RiverWindowState (..),
  riverInventoryOutputs,
  riverInventoryWindows,
  riverOutputRectangle,
 )
import Seki.Run.Policy (Policy, PolicyConfig (..), newPolicy, policyRuntimeHandlers, readPolicyState)
import Seki.Run.Runtime (
  RiverExit (..),
  RiverKeyBindingState (..),
  RiverRuntimeError,
  RiverSeatBindings (..),
  RiverSession,
  openRiverSessionAt,
  readRiverInventory,
  readRiverSeatBindings,
  riverWaylandSession,
  runRiverSession,
 )
import Seki.Run.Startup (readWaylandGlobalCatalog)
import Seki.Run.Xkb (RiverKeyBinding (..))
import Seki.Wire.Connection.ObjectTable (defaultObjectLimit)
import Seki.Wire.Connection.ObjectTable qualified as ObjectTable
import Seki.Wire.Connection.Registry (
  announcedGlobalInterface,
  announcedGlobals,
 )
import Seki.Wire.Transport (ConnectionTarget (UnixSocketPath))
import Seki.Wire.Types (mkObjectId)
import System.Directory (
  canonicalizePath,
  createDirectory,
  doesFileExist,
  doesPathExist,
  findExecutable,
  getCurrentDirectory,
  removeFile,
  renameFile,
 )
import System.Environment (
  getArgs,
  getEnvironment,
  getExecutablePath,
  lookupEnv,
 )
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath (splitSearchPath, takeDirectory, (</>))
import System.IO (
  BufferMode (LineBuffering, NoBuffering),
  Handle,
  IOMode (ReadWriteMode),
  hClose,
  hGetLine,
  hPutStrLn,
  hSetBinaryMode,
  hSetBuffering,
  stderr,
  stdin,
  stdout,
 )
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.Signals (
  Handler (Catch),
  Signal,
  installHandler,
  sigKILL,
  sigTERM,
  signalProcessGroup,
 )
import System.Process (
  CreateProcess (..),
  ProcessHandle,
  StdStream (CreatePipe),
  createProcess,
  getPid,
  getProcessExitCode,
  proc,
 )
import System.Timeout (timeout)
import Text.Printf (printf)
import Text.Read (readMaybe)

data IntegrationFailure = IntegrationFailure String
  deriving (Show)

instance Exception IntegrationFailure

data DisplayNames = DisplayNames
  { nestedWaylandDisplay :: FilePath
  , nestedXDisplay :: Maybe String
  }
  deriving (Eq, Show)

data BoundedLog = BoundedLog
  { boundedLogLabel :: String
  , boundedLogBytes :: IORef ByteString
  , boundedLogFinished :: MVar ()
  }

data ManagedProcess = ManagedProcess
  { managedProcessStdin :: Maybe Handle
  , managedProcessHandle :: ProcessHandle
  , managedProcessStdout :: BoundedLog
  , managedProcessStderr :: BoundedLog
  }

managedProcessPid :: ManagedProcess -> IO (Maybe Int)
managedProcessPid process = fmap fromIntegral <$> getPid (managedProcessHandle process)

assertNoProcessPreload :: String -> ManagedProcess -> IO ()
assertNoProcessPreload label process = do
  pid <- managedProcessPid process >>= maybe (failIntegration (label <> " PID missing")) pure
  environment <- ByteString.readFile ("/proc/" <> show pid <> "/environ")
  assertEqual (label <> " has no inherited preload") [] (filter (ByteString8.isPrefixOf "LD_PRELOAD=") (ByteString.split 0 environment))
  announce (label <> " exec environment has no LD_PRELOAD")

data ProbeSize = ProbeSize
  { probeRows :: Int
  , probeColumns :: Int
  , probePixelWidth :: Int
  , probePixelHeight :: Int
  }
  deriving (Eq, Show)

data TerminalProbeMode
  = PlainTerminalProbe
  | ImeTerminalProbe
  deriving (Eq, Show)

data RuntimeObservation = RuntimeObservation
  { observationInventory :: RiverInventory
  , observationSeats :: [RiverSeatBindings]
  }
  deriving (Eq, Show)

data RiverFixture = RiverFixture
  { fixtureClientEnvironment :: [(String, String)]
  , fixtureExecutable :: FilePath
  , fixtureProbeListener :: Socket
  , fixtureProbeSocketPath :: FilePath
  , fixtureTerminalProcess :: MVar ManagedProcess
  , fixturePolicy :: Policy String Full
  , fixtureRiverSession :: RiverSession
  , fixtureSessionResult :: MVar (Either RiverRuntimeError RiverExit)
  }

newtype WlrRandrOutput = WlrRandrOutput
  { wlrRandrOutputName :: String
  }
  deriving (Eq, Show)

instance FromJSON WlrRandrOutput where
  parseJSON = withObject "wlr-randr output" $ \objectValue ->
    WlrRandrOutput <$> objectValue .: "name"

logLimit :: Int
logLimit = 64 * 1024

pollIntervalMicroseconds :: Int
pollIntervalMicroseconds = 5 * 1000

startupTimeoutMicroseconds :: Int
startupTimeoutMicroseconds = 10 * 1000 * 1000

assertionTimeoutMicroseconds :: Int
assertionTimeoutMicroseconds = 10 * 1000 * 1000

foreign import ccall unsafe "ioctl"
  c_ioctl :: CInt -> CULong -> Ptr () -> IO CInt

ipcSocketIn :: FilePath -> FilePath
ipcSocketIn runtime = runtime </> "seki" </> "ipc.sock"

connectUnix :: FilePath -> IO Socket
connectUnix path = do
  client <- socket AF_UNIX Stream defaultProtocol
  connect client (SockAddrUnix path) `onException` close client
  pure client

bufferedLine :: Socket -> IO (IO ByteString)
bufferedLine client = do
  readLine <- bufferedLineWithoutDeadline client
  pure (timeout assertionTimeoutMicroseconds readLine >>= maybe (failIntegration "timed out waiting for an IPC line") pure)

bufferedLineWithoutDeadline :: Socket -> IO (IO ByteString)
bufferedLineWithoutDeadline client = do
  pending <- newIORef ByteString.empty
  let readOne = do
        bytes <- readIORef pending
        case ByteString.elemIndex 10 bytes of
          Just n -> do
            writeIORef pending (ByteString.drop (n + 1) bytes)
            pure (ByteString.take n bytes)
          Nothing | ByteString.length bytes > maxLineBytes -> failIntegration "oversized response"
          Nothing -> do
            chunk <- SocketByteString.recv client 4096
            if ByteString.null chunk then failIntegration "unexpected IPC disconnect" else writeIORef pending (bytes <> chunk) >> readOne
  pure readOne

appliedRevision :: ByteString -> IO Integer
appliedRevision bytes = do
  value <- requireRight "command JSON" (eitherDecodeStrict' bytes)
  requireRight "application revision" (parseEither (withObject "envelope" (\o -> o .: "result" >>= withObject "result" (.: "revision"))) value)

withSnapshotPump :: IO ByteString -> (IO (Either String (Word64, Snapshot)) -> IO value) -> IO value
withSnapshotPump readLine body = do
  arrivals <- newChan
  let pump = do
        line <- readLine
        received <- getMonotonicTimeNSec
        writeChan arrivals ((received,) <$> replySnapshot line)
        pump
  bracket (forkFinally pump (either (writeChan arrivals . Left . displayException) pure)) killThread (\_ -> body (readChan arrivals))

socketQueuedBytes :: Socket -> IO Int
socketQueuedBytes client = withFdSocket client $ \fd -> allocaBytes 4 $ \pointer -> do
  result <- c_ioctl fd 0x541B (castPtr pointer)
  when (result /= 0) (failIntegration "FIONREAD failed")
  fromIntegral <$> (peekByteOff pointer 0 :: IO CInt)

processArguments :: Int -> IO [String]
processArguments pid = map ByteString8.unpack . filter (not . ByteString.null) . ByteString.split 0 <$> ByteString.readFile ("/proc/" <> show pid <> "/cmdline")

waitForRestoreExec :: Int -> IO ()
waitForRestoreExec pid = void (waitUntil "seki execs itself with --restore" assertionTimeoutMicroseconds (processArguments pid) (elem "--restore"))

data ScenarioTier
  = FunctionalTier
  | SerialTier
  deriving (Eq, Show)

data ScenarioResult = ScenarioResult
  { resultIndex :: Int
  , resultName :: String
  , resultTier :: ScenarioTier
  , resultPassed :: Bool
  , resultDurationNs :: Word64
  }
  deriving (Eq, Show)

newtype RunnerOptions = RunnerOptions
  { runnerJobs :: Maybe Int
  }
  deriving (Eq, Show)

serialScenarios :: [String]
serialScenarios =
  [ "m3-external-wake"
  , "m3-ipc-boundary"
  , "m3-ipc-perf"
  , "m3-input-perf"
  , "m3-scratchpad-perf"
  ]

scenarioTier :: String -> ScenarioTier
scenarioTier name
  | name `elem` serialScenarios = SerialTier
  | otherwise = FunctionalTier

installSigTermHandler :: IO ()
installSigTermHandler = myThreadId >>= void . installSigTermHandlerFor

installSigTermHandlerFor :: ThreadId -> IO Handler
installSigTermHandlerFor thread = do
  delivered <- newIORef False
  installHandler
    sigTERM
    ( Catch $ do
        alreadyDelivered <- atomicModifyIORef' delivered (True,)
        unless alreadyDelivered (throwTo thread UserInterrupt)
    )
    Nothing

mainWith :: [(String, IO ())] -> IO ()
mainWith additionalScenarios = do
  getArgs >>= \case
    ["--river-init", socketPath] -> riverInitHelper socketPath
    ["--terminal-probe", socketPath] -> terminalProbe PlainTerminalProbe socketPath
    ["--ime-terminal-probe", socketPath] -> terminalProbe ImeTerminalProbe socketPath
    arguments -> case parseRunnerOptions arguments of
      Right options -> integrationMain options additionalScenarios
      Left message -> do
        hPutStrLn stderr ("seki-integration: " <> message)
        exitFailure

parseRunnerOptions :: [String] -> Either String RunnerOptions
parseRunnerOptions = go (RunnerOptions Nothing)
 where
  go options [] = Right options
  go options ("--jobs" : value : rest) = parsePositiveInt "--jobs" value >>= \n -> go options{runnerJobs = Just n} rest
  go options ("-j" : value : rest) = parsePositiveInt "-j" value >>= \n -> go options{runnerJobs = Just n} rest
  go options (arg : rest)
    | Just value <- wordsPrefix "--jobs=" arg = parsePositiveInt "--jobs" value >>= \n -> go options{runnerJobs = Just n} rest
    | Just value <- wordsPrefix "-j" arg, not (null value) = parsePositiveInt "-j" value >>= \n -> go options{runnerJobs = Just n} rest
    | otherwise = Left ("unsupported arguments: " <> show (arg : rest))

parsePositiveInt :: String -> String -> Either String Int
parsePositiveInt source raw =
  case reads (trimAscii raw) of
    [(n, "")] | n >= 1 -> Right n
    _ -> Left (source <> " must be a positive integer, got: " <> show raw)

resolveJobs :: Maybe Int -> IO Int
resolveJobs (Just jobs) = pure jobs
resolveJobs Nothing =
  lookupEnv "SEKI_INTEGRATION_JOBS" >>= \case
    Nothing -> defaultParallelJobs
    Just raw | null (trimAscii raw) -> defaultParallelJobs
    Just raw -> either failIntegration pure (parsePositiveInt "SEKI_INTEGRATION_JOBS" raw)

defaultParallelJobs :: IO Int
defaultParallelJobs = max 1 . min 4 <$> getNumProcessors

integrationMain :: RunnerOptions -> [(String, IO ())] -> IO ()
integrationMain options additionalScenarios = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  enabled <- lookupEnv "SEKI_RUN_INTEGRATION"
  if enabled /= Just "1"
    then putStrLn "seki-integration: real-river suite disabled (set SEKI_RUN_INTEGRATION=1 to enable)"
    else do
      jobs <- resolveJobs (runnerJobs options)
      selection <- lookupEnv "SEKI_INTEGRATION_SCENARIOS"
      shard <- lookupEnv "SEKI_INTEGRATION_SHARD"
      selected <-
        either failIntegration pure . (selectScenarios selection >=> selectShard shard) $
          [ ("native-wayland-full", runNativeWaylandFull)
          , ("two-output-full", runTwoOutputFull)
          , ("xwayland", runXwayland)
          , ("fcitx5-mozc", runFcitx5Mozc)
          ]
            <> additionalScenarios
      manifest <- lookupEnv "SEKI_INTEGRATION_MANIFEST"
      initializeManifest manifest
      outputLock <- newMVar ()
      let indexed = zip [0 :: Int ..] selected
          functional = [item | item@(_, (name, _)) <- indexed, scenarioTier name == FunctionalTier]
          serial = [item | item@(_, (name, _)) <- indexed, scenarioTier name == SerialTier]
          effectiveJobs = if null functional then 1 else min jobs (length functional)
      suiteStarted <- getMonotonicTimeNSec
      functionalResults <-
        runParallel effectiveJobs functional $ \(index, (name, action)) ->
          runScenario outputLock FunctionalTier index name action
      serialResults <-
        forM serial $ \(index, (name, action)) ->
          runScenario outputLock SerialTier index name action
      suiteEnded <- getMonotonicTimeNSec
      let allResults = sortOn resultIndex (functionalResults <> serialResults)
      writeManifest manifest allResults
      printTimingSummary outputLock jobs (suiteEnded - suiteStarted) allResults
      unless (all resultPassed allResults) exitFailure

runParallel :: Int -> [a] -> (a -> IO b) -> IO [b]
runParallel _ [] _ = pure []
runParallel workerLimit items action
  | workerLimit <= 1 = forM items action
  | otherwise = do
      queue <- newMVar items
      results <- newMVar []
      let workerCount = min workerLimit (length items)
          worker =
            modifyMVar queue (\case [] -> pure ([], Nothing); next : rest -> pure (rest, Just next)) >>= \case
              Nothing -> pure ()
              Just item -> do
                result <- action item
                modifyMVar results (\done -> pure (result : done, ()))
                worker
          startWorkers = replicateM workerCount $ do
            done <- newEmptyMVar
            tid <- forkFinally worker (putMVar done)
            pure (tid, done)
          stopWorkers workers = do
            _ <- modifyMVar queue (const (pure ([], ())))
            mapM_ (killThread . fst) workers
            mapM_ (void . readMVar . snd) workers
      bracket startWorkers stopWorkers $ \workers -> do
        outcomes <- forM workers (readMVar . snd)
        forM_ outcomes (either throwIO pure)
        readMVar results

runSerialGuard :: IO ()
runSerialGuard = do
  cwd <- getCurrentDirectory
  let guardPath = cwd </> "integration/input/guard.py"
  exists <- doesFileExist guardPath
  unless exists (failIntegration ("missing serial guard script: " <> guardPath))
  hostEnvironment <- getEnvironment
  _ <- runProcessCapture hostEnvironment "python3" [guardPath]
  pure ()

{- | Keep the scenarios of shard @INDEX/COUNT@, counting shards from 1.
@ci/run-integration.sh@ splits the expected manifest by the same rule.
-}
selectShard :: Maybe String -> [a] -> Either String [a]
selectShard shard scenarios = case trimAscii (fromMaybe "" shard) of
  "" -> Right scenarios
  raw
    | (index, '/' : count) <- break (== '/') raw
    , Just i <- readMaybe index
    , Just n <- readMaybe count
    , 1 <= i && i <= n ->
        Right [scenario | (position, scenario) <- zip [0 :: Int ..] scenarios, position `mod` n == i - 1]
    | otherwise -> Left ("SEKI_INTEGRATION_SHARD must be INDEX/COUNT with 1 <= INDEX <= COUNT, got: " <> show raw)

selectScenarios :: Maybe String -> [(String, a)] -> Either String [(String, a)]
selectScenarios selection scenarios = case filter (not . null) (map trimAscii (splitCommas (fromMaybe "" selection))) of
  [] -> Right scenarios
  names -> case filter (`notElem` known) names of
    [] -> Right (filter ((`elem` names) . fst) scenarios)
    unknown -> Left ("SEKI_INTEGRATION_SCENARIOS names unknown scenarios " <> intercalate ", " unknown <> "; known scenarios: " <> intercalate ", " known)
 where
  known = map fst scenarios
  splitCommas value = case break (== ',') value of
    (name, []) -> [name]
    (name, _ : rest) -> name : splitCommas rest

runScenario :: MVar () -> ScenarioTier -> Int -> String -> IO () -> IO ScenarioResult
runScenario outputLock tier index scenarioName action = do
  started <- getMonotonicTimeNSec
  result <- try @SomeException (when (tier == SerialTier) runSerialGuard >> action)
  case result of
    Left errorValue
      | Just asyncException <- fromException @SomeAsyncException errorValue ->
          throwIO asyncException
    _ -> pure ()
  ended <- getMonotonicTimeNSec
  let durationNs = ended - started
  case result of
    Right () -> do
      withMVar outputLock $ \() ->
        hPutStrLn stdout ("seki-integration: " <> scenarioName <> " passed (" <> formatDuration durationNs <> ")")
      pure (ScenarioResult index scenarioName tier True durationNs)
    Left errorValue -> do
      withMVar outputLock $ \() ->
        hPutStrLn stderr ("seki-integration: " <> scenarioName <> " failed (" <> formatDuration durationNs <> "): " <> displayException errorValue)
      pure (ScenarioResult index scenarioName tier False durationNs)

formatDuration :: Word64 -> String
formatDuration nanoseconds = printf "%.2fs" (fromIntegral nanoseconds / (1e9 :: Double))

tierLabel :: ScenarioTier -> String
tierLabel FunctionalTier = "functional"
tierLabel SerialTier = "serial"

printTimingSummary :: MVar () -> Int -> Word64 -> [ScenarioResult] -> IO ()
printTimingSummary outputLock jobs wallNs results =
  withMVar outputLock $ \() -> do
    let totalNs = sum (map resultDurationNs results)
        functionalCount = length (filter ((== FunctionalTier) . resultTier) results)
        serialCount = length (filter ((== SerialTier) . resultTier) results)
        sorted = sortOn (\r -> (Down (resultDurationNs r), resultName r)) results
    hPutStrLn
      stdout
      ( "seki-integration: timing summary (wall "
          <> formatDuration wallNs
          <> ", sum "
          <> formatDuration totalNs
          <> ", jobs="
          <> show jobs
          <> ", functional="
          <> show functionalCount
          <> ", serial="
          <> show serialCount
          <> "):"
      )
    forM_ sorted $ \result ->
      hPutStrLn
        stdout
        ( printf
            "  %7s  %-6s  %-12s  %s"
            (formatDuration (resultDurationNs result))
            (if resultPassed result then "passed" else ("failed" :: String))
            ("[" <> tierLabel (resultTier result) <> "]")
            (resultName result)
        )

initializeManifest :: Maybe FilePath -> IO ()
initializeManifest Nothing = pure ()
initializeManifest (Just path) = writeFile path "enabled=true\n"

writeManifest :: Maybe FilePath -> [ScenarioResult] -> IO ()
writeManifest Nothing _ = pure ()
writeManifest (Just path) results =
  writeFile path . unlines $
    "enabled=true"
      : [resultName result <> "=" <> if resultPassed result then "passed" else "failed" | result <- sortOn resultIndex results]

runNativeWaylandFull :: IO ()
runNativeWaylandFull =
  withRiverFixture "native-wayland-full" 1 False PlainTerminalProbe ["river", "foot", "wtype"] runNativeAssertions

runTwoOutputFull :: IO ()
runTwoOutputFull =
  withRiverFixture "two-output-full" 2 False PlainTerminalProbe ["river", "foot", "wtype", "wlr-randr"] runTwoOutputAssertions

runXwayland :: IO ()
runXwayland =
  withRiverFixture "xwayland" 1 True PlainTerminalProbe ["river", "foot", "wtype", "xterm", "xdotool"] runXwaylandAssertions

runFcitx5Mozc :: IO ()
runFcitx5Mozc =
  withRiverFixture
    "fcitx5-mozc"
    1
    False
    ImeTerminalProbe
    ["river", "foot", "wtype", "dbus-daemon", "dbus-test-tool", "fcitx5", "fcitx5-remote", "gdbus"]
    runFcitx5MozcAssertions

withRiverFixture ::
  String ->
  Int ->
  Bool ->
  TerminalProbeMode ->
  [String] ->
  (RiverFixture -> IO ()) ->
  IO ()
withRiverFixture scenarioName outputCount enableXwayland probeMode prerequisites assertions = do
  requireExecutables prerequisites
  announce (scenarioName <> ": prerequisites available: " <> intercalate ", " prerequisites)
  executable <- getExecutablePath
  hostEnvironment <- getEnvironment
  withSystemTempDirectory "seki-integration" $ \fixtureDirectory -> do
    (runtimeDirectory, configDirectory) <- prepareFixtureDirectories fixtureDirectory
    let initSocketPath = fixtureDirectory </> "river-init.sock"
        probeSocketPath = fixtureDirectory </> "terminal-probe.sock"
        footConfigPath = configDirectory </> "foot.ini"
    writeFootConfig footConfigPath
    let riverEnvironment =
          fixtureEnvironment hostEnvironment runtimeDirectory configDirectory
            <> [("WLR_BACKENDS", "headless"), ("WLR_HEADLESS_OUTPUTS", show outputCount)]
    withUnixListener initSocketPath $ \initListener ->
      bracket
        (startManagedProcess "river" riverEnvironment (proc "river" (riverArguments enableXwayland executable initSocketPath)))
        stopManagedProcess
        $ \riverProcess -> do
          displayNames <- waitForRiverInit initListener riverProcess
          announce (scenarioName <> ": river ready on " <> nestedWaylandDisplay displayNames)
          xDisplay <-
            if enableXwayland
              then case nestedXDisplay displayNames of
                Nothing -> failIntegration "Xwayland unavailable: river init did not report DISPLAY"
                Just value -> pure (Just value)
              else pure Nothing
          let clientEnvironment =
                fixtureEnvironment hostEnvironment runtimeDirectory configDirectory
                  <> [("WAYLAND_DISPLAY", nestedWaylandDisplay displayNames)]
                  <> maybe [] (\value -> [("DISPLAY", value)]) xDisplay
              waylandSocketPath = runtimeDirectory </> nestedWaylandDisplay displayNames
          withUnixListener probeSocketPath $ \probeListener -> do
            terminalProcess <- newEmptyMVar
            policy <-
              newPolicy (integrationConfig probeMode executable footConfigPath probeSocketPath clientEnvironment terminalProcess)
                >>= requireRight "build production policy"
            let handlers = policyRuntimeHandlers policy
            session <- do
              opened <-
                timeout startupTimeoutMicroseconds $
                  openRiverSessionAt
                    (UnixSocketPath waylandSocketPath)
                    defaultObjectLimit
                    handlers
              case opened of
                Nothing -> do
                  logs <- renderManagedProcessLogs riverProcess
                  failIntegration ("timeout opening private river session" <> logs)
                Just (Left errorValue) -> do
                  logs <- renderManagedProcessLogs riverProcess
                  failIntegration ("open private river session failed: " <> show errorValue <> logs)
                Just (Right value) -> pure value
            announce (scenarioName <> ": seki runtime connected")
            sessionResult <- newEmptyMVar
            void . forkIO $ runRiverSession session >>= putMVar sessionResult
            let cleanup = do
                  stopManagedProcess riverProcess
                  waitForRuntimeExit sessionResult
                  tryReadMVar terminalProcess >>= mapM_ stopManagedProcess
                scenario = do
                  assertions
                    RiverFixture
                      { fixtureClientEnvironment = clientEnvironment
                      , fixtureExecutable = executable
                      , fixtureProbeListener = probeListener
                      , fixtureProbeSocketPath = probeSocketPath
                      , fixtureTerminalProcess = terminalProcess
                      , fixturePolicy = policy
                      , fixtureRiverSession = session
                      , fixtureSessionResult = sessionResult
                      }
                  stopManagedProcess riverProcess
                  runtimeResult <- requireRuntimeExit sessionResult
                  assertEqual "river runtime shutdown" (Right RiverEnded) runtimeResult
                  announce (scenarioName <> ": river shutdown observed as clean EOF")
            scenario
              `onException` printFixtureDiagnostics fixtureDirectory riverProcess terminalProcess session sessionResult
              `finally` cleanup

integrationConfig ::
  TerminalProbeMode ->
  FilePath ->
  FilePath ->
  FilePath ->
  [(String, String)] ->
  MVar ManagedProcess ->
  PolicyConfig String Full
integrationConfig probeMode executable footConfigPath probeSocketPath clientEnvironment terminalProcess =
  PolicyConfig
    { policyScratchpads = []
    , policyInputRules = []
    , policyLayout = Full
    , policyTags = ["1"]
    , policyBindings = [(functionKeyBinding 0xffbe, spawn "integration-terminal"), (functionKeyBinding 0xffbf, kill)]
    , policySceneStyle = defaultSceneStyle{sceneBorderWidth = 0}
    , policyManageHook = idHook
    , policyStartupHook = pure ()
    , policyPointerBindings = []
    , policyRestore = Nothing
    , policyCheckRestart = const (pure (Right ()))
    , policyLog = announce
    , policyLaunch = \_ -> do
        process <-
          startManagedProcess
            "foot"
            clientEnvironment
            ( proc
                "foot"
                [ "-c"
                , footConfigPath
                , "-a"
                , "seki-integration-probe"
                , executable
                , terminalProbeArgument probeMode
                , probeSocketPath
                ]
            )
        putMVar terminalProcess process
        pure ()
    }
 where
  functionKeyBinding keysym =
    RiverKeyBinding
      { riverKeyBindingKeysym = keysym
      , riverKeyBindingModifiers = River.RiverSeatV1ModifiersFlags 0
      , riverKeyBindingLayoutOverride = Just 0
      }

withImeFootProbe :: [(String, String)] -> (Handle -> IO value) -> IO value
withImeFootProbe childEnvironment action = do
  executable <- getExecutablePath
  withSystemTempDirectory "seki-ime-foot" $ \directory -> do
    let probeSocket = directory </> "probe.sock"
        footConfig = directory </> "foot.ini"
    writeFootConfig footConfig
    withUnixListener probeSocket $ \listener ->
      bracket (startManagedProcess "foot" childEnvironment (proc "foot" ["-c", footConfig, "-a", "seki-integration-probe", executable, terminalProbeArgument ImeTerminalProbe, probeSocket])) stopManagedProcess $ \foot -> do
        terminal <- waitForProbe listener foot
        action terminal `finally` hClose terminal

terminalProbeArgument :: TerminalProbeMode -> String
terminalProbeArgument PlainTerminalProbe = "--terminal-probe"
terminalProbeArgument ImeTerminalProbe = "--ime-terminal-probe"

runNativeAssertions :: RiverFixture -> IO ()
runNativeAssertions fixture = do
  initial <-
    waitForObservation
      "one complete output, one seat, and initialized bindings"
      session
      sessionResult
      (readyObservation 1)
  assertEqual "usable output count" 1 (length (completeOutputs (observationInventory initial)))
  announce "native-wayland-full: output, seat, and bindings ready"
  announce "native-wayland-full: injecting terminal binding"
  runInputDriver clientEnvironment ["-s", "100", "-k", "F1"]
  announce "native-wayland-full: terminal binding injected"
  footProcess <- waitForMVar "foot process launch" terminalProcess
  announce "native-wayland-full: foot process launched"
  probeHandle <- waitForProbe probeListener footProcess
  announce "native-wayland-full: terminal launched and probe connected"
  flip finally (hClose probeHandle) $ do
    managed <-
      waitForObservation
        "managed foot dimensions"
        session
        sessionResult
        managedFootObservation
    (rectangle, window) <- selectManagedFoot managed
    let expectedSize = RiverSize (riverRectangleWidth rectangle) (riverRectangleHeight rectangle)
    assertEqual "Full window dimensions" (Just expectedSize) (riverWindowDimensions window)
    waitForTerminalExtent expectedSize probeHandle
    announce "native-wayland-full: Full dimensions and terminal extent verified"
    runInputDriver clientEnvironment ["-s", "200", "-d", "15", "seki-focus-check\n"]
    received <- waitForProbeInput probeHandle
    assertEqual "focused terminal input" "seki-focus-check" received
    announce "native-wayland-full: keyboard focus verified"
    runInputDriver clientEnvironment ["-s", "100", "-k", "F2"]
    _ <-
      waitForObservation
        "foot removal from runtime inventory"
        session
        sessionResult
        (null . riverInventoryWindows . observationInventory)
    exitCode <- waitForProcessWithTimeout "foot exit" footProcess
    announce ("native-wayland-full: close lifecycle verified; foot exited with " <> show exitCode)
 where
  clientEnvironment = fixtureClientEnvironment fixture
  probeListener = fixtureProbeListener fixture
  terminalProcess = fixtureTerminalProcess fixture
  session = fixtureRiverSession fixture
  sessionResult = fixtureSessionResult fixture

runTwoOutputAssertions :: RiverFixture -> IO ()
runTwoOutputAssertions fixture = do
  _ <-
    waitForObservation
      "two initial outputs, one seat, and initialized bindings"
      session
      sessionResult
      (readyObservation 2)
  announce "two-output-full: both headless outputs discovered"
  outputNames <- queryWlrRandrOutputNames clientEnvironment
  configureTwoOutputs clientEnvironment outputNames
  configured <-
    waitForObservation
      "two distinct configured output rectangles"
      session
      sessionResult
      configuredTwoOutputObservation
  selectedRectangle <- assertCurrentOutputSelected (fixturePolicy fixture) configured
  announce ("two-output-full: selected lowest-ID rectangle " <> show selectedRectangle)
  runInputDriver clientEnvironment ["-s", "100", "-k", "F1"]
  footProcess <- waitForMVar "two-output foot process launch" terminalProcess
  probeHandle <- waitForProbe probeListener footProcess
  flip finally (hClose probeHandle) $ do
    _ <-
      waitForObservation
        "foot dimensions on selected output"
        session
        sessionResult
        (windowMatchesRectangle selectedRectangle)
    let selectedSize =
          RiverSize
            (riverRectangleWidth selectedRectangle)
            (riverRectangleHeight selectedRectangle)
    waitForTerminalExtent selectedSize probeHandle
    announce "two-output-full: foot dimensions match the lowest-ID output"
    runInputDriver clientEnvironment ["-s", "100", "-k", "F2"]
    _ <-
      waitForObservation
        "two-output foot removal from runtime inventory"
        session
        sessionResult
        (null . riverInventoryWindows . observationInventory)
    exitCode <- waitForProcessWithTimeout "two-output foot exit" footProcess
    announce ("two-output-full: foot closed with " <> show exitCode)
 where
  clientEnvironment = fixtureClientEnvironment fixture
  probeListener = fixtureProbeListener fixture
  terminalProcess = fixtureTerminalProcess fixture
  session = fixtureRiverSession fixture
  sessionResult = fixtureSessionResult fixture

runXwaylandAssertions :: RiverFixture -> IO ()
runXwaylandAssertions fixture =
  bracket startXterm stopManagedProcess $ \xtermProcess ->
    (runAssertions xtermProcess `onException` printManagedProcessDiagnostics xtermProcess)
 where
  clientEnvironment = fixtureClientEnvironment fixture
  session = fixtureRiverSession fixture
  sessionResult = fixtureSessionResult fixture
  startXterm =
    startManagedProcess
      "xterm"
      clientEnvironment
      ( proc
          "xterm"
          [ "-title"
          , "seki-integration-xterm"
          , "-fa"
          , "monospace"
          , "-fs"
          , "12"
          , "-e"
          , fixtureExecutable fixture
          , "--terminal-probe"
          , fixtureProbeSocketPath fixture
          ]
      )
  runAssertions xtermProcess = do
    probeHandle <- waitForProbe (fixtureProbeListener fixture) xtermProcess
    flip finally (hClose probeHandle) $ do
      managed <-
        waitForObservation
          "managed Xwayland xterm"
          session
          sessionResult
          managedXtermObservation
      xtermWindow <- requireSingleWindow "managed Xwayland xterm" managed
      case riverWindowAppId xtermWindow of
        Just appId
          | appId `elem` map Text.pack ["xterm", "XTerm"] -> pure ()
        appId -> failIntegration ("unexpected Xterm river app ID: " <> show appId)
      announce ("xwayland: managed app ID " <> show (riverWindowAppId xtermWindow))
      focusedName <-
        waitUntilEvery
          "Xwayland input focus"
          assertionTimeoutMicroseconds
          50000
          (queryX11FocusedWindowName clientEnvironment)
          (== "seki-integration-xterm")
      assertEqual "focused Xwayland window title" "seki-integration-xterm" focusedName
      announce "xwayland: X input focus verified"
      runInputDriver clientEnvironment ["-s", "100", "-k", "F2"]
      _ <-
        waitForObservation
          "Xterm removal from runtime inventory"
          session
          sessionResult
          (null . riverInventoryWindows . observationInventory)
      exitCode <- waitForProcessWithTimeout "xterm exit" xtermProcess
      announce ("xwayland: close lifecycle verified; xterm exited with " <> show exitCode)

managedXtermObservation :: RuntimeObservation -> Bool
managedXtermObservation observation =
  case riverInventoryWindows (observationInventory observation) of
    [window] ->
      isJust (riverWindowAppId window)
        && isJust (riverWindowDimensions window)
        && isJust (riverWindowNode window)
    _ -> False

requireSingleWindow :: String -> RuntimeObservation -> IO RiverWindowState
requireSingleWindow phase observation =
  case riverInventoryWindows (observationInventory observation) of
    [window] -> pure window
    windows -> failIntegration (phase <> " expected one window, got: " <> show windows)

queryX11FocusedWindowName :: [(String, String)] -> IO String
queryX11FocusedWindowName childEnvironment = do
  payload <-
    runProcessCapture
      childEnvironment
      "xdotool"
      ["getwindowfocus", "getwindowname"]
  case reverse (filter (not . null) (map trimAscii (lines (ByteString8.unpack payload)))) of
    focusedName : _ -> pure focusedName
    [] -> failIntegration ("xdotool returned no focused window name: " <> show payload)

trimAscii :: String -> String
trimAscii = reverse . dropWhile (`elem` [' ', '\t', '\r', '\n']) . reverse . dropWhile (`elem` [' ', '\t', '\r', '\n'])

runFcitx5MozcAssertions :: RiverFixture -> IO ()
runFcitx5MozcAssertions fixture = do
  preflightImeProtocols fixture
  preflightFootIme "fcitx5-mozc" (fixtureClientEnvironment fixture)
  imeBaseEnvironment <- prepareFcitxEnvironment (fixtureClientEnvironment fixture)
  withPrivateDbus imeBaseEnvironment $ \imeEnvironment ->
    bracket
      (startManagedProcess "fcitx5" imeEnvironment (proc "fcitx5" ["-D", "-k"]))
      stopManagedProcess
      $ \fcitxProcess ->
        (runAssertions imeEnvironment fcitxProcess `onException` printManagedProcessDiagnostics fcitxProcess)
 where
  runAssertions imeEnvironment fcitxProcess = do
    waitForFcitxReady imeEnvironment fcitxProcess
    announce "fcitx5-mozc: private D-Bus and fcitx5 ready"
    withFcitxVirtualKeyboardOwner imeEnvironment $ \virtualKeyboardOwner -> do
      bracket startKeyboardKeeper stopManagedProcess $ \keyboardKeeper ->
        (runWithKeyboard imeEnvironment virtualKeyboardOwner keyboardKeeper `onException` printManagedProcessDiagnostics keyboardKeeper)
  startKeyboardKeeper =
    startManagedProcess
      "wtype keyboard keeper"
      (fixtureClientEnvironment fixture)
      ((proc "wtype" ["-s", "100", "-"]){std_in = CreatePipe})
  runWithKeyboard imeEnvironment virtualKeyboardOwner keyboardKeeper = do
    runInputDriver (fixtureClientEnvironment fixture) ["-s", "200", "-k", "F1"]
    requireManagedProcessRunning "persistent virtual keyboard" keyboardKeeper
    footProcess <- waitForMVar "IME foot process" (fixtureTerminalProcess fixture)
    probeHandle <- waitForProbe (fixtureProbeListener fixture) footProcess
    flip finally (hClose probeHandle) $ do
      _ <-
        waitForObservation
          "focused IME foot window"
          (fixtureRiverSession fixture)
          (fixtureSessionResult fixture)
          managedFootObservation
      committed <- commitMozcText "fcitx5-mozc" imeEnvironment (fixtureClientEnvironment fixture) virtualKeyboardOwner probeHandle
      assertEqual "Mozc UTF-8 commit" "日本語" committed
      announce "fcitx5-mozc: exact UTF-8 commit verified"
      runInputDriver (fixtureClientEnvironment fixture) ["-s", "100", "-k", "F2"]
      _ <-
        waitForObservation
          "IME foot removal from runtime inventory"
          (fixtureRiverSession fixture)
          (fixtureSessionResult fixture)
          (null . riverInventoryWindows . observationInventory)
      exitCode <- waitForProcessWithTimeout "IME foot exit" footProcess
      announce ("fcitx5-mozc: close lifecycle verified; foot exited with " <> show exitCode)

withFcitxVirtualKeyboardOwner :: [(String, String)] -> (ManagedProcess -> IO value) -> IO value
withFcitxVirtualKeyboardOwner imeEnvironment =
  bracket
    ( startManagedProcess
        "fcitx5 virtual-keyboard owner"
        imeEnvironment
        (proc "dbus-test-tool" ["echo", "--name=org.fcitx.Fcitx5.VirtualKeyboard", "--session"])
    )
    stopManagedProcess

commitMozcText :: String -> [(String, String)] -> [(String, String)] -> ManagedProcess -> Handle -> IO String
commitMozcText label imeEnvironment clientEnvironment virtualKeyboardOwner probeHandle = do
  -- fcitx5 drops the request while it has no focused client, and it learns of
  -- the focus later than seki does.
  _ <- waitUntil (label <> ": Mozc selected and active") assertionTimeoutMicroseconds selectMozc (== ("mozc", "2"))
  announce (label <> ": Mozc selected and active for focused foot")
  _ <-
    runProcessCapture
      imeEnvironment
      "gdbus"
      [ "call"
      , "--session"
      , "--dest"
      , "org.fcitx.Fcitx5"
      , "--object-path"
      , "/virtualkeyboard"
      , "--method"
      , "org.fcitx.Fcitx.VirtualKeyboard1.ShowVirtualKeyboard"
      ]
  waitForFcitxVirtualKeyboardBackend imeEnvironment virtualKeyboardOwner
  _ <-
    runProcessCapture
      imeEnvironment
      "gdbus"
      [ "call"
      , "--session"
      , "--dest"
      , "org.fcitx.Fcitx5.VirtualKeyboardBackend"
      , "--object-path"
      , "/virtualkeyboard"
      , "--method"
      , "org.fcitx.Fcitx5.VirtualKeyboardBackend1.SetVirtualKeyboardFunctionMode"
      , "1"
      ]
  sendFcitxVirtualKeyboardSequence
    imeEnvironment
    -- Fcitx expects XKB keycodes (the evdev code plus 8).
    [ (ord 'n', 57)
    , (ord 'i', 31)
    , (ord 'h', 43)
    , (ord 'o', 32)
    , (ord 'n', 57)
    , (ord 'g', 42)
    , (ord 'o', 32)
    , (ord ' ', 65)
    , (0xff0d, 36)
    ]
  -- Mozc consumes the commit Return; wtype supplies only the line delimiter.
  runInputDriver clientEnvironment ["-s", "100", "-k", "Return"]
  waitForProbeInput probeHandle
 where
  selectMozc = do
    _ <- remote ["-s", "mozc"]
    _ <- remote ["-o"]
    (,) <$> remote ["-n"] <*> remote []
  remote arguments = do
    (_, output, _) <- runProcessOutcome imeEnvironment "fcitx5-remote" arguments
    pure (trimAscii (ByteString8.unpack output))

preflightImeProtocols :: RiverFixture -> IO ()
preflightImeProtocols fixture = do
  catalog <-
    readWaylandGlobalCatalog (riverWaylandSession (fixtureRiverSession fixture))
      >>= requireRight "read Wayland globals for IME preflight"
  let advertised = map announcedGlobalInterface (announcedGlobals catalog)
      required = ["zwp_input_method_manager_v2", "zwp_text_input_manager_v3"]
      missing = filter (`notElem` advertised) required
  unless (null missing) $
    failIntegration
      ( "missing required Wayland IME protocols: "
          <> intercalate ", " (map Text.unpack missing)
      )
  announce "fcitx5-mozc: input-method-v2 and text-input-v3 advertised"

preflightFootIme :: String -> [(String, String)] -> IO ()
preflightFootIme label childEnvironment = do
  version <- runProcessCapture childEnvironment "foot" ["--version"]
  unless ("+ime" `elem` words (ByteString8.unpack version)) $
    failIntegration
      ( "foot was built without IME support; foot --version output: "
          <> show version
      )
  announce (label <> ": foot +ime build feature verified")

sendFcitxVirtualKeyboardSequence :: [(String, String)] -> [(Int, Int)] -> IO ()
sendFcitxVirtualKeyboardSequence childEnvironment keys =
  forM_ keys $ \key -> do
    sendKey False key
    sendKey True key
 where
  sendKey isRelease (keysym, keycode) = do
    eventTime <- monotonicMilliseconds
    _ <-
      runProcessCapture
        childEnvironment
        "gdbus"
        [ "call"
        , "--session"
        , "--dest"
        , "org.fcitx.Fcitx5.VirtualKeyboardBackend"
        , "--object-path"
        , "/virtualkeyboard"
        , "--method"
        , "org.fcitx.Fcitx5.VirtualKeyboardBackend1.ProcessKeyEvent"
        , show keysym
        , show keycode
        , "0"
        , if isRelease then "true" else "false"
        , show eventTime
        ]
    pure ()

monotonicMilliseconds :: IO Word32
monotonicMilliseconds =
  fromIntegral . (`div` 1000000) <$> getMonotonicTimeNSec

waitForFcitxVirtualKeyboardBackend :: [(String, String)] -> ManagedProcess -> IO ()
waitForFcitxVirtualKeyboardBackend childEnvironment ownerProcess = do
  _ <-
    waitUntil
      "fcitx5 virtual-keyboard D-Bus backend"
      startupTimeoutMicroseconds
      observe
      (\(exitCode, payload) -> exitCode == ExitSuccess && "ProcessKeyEvent" `ByteString8.isInfixOf` payload)
  pure ()
 where
  observe = do
    requireManagedProcessRunning "fcitx5 virtual-keyboard owner" ownerProcess
    (exitCode, stdoutBytes, _) <-
      runProcessOutcome
        childEnvironment
        "gdbus"
        [ "introspect"
        , "--session"
        , "--dest"
        , "org.fcitx.Fcitx5.VirtualKeyboardBackend"
        , "--object-path"
        , "/virtualkeyboard"
        ]
    pure (exitCode, stdoutBytes)

prepareFcitxEnvironment :: [(String, String)] -> IO [(String, String)]
prepareFcitxEnvironment childEnvironment = do
  configDirectory <- requireEnvironmentValue "XDG_CONFIG_HOME" childEnvironment
  let fcitxDirectory = configDirectory </> "fcitx5"
      homeDirectory = configDirectory </> "ime-home"
      dataDirectory = configDirectory </> "ime-data"
      cacheDirectory = configDirectory </> "ime-cache"
      stateDirectory = configDirectory </> "ime-state"
  mapM_ createPrivateDirectory [fcitxDirectory, homeDirectory, dataDirectory, cacheDirectory, stateDirectory]
  writeFcitxProfile (fcitxDirectory </> "profile")
  -- fcitx5 merges addon .conf Dependencies across every directory in
  -- XDG_DATA_DIRS, so a newer host /usr/share/fcitx5 breaks a pinned Nix
  -- fcitx5 when nix develop appends the host's XDG_DATA_DIRS.
  nixDataDirs <-
    findExecutable "fcitx5" >>= \case
      Nothing -> pure []
      Just executable -> do
        resolved <- canonicalizePath executable
        if "/nix/store/" `isPrefixOf` resolved
          then do
            let fcitxShare = takeDirectory (takeDirectory resolved) </> "share"
                inherited = maybe [] splitSearchPath (lookup "XDG_DATA_DIRS" childEnvironment)
                nixOnly = filter ("/nix/store/" `isPrefixOf`) inherited
            pure [("XDG_DATA_DIRS", intercalate ":" (if null nixOnly then [fcitxShare] else nixOnly))]
          else pure []
  pure $
    replaceEnvironment
      ( [ ("HOME", homeDirectory)
        , ("XDG_DATA_HOME", dataDirectory)
        , ("XDG_CACHE_HOME", cacheDirectory)
        , ("XDG_STATE_HOME", stateDirectory)
        , ("LANG", "ja_JP.UTF-8")
        , ("LC_ALL", "ja_JP.UTF-8")
        , ("XDG_SESSION_TYPE", "wayland")
        , ("XDG_CURRENT_DESKTOP", "river")
        , ("GTK_IM_MODULE", "fcitx")
        , ("QT_IM_MODULE", "fcitx")
        , ("XMODIFIERS", "@im=fcitx")
        , ("SDL_IM_MODULE", "fcitx")
        ]
          <> nixDataDirs
      )
      childEnvironment

withPrivateDbus :: [(String, String)] -> ([(String, String)] -> IO value) -> IO value
withPrivateDbus childEnvironment action = do
  runtimeDirectory <- requireEnvironmentValue "XDG_RUNTIME_DIR" childEnvironment
  let busPath = runtimeDirectory </> "dbus-session-bus"
      busAddress = "unix:path=" <> busPath
      dbusEnvironment = replaceEnvironment [("DBUS_SESSION_BUS_ADDRESS", busAddress)] childEnvironment
  configArguments <- dbusSessionConfigArguments
  bracket
    ( startManagedProcess
        "dbus-daemon"
        childEnvironment
        (proc "dbus-daemon" (configArguments <> ["--nofork", "--nopidfile", "--address=" <> busAddress]))
    )
    stopManagedProcess
    $ \dbusProcess -> do
      _ <-
        waitUntil
          "private D-Bus socket"
          startupTimeoutMicroseconds
          (privateDbusReady busPath dbusProcess)
          id
      action dbusEnvironment `onException` printManagedProcessDiagnostics dbusProcess

withSekictlSubscription :: [(String, String)] -> FilePath -> FilePath -> (IO [Snapshot] -> IO value) -> IO value
withSekictlSubscription childEnvironment cli path action =
  bracket (startManagedProcess "sekictl subscribe" childEnvironment (proc "/bin/sh" ["-c", "exec \"$1\" subscribe > \"$2\"", "seki-subscribe", cli, path])) stopManagedProcess $ \_ ->
    action received
 where
  received = do
    exists <- doesFileExist path
    complete <- if exists then reverse . drop 1 . reverse . ByteString.split 10 <$> ByteString.readFile path else pure []
    mapM (requireRight "subscription snapshot" . replySnapshot) (filter (not . ByteString.null) complete)

-- Nix builds dbus to read its session configuration from /etc, which a CI
-- runner may lack, so prefer the copy installed beside the daemon.
dbusSessionConfigArguments :: IO [String]
dbusSessionConfigArguments =
  findExecutable "dbus-daemon" >>= \case
    Nothing -> pure ["--session"]
    Just daemon -> do
      prefix <- takeDirectory . takeDirectory <$> canonicalizePath daemon
      let config = prefix </> "share" </> "dbus-1" </> "session.conf"
      present <- doesFileExist config
      pure (if present then ["--config-file=" <> config] else ["--session"])

privateDbusReady :: FilePath -> ManagedProcess -> IO Bool
privateDbusReady busPath dbusProcess =
  getProcessExitCode (managedProcessHandle dbusProcess) >>= \case
    Nothing -> doesPathExist busPath
    Just exitCode -> do
      logs <- renderManagedProcessLogs dbusProcess
      failIntegration ("private dbus-daemon exited with " <> show exitCode <> logs)

waitForFcitxReady :: [(String, String)] -> ManagedProcess -> IO ()
waitForFcitxReady childEnvironment fcitxProcess = do
  _ <-
    waitUntil
      "fcitx5 D-Bus service"
      startupTimeoutMicroseconds
      checkReady
      (== ExitSuccess)
  pure ()
 where
  checkReady =
    getProcessExitCode (managedProcessHandle fcitxProcess) >>= \case
      Nothing -> do
        (exitCode, _, _) <- runProcessOutcome childEnvironment "fcitx5-remote" ["--check"]
        pure exitCode
      Just exitCode -> do
        logs <- renderManagedProcessLogs fcitxProcess
        failIntegration ("fcitx5 exited during startup with " <> show exitCode <> logs)

writeFcitxProfile :: FilePath -> IO ()
writeFcitxProfile path =
  writeFile
    path
    ( unlines
        [ "[Groups/0]"
        , "Name=Default"
        , "Default Layout=us"
        , "DefaultIM=mozc"
        , ""
        , "[Groups/0/Items/0]"
        , "Name=keyboard-us"
        , "Layout="
        , ""
        , "[Groups/0/Items/1]"
        , "Name=mozc"
        , "Layout="
        , ""
        , "[GroupOrder]"
        , "0=Default"
        ]
    )

readyObservation :: Int -> RuntimeObservation -> Bool
readyObservation outputCount observation =
  length (completeOutputs (observationInventory observation)) == outputCount
    && case observationSeats observation of
      [seat] ->
        length (riverSeatKeyBindings seat) == 2
          && all riverKeyBindingInitialized (riverSeatKeyBindings seat)
      _ -> False

configuredTwoOutputObservation :: RuntimeObservation -> Bool
configuredTwoOutputObservation observation =
  readyObservation 2 observation
    && rectanglesMatch expectedTwoOutputRectangles (completeOutputRectangles (observationInventory observation))

expectedTwoOutputRectangles :: [RiverRectangle]
expectedTwoOutputRectangles =
  [ RiverRectangle 0 0 1024 768
  , RiverRectangle 1024 0 1600 900
  ]

completeOutputRectangles :: RiverInventory -> [RiverRectangle]
completeOutputRectangles inventory =
  [rectangle | output <- completeOutputs inventory, Just rectangle <- [riverOutputRectangle output]]

rectanglesMatch :: [RiverRectangle] -> [RiverRectangle] -> Bool
rectanglesMatch expected actual =
  length expected == length actual
    && all (`elem` actual) expected

assertCurrentOutputSelected :: Policy String Full -> RuntimeObservation -> IO RiverRectangle
assertCurrentOutputSelected policy observation = do
  state <- readPolicyState policy
  case coreWorkspaces state of
    HeadlessState{} -> failIntegration "production policy has no current output"
    AttachedState stackSet _ ->
      case [ rectangle | output <- completeOutputs (observationInventory observation), ObjectTable.objectId (riverOutputObject output) == outputObjectId (StackSet.output (StackSet.current stackSet)), Just rectangle <- [riverOutputRectangle output]
           ] of
        [rectangle] -> pure rectangle
        _ -> failIntegration "current core output has no rectangle"
 where
  outputObjectId (StackSet.OutputId identifier) = fromMaybe (error "invalid output ID") (mkObjectId identifier)

windowMatchesRectangle :: RiverRectangle -> RuntimeObservation -> Bool
windowMatchesRectangle rectangle observation =
  case riverInventoryWindows (observationInventory observation) of
    [window] ->
      riverWindowAppId window == Just (Text.pack "seki-integration-probe")
        && riverWindowDimensions window
          == Just (RiverSize (riverRectangleWidth rectangle) (riverRectangleHeight rectangle))
        && isJust (riverWindowNode window)
    _ -> False

managedFootObservation :: RuntimeObservation -> Bool
managedFootObservation observation =
  case riverInventoryWindows (observationInventory observation) of
    [window] ->
      riverWindowAppId window == Just (Text.pack "seki-integration-probe")
        && isJust (riverWindowDimensions window)
        && isJust (riverWindowNode window)
    _ -> False

completeOutputs :: RiverInventory -> [RiverOutputState]
completeOutputs inventory =
  [output | output <- riverInventoryOutputs inventory, isJust (riverOutputRectangle output)]

selectManagedFoot :: RuntimeObservation -> IO (RiverRectangle, RiverWindowState)
selectManagedFoot observation =
  case (completeOutputRectangles inventory, riverInventoryWindows inventory) of
    ([rectangle], [window]) -> pure (rectangle, window)
    state -> failIntegration ("unexpected managed foot state: " <> show state)
 where
  inventory = observationInventory observation

terminalExtentError :: RiverSize -> ProbeSize -> Maybe String
terminalExtentError window size
  | width <= 0 || height <= 0 || columns <= 0 || rows <= 0 =
      Just ("terminal reported non-positive size: " <> show size)
  | cellWidth <= 0 || cellHeight <= 0 =
      Just ("terminal reported invalid derived cell size: " <> show size)
  | widthGap < 0 || widthGap >= cellWidth || heightGap < 0 || heightGap >= cellHeight =
      Just
        ( "terminal pixel extent does not fill the river window: window="
            <> show window
            <> ", probe="
            <> show size
            <> ", derived-cell="
            <> show (cellWidth, cellHeight)
        )
  | otherwise = Nothing
 where
  width = probePixelWidth size
  height = probePixelHeight size
  columns = probeColumns size
  rows = probeRows size
  windowWidth = fromIntegral (riverSizeWidth window)
  windowHeight = fromIntegral (riverSizeHeight window)
  cellWidth = width `div` columns
  cellHeight = height `div` rows
  widthGap = windowWidth - width
  heightGap = windowHeight - height

waitForObservation ::
  String ->
  RiverSession ->
  MVar (Either RiverRuntimeError RiverExit) ->
  (RuntimeObservation -> Bool) ->
  IO RuntimeObservation
waitForObservation phase session sessionResult predicate =
  waitUntil phase assertionTimeoutMicroseconds readObservation predicate
 where
  readObservation = do
    finished <- tryReadMVar sessionResult
    case finished of
      Nothing -> RuntimeObservation <$> readRiverInventory session <*> readRiverSeatBindings session
      Just result -> failIntegration ("river runtime exited during " <> phase <> ": " <> show result)

waitUntil :: (Show value) => String -> Int -> IO value -> (value -> Bool) -> IO value
waitUntil phase timeoutMicroseconds = waitUntilEvery phase timeoutMicroseconds pollIntervalMicroseconds

waitUntilEvery :: (Show value) => String -> Int -> Int -> IO value -> (value -> Bool) -> IO value
waitUntilEvery phase timeoutMicroseconds intervalMicroseconds observe predicate = do
  started <- getMonotonicTimeNSec
  let deadline = started + fromIntegral timeoutMicroseconds * 1000
      loop lastValue = do
        value <- observe
        if predicate value
          then pure value
          else do
            now <- getMonotonicTimeNSec
            if now >= deadline
              then failIntegration ("timeout waiting for " <> phase <> "; last state: " <> showValue lastValue value)
              else threadDelay intervalMicroseconds >> loop (Just value)
  loop Nothing
 where
  showValue _ value = show value

waitForMVar :: String -> MVar value -> IO value
waitForMVar phase variable =
  timeout startupTimeoutMicroseconds (readMVar variable) >>= \case
    Nothing -> failIntegration ("timeout waiting for " <> phase)
    Just value -> pure value

tryReadMVar :: MVar value -> IO (Maybe value)
tryReadMVar variable = do
  empty <- isEmptyMVar variable
  if empty then pure Nothing else Just <$> readMVar variable

waitForRiverInit :: Socket -> ManagedProcess -> IO DisplayNames
waitForRiverInit listener riverProcess = do
  accepted <- timeout startupTimeoutMicroseconds (accept listener)
  case accepted of
    Nothing -> do
      status <- getProcessExitCode (managedProcessHandle riverProcess)
      logs <- renderManagedProcessLogs riverProcess
      failIntegration
        ( "timeout waiting for river init handshake; river status="
            <> show status
            <> logs
        )
    Just (connection, _) -> bracket (pure connection) close receiveDisplayNames

receiveDisplayNames :: Socket -> IO DisplayNames
receiveDisplayNames connection = do
  payload <- receiveAll connection
  let entries = map breakEntry (lines (ByteString8.unpack payload))
      waylandDisplay = lookup "WAYLAND_DISPLAY" entries
      xDisplay = lookup "DISPLAY" entries >>= nonEmpty
  assertEqual "spawned river init has no inherited preload" (Just "") (lookup "LD_PRELOAD" entries)
  announce "spawned river init exec environment has no LD_PRELOAD"
  case waylandDisplay >>= nonEmpty of
    Nothing -> failIntegration ("river init helper did not report WAYLAND_DISPLAY: " <> show payload)
    Just display -> pure (DisplayNames display xDisplay)
 where
  breakEntry entry =
    let (name, rest) = break (== '=') entry
     in (name, drop 1 rest)
  nonEmpty "" = Nothing
  nonEmpty value = Just value

receiveAll :: Socket -> IO ByteString
receiveAll connection = go []
 where
  go chunks =
    SocketByteString.recv connection 4096 >>= \chunk ->
      if ByteString.null chunk
        then pure (ByteString.concat (reverse chunks))
        else go (chunk : chunks)

riverInitHelper :: FilePath -> IO ()
riverInitHelper socketPath = do
  waylandDisplay <- lookupEnv "WAYLAND_DISPLAY" >>= maybe (failIntegration "river did not give its init command WAYLAND_DISPLAY") pure
  xDisplay <- lookupEnv "DISPLAY"
  preload <- lookupEnv "LD_PRELOAD"
  bracket (connectUnix socketPath) close $ \connection ->
    SocketByteString.sendAll connection . ByteString8.pack $
      "WAYLAND_DISPLAY=" <> waylandDisplay <> "\nDISPLAY=" <> maybe "" id xDisplay <> "\nLD_PRELOAD=" <> maybe "" id preload <> "\n"

terminalProbe :: TerminalProbeMode -> FilePath -> IO ()
terminalProbe probeMode socketPath = do
  hSetBinaryMode stdin True
  hSetBuffering stdout NoBuffering
  when (probeMode == ImeTerminalProbe) $
    ByteString.hPut stdout "\ESC[?737769h"
  bracket (connectUnix socketPath) close $ \connection -> do
    sendLock <- newMVar ()
    lastSize <- newIORef Nothing
    let send payload =
          withMVar sendLock $ \() ->
            SocketByteString.sendAll connection payload
        reportSize = do
          size <- getTerminalSize
          changed <-
            atomicModifyIORef' lastSize $ \previous ->
              (Just size, previous /= Just size)
          when changed . send . ByteString8.pack $
            "SIZE "
              <> unwords
                ( map
                    show
                    [ probeRows size
                    , probeColumns size
                    , probePixelWidth size
                    , probePixelHeight size
                    ]
                )
              <> "\n"
    reportSize
    void . forkIO . forever $ reportSize >> threadDelay pollIntervalMicroseconds
    input <- ByteString8.hGetLine stdin
    send (ByteString8.pack "INPUT " <> input <> ByteString8.pack "\n")
    threadDelay (60 * 1000 * 1000)

getTerminalSize :: IO ProbeSize
getTerminalSize =
  allocaBytes 8 $ \pointer -> do
    result <- c_ioctl 0 0x5413 (castPtr pointer)
    when (result /= 0) (failIntegration "terminal probe TIOCGWINSZ failed")
    rows <- fromIntegral <$> (peekByteOff pointer 0 :: IO Word16)
    columns <- fromIntegral <$> (peekByteOff pointer 2 :: IO Word16)
    pixelWidth <- fromIntegral <$> (peekByteOff pointer 4 :: IO Word16)
    pixelHeight <- fromIntegral <$> (peekByteOff pointer 6 :: IO Word16)
    pure (ProbeSize rows columns pixelWidth pixelHeight)

waitForProbe :: Socket -> ManagedProcess -> IO Handle
waitForProbe listener footProcess = do
  accepted <- timeout startupTimeoutMicroseconds (accept listener)
  case accepted of
    Nothing -> do
      status <- getProcessExitCode (managedProcessHandle footProcess)
      logs <- renderManagedProcessLogs footProcess
      failIntegration
        ( "timeout waiting for terminal probe; foot status="
            <> show status
            <> logs
        )
    Just (connection, _) -> do
      handle <- socketToHandle connection ReadWriteMode
      hSetBuffering handle NoBuffering
      hSetBinaryMode handle True
      pure handle

waitForTerminalExtent :: RiverSize -> Handle -> IO ()
waitForTerminalExtent expectedSize handle = do
  lastError <- newIORef "terminal probe has not reported a size"
  result <- timeout assertionTimeoutMicroseconds (loop lastError)
  case result of
    Nothing -> do
      errorMessage <- readIORef lastError
      failIntegration ("timeout waiting for terminal pixel extent; last report: " <> errorMessage)
    Just () -> pure ()
 where
  loop lastError = do
    line <- hGetLine handle
    size <- parseProbeSize line
    case terminalExtentError expectedSize size of
      Nothing -> pure ()
      Just errorMessage -> do
        atomicModifyIORef' lastError (const (errorMessage, ()))
        loop lastError

parseProbeSize :: String -> IO ProbeSize
parseProbeSize line =
  case words line of
    ["SIZE", rows, columns, pixelWidth, pixelHeight] ->
      ProbeSize
        <$> parseInt "rows" rows
        <*> parseInt "columns" columns
        <*> parseInt "pixel width" pixelWidth
        <*> parseInt "pixel height" pixelHeight
    _ -> failIntegration ("invalid terminal size report: " <> show line)

waitForProbeInput :: Handle -> IO String
waitForProbeInput handle =
  timeout assertionTimeoutMicroseconds nextInput >>= \case
    Nothing -> failIntegration "timeout waiting for focused terminal input"
    Just value -> pure value
 where
  nextInput = do
    line <- hGetLine handle
    case wordsPrefix "INPUT " line of
      Just value ->
        Text.unpack
          <$> requireRight
            "decode terminal probe input as UTF-8"
            (TextEncoding.decodeUtf8' (ByteString8.pack value))
      Nothing
        | isJust (wordsPrefix "SIZE " line) -> nextInput
        | otherwise -> failIntegration ("invalid terminal probe report: " <> show line)

wordsPrefix :: String -> String -> Maybe String
wordsPrefix prefix value
  | take (length prefix) value == prefix = Just (drop (length prefix) value)
  | otherwise = Nothing

parseInt :: String -> String -> IO Int
parseInt label value =
  case reads value of
    [(parsed, "")] -> pure parsed
    _ -> failIntegration ("invalid " <> label <> " in terminal size report: " <> show value)

queryWlrRandrOutputNames :: [(String, String)] -> IO [String]
queryWlrRandrOutputNames childEnvironment = do
  payload <- runProcessCapture childEnvironment "wlr-randr" ["--json"]
  outputs <-
    case eitherDecodeStrict' payload of
      Left errorValue ->
        failIntegration
          ( "could not decode wlr-randr --json output: "
              <> errorValue
              <> "; payload="
              <> show payload
          )
      Right value -> pure value
  let names = sort (map wlrRandrOutputName outputs)
  unless (length names == 2 && length (nub names) == 2 && all (not . null) names) $
    failIntegration ("expected two uniquely named wlr-randr outputs, got: " <> show names)
  pure names

configureTwoOutputs :: [(String, String)] -> [String] -> IO ()
configureTwoOutputs childEnvironment outputNames =
  case outputNames of
    [firstOutput, secondOutput] -> do
      _ <-
        runProcessCapture
          childEnvironment
          "wlr-randr"
          [ "--output"
          , firstOutput
          , "--custom-mode"
          , "1024x768"
          , "--pos"
          , "0,0"
          , "--output"
          , secondOutput
          , "--custom-mode"
          , "1600x900"
          , "--pos"
          , "1024,0"
          ]
      announce
        ( "two-output-full: configured "
            <> firstOutput
            <> " as 1024x768 and "
            <> secondOutput
            <> " as 1600x900"
        )
    _ -> failIntegration ("cannot configure unexpected output names: " <> show outputNames)

runProcessCapture :: [(String, String)] -> FilePath -> [String] -> IO ByteString
runProcessCapture = runProcessCaptureWithin assertionTimeoutMicroseconds

runProcessCaptureWithin :: Int -> [(String, String)] -> FilePath -> [String] -> IO ByteString
runProcessCaptureWithin duration childEnvironment command arguments =
  bracket
    (startManagedProcess command childEnvironment (proc command arguments))
    stopManagedProcess
    $ \process -> do
      exitCode <- waitForExitCode duration (managedProcessHandle process) >>= maybe (renderManagedProcessLogs process >>= failIntegration . (("timeout waiting for " <> command <> " exit") <>)) pure
      stdoutBytes <- waitForBoundedLog (managedProcessStdout process)
      unless (exitCode == ExitSuccess) $ do
        logs <- renderManagedProcessLogs process
        failIntegration (command <> " failed with " <> show exitCode <> logs)
      pure stdoutBytes

runProcessOutcome ::
  [(String, String)] ->
  FilePath ->
  [String] ->
  IO (ExitCode, ByteString, ByteString)
runProcessOutcome childEnvironment command arguments =
  bracket
    (startManagedProcess command childEnvironment (proc command arguments))
    stopManagedProcess
    $ \process -> do
      exitCode <- waitForProcessWithTimeout (command <> " exit") process
      stdoutBytes <- waitForBoundedLog (managedProcessStdout process)
      stderrBytes <- waitForBoundedLog (managedProcessStderr process)
      pure (exitCode, stdoutBytes, stderrBytes)

runInputDriver :: [(String, String)] -> [String] -> IO ()
runInputDriver childEnvironment arguments =
  bracket
    (startManagedProcess "wtype" childEnvironment (proc "wtype" arguments))
    stopManagedProcess
    $ \inputProcess -> do
      exitCode <- waitForProcessWithTimeout "wtype exit" inputProcess
      unless (exitCode == ExitSuccess) $ do
        logs <- renderManagedProcessLogs inputProcess
        failIntegration ("wtype failed with " <> show exitCode <> logs)

modKeys :: [(String, String)] -> [String] -> IO ()
modKeys childEnvironment keys = runInputDriver childEnvironment (["-M", "logo"] <> concatMap (\key -> ["-k", key]) keys <> ["-m", "logo"])

modShiftKeys :: [(String, String)] -> [String] -> IO ()
modShiftKeys childEnvironment keys = runInputDriver childEnvironment (["-M", "logo", "-M", "shift"] <> concatMap (\key -> ["-k", key]) keys <> ["-m", "shift", "-m", "logo"])

startManagedProcess :: String -> [(String, String)] -> CreateProcess -> IO ManagedProcess
startManagedProcess label childEnvironment specification = do
  (stdinPipe, stdoutPipe, stderrPipe, processHandle) <-
    createProcess
      specification
        { env = Just childEnvironment
        , std_out = CreatePipe
        , std_err = CreatePipe
        , create_group = True
        , close_fds = True
        }
  case (stdoutPipe, stderrPipe) of
    (Just processStdout, Just processStderr) -> do
      stdoutLog <- startBoundedLog (label <> " stdout") processStdout
      stderrLog <- startBoundedLog (label <> " stderr") processStderr
      pure (ManagedProcess stdinPipe processHandle stdoutLog stderrLog)
        `onException` stopProcessGroup processHandle
    _ -> do
      stopProcessGroup processHandle
      failIntegration ("failed to capture " <> label <> " output")

startBoundedLog :: String -> Handle -> IO BoundedLog
startBoundedLog label handle = do
  bytes <- newIORef ByteString.empty
  finished <- newEmptyMVar
  let capture =
        ByteString.hGetSome handle 4096 >>= \chunk ->
          if ByteString.null chunk
            then hClose handle
            else appendBounded bytes chunk >> capture
  void . forkIO $
    (capture `catch` \(_ :: IOException) -> pure ())
      `finally` putMVar finished ()
  pure (BoundedLog label bytes finished)

waitForBoundedLog :: BoundedLog -> IO ByteString
waitForBoundedLog logCapture = do
  completed <- timeout assertionTimeoutMicroseconds (readMVar (boundedLogFinished logCapture))
  case completed of
    Nothing -> failIntegration ("timeout draining " <> boundedLogLabel logCapture)
    Just () -> readIORef (boundedLogBytes logCapture)

appendBounded :: IORef ByteString -> ByteString -> IO ()
appendBounded bytes chunk =
  atomicModifyIORef' bytes $ \current ->
    let combined = current <> chunk
        excess = ByteString.length combined - logLimit
     in (if excess > 0 then ByteString.drop excess combined else combined, ())

renderManagedProcessLogs :: ManagedProcess -> IO String
renderManagedProcessLogs process = do
  stdoutLog <- renderBoundedLog (managedProcessStdout process)
  stderrLog <- renderBoundedLog (managedProcessStderr process)
  pure ("\n" <> stdoutLog <> "\n" <> stderrLog)

printManagedProcessDiagnostics :: ManagedProcess -> IO ()
printManagedProcessDiagnostics process = do
  status <- getProcessExitCode (managedProcessHandle process)
  logs <- renderManagedProcessLogs process
  hPutStrLn stderr ("client status: " <> show status <> logs)

requireManagedProcessRunning :: String -> ManagedProcess -> IO ()
requireManagedProcessRunning label process =
  getProcessExitCode (managedProcessHandle process) >>= \case
    Nothing -> pure ()
    Just exitCode -> do
      logs <- renderManagedProcessLogs process
      failIntegration (label <> " exited with " <> show exitCode <> logs)

renderBoundedLog :: BoundedLog -> IO String
renderBoundedLog logCapture = do
  bytes <- readIORef (boundedLogBytes logCapture)
  pure ("--- " <> boundedLogLabel logCapture <> " (last 64 KiB) ---\n" <> ByteString8.unpack bytes)

stopManagedProcess :: ManagedProcess -> IO ()
stopManagedProcess process = do
  mapM_ (\handle -> hClose handle `catch` \(_ :: IOException) -> pure ()) (managedProcessStdin process)
  stopProcessGroup (managedProcessHandle process)

stopProcessGroup :: ProcessHandle -> IO ()
stopProcessGroup processHandle = do
  getProcessExitCode processHandle >>= \case
    Just _ -> pure ()
    Nothing -> do
      signalGroup processHandle sigTERM
      waitForExitCode (2 * 1000 * 1000) processHandle >>= \case
        Just _ -> pure ()
        Nothing -> do
          signalGroup processHandle sigKILL
          void (waitForExitCode (2 * 1000 * 1000) processHandle)

signalGroup :: ProcessHandle -> Signal -> IO ()
signalGroup processHandle signal =
  getPid processHandle >>= \case
    Nothing -> pure ()
    Just processId ->
      signalProcessGroup signal processId
        `catch` \(_ :: IOException) -> pure ()

waitForProcessWithTimeout :: String -> ManagedProcess -> IO ExitCode
waitForProcessWithTimeout phase process =
  waitForExitCode assertionTimeoutMicroseconds (managedProcessHandle process) >>= \case
    Nothing -> do
      logs <- renderManagedProcessLogs process
      failIntegration ("timeout waiting for " <> phase <> logs)
    Just exitCode -> pure exitCode

waitForExitCode :: Int -> ProcessHandle -> IO (Maybe ExitCode)
waitForExitCode timeoutMicroseconds processHandle = do
  started <- getMonotonicTimeNSec
  let deadline = started + fromIntegral timeoutMicroseconds * 1000
      loop =
        getProcessExitCode processHandle >>= \case
          Just exitCode -> pure (Just exitCode)
          Nothing -> do
            now <- getMonotonicTimeNSec
            if now >= deadline
              then pure Nothing
              else threadDelay pollIntervalMicroseconds >> loop
  loop

waitForRuntimeExit :: MVar (Either RiverRuntimeError RiverExit) -> IO ()
waitForRuntimeExit sessionResult =
  timeout (2 * 1000 * 1000) (readMVar sessionResult) >>= \case
    Nothing -> pure ()
    Just _ -> pure ()

requireRuntimeExit :: MVar (Either RiverRuntimeError RiverExit) -> IO (Either RiverRuntimeError RiverExit)
requireRuntimeExit sessionResult =
  timeout assertionTimeoutMicroseconds (readMVar sessionResult) >>= \case
    Nothing -> failIntegration "timeout waiting for river runtime shutdown"
    Just result -> pure result

printFixtureDiagnostics ::
  FilePath ->
  ManagedProcess ->
  MVar ManagedProcess ->
  RiverSession ->
  MVar (Either RiverRuntimeError RiverExit) ->
  IO ()
printFixtureDiagnostics fixtureDirectory riverProcess terminalProcess session sessionResult = do
  inventory <- readRiverInventory session
  seats <- readRiverSeatBindings session
  globals <- readWaylandGlobalCatalog (riverWaylandSession session)
  runtimeResult <- tryReadMVar sessionResult
  riverStatus <- getProcessExitCode (managedProcessHandle riverProcess)
  riverLogs <- renderManagedProcessLogs riverProcess
  footDetails <-
    tryReadMVar terminalProcess >>= \case
      Nothing -> pure "foot: not launched"
      Just process -> do
        status <- getProcessExitCode (managedProcessHandle process)
        logs <- renderManagedProcessLogs process
        pure ("foot status: " <> show status <> logs)
  hPutStrLn stderr $
    intercalate
      "\n"
      [ "fixture: " <> fixtureDirectory
      , "Wayland globals: " <> show globals
      , "inventory: " <> show inventory
      , "seat bindings: " <> show seats
      , "runtime result: " <> show runtimeResult
      , "river status: " <> show riverStatus <> riverLogs
      , footDetails
      ]

requireExecutables :: [String] -> IO ()
requireExecutables names = do
  missing <- filterM (fmap (not . isJust) . findExecutable) names
  unless (null missing) $
    failIntegration ("missing enabled-suite prerequisites: " <> intercalate ", " missing)

prepareFixtureDirectories :: FilePath -> IO (FilePath, FilePath)
prepareFixtureDirectories fixtureDirectory = do
  let runtimeDirectory = fixtureDirectory </> "runtime"
      configDirectory = fixtureDirectory </> "config"
      homeDirectory = fixtureDirectory </> "home"
      stateDirectory = fixtureDirectory </> "state"
      cacheDirectory = fixtureDirectory </> "cache"
      dataDirectory = fixtureDirectory </> "data"
  mapM_
    createPrivateDirectory
    [ runtimeDirectory
    , configDirectory
    , homeDirectory
    , stateDirectory
    , cacheDirectory
    , dataDirectory
    ]
  pure (runtimeDirectory, configDirectory)

fixtureEnvironment ::
  [(String, String)] ->
  FilePath ->
  FilePath ->
  [(String, String)]
fixtureEnvironment hostEnvironment runtimeDirectory configDirectory =
  defaultVariable
    "WLR_LIBINPUT_NO_DEVICES"
    "1"
    ( defaultVariable
        "WLR_RENDERER"
        "pixman"
        (filter (not . isIsolatedVariable . fst) hostEnvironment)
    )
    <> [ ("HOME", baseDirectory </> "home")
       , ("XDG_RUNTIME_DIR", runtimeDirectory)
       , ("XDG_CONFIG_HOME", configDirectory)
       , ("XDG_STATE_HOME", baseDirectory </> "state")
       , ("XDG_CACHE_HOME", baseDirectory </> "cache")
       , ("XDG_DATA_HOME", baseDirectory </> "data")
       ]
 where
  baseDirectory = takeDirectory configDirectory

defaultVariable :: String -> String -> [(String, String)] -> [(String, String)]
defaultVariable name fallback environment =
  case lookup name environment of
    Just value | not (null value) -> environment
    _ -> filter ((/= name) . fst) environment <> [(name, fallback)]

replaceEnvironment :: [(String, String)] -> [(String, String)] -> [(String, String)]
replaceEnvironment replacements environment =
  filter ((`notElem` replacementNames) . fst) environment <> replacements
 where
  replacementNames = map fst replacements

requireEnvironmentValue :: String -> [(String, String)] -> IO String
requireEnvironmentValue name environment =
  case lookup name environment of
    Nothing -> failIntegration ("required child environment variable missing: " <> name)
    Just value -> pure value

isIsolatedVariable :: String -> Bool
isIsolatedVariable name =
  "SEKI_CONFIG_" `isPrefixOf` name
    || name
      `elem` [ "WAYLAND_SOCKET"
             , "WAYLAND_DISPLAY"
             , "DISPLAY"
             , "XAUTHORITY"
             , "HOME"
             , "DBUS_SESSION_BUS_ADDRESS"
             , "GTK_IM_MODULE"
             , "QT_IM_MODULE"
             , "XMODIFIERS"
             , "SDL_IM_MODULE"
             , "XDG_RUNTIME_DIR"
             , "XDG_CONFIG_HOME"
             , "XDG_STATE_HOME"
             , "XDG_CACHE_HOME"
             , "XDG_DATA_HOME"
             , "LD_PRELOAD"
             , "WLR_BACKENDS"
             , "WLR_HEADLESS_OUTPUTS"
             ]

createPrivateDirectory :: FilePath -> IO ()
createPrivateDirectory path = createDirectory path >> setFileMode path 0o700

loggingStub :: FilePath -> String
loggingStub launches = "#!/bin/sh\nline=${0##*/}\nfor argument in \"$@\"; do line=\"$line $argument\"; done\nprintf '%s\\n' \"$line\" >> '" <> launches <> "'\n"

writeExecutable :: FilePath -> String -> IO ()
writeExecutable path script = do
  let temporary = path <> ".tmp"
      bytes = TextEncoding.encodeUtf8 (Text.pack script)
  ( bracket
      (openFd temporary WriteOnly defaultFileFlags{creat = Just 0o755, trunc = True, cloexec = True})
      closeFd
      (`writeAll` bytes)
      >> setFileMode temporary 0o755
      >> renameFile temporary path
    )
    `onException` void (try @IOException (removeFile temporary))
 where
  writeAll fd bs = unless (ByteString.null bs) $ do
    written <- fdWrite fd bs
    writeAll fd (ByteString.drop (fromIntegral written) bs)

writeFootConfig :: FilePath -> IO ()
writeFootConfig path =
  writeFile
    path
    ( unlines
        [ "[main]"
        , "font=monospace:size=12"
        , "pad=0x0"
        , "resize-delay-ms=0"
        ]
    )

withUnixListener :: FilePath -> (Socket -> IO value) -> IO value
withUnixListener path = bracket open close
 where
  open = do
    exists <- doesFileExist path
    when exists (removeFile path)
    listener <- socket AF_UNIX Stream defaultProtocol
    (bind listener (SockAddrUnix path) >> listen listener 1 >> pure listener)
      `onException` close listener

riverInitCommand :: FilePath -> FilePath -> String
riverInitCommand executable socketPath =
  shellQuote executable <> " --river-init " <> shellQuote socketPath

riverArguments :: Bool -> FilePath -> FilePath -> [String]
riverArguments enableXwayland executable socketPath =
  (if enableXwayland then [] else ["-no-xwayland"])
    <> ["-c", riverInitCommand executable socketPath]

shellQuote :: String -> String
shellQuote value = "'" <> concatMap quoteCharacter value <> "'"
 where
  quoteCharacter '\'' = "'\\''"
  quoteCharacter character = [character]

requireSetting :: String -> IO String
requireSetting variable = lookupEnv variable >>= maybe (failIntegration (variable <> " is unset; run through ci/run-integration.sh")) pure

requireRight :: (Show errorValue) => String -> Either errorValue value -> IO value
requireRight phase = \case
  Left errorValue -> failIntegration (phase <> " failed: " <> show errorValue)
  Right value -> pure value

assertEqual :: (Eq value, Show value) => String -> value -> value -> IO ()
assertEqual label expected actual =
  unless (actual == expected) $
    failIntegration (label <> ": expected " <> show expected <> ", got " <> show actual)

failIntegration :: String -> IO value
failIntegration = throwIO . IntegrationFailure

announce :: String -> IO ()
announce message = ByteString.hPutStr stderr (TextEncoding.encodeUtf8 (Text.pack ("seki-integration: " <> message <> "\n")))
