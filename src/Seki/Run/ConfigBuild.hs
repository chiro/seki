{-# LANGUAGE LambdaCase #-}

module Seki.Run.ConfigBuild (
  Resources (..),
  BuildOutput (..),
  stderrBuildOutput,
  silentBuildOutput,
  environmentResources,
  resourceVariables,
  withResourceEnvironment,
  renderResources,
  parseResources,
  resource,
  xdg,
  stateDirectory,
  privateDirectory,
  generate,
  generateWith,
  build,
  buildWith,
  buildWithLogTo,
  ValidatedTarget,
  validatedPath,
  validatedLog,
  validatedProfile,
  validatedResources,
  atomicLink,
  installedContext,
  BuildContext (..),
  Resolution (..),
  resolve,
  installedResources,
  installedResourcesMs,
  pathText,
  pathBytes,
  startupBuildArguments,
  candidateResourcesPath,
  readCandidateResources,
  pruneCandidates,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, catch, finally, onException, try)
import Control.Monad (unless, void, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B8
import Data.Char (isDigit)
import Data.List qualified as List
import Data.Maybe (maybeToList)
import Data.Ord (Down (..))
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as TextIO
import Foreign.C.Error (Errno (..), eTXTBSY)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Foreign qualified as Foreign
import GHC.IO.Encoding (getFileSystemEncoding)
import GHC.IO.Exception (IOException (..))
import GHC.IO.Handle (hDuplicate)
import System.Directory hiding (isSymbolicLink)
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (dropTrailingPathSeparator, isAbsolute, normalise, takeDirectory, takeFileName, (</>))
import System.IO
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError, isEOFError)
import System.Posix.Files
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadOnly, ReadWrite, WriteOnly), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Posix.IO.ByteString (fdRead, fdWrite)
import System.Posix.Process (getProcessID)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Posix.Types (Fd, FileMode)
import System.Process

data Resources = Resources {compiler :: FilePath, cabal :: FilePath, environment :: FilePath, templates :: FilePath} deriving (Eq, Show)
data BuildOutput = BuildOutput {buildLogLine :: String -> IO (), buildLogBytes :: BS.ByteString -> IO ()}
data ValidatedTarget = ValidatedTarget {validatedPath :: FilePath, validatedLog :: FilePath, validatedProfile :: FilePath, validatedResources :: Resources} deriving (Eq, Show)
data BuildContext = BuildContext {sessionResources :: Resources, startedThrough :: Maybe (Either String FilePath), configDirectory :: FilePath, buildStateDirectory :: FilePath}

stderrBuildOutput :: BuildOutput
stderrBuildOutput = BuildOutput (hPutStrLn stderr) (BS.hPut stderr)

silentBuildOutput :: BuildOutput
silentBuildOutput = BuildOutput (const (pure ())) (const (pure ()))

installedContext :: IO (Maybe BuildContext)
installedContext =
  lookupEnv "SEKI_CONFIG_GHC" >>= \case
    Nothing -> pure Nothing
    Just _ -> do
      resources <- environmentResources
      launcher <- fmap (resourcePath "LAUNCHER" . Just) <$> lookupEnv "SEKI_CONFIG_LAUNCHER"
      config <- xdg "XDG_CONFIG_HOME" ".config"
      state <- stateDirectory
      pure (Just (BuildContext resources launcher (config </> "seki") state))

data Resolution = Resolution {resolvedResources :: Resources, resolvedWarning :: Maybe String}

resolve :: BuildContext -> IO Resolution
resolve (BuildContext running Nothing _ _) = pure (Resolution running Nothing)
resolve (BuildContext running (Just (Left refusal)) _ _) = pure (Resolution running (Just (refusal <> "; builds use " <> compiler running <> ", which this session runs")))
resolve (BuildContext running (Just (Right launcher)) _ state) =
  try (privateDirectory state >> installedResources 30 state launcher) >>= \answer -> pure $ case answer of
    Right installed
      | installed == running -> Resolution installed Nothing
      | otherwise -> Resolution installed (Just ("this session does not run the installed delivery (installed compiler " <> compiler installed <> ", session compiler " <> compiler running <> "); a recompile builds against the installed delivery"))
    Left (e :: IOException) -> Resolution running (Just ("cannot read the installed delivery through " <> launcher <> " (" <> show e <> "); builds use " <> compiler running <> ", which this session runs"))

installedResources :: Integer -> FilePath -> FilePath -> IO Resources
installedResources seconds = installedResourcesMs (seconds * 1000)

installedResourcesMs :: Integer -> FilePath -> FilePath -> IO Resources
installedResourcesMs milliseconds state launcher = do
  (path, handle) <- openTempHandleCloexec state "resources" ".log" 0o600
  answer <- flip finally (hClose handle) $ do
    withoutSessionResources <- filter (not . List.isPrefixOf "SEKI_CONFIG_" . fst) <$> getEnvironment
    runLogged path handle (Just (milliseconds * 1000000, 65536)) (proc launcher ["--resources"]){env = Just withoutSessionResources}
    hFlush handle
    hSeek handle AbsoluteSeek 0
    BS.hGet handle 65536 >>= pathText
  resources <- either (\message -> ioError (userError (message <> "; " <> path))) pure (parseResources answer)
  removeFile path
  pure resources

resourcesFrom :: (String -> Maybe String) -> Either String Resources
resourcesFrom variable = Resources <$> path "GHC" <*> path "CABAL" <*> path "ENV" <*> path "TEMPLATES"
 where
  path name = resourcePath name (variable ("SEKI_CONFIG_" <> name))

resourceVariables :: Resources -> [(String, FilePath)]
resourceVariables resources = [("SEKI_CONFIG_" <> name, path resources) | (name, path) <- [("GHC", compiler), ("CABAL", cabal), ("ENV", environment), ("TEMPLATES", templates)]]

{- | Replace inherited @SEKI_CONFIG_*@ variables with the given delivery's
resources, keeping @SEKI_CONFIG_LAUNCHER@ so the next session can still query
the installed launcher.
-}
withResourceEnvironment :: Resources -> [(String, String)] -> [(String, String)]
withResourceEnvironment resources inherited =
  resourceVariables resources <> filter (keep . fst) inherited
 where
  keep name = name == "SEKI_CONFIG_LAUNCHER" || not ("SEKI_CONFIG_" `List.isPrefixOf` name)

renderResources :: Resources -> String
renderResources = unlines . map (\(name, path) -> name <> "=" <> path) . resourceVariables

parseResources :: String -> Either String Resources
parseResources answer = resourcesFrom (`lookup` [(name, drop 1 path) | (name, path) <- map (break (== '=')) (lines answer)])

environmentResources :: IO Resources
environmentResources = getEnvironment >>= either (ioError . userError) pure . resourcesFrom . flip lookup

resource :: String -> IO FilePath
resource name = lookupEnv ("SEKI_CONFIG_" <> name) >>= either (ioError . userError) pure . resourcePath name

resourcePath :: String -> Maybe String -> Either String FilePath
resourcePath name = \case
  Just path | isAbsolute path -> Right path
  _ -> Left ("SEKI_CONFIG_" <> name <> " must name an absolute installed resource")

xdg :: String -> FilePath -> IO FilePath
xdg name suffix = do
  value <- lookupEnv name
  case value of
    Just path | isAbsolute path -> pure path
    Just "" -> home
    Nothing -> home
    _ -> ioError (userError (name <> " must be absolute"))
 where
  home = getHomeDirectory >>= \path -> pure (path </> suffix)

stateDirectory :: IO FilePath
stateDirectory = (</> "seki") <$> xdg "XDG_STATE_HOME" ".local/state"

privateDirectory :: FilePath -> IO ()
privateDirectory path = do
  createDirectoryIfMissing True path
  status <- getSymbolicLinkStatus path
  unless (isDirectory status && not (isSymbolicLink status)) (ioError (userError ("unsafe state directory: " <> path)))
  setFileMode path 0o700

generate :: Resources -> FilePath -> IO ()
generate = generateWith stderrBuildOutput

generateWith :: BuildOutput -> Resources -> FilePath -> IO ()
generateWith output resources directory = do
  createDirectoryIfMissing True directory
  mapM_ missing ["Main.hs", "seki-user.cabal", "cabal.project"]
  followInstalled output resources (directory </> "cabal.project")
 where
  missing name = do
    let path = directory </> name
    -- O_EXCL also preserves dangling links and concurrently created files.
    outcome <- try (openFd path WriteOnly defaultFileFlags{exclusive = True, creat = Just 0o600, cloexec = True})
    case outcome of
      Left e | isAlreadyExistsError e -> pure ()
      Left e -> ioError e
      Right fd -> do
        bracket (fdToHandle fd `onException` closeFd fd) hClose $ \handle -> do
          content <- Text.unpack <$> TextIO.readFile (templates resources </> name)
          let rendered = replace "@COMPILER@" (compiler resources) content
          hPutStr handle rendered
        buildLogLine output ("seki: created " <> path)

{- | Point an existing project's compiler at the installed delivery, and strip
any legacy quoted @seki-VERSION.tar.gz@ archive path left by an earlier
delivery. The project outlives the delivery that generated it, and an upgraded
delivery installs the prebuilt seki compiler at a new path. Every other byte
stays.
-}
followInstalled :: BuildOutput -> Resources -> FilePath -> IO ()
followInstalled output resources path = do
  outcome <- try (BS.readFile path)
  case outcome of
    Left e | isDoesNotExistError e -> pure ()
    Left e -> ioError e
    Right content -> do
      let updated = B8.intercalate (B8.singleton '\n') (map line (B8.split '\n' content))
      when (updated /= content) $ do
        canonicalizePath path >>= (`writeAtomic` updated)
        buildLogLine output ("seki: pointed " <> path <> " at the installed seki compiler")
 where
  encoded = encodeUtf8 . Text.pack
  installedCompiler = encoded (compiler resources)
  line text = case B8.strip <$> B8.stripPrefix (B8.pack "with-compiler:") text of
    Just value | value /= installedCompiler && takeFileName (B8.unpack value) == takeFileName (compiler resources) -> B8.pack "with-compiler: " <> installedCompiler
    _ -> stripArchives (B8.split '"' text)
  -- Odd elements of a split on quotes are quoted strings.
  stripArchives = \case
    before : value : after : rest
      | isArchive (takeFileName (B8.unpack value)) ->
          let (before', after') = case B8.uncons after of
                Just (' ', tailAfter) -> (before, tailAfter)
                _ -> case B8.unsnoc before of
                  Just (initBefore, ' ') -> (initBefore, after)
                  _ -> (before, after)
           in stripArchives ((before' <> after') : rest)
      | otherwise -> before <> B8.singleton '"' <> value <> B8.singleton '"' <> stripArchives (after : rest)
    parts -> B8.intercalate (B8.singleton '"') parts
  isArchive name = case stripSuffix ".tar.gz" =<< List.stripPrefix "seki-" name of
    Just version -> not (null version) && all (\c -> isDigit c || c == '.') version
    Nothing -> False
  stripSuffix suffix = fmap reverse . List.stripPrefix (reverse suffix) . reverse

replace :: String -> String -> String -> String
replace needle value = go
 where
  go [] = []
  go text | take (length needle) text == needle = value <> go (drop (length needle) text)
  go (c : rest) = c : go rest

build :: Resources -> FilePath -> FilePath -> IO ValidatedTarget
build = buildWith stderrBuildOutput

buildWith :: BuildOutput -> Resources -> FilePath -> FilePath -> IO ValidatedTarget
buildWith output resources config state = buildWithLogTo output (Resolution resources Nothing) config state (const (pure ()))

buildWithLogTo :: BuildOutput -> Resolution -> FilePath -> FilePath -> (FilePath -> IO ()) -> IO ValidatedTarget
buildWithLogTo output (Resolution resources warning) config state reportLog = bracket (openTempHandleCloexec state "build" ".log" 0o600) (hClose . snd) $ \(logPath, logHandle) -> do
  setFileMode logPath 0o600
  pruneLogs state
  reportLog logPath
  buildLogLine output ("seki: build log: " <> logPath)
  mapM_ (BS.hPut logHandle . encodeUtf8 . Text.pack . (<> "\n") . ("seki: " <>)) (("building against " <> compiler resources) : maybeToList warning)
  cabalConfig <-
    lookupEnv "SEKI_CONFIG_CABAL_CONFIG" >>= \case
      Just path | isAbsolute path -> pure path
      Just _ -> ioError (userError "SEKI_CONFIG_CABAL_CONFIG must be absolute")
      Nothing -> do
        let path = state </> "cabal.config"
        present <- doesPathExist path
        unless present $ writeAtomic path . encodeUtf8 . Text.pack $ "active-repositories: :none\nremote-repo-cache: " <> (state </> "cache") <> "\nstore-dir: " <> (state </> "store") <> "\n"
        pure path
  let command args = (proc (environment resources) (cabal resources : ("--config-file=" <> cabalConfig) : args)){cwd = Just config}
      flags = ["exe:seki-user", "--offline", "--enable-optimization=2", "-j1"]
  ( do
      runLogged logPath logHandle Nothing (command ("build" : flags))
      (binLog, binHandle) <- openTempHandleCloexec state "list-bin" ".log" 0o600
      resolved <- bracket (pure binHandle) hClose $ \handle -> do
        runLogged binLog handle (Just (30 * 1000000000, 65536)) ((command ("list-bin" : flags)){std_err = UseHandle logHandle})
        hFlush handle
        hSeek handle AbsoluteSeek 0
        BS.hGet handle 65536 >>= pathText . B8.strip
      unless (isAbsolute resolved && '\n' `notElem` resolved) (ioError (userError ("invalid Cabal list-bin result: " <> binLog)))
      removeFile binLog
      candidate <- copyCandidateCloexec state resolved
      ( do
          runLogged logPath logHandle (Just (10 * 1000000000, 1048576)) (proc candidate ["--check"])
          hFlush logHandle
          pathBytes (renderResources resources) >>= writeAtomic (candidateResourcesPath candidate)
        )
        `onException` (void (try @IOException (removeFile candidate)) >> void (try @IOException (removeFile (candidateResourcesPath candidate))))
      running <- either (\(_ :: IOException) -> Nothing) Just <$> try getExecutablePath
      pruneCandidates state (candidate : maybeToList running)
      pure (ValidatedTarget candidate logPath (state </> "profile") resources)
    )
    `catch` \(e :: IOException) -> do
      hFlush logHandle
      buildLogLine output (show e)
      size <- hFileSize logHandle
      hSeek logHandle AbsoluteSeek (max 0 (size - 8192))
      BS.hGet logHandle 8192 >>= buildLogBytes output
      ioError (userError (show e <> "; full log: " <> logPath))

{- | Keep the ten newest logs of each kind in the state directory. A failed
step keeps its log for diagnosis, so without this they pile up.
-}
pruneLogs :: FilePath -> IO ()
pruneLogs state = do
  names <- listDirectory state
  mapM_ (prune names) ["build", "list-bin", "resources"]
 where
  prune names kind = do
    let logs = [state </> name | name <- names, kind `List.isPrefixOf` name, ".log" `List.isSuffixOf` name]
    dated <- mapM (\path -> (,path) <$> getModificationTime path) logs
    mapM_ (try @IOException . removeFile . snd) (drop 10 (List.sortOn (Down . fst) dated))

{- | Remove candidate copies and their resource records from the state
directory, keeping only the target of @profile@ and the candidates named in
@keep@ (each with its @resources-<candidate>@ record).
-}
pruneCandidates :: FilePath -> [FilePath] -> IO ()
pruneCandidates state keep = do
  profileTarget <-
    either (\(_ :: IOException) -> Nothing) (Just . (state </>))
      <$> try (readSymbolicLink (state </> "profile"))
  let normDir = dropTrailingPathSeparator . normalise
      stateDir = normDir state
  canonStateDir <- either (\(_ :: IOException) -> stateDir) normDir <$> try (canonicalizePath state)
  let stateDirs = [stateDir, canonStateDir]
      keepName path =
        let normalized = normalise path
         in [takeFileName normalized | normDir (takeDirectory normalized) `elem` stateDirs]
  kept <-
    concat
      <$> mapM
        ( \path -> do
            canon <- either (\(_ :: IOException) -> []) keepName <$> try (canonicalizePath path)
            pure (keepName path <> canon)
        )
        (maybeToList profileTarget <> keep)
  names <- listDirectory state
  mapM_ (removeUnused kept) names
 where
  isCandidateName = List.isPrefixOf "candidate"
  removeUnused kept name = case List.stripPrefix "resources-" name of
    Just candidate | isCandidateName candidate && candidate `notElem` kept -> void (try @IOException (removeFile (state </> name)))
    _ | isCandidateName name && name `notElem` kept -> void (try @IOException (removeFile (state </> name)))
    _ -> pure ()

runLogged :: FilePath -> Handle -> Maybe (Integer, Integer) -> CreateProcess -> IO ()
runLogged path handle bound command = do
  hFlush handle
  start <- getMonotonicTimeNSec
  initialSize <- hFileSize handle
  let errors = case std_err command of
        Inherit -> UseHandle handle
        stream -> stream
      output = command{std_in = NoStream, std_out = UseHandle handle, std_err = errors, create_group = True}
  let acquire = do
        outCopy <- hDuplicate handle
        errCopy <-
          ( case errors of
              UseHandle errHandle -> hDuplicate errHandle
              _ -> hDuplicate handle
          )
            `onException` hClose outCopy
        created@(_, _, _, process) <-
          createProcessRetryingBusy output{std_out = UseHandle outCopy, std_err = UseHandle errCopy}
            `onException` (hClose outCopy >> hClose errCopy)
        hClose outCopy
        hClose errCopy
        pid <- getPid process
        pure (created, pid)
  bracket acquire cleanup $ \((_, _, _, process), _) -> do
    let poll = do
          code <- getProcessExitCode process
          size <- hFileSize handle
          now <- getMonotonicTimeNSec
          when (maybe False (\(limitNS, bytes) -> toInteger (now - start) > limitNS || size - initialSize > bytes) bound) $
            ioError (userError ("subprocess time/output limit exceeded: " <> path))
          case code of
            Nothing -> threadDelay 10000 >> poll
            Just ExitSuccess -> pure ()
            Just failure -> ioError (userError ("subprocess failed: " <> show failure <> "; " <> path))
    poll
 where
  cleanup ((_, _, _, process), pid) = do
    mapM_ (\p -> signalProcessGroup sigKILL p `catch` \(_ :: IOException) -> pure ()) pid
    let reap :: Int -> IO ()
        reap remaining =
          getProcessExitCode process >>= \code -> case code of
            Nothing | remaining > 0 -> threadDelay 10000 >> reap (remaining - 1)
            Nothing -> ioError (userError "subprocess did not exit after SIGKILL")
            Just _ -> pure ()
    reap 100

{- | Retry transient @ETXTBSY@ when spawning a freshly written executable.
Even when writable descriptors carry @O_CLOEXEC@, a concurrent thread's
@fork@\/@vfork@ can temporarily hold a copy of the descriptor until the child
reaches @execve@.
-}
createProcessRetryingBusy :: CreateProcess -> IO (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle)
createProcessRetryingBusy command = go (25 :: Int) 500
 where
  go remaining delay =
    try @IOException (createProcess command) >>= \case
      Right created -> pure created
      Left e
        | remaining > 0 && fmap Errno (ioe_errno e) == Just eTXTBSY ->
            threadDelay delay >> go (remaining - 1) (min 10000 (delay * 2))
        | otherwise -> ioError e

{- | Create a private temporary file with @O_CLOEXEC@, so concurrent process
spawns never keep its descriptor open past @execve@.
-}
openTempCloexec :: FilePath -> String -> String -> OpenMode -> FileMode -> IO (FilePath, Fd)
openTempCloexec directory prefix suffix openMode mode = do
  pid <- getProcessID
  tick <- getMonotonicTimeNSec
  let attempt :: Int -> IO (FilePath, Fd)
      attempt n = do
        let path = directory </> (prefix <> "-" <> show pid <> "-" <> show tick <> "-" <> show n <> suffix)
        try (openFd path openMode defaultFileFlags{exclusive = True, creat = Just mode, cloexec = True}) >>= \case
          Right fd -> pure (path, fd)
          Left e | isAlreadyExistsError e -> attempt (n + 1)
          Left e -> ioError e
  attempt 0

openTempHandleCloexec :: FilePath -> String -> String -> FileMode -> IO (FilePath, Handle)
openTempHandleCloexec directory prefix suffix mode = do
  (path, fd) <- openTempCloexec directory prefix suffix ReadWrite mode
  handle <- fdToHandle fd `onException` closeFd fd
  hSetBinaryMode handle True `onException` hClose handle
  pure (path, handle)

-- | Copy a built executable into a private @0500@ candidate using @O_CLOEXEC@ descriptors.
copyCandidateCloexec :: FilePath -> FilePath -> IO FilePath
copyCandidateCloexec state resolved = do
  (candidate, destFd) <- openTempCloexec state "candidate" "" WriteOnly 0o600
  ( do
      ( bracket
          (openFd resolved ReadOnly defaultFileFlags{cloexec = True})
          closeFd
          (`copyFd` destFd)
        )
        `finally` closeFd destFd
      setFileMode candidate 0o500
      pure candidate
    )
    `onException` void (try @IOException (removeFile candidate))

copyFd :: Fd -> Fd -> IO ()
copyFd srcFd destFd = loop
 where
  loop =
    try @IOException (fdRead srcFd 65536) >>= \case
      Left e | isEOFError e -> pure ()
      Left e -> ioError e
      Right chunk -> unless (BS.null chunk) (writeAll destFd chunk >> loop)
  writeAll fd bytes = unless (BS.null bytes) $ do
    written <- fdWrite fd bytes
    writeAll fd (BS.drop (fromIntegral written) bytes)

{- | Replace a file in one step, so a reader sees its old bytes or its new ones.
The new file keeps the old one's permissions, or is private when there was
none.
-}
writeAtomic :: FilePath -> BS.ByteString -> IO ()
writeAtomic path bytes = do
  mode <- either (const Nothing) (Just . intersectFileModes accessModes . fileMode) <$> try @IOException (getFileStatus path)
  (temporary, handle) <- openTempHandleCloexec (takeDirectory path) (takeFileName path <> "-next") "" 0o600
  (BS.hPut handle bytes >> hClose handle >> mapM_ (setFileMode temporary) mode >> renameFile temporary path) `onException` (hClose handle >> removeFile temporary)

-- | The 'FilePath' the operating system knows by these bytes.
pathText :: BS.ByteString -> IO String
pathText bytes = getFileSystemEncoding >>= \encoding -> BS.useAsCStringLen bytes (Foreign.peekCStringLen encoding)

-- | The bytes the operating system knows a path by.
pathBytes :: String -> IO BS.ByteString
pathBytes text = getFileSystemEncoding >>= \encoding -> Foreign.withCStringLen encoding text BS.packCStringLen

-- | Arguments the launcher passes to the shipped default runtime when no profile exists yet.
startupBuildArguments :: [String]
startupBuildArguments = ["--startup-build"]

-- | Sidecar recording the delivery resources a candidate was built from.
candidateResourcesPath :: FilePath -> FilePath
candidateResourcesPath candidate = takeDirectory candidate </> ("resources-" <> takeFileName candidate)

-- | Read the delivery resources recorded for a candidate, if present and valid.
readCandidateResources :: FilePath -> IO (Maybe Resources)
readCandidateResources candidate =
  try @IOException (BS.readFile (candidateResourcesPath candidate) >>= pathText) >>= \case
    Right text | Right resources <- parseResources text -> pure (Just resources)
    _ -> pure Nothing

atomicLink :: FilePath -> FilePath -> IO ()
atomicLink target profile = do
  temporary <- createTempSymbolicLink (takeDirectory profile) "profile-link" target
  renameFile temporary profile `onException` removeFile temporary

createTempSymbolicLink :: FilePath -> String -> FilePath -> IO FilePath
createTempSymbolicLink directory prefix target = do
  pid <- getProcessID
  tick <- getMonotonicTimeNSec
  let attempt :: Int -> IO FilePath
      attempt n = do
        let path = directory </> (prefix <> "-" <> show pid <> "-" <> show tick <> "-" <> show n)
        try (createSymbolicLink target path) >>= \case
          Right () -> pure path
          Left e | isAlreadyExistsError e -> attempt (n + 1)
          Left e -> ioError e
  attempt 0
