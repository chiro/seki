{-# LANGUAGE LambdaCase #-}

module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad (void)
import Seki.Run.ConfigBuild
import Seki.Run.IPCClient (runClient)
import System.Environment (getArgs, getEnvironment, lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (readSymbolicLink)
import System.Posix.Process (executeFile)

-- Launcher arguments never reach a user configuration except for Restore.
data Options = Start | Build | Check | Restore FilePath

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> launch Start
    ["--build"] -> launch Build
    ["--check"] -> launch Check
    ["--recompile"] -> runClient ["recompile"]
    ["--resources"] -> try environmentResources >>= either (\(err :: IOException) -> diagnostic ("seki: " <> show err) >> exitFailure) (putStr . renderResources)
    ["--restore", file] | take 2 file /= "--" -> launch (Restore file)
    _ -> diagnostic "usage: seki [--build | --check | --recompile | --resources | --restore FILE]" >> exitFailure

launch :: Options -> IO ()
launch option = do
  result <- try $ case option of
    Restore file -> do
      state <- stateDirectory
      executeFile (state </> "profile") False ["--restore", file] Nothing
    Check -> do
      (_, candidate) <- buildCandidate
      diagnostic ("seki: candidate validated: " <> validatedPath candidate)
    Build -> do
      (state, candidate) <- buildCandidate
      atomicLink (validatedPath candidate) (state </> "profile")
      diagnostic ("seki: profile updated: " <> validatedPath candidate)
    Start -> do
      state <- stateDirectory
      privateDirectory state
      let profile = state </> "profile"
      try @IOException (readSymbolicLink profile) >>= \case
        Right target -> do
          env <- profileEnvironment (state </> target)
          executeFile profile False [] env
        Left err | isDoesNotExistError err -> do
          diagnostic "seki: no profile yet; starting shipped default WM while configuration builds"
          startDefault
        Left _ -> executeFile profile False [] Nothing
  case result of
    Right () -> pure ()
    Left (err :: IOException) -> do
      diagnostic ("seki: " <> show err)
      case option of
        Start -> do
          diagnostic "seki: attempting shipped default WM"
          startDefault
        _ -> exitFailure
 where
  buildCandidate = do
    resources <- environmentResources
    config <- xdg "XDG_CONFIG_HOME" ".config"
    state <- stateDirectory
    privateDirectory state
    generate resources (config </> "seki")
    candidate <- build resources (config </> "seki") state
    pure (state, candidate)
  startDefault = do
    fallback <- try (resource "DEFAULT" >>= \path -> executeFile path False startupBuildArguments Nothing)
    case fallback of
      Left (e :: IOException) -> diagnostic ("seki: default exec failed: " <> show e)
      Right () -> pure ()
    exitFailure

profileEnvironment :: FilePath -> IO (Maybe [(String, String)])
profileEnvironment candidate =
  lookupEnv "SEKI_CONFIG_LAUNCHER" >>= \case
    Nothing -> pure Nothing
    Just _ ->
      readCandidateResources candidate >>= \case
        Nothing -> pure Nothing
        Just recorded -> do
          let overrides = resourceVariables recorded
          inherited <- filter ((`notElem` map fst overrides) . fst) <$> getEnvironment
          pure (Just (overrides <> inherited))

diagnostic :: String -> IO ()
diagnostic message = void (try @IOException (hPutStrLn stderr message))
