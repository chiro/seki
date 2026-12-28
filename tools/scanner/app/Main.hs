module Main (main) where

import Control.Monad (forM_, unless)
import Data.Either (partitionEithers)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Utf8
import Seki.Scanner.Generate (GenerationConfig (..), generateProtocolModule, splitModuleReference)
import Seki.Scanner.IR (Protocol (protocolName))
import Seki.Scanner.Parse (ScannerError, parseProtocolFile, validateProtocols)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory)
import System.IO (hPrint, hPutStrLn, stderr)

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    "validate" : paths | not (null paths) -> validateCommand paths
    "generate" : moduleName : sourceLabel : sourcePin : outputPath : primaryPath : references ->
      generateCommand moduleName sourceLabel sourcePin outputPath primaryPath references
    _ -> usage

validateCommand :: [FilePath] -> IO ()
validateCommand paths = do
  protocols <- parseProtocols paths
  case validateProtocols protocols of
    Left errors -> do
      forM_ errors (hPutStrLn stderr . formatError)
      exitFailure
    Right validated -> putStrLn ("validated " <> show (length validated) <> " protocol file(s)")

generateCommand :: String -> String -> String -> FilePath -> FilePath -> [String] -> IO ()
generateCommand moduleName sourceLabel sourcePin outputPath primaryPath references = do
  let (referenceModules, referencePaths) = unzip (map splitModuleReference references)
  protocols <- parseProtocols (primaryPath : referencePaths)
  target <- case protocols of
    [] -> fail "generate command requires a primary protocol"
    protocol : _ -> pure protocol
  let config =
        GenerationConfig
          { generationModuleName = Text.pack moduleName
          , generationSourcePath = Text.pack sourceLabel
          , generationSourcePin = Text.pack sourcePin
          , generationReferenceModules =
              Map.fromList
                [ (protocolName protocol, referenceModule)
                | (protocol, Just referenceModule) <- zip (drop 1 protocols) referenceModules
                ]
          }
  generated <- case generateProtocolModule config protocols target of
    Left errorValue -> do
      hPrint stderr errorValue
      exitFailure
    Right source -> pure source
  createDirectoryIfMissing True (takeDirectory outputPath)
  Utf8.writeFile outputPath generated

parseProtocols :: [FilePath] -> IO [Protocol]
parseProtocols paths = do
  results <- mapM parseProtocolFile paths
  let (parseErrors, protocols) = partitionEithers results
  unless (null parseErrors) $ do
    forM_ parseErrors (hPutStrLn stderr . formatError)
    exitFailure
  pure protocols

usage :: IO value
usage = do
  hPutStrLn stderr "usage: seki-scanner validate PROTOCOL.xml..."
  hPutStrLn stderr "       seki-scanner generate MODULE SOURCE PIN OUTPUT PRIMARY.xml [[MODULE=]REFERENCE.xml...]"
  exitFailure

formatError :: ScannerError -> String
formatError = show
