module Seki.Run.LogTest (tests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, bracket_, finally, throwIO)
import Data.ByteString qualified as ByteString
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List ((\\))
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Seki.Internal.Config (def)
import Seki.Run.Config (policyConfigOf)
import Seki.Run.ConfigBuild (BuildOutput (..), stderrBuildOutput)
import Seki.Run.Policy (PolicyConfig (..))
import Seki.Run.Restart (Launch (..), RestartRefusal (..), execRestart)
import Seki.TestSupport (ProcessLock, withProcessExclusive)
import Seki.Wire.Transport (ConnectionDiscoveryError (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), closeFd, defaultFileFlags, dup, dupTo, openFd)
import System.Posix.Types (Fd (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

tests :: IO ProcessLock -> TestTree
tests lock =
  testGroup
    "session log"
    [ testCase "long lines logged from two threads stay whole" $
        withProcessExclusive lock $
          withSystemTempDirectory "seki-log" $ \directory -> do
            let file = directory </> "session.log"
                numbered size char = [show n <> replicate size char | n <- [1 .. 50 :: Int]]
                policyLines = numbered 2455 '\955'
                buildLines = numbered 10000 'b'
            withStderrTo file $ do
              done <- newEmptyMVar
              _ <- forkIO (mapM_ (buildLogLine stderrBuildOutput) buildLines `finally` putMVar done ())
              mapM_ (policyLog (policyConfigOf def)) policyLines
              takeMVar done
            logged <- lines . Text.unpack . decodeUtf8Lenient <$> ByteString.readFile file
            assertEqual "lines that are not whole in the log" 0 (length ((map ("seki: " <>) policyLines <> buildLines) \\ logged))
    , testCase "a log line that cannot be written is ignored and does not stop a restart" $
        withProcessExclusive lock $ do
          execed <- newIORef False
          let launch =
                Launch
                  { launchFirstTarget = Left XdgRuntimeDirMissing
                  , launchReconnectTarget = Left XdgRuntimeDirMissing
                  , launchTarget = Right "/opt/seki"
                  , launchStateDir = Left NoStateDirectory
                  , launchExec = \_ _ _ -> writeIORef execed True >> throwIO (userError "exec disabled in tests")
                  }
          failure <- withStderrTo "/dev/full" $ do
            policyLog (policyConfigOf def) "lost"
            execRestart launch "restore.state"
          readIORef execed >>= assertBool ("the restart did not reach exec: " <> show failure)
    ]

withStderrTo :: FilePath -> IO a -> IO a
withStderrTo file action =
  bracket (dup (Fd 2)) closeFd $ \saved ->
    bracket (openFd file WriteOnly defaultFileFlags{creat = Just 0o600}) closeFd $ \target ->
      bracket_ (dupTo target (Fd 2)) (dupTo saved (Fd 2)) action
