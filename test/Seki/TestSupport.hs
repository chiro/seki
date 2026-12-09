{-# LANGUAGE CPP #-}

module Seki.TestSupport (
  ProcessLock,
  newProcessLock,
  withProcessShared,
  withProcessExclusive,
  defaultQuickCheckTests,
  assertNoFdLeak,
  orderedTestGroup,
  withSocketTempDirectory,
) where

import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, writeTVar)
import Control.Exception (IOException, bracket_, try)
import Control.Monad (unless)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import System.Directory (getSymbolicLinkTarget, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withTempDirectory)
import System.Mem (performGC)
import Test.Tasty (DependencyType, TestName, TestTree)
#if MIN_VERSION_tasty(1,5,4)
import Test.Tasty (dependentTestGroup)
#else
import Test.Tasty (sequentialTestGroup)
#endif
import Test.Tasty.HUnit (assertFailure)
import Test.Tasty.Options (singleOption)
import Test.Tasty.QuickCheck (QuickCheckTests (..))
import Test.Tasty.Runners qualified as Runners
import Text.Read (readMaybe)

-- | Coordinates tests that read or spawn under process-global state with tests that mutate it.
newtype ProcessLock = ProcessLock (TVar (Int, Bool))

newProcessLock :: IO ProcessLock
newProcessLock = ProcessLock <$> newTVarIO (0, False)

-- | Shared access for tests that spawn subprocesses or read process environment without mutating globals.
withProcessShared :: IO ProcessLock -> IO a -> IO a
withProcessShared acquire action = do
  ProcessLock state <- acquire
  bracket_ (atomically (enter state)) (atomically (leave state)) action
 where
  enter state = do
    (readers, writing) <- readTVar state
    check (not writing)
    writeTVar state (readers + 1, False)
  leave state = modifyTVar' state (\(readers, writing) -> (readers - 1, writing))

-- | Exclusive access for tests that mutate process environment, redirect standard descriptors, or reap all children.
withProcessExclusive :: IO ProcessLock -> IO a -> IO a
withProcessExclusive acquire action = do
  ProcessLock state <- acquire
  bracket_ (atomically (enter state)) (atomically (leave state)) action
 where
  enter state = do
    (readers, writing) <- readTVar state
    check (readers == 0 && not writing)
    writeTVar state (0, True)
  leave state = modifyTVar' state (\(readers, _) -> (readers, False))

{- | Set a default QuickCheck trial count that CLI @--quickcheck-tests@ can
still override, including to Tasty's built-in default of 100.
-}
defaultQuickCheckTests :: Int -> TestTree -> TestTree
defaultQuickCheckTests n = Runners.PlusTestOptions (singleOption (QuickCheckTests n) <>)

{- | A temporary directory for Unix socket fixtures. It lives under @/tmp@,
not @$TMPDIR@, because a socket path longer than 107 bytes cannot be bound.
-}
withSocketTempDirectory :: String -> (FilePath -> IO a) -> IO a
withSocketTempDirectory = withTempDirectory "/tmp"

orderedTestGroup :: TestName -> DependencyType -> [TestTree] -> TestTree
#if MIN_VERSION_tasty(1,5,4)
orderedTestGroup = dependentTestGroup
#else
orderedTestGroup = sequentialTestGroup
#endif

{- | Verify that @/proc/self/fd@ returns to baseline after running an action.
Callers must run inside a sequential phase where no other test threads are
opening or closing descriptors concurrently.
-}
assertNoFdLeak :: IO a -> IO a
assertNoFdLeak action = do
  performGC
  before <- snapshotOpenFds
  result <- action
  after <- snapshotOpenFds
  let leaked = Map.differenceWith (\afterTarget beforeTarget -> if afterTarget == beforeTarget then Nothing else Just afterTarget) after before
  unless (Map.size after <= Map.size before && Map.null leaked) $
    assertFailure
      ( "descriptor leak detected: before="
          <> show (Map.size before)
          <> ", after="
          <> show (Map.size after)
          <> ", unexpected open descriptors="
          <> show (Map.toList leaked)
      )
  pure result

snapshotOpenFds :: IO (Map Int FilePath)
snapshotOpenFds = do
  entries <- listDirectory "/proc/self/fd"
  pairs <- traverse resolve entries
  pure (Map.fromList (catMaybes pairs))
 where
  resolve entry = case readMaybe entry of
    Nothing -> pure Nothing
    Just fdNum ->
      either (const Nothing) (Just . (fdNum,))
        <$> try @IOException (getSymbolicLinkTarget ("/proc/self/fd" </> entry))
