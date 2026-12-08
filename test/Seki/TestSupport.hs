module Seki.TestSupport (
  ProcessLock,
  newProcessLock,
  withProcessShared,
  withProcessExclusive,
  defaultQuickCheckTests,
) where

import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, writeTVar)
import Control.Exception (bracket_)
import Test.Tasty.Options (singleOption)
import Test.Tasty.QuickCheck (QuickCheckTests (..))
import Test.Tasty.Runners (TestTree (PlusTestOptions))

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
defaultQuickCheckTests n = PlusTestOptions (singleOption (QuickCheckTests n) <>)
