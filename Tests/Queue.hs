{-# LANGUAGE FlexibleInstances, MultiParamTypeClasses, TypeFamilies #-}

module Queue (queueTests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar)
import Control.Monad (when)
import Data.FileCache.Background (DoTask(..), enqueueTasks, TaskPriority(Prebuild, Requested), TaskStatus(Incomplete), startTaskQueueWith)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Test.HUnit

-- | Tasks that record their key as they run.  Task 1 waits at the
-- gate, so that whatever is queued meanwhile is waiting when it ends.
-- Task 13 throws.
data Recorder = Recorder (IORef [Int]) (MVar ())

instance DoTask Int Recorder where
  type TaskResult Int = ()
  doTask (Recorder done gate) k = do
    when (k == 1) (readMVar gate)
    when (k == 13) (ioError (userError "task 13"))
    modifyIORef done (k :)
  pollTask _ _ = pure Incomplete

queueTests :: Test
queueTests = TestList [turnsTest, failureTest, priorityTest, promoteTest, reservedTest]

-- | A batch queued while another is running gets the next turn, and
-- after that the two alternate.
turnsTest :: Test
turnsTest = TestCase $ do
  done <- newIORef []
  gate <- newEmptyMVar
  queue <- startTaskQueueWith 1 (Recorder done gate)
  _ <- enqueueTasks queue Requested [1, 2, 3, 4, 5]
  threadDelay 100000 -- the worker takes task 1 and waits at the gate
  _ <- enqueueTasks queue Requested [101, 102]
  putMVar gate ()
  order <- finished done 7 (500 :: Int)
  assertEqual "batches take turns" [1, 101, 2, 102, 3, 4, 5] order

-- | A task that throws does not stop the worker.
failureTest :: Test
failureTest = TestCase $ do
  done <- newIORef []
  gate <- newEmptyMVar
  queue <- startTaskQueueWith 1 (Recorder done gate)
  _ <- enqueueTasks queue Requested [12, 13, 14]
  _ <- enqueueTasks queue Requested [201]
  order <- finished done 3 (500 :: Int)
  assertEqual "the queue survives a failed task" [12, 201, 14] order

-- | Requested tasks go ahead of prebuilds, whenever they were queued,
-- and a task already waiting or running is not queued twice.
priorityTest :: Test
priorityTest = TestCase $ do
  done <- newIORef []
  gate <- newEmptyMVar
  queue <- startTaskQueueWith 1 (Recorder done gate)
  _ <- enqueueTasks queue Requested [1]
  threadDelay 100000
  _ <- enqueueTasks queue Prebuild [21, 22, 23]
  added <- enqueueTasks queue Requested [1, 31, 32]
  again <- enqueueTasks queue Prebuild [21, 31]
  putMVar gate ()
  order <- finished done 6 (500 :: Int)
  assertEqual "running task is not queued again" [31, 32] added
  assertEqual "waiting tasks are not queued again" [] again
  assertEqual "requested before prebuild" [1, 31, 32, 21, 22, 23] order

-- | Asking for a waiting prebuild moves it up, and it runs once.
promoteTest :: Test
promoteTest = TestCase $ do
  done <- newIORef []
  gate <- newEmptyMVar
  queue <- startTaskQueueWith 1 (Recorder done gate)
  _ <- enqueueTasks queue Requested [1]
  threadDelay 100000
  _ <- enqueueTasks queue Prebuild [21, 22, 23]
  _ <- enqueueTasks queue Requested [23]
  putMVar gate ()
  order <- finished done 4 (500 :: Int)
  threadDelay 50000
  order' <- finished done 5 (0 :: Int)
  assertEqual "promoted task goes first" [1, 23, 21, 22] order
  assertEqual "and is not run again" order order'

-- | With two workers, one is kept for requested tasks: a prebuild that
-- blocks does not stop them.
reservedTest :: Test
reservedTest = TestCase $ do
  done <- newIORef []
  gate <- newEmptyMVar
  queue <- startTaskQueueWith 2 (Recorder done gate)
  _ <- enqueueTasks queue Prebuild [1, 41]
  threadDelay 100000 -- the unreserved worker waits at the gate
  _ <- enqueueTasks queue Requested [51, 52]
  order <- finished done 2 (500 :: Int)
  threadDelay 50000
  order' <- finished done 3 (0 :: Int)
  putMVar gate ()
  assertEqual "requested tasks run beside a blocked prebuild" [51, 52] order
  assertEqual "the reserved worker leaves prebuilds alone" order order'

finished :: IORef [Int] -> Int -> Int -> IO [Int]
finished done n tries = do
  ks <- readIORef done
  if length ks >= n || tries == 0
    then pure (reverse ks)
    else threadDelay 10000 >> finished done n (tries - 1)
