-- | A queue of tasks, such as image builds, run by a background thread

{-# LANGUAGE DeriveAnyClass, DeriveLift, FunctionalDependencies, GADTs, LambdaCase, OverloadedStrings, PackageImports, RecordWildCards, TemplateHaskell, TupleSections, TypeOperators #-}

module Data.FileCache.Background
  ( TaskQueue(TaskQueue, _taskThreads)
  , TaskPriority(Prebuild, Requested)
  , HasTaskSet(lookTasks, overTasks)
  , HasTaskQueue(taskQueue)
  , HasTasks
  , startTaskQueue
  , startTaskQueueWith
  , stopTaskQueue
  , withTaskQueue
  , enqueueTasks
  , taskCounts
  , DoTask(doTask, pollTask, TaskResult)
  , TaskStatus(Incomplete, Complete)
  , checkTask
  , queueTasks
  , MonadFromIO
  ) where

import Control.Concurrent as IO (killThread, ThreadId{-, threadDelay-})
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, retry, TVar, writeTVar)
import Control.Concurrent.Thread (forkIO, Result)
import GHC.Conc (getNumProcessors)
import Control.Exception ({-AsyncException(ThreadKilled),-} catch, fromException, SomeAsyncException, throwIO, try)
import Control.Lens
import Control.Monad (unless, void)
import Control.Monad.Catch (bracket, MonadCatch, MonadMask, SomeException)
import Control.Monad.Except (MonadError)
import Control.Monad.Reader (ask, MonadReader)
import Control.Monad.Trans (liftIO, MonadIO)
import Data.ListLike ( show )
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map (delete, findWithDefault, fromList, insert, insertWith, lookup, size, union)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq (singleton, ViewL((:<)), viewl)
import Data.Set as Set (delete, difference, fromList, insert, notMember, Set, size, toList, union)
import qualified Data.Set as Set (filter)
import GHC.Stack (HasCallStack)
import Language.Haskell.TH.Instances ()
import Prelude hiding (length, show)
import SeeReason.Errors (ConvertError, fromIO)
import SeeReason.Log (alog)
import System.Log.Logger (Priority(..))

-- | An enhanced MonadIO that catches synchronous exceptions and adds
-- them to the error monad.
type MonadFromIO e m =
  (MonadIO m,
   MonadCatch m,
   MonadError e m,
   ConvertError SomeException (Either SomeException e))

-- | How soon a task is wanted.  A worker always takes the most
-- urgent task there is, so a 'Prebuild' task runs only when nobody is
-- waiting for anything.
data TaskPriority
  = Prebuild
  -- ^ Work done ahead of time because it will probably be asked for:
  -- the scaled copies of an image that was just uploaded or edited.
  | Requested
  -- ^ Work a request is waiting for.
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The tasks that have been asked for and not finished.
--
-- Each element of '_fresh' and '_rotation' is one batch: the tasks a
-- single 'enqueueTasks' call asked for.  Batches of one priority take
-- turns, one task each.  Running them in the order they arrived let a
-- PDF that needed five hundred images hold up someone else's three
-- thumbnails until all five hundred were built; now the thumbnails
-- are done after six.  A batch that has not had a turn is in '_fresh'
-- and goes first, so a newcomer's first task is next.
--
-- '_waiting' has the priority of every task not yet started.  A task
-- asked for again at a higher priority is put in a second batch and
-- its entry here raised; the copy in the old batch no longer matches
-- and is dropped when its turn comes.
data Pending key =
  Pending
  { _fresh :: Map TaskPriority (Seq [key])
  , _rotation :: Map TaskPriority (Seq [key])
  , _waiting :: Map key TaskPriority
  , _running :: Set key
  }

data TaskQueue key =
  TaskQueue
  { _taskPending :: TVar (Pending key)
  , _taskThreads :: [(ThreadId, IO (Result ()))]
  }

-- | We need to be able to determine whether a task has successfully
-- completed so we can abandon further effort to perform it.
data TaskStatus result = Incomplete | Complete result deriving Show

-- | Find the field containing the task queue
class (Ord key, Show key) => HasTaskQueue key queue | queue -> key where
  taskQueue :: queue -> TaskQueue key

-- | Maintain and monitor a task queue.
class MonadFromIO e m => HasTaskSet key e m where
  lookTasks :: m (Set key)
  overTasks :: (Set key -> Set key) -> m ()

type HasTasks key queue e m =
  (HasTaskSet key e m,
   HasTaskQueue key queue,
   DoTask key queue)

instance (Ord key, Show key) => HasTaskQueue key (TaskQueue key) where taskQueue = id
instance (Ord key, Show key) => HasTaskQueue key (a, b, TaskQueue key) where taskQueue = view _3

-- | Class of types that represent tasks.  The task monad is limited
-- to IO because it occurs inside of 'forkIO'.
class DoTask key queue | queue -> key where
  type TaskResult key
  doTask :: HasCallStack => queue -> key -> IO (TaskResult key)
  pollTask :: HasCallStack => queue -> key -> IO (TaskStatus (TaskResult key))

-- | 'startTaskQueueWith' a worker for each processor the machine has,
-- and no fewer than three.  What the tasks do is mostly run other
-- programs -- to scale an image, to typeset a document -- so it is
-- the processors that limit how many are worth running at once, not
-- the capabilities of this program's runtime.
startTaskQueue ::
  forall key queue. (DoTask key queue, Ord key, Show key, HasCallStack)
  => queue
  -> IO (TaskQueue key)
startTaskQueue queue = do
  processors <- getNumProcessors
  startTaskQueueWith (max 3 processors) queue

-- | Fork worker threads into the background that loop forever taking
-- the most urgent task and running it.  When there is more than one
-- worker a third of them, and at least one, take only 'Requested'
-- tasks, so that prebuilding never occupies them all and a request
-- waits at most for the tasks of other requests.
startTaskQueueWith ::
  forall key queue. (DoTask key queue, Ord key, Show key, HasCallStack)
  => Int
  -> queue
  -> IO (TaskQueue key)
startTaskQueueWith count queue = do
  pending <- newTVarIO (Pending mempty mempty mempty mempty)
  alog INFO ("Background task queue starting, " <> show count <> " workers")
  TaskQueue pending <$> mapM (\least -> forkIO (worker pending least `catch` handler)) leasts
  where
    leasts :: [TaskPriority]
    leasts = take (max 1 count) (replicate reserved Requested <> repeat minBound)
    reserved = if count > 1 then max 1 (count `div` 3) else 0
    -- This is the background task.  It is limited to IO by forkIO.
    worker :: TVar (Pending key) -> TaskPriority -> IO ()
    worker pending least = do
      k <- atomically $ do
        (k, p) <- maybe retry pure . nextTask least =<< readTVar pending
        writeTVar pending p
        pure k
      -- A task that throws must not end the worker, or everything
      -- queued after it waits until the server restarts.
      -- Asynchronous exceptions still end it, via @handler@.
      result <- try (doTask @key queue k)
      count' <- atomically $ do
        modifyTVar' pending (\p -> p {_running = Set.delete k (_running p)})
        Map.size . _waiting <$> readTVar pending
      let remaining = show count' <> " tasks remaining"
      case result of
        Left (e :: SomeException)
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> alog ERROR ("Failed " <> show k <> ": " <> show e <> ", " <> remaining)
        Right _ -> alog INFO ("Completed " <> show k <> ", " <> remaining)
      worker pending least
    handler :: SomeException -> IO ()
    handler e = do
      alog INFO ("task queue: e=" <> show e)
      throwIO e

-- | Kill the queue's workers and wait until they have all stopped.  A
-- task cut off part way is simply not done, and will be again when it
-- is next asked for.
stopTaskQueue :: TaskQueue key -> IO ()
stopTaskQueue tq = do
  mapM_ (killThread . fst) (_taskThreads tq)
  mapM_ (void . snd) (_taskThreads tq)

-- | Run the task queue for the duration of an action, and stop it
-- before returning.  Left running, its workers go on through the queue
-- after whatever the tasks use (the cache database, the directories
-- they write into) has been closed or removed.
withTaskQueue ::
  forall key queue m r.
  (DoTask key queue, Ord key, Show key, MonadIO m, MonadMask m, HasCallStack)
  => queue
  -> (TaskQueue key -> m r)
  -> m r
withTaskQueue queue =
  bracket (liftIO (startTaskQueue queue)) (liftIO . stopTaskQueue)

-- | The task a worker that accepts priorities from @least@ up should
-- run next, moved from waiting to running.
nextTask :: forall key. Ord key => TaskPriority -> Pending key -> Maybe (key, Pending key)
nextTask least pending0 =
  go (reverse [least ..]) pending0
  where
    go :: [TaskPriority] -> Pending key -> Maybe (key, Pending key)
    go [] _ = Nothing
    go ps@(p : more) pending =
      case takeBatch p pending of
        Nothing -> go more pending
        Just (batch, pending') ->
          -- Tasks that were started from another batch, or moved to a
          -- higher priority, are no longer this batch's.
          case filter (\k -> Map.lookup k (_waiting pending') == Just p) batch of
            [] -> go ps pending'
            k : ks ->
              Just (k, pending' { _rotation = if null ks then _rotation pending' else Map.insertWith (flip (<>)) p (Seq.singleton ks) (_rotation pending')
                                , _waiting = Map.delete k (_waiting pending')
                                , _running = Set.insert k (_running pending') })
    takeBatch :: TaskPriority -> Pending key -> Maybe ([key], Pending key)
    takeBatch p pending =
      case (Seq.viewl (Map.findWithDefault mempty p (_fresh pending)), Seq.viewl (Map.findWithDefault mempty p (_rotation pending))) of
        (batch Seq.:< rest, _) -> Just (batch, pending {_fresh = Map.insert p rest (_fresh pending)})
        (_, batch Seq.:< rest) -> Just (batch, pending {_rotation = Map.insert p rest (_rotation pending)})
        _ -> Nothing

-- | Ask for some tasks to be run.  A task that is running, or already
-- waiting at this priority or a higher one, is left as it is; the
-- result is the tasks that were added.  A task that has already
-- completed is run again, so it is important to make re-doing a
-- completed task an inexpensive operation.  This needs nothing but
-- the queue, so it can be used where there is no request: at startup,
-- from an upload handler, from another task.
enqueueTasks :: forall key. Ord key => TaskQueue key -> TaskPriority -> [key] -> IO [key]
enqueueTasks (TaskQueue pending _) priority keys =
  atomically $ do
    p <- readTVar pending
    let wanted k = Set.notMember k (_running p) && maybe True (< priority) (Map.lookup k (_waiting p))
        new = Set.toList (Set.filter wanted (Set.fromList keys))
    unless (null new) $
      writeTVar pending $
        p { _fresh = Map.insertWith (flip (<>)) priority (Seq.singleton new) (_fresh p)
          , _waiting = Map.union (Map.fromList (fmap (, priority) new)) (_waiting p) }
    pure new

-- | The number of tasks waiting and the number running.
taskCounts :: TaskQueue key -> IO (Int, Int)
taskCounts (TaskQueue pending _) =
  (\p -> (Map.size (_waiting p), Set.size (_running p))) <$> readTVarIO pending

-- | Check whether the task still needs to be done and if so do it.
checkTask ::
  forall key queue e m.
  (DoTask key queue, Ord key,
   HasTaskSet key e m,
   HasCallStack) => queue -> key -> m (TaskResult key)
checkTask queue key =
  fromIO (pollTask queue key) >>= \case
    Incomplete -> fromIO (doTask queue key)
    Complete result -> do
      overTasks (Set.delete key)
      count <- Set.size <$> lookTasks @key
      alog INFO ("Remaining tasks: " <> show count)
      pure result

-- | Add some tasks to the task queue after using the task set to see
-- if they are already in progress.  If the task has already completed
-- it will not be in the task set, so it is important to make re-doing
-- a completed task an inexpensive operation.
queueTasks ::
  forall key r e m.
  (-- MonadFromIO e m,
   MonadReader r m,
   HasTasks key r e m,
   HasCallStack)
  => [key]
  -> m ()
queueTasks tasks = do
  queue <- taskQueue <$> ask
  oldTasks <- lookTasks
  let newTasks = Set.difference taskSet oldTasks
  unless (null newTasks) $ do
    alog INFO ("Adding " ++ show (Set.size newTasks) ++ " tasks to queue of size " <> show (Set.size oldTasks))
    _ <- liftIO (enqueueTasks queue Requested (Set.toList newTasks))
    overTasks (Set.union newTasks)
  where
    taskSet :: Set key
    taskSet = Set.fromList tasks
