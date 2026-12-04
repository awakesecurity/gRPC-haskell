{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Network.GRPC.LowLevel.CompletionQueue.Internal where

import Control.Concurrent.Async (Async, async, waitCatchSTM)
import Control.Concurrent.STM (STM, atomically, check, orElse, throwSTM)
import Control.Concurrent.STM.TMVar (
  TMVar,
  newEmptyTMVarIO,
  readTMVar,
  tryPutTMVar,
 )
import Control.Concurrent.STM.TVar (
  TVar,
  modifyTVar',
  readTVar,
  registerDelay,
  stateTVar,
 )
import Control.Exception (
  ErrorCall (..),
  SomeException,
  bracket,
  catch,
  finally,
  mask,
  mask_,
  onException,
  try,
 )
import Control.Monad
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.StablePtr (
  StablePtr,
  castPtrToStablePtr,
  castStablePtrToPtr,
  deRefStablePtr,
  freeStablePtr,
  newStablePtr,
 )
import Foreign.Storable (peek)
import Network.GRPC.LowLevel.GRPC
import qualified Network.GRPC.Unsafe as C
import qualified Network.GRPC.Unsafe.Op as C
import qualified Network.GRPC.Unsafe.Time as C

--------------------------------------------------------------------------------

timeoutSTM :: Int -> STM a -> IO (Maybe a)
timeoutSTM usecs act = do
  expired <- registerDelay usecs
  atomically $
    (Just <$> act) `orElse` (Nothing <$ (readTVar expired >>= check))

-- CompletionQueue -------------------------------------------------------------

-- | A gRPC completion queue drained by a single dispatcher thread, so that any
-- number of threads can wait on their own operations concurrently.
data CompletionQueue = CompletionQueue
  { unsafeCQ :: C.CompletionQueue
  -- ^ The underlying queue. Invalid once the dispatcher has finished.
  , pushers :: TVar Pushers
  -- ^ The threads inside 'withPermission'. Shutdown waits for this to reach
  -- @'Draining' 0@, since gRPC forbids starting operations after shutdown.
  , dispatcherThread :: Async ()
  -- ^ The thread running 'startDispatcher'.
  }

instance Show CompletionQueue where
  show = show . unsafeCQ

-- | The number of threads inside 'withPermission', and whether it admits more.
data Pushers
  = -- | Not shutting down; new operations are admitted.
    Accepting !Int
  | -- | Shutting down; new operations are refused.
    Draining !Int
  deriving (Eq, Show)

leave :: Pushers -> Pushers
leave (Accepting n) = Accepting (n - 1)
leave (Draining n) = Draining (n - 1)

enter :: Pushers -> (Bool, Pushers)
enter (Accepting n) = (True, Accepting (n + 1))
enter p@(Draining _) = (False, p)

drain :: Pushers -> (Bool, Pushers)
drain (Accepting n) = (False, Draining n)
drain p@(Draining _) = (True, p)

type TimeoutSeconds = Int

-- | Safely brackets an operation that pushes work onto the given
-- 'CompletionQueue'.
withPermission ::
  forall a.
  CompletionQueue ->
  IO (Either GRPCIOError a) ->
  IO (Either GRPCIOError a)
withPermission cq act = bracket acquire release run
  where
    acquire :: IO Bool
    acquire = atomically (stateTVar (pushers cq) enter)

    release :: Bool -> IO ()
    release gotResource =
      when gotResource (atomically (modifyTVar' (pushers cq) leave))

    run :: Bool -> IO (Either GRPCIOError a)
    run gotResource
      | gotResource = act
      | otherwise = pure (Left GRPCIOShutdown)

-- | Where the dispatcher and a waiting thread meet. Holds the event if it
-- arrives first, or the waiter's abandon handler if the waiter gives up first;
-- whichever side writes second is responsible for the event.
type CompletionVar = TMVar (Either (C.Event -> IO ()) C.Event)

-- | An operation started with 'startCompletion' whose event is yet to be
-- awaited.
data Completion = Completion
  { completionTag :: C.Tag
    -- ^ A 'StablePtr' to 'completionVar', freed by the dispatcher on delivery.
  , completionVar :: CompletionVar
    -- ^ Filled by the dispatcher when the event arrives.
  }

-- | Wait for the event of a 'Completion'. Throws 'ErrorCall' if the
-- 'Completion' was abandoned by an interrupted 'awaitCompletionOr'.
readEvent :: Completion -> STM C.Event
readEvent Completion{..} =
  readTMVar completionVar
    >>= either (const (throwSTM (ErrorCall "readEvent: abandoned"))) pure

-- | Start an operation whose event will be delivered to the returned
-- 'Completion'. If the operation fails to start, gRPC will never return its
-- tag, so the tag is freed here instead of by the dispatcher.
startCompletion ::
  -- | The queue the operation's event is delivered to.
  CompletionQueue ->
  -- | Start the operation with the given tag.
  (C.Tag -> IO (Either GRPCIOError ())) ->
  -- | 'GRPCIOShutdown' if the queue is shutting down, or the error if the
  -- operation fails to start.
  IO (Either GRPCIOError Completion)
startCompletion cq start = withPermission cq $ do
  var <- newEmptyTMVarIO
  mask_ $ do
    tag <- newCompletionTag var
    r <- startTag tag `onException` freeCompletionTag tag
    case r of
      Left err -> do
        freeCompletionTag tag
        pure (Left err)
      Right () ->
        pure (Right (Completion tag var))
  where
    startTag :: C.Tag -> IO (Either GRPCIOError ())
    startTag tag = do
      grpcDebug ("startCompletion: starting operation with tag=" ++ show tag)
      start tag

newCompletionTag :: CompletionVar -> IO C.Tag
newCompletionTag var = C.Tag . castStablePtrToPtr <$> newStablePtr var

freeCompletionTag :: C.Tag -> IO ()
freeCompletionTag (C.Tag p) =
  freeStablePtr (castPtrToStablePtr p :: StablePtr CompletionVar)

-- | Waits at most the given number of seconds for the event of an operation
-- started with 'startCompletion', and returns 'GRPCIOTimeout' if it has not
-- arrived; the same 'Completion' can then be awaited again. The limit holds
-- whatever the caller's masking state.
awaitCompletion ::
  Completion ->
  TimeoutSeconds ->
  IO (Either GRPCIOError ())
awaitCompletion c@Completion{..} secs = do
  -- 'readEvent' throws only if @c@ holds a 'Left'. A 'Left' is stored only by
  -- 'awaitCompletionOr', when its wait is interrupted. The 'Completion's
  -- awaited here come from 'serverShutdownAndNotify' and are never passed to
  -- 'awaitCompletionOr', so @c@ never holds a 'Left'.
  mev <- timeoutSTM (secs * 10 ^ (6 :: Int)) (readEvent c)
  grpcDebug $
    "awaitCompletion: tag="
      ++ show completionTag
      ++ ",secs="
      ++ show secs
      ++ " finished: "
      ++ show mev
  pure (maybe (Left GRPCIOTimeout) eventResult mev)

awaitCompletionOr :: Completion -> (C.Event -> IO ()) -> IO (Either GRPCIOError ())
awaitCompletionOr c@Completion{..} abandon = do
  -- 'readEvent' throws only if @c@ holds a 'Left'. Only the handler below
  -- stores one, and it runs after this wait has ended. 'runCompletion' awaits
  -- each 'Completion' once, so this wait never sees a 'Left'.
  ev <- atomically (readEvent c) `onException` do
    prior <- atomically (putOrRead completionVar (Left abandon))
    case prior of
      Just (Right arrived) -> abandon arrived
      _ -> pure ()
  pure (eventResult ev)

putOrRead :: TMVar a -> a -> STM (Maybe a)
putOrRead var x = do
  stored <- tryPutTMVar var x
  if stored
    then pure Nothing
    else Just <$> readTMVar var

eventResult :: C.Event -> Either GRPCIOError ()
eventResult ev
  | isEventSuccessful ev = Right ()
  | otherwise = eventToError ev

-- | Start an operation, wait for its event, and read out its result. The
-- buffers are freed exactly once, and never before the event arrives, even if
-- the waiting thread is interrupted.
runCompletion ::
  -- | The queue the operation's event is delivered to.
  CompletionQueue ->
  -- | Allocate the buffers handed to gRPC.
  IO r ->
  -- | Free the buffers.
  (r -> IO ()) ->
  -- | Run on the event of an operation whose waiting thread was interrupted,
  -- before the buffers are freed. Must not block.
  (r -> C.Event -> IO ()) ->
  -- | Start the operation with the given tag.
  (r -> C.Tag -> IO (Either GRPCIOError ())) ->
  -- | Read the result out of the buffers.
  (r -> IO a) ->
  -- | 'GRPCIOShutdown' if the queue is shutting down, or the error if the
  -- operation fails to start or its event reports failure.
  IO (Either GRPCIOError a)
runCompletion cq acquire release abandoned start build =
  mask $ \restore -> do
    r <- acquire
    started <- startCompletion cq (start r) `onException` release r
    case started of
      Left e -> Left e <$ release r
      Right c -> do
        res <- awaitCompletionOr c (\ev -> abandoned r ev `finally` release r)
        restore (traverse (const (build r)) res) `finally` release r

-- | Request a server's next incoming call, and wait for it to arrive. If the
-- waiting thread is interrupted, a call that arrives afterwards is cancelled.
requestCall ::
  -- | The server's completion queue.
  CompletionQueue ->
  -- | Start the request with the given tag.
  (C.RequestCall -> C.Tag -> IO C.CallError) ->
  -- | Read the result out of the buffers.
  (C.RequestCall -> IO a) ->
  -- | 'GRPCIOShutdown' if the queue is shutting down, or 'GRPCIOCallError'
  -- if gRPC rejects the request.
  IO (Either GRPCIOError a)
requestCall scq request build =
  runCompletion
    scq
    C.requestCallCreate
    C.requestCallDestroy
    (\rc ev -> cancelArrived ev =<< C.requestCallGetCall rc)
    (\rc tag -> throwIfCallError <$> request rc tag)
    (\rc -> build rc `onException` (cancelCallWith C.StatusCancelled "" =<< C.requestCallGetCall rc))

abandonFailed :: SomeException -> IO ()
abandonFailed e = grpcDebug ("dispatcher: abandon threw: " ++ show e)

cancelArrived :: C.Event -> Ptr C.Call -> IO ()
cancelArrived ev call = when (isEventSuccessful ev) (cancelCallWith C.StatusCancelled "" call)

cancelCallWith :: C.StatusCode -> String -> Ptr C.Call -> IO ()
cancelCallWith code details call = do
  c <- peek call
  C.grpcCallCancelWithStatus c code details C.reserved
  C.grpcCallUnref c

-- | Translate 'C.Event' to an error. The caller is responsible for ensuring
-- that the event actually corresponds to an error condition; a successful event
-- will be translated to a 'GRPCIOUnknownError'.
eventToError :: C.Event -> (Either GRPCIOError a)
eventToError (C.Event C.QueueShutdown _ _) = Left GRPCIOShutdown
eventToError (C.Event C.QueueTimeout _ _) = Left GRPCIOTimeout
eventToError (C.Event C.OpComplete False _) = Left GRPCIOTimeout
eventToError _ = Left GRPCIOUnknownError

-- | Returns true iff the given grpc_event was a success.
isEventSuccessful :: C.Event -> Bool
isEventSuccessful (C.Event C.OpComplete True _) = True
isEventSuccessful _ = False

-- Dispatcher ------------------------------------------------------------------

-- | Start the thread that delivers events from the given queue. The
-- 'dispatcher' is restarted if it throws, since without it every waiting
-- thread would block forever. Once the queue has drained, the thread destroys
-- it and releases gRPC.
startDispatcher :: C.CompletionQueue -> IO (Async ())
startDispatcher cq = async (supervise `finally` release)
  where
    supervise :: IO ()
    supervise = do
      result <- try (dispatcher cq)
      case result of
        Left (e :: SomeException) -> do
          grpcDebug ("dispatcher: restarting after " ++ show e)
          supervise
        Right () -> pure ()

    release :: IO ()
    release = C.grpcCompletionQueueDestroy cq `finally` C.grpcShutdown

-- | Deliver events from the given queue to their 'Completion's until the queue
-- shuts down. If the waiter has already given up, its abandon handler runs
-- here instead, with exceptions logged so they cannot stop delivery.
dispatcher :: C.CompletionQueue -> IO ()
dispatcher cq = C.withInfiniteDeadline (alloca . loop)
  where
    loop :: C.CTimeSpecPtr -> Ptr C.Event -> IO ()
    loop deadline evPtr = do
      C.grpcCompletionQueueNext cq deadline C.reserved evPtr
      ev <- peek evPtr
      case C.eventCompletionType ev of
        C.QueueShutdown -> return ()
        C.QueueTimeout -> loop deadline evPtr
        C.OpComplete -> do
          let C.Tag p = C.eventTag ev
          unless (p == nullPtr) $ do
            let sp = castPtrToStablePtr p :: StablePtr CompletionVar
            var <- deRefStablePtr sp
            freeStablePtr sp
            prior <- atomically (putOrRead var (Right ev))
            case prior of
              Just (Left abandon) -> abandon ev `catch` abandonFailed
              _ -> pure ()
          grpcDebug $ "dispatcher: delivered " ++ show ev
          loop deadline evPtr

-- | Shut down the queue and wait up to 5 seconds for the dispatcher to drain
-- it, returning 'GRPCIOShutdownFailure' if it does not. New operations are
-- refused only once no thread is inside 'withPermission', since gRPC forbids
-- starting them after shutdown. Calling this more than once is safe.
shutdownCompletionQueue :: CompletionQueue -> IO (Either GRPCIOError ())
shutdownCompletionQueue CompletionQueue{..} = do
  mask_ $ do
    shouldShutdown <- atomically $ do
      alreadyShuttingDown <- stateTVar pushers drain

      unless alreadyShuttingDown $ do
        n <- readTVar pushers
        check (n == Draining 0)
      pure (not alreadyShuttingDown)

    when shouldShutdown (C.grpcCompletionQueueShutdown unsafeCQ)

  res <- timeoutSTM (5 * 10 ^ (6 :: Int)) (waitCatchSTM dispatcherThread)
  grpcDebug $ "Got CQ dispatcher shutdown result of: " ++ show res
  pure $ case res of
    Nothing -> Left GRPCIOShutdownFailure
    Just _ -> Right ()
