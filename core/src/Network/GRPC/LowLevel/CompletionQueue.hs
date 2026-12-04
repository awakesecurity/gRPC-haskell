{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

-- | Unlike most of the other internal low-level modules, we don't export
-- everything here. There are several things in here that, if accessed, could
-- cause race conditions, so we only expose functions that are thread safe.
-- However, some of the functions we export here can cause memory leaks if used
-- improperly.
--
-- When definition operations which pertain to calls, this module only provides
-- definitions for registered calls; for unregistered variants, see
-- `Network.GRPC.LowLevel.CompletionQueue.Unregistered`. Type definitions and
-- implementation details to both are kept in
-- `Network.GRPC.LowLevel.CompletionQueue.Internal`.
module Network.GRPC.LowLevel.CompletionQueue (
  CompletionQueue,
  withCompletionQueue,
  createCompletionQueue,
  shutdownCompletionQueue,
  Completion,
  startCompletion,
  awaitCompletion,
  runCompletion,
  startBatch,
  channelCreateCall,
  TimeoutSeconds,
  isEventSuccessful,
  serverRegisterCompletionQueue,
  serverShutdownAndNotify,
  serverRequestCall,
)
where

import Control.Concurrent (rtsSupportsBoundThreads)
import Control.Concurrent.STM.TVar (newTVarIO)
import Control.Exception (bracket, onException, throwIO)
import Control.Monad (join, unless)
import Data.List (intersperse)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Network.GRPC.LowLevel.Call
import Network.GRPC.LowLevel.CompletionQueue.Internal
import Network.GRPC.LowLevel.GRPC
import qualified Network.GRPC.Unsafe as C
import qualified Network.GRPC.Unsafe.Constants as C
import qualified Network.GRPC.Unsafe.Metadata as C
import qualified Network.GRPC.Unsafe.Op as C
import qualified Network.GRPC.Unsafe.Time as C

withCompletionQueue :: GRPC -> (CompletionQueue -> IO a) -> IO a
withCompletionQueue grpc =
  bracket
    (createCompletionQueue grpc)
    shutdownCompletionQueue

createCompletionQueue :: GRPC -> IO CompletionQueue
createCompletionQueue _ = do
  -- 'rtsSupportsBoundThreads' is 'True' only on the threaded RTS. The
  -- dispatcher blocks in a foreign call to @grpc_completion_queue_next@, which
  -- on the non-threaded RTS would block every Haskell thread.
  unless rtsSupportsBoundThreads $
    throwIO (userError "createCompletionQueue: grpc-haskell requires the threaded RTS (-threaded)")

  pushers <- newTVarIO (Accepting 0)

  C.grpcInit
  unsafeCQ <- C.grpcCompletionQueueCreateForNext C.reserved `onException` C.grpcShutdown
  dispatcherThread <- startDispatcher unsafeCQ
  pure CompletionQueue{..}

-- | Very simple wrapper around 'batchStart'. Returns
-- 'GRPCIOCallError' if 'batchStart' returns a non-OK code.
startBatch ::
  C.Call ->
  C.Batch ->
  C.Tag ->
  IO (Either GRPCIOError ())
startBatch call batch tag =
  fmap throwIfCallError $ do
    grpcDebug $
      "startBatch: calling grpc_call_start_batch with pointers: "
        ++ show call
        ++ " "
        ++ show batch
    C.batchStart call batch tag

channelCreateCall ::
  C.Channel ->
  Maybe (ServerCall a) ->
  C.PropagationMask ->
  CompletionQueue ->
  C.CallHandle ->
  C.CTimeSpecPtr ->
  IO (Either GRPCIOError ClientCall)
channelCreateCall
  chan
  parent
  mask
  cq@CompletionQueue{..}
  handle
  deadline =
    withPermission cq $ do
      let parentPtr = maybe (C.Call nullPtr) unsafeSC parent
      grpcDebug $
        "channelCreateCall: call with "
          ++ concat
            ( intersperse
                " "
                [ show chan
                , show parentPtr
                , show mask
                , show unsafeCQ
                , show handle
                , show deadline
                ]
            )
      call <-
        C.grpcChannelCreateRegisteredCall
          chan
          parentPtr
          mask
          unsafeCQ
          handle
          deadline
          C.reserved
      return $ Right $ ClientCall call

-- | Create the call object to handle a registered call.
serverRequestCall ::
  forall mt.
  RegisteredMethod mt ->
  C.Server ->
  -- | server CQ
  CompletionQueue ->
  -- | call CQ
  CompletionQueue ->
  IO (Either GRPCIOError (ServerCall (MethodPayload mt)))
serverRequestCall rm s scq ccq = join <$> requestCall scq request build
  where
    payload :: C.RequestCall -> IO (Ptr (Ptr ()))
    payload rc
      | payloadHandling (methodType rm) == C.SrmPayloadNone = pure nullPtr
      | otherwise = C.requestCallGetPayload rc

    request :: C.RequestCall -> C.Tag -> IO C.CallError
    request rc tag = do
      dbug $ "registering call for tag=" ++ show tag
      call <- C.requestCallGetCall rc
      dead <- C.requestCallGetDeadline rc
      md <- C.requestCallGetMetadata rc
      pay <- payload rc
      C.grpcServerRequestRegisteredCall
        s
        (methodHandle rm)
        call
        dead
        md
        pay
        (unsafeCQ ccq)
        (unsafeCQ scq)
        tag

    build :: C.RequestCall -> IO (Either GRPCIOError (ServerCall (MethodPayload mt)))
    build rc = extractPayload rm rc >>= maybe (reject rc) (accept rc)

    reject :: C.RequestCall -> IO (Either GRPCIOError (ServerCall (MethodPayload mt)))
    reject rc = do
      call <- peek =<< C.requestCallGetCall rc
      rejectMissingMessage call <* C.grpcCallUnref call

    accept :: C.RequestCall -> MethodPayload mt -> IO (Either GRPCIOError (ServerCall (MethodPayload mt)))
    accept rc body = do
      call <- peek =<< C.requestCallGetCall rc
      md <- C.getAllMetadataArray =<< C.requestCallGetMetadata rc
      deadline <- C.timeSpec <$> (peek =<< C.requestCallGetDeadline rc)
      pure (Right (ServerCall call ccq md body deadline))

    dbug = grpcDebug . ("serverRequestCall(R): " ++)

-- | Register the server's completion queue. Must be done before the server is
-- started.
serverRegisterCompletionQueue :: C.Server -> CompletionQueue -> IO ()
serverRegisterCompletionQueue server CompletionQueue{..} =
  C.grpcServerRegisterCompletionQueue server unsafeCQ C.reserved

-- | Begin shutting down a server. The returned 'Completion' fires once every
-- in-flight call has finished, after which the server can be destroyed.
serverShutdownAndNotify ::
  -- | The server to shut down.
  C.Server ->
  -- | The queue to notify, which must outlive the shutdown.
  CompletionQueue ->
  -- | 'GRPCIOShutdown' if the queue is already shutting down.
  IO (Either GRPCIOError Completion)
serverShutdownAndNotify server cq@CompletionQueue{..} =
  startCompletion cq $ \tag ->
    Right () <$ C.grpcServerShutdownAndNotify server unsafeCQ tag
