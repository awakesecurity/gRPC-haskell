{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

module Network.GRPC.LowLevel.Op where

import Control.Exception
import Control.Monad
import Control.Monad.Trans.Except
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.List (nub)
import Data.Maybe (catMaybes)
import Foreign.Ptr (nullPtr)
import GHC.Exts (toList)
import Network.GRPC.LowLevel.CompletionQueue
import Network.GRPC.LowLevel.GRPC
import qualified Network.GRPC.Unsafe as C (
  Call,
  CallError (..),
  grpcCallCancel,
  reserved,
 )
import qualified Network.GRPC.Unsafe.ByteBuffer as C
import qualified Network.GRPC.Unsafe.Metadata as C
import qualified Network.GRPC.Unsafe.Op as C
import qualified Network.GRPC.Unsafe.Slice as C

-- | Sum describing all possible send and receive operations that can be batched
-- and executed by gRPC. Usually these are processed in a handful of
-- combinations depending on the 'MethodType' of the call being run.
data Op
  = OpSendInitialMetadata MetadataMap
  | OpSendMessage B.ByteString
  | OpSendCloseFromClient
  | OpSendStatusFromServer MetadataMap C.StatusCode StatusDetails
  | OpRecvInitialMetadata
  | OpRecvMessage
  | OpRecvStatusOnClient
  | OpRecvCloseOnServer
  deriving (Show)

opKind :: Op -> Int
opKind OpSendInitialMetadata{} = 0
opKind OpSendMessage{} = 1
opKind OpSendCloseFromClient = 2
opKind OpSendStatusFromServer{} = 3
opKind OpRecvInitialMetadata = 4
opKind OpRecvMessage = 5
opKind OpRecvStatusOnClient = 6
opKind OpRecvCloseOnServer = 7

hasRepeatedOp :: [Op] -> Bool
hasRepeatedOp ops = length (nub kinds) /= length kinds
  where
    kinds = map opKind ops

opMetadataCount :: Op -> Int
opMetadataCount (OpSendInitialMetadata m) = length (toList m)
opMetadataCount (OpSendStatusFromServer m _ _) = length (toList m)
opMetadataCount _ = 0

setMetadata :: C.MetadataKeyValPtr -> MetadataMap -> IO ()
setMetadata kvs m =
  forM_ (zip [0 ..] (toList m)) $ \(i, (k, v)) -> C.setMetadataKeyVal k v kvs i

addOp :: C.Batch -> Op -> IO ()
addOp batch op@(OpSendInitialMetadata m) = do
  kvs <- C.batchSendInitialMetadata batch (opMetadataCount op)
  setMetadata kvs m
addOp batch (OpSendMessage bs) =
  C.batchSendMessage batch bs
addOp batch OpSendCloseFromClient =
  C.batchSendCloseFromClient batch
addOp batch op@(OpSendStatusFromServer m code (StatusDetails str)) = do
  kvs <- C.batchSendStatusFromServer batch (opMetadataCount op) code str
  setMetadata kvs m
addOp batch OpRecvInitialMetadata =
  C.batchRecvInitialMetadata batch
addOp batch OpRecvMessage =
  C.batchRecvMessage batch
addOp batch OpRecvStatusOnClient =
  C.batchRecvStatusOnClient batch
addOp batch OpRecvCloseOnServer =
  C.batchRecvCloseOnServer batch

createBatch :: [Op] -> IO C.Batch
createBatch ops =
  bracketOnError
    (C.batchCreate (sum (map opMetadataCount ops)))
    C.batchDestroy
    (\batch -> batch <$ mapM_ (addOp batch) ops)

-- | Container holding GC-managed results for 'Op's which receive data.
data OpRecvResult
  = OpRecvInitialMetadataResult MetadataMap
  | -- | If a streaming call is in progress and the stream terminates normally,
    -- or If the client or server dies, we might not receive a response body, in
    -- which case this will be 'Nothing'.
    OpRecvMessageResult (Maybe B.ByteString)
  | OpRecvStatusOnClientResult MetadataMap C.StatusCode B.ByteString
  | -- | True if call was cancelled.
    OpRecvCloseOnServerResult Bool
  deriving (Show)

opResult :: C.Batch -> Op -> IO (Maybe OpRecvResult)
opResult batch OpRecvInitialMetadata = do
  metadata <- C.getAllMetadataArray =<< C.batchGetRecvInitialMetadata batch
  return $ Just $ OpRecvInitialMetadataResult metadata
opResult batch OpRecvMessage = do
  bb@(C.ByteBuffer bbptr) <- C.batchGetRecvMessage batch
  if bbptr == nullPtr
    then return $ Just $ OpRecvMessageResult Nothing
    else Just . OpRecvMessageResult . Just <$> C.copyByteBufferToByteString bb
opResult batch OpRecvStatusOnClient = do
  metadata <- C.getAllMetadataArray =<< C.batchGetRecvTrailingMetadata batch
  code <- C.batchGetRecvStatus batch
  details <- C.sliceToByteString =<< C.batchGetRecvStatusDetails batch
  return $ Just $ OpRecvStatusOnClientResult metadata code details
opResult batch OpRecvCloseOnServer =
  Just . OpRecvCloseOnServerResult <$> C.batchGetRecvCancelled batch
opResult _ _ =
  return Nothing

-- | For a given call, run the given 'Op's on the given completion queue with
-- the given tag. Blocks until the ops are complete or the deadline on the
-- associated call has been reached. The wait can be interrupted by an
-- asynchronous exception, which cancels the call.
-- TODO: now that we distinguish between different types
-- of calls at the type level, we could try to limit the input 'Op's more
-- appropriately. E.g., we don't use an 'OpRecvInitialMetadata' when receiving a
-- registered call, because gRPC handles that for us.

-- TODO: the list of 'Op's type is less specific than it could be. There are
-- only a few different sequences of 'Op's we will see in practice. Once we
-- figure out what those are, we should create a more specific sum
-- type. However, since ops can fail, the list of 'OpRecvResult' returned by
-- 'runOps' can vary in their contents and are perhaps less amenable to
-- simplification.  In the meantime, from looking at the core tests, it looks
-- like it is safe to say that we always get a
-- GRPC_CALL_ERROR_TOO_MANY_OPERATIONS error if we use the same 'Op' twice in
-- the same batch, so we might want to change the list to a set. I don't think
-- order matters within a batch. Need to check.
runOps ::
  -- | 'Call' that this batch is associated with. One call can be
  -- associated with many batches.
  C.Call ->
  -- | Queue on which our tag will be placed once our ops are done
  -- running.
  CompletionQueue ->
  -- | The list of 'Op's to execute.
  [Op] ->
  IO (Either GRPCIOError [OpRecvResult])
runOps call cq ops
  | hasRepeatedOp ops =
      pure (Left (GRPCIOCallError C.CallErrorTooManyOperations))
  | otherwise =
      -- gRPC may write to the batch's buffers until the batch completes, so
      -- they must not be freed before then. 'runCompletion' frees them once the
      -- batch's event has arrived, even if this thread is interrupted while
      -- waiting. In that case the call is cancelled, so that the event arrives
      -- promptly.
      runCompletion
        cq
        (createBatch ops)
        C.batchDestroy
        (\_ _ -> pure ())
        ( \batch tag -> do
            grpcDebug ("runOps: allocated batch: " ++ show batch)
            startBatch call batch tag
        )
        (\batch -> catMaybes <$> mapM (opResult batch) ops)
        `onException` C.grpcCallCancel call C.reserved

runOps' ::
  C.Call ->
  CompletionQueue ->
  [Op] ->
  ExceptT GRPCIOError IO [OpRecvResult]
runOps' c cq = ExceptT . runOps c cq

-- | If response status info is present in the given 'OpRecvResult's, returns
-- a tuple of trailing metadata, status code, and status details.
extractStatusInfo ::
  [OpRecvResult] ->
  Maybe (MetadataMap, C.StatusCode, B.ByteString)
extractStatusInfo [] = Nothing
extractStatusInfo (OpRecvStatusOnClientResult meta code details : _) =
  Just (meta, code, details)
extractStatusInfo (_ : xs) = extractStatusInfo xs

--------------------------------------------------------------------------------
-- Types and helpers for common ops batches

type SendSingle a =
  C.Call ->
  CompletionQueue ->
  a ->
  ExceptT GRPCIOError IO ()

type RecvSingle a =
  C.Call ->
  CompletionQueue ->
  ExceptT GRPCIOError IO a

pattern RecvMsgRslt :: Maybe ByteString -> Either a [OpRecvResult]
pattern RecvMsgRslt mmsg <- Right [OpRecvMessageResult mmsg]

sendSingle :: SendSingle Op
sendSingle c cq op = void (runOps' c cq [op])

sendInitialMetadata :: SendSingle MetadataMap
sendInitialMetadata c cq = sendSingle c cq . OpSendInitialMetadata

sendStatusFromServer :: SendSingle (MetadataMap, C.StatusCode, StatusDetails)
sendStatusFromServer c cq (md, st, ds) =
  sendSingle c cq (OpSendStatusFromServer md st ds)

recvInitialMessage :: RecvSingle ByteString
recvInitialMessage c cq =
  ExceptT (streamRecvPrim c cq) >>= \case
    Nothing -> throwE (GRPCIOInternalUnexpectedRecv "recvInitialMessage: no message.")
    Just bs -> return bs

recvInitialMetadata :: RecvSingle MetadataMap
recvInitialMetadata c cq =
  runOps' c cq [OpRecvInitialMetadata] >>= \case
    [OpRecvInitialMetadataResult md] ->
      return md
    _ -> throwE (GRPCIOInternalUnexpectedRecv "recvInitialMetadata")

recvInitialMsgMD :: RecvSingle (Maybe ByteString, MetadataMap)
recvInitialMsgMD c cq =
  runOps' c cq [OpRecvInitialMetadata, OpRecvMessage] >>= \case
    [OpRecvInitialMetadataResult md, OpRecvMessageResult mmsg] ->
      return (mmsg, md)
    _ -> throwE (GRPCIOInternalUnexpectedRecv "recvInitialMsgMD")

recvStatusOnClient :: RecvSingle (MetadataMap, C.StatusCode, StatusDetails)
recvStatusOnClient c cq =
  runOps' c cq [OpRecvStatusOnClient] >>= \case
    [OpRecvStatusOnClientResult md st ds] ->
      return (md, st, StatusDetails ds)
    _ -> throwE (GRPCIOInternalUnexpectedRecv "recvStatusOnClient")

--------------------------------------------------------------------------------
-- Streaming types and helpers

type StreamRecv a = IO (Either GRPCIOError (Maybe a))
streamRecvPrim :: C.Call -> CompletionQueue -> StreamRecv ByteString
streamRecvPrim c cq = f <$> runOps c cq [OpRecvMessage]
  where
    f (RecvMsgRslt mmsg) = Right mmsg
    f Right{} = Left (GRPCIOInternalUnexpectedRecv "streamRecvPrim")
    f (Left e) = Left e

type StreamSend a = a -> IO (Either GRPCIOError ())
streamSendPrim :: C.Call -> CompletionQueue -> StreamSend ByteString
streamSendPrim c cq bs = f <$> runOps c cq [OpSendMessage bs]
  where
    f (Right []) = Right ()
    f Right{} = Left (GRPCIOInternalUnexpectedRecv "streamSendPrim")
    f (Left e) = Left e

type WritesDone = IO (Either GRPCIOError ())
writesDonePrim :: C.Call -> CompletionQueue -> WritesDone
writesDonePrim c cq = f <$> runOps c cq [OpSendCloseFromClient]
  where
    f (Right []) = Right ()
    f Right{} = Left (GRPCIOInternalUnexpectedRecv "writesDonePrim")
    f (Left e) = Left e
