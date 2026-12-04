{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Network.GRPC.LowLevel.Server.Unregistered where

import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.ByteString (ByteString)
import Network.GRPC.LowLevel.Call (rejectMissingMessage, withCreatedCall)
import Network.GRPC.LowLevel.Call.Unregistered
import Network.GRPC.LowLevel.CompletionQueue.Unregistered (serverRequestCall)
import Network.GRPC.LowLevel.GRPC
import Network.GRPC.LowLevel.Op
import Network.GRPC.LowLevel.Server (
  Server (..),
  ServerRWHandlerLL,
  ServerReaderHandlerLL,
  ServerWriterHandlerLL,
  forkServerBracket,
  serverRW',
  serverReader',
  serverWriter',
 )
import qualified Network.GRPC.Unsafe.Op as C

serverCreateCall ::
  Server ->
  IO (Either GRPCIOError ServerCall)
serverCreateCall Server{..} =
  serverRequestCall unsafeServer serverCQ serverCallCQ

withServerCall ::
  Server ->
  (ServerCall -> IO (Either GRPCIOError a)) ->
  IO (Either GRPCIOError a)
withServerCall s =
  withCreatedCall
    (serverCreateCall s)
    destroyServerCall

-- | Gets a call and then forks the given function on a new thread, with the
-- new call as input. Blocks until a call is received, then returns immediately.
-- Handles cleaning up the call safely.
-- Because this function doesn't wait for the handler to return, it cannot
-- return errors.
withServerCallAsync ::
  Server ->
  (ServerCall -> IO ()) ->
  IO ()
-- TODO: We sometimes never finish cleanup if the server
-- is shutting down and calls killThread. This causes gRPC
-- core to complain about leaks.  I think the cause of
-- this is that killThread gets called after we are
-- already in destroyServerCall, and wrapping
-- uninterruptibleMask doesn't seem to help.  Doesn't
-- crash, but does emit annoying log messages.
withServerCallAsync s f =
  forkServerBracket
    s
    (serverCreateCall s)
    (\c -> grpcDebug "withServerCallAsync: destroying." >> destroyServerCall c)
    f
    >>= \case
      Left e -> grpcDebug $ "withServerCallAsync: call error: " ++ show e
      Right () -> pure ()

-- | A handler for an unregistered server call; bytestring arguments are the
-- request body and response body respectively.
type ServerHandler =
  ServerCall ->
  ByteString ->
  IO (ByteString, MetadataMap, C.StatusCode, StatusDetails)

-- | Handle one unregistered call.
serverHandleNormalCall ::
  Server ->
  -- | Initial server metadata.
  MetadataMap ->
  ServerHandler ->
  IO (Either GRPCIOError ())
serverHandleNormalCall s initMeta f =
  withServerCall s $ \c -> serverHandleNormalCall' c initMeta f

serverHandleNormalCall' ::
  ServerCall ->
  -- | Initial server metadata.
  MetadataMap ->
  ServerHandler ->
  IO (Either GRPCIOError ())
serverHandleNormalCall' sc@ServerCall{unsafeSC = c, callCQ = cq} initMeta f =
  runExceptT $ do
    received <- runOps' c cq [OpSendInitialMetadata initMeta, OpRecvMessage]
    case received of
      [OpRecvMessageResult (Just body)] -> do
        (rsp, trailMeta, st, ds) <- liftIO (f sc body)
        -- TODO: We have to put 'OpRecvCloseOnServer' in the response ops,
        -- or else the client times out. Given this, I have no idea how to
        -- check for cancellation on the server.
        void $
          runOps' c cq
            [ OpRecvCloseOnServer
            , OpSendMessage rsp
            , OpSendStatusFromServer trailMeta st ds
            ]
      [OpRecvMessageResult Nothing] -> ExceptT (rejectMissingMessage c)
      _ -> throwE (GRPCIOInternalUnexpectedRecv "serverHandleNormalCall'")

serverReader ::
  Server ->
  ServerCall ->
  -- | Initial server metadata
  MetadataMap ->
  ServerReaderHandlerLL ->
  IO (Either GRPCIOError ())
serverReader s = serverReader' s . convertCall

serverWriter ::
  Server ->
  ServerCall ->
  -- | Initial server metadata
  MetadataMap ->
  ServerWriterHandlerLL ->
  IO (Either GRPCIOError ())
serverWriter s sc@ServerCall{unsafeSC = c, callCQ = ccq} initMeta f =
  streamRecvPrim c ccq >>= \case
    Left e -> pure (Left e)
    Right Nothing -> rejectMissingMessage c
    Right (Just bs) -> serverWriter' s (const bs <$> convertCall sc) initMeta f

serverRW ::
  Server ->
  ServerCall ->
  -- | Initial server metadata
  MetadataMap ->
  ServerRWHandlerLL ->
  IO (Either GRPCIOError ())
serverRW s = serverRW' s . convertCall
