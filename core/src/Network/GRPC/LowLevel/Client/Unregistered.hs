{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

module Network.GRPC.LowLevel.Client.Unregistered where

import Data.ByteString (ByteString)
import Foreign.Ptr (nullPtr)
import qualified Network.GRPC.Unsafe as C
import qualified Network.GRPC.Unsafe.Constants as C
import qualified Network.GRPC.Unsafe.Time as C

import Network.GRPC.LowLevel.Call
import Network.GRPC.LowLevel.Client (
  Client (..),
  NormalRequestResult (..),
  clientServerEndpoint,
  normalRequest,
 )
import Network.GRPC.LowLevel.CompletionQueue (TimeoutSeconds)
import qualified Network.GRPC.LowLevel.CompletionQueue.Unregistered as U
import Network.GRPC.LowLevel.GRPC

-- | Create a call on the client for an endpoint without using the
-- method registration machinery. In practice, we'll probably only use the
-- registered method version, but we include this for completeness and testing.
clientCreateCall ::
  Client ->
  MethodName ->
  TimeoutSeconds ->
  IO (Either GRPCIOError ClientCall)
clientCreateCall Client{..} meth timeout = do
  C.withDeadlineSeconds timeout $ \deadline -> do
    U.channelCreateCall
      clientChannel
      (C.Call nullPtr)
      C.propagateDefaults
      clientCQ
      meth
      (clientServerEndpoint clientConfig)
      deadline

withClientCall ::
  Client ->
  MethodName ->
  TimeoutSeconds ->
  (ClientCall -> IO (Either GRPCIOError a)) ->
  IO (Either GRPCIOError a)
withClientCall client method timeout =
  withCreatedCall
    (clientCreateCall client method timeout)
    destroyClientCall

-- | Makes a normal (non-streaming) request without needing to register a method
-- first. Probably only useful for testing.
clientRequest ::
  Client ->
  -- | Method name, e.g. "/foo"
  MethodName ->
  -- | "Number of seconds until request times out"
  TimeoutSeconds ->
  -- | Request body.
  ByteString ->
  -- | Request metadata.
  MetadataMap ->
  IO (Either GRPCIOError NormalRequestResult)
clientRequest cl@(clientCQ -> cq) meth tm body initMeta =
  withClientCall cl meth tm (\(unsafeCC -> c) -> normalRequest c cq initMeta body)
