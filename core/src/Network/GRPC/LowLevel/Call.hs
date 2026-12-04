{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | This module defines data structures and operations pertaining to registered
-- calls; for unregistered call support, see
-- `Network.GRPC.LowLevel.Call.Unregistered`.
module Network.GRPC.LowLevel.Call where

import Control.Exception (bracket)
import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 (pack)
import qualified Data.ByteString.Internal as BI
import Data.String (IsString)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Network.GRPC.LowLevel.CompletionQueue.Internal
import Network.GRPC.LowLevel.GRPC (GRPCIOError (..), MetadataMap, StatusDetails (..), grpcDebug)
import qualified Network.GRPC.Unsafe as C
import qualified Network.GRPC.Unsafe.Op as C
import qualified Network.GRPC.Unsafe.Time as C
import System.Clock

-- | Models the four types of RPC call supported by gRPC (and correspond to
-- DataKinds phantom types on RegisteredMethods).
data GRPCMethodType
  = Normal
  | ClientStreaming
  | ServerStreaming
  | BiDiStreaming
  deriving (Show, Eq, Ord, Enum)

type family MethodPayload a where
  MethodPayload 'Normal = ByteString
  MethodPayload 'ClientStreaming = ()
  MethodPayload 'ServerStreaming = ByteString
  MethodPayload 'BiDiStreaming = ()

extractPayload ::
  RegisteredMethod mt ->
  C.RequestCall ->
  IO (Maybe (MethodPayload mt))
extractPayload (RegisteredMethodNormal _ _ _) rc = copyRequestPayload rc
extractPayload (RegisteredMethodClientStreaming _ _ _) _ = return (Just ())
extractPayload (RegisteredMethodServerStreaming _ _ _) rc = copyRequestPayload rc
extractPayload (RegisteredMethodBiDiStreaming _ _ _) _ = return (Just ())

readBuffer :: IO Int -> (Ptr Word8 -> IO Bool) -> IO (Maybe ByteString)
readBuffer getLen copy = do
  len <- getLen
  if len < 0
    then pure Nothing
    else fmap Just . BI.create len $ \dest -> do
      ok <- copy dest
      unless ok $ ioError (userError "readBuffer: cannot read buffer")

copyRequestPayload :: C.RequestCall -> IO (Maybe ByteString)
copyRequestPayload rc = readBuffer (C.requestCallPayloadLength rc) (C.requestCallPayloadCopy rc)

newtype MethodName = MethodName {unMethodName :: ByteString}
  deriving (Show, Eq, IsString)

newtype Host = Host {unHost :: ByteString}
  deriving (Show, Eq, IsString)

newtype Port = Port {unPort :: Int}
  deriving (Eq, Num, Show)

newtype Endpoint = Endpoint {unEndpoint :: ByteString}
  deriving (Show, Eq, IsString)

-- | Given a hostname and port, produces a "host:port" string
endpoint :: Host -> Port -> Endpoint
endpoint (Host h) (Port p) = Endpoint (h <> ":" <> pack (show p))

-- | Represents a registered method. Methods can optionally be registered in
-- order to make the C-level request/response code simpler.  Before making or
-- awaiting a registered call, the method must be registered with the client
-- (see 'clientRegisterMethod') and the server (see 'serverRegisterMethod').
-- Contains state for identifying that method in the underlying gRPC
-- library. Note that we use a DataKind-ed phantom type to help constrain use of
-- different kinds of registered methods.
data RegisteredMethod (mt :: GRPCMethodType) where
  RegisteredMethodNormal ::
    MethodName ->
    Endpoint ->
    C.CallHandle ->
    RegisteredMethod 'Normal
  RegisteredMethodClientStreaming ::
    MethodName ->
    Endpoint ->
    C.CallHandle ->
    RegisteredMethod 'ClientStreaming
  RegisteredMethodServerStreaming ::
    MethodName ->
    Endpoint ->
    C.CallHandle ->
    RegisteredMethod 'ServerStreaming
  RegisteredMethodBiDiStreaming ::
    MethodName ->
    Endpoint ->
    C.CallHandle ->
    RegisteredMethod 'BiDiStreaming

instance Show (RegisteredMethod a) where
  show rm =
    "RegisteredMethod" ++ show (methodType rm) ++ " "
      ++ unwords [show (methodName rm), show (methodEndpoint rm), show (methodHandle rm)]

methodName :: RegisteredMethod mt -> MethodName
methodName (RegisteredMethodNormal x _ _) = x
methodName (RegisteredMethodClientStreaming x _ _) = x
methodName (RegisteredMethodServerStreaming x _ _) = x
methodName (RegisteredMethodBiDiStreaming x _ _) = x

methodHandle :: RegisteredMethod mt -> C.CallHandle
methodHandle (RegisteredMethodNormal _ _ x) = x
methodHandle (RegisteredMethodClientStreaming _ _ x) = x
methodHandle (RegisteredMethodServerStreaming _ _ x) = x
methodHandle (RegisteredMethodBiDiStreaming _ _ x) = x

methodType :: RegisteredMethod mt -> GRPCMethodType
methodType (RegisteredMethodNormal _ _ _) = Normal
methodType (RegisteredMethodClientStreaming _ _ _) = ClientStreaming
methodType (RegisteredMethodServerStreaming _ _ _) = ServerStreaming
methodType (RegisteredMethodBiDiStreaming _ _ _) = BiDiStreaming

methodEndpoint :: RegisteredMethod mt -> Endpoint
methodEndpoint (RegisteredMethodNormal _ x _) = x
methodEndpoint (RegisteredMethodClientStreaming _ x _) = x
methodEndpoint (RegisteredMethodServerStreaming _ x _) = x
methodEndpoint (RegisteredMethodBiDiStreaming _ x _) = x

-- | Represents one GRPC call (i.e. request) on the client.
-- This is used to associate send/receive 'Op's with a request.
data ClientCall = ClientCall {unsafeCC :: C.Call}

clientCallCancel :: ClientCall -> IO ()
clientCallCancel cc = C.grpcCallCancel (unsafeCC cc) C.reserved

-- | Represents one registered GRPC call on the server. Contains pointers to all
-- the C state needed to respond to a registered call.
data ServerCall a = ServerCall
  { unsafeSC :: C.Call
  , callCQ :: CompletionQueue
  , metadata :: MetadataMap
  , payload :: a
  , callDeadline :: TimeSpec
  }
  deriving (Functor, Show)

serverCallCancel :: ServerCall a -> C.StatusCode -> String -> IO ()
serverCallCancel sc code reason =
  C.grpcCallCancelWithStatus (unsafeSC sc) code reason C.reserved

missingMessage :: String
missingMessage = "no request message"

rejectMissingMessage :: C.Call -> IO (Either GRPCIOError a)
rejectMissingMessage c = do
  C.grpcCallCancelWithStatus c C.StatusInternal missingMessage C.reserved
  pure (Left (GRPCIOBadStatusCode C.StatusInternal (StatusDetails (pack missingMessage))))

-- | NB: For now, we've assumed that the method type is all the info we need to
-- decide the server payload handling method.
payloadHandling :: GRPCMethodType -> C.ServerRegisterMethodPayloadHandling
payloadHandling Normal = C.SrmPayloadReadInitialByteBuffer
payloadHandling ClientStreaming = C.SrmPayloadNone
payloadHandling ServerStreaming = C.SrmPayloadReadInitialByteBuffer
payloadHandling BiDiStreaming = C.SrmPayloadNone

serverCallIsExpired :: ServerCall a -> IO Bool
serverCallIsExpired sc = do
  C.CTimeSpec currTime <- alloca $ \p -> C.gprNow C.GprClockMonotonic p >> peek p
  return $ currTime > (callDeadline sc)

debugServerCall :: ServerCall a -> IO ()
#ifdef DEBUG
debugServerCall sc@(ServerCall (C.Call ptr) _ _ _ _) = do
  let dbug = grpcDebug . ("debugServerCall(R): " ++)
  dbug $ "server call: "  ++ show ptr
  dbug $ "callCQ: "       ++ show (callCQ sc)
  dbug $ "metadata: " ++ show (metadata sc)
  dbug $ "deadline ptr: " ++ show (callDeadline sc)
#else
{-# INLINE debugServerCall #-}
debugServerCall = const $ return ()
#endif

destroyClientCall :: ClientCall -> IO ()
destroyClientCall cc = do
  grpcDebug $ "Destroying client-side call object: " ++ show (unsafeCC cc)
  C.grpcCallUnref (unsafeCC cc)

destroyServerCall :: ServerCall a -> IO ()
destroyServerCall sc@ServerCall{unsafeSC} = do
  debugServerCall sc
  grpcDebug $ "Destroying server-side call object: " ++ show unsafeSC
  C.grpcCallUnref unsafeSC

withCreatedCall ::
  IO (Either GRPCIOError c) ->
  (c -> IO ()) ->
  (c -> IO (Either GRPCIOError a)) ->
  IO (Either GRPCIOError a)
withCreatedCall create destroy f =
  bracket create (either (const (pure ())) destroy) (either (pure . Left) f)
