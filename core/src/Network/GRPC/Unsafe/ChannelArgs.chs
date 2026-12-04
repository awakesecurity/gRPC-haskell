{-# LANGUAGE RecordWildCards #-}

module Network.GRPC.Unsafe.ChannelArgs where

import           Control.Monad
import           Foreign.C.String (CString, withCString)
import           Foreign.C.Types (CInt)
import           Foreign.Marshal.Alloc (alloca, allocaBytes)
import           Foreign.Marshal.Utils (withMany)
import           Foreign.Storable
import           Numeric.Natural

#include <grpc/grpc.h>
#include <grpc/status.h>
#include <grpc/support/alloc.h>
#include <grpc/impl/codegen/compression_types.h>
#include <grpc_haskell.h>

{#enum supported_arg_key as ArgKey {underscoreToCase} deriving (Show, Eq)#}

{#enum grpc_compression_algorithm
  as CompressionAlgorithm {underscoreToCase} deriving (Show, Eq)#}

{#enum grpc_compression_level
  as CompressionLevel {underscoreToCase} deriving (Show, Eq)#}

{#pointer *grpc_arg as ^#}

data ChannelArgs = ChannelArgs {channelArgsN :: Int,
                                channelArgsArray :: GrpcArg}
  deriving (Show, Eq)

{#pointer *grpc_channel_args as ^ -> ChannelArgs#}

instance Storable ChannelArgs where
  sizeOf _ = {#sizeof grpc_channel_args#}
  alignment _ = {#alignof grpc_channel_args#}
  peek p = ChannelArgs <$> fmap fromIntegral
                                ({#get grpc_channel_args->num_args#} p)
                       <*> ({#get grpc_channel_args->args#} p)
  poke p ChannelArgs{..} = do
    {#set grpc_channel_args.num_args#} p $ fromIntegral channelArgsN
    {#set grpc_channel_args.args#} p channelArgsArray

-- | Supported arguments for a channel. More cases will be added as we figure
-- out what they are.
data Arg = CompressionAlgArg CompressionAlgorithm
         | CompressionLevelArg CompressionLevel
         | UserAgentPrefix String
         | UserAgentSuffix String
         | MaxReceiveMessageLength Natural
         | MaxMetadataSize Natural
  deriving (Show, Eq)

{#fun create_string_arg as ^ {`GrpcArg', `Int', `ArgKey', `CString'} -> `()'#}

{#fun create_int_arg as ^ {`GrpcArg', `Int', `ArgKey', `Int'} -> `()'#}

data Value
  = IntValue Int
  | StringValue CString

data PreparedArg = PreparedArg
  { argKey :: ArgKey
  , argVal :: Value
  }

prepareArg :: Arg -> (PreparedArg -> IO r) -> IO r
prepareArg (CompressionAlgArg alg) k =
  k (PreparedArg CompressionAlgorithmKey (IntValue (fromEnum alg)))
prepareArg (CompressionLevelArg lvl) k =
  k (PreparedArg CompressionLevelKey (IntValue (fromEnum lvl)))
prepareArg (UserAgentPrefix prefix) k =
  withCString prefix (k . PreparedArg UserAgentPrefixKey . StringValue)
prepareArg (UserAgentSuffix suffix) k =
  withCString suffix (k . PreparedArg UserAgentSuffixKey . StringValue)
prepareArg (MaxReceiveMessageLength n) k =
  k (PreparedArg MaxReceiveMessageLengthKey (IntValue (fromIntegral (min n (fromIntegral (maxBound :: CInt))))))
prepareArg (MaxMetadataSize n) k =
  k (PreparedArg MaxMetadataSizeKey (IntValue (fromIntegral (min n (fromIntegral (maxBound :: CInt))))))

fillArg :: GrpcArg -> Int -> PreparedArg -> IO ()
fillArg array i (PreparedArg key (IntValue v)) = createIntArg array i key v
fillArg array i (PreparedArg key (StringValue s)) = createStringArg array i key s

withChannelArgs :: [Arg] -> (GrpcChannelArgs -> IO a) -> IO a
withChannelArgs args f =
  withMany prepareArg args $ \prepared ->
    allocaBytes (length prepared * {#sizeof grpc_arg#}) $ \array ->
      alloca $ \ptr -> do
        forM_ (zip [0 ..] prepared) $ \(i, arg) -> fillArg array i arg
        poke ptr (ChannelArgs (length prepared) array)
        f ptr
