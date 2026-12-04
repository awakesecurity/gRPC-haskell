{-# LANGUAGE StandaloneDeriving #-}

module Network.GRPC.Unsafe.Metadata where

{#import Network.GRPC.Unsafe.Slice#}

import Control.Exception
import Control.Monad
import Data.ByteString (ByteString)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Foreign.C.String
import Foreign.Ptr
import Foreign.Storable
import GHC.Exts
import Network.GRPC.LowLevel.GRPC.MetadataMap (MetadataMap)

#include <grpc/grpc.h>
#include <grpc/status.h>
#include <grpc/impl/codegen/grpc_types.h>
#include <grpc_haskell.h>

-- | Represents a pointer to one or more metadata key/value pairs. This type
-- is intended to be used when sending metadata.
{#pointer *grpc_metadata as MetadataKeyValPtr newtype#}

deriving instance Show MetadataKeyValPtr

-- | Represents a pointer to a grpc_metadata_array. This type is intended for
-- receiving metadata. This can be populated by passing it to e.g.
-- 'grpcServerRequestCall'.
{#pointer *grpc_metadata_array as MetadataArray newtype#}

deriving instance Show MetadataArray

{#fun unsafe metadata_array_get_metadata as ^
  {`MetadataArray'} -> `MetadataKeyValPtr'#}

{#fun unsafe metadata_array_get_count as ^ {`MetadataArray'} -> `Int'#}

instance Storable MetadataArray where
  sizeOf (MetadataArray r) = sizeOf r
  alignment (MetadataArray r) = alignment r
  peek p = fmap MetadataArray (peek (castPtr p))
  poke p (MetadataArray r) = poke (castPtr p) r

-- Note: I'm pretty sure we must call out to C to allocate these
-- because they are nested structs.
{#fun unsafe metadata_alloc as metadataAlloc_ {`Int'} -> `MetadataKeyValPtr'#}

-- | Allocates space for exactly n metadata key/value pairs.
metadataAlloc :: Int -> IO MetadataKeyValPtr
metadataAlloc n = do
  kvs@(MetadataKeyValPtr p) <- metadataAlloc_ n
  when (n > 0 && p == nullPtr) $
    ioError (userError "metadataAlloc: out of memory")
  pure kvs

{#fun unsafe metadata_free as ^ {`MetadataKeyValPtr', `Int'} -> `()'#}

-- | Sets a metadata key/value pair at the given index in the
-- 'MetadataKeyValPtr'. No error checking is performed to ensure the index is
-- in bounds!
{#fun unsafe set_metadata_key_val as setMetadataKeyVal'
  {`CString', `Int', `CString', `Int',
   `MetadataKeyValPtr', `Int'} -> `()'#}

-- | /O(m + n)/ Set the key and value of the metadata pair at the given index,
-- where @m@ and @n@ are the lengths of the key and value. Both are copied, so
-- the 'ByteString's need not outlive the call.
--
-- This function is /unsafe/. It does not check the index, and it assumes the
-- 'MetadataKeyValPtr' has not been freed. The index must be less than the
-- number of pairs the array was allocated with, since any other index writes
-- outside the allocation.
unsafeSetMetadataKeyVal ::
  -- | The metadata key.
  ByteString ->
  -- | The metadata value.
  ByteString ->
  -- | The array to write into.
  MetadataKeyValPtr ->
  -- | The index of the pair to set.
  Int ->
  IO ()
unsafeSetMetadataKeyVal k v m i =
  unsafeUseAsCStringLen k $ \(kStr, kLen) ->
    unsafeUseAsCStringLen v $ \(vStr, vLen) ->
      setMetadataKeyVal' kStr kLen vStr vLen m i

{#fun unsafe get_metadata_key as getMetadataKey'
  {`MetadataKeyValPtr', `Int'} -> `Slice'#}

{#fun unsafe get_metadata_val as getMetadataVal'
  {`MetadataKeyValPtr', `Int'} -> `Slice'#}

withMetadataKeyValPtr :: Int -> (MetadataKeyValPtr -> IO a) -> IO a
withMetadataKeyValPtr i f = bracket (metadataAlloc i) (`metadataFree` i) f

getMetadataKey :: MetadataKeyValPtr -> Int -> IO ByteString
getMetadataKey m = getMetadataKey' m >=> sliceToByteString

getMetadataVal :: MetadataKeyValPtr -> Int -> IO ByteString
getMetadataVal m i = do vStr <- getMetadataVal' m i
                        sliceToByteString vStr

setMetadata :: MetadataKeyValPtr -> MetadataMap -> IO ()
setMetadata kvs m =
  forM_ (zip [0 ..] (toList m)) $ \(i, (k, v)) ->
    unsafeSetMetadataKeyVal k v kvs i

createMetadata :: MetadataMap -> IO (MetadataKeyValPtr, Int)
createMetadata m =
  bracketOnError (metadataAlloc len) (`metadataFree` len) $ \metadata -> do
    setMetadata metadata m
    return (metadata, len)
  where
    len :: Int
    len = length (toList m)

withPopulatedMetadataKeyValPtr ::
  MetadataMap ->
  ((MetadataKeyValPtr, Int) -> IO a) ->
  IO a
withPopulatedMetadataKeyValPtr m =
  bracket (createMetadata m) (uncurry metadataFree)

getAllMetadataArray :: MetadataArray -> IO MetadataMap
getAllMetadataArray m = do
  kvs <- metadataArrayGetMetadata m
  l <- metadataArrayGetCount m
  getAllMetadata kvs l

getAllMetadata :: MetadataKeyValPtr -> Int -> IO MetadataMap
getAllMetadata m count = do
  let indices = [0..count-1]
  fmap fromList $ forM indices $
    \i -> liftM2 (,) (getMetadataKey m i) (getMetadataVal m i)
