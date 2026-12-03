{-# LANGUAGE StandaloneDeriving #-}

module Network.GRPC.Unsafe.ByteBuffer where

#include <grpc/grpc.h>
#include <grpc/slice.h>
#include <grpc/impl/codegen/compression_types.h>
#include <grpc/slice_buffer.h>

#include <grpc_haskell.h>

import Control.Exception (bracket_)
import Control.Monad (unless)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Ptr
import Foreign.Storable

-- | Represents a pointer to a gRPC byte buffer containing 1 or more 'Slice's.
-- Must be destroyed manually with 'grpcByteBufferDestroy'.
{#pointer *grpc_byte_buffer as ByteBuffer newtype #}

deriving instance Show ByteBuffer

--Trivial Storable instance because 'ByteBuffer' type is a pointer.
instance Storable ByteBuffer where
  sizeOf (ByteBuffer r) = sizeOf r
  alignment (ByteBuffer r) = alignment r
  peek p = fmap ByteBuffer (peek (castPtr p))
  poke p (ByteBuffer r) = poke (castPtr p) r

--TODO: When I switched this to a ForeignPtr with a finalizer, I got errors
--about freeing un-malloced memory. Calling the same destroy function by hand
--works fine in the same code, though. Until I find a workaround, going to free
--everything by hand.

-- | Represents a pointer to a ByteBufferReader. Must be initialized with
-- 'grpcByteBufferReaderInit' and destroyed with 'grpcByteBufferReaderDestroy'.
{#pointer *grpc_byte_buffer_reader as ByteBufferReader newtype #}

{#fun unsafe grpc_byte_buffer_destroy as ^ {`ByteBuffer'} -> `()'#}

{#fun unsafe grpc_byte_buffer_reader_init as ^
  {`ByteBufferReader', `ByteBuffer'} -> `Bool'#}

{#fun unsafe grpc_byte_buffer_reader_destroy as ^ {`ByteBufferReader'} -> `()'#}

-- | Returns the number of bytes the given 'ByteBufferReader' has to read.
{#fun unsafe byte_buffer_reader_length as ^ {`ByteBufferReader'} -> `Int'#}

-- | Copies the entire contents of the 'ByteBuffer' being read by the given
-- 'ByteBufferReader' to the given pointer.
{#fun unsafe byte_buffer_reader_copy as ^
  {`ByteBufferReader', castPtr `Ptr Word8'} -> `()'#}

copyByteBufferToByteString :: ByteBuffer -> IO B.ByteString
copyByteBufferToByteString bb =
  allocaBytesAligned {#sizeof grpc_byte_buffer_reader#}
                     {#alignof grpc_byte_buffer_reader#} $ \p -> do
    let reader = ByteBufferReader p
    bracket_ (initReader reader) (grpcByteBufferReaderDestroy reader) $ do
      len <- byteBufferReaderLength reader
      BI.create len (byteBufferReaderCopy reader)
  where
    initReader reader = do
      ok <- grpcByteBufferReaderInit reader bb
      unless ok $
        ioError (userError "copyByteBufferToByteString: cannot read byte buffer")
