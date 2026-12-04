{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric      #-}
{-# LANGUAGE DeriveLift         #-}
{-# LANGUAGE StandaloneDeriving #-}

module Network.GRPC.Unsafe.Op where

import Control.Monad (when)

import Data.ByteString (ByteString)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Data (Data)
import Data.Word (Word8)

import Foreign.C.String (CString)
import Foreign.Ptr

import GHC.Generics (Generic)

import Language.Haskell.TH.Syntax (Lift)

{#import Network.GRPC.Unsafe.Slice#}
{#import Network.GRPC.Unsafe.Metadata#}

#include <grpc/grpc.h>
#include <grpc/status.h>
#include <grpc/impl/codegen/grpc_types.h>
#include <grpc_haskell.h>

{#context prefix = "grpc" #}

-- StatusCode ------------------------------------------------------------------

-- | 'StatusCode' enumerates the set of gRPC status codes. See the
-- ["gRPC Core"](https://grpc.github.io/grpc/core/md_doc_statuscodes.html)
-- library reference for more information regarding the 'StatusCode' enum.
{#enum
  grpc_status_code as StatusCode {underscoreToCase}
    omit (GRPC_STATUS__DO_NOT_USE)
    deriving (Bounded, Data, Eq, Generic, Lift, Ord, Read, Show)
  #}

-- Batch -----------------------------------------------------------------------

-- | The ops of one batch together with every buffer they send or receive,
-- allocated and freed together. Each kind of op can be added at most once.
{#pointer *grpc_haskell_batch as Batch newtype #}

deriving instance Show Batch

{#fun unsafe batch_create as batchCreate_ {`Int'} -> `Batch'#}

-- | Allocate a 'Batch' that can send the given number of metadata pairs. Free
-- it with 'batchDestroy'.
batchCreate :: Int -> IO Batch
batchCreate n = do
  b@(Batch p) <- batchCreate_ n
  when (p == nullPtr) $
    ioError (userError "batchCreate: out of memory")
  pure b

-- | Free a 'Batch' and everything its ops sent or received.
{#fun unsafe batch_destroy as ^ {`Batch'} -> `()'#}

-- | Add a GRPC_OP_SEND_INITIAL_METADATA op that sends the given number of
-- metadata pairs, and return the pairs for the caller to set.
{#fun unsafe batch_send_initial_metadata as ^
  {`Batch', `Int'} -> `MetadataKeyValPtr'#}

{#fun unsafe batch_send_message as batchSendMessage'
  {`Batch', `CString', `Int'} -> `()'#}

-- | Add a GRPC_OP_SEND_MESSAGE op that sends a copy of the given message.
batchSendMessage :: Batch -> ByteString -> IO ()
batchSendMessage b bs =
  unsafeUseAsCStringLen bs $ \(str, len) -> batchSendMessage' b str len

-- | Add a GRPC_OP_SEND_CLOSE_FROM_CLIENT op.
{#fun unsafe batch_send_close_from_client as ^ {`Batch'} -> `()'#}

{#fun unsafe batch_send_status_from_server as batchSendStatusFromServer'
  {`Batch', `Int', `StatusCode', `CString', `Int'} -> `MetadataKeyValPtr'#}

-- | Add a GRPC_OP_SEND_STATUS_FROM_SERVER op that sends the given status, a
-- copy of the given details, and the given number of trailing metadata pairs,
-- and return the pairs for the caller to set.
unsafeBatchSendStatusFromServer ::
  Batch -> Int -> StatusCode -> ByteString -> IO MetadataKeyValPtr
unsafeBatchSendStatusFromServer b n code details =
  unsafeUseAsCStringLen details $ \(str, len) ->
    batchSendStatusFromServer' b n code str len

-- | Add a GRPC_OP_RECV_INITIAL_METADATA op. Read its result with
-- 'batchGetRecvInitialMetadata'.
{#fun unsafe batch_recv_initial_metadata as ^ {`Batch'} -> `()'#}

-- | Add a GRPC_OP_RECV_MESSAGE op. Read its result with 'batchRecvMessageCopy'.
{#fun unsafe batch_recv_message as ^ {`Batch'} -> `()'#}

-- | Add a GRPC_OP_RECV_STATUS_ON_CLIENT op. Read its result with
-- 'batchGetRecvTrailingMetadata', 'batchGetRecvStatus' and
-- 'batchGetRecvStatusDetails'.
{#fun unsafe batch_recv_status_on_client as ^ {`Batch'} -> `()'#}

-- | Add a GRPC_OP_RECV_CLOSE_ON_SERVER op. Read its result with
-- 'batchGetRecvCancelled'.
{#fun unsafe batch_recv_close_on_server as ^ {`Batch'} -> `()'#}

-- | The received initial metadata, owned by the 'Batch'.
{#fun unsafe batch_get_recv_initial_metadata as ^
  {`Batch'} -> `MetadataArray'#}

{#fun unsafe batch_recv_message_length as ^ {`Batch'} -> `Int'#}

{#fun unsafe batch_recv_message_copy as ^
  {`Batch', castPtr `Ptr Word8'} -> `Bool'#}

-- | The received trailing metadata, owned by the 'Batch'.
{#fun unsafe batch_get_recv_trailing_metadata as ^
  {`Batch'} -> `MetadataArray'#}

-- | The received status code.
{#fun unsafe batch_get_recv_status as ^ {`Batch'} -> `StatusCode'#}

-- | The received status details, owned by the 'Batch'.
{#fun unsafe batch_get_recv_status_details as ^ {`Batch'} -> `Slice'#}

-- | Whether the call was cancelled.
{#fun unsafe batch_get_recv_cancelled as ^ {`Batch'} -> `Bool'#}
