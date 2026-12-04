module Network.GRPC.Unsafe.Time where

import Control.Monad
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable
import System.Clock

#include <grpc/support/time.h>
#include <grpc_haskell.h>

{#context prefix = "grp" #}

newtype CTimeSpec = CTimeSpec { timeSpec :: TimeSpec }
  deriving (Eq, Show)

instance Storable CTimeSpec where
  sizeOf _ = {#sizeof gpr_timespec #}
  alignment _ = {#alignof gpr_timespec #}
  peek p = fmap CTimeSpec $ TimeSpec
    <$> liftM fromIntegral ({#get gpr_timespec->tv_sec #} p)
    <*> liftM fromIntegral ({#get gpr_timespec->tv_nsec #} p)
  poke p x = do
    {#set gpr_timespec.tv_sec #} p (fromIntegral $ sec $ timeSpec x)
    {#set gpr_timespec.tv_nsec #} p (fromIntegral $ nsec $ timeSpec x)

{#enum gpr_clock_type as ClockType {underscoreToCase} deriving (Eq) #}

-- | A pointer to a CTimeSpec.
{#pointer *gpr_timespec as CTimeSpecPtr -> CTimeSpec #}

-- | Write the current time for the given 'ClockType' to the given pointer.
-- Warning: 'GprTimespan' will cause a crash. Probably only need to use
-- GprClockMonotonic, which returns 0.
{#fun gpr_now_ as ^ {`ClockType', `CTimeSpecPtr'} -> `()'#}

{#fun gpr_time_to_millis_ as ^ {`CTimeSpecPtr'} -> `Int'#}

-- | Write a GprClockMonotonic representing a deadline n seconds in the
-- future to the given pointer.
{#fun seconds_to_deadline as ^ {`Int', `CTimeSpecPtr'} -> `()'#}

withDeadlineSeconds :: Int -> (CTimeSpecPtr -> IO a) -> IO a
withDeadlineSeconds i f = alloca $ \p -> secondsToDeadline i p >> f p

-- | Write a GprClockMonotonic representing an infinitely distant deadline to
-- the given pointer. wraps gpr_inf_future in the gRPC library.
{#fun unsafe infinite_deadline as ^ {`CTimeSpecPtr'} -> `()'#}

withInfiniteDeadline :: (CTimeSpecPtr -> IO a) -> IO a
withInfiniteDeadline f = alloca $ \p -> infiniteDeadline p >> f p
