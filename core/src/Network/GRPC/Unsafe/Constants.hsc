{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Network.GRPC.Unsafe.Constants where

#include "grpc/grpc.h"
#include "grpc/impl/codegen/propagation_bits.h"
#include "grpc/impl/codegen/compression_types.h"

newtype PropagationMask = PropagationMask {unPropagationMask :: Int}
  deriving (Show, Eq, Ord, Integral, Enum, Real, Num)

propagateDefaults :: PropagationMask
propagateDefaults = PropagationMask $ #const GRPC_PROPAGATE_DEFAULTS
