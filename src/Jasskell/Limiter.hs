{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module Jasskell.Limiter
  ( Limit,
    makeLimit,
    Tat,
    initTat,
    nextTat,
    Limiter,
    newLimiter,
    allowN,
  )
where

import Control.Monad.Primitive (RealWorld)
import Data.Bits ((.&.))
import Data.Bits qualified as Bits
import Data.Hashable (Hashable (hashWithSalt))
import Data.Primitive (Prim, sizeOf)
import Data.Primitive.ByteArray
  ( MutableByteArray (..),
    fillByteArray,
    newAlignedPinnedByteArray,
    readByteArray,
  )
import GHC.Exts (Int (..), casInt64Array#)
import GHC.IO (IO (..))
import GHC.Int (Int64 (..))
import Jasskell.Clock (Duration, MonotonicClock, MonotonicTime (..), nanoseconds)
import Jasskell.Clock qualified as Clock
import System.Random.Stateful qualified as Random

data Limit = Limit
  { interval :: Duration,
    burst :: Duration
  }
  deriving (Eq, Show)

-- | Create a new `Limit` from a rate in req/s and a burst limit.
makeLimit :: Double -> Int -> Limit
makeLimit rate burst =
  Limit {interval, burst = Clock.scale interval burst}
  where
    interval = nanoseconds $ round (1e9 / rate) `max` 1

-- | Theoretical arrival time of the next request based on the configured rate.
newtype Tat = Tat MonotonicTime
  deriving (Eq, Ord, Show, Prim)

-- | Initialize a new `Tat` with a fraction of burst already consumed. 0 = empty, 1 = full.
initTat :: Limit -> Double -> MonotonicTime -> Tat
initTat limit depleted now =
  Tat $ Clock.addMonotonic now (Clock.scaleF limit.burst f)
  where
    f = max 0 (min 1 depleted)

nextTat :: Limit -> Int -> MonotonicTime -> Tat -> Maybe Tat
nextTat limit n now (Tat tat)
  | Clock.elapsed now newTat > limit.burst = Nothing
  | otherwise = Just (Tat newTat)
  where
    newTat = Clock.addMonotonic (max tat now) (Clock.scale limit.interval $ max 0 n)
{-# INLINE nextTat #-}

data Limiter a = Limiter
  { slots :: MutableByteArray RealWorld,
    mask :: Int,
    salt :: Int,
    limit :: Limit,
    clock :: MonotonicClock
  }

newLimiter :: MonotonicClock -> Int -> Limit -> IO (Limiter a)
newLimiter clock n limit = do
  salt <- Random.uniformM Random.globalStdGen
  slots <- newAlignedPinnedByteArray bytes 64
  fillByteArray slots 0 bytes 0
  pure $ Limiter {slots, mask = size - 1, salt, limit, clock}
  where
    -- Round size to the next power of two
    size = 1 `Bits.shiftL` (Bits.finiteBitSize n - Bits.countLeadingZeros (max 1 n - 1))
    bytes = size * sizeOf (undefined :: Tat)

allowN :: (Hashable a) => Limiter a -> a -> Int -> IO Bool
allowN limiter key n = do
  now <- Clock.getMonotonicTime limiter.clock
  let go !tat = case nextTat limiter.limit n now tat of
        Nothing -> pure False
        Just newTat -> do
          prev <- casTat limiter.slots i tat newTat
          if prev == tat then pure True else go prev
  -- Non atomic read is fine here, since the update is check by CAS anyway.
  readByteArray limiter.slots i >>= go
  where
    h = hashWithSalt limiter.salt key
    i = h .&. limiter.mask
{-# INLINE allowN #-}

casTat :: MutableByteArray RealWorld -> Int -> Tat -> Tat -> IO Tat
casTat (MutableByteArray mba) (I# i) (Tat (MonotonicTime (I64# old))) (Tat (MonotonicTime (I64# new))) =
  IO
    ( \s -> case casInt64Array# mba i old new s of
        (# s', prev #) -> (# s', Tat (MonotonicTime (I64# prev)) #)
    )
{-# INLINE casTat #-}
