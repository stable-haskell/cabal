{-# LANGUAGE ForeignFunctionInterface #-}

module GHC.Clock (getMonotonicTime) where

import Data.Int (Int64)

-- Use the POSIX monotonic clock, which also advances while I/O blocks.
foreign import ccall "mhs_clock.h mhs_monotonic_nanoseconds" monotonicNanoseconds :: IO Int64

getMonotonicTime :: IO Double
getMonotonicTime = do
  ns <- monotonicNanoseconds
  if ns < 0
    then ioError (userError "clock_gettime(CLOCK_MONOTONIC) failed")
    else pure (fromIntegral ns / 1000000000)
