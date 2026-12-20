module GHC.Clock (getMonotonicTime) where

-- | MicroHs's base provides no monotonic clock. Build timings are only
-- diagnostic output, so report zero.
getMonotonicTime :: IO Double
getMonotonicTime = return 0
