{-# LANGUAGE CPP #-}

module Distribution.Compat.Time
  ( ModTime
  , getModificationTime
  , setModificationTime
  , getModTime
  , getFileAge
  , getCurTime
  )
where

import Distribution.Compat.Prelude
import Prelude ()

#ifdef __MHS__
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime, posixDayLength, posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Distribution.Compat.Internal.MhsPosix (mhsPathMtimeNs, mhsSetMtimeNs)
#else
import Data.Time (diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime, posixDayLength, utcTimeToPOSIXSeconds)
import System.Directory (getModificationTime, setModificationTime)
#endif

#ifdef __MHS__
getModificationTime :: FilePath -> IO UTCTime
getModificationTime fp = do
  (secs, nsec) <- mhsPathMtimeNs fp
  -- Preserve subsecond precision: whole-second timestamps can miss
  -- changes made within the same second (FileMonitor compares
  -- 'ModTime' values for equality before re-hashing).
  pure $ posixSecondsToUTCTime (fromIntegral secs + fromIntegral nsec / 1000000000)

setModificationTime :: FilePath -> UTCTime -> IO ()
setModificationTime fp t =
  let p = utcTimeToPOSIXSeconds t
      secs = floor p
   in mhsSetMtimeNs fp secs (floor ((p - fromIntegral secs) * 1000000000))
#endif

-- | File's modification time, represented
-- internally as a 64-bit unsigned integer in the Windows UTC format.
newtype ModTime = ModTime Word64
  deriving (Binary, Generic, Bounded, Eq, Ord)

instance Structured ModTime

instance Show ModTime where
  show (ModTime x) = show x

instance Read ModTime where
  readsPrec p str = map (first ModTime) (readsPrec p str)

-- | Return modification time of the given file.
getModTime :: FilePath -> IO ModTime
getModTime = fmap (posixTimeToModTime . utcTimeToPOSIXSeconds) . getModificationTime

windowsTick, secToUnixEpoch :: Word64
windowsTick = 10000000
secToUnixEpoch = 11644473600

-- | Convert 'POSIXTime' to 'ModTime'.
posixTimeToModTime :: POSIXTime -> ModTime
posixTimeToModTime p =
  ModTime $
    ceiling (p * 1e7) -- 100 ns precision
      + (secToUnixEpoch * windowsTick)

-- | Return age of given file in days.
getFileAge :: FilePath -> IO Double
getFileAge file = do
  t0 <- getModificationTime file
  t1 <- getCurrentTime
  return $ realToFrac (t1 `diffUTCTime` t0) / realToFrac posixDayLength

-- | Return the current time as 'ModTime'.
getCurTime :: IO ModTime
getCurTime = posixTimeToModTime `fmap` getPOSIXTime
