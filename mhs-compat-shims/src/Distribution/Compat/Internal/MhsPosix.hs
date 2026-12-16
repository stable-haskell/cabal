{-# LANGUAGE CPP #-}

-- | Low-level POSIX file queries for the MHS (MicroHs) build.
--
-- Under GHC this module reimplements the same interface on top of
-- "System.Directory", so the GHC build behaves exactly as before.
-- Under MHS the operations are implemented with a direct libc FFI
-- ("chmod") plus the small C helpers in @cbits/mhs_posix.c@ that hide
-- the platform-specific @struct stat@ layout.
--
-- Cabal uses these operations internally for POSIX file handling.
module Distribution.Compat.Internal.MhsPosix
  ( MhsPathKind (..)
  , mhsPathKind
  , mhsPathMode
  , mhsPathMtime
  , mhsPathMtimeNs
  , mhsSetMtime
  , mhsSetMtimeNs
  , mhsChmod
  , mhsCreateExclusive
  ) where

#if defined(__MHS__) || defined(MHS)

import Foreign.C.Error (throwErrnoIfMinus1_, throwErrnoPath)
import Foreign.C.String (CString, withCAString)
import Foreign.C.Types (CInt, CLong)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)

-- | Classification of a path, see @mhs_path_kind@ in @cbits/mhs_posix.c@.
data MhsPathKind
  = MhsMissing
  | MhsFile
  | MhsDir
  | MhsLink
  | MhsOther
  deriving (Eq, Ord, Show)

foreign import ccall "mhs_posix.h mhs_path_kind" c_path_kind
  :: CString -> CInt -> IO CInt
foreign import ccall "mhs_posix.h mhs_path_mode" c_path_mode
  :: CString -> Ptr CLong -> IO CInt
foreign import ccall "mhs_posix.h mhs_path_mtime" c_path_mtime
  :: CString -> Ptr CLong -> IO CInt
foreign import ccall "mhs_posix.h mhs_path_mtime_ns" c_path_mtime_ns
  :: CString -> Ptr CLong -> Ptr CLong -> IO CInt
foreign import ccall "mhs_posix.h mhs_set_mtime" c_setMtime
  :: CString -> CLong -> IO CInt
foreign import ccall "mhs_posix.h mhs_set_mtime_ns" c_setMtime_ns
  :: CString -> CLong -> CLong -> IO CInt
foreign import ccall "mhs_posix.h mhs_create_exclusive" c_createExclusive
  :: CString -> CInt -> IO CInt
foreign import ccall "mhs_posix.h chmod" c_chmod
  :: CString -> CInt -> IO CInt

-- | Classify a path.  When the second argument is 'True', symbolic
-- links are followed (like @stat@); otherwise the link itself is
-- reported (like @lstat@).  Missing paths report 'MhsMissing' rather
-- than throwing; other errors throw.
mhsPathKind :: FilePath -> Bool -> IO MhsPathKind
mhsPathKind fp follow =
  withCAString fp $ \cfp -> do
    r <- c_path_kind cfp (if follow then 1 else 0)
    case r of
      0 -> pure MhsMissing
      1 -> pure MhsFile
      2 -> pure MhsDir
      3 -> pure MhsLink
      _ ->
        if r > 0
          then pure MhsOther
          else throwErrnoPath "mhsPathKind" fp

-- | Raw permission bits of a path (following links), as for @st_mode@.
-- Throws when the path does not exist.
mhsPathMode :: FilePath -> IO Int
mhsPathMode fp =
  withCAString fp $ \cfp ->
    alloca $ \pmode -> do
      throwErrnoIfMinus1_ "mhsPathMode" (c_path_mode cfp pmode)
      fromIntegral <$> peek pmode

-- | File modification time in whole seconds since the POSIX epoch.
mhsPathMtime :: FilePath -> IO Integer
mhsPathMtime fp =
  withCAString fp $ \cfp ->
    alloca $ \pmtime -> do
      throwErrnoIfMinus1_ "mhsPathMtime" (c_path_mtime cfp pmtime)
      fromIntegral <$> peek pmtime

-- | File modification time with subsecond precision: whole seconds
-- and nanoseconds since the POSIX epoch.  Whole-second timestamps
-- can miss changes within the same second, so timestamp comparisons
-- should use this form.
mhsPathMtimeNs :: FilePath -> IO (Integer, Integer)
mhsPathMtimeNs fp =
  withCAString fp $ \cfp ->
    alloca $ \psec ->
      alloca $ \pnsec -> do
        throwErrnoIfMinus1_ "mhsPathMtimeNs" (c_path_mtime_ns cfp psec pnsec)
        secs <- fromIntegral <$> peek psec
        nsec <- fromIntegral <$> peek pnsec
        pure (secs, nsec)

-- | Set access and modification times to whole seconds since the POSIX epoch.
mhsSetMtime :: FilePath -> Integer -> IO ()
mhsSetMtime fp secs =
  withCAString fp $ \cfp ->
    throwErrnoIfMinus1_ "mhsSetMtime" (c_setMtime cfp (fromIntegral secs))

-- | Set access and modification times to seconds plus nanoseconds
-- since the POSIX epoch.
mhsSetMtimeNs :: FilePath -> Integer -> Integer -> IO ()
mhsSetMtimeNs fp secs nsec =
  withCAString fp $ \cfp ->
    throwErrnoIfMinus1_ "mhsSetMtimeNs" (c_setMtime_ns cfp (fromIntegral secs) (fromIntegral nsec))

-- | Set raw permission bits, as for @chmod@.
mhsChmod :: FilePath -> Int -> IO ()
mhsChmod fp mode =
  withCAString fp $ \cfp ->
    throwErrnoIfMinus1_ "mhsChmod" (c_chmod cfp (fromIntegral mode))

-- | Atomically create a regular file, failing when the path already
-- exists (including dangling symlinks, which @O_EXCL@ does not
-- follow). Returns 'True' when the file was created and 'False' when
-- it already exists; other errors throw.
mhsCreateExclusive :: FilePath -> Int -> IO Bool
mhsCreateExclusive fp mode =
  withCAString fp $ \cfp -> do
    r <- c_createExclusive cfp (fromIntegral mode)
    if r == 0
      then pure True
      else
        if r == 1
          then pure False
          else throwErrnoPath "mhsCreateExclusive" fp

#else

-- GHC fallback: reimplement the same interface on top of
-- "System.Directory" for direct users of this module.
import Data.Bits ((.&.), (.|.))
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import System.Directory
  ( Permissions (..)
  , doesDirectoryExist
  , doesFileExist
  , getModificationTime
  , getPermissions
  , pathIsSymbolicLink
  , setModificationTime
  , setPermissions
  )

-- | Classification of a path.
data MhsPathKind
  = MhsMissing
  | MhsFile
  | MhsDir
  | MhsLink
  | MhsOther
  deriving (Eq, Ord, Show)

-- | Classify a path, following links when asked.
mhsPathKind :: FilePath -> Bool -> IO MhsPathKind
mhsPathKind fp follow = do
  isLink <- if follow then pure False else pathIsSymbolicLink fp
  if isLink
    then pure MhsLink
    else do
      isFile <- doesFileExist fp
      if isFile
        then pure MhsFile
        else do
          isDir <- doesDirectoryExist fp
          pure (if isDir then MhsDir else MhsMissing)

-- | Approximate raw permission bits from 'getPermissions'.
mhsPathMode :: FilePath -> IO Int
mhsPathMode fp = do
  p <- getPermissions fp
  pure $
    (if readable p then 0o444 else 0)
      .|. (if writable p then 0o222 else 0)
      .|. (if executable p then 0o111 else 0)

-- | File modification time in whole seconds since the POSIX epoch.
mhsPathMtime :: FilePath -> IO Integer
mhsPathMtime fp = fst <$> mhsPathMtimeNs fp

-- | File modification time as seconds plus nanoseconds.
mhsPathMtimeNs :: FilePath -> IO (Integer, Integer)
mhsPathMtimeNs fp = do
  t <- getModificationTime fp
  let p = utcTimeToPOSIXSeconds t
      secs = floor p
  pure (secs, floor ((p - fromIntegral secs) * 1000000000))

-- | Set access and modification times to whole seconds since the POSIX epoch.
mhsSetMtime :: FilePath -> Integer -> IO ()
mhsSetMtime fp secs = mhsSetMtimeNs fp secs 0

-- | Set access and modification times to seconds plus nanoseconds.
mhsSetMtimeNs :: FilePath -> Integer -> Integer -> IO ()
mhsSetMtimeNs fp secs nsec =
  setModificationTime fp $
    posixSecondsToUTCTime $
      fromIntegral secs + fromIntegral nsec / 1000000000

-- | Set permission bits (owner bits only, as for 'setPermissions').
mhsChmod :: FilePath -> Int -> IO ()
mhsChmod fp mode = do
  p <- getPermissions fp
  setPermissions
    fp
    p
      { readable = mode .&. 0o444 /= 0
      , writable = mode .&. 0o222 /= 0
      , executable = mode .&. 0o111 /= 0
      }

-- | Best-effort 'mhsCreateExclusive' for GHC builds: GHC's own file
-- opening has no 'O_EXCL' mode without @unix@, and this helper is only
-- used by the MHS-only creation paths. The existence check plus the
-- caller's retry loop close the practical collision window.
mhsCreateExclusive :: FilePath -> Int -> IO Bool
mhsCreateExclusive fp _mode = do
  exists <- doesFileExist fp
  if exists
    then pure False
    else writeFile fp "" >> pure True

#endif
