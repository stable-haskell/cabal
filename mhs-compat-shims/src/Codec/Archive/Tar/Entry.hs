-- | Tar paths and entry metadata for the MicroHs tar implementation.
module Codec.Archive.Tar.Entry
  ( Entry (..)
  , EntryContent (..)
  , TypeCode
  , TarPath (..)
  , EpochTime
  , Permissions
  , ordinaryFilePermissions
  , toTarPath
  , entryPath
  , directoryEntry
  , fileEntry
  ) where

import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Int (Int64)
import System.FilePath (isAbsolute, normalise, splitDirectories)

-- | A validated path inside a tar archive: relative, without @..@
-- components. Build one with 'toTarPath'.
newtype TarPath = TarPath {fromTarPath :: FilePath}
  deriving (Eq, Ord, Show)

-- | Time in seconds since the Unix epoch, as stored in tar headers.
type EpochTime = Int64

-- | File permission bits (the low 12 bits of the mode field).
type Permissions = Int

-- | Default permissions for regular files (0o644).
ordinaryFilePermissions :: Permissions
ordinaryFilePermissions = 420

-- | Default permissions for directories (0o755).
directoryPermissions :: Permissions
directoryPermissions = 493

-- | A tar archive entry: its path, content, permissions and modification time.
data Entry = Entry
  { entryTarPath :: TarPath
  , entryContent :: EntryContent
  , entryPermissions :: Permissions
  , entryTime :: EpochTime
  }
  deriving (Show)

-- | The file path of a tar archive entry.
entryPath :: Entry -> FilePath
entryPath = fromTarPath . entryTarPath

-- | Validate a file path for use inside a tar archive.
toTarPath :: Bool -> FilePath -> Either String TarPath
toTarPath _isDir fp
  | null norm = Left "empty tar path"
  | isAbsolute norm = Left ("absolute tar path: " ++ show fp)
  | ".." `elem` splitDirectories norm = Left ("tar path escapes its directory: " ++ show fp)
  | otherwise = Right (TarPath norm)
  where
    norm = normalise fp

-- | The content of a tar archive entry.
data EntryContent
  = NormalFile LBS.ByteString Int
  | Directory
  | OtherEntryType TypeCode LBS.ByteString Int
  deriving (Show)

-- | Tar type-flag code (a single 'Char').
type TypeCode = Char

-- | A directory entry with default directory permissions.
directoryEntry :: TarPath -> Entry
directoryEntry tp = Entry tp Directory directoryPermissions 0

-- | A regular file entry with default file permissions.
fileEntry :: TarPath -> ByteString -> Entry
fileEntry tp content =
  Entry tp (NormalFile content (fromIntegral (LBS.length content))) ordinaryFilePermissions 0
