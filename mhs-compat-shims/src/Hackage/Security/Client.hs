{-# LANGUAGE RankNTypes #-}

-- | Types needed by callers shared with hackage-security. Every repository
-- operation fails before it can fetch, read or validate repository data.
module Hackage.Security.Client
  ( Repository
  , withUnsupportedRepository
  , unsupportedRepositoryMessage
  , Hash (..)
  , HasUpdates (..)
  , HttpLib
  , checkForUpdates
  , downloadPackage'
  , withIndex
  , uncheckClientErrors
  , IndexCallbacks (..)
  , indexLookupFileInfo
  , indexLookupHash
  , IndexEntry (..)
  , IndexPath (..)
  , IndexDirectory
  , DirectoryEntry
  , directoryFirst
  , directoryEntryBlockNo
  , FileInfo
  , FileLength (..)
  , fileInfoLength
  , compareTrustedFileInfo
  , computeFileInfo
  , trusted
  , InvalidPackageException
  , VerificationError
  ) where

import Control.Exception (Exception)
import Data.ByteString.Lazy (ByteString)
import Data.Int (Int64)
import Data.Time (UTCTime)
import Data.Word (Word32)
import Hackage.Security.Util.Path (Absolute, Path)
import Hackage.Security.Util.Some (Some)

data Repository down
data HttpLib

unsupportedRepositoryMessage :: String
unsupportedRepositoryMessage =
  "Secure repositories are not supported in this build of cabal-install."

unsupportedRepository :: IO a
unsupportedRepository = ioError (userError unsupportedRepositoryMessage)

withUnsupportedRepository :: (forall down. Repository down -> IO a) -> IO a
withUnsupportedRepository _ = unsupportedRepository

newtype Hash = Hash String

data HasUpdates = NoUpdates | HasUpdates

checkForUpdates :: Repository down -> Maybe UTCTime -> IO HasUpdates
checkForUpdates _ _ = unsupportedRepository

downloadPackage' :: Repository down -> package -> FilePath -> IO ()
downloadPackage' _ _ _ = unsupportedRepository

withIndex :: Repository down -> (IndexCallbacks -> IO a) -> IO a
withIndex _ _ = unsupportedRepository

uncheckClientErrors :: IO a -> IO a
uncheckClientErrors = id

data IndexCallbacks = IndexCallbacks
  { indexDirectory :: IndexDirectory
  , indexLookupEntry :: forall package name. DirectoryEntry -> IO (Some (IndexEntry package name), Maybe DirectoryEntry)
  }

indexLookupFileInfo :: IndexCallbacks -> package -> IO FileInfo
indexLookupFileInfo _ _ = unsupportedRepository

indexLookupHash :: IndexCallbacks -> package -> IO Hash
indexLookupHash _ _ = unsupportedRepository

data IndexPath package name
  = IndexPkgMetadata package
  | IndexPkgCabal package
  | IndexPkgPrefs name

data IndexEntry package name a = IndexEntry
  { indexEntryPathParsed :: Maybe (IndexPath package name)
  , indexEntryContent :: ByteString
  , indexEntryTime :: Int64
  }

data IndexDirectory
data DirectoryEntry

directoryFirst :: IndexDirectory -> DirectoryEntry
directoryFirst _ = error unsupportedRepositoryMessage

directoryEntryBlockNo :: DirectoryEntry -> Word32
directoryEntryBlockNo _ = error unsupportedRepositoryMessage

newtype FileLength = FileLength Int64
  deriving (Eq)

data FileInfo

fileInfoLength :: FileInfo -> FileLength
fileInfoLength _ = error unsupportedRepositoryMessage

compareTrustedFileInfo :: FileInfo -> FileInfo -> Bool
compareTrustedFileInfo _ _ = error unsupportedRepositoryMessage

computeFileInfo :: Path Absolute -> IO FileInfo
computeFileInfo _ = unsupportedRepository

trusted :: a -> a
trusted = id

data InvalidPackageException
  deriving (Show)

instance Exception InvalidPackageException

data VerificationError
  deriving (Show)

instance Exception VerificationError
