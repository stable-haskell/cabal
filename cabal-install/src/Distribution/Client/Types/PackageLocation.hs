{-# LANGUAGE CPP #-}

module Distribution.Client.Types.PackageLocation
  ( PackageLocation (..)
  , UnresolvedPkgLoc
  , ResolvedPkgLoc
  , UnresolvedSourcePackage
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import qualified Data.Text as T
import Network.URI (URI)

import Distribution.Types.PackageId (PackageId)

import Distribution.Client.Types.Repo
import Distribution.Client.Types.SourceRepo (SourceRepoMaybe, SourceRepositoryPackage (..))
import Distribution.Pretty
import Distribution.Solver.Types.SourcePackage (SourcePackage)

type UnresolvedPkgLoc = PackageLocation (Maybe FilePath)

type ResolvedPkgLoc = PackageLocation FilePath

data PackageLocation local
  = -- | An unpacked package in the given dir, or current dir
    LocalUnpackedPackage FilePath
  | -- | A package as a tarball that's available as a local tarball
    LocalTarballPackage FilePath
  | -- | A package as a tarball from a remote URI
    RemoteTarballPackage URI local
  | -- | A package available as a tarball from a repository.
    --
    -- It may be from a local repository or from a remote repository, with a
    -- locally cached copy. ie a package available from hackage
    RepoTarballPackage Repo PackageId local
  | -- | A package available from a version control system source repository
    RemoteSourceRepoPackage SourceRepoMaybe local
  deriving (Read, Show, Functor, Eq, Ord, Generic)

instance Pretty (PackageLocation local) where
  pretty (LocalUnpackedPackage fp) = showFilePath fp
  pretty (LocalTarballPackage fp) = showFilePath fp
  pretty (RemoteTarballPackage uri _) = showToken $ show uri
  pretty (RepoTarballPackage repo pid _) = pretty pid <> showToken "@" <> pretty (repoName repo)
  pretty (RemoteSourceRepoPackage sourceRepo _) =
    pretty (srpType sourceRepo) <+> showToken (T.unpack (srpLocation sourceRepo))

#ifdef __MHS__
instance Binary local => Binary (PackageLocation local) where
  put (LocalUnpackedPackage fp) = put (0 :: Int) >> put fp
  put (LocalTarballPackage fp) = put (1 :: Int) >> put fp
  put (RemoteTarballPackage u l) = put (2 :: Int) >> put u >> put l
  put (RepoTarballPackage r p l) = put (3 :: Int) >> put r >> put p >> put l
  put (RemoteSourceRepoPackage s l) = put (4 :: Int) >> put s >> put l
  get = do
    tag <- get
    case (tag :: Int) of
      0 -> LocalUnpackedPackage <$> get
      1 -> LocalTarballPackage <$> get
      2 -> RemoteTarballPackage <$> get <*> get
      3 -> RepoTarballPackage <$> get <*> get <*> get
      4 -> RemoteSourceRepoPackage <$> get <*> get
      _ -> fail "Binary PackageLocation: invalid tag"
#else
instance Binary local => Binary (PackageLocation local)
#endif
instance Structured local => Structured (PackageLocation local)

-- | Convenience alias for 'SourcePackage UnresolvedPkgLoc'.
type UnresolvedSourcePackage = SourcePackage UnresolvedPkgLoc
