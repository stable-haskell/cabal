{-# LANGUAGE CPP #-}

module Distribution.Client.Types.BuildResults
  ( BuildOutcome
  , BuildOutcomes
  , BuildFailure (..)
  , BuildResult (..)
  , TestsResult (..)
  , DocsResult (..)
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Types.InstalledPackageInfo (InstalledPackageInfo)
import Distribution.Types.PackageId (PackageId)
import Distribution.Types.UnitId (UnitId)

-- | A summary of the outcome for building a single package.
type BuildOutcome = Either BuildFailure BuildResult

-- | A summary of the outcome for building a whole set of packages.
type BuildOutcomes = Map UnitId BuildOutcome

data BuildFailure
  = PlanningFailed
  | DependentFailed PackageId
  | GracefulFailure String
  | DownloadFailed SomeException
  | UnpackFailed SomeException
  | ConfigureFailed SomeException
  | BuildFailed SomeException
  | TestsFailed SomeException
  | InstallFailed SomeException
  deriving (Show, Generic)

instance Exception BuildFailure

-- Note that the @Maybe InstalledPackageInfo@ is a slight hack: we only
-- the public library's 'InstalledPackageInfo' is stored here, even if
-- there were 'InstalledPackageInfo' from internal libraries.  This
-- 'InstalledPackageInfo' is not used anyway, so it makes no difference.
data BuildResult
  = BuildResult
      DocsResult
      TestsResult
      (Maybe InstalledPackageInfo)
  deriving (Read, Show, Generic)

data DocsResult = DocsNotTried | DocsFailed | DocsOk
  deriving (Read, Show, Generic)
data TestsResult = TestsNotTried | TestsOk
  deriving (Read, Show, Generic)

#ifdef __MHS__
instance Binary BuildFailure where
  put PlanningFailed = put (0 :: Int)
  put (DependentFailed p) = put (1 :: Int) >> put p
  put (GracefulFailure s) = put (2 :: Int) >> put s
  put (DownloadFailed e) = put (3 :: Int) >> put e
  put (UnpackFailed e) = put (4 :: Int) >> put e
  put (ConfigureFailed e) = put (5 :: Int) >> put e
  put (BuildFailed e) = put (6 :: Int) >> put e
  put (TestsFailed e) = put (7 :: Int) >> put e
  put (InstallFailed e) = put (8 :: Int) >> put e
  get = do
    tag <- get
    case (tag :: Int) of
      0 -> return PlanningFailed
      1 -> DependentFailed <$> get
      2 -> GracefulFailure <$> get
      3 -> DownloadFailed <$> get
      4 -> UnpackFailed <$> get
      5 -> ConfigureFailed <$> get
      6 -> BuildFailed <$> get
      7 -> TestsFailed <$> get
      8 -> InstallFailed <$> get
      _ -> fail "Binary BuildFailure: invalid tag"
#else
instance Binary BuildFailure
#endif
instance Binary BuildResult
instance Binary DocsResult
instance Binary TestsResult

instance Structured BuildFailure
instance Structured BuildResult
instance Structured DocsResult
instance Structured TestsResult
