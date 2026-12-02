{-# LANGUAGE CPP #-}

module Distribution.Client.Types.PackageSpecifier
  ( PackageSpecifier (..)
  , pkgSpecifierTarget
  , pkgSpecifierConstraints
  , mkNamedPackage
  ) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Distribution.Package (Package (..), PackageIdentifier (..), packageName, packageVersion)
import Distribution.Types.PackageName (PackageName)
import Distribution.Version (nullVersion, thisVersion)

import Distribution.Solver.Types.ConstraintSource
import Distribution.Solver.Types.LabeledPackageConstraint
import Distribution.Solver.Types.PackageConstraint

-- | A fully or partially resolved reference to a package.
data PackageSpecifier pkg
  = -- | A partially specified reference to a package (either source or
    -- installed). It is specified by package name and optionally some
    -- required properties. Use a dependency resolver to pick a specific
    -- package satisfying these properties.
    NamedPackage PackageName [PackageProperty]
  | -- | A fully specified source package.
    SpecificSourcePackage pkg
  deriving (Eq, Show, Functor, Generic)

{- FOURMOLU_DISABLE -}
#ifdef __MHS__
instance Binary pkg => Binary (PackageSpecifier pkg) where
  put (NamedPackage n ps) = putWord8 0 >> put n >> put ps
  put (SpecificSourcePackage p) = putWord8 1 >> put p
  get = do
    tag <- getWord8
    case tag of
      0 -> NamedPackage <$> get <*> get
      1 -> SpecificSourcePackage <$> get
      _ -> fail "Binary PackageSpecifier: invalid tag"
#else
instance Binary pkg => Binary (PackageSpecifier pkg)
#endif
{- FOURMOLU_ENABLE -}
instance Structured pkg => Structured (PackageSpecifier pkg)

pkgSpecifierTarget :: Package pkg => PackageSpecifier pkg -> PackageName
pkgSpecifierTarget (NamedPackage name _) = name
pkgSpecifierTarget (SpecificSourcePackage pkg) = packageName pkg

pkgSpecifierConstraints
  :: Package pkg
  => PackageSpecifier pkg
  -> [LabeledPackageConstraint]
pkgSpecifierConstraints (NamedPackage name props) = map toLpc props
  where
    toLpc prop =
      LabeledPackageConstraint
        (PackageConstraint (scopeToplevel name) prop)
        ConstraintSourceUserTarget
pkgSpecifierConstraints (SpecificSourcePackage pkg) =
  [LabeledPackageConstraint pc ConstraintSourceUserTarget]
  where
    pc =
      PackageConstraint
        (ConstraintScope Nothing (ScopeTarget $ packageName pkg))
        (PackagePropertyVersion $ thisVersion (packageVersion pkg))

mkNamedPackage :: PackageIdentifier -> PackageSpecifier pkg
mkNamedPackage pkgId =
  NamedPackage
    (pkgName pkgId)
    [PackagePropertyVersion (thisVersion $ pkgVersion pkgId) | pkgVersion pkgId /= nullVersion]
