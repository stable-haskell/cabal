{-# LANGUAGE CPP #-}
{-# LANGUAGE TypeFamilies #-}
module Distribution.Solver.Types.ResolverPackage
    ( ResolverPackage(..)
    , solverId
    , resolverPackageLibDeps
    , resolverPackageExeDeps
    ) where

import Distribution.Solver.Compat.Prelude
import Prelude ()

import Distribution.Solver.Types.InstSolverPackage
import Distribution.Solver.Types.SolverId
import Distribution.Solver.Types.SolverPackage
import qualified Distribution.Solver.Types.ComponentDeps as CD

import Distribution.Compat.Graph (IsNode(..))
import Distribution.Package (Package(..), HasUnitId(..))
import Distribution.Simple.Utils (ordNub)
import Data.Foldable (fold)

-- | The dependency resolver picks either pre-existing installed packages
-- or it picks source packages along with package configuration.
--
-- This is like the 'InstallPlan.PlanPackage' but with fewer cases.
--
data ResolverPackage loc = PreExisting InstSolverPackage
                         | Configured  (SolverPackage loc)
  deriving (Eq, Read, Show, Generic)

#ifdef __MHS__
instance (Binary loc, Show loc, Read loc) => Binary (ResolverPackage loc) where
  put (PreExisting a) = put (0 :: Int) >> put a
  put (Configured a) = put (1 :: Int) >> put a
  get = do
    tag <- get
    case (tag :: Int) of
      0 -> PreExisting <$> get
      1 -> Configured <$> get
      _ -> fail "Binary ResolverPackage: invalid tag"
#else
instance Binary loc => Binary (ResolverPackage loc)
#endif
instance Structured loc => Structured (ResolverPackage loc)

instance Package (ResolverPackage loc) where
  packageId (PreExisting ipkg)     = packageId ipkg
  packageId (Configured  spkg)     = packageId spkg

-- | The 'SolverId' (graph key) of a resolved package, carrying its build
-- 'Machine' so that host and build copies of the same package remain distinct
-- nodes, and its instance qualifier so that instances of the same package
-- version in one machine do too.
solverId :: ResolverPackage loc -> SolverId
solverId (PreExisting ipkg) = PreExistingId (instSolverMachine ipkg) (packageId ipkg) (installedUnitId ipkg)
solverId (Configured spkg)  = PlannedId (solverPkgMachine spkg) (packageId spkg) (solverPkgQualifier spkg)

resolverPackageLibDeps :: ResolverPackage loc -> CD.ComponentDeps [SolverId]
resolverPackageLibDeps (PreExisting ipkg) = instSolverPkgLibDeps ipkg
resolverPackageLibDeps (Configured spkg) = solverPkgLibDeps spkg

resolverPackageExeDeps :: ResolverPackage loc -> CD.ComponentDeps [SolverId]
resolverPackageExeDeps (PreExisting ipkg) = instSolverPkgExeDeps ipkg
resolverPackageExeDeps (Configured spkg) = solverPkgExeDeps spkg

instance IsNode (ResolverPackage loc) where
  type Key (ResolverPackage loc) = SolverId
  nodeKey = solverId
  -- Use dependencies for ALL components
  nodeNeighbors pkg =
    ordNub $ fold (resolverPackageLibDeps pkg) ++
             fold (resolverPackageExeDeps pkg)
