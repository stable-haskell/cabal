{-# LANGUAGE CPP #-}
module Distribution.Solver.Types.SolverPackage
    ( SolverPackage(..)
    ) where

import Distribution.Solver.Compat.Prelude
import Prelude ()

import Distribution.Package ( Package(..) )
import Distribution.PackageDescription ( FlagAssignment )
import Distribution.Solver.Types.ComponentDeps ( ComponentDeps )
import Distribution.Solver.Types.OptionalStanza
import Distribution.Solver.Types.GoalScope ( GoalScope )
import Distribution.Solver.Types.SolverId
import Distribution.Solver.Types.SourcePackage
import Distribution.Solver.Types.Machine ( Machine )

-- | A 'SolverPackage' is a package specified by the dependency solver.
-- It will get elaborated into a 'ConfiguredPackage' or even an
-- 'ElaboratedConfiguredPackage'.
--
-- NB: 'SolverPackage's are essentially always with 'UnresolvedPkgLoc',
-- but for symmetry we have the parameter.  (Maybe it can be removed.)
--
data SolverPackage loc = SolverPackage {
        -- | The build machine this package is to be built for.
        solverPkgMachine   :: Machine,
        solverPkgSource  :: SourcePackage loc,
        solverPkgFlags   :: FlagAssignment,
        solverPkgStanzas :: OptionalStanzaSet,
        solverPkgLibDeps :: ComponentDeps [SolverId],
        solverPkgExeDeps :: ComponentDeps [SolverId],
        -- | Which instance of the package this is, see 'solverQualifier'.
        solverPkgQualifier :: Maybe GoalScope
    }
  deriving (Eq, Read, Show, Generic)

#ifdef __MHS__
instance (Binary loc, Show loc, Read loc) => Binary (SolverPackage loc) where
  put (SolverPackage a b c d e f g) = put a >> put b >> put c >> put d >> put e >> put f >> put g
  get = SolverPackage <$> get <*> get <*> get <*> get <*> get <*> get <*> get
#else
instance Binary loc => Binary (SolverPackage loc)
#endif
instance Structured loc => Structured (SolverPackage loc)

instance Package (SolverPackage loc) where
  packageId = packageId . solverPkgSource
