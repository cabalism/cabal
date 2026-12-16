{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell declarations for "Distribution.Solver.Modular.Dependency".
-- Reflection needs a data type declared in the logic with field names for
-- the selectors it generates.
module Distribution.Solver.Modular.Dependency_LHAssumptions where

import Distribution.Solver.Modular.Dependency
import Distribution.Solver.Modular.Package (I)
import Distribution.Types.VersionRange (VersionRange)

{-@

data CI = Fixed { fixedInstance :: I } | Constrained { constrainedRange :: VersionRange }

data PkgComponent qpn = PkgComponent { pkgComponentPackage :: qpn, pkgComponentPart :: ExposedComponent }

@-}
