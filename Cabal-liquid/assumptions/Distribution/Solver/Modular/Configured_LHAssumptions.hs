{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell declarations for "Distribution.Solver.Modular.Configured",
-- naming the fields of a configured package so that specifications can
-- reach the package instance the solver chose.
module Distribution.Solver.Modular.Configured_LHAssumptions where

import Distribution.PackageDescription (FlagAssignment)
import Distribution.Solver.Modular.Configured
import Distribution.Solver.Modular.Package
import Distribution.Solver.Modular.Package_LHAssumptions ()
import Distribution.Solver.Types.ComponentDeps (ComponentDeps)
import Distribution.Solver.Types.OptionalStanza

{-@

data CP qpn = CP { cpPI :: PI qpn, cpFlags :: FlagAssignment, cpStanzas :: OptionalStanzaSet, cpDeps :: ComponentDeps [PI qpn] }

@-}
