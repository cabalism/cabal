{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell declarations for "Distribution.Solver.Modular.Package".
-- Reflection needs a data type declared in the logic with field names for
-- the selectors it generates.
module Distribution.Solver.Modular.Package_LHAssumptions where

import Distribution.Solver.Modular.Package
import Distribution.Types.Version (Version)
import Distribution.Package (UnitId)

{-@

data Loc = Inst { instUnit :: UnitId } | InRepo

measure isInst :: Loc -> Bool
  isInst (Inst u) = true
  isInst InRepo = false

data I = I { instanceVersion :: Version, instanceLoc :: Loc }

data PI qpn = PI { piPackage :: qpn, piInstance :: I }

@-}
