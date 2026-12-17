{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell assumptions about "Distribution.Simple.PackageIndex", the
-- index of installed packages, as far as the pilot needs them.  The index is
-- modelled by the set of unit ids it holds, which is by definition the set
-- for which 'lookupUnitId' finds a package.
module Distribution.Simple.PackageIndex_LHAssumptions where

import Data.Maybe_LHAssumptions ()
import qualified Data.Set as Set
import Distribution.Package (UnitId)
import Distribution.Simple.PackageIndex

{-@

measure installedUnits :: PackageIndex a -> Set.Set UnitId

assume lookupUnitId :: idx:PackageIndex a -> uid:UnitId -> {o:Maybe a | isJust o <=> Set_mem uid (installedUnits idx)}

@-}
