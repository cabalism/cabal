{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell assumptions about "Distribution.Solver.Types.PackageIndex",
-- the index of source packages, for modules that import it from the library.
-- The module itself is verified in its own sub-library, where its buckets
-- are specified; here the index is modelled by the set of package ids for
-- which 'lookupPackageId' finds a package, which is what that set means.
module Distribution.Solver.Types.PackageIndex_LHAssumptions where

import Data.Maybe_LHAssumptions ()
import qualified Data.Set as Set
import Distribution.Package (Package, PackageIdentifier)
import Distribution.Solver.Types.PackageIndex

{-@

measure sourceIds :: PackageIndex pkg -> Set.Set PackageIdentifier

assume lookupPackageId :: Package pkg => idx:PackageIndex pkg -> pid:PackageIdentifier -> {o:Maybe pkg | isJust o <=> Set_mem pid (sourceIds idx)}

@-}
