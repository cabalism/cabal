{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell declarations for "Distribution.Solver.Types.PackagePath",
-- naming the fields of a qualified name.
module Distribution.Solver.Types.PackagePath_LHAssumptions where

import Distribution.Solver.Types.PackagePath

{-@

data Qualified a = Q { qPath :: PackagePath, qName :: a }

@-}
