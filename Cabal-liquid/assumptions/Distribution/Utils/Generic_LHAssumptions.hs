{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell assumptions about "Distribution.Utils.Generic", for
-- modules verified on their own that import it.
--
-- The nub functions keep every distinct element of their input, keeping the
-- first occurrence ('ordNub') or the last ('ordNubRight'), so the result has
-- the elements of the input and no duplicates.  The unions keep their biased
-- argument whole and add the elements of the other that are not already in
-- it, so a union of a list without duplicates on its biased side has none.
-- The types are defined in "Distribution.Compat.Prelude_LHAssumptions".
module Distribution.Utils.Generic_LHAssumptions where

import qualified Data.Set as Set
import Distribution.Compat.Prelude_LHAssumptions ()
import Distribution.Utils.Generic

{-@

assume ordNub :: Ord a => xs:[a] -> NubOf a xs

assume ordNubRight :: Ord a => xs:[a] -> NubOf a xs

assume listUnion :: Ord a => xs:[a] -> ys:[a] -> LeftUnionOf a xs ys

assume listUnionRight :: Ord a => xs:[a] -> ys:[a] -> RightUnionOf a xs ys

@-}
