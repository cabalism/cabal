{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell assumptions for names in scope through
-- "Distribution.Compat.Prelude".
--
-- LiquidHaskell models 'Word' and 'Word64' as integers but, unlike for the
-- narrower word types, does not state that they are non-negative.  No upper
-- bound is stated: a literal of 2^64 made the invariant unsatisfiable, which
-- makes every specification in a module that mentions a 'Word64' hold
-- vacuously.
--
-- LiquidHaskell ships no specifications for 'NonEmpty'.  The measure 'neLen'
-- is its length, so that it can be related to the length of a list.
--
-- The measure 'unique' holds of a list without duplicates and @Unique@ is
-- the type of one.  @NubOf@ is the type of a list with the elements of
-- another and no duplicates, and
-- @LeftUnionOf@ and @RightUnionOf@ the type of a union of two lists that
-- keeps the first or the second whole, so that the specifications of
-- "Distribution.Utils.Generic" and its assumptions companion share them.
module Distribution.Compat.Prelude_LHAssumptions where

import Data.Maybe_LHAssumptions ()
import qualified Data.Set as Set
import Data.Word
import Distribution.Compat.Prelude

{-@

invariant {v:Word | 0 <= v}
invariant {v:Word64 | 0 <= v}

measure neLen :: NonEmpty a -> Int
  neLen ((:|) x xs) = 1 + len xs

measure unique :: [a] -> Bool
  unique [] = true
  unique (x:xs) = unique xs && not (Set_mem x (Set.listElts xs))

type Unique a = {v:[a] | unique v}

type NubOf a XS = {v:Unique a | len v <= len XS && Set.listElts v == Set.listElts XS}

predicate UnionElems V XS YS = len V <= len XS + len YS && Set.listElts V == Set_cup (Set.listElts XS) (Set.listElts YS)

type LeftUnionOf a XS YS = {v:[a] | UnionElems v XS YS && len XS <= len v && (unique XS => unique v)}

type RightUnionOf a XS YS = {v:[a] | UnionElems v XS YS && len YS <= len v && (unique YS => unique v)}

@-}
