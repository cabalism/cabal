{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell assumptions about "Data.List.NonEmpty", as far as the
-- pilot needs them.  The plugin ships none.  The measure @neLen@ comes from
-- "Distribution.Compat.Prelude_LHAssumptions", so that both companions
-- speak of the same length.
--
-- @scanr@ gets no specification.  It takes any 'Foldable', whose size the
-- plugin cannot see, so nothing general can be said about the length of
-- its result.
module Data.List.NonEmpty_LHAssumptions where

import Prelude hiding (init, last, length)
import Data.List.NonEmpty
import Distribution.Compat.Prelude_LHAssumptions ()

{-@

assume fromList :: xs:{v:[a] | len v > 0} -> {ne:NonEmpty a | neLen ne == len xs}
assume toList :: ne:NonEmpty a -> {xs:[a] | len xs == neLen ne}
assume init :: ne:NonEmpty a -> {xs:[a] | len xs == neLen ne - 1}
assume length :: ne:NonEmpty a -> {n:Int | n == neLen ne}
assume (<|) :: a -> ne:NonEmpty a -> {r:NonEmpty a | neLen r == neLen ne + 1}
assume nub :: Eq a => ne:NonEmpty a -> {r:NonEmpty a | neLen r <= neLen ne}

@-}
