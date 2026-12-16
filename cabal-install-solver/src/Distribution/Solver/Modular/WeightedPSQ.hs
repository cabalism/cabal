module Distribution.Solver.Modular.WeightedPSQ (
    WeightedPSQ
  , fromList
  , toList
  , keys
  , weights
  , isZeroOrOne
  , filter
  , lookup
  , mapWithKey
  , mapWeightsWithKey
  , traverseWithKey
  , union
  , takeUntil
  ) where

import qualified Data.Foldable as F
import qualified Data.List as L
-- Imported for LiquidHaskell's listElts measure, which it only loads for
-- modules that import Data.Set.
import qualified Data.Set as Set ()
import Data.Ord (comparing)
import qualified Data.Traversable as T
import Prelude hiding (filter, lookup)

-- | An association list that is sorted by weight.
--
-- Each element has a key ('k'), value ('v'), and weight ('w'). All operations
-- that add elements or modify weights stably sort the elements by weight.
--
-- The @{-\@ ... \@-}@ comments are LiquidHaskell specifications, checked by
-- building the Cabal-liquid package, see @cabal.liquid.project@, and inert
-- otherwise.  The sorting by weight is the type of the list inside, so every
-- construction is checked against it; the sort itself, 'sortByWeight', is
-- assumed, as are 'mapWithKey' and 'traverseWithKey', whose maps keep the
-- weights in a way LiquidHaskell cannot follow.  The operations read the
-- list through 'toList', whose specification is assumed too, see the
-- comment there.
{-@ type SortedByWeight w k v = [(w, k, v)]<{\x y -> triple_1 x <= triple_1 y}> @-}
{-@ newtype WeightedPSQ w k v = WeightedPSQ { wpsqList :: SortedByWeight w k v } @-}
newtype WeightedPSQ w k v = WeightedPSQ [(w, k, v)]
  deriving (Eq, Show, Functor, F.Foldable, T.Traversable)

-- What liquid-base leaves unsaid about 'L.filter': it keeps the order of
-- the elements it keeps.
{-@ assume L.filter :: forall <p :: a -> a -> Bool>. (a -> Bool) -> xs:[a]<p> -> {v:[a]<p> | len v <= len xs} @-}

-- | /O(N)/.
{-@ filter :: (v -> Bool) -> q:WeightedPSQ k w v -> {r:WeightedPSQ k w v | len (wpsqList r) <= len (wpsqList q)} @-}
filter :: (v -> Bool) -> WeightedPSQ k w v -> WeightedPSQ k w v
filter p = WeightedPSQ . L.filter (p . triple_3) . toList

-- | /O(1)/. Return @True@ if the @WeightedPSQ@ contains zero or one elements.
{-@ isZeroOrOne :: q:WeightedPSQ w k v -> {b:Bool | b <=> len (wpsqList q) <= 1} @-}
isZeroOrOne :: WeightedPSQ w k v -> Bool
isZeroOrOne q = case toList q of
  [] -> True
  [_] -> True
  _ -> False

-- | /O(1)/. Return the elements in order.
--
-- Assumed: matching on the constructor of a newtype with a type parameter
-- does not tell LiquidHaskell that the list is the one inside the argument
-- (liquidhaskell issue 2766), so that fact is trusted here, once, and every
-- other operation reaches the list through 'toList'.
{-@ assume toList :: q:WeightedPSQ w k v -> {xs:SortedByWeight w k v | xs == wpsqList q} @-}
toList :: WeightedPSQ w k v -> [(w, k, v)]
toList (WeightedPSQ xs) = xs

-- | /O(N log N)/.
{-@ fromList :: Ord w => xs:[(w, k, v)] -> {q:WeightedPSQ w k v | len (wpsqList q) == len xs && Set.listElts (wpsqList q) == Set.listElts xs} @-}
fromList :: Ord w => [(w, k, v)] -> WeightedPSQ w k v
fromList = WeightedPSQ . sortByWeight

-- Assumed: a stable sort by weight returns the same elements, sorted by
-- weight.  LiquidHaskell has no specification for 'L.sortBy' and cannot
-- state one in terms of the comparison it is given.
{-@ assume sortByWeight :: Ord w => xs:[(w, k, v)] -> {v:SortedByWeight w k v | len v == len xs && Set.listElts v == Set.listElts xs} @-}
sortByWeight :: Ord w => [(w, k, v)] -> [(w, k, v)]
sortByWeight = L.sortBy (comparing triple_1)

-- | /O(N)/. Return the weights in order.
{-@ weights :: q:WeightedPSQ w k v -> {ws:[w] | len ws == len (wpsqList q)} @-}
weights :: WeightedPSQ w k v -> [w]
weights = L.map triple_1 . toList

-- | /O(N)/. Return the keys in order.
{-@ keys :: q:WeightedPSQ w k v -> {ks:[k] | len ks == len (wpsqList q)} @-}
keys :: WeightedPSQ w k v -> [k]
keys = L.map triple_2 . toList

-- | /O(N)/. Return the value associated with the first occurrence of the give
-- key, if it exists.
lookup :: Eq k => k -> WeightedPSQ w k v -> Maybe v
lookup k = fmap triple_3 . L.find ((k ==) . triple_2) . toList

-- | /O(N log N)/. Update the weights.
{-@ mapWeightsWithKey :: Ord w2 => (k -> w1 -> w2) -> q:WeightedPSQ w1 k v -> {r:WeightedPSQ w2 k v | len (wpsqList r) == len (wpsqList q)} @-}
mapWeightsWithKey :: Ord w2
                  => (k -> w1 -> w2)
                  -> WeightedPSQ w1 k v
                  -> WeightedPSQ w2 k v
mapWeightsWithKey f = fromList . L.map (\ (w, k, v) -> (f k w, k, v)) . toList

-- | /O(N)/. Update the values.
--
-- Assumed and not checked: the map keeps every weight in place, which
-- LiquidHaskell cannot see through 'L.map'.
{-@ ignore mapWithKey @-}
{-@ assume mapWithKey :: (k -> v1 -> v2) -> q:WeightedPSQ w k v1 -> {r:WeightedPSQ w k v2 | len (wpsqList r) == len (wpsqList q)} @-}
mapWithKey :: (k -> v1 -> v2) -> WeightedPSQ w k v1 -> WeightedPSQ w k v2
mapWithKey f = WeightedPSQ . L.map (\ (w, k, v) -> (w, k, f k v)) . toList

-- | /O(N)/. Traverse and update values in some applicative functor.
--
-- Assumed and not checked, like 'mapWithKey'.
{-@ ignore traverseWithKey @-}
{-@ assume traverseWithKey :: Applicative f => (k -> v -> f v') -> WeightedPSQ w k v -> f (WeightedPSQ w k v') @-}
traverseWithKey
  :: Applicative f
  => (k -> v -> f v')
  -> WeightedPSQ w k v
  -> f (WeightedPSQ w k v')
traverseWithKey f q = WeightedPSQ <$>
  traverse (\(w,k,v) -> (w,k,) <$> f k v) (toList q)

-- | /O((N + M) log (N + M))/. Combine two @WeightedPSQ@s, preserving all
-- elements. Elements from the first @WeightedPSQ@ come before elements in the
-- second when they have the same weight.
{-@ union :: Ord w => q:WeightedPSQ w k v -> q':WeightedPSQ w k v -> {r:WeightedPSQ w k v | len (wpsqList r) == len (wpsqList q) + len (wpsqList q')} @-}
union :: Ord w => WeightedPSQ w k v -> WeightedPSQ w k v -> WeightedPSQ w k v
union q q' = fromList (toList q ++ toList q')

-- | /O(N)/. Return the prefix of values ending with the first element that
-- satisfies p, or all elements if none satisfy p.
{-@ takeUntil :: (v -> Bool) -> q:WeightedPSQ w k v -> {r:WeightedPSQ w k v | len (wpsqList r) <= len (wpsqList q)} @-}
takeUntil :: (v -> Bool) -> WeightedPSQ w k v -> WeightedPSQ w k v
takeUntil p = WeightedPSQ . takeThrough (p . triple_3) . toList

-- | The prefix ending with the first element that satisfies the predicate,
-- or the whole list if none does.
--
-- Polymorphic in the element type so that LiquidHaskell can state, through
-- the abstract refinements q and r, that the prefix keeps whatever holds of
-- the elements and between them, such as being sorted by weight.
{-@ takeThrough :: forall <q :: a -> Bool, r :: a -> a -> Bool>.
      (a -> Bool) -> xs:[a<q>]<r> -> {ys:[a<q>]<r> | len ys <= len xs} @-}
takeThrough :: (a -> Bool) -> [a] -> [a]
takeThrough _ [] = []
takeThrough stop (y : ys) = y : if stop y then [] else takeThrough stop ys

{-@ measure triple_1 :: (x, y, z) -> x
      triple_1 (x, y, z) = x
  @-}
{-@ triple_1 :: t:(x, y, z) -> {v:x | v == triple_1 t} @-}
triple_1 :: (x, y, z) -> x
triple_1 (x, _, _) = x

{-@ measure triple_2 :: (x, y, z) -> y
      triple_2 (x, y, z) = y
  @-}
{-@ triple_2 :: t:(x, y, z) -> {v:y | v == triple_2 t} @-}
triple_2 :: (x, y, z) -> y
triple_2 (_, y, _) = y

{-@ measure triple_3 :: (x, y, z) -> z
      triple_3 (x, y, z) = z
  @-}
{-@ triple_3 :: t:(x, y, z) -> {v:z | v == triple_3 t} @-}
triple_3 :: (x, y, z) -> z
triple_3 (_, _, z) = z
