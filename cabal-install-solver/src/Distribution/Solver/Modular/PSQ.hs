module Distribution.Solver.Modular.PSQ
    ( PSQ(..)  -- Unit test needs constructor access
    , casePSQ
    , cons
    , length
    , lookup
    , filter
    , filterIfAny
    , filterIfAnyByKeys
    , filterKeys
    , firstOnly
    , fromList
    , isZeroOrOne
    , keys
    , map
    , mapKeys
    , mapWithKey
    , maximumBy
    , minimumBy
    , null
    , prefer
    , preferByKeys
    , sequence
    , snoc
    , sortBy
    , sortByKeys
    , toList
    , traverse
    , union
    ) where

-- Priority search queues.
--
-- I am not yet sure what exactly is needed. But we need a data structure with
-- key-based lookup that can be sorted. We're using a sequence right now with
-- (inefficiently implemented) lookup, because I think that queue-based
-- operations and sorting turn out to be more efficiency-critical in practice.

import Control.Arrow (first, second)

import qualified Data.Foldable as F
import Data.Function
import qualified Data.List as S
-- Imported for LiquidHaskell's listElts measure, which it only loads for
-- modules that import Data.Set.
import qualified Data.Set as Set ()
import Data.Ord (comparing)
import qualified Data.Traversable as T
import Prelude hiding (foldr, length, lookup, filter, null, map, sequence, traverse)

-- The @{-\@ ... \@-}@ comments are LiquidHaskell specifications, checked by
-- building the Cabal-liquid package, see @cabal.liquid.project@, and inert
-- otherwise.  Each operation is described by the length of the queue it
-- returns, reached through the field @psqList@ in the logic, and the sorts
-- and preferences by its entries too.  The functions that take a first or
-- least entry require a non-empty queue.  The operations read the list
-- through 'toList', whose specification is assumed, see the comment there.
{-@ newtype PSQ k v = PSQ { psqList :: [(k, v)] } @-}
newtype PSQ k v = PSQ [(k, v)]
  deriving (Eq, Show, Functor, F.Foldable, Traversable) -- Qualified Foldable to avoid issues with FTP

-- A queue with as many entries as another, with the same entries, and with
-- no more entries than another.
{-@ type SameLength k v Q = {r:PSQ k v | len (psqList r) == len (psqList Q)} @-}
{-@ type Permutation k v Q = {r:PSQ k v | len (psqList r) == len (psqList Q) && Set.listElts (psqList r) == Set.listElts (psqList Q)} @-}
{-@ type NotLonger k v Q = {r:PSQ k v | len (psqList r) <= len (psqList Q)} @-}

-- What liquid-base leaves unsaid about the list functions used here.
{-@ assume S.sortBy :: (a -> a -> Ordering) -> xs:[a] -> {v:[a] | len v == len xs && Set.listElts v == Set.listElts xs} @-}
{-@ assume S.partition :: (a -> Bool) -> xs:[a] -> (p::[a], {c:[a] | len p + len c == len xs}) @-}
{-@ assume S.minimumBy :: Foldable t => (a -> a -> Ordering) -> {xs:t a | len xs > 0} -> a @-}

-- Assumed: matching on the constructor of a newtype with a type parameter
-- does not tell LiquidHaskell that the list is the one inside the argument
-- (liquidhaskell issue 2766), so that fact is trusted here, once, and every
-- other operation reaches the list through 'toList'.
{-@ assume toList :: q:PSQ k a -> {xs:[(k, a)] | xs == psqList q} @-}
toList :: PSQ k a -> [(k, a)]
toList (PSQ xs) = xs

-- The list functions below are 'S.map' rather than 'fmap', whose length
-- LiquidHaskell does not know.
{-@ keys :: q:PSQ k v -> {ks:[k] | len ks == len (psqList q)} @-}
keys :: PSQ k v -> [k]
keys = S.map fst . toList

lookup :: Eq k => k -> PSQ k v -> Maybe v
lookup k = S.lookup k . toList

{-@ map :: (v1 -> v2) -> q:PSQ k v1 -> SameLength k v2 q @-}
map :: (v1 -> v2) -> PSQ k v1 -> PSQ k v2
map f = PSQ . S.map (second f) . toList

{-@ mapKeys :: (k1 -> k2) -> q:PSQ k1 v -> SameLength k2 v q @-}
mapKeys :: (k1 -> k2) -> PSQ k1 v -> PSQ k2 v
mapKeys f = PSQ . S.map (first f) . toList

{-@ mapWithKey :: (k -> a -> b) -> q:PSQ k a -> SameLength k b q @-}
mapWithKey :: (k -> a -> b) -> PSQ k a -> PSQ k b
mapWithKey f = PSQ . S.map (\ (k, v) -> (k, f k v)) . toList

{-@ fromList :: xs:[(k, a)] -> {q:PSQ k a | psqList q == xs} @-}
fromList :: [(k, a)] -> PSQ k a
fromList = PSQ

{-@ cons :: k -> a -> q:PSQ k a -> {r:PSQ k a | len (psqList r) == len (psqList q) + 1} @-}
cons :: k -> a -> PSQ k a -> PSQ k a
cons k x q = PSQ ((k, x) : toList q)

{-@ snoc :: q:PSQ k a -> k -> a -> {r:PSQ k a | len (psqList r) == len (psqList q) + 1} @-}
snoc :: PSQ k a -> k -> a -> PSQ k a
snoc q k x = PSQ (toList q ++ [(k, x)])

{-@ casePSQ :: q:PSQ k a -> r -> (k -> a -> {rest:PSQ k a | len (psqList rest) == len (psqList q) - 1} -> r) -> r @-}
casePSQ :: PSQ k a -> r -> (k -> a -> PSQ k a -> r) -> r
casePSQ q n c =
  case toList q of
    []          -> n
    (k, v) : ys -> c k v (PSQ ys)

{-@ sortBy :: (a -> a -> Ordering) -> q:PSQ k a -> Permutation k a q @-}
sortBy :: (a -> a -> Ordering) -> PSQ k a -> PSQ k a
sortBy cmp = PSQ . S.sortBy (cmp `on` snd) . toList

{-@ sortByKeys :: (k -> k -> Ordering) -> q:PSQ k a -> Permutation k a q @-}
sortByKeys :: (k -> k -> Ordering) -> PSQ k a -> PSQ k a
sortByKeys cmp = PSQ . S.sortBy (cmp `on` fst) . toList

{-@ maximumBy :: (k -> Int) -> {q:PSQ k a | len (psqList q) > 0} -> (k, a) @-}
maximumBy :: (k -> Int) -> PSQ k a -> (k, a)
maximumBy sel =
  S.minimumBy (flip (comparing (sel . fst))) . toList

{-@ minimumBy :: (a -> Int) -> {q:PSQ k a | len (psqList q) > 0} -> {r:PSQ k a | len (psqList r) == 1} @-}
minimumBy :: (a -> Int) -> PSQ k a -> PSQ k a
minimumBy sel q =
  PSQ [snd (S.minimumBy (comparing fst) (S.map (\ x -> (sel (snd x), x)) (toList q)))]

-- | Sort the list so that values satisfying the predicate are first.
{-@ prefer :: (a -> Bool) -> q:PSQ k a -> Permutation k a q @-}
prefer :: (a -> Bool) -> PSQ k a -> PSQ k a
prefer p = sortBy $ flip (comparing p)

-- | Sort the list so that keys satisfying the predicate are first.
{-@ preferByKeys :: (k -> Bool) -> q:PSQ k a -> Permutation k a q @-}
preferByKeys :: (k -> Bool) -> PSQ k a -> PSQ k a
preferByKeys p = sortByKeys $ flip (comparing p)

-- | Will partition the list according to the predicate. If
-- there is any element that satisfies the predicate, then only
-- the elements satisfying the predicate are returned.
-- Otherwise, the rest is returned.
--
{-@ filterIfAny :: (a -> Bool) -> q:PSQ k a -> {r:NotLonger k a q | len (psqList q) > 0 => len (psqList r) > 0} @-}
filterIfAny :: (a -> Bool) -> PSQ k a -> PSQ k a
filterIfAny p q =
  let
    (pro, con) = S.partition (p . snd) (toList q)
  in
    if S.null pro then PSQ con else PSQ pro

-- | Variant of 'filterIfAny' that takes a predicate on the keys
-- rather than on the values.
--
{-@ filterIfAnyByKeys :: (k -> Bool) -> q:PSQ k a -> {r:NotLonger k a q | len (psqList q) > 0 => len (psqList r) > 0} @-}
filterIfAnyByKeys :: (k -> Bool) -> PSQ k a -> PSQ k a
filterIfAnyByKeys p q =
  let
    (pro, con) = S.partition (p . fst) (toList q)
  in
    if S.null pro then PSQ con else PSQ pro

{-@ filterKeys :: (k -> Bool) -> q:PSQ k a -> NotLonger k a q @-}
filterKeys :: (k -> Bool) -> PSQ k a -> PSQ k a
filterKeys p = PSQ . S.filter (p . fst) . toList

{-@ filter :: (a -> Bool) -> q:PSQ k a -> NotLonger k a q @-}
filter :: (a -> Bool) -> PSQ k a -> PSQ k a
filter p = PSQ . S.filter (p . snd) . toList

{-@ length :: q:PSQ k a -> {n:Int | n == len (psqList q)} @-}
length :: PSQ k a -> Int
length = S.length . toList

{-@ null :: q:PSQ k a -> {b:Bool | b <=> len (psqList q) == 0} @-}
null :: PSQ k a -> Bool
null = S.null . toList

{-@ isZeroOrOne :: q:PSQ k a -> {b:Bool | b <=> len (psqList q) <= 1} @-}
isZeroOrOne :: PSQ k a -> Bool
isZeroOrOne q = case toList q of
  [] -> True
  [_] -> True
  _ -> False

{-@ firstOnly :: q:PSQ k a -> {r:NotLonger k a q | len (psqList r) <= 1 && (len (psqList q) > 0 => len (psqList r) == 1)} @-}
firstOnly :: PSQ k a -> PSQ k a
firstOnly q = case toList q of
  [] -> PSQ []
  x : _ -> PSQ [x]

-- | 'T.traverse' over the values of a queue.  Assumed to keep the length,
-- which LiquidHaskell cannot follow through the derived instance.
{-@ assume traverse :: Applicative f => (a -> f b) -> q:PSQ k a -> f (SameLength k b q) @-}
traverse :: Applicative f => (a -> f b) -> PSQ k a -> f (PSQ k b)
traverse = T.traverse

-- | 'T.sequence' over the values of a queue, through 'traverse' so that
-- its specification follows from the one assumed there.
{- HLINT ignore sequence "Use sequenceA" -}
{-@ sequence :: Applicative f => q:PSQ k (f a) -> f (SameLength k a q) @-}
sequence :: Applicative f => PSQ k (f a) -> f (PSQ k a)
sequence = traverse id

{-@ union :: q:PSQ k a -> q':PSQ k a -> {r:PSQ k a | len (psqList r) == len (psqList q) + len (psqList q')} @-}
union :: PSQ k a -> PSQ k a -> PSQ k a
union q q' = PSQ (toList q ++ toList q')
