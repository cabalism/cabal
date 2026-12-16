-- | This module implements a view of a 'VersionRange' as a finite
-- list of separated version intervals.
--
-- In conversion from and to 'VersionRange' it makes some effort to
-- preserve the caret operator @^>=x.y@.  This constraint a priori
-- specifies the same interval as @==x.y.*@, but indicates that newer
-- versions could be acceptable (@allow-newer: ^@).
module Distribution.Types.VersionInterval
  ( -- * Version intervals
    VersionIntervals
  , unVersionIntervals
  , mkVersionIntervals

    -- * Conversions
  , toVersionIntervals
  , fromVersionIntervals

    -- ** Normalisation
  , normaliseVersionRange2

    -- * Relaxation
  , relaxLastInterval
  , relaxHeadInterval

    -- * Version intervals view
  , asVersionIntervals
  , VersionInterval (..)
  , LowerBound (..)
  , UpperBound (..)
  , Bound (..)

    -- * Invariants
  , invariantVersionIntervals

    -- * Stages of the conversion
    -- $stages
  , stage1
  , stage2
  , stage3
  , stage3go
  , stage2and3
  , intersections
  , intersectionsWith
  , intersectInterval
  , intersectLower
  , intersectUpper
  , intersectBound
  , keepNonEmpty
  , unionUpper
  , unionBound
  , doesNotTouch
  , nonEmptyVI
  , isVersion0
  , zeroLowerBound
  , unionOfIntervals
  , intervalToVersionRange
  , lowerBoundRange
  , upperBoundRange
  , withLowerBound
  , relaxLast
  , relaxHead
  ) where

import Control.Exception (assert)
import Distribution.Compat.Prelude
import Prelude ()

import Distribution.Types.Version
import Distribution.Types.VersionRange.Internal

import qualified Data.Set as Set ()

{-@ LIQUID "--reflection" @-}

-- The library's append and sort are functions of the logic without
-- definitions there.  What the proofs need of them is assumed, in 'stage2'
-- and in the Theorems module of Cabal-liquid.
{-@ opaque-reflect ++ @-}
{-@ opaque-reflect sortBy @-}

-- The smart constructors of ranges are reflected from their unfoldings,
-- which cabal.liquid.project asks GHC to expose.
{-@ reflect thisVersion @-}
{-@ reflect laterVersion @-}
{-@ reflect orLaterVersion @-}
{-@ reflect earlierVersion @-}
{-@ reflect orEarlierVersion @-}
{-@ reflect unionVersionRanges @-}
{-@ reflect intersectVersionRanges @-}

-- To test this module, and to run version range normalisation benchmarks:
--
-- cabal run Cabal-tests:unit-tests -- -p Distribution.Version
-- cabal run cabal-benchmarks -- -o bench.html normaliseVersionRange
--
-- The @{-\@ ... \@-}@ comments are LiquidHaskell specifications.  They are
-- checked by building the Cabal-liquid package, see @cabal.liquid.project@,
-- and are inert otherwise.  They prove, for the list of intervals built by
-- 'stage2and3', the two clauses of 'invariantVersionIntervals' that do not
-- depend on the versions being valid: each interval is non-empty and
-- consecutive intervals do not touch.  The stages are also reflected into
-- LiquidHaskell's logic, which is why they are written by plain recursion,
-- so that the Theorems module of Cabal-liquid can prove that the intervals
-- of a range admit the same versions as the range.

-- $stages
-- The pieces of 'toVersionIntervals' and 'fromVersionIntervals', exported
-- for the proofs in the Cabal-liquid package.  They are not meant for other
-- use.

-------------------------------------------------------------------------------
-- Data
-------------------------------------------------------------------------------

-- | A complementary representation of a 'VersionRange'. Instead of a boolean
-- version predicate it uses an increasing sequence of non-overlapping,
-- non-empty intervals.
--
-- The key point is that this representation gives a canonical representation
-- for the semantics of 'VersionRange's. This makes it easier to check things
-- like whether a version range is empty, covers all versions, or requires a
-- certain minimum or maximum version. It also makes it easy to check equality
-- or containment. It also makes it easier to identify \'simple\' version
-- predicates for translation into foreign packaging systems that do not
-- support complex version range expressions.
{-@ data VersionIntervals = VersionIntervals { viList :: [VersionInterval] } @-}
newtype VersionIntervals = VersionIntervals [VersionInterval]
  deriving (Eq, Show)

-- | Inspect the list of version intervals.
-- Matching on the constructor does not relate the pattern variable to the
-- argument's list (liquidhaskell issue 2766), so this one accessor is
-- assumed and the specifications of the others go through it.  It is a
-- function of the logic too, so that functions calling it can be reflected.
{-@ opaque-reflect unVersionIntervals @-}
{-@ assume unVersionIntervals :: is:VersionIntervals -> {v:[VersionInterval] | v == viList is} @-}
unVersionIntervals :: VersionIntervals -> [VersionInterval]
unVersionIntervals (VersionIntervals is) = is

-- | Directly construct a 'VersionIntervals' from a list of intervals.
mkVersionIntervals :: [VersionInterval] -> Maybe VersionIntervals
mkVersionIntervals intervals
  | invariantVersionIntervals (VersionIntervals intervals) = Just . VersionIntervals $ intervals
  | otherwise = Nothing

data VersionInterval = VersionInterval !LowerBound !UpperBound deriving (Eq, Show)
data LowerBound = LowerBound !Version !Bound deriving (Eq, Show)
data UpperBound = NoUpperBound | UpperBound !Version !Bound deriving (Eq, Show)
data Bound = ExclusiveBound | InclusiveBound deriving (Eq, Show)

{-@ data VersionInterval = VersionInterval { viLower :: LowerBound, viUpper :: UpperBound } @-}
{-@ data LowerBound = LowerBound { lbVersion :: Version, lbBound :: Bound } @-}
{-@ data UpperBound = NoUpperBound | UpperBound { ubVersion :: Version, ubBound :: Bound } @-}

{-@ measure isBounded :: UpperBound -> Bool
      isBounded NoUpperBound = False
      isBounded (UpperBound v b) = True
  @-}

-- The lower bound @L@ is at or before the upper bound @U@: the interval
-- @[L, U]@ is non-empty, see 'nonEmptyVI'.
{-@ predicate NonEmptyBounds L U =
      not (isBounded U)
        || lbVersion L < ubVersion U
        || (lbVersion L == ubVersion U
              && lbBound L == InclusiveBound
              && ubBound U == InclusiveBound)
  @-}
{-@ predicate NonEmptyVI I = NonEmptyBounds (viLower I) (viUpper I) @-}

-- The upper bound @U@ is strictly before the lower bound @L@, see
-- 'doesNotTouch'.
{-@ predicate DoesNotTouch U L =
      isBounded U
        && (ubVersion U < lbVersion L
              || (ubVersion U == lbVersion L
                    && ubBound U == ExclusiveBound
                    && lbBound L == ExclusiveBound))
  @-}
{-@ predicate Separated X Y = DoesNotTouch (viUpper X) (viLower Y) @-}

-- The lower bound @A@ is at or after the lower bound @B@.
{-@ predicate LowerGE A B =
      lbVersion B < lbVersion A
        || (lbVersion B == lbVersion A
              && (lbBound A == lbBound B || lbBound B == InclusiveBound))
  @-}

-- The upper bound @V@ is at or after the upper bound @U@.
{-@ predicate UpperGE V U =
      not (isBounded V)
        || (isBounded U
              && (ubVersion U < ubVersion V
                    || (ubVersion U == ubVersion V
                          && (ubBound U == ubBound V || ubBound V == InclusiveBound))))
  @-}

{-@ type NonEmptyInterval = {i:VersionInterval | NonEmptyVI i} @-}

-- Non-empty intervals where no interval touches any interval before it.
{-@ type SeparatedIntervals = [NonEmptyInterval]<{\x y -> Separated x y}> @-}

-- Non-empty intervals whose lower bounds do not decrease.
{-@ type SortedIntervals = [NonEmptyInterval]<{\x y -> LowerGE (viLower y) (viLower x)}> @-}

{-@ reflect zeroLowerBound @-}
{-@ zeroLowerBound :: {l:LowerBound | lbVersion l == 0 && lbBound l == InclusiveBound} @-}
zeroLowerBound :: LowerBound
zeroLowerBound = LowerBound version0 InclusiveBound

{-@ reflect isVersion0 @-}
{-@ isVersion0 :: v:Version -> {b:Bool | b <=> v == 0} @-}
isVersion0 :: Version -> Bool
isVersion0 v = v == version0

-------------------------------------------------------------------------------
-- Stage1
-------------------------------------------------------------------------------

-- Every interval built from a leaf is non-empty because the versions in a
-- 'VersionRange' are valid, an assumption recorded in Cabal-liquid.
{-@ reflect stage1 @-}
{-@ stage1 :: VersionRange -> [NonEmptyInterval] @-}
stage1 :: VersionRange -> [VersionInterval]
-- version range leaves transform into singleton intervals
stage1 (ThisVersion v) = [VersionInterval (LowerBound v InclusiveBound) (UpperBound v InclusiveBound)]
stage1 (LaterVersion v) = [VersionInterval (LowerBound v ExclusiveBound) NoUpperBound]
stage1 (OrLaterVersion v) = [VersionInterval (LowerBound v InclusiveBound) NoUpperBound]
stage1 (EarlierVersion v)
  | isVersion0 v = []
  | otherwise = [VersionInterval zeroLowerBound (UpperBound v ExclusiveBound)]
stage1 (OrEarlierVersion v) = [VersionInterval zeroLowerBound (UpperBound v InclusiveBound)]
-- \^>= version-range's upper bound should be MajorBound
stage1 (MajorBoundVersion v) = [VersionInterval (LowerBound v InclusiveBound) (UpperBound (majorUpperBound v) ExclusiveBound)]
-- union: just merge the version intervals
stage1 (UnionVersionRanges a b) = stage1 a ++ stage1 b
-- intersection: pairwise intersect. Strip empty intervals. Sort to restore the invariant.
stage1 (IntersectVersionRanges a b) = keepNonEmpty (intersections (stage2and3 (stage1 a)) (stage2and3 (stage1 b)))

-- | The non-empty intervals of a list.
{-@ reflect keepNonEmpty @-}
{-@ keepNonEmpty :: [VersionInterval] -> [NonEmptyInterval] @-}
keepNonEmpty :: [VersionInterval] -> [VersionInterval]
keepNonEmpty [] = []
keepNonEmpty (i : is)
  | nonEmptyVI i = i : keepNonEmpty is
  | otherwise = keepNonEmpty is

-------------------------------------------------------------------------------
-- Stage2
-------------------------------------------------------------------------------

-- The sort is a function of the logic without a definition there, and so is
-- this stage.  What is assumed of it is what sorting does: the result is a
-- permutation of the argument in which the lower bounds do not decrease.
{-@ opaque-reflect stage2 @-}
{-@ assume stage2 :: xs:[NonEmptyInterval] -> {v:SortedIntervals | len v == len xs && Set.listElts v == Set.listElts xs} @-}
stage2 :: [VersionInterval] -> [VersionInterval]
stage2 = sortBy lowerboundCmp

lowerboundCmp :: VersionInterval -> VersionInterval -> Ordering
lowerboundCmp (VersionInterval (LowerBound v vb) _) (VersionInterval (LowerBound u ub) _) =
  compare v u <> compareBound vb ub
  where
    compareBound :: Bound -> Bound -> Ordering
    compareBound InclusiveBound InclusiveBound = EQ
    compareBound InclusiveBound ExclusiveBound = LT
    compareBound ExclusiveBound InclusiveBound = GT
    compareBound ExclusiveBound ExclusiveBound = EQ

-------------------------------------------------------------------------------
-- Postprocess
-------------------------------------------------------------------------------

-- Post-processing takes a list of ordered version intervals,
-- but possibly overlapping, and creates 'VersionIntervals'.
{-@ reflect postprocess @-}
{-@ postprocess :: xs:[NonEmptyInterval] -> {is:VersionIntervals | viList is == stage2and3 xs} @-}
postprocess :: [VersionInterval] -> VersionIntervals
postprocess xs = checkInvariant (VersionIntervals (stage2and3 xs))

{-@ reflect stage2and3 @-}
{-@ stage2and3 :: [NonEmptyInterval] -> SeparatedIntervals @-}
stage2and3 :: [VersionInterval] -> [VersionInterval]
stage2and3 xs = stage3 (stage2 xs)

{-@ reflect stage3 @-}
{-@ stage3 :: SortedIntervals -> SeparatedIntervals @-}
stage3 :: [VersionInterval] -> [VersionInterval]
stage3 [] = []
stage3 (VersionInterval lb ub : rest) = stage3go lb ub rest

-- The intervals emitted all start at or after @lb@, which is what makes the
-- interval emitted before them separated from each of them.
{-@ reflect stage3go @-}
{-@ stage3go
      :: lb:LowerBound
      -> ub:{UpperBound | NonEmptyBounds lb ub}
      -> xs:[{i:NonEmptyInterval | LowerGE (viLower i) lb}]<{\x y -> LowerGE (viLower y) (viLower x)}>
      -> {v:[{i:NonEmptyInterval | LowerGE (viLower i) lb}]<{\x y -> Separated x y}> | len v > 0}
      / [len xs]
  @-}
stage3go :: LowerBound -> UpperBound -> [VersionInterval] -> [VersionInterval]
stage3go !lb NoUpperBound _ = [VersionInterval lb NoUpperBound]
stage3go !lb !ub [] = [VersionInterval lb ub]
stage3go !lb !ub (VersionInterval lb' ub' : rest')
  | doesNotTouch ub lb' = VersionInterval lb ub : stage3go lb' ub' rest'
  | otherwise = stage3go lb (unionUpper ub ub') rest'

-------------------------------------------------------------------------------
-- Intersections
-------------------------------------------------------------------------------

-- | The intersections of each interval of the first list with each interval
-- of the second, in that order.
{-@ reflect intersections @-}
intersections :: [VersionInterval] -> [VersionInterval] -> [VersionInterval]
intersections [] _ = []
intersections (x : xs) ys = intersectionsWith x ys ++ intersections xs ys

-- | The intersections of an interval with each interval of a list.
{-@ reflect intersectionsWith @-}
intersectionsWith :: VersionInterval -> [VersionInterval] -> [VersionInterval]
intersectionsWith _ [] = []
intersectionsWith x (y : ys) = intersectInterval x y : intersectionsWith x ys

-- | The intersection of two intervals, which may be empty.
{-@ reflect intersectInterval @-}
intersectInterval :: VersionInterval -> VersionInterval -> VersionInterval
intersectInterval (VersionInterval lv uv) (VersionInterval lu uu) =
  VersionInterval (intersectLower lv lu) (intersectUpper uv uu)

-- The bounds are combined by comparisons rather than 'compare' so that
-- LiquidHaskell can reflect these functions.
{-@ reflect intersectLower @-}
intersectLower :: LowerBound -> LowerBound -> LowerBound
intersectLower (LowerBound v vb) (LowerBound u ub)
  | v == u = LowerBound v (intersectBound vb ub)
  | v < u = LowerBound u ub
  | otherwise = LowerBound v vb

{-@ reflect intersectUpper @-}
intersectUpper :: UpperBound -> UpperBound -> UpperBound
intersectUpper NoUpperBound b = b
intersectUpper b NoUpperBound = b
intersectUpper (UpperBound v vb) (UpperBound u ub)
  | v == u = UpperBound v (intersectBound vb ub)
  | v < u = UpperBound v vb
  | otherwise = UpperBound u ub

{-@ reflect intersectBound @-}
intersectBound :: Bound -> Bound -> Bound
intersectBound InclusiveBound InclusiveBound = InclusiveBound
intersectBound _ _ = ExclusiveBound

-------------------------------------------------------------------------------
-- Unions
-------------------------------------------------------------------------------

{-@ unionUpper :: a:UpperBound -> b:UpperBound -> {v:UpperBound | UpperGE v a && UpperGE v b} @-}
{-@ reflect unionUpper @-}
unionUpper :: UpperBound -> UpperBound -> UpperBound
unionUpper NoUpperBound _ = NoUpperBound
unionUpper _ NoUpperBound = NoUpperBound
unionUpper (UpperBound v vb) (UpperBound u ub)
  | v == u = UpperBound v (unionBound vb ub)
  | v < u = UpperBound u ub
  | otherwise = UpperBound v vb

{-@ unionBound :: a:Bound -> b:Bound -> {v:Bound | v == InclusiveBound || (v == a && v == b)} @-}
{-@ reflect unionBound @-}
unionBound :: Bound -> Bound -> Bound
unionBound ExclusiveBound ExclusiveBound = ExclusiveBound
unionBound _ _ = InclusiveBound

-------------------------------------------------------------------------------
-- VersionRange
-------------------------------------------------------------------------------

-- | View a 'VersionRange' as a union of intervals.
--
-- This provides a canonical view of the semantics of a 'VersionRange' as
-- opposed to the syntax of the expression used to define it. For the syntactic
-- view use 'foldVersionRange'.
--
-- Each interval is non-empty. The sequence is in increasing order and no
-- intervals overlap or touch. Therefore only the first and last can be
-- unbounded. The sequence can be empty if the range is empty
-- (e.g. a range expression like @\< 1 && > 2@).
--
-- Other checks are trivial to implement using this view. For example:
--
-- > isNoVersion vr | [] <- asVersionIntervals vr = True
-- >                | otherwise                   = False
--
-- > isSpecificVersion vr
-- >    | [(LowerBound v  InclusiveBound
-- >       ,UpperBound v' InclusiveBound)] <- asVersionIntervals vr
-- >    , v == v'   = Just v
-- >    | otherwise = Nothing
{-@ reflect asVersionIntervals @-}
{-@ asVersionIntervals :: r:VersionRange -> {is:[VersionInterval] | is == stage2and3 (stage1 r)} @-}
asVersionIntervals :: VersionRange -> [VersionInterval]
asVersionIntervals r = unVersionIntervals (toVersionIntervals r)

-------------------------------------------------------------------------------
-- Helpers
-------------------------------------------------------------------------------

-- | Check an upper bound does not intersect, or even touch a lower bound:
--
-- @
--   ---|      or  ---)     but not  ---]     or  ---)     or  ---]
--       |---         (---              (---         [---         [---
-- @
{-@ doesNotTouch :: u:UpperBound -> l:LowerBound -> {v:Bool | v <=> DoesNotTouch u l} @-}
{-@ reflect doesNotTouch @-}
doesNotTouch :: UpperBound -> LowerBound -> Bool
doesNotTouch NoUpperBound _ = False
doesNotTouch (UpperBound u ub) (LowerBound l lb) =
  (u < l) || (u == l && ub == ExclusiveBound && lb == ExclusiveBound)

-------------------------------------------------------------------------------
-- Invariants
-------------------------------------------------------------------------------

-- | 'VersionIntervals' invariant:
--
-- * all intervals are valid (lower bound is less then upper bound, i.e. non-empty)
-- * intervals doesn't touch each other (distinct)
invariantVersionIntervals :: VersionIntervals -> Bool
invariantVersionIntervals (VersionIntervals intervals) =
  all validInterval intervals
    && all doesNotTouch' adjacentIntervals
  where
    doesNotTouch' :: (VersionInterval, VersionInterval) -> Bool
    doesNotTouch' (VersionInterval _ u, VersionInterval l' _) = doesNotTouch u l'

    adjacentIntervals :: [(VersionInterval, VersionInterval)]
    adjacentIntervals = case intervals of
      [] -> []
      (_ : tl) -> zip intervals tl

-- LiquidHaskell's specification of 'assert' asks for a proof of its
-- condition.  The invariant is proven on the list of intervals instead, see
-- 'stage2and3', so this runtime check is left out of verification.
-- The check is a function of the logic without a definition there, so that
-- the conversions that call it can be reflected.
{-@ ignore checkInvariant @-}
{-@ opaque-reflect checkInvariant @-}
{-@ assume checkInvariant :: is:VersionIntervals -> {v:VersionIntervals | v == is} @-}
checkInvariant :: VersionIntervals -> VersionIntervals
checkInvariant is = assert (invariantVersionIntervals is) is
{-# INLINE checkInvariant #-}

validInterval :: VersionInterval -> Bool
validInterval i@(VersionInterval l u) = validLower l && validUpper u && nonEmptyVI i
  where
    validLower (LowerBound v _) = validVersion v
    validUpper NoUpperBound = True
    validUpper (UpperBound v _) = validVersion v

-- Check an interval is non-empty
--
{-@ nonEmptyVI :: i:VersionInterval -> {v:Bool | v <=> NonEmptyVI i} @-}
{-@ reflect nonEmptyVI @-}
nonEmptyVI :: VersionInterval -> Bool
nonEmptyVI (VersionInterval _ NoUpperBound) = True
nonEmptyVI (VersionInterval (LowerBound l lb) (UpperBound u ub)) =
  (l < u) || (l == u && lb == InclusiveBound && ub == InclusiveBound)

-------------------------------------------------------------------------------
-- Conversions
-------------------------------------------------------------------------------

-- | Convert a 'VersionRange' to a sequence of version intervals.
{-@ reflect toVersionIntervals @-}
{-@ toVersionIntervals :: r:VersionRange -> {is:VersionIntervals | viList is == stage2and3 (stage1 r)} @-}
toVersionIntervals :: VersionRange -> VersionIntervals
toVersionIntervals r = postprocess (stage1 r)

-- | Convert a 'VersionIntervals' value back into a 'VersionRange' expression
-- representing the version intervals.
{-@ reflect fromVersionIntervals @-}
fromVersionIntervals :: VersionIntervals -> VersionRange
fromVersionIntervals (VersionIntervals []) = noVersion
fromVersionIntervals (VersionIntervals (x : xs)) = unionOfIntervals x xs

-- | The union of the ranges of the intervals, nested to the right.
{-@ reflect unionOfIntervals @-}
unionOfIntervals :: VersionInterval -> [VersionInterval] -> VersionRange
unionOfIntervals x [] = intervalToVersionRange x
unionOfIntervals x (y : ys) = unionVersionRanges (intervalToVersionRange x) (unionOfIntervals y ys)

{-@ reflect intervalToVersionRange @-}
intervalToVersionRange :: VersionInterval -> VersionRange
intervalToVersionRange (VersionInterval (LowerBound v vb) upper') = case upper' of
  NoUpperBound ->
    lowerBoundRange v vb
  UpperBound u ub
    | vb == InclusiveBound
    , ub == InclusiveBound
    , v == u ->
        thisVersion v
  UpperBound u ub -> withLowerBound v vb (upperBoundRange u ub)

-- | The range of a lower bound alone.
{-@ reflect lowerBoundRange @-}
lowerBoundRange :: Version -> Bound -> VersionRange
lowerBoundRange v InclusiveBound = orLaterVersion v
lowerBoundRange v ExclusiveBound = laterVersion v

-- | The range of an upper bound alone.
{-@ reflect upperBoundRange @-}
upperBoundRange :: Version -> Bound -> VersionRange
upperBoundRange u InclusiveBound = orEarlierVersion u
upperBoundRange u ExclusiveBound = earlierVersion u

-- | The range with the lower bound added, unless the bound admits every
-- version.
{-@ reflect withLowerBound @-}
withLowerBound :: Version -> Bound -> VersionRange -> VersionRange
withLowerBound v vb vr
  | isVersion0 v, vb == InclusiveBound = vr
  | otherwise = intersectVersionRanges (lowerBoundRange v vb) vr

-------------------------------------------------------------------------------
-- Normalisation
-------------------------------------------------------------------------------

-- | Since @Cabal-3.6@ this function.. TODO
{-@ reflect normaliseVersionRange2 @-}
normaliseVersionRange2 :: VersionRange -> VersionRange
normaliseVersionRange2 r = fromVersionIntervals (toVersionIntervals r)

-------------------------------------------------------------------------------
-- Relaxation
-------------------------------------------------------------------------------

{-@ reflect relaxLastInterval @-}
relaxLastInterval :: VersionIntervals -> VersionIntervals
relaxLastInterval (VersionIntervals xs) = VersionIntervals (relaxLast xs)

-- | The intervals with the upper bound of the last one removed.
{-@ reflect relaxLast @-}
relaxLast :: [VersionInterval] -> [VersionInterval]
relaxLast [] = []
relaxLast [VersionInterval l _] = [VersionInterval l NoUpperBound]
relaxLast (i : is) = i : relaxLast is

{-@ reflect relaxHeadInterval @-}
relaxHeadInterval :: VersionIntervals -> VersionIntervals
relaxHeadInterval (VersionIntervals xs) = VersionIntervals (relaxHead xs)

-- | The intervals with the lower bound of the first one removed.
{-@ reflect relaxHead @-}
relaxHead :: [VersionInterval] -> [VersionInterval]
relaxHead [] = []
relaxHead (VersionInterval _ u : is) = VersionInterval zeroLowerBound u : is
