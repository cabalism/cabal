-- The imports are for the specifications; GHC sees no use of them.
{-# OPTIONS_GHC -Wno-unused-imports #-}

{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple" @-}
-- The stages branch on comparisons of versions and bounds.  The proofs
-- decide most of them by case analysis, since the unfolding stops at an
-- undecided one; this option lets it record the undecided branch too.
{-@ LIQUID "--ple-with-undecided-guards" @-}

-- | Facts about the meaning of version ranges, proved by LiquidHaskell
-- from the reflected 'withinRange' and the reflected stages of
-- 'Distribution.Types.VersionInterval.toVersionIntervals'.  Each function
-- is a theorem: its specification is the statement and its body the proof,
-- and the @()@ it returns carries nothing at runtime.
module Distribution.Types.VersionRange.Theorems
  ( -- * The meaning of a version range
    withinOrLater
  , withinMajorBound
  , notWithinLater
  , withinUnion
  , withinIntersect
  , normaliseRangePreserves

    -- * The meaning of its intervals
  , withinInterval
  , withinIntervals
  , intervalsWithin

    -- * The meaning of the range of intervals
  , withinFromIntervals
  , normalisePreserves

    -- * The queries and simplifications
  , simplifyPreserves
  , anyVersionSound
  , noVersionSound
  , specificVersionSound
  , relaxLastEnlarges
  , relaxHeadEnlarges
  , removeUpperBoundEnlarges
  , removeLowerBoundEnlarges
  ) where

import Distribution.Types.Version (Version, version0)
import Distribution.Version (isNoVersion, isSpecificVersion, removeLowerBound, removeUpperBound, simplifyVersionRange)
import Distribution.Types.VersionInterval
import Distribution.Types.VersionRange (isAnyVersion, normaliseUnion, normaliseVersionRange, withinRange)
import Distribution.Types.VersionRange.Internal (VersionRange (..), majorUpperBound, noVersion)

import qualified Data.Set as Set ()

{-@ infixr 5 ++ @-}

-- | A version is in its own @>=@ range.
{-@ withinOrLater :: v:Version -> {u:() | withinRange v (OrLaterVersion v)} @-}
withinOrLater :: Version -> ()
withinOrLater _ = ()

-- | A version is in its own @^>=@ range.  The proof names the major upper
-- bound, whose assumed specification says it is above the version.
{-@ withinMajorBound :: v:Version -> {u:() | withinRange v (MajorBoundVersion v)} @-}
withinMajorBound :: Version -> ()
withinMajorBound v = let _above = majorUpperBound v in ()

-- | A version is not in its own @>@ range.
{-@ notWithinLater :: v:Version -> {u:() | not (withinRange v (LaterVersion v))} @-}
notWithinLater :: Version -> ()
notWithinLater _ = ()

-- | A union means either.
{-@ withinUnion :: v:Version -> a:VersionRange -> b:VersionRange
      -> {u:() | withinRange v (UnionVersionRanges a b) <=> (withinRange v a || withinRange v b)} @-}
withinUnion :: Version -> VersionRange -> VersionRange -> ()
withinUnion _ _ _ = ()

-- | An intersection means both.
{-@ withinIntersect :: v:Version -> a:VersionRange -> b:VersionRange
      -> {u:() | withinRange v (IntersectVersionRanges a b) <=> (withinRange v a && withinRange v b)} @-}
withinIntersect :: Version -> VersionRange -> VersionRange -> ()
withinIntersect _ _ _ = ()

-- | Normalising the syntax of a range preserves its meaning.
{-@ normaliseRangePreserves :: v:Version -> r:VersionRange
      -> {u:() | withinRange v (normaliseVersionRange r) <=> withinRange v r} @-}
normaliseRangePreserves :: Version -> VersionRange -> ()
normaliseRangePreserves v (UnionVersionRanges a b) =
  normaliseRangePreserves v a &&& normaliseRangePreserves v b
    &&& withinNormaliseUnion v (normaliseVersionRange a) (normaliseVersionRange b)
normaliseRangePreserves v (IntersectVersionRanges a b) =
  normaliseRangePreserves v a &&& normaliseRangePreserves v b
normaliseRangePreserves _ _ = ()

-- The proof mirrors the case analysis of the function, since a guard inside
-- an alternative is unfolded only once it is decided.
{-@ withinNormaliseUnion :: v:Version -> a:VersionRange -> b:VersionRange
      -> {u:() | withinRange v (normaliseUnion a b) <=> (withinRange v a || withinRange v b)} @-}
withinNormaliseUnion :: Version -> VersionRange -> VersionRange -> ()
withinNormaliseUnion _ (ThisVersion x) (LaterVersion y) | x == y = ()
withinNormaliseUnion _ (LaterVersion x) (ThisVersion y) | x == y = ()
withinNormaliseUnion _ (ThisVersion x) (EarlierVersion y) | x == y = ()
withinNormaliseUnion _ (EarlierVersion x) (ThisVersion y) | x == y = ()
withinNormaliseUnion _ _ _ = ()

-------------------------------------------------------------------------------
-- The meaning of intervals
-------------------------------------------------------------------------------

{-@ reflect aboveLower @-}
aboveLower :: Version -> LowerBound -> Bool
aboveLower v (LowerBound l b) = l < v || (l == v && b == InclusiveBound)

{-@ reflect belowUpper @-}
belowUpper :: Version -> UpperBound -> Bool
belowUpper _ NoUpperBound = True
belowUpper v (UpperBound u b) = v < u || (v == u && b == InclusiveBound)

-- | Does the version fall within the interval?
{-@ reflect withinInterval @-}
withinInterval :: Version -> VersionInterval -> Bool
withinInterval v (VersionInterval l u) = aboveLower v l && belowUpper v u

-- | Does the version fall within one of the intervals?
{-@ reflect withinIntervals @-}
withinIntervals :: Version -> [VersionInterval] -> Bool
withinIntervals _ [] = False
withinIntervals v (i : is) = withinInterval v i || withinIntervals v is

-- | The intervals of a range admit exactly the versions the range does.
-- The list is the one 'asVersionIntervals' is specified to return.
{-@ intervalsWithin :: v:ValidVersion -> r:VersionRange
      -> {u:() | withinRange v r <=> withinIntervals v (stage2and3 (stage1 r))} @-}
intervalsWithin :: Version -> VersionRange -> ()
intervalsWithin v r = withinStage1 v r &&& withinStage2and3 v (stage1 r)

-- | The range built back from intervals admits exactly the versions the
-- intervals do.
{-@ withinFromIntervals :: v:ValidVersion -> is:VersionIntervals
      -> {u:() | withinRange v (fromVersionIntervals is) <=> withinIntervals v (viList is)} @-}
withinFromIntervals :: Version -> VersionIntervals -> ()
withinFromIntervals v is = case unVersionIntervals is of
  [] -> emptyRange
  x : xs -> withinUnionOf v x xs

-- | Normalising a range preserves its meaning.
{-@ normalisePreserves :: v:ValidVersion -> r:VersionRange
      -> {u:() | withinRange v (normaliseVersionRange2 r) <=> withinRange v r} @-}
normalisePreserves :: Version -> VersionRange -> ()
normalisePreserves v r = withinFromIntervals v (toVersionIntervals r) &&& intervalsWithin v r

-------------------------------------------------------------------------------
-- The queries and simplifications
-------------------------------------------------------------------------------

-- | Simplifying a range preserves its meaning.
{-@ simplifyPreserves :: v:ValidVersion -> r:VersionRange
      -> {u:() | withinRange v (simplifyVersionRange r) <=> withinRange v r} @-}
simplifyPreserves :: Version -> VersionRange -> ()
simplifyPreserves v r = case unVersionIntervals (toVersionIntervals r) of
  [] -> ()
  _ : _ -> normalisePreserves v r

-- | A range that admits any version admits every valid one.
{-@ anyVersionSound :: v:ValidVersion -> r:{VersionRange | isAnyVersion r} -> {u:() | withinRange v r} @-}
anyVersionSound :: Version -> VersionRange -> ()
anyVersionSound v r = let _is = asVersionIntervals r in firstVersion &&& intervalsWithin v r

-- | A range that admits no version admits no valid one.
{-@ noVersionSound :: v:ValidVersion -> r:{VersionRange | isNoVersion r} -> {u:() | not (withinRange v r)} @-}
noVersionSound :: Version -> VersionRange -> ()
noVersionSound v r = let _is = asVersionIntervals r in intervalsWithin v r

-- | A range found to be a specific version admits that version alone.
{-@ specificVersionSound :: v:ValidVersion -> r:{VersionRange | isJust (isSpecificVersion r)}
      -> {u:() | withinRange v r <=> v == fromJust (isSpecificVersion r)} @-}
specificVersionSound :: Version -> VersionRange -> ()
specificVersionSound v r = case asVersionIntervals r of
  [VersionInterval (LowerBound l InclusiveBound) (UpperBound u InclusiveBound)]
    | l == u -> intervalsWithin v r
  _ -> intervalsWithin v r

-- | Removing the last upper bound admits every version the intervals did.
{-@ relaxLastEnlarges :: v:Version -> is:VersionIntervals
      -> {u:() | withinIntervals v (viList is) => withinIntervals v (viList (relaxLastInterval is))} @-}
relaxLastEnlarges :: Version -> VersionIntervals -> ()
relaxLastEnlarges v is = relaxLastEnlargesList v (unVersionIntervals is)

{-@ relaxLastEnlargesList :: v:Version -> xs:[VersionInterval]
      -> {u:() | withinIntervals v xs => withinIntervals v (relaxLast xs)} @-}
relaxLastEnlargesList :: Version -> [VersionInterval] -> ()
relaxLastEnlargesList _ [] = ()
relaxLastEnlargesList _ [VersionInterval _ _] = ()
relaxLastEnlargesList v (_ : xs@(_ : _)) = relaxLastEnlargesList v xs

-- | Removing the first lower bound admits every version the intervals did.
{-@ relaxHeadEnlarges :: v:ValidVersion -> is:VersionIntervals
      -> {u:() | withinIntervals v (viList is) => withinIntervals v (viList (relaxHeadInterval is))} @-}
relaxHeadEnlarges :: Version -> VersionIntervals -> ()
relaxHeadEnlarges _ is = case unVersionIntervals is of
  [] -> ()
  VersionInterval _ _ : _ -> firstVersion

-- | Removing the upper bound of a range admits every version it did.
{-@ removeUpperBoundEnlarges :: v:ValidVersion -> r:VersionRange
      -> {u:() | withinRange v r => withinRange v (removeUpperBound r)} @-}
removeUpperBoundEnlarges :: Version -> VersionRange -> ()
removeUpperBoundEnlarges v r =
  intervalsWithin v r &&& relaxLastEnlarges v is &&& withinFromIntervals v (relaxLastInterval is)
  where
    is = toVersionIntervals r

-- | Removing the lower bound of a range admits every version it did.
{-@ removeLowerBoundEnlarges :: v:ValidVersion -> r:VersionRange
      -> {u:() | withinRange v r => withinRange v (removeLowerBound r)} @-}
removeLowerBoundEnlarges :: Version -> VersionRange -> ()
removeLowerBoundEnlarges v r =
  intervalsWithin v r &&& relaxHeadEnlarges v is &&& withinFromIntervals v (relaxHeadInterval is)
  where
    is = toVersionIntervals r

-- | Names the empty range, whose assumed specification says what it is.
{-@ emptyRange :: {u:() | noVersion == EarlierVersion 0} @-}
emptyRange :: ()
emptyRange = let _none = noVersion in ()

{-@ withinUnionOf :: v:ValidVersion -> x:VersionInterval -> xs:[VersionInterval]
      -> {u:() | withinRange v (unionOfIntervals x xs) <=> (withinInterval v x || withinIntervals v xs)} @-}
withinUnionOf :: Version -> VersionInterval -> [VersionInterval] -> ()
withinUnionOf v x [] = withinIntervalRange v x
withinUnionOf v x (y : ys) = withinIntervalRange v x &&& withinUnionOf v y ys

{-@ withinIntervalRange :: v:ValidVersion -> i:VersionInterval
      -> {u:() | withinRange v (intervalToVersionRange i) <=> withinInterval v i} @-}
withinIntervalRange :: Version -> VersionInterval -> ()
withinIntervalRange v (VersionInterval (LowerBound l lb) NoUpperBound) = withinLowerBoundRange v l lb
withinIntervalRange v (VersionInterval (LowerBound l lb) (UpperBound u ub))
  | lb == InclusiveBound, ub == InclusiveBound, l == u = ()
  | otherwise = withinUpperBoundRange v u ub &&& withinWithLowerBound v l lb (upperBoundRange u ub)

{-@ withinLowerBoundRange :: v:Version -> l:Version -> lb:Bound
      -> {u:() | withinRange v (lowerBoundRange l lb) <=> aboveLower v (LowerBound l lb)} @-}
withinLowerBoundRange :: Version -> Version -> Bound -> ()
withinLowerBoundRange _ _ InclusiveBound = ()
withinLowerBoundRange _ _ ExclusiveBound = ()

{-@ withinUpperBoundRange :: v:Version -> u:Version -> ub:Bound
      -> {w:() | withinRange v (upperBoundRange u ub) <=> belowUpper v (UpperBound u ub)} @-}
withinUpperBoundRange :: Version -> Version -> Bound -> ()
withinUpperBoundRange _ _ InclusiveBound = ()
withinUpperBoundRange _ _ ExclusiveBound = ()

-- The lower bound is left out when it admits every version, which it does
-- only because versions are at least the first.
{-@ withinWithLowerBound :: v:ValidVersion -> l:Version -> lb:Bound -> r:VersionRange
      -> {u:() | withinRange v (withLowerBound l lb r) <=> (aboveLower v (LowerBound l lb) && withinRange v r)} @-}
withinWithLowerBound :: Version -> Version -> Bound -> VersionRange -> ()
withinWithLowerBound v l lb _
  | isVersion0 l, lb == InclusiveBound = firstVersion
  | otherwise = withinLowerBoundRange v l lb

-------------------------------------------------------------------------------
-- Stage 1: the intervals of the leaves
-------------------------------------------------------------------------------

{-@ withinStage1 :: v:ValidVersion -> r:VersionRange
      -> {u:() | withinRange v r <=> withinIntervals v (stage1 r)} @-}
withinStage1 :: Version -> VersionRange -> ()
withinStage1 _ (ThisVersion _) = ()
withinStage1 _ (LaterVersion _) = ()
withinStage1 _ (OrLaterVersion _) = ()
withinStage1 _ (EarlierVersion w)
  | w == version0 = firstVersion
  | otherwise = firstVersion
withinStage1 _ (OrEarlierVersion _) = firstVersion
withinStage1 _ (MajorBoundVersion _) = ()
withinStage1 v (UnionVersionRanges a b) =
  withinStage1 v a &&& withinStage1 v b &&& withinAppend v (stage1 a) (stage1 b)
withinStage1 v (IntersectVersionRanges a b) =
  withinStage1 v a &&& withinStage1 v b
    &&& withinStage2and3 v (stage1 a) &&& withinStage2and3 v (stage1 b)
    &&& withinIntersections v xs ys &&& withinKeepNonEmpty v (intersections xs ys)
  where
    xs = stage2and3 (stage1 a)
    ys = stage2and3 (stage1 b)

-- | Names the first version, whose assumed specification says it is 0.
{-@ firstVersion :: {u:() | version0 == 0} @-}
firstVersion :: ()
firstVersion = let _first = version0 in ()

-- | Append is a function of the logic without a definition there, so what
-- the proofs need of it is assumed: a version is within an interval of an
-- appended list when it is within an interval of either list.
{-@ assume withinAppend :: v:Version -> xs:[VersionInterval] -> ys:[VersionInterval]
      -> {u:() | withinIntervals v (xs ++ ys) <=> (withinIntervals v xs || withinIntervals v ys)} @-}
withinAppend :: Version -> [VersionInterval] -> [VersionInterval] -> ()
withinAppend _ _ _ = ()

{-@ withinIntersectInterval :: v:Version -> x:VersionInterval -> y:VersionInterval
      -> {u:() | withinInterval v (intersectInterval x y) <=> (withinInterval v x && withinInterval v y)} @-}
withinIntersectInterval :: Version -> VersionInterval -> VersionInterval -> ()
withinIntersectInterval v (VersionInterval lx ux) (VersionInterval ly uy) =
  aboveIntersectLower v lx ly &&& belowIntersectUpper v ux uy

{-@ aboveIntersectLower :: v:Version -> a:LowerBound -> b:LowerBound
      -> {u:() | aboveLower v (intersectLower a b) <=> (aboveLower v a && aboveLower v b)} @-}
aboveIntersectLower :: Version -> LowerBound -> LowerBound -> ()
aboveIntersectLower v (LowerBound a ab) (LowerBound b bb)
  | a == b = aboveIntersectBound v a ab bb
  | a < b = ()
  | otherwise = ()

{-@ aboveIntersectBound :: v:Version -> a:Version -> ab:Bound -> bb:Bound
      -> {u:() | aboveLower v (LowerBound a (intersectBound ab bb)) <=> (aboveLower v (LowerBound a ab) && aboveLower v (LowerBound a bb))} @-}
aboveIntersectBound :: Version -> Version -> Bound -> Bound -> ()
aboveIntersectBound _ _ InclusiveBound InclusiveBound = ()
aboveIntersectBound _ _ InclusiveBound ExclusiveBound = ()
aboveIntersectBound _ _ ExclusiveBound InclusiveBound = ()
aboveIntersectBound _ _ ExclusiveBound ExclusiveBound = ()

{-@ belowIntersectUpper :: v:Version -> a:UpperBound -> b:UpperBound
      -> {u:() | belowUpper v (intersectUpper a b) <=> (belowUpper v a && belowUpper v b)} @-}
belowIntersectUpper :: Version -> UpperBound -> UpperBound -> ()
belowIntersectUpper _ NoUpperBound _ = ()
belowIntersectUpper _ _ NoUpperBound = ()
belowIntersectUpper v (UpperBound a ab) (UpperBound b bb)
  | a == b = belowIntersectBound v a ab bb
  | a < b = ()
  | otherwise = ()

{-@ belowIntersectBound :: v:Version -> a:Version -> ab:Bound -> bb:Bound
      -> {u:() | belowUpper v (UpperBound a (intersectBound ab bb)) <=> (belowUpper v (UpperBound a ab) && belowUpper v (UpperBound a bb))} @-}
belowIntersectBound :: Version -> Version -> Bound -> Bound -> ()
belowIntersectBound _ _ InclusiveBound InclusiveBound = ()
belowIntersectBound _ _ InclusiveBound ExclusiveBound = ()
belowIntersectBound _ _ ExclusiveBound InclusiveBound = ()
belowIntersectBound _ _ ExclusiveBound ExclusiveBound = ()

{-@ withinIntersectionsWith :: v:Version -> x:VersionInterval -> ys:[VersionInterval]
      -> {u:() | withinIntervals v (intersectionsWith x ys) <=> (withinInterval v x && withinIntervals v ys)} @-}
withinIntersectionsWith :: Version -> VersionInterval -> [VersionInterval] -> ()
withinIntersectionsWith _ _ [] = ()
withinIntersectionsWith v x (y : ys) = withinIntersectInterval v x y &&& withinIntersectionsWith v x ys

{-@ withinIntersections :: v:Version -> xs:[VersionInterval] -> ys:[VersionInterval]
      -> {u:() | withinIntervals v (intersections xs ys) <=> (withinIntervals v xs && withinIntervals v ys)} @-}
withinIntersections :: Version -> [VersionInterval] -> [VersionInterval] -> ()
withinIntersections _ [] _ = ()
withinIntersections v (x : xs) ys =
  withinIntersectionsWith v x ys
    &&& withinIntersections v xs ys
    &&& withinAppend v (intersectionsWith x ys) (intersections xs ys)

-- An empty interval admits no version, so dropping the empty ones changes
-- nothing.
{-@ withinKeepNonEmpty :: v:Version -> is:[VersionInterval]
      -> {u:() | withinIntervals v (keepNonEmpty is) <=> withinIntervals v is} @-}
withinKeepNonEmpty :: Version -> [VersionInterval] -> ()
withinKeepNonEmpty _ [] = ()
withinKeepNonEmpty v (i : is)
  | nonEmptyVI i = withinKeepNonEmpty v is
  | otherwise = withinKeepNonEmpty v is &&& emptyAdmitsNone v i

{-@ emptyAdmitsNone :: v:Version -> i:{VersionInterval | not (nonEmptyVI i)} -> {u:() | not (withinInterval v i)} @-}
emptyAdmitsNone :: Version -> VersionInterval -> ()
emptyAdmitsNone _ (VersionInterval _ NoUpperBound) = ()
emptyAdmitsNone _ (VersionInterval (LowerBound _ _) (UpperBound _ _)) = ()

-------------------------------------------------------------------------------
-- Stages 2 and 3: sorting and merging
-------------------------------------------------------------------------------

{-@ withinStage2and3 :: v:Version -> xs:[NonEmptyInterval]
      -> {u:() | withinIntervals v (stage2and3 xs) <=> withinIntervals v xs} @-}
withinStage2and3 :: Version -> [VersionInterval] -> ()
withinStage2and3 v xs = withinStage2 v xs &&& withinStage3 v (stage2 xs)

-- Sorting permutes the intervals, and which of them a version is within
-- does not depend on their order.
{-@ withinStage2 :: v:Version -> xs:[NonEmptyInterval]
      -> {u:() | withinIntervals v (stage2 xs) <=> withinIntervals v xs} @-}
withinStage2 :: Version -> [VersionInterval] -> ()
withinStage2 v xs = withinSubset v xs ys &&& withinSubset v ys xs
  where
    ys = stage2 xs

{-@ withinSubset :: v:Version -> xs:[VersionInterval]
      -> ys:{[VersionInterval] | Set_sub (Set.listElts xs) (Set.listElts ys)}
      -> {u:() | withinIntervals v xs => withinIntervals v ys} @-}
withinSubset :: Version -> [VersionInterval] -> [VersionInterval] -> ()
withinSubset _ [] _ = ()
withinSubset v (x : xs) ys
  | withinInterval v x = withinMember v x ys
  | otherwise = withinSubset v xs ys

{-@ withinMember :: v:Version -> i:{VersionInterval | withinInterval v i}
      -> is:{[VersionInterval] | Set_mem i (Set.listElts is)}
      -> {u:() | withinIntervals v is} @-}
withinMember :: Version -> VersionInterval -> [VersionInterval] -> ()
withinMember _ _ [] = ()
withinMember v i (j : js)
  | i == j = ()
  | otherwise = withinMember v i js

{-@ withinStage3 :: v:Version -> xs:SortedIntervals
      -> {u:() | withinIntervals v (stage3 xs) <=> withinIntervals v xs} @-}
withinStage3 :: Version -> [VersionInterval] -> ()
withinStage3 _ [] = ()
withinStage3 v (VersionInterval lb ub : rest) = withinStage3go v lb ub rest

-- Merging a run of touching intervals, all starting at or after @lb@,
-- admits the versions of the run and no others.
{-@ withinStage3go :: v:Version -> lb:LowerBound -> ub:{UpperBound | NonEmptyBounds lb ub}
      -> xs:[{i:NonEmptyInterval | LowerGE (viLower i) lb}]<{\x y -> LowerGE (viLower y) (viLower x)}>
      -> {u:() | withinIntervals v (stage3go lb ub xs) <=> ((aboveLower v lb && belowUpper v ub) || withinIntervals v xs)}
      / [len xs] @-}
withinStage3go :: Version -> LowerBound -> UpperBound -> [VersionInterval] -> ()
withinStage3go v lb NoUpperBound xs = aboveAll v lb xs
withinStage3go _ _ _ [] = ()
withinStage3go v lb ub@(UpperBound _ _) (VersionInterval lb' ub' : rest')
  | doesNotTouch ub lb' = withinStage3go v lb' ub' rest'
  | otherwise = withinStage3go v lb (unionUpper ub ub') rest' &&& belowUnionUpper v ub ub'

{-@ belowUnionUpper :: v:Version -> a:UpperBound -> b:UpperBound
      -> {u:() | belowUpper v (unionUpper a b) <=> (belowUpper v a || belowUpper v b)} @-}
belowUnionUpper :: Version -> UpperBound -> UpperBound -> ()
belowUnionUpper _ NoUpperBound _ = ()
belowUnionUpper _ _ NoUpperBound = ()
belowUnionUpper v (UpperBound a ab) (UpperBound b bb)
  | a == b = belowUnionBound v a ab bb
  | a < b = ()
  | otherwise = ()

{-@ belowUnionBound :: v:Version -> a:Version -> ab:Bound -> bb:Bound
      -> {u:() | belowUpper v (UpperBound a (unionBound ab bb)) <=> (belowUpper v (UpperBound a ab) || belowUpper v (UpperBound a bb))} @-}
belowUnionBound :: Version -> Version -> Bound -> Bound -> ()
belowUnionBound _ _ InclusiveBound InclusiveBound = ()
belowUnionBound _ _ InclusiveBound ExclusiveBound = ()
belowUnionBound _ _ ExclusiveBound InclusiveBound = ()
belowUnionBound _ _ ExclusiveBound ExclusiveBound = ()

-- A version within one of a list of intervals all starting at or after
-- @lb@ is above @lb@.
{-@ aboveAll :: v:Version -> lb:LowerBound -> xs:[{i:VersionInterval | LowerGE (viLower i) lb}]
      -> {u:() | withinIntervals v xs => aboveLower v lb} @-}
aboveAll :: Version -> LowerBound -> [VersionInterval] -> ()
aboveAll _ _ [] = ()
aboveAll v lb (_ : xs) = aboveAll v lb xs

-------------------------------------------------------------------------------
-- Combining proofs
-------------------------------------------------------------------------------

-- | Both proofs, for a statement that follows from the two of them together.
infixl 3 &&&
(&&&) :: () -> () -> ()
_ &&& _ = ()
