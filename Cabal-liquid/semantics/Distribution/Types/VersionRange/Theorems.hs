-- The imports are for the specifications; GHC sees no use of them.
{-# OPTIONS_GHC -Wno-unused-imports #-}

{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple" @-}

-- | Facts about the meaning of version ranges, proved by LiquidHaskell
-- from the reflected 'withinRange'.  Each function is a theorem: its
-- specification is the statement and its body the proof, and the
-- @()@ it returns carries nothing at runtime.
module Distribution.Types.VersionRange.Theorems
  ( withinOrLater
  , withinMajorBound
  , notWithinLater
  , withinUnion
  , withinIntersect
  ) where

import Distribution.Types.Version (Version)
import Distribution.Types.VersionRange (withinRange)
import Distribution.Types.VersionRange.Internal (VersionRange (..), majorUpperBound)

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
