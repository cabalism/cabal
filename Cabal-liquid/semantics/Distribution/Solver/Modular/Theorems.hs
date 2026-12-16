-- The imports are for the specifications; GHC sees no use of them.
{-# OPTIONS_GHC -Wno-unused-imports #-}

{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple" @-}

-- | Facts about the solver's view of version ranges, proved by
-- LiquidHaskell from the reflected operations of
-- "Distribution.Solver.Modular.Version" and the theorems about the ranges
-- they wrap.  Each function is a theorem: its specification is the
-- statement and its body the proof.
module Distribution.Solver.Modular.Theorems
  ( checkMeansWithin
  , anyAdmitsAll
  , eqAdmitsOne
  , andMeansBoth
  , orMeansEither
  ) where

import Distribution.Solver.Modular.Version
import Distribution.Types.Version (Version)
import Distribution.Types.VersionRange (withinRange)
import Distribution.Types.VersionRange.Internal (VersionRange (..), anyVersion)
import Distribution.Types.VersionRange.Theorems (simplifyPreserves)

{-@ infixr 3 .&&. @-}
{-@ infixr 2 .||. @-}

-- | Checking a version against a range is membership of the range.
{-@ checkMeansWithin :: r:VR -> v:Ver -> {u:() | checkVR r v <=> withinRange v r} @-}
checkMeansWithin :: VR -> Ver -> ()
checkMeansWithin _ _ = ()

-- | The full range admits every valid version.
{-@ anyAdmitsAll :: v:ValidVersion -> {u:() | checkVR anyVR v} @-}
anyAdmitsAll :: Ver -> ()
anyAdmitsAll _ = let _full = anyVersion in ()

-- | The range of one version admits that version alone.
{-@ eqAdmitsOne :: v:Ver -> w:Ver -> {u:() | checkVR (eqVR w) v <=> v == w} @-}
eqAdmitsOne :: Ver -> Ver -> ()
eqAdmitsOne _ _ = ()

-- | The conjunction of two ranges admits the versions both admit.
{-@ andMeansBoth :: v:ValidVersion -> a:VR -> b:VR
      -> {u:() | checkVR (a .&&. b) v <=> (checkVR a v && checkVR b v)} @-}
andMeansBoth :: Ver -> VR -> VR -> ()
andMeansBoth v a b = simplifyPreserves v (IntersectVersionRanges a b)

-- | The disjunction of two ranges admits the versions either admits.
{-@ orMeansEither :: v:ValidVersion -> a:VR -> b:VR
      -> {u:() | checkVR (a .||. b) v <=> (checkVR a v || checkVR b v)} @-}
orMeansEither :: Ver -> VR -> VR -> ()
orMeansEither v a b = simplifyPreserves v (UnionVersionRanges a b)
