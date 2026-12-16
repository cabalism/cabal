-- The imports are for the specifications; GHC sees no use of them.
{-# OPTIONS_GHC -Wno-unused-imports #-}

{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple" @-}

-- | Facts about the solver's view of version ranges, proved by
-- LiquidHaskell from the reflected operations of
-- "Distribution.Solver.Modular.Version" and the theorems about the ranges
-- they wrap, and about the merging of dependencies in
-- "Distribution.Solver.Modular.MergedPkgDep".  Each function is a theorem:
-- its specification is the statement and its body the proof.
module Distribution.Solver.Modular.Theorems
  ( checkMeansWithin
  , anyAdmitsAll
  , eqAdmitsOne
  , andMeansBoth
  , orMeansEither
  , mergeSound
  , mergeConflict
  ) where

import Data.Either (isLeft)
import Distribution.Solver.Modular.Dependency (CI (..), DependencyReason, ExposedComponent, PkgComponent (..))
import Distribution.Solver.Modular.MergedPkgDep
import Distribution.Solver.Modular.Package (I (..), Loc)
import Distribution.Solver.Modular.Version
import Distribution.Solver.Types.PackagePath (QPN)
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

-- | A merge that succeeds admits exactly the instances that both the
-- constraint and the dependency admitted.
{-@ mergeSound :: m:MergedPkgDep -> d:PkgDep -> m':{MergedPkgDep | merge m d == Right m'} -> w:Ver -> l:Loc
      -> {u:() | admits m' (I w l) <=> (admits m (I w l) && admitsDep d (I w l))} @-}
mergeSound :: MergedPkgDep -> PkgDep -> MergedPkgDep -> Ver -> Loc -> ()
mergeSound (MergedDepFixed _ _ i1) (PkgDep _ (PkgComponent _ _) (Fixed i2)) _ _ _
  | i1 == i2 = ()
  | otherwise = ()
mergeSound (MergedDepFixed _ _ (I v _)) (PkgDep _ (PkgComponent _ _) (Constrained vr)) _ _ _
  | checkVR vr v = ()
  | otherwise = ()
mergeSound (MergedDepConstrained vrOrigins) (PkgDep vs2 (PkgComponent p c) (Fixed i)) m' w l =
  mergeFixedSound p c vs2 i vrOrigins m' w l
mergeSound (MergedDepConstrained vrOrigins) (PkgDep vs2 (PkgComponent _ c) (Constrained vr)) _ w _ =
  admitsSnoc vrOrigins vr c vs2 w

-- | A merge that fails does so because no instance satisfies both the
-- constraint and the dependency.
{-@ mergeConflict :: m:MergedPkgDep -> d:PkgDep -> w:Ver -> l:Loc
      -> {u:() | isLeft (merge m d) => not (admits m (I w l) && admitsDep d (I w l))} @-}
mergeConflict :: MergedPkgDep -> PkgDep -> Ver -> Loc -> ()
mergeConflict (MergedDepFixed _ _ i1) (PkgDep _ (PkgComponent _ _) (Fixed i2)) _ _
  | i1 == i2 = ()
  | otherwise = ()
mergeConflict (MergedDepFixed _ _ (I v _)) (PkgDep _ (PkgComponent _ _) (Constrained vr)) _ _
  | checkVR vr v = ()
  | otherwise = ()
mergeConflict (MergedDepConstrained vrOrigins) (PkgDep vs2 (PkgComponent p c) (Fixed i)) w l =
  mergeFixedConflict p c vs2 i vrOrigins w l
mergeConflict (MergedDepConstrained _) (PkgDep _ (PkgComponent _ _) (Constrained _)) _ _ = ()

-- | Merging a fixed instance into a list of origins succeeds with a
-- constraint that admits that instance alone, and only when the origins
-- admit it.
{-@ mergeFixedSound :: p:QPN -> c:ExposedComponent -> r:DependencyReason QPN -> i:I -> vrOrigins:[VROrigin]
      -> m:{MergedPkgDep | mergeFixedInto p c r i vrOrigins == Right m} -> w:Ver -> l:Loc
      -> {u:() | admits m (I w l) <=> (admitsAll vrOrigins w && i == I w l)} @-}
mergeFixedSound :: QPN -> ExposedComponent -> DependencyReason QPN -> I -> [VROrigin] -> MergedPkgDep -> Ver -> Loc -> ()
mergeFixedSound _ _ _ _ [] _ _ _ = ()
mergeFixedSound p c r i@(I v _) ((vr, _, _) : vrOrigins) m w l
  | checkVR vr v = mergeFixedSound p c r i vrOrigins m w l
  | otherwise = ()

-- | Merging a fixed instance into a list of origins fails only when some
-- origin does not admit it.
{-@ mergeFixedConflict :: p:QPN -> c:ExposedComponent -> r:DependencyReason QPN -> i:I -> vrOrigins:[VROrigin] -> w:Ver -> l:Loc
      -> {u:() | isLeft (mergeFixedInto p c r i vrOrigins) => not (admitsAll vrOrigins w && i == I w l)} @-}
mergeFixedConflict :: QPN -> ExposedComponent -> DependencyReason QPN -> I -> [VROrigin] -> Ver -> Loc -> ()
mergeFixedConflict _ _ _ _ [] _ _ = ()
mergeFixedConflict p c r i@(I v _) ((vr, _, _) : vrOrigins) w l
  | checkVR vr v = mergeFixedConflict p c r i vrOrigins w l
  | otherwise = ()

-- | An origin appended to a list is one more range the version must be in.
{-@ admitsSnoc :: vrOrigins:[VROrigin] -> vr:VR -> c:ExposedComponent -> r:DependencyReason QPN -> w:Ver
      -> {u:() | admitsAll (snocOrigin vrOrigins (vr, c, r)) w <=> (admitsAll vrOrigins w && checkVR vr w)} @-}
admitsSnoc :: [VROrigin] -> VR -> ExposedComponent -> DependencyReason QPN -> Ver -> ()
admitsSnoc [] _ _ _ _ = ()
admitsSnoc (_ : vrOrigins) vr c r w = admitsSnoc vrOrigins vr c r w
