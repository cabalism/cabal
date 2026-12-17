-- | The constraint that the dependencies seen so far place on the instances
-- that can still be chosen for a package, and how a further dependency is
-- merged into it.
--
-- Kept apart from "Distribution.Solver.Modular.Validate" so that
-- LiquidHaskell's reflection stays within a small module that the solver's
-- Theorems module in Cabal-liquid can import.  The @{-\@ ... \@-}@ comments
-- are its specifications, checked by building the Cabal-liquid package, see
-- @cabal.liquid.project@, and inert otherwise.  'merge' and the functions
-- that say what a constraint admits are reflected into LiquidHaskell's
-- logic, so that the Theorems module can prove the merge sound.  For that
-- the conflict sets are opaque, the inner loop of 'merge' is a top-level
-- function, and the origins are appended by a recursion rather than with
-- @++@.
module Distribution.Solver.Modular.MergedPkgDep
  ( PkgDep (..)
  , MergedPkgDep (..)
  , VROrigin
  , merge

    -- * The meaning of a constraint
    -- $meaning
  , admits
  , admitsAll
  , admitsDep

    -- * Stages of the merge
    -- $stages
  , mergeFixedInto
  , snocOrigin
  ) where

import Prelude hiding (lookup)

import qualified Data.Map.Strict as M
import qualified Data.Set as S

import qualified Distribution.Solver.Modular.ConflictSet as CS
import Distribution.Solver.Modular.Dependency
import Distribution.Solver.Modular.Package
import Distribution.Solver.Modular.Tree (ConflictingDep (..))
import Distribution.Solver.Modular.Version

import Distribution.Solver.Types.PackagePath

{-@ LIQUID "--reflection" @-}

-- $meaning
--
-- A constraint admits an instance when every dependency merged into it
-- does.  These functions define that for the proofs in Cabal-liquid; they
-- are not used by the solver.

-- $stages
--
-- Exported for the proofs in Cabal-liquid, which name them, and not for
-- other use.

-- | A dependency on a component, including its DependencyReason.
{-@ data PkgDep = PkgDep { pkgDepReason :: DependencyReason QPN, pkgDepComponent :: PkgComponent QPN, pkgDepConstraint :: CI } @-}
data PkgDep = PkgDep (DependencyReason QPN) (PkgComponent QPN) CI

-- | MergedPkgDep records constraints about the instances that can still be
-- chosen, and in the extreme case fixes a concrete instance. Otherwise, it is a
-- list of version ranges paired with the goals / variables that introduced
-- them. It also records whether a package is a build-tool dependency, for each
-- reason that it was introduced.
--
-- It is important to store the component name with the version constraint, for
-- error messages, because whether something is a build-tool dependency affects
-- its qualifier, which affects which constraint is applied.
{-@ data MergedPkgDep
      = MergedDepFixed { fixedComponent :: ExposedComponent, fixedReason :: DependencyReason QPN, fixedInstance :: I }
      | MergedDepConstrained { constrainedOrigins :: [VROrigin] }
  @-}
data MergedPkgDep =
    MergedDepFixed ExposedComponent (DependencyReason QPN) I
  | MergedDepConstrained [VROrigin]

-- | Version ranges paired with origins.
type VROrigin = (VR, ExposedComponent, DependencyReason QPN)

-- | Whether a merged constraint admits an instance.
{-@ reflect admits @-}
admits :: MergedPkgDep -> I -> Bool
admits (MergedDepFixed _ _ i') i = i' == i
admits (MergedDepConstrained vrOrigins) (I v _) = admitsAll vrOrigins v

-- | Whether every version range of a list of origins admits a version.
{-@ reflect admitsAll @-}
admitsAll :: [VROrigin] -> Ver -> Bool
admitsAll [] _ = True
admitsAll ((vr, _, _) : vrOrigins) v = checkVR vr v && admitsAll vrOrigins v

-- | Whether a dependency admits an instance.
{-@ reflect admitsDep @-}
admitsDep :: PkgDep -> I -> Bool
admitsDep (PkgDep _ _ (Fixed i')) i = i' == i
admitsDep (PkgDep _ _ (Constrained vr)) (I v _) = checkVR vr v

-- | Merge constrained instances. We currently adopt a lazy strategy for
-- merging, i.e., we only perform actual checking if one of the two choices
-- is fixed. If the merge fails, we return a conflict set indicating the
-- variables responsible for the failure, as well as the two conflicting
-- fragments.
--
-- Note that while there may be more than one conflicting pair of version
-- ranges, we only return the first we find.
--
-- The ConflictingDeps are returned in order, i.e., the first describes the
-- conflicting part of the MergedPkgDep, and the second describes the PkgDep.
--
-- TODO: Different pairs might have different conflict sets. We're
-- obviously interested to return a conflict that has a "better" conflict
-- set in the sense the it contains variables that allow us to backjump
-- further. We might apply some heuristics here, such as to change the
-- order in which we check the constraints.
{-@ reflect merge @-}
merge :: MergedPkgDep -> PkgDep -> Either (ConflictSet, (ConflictingDep, ConflictingDep)) MergedPkgDep
merge (MergedDepFixed comp1 vs1 i1) (PkgDep vs2 (PkgComponent p comp2) ci@(Fixed i2))
  | i1 == i2  = Right (MergedDepFixed comp1 vs1 i1)
  | otherwise =
      Left ( conflictSetOfReasons vs1 vs2
           , ( ConflictingDep vs1 (PkgComponent p comp1) (Fixed i1)
             , ConflictingDep vs2 (PkgComponent p comp2) ci ) )

merge (MergedDepFixed comp1 vs1 i@(I v _)) (PkgDep vs2 (PkgComponent p comp2) ci@(Constrained vr))
  | checkVR vr v = Right (MergedDepFixed comp1 vs1 i)
  | otherwise    =
      Left ( createConflictSetForVersionConflict p v vs1 vr vs2
           , ( ConflictingDep vs1 (PkgComponent p comp1) (Fixed i)
             , ConflictingDep vs2 (PkgComponent p comp2) ci ) )

merge (MergedDepConstrained vrOrigins) (PkgDep vs2 (PkgComponent p comp2) (Fixed i)) =
    -- I tried "reverse vrOrigins" here, but it seems to slow things down ...
    mergeFixedInto p comp2 vs2 i vrOrigins

merge (MergedDepConstrained vrOrigins) (PkgDep vs2 (PkgComponent _ comp2) (Constrained vr)) =
    Right (MergedDepConstrained

    -- TODO: This line appends the new version range, to preserve the order used
    -- before a refactoring. Consider prepending the version range, if there is
    -- no negative performance impact.
    (snocOrigin vrOrigins (vr, comp2, vs2)))

-- | Merge a fixed instance into a list of origins, checking it against each
-- version range in turn.
{-@ reflect mergeFixedInto @-}
mergeFixedInto :: QPN -> ExposedComponent -> DependencyReason QPN -> I -> [VROrigin]
               -> Either (ConflictSet, (ConflictingDep, ConflictingDep)) MergedPkgDep
mergeFixedInto _ comp2 vs2 i [] = Right (MergedDepFixed comp2 vs2 i)
mergeFixedInto p comp2 vs2 i@(I v _) ((vr, comp1, vs1) : vrOrigins)
  | checkVR vr v = mergeFixedInto p comp2 vs2 i vrOrigins
  | otherwise    =
      Left ( createConflictSetForVersionConflict p v vs2 vr vs1
           , ( ConflictingDep vs1 (PkgComponent p comp1) (Constrained vr)
             , ConflictingDep vs2 (PkgComponent p comp2) (Fixed i) ) )

-- | Append an origin to a list of origins.  A recursion rather than a fold
-- so that it can be reflected.
{- HLINT ignore snocOrigin "Use foldr" -}
{-@ reflect snocOrigin @-}
snocOrigin :: [VROrigin] -> VROrigin -> [VROrigin]
snocOrigin [] o = [o]
snocOrigin (x : xs) o = x : snocOrigin xs o

-- | The conflict set of two dependency reasons together.
{-@ opaque-reflect conflictSetOfReasons @-}
conflictSetOfReasons :: DependencyReason QPN -> DependencyReason QPN -> ConflictSet
conflictSetOfReasons vs1 vs2 =
    CS.union (dependencyReasonToConflictSet vs1) (dependencyReasonToConflictSet vs2)

-- | Creates a conflict set representing a conflict between a version constraint
-- and the fixed version chosen for a package.
{-@ opaque-reflect createConflictSetForVersionConflict @-}
createConflictSetForVersionConflict :: QPN
                                    -> Ver
                                    -> DependencyReason QPN
                                    -> VR
                                    -> DependencyReason QPN
                                    -> ConflictSet
createConflictSetForVersionConflict pkg
                                    conflictingVersion
                                    versionDR@(DependencyReason p1 _ _)
                                    conflictingVersionRange
                                    versionRangeDR@(DependencyReason p2 _ _) =
  let hasFlagsOrStanzas (DependencyReason _ fs ss) = not (M.null fs) || not (S.null ss)
  in
    -- The solver currently only optimizes the case where there is a conflict
    -- between the version chosen for a package and a version constraint that
    -- is not under any flags or stanzas. Here is how we check for this case:
    --
    --   (1) Choosing a specific version for a package foo is implemented as
    --       adding a dependency from foo to that version of foo (See
    --       extendWithPackageChoice), so we check that the DependencyReason
    --       contains the current package and no flag or stanza choices.
    --
    --   (2) We check that the DependencyReason for the version constraint also
    --       contains no flag or stanza choices.
    --
    -- When these criteria are not met, we fall back to calling
    -- dependencyReasonToConflictSet.
    if p1 == pkg && not (hasFlagsOrStanzas versionDR) && not (hasFlagsOrStanzas versionRangeDR)
    then let cs1 = dependencyReasonToConflictSetWithVersionConflict
                   p2
                   (CS.OrderedVersionRange conflictingVersionRange)
                   versionDR
             cs2 = dependencyReasonToConflictSetWithVersionConstraintConflict
                   pkg conflictingVersion versionRangeDR
         in cs1 `CS.union` cs2
    else dependencyReasonToConflictSet versionRangeDR `CS.union` dependencyReasonToConflictSet versionDR
