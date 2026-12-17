module Distribution.Solver.Modular.ConfiguredConversion
    ( convCP
    ) where

import Data.Maybe
import Prelude hiding (pi)
import Data.Either (partitionEithers)

import Distribution.Package (UnitId)

import qualified Distribution.Simple.PackageIndex as SI

import Distribution.Solver.Modular.Configured
import Distribution.Solver.Modular.Package

import           Distribution.Solver.Types.ComponentDeps (ComponentDeps)
import qualified Distribution.Solver.Types.PackageIndex as CI
import           Distribution.Solver.Types.PackagePath
import           Distribution.Solver.Types.ResolverPackage
import           Distribution.Solver.Types.SolverId
import           Distribution.Solver.Types.SolverPackage
import           Distribution.Solver.Types.InstSolverPackage
import           Distribution.Solver.Types.SourcePackage

-- | Converts from the solver specific result @CP QPN@ into
-- a 'ResolverPackage', which can then be converted into
-- the install plan.
-- | The instance the solver chose is in the index it came from, as the
-- precondition states.  An installed instance is in the installed package
-- index, which 'Distribution.Solver.Modular.IndexConversion.convPIs' built
-- it from, and a source instance is in the source package index.  The
-- plugin checks that this makes both lookups below total.
{-@ predicate InIndexes IIDX SIDX QPI =
      (isInst (instanceLoc (piInstance QPI)) =>
        Set_mem (instUnit (instanceLoc (piInstance QPI))) (SI.installedUnits IIDX))
      && (not (isInst (instanceLoc (piInstance QPI))) =>
        Set_mem (PackageIdentifier (qName (piPackage QPI)) (instanceVersion (piInstance QPI))) (CI.sourceIds SIDX)) @-}

{-@ convCP :: iidx:SI.InstalledPackageIndex
           -> sidx:CI.PackageIndex (SourcePackage loc)
           -> {cp:CP QPN | InIndexes iidx sidx (cpPI cp)} -> ResolverPackage loc @-}
convCP :: SI.InstalledPackageIndex ->
          CI.PackageIndex (SourcePackage loc) ->
          CP QPN -> ResolverPackage loc
convCP iidx sidx (CP qpi fa es ds) =
  case convPI qpi of
    Left  pi -> PreExisting $
                  InstSolverPackage {
                    instSolverPkgIPI = fromJust $ SI.lookupUnitId iidx pi,
                    instSolverPkgLibDeps = fmap fst ds',
                    instSolverPkgExeDeps = fmap snd ds'
                  }
    Right pi -> Configured $
                  SolverPackage {
                      solverPkgSource = srcpkg,
                      solverPkgFlags = fa,
                      solverPkgStanzas = es,
                      solverPkgLibDeps = fmap fst ds',
                      solverPkgExeDeps = fmap snd ds'
                    }
      where
        srcpkg = case CI.lookupPackageId sidx pi of
          Just pkg -> pkg
          Nothing -> error "convCP: lookupPackageId failed"
  where
    ds' :: ComponentDeps ([SolverId] {- lib -}, [SolverId] {- exe -})
    ds' = fmap (partitionEithers . map convConfId) ds

-- | The unit id of an installed instance, or else the package id of the
-- source instance, which is the name and version of the instance.
{-@ convPI :: qpi:PI QPN -> {e:Either UnitId PackageId |
      (isLeft e <=> isInst (instanceLoc (piInstance qpi)))
      && (isLeft e => leftOf e == instUnit (instanceLoc (piInstance qpi)))
      && (not (isLeft e) => rightOf e == PackageIdentifier (qName (piPackage qpi)) (instanceVersion (piInstance qpi)))} @-}
convPI :: PI QPN -> Either UnitId PackageId
convPI (PI _ (I _ (Inst pi))) = Left pi
convPI (PI (Q _ pn) (I v _)) = Right (PackageIdentifier pn v)

{-@ measure leftOf :: Either a b -> a
      leftOf (Left x) = x @-}

{-@ measure rightOf :: Either a b -> b
      rightOf (Right y) = y @-}

{-@ convConfId :: PI QPN -> Either SolverId SolverId @-}
convConfId :: PI QPN -> Either SolverId {- is lib -} SolverId {- is exe -}
convConfId (PI (Q (PackagePath _ q) pn) (I v loc)) =
    case loc of
        Inst pi -> Left (PreExistingId sourceId pi)
        _otherwise
          | QualExe _ pn' <- q
          -- NB: the dependencies of the executable are also
          -- qualified.  So the way to tell if this is an executable
          -- dependency is to make sure the qualifier is pointing
          -- at the actual thing.  Fortunately for us, I was
          -- silly and didn't allow arbitrarily nested build-tools
          -- dependencies, so a shallow check works.
          , pn == pn' -> Right (PlannedId sourceId)
          | otherwise    -> Left  (PlannedId sourceId)
  where
    sourceId    = PackageIdentifier pn v
