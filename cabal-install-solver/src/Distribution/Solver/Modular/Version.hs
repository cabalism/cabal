module Distribution.Solver.Modular.Version
    ( Ver
    , VR
    , anyVR
    , checkVR
    , eqVR
    , showVer
    , showVR
    , simplifyVR
    , (.&&.)
    , (.||.)
    ) where

import Distribution.Solver.Compat.Prelude
import Prelude ()

-- The @{-\@ ... \@-}@ comments are LiquidHaskell specifications, checked by
-- building the Cabal-liquid package, see @cabal.liquid.project@, and inert
-- otherwise.  The operations are reflected into LiquidHaskell's logic, which
-- is why they are written in applied rather than point-free form, so that
-- the solver's Theorems module in Cabal-liquid can prove what they mean.
{-@ LIQUID "--reflection" @-}

import qualified Distribution.Version as CV -- from Cabal
import Distribution.Pretty (prettyShow)

-- | Preliminary type for versions.
type Ver = CV.Version

-- | String representation of a version.
showVer :: Ver -> String
showVer = prettyShow

-- | Version range. Consists of a lower and upper bound.
type VR = CV.VersionRange

-- | String representation of a version range.
showVR :: VR -> String
showVR = prettyShow

-- | Unconstrained version range.
{-@ reflect anyVR @-}
anyVR :: VR
anyVR = CV.anyVersion

-- | Version range fixing a single version.
{-@ reflect eqVR @-}
eqVR :: Ver -> VR
eqVR v = CV.thisVersion v

-- | Intersect two version ranges.
{-@ reflect .&&. @-}
(.&&.) :: VR -> VR -> VR
v1 .&&. v2 = simplifyVR (CV.intersectVersionRanges v1 v2)

-- | Union of two version ranges.
{-@ reflect .||. @-}
(.||.) :: VR -> VR -> VR
v1 .||. v2 = simplifyVR (CV.unionVersionRanges v1 v2)

-- | Simplify a version range.
{-@ reflect simplifyVR @-}
simplifyVR :: VR -> VR
simplifyVR r = CV.simplifyVersionRange r

-- | Checking a version against a version range.
{-@ reflect checkVR @-}
checkVR :: VR -> Ver -> Bool
checkVR r v = CV.withinRange v r
