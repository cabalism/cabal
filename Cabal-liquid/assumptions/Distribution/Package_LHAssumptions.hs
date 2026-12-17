{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell declarations for "Distribution.Package": the package
-- identifier as a constructor in the logic, so that a specification can
-- name the identifier a package name and version make.
module Distribution.Package_LHAssumptions where

import Distribution.Package
import Distribution.Version (Version)

{-@

data PackageIdentifier = PackageIdentifier { pkgName :: PackageName, pkgVersion :: Version }

@-}
