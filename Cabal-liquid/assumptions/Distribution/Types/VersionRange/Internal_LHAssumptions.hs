{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell assumptions about "Distribution.Types.VersionRange.Internal".
module Distribution.Types.VersionRange.Internal_LHAssumptions where

import Distribution.Types.Version
import Distribution.Types.VersionRange.Internal
import Distribution.Types.Version_LHAssumptions ()

{-@

// The versions in a version range are valid, in the range and in its base
// functor alike.  The declaration of the range also gives reflected
// functions over it, such as withinRange, their field selectors.  Nothing enforces this at
// construction, but it is the contract the parser upholds and the one the
// runtime invariant check on version intervals already relies on.
data VersionRange
  = ThisVersion { thisVersionV :: ValidVersion }
  | LaterVersion { laterVersionV :: ValidVersion }
  | OrLaterVersion { orLaterVersionV :: ValidVersion }
  | EarlierVersion { earlierVersionV :: ValidVersion }
  | OrEarlierVersion { orEarlierVersionV :: ValidVersion }
  | MajorBoundVersion { majorBoundVersionV :: ValidVersion }
  | UnionVersionRanges { unionLeft :: VersionRange, unionRight :: VersionRange }
  | IntersectVersionRanges { intersectLeft :: VersionRange, intersectRight :: VersionRange }

data VersionRangeF a
  = ThisVersionF { thisVersionF :: ValidVersion }
  | LaterVersionF { laterVersionF :: ValidVersion }
  | OrLaterVersionF { orLaterVersionF :: ValidVersion }
  | EarlierVersionF { earlierVersionF :: ValidVersion }
  | OrEarlierVersionF { orEarlierVersionF :: ValidVersion }
  | MajorBoundVersionF { majorBoundVersionF :: ValidVersion }
  | UnionVersionRangesF { unionLeftF :: a, unionRightF :: a }
  | IntersectVersionRangesF { intersectLeftF :: a, intersectRightF :: a }

// The major upper bound of a version is above it: the second component is
// incremented, or appended when there is only one.  It is a function of the
// logic too, without a definition there, so that reflected code may mention
// it.
opaque-reflect majorUpperBound
assume majorUpperBound :: v:Version -> {u:Version | v < u}

// The empty range is below the first version.  It is a function of the
// logic too, for the same reason.
opaque-reflect noVersion
assume noVersion :: {r:VersionRange | r == EarlierVersion 0}

// The full range is from the first version on.
opaque-reflect anyVersion
assume anyVersion :: {r:VersionRange | r == OrLaterVersion 0}

@-}
