{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell declarations for "Distribution.Solver.Modular.Tree", for
-- modules that import it from the library.  The module itself is verified
-- in its own sub-library, where these declarations are checked; here they
-- restate the invariant the library's copy carries, that the queue of a
-- goal choice node is never empty, which builders of the tree maintain and
-- "Distribution.Solver.Modular.Explore" relies on.
module Distribution.Solver.Modular.Tree_LHAssumptions where

import Distribution.Solver.Modular.ConflictSet (ConflictSet)
import Distribution.Solver.Modular.Dependency
import Distribution.Solver.Modular.Flag
import Distribution.Solver.Modular.Package
import Distribution.Solver.Modular.PSQ (PSQ)
import Distribution.Solver.Modular.PSQ_LHAssumptions ()
import Distribution.Solver.Modular.Tree
import Distribution.Solver.Modular.Version
import Distribution.Solver.Modular.WeightedPSQ (WeightedPSQ)
import Distribution.Solver.Types.Flag (FlagType)
import Distribution.Solver.Types.PackagePath

{-@

data Tree d c
  = PChoice { pChoiceGoal :: QPN, pChoiceRevDeps :: RevDepMap, pChoiceInfo :: c, pChoiceOptions :: WeightedPSQ [Weight] POption (Tree d c) }
  | FChoice { fChoiceGoal :: QFN, fChoiceRevDeps :: RevDepMap, fChoiceInfo :: c, fChoiceWeak :: WeakOrTrivial, fChoiceType :: FlagType, fChoiceDefault :: Bool, fChoiceOptions :: WeightedPSQ [Weight] Bool (Tree d c) }
  | SChoice { sChoiceGoal :: QSN, sChoiceRevDeps :: RevDepMap, sChoiceInfo :: c, sChoiceWeak :: WeakOrTrivial, sChoiceOptions :: WeightedPSQ [Weight] Bool (Tree d c) }
  | GoalChoice { goalChoiceRevDeps :: RevDepMap, goalChoices :: {q:PSQ (Goal QPN) (Tree d c) | len (psqList q) > 0} }
  | Done { doneRevDeps :: RevDepMap, doneInfo :: d }
  | Fail { failConflicts :: ConflictSet, failReason :: FailReason }

data POption = POption { pOptionInstance :: I, pOptionLink :: Maybe PackagePath }

data TreeF d c a
  = PChoiceF { pChoiceGoalF :: QPN, pChoiceRevDepsF :: RevDepMap, pChoiceInfoF :: c, pChoiceOptionsF :: WeightedPSQ [Weight] POption a }
  | FChoiceF { fChoiceGoalF :: QFN, fChoiceRevDepsF :: RevDepMap, fChoiceInfoF :: c, fChoiceWeakF :: WeakOrTrivial, fChoiceTypeF :: FlagType, fChoiceDefaultF :: Bool, fChoiceOptionsF :: WeightedPSQ [Weight] Bool a }
  | SChoiceF { sChoiceGoalF :: QSN, sChoiceRevDepsF :: RevDepMap, sChoiceInfoF :: c, sChoiceWeakF :: WeakOrTrivial, sChoiceOptionsF :: WeightedPSQ [Weight] Bool a }
  | GoalChoiceF { goalChoiceRevDepsF :: RevDepMap, goalChoicesF :: {q:PSQ (Goal QPN) a | len (psqList q) > 0} }
  | DoneF { doneRevDepsF :: RevDepMap, doneInfoF :: d }
  | FailF { failConflictsF :: ConflictSet, failReasonF :: FailReason }

@-}
