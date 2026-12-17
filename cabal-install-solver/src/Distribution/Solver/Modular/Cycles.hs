{-# LANGUAGE TypeFamilies #-}
module Distribution.Solver.Modular.Cycles (
    detectCyclesPhase
  ) where

import Prelude hiding (cycle)
import qualified Data.Map as M
import qualified Data.Set as S

import qualified Distribution.Compat.Graph as G
import Distribution.Simple.Utils (ordNub)
import Distribution.Solver.Modular.Dependency
import Distribution.Solver.Modular.Flag
import Distribution.Solver.Modular.Tree
import qualified Distribution.Solver.Modular.ConflictSet as CS
import qualified Distribution.Solver.Modular.PSQ as P
import Distribution.Solver.Types.ComponentDeps (Component)
import Distribution.Solver.Types.PackagePath

-- | Find and reject any nodes with cyclic dependencies
--
-- The @{-\@ ... \@-}@ comments are LiquidHaskell specifications, checked by
-- building the Cabal-liquid package, see @cabal.liquid.project@, and inert
-- otherwise.  The traversal recurses through the maps over the queues,
-- where LiquidHaskell cannot see a decreasing argument, so it is not
-- checked for termination.  Only check children of choice nodes.
{-@ lazy detectCyclesPhase @-}
detectCyclesPhase :: Tree d c -> Tree d c
detectCyclesPhase (PChoice qpn rdm gr                         cs) =
    PChoice qpn rdm gr     $ fmap (checkChild qpn . detectCyclesPhase) cs
detectCyclesPhase (FChoice qfn@(FN qpn _) rdm gr w m d cs) =
    FChoice qfn rdm gr w m d $ fmap (checkChild qpn . detectCyclesPhase) cs
detectCyclesPhase (SChoice qsn@(SN qpn _) rdm gr w     cs) =
    SChoice qsn rdm gr w   $ fmap (checkChild qpn . detectCyclesPhase) cs
detectCyclesPhase (GoalChoice rdm cs) = GoalChoice rdm (P.map detectCyclesPhase cs)
detectCyclesPhase x@(Fail _ _) = x
detectCyclesPhase x@(Done _ _) = x

{-@ checkChild :: QPN -> Tree d c -> Tree d c @-}
checkChild :: QPN -> Tree d c -> Tree d c
checkChild qpn x@(PChoice _  rdm _       _) = failIfCycle qpn rdm x
checkChild qpn x@(FChoice _  rdm _ _ _ _ _) = failIfCycle qpn rdm x
checkChild qpn x@(SChoice _  rdm _ _     _) = failIfCycle qpn rdm x
checkChild qpn x@(GoalChoice rdm         _) = failIfCycle qpn rdm x
checkChild _   x@(Fail _ _)                 = x
checkChild qpn x@(Done       rdm _)         = failIfCycle qpn rdm x

{-@ failIfCycle :: QPN -> RevDepMap -> Tree d c -> Tree d c @-}
failIfCycle :: QPN -> RevDepMap -> Tree d c -> Tree d c
failIfCycle qpn rdm x =
  case findCycles qpn rdm of
    Nothing     -> x
    Just relSet -> Fail relSet CyclicDependencies

-- | Given the reverse dependency map from a node in the tree, check
-- if the solution is cyclic. If it is, return the conflict set containing
-- all decisions that could potentially break the cycle.
--
-- TODO: The conflict set should also contain flag and stanza variables.
{-@ findCycles :: QPN -> RevDepMap -> Maybe ConflictSet @-}
findCycles :: QPN -> RevDepMap -> Maybe ConflictSet
findCycles pkg rdm =
    -- This function has two parts: a faster cycle check that is called at every
    -- step and a slower calculation of the conflict set.
    --
    -- 'hasCycle' checks for cycles incrementally by only looking for cycles
    -- containing the current package, 'pkg'. It searches for cycles in the
    -- 'RevDepMap', which is the data structure used to store reverse
    -- dependencies in the search tree. We store the reverse dependencies in a
    -- map, because Data.Map is smaller and/or has better sharing than
    -- Distribution.Compat.Graph.
    --
    -- If there is a cycle, we call G.cycles to find a strongly connected
    -- component. Then we choose one cycle from the component to use for the
    -- conflict set. Choosing only one cycle can lead to a smaller conflict set,
    -- such as when a choice to enable testing introduces many cycles at once.
    -- In that case, all cycles contain the current package and are in one large
    -- strongly connected component.
    --
    if hasCycle
    then let scc :: G.Graph RevDepMapNode
             scc = case G.cycles $ revDepMapToGraph rdm of
                     []    -> findCyclesError "cannot find a strongly connected component"
                     c : _ -> G.fromDistinctList c

             next :: QPN -> QPN
             next p = case G.neighbors scc p of
                        Just (n : _) -> G.nodeKey n
                        _            -> findCyclesError "cannot find next node in the cycle"

             -- This function also assumes that all cycles contain 'pkg'.
             oneCycle :: [QPN]
             oneCycle = case iterate next pkg of
                          []     -> findCyclesError "empty cycle"
                          x : xs -> x : takeWhile (/= x) xs
         in Just $ CS.fromList $ map P oneCycle
    else Nothing
  where
    hasCycle :: Bool
    hasCycle = pkg `S.member` closure rdm (neighbors rdm pkg)

-- | The packages reachable from the given ones in the reverse dependency
-- map.  The search ends when it finds no new package, which LiquidHaskell
-- cannot see, so it is not checked for termination.
{-@ lazy closure @-}
closure :: RevDepMap -> [QPN] -> S.Set QPN
closure rdm = foldl go S.empty
  where
    go :: S.Set QPN -> QPN -> S.Set QPN
    go s x =
        if x `S.member` s
        then s
        else foldl go (S.insert x s) $ neighbors rdm x

{-@ neighbors :: RevDepMap -> QPN -> [QPN] @-}
neighbors :: RevDepMap -> QPN -> [QPN]
neighbors rdm x = case x `M.lookup` rdm of
                    Nothing -> findCyclesError "cannot find node"
                    Just xs -> map snd xs

-- | An internal error in the cycle search.  Assumed to have its plain
-- type, since LiquidHaskell takes a call of 'error' for unreachable, and
-- its body not checked.
{-@ ignore findCyclesError @-}
{-@ assume findCyclesError :: String -> a @-}
findCyclesError :: String -> a
findCyclesError = error . ("Distribution.Solver.Modular.Cycles.findCycles: " ++)

data RevDepMapNode = RevDepMapNode QPN [(Component, QPN)]

instance G.IsNode RevDepMapNode where
  type Key RevDepMapNode = QPN
  nodeKey (RevDepMapNode qpn _) = qpn
  nodeNeighbors (RevDepMapNode _ ns) = ordNub $ map snd ns

{-@ revDepMapToGraph :: RevDepMap -> G.Graph RevDepMapNode @-}
revDepMapToGraph :: RevDepMap -> G.Graph RevDepMapNode
revDepMapToGraph rdm = G.fromDistinctList
                       [RevDepMapNode qpn ns | (qpn, ns) <- M.toList rdm]
