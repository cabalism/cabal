{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell assumptions about "Distribution.Solver.Modular.LabeledGraph",
-- which is not verified itself since the plugin has no model of arrays.
-- A graph built from edges keeps the keys it was given: whatever holds of
-- every key in the input holds of the key each vertex carries, and the
-- lookup of such a key finds a vertex.
module Distribution.Solver.Modular.LabeledGraph_LHAssumptions where

import Data.Maybe_LHAssumptions ()
import Distribution.Solver.Modular.LabeledGraph

{-@

assume graphFromEdges :: forall <p :: key -> Bool>. Ord key => [(node, key<p>, [(edge, key)])] -> (Graph edge, Vertex -> (node, key<p>, [(edge, key)]), key<p> -> {v:Maybe Vertex | isJust v})

@-}
