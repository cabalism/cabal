{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell assumptions about "Data.Map.Strict", as far as the pilot
-- needs them.  A map is modelled by the set of its keys alone; nothing is
-- said about the values.
--
-- The measure @keySet@ is the one of "Data.Map_LHAssumptions".  A module
-- that imports both "Data.Map" and "Data.Map.Strict" loads both companions,
-- and the functions the two modules share are the same names, so their
-- assumptions must speak of one measure or the plugin takes one companion's
-- assumption for a name and the other's measure in the specifications.
module Data.Map.Strict_LHAssumptions where

import Prelude hiding (lookup)
import Data.Map.Strict
import Data.Map_LHAssumptions ()
import Data.Maybe_LHAssumptions ()
import qualified Data.Set as Set

{-@

assume empty :: {m:Map k v | Set_emp (keySet m)}
assume singleton :: key:k -> v -> {m:Map k v | keySet m == Set_sng key}
assume insert :: Ord k => key:k -> v -> m:Map k v -> {r:Map k v | keySet r == Set_cup (Set_sng key) (keySet m)}
assume delete :: Ord k => key:k -> m:Map k v -> {r:Map k v | keySet r == Set_dif (keySet m) (Set_sng key)}
assume unionWith :: Ord k => (v -> v -> v) -> a:Map k v -> b:Map k v -> {r:Map k v | keySet r == Set_cup (keySet a) (keySet b)}
assume member :: Ord k => key:k -> m:Map k v -> {b:Bool | b <=> Set_mem key (keySet m)}
assume lookup :: Ord k => key:k -> m:Map k v -> {o:Maybe v | isJust o <=> Set_mem key (keySet m)}
assume keysSet :: m:Map k v -> {s:Set.Set k | s == keySet m}
assume keys :: m:Map k v -> {l:[k] | Set.listElts l == keySet m}
assume size :: m:Map k v -> {n:Int | n >= 0}

@-}
