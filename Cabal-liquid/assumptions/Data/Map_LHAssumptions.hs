{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell assumptions about "Data.Map", as far as the pilot needs
-- them.  A map is modelled by the set of its keys alone; nothing is said
-- about the values, whose refinements pass through the polymorphic types.
-- "Data.Map.Strict_LHAssumptions" repeats the ones it needs, because the
-- plugin finds a companion by the name of the module imported.
module Data.Map_LHAssumptions where

import Prelude hiding (lookup, map, filter)
import Data.Map
import Data.Maybe_LHAssumptions ()
import qualified Data.Set as Set

{-@

measure keySet :: Map k v -> Set.Set k

assume empty :: {m:Map k v | Set_emp (keySet m)}
assume singleton :: key:k -> v -> {m:Map k v | keySet m == Set_sng key}
assume insert :: Ord k => key:k -> v -> m:Map k v -> {r:Map k v | keySet r == Set_cup (Set_sng key) (keySet m)}
assume insertWith :: Ord k => (v -> v -> v) -> key:k -> v -> m:Map k v -> {r:Map k v | keySet r == Set_cup (Set_sng key) (keySet m)}
assume delete :: Ord k => key:k -> m:Map k v -> {r:Map k v | keySet r == Set_dif (keySet m) (Set_sng key)}
assume update :: Ord k => (v -> Maybe v) -> key:k -> m:Map k v -> {r:Map k v | Set_sub (keySet r) (keySet m)}
assume unionWith :: Ord k => (v -> v -> v) -> a:Map k v -> b:Map k v -> {r:Map k v | keySet r == Set_cup (keySet a) (keySet b)}
assume unionWithKey :: Ord k => (k -> v -> v -> v) -> a:Map k v -> b:Map k v -> {r:Map k v | keySet r == Set_cup (keySet a) (keySet b)}
assume map :: (a -> b) -> m:Map k a -> {r:Map k b | keySet r == keySet m}
assume fromListWith :: Ord k => (v -> v -> v) -> [(k, v)] -> Map k v
assume member :: Ord k => key:k -> m:Map k v -> {b:Bool | b <=> Set_mem key (keySet m)}
assume lookup :: Ord k => key:k -> m:Map k v -> {o:Maybe v | isJust o <=> Set_mem key (keySet m)}
assume findWithDefault :: Ord k => v -> k -> Map k v -> v
assume keysSet :: m:Map k v -> {s:Set.Set k | s == keySet m}
assume keys :: m:Map k v -> {l:[k] | Set.listElts l == keySet m}
assume elems :: Map k v -> [v]
assume toList :: m:Map k v -> [({key:k | Set_mem key (keySet m)}, v)]
assume (!) :: Ord k => m:Map k v -> {key:k | Set_mem key (keySet m)} -> v
assume size :: m:Map k v -> {n:Int | n >= 0}

@-}
