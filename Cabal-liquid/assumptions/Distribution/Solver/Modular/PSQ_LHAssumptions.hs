{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | LiquidHaskell specifications of "Distribution.Solver.Modular.PSQ" for
-- the modules that use it, restating what the module itself proves and
-- assumes, see the specifications there.  The verification of that module
-- is separate; here they are all trusted.
module Distribution.Solver.Modular.PSQ_LHAssumptions where

import Prelude hiding (filter, length, map, null, sequence, traverse)

import Distribution.Solver.Modular.PSQ

{-@

newtype PSQ k v = PSQ { psqList :: [(k, v)] }

assume toList :: q:PSQ k a -> {xs:[(k, a)] | xs == psqList q}
assume fromList :: xs:[(k, a)] -> {q:PSQ k a | psqList q == xs}
assume map :: (v1 -> v2) -> q:PSQ k v1 -> {r:PSQ k v2 | len (psqList r) == len (psqList q)}
assume mapKeys :: (k1 -> k2) -> q:PSQ k1 v -> {r:PSQ k2 v | len (psqList r) == len (psqList q)}
assume mapWithKey :: (k -> a -> b) -> q:PSQ k a -> {r:PSQ k b | len (psqList r) == len (psqList q)}
assume traverse :: Applicative f => (a -> f b) -> q:PSQ k a -> f ({r:PSQ k b | len (psqList r) == len (psqList q)})
assume sequence :: Applicative f => q:PSQ k (f a) -> f ({r:PSQ k a | len (psqList r) == len (psqList q)})
assume cons :: k -> a -> q:PSQ k a -> {r:PSQ k a | len (psqList r) == len (psqList q) + 1}
assume snoc :: q:PSQ k a -> k -> a -> {r:PSQ k a | len (psqList r) == len (psqList q) + 1}
assume casePSQ :: q:PSQ k a -> r -> (k -> a -> {rest:PSQ k a | len (psqList rest) == len (psqList q) - 1} -> r) -> r
assume sortBy :: (a -> a -> Ordering) -> q:PSQ k a -> {r:PSQ k a | len (psqList r) == len (psqList q)}
assume sortByKeys :: (k -> k -> Ordering) -> q:PSQ k a -> {r:PSQ k a | len (psqList r) == len (psqList q)}
assume maximumBy :: (k -> Int) -> {q:PSQ k a | len (psqList q) > 0} -> (k, a)
assume minimumBy :: (a -> Int) -> {q:PSQ k a | len (psqList q) > 0} -> {r:PSQ k a | len (psqList r) == 1}
assume prefer :: (a -> Bool) -> q:PSQ k a -> {r:PSQ k a | len (psqList r) == len (psqList q)}
assume preferByKeys :: (k -> Bool) -> q:PSQ k a -> {r:PSQ k a | len (psqList r) == len (psqList q)}
assume filterIfAny :: (a -> Bool) -> q:PSQ k a -> {r:PSQ k a | len (psqList r) <= len (psqList q) && (len (psqList q) > 0 => len (psqList r) > 0)}
assume filterIfAnyByKeys :: (k -> Bool) -> q:PSQ k a -> {r:PSQ k a | len (psqList r) <= len (psqList q) && (len (psqList q) > 0 => len (psqList r) > 0)}
assume filterKeys :: (k -> Bool) -> q:PSQ k a -> {r:PSQ k a | len (psqList r) <= len (psqList q)}
assume filter :: (a -> Bool) -> q:PSQ k a -> {r:PSQ k a | len (psqList r) <= len (psqList q)}
assume length :: q:PSQ k a -> {n:Int | n == len (psqList q)}
assume null :: q:PSQ k a -> {b:Bool | b <=> len (psqList q) == 0}
assume isZeroOrOne :: q:PSQ k a -> {b:Bool | b <=> len (psqList q) <= 1}
assume firstOnly :: q:PSQ k a -> {r:PSQ k a | len (psqList r) <= 1 && (len (psqList q) > 0 => len (psqList r) == 1)}
assume union :: q:PSQ k a -> q':PSQ k a -> {r:PSQ k a | len (psqList r) == len (psqList q) + len (psqList q')}

@-}
