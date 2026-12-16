module Distribution.Compat.NonEmptySet
  ( NonEmptySet

    -- * Construction
  , singleton

    -- * Insertion
  , insert

    -- * Deletion
  , delete
  , filter

    -- * Conversions
  , toNonEmpty
  , fromNonEmpty
  , toList
  , toSet

    -- * Query
  , member

    -- * Map
  , map
  ) where

import Prelude (Bool (..), Eq, Maybe (..), Ord (..), Read, Show (..), String, error, otherwise, return, showParen, showString, ($), (++), (.))

import Control.Applicative (empty)
import Control.DeepSeq (NFData (..))
import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
-- Imported for LiquidHaskell's isJust and fromJust measures, which it only
-- loads for modules that import Data.Maybe.
import Data.Maybe ()
import Data.Semigroup (Semigroup (..))

import qualified Data.Foldable as F
import qualified Data.Set as Set

import Distribution.Compat.Binary (Binary (..))
import Distribution.Utils.Structured

-- | @since 3.4.0.0
newtype NonEmptySet a = NES (Set.Set a)
  deriving (Eq, Ord, Data, Read)

-- The @{-\@ ... \@-}@ comments are LiquidHaskell specifications, checked by
-- building the Cabal-liquid package, see @cabal.liquid.project@, and inert
-- otherwise.  The set inside is never empty, so 'toNonEmpty' cannot reach
-- 'panic', and each operation is described by the set it returns, reached
-- through the field @nesSet@ in the logic.  The operations read the set
-- through 'toSet', whose specification is assumed, see the comment there.
{-@ newtype NonEmptySet a = NES { nesSet :: {s:Set.Set a | not (Set_emp s)} } @-}
{-@ invariant {v:NonEmptySet a | not (Set_emp (nesSet v))} @-}

-- LiquidHaskell has no specification for 'Set.map'.
{-@ assume Set.map :: Ord b => (a -> b) -> s:Set.Set a -> {v:Set.Set b | Set_emp v <=> Set_emp s} @-}

-------------------------------------------------------------------------------
-- Instances
-------------------------------------------------------------------------------

instance Show a => Show (NonEmptySet a) where
  showsPrec d s =
    showParen (d > 10) $
      showString "fromNonEmpty "
        . showsPrec 11 (toNonEmpty s)

instance Binary a => Binary (NonEmptySet a) where
  put (NES s) = put s
  get = do
    xs <- get
    if Set.null xs
      then empty
      else return (NES xs)

instance Structured a => Structured (NonEmptySet a) where
  structure = containerStructure

instance NFData a => NFData (NonEmptySet a) where
  rnf (NES x) = rnf x

-- | Note: there aren't @Monoid@ instance.
instance Ord a => Semigroup (NonEmptySet a) where
  NES x <> NES y = NES (Set.union x y)

instance F.Foldable NonEmptySet where
  foldMap f (NES s) = F.foldMap f s
  foldr f z (NES s) = F.foldr f z s
  toList = toList
  null _ = False
  length (NES s) = F.length s

-------------------------------------------------------------------------------
-- Constructors
-------------------------------------------------------------------------------

{-@ singleton :: x:a -> {v:NonEmptySet a | nesSet v == Set_sng x} @-}
singleton :: a -> NonEmptySet a
singleton = NES . Set.singleton

-------------------------------------------------------------------------------
-- Insertion
-------------------------------------------------------------------------------

{-@ insert :: Ord a => x:a -> s:NonEmptySet a -> {v:NonEmptySet a | nesSet v == Set_cup (nesSet s) (Set_sng x)} @-}
insert :: Ord a => a -> NonEmptySet a -> NonEmptySet a
insert x s = NES (Set.insert x (toSet s))

-------------------------------------------------------------------------------
-- Deletion
-------------------------------------------------------------------------------

-- | The set without the element, or 'Nothing' when that would be empty.
{-@ delete
      :: Ord a
      => x:a
      -> s:NonEmptySet a
      -> {v:Maybe (NonEmptySet a) |
            (isJust v <=> not (Set_emp (Set_dif (nesSet s) (Set_sng x))))
              && (isJust v => nesSet (fromJust v) == Set_dif (nesSet s) (Set_sng x))}
  @-}
delete :: Ord a => a -> NonEmptySet a -> Maybe (NonEmptySet a)
delete x s
  | Set.null res = Nothing
  | otherwise = Just (NES res)
  where
    res = Set.delete x (toSet s)

-- Assumed: LiquidHaskell has no specification for 'Set.filter', and one
-- written here for it would be taken for this module's 'filter'.
{-@ assume filter :: (a -> Bool) -> s:NonEmptySet a -> {v:Set.Set a | Set_sub v (nesSet s)} @-}
filter :: (a -> Bool) -> NonEmptySet a -> Set.Set a
filter predicate (NES set) = Set.filter predicate set

-------------------------------------------------------------------------------
-- Conversions
-------------------------------------------------------------------------------

fromNonEmpty :: Ord a => NonEmpty a -> NonEmptySet a
fromNonEmpty (x :| xs) = NES (Set.fromList (x : xs))

-- The empty case cannot happen, which LiquidHaskell checks through the
-- precondition of 'panic'.
toNonEmpty :: NonEmptySet a -> NonEmpty a
toNonEmpty s = case Set.toList (toSet s) of
  [] -> panic "toNonEmpty"
  x : xs -> x :| xs

-- Going through 'toSet' rather than matching on 'NES' lets LiquidHaskell
-- relate the result to the set inside, see 'toSet'.
{-@ toList :: s:NonEmptySet a -> {xs:[a] | Set.listElts xs == nesSet s} @-}
toList :: NonEmptySet a -> [a]
toList = Set.toList . toSet

-- Assumed: matching on the constructor of a newtype with a type parameter
-- tells LiquidHaskell that the set is not empty but not that it is the set
-- inside the argument (liquidhaskell issue 2766), so that fact is trusted
-- here, once, and every other operation reaches the set through 'toSet'.
{-@ assume toSet :: s:NonEmptySet a -> {v:Set.Set a | v == nesSet s && not (Set_emp v)} @-}
toSet :: NonEmptySet a -> Set.Set a
toSet (NES s) = s

-------------------------------------------------------------------------------
-- Query
-------------------------------------------------------------------------------

{-@ member :: Ord a => x:a -> s:NonEmptySet a -> {v:Bool | v <=> Set_mem x (nesSet s)} @-}
member :: Ord a => a -> NonEmptySet a -> Bool
member x = Set.member x . toSet

-------------------------------------------------------------------------------
-- Map
-------------------------------------------------------------------------------

map
  :: Ord b
  => (a -> b)
  -> NonEmptySet a
  -> NonEmptySet b
map f = NES . Set.map f . toSet

-------------------------------------------------------------------------------
-- Internal
-------------------------------------------------------------------------------

{-@ panic :: {msg:String | false} -> a @-}
panic :: String -> a
panic msg = error $ "NonEmptySet invariant violated: " ++ msg
