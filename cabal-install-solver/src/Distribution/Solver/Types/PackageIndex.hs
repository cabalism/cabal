-- |
-- Module      :  Distribution.Solver.Types.PackageIndex
-- Copyright   :  (c) David Himmelstrup 2005,
--                    Bjorn Bringert 2007,
--                    Duncan Coutts 2008
--
-- Maintainer  :  cabal-devel@haskell.org
-- Portability :  portable
--
-- An index of packages.
--
module Distribution.Solver.Types.PackageIndex (
  -- * Package index data type
  PackageIndex,

  -- * Creating an index
  fromList,

  -- * Updates
  merge,
  override,
  OverrideOrMerge(..),
  overrideOrMerge,
  insert,
  deletePackageName,
  deletePackageId,
  deleteDependency,

  -- * Queries

  -- ** Precise lookups
  elemByPackageId,
  elemByPackageName,
  lookupPackageName,
  lookupPackageId,
  lookupDependency,

  -- ** Case-insensitive searches
  searchByName,
  SearchResult(..),
  searchByNameSubstring,
  searchWithPredicate,

  -- ** Bulk queries
  allPackages,
  allPackagesByName,
  ) where

import Prelude ()
import Distribution.Solver.Compat.Prelude hiding (lookup)

import qualified Data.Map as Map
import Data.List (isInfixOf)
import qualified Data.List.NonEmpty as NE

import Distribution.Client.Utils.Assertion ( expensiveAssert )
import Distribution.Package
         ( PackageName, unPackageName, PackageIdentifier(..)
         , Package(..), packageName, packageVersion )
import Distribution.Version
         ( VersionRange, withinRange )
import Distribution.Simple.Utils
         ( lowercase )

import qualified Prelude (foldr1)

-- The @{-\@ ... \@-}@ comments are LiquidHaskell specifications, checked by
-- building the Cabal-liquid package, see @cabal.liquid.project@, and inert
-- otherwise.  They state the part of 'invariant' that does not mention the
-- key: every bucket is non-empty and strictly ascending by package
-- identifier, as the type of the map inside the index.  The order is that
-- of 'comparePkgId', assumed to agree with a rank of each package in the
-- logic, since the logic cannot compare identifiers itself.  The sort and
-- the deduplication in 'fixBucket' are assumed to produce such a bucket;
-- everything else that builds a bucket is checked.

-- | The rank of a package in the order of its identifier, known to the
-- logic alone.
{-@ measure pkgKey :: a -> Int @-}

-- | A list of packages strictly ascending by identifier, and a non-empty
-- one, which is what the index holds.
{-@ type Sorted a = [a]<{\x y -> pkgKey x < pkgKey y}> @-}
{-@ type Bucket a = {l:Sorted a | len l > 0} @-}

-- | Compare two packages by identifier.  The recursions that keep buckets
-- sorted take this as an argument rather than a 'Package' constraint: a
-- recursive function with a class constraint recurses through a local
-- binding GHC makes for it, whose type LiquidHaskell infers without the
-- order, and the check fails.
{-@ assume comparePkgId :: x:pkg -> y:pkg -> PkgOrdering x y @-}
comparePkgId :: Package pkg => pkg -> pkg -> Ordering
comparePkgId x y = compare (packageId x) (packageId y)

-- | The result of comparing two packages by identifier.
{-@ type PkgOrdering X Y = {o:Ordering | (o == LT <=> pkgKey X < pkgKey Y) && (o == EQ <=> pkgKey X == pkgKey Y) && (o == GT <=> pkgKey X > pkgKey Y)} @-}

-- What the library's filter does to the order of a list.
{-@ assume filter :: forall <p :: a -> a -> Bool>. (a -> Bool) -> xs:[a]<p> -> {v:[a]<p> | len v <= len xs} @-}

-- | The collection of information about packages from one or more 'PackageDB's.
--
-- It can be searched efficiently by package name and version.
--
{-@ data PackageIndex pkg = PackageIndex { indexBuckets :: Map PackageName (Bucket pkg) } @-}
newtype PackageIndex pkg = PackageIndex
  -- This index package names to all the package records matching that package
  -- name case-sensitively. It includes all versions.
  --
  -- This allows us to find all versions satisfying a dependency.
  -- Most queries are a map lookup followed by a linear scan of the bucket.
  --
  (Map PackageName [pkg])

  deriving (Eq, Show, Read, Functor, Generic)
--FIXME: the Functor instance here relies on no package id changes

instance Package pkg => Semigroup (PackageIndex pkg) where
  (<>) = merge

instance Package pkg => Monoid (PackageIndex pkg) where
  mempty  = PackageIndex Map.empty
  --save one (<>) with empty in the common case:
  mconcat [] = mempty
  mconcat xs@(_ : _) = Prelude.foldr1 (<>) xs

instance Binary pkg => Binary (PackageIndex pkg)

invariant :: Package pkg => PackageIndex pkg -> Bool
invariant (PackageIndex m) = all (uncurry goodBucket) (Map.toList m)
  where
    goodBucket _    [] = False
    goodBucket name (pkg0:pkgs0) = check (packageId pkg0) pkgs0
      where
        check pkgid []          = packageName pkgid == name
        check pkgid (pkg':pkgs) = packageName pkgid == name
                               && pkgid < pkgid'
                               && check pkgid' pkgs
          where pkgid' = packageId pkg'

--
-- * Internal helpers
--

{-@ mkPackageIndex :: Map PackageName (Bucket pkg) -> PackageIndex pkg @-}
mkPackageIndex :: Package pkg => Map PackageName [pkg] -> PackageIndex pkg
mkPackageIndex index = expensiveAssert (invariant (PackageIndex index))
                                         (PackageIndex index)

-- Trusted: LiquidHaskell would otherwise require every call to be
-- unreachable, which the comprehension in 'lookupPackageId' cannot show.
{-@ ignore internalError @-}
{-@ assume internalError :: String -> a @-}
internalError :: String -> a
internalError name = error ("PackageIndex." ++ name ++ ": internal error")

-- | Lookup a name in the index to get all packages that match that name
-- case-sensitively.
--
lookup :: PackageIndex pkg -> PackageName -> [pkg]
lookup (PackageIndex m) name = Map.findWithDefault [] name m

--
-- * Construction
--

-- | Build an index out of a bunch of packages.
--
-- If there are duplicates, later ones mask earlier ones.
--
fromList :: Package pkg => [pkg] -> PackageIndex pkg
fromList pkgs = mkPackageIndex
              . Map.map fixBucket
              . Map.fromListWith (++)
              $ [ (packageName pkg, [pkg])
                | pkg <- pkgs ]

-- | Sort a bucket and drop the duplicates.  Assumed, as the sort cannot be
-- stated to LiquidHaskell, to give a bucket when given a non-empty list.
{-@ assume fixBucket :: {l:[pkg] | len l > 0} -> Bucket pkg @-}
fixBucket :: Package pkg => [pkg] -> [pkg]
fixBucket = -- out of groups of duplicates, later ones mask earlier ones
            -- but Map.fromListWith (++) constructs groups in reverse order
            map NE.head
            -- Eq instance for PackageIdentifier is wrong, so use Ord:
          . NE.groupBy (\a b -> EQ == comparing packageId a b)
            -- relies on sortBy being a stable sort so we
            -- can pick consistently among duplicates
          . sortBy (comparing packageId)

--
-- * Updates
--

-- | Merge two indexes.
--
-- Packages from the second mask packages of the same exact name
-- (case-sensitively) from the first.
--
merge :: Package pkg => PackageIndex pkg -> PackageIndex pkg -> PackageIndex pkg
merge i1@(PackageIndex m1) i2@(PackageIndex m2) =
  expensiveAssert (invariant i1 && invariant i2) $
    mkPackageIndex (Map.unionWith (mergeBuckets comparePkgId) m1 m2)


-- | Elements in the second list mask those in the first.
{-@ mergeBuckets :: (x:pkg -> y:pkg -> PkgOrdering x y) -> xs:Sorted pkg -> ys:Sorted pkg
      -> {v:Sorted pkg | len v >= len xs && len v >= len ys} / [len xs + len ys] @-}
mergeBuckets :: (pkg -> pkg -> Ordering) -> [pkg] -> [pkg] -> [pkg]
mergeBuckets _   []     ys     = ys
mergeBuckets _   xs     []     = xs
-- The lists are rebuilt from their parts at the recursive calls, rather
-- than passed on as bound by the patterns, so that LiquidHaskell can see
-- that every element of each lies beyond the one taken.
mergeBuckets cmp (x:xs') (y:ys') =
      case cmp x y of
        GT -> y : mergeBuckets cmp (x:xs') ys'
        EQ -> y : mergeBuckets cmp xs' ys'
        LT -> x : mergeBuckets cmp xs' (y:ys')

-- | Override-merge of two indexes.
--
-- Packages from the second mask packages of the same exact name
-- (case-sensitively) from the first.
--
override :: Package pkg => PackageIndex pkg -> PackageIndex pkg -> PackageIndex pkg
override i1@(PackageIndex m1) i2@(PackageIndex m2) =
  expensiveAssert (invariant i1 && invariant i2) $
    mkPackageIndex (Map.unionWith (\_l r -> r) m1 m2)

data OverrideOrMerge = Override | Merge
  deriving (Eq, Show)

-- | Combined override-or-merge of two indexes.
--
-- For any package, either 'override' or 'merge' the packages from the second
-- index into the first based on the supplied predicate.
--
overrideOrMerge ::
     Package pkg
  => (PackageName -> OverrideOrMerge)
  -> PackageIndex pkg
  -> PackageIndex pkg
  -> PackageIndex pkg
overrideOrMerge strategy i1@(PackageIndex m1) i2@(PackageIndex m2) =
  expensiveAssert (invariant i1 && invariant i2) $
    mkPackageIndex (Map.unionWithKey overridePkg m1 m2)
  where
    overridePkg name l r = case strategy name of
      Override -> r
      Merge -> mergeBuckets comparePkgId l r

-- | Inserts a single package into the index.
--
-- This is equivalent to (but slightly quicker than) using '(<>)' or
-- 'merge' with a singleton index.
--
insert :: Package pkg => pkg -> PackageIndex pkg -> PackageIndex pkg
insert pkg (PackageIndex index) = mkPackageIndex $
  Map.insertWith (\_ -> insertNoDup comparePkgId pkg) (packageName pkg) [pkg] index

-- | Insert a package into a bucket, replacing the package of the same
-- identifier if there is one.  A top-level function taking the package,
-- rather than a local one closing over it, so that LiquidHaskell can see at
-- the recursive call that the package lies beyond the one passed over.
{-@ insertNoDup :: (x:pkg -> y:pkg -> PkgOrdering x y) -> pkg -> Sorted pkg -> Bucket pkg @-}
insertNoDup :: (pkg -> pkg -> Ordering) -> pkg -> [pkg] -> [pkg]
insertNoDup _   pkg []           = [pkg]
insertNoDup cmp pkg (pkg':pkgs') = case cmp pkg pkg' of
  LT -> pkg  : pkg' : pkgs'
  EQ -> pkg  : pkgs'
  GT -> pkg' : insertNoDup cmp pkg pkgs'

-- | Internal delete helper.
--
delete :: Package pkg => PackageName -> (pkg -> Bool) -> PackageIndex pkg
       -> PackageIndex pkg
delete name p (PackageIndex index) = mkPackageIndex $
  Map.update filterBucket name index
  where
    filterBucket = deleteEmptyBucket
                 . filter (not . p)
    deleteEmptyBucket []                = Nothing
    deleteEmptyBucket remaining@(_ : _) = Just remaining

-- | Removes a single package from the index.
--
deletePackageId :: Package pkg => PackageIdentifier -> PackageIndex pkg
                -> PackageIndex pkg
deletePackageId pkgid =
  delete (packageName pkgid) (\pkg -> packageId pkg == pkgid)

-- | Removes all packages with this (case-sensitive) name from the index.
--
deletePackageName :: Package pkg => PackageName -> PackageIndex pkg
                  -> PackageIndex pkg
deletePackageName name =
  delete name (\pkg -> packageName pkg == name)

-- | Removes all packages satisfying this dependency from the index.
deleteDependency :: Package pkg
                 => PackageName -> VersionRange -> PackageIndex pkg
                 -> PackageIndex pkg
deleteDependency name versionRange =
  delete name (\pkg -> packageVersion pkg `withinRange` versionRange)

--
-- * Bulk queries
--

-- | Get all the packages from the index.
--
allPackages :: PackageIndex pkg -> [pkg]
allPackages (PackageIndex m) = concat (Map.elems m)

-- | Get all the packages from the index.
--
-- They are grouped by package name, case-sensitively.
--
allPackagesByName :: PackageIndex pkg -> [[pkg]]
allPackagesByName (PackageIndex m) = Map.elems m

--
-- * Lookups
--

elemByPackageId :: Package pkg => PackageIndex pkg -> PackageIdentifier -> Bool
elemByPackageId index = isJust . lookupPackageId index

elemByPackageName :: Package pkg => PackageIndex pkg -> PackageName -> Bool
elemByPackageName index = not . null . lookupPackageName index


-- | Does a lookup by package id (name & version).
--
-- Since multiple package DBs mask each other case-sensitively by package name,
-- then we get back at most one package.
--
lookupPackageId :: Package pkg => PackageIndex pkg -> PackageIdentifier
                -> Maybe pkg
lookupPackageId index pkgid =
  case [ pkg | pkg <- lookup index (packageName pkgid)
             , packageId pkg == pkgid ] of
    []    -> Nothing
    [pkg] -> Just pkg
    _     -> internalError "lookupPackageIdentifier"

-- | Does a case-sensitive search by package name.
--
lookupPackageName :: Package pkg => PackageIndex pkg -> PackageName -> [pkg]
lookupPackageName index name =
  [ pkg | pkg <- lookup index name
        , packageName pkg == name ]

-- | Does a case-sensitive search by package name and a range of versions.
--
-- We get back any number of versions of the specified package name, all
-- satisfying the version range constraint.
--
lookupDependency :: Package pkg
                 => PackageIndex pkg
                 -> PackageName -> VersionRange
                 -> [pkg]
lookupDependency index name versionRange =
  [ pkg | pkg <- lookup index name
        , packageName pkg == name
        , packageVersion pkg `withinRange` versionRange ]

--
-- * Case insensitive name lookups
--

-- | Does a case-insensitive search by package name.
--
-- If there is only one package that compares case-insensitively to this name
-- then the search is unambiguous and we get back all versions of that package.
-- If several match case-insensitively but one matches exactly then it is also
-- unambiguous.
--
-- If however several match case-insensitively and none match exactly then we
-- have an ambiguous result, and we get back all the versions of all the
-- packages. The list of ambiguous results is split by exact package name. So
-- it is a non-empty list of non-empty lists.
--
searchByName :: PackageIndex pkg
             -> String -> [(PackageName, [pkg])]
searchByName (PackageIndex m) name =
    [ pkgs
    | pkgs@(pname,_) <- Map.toList m
    , lowercase (unPackageName pname) == lname ]
  where
    lname = lowercase name

data SearchResult a = None | Unambiguous a | Ambiguous [a]

-- | Does a case-insensitive substring search by package name.
--
-- That is, all packages that contain the given string in their name.
--
searchByNameSubstring :: PackageIndex pkg
                      -> String -> [(PackageName, [pkg])]
searchByNameSubstring index searchterm =
    searchWithPredicate index (\n -> lsearchterm `isInfixOf` lowercase n)
  where lsearchterm = lowercase searchterm

searchWithPredicate :: PackageIndex pkg
                    -> (String -> Bool) -> [(PackageName, [pkg])]
searchWithPredicate (PackageIndex m) predicate =
    [ pkgs
    | pkgs@(pname, _) <- Map.toList m
    , predicate (unPackageName pname)
    ]
