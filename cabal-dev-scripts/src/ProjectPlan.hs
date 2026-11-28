{-# LANGUAGE OverloadedStrings #-}

-- | The local packages of a cabal project, as cabal sees them.
--
-- Whenever cabal plans a build it writes @plan.json@ into the cache of its
-- build directory. That file is cabal's interface for other tools: it lists
-- every unit of the plan, and for the units of local packages where their
-- source is and where they are built. Reading it lets a tool leave it to
-- cabal, and so to the project file, to say which packages there are.
--
-- This reads only what is needed to find the libraries of local packages. The
-- @cabal-plan@ package reads all of it.
module ProjectPlan
  ( Plan (..)
  , LocalLibrary (..)
  , libraryName
  , readPlan
  ) where

import Control.Monad (join)
import Data.Aeson (Value, eitherDecodeFileStrict)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Object, Parser, parseEither, withObject, (.:), (.:?))
import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import System.FilePath ((</>))

data Plan = Plan
  { planCompiler :: String
  -- ^ The compiler the plan is for, such as @ghc-9.14.1@.
  , planCompilerAbi :: Maybe String
  -- ^ What tells apart compilers of the same version that can't share what
  -- they build.
  , planLibraries :: Map String LocalLibrary
  -- ^ The libraries of the local packages, by 'libraryName'. That is the
  -- main library of each package that has one, and its sublibraries.
  }

data LocalLibrary = LocalLibrary
  { libPackage :: String
  , libSublibrary :: Maybe String
  -- ^ The name of a sublibrary, or nothing for the main library.
  , libSource :: FilePath
  -- ^ The directory of the package.
  , libDist :: FilePath
  -- ^ The directory the library is built in.
  }

-- | The name of a library as cabal writes it: @package@ for a main library
-- and @package:sublibrary@ for a sublibrary.
libraryName :: String -> Maybe String -> String
libraryName package = maybe package ((package ++ ":") ++)

-- | Read the plan from a build directory, after cabal has planned a build
-- there.
readPlan :: FilePath -> IO (Either String Plan)
readPlan builddir = (parseEither plan =<<) <$> eitherDecodeFileStrict file
  where
    file = builddir </> "cache" </> "plan.json"

plan :: Value -> Parser Plan
plan = withObject "plan" $ \o -> do
  compiler <- o .: "compiler-id"
  abi <- o .:? "compiler-abi"
  units <- o .: "install-plan"
  libraries <- concat <$> traverse localLibraries (units :: [Value])
  pure . Plan compiler abi $ Map.fromList [(libraryName (libPackage l) (libSublibrary l), l) | l <- libraries]

-- | The libraries of a unit of the plan, if it is of a local package.
--
-- A package is built either one component to a unit, each with a
-- @component-name@, or as a whole, with its @components@ in one unit. A
-- library component is named @lib@ when it is the main library and
-- @lib:name@ when it is a sublibrary.
localLibraries :: Value -> Parser [LocalLibrary]
localLibraries = withObject "unit" $ \o -> do
  name <- o .: "pkg-name"
  style <- o .:? "style"
  source <- fmap join . traverse localSource =<< o .:? "pkg-src"
  dist <- o .:? "dist-dir"
  component <- o .:? "component-name"
  components <- o .:? "components"
  let names = maybe [] pure component ++ maybe [] (map Key.toString . KeyMap.keys) (components :: Maybe Object)
  pure $ case (style, source, dist) of
    (Just ("local" :: String), Just dir, Just built) ->
      [LocalLibrary name sublibrary dir built | sublibrary <- mapMaybe library names]
    _ -> []
  where
    library "lib" = Just Nothing
    library component = Just <$> stripPrefix "lib:" component

-- | The directory of a package whose source is local, and not from a
-- repository or an archive.
localSource :: Value -> Parser (Maybe FilePath)
localSource = withObject "pkg-src" $ \o -> do
  kind <- o .: "type"
  if kind == ("local" :: String) then Just <$> o .: "path" else pure Nothing
