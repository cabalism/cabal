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
  , readPlan
  ) where

import Control.Monad (join)
import Data.Aeson (Value, eitherDecodeFileStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Object, Parser, parseEither, withObject, (.:), (.:?))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import System.FilePath ((</>))

data Plan = Plan
  { planCompiler :: String
  -- ^ The compiler the plan is for, such as @ghc-9.14.1@.
  , planLibraries :: Map String LocalLibrary
  -- ^ The main library of each local package that has one, by package name.
  }

data LocalLibrary = LocalLibrary
  { libSource :: FilePath
  -- ^ The directory of the package.
  , libDist :: FilePath
  -- ^ The directory the library is built in.
  }

-- | Read the plan from a build directory, after cabal has planned a build
-- there.
readPlan :: FilePath -> IO (Either String Plan)
readPlan builddir = (parseEither plan =<<) <$> eitherDecodeFileStrict file
  where
    file = builddir </> "cache" </> "plan.json"

plan :: Value -> Parser Plan
plan = withObject "plan" $ \o -> do
  compiler <- o .: "compiler-id"
  units <- o .: "install-plan"
  libraries <- catMaybes <$> traverse localLibrary units
  pure $ Plan compiler (Map.fromList libraries)

-- | A unit of the plan, if it is the main library of a local package.
--
-- A package is built either one component to a unit, each with a
-- @component-name@, or as a whole, with its @components@ in one unit.
localLibrary :: Value -> Parser (Maybe (String, LocalLibrary))
localLibrary = withObject "unit" $ \o -> do
  name <- o .: "pkg-name"
  style <- o .:? "style"
  source <- fmap join . traverse localSource =<< o .:? "pkg-src"
  dist <- o .:? "dist-dir"
  component <- o .:? "component-name"
  components <- o .:? "components"
  let isLibrary =
        component == Just ("lib" :: String)
          || maybe False (KeyMap.member "lib") (components :: Maybe Object)
  pure $ case (style, source, dist) of
    (Just ("local" :: String), Just dir, Just built)
      | isLibrary -> Just (name, LocalLibrary dir built)
    _ -> Nothing

-- | The directory of a package whose source is local, and not from a
-- repository or an archive.
localSource :: Value -> Parser (Maybe FilePath)
localSource = withObject "pkg-src" $ \o -> do
  kind <- o .: "type"
  if kind == ("local" :: String) then Just <$> o .: "path" else pure Nothing
