{-# LANGUAGE OverloadedStrings #-}

-- | Print what a cabal project is made of, as JSON, for other tools to read.
--
-- This is an external command of cabal: with the @cabal-metadata@ executable
-- on the path, @cabal metadata@ runs it. It stands in for a command that
-- cabal doesn't have, the way @cargo metadata@ is for cargo, so that a tool
-- needn't read cabal's plan or parse @.cabal@ files itself.
--
-- It says, for each local package of the project, where its source is and
-- which libraries it has, and for each library:
--
-- * whether it is the main library or a sublibrary, and if it is public,
--
-- * where it is built and where its Hoogle listing is written,
--
-- * its exposed modules, and
--
-- * its reexported modules, with the local library each is from when there
--   is one.
--
-- The packages and where they are come from the plan that cabal writes, so
-- it is cabal, and the project file, that says which there are. See
-- "ProjectPlan". The modules come from the @.cabal@ file of each package,
-- from every branch of its conditionals, as nothing cabal writes has them.
-- Components that aren't libraries are left out for now.
module Main (main) where

import Control.Monad (unless)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as BL
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.Pretty (prettyShow)
import Distribution.Types.GenericPackageDescription (condLibrary, condSubLibraries)
import Distribution.Types.Library qualified as Library
import Distribution.Types.LibraryVisibility (LibraryVisibility (..))
import Distribution.Types.ModuleReexport (ModuleReexport (..))
import Distribution.Types.PackageName (unPackageName)
import Distribution.Types.UnqualComponentName (unUnqualComponentName)
import Options.Applicative qualified as O
import ProjectPlan (LocalLibrary (..), Plan (..), libraryName, readPlan)
import System.Directory (doesFileExist, listDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), die)
import System.FilePath (takeExtension, (<.>), (</>))
import System.IO (stderr)
import System.Process

-------------------------------------------------------------------------------
-- Options
-------------------------------------------------------------------------------

data Options = Options
  { optBuildDir :: Maybe FilePath
  , optCompiler :: Maybe FilePath
  , optProjectFile :: Maybe FilePath
  , optCabalOptions :: [String]
  }

options :: O.Parser Options
options =
  Options
    <$> O.optional
      ( O.strOption $
          O.long "builddir"
            <> O.metavar "DIR"
            <> O.help "Build directory to describe, as for cabal"
      )
    <*> O.optional
      ( O.strOption $
          O.long "with-compiler"
            <> O.short 'w'
            <> O.metavar "GHC"
            <> O.help "Compiler to plan for, as for cabal"
      )
    <*> O.optional
      ( O.strOption $
          O.long "project-file"
            <> O.metavar "FILE"
            <> O.help "Project file to use, as for cabal"
      )
    <*> ( O.many . O.strOption $
            O.long "cabal-option"
              <> O.metavar "OPTION"
              <> O.help "Another option to plan with, can be repeated. Where a library is built depends on options such as -O0."
        )

-------------------------------------------------------------------------------
-- The libraries of a package
-------------------------------------------------------------------------------

-- | What the @.cabal@ file of a package says of one of its libraries.
data Described = Described
  { desPublic :: Bool
  , desExposed :: [String]
  , desReexports :: [Reexport]
  }

-- | A module reexported under a name, maybe the same one, from a package
-- when that is given.
data Reexport = Reexport
  { reexportAs :: String
  , reexportOriginal :: String
  , reexportPackage :: Maybe String
  }

-- | The @.cabal@ file of a package in a directory.
cabalFileOf :: String -> FilePath -> IO FilePath
cabalFileOf package dir = do
  named <- doesFileExist $ dir </> package <.> "cabal"
  others <- filter ((== ".cabal") . takeExtension) <$> listDirectory dir
  case (named, others) of
    (True, _) -> pure $ dir </> package <.> "cabal"
    (False, [other]) -> pure $ dir </> other
    _ -> die $ "cabal-metadata: can't tell which is the .cabal file of " ++ package ++ " in " ++ dir

-- | The libraries that a @.cabal@ file describes, by the name of the library.
-- A main library is public and a sublibrary is when it says so.
describedLibraries :: String -> FilePath -> IO (Map String Described)
describedLibraries package file = do
  description <- parseGenericPackageDescriptionMaybe <$> BS.readFile file
  case description of
    Nothing -> die $ "cabal-metadata: can't parse " ++ file
    Just gpd ->
      pure . Map.fromList $
        [(libraryName package Nothing, described True branches) | Just branches <- [branchesOf <$> condLibrary gpd]]
          ++ [ (libraryName package . Just $ unUnqualComponentName name, described public branches)
             | (name, tree) <- condSubLibraries gpd
             , let branches = branchesOf tree
                   public = any ((== LibraryVisibilityPublic) . Library.libVisibility) branches
             ]
  where
    -- A library as it is in each branch of the conditionals.
    branchesOf = foldMap (: [])
    described public branches =
      Described
        { desPublic = public
        , desExposed = List.nub $ concatMap (map prettyShow . Library.exposedModules) branches
        , desReexports =
            [ Reexport
              { reexportAs = prettyShow $ moduleReexportName r
              , reexportOriginal = prettyShow $ moduleReexportOriginalName r
              , reexportPackage = unPackageName <$> moduleReexportOriginalPackage r
              }
            | r <- concatMap Library.reexportedModules branches
            ]
        }

-- | The local library that a reexported module is from, which can be the
-- library that reexports it. It is the library's own exposed module if it
-- has one of that name, and otherwise an exposed module of another library:
-- one of the same package, or a public one of another. That is narrowed to
-- the package when one is given. Nothing when the module is from a package
-- outside the project. Cabal doesn't allow a module that isn't exposed to be
-- reexported.
origin :: Map String (LocalLibrary, Described) -> String -> Reexport -> Maybe String
origin libraries library r
  | within library && exposes library = Just library
  | otherwise = List.find (\other -> other /= library && visible other && within other && exposes other) $ Map.keys libraries
  where
    packageOf = libPackage . fst . (libraries Map.!)
    exposes = (reexportOriginal r `elem`) . desExposed . snd . (libraries Map.!)
    within other = maybe True (== packageOf other) $ reexportPackage r
    visible other = packageOf other == packageOf library || desPublic (snd $ libraries Map.! other)

-------------------------------------------------------------------------------
-- Output
-------------------------------------------------------------------------------

-- | Where cabal writes the Hoogle listing of a library, when it is asked for
-- one with @cabal haddock --haddock-hoogle@.
hoogleFile :: LocalLibrary -> FilePath
hoogleFile library = case libSublibrary library of
  Nothing -> html </> package <.> "txt"
  Just sublibrary -> html </> sublibrary </> (package ++ ":" ++ sublibrary) <.> "txt"
  where
    package = libPackage library
    html = libDist library </> "doc" </> "html" </> package

metadata :: Plan -> Map String FilePath -> Map String (LocalLibrary, Described) -> Value
metadata plan cabalFiles libraries =
  object
    [ "metadata-version" .= (1 :: Int)
    , "compiler" .= object ["id" .= planCompiler plan, "abi" .= planCompilerAbi plan]
    , "packages"
        .= [ object
            [ "name" .= package
            , "cabal-file" .= file
            , "libraries" .= [libraryValue name l d | (name, (l, d)) <- Map.toList libraries, libPackage l == package]
            ]
           | (package, file) <- Map.toList cabalFiles
           ]
    ]
  where
    libraryValue name library described =
      object
        [ "name" .= name
        , "sublibrary" .= libSublibrary library
        , "public" .= desPublic described
        , "source-dir" .= libSource library
        , "dist-dir" .= libDist library
        , "hoogle-file" .= hoogleFile library
        , "exposed-modules" .= desExposed described
        , "reexported-modules"
            .= [ object
                [ "name" .= reexportAs r
                , "original" .= reexportOriginal r
                , "package" .= reexportPackage r
                , "from-library" .= origin libraries name r
                ]
               | r <- desReexports described
               ]
        ]

-------------------------------------------------------------------------------
-- Main
-------------------------------------------------------------------------------

main :: IO ()
main = do
  -- Older versions of cabal give an external command its own name as its
  -- first argument.
  args <- withoutOwnName <$> getArgs
  opts <- O.handleParseResult $ O.execParserPure O.defaultPrefs (O.info (options O.<**> O.helper) description) args
  cabal <- fromMaybe "cabal" <$> lookupEnv "CABAL_EXTERNAL_CABAL_PATH"

  -- Have cabal plan the build. What it prints goes to stderr, to keep stdout
  -- for the result.
  let planning =
        ["build", "--dry-run", "-v0"]
          ++ ["--builddir=" ++ dir | Just dir <- [optBuildDir opts]]
          ++ ["--with-compiler=" ++ ghc | Just ghc <- [optCompiler opts]]
          ++ ["--project-file=" ++ file | Just file <- [optProjectFile opts]]
          ++ optCabalOptions opts
          ++ ["all"]
  (_, _, _, process) <- createProcess (proc cabal planning){std_out = UseHandle stderr}
  code <- waitForProcess process
  unless (code == ExitSuccess) $ die "cabal-metadata: cabal couldn't plan a build"

  plan <- either (die . ("cabal-metadata: can't read the plan: " ++)) pure =<< readPlan (fromMaybe "dist-newstyle" $ optBuildDir opts)
  let planned = planLibraries plan
      sources = Map.fromList [(libPackage l, libSource l) | l <- Map.elems planned]
  cabalFiles <- Map.traverseWithKey cabalFileOf sources
  described <- Map.unions <$> traverse (uncurry describedLibraries) (Map.toList cabalFiles)
  -- The libraries that cabal plans to build and that are described.
  BL.putStrLn . encode . metadata plan cabalFiles $ Map.intersectionWith (,) planned described
  where
    withoutOwnName ("metadata" : rest) = rest
    withoutOwnName args = args

    description =
      O.fullDesc
        <> O.progDesc "Print the local packages of a cabal project and their libraries, as JSON"
