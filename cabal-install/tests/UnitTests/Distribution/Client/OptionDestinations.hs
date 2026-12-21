-- | Which part of the project configuration each option shared by the
-- nix-style commands sets, and whether the project file has a field of the
-- same name in the same part.
module UnitTests.Distribution.Client.OptionDestinations (tests) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Control.Exception (try)
import Data.List (stripPrefix)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import qualified Data.Set as Set

import Distribution.Client.GlobalFlags (defaultGlobalFlags)
import Distribution.Client.NixStyleOptions
  ( NixStyleFlags
  , defaultNixStyleFlags
  , nixStyleOptions
  )
import Distribution.Client.ProjectConfig (commandLineFlagsToProjectConfig)
import Distribution.Client.ProjectConfig.FieldGrammar
  ( packageConfigFieldGrammar
  , projectConfigBuildOnlyFieldGrammar
  , projectConfigSharedFieldGrammar
  )
import Distribution.Client.ProjectConfig.Types (ProjectConfig (..))
import Distribution.FieldGrammar (fieldGrammarKnownFieldList)
import Distribution.ReadE (runReadE)
import Distribution.Simple.Command
  ( OptDescr (..)
  , OptionField (..)
  , ShowOrParseArgs (..)
  )
import Distribution.Simple.Program.Db (defaultProgramDb, knownPrograms)
import Distribution.Simple.Program.Types (programName)
import Distribution.Solver.Types.ProjectConfigPath (ProjectConfigPath (..))

import Test.Tasty
import Test.Tasty.HUnit

import qualified Data.ByteString.Char8 as BS

tests :: [TestTree]
tests =
  [ testCase "every shared option sets the parts the table says" $ do
      found <- optionDestinations
      let rows = [(name, maybe [] Set.toList ds, fieldDestinations name) | (name, ds) <- Map.toList found]
      assertEqual "" (sort [(name, o, f) | (o, f, names) <- destinations, name <- names]) rows
  , testCase "every shared option has a sample value" $ do
      found <- optionDestinations
      assertEqual "" [] [name | (name, Nothing) <- Map.toList found]
  , testCase "every field of the project file has an option" $
      assertEqual "" fieldsWithoutOption . filter (`notElem` optionNames) $
        Map.keys fields
  ]
  where
    optionNames = map (shape . optionName) (nixStyleOptions (const []) ParseArgs)

-- | A part of the project configuration.
data Destination
  = -- | 'projectConfigShared', the settings of the solver and of the plan.
    Shared
  | -- | 'projectConfigLocalPackages', the settings of the local packages.
    LocalPackages
  | -- | 'projectConfigAllPackages', the settings of every package.
    AllPackages
  | -- | 'projectConfigBuildOnly', the settings of a build that are not part
    -- of the plan.
    BuildOnly
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Each shared option, the parts of the project configuration it changes
-- when given on the command line, and the parts of the project file that
-- have a field of that name.
destinations :: [([Destination], [Destination], [String])]
destinations =
  [
    ( []
    , []
    ,
      [ "append"
      , "backup"
      , "force-reinstalls"
      ]
    )
  ,
    ( [BuildOnly]
    , []
    ,
      [ "dependencies-only"
      , "dry-run"
      , "keep-temp-files"
      , "only-dependencies"
      , "only-download"
      ]
    )
  ,
    ( [BuildOnly]
    , [BuildOnly]
    ,
      [ "build-log"
      , "build-summary"
      , "build-timings"
      , "jobs"
      , "keep-going"
      , "offline"
      , "remote-build-reporting"
      , "report-planning-failure"
      , "semaphore"
      , "verbose"
      ]
    )
  ,
    ( [LocalPackages]
    , []
    ,
      [ "PROG-option"
      , "PROG-options"
      , "benchmark-option"
      , "configure-option"
      , "test-option"
      ]
    )
  ,
    ( [LocalPackages]
    , [LocalPackages]
    ,
      [ "benchmark-options"
      , "benchmarks"
      , "build-info"
      , "coverage"
      , "debug-info"
      , "executable-dynamic"
      , "executable-profiling"
      , "executable-static"
      , "executable-stripping"
      , "extra-framework-dirs"
      , "extra-include-dirs"
      , "extra-lib-dirs"
      , "extra-lib-dirs-static"
      , "flags"
      , "haddock-all"
      , "haddock-base-url"
      , "haddock-benchmarks"
      , "haddock-contents-location"
      , "haddock-css"
      , "haddock-executables"
      , "haddock-for-hackage"
      , "haddock-hscolour-css"
      , "haddock-html-location"
      , "haddock-output-dir"
      , "haddock-resources-dir"
      , "haddock-tests"
      , "library-bytecode"
      , "library-coverage"
      , "library-for-ghci"
      , "library-profiling"
      , "library-profiling-detail"
      , "library-stripping"
      , "library-vanilla"
      , "optimization"
      , "profiling"
      , "profiling-detail"
      , "profiling-shared"
      , "program-prefix"
      , "program-suffix"
      , "relocatable"
      , "run-tests"
      , "shared"
      , "split-objs"
      , "split-sections"
      , "static"
      , "test-fail-when-no-test-suites"
      , "test-keep-tix-files"
      , "test-log"
      , "test-machine-log"
      , "test-options"
      , "test-show-details"
      , "test-wrapper"
      , "tests"
      ]
    )
  ,
    ( [LocalPackages, AllPackages]
    , []
    ,
      [ "with-PROG"
      ]
    )
  ,
    ( [LocalPackages, AllPackages]
    , [LocalPackages]
    ,
      [ "documentation"
      , "extra-prog-path"
      , "haddock-hoogle"
      , "haddock-html"
      , "haddock-hyperlink-source"
      , "haddock-internal"
      , "haddock-quickjump"
      , "haddock-use-unicode"
      ]
    )
  ,
    ( [Shared]
    , []
    ,
      [ "constraint"
      , "package-db"
      , "preference"
      , "project-file-parser"
      ]
    )
  ,
    ( [Shared]
    , [Shared]
    ,
      [ "allow-boot-library-installs"
      , "allow-newer"
      , "allow-older"
      , "bindir"
      , "builddir"
      , "bytecodelibdir"
      , "cabal-lib-version"
      , "compiler"
      , "count-conflicts"
      , "datadir"
      , "datasubdir"
      , "doc-index-file"
      , "docdir"
      , "dynlibdir"
      , "fine-grained-conflicts"
      , "haddockdir"
      , "htmldir"
      , "ignore-project"
      , "independent-goals"
      , "index-state"
      , "libdir"
      , "libexecdir"
      , "libexecsubdir"
      , "libsubdir"
      , "max-backjumps"
      , "minimize-conflict-set"
      , "per-component"
      , "prefer-oldest"
      , "prefer-version"
      , "prefix"
      , "project-dir"
      , "project-file"
      , "reject-unconstrained-dependencies"
      , "reorder-goals"
      , "solver"
      , "strong-flags"
      , "sysconfdir"
      , "with-compiler"
      , "with-hc-pkg"
      , "write-ghc-environment-files"
      ]
    )
  ]

-- | The fields of the project file that are not the name of an option.
fieldsWithoutOption :: [String]
fieldsWithoutOption =
  [ "active-repositories"
  , "configure-options"
  , "constraints"
  , "env"
  , "extra-prog-path-shared-only"
  , "haddock-foreign-libraries"
  , "haddock-index-location"
  , "haddock-keep-temp-files"
  , "http-transport"
  , "ignore-expiry"
  , "install-method"
  , "installdir"
  , "lib"
  , "logs-dir"
  , "multi-repl"
  , "overwrite-policy"
  , "package-dbs"
  , "package-env"
  , "preferences"
  , "remote-repo-cache"
  , "store-dir"
  , "symlink-bindir"
  ]

-- | The options generated for each known program are kept under one name.
shape :: String -> String
shape name
  | Just prog <- stripPrefix "with-" name, known prog = "with-PROG"
  | Just prog <- stripSuffix "-options" name, known prog = "PROG-options"
  | Just prog <- stripSuffix "-option" name, known prog = "PROG-option"
  | otherwise = name
  where
    known = (`elem` map (programName . fst) (knownPrograms defaultProgramDb))
    stripSuffix suffix = fmap reverse . stripPrefix (reverse suffix) . reverse

-- | The parts of the project file that have a field of this name.
fieldDestinations :: String -> [Destination]
fieldDestinations name = maybe [] Set.toList (Map.lookup name fields)

fields :: Map.Map String (Set.Set Destination)
fields =
  Map.fromListWith
    Set.union
    [ (name, Set.singleton d)
    | (d, names) <-
        [ (Shared, known (projectConfigSharedFieldGrammar source))
        , (LocalPackages, known (packageConfigFieldGrammar []))
        , (BuildOnly, known projectConfigBuildOnlyFieldGrammar)
        ]
    , name <- names
    ]
  where
    known = map BS.unpack . fieldGrammarKnownFieldList
    source = ProjectConfigPath ("cabal.project" NE.:| [])

-- | The parts of the project configuration that each option changes.
--
-- 'Nothing' is for an option that could not be tried, as its reader took
-- none of the sample values or the flags could not be converted after it.
optionDestinations :: IO (Map.Map String (Maybe (Set.Set Destination)))
optionDestinations =
  Map.fromListWith (<>) <$> traverse changed (nixStyleOptions (const []) ParseArgs)
  where
    changed (OptionField name descrs) = do
      found <- catMaybes <$> traverse destinationsOf (concatMap setters descrs)
      pure (shape name, if null found then Nothing else Just (Set.unions found))

    destinationsOf setter =
      either (const Nothing :: SomeException -> Maybe a) Just
        <$> try (evaluate (force' (differences (convert (setter defaultFlags)))))

    force' ds = length (show ds) `seq` ds

    differences config =
      Set.fromList $
        [Shared | projectConfigShared config /= projectConfigShared base]
          ++ [LocalPackages | projectConfigLocalPackages config /= projectConfigLocalPackages base]
          ++ [AllPackages | projectConfigAllPackages config /= projectConfigAllPackages base]
          ++ [BuildOnly | projectConfigBuildOnly config /= projectConfigBuildOnly base]

    base = convert defaultFlags
    convert flags = commandLineFlagsToProjectConfig defaultGlobalFlags flags mempty

    defaultFlags :: NixStyleFlags ()
    defaultFlags = defaultNixStyleFlags ()

-- | What an option can do to the flags, for each way of giving it and each
-- sample value its reader accepts.
setters :: OptDescr flags -> [flags -> flags]
setters descr = case descr of
  ReqArg _ _ _ reader _ -> withValues reader
  OptArg _ _ _ reader def _ -> def : withValues reader
  ChoiceOpt choices -> [setter | (_, _, setter, _) <- choices]
  BoolOpt _ _ _ set _ -> [set True, set False]
  where
    withValues reader = [setter | value <- sampleValues, Right setter <- [runReadE reader value]]

-- | Values to try for the options that take one. An option accepts the
-- values that suit it and the rest are passed over.
sampleValues :: [String]
sampleValues =
  [ "a"
  , "b"
  , "1"
  , "2"
  , "always"
  , "never"
  , "foo ==1.0"
  , "HEAD"
  , "2020-01-01T00:00:00Z"
  , "Sig=foo-1.0:Impl"
  , "copy"
  , "latest"
  , "oldest"
  , "legacy"
  , "parsec"
  , "modular"
  , "none"
  , "all"
  , "anonymous"
  ]
