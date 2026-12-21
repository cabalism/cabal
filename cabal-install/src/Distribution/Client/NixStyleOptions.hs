-- | Command line options for nix-style / v2 commands.
--
-- The commands take a lot of the same options, which affect how install plan
-- is constructed.
module Distribution.Client.NixStyleOptions
  ( NixStyleFlags (..)
  , nixStyleOptions
  , nixStyleOptionsFor
  , nixStyleOptionsShowing
  , notingHiddenOptions
  , Tier (..)
  , optionTier
  , projectTierOptionNames
  , buildTierOptionNames
  , configureOptionNames
  , excludedConfigureOptionNames
  , installOptionNames
  , excludedInstallOptionNames
  , isProgramOptionName
  , defaultNixStyleFlags
  , updNixStyleCommonSetupFlags
  , cfgVerbosity
  ) where

import Distribution.Client.Compat.Prelude hiding (get)
import Prelude ()

import Distribution.Simple.Command (OptDescr (..), OptionField (..), ShowOrParseArgs (..))
import Distribution.Simple.Setup
  ( BenchmarkFlags (benchmarkCommonFlags)
  , CommonSetupFlags (..)
  , HaddockFlags (..)
  , TestFlags (testCommonFlags)
  , fromFlagOrDefault
  , installDirsOptions
  )
import Distribution.Solver.Types.ConstraintSource (ConstraintSource (..))

import Distribution.Client.ProjectFlags
  ( ProjectFlags (..)
  , defaultProjectFlags
  , projectFlagsOptions
  )
import Distribution.Client.Setup
  ( ConfigExFlags
  , ConfigFlags (..)
  , InstallFlags (..)
  , benchmarkOptions
  , configureExOptions
  , configureOptions
  , haddockOptions
  , installOptions
  , liftOptions
  , testOptions
  )
import Distribution.Verbosity (VerbosityFlags, defaultVerbosityHandles, mkVerbosity)

data NixStyleFlags a = NixStyleFlags
  { configFlags :: ConfigFlags
  , configExFlags :: ConfigExFlags
  , installFlags :: InstallFlags
  , haddockFlags :: HaddockFlags
  , testFlags :: TestFlags
  , benchmarkFlags :: BenchmarkFlags
  , projectFlags :: ProjectFlags
  , extraFlags :: a
  }

nixStyleOptions
  :: (ShowOrParseArgs -> [OptionField a])
  -> ShowOrParseArgs
  -> [OptionField (NixStyleFlags a)]
nixStyleOptions = nixStyleOptionsFor BuildTier

-- | How far a nix-style command goes, which decides the shared options it
-- has a use for. Each tier has a use for the options of the tiers before it.
data Tier
  = -- | The command finds the project and reads its configuration. It does
    -- not make a plan.
    ProjectTier
  | -- | The command makes a plan and does not build.
    PlanTier
  | -- | The command builds, or as the configure command does, saves options
    -- for a later build.
    BuildTier
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The first tier that has a use for the shared option of this name.
--
-- >>> optionTier "project-file"
-- ProjectTier
--
-- >>> optionTier "constraint"
-- PlanTier
--
-- >>> optionTier "jobs"
-- BuildTier
optionTier :: String -> Tier
optionTier name
  | name `elem` projectTierOptionNames = ProjectTier
  | name `elem` buildTierOptionNames = BuildTier
  | otherwise = PlanTier

-- | The shared options that say where the project is and how much to
-- report. Every nix-style command has a use for these.
projectTierOptionNames :: [String]
projectTierOptionNames =
  [ "verbose"
  , "builddir"
  , "project-dir"
  , "project-file"
  , "ignore-project"
  , "project-file-parser"
  ]

-- | The shared options that only a build has a use for. They set the part
-- of the project configuration that is not part of the plan, or they are
-- read by one command that builds or saves options for a build.
buildTierOptionNames :: [String]
buildTierOptionNames =
  [ -- how to build
    "jobs"
  , "semaphore"
  , "keep-going"
  , "offline"
  , "keep-temp-files"
  , -- how much of the build to do
    "dry-run"
  , "only-download"
  , "only-dependencies"
  , "dependencies-only"
  , -- what to report of the build
    "build-summary"
  , "build-log"
  , "build-timings"
  , "remote-build-reporting"
  , "report-planning-failure"
  , -- written after a build
    "write-ghc-environment-files"
  , -- read by the configure command only
    "append"
  , "backup"
  , -- read by @install --lib@ only
    "force-reinstalls"
  ]

-- | The options of a nix-style command of this tier. Every shared option is
-- parsed whatever the tier, so that the same options can be given to every
-- command. Only the shared options of the tier, and of the tiers before it,
-- are shown in the help of the command.
nixStyleOptionsFor
  :: Tier
  -> (ShowOrParseArgs -> [OptionField a])
  -> ShowOrParseArgs
  -> [OptionField (NixStyleFlags a)]
nixStyleOptionsFor tier = nixStyleOptionsShowing tier []

-- | As 'nixStyleOptionsFor', for a command that also has a use for some
-- shared options of a later tier. These are named, and are shown too.
nixStyleOptionsShowing
  :: Tier
  -- ^ The tier of the command. The shared options of this tier, and of the
  -- tiers before it, are shown.
  -> [String]
  -- ^ The names of shared options of a later tier that are shown too. A
  -- name is that of the option, such as @"dry-run"@ for @--dry-run@.
  -> (ShowOrParseArgs -> [OptionField a])
  -- ^ The options of the one command. These come after the shared options
  -- and are always shown.
  -> ShowOrParseArgs
  -- ^ Whether the options are wanted for showing in the help or for
  -- parsing. Every shared option is given for parsing.
  -> [OptionField (NixStyleFlags a)]
nixStyleOptionsShowing tier laterNames commandOptions showOrParseArgs =
  filter shown (sharedOptions showOrParseArgs)
    ++ liftOptions extraFlags set8 (commandOptions showOrParseArgs)
  where
    shown o = case showOrParseArgs of
      ParseArgs -> True
      ShowArgs -> optionTier (optionName o) <= tier || optionName o `elem` laterNames
    set8 x flags = flags{extraFlags = x}

-- | Add a paragraph to the notes of a command to say that it takes shared
-- options that its help does not show. This is for a command that is not
-- of the last tier.
--
-- The notes are shown after the list of options, so the paragraph comes
-- after the options. It is put ahead of the notes that the command already
-- has, such as its examples, and is the last thing shown when the command
-- has none.
--
-- The paragraph is marked as a TODO. It is here while the tiers are a
-- prototype, to show which commands have one, and is not worded for users.
notingHiddenOptions :: Maybe (String -> String) -> Maybe (String -> String)
notingHiddenOptions notes = Just $ \pname ->
  "TODO: Reword this for users or move it to the users guide. The options\n"
    ++ "that the build commands share are accepted too, so that the same options\n"
    ++ "can be given to every command. Only those that this command has a use\n"
    ++ "for are shown here. See '"
    ++ pname
    ++ " v2-build --help' for the rest.\n"
    ++ maybe "" (\rest -> "\n" ++ rest pname) notes

-- | The options that the nix-style commands share.
sharedOptions :: ShowOrParseArgs -> [OptionField (NixStyleFlags a)]
sharedOptions showOrParseArgs =
  liftOptions
    configFlags
    set1
    -- See Note [v2 Hidden Flags]
    ( selectOptions configureOptionNames isProgramOptionName $
        configureOptions showOrParseArgs
    )
    ++ liftOptions
      configExFlags
      set2
      ( configureExOptions
          showOrParseArgs
          ConstraintSourceCommandlineFlag
      )
    ++ liftOptions
      installFlags
      set3
      ( describeOption "only-dependencies" "Build only the target dependencies"
          . selectOptions installOptionNames (const False)
          $ installOptions showOrParseArgs
      )
    ++ liftOptions haddockFlags set4 (haddockOptions showOrParseArgs)
    ++ liftOptions testFlags set5 (testOptions showOrParseArgs)
    ++ liftOptions benchmarkFlags set6 (benchmarkOptions showOrParseArgs)
    ++ liftOptions projectFlags set7 (projectFlagsOptions showOrParseArgs)
  where
    set1 x flags = flags{configFlags = x}
    set2 x flags = flags{configExFlags = x}
    set3 x flags = flags{installFlags = x}
    set4 x flags = flags{haddockFlags = x}
    set5 x flags = flags{testFlags = x}
    set6 x flags = flags{benchmarkFlags = x}
    set7 x flags = flags{projectFlags = x}

-- Note [v2 Hidden Flags]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- For v2 commands, we reuse the configure options from v1 commands which in
-- turn reuse the ones from Cabal's Setup.hs interface. We only take those in
-- 'configureOptionNames'. For the others, see 'excludedConfigureOptionNames'.

-- | Keep the options whose name is listed or satisfies the predicate.
selectOptions :: [String] -> (String -> Bool) -> [OptionField a] -> [OptionField a]
selectOptions names p = filter (\o -> optionName o `elem` names || p (optionName o))

-- | Replace the description of the named option. The v1 commands describe
-- some options in terms that do not fit the nix-style commands.
describeOption :: String -> String -> [OptionField a] -> [OptionField a]
describeOption name description = map describe
  where
    describe o
      | optionName o == name = o{optionDescr = map redescribe (optionDescr o)}
      | otherwise = o

    redescribe (ReqArg _ flags placeholder set get) = ReqArg description flags placeholder set get
    redescribe (OptArg _ flags placeholder set def get) = OptArg description flags placeholder set def get
    redescribe (ChoiceOpt choices) = ChoiceOpt [(description, flags, set, get) | (_, flags, set, get) <- choices]
    redescribe (BoolOpt _ true false set get) = BoolOpt description true false set get

-- | The program options of 'configureOptions' are generated for each known
-- program, @--with-PROG@, @--PROG-option@ and @--PROG-options@, so they are
-- matched by shape rather than listed by name. Only "configure-option",
-- "with-compiler" and "with-hc-pkg" share that shape, and those are wanted too.
isProgramOptionName :: String -> Bool
isProgramOptionName name =
  "with-" `isPrefixOf` name
    || "-option" `isSuffixOf` name
    || "-options" `isSuffixOf` name

-- | The 'configureOptions' that nix-style commands take, grouped by what they
-- affect. Together with 'excludedConfigureOptionNames' and
-- 'isProgramOptionName' this covers every option in 'configureOptions', which
-- a unit test checks, so a new v1 option has to be placed in one list or the
-- other before v2 commands accept it.
configureOptionNames :: [String]
configureOptionNames =
  [ -- plan and solver settings
    "verbose"
  , "builddir"
  , "compiler"
  , "with-compiler"
  , "with-hc-pkg"
  , "package-db"
  , "extra-prog-path"
  , "tests"
  , -- benchmark settings
    "benchmarks"
  , -- build-phase settings
    "keep-temp-files"
  , -- per-package build settings
    "program-prefix"
  , "program-suffix"
  , "library-vanilla"
  , "library-profiling"
  , "shared"
  , "static"
  , "library-bytecode"
  , "executable-dynamic"
  , "executable-static"
  , "profiling"
  , "profiling-shared"
  , "executable-profiling"
  , "profiling-detail"
  , "library-profiling-detail"
  , "optimization"
  , "debug-info"
  , "build-info"
  , "library-for-ghci"
  , "split-sections"
  , "split-objs"
  , "executable-stripping"
  , "library-stripping"
  , "configure-option"
  , "flags"
  , "extra-include-dirs"
  , "extra-lib-dirs"
  , "extra-lib-dirs-static"
  , "extra-framework-dirs"
  , "coverage"
  , "library-coverage"
  , "relocatable"
  ]
    ++ map optionName installDirsOptions

-- | The 'configureOptions' that nix-style commands do not take. The first
-- group is set by the planner itself from the install plan; the second is
-- handled by nix-style commands in another way; the third has no meaning for
-- a nix-style build. 'Distribution.Client.ProjectConfig.Legacy' never reads
-- these fields of 'ConfigFlags' into the project configuration. They remain
-- v1 command options and fields of the global config file.
excludedConfigureOptionNames :: [String]
excludedConfigureOptionNames =
  [ -- computed per package by the planner, see elaborateInstallPlan
    "ipid"
  , "cid"
  , "instantiate-with"
  , "deterministic"
  , "response-files"
  , "allow-depending-on-private-libs"
  , "coverage-for"
  , "ignore-build-tools"
  , -- the solver's business: --constraint is taken from 'configureExOptions'
    -- instead, with a constraint source
    "constraint"
  , "dependency"
  , "promised-dependency"
  , "exact-configuration"
  , -- per-package or per-user installs do not exist in nix-style builds
    "user-install"
  , "cabal-file"
  ]

-- | The 'installOptions' that nix-style commands take, grouped by what they
-- affect. See 'excludedInstallOptionNames' for the rest.
installOptionNames :: [String]
installOptionNames =
  [ -- plan and solver settings
    "documentation"
  , "per-component"
  , "max-backjumps"
  , "reorder-goals"
  , "count-conflicts"
  , "fine-grained-conflicts"
  , "minimize-conflict-set"
  , "independent-goals"
  , "prefer-oldest"
  , "prefer-version"
  , "strong-flags"
  , "allow-boot-library-installs"
  , "reject-unconstrained-dependencies"
  , "index-state"
  , -- haddock settings
    "doc-index-file"
  , -- per-package build settings
    "run-tests"
  , -- build-phase settings
    "dry-run"
  , "only-download"
  , "only-dependencies"
  , "dependencies-only"
  , "build-summary"
  , "build-log"
  , "build-timings"
  , "remote-build-reporting"
  , "report-planning-failure"
  , "semaphore"
  , "jobs"
  , "keep-going"
  , "offline"
  , -- read by @install --lib@ only, to overwrite packages already in the
    -- environment file
    "force-reinstalls"
  ]

-- | The 'installOptions' that nix-style commands do not take. They are knobs
-- of the v1 install plan that 'Distribution.Client.ProjectConfig.Legacy' never
-- reads into the project configuration. They remain v1 command options and
-- fields of the global config file.
excludedInstallOptionNames :: [String]
excludedInstallOptionNames =
  [ "reinstall"
  , "avoid-reinstalls"
  , "upgrade-dependencies"
  , "shadow-installed-packages"
  , "root-cmd"
  , "only"
  , -- obsoleted by --installdir in 'ClientInstallFlags'
    "symlink-bindir"
  , "target-package-db"
  ]

defaultNixStyleFlags :: a -> NixStyleFlags a
defaultNixStyleFlags x =
  NixStyleFlags
    { configFlags = mempty
    , configExFlags = mempty
    , installFlags = mempty
    , haddockFlags = mempty
    , testFlags = mempty
    , benchmarkFlags = mempty
    , projectFlags = defaultProjectFlags
    , extraFlags = x
    }

updNixStyleCommonSetupFlags
  :: (CommonSetupFlags -> CommonSetupFlags)
  -> NixStyleFlags a
  -> NixStyleFlags a
updNixStyleCommonSetupFlags setFlag nixFlags =
  nixFlags
    { configFlags =
        let flags = configFlags nixFlags
            common = configCommonFlags flags
         in flags{configCommonFlags = setFlag common}
    , haddockFlags =
        let flags = haddockFlags nixFlags
            common = haddockCommonFlags flags
         in flags{haddockCommonFlags = setFlag common}
    , testFlags =
        let flags = testFlags nixFlags
            common = testCommonFlags flags
         in flags{testCommonFlags = setFlag common}
    , benchmarkFlags =
        let flags = benchmarkFlags nixFlags
            common = benchmarkCommonFlags flags
         in flags{benchmarkCommonFlags = setFlag common}
    }

cfgVerbosity :: VerbosityFlags -> NixStyleFlags a -> Verbosity
cfgVerbosity v flags =
  mkVerbosity defaultVerbosityHandles $
    fromFlagOrDefault v (setupVerbosity . configCommonFlags $ configFlags flags)
