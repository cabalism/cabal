-- | Command line options for nix-style / v2 commands.
--
-- The commands take a lot of the same options, which affect how install plan
-- is constructed.
module Distribution.Client.NixStyleOptions
  ( NixStyleFlags (..)
  , nixStyleOptions
  , nixStyleOptionsFor
  , nixStyleOptionsShowing
  , Tier (..)
  , optionTier
  , tieredOptions
  , notUsedMark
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

import Distribution.ReadE (parsecToReadE)
import Distribution.Simple.Command
  ( OptDescr (..)
  , OptionField (..)
  , ShowOrParseArgs (..)
  , option
  , reqArg
  , reqArg'
  )
import Distribution.Simple.InstallDirs (fromPathTemplate, toPathTemplate)
import Distribution.Simple.Setup
  ( BenchmarkFlags (benchmarkCommonFlags)
  , CommonSetupFlags (..)
  , HaddockFlags (..)
  , TestFlags (testCommonFlags)
  , flagToList
  , fromFlagOrDefault
  , installDirsOptions
  , toFlag
  , trueArg
  )
import Distribution.Solver.Types.ConstraintSource (ConstraintSource (..))
import Distribution.Utils.NubList (fromNubList, toNubList)

import Distribution.Client.ProjectConfig.Types (ProjectConfigBuildOnly (..))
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
  , optionNumJobs
  , testOptions
  , yesNoOpt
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
  , buildOnlyFlags :: ProjectConfigBuildOnly
  -- ^ The settings of a build that are not part of the plan. This field
  -- has the type that the project configuration has for these settings, so
  -- an option sets the setting itself. The other shared options set a field
  -- of 'ConfigFlags', 'InstallFlags' or another record of a v1 command,
  -- which is converted to the project configuration afterwards.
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

-- | The first tier that has a use for the option of this name, for one of
-- the 'borrowedOptions'.
--
-- >>> optionTier "builddir"
-- ProjectTier
--
-- >>> optionTier "constraint"
-- PlanTier
--
-- >>> optionTier "keep-temp-files"
-- BuildTier
optionTier :: String -> Tier
optionTier name
  | name `elem` projectTierOptionNames = ProjectTier
  | name `elem` buildTierOptionNames = BuildTier
  | otherwise = PlanTier

-- | The 'borrowedOptions' that every nix-style command has a use for,
-- picked out by name. They say how much to report and where the build
-- directory is. The other options of the project tier are 'projectOptions',
-- which need no names.
projectTierOptionNames :: [String]
projectTierOptionNames =
  [ "verbose"
  , "builddir"
  ]

-- | The 'borrowedOptions' that only a build has a use for, picked out by
-- name. Most options of the build tier are 'buildOnlyOptions', which need
-- no names.
--
-- * @--keep-temp-files@ is an option of @Setup@ that every command has. The
--   repl command reads it from the flags of @Setup@, so it is not one of
--   'buildOnlyOptions' yet.
--
-- * @--write-ghc-environment-files@ is kept with the settings of the plan,
--   but the files are only written after a build.
--
-- * @--enable-append@ and @--enable-backup@ are read by the configure
--   command only.
--
-- * @--force-reinstalls@ is read by @install --lib@ only.
buildTierOptionNames :: [String]
buildTierOptionNames =
  [ "keep-temp-files"
  , "write-ghc-environment-files"
  , "append"
  , "backup"
  , "force-reinstalls"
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
  -- parsing. Every shared option is given for parsing. One that is not
  -- shown has 'notUsedMark' added to its description, which is seen when
  -- the option is listed as a candidate for an ambiguous abbreviation.
  -> [OptionField (NixStyleFlags a)]
nixStyleOptionsShowing tier laterNames commandOptions showOrParseArgs =
  concat
    [ case showOrParseArgs of
      ShowArgs -> [o | used]
      ParseArgs -> [if used then o else describing (++ notUsedMark) o]
    | (optTier, o) <- tieredOptions showOrParseArgs
    , let used = optTier <= tier || optionName o `elem` laterNames
    ]
    ++ liftOptions extraFlags set8 (commandOptions showOrParseArgs)
  where
    set8 x flags = flags{extraFlags = x}

-- | What is added to the description of a shared option that a command
-- accepts and has no use for.
notUsedMark :: String
notUsedMark = " (not used by this command)"

-- | Change the description of an option.
--
-- The description of an option that is parsed is not shown in the help. It
-- is shown when the option is one of the candidates for an abbreviation
-- that is ambiguous.
describing :: (String -> String) -> OptionField a -> OptionField a
describing f (OptionField name descrs) = OptionField name (map describe descrs)
  where
    describe (ReqArg d flags placeholder set get) = ReqArg (f d) flags placeholder set get
    describe (OptArg d flags placeholder set def get) = OptArg (f d) flags placeholder set def get
    describe (ChoiceOpt choices) = ChoiceOpt [(f d, flags, set, get) | (d, flags, set, get) <- choices]
    describe (BoolOpt d flagsTrue flagsFalse set get) = BoolOpt (f d) flagsTrue flagsFalse set get

-- | The options that the nix-style commands share, each with the first tier
-- that has a use for it. There are three groups.
--
-- * The tier of one of the 'projectOptions' or 'buildOnlyOptions' comes from
--   what it sets.
--
-- * The tier of one of the 'borrowedOptions' comes from its name, with
--   'optionTier'.
tieredOptions :: ShowOrParseArgs -> [(Tier, OptionField (NixStyleFlags a))]
tieredOptions showOrParseArgs =
  [(optionTier (optionName o), o) | o <- borrowedOptions showOrParseArgs]
    ++ [(ProjectTier, o) | o <- projectOptions showOrParseArgs]
    ++ [ (BuildTier, o)
       | o <- liftOptions buildOnlyFlags setBuildOnly (buildOnlyOptions showOrParseArgs)
       ]
  where
    setBuildOnly x flags = flags{buildOnlyFlags = x}

-- | The options that say which project to use. Every nix-style command has
-- a use for these, so they are options of the project tier.
projectOptions :: ShowOrParseArgs -> [OptionField (NixStyleFlags a)]
projectOptions = liftOptions projectFlags setProject . projectFlagsOptions
  where
    setProject x flags = flags{projectFlags = x}

-- | The options for the settings of a build that are not part of the plan.
-- These are options of the build tier by what they set, so they need no
-- list of names to say so.
--
-- The v1 commands have options of the same names that set the flags of
-- @v1-install@. These are defined apart from those.
buildOnlyOptions :: ShowOrParseArgs -> [OptionField ProjectConfigBuildOnly]
buildOnlyOptions showOrParseArgs =
  [ option
      []
      ["dry-run"]
      "Do not install anything, only print what would be installed."
      projectConfigDryRun
      (\v flags -> flags{projectConfigDryRun = v})
      trueArg
  , option
      []
      ["only-download"]
      "Do not build anything, only fetch the packages."
      projectConfigOnlyDownload
      (\v flags -> flags{projectConfigOnlyDownload = v})
      trueArg
  , option
      []
      ["only-dependencies"]
      "Build only the target dependencies"
      projectConfigOnlyDeps
      (\v flags -> flags{projectConfigOnlyDeps = v})
      (yesNoOpt showOrParseArgs)
  , option
      []
      ["dependencies-only"]
      "A synonym for --only-dependencies"
      projectConfigOnlyDeps
      (\v flags -> flags{projectConfigOnlyDeps = v})
      (yesNoOpt showOrParseArgs)
  , option
      []
      ["build-summary"]
      "Save build summaries to file (name template can use $pkgid, $compiler, $os, $arch)"
      projectConfigSummaryFile
      (\v flags -> flags{projectConfigSummaryFile = v})
      (reqArg' "TEMPLATE" (\x -> toNubList [toPathTemplate x]) (map fromPathTemplate . fromNubList))
  , option
      []
      ["build-log"]
      "Log all builds to file (name template can use $pkgid, $compiler, $os, $arch)"
      projectConfigLogFile
      (\v flags -> flags{projectConfigLogFile = v})
      ( reqArg'
          "TEMPLATE"
          (toFlag . toPathTemplate)
          (flagToList . fmap fromPathTemplate)
      )
  , option
      []
      ["remote-build-reporting"]
      "Generate build reports to send to a remote server (none, anonymous or detailed)."
      projectConfigBuildReports
      (\v flags -> flags{projectConfigBuildReports = v})
      ( reqArg
          "LEVEL"
          ( parsecToReadE
              (const "report level must be 'none', 'anonymous' or 'detailed'")
              (toFlag `fmap` parsec)
          )
          (flagToList . fmap prettyShow)
      )
  , option
      []
      ["report-planning-failure"]
      "Generate build reports when the dependency solver fails. This is used by the Hackage build bot."
      projectConfigReportPlanningFailure
      (\v flags -> flags{projectConfigReportPlanningFailure = v})
      trueArg
  , option
      []
      ["semaphore"]
      "Use a semaphore so GHC can compile components in parallel"
      projectConfigUseSemaphore
      (\v flags -> flags{projectConfigUseSemaphore = v})
      (yesNoOpt showOrParseArgs)
  , optionNumJobs
      projectConfigNumJobs
      (\v flags -> flags{projectConfigNumJobs = v})
  , option
      []
      ["keep-going"]
      "After a build failure, continue to build other unaffected packages."
      projectConfigKeepGoing
      (\v flags -> flags{projectConfigKeepGoing = v})
      trueArg
  , option
      []
      ["offline"]
      "Don't download packages from the Internet."
      projectConfigOfflineMode
      (\v flags -> flags{projectConfigOfflineMode = v})
      (yesNoOpt showOrParseArgs)
  , option
      []
      ["build-timings"]
      "Print elapsed time for each build phase."
      projectConfigBuildTimings
      (\v flags -> flags{projectConfigBuildTimings = v})
      (yesNoOpt showOrParseArgs)
  ]

-- | The options that the nix-style commands borrow from the v1 commands
-- and from @Setup@. These set the flags of those commands, which are
-- converted to the project configuration afterwards.
borrowedOptions :: ShowOrParseArgs -> [OptionField (NixStyleFlags a)]
borrowedOptions showOrParseArgs =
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
      (selectOptions installOptionNames (const False) $ installOptions showOrParseArgs)
    ++ liftOptions haddockFlags set4 (haddockOptions showOrParseArgs)
    ++ liftOptions testFlags set5 (testOptions showOrParseArgs)
    ++ liftOptions benchmarkFlags set6 (benchmarkOptions showOrParseArgs)
  where
    set1 x flags = flags{configFlags = x}
    set2 x flags = flags{configExFlags = x}
    set3 x flags = flags{installFlags = x}
    set4 x flags = flags{haddockFlags = x}
    set5 x flags = flags{testFlags = x}
    set6 x flags = flags{benchmarkFlags = x}

-- Note [v2 Hidden Flags]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- For v2 commands, we reuse the configure options from v1 commands which in
-- turn reuse the ones from Cabal's Setup.hs interface. We only take those in
-- 'configureOptionNames'. For the others, see 'excludedConfigureOptionNames'.

-- | Keep the options whose name is listed or satisfies the predicate.
selectOptions :: [String] -> (String -> Bool) -> [OptionField a] -> [OptionField a]
selectOptions names p = filter (\o -> optionName o `elem` names || p (optionName o))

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
  , -- build-phase settings, which nix-style commands have as
    -- 'buildOnlyOptions'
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
    , buildOnlyFlags = mempty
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
