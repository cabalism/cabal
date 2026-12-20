-- | Tests of which options of a command depend on the order they are given
-- in.
--
-- The options are sorted into groups. Options in different groups can be
-- given in any order with the same result. Within a group the order
-- matters, as with @--enable-tests --disable-tests@, where the last one
-- wins.
--
-- Most groups are a single option. 'sharedGroups' lists the others, and
-- 'exceptions' shows each of them as an expected failure. An option that
-- starts to depend on an option outside its group fails 'orderTest', and a
-- group that no longer needs to be one fails 'groupsTest'.
--
-- Giving an option also leaves alone what the options of other groups
-- show, which 'othersTest' checks. 'setsOthers' lists the options that set
-- other options as well, and 'defaults' what each command shows before any
-- option is given.
--
-- The rest of the tests are of behaviour that a parser would have to keep.
-- 'repeatTest' is for an option given twice, 'acceptedTest' for a value
-- that is accepted and only later found to be bad, 'roundTripTest' for
-- showing the flags as options and parsing those, and two tables list the
-- names that begin another name and the options with an optional argument.
--
-- 'positiveNegativeTest' checks the positive and the negative spelling of
-- each option that has both against each other, and
-- 'negativeSameAsPositive' lists the options that fail it.
module UnitTests.Distribution.Client.CmdOptionOrder (tests) where

import Distribution.ReadE (runReadE)
import Distribution.Simple.Command
  ( CommandParse (..)
  , CommandUI (..)
  , OptDescr (..)
  , OptionField (..)
  , ShowOrParseArgs (ParseArgs)
  , commandParseArgs
  , commandShowOptions
  )
import Distribution.Utils.Generic (ordNub)
import Distribution.Verbosity (VerbosityFlags)

import qualified Distribution.Client.CmdBench as CmdBench
import qualified Distribution.Client.CmdBuild as CmdBuild
import qualified Distribution.Client.CmdClean as CmdClean
import qualified Distribution.Client.CmdConfigure as CmdConfigure
import qualified Distribution.Client.CmdExec as CmdExec
import qualified Distribution.Client.CmdFreeze as CmdFreeze
import qualified Distribution.Client.CmdGenBounds as CmdGenBounds
import qualified Distribution.Client.CmdHaddock as CmdHaddock
import qualified Distribution.Client.CmdHaddockProject as CmdHaddockProject
import qualified Distribution.Client.CmdInstall as CmdInstall
import Distribution.Client.CmdInstall.ClientInstallFlags (ClientInstallFlags)
import qualified Distribution.Client.CmdListBin as CmdListBin
import qualified Distribution.Client.CmdOutdated as CmdOutdated
import qualified Distribution.Client.CmdPath as CmdPath
import qualified Distribution.Client.CmdRepl as CmdRepl
import qualified Distribution.Client.CmdRun as CmdRun
import qualified Distribution.Client.CmdSdist as CmdSdist
import qualified Distribution.Client.CmdTarget as CmdTarget
import qualified Distribution.Client.CmdTest as CmdTest
import qualified Distribution.Client.CmdUpdate as CmdUpdate
import Distribution.Client.ManpageFlags (ManpageFlags)
import Distribution.Client.NixStyleOptions (NixStyleFlags)
import qualified Distribution.Client.Setup as Setup
import qualified Distribution.Simple.Setup as Cabal

import Control.Applicative ((<|>))
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (filterM)
import Data.Either (isRight)
import Data.List (find, isPrefixOf, isSuffixOf, mapAccumL, sort, (\\))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import Test.Tasty
import Test.Tasty.ExpectedFailure (expectFailBecause)
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

tests :: [TestTree]
tests =
  [ testGroup "options in different groups can be given in any order" (map orderTest commands)
  , testGroup "every option in a shared group depends on another in it" (map groupsTest commands)
  , testGroup "the exceptions, two options that mean the same in either order" (map exceptionTest exceptions)
  , testGroup "the options shown before any are given" (map defaultsTest commands)
  , testGroup "an option leaves what the other groups show alone" (map othersTest commands)
  , testGroup "the negative of an option differs from the positive, and the last one wins" (map positiveNegativeTest commands)
  , noPreferOldestTest
  , testGroup "an option given twice adds to a list or the last one wins" (map repeatTest commands)
  , buildDependsTwiceTest
  , testGroup "a value the option accepts can be shown" (map acceptedTest commands)
  , testGroup "the options shown parse back to the same" (map roundTripTest commands)
  , testGroup "no two options of a command have the same name" (map duplicatesTest commands)
  , testCase "the names that begin another name" $ Map.toList (Map.fromListWith (\new old -> sort (ordNub (old ++ new))) (concatMap beginAnother commands)) @?= namesThatBeginAnother
  , testCase "the options with an optional argument" $ sort (ordNub (concatMap optionalArguments commands)) @?= optionalArgumentOptions
  ]

-- | The exceptions found, one or two for each of the groups of more than
-- one option. Each is a command, two of its options, and why their order
-- matters. Only the first is a bug.
--
-- The arguments for GHC are passed on in the order given, whichever of the
-- two options each came with.
--
-- >>> changesFor CmdBuild.buildCommand ["--ghc-option=a", "--ghc-options=b"]
-- Just ["--ghc-option=a","--ghc-option=b"]
--
-- >>> changesFor CmdBuild.buildCommand ["--ghc-options=b", "--ghc-option=a"]
-- Just ["--ghc-option=b","--ghc-option=a"]
--
-- With two options for one setting, the last one wins.
--
-- >>> changesFor CmdBuild.buildCommand ["--prefer-oldest", "--prefer-version=latest"]
-- Just ["--prefer-version=latest"]
--
-- >>> changesFor CmdBuild.buildCommand ["--prefer-version=latest", "--prefer-oldest"]
-- Just ["--prefer-oldest","--prefer-version=oldest"]
--
-- The bug is that @--ignore-project@ takes effect when it comes first and
-- is switched off when it comes second.
--
-- >>> changesFor CmdSdist.sdistCommand ["--ignore-project", "--project-file=x"]
-- Just ["--project-file=x","--ignore-project"]
--
-- >>> changesFor CmdSdist.sdistCommand ["--project-file=x", "--ignore-project"]
-- Just ["--project-file=x"]
exceptions :: [(SomeCommand, String, String, String)]
exceptions =
  [ -- --ignore-project takes effect when it comes first, and is itself
    -- ignored when it comes second.
    (sdist, "--ignore-project", "--project-file=x", "#12651")
  , (sdist, "--ignore-project", "--project-dir=x", "#12651")
  , -- The singular and the plural option add to one list, so the arguments
    -- are passed on in the order they were given. This holds for each
    -- program, for tests and for benchmarks.
    (build, "--ghc-option=a", "--ghc-options=b", passedOnInOrder)
  , (test, "--test-option=a", "--test-options=b", passedOnInOrder)
  , -- Two names for one setting, kept as two options.
    (build, "--only-dependencies", "--no-dependencies-only", lastOneWins)
  , -- Both say which versions the solver prefers.
    (build, "--prefer-oldest", "--prefer-version=latest", lastOneWins)
  ]
  where
    sdist = SomeCommand CmdSdist.sdistCommand
    build = SomeCommand CmdBuild.buildCommand
    test = SomeCommand CmdTest.testCommand
    passedOnInOrder = "by design, the arguments are passed on in the order given"
    lastOneWins = "by design, the last one wins"

-- | An exception as a failure of what 'orderTest' expects of options in
-- different groups, were the two options not in one group. Parse them in
-- both orders and expect the same flags.
exceptionTest :: (SomeCommand, String, String, String) -> TestTree
exceptionTest (SomeCommand command, a, b, why) =
  expectFailBecause why . testCase (unwords [commandName command, a, b]) $
    changesFor command [a, b] @?= changesFor command [b, a]

-- | The flags a command has after parsing these arguments, shown as
-- options, or 'Nothing' if they are rejected. The flags are shown in the
-- order the command lists its options, not the order of the arguments.
flagsFor :: CommandUI flags -> [String] -> Maybe [String]
flagsFor command args = case commandParseArgs command False args of
  CommandReadyToGo (setFlags, _) -> Just (commandShowOptions command (setFlags (commandDefaultFlags command)))
  _ -> Nothing

-- | What 'flagsFor' shows without the options the command shows before any
-- are given, which leaves what the arguments changed. An option put back
-- to what it was before is left out.
changesFor :: CommandUI flags -> [String] -> Maybe [String]
changesFor command args = (\\ fromMaybe [] (flagsFor command [])) <$> flagsFor command args

-- | A command whose flags type is hidden, so the commands can be listed.
--
-- Each command has its own type of flags. @Setup.listCommand@ is a
-- @CommandUI ListFlags@ and @Setup.infoCommand@ is a @CommandUI InfoFlags@,
-- for instance. The elements of a list have one type, so these cannot be
-- put in a list as they are. The constructor hides the flags type, and
-- has to be applied to each command before it goes in the list. Mapping
-- the constructor over a list of the commands would need that list first.
--
-- Each command in the lists is given with its type, to show what is
-- hidden. Four are not, as their modules do not export the type of their
-- flags. These are @v2-clean@, @v2-sdist@, @v2-outdated@ and @path@.
data SomeCommand = forall flags. SomeCommand (CommandUI flags)

-- | The commands of cabal-install.
commands :: [SomeCommand]
commands = v2Commands ++ otherCommands

-- | The commands that are not v2 commands. The v1 commands come after the
-- others.
--
-- Each command is wrapped on its own, as the type of each is different.
-- See 'SomeCommand'.
otherCommands :: [SomeCommand]
otherCommands =
  [ SomeCommand (Setup.listCommand :: CommandUI Setup.ListFlags)
  , SomeCommand (Setup.infoCommand :: CommandUI Setup.InfoFlags)
  , SomeCommand (Setup.fetchCommand :: CommandUI Setup.FetchFlags)
  , SomeCommand (Setup.getCommand :: CommandUI Setup.GetFlags)
  , SomeCommand (Setup.unpackCommand :: CommandUI Setup.GetFlags)
  , SomeCommand (Setup.checkCommand :: CommandUI Setup.CheckFlags)
  , SomeCommand (Setup.uploadCommand :: CommandUI Setup.UploadFlags)
  , SomeCommand (Setup.reportCommand :: CommandUI Setup.ReportFlags)
  , SomeCommand (Setup.initCommand :: CommandUI Setup.InitFlags)
  , SomeCommand (Setup.userConfigCommand :: CommandUI Setup.UserConfigFlags)
  , SomeCommand CmdPath.pathCommand -- CmdPath does not export PathFlags.
  , SomeCommand (Cabal.hscolourCommand :: CommandUI Cabal.HscolourFlags)
  , SomeCommand (Setup.formatCommand :: CommandUI (Cabal.Flag VerbosityFlags))
  , SomeCommand (Setup.actAsSetupCommand :: CommandUI Setup.ActAsSetupFlags)
  , SomeCommand (Setup.manpageCommand :: CommandUI ManpageFlags)
  , SomeCommand (CmdListBin.listbinCommand :: CommandUI (NixStyleFlags ()))
  , SomeCommand (Setup.configureExCommand :: CommandUI (Setup.ConfigFlags, Setup.ConfigExFlags))
  , SomeCommand (Setup.genBoundsCommand :: CommandUI Setup.FreezeFlags)
  , SomeCommand (Setup.buildCommand :: CommandUI Setup.BuildFlags)
  , SomeCommand (Setup.replCommand :: CommandUI Cabal.ReplFlags)
  , SomeCommand (Setup.freezeCommand :: CommandUI Setup.FreezeFlags)
  , SomeCommand (Setup.haddockCommand :: CommandUI Cabal.HaddockFlags)
  , SomeCommand (Setup.installCommand :: CommandUI (Setup.ConfigFlags, Setup.ConfigExFlags, Setup.InstallFlags, Cabal.HaddockFlags, Cabal.TestFlags, Cabal.BenchmarkFlags))
  , SomeCommand (Setup.runCommand :: CommandUI Setup.BuildFlags)
  , SomeCommand (Setup.testCommand :: CommandUI (Setup.BuildFlags, Cabal.TestFlags))
  , SomeCommand (Setup.benchmarkCommand :: CommandUI (Setup.BuildFlags, Cabal.BenchmarkFlags))
  , SomeCommand (Setup.cleanCommand :: CommandUI Cabal.CleanFlags)
  , SomeCommand (Setup.copyCommand :: CommandUI Cabal.CopyFlags)
  , SomeCommand (Setup.registerCommand :: CommandUI Cabal.RegisterFlags)
  , SomeCommand (Setup.reconfigureCommand :: CommandUI (Setup.ConfigFlags, Setup.ConfigExFlags))
  ]

-- | The v2 commands.
v2Commands :: [SomeCommand]
v2Commands =
  [ SomeCommand (CmdConfigure.configureCommand :: CommandUI (NixStyleFlags ()))
  , SomeCommand (CmdUpdate.updateCommand :: CommandUI (NixStyleFlags ()))
  , SomeCommand (CmdBuild.buildCommand :: CommandUI (NixStyleFlags CmdBuild.BuildFlags))
  , SomeCommand (CmdRepl.replCommand :: CommandUI (NixStyleFlags CmdRepl.ReplFlags))
  , SomeCommand (CmdFreeze.freezeCommand :: CommandUI (NixStyleFlags ()))
  , SomeCommand (CmdHaddock.haddockCommand :: CommandUI (NixStyleFlags CmdHaddock.ClientHaddockFlags))
  , SomeCommand (CmdHaddockProject.haddockProjectCommand :: CommandUI Cabal.HaddockProjectFlags)
  , SomeCommand (CmdInstall.installCommand :: CommandUI (NixStyleFlags ClientInstallFlags))
  , SomeCommand (CmdRun.runCommand :: CommandUI (NixStyleFlags ()))
  , SomeCommand (CmdTest.testCommand :: CommandUI (NixStyleFlags ()))
  , SomeCommand (CmdBench.benchCommand :: CommandUI (NixStyleFlags ()))
  , SomeCommand (CmdExec.execCommand :: CommandUI (NixStyleFlags ()))
  , SomeCommand CmdClean.cleanCommand -- CmdClean does not export CleanFlags.
  , SomeCommand CmdSdist.sdistCommand -- CmdSdist does not export SdistFlags.
  , SomeCommand (CmdTarget.targetCommand :: CommandUI (NixStyleFlags ()))
  , SomeCommand (CmdGenBounds.genBoundsCommand :: CommandUI (NixStyleFlags CmdGenBounds.GenBoundsFlags))
  , SomeCommand CmdOutdated.outdatedCommand -- CmdOutdated does not export OutdatedFlags.
  ]

-- | The groups of more than one option, by option name, besides those that
-- 'programGroup' finds. 'exceptions' has an example of each.
sharedGroups :: [[String]]
sharedGroups =
  [ -- Two names for one setting.
    ["only-dependencies", "dependencies-only"]
  , -- Both set the solver's preference for versions.
    ["prefer-oldest", "prefer-version"]
  , -- For the fetch command, one setting.
    ["dependencies", "no-dependencies"]
  , -- For the init command, the kind of package.
    ["lib", "exe", "libandexe"]
  , -- Whether --ignore-project takes effect depends on whether the other
    -- two came before it, see #12651.
    ["project-dir", "project-file", "ignore-project"]
  ]

-- | The singular and plural options for the arguments to pass on, such as
-- @--ghc-option@ and @--ghc-options@ or @--test-option@ and
-- @--test-options@, add to one list. The arguments are passed on in the
-- order they were given.
programGroup :: String -> Maybe String
programGroup name
  | "-options" `isSuffixOf` name = Just (init name)
  | "-option" `isSuffixOf` name = Just name
  | otherwise = Nothing

-- | The group an option is in, named after one of its options.
groupOf :: String -> String
groupOf name =
  fromMaybe name (programGroup name <|> (listToMaybe =<< find (name `elem`) sharedGroups))

-- | An option with a value, as it could be given on the command line, and
-- what it does to the flags.
data Edit flags = Edit
  { editOption :: String
  -- ^ The name of the option.
  , editLabel :: String
  -- ^ The option as it would be typed.
  , editSetter :: flags -> flags
  }

instance Show (Edit flags) where
  show = editLabel

-- | Each option of the command with one or two values. An option that takes
-- an argument gets two values, so that a list the option adds to shows the
-- order they were added in.
--
-- Some readers accept a value that is only found to be bad when the flags
-- are shown, so each candidate is tried on the default flags first.
edits :: CommandUI flags -> IO [Edit flags]
edits command = filter ((`notElem` failTogether) . editOption) . concat <$> traverse keepValid (candidates command)
  where
    keepValid (keep, cs) = take keep <$> filterM (valid command) cs

-- | The options left out of every test here, as the setter of each calls
-- 'error' when another option was given before it. For the copy command
-- @--target-package-db@ does that after @--destdir@.
failTogether :: [String]
failTogether = ["target-package-db"]

-- | Whether the flags can be shown after this option.
valid :: CommandUI flags -> Edit flags -> IO Bool
valid command e = isRight <$> (try (evaluate (length (concat (shown command [e])))) :: IO (Either SomeException Int))

-- | For each option, the values to try and how many of them to keep.
candidates :: CommandUI flags -> [(Int, [Edit flags])]
candidates command =
  found
  where
    found =
      [ (keep, [Edit name lbl setter | (lbl, setter) <- cs])
      | (n, OptionField name descrs) <- zip [0 :: Int ..] (commandOptions command ParseArgs)
      , descr <- descrs
      , (keep, cs) <- descrEdits n descr
      ]

    descrEdits n descr = case descr of
      ReqArg _ names _ reader _ -> [(2, withValues n names reader)]
      OptArg _ names _ reader def _ -> [(1, [(spelling names, def)]), (1, withValues n names reader)]
      ChoiceOpt choices -> [(1, [(spelling names, setter)]) | (_, names, setter, _) <- choices]
      BoolOpt _ true false set _ -> [(1, [(spelling names, set value)]) | (names, value) <- [(true, True), (false, False)], names /= ([], [])]

    withValues n names reader = [(spelling names ++ "=" ++ value, setter) | value <- values n, Right setter <- [runReadE reader value]]

    -- Values of its own for an option that takes any text, then the sample
    -- values for the options that are particular.
    values n = ["a" ++ show n, "b" ++ show n] ++ concat sampleValues

    spelling (shorts, longs) = case (longs, shorts) of
      (long : _, _) -> "--" ++ long
      (_, short : _) -> ['-', short]
      _ -> ""

-- | Values for the options that do not take any text. Each row has the
-- values for the options named beside it, which accept no other value here.
-- A row with two values lets its options be given twice with different
-- values.
sampleValues :: [[String]]
sampleValues =
  [ ["1", "2"] -- --verbose, --jobs, --max-backjumps, --cabal-lib-version
  , ["always", "never"] -- --test-show-details, --overwrite-policy, --write-ghc-environment-files
  , ["foo ==1.0", "foo ==2.0"] -- --constraint
  , ["HEAD", "2020-01-01T00:00:00Z"] -- --index-state
  , ["Sig=foo-1.0:Impl", "Sig=foo-2.0:Impl"] -- --instantiate-with
  , ["copy", "symlink"] -- --install-method
  , ["latest", "oldest"] -- --prefer-version
  , ["legacy", "parsec"] -- --project-file-parser
  , ["modular"] -- --solver, which accepts nothing else
  , ["none", "anonymous"] -- --remote-build-reporting
  , ["none", "all"] -- --reject-unconstrained-dependencies
  ]

-- | The flags after the options are given in this order, shown as options.
shown :: CommandUI flags -> [Edit flags] -> [String]
shown command =
  commandShowOptions command . foldr editSetter (commandDefaultFlags command) . reverse

-- | Some options in one order and in another. The second order keeps the
-- options of each group in the order they have in the first.
data Orders flags = Orders [(Int, Edit flags)] [(Int, Edit flags)]

instance Show (Orders flags) where
  show (Orders xs ys) = unlines [unwords (map (show . snd) xs), unwords (map (show . snd) ys)]

-- | Either a few options, so that one cannot hide what another does, or up
-- to all of them.
genOrders :: [Edit flags] -> Gen (Orders flags)
genOrders es = do
  count <- oneof [choose (2, 4), choose (2, length es)]
  xs <- take count <$> shuffle (zip [0 ..] es)
  ys <- shuffle xs
  pure (Orders xs (withinGroups xs ys))

-- | Put the options of each group back in the order they have in the first
-- list, leaving each group at the positions it has in the second.
withinGroups :: [(Int, Edit flags)] -> [(Int, Edit flags)] -> [(Int, Edit flags)]
withinGroups xs = snd . mapAccumL next (Map.fromListWith (flip (++)) [(group x, [x]) | x <- xs])
  where
    group = groupOf . editOption . snd
    next queues y = case Map.lookup (group y) queues of
      Just (x : rest) -> (Map.insert (group y) rest queues, x)
      _ -> (queues, y)

-- | Leave one option out of both orders.
shrinkOrders :: Orders flags -> [Orders flags]
shrinkOrders (Orders xs ys) =
  [Orders (without i xs) (without i ys) | length xs > 2, (i, _) <- xs]
  where
    without i = filter ((/= i) . fst)

-- | Any number of the options give the same flags in any order that keeps
-- the order within each group.
orderTest :: SomeCommand -> TestTree
orderTest (SomeCommand command) =
  withResource (edits command) (const (pure ())) $ \getEdits ->
    testProperty (commandName command) . idempotentIOProperty $ do
      es <- getEdits
      pure . forAllShrink (genOrders es) shrinkOrders $ \(Orders xs ys) ->
        shown command (map snd xs) === shown command (map snd ys)

-- | Each option in a group of more than one must depend on the order it has
-- with another option of the group, or it does not belong in the group. A
-- group of 'sharedGroups' is only checked for a command that has all of its
-- options, as not every command has @--ignore-project@.
groupsTest :: SomeCommand -> TestTree
groupsTest (SomeCommand command) =
  testCase (commandName command) $ do
    es <- edits command
    let byGroup = Map.fromListWith (flip (++)) [(groupOf (editOption e), [e]) | e <- es]
        independent =
          [ name
          | members <- Map.elems byGroup
          , let names = ordNub (map editOption members)
          , length names > 1
          , all (all (`elem` names)) (filter (any (`elem` names)) sharedGroups)
          , name <- names
          , and
              [ shown command [a, b] == shown command [b, a]
              | a <- members
              , editOption a == name
              , b <- members
              , editOption b /= name
              ]
          ]
    assertEqual "options that do not depend on the order within their group" [] independent

-- | The options each command shows before any are given. These are the
-- options whose flag starts out set, and they differ from command to
-- command. Every result of 'flagsFor' for the command has them, until an
-- option that is given replaces one.
--
-- >>> flagsFor CmdSdist.sdistCommand []
-- Just ["--no-ignore-project","--verbose=1"]
--
-- >>> flagsFor CmdSdist.sdistCommand ["--verbose=2"]
-- Just ["--no-ignore-project","--verbose=2"]
--
-- >>> flagsFor CmdBuild.buildCommand []
-- Just ["--no-only-configure"]
--
-- >>> flagsFor CmdConfigure.configureCommand []
-- Just []
defaults :: [(String, [String])]
defaults =
  [ ("v2-configure", [])
  , ("v2-update", ["--no-ignore-project"])
  , ("v2-build", ["--no-only-configure"])
  , ("v2-repl", ["--no-ignore-project"])
  , ("v2-freeze", ["--no-ignore-project"])
  , ("v2-haddock", ["--no-ignore-project"])
  , ("v2-haddock-project", ["--verbose=1", "--output=./haddocks"])
  , ("v2-install", ["--no-ignore-project"])
  , ("v2-run", ["--no-ignore-project"])
  , ("v2-test", ["--no-ignore-project"])
  , ("v2-bench", ["--no-ignore-project"])
  , ("v2-exec", [])
  , ("v2-clean", ["--verbose=1", "--save-config"])
  , ("v2-sdist", ["--no-ignore-project", "--verbose=1"])
  , ("v2-target", ["--no-ignore-project"])
  , ("v2-gen-bounds", [])
  , ("v2-outdated", ["--no-ignore-project"])
  , ("list", ["--verbose=1", "--ignore-case"])
  , ("info", ["--verbose=1"])
  , ("fetch", ["--verbose=1", "--dependencies", "--disable-tests", "--disable-benchmarks", "--solver=modular", "--max-backjumps=4000", "--no-reorder-goals", "--count-conflicts", "--fine-grained-conflicts", "--no-minimize-conflict-set", "--no-independent-goals", "--prefer-version=installed-or-latest", "--no-shadow-installed-packages", "--no-strong-flags", "--no-allow-boot-library-installs", "--reject-unconstrained-dependencies=none"])
  , ("get", ["--verbose=1"])
  , ("unpack", ["--verbose=1"])
  , ("check", ["--verbose=1"])
  , ("upload", ["--verbose=1"])
  , ("report", ["--verbose=1"])
  , ("init", ["--verbose=1"])
  , ("user-config", ["--verbose=1"])
  , ("path", ["--no-ignore-project"])
  , ("hscolour", ["--verbose=1"])
  , ("format", [])
  , ("act-as-setup", ["--build-type=Simple"])
  , ("man", ["--verbose=1"])
  , ("list-bin", ["--no-ignore-project"])
  , ("configure", ["--solver=modular"])
  , ("gen-bounds", ["--verbose=1"])
  , ("build", ["--verbose=1"])
  , ("repl", ["--verbose=1"])
  , ("freeze", ["--verbose=1", "--disable-tests", "--disable-benchmarks", "--solver=modular", "--max-backjumps=4000", "--no-reorder-goals", "--count-conflicts", "--fine-grained-conflicts", "--no-minimize-conflict-set", "--no-independent-goals", "--prefer-version=installed-or-latest", "--no-shadow-installed-packages", "--no-strong-flags", "--no-allow-boot-library-installs", "--reject-unconstrained-dependencies=none"])
  , ("haddock", ["--verbose=1"])
  , ("install", [])
  , ("run", [])
  , ("test", ["--verbose=1", "--verbose=1", "--log=$pkgid-$test-suite.log", "--machine-log=$pkgid.log", "--show-details=direct"])
  , ("bench", ["--verbose=1", "--verbose=1"])
  , ("clean", ["--verbose=1"])
  , ("copy", ["--verbose=1"])
  , ("register", ["--verbose=1"])
  , ("reconfigure", [])
  ]

-- | Before any options are given, the command shows the options that
-- 'defaults' has for it.
defaultsTest :: SomeCommand -> TestTree
defaultsTest (SomeCommand command) =
  testCase (commandName command) $
    Just (flagsFor command []) @?= lookup (commandName command) (map (fmap Just) defaults)

-- | What the options of each group show after the options are given in
-- this order.
shownByGroup :: CommandUI flags -> [Edit flags] -> Map.Map String [String]
shownByGroup command es =
  Map.fromListWith
    (flip (++))
    [ (groupOf name, commandShowOptions command{commandOptions = const [field]} flags)
    | field@(OptionField name _) <- commandOptions command ParseArgs
    ]
  where
    flags = foldr editSetter (commandDefaultFlags command) (reverse es)

-- | Either a few options or up to all of them, in any order.
genSome :: [Edit flags] -> Gen [Edit flags]
genSome es = do
  count <- oneof [choose (1, 3), choose (1, length es)]
  take count <$> shuffle es

-- | The options that set other options as well, by option name.
--
-- >>> changesFor CmdHaddock.haddockCommand ["--haddock-all"]
-- Just ["--haddock-executables","--haddock-tests","--haddock-benchmarks","--haddock-all"]
--
-- >>> changesFor CmdHaddockProject.haddockProjectCommand ["--executables", "--tests", "--benchmarks", "--foreign-libraries"]
-- Just ["--executables","--tests","--benchmarks","--foreign-libraries","--all"]
setsOthers :: [(String, [String])]
setsOthers =
  [ ("haddock-all", ["haddock-executables", "haddock-tests", "haddock-benchmarks"])
  , -- For the haddock-project command, --all sets the four, and the four
    -- together show as --all too.
    ("all", allParts)
  ]
    ++ [(part, ["all"]) | part <- allParts]
    ++
    -- For the get command, two names for one setting.
    [ ("only-package-description", ["package-description-only"])
    , ("package-description-only", ["only-package-description"])
    ]
  where
    allParts = ["executables", "tests", "benchmarks", "foreign-libraries"]

-- | The groups an option can change, which are its own and those of the
-- options it sets.
groupsOf :: String -> [String]
groupsOf name = map groupOf (name : fromMaybe [] (lookup name setsOthers))

-- | After any number of options, each group that none of them can change
-- shows what it showed before.
othersTest :: SomeCommand -> TestTree
othersTest (SomeCommand command) =
  withResource (edits command) (const (pure ())) $ \getEdits ->
    testProperty (commandName command) . idempotentIOProperty $ do
      es <- getEdits
      pure . forAllShrink (genSome es) (shrinkList (const [])) $ \given ->
        let others = (`Map.withoutKeys` Set.fromList (concatMap (groupsOf . editOption) given))
            changed = Map.filter (uncurry (/=)) (Map.intersectionWith (,) (others (shownByGroup command [])) (others (shownByGroup command given)))
         in changed === Map.empty

-- | The options whose negative spelling does what the positive spelling
-- does.
--
-- The setter of @--prefer-oldest@ does not look at whether it was given as
-- positive or as negative, so @--no-prefer-oldest@ prefers the oldest
-- versions too.
--
-- >>> changesFor CmdBuild.buildCommand ["--prefer-oldest"]
-- Just ["--prefer-oldest","--prefer-version=oldest"]
--
-- >>> changesFor CmdBuild.buildCommand ["--no-prefer-oldest"]
-- Just ["--prefer-oldest","--prefer-version=oldest"]
negativeSameAsPositive :: [String]
negativeSameAsPositive = ["prefer-oldest"]

-- | For each option of the command with a positive and a negative
-- spelling, the negative differs from the positive, and when both are given
-- the last one wins. The options of 'negativeSameAsPositive' are the only
-- ones that fail this.
positiveNegativeTest :: SomeCommand -> TestTree
positiveNegativeTest (SomeCommand command) =
  testCase (commandName command) $
    assertEqual "options and what is wrong with each" expected problems
  where
    shownAfter = commandShowOptions command . foldr ($) (commandDefaultFlags command) . reverse
    options =
      [ (name, set True, set False)
      | OptionField name descrs <- commandOptions command ParseArgs
      , BoolOpt _ _ negativeNames set _ <- descrs
      , negativeNames /= ([], [])
      ]
    expected = [(name, "the negative is the same as the positive") | (name, _, _) <- options, name `elem` negativeSameAsPositive]
    problems =
      [ (name, problem)
      | (name, positive, negative) <- options
      , problem <-
          ["the negative is the same as the positive" | shownAfter [positive] == shownAfter [negative]]
            ++ ["the negative after the positive is not the negative" | shownAfter [positive, negative] /= shownAfter [negative]]
            ++ ["the positive after the negative is not the positive" | shownAfter [negative, positive] /= shownAfter [positive]]
      ]

-- | A known failure. @--no-prefer-oldest@ should change nothing, as the
-- oldest versions are not preferred to begin with.
noPreferOldestTest :: TestTree
noPreferOldestTest =
  expectFailBecause "--no-prefer-oldest prefers the oldest versions" . testCase "v2-build --no-prefer-oldest" $
    changesFor CmdBuild.buildCommand ["--no-prefer-oldest"] @?= Just []

-- | The options that, given twice, neither add to a list nor let the last
-- one win.
--
-- The setter of @--build-depends@ is handed the dependencies so far with
-- the new one added, and adds the dependencies so far to that again.
--
-- >>> changesFor CmdRepl.replCommand ["--build-depends=a", "--build-depends=b"]
-- Just ["--build-depends=a","--build-depends=b","--build-depends=a"]
repeatOddly :: [String]
repeatOddly = ["build-depends"]

-- | An option that takes an argument, given twice with different values,
-- shows either both values in the order given or the second value. The
-- options of 'repeatOddly' are the only ones that do neither.
repeatTest :: SomeCommand -> TestTree
repeatTest (SomeCommand command) =
  testCase (commandName command) $ do
    es <- edits command
    let changes = (\\ shown command []) . shown command
        twice = [(a, b) | (a, b) <- zip es (drop 1 es), editOption a == editOption b, all (('=' `elem`) . editLabel) [a, b]]
        odd' = ordNub [editOption a | (a, b) <- twice, changes [a, b] `notElem` [changes [a] ++ changes [b], changes [b]]]
    odd' @?= [name | name <- ordNub (map (editOption . fst) twice), name `elem` repeatOddly]

-- | A known failure. The first dependency is there twice.
buildDependsTwiceTest :: TestTree
buildDependsTwiceTest =
  expectFailBecause "--build-depends given twice repeats the first" . testCase "v2-repl --build-depends=a --build-depends=b" $
    changesFor CmdRepl.replCommand ["--build-depends=a", "--build-depends=b"] @?= Just ["--build-depends=a", "--build-depends=b"]

-- | The options that accept a value when parsing that is only found to be
-- bad later, with a call to 'error', when the flag is used. For these two
-- the argument is a level, and any text is accepted.
acceptedThenBad :: [String]
acceptedThenBad = ["optimization", "debug-info"]

-- | Each value an option accepts leaves flags that can be shown. The options
-- of 'acceptedThenBad' are the only ones with a value that fails this.
acceptedTest :: SomeCommand -> TestTree
acceptedTest (SomeCommand command) =
  testCase (commandName command) $ do
    let cs = concatMap snd (candidates command)
    bad <- filterM (fmap not . valid command) cs
    ordNub (map editOption bad) @?= [name | name <- ordNub (map editOption cs), name `elem` acceptedThenBad]

-- | The options that are left out of 'roundTripTest', as the flags they
-- leave do not parse back to the same flags.
--
-- The flags are shown in the order the command lists its options, which
-- puts @--project-file@ before @--ignore-project@, and in that order
-- @--ignore-project@ is ignored (#12651).
--
-- >>> flagsFor CmdSdist.sdistCommand ["--ignore-project", "--project-file=x"]
-- Just ["--project-file=x","--ignore-project","--verbose=1"]
--
-- >>> flagsFor CmdSdist.sdistCommand ["--project-file=x", "--ignore-project", "--verbose=1"]
-- Just ["--project-file=x","--no-ignore-project","--verbose=1"]
--
-- @--build-depends@ is in 'repeatOddly'.
--
-- For the get command, @--source-repository@ is shown as a Haskell value.
--
-- >>> changesFor Setup.getCommand ["--source-repository=head"]
-- Just ["--source-repository=RepoHead"]
shownDifferently :: [String]
shownDifferently = ["ignore-project", "build-depends", "source-repository"]

-- | The flags after any number of options, shown as options, parse back to
-- flags that are shown the same.
roundTripTest :: SomeCommand -> TestTree
roundTripTest (SomeCommand command)
  | commandName command `elem` map fst duplicateNames =
      -- The options shown by default are ambiguous, so nothing parses back.
      testCase (commandName command) $ flagsFor command (shown command []) @?= Nothing
roundTripTest (SomeCommand command) =
  withResource (edits command) (const (pure ())) $ \getEdits ->
    testProperty (commandName command) . idempotentIOProperty $ do
      es <- filter ((`notElem` shownDifferently) . editOption) <$> getEdits
      pure . forAllShrink (genSome es) (shrinkList (const [])) $ \given ->
        flagsFor command (shown command given) === Just (shown command given)

-- | The long names that another long name of the same command begins
-- with, each with the names it begins. Each is taken as itself, not as an
-- abbreviation of a longer name.
--
-- The test expects 'beginAnother' to find these and no others, over all
-- the commands. For one command it finds the names of that command.
--
-- >>> beginAnother (SomeCommand CmdSdist.sdistCommand)
-- [("project-file",["project-file-parser"])]
--
-- A name in the table is found, with the names it begins. A table entry
-- that no command has would fail the test.
--
-- >>> lookup "lib" (beginAnother (SomeCommand CmdInstall.installCommand))
-- Just ["library-profiling-detail"]
--
-- A name that is not in the table is not found. A name that is found and
-- not in the table would fail the test too, so the names left out of the
-- table do not begin another name.
--
-- >>> lookup "dry-run" (beginAnother (SomeCommand CmdInstall.installCommand))
-- Nothing
namesThatBeginAnother :: [(String, [String])]
namesThatBeginAnother =
  [ "alex-option" `begins` ["alex-options"]
  , "ar-option" `begins` ["ar-options"]
  , "benchmark-option" `begins` ["benchmark-options"]
  , "c2hs-option" `begins` ["c2hs-options"]
  , "cpphs-option" `begins` ["cpphs-options"]
  , "disable-profiling" `begins` ["disable-profiling-shared"]
  , "doctest-option" `begins` ["doctest-options"]
  , "enable-profiling" `begins` ["enable-profiling-shared"]
  , "extra-lib-dirs" `begins` ["extra-lib-dirs-static"]
  , "gcc-option" `begins` ["gcc-options"]
  , "ghc" `begins` ["ghc-option", "ghc-options", "ghc-pkg-option", "ghc-pkg-options"]
  , "ghc-option" `begins` ["ghc-options"]
  , "ghc-pkg-option" `begins` ["ghc-pkg-options"]
  , "haddock-html" `begins` ["haddock-html-location"]
  , "haddock-hyperlink-source" `begins` ["haddock-hyperlink-sources"]
  , "haddock-option" `begins` ["haddock-options"]
  , "happy-option" `begins` ["happy-options"]
  , "hpc-option" `begins` ["hpc-options"]
  , "hsc2hs-option" `begins` ["hsc2hs-options"]
  , "hscolour-option" `begins` ["hscolour-options"]
  , "html" `begins` ["html-location"]
  , "hyperlink-source" `begins` ["hyperlink-sources"]
  , "ignore" `begins` ["ignore-project"]
  , "jhc-option" `begins` ["jhc-options"]
  , "ld-option" `begins` ["ld-options"]
  , "lib" `begins` ["libandexe", "library-profiling-detail"]
  , "only" `begins` ["only-download", "only-dependencies"]
  , "password" `begins` ["password-command"]
  , "pkg-config-option" `begins` ["pkg-config-options"]
  , "project-file" `begins` ["project-file-parser"]
  , "runghc-option" `begins` ["runghc-options"]
  , "strip-option" `begins` ["strip-options"]
  , "tar-option" `begins` ["tar-options"]
  , "test-option" `begins` ["test-options"]
  , "token" `begins` ["token-command"]
  , "with-ghc" `begins` ["with-ghc-pkg"]
  ]
  where
    begins name longerNames = (name, longerNames)

-- | The long names of a command that another of its long names begins
-- with, each with the names it begins.
beginAnother :: SomeCommand -> [(String, [String])]
beginAnother (SomeCommand command) =
  [(name, others) | name <- names, let others = [other | other <- names, name /= other, name `isPrefixOf` other], not (null others)]
  where
    names = ordNub [long | OptionField _ descrs <- commandOptions command ParseArgs, descr <- descrs, (_, longs) <- descrNames descr, long <- longs]

-- | The options with an optional argument, each with its names. Given
-- without an argument, each takes a default.
--
-- >>> changesFor CmdBuild.buildCommand ["-j"]
-- Just ["--jobs=$ncpus"]
--
-- >>> changesFor CmdBuild.buildCommand ["-j4"]
-- Just ["--jobs=4"]
optionalArgumentOptions :: [(String, [String])]
optionalArgumentOptions =
  [ ("allow-newer", ["--allow-newer"])
  , ("allow-older", ["--allow-older"])
  , ("debug-info", ["-g", "--enable-debug-info"])
  , ("gen-pkg-config", ["--gen-pkg-config"])
  , ("jobs", ["-j", "--jobs"])
  , ("minor", ["--minor"])
  , ("optimization", ["-O", "--enable-optimization", "--enable-optimisation"])
  , ("output", ["--output"])
  , ("prologue", ["--prologue"])
  , ("source-repository", ["-s", "--source-repository"])
  , ("verbose", ["-v", "--verbose"])
  ]

-- | The options of a command with an optional argument.
optionalArguments :: SomeCommand -> [(String, [String])]
optionalArguments (SomeCommand command) =
  [ (name, [['-', short] | short <- shorts] ++ ["--" ++ long | long <- longs])
  | OptionField name descrs <- commandOptions command ParseArgs
  , OptArg _ (shorts, longs) _ _ _ _ <- descrs
  ]

-- | The short and long names of each spelling of an option.
descrNames :: OptDescr flags -> [(String, [String])]
descrNames descr = case descr of
  ReqArg _ names _ _ _ -> [names]
  OptArg _ names _ _ _ _ -> [names]
  ChoiceOpt choices -> [names | (_, names, _, _) <- choices]
  BoolOpt _ positive negative _ _ -> [positive, negative]

-- | The commands with a name that two of their options have. The name is
-- then ambiguous, and the command rejects it.
--
-- >>> flagsFor Setup.benchmarkCommand ["--verbose=1"]
-- Nothing
duplicateNames :: [(String, [String])]
duplicateNames =
  [ ("test", common)
  , ("bench", common)
  ]
  where
    common = ["-v", "--verbose", "--builddir", "--distdir", "--distpref", "--cabal-file", "--keep-temp-files"]

-- | No name is a name of two options of the command. The commands of
-- 'duplicateNames' are the only ones that fail this.
duplicatesTest :: SomeCommand -> TestTree
duplicatesTest (SomeCommand command) =
  testCase (commandName command) $
    duplicates @?= fromMaybe [] (lookup (commandName command) duplicateNames)
  where
    names =
      [ name
      | OptionField _ descrs <- commandOptions command ParseArgs
      , descr <- descrs
      , (shorts, longs) <- descrNames descr
      , name <- [['-', short] | short <- shorts] ++ ["--" ++ long | long <- longs]
      ]
    duplicates = ordNub (names \\ ordNub names)
