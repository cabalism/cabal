-- | Where the project options say the project is, whatever order they are
-- given in, and which of them do not go together.
module UnitTests.Distribution.Client.ProjectFlags (tests) where

import Distribution.Client.Compat.Prelude
import Prelude ()

import Data.List (permutations)

import Distribution.Client.CmdRun (runCommand)
import Distribution.Client.NixStyleOptions (NixStyleFlags (projectFlags))
import Distribution.Client.ProjectFlags
  ( ProjectError (..)
  , ProjectFlags
  , ProjectLocation (..)
  , projectFlagsErrors
  , projectLocation
  )
import Distribution.Simple.Command
  ( CommandParse (..)
  , CommandUI (commandDefaultFlags)
  , commandParseArgs
  )

import Test.Tasty
import Test.Tasty.HUnit

tests :: [TestTree]
tests =
  [ testGroup "the options in any order" $
      [ testCase (if null args then "no options" else unwords args) $
        for_ (permutations args) $ \ordered ->
          assertEqual (unwords ordered) (Just expected) (located ordered)
      | (args, expected) <- cases
      ]
  , testCase "the errors are shown by the names of the options" $ do
      assertEqual "" (Just ["--ignore-project cannot be given with --project-file\n"]) $
        errors [ignore, file]
      assertEqual "" (Just ["--ignore-project cannot be given with --project-dir or --project-file\n"]) $
        errors [dir, ignore, file]
      assertEqual "" (Just []) (errors [dir, file])
  ]
  where
    errors = fmap projectFlagsErrors . flagsFor

-- | Each set of project options, and where they say the project is.
cases :: [([String], Either [ProjectError] ProjectLocation)]
cases =
  [ ([], Right (ProjectAt Nothing Nothing))
  , ([file], Right (ProjectAt Nothing (Just "other.project")))
  , ([dir], Right (ProjectAt (Just "sub") Nothing))
  , ([dir, file], Right (ProjectAt (Just "sub") (Just "other.project")))
  , ([ignore], Right NoProject)
  , ([ignore, file], Left [IgnoredProjectLocated Nothing (Just "other.project")])
  , ([ignore, dir], Left [IgnoredProjectLocated (Just "sub") Nothing])
  , ([ignore, dir, file], Left [IgnoredProjectLocated (Just "sub") (Just "other.project")])
  , ([notIgnore, file], Right (ProjectAt Nothing (Just "other.project")))
  ]

file, dir, ignore, notIgnore :: String
file = "--project-file=other.project"
dir = "--project-dir=sub"
ignore = "--ignore-project"
notIgnore = "--no-ignore-project"

-- | Where the project is when a nix-style command is given these options.
-- 'Nothing' is for options that do not parse.
--
-- >>> located ["--project-file=other.project"]
-- Just (Right (ProjectAt Nothing (Just "other.project")))
--
-- >>> located ["--ignore-project"]
-- Just (Right NoProject)
--
-- The order makes no difference.
--
-- >>> located ["--ignore-project", "--project-file=other.project"]
-- Just (Left [IgnoredProjectLocated Nothing (Just "other.project")])
--
-- >>> located ["--project-file=other.project", "--ignore-project"]
-- Just (Left [IgnoredProjectLocated Nothing (Just "other.project")])
located :: [String] -> Maybe (Either [ProjectError] ProjectLocation)
located = fmap projectLocation . flagsFor

flagsFor :: [String] -> Maybe ProjectFlags
flagsFor args = case commandParseArgs runCommand False args of
  CommandReadyToGo (setter, _) -> Just . projectFlags . setter $ commandDefaultFlags runCommand
  _ -> Nothing
