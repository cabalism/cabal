{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Distribution.Client.ProjectFlags
  ( ProjectFlags (..)
  , defaultProjectFlags
  , projectFlagsOptions
  , ProjectLocation (..)
  , ProjectError (..)
  , projectLocation
  , projectFlagsErrors
  , renderProjectError
  , removeIgnoreProjectOption
  ) where

import Distribution.Client.Compat.Prelude
import Distribution.Client.ProjectConfig.Types (ProjectFileParser (..), defaultProjectFileParser)
import Prelude ()

import Distribution.ReadE (ReadE (..), succeedReadE)
import Distribution.Simple.Command
  ( MkOptDescr
  , OptionField (optionName)
  , ShowOrParseArgs (..)
  , boolOpt'
  , option
  , reqArg
  )
import Distribution.Simple.Setup
  ( Flag
  , flagToList
  , flagToMaybe
  , fromFlagOrDefault
  , toFlag
  , trueArg
  , pattern Flag
  , pattern NoFlag
  )

data ProjectFlags = ProjectFlags
  { flagProjectDir :: Flag FilePath
  -- ^ The project directory.
  , flagProjectFile :: Flag FilePath
  -- ^ The cabal project file path; defaults to @cabal.project@.
  -- This path, when relative, is relative to the project directory.
  -- The filename portion of the path denotes the cabal project file name, but it also
  -- is the base of auxiliary project files, such as
  -- @cabal.project.local@ and @cabal.project.freeze@ which are also
  -- read and written out in some cases.
  -- If a project directory was not specified, and the path is not found
  -- in the current working directory, we will successively probe
  -- relative to parent directories until this name is found.
  , flagIgnoreProject :: Flag Bool
  -- ^ Whether to ignore the local project (i.e. don't search for cabal.project)
  -- The exact interpretation might be slightly different per command.
  , flagProjectFileParser :: Flag ProjectFileParser
  -- ^ The parser to use for the project file.
  }
  deriving (Show, Generic)
  deriving (Semigroup, Monoid) via Generically ProjectFlags

defaultProjectFlags :: ProjectFlags
defaultProjectFlags =
  ProjectFlags
    { flagProjectDir = mempty
    , flagProjectFile = mempty
    , flagIgnoreProject = toFlag False
    , flagProjectFileParser = mempty
    }

-- | Where a command is to look for its project. This is what the flags come
-- to once they are known to go together. See 'projectLocation'.
data ProjectLocation
  = -- | There is no project. The command works without one, or with a
    -- project made up for the occasion.
    NoProject
  | -- | The project is looked for. With neither a directory nor a file it
    -- is the @cabal.project@ of the current directory or of the nearest
    -- directory above it that has one.
    ProjectAt
      (Maybe FilePath)
      -- ^ The project directory.
      (Maybe FilePath)
      -- ^ The project file.
  deriving (Eq, Show)

-- | A way that the project options do not go together.
data ProjectError
  = -- | The project is to be ignored and is also said to be in this
    -- directory or this file.
    IgnoredProjectLocated (Maybe FilePath) (Maybe FilePath)
  deriving (Eq, Show)

-- | Where the project is, or the ways that the flags do not go together.
-- The order the options were given in makes no difference, as each option
-- sets a field of its own.
--
-- >>> projectLocation mempty
-- Right (ProjectAt Nothing Nothing)
--
-- >>> projectLocation mempty{flagProjectDir = Flag "sub", flagProjectFile = Flag "other.project"}
-- Right (ProjectAt (Just "sub") (Just "other.project"))
--
-- >>> projectLocation mempty{flagIgnoreProject = Flag True}
-- Right NoProject
--
-- A project cannot be both ignored and located.
--
-- >>> projectLocation mempty{flagIgnoreProject = Flag True, flagProjectFile = Flag "other.project"}
-- Left [IgnoredProjectLocated Nothing (Just "other.project")]
--
-- Saying not to ignore the project is the same as not saying.
--
-- >>> projectLocation mempty{flagIgnoreProject = Flag False, flagProjectFile = Flag "other.project"}
-- Right (ProjectAt Nothing (Just "other.project"))
projectLocation :: ProjectFlags -> Either [ProjectError] ProjectLocation
projectLocation ProjectFlags{flagProjectDir, flagProjectFile, flagIgnoreProject}
  | not ignore = Right (ProjectAt dir file)
  | isNothing dir && isNothing file = Right NoProject
  | otherwise = Left [IgnoredProjectLocated dir file]
  where
    ignore = fromFlagOrDefault False flagIgnoreProject
    dir = flagToMaybe flagProjectDir
    file = flagToMaybe flagProjectFile

-- | The errors of the project options, each as it is shown to the user.
projectFlagsErrors :: ProjectFlags -> [String]
projectFlagsErrors = either (map renderProjectError) (const []) . projectLocation

-- | A project error as it is shown to the user.
--
-- >>> putStr $ renderProjectError (IgnoredProjectLocated Nothing (Just "other.project"))
-- --ignore-project cannot be given with --project-file
--
-- >>> putStr $ renderProjectError (IgnoredProjectLocated (Just "sub") (Just "other.project"))
-- --ignore-project cannot be given with --project-dir or --project-file
renderProjectError :: ProjectError -> String
renderProjectError (IgnoredProjectLocated dir file) =
  "--ignore-project cannot be given with "
    ++ intercalate " or " (["--project-dir" | isJust dir] ++ ["--project-file" | isJust file])
    ++ "\n"

projectFlagsOptions :: ShowOrParseArgs -> [OptionField ProjectFlags]
projectFlagsOptions showOrParseArgs =
  [ option
      []
      ["project-dir"]
      "Set the path of the project directory"
      flagProjectDir
      (\path flags -> flags{flagProjectDir = path})
      (reqArg "DIR" (succeedReadE Flag) flagToList)
  , option
      []
      ["project-file"]
      "Set the path of the cabal.project file (relative to the project directory when relative)"
      flagProjectFile
      (\pf flags -> flags{flagProjectFile = pf})
      (reqArg "FILE" (succeedReadE Flag) flagToList)
  , option
      ['z']
      ["ignore-project"]
      "Ignore local project configuration (not with --project-dir or --project-file)"
      flagIgnoreProject
      (\v flags -> flags{flagIgnoreProject = v})
      (yesNoOpt showOrParseArgs)
  , option
      []
      ["project-file-parser"]
      "Set the parser to use for the project file"
      flagProjectFileParser
      (\pf flags -> flags{flagProjectFileParser = pf})
      (reqArg "PARSER" (Flag <$> ReadE parseProjectFileParser) projectFileParserPrinter)
  ]

parseProjectFileParser :: String -> Either String ProjectFileParser
parseProjectFileParser "legacy" = pure LegacyParser
parseProjectFileParser "fallback" = pure FallbackParser
parseProjectFileParser "default" = pure defaultProjectFileParser
parseProjectFileParser "parsec" = pure ParsecParser
parseProjectFileParser "compare" = pure CompareParser
parseProjectFileParser _ = Left "Invalid project file parser"

projectFileParserPrinter :: Flag ProjectFileParser -> [String]
projectFileParserPrinter (Flag parser) =
  case parser of
    LegacyParser -> ["legacy"]
    FallbackParser -> ["fallback"]
    ParsecParser -> ["parsec"]
    CompareParser -> ["compare"]
projectFileParserPrinter NoFlag = []

-- | As almost all commands use 'ProjectFlags' but not all can honour
-- "ignore-project" flag, provide this utility to remove the flag
-- parsing from the help message.
removeIgnoreProjectOption :: [OptionField a] -> [OptionField a]
removeIgnoreProjectOption = filter (\o -> optionName o /= "ignore-project")

yesNoOpt :: ShowOrParseArgs -> MkOptDescr (b -> Flag Bool) (Flag Bool -> b -> b) b
yesNoOpt ShowArgs sf lf = trueArg sf lf
yesNoOpt _ sf lf = boolOpt' flagToMaybe Flag (sf, lf) ([], map ("no-" ++) lf) sf lf
