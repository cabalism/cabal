-- | Show how the public API of the libraries of a cabal project differs
-- between two commits.
--
-- This is an external command of cabal: with the @cabal-api-diff@ executable
-- on the path, @cabal api-diff@ runs it.
--
-- The API of a commit is taken from the Hoogle listing that
-- @cabal haddock --haddock-hoogle@ writes: a text file with every exported
-- declaration of every exposed module, with its type. This program makes that
-- listing for two versions of the source and compares them. Like @git diff@,
-- it takes up to two commits:
--
-- > cabal api-diff            -- from where the branch forked from master, to the working tree
-- > cabal api-diff FROM       -- from a commit, to the working tree
-- > cabal api-diff FROM TO    -- from one commit to another
--
-- A commit is checked out into a git worktree under the build directory, so
-- the working tree is left alone. Listings of commits are kept, so a commit
-- is only processed once.
--
-- Which packages there are, their libraries and the modules of each are
-- asked of @cabal metadata@. That is an external command of cabal, so the
-- @cabal-metadata@ executable has to be on the path. See "CabalMetadata".
--
-- The public API is what can be imported: the exposed and the reexported
-- modules of the main library and of each public sublibrary of the local
-- packages. That includes an exposed module that hides itself from the
-- documentation with @OPTIONS_HADDOCK hide@. A sublibrary is named as cabal
-- names it, @package:sublibrary@.
--
-- A reexported module is listed under the name it is reexported as. Its
-- declarations are known when it comes from the same package or from another
-- local package. When it comes from a package outside the project only the
-- reexport itself is listed, so adding, removing or redirecting it shows up
-- but changes within it don't.
module Main (main) where

import Control.Exception (finally)
import Control.Monad (forM, unless, void, when)
import Data.Aeson (Value, eitherDecodeStrict)
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Parser, parseEither, withObject, (.:), (.:?))
import Data.ByteString qualified as BS
import Data.Char (isSpace, isUpper)
import Data.List (intercalate, isPrefixOf, isSuffixOf, stripPrefix)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Set qualified as Set
import Options.Applicative qualified as O
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), die)
import System.FilePath ((<.>), (</>))
import System.IO
import System.Process
import Text.PrettyPrint (Doc, empty, nest, render, text, ($+$))

-------------------------------------------------------------------------------
-- Options
-------------------------------------------------------------------------------

data Options = Options
  { optFrom :: Maybe String
  , optTo :: Maybe String
  , optPackages :: [String]
  , optCompiler :: Maybe FilePath
  , optProjectFile :: Maybe FilePath
  , optCabalOptions :: [String]
  , optBuildDir :: FilePath
  , optChangelog :: Bool
  , optDetail :: Maybe Detail
  , optWrite :: Maybe FilePath
  }

-- | How much to show of each change.
data Detail
  = -- | The names, as markdown, with the diff blocks folded away below them
    -- in a @details@ element.
    Names
  | -- | The old and new types as diff blocks.
    DiffBlocks
  deriving (Eq)

readDetail :: String -> Either String Detail
readDetail "names" = Right Names
readDetail "diff" = Right DiffBlocks
readDetail other = Left $ "unknown level of detail: " ++ other

options :: O.Parser Options
options =
  Options
    <$> O.optional
      ( O.strArgument $
          O.metavar "FROM"
            <> O.help "Commit to compare from (default: where the branch forked from master)"
      )
    <*> O.optional
      ( O.strArgument $
          O.metavar "TO"
            <> O.help "Commit to compare to (default: the working tree)"
      )
    <*> ( O.many . O.strOption $
            O.long "package"
              <> O.metavar "PKG"
              <> O.help "Package to compare, can be repeated (default: every local package of the project that has a library)"
        )
    <*> O.optional
      ( O.strOption $
          O.long "with-compiler"
            <> O.short 'w'
            <> O.metavar "GHC"
            <> O.help "Compiler to make the listings with"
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
              <> O.help "Another option to build with, such as a constraint, can be repeated"
        )
    <*> O.strOption
      ( O.long "builddir"
          <> O.metavar "DIR"
          <> O.value "dist-newstyle-api-diff"
          <> O.showDefault
          <> O.help "Where to build and to keep listings"
      )
    <*> O.switch
      ( O.long "changelog"
          <> O.help "Print the changes as markdown, for a changelog entry"
      )
    <*> O.optional
      ( O.option (O.eitherReader readDetail) $
          O.long "detail"
            <> O.metavar "names|diff"
            <> O.help "Show the old and new types as diff blocks, or show names as markdown with the diff blocks folded away below them (default: diff, or names with --changelog)"
      )
    <*> O.optional
      ( O.strOption $
          O.long "write"
            <> O.metavar "FILE"
            <> O.help "Write to FILE, not to standard output"
      )

-------------------------------------------------------------------------------
-- Running git and cabal
-------------------------------------------------------------------------------

trim :: String -> String
trim = List.dropWhileEnd isSpace . dropWhile isSpace

-- | Run git in a directory and return what it printed, or nothing if it
-- failed.
tryGit :: FilePath -> [String] -> IO (Maybe String)
tryGit dir args = do
  (code, out, _) <- readCreateProcessWithExitCode (proc "git" args){cwd = Just dir} ""
  pure $ if code == ExitSuccess then Just (trim out) else Nothing

git :: FilePath -> [String] -> IO String
git dir args =
  maybe (die $ "api-diff: git " ++ unwords args ++ " failed") pure =<< tryGit dir args

-- | The commit this branch forked from the main branch at.
defaultBase :: FilePath -> IO String
defaultBase root = do
  bases <- traverse mergeBase [remote ++ branch | remote <- ["upstream/", "origin/", ""], branch <- ["master", "main"]]
  maybe (die noMain) pure . listToMaybe . catMaybes $ bases
  where
    mergeBase branch = tryGit root ["merge-base", "HEAD", branch]
    noMain = "api-diff: can't find a master or main branch, give a commit to compare from"

-- | Run cabal in a source tree. What it prints goes to our stderr, to keep
-- stdout for the result.
--
-- When this program is run as an external command of cabal, the cabal to
-- run is the one that ran it.
cabal :: FilePath -> [String] -> IO ()
cabal tree args = do
  exe <- cabalExecutable
  (_, _, _, process) <-
    createProcess (proc exe args){cwd = Just tree, std_out = UseHandle stderr}
  code <- waitForProcess process
  unless (code == ExitSuccess) . die $ "api-diff: cabal " ++ unwords (take 1 args) ++ " failed in " ++ tree

-- | Run cabal in a source tree for what it prints, or nothing if it failed.
cabalOutput :: FilePath -> [String] -> IO (Maybe BS.ByteString)
cabalOutput tree args = do
  exe <- cabalExecutable
  (_, Just out, _, process) <-
    createProcess (proc exe args){cwd = Just tree, std_out = CreatePipe}
  printed <- BS.hGetContents out
  code <- waitForProcess process
  pure $ if code == ExitSuccess then Just printed else Nothing

cabalExecutable :: IO FilePath
cabalExecutable = fromMaybe "cabal" <$> lookupEnv "CABAL_EXTERNAL_CABAL_PATH"

-- | The options that every run of cabal is given, so that each run plans the
-- same build.
cabalOptions :: Options -> FilePath -> [String]
cabalOptions opts builddir =
  ["-v0", "-O0", "--builddir=" ++ builddir]
    ++ ["--with-compiler=" ++ ghc | Just ghc <- [optCompiler opts]]
    ++ ["--project-file=" ++ file | Just file <- [optProjectFile opts]]
    ++ optCabalOptions opts

-- | A library of a local package, as @cabal metadata@ describes it.
data Library = Library
  { libName :: String
  -- ^ As cabal names it: @package@, or @package:sublibrary@.
  , libPackage :: String
  , libPublic :: Bool
  , libHoogle :: FilePath
  -- ^ Where cabal writes its Hoogle listing.
  , libExposed :: [String]
  , libReexports :: [Reexport]
  }

-- | A module reexported under a name, maybe the same one.
data Reexport = Reexport
  { reexportAs :: String
  , reexportOriginal :: String
  , reexportPackage :: Maybe String
  -- ^ The package it is said to be from, when one is given.
  , reexportFrom :: Maybe String
  -- ^ The local library it is from, which can be the one that reexports it.
  -- Nothing when it is from a package outside the project.
  }

-- | The libraries of the local packages of a source tree, by name, as they
-- would be built in a build directory.
metadata :: Options -> FilePath -> FilePath -> IO (Map String Library)
metadata opts tree builddir = do
  printed <- cabalOutput tree args
  case printed of
    Nothing -> die $ "api-diff: cabal metadata failed in " ++ tree ++ ". Is cabal-metadata on the path?"
    Just json -> either (die . ("api-diff: can't read the metadata: " ++)) pure $ parseEither libraries =<< eitherDecodeStrict json
  where
    args =
      ["metadata", "--builddir=" ++ builddir, "--cabal-option=-O0"]
        ++ ["--with-compiler=" ++ ghc | Just ghc <- [optCompiler opts]]
        ++ ["--project-file=" ++ file | Just file <- [optProjectFile opts]]
        ++ map ("--cabal-option=" ++) (optCabalOptions opts)

    libraries :: Value -> Parser (Map String Library)
    libraries = withObject "metadata" $ \o -> do
      packages <- o .: key "packages"
      fmap (Map.fromList . concat) . forM (packages :: [Value]) . withObject "package" $ \p -> do
        package <- p .: key "name"
        described <- p .: key "libraries"
        forM (described :: [Value]) . withObject "library" $ \l -> do
          name <- l .: key "name"
          library <-
            Library name package
              <$> l .: key "public"
              <*> l .: key "hoogle-file"
              <*> l .: key "exposed-modules"
              <*> (traverse reexport =<< l .: key "reexported-modules")
          pure (name, library)

    reexport :: Value -> Parser Reexport
    reexport = withObject "reexported module" $ \r ->
      Reexport
        <$> r .: key "name"
        <*> r .: key "original"
        <*> r .:? key "package"
        <*> r .:? key "from-library"

    key = Key.fromString

-- | Write a listing of the public API of each library of a source tree.
-- Returns the path of the listing of each library, by its name.
haddock :: Options -> FilePath -> FilePath -> IO (Map String FilePath)
haddock opts tree builddir = do
  hPutStrLn stderr $ "api-diff: cabal haddock in " ++ tree
  libraries <- metadata opts tree builddir
  let packages = Set.fromList . map libPackage $ Map.elems libraries
  case filter (`Set.notMember` packages) $ optPackages opts of
    [] -> pure ()
    missing -> die $ "api-diff: not a local package with a library: " ++ unwords missing

  let wanted library = libPublic library && (null (optPackages opts) || libPackage library `elem` optPackages opts)
      chosen = Map.keys $ Map.filter wanted libraries
      -- A local library that a module is reexported from has to be listed
      -- too, to know what is in the module.
      needed =
        Set.toList . Set.fromList $
          chosen ++ [from | library <- chosen, r <- libReexports $ libraries Map.! library, Just from <- [reexportFrom r]]
      -- Without this an exposed module that hides itself from the
      -- documentation is left out of the listing.
      shown = Set.toList . Set.fromList $ concatMap (libExposed . (libraries Map.!)) needed
      targets = Set.toList $ Set.fromList [libPackage (libraries Map.! library) ++ ":libs" | library <- needed]
  cabal tree . concat $
    [ ["haddock", "--haddock-hoogle"]
    , cabalOptions opts builddir
    , ["--haddock-option=--show=" ++ modul | modul <- shown]
    , targets
    ]

  hoogle <- fmap Map.fromList . forM needed $ \library -> do
    let file = libHoogle $ libraries Map.! library
    exists <- doesFileExist file
    unless exists . die $ "api-diff: no Hoogle listing at " ++ file
    (,) library . splitModules <$> readUtf8 file

  createDirectoryIfMissing True made
  fmap Map.fromList . forM chosen $ \library -> do
    let file = made </> listingFile library
    writeUtf8 file . unlines . publicModules hoogle $ libraries Map.! library
    pure (library, file)
  where
    made = builddir </> "listings-made"

-- | The name of the file that the listing of a library is kept in. The colon
-- in the name of a sublibrary can't be in the name of a file on Windows.
listingFile :: String -> FilePath
listingFile library = map (\c -> if c == ':' then '@' else c) library <.> "txt"

-- | The lines of each module of a Hoogle listing, by module, without the line
-- that names the module.
splitModules :: String -> Map String [String]
splitModules = Map.fromList . go . dropWhile (not . isModule) . lines
  where
    isModule = ("module " `isPrefixOf`)
    go [] = []
    go (line : rest) = (concat . take 1 . drop 1 $ words line, body) : go next
      where
        (body, next) = break isModule rest

-- | A listing of the modules that can be imported from a library: its
-- exposed modules, then its reexported modules under the names they are
-- reexported as. Each reexported module ends with a line that says where it
-- is from. What is in it is known when it is from a local library.
publicModules :: Map String (Map String [String]) -> Library -> [String]
publicModules hoogle library =
  concat $
    [ ("module " ++ modul) : body
    | modul <- libExposed library
    , Just body <- [Map.lookup modul =<< Map.lookup (libName library) hoogle]
    ]
      ++ [ ("module " ++ reexportAs r) : fromMaybe [] (original r) ++ [reexportOf ++ written r]
         | r <- libReexports library
         ]
  where
    original r = Map.lookup (reexportOriginal r) =<< (`Map.lookup` hoogle) =<< reexportFrom r
    written r = maybe "" (++ ":") (reexportPackage r) ++ reexportOriginal r

readUtf8 :: FilePath -> IO String
readUtf8 path = withFile path ReadMode $ \h -> do
  hSetEncoding h utf8
  contents <- hGetContents h
  -- Read all of it before the file is closed.
  contents <$ (length contents `seq` pure ())

writeUtf8 :: FilePath -> String -> IO ()
writeUtf8 path contents = withFile path WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h contents

-- | Listings for a commit, made in a worktree and kept for later runs.
-- Returns the commit and the path of the listing of each library.
--
-- They are kept by compiler, as the API can differ from one to another, and
-- by commit. A record is kept of which libraries each package had, and of
-- which the whole project had, as that isn't known without making them.
commitListings :: Options -> FilePath -> FilePath -> String -> IO (String, Map String FilePath)
commitListings opts root builddir name = do
  commit <- git root ["rev-parse", name ++ "^{commit}"]
  compiler <- compilerVersion opts root
  let kept = builddir </> "listings" </> listingVersion </> compiler </> commit
      keptPath library = kept </> listingFile library
      record package = kept </> package <.> "libraries"
      -- A record for every package is named so that no package can have it.
      records = if null (optPackages opts) then [kept </> "libraries"] else map record $ optPackages opts
  recorded <- and <$> traverse doesFileExist records
  wanted <- if recorded then concatMap lines <$> traverse readFile records else pure []
  haveAll <- and <$> traverse (doesFileExist . keptPath) wanted
  if recorded && haveAll
    then pure (commit, Map.fromList [(library, keptPath library) | library <- wanted])
    else do
      stale <- doesDirectoryExist worktree
      when stale removeWorktree
      void $ git root ["worktree", "add", "--detach", worktree, commit]
      made <- haddock opts worktree (builddir </> "build-commit") `finally` removeWorktree
      createDirectoryIfMissing True kept
      sequence_ [copyFile from (keptPath library) | (library, from) <- Map.toList made]
      let libraries = Map.keys made
      if null (optPackages opts)
        then writeFile (kept </> "libraries") $ unlines libraries
        else sequence_ [writeFile (record package) . unlines $ filter ((== package) . packageOf) libraries | package <- optPackages opts]
      pure (commit, Map.mapWithKey (const . keptPath) made)
  where
    worktree = builddir </> "worktree"
    removeWorktree = void $ git root ["worktree", "remove", "--force", worktree]

-- | The package of a library, from its name.
packageOf :: String -> String
packageOf = takeWhile (/= ':')

-- | Changed when what is kept in a listing changes, so that listings kept by
-- an earlier version of this program aren't used.
listingVersion :: String
listingVersion = "4"

-- | The compiler that cabal would use, to keep listings by. It is named
-- with what tells apart compilers of the same version that can't share what
-- they build.
compilerVersion :: Options -> FilePath -> IO String
compilerVersion opts root = do
  printed <- cabalOutput root args
  pure . fromMaybe "unknown" $ either (const Nothing) Just . parseEither abiTag =<< either (const Nothing) Just . eitherDecodeStrict =<< printed
  where
    args =
      ["path", "-v0", "--output-format=json", "--compiler-info"]
        ++ ["--with-compiler=" ++ ghc | Just ghc <- [optCompiler opts]]
        ++ ["--project-file=" ++ file | Just file <- [optProjectFile opts]]

    abiTag :: Value -> Parser String
    abiTag = withObject "paths" $ \o -> (.: Key.fromString "abi-tag") =<< o .: Key.fromString "compiler"

-------------------------------------------------------------------------------
-- Reading a listing
-------------------------------------------------------------------------------

-- | The declarations of each module, by name. Declarations that aren't
-- values (data, class, instance and so on) are stored under their whole
-- line, with an empty type. A name can be listed more than once in a module,
-- as a field of several constructors is, so the types are a list.
type Listing = Map String (Map String [String])

readListing :: FilePath -> IO Listing
readListing = fmap parseListing . readUtf8

parseListing :: String -> Listing
parseListing = snd . List.foldl' step (Nothing, Map.empty) . lines
  where
    step (current, listing) line
      -- Blank, a doc comment, or @package and @version.
      | all isSpace line || "--" `isPrefixOf` line || "@" `isPrefixOf` line =
          (current, listing)
      | Just rest <- stripPrefix "module " line
      , found : _ <- words rest =
          (Just found, Map.insertWith (\_ old -> old) found Map.empty listing)
      | Just modul <- current =
          (current, Map.adjust (Map.insertWith (flip (++)) name [ty]) modul listing)
      | otherwise = (current, listing)
      where
        (name, ty) = declaration line

-- | Split a line into a name and a type. A value, field or constructor is
-- written @name :: type@, a field as @[name]@ and an operator as @(+++)@.
declaration :: String -> (String, String)
declaration line = case breakOn " :: " line of
  Just (name, ty) | isName name -> (name, trim ty)
  _ -> (line, "")
  where
    isName name =
      not (any isSpace name) || ("(" `isPrefixOf` name && ")" `isSuffixOf` name)

breakOn :: String -> String -> Maybe (String, String)
breakOn separator = go []
  where
    go _ [] = Nothing
    go before rest@(c : cs)
      | Just after <- stripPrefix separator rest = Just (reverse before, after)
      | otherwise = go (c : before) cs

-------------------------------------------------------------------------------
-- Comparing two listings
-------------------------------------------------------------------------------

-- | A declaration that differs. The old types are empty when it was added
-- and the new types are empty when it was removed.
data Change = Change
  { chModule :: String
  , chName :: String
  , chOld :: [String]
  , chNew :: [String]
  }
  deriving (Eq)

data Diff = Diff
  { changed :: [Change]
  , removed :: [Change]
  , added :: [Change]
  }

instance Semigroup Diff where
  Diff c r a <> Diff c' r' a' = Diff (c <> c') (r <> r') (a <> a')

instance Monoid Diff where
  mempty = Diff [] [] []

compareListings :: Listing -> Listing -> Diff
compareListings before after =
  mconcat
    [ compareModule modul (declarations modul before) (declarations modul after)
    | modul <- Set.toList $ Map.keysSet before <> Map.keysSet after
    ]
  where
    declarations = Map.findWithDefault Map.empty

compareModule :: String -> Map String [String] -> Map String [String] -> Diff
compareModule modul old new =
  Diff
    { changed =
        [ Change modul name was now
        | (name, (was, now)) <- Map.toList $ Map.intersectionWith (,) old new
        , was /= now
        ]
    , removed = [Change modul name was [] | (name, was) <- Map.toList $ old Map.\\ new]
    , added = [Change modul name [] now | (name, now) <- Map.toList $ new Map.\\ old]
    }

-- | Drop a changed constructor when one of its fields is reported too.
--
-- A change to a field's type also changes the type of the constructor, and
-- the field says what happened more clearly. A field is listed as
-- @[field] :: Record -> type@ and a constructor as @Con :: ... -> Record@.
withoutRecordConstructors :: [Change] -> [Change]
withoutRecordConstructors changes = filter (not . isRecordConstructor) changes
  where
    records =
      Set.fromList
        [ (chModule c, argument)
        | c <- changes
        , "[" `isPrefixOf` chName c
        , argument : _ <- [arrows =<< take 1 (chNew c)]
        ]
    isRecordConstructor c =
      any isUpper (take 1 $ chName c)
        && or [(chModule c, last parts) `Set.member` records | ty <- take 1 (chNew c), let parts = arrows ty, not (null parts)]

-- | The parts of a type between its arrows, ignoring nesting. That is good
-- enough to find the first argument and the result of a record's field or
-- constructor.
arrows :: String -> [String]
arrows ty = case breakOn " -> " ty of
  Just (before, after) -> before : arrows after
  Nothing -> [ty]

-- | Group changes that are the same declaration seen from several modules,
-- as a re-exported declaration is listed once for each module. Returns one
-- change for each declaration, by the modules it is in.
byModules :: [Change] -> [([String], [Change])]
byModules changes =
  Map.toList . fmap reverse $
    Map.fromListWith
      (++)
      [ (Set.toList . Set.fromList $ chModule <$> same, [first])
      | same@(first : _) <- Map.elems sameDeclaration
      ]
  where
    sameDeclaration =
      Map.fromListWith (flip (++)) [((chName c, chOld c, chNew c), [c]) | c <- changes]

-------------------------------------------------------------------------------
-- Output
-------------------------------------------------------------------------------

-- | A package, its number of modules and of exported declarations, and how
-- it differs.
type Result = (String, (Int, Int), Diff)

bare :: String -> String
bare name = fromMaybe name $ stripPrefix "[" name >>= stripSuffix "]"
  where
    stripSuffix suffix = fmap reverse . stripPrefix (reverse suffix) . reverse

-- | A declaration as it would be written in source.
source :: String -> String -> String
source name ty
  | null ty = name -- data, class, instance and so on
  | otherwise = bare name ++ " :: " ++ ty

-- | The reexported modules, each with the packages that reexport it and
-- what they reexport it from.
type Reexports = Map String [(String, String)]

-- | The reexports of a listing: its modules that say where they are from.
reexportsIn :: Listing -> Map String String
reexportsIn = Map.mapMaybe $ listToMaybe . catMaybes . map (stripPrefix reexportOf) . Map.keys

-- | How a listing says where a reexported module is from.
reexportOf :: String
reexportOf = "reexport of "

-- | A note for after the name of a module, that says who reexports it. The
-- names in it are quoted with the function given.
reexportedBy :: (String -> String) -> Reexports -> String -> String
reexportedBy quote reexports modul = case Map.lookup modul reexports of
  Nothing -> ""
  Just by -> " (reexported by " ++ intercalate ", " (map reexporter by) ++ ")"
  where
    reexporter (package, original)
      | original == modul = quote package
      | otherwise = quote package ++ " from " ++ quote original

blank :: Doc
blank = text ""

-- | Documents one above the other. Unlike 'Text.PrettyPrint.vcat' this never
-- puts an indented document on the end of a short line above it.
vcat :: [Doc] -> Doc
vcat = foldr ($+$) empty

-- | The name of a declaration, as it would be written in source.
display :: Change -> String
display c
  | chOld c == [""] || chNew c == [""] = chName c -- data, class, instance and so on
  | otherwise = bare $ chName c

-- | The lines of a diff for a change: what it was, then what it is now.
diffLines :: Change -> [String]
diffLines c = map ("- " ++) (declared $ chOld c) ++ map ("+ " ++) (declared $ chNew c)
  where
    declared = map (source $ chName c)

-- | Lines as a block of markdown that is highlighted as a diff.
diffBlock :: [String] -> Doc
diffBlock ls = vcat $ [text "```diff"] ++ map text ls ++ [text "```"]

-- | A document folded away in markdown, to be opened by the reader.
folded :: String -> Doc -> Doc
folded summary body =
  vcat
    [ text "<details>"
    , text $ "<summary>" ++ summary ++ "</summary>"
    , blank
    , body
    , blank
    , text "</details>"
    ]

foldedTypes :: [Doc] -> Doc
foldedTypes = folded "Details" . vcat

ticked :: String -> String
ticked s = "`" ++ s ++ "`"

-- | The full comparison, module by module.
report :: Detail -> Reexports -> String -> String -> [Result] -> Doc
report detail reexports base headName results =
  vcat $
    [text $ "API change from " ++ base ++ " to " ++ headName, blank]
      ++ map summary results
      ++ concat [[blank, body] | not (null touched), body <- bodies]
  where
    bodies = case detail of
      Names -> [vcat $ map names touched, foldedTypes . List.intersperse blank $ map blocks touched]
      DiffBlocks -> [vcat . List.intersperse blank $ map blocks touched]

    summary (package, (count, declarations), diff) =
      text . concat $
        [ "* " ++ package ++ ": " ++ show count ++ " modules, "
        , show declarations ++ " exported declarations; "
        , show (length $ changed diff) ++ " changed type, "
        , show (length $ removed diff) ++ " removed, "
        , show (length $ added diff) ++ " added"
        ]

    -- Each module that has changes, with what changed type, was removed and
    -- was added in it.
    -- A module that one package reexports from another has the same
    -- changes in both, and is shown once.
    touched =
      List.nub
        [ (modul, within changed, within removed, within added)
        | (_, _, diff) <- results
        , modul <- Set.toList . Set.fromList . map chModule $ changed diff ++ removed diff ++ added diff
        , let within side = [c | c <- side diff, chModule c == modul]
        ]

    names (modul, changes, removals, additions) =
      text ("* " ++ ticked modul ++ reexportedBy ticked reexports modul)
        $+$ nest 2 (vcat $ kind "changed" changes ++ kind "removed" removals ++ kind "added" additions)

    kind _ [] = []
    kind label cs = [text $ "* " ++ label ++ ": " ++ intercalate ", " (map (ticked . display) cs)]

    blocks (modul, changes, removals, additions) =
      text (modul ++ reexportedBy id reexports modul)
        $+$ blank
        $+$ diffBlock (concatMap diffLines $ changes ++ removals ++ additions)

-- | The API changes as markdown, for a changelog entry.
changelog :: Detail -> Reexports -> [Result] -> Doc
changelog detail reexports results
  | null changes && null removals && null additions = text "No change to the public API."
  | otherwise = vcat $ case detail of
      Names -> sections names ++ [blank, foldedTypes $ sections blocks]
      DiffBlocks -> sections blocks
  where
    diffs = mconcat [diff | (_, _, diff) <- results]
    changes = withoutRecordConstructors $ changed diffs
    removals = removed diffs
    additions = added diffs

    -- The sections that have something in them, with a blank line between
    -- them.
    sections groups =
      List.intercalate [blank] . filter (not . null) $
        [ section groups "These exported declarations change type:" changes
        , section groups "These are removed:" removals
        , section groups "These are added:" additions
        ]

    section _ _ [] = []
    section groups title cs = [text title, blank] ++ groups (byModules cs)

    names = map $ \(modules, cs) ->
      text $ heading modules ++ " " ++ intercalate ", " (map (ticked . display) cs)

    -- Diff blocks need a blank line between them to stay apart in markdown.
    blocks = List.intersperse blank . map block
    block (modules, cs) =
      text (heading modules) $+$ blank $+$ nest 2 (diffBlock $ concatMap diffLines cs)

    heading modules = "* In " ++ intercalate ", " (map noted modules) ++ ":"
    noted modul = ticked modul ++ reexportedBy ticked reexports modul

-------------------------------------------------------------------------------
-- Main
-------------------------------------------------------------------------------

main :: IO ()
main = do
  -- Older versions of cabal give an external command its own name as its
  -- first argument.
  args <- withoutOwnName <$> getArgs
  opts <- O.handleParseResult $ O.execParserPure O.defaultPrefs (O.info (options O.<**> O.helper) description) args
  root <- git "." ["rev-parse", "--show-toplevel"]
  let builddir = root </> optBuildDir opts
  from <- maybe (defaultBase root) pure $ optFrom opts

  (fromCommit, beforePaths) <- commitListings opts root builddir from
  (toName, afterPaths) <- case optTo opts of
    Just to -> do
      (toCommit, paths) <- commitListings opts root builddir to
      pure (take 9 toCommit, paths)
    Nothing -> do
      paths <- haddock opts root $ builddir </> "build-tree"
      headCommit <- git root ["rev-parse", "--short", "HEAD"]
      dirty <- git root ["status", "--porcelain", "--untracked-files=no"]
      pure (headCommit ++ if null dirty then "" else " with uncommitted changes", paths)
  -- A package that is only on one side has an empty listing on the other.
  let listing = maybe (pure Map.empty) readListing
      found = Map.keysSet beforePaths <> Map.keysSet afterPaths
      -- The libraries of chosen packages keep the order the packages were
      -- given in.
      packages = List.sortOn (\library -> (List.elemIndex (packageOf library) (optPackages opts), library)) $ Set.toList found
  compared <- forM packages $ \package -> do
    before <- listing $ Map.lookup package beforePaths
    after <- listing $ Map.lookup package afterPaths
    let counts = (Map.size before, sum $ Map.size <$> before)
        -- A module reexported on either side, as it is now if it still is.
        reexported = (,) package <$> reexportsIn after <> reexportsIn before
    pure ((package, counts, compareListings before after), pure <$> reexported)

  let results = map fst compared
      reexports = Map.unionsWith (++) $ map snd compared
      doc
        | optChangelog opts = changelog (fromMaybe Names $ optDetail opts) reexports results
        | otherwise = report (fromMaybe DiffBlocks $ optDetail opts) reexports (take 9 fromCommit) toName results
      output = unlines . List.dropWhileEnd null . map (List.dropWhileEnd isSpace) . lines $ render doc
  case optWrite opts of
    Nothing -> hSetEncoding stdout utf8 >> putStr output
    Just file -> do
      writeUtf8 file output
      hPutStrLn stderr $ "api-diff: wrote " ++ file
  where
    withoutOwnName ("api-diff" : rest) = rest
    withoutOwnName args = args

    description =
      O.fullDesc
        <> O.progDesc "Show how the public API of the libraries of a cabal project differs between two commits, or between a commit and the working tree"
