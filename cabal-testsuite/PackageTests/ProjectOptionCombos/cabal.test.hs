import Test.Cabal.Prelude

-- Which project is used when --project-file, --project-dir and --ignore-project
-- are combined. Each project selects one package, named after the project, so
-- the package listed by @cabal sdist --list-only all@ shows which was used:
--
--  +-------------------+-------------------+
--  | Project           | Package           |
--  +-------------------+-------------------+
--  | cabal.project     | cabal-project     |
--  | other.project     | other-project     |
--  | sub/cabal.project | sub-cabal-project |
--  | sub/other.project | sub-other-project |
--  | no project        | no-project        |
--  +-------------------+-------------------+
--
-- Giving --ignore-project with either of the others is an error, in any
-- order. The project cannot be both ignored and located.
--
-- Each case has expected output of its own, which opens with the options in
-- the order given.
main = do
  uses "none" [] "cabal-project"

  -- Each option alone.
  uses "file" [file] "other-project"
  uses "dir" [dir] "sub-cabal-project"
  uses "ignore" [ignore] "no-project"

  -- --project-file is relative to --project-dir, in either order.
  uses "dir-file" [dir, file] "sub-other-project"
  uses "file-dir" [file, dir] "sub-other-project"

  cabalTest' "missing" . recordMode RecordMarked $ do
    given [missing]
    recordHeader ["An error, as the project file does not exist"]
    r <- fails $ sdist [missing]
    assertOutputContains "missing.project" r

  -- --ignore-project is refused with either of the others, wherever it comes.
  refused "file-ignore" [file, ignore] "--project-file"
  refused "dir-ignore" [dir, ignore] "--project-dir"
  refused "dir-file-ignore" [dir, file, ignore] "--project-dir or --project-file"
  refused "dir-ignore-file" [dir, ignore, file] "--project-dir or --project-file"
  refused "ignore-file" [ignore, file] "--project-file"
  refused "ignore-dir" [ignore, dir] "--project-dir"
  refused "ignore-dir-file" [ignore, dir, file] "--project-dir or --project-file"

  -- The options are refused before the project file is looked for.
  refused "ignore-missing" [ignore, missing] "--project-file"

-- An option as it is given to cabal and as it is shown in expected output.
data Option = Option {argument :: String, shown :: String}

file, dir, ignore, missing :: Option
file = Option "--project-file=other.project" "--project-file"
dir = Option "--project-dir=sub" "--project-dir"
ignore = Option "--ignore-project" "--ignore-project"
missing = Option "--project-file=missing.project" "--project-file"

-- A named case with expected output of its own. With these options, this
-- package is the one listed.
uses :: String -> [Option] -> String -> IO ()
uses mode options package = cabalTest' mode . recordMode RecordMarked $ do
  given options
  listed options package

-- A named case with expected output of its own. These options are refused,
-- and the error names --ignore-project and these other options.
refused :: String -> [Option] -> String -> IO ()
refused mode options others = cabalTest' mode . recordMode RecordMarked $ do
  given options
  recordHeader ["An error, as --ignore-project cannot be given with " ++ others]
  r <- fails $ sdist options
  assertOutputContains "--ignore-project cannot be given with" r

-- Introduce a case in the expected output by its options, in the order given.
given :: [Option] -> TestM ()
given [] = recordHeader ["No project options"]
given options = recordHeader (map shown options)

sdist :: [Option] -> TestM Result
sdist options = cabal' "v2-sdist" (map argument options ++ ["--list-only", "all"])

-- With these options, this package is the one listed.
listed :: [Option] -> String -> TestM ()
listed options package =
  assertOutputContains (package ++ ".cabal") =<< sdist options
