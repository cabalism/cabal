{-# LANGUAGE LambdaCase #-}

-- | Package databases that make particular parts of the dependency solver slow.
-- Each scenario names the code path it stresses and takes its sizes as
-- parameters, so that the cost of that path can be scaled up until it shows.
module UnitTests.Distribution.Solver.Modular.Performance
  ( Scenario (..)
  , Size (..)
  , scenarios
  ) where

import UnitTests.Distribution.Solver.Modular.DSL
import UnitTests.Distribution.Solver.Modular.DSL.TestCaseUtils

-- | A solver problem with sizes that can be varied.
data Scenario = Scenario
  { scenarioName :: String
  , scenarioSummary :: String
  , scenarioSizes :: [Size]
  , scenarioTest :: [Int] -> SolverTest
  -- ^ Builds the test from one value for each size.
  }

-- | One of the sizes of a scenario.
data Size = Size
  { sizeName :: String
  , sizeDefault :: Int
  , sizeSummary :: String
  }

scenarios :: [Scenario]
scenarios =
  [ Scenario
      { scenarioName = "skip-wide"
      , scenarioSummary = "skip versions of a package with many dependencies and many conflicts"
      , scenarioSizes =
          [ Size "versions" 200 "versions of the package that the solver skips"
          , Size "conflicts" 1000 "conflicts against that package"
          , Size "deps" 200 "dependencies of each version of that package"
          ]
      , scenarioTest = \case
          [v, k, d] -> skipWide v k d
          _ -> error "skip-wide takes versions, conflicts and deps"
      }
  , Scenario
      { scenarioName = "skip-ranges"
      , scenarioSummary = "skip versions that each add a different version range to a conflict set"
      , scenarioSizes =
          [ Size "versions" 1000 "versions of the package that the solver skips"
          , Size "range-parts" 8 "version ranges that each version puts on its dependency"
          ]
      , scenarioTest = \case
          [v, m] -> skipRanges v m
          _ -> error "skip-ranges takes versions and range-parts"
      }
  , Scenario
      { scenarioName = "linked-goals"
      , scenarioSummary = "link many goals for the same packages, as for packages that share build tools"
      , scenarioSizes =
          [ Size "packages" 60 "packages that use the build tools"
          , Size "tools" 3 "build tools that each of those packages uses"
          , Size "deps" 30 "libraries that each build tool depends on"
          , Size "flags" 0 "flags of each of those libraries"
          ]
      , scenarioTest = \case
          [n, t, d, f] -> linkedGoals n t d f
          _ -> error "linked-goals takes packages, tools, deps and flags"
      }
  ]

-- | Package @a@ has @v@ versions. Every version has @d@ dependencies that are
-- easy to satisfy and one dependency on a version of @x@ that doesn't exist.
-- Package @x@ has @k@ versions. The solver chooses @a@ before @x@.
--
-- The newest @a@ rules out every version of @x@, which leaves @k@ version
-- constraint conflicts against @a@. For each older version of @a@, the solver
-- then asks whether that version could resolve any of the @k@ conflicts,
-- before skipping it. Each of those checks looks through the @d + 1@
-- dependencies of that version of @a@, so the work is proportional to
-- @v * k * d@.
--
-- All versions of @a@ use the same version range for @x@, so that the conflict
-- set for @x@ stays small.
skipWide :: Int -> Int -> Int -> SolverTest
skipWide v k d =
  goalOrder [P QualNone "a", P QualNone "x"] $
    mkTest pkgs "skip-wide" ["target"] anySolverFailure
  where
    pkgs :: ExampleDb
    pkgs =
      map Right $
        [exAv "target" 1 [ExAny "a"]]
          ++ [exAv "a" i (fillerDeps ++ [ExRange "x" (k + 1) (k + 2)]) | i <- [1 .. v]]
          ++ [exAv "x" i [] | i <- [1 .. k]]
          ++ [exAv (filler i) 1 [] | i <- [1 .. d]]

    fillerDeps :: [ExampleDependency]
    fillerDeps = [ExAny (filler i) | i <- [1 .. d]]

    filler :: Int -> ExamplePkgName
    filler i = "filler-" ++ show i

-- | Package @a@ has @v@ versions. Each depends on a version of @x@ that
-- doesn't exist, through @m@ overlapping version ranges that are different for
-- every version of @a@. Package @x@ has one version. The solver chooses @a@
-- before @x@.
--
-- Each version of @a@ that the solver skips adds a version conflict to the
-- conflict set for @x@. That conflict holds the intersection of the @m@ ranges,
-- so the set ends up with @v@ different ranges, each with @m@ parts. The solver
-- compares these ranges with each other every time it inserts into the set or
-- takes a union of two conflict sets.
skipRanges :: Int -> Int -> SolverTest
skipRanges v m =
  goalOrder [P QualNone "a", P QualNone "x"] $
    mkTest pkgs "skip-ranges" ["target"] anySolverFailure
  where
    pkgs :: ExampleDb
    pkgs =
      map Right $
        [exAv "target" 1 [ExAny "a"]]
          ++ [exAv "a" i (xRanges i) | i <- [1 .. v]]
          ++ [exAv "x" 1 []]

    -- Ranges that all contain the version (i + m + 1) of x and nothing below
    -- (i + m).
    xRanges :: Int -> [ExampleDependency]
    xRanges i = [ExRange "x" (i + j) (i + j + m + 2) | j <- [1 .. m]]

-- | The target depends on @n@ packages. Each of those uses the same @t@ build
-- tools and depends on the same @d@ libraries. Each build tool is an
-- executable that depends on those @d@ libraries too. Each library has @f@
-- flags, and each flag brings in a dependency of its own when it is on. There
-- is one version of everything, so the solver never backtracks.
--
-- The solver has a separate goal for each use of a build tool by a package,
-- and under that goal it has a separate goal for each of the tool's
-- dependencies. So there are about @n * t * d@ goals. All the goals for one
-- library are linked, so that they get the same version and the same flags.
-- The solver checks the whole group of linked goals each time one joins it and
-- each time one of them chooses a flag.
linkedGoals :: Int -> Int -> Int -> Int -> SolverTest
linkedGoals n t d f =
  mkTest pkgs "linked-goals" ["target"] (solverSuccess plan)
  where
    plan :: [(String, Int)]
    plan = [(name, 1) | name <- "target" : map pkgName [1 .. n] ++ map toolName [1 .. t] ++ map libName [1 .. d] ++ map extraName [1 .. f]]

    pkgs :: ExampleDb
    pkgs =
      map Right $
        [exAv "target" 1 [ExAny (pkgName i) | i <- [1 .. n]]]
          ++ [exAv (pkgName i) 1 (libDeps ++ [ExBuildToolAny (toolName j) "exe" | j <- [1 .. t]]) | i <- [1 .. n]]
          ++ [exAvNoLibrary (toolName j) 1 `withExe` exExe "exe" libDeps | j <- [1 .. t]]
          ++ [exAv (libName k) 1 [exFlagged (flagName j) [ExAny (extraName j)] [] | j <- [1 .. f]] | k <- [1 .. d]]
          ++ [exAv (extraName j) 1 [] | j <- [1 .. f]]

    libDeps :: [ExampleDependency]
    libDeps = [ExAny (libName k) | k <- [1 .. d]]

    pkgName, toolName, libName :: Int -> ExamplePkgName
    pkgName i = "pkg-" ++ show i
    toolName j = "tool-" ++ show j
    libName k = "lib-" ++ show k

    -- Each flag of a library brings in a dependency of its own when it is on.
    flagName, extraName :: Int -> String
    flagName j = "flag-" ++ show j
    extraName j = "extra-" ++ show j
