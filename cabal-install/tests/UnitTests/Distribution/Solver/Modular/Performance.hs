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
      { scenarioName = "wide-target"
      , scenarioSummary = "solve for many packages that are all goals at the same time"
      , scenarioSizes =
          [ Size "packages" 2000 "packages that the target depends on"
          , Size "deps" 3 "libraries that every package depends on"
          ]
      , scenarioTest = \case
          [n, d] -> wideTarget n d
          _ -> error "wide-target takes packages and deps"
      }
  , Scenario
      { scenarioName = "setup-deps"
      , scenarioSummary = "solve the same libraries again for the setup script of every package"
      , scenarioSizes =
          [ Size "packages" 60 "packages that have a setup script"
          , Size "deps" 30 "libraries that every package and every setup script depends on"
          , Size "flags" 0 "flags on each of those libraries"
          ]
      , scenarioTest = \case
          [n, d, f] -> setupDeps n d f
          _ -> error "setup-deps takes packages, deps and flags"
      }
  , Scenario
      { scenarioName = "independent-goals"
      , scenarioSummary = "solve the same libraries again for every target, as independent goals"
      , scenarioSizes =
          [ Size "targets" 60 "targets that are solved independently"
          , Size "deps" 30 "libraries that every target depends on"
          , Size "flags" 0 "flags on each of those libraries"
          ]
      , scenarioTest = \case
          [n, d, f] -> independentTargets n d f
          _ -> error "independent-goals takes targets, deps and flags"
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

-- | The target depends on @n@ packages, and each of those depends on the same
-- @d@ libraries, as the packages of a large project all depend on @base@.
-- There is one version of everything, so the solver never backtracks.
--
-- Choosing the target leaves the solver with @n@ goals to choose from, and it
-- settles one of them at each step. At every step it does some work for every
-- goal that it hasn't settled yet, so the work is proportional to @n * n@.
wideTarget :: Int -> Int -> SolverTest
wideTarget n d =
  mkTest pkgs "wide-target" ["target"] (solverSuccess plan)
  where
    plan :: [(String, Int)]
    plan = [(name, 1) | name <- "target" : map pkgName [1 .. n] ++ sharedLibNames d 0]

    pkgs :: ExampleDb
    pkgs =
      map Right $
        [exAv "target" 1 [ExAny (pkgName i) | i <- [1 .. n]]]
          ++ [exAv (pkgName i) 1 (sharedLibDeps d) | i <- [1 .. n]]
          ++ sharedLibs d 0

    pkgName :: Int -> ExamplePkgName
    pkgName i = "pkg-" ++ show i

-- | The target depends on @n@ packages. Each of those has a setup script, and
-- both the package and its setup script depend on the same @d@ libraries. Each
-- library has @f@ flags. There is one version of everything, so the solver
-- never backtracks.
--
-- The solver has a separate goal for each dependency of each setup script, as
-- well as the goal for the library itself, so there are about @n * d@ goals.
-- The goals for one library are linked, so that they get the same version and
-- the same flags, but each of them chooses its flags separately.
--
-- The solver leaves the dependencies of setup scripts and the choices of flags
-- until last. So all of those goals wait together, and as in 'wideTarget'
-- the solver does some work for each of them at every step.
setupDeps :: Int -> Int -> Int -> SolverTest
setupDeps n d f =
  mkTest pkgs "setup-deps" ["target"] (solverSuccess plan)
  where
    plan :: [(String, Int)]
    plan = [(name, 1) | name <- "target" : map pkgName [1 .. n] ++ sharedLibNames d f]

    pkgs :: ExampleDb
    pkgs =
      map Right $
        [exAv "target" 1 [ExAny (pkgName i) | i <- [1 .. n]]]
          ++ [exAv (pkgName i) 1 (sharedLibDeps d) `withSetupDeps` sharedLibDeps d | i <- [1 .. n]]
          ++ sharedLibs d f

    pkgName :: Int -> ExamplePkgName
    pkgName i = "pkg-" ++ show i

-- | There are @n@ targets that the solver treats as independent goals, as
-- @--independent-goals@ asks it to. Each of them depends on the same @d@
-- libraries. Each library has @f@ flags. There is one version of everything,
-- so the solver never backtracks.
--
-- The solver has a separate goal for each dependency of each target, so there
-- are @n * d@ goals. The goals for one library may choose different versions
-- and flags. With one version of everything the solver links them all, but
-- each of them chooses its flags separately.
--
-- Without flags, the solver settles the @d@ goals of one target before it
-- moves on to the next. It leaves the choices of flags until last, so with
-- flags there are @n * d * f@ goals that wait together, and as in
-- 'wideTarget' the solver does some work for each of them at every step.
independentTargets :: Int -> Int -> Int -> SolverTest
independentTargets n d f =
  independentGoals $
    mkTest pkgs "independent-goals" targets (solverSuccess plan)
  where
    plan :: [(String, Int)]
    plan = [(name, 1) | name <- targets ++ sharedLibNames d f]

    pkgs :: ExampleDb
    pkgs =
      map Right $
        [exAv target 1 (sharedLibDeps d) | target <- targets]
          ++ sharedLibs d f

    targets :: [ExamplePkgName]
    targets = ["target-" ++ show i | i <- [1 .. n]]

-- | The libraries @lib-1@ to @lib-d@. Each has the flags @flag-1@ to @flag-f@,
-- and each flag brings in a dependency of its own when it is on.
sharedLibs :: Int -> Int -> [ExampleAvailable]
sharedLibs d f =
  [exAv (libName k) 1 [exFlagged (flagName j) [ExAny (extraName j)] [] | j <- [1 .. f]] | k <- [1 .. d]]
    ++ [exAv (extraName j) 1 [] | j <- [1 .. f]]

-- | A dependency on each of the libraries of 'sharedLibs'.
sharedLibDeps :: Int -> [ExampleDependency]
sharedLibDeps d = [ExAny (libName k) | k <- [1 .. d]]

-- | The names of the packages of 'sharedLibs'.
sharedLibNames :: Int -> Int -> [ExamplePkgName]
sharedLibNames d f = map libName [1 .. d] ++ map extraName [1 .. f]

libName :: Int -> ExamplePkgName
libName k = "lib-" ++ show k

flagName :: Int -> ExampleFlagName
flagName j = "flag-" ++ show j

extraName :: Int -> ExamplePkgName
extraName j = "extra-" ++ show j
