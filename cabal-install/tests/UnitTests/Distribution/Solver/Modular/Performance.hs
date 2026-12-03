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
      { scenarioName = "late-conflict"
      , scenarioSummary = "fail at the end of a chain of packages that each depend on the next under a flag"
      , scenarioSizes =
          [ Size "depth" 8 "packages in the chain"
          , Size "versions" 2 "versions of each package in the chain"
          , Size "flags" 1 "flags on each package in the chain, 0 or 1"
          ]
      , scenarioTest = \case
          [n, v, f] -> lateConflict n v (f /= 0)
          _ -> error "late-conflict takes depth, versions and flags"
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

-- | The target needs version 2 of @x@ and the first package of a chain of @n@
-- packages. Each package in the chain has @v@ versions that all depend on the
-- next package, and every version of the last one needs version 1 of @x@. The
-- solver chooses @x@ first, so it only finds the conflict when it reaches the
-- end of the chain.
--
-- Without flags, the solver tries the newest version of each package in the
-- chain and skips the older ones, because they depend on the next package too
-- and so can't resolve the conflict. The work is proportional to @n * v@.
--
-- With flags, each package in the chain has a flag. With the flag on it
-- depends on the next package and with the flag off it depends on a twin of the
-- next package that fails the same way. When the solver decides whether to
-- skip a version, it only looks at dependencies that aren't under a flag, and
-- it never skips a value of a flag. So it tries every version and both values
-- of the flag at every step of the chain, and the work is proportional to
-- @(2 * v) ^ n@.
lateConflict :: Int -> Int -> Bool -> SolverTest
lateConflict n v flags =
  goalOrder [P QualNone "target", P QualNone "x"] $
    mkTest pkgs "late-conflict" ["target"] anySolverFailure
  where
    pkgs :: ExampleDb
    pkgs =
      map Right $
        [exAv "target" 1 [ExFix "x" 2, ExAny (link 1)]]
          ++ [exAv "x" i [] | i <- [1, 2]]
          ++ [exAv (name i) j (next i) | i <- [1 .. n], name <- names, j <- [1 .. v]]

    names :: [Int -> ExamplePkgName]
    names = if flags then [link, twin] else [link]

    next :: Int -> [ExampleDependency]
    next i
      | i == n = [ExFix "x" 1]
      | flags = [exFlagged "f" [ExAny (link (i + 1))] [ExAny (twin (i + 1))]]
      | otherwise = [ExAny (link (i + 1))]

    link :: Int -> ExamplePkgName
    link i = "link-" ++ show i

    twin :: Int -> ExamplePkgName
    twin i = "twin-" ++ show i
