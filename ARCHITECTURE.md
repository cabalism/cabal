# Architecture

This is a map of the code in this repository. It names the packages, the
interfaces between them and the main types and functions, and says where to
read more. It does not explain the code in detail. The detail belongs in
module headers and Notes next to the code.

For how to build, test and contribute, see [CONTRIBUTING.md](CONTRIBUTING.md).

## Packages

The packages that ship to users, each depending on the ones above it:

| Package | What it is |
|---|---|
| `Cabal-syntax` | The `.cabal` file format: types, parser, printer. |
| `Cabal` | Builds one package. The library behind `Setup.hs`. |
| `Cabal-hooks` | The API a package uses with `build-type: Hooks`. |
| `cabal-install-solver` | The dependency solver. |
| `hooks-exe` | Lets `cabal-install` run a package's hooks. |
| `cabal-install` | The `cabal` program. Builds a project of packages. |

`Cabal-syntax` and `Cabal` are GHC boot libraries. GHC ships them, so they
build with few dependencies and their releases follow GHC's.

The rest of the repository supports development:

| Directory | What it is |
|---|---|
| `Cabal-tests` | Unit and golden tests for `Cabal` and `Cabal-syntax`. |
| `cabal-testsuite` | Tests that run `Setup` and `cabal` on small packages. |
| `cabal-install/tests` | Unit and integration tests for `cabal-install`. |
| `Cabal-QuickCheck`, `Cabal-tree-diff`, `Cabal-described` | Instances and grammars used by the tests. |
| `cabal-validate` | Builds and tests everything the way CI does. |
| `bootstrap` | Builds `cabal` with only GHC, for new platforms. |
| `cabal-benchmarks`, `solver-benchmarks` | Benchmarks. |
| `doc` | The users guide. |

## Interfaces

Four interfaces have users outside this repository. Changes to them break
other people's tools, which is why they change slowly.

1. **The `.cabal` file format** and the `Cabal-syntax` API that reads it.
   Hackage, formatters, editor plugins and distribution packaging tools all
   parse `.cabal` files with this library. The format is versioned by
   `cabal-version`, see `Distribution.CabalSpecVersion` and
   `doc/file-format-changelog.rst`.

2. **The `Distribution.Simple` API** in `Cabal`. Every package with
   `build-type: Custom` has a `Setup.hs` written against it. `Cabal-hooks`
   is the narrower API meant to replace it.

3. **The `Setup` command line**: `Setup configure`, `build`, `copy`,
   `register` and so on, documented in `doc/setup-commands.rst`.
   `cabal-install` uses it to build packages, and so do Stack and
   distribution build scripts. A `Setup` built against an old `Cabal` has
   to keep working, so `cabal-install` only passes the flags that version
   understands. See `Distribution.Client.Setup` (`filterConfigureFlags`).

4. **What `cabal` writes for other tools**: `plan.json` in
   `dist-newstyle/cache`, GHC environment files, the output of
   `cabal path`, and the build info file whose schema is
   `doc/json-schemas/build-info.schema.json`. `plan.json` is written by
   `Distribution.Client.ProjectPlanOutput` and has no schema. External
   commands (`cabal-<name>` on the `PATH`, see `doc/external-commands.rst`)
   are also part of this interface.

`doc/cabal-interface-stability.rst` says what is promised for the first
three.

## What GHC expects

Much of the design follows from how GHC works. GHC is the only compiler
with a backend in `Cabal`. The file format still names other compilers.

- GHC finds dependencies in **package databases**. A library has to be
  registered with `ghc-pkg` before anything can depend on it. This is why
  there is a register step, and why `cabal-install` keeps a store of
  registered packages and a database per project.
- Every registered library has a **unit id**. `cabal-install` computes it
  from a hash of everything that affects the build, in
  `Distribution.Client.PackageHash`. Two builds with the same hash can
  share a store entry.
- `ghc --make` compiles the modules of one component and works out their
  order itself. So `Cabal` passes GHC a list of modules, and
  `cabal-install` schedules components, not modules.
- A library can be built several **ways** (vanilla, profiling, dynamic).
  A dependency has to be built every way its dependents need.
- **Backpack** lets a library have signatures that are filled in later.
  The code for it is in `Distribution.Backpack.*`, and it is why planning
  works on components and has an instantiation step.

## `Cabal-syntax`

A `.cabal` file is parsed to a `GenericPackageDescription`, which still has
its conditionals and flags. Choosing flags, a platform and a compiler turns
it into a `PackageDescription`.

- `Distribution.Fields` parses the outer layout to fields and sections.
- `Distribution.FieldGrammar` and
  `Distribution.PackageDescription.FieldGrammar` describe each field once,
  for both parsing and printing.
- `Distribution.PackageDescription.Parsec` and `.PrettyPrint` are the
  entry points.
- `Distribution.Types.*` holds the types, one module for each.
- `Distribution.InstalledPackageInfo` is the format `ghc-pkg` registers.

## `Cabal`

`Cabal` builds a single package whose dependencies are already installed.
It does not choose versions or download anything.

`Distribution.Simple` has the entry points a `Setup.hs` calls:
`defaultMain`, `defaultMainWithHooks` for `Custom` and
`defaultMainWithSetupHooks` for `Hooks`. They parse the command line and
run one of the commands in `Distribution.Simple.Setup.*`.

- **configure** (`Distribution.Simple.Configure`) finds the compiler and
  other programs, resolves flags and dependencies against the package
  database, and writes a `LocalBuildInfo` to `dist/setup-config`. Every
  later command reads it.
- **build** (`Distribution.Simple.Build`) runs preprocessors, generates the
  `Paths_` and macros files, and calls the compiler backend in
  `Distribution.Simple.GHC` and `Distribution.Simple.GHC.Build`.
- **copy** and **register** (`Distribution.Simple.Install`, `.Register`)
  put the result somewhere and tell `ghc-pkg` about it.
- **haddock**, **test**, **bench**, **repl** and **sdist** have a module
  each under `Distribution.Simple`.

`Distribution.Simple.Program.*` wraps the programs `Cabal` runs: `ghc`,
`ghc-pkg`, `ar`, `ld` and others. `Distribution.Simple.SetupHooks.*` and
`Cabal-hooks` implement the `Hooks` build type.
`Distribution.PackageDescription.Check` holds the checks behind
`cabal check`.

## `cabal-install`

`cabal-install` builds a project: local packages plus their dependencies
from Hackage and elsewhere. It decides what to build, then asks `Cabal` to
build each package.

`Distribution.Client.Main` parses the command line and dispatches. Each
command has two versions. The `v2-` commands in `Distribution.Client.Cmd*`
are the default and work on projects. The `v1-` commands (`Install`,
`Configure`, `Freeze` and others) are the older implementation.

### The pipeline for a `v2-` command

The header of `Distribution.Client.ProjectOrchestration` explains the
design. Deciding what to do is kept apart from doing it, and everything
the second part needs is in the `ElaboratedInstallPlan`. `cabal build`
goes through these steps:

1. **Read the project.** `establishProjectBaseContext` calls
   `rebuildProjectConfig`, which reads `cabal.project`, its imports and
   the global config into a `ProjectConfig`, and finds the local packages.
   The parser is in `Distribution.Client.ProjectConfig.*`.
2. **Plan.** `rebuildInstallPlan` in `Distribution.Client.ProjectPlanning`
   runs these phases:
   - configure the compiler and programs
   - run the solver, giving a `SolverInstallPlan` of package versions and
     flags
   - elaborate that into an `ElaboratedInstallPlan`, which records for
     each component its unit id, flags, paths and how to run its setup
   - write `plan.json`
   - improve the plan by replacing packages that are already in the store
3. **Select targets.** The command turns its arguments into
   `TargetSelector`s (`Distribution.Client.TargetSelector`), resolves them
   against the plan and prunes the plan to what they need.
4. **Dry run.** `rebuildTargetsDryRun` in
   `Distribution.Client.ProjectBuilding` works out which packages are out
   of date without changing anything.
5. **Build.** `rebuildTargets` executes the plan in dependency order, in
   parallel (`Distribution.Client.JobControl`). Local packages are built in
   place under `dist-newstyle`. Other packages are built and installed to
   the store (`Distribution.Client.Store`). The code for both is in
   `Distribution.Client.ProjectBuilding.UnpackedPackage`.
6. **Report.** `runProjectPostBuildPhase` records what is now up to date,
   writes GHC environment files and reports failures.

Steps 1 and 2 are cached. `Distribution.Client.RebuildMonad` and
`Distribution.Client.FileMonitor` rerun a phase only when its inputs or
the files it read have changed. `Distribution.Client.DistDirLayout` says
where everything under `dist-newstyle` goes.

### Running `Setup`

`Distribution.Client.SetupWrapper` runs the `Cabal` commands for a package.
For `Simple`, `Configure` and `Hooks` packages it can call the `Cabal`
library it was built with directly (`Distribution.Client.InLibrary`).
For `Custom` packages, or when the package needs a different `Cabal`
version, it compiles `Setup.hs` and runs it as a separate program.
`Distribution.Client.ProjectPlanning.SetupPolicy` decides which `Cabal`
version a setup script gets.

### Package sources

`Distribution.Client.IndexUtils` reads the package index of each
repository. Secure repositories go through the `hackage-security`
library. `Distribution.Client.FetchUtils`, `.HttpUtils` and `.VCS`
download tarballs and clone source repositories.

## The solver

The solver takes the available packages, the installed packages,
constraints and preferences, and returns a version and flag assignment for
every package needed. `cabal-install` calls it through
`Distribution.Client.Dependency` (`resolveDependencies`). The interface is
the `DependencyResolver` type, and `modularResolver` in
`Distribution.Solver.Modular` implements it.

`Distribution.Solver.Modular.Solver` (`solve`) is a pipeline over a lazy
search tree (`Tree`):

1. `Builder` builds the tree of all choices: package versions, flags and
   stanzas.
2. `Preference` removes the choices that constraints rule out.
3. `Validate` marks the branches that are inconsistent.
4. `Preference` then orders the remaining choices by the preferences, and
   orders the goals.
5. `Cycles` rejects cyclic dependencies.
6. `Explore` searches depth first with backjumping, using conflict sets to
   skip choices that cannot help.

`IndexConversion` and `ConfiguredConversion` translate between
`cabal-install`'s types and the solver's. `Linking` handles packages that
appear more than once in a plan, such as a library and a build tool's copy
of it. `Message` and `Log` produce the output seen on failure.

## Where to read next

- The header of `Distribution.Client.ProjectOrchestration`, then
  `ProjectPlanning` and `ProjectBuilding`.
- `doc/nix-local-build.rst` and `doc/package-concepts.rst` in the users
  guide, for the model the code implements.
- `doc/internal`, for the design of multi-component repl and bytecode
  libraries.
- The Notes in the source. Search for `Note [`.
