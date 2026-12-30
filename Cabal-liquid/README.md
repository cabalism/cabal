# Cabal-liquid

This package is not released.  It exists so that refinement type
specifications written in modules of the Cabal libraries can be checked with
[LiquidHaskell](https://ucsd-progsys.github.io/liquidhaskell/).

The specifications live in the modules they describe, as `{-@ ... @-}`
comments that are inert in an ordinary build.  LiquidHaskell is a GHC plugin
and supports one GHC version at a time, so it cannot be a dependency of the
libraries, which are GHC boot packages.  Instead this package compiles the
modules under verification a second time, from their own source files, with
the plugin enabled.

## Running the check

```
make liquid
```

which is

```
cabal build --project-file=cabal.liquid.project --builddir=dist-newstyle-liquid all
```

This needs the GHC that the pinned liquidhaskell targets, currently GHC 9.14,
and the `z3` SMT solver on the `PATH`.  The build products are kept apart
from the day-to-day `dist-newstyle` because the plugin changes how modules are
compiled.

A module passes when the plugin prints `**** LIQUID: SAFE ****` for it.
Failures are reported as GHC errors pointing at the module's source.

## Adding a module

Each module under verification is a symbolic link, in a sub-library of its
own, to the module of
the same name in the library that owns it, and is listed in `other-modules`
of `Cabal-liquid.cabal`.  Its imports still come from the compiled library.

```
ln -s ../../../../Cabal-syntax/src/Distribution/Types/Foo.hs Cabal-liquid/foo/Distribution/Types/Foo.hs
```

Do not put a whole library source directory on `hs-source-dirs`: GHC would
then compile every module reachable by import with the plugin.

## Assumptions

Specifications for library modules that are not themselves verified go in
companion modules named `<Module>_LHAssumptions`, which LiquidHaskell finds
by name.  These are trusted, not checked.  Keep them in the `assumptions`
sub-library so they are compiled before the modules that need them.

LiquidHaskell looks for these companions for the modules a verified module
imports directly, so a module must import a function from the module that
defines it, not from one that re-exports it, for the companion to be found.
Where a module is verified in its own sub-library and also imported by
another, its companion repeats the specifications proved there, so that the
importer can rely on what was checked: `Distribution.Utils.Generic` and its
companion are the example.

A reflected function that matches on a type from another module needs that
type declared in the logic with field names, in the companion of the module
that defines it; without the declaration the plugin invents selectors that
the module importing the reflected function cannot see.  A module's own
types get the declaration in the module.  After adding a companion, force
the modules that reflect over the type to recompile, since their sources
are unchanged.

A module that imports both `Data.Map` and `Data.Map.Strict` loads both of
their companions, and the functions the two modules share are the same
names, so an assumption about one of them from either companion applies.
The companions therefore share one `keySet` measure, that of the `Data.Map`
companion; with a measure each, `ConflictSet` took the `Data.Map.Strict`
measure in its specifications and the `Data.Map` assumption about `empty`,
and was unverifiable from the commit that added the `Data.Map` companion
until the two were made one.  A change to a companion calls for a rebuild
of every sub-library, not only the one being worked on.

Every function a verified module does not export has a specification,
even if it only restates the Haskell type.  Without one the plugin infers a
type for the function from its uses, which can cost hundreds of times the
constraints: `Linking` went from 92822 constraints to 40, `Validate` from
47251 to 22, `IndexConversion` from 117038 to none, and `Builder` from
23839 to 42, each by adding such specifications, those of `Validate` on
the where-bound traversal.  The inferred types also print as `Found false`
for consistent code, as the entry for `Builder` describes.  Exported
functions without a specification get their Haskell type and are not
affected.

## Modules under verification

- `Distribution.Types.VersionInterval`: the list of intervals built by
  `stage2and3` satisfies the two clauses of `invariantVersionIntervals`
  that do not depend on the versions being valid.  The stages of the
  conversion are also reflected into the logic, so they are written by
  plain recursion, with comparisons in place of `compare`, and exported for
  the proofs.  The sort is assumed, as a permutation that leaves the lower
  bounds non-decreasing, and so are the library's append, the wrapping of
  the result and the accessor that unwraps it.  The conversion back,
  `fromVersionIntervals`, is reflected too, as a recursion in place of the
  fold over a non-empty list, with the local definitions of
  `intervalToVersionRange` lifted to the top level, and so are the two
  relaxations, which the theorems show only enlarge the intervals.
- `Distribution.Types.Version`: the packed representation is well formed and
  only used for components that fit it, and `mkVersion` and `versionNumbers`
  are inverses.  What the bit operations do to the four 16-bit fields is
  assumed.

- `Distribution.Compat.NonEmptySet`: the set is never empty, so `panic` is
  unreachable, and each operation is described by the set it returns.  The
  specification of `delete` found that it discarded its own result.  The
  operations read the set through `toSet`, whose specification is assumed,
  see the newtype paragraph below.
- `Distribution.Utils.Generic`: the list utilities are described by the
  length and the elements of their results, `wrapLine` produces no empty
  line, `validateUTF8` reports an offset inside its input, and every
  recursion terminates.  `ordNub` and `ordNubRight` return the elements of
  their input without duplicates, and `listUnion` and `listUnionRight` the
  union of the elements, without duplicates when their biased argument has
  none.  For that `ordNub` has a loop of its own rather than `ordNubBy id`,
  the two unions drop members through a small recursion instead of `filter`,
  and `ordNubRight` is a recursion instead of a `foldr`; what `++` does to
  the elements is assumed in the module.  Other functions written with
  `foldr` have no specification.
- `Distribution.Types.VersionInterval.Legacy`: the invariant of
  `VersionIntervals` is the type of its field; conversion from a range, the
  complement and `relaxHeadInterval` are proved to keep it, the `Ord`
  instances to implement the documented containment orders, and the two
  interval merges to return non-empty intervals.  Union, intersection and
  `relaxLastInterval` are not checked, see the note in the module.
- `Distribution.Types.VersionRange.Internal`: compiled under the plugin with
  no specifications yet.  The recursion schemes and the parser are marked
  `lazy`, since they do not recurse on a smaller argument.  Under the
  integer model of `Version` little else here is provable.
- `Distribution.Utils.String`: `trim` only ever shortens.  The plugin
  ships that fact about `dropWhile` but not about `dropWhileEnd`, which the
  module assumes.  `Distribution.Utils.ShortText`, the other small utility
  module, is a synonym for `Text` on this branch, about which the plugin
  ships nothing, so there is nothing to check there.
- `Distribution.Utils.NubList`, of the Cabal library: the list has no
  duplicates, as the type of the field of each newtype, and the smart
  constructors, the unions behind the `Semigroup` instances and `mempty` are
  checked against it, given what the functions of
  `Distribution.Utils.Generic` were proved to do.  The instance methods are
  defined as functions with specifications, see the inference paragraph
  below.
- `Distribution.Version`: `simplifyVersionRange`, the range cabal-install
  prints in freeze files, listings and dependency errors, preserves the
  meaning of a range; `removeUpperBound` and `removeLowerBound`, which
  implement allow-newer and allow-older, only enlarge it; `isNoVersion` and
  `isSpecificVersion` are sound.  The functions are written by cases and
  application rather than with `null` and composition so that they can be
  reflected, and the caret transformations are marked `lazy`.
- `Distribution.Solver.Modular.PSQ`, of the cabal-install-solver library:
  each operation is described by the length of the queue it returns, the
  sorts and preferences return the same entries, `filterIfAny` and its
  key-based variant return a non-empty queue for a non-empty one, and the
  operations that take a first or least entry require a non-empty queue.
  What `sortBy`, `partition` and `minimumBy` of the list library do is
  assumed in the module, and the operations read the list through an
  assumed `toList` and `map` instead of `fmap`, for the reasons given below.
- `Distribution.Solver.Modular.WeightedPSQ`, of the same library: the
  documented invariant, that the entries are sorted by weight, is the type
  of the list inside, so every construction is checked against it.  The
  sort itself is assumed, as the one thing LiquidHaskell cannot state about
  `sortBy`, and so are the two maps over values, whose preservation of the
  weights it cannot follow through `map` or `traverse`.  The prefix taken
  by `takeUntil` is proved to stay sorted through a polymorphic helper with
  abstract refinements, and `filter` through a stronger assumption about
  the list library's `filter`.  The operations read the list through an
  assumed `toList`.
- `Distribution.Types.VersionRange`: `withinRange`, the meaning of a
  range, is reflected into the logic, and the `Theorems` module of the
  `semantics` sub-library, which is not a Cabal-syntax module, proves facts
  about it: a version is in its own `>=` and `^>=` ranges and not in its
  own `>` range, union and intersection mean disjunction and conjunction,
  and the intervals of a range, the list `asVersionIntervals` is specified
  to return, admit exactly the versions the range does.  The range built
  back from intervals admits exactly the versions the intervals do, so
  `normaliseVersionRange2` preserves the meaning of a range, and so does
  the syntactic `normaliseVersionRange`, and `isAnyVersion` is sound.  With
  that, every exported query, conversion and simplification of a version
  range is proved against `withinRange`.  For this
  `withinRange` is written by recursion on the range rather than with
  `foldVersionRange`, and `normaliseVersionRange` by recursion rather than
with `hyloVersionRange`, `majorUpperBound` is an uninterpreted function of the
  logic by opaque reflection, with its assumed bound, and the companion of
  the `Internal` module declares the `VersionRange` type with field names
  for the selectors reflection needs.  The folds and queries that recurse
  through a function are marked `lazy`.
- `Distribution.Solver.Modular.Version`, of the cabal-install-solver
  library: the solver's view of version ranges.  Its wrappers are reflected
  and a `Theorems` module of the `semantics` sub-library proves them
  against `withinRange`: `checkVR` is membership, `anyVR` admits every
  version, `eqVR v` admits `v` alone, and `.&&.` and `.||.` mean conjunction
  and disjunction, which follows from the theorem about
  `simplifyVersionRange`.  The wrappers are written in applied form for
  reflection; the solver library supplies the module's other imports, so the
  sub-library depends on it.
- `Distribution.Solver.Modular.ConflictSet`, of the same library: a conflict
  set is a set of variables, and each operation is specified by the keys of
  the map it returns, against a model of `Data.Map.Strict` by its keys alone
  that the `assumptions` sub-library provides.  `fromList` is a recursion
  through `insert` rather than `M.fromList` over a comprehension, since the
  keys of an association list cannot be a measure.  `unions` has no
  specification, since the variables of a list of conflict sets cannot be a
  measure either, see below.
- `Distribution.Solver.Modular.MergedPkgDep`, of the same library: the
  constraint that the dependencies seen so far place on a package, and the
  merging of a further dependency into it.  It was split out of `Validate`
  when the plugin hung on that module, and stays apart now that `Validate`
  verifies, so that reflection is confined to a small module the
  `Theorems` module imports.  `merge` and the functions that say
  what a constraint admits are reflected, and the `Theorems` module proves
  that a merge that succeeds admits exactly the instances the constraint
  and the dependency both admitted, and that one that fails does so because
  no instance satisfies both.  For this the inner loop of `merge` is a
  top-level function, the origins are appended by a recursion rather than
  `++`, and the conflict sets it reports are opaque to the logic.  The
  companions of `Package` and `Dependency` declare `I`, `CI` and
  `PkgComponent` with field names for reflection.
- `Distribution.Solver.Types.PackageIndex`, of the same library: the part
  of its `invariant` that does not mention the key, that every bucket is
  non-empty and strictly ascending by package identifier, is the type of
  the map inside the index, so `fromList`, `merge`, `override`,
  `overrideOrMerge`, `insert` and the deletions are checked against it,
  through a keys-only model of `Data.Map` in the `assumptions` sub-library
  whose value types carry the refinement.  The logic cannot compare
  identifiers, so the order is a rank `pkgKey` it knows nothing else
  about, and `comparePkgId` is assumed to agree with it; the sort and
  deduplication of `fixBucket` are assumed to give a bucket from a
  non-empty list, and `internalError` is trusted.  The recursions that
  keep a bucket sorted take the comparison as an argument rather than a
  `Package` constraint, rebuild the lists they pass on, and `insertNoDup`
  is top level with the package as an argument, for the reasons given
  below.
- `Distribution.Solver.Modular.Tree`, of the same library: the first
  documented invariant of `GoalChoice`, that its queue of goals is never
  empty, is the type of that field in `Tree` and in `TreeF`, so every
  construction of a goal choice node is checked against it.  The
  companion of `PSQ` restates what that module proves about the lengths of
  the queues its operations return, and `PSQ` gains a `traverse` and a
  `sequence`, assumed to keep the length, which `innM` uses in place of
  the derived ones.  The recursion schemes are not checked for termination,
  since they recurse through `fmap`.
- `Distribution.Solver.Modular.Preference`, of the same library, in the
  same sub-library: the transformations that rebuild goal choice nodes,
  `sortGoals`, `firstGoal`, `preferBaseGoalChoice`, `deferSetupExeChoices`,
  `deferWeakFlagChoices` and `preferReallyEasyGoalChoices`, are checked to
  keep the queue non-empty, which is where `filterIfAny` returning a
  non-empty queue for a non-empty one earns its keep.  The weight that
  ranks a version among the options divides by the number of options,
  which LiquidHaskell cannot see is not zero, so that quotient is an
  assumed `ratio`; the traversal enforcing the single instance restriction
  is top level and not checked for termination.
- `Distribution.Solver.Modular.Cycles`, of the same library, in the same
  sub-library: the cycle detection rebuilds goal choice nodes with the
  queue's own `map`, and is checked to keep them non-empty.  Its traversal
  and the closure of the reverse dependencies are not checked for
  termination, and its internal error is trusted.  `Explore`, which takes
  a goal from every goal choice node and so needs the invariant, could not
  be compiled under the plugin at the time, see below.
- `Distribution.Solver.Modular.Assignment`, of the same library: `toCPs`
  carried a `fromJust` marked `TODO: why this is safe?`, and two lookups in
  the package assignment that could fail the same way.  Its specification
  answers: given that every package in the reverse dependency map has an
  instance in the assignment, which is the precondition, the packages
  `toCPs` handles are the keys of a graph built from the map's entries, so
  each is in the map, has an instance, and is found again by the graph's
  lookup.  The graph module cannot be verified, as the plugin has no model
  of arrays, so its companion assumes that `graphFromEdges` keeps the keys
  it is given, as an abstract refinement, and the `Data.Map` companion gains
  `!` and the keys of `toList`.  Removing the precondition, or either half
  of the assumption about the graph, is caught.
- `Distribution.Solver.Types.ProjectConfigPath`, of the same library: the
  path of imports leading to a project configuration file is a non-empty
  list, and `canonicalizeConfigPath` rebuilt it with `NE.fromList` from the
  `init` of a `scanr`, whose length the plugin cannot know because it comes
  back through `sequence`, so the plugin rejected the call.  The function
  is now a direct recursion over the non-empty list, which the plugin
  checks to keep the length and to terminate, and which canonicalizes each
  importer once where the scan ran the chain of actions again for every
  element.  The companion for `Data.List.NonEmpty` is new and small, as the
  plugin ships none; it shares the `neLen` measure of the
  `Distribution.Compat.Prelude` companion.  Dropping the cons or recursing
  on the whole list is caught.

- `Distribution.Solver.Modular.ConfiguredConversion`, of the same library:
  `convCP` looks the instance the solver chose up in the installed package
  index with `fromJust`, or in the source package index with an `error` for
  the empty case.  Its precondition is that the instance is in the index it
  came from, and the plugin checks that this makes both lookups total,
  with the `error` unreachable.  `convPI` names the package id of a source
  instance directly from its name and version, where it went through
  `convConfId` and the package identity of a solver id, which the plugin
  could not follow.  The two indexes are modelled by companions as the set
  of ids each lookup finds, and the `Configured`, `PackagePath` and
  `Distribution.Package` companions declare `CP`, `Qualified` and
  `PackageIdentifier` so the specifications can reach the instance.
  Dropping the precondition fails both lookups, and dropping either half of
  it fails the lookup it guards.

- `Distribution.Solver.Modular.Dependency`, of the same library: the home
  of `FlaggedDep`, with no specifications yet.  The plugin could not take
  the type's two synonyms before pull request 2875, see the limitations
  below.  Its traversals recurse through `map` and `concatMap` and are
  marked `lazy`; the point-free ones are eta-expanded, since the
  termination check crashes on a recursive binding with a function type and
  no lambdas (fixed on a branch, not in the pin).
- `Distribution.Solver.Modular.Validate`, of the same library: the module
  that would not load, now verified with no specifications of its own,
  96 thousand constraints.  Two plugin switches are set in the module:
  `--no-pattern-inline`, as a `do` block of the list monad otherwise gets a
  refined monadic type the plugin refuses, and `--prune-unsorted`, as
  constraints reach the solver with a selector of the validation state
  free.  Its lookups of an instance in the index go through `instanceInfo`
  of `Index`, and those of the saved dependencies through `present`, an
  assumed total lookup; both name an invariant the module relies on
  without proving it, that the index has every instance the tree offers
  and the saved dependencies have every package chosen.  The traversals
  are marked `lazy`; a `lazy` on the enclosing function covers its
  where-bound group.  `merge` stays in `MergedPkgDep`, for the reason given
  in that entry.
- `Distribution.Solver.Modular.Explore`, of the same library: the consumer
  of the never-empty goal choice.  `getBestGoal` takes the maximum of the
  queue and `getFirstGoal` its head, with an `error` for the empty case;
  both now require a non-empty queue, which the `Tree` companion restates
  for the library's copy of the tree, and the `error` is shown unreachable
  by matching on the queue's list.  `assign` rebuilds goal choice nodes
  with the queue's own `map`.  The index lookup of a chosen instance goes
  through `instanceInfo`, as in `Validate` and `Linking`.  Dropping the
  precondition, or emptying the queue in `assign`, is caught.


- `Distribution.Solver.Modular.Builder`, of the same library: where goal
  choice nodes are made.  A node is built only when there are open goals,
  from `splits` of the goal list, which is specified to keep the length,
  so the queue is non-empty by construction; with the companion's
  declaration of the tree this is checked.  The invariant is thereby proved
  at its source, kept through `Preference` and `Cycles`, and consumed in
  `Explore`.  `addChildren` is marked `lazy` and the internal error of
  linking is not checked.  Dropping the guard on open goals, or an element
  in `splits`, is caught.  `addChildren` has a specification that only
  restates its type.  Without one the plugin infers a type for it, since
  it is not exported, at several hundred times the constraints, and
  reports the inferred types of the states it builds as `Found false`; a
  failing check placed in those states is still caught, so the reports
  were about the inferred types and not the checking.  The finding is
  noted for upstream.

- `Distribution.Solver.Modular.Index`, of the same library: the index the
  tree is built from.  Nothing is specified; `instanceInfo`, the lookup of
  a chosen instance that `Explore`, `Validate` and `Linking` share, is
  marked `ignore`, the one place the index invariant is taken on trust.
  Without the mark the two lookups in it are reported, as they should be.

- `Distribution.Solver.Modular.Linking`, of the same library: the
  validation of linked packages.  Nothing is specified beyond totality.
  The lookups of a link group and of the saved dependencies go through
  `present`, an assumed total lookup as in `Validate`; the index lookup
  goes through `instanceInfo`.  The walk over a dependency and its
  requalified copy matched the pair with irrefutable patterns, which GHC
  desugars to a pattern error the totality check reports; it now matches
  the copy by a case whose other alternative is `otherShape`, an internal
  error the plugin does not check.  The traversals are marked `lazy` and
  the goal choice is rebuilt with the queue's `traverse`.  Without the
  mark on `otherShape` its `error` is reported.

- `Distribution.Solver.Modular.IndexConversion`, of the same library: the
  conversion of the package indexes into the solver's.  Nothing is
  specified beyond totality.  The conversions of a condition tree and its
  branches are marked `lazy`.  The lookup of a flag named in a condition
  goes through `declaredFlag`, taken on trust: the parser rejects a
  package whose conditions name a flag it does not declare, which was
  confirmed by building one.  Without the mark the lookup is reported.

## Theorems

A theorem is a function whose specification is the statement and whose body
is the proof, returning `()`.  With `--reflection` the definition of a
reflected function is available in the logic, and with `--ple` the plugin
unfolds it as far as needed, so a theorem that follows from the definitions
has `()` for its proof.  A fact that comes from an assumed specification,
such as the bound on `majorUpperBound`, enters the proof by naming the value
in a `let`, as `withinMajorBound` does.  Reflection needs the data type to
have a declaration in the logic with field names, which the companion of
`Distribution.Types.VersionRange.Internal` provides for `VersionRange`.

The proof about intervals is an induction over the range and over the
lists of each stage, one lemma per function.  Unfolding stops at a guard
the solver cannot decide, so a proof about arbitrary bounds matches on their
constructors and compares their versions itself, and the value of a measure
such as `isBounded` is known only for a variable matched against a
constructor, not for one that merely failed an earlier pattern.  A function
named in a specification must be exported by its module, which is why the
stages of the conversion are.  The library's `++` and `sortBy` have no
unfolding in their interface files, so they cannot be reflected; they are
opaque functions of the logic, and what the proofs need of them is assumed
in one place each.  The smart constructors of ranges are reflected from
their unfoldings, which `cabal.liquid.project` asks GHC to expose for
Cabal-syntax; without that an imported function cannot be reflected.
Declaring a function `opaque-reflect` turns its specification into an
assumption, with a warning, so a function whose specification should stay
checked is reflected instead, which needs its body in applied rather than
point-free form.  A reflected function with a guard inside a case
alternative, such as `isSpecificVersion`, is unfolded only when the proof
mirrors its case analysis, pattern and guard alike.

### Why the folds became recursions

`withinRange`, `stage1` and `normaliseVersionRange` were written with
`foldVersionRange`, `cataVersionRange` and `hyloVersionRange`, and are now
plain recursions on the range.  Three things in the recursion schemes stand
in the way of reflecting them as they were, and only the first is a matter
of annotation.  The algebra passed to the fold is a local function, and
reflection lifts top-level functions only, so it would have had to move to
the top level in any case.  The schemes recurse through `fmap`, the derived
`Functor` method of the base functor, which no annotation can lift into the
logic.  And a hylomorphism terminates only for a coalgebra that shrinks its
argument, which the termination check cannot see, while a reflected
function must pass that check because the proof engine unfolds its
equations.  Specifying the fold instead of reflecting it does not help
either: the statements quantify over every version, and a refinement
carries no quantifier, so the specification would be the theorem assumed.

A rewrite that keeps the fold style is open.  `cataVersionRange` written by
explicit recursion over the eight constructors, without `fmap`, is
structural and reflectable, and with the algebras lifted to the top level
the three functions could be folds again, the proofs unfolding through the
scheme.  That moves the change into the Internal module rather than
removing it, and it does not reach `hyloVersionRange`, whose only use here
has `projectVersionRange` as its coalgebra and so is a catamorphism in all
but name.  The direct recursions were chosen as the smaller change; the
fold-preserving route is the alternative to offer if the maintainers prefer
the schemes kept in use.

## Known limitations of the plugin

The helper package is built without optimisation because LiquidHaskell cannot
handle `UNPACK` fields.  The plugin is taken from the upstream repository
rather than Hackage because the fixes it needs are not released yet, see
`cabal.liquid.project`.

Newtypes are a moving target.  Since develop 91a3d05d a newtype is a type
of its own and the refinement of its field is checked where a value is
built, with or without a type parameter (issue 2813, fixed by pull request
2817 on 2026-12-13; before it a parameterised newtype such as `NubList a`
was built unchecked).  Unwrapping is the remaining half: matching `NES s`
gives `s` the refinement of the field but not `s == nesSet arg`, so a
specification that speaks of the argument's set cannot be proved through a
pattern match (issue 2766).  `NonEmptySet` therefore reads its set through
`toSet`, whose specification is assumed, once, and the other operations are
checked against it; `PSQ` and `WeightedPSQ` do the same through `toList`.

An `assume` on a function defined in the module replaces its type but does
not stop the plugin checking the obligations inside its body, such as a
construction against a field refinement.  Add `ignore` for that, as on the
value maps of `WeightedPSQ`.

An abstract refinement cannot be applied to a tuple type, `(w, k, v)<p>` is
read as the tuple's own refinement parameters, so a helper that must keep
an element refinement is written over a type variable instead:
`takeThrough` in `WeightedPSQ`.

A binder without a specification is treated in two ways.  An exported
function gets true argument types and its body is checked.  An unexported
function, or an instance method, gets a type the solver infers, and when
nothing in the module calls it the inferred argument types can be `false`,
under which the body proves anything.  So every unexported function that
builds a checked type needs a specification, one with no refinements will
do, and an instance method should be defined as such a function:
`(<>) = unionNubList` in `NubList`.  Without that the `Semigroup` instance
of `NubList` passed with `++` in place of the union.

An `assume` for an imported function that liquid-base already specifies,
such as `++`, is ignored when written in an `_LHAssumptions` companion but
takes effect written in the verified module itself.

A local group of mutually recursive functions must have a type signature on
each of them or on none: with a signature on some, the pinned plugin crashes
in its termination check.  This is fixed by pull request 2881, not merged
yet, whose branch was verified against `validateUTF8` without its extra
signatures; the signatures stay until the fix is in the pin.  A local function
whose inferred type is more general than its use, such as a helper on
`(a, UpperBound)`, needs a signature too, or nothing is known about the
component with the type variable.

A refinement on a component of a tuple, `({v:Int | 0 < v}, Bool)`, is not
related to the measures `fst` and `snd` of a binder of that type, in either
direction, so properties of pairs must be written on the pair with `fst` and
`snd`.  An abstract refinement can only be placed on a component, which is
why the recursions in the Legacy interval module cannot be told, in their
types, which bound their results lie beyond.

A measure over a list must be polymorphic in the elements.  One over a list
of a particular type, `[ConflictSet]` or `[(k, v)]`, is rejected with a sort
error when it is attached to the list constructors, which is why the keys of
an association list and the variables of a list of conflict sets cannot be
measures.  A measure over a newtype is known only where the constructor is
visible, and a refinement on the field of a newtype cannot be checked, since
the accessor is a coercion rather than a selection; so a property of every
value of a newtype is written out in terms of its accessor instead.

A recursive function with a class constraint recurses through a local
binding that GHC makes for it, which closes over the dictionary.  The
specification applies to the outer binding only, so the recursive calls are
checked against an inferred type, and an abstract refinement such as the
order of a list is not inferred: `mergeBuckets` with a `Package` constraint
failed at every cons, and verified once the comparison became an argument.
In the same vein, a list bound by an as-pattern and passed on whole is not
known to have elements beyond the head just compared, so the recursive
calls rebuild the list from its parts, and a local function that closes
over a value cannot have its type instantiated at that value, so
`insertNoDup` takes the package as an argument.

Before pull request 2875, in the pin since develop 442c9fb2, the plugin died
on a parameterised data type whose fields recurse through a synonym of a
synonym, once the type was used at an argument: it printed
`Stack space overflow` and GHC either exited or sat for ever at no CPU.
The solver's `FlaggedDep` is such a type, with fields `TrueFlaggedDeps qpn`
and `FalseFlaggedDeps qpn` over `FlaggedDeps qpn`, so no module that named
it, or a type that mentions it such as `Index`, could be verified, which is
why `merge` was first put in a module of its own.  For a time the two
synonyms stood for `[FlaggedDep qpn]` directly, one layer, which the plugin
took; with the fix they are synonyms of `FlaggedDeps` again, and
`Dependency`, `Validate`, `Builder`, `Explore`, `Index`, `IndexConversion`
and `Linking` verify as the solver wrote them.  Reported upstream as issue
2874.

Two verified modules can share a sub-library only when neither imports a
library module that mentions a type the other defines.  `Explore` imports
`Message`, which mentions `FailReason` from `Tree`; in a sub-library with
`Tree` it would see two `FailReason` types, the sub-library's and the
library's, and not compile.  A module in that position gets a sub-library of
its own, and the invariant it relies on is restated in a companion for the
module that defines it.

With `{-@ LIQUID "--adt" @-}` the module's data types are declared to the
solver as data types.  That gives equality of values with equal fields and
that a value of a two-constructor type which is not one constructor is the
other; without it neither holds.

An `instance` specification, `{-@ instance Ord T where <= :: ... @-}`, is
checked for a method the instance defines and must be `assume`d for one it
takes from the class default.

Check that a module's verification is not vacuous: a `WARNING: Found false`
line from the plugin means some binder was inferred to be unreachable, and if
that binder is top level every specification in the module passes trivially.
The line is expected for an argument specified as `false`, such as the
message of `panic` in `NonEmptySet`, and absent for some vacuous instance
methods, so breaking the code on purpose and expecting UNSAFE is the only
reliable test.
