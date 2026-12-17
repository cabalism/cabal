import Test.Cabal.Prelude

-- The repository package middle depends on the local package bottom, so cabal
-- builds middle in place, like a local package. The same goes for upper, which
-- depends on bottom only through middle. With --only-dependencies, when top and
-- bottom are both targets, none of bottom, middle and upper is built, but leaf
-- (which the local package top needs) is.
main = do
  cabalTest' "build" . recordMode DoNotRecord . withRepo "repo" $ do
    deps <- cabal' "v2-build" ["all", "--only-dependencies"]
    buildsOnly ["leaf"] deps
    cabal "v2-build" ["all"]

  -- Here bottom is not a target, so everything that top depends on is built.
  cabalTest' "one-target" . recordMode DoNotRecord . withRepo "repo" $ do
    deps <- cabal' "v2-build" ["top", "--only-dependencies"]
    buildsOnly ["bottom", "leaf", "middle", "upper"] deps

  -- Nothing is built for bottom, as it has no dependencies to build.
  cabalTest' "no-dependencies" . recordMode DoNotRecord . withRepo "repo" $ do
    deps <- cabal' "v2-build" ["bottom", "--only-dependencies"]
    assertOutputContains "Up to date" deps
    buildsOnly [] deps

  -- The install command prunes its plan separately from build.
  cabalTest' "install" . recordMode DoNotRecord . withRepo "repo" $ do
    deps <- cabal' "v2-install" ["--lib", "top", "bottom", "--only-dependencies"]
    buildsOnly ["leaf"] deps
  where
    buildsOnly names deps = do
      mapM_ (\n -> assertOutputContains (lib n) deps) names
      mapM_ (\n -> assertOutputDoesNotContain (lib n) deps) $ filter (`notElem` names) packages
    lib name = name ++ "-1.0 (lib)"
    packages = ["bottom", "leaf", "middle", "top", "upper"]
