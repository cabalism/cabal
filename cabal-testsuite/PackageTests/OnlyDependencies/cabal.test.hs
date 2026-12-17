import Test.Cabal.Prelude

-- The repository package middle depends on the local package bottom, so cabal
-- builds middle in place, like a local package. The same goes for upper, which
-- depends on bottom only through middle. With --only-dependencies, none of
-- bottom, middle and upper is built, but leaf (which the local package top
-- needs) is.
main = do
  cabalTest' "build" . recordMode DoNotRecord . withRepo "repo" $ do
    deps <- cabal' "v2-build" ["all", "--only-dependencies"]
    buildsOnlyLeaf deps
    cabal "v2-build" ["all"]

  -- The install command prunes its plan separately from build.
  cabalTest' "install" . recordMode DoNotRecord . withRepo "repo" $ do
    deps <- cabal' "v2-install" ["--lib", "top", "bottom", "--only-dependencies"]
    buildsOnlyLeaf deps
  where
    buildsOnlyLeaf deps = do
      assertOutputContains "leaf-1.0 (lib)" deps
      assertOutputDoesNotContain "middle-1.0 (lib)" deps
      assertOutputDoesNotContain "upper-1.0 (lib)" deps
      assertOutputDoesNotContain "bottom-1.0 (lib)" deps
      assertOutputDoesNotContain "top-1.0 (lib)" deps
