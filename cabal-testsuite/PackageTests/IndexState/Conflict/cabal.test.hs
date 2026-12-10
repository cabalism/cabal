import Test.Cabal.Prelude

-- Check index-states before the package index has been downloaded.
main = cabalTest' "no-index" $ recordMode DoNotRecord $ withRemoteRepo "repo" $ do
  let args = ["--dry-run", "all"]

  one <- cabal' "v2-build" args
  assertOutputDoesNotContain "openBinaryFile" one

  two <- cabal' "v2-build" (args ++ ["--index-state=2025-06-01T00:00:00Z"])
  assertOutputDoesNotContain "openBinaryFile" two
