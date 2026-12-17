import System.FilePath ((</>))
import Test.Cabal.Prelude

-- A project can list a tarball with a file URL. The path in the URL is
-- percent-encoded, here for the space in the name of the directory.
main = cabalTest . recordMode DoNotRecord $ do
  skipIf "Windows: uses a file URL" isWindows
  env <- getTestEnv
  let sdistDir = testWorkDir env </> "source archive"
  cabal "v2-sdist" ["p", "--output-directory", sdistDir]
  writeSourceFile "cabal.tarball.project" $
    unlines
      [ "packages:"
      , "  q"
      , "  " ++ fileUri (sdistDir </> "p-1.0.tar.gz")
      ]
  -- The dependency of q is only in the tarball.
  withProjectFile "cabal.tarball.project" $ cabal "v2-build" ["q"]
