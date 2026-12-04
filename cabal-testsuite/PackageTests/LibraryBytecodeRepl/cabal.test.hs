import Test.Cabal.Prelude

import Data.Time.Clock (getCurrentTime)
import System.Directory (setModificationTime)

-- Test that `repl` honours --enable-library-bytecode: GHCi writes bytecode
-- (.gbc) and interface files into the build directory and reuses them on the
-- next run, and reuses those written by `build`. See #11981.
main = do
    -- A first repl writes the bytecode files, a second one reuses them.
    cabalTest' "repl-then-repl" $ defaultRecordMode RecordMarked $ do
        -- Bytecode artifacts are only supported in GHC >= 9.15.0
        skipUnlessGhcVersion ">= 9.15"
        env <- getTestEnv
        r1 <- cabalWithStdin "v2-repl" ["--enable-library-bytecode", "lib:library-bytecode-repl"] ":show modules"
        assertOutputContains "Compiling Lib" r1
        gbcs <- liftIO $ matchGlob (testDistDir env) "**/Lib.gbc"
        assertBool "expected a Lib.gbc file after cabal repl" (not (null gbcs))
        r2 <- cabalWithStdin "v2-repl" ["--enable-library-bytecode", "lib:library-bytecode-repl"] ":show modules"
        assertOutputDoesNotContain "Compiling Lib" r2
        assertOutputContains "Ok, one module loaded." r2

    -- A build writes the bytecode files, a repl reuses them.
    cabalTest' "build-then-repl" $ defaultRecordMode RecordMarked $ do
        skipUnlessGhcVersion ">= 9.15"
        cabal "v2-build" ["--enable-library-bytecode", "lib:library-bytecode-repl"]
        r <- cabalWithStdin "v2-repl" ["--enable-library-bytecode", "lib:library-bytecode-repl"] ":show modules"
        assertOutputDoesNotContain "Compiling Lib" r
        assertOutputContains "Ok, one module loaded." r

    -- The repl writes and reuses bytecode for executables too.
    cabalTest' "exe-repl" $ defaultRecordMode RecordMarked $ do
        skipUnlessGhcVersion ">= 9.15"
        r1 <- cabalWithStdin "v2-repl" ["--enable-library-bytecode", "exe:exe"] ":show modules"
        assertOutputContains "Compiling Main" r1
        r2 <- cabalWithStdin "v2-repl" ["--enable-library-bytecode", "exe:exe"] ":show modules"
        assertOutputDoesNotContain "Compiling Main" r2
        assertOutputContains "Ok, one module loaded." r2

    -- The premises of Note [Reusing bytecode in the repl], each provoked so
    -- that a change in GHC shows up here first.

    -- (2) PIC is in GHC's recompilation fingerprint. A build without -fPIC
    -- writes interface files a dynamically linked GHCi rejects, which is why
    -- build passes -fPIC with bytecode on. If this stops failing, GHC no
    -- longer fingerprints PIC and the -fPIC workaround can go.
    cabalTest' "pic-mismatch" $ recordMode DoNotRecord $ do
        skipUnlessGhcVersion ">= 9.15"
        skipUnlessDynamicGhc
        cabal "v2-build" ["--enable-library-bytecode", "--ghc-options=-fno-PIC -fwrite-if-self-recomp-flags", "lib:library-bytecode-repl"]

        {-
           The repl, run with -ddump-hi-diffs, prints:

              Considering whether compilation is required for Lib:
           1> cpp option flags changed
              before: includes: ...
                      opts:
           2>         signature: (bd1d31d3fb014a606712d951ece9e6a3) []
              after:  includes: ...
                      opts:
           3>           -U__PIC__-D__PIC__
                      signature: (bd1d31d3fb014a606712d951ece9e6a3) []
           4> [1 of 1] Compiling Lib ( src/Lib.hs, .../build/Lib.gbc )[library-bytecode-repl-0.1-inplace] [Flags changed]
              Ok, one module loaded.

           1. GHC compares the preprocessor options recorded in the interface
              file ("before", written by the build) with its own ("after").
              The same block is printed for the cmm and js preprocessors too,
              with the same difference, and is left out here.

           2. The signature is the hash of the -optP options, the same on
              both sides, so nothing cabal or the package passed is involved.

           3. The only difference is PIC. The build ran with -fno-PIC, so its
              opts are empty; a dynamically linked GHCi has PIC on and
              expects -U__PIC__ -D__PIC__. With -fPIC on the build, which is
              what Cabal passes with bytecode on, the two sides match.

           4. So the interface is rejected as "Flags changed" and Lib is
              recompiled. Were GHC to stop fingerprinting PIC, the repl here
              would reuse Lib.gbc, the assertions below would fail, and the
              -fPIC in the build could be removed.
        -}

        r <- cabalWithStdin "v2-repl" ["--enable-library-bytecode", "--repl-options=-ddump-hi-diffs", "lib:library-bytecode-repl"] ":show modules"
        assertOutputContains "Flags changed" r
        assertOutputContains "Compiling Lib" r

    -- A .gbc file is reused only when it is no older than the interface file
    -- beside it.
    cabalTest' "stale-bytecode" $ recordMode DoNotRecord $ do
        skipUnlessGhcVersion ">= 9.15"
        env <- getTestEnv
        cabal "v2-build" ["--enable-library-bytecode", "lib:library-bytecode-repl"]
        r1 <- cabalWithStdin "v2-repl" ["--enable-library-bytecode", "lib:library-bytecode-repl"] ":show modules"
        assertOutputDoesNotContain "Compiling Lib" r1
        his <- liftIO $ matchGlob (testDistDir env) "**/Lib.*hi"
        assertBool "expected interface files after cabal build" (not (null his))
        liftIO $ do
            now <- getCurrentTime
            mapM_ (`setModificationTime` now) his

        {-
           The second repl, run with -ddump-hi-diffs, prints:

              GHCi, version <GHCVER>: https://www.haskell.org/ghc/  :? for help
              Using language edition: Haskell98
              Considering whether compilation is required for Lib:
              Module flags unchanged
           1> Optimisation flags changed; ignoring
              HPC flags unchanged
              signatures to merge in unchanged
              []
              implementing module unchanged
              Checking interface for module Prelude base-<VERSION>
              Module fingerprint unchanged
           2> [1 of 1] Compiling Lib ( src/Lib.hs, .../build/Lib.gbc )[library-bytecode-repl-0.1-inplace] [Missing bytecode]
              Ok, one module loaded.

           1. The build was -O1 and the repl is -O0, which GHCi ignores
              (Opt_IgnoreOptimChanges) rather than recompiling. This is the
              precedent for GHC ignoring the PIC defines too, which would
              make the -fPIC in the build and the pic-mismatch mode go away.

           2. Every check on the interface file passed, so GHCi got as far
              as looking for Lib.gbc. It found the file but, because the test
              set the interface files' modification time to now, it was older
              than Lib.dyn_hi beside it. GHCi treats an older .gbc as absent,
              "Missing bytecode", and recompiles. That rule is what this mode
              checks: had GHCi loaded the stale Lib.gbc, there would be no
              Compiling line here and the assertions below would fail.
        -}

        r2 <- cabalWithStdin "v2-repl" ["--enable-library-bytecode", "--repl-options=-ddump-hi-diffs", "lib:library-bytecode-repl"] ":show modules"
        assertOutputContains "Missing bytecode" r2
        assertOutputContains "Compiling Lib" r2
