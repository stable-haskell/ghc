-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused actual JarMain parser/callback controls. Compile both this file
-- and native-hs/native-cli/JarMain.hs with the existing native-jar-build
-- strict package/import closure and -main-is NativeCliVerbosityCheck, own
-- object/dump/output dirs. No GHC/frontend/JVM is launched by this checker.
--
-- The old parser's -v0 refusal is an executable regression when built, not
-- an observed failing-first result while compilation remains UNRUN. Default
-- and quiet callback effects/exceptions are tested against the actual
-- exported functions, not a parser imitation or captured-output filter.
module NativeCliVerbosityCheck (main) where

import Control.Exception (IOException, try)
import Control.Monad (forM_, unless)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Main as Cli
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

type Control = (String, Bool)

check :: Control -> IO ()
check (label, ok) = do
  unless ok (ioError (userError ("FAIL: " ++ label)))
  putStrLn ("PASS: " ++ label)

parsed :: [String] -> IO Cli.JarCliOpts
parsed = either (ioError . userError) pure . Cli.parseArgs

-- Normalize ONLY the new field: every older parse field must remain equal.
withoutQuiet :: Cli.JarCliOpts -> Cli.JarCliOpts
withoutQuiet opts = opts {Cli.coQuiet = False}

isRefused :: [String] -> Bool
isRefused args = case Cli.parseArgs args of
  Left _ -> True
  Right _ -> False

parserControls :: IO [Control]
parserControls = do
  defaults <- parsed ["Main.hs"]
  quiet <- parsed ["Main.hs", "-v0"]
  before <- parsed ["-v0", "Main.hs"]
  repeated <- parsed ["-v0", "Main.hs", "-v0"]
  quietTiming <- parsed ["--timings", "-v0", "Main.hs"]
  timing <- parsed ["--timings", "Main.hs"]
  quietPrune <- parsed ["--prune", "Main.hs", "-v0"]
  prune <- parsed ["--prune", "Main.hs"]
  let existing = ["--home", "/owned/install", "--schema", "/owned/schema.json",
                  "--supervisor", "/owned/supervisor", "--sha256sum", "/owned/sha256sum",
                  "-O0", "--timeout", "17", "--cpu", "9", "--max-jstg-bytes", "8192",
                  "-o", "/owned/extensionless", "Main.hs"]
  configured <- parsed existing
  configuredQuiet <- parsed ("-v0" : existing)
  verbose <- parsed ["-v1", "Main.hs"]
  v0ThenV1 <- parsed ["-v0", "Main.hs", "-v1"]
  v1ThenV0 <- parsed ["-v1", "Main.hs", "-v0"]
  debug <- parsed ["-v3", "Main.hs"]
  v0ThenV3 <- parsed ["-v0", "Main.hs", "-v3"]
  v3ThenV0 <- parsed ["-v3", "Main.hs", "-v0"]
  -- B10 admits @-O3@ clamped to @-O2@ (see Note [Unified native-CLI
  -- optimisation levels] in 'Main'), so quiet composes with it instead
  -- of refusing.
  o3quiet <- parsed ["-v0", "-O3", "Main.hs"]
  pure $
    [ ("default-progress-enabled", not (Cli.coQuiet defaults))
    , ("exact-v0-admitted", Cli.coQuiet quiet)
    , ("quiet-before-source", before == quiet)
    , ("quiet-idempotent", repeated == quiet)
    , ("default-fields-unchanged", withoutQuiet quiet == defaults)
    , ("timings-preserved-in-quiet", Cli.coTimings quietTiming && Cli.coQuiet quietTiming
          && withoutQuiet quietTiming == timing)
    , ("prune-preserved-in-quiet", Cli.coPrune quietPrune && Cli.coQuiet quietPrune
          && withoutQuiet quietPrune == prune)
    , ("all-existing-options-preserved", withoutQuiet configuredQuiet == configured)
    , ("default-resource-caps", Cli.coTimeoutSecs quiet == 600 && Cli.coCpuSecs quiet == 60
          && Cli.coMaxJstgBytes quiet == 1048576 && Cli.coOpt quiet == "-O1")
    , ("configured-resource-caps", Cli.coTimeoutSecs configuredQuiet == 17
          && Cli.coCpuSecs configuredQuiet == 9 && Cli.coMaxJstgBytes configuredQuiet == 8192)
    , ("usage-names-exact-option", "[-v0|-v1|-v3]" `isInfixOf` Cli.usage "native-cli")
    , ("explicit-v1-admitted", not (Cli.coQuiet verbose) && Cli.coGhcArgs verbose == ["-v1"])
    , ("v0-then-v1-last-wins", not (Cli.coQuiet v0ThenV1) && Cli.coGhcArgs v0ThenV1 == ["-v1"])
    , ("v1-then-v0-last-wins", Cli.coQuiet v1ThenV0 && Cli.coGhcArgs v1ThenV0 == ["-v1"])
    , ("explicit-v3-admitted", not (Cli.coQuiet debug) && Cli.coGhcArgs debug == ["-v3"])
    , ("v0-then-v3-last-wins", not (Cli.coQuiet v0ThenV3) && Cli.coGhcArgs v0ThenV3 == ["-v3"])
    , ("v3-then-v0-last-wins", Cli.coQuiet v3ThenV0 && Cli.coGhcArgs v3ThenV0 == ["-v3"])
    , ("O3-clamped-to-O2-under-quiet", Cli.coOpt o3quiet == "-O2" && Cli.coQuiet o3quiet)
    ]
    -- Two sources without @-o@ select the stripped multimod no-link
    -- compile-only lane (see 'isCompileOnly' in 'Main'), so the old
    -- @["-v0", "Main.hs", "Other.hs"]@ refusal left this list; @-O3@
    -- left with it when B10 admitted it clamped to @-O2@, and @-O4@
    -- pins the still-refused above-2 boundary (see Note [Unified
    -- native-CLI optimisation levels] in 'Main').
    ++ [("malformed-or-unsupported-" ++ show args, isRefused args) | args <-
        [["-v0"], ["-v3"], ["-v", "Main.hs"], ["-v2", "Main.hs"],
         ["-v00", "Main.hs"], ["-v0=0", "Main.hs"], ["--verbosity=0", "Main.hs"],
         ["-v0", "-o"],
         ["-v0", "--cpu", "0", "Main.hs"], ["-v0", "--timeout", "bad", "Main.hs"],
         ["-v0", "--max-jstg-bytes", "0", "Main.hs"], ["-v0", "-O4", "Main.hs"]]]

callbackControls :: IO [Control]
callbackControls = do
  defaults <- parsed ["Main.hs"]
  quiet <- parsed ["Main.hs", "-v0"]
  quietTiming <- parsed ["Main.hs", "-v0", "--timings"]
  quietPrune <- parsed ["Main.hs", "-v0", "--prune"]
  explicit1 <- parsed ["-v1", "Main.hs"]
  explicit3 <- parsed ["-v3", "Main.hs"]
  calls <- newIORef ([] :: [String])
  let sink message = modifyIORef' calls (++ [message])
      messages = ["Compiling Main.hs", "Linking extensionless"]
      emit opts = mapM_ (Cli.withVerbosity opts sink) messages
  emit defaults
  defaultCalls <- readIORef calls
  emit quiet
  emit quietTiming
  emit quietPrune
  quietCalls <- readIORef calls
  defaultFailure <- try (Cli.withVerbosity defaults
    (\_ -> ioError (userError "announcer failure")) "Compiling Main.hs") :: IO (Either IOException ())
  quietFailure <- try (Cli.withVerbosity quiet
    (\_ -> ioError (userError "announcer failure")) "Compiling Main.hs") :: IO (Either IOException ())
  -- Compile-only lane: silent like @ghc -c@ by default, announcing
  -- only under explicit @-v1@/@-v3@ (the testsuite merges compiler
  -- stdout into @comp.stderr@, so routine lines would pollute
  -- should_compile goldens).
  let runCompileOnly opts = do
        ref <- newIORef ([] :: [String])
        mapM_ (Cli.compileOnlyAnnouncer opts (\message -> modifyIORef' ref (++ [message])))
          ["Compiling Main.hs"]
        readIORef ref
  defaultCompileOnly <- runCompileOnly defaults
  quietCompileOnly <- runCompileOnly quiet
  v1CompileOnly <- runCompileOnly explicit1
  v3CompileOnly <- runCompileOnly explicit3
  pure
    [ ("default-forwards-exact-messages-in-order", defaultCalls == messages)
    , ("quiet-timing-prune-do-not-call-announcer", quietCalls == messages)
    , ("default-announcer-exception-propagates", case defaultFailure of Left _ -> True; Right _ -> False)
    , ("quiet-announcer-is-not-evaluated", case quietFailure of Right () -> True; Left _ -> False)
    , ("compile-only-default-silent-like-ghc-c", null defaultCompileOnly)
    , ("compile-only-quiet-silent", null quietCompileOnly)
    , ("compile-only-v1-announces", v1CompileOnly == ["Compiling Main.hs"])
    , ("compile-only-v3-announces", v3CompileOnly == ["Compiling Main.hs"])
    ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  controls <- (++) <$> parserControls <*> callbackControls
  forM_ controls check
  putStrLn ("native CLI verbosity: " ++ show (length controls) ++ " controls passed")
