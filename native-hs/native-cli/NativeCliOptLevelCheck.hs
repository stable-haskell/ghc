-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Actual native CLI parser, library usage and frontend argv controls.
-- Compile with JarMain.hs, the existing native-jar-build import/package
-- closure and -main-is NativeCliOptLevelCheck in separate owned output dirs.
-- This checker launches no compiler/frontend/JVM. Compilation/execution is
-- UNRUN until leased; the old parser's O2 refusal remains historical evidence.
module NativeCliOptLevelCheck (main) where

import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import InstalledResources (installLayout)
import Jstg.Json (JVal (..))
import qualified Main as Cli
import Pipeline (PipelineRequest (..))
import ProcAdapter (SupervisedRequest (..))
import SourceToJar (FrontendCheck (..), JarRequest (..), checkUsage, frontendBaseArgs,
  frontendCompileArgs, frontendImportDir, pipelineRequest)
import SupervisedCapture (CaptureCaps (..))
import System.FilePath ((</>), takeDirectory)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

type Control = (String, Bool)

source :: String
source = "/owned/source/NonNativeSwitch.hs"

levels :: [String]
levels = ["-O0", "-O1", "-O2"]

parsed :: [String] -> IO Cli.JarCliOpts
parsed = either (ioError . userError) pure . Cli.parseArgs

refused :: [String] -> Bool
refused args = case Cli.parseArgs args of
  Left _ -> True
  Right _ -> False

request :: Cli.JarCliOpts -> JarRequest
request opts = JarRequest
  { jrHome = Just "/owned/install"
  , jrDigestProvider = Nothing
  , jrSchema = JStr "bound-schema-placeholder"
  , jrMaxJstgBytes = Cli.coMaxJstgBytes opts
  , jrSupervisor = "/bound/supervisor"
  , jrTimeoutSecs = Cli.coTimeoutSecs opts
  , jrCpuSecs = Cli.coCpuSecs opts
  , jrCaps = Cli.jarCaps
  , jrSource = Cli.coSource opts
  , jrSourceDisplay = Cli.coSource opts
  , jrDriverCwd = takeDirectory (Cli.coSource opts)
  , jrOutput = "/owned/output/program.jar"
  , jrOpt = Cli.coOpt opts
  , jrFrontendChecks = Cli.coFrontendChecks opts
  , jrPrune = Cli.coPrune opts
  , jrSaveMainJstg = Cli.coSaveMainJstg opts
  , jrCompileOnly = Cli.coCompileOnly opts
  , jrExtraSources = []
  , jrFrontendArgs = Cli.coGhcArgs opts
  , jrOutputDir = Cli.coOutputDir opts
  , jrHidir = Cli.coHidir opts
  , jrOdir = Cli.coOdir opts
  , jrHiedir = Cli.coHiedir opts
  , jrOutputExplicit = False
  }

pipeline :: JarRequest -> PipelineRequest
pipeline req = pipelineRequest req (installLayout "/owned/install")
  "/owned/jstg" "/owned/ghc" "/owned/jstg/Main.jstg.json"

arguments :: JarRequest -> [String]
arguments = srToolArgs . plFrontend . pipeline

-- | Total last-element equality: the empty list compares False instead
-- of raising @Prelude.last: empty list@, so a degenerate frontend argv
-- fails the control instead of crashing the checker (fail closed).
-- Both call sites below pass non-empty argv by construction (the
-- builders always append the source target), so this agrees with the
-- old @last@ comparison on every reachable input.
endsWith :: [String] -> String -> Bool
endsWith xs want = case reverse xs of
  (y : _) -> y == want
  [] -> False

expectedArgs :: String -> [String] -> [String]
expectedArgs level flags = ["--jstg-out", "/owned/jstg", level] ++ flags
  ++ ["-no-link", "-no-user-package-db", "-package-env", "-", "-outputdir", "/owned/ghc", "-i/owned/source", source]

parserControls :: IO [Control]
parserControls = do
  defaults <- parsed [source]
  optimized <- parsed ["-O2", source]
  after <- parsed [source, "-O2"]
  repeated <- parsed ["-O2", source, "-O2"]
  let oldFlags = ["--home", "/owned/install", "--schema", "/bound/schema",
        "--supervisor", "/bound/supervisor", "--sha256sum", "/bound/sha256sum",
        "--timeout", "17", "--cpu", "9", "--max-jstg-bytes", "8192",
        "--prune", "--timings", "-v0", "-dcore-lint", "-dstg-lint", "-dcmm-lint",
        "-o", "/owned/output/result", source]
  old <- parsed oldFlags
  configured <- parsed ("-O2" : oldFlags)
  singles <- mapM (\level -> do
    opts <- parsed [level, source]
    pure ("exact-level-" ++ level, Cli.coOpt opts == level)) levels
  pairs <- mapM (\(first, final) -> do
    opts <- parsed [first, source, final]
    pure ("last-wins-" ++ first ++ "-" ++ final, Cli.coOpt opts == final))
    [(first, final) | first <- levels, final <- levels]
  bareO <- parsed ["-O", source]
  bareOLast <- parsed ["-O2", source, "-O"]
  bareOFirst <- parsed ["-O", source, "-O2"]
  -- B10 admits @-O3@ clamped to @-O2@ (GHC parity); it rides the same
  -- last-wins precedence as the exact levels (see Note [Unified
  -- native-CLI optimisation levels] in 'Main').
  clampO3 <- parsed ["-O3", source]
  clampO3Last <- parsed ["-O2", source, "-O3"]
  clampO3First <- parsed ["-O3", source, "-O0"]
  pure $
    [ ("native-default-stays-O1", Cli.coOpt defaults == "-O1")
    , ("O2-before-or-after-source", optimized == after)
    , ("O2-repeat-idempotent", optimized == repeated)
    , ("O2-preserves-every-other-option", configured {Cli.coOpt = "-O1"} == old)
    , ("O2-quiet-lint-prune-timing-combination", Cli.coQuiet configured && Cli.coPrune configured
        && Cli.coTimings configured && Cli.coFrontendChecks configured == [CoreLint, StgLint, CmmLint])
    , ("resource-defaults-unchanged", Cli.coTimeoutSecs optimized == 600
        && Cli.coCpuSecs optimized == 60 && Cli.coMaxJstgBytes optimized == 1048576)
    , ("usage-names-opt-family", "[-O|-O0|-O1|-O2]" `isInfixOf` Cli.usage "native-cli")
    , ("bare-O-is-O1-alias", Cli.coOpt bareO == "-O1")
    , ("bare-O-last-wins", Cli.coOpt bareOLast == "-O1")
    , ("bare-O-first-loses", Cli.coOpt bareOFirst == "-O2")
    , ("O3-clamped-to-O2", Cli.coOpt clampO3 == "-O2")
    , ("O3-last-wins", Cli.coOpt clampO3Last == "-O2")
    , ("O3-first-loses", Cli.coOpt clampO3First == "-O0")
    ] ++ singles ++ pairs ++
    -- Two sources without @-o@ select the stripped multimod no-link
    -- compile-only lane (see 'isCompileOnly' in 'Main'), so the old
    -- @["-O2", source, "Other.hs"]@ refusal left this list; the RTS
    -- lane pins the still-refused unknown positional instead (see
    -- 'rtsControls'). @-O3@ left this refusal list when B10 admitted
    -- it clamped to @-O2@; @-O4@\/@-Odph@ pin the still-refused
    -- above-2 boundary (see Note [Unified native-CLI optimisation
    -- levels] in 'Main').
    [("unsupported-" ++ show args, refused args) | args <-
      [["-O2"], ["-O4", source], ["-Odph", source], ["-O02", source],
       ["-O20", source],
       ["-O2=1", source], ["--opt-level=2", source],
       ["-O2", "-o"], ["-O2", "--cpu", "0", source], ["-O2", "--timeout", "bad", source],
       ["-O2", "--max-jstg-bytes", "0", source], ["-O2", "--ghc-arg", "-O3", source],
       ["-O2", "--jstg-only", source], ["-O2", "-dcmm-lint=1", source]]]

-- | RTS-bracket forwarding controls (see Note [RTS bracket forwarding]
-- in 'Main'): the upstream heap-cap word bracket rides verbatim in CLI
-- order onto 'coGhcArgs', exactly like the already-working
-- @-with-rtsopts@ lane; only NUL\/CR\/LF smuggling refuses. Shapes
-- mirror the receiving-end classifier: balanced, trailing-to-EOF,
-- empty, stray closer, and repeats.
rtsControls :: IO [Control]
rtsControls = do
  balanced <- parsed ["--make", "-o", "prog", source, "+RTS", "-M8M", "-RTS"]
  trailing <- parsed ["--make", "-o", "prog", source, "+RTS", "-M8M"]
  empty <- parsed ["--make", "-o", "prog", source, "+RTS", "-RTS"]
  stray <- parsed ["--make", "-o", "prog", source, "-RTS"]
  repeated <- parsed ["--make", "-o", "prog", source, "+RTS", "-M8M", "-RTS", "+RTS", "-A32M", "-RTS"]
  nested <- parsed ["--make", "-o", "prog", source, "+RTS", "+RTS", "-M8M", "-RTS"]
  spaced <- parsed [source, "+RTS", "-M8M", "-RTS", "--make", "-o", "prog"]
  withRtsopts <- parsed ["--make", "-o", "prog", source, "-with-rtsopts", "-M8M"]
  pure $
    [ ("rts-balanced-bracket-rides-verbatim", Cli.coGhcArgs balanced == ["+RTS", "-M8M", "-RTS"])
    , ("rts-unclosed-bracket-rides-to-eof", Cli.coGhcArgs trailing == ["+RTS", "-M8M"])
    , ("rts-empty-bracket-rides", Cli.coGhcArgs empty == ["+RTS", "-RTS"])
    , ("rts-stray-closer-rides", Cli.coGhcArgs stray == ["-RTS"])
    , ("rts-repeated-brackets-ride-in-order",
        Cli.coGhcArgs repeated == ["+RTS", "-M8M", "-RTS", "+RTS", "-A32M", "-RTS"])
    , ("rts-nested-opener-stays-inside-region",
        Cli.coGhcArgs nested == ["+RTS", "+RTS", "-M8M", "-RTS"])
    , ("rts-bracket-position-independent", spaced == balanced)
    , ("rts-with-rtsopts-parity", Cli.coGhcArgs withRtsopts == ["-with-rtsopts", "-M8M"])
    , ("rts-usage-names-bracket", "+RTS ... -RTS" `isInfixOf` Cli.usage "native-cli")
    ] ++
    [("rts-smuggling-refused-" ++ show n, refused args) | (n, args) <-
      [(1 :: Int, ["--make", "-o", "prog", source, "+RTS", "-M8M\0", "-RTS"])
      ,(2, ["--make", "-o", "prog", source, "+RTS", "-M8M\r", "-RTS"])
      ,(3, ["--make", "-o", "prog", source, "+RTS", "-M8M\n", "-RTS"])
      ,(4, ["--make", "-o", "prog", source, "+RTS", "-M8M", "-A32M\0"])
      ]] ++
    [("rts-unrelated-positional-still-refused", refused [source, "foo.bar"])
    ,("rts-unknown-flag-still-refused", refused ["--make", "-o", "prog", source, "-M8M"])
    ]

argvControls :: IO [Control]
argvControls = do
  perLevel <- mapM (\level -> do
    req <- request <$> parsed [level, source]
    pure [("usage-accepts-" ++ level, checkUsage req == Right ())
         ,("actual-frontend-argv-" ++ level, arguments req == expectedArgs level [])]) levels
  defaults <- request <$> parsed [source]
  configured <- request <$> parsed ["-O2", "--prune", "-v0", "--timings", "-dstg-lint",
    "--timeout", "17", "--cpu", "9", "--max-jstg-bytes", "8192", "-dcore-lint", "-dstg-lint", source]
  let actual = pipeline configured
      child = plFrontend actual
      -- Production shape: absolute canonical source for staging, but the
      -- caller spelling for the compile target (cgrun016: the adapter
      -- passes a relative @cgrun016.hs@ and GHC must record exactly that).
      bareDisplay = defaults {jrSourceDisplay = "Main.hs"}
      subDisplay = defaults {jrSourceDisplay = "sub" </> "Main.hs"}
  pure $ concat perLevel ++
    [ ("old-default-frontend-argv-exact", arguments defaults == expectedArgs "-O1" [])
    , ("frontend-importdir-bare-maps-dot", frontendImportDir "Main.hs" == ".")
    , ("frontend-importdir-subdir-kept", frontendImportDir ("sub" </> "Main.hs") == "sub")
    , ("frontend-importdir-absolute-kept",
        frontendImportDir "/owned/source/Main.hs" == "/owned/source")
    , ("caller-spelling-display-passes-usage", checkUsage bareDisplay == Right ())
    , ("compile-target-keeps-bare-spelling",
        drop (length (arguments bareDisplay) - 2) (arguments bareDisplay) == ["-i.", "Main.hs"])
    , ("compile-target-keeps-subdir-spelling",
        drop (length (arguments subDisplay) - 2) (arguments subDisplay) == ["-isub", "sub" </> "Main.hs"])
    , ("compile-target-hides-canonical-absolute",
        source `notElem` arguments bareDisplay
          && source `notElem` arguments subDisplay)
    , ("discovery-target-stays-canonical-absolute",
        frontendBaseArgs bareDisplay "/owned/ghc" `endsWith` source
          && frontendCompileArgs bareDisplay "/owned/ghc" `endsWith` "Main.hs")
    , ("O2-before-ordered-repeated-checks", arguments configured == expectedArgs "-O2"
        ["-dstg-lint", "-dcore-lint", "-dstg-lint"])
    , ("auto-prune-share-frontend-argv", arguments configured == arguments (configured {jrPrune = False}))
    , ("tool-supervisor-bindings-unchanged", srTool child == "/owned/install/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend"
        && srSupervisor child == "/bound/supervisor")
    , ("cpu-wall-adapter-bounds-unchanged", srTimeoutSecs child == 17 && srCpuSecs child == 9 && srAdapterSecs child == 17)
    , ("stream-caps-unchanged", plCaps actual == CaptureCaps 1048576 1048576 1048576 1048576)
    , ("schema-input-cap-unchanged", plSchema actual == jrSchema configured && plMaxJstgBytes actual == 8192)
    , ("entry-publication-paths-unchanged", plJstgOut actual == "/owned/jstg/Main.jstg.json" && plPublish actual == plJstgOut actual)
    , ("legacy-direct-prune-refusal-kept", case checkUsage configured of
        Left why -> "prune not yet migrated" `isInfixOf` why
        Right () -> False)
    , ("relative-source-still-refused", case checkUsage (defaults {jrSource = "NonNativeSwitch.hs"}) of
        Left _ -> True
        Right () -> False)
    , ("relative-output-still-refused", case checkUsage (defaults {jrOutput = "program.jar"}) of
        Left _ -> True
        Right () -> False)
    ] ++ [("library-unknown-opt-" ++ show level, case checkUsage (defaults {jrOpt = level}) of
            Left _ -> True
            Right () -> False)
         | level <- ["O2", "-O", "-O3", "-O02", "-O2 ", "-O2\n", "", "--ghc-arg"]]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  controls <- concat <$> sequence [parserControls, argvControls, rtsControls]
  forM_ controls $ \(label, ok) -> do
    unless ok (ioError (userError ("FAIL: " ++ label)))
    putStrLn ("PASS: " ++ label)
  putStrLn ("native CLI opt levels: " ++ show (length controls) ++ " controls passed")
