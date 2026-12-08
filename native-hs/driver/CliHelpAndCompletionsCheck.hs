-- SPDX-License-Identifier: Apache-2.0
-- | Comprehensive pure-Haskell verification for
-- 'CliHelpAndCompletions': structured default help (both drivers,
-- color on\/off), topic drill-down, Levenshtein hints, completion
-- scripts (plus @bash -n@\/@zsh -n@\/@fish -n@ when the shells
-- exist), dynamic completion callbacks, and existing
-- 'PureCompilerMain'\/'UnifiedMstgDriverMain' flag parity.
--
-- Build (from the worktree root):
--
-- @
-- ghc --make -O1 -Wall -Werror -threaded -hide-all-packages \
--   -package base -package process -package directory \
--   -inative-hs/driver \
--   native-hs/driver/CliHelpAndCompletionsCheck.hs \
--   -o bin/cli-help-and-completions-check
-- @
--
-- Run: @bin/cli-help-and-completions-check@ (no arguments, no
-- network, no repository state; stdin is ignored).
module Main (main) where

import CliHelpAndCompletions
import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, nub, unsnoc)
import System.Directory (findExecutable, getTemporaryDirectory, removeFile)
import System.Environment (getArgs, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

-- | Mutable tally: @(passed, failed, skipped)@.
type Tally = IORef (Int, Int, Int)

-- | Record one assertion, naming failures on stderr as they happen.
check :: Tally -> String -> Bool -> IO ()
check ref name cond = do
  modifyIORef' ref inc
  if cond then return () else hPutStrLn stderr ("FAIL: " ++ name)
  where
    inc (p, f, s)
      | cond = (p + 1, f, s)
      | otherwise = (p, f + 1, s)

-- | Record one skipped probe (missing optional tool).
skip :: Tally -> IO ()
skip ref = modifyIORef' ref (\(p, f, s) -> (p, f, s + 1))

-- | Total trailing-newline check (INV-QUAL-004: no partial 'last').
endsWithNewline :: String -> Bool
endsWithNewline text = case unsnoc text of
  Just (_, c) -> c == '\n'
  Nothing -> False

-- ------------------------------------------------------------ groups

-- | Levenshtein distances, symmetry and review examples.
levenshteinLeg :: Tally -> IO ()
levenshteinLeg ref = do
  check ref "lev:empty" (levenshtein "" "" == 0)
  check ref "lev:insert" (levenshtein "" "abc" == 3)
  check ref "lev:delete" (levenshtein "abc" "" == 3)
  check ref "lev:same" (levenshtein "daemon" "daemon" == 0)
  check ref "lev:classic" (levenshtein "kitten" "sitting" == 3)
  check ref "lev:deamon" (levenshtein "--deamon" "--daemon" == 2)
  check ref "lev:opt" (levenshtein "-O3" "-O2" == 1)
  check ref "lev:ext" (levenshtein "-XOverloadedString" "-XOverloadedStrings" == 1)
  check ref "lev:symmetric"
    (levenshtein "--deamon" "--daemon" == levenshtein "--daemon" "--deamon")

-- | Default help for both drivers, color off and on.
defaultHelpLeg :: Tally -> IO ()
defaultHelpLeg ref = do
  mapM_ perKind [DriverJvm, DriverUnified]
  where
    perKind kind = do
      let tag = "help:default:" ++ show kind
          text = renderDefaultHelp kind "prog" False
      check ref (tag ++ ":usage") ("usage:" `isInfixOf` text)
      check ref (tag ++ ":quickstart") ("Quick-Start Examples" `isInfixOf` text)
      check ref (tag ++ ":modes") ("Modes & Pipeline Phases" `isInfixOf` text)
      check ref (tag ++ ":opt") ("Optimization" `isInfixOf` text)
      check ref (tag ++ ":ext") ("Language Extensions -X" `isInfixOf` text)
      check ref (tag ++ ":warn") ("Warnings -W" `isInfixOf` text)
      check ref (tag ++ ":target") ("Target / Host-VM & FFI" `isInfixOf` text)
      check ref (tag ++ ":packages") ("Packages & Paths" `isInfixOf` text)
      check ref (tag ++ ":daemon") ("Daemon & CAS" `isInfixOf` text)
      check ref (tag ++ ":dumps") ("IR Dumps & Diagnostics" `isInfixOf` text)
      check ref (tag ++ ":completion") ("Shell Completion" `isInfixOf` text)
      check ref (tag ++ ":footer") ("--help=all" `isInfixOf` text)
      check ref (tag ++ ":negation") ("-fno-" `isInfixOf` text)
      check ref (tag ++ ":clean") (not ('\ESC' `elem` text))
      check ref (tag ++ ":newline") (endsWithNewline text)
      let colored = renderDefaultHelp kind "prog" True
      check ref (tag ++ ":color") ('\ESC' `elem` colored)

-- | Each driver documents its own surface.
driverSurfaceLeg :: Tally -> IO ()
driverSurfaceLeg ref = do
  let jvm = renderDefaultHelp DriverJvm "jvm-unknown-java25-ghc" False
      uni = renderDefaultHelp DriverUnified "clr-unknown-net10-ghc" False
  check ref "surface:jvm-target" ("-fjvm-target" `isInfixOf` jvm)
  check ref "surface:jvm-cabal" ("--cabal-jvm-sources" `isInfixOf` jvm)
  check ref "surface:jvm-cpp" ("-cpp" `isInfixOf` jvm)
  check ref "surface:jvm-evalcas" ("--eval-cas" `isInfixOf` jvm)
  check ref "surface:uni-info" ("--info" `isInfixOf` uni)
  check ref "surface:uni-libdir" ("--print-libdir" `isInfixOf` uni)
  check ref "surface:uni-settings" ("--ghc-settings" `isInfixOf` uni)
  check ref "surface:uni-ffi" ("-fallow-java-ffi" `isInfixOf` uni)
  check ref "surface:uni-nof-fallback"
    (not ("-fjvm-target" `isInfixOf` uni))
  check ref "surface:jvm-no-info" (not ("--print-libdir" `isInfixOf` jvm))

-- | Topic drill-down rendering.
topicsLeg :: Tally -> IO ()
topicsLeg ref = do
  check ref "topic:separate-empty" (separateHelpTopic [] == Nothing)
  check ref "topic:separate-source" (separateHelpTopic ["Main.hs"] == Nothing)
  check ref "topic:separate-warnings"
    (separateHelpTopic ["warnings"] == Just "warnings")
  check ref "topic:separate-flag" (separateHelpTopic ["-ddump"] == Just "-ddump")
  check ref "topic:separate-all" (separateHelpTopic ["all"] == Just "all")
  check ref "topic:separate-ext"
    (separateHelpTopic ["OverloadedStrings"] == Just "OverloadedStrings")
  check ref "topic:help-names"
    (all (`elem` helpTopicNames) ["warnings", "extensions", "jvm", "daemon", "all"])
  mapM_ perKind [DriverJvm, DriverUnified]
  where
    perKind kind = do
      let tag = "help:topic:" ++ show kind
          on topic = renderTopicHelp kind "prog" False topic
      check ref (tag ++ ":warnings-x") ("Warnings -W" `isInfixOf` on "warnings")
      check ref (tag ++ ":extensions-x")
        ("OverloadedStrings" `isInfixOf` on "extensions")
      check ref (tag ++ ":jvm-x")
        (("Target / Host-VM & FFI") `isInfixOf` on "jvm")
      check ref (tag ++ ":daemon-x") ("--daemon" `isInfixOf` on "daemon")
      check ref (tag ++ ":ddump-x") ("-ddump-mstg" `isInfixOf` on "-ddump")
      check ref (tag ++ ":ext-query")
        ("-XOverloadedStrings" `isInfixOf` on "OverloadedStrings")
      check ref (tag ++ ":warn-query") ("-Wunused" `isInfixOf` on "unused")
      check ref (tag ++ ":case-insensitive")
        (("Warnings -W") `isInfixOf` on "WARNINGS")
      check ref (tag ++ ":all-x")
        (("-XOverloadedStrings | -XNoOverloadedStrings") `isInfixOf` on "all")
      check ref (tag ++ ":all-w")
        (("-Wunused-imports | -Wno-unused-imports") `isInfixOf` on "all")
      check ref (tag ++ ":all-usage") ("usage:" `isInfixOf` on "all")
      let unknown = on "xyzzy-no-such-topic"
      check ref (tag ++ ":unknown-names")
        ("unknown help topic 'xyzzy-no-such-topic'" `isInfixOf` unknown)
      check ref (tag ++ ":unknown-hint") ("did you mean" `isInfixOf` unknown)
      check ref (tag ++ ":unknown-usage") ("usage:" `isInfixOf` unknown)
      check ref (tag ++ ":unknown-clean") (not ('\ESC' `elem` unknown))

-- | Typo suggestions on unknown flags.
suggestLeg :: Tally -> IO ()
suggestLeg ref = do
  mapM_ perKind [DriverJvm, DriverUnified]
  check ref "suggest:jvm-x-note"
    ("LANGUAGE" `isInfixOf` suggestUnknownFlag DriverJvm "-XOverloadedString")
  check ref "suggest:jvm-x-hint"
    ("-XOverloadedStrings" `isInfixOf` suggestUnknownFlag DriverJvm "-XOverloadedString")
  check ref "suggest:uni-infox"
    ("--info" `isInfixOf` suggestUnknownFlag DriverUnified "--infox")
  where
    perKind kind = do
      let tag = "suggest:" ++ show kind
          s = suggestUnknownFlag kind
      check ref (tag ++ ":deamon") ("--daemon" `isInfixOf` s "--deamon")
      check ref (tag ++ ":opt3") ("-O2" `isInfixOf` s "-O3")
      check ref (tag ++ ":bogus") (s "--bogus" == "")
      check ref (tag ++ ":short") (s "-Z" == "")
      check ref (tag ++ ":exact") (s "--daemon" == "")
      check ref (tag ++ ":format") ("did you mean" `isInfixOf` s "--deamon")

-- | Dynamic completion callbacks.
completionLeg :: Tally -> IO ()
completionLeg ref = do
  check ref "complete:ext-path"
    ("Main.jar" `elem` completeWord DriverJvm "Main.j")
  check ref "complete:ext-path-java"
    ("Main.java" `elem` completeWord DriverJvm "Main.j")
  check ref "complete:ext-path-dotless" (completeWord DriverJvm "Main" == [])
  check ref "complete:ext-path-all"
    (length (completeWord DriverJvm "Main.") == length knownInputExtensions)
  mapM_ perKind [DriverJvm, DriverUnified]
  where
    perKind kind = do
      let tag = "complete:" ++ show kind
          w = completeWord kind
          c = completeContext kind
      check ref (tag ++ ":x") ("-XOverloadedStrings" `elem` w "-XOver")
      check ref (tag ++ ":xno") ("-XNoStrict" `elem` w "-XNoStrict")
      check ref (tag ++ ":w") ("-Wunused-imports" `elem` w "-Wunused-")
      check ref (tag ++ ":wno") ("-Wno-unused-imports" `elem` w "-Wunused-")
      check ref (tag ++ ":ddump") ("-ddump-mstg" `elem` w "-ddump")
      check ref (tag ++ ":opt") (w "-O" == ["-O0", "-O1", "-O2"])
      check ref (tag ++ ":long") ("--daemon-status" `elem` w "--daemon")
      check ref (tag ++ ":long-shell") ("--completions" `elem` w "--comp")
      check ref (tag ++ ":dash") ("-E" `elem` w "-")
      check ref (tag ++ ":ctx-x") ("hs" `elem` c ["-x"] "")
      check ref (tag ++ ":ctx-x-filter") (c ["-x"] "hs" == ["hs"])
      check ref (tag ++ ":ctx-shell") (c ["--completions"] "b" == ["bash"])
      check ref (tag ++ ":ctx-path") (c ["-o"] "" == [])
      check ref (tag ++ ":ctx-flag") ("-O2" `elem` c ["-E"] "-O")
      check ref (tag ++ ":ctx-empty") (c [] "--dae" == w "--dae")
      check ref (tag ++ ":dedup") (nub (w "--") == w "--")

-- | Completion argument classification and escapes.
classifyLeg :: Tally -> IO ()
classifyLeg ref = do
  check ref "classify:shell"
    (classifyCompletion ["--completions", "bash"] == Just (CompletionsFor "bash", 2))
  check ref "classify:shell-eq"
    (classifyCompletion ["--completions=zsh"] == Just (CompletionsFor "zsh", 1))
  check ref "classify:bare-shell"
    (classifyCompletion ["--completions"] == Just (CompletionsFor "", 1))
  check ref "classify:bash"
    (classifyCompletion ["--bash-completion-script"] == Just (BashScript, 1))
  check ref "classify:zsh"
    (classifyCompletion ["--zsh-completion-script"] == Just (ZshScript, 1))
  check ref "classify:fish"
    (classifyCompletion ["--fish-completion-script"] == Just (FishScript, 1))
  check ref "classify:word"
    (classifyCompletion ["--complete-word", "-O"] == Just (CompleteWord "-O", 2))
  check ref "classify:word-empty"
    (classifyCompletion ["--complete-word"] == Just (CompleteWord "", 1))
  check ref "classify:ctx"
    (classifyCompletion ["--complete-context", "-x", "--", ""]
      == Just (CompleteContext ["-x"] "", 4))
  check ref "classify:ctx-no-prefix"
    (classifyCompletion ["--complete-context", "-x"]
      == Just (CompleteContext ["-x"] "", 2))
  check ref "classify:miss" (classifyCompletion ["-E", "Main.hs"] == Nothing)
  check ref "classify:empty" (classifyCompletion [] == Nothing)
  mapM_ roundTrip
    [ CompletionsFor "fish", BashScript, ZshScript, FishScript
    , CompleteWord "-XOver", CompleteContext ["-x", "--daemon"] "--d"
    ]
  check ref "escape:miss" (parseCompletionEscape "oops" == Nothing)
  check ref "escape:help" (parseHelpEscape "__help__" == Just Nothing)
  check ref "escape:help-topic"
    (parseHelpEscape "__help:warnings" == Just (Just "warnings"))
  check ref "escape:help-miss" (parseHelpEscape "oops" == Nothing)
  check ref "escape:help-make" (helpEscape Nothing == "__help__")
  check ref "escape:help-make-topic" (helpEscape (Just "jvm") == "__help:jvm")
  check ref "completion:error-shell"
    (completionError (CompletionsFor "bash") == Nothing)
  check ref "completion:error-tcsh"
    (completionError (CompletionsFor "tcsh")
      == Just "unknown shell 'tcsh' (want bash|zsh|fish)")
  check ref "completion:error-word" (completionError (CompleteWord "x") == Nothing)
  where
    roundTrip req = check ref ("escape:roundtrip:" ++ show req)
      (parseCompletionEscape (completionEscape req) == Just req)

-- | Script rendering.
scriptsLeg :: Tally -> IO ()
scriptsLeg ref = do
  let prog = "jvm-unknown-java25-ghc"
      bash = bashCompletionScript prog
      zsh = zshCompletionScript prog
      fish = fishCompletionScript prog
  check ref "script:bash-complete" ("complete -o default -F" `isInfixOf` bash)
  check ref "script:bash-callback" ("--complete-context" `isInfixOf` bash)
  check ref "script:bash-prog" (prog `isInfixOf` bash)
  check ref "script:zsh-compdef" ("#compdef" `isInfixOf` zsh)
  check ref "script:zsh-callback" ("--complete-context" `isInfixOf` zsh)
  check ref "script:zsh-compadd" ("compadd" `isInfixOf` zsh)
  check ref "script:fish-complete" (("complete -f -c " ++ prog) `isInfixOf` fish)
  check ref "script:fish-callback" ("--complete-context" `isInfixOf` fish)
  check ref "script:render-bash"
    (renderCompletion DriverJvm prog (CompletionsFor "bash") == bash)
  check ref "script:render-zsh"
    (renderCompletion DriverJvm prog (CompletionsFor "zsh") == zsh)
  check ref "script:render-fish"
    (renderCompletion DriverJvm prog (CompletionsFor "fish") == fish)
  check ref "script:render-alias"
    (renderCompletion DriverJvm prog BashScript == bash)
  check ref "script:render-unknown"
    ("unknown shell" `isInfixOf` renderCompletion DriverJvm prog (CompletionsFor "tcsh"))
  check ref "script:render-word"
    (renderCompletion DriverJvm prog (CompleteWord "-O") == "-O0\n-O1\n-O2\n")
  check ref "script:render-ctx"
    (renderCompletion DriverJvm prog (CompleteContext ["-x"] "")
      == unlines ["hs", "lhs", "c", "jstg", "mstg", "bmstg", "j", "class", "jar", "java", "cabal", "none"])
  check ref "script:render-ctx-uni"
    (renderCompletion DriverUnified prog (CompleteContext ["-x"] "")
      == unlines ["hs", "lhs", "c", "jstg", "mstg", "bmstg", "class", "jar", "java"])

-- | Existing parser flag parity: every flag the drivers accept is in
-- the shared vocabulary, and known-bogus flags stay out (so their
-- rejections keep failing closed).
parityLeg :: Tally -> IO ()
parityLeg ref = do
  let jvm = allKnownSpellings DriverJvm
      uni = allKnownSpellings DriverUnified
  mapM_ (\flag -> check ref ("parity:jvm:" ++ flag) (flag `elem` jvm)) jvmFlags
  mapM_ (\flag -> check ref ("parity:uni:" ++ flag) (flag `elem` uni)) uniFlags
  check ref "parity:bogus-jvm" ("--bogus" `notElem` jvm)
  check ref "parity:bogus-uni" ("--bogus" `notElem` uni)
  check ref "parity:infox-uni" ("--infox" `notElem` uni)
  where
    jvmFlags =
      [ "-E", "-c", "--prune", "-O0", "-O1", "-O2"
      , "--frontend-cotune", "--no-frontend-cotune", "--repo-root", "-o"
      , "--jstg-out", "-ddump-jstg", "--mstg-out", "--bmstg-out", "--opt-mstg"
      , "-ddump-mstg-raw", "-ddump-mstg-core", "-ddump-mstg"
      , "-dmstg-lint", "-fno-mstg-lint", "-cpp", "--make-lib-jar", "-shared"
      , "-D", "-U", "-optP", "-odir", "-i", "-I", "-x"
      , "-fjvm-target", "-fjvm-cp", "-fjvm-launcher", "-fno-jvm-launcher"
      , "-optjvm", "--cabal-jvm-sources", "--cabal-file"
      , "--print-cabal-jvm-sources", "--cabal-flag", "-f", "--flags"
      , "--daemon", "--no-daemon", "--daemon-serve", "--daemon-status"
      , "--daemon-stop", "--socket", "--daemon-cores", "--idle-timeout-ms"
      , "--eval-cas", "--pure-jvm-backend", "--help", "--version"
      ]
    uniFlags =
      [ "-E", "-c", "-C", "-S", "-prof", "-ddump-mstg-core", "-ddump-mstg"
      , "-ddump-jstg", "-dmstg-lint", "-fno-mstg-lint", "--opt-mstg"
      , "--mstg-out", "--jstg-out", "--ghc-settings", "--socket", "-o", "-x"
      , "--info", "--print-libdir", "--daemon", "-fdaemon", "--daemon-serve"
      , "--daemon-status", "--daemon-stop", "--stop-daemon", "--no-daemon"
      , "-fallow-java-ffi", "-fno-allow-java-ffi"
      , "-fallow-clr-ffi", "-fno-allow-clr-ffi"
      , "-fallow-js-ffi", "-fno-allow-js-ffi"
      , "--entry", "--help", "-h", "--version"
      ]

-- | @NO_COLOR@ handling and shell syntax probes.
envLeg :: Tally -> IO ()
envLeg ref = do
  oldNoColor <- lookupEnv "NO_COLOR"
  setEnv "NO_COLOR" "1"
  noColor <- resolveUseColor
  check ref "env:no-color-disables" (not noColor)
  case oldNoColor of
    Just value -> setEnv "NO_COLOR" value
    Nothing -> unsetEnv "NO_COLOR"
  check ref "env:help-mentions-topics"
    ("--help <category|pattern|flag>" `isInfixOf` renderDefaultHelp DriverJvm "p" False)
  probeShell ref "bash" ["-n"]
  probeShell ref "zsh" ["-n"]
  probeShell ref "fish" ["-n"]
  where
    probeShell tally shell args = do
      found <- findExecutable shell
      case found of
        Nothing -> skip tally
        Just exe -> do
          tmpDir <- getTemporaryDirectory
          let path = tmpDir ++ "/cli-help-probe-" ++ shell
              script = case shell of
                "bash" -> bashCompletionScript "prog"
                "zsh" -> zshCompletionScript "prog"
                _ -> fishCompletionScript "prog"
          writeFile path script
          result <- try (readProcessWithExitCode exe (args ++ [path]) "")
            :: IO (Either SomeException (ExitCode, String, String))
          removeFile path
          case result of
            Left _ -> skip tally
            Right (code, _, _) ->
              check tally ("shell:syntax:" ++ shell)
                (code == ExitSuccess)

-- ------------------------------------------------------------ main

-- | Short usage for the check itself.
checkUsage :: String
checkUsage = "usage: cli-help-and-completions-check\n"

main :: IO ()
main = do
  args <- getArgs
  if "--help" `elem` args || "-help" `elem` args
    then putStr checkUsage >> exitSuccess
    else do
      ref <- newIORef (0, 0, 0)
      levenshteinLeg ref
      defaultHelpLeg ref
      driverSurfaceLeg ref
      topicsLeg ref
      suggestLeg ref
      completionLeg ref
      classifyLeg ref
      scriptsLeg ref
      parityLeg ref
      envLeg ref
      (passed, failed, skipped) <- readIORef ref
      putStrLn ("cli-help-and-completions-check: "
        ++ show passed ++ " passed, "
        ++ show failed ++ " failed, "
        ++ show skipped ++ " skipped")
      if failed == 0 then exitSuccess else do
        hPutStrLn stderr ("cli-help-and-completions-check: " ++ show failed ++ " FAILURES")
        exitFailure
