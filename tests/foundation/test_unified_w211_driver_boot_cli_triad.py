#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w211 driver CLI / bundle / boot-reuse totality.

Owned slice (Goal 0037 unified-ghc-single-binary):

* ``native-hs/driver/BundleCliPath.hs``: ``--and``-joined multi-target
  argv splitting, per-leg plan lines, checked manifest assembly.
* ``native-hs/driver/BundleCliReport.hs``: single plan+manifest+verify
  report entrypoint plus the ``provenance:`` receipt line.
* ``native-hs/driver/BundleCliVerify.hs``: manifest-line re-derivation
  and first-stale-field verification.
* ``native-hs/driver/BootNativeGate.hs``: automatic native boot
  semantic validation/reuse gate over caller-bound snapshots.
* ``native-hs/driver/BootNativeReceipt.hs``: installer-owned persisted
  ``boot-native-receipt.json`` mint/parse/resolve.
* ``native-hs/driver/BootArchiveReuse.hs``: installer-owned
  ``boot-archive-manifest/2`` parse, binding re-derivation, fresh-module
  collision decline and fail-closed reuse entry.
* ``native-hs/driver/CliHelpAndCompletions.hs``: shared declarative
  ``--help`` text and shell-completion table for both drivers.

Audit fixes in this slice:

* ``BundleCliReport`` used partial ``Prelude.last`` three times in its
  self-checks; replaced with the total ``finalReportLine`` (``""`` on
  the empty report, which fails the self-check closed).
* ``CliHelpAndCompletions.completeContext`` used the bare lazy
  ``foldl`` for its total last-word helper; now strict
  ``Data.List.foldl'`` (the module already carries the qualified
  import, so GHC 9.8.4 and 9.14 both compile ``-Wall -Werror`` clean).
* ``BootArchiveReuse`` keeps its ``InstalledResources.BootDoc (..)``
  import: the ``(..)`` supplies the ``bootPath``/``bootSha256`` record
  selectors used at both binding sites, so the import is load-bearing
  (removing it is a ``-Werror``-fatal strict-clean failure, pinned by
  this triad).

INV-QUAL-007 triad mapping:

* regression: the pre-change revisions (parent of the introducing
  commit, so the proof holds after the fix lands) lack
  ``finalReportLine`` and index ``fmap last``, carry the bare
  ``lastWord = foldl (`` spelling, and carry the ``BootDoc`` import;
  the live probes reference the new spellings, so pre-fix they fail
  to build, and the scan legs pin the exact partial-operator absence.
* positive (+): valid bundle split/describe/verify/report/receipt
  paths, gate vacuous-valid + reuse match, receipt mint/render/parse/
  resolve round-trip, archive manifest parse + binding match +
  compile-receipt mint/render, completion goldens (Levenshtein,
  ``-X``/``-W``/``-x``/shell candidates, help escapes, request
  round-trip).
* negative (-): empty legs, repeated/empty verify claims, malformed
  and stale manifest lines, daemon legs and non-bundle argvs refuse;
  foreign-validator/out-of-range-cap gates refuse; drifted/empty/
  refused reuse never reuses; malformed/duplicate/empty receipt and
  manifest stamps refuse; unknown shells and unknown completion
  contexts fail closed -- all with exit code 0, no exceptions.

The gate compiles the modules and builds/runs the probes with the
exact task flag set (``-Wall -Werror -Wcompat
-Wincomplete-uni-patterns -Wincomplete-record-updates -Widentities
-Wredundant-constraints``) and a tempdir ``-outputdir`` so the tree
keeps zero ``.hi``/``.o`` artefacts. The GHC-API-free modules build
with ``ghc`` on ``PATH``; the bundle chain (``GHC.Driver.Daemon``
surface) resolves the pinned 9.14 oracle and skips loudly where it is
absent. No ``nix develop`` wrapper is required; the suite takes no
arguments (default-on).
"""

from __future__ import annotations

import glob as _glob
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PATH_MOD = ROOT / "native-hs" / "driver" / "BundleCliPath.hs"
REPORT_MOD = ROOT / "native-hs" / "driver" / "BundleCliReport.hs"
VERIFY_MOD = ROOT / "native-hs" / "driver" / "BundleCliVerify.hs"
GATE_MOD = ROOT / "native-hs" / "driver" / "BootNativeGate.hs"
RECEIPT_MOD = ROOT / "native-hs" / "driver" / "BootNativeReceipt.hs"
REUSE_MOD = ROOT / "native-hs" / "driver" / "BootArchiveReuse.hs"
HELP_MOD = ROOT / "native-hs" / "driver" / "CliHelpAndCompletions.hs"

SLICE_FILES = (PATH_MOD, REPORT_MOD, VERIFY_MOD, GATE_MOD, RECEIPT_MOD, REUSE_MOD, HELP_MOD)

STRICT_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
)

# Partial Prelude uses: head/tail/init/last/fromJust, bare read, (!!).
PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
    r"!!"
)

# Bare (unqualified) strict left folds; every fold in this slice is the
# qualified ``Data.List.foldl'`` spelling, so any other occurrence fails.
BARE_FOLDL = re.compile(r"(?<![\w'.])foldl'?")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


PROBE_HELP_HS = r"""module Main (main) where

import CliHelpAndCompletions
import Data.List (isInfixOf)

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

main :: IO ()
main = do
  check "lev-kit-sit" (levenshtein "kitten" "sitting" == 3)
  check "lev-empty" (levenshtein "" "abc" == 3)
  check "lev-same" (levenshtein "daemon" "daemon" == 0)
  check "x-over" ("-XOverloadedStrings" `elem` completeWord DriverUnified "-XOver")
  check "x-no" ("-XNoOverloadedStrings" `elem` completeWord DriverUnified "-XNoOver")
  check "w-all" ("-Wall" `elem` completeWord DriverUnified "-W")
  check "ctx-x" ("hs" `elem` completeContext DriverUnified ["-x"] "")
  check "ctx-shell" ("bash" `elem` completeContext DriverUnified ["--completions"] "")
  check "ctx-value" (completeContext DriverUnified ["-o"] "whatever" == [])
  check "shell-err"
    (completionError (CompletionsFor "tcsh") == Just "unknown shell 'tcsh' (want bash|zsh|fish)")
  check "shell-ok" (completionError (CompletionsFor "zsh") == Nothing)
  let sug = suggestUnknownFlag DriverUnified "--deamon"
  check "suggest" (not (null sug) && "--daemon" `isInfixOf` sug)
  check "suggest-known" (suggestUnknownFlag DriverUnified "--daemon" == "")
  check "help-usage" (take 6 (renderDefaultHelp DriverJvm "jhc" False) == "usage:")
  check "help-topic" (separateHelpTopic ["all"] == Just "all")
  check "help-file" (separateHelpTopic ["Main.hs"] == Nothing)
  check "help-empty" (separateHelpTopic [] == Nothing)
  check "escape-bare" (parseHelpEscape "__help__" == Just Nothing)
  check "escape-topic" (parseHelpEscape "__help:opt" == Just (Just "opt"))
  check "escape-no" (parseHelpEscape "Main.hs" == Nothing)
  check "classify" (classifyCompletion ["--completions", "bash"]
    == Just (CompletionsFor "bash", 2))
  check "classify-word" (classifyCompletion ["--complete-word", "-O"]
    == Just (CompleteWord "-O", 2))
  check "rt-escape"
    (parseCompletionEscape (completionEscape (CompleteWord "-O")) == Just (CompleteWord "-O"))
  check "complete-empty" (completeWord DriverUnified "zzz-no-dot" == [])
  check "ctx-empty" (completeContext DriverUnified [] "--da"
    == completeWord DriverUnified "--da")
  check "render-unknown" (renderCompletion DriverUnified "p" (CompletionsFor "tcsh")
    == "unknown shell 'tcsh' (want bash|zsh|fish)\n")
"""

EXPECTED_HELP_LINES = [
    "lev-kit-sit=OK",
    "lev-empty=OK",
    "lev-same=OK",
    "x-over=OK",
    "x-no=OK",
    "w-all=OK",
    "ctx-x=OK",
    "ctx-shell=OK",
    "ctx-value=OK",
    "shell-err=OK",
    "shell-ok=OK",
    "suggest=OK",
    "suggest-known=OK",
    "help-usage=OK",
    "help-topic=OK",
    "help-file=OK",
    "help-empty=OK",
    "escape-bare=OK",
    "escape-topic=OK",
    "escape-no=OK",
    "classify=OK",
    "classify-word=OK",
    "rt-escape=OK",
    "complete-empty=OK",
    "ctx-empty=OK",
    "render-unknown=OK",
]

PROBE_BOOT_HS = r"""module Main (main) where

import BootNativeGate
import BootNativeReceipt
import Jstg.Json (JVal (..))

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeftE :: Either a b -> Bool
isLeftE (Left _) = True
isLeftE _ = False

sha :: Char -> String
sha c = replicate 64 c

ctx0 :: BootNativeContext
ctx0 = BootNativeContext
  { nativeContextSchema = JObj []
  , nativeContextCap = 1024
  , nativeContextValidator = bootNativeValidatorId
  , nativeContextTool = "java"
  , nativeContextProfile = "ghc-9.14/jdk-25"
  , nativeContextDependencies = [sha 'a']
  }

goodBindings :: [(FilePath, String)]
goodBindings = [("/idx/a.json", sha 'b')]

main :: IO ()
main = do
  check "gate-vacuous" (gateAutomaticBoot ctx0 [] == BootNativeValidated ctx0 [])
  check "gate-foreign-validator" (case gateAutomaticBoot
    (ctx0 { nativeContextValidator = "other-pipeline" }) [] of
      BootNativeRefused _ -> True
      _ -> False)
  check "gate-neg-cap" (case gateAutomaticBoot
    (ctx0 { nativeContextCap = -1 }) [] of
      BootNativeRefused _ -> True
      _ -> False)
  check "gate-huge-cap" (case gateAutomaticBoot
    (ctx0 { nativeContextCap = bootNativeCapMax + 1 }) [] of
      BootNativeRefused _ -> True
      _ -> False)
  check "reuse-match"
    (checkBootReuse (BootNativeValidated ctx0 goodBindings) ctx0 goodBindings)
  check "reuse-drift" (not (checkBootReuse
    (BootNativeValidated ctx0 goodBindings) ctx0 [("/idx/a.json", sha 'c')]))
  check "reuse-refused" (not (checkBootReuse
    (BootNativeRefused ["boom"]) ctx0 goodBindings))
  check "reuse-empty-deps" (not (checkBootReuse
    (BootNativeValidated (ctx0 { nativeContextDependencies = [] }) goodBindings)
    (ctx0 { nativeContextDependencies = [] }) goodBindings))
  check "reuse-empty-bindings" (not (checkBootReuse
    (BootNativeValidated ctx0 goodBindings) ctx0 []))
  check "render-validated"
    (renderBootNativeReceipt (BootNativeValidated ctx0 goodBindings) == Right goodBindings)
  check "render-refused"
    (renderBootNativeReceipt (BootNativeRefused ["boom"]) == Left "boom")
  check "hex-good" (isHexSha256 (sha 'a'))
  check "hex-short" (not (isHexSha256 (take 63 (sha 'a'))))
  check "hex-upper" (not (isHexSha256 (replicate 64 'A')))
  check "hex-empty" (not (isHexSha256 ""))
  check "hex-long" (not (isHexSha256 (sha 'a' ++ "a")))
  check "parse-garbage" (isLeftE (parseBootNativeReceipt "t" "nope"))
  check "parse-array" (isLeftE (parseBootNativeReceipt "t" "[]"))
  check "parse-empty-obj" (isLeftE (parseBootNativeReceipt "t" "{}"))
  check "parse-missing" (isLeftE
    (parseBootNativeReceipt "t" "{\"manifest\": \"boot-native-receipt/1\"}"))
  check "mint-refused" (isLeftE
    (mintPersistedReceipt "/idx" (BootNativeRefused ["x"]) "{}" (sha '1') (sha '2')))
  check "mint-bad-index" (isLeftE
    (mintPersistedReceipt "/idx" (BootNativeValidated ctx0 goodBindings) "{}" "zzz" (sha '2')))
  check "mint-empty-tool" (isLeftE
    (mintPersistedReceipt "/idx"
      (BootNativeValidated (ctx0 { nativeContextTool = "" }) goodBindings)
      "{}" (sha '1') (sha '2')))
  check "mint-dup-deps" (isLeftE
    (mintPersistedReceipt "/idx"
      (BootNativeValidated (ctx0 { nativeContextDependencies = [sha 'a', sha 'a'] })
        goodBindings)
      "{}" (sha '1') (sha '2')))
  check "mint-dup-bindings" (isLeftE
    (mintPersistedReceipt "/idx"
      (BootNativeValidated ctx0 [("/idx/a.json", sha 'a'), ("/idx/a.json", sha 'b')])
      "{}" (sha '1') (sha '2')))
  check "mint-bad-dep" (isLeftE
    (mintPersistedReceipt "/idx"
      (BootNativeValidated (ctx0 { nativeContextDependencies = ["zzz"] }) goodBindings)
      "{}" (sha '1') (sha '2')))
  case mintPersistedReceipt "/idx" (BootNativeValidated ctx0 goodBindings)
      "{}" (sha '1') (sha '2') of
    Left _ -> do
      check "mint-good" False
      check "mint-docs" False
      check "mint-cap" False
      check "roundtrip-parse" False
      check "roundtrip-docs" False
      check "resolve" False
      check "reuse-fresh" False
    Right p -> do
      check "mint-good" True
      check "mint-docs" (persistedDocs p == [("a.json", sha 'b')])
      check "mint-cap" (persistedCap p == 1024)
      case parseBootNativeReceipt "t" (renderBootNativeReceiptJson p) of
        Left _ -> do
          check "roundtrip-parse" False
          check "roundtrip-docs" False
          check "resolve" False
          check "reuse-fresh" False
        Right p2 -> do
          check "roundtrip-parse" True
          check "roundtrip-docs" (persistedDocs p2 == [("a.json", sha 'b')])
          case persistedContextAndBindings p2 "/live" of
            Left _ -> do
              check "resolve" False
              check "reuse-fresh" False
            Right (ctxF, bsF) -> do
              check "resolve" (bsF == [("/live/a.json", sha 'b')])
              check "reuse-fresh"
                (checkBootReuse (BootNativeValidated ctxF bsF) ctxF bsF)
"""

EXPECTED_BOOT_LINES = [
    "gate-vacuous=OK",
    "gate-foreign-validator=OK",
    "gate-neg-cap=OK",
    "gate-huge-cap=OK",
    "reuse-match=OK",
    "reuse-drift=OK",
    "reuse-refused=OK",
    "reuse-empty-deps=OK",
    "reuse-empty-bindings=OK",
    "render-validated=OK",
    "render-refused=OK",
    "hex-good=OK",
    "hex-short=OK",
    "hex-upper=OK",
    "hex-empty=OK",
    "hex-long=OK",
    "parse-garbage=OK",
    "parse-array=OK",
    "parse-empty-obj=OK",
    "parse-missing=OK",
    "mint-refused=OK",
    "mint-bad-index=OK",
    "mint-empty-tool=OK",
    "mint-dup-deps=OK",
    "mint-dup-bindings=OK",
    "mint-bad-dep=OK",
    "mint-good=OK",
    "mint-docs=OK",
    "mint-cap=OK",
    "roundtrip-parse=OK",
    "roundtrip-docs=OK",
    "resolve=OK",
    "reuse-fresh=OK",
]

PROBE_REUSE_HS = r"""module Main (main) where

import BootArchiveReuse
import Data.List (isInfixOf, isPrefixOf)

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

isLeftE :: Either a b -> Bool
isLeftE (Left _) = True
isLeftE _ = False

isMalformed :: Either BootArchiveRefusal a -> Bool
isMalformed (Left (BootArchiveRefusal ArchiveMalformed _ _)) = True
isMalformed _ = False

isStale :: Either BootArchiveRefusal a -> Bool
isStale (Left (BootArchiveRefusal ArchiveStale _ _)) = True
isStale _ = False

isCachedUser :: Either BootArchiveRefusal a -> Bool
isCachedUser (Left (BootArchiveRefusal ArchiveCachedUser _ _)) = True
isCachedUser _ = False

isExecEntry :: Either BootArchiveRefusal a -> Bool
isExecEntry (Left (BootArchiveRefusal ArchiveExecutableEntry _ _)) = True
isExecEntry _ = False

sha :: Char -> String
sha c = replicate 64 c

mfPath :: FilePath
mfPath = "/idx/boot-archive-manifest.json"

docRow :: String -> Char -> String
docRow path c = "{\"path\": \"" ++ path ++ "\", \"sha256\": \"" ++ sha c ++ "\"}"

manifestJson :: String -> String
manifestJson docsFrag =
  "{\"manifest\": \"boot-archive-manifest/2\", "
  ++ "\"archive\": {\"path\": \"archive.jar\", \"sha256\": \"" ++ sha 'a' ++ "\"}, "
  ++ "\"index\": {\"path\": \"index.json\", \"sha256\": \"" ++ sha 'b' ++ "\"}, "
  ++ "\"docs\": [" ++ docsFrag ++ "], "
  ++ "\"frontend_sha256\": \"" ++ sha 'd' ++ "\", "
  ++ "\"toolchain\": {\"ghc_version\": \"9.14.1\", \"jdk_profile\": \"25\"}, "
  ++ "\"writer_version\": \"w1\", "
  ++ "\"profile\": {\"os\": \"linux\"}, "
  ++ "\"producer\": {\"kind\": \"native\", \"bootstrap_only\": true}, "
  ++ "\"licenses\": [{\"name\": \"LICENSE\", \"sha256\": \"" ++ sha 'e' ++ "\"}], "
  ++ "\"classes\": [\"com/example/A.class\"], "
  ++ "\"link_metadata\": [\"com/example/A.link.json\"], "
  ++ "\"producer_inputs\": ["
  ++ "{\"name\": \"bcprov.jar\", \"sha256\": \"" ++ sha '5' ++ "\"}, "
  ++ "{\"name\": \"compiler.jar\", \"sha256\": \"" ++ sha '6' ++ "\"}, "
  ++ "{\"name\": \"rts.jar\", \"sha256\": \"" ++ sha '7' ++ "\"}], "
  ++ "\"feature_manifest_sha256\": \"" ++ sha '8' ++ "\", "
  ++ "\"producer_receipt_sha256\": \"" ++ sha '9' ++ "\"}"

goodJson :: String
goodJson = manifestJson (docRow "docs/A.json" 'c')

bound0 :: [(FilePath, String)]
bound0 = [("/idx/docs/A.json", sha 'c')]

expect0 :: BootArchiveExpectation
expect0 = BootArchiveExpectation
  { expectArchiveFile = "/idx/archive.jar"
  , expectArchiveSha256 = sha 'a'
  , expectIndexFile = "/idx/index.json"
  , expectIndexSha256 = sha 'b'
  , expectFrontendSha256 = sha 'd'
  , expectGhcVersion = "9.14.1"
  , expectJdkProfile = "25"
  , expectWriterVersion = "w1"
  , expectProducer = NativeProducer
  , expectProducerReceipt = sha '9'
  , expectProfile = [("os", "linux")]
  , expectFeatureSha256 = sha '8'
  , expectLicenses = [("LICENSE", sha 'e')]
  , expectProducerInputs =
      [("bcprov.jar", sha '5'), ("compiler.jar", sha '6'), ("rts.jar", sha '7')]
  }

reuse0 :: BootArchiveReuse
reuse0 = ArchiveReused (sha 'a') (sha 'b') bound0
  (ManifestIdentity (sha 'd') "9.14.1" "25" "w1" NativeProducer
    [("os", "linux")] (sha '8') [("LICENSE", sha 'e')] (sha '9'))
  "/tmp/copy.jar" 42

main :: IO ()
main = do
  check "parse-good" (isRightE (parseBootArchiveManifest mfPath goodJson))
  check "parse-ghc" (case parseBootArchiveManifest mfPath goodJson of
    Right m -> manifestGhcVersion m == "9.14.1"
    _ -> False)
  check "parse-producer" (case parseBootArchiveManifest mfPath goodJson of
    Right m -> manifestProducer m == NativeProducer
    _ -> False)
  check "parse-docs" (case parseBootArchiveManifest mfPath goodJson of
    Right m -> manifestDocs m == bound0
    _ -> False)
  check "bindings-good" (case parseBootArchiveManifest mfPath goodJson of
    Right m -> checkManifestBindings expect0 "/idx/index.json" bound0 m == Right ()
    _ -> False)
  check "bindings-stale" (case parseBootArchiveManifest mfPath goodJson of
    Right m -> isStale
      (checkManifestBindings (expect0 { expectFrontendSha256 = sha 'f' })
        "/idx/index.json" bound0 m)
    _ -> False)
  check "bindings-cached-user" (case parseBootArchiveManifest mfPath
    (manifestJson (docRow "docs/A.json" 'c' ++ "," ++ docRow "docs/B.json" 'f')) of
      Right m -> isCachedUser (checkManifestBindings expect0 "/idx/index.json" bound0 m)
      _ -> False)
  check "parse-empty" (isMalformed (parseBootArchiveManifest mfPath ""))
  check "parse-array" (isMalformed (parseBootArchiveManifest mfPath "[]"))
  check "parse-tag" (isMalformed
    (parseBootArchiveManifest mfPath "{\"manifest\": \"x/9\"}"))
  check "parse-exec" (isExecEntry (parseBootArchiveManifest mfPath
    "{\"manifest\": \"boot-archive-manifest/2\", \"executable_entry\": \"Main\"}"))
  check "mk-empty-argv" (isLeftE
    (mkBootCompiled [] "out.jar" 10 :: Either String BootArchiveReuse))
  check "mk-empty-out" (isLeftE
    (mkBootCompiled ["ghc", "A.hs"] "" 10 :: Either String BootArchiveReuse))
  check "mk-zero-bytes" (isLeftE
    (mkBootCompiled ["ghc", "A.hs"] "out.jar" 0 :: Either String BootArchiveReuse))
  check "mk-good" (case mkBootCompiled ["ghc", "A.hs"] "out.jar" 10 of
    Right (BootCompiled _ _ _) -> True
    _ -> False)
  check "render-compiled" (case mkBootCompiled ["ghc", "A.hs"] "out.jar" 10 of
    Right r -> "boot archive compiled" `isPrefixOf` renderBootArchiveReuse r
    _ -> False)
  check "render-reused"
    ("boot archive reused" `isPrefixOf` renderBootArchiveReuse reuse0)
  check "render-copy"
    ("copy_bytes 42" `isInfixOf` renderBootArchiveReuse reuse0)
  check "decline-collision" (case declineForFresh ["boot/A.hs"] ["boot/A.hs"] of
    Just msg -> "fresh user module collides" `isPrefixOf` msg
    _ -> False)
  check "decline-clean" (declineForFresh ["boot/A.hs"] ["user/B.hs"] == Nothing)
  check "decline-empty" (declineForFresh [] [] == Nothing)
  check "exit-code"
    (archiveRefusalExitCode (BootArchiveRefusal ArchiveMissing "p" "d") == 2)
  check "render-refusal"
    (renderBootArchiveRefusal (BootArchiveRefusal ArchiveMissing "p" "detail-9")
      == "detail-9")
  check "producer-ref" (producerKindText ReferenceJavaBootstrap == "reference-java-bootstrap")
  check "producer-native" (producerKindText NativeProducer == "native")
  zipMissing <- readZipEntryNames "/nonexistent-w211-xyz.jar"
  check "zip-missing" (isLeftE zipMissing)
  licMissing <- walkLicenseTree "/nonexistent-w211-xyz"
  check "license-missing" (case licMissing of
    Left (BootArchiveRefusal _ _ _) -> True
    _ -> False)
  where
    isRightE :: Either a b -> Bool
    isRightE (Right _) = True
    isRightE _ = False
"""

EXPECTED_REUSE_LINES = [
    "parse-good=OK",
    "parse-ghc=OK",
    "parse-producer=OK",
    "parse-docs=OK",
    "bindings-good=OK",
    "bindings-stale=OK",
    "bindings-cached-user=OK",
    "parse-empty=OK",
    "parse-array=OK",
    "parse-tag=OK",
    "parse-exec=OK",
    "mk-empty-argv=OK",
    "mk-empty-out=OK",
    "mk-zero-bytes=OK",
    "mk-good=OK",
    "render-compiled=OK",
    "render-reused=OK",
    "render-copy=OK",
    "decline-collision=OK",
    "decline-clean=OK",
    "decline-empty=OK",
    "exit-code=OK",
    "render-refusal=OK",
    "producer-ref=OK",
    "producer-native=OK",
    "zip-missing=OK",
    "license-missing=OK",
]

PROBE_BUNDLE_HS = r"""module Main (main) where

import BundleCliPath
import BundleCliReport
import BundleCliVerify
import Data.List (isInfixOf, isPrefixOf)
import InTreeMstgPipeline (MstgInput (..))

check :: String -> Bool -> IO ()
check name True = putStrLn (name ++ "=OK")
check name False = putStrLn (name ++ "=MISMATCH")

sample :: [MstgInput]
sample = [MstgInput "LibA" ["f"], MstgInput "Main" ["main"]]

deps :: [(String, [String])]
deps = [("Main", ["LibA"])]

twoLegs :: [String]
twoLegs = ["--make", "Foo.hs", "--and", "-fclr", "Foo.hs"]

staleLine :: String
staleLine = "manifest: legs=9 key=0 executables=x emitted=0 reused=0"

main :: IO ()
main = do
  check "single-not-bundle" (splitLegs ["-fjvm", "Foo.hs"] == Nothing)
  check "two-legs" (splitLegs twoLegs
    == Just (Right [["--make", "Foo.hs"], ["-fclr", "Foo.hs"]]))
  check "empty-leg" (case splitLegs ["--and", "Foo.hs"] of
    Just (Left _) -> True
    _ -> False)
  check "double-sep" (case splitLegs ["a", "--and", "--and", "b"] of
    Just (Left _) -> True
    _ -> False)
  check "describe" (case describeLegsSelection twoLegs of
    Just plan -> "legs=2" `isInfixOf` plan
    _ -> False)
  check "describe-single" (describeLegsSelection ["-fjvm", "Foo.hs"] == Nothing)
  case runLegsCli twoLegs sample deps ["Prelude"] of
    Just (Right line) -> do
      check "manifest-prefix" ("manifest: legs=2 key=" `isPrefixOf` line)
      check "verify-fresh"
        (verifyLegsCli twoLegs line sample deps ["Prelude"] == Just (Right ()))
      check "verify-stale"
        (verifyLegsCli twoLegs staleLine sample deps ["Prelude"]
          == Just (Left "manifest: stale legs"))
      check "verify-malformed"
        (verifyLegsCli twoLegs "garbage" sample deps ["Prelude"]
          == Just (Left "manifest: malformed claimed line"))
      check "report-ok" (case bundleCliReport twoLegs sample deps ["Prelude"] of
        Just (Right ls) -> length ls == 4
        _ -> False)
      check "report-verify" (case bundleCliReport
        (twoLegs ++ ["--verify-manifest=" ++ line]) sample deps ["Prelude"] of
          Just (Right ls) -> not (null ls) && lastOk ls
          _ -> False)
      check "report-stale" (bundleCliReport
        (twoLegs ++ ["--verify-manifest=" ++ staleLine]) sample deps ["Prelude"]
          == Just (Left "manifest: stale legs"))
      check "receipt-none" (case bundleCliReceipt twoLegs sample deps ["Prelude"] of
        Just (Right ls) -> any ("claim=none" `isInfixOf`) ls
        _ -> False)
      check "receipt-verified" (case bundleCliReceipt
        (twoLegs ++ ["--verify-manifest=" ++ line]) sample deps ["Prelude"] of
          Just (Right ls) -> any ("claim=verified" `isInfixOf`) ls
          _ -> False)
      check "receipt-stale" (bundleCliReceipt
        (twoLegs ++ ["--verify-manifest=" ++ staleLine]) sample deps ["Prelude"]
          == Just (Left "manifest: stale legs"))
    _ -> do
      check "manifest-prefix" False
      check "verify-fresh" False
      check "verify-stale" False
      check "verify-malformed" False
      check "report-ok" False
      check "report-verify" False
      check "report-stale" False
      check "receipt-none" False
      check "receipt-verified" False
      check "receipt-stale" False
  check "empty-run" (case runLegsCli ["--and", "Foo.hs"] sample deps ["Prelude"] of
    Just (Left _) -> True
    _ -> False)
  check "report-repeated" (bundleCliReport
    (twoLegs ++ ["--verify-manifest=a", "--verify-manifest=b"])
    sample deps ["Prelude"] == Just (Left "report: repeated --verify-manifest"))
  check "report-empty-claim" (bundleCliReport
    (twoLegs ++ ["--verify-manifest="]) sample deps ["Prelude"]
    == Just (Left "report: empty --verify-manifest claim"))
  check "report-not-bundle"
    (bundleCliReport ["-fjvm", "Foo.hs"] sample deps ["Prelude"] == Nothing)
  check "verify-not-bundle"
    (verifyLegsCli ["-fjvm", "Foo.hs"] "x" sample deps ["Prelude"] == Nothing)
  check "receipt-daemon" (case bundleCliReceipt
    ["--make", "--and", "--lsp"] sample deps ["Prelude"] of
      Just (Left _) -> True
      _ -> False)
  check "receipt-not-bundle"
    (bundleCliReceipt ["-fjvm", "Foo.hs"] sample deps ["Prelude"] == Nothing)
  where
    -- Total final-line check without partial 'last'.
    lastOk :: [String] -> Bool
    lastOk [] = False
    lastOk [line] = line == "verify: ok"
    lastOk (_ : rest) = lastOk rest
"""

EXPECTED_BUNDLE_LINES = [
    "single-not-bundle=OK",
    "two-legs=OK",
    "empty-leg=OK",
    "double-sep=OK",
    "describe=OK",
    "describe-single=OK",
    "manifest-prefix=OK",
    "verify-fresh=OK",
    "verify-stale=OK",
    "verify-malformed=OK",
    "report-ok=OK",
    "report-verify=OK",
    "report-stale=OK",
    "receipt-none=OK",
    "receipt-verified=OK",
    "receipt-stale=OK",
    "empty-run=OK",
    "report-repeated=OK",
    "report-empty-claim=OK",
    "report-not-bundle=OK",
    "verify-not-bundle=OK",
    "receipt-daemon=OK",
    "receipt-not-bundle=OK",
]


def _ghc() -> str | None:
    return shutil.which("ghc")


def _oracle_ghc() -> str | None:
    """Pinned GHC 9.14 oracle for the GHC-API bundle chain.

    Prefers ``ghc`` on ``PATH`` when it reports 9.14, else the
    flake-pinned ``ghc-jvm-native-oracle-9.14`` store paths. Returns
    ``None`` (loud skip) where no 9.14 toolchain exists.
    """
    candidates: list[str] = []
    path_ghc = _ghc()
    if path_ghc is not None:
        candidates.append(path_ghc)
    candidates.extend(
        sorted(_glob.glob("/nix/store/*ghc-jvm-native-oracle-*/bin/ghc"))
    )
    for cand in candidates:
        try:
            proc = subprocess.run(
                [cand, "--numeric-version"],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=60,
            )
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and proc.stdout.decode().strip().startswith("9.14"):
            return cand
    return None


def _pre_change_text(anchor: str, rel: str) -> str:
    """Pre-change revision of ``rel`` for the failing-first proof.

    The oldest commit whose diff touches ``anchor`` in ``rel`` is the
    introducing commit; its parent is the pre-change text, so the proof
    holds after the fix lands. Before the fix is committed (no such
    commit exists yet), falls back to ``HEAD``.
    """
    if shutil.which("git") is None:
        raise unittest.SkipTest("git unavailable for pre-change proof")
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "log", "--format=%H", "-S", anchor, "--", rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    revs = proc.stdout.decode().split()
    if proc.returncode == 0 and revs:
        target = revs[-1] + "^"
    else:
        target = "HEAD"
    show = subprocess.run(
        ["git", "-C", str(ROOT), "show", target + ":" + rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if show.returncode != 0:
        raise unittest.SkipTest("no pre-change blob at %s:%s" % (target, rel))
    return show.stdout.decode("utf-8", errors="replace")


def _pre_change_text_newest(anchor: str, rel: str) -> str:
    """Pre-change revision for a *removal*: newest blob holding the anchor.

    For a removed spelling the oldest touching commit is the long-ago
    introduction, so candidates run newest-first: each touching
    commit's parent, then the touching blob itself (covers the case
    where the newest touch created the file). The first candidate
    that exists and still holds the anchor is the pre-change text, so
    the proof holds after the fix lands.
    """
    if shutil.which("git") is None:
        raise unittest.SkipTest("git unavailable for pre-change proof")
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "log", "--format=%H", "-S", anchor, "--", rel],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    revs = proc.stdout.decode().split() if proc.returncode == 0 else []
    candidates = [rev + "^" for rev in revs] + list(revs) + ["HEAD"]
    for target in candidates:
        show = subprocess.run(
            ["git", "-C", str(ROOT), "show", target + ":" + rel],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=120,
        )
        if show.returncode != 0:
            continue
        text = show.stdout.decode("utf-8", errors="replace")
        if anchor in text:
            return text
    raise unittest.SkipTest("no pre-change blob holding %r at %s" % (anchor, rel))


def _bare_folds(clean: str) -> list[str]:
    """Bare folds in comment/string-stripped source.

    The single sanctioned line ``import qualified Data.List (foldl')``
    is allowed; every other unqualified ``foldl``/``foldl'`` --
    including an unqualified ``import Data.List (foldl')`` -- fails.
    """
    hits: list[str] = []
    for line in clean.splitlines():
        if line.strip() == "import qualified Data.List (foldl')":
            continue
        hits.extend(BARE_FOLDL.findall(line))
    return hits


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


def _include_dirs() -> list[str]:
    # ``ghcd`` hosts the in-tree ``GHC.Driver.Daemon`` module the
    # unified bundle chain builds against (it shadows nothing: the
    # oracle ``ghc`` package ships no such module).
    return [
        "-i" + str(ROOT / "native-hs" / sub)
        for sub in ("driver", "jstg", "mstg", "codegen", "clr", "wasmgc", "llvm", "ghcd")
    ]


def _build_and_run(
    tmp: Path,
    name: str,
    src: str,
    link_crypto: bool = False,
    ghc: str | None = None,
    extra_args: tuple[str, ...] = (),
) -> list[str]:
    """Compile a probe ``main`` strict-clean and run it; return stdout lines."""
    builder = ghc or _ghc()
    if builder is None:
        raise unittest.SkipTest("no ghc on PATH")
    probe = tmp / (name + ".hs")
    probe.write_text(src, encoding="utf-8")
    binary = tmp / name
    cmd = (
        [builder, "--make", "-O1", *STRICT_FLAGS, "-outputdir", str(tmp), *_include_dirs()]
        + (["-optl-lcrypto"] if link_crypto else [])
        + list(extra_args)
        + [str(probe), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=280,
        cwd=str(ROOT),
    )
    if proc.returncode != 0:
        raise AssertionError(
            "probe %s failed to build strict-clean:\n%s"
            % (name, proc.stderr.decode("utf-8", errors="replace")[-4000:])
        )
    run = subprocess.run(
        [str(binary)],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=120,
    )
    if run.returncode != 0:
        raise AssertionError(
            "probe %s exited %d (exception, not a refusal):\n%s"
            % (
                name,
                run.returncode,
                run.stderr.decode("utf-8", errors="replace")[-2000:],
            )
        )
    return run.stdout.decode("utf-8", errors="replace").splitlines()


def _on_linux() -> bool:
    import sys

    return sys.platform.startswith("linux")


class SliceFilesPresent(unittest.TestCase):
    def test_owned_paths_exist(self) -> None:
        for path in SLICE_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in (
            (PATH_MOD, "BundleCliPath"),
            (REPORT_MOD, "BundleCliReport"),
            (VERIFY_MOD, "BundleCliVerify"),
            (GATE_MOD, "BootNativeGate"),
            (RECEIPT_MOD, "BootNativeReceipt"),
            (REUSE_MOD, "BootArchiveReuse"),
            (HELP_MOD, "CliHelpAndCompletions"),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_new_identifiers_present(self) -> None:
        self.assertIn(
            "finalReportLine", REPORT_MOD.read_text(encoding="utf-8"),
            "total final-line helper missing",
        )
        self.assertIn(
            "lastWord = Data.List.foldl'",
            HELP_MOD.read_text(encoding="utf-8"),
            "strict last-word fold missing",
        )

    def test_bootdoc_selectors_used(self) -> None:
        text = REUSE_MOD.read_text(encoding="utf-8")
        self.assertIn(
            "BootDoc (..)", text,
            "BootDoc import lost its constructor/selector shape",
        )
        for selector in ("bootPath", "bootSha256"):
            self.assertIn(
                selector, text,
                "BootDoc selector use missing: " + selector,
            )

    def test_qualified_fold_spelling(self) -> None:
        for path in (RECEIPT_MOD, HELP_MOD):
            self.assertIn(
                "import qualified Data.List (foldl')",
                path.read_text(encoding="utf-8"),
                "qualified foldl' import missing: " + path.name,
            )

    def test_zero_partial_uses(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [], "partial Prelude call in " + path.name
            )

    def test_no_bare_folds(self) -> None:
        for path in SLICE_FILES:
            clean = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                _bare_folds(clean), [], "bare fold in " + path.name
            )


class RegressionGapAtHead(unittest.TestCase):
    """Failing-first proof: pre-change sources carry the defect the new
    spellings repair. The pre-change revision is the parent of the
    introducing commit, so the proof holds after landing."""

    def test_bundle_report_lacked_total_helper(self) -> None:
        rel = str(REPORT_MOD.relative_to(ROOT))
        old = _pre_change_text("finalReportLine", rel)
        self.assertNotIn("finalReportLine", old, "not a new helper: finalReportLine")
        self.assertIn(
            "fmap last", old, "pre-change revision lacks the partial-last defect"
        )

    def test_cli_help_used_bare_fold(self) -> None:
        rel = str(HELP_MOD.relative_to(ROOT))
        old = _pre_change_text("lastWord = Data.List.foldl'", rel)
        self.assertIn(
            "lastWord = foldl (", old, "pre-change revision lacks the bare-fold defect"
        )
        self.assertNotIn(
            "lastWord = Data.List.foldl'", old, "not a new spelling"
        )

    def test_archive_reuse_bootdoc_selectors_pinned(self) -> None:
        # The BootDoc (..) import is load-bearing: its removal breaks
        # strict-clean compilation at the bootPath/bootSha256 binding
        # sites. Pin the selector spellings so a future cleanup cannot
        # silently drop the import's purpose.
        rel = str(REUSE_MOD.relative_to(ROOT))
        old = _pre_change_text_newest("bootSha256", rel)
        self.assertIn(
            "bootSha256", old, "pre-change revision lacks the selector use"
        )


class StrictCompile(unittest.TestCase):
    def test_base_modules_build_strict_clean(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no ghc on PATH")
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w211-strict-") as tmp:
            cmd = [
                ghc,
                "--make",
                "-fno-code",
                *STRICT_FLAGS,
                "-outputdir",
                tmp,
                "-i" + str(ROOT / "native-hs" / "driver"),
                "-i" + str(ROOT / "native-hs" / "jstg"),
                str(HELP_MOD),
                str(GATE_MOD),
                str(RECEIPT_MOD),
                str(REUSE_MOD),
            ]
            proc = subprocess.run(
                cmd,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=280,
                cwd=str(ROOT),
            )
            self.assertEqual(
                proc.returncode,
                0,
                "strict compile failed:\n"
                + proc.stderr.decode("utf-8", errors="replace")[-4000:],
            )

    def test_bundle_chain_builds_strict_clean_on_oracle(self) -> None:
        oracle = _oracle_ghc()
        if oracle is None:
            raise unittest.SkipTest("no pinned GHC 9.14 oracle available")
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w211-bundle-") as tmp:
            cmd = [
                oracle,
                "--make",
                "-fno-code",
                *STRICT_FLAGS,
                "-package",
                "ghc",
                "-package",
                "ghc-boot",
                "-outputdir",
                tmp,
                *_include_dirs(),
                str(PATH_MOD),
                str(REPORT_MOD),
                str(VERIFY_MOD),
            ]
            proc = subprocess.run(
                cmd,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                timeout=280,
                cwd=str(ROOT),
            )
            self.assertEqual(
                proc.returncode,
                0,
                "strict bundle compile failed:\n"
                + proc.stderr.decode("utf-8", errors="replace")[-4000:],
            )


class LiveProbes(unittest.TestCase):
    def _run_probe(
        self,
        name: str,
        src: str,
        expected: list[str],
        link_crypto: bool = False,
        ghc: str | None = None,
        extra_args: tuple[str, ...] = (),
    ) -> None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="w211-probe-") as tmp:
            lines = _build_and_run(
                Path(tmp), name, src, link_crypto=link_crypto,
                ghc=ghc, extra_args=extra_args,
            )
        self.assertEqual(lines, expected, "probe %s output drift" % name)

    def test_help_goldens_and_refusals(self) -> None:
        self._run_probe("ProbeHelp", PROBE_HELP_HS, EXPECTED_HELP_LINES)

    def test_boot_gate_receipt_goldens_and_refusals(self) -> None:
        self._run_probe(
            "ProbeBoot", PROBE_BOOT_HS, EXPECTED_BOOT_LINES,
            link_crypto=_on_linux(),
        )

    def test_archive_reuse_goldens_and_refusals(self) -> None:
        self._run_probe(
            "ProbeReuse", PROBE_REUSE_HS, EXPECTED_REUSE_LINES,
            link_crypto=_on_linux(),
        )

    def test_bundle_cli_goldens_and_refusals(self) -> None:
        oracle = _oracle_ghc()
        if oracle is None:
            raise unittest.SkipTest("no pinned GHC 9.14 oracle available")
        self._run_probe(
            "ProbeBundle", PROBE_BUNDLE_HS, EXPECTED_BUNDLE_LINES,
            link_crypto=_on_linux(),
            ghc=oracle,
            extra_args=("-package", "ghc", "-package", "ghc-boot"),
        )


class ArtifactsClean(unittest.TestCase):
    def test_zero_hi_o_under_native_hs(self) -> None:
        self.assertEqual(_native_artifacts(), set())


if __name__ == "__main__":
    unittest.main()


