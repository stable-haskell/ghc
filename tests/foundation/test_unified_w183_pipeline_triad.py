# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified-ghc-single-binary w183 (Goal 0005).

Slice: multi-backend target-settings dispatch (``NCG`` / ``LLVM`` /
``JVM`` / ``CLR`` / ``WasmGC``) with deterministic ``-jN`` output
hashing, strict flag validation, and fail-closed refusal on
unknown/incompatible target profiles, across
``native-hs/mstg/UnifiedTargetSettings.hs`` and
``native-hs/mstg/UnifiedInTreePipeline.hs``.

Regression: before this slice ``UnifiedTargetSettings`` knew only four
``TargetTriple`` bindists with no five-leg dispatch (no ``BackendLeg``,
no ``parseBackendLeg`` / ``resolveBackendTarget``, no ``parseJobsFlag``
``-jN`` validation, no order-independent manifest rendering), and
``linkInTreeTargets`` picked its pre-link ``MstgOpt`` profile from the
first target in caller order with the merge input in capture order, so
a permuted ``-jN`` completion order could link different bytes. After
the slice the settings module dispatches all five legs, ``LLVM`` fails
closed instead of aliasing the ``NCG`` bindist, and the link stage
canonicalizes target and module order before emitting.

Positive (+): every canonical backend name parses and round-trips,
every documented ``--target`` spelling resolves, triples are distinct,
managed bits and artifact extensions are pinned, leg/triple mappings
round-trip, compatible pairs validate, ``-j`` / ``-jN`` /
``--jobs=N`` tokens validate, manifests render byte-identically under
permutation, and leg lists canonicalize; the link pipeline sorts
targets and modules, parses target requests strictly, and shares the
jobs spelling. The settings module plus a probe harness compile clean
under ``-Wall -Werror`` with the full strict flag set.

Negative (-): unknown, empty, uppercased, and suffixed backend names
fail closed; unknown target spellings fail closed; the ``LLVM`` leg
has no ``<triple>-ghc`` bindist; incompatible leg/triple pairs fail
closed; malformed job counts (``-j0``, ``-jabc``, ``--jobs=0``,
bare ``--jobs``) fail closed, including counts that overflow the
worker-count bound (``-j99999999999999999999``,
``--jobs=18446744073709551617``) which previously wrapped around the
fixed-width accumulator and were wrongly accepted; empty and
duplicated link-target requests fail closed; benign tokens (``-j``
default, ``ncg``) still pass so the refusal rules cannot over-refuse.

The gate compiles with bare ``ghc --make`` plus the strict flag set on
``PATH`` (no ``nix develop``) and takes no arguments (default-on);
object files stay in a temporary directory so the repository tree
keeps zero build artefacts. When no ``ghc`` is on ``PATH`` the
build-and-run legs skip and the source-scan legs still run.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SETTINGS = ROOT / "native-hs" / "mstg" / "UnifiedTargetSettings.hs"
PIPELINE = ROOT / "native-hs" / "mstg" / "UnifiedInTreePipeline.hs"

REQUIRED_GHC_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
)

SETTINGS_NOTES = ("W183 Deterministic Multi-Backend Dispatch",)
PIPELINE_NOTES = ("W183 Deterministic In-Tree Link",)

NEW_SETTINGS_IDENTIFIERS = (
    "BackendLeg",
    "allBackendLegs",
    "backendLegName",
    "parseBackendLeg",
    "resolveBackendTarget",
    "backendLegTriple",
    "backendLegManaged",
    "backendLegArtifact",
    "targetBackendLeg",
    "backendLegTarget",
    "sortBackendLegs",
    "renderBackendManifest",
    "parseJobsFlag",
    "validateTargetProfile",
)

NEW_PIPELINE_IDENTIFIERS = (
    "sortLinkTargets",
    "parseLinkTargetsStrict",
    "renderInTreeManifest",
    "validateInTreeJobs",
    "sortMstgModules",
)

# Tokens that would reintroduce an external split or subprocess lane.
FORBIDDEN_TOKENS = (
    "System.Process",
    "createProcess",
    "readProcess",
    "jvm/compiler",
)

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        name, ROOT / "scripts" / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _ghc() -> str | None:
    return shutil.which("ghc")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


HARNESS_MAIN = r"""
module Main (main) where

import Data.Either (isLeft)
import Data.List (nub)

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import UnifiedTargetSettings

check :: String -> Bool -> IO Bool
check name True = putStrLn ("ok - " ++ name) >> return True
check name False = hPutStrLn stderr ("FAIL - " ++ name) >> return False

refuses :: Either String a -> Bool
refuses result = case result of
  Left _ -> True
  Right _ -> False

main :: IO ()
main = do
  results <- sequence
    [ check "regression-five-leg-type" $
        allBackendLegs == [LegCLR, LegJVM, LegLLVM, LegNCG, LegWasmGC]
    , check "regression-jobs-validation" $
        parseJobsFlag "-j8" == Right (Just 8)
    , check "regression-llvm-no-aliased-bindist" $
        refuses (backendLegTarget LegLLVM)
    , check "parse-each-leg" $
        map parseBackendLeg ["clr", "jvm", "llvm", "ncg", "wasmgc"]
          == [Right LegCLR, Right LegJVM, Right LegLLVM, Right LegNCG, Right LegWasmGC]
    , check "parse-roundtrip-names" $
        and [parseBackendLeg (backendLegName leg) == Right leg | leg <- allBackendLegs]
    , check "resolve-target-spellings" $
        and
          [ resolveBackendTarget spelling == Right leg
          | (spelling, leg) <-
              [ ("jvm25", LegJVM), ("jvm", LegJVM)
              , ("clr10", LegCLR), ("clr", LegCLR)
              , ("wasmgc", LegWasmGC)
              , ("llvm-phaseB", LegLLVM), ("llvm", LegLLVM)
              , ("aarch64-apple-darwin", LegNCG), ("ncg", LegNCG)
              ]
          ]
    , check "triples-distinct" $
        length (nub (map backendLegTriple allBackendLegs)) == 5
    , check "managed-classification" $
        backendLegManaged LegJVM
          && backendLegManaged LegCLR
          && backendLegManaged LegWasmGC
          && not (backendLegManaged LegNCG)
          && not (backendLegManaged LegLLVM)
    , check "artifacts-pinned" $
        backendLegArtifact LegJVM == Right "jar"
          && backendLegArtifact LegCLR == Right "dll"
          && backendLegArtifact LegWasmGC == Right "wasm"
          && backendLegArtifact LegLLVM == Right "bc"
          && isLeft (backendLegArtifact LegNCG)
    , check "target-leg-roundtrip" $
        and [targetBackendLeg triple == leg | (leg, triple) <- [(LegJVM, TargetJvm), (LegCLR, TargetClr), (LegWasmGC, TargetWasmGc), (LegNCG, TargetNativeAarch64Darwin)]]
          && and [backendLegTarget leg == Right triple | (leg, triple) <- [(LegJVM, TargetJvm), (LegCLR, TargetClr), (LegWasmGC, TargetWasmGc), (LegNCG, TargetNativeAarch64Darwin)]]
    , check "validate-compatible-pairs" $
        and
          [ validateTargetProfile leg triple == Right ()
          | (leg, triple) <-
              [(LegJVM, TargetJvm), (LegCLR, TargetClr), (LegWasmGC, TargetWasmGc), (LegNCG, TargetNativeAarch64Darwin)]
          ]
    , check "jobs-valid-tokens" $
        parseJobsFlag "-j" == Right Nothing
          && parseJobsFlag "-j1" == Right (Just 1)
          && parseJobsFlag "-j8" == Right (Just 8)
          && parseJobsFlag "--jobs=16" == Right (Just 16)
    , check "manifest-deterministic" $
        renderBackendManifest [(LegWasmGC, "w"), (LegCLR, "c"), (LegJVM, "j")]
          == "clr  c\njvm  j\nwasmgc  w\n"
          && renderBackendManifest [(LegWasmGC, "w"), (LegCLR, "c"), (LegJVM, "j")]
            == renderBackendManifest [(LegJVM, "j"), (LegWasmGC, "w"), (LegCLR, "c")]
    , check "sort-legs-canonical" $
        sortBackendLegs [LegWasmGC, LegNCG, LegCLR, LegWasmGC] == [LegCLR, LegNCG, LegWasmGC]
    , check "refuse-unknown-backends" $
        all (refuses . parseBackendLeg) ["", "cuda", "JVM", "jvm ", "jvm25", "ncg\n"]
    , check "refuse-unknown-targets" $
        all (refuses . resolveBackendTarget) ["", "cuda", "JVM", "jvm25 ", "llvm-phaseC"]
    , check "refuse-llvm-bindist" $
        refuses (backendLegTarget LegLLVM)
    , check "refuse-incompatible-pairs" $
        all refuses
          [ validateTargetProfile LegJVM TargetClr
          , validateTargetProfile LegNCG TargetJvm
          , validateTargetProfile LegLLVM TargetJvm
          , validateTargetProfile LegCLR TargetNativeAarch64Darwin
          ]
    , check "refuse-jobs-tokens" $
        all
          (refuses . parseJobsFlag)
          ["-j0", "-j00", "-jabc", "-j4x", "--jobs=0", "--jobs=", "--jobs=abc", "--jobs", "-J4", ""]
    , check "refuse-huge-jobs-counts" $
        all
          (refuses . parseJobsFlag)
          ["-j99999999999999999999", "--jobs=18446744073709551617", "--jobs=99999999999999999999999999"]
    , check "benign-jobs-default" $
        parseJobsFlag "-j" == Right Nothing
          && parseBackendLeg "ncg" == Right LegNCG
    ]
  putStrLn ("key backend-legs " ++ show (length allBackendLegs))
  putStrLn ("unified-w183-settings: " ++ show (length (filter id results)) ++ "/" ++ show (length results) ++ " legs green")
  if and results then return () else exitFailure
"""


class SliceFilesPresent(unittest.TestCase):
    def test_deliverables_exist(self) -> None:
        self.assertTrue(SETTINGS.is_file(), "missing settings: " + str(SETTINGS))
        self.assertTrue(PIPELINE.is_file(), "missing pipeline: " + str(PIPELINE))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in ((SETTINGS, "UnifiedTargetSettings"), (PIPELINE, "UnifiedInTreePipeline")):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_new_identifiers_exported(self) -> None:
        settings = SETTINGS.read_text(encoding="utf-8")
        head, _, _ = settings.partition(" where")
        for ident in NEW_SETTINGS_IDENTIFIERS:
            self.assertIn(ident, head, "not exported: " + ident)
            self.assertIn(ident, settings, "not defined: " + ident)
        pipeline = PIPELINE.read_text(encoding="utf-8")
        head, _, _ = pipeline.partition(" where")
        for ident in NEW_PIPELINE_IDENTIFIERS:
            if ident == "sortMstgModules":
                self.assertIn(ident, pipeline, "not defined: " + ident)
            else:
                self.assertIn(ident, head, "not exported: " + ident)
                self.assertIn(ident, pipeline, "not defined: " + ident)

    def test_notes_defined_once_and_referenced(self) -> None:
        settings = SETTINGS.read_text(encoding="utf-8")
        for note in SETTINGS_NOTES:
            self.assertEqual(
                len(re.findall(r"-- Note \[" + re.escape(note) + r"\]", settings)), 1,
                "settings must define the Note exactly once: " + note)
            self.assertGreater(
                len(re.findall(r"See Note \[" + re.escape(note) + r"\]", settings)), 0,
                "settings must reference the Note: " + note)
        pipeline = PIPELINE.read_text(encoding="utf-8")
        for note in PIPELINE_NOTES:
            self.assertEqual(
                len(re.findall(r"-- Note \[" + re.escape(note) + r"\]", pipeline)), 1,
                "pipeline must define the Note exactly once: " + note)
            self.assertGreater(
                len(re.findall(r"See Note \[" + re.escape(note) + r"\]", pipeline)), 0,
                "pipeline must reference the Note: " + note)

    def test_no_partial_prelude_in_slice(self) -> None:
        for path in (SETTINGS, PIPELINE):
            clean = strip_noise(path.read_text(encoding="utf-8"))
            match = PARTIAL.search(clean)
            self.assertIsNone(match, "partial Prelude use in %s: %r" % (path.name, match.group(0) if match else ""))

    def test_slice_stays_subprocess_free(self) -> None:
        for path in (SETTINGS, PIPELINE):
            text = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token, text, "external split in %s: %s" % (path.name, token))

    def test_slice_adds_zero_new_lint_findings(self) -> None:
        current, _ = lint.lint_roots([SETTINGS, PIPELINE])
        baseline = []
        for path in (SETTINGS, PIPELINE):
            rel = str(path.relative_to(ROOT))
            proc = subprocess.run(
                ["git", "show", "HEAD:" + rel],
                cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=False, timeout=60)
            if proc.returncode != 0:
                continue
            with tempfile.NamedTemporaryFile(
                    suffix=".hs", delete=False) as handle:
                handle.write(proc.stdout)
                tmp = Path(handle.name)
            try:
                old, _ = lint.lint_roots([tmp])
            finally:
                tmp.unlink()
            baseline.extend((item["rule"], item["name"]) for item in old)
        self.assertEqual(
            sorted((item["rule"], item["name"]) for item in current),
            sorted(baseline),
            "slice must add zero new lint findings: %r" % (current,))


class PipelineWiring(unittest.TestCase):
    def test_link_canonicalizes_before_emitting(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("orderedTargets = sortLinkTargets targets", text)
        self.assertIn("orderedMods = sortMstgModules mods", text)
        self.assertIn("linkModules boundOpts orderedTargets [linked]", text)

    def test_strict_target_parser_shape(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("parseLinkTargetsStrict []", text)
        self.assertIn("duplicate link target", text)
        self.assertIn("sortLinkTargets expanded", text)

    def test_manifest_sorts_rows(self) -> None:
        text = strip_noise(PIPELINE.read_text(encoding="utf-8"))
        self.assertIn("renderInTreeManifest rows", text)
        self.assertIn("| (name, digest) <- sort rows", text)

    def test_jobs_spelling_matches_settings(self) -> None:
        pipeline = PIPELINE.read_text(encoding="utf-8")
        settings = SETTINGS.read_text(encoding="utf-8")
        self.assertIn('(want -j[-N]|--jobs=N)', pipeline)
        self.assertIn('(want -j[-N]|--jobs=N)', settings)
        self.assertIn("parseJobsFlag", pipeline)


class SettingsDispatchShape(unittest.TestCase):
    def test_five_legs_enumerated(self) -> None:
        text = strip_noise(SETTINGS.read_text(encoding="utf-8"))
        for ctor in ("LegCLR", "LegJVM", "LegLLVM", "LegNCG", "LegWasmGC"):
            self.assertIn(ctor, text, "missing leg: " + ctor)
        self.assertIn("allBackendLegs = [minBound .. maxBound]", text)

    def test_llvm_refuses_bindist(self) -> None:
        text = SETTINGS.read_text(encoding="utf-8")
        self.assertIn("LegLLVM ->\n    Left", text)

    def test_native_leg_refuses_artifact(self) -> None:
        text = SETTINGS.read_text(encoding="utf-8")
        self.assertIn("LegNCG ->\n    Left", text)


class JobsCountBounds(unittest.TestCase):
    """Regression triad for the -jN worker-count overflow refusal.

    Regression: the pre-fix accumulator folded decimal digits into a
    fixed-width ``Int``, so ``--jobs=18446744073709551617`` wrapped to
    ``1`` and was accepted as ``Just 1`` (likewise
    ``-j99999999999999999999``). The fixed parser folds into
    ``Integer`` and refuses anything outside ``1 .. maxBound :: Int``.
    Positive: small valid counts keep their exact meaning and both
    pipeline stages share one implementation, so valid tokens cannot
    be over-refused. Negative: the unbounded fold is gone and huge
    counts fail closed.
    """

    def test_regression_bounded_accumulation(self) -> None:
        text = SETTINGS.read_text(encoding="utf-8")
        self.assertIn("toInteger (maxBound :: Int)", text,
                      "jobs parser must bound counts by maxBound")
        self.assertIn("String -> Integer", text,
                      "jobs digits must fold in unbounded Integer")

    def test_positive_valid_counts_keep_exact_meaning(self) -> None:
        settings = SETTINGS.read_text(encoding="utf-8")
        self.assertIn("n >= 1 && n <= toInteger (maxBound :: Int)", settings)
        self.assertIn("Right (Just (fromInteger n))", settings)
        pipeline = PIPELINE.read_text(encoding="utf-8")
        self.assertRegex(pipeline, r"validateInTreeJobs\s*=\s*parseJobsFlag",
                         "pipeline must share the settings parser by construction")

    def test_negative_unbounded_fold_is_gone(self) -> None:
        text = strip_noise(SETTINGS.read_text(encoding="utf-8"))
        self.assertNotIn(
            "goJobs acc (c : rest) = goJobs (acc * 10 + fromEnum c - fromEnum '0') rest",
            text,
            "unbounded Int fold must not remain in the jobs parser")


REQUIRED_LEGS = (
    "regression-five-leg-type",
    "regression-jobs-validation",
    "regression-llvm-no-aliased-bindist",
    "parse-each-leg",
    "parse-roundtrip-names",
    "resolve-target-spellings",
    "triples-distinct",
    "managed-classification",
    "artifacts-pinned",
    "target-leg-roundtrip",
    "validate-compatible-pairs",
    "jobs-valid-tokens",
    "manifest-deterministic",
    "sort-legs-canonical",
    "refuse-unknown-backends",
    "refuse-unknown-targets",
    "refuse-llvm-bindist",
    "refuse-incompatible-pairs",
    "refuse-jobs-tokens",
    "refuse-huge-jobs-counts",
    "benign-jobs-default",
)


class SettingsBuildAndRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: settings run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="unified-w183-settings-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._obj.mkdir(parents=True, exist_ok=True)
        cls._exe = tmp / "unified-w183-settings-probe"
        harness = tmp / "W183ProbeMain.hs"
        harness.write_text(HARNESS_MAIN, encoding="utf-8")
        build = subprocess.run(
            [_ghc(), "--make", "-O1", *REQUIRED_GHC_FLAGS,
             "-inative-hs/mstg",
             str(harness),
             "-odir", str(cls._obj), "-hidir", str(cls._obj),
             "-o", str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=600)
        assert build.returncode == 0, (
            "ghc --make with strict flags failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._exe.is_file()
        first = subprocess.run(
            [str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        assert first.returncode == 0, (
            "probe failed:\n%s\n%s" % (first.stdout, first.stderr))
        cls.stdout_a = first.stdout
        second = subprocess.run(
            [str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=300)
        assert second.returncode == 0, (
            "second run failed:\n%s\n%s" % (second.stdout, second.stderr))
        cls.stdout_b = second.stdout

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [p for p in (ROOT / "native-hs" / "mstg").rglob("*")
                     if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [])

    def test_all_legs_green_with_final_tally(self) -> None:
        for leg in REQUIRED_LEGS:
            self.assertIn("ok - " + leg, self.stdout_a,
                          "missing leg marker: " + leg)
        match = re.search(
            r"unified-w183-settings: (\d+)/(\d+) legs green",
            self.stdout_a)
        self.assertIsNotNone(match, "missing final tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertEqual(int(match.group(1)), len(REQUIRED_LEGS))

    def test_golden_leg_count_reported(self) -> None:
        self.assertIn("key backend-legs 5", self.stdout_a)

    def test_two_runs_emit_identical_output(self) -> None:
        self.assertEqual(self.stdout_a, self.stdout_b)


if __name__ == "__main__":
    unittest.main()
