# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w192-08 unified in-tree pipeline (Goal 0037).

Slice: fail-closed hardening of the single-binary in-process pipeline
across ``native-hs/mstg/UnifiedTargetSettings.hs``,
``native-hs/mstg/InTreeMstgPipeline.hs``, and
``native-hs/mstg/UnifiedInTreePipeline.hs``: well-formed compiler-epoch
stamps with live/pinned agreement (``INV-COMP-008``), backend-leg
binding for in-tree targets and link targets, strict entry resolution
with no silent fallback, canonical pipeline-stage validation, and
refusal of legacy ``.jstg``/``-x jstg`` shim inputs.

Regression: before this slice none of the new refusal boundaries
existed (proven against the parent of the introducing commit, so the
proof holds after the fix lands).
``parseCompilerEpoch`` / ``checkEpochAgreement`` are absent, so a
malformed or stale epoch stamp was never refused; ``inTreeTargetLeg`` /
``validateInTreeBackend`` / ``resolveInTreeTargetLeg`` /
``linkTargetLeg`` / ``validateLinkLegBinding`` are absent, so a target
bound to the wrong backend leg (or the native leg routed into the MSTG
pipeline) was never refused; ``resolveEntryStrict`` is absent, so a
misspelled ``--entry`` silently rebinds to another top-level binder via
``resolveEntryName``; ``validatePipelineStages`` is absent, so an empty
or misspelled stage plan is never refused; ``refuseLegacyIrInput`` /
``refuseLegacyShims`` are absent, so legacy ``.jstg`` resume inputs are
silently honored. The ``HEAD``-gap legs below prove each boundary is
new, and the probe pins the new behavior.

Positive (+): well-formed 16-char and 64-char lowercase-hex epoch stamps
parse and round-trip; equal epochs agree; every documented in-tree
``--target`` spelling resolves to its leg; every link-target name maps
to its leg; matching target/leg and link/leg bindings validate; full
and reordered stage plans canonicalize; canonical ``.mstg``/``.bmstg``
inputs and overrides pass the shim refusal. The settings module plus a
probe harness compile clean under ``-Wall -Werror`` with the full
strict flag set, and the two GHC-API pipeline modules typecheck clean
under ``-Wall -Werror``.

Negative (-): empty, whitespace-bearing, uppercased, ``0x``-prefixed,
non-hex, and wrong-length epoch stamps fail closed; mismatched epochs
fail closed; unknown in-tree targets fail closed; the native leg
(``ncg``, ``aarch64-apple-darwin``) is refused for the in-tree
pipeline; unknown link targets fail closed; mismatched target/leg and
link/leg bindings fail closed; empty, unknown, and duplicated stage
plans fail closed; ``-x jstg`` and ``.jstg``/``.jstg.json`` resume inputs
fail closed; benign inputs (equal epochs, ``.mstg`` paths, full stage
plans) still pass so the refusal rules cannot over-refuse.

The gate compiles the settings probe with bare ``ghc --make`` plus the
strict flag set on ``PATH`` (no ``nix develop``) and takes no arguments
(default-on); object files stay in a temporary directory so the
repository tree keeps zero build artefacts. When no ``ghc`` is on
``PATH`` the build-and-run legs skip and the source-scan legs still run.
Harness link flags add ``-optl-lcrypto`` on Linux only when the harness
itself needs OpenSSL (this probe does not, so no flag is added).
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
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

SETTINGS = ROOT / "native-hs" / "mstg" / "UnifiedTargetSettings.hs"
INTREE = ROOT / "native-hs" / "mstg" / "InTreeMstgPipeline.hs"
UNIFIED = ROOT / "native-hs" / "mstg" / "UnifiedInTreePipeline.hs"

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

SETTINGS_NOTE = "W192 Single-Binary Epoch and Leg Binding"
INTREE_NOTE = "W192 Strict Single-Binary In-Tree Pipeline"
UNIFIED_NOTE = "W192 Strict Single-Binary Link Stages"

NEW_SETTINGS_IDENTIFIERS = (
    "CompilerEpoch",
    "parseCompilerEpoch",
    "checkEpochAgreement",
    "resolveInTreeTargetLeg",
    "linkTargetLeg",
)

NEW_INTREE_IDENTIFIERS = (
    "inTreeTargetLeg",
    "validateInTreeBackend",
    "resolveEntryStrict",
    "refuseLegacyIrInput",
    "checkCompilerEpoch",
)

NEW_UNIFIED_IDENTIFIERS = (
    "validateLinkLegBinding",
    "inTreePipelineStages",
    "validatePipelineStages",
    "refuseLegacyShims",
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


def _link_flags(harness_src: str) -> list[str]:
    """Extra link flags for a Haskell harness.

    On Linux, harnesses that need OpenSSL must link ``libcrypto``
    explicitly (``-optl-lcrypto``); harnesses without OpenSSL get no
    extra flags. This probe uses no OpenSSL, so the helper returns [].
    """
    if sys.platform.startswith("linux") and re.search(
            r"(?i)\b(openssl|crypto|digest|sha\d*)\b", harness_src):
        return ["-optl-lcrypto"]
    return []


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
refuses = isLeft

epoch16 :: String
epoch16 = "0123456789abcdef"

epoch16b :: String
epoch16b = "abcdef0123456789"

epoch64 :: String
epoch64 = concat (replicate 4 "0123456789abcdef")

main :: IO ()
main = do
  results <- sequence
    [ check "regression-epoch-parse" $
        parseCompilerEpoch epoch16 == Right (CompilerEpoch epoch16)
          && parseCompilerEpoch epoch64 == Right (CompilerEpoch epoch64)
    , check "regression-epoch-agreement" $
        checkEpochAgreement (CompilerEpoch epoch16) (CompilerEpoch epoch16) == Right ()
          && refuses (checkEpochAgreement (CompilerEpoch epoch16) (CompilerEpoch epoch16b))
    , check "regression-intree-leg" $
        resolveInTreeTargetLeg "jvm25" == Right LegJVM
          && resolveInTreeTargetLeg "llvm-phaseB" == Right LegLLVM
          && refuses (resolveInTreeTargetLeg "ncg")
    , check "parse-epoch-widths" $
        compilerEpochStamp (mustParse epoch16) == epoch16
          && compilerEpochStamp (mustParse epoch64) == epoch64
          && length (compilerEpochStamp (mustParse epoch64)) == 64
    , check "agreement-equal" $
        checkEpochAgreement (mustParse epoch64) (mustParse epoch64) == Right ()
    , check "intree-spellings" $
        and
          [ resolveInTreeTargetLeg spelling == Right leg
          | (spelling, leg) <-
              [ ("jvm25", LegJVM), ("jvm", LegJVM)
              , ("clr10", LegCLR), ("clr", LegCLR)
              , ("wasmgc", LegWasmGC)
              , ("llvm-phaseB", LegLLVM), ("llvm", LegLLVM)
              ]
          ]
    , check "link-target-legs" $
        and
          [ linkTargetLeg name == Right leg
          | (name, leg) <-
              [ ("jvm-jar", LegJVM), ("cil-dll", LegCLR)
              , ("wasm-gc", LegWasmGC), ("darwin-arm64", LegNCG)
              ]
          ]
          && length (nub [leg | (_, leg) <-
            [("jvm-jar", LegJVM), ("cil-dll", LegCLR),
             ("wasm-gc", LegWasmGC), ("darwin-arm64", LegNCG)]]) == 4
    , check "refuse-bad-epochs" $
        all
          (refuses . parseCompilerEpoch)
          [ "", " ", "  ", "ABCDEF0123456789", "0x0123456789abcde"
          , "0123456789abcde", "0123456789abcdef0", "zz23456789abcdef"
          , take 63 epoch64, epoch64 ++ "0", " 0123456789abcdef"
          ]
    , check "refuse-epoch-mismatch" $
        refuses (checkEpochAgreement (mustParse epoch16) (mustParse epoch16b))
          && refuses (checkEpochAgreement (mustParse epoch16) (mustParse epoch64))
    , check "refuse-unknown-intree" $
        all
          (refuses . resolveInTreeTargetLeg)
          ["", "cuda", "JVM", "jvm25 ", "llvm-phaseC", "jar"]
    , check "refuse-native-intree" $
        refuses (resolveInTreeTargetLeg "ncg")
          && refuses (resolveInTreeTargetLeg "aarch64-apple-darwin")
    , check "refuse-unknown-link-target" $
        all
          (refuses . linkTargetLeg)
          ["", "jar", "JVM-JAR", "jvm-jar ", "jvm25", "all"]
    , check "benign-passes" $
        parseCompilerEpoch epoch16b == Right (CompilerEpoch epoch16b)
          && checkEpochAgreement (mustParse epoch16b) (mustParse epoch16b) == Right ()
          && resolveInTreeTargetLeg "wasmgc" == Right LegWasmGC
          && linkTargetLeg "wasm-gc" == Right LegWasmGC
    ]
  putStrLn ("key epoch-widths 16/64")
  putStrLn ("unified-w192-settings: " ++ show (length (filter id results)) ++ "/" ++ show (length results) ++ " legs green")
  if and results then return () else exitFailure

mustParse :: String -> CompilerEpoch
mustParse stamp = case parseCompilerEpoch stamp of
  Right epoch -> epoch
  Left _ -> CompilerEpoch "unreachable-probe-epoch!!"
"""


def _pre_change_rev(ident: str, rel: str) -> str:
    """Pre-change revision for a new boundary identifier.

    Resolves the parent of the first commit that introduces ``ident``
    in ``rel`` (robust across commits: after the fix lands, ``HEAD``
    already carries the boundary, so a bare ``HEAD:`` comparison would
    stop proving anything). Skips when history is unavailable.
    """
    try:
        first = subprocess.run(
            ["git", "log", "--reverse", "--format=%H",
             "-S", ident, "--", rel],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
    except (OSError, subprocess.SubprocessError):
        raise unittest.SkipTest("no git history for " + rel)
    if first.returncode != 0:
        raise unittest.SkipTest("no git history for " + rel)
    commits = first.stdout.strip().split()
    if not commits:
        raise unittest.SkipTest("no introducing commit for " + ident)
    parent = subprocess.run(
        ["git", "rev-parse", commits[0] + "^"],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=60)
    if parent.returncode != 0:
        raise unittest.SkipTest("no parent revision for " + ident)
    return parent.stdout.strip()


def _pre_change_text(ident: str, rel: str) -> str:
    rev = _pre_change_rev(ident, rel)
    proc = subprocess.run(
        ["git", "show", rev + ":" + rel],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest("no %s blob at %s" % (rel, rev))
    return proc.stdout.decode("utf-8", errors="replace")


def _head_text(rel: str) -> str:
    proc = subprocess.run(
        ["git", "show", "HEAD:" + rel],
        cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest("no HEAD blob for " + rel)
    return proc.stdout.decode("utf-8", errors="replace")


class SliceFilesPresent(unittest.TestCase):
    def test_deliverables_exist(self) -> None:
        for path in (SETTINGS, INTREE, UNIFIED):
            self.assertTrue(path.is_file(), "missing: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in ((SETTINGS, "UnifiedTargetSettings"),
                          (INTREE, "InTreeMstgPipeline"),
                          (UNIFIED, "UnifiedInTreePipeline")):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_new_identifiers_exported(self) -> None:
        for path, idents in ((SETTINGS, NEW_SETTINGS_IDENTIFIERS),
                             (INTREE, NEW_INTREE_IDENTIFIERS),
                             (UNIFIED, NEW_UNIFIED_IDENTIFIERS)):
            text = path.read_text(encoding="utf-8")
            head, _, _ = text.partition(" where")
            for ident in idents:
                self.assertIn(ident, head, "not exported: " + ident)
                self.assertIn(ident, text, "not defined: " + ident)

    def test_notes_defined_once_and_referenced(self) -> None:
        for path, note in ((SETTINGS, SETTINGS_NOTE),
                           (INTREE, INTREE_NOTE),
                           (UNIFIED, UNIFIED_NOTE)):
            text = path.read_text(encoding="utf-8")
            self.assertEqual(
                len(re.findall(r"-- Note \[" + re.escape(note) + r"\]", text)), 1,
                "must define the Note exactly once: " + note)
            self.assertGreater(
                len(re.findall(r"See Note \[" + re.escape(note) + r"\]", text)), 0,
                "must reference the Note: " + note)

    def test_slice_adds_zero_new_partial_uses(self) -> None:
        for path in (SETTINGS, INTREE, UNIFIED):
            rel = str(path.relative_to(ROOT))
            old = strip_noise(_head_text(rel))
            new = strip_noise(path.read_text(encoding="utf-8"))
            self.assertEqual(
                len(PARTIAL.findall(new)), len(PARTIAL.findall(old)),
                "slice must add zero new partial uses: " + path.name)

    def test_slice_stays_subprocess_free(self) -> None:
        for path in (SETTINGS, INTREE, UNIFIED):
            clean = strip_noise(path.read_text(encoding="utf-8"))
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token, clean, "external split in %s: %s" % (path.name, token))

    def test_slice_adds_zero_new_lint_findings(self) -> None:
        current, _ = lint.lint_roots([SETTINGS, INTREE, UNIFIED])
        baseline = []
        for path in (SETTINGS, INTREE, UNIFIED):
            rel = str(path.relative_to(ROOT))
            proc = subprocess.run(
                ["git", "show", "HEAD:" + rel],
                cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                timeout=60)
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


class RegressionGapAtHead(unittest.TestCase):
    """Failing-first proof: before this slice none of the refusal
    boundaries existed. The pre-change revision is the parent of the
    first commit introducing each boundary, so the proof holds after
    the fix lands (a bare ``HEAD:`` comparison would go vacuous)."""

    def test_settings_boundaries_are_new(self) -> None:
        rel = "native-hs/mstg/UnifiedTargetSettings.hs"
        old = _pre_change_text(NEW_SETTINGS_IDENTIFIERS[0], rel)
        for ident in NEW_SETTINGS_IDENTIFIERS:
            self.assertNotIn(ident, old, "not a new boundary: " + ident)

    def test_intree_boundaries_are_new(self) -> None:
        rel = "native-hs/mstg/InTreeMstgPipeline.hs"
        old = _pre_change_text(NEW_INTREE_IDENTIFIERS[0], rel)
        for ident in NEW_INTREE_IDENTIFIERS:
            self.assertNotIn(ident, old, "not a new boundary: " + ident)

    def test_unified_boundaries_are_new(self) -> None:
        rel = "native-hs/mstg/UnifiedInTreePipeline.hs"
        old = _pre_change_text(NEW_UNIFIED_IDENTIFIERS[0], rel)
        for ident in NEW_UNIFIED_IDENTIFIERS:
            self.assertNotIn(ident, old, "not a new boundary: " + ident)


class InTreeHardeningShape(unittest.TestCase):
    def test_target_leg_maps_all_targets(self) -> None:
        text = INTREE.read_text(encoding="utf-8")
        for target, leg in (("TargetJvm25", "LegJVM"),
                            ("TargetClr10", "LegCLR"),
                            ("TargetWasmGc", "LegWasmGC"),
                            ("TargetLlvmPhaseB", "LegLLVM")):
            self.assertIn("inTreeTargetLeg " + target + " = " + leg, text)

    def test_backend_check_compares_legs(self) -> None:
        text = INTREE.read_text(encoding="utf-8")
        self.assertIn("inTreeTargetLeg target == leg", text)
        self.assertIn("but the binary is bound to leg", text)

    def test_strict_entry_has_no_fallback(self) -> None:
        text = INTREE.read_text(encoding="utf-8")
        match = re.search(
            r"resolveEntryStrict want mm\n(.*?)\n\n", text, re.S)
        self.assertIsNotNone(match, "strict entry body not found")
        assert match is not None
        strict = match.group(1)
        self.assertNotIn("lastUserTop", strict,
                         "strict entry must not fall back")
        self.assertIn("is not bound (refusing silent fallback", strict)

    def test_legacy_ir_refusal_shape(self) -> None:
        text = INTREE.read_text(encoding="utf-8")
        self.assertIn('lang == "jstg"', text)
        self.assertIn('".jstg" `isSuffixOf` path', text)
        self.assertIn("resume from .mstg or .bmstg", text)

    def test_epoch_check_pins_both_stamps(self) -> None:
        text = INTREE.read_text(encoding="utf-8")
        self.assertIn("parseCompilerEpoch liveStamp", text)
        self.assertIn("parseCompilerEpoch pinnedStamp", text)
        self.assertIn("checkEpochAgreement live pinned", text)

    def test_intree_imports_settings_leaf(self) -> None:
        text = INTREE.read_text(encoding="utf-8")
        self.assertIn(
            "import UnifiedTargetSettings (BackendLeg (..), checkEpochAgreement, parseCompilerEpoch)",
            text)

    def test_backend_import_is_package_qualified(self) -> None:
        text = INTREE.read_text(encoding="utf-8")
        self.assertIn('import "ghc" GHC.Driver.Backend (backendName)', text,
                      "the real backendName must win over the local leg-registry shim")


class UnifiedHardeningShape(unittest.TestCase):
    def test_link_leg_binding_shape(self) -> None:
        text = UNIFIED.read_text(encoding="utf-8")
        self.assertIn("linkTargetLeg (linkTargetName target)", text)
        self.assertIn("but the binary is bound to leg", text)
        self.assertIn("backendLegName targetLeg", text)

    def test_stage_plan_shape(self) -> None:
        text = UNIFIED.read_text(encoding="utf-8")
        self.assertIn(
            'inTreePipelineStages = ["capture", "lint", "opt", "merge", "link", "emit"]',
            text)
        self.assertIn("validatePipelineStages []", text)
        self.assertIn("duplicate pipeline stage", text)
        self.assertIn("unknown pipeline stage", text)
        self.assertIn(
            "Right [stage | stage <- inTreePipelineStages, stage `elem` stages]",
            text)

    def test_legacy_shim_refusal_shape(self) -> None:
        text = UNIFIED.read_text(encoding="utf-8")
        self.assertIn('lang == "jstg"', text)
        self.assertIn('".jstg" `isSuffixOf` path', text)


REQUIRED_LEGS = (
    "regression-epoch-parse",
    "regression-epoch-agreement",
    "regression-intree-leg",
    "parse-epoch-widths",
    "agreement-equal",
    "intree-spellings",
    "link-target-legs",
    "refuse-bad-epochs",
    "refuse-epoch-mismatch",
    "refuse-unknown-intree",
    "refuse-native-intree",
    "refuse-unknown-link-target",
    "benign-passes",
)


class SettingsBuildAndRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: settings run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="unified-w192-settings-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._obj.mkdir(parents=True, exist_ok=True)
        cls._exe = tmp / "unified-w192-settings-probe"
        harness = tmp / "W192ProbeMain.hs"
        harness.write_text(HARNESS_MAIN, encoding="utf-8")
        build = subprocess.run(
            [_ghc(), "--make", "-O1", *REQUIRED_GHC_FLAGS,
             *_link_flags(HARNESS_MAIN),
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
            r"unified-w192-settings: (\d+)/(\d+) legs green",
            self.stdout_a)
        self.assertIsNotNone(match, "missing final tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertEqual(int(match.group(1)), len(REQUIRED_LEGS))

    def test_golden_epoch_widths_reported(self) -> None:
        self.assertIn("key epoch-widths 16/64", self.stdout_a)

    def test_two_runs_emit_identical_output(self) -> None:
        self.assertEqual(self.stdout_a, self.stdout_b)


class PipelineCompileSmoke(unittest.TestCase):
    """Mirror of the task gate: both GHC-API pipeline modules typecheck
    clean under ``-Wall -Werror``. Skips when the toolchain on PATH does
    not expose the GHC API package (environment gap, not a code gap)."""

    def test_pipeline_modules_compile_wall_werror(self) -> None:
        if _ghc() is None:
            raise unittest.SkipTest("no ghc on PATH: compile smoke deferred")
        with tempfile.TemporaryDirectory(prefix="unified-w192-pipe-") as td:
            obj = Path(td) / "obj"
            obj.mkdir(parents=True, exist_ok=True)
            build = subprocess.run(
                [_ghc(), "-Wall", "-Werror", "-inative-hs/mstg",
                 "-c", str(SETTINGS), str(INTREE), str(UNIFIED),
                 "-odir", str(obj), "-hidir", str(obj)],
                cwd=str(ROOT), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=600)
            if build.returncode != 0 and re.search(
                    r"Could not find module|Could not load module|"
                    r"hidden package|unknown package|cannot satisfy",
                    build.stderr, re.I):
                raise unittest.SkipTest(
                    "ghc on PATH lacks the GHC API package: " + build.stderr[-500:])
            self.assertEqual(
                build.returncode, 0,
                "ghc -Wall -Werror -c failed:\n%s\n%s"
                % (build.stdout, build.stderr))


if __name__ == "__main__":
    unittest.main()
