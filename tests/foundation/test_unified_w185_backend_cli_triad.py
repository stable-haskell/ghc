# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified-ghc single-binary backend CLI (w185-13).

Slice: Goal 0037 unified ``ghc`` flag and 5-backend link validation across
``native-hs/mstg/UnifiedCliFlags.hs``,
``native-hs/mstg/UnifiedMultiTargetLink.hs``, and
``native-hs/mstg/UnifiedBackendPipeline.hs``: refuse conflicting backend
switches, duplicate/empty target spellings, and missing link inputs while
keeping deterministic dispatch across all 5 backends.

Regression: before this slice the unified parser had no backend selection
at all: ``--backend=jvm`` and ``--target=jvm25`` died as ``unknown flag``,
a repeated ``--backend`` silently kept the last value, and any duplicate
or empty target spelling flowed into the link unchecked. After the slice
the switches parse, conflicts refuse with the new fail-closed
diagnostics, and the strict multi-target validators canonicalize every
request into deterministic emission order.

Positive (+): every canonical ``--backend`` name parses, every
documented ``--target`` spelling resolves to its leg, compatible
backend/target pairs validate, accepted targets canonicalize to sorted
order, every ``--backend`` name and ``--target`` spelling dispatches
through the 5-leg registry in canonical order, the dispatch manifest
renders byte-identically under permutation, link requests expand
``all`` and sort canonically, link inputs pass through, manifests stay
sorted, per-leg spelling/artifact bindings round-trip, and the
boot-``.jar`` strict-verification gate still passes. The owned modules
plus a probe harness compile clean under ``-Wall -Werror`` with the
full strict flag set.

Negative (-): unknown, empty, uppercased, and suffixed backend names
fail closed; unknown and empty target spellings fail closed;
backend-vs-backend, backend-vs-target, and duplicate/alias target pairs
(including missing operands) fail closed; missing, empty, unknown, and
duplicated link-target requests fail closed; input-less links fail
closed; missing, empty, unknown, and duplicated dispatch requests fail
closed; the native leg still has no in-tree artifact and unverified
``java`` argv shapes still fail; benign repeats, compatible pairs, and
empty selections still pass so the refusal rules cannot over-refuse.

The gate builds with bare ``ghc --make`` plus the strict flag set over
a ``git archive HEAD`` overlay (worktree-owned files on top, so the
sparse checkout still exercises the real code) and takes no arguments
(default-on); object files stay in a temporary directory so the
repository tree keeps zero build artefacts. When no ``ghc`` is on
``PATH`` the build-and-run legs skip and the source-scan legs still run.
"""

from __future__ import annotations

import hashlib
import io
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"
CLI = MSTG / "UnifiedCliFlags.hs"
LINK = MSTG / "UnifiedMultiTargetLink.hs"
PIPELINE = MSTG / "UnifiedBackendPipeline.hs"
REGISTRY = MSTG / "GHC" / "Driver" / "Backend.hs"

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

# NOTE: the probe builds with -O0, not -O1. The 65-module link closure
# takes over 20 minutes to codegen at -O1; -O0 keeps every strict
# warning above while building in minutes, and the exercised code is
# pure so optimization cannot change leg verdicts.
PROBE_OPT_FLAG = "-O0"

CLI_NOTE = "W185 Unified Backend CLI"
LINK_NOTE = "W185 Strict Multi-Target Link"
PIPELINE_NOTE = "W185 Unified Backend Dispatch"

NEW_CLI_IDENTIFIERS = (
    "knownBackendNames",
    "parseBackendName",
    "resolveTargetBackend",
    "validateBackendTargets",
)

NEW_LINK_IDENTIFIERS = (
    "sortLinkTargets",
    "parseLinkTargetsStrict",
    "validateLinkInputs",
)

NEW_PIPELINE_IDENTIFIERS = (
    "sortUnifiedBackends",
    "parseBackendTargetsStrict",
    "renderBackendDispatch",
)

BACKEND_NAMES = ("clr", "jvm", "llvm", "ncg", "wasmgc")

TARGET_SPELLINGS = (
    "jvm25",
    "jvm",
    "clr10",
    "clr",
    "wasmgc",
    "llvm-phaseB",
    "llvm",
    "aarch64-apple-darwin",
    "ncg",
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
    found = shutil.which("ghc")
    if found is not None:
        return found
    cand = Path.home() / ".ghcup" / "bin" / "ghc"
    # job-1646: is_file() raises PermissionError when a candidate's
    # parent dir is unreadable; fail closed to the PATH result.
    try:
        if cand.is_file():
            return str(cand)
    except OSError:
        pass
    return None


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

import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GHC.Driver.Backend (UnifiedBackend (..), allBackends)
import MstgAst (MstgModule (..))
import UnifiedBackendPipeline
import UnifiedCliFlags
import UnifiedMultiTargetLink

check :: String -> Bool -> IO Bool
check name True = putStrLn ("ok - " ++ name) >> return True
check name False = hPutStrLn stderr ("FAIL - " ++ name) >> return False

refuses :: Either String a -> Bool
refuses result = case result of
  Left _ -> True
  Right _ -> False

emptyMod :: MstgModule
emptyMod =
  MstgModule
    { mstgUnit = "u"
    , mstgName = "M"
    , mstgTarget = "t"
    , mstgJstgVersion = "3.0"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems = []
    }

main :: IO ()
main = do
  results <- sequence
    [ check "regression-backend-switch-accepted" $
        case parseCliFlags ["--backend=jvm"] of
          Right flags -> flagBackend flags == Just "jvm"
          Left _ -> False
    , check "regression-target-switch-accepted" $
        case parseCliFlags ["--target=jvm25"] of
          Right flags -> flagTargets flags == ["jvm25"]
          Left _ -> False
    , check "regression-conflicts-refused" $
        refuses (parseCliFlags ["--backend=jvm", "--backend=clr"])
          && refuses (parseCliFlags ["--backend=jvm", "--target=clr10"])
          && refuses (parseLinkTargetsStrict [])
          && refuses (parseLinkTargetsStrict ["jvm-jar", "jvm-jar"])
    , check "parse-each-backend" $
        map parseBackendName ["clr", "jvm", "llvm", "ncg", "wasmgc"]
          == map Right ["clr", "jvm", "llvm", "ncg", "wasmgc"]
    , check "known-names-pinned" $
        knownBackendNames == ["clr", "jvm", "llvm", "ncg", "wasmgc"]
    , check "resolve-target-spellings" $
        and
          [ resolveTargetBackend spelling == Right leg
          | (spelling, leg) <-
              [ ("jvm25", "jvm"), ("jvm", "jvm")
              , ("clr10", "clr"), ("clr", "clr")
              , ("wasmgc", "wasmgc")
              , ("llvm-phaseB", "llvm"), ("llvm", "llvm")
              , ("aarch64-apple-darwin", "ncg"), ("ncg", "ncg")
              ]
          ]
    , check "validate-compatible-pairs" $
        validateBackendTargets (Just "jvm") ["jvm25"] == Right ["jvm25"]
          && validateBackendTargets (Just "llvm") ["llvm-phaseB"]
            == Right ["llvm-phaseB"]
          && validateBackendTargets Nothing [] == Right []
    , check "validate-canonical-order" $
        validateBackendTargets Nothing ["wasmgc", "jvm25", "clr10"]
          == Right ["clr10", "jvm25", "wasmgc"]
    , check "dispatch-strict-canonical" $
        parseBackendTargetsStrict ["wasmgc", "jvm", "clr"]
          == Right [BackendCLR, BackendJVM, BackendWasmGC]
          && parseBackendTargetsStrict ["jvm25", "clr10"]
            == Right [BackendCLR, BackendJVM]
    , check "dispatch-render-deterministic" $
        renderBackendDispatch [BackendWasmGC, BackendJVM]
          == renderBackendDispatch [BackendJVM, BackendWasmGC]
          && renderBackendDispatch allBackends
            == "clr  clr-unknown-net10  dll\njvm  jvm-unknown-java25  jar\nllvm  llvm-bitcode  bc\nncg  aarch64-apple-darwin  native\nwasmgc  wasm32-wasi-wasmgc  wasm\n"
    , check "link-strict-canonical" $
        parseLinkTargetsStrict ["all"] == Right allLinkTargets
          && parseLinkTargetsStrict ["wasm-gc", "jvm-jar"]
            == Right [LinkJvmJar, LinkWasmGc]
          && sortLinkTargets [LinkDarwinMachO, LinkJvmJar, LinkDarwinMachO]
            == [LinkJvmJar, LinkDarwinMachO]
    , check "link-inputs-passthrough" $
        case validateLinkInputs [emptyMod] of
          Right [got] -> mstgName got == "M"
          _ -> False
    , check "manifest-sorted" $
        let first = LinkArtifact LinkJvmJar "b-jvm-jar.jar" (BSC.pack "bb") []
            second = LinkArtifact LinkCilDll "a-cil-dll.dll" (BSC.pack "a") []
        in linkManifest [first, second] == linkManifest [second, first]
            && length (lines (linkManifest [first, second])) == 2
    , check "spelling-artifact-binding" $
        map backendTargetSpelling allBackends
          == ["clr10", "jvm25", "llvm-phaseB", "ncg", "wasmgc"]
          && and
            [ targetSpellingBackend spelling == Right leg
            | (spelling, leg) <-
                [ ("clr10", BackendCLR)
                , ("jvm25", BackendJVM)
                , ("llvm-phaseB", BackendLLVM)
                , ("ncg", BackendNCG)
                , ("wasmgc", BackendWasmGC)
                ]
            ]
          && backendEmitArtifact BackendJVM == Right "jar"
          && backendEmitArtifact BackendCLR == Right "dll"
          && backendEmitArtifact BackendWasmGC == Right "wasm"
          && backendEmitArtifact BackendLLVM == Right "bc"
    , check "verify-gate-intact" $
        checkVerifyArgv ["-Xverify:all"] == Right ()
    , check "refuse-unknown-backends" $
        all
          (refuses . parseBackendName)
          ["", "cuda", "JVM", "jvm ", "jvm25", "ncg\n"]
    , check "refuse-unknown-targets" $
        all
          (refuses . resolveTargetBackend)
          ["", "cuda", "JVM", "jvm25 ", "llvm-phaseC"]
    , check "refuse-cli-target-dups" $
        refuses (parseCliFlags ["--target=jvm25", "--target=jvm25"])
          && refuses (parseCliFlags ["--target=jvm", "--target=jvm25"])
          && refuses (parseCliFlags ["--target="])
          && refuses (parseCliFlags ["--backend"])
          && refuses (parseCliFlags ["--target"])
          && refuses (parseCliFlags ["--backend="])
          && refuses (parseCliFlags ["--backend", "jvm", "--backend", "clr"])
    , check "refuse-link-requests" $
        refuses (parseLinkTargetsStrict [])
          && refuses (parseLinkTargetsStrict [""])
          && refuses (parseLinkTargetsStrict ["elf"])
          && refuses (parseLinkTargetsStrict ["jvm-jar", "jvm-jar"])
          && refuses (parseLinkTargetsStrict ["all", "jvm-jar"])
    , check "refuse-link-inputs" $
        refuses (validateLinkInputs [])
    , check "refuse-pipeline-requests" $
        refuses (parseBackendTargetsStrict [])
          && refuses (parseBackendTargetsStrict [""])
          && refuses (parseBackendTargetsStrict ["cuda"])
          && refuses (parseBackendTargetsStrict ["jvm", "jvm"])
          && refuses (parseBackendTargetsStrict ["jvm", "jvm25"])
    , check "refuse-native-artifact-unverified" $
        refuses (backendEmitArtifact BackendNCG)
          && refuses (checkVerifyArgv [])
          && refuses (checkVerifyArgv ["-Xverify:none"])
          && refuses (checkVerifyArgv ["-Xverify:all", "-Xverify:none"])
    , check "benign-selections" $
        ( case parseCliFlags ["--backend", "jvm", "--backend", "jvm"] of
            Right flags -> flagBackend flags == Just "jvm"
            Left _ -> False
        )
          && ( case parseCliFlags ["--backend=jvm", "--target=jvm25"] of
                Right flags ->
                  flagBackend flags == Just "jvm"
                    && flagTargets flags == ["jvm25"]
                Left _ -> False
             )
          && ( case parseCliFlags [] of
                Right flags ->
                  flagBackend flags == Nothing && flagTargets flags == []
                Left _ -> False
             )
    ]
  putStrLn ("key backends " ++ show (length allBackends))
  putStrLn
    ( "unified-w185-backend-cli: " ++ show (length (filter id results))
        ++ "/"
        ++ show (length results)
        ++ " legs green"
    )
  if and results then return () else exitFailure
"""


def _run(argv, cwd, timeout=120):
    return subprocess.run(
        argv, cwd=str(cwd), capture_output=True, text=True, timeout=timeout)


def _fingerprint(ghc: str) -> str:
    """Source hash keying the cached probe binary to its inputs."""
    probe = hashlib.sha256()
    for path in (CLI, LINK, PIPELINE, REGISTRY):
        probe.update(path.read_bytes())
    probe.update(HARNESS_MAIN.encode("utf-8"))
    probe.update(PROBE_OPT_FLAG.encode("utf-8"))
    probe.update("\x00".join(REQUIRED_GHC_FLAGS).encode("utf-8"))
    head = _run(["git", "rev-parse", "HEAD"], cwd=ROOT, timeout=60)
    probe.update(head.stdout.encode("utf-8"))
    ver = _run([ghc, "--version"], cwd=ROOT, timeout=60)
    probe.update(ver.stdout.encode("utf-8"))
    return probe.hexdigest()[:16]


class SliceFilesPresent(unittest.TestCase):
    def test_deliverables_exist(self) -> None:
        for path in (CLI, LINK, PIPELINE):
            self.assertTrue(path.is_file(), "missing deliverable: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in (
            (CLI, "UnifiedCliFlags"),
            (LINK, "UnifiedMultiTargetLink"),
            (PIPELINE, "UnifiedBackendPipeline"),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))

    def test_new_identifiers_exported(self) -> None:
        for path, idents in (
            (CLI, NEW_CLI_IDENTIFIERS),
            (LINK, NEW_LINK_IDENTIFIERS),
            (PIPELINE, NEW_PIPELINE_IDENTIFIERS),
        ):
            text = path.read_text(encoding="utf-8")
            head, _, _ = text.partition(" where")
            for ident in idents:
                self.assertIn(ident, head, "not exported: " + ident)
                self.assertIn(ident, text, "not defined: " + ident)

    def test_notes_defined_once_and_referenced(self) -> None:
        for path, note in (
            (CLI, CLI_NOTE),
            (LINK, LINK_NOTE),
            (PIPELINE, PIPELINE_NOTE),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertEqual(
                len(re.findall(r"-- Note \[" + re.escape(note) + r"\]", text)),
                1,
                "slice must define the Note exactly once: " + note,
            )
            self.assertGreater(
                len(re.findall(r"See Note \[" + re.escape(note) + r"\]", text)),
                0,
                "slice must reference the Note: " + note,
            )

    def test_no_partial_prelude_in_slice(self) -> None:
        for path in (CLI, LINK, PIPELINE):
            clean = strip_noise(path.read_text(encoding="utf-8"))
            match = PARTIAL.search(clean)
            self.assertIsNone(
                match,
                "partial Prelude use in %s: %r" % (path.name, match.group(0) if match else ""),
            )

    def test_slice_stays_subprocess_free(self) -> None:
        for path in (CLI, LINK, PIPELINE):
            text = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(
                    token, text, "external split in %s: %s" % (path.name, token))

    def test_slice_adds_zero_new_lint_findings(self) -> None:
        current, _ = lint.lint_roots([CLI, LINK, PIPELINE])
        baseline = []
        for path in (CLI, LINK, PIPELINE):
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


class CliShape(unittest.TestCase):
    def test_backend_fields_present(self) -> None:
        text = CLI.read_text(encoding="utf-8")
        self.assertIn("flagBackend :: Maybe String", text)
        self.assertIn("flagTargets :: [String]", text)
        self.assertIn("flagBackend = Nothing", text)
        self.assertIn("flagTargets = []", text)

    def test_backend_arms_present(self) -> None:
        text = CLI.read_text(encoding="utf-8")
        self.assertIn('("--backend" : val : rest)', text)
        self.assertIn('("--target" : val : rest)', text)
        self.assertIn('"--backend=" `isPrefixOf` arg', text)
        self.assertIn('"--target=" `isPrefixOf` arg', text)
        self.assertIn("validateBackendTargets (flagBackend acc)", text)

    def test_conflict_diagnostics_pinned(self) -> None:
        text = CLI.read_text(encoding="utf-8")
        self.assertIn("conflicting --backend switches", text)
        self.assertIn("conflicting --backend '", text)
        self.assertIn("duplicate --target for backend", text)

    def test_cli_mirrors_registry_spellings(self) -> None:
        cli = CLI.read_text(encoding="utf-8")
        reg = REGISTRY.read_text(encoding="utf-8")
        for name in BACKEND_NAMES:
            self.assertIn('"' + name + '"', cli, "missing backend: " + name)
            self.assertIn('"' + name + '"', reg, "registry drift: " + name)
        for spelling in TARGET_SPELLINGS:
            self.assertIn('"' + spelling + '"', cli, "missing target: " + spelling)
            self.assertIn('"' + spelling + '"', reg, "registry drift: " + spelling)


class LinkShape(unittest.TestCase):
    def test_strict_request_shape(self) -> None:
        text = LINK.read_text(encoding="utf-8")
        self.assertIn("parseLinkTargetsStrict []", text)
        self.assertIn("duplicate link target", text)
        self.assertIn("missing link targets", text)
        self.assertIn("missing link inputs", text)

    def test_link_canonicalizes_before_emitting(self) -> None:
        text = LINK.read_text(encoding="utf-8")
        self.assertIn("validateLinkInputs mms", text)
        self.assertIn("sortLinkTargets targets", text)

    def test_four_legs_still_pinned(self) -> None:
        text = strip_noise(LINK.read_text(encoding="utf-8"))
        for ctor in ("LinkJvmJar", "LinkCilDll", "LinkWasmGc", "LinkDarwinMachO"):
            self.assertIn(ctor, text, "missing leg: " + ctor)
        self.assertIn("allLinkTargets = [minBound .. maxBound]", text)


class PipelineShape(unittest.TestCase):
    def test_dispatch_request_shape(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("parseBackendTargetsStrict []", text)
        self.assertIn("duplicate backend", text)
        self.assertIn("missing backends", text)
        self.assertIn("| leg <- sortUnifiedBackends legs", text)

    def test_five_legs_dispatched(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        for ctor in ("BackendCLR", "BackendJVM", "BackendLLVM", "BackendNCG", "BackendWasmGC"):
            self.assertIn(ctor, text, "missing leg: " + ctor)
        self.assertIn('Left _err -> "native"', text)

    def test_native_leg_refusal_preserved(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("backendEmitArtifact BackendNCG", text)
        self.assertIn("has no in-tree MSTG emission artifact", text)


REQUIRED_LEGS = (
    "regression-backend-switch-accepted",
    "regression-target-switch-accepted",
    "regression-conflicts-refused",
    "parse-each-backend",
    "known-names-pinned",
    "resolve-target-spellings",
    "validate-compatible-pairs",
    "validate-canonical-order",
    "dispatch-strict-canonical",
    "dispatch-render-deterministic",
    "link-strict-canonical",
    "link-inputs-passthrough",
    "manifest-sorted",
    "spelling-artifact-binding",
    "verify-gate-intact",
    "refuse-unknown-backends",
    "refuse-unknown-targets",
    "refuse-cli-target-dups",
    "refuse-link-requests",
    "refuse-link-inputs",
    "refuse-pipeline-requests",
    "refuse-native-artifact-unverified",
    "benign-selections",
)

_OVERLAY_DIRS = (
    "mstg", "driver", "codegen", "clr", "jstg",
    "wasmgc", "llvm", "declscc", "ghcd", "frontend-tools",
)


class BuildAndRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no ghc on PATH: probe run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="unified-w185-backend-cli-")
        tmp = Path(cls._tmp.name)
        cached = (Path(tempfile.gettempdir()) / "w185-backend-cli"
                  / _fingerprint(ghc) / "w185-probe")
        if cached.is_file():
            cls._exe = cached
        else:
            overlay = tmp / "overlay"
            # Binary-safe HEAD snapshot of native-hs (the sparse
            # checkout lacks sibling dirs the link closure needs);
            # the three owned files are then overwritten with the
            # worktree versions so the probe exercises the real
            # edited code.
            proc = subprocess.run(
                ["git", "archive", "HEAD", "native-hs"],
                cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                timeout=180)
            assert proc.returncode == 0, "git archive failed"
            with tarfile.open(fileobj=io.BytesIO(proc.stdout)) as tar:
                tar.extractall(overlay)
            for name in (
                "UnifiedCliFlags.hs",
                "UnifiedMultiTargetLink.hs",
                "UnifiedBackendPipeline.hs",
            ):
                shutil.copy(str(MSTG / name), str(overlay / "native-hs" / "mstg" / name))
            cls._obj = tmp / "obj"
            cls._obj.mkdir(parents=True, exist_ok=True)
            exe = tmp / "bin" / "w185-probe"
            exe.parent.mkdir(parents=True, exist_ok=True)
            harness = tmp / "W185ProbeMain.hs"
            harness.write_text(HARNESS_MAIN, encoding="utf-8")
            incs = ["-i" + str(overlay / "native-hs" / d) for d in _OVERLAY_DIRS]
            build = _run(
                [ghc, "--make", PROBE_OPT_FLAG, *REQUIRED_GHC_FLAGS,
                 *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
                 *incs,
                 str(harness),
                 "-odir", str(cls._obj), "-hidir", str(cls._obj),
                 "-o", str(exe)],
                cwd=ROOT, timeout=2400)
            assert build.returncode == 0, (
                "ghc --make with strict flags failed:\n%s\n%s"
                % (build.stdout[-3000:], build.stderr[-3000:]))
            assert exe.is_file()
            cached.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy(str(exe), str(cached))
            cls._exe = cached
        first = _run([str(cls._exe)], cwd=ROOT, timeout=300)
        assert first.returncode == 0, (
            "probe failed:\n%s\n%s" % (first.stdout, first.stderr))
        cls.stdout_a = first.stdout
        second = _run([str(cls._exe)], cwd=ROOT, timeout=300)
        assert second.returncode == 0, (
            "second run failed:\n%s\n%s" % (second.stdout, second.stderr))
        cls.stdout_b = second.stdout

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [p for p in MSTG.rglob("*")
                     if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [])

    def test_all_legs_green_with_final_tally(self) -> None:
        for leg in REQUIRED_LEGS:
            self.assertIn("ok - " + leg, self.stdout_a,
                          "missing leg marker: " + leg)
        match = re.search(
            r"unified-w185-backend-cli: (\d+)/(\d+) legs green",
            self.stdout_a)
        self.assertIsNotNone(match, "missing final tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertEqual(int(match.group(1)), len(REQUIRED_LEGS))

    def test_golden_leg_count_reported(self) -> None:
        self.assertIn("key backends 5", self.stdout_a)

    def test_two_runs_emit_identical_output(self) -> None:
        self.assertEqual(self.stdout_a, self.stdout_b)


if __name__ == "__main__":
    unittest.main()

