# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified-ghc single-binary CLI backend cutover (w190-11).

Slice: Goal 0037 ``GHC.Driver.Backend`` CLI flag parsing, multi-backend
dispatch (``-fasm``, ``-fllvm``, ``-fjvm``, ``-fclr``, ``-fwasmgc``), and
mutually exclusive ``--daemon`` / ``--lsp`` / ``--dap`` / ``--mcp``
validation across ``native-hs/mstg/UnifiedCliFlags.hs``,
``native-hs/mstg/UnifiedBackendPipeline.hs``, and
``native-hs/mstg/UnifiedHadrianBackendCheck.hs``.

Regression: before this slice the unified parser died on every ``-f``
backend switch (``-fasm`` etc. failed with ``unknown flag``), so the
GHC-compatible codegen selectors could not reach the single binary; and
``--daemon`` combined silently with ``--lsp`` / ``--dap`` / ``--mcp``,
so two drivers could claim one process. After the slice the five
``-f`` spellings parse into the same fail-closed backend selection as
``--backend`` (conflicts refused), and any engaged daemon mode combined
with any protocol mode fails closed.

Positive (+): every ``-f`` spelling parses to its leg, compatible
``-f`` / ``--backend`` / ``--target`` triples validate, lone daemon and
lone protocol modes still parse, ``--no-daemon`` composes with protocol
modes (it pins single-process), every ``-f`` spelling dispatches through
the 5-leg registry in canonical order, and the dispatch manifest still
renders byte-identically under permutation. The owned modules plus a
probe harness compile clean under ``-Wall -Werror`` with the full
strict flag set.

Negative (-): conflicting ``-f`` pairs, ``-f`` vs conflicting
``--backend`` / ``--target``, duplicate/alias ``-f`` + ``--target``
pairs, unknown/empty ``-f`` spellings, every engaged daemon mode
combined with every protocol mode, and the old ``--lsp --dap`` conflict
all fail closed; unknown dispatch spellings still fail closed. Benign
repeats (``-fasm -fasm``, ``-fjvm --backend=jvm``) and empty selections
still pass so the refusal rules cannot over-refuse.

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
PIPELINE = MSTG / "UnifiedBackendPipeline.hs"
HADRIAN = MSTG / "UnifiedHadrianBackendCheck.hs"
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

# NOTE: the probe builds with -O0, not -O1. The link closure is large;
# -O0 keeps every strict warning above while building in minutes, and
# the exercised code is pure so optimization cannot change leg verdicts.
PROBE_OPT_FLAG = "-O0"

CLI_NOTE = "W190 Unified CLI Backend Cutover"
PIPELINE_NOTE = "W190 Unified Backend Dispatch Cutover"

NEW_CLI_IDENTIFIERS = (
    "backendFlagSpellings",
    "parseBackendFlag",
    "daemonModeActive",
    "daemonProtocolConflict",
)

NEW_PIPELINE_IDENTIFIERS = (
    "resolveBackendFlag",
)

BACKEND_F_FLAGS = ("-fasm", "-fclr", "-fjvm", "-fllvm", "-fwasmgc")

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

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GHC.Driver.Backend (UnifiedBackend (..), allBackends)
import UnifiedBackendPipeline
import UnifiedCliFlags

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
    [ check "regression-fasm-accepted" $
        case parseCliFlags ["-fasm"] of
          Right flags -> flagBackend flags == Just "ncg"
          Left _ -> False
    , check "regression-fllvm-accepted" $
        case parseCliFlags ["-fllvm"] of
          Right flags -> flagBackend flags == Just "llvm"
          Left _ -> False
    , check "regression-fjvm-accepted" $
        case parseCliFlags ["-fjvm"] of
          Right flags -> flagBackend flags == Just "jvm"
          Left _ -> False
    , check "regression-fclr-accepted" $
        case parseCliFlags ["-fclr"] of
          Right flags -> flagBackend flags == Just "clr"
          Left _ -> False
    , check "regression-fwasmgc-accepted" $
        case parseCliFlags ["-fwasmgc"] of
          Right flags -> flagBackend flags == Just "wasmgc"
          Left _ -> False
    , check "regression-daemon-protocol-refused" $
        refuses (parseCliFlags ["--daemon", "--lsp"])
          && refuses (parseCliFlags ["--daemon-serve", "--dap"])
          && refuses (parseCliFlags ["--daemon-status", "--mcp"])
          && refuses (parseCliFlags ["--daemon-stop", "--lsp"])
    , check "parse-each-backend-flag" $
        map parseBackendFlag ["-fasm", "-fllvm", "-fjvm", "-fclr", "-fwasmgc"]
          == map Right ["ncg", "llvm", "jvm", "clr", "wasmgc"]
    , check "flag-spellings-pinned" $
        backendFlagSpellings == ["-fasm", "-fclr", "-fjvm", "-fllvm", "-fwasmgc"]
    , check "validate-f-compatible-pairs" $
        ( case parseCliFlags ["-fjvm", "--backend=jvm"] of
            Right flags -> flagBackend flags == Just "jvm"
            Left _ -> False
        )
          && ( case parseCliFlags ["-fjvm", "--target=jvm25"] of
                Right flags ->
                  flagBackend flags == Just "jvm"
                    && flagTargets flags == ["jvm25"]
                Left _ -> False
             )
          && ( case parseCliFlags ["--backend=llvm", "-fllvm"] of
                Right flags -> flagBackend flags == Just "llvm"
                Left _ -> False
             )
    , check "lone-modes-still-parse" $
        ( case parseCliFlags ["--daemon"] of
            Right flags -> daemonModeActive flags
            Left _ -> False
        )
          && ( case parseCliFlags ["--lsp"] of
                Right flags ->
                  not (daemonModeActive flags) && not (daemonProtocolConflict flags)
                Left _ -> False
             )
          && ( case parseCliFlags ["--no-daemon", "--lsp"] of
                Right flags ->
                  not (daemonModeActive flags) && not (daemonProtocolConflict flags)
                Left _ -> False
             )
    , check "dispatch-f-canonical" $
        parseBackendTargetsStrict ["-fwasmgc", "jvm", "-fclr"]
          == Right [BackendCLR, BackendJVM, BackendWasmGC]
          && parseBackendTargetsStrict ["-fasm"]
            == Right [BackendNCG]
          && parseBackendTargetsStrict ["-fasm", "-fllvm"]
            == Right [BackendLLVM, BackendNCG]
          && parseBackendTargetsStrict ["-fjvm"]
            == parseBackendTargetsStrict ["jvm"]
          && parseBackendTargetsStrict ["-fjvm"]
            == parseBackendTargetsStrict ["jvm25"]
    , check "dispatch-render-deterministic" $
        renderBackendDispatch [BackendWasmGC, BackendJVM]
          == renderBackendDispatch [BackendJVM, BackendWasmGC]
          && renderBackendDispatch allBackends
            == "clr  clr-unknown-net10  dll\njvm  jvm-unknown-java25  jar\nllvm  llvm-bitcode  bc\nncg  aarch64-apple-darwin  native\nwasmgc  wasm32-wasi-wasmgc  wasm\n"
    , check "refuse-f-conflicts" $
        refuses (parseCliFlags ["-fasm", "-fllvm"])
          && refuses (parseCliFlags ["-fjvm", "-fclr"])
          && refuses (parseCliFlags ["-fjvm", "--backend=clr"])
          && refuses (parseCliFlags ["--backend=jvm", "-fclr"])
          && refuses (parseCliFlags ["-fjvm", "--target=clr10"])
          && refuses (parseCliFlags ["-fllvm", "--target=jvm25"])
    , check "refuse-f-dups" $
        refuses (parseCliFlags ["-fasm", "-fasm", "--target=ncg", "--target=aarch64-apple-darwin"])
          && refuses (parseCliFlags ["-fjvm", "--target=jvm", "--target=jvm25"])
          && refuses (parseBackendTargetsStrict ["-fjvm", "jvm"])
          && refuses (parseBackendTargetsStrict ["-fasm", "ncg"])
    , check "refuse-unknown-f" $
        all
          (refuses . parseBackendFlag)
          ["", "-f", "-ffoo", "-fvia-c", "-FJVM"]
          && refuses (parseCliFlags ["-ffoo"])
          && refuses (parseCliFlags ["-f"])
          && refuses (parseBackendTargetsStrict ["-ffoo"])
          && refuses (parseBackendTargetsStrict ["-f"])
    , check "refuse-daemon-protocol-each" $
        refuses (parseCliFlags ["--daemon", "--lsp"])
          && refuses (parseCliFlags ["--daemon", "--dap"])
          && refuses (parseCliFlags ["--daemon", "--mcp"])
          && refuses (parseCliFlags ["--daemon-serve", "--lsp"])
          && refuses (parseCliFlags ["--daemon-status", "--dap"])
          && refuses (parseCliFlags ["--daemon-stop", "--mcp"])
          && refuses (parseCliFlags ["-fdaemon", "--lsp"])
          && refuses (parseCliFlags ["--lsp", "--dap"])
    , check "refuse-pipeline-requests" $
        refuses (parseBackendTargetsStrict [])
          && refuses (parseBackendTargetsStrict [""])
          && refuses (parseBackendTargetsStrict ["cuda"])
          && refuses (parseBackendTargetsStrict ["-fwasmgc", "wasmgc"])
    , check "benign-selections" $
        ( case parseCliFlags ["-fasm", "-fasm"] of
            Right flags -> flagBackend flags == Just "ncg"
            Left _ -> False
        )
          && ( case parseCliFlags ["-fjvm", "--backend=jvm", "--target=jvm25"] of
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
          && daemonProtocolConflict defaultCliFlags == False
    ]
  putStrLn ("key backends " ++ show (length allBackends))
  putStrLn
    ( "unified-w190-cli-backend: " ++ show (length (filter id results))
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
    for path in (CLI, PIPELINE, HADRIAN, REGISTRY):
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
        for path in (CLI, PIPELINE, HADRIAN):
            self.assertTrue(path.is_file(), "missing deliverable: " + str(path))

    def test_module_headers_and_export_lists(self) -> None:
        for path, mod in (
            (CLI, "UnifiedCliFlags"),
            (PIPELINE, "UnifiedBackendPipeline"),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertIn("module " + mod, text, "bad header: " + str(path))
            head, _, _ = text.partition(" where")
            self.assertIn("(", head, "explicit export list required: " + str(path))
        text = HADRIAN.read_text(encoding="utf-8")
        self.assertIn("module Main", text, "bad header: " + str(HADRIAN))

    def test_new_identifiers_exported(self) -> None:
        text = CLI.read_text(encoding="utf-8")
        head, _, _ = text.partition(" where")
        for ident in NEW_CLI_IDENTIFIERS:
            self.assertIn(ident, head, "not exported: " + ident)
            self.assertIn(ident, text, "not defined: " + ident)
        text = PIPELINE.read_text(encoding="utf-8")
        head, _, _ = text.partition(" where")
        for ident in NEW_PIPELINE_IDENTIFIERS:
            self.assertIn(ident, head, "not exported: " + ident)
            self.assertIn(ident, text, "not defined: " + ident)

    def test_notes_defined_once_and_referenced(self) -> None:
        for path, note in (
            (CLI, CLI_NOTE),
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

    def test_w185_notes_still_intact(self) -> None:
        # The w185 triad pins its own Notes; this slice must not disturb them.
        for path, note in (
            (CLI, "W185 Unified Backend CLI"),
            (PIPELINE, "W185 Unified Backend Dispatch"),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertEqual(
                len(re.findall(r"-- Note \[" + re.escape(note) + r"\]", text)),
                1,
                "w185 Note disturbed: " + note,
            )

    def test_no_partial_prelude_in_slice(self) -> None:
        for path in (CLI, PIPELINE, HADRIAN):
            clean = strip_noise(path.read_text(encoding="utf-8"))
            match = PARTIAL.search(clean)
            self.assertIsNone(
                match,
                "partial Prelude use in %s: %r" % (path.name, match.group(0) if match else ""),
            )

    def test_foldl_prime_stays_qualified(self) -> None:
        for path in (CLI, PIPELINE, HADRIAN):
            clean = strip_noise(path.read_text(encoding="utf-8"))
            if "foldl'" in clean:
                self.assertIn(
                    "import qualified Data.List (foldl')", path.read_text(encoding="utf-8"),
                    "unqualified foldl' in " + path.name
                    + ": GHC 9.8.4 and 9.14 need the qualified form under -Werror",
                )

    def test_slice_stays_subprocess_free(self) -> None:
        for path in (CLI, PIPELINE, HADRIAN):
            text = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(
                    token, text, "external split in %s: %s" % (path.name, token))

    def test_slice_adds_zero_new_lint_findings(self) -> None:
        current, _ = lint.lint_roots([CLI, PIPELINE, HADRIAN])
        baseline = []
        for path in (CLI, PIPELINE, HADRIAN):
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
    def test_f_flag_arms_present(self) -> None:
        text = CLI.read_text(encoding="utf-8")
        self.assertIn("backendFlagSpellings", text)
        for flag in BACKEND_F_FLAGS:
            self.assertIn('"' + flag + '"', text, "missing -f spelling: " + flag)

    def test_daemon_protocol_conflict_in_finish(self) -> None:
        text = CLI.read_text(encoding="utf-8")
        self.assertIn("daemonProtocolConflict acc", text)
        self.assertIn("daemonModeActive", text)

    def test_conflict_diagnostics_pinned(self) -> None:
        text = CLI.read_text(encoding="utf-8")
        self.assertIn("unknown backend flag", text)
        self.assertIn("--daemon", text)
        self.assertIn("--lsp", text)
        self.assertIn("mutually exclusive", text)

    def test_f_flags_mirror_registry_legs(self) -> None:
        cli = CLI.read_text(encoding="utf-8")
        reg = REGISTRY.read_text(encoding="utf-8")
        for name in ("clr", "jvm", "llvm", "ncg", "wasmgc"):
            self.assertIn('"' + name + '"', cli, "missing backend: " + name)
            self.assertIn('"' + name + '"', reg, "registry drift: " + name)


class PipelineShape(unittest.TestCase):
    def test_flag_resolver_shape(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("resolveBackendFlag", text)
        self.assertIn("unknown backend flag", text)
        for flag in BACKEND_F_FLAGS:
            self.assertIn('"' + flag + '"', text, "missing -f spelling: " + flag)

    def test_strict_dispatch_accepts_f_spellings(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("resolveBackendFlag item", text)

    def test_five_legs_still_dispatched(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        for ctor in ("BackendCLR", "BackendJVM", "BackendLLVM", "BackendNCG", "BackendWasmGC"):
            self.assertIn(ctor, text, "missing leg: " + ctor)

    def test_native_leg_refusal_preserved(self) -> None:
        text = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("backendEmitArtifact BackendNCG", text)
        self.assertIn("has no in-tree MSTG emission artifact", text)


class HadrianShape(unittest.TestCase):
    def test_gate_covers_pipeline_dispatch(self) -> None:
        text = HADRIAN.read_text(encoding="utf-8")
        self.assertIn("UnifiedBackendPipeline", text)
        self.assertIn("resolveBackendFlag", text)
        self.assertIn("parseBackendTargetsStrict", text)

    def test_gate_legs_present(self) -> None:
        text = HADRIAN.read_text(encoding="utf-8")
        for leg in (
            "f-flag-resolve-each",
            "f-flag-dispatch-canonical",
            "refuse-f-duplicates-unknown",
        ):
            self.assertIn(leg, text, "missing gate leg: " + leg)

    def test_gate_stays_subprocess_free(self) -> None:
        text = strip_noise(HADRIAN.read_text(encoding="utf-8"))
        self.assertNotIn("System.Process", text)


REQUIRED_LEGS = (
    "regression-fasm-accepted",
    "regression-fllvm-accepted",
    "regression-fjvm-accepted",
    "regression-fclr-accepted",
    "regression-fwasmgc-accepted",
    "regression-daemon-protocol-refused",
    "parse-each-backend-flag",
    "flag-spellings-pinned",
    "validate-f-compatible-pairs",
    "lone-modes-still-parse",
    "dispatch-f-canonical",
    "dispatch-render-deterministic",
    "refuse-f-conflicts",
    "refuse-f-dups",
    "refuse-unknown-f",
    "refuse-daemon-protocol-each",
    "refuse-pipeline-requests",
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
        cls._tmp = tempfile.TemporaryDirectory(prefix="unified-w190-cli-backend-")
        tmp = Path(cls._tmp.name)
        cached = (Path(tempfile.gettempdir()) / "w190-cli-backend"
                  / _fingerprint(ghc) / "w190-probe")
        if cached.is_file():
            cls._exe = cached
        else:
            overlay = tmp / "overlay"
            # Binary-safe HEAD snapshot of native-hs (the sparse
            # checkout lacks sibling dirs the closure needs);
            # the owned files are then overwritten with the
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
                "UnifiedBackendPipeline.hs",
            ):
                shutil.copy(str(MSTG / name), str(overlay / "native-hs" / "mstg" / name))
            cls._obj = tmp / "obj"
            cls._obj.mkdir(parents=True, exist_ok=True)
            exe = tmp / "bin" / "w190-probe"
            exe.parent.mkdir(parents=True, exist_ok=True)
            harness = tmp / "W190ProbeMain.hs"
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
            r"unified-w190-cli-backend: (\d+)/(\d+) legs green",
            self.stdout_a)
        self.assertIsNotNone(match, "missing final tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertEqual(int(match.group(1)), len(REQUIRED_LEGS))

    def test_golden_leg_count_reported(self) -> None:
        self.assertIn("key backends 5", self.stdout_a)

    def test_two_runs_emit_identical_output(self) -> None:
        self.assertEqual(self.stdout_a, self.stdout_b)


class HadrianGateBuildAndRun(unittest.TestCase):
    """Compile and run the real default-on Hadrian backend gate."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no ghc on PATH: gate run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="unified-w190-hadrian-gate-")
        tmp = Path(cls._tmp.name)
        cached = (Path(tempfile.gettempdir()) / "w190-cli-backend"
                  / _fingerprint(ghc) / "w190-hadrian-gate")
        if cached.is_file():
            cls._exe = cached
        else:
            overlay = tmp / "overlay"
            proc = subprocess.run(
                ["git", "archive", "HEAD", "native-hs"],
                cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                timeout=180)
            assert proc.returncode == 0, "git archive failed"
            with tarfile.open(fileobj=io.BytesIO(proc.stdout)) as tar:
                tar.extractall(overlay)
            for name in (
                "UnifiedCliFlags.hs",
                "UnifiedBackendPipeline.hs",
                "UnifiedHadrianBackendCheck.hs",
            ):
                shutil.copy(str(MSTG / name), str(overlay / "native-hs" / "mstg" / name))
            obj = tmp / "obj"
            obj.mkdir(parents=True, exist_ok=True)
            exe = tmp / "bin" / "w190-hadrian-gate"
            exe.parent.mkdir(parents=True, exist_ok=True)
            incs = ["-i" + str(overlay / "native-hs" / d) for d in _OVERLAY_DIRS]
            build = _run(
                [ghc, "--make", PROBE_OPT_FLAG, *REQUIRED_GHC_FLAGS,
                 *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
                 *incs,
                 str(overlay / "native-hs" / "mstg" / "UnifiedHadrianBackendCheck.hs"),
                 "-odir", str(obj), "-hidir", str(obj),
                 "-o", str(exe)],
                cwd=ROOT, timeout=2400)
            assert build.returncode == 0, (
                "ghc --make of the Hadrian gate with strict flags failed:\n%s\n%s"
                % (build.stdout[-3000:], build.stderr[-3000:]))
            assert exe.is_file()
            cached.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy(str(exe), str(cached))
            cls._exe = cached
        proc = _run([str(cls._exe)], cwd=ROOT, timeout=300)
        assert proc.returncode == 0, (
            "Hadrian gate failed:\n%s\n%s" % (proc.stdout, proc.stderr))
        cls.stdout = proc.stdout

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_gate_reports_all_legs_green(self) -> None:
        match = re.search(
            r"unified-hadrian-backend: (\d+)/(\d+) legs green", self.stdout)
        self.assertIsNotNone(match, "missing gate tally")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))

    def test_gate_covers_f_flag_legs(self) -> None:
        for leg in (
            "ok - f-flag-resolve-each",
            "ok - f-flag-dispatch-canonical",
            "ok - refuse-f-duplicates-unknown",
        ):
            self.assertIn(leg, self.stdout, "missing gate leg: " + leg)


if __name__ == "__main__":
    unittest.main()

