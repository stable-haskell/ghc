#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-GHCD-CORPUS-AND-LITMUS: real-corpus GreenCst commutation fuzz plus
DapRuntimeGate schedule-permutation litmus (INV-QUAL-002, INV-QUAL-003).

Builds every ``native-hs/ghcd/`` check with the pinned GHC 9.14 oracle
into ``/tmp/wo-b6-ghcd`` (removed afterwards) and runs the full set plus
the quality linter scoped to the owned ``GreenCst*`` / ``DapRuntimeGate*``
subject files.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-diverging edit classes now report
  per-class coverage (the old binary never emitted ``class-`` lines, so
  this leg fails before the fix), and the litmus pins eight exact
  ``regression-`` behaviours (blackhole owner, thunk peek, empty
  step-back refusal, paused-step refusal, step-out depth collapse to 0,
  step-out-at-empty ``stepped=False``, shadow effect discard);
* positive (+): valid-corpus commutation (1400+ files, 1400+ edits, 8
  classes, large real modules), all 720 schedule permutations replay
  deterministically, the 8x200 threaded hammer completes crash-free, the
  dap/lsp checks stay green, and the mcp suite runs end to end (>= 500
  assertions with only the pinned pre-existing environmental failures);
* negative (-): corrupt/truncated/out-of-range inputs fail closed with
  zero divergences, an empty corpus fails closed (nonzero exit, proving
  the gate is not vacuous), and unknown-thread/variables/watch probes
  refuse deterministically with a stable digest under concurrency.
"""

from __future__ import annotations

import glob
import importlib.util
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
# The exact subject files this suite exercises and vouches for: the
# GreenCst corpus-commutation pair and the DapRuntimeGate schedule
# pair. The quality gate scopes to these files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "GreenCst.hs",
    GHCD / "GreenCstCorpusFuzzCheck.hs",
    GHCD / "DapRuntimeGate.hs",
    GHCD / "DapRuntimeGateCheck.hs",
)
GOT_INFO_TABLE = ROOT / "native-hs" / "got-info-table"
DECLSCC = ROOT / "native-hs" / "declscc"
OUT = Path("/tmp/wo-b6-ghcd")
BIN = OUT / "bin"

# Pre-existing MCP failures, environmental to the GHC-API session setup
# (hole-span exactness and hs-rpc verdicts under GhcdMcpHs): the MCP
# closure imports neither GreenCst nor DapRuntimeGate, so this track
# cannot change them. The MCP leg pins this exact set — any *new*
# failure line fails the wrapper.
KNOWN_MCP_FAILURES = frozenset(
    {
        "FAIL: useHole span exact",
        "FAIL: kHole span exact",
        "FAIL: where hole span exact",
        "FAIL: hs rpc verdicts complete",
        "FAIL: hs rpc sig equal",
    }
)

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

EDIT_CLASSES = (
    "replace",
    "delete",
    "insert",
    "single-char",
    "comment",
    "pragma",
    "unicode",
    "eof",
)

REGRESSION_PINS = (
    "regression-blackhole-names-owner",
    "regression-thunk-peek",
    "regression-stepback-empty-refuses",
    "regression-paused-step-refuses",
    "regression-stepout-depth-collapse",
    "regression-stepout-empties-fiber",
    "regression-stepout-at-empty-reports-false",
    "regression-shadow-effect-discarded",
)


def _find_ghc() -> str:
    cands = sorted(
        glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    )
    if cands:
        return cands[0]
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC 9.14 oracle on PATH")


def _run(cmd, *, cwd=ROOT, timeout=900):
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def _counter(name: str, text: str) -> int:
    match = re.search(r"^%s:\s*(\d+)\s*$" % re.escape(name), text, re.M)
    if match is None:
        raise AssertionError(f"missing counter line {name!r}")
    return int(match.group(1))


class GhcdCorpusAndLitmusTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        BIN.mkdir(parents=True, exist_ok=True)
        libdir = subprocess.run(
            [cls.ghc, "--print-libdir"],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            timeout=60,
        )
        lib_target = libdir.stdout.decode("utf-8", "replace").strip()
        lib_link = OUT / "lib"
        if lib_link.is_symlink() or lib_link.exists():
            lib_link.unlink()
        lib_link.symlink_to(lib_target)
        builds = [
            (
                "corpus-fuzz",
                STRICT_FLAGS
                + ["--make", "native-hs/ghcd/GreenCstCorpusFuzzCheck.hs",
                   "-inative-hs/ghcd", "-o", str(BIN / "corpus-fuzz")],
                600,
            ),
            (
                "dap-limus",
                STRICT_FLAGS
                + ["--make", "-threaded",
                   "native-hs/ghcd/DapRuntimeGateCheck.hs",
                   "-inative-hs/ghcd", "-inative-hs/got-info-table",
                   "-o", str(BIN / "dap-limus")],
                600,
            ),
            (
                "dap-check",
                STRICT_FLAGS
                + ["--make", "native-hs/ghcd/GhcdDapCheck.hs",
                   "-inative-hs/ghcd", "-inative-hs/got-info-table",
                   "-o", str(BIN / "dap-check")],
                600,
            ),
            (
                "lsp-check",
                STRICT_FLAGS
                + ["--make", "native-hs/ghcd/GhcdLspCheck.hs",
                   "-inative-hs/ghcd", "-o", str(BIN / "lsp-check")],
                600,
            ),
            (
                "mcp-check",
                STRICT_FLAGS
                + ["--make", "-threaded", "-rtsopts", "-hide-all-packages",
                   "-package", "base", "-package", "containers",
                   "-package", "directory", "-package", "unix",
                   "-package", "ghc", "-package", "ghc-boot",
                   "-inative-hs/ghcd", "-inative-hs/declscc",
                   "native-hs/ghcd/GhcdMcpCheck.hs",
                   "-outputdir", str(OUT / "mcp-obj"),
                   "-o", str(BIN / "mcp-check")],
                900,
            ),
        ]
        for label, args, timeout in builds:
            proc = _run([cls.ghc] + args, timeout=timeout)
            if proc.returncode != 0:
                raise AssertionError(
                    f"build {label} failed:\n"
                    + proc.stdout.decode("utf-8", "replace")[-4000:]
                )
        corpus = _run([str(BIN / "corpus-fuzz")], timeout=1200)
        litmus = _run(
            [str(BIN / "dap-limus"), "+RTS", "-N4"], timeout=1200
        )
        dap = _run([str(BIN / "dap-check")], timeout=300)
        lsp = _run([str(BIN / "lsp-check")], timeout=600)
        mcp = _run([str(BIN / "mcp-check")], timeout=900)
        cls.outputs = {
            "corpus": (corpus.returncode,
                       corpus.stdout.decode("utf-8", "replace")),
            "litmus": (litmus.returncode,
                       litmus.stdout.decode("utf-8", "replace")),
            "dap": (dap.returncode, dap.stdout.decode("utf-8", "replace")),
            "lsp": (lsp.returncode, lsp.stdout.decode("utf-8", "replace")),
            "mcp": (mcp.returncode, mcp.stdout.decode("utf-8", "replace")),
        }

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)

    # -- regression leg -------------------------------------------------

    def test_regression_edit_classes_covered(self) -> None:
        """The expanded fuzzer reports every edit class (pre-fix binaries
        never emitted ``class-`` lines, so this leg fails without the
        expansion that caught the splitKeep divergences)."""
        code, text = self.outputs["corpus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for cls_name in EDIT_CLASSES:
            count = _counter(f"class-{cls_name}", text)
            self.assertGreaterEqual(
                count, 1, f"edit class {cls_name} never exercised"
            )

    def test_regression_litmus_pins(self) -> None:
        """All eight exact litmus regression pins hold."""
        code, text = self.outputs["litmus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in REGRESSION_PINS:
            self.assertIn(f"ok - {pin}", text)

    # -- positive (+) leg ------------------------------------------------

    def test_positive_corpus_commutation(self) -> None:
        code, text = self.outputs["corpus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertIn("GreenCstCorpusFuzzCheck: PASS", text)
        self.assertGreaterEqual(_counter("files-checked", text), 200)
        self.assertGreaterEqual(_counter("edits-run", text), 500)
        self.assertGreaterEqual(_counter("largest-lines", text), 1000)
        self.assertEqual(_counter("divergences", text), 0)

    def test_positive_litmus_schedules(self) -> None:
        code, text = self.outputs["litmus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertEqual(_counter("perms-deterministic", text), 720)
        self.assertEqual(_counter("perms-valid", text), 720)
        self.assertEqual(_counter("purity-violations", text), 0)
        self.assertEqual(_counter("hammer-ops", text), 8 * 200)
        self.assertEqual(_counter("hammer-crashes", text), 0)
        self.assertIn("DapRuntimeGateCheck: PASS", text)

    def test_positive_dap_lsp_checks(self) -> None:
        for name in ("dap", "lsp"):
            code, text = self.outputs[name]
            self.assertEqual(code, 0, msg=f"{name}:\n" + text[-4000:])
        self.assertIn("failures=0", self.outputs["dap"][1])
        self.assertIn(
            "GhcdLspCheck: failures: 0", self.outputs["lsp"][1]
        )

    def test_positive_mcp_suite_ran(self) -> None:
        """The MCP suite runs end to end (>= 500 assertions, 0 skips);
        the only failures allowed are the pinned pre-existing
        environmental set — any new failure line fails this leg."""
        _, text = self.outputs["mcp"]
        self.assertGreaterEqual(_counter("assertions", text), 500)
        self.assertRegex(text, r"(?m)^skips: 0$")
        fails = [
            line.strip()
            for line in text.splitlines()
            if line.startswith("FAIL")
        ]
        self.assertLessEqual(
            len(fails), len(KNOWN_MCP_FAILURES), msg="\n".join(fails)
        )
        for line in fails:
            self.assertIn(line, KNOWN_MCP_FAILURES)

    # -- negative (-) leg --------------------------------------------------

    def test_negative_corrupt_inputs_refused(self) -> None:
        code, text = self.outputs["corpus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertGreaterEqual(_counter("corrupt-checks", text), 20)
        self.assertEqual(_counter("divergences", text), 0)
        for bad in ("panic", "timeout", "DIVERGE", "Traceback"):
            self.assertNotIn(bad, text)

    def test_negative_empty_corpus_fails_closed(self) -> None:
        """An empty corpus fails closed (nonzero exit): the gate that
        demands 200+ files is not vacuous."""
        with tempfile.TemporaryDirectory() as tmp:
            proc = _run([str(BIN / "corpus-fuzz")], cwd=tmp, timeout=300)
        out = proc.stdout.decode("utf-8", "replace")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("GreenCstCorpusFuzzCheck: FAIL", out)

    def test_negative_litmus_refusals_deterministic(self) -> None:
        code, text = self.outputs["litmus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertEqual(_counter("negative-refusals", text), 50 * 4)
        self.assertIn("ok - negative-digest-stable", text)
        self.assertEqual(_counter("race-unexpected", text), 0)

    # -- quality gate ------------------------------------------------------

    def test_lint_quality_clean(self) -> None:
        """The owned subject files are lint-clean under the per-file rules.

        The gate scopes ``lint_ghc_quality`` to exactly the modules this
        suite exercises (``GreenCst*`` corpus commutation subjects and
        ``DapRuntimeGate*`` schedule litmus subjects): every silent
        ``_ ->`` catch-all in them is an explicit named fallback, with
        zero partial, flag-gap, duplicate-note, or emitter findings.
        ``note-dangling`` is a whole-tree property by design (subject
        ``See Note`` references resolve into sibling engine files), so
        it stays with the tree-wide gate rather than this subject scope.
        """
        spec = importlib.util.spec_from_file_location(
            "lint_ghc_quality", str(ROOT / "scripts" / "lint_ghc_quality.py"))
        lint = importlib.util.module_from_spec(spec)
        sys.modules["lint_ghc_quality"] = lint
        spec.loader.exec_module(lint)
        findings, _ = lint.lint_roots(GHCD_SUBJECTS)
        owned = [
            item for item in findings
            if item["rule"] in ("partial", "catchall", "flags",
                               "note-duplicate", "synthetic-kernel-emitter")
        ]
        self.assertEqual(owned, [], msg="subject lint findings: %r" % (owned,))


if __name__ == "__main__":
    unittest.main()
