#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-P6-GHCD-SLICE3-TRIAD: Track #5 Slice 3 hardening gate
(INV-QUAL-001..007).

Builds the ``native-hs/ghcd/`` LSP and DAP checks with the pinned GHC
9.14 oracle into ``/tmp/wo-b6-ghcd-slice3`` (removed afterwards) and pins
the Slice 3 hardening slice: warmed steady-state hover/repair latency,
multi-file workspace navigation across imported modules with
incremental CST edits, and ``DapRuntimeGate`` conditional pause/resume.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-failing behaviours now report their
  ``[PASS]`` / ``ok -`` lines (binaries predating the fix never emit
  them, so these legs fail without the fix). The load-bearing pin is
  ``slice3-workspace-edit-shifts-def``: with the old vacuous index diff
  (new document diffed against itself) a line-insert edit above ``bar``
  keeps reporting the stale ``[3, 4]`` definition lines instead of
  ``[4, 5]``. The conditional-pause pins fail without the fix because
  the pre-fix gate has no conditional path at all. A static pin also
  guards ``INV-TEST-003``: both ``< 2 ms`` budgets are still literally
  present in ``GhcdLspCheck.hs``.
* positive (+): warmed repair ``p50 < 2 ms`` and warmed hover
  ``p50 < 2 ms`` on the parsed ``[INFO]`` lines (same budgets, steady
  state), cross-file goto-definition/hover/diagnostics, import-head
  parsing, binder index directories, conditional resume/step-through,
  and the full litmus schedule matrix still replaying green.
* negative (-): corrupt/truncated/empty JSON-RPC fails closed with
  ``-32700`` and preserves server state, unknown files and the empty
  workspace fail closed, unimported modules never leak cross-file
  definitions, and thunk/fence/unknown/missing/cleared conditional hits
  never pause the thread.
"""

from __future__ import annotations

import glob
import importlib.util
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
# The exact subject files this slice touches: the workspace/index engine
# pair, the GreenCst repair fast path, the DapRuntimeGate conditional
# path, and the two check binaries. The quality gate scopes to these
# files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "GhcdLspCheck.hs",
    GHCD / "GreenCst.hs",
    GHCD / "DapRuntimeGate.hs",
    GHCD / "DapRuntimeGateCheck.hs",
)
OUT = Path("/tmp/wo-b6-ghcd-slice3")
BIN = OUT / "bin"

STRICT_FLAGS = [
    "-O1",
    "-j2",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

COND_PINS = (
    "cond-value-hit-pauses",
    "cond-paused-step-refuses",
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


def _info_ns(name: str, text: str) -> int:
    match = re.search(r"^\[INFO\] %s ns: p50=(\d+)" % re.escape(name),
                      text, re.M)
    if match is None:
        raise AssertionError("missing INFO line for %r" % name)
    return int(match.group(1))


class GhcdSlice3TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        BIN.mkdir(parents=True, exist_ok=True)
        builds = [
            (
                "lsp-check",
                STRICT_FLAGS
                + ["--make", "native-hs/ghcd/GhcdLspCheck.hs",
                   "-inative-hs/ghcd", "-o", str(BIN / "lsp-check")],
                600,
            ),
            (
                "dap-limus",
                STRICT_FLAGS
                + ["--make", "-threaded",
                   "native-hs/ghcd/DapRuntimeGateCheck.hs",
                   "-inative-hs/ghcd", "-inative-hs/codegen",
                   "-o", str(BIN / "dap-limus")],
                600,
            ),
        ]
        for label, args, timeout in builds:
            proc = _run([cls.ghc] + args, timeout=timeout)
            if proc.returncode != 0:
                raise AssertionError(
                    f"build {label} failed:\n"
                    + proc.stdout.decode("utf-8", "replace")[-4000:]
                )
        lsp = _run([str(BIN / "lsp-check")], timeout=600)
        litmus = _run(
            [str(BIN / "dap-limus"), "+RTS", "-N4"], timeout=1200
        )
        cls.outputs = {
            "lsp": (lsp.returncode,
                    lsp.stdout.decode("utf-8", "replace")),
            "litmus": (litmus.returncode,
                       litmus.stdout.decode("utf-8", "replace")),
        }

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)

    # -- regression leg ----------------------------------------------
    #
    # Note on pins: the ``GhcdLspCheck`` harness prints one ``[PASS]``
    # line per check group (inner ``req`` names surface only on
    # failure), so group ``[PASS]`` plus the absence of any ``FAIL``
    # line is the observable pin. Every leg below also requires exit 0,
    # so any inner failure fails the leg. The ``DapRuntimeGateCheck``
    # litmus prints every ``ok -`` pin individually.

    def test_regression_stale_index_fixed(self) -> None:
        """The line-shift edit moves the cross-file definition.

        With the old vacuous index diff the inner
        ``slice3-workspace-edit-shifts-def`` probe reports the stale
        ``[(2, 4), (2, 3)]`` lines and fails the group; the fixed
        position-aware diff reports ``[4, 5]``.
        """
        code, text = self.outputs["lsp"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertIn("[PASS] slice3-workspace", text)
        self.assertNotIn("FAIL", text)

    def test_regression_conditional_pause_pins(self) -> None:
        """The conditional pause path pauses on values and refuses
        steps on the paused thread (absent pre-fix)."""
        code, text = self.outputs["litmus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in COND_PINS:
            self.assertIn(f"ok - {pin}", text)

    def test_regression_thresholds_not_weakened(self) -> None:
        """INV-TEST-003: both ``< 2 ms`` budgets are still literally in
        the check source — warmup separation never moved the goalposts.
        """
        src = (GHCD / "GhcdLspCheck.hs").read_text(encoding="utf-8")
        self.assertGreaterEqual(src.count("p50 < 2000000"), 2)
        self.assertNotIn("p50 < 8000000", src)

    # -- positive (+) leg ----------------------------------------------

    def test_positive_warmed_repair_latency(self) -> None:
        code, text = self.outputs["lsp"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertLess(_info_ns("repair", text), 2000000)
        self.assertIn("[PASS] slice1-repair-latency", text)
        self.assertIn("[PASS] slice3-hover-indexes", text)

    def test_positive_warmed_hover_latency(self) -> None:
        code, text = self.outputs["lsp"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertLess(_info_ns("hover-warmed", text), 2000000)
        self.assertIn("[PASS] slice2-hover-stages", text)

    def test_positive_workspace_navigation(self) -> None:
        code, text = self.outputs["lsp"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertIn("[PASS] slice3-workspace", text)
        self.assertIn("[PASS] slice3-handlers", text)
        self.assertIn("[PASS] slice3-didchange-hie", text)
        self.assertIn("GhcdLspCheck: failures: 0", text)

    def test_positive_conditional_resume_and_run(self) -> None:
        code, text = self.outputs["litmus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertIn("ok - cond-resume-steps", text)
        self.assertIn("ok - cond-thunk-thread-runs", text)
        self.assertIn("DapRuntimeGateCheck: PASS", text)

    def test_positive_litmus_schedules_still_green(self) -> None:
        code, text = self.outputs["litmus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        match = re.search(r"^perms-deterministic:\s*(\d+)\s*$", text, re.M)
        self.assertIsNotNone(match, msg=text[-4000:])
        assert match is not None
        self.assertEqual(int(match.group(1)), 720)

    # -- negative (-) leg ------------------------------------------------

    def test_negative_corrupt_inputs_fail_closed(self) -> None:
        code, text = self.outputs["lsp"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertIn("[PASS] slice3-refusals", text)
        self.assertNotIn("FAIL", text)

    def test_negative_unknown_and_empty_fail_closed(self) -> None:
        code, text = self.outputs["lsp"]
        self.assertEqual(code, 0, msg=text[-4000:])
        # Same group as the corrupt probes: unknown files, the empty
        # workspace, and unimported modules all fail closed inside
        # ``slice3-refusals`` / ``slice3-workspace`` with exit 0.
        self.assertIn("[PASS] slice3-refusals", text)
        self.assertIn("[PASS] slice3-workspace", text)
        self.assertNotIn("FAIL", text)

    def test_negative_conditional_hits_never_pause(self) -> None:
        code, text = self.outputs["litmus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in (
            "cond-missing-bp-no-pause",
            "cond-thunk-no-pause",
            "cond-fence-no-pause",
            "cond-unknown-no-pause",
            "cond-cleared-no-pause",
        ):
            self.assertIn(f"ok - {pin}", text)

    # -- quality gate ----------------------------------------------------

    def test_lint_quality_clean(self) -> None:
        """The owned subject files are lint-clean under the per-file
        rules (same owned-rule scope as the corpus gate; ``note-dangling``
        stays with the tree-wide gate by design).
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
