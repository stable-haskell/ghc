#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-ACTUAL-CAPTURE: env-gated argv capture on error.

Live helper (40d54cf3…) includes capture hook from 410000Z wire; capture
env-gated default-off. Enablement in sandbox requires separate proposal.
"""
from __future__ import annotations

import importlib.util
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/2026-08-22T390000Z-0020-p-det-optp-stage2-actual-invocation-forensic"
)
WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T410000Z-0020-p-det-optp-stage2-actual-capture-wire"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
PREV = WIRE / "prev_optp_out_stable.py"
MAKE_WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T470000Z-0020-p-det-optp-stage2-make-semantic-wire"
)
MAKE_PREV = MAKE_WIRE / "prev_optp_out_stable.py"
LIVE_SHA = (
    "8c4fb4f12fa98b1359576fc93ad782436376ae9cf5786a1954d9753f91376f84"
)
PREV_SHA = "857208aac131503e289dc25cc3802ac87f2da05549237c4242083761444bb6fd"
CAPTURE_PREV_SHA = "9446361ef14993f42492b6dab1417aa0dc6d243e06c580c538a1a0e2fc985c99"
PROPOSED_SHA = CAPTURE_PREV_SHA
CAPTURE_PREFIX = "OptPArgvCapture v1"


def _sha256(path: Path) -> str:
    import hashlib

    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_cap_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _cabal_like_argv(macros: Path, cwd: Path) -> list[str]:
    return [
        "-outputdir",
        str(cwd / "tmp"),
        "-optP-include",
        "-optP" + str(macros),
    ]


class ActualCapturePinTests(unittest.TestCase):
    def test_hashes(self) -> None:
        self.assertTrue(MAKE_PREV.is_file())
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertEqual(_sha256(MAKE_PREV), CAPTURE_PREV_SHA)
        self.assertNotEqual(_sha256(LIVE), _sha256(PROPOSED))
        self.assertEqual(_sha256(PREV), PREV_SHA)

    def test_live_has_capture_hook(self) -> None:
        src = LIVE.read_text(encoding="utf-8")
        self.assertIn("GHC_JVM_OPTP_CAPTURE", src)
        self.assertIn(CAPTURE_PREFIX, src)
        self.assertFalse(_load(LIVE).ARGV_SHAPE_ON_ERROR)

    def test_prev_has_no_capture_hook(self) -> None:
        src = PREV.read_text(encoding="utf-8")
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE", src)
        self.assertNotIn("OptPArgvCapture", src)


class ActualCaptureFailFirstTests(unittest.TestCase):
    def _run_helper(self, helper: Path, env: dict[str, str]) -> subprocess.CompletedProcess[str]:
        with tempfile.TemporaryDirectory(prefix="optp-capture-") as td:
            root = Path(td)
            out = root / "out"
            cwd = root / "cwd"
            out.mkdir()
            cwd.mkdir()
            rel = (
                "stage2/build/host/aarch64-apple-darwin/"
                "hp2ps-0.1-hp2ps/build/hp2ps/autogen/cabal_macros.h"
            )
            macros = out / rel
            macros.parent.mkdir(parents=True, exist_ok=True)
            macros.write_bytes(b"#define X 1\n")
            real = cwd / "true"
            real.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            real.chmod(0o755)
            argv = _cabal_like_argv(macros, cwd)
            cmd = [
                sys.executable,
                str(helper),
                "--real-ghc",
                str(real),
                "--out",
                str(out),
                "--",
                *argv,
            ]
            merged = os.environ.copy()
            merged.update(env)
            return subprocess.run(
                cmd,
                cwd=str(cwd),
                env=merged,
                capture_output=True,
                text=True,
            )

    def test_live_capture_on_cabal_like(self) -> None:
        proc = self._run_helper(LIVE, {"GHC_JVM_OPTP_CAPTURE": "1"})
        self.assertEqual(proc.returncode, 2)
        self.assertIn("OptPOutStableError", proc.stderr)
        self.assertIn(CAPTURE_PREFIX, proc.stderr)
        self.assertIn("err=no-primary-source", proc.stderr)
        self.assertIn("-outputdir", proc.stderr)

    def test_live_capture_off_by_default(self) -> None:
        proc = self._run_helper(LIVE, {})
        self.assertNotIn(CAPTURE_PREFIX, proc.stderr)

    def test_prev_no_capture_line_on_cabal_like(self) -> None:
        proc = self._run_helper(PREV, {"GHC_JVM_OPTP_CAPTURE": "1"})
        self.assertEqual(proc.returncode, 2)
        self.assertIn("OptPOutStableError", proc.stderr)
        self.assertNotIn(CAPTURE_PREFIX, proc.stderr)


if __name__ == "__main__":
    unittest.main()
