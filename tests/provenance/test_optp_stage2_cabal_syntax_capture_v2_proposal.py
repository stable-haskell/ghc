#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CABAL-SYNTAX capture v2 proposal tests (fail-first on live)."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T680000Z-0020-p-det-optp-stage2-cabal-syntax-capture-v2-proposal"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T690000Z-0020-p-det-optp-stage2-cabal-syntax-capture-v2-review"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PROPOSED_SHA = (
    "50fc152fa1133a71c562d2f41f78613325fac9aaa82cbc552358c8012e44039c"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_v2_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class CabalSyntaxCaptureV2FailFirstTests(unittest.TestCase):
    def test_live_lacks_v2_capture(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE_V2", src)
        self.assertNotIn("OptPCaptureExc", src)
        self.assertNotIn("CAPTURE_V2_PREFIX", src)

    def test_proposed_pins(self) -> None:
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("capture_v2_enabled", src)
        self.assertIn("OptPCaptureExc v1", src)
        self.assertIn("OptPRspCapture v1", src)
        self.assertIn("GHC_JVM_OPTP_CAPTURE_V2", src)

    def test_v2_off_by_default(self) -> None:
        mod = _load(PROPOSED)
        self.assertFalse(mod.capture_v2_enabled())

    def test_v2_exc_line_on_probe_failure(self) -> None:
        mod = _load(PROPOSED)
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        try:
            exc = mod.OptPOutStableError("source dir is not writable")
            line = mod.exc_capture_line(exc)
            self.assertTrue(line.startswith("OptPCaptureExc v1 err=other msg="))
        finally:
            os.environ.pop("GHC_JVM_OPTP_CAPTURE", None)
            os.environ.pop("GHC_JVM_OPTP_CAPTURE_V2", None)

    def test_review_may_wire_v2_capture_only(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["may_wire"])
        self.assertIn("GHC_JVM_OPTP_CAPTURE_V2", report["verdict"]["may_wire_scope"])
        self.assertIn("semantic", report["verdict"]["must_not"][1].lower())

    def test_nix_fragment_scoped(self) -> None:
        frag = (EV / "proposed_native_ghc_v2.fragment").read_text(encoding="utf-8")
        self.assertIn("GHC_JVM_OPTP_CAPTURE_V2=1", frag)
        self.assertIn("GHC_JVM_OPTP_CAPTURE=1", frag)


if __name__ == "__main__":
    unittest.main()
