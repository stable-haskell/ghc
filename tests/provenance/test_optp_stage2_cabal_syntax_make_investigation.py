#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""730000Z falsified wire investigation + diagnostic capture proposal (740000Z).

FACT: stage2 build Cabal-syntax completed without OptP lines; host still
OptPOutStableError. Build path does not use e4-host-ghc OptP wrap.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T740000Z-0020-p-det-optp-stage2-cabal-syntax-make-investigation"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T750000Z-0020-p-det-optp-stage2-cabal-syntax-make-investigation-review"
)
WIRE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T730000Z-0020-p-det-optp-stage2-cabal-syntax-make-wire"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
HOST_LOG = (
    WIRE
    / "captured/d3402mv6/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
BUILD_LOG = (
    WIRE
    / "captured/d3402mv6/stage2-logs/build/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
WIRED_SHA = (
    "9fab9f39a144e368af5ef27b2865007abf6a1c709a73fca2139020ae1341823a"
)
PROPOSED_SHA = (
    "d55edb4abd469eda1ebeb9ba43f3ef65b4f7d184abf7e7d2cea3e22295be6e17"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_inv_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class CabalSyntaxMakeInvestigationTests(unittest.TestCase):
    def test_live_unchanged_no_semantic_no_v2(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        text = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("library_make_shadow_root", text)
        self.assertNotIn("capture_v2_enabled", text)
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE_V2", text)

    def test_730000Z_build_host_log_contrast_pinned(self) -> None:
        build = BUILD_LOG.read_text(encoding="utf-8")
        host = HOST_LOG.read_text(encoding="utf-8")
        self.assertIn("[140 of 140]", build)
        self.assertNotIn("OptPOutStableError", build)
        self.assertIn("OptPOutStableError", host)
        self.assertNotIn("[  1 of 140]", host)

    def test_measurements_no_exact_second_cause(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(m["exact_second_semantic_cause_proven"])
        self.assertEqual(m["build_package_log_optp_lines"], 0)
        self.assertEqual(m["host_package_log_optp_lines"], 1)
        self.assertEqual(m["proposal_kind"], "diagnostic_combined_capture")

    def test_wired_semantic_distinct_from_proposed_combined(self) -> None:
        self.assertEqual(_sha256(WIRE / "wired_optp_out_stable.py"), WIRED_SHA)
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertNotEqual(WIRED_SHA, PROPOSED_SHA)

    def test_proposed_has_semantic_and_v2_capture(self) -> None:
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("library_make_shadow_root", src)
        self.assertIn("capture_v2_enabled", src)
        self.assertIn("OptPCaptureExc v1", src)
        self.assertIn("OptPRspCapture v1", src)

    def test_proposed_v2_off_by_default(self) -> None:
        mod = _load(PROPOSED)
        self.assertFalse(mod.capture_v2_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        try:
            self.assertTrue(mod.capture_v2_enabled())
            exc = mod.OptPOutStableError("source dir is not writable")
            line = mod.exc_capture_line(exc)
            self.assertTrue(line.startswith("OptPCaptureExc v1 err=other msg="))
        finally:
            os.environ.pop("GHC_JVM_OPTP_CAPTURE", None)
            os.environ.pop("GHC_JVM_OPTP_CAPTURE_V2", None)

    def test_configure_optp_only_still_cwd_only_on_proposed(self) -> None:
        import tempfile

        mod = _load(PROPOSED)
        with tempfile.TemporaryDirectory() as td:
            out = td
            macros = Path(out) / "macros.h"
            macros.write_bytes(b"#define X 1\n")
            readonly = Path(out) / "pkg"
            readonly.mkdir()
            os.chmod(readonly, 0o555)
            argv = ["-optP-include", "-optP" + str(macros)]
            expanded = mod.expand_response(argv)
            self.assertTrue(mod.is_configure_optp_only_probe(expanded, out))
            with self.assertRaises(mod.OptPOutStableError) as ctx:
                mod.transform(argv, out, str(readonly))
            self.assertEqual(str(ctx.exception), "source dir is not writable")
            os.chmod(readonly, 0o755)

    def test_review_may_diagnostic_capture_only(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["may_wire"])
        self.assertFalse(report["verdict"]["semantic_wire_may_proceed"])
        self.assertIn("diagnostic", report["verdict"]["may_wire_scope"].lower())
        self.assertIn("de900dd4", report["verdict"]["may_wire_scope"])


if __name__ == "__main__":
    unittest.main()
