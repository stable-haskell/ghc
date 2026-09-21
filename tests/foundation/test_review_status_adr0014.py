#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Unit tests for ADR 0014 review clocks in scripts/review_status.py."""
from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "review_status.py"


def _load_review_status():
    spec = importlib.util.spec_from_file_location("review_status_under_test", SCRIPT)
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class ReviewStatusClockTests(unittest.TestCase):
    def test_script_names_adr_0014_thresholds(self) -> None:
        text = SCRIPT.read_text(encoding="utf-8")
        self.assertIn("TREE_STOP = 200", text)
        self.assertIn("MODULE_STOP = 50", text)
        self.assertIn("MODULE_CLOCK_START", text)
        self.assertIn("review-stop-waiver.json", text)
        # Old tree-wide-50 stop must not remain as the sole gate.
        self.assertNotIn("if n >= 50:", text)

    def test_waiver_file_is_active_and_bounded(self) -> None:
        path = ROOT / "state" / "review-stop-waiver.json"
        self.assertTrue(path.is_file())
        data = json.loads(path.read_text(encoding="utf-8"))
        self.assertTrue(data["active"])
        self.assertEqual(data["since_review_tag"], "review-1421")
        self.assertTrue(data["no_wave_2_before_expiry"])
        self.assertIn("UNTRUSTED", data["audit_input"]["trust"])

    def test_live_review_status_exits_zero_under_waiver(self) -> None:
        """On this tree the event trigger is due; waiver must keep exit 0."""
        proc = subprocess.run(
            [sys.executable, str(SCRIPT)],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        self.assertIn("review-stop waiver ACTIVE", proc.stdout)
        self.assertIn("REVIEW DUE (waived", proc.stdout)
        self.assertNotIn("stop feature work", proc.stderr)

    def test_waiver_expires_when_review_tag_moves(self) -> None:
        rs = _load_review_status()
        fake = {
            "active": True,
            "since_review_tag": "review-1421",
            "decision_ref": "test",
        }
        self.assertTrue(rs.waiver_still_active(fake, "review-1421"))
        self.assertFalse(rs.waiver_still_active(fake, "review-1500"))


class ManifestFreshCheckTests(unittest.TestCase):
    def test_script_exists_and_mentions_adr(self) -> None:
        script = ROOT / "scripts" / "check_manifest_fresh.py"
        self.assertTrue(script.is_file())
        text = script.read_text(encoding="utf-8")
        self.assertIn("ADR 0014", text)
        self.assertIn("make hashes", text)

    def test_live_manifest_is_fresh_at_head(self) -> None:
        script = ROOT / "scripts" / "check_manifest_fresh.py"
        proc = subprocess.run(
            [sys.executable, str(script)],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        self.assertIn("OK", proc.stdout)


class NixFallbackClearTests(unittest.TestCase):
    def test_clear_helper_removes_marker(self) -> None:
        install_path = ROOT / "scripts" / "jvm_module_install_nix.py"
        spec = importlib.util.spec_from_file_location(
            "jvm_install_under_test", install_path
        )
        assert spec is not None and spec.loader is not None
        install = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(install)

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            marker = root / "W0.3-NIX-OFFLINE-FALLBACK-ghc-jvm-rts.txt"
            marker.write_text("stale\n", encoding="utf-8")
            with mock.patch.object(install, "build_root", return_value=root):
                install._clear_fallback_marker("ghc-jvm-rts")
            self.assertFalse(marker.exists())


if __name__ == "__main__":
    unittest.main()
