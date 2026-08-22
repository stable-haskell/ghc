#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CABAL-SYNTAX forensic pins (670000Z)."""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE_HELPER = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T670000Z-0020-p-det-optp-stage2-cabal-syntax-forensic"
)
WIRE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T660000Z-0020-p-det-optp-stage2-cabal-syntax-capture-wire"
)
LIVE_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
MODULE_LIST_SHA = (
    "782b415258989b6f2671310ef089ba074c66b70de3e16cd7a3f4b282e0c1e348"
)
REPLAY_SHA = (
    "8a92bde4f52c1852fe98315e99caef356a7929fdec32450b76f05998b8716b7a"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalSyntaxForensicPinTests(unittest.TestCase):
    def test_live_helper_unchanged(self) -> None:
        self.assertEqual(_sha256(LIVE_HELPER), LIVE_HELPER_SHA)

    def test_module_list_140(self) -> None:
        text = (EV / "verified/module-list-140.txt").read_text(encoding="utf-8")
        lines = [ln for ln in text.splitlines() if ln.strip()]
        self.assertEqual(len(lines), 140)
        self.assertEqual(_sha256(EV / "verified/module-list-140.txt"), MODULE_LIST_SHA)

    def test_reconstruction_incomplete(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        h = json.loads((EV / "hypothesis.json").read_text(encoding="utf-8"))
        self.assertFalse(m["reconstruction_complete"])
        self.assertEqual(h["outcome"], "falsified")
        self.assertEqual(m["module_count"], m["capture_leftover_count"])

    def test_offline_replay_pins(self) -> None:
        rows = json.loads(
            (EV / "replay/offline_transform_results.json").read_text(encoding="utf-8")
        )
        self.assertEqual(_sha256(EV / "replay/offline_transform_results.json"), REPLAY_SHA)
        by = {r["case"]: r for r in rows}
        self.assertEqual(by["full_without_xnip"]["err_code"], "missing-source")
        self.assertFalse(by["full_without_xnip"]["probe_library_make"])
        self.assertEqual(by["full_with_xnip"]["err_code"], "other")
        self.assertTrue(by["full_with_xnip"]["probe_library_make"])
        self.assertEqual(by["full_with_xnip"]["leftover"], 140)

    def test_v1_capture_err_other(self) -> None:
        cap = (
            WIRE / "captured/cabal-syntax-optp-argv-capture.txt"
        ).read_text(encoding="utf-8")
        self.assertIn("err=other", cap)
        self.assertIn("leftover=140", cap)
        self.assertIn("rsp=1", cap)


if __name__ == "__main__":
    unittest.main()
