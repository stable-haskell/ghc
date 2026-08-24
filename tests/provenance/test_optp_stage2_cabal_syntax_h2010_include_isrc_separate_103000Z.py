#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""103000Z: attached -isrc must split to separate -i + src."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T103000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-include-isrc-separate"
)
BASE = EV / "base_optp_out_stable.py"
BASE_SHA = "0c23b7388407c53af8f69d2d6d55c83967f137f4087521b518c4fd6e92650eb1"
LIVE_SHA = "2208328dc62b90141be29b01c4c03c8f71e0d6bf88d85d0f68717b283ea77a9b"
CWD = "/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal-syntax"


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_isrc_sep_" + path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


class IncludeIsrcSeparateFailFirstTests(unittest.TestCase):
    def test_base_attached_isrc_emits_single_i_path(self) -> None:
        base = _load(BASE)
        out = base.absolutize_non_optp_path_args(["-isrc", "--make"], CWD)
        self.assertEqual(len(out), 2)
        self.assertTrue(out[0].startswith("-i/"), out)
        self.assertTrue(out[0].endswith("/src"), out)

    def test_base_attached_i_isrc_emits_single_i_path(self) -> None:
        base = _load(BASE)
        out = base.absolutize_non_optp_path_args(["-i-isrc", "--make"], CWD)
        self.assertEqual(len(out), 2)
        self.assertTrue(out[0].startswith("-i/"), out)
        self.assertTrue(out[0].endswith("/src"), out)

    def test_live_attached_isrc_splits_to_i_and_src(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(["-isrc", "--make"], CWD)
        self.assertEqual(out[0], "-i")
        self.assertTrue(out[1].endswith("/src"), out)

    def test_live_attached_i_isrc_splits_to_i_and_src(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(["-i-isrc", "--make"], CWD)
        self.assertEqual(out[0], "-i")
        self.assertTrue(out[1].endswith("/src"), out)

    def test_live_still_maps_separate_i_isrc(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(["-i", "-isrc", "--make"], CWD)
        self.assertEqual(out[0], "-i")
        self.assertTrue(out[1].endswith("/src"), out)


class IncludeIsrcSeparateEvidenceTests(unittest.TestCase):
    def test_pins_and_evidence(self) -> None:
        self.assertEqual(hashlib.sha256(BASE.read_bytes()).hexdigest(), BASE_SHA)
        self.assertEqual(hashlib.sha256(LIVE.read_bytes()).hexdigest(), LIVE_SHA)
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["live_helper_sha256"], LIVE_SHA)


if __name__ == "__main__":
    unittest.main()
