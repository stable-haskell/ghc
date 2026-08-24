#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""101500Z: -isrc must map to src under exec_cwd absolutize."""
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
    "2026-08-24T101500Z-0020-p-det-optp-stage2-cabal-syntax-h2010-include-isrc-shorthand"
)
BASE = EV / "base_optp_out_stable.py"
BASE_SHA = "77d5aae845cf9a8c360e58f50e8d3835aa2cd6c61285af42e56134a88860955c"
LIVE_SHA = "8e49b028d10595fe9f91bda06b0fdba9a389988567e90a38aca8d2327f2819fe"
CWD = "/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal-syntax"


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_isrc_" + path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


class IncludeIsrcFailFirstTests(unittest.TestCase):
    def test_base_preserves_literal_isrc(self) -> None:
        base = _load(BASE)
        out = base.absolutize_non_optp_path_args(["-i", "-isrc", "--make"], CWD)
        self.assertEqual(out[1], "-isrc")

    def test_live_maps_separate_i_isrc_to_src(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(["-i", "-isrc", "--make"], CWD)
        self.assertEqual(len(out), 2)
        self.assertTrue(out[0].startswith("-i/"), out)
        self.assertTrue(out[0].endswith("/src"), out)

    def test_live_maps_attached_i_isrc_to_separate_i_src(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(["-i-isrc", "--make"], CWD)
        self.assertEqual(len(out), 2)
        self.assertTrue(out[0].startswith("-i/"), out)
        self.assertTrue(out[0].endswith("/src"), out)

    def test_live_maps_attached_isrc_flag_to_separate_i_src(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(["-isrc", "--make"], CWD)
        self.assertEqual(len(out), 2)
        self.assertTrue(out[0].startswith("-i/"), out)
        self.assertTrue(out[0].endswith("/src"), out)

    def test_live_still_preserves_package_env_and_ghcversion(self) -> None:
        live = _load(LIVE)
        self.assertEqual(
            live.absolutize_non_optp_path_args(["-package-env=-"], CWD)[0],
            "-package-env=-",
        )
        ghcv = "/nix/store/rts/include/ghcversion.h"
        out = live.absolutize_non_optp_path_args(
            ["-ghcversion-file=" + ghcv], CWD
        )
        self.assertIn(ghcv, out[0])


class IncludeIsrcEvidenceTests(unittest.TestCase):
    def test_pins_and_evidence(self) -> None:
        self.assertEqual(hashlib.sha256(BASE.read_bytes()).hexdigest(), BASE_SHA)
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["live_helper_sha256"], "0c23b7388407c53af8f69d2d6d55c83967f137f4087521b518c4fd6e92650eb1")


if __name__ == "__main__":
    unittest.main()
