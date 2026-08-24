#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""094800Z: -ghcversion-file=/abs must not join exec_cwd via =/ remainder."""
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
    "2026-08-24T094800Z-0020-p-det-optp-stage2-cabal-syntax-h2010-ghcversion-file-equals-abs"
)
BASE = EV / "base_optp_out_stable.py"
BASE_SHA = "11071dc8f12ee9b3e9ee9a64cd4beea5eafcd940f202612410d71c3b6ba0999e"
LIVE_SHA = "77d5aae845cf9a8c360e58f50e8d3835aa2cd6c61285af42e56134a88860955c"
CWD = "/nix/store/capwlpxvcr7gn2c19sdwbs56hmjyxw55-source/Cabal-syntax"
GHCV = "/nix/var/nix/builds/nix-57421-3984674263/source/rts/include/ghcversion.h"


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_ghcv_" + path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


class GhcversionFileFailFirstTests(unittest.TestCase):
    def test_base_breaks_attached_ghcversion_file_equals_abs(self) -> None:
        base = _load(BASE)
        out = base.absolutize_non_optp_path_args(
            ["-ghcversion-file=" + GHCV, "--make"], CWD
        )
        self.assertIn("/=/", out[0])
        self.assertIn("Cabal-syntax/=", out[0])

    def test_live_preserves_attached_ghcversion_file_equals_abs(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(
            ["-ghcversion-file=" + GHCV, "--make"], CWD
        )
        self.assertIn(GHCV, out[0])
        self.assertNotIn("/=/", out[0])

    def test_live_separate_absolute_unchanged(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(
            ["-ghcversion-file", GHCV, "--make"], CWD
        )
        self.assertEqual(out[0:2], ["-ghcversion-file", GHCV])

    def test_live_still_preserves_package_env_and_isrc(self) -> None:
        live = _load(LIVE)
        self.assertEqual(
            live.absolutize_non_optp_path_args(["-package-env=-"], CWD)[0],
            "-package-env=-",
        )
        self.assertTrue(
            live.absolutize_non_optp_path_args(["-i", "-isrc"], CWD)[1].endswith("/src")
        )


class GhcversionFileEvidenceTests(unittest.TestCase):
    def test_pins_and_evidence(self) -> None:
        proposed = EV / "proposed_optp_out_stable.py"
        self.assertEqual(
            hashlib.sha256(BASE.read_bytes()).hexdigest(), BASE_SHA
        )
        self.assertEqual(
            hashlib.sha256(proposed.read_bytes()).hexdigest(), LIVE_SHA
        )
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["live_helper_sha256"], LIVE_SHA)


if __name__ == "__main__":
    unittest.main()
