#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""092800Z: preserve leading-dash -i values under exec_cwd absolutize.

082400Z FACT: GHC target …/Cabal-syntax/-isrc after 081200Z package-env fix.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import stat
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T092800Z-0020-p-det-optp-stage2-cabal-syntax-h2010-include-dash-relative"
)
BASE = EV / "base_optp_out_stable.py"
BASE_SHA = (
    "b8c58f6f51ce0d61cfb1b5fc59432d181fe9dadd0bf8b3be25bb09b1576b2d86"
)
LIVE_SHA = (
    "11071dc8f12ee9b3e9ee9a64cd4beea5eafcd940f202612410d71c3b6ba0999e"
)
STORE_SRC = "capwlpxvcr7gn2c19sdwbs56hmjyxw55-source"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_idash_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _cabal_cwd():
    td = tempfile.TemporaryDirectory(prefix="optp-idash-")
    root = Path(td.name)
    src_pkg = root / "nix" / "store" / STORE_SRC / "Cabal-syntax"
    src_pkg.mkdir(parents=True)
    os.chmod(src_pkg, stat.S_IRUSR | stat.S_IXUSR)
    os.chmod(src_pkg.parent, stat.S_IRUSR | stat.S_IXUSR)
    cwd = os.path.realpath(str(src_pkg))
    return td, src_pkg, cwd


class IncludeDashPinTests(unittest.TestCase):
    def test_base_frozen(self) -> None:
        self.assertEqual(_sha256(BASE), BASE_SHA)


class IncludeDashFailFirstTests(unittest.TestCase):
    def test_base_breaks_separate_i_isrc(self) -> None:
        base = _load(BASE)
        td, _pkg, cwd = _cabal_cwd()
        try:
            out = base.absolutize_non_optp_path_args(["-i", "-isrc", "Mod"], cwd)
            self.assertTrue(out[1].endswith("/-isrc"), out)
        finally:
            td.cleanup()

    def test_base_breaks_attached_i_isrc(self) -> None:
        base = _load(BASE)
        td, _pkg, cwd = _cabal_cwd()
        try:
            out = base.absolutize_non_optp_path_args(["-i-isrc", "Mod"], cwd)
            self.assertIn("/-isrc", out[0], out)
        finally:
            td.cleanup()


class IncludeDashPositiveTests(unittest.TestCase):
    def test_live_maps_separate_i_isrc_to_src(self) -> None:
        live = _load(LIVE)
        td, _pkg, cwd = _cabal_cwd()
        try:
            out = live.absolutize_non_optp_path_args(["-i", "-isrc", "Mod"], cwd)
            self.assertEqual(len(out), 2)
            self.assertTrue(out[0].startswith("-i/"), out)
            self.assertTrue(out[0].endswith("/src"), out)
        finally:
            td.cleanup()

    def test_live_maps_attached_i_isrc_to_src(self) -> None:
        live = _load(LIVE)
        td, _pkg, cwd = _cabal_cwd()
        try:
            out = live.absolutize_non_optp_path_args(["-i-isrc", "Mod"], cwd)
            self.assertEqual(len(out), 2)
            self.assertTrue(out[0].startswith("-i/"), out)
            self.assertTrue(out[0].endswith("/src"), out)
        finally:
            td.cleanup()

    def test_live_preserves_other_leading_dash_paths(self) -> None:
        live = _load(LIVE)
        td, _pkg, cwd = _cabal_cwd()
        try:
            out = live.absolutize_non_optp_path_args(["-i", "-idist", "Mod"], cwd)
            self.assertEqual(out[1], "-idist")
        finally:
            td.cleanup()

    def test_live_attached_isrc_still_absolutizes_src(self) -> None:
        live = _load(LIVE)
        td, _pkg, cwd = _cabal_cwd()
        try:
            out = live.absolutize_non_optp_path_args(["-isrc", "Mod"], cwd)
            self.assertEqual(len(out), 2)
            self.assertTrue(out[0].startswith("-i/"), out)
            self.assertTrue(out[0].endswith("/src"), out)
        finally:
            td.cleanup()

    def test_live_still_absolutizes_plain_src(self) -> None:
        live = _load(LIVE)
        td, _pkg, cwd = _cabal_cwd()
        try:
            out = live.absolutize_non_optp_path_args(["-i", "src", "Mod"], cwd)
            self.assertEqual(len(out), 2)
            self.assertTrue(out[0].startswith("-i/"), out)
            self.assertTrue(out[0].endswith("/src"), out)
        finally:
            td.cleanup()


class IncludeDashEvidenceTests(unittest.TestCase):
    def test_evidence_documents_082400Z_class(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["base_helper_sha256"], BASE_SHA)
        self.assertIn("-isrc", (EV / "diagnosis.md").read_text(encoding="utf-8"))


if __name__ == "__main__":
    unittest.main()
