#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""051000Z: e4 farms must install paths_out_placeholder.py beside optp."""
from __future__ import annotations

import importlib.util
import os
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/cabal-e1-storedir-wrapper.py"
PH = ROOT / "nix/paths_out_placeholder.py"
OPTP = ROOT / "nix/optp_out_stable.py"


def _load():
    spec = importlib.util.spec_from_file_location("cabal_e1", LIVE)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


class PathsPlaceholderFarmInstallTests(unittest.TestCase):
    def setUp(self) -> None:
        self.m = _load()
        self._env = os.environ.copy()
        os.environ["GHC_JVM_OPTP_HELPER"] = str(OPTP.resolve())
        os.environ["GHC_JVM_PATHS_OUT_PLACEHOLDER"] = str(PH.resolve())

    def tearDown(self) -> None:
        os.environ.clear()
        os.environ.update(self._env)

    def test_positive_copy_installs_placeholder_beside_optp(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            wrap = Path(td) / "e4-bootstrap-ghc" / "bin"
            wrap.mkdir(parents=True)
            helper_src = self.m.optp_helper_src()
            ph_src = self.m.paths_placeholder_src()
            dest_helper = wrap / "optp_out_stable.py"
            dest_ph = wrap / "paths_out_placeholder.py"
            self.m._copy_byte_identical(helper_src, str(dest_helper), "test helper")
            self.m._copy_byte_identical(ph_src, str(dest_ph), "test paths")
            self.assertTrue(dest_helper.is_file())
            self.assertTrue(dest_ph.is_file())
            self.assertEqual(dest_ph.read_bytes(), PH.read_bytes())
            # Call sites in both materialize_* must invoke paths_placeholder_src.
            text = LIVE.read_text(encoding="utf-8")
            self.assertGreaterEqual(text.count("paths_placeholder_src()"), 2)
            self.assertEqual(text.count('os.path.join(wrap_bin, "paths_out_placeholder.py")'), 2)

    def test_negative_missing_placeholder_env_fails(self) -> None:
        os.environ.pop("GHC_JVM_PATHS_OUT_PLACEHOLDER", None)
        with tempfile.TemporaryDirectory() as td:
            alone = Path(td) / "cabal-e1-storedir-wrapper.py"
            alone.write_text(LIVE.read_text(encoding="utf-8"))
            (Path(td) / "optp_out_stable.py").write_text(OPTP.read_text(encoding="utf-8"))
            spec = importlib.util.spec_from_file_location("cabal_e1_alone", alone)
            mod = importlib.util.module_from_spec(spec)
            assert spec.loader is not None
            spec.loader.exec_module(mod)
            os.environ["GHC_JVM_OPTP_HELPER"] = str(Path(td) / "optp_out_stable.py")
            with self.assertRaises(ValueError) as ctx:
                mod.paths_placeholder_src()
            self.assertIn("paths placeholder path missing", str(ctx.exception))

    def test_boundary_env_nonce_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            nonce_dir = Path(td) / "nix" / "var" / "nix" / "builds" / "nix-1-1"
            nonce_dir.mkdir(parents=True)
            ph = nonce_dir / "paths_out_placeholder.py"
            ph.write_text(PH.read_text(encoding="utf-8"))
            os.environ["GHC_JVM_PATHS_OUT_PLACEHOLDER"] = str(ph)
            with self.assertRaises(ValueError) as ctx:
                self.m.paths_placeholder_src()
            self.assertIn("sandbox nonce", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
