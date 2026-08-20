#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import importlib.util
import re
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES = ROOT / "tests/provenance/fixtures/ghc-src"
spec = importlib.util.spec_from_file_location(
    "patch_cabal_projects", ROOT / "nix/patch-cabal-projects.py"
)
assert spec and spec.loader
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)


class PatchCabalProjectsTests(unittest.TestCase):
    def test_rewrites_all_srps_and_tarball_urls(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "src"
            tdir = Path(tmp) / "tarballs"
            tdir.mkdir()
            shutil.copytree(FIXTURES, root)
            for path in root.glob("cabal.project.stage*"):
                for line in path.read_text(encoding="utf-8").splitlines():
                    s = line.strip()
                    if s.startswith("https://hackage.haskell.org/package/") and s.endswith(".tar.gz"):
                        (tdir / s.rsplit("/", 1)[-1]).write_bytes(b"x")
            for name in (
                "happy-lib-2.1.7.tar.gz",
                "happy-2.1.7.tar.gz",
                "alex-3.5.4.0.tar.gz",
            ):
                (tdir / name).write_bytes(b"x")
            old = sys.argv
            try:
                sys.argv = [
                    "patch-cabal-projects.py",
                    "--cabal-src",
                    "/nix/cabal",
                    "--hsc2hs-src",
                    "/nix/hsc2hs",
                    "--hackage-security-src",
                    "/nix/hackage-security",
                    "--hpc-bin-src",
                    "/nix/hpc-bin",
                    "--tarball-dir",
                    str(tdir),
                    "--root",
                    str(root),
                ]
                self.assertEqual(mod.main(), 0)
            finally:
                sys.argv = old
            git_line = re.compile(r"(?m)^(source-repository-package|  type: git)\s*$")
            for path in sorted(root.glob("cabal.project.stage*")):
                text = path.read_text(encoding="utf-8")
                self.assertIsNone(git_line.search(text), path.name)
                for line in text.splitlines():
                    s = line.strip()
                    if s.startswith("https://hackage.haskell.org/package/"):
                        self.fail(f"active hackage URL left in {path.name}: {s}")
            stage0 = (root / "cabal.project.stage0").read_text(encoding="utf-8")
            self.assertIn("/nix/cabal/Cabal", stage0)
            self.assertIn("/nix/cabal/cabal-install", stage0)
            self.assertIn("/nix/hackage-security/hackage-security", stage0)
            stage1 = (root / "cabal.project.stage1").read_text(encoding="utf-8")
            self.assertIn("/nix/hsc2hs", stage1)
            self.assertIn("hsc2hs: see source-repository-package below", stage1)
            self.assertIn(str(tdir / "unix-2.8.8.0.tar.gz"), stage1)


if __name__ == "__main__":
    unittest.main()
