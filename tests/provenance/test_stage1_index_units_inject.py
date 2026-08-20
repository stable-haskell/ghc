#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first: inject hashed stage1 index units next to hpc-0.7.0.2.

happy-lib-2.1.7, happy-2.1.7, alex-3.5.4.0. Stage1 only. No compiler build.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import re
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FILTER = ROOT / "nix/patch-cabal-projects.py"
NIX = ROOT / "nix/native-ghc.nix"
HACKAGE = ROOT / "nix/hackage-tarballs.nix"
SOURCES = ROOT / "sources/manifest.json"
MATRIX = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T153310Z-0020-ci-solver-matrix/matrix.json"
)
STAGE1 = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.stage1"
STAGE2 = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.stage2.common"
FIXTURES = ROOT / "tests/provenance/fixtures/ghc-src"
EV = ROOT / "oracle/0001/evidence/2026-08-20T153310Z-0020-ci-solver-matrix"

UNITS = (
    {
        "id": "happy-lib-2.1.7",
        "tarball": "happy-lib-2.1.7.tar.gz",
        "url": "https://hackage.haskell.org/package/happy-lib-2.1.7/happy-lib-2.1.7.tar.gz",
        "sha256": "f625b2c4a3f2b5fafa3c560fa8757502cc8de83d9a84c2692fc943380900f269",
        "nix32": "0sgj004khhy95xlw514s7pl8vk02fmssh3sn7kxgmdgjlg2b49gn",
        "nar": "sha256-9iWyxKPytfr6PFYPqHV1AsyN6D2ahMJpL8lDOAkA8mk=",
        "cabal_sha256": "e15498775b118d8985275573e2659d248e66f75e076f09adb85be38e4edfb0dd",
        "cabal_file": EV / "happy-lib-2.1.7.cabal",
        "license_spdx": "BSD-2-Clause",
        "license_cabal": "BSD-2-Clause",
        "name": "happy-lib",
        "version": "2.1.7",
    },
    {
        "id": "happy-2.1.7",
        "tarball": "happy-2.1.7.tar.gz",
        "url": "https://hackage.haskell.org/package/happy-2.1.7/happy-2.1.7.tar.gz",
        "sha256": "9e390f0ab082d11d46598f6215b2f6e8253059721860f81082409091532d7e2a",
        "nix32": "0aky5m9r3420h88ghq0qf9ck09g8ysr1aqlgb531vlc2n050yfcy",
        "nar": "sha256-njkPCrCC0R1GWY9iFbL26CUwWXIYYPgQgkCQkVMtfio=",
        "cabal_sha256": "aca19e09e9273b569cef189cb70f54958808a1f587ad96dc98fcccedd3b22aa4",
        "cabal_file": EV / "happy-2.1.7.cabal",
        "license_spdx": "BSD-2-Clause",
        "license_cabal": "BSD2",
        "name": "happy",
        "version": "2.1.7",
    },
    {
        "id": "alex-3.5.4.0",
        "tarball": "alex-3.5.4.0.tar.gz",
        "url": "https://hackage.haskell.org/package/alex-3.5.4.0/alex-3.5.4.0.tar.gz",
        "sha256": "a9ea70f2c4900e685312cf330d1fe955a3e8f00acd1328d463ae150481d28ade",
        "nix32": "1plasa0h85dfcga2h4yd1bqfi8smx4ghscyg299nh3lhqkr71sm9",
        "nar": "sha256-qepw8sSQDmhTEs8zDR/pVaPo8ArNEyjUY64VBIHSit4=",
        "cabal_sha256": "38b3481bb0d5eb58c9dd6579e7904859372c3c0c82a8db86e58177649c289621",
        "cabal_file": EV / "alex-3.5.4.0.cabal",
        "license_spdx": "BSD-3-Clause",
        "license_cabal": "BSD3",
        "name": "alex",
        "version": "3.5.4.0",
    },
)

STAGE2_ONLY = ("happy-2.1.5.tar.gz", "happy-lib-2.1.5.tar.gz", "alex-3.5.2.0.tar.gz")
STAGE1_ONLY_TARBALLS = tuple(u["tarball"] for u in UNITS)

spec = importlib.util.spec_from_file_location("patch_cabal_projects", FILTER)
assert spec and spec.loader
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)


def run_rewriter(root: Path, tdir: Path) -> int:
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
        try:
            return mod.main()
        except SystemExit as exc:
            if exc.code is None:
                return 0
            if isinstance(exc.code, int):
                return exc.code
            return 1
    finally:
        sys.argv = old


def stub_url_tarballs(root: Path, tdir: Path, *, extras: bool) -> None:
    for path in root.glob("cabal.project.stage*"):
        for line in path.read_text(encoding="utf-8").splitlines():
            s = line.strip()
            if s.startswith("https://hackage.haskell.org/package/") and s.endswith(
                ".tar.gz"
            ):
                (tdir / s.rsplit("/", 1)[-1]).write_bytes(b"x")
    if extras:
        for name in STAGE1_ONLY_TARBALLS:
            (tdir / name).write_bytes(b"x")
        (tdir / "hpc-0.7.0.2.tar.gz").write_bytes(b"x")


class Stage1IndexUnitsInjectTests(unittest.TestCase):
    def test_matrix_pins_match_hackage_urls_hashes_cabal_and_spdx(self) -> None:
        matrix = json.loads(MATRIX.read_text(encoding="utf-8"))
        by = {p["id"]: p for p in matrix["stage1"]["index_sourced_downloads"]}
        sources = {
            s["id"]: s
            for s in json.loads(SOURCES.read_text(encoding="utf-8"))["sources"]
        }
        nix = HACKAGE.read_text(encoding="utf-8")
        for unit in UNITS:
            rec = by[unit["id"]]
            self.assertEqual(rec["url"], unit["url"])
            self.assertEqual(rec["tarball_sha256"], unit["sha256"])
            self.assertEqual(rec["nix_base32"], unit["nix32"])
            self.assertEqual(rec["nar_hash_sri"], unit["nar"])
            self.assertEqual(rec["cabal_sha256"], unit["cabal_sha256"])
            cabal = unit["cabal_file"].read_bytes()
            self.assertEqual(hashlib.sha256(cabal).hexdigest(), unit["cabal_sha256"])
            text = cabal.decode("utf-8")
            self.assertRegex(text, rf"(?m)^name:\s*{re.escape(unit['name'])}\s*$")
            self.assertIn(unit["license_cabal"], text)
            src = sources[unit["id"]]
            self.assertEqual(src["origin"], unit["url"])
            self.assertEqual(src["sha256"], unit["sha256"])
            self.assertEqual(src["nar_hash"], unit["nar"])
            self.assertEqual(src["license"], unit["license_spdx"])
            self.assertEqual(src["kind"], "hackage-tarball")
            self.assertEqual(src["version"], unit["version"])
            self.assertIn(unit["url"], nix)
            self.assertIn(unit["nix32"], nix)
            self.assertIn(f'"{unit["id"]}"', nix)

    def test_rewriter_injects_stage1_only_in_fixed_order_with_hpc(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "src"
            tdir = Path(tmp) / "tarballs"
            tdir.mkdir()
            shutil.copytree(FIXTURES, root)
            stub_url_tarballs(root, tdir, extras=True)
            self.assertEqual(run_rewriter(root, tdir), 0)
            stage1 = (root / "cabal.project.stage1").read_text(encoding="utf-8")
            self.assertRegex(
                stage1,
                r"(?m)^packages:\n"
                r"  .*/hpc-0.7.0.2\.tar\.gz\n"
                r"  .*/happy-lib-2.1.7\.tar\.gz\n"
                r"  .*/happy-2.1.7\.tar\.gz\n"
                r"  .*/alex-3.5.4.0\.tar\.gz\n",
            )
            for name in STAGE2_ONLY:
                self.assertNotIn(name, stage1)
            self.assertNotIn("--allow-newer", stage1)
            self.assertNotIn("01-index", stage1)
            stage2 = (root / "cabal.project.stage2.common").read_text(encoding="utf-8")
            self.assertIn(str(tdir / "happy-2.1.5.tar.gz"), stage2)
            self.assertIn(str(tdir / "alex-3.5.2.0.tar.gz"), stage2)
            self.assertNotIn("happy-2.1.7", stage2)
            self.assertNotIn("alex-3.5.4.0", stage2)
            self.assertNotIn("happy-lib-2.1.7", stage2)
            fixture1 = STAGE1.read_text(encoding="utf-8")
            fixture2 = STAGE2.read_text(encoding="utf-8")
            self.assertNotIn("happy-2.1.7", fixture1)
            self.assertNotIn("alex-3.5.4.0", fixture1)
            self.assertIn("happy-2.1.5.tar.gz", fixture2)
            self.assertNotIn("happy-2.1.7", fixture2)

    def test_rewriter_fails_closed_without_each_stage1_index_sdist(self) -> None:
        for missing in STAGE1_ONLY_TARBALLS:
            with self.subTest(missing=missing):
                with tempfile.TemporaryDirectory() as tmp:
                    root = Path(tmp) / "src"
                    tdir = Path(tmp) / "tarballs"
                    tdir.mkdir()
                    root.mkdir()
                    shutil.copy(STAGE1, root / "cabal.project.stage1")
                    stub_url_tarballs(root, tdir, extras=True)
                    (tdir / missing).unlink()
                    self.assertFalse((tdir / missing).is_file())
                    self.assertNotEqual(run_rewriter(root, tdir), 0)

    def test_recipe_forbids_cross_stage_versions_index_relax_patch_network(self) -> None:
        nix = NIX.read_text(encoding="utf-8")
        rewriter = FILTER.read_text(encoding="utf-8")
        self.assertIn("happy-lib-2.1.7.tar.gz", rewriter)
        self.assertIn("happy-2.1.7.tar.gz", rewriter)
        self.assertIn("alex-3.5.4.0.tar.gz", rewriter)
        self.assertIn("hpc-0.7.0.2.tar.gz", rewriter)
        self.assertIn("inject", rewriter.lower())
        self.assertIn("happy-2.1.7", nix)
        self.assertIn("alex-3.5.4.0", nix)
        self.assertIn("happy-lib-2.1.7", nix)
        self.assertNotIn("--allow-newer", nix)
        self.assertNotIn("hide-installed", nix)
        self.assertNotIn("STAGE1_CABAL_BUILD", nix)
        self.assertNotIn("pkgs.git", nix)
        self.assertIn("--offline", nix)
        self.assertIn(
            'tarfile.open("_build/packages/hackage.haskell.org/01-index.tar.gz", "w:gz").close()',
            nix,
        )
        self.assertNotIn("happy/2.1.7/happy.cabal", rewriter)
        hackage = HACKAGE.read_text(encoding="utf-8")
        self.assertIn('"happy-2.1.5"', hackage)
        self.assertIn('"alex-3.5.2.0"', hackage)
        self.assertIn('"happy-2.1.7"', hackage)
        self.assertIn('"alex-3.5.4.0"', hackage)


if __name__ == "__main__":
    unittest.main()
