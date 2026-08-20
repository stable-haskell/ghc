#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first: inject hashed hpc-0.7.0.2 into rewritten stage1 packages.

No compiler build. Forbids synthetic index, extra --allow-newer, hiding
installed hpc, upstream Makefile edits, and network.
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
FLAKE = ROOT / "flake.nix"
MAKEFILE = ROOT / "Makefile"
HACKAGE = ROOT / "nix/hackage-tarballs.nix"
SOURCES = ROOT / "sources/manifest.json"
STAGE1 = ROOT / "tests/provenance/fixtures/ghc-src/cabal.project.stage1"
PIN = ROOT / "oracle/0001/evidence/2026-08-20T144800Z-0020-hpc-0702-pin/hpc-0702-pin.json"
HPC_CABAL = ROOT / "oracle/0001/evidence/2026-08-20T142200Z-0020-cabal-7107-hpc-directory/hpc-0.7.0.2.cabal"
FIXTURES = ROOT / "tests/provenance/fixtures/ghc-src"
CI_PLAN = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T142200Z-0020-cabal-7107-hpc-directory/ci-job-85750584380-stage1-plan.txt"
)

HPC_URL = "https://hackage.haskell.org/package/hpc-0.7.0.2/hpc-0.7.0.2.tar.gz"
HPC_SHA256 = "f081380becd2836416eaa7cca507a124e1207bb2f825427ddf9151ca8f76b69d"
HPC_NAR = "sha256-8IE4C+zSg2QW6qfMpQehJOEge7L4JUJ935FRyo92tp0="
HPC_NIX32 = "17dnfs7wllcivxyl49gqn9xj1q94l43sbk57x8b690yjxh5ki0gh"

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


def stub_url_tarballs(root: Path, tdir: Path, *, skip_hpc: bool) -> None:
    for path in root.glob("cabal.project.stage*"):
        for line in path.read_text(encoding="utf-8").splitlines():
            s = line.strip()
            if s.startswith("https://hackage.haskell.org/package/") and s.endswith(".tar.gz"):
                name = s.rsplit("/", 1)[-1]
                if skip_hpc and name == "hpc-0.7.0.2.tar.gz":
                    continue
                (tdir / name).write_bytes(b"x")
    if not skip_hpc:
        for name in (
            "happy-lib-2.1.7.tar.gz",
            "happy-2.1.7.tar.gz",
            "alex-3.5.4.0.tar.gz",
        ):
            (tdir / name).write_bytes(b"x")


class Hpc0702Stage1InjectTests(unittest.TestCase):
    def test_pin_matches_ci_plan_and_cabal_metadata(self) -> None:
        pin = json.loads(PIN.read_text(encoding="utf-8"))
        pkg = pin["package"]
        self.assertEqual(pkg["canonical_url"], HPC_URL)
        self.assertIsNone(pkg["git_revision"])
        self.assertEqual(pkg["sha256"], HPC_SHA256)
        self.assertEqual(pkg["nar_hash_sri"], HPC_NAR)
        self.assertEqual(pkg["nix_base32"], HPC_NIX32)
        self.assertEqual(pkg["license"], "BSD-3-Clause")
        self.assertEqual(pkg["cabal_name"], "hpc")
        self.assertEqual(pkg["cabal_version"], "0.7.0.2")
        self.assertTrue(pkg["not_hpc_bin"])
        self.assertTrue(pkg["directory_1_3_10_0_satisfies"])
        cabal = HPC_CABAL.read_text(encoding="utf-8")
        self.assertIn("name:         hpc", cabal)
        self.assertIn("version:      0.7.0.2", cabal)
        self.assertIn("license:      BSD-3-Clause", cabal)
        self.assertIn("directory  >= 1.1   && < 1.4", cabal)
        digest = hashlib.sha256(HPC_CABAL.read_bytes()).hexdigest()
        self.assertEqual(digest, pkg["extracted_cabal_sha256"])
        plan = CI_PLAN.read_text(encoding="utf-8")
        self.assertIn("host hpc-0.7.0.2 (lib) (requires download & build)", plan)
        self.assertIn("host directory-1.3.10.0 (lib) (requires build)", plan)
        src = next(s for s in json.loads(SOURCES.read_text(encoding="utf-8"))["sources"] if s["id"] == "hpc-0.7.0.2")
        self.assertEqual(src["origin"], HPC_URL)
        self.assertEqual(src["sha256"], HPC_SHA256)
        self.assertEqual(src["nar_hash"], HPC_NAR)
        self.assertEqual(src["license"], "BSD-3-Clause")
        self.assertEqual(src["kind"], "hackage-tarball")
        nix = HACKAGE.read_text(encoding="utf-8")
        self.assertIn(HPC_URL, nix)
        self.assertIn(HPC_NIX32, nix)

    def test_upstream_stage1_fixture_still_omits_hpc_library(self) -> None:
        stage1 = STAGE1.read_text(encoding="utf-8")
        self.assertNotIn("hpc-0.7.0.2", stage1)
        self.assertIn("directory-1.3.10.0.tar.gz", stage1)

    def test_rewriter_injects_hashed_hpc_into_stage1_packages(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "src"
            tdir = Path(tmp) / "tarballs"
            tdir.mkdir()
            shutil.copytree(FIXTURES, root)
            stub_url_tarballs(root, tdir, skip_hpc=False)
            self.assertEqual(run_rewriter(root, tdir), 0)
            stage1 = (root / "cabal.project.stage1").read_text(encoding="utf-8")
            self.assertIn(str(tdir / "hpc-0.7.0.2.tar.gz"), stage1)
            self.assertRegex(stage1, r"(?m)^packages:\n  .*/hpc-0.7.0.2\.tar\.gz")
            self.assertNotIn("--allow-newer", stage1)
            self.assertEqual(stage1.count("allow-newer:"), 1)
            self.assertNotIn("hpc:*", stage1)
            self.assertNotIn("hide", stage1.lower())
            self.assertNotIn("01-index", stage1)
            self.assertNotIn("cabal update", stage1)
            fixture = STAGE1.read_text(encoding="utf-8")
            self.assertNotIn("hpc-0.7.0.2", fixture)

    def test_rewriter_fails_closed_without_hpc_sdist(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "src"
            tdir = Path(tmp) / "tarballs"
            tdir.mkdir()
            root.mkdir()
            # Stage1-only so missing hpc is the inject check, not stage2 URL rewrite.
            shutil.copy(STAGE1, root / "cabal.project.stage1")
            stub_url_tarballs(root, tdir, skip_hpc=True)
            self.assertFalse((tdir / "hpc-0.7.0.2.tar.gz").is_file())
            self.assertNotEqual(run_rewriter(root, tdir), 0)

    def test_recipe_forbids_synthetic_index_allow_newer_hide_makefile_network(self) -> None:
        nix = NIX.read_text(encoding="utf-8")
        flake = FLAKE.read_text(encoding="utf-8")
        rewriter = FILTER.read_text(encoding="utf-8")
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("hpc-0.7.0.2.tar.gz", rewriter)
        self.assertIn("cabal.project.stage1", rewriter)
        self.assertIn("inject", rewriter.lower())
        self.assertNotIn("--allow-newer", nix)
        self.assertNotIn("allow-newer", rewriter)
        self.assertNotIn("hide-installed", nix)
        self.assertNotIn("hide-installed", rewriter)
        self.assertNotIn("STAGE1_CABAL_BUILD", nix)
        self.assertNotIn("pkgs.git", nix)
        self.assertNotRegex(nix, r"(?m)^\s*cabal update\b")
        self.assertIn("--offline", nix)
        self.assertIn(
            'tarfile.open("_build/packages/hackage.haskell.org/01-index.tar.gz", "w:gz").close()',
            nix,
        )
        self.assertNotIn("index-state", rewriter)
        self.assertIn("ghc-hackage-offline-tarballs", flake)
        self.assertIn("native-ghc-prefetch", makefile)
        self.assertIn("nix build .#ghc-hackage-offline-tarballs", makefile)
        self.assertIn("--offline", makefile)

    def test_does_not_use_synthetic_01_index_as_the_hpc_bind(self) -> None:
        nix = NIX.read_text(encoding="utf-8")
        rewriter = FILTER.read_text(encoding="utf-8")
        self.assertNotIn("hpc/0.7.0.2/hpc.cabal", nix)
        self.assertNotIn("hpc/0.7.0.2/hpc.cabal", rewriter)
        self.assertNotIn("tarfile.TarInfo", rewriter)


if __name__ == "__main__":
    unittest.main()
