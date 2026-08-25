#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""141500Z contract: primop .hs-incl build-root causal characterization."""

from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T141500Z-0020-rev47-primop-hs-incl-build-root-causal-characterization"
)
FORENSICS = ROOT / ".cache/forensics/rev46-first-140000Z/8a2v95l9-incomplete"
OUT = "/nix/store/8a2v95l9vc5r8qx9cms4kw9d3c654df6-ghc-jvm-native-oracle-9.14"
GHC_BUILD_REL = "stage2/build/host/aarch64-apple-darwin/ghc-9.14/build"
DIR_BUILD_REL = "stage2/build/host/aarch64-apple-darwin/directory-1.3.10.0/build"
SHADOW = ".p-det-optp-out-stable"
REV46_HEAD = "6dd6635"
HEADER_SHA = (
    "8637973883d8c8288c3926ea77536a7a7ca5209aeccd0f076f05e2e1779857d8"
)


def _load_path(path: Path) -> object:
    spec = importlib.util.spec_from_file_location("optp", path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _load_rev46(tmp: Path) -> object:
    proc = subprocess.run(
        ["git", "show", f"{REV46_HEAD}:nix/optp_out_stable.py"],
        cwd=ROOT,
        check=True,
        capture_output=True,
    )
    path = tmp / "optp_out_stable_rev46.py"
    path.write_bytes(proc.stdout)
    return _load_path(path)


def _replay(mod: object, pkg_rel: str) -> dict:
    with tempfile.TemporaryDirectory(prefix="rev47-char-") as td:
        cwd = os.path.join(td, "cwd")
        os.makedirs(cwd)
        build_abs = f"{OUT}/{pkg_rel}"
        argv = ["ghc", "-I", build_abs, "-outputdir", build_abs, "-c", "x.hs"]
        roots = mod.writable_roots(cwd, OUT)
        created: list[str] = []
        new_argv, _, _ = mod.stabilize_out_rooted_includes_and_outdirs(
            argv, OUT, cwd, [cwd], roots, created
        )

        def i_val(a: list[str]) -> str:
            for i, x in enumerate(a):
                if x == "-I" and i + 1 < len(a):
                    return a[i + 1]
                if x.startswith("-I") and len(x) > 2:
                    return x[2:]
            raise AssertionError("no -I")

        shadow = Path(cwd) / SHADOW / Path(*pkg_rel.split("/"))
        names = sorted(p.name for p in shadow.iterdir()) if shadow.is_dir() else []
        return {"pre_i": i_val(argv), "post_i": i_val(new_argv), "shadow_files": names}


class Rev47PrimopHsInclBuildRootCharacterization141500ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not FORENSICS.is_dir():
            raise unittest.SkipTest("140000Z forensics not preserved")

    def test_141500Z_measurements_topology_and_named_only_unsafe(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["is_stage2_package_dist_build_suffix"])
        self.assertEqual(m["top_level_hs_incl_count_real"], 20)
        self.assertTrue(m["named_only_three_unsafe"])
        self.assertFalse(m["rev46_shadow_has_hs_incl"])
        self.assertEqual(
            m["bounded_rev47_scope"],
            "extend_same_six_part_topology_materializer_to_top_level_regular_dot_hs_incl",
        )

    def test_rev46_replay_ghc_shadow_empty_hs_incl(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-char-") as td:
            rev46 = _load_rev46(Path(td))
            ghc = _replay(rev46, GHC_BUILD_REL)
        self.assertIn(OUT, ghc["pre_i"])
        self.assertIn("ghc-9.14/build", ghc["pre_i"])
        self.assertTrue(ghc["post_i"].startswith(SHADOW))
        self.assertEqual(ghc["shadow_files"], [])

    def test_rev46_replay_directory_shadow_has_hsdirectoryconfig(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev47-char-") as td:
            rev46 = _load_rev46(Path(td))
            d = _replay(rev46, DIR_BUILD_REL)
        self.assertIn("HsDirectoryConfig.h", d["shadow_files"])
        hsd = FORENSICS / DIR_BUILD_REL / "HsDirectoryConfig.h"
        self.assertEqual(
            hashlib.sha256(hsd.read_bytes()).hexdigest(), HEADER_SHA
        )

    def test_forensics_shared_build_root_has_all_three_primops(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        for name, meta in m["missing_at_failure"].items():
            path = FORENSICS / m["shared_build_root_rel"] / name
            self.assertTrue(path.is_file(), name)
            self.assertEqual(path.stat().st_size, meta["bytes"])
            self.assertEqual(
                hashlib.sha256(path.read_bytes()).hexdigest(), meta["sha256"]
            )


if __name__ == "__main__":
    unittest.main()
