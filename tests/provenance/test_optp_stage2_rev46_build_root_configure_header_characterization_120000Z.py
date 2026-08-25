#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Close REV45-FAIL-ADV-P1-01: bounded directory HsCpp argv characterization.

Uses preserved 110000Z forensics to prove configure-generated HsDirectoryConfig.h
exists under real ``$out/.../build/`` (package dist root) while Rev45 ``include_dir``
SHADOW lacks that header, and that Rev43 ``build/include`` materialization is a
distinct suffix class.
"""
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
HELPER = ROOT / "nix/optp_out_stable.py"
EV110 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T110000Z-0020-rev45-first-realization-standing-auth"
)
EV120 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T120000Z-0020-rev46-build-root-configure-header-causal-characterization"
)
EV113 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T113500Z-0020-rev45-first-realization-failure-adversarial-review"
)
FORENSICS = ROOT / ".cache/forensics/rev45-first-110000Z/2vr9lgrr-incomplete"
BUILD_ROOT_REL = (
    "stage2/build/host/aarch64-apple-darwin/directory-1.3.10.0/build"
)
GHI_INCLUDE_REL = (
    "stage2/build/host/aarch64-apple-darwin/ghc-internal-9.1400.0/build/include"
)
OUT = "/nix/store/2vr9lgrrvg9g207hmvvlacffd7qfifj2-ghc-jvm-native-oracle-9.14"
SHADOW = ".p-det-optp-out-stable"
REV45_SHA = (
    "74777d73626516bf86945754e534a147c57b997cca29b25baf20a772a6c25d6d"
)
REV45_HEAD = "8c01773"
HEADER_SHA = (
    "8637973883d8c8288c3926ea77536a7a7ca5209aeccd0f076f05e2e1779857d8"
)


def _load_path(path: Path):
    spec = importlib.util.spec_from_file_location(f"optp_{path.stem}", path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _stabilize(mod, argv: list[str], out: str, cwd: str) -> list[str]:
    roots = mod.writable_roots(cwd, out)
    created: list[str] = []
    new_argv, _copyback, _exec = mod.stabilize_out_rooted_includes_and_outdirs(
        argv, out, cwd, [cwd], roots, created
    )
    return new_argv


def _i_val(argv: list[str]) -> str:
    for i, a in enumerate(argv):
        if a == "-I" and i + 1 < len(argv):
            return argv[i + 1]
        if a.startswith("-I") and len(a) > 2:
            return a[2:]
    raise AssertionError("no -I in argv")


def _load_rev45(tmp: Path) -> object:
    proc = subprocess.run(
        ["git", "show", f"{REV45_HEAD}:nix/optp_out_stable.py"],
        cwd=ROOT,
        check=True,
        capture_output=True,
    )
    path = tmp / "optp_out_stable_rev45.py"
    path.write_bytes(proc.stdout)
    return _load_path(path)


class Rev46BuildRootConfigureHeaderCharacterization120000ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.forensics_header = FORENSICS / BUILD_ROOT_REL / "HsDirectoryConfig.h"
        if not cls.forensics_header.is_file():
            raise unittest.SkipTest("110000Z forensics HsDirectoryConfig.h not preserved")
        cls.mod = _load_path(HELPER)

    def test_forensics_real_build_root_has_configure_header(self) -> None:
        m = json.loads((EV110 / "measurements.json").read_text(encoding="utf-8"))
        digest = hashlib.sha256(self.forensics_header.read_bytes()).hexdigest()
        self.assertEqual(digest, HEADER_SHA)
        self.assertEqual(m["failure"]["hsdirectoryconfig_sha256"], HEADER_SHA)
        self.assertFalse(m["failure"]["build_include_dir_exists"])

    def test_build_root_suffix_not_rev43_build_include_class(self) -> None:
        suffix = BUILD_ROOT_REL
        self.assertFalse(self.mod._is_build_include_suffix(suffix))
        self.assertFalse(self.mod._is_materialize_include_suffix(suffix))
        self.assertTrue(self.mod._is_stage2_package_dist_build_suffix(suffix))
        include_suffix = f"{OUT}/stage2/build/host/aarch64-apple-darwin/ghc-internal-9.1400.0/build/include"
        rel = self.mod.out_relative_suffix(include_suffix, OUT)
        assert rel is not None
        self.assertTrue(self.mod._is_build_include_suffix(rel))

    def test_rev45_transformed_i_shadow_lacks_hsdirectoryconfig(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev46-char-") as td:
            rev45 = _load_rev45(Path(td))
            cwd = os.path.join(td, "cwd")
            os.makedirs(cwd)
            inc = f"{OUT}/{BUILD_ROOT_REL}"
            outdir = inc
            argv = _stabilize(
                rev45,
                ["--make", "M", "-outputdir", outdir, "-I", inc],
                OUT,
                cwd,
            )
            pre = inc
            post = _i_val(argv)
            self.assertTrue(pre.startswith(OUT))
            self.assertTrue(post.startswith(SHADOW))
            shadow = Path(cwd) / post
            self.assertTrue(shadow.is_dir())
            self.assertFalse((shadow / "HsDirectoryConfig.h").is_file())

    def test_rev45_build_include_ghc_internal_still_materializes(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev46-char-ghi-") as td:
            cwd = os.path.join(td, "cwd")
            os.makedirs(cwd)
            inc = f"{OUT}/{GHI_INCLUDE_REL}"
            outdir = f"{OUT}/stage2/build/host/aarch64-apple-darwin/ghc-internal-9.1400.0/build"
            argv = _stabilize(
                self.mod,
                ["--make", "M", "-outputdir", outdir, "-I", inc],
                OUT,
                cwd,
            )
            shadow = Path(cwd) / _i_val(argv)
            self.assertTrue((shadow / "HsBaseConfig.h").is_file())

    def test_113500Z_review_permits_bounded_build_root(self) -> None:
        r = json.loads((EV113 / "review.json").read_text(encoding="utf-8"))
        self.assertTrue(r["fix_permitted"])
        self.assertIn("build/ root", r["verdict"]["fix_permitted_scope"])

    def test_120000Z_measurements_record_topology_argv(self) -> None:
        m = json.loads((EV120 / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(m["is_materialize_include_suffix"])
        self.assertTrue(m["rev43_build_include_distinct"])
        self.assertIn("directory-1.3.10.0/build", m["topology_argv"]["include_i"])


if __name__ == "__main__":
    unittest.main()
