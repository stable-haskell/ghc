#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Close REV44-FAIL-ADV-P1-01: bounded time-1.15 C Compiler argv characterization.

Uses preserved 090000Z forensics to prove static ``HsTime.h`` exists under real
``$out/stage2/src/time-1.15/lib/include`` while Rev44 ``include_dir`` SHADOW was
empty, and that Rev44 ``build/lib/include`` materialization succeeded.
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
EV090 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T090000Z-0020-rev44-first-realization-standing-auth"
)
EV093 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T093500Z-0020-rev44-first-realization-failure-adversarial-review"
)
FORENSICS = ROOT / ".cache/forensics/rev44-first-090000Z/wgnl1s17-incomplete"
SRC_INCLUDE_REL = "stage2/src/time-1.15/lib/include"
BLD_INCLUDE_REL = (
    "stage2/build/host/aarch64-apple-darwin/time-1.15/build/lib/include"
)
OUTDIR_REL = "stage2/build/host/aarch64-apple-darwin/time-1.15/build"
REV44_SHA = (
    "a962967f282eb5de1b08289e44c5368fc3818c8d66d310171de02ceba1c7e5e9"
)
OUT = "/nix/store/wgnl1s172sr9z76ihy86ddj5m2axsk4x-ghc-jvm-native-oracle-9.14"
SHADOW = ".p-det-optp-out-stable"
REV44_HEAD = "5a12502"
HSTIME_SHA = (
    "0d81dce4b10e23e9b075410b62fef871fac66b68976c98f913a3dfede37404bf"
)
HSTIMECONFIG_SHA = (
    "5a0d40697e45123ca2744afde15b9370e746b9db6bb18304ea6054ea15c285af"
)


def _load_path(path: Path):
    spec = importlib.util.spec_from_file_location(f"optp_{path.stem}", path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _load_rev44(tmp: Path) -> object:
    proc = subprocess.run(
        ["git", "show", f"{REV44_HEAD}:nix/optp_out_stable.py"],
        cwd=ROOT,
        check=True,
        capture_output=True,
    )
    path = tmp / "optp_out_stable_rev44.py"
    path.write_bytes(proc.stdout)
    return _load_path(path)


def _stabilize(mod, argv: list[str], out: str, cwd: str) -> list[str]:
    roots = mod.writable_roots(cwd, out)
    created: list[str] = []
    new_argv, _copyback, _exec = mod.stabilize_out_rooted_includes_and_outdirs(
        argv, out, cwd, [cwd], roots, created
    )
    return new_argv


def _i_paths(argv: list[str]) -> list[str]:
    paths: list[str] = []
    i = 0
    while i < len(argv):
        a = argv[i]
        if a == "-I" and i + 1 < len(argv):
            paths.append(argv[i + 1])
            i += 2
            continue
        if a.startswith("-I") and len(a) > 2:
            paths.append(a[2:])
            i += 1
            continue
        i += 1
    return paths


class Rev45Stage2SrcLibIncludeCharacterization100000ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load_path(HELPER)

    def test_forensics_hstime_under_stage2_src_lib_include(self) -> None:
        hdr = FORENSICS / SRC_INCLUDE_REL / "HsTime.h"
        if not hdr.is_file():
            self.skipTest("090000Z forensics HsTime.h not preserved")
        self.assertEqual(hashlib.sha256(hdr.read_bytes()).hexdigest(), HSTIME_SHA)
        self.assertEqual(hdr.stat().st_size, 558)

    def test_forensics_hstimeconfig_under_build_lib_include(self) -> None:
        hdr = FORENSICS / BLD_INCLUDE_REL / "HsTimeConfig.h"
        if not hdr.is_file():
            self.skipTest("090000Z forensics HsTimeConfig.h not preserved")
        self.assertEqual(hashlib.sha256(hdr.read_bytes()).hexdigest(), HSTIMECONFIG_SHA)

    def test_rev44_argv_rewrite_leaves_stage2_src_lib_include_shadow_empty(self) -> None:
        if not FORENSICS.is_dir():
            self.skipTest("090000Z forensics missing")
        with tempfile.TemporaryDirectory(prefix="rev45-char-rev44-") as td:
            rev44 = _load_rev44(Path(td))
            cwd = os.path.join(td, "cwd")
            os.makedirs(cwd)
            src_inc = f"{OUT}/{SRC_INCLUDE_REL}"
            bld_inc = f"{OUT}/{BLD_INCLUDE_REL}"
            outdir = f"{OUT}/{OUTDIR_REL}"
            argv = _stabilize(
                rev44,
                ["--make", "M", "-outputdir", outdir, "-I", src_inc, "-I", bld_inc],
                OUT,
                cwd,
            )
            posts = _i_paths(argv)
            self.assertEqual(len(posts), 2)
            src_post = next(p for p in posts if "stage2/src" in p)
            bld_post = next(p for p in posts if "build/lib/include" in p)
            self.assertTrue(src_inc.startswith(OUT))
            self.assertTrue(src_post.startswith(SHADOW))
            self.assertIn("stage2/src/time-1.15/lib/include", src_post)
            src_shadow = Path(cwd) / src_post
            bld_shadow = Path(cwd) / bld_post
            self.assertTrue(src_shadow.is_dir())
            self.assertFalse((src_shadow / "HsTime.h").is_file())
            self.assertTrue((bld_shadow / "HsTimeConfig.h").is_file())

    def test_093500Z_review_permits_bounded_stage2_src_lib_include(self) -> None:
        r = json.loads((EV093 / "review.json").read_text(encoding="utf-8"))
        self.assertTrue(r["fix_permitted"])
        self.assertIn("lib/include", r["verdict"]["fix_permitted_scope"])

    def test_090000Z_measurements_label_inference_before_characterization(self) -> None:
        m = json.loads((EV090 / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["failure"]["hypothesis_label"], "INFERENCE")


if __name__ == "__main__":
    unittest.main()
