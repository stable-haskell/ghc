#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Close REV43-FAIL-ADV-P1-01: bounded time-1.15 HsCpp argv characterization.

Uses preserved 070000Z forensics to prove configure-generated HsTimeConfig.h
exists under real ``$out/.../build/lib/include`` while Rev43 ``include_dir``
SHADOW was empty, and that Rev44 materializes that header into the rewritten
``-I`` shadow. ghc-internal ``build/include`` success under Rev43 remains FACT.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "nix/optp_out_stable.py"
EV070 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T070000Z-0020-rev43-first-realization-standing-auth"
)
EV073 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T073500Z-0020-rev43-first-realization-failure-adversarial-review"
)
FORENSICS = ROOT / ".cache/forensics/rev43-first-070000Z/1rx48znv-incomplete"
TIME_INCLUDE_REL = (
    "stage2/build/host/aarch64-apple-darwin/time-1.15/build/lib/include"
)
GHI_INCLUDE_REL = (
    "stage2/build/host/aarch64-apple-darwin/ghc-internal-9.1400.0/build/include"
)
REV43_SHA = (
    "d0919f64ecab63599c5f574532e37aa8f39e6638243bf89d0b1978dcb5a77cf3"
)
REV44_SHA = (
    "a962967f282eb5de1b08289e44c5368fc3818c8d66d310171de02ceba1c7e5e9"
)
OUT = "/nix/store/1rx48znvjikffx7m7vax0fzi9zh3sck6-ghc-jvm-native-oracle-9.14"
SHADOW = ".p-det-optp-out-stable"
REV43_HEAD = "e477b50"


def _load_path(path: Path):
    spec = importlib.util.spec_from_file_location(f"optp_{path.stem}", path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _load_rev43(tmp: Path) -> object:
    proc = subprocess.run(
        ["git", "show", f"{REV43_HEAD}:nix/optp_out_stable.py"],
        cwd=ROOT,
        check=True,
        capture_output=True,
    )
    path = tmp / "optp_out_stable_rev43.py"
    path.write_bytes(proc.stdout)
    return _load_path(path)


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
    raise AssertionError(argv)


class Rev44BuildLibIncludeCharacterization080000ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load_path(HELPER)
        if hashlib.sha256(HELPER.read_bytes()).hexdigest() != REV44_SHA:
            raise unittest.SkipTest("Rev44 helper not wired")

    def test_forensics_hstimeconfig_under_build_lib_include(self) -> None:
        hdr = FORENSICS / TIME_INCLUDE_REL / "HsTimeConfig.h"
        if not hdr.is_file():
            self.skipTest("070000Z forensics time include dir not preserved")
        self.assertGreater(hdr.stat().st_size, 100)

    def test_forensics_ghc_internal_build_include_completed(self) -> None:
        for name in ("HsBaseConfig.h", "EventConfig.h"):
            p = FORENSICS / GHI_INCLUDE_REL / name
            self.assertTrue(p.is_file(), msg=name)

    def test_rev43_argv_rewrite_leaves_build_lib_include_shadow_empty(self) -> None:
        if not FORENSICS.is_dir():
            self.skipTest("070000Z forensics missing")
        with tempfile.TemporaryDirectory(prefix="rev44-char-rev43-") as td:
            rev43 = _load_rev43(Path(td))
            cwd = os.path.join(td, "cwd")
            os.makedirs(cwd)
            inc = f"{OUT}/{TIME_INCLUDE_REL}"
            outdir = f"{OUT}/stage2/build/host/aarch64-apple-darwin/time-1.15/build"
            argv = _stabilize(
                rev43,
                ["--make", "M", "-outputdir", outdir, "-I", inc],
                OUT,
                cwd,
            )
            pre = inc
            post = _i_val(argv)
            self.assertTrue(pre.startswith(OUT))
            self.assertTrue(post.startswith(SHADOW))
            self.assertIn("build/lib/include", post)
            shadow = Path(cwd) / post
            self.assertTrue(shadow.is_dir())
            self.assertFalse((shadow / "HsTimeConfig.h").is_file())

    def test_rev44_materializes_forensics_hstimeconfig_byte_exact(self) -> None:
        if not FORENSICS.is_dir():
            self.skipTest("070000Z forensics missing")
        with tempfile.TemporaryDirectory(prefix="rev44-char-rev44-") as td:
            cwd = os.path.join(td, "cwd")
            os.makedirs(cwd)
            inc = f"{OUT}/{TIME_INCLUDE_REL}"
            outdir = f"{OUT}/stage2/build/host/aarch64-apple-darwin/time-1.15/build"
            argv = _stabilize(
                self.mod,
                ["--make", "M", "-outputdir", outdir, "-I", inc],
                OUT,
                cwd,
            )
            post = _i_val(argv)
            shadow = Path(cwd) / post
            expected = (FORENSICS / TIME_INCLUDE_REL / "HsTimeConfig.h").read_bytes()
            self.assertEqual((shadow / "HsTimeConfig.h").read_bytes(), expected)

    def test_rev44_build_include_ghc_internal_still_materializes(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev44-char-ghi-") as td:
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

    def test_073500Z_review_permits_bounded_build_lib_include(self) -> None:
        r = json.loads((EV073 / "review.json").read_text(encoding="utf-8"))
        self.assertTrue(r["fix_permitted"])
        self.assertIn("build/lib/include", r["verdict"]["fix_permitted_scope"])

    def test_070000Z_measurements_label_inference_before_characterization(self) -> None:
        m = json.loads((EV070 / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["failure"]["hypothesis_label"], "INFERENCE")


if __name__ == "__main__":
    unittest.main()
