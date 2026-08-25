#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""123900Z: libffi no_out_optp must keep relative .c; Haskell main-is still abs."""
from __future__ import annotations

import importlib.util
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T123900Z-0020-p-det-optp-stage2-libffi-c-src-keep-relative"
)
BASE = EV / "base_optp_out_stable.py"
WIRE12 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T120500Z-0020-p-det-optp-stage2-hpc-bin-relative-main-abs-standing-auth-wire-12"
)
OUT = (
    "/nix/store/47n1h5fqpswj12kmbg8c11399iw6zdxb-ghc-jvm-native-oracle-9.14"
)
GHC = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
CC = (
    "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang"
)
SRC = "/nix/store/an5jpyihbmgih4hyh0n0kjlvmfamvsmv-source"
TMP_HPC = (
    f"{OUT}/stage2/build/host/aarch64-apple-darwin/"
    "hpc-bin-0.69-hpc/build/hpc/hpc-tmp"
)
MAIN_ABS = f"{SRC}/app/Main.hs"


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_libffi_c_" + path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def _libffi_c_argv() -> list[str]:
    return [
        "-package-env=-",
        "-c",
        "-fPIC",
        "-odir",
        "build/src",
        "src/prep_cif.c",
        "-no-rts",
    ]


class LibffiCSrcKeepRelativeFailFirstTests(unittest.TestCase):
    def test_base_no_out_optp_absolutizes_c_source(self) -> None:
        base = _load(BASE)
        with tempfile.TemporaryDirectory(prefix="optp-libffi-c-base-") as td:
            root = Path(td)
            (root / "src").mkdir()
            (root / "src" / "prep_cif.c").write_text("int x;\n", encoding="utf-8")
            (root / "build" / "src").mkdir(parents=True)
            res = base.transform(_libffi_c_argv(), OUT, str(root))
            abs_c = str((root / "src" / "prep_cif.c").resolve())
            self.assertIn(abs_c, res.argv)

    def test_live_no_out_optp_keeps_relative_c_source(self) -> None:
        live = _load(LIVE)
        with tempfile.TemporaryDirectory(prefix="optp-libffi-c-live-") as td:
            root = Path(td)
            (root / "src").mkdir()
            (root / "src" / "prep_cif.c").write_text("int x;\n", encoding="utf-8")
            (root / "build" / "src").mkdir(parents=True)
            branch, _ = live.resolve_transform_branch(
                live.expand_response(_libffi_c_argv()), OUT
            )
            self.assertEqual(branch, "no_out_optp")
            res = live.transform(_libffi_c_argv(), OUT, str(root))
            self.assertIn("src/prep_cif.c", res.argv)
            self.assertFalse(
                any(
                    a.endswith("prep_cif.c") and a.startswith("/")
                    for a in res.argv
                )
            )

    def test_live_still_absolutizes_hpc_bin_main_hs(self) -> None:
        live = _load(LIVE)
        argv = [
            "-package-env=-",
            "-i",
            f"{SRC}/app",
            "-i",
            f"{SRC}/src",
            "app/Main.hs",
        ]
        res = live.transform(argv, OUT, TMP_HPC)
        self.assertEqual(res.argv[-1], MAIN_ABS)

    def test_offline_ghc_absolute_c_ignores_odir(self) -> None:
        if not Path(GHC).is_file() or not Path(CC).is_file():
            self.skipTest("pinned GHC/clang unavailable")
        with tempfile.TemporaryDirectory(prefix="optp-ghc-odir-") as td:
            root = Path(td)
            (root / "src").mkdir()
            (root / "build" / "src").mkdir(parents=True)
            src = root / "src" / "prep_cif.c"
            src.write_text("int prep_cif(void){return 1;}\n", encoding="utf-8")
            odir = root / "build" / "src"
            subprocess.run(
                [GHC, "-c", "-fPIC", "-odir", str(odir), "-pgmc", CC, str(src)],
                check=True,
                cwd=root,
            )
            self.assertTrue((root / "src" / "prep_cif.o").is_file())
            self.assertFalse((odir / "prep_cif.o").is_file())
            self.assertFalse((odir / "src" / "prep_cif.o").is_file())

    def test_offline_ghc_relative_c_honors_odir(self) -> None:
        if not Path(GHC).is_file() or not Path(CC).is_file():
            self.skipTest("pinned GHC/clang unavailable")
        with tempfile.TemporaryDirectory(prefix="optp-ghc-odir-rel-") as td:
            root = Path(td)
            (root / "src").mkdir()
            (root / "build" / "src").mkdir(parents=True)
            (root / "src" / "prep_cif.c").write_text(
                "int prep_cif(void){return 1;}\n", encoding="utf-8"
            )
            subprocess.run(
                [GHC, "-c", "-fPIC", "-odir", "build/src", "-pgmc", CC, "src/prep_cif.c"],
                check=True,
                cwd=root,
            )
            self.assertFalse((root / "src" / "prep_cif.o").is_file())
            self.assertTrue((root / "build" / "src" / "src" / "prep_cif.o").is_file())

    def test_wire12_facts_incidental_warnings_causal_object_path(self) -> None:
        pkg = EV / "libffi-clib-package.log"
        self.assertTrue(pkg.is_file())
        text = pkg.read_text(encoding="utf-8")
        self.assertIn("2 warnings generated.", text)
        self.assertIn("prep_cif.o: No such file or directory", text)
        self.assertIn("ffi_java_raw_size", text)
        m = WIRE12 / "measurements.json"
        self.assertTrue(m.is_file())
        # Successful prior logs also carry the same warning class.
        ok_log = ROOT / (
            "oracle/0001/evidence/"
            "2026-08-23T104000Z-0020-p-det-optp-stage2-libffi-no-out-optp-rsp-semantic-wire/"
            "captured/pxnbg7z82qmwviy70avjsql65yfyh8jn-ghc-jvm-native-oracle-9.14/"
            "stage2/logs/host/aarch64-apple-darwin/"
            "libffi-clib-3.5.2-5b7136032210c6a6043f23c131f562aec81019d6d7a720d6a992c62205c9977d"
        )
        ok = ok_log.read_text(encoding="utf-8")
        self.assertIn("2 warnings generated.", ok)
        self.assertIn("ffi_java_raw_size", ok)
        self.assertNotIn("prep_cif.o: No such file", ok)


if __name__ == "__main__":
    unittest.main()
