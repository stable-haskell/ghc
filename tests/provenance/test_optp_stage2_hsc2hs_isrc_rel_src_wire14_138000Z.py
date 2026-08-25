#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""138000Z: wire-14 production hsc2hs -isrc + relative *-source/src import path."""
from __future__ import annotations

import hashlib
import importlib.util
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T143500Z-0020-p-det-optp-stage2-hsc2hs-isrc-rel-src-wire-14-post"
)
WIRE14 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T131800Z-0020-p-det-optp-stage2-hsc2hs-isrc-pkgroot-standing-auth-wire-14"
)
BASE = EV / "base_optp_out_stable.py"
OUT = (
    "/nix/store/yjjfbykkhp9kki9b97q5p044s8b1v2wp-ghc-jvm-native-oracle-9.14"
)
SRC = "/nix/store/6qyyjmklz3yi5d4yga0p4a07mp2870i1-source"
SRC_SRC = f"{SRC}/src"
GHC = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
TMP = (
    f"{OUT}/stage2/build/host/aarch64-apple-darwin/"
    "hsc2hs-0.68.10-hsc2hs/build/hsc2hs/hsc2hs-tmp"
)
AUTOGEN = (
    f"{OUT}/stage2/build/host/aarch64-apple-darwin/"
    "hsc2hs-0.68.10-hsc2hs/build/hsc2hs/autogen"
)
MODULES = [
    "C",
    "Common",
    "CrossCodegen",
    "DirectCodegen",
    "Flags",
    "HSCParser",
    "ATTParser",
    "UtilsCodegen",
    "Compat.ResponseFile",
    "Compat.TempFile",
]


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_hsc2hs_" + path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def _production_configure_argv(tmp: str, autogen: str, macros: str) -> list[str]:
    rel_src = os.path.relpath(SRC_SRC, tmp)
    return [
      "-package-env=-",
      "--make",
      "-no-hs-main",
      "-outputdir",
      tmp,
      "-odir",
      tmp,
      "-isrc",
      "-i",
      rel_src,
      "-i",
      autogen,
      "-optP-include",
      "-optP" + macros,
      "-XHaskell2010",
      *MODULES,
  ]


class Hsc2hsIsrcRelSrcWire14FailFirstTests(unittest.TestCase):
    def test_production_rel_src_realpath(self) -> None:
        if not Path(TMP).is_dir():
            self.skipTest("wire-14 incomplete out missing")
        rel = os.path.relpath(SRC_SRC, TMP)
        self.assertIn("-source/src", rel)
        self.assertEqual(os.path.realpath(os.path.join(TMP, rel)), SRC_SRC)

    def test_base_discover_ignores_relative_src(self) -> None:
        base = _load(BASE)
        argv = _production_configure_argv(TMP, AUTOGEN, f"{AUTOGEN}/cabal_macros.h")
        ips = base.argv_import_paths(argv)
        disc = base.discover_hs_source_dir(
            ips, argv, os.path.realpath(TMP), "src"
        )
        self.assertIsNone(disc)

    def test_live_discover_from_relative_src(self) -> None:
        if not Path(TMP).is_dir():
            self.skipTest("wire-14 incomplete out missing")
        live = _load(LIVE)
        argv = _production_configure_argv(TMP, AUTOGEN, f"{AUTOGEN}/cabal_macros.h")
        ips = live.argv_import_paths(argv)
        disc = live.discover_hs_source_dir(
            ips, argv, os.path.realpath(TMP), "src"
        )
        self.assertEqual(SRC_SRC, disc)

    def test_live_absolutize_isrc_from_relative_import(self) -> None:
        if not Path(TMP).is_dir():
            self.skipTest("wire-14 incomplete out missing")
        live = _load(LIVE)
        rel_src = os.path.relpath(SRC_SRC, TMP)
        argv = ["-isrc", "-i", rel_src, "-i", AUTOGEN]
        out = live.absolutize_non_optp_path_args(argv, TMP)
        self.assertEqual(
            [live.attached_i_include(SRC_SRC), live.attached_i_include(SRC_SRC), "-i", AUTOGEN],
            out,
        )

    def test_boundary_absolute_source_root_still_works(self) -> None:
        live = _load(LIVE)
        argv = [
            "-isrc",
            "-i",
            SRC,
            "-i",
            "/tmp/autogen",
        ]
        disc = live.discover_hs_source_dir(
            live.argv_import_paths(argv), argv, TMP, "src"
        )
        self.assertEqual(SRC_SRC, disc)

    def test_offline_ghc_no_82272_after_live_transform(self) -> None:
        if not Path(GHC).is_file() or not Path(SRC_SRC).is_dir():
            self.skipTest("pinned ghc or hsc2hs source missing")
        live = _load(LIVE)
        with tempfile.TemporaryDirectory(prefix="optp-hsc2hs-ghc-rel-") as td:
            root = Path(td)
            build = root / "b"
            tmp = build / "hsc2hs-tmp"
            ag = build / "autogen"
            for p in (tmp, ag):
                p.mkdir(parents=True)
            mac = ag / "cabal_macros.h"
            mac.write_bytes(b"#define X 1\n")
            argv = _production_configure_argv(str(tmp), str(ag), str(mac))
            res = live.transform(argv, str(root), str(tmp))
            rsp = root / "hsc2hs.rsp"
            rsp.write_text(live.escape_args(res.argv), encoding="utf-8")
            proc = subprocess.run(
                [GHC, "@" + str(rsp)],
                cwd=str(tmp),
                capture_output=True,
                text=True,
                timeout=120,
            )
            blob = proc.stderr + proc.stdout
            self.assertNotIn("GHC-82272", blob)
            self.assertNotIn("cannot be found locally", blob)


class Hsc2hsIsrcRelSrcWire14EvidenceTests(unittest.TestCase):
    def test_wire14_falsified_revision_37(self) -> None:
        diag = (EV / "diagnosis.md").read_text(encoding="utf-8")
        self.assertIn("production-falsified", diag)
        self.assertIn("GHC-82272", diag)
        self.assertIn("relative", diag)

    def test_pins(self) -> None:
        self.assertTrue(BASE.is_file())
        live_sha = hashlib.sha256(LIVE.read_bytes()).hexdigest()
        base_sha = hashlib.sha256(BASE.read_bytes()).hexdigest()
        self.assertNotEqual(live_sha, base_sha)

    def test_wire14_supervision_valid(self) -> None:
        footer = (WIRE14 / "supervise.stdout").read_text(encoding="utf-8").splitlines()[-1]
        self.assertIn("done exit=1", footer)


if __name__ == "__main__":
    unittest.main()
