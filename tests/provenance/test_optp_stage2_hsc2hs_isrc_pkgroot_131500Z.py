#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""131500Z: hsc2hs cabal_make -isrc must resolve src/ via registered *-source root."""
from __future__ import annotations

import hashlib
import importlib.util
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T131500Z-0020-p-det-optp-stage2-hsc2hs-isrc-pkgroot"
)
BASE = EV / "base_optp_out_stable.py"
WIRE13 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T124800Z-0020-p-det-optp-stage2-libffi-c-src-keep-relative-standing-auth-wire-13"
)
OUT = (
    "/nix/store/w1z4x3mwmdygqn28qxfgwyyj1rxby0sd-ghc-jvm-native-oracle-9.14"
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


def _configure_argv(tmp: str, autogen: str, macros: str) -> list[str]:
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
        SRC,
        "-i",
        autogen,
        "-optP-include",
        "-optP" + macros,
        "-XHaskell2010",
        *MODULES,
    ]


class Hsc2hsIsrcPkgrootFailFirstTests(unittest.TestCase):
    def test_base_isrc_joins_tmp_src(self) -> None:
        base = _load(BASE)
        with tempfile.TemporaryDirectory(prefix="optp-hsc2hs-base-") as td:
            root = Path(td)
            build = root / "b"
            tmp = build / "hsc2hs-tmp"
            ag = build / "autogen"
            for p in (tmp, ag):
                p.mkdir(parents=True)
            mac = ag / "cabal_macros.h"
            mac.write_bytes(b"#define X 1\n")
            argv = _configure_argv(str(tmp), str(ag), str(mac))
            res = base.transform(argv, str(root), str(tmp))
            joined = " ".join(res.argv)
            self.assertIn(str(tmp), joined)
            self.assertIn("/src", joined)
            self.assertNotIn(SRC_SRC, joined)

    def test_live_isrc_discovers_nix_source_src(self) -> None:
        live = _load(LIVE)
        with tempfile.TemporaryDirectory(prefix="optp-hsc2hs-live-") as td:
            root = Path(td)
            build = root / "b"
            tmp = build / "hsc2hs-tmp"
            ag = build / "autogen"
            for p in (tmp, ag):
                p.mkdir(parents=True)
            mac = ag / "cabal_macros.h"
            mac.write_bytes(b"#define X 1\n")
            argv = _configure_argv(str(tmp), str(ag), str(mac))
            branch, _ = live.resolve_transform_branch(
                live.expand_response(argv), str(root)
            )
            self.assertEqual(branch, "cabal_make")
            res = live.transform(argv, str(root), str(tmp))
            self.assertIn(live.attached_i_include(SRC_SRC), res.argv)

    def test_boundary_separate_i_abs_src_becomes_attached(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(
            ["-i", SRC_SRC, "-i", "/tmp/autogen"], "/tmp/hsc2hs-tmp"
        )
        self.assertEqual([live.attached_i_include(SRC_SRC), "-i", "/tmp/autogen"], out)

    def test_offline_ghc_no_82272_after_live_transform(self) -> None:
        if not Path(GHC).is_file() or not Path(SRC_SRC).is_dir():
            self.skipTest("pinned ghc or hsc2hs source missing")
        live = _load(LIVE)
        with tempfile.TemporaryDirectory(prefix="optp-hsc2hs-ghc-") as td:
            root = Path(td)
            build = root / "b"
            tmp = build / "hsc2hs-tmp"
            ag = build / "autogen"
            for p in (tmp, ag):
                p.mkdir(parents=True)
            mac = ag / "cabal_macros.h"
            mac.write_bytes(b"#define X 1\n")
            argv = _configure_argv(str(tmp), str(ag), str(mac))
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


class Hsc2hsIsrcPkgrootEvidenceTests(unittest.TestCase):
    def test_wire13_falsified_shape(self) -> None:
        diag = (WIRE13 / "diagnosis.md").read_text(encoding="utf-8")
        self.assertIn("GHC-82272", diag)
        self.assertIn("CrossCodegen", diag)
        m = __import__("json").loads((WIRE13 / "measurements.json").read_text())
        self.assertTrue(m["hsc2hs_failed"])

    def test_pins(self) -> None:
        self.assertTrue(BASE.is_file())
        live_sha = hashlib.sha256(LIVE.read_bytes()).hexdigest()
        base_sha = hashlib.sha256(BASE.read_bytes()).hexdigest()
        self.assertNotEqual(live_sha, base_sha)


if __name__ == "__main__":
    unittest.main()
