#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""103500Z: hpc-bin no_out_optp relative app/Main.hs must absolutize under hpc-tmp cwd."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T103500Z-0020-p-det-optp-stage2-hpc-bin-relative-main-abs"
)
WIRE10 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T101800Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-10"
)
BASE = EV / "base_optp_out_stable.py"
SRC = "/nix/store/an5jpyihbmgih4hyh0n0kjlvmfamvsmv-source"
GHC = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"
OUT = (
    "/nix/store/47n1h5fqpswj12kmbg8c11399iw6zdxb-ghc-jvm-native-oracle-9.14"
)
TMP = (
    f"{OUT}/stage2/build/host/aarch64-apple-darwin/"
    "hpc-bin-0.69-hpc/build/hpc/hpc-tmp"
)
MAIN_ABS = f"{SRC}/app/Main.hs"


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_rel_main_" + path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def _configure_check_argv() -> list[str]:
    return [
        "-package-env=-",
        "-i",
        f"{SRC}/app",
        "-i",
        f"{SRC}/src",
        "app/Main.hs",
    ]


class HpcBinRelativeMainAbsFailFirstTests(unittest.TestCase):
    def test_base_no_out_optp_leaves_relative_main(self) -> None:
        base = _load(BASE)
        argv = _configure_check_argv()
        res = base.transform(argv, OUT, TMP)
        self.assertIn("app/Main.hs", res.argv)
        self.assertNotIn(MAIN_ABS, res.argv)

    def test_live_no_out_optp_absolutizes_main(self) -> None:
        live = _load(LIVE)
        argv = _configure_check_argv()
        branch, _ = live.resolve_transform_branch(live.expand_response(argv), OUT)
        self.assertEqual(branch, "no_out_optp")
        res = live.transform(argv, OUT, TMP)
        self.assertEqual(res.argv[-1], MAIN_ABS)

    def test_live_cabal_make_absolutizes_main_with_shorthand_i(self) -> None:
        live = _load(LIVE)
        td = tempfile.TemporaryDirectory(prefix="optp-rel-main-make-")
        try:
            root = Path(td.name)
            out = root / "out"
            build = out / "stage2/build/host/aarch64-apple-darwin/hpc-bin-0.69-hpc"
            hpc = build / "build/hpc"
            tmp = hpc / "hpc-tmp"
            autogen = hpc / "autogen"
            for p in [tmp, autogen]:
                p.mkdir(parents=True)
            macros = autogen / "cabal_macros.h"
            macros.write_bytes(b"#define X 1\n")
            argv = [
                "-package-env=-",
                "--make",
                "-no-hs-main",
                "-outputdir",
                str(tmp),
                "-odir",
                str(tmp),
                "-i",
                "app",
                "-i",
                "src",
                "-i",
                f"{SRC}/app",
                "-i",
                f"{SRC}/src",
                "-optP-include",
                "-optP" + str(macros),
                "app/Main.hs",
            ]
            res = live.transform(argv, str(out), str(tmp))
            self.assertEqual(res.argv[-1], MAIN_ABS)
            joined = " ".join(res.argv)
            self.assertIn("-i" + f"{SRC}/app", joined)
            self.assertIn("-i" + f"{SRC}/src", joined)
        finally:
            td.cleanup()

    def test_boundary_infer_component_root_rejects_mixed_parents(self) -> None:
        live = _load(LIVE)
        root = live.infer_component_source_root(
            ["/nix/a/app", "/nix/b/src"]
        )
        self.assertIsNone(root)
        ok = live.infer_component_source_root([f"{SRC}/app", f"{SRC}/src"])
        self.assertEqual(ok, SRC)

    def test_offline_ghc_exact_error_without_abs(self) -> None:
        if not Path(GHC).is_file() or not Path(TMP).is_dir():
            self.skipTest("pinned ghc or wire-10 hpc-tmp missing")
        proc = subprocess.run(
            [GHC, "app/Main.hs"],
            cwd=TMP,
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 1)
        self.assertIn("Can't find app/Main.hs", proc.stderr)

    def test_offline_ghc_finds_abs_main(self) -> None:
        if not Path(GHC).is_file() or not Path(MAIN_ABS).is_file():
            self.skipTest("pinned ghc or hpc-bin source missing")
        proc = subprocess.run(
            [GHC, MAIN_ABS],
            cwd=TMP,
            capture_output=True,
            text=True,
        )
        self.assertNotIn("Can't find app/Main.hs", proc.stderr)


class HpcBinRelativeMainAbsEvidenceTests(unittest.TestCase):
    def test_wire10_falsified_101500Z(self) -> None:
        diag = (WIRE10 / "diagnosis.md").read_text(encoding="utf-8")
        self.assertIn("101500Z", diag)
        self.assertIn("no_out_optp", diag)
        m = json.loads((WIRE10 / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["wire_exit"], 1)
        self.assertTrue(m["cabal_syntax_140_140"])
        self.assertIn("Can't find app/Main.hs", m["hpc_bin_log_excerpt"])

    def test_pins_and_proposal_evidence(self) -> None:
        self.assertTrue(BASE.is_file())
        self.assertTrue((EV / "README.md").is_file())
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            m["base_helper_sha256"],
            hashlib.sha256(BASE.read_bytes()).hexdigest(),
        )
        self.assertEqual(m["production_cwd_class"], "hpc-tmp")
        self.assertEqual(m["production_branch_class"], "no_out_optp")


if __name__ == "__main__":
    unittest.main()
