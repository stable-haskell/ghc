#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""101500Z: hpc-bin -iapp include must stay attached -i{abs} under shadow exec_cwd."""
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
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T101500Z-0020-p-det-optp-stage2-hpc-bin-app-include-attached"
)
BASE = EV / "base_optp_out_stable.py"
BASE_SHA = "ef2a80fb9eed1c117238bc7dfdf8bb172332581a27697e3e5c2c5b8818ea5c33"
LIVE_SHA = "2ac2acc0c74578dc9e30db6df68ff01e189ae92db27ce58ae69a7e36d4c0157b"
CWD = "/nix/store/an5jpyihbmgih4hyh0n0kjlvmfamvsmv-source"
GHC = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_iapp_att_" + path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def _hpc_bin_topology():
    td = tempfile.TemporaryDirectory(prefix="optp-iapp-att-")
    root = Path(td.name)
    src_pkg = root / "nix/store/an5jpyihbmgih4hyh0n0kjlvmfamvsmv-source"
    (src_pkg / "app").mkdir(parents=True)
    (src_pkg / "app" / "Main.hs").write_text(
        "module Main where\nmain :: IO ()\nmain = pure ()\n", encoding="utf-8"
    )
    (src_pkg / "src").mkdir(parents=True)
    out_root = root / "out"
    build = out_root / "stage2/build/host/aarch64-apple-darwin/hpc-bin-0.69-hpc/build/hpc"
    build.mkdir(parents=True)
    macros = build / "autogen/cabal_macros.h"
    macros.parent.mkdir(parents=True)
    macros.write_bytes(b"#define PDET_HPC_BIN 1\n")
    cwd = str(src_pkg.resolve())
    out = str(out_root)
    argv = [
        "-package-env=-",
        "--make",
        "-no-hs-main",
        "-outputdir",
        str(build / "hpc-tmp"),
        "-odir",
        str(build / "hpc-tmp"),
        "-i",
        "app",
        "-i",
        "src",
        "-i",
        str(build / "autogen"),
        "-optP-include",
        "-optP" + str(macros),
        "-XHaskell2010",
        "Main",
    ]
    exec_cwd = str((build / "hpc-tmp").resolve())
    os.makedirs(exec_cwd, exist_ok=True)
    return td, cwd, out, argv, exec_cwd


class HpcBinAppIncludeAttachedFailFirstTests(unittest.TestCase):
    def test_base_separate_i_app_in_absolutize(self) -> None:
        base = _load(BASE)
        out = base.absolutize_non_optp_path_args(["-i", "app", "-i", "src"], CWD)
        self.assertEqual(out[0], "-i")
        self.assertTrue(out[1].endswith("/app"), out)
        self.assertTrue(out[2].startswith("-i/") and out[2].endswith("/src"), out)

    def test_live_attached_i_app_offline_ghc(self) -> None:
        if not Path(GHC).is_file():
            self.skipTest("pinned ghc not available")
        td, cwd, _out, _argv, exec_cwd = _hpc_bin_topology()
        try:
            app_abs = str((Path(cwd) / "app").resolve())
            rsp = Path(td.name) / "live.rsp"
            live = _load(LIVE)
            rsp.write_text(live.escape_args(["--make", "-no-hs-main", "-i" + app_abs, "Main"]))
            proc = subprocess.run(
                [GHC, "@" + str(rsp)],
                cwd=exec_cwd,
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        finally:
            td.cleanup()

    def test_live_absolutize_uses_attached_i_app(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(["-i", "app", "-i", "src"], CWD)
        self.assertEqual(len([t for t in out if t.startswith("-i/") and t.endswith("/app")]), 1, out)
        self.assertEqual(len([t for t in out if t.startswith("-i/") and t.endswith("/src")]), 1, out)
        sep_app = [
            i
            for i, t in enumerate(out)
            if t == "-i" and i + 1 < len(out) and out[i + 1].endswith("/app")
        ]
        self.assertEqual(sep_app, [], out)

    def test_boundary_iapp_attached_token(self) -> None:
        live = _load(LIVE)
        out = live.absolutize_non_optp_path_args(["-iapp", "-isrc"], CWD)
        self.assertEqual(len(out), 2)
        self.assertTrue(all(t.startswith("-i/") for t in out), out)


class HpcBinAppIncludeAttachedEvidenceTests(unittest.TestCase):
    def test_pins_and_evidence(self) -> None:
        self.assertEqual(hashlib.sha256(BASE.read_bytes()).hexdigest(), BASE_SHA)
        self.assertEqual(hashlib.sha256(LIVE.read_bytes()).hexdigest(), LIVE_SHA)
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["live_helper_sha256"], LIVE_SHA)
        self.assertTrue(m["app_main_hs_present"])


if __name__ == "__main__":
    unittest.main()
