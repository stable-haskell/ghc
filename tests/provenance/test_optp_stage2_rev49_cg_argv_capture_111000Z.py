#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""111000Z: opt-in one-module stage1 Cabal ComponentsGraph argv/rsp capture.

Closes evidence_gap_live_stage1_componentsgraph_argv. Diagnostic only.
No daemon PID attribution, generic logger, or DynFlags flag-family change.
"""
from __future__ import annotations

import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"

SCHEMA_KEYS = frozenset(
    {
        "schema",
        "module",
        "initial_cwd",
        "exec_cwd",
        "post_rewrite_argv",
        "rewritten_rsp_contents",
        "rewritten_rsp_sha256",
        "ghc_returncode",
    }
)


def _load():
    spec = importlib.util.spec_from_file_location("optp_cg_argv_capture", LIVE)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def _clear_env() -> None:
    os.environ.pop("GHC_JVM_OPTP_CG_ARGV_CAPTURE", None)
    os.environ.pop("GHC_JVM_OPTP_CG_ARGV_CAPTURE_DIR", None)


class CgArgvCaptureTests(unittest.TestCase):
    def setUp(self) -> None:
        _clear_env()
        self.m = _load()

    def tearDown(self) -> None:
        _clear_env()

    def test_off_by_default(self) -> None:
        self.assertFalse(self.m.cg_argv_capture_enabled())
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_OPTP_CG_ARGV_CAPTURE_DIR"] = td
            self.m.emit_cg_argv_capture(
                initial_cwd=str(Path(td) / "stage1" / "Cabal"),
                out=td,
                expanded=[
                    "--make",
                    "-outputdir",
                    str(Path(td) / "stage1" / "build"),
                    "Distribution/Backpack/ComponentsGraph.hs",
                ],
                transformed=["-fobject-determinism", "--make"],
                exec_cwd=None,
                created=[],
                ghc_rc=0,
            )
            self.assertEqual(list(Path(td).glob("cg-argv-*.json")), [])

    def test_componentsgraph_stage1_only(self) -> None:
        os.environ["GHC_JVM_OPTP_CG_ARGV_CAPTURE"] = "1"
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_OPTP_CG_ARGV_CAPTURE_DIR"] = td
            # other module under stage1: no capture
            self.m.emit_cg_argv_capture(
                initial_cwd=str(Path(td) / "pkg"),
                out=td,
                expanded=[
                    "--make",
                    "-outputdir",
                    "/nix/store/x/stage1/build/Cabal/build",
                    "Distribution/Backpack/Configure.hs",
                ],
                transformed=["--make", "Distribution/Backpack/Configure.hs"],
                exec_cwd=None,
                created=[],
                ghc_rc=0,
            )
            self.assertEqual(list(Path(td).glob("cg-argv-*.json")), [])
            # ComponentsGraph but stage2 only: no capture
            self.m.emit_cg_argv_capture(
                initial_cwd=str(Path(td) / "pkg"),
                out=td,
                expanded=[
                    "--make",
                    "-outputdir",
                    "/nix/store/x/stage2/build/Cabal/build",
                    "Distribution/Backpack/ComponentsGraph.hs",
                ],
                transformed=[
                    "--make",
                    "Distribution/Backpack/ComponentsGraph.hs",
                ],
                exec_cwd=None,
                created=[],
                ghc_rc=0,
            )
            self.assertEqual(list(Path(td).glob("cg-argv-*.json")), [])
            # stage1 + ComponentsGraph: capture
            shadow = Path(td) / ".p-det-optp-out-stable"
            shadow.mkdir()
            rsp = shadow / "ghc.cgtest.rsp"
            rsp_body = b"-I/nix/store/vbraz0ir-test/stage1/build/autogen\n"
            rsp.write_bytes(rsp_body)
            self.m.emit_cg_argv_capture(
                initial_cwd=str(Path(td) / "pkg"),
                out=td,
                expanded=[
                    "--make",
                    "-outputdir",
                    "/nix/store/vbraz0ir-test/stage1/build/Cabal/build",
                    "Distribution/Backpack/ComponentsGraph.hs",
                ],
                transformed=[
                    "-fobject-determinism",
                    "@" + str(rsp),
                    "--make",
                    "Distribution/Backpack/ComponentsGraph.hs",
                ],
                exec_cwd=str(Path(td) / "pkg"),
                created=[str(rsp)],
                ghc_rc=0,
            )
            files = list(Path(td).glob("cg-argv-*.json"))
            self.assertEqual(len(files), 1)
            data = json.loads(files[0].read_text(encoding="utf-8"))
            self.assertTrue(SCHEMA_KEYS.issubset(data))
            self.assertEqual(data["schema"], "OptPCgArgvCapture v1")
            self.assertEqual(data["module"], "Distribution.Backpack.ComponentsGraph")
            self.assertIn(
                "Distribution/Backpack/ComponentsGraph.hs",
                data["post_rewrite_argv"],
            )
            self.assertEqual(len(data["rewritten_rsp_contents"]), 1)
            self.assertEqual(
                data["rewritten_rsp_contents"][0]["sha256"],
                data["rewritten_rsp_sha256"][0],
            )
            self.assertIn(
                "-I/nix/store/vbraz0ir-test/stage1/build/autogen",
                data["rewritten_rsp_contents"][0]["text"],
            )

    def test_module_name_token_also_matches(self) -> None:
        os.environ["GHC_JVM_OPTP_CG_ARGV_CAPTURE"] = "1"
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_OPTP_CG_ARGV_CAPTURE_DIR"] = td
            self.m.emit_cg_argv_capture(
                initial_cwd=td,
                out=td,
                expanded=[
                    "--make",
                    "-hidir",
                    "/out/stage1/host/Cabal-3.17.0.1/build",
                    "Distribution.Backpack.ComponentsGraph",
                ],
                transformed=[
                    "--make",
                    "Distribution.Backpack.ComponentsGraph",
                ],
                exec_cwd=None,
                created=[],
                ghc_rc=0,
            )
            self.assertEqual(len(list(Path(td).glob("cg-argv-*.json"))), 1)


if __name__ == "__main__":
    unittest.main()
