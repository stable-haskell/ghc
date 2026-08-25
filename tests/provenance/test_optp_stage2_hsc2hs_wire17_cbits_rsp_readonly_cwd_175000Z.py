#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wire 17: hsc2hs cbits Cc @rsp from read-only package cwd (175000Z).

Fail-first characterization of the post-Main OptPOutStableError seam after
Revision 40 cleared GHC-82272. Live helper must raise
``response file shadow root not writable`` for Cabal ``-c`` / ``no_out_optp``
``@rsp`` when process cwd is the read-only hsc2hs package store source.

No semantic fix in this file. See
``oracle/0001/evidence/2026-08-25T174600Z-0020-p-det-optp-stage2-hsc2hs-bare-i-reset-standing-auth-wire-17/OPTPOUT-ANALYSIS.md``.
"""
from __future__ import annotations

import hashlib
import importlib.util
import os
import shutil
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T174600Z-0020-p-det-optp-stage2-hsc2hs-bare-i-reset-standing-auth-wire-17"
)
PKG_SOURCE = Path("/nix/store/6qyyjmklz3yi5d4yga0p4a07mp2870i1-source")
LIVE_SHA = (
    "88f790350c9b4ee656cfcc3bf97adc563088035077338cbee89a6bfda5032c70"
)
MSG = "response file shadow root not writable"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_w17_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _cc_argv(odir: str, autogen: str) -> list[str]:
    return [
        "-c",
        "cbits/utils.c",
        "-odir",
        odir,
        "-I" + autogen,
        "-hide-all-packages",
        "-Wall",
    ]


class Wire17Hsc2hsCbitsRspReadonlyCwd(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert EV.is_dir()
        assert _sha256(LIVE) == LIVE_SHA
        assert PKG_SOURCE.is_dir()
        assert (PKG_SOURCE / "cbits" / "utils.c").is_file()
        assert not os.access(PKG_SOURCE, os.W_OK)
        cls.live = _load(LIVE)

    def test_analysis_and_excerpt_committed(self) -> None:
        self.assertTrue((EV / "OPTPOUT-ANALYSIS.md").is_file())
        excerpt = (EV / "hsc2hs-package.log.excerpt.txt").read_text(encoding="utf-8")
        self.assertIn("[12 of 12] Compiling Main", excerpt)
        self.assertIn("OptPOutStableError", excerpt)
        pkg = (EV / "hsc2hs-package.log").read_text(encoding="utf-8")
        self.assertEqual(pkg, excerpt)

    def test_cc_rsp_readonly_cwd_raises_shadow_root_not_writable(self) -> None:
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-rsp-")
        self.addCleanup(td.cleanup)
        out = Path(td.name) / "out"
        base = (
            out
            / "stage2/build/host/aarch64-apple-darwin/hsc2hs-0.68.10-hsc2hs/build/hsc2hs"
        )
        tmp = base / "hsc2hs-tmp"
        autogen = base / "autogen"
        tmp.mkdir(parents=True)
        autogen.mkdir(parents=True)
        (autogen / "cabal_macros.h").write_text("/* macros */\n", encoding="utf-8")
        argv = _cc_argv(str(tmp), str(autogen))
        rsp = Path(td.name) / "cc.rsp"
        rsp.write_text(mod.escape_args(argv), encoding="utf-8")
        user = ["@" + str(rsp)]
        self.assertEqual(mod.resolve_transform_branch(argv, str(out)), ("no_out_optp", 0))
        created: list[str] = []
        with self.assertRaises(mod.OptPOutStableError) as ctx:
            mod.ghc_argv_after_transform(
                user,
                str(out),
                str(PKG_SOURCE),
                had_response_file=True,
                created=created,
            )
        self.assertEqual(str(ctx.exception), MSG)

    def test_cc_direct_no_rsp_ok_keeps_relative_c(self) -> None:
        """Boundary: without @rsp the no_out_optp path must not fail-closed."""
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-direct-")
        self.addCleanup(td.cleanup)
        out = Path(td.name) / "out"
        base = (
            out
            / "stage2/build/host/aarch64-apple-darwin/hsc2hs-0.68.10-hsc2hs/build/hsc2hs"
        )
        tmp = base / "hsc2hs-tmp"
        autogen = base / "autogen"
        tmp.mkdir(parents=True)
        autogen.mkdir(parents=True)
        argv = _cc_argv(str(tmp), str(autogen))
        created: list[str] = []
        args, sdirs, ecwd = mod.ghc_argv_after_transform(
            argv,
            str(out),
            str(PKG_SOURCE),
            had_response_file=False,
            created=created,
        )
        self.assertEqual(sdirs, [])
        self.assertIsNone(ecwd)
        self.assertIn("cbits/utils.c", args)

    def test_cc_optp_identify_source_dirs_boundary(self) -> None:
        """Boundary: -c + $out -optP is not the production Cc class."""
        mod = self.live
        td = tempfile.TemporaryDirectory(prefix="w17-cc-optp-")
        self.addCleanup(td.cleanup)
        out = Path(td.name) / "out"
        base = (
            out
            / "stage2/build/host/aarch64-apple-darwin/hsc2hs-0.68.10-hsc2hs/build/hsc2hs"
        )
        tmp = base / "hsc2hs-tmp"
        autogen = base / "autogen"
        tmp.mkdir(parents=True)
        autogen.mkdir(parents=True)
        macros = autogen / "cabal_macros.h"
        macros.write_text("/* macros */\n", encoding="utf-8")
        argv = _cc_argv(str(tmp), str(autogen)) + [
            "-optP-include",
            "-optP" + str(macros),
        ]
        self.assertEqual(
            mod.resolve_transform_branch(argv, str(out)),
            ("identify_source_dirs", 7),
        )
        created: list[str] = []
        with self.assertRaises(mod.OptPOutStableError) as ctx:
            mod.ghc_argv_after_transform(
                argv,
                str(out),
                str(PKG_SOURCE),
                had_response_file=False,
                created=created,
            )
        self.assertEqual(str(ctx.exception), "source dir is not writable")


if __name__ == "__main__":
    unittest.main()
