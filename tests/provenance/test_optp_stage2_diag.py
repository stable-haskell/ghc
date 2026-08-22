#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-DIAG: proposed ARGV_SHAPE_ON_ERROR=True only.

Live helper stays False. No QUERY broaden. cleanup_shadow still absent
from main() finally. Fail-closed main emits OptPArgvShape with err=.
"""
from __future__ import annotations

import ast
import hashlib
import importlib.util
import io
import os
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/2026-08-22T320000Z-0020-p-det-optp-stage2-diag"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
LIVE_SHA = "a7af8e403bbe7baf09783a0f36d175e22830695bc6d9a4c0aab42263c7855b7c"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location(
        "optp_stage2_diag_" + path.stem, path
    )
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _query_tokens(path: Path) -> frozenset[str]:
    tree = ast.parse(path.read_text(encoding="utf-8"))
    for node in tree.body:
        if isinstance(node, ast.Assign):
            for t in node.targets:
                if isinstance(t, ast.Name) and t.id == "QUERY_PASSTHROUGH_TOKENS":
                    val = node.value
                    # frozenset({...}) is a Call, not a literal.
                    if (
                        isinstance(val, ast.Call)
                        and isinstance(val.func, ast.Name)
                        and val.func.id == "frozenset"
                        and len(val.args) == 1
                    ):
                        return frozenset(ast.literal_eval(val.args[0]))
                    return frozenset(ast.literal_eval(val))
    raise AssertionError("QUERY_PASSTHROUGH_TOKENS missing in " + str(path))


def _main_calls_cleanup_shadow_in_finally(path: Path) -> bool:
    src = path.read_text(encoding="utf-8")
    main_idx = src.index("def main(")
    finally_idx = src.index("finally:", main_idx)
    ret_idx = src.index("return rc", finally_idx)
    return "cleanup_shadow(" in src[finally_idx:ret_idx]


class Stage2DiagFlagTests(unittest.TestCase):
    def test_proposed_true_live_false(self) -> None:
        self.assertTrue(PROPOSED.is_file())
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        live = _load(LIVE)
        prop = _load(PROPOSED)
        self.assertFalse(live.ARGV_SHAPE_ON_ERROR)
        self.assertTrue(prop.ARGV_SHAPE_ON_ERROR)
        self.assertIn("ARGV_SHAPE_ON_ERROR = False", LIVE.read_text(encoding="utf-8"))
        self.assertIn("ARGV_SHAPE_ON_ERROR = True", PROPOSED.read_text(encoding="utf-8"))
        self.assertIn("P-DET-OPTP-STAGE2-DIAG", PROPOSED.read_text(encoding="utf-8"))

    def test_no_query_broaden(self) -> None:
        self.assertEqual(_query_tokens(LIVE), _query_tokens(PROPOSED))
        self.assertEqual(
            _query_tokens(LIVE),
            frozenset({"--numeric-version", "--print-libdir", "--abi-hash"}),
        )

    def test_lifecycle_no_cleanup_shadow_in_finally(self) -> None:
        self.assertFalse(_main_calls_cleanup_shadow_in_finally(LIVE))
        self.assertFalse(_main_calls_cleanup_shadow_in_finally(PROPOSED))
        for path in (LIVE, PROPOSED):
            src = path.read_text(encoding="utf-8")
            self.assertNotIn("cleanup_shadow(os.getcwd())", src)
            self.assertIn("Do not cleanup_shadow here", src)


class Stage2DiagMainTests(unittest.TestCase):
    def _tree(self, mod_path: Path):
        m = _load(mod_path)
        td = tempfile.TemporaryDirectory(prefix="optp-stage2-diag-")
        root = Path(td.name)
        out = root / "out"
        cwd = root / "cwd"
        out.mkdir()
        cwd.mkdir()
        macros = out / "cabal_macros.h"
        macros.write_bytes(b"#define X 1\n")
        fake = cwd / "fake-ghc"
        fake.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        fake.chmod(0o755)
        return m, td, out, cwd, macros, fake

    def test_proposed_fail_closed_emits_shape_err(self) -> None:
        m, td, out, cwd, macros, fake = self._tree(PROPOSED)
        try:
            old = os.getcwd()
            buf = io.StringIO()
            os.chdir(str(cwd))
            try:
                with redirect_stderr(buf):
                    rc = m.main(
                        [
                            "--real-ghc",
                            str(fake),
                            "--out",
                            str(out),
                            "--",
                            "-optP-include",
                            "-optP" + str(macros),
                        ]
                    )
            finally:
                os.chdir(old)
            self.assertEqual(rc, 2)
            err = buf.getvalue()
            self.assertIn("OptPOutStableError", err)
            self.assertIn("OptPArgvShape v1", err)
            self.assertIn("err=no-primary-source", err)
            self.assertNotIn(str(macros), err)
        finally:
            td.cleanup()

    def test_live_fail_closed_bare_banner_only(self) -> None:
        m, td, out, cwd, macros, fake = self._tree(LIVE)
        try:
            old = os.getcwd()
            buf = io.StringIO()
            os.chdir(str(cwd))
            try:
                with redirect_stderr(buf):
                    rc = m.main(
                        [
                            "--real-ghc",
                            str(fake),
                            "--out",
                            str(out),
                            "--",
                            "-optP-include",
                            "-optP" + str(macros),
                        ]
                    )
            finally:
                os.chdir(old)
            self.assertEqual(rc, 2)
            err = buf.getvalue()
            self.assertIn("OptPOutStableError", err)
            self.assertNotIn("OptPArgvShape", err)
            self.assertNotIn("err=", err)
        finally:
            td.cleanup()


if __name__ == "__main__":
    unittest.main()
