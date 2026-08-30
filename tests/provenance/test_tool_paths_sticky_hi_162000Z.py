#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Prove tool Paths sticky src_hash under simulated Nix hash-rewrite.

Characterization (green when preserved outs exist): check hi src_hash equals
md5(hs with declared→scratch substitution).

Failing-first (red until T1 implemented): normalize_tool_paths_hs_to_declared_out
must make compile-time bytes independent of which oracle hash Cabal wrote.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

BASE = Path("/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/hnaca7lav7psbmjab0wahxcqszlw9hd5-ghc-jvm-native-oracle-9.14")
BH = "0rrzas9hvjkyh0qm7aqimc4ks6sxk03x"
CH = "hnaca7lav7psbmjab0wahxcqszlw9hd5"
HS_REL = (
    "stage1/build/build/aarch64-apple-darwin/"
    "alex-3.5.4.0-e-alex-1d22a193a7589ac3c3b878e54f51e28277fe0a44bef28b03d379209537d80d25/"
    "build/alex/autogen/Paths_alex.hs"
)
EV = Path(
    "oracle/0001/evidence/2026-08-30T162000Z-0020-rev49-tool-paths-sticky-hi-proof"
)
ORACLE = "ghc-jvm-native-oracle-9.14"


def md5_bytes(b: bytes) -> str:
    return hashlib.md5(b).hexdigest()


def load_normalize_mod():
    path = Path("nix/tool_paths_out_normalize.py")
    if not path.is_file():
        return None
    spec = importlib.util.spec_from_file_location("tool_paths_out_normalize", path)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class ToolPathsStickyProofTests(unittest.TestCase):
    """Green characterization of 151800Z sticky mechanism."""

    @unittest.skipUnless(BASE.is_dir() and CHECK.is_dir(), "preserved outs absent")
    def test_fact_subst_md5_explains_check_src_hash(self) -> None:
        hs = (BASE / HS_REL).read_bytes()
        self.assertEqual(md5_bytes(hs), "c9549d8f55bded50464ab60f73b34487")
        self.assertEqual((CHECK / HS_REL).read_bytes(), hs)
        subst = hs.replace(BH.encode(), CH.encode())
        self.assertEqual(md5_bytes(subst), "c7355f9dcf0562e81121f058f9048cc2")
        char = json.loads((EV / "characterization.json").read_text(encoding="utf-8"))
        self.assertIn("T1_precompile_normalize_to_declared_out", char["candidate_fix_for_review"])

    def test_evidence_forbids_option_a_broaden(self) -> None:
        char = json.loads((EV / "characterization.json").read_text(encoding="utf-8"))
        self.assertIn("broaden_cabal_option_a_eeee", char["non_goals"])
        self.assertIs(char["ac6"], False)


class ToolPathsNormalizeFailingFirstTests(unittest.TestCase):
    """Red until nix/tool_paths_out_normalize.py implements T1."""

    def test_normalize_scratch_paths_to_declared_before_compile(self) -> None:
        mod = load_normalize_mod()
        self.assertIsNotNone(
            mod,
            "missing nix/tool_paths_out_normalize.py (T1 not implemented)",
        )
        assert mod is not None
        with tempfile.TemporaryDirectory() as td:
            autogen = Path(td) / "autogen"
            autogen.mkdir()
            body = (
                f'datadir = "/nix/store/{CH}-{ORACLE}/stage1/store/build/'
                f'aarch64-apple-darwin/lib/alex-3.5.4.0/share"\n'
                f'bindir = "/nix/store/{CH}-{ORACLE}/stage1/store/build/'
                f'aarch64-apple-darwin/bin"\n'
            )
            paths = autogen / "Paths_alex.hs"
            paths.write_text(body)
            # Cabal Paths must stay untouched (Option A separate).
            cabal = autogen / "Paths_Cabal.hs"
            cabal_body = (
                f'bindir = "/nix/store/{CH}-{ORACLE}/stage1/store/host/bin"\n'
            )
            cabal.write_text(cabal_body)
            declared = f"/nix/store/{BH}-{ORACLE}"
            argv = ["--make", f"-i{autogen}", "Paths_alex", "Main"]
            results = mod.normalize_tool_paths_hs_to_declared_out(
                argv, td, declared_out=declared
            )
            self.assertTrue(any(r.get("rewritten") for r in results))
            new = paths.read_text()
            self.assertIn(BH, new)
            self.assertNotIn(CH, new)
            self.assertEqual(md5_bytes(new.encode()), md5_bytes(
                body.replace(CH, BH).encode()
            ))
            # Negative: Cabal Paths not normalized by T1
            self.assertEqual(cabal.read_text(), cabal_body)

    def test_negative_noop_when_already_declared(self) -> None:
        mod = load_normalize_mod()
        self.assertIsNotNone(mod)
        assert mod is not None
        with tempfile.TemporaryDirectory() as td:
            autogen = Path(td) / "autogen"
            autogen.mkdir()
            declared = f"/nix/store/{BH}-{ORACLE}"
            body = f'datadir = "{declared}/stage1/store/build/lib/alex/share"\n'
            paths = autogen / "Paths_alex.hs"
            paths.write_text(body)
            results = mod.normalize_tool_paths_hs_to_declared_out(
                ["--make", f"-i{autogen}", "Paths_alex"],
                td,
                declared_out=declared,
            )
            self.assertTrue(results)
            self.assertFalse(results[0].get("rewritten"))
            self.assertEqual(paths.read_text(), body)

    def test_negative_paths_cabal_never_collected(self) -> None:
        mod = load_normalize_mod()
        self.assertIsNotNone(mod)
        assert mod is not None
        with tempfile.TemporaryDirectory() as td:
            autogen = Path(td) / "autogen"
            autogen.mkdir()
            cabal = autogen / "Paths_Cabal.hs"
            cabal.write_text(
                f'bindir = "/nix/store/{CH}-{ORACLE}/bin"\n'
            )
            found = mod.collect_tool_paths_hs_from_argv(
                ["--make", f"-i{autogen}", "Paths_Cabal"], td
            )
            self.assertEqual(found, [])

    def test_resolve_declared_out_from_real_drv(self) -> None:
        mod = load_normalize_mod()
        self.assertIsNotNone(mod)
        assert mod is not None
        drv = "/nix/store/crac99dks70nj5yjj8w21mcmwndbpgxn-ghc-jvm-native-oracle-9.14.drv"
        if not Path(drv).is_file():
            self.skipTest("oracle drv absent")
        out = mod.resolve_declared_out_from_drv(drv)
        self.assertEqual(
            out,
            "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-ghc-jvm-native-oracle-9.14",
        )

    def test_negative_resolve_refuses_bare_unmatched_out(self) -> None:
        mod = load_normalize_mod()
        self.assertIsNotNone(mod)
        assert mod is not None
        import os

        old_drv = os.environ.pop("GHC_JVM_ORACLE_DRV", None)
        old_out = os.environ.get("out")
        try:
            os.environ["out"] = f"/nix/store/{'z' * 32}-{ORACLE}"
            with self.assertRaises(ValueError):
                mod.resolve_declared_out(None)
            os.environ.pop("out", None)
            with self.assertRaises(ValueError):
                mod.resolve_declared_out(None)
        finally:
            if old_drv is not None:
                os.environ["GHC_JVM_ORACLE_DRV"] = old_drv
            if old_out is None:
                os.environ.pop("out", None)
            else:
                os.environ["out"] = old_out

    def test_make_fallback_scratch_matches_l1_check(self) -> None:
        mod = load_normalize_mod()
        self.assertIsNotNone(mod)
        assert mod is not None
        drv = "/nix/store/crac99dks70nj5yjj8w21mcmwndbpgxn-ghc-jvm-native-oracle-9.14.drv"
        declared = f"/nix/store/{BH}-{ORACLE}"
        scratch = f"/nix/store/{CH}-{ORACLE}"
        if not Path(drv).is_file():
            self.skipTest("oracle drv absent")
        self.assertEqual(mod.make_fallback_scratch(drv, declared), scratch)

    def test_resolve_from_live_out_first_build_and_check(self) -> None:
        mod = load_normalize_mod()
        self.assertIsNotNone(mod)
        assert mod is not None
        declared = f"/nix/store/{BH}-{ORACLE}"
        scratch = f"/nix/store/{CH}-{ORACLE}"
        drv = "/nix/store/crac99dks70nj5yjj8w21mcmwndbpgxn-ghc-jvm-native-oracle-9.14.drv"
        if not Path(drv).is_file():
            self.skipTest("oracle drv absent")
        self.assertEqual(mod.resolve_declared_out_from_live_out(declared), declared)
        self.assertEqual(mod.resolve_declared_out_from_live_out(scratch), declared)

if __name__ == "__main__":
    unittest.main()
