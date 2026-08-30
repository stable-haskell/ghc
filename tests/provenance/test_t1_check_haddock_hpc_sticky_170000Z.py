#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""T1 same-drv check residual: haddock/hpc Paths sticky src_hash (170000Z).

Characterization (green when preserved outs exist): check hi src_hash equals
md5(final hs with declared→scratch). T1 tool allowlist modules stay closed.

Failing-first (red until reviewed allowlist extension): normalize must rewrite
Paths_haddock_api / Paths_hpc_bin the same way as alex — without Cabal Option A.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

BASE = Path("/nix/store/g9glfjsysmzzlf81xsrqiipkskx06pna-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/016a94m0jv0h4v4sz1vl7i6vqnxslrv8-ghc-jvm-native-oracle-9.14")
BH = "g9glfjsysmzzlf81xsrqiipkskx06pna"
CH = "016a94m0jv0h4v4sz1vl7i6vqnxslrv8"
ORACLE = "ghc-jvm-native-oracle-9.14"
EV = Path(
    "oracle/0001/evidence/"
    "2026-08-30T170000Z-0020-rev49-tool-paths-t1-discovery-same-drv-nix-build-check-package"
)
CHAR = EV / "harvest" / "characterization.json"
ROOT = EV / "harvest" / "residual-root-vs-propagation.json"

HADDOCK_HS = (
    "stage2/build/host/aarch64-apple-darwin/haddock-api-2.33.0/"
    "build/autogen/Paths_haddock_api.hs"
)
HPC_HS = (
    "stage2/build/host/aarch64-apple-darwin/hpc-bin-0.69-hpc/build/hpc/"
    "hpc-tmp/.p-det-optp-out-stable/stage2/build/host/aarch64-apple-darwin/"
    "hpc-bin-0.69-hpc/build/hpc/autogen/Paths_hpc_bin.hs"
)
T1_CLOSED = (
    (
        "Paths_alex",
        "stage1/build/build/aarch64-apple-darwin/"
        "alex-3.5.4.0-e-alex-1d22a193a7589ac3c3b878e54f51e28277fe0a44bef28b03d379209537d80d25/"
        "build/alex/alex-tmp/Paths_alex.hi",
    ),
    (
        "Paths_hsc2hs",
        "stage1/build/host/aarch64-apple-darwin/hsc2hs-0.68.10-hsc2hs/"
        "build/hsc2hs/hsc2hs-tmp/Paths_hsc2hs.hi",
    ),
)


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


class T1CheckStickyCharacterizationTests(unittest.TestCase):
    """Green characterization of 170000Z residual."""

    @unittest.skipUnless(BASE.is_dir() and CHECK.is_dir(), "preserved outs absent")
    def test_fact_haddock_sticky_subst_explains_check_src_hash(self) -> None:
        hs = (BASE / HADDOCK_HS).read_bytes()
        self.assertEqual((CHECK / HADDOCK_HS).read_bytes(), hs)
        self.assertIn(BH.encode(), hs)
        self.assertNotIn(CH.encode(), hs)
        self.assertEqual(md5_bytes(hs), "0ff665f0df6b3b91c0e728bc2bda9ec0")
        sticky = md5_bytes(hs.replace(BH.encode(), CH.encode()))
        self.assertEqual(sticky, "7b75c04ffe979b448ced652597fab861")
        root = json.loads(ROOT.read_text(encoding="utf-8"))
        mods = {e["module"]: e for e in root["differing_paths_hi_modules"]}
        self.assertTrue(mods["Paths_haddock_api"]["src_c_matches_sticky_decl_to_scratch"])

    @unittest.skipUnless(BASE.is_dir() and CHECK.is_dir(), "preserved outs absent")
    def test_fact_hpc_bin_sticky_subst_explains_check_src_hash(self) -> None:
        hs = (BASE / HPC_HS).read_bytes()
        self.assertEqual((CHECK / HPC_HS).read_bytes(), hs)
        sticky = md5_bytes(hs.replace(BH.encode(), CH.encode()))
        self.assertEqual(md5_bytes(hs), "35d3f0215f34f19656700fd7997e8c3b")
        self.assertEqual(sticky, "8f7db1d4b88d6a46876582d821dd5054")
        root = json.loads(ROOT.read_text(encoding="utf-8"))
        mods = {e["module"]: e for e in root["differing_paths_hi_modules"]}
        self.assertTrue(mods["Paths_hpc_bin"]["src_c_matches_sticky_decl_to_scratch"])

    @unittest.skipUnless(BASE.is_dir() and CHECK.is_dir(), "preserved outs absent")
    def test_fact_t1_tool_paths_hi_still_closed(self) -> None:
        for _name, rel in T1_CLOSED:
            bp, cp = BASE / rel, CHECK / rel
            self.assertTrue(bp.is_file(), rel)
            self.assertTrue(cp.is_file(), rel)
            self.assertEqual(md5_bytes(bp.read_bytes()), md5_bytes(cp.read_bytes()), rel)

    @unittest.skipUnless(BASE.is_dir() and CHECK.is_dir(), "preserved outs absent")
    def test_fact_l1_stage1_noregs_still_closed(self) -> None:
        rel = (
            "cabal-store/stage1/host/aarch64-apple-darwin/lib/ghc-9.14/"
            "GHC/Platform/NoRegs.hi"
        )
        self.assertEqual(
            md5_bytes((BASE / rel).read_bytes()),
            md5_bytes((CHECK / rel).read_bytes()),
        )

    def test_evidence_forbids_option_a_and_premature_t1_edit(self) -> None:
        char = json.loads(CHAR.read_text(encoding="utf-8"))
        self.assertIn("broaden_cabal_option_a_eeee", char["non_goals"])
        self.assertIn("alter_T1_before_independent_review", char["non_goals"])
        self.assertIs(char["ac6"], False)
        self.assertEqual(
            char["candidate_fix_for_review"],
            "T1b_allowlist_extend_haddock_api_and_hpc_bin_only",
        )


class T1bAllowlistFailingFirstTests(unittest.TestCase):
    """Red until Paths_haddock_api / Paths_hpc_bin are allowlisted (post-review).

    expectedFailure keeps make check green while the allowlist gap remains;
    remove the decorator when T1b is ACCEPT-implemented.
    """

    @unittest.expectedFailure
    def test_normalize_rewrites_haddock_api_scratch_to_declared(self) -> None:
        mod = load_normalize_mod()
        self.assertIsNotNone(mod)
        assert mod is not None
        with tempfile.TemporaryDirectory() as td:
            autogen = Path(td) / "autogen"
            autogen.mkdir()
            body = (
                f'datadir = "/nix/store/{CH}-{ORACLE}/stage2/store/host/'
                f'aarch64-apple-darwin/lib/haddock-api-2.33.0/share"\n'
            )
            paths = autogen / "Paths_haddock_api.hs"
            paths.write_text(body)
            cabal = autogen / "Paths_Cabal.hs"
            cabal_body = f'bindir = "/nix/store/{CH}-{ORACLE}/stage1/bin"\n'
            cabal.write_text(cabal_body)
            declared = f"/nix/store/{BH}-{ORACLE}"
            results = mod.normalize_tool_paths_hs_to_declared_out(
                ["--make", f"-i{autogen}", "Paths_haddock_api"],
                td,
                declared_out=declared,
            )
            self.assertTrue(
                any(r.get("rewritten") for r in results),
                "T1b not implemented: Paths_haddock_api still outside allowlist",
            )
            new = paths.read_text()
            self.assertIn(BH, new)
            self.assertNotIn(CH, new)
            self.assertEqual(cabal.read_text(), cabal_body)

    @unittest.expectedFailure
    def test_normalize_rewrites_hpc_bin_scratch_to_declared(self) -> None:
        mod = load_normalize_mod()
        self.assertIsNotNone(mod)
        assert mod is not None
        with tempfile.TemporaryDirectory() as td:
            autogen = Path(td) / "autogen"
            autogen.mkdir()
            body = (
                f'bindir = "/nix/store/{CH}-{ORACLE}/stage2/store/host/'
                f'aarch64-apple-darwin/bin"\n'
            )
            paths = autogen / "Paths_hpc_bin.hs"
            paths.write_text(body)
            declared = f"/nix/store/{BH}-{ORACLE}"
            results = mod.normalize_tool_paths_hs_to_declared_out(
                ["--make", f"-i{autogen}", "Paths_hpc_bin"],
                td,
                declared_out=declared,
            )
            self.assertTrue(
                any(r.get("rewritten") for r in results),
                "T1b not implemented: Paths_hpc_bin still outside allowlist",
            )
            new = paths.read_text()
            self.assertIn(BH, new)
            self.assertNotIn(CH, new)


if __name__ == "__main__":
    unittest.main()
