#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WT-5 verification suite for scripts/eco_ghcup.py.

Fast by default (audit mode + unit checks, no JVM). The heavyweight
JVM/native slice comparison runs only under ECO_GHCUP_RUN_SLICES=1::

    pytest tests/test_eco_ghcup.py
    ECO_GHCUP_RUN_SLICES=1 pytest tests/test_eco_ghcup.py -k slices
"""
from __future__ import annotations

import json
import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

import eco_ghcup as E

PINNED = Path("/nix/store/fzfi416zncwdg5hwkp80jl69jbz6fnjk-ghc-9.14.1-source")
REPORT = ROOT / "docs/reports/ECO-GHCUP.md"

RUN_SLICES = os.environ.get("ECO_GHCUP_RUN_SLICES") == "1"


def inputs_available() -> bool:
    d = E.discover()
    return bool(d["frontend"] and PINNED.is_dir())


class TestInventory(unittest.TestCase):
    def test_units_unique_and_shaped(self):
        inv = E.inventory()
        self.assertGreaterEqual(len(inv), 10)
        units = [b["unit"] for b in inv]
        self.assertEqual(len(units), len(set(units)))
        for b in inv:
            self.assertTrue(b["mods"] or b["hsc_mods"], b["unit"])
            self.assertTrue(b["lang"], b["unit"])
            self.assertIn(b["kind"], {
                "platform-metadata", "time-pure", "time-ffi",
                "archive-pure", "archive-io", "posix-ffi", "posix-pure",
                "build-tool"})

    def test_slice_sources_shaped(self):
        for src in (E.SLICE_A_HS, E.SLICE_B_HS):
            self.assertIn("module Main (main) where", src)
            self.assertIn("main :: IO ()", src)
            self.assertNotIn("\t", src)
            # No control characters: Haskell escapes must survive as
            # backslash pairs (raw-string embedding regression guard).
            bad = [c for c in src if c != "\n" and ord(c) < 0x20]
            self.assertEqual(bad, [])
        self.assertIn("tarChecksum", E.SLICE_A_HS)
        self.assertIn("verifyChecksum", E.SLICE_A_HS)
        self.assertIn("\\n", E.SLICE_A_HS)
        self.assertIn("expandTemplate", E.SLICE_B_HS)
        self.assertIn("firstSets", E.SLICE_B_HS)

    def test_compat_profile_names_versions(self):
        c = E.COMPAT_PROFILE
        for key in ("ghc_source", "jstg_abi", "rts_abi", "jvm",
                    "machine", "profiles"):
            self.assertTrue(c[key], key)
        self.assertIn("9.14", c["ghc_source"])
        self.assertIn("25", c["jvm"])


class TestAudit(unittest.TestCase):
    def test_audit_mode_deterministic(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            work = Path(tmp)
            rc1 = E.main(["--mode", "audit", "--work", str(work / "a")])
            rc2 = E.main(["--mode", "audit", "--work", str(work / "b")])
            self.assertEqual(rc1, 0)
            self.assertEqual(rc2, 0)
            sa = (work / "a/summary.json").read_bytes()
            sb = (work / "b/summary.json").read_bytes()
            ja, jb = json.loads(sa), json.loads(sb)
            # Work-dir paths differ; everything else must be stable.
            for doc in (ja, jb):
                doc["inputs"] = {}
            self.assertEqual(json.dumps(ja, sort_keys=True),
                             json.dumps(jb, sort_keys=True))

    def test_audit_ffi_counts(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            E.main(["--mode", "audit", "--work", tmp])
            s = json.loads(Path(tmp, "summary.json").read_text())
            self.assertEqual(s["schema"], 1)
            ffi = s["ffi"]
            self.assertGreater(ffi["unix"]["foreign_import"], 100)
            self.assertEqual(ffi["ghc-platform"]["foreign_import"], 0)
            self.assertEqual(ffi["tar"]["hsc"], 0)
            self.assertGreater(ffi["time"]["hs"], 20)

    def test_audit_ghcup_absent(self):
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            E.main(["--mode", "audit", "--work", tmp])
            s = json.loads(Path(tmp, "summary.json").read_text())
            g = s["ghcup"]
            self.assertFalse(g["ghcup_present"])
            self.assertTrue(g["oracle_pkgs"]["unix-2.8.8.0"])
            self.assertIn("aeson", g["oracle_upper_missing"])


@unittest.skipUnless(inputs_available(), "frontend/pinned sources absent")
class TestFrontend(unittest.TestCase):
    def test_stage_env_hsc(self):
        d = E.discover()
        self.assertTrue(d["hsc2hs"], "no runnable hsc2hs in pin set")
        root = PINNED / "libraries/unix"
        src = root / "System/Posix/Env.hsc"
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            mir = Path(tmp) / "mir"
            ok, msg = E.stage_hsc(d["hsc2hs"], src, mir,
                                  "System.Posix.Env",
                                  E.hsc_include_dirs("posix-ffi", root),
                                  E.package_macros("unix-2.8.8.0"))
            self.assertTrue(ok, msg)
            staged = Path(msg)
            self.assertTrue(staged.is_file())
            self.assertIn("module System.Posix.Env",
                          staged.read_text(encoding="utf-8"))

    def test_frontend_emits_archos(self):
        d = E.discover()
        batch = next(b for b in E.inventory()
                     if b["unit"] == "ghc-platform-0.1.0.0")
        root = Path(batch["root"])
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            stage = Path(tmp) / "stage"
            stage.mkdir()
            obj = Path(tmp) / "obj"
            obj.mkdir()
            rec = E.run_frontend_batch(batch, root, {}, [], d["frontend"],
                                       stage, obj)
            self.assertTrue(rec["ok"], rec["log"])
            self.assertEqual(rec["emitted"],
                             ["GHC.Platform.ArchOS.jstg.json"])


class TestReport(unittest.TestCase):
    def test_report_exists_and_sectioned(self):
        self.assertTrue(REPORT.is_file(), f"missing {REPORT}")
        txt = REPORT.read_text(encoding="utf-8")
        for section in ("## Inputs (pinned, offline)",
                        "## Module compilation (.jstg.json / .class)",
                        "## JVM bytecode probe",
                        "## Runnable slices",
                        "## C-FFI audit per package",
                        "## Methods (deterministic recipes)",
                        "## Upstream ghcup dependency audit",
                        "## Remaining blockers for full ghcup"):
            self.assertIn(section, txt)
        self.assertIn("ghc-platform-0.1.0.0", txt)
        self.assertIn("tar-0.7.2.0", txt)
        self.assertIn("unix-2.8.8.0", txt)
        self.assertIn("happy-lib-2.1.5", txt)

    def test_report_totals_parse(self):
        txt = REPORT.read_text(encoding="utf-8")
        line = next(ln for ln in txt.splitlines()
                    if ln.startswith("Totals:"))
        self.assertIn("`.jstg.json` emitted", line)


@unittest.skipUnless(RUN_SLICES, "set ECO_GHCUP_RUN_SLICES=1 for JVM slices")
@unittest.skipUnless(inputs_available(), "frontend/pinned sources absent")
class TestSlices(unittest.TestCase):
    def test_slices_byte_identical(self):
        d = E.discover()
        for key in ("java", "oracle_ghc", "bootlib_index", "frontend"):
            self.assertTrue(d[key], f"missing input {key}")
        with tempfile.TemporaryDirectory(prefix="eco-test-") as tmp:
            out = E.do_slices(Path(tmp), d, True)
            self.assertEqual(len(out), 2)
            for s in out:
                self.assertTrue(s["identical"], s)
                self.assertTrue(s["ok"], s)
                self.assertEqual(s["jvm_sha256"], s["native_sha256"])


if __name__ == "__main__":
    unittest.main()
