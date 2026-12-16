#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""W300 Backpack capture: standard .bkp header pragmas + progress parity.

Regression: ordinary upstream recipe headers (LANGUAGE
RecordWildCards/NamedFieldPuns, OPTIONS_GHC -Wall) were refused
wholesale ("nativeBackpackTypecheck: refuses flag-bearing pragmas
in the .bkp recipe") by the exact-token allowlist, failing the
101x backpack/* Pixel cluster (T20396, bkp09/15/16/46 et al.).
Positive (+): -X<Name> outside the execution-adjacent denied set,
-XNo<Name> negations and -W... warning tokens ride the pinned
header parser on both doors; the effective-session gate admits
non-denied extensions likewise. Negative (-): tool-override /
path-escape tokens (-pgmL, -package-db, -working-dir, -F,
-fplugin, -fobject-code) and execution-adjacent extensions
(TemplateHaskell, QuasiQuotes, CPP; typecheck-door CApiFFI/
MagicHash/Unboxed*) still refuse before plugin init.
Progress: the concrete door keeps the real backend, so pinned
doBackpack prints genuine `<stem>.out/<unit>/<Mod>.o` object paths
for definite units (never manufactured text); the typecheck door
prints stock `nothing`, matching pinned GHC 9.14.1 in both lanes.
Behavioural leg: NativeSessionCheck bkpPragma* cases.
"""
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
NS = (ROOT / "native-hs/ghcd/GHC/Driver/NativeSession.hs").read_text()
CHK = (ROOT / "native-hs/ghcd/NativeSessionCheck.hs").read_text()

HDR = ("{-# LANGUAGE RecordWildCards, NamedFieldPuns #-}\n"
       "{-# OPTIONS_GHC -Wall #-}\nunit p where\n    module M where\n"
       "        data R = R { a :: Int }\n        f :: R -> Int\n"
       "        f R{..} = a\n")


class SourceTriad(unittest.TestCase):
    def test_regression_token_gate_admits_standard_pragmas(self):
        self.assertIn("backpackPragmaTokenAllowed", NS)
        self.assertIn('stripPrefix "-XNo"', NS)
        self.assertIn('stripPrefix "-W"', NS)
        self.assertIn("Note [Backpack standard recipe pragmas]", NS)
        # Both doors run the widened gate before plugin init/doBackpack.
        for fn in ("backpackPragmaOptionsAllowed", "backpackConcretePragmaOptionsAllowed"):
            self.assertIn(fn + " (map unLoc srcOpts)", NS)
        tc = NS.split("backpackSession ::", 1)[1]
        self.assertLess(tc.index("backpackPragmaOptionsAllowed (map unLoc srcOpts)"),
                        tc.index("initializeSessionPlugins"))

    def test_positive_effective_gate_is_denylist(self):
        self.assertIn("backpackDeniedExtensions", NS)
        self.assertIn("e `elem` denied", NS)
        self.assertIn("any (`elem` languageExtensions (Just l)) denied", NS)

    def test_negative_tool_and_execution_tokens_stay_denied(self):
        self.assertIn("backpackCommonDeniedPragmaNames", NS)
        for name in ("TemplateHaskell", "QuasiQuotes", "Cpp"):
            self.assertIn('"%s"' % name, NS)
        # No manufactured progress rewrite anywhere in the session doors.
        self.assertNotIn("_align_backpack", NS)
        self.assertNotIn("_align_backpack", CHK)

    def test_regression_concrete_door_keeps_real_backend_for_progress(self):
        seg = NS.split("backpackCompileSession ::", 1)[1].split("validBkpRecipe ::", 1)[0]
        self.assertIn("backend = backend df3", seg)
        self.assertIn("ghcLink = NoLink", seg)
        self.assertNotIn("backend = noBackend", seg)

    def test_behavioural_check_cases_present(self):
        for label in ("bkpPragmaPos", "bkpPragmaConc", "bkpPragmaPgm",
                      "bkpPragmaPkgDb", "bkpPragmaWorkDir", "bkpPragmaTH"):
            self.assertIn(label, CHK)
        self.assertIn("-pgmL evil.sh", CHK)
        self.assertIn("-package-db /tmp/evil-pkgdb", CHK)
        self.assertIn("-working-dir /tmp", CHK)


def live_paths():
    return os.getenv("GHC_JVM_EXE_GHC", ""), os.getenv("GHC_JVM_PRODUCTION_BOOT_JAR", "")


@unittest.skipUnless(all(live_paths()) and Path(live_paths()[0]).exists()
                     and Path(live_paths()[1]).is_file(),
                     "requires installed ghc and production boot jar")
class LiveTriad(unittest.TestCase):
    def run_door(self, concrete):
        exe, boot = live_paths()
        with tempfile.TemporaryDirectory(prefix="w300bkp-") as td:
            Path(td, "mini.bkp").write_text(HDR)
            flags = ["--backpack", "--target=jvm", "--rts-abi=production",
                     "--boot-jar", boot, "mini.bkp", "-outputdir", "mini.out"]
            if not concrete:
                flags += ["-fno-code", "-fwrite-interface"]
            r = subprocess.run([exe, *flags], cwd=td, capture_output=True,
                               text=True, timeout=300)
            return r

    def test_positive_typecheck_stock_nothing_progress(self):
        r = self.run_door(concrete=False)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertNotIn("flag-bearing pragmas", r.stderr + r.stdout)
        self.assertIn("Compiling M", r.stdout)
        self.assertIn("( p/M.hs, nothing )", r.stdout)

    def test_positive_concrete_genuine_object_progress(self):
        r = self.run_door(concrete=True)
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("( p/M.hs, mini.out/p/M.o )", r.stdout)

    def test_negative_pgmL_header_refused(self):
        exe, boot = live_paths()
        with tempfile.TemporaryDirectory(prefix="w300bkp-neg-") as td:
            Path(td, "mini.bkp").write_text(
                "{-# OPTIONS_GHC -pgmL evil.sh #-}\n" + HDR)
            r = subprocess.run([exe, "--backpack", "--target=jvm",
                                "--rts-abi=production", "--boot-jar", boot,
                                "mini.bkp", "-fno-code", "-fwrite-interface",
                                "-outputdir", "mini.out"],
                               cwd=td, capture_output=True, text=True, timeout=300)
            self.assertNotEqual(r.returncode, 0, r.stderr + r.stdout)
            self.assertIn("flag-bearing pragmas", r.stderr + r.stdout)


if __name__ == "__main__":
    unittest.main()
