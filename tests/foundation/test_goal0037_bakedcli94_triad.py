#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (bakedcli94): baked -with-rtsopts on the production link door.

Regression: a real `--make` link carrying `-with-rtsopts` died as an
unknown make flag, so no `META-INF/ghc-jvm-rts-options` row was ever
written. Positive (+): joined and separate payloads bake verbatim
(spaces preserved, last payload wins), the explicit `-rtsopts` policy
rides the same row (bare means all, payload-only defaults to some),
on both the make and direct linked doors. Negative (-): compile-only,
typecheck-only, backpack and serialized doors keep refusing; empty,
blank, control-character, oversize and missing payloads refuse;
malformed joined policies still reach GHC's own diagnostic and
`-rtsopts=all` stays unsupported exactly as pinned.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest, zipfile
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
SRC = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
try:
    from .test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR
except ImportError:
    from test_goal0037_w300_linkabi_production_triad import EXE, LIBDIR
BOOT = Path(os.environ.get("GHC_JVM_PRODUCTION_BOOT_JAR", ""))
ROW = "META-INF/ghc-jvm-rts-options"
MAIN = "module Main where\nmain :: IO ()\nmain = pure ()\n"


def region(start, end):
    i = SRC.index(start)
    return SRC[i:SRC.index(end, i)]


class SourceWiringTest(unittest.TestCase):
    def test_regression_both_link_doors_bake_via_api(self):
        for name in ("targetCompileMain ::", "makeGraphMain ::"):
            body = region(name, "writeFileChecked ::" if name.startswith("target")
                          else "rootModuleNames ::")
            self.assertIn(
                'packageProductionExecutableSnapshotForUnit (fromMaybe "main" (ccThisUnitId cfg)) '
                '(primBoundsVerdict (ccFrontendFlags cfg)) (bakedRtsOptions cfg)',
                " ".join(body.split()), name)

    def test_positive_both_payload_forms_verbatim_last_wins(self):
        self.assertGreaterEqual(SRC.count('stripPrefix "-with-rtsopts="'), 2)
        self.assertGreaterEqual(SRC.count('("-with-rtsopts" : rest)'), 2)
        self.assertIn("ccWithRtsOpts = Just v", SRC)
        self.assertNotIn("ccWithRtsOpts = ccWithRtsOpts", SRC)
        helper = region("validWithRtsOptsPayload ::", "bakedRtsOptions ::")
        self.assertIn("16384", helper)
        self.assertIn("words v", helper)  # blank payload refuses

    def test_positive_policy_defaults_and_modes_preserved(self):
        self.assertIn('supportedRtsoptsModes = ["none", "some", "ignore", "ignoreAll"]', SRC)
        self.assertIn('ccRtsOptsPolicy = Just "all"', SRC)  # bare -rtsopts
        self.assertIn('(Nothing, Just v) -> Just ("some", v)', SRC)
        self.assertIn("(Just p, Nothing) -> Just (p, \"\")", SRC)

    def test_negative_compile_only_and_nonproduction_gates(self):
        self.assertIn("-with-rtsopts needs a linked executable", SRC)
        self.assertIn("ccWithRtsOpts cfg /= Nothing && not bootAppMode", SRC)
        self.assertIn('Left "unknown make flag: -with-rtsopts"', SRC)

    def test_negative_old_pins_preserved(self):
        backpack = region("validateBackpackCompileRest ::", "backpackFrontendFlag ::")
        self.assertEqual(backpack.count('stripPrefix "-rtsopts=" a = refuse a'), 2)
        self.assertNotIn("with-rtsopts", backpack)
        stage = region("stagePipeMain ::", "serveDaemon ::")
        self.assertIn("packageProductionExecutableSnapshot snap optModules appJar", stage)
        self.assertNotIn("WithRtsOptions", stage)
        self.assertIn("malformedRtsoptsFlag", SRC)
        self.assertNotIn('"-rtsopts=all"', SRC.split("supportedRtsoptsModes")[0][-2000:])

    def test_negative_separator_precedes_payload_pair(self):
        # Tokens after `--` are inputs, never a -with-rtsopts payload.
        for start, end in (("parseCompileOpts ::", "extractEntryOpt ::"),
                           ("parseMakeOptsFor ::", "trimBoth ::")):
            reg = region(start, end)
            self.assertLess(reg.index('("--" : rest)'),
                            reg.index('("-with-rtsopts" : rest)'), start)


class InstalledCliTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        for path, tag in ((EXE, "GHC_JVM_EXE_GHC"), (BOOT, "GHC_JVM_PRODUCTION_BOOT_JAR")):
            if not path.is_file():
                raise unittest.SkipTest(f"missing {tag} artifact: {path}")
        tmp = tempfile.TemporaryDirectory(prefix="g37-bakedcli94-")
        cls.addClassCleanup(tmp.cleanup)
        cls.cwd = Path(tmp.name).resolve()
        shutil.copyfile(BOOT, cls.cwd / "boot.jar")
        (cls.cwd / "Main.hs").write_text(MAIN, encoding="utf-8")
        cls.env = {k: v for k, v in os.environ.items()
                   if k != "GHC_JVM_PRODUCTION_BOOT_JAR"}
        if LIBDIR.is_dir():
            cls.env["GHC_JVM_GHC_LIBDIR"] = str(LIBDIR)

    def run_cli(self, argv, out):
        target = self.cwd / out
        if target.exists():
            target.unlink()
        res = subprocess.run([str(EXE), *argv], cwd=self.cwd, timeout=300,
                             capture_output=True, env=self.env)
        return res, target

    def link(self, extra, out):
        return self.run_cli(["--make", "--target=jvm", "--rts-abi=production",
                             "--boot-jar", "boot.jar", "--entry", "main",
                             *extra, "-o", out, "Main.hs"], out)

    @staticmethod
    def row_of(target):
        with zipfile.ZipFile(target) as zf:
            return zf.read(ROW) if ROW in zf.namelist() else None

    def test_regression_joined_payload_bakes_row(self):
        res, target = self.link(["-with-rtsopts=-G3"], "reg.jar")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(self.row_of(target), b"GHCRTS1\nsome\n-G3\n")

    def test_positive_separate_spaces_and_policies(self):
        res, target = self.link(["-with-rtsopts", "-K1M -A16m"], "sep.jar")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(self.row_of(target), b"GHCRTS1\nsome\n-K1M -A16m\n")
        res, target = self.link(["-rtsopts", "-with-rtsopts=-T"], "bare.jar")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(self.row_of(target), b"GHCRTS1\nall\n-T\n")
        res, target = self.link(["-rtsopts=ignoreAll", "-with-rtsopts=-G3",
                                 "-with-rtsopts=-A16m"], "last.jar")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(self.row_of(target), b"GHCRTS1\nignoreAll\n-A16m\n")

    def test_positive_no_options_no_row_and_direct_door(self):
        res, target = self.link([], "plain.jar")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertIsNone(self.row_of(target))
        res, target = self.run_cli(["--target=jvm", "--rts-abi=production",
                                    "--boot-jar", "boot.jar", "--entry", "main",
                                    "-with-rtsopts=-G3", "-o", "direct.jar",
                                    "Main.hs"], "direct.jar")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(self.row_of(target), b"GHCRTS1\nsome\n-G3\n")
        res, target = self.run_cli(["--target=jvm", "--rts-abi=production",
                                    "--boot-jar", "boot.jar", "--entry", "main",
                                    "-rtsopts=none", "-with-rtsopts=-G3",
                                    "-o", "direct2.jar",
                                    "Main.hs"], "direct2.jar")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(self.row_of(target), b"GHCRTS1\nnone\n-G3\n")

    def test_negative_compile_only_refuses(self):
        res, target = self.run_cli(
            ["--make", "-c", "--target=jvm", "--rts-abi=production",
             "--boot-jar", "boot.jar", "-with-rtsopts=-G3", "-o", "conly.jar",
             "Main.hs"], "conly.jar")
        self.assertNotEqual(res.returncode, 0, res.stderr[:2000])
        self.assertFalse(target.exists())

    def test_negative_bad_payloads_refuse(self):
        bad = (["-with-rtsopts="], ["-with-rtsopts", "  "],
               ["-with-rtsopts=a\nb"], ["-with-rtsopts=" + "x" * 16385])
        for extra in bad:
            with self.subTest(extra=extra[0][:24]):
                res, target = self.link(extra, "bad.jar")
                self.assertNotEqual(res.returncode, 0, res.stderr[:500])
                self.assertFalse(target.exists())
        res, target = self.run_cli(
            ["--make", "--target=jvm", "--rts-abi=production",
             "--boot-jar", "boot.jar", "--entry", "main", "-o", "bad.jar",
             "Main.hs", "-with-rtsopts"], "bad.jar")
        self.assertNotEqual(res.returncode, 0, res.stderr[:500])
        self.assertFalse(target.exists())

    def test_joined_policy_needs_direct_executable(self):
        # -c selects make even without --make. Pin bridge mode so an
        # installed boot companion cannot turn this into an app link.
        res, target = self.run_cli(
            ["--target=jvm", "--rts-abi=bridge", "-rtsopts=some",
             "Main.hs", "-o", "mode.jar"], "mode.jar")
        self.assertNotEqual(res.returncode, 0)
        self.assertIn(b"-rtsopts=<mode> needs", res.stderr)
        self.assertFalse(target.exists())

    def test_compile_only_policy_has_no_executable_defaults(self):
        res, target = self.run_cli(
            ["--target=jvm", "-c", "-rtsopts=some", "Main.hs", "-o", "libmode.jar"],
            "libmode.jar")
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertIsNone(self.row_of(target))

    def test_negative_policy_pins_on_link(self):
        res, target = self.link(["-rtsopts=somw"], "pol.jar")
        self.assertEqual(res.returncode, 1, res.stderr[:2000])
        self.assertIn(b"unrecognised flag", res.stderr)
        self.assertFalse(target.exists())
        res, target = self.link(["-rtsopts=all"], "pol.jar")
        self.assertNotEqual(res.returncode, 0, res.stderr[:2000])
        self.assertNotIn(b"unrecognised flag", res.stderr)
        self.assertFalse(target.exists())


if __name__ == "__main__":
    unittest.main()
