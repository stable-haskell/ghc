#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 package_root116 triad: -working-dir reaches pinned GHC.

Regression: ``multipleHomeUnits_single5`` (upstream shape ``-i.
-working-dir=th TH -this-unit-id th`` with ``th/TH.hs`` doing
``makeRelativeToProject "data" >>= runIO readFile``) died with
``./data: openFile: does not exist`` because the driver stripped
the ``-working-dir`` token and offset paths itself, so pinned
``qGetPackageRoot`` fell back to ``"."``.  The real capture path
now keeps the token verbatim for pinned GHC (which offsets
targets/``-i`` exactly once and answers ``qGetPackageRoot`` with
the effective dir) and offsets only its own preflight/boot
filesystem probes once; no ``chdir`` anywhere.  Guards, canonical
identity, boot-sibling/one-shot lanes and the deferred stripped
lanes (non-production topo, ``compileRoot``) are unchanged.
Positive (+): pair/= spellings, repeats last-wins, explicit
``.hs`` roots, transitive imports via relative ``-i``, absolute
paths never offset, no-working-dir identity.  Negative (-):
malformed values refuse in the Python layer, and installed
missing/double-offset/data-only-at-cwd shapes fail closed.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402

GHCD = ROOT / "native-hs/ghcd/GhcdMain.hs"
CAPTURE = ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs"

TH_SPLICE = (
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module TH where\n"
    "import Language.Haskell.TH.Syntax\n"
    'th = $(makeRelativeToProject "data" >>= runIO . readFile >> [| () |])\n'
)


class PackageRoot116Structural(unittest.TestCase):
    def setUp(self):
        self.ghcd = GHCD.read_text()
        self.capture = CAPTURE.read_text()
        tmp = tempfile.TemporaryDirectory(prefix="pkgroot116-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd()
        self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "th").mkdir()
        (self.dir / "th" / "TH.hs").write_text(TH_SPLICE)
        (self.dir / "th" / "data").write_text("data\n")

    def test_regression_capture_keeps_working_dir_token_raw_paths(self):
        # Failing-first: base stripped the token and offset paths
        # in capturePinnedSources, so qGetPackageRoot saw ".".
        region = self.ghcd[
            self.ghcd.index("capturePinnedSources mode"):
            self.ghcd.index("captureWith mode onLoadFailure")]
        self.assertIn("pkgFlags ++ ccFrontendFlags cfg", region)
        self.assertNotIn("stripWorkingDirFlags (ccFrontendFlags cfg)",
                         region)
        start = self.ghcd.index("capturePinnedSources ::")
        body = self.ghcd[start:self.ghcd.index("\n#else", start)]
        self.assertNotIn("offsetByWorkingDir wd", body)
        self.assertIn(
            'dedupDirs (ccIncludeDirs cfg ++ map takeDirectory paths '
            '++ ["."])', body)
        self.assertIn("flags dirs paths", body)
        # Guards still run on the raw spellings before capture.
        self.assertIn("guardWorkingDirPaths (workingDirOfFlags "
                      "(ccFrontendFlags cfg))", body)

    def test_positive_production_lanes_raw_searchdirs_unstripped(self):
        nolink = self.ghcd.index("makeProductionNoLink\n  :: RtsAbi")
        body = self.ghcd[nolink:nolink + 4500]
        # Raw include dirs + intact token: pinned offsets once.
        self.assertIn("ccIncludeDirs = searchDirs", body)
        self.assertIn("ccFrontendFlags cfg\n"
                      "                                        ++ lookupFlags",
                      body)
        self.assertNotIn("stripWorkingDirFlags (ccFrontendFlags cfg)\n"
                         "                                        ++ lookupFlags",
                         body)
        # Capture targets are the raw argv roots, while canonical
        # identity / duplicates / publication keep actuals.
        self.assertIn("cliCaptureAbort rootCfg hsInputs", body)
        self.assertIn("actualRoots = map (offsetByWorkingDir wd) "
                      "hsInputs", body)
        self.assertIn("publishProductionNoLink cfg targets actualRoots",
                      body)
        # Boot-sibling identity list stays actual-root based.
        self.assertIn("let bareBootRoots = [p | p <- actualRoots, "
                      "isBootInput p,", body)
        self.assertIn("NoLinkWithGraph (ccObjDir cfg) bareBootRoots "
                      "report", body)
        # Prelim (-c lane) and bare --make search dirs remain the
        # identical expression, so the BMSTG namespace still
        # matches across lanes (now over raw spellings).
        expr = ('dedupDirs (mkDirsRev mcfg ++ map takeDirectory '
                'hsInputs ++ ["."])')
        self.assertEqual(self.ghcd.count(expr), 2, expr)

    def test_positive_make_graph_raw_roots_and_deferred_topo_lane(self):
        region = self.ghcd[
            self.ghcd.index("makeGraphMain ::"):
            self.ghcd.index("dedupCanonicalRoots ::")]
        # Production/implicit capture: raw search dirs, raw roots,
        # token intact.  Raw roots survive canonical dedup
        # over the actuals (duplicate identity unchanged).
        self.assertIn("ccIncludeDirs = searchDirs", region)
        self.assertIn('ccFrontendFlags = "-v1" : ccFrontendFlags cfg',
                      region)
        self.assertEqual(region.count("dedupCanonicalRoots hsInputs wd"), 2)
        self.assertIn("canon <- canonPath (offsetByWorkingDir wd p)", self.ghcd)
        self.assertIn("captureSourcesWithGraph cliCaptureAbort "
                      "captureGraph captureCfg productionRoots", region)
        self.assertIn("captureSourcesWithGraph cliCaptureAbort "
                      "captureGraph captureCfg implicitRoots", region)
        # Deferred non-production topo lane keeps strip+actuals.
        self.assertIn("strippedCaptureCfg", region)
        self.assertIn("stripWorkingDirFlags (ccFrontendFlags cfg)}",
                      region)
        self.assertIn("captureSources strippedCaptureCfg "
                      "(map modPath topo)", region)
        # Discovery/duplicates/publish still use actuals.
        self.assertIn("checkProductionRootDuplicates discRoots", region)
        self.assertIn("publishProductionNoLink cfg targets discRoots",
                      region)
        # compileRoot (deferred) still strips before handing
        # driver-discovered actuals to the capture.
        root = self.ghcd[self.ghcd.index("compileRoot ::"):]
        root = root[:root.index("compileOnlyPath ::")]
        self.assertIn("stripWorkingDirFlags (ccFrontendFlags cfg)", root)

    def test_positive_capture_preflight_and_boot_lanes_offset_once(self):
        self.assertIn("captureWorkingDir", self.capture)
        self.assertIn("captureOffset", self.capture)
        self.assertNotIn("setCurrentDirectory", self.capture)
        self.assertNotIn("setCurrentDirectory", self.ghcd)
        start = self.capture.index("captureWith\n  ::")
        pre = self.capture[start:self.capture.index("runCaptureWith\n",
                                                     start)]
        # Existence probes see actuals (offset once); the paths
        # handed onward to the session stay raw.
        self.assertIn("captureOffset (captureWorkingDir flags)", pre)
        self.assertIn("doesFileExist . actual) (nub sources)", pre)
        self.assertIn("AutoWithGraph _ -> sources", pre)
        self.assertIn("NoLinkWithGraph _ _ _ -> nub sources", pre)
        self.assertIn("runCaptureWith mode onLoadFailure libdir optArg "
                      "flags includes roots", pre)
        boot = self.capture[self.capture.index("compileBootOnlyRoots ::"):]
        boot = boot[:boot.index("hasBootSibling ::")]
        self.assertIn("actualSources", boot)
        self.assertIn("summariseOneBoot env) actualSources", boot)
        self.assertIn("summariseOneHs env src", boot)
        self.assertIn("[src] <- actualSources", boot)
        verify = self.capture[self.capture.index("verifyPrivateHiDeps"):]
        verify = verify[:verify.index("stageCopy src dest")]
        self.assertIn("map (captureOffset (captureWorkingDir flags))",
                      verify)
        # All working-dir guards retained.
        self.assertGreaterEqual(self.ghcd.count("guardWorkingDirPaths"), 5)
        self.assertGreaterEqual(self.ghcd.count("guardHomeSourcePaths"), 5)
        self.assertIn("stripWorkingDirFlags ::", self.ghcd)

    def test_positive_python_layer_forwards_token_verbatim(self):
        got = argv_mod.production_argv(
            ["--make", "-i.", "-working-dir=th", "TH",
             "-this-unit-id", "th"], self.boot)
        self.assertEqual(got[5:], ["-c", "-v1", "-i.", "-working-dir=th",
                                   "TH.hs", "-this-unit-id", "th"])
        got = argv_mod.production_argv(
            ["-c", "TH.hs", "-working-dir", "th"], self.boot)
        self.assertEqual(got[5:], ["-c", "TH.hs", "-working-dir", "th"])
        # Repeats ride verbatim; pinned last-wins governs.
        got = argv_mod.production_argv(
            ["-c", "TH.hs", "-working-dir", "wrong",
             "-working-dir", "th"], self.boot)
        self.assertEqual(got[5:], ["-c", "TH.hs", "-working-dir", "wrong",
                                   "-working-dir", "th"])

    def test_negative_malformed_working_dir_refuses(self):
        for args in (
                ["-c", "-working-dir"],
                ["-c", "-working-dir="],
                ["-c", "-working-dir", "/abs", "TH.hs"],
                ["-c", "-working-dir", "../up", "TH.hs"],
                ["-c", "-working-dir", ".", "TH.hs"],
                ["-c", "-working-dir", "a b", "TH.hs"],
                ["-c", "-working-dirsrc", "TH.hs"],
                ["-c", "TH.hs", "-working-dir", "nosuchdir"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                argv_mod.production_argv(args, self.boot)


class PackageRoot116Installed(InstalledCompilerFixture):
    """Real installed-compiler cases (coordinator-built binary)."""

    def launch(self, work, argv):
        if self.hits.exists():
            self.hits.unlink()
        res = subprocess.run(argv, cwd=work, env=dict(self.child),
                             timeout=900, capture_output=True)
        self.assertFalse(self.hits.exists())
        return res

    def land_th(self, name, data_at="th"):
        work = self.workdir(name)
        (work / "th").mkdir(exist_ok=True)
        (work / "th" / "TH.hs").write_text(TH_SPLICE)
        if data_at == "th":
            (work / "th" / "data").write_text("data\n")
        elif data_at == "cwd":
            (work / "data").write_text("data\n")
        return work

    def argv_c(self, extra):
        return [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "-c", *extra]

    def assert_one_jar(self, work):
        jars = list(work.rglob("*.jar"))
        self.assertEqual(len(jars), 1, jars)
        with zipfile.ZipFile(jars[0]) as z:
            self.assertIsNone(z.testzip())
            self.assertTrue(z.namelist())
        return jars[0]

    def test_regression_single5_splice_reads_working_dir_data(self):
        # Exact upstream shape: = spelling, bare-root resolved to
        # the explicit file by the adapter's spelling, -i. first.
        work = self.land_th("pkgroot116-single5")
        res = self.launch(work, self.argv_c(
            ["-v1", "-i.", "-working-dir=th", "TH.hs",
             "-this-unit-id", "th", "-package", "filepath",
             "-package", "directory"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertNotIn(b"./data", res.stderr)
        self.assert_one_jar(work)

    def test_positive_pair_form_explicit_root_transitive_rel_i(self):
        work = self.land_th("pkgroot116-pair")
        (work / "th" / "lib").mkdir()
        (work / "th" / "lib" / "Sub.hs").write_text(
            "module Sub where\nx :: Int\nx = 1\n")
        (work / "th" / "TH2.hs").write_text(
            "{-# LANGUAGE TemplateHaskell #-}\n"
            "module TH2 where\n"
            "import Language.Haskell.TH.Syntax\n"
            "import Sub\n"
            'th2 = $(makeRelativeToProject "data" >>= runIO . readFile '
            ">> [| Sub.x |])\n")
        res = self.launch(work, self.argv_c(
            ["-ilib", "-working-dir", "th", "TH2.hs"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assert_one_jar(work)

    def test_negative_data_only_at_cwd_refuses(self):
        # qGetPackageRoot must be "th": a ./data-only fixture
        # must fail in the splice, never silently read the cwd.
        work = self.land_th("pkgroot116-cwdonly", data_at="cwd")
        res = self.launch(work, self.argv_c(
            ["-i.", "-working-dir=th", "TH.hs", "-this-unit-id", "th"]))
        self.assertNotEqual(res.returncode, 0)
        self.assertEqual(list(work.rglob("*.jar")), [])
        self.assertIn(b"th/data", res.stderr)

    def test_negative_double_offset_and_missing_dir_refuse(self):
        work = self.land_th("pkgroot116-double", data_at="none")
        (work / "th" / "th").mkdir()
        (work / "th" / "th" / "TH.hs").write_text(TH_SPLICE)
        (work / "th" / "TH.hs").unlink()
        res = self.launch(work, self.argv_c(
            ["-i.", "-working-dir=th", "TH.hs"]))
        self.assertNotEqual(res.returncode, 0)
        self.assertEqual(list(work.rglob("*.jar")), [])
        res = self.launch(work, self.argv_c(
            ["-i.", "-working-dir=nosuchdir", "TH.hs"]))
        self.assertNotEqual(res.returncode, 0)
        self.assertEqual(list(work.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
