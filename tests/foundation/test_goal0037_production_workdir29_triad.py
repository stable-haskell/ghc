#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production workdir29 triad: -working-dir pair/= forms.

Regression: pinned lanes died at ``production_argv`` with
"unsupported flag for the production --make door" although the
adapter already forwards ``-working-dir`` with the safe relative
grammar (``T22676``: ``-working-dir src`` explicit ``src.hs`` root;
multiple-home-unit ``-working-dir=th TH`` bare module root).
Positive (+): pair and ``=`` spellings ride verbatim in argv order
(repeats included, pinned ``setWorkingDirectory`` last-wins), and
bare roots resolve once per effective working-dir: relative ``-i``
dirs (and the implicit ``.``) are offset by the last value,
absolute ``-i`` dirs are not, and the resolved root keeps its
un-offset spelling for GhcdMain to offset exactly once.  Negative
(-): missing/empty/flag-led/dash-led/absolute/traversal/backslash/
whitespace/glued values, a bare root only present un-offset, a
symlink escape out of the invocation directory, the Backpack door,
and cross-unit ``-package-id`` (no phantom MHU support) refuse
fail-closed.  GhcdMain's two parsers claim the same pair/= forms
into ``ccFrontendFlags`` and resolve roots/includes once per
effective working-dir (no ``chdir``) for discovery and capture.
"""
from __future__ import annotations

import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402

PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
MAIN = "module Main where\nmain :: IO ()\nmain = pure ()\n"
LIB = "module Lib where\nx :: Int\nx = 1\n"


def _production_argv_in(land, args, boot):
    """``production_argv`` translated in ``land`` (the invocation
    directory the installed compiler subprocess runs in).

    ``production_argv`` resolves ``-working-dir``/``-i``/bare roots
    against the process cwd -- correct for the real adapter door,
    whose process cwd is the per-test invocation directory and
    whose compiler subprocess inherits it.  Installed-compiler
    fixtures instead run the subprocess with ``cwd=land`` while the
    test process stays in the runner cwd, so translating there
    misresolves every relative working-dir against the runner tree
    (integrated31 pkg35: 5 ERRORs).  Translate in ``land`` and
    restore the runner cwd; the guard's fail-closed checks are
    unchanged."""
    prev = Path.cwd()
    os.chdir(land)
    try:
        return argv_mod.production_argv(list(args), boot)
    finally:
        os.chdir(prev)


class WorkDirProduction(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="workdir29-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"
        self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd()
        self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
        (self.dir / "src").mkdir()
        (self.dir / "src" / "Main.hs").write_text(MAIN)
        (self.dir / "src" / "Lib.hs").write_text(LIB)
        (self.dir / "src.hs").write_text(MAIN)
        (self.dir / "th").mkdir()
        (self.dir / "th" / "TH.hs").write_text("module TH where\nx :: Int\nx = 1\n")

    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_t22676_explicit_and_single5_bare_shapes(self):
        # T22676 shape: explicit .hs root, pair form, auto-link lane.
        got = self.translate(["--make", "src.hs", "-working-dir", "src",
                              "-v0"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["--entry", "main", "src.hs",
                                   "-working-dir", "src", "-v0",
                                   "--testsuite-auto-link"])
        # single5 shape: bare module root, = form, -i. before it.
        got = self.translate(["--make", "-i.", "-working-dir=th", "TH",
                              "-this-unit-id", "th"])
        self.assertEqual(got[5:], ["-c", "-v1", "-i.", "-working-dir=th",
                                   "TH.hs", "-this-unit-id", "th"])
        # Adapter door already forwards both spellings (unchanged).
        self.assertEqual(
            adapter.compile_arguments(
                ["--make", "-working-dir", "src", "src.hs"]),
            ["-O0", "-working-dir", "src", "src.hs"])

    def test_positive_spellings_repeats_and_positions(self):
        cases = [
            (["-c", "src.hs", "-working-dir", "src"],
             ["-c", "src.hs", "-working-dir", "src"]),
            (["-c", "-working-dir=src", "src.hs"],
             ["-c", "-working-dir=src", "src.hs"]),
            (["-fno-code", "-working-dir", "src", "src.hs"],
             ["-c", "-fno-code", "-working-dir", "src", "src.hs"]),
            (["-c", "src.hs", "-working-dir", "wrong",
              "-working-dir", "src"],
             ["-c", "src.hs", "-working-dir", "wrong",
              "-working-dir", "src"]),
            (["-c", "src.hs", "-o", "out.jar", "-working-dir=src"],
             ["-c", "src.hs", "-o", "out.jar", "-working-dir=src"]),
        ]
        for args, want in cases:
            with self.subTest(args=args):
                self.assertEqual(self.translate(args)[5:], want)

    def test_positive_bare_root_offsets_once_per_effective_dir(self):
        # Last working-dir wins, wherever -i and the root appear.
        got = self.translate(["-c", "TH", "-working-dir", "wrong",
                              "-working-dir=th", "-i."])
        self.assertEqual(got[5:], ["-c", "TH.hs", "-working-dir", "wrong",
                                   "-working-dir=th", "-i."])
        # Relative -i subdir is offset; returned spelling is not.
        (self.dir / "th" / "lib").mkdir()
        (self.dir / "th" / "lib" / "Mod.hs").write_text(
            "module Mod where\nx :: Int\nx = 2\n")
        got = self.translate(["-c", "-ilib", "-working-dir", "th", "Mod"])
        self.assertEqual(got[5:], ["-c", "-ilib", "-working-dir", "th",
                                   "lib/Mod.hs"])
        # Dotted module name maps under the offset -i dir.
        (self.dir / "th" / "Foo").mkdir()
        (self.dir / "th" / "Foo" / "Bar.hs").write_text(
            "module Foo.Bar where\nx :: Int\nx = 3\n")
        got = self.translate(["-c", "-i.", "-working-dir=th", "Foo.Bar"])
        self.assertIn("Foo/Bar.hs", got[5:])
        # Absolute -i dir is never offset (pinned augment is
        # relative-only) and keeps its absolute spelling.
        absinc = self.dir / "absinc"
        absinc.mkdir()
        (absinc / "Abs.hs").write_text("module Abs where\nx :: Int\nx = 4\n")
        got = self.translate(["-c", "-i" + str(absinc),
                              "-working-dir", "th", "Abs"])
        self.assertIn(str(absinc / "Abs.hs"), got[5:])

    def test_positive_haskell_doors_carry_both_lanes(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        for needle in ('"-working-dir"', '"-working-dir="',
                       "validWorkingDir", "workingDirOfFlags",
                       "offsetByWorkingDir", "stripWorkingDirFlags",
                       "guardWorkingDirPaths"):
            with self.subTest(needle=needle):
                self.assertIn(needle, ghcd)
        self.assertGreaterEqual(ghcd.count('"-working-dir" : rest'), 2)
        self.assertGreaterEqual(ghcd.count('stripPrefix "-working-dir="'), 2)
        # Definition plus the direct, --make, no-code, and capture doors.
        self.assertGreaterEqual(ghcd.count("guardWorkingDirPaths"), 5)

    def test_negative_malformed_values_refuse(self):
        bad = [
            ["-c", "-working-dir"],
            ["-c", "-working-dir="],
            ["-c", "-working-dir", "-O0", "src.hs"],
            ["-c", "-working-dir", "-package", "src.hs"],
            ["-c", "-working-dir", "-src", "src.hs"],
            ["-c", "-working-dir", "", "src.hs"],
            ["-c", "-working-dir=/abs", "src.hs"],
            ["-c", "-working-dir", "/abs", "src.hs"],
            ["-c", "-working-dir", "../up", "src.hs"],
            ["-c", "-working-dir=../up", "src.hs"],
            ["-c", "-working-dir", "a/../b", "src.hs"],
            ["-c", "-working-dir", "..", "src.hs"],
            ["-c", "-working-dir", ".", "src.hs"],
            ["-c", "-working-dir", "./src", "src.hs"],
            ["-c", "-working-dir", "src//sub", "src.hs"],
            ["-c", "-working-dir", "src/", "src.hs"],
            ["-c", "-working-dir", "a b", "src.hs"],
            ["-c", "-working-dir", "a\tb", "src.hs"],
            ["-c", "-working-dir", "~src", "src.hs"],
            ["-c", "-working-dir", "a:b", "src.hs"],
            ["-c", "-working-dir", "a\\b", "src.hs"],
            ["-c", "-working-dirsrc", "src.hs"],
            ["-c", "-working-dir=", "src.hs"],
        ]
        for args in bad:
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

    def test_negative_unoffset_bare_root_and_symlink_escape_refuse(self):
        # TH.hs exists only in the cwd, not under the working-dir.
        (self.dir / "TH.hs").write_text("module TH where\nx :: Int\nx = 9\n")
        (self.dir / "th" / "TH.hs").unlink()
        with self.assertRaises(ValueError):
            self.translate(["-c", "-i.", "-working-dir", "th", "TH"])
        # Last value wins adversely too: resolving under "wrong" fails.
        with self.assertRaises(ValueError):
            self.translate(["-c", "-i.", "-working-dir=th",
                            "-working-dir", "wrong", "TH"])
        # Symlinked working-dir escaping the invocation directory.
        outside = self.dir.parent / "wd29-outside"
        outside.mkdir(exist_ok=True)
        self.addCleanup(lambda: (outside / "Evil.hs").unlink(missing_ok=True))
        (outside / "Evil.hs").write_text(
            "module Evil where\nx :: Int\nx = 5\n")
        link = self.dir / "thlink"
        if not link.exists():
            link.symlink_to(outside, target_is_directory=True)
        with self.assertRaises(ValueError):
            self.translate(["-c", "-i.", "-working-dir", "thlink", "Evil"])

    def _outside(self, mod="A"):
        outside = self.dir.parent / (self.dir.name + "-outside")
        outside.mkdir(exist_ok=True)
        self.addCleanup(shutil.rmtree, outside, ignore_errors=True)
        (outside / (mod + ".hs")).write_text(
            f"module {mod} where\nx :: Int\nx = 1\n")
        return outside

    def test_regression_explicit_root_symlink_escape_refuses(self):
        # Regression: the escape check covered only bare roots, so
        # "-working-dir link -c A.hs" read the explicit root outside
        # the invocation directory through the symlinked working-dir.
        outside = self._outside()
        link = self.dir / "thlink"
        link.symlink_to(outside, target_is_directory=True)
        with self.assertRaises(ValueError):
            self.translate(["-c", "A.hs", "-working-dir", "thlink"])
        # Explicit root traversal escaping through the working-dir.
        with self.assertRaises(ValueError):
            self.translate(["-c", "../../" + outside.name + "/A.hs",
                            "-working-dir", "src"])
        # Symlinked explicit root file inside the working-dir.
        (self.dir / "src" / "Link.hs").symlink_to(outside / "A.hs")
        with self.assertRaises(ValueError):
            self.translate(["-c", "Link.hs", "-working-dir", "src"])
        # Absolute explicit root outside the invocation directory.
        with self.assertRaises(ValueError):
            self.translate(["-c", str(outside / "A.hs"),
                            "-working-dir", "src"])

    def test_positive_legitimate_real_and_inside_symlink_dirs(self):
        # Nested real dir explicit root under the working-dir.
        (self.dir / "src" / "sub").mkdir()
        (self.dir / "src" / "sub" / "Deep.hs").write_text(
            "module Deep where\nx :: Int\nx = 1\n")
        got = self.translate(["-c", "sub/Deep.hs", "-working-dir", "src"])
        self.assertEqual(got[5:], ["-c", "sub/Deep.hs",
                                   "-working-dir", "src"])
        # Absolute explicit root inside the invocation directory.
        got = self.translate(["-c", str(self.dir / "src" / "Main.hs"),
                              "-working-dir", "src"])
        self.assertIn("-working-dir", got[5:])
        # Relative -i traversal that stays inside after the offset.
        got = self.translate(["-c", "-i../th", "-working-dir", "src", "TH"])
        self.assertIn("../th/TH.hs", got[5:])
        # Symlink resolving to a real dir inside the invocation dir.
        (self.dir / "thalias").symlink_to(self.dir / "th",
                                          target_is_directory=True)
        got = self.translate(["-c", "-i.", "-working-dir", "thalias", "TH"])
        self.assertEqual(got[5:], ["-c", "-i.", "-working-dir",
                                   "thalias", "TH.hs"])
        got = self.translate(["-c", "TH.hs", "-working-dir", "thalias"])
        self.assertEqual(got[5:], ["-c", "TH.hs", "-working-dir",
                                   "thalias"])
        # Existing no-working-dir behaviour is preserved verbatim.
        outside = self._outside()
        got = self.translate(["-c", "../" + outside.name + "/A.hs"])
        self.assertIn("../" + outside.name + "/A.hs", got[5:])

    def test_negative_escaped_include_refuses(self):
        outside = self._outside()
        (self.dir / "src" / "inclink").symlink_to(
            outside, target_is_directory=True)
        for args in (
                ["-c", "src.hs", "-working-dir", "src",
                 "-i", str(outside)],
                ["-c", "src.hs", "-working-dir", "src", "-iinclink"],
                ["-c", "src.hs", "-working-dir", "src",
                 "-i", "../../" + outside.name],
                ["-c", "src.hs", "-working-dir", "src", "-i", "nosuchdir"],
                ["-c", "src.hs", "-working-dir", "src",
                 "-i", "../src.hs"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)

    def test_negative_invalid_working_dir_deterministic(self):
        (self.dir / "afile").write_text("module Af where\n")
        (self.dir / "dangling").symlink_to(self.dir / "nope",
                                           target_is_directory=True)
        (self.dir / "filelink").symlink_to(self.dir / "afile")
        for wd in ("afile", "nosuchdir", "dangling", "filelink"):
            with self.subTest(wd=wd), self.assertRaises(ValueError):
                self.translate(["-c", "src.hs", "-working-dir", wd])

    def test_regression_direct_door_uses_offset_actuals(self):
        # Regression (derive32 review #2): the direct door's
        # boot-archive duplicate check and hiHintOf consumed the
        # raw cwd-relative spellings, so under -working-dir they
        # canonicalized/read the wrong (cwd) files.  Both must use
        # the offset-once actuals computed after the guard; the
        # capture input stays raw (capturePinnedSources offsets).
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        self.assertIn("mapM canonPath actualInputs", ghcd)
        self.assertIn("mapM hiHintOf actualInputs", ghcd)
        self.assertNotIn("mapM canonPath inputs", ghcd)
        self.assertNotIn("mapM hiHintOf inputs", ghcd)
        self.assertIn("actualInputs = map (offsetByWorkingDir", ghcd)

    def test_regression_checked_c_working_dir_authenticated_under_wd(self):
        # Regression (derive32 review #1, completed): the guard
        # validated wd/a.c but Companion.loadBinding only
        # authenticates a plain .c basename in the invocation cwd,
        # so a checked .c under -working-dir could authenticate
        # the wrong file.  The door now refuses nothing here: it
        # passes the effective working-dir to
        # loadBindingInWorkingDir (no-working-dir is exactly the
        # old loadBinding lane), after the actual-path guard and
        # among the checked-C gates ahead of the single loader
        # validation in makeMain.
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        self.assertNotIn("checked C: explicit .c refuses -working-dir", ghcd)
        self.assertIn("Companion.loadBindingInWorkingDir", ghcd)
        call = ghcd.index("Companion.loadBindingInWorkingDir")
        self.assertIn("(workingDirOfFlags (ccFrontendFlags (mkCfg mcfg))) cPath", ghcd)
        self.assertLess(ghcd.index("checked C: explicit .c needs --entry"),
                        call)
        self.assertLess(ghcd.index("(hsInputs ++ bootInputs ++ cInputs)"),
                        call)

    def test_positive_transitive_graph_guard_home_sources_only(self):
        # Positive (+review #3): reported home-graph rows are
        # guarded with the existing checkFilePath inside-cwd check
        # before publication on the boot-lib/no-link lane
        # (publishProductionNoLink) and the implicit/auto graph
        # lane (mGraph), reusing the helper the discovered-topo
        # lane already used.  Graph reports list home sources
        # only, so shipped-library and absolute package paths
        # never reach the check (no false rejections); with no
        # working-dir the helper is the identity.
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        self.assertIn("guardHomeSourcePaths", ghcd)
        self.assertIn("checkFilePath cwd what", ghcd)
        self.assertGreaterEqual(ghcd.count("guardHomeSourcePaths"), 5)
        pub = ghcd.index("publishProductionNoLink\n  :: CompileCfg")
        body = ghcd[pub:pub + 3000]
        self.assertIn("guardHomeSourcePaths", body)
        self.assertLess(body.index("guardHomeSourcePaths"),
                        body.index("writeNoLinkArtifacts cfg targets"))

    def test_regression_transitive_guard_link_and_direct_doors(self):
        # Regression (wdreview42): the explicit production-link
        # lane captured with no graph report and the direct door
        # captured through loadInputs, so a symlinked transitive
        # Dep.hs inside a real -i dir escaped unchecked on both.
        # The link lane must capture through the graph-reporting
        # door under -working-dir (guarded at the mGraph check
        # before emission, announce kept implicit/auto-only), and
        # loadInputs must guard the transitive closure of every
        # Haskell run before capture.
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        self.assertIn(
            "captureSourcesWithGraph cliCaptureAbort captureGraph "
            "captureCfg productionRoots", ghcd)
        # Direct door (wdgraph46 followup): the ad hoc scanner walk
        # is gone; loadInputs captures through the pinned graph
        # under a working-dir and guards the reported paths.
        self.assertNotIn("guardTransitiveHomeSources", ghcd)
        self.assertIn(
            "captureSourcesWithGraph onLoadFailure captureGraph "
            "cfg run", ghcd)

    def test_regression_direct_door_guard_uses_pinned_graph(self):
        # Regression (wdgraph46): the direct-door guard walked
        # readModInfo/importsOf literal import lines, missing
        # multiline imports and CPP-generated imports, so a
        # transitive Lib symlinked outside escaped unchecked.
        # Positive (+): under a working-dir loadInputs captures
        # through the pinned graph (captureSourcesWithGraph, as
        # the link lane) and guards the reported actual paths;
        # no working-dir keeps the plain capture verbatim, and
        # library intent keeps Library's :Main suppression via
        # LibraryWithGraph.  Negative (-): a capture that never
        # reports its graph refuses fail-closed, reported paths
        # are never re-offset, and the .hs-boot/no-link lane keeps
        # its bare-only one-shot guard (explicit --make passes none).
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        capture = (ROOT / "native-hs/mstg/GHC/Driver/"
                   "MstgCapture.hs").read_text()
        self.assertNotIn("guardTransitiveHomeSources", ghcd)
        note = ghcd.index("Note [Working-dir transitive guard "
                          "on the direct door]")
        region = ghcd[note:ghcd.index("stripWorkingDirFlags ::", note)]
        for needle in ("readModInfo", "resolveMakeImport",
                       "modImports info"):
            with self.subTest(needle=needle):
                self.assertNotIn(needle, region)
        load = ghcd.index("loadInputsWith onLoadFailure cfg paths prof")
        body = ghcd[load:load + 7000]
        self.assertIn("captureSourcesWithGraph onLoadFailure "
                      "captureGraph cfg run", body)
        self.assertLess(
            body.index("captureSourcesWithGraph onLoadFailure"),
            body.index("guardHomeSourcePaths wd"))
        self.assertIn("Nothing -> do\n              result <- "
                      "captureSourcesWith onLoadFailure cfg run", body)
        self.assertIn("module graph was never ", body)
        self.assertIn("reported by the pinned capture (fail closed)",
                      body)
        # Reported paths are capture actuals: guarded as-is, never
        # offset a second time.
        guarded = body[body.index("guardHomeSourcePaths wd"):]
        guarded = guarded[:guarded.index("\n", guarded.index("rows)"))]
        self.assertNotIn("offsetByWorkingDir", guarded)
        # Roots stay raw into the capture (offset exactly once
        # inside capturePinnedSources).
        self.assertIn("captureSourcesWithGraph onLoadFailure "
                      "captureGraph cfg run", body)
        # Plain-mode intent preserved under the graph report:
        # executable/check lanes stay ExecutableWithGraph, every
        # other lane keeps Library's :Main demand suppression.
        self.assertIn("| otherwise -> LibraryWithGraph cb", ghcd)
        self.assertIn('LibraryWithGraph _ -> mkModuleName ":Main"',
                      capture)
        self.assertIn("LibraryWithGraph report -> reportGraph report",
                      capture)
        # .hs-boot / no-link reporting: the bare-root guard is now
        # load-bearing (dad586b68), not incidental arity.  GhcdMain
        # passes only bare -c boot roots (none on explicit --make);
        # the capture one-shots only those before reading rows, and
        # matchBootRoots relaxes a missing row only on --make.
        self.assertIn("bootInterfaceRows graph", capture)
        self.assertNotIn("NoLinkWithGraph _ report", capture)
        self.assertIn("NoLinkWithGraph _ bareBootRoots report", capture)
        self.assertIn("compileMissingBootRoots bareBootRoots graph",
                      capture)
        self.assertLess(
            capture.index("compileMissingBootRoots bareBootRoots graph"),
            capture.index("boots <- bootInterfaceRows graph"))
        self.assertIn("makeProductionNoLink", ghcd)
        self.assertIn("let bareBootRoots = [p | p <- actualRoots, "
                      "isBootInput p,", ghcd)
        self.assertIn("not (ccExplicitMake cfg)", ghcd)
        self.assertIn("NoLinkWithGraph (ccObjDir cfg) bareBootRoots "
                      "report", ghcd)
        self.assertIn("matchBootRoots (ccExplicitMake cfg) bootIdents "
                      "boots", ghcd)
        self.assertIn("[] | explicitMake -> Right Nothing", ghcd)
        self.assertIn("is not a reported boot source with a genuine "
                      ".hi-boot", ghcd)

    def test_regression_prelim_dirs_match_bare_make_dirs(self):
        # Regression (wdreview42): the preliminary --make -c
        # no-link lane rebuilt its include dirs as mkDirs ++ root
        # dirs ++ ".", landing in a different BMSTG cache
        # namespace than bare --make (raw searchDirs offset
        # per-entry, "sub/." vs "sub"), so cross-step reuse
        # silently never fired under -working-dir.  Both lanes
        # must build the identical searchDirs expression; the
        # flags stay lane-local (semantic-cache stripping of
        # verbosity is MstgCapture's existing contract).
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        expr = ('dedupDirs (mkDirsRev mcfg ++ map takeDirectory '
                'hsInputs ++ ["."])')
        self.assertEqual(ghcd.count(expr), 2, expr)
        nolink = ghcd.index("makeProductionNoLink\n  :: RtsAbi")
        body = ghcd[nolink:nolink + 4000]
        # Both real captures now let the pinned finder offset the
        # original search path under the same working-directory flag.
        self.assertIn("rootCfg = cfg { ccIncludeDirs = searchDirs", body)
        self.assertIn("ccFrontendFlags = ccFrontendFlags cfg", body)
        self.assertIn("captureCfg = cfg {ccIncludeDirs = searchDirs,", ghcd)
        self.assertNotIn("ccIncludeDirs = map (offsetByWorkingDir wd)", body)

    def test_negative_backpack_and_package_id_stay_refused(self):
        for args in (
                ["--backpack", "x.bkp", "-outputdir", "x.out",
                 "-fno-code", "-working-dir", "th"],
                ["--backpack", "x.bkp", "-outputdir", "x.out",
                 "-fno-code", "-working-dir=th"],
                ["--make", "-c", "src.hs", "-working-dir", "src",
                 "-package-id", "p1-0"],
                ["--make", "-c", "src.hs", "-working-dir=src",
                 "-package-id=p1-0"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)


    def test_regression_production_argv_in_uses_land_not_runner_cwd(self):
        # Regression (integrated31 pkg35): from the runner cwd the
        # raw call ERRORs resolving src/th against the runner tree;
        # _production_argv_in must translate in the land cwd (the
        # cwd the compiler subprocess gets), keep the inside-symlink
        # positive, and still refuse a land missing the directory.
        os.chdir(self.old_cwd)
        try:
            got = _production_argv_in(
                self.dir, ["-c", "-i.", "-working-dir=th", "TH"],
                self.boot)
            self.assertEqual(got[5:], ["-c", "-i.", "-working-dir=th",
                                       "TH.hs"])
            (self.dir / "thalias").symlink_to(
                self.dir / "th", target_is_directory=True)
            got = _production_argv_in(
                self.dir, ["-c", "TH.hs", "-working-dir", "thalias"],
                self.boot)
            self.assertIn("thalias", got[5:])
            empty = self.dir / "emptyland"
            empty.mkdir()
            with self.assertRaises(ValueError):
                _production_argv_in(
                    empty, ["-c", "src.hs", "-working-dir", "src"],
                    self.boot)
        finally:
            os.chdir(self.dir)


class WorkDir29Compiler(InstalledCompilerFixture):
    def _land(self, name, *, local_lib=True):
        land = self.workdir(name)
        (land / "src").mkdir()
        (land / "src" / "Main.hs").write_text(MAIN)
        # GHC searches the effective "." before appended -i directories.
        # Tests of an included Lib must give it a single provider.
        if local_lib:
            (land / "src" / "Lib.hs").write_text(LIB)
        (land / "th").mkdir()
        (land / "th" / "TH.hs").write_text(
            "module TH where\nx :: Int\nx = 1\n")
        return land

    def test_positive_installed_explicit_pair_compiles(self):
        land = self._land("wd29explicit")
        (land / "Main.hs").write_text(MAIN)
        cmd = _production_argv_in(
            land, ["--make", "-c", "Main.hs", "-working-dir", "src",
                   "-o", "Wd.jar"], self.libexec / "boot.jar")
        self.compile(self.ghc, cmd, "Wd.jar", land)

    def test_positive_installed_bare_equals_and_import_offset(self):
        land = self._land("wd29bare")
        cmd = _production_argv_in(
            land, ["--make", "-c", "-i.", "-working-dir=th", "TH",
                   "-o", "Th.jar"], self.libexec / "boot.jar")
        self.compile(self.ghc, cmd, "Th.jar", land)
        (land / "Main.hs").write_text(
            "module Main where\nimport Lib (x)\nmain :: IO ()\nmain = pure ()\n")
        cmd = _production_argv_in(
            land, ["--make", "-c", "Main.hs", "-working-dir=src",
                   "-o", "Main.jar"], self.libexec / "boot.jar")
        self.compile(self.ghc, cmd, "Main.jar", land)

    def test_negative_installed_symlink_escape_refuses_before_output(self):
        land = self._land("wd29escape")
        outside = land.parent / "wd29escape-outside"
        outside.mkdir(exist_ok=True)
        self.addCleanup(shutil.rmtree, outside, ignore_errors=True)
        (outside / "Evil.hs").write_text(
            "module Evil where\nx :: Int\nx = 5\n")
        (land / "thlink").symlink_to(outside, target_is_directory=True)
        boot = str(self.libexec / "boot.jar")
        make_base = ["--make", "--target=jvm", "--rts-abi=production",
                     "--boot-jar", boot]
        cases = [
            # Explicit root through a symlinked -working-dir (--make).
            make_base + ["-c", "-working-dir", "thlink", "Evil.hs",
                         "-o", "Evil.jar"],
            # Escaped absolute -i under a real working-dir (--make).
            make_base + ["-c", "-working-dir", "src", "-i" + str(outside),
                         "Main.hs", "-o", "Evil.jar"],
            # Explicit root through a symlinked -working-dir (direct).
            ["--target=jvm", "--rts-abi=production", "--boot-jar", boot,
             "-c", "-working-dir", "thlink", "Evil.hs", "-o", "Evil.jar"],
        ]
        for args in cases:
            with self.subTest(args=args):
                res = self.compile(self.ghc, args, "Evil.jar", land,
                                   ok=False)
                err = res.stderr.decode("utf-8", "replace")
                self.assertIn("-working-dir", err)
                self.assertIn("outside", err)
        # A symlink resolving inside the invocation dir still compiles.
        (land / "thalias").symlink_to(land / "th",
                                      target_is_directory=True)
        cmd = _production_argv_in(
            land, ["--make", "-c", "-i.", "-working-dir", "thalias", "TH",
                   "-o", "ThAlias.jar"], self.libexec / "boot.jar")
        self.compile(self.ghc, cmd, "ThAlias.jar", land)

    def test_negative_installed_checked_c_working_dir_refuses(self):
        # Regression (derive32 #1, completed): checked .c +
        # -working-dir is no longer refused as a combination; the
        # companion loader now authenticates the plain basename
        # only under the confined wd.  This unpinned Main.c still
        # refuses fail-closed at that loader -- here, deterministically,
        # because the cold child carries no pinned index -- and
        # writes no jar.  The authenticated wd success lane is
        # test_pixel_t25150_checked_c_workdir_door_triad.
        land = self._land("wd29checkedc")
        (land / "src" / "Main.c").write_text("int wd29;\n")
        boot = str(self.libexec / "boot.jar")
        args = ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", boot, "--entry", "main",
                "Main.hs", "Main.c", "-working-dir", "src",
                "-o", "Checked.jar"]
        res = self.compile(self.ghc, args, "Checked.jar", land, ok=False)
        err = res.stderr.decode("utf-8", "replace")
        self.assertIn("checked-companion", err)
        self.assertIn("GHC_JVM_TEST_C_INDEX unset", err)

    def test_installed_workdir_default_import_precedes_appended_include(self):
        # Pinned ghc --make -working-dir src -iincl Main.hs selects
        # src/Lib.hs first. Removing it exposes GHC-61689 from the second Lib.
        land = self._land("wd29order")
        (land / "src" / "Main.hs").write_text(
            "module Main where\nimport Lib (x)\nmain :: IO ()\nmain = print x\n")
        (land / "src" / "incl").mkdir()
        (land / "src" / "incl" / "Lib.hs").write_text(
            "module Lib where\ny :: Int\ny = 1\n")
        cmd = _production_argv_in(
            land, ["--make", "-c", "Main.hs", "-working-dir", "src",
                   "-iincl", "-o", "Order.jar"], self.libexec / "boot.jar")
        self.compile(self.ghc, cmd, "Order.jar", land)
        (land / "Order.jar").unlink()
        (land / "src" / "Lib.hs").unlink()
        result = self.compile(self.ghc, cmd, "Order.jar", land, ok=False)
        self.assertIn(b"GHC-61689", result.stderr)

    def test_transitive_include_symlink_escape_bootlib(self):
        # Negative (derive32 #3): a transitive home source found
        # through a real in-cwd -i dir but symlinked outside the
        # invocation directory must refuse before publication on
        # the production --make -c (boot-lib) lane.  Positive: the
        # same graph with a real in-cwd transitive file compiles.
        land = self._land("wd29trans", local_lib=False)
        (land / "src" / "Main.hs").write_text(
            "module Main where\nimport Lib (x)\nmain :: IO ()\n"
            "main = pure ()\n")
        (land / "src" / "incl").mkdir()
        (land / "src" / "incl" / "Lib.hs").write_text(LIB)
        cmd = _production_argv_in(
            land, ["--make", "-c", "Main.hs", "-working-dir", "src",
                   "-iincl", "-o", "Trans.jar"], self.libexec / "boot.jar")
        self.compile(self.ghc, cmd, "Trans.jar", land)
        outside = land.parent / "wd29trans-outside"
        outside.mkdir(exist_ok=True)
        self.addCleanup(shutil.rmtree, outside, ignore_errors=True)
        (outside / "Lib.hs").write_text(LIB)
        (land / "src" / "incl" / "Lib.hs").unlink()
        (land / "src" / "incl" / "Lib.hs").symlink_to(outside / "Lib.hs")
        res = self.compile(self.ghc, cmd, "Trans.jar", land, ok=False)
        err = res.stderr.decode("utf-8", "replace")
        self.assertIn("-working-dir", err)
        self.assertIn("outside", err)

    def test_negative_installed_transitive_escape_implicit_refuses(self):
        # Negative (derive32 #3): the same transitive symlink
        # escape on the implicit/auto-link production lane (graph
        # reported by the pinned capture) refuses before any
        # publication.
        land = self._land("wd29transimp", local_lib=False)
        (land / "src" / "Main.hs").write_text(
            "module Main where\nimport Lib (x)\nmain :: IO ()\n"
            "main = pure ()\n")
        (land / "src" / "incl").mkdir()
        outside = land.parent / "wd29transimp-outside"
        outside.mkdir(exist_ok=True)
        self.addCleanup(shutil.rmtree, outside, ignore_errors=True)
        (outside / "Lib.hs").write_text(LIB)
        (land / "src" / "incl" / "Lib.hs").symlink_to(outside / "Lib.hs")
        cmd = _production_argv_in(
            land, ["--make", "Main.hs", "-working-dir", "src", "-iincl"],
            self.libexec / "boot.jar")
        res = self.compile(self.ghc, cmd, "Main.jar", land, ok=False)
        err = res.stderr.decode("utf-8", "replace")
        self.assertIn("-working-dir", err)
        self.assertIn("outside", err)

    def _transitive_land(self, name):
        land = self._land(name, local_lib=False)
        (land / "src" / "Main.hs").write_text(
            "module Main where\nimport Lib (x)\nmain :: IO ()\n"
            "main = pure ()\n")
        (land / "src" / "incl").mkdir()
        (land / "src" / "incl" / "Lib.hs").write_text(LIB)
        return land

    def _escape_transitive(self, land, tag):
        outside = land.parent / (tag + "-outside")
        outside.mkdir(exist_ok=True)
        self.addCleanup(shutil.rmtree, outside, ignore_errors=True)
        (outside / "Lib.hs").write_text(LIB)
        (land / "src" / "incl" / "Lib.hs").unlink()
        (land / "src" / "incl" / "Lib.hs").symlink_to(outside / "Lib.hs")
        return outside

    def test_regression_installed_transitive_escape_link_and_direct(self):
        # Regression (wdreview42): explicit -o production link
        # and the direct door published a transitive source
        # symlinked out of the invocation directory.  Positive:
        # the same graph with a real in-cwd Lib compiles on both
        # lanes.  Negative: the escaped symlink refuses before
        # any jar on both lanes; an inside-resolving symlink
        # still compiles.
        land = self._transitive_land("wd29translink")
        boot = str(self.libexec / "boot.jar")
        link_cmd = _production_argv_in(
            land, ["--make", "Main.hs", "-working-dir", "src",
                   "-iincl", "-o", "Link.jar"], self.libexec / "boot.jar")
        self.compile(self.ghc, link_cmd, "Link.jar", land)
        direct_cmd = ["--target=jvm", "--rts-abi=production",
                      "--boot-jar", boot, "--entry", "main",
                      "Main.hs", "-working-dir", "src", "-iincl",
                      "-o", "Direct.jar"]
        self.compile(self.ghc, direct_cmd, "Direct.jar", land)
        # Each refusal checks the entire directory for leaked JARs.
        # Remove both previously verified positive artifacts first.
        (land / "Link.jar").unlink()
        (land / "Direct.jar").unlink()
        self._escape_transitive(land, "wd29translink")
        for args, out in ((link_cmd, "Link.jar"), (direct_cmd, "Direct.jar")):
            with self.subTest(out=out):
                res = self.compile(self.ghc, args, out, land, ok=False)
                err = res.stderr.decode("utf-8", "replace")
                self.assertIn("-working-dir", err)
                self.assertIn("outside", err)
        # Inside-resolving symlink target compiles again (direct).
        (land / "src" / "incl" / "Lib.hs").unlink()
        (land / "src" / "realLib.hs").write_text(LIB)
        (land / "src" / "incl" / "Lib.hs").symlink_to(
            land / "src" / "realLib.hs")
        self.compile(self.ghc, direct_cmd, "Direct.jar", land)

    def _direct_cmd(self, land, extra=()):
        return ["--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "--entry", "main", *extra,
                "Main.hs", "-working-dir", "src", "-iincl",
                "-o", "Direct.jar"]

    def test_regression_installed_multiline_import_escape_direct(self):
        # Regression (wdgraph46): a multiline import
        # ("import\n  Lib") was invisible to the ad hoc
        # readModInfo walk, so a transitive Lib symlinked
        # outside the invocation directory compiled on the
        # direct door.  Positive: the same graph with a real
        # in-cwd Lib, and with an inside-resolving symlink,
        # compiles.  Negative: the escaped symlink refuses
        # before any jar.
        land = self._transitive_land("wd29transmulti")
        (land / "src" / "Main.hs").write_text(
            "module Main where\nimport\n  Lib (x)\nmain :: IO ()\n"
            "main = pure ()\n")
        cmd = self._direct_cmd(land)
        self.compile(self.ghc, cmd, "Direct.jar", land)
        self._escape_transitive(land, "wd29transmulti")
        res = self.compile(self.ghc, cmd, "Direct.jar", land, ok=False)
        err = res.stderr.decode("utf-8", "replace")
        self.assertIn("-working-dir", err)
        self.assertIn("outside", err)
        (land / "src" / "incl" / "Lib.hs").unlink()
        (land / "src" / "realLib.hs").write_text(LIB)
        (land / "src" / "incl" / "Lib.hs").symlink_to(
            land / "src" / "realLib.hs")
        self.compile(self.ghc, cmd, "Direct.jar", land)

    def test_regression_installed_cpp_import_escape_direct(self):
        # Regression (wdgraph46): a CPP-generated import
        # ("#define IMP Lib" / "import IMP (x)") resolved to
        # IMP.hs (not found, skipped as external) in the ad hoc
        # walk, so the escaped transitive Lib compiled on the
        # direct door.  Positive: the same CPP graph with a
        # real in-cwd Lib compiles.  Negative: the escaped
        # symlink refuses before any jar.
        land = self._transitive_land("wd29transcpp")
        (land / "src" / "Main.hs").write_text(
            "{-# LANGUAGE CPP #-}\nmodule Main where\n"
            "#define IMP Lib\nimport IMP (x)\nmain :: IO ()\n"
            "main = pure ()\n")
        cmd = self._direct_cmd(land, ["-cpp"])
        self.compile(self.ghc, cmd, "Direct.jar", land)
        self._escape_transitive(land, "wd29transcpp")
        res = self.compile(self.ghc, cmd, "Direct.jar", land, ok=False)
        err = res.stderr.decode("utf-8", "replace")
        self.assertIn("-working-dir", err)
        self.assertIn("outside", err)

    def test_regression_installed_workdir_cache_prelim_then_bare_make(self):
        # Regression (wdreview42): a preliminary --make -c step
        # and the final bare --make under -working-dir landed in
        # different BMSTG cache namespaces, so the final step
        # recompiled everything.  Positive: with the private
        # cache env the bare step reuses the preliminary Lib
        # (no Compiling Lib line) and still links Main.
        # Negative control handled by the check04 triad (corrupt
        # payload / epoch change refuse-or-recapture fail-closed).
        import subprocess as _sp
        land = self._land("wd29cache")
        (land / "src" / "Main.hs").write_text(
            "module Main where\nimport Lib (x)\nmain :: IO ()\n"
            "main = pure ()\n")
        root = self.cwd / "wd29cache-root"
        env = dict(self.child)
        env.update({
            "GHCJVM_TESTSUITE_BMSTG_ENABLE": "1",
            "GHCJVM_TESTSUITE_BMSTG_ROOT": str(root),
            "GHCJVM_TESTSUITE_BMSTG_EPOCH": "a" * 64})
        def launch(args):
            return _sp.run([str(self.ghc), *args], cwd=land, env=env,
                           timeout=900, capture_output=True)
        prelim = launch(_production_argv_in(
            land, ["--make", "-c", "-v1", "Main.hs",
                   "-working-dir", "src"], self.libexec / "boot.jar"))
        self.assertEqual(prelim.returncode, 0,
                         prelim.stderr.decode("utf-8", "replace")[-1200:])
        self.assertIn(b"Compiling Lib", prelim.stdout + prelim.stderr)
        self.assertTrue(list(root.rglob("*.hi.bmstg")), "no cache seal")
        final = launch(_production_argv_in(
            land, ["--make", "-v1", "Main.hs", "-working-dir", "src"],
            self.libexec / "boot.jar"))
        out = final.stdout + final.stderr
        self.assertEqual(final.returncode, 0,
                         final.stderr.decode("utf-8", "replace")[-1200:])
        self.assertNotIn(b"Compiling Lib", out)
        self.assertTrue((land / "src" / "Main").is_file()
                        or (land / "Main").is_file())

    def test_negative_installed_real_door_refuses_before_output(self):
        land = self._land("wd29door")
        (land / "Main.hs").write_text(MAIN)
        base = ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar")]
        for extra in (["-c", "-working-dir=../up", "Main.hs"],
                      ["-c", "-working-dirsrc", "Main.hs"],
                      ["-c", "-working-dir", "/abs", "Main.hs"],
                      ["-c", "-working-dir="]):
            with self.subTest(extra=extra):
                self.compile(self.ghc, base + extra, "Wd.jar", land,
                             ok=False)


if __name__ == "__main__":
    unittest.main()
