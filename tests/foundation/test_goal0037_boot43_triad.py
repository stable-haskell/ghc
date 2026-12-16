#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 boot43 triad: explicit .hs-boot on the compile-only lane.

Regression: upstream Makefiles run ``ghc -c X.hs-boot`` as an explicit
positional (Tc267/Tc266/Tc271/T1133/T4003 sequences); the adapter
classifier refused every non-.hs/.lhs positional with exit 2
(``unsupported source/input 'T1133.hs-boot'``) although the pinned
frontend owns explicit boot targets and emits a genuine .hi-boot.
Positive (+): ``-c`` boot positionals (alone, with -O/-odir, mixed
with .hs roots) ride the adapter and the production --make door as
compile-only sources.  Negative (-): boot without -c (link profile),
missing or non-UTF-8 boot files, and .cmm neighbors refuse
fail-closed at the classifier / production door.  GhcdMain publishes
the pinned session's own .hi-boot bytes for bare -c boot roots and
never a JAR for them; an explicit --make -c isolated boot root gets
no publication at all, exactly as stock (installed lane).

Bootrev46 findings: nested modules (``Data.Foo``) must publish
under ``-hidir``/``-odir`` (parent dirs created); boot destinations
join the distinct-output guard (planted symlinks / hardlinked
sources refuse before any write, never truncating a source); the
``-working-dir`` root guard covers ``.hs-boot`` roots before
capture; and the adapter boot gate resolves under the effective
``-working-dir``.
"""
from __future__ import annotations

import os
import shutil
import subprocess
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


def _production_argv_in(land, args, boot):
    prev = Path.cwd()
    os.chdir(land)
    try:
        return argv_mod.production_argv(list(args), boot)
    finally:
        os.chdir(prev)

BOOT_A = "module Tc267a where\ndata T\n"
BOOT_B = "module Tc267b where\nimport {-# SOURCE #-} Tc267a\n"
LIB = "module B where\nx = 1\n"


class Boot43Triad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="boot43-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot_jar = self.dir / "boot.jar"
        self.boot_jar.write_bytes(b"jar")
        (self.dir / "Tc267a.hs-boot").write_text(BOOT_A)
        (self.dir / "Tc267b.hs-boot").write_text(BOOT_B)
        (self.dir / "B.hs").write_text(LIB)
        (self.dir / "Bad.hs-boot").write_bytes(b"\xff\xfe module Bad")
        self.old_cwd = Path.cwd()
        self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)

    # Regression: -c Tc267a.hs-boot refused exit-2 before the fix.
    def test_regression_explicit_boot_compile_only_rides(self):
        got = adapter.compile_arguments(["-c", "Tc267a.hs-boot"])
        self.assertIn("-c", got)
        self.assertIn("Tc267a.hs-boot", got)

    def test_positive_boot_shapes_ride(self):
        cases = [
            ["-c", "-O", "Tc267b.hs-boot"],
            ["-c", "-O", "Tc267a.hs-boot"],
            ["-c", "Tc267a.hs-boot", "B.hs"],
            ["--make", "-c", "Tc267a.hs-boot"],
        ]
        for args in cases:
            with self.subTest(args=args):
                got = adapter.compile_arguments(list(args))
                self.assertTrue(any(a.endswith(".hs-boot") for a in got))

    def test_positive_production_door_compile_only_boot(self):
        got = argv_mod.production_argv(
            ["-c", "Tc267a.hs-boot"], str(self.boot_jar))
        self.assertIn("Tc267a.hs-boot", got)
        self.assertIn("-c", got)

    # Explicit bare translator check (bootrev60): a bare -c .hs-boot
    # root must omit the synthesized --make (single-shot lane, so
    # ccExplicitMake stays False and bare retention/one-shot apply);
    # an explicitly user-supplied --make keeps it, and the retained
    # -fno-code lane keeps it too (its door refuses boot roots
    # downstream, fail closed -- never routed to the boot lane).
    def test_positive_bare_boot_translator_omits_make(self):
        boot = str(self.boot_jar)
        for args in (["-c", "Tc267a.hs-boot"],
                     ["-c", "Tc267a.hs-boot", "B.hs"],
                     ["-c", "-O", "Tc267b.hs-boot"]):
            with self.subTest(args=args):
                got = argv_mod.production_argv(list(args), boot)
                self.assertNotIn("--make", got)
                self.assertTrue(any(a.endswith(".hs-boot") for a in got))
        got = argv_mod.production_argv(
            ["--make", "-c", "Tc267a.hs-boot"], boot)
        self.assertIn("--make", got)
        got = argv_mod.production_argv(
            ["-c", "-fno-code", "Tc267a.hs-boot"], boot)
        self.assertIn("--make", got)

    def test_negative_boot_without_compile_only_refuses(self):
        for args in (["Tc267a.hs-boot", "-o", "out"],
                     ["--make", "Tc267a.hs-boot"],
                     ["Tc267a.hs-boot"]):
            with self.subTest(args=args):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(args))
        with self.assertRaises(ValueError):
            argv_mod.production_argv(
                ["Tc267a.hs-boot", "-o", "out"], str(self.boot_jar))

    def test_negative_missing_malformed_and_cmm_refuse(self):
        for args in (["-c", "Missing.hs-boot"],
                     ["-c", "Bad.hs-boot"],
                     ["-c", "X.cmm"]):
            with self.subTest(args=args):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(args))

    # Regression (bootrev46 #4): the adapter boot gate read the
    # path relative to the invocation directory, so a boot file
    # existing only under -working-dir was falsely refused.
    def test_regression_boot_only_under_working_dir_rides(self):
        sub = self.dir / "sub"
        sub.mkdir()
        (sub / "Only.hs-boot").write_text(BOOT_A)
        (sub / "BadSub.hs-boot").write_bytes(b"\xff\xfe module BadSub")
        for args in (["-working-dir", "sub", "-c", "Only.hs-boot"],
                     ["-working-dir=sub", "-c", "Only.hs-boot"],
                     ["-c", "-working-dir", "sub", "Only.hs-boot"]):
            with self.subTest(args=args):
                got = adapter.compile_arguments(list(args))
                self.assertIn("Only.hs-boot", got)
        for args in (["-working-dir", "sub", "-c", "Missing.hs-boot"],
                     ["-working-dir=sub", "-c", "BadSub.hs-boot"],
                     ["-working-dir", "sub", "-c", "Bad.hs-boot"]):
            with self.subTest(args=args):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(args))

    # Regression (bootrev46 #1-#3): source-level pins for the
    # Haskell lane the installed class below exercises end-to-end.
    def test_regression_ghcd_boot_publication_guards(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        # #1 nested dest: parent of the full dest is created.
        self.assertIn("createDirectoryIfMissing True (takeDirectory dest)",
                      ghcd)
        self.assertIn("bootInterfaceDest cfg src modN", ghcd)
        # #2 boot dests join the distinct-output guard.
        self.assertIn("guardDistinctOutputs cfg targets sourcePaths rows "
                      "(map fst plans) bootPlans", ghcd)
        guard = ghcd[ghcd.index("bootInterfaces ="):]
        self.assertIn("bootInterfaceDest cfg src n",
                      guard[:guard.index("duplicateOf")])
        self.assertIn('".hi-boot"', ghcd[ghcd.index("bootInterfaceDest ::"):])
        # #3 working-dir root guard covers .hs-boot roots.
        self.assertIn("isHsInput p || isBootInput p", ghcd)

    # Regression (stock probes): stock -odir without -hidir
    # puts .hi-boot beside the boot source (Data/Foo.hi-boot), never
    # under -odir and never Data/Data; -hidir alone routes it.
    def test_regression_boot_dest_ignores_odir_never_doubles(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        sl = ghcd.index("bootInterfaceDest ::")
        dest_fn = ghcd[sl:ghcd.index("publishBootInterface", sl)]
        self.assertNotIn("ccObjDir", dest_fn)
        self.assertNotIn("takeDirectory src", dest_fn)
        self.assertIn('dropExtension src ++ ".hi-boot"', dest_fn)
        self.assertIn("ccHiDir cfg", dest_fn)

    # Regression: under -no-keep-hi-files the public writers skip
    # emission entirely (never write-then-delete a public file, so
    # a sentinel destination is retained untouched); retention is
    # honoured only in explicit --make mode (see keepPublicHi).
    def test_regression_no_keep_skips_never_deletes_public(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        self.assertNotIn("removeInterfaceFile", ghcd)
        self.assertNotIn("interfaceExists", ghcd)
        self.assertIn("keepPublicHi", ghcd)
        self.assertIn("ccExplicitMake = True", ghcd)

    # Regression: the --make capture graph summarises an explicit
    # .hs-boot root but its upsweep skips isolated boot nodes, so
    # bare -c publication refused "not a reported boot source". The
    # no-link capture lane must one-shot compile missing summaries
    # that are explicit bare -c roots (compileOne') in scratch, hook
    # cleared, before reading boot rows -- and only those.
    def test_regression_capture_one_shots_missing_boot_roots(self):
        cap = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text()
        self.assertIn("compileMissingBootRoots bareBootRoots graph", cap)
        self.assertIn("compileMissingBootRoots :: [FilePath] -> ModuleGraph",
                      cap)
        self.assertIn("NoLinkWithGraph (Maybe FilePath) [FilePath]", cap)
        self.assertIn("compileOne'", cap)
        self.assertIn("stgToCmmHook = Nothing", cap)
        self.assertIn("emptyHomeModInfoLinkable", cap)
        self.assertLess(cap.index("compileMissingBootRoots bareBootRoots graph"),
                        cap.index("boots <- bootInterfaceRows graph"))
        self.assertIn("ms_hsc_src ms == HsBootFile", cap)
        # Only explicit roots qualify: canonical root identity, and
        # no broad exception catch decides "missing" in the helper.
        helper = cap[cap.index("compileMissingBootRoots ::"):]
        helper = helper[:helper.index("bootInterfaceRows ::")]
        self.assertIn("canonicalizePath", helper)
        self.assertNotIn("SomeException", helper)

    # Positive (+): the documented dispatch pins the lane split --
    # bare -c roots are passed to the capture and publish; explicit
    # --make passes none and publishes nothing for an isolated root.
    def test_positive_boot_dispatch_documented_and_distinguishes_make(self):
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
        self.assertIn("Note [boot43 one-shot .hs-boot dispatch]", ghcd)
        self.assertIn("keepPublicHi cfg = ccKeepHiFiles cfg "
                      "|| not (ccExplicitMake cfg)", ghcd)
        self.assertIn("not (ccExplicitMake cfg)", ghcd)
        self.assertIn("matchBootRoots (ccExplicitMake cfg)", ghcd)
        self.assertIn("--target=jvm --rts-abi=production --boot-jar PATH -c",
                      ghcd)

    # Negative (-): one-shot stays inside the guarded graph/scratch
    # session, restricted to explicit roots -- it must never fall
    # back to a native pipeline entry point, compile transitive
    # summaries, or run on the explicit --make lane.
    def test_negative_capture_one_shot_stays_in_graph_no_link_lane(self):
        cap = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text()
        self.assertNotIn("import GHC.Driver.Pipeline (oneShot", cap)
        branch = cap[cap.index("NoLinkWithGraph _ bareBootRoots report"):]
        self.assertIn("compileMissingBootRoots bareBootRoots graph",
                      branch[:branch.index("boots <- bootInterfaceRows")])
        # Empty-interface guarantee (3792da7ed): only a does-not-exist
        # read counts as missing; an existing-but-empty .hi-boot and
        # every other IO error fail closed, never a faked empty row.
        reader = cap[cap.index("readBootInterface ::"):]
        reader = reader[:reader.index("bootInterfaceRows ::")]
        self.assertIn('ioError (userError "empty boot interface")', reader)
        self.assertIn("isDoesNotExistError e -> pure BS.empty", reader)
        self.assertIn("otherwise -> throwIO e", reader)
        self.assertIn("bytes <- liftIO (readBootInterface ms)", cap)


class Boot43Installed(InstalledCompilerFixture):
    """Installed lane: nested .hi-boot publication + collision refusals."""

    def _run(self, land, args):
        if self.hits.exists():
            self.hits.unlink()
        res = subprocess.run([str(self.ghc), *args], cwd=land,
                             env=self.child, timeout=900,
                             capture_output=True)
        self.assertFalse(self.hits.exists())
        return res

    def _land(self, name, mod="Data.Foo", rel="Data/Foo.hs-boot"):
        land = self.workdir(name)
        src = land / rel
        src.parent.mkdir(parents=True, exist_ok=True)
        src.write_text(f"module {mod} where\ndata T\n")
        return land, src

    def test_positive_installed_nested_boot_publishes_hi_boot_bytes(self):
        land, src = self._land("boot43nested")
        cmd = self._ghcd_argv(
            False, ["-c", "Data/Foo.hs-boot", "-hidir", "hi-out",
                    "-odir", "obj-out"])
        res = self._run(land, cmd)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        dest = land / "hi-out/Data/Foo.hi-boot"
        self.assertTrue(dest.is_file(), res.stderr[-1000:])
        body = dest.read_bytes()
        self.assertTrue(body)
        self.assertNotEqual(body, src.read_bytes())
        self.assertIn(b"Foo", body)
        self.assertEqual(list(land.rglob("*.jar")), [])

    def test_positive_installed_boot_under_working_dir(self):
        land = self.workdir("boot43wd")
        (land / "src").mkdir()
        (land / "src/Bar.hs-boot").write_text(
            "module Bar where\ndata T\n")
        cmd = self._ghcd_argv(
            False, ["-c", "-working-dir", "src", "Bar.hs-boot",
                    "-hidir", "hi-out", "-odir", "obj-out"])
        res = self._run(land, cmd)
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertTrue((land / "hi-out/Bar.hi-boot").is_file())

    def test_negative_installed_boot_dest_symlink_and_collision_refuse(self):
        # Symlink at the boot dest pointing at the source: following
        # it would truncate the source; the guard must refuse first.
        land, src = self._land("boot43symlink")
        hi = land / "hi-out/Data"
        hi.mkdir(parents=True)
        victim = src.read_bytes()
        (hi / "Foo.hi-boot").symlink_to(src)
        cmd = self._ghcd_argv(
            False, ["-c", "Data/Foo.hs-boot", "-hidir", "hi-out",
                    "-odir", "obj-out"])
        res = self._run(land, cmd)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        self.assertEqual(src.read_bytes(), victim)
        err = res.stderr.decode("utf-8", "replace")
        self.assertTrue("collision" in err or "not a regular file" in err,
                        err[-1000:])
        # Hardlinked dest (same inode as the source) refuses alike.
        land2, src2 = self._land("boot43hardlink")
        hi2 = land2 / "hi-out/Data"
        hi2.mkdir(parents=True)
        os.link(src2, hi2 / "Foo.hi-boot")
        victim2 = src2.read_bytes()
        cmd2 = self._ghcd_argv(
            False, ["-c", "Data/Foo.hs-boot", "-hidir", "hi-out",
                    "-odir", "obj-out"])
        res2 = self._run(land2, cmd2)
        self.assertNotEqual(res2.returncode, 0, res2.stderr[-1000:])
        self.assertEqual(src2.read_bytes(), victim2)
        self.assertEqual(list(land2.rglob("*.jar")), [])

    def test_negative_installed_boot_working_dir_escape_refuses_as_root(self):
        land = self.workdir("boot43escape")
        outside = land.parent / "boot43escape-outside"
        outside.mkdir(exist_ok=True)
        self.addCleanup(shutil.rmtree, outside, ignore_errors=True)
        (outside / "Evil.hs-boot").write_text(
            "module Evil where\ndata T\n")
        # The working-dir itself is a real in-land dir; only the boot
        # root inside it symlinks outside.  Before the fix the root
        # guard dropped .hs-boot roots, so capture read it and only
        # the post-capture graph-source guard refused ("graph
        # source", never "root ... outside").
        (land / "src").mkdir()
        (land / "src/Evil.hs-boot").symlink_to(outside / "Evil.hs-boot")
        boot = str(self.libexec / "boot.jar")
        args = ["--target=jvm", "--rts-abi=production",
                "--boot-jar", boot, "-c", "-working-dir", "src",
                "Evil.hs-boot", "-hidir", "hi-out", "-odir", "obj-out"]
        res = self._run(land, args)
        self.assertNotEqual(res.returncode, 0, res.stderr[-1000:])
        err = res.stderr.decode("utf-8", "replace")
        self.assertIn("root", err)
        self.assertIn("outside", err)
        self.assertFalse((land / "hi-out/Evil.hi-boot").exists())

    # Installed keep-hi probes (stock): bare -c single-shot
    # keeps .hi-boot even under -no-keep-hi-files and -odir never
    # receives it; explicit --make honours no-keep by skipping
    # public emission (sentinel retained, never write-then-delete).
    def _ghcd_argv(self, explicit_make, tail):
        args = []
        if explicit_make:
            args.append("--make")
        args += ["--target=jvm", "--rts-abi=production",
                 "--boot-jar", str(self.libexec / "boot.jar")]
        return args + list(tail)

    def test_regression_installed_bare_c_boot_keeps_despite_no_keep(self):
        land, _src = self._land("boot43keepbare")
        res = self._run(land, self._ghcd_argv(
            False, ["-c", "Data/Foo.hs-boot", "-odir", "obj",
                    "-no-keep-hi-files"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertTrue((land / "Data/Foo.hi-boot").is_file())
        self.assertFalse((land / "obj/Data/Foo.hi-boot").exists())
        self.assertFalse((land / "Data/Data/Foo.hi-boot").exists())

    # Regression (stock bare -c vs explicit --make): bare -c one-shot
    # publishes a nested .hi-boot under -hidir where the graph load
    # alone skipped the isolated boot node.
    def test_regression_installed_bare_c_boot_publishes_under_hidir(self):
        land, src = self._land("boot43barehidir")
        res = self._run(land, self._ghcd_argv(
            False, ["-c", "Data/Foo.hs-boot", "-hidir", "hi-out",
                    "-odir", "obj-out"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        dest = land / "hi-out/Data/Foo.hi-boot"
        self.assertTrue(dest.is_file(), res.stderr[-1000:])
        body = dest.read_bytes()
        self.assertTrue(body)
        self.assertNotEqual(body, src.read_bytes())
        self.assertEqual(list(land.rglob("*.jar")), [])

    # Regression (stock explicit --make): an isolated .hs-boot root
    # is ignored by the --make upsweep -- nothing is published even
    # under -hidir with -keep-hi-files last-wins, exit 0, no JAR.
    def test_regression_installed_explicit_make_isolated_boot_ignored(self):
        land, _src = self._land("boot43makisolated")
        res = self._run(land, self._ghcd_argv(
            True, ["-c", "Data/Foo.hs-boot", "-hidir", "hi-out",
                   "-odir", "obj-out",
                   "-no-keep-hi-files", "-keep-hi-files"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(list(land.rglob("*.hi-boot")), [])
        self.assertEqual(list(land.rglob("*.jar")), [])

    # Positive (+): real installed cycle evidence.  Upstream Tc266
    # (typecheck/should_compile, makefile_test): Tc266 imports
    # Tc266a, which imports {-# SOURCE #-} Tc266, so Tc266.hs-boot
    # closes a cycle and the stock --make upsweep compiles it.
    # With the boot file an explicit root on the explicit --make
    # lane, its genuine row therefore publishes (per keepPublicHi)
    # -- unlike the isolated root above, which publishes nothing.
    # Negative (-): under -no-keep-hi-files the explicit lane skips
    # even this cycle row (sentinel at the dest retained).
    def test_positive_installed_explicit_make_cycle_boot_publishes(self):
        def land_cycle(name):
            land = self.workdir(name)
            (land / "Tc266.hs").write_text(
                "module Tc266 where\nimport Tc266a\ndata T = T\nf = T\n")
            (land / "Tc266a.hs").write_text(
                "module Tc266a where\nimport {-# SOURCE #-} Tc266\n")
            (land / "Tc266.hs-boot").write_text(
                "module Tc266 where\ndata T\nf :: T\n")
            return land
        land = land_cycle("boot43cycle")
        src = land / "Tc266.hs-boot"
        res = self._run(land, self._ghcd_argv(
            True, ["-c", "Tc266.hs", "Tc266.hs-boot",
                   "-hidir", "hi-out", "-odir", "obj-out"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        dest = land / "hi-out/Tc266.hi-boot"
        self.assertTrue(dest.is_file(), res.stderr[-1000:])
        body = dest.read_bytes()
        self.assertTrue(body)
        self.assertNotEqual(body, src.read_bytes())
        self.assertIn(b"Tc266", body)
        self.assertFalse((land / "obj-out/Tc266.hi-boot").exists())
        land2 = land_cycle("boot43cyclenokeep")
        dest2 = land2 / "hi-out/Tc266.hi-boot"
        dest2.parent.mkdir(parents=True)
        dest2.write_bytes(b"SENTINEL-HI-BOOT")
        res2 = self._run(land2, self._ghcd_argv(
            True, ["-c", "Tc266.hs", "Tc266.hs-boot",
                   "-hidir", "hi-out", "-no-keep-hi-files"]))
        self.assertEqual(res2.returncode, 0, res2.stderr[-2000:])
        self.assertEqual(dest2.read_bytes(), b"SENTINEL-HI-BOOT")

    def test_negative_installed_explicit_make_no_keep_skips_sentinel(self):
        land, _src = self._land("boot43keepmake")
        res = self._run(land, self._ghcd_argv(
            True, ["-c", "Data/Foo.hs-boot", "-hidir", "hi-out",
                   "-no-keep-hi-files"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertFalse((land / "hi-out/Data/Foo.hi-boot").exists())
        # Sentinel at the public dest: skipped emission retains it
        # byte-for-byte (never overwritten, never deleted).
        land2, _src2 = self._land("boot43keepsentinel")
        dest = land2 / "hi-out/Data/Foo.hi-boot"
        dest.parent.mkdir(parents=True)
        dest.write_bytes(b"SENTINEL-HI-BOOT")
        res2 = self._run(land2, self._ghcd_argv(
            True, ["-c", "Data/Foo.hs-boot", "-hidir", "hi-out",
                   "-no-keep-hi-files"]))
        self.assertEqual(res2.returncode, 0, res2.stderr[-2000:])
        self.assertEqual(dest.read_bytes(), b"SENTINEL-HI-BOOT")

    def test_negative_installed_explicit_make_no_keep_skips_hi(self):
        land = self.workdir("boot43keepordinary")
        src = land / "Data/Foo.hs"
        src.parent.mkdir(parents=True)
        src.write_text("module Data.Foo where\nx = ()\n")
        hi = land / "hi/Data/Foo.hi"
        hi.parent.mkdir(parents=True)
        hi.write_bytes(b"SENTINEL-HI")
        res = self._run(land, self._ghcd_argv(
            True, ["-c", "Data/Foo.hs", "-hidir", "hi",
                   "-no-keep-hi-files"]))
        self.assertEqual(res.returncode, 0, res.stderr[-2000:])
        self.assertEqual(hi.read_bytes(), b"SENTINEL-HI")
        # Bare -c single-shot keeps .hi even under no-keep.
        land2 = self.workdir("boot43keepordinarybare")
        src2 = land2 / "Data/Foo.hs"
        src2.parent.mkdir(parents=True)
        src2.write_text("module Data.Foo where\nx = ()\n")
        res2 = self._run(land2, self._ghcd_argv(
            False, ["-c", "Data/Foo.hs", "-hidir", "hi",
                    "-no-keep-hi-files"]))
        self.assertEqual(res2.returncode, 0, res2.stderr[-2000:])
        self.assertTrue((land2 / "hi/Data/Foo.hi").is_file())


if __name__ == "__main__":
    unittest.main()
