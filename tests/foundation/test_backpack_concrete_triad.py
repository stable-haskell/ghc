#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Triad: concrete Backpack compiles for real and launches.

Regression: compile/run shapes were elaborated through the
-fno-code typecheck door (adapter-injected) and Python rewrote
``nothing`` progress into fake ``.o`` paths; the -o run shape then
died on the session's dynamic-output gate and its jar was never
packaged runnable, and per-unit jars lacked sibling-unit metadata.
Positive: compile and -o run shapes ride the concrete production
door with no -fno-code; the -o jar is snapshot-packaged with a real
entry, per-unit jars are built over their dependency closure, and
the explicit -fno-code typecheck shape is unchanged.
Negative: -fno-code+-o, duplicate/non-bare/unsafe -o, backend
selectors, -fno-write-interface on the concrete lane, and
non-elaborate lanes refuse fail-closed before any write.
Failure handling (auditpack20 F1/F3/F4, F2 validated): a capture
export/lint failure aborts pinned elaboration from the hook and
reports every recorded failure sorted; both publish shapes run the
bare-unit and missing-deps checks before any write and the -o entry
is derived from captured main-unit modules (never a guessed
``"Main"``); publication stages to temp files and renames atomically
so a failed run preserves prior good artifacts and writes no partial
set; publication never deletes jars it did not produce (the
``.out`` directory may hold unowned files). F2 (inner ``.hs``
pragmas) was validated against pinned
``doBackpack``: inline DeclD modules are pre-parsed with
``ms_hspp_opts = dflags`` and never re-read from external ``.hs``
files, so the recipe-header/effective-session gates govern the
concrete lane and no inner-pragma machinery is added.
Behavioural leg: NativeSessionCheck bkpCompile* (captured STG,
no .o, -o accepted, -fno-write-interface refused).
"""
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402
import unified_testsuite_argv as ua  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
NS = (ROOT / "native-hs/ghcd/GHC/Driver/NativeSession.hs").read_text()
MAIN = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
CAP = (ROOT / "native-hs/ghcd/GHC/Driver/BackpackCapture.hs").read_text()
CHECK = (ROOT / "native-hs/ghcd/NativeSessionCheck.hs").read_text()
ADAPTER_SRC = (ROOT / "scripts/ghc_testsuite_compiler_adapter.py").read_text()

ELAB = dict(backpack_typecheck_lane=True, backpack_elaborate_lane=True)


class ConcreteBase(unittest.TestCase):
    def setUp(self):
        self.td = tempfile.TemporaryDirectory(); self.addCleanup(self.td.cleanup)
        self.root = Path(self.td.name); self.boot = self.root / "boot.jar"
        self.boot.write_bytes(b"x")
        self._cwd = os.getcwd(); os.chdir(self.root); self.addCleanup(os.chdir, self._cwd)
    def prod(self, argv):
        return ua.production_argv(list(argv), self.boot)


class Regression(ConcreteBase):
    def test_compile_shape_no_fno_code_anywhere(self):
        shape = ["--backpack", "bkp01.bkp", "-outputdir", "bkp01.out"]
        fwd = ad.compile_arguments(shape, **ELAB)
        self.assertNotIn("-fno-code", fwd)
        prod = self.prod(fwd)
        self.assertNotIn("-fno-code", prod)
        self.assertEqual(prod.count("--backpack"), 1)
        self.assertIn("bkp01.out", prod)
        self.assertTrue(ad._is_production_backpack_typecheck(prod))
        self.assertTrue(ad._keep_make_progress(prod))

    def test_no_manufactured_progress_source(self):
        self.assertNotIn("_align_backpack_elaborated_progress", ADAPTER_SRC)
        self.assertNotIn("forwarded.append('-fno-code')", ADAPTER_SRC)

    def test_capture_failure_aborts_elaboration(self):
        # F1 regression: pre-fix the hook recorded an export/lint
        # failure, returned genuine LFInfos, and pinned elaboration
        # continued into dependent units (writing their interfaces)
        # while only the last-recorded failure was ever reported.
        self.assertIn("recordFailureAndAbort", CAP)
        self.assertIn(
            "throwIO (userError (formatBackpackCaptureFailures allFailed))",
            CAP)
        self.assertNotIn("((u, m), msgs) : _", CAP)

    def test_o_shape_checks_and_explicit_entry(self):
        # F3 regression: pre-fix the -o branch skipped the bare-unit
        # and missing-deps checks and guessed entry "Main" whenever
        # the main unit was not a sole module, so the failure surfaced
        # later as a root-less archive error blaming the wrong cause.
        pub = MAIN[MAIN.index("publishBackpackCompile ::"):
                   MAIN.index("-- | Publish planned files")]
        self.assertLess(pub.index("filter (not . backpackBareName) units"),
                        pub.index("case mOut of"))
        self.assertLess(pub.index("backpackMissingDeps captured"),
                        pub.index("case mOut of"))
        self.assertNotIn('_ -> "Main"', pub)
        self.assertIn("backpackEntryModule captured", pub)
        self.assertIn('":Main"', pub)

    def test_atomic_publish_preserves_prior_artifacts(self):
        # F4 regression: pre-fix B.writeFile truncated each target in
        # place, so a later write failure destroyed a prior good jar
        # that had just been truncated.
        seg = MAIN[MAIN.index("-- | Publish planned files"):
                   MAIN.index("-- | Approved-token grammar")]
        self.assertIn("openBinaryTempFile (takeDirectory path)", seg)
        self.assertNotIn("B.writeFile path bytes", seg)
        # Protection (replaces the unsafe stale-jar sweep added in
        # 394d0b653): publication must never delete unowned jars in
        # <stem>.out; it only ever writes its own planned outputs.
        self.assertNotIn("removeStaleBackpackJars", MAIN)
        self.assertNotIn("removeStaleBackpackJars", seg)

    def test_shaped_o_compares_outputFile_not_dyn(self):
        # Regression (bkprun01/09, RepPolyBackpack2): pinned -o sets
        # outputFile_ (Session.hs: sepArg (setOutputFile . Just));
        # -dyno sets dynOutputFile_. The pre-fix gate compared
        # dynOutputFile_ against the shaped -o, so every legit -o
        # run shape died before capture. The gate must compare
        # outputFile_, deny any dyn output, and clear both before
        # nested elaboration (ExeSession inherits outputFile_).
        self.assertIn("outputFile_ df3 /= shapedOut", NS)
        self.assertIn("dynOutputFile_ df3 /= Nothing", NS)
        # Scope to the concrete session by slicing from its header.
        sess = NS[NS.index("backpackCompileSession ::"):]
        seg = sess[sess.index("let dfForced = df3 { ghcMode = CompManager"):
                   sess.index("_ <- G.setSessionDynFlags dfForced")]
        self.assertIn("outputFile_ = Nothing", seg)
        self.assertIn("dynOutputFile_ = Nothing", seg)
        self.assertNotIn("dynOutputFile_ df3 /= shapedOut", NS)

    def test_indefinite_only_genuinely_allows_empty_capture(self):
        # Regression (bkp07/bkp31): entirely indefinite recipes
        # elaborate through pinned TcSessions (noBackend), so
        # doBackpack succeeds yet no STG exists upstream either.
        # Empty capture is allowed only on pinned evidence: every
        # unit doBackpack registered during the run (addUnit's
        # unitIsIndefinite) is indefinite, and none was omitted.
        self.assertIn("recordBackpackUnitKinds", CAP)
        self.assertIn("unitIsIndefinite", NS)
        self.assertIn("listUnitInfo", NS)
        self.assertIn("bkpIndef", CHECK)


class Positive(ConcreteBase):
    def test_run_shape_rides_concrete_door(self):
        shape = ["-o", "bkprun01", "--backpack", "bkprun01.bkp",
                 "-outputdir", "bkprun01.out"]
        fwd = ad.compile_arguments(shape, **ELAB)
        self.assertNotIn("-fno-code", fwd)
        prod = self.prod(fwd)
        self.assertNotIn("-fno-code", prod)
        self.assertIn("-o", prod); self.assertIn("bkprun01", prod)
        self.assertTrue(ad._is_production_backpack_typecheck(prod))

    def test_typecheck_shape_unchanged(self):
        shape = ["--backpack", "b.bkp", "-fno-code", "-fwrite-interface",
                 "-outputdir", "b.out"]
        fwd = ad.compile_arguments(shape, **ELAB)
        self.assertEqual(fwd.count("-fno-code"), 1)
        prod = self.prod(fwd)
        self.assertIn("-fno-code", prod)
        self.assertNotIn("-o", prod)

    def test_run_shape_session_gate_accepts_shaped_o(self):
        # Regression: the session compared the shaped -o against
        # dynOutputFile_ (-dyno's field), so every legitimately
        # shaped -o run shape died before capture. The gate must
        # compare outputFile_, deny dyn output, and the concrete
        # lane must clear both before doBackpack.
        self.assertIn("outputFile_ df3 /= shapedOut", NS)
        self.assertIn("dynOutputFile_ df3 /= Nothing", NS)
        self.assertIn("outputFile_ = Nothing", NS)
        self.assertIn("dynOutputFile_ = Nothing", NS)

    def test_haskell_concrete_door_shape(self):
        # Real pinned-doBackpack concrete lane: real backend stands,
        # force-recomp defeats upsweep skips, capture installed,
        # empty/failed capture fails closed in the capture module.
        self.assertIn("nativeBackpackCompile", NS)
        self.assertIn("Opt_ForceRecomp", NS)
        self.assertIn("installBackpackCapture", NS)
        self.assertIn("backendSupportsInterfaceWriting (backend df3)", NS)
        self.assertIn("publishBackpackCompile", MAIN)
        self.assertIn("no STG module captured (fail closed)", CAP)
        self.assertIn("bkpCompile captured", CHECK)
        self.assertIn("bkpCompile no .o", CHECK)
        self.assertIn("bkpCompileRun", CHECK)
        self.assertIn("bkpCompileAtOff", CHECK)

    def test_run_shape_packaged_runnable_from_snapshot(self):
        # The -o jar must be the production runnable packaging over
        # one snapshot read (entry record + launcher manifest), never
        # the raw user archive written bare.
        self.assertIn("loadPinnedProductionJarSnapshot boot", MAIN)
        self.assertIn("packageProductionExecutableSnapshotWithPrimBounds", MAIN)
        self.assertIn("ejsEntryModuleName = entryMod", MAIN)
        self.assertIn("compileJvmArchiveWith ms modules", MAIN)

    def test_per_unit_jars_built_over_dependency_closure(self):
        # Cross-unit imports resolve only when sibling metadata rides
        # the same compileJvmArchiveWith call; a unit whose provider
        # module is missing from its own unit refuses before writes.
        self.assertIn("backpackClosureModules", MAIN)
        self.assertIn("backpackMissingDeps", MAIN)
        self.assertLess(MAIN.index("backpackMissingDeps captured"),
                        MAIN.index("writeAllOrRollback [(stem"))
        self.assertLess(MAIN.index("filter (not . backpackBareName) units"),
                        MAIN.index("writeAllOrRollback [(stem"))
        self.assertIn("compileJvmArchiveWith ms (backpackClosureModules captured u)", MAIN)

    def test_publication_rolls_back_on_write_failure(self):
        # Staged temp+rename publication: temps are removed and
        # prior destinations restored on failure (pre-fix shape
        # truncated destinations in place, then deleted them).
        self.assertIn("writeAllOrRollback", MAIN)
        self.assertIn("rollbackBackpackWrites", MAIN)
        self.assertIn("removeFile tmp", MAIN)
        self.assertIn("prior artifacts preserved", MAIN)

    def test_finish_reports_every_failure_sorted(self):
        self.assertIn("sortOn fst failed", CAP)
        self.assertIn("formatBackpackCaptureFailures", CAP)
        self.assertIn("formatBackpackCaptureFailures", CHECK)

    def test_entry_derived_from_captured_main_unit(self):
        self.assertIn("backpackEntryModule", MAIN)
        self.assertIn("refusing to guess the entry module", MAIN)

    def test_typecheck_lane_still_explicit_fno_code(self):
        self.assertIn("want exactly one -fno-code (typecheck-only Backpack lane)", NS)
        self.assertIn("compile lane refuses -fno-write-interface", NS)


class Negative(ConcreteBase):
    def test_fno_code_plus_o_refused(self):
        with self.assertRaises((ValueError, ad.AdapterError)):
            self.prod(["--backpack", "b.bkp", "-fno-code", "-o", "b",
                       "-outputdir", "b.out"])
        with self.assertRaises(ad.AdapterError):
            ad.compile_arguments(
                ["-o", "b", "--backpack", "b.bkp", "-fno-code",
                 "-outputdir", "b.out"], **ELAB)

    def test_duplicate_and_path_o_refused(self):
        for argv in (["-o", "b", "--backpack", "b.bkp", "-o", "c",
                      "-outputdir", "b.out"],
                     ["-o", "x/b", "--backpack", "b.bkp",
                      "-outputdir", "b.out"],
                     ["--backpack", "b.bkp", "-o", "x/b",
                      "-outputdir", "b.out"],
                     ["-o", "..", "--backpack", "b.bkp",
                      "-outputdir", "b.out"],
                     ["--backpack", "b.bkp", "-o", ".",
                      "-outputdir", "b.out"],
                     ["--backpack", "b.bkp", "-o", "b.bkp",
                      "-outputdir", "b.out"],
                     ["--backpack", "b.bkp", "-o", "b.out",
                      "-outputdir", "b.out"],
                     ["--backpack", "b.bkp", "-o", "x\\b",
                      "-outputdir", "b.out"]):
            with self.assertRaises((ValueError, ad.AdapterError)):
                self.prod(argv)
        # The recogniser must not keep (or synthesise around) a
        # production-shaped argv whose -o is unsafe.
        for bad in ("..", ".", "b.bkp", "b.out", "x\\b"):
            prod = ["--backpack", "--target=jvm", "--rts-abi=production",
                    "--boot-jar", "boot.jar", "b.bkp", "-outputdir",
                    "b.out", "-o", bad]
            self.assertFalse(ad._is_production_backpack_typecheck(prod), bad)

    def test_backend_selector_and_default_lane_refused(self):
        with self.assertRaises(ad.AdapterError):
            ad.compile_arguments(
                ["--backpack", "b.bkp", "-fobject-code",
                 "-outputdir", "b.out"], **ELAB)
        with self.assertRaises(ad.AdapterError):
            ad.compile_arguments(
                ["--backpack", "b.bkp", "-outputdir", "b.out"],
                backpack_typecheck_lane=True)
        # Haskell shape gates (source-level, coordinator-built leg
        # exercises them behaviourally in NativeSessionCheck):
        self.assertIn("compile lane refuses -fno-code", NS)
        self.assertIn("compile lane refuses ", NS)

    def test_inner_hs_pragmas_not_applied_to_inline_modules(self):
        # F2 validated against pinned GHC.Driver.Backpack
        # (hsModuleToModSummary): inline DeclD modules arrive
        # pre-parsed in ms_parsed_mod with ms_hspp_opts = dflags
        # (the gated session flags) and a fake location; no per-module
        # header is re-read, so an inner LANGUAGE/OPTIONS_GHC pragma
        # cannot enable TemplateHaskell or a splice on this lane.
        # The behavioural negative is NativeSessionCheck's
        # bkpCompileInnerTH leg (inner TH pragma + splice refuses).
        self.assertIn("hsModuleToModSummary", CAP)
        self.assertIn("ms_hspp_opts = dflags", CAP)
        self.assertIn("bkpCompileInnerTH", CHECK)

    def test_dyn_output_and_concrete_omission_refused(self):
        # (-): -dyno (dynOutputFile_) is never a shaped -o: the
        # parsed gate denies it even when it arrives via @rsp, and
        # an empty capture with any definite unit registered (a
        # concrete compilation omitted) still fails closed.
        self.assertIn("dynOutputFile_ df3 /= Nothing", NS)
        self.assertIn("bkpCompileDyn", CHECK)
        self.assertIn("bkpCompileOmit", CHECK)
        self.assertIn("no STG module captured (fail closed)", CAP)


FIXTURES = ROOT / "tests/foundation/fixtures/testsuite_backpack"
INST_GHC = os.environ.get("G37_INSTALLED_GHC", "")
INST_BOOT = os.environ.get("G37_BOOT_JAR", "")


@unittest.skipUnless(INST_GHC and INST_BOOT,
                     "needs G37_INSTALLED_GHC/G37_BOOT_JAR pair")
class InstalledIntegration(unittest.TestCase):
    """Executable legs against the installed ghc on existing fixtures.

    Positive: bktrirun -o produces a runnable jar; bktritc is
    genuinely indefinite-only (interfaces, no jar). Negative:
    indefinite-only with -o refuses by missing root and writes no
    executable; -dyno refuses; an unowned jar in .out survives a
    concrete per-unit publication byte-for-byte.
    """

    def _stage(self, fixture, stem):
        td = tempfile.TemporaryDirectory()
        self.addCleanup(td.cleanup)
        root = Path(td.name)
        (root / (stem + ".bkp")).write_bytes(
            (FIXTURES / (fixture + ".bkp")).read_bytes())
        return root

    def _run_ghc(self, root, argv):
        return subprocess.run([INST_GHC, *argv], cwd=str(root),
                              capture_output=True, text=True, timeout=180)

    def _prod(self, shape):
        return ua.production_argv(ad.compile_arguments(shape, **ELAB),
                                  Path(INST_BOOT))

    def test_installed_run_shape_produces_runnable_jar(self):
        root = self._stage("bktrirun", "bktrirun")
        shape = ["-o", "bktrirun", "--backpack", "bktrirun.bkp",
                 "-outputdir", "bktrirun.out"]
        proc = self._run_ghc(root, self._prod(shape))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        out = root / "bktrirun"
        self.assertTrue(out.is_file())
        self.assertEqual(out.read_bytes()[:2], b"PK")
        java = shutil.which("java") or (
            str(Path(os.environ["JAVA_HOME"]) / "bin" / "java")
            if os.environ.get("JAVA_HOME") else None)
        self.assertTrue(java and os.access(java, os.X_OK),
                        "a runnable JDK is required to verify the installed jar")
        run = subprocess.run([java, "-Xverify:all", "-jar", "bktrirun"],
                             cwd=str(root), capture_output=True,
                             text=True, timeout=60)
        self.assertEqual(run.returncode, 0, run.stderr[-2000:])
        self.assertEqual(run.stdout, "Hello World\n")

    def test_installed_indefinite_only_typechecks_without_jar(self):
        root = self._stage("bktritc", "bktritc")
        shape = ["--backpack", "bktritc.bkp", "-outputdir", "bktritc.out"]
        proc = self._run_ghc(root, self._prod(shape))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        his = list(root.glob("bktritc.out/**/*.hi"))
        self.assertTrue(his, "indefinite units must write interfaces")
        self.assertEqual(list(root.glob("bktritc.out/*.jar")), [])
        self.assertFalse((root / "bktritc").exists())

    def test_installed_indefinite_only_with_o_refuses_no_executable(self):
        root = self._stage("bktritc", "bktritc")
        shape = ["-o", "bktritc", "--backpack", "bktritc.bkp",
                 "-outputdir", "bktritc.out"]
        proc = self._run_ghc(root, self._prod(shape))
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("no modules captured for the main unit",
                      proc.stderr + proc.stdout)
        self.assertFalse((root / "bktritc").exists())

    def test_installed_dyno_refused(self):
        root = self._stage("bktrirun", "bktrirun")
        argv = ["--backpack", "--target=jvm", "--rts-abi=production",
                "--boot-jar", INST_BOOT, "bktrirun.bkp",
                "-outputdir", "bktrirun.out", "-o", "bktrirun",
                "-dyno", "bktrirun-dyn"]
        proc = self._run_ghc(root, argv)
        self.assertNotEqual(proc.returncode, 0)
        self.assertFalse((root / "bktrirun").exists())
        self.assertFalse((root / "bktrirun-dyn").exists())

    def test_installed_publication_preserves_unowned_jar(self):
        root = self._stage("bktricompile", "bktricompile")
        outdir = root / "bktricompile.out"
        outdir.mkdir()
        keep = outdir / "keepme.jar"
        keep.write_bytes(b"unowned-sentinel")
        shape = ["--backpack", "bktricompile.bkp",
                 "-outputdir", "bktricompile.out"]
        proc = self._run_ghc(root, self._prod(shape))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual(keep.read_bytes(), b"unowned-sentinel")
        self.assertTrue((outdir / "q.jar").is_file())
        self.assertTrue((outdir / "r.jar").is_file())


if __name__ == "__main__":
    unittest.main()
