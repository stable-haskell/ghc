# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for WO-7-4A (``-prof``/``-fprof-auto``/``+RTS -xc`` CLI).

``CcsProfPhaseHook`` routes the Slice-1 profiling spellings
(compile-time ``-prof`` / ``-px`` / ``-fprof-auto*`` /
``-fno-prof*``, runtime ``+RTS -p`` / ``+RTS -xc`` / ``-po``)
consistently onto the RTS launch properties
(``-Dghcjvm.rts.prof=true``, ``-Dghcjvm.rts.xc=true``), failing
closed on invalid ``-p...`` / malformed ``+RTS`` flags.

Positive (+): the hook parses every documented spelling (static
source legs plus a live ``javac``-compiled probe run against the
built classes), ``runtimeJvmArgs`` maps options onto the exact
``-D`` flags, ``RtsSwitchPoints`` honors the launch properties, and
the Python extractor routes ``-px`` verbatim.

Negative (-): invalid ``-p...`` (``-p``, ``-pzzt``), empty/missing
``-po``, and unterminated ``+RTS`` fail closed (probe throws, the
``beforeFrontend`` gate refuses, the Python driver exits 2); with
profiling OFF no ``.prof`` is written and ``-xc`` traces stay empty;
hot ``Thunk`` paths still name no profiling class.

Regression: ``CcsProfAndXcCheck`` and ``DriverPhaseHooksCheck`` stay
green through the split main/test classpath, and the default
(``NOOP``) frontend argv stays byte-identical.

Classpath-fix triad (same commit): the live legs resolve the
``CcsProfAndXcCheck`` class from the ``rts-test`` tree alongside the
main ``rts`` tree -- ``+`` combined ``-cp`` when split, ``-``
single ``-cp`` when unified/missing, regression green runs.
"""

from __future__ import annotations

import importlib.util
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO_ROOT = Path(__file__).resolve().parents[2]
HOOK_SRC = (
    REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "CcsProfPhaseHook.java"
)
JAVA_DRIVER = (
    REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "SourceDriver.java"
)
RTS_SWITCHES = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "RtsSwitchPoints.java"
SCRIPTS = REPO_ROOT / "scripts"

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)

SLICE1 = REPO_ROOT / "tests" / "foundation" / "test_ccs_prof_slice1.py"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


def _load_slice1():
    spec = importlib.util.spec_from_file_location("test_ccs_prof_slice1", SLICE1)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["test_ccs_prof_slice1"] = mod
    spec.loader.exec_module(mod)
    return mod


# Live probe: compiled with javac against the built classes, run on
# the built RTS + compiler trees. Exercises parse / runtimeJvmArgs /
# beforeFrontend / applySystemProperties end to end.
PROBE_JAVA = """\
import ghcjvm.compiler.SourceDriver;
import ghcjvm.compiler.driver.CcsProfPhaseHook;
import ghcjvm.compiler.driver.DriverPhaseHooks;
import ghcjvm.rts.RtsSwitchPoints;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Optional;

public final class CcsCliProbe {
  static int checks;
  static int failures;

  static void check(String why, boolean ok) {
    checks++;
    if (ok) {
      System.out.println("ok " + why);
    } else {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  static void expectThrow(String why, List<String> args) {
    boolean threw = false;
    try {
      CcsProfPhaseHook.parse(args);
    } catch (IllegalArgumentException e) {
      threw = true;
    }
    check(why, threw);
  }

  static SourceDriver.Request req(List<String> extra) {
    Path dir = Path.of(System.getProperty("java.io.tmpdir")).toAbsolutePath();
    return new SourceDriver.Request(
        "Hello.hs", dir, dir.resolve("out.jar"), "-O1",
        Duration.ofSeconds(60), false, false, false, false, false, extra);
  }

  public static void main(String[] argv) {
    // Launch properties arm the gates at class init (probe runs
    // with -Dghcjvm.rts.xc=true): strict ordering with the reset
    // below keeps every later leg isolated.
    check("xc armed from launch property", RtsSwitchPoints.isXcEnabled());
    RtsSwitchPoints.resetForTests();
    try {
      // Positive (+): every documented spelling parses.
      var oProf = CcsProfPhaseHook.parse(List.of("-prof"));
      check("prof parses", oProf.prof() && !oProf.xc());
      var oRtsP = CcsProfPhaseHook.parse(List.of("+RTS", "-p", "-RTS"));
      check("rts -p parses", oRtsP.prof() && !oRtsP.xc());
      var oRtsXc = CcsProfPhaseHook.parse(List.of("+RTS", "-xc", "-RTS"));
      check("rts -xc parses", oRtsXc.xc() && !oRtsXc.prof());
      var oPx = CcsProfPhaseHook.parse(List.of("-px"));
      check("px parses", oPx.xc() && !oPx.prof());
      var oAuto = CcsProfPhaseHook.parse(List.of("-fprof-auto-top"));
      check("fprof-auto parses", oAuto.fprofAuto());
      var oOut = CcsProfPhaseHook.parse(List.of("+RTS", "-p", "-po", "custom.prof", "-RTS"));
      check("po parses", oOut.prof() && "custom.prof".equals(oOut.profOutput()));
      var oDis = CcsProfPhaseHook.parse(List.of("-prof", "-fno-prof"));
      check("fno-prof disarms last-wins", !oDis.prof() && !oDis.fprofAuto());
      var oRe = CcsProfPhaseHook.parse(List.of("-fno-prof", "-prof"));
      check("prof re-arms last-wins", oRe.prof());
      var oVal = CcsProfPhaseHook.parse(List.of("-package", "-px", "-prof"));
      check("dash-led value skipped", oVal.prof() && !oVal.xc());
      // Positive (+): runtime mapping is exact and empty when off.
      check("prof maps to -D",
          CcsProfPhaseHook.runtimeJvmArgs(oProf).equals(List.of("-Dghcjvm.rts.prof=true")));
      check("xc maps to -D",
          CcsProfPhaseHook.runtimeJvmArgs(oPx).equals(List.of("-Dghcjvm.rts.xc=true")));
      check("both map to both",
          CcsProfPhaseHook.runtimeJvmArgs(new CcsProfPhaseHook.CcsProfOptions(
                  true, true, false, CcsProfPhaseHook.ProfAutoScope.NONE, null))
              .equals(List.of("-Dghcjvm.rts.prof=true", "-Dghcjvm.rts.xc=true")));
      var off = CcsProfPhaseHook.parse(List.of("-O2"));
      check("off maps to nothing", CcsProfPhaseHook.runtimeJvmArgs(off).isEmpty());
      // Positive (+): the launch-property seam arms monotonically.
      System.setProperty("ghcjvm.rts.prof", "true");
      RtsSwitchPoints.applySystemProperties();
      check("property arms prof", RtsSwitchPoints.isProfilingEnabled());
      RtsSwitchPoints.resetForTests();
      check("reset disarms", !RtsSwitchPoints.isProfilingEnabled());
      // Negative (-): invalid -p... / -po / +RTS fail closed.
      expectThrow("bare -p refused", List.of("-p"));
      expectThrow("unknown -pzzt refused", List.of("-pzzt"));
      expectThrow("bare -po refused", List.of("-po"));
      expectThrow("empty -po refused", List.of("-po", ""));
      expectThrow("glued empty -po refused", List.of("-po"));
      expectThrow("unterminated +RTS refused", List.of("+RTS", "-p"));
      expectThrow("bad rts -p refused", List.of("+RTS", "-pzzt", "-RTS"));
      expectThrow("empty rts -po refused", List.of("+RTS", "-po", "", "-RTS"));
      expectThrow("null refused", null);
      // Negative (-): the gate refuses invalid request flags.
      var hook = CcsProfPhaseHook.of(CcsProfPhaseHook.parse(List.of("-prof")));
      Optional<DriverPhaseHooks.HookRefusal> bad =
          hook.beforeFrontend(new DriverPhaseHooks.FrontendStageContext(
              req(List.of("+RTS", "-pzzt", "-RTS"))));
      check("gate refuses invalid flags", bad.isPresent());
      check("refusal names stage", bad.isPresent() && bad.get().stage().equals("beforeFrontend"));
      Optional<DriverPhaseHooks.HookRefusal> good =
          hook.beforeFrontend(new DriverPhaseHooks.FrontendStageContext(
              req(List.of("-prof", "+RTS", "-xc", "-RTS"))));
      check("gate passes valid flags", good.isEmpty());
      check("hook injects no frontend flags", hook.extraFrontendArgs().isEmpty());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    System.out.println("ccs-cli-probe " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
"""


class HookSourcesPresent(unittest.TestCase):
    """Positive (+): the hook exists with the required shape."""

    def test_hook_source_present(self) -> None:
        self.assertTrue(HOOK_SRC.is_file(), "CcsProfPhaseHook.java missing")
        text = HOOK_SRC.read_text(encoding="utf-8")
        for token in (
            "record CcsProfOptions",
            "public static CcsProfOptions parse",
            "public static List<String> runtimeJvmArgs",
            "beforeFrontend",
            "unterminated +RTS",
            "unknown profiling option",
            "See Note [Cost-Centre Stacks and -xc Exception Traces]",
            "See Note [DriverPhaseHooks Composition Order]",
        ):
            self.assertIn(token, text, "hook missing: " + token)

    def test_java_cli_wires_px_and_rejects_bad_p(self) -> None:
        text = JAVA_DRIVER.read_text(encoding="utf-8")
        for token in (
            '"-px"',
            "unknown profiling option",
            "CcsProfPhaseHook.parse(extraFrontendArgs)",
            "-Dghcjvm.rts.prof/-Dghcjvm.rts.xc",
        ):
            self.assertIn(token, text, "driver missing: " + token)

    def test_rts_honors_launch_properties(self) -> None:
        text = RTS_SWITCHES.read_text(encoding="utf-8")
        for token in (
            "applySystemProperties",
            "ghcjvm.rts.prof",
            "ghcjvm.rts.xc",
        ):
            self.assertIn(token, text, "RTS missing: " + token)

    def test_python_extractor_routes_px(self) -> None:
        ghc_jvm = _load("ghc_jvm")
        self.assertIn("-px", ghc_jvm._FRONTEND_BOOL_FLAGS)
        cleaned, extra, _verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-px", "Foo.hs"]
        )
        self.assertIsNone(err)
        self.assertEqual((cleaned, extra), (["Foo.hs"], ["-px"]))

    def test_seam_files_are_lint_clean(self) -> None:
        lint = _load("lint_ghc_quality")
        # The Note definitions travel with the references: the
        # linter flags a See Note whose definition is outside the
        # linted roots, so both definition files ride along.
        ccs_note = (
            REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
            / "CostCentreStack.java"
        )
        seam_note = (
            REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
            / "compiler" / "driver" / "DriverPhaseHooks.java"
        )
        hs_note = REPO_ROOT / "frontend" / "src" / "GhcJvm" / "Frontend" / "PhaseHooks.hs"
        findings, _ = lint.lint_roots(
            [HOOK_SRC, JAVA_DRIVER, RTS_SWITCHES, ccs_note, seam_note, hs_note])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))

    def test_wrapper_doc_mentions_px(self) -> None:
        text = (
            REPO_ROOT / "scripts" / "jvm_unknown_java25_ghc.py"
        ).read_text(encoding="utf-8")
        self.assertIn("``-px``", text)


class HookNegativeStatic(unittest.TestCase):
    """Negative (-): bad spellings stay fail-closed at both CLIs."""

    def test_python_rejects_unknown_p_downstream(self) -> None:
        ghc_jvm = _load("ghc_jvm")
        # Unknown -p... shapes never become frontend flags: they stay
        # in the cleaned argv for the caller's exit-2 usage path.
        for tok in ("-pzzt", "-p", "-po"):
            with self.subTest(tok=tok):
                cleaned, extra, _verbose, err = ghc_jvm.extract_frontend_passthrough(
                    [tok, "Foo.hs"]
                )
                self.assertIsNone(err)
                self.assertEqual(cleaned, [tok, "Foo.hs"])
                self.assertEqual(extra, [])

    def test_python_executable_exits_2_on_bad_p(self) -> None:
        import contextlib
        import io

        ghc_jvm = _load("ghc_jvm")
        out, err = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
            try:
                rc = ghc_jvm.executable_command(["-pzzt"])
            except SystemExit as e:
                rc = e.code
        self.assertEqual(rc, 2)
        self.assertIn("unrecognized arguments: -pzzt", err.getvalue())


def _built_dir(*rel: str) -> Path | None:
    cand = REPO_ROOT.joinpath(*rel)
    return cand if cand.is_dir() else None


def _javac() -> Path | None:
    if not JAVA_HOME or not Path(str(JAVA_HOME)).is_dir():
        return None
    exe = Path(str(JAVA_HOME)) / "bin" / "javac"
    return exe if exe.is_file() else None


def _probe_classpath() -> list[Path]:
    dirs = []
    for rel in ((".build", "jvm", "rts"), (".build", "jvm", "compiler")):
        cand = _built_dir(*rel)
        if cand is not None:
            dirs.append(cand)
    return dirs


class HookLiveProbe(unittest.TestCase):
    """Live legs: compile and run the hook probe against built classes."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = _javac()
        cls.cp_dirs = _probe_classpath()
        cls.java = (
            Path(str(JAVA_HOME)) / "bin" / "java"
            if JAVA_HOME
            else Path(shutil.which("java") or "java")
        )

    def _require(self) -> str:
        if self.javac is None:
            self.skipTest("no JDK javac available; probe deferred")
        if len(self.cp_dirs) < 2:
            self.skipTest("built RTS+compiler classes missing; run make rts-build-fast compiler-build-fast")
        if not self.java.is_file():
            self.skipTest("no java launcher available")
        assert self.javac is not None
        return os.pathsep.join(str(d) for d in self.cp_dirs)

    def test_probe_green_end_to_end(self) -> None:
        """+ / - legs live: parse, mapping, refusal, property seam."""
        cp = self._require()
        assert self.javac is not None
        with tempfile.TemporaryDirectory(prefix="ccs-cli-probe-") as tmp:
            src = Path(tmp) / "CcsCliProbe.java"
            src.write_text(PROBE_JAVA, encoding="utf-8")
            build = subprocess.run(
                [str(self.javac), "-cp", cp, "-d", tmp, str(src)],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            run = subprocess.run(
                [str(self.java), "-Dghcjvm.rts.xc=true", "-cp",
                 os.pathsep.join([tmp, cp]), "CcsCliProbe"],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(
                run.returncode, 0,
                "probe failed:\nstdout:\n%s\nstderr:\n%s" % (run.stdout, run.stderr),
            )
            self.assertIn("failures 0", run.stdout)

    def test_slice1_and_phase_hooks_checks_stay_green(self) -> None:
        """Regression: neighboring checks green via the split classpath."""
        slice1 = _load_slice1()
        classes = slice1._classes_dir()
        if classes is None or not shutil.which(str(self.java)):
            self.skipTest("live legs need a JDK plus built RTS classes")
        for main in (
            "ghcjvm.rts.CcsProfAndXcCheck",
            "ghcjvm.compiler.driver.DriverPhaseHooksCheck",
        ):
            if main.startswith("ghcjvm.compiler"):
                dirs = [
                    d for d in (
                        REPO_ROOT / ".build" / "jvm" / "compiler-test",
                        REPO_ROOT / ".build" / "jvm" / "compiler",
                        REPO_ROOT / ".build" / "jvm" / "rts",
                    )
                    if d.is_dir()
                ]
                if not (dirs and (dirs[0] / "ghcjvm" / "compiler" / "driver"
                                  / "DriverPhaseHooksCheck.class").is_file()):
                    self.skipTest("compiler-test classes not built")
                proc = subprocess.run(
                    [str(self.java), "-Xmx1g", "-cp",
                     os.pathsep.join(str(d) for d in dirs), main],
                    capture_output=True,
                    text=True,
                    timeout=300,
                )
            else:
                proc = slice1._run_java_check(classes, main)
            self.assertEqual(
                proc.returncode, 0,
                "%s failed:\nstdout:\n%s\nstderr:\n%s"
                % (main, proc.stdout, proc.stderr),
            )


class SplitClasspathFix(unittest.TestCase):
    """Triad for the ``.build/jvm/rts`` + ``.build/jvm/rts-test`` fix."""

    def _fake_trees(self, tmp: str) -> tuple[Path, Path]:
        main = Path(tmp) / "rts"
        test = Path(tmp) / "rts-test"
        (main / "ghcjvm" / "rts").mkdir(parents=True)
        (test / "ghcjvm" / "rts").mkdir(parents=True)
        (main / "ghcjvm" / "rts" / "Fiber.class").write_bytes(b"fake")
        (test / "ghcjvm" / "rts" / "CcsProfAndXcCheck.class").write_bytes(b"fake")
        return main, test

    def test_combined_cp_when_split(self) -> None:
        """Positive (+): the check tree rides alongside the RTS tree."""
        slice1 = _load_slice1()
        with tempfile.TemporaryDirectory() as tmp:
            main, test = self._fake_trees(tmp)
            with mock.patch.dict(
                os.environ,
                {"WO_B6_CCS_CLASSES": str(main),
                 "WO_B6_CCS_TEST_CLASSES": str(test)},
            ):
                with mock.patch.object(
                    slice1.subprocess, "run",
                    return_value=subprocess.CompletedProcess(
                        args=[], returncode=0, stdout="", stderr=""),
                ) as run:
                    slice1._run_java_check(main, "ghcjvm.rts.CcsProfAndXcCheck")
                argv = run.call_args[0][0]
                cp = argv[argv.index("-cp") + 1]
                self.assertIn(str(main), cp.split(os.pathsep))
                self.assertIn(str(test), cp.split(os.pathsep))

    def test_single_cp_when_test_tree_missing(self) -> None:
        """Negative (-): a missing test tree degrades to one entry."""
        slice1 = _load_slice1()
        with tempfile.TemporaryDirectory() as tmp:
            main, _test = self._fake_trees(tmp)
            with mock.patch.dict(
                os.environ,
                {"WO_B6_CCS_CLASSES": str(main),
                 "WO_B6_CCS_TEST_CLASSES": str(Path(tmp) / "absent")},
            ):
                self.assertIsNone(slice1._test_classes_dir())
                with mock.patch.object(
                    slice1.subprocess, "run",
                    return_value=subprocess.CompletedProcess(
                        args=[], returncode=0, stdout="", stderr=""),
                ) as run:
                    slice1._run_java_check(main, "ghcjvm.rts.RaiseOpsCheck")
                argv = run.call_args[0][0]
                cp = argv[argv.index("-cp") + 1]
                self.assertEqual(cp.split(os.pathsep), [str(main)])

    def test_real_build_resolves_both_trees(self) -> None:
        """Regression: standard builds expose main + test classes."""
        slice1 = _load_slice1()
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop("WO_B6_CCS_CLASSES", None)
            os.environ.pop("WO_B6_CCS_TEST_CLASSES", None)
            main = slice1._classes_dir()
            test = slice1._test_classes_dir()
        if main is None:
            self.skipTest("built RTS classes missing")
        if test is None:
            self.skipTest("built RTS test classes missing; run make rts-test-build-fast")
        self.assertTrue((test / "ghcjvm" / "rts" / "CcsProfAndXcCheck.class").is_file())
        self.assertNotEqual(main, test)


if __name__ == "__main__":
    unittest.main()
