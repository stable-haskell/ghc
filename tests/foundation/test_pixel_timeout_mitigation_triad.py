# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the pixel-timeout mitigation.

``profile_pixel_timeouts.py`` attributes the ``PASS -> FAIL:COMPILE_TIMEOUT``
clusters (``codeGen``/``typecheck``/``numeric``/``rts`` under
``jvm-temurin/O2``) to multi-module cold starts: a single module compiles in
~5s against the 30s deadline, but every request paid two cold JVM spawns
(``ghcjvm.compiler.Main`` + ``ghcjvm.compiler.AssembleExecutable``) even
inside the "warm" resident worker -- cold binding-admission alone costs
1.6-3.4s on a 6KB document versus ~0ms in a warm JVM. The fix is a gated
in-process build-JVM lane in ``DriverPipeline``: when
``ghcjvm.driver.inProcessBuildJvm=true`` (set only by
``ResidentSourceWorker`` at startup) the compiler and assembly stages run
the exact child tool argv through ``Main.run`` /
``AssembleExecutable.run`` in the serving JVM, with ``user.dir`` pinned to
the install home the child would see and stdout/stderr captured into the
same ``Subprocess.Outcome`` shape the ``requireStage`` gates observe. The
cold CLI path keeps the subprocess route byte-identical (zero timeout
relaxation, ``INV-TEST-003``).

Regression leg: the cold lane still spawns both stages as subprocesses
with the legacy argv; the gate defaults off; tool argv stay a strict
suffix of the child argv so the lanes cannot drift.

Positive (+) leg: the in-process lane emits a byte-identical JAR to a
real cold child compile, with a bogus ``javaExe`` no subprocess could
survive (proving the cold spawns are gone), and the worker enables the
lane at startup without adding spawn flags.

Negative (-) leg: a stage the child refuses (assembly of a jar with no
entry record) fails closed in-process with the same exit code; the host
JVM survives failing stages; malformed gate values never enable the
lane.
"""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PIPE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
        / "driver" / "DriverPipeline.java")
WORKER = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
          / "driver" / "ResidentSourceWorker.java")
CHECK = (REPO / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
         / "driver" / "InProcessBuildJvmCheck.java")
MAIN = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Main.java"
ASSEMBLE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
            / "AssembleExecutable.java")
POOL = REPO / "scripts" / "testsuite_warm_worker.py"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
FIXTURE = REPO / "frontend" / "test" / "scope" / "ReproAlias.hs"


def _have_toolchain():
    return (shutil.which("javac") is not None
            and shutil.which("java") is not None
            and FRONTEND.is_file() and os.access(FRONTEND, os.X_OK)
            and COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()
            and FIXTURE.is_file() and CHECK.is_file())


class InProcessLaneSourceTest(unittest.TestCase):
    """Regression + negative legs that need only the sources."""

    def test_regression_cold_lane_keeps_both_subprocess_stages(self):
        # Regression: with the gate unset the driver still spawns the
        # compiler (both lanes) and assembly as bounded java children
        # with the legacy argv -- the fix adds a lane, it does not
        # reroute the cold path.
        text = PIPE.read_text(encoding="utf-8")
        self.assertIn("compileArgv(resources, staged, userDocs, bootDocs, false,",
                      text)
        self.assertIn("compileArgv(resources, programJar, allDocs, List.of(), true,",
                      text)
        self.assertIn("Subprocess.run(\n              assembleArgv(", text)

    def test_regression_gate_defaults_off(self):
        # Regression: only the exact string "true" enables the lane;
        # every other entry point keeps the subprocess route.
        text = PIPE.read_text(encoding="utf-8")
        self.assertIn("IN_PROCESS_BUILD_JVM_PROPERTY", text)
        self.assertIn('"ghcjvm.driver.inProcessBuildJvm"', text)
        self.assertIn('System.getProperty(IN_PROCESS_BUILD_JVM_PROPERTY, "false")',
                      text)

    def test_regression_tool_argv_cannot_drift(self):
        # Regression: the subprocess builders delegate to the tool-argv
        # builders, so a future flag cannot land on only one lane.
        text = PIPE.read_text(encoding="utf-8")
        self.assertIn("argv.addAll(compileToolArgv(", text)
        self.assertIn("argv.addAll(assembleToolArgv(", text)

    def test_regression_user_dir_pinned_and_restored(self):
        # Regression: the child sees installHome as cwd, so the
        # in-process lane pins user.dir there for the call (covers the
        # stored boot-links lookup) and restores the ambient value.
        text = PIPE.read_text(encoding="utf-8")
        self.assertIn('System.setProperty("user.dir", resources.installHome().toString())',
                      text)
        self.assertIn('System.setProperty("user.dir", prevUserDir)', text)

    def test_regression_inprocess_entries_never_exit(self):
        # Regression: the in-process entries return the CLI exit code
        # instead of exiting, so one worker JVM serves many requests.
        self.assertIn("public static int run(String[] argv)",
                      MAIN.read_text(encoding="utf-8"))
        self.assertIn("public static int run(String[] argv)",
                      ASSEMBLE.read_text(encoding="utf-8"))

    def test_positive_worker_enables_lane_without_spawn_flags(self):
        # Positive (+): the resident worker turns the lane on in its own
        # JVM at startup. The pool spawn itself gains no flags (no cold
        # JVM flag sprawl): still plain [java, -cp, classpath, MAIN].
        text = WORKER.read_text(encoding="utf-8")
        self.assertIn("DriverPipeline.IN_PROCESS_BUILD_JVM_PROPERTY", text)
        pool = POOL.read_text(encoding="utf-8")
        self.assertIn("worker_argv = [java, \"-cp\", classpath, RESIDENT_WORKER_MAIN]",
                      pool)

    def test_negative_gate_rejects_non_true_values(self):
        # Negative (-): Boolean.parseBoolean enables only "true"
        # (case-insensitive); "1"/"yes"/"on" keep the cold route.
        import re
        text = PIPE.read_text(encoding="utf-8")
        self.assertTrue(re.search(r"Boolean\.parseBoolean\(\s*System\.getProperty",
                                  text))


@unittest.skipUnless(_have_toolchain(),
                     "in-process lane live legs need javac, java, the built "
                     "frontend+jvm classes, and the scope fixture")
class InProcessLaneLiveTest(unittest.TestCase):
    """Live legs: real cold child vs in-process lane, same document."""

    def _run_check(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            jstg_dir = tmp / "jstg"
            jstg_dir.mkdir()
            fe = subprocess.run(
                [str(FRONTEND), "--jstg-out", str(jstg_dir), str(FIXTURE)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(fe.returncode, 0, fe.stderr)
            docs = sorted(jstg_dir.glob("*.jstg.json"))
            self.assertTrue(docs, "frontend produced no JSTG document")
            classes = tmp / "check-classes"
            classes.mkdir()
            cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
            javac = subprocess.run(
                ["javac", "-cp", cp, "-d", str(classes), str(CHECK)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(javac.returncode, 0, javac.stderr)
            run = subprocess.run(
                ["java", "-cp", os.pathsep.join([str(classes), cp]),
                 "ghcjvm.compiler.driver.InProcessBuildJvmCheck",
                 str(docs[0])],
                capture_output=True, text=True, timeout=300, cwd=str(tmp))
            return run

    def test_positive_inprocess_matches_cold_child_without_spawn(self):
        # Positive (+): byte-identical JAR to the cold child with a
        # bogus javaExe (no subprocess could survive that), user.dir
        # restored, clean outcome shape.
        run = self._run_check()
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertIn("InProcessBuildJvmCheck: 4/4 legs green", run.stdout)

    def test_negative_refusals_fail_closed_and_host_survives(self):
        # Negative (-): the same run proves the refusal legs -- an
        # entry-less assembly refuses in-process with the child exit
        # code and the host JVM serves the next compile. A crash, hang,
        # or exit leak fails the check process itself.
        run = self._run_check()
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertNotIn("Exception in thread", run.stderr)
        self.assertNotIn("Exception in thread", run.stdout)


if __name__ == "__main__":
    unittest.main()
