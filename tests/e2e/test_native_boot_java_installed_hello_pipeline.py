# SPDX-License-Identifier: Apache-2.0
"""Explicit boot-Java validation hello via the installed native CLI.

Acceptance for the FIRST current-candidate install trial (EARLY, no
broad claim): a fresh Main.hs OUTSIDE the checkout compiles via the
native-installed compiler command WITH the explicit boot-Java
validation triple plus --timings; the compiler stderr must show the
BootJava validation interval opened AND closed returned; the compile
must then succeed (rc 0, Main.jar present); ONLY the built program is
copied elsewhere and launched TWICE with exact bytes.

Profile under test (explicitly UNQUALIFIED trial profile, recorded
BEFORE the run; not a performance or compatibility claim): deadline
60000 ms, heap 2g, PATH /usr/bin:/bin. The older 2000 ms bound covered
only a small Java fixture and is NOT reused for this 207-doc trial.
The 60000 ms bound sits inside the existing CPU60 / tree-4GiB /
overall-600s caps. Default-off behavior is preserved: validation runs
here ONLY because the explicit triple is passed; plain no-flags UX
remains pending until automatic selection is proven wired (never
claimed by this file).

A timing END line with outcome=returned ALONE is not validation
PASS: this leg binds the actual caller route -- the gate ran, the
compile then succeeded, the artifact exists, the copy is hash-equal,
and both runs produce exact bytes. Pre/post tool-digest equality and
the complete doc set are enforced inside the compiler (any failure
refuses the build loudly); they are not re-proven here.

Leg (real execution under the admitted controller; SKIPS LOUDLY when
the admitted-controller env is absent, and a skip is NOT acceptance):

  boot-java-explicit-hello-twice: fresh Main.hs -> native-installed
      compile with the explicit triple + --timings -> BootJava
      BEGIN/END returned in compiler stderr + rc 0 -> ONLY the jar
      copied elsewhere -> two clean-env runs: exact `Hello JVM!\n`
      (11 B), empty stderr, rc 0 each.

Admission mirrors `native-installed-hello-check`: requires
`GHC_JVM_NATIVE_PLAN_LEASED=1` plus the installed native CLI
(`GHC_JVM_DEMO_CMD`) and the caller-bound compiler profile
(`GHC_JVM_TEST_COMPILER_PROFILE`); otherwise the leg SKIPS LOUDLY.
All Haskell sources are generated at runtime in owned tmp dirs
OUTSIDE the checkout (no fixture files).

Infrastructure: this file defines NO child-running helpers of its
own. It reuses the maintained CLI-basics helpers (`_prologue` for
admission/gating, `_compile` as the only compiler call site,
`_record_inputs` for exact argv/input bindings, `_stable_files`,
`_place_only_jar` for the copy-only rule, `_run_jar` as the only
program-run call site, `_assert_file_bindings` for the end-of-leg
stability check) plus `demo.fresh_work` / `demo.retain_build`. No
network. No historical /tmp artifacts at runtime.

Status: UNRUN in this shell (owed to the admitted heavy window owned
by Root). Run under the admitted controller as:
`python3 -B -u tests/e2e/test_native_boot_java_installed_hello_pipeline.py
NativeBootJavaInstalledHelloPipeline.test_explicit_boot_java_hello_twice -v`
"""
from __future__ import annotations

import importlib.util
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BASICS_SPEC = importlib.util.spec_from_file_location(
    "native_installed_cli_basics_for_boot_java",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py")
assert BASICS_SPEC is not None and BASICS_SPEC.loader is not None
basics = importlib.util.module_from_spec(BASICS_SPEC)
sys.modules[BASICS_SPEC.name] = basics
BASICS_SPEC.loader.exec_module(basics)

# Explicit trial profile, recorded BEFORE the run. Unqualified: the
# 2000 ms bound covered only a small fixture; 60000 ms is chosen for
# this first bulk-207 trial inside existing caps, not as a claim.
BOOT_DEADLINE_MS = "60000"
BOOT_HEAP = "2g"
BOOT_PATH = "/usr/bin:/bin"


class NativeBootJavaInstalledHelloPipeline(unittest.TestCase):
    maxDiff = 4096

    def test_explicit_boot_java_hello_twice(self) -> None:
        """Fresh Main.hs -> explicit-triple + timings compile with
        BootJava BEGIN/END returned in compiler stderr -> ONLY the jar
        copied elsewhere -> two clean-env runs with exact bytes."""
        pro = basics._prologue(self, "bootjava")
        logdir = pro.logdir
        work = basics.demo.fresh_work(self, "native-cli-bootjava-")
        (work / "Main.hs").write_text(basics.HELLO_SRC, encoding="utf-8")
        # Copy dir pre-created so the recorded run commands name the
        # copied jar and match the actual run argv below.
        elsewhere = basics.demo.fresh_work(self, "native-cli-bootjava-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli),
                        "--boot-java-deadline-ms", BOOT_DEADLINE_MS,
                        "--boot-java-heap", BOOT_HEAP,
                        "--boot-java-path", BOOT_PATH,
                        "--timings", "Main.hs"],
            "run-1": [str(pro.java), "-jar", str(copied)],
            "run-2": [str(pro.java), "-jar", str(copied)],
        }
        bindings = basics._record_inputs(self, logdir, files=basics._stable_files(pro),
                                        commands=commands)
        cpl = basics._compile(self, pro, "compile", commands["compile"], work)
        basics.demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"explicit-profile compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), f"Main.jar missing after rc 0\nlog: {logdir}")
        # The gate ran through the actual caller route: the validation
        # interval opened and closed returned AND the compile then
        # succeeded. An END line alone would not be PASS.
        boot_lines = [line for line in cpl.stderr.split(b"\n")
                      if b"boot-java-validation" in line]
        begins = [line for line in boot_lines if b"BEGIN boot-java-validation" in line]
        ends = [line for line in boot_lines if b"END boot-java-validation" in line]
        self.assertTrue(begins,
                        f"no BootJava BEGIN interval in compiler stderr\nlog: {logdir}")
        self.assertTrue(ends,
                        f"no BootJava END interval in compiler stderr\nlog: {logdir}")
        for line in ends:
            self.assertIn(b"outcome=returned", line,
                          f"BootJava END without returned: {line!r}\nlog: {logdir}")
        basics._place_only_jar(self, pro, jar, copied)
        for label in ("run-1", "run-2"):
            run = basics._run_jar(self, pro, label, commands[label], elsewhere)
            self.assertEqual(run.returncode, 0,
                             f"{label} rc={run.returncode}\nlog: {logdir}")
            self.assertEqual(run.stdout, basics.HELLO_OUT,
                             f"{label} stdout={run.stdout!r}\nlog: {logdir}")
            self.assertEqual(len(run.stdout), 11)
            self.assertEqual(run.stderr, b"",
                             f"{label} stderr={run.stderr!r}\nlog: {logdir}")
        basics._assert_file_bindings(self, bindings)
