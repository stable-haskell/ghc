# SPDX-License-Identifier: Apache-2.0
"""RCA W173 triad: the sat capture builds Paps through ``Pap.ofN``.

Regression
  ``CatchStmPure.jar`` (``native-classfile-writer-check``) threw
  ``java.lang.InstantiationError: ghcjvm.rts.Pap`` (exit 4) once
  ``CatchStmEntry.$wentrySuccess`` reached
  ``ModuleSchedSat.satCaptureOps`` with a non-empty capture.  That
  emitter still produced ``new Pap; dup; ...; invokespecial
  Pap.<init>``, but ``Pap`` has been ``public abstract sealed`` since
  Wave 26A and ``Pap.ofN`` is the exact static factory successor of the
  retired public constructor.  The jar must now contain ZERO
  ``new ghcjvm/rts/Pap`` / ``Pap.<init>`` and run to exit 0 with the
  70-byte ``success 707 ...`` transcript.  See Note [Pap.ofN for sat
  capture] in ``FinishedMethod.hs``.

Positive (+)
  ``satCaptureOps`` emits ``Pap.ofN``; the finished-module replay
  admits it (``FinishedModuleReplayCheck``, ``SharedEmptyPapCheck``
  green with 0 failures) and the empty capture keeps
  ``Pap.ofFunction``.

Negative (-)
  Replay and the native validator refuse a raw ``new Pap`` /
  ``Pap.<init>`` capture (abstract sealed) and an ``ofN`` intrusion in
  a shared-empty chain; the pinned refusal rows must stay present.
"""

from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build"
JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME", "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"))
JAVA = JAVA_HOME / "bin" / "java"
JAVAP = JAVA_HOME / "bin" / "javap"
CP = os.pathsep.join(
    str(BUILD / "jvm" / part) for part in ("rts", "compiler", "compiler-test"))
CATCH_JAR = (BUILD / "tmp" / "native-classfile-writer-jvm" / "emit"
             / "CatchStmPure.jar")
OFN = ("(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)"
       "Lghcjvm/rts/Pap;")
PLAN = ROOT / "native-hs" / "plan"
REPLAY = (ROOT / "jvm/compiler/src/ghcjvm/compiler/finished"
          / "FinishedModuleReplay.java")


def run_java(*args, timeout=600):
    return subprocess.run(
        [str(JAVA), "-Xverify:all", *args], cwd=str(ROOT),
        capture_output=True, text=True, timeout=timeout)


def run_check(main_class):
    return run_java("-cp", CP, main_class)


def jar_disassembly(jar):
    """javap -c -p over only the module classes (hs/main/*) of ``jar``."""
    with tempfile.TemporaryDirectory() as tmp, zipfile.ZipFile(jar) as zf:
        names = [n for n in zf.namelist()
                 if n.startswith("hs/main/") and n.endswith(".class")]
        zf.extractall(tmp, members=names)
        out = subprocess.run(
            [str(JAVAP), "-c", "-p", *[str(Path(tmp) / n) for n in names]],
            capture_output=True, text=True, timeout=300, check=True)
    return out.stdout


@unittest.skipUnless(CATCH_JAR.is_file() and JAVAP.is_file(),
                     "run the native-classfile-writer-check emit step first")
class CatchStmPureJarRegression(unittest.TestCase):
    def test_regression_runs_without_instantiation_error(self):
        proc = subprocess.run(
            [str(JAVA), "-jar", str(CATCH_JAR)], cwd=str(ROOT),
            capture_output=True, text=True, timeout=300, stdin=subprocess.DEVNULL)
        self.assertNotIn("InstantiationError", proc.stderr)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertEqual(len(proc.stdout.encode()), 70, proc.stdout)
        self.assertTrue(proc.stdout.startswith("success 707"), proc.stdout)

    def test_positive_sat_capture_uses_ofn(self):
        dis = jar_disassembly(CATCH_JAR)
        self.assertGreaterEqual(dis.count("rts/Pap.ofN:" + OFN), 1)

    def test_negative_no_raw_pap_construction(self):
        dis = jar_disassembly(CATCH_JAR)
        self.assertIsNone(re.search(r"\bnew\s+#\d+\s+//\s+class ghcjvm/rts/Pap\b", dis))
        self.assertNotIn("ghcjvm/rts/Pap.\"<init>\"", dis)


@unittest.skipUnless(
    all((BUILD / "jvm" / p).is_dir() for p in ("rts", "compiler", "compiler-test")),
    "run rts-build-fast compiler-build-fast compiler-test-build-fast first")
class ReplayAdmitsOfNRefusesRawPap(unittest.TestCase):
    def test_positive_replay_checks_green(self):
        proc = run_check("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        text = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, text)
        self.assertRegex(text, r"checks=\d+\s+failures=0")
        self.assertIn(
            "PASS saved REF nested force stages tv-word-void through the worker Pap",
            text)
        proc = run_check("ghcjvm.compiler.finished.SharedEmptyPapCheck")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)

    def test_negative_raw_pap_and_ofn_intrusion_refuse(self):
        text = run_check("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        out = text.stdout + text.stderr
        self.assertIn("PASS nested force capture refuses raw new Pap + <init>", out)
        shared = run_check("ghcjvm.compiler.finished.SharedEmptyPapCheck")
        self.assertEqual(shared.returncode, 0, shared.stdout + shared.stderr)
        src = (ROOT / "jvm/compiler/test/ghcjvm/compiler/finished"
               / "SharedEmptyPapCheck.java").read_text()
        self.assertIn("ofN cloning intrusion refuses", src)


class SourcePins(unittest.TestCase):
    def test_positive_emitter_calls_ofn_not_init(self):
        sat = (PLAN / "ModuleSchedSat.hs").read_text()
        self.assertIn('FInvokeStatic "ghcjvm.rts.Pap" "ofN"', sat)
        self.assertIn(OFN, sat)
        self.assertNotIn('FNew "ghcjvm.rts.Pap"', sat)
        self.assertNotIn('FInvokeSpecial "ghcjvm.rts.Pap"', sat)
        self.assertIn('nestedPapOfNTriple',
                      (PLAN / "ModuleStmNestedPrivate.hs").read_text())

    def test_negative_validators_refuse_raw_pap_and_carry_note(self):
        fm = (PLAN / "FinishedMethod.hs").read_text()
        self.assertIn("refuseAbstractPap", fm)
        self.assertIn("Note [Pap.ofN for sat capture]", fm)
        self.assertIn("papOfNTriple", fm)
        replay = REPLAY.read_text()
        self.assertIn("PAP_OF_N", replay)
        self.assertIn("Note [Pap.ofN for sat capture]", replay)
        self.assertIn("abstract sealed", replay)
        self.assertNotIn('"<init>",\n                "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J', replay)


if __name__ == "__main__":
    unittest.main()
