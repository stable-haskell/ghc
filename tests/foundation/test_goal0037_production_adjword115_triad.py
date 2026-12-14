#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (adjword115): narrowed safe "dynamic" adjustor triad.

Regression: safebridge111 accepted any integer/pointer lane, a "WW"
descriptor for ``int->int``, ``void``/``addr`` results, and narrower
unsigned reps; the narrowed leg refuses every shape except a live
registered adjustor with descriptor ``'L'`` per signed 64-bit ``Int``
spelled ``int,int,...->int`` (any arity).

Positive (+): ``MallocOps.requestAdjustor`` parks the caller, schedules
the callback READY on the caller's real Scheduler (never inline, never
on a ``safeio-*`` worker), and settles its normal ``W1`` result:
1-arg ``LL`` doubling (42 -> 84), negative result (-21 -> -42) with
the caller's errno preserved, 2-arg wide adder, and 0-arg constant.

Negative (-): "WW" descriptor, pointer/float/unsigned/void reps,
non-Long or wrong-count arguments, freed/unknown FunPtrs, null or
malformed signatures, and a scheduler-less fiber all FAULT before
any park (no inline evaluation, no raw indirect native call).

Local export (localexport260, ffi016): ``requestLocalExport`` runs a
checked same-module ``Ptr a -> Ptr b -> IO ()`` binder as a scheduler
child with the exact Addr instances boxed as Ptr, settling only on
real unit; the shared park preserves the adjustor void lane. Only the
exact ``Pap.ofFunction`` carrier (formal arity 2, no supplied args)
launches: the unit constructor itself as binder, thunk/ApStack
carriers, wrong-arity and partially applied Paps all refuse pre-park
(the fake unit must never false-complete without running). Null /
wrong-launch (handle escalation) / pure / inert (a reboxed inert zero
keeps its sentinel and refuses as inert) / managed / closed /
out-of-span static / scheduler-less calls and non-unit or
forged-arity-unit results all refuse fail-closed with no root leak.
The adjustor exact unit/Bool/I64#/W64# discriminants likewise pin
field count, lane rep, and semantic rep (Adj256Check).

Behavioural: AdjWord115Check and LocalExport260Check run from an
empty directory.
"""
from __future__ import annotations
import glob
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/AdjWord115Check.java"
CHECK2 = ROOT / "jvm/rts/test/ghcjvm/rts/LocalExport260Check.java"
SRC = ROOT / "jvm/rts/src"
TIMEOUT = 600


def find_tool(name: str) -> str:
    cands: list[str] = []
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cands.append(os.path.join(java_home, "bin", name))
    cands += sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}"))
    cands.append(shutil.which(name) or "")
    return next((c for c in cands if c and Path(c).is_file()), "")


def run(cmd: list[str], cwd: Path) -> subprocess.CompletedProcess[str]:
    if sys.platform == "darwin" and Path(cmd[0]).name == "java":
        policy = ("(version 1)(allow default)(deny network*)(deny file-write*)"
                  f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
                  '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd),
                          timeout=TIMEOUT)


class AdjWord115Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java = find_tool("java")
        cls.javac = find_tool("javac")
        assert cls.java, "java (Temurin 25) not found"
        assert cls.javac, "javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="adjword115-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        cls.classes = cls.work / "classes"
        cls.classes.mkdir()
        proc = run([cls.javac, "-d", str(cls.classes), "-sourcepath", str(SRC),
                    str(CHECK)], cls.work)
        assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
        cls.empty_cwd = cls.work / "empty-cwd"
        cls.empty_cwd.mkdir()
        assert not (cls.empty_cwd / "jvm").exists()
        cls.proc = run([cls.java, "--enable-native-access=ALL-UNNAMED",
                        "-XX:-UsePerfData", "-XX:ActiveProcessorCount=2", "-Xmx512m",
                        "-Xverify:all", "-cp", str(cls.classes),
                        "ghcjvm.rts.AdjWord115Check"], cls.empty_cwd)
        cls.out = cls.proc.stdout + cls.proc.stderr
        proc2 = run([cls.javac, "-d", str(cls.classes), "-sourcepath", str(SRC),
                     str(CHECK2)], cls.work)
        assert proc2.returncode == 0, (proc2.stdout + proc2.stderr)[-3000:]
        cls.proc2 = run([cls.java, "--enable-native-access=ALL-UNNAMED",
                         "-XX:-UsePerfData", "-XX:ActiveProcessorCount=2", "-Xmx512m",
                         "-Xverify:all", "-cp", str(cls.classes),
                         "ghcjvm.rts.LocalExport260Check"], cls.empty_cwd)
        cls.out2 = cls.proc2.stdout + cls.proc2.stderr

    def test_regression_ww_descriptor_refused_ll_runs(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        self.assertIn("\nok regression.positive-ll-scheduler-apply",
                      "\n" + self.out)
        self.assertIn("ok negative.ww-descriptor-refused", self.out)
        self.assertNotIn("FAIL ", self.out)
        self.assertEqual(self.proc2.returncode, 0, self.out2[-3000:])
        for label in ("ok regression.positive-local-export-unit",
                      "ok regression.adjustor-void-preserved",
                      "ok regression.fake-unit-binder-refused"):
            self.assertIn(label, self.out2)
        self.assertNotIn("FAIL ", self.out2)

    def test_positive_arities_and_negative_errno(self) -> None:
        for label in ("ok positive.negative-result-preserves-errno",
                      "ok positive.two-arg-wide-int",
                      "ok positive.zero-arg"):
            self.assertIn(label, self.out)
        self.assertIn("adjword115 passed=10 failed=0", self.out)
        self.assertIn("ok positive.static-pointers", self.out2)
        self.assertIn("localexport260 passed=10 failed=0", self.out2)

    def test_negative_all_refusals_fail_closed(self) -> None:
        for label in ("ok negative.unsupported-reps-refused",
                      "ok negative.bad-arguments-refused",
                      "ok negative.freed-and-unknown-refused",
                      "ok negative.null-and-malformed-refused",
                      "ok negative.no-scheduler-fault"):
            self.assertIn(label, self.out)
        for label in ("ok negative.malformed-result-refused",
                      "ok negative.nonfunction-and-wrong-arity-refused",
                      "ok negative.null-and-wrong-launch-refused",
                      "ok negative.inert-and-reboxed-zero-refused",
                      "ok negative.closed-refused",
                      "ok negative.no-scheduler-fault"):
            self.assertIn(label, self.out2)


if __name__ == "__main__":
    unittest.main()
