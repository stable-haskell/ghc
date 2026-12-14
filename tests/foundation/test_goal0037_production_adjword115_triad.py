#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (adjword115): narrowed safe "dynamic" adjustor triad.

Regression: safebridge111 accepted any integer/pointer lane, a "WW"
descriptor for ``int->int``, ``void``/``addr`` results, and narrower
unsigned reps; the narrowed leg refuses every shape except a live
registered adjustor with descriptor ``'L'`` per signed 64-bit ``Int``
spelled ``int,int,...->int`` (any arity). Signedness (adjword115):
production ``I64#`` carries lane rep ``REP_INT`` (``Linker.repCode``:
int64->REP_INT, word64->REP_WORD), but ingress+settlement demanded
``REP_WORD`` and the Adj256Check fixture faked ``REP_WORD`` — real
``ffi019`` Int64 callbacks faulted at settlement. Now pinned to
``REP_INT`` with no widening; legacy erased int lane unchanged.
Positive (+): ``requestAdjustor`` parks the caller, schedules the
callback READY on the caller's Scheduler (never inline), settles its
``W1`` result (42->84, -21->-42 errno kept, 2-arg, 0-arg constant);
production-descriptor ``int64->int64`` incl. Long.MIN/MAX and
``word64->word64`` all-ones round-trip (Adj256Check); exact
True/False still settle 1/0 on the erased int lane (nullary, so the
wide-rep pin does not reach Bool).
Negative (-): "WW"/pointer/float/unsigned/void reps, bad args,
freed/unknown FunPtrs, malformed signatures, scheduler-less fibers
FAULT before park; wrong-signedness wide results (I64# REP_WORD,
W64# REP_INT, forged semantics) fault at settlement (Adj256Check).
Local export (localexport260, ffi016): ``requestLocalExport`` runs a
checked ``Ptr a -> Ptr b -> IO ()`` binder, settling only on real
unit. Only the exact ``Pap.ofFunction`` carrier (arity 2, no supplied
args) launches: the unit constructor itself as binder, thunk/ApStack
carriers, wrong-arity/partial Paps refuse pre-park. Null/wrong-launch
/pure/inert/managed/closed/out-of-span/scheduler-less calls and
non-unit or forged-arity-unit results refuse fail-closed, no leak.
Exact unit/Bool/I64#/W64# discriminants pin field count, lane rep,
and semantic rep (Adj256Check).
Behavioural: AdjWord115Check, LocalExport260Check, Adj256Check from an empty directory.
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
CHECK3 = ROOT / "jvm/rts/test/ghcjvm/rts/Adj256Check.java"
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
        policy = ('(version 1)(allow default)(deny network*)(deny file-write*)'
                  f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
                  '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", policy, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=TIMEOUT)


class AdjWord115Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.java, cls.javac = find_tool("java"), find_tool("javac")
        assert cls.java and cls.javac, "java/javac (Temurin 25) not found"
        cls.tmp = tempfile.TemporaryDirectory(prefix="adjword115-")
        cls.addClassCleanup(cls.tmp.cleanup)
        cls.work = Path(cls.tmp.name)
        cls.classes = cls.work / "classes"
        cls.classes.mkdir()
        cls.empty_cwd = cls.work / "empty-cwd"
        cls.empty_cwd.mkdir()
        assert not (cls.empty_cwd / "jvm").exists()
        specs = [(CHECK, "AdjWord115Check", "proc", "out"),
                 (CHECK2, "LocalExport260Check", "proc2", "out2"),
                 (CHECK3, "Adj256Check", "proc3", "out3")]
        for src, main, pk, ok in specs:
            p = run([cls.javac, "-d", str(cls.classes), "-sourcepath", str(SRC), str(src)], cls.work)
            assert p.returncode == 0, (p.stdout + p.stderr)[-3000:]
            q = run([cls.java, "--enable-native-access=ALL-UNNAMED", "-XX:-UsePerfData",
                     "-XX:ActiveProcessorCount=2", "-Xmx512m", "-Xverify:all", "-cp",
                     str(cls.classes), f"ghcjvm.rts.{main}"], cls.empty_cwd)
            setattr(cls, pk, q)
            setattr(cls, ok, q.stdout + q.stderr)

    def test_regression_ww_descriptor_refused_ll_runs(self) -> None:
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        self.assertIn("\nok regression.positive-ll-scheduler-apply", "\n" + self.out)
        self.assertIn("ok negative.ww-descriptor-refused", self.out)
        self.assertNotIn("FAIL ", self.out)
        self.assertEqual(self.proc2.returncode, 0, self.out2[-3000:])
        for label in ("ok regression.positive-local-export-unit",
                      "ok regression.adjustor-void-preserved",
                      "ok regression.fake-unit-binder-refused"):
            self.assertIn(label, self.out2)
        self.assertNotIn("FAIL ", self.out2)
        # Signedness regression: production REP_INT I64# settles (adj256).
        self.assertEqual(self.proc3.returncode, 0, self.out3[-3000:])
        self.assertIn("ok regression.int-lane-preserved", self.out3)
        self.assertNotIn("FAIL ", self.out3)

    def test_positive_arities_and_negative_errno(self) -> None:
        for label in ("ok positive.negative-result-preserves-errno",
                      "ok positive.two-arg-wide-int",
                      "ok positive.zero-arg"):
            self.assertIn(label, self.out)
        self.assertIn("adjword115 passed=10 failed=0", self.out)
        self.assertIn("ok positive.static-pointers", self.out2)
        self.assertIn("localexport260 passed=10 failed=0", self.out2)
        for label in ("ok positive.int64-add-one", "ok positive.int64-negative-errno",
                      "ok positive.word64-add-two", "ok positive.word64-maxbound-bits-errno",
                      "ok positive.bool-true-false"):
            self.assertIn(label, self.out3)
        self.assertIn("adj256 passed=11 failed=0", self.out3)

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
        # Wrong-signedness wide results refuse at settlement, no widening.
        self.assertIn("ok negative.malformed-result-refused", self.out3)
        self.assertIn("ok negative.forged-descriptor-refused", self.out3)


if __name__ == "__main__":
    unittest.main()
