#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w305 slot-04: STM TVar/MutVar/atomic storage primops.

Regression (fail before fix): AtomicallyResume/AtomicallyFrame reenter and
MutVar.modifyStrictEnter acquired/reserved after mutating (clobbered parent
txn / installed strict thunk on reserve failure); TVar.publishWriteLocked
with live watchers and a null deferred list published then NPE-stranded the
watcher. Fix: reserve before acquire/CAS (STRICT_FALLBACK untouched on short
reserve), fail closed before publishing without a drain list.
(+): CAS identity family, modify/modify2 shapes + contention, TVar commit
drain, NAND resume witness reseeding with sign, atomically push, storage gate.
(-): equal-but-distinct CAS refusal, stale/double cancel, null refusals,
NAND loss stores nothing. Java legs live in TvarMutVarW305Check.java."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
SRC_DIR = ROOT / "jvm/rts/src/ghcjvm/rts"
CHECK_SRC = ROOT / "jvm/rts/test/ghcjvm/rts/TvarMutVarW305Check.java"
RTS = ROOT / ".build/jvm/rts"
OWNED = ["TVar.java", "MutVar.java", "AtomicallyFrame.java", "AtomicallyResume.java",
         "AtomicallyRestartFrame.java", "AtomicStorage.java", "AtomicNandOps.java",
         "NandResume.java"]
MAIN = "ghcjvm.rts.TvarMutVarW305Check"
REG = ("reg-atomically-resume-reserve-keeps-parent", "reg-mutvar-strict-reserve-keeps-cell",
       "reg-tvar-null-deferred-refused-before-publish")
POS = ("pos-mutvar-cas-family", "pos-modify-shapes", "pos-modify-contention",
       "pos-tvar-commit-drains", "pos-nand-resume-sign", "pos-atomically-push",
       "pos-atomic-storage-gate")
NEG = ("neg-cas-distinct-equal", "neg-cancel-stale-token", "neg-null-refusals",
       "neg-nand-loss-no-store")
NEIGHBORS = ("ghcjvm.rts.AtomicNandCheck", "ghcjvm.rts.NandResumeCheck",
             "ghcjvm.rts.Slot5AtomicPrimopsCasSub2xCheck",
             "ghcjvm.rts.AtomicallyRestartBoundaryCheck",
             "ghcjvm.rts.TVarCountersJmmCheck", "ghcjvm.rts.StmCheck")


def _read(name: str) -> str:
    return (SRC_DIR / name).read_text(encoding="utf-8")


class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        self.assertTrue(CHECK_SRC.is_file())
        check = CHECK_SRC.read_text(encoding="utf-8")
        for leg_name in REG + POS + NEG:
            self.assertIn(leg_name, check, leg_name)
        # Fix markers: fail-closed drain refusal + reserve-before-mutation.
        self.assertIn("refusePublishWithoutDrainList", _read("TVar.java"))
        self.assertIn("priorRaised", _read("MutVar.java"))
        for name in ("AtomicallyResume.java", "AtomicallyFrame.java"):
            body = _read(name)
            self.assertLess(body.index("f.reserve(1, 3)"),
                            body.index("StmTxn.acquire(f, StmTxn.NO_TRACE)"), name)
        for name in OWNED:
            self.assertTrue((SRC_DIR / name).is_file(), name)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    @classmethod
    def setUpClass(cls) -> None:
        cls_file = RTS / "ghcjvm/rts/MutVar.class"
        stale = not cls_file.is_file() or any(
            (SRC_DIR / n).stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9
            for n in OWNED)
        if stale:
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.cp = cached_javac([CHECK_SRC], classpath=[RTS])

    def _run(self, main: str, cp: str) -> subprocess.CompletedProcess[str]:
        java = shutil.which("java")
        if not java:
            self.skipTest("no java on PATH")
        return subprocess.run([java, "-cp", cp, main], cwd=str(ROOT),
                              capture_output=True, text=True, timeout=300)

    def test_w305_check(self) -> None:
        p = self._run(MAIN, f"{self.cp}:{RTS}")
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for leg_name in REG + POS + NEG:
            self.assertIn("ok " + leg_name, p.stdout, "missing leg " + leg_name)
        self.assertNotIn("FAIL ", p.stdout)

    def test_neighbors(self) -> None:
        tst = ROOT / ".build/jvm/rts-test"
        for main in NEIGHBORS:
            with self.subTest(check=main):
                cls_path = tst / "ghcjvm/rts" / (main.rsplit(".", 1)[1] + ".class")
                if not cls_path.is_file():
                    self.skipTest(f"{main} not built in this tree")
                p = self._run(main, f"{tst}:{RTS}")
                self.assertEqual(p.returncode, 0,
                                 f"{main}\n{p.stderr[-2000:]}\n{p.stdout[-2000:]}")


if __name__ == "__main__":
    unittest.main()
