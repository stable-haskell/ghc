#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w301-s08): STM retry-cancel + stack decode over STM frames.

Regression: (1) a watch-less empty-read-set STM retry park pins its
StmRetryGroup in blockedOn with no stmWatchTokens, so StmTxn.cancelWatches
early-returned in clearWatchesOnWake and never cancelled the group or
cleared the park: async delivery (killThread/timeout throwTo, the
qsem001/qsemn001 sem_kill + semn_kill shapes) stranded the fiber BLOCKED
on an OPEN group no TVar commit can claim. (2) getApStackVal# over a
captured catchSTM# parent slot faulted as "unclassified
ghcjvm.rts.StmTxn" instead of naming the STM transaction carrier.
Positive (+): TVar-pinned retry park cancels through the same funnel;
StackDecodeWalk advances atomically/catchSTM/prompt/mask frames across
spilled segments with exact ref-slot identity (stack_stm_frames /
decodeMyStack / cont_missing_prompt_err shapes). Negative (-): header,
negative and out-of-bounds getApStackVal# offsets still fault; cancelling
an unblocked fiber is a no-op; a foreign payload still refuses
unclassified (fail closed).
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm/rts/test/ghcjvm/rts/StmContW301Check.java"


def _bin(n):
    h = os.environ.get("JAVA_HOME", "")
    c = Path(h) / "bin" / n if h else None
    return str(c) if c and c.is_file() else shutil.which(n)


class W301StmContTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _bin("java") or not (RTS_CLASSES / "ghcjvm/rts/Stm.class").is_file():
            raise unittest.SkipTest("no JDK/built rts here; run make rts-build-fast")
        cls._tmp = tempfile.TemporaryDirectory()
        fresh = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES],
                             extra_flags=("-nowarn",), timeout_s=600,
                             cache_root=Path(cls._tmp.name) / "cache")
        cp = os.pathsep.join([str(fresh), str(RTS_CLASSES)])
        p = subprocess.run(
            [_bin("java"), "-cp", cp, "ghcjvm.rts.StmContW301Check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        cls.out = p.stdout + p.stderr
        cls.rc = p.returncode

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def test_regression_group_cancel(self):
        self.assertEqual(self.rc, 0, self.out)
        for leg in ("reg-group-cancelled", "reg-group-unblocked", "reg-group-claim-loses"):
            self.assertIn(f"ok {leg}", self.out)

    def test_positive(self):
        self.assertIn("ALL-OK", self.out, self.out)
        for leg in ("pos-tvar-parked", "pos-tvar-cancelled", "pos-walk-frames",
                    "pos-walk-refslots"):
            self.assertIn(f"ok {leg}", self.out)

    def test_negative(self):
        self.assertNotIn("FAIL ", self.out, self.out)
        for leg in ("neg-header-fault", "neg-negative-fault", "neg-oob-fault",
                    "neg-cancel-idle-noop", "neg-foreign-unclassified"):
            self.assertIn(f"ok {leg}", self.out)

    def test_apstack_stmtxn_named(self):
        self.assertIn("ok reg-apstack-stmtxn-named", self.out)
        self.assertIn("STM transaction#", (ROOT / "jvm/rts/src/ghcjvm/rts/ApStackValOps.java").read_text(encoding="utf-8"))

    def test_no_banned_git_log_s(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
