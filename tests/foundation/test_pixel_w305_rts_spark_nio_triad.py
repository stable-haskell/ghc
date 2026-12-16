#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w305 slot08): spark steal order, NioWait credits.

Regression: SparkPool.turn stole the victim's NEWEST spark (pollLast)
while local turns are FIFO (pollFirst), delivering queued work out of
order; NioWait.cancel of a never-linked service-bound Registration
decremented liveWaiters below zero (permanently disabling poll's fast
path); NioWait.signal credit wrapped MAX_VALUE->negative (poll then
clamps the wake budget to zero, losing a readable wake);
SpeculativeEvalBootstrap.flushSyncBatch settled PENDING_SYNCS by the
deduped batch size instead of the polled count, leaking the counter
when one site was enqueued twice before a flush; SparkPool accepted a
null trace (mid-create NPE after queue+count) and null spark payloads.

* regression: the four defects above fail on the pre-fix tree
  (SparkNioW305Check reg-* legs) and pass after the fix.
* positive (+): FIFO local + oldest-first steal accounting, linked
  cancel counts once, signal credits despite a set interrupt flag,
  poll quiet without waiters, exact-token MessageBlockedIndefinitely
  identity, distinct-site sync flush.
* negative (-): null trace / zero+negative caps / null payload /
  bad-cap create refuse with no mutation; double unlinked cancel,
  signal after close, null-fiber waitReadable on a closed service,
  and null target/exception/token message components all refuse
  fail-closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "SparkNioW305Check.java"
LEGS = ("reg-steal-oldest-first", "pos-steal-second-oldest", "pos-steal-accounting",
    "pos-local-fifo", "pos-steal-fizzle-discarded", "neg-pool-null-trace",
    "neg-pool-zero-caps", "neg-pool-negative-caps", "neg-create-null-thunk",
    "neg-create-null-no-mutation", "neg-create-bad-cap", "reg-unlinked-cancel-returns",
    "reg-unlinked-cancel-no-underflow", "neg-unlinked-cancel-twice", "pos-linked-count",
    "pos-linked-cancel-counts", "reg-signal-credit-saturates",
    "pos-signal-despite-interrupt-flag", "pos-poll-quiet-without-waiters",
    "neg-signal-after-close-no-credit", "neg-waitreadable-null-on-closed",
    "reg-flush-dedup-pending-zero", "pos-flush-two-distinct", "pos-blocked-token-identity",
    "neg-blocked-null-target", "neg-blocked-null-exception", "neg-blackhole-null-token",
    "neg-blackhole-null-target", "neg-shutdown-null-target", "pos-shutdown-shape")


class W305SparkNioTriad(unittest.TestCase):
    def test_java_checks_all_legs(self):
        if not shutil.which("javac") or not RTS.is_dir():
            raise unittest.SkipTest("needs javac and built rts (make rts-build-fast)")
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        with tempfile.TemporaryDirectory(prefix="w305-", dir="/tmp") as td:
            classes = cached_javac([CHECK_SRC], classpath=[RTS], cache_root=Path(td) / "cache")
            env = {k: v for k, v in os.environ.items()
                   if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run(
                [shutil.which("java"), "-cp", f"{classes}:{RTS}", "ghcjvm.rts.SparkNioW305Check"],
                capture_output=True, text=True, timeout=120, env=env)
        self.assertEqual(out.returncode, 0, out.stdout[-1200:] + out.stderr[-400:])
        self.assertIn("spark-nio-w305 failures=0", out.stdout)
        for leg in LEGS:
            self.assertIn(f"ok {leg}", out.stdout)

    def test_source_guards(self):
        pool = (SRC / "SparkPool.java").read_text(encoding="utf-8")
        self.assertNotIn("pollLast", pool)
        self.assertEqual(pool.count("pollFirst"), 2)  # local pop + victim steal
        for s in ("refuseNullTrace", "refuseBadNcaps", "refuseNullThunk"):
            self.assertIn(s, pool)
        nio = (SRC / "NioWait.java").read_text(encoding="utf-8")
        self.assertIn("if (reg.linked)", nio)
        self.assertIn("pendingSignals.get() < Integer.MAX_VALUE", nio)
        boot = (SRC / "SpeculativeEvalBootstrap.java").read_text(encoding="utf-8")
        self.assertIn("PENDING_SYNCS.addAndGet(-polled)", boot)
        self.assertNotIn("addAndGet(-batch.size())", boot)

    def test_neighbors_source_present(self):
        for name in ("SparkPrimopCheck.java", "SparkAccountingCheck.java"):
            self.assertTrue((CHECK_SRC.parent / name).is_file(), name)


if __name__ == "__main__":
    unittest.main()
