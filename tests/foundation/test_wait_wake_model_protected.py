#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0023 wait/wake reference model — INV-TEST-001 mechanised (H1-12).

Three complementary guards:

1. Digest pins — editing ``oracle/0010/model/`` without updating this table
   fails ``foundation-tests`` even after a silent ``make hashes`` re-pin of
   MANIFEST (same rationale as ``test_corpus_observed_frozen.py``).

2. Mixed-commit / mixed-slice guard — a tip commit, or the ``master...HEAD``
   range when not on master, must not touch both ``oracle/0010/model/`` and
   ``jvm/rts/``. The implementation slice that the model evaluates cannot
   rewrite the oracle in the same change set (INV-TEST-001).

3. Behavioral MVar scenarios — executable GHC PrimOps schedules over
   ``WaitWakeRef`` (readers-then-taker, ``mvar_read`` LIFO, try* fail-without
   park, FULL⇒empty wait queues, take-from-FULL FIFO putter refill). Digest
   re-pin alone is not sufficient: a wrong ``mvar_put`` / ``mvar_read`` /
   ``mvar_take`` that keeps the digest table updated still goes RED here
   (W1.GOV-MR10-G1 / GV-3).
"""
from __future__ import annotations

import hashlib
import importlib.util
import subprocess
import sys
import unittest
from pathlib import Path
from typing import Any

ROOT = Path(__file__).resolve().parents[2]
MODEL_PREFIX = "oracle/0010/model/"
RTS_PREFIX = "jvm/rts/"
MODEL_PATH = ROOT / "oracle" / "0010" / "model" / "wait_wake_ref.py"

# Full sha256 of coordinator-owned model files. Re-pin only in a
# coordinator commit that does not also touch jvm/rts/.
MODEL_DIGESTS: dict[str, str] = {
    "oracle/0010/model/PROTECTED.md": (
        "a7c114f5d84af230d6a5e05ece872da7851dedcc747dc52ef1fe222f16f8b02e"
    ),
    "oracle/0010/model/wait_wake_ref.py": (
        "f9b6aa2db88849142ac673ec569f6ad88ffa282f06dbd6a549bb3c66acf1dad7"
    ),
}


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _git_names(*args: str) -> list[str]:
    proc = subprocess.run(
        ["git", *args],
        cwd=ROOT,
        check=False,
        capture_output=True,
        text=True,
    )
    if proc.returncode != 0:
        return []
    return [line for line in proc.stdout.splitlines() if line]


def _git_names_z(*args: str) -> list[str]:
    proc = subprocess.run(
        ["git", *args],
        cwd=ROOT,
        check=False,
        capture_output=True,
    )
    if proc.returncode != 0:
        return []
    return [p for p in proc.stdout.decode().split("\0") if p]


def _paths_touch(paths: list[str], prefix: str) -> bool:
    return any(p == prefix.rstrip("/") or p.startswith(prefix) for p in paths)


def _load_wait_wake() -> Any:
    """Load the protected model by path (no package install required)."""
    spec = importlib.util.spec_from_file_location("wait_wake_ref", MODEL_PATH)
    if spec is None or spec.loader is None:
        raise RuntimeError(f"cannot load {MODEL_PATH}")
    mod = importlib.util.module_from_spec(spec)
    # Ensure a stable module name for dataclasses / Enum introspection.
    sys.modules[spec.name] = mod
    spec.loader.exec_module(mod)
    return mod


class WaitWakeModelProtectedTests(unittest.TestCase):
    def test_model_files_match_pinned_digests(self) -> None:
        missing: list[str] = []
        mismatched: list[str] = []
        for rel, pinned in MODEL_DIGESTS.items():
            path = ROOT / rel
            if not path.is_file():
                missing.append(rel)
                continue
            live = _sha256(path)
            if live != pinned:
                mismatched.append(f"{rel}: pinned {pinned[:16]}… live {live[:16]}…")
        self.assertEqual(missing, [], f"model files missing: {missing}")
        self.assertEqual(
            mismatched,
            [],
            "oracle/0010/model/ digest drift — coordinator must re-pin in a "
            "commit that does not also touch jvm/rts/:\n"
            + "\n".join(mismatched),
        )

    def test_tracked_model_tree_is_exactly_the_digest_table(self) -> None:
        tracked_list = _git_names_z("ls-files", "-z", MODEL_PREFIX)
        # Untracked-but-present files during the landing commit: also accept
        # the on-disk set matching the table when git ls-files is empty/partial.
        if not tracked_list:
            tracked_list = sorted(
                str(p.relative_to(ROOT))
                for p in (ROOT / MODEL_PREFIX).rglob("*")
                if p.is_file()
            )
        self.assertEqual(
            sorted(tracked_list),
            sorted(MODEL_DIGESTS),
            "new model file must be digest-pinned in the same coordinator commit",
        )

    def test_tip_commit_does_not_mix_model_and_rts(self) -> None:
        paths = _git_names(
            "diff-tree", "--no-commit-id", "--name-only", "-r", "HEAD"
        )
        if _paths_touch(paths, MODEL_PREFIX) and _paths_touch(paths, RTS_PREFIX):
            self.fail(
                "HEAD touches both oracle/0010/model/ and jvm/rts/ — "
                "INV-TEST-001: the implementation slice must not edit its oracle"
            )

    def test_branch_range_vs_master_does_not_mix_model_and_rts(self) -> None:
        mb = _git_names("merge-base", "HEAD", "master")
        if not mb:
            self.skipTest("master ref unavailable")
        base = mb[0]
        head = _git_names("rev-parse", "HEAD")
        if not head or head[0] == base:
            return  # on master tip (or equivalent): range empty
        paths = _git_names("diff", "--name-only", f"{base}...HEAD")
        if _paths_touch(paths, MODEL_PREFIX) and _paths_touch(paths, RTS_PREFIX):
            self.fail(
                "branch range master...HEAD touches both oracle/0010/model/ "
                "and jvm/rts/ — INV-TEST-001 mechanised (H1-12)"
            )


class WaitWakeMVarSemanticsTests(unittest.TestCase):
    """Executable GHC MVar schedules — go RED if MR-10 semantics regress."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.ww = _load_wait_wake()
        cls.WaitWakeRef = cls.ww.WaitWakeRef
        cls.FiberState = cls.ww.FiberState

    def _fresh(self, n_fibers: int) -> Any:
        model = self.WaitWakeRef(n_caps=1)
        for fid in range(n_fibers):
            model.add_fiber(fid, 0)
        model.add_mvar("mv")
        return model

    def _post_owner_fibers(self, model: Any) -> list[int]:
        return [
            e.fiber
            for e in model.trace
            if e.label == "postToOwner" and e.fiber is not None
        ]

    def test_mvar_put_wakes_readers_then_taker_leaves_empty(self) -> None:
        """Put-into-empty: all readers, then ≤1 taker; cell EMPTY after hand-off."""
        m = self._fresh(4)
        putter, r1, r2, taker = 0, 1, 2, 3
        m.mvar_read(r1, "mv")
        m.mvar_read(r2, "mv")  # head-insert → read_q = [r2, r1]
        m.mvar_take(taker, "mv")
        self.assertEqual(m.mvars["mv"].read_q, [r2, r1])
        self.assertEqual(m.mvars["mv"].take_q, [taker])

        m.mvar_put(putter, "mv", "V")
        # Readers wake before the taker hand-off post (claimed GHC order).
        posts = self._post_owner_fibers(m)
        self.assertEqual(posts[:2], [r2, r1], f"reader wake order: {posts}")
        self.assertIn(taker, posts)
        self.assertLess(posts.index(r2), posts.index(taker))
        self.assertLess(posts.index(r1), posts.index(taker))
        self.assertIsNone(m.mvars["mv"].cell, "taker hand-off must leave EMPTY")
        self.assertEqual(m.mvars["mv"].read_q, [])
        self.assertEqual(m.mvars["mv"].take_q, [])

        m.drain_all()
        for fid in (r1, r2, taker):
            self.assertEqual(m.fibers[fid].state, self.FiberState.READY)
            self.assertEqual(m.fibers[fid].reg, "V")
        m.check_all()

    def test_mvar_read_lifo_head_insert(self) -> None:
        """Second reader is head of read_q and first woken on put (no taker)."""
        m = self._fresh(3)
        putter, first, second = 0, 1, 2
        m.mvar_read(first, "mv")
        m.mvar_read(second, "mv")
        self.assertEqual(
            m.mvars["mv"].read_q,
            [second, first],
            "mvar_read must head-insert (LIFO among readers)",
        )

        m.mvar_put(putter, "mv", "payload")
        posts = self._post_owner_fibers(m)
        self.assertEqual(posts, [second, first], f"LIFO wake order: {posts}")
        self.assertEqual(m.mvars["mv"].cell, "payload", "readers-only put leaves FULL")
        self.assertEqual(m.mvars["mv"].read_q, [])
        self.assertEqual(m.mvars["mv"].take_q, [])

        m.drain_all()
        self.assertEqual(m.fibers[second].reg, "payload")
        self.assertEqual(m.fibers[first].reg, "payload")
        m.check_all()

    def test_mvar_try_ops_fail_without_park(self) -> None:
        """try* on empty/full returns False and never parks the caller."""
        m = self._fresh(1)
        fid = 0
        self.assertFalse(m.mvar_try_take(fid, "mv"))
        self.assertFalse(m.mvar_try_read(fid, "mv"))
        self.assertEqual(m.fibers[fid].state, self.FiberState.RUNNING)
        self.assertEqual(
            [e.label for e in m.trace if e.label == "park"],
            [],
            "try* fail must not park",
        )

        m.mvar_put(fid, "mv", "full")
        park_before = sum(1 for e in m.trace if e.label == "park")
        self.assertFalse(m.mvar_try_put(fid, "mv", "again"))
        self.assertEqual(m.fibers[fid].state, self.FiberState.RUNNING)
        park_after = sum(1 for e in m.trace if e.label == "park")
        self.assertEqual(park_after, park_before, "tryPut on FULL must not park")
        self.assertEqual(m.mvars["mv"].cell, "full")
        m.check_all()

    def test_full_implies_empty_wait_queues_after_put_take_cycle(self) -> None:
        """Successful put (no waiters) then take: FULL had empty queues; end EMPTY."""
        m = self._fresh(2)
        putter, taker = 0, 1
        m.mvar_put(putter, "mv", "cycle")
        self.assertEqual(m.mvars["mv"].cell, "cycle")
        self.assertEqual(m.mvars["mv"].take_q, [])
        self.assertEqual(m.mvars["mv"].read_q, [])
        self.assertEqual(m.mvars["mv"].put_q, [])
        m.check_safety()  # FULL ⇒ empty take/read queues

        m.mvar_take(taker, "mv")
        self.assertIsNone(m.mvars["mv"].cell)
        self.assertEqual(m.mvars["mv"].take_q, [])
        self.assertEqual(m.mvars["mv"].read_q, [])
        self.assertEqual(m.fibers[taker].reg, "cycle")
        m.check_all()

    def test_take_from_full_refills_first_putter_fifo(self) -> None:
        """takeMVar on FULL with blocked putters: refill FIRST putter (FIFO); stay FULL."""
        m = self._fresh(4)
        filler, p1, p2, taker = 0, 1, 2, 3
        m.mvar_put(filler, "mv", "V1")
        self.assertEqual(m.mvars["mv"].cell, "V1")

        m.mvar_put(p1, "mv", "V2")  # parks; put_q tail FIFO
        m.mvar_put(p2, "mv", "V3")
        self.assertEqual(m.mvars["mv"].put_q, [(p1, "V2"), (p2, "V3")])
        self.assertEqual(m.fibers[p1].state, self.FiberState.BLOCKED)
        self.assertEqual(m.fibers[p2].state, self.FiberState.BLOCKED)

        m.mvar_take(taker, "mv")
        self.assertEqual(m.fibers[taker].reg, "V1")
        self.assertEqual(m.mvars["mv"].cell, "V2", "refill from first putter")
        self.assertEqual(m.mvars["mv"].put_q, [(p2, "V3")])
        self.assertEqual(m.mvars["mv"].take_q, [])
        self.assertEqual(m.mvars["mv"].read_q, [])

        m.drain_all()
        self.assertEqual(m.fibers[p1].state, self.FiberState.READY)

        m.mvar_take(taker, "mv")
        self.assertEqual(m.fibers[taker].reg, "V2")
        self.assertEqual(m.mvars["mv"].cell, "V3")
        self.assertEqual(m.mvars["mv"].put_q, [])
        m.drain_all()
        self.assertEqual(m.fibers[p2].state, self.FiberState.READY)
        m.check_all()


if __name__ == "__main__":
    unittest.main()
