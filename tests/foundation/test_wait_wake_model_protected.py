#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0023 wait/wake reference model — INV-TEST-001 mechanised (H1-12).

Two complementary guards:

1. Digest pins — editing ``oracle/0010/model/`` without updating this table
   fails ``foundation-tests`` even after a silent ``make hashes`` re-pin of
   MANIFEST (same rationale as ``test_corpus_observed_frozen.py``).

2. Mixed-commit / mixed-slice guard — a tip commit, or the ``master...HEAD``
   range when not on master, must not touch both ``oracle/0010/model/`` and
   ``jvm/rts/``. The implementation slice that the model evaluates cannot
   rewrite the oracle in the same change set (INV-TEST-001).
"""
from __future__ import annotations

import hashlib
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MODEL_PREFIX = "oracle/0010/model/"
RTS_PREFIX = "jvm/rts/"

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


if __name__ == "__main__":
    unittest.main()
