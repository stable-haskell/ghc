#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Every tracked file under patches/ghc/corpus/observed/ is frozen by digest.

Periodic review 928, H4. **This module's original premise was FALSE and is
corrected here rather than quietly dropped.** It said "Nothing pinned their
bytes. Three mutations survived the whole gate." MANIFEST.json already carried
all 106 files with a FULL sha256 and byte count, `validate_handoff.py`
compares both, and `make validate` is the FIRST prerequisite of `make check`.
Re-measured in the main checkout:

    baseline            validate rc=0
    corpus mutation     validate rc=2   manifest size + hash mismatch
    restored            validate rc=0

The "whole gate" in that claim was two columns, `foundation=` and
`corpus-phase=` — 2 of 17 checks. `make validate` was never run.

**The real justification, measured, and it is a good one.** `make hashes`
regenerates MANIFEST wholesale, so a fixture edit plus one routine command
re-pins it in silence:

    corpus edit + `make hashes`   validate    rc=0   <- silently re-pinned
    same state                    foundation  rc=2   <- THIS test still fails

So the two are not redundant, they are complementary in opposite directions.
MANIFEST is stronger for DETECTION: full hashes, whole tree, no test needed.
This table is stronger against SILENT RE-PINNING, because a hash literal here
shows up as a conscious diff line in review, and a regenerated manifest does
not. That is why 253 lines of apparent duplication earn their place.

What the original three mutations do establish is the ORIGINAL finding, which
survives: `corpus_pre_c5` rewrites C5Unar-stg-initial.txt's banner from
``Initial STG:`` to ``GHC-JVM-ADAPTER-STG:``, making the two dump phases
indistinguishable and AC1's two-phase claim unfalsifiable from committed
artifacts. `corpus-phase-check` is what catches that specifically; the digest
pins catch any edit at all.

The set is DERIVED from git ls-files, not an allowlist. A new corpus file is
frozen the day it lands, or the gate goes red. A lease prefix is not a
substitute: PROTECTED_PREFIXES is a write-access list, and no gate target
reads it to compare bytes.
"""
from __future__ import annotations

import hashlib
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CORPUS_PREFIX = "patches/ghc/corpus/observed/"

CORPUS_FILES: dict[str, str] = {
    "patches/ghc/corpus/observed/C1Prim-stg-initial.txt": "391f75904767ed7f",
    "patches/ghc/corpus/observed/C1Prim-stg.txt": "90b6edbd725202bc",
    "patches/ghc/corpus/observed/C1Prim.counts": "b47d9cca5caf5026",
    "patches/ghc/corpus/observed/C1Prim.counts.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C1Prim.stg.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C2Data-stg-initial.txt": "8e3fb34a536897f5",
    "patches/ghc/corpus/observed/C2Data-stg.txt": "c37af52785f874c0",
    "patches/ghc/corpus/observed/C2Data.counts": "2d3c2a55f29e8f57",
    "patches/ghc/corpus/observed/C2Data.counts.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C2Data.stg.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C3Clos-bogus.counts": "ec3144eeea9bcc36",
    "patches/ghc/corpus/observed/C3Clos-bogus.counts.exit": "53c234e5e8472b6a",
    "patches/ghc/corpus/observed/C3Clos-final.txt": "43f42dc756180989",
    "patches/ghc/corpus/observed/C3Clos-stg-initial.txt": "7c732e13293fbc44",
    "patches/ghc/corpus/observed/C3Clos-stg.txt": "ee23fdcf0c407329",
    "patches/ghc/corpus/observed/C3Clos.counts": "e01087286df493f4",
    "patches/ghc/corpus/observed/C3Clos.counts.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C3Clos.final.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C3Clos.stg.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C4Rec-stg-initial.txt": "e98dc8ab22a38bae",
    "patches/ghc/corpus/observed/C4Rec-stg.txt": "a762728e266f1b3f",
    "patches/ghc/corpus/observed/C4Rec.counts": "05c11627ebfef0fc",
    "patches/ghc/corpus/observed/C4Rec.counts.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C4Rec.stg.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C5Unar-post.txt": "926efefe67ef3426",
    "patches/ghc/corpus/observed/C5Unar-stg-initial.txt": "b8400f9cb9e9dcf9",
    "patches/ghc/corpus/observed/C5Unar-stg.txt": "5a705c67a8170a12",
    "patches/ghc/corpus/observed/C5Unar.compare": "2eda95e07a0c1d29",
    "patches/ghc/corpus/observed/C5Unar.compare.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C5Unar.counts": "3aa03724b25eebc4",
    "patches/ghc/corpus/observed/C5Unar.counts.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C5Unar.post.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C5Unar.stg.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C6Xmod-stg-initial.txt": "24d27f91f0ad3be6",
    "patches/ghc/corpus/observed/C6Xmod-stg.txt": "0094bc628e65cf45",
    "patches/ghc/corpus/observed/C6Xmod.counts": "0144aba5e0efda92",
    "patches/ghc/corpus/observed/C6Xmod.counts.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C6Xmod.stg.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C7Reject-stg-initial.txt": "b0fa68c2b6d3675b",
    "patches/ghc/corpus/observed/C7Reject-stg.txt": "599f70dbd1a92f47",
    "patches/ghc/corpus/observed/C7Reject.counts": "c0053d1fb7dfc705",
    "patches/ghc/corpus/observed/C7Reject.counts.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/C7Reject.stg.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/accept-C1Prim.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/accept-C2Data.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/accept-C3Clos.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/accept-C4Rec.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/accept-C5Unar.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/accept-C6Xmod.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/boundary.check": "29f5f83dbaba80df",
    "patches/ghc/corpus/observed/boundary.check.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/boundary.empty": "fc634c9c02e8fd1a",
    "patches/ghc/corpus/observed/boundary.empty.exit": "53c234e5e8472b6a",
    "patches/ghc/corpus/observed/boundary.paths": "ee5f47b39166735c",
    "patches/ghc/corpus/observed/boundary.paths.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/bundle-run1-dumps.txt": "158a81d1ce11000e",
    "patches/ghc/corpus/observed/bundle-run1.build": "0511def4bbda1103",
    "patches/ghc/corpus/observed/bundle-run1.hash": "e2cc816a47052711",
    "patches/ghc/corpus/observed/bundle-run1.path": "3a640e09a114077f",
    "patches/ghc/corpus/observed/bundle-run1.txt": "a5f21b43457a4c88",
    "patches/ghc/corpus/observed/bundle-run2-dumps.txt": "158a81d1ce11000e",
    "patches/ghc/corpus/observed/bundle-run2.build": "0511def4bbda1103",
    "patches/ghc/corpus/observed/bundle-run2.hash": "e2cc816a47052711",
    "patches/ghc/corpus/observed/bundle-run2.path": "3a640e09a114077f",
    "patches/ghc/corpus/observed/bundle-run2.txt": "a5f21b43457a4c88",
    "patches/ghc/corpus/observed/bundle-run3-dumps.txt": "1cf4a98883c8bea2",
    "patches/ghc/corpus/observed/bundle-run3.build": "0511def4bbda1103",
    "patches/ghc/corpus/observed/bundle-run3.hash": "e2cc816a47052711",
    "patches/ghc/corpus/observed/bundle-run3.path": "c7cfc1d5c1d39110",
    "patches/ghc/corpus/observed/bundle-run3.txt": "a5f21b43457a4c88",
    "patches/ghc/corpus/observed/bundle-runs.txt": "5416b1bf8fdbaa3d",
    "patches/ghc/corpus/observed/bundle.build": "9e8bd0b393c8840f",
    "patches/ghc/corpus/observed/bundle.build.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/bundle.disabled": "88b5f0c52a632070",
    "patches/ghc/corpus/observed/bundle.disabled.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/bundle.empty": "7c644a77765f17fb",
    "patches/ghc/corpus/observed/bundle.empty.exit": "53c234e5e8472b6a",
    "patches/ghc/corpus/observed/bundle.txt": "9917dd52302baa8f",
    "patches/ghc/corpus/observed/cmm-check.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/cmm-check.txt": "3e60e743bac31266",
    "patches/ghc/corpus/observed/cmm-empty.exit": "53c234e5e8472b6a",
    "patches/ghc/corpus/observed/cmm-empty.txt": "cc78a81470417010",
    "patches/ghc/corpus/observed/disabled-compare.txt": "b15ef904ecc033a1",
    "patches/ghc/corpus/observed/ident-run1.txt": "200f8d0fdf0b7878",
    "patches/ghc/corpus/observed/ident-run2.txt": "200f8d0fdf0b7878",
    "patches/ghc/corpus/observed/ident-run3.txt": "200f8d0fdf0b7878",
    "patches/ghc/corpus/observed/ident-runs.txt": "fbafe45be19cf557",
    "patches/ghc/corpus/observed/identity.collide": "968ed627a4a7629f",
    "patches/ghc/corpus/observed/identity.collide.exit": "53c234e5e8472b6a",
    "patches/ghc/corpus/observed/identity.complete": "9e3639ed1424dc30",
    "patches/ghc/corpus/observed/identity.complete.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/identity.dangle": "288291ea13e7fc3b",
    "patches/ghc/corpus/observed/identity.dangle.exit": "53c234e5e8472b6a",
    "patches/ghc/corpus/observed/identity.empty": "7c644a77765f17fb",
    "patches/ghc/corpus/observed/identity.empty.exit": "53c234e5e8472b6a",
    "patches/ghc/corpus/observed/identity.extract": "196eb74114bf6e9c",
    "patches/ghc/corpus/observed/identity.extract.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/identity.txt": "200f8d0fdf0b7878",
    "patches/ghc/corpus/observed/refuse-c7.exit": "53c234e5e8472b6a",
    "patches/ghc/corpus/observed/refuse-corpus.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/refuse-empty.exit": "53c234e5e8472b6a",
    "patches/ghc/corpus/observed/refuse-empty.txt": "7c644a77765f17fb",
    "patches/ghc/corpus/observed/refuse-unknown.exit": "53c234e5e8472b6a",
    "patches/ghc/corpus/observed/refuse-unknown.txt": "9915e2d5d37b80c0",
    "patches/ghc/corpus/observed/selftest-count.exit": "9a271f2a916b0b6e",
    "patches/ghc/corpus/observed/selftest-count.txt": "1bf8d96faf83ea74",
}


def _derived_corpus_paths() -> frozenset[str]:
    """Every tracked file under the observed corpus, from git ls-files.

    Tracked, not globbed: an untracked scratch dump must not turn the gate
    red, and a fixture that is not committed is not a fixture yet.
    """
    out = subprocess.run(
        ["git", "ls-files", "-z", "--", CORPUS_PREFIX],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        check=True,
    ).stdout
    paths = [q for q in out.split("\0") if q]
    return frozenset(paths)


def _digest(rel: str) -> str:
    raw = (ROOT / rel).read_bytes()
    return hashlib.sha256(raw).hexdigest()[:16]


class CorpusObservedFrozenTests(unittest.TestCase):
    def test_every_observed_corpus_file_is_frozen(self) -> None:
        self.assertGreater(
            len(CORPUS_FILES), 50,
            "CORPUS_FILES is empty; the freeze loop would pass over nothing")
        stale = []
        for rel, want in sorted(CORPUS_FILES.items()):
            p = ROOT / rel
            self.assertTrue(p.is_file(), f"{rel} is gone; retire or repoint this pin")
            self.assertGreater(
                p.stat().st_size, 0,
                f"{rel} is empty; a digest over nothing freezes nothing")
            got = _digest(rel)
            if got != want:
                stale.append(f"{rel}: frozen {want}, now {got}")
        self.assertEqual(
            stale, [],
            "a corpus fixture changed:\n" + "\n".join(stale) +
            "\n\nIf intended, update CORPUS_FILES here and say in the commit "
            "which dump phase moved and why.")

    def test_the_frozen_set_IS_the_derived_set(self) -> None:
        """Without this, CORPUS_FILES is an allowlist again."""
        derived = _derived_corpus_paths()
        pinned = frozenset(CORPUS_FILES)
        self.assertEqual(
            derived - pinned, frozenset(),
            "a tracked corpus fixture is not frozen; add it to CORPUS_FILES "
            "with its digest, or it can be rewritten with the gate green")
        self.assertEqual(
            pinned - derived, frozenset(),
            "CORPUS_FILES pins a path that is no longer a tracked corpus "
            "fixture; a stale pin guards nothing")
        self.assertGreater(
            len(derived), 50,
            "the derivation collapsed; a freeze over an accidentally-empty "
            "set passes without protecting anything")

    def test_both_dump_phases_are_in_the_derived_set(self) -> None:
        """The round-16 hole was the PRE phase. A derivation that only
        kept *-stg.txt would pin the post side and leave the initial
        dumps unfrozen — the measured defect."""
        derived = _derived_corpus_paths()
        initial = sorted(p for p in derived if p.endswith("-stg-initial.txt"))
        post = sorted(
            p for p in derived
            if p.endswith("-stg.txt") and not p.endswith("-stg-initial.txt")
        )
        self.assertEqual(len(initial), 7, initial)
        self.assertEqual(len(post), 7, post)
        for name in ("C1Prim", "C2Data", "C3Clos", "C4Rec", "C5Unar",
                     "C6Xmod", "C7Reject"):
            self.assertIn(f"{CORPUS_PREFIX}{name}-stg-initial.txt", derived)
            self.assertIn(f"{CORPUS_PREFIX}{name}-stg.txt", derived)

    def test_rerun_criteria_gate_exercises_the_self_compare_control(self) -> None:
        """The pre-unarise consumer's control arm now runs in the gate.

        Round 16: grep -c rerun_criteria Makefile was 0. --gate-committed
        is the subset that does not need the overlay or sentinel/build.
        The self-compare of C5Unar-stg-initial.txt must appear and must
        record exit=2 want=2 (a control that cannot fail is not a control).
        """
        proc = subprocess.run(
            [sys.executable, str(ROOT / "patches/ghc/rerun_criteria.py"),
             "--gate-committed"],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
            check=False,
        )
        text = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, text)
        self.assertRegex(
            text,
            r"AC1\tok \texit=2\twant=2\tCONTROL comparing the initial dump "
            r"with ITSELF must fail",
            text[-800:],
        )
        self.assertRegex(
            text,
            r"AC1\tok \texit=0\twant=0\tcommitted dumps: adapter phase is "
            r"post-unarise",
            text[-800:],
        )


if __name__ == "__main__":
    unittest.main()

