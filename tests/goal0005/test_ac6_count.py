# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §5: the AC6 row's source-commit count agrees with git history.

Round F, finding 2. `oracle/0005/AC-STATUS.md`'s AC6 row states how many source
commits post-date the determinism records, over freeze §5's source-path list and
between two named commits. That number was wrong in five consecutive review
rounds -- B2-5 said 11, C-4 12, D-5 13, E-1 14, F-2 15 -- and no instrument
covered it, so each was found by a reviewer reading the file against the tree.

This asserts the row is **self-consistent**: the number it states equals
`git rev-list --count <base>..<pin>` over the path list read out of the freeze
itself, and the pin is an ancestor of `HEAD`. The row's three stated controls
(12, 13 and 14 at their own pins) are checked the same way, so the counting
method is exercised against three known-good points in the same run; if the
method breaks, those fail before the headline does.

It deliberately does **not** compare the number against `HEAD`. Round C's
finding 1 established that a gate cannot observe the commit it gates -- at gate
time `HEAD` is still the parent -- so a test demanding "the row equals the count
at HEAD" would pass before a commit and turn red immediately after it, which is
that defect rebuilt on purpose. A pin-qualified row is checkable at any `HEAD`.

Controls: a number one off its range is reported, and a path list that stops
parsing is reported rather than silently matching nothing (the
`test_document_arithmetic` lesson: a regex that quietly stops matching leaves a
test that checks nothing).

Not covered, as freeze §2 requires stating: whether the row's *range* is the
right one to state -- that is a judgement about which records are stale, not an
arithmetic fact; whether the determinism records themselves are current (AC6's
rerun at the completion pin settles that); and any other number in the file.

Runs in `make goal0005-tests`, and so in `make check`. Needs a git work tree.
"""
from __future__ import annotations

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FREEZE = ROOT / "docs" / "testing" / "GOAL-0005-FREEZE.md"
STATUS = ROOT / "oracle" / "0005" / "AC-STATUS.md"

SOURCE_PARAGRAPH = re.compile(r"A \*\*source commit\*\* changes tracked files under (.+?)\.\n\n", re.S)
BACKTICKED = re.compile(r"`([^`]+)`")
HEADLINE = re.compile(r"\*\*(\d+)\*\* source commits post-date the records, measured over freeze §5's "
                      r"source-path list at `([0-9a-f]{7,40})\.\.([0-9a-f]{7,40})`")
CONTROLS = re.compile(r"reproducing (\d+) at `([0-9a-f]{7,40})`, (\d+) at `([0-9a-f]{7,40})` "
                      r"and (\d+) at `([0-9a-f]{7,40})` as its controls")
EXPECTED_PATHS = 18
SCRIPTS = frozenset({"ghc_jvm.py", "jvm_sandbox.py", "procgroup.py",
                     "goal0005_expected.py", "goal0005_classify.py", "goal0005_audit.py"})


def git(*args: str) -> str:
    return subprocess.run(["git", *args], cwd=ROOT, capture_output=True, text=True,
                          check=True, timeout=120).stdout


def source_paths() -> list[str]:
    """Freeze §5's source-path list, read from the freeze so a revision moves it here too."""
    paragraph = SOURCE_PARAGRAPH.search(FREEZE.read_text(encoding="utf-8"))
    if not paragraph:
        raise AssertionError("freeze §5's source-commit paragraph did not parse")
    found = BACKTICKED.findall(paragraph.group(1))
    if len(found) != EXPECTED_PATHS:
        raise AssertionError(f"freeze §5 lists {len(found)} paths, expected {EXPECTED_PATHS}: {found}")
    missing = SCRIPTS - set(found)
    if missing:
        raise AssertionError(f"freeze §5 no longer names these scripts: {sorted(missing)}")
    # Nine of the eighteen entries are named bare. Six are scripts and live under
    # scripts/; `flake.nix`, `flake.lock` and `Makefile` are repository-root files
    # and must stay bare. Round G, finding 2: routing every bare name to scripts/
    # synthesised scripts/Makefile, scripts/flake.nix and scripts/flake.lock, three
    # paths that have never existed, so a commit touching only one of the three was
    # invisible to this count while the assertion stayed green.
    return [f"scripts/{p}" if p in SCRIPTS else p for p in found]


def count(base: str, pin: str, paths: list[str]) -> int:
    return len(git("log", "--format=%h", f"{base}..{pin}", "--", *paths).split())


def row() -> str:
    for line in STATUS.read_text(encoding="utf-8").splitlines():
        if line.startswith("| 6 |"):
            return line
    raise AssertionError("no AC6 row in oracle/0005/AC-STATUS.md")


class AC6Count(unittest.TestCase):
    def test_the_stated_count_matches_git_over_the_freezes_own_path_list(self) -> None:
        paths = source_paths()
        stated = HEADLINE.search(row())
        self.assertIsNotNone(stated, "the AC6 row's source-commit sentence did not parse")
        want, base, pin = int(stated.group(1)), stated.group(2), stated.group(3)
        self.assertEqual(count(base, pin, paths), want,
                         f"the AC6 row says {want} source commits over {base}..{pin}")

    def test_the_rows_pin_is_real_history(self) -> None:
        stated = HEADLINE.search(row())
        self.assertIsNotNone(stated)
        for commit in (stated.group(2), stated.group(3)):
            self.assertEqual(subprocess.run(["git", "merge-base", "--is-ancestor", commit, "HEAD"],
                                            cwd=ROOT, timeout=120).returncode, 0,
                             f"{commit} is not an ancestor of HEAD")

    def test_the_rows_own_controls_reproduce(self) -> None:
        """The row names 12, 13 and 14 at three earlier pins; the method must reproduce each."""
        paths = source_paths()
        stated = HEADLINE.search(row())
        controls = CONTROLS.search(row())
        self.assertIsNotNone(controls, "the AC6 row's control sentence did not parse")
        base = stated.group(2)
        pairs = [(int(controls.group(1)), controls.group(2)),
                 (int(controls.group(3)), controls.group(4)),
                 (int(controls.group(5)), controls.group(6))]
        self.assertEqual([count(base, pin, paths) for _, pin in pairs], [want for want, _ in pairs],
                         f"the row's stated controls {pairs} do not reproduce")

    def test_every_path_it_counts_over_has_existed(self) -> None:
        """Control: a path this test counts over must be one git has actually seen.

        Round G, finding 2. The count was right by luck, not construction: three
        synthesised paths matched nothing, and every commit that touched the real
        `Makefile` happened to touch another §5 path as well. A dead path lowers no
        count and fails no assertion, so nothing else here could catch it --
        `EXPECTED_PATHS` counts entries rather than routing, and dropping a dead
        path from the list changes nothing.
        """
        dead = [p for p in source_paths() if not git("log", "--all", "--format=%h", "--", p).split()]
        self.assertEqual(dead, [], "freeze §5 names these, but git has never seen them under that path")

    def test_a_number_one_off_is_reported(self) -> None:
        """Control: the comparison can fail."""
        paths = source_paths()
        stated = HEADLINE.search(row())
        base, pin = stated.group(2), stated.group(3)
        self.assertNotEqual(count(base, pin, paths), int(stated.group(1)) + 1)

    def test_a_path_list_that_stops_parsing_is_reported(self) -> None:
        """Control: a degraded list raises rather than matching nothing."""
        with self.assertRaises(AssertionError):
            found = BACKTICKED.findall("nothing backticked here")
            if len(found) != EXPECTED_PATHS:
                raise AssertionError(f"freeze §5 lists {len(found)} paths, expected {EXPECTED_PATHS}")

    def test_dropping_a_path_changes_the_count(self) -> None:
        """Control: the count actually depends on the path list it is given."""
        paths = source_paths()
        stated = HEADLINE.search(row())
        base, pin = stated.group(2), stated.group(3)
        full = count(base, pin, paths)
        without_classifier = count(base, pin, [p for p in paths if not p.endswith("goal0005_classify.py")])
        self.assertLess(without_classifier, full,
                        "dropping the classifier from the path list did not lower the count, "
                        "so the count does not depend on the list")


if __name__ == "__main__":
    unittest.main()
