# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round A3, finding 1: the programs that §7.4 counts still
meet every §7.2 and §7.3 minimum, by category.

`tests/goal0005/test_order.py` asserts the totals (at least 60 counted positive
programs and 30 counted negative cases) and that no program is named before its
adding commit. It does not look at the categories, and nothing else reported
the uncounted programs. A program is uncounted when its adding commit is not an
ancestor of every commit naming its category, which is what adding a case
corpus first into a category that already has cases always produces. Counted
N10 is therefore exactly its minimum, and a further such case would not raise
it.

This reads the minimums from the freeze itself (§7.2 and §7.3), so a freeze
revision moves them here too, and asserts:
* every category's counted programs meet its minimum;
* the counted totals meet §7.2's 60 and §7.3's 30.

Controls: a counted set one program short of a category's minimum is reported,
and so is one short of a total.

Not covered, as freeze §2 requires stating: whether a program should be
counted (that is §7.4's rule, checked by test_order.py); the corpus's content
beyond its category (the differential and negative runners check that).

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import importlib.util
import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
_SPEC = importlib.util.spec_from_file_location("goal0005_test_order", ROOT / "tests" / "goal0005" / "test_order.py")
order = importlib.util.module_from_spec(_SPEC)
sys.modules["goal0005_test_order"] = order
_SPEC.loader.exec_module(order)

FREEZE = ROOT / "docs" / "testing" / "GOAL-0005-FREEZE.md"
CORPUS = ROOT / "oracle" / "0005" / "corpus"
ROW = re.compile(r"^\|\s*((?:P|N)\d+)\s*\|.*\|\s*(\d+)\b[^|]*\|\s*$", re.M)
POSITIVE_TOTAL = 60
NEGATIVE_TOTAL = 30


def minimums() -> dict[str, int]:
    """The §7.2 and §7.3 minimum per category, from the freeze's own tables."""
    found = {category: int(least) for category, least in ROW.findall(FREEZE.read_text(encoding="utf-8"))}
    if len(found) < 20:
        raise AssertionError(f"the freeze's category tables did not parse: {sorted(found)}")
    return found


def categories() -> dict[str, str]:
    return {p.name: (p / "CATEGORY").read_text(encoding="utf-8").strip()
            for p in sorted(CORPUS.iterdir()) if p.is_dir()}


def short(counted: dict[str, str], least: dict[str, int]) -> list[str]:
    """Every category whose counted programs are fewer than its minimum, and every total."""
    problems = []
    tally: dict[str, int] = {}
    for category in counted.values():
        tally[category] = tally.get(category, 0) + 1
    for category, want in sorted(least.items()):
        have = tally.get(category, 0)
        if have < want:
            problems.append(f"{category}: {have} counted, §7.2/§7.3 want {want}")
    positives = sum(1 for c in counted.values() if c.startswith("P"))
    negatives = sum(1 for c in counted.values() if c.startswith("N"))
    if positives < POSITIVE_TOTAL:
        problems.append(f"counted positive programs: {positives}, want {POSITIVE_TOTAL}")
    if negatives < NEGATIVE_TOTAL:
        problems.append(f"counted negative cases: {negatives}, want {NEGATIVE_TOTAL}")
    return problems


class CountedCorpus(unittest.TestCase):
    def test_every_category_meets_its_minimum_with_counted_programs_alone(self) -> None:
        report = order.order_report(ROOT)
        least = minimums()
        counted = {name: category for name, category in categories().items() if name not in report["uncounted"]}
        self.assertEqual(short(counted, least), [], f"uncounted: {report['uncounted']}")

    def test_the_check_reports_a_category_one_program_short(self) -> None:
        """Control: dropping one counted N10 case, which sits at its minimum, is reported."""
        least = minimums()
        report = order.order_report(ROOT)
        counted = {name: category for name, category in categories().items() if name not in report["uncounted"]}
        self.assertEqual(short(counted, least), [], "the counted programs meet every minimum")
        victim = next(name for name, category in counted.items() if category == "N10")
        del counted[victim]
        problems = short(counted, least)
        self.assertTrue(any(p.startswith("N10: ") for p in problems), problems)

    def test_the_check_reports_a_total_one_short(self) -> None:
        """Control."""
        least = {"P01": 1}
        counted = {f"P{i:03d}": "P01" for i in range(POSITIVE_TOTAL - 1)}
        problems = short(counted, least)
        self.assertTrue(any("counted positive programs" in p for p in problems), problems)


if __name__ == "__main__":
    unittest.main()
