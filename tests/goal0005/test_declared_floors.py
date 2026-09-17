# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.5, §2: the declared floor table matches the measured corpus.

Round G, finding 1. `scripts/goal0005_classify.py`'s module docstring states, per
category, how many same-category pair-levels rest only on the primop fallback
(`now`), and the fewest that re-balancing the corpus could reach (`floor obs`).
That paragraph has been corrected in four consecutive review rounds: round D's
finding 3 raised the bound, E-3 falsified its P10 claim, F-3 separated observed
floors from constructed ones, and G-1 found it asserting P04 was at a floor its
own table put twelve pair-levels below. Every one was written by hand and found
by a reviewer reading the file against the tree.

This asserts the table against measurement, so the fifth such error fails a gate:

* every row's `split`, `now` and `floor obs` equal what the corpus gives;
* a row reading "at floor" has `now == floor`, and one reading "ABOVE" does not;
* the table names exactly the categories that have a nonzero `now`, so a category
  cannot drop out of the paragraph unnoticed.

The measurement reads `oracle/0005/named-components.json`, which carries each
positive program's category and its §7.5 named-component values at both levels.
`now` is the number of same-category pairs whose named components are all equal,
summed over the two levels -- identical to the primop-fallback count, because
`test_corpus_differential.py` separately asserts that no pair is `"same"`, so
every such pair is separated by its primop set and nothing else. `floor` spreads
the same programs as evenly as the values they reach allow.

Controls: a row whose `now` is one off is reported; a row mislabelled "at floor"
is reported; and a table that stops parsing is reported rather than checking
nothing.

Not covered, as freeze §2 requires stating: the **constructed** floors (P04's 10
and P11's 6), which need programs at values this corpus does not contain and so
cannot be derived from it -- probe6 measured those and they are declared, not
checked here; whether a category's floor is worth closing, which is the
operator's cost decision; and the freshness of `named-components.json` itself
beyond its program set, which the digest in `test_corpus_differential.py` guards
by failing whenever any feature vector moves.

Runs in `make goal0005-tests`, and so in `make check`. No build, no frontend.
"""
from __future__ import annotations

import importlib.util
import itertools
import json
import re
import unittest
from collections import Counter
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLASSIFIER = ROOT / "scripts" / "goal0005_classify.py"
COMPONENTS = ROOT / "oracle" / "0005" / "named-components.json"
CORPUS = ROOT / "oracle" / "0005" / "corpus"
MINIMUM_ROWS = 7

ROW = re.compile(
    r"^\s*(P\d\d)\s+(\d+) programs?, (\d+) values?,\s+split \[([\d,]+)\]"
    r"\s+now\s+(\d+), floor\s+(\d+) obs(?:,\s*(\d+) constructed)?\s+(\S.*?)\s*$",
    re.M)


def _load_classifier():
    spec = importlib.util.spec_from_file_location("goal0005_classify", CLASSIFIER)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


classify = _load_classifier()


def declared() -> dict[str, dict]:
    """The floor table, parsed out of the classifier's own docstring."""
    text = CLASSIFIER.read_text(encoding="utf-8")
    rows = {}
    for category, programs, values, split, now, floor, constructed, verdict in ROW.findall(text):
        rows[category] = {
            "programs": int(programs),
            "values": int(values),
            "split": [int(n) for n in split.split(",")],
            "now": int(now),
            "floor": int(floor),
            "constructed": int(constructed) if constructed else None,
            "verdict": verdict,
        }
    if len(rows) < MINIMUM_ROWS:
        raise AssertionError(
            f"the declared floor table parsed to {len(rows)} rows, expected at least "
            f"{MINIMUM_ROWS}: {sorted(rows)} -- the table moved and this test stopped checking it")
    return rows


def measured() -> dict[str, dict]:
    """Each category's split, collision count and balanced floor, from the corpus."""
    data = json.loads(COMPONENTS.read_bytes())
    by_category: dict[str, list[str]] = {}
    for name, entry in data.items():
        by_category.setdefault(entry["category"], []).append(name)

    out = {}
    for category, names in by_category.items():
        keys = classify.NAMED_COMPONENTS[category]
        now = 0
        split = None
        for level in classify.LEVELS:
            values = [tuple(classify.canonical(data[n]["levels"][level][k]) for k in keys) for n in names]
            counts = sorted(Counter(values).values(), reverse=True)
            now += sum(n * (n - 1) // 2 for n in counts)
            if level == classify.LEVELS[0]:
                split = counts
        whole, rest = divmod(len(names), len(split))
        balanced = [whole + 1] * rest + [whole] * (len(split) - rest)
        out[category] = {
            "programs": len(names),
            "values": len(split),
            "split": split,
            "now": now,
            "floor": 2 * sum(n * (n - 1) // 2 for n in balanced),
        }
    return out


def disagreements(stated: dict[str, dict], real: dict[str, dict]) -> list[str]:
    problems = []
    for category, row in sorted(stated.items()):
        if category not in real:
            problems.append(f"{category}: declared but no such category in the corpus")
            continue
        got = real[category]
        for field in ("programs", "values", "split", "now", "floor"):
            if row[field] != got[field]:
                problems.append(f"{category}.{field}: declared {row[field]!r}, measured {got[field]!r}")
        at_floor = row["verdict"].startswith("at floor")
        if at_floor != (got["now"] == got["floor"]):
            problems.append(
                f"{category}: verdict {row['verdict']!r} but now={got['now']} floor={got['floor']}")
    for category, got in sorted(real.items()):
        if got["now"] and category not in stated:
            problems.append(f"{category}: {got['now']} pair-levels on the fallback, named in no row")
    return problems


class DeclaredFloors(unittest.TestCase):
    def test_the_declared_table_matches_the_measured_corpus(self) -> None:
        self.assertEqual(disagreements(declared(), measured()), [])

    def test_the_component_record_covers_exactly_the_positive_corpus(self) -> None:
        """The measurement is only about this corpus if it names every program in it."""
        data = json.loads(COMPONENTS.read_bytes())
        corpus = {p.name for p in CORPUS.iterdir()
                  if p.is_dir() and (p / "CATEGORY").read_text(encoding="utf-8").strip().startswith("P")}
        self.assertEqual(set(data), corpus)
        for name, entry in data.items():
            self.assertEqual(entry["named_components"], list(classify.NAMED_COMPONENTS[entry["category"]]), name)
            self.assertEqual(sorted(entry["levels"]), sorted(classify.LEVELS), name)

    def test_a_count_one_off_is_reported(self) -> None:
        """Control."""
        real = measured()
        stated = declared()
        stated["P04"] = dict(stated["P04"], now=stated["P04"]["now"] + 1)
        self.assertTrue(any(p.startswith("P04.now:") for p in disagreements(stated, real)))

    def test_a_row_mislabelled_at_floor_is_reported(self) -> None:
        """Control: this is exactly round G's finding 1, which no test could catch."""
        real = measured()
        stated = declared()
        above = next(c for c, r in stated.items() if not r["verdict"].startswith("at floor"))
        stated[above] = dict(stated[above], verdict="at floor")
        problems = disagreements(stated, real)
        self.assertTrue(any(p.startswith(f"{above}: verdict") for p in problems), problems)

    def test_a_table_that_stops_parsing_is_reported(self) -> None:
        """Control: a regex that quietly matches nothing leaves a test that checks nothing."""
        with self.assertRaises(AssertionError):
            rows = dict(ROW.findall("nothing resembling the table here"))
            if len(rows) < MINIMUM_ROWS:
                raise AssertionError(f"parsed {len(rows)} rows")

    def test_a_category_absent_from_the_table_is_reported(self) -> None:
        """Control: a category with collisions cannot silently drop out of the paragraph."""
        real = measured()
        stated = declared()
        victim = next(c for c, r in real.items() if r["now"])
        stated.pop(victim, None)
        self.assertTrue(any(p.startswith(f"{victim}: ") for p in disagreements(stated, real)))


if __name__ == "__main__":
    unittest.main()
