# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.5, §2: the declared floor paragraph matches the measured corpus.

Round G finding 1, extended by round H finding 1.
`scripts/goal0005_classify.py`'s module docstring states, per category, how many
same-category pair-levels rest only on the primop fallback (`now`), and the fewest
that re-balancing the corpus could reach (`floor obs`). That paragraph has been
corrected in five consecutive review rounds: D-3 raised the bound, E-3 falsified
its P10 claim, F-3 separated observed floors from constructed ones, G-1 found it
asserting P04 was at a floor its own table put twelve pair-levels below, and H-1
found the first version of this test checking only the table while two of those
four corrections had landed in the prose and the headline beside it.

So this checks the whole paragraph, not one column of it:

* every table row's `split`, `now` and `floor obs` equal what the corpus gives;
* a row reading "at floor" has `now == floor`, and one reading "ABOVE" does not;
* the table names exactly the categories with a nonzero `now`;
* the **headline** total and its per-category list -- D-3's locus -- match the
  same measurement;
* the **prose** sentences that interpret the table -- G-1's locus -- name exactly
  the right categories, among those the paragraph is about (the ones with a
  nonzero `now`): those reaching one value, those at their observed floor with
  more than one value, and those above it. The five categories that collide on
  nothing are trivially at floor at `0 == 0` and are rightly absent from both the
  table and the prose;
* a gap stated in words ("P04 is twelve above") equals `now - floor`.

The measurement reads `oracle/0005/named-components.json` for each positive
program's §7.5 named-component values, and takes each program's category from its
own `CATEGORY` file in the corpus, never from the record being validated (H-2:
grouping by the record's own `category` made a stale record self-consistent and
structurally uncatchable). `now` is the number of same-category pairs whose named
components are all equal, summed over the two levels -- identical to the
primop-fallback count, because `test_corpus_differential.py` separately asserts
that no pair is `"same"`, so every such pair is separated by its primop set and
nothing else. `floor` spreads the same programs as evenly as the values they
reach allow.

Controls, each seen failing: a row whose `now` is one off; a row mislabelled "at
floor"; a prose sentence naming the wrong categories; a falsified headline; a
record whose category has drifted from the corpus; and a paragraph that stops
parsing, which is reported rather than silently checking nothing.

Not covered, as freeze §2 requires stating:

* the **constructed** floors (P04's 10 and P11's 6). They need programs at values
  this corpus does not contain, so they cannot be derived from it; probe6
  measured them and they are declared, not checked.
* whether a category's floor is worth closing -- the operator's cost decision.
* the **third copy** of these figures, in `oracle/0005/AC-STATUS.md`'s finding
  rows. No instrument reads it (H-1); `test_ac6_count.py` takes only the `| 6 |`
  line and `tests/foundation/test_documented_suite_counts.py` does not scan this
  goal's suites.
* the freshness of `named-components.json`'s per-level **values**. Its categories
  are now checked against the corpus, but its component values come from the
  verdicts committed beside it. A moved feature vector fails the digest in
  `test_corpus_differential.py`, which names `verdict-digest.json` and not this
  file, so an author who regenerates only the digest leaves this record stale
  (H-2, the half of it that remains declared rather than closed).

Runs in `make goal0005-tests`, and so in `make check`. No build, no frontend.
"""
from __future__ import annotations

import importlib.util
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
HEADLINE_TOTAL = re.compile(r"(\d+) pair-levels are separated by that fallback\s+alone")
HEADLINE_LIST = re.compile(r"in categories §7\.5 does not cover \(([^)]*)\)")
HEADLINE_ITEM = re.compile(r"(P\d\d)\s+(\d+)")
FORCED = re.compile(r"((?:P\d\d(?:,\s*| and )?)+) each reach one value here")
AT_FLOOR = re.compile(r"((?:P\d\d(?:,\s*| and )?)+) sit exactly at their observed floors")
ABOVE = re.compile(r"\*\*((?:P\d\d(?:,\s*| and )?)+) do not\.\*\*")
GAP = re.compile(r"(P\d\d) is (\w+)(?: pair-levels)? above")
WORDS = {w: n for n, w in enumerate(
    "zero one two three four five six seven eight nine ten eleven twelve thirteen fourteen "
    "fifteen sixteen seventeen eighteen nineteen twenty".split())}


def _load_classifier():
    spec = importlib.util.spec_from_file_location("goal0005_classify", CLASSIFIER)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


classify = _load_classifier()


def corpus_categories() -> dict[str, str]:
    """Each positive program's category, from its own CATEGORY file (H-2)."""
    out = {}
    for path in sorted(CORPUS.iterdir()):
        if not path.is_dir():
            continue
        category = (path / "CATEGORY").read_text(encoding="utf-8").strip()
        if category.startswith("P"):
            out[path.name] = category
    return out


def cats(text: str) -> set[str]:
    return set(re.findall(r"P\d\d", text))


def declared() -> dict:
    """The floor paragraph -- table, headline and prose -- from the classifier docstring."""
    text = CLASSIFIER.read_text(encoding="utf-8")
    rows = {}
    for category, programs, values, split, now, floor, constructed, verdict in ROW.findall(text):
        rows[category] = {
            "programs": int(programs), "values": int(values),
            "split": [int(n) for n in split.split(",")],
            "now": int(now), "floor": int(floor),
            "constructed": int(constructed) if constructed else None,
            "verdict": verdict,
        }
    if len(rows) < MINIMUM_ROWS:
        raise AssertionError(
            f"the declared floor table parsed to {len(rows)} rows, expected at least "
            f"{MINIMUM_ROWS}: {sorted(rows)} -- the table moved and this test stopped checking it")

    total = HEADLINE_TOTAL.search(text)
    listing = HEADLINE_LIST.search(text)
    forced, at_floor, above = FORCED.search(text), AT_FLOOR.search(text), ABOVE.search(text)
    for name, found in (("headline total", total), ("headline list", listing),
                        ("forced sentence", forced), ("at-floor sentence", at_floor),
                        ("above-floor sentence", above)):
        if not found:
            raise AssertionError(
                f"the {name} did not parse -- the paragraph was reworded and this test "
                "stopped checking that part of it")
    return {
        "rows": rows,
        "headline_total": int(total.group(1)),
        "headline": {c: int(n) for c, n in HEADLINE_ITEM.findall(listing.group(1))},
        "forced": cats(forced.group(1)),
        "at_floor": cats(at_floor.group(1)),
        "above": cats(above.group(1)),
        "gaps": {c: WORDS[w] for c, w in GAP.findall(text) if w in WORDS},
    }


def measured() -> dict[str, dict]:
    """Each category's split, collision count and balanced floor, from the corpus."""
    data = json.loads(COMPONENTS.read_bytes())
    categories = corpus_categories()
    by_category: dict[str, list[str]] = {}
    for name in data:
        by_category.setdefault(categories[name], []).append(name)

    out = {}
    for category, names in by_category.items():
        keys = classify.NAMED_COMPONENTS[category]
        now, split = 0, None
        for level in classify.LEVELS:
            values = [tuple(classify.canonical(data[n]["levels"][level][k]) for k in keys) for n in names]
            counts = sorted(Counter(values).values(), reverse=True)
            now += sum(n * (n - 1) // 2 for n in counts)
            if level == classify.LEVELS[0]:
                split = counts
        whole, rest = divmod(len(names), len(split))
        balanced = [whole + 1] * rest + [whole] * (len(split) - rest)
        out[category] = {"programs": len(names), "values": len(split), "split": split,
                         "now": now, "floor": 2 * sum(n * (n - 1) // 2 for n in balanced)}
    return out


def disagreements(stated: dict, real: dict[str, dict]) -> list[str]:
    problems = []
    rows = stated["rows"]
    for category, row in sorted(rows.items()):
        if category not in real:
            problems.append(f"{category}: declared but no such category in the corpus")
            continue
        got = real[category]
        for field in ("programs", "values", "split", "now", "floor"):
            if row[field] != got[field]:
                problems.append(f"{category}.{field}: declared {row[field]!r}, measured {got[field]!r}")
        at_floor = row["verdict"].startswith("at floor")
        if at_floor != (got["now"] == got["floor"]):
            problems.append(f"{category}: verdict {row['verdict']!r} but now={got['now']} floor={got['floor']}")
    for category, got in sorted(real.items()):
        if got["now"] and category not in rows:
            problems.append(f"{category}: {got['now']} pair-levels on the fallback, named in no row")

    # The headline -- round D finding 3's locus.
    total = sum(g["now"] for g in real.values())
    if stated["headline_total"] != total:
        problems.append(f"headline total: declared {stated['headline_total']}, measured {total}")
    want = {c: g["now"] for c, g in real.items() if g["now"]}
    if stated["headline"] != want:
        problems.append(f"headline list: declared {stated['headline']}, measured {want}")

    # The prose that interprets the table -- round G finding 1's locus. Scoped to
    # the categories the paragraph is about, which are those with a nonzero `now`:
    # P01, P02, P03, P07 and P08 collide on nothing (their splits are all 1s), so
    # they are trivially at floor at 0 == 0 and the paragraph rightly omits them.
    # Comparing against every category instead reports those five as missing, which
    # is what the first version of this comparison did.
    colliding = {c for c, g in real.items() if g["now"]}
    for label, got_set in (
        ("forced", {c for c in colliding if real[c]["values"] == 1}),
        ("at_floor", {c for c in colliding
                      if real[c]["values"] > 1 and real[c]["now"] == real[c]["floor"]}),
        ("above", {c for c in colliding if real[c]["now"] > real[c]["floor"]}),
    ):
        if stated[label] != got_set:
            problems.append(f"prose {label}: names {sorted(stated[label])}, measured {sorted(got_set)}")
    for category, gap in sorted(stated["gaps"].items()):
        if category in real and gap != real[category]["now"] - real[category]["floor"]:
            problems.append(f"{category}: prose says {gap} above, measured "
                            f"{real[category]['now'] - real[category]['floor']}")
    return problems


class DeclaredFloors(unittest.TestCase):
    def test_the_declared_paragraph_matches_the_measured_corpus(self) -> None:
        self.assertEqual(disagreements(declared(), measured()), [])

    def test_the_component_record_covers_exactly_the_positive_corpus(self) -> None:
        """The measurement is only about this corpus if it names every program in it."""
        data = json.loads(COMPONENTS.read_bytes())
        self.assertEqual(set(data), set(corpus_categories()))
        for name, entry in data.items():
            self.assertEqual(sorted(entry["levels"]), sorted(classify.LEVELS), name)

    def test_every_recorded_category_matches_the_corpus(self) -> None:
        """H-2: a record that disagrees with its CATEGORY file must be caught.

        `measured()` groups from the corpus, so a drifted record no longer steers
        the measurement -- but it would still mislead a reader, and its
        `named_components` list would be keyed off the wrong category.
        """
        data = json.loads(COMPONENTS.read_bytes())
        corpus = corpus_categories()
        drifted = sorted(f"{n}: record {e['category']}, corpus {corpus[n]}"
                         for n, e in data.items() if e["category"] != corpus[n])
        self.assertEqual(drifted, [])
        for name, entry in data.items():
            self.assertEqual(entry["named_components"],
                             list(classify.NAMED_COMPONENTS[corpus[name]]), name)

    def test_a_count_one_off_is_reported(self) -> None:
        """Control."""
        real, stated = measured(), declared()
        stated["rows"]["P04"] = dict(stated["rows"]["P04"], now=stated["rows"]["P04"]["now"] + 1)
        self.assertTrue(any(p.startswith("P04.now:") for p in disagreements(stated, real)))

    def test_a_row_mislabelled_at_floor_is_reported(self) -> None:
        """Control: round G's finding 1, in the column the first version did check."""
        real, stated = measured(), declared()
        above = next(c for c, r in stated["rows"].items() if not r["verdict"].startswith("at floor"))
        stated["rows"][above] = dict(stated["rows"][above], verdict="at floor")
        self.assertTrue(any(p.startswith(f"{above}: verdict") for p in disagreements(stated, real)))

    def test_prose_naming_the_wrong_categories_is_reported(self) -> None:
        """Control: round H's finding 1 -- G-1 restored in the prose alone."""
        real, stated = measured(), declared()
        stated["at_floor"] = stated["at_floor"] | {"P04"}
        self.assertTrue(any(p.startswith("prose at_floor:") for p in disagreements(stated, real)))

    def test_a_falsified_headline_is_reported(self) -> None:
        """Control: round D finding 3's locus, which the first version left unchecked."""
        real, stated = measured(), declared()
        stated["headline_total"] += 1
        stated["headline"] = dict(stated["headline"], P04=stated["headline"]["P04"] + 1)
        problems = disagreements(stated, real)
        self.assertTrue(any(p.startswith("headline total:") for p in problems), problems)
        self.assertTrue(any(p.startswith("headline list:") for p in problems), problems)

    def test_a_gap_stated_in_words_is_checked(self) -> None:
        """Control: "P04 is twelve above" must equal the measured gap."""
        real, stated = measured(), declared()
        stated["gaps"] = dict(stated["gaps"], P04=stated["gaps"]["P04"] + 1)
        self.assertTrue(any("prose says" in p for p in disagreements(stated, real)))

    def test_a_paragraph_that_stops_parsing_is_reported(self) -> None:
        """Control: a regex that quietly matches nothing leaves a test that checks nothing."""
        for pattern, label in ((HEADLINE_TOTAL, "headline total"), (AT_FLOOR, "at-floor sentence"),
                               (ABOVE, "above-floor sentence"), (FORCED, "forced sentence")):
            self.assertIsNone(pattern.search("nothing resembling the paragraph here"), label)
        with self.assertRaises(AssertionError):
            rows = dict(ROW.findall("nothing resembling the table here"))
            if len(rows) < MINIMUM_ROWS:
                raise AssertionError(f"parsed {len(rows)} rows")

    def test_a_category_absent_from_the_table_is_reported(self) -> None:
        """Control: a category with collisions cannot silently drop out of the paragraph."""
        real, stated = measured(), declared()
        victim = next(c for c, r in real.items() if r["now"])
        stated["rows"].pop(victim, None)
        self.assertTrue(any(p.startswith(f"{victim}: ") for p in disagreements(stated, real)))


if __name__ == "__main__":
    unittest.main()
