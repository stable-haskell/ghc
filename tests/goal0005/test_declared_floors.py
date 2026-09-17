# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.5, §2: the declared floor paragraph matches the measured corpus.

Round G finding 1, extended by round H finding 1 and repaired again after round I
findings 1 and 2. `scripts/goal0005_classify.py`'s module docstring states, per
category, how many same-category pair-levels rest only on the primop fallback
(`now`), and the fewest that re-balancing the corpus could reach (`floor obs`).

That paragraph has been corrected in six consecutive review rounds, and twice the
instrument written to guard it was itself evadable:

* D-3 raised the bound; E-3 falsified its P10 claim; F-3 separated observed
  floors from constructed ones; G-1 found it asserting P04 was at a floor its own
  table put twelve pair-levels below.
* H-1 found the first version of this test checking only the **table**, while D-3's
  correction had landed in the **headline** and G-1's in the **prose**.
* I-1 found the second version checking only a **prefix** of each prose sentence:
  appending ", and so does P04" after the fixed phrase restored G-1 in substance
  with the table byte-identical and every test green. I-1 also found that
  `.search()` takes the first match, so a correct decoy sentence earlier in the
  file disarmed the check on the real one. I-2 found the word-gap check failing
  open four ways and the table's magnitude token unchecked.

What is checked now, against the measurement:

* every table row's `split`, `now`, `floor obs`, its "at floor"/"ABOVE" polarity,
  **and** the magnitude word in its verdict ("TWELVE ABOVE" must equal
  `now - floor`);
* the **headline** total and its per-category list;
* the **whole sentence** containing each of the three prose phrases -- not the run
  of ids before it -- so a trailing clause cannot contradict the sentence it is
  attached to. Each phrase must occur **exactly once** in the file;
* every gap stated in words, which must name a category in the measurement, use a
  token this test recognises, and equal `now - floor`; the set of categories given
  a word-gap must be exactly the set measured above its floor.

The measurement reads `oracle/0005/named-components.json` for each positive
program's §7.5 named-component values, and takes each program's category from its
own `CATEGORY` file in the corpus, never from the record being validated (H-2).
`now` is the number of same-category pairs whose named components are all equal,
summed over the two levels -- identical to the primop-fallback count, because
`test_corpus_differential.py` separately asserts no pair is `"same"`. `floor`
spreads the same programs as evenly as the values they reach allow.

Controls, each seen failing: a row whose `now` is one off; a row mislabelled "at
floor"; a row whose magnitude word is wrong; a prose sentence naming a category it
should not, **including in a trailing clause**; a duplicated prose phrase; a
falsified headline; an unrecognised or out-of-range word-gap; a record whose
category has drifted from the corpus; and a paragraph that stops parsing.

Not covered, as freeze §2 requires stating:

* the **constructed** floors (P04's 10 and P11's 6). They need programs at values
  this corpus does not contain, so they cannot be derived from it; probe6
  measured them and they are declared, not checked.
* whether a category's floor is worth closing -- the operator's cost decision.
* **the rest of the paragraph's prose.** Only the three sentences named above are
  parsed. The surrounding text -- the balanced-split illustrations, "six of its
  seven programs share one `alt_types` set", "would take it from 30 to 18", the
  P12-proof and P05-measurement paragraphs, and the uncovered-dimensions list --
  is hand-written and unchecked (round I, finding 4). Each restates figures the
  table and headline pin, so a reader can re-derive them, but no gate will.
* the **third copy** of these figures, in `oracle/0005/AC-STATUS.md`'s rows. No
  instrument reads it (H-1, I-3).
* the freshness of `named-components.json`'s per-level **values**. Its categories
  are checked against the corpus, but its values come from the verdicts committed
  beside it; a moved feature vector fails the digest in
  `test_corpus_differential.py`, which names `verdict-digest.json` and not this
  file (H-2, the half that stays declared).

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
# Located by a distinctive phrase; the WHOLE sentence containing it is then read.
FORCED_PHRASE = re.compile(r"each reach one value here")
AT_FLOOR_PHRASE = re.compile(r"sit exactly at their observed floors")
ABOVE_PHRASE = re.compile(r"do not\.\*\*")
GAP = re.compile(r"(P\d\d) is ([\w-]+)(?: pair-levels)? above")
VERDICT_ABOVE = re.compile(r"^([\w-]+) ABOVE$")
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


def prose_only(text: str) -> str:
    """The docstring with table rows blanked, keeping line structure.

    A sentence span must not be able to start inside the table. The line above the
    table ends in a period, so splitting the raw docstring put the whole table into
    the `forced` sentence's span and swept up every category id in it -- caught by
    this test's own first run after the round I repair.
    """
    return "\n".join("" if ROW.match(line) else line for line in text.splitlines())


def sentence_containing(text: str, phrase: re.Pattern, label: str) -> str:
    """The whole sentence holding `phrase` (round I, finding 1).

    Reading only the ids before the phrase let a trailing clause contradict the
    sentence it was attached to. Requiring exactly one occurrence closes the
    decoy route, where a correct sentence earlier in the file satisfied a
    `.search()` while the real one stayed false.
    """
    prose = prose_only(text)
    found = phrase.findall(prose)
    if len(found) != 1:
        raise AssertionError(
            f"the {label} phrase occurs {len(found)} times, expected exactly 1 -- "
            "either the paragraph was reworded and this test stopped checking it, or a "
            "second copy would let the first satisfy the check while the second stays false")
    holding = [s for s in re.split(r"(?<=\.)\s", prose) if phrase.search(s)]
    if len(holding) != 1:
        raise AssertionError(f"the {label} phrase spans {len(holding)} sentences, expected 1")
    return holding[0]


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
    for name, found in (("headline total", total), ("headline list", listing)):
        if not found:
            raise AssertionError(
                f"the {name} did not parse -- the paragraph was reworded and this test "
                "stopped checking that part of it")
    return {
        "rows": rows,
        "headline_total": int(total.group(1)),
        "headline": {c: int(n) for c, n in HEADLINE_ITEM.findall(listing.group(1))},
        "forced": cats(sentence_containing(text, FORCED_PHRASE, "forced")),
        "at_floor": cats(sentence_containing(text, AT_FLOOR_PHRASE, "at-floor")),
        "above": cats(sentence_containing(text, ABOVE_PHRASE, "above-floor")),
        "gaps": GAP.findall(text),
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
        gap = got["now"] - got["floor"]
        at_floor = row["verdict"].startswith("at floor")
        if at_floor != (gap == 0):
            problems.append(f"{category}: verdict {row['verdict']!r} but now={got['now']} floor={got['floor']}")
        elif not at_floor:
            # The magnitude word, not only the polarity (round I, finding 2).
            word = VERDICT_ABOVE.match(row["verdict"])
            if not word:
                problems.append(f"{category}: verdict {row['verdict']!r} is not '<word> ABOVE'")
            elif word.group(1).lower() not in WORDS:
                problems.append(f"{category}: verdict word {word.group(1)!r} is not one this test knows")
            elif WORDS[word.group(1).lower()] != gap:
                problems.append(f"{category}: verdict says {word.group(1)} above, measured {gap}")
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

    # The prose sentences -- round G finding 1's locus, read whole since round I.
    # Scoped to the categories the paragraph is about, those with a nonzero `now`:
    # P01, P02, P03, P07 and P08 collide on nothing, so they are trivially at floor
    # at 0 == 0 and the paragraph rightly omits them.
    colliding = {c for c, g in real.items() if g["now"]}
    above_set = {c for c in colliding if real[c]["now"] > real[c]["floor"]}
    for label, got_set in (
        ("forced", {c for c in colliding if real[c]["values"] == 1}),
        ("at_floor", {c for c in colliding
                      if real[c]["values"] > 1 and real[c]["now"] == real[c]["floor"]}),
        ("above", above_set),
    ):
        if stated[label] != got_set:
            problems.append(f"prose {label}: sentence names {sorted(stated[label])}, measured {sorted(got_set)}")

    # Word-gaps: fail closed on an unknown token or an unknown category, and cover
    # exactly the categories measured above their floor (round I, finding 2).
    named = set()
    for category, token in stated["gaps"]:
        named.add(category)
        if category not in real:
            problems.append(f"gap names {category}, which is not a category in the corpus")
            continue
        gap = real[category]["now"] - real[category]["floor"]
        if token.lower() in WORDS:
            value = WORDS[token.lower()]
        elif token.isdigit():
            value = int(token)
        else:
            problems.append(f"{category}: gap token {token!r} is neither a word this test knows nor a number")
            continue
        if value != gap:
            problems.append(f"{category}: prose says {value} above, measured {gap}")
    if named != above_set:
        problems.append(f"word-gaps name {sorted(named)}, but {sorted(above_set)} are above their floor")
    return problems


class DeclaredFloors(unittest.TestCase):
    def test_the_declared_paragraph_matches_the_measured_corpus(self) -> None:
        self.assertEqual(disagreements(declared(), measured()), [])

    def test_the_component_record_covers_exactly_the_positive_corpus(self) -> None:
        data = json.loads(COMPONENTS.read_bytes())
        self.assertEqual(set(data), set(corpus_categories()))
        for name, entry in data.items():
            self.assertEqual(sorted(entry["levels"]), sorted(classify.LEVELS), name)

    def test_every_recorded_category_matches_the_corpus(self) -> None:
        """H-2: a record that disagrees with its CATEGORY file must be caught."""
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

    def test_a_row_whose_magnitude_word_is_wrong_is_reported(self) -> None:
        """Control: round I finding 2 -- TWELVE ABOVE -> TWO ABOVE passed before."""
        real, stated = measured(), declared()
        victim = next(c for c, r in stated["rows"].items() if r["verdict"].endswith("ABOVE"))
        # Derive a word that differs from the measured gap. Hard-coding "TWO" made
        # this control a no-op: the first ABOVE row in document order is P10, whose
        # verdict already reads TWO ABOVE, so it perturbed nothing and reported
        # nothing -- a control that could not fail, caught on this test's own run.
        gap = real[victim]["now"] - real[victim]["floor"]
        wrong = next(w for w, n in WORDS.items() if n != gap and n > 0)
        stated["rows"][victim] = dict(stated["rows"][victim], verdict=f"{wrong.upper()} ABOVE")
        problems = disagreements(stated, real)
        self.assertNotEqual(WORDS[wrong], gap, "the control chose the true gap and would perturb nothing")
        self.assertTrue(any("verdict says" in p or "verdict word" in p for p in problems), problems)

    def test_prose_naming_the_wrong_categories_is_reported(self) -> None:
        """Control: round H finding 1 -- G-1 restored in the prose."""
        real, stated = measured(), declared()
        stated["at_floor"] = stated["at_floor"] | {"P04"}
        self.assertTrue(any(p.startswith("prose at_floor:") for p in disagreements(stated, real)))

    def test_a_trailing_clause_cannot_contradict_its_sentence(self) -> None:
        """Control: round I finding 1, the evasion the prefix match allowed.

        The sentence is read whole, so a clause appended after the fixed phrase is
        inside the span and its category ids count.
        """
        text = CLASSIFIER.read_text(encoding="utf-8")
        honest = sentence_containing(text, AT_FLOOR_PHRASE, "at-floor")
        evaded = honest.replace("observed floors", "observed floors, and so does P04")
        self.assertIn("P04", cats(evaded))
        self.assertNotIn("P04", cats(honest))

    def test_a_prose_span_never_includes_a_table_row(self) -> None:
        """Control: this test's own first run after the round I repair failed here.

        The `forced` sentence has no terminator between it and the table above it,
        so splitting the raw docstring began its span inside the table and read
        every category id there -- `{P04,P05,P06,P09,P10,P11,P12}` against a
        measured `{P05,P12}`. Table rows are blanked before splitting; this asserts
        no span can contain one again.
        """
        text = CLASSIFIER.read_text(encoding="utf-8")
        for label, pat in (("forced", FORCED_PHRASE), ("at-floor", AT_FLOOR_PHRASE),
                           ("above-floor", ABOVE_PHRASE)):
            span = sentence_containing(text, pat, label)
            self.assertEqual([l for l in span.splitlines() if ROW.match(l)], [], label)
        self.assertNotEqual(prose_only(text), text, "prose_only removed nothing -- the table stopped matching")

    def test_a_duplicated_prose_phrase_is_reported(self) -> None:
        """Control: round I finding 1's decoy route -- .search() took the first match."""
        text = CLASSIFIER.read_text(encoding="utf-8")
        doubled = text.replace("sit exactly at their observed floors",
                               "sit exactly at their observed floors", 1) + \
            "\n\nP06, P09 and P11 sit exactly at their observed floors.\n"
        with self.assertRaises(AssertionError):
            sentence_containing(doubled, AT_FLOOR_PHRASE, "at-floor")

    def test_a_falsified_headline_is_reported(self) -> None:
        """Control: round D finding 3's locus."""
        real, stated = measured(), declared()
        stated["headline_total"] += 1
        stated["headline"] = dict(stated["headline"], P04=stated["headline"]["P04"] + 1)
        problems = disagreements(stated, real)
        self.assertTrue(any(p.startswith("headline total:") for p in problems), problems)
        self.assertTrue(any(p.startswith("headline list:") for p in problems), problems)

    def test_an_unrecognised_gap_token_is_reported(self) -> None:
        """Control: round I finding 2 -- 'thirty' and '30' were silently dropped."""
        real, stated = measured(), declared()
        victim = next(c for c, _ in stated["gaps"])
        stated["gaps"] = [(victim, "thirty")] + [g for g in stated["gaps"] if g[0] != victim]
        self.assertTrue(any("is neither a word this test knows" in p
                            for p in disagreements(stated, real)))

    def test_a_gap_for_an_unknown_category_is_reported(self) -> None:
        """Control: round I finding 2 -- an id absent from the measurement was dropped."""
        real, stated = measured(), declared()
        stated["gaps"] = stated["gaps"] + [("P13", "nine")]
        self.assertTrue(any("not a category in the corpus" in p
                            for p in disagreements(stated, real)))

    def test_a_missing_gap_is_reported(self) -> None:
        """Control: round I finding 2 -- rewording so GAP matched nothing passed."""
        real, stated = measured(), declared()
        stated["gaps"] = []
        self.assertTrue(any(p.startswith("word-gaps name") for p in disagreements(stated, real)))

    def test_a_paragraph_that_stops_parsing_is_reported(self) -> None:
        """Control: a regex that quietly matches nothing leaves a test that checks nothing."""
        for pattern, label in ((HEADLINE_TOTAL, "headline total"), (HEADLINE_LIST, "headline list"),
                               (AT_FLOOR_PHRASE, "at-floor"), (ABOVE_PHRASE, "above-floor"),
                               (FORCED_PHRASE, "forced"), (GAP, "gap")):
            self.assertIsNone(pattern.search("nothing resembling the paragraph here"), label)
        with self.assertRaises(AssertionError):
            sentence_containing("nothing here", AT_FLOOR_PHRASE, "at-floor")

    def test_a_category_absent_from_the_table_is_reported(self) -> None:
        """Control: a category with collisions cannot silently drop out of the paragraph."""
        real, stated = measured(), declared()
        victim = next(c for c, r in real.items() if r["now"])
        stated["rows"].pop(victim, None)
        self.assertTrue(any(p.startswith(f"{victim}: ") for p in disagreements(stated, real)))


if __name__ == "__main__":
    unittest.main()
