# SPDX-License-Identifier: Apache-2.0
r"""Goal 0005 freeze §7.5, §2: the declared floor paragraph matches the measured corpus.

`scripts/goal0005_classify.py`'s module docstring states, per category, how many
same-category pair-levels rest only on the primop fallback (`now`) and the fewest
re-balancing the corpus could reach (`floor obs`). Six review rounds corrected
that paragraph, and **three successive versions of this test were each evaded by
the next round**:

* H-1: the first parsed only the **table**, while D-3's correction lived in the
  **headline** and G-1's in the **prose**.
* I-1: the second parsed only a **prefix** of each prose sentence, so appending
  ", and so does P04" restored G-1 with the table byte-identical and all tests
  green; `.search()` taking the first match also let an earlier decoy disarm it.
* J-1: the third read a "whole sentence" that was really the text between two
  occurrences of period-then-whitespace, so `e.g.` truncated the span and the
  trailing clause vanished again. J-2 and J-3 found the same decoy route still
  open for the headline (first match wins) and the table (last duplicate wins).

Each repair parsed more prose and grew the surface the next round attacked. This
version **shrinks** instead, on the operator's decision of 2026-09-17. The prose
sentences that restated which categories sit at their floor are **deleted from the
docstring**, because the table's `at floor` / `<word> ABOVE` column already says
it and is checked. There is no prose-sentence parser left to evade.

What is checked, against the measurement:

* every table row's `programs`, `values`, `split`, `now` and `floor obs`, its
  at-floor/ABOVE polarity, and the **magnitude word** in an ABOVE verdict. The
  verdict cell is matched **anchored** at both poles -- `^at floor(, forced)?$` and
  `^<word> ABOVE$` -- so trailing text cannot ride along inside the one column this
  file and the classifier both tell a reader is checked (L-1);
* that no category appears in **two** table rows -- a later duplicate silently
  replaced an earlier one and the false visible row went unread (J-3);
* the **headline** total and per-category list, each required to occur **exactly
  once** so an earlier true copy cannot disarm a falsified real one (J-2). The
  parenthetical is required to be `Pnn count` items **and nothing else**, so prose
  cannot ride between them (M-1);
* the `forced` token in an at-floor cell, which must hold exactly when the
  category's programs sit on a single value -- it was admitted by the anchor and
  compared to nothing, so it could be added to a two-value row or removed from a
  one-value row with every test green (M-2);
* every gap stated in words, which must name a category measured above its floor,
  use a recognised token, and equal the gap above **the floor the sentence names**:
  `above its constructed floor` is compared to the table's `constructed` column and
  refused outright for a row that states none, while `above its observed floor` and
  a bare `above` are compared to `now - floor` (round O, finding 1 -- before it, the
  referent was not captured, so a false claim about the constructed floor passed and
  the true one was refused);
* **the accounting invariant** (J-1's proposal): every category id anywhere in the
  docstring must be one the table names, or one of the categories freeze §7.5
  actually grants the primop fallback -- those whose `NAMED_COMPONENTS` is
  `("primops",)`, which is P01 and P02. Text no parser reads therefore cannot
  introduce a category at all. This is what replaces the sentence parsers.

The measurement reads `oracle/0005/named-components.json` for each positive
program's §7.5 named-component values and takes each program's category from its
own `CATEGORY` file, never from the record being validated (H-2). `now` counts
same-category pairs whose named components are all equal, summed over both
levels -- identical to the primop-fallback count, because
`test_corpus_differential.py` separately asserts no pair is `"same"`.

Controls, each seen failing **through the path it guards**: a row whose `now` is
one off; a row mislabelled "at floor"; a row whose magnitude word is wrong; a row
whose magnitude word is not one this test knows; a verdict that is not
`<word> ABOVE`; a verdict cell carrying trailing text, and one that is neither
pole; **a `forced` token contradicting the category's value count**; **each of the
five row fields, perturbed one at a time**; a duplicated table row; a falsified
headline; a duplicated headline; **a duplicated headline list**; **prose inside the
headline's parenthetical**; a gap whose stated value is wrong; a gap for a category
not above its floor; a record whose category drifted from the corpus; a docstring
naming a category the table does not; a table that stops parsing; and **a table one
row short**.

The verdict-cell, five-field, headline-list and row-short controls answer round L's
findings 1, 5, 2 and 7; the forced-token and headline-prose controls answer round
M's findings 2 and 1; the duplicated-list-item control answers round N's finding 1.
They are named rather than counted because the positional form of this sentence went
stale in the commit that added two items to the list above and did not revisit it
(N-3). Of round L's four, three existed as
branches with no control: the field loop was pinned only at `now`, the exactly-once
guard covered two patterns and only the total was controlled, and `MINIMUM_ROWS`
was pinned only at "no table at all", so 7 -> 6 passed. Each was measured failing
after the repair, by removing its subject and watching its own control go red.

The emphasis is round K finding 1, and it cost three controls. The duplicate-row,
duplicate-headline and stops-parsing controls used to assert properties of
`Counter`, `findall` and an inline copy of the guard's own arm. All three passed
while the guards they named could be deleted outright, and two of those guards
were the J-2 and J-3 repairs this file was rewritten to add. **A control must call
the function that holds the branch; asserting what the regex does is not a control
over what the parser refuses.**

**A control was lost and is restored here.** `9e1f027f` rewrote this file wholesale
and dropped `test_a_gap_stated_in_words_is_checked`, the only control over the
gap-magnitude comparison, while its commit message said that check had been
strengthened (J-4). Round J found it by mutation testing. It is restored below,
adapted to the shape `gaps` now has -- pairs then, triples since round O added
the floor referent; the original body indexed
`stated["gaps"]` as a dict and would raise rather than test. **Rewriting a test
file wholesale loses controls silently; diff the test-name list before and after.**

Not covered, as freeze §2 requires stating:

* the **constructed** floors (P04's 10 and P11's 6): they need programs at values
  this corpus does not contain, so they cannot be derived from it. probe6 measured
  them, and the column's own figure is never checked against a measurement.
  **Round P finding 8: the column is no longer "parsed and never compared"** -- since
  round O's repair it is the reference a constructed gap claim is measured against,
  so a false `constructed` figure in the table makes a matching false gap sentence
  pass (the two agree with each other and with nothing else). And a **true**
  constructed claim for a row that is not above its *observed* floor is refused,
  because `above_set` is computed from the observed floor alone -- P11 (18 - 6 = 12,
  true) is reported as a gap naming a category not above its floor. Fail-closed, so
  no false claim rides on it.
* whether a category's floor is worth closing -- the operator's cost decision.
* **what the prose says about a category, as opposed to which categories it may
  name** (round K finding 3). The accounting invariant checks that every `P\d\d` in
  the docstring is a row the table states or a fallback §7.5 grants. It does not
  check the claim made about it. A sentence asserting `P04 sits at its observed
  floor, forced.` passes with the table, the headline and every gap byte-identical
  -- round G's finding 1 restorable a fifth time. Wordings that evade `GAP` pass
  equally: `P06 sits ... above its floor` (not `is`), or `P06 is, on the corpus as
  committed, two ... above` (`([\w-]+)` cannot cross the comma). So does a
  falsified `same` count, and a reworded second headline. An earlier version of
  this list claimed the prose "states no category's floor position: that claim now
  lives only in the table". **Both halves were false**: `goal0005_classify.py`
  states P10's and P04's positions in prose to this day -- checked by `GAP`, not by
  the table -- and nothing stops an author adding another.
* the spelling of an id (round K finding 4). `CATEGORY_ID` is `\bP\d\d\b`, so
  `P3 sits at its floor` and `The P07s all sit at their floor` are invisible to the
  invariant, as is any claim in a `#` comment, since ids are read from the module
  docstring while the table is read from the whole file.
* a table row or headline placed outside the module docstring (round K finding 6).
  `ROW`, `HEADLINE_TOTAL` and `HEADLINE_LIST` parse the whole file, so a true
  row-shaped line in another string literal is read as a row. **Round M finding 4:
  that gap is closed at this pin, but incidentally** --
  `test_a_table_one_row_short_is_reported` asserts the file holds exactly
  `MINIMUM_ROWS` rows, so an eighth row anywhere turns it red. The closure is a side
  effect of an equality between an "at least" constant and today's row count, not a
  deliberate check: raising `MINIMUM_ROWS` for a legitimate eighth row reopens it.
  **Round M finding 3**: "a *false* decoy row is still caught" holds only for lines
  `ROW` matches. A near-miss -- `split [6, 1]` with a space after the comma, or
  `programs;` -- is prose to `ROW`, and what it may then claim is bounded by the
  accounting invariant rather than by the table. A second headline anywhere is
  still caught by the exactly-once guard.
* **which meaning of `forced` the checked token carries** (round N, finding 2).
  This file compares it to `values == 1` -- one **observed** value -- and the
  message says so. The records define the word by **reachability**: D-3 and E-3 in
  `oracle/0005/AC-STATUS.md` read "forced" as one *reachable* value, so that every
  same-category pair collides however the corpus is written, and the classifier's
  own P05 paragraph says its single value "was not reached by four attempts, not
  that it is unreachable". `forced => values == 1` holds under both readings;
  `values == 1 => forced` holds only under the observed one. Round N built the state
  that separates them -- P06 rebalanced onto a single value, table and headline told
  truthfully -- and this check then demands `, forced` on a category the committed
  corpus shows reaching two values. So the token is checked as an **observed** claim,
  which makes it close to redundant with the `values` column; the reachability
  argument for P05 and P12 lives in the prose this list already declares unchecked.
* the numeric gap branch (round K finding 5). Both committed gaps are words, so
  `token.isdigit() and token.isascii()` never runs in the gate and has no control;
  the behaviour was verified by hand -- `12` accepted, `١٢`, `¹²`, `12th` and `-12`
  each reported without raising.
* the row-level unknown-category branch (round K finding 7): live, correct, and
  without a control.
* what it does state that no parser reads -- P12's proof from the predicate, P05's
  measurement status, the constructed-floor caveat, the history -- is hand-written
  and unchecked.
* `floor` takes `split` from `-O0` and doubles it while `now` sums both levels.
  Every category has the same value count at both levels today, so the doubling is
  exact, but that precondition is asserted below rather than assumed (J-6).
* the **third copy** of these figures, in `oracle/0005/AC-STATUS.md`. No instrument
  reads it (H-1, I-3, J-7).
* `named-components.json`'s per-level **values**. Its categories are checked
  against the corpus; its values come from the verdicts committed beside it, and a
  moved feature vector fails the digest in `test_corpus_differential.py`, which
  names `verdict-digest.json` and not this file (H-2's declared half).
* `GAP` matches any `(P\d\d) is <token> … above`, so a negating sentence such as
  "P06 is not above its floor" would be read as a gap and refused. No such
  sentence exists; an author adding one must phrase it otherwise (J-5).
* **the spelling of the floor referent** (round P, finding 1). The capture is
  `(?:\s+its\s+(observed|constructed))?` -- case-sensitive, requiring exactly `its`,
  whitespace, and the bare word. Measured: of seven forms only the bare lowercase
  `its constructed` is captured; `its **constructed**` (which is the classifier's own
  bold convention for that word), `its Constructed`, `its CONSTRUCTED`,
  ``its `constructed` ``, `the constructed` and `its own constructed` all parse with
  an empty referent and are therefore compared to the **observed** gap. A false claim
  in any of those spellings passes. Declared rather than parsed: each further spelling
  is another regex arm, and this instrument's history is that a parser widened to
  catch the last evasion is evaded by the next.
* **the scope of a gap sentence** (round P, finding 2). Every gap is compared to the
  summed two-level gap whatever scope the sentence states, so
  `P04 is twelve pair-levels above its observed floor at each level` (6 per level)
  and `P10 is two pair-levels above its observed floor at -O1 alone` (1) both pass,
  while the true per-level `six` is refused. Both are verbatim from round O's own
  finding-1 input list, so O-1 is **closed for the referent and open for the
  qualifier**; the AC-STATUS disposition says so.

Runs in `make goal0005-tests`, and so in `make check`. No build, no frontend.
"""
from __future__ import annotations

import ast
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
# The whole parenthetical, so `findall` cannot pick items out of surrounding prose
# (round M, finding 1). `\s` rather than a literal space: the list wraps a line.
HEADLINE_ITEM_LIST = re.compile(r"\s*P\d\d\s+\d+(?:,\s*P\d\d\s+\d+)*\s*")
# Round O, finding 1: the referent is captured, because without it every gap
# sentence was compared to the summed observed gap whatever floor it named. A false
# claim about the *constructed* floor -- `P04 is twelve pair-levels above its
# constructed floor`, where the true figure is 20 -- passed, while the true claim
# was refused. `above its observed/constructed floor` is compared against the
# matching column; a bare `above` keeps the observed reading it has always had.
GAP = re.compile(r"(P\d\d) is ([\w-]+)(?: pair-levels)? above(?:\s+its\s+(observed|constructed))?")
VERDICT_ABOVE = re.compile(r"^([\w-]+) ABOVE$")
# Anchored, like VERDICT_ABOVE, for round L finding 1: `startswith("at floor")`
# accepted arbitrary trailing text, so `at floor, forced; P04 sits at its floor`
# smuggled round G's finding 1 into the one column both this file and the
# classifier tell a reader is checked -- and `at floorish nonsense` passed too.
AT_FLOOR_CELL = re.compile(r"^at floor(, forced)?$")
CATEGORY_ID = re.compile(r"\bP\d\d\b")
WORDS = {w: n for n, w in enumerate(
    "zero one two three four five six seven eight nine ten eleven twelve thirteen fourteen "
    "fifteen sixteen seventeen eighteen nineteen twenty".split())}


def _load_classifier():
    spec = importlib.util.spec_from_file_location("goal0005_classify", CLASSIFIER)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


classify = _load_classifier()

# Freeze §7.5 grants the primop fallback "where a predicate names primops". Those
# categories may appear in the docstring without a table row, because they collide
# on nothing. Derived, not hard-coded: a freeze revision moves it here too.
FALLBACK_GRANTED = frozenset(c for c, k in classify.NAMED_COMPONENTS.items() if k == ("primops",))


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


def declared(text: str | None = None) -> dict:
    """The floor paragraph -- table and headline -- from the classifier docstring.

    `text` is a parameter so a control can exercise this parse path over a
    perturbed copy, instead of editing the returned dict. The first version of the
    accounting invariant read its ids from `classify.__doc__` -- the docstring of
    the already-imported module -- while every other parser read this `text`. The
    invariant therefore read a different file from everything around it, and its
    control passed only because it injected a stray id by hand: a check whose
    control could not fail through the path it guards.
    """
    if text is None:
        text = CLASSIFIER.read_text(encoding="utf-8")

    found = ROW.findall(text)
    seen = Counter(m[0] for m in found)
    duplicates = sorted(c for c, n in seen.items() if n > 1)
    if duplicates:
        raise AssertionError(
            f"the floor table names {duplicates} more than once -- a later row silently "
            "replaced an earlier one, so a false visible row could go unread (round J, finding 3)")
    rows = {}
    for category, programs, values, split, now, floor, constructed, verdict in found:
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

    for pattern, name in ((HEADLINE_TOTAL, "headline total"), (HEADLINE_LIST, "headline list")):
        hits = len(pattern.findall(text))
        if hits != 1:
            raise AssertionError(
                f"the {name} occurs {hits} times, expected exactly 1 -- either the paragraph "
                "was reworded and this test stopped checking it, or an earlier copy would "
                "satisfy the check while the real one stays false (round J, finding 2)")
    # Round M, finding 1: `HEADLINE_ITEM.findall` picks items out of the
    # parenthetical and ignores everything between them, so
    # `(... P12 30; P04 sits at its observed floor)` passed with the table
    # byte-identical -- round G's finding 1 riding inside the second thing this
    # file calls checked. The parenthetical must be items and nothing else.
    listed = HEADLINE_LIST.search(text).group(1)
    if not HEADLINE_ITEM_LIST.fullmatch(listed):
        raise AssertionError(
            f"the headline's per-category list carries text that is not a `Pnn count` item: "
            f"{listed!r} -- this list is checked, so a claim cannot ride inside it "
            "(round M, finding 1)")
    # Round N, finding 1: the list admitted a repeated id, and the dict below keeps
    # the LAST of them, so a false item placed FIRST -- where a reader sees it --
    # passed with the table byte-identical, while the reversed order was caught.
    # That is J-3's mechanism, which the table has guarded since `9e1f027f`, in the
    # list round M closed for prose but not for repetition.
    repeated = sorted(c for c, n in Counter(
        c for c, _ in HEADLINE_ITEM.findall(listed)).items() if n > 1)
    if repeated:
        raise AssertionError(
            f"the headline's per-category list names {repeated} more than once -- a later "
            "item silently replaces an earlier one, so a false visible item could go unread "
            "(round N, finding 1)")
    return {
        "rows": rows,
        "headline_total": int(HEADLINE_TOTAL.search(text).group(1)),
        "headline": {c: int(n) for c, n in HEADLINE_ITEM.findall(listed)},
        "gaps": GAP.findall(text),
        # From this same text, via the module docstring only: the file's code names
        # every category in NAMED_COMPONENTS, which is not a claim about floors.
        "ids": set(CATEGORY_ID.findall(ast.get_docstring(ast.parse(text), clean=False) or "")),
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
        now, per_level = 0, []
        for level in classify.LEVELS:
            values = [tuple(classify.canonical(data[n]["levels"][level][k]) for k in keys) for n in names]
            counts = sorted(Counter(values).values(), reverse=True)
            now += sum(n * (n - 1) // 2 for n in counts)
            per_level.append(counts)
        split = per_level[0]
        whole, rest = divmod(len(names), len(split))
        balanced = [whole + 1] * rest + [whole] * (len(split) - rest)
        out[category] = {"programs": len(names), "values": len(split), "split": split,
                         "now": now, "floor": 2 * sum(n * (n - 1) // 2 for n in balanced),
                         "values_per_level": [len(c) for c in per_level]}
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
        cell = AT_FLOOR_CELL.match(row["verdict"])
        at_floor = bool(cell)
        # Round M, finding 2: the anchor admitted `, forced` and then compared it
        # to nothing, so it could be added to P06/P09 or removed from P05 with
        # every test green. `forced` is a claim -- the classifier uses it for the
        # rows whose programs sit on a single value -- and it is checkable.
        if at_floor and bool(cell.group(1)) != (got["values"] == 1):
            problems.append(
                f"{category}: verdict {row['verdict']!r} says "
                f"{'forced' if cell.group(1) else 'not forced'}, but the category has "
                f"{got['values']} value(s) -- forced means the programs sit on one value "
                "(round M, finding 2)")
        if not at_floor and not VERDICT_ABOVE.match(row["verdict"]):
            problems.append(
                f"{category}: verdict {row['verdict']!r} is neither 'at floor'/'at floor, forced' "
                "nor '<word> ABOVE' -- this cell is the checked column, so trailing text cannot "
                "carry a claim through it (round L, finding 1)")
            continue
        if at_floor != (gap == 0):
            problems.append(f"{category}: verdict {row['verdict']!r} but now={got['now']} floor={got['floor']}")
        elif not at_floor:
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

    total = sum(g["now"] for g in real.values())
    if stated["headline_total"] != total:
        problems.append(f"headline total: declared {stated['headline_total']}, measured {total}")
    want = {c: g["now"] for c, g in real.items() if g["now"]}
    if stated["headline"] != want:
        problems.append(f"headline list: declared {stated['headline']}, measured {want}")

    above_set = {c for c, g in real.items() if g["now"] and g["now"] > g["floor"]}
    named = set()
    for category, token, referent in stated["gaps"]:
        named.add(category)
        if category not in real:
            problems.append(f"gap names {category}, which is not a category in the corpus")
            continue
        # Round O, finding 1. A sentence naming the constructed floor is measured
        # against the constructed floor, and refused outright for a row that has
        # none -- P10's `constructed` column is empty, so "above its constructed
        # floor" is a claim about a figure that does not exist.
        if referent == "constructed":
            built = stated["rows"].get(category, {}).get("constructed")
            if built is None:
                problems.append(
                    f"{category}: the prose claims a gap above its constructed floor, but the table "
                    "states no constructed floor for it (round O, finding 1)")
                continue
            gap = real[category]["now"] - built
        else:
            gap = real[category]["now"] - real[category]["floor"]
        if token.lower() in WORDS:
            value = WORDS[token.lower()]
        elif token.isdigit() and token.isascii():
            value = int(token)
        else:
            problems.append(f"{category}: gap token {token!r} is neither a word this test knows nor a number")
            continue
        if value != gap:
            problems.append(f"{category}: prose says {value} above, measured {gap}")
    if named != above_set:
        problems.append(f"word-gaps name {sorted(named)}, but {sorted(above_set)} are above their floor")

    # The accounting invariant (round J, finding 1). Prose no parser reads cannot
    # introduce a category: every id in the docstring is either a row the table
    # states, or one of the categories §7.5 grants the fallback outright.
    allowed = set(rows) | FALLBACK_GRANTED
    stray = sorted(stated["ids"] - allowed)
    if stray:
        problems.append(f"the docstring names {stray}, which the table does not state and §7.5 "
                        f"does not grant the fallback ({sorted(FALLBACK_GRANTED)})")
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

    def test_both_levels_have_the_same_value_count(self) -> None:
        """J-6: `floor` doubles the -O0 split, which is exact only under this."""
        for category, got in sorted(measured().items()):
            self.assertEqual(got["values_per_level"][0], got["values_per_level"][1], category)

    def test_every_row_field_is_compared(self) -> None:
        """Control: round L finding 5 -- only `now` had a control, so narrowing the
        comparison loop to `("now",)` left all 20 tests green. Each of the five
        fields is perturbed here, so dropping any one of them turns this red.
        """
        real = measured()
        for field in ("programs", "values", "split", "now", "floor"):
            stated = declared()
            victim = next(c for c in sorted(stated["rows"]) if c in real)
            value = stated["rows"][victim][field]
            wrong = [value[0] + 1, *value[1:]] if isinstance(value, list) else value + 1
            stated["rows"][victim] = dict(stated["rows"][victim], **{field: wrong})
            self.assertTrue(any(p.startswith(f"{victim}.{field}:")
                                for p in disagreements(stated, real)), field)

    def test_a_table_one_row_short_is_reported(self) -> None:
        """Control: round L finding 7 -- the stops-parsing control pins "no table at
        all", so `MINIMUM_ROWS` 7 -> 6, 3 or 1 stayed green. Removing a single row
        pins the constant itself.
        """
        text = CLASSIFIER.read_text(encoding="utf-8")
        self.assertEqual(len(ROW.findall(text)), MINIMUM_ROWS)
        first = ROW.search(text)
        trimmed = text[:first.start()] + text[first.end():]
        ast.parse(trimmed)
        with self.assertRaises(AssertionError) as caught:
            declared(trimmed)
        self.assertIn(f"parsed to {MINIMUM_ROWS - 1} rows", str(caught.exception))

    def test_a_count_one_off_is_reported(self) -> None:
        """Control."""
        real, stated = measured(), declared()
        stated["rows"]["P04"] = dict(stated["rows"]["P04"], now=stated["rows"]["P04"]["now"] + 1)
        self.assertTrue(any(p.startswith("P04.now:") for p in disagreements(stated, real)))

    def test_a_row_mislabelled_at_floor_is_reported(self) -> None:
        """Control: round G's finding 1, in the column that always checked it."""
        real, stated = measured(), declared()
        above = next(c for c, r in stated["rows"].items() if not r["verdict"].startswith("at floor"))
        stated["rows"][above] = dict(stated["rows"][above], verdict="at floor")
        self.assertTrue(any(p.startswith(f"{above}: verdict") for p in disagreements(stated, real)))

    def test_a_row_whose_magnitude_word_is_wrong_is_reported(self) -> None:
        """Control: round I finding 2. Hard-coding a word made this a no-op once --
        the first ABOVE row in document order already read it -- so the wrong word
        is derived from the measured gap and the derivation is asserted."""
        real, stated = measured(), declared()
        victim = next(c for c, r in stated["rows"].items() if r["verdict"].endswith("ABOVE"))
        gap = real[victim]["now"] - real[victim]["floor"]
        wrong = next(w for w, n in WORDS.items() if n != gap and n > 0)
        self.assertNotEqual(WORDS[wrong], gap, "the control chose the true gap and would perturb nothing")
        stated["rows"][victim] = dict(stated["rows"][victim], verdict=f"{wrong.upper()} ABOVE")
        self.assertTrue(any("verdict says" in p for p in disagreements(stated, real)))

    def test_a_magnitude_word_this_test_does_not_know_is_reported(self) -> None:
        """Control for a branch round J found bare."""
        real, stated = measured(), declared()
        victim = next(c for c, r in stated["rows"].items() if r["verdict"].endswith("ABOVE"))
        stated["rows"][victim] = dict(stated["rows"][victim], verdict="THIRTY ABOVE")
        self.assertTrue(any("is not one this test knows" in p for p in disagreements(stated, real)))

    def test_a_verdict_that_is_not_word_above_is_reported(self) -> None:
        """Control for a branch round J found bare.

        Round L finding 1 moved which branch owns this input. `somewhat ABOVE it`
        matches neither `AT_FLOOR_CELL` nor `VERDICT_ABOVE`, so the anchored cell
        check now refuses it before the `<word> ABOVE` arm is reached. Both
        wordings are accepted here so the control pins *a named refusal of this
        cell* rather than one branch's phrasing -- and the `<word> ABOVE` arm keeps
        its own control below, where the cell is well-formed and the word is wrong.
        """
        real, stated = measured(), declared()
        victim = next(c for c, r in stated["rows"].items() if r["verdict"].endswith("ABOVE"))
        stated["rows"][victim] = dict(stated["rows"][victim], verdict="somewhat ABOVE it")
        problems = disagreements(stated, real)
        self.assertTrue(any("is not '<word> ABOVE'" in p or "is neither 'at floor'" in p
                            for p in problems), problems)
        self.assertTrue(any(p.startswith(f"{victim}: verdict") for p in problems), problems)

    def test_a_gap_stated_in_words_is_checked(self) -> None:
        """Control, RESTORED. `9e1f027f` deleted it while claiming the gap check was
        strengthened (round J, finding 4); round J found the loss by mutation
        testing. Adapted to the shape `gaps` now has (triples since round O) -- the original
        indexed it as a dict and would raise rather than test."""
        real, stated = measured(), declared()
        self.assertTrue(stated["gaps"], "no gap is stated in words, so this control has no subject")
        victim, _, _ = stated["gaps"][0]
        gap = real[victim]["now"] - real[victim]["floor"]
        wrong = next(w for w, n in WORDS.items() if n != gap and n > 0)
        stated["gaps"] = [(victim, wrong, "")] + [g for g in stated["gaps"] if g[0] != victim]
        self.assertTrue(any("prose says" in p for p in disagreements(stated, real)))

    def test_a_gap_for_a_category_not_above_its_floor_is_reported(self) -> None:
        """Control."""
        real, stated = measured(), declared()
        at_floor = next(c for c, g in real.items() if g["now"] and g["now"] == g["floor"])
        stated["gaps"] = stated["gaps"] + [(at_floor, "one", "")]
        self.assertTrue(any(p.startswith("word-gaps name") for p in disagreements(stated, real)))

    def test_a_falsified_headline_is_reported(self) -> None:
        """Control: round D finding 3's locus."""
        real, stated = measured(), declared()
        stated["headline_total"] += 1
        stated["headline"] = dict(stated["headline"], P04=stated["headline"]["P04"] + 1)
        problems = disagreements(stated, real)
        self.assertTrue(any(p.startswith("headline total:") for p in problems), problems)
        self.assertTrue(any(p.startswith("headline list:") for p in problems), problems)

    def test_a_duplicated_headline_is_reported(self) -> None:
        """Control: round J finding 2 -- an earlier true copy disarmed the real one.

        Round K finding 1: this control asserted `len(HEADLINE_TOTAL.findall(...))`
        was 2, a property of `findall`, and never called `declared()`. The guard it
        claimed to cover could be deleted with every test still green. It now
        travels the guarded path.
        """
        text = CLASSIFIER.read_text(encoding="utf-8")
        hit = HEADLINE_TOTAL.search(text)
        self.assertIsNotNone(hit)
        # The copy goes in place, inside the docstring, so the perturbed text stays
        # valid Python. Appending it after the last line made `declared()` fail in
        # `ast.parse` once the guard was neutralised, so the control went red for a
        # syntax error rather than for the missing refusal.
        doubled = text.replace(hit.group(0), hit.group(0) + " " + hit.group(0), 1)
        ast.parse(doubled)
        with self.assertRaises(AssertionError) as caught:
            declared(doubled)
        self.assertIn("the headline total occurs 2 times", str(caught.exception))

    def test_prose_inside_the_headline_list_is_reported(self) -> None:
        """Control: round M finding 1. `HEADLINE_ITEM.findall` picked items out of
        the parenthetical and ignored the rest, so appending
        `; P04 sits at its observed floor` inside it passed with the table
        byte-identical -- round G's finding 1 in the second checked column.
        """
        text = CLASSIFIER.read_text(encoding="utf-8")
        hit = HEADLINE_LIST.search(text)
        self.assertIsNotNone(hit)
        for extra in ("; P04 sits at its observed floor", " which is at its floor"):
            perturbed = text[:hit.end(1)] + extra + text[hit.end(1):]
            ast.parse(perturbed)
            with self.assertRaises(AssertionError) as caught:
                declared(perturbed)
            self.assertIn("carries text that is not a `Pnn count` item", str(caught.exception))

    def test_a_forced_token_that_contradicts_the_value_count_is_reported(self) -> None:
        """Control: round M finding 2. `, forced` was admitted by the anchored cell
        and compared to nothing, so it could be added to a two-value row or removed
        from a one-value row with every test green.
        """
        real, stated = measured(), declared()
        two = next(c for c, r in stated["rows"].items()
                   if AT_FLOOR_CELL.match(r["verdict"]) and real[c]["values"] != 1)
        one = next(c for c, r in stated["rows"].items()
                   if AT_FLOOR_CELL.match(r["verdict"]) and real[c]["values"] == 1)
        for victim, cell in ((two, "at floor, forced"), (one, "at floor")):
            perturbed = dict(stated, rows=dict(stated["rows"]))
            perturbed["rows"][victim] = dict(stated["rows"][victim], verdict=cell)
            self.assertTrue(any("forced means the programs sit on one value" in p
                                for p in disagreements(perturbed, real)), (victim, cell))

    def test_a_duplicated_headline_list_item_is_reported(self) -> None:
        """Control: round N finding 1 -- the list admitted a repeated id and the
        **last** won, so a false item placed first passed with the table
        byte-identical. The reversed order was caught, which is what made the
        mechanism plain: it is J-3's, in the list M-1 closed for prose.

        The duplicate goes in place inside the parenthetical, for the reason K-1
        records: a perturbation appended outside it fails in `ast.parse` instead of
        at the guard, and the control then passes for the wrong reason.
        """
        text = CLASSIFIER.read_text(encoding="utf-8")
        hit = HEADLINE_LIST.search(text)
        self.assertIsNotNone(hit)
        first = HEADLINE_ITEM.search(hit.group(1))
        self.assertIsNotNone(first)
        perturbed = text[:hit.start(1)] + f"{first.group(1)} 18, " + text[hit.start(1):]
        ast.parse(perturbed)
        with self.assertRaises(AssertionError) as caught:
            declared(perturbed)
        self.assertIn("more than once", str(caught.exception))
        self.assertIn(first.group(1), str(caught.exception))

    def test_a_duplicated_headline_list_is_reported(self) -> None:
        """Control: round L finding 2 -- the exactly-once guard covers two patterns
        and only the total had a control, so dropping the `HEADLINE_LIST` arm left
        all 20 tests green and reopened J-2's defect for the list: an earlier true
        copy satisfies `.search()` while the real list stays false.
        """
        text = CLASSIFIER.read_text(encoding="utf-8")
        hit = HEADLINE_LIST.search(text)
        self.assertIsNotNone(hit)
        doubled = text.replace(hit.group(0), hit.group(0) + " " + hit.group(0), 1)
        ast.parse(doubled)
        with self.assertRaises(AssertionError) as caught:
            declared(doubled)
        self.assertIn("the headline list occurs 2 times", str(caught.exception))

    def test_a_verdict_cell_with_trailing_text_is_reported(self) -> None:
        """Control: round L finding 1. `at floor, forced; P04 and P10 sit at their
        observed floors too` was accepted, putting round G's finding 1 inside the
        checked column; so was `at floorish nonsense`.
        """
        real, stated = measured(), declared()
        victim = next(c for c, r in stated["rows"].items() if AT_FLOOR_CELL.match(r["verdict"]))
        for cell in (f"{stated['rows'][victim]['verdict']}; P04 sits at its observed floor",
                     "at floorish nonsense"):
            perturbed = dict(stated, rows=dict(stated["rows"]))
            perturbed["rows"][victim] = dict(stated["rows"][victim], verdict=cell)
            self.assertTrue(any("is neither 'at floor'" in p
                                for p in disagreements(perturbed, real)), cell)

    def test_a_duplicated_table_row_is_reported(self) -> None:
        """Control: round J finding 3 -- the last duplicate silently won.

        Round K finding 1: as above, this asserted a property of `Counter` rather
        than that the parser refuses. It now travels the guarded path.
        """
        text = CLASSIFIER.read_text(encoding="utf-8")
        row = ROW.search(text)
        self.assertIsNotNone(row)
        # In place, for the reason given in the duplicated-headline control above.
        doubled = text.replace(row.group(0), row.group(0) + "\n" + row.group(0), 1)
        ast.parse(doubled)
        with self.assertRaises(AssertionError) as caught:
            declared(doubled)
        self.assertIn("more than once", str(caught.exception))
        self.assertIn(row.group(1), str(caught.exception))

    def test_a_docstring_naming_an_unstated_category_is_reported(self) -> None:
        """Control: the accounting invariant, which replaced the sentence parsers.

        Perturbs the docstring text and re-parses it, so the control travels the
        path the invariant actually guards. Injecting the id into the returned
        dict instead passed while the invariant was reading a different file.
        """
        real = measured()
        text = CLASSIFIER.read_text(encoding="utf-8")
        outside = next(c for c in sorted(classify.NAMED_COMPONENTS)
                       if c not in set(declared(text)["rows"]) | FALLBACK_GRANTED)
        self.assertEqual(disagreements(declared(text), real), [], "the tracked docstring is clean")
        anchor = "P10 is two pair-levels above"
        self.assertIn(anchor, text)
        perturbed = text.replace(anchor, f"{outside} is worth a mention. {anchor}", 1)
        problems = disagreements(declared(perturbed), real)
        self.assertTrue(any(p.startswith("the docstring names") for p in problems), problems)

    def test_an_unrecognised_gap_token_is_reported(self) -> None:
        """Control: round I finding 2 -- 'thirty' and '30' were silently dropped."""
        real, stated = measured(), declared()
        victim, _, _ = stated["gaps"][0]
        stated["gaps"] = [(victim, "thirty", "")] + [g for g in stated["gaps"] if g[0] != victim]
        self.assertTrue(any("is neither a word this test knows" in p
                            for p in disagreements(stated, real)))

    def test_a_gap_measured_against_the_floor_it_names(self) -> None:
        """Control: round O finding 1. `GAP` captured no floor referent, so every
        gap sentence was compared to the summed observed gap whatever floor it
        named: `P04 is twelve pair-levels above its constructed floor` passed --
        the true figure there is 20 -- while the true `twenty` claim was refused.

        Three directions, because the repair has three arms: the false constructed
        claim must be caught, the true one accepted, and a constructed referent on
        a row that states no constructed floor refused outright.
        """
        # First the whole path, on the real text, because the arms below take their
        # referent from a dict and cannot see the parse at all. Round P finding 3:
        # the earlier version of this half asserted on `GAP.findall` directly, which
        # tests the regex and not the parser -- so dropping the referent inside
        # `declared()` (`[(c, t, "") for c, t, _ in GAP.findall(text)]`) left all 28
        # tests green and reinstated O-1 on real text. Perturbing the classifier and
        # re-parsing is the shape `test_a_docstring_naming_an_unstated_category_is_
        # reported` uses, and it travels the path the repair actually guards.
        real = measured()
        text = CLASSIFIER.read_text(encoding="utf-8")
        self.assertEqual(disagreements(declared(text), real), [], "the tracked docstring is clean")
        anchor = "P10 is two pair-levels above"
        self.assertIn(anchor, text)
        false_constructed = f"P04 is twelve pair-levels above its constructed floor. {anchor}"
        problems = disagreements(declared(text.replace(anchor, false_constructed, 1)), real)
        self.assertTrue(any(p.startswith("P04: prose says") for p in problems),
                        f"a false constructed-floor claim was accepted on real text: {problems}")

        stated = declared()
        victim = next(c for c, r in stated["rows"].items()
                      if r["constructed"] is not None and real[c]["now"] > r["constructed"])
        built = stated["rows"][victim]["constructed"]
        true_gap = real[victim]["now"] - built
        observed_gap = real[victim]["now"] - real[victim]["floor"]
        self.assertNotEqual(true_gap, observed_gap,
                            "the control needs a row whose two floors differ, or it proves nothing")
        wrong = next(w for w, n in WORDS.items() if n == observed_gap)
        right = next(w for w, n in WORDS.items() if n == true_gap)

        false_claim = dict(stated, gaps=stated["gaps"] + [(victim, wrong, "constructed")])
        self.assertTrue(any(p.startswith(f"{victim}: prose says") for p in disagreements(false_claim, real)),
                        "a false constructed-floor gap was accepted")
        true_claim = dict(stated, gaps=stated["gaps"] + [(victim, right, "constructed")])
        self.assertFalse([p for p in disagreements(true_claim, real) if p.startswith(f"{victim}: prose says")],
                         "the true constructed-floor gap was refused")

        bare = next(c for c, r in stated["rows"].items() if r["constructed"] is None and c in real)
        no_floor = dict(stated, gaps=stated["gaps"] + [(bare, "one", "constructed")])
        self.assertTrue(any("states no constructed floor" in p for p in disagreements(no_floor, real)),
                        "a constructed-floor claim was allowed for a row that has no constructed floor")

    def test_a_missing_gap_is_reported(self) -> None:
        """Control: round I finding 2 -- rewording so GAP matched nothing passed."""
        real, stated = measured(), declared()
        stated["gaps"] = []
        self.assertTrue(any(p.startswith("word-gaps name") for p in disagreements(stated, real)))

    def test_a_gap_for_an_unknown_category_is_reported(self) -> None:
        """Control: round I finding 2 -- an id absent from the measurement was dropped.

        Restored after the test-name diff showed it lost: its branch is live, and
        dropping it repeated the very defect (J-4) this commit exists to repair.
        """
        real, stated = measured(), declared()
        stated["gaps"] = stated["gaps"] + [("P13", "nine", "")]
        self.assertTrue(any("not a category in the corpus" in p
                            for p in disagreements(stated, real)))

    def test_a_table_that_stops_parsing_is_reported(self) -> None:
        """Control: a regex that quietly matches nothing leaves a test that checks nothing.

        Round K findings 1 and 2: this re-implemented the `MINIMUM_ROWS` arm inline
        and raised its own `AssertionError`, so it passed by running its own copy of
        the logic while the real guard could be deleted untouched -- and round J had
        named that branch bare, while the J-4 disposition recorded it as repaired.
        It now calls `declared()` on text with no table at all.
        """
        for pattern, label in ((HEADLINE_TOTAL, "headline total"), (HEADLINE_LIST, "headline list"),
                               (ROW, "table row"), (GAP, "gap")):
            self.assertIsNone(pattern.search("nothing resembling the paragraph here"), label)
        with self.assertRaises(AssertionError) as caught:
            declared('"""nothing resembling the table here"""\n')
        self.assertIn("parsed to 0 rows", str(caught.exception))

    def test_a_category_absent_from_the_table_is_reported(self) -> None:
        """Control: a category with collisions cannot silently drop out."""
        real, stated = measured(), declared()
        victim = next(c for c, r in real.items() if r["now"])
        stated["rows"].pop(victim, None)
        self.assertTrue(any(p.startswith(f"{victim}: ") for p in disagreements(stated, real)))


if __name__ == "__main__":
    unittest.main()
