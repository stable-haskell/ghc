#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC1: every normative rule must cite an exercising artifact, and
every form the corpus applies must be specified.

This is the guard against the failure ADR 0009 exists to prevent: a normative
rule that no artifact can falsify. It is checked mechanically rather than by
reading, because eight rounds of Goal 0002 review showed prose claims drift
from the tree.
"""
from __future__ import annotations

import re
import subprocess
import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
ROOT = HERE.parents[2]
SPEC = ROOT / "docs/spec/JSTG-V1.md"
for _p in ("patches/ghc/adapter", "patches/ghc/identity", "patches/ghc/sentinel"):
    sys.path.insert(0, str(ROOT / _p))

#: AC10 round 7, M4. This matched `**Rn.n**` only, so **R5.1a** -- whose
#: heading reads `**R5.1a — SCOPE...**` -- was invisible to the citation
#: check. Round 6 widened the pattern inside two tests and left this one, so
#: one normative rule was never citation-checked. Widened at the source, which
#: is where it should have been.
RULE = re.compile(r"^\*\*(R\d+\.\d+a?)\b", re.M)
#: Citation parenthetical: italic *( ... ).  Period may sit inside or
#: after the closing paren (`*(AC9.)*` vs *(`foo`.)*).
PAREN = re.compile(r"\*\((.*?)\)\.?\*", re.S)
PATH_SHAPE = re.compile(
    r"^(?:[A-Za-z0-9_.-]+/)*[A-Za-z0-9_.-]+\.(?:py|txt|md|hs|java)(?::\d+)?$"
)
IDENT_SHAPE = re.compile(
    r"^[A-Za-z_][A-Za-z0-9_]*(?:\.[A-Za-z_][A-Za-z0-9_]*)?$"
)
SPEC_REL = "docs/spec/JSTG-V1.md"
#: This file names unresolvable tokens in firing controls; those strings
#: must not count as identifier occurrences.
SELF_REL = "patches/ghc/jstg/test_spec_coverage.py"
#: Well below the 23 rules in the spec, well above an empty extract.
MIN_RULES = 20


def _ws(text: str) -> str:
    return re.sub(r"\s+", " ", text)


def _git_ls_files() -> list[str]:
    proc = subprocess.run(
        ["git", "ls-files", "-z"],
        cwd=ROOT,
        capture_output=True,
        check=True,
    )
    return [p.decode("utf-8") for p in proc.stdout.split(b"\0") if p]


def citation_tokens(span: str) -> list[str]:
    """Backticked citations from `*(...).` parentheticals.

    A parenthetical with no backticks is a citation only when the whole
    contents are a path or an identifier. Prose in italics is not a
    citation -- treating it as one made R5.1a's recording note a
    spurious unresolved token.
    """
    tokens: list[str] = []
    for content in PAREN.findall(span):
        ticks = re.findall(r"`([^`]+)`", content)
        if ticks:
            tokens.extend(ticks)
            continue
        bare = content.strip().rstrip(".")
        if PATH_SHAPE.match(bare) or IDENT_SHAPE.match(bare):
            tokens.append(bare)
    return tokens


class CorpusIndex:
    """Tracked sources + pinned corpus dumps, from git ls-files."""

    def __init__(self) -> None:
        self.tracked = _git_ls_files()
        if len(self.tracked) < 100:
            raise AssertionError(
                f"git ls-files returned {len(self.tracked)} paths; "
                "this index would pass having measured nothing"
            )
        self.sources: dict[str, str] = {}
        dumps: list[str] = []
        for rel in self.tracked:
            path = ROOT / rel
            if rel.endswith((".py", ".hs", ".java")) and rel not in {
                SPEC_REL,
                SELF_REL,
            }:
                self.sources[rel] = path.read_text(
                    encoding="utf-8", errors="replace"
                )
            if rel.startswith("patches/ghc/corpus/observed/"):
                dumps.append(path.read_text(encoding="utf-8", errors="replace"))
        self.dump_hay = _ws("\n".join(dumps))
        if not self.dump_hay.strip():
            raise AssertionError(
                "no pinned corpus dumps; fragment citations would "
                "all fail (or all pass) having searched nothing"
            )

    def path_resolves(self, ref: str) -> bool:
        m = re.match(
            r"^(.+\.(?:py|txt|md|hs|java)):(\d+)$", ref
        )
        if m:
            path, line = m.group(1), int(m.group(2))
        else:
            path, line = ref, None
        matches = [
            p for p in self.tracked if p == path or p.endswith("/" + path)
        ]
        if not matches:
            return False
        if line is None:
            return True
        if line < 1:
            return False
        n = len(
            (ROOT / matches[0]).read_text(
                encoding="utf-8", errors="replace"
            ).splitlines()
        )
        return line <= n

    def ident_resolves(self, name: str) -> bool:
        if "." in name:
            mod, attr = name.split(".", 1)
            for rel, text in self.sources.items():
                if name in text:
                    return True
            want = {f"{mod}.py", f"test_{mod}.py"}
            pat = re.compile(
                rf"^\s*(?:def |class )?{re.escape(attr)}\b"
                rf"|^\s*{re.escape(attr)}\s*=",
                re.M,
            )
            for rel, text in self.sources.items():
                if Path(rel).name in want and pat.search(text):
                    return True
            return False
        pat = re.compile(
            rf"^\s*(?:def |class )?{re.escape(name)}\b"
            rf"|^\s*{re.escape(name)}\s*=",
            re.M,
        )
        quoted = f'"{name}"'
        quoted_s = f"'{name}'"
        for text in self.sources.values():
            if pat.search(text) or quoted in text or quoted_s in text:
                return True
        return False

    def fragment_resolves(self, token: str) -> bool:
        return _ws(token) in self.dump_hay

    def resolve(self, token: str) -> bool:
        """A file path must exist; an identifier must occur in tracked
        source; a literal fragment must occur in the pinned corpus
        bundle or a committed dump. Try every kind the token could be.
        """
        if PATH_SHAPE.match(token) and self.path_resolves(token):
            return True
        if IDENT_SHAPE.match(token) and self.ident_resolves(token):
            return True
        if self.fragment_resolves(token):
            return True
        return False


_INDEX: CorpusIndex | None = None


def _index() -> CorpusIndex:
    global _INDEX
    if _INDEX is None:
        _INDEX = CorpusIndex()
    return _INDEX


def unresolved_citations(span: str) -> list[str]:
    """Tokens that do not resolve, or ['<nothing>'] if none were extracted.

    Empty-list-means-fine is the defect: a citation the resolver cannot
    parse used to produce no tokens, and the rule passed.
    """
    tokens = citation_tokens(span)
    if not tokens:
        return ["<nothing>"]
    idx = _index()
    return [t for t in tokens if not idx.resolve(t)]


class SpecCoverageTests(unittest.TestCase):
    def setUp(self) -> None:
        self.text = SPEC.read_text(encoding="utf-8")

    def test_every_rule_cites_an_artifact(self) -> None:
        """A rule with no citation is a rule nothing exercises.

        AC10 round 4 MEDIUM 2, then measured larger: the old resolver's
        path regex produced an empty list for 18 of 23 rules (anything
        that was not a backticked file path ending .py/.txt/.md/.hs),
        and an empty list was treated as fine. A citation it cannot
        resolve is now a failure naming the rule.
        """
        # The span of a rule is up to the NEXT rule or section heading, not a
        # fixed window: a table legitimately separates a rule from its
        # citation, and a fixed window called R4.1 uncited when it is not.
        body = self.text.split("\n")
        starts = [i for i, l in enumerate(body) if RULE.match(l)]
        self.assertGreaterEqual(
            len(starts),
            MIN_RULES,
            f"extracted {len(starts)} rules; floor is {MIN_RULES}. "
            "An extract that matches nothing would pass having "
            "checked nothing",
        )
        uncited = []
        for n, i in enumerate(starts):
            end = starts[n + 1] if n + 1 < len(starts) else len(body)
            span = "\n".join(body[i:end])
            rid = RULE.match(body[i]).group(1)
            bad = unresolved_citations(span)
            if bad:
                uncited.append(f"{rid} (cannot resolve {bad})")
        self.assertEqual(uncited, [], f"rules with no exercising artifact: {uncited}")

    #: The rules v1 defines. AC10 round 6, H3: R5.2 could be demoted out of
    #: the `**Rn.n**` heading form entirely and nothing failed, and a NEW
    #: normative rule could be added with no code at all. Both are edits to
    #: what the reader must implement, so both must be deliberate edits here.
    #: Document order, which is NOT numeric order: R4.4 precedes R4.3 because
    #: R4.4 was added beside the table it belongs to.
    RULE_IDS = (
        "R1.1", "R1.2", "R1.3", "R1.4", "R1.5", "R1.6",
        "R2.1", "R2.2", "R2.3", "R2.4", "R2.5", "R2.6",
        "R3.1", "R3.2", "R3.3", "R3.4", "R3.5",
        "R4.1", "R4.2", "R4.4", "R4.3",
        "R5.1", "R5.1a", "R5.2",
    )

    #: AC10 round 11, HIGH 1. The load-bearing phrase of each rule, pinned to
    #: the rule's OWN span. Round 11 inverted sixteen normative clauses --
    #: R2.4's "MUST be refused" to "MUST be accepted", R5.2's "propagates" to
    #: "is local", R1.5's "MUST preserve" to "MAY drop" -- and every one
    #: SURVIVED the whole gate. The spec could be made to assert the opposite
    #: of what the shipped reader does, silently.
    #:
    #: Three rules (R2.1, R3.5, R4.2) already had this and are left to their
    #: own dedicated tests, which check more than a phrase.
    RULE_PHRASES = {
        "R1.1": ["UTF-8", "LF-terminated", "trailing newline"],
        "R1.2": ["MUST be refused without further interpretation"],
        "R1.3": ["either a HEADER", "or a RECORD"],
        "R1.4": ["IDEMPOTENT and byte-stable", "MUST equal", "byte for byte"],
        "R1.5": ["MUST preserve", "is forbidden"],
        "R1.6": ["exactly one semantic model",
                 "MUST NOT maintain a second representation",
                 "no binary encoding"],
        "R2.2": ["MUST refer to a module in it"],
        "R2.3": ["`module.occ`", "carries NO dot"],
        "R2.4": ["MUST be refused", "not assumed harmless"],
        "R2.5": ["MUST accept it", "MUST NOT interpret it",
                 "MUST name it in its verdict"],
        "R2.6": ["implements NONE", "MUST be refused"],
        "R3.1": ["One per module in `modules` order",
                 "content before the banner is refused, not skipped"],
        "R3.2": ["Sorted."],
        "R3.3": ["cross-module reference", "Sorted."],
        "R3.4": ["ACCEPT", "REFUSE", "form=", "reason=", "source="],
        "R4.1": ["MUST be refused as `unclassified-stg-form`"],
        "R5.1": ["MUST carry", "REFUSE"],
        "R5.2": ["Refusal propagates", "is itself refused"],
    }

    #: AC10 round 12, HIGH. The phrase table below holds WORDS; round 12
    #: inverted 25 clauses across all 24 rules leaving every pinned phrase
    #: intact, and all 25 survived. `assertIn` cannot see an added exception
    #: clause, an inverted sentence that carries no pin, or a phrase that
    #: occurs twice where only one occurrence is flipped.
    #:
    #: A bigger phrase table is the wrong instrument for the property. This
    #: freezes each rule's whitespace-normalised span by digest, so ANY change
    #: to a rule's normative text fails until someone updates the digest here
    #: -- the same "must be a deliberate edit" mechanism RULE_IDS already uses
    #: for headings. A reflow changes the digest too, and that is accepted:
    #: the spec is normative, and editing it should cost a conscious line.
    RULE_DIGESTS = {
        "R1.1": "9bb8ad1ec931b7f6", "R1.2": "10b4c6629883abb1",
        "R1.3": "8186ce4bb26e0125", "R1.4": "9c969a270d8ead33",
        "R1.5": "615732ff92510dff", "R1.6": "552d70a6dff44d62",
        "R2.1": "3dc0f65281690627", "R2.2": "003692bf693cfca6",
        "R2.3": "1ec9b372c9b0c8a6", "R2.4": "1cdeddf566d8282d",
        "R2.5": "f502791d6f1b3441", "R2.6": "e26b775db45ae516",
        "R3.1": "4d3b4e5d1e13b6fd", "R3.2": "7c88b3d1358650cc",
        "R3.3": "ba96f152695ce657", "R3.4": "72267d3a40350487",
        "R3.5": "6258556a4c1b1fd9", "R4.1": "55050ce353aef380",
        "R4.2": "190608a38340a5b7", "R4.4": "a8f70172fad4b04d",
        "R4.3": "fb4f53db7f435bf5", "R5.1": "1af25ab9420e45f6",
        "R5.1a": "b43986957629ddfd", "R5.2": "7c924f6e35242acb",
    }

    #: AC10 round 13, HIGH. Everything OUTSIDE the 24 spans -- preamble,
    #: section bodies, end of file -- was frozen by nothing, and four
    #: meaning-changing edits were made from there while every rule digest
    #: stayed valid. The residue is now one more digest.
    RESIDUE_DIGEST = "e2b1c90e673dd7a0"

    def _rule_bounds(self, text: str | None = None) -> list[tuple[str, int, int]]:
        """(rule id, start, end) over the RAW text, using line anchors.

        AC10 round 13, HIGH. The previous version cut a normalised span at the
        first literal `## 6.` it contained, and applied that to EVERY rule.
        Inserting `## 6.` inside a rule's body therefore truncated that rule's
        digest at the insertion point: measured, R2.4's digest stayed byte
        identical at 1cdeddf566d8282d while 281 characters of new text saying
        an unrecognised header "MUST NOT be refused" sat outside the freeze.

        A span now ends at the next RULE heading or the next `^## ` SECTION
        heading, whichever comes first, both matched at line starts. Neither
        can be forged by inserting prose into a rule body, because a heading
        inside a paragraph is not at a line start after normalisation -- and
        if it IS at a line start, it genuinely ends the rule.

        `text` defaults to the live spec. The truncation guard must pass a
        poisoned document here; computing bounds on `self.text` and slicing
        a different string is how that guard passed with the old cut restored
        (periodic review 928, M3).
        """
        text = self.text if text is None else text
        rules = [(m.group(1), m.start()) for m in re.finditer(RULE, text)]
        sections = [m.start() for m in re.finditer(r"^## ", text, re.M)]
        out = []
        for i, (rid, start) in enumerate(rules):
            nxt = rules[i + 1][1] if i + 1 < len(rules) else len(text)
            sec = min((s for s in sections if s > start), default=len(text))
            out.append((rid, start, min(nxt, sec)))
        return out

    def _normalised_span(self, rule: str) -> str:
        for rid, a, b in self._rule_bounds():
            if rid == rule:
                return " ".join(self.text[a:b].split())
        raise AssertionError(f"rule {rule} not found")

    def _normalised_residue(self) -> str:
        """Everything NOT inside a rule span: preamble, sections, EOF.

        Round 13 measured 1310 of 11524 normalised characters -- 11.4% --
        frozen by nothing, and inverted the whole specification from there:
        a preamble clause making every MUST advisory, a section 6 paragraph
        reversing R2.6, and an appended section narrowing R3.5 to records
        only. Each survived the entire gate.
        """
        text = self.text
        covered = [(a, b) for _, a, b in self._rule_bounds()]
        keep, pos = [], 0
        for a, b in sorted(covered):
            if a > pos:
                keep.append(text[pos:a])
            pos = max(pos, b)
        keep.append(text[pos:])
        return " ".join("".join(keep).split())

    def test_every_rule_text_is_frozen_by_digest(self) -> None:
        """AC10 round 12, HIGH -- pin the claim's TEXT, not chosen words.

        Round 12 established that phrase pins are satisfiable by an inverted
        rule: 25 of 25 inversions it chose itself left every pinned phrase in
        place and passed the whole gate. Weakening by ADDITION is the clearest
        case -- add "unless the value is empty, which is accepted" to R2.6 and
        every pinned phrase is still present.

        A digest per rule removes the choice of what to look at. Changing any
        normative text now fails here, and the author must update the digest
        deliberately, which is the point: a spec that can drift from its
        reference implementation silently is what ADR 0009 exists to prevent.

        This does NOT verify the text still describes the code -- no string
        check can. It makes drift impossible to commit unnoticed, which is a
        strictly weaker and actually achievable property.
        """
        import hashlib
        stale = []
        for rule, want in sorted(self.RULE_DIGESTS.items()):
            got = hashlib.sha256(
                self._normalised_span(rule).encode("utf-8")).hexdigest()[:16]
            if got != want:
                stale.append(f"{rule}: frozen {want}, now {got}")
        self.assertEqual(
            stale, [],
            "a rule's normative text changed:\n" + "\n".join(stale) +
            "\n\nIf the change is intended, update RULE_DIGESTS in this file "
            "and say in the commit what the reader now does differently. If it "
            "is not intended, the spec just drifted from the code.")

    def test_the_text_OUTSIDE_every_rule_is_frozen_too(self) -> None:
        """AC10 round 13, HIGH -- 11.4% of the spec was frozen by nothing.

        The 24 digests cover rule spans. Round 13 measured 1310 of 11524
        normalised characters outside them and inverted the specification from
        there without touching a single rule: a preamble clause saying a reader
        that deviates "remains a conforming v1 reader"; a section 6 paragraph
        reversing R2.6; an appended section narrowing R3.5 to records only,
        undoing exactly what round 8 paid to widen. All four passed the gate.

        A rule's text is not the only place a rule can be rewritten.
        """
        import hashlib
        residue = self._normalised_residue()
        # Control: an empty residue would freeze nothing and pass forever.
        self.assertGreater(len(residue), 400,
                           "the residue is implausibly small; the bounds "
                           "calculation is wrong, not the document")
        got = hashlib.sha256(residue.encode("utf-8")).hexdigest()[:16]
        self.assertEqual(
            got, self.RESIDUE_DIGEST,
            "normative text outside every rule span changed. If intended, "
            "update RESIDUE_DIGEST and say what a reader now does "
            "differently; if not, the spec drifted where nothing was looking.")

    def test_a_rule_span_cannot_be_truncated_by_prose_inside_it(self) -> None:
        """AC10 round 13 -- the bug that made the freeze bypassable.

        The old span end was `span.find("## 6.")` applied to every rule, so a
        `## 6.` written inside a rule body cut that rule's digest short and
        left the remainder unfrozen. Bounds are now line-anchored, so this
        asserts the property directly rather than trusting the rewrite.

        Periodic review 928, M3: the previous version of this test built a
        poisoned document, asserted it differed from `self.text`, and never
        used it again. Bounds were computed on the unmodified spec, then a
        second string was sliced with those offsets, so the assertion held
        by arithmetic even with round 13's cut reinstated. Bounds are now
        computed ON the poisoned text.
        """
        marker = " ## 6. and more."
        poisoned = self.text.replace(
            "An unrecognised header is not assumed harmless.",
            "An unrecognised header is not assumed harmless." + marker, 1)
        self.assertNotEqual(poisoned, self.text, "the probe edited nothing")
        bounds = {rid: (a, b) for rid, a, b in self._rule_bounds(poisoned)}
        self.assertIn("R2.4", bounds)
        a, b = bounds["R2.4"]
        collapsed = " ".join(poisoned[a:b].split())
        self.assertIn("## 6. and more", collapsed,
                      "a mid-paragraph heading was excluded from the span, "
                      "which is how the old cut was bypassed")
        # Review 983, validator finding 2. The assertion above holds by
        # ARITHMETIC even when the bounds are computed on the clean text: the
        # marker sits mid-rule, far from `b`, so the slice contains it while
        # the span ends short. Measured: reverting `text = self.text if text is
        # None else text` to `text = self.text` -- review 928's M3 bug exactly
        # -- SURVIVES the whole suite with only the assertion above.
        #
        # The END is the load-bearing edge, so assert where it lands.
        self.assertTrue(
            poisoned[b:].lstrip().startswith("**R2.5**"),
            "R2.4's span does not end at the next rule. It ends at "
            f"{poisoned[b:b + 60]!r}, which means the span was cut short and "
            "the remainder is unfrozen -- the defect this test is named for, "
            "invisible to a containment check.")

    def test_R5_2_span_does_not_swallow_section_6(self) -> None:
        """Periodic review 928, M5. `_rule_span` ended at the next rule, so
        R5.2's 302-character body was returned as 1134 characters of section 6.
        Phrase pins ran on that leaky span. `_rule_bounds` ends at the next
        `^## ` heading; the reserved-feature table must not be inside R5.2.
        """
        span = self._normalised_span("R5.2")
        self.assertNotIn(
            "hierarchical-modules", span,
            "R5.2's span includes section 6's reserved-feature table; "
            "the leaky next-rule cut is still in use")
        self.assertGreater(len(span), 40, "R5.2's span is implausibly short")

    def test_the_digest_table_covers_every_rule_and_none_it_invented(self) -> None:
        """The table must not shrink, and must not name a rule that is gone.

        Dropping a rule from RULE_DIGESTS would remove its freeze with nothing
        failing -- the exact shape round 12 found in the phrase table's own
        anti-shrink guard, which checked that keys EXIST and never that they
        carry anything.
        """
        self.assertEqual(sorted(self.RULE_DIGESTS), sorted(self.RULE_IDS),
                         "RULE_DIGESTS and RULE_IDS disagree about the rule set")
        for rule, d in sorted(self.RULE_DIGESTS.items()):
            with self.subTest(rule=rule):
                self.assertRegex(d, r"^[0-9a-f]{16}$",
                                 f"{rule}'s digest is not a digest")
                self.assertGreater(
                    len(self._normalised_span(rule)), 60,
                    f"{rule}'s span is implausibly short; a digest over a "
                    "near-empty span would freeze nothing")

    def test_no_phrase_list_is_empty_or_trivial(self) -> None:
        """AC10 round 12, MEDIUM -- the phrase table's own guard checked keys.

        Measured by round 12: `"R2.4": []` survives, and so does `"R2.4":
        ["a"]`. A rule's pin could be emptied with the key left in place, and
        the anti-shrink guard -- which asserts only that every rule appears as
        a KEY -- would not notice. It then confirmed the emptied pin is a real
        fail-open by inverting R2.4 alongside it.
        """
        # AC10 sweep, class 5. This test loops over RULE_PHRASES, so emptying
        # the TABLE made it pass over nothing -- verified: with
        # `RULE_PHRASES = {}` both this and
        # test_every_rule_still_states_what_the_code_does PASS in isolation,
        # and only test_the_phrase_pins_cover_every_rule_not_already_pinned
        # saves the gate. The pair was sound and either half alone was not, so
        # an edit deleting that sibling would have opened the hole in silence.
        # This half no longer depends on the other one being there.
        self.assertEqual(
            sorted(self.RULE_PHRASES), sorted(set(self.RULE_IDS) - {
                "R2.1", "R3.5", "R4.2", "R4.3", "R4.4", "R5.1a"}),
            "RULE_PHRASES no longer covers exactly the non-dedicated rules; "
            "emptying or shrinking it must fail HERE, not only in a sibling")

        for rule, phrases in sorted(self.RULE_PHRASES.items()):
            with self.subTest(rule=rule):
                self.assertTrue(phrases, f"{rule}'s phrase list is empty")
                for phrase in phrases:
                    self.assertGreaterEqual(
                        len(phrase), 4,
                        f"{rule} pins {phrase!r}, which is too short to carry "
                        "a claim")

    def test_every_rule_still_states_what_the_code_does(self) -> None:
        """AC10 round 11, HIGH 1 -- the reverse direction of AC10's mapping.

        `validate.py`'s module header says: "A rule with no check here, or a
        check with no rule there, is a defect: the spec's coverage test holds
        the other direction." Measured at round 11, that was false for sixteen
        of twenty-four rules. Only ~6 constants and ~5 sentences were pinned,
        so the normative text could be inverted -- made to say the OPPOSITE of
        the shipped reader -- with all 269 tests green.

        Code-to-rule was and is held: 48 of 48 fail-open mutations of the
        checks were killed. This is the other direction, and a normative spec
        that can silently contradict its own reference implementation is the
        condition ADR 0009 exists to prevent.

        Each phrase below is load-bearing: inverting the clause removes it.
        """
        for rule, phrases in sorted(self.RULE_PHRASES.items()):
            # Collapse whitespace: the spec is hard-wrapped, so a load-bearing
            # phrase routinely straddles a newline. A REFLOW must not break the
            # pin; an INVERSION must.
            span = self._normalised_span(rule)
            # Control: an empty span would make every assertIn below fail, not
            # pass -- but assert it anyway so a future bounds helper that
            # returns something truthy-but-wrong cannot go unnoticed.
            self.assertGreater(len(span), 40, f"{rule}: span implausibly short")
            for phrase in phrases:
                with self.subTest(rule=rule, phrase=phrase):
                    self.assertIn(
                        phrase, span,
                        f"{rule} no longer states {phrase!r}. Either the code "
                        f"changed and the rule must follow, or the rule was "
                        f"weakened away from what the reader enforces.")

    def test_the_phrase_pins_cover_every_rule_not_already_pinned(self) -> None:
        """The pin table itself must not silently shrink.

        A rule dropped from RULE_PHRASES would remove its pin with nothing
        failing -- the same shape as the gap this closes. The three exempt
        rules have dedicated tests that check more than a phrase.
        """
        dedicated = {"R2.1", "R3.5", "R4.2", "R4.3", "R4.4", "R5.1a"}
        covered = set(self.RULE_PHRASES) | dedicated
        missing = sorted(set(self.RULE_IDS) - covered)
        self.assertEqual(missing, [],
                         "these rules have no phrase pin and no dedicated test")

    def test_R2_1_states_the_two_rules_the_code_enforces(self) -> None:
        """AC10 round 9, M1 -- the sibling of the R3.5 pin, unswept.

        Commit 537a3d29 added normative text to BOTH R3.5 and R2.1 saying what
        the code enforces, and only R3.5 got a test. Measured: deleting either
        of R2.1's two added sentences left all 257 tests green, so
        validate.py's key-uniqueness and non-empty-modules checks enforced two
        rules the spec did not state -- exactly the condition the R3.5 finding
        was raised for.
        """
        span = self._normalised_span("R2.1")
        self.assertIn("MUST appear at most once", span,
                      "validate.py refuses a repeated header key and R2.1 "
                      "does not say so")
        self.assertIn("MUST name at least one module", span,
                      "validate.py refuses an empty modules list and R2.1 "
                      "does not say so")

    def test_R4_2_shapes_are_pinned(self) -> None:
        """AC10 round 7, M5. Changing R4.2's `(# Int# | Char# #)` to
        `(# Word# | Char# #)` survived the whole suite: the rule's normative
        shapes were pinned to nothing.

        The pin is to what R4.2 actually CLAIMS. My first version also required
        every observe.NEEDLES entry to appear in R4.2 or R4.1's table, and it
        failed -- correctly. The sum-con needles `(# _| #)`/`(# |_ #)` are
        PRE-unarise constructor applications, deliberately absent from R4.1
        since the allowlist was narrowed; they witness that unarise ELIMINATES
        them, they are not admitted forms. Asserting otherwise would have
        pinned a relationship that does not exist.
        """
        span = self._normalised_span("R4.2")
        self.assertIn("(# Int# | Char# #)", span,
                      "R4.2's sum shape changed; observe.NEEDLES still "
                      "witnesses the old one")
        self.assertIn("2-tuple", span)
        # the 2-tuple IS an admitted form, so it must be in R4.1's table too
        table = self.text[self.text.index("**R4.1**"):self.text.index("**R4.2**")]
        self.assertIn("`(#,#)`", table,
                      "R4.2 names the 2-tuple as defined but R4.1 does not "
                      "admit it")

    def test_the_rule_set_is_pinned(self) -> None:
        r"""Adding or removing a normative rule is a deliberate edit.

        The widened pattern also fixes something the pin exposed: the module's
        own RULE regex is `^\*\*(Rn.n)\*\*`, which never matched **R5.1a**,
        because that heading reads `**R5.1a — SCOPE...**` and the id is not
        followed by `**`. R5.1a has therefore been absent from every rule
        enumeration in this file, including the citation check -- a normative
        rule that no coverage test has ever seen.
        """
        found = RULE.findall(self.text)
        self.assertEqual(tuple(found), self.RULE_IDS)
        self.assertIn("R5.1a", found)

    def test_spec_constants_match_the_code(self) -> None:
        r"""AC10 round 6, H3 -- AC10's own subject.

        11 of 14 spec mutations survived the whole suite: the magic string,
        the scheme name, R5.1's normative reason, R4.3's "line 0", R4.4's
        `\j`, R2.1's key list. validate.py's header says "A rule with no check
        here, or a check with no rule there, is a defect: the spec's coverage
        test holds the other direction." That claim was false -- the
        code->spec direction is pinned, spec->code was not pinned at all. A
        normative constant the reader does not agree with is a rule nothing
        enforces, however carefully it is written.
        """
        import features
        import validate as _v
        # Scoped to the rule that DEFINES each constant, not the whole
        # document. My first version asserted the value appeared anywhere,
        # and changing R2.3's `module.occ` still passed because the string
        # occurs in R3.2's prose as well -- the identical defect the corpus
        # form test was tightened for, reintroduced two tests later.
        pairs = [
            ("R1.2", features.MAGIC),
            ("R2.3", _v.SCHEME),
            ("R5.1", _v.DENIED_FORM),
            ("R5.1", _v.REFUSAL_REASON),
        ]
        for rule, value in pairs:
            with self.subTest(rule=rule, constant=value):
                span = self._normalised_span(rule)
                self.assertIn(
                    f"`{value}`", span,
                    f"{rule} does not name {value!r}, which the code uses")
        # R2.1's defined key list, read off the rule rather than assumed.
        r21 = self.text[self.text.index("**R2.1**"):self.text.index("**R2.2**")]
        keys = set(re.findall(r"`([a-z]+)`", r21)) & set(features.KNOWN_HEADERS)
        self.assertEqual(
            keys, set(features.KNOWN_HEADERS),
            "R2.1 does not name every key features.KNOWN_HEADERS admits")
        # R4.3's normative line number.
        r43 = self.text[self.text.index("**R4.3**"):]
        r43 = r43[:r43.index("\n\n")]
        self.assertIn("line 0", r43,
                      "R4.3 no longer says line 0, but refuse.py still emits it")
        # R4.4's join-binder marker.
        r44 = self.text[self.text.index("**R4.4**"):]
        self.assertIn("`\\j`", r44[:r44.index("\n\n")])

    def test_every_applied_corpus_form_is_specified(self) -> None:
        """R4.1 must list exactly what the corpus applies -- no more, no less.

        More would be a rule no artifact exercises; less would leave an
        applied form unspecified while claiming corpus coverage.
        """
        import observe
        import refuse
        dumps = ROOT / "patches/ghc/corpus/observed"
        applied = set()
        for mod in refuse.ACCEPT_MODULES + ("C7Reject",):
            applied |= set(refuse.forms_in_dump(
                observe.load_text(refuse.dump_path(dumps, mod))))
        # Scoped to R4.1's table, not the whole document. Checking the whole
        # text passed when word2Int# was deleted from the normative list,
        # because R4.3 mentions it in prose -- a test green for the wrong
        # reason, the third of this session.
        start = self.text.index("**R4.1**")
        end = self.text.index("**R4.2**")
        table = self.text[start:end]
        import re as _re
        listed = set(_re.findall(r"^\| `([^`]+)` \|", table, _re.M))
        self.assertEqual(
            listed, applied,
            "R4.1 must equal the measured corpus BOTH ways; the docstring "
            "said 'no more, no less' while only one direction was looped — "
            "a spurious table entry would have passed (AC10 review, "
            "finding 9)")

    def test_reserved_features_match_the_policy(self) -> None:
        """A reserved feature name must be refused, not silently accepted."""
        import features
        reserved = re.findall(r"^\| `([a-z-]+)` \|", self.text, re.M)
        # AC10 round 4 L3. `>= 6` over 7 rows meant deleting a row SURVIVED --
        # a reserved feature could quietly stop being reserved. The set is
        # pinned; adding one is a deliberate edit here, which is the point.
        self.assertEqual(
            set(reserved),
            {"safepoints", "casts", "ffi", "concurrency", "unboxed-shapes",
             "sized-numerics", "hierarchical-modules"},
            reserved)
        for feat in reserved:
            self.assertNotIn(feat, features.SUPPORTED_FEATURES,
                             f"{feat} is reserved-unspecified but supported")

    def test_allowlist_matches_R4_1_in_both_directions(self) -> None:
        """AC10 round 4, HIGH 4 — the direction nothing checked.

        test_every_applied_corpus_form_is_specified compares R4.1's table to
        the forms the CORPUS applies. It never reads refuse.ALLOW_FORMS, so
        eight allowlist entries with no R4.1 row were invisible to it and the
        classifier ACCEPTed forms R4.1 says MUST be refused. Comparing the two
        sets directly is the missing check; a table-versus-corpus test cannot
        substitute for it, because the corpus is a third thing.
        """
        import refuse
        table = self.text[self.text.index("**R4.1**"):
                          self.text.index("**R4.2**")]
        listed = set(re.findall(r"^\| `([^`]+)` \|", table, re.M))
        # Control: a regex that matched nothing would make both set
        # differences empty and the test green having compared two empty sets.
        self.assertGreaterEqual(len(listed), 8, listed)
        allow, deny = set(refuse.ALLOW_FORMS), set(refuse.DENY_FORMS)
        self.assertTrue(allow, "ALLOW_FORMS is empty")
        self.assertEqual(
            sorted(allow - listed), [],
            "the classifier ADMITS forms R4.1 does not list; R4.1 says a "
            "document applying any other form MUST be refused")
        self.assertEqual(
            sorted(listed - allow - deny), [],
            "R4.1 lists forms the classifier neither allows nor denies")

    def test_validate_ADMITTED_FORMS_matches_R4_1(self) -> None:
        """Review 983, H1 -- validate.py now carries a SECOND copy of R4.1.

        The reader needs the admitted table to reject a refusal citing an
        admitted form, and it cannot import the adapter. Two copies of an
        enumerated set is the drift this tree keeps paying for, so both are
        pinned to the spec and to each other, in both directions.
        """
        import validate
        import refuse
        table = self.text[self.text.index("**R4.1**"):
                          self.text.index("**R4.2**")]
        listed = set(re.findall(r"^\| `([^`]+)` \|", table, re.M))
        self.assertGreaterEqual(len(listed), 8, listed)
        admitted = set(validate.ADMITTED_FORMS)
        self.assertTrue(admitted, "ADMITTED_FORMS is empty")
        self.assertEqual(
            sorted(admitted - listed), [],
            "validate.ADMITTED_FORMS holds forms R4.1 does not list")
        self.assertEqual(
            sorted(admitted ^ set(refuse.ALLOW_FORMS)), [],
            "the reader's admitted table and the classifier's allowlist have "
            "drifted apart")

    def test_R3_5_states_the_prohibition_the_code_enforces(self) -> None:
        """AC10 round 8, L2 and M4.

        This was `assertIn("A path — absolute OR relative", self.text)`: one
        literal sentence, anywhere in the document, while the name claimed a
        universal over rules it never enumerated. A rule permitting a path
        added inside another section would have survived it, and rewording
        R3.5 broke it for a reason unrelated to its subject.

        It now asserts what R3.5's own span says, and that every token class
        the shared LEAKY/LEAK pattern refuses is NAMED there -- the reverse
        direction of AC10's mapping, which validate.py's header claims is
        held and which round 8 found unheld for six behaviours.
        """
        import sys as _sys
        _sys.path.insert(0, str(ROOT / "patches/ghc/jstg"))
        import validate as _v
        span = self._normalised_span("R3.5")
        self.assertIn("MUST NOT carry a path", span)
        for token, why in (("`\\`", "backslash separator"),
                           ("pid", "process id"),
                           ("hostname", "host name"),
                           ("timestamp", "ISO timestamp")):
            with self.subTest(token=why):
                self.assertIn(token, span,
                              f"LEAKY refuses {why} and R3.5 does not name it")
        # and the two surfaces beyond record fields
        self.assertIn("KIND", span)
        self.assertIn("KEY", span)
        # the arm count the rule now describes must match the pattern
        self.assertEqual(len(_v.LEAKY.pattern.split("|")), 6, _v.LEAKY.pattern)


class CitationResolverControls(unittest.TestCase):
    """Firing controls for the class, not the live spec."""

    def test_empty_token_list_is_unresolved(self) -> None:
        """The defect: no extractable citation used to pass."""
        span = "**R9.9** A rule. *(AC9 is a criterion, not an artifact.)*"
        self.assertEqual(unresolved_citations(span), ["<nothing>"])

    def test_unresolvable_path_is_unresolved(self) -> None:
        span = "**R9.9** prose. *(`this-file-does-not-exist-zzq.py`.)*"
        self.assertEqual(
            unresolved_citations(span), ["this-file-does-not-exist-zzq.py"]
        )

    def test_unresolvable_identifier_is_unresolved(self) -> None:
        span = "**R9.9** prose. *(`definitely_not_a_real_symbol_zzq`.)*"
        self.assertEqual(
            unresolved_citations(span), ["definitely_not_a_real_symbol_zzq"]
        )

    def test_equals_in_a_citation_is_not_silently_dropped(self) -> None:
        """`source=C5Unar.hs:0` was outside the old character class, so
        findall returned [] and the rule passed. Whatever this token is,
        it must not vanish."""
        span = "**R9.9** prose. *(`source=no-such-module.hs:0`.)*"
        bad = unresolved_citations(span)
        self.assertEqual(bad, ["source=no-such-module.hs:0"])

    def test_known_path_resolves(self) -> None:
        span = "**R9.9** prose. *(`patches/ghc/jstg/canonical.py`.)*"
        self.assertEqual(unresolved_citations(span), [])

    def test_known_identifier_resolves(self) -> None:
        span = "**R9.9** prose. *(`features.check`.)*"
        self.assertEqual(unresolved_citations(span), [])

    def test_known_fragment_resolves(self) -> None:
        span = "**R9.9** prose. *(`scheme=module.occ`.)*"
        self.assertEqual(unresolved_citations(span), [])



class ReservedFeatureRefusalIsNotVacuousTests(unittest.TestCase):
    """The reserved-name check is vacuous today. Prove the MECHANISM instead.

    Periodic review 819 L6 and periodic review 928 L6 — the same finding, two
    reviews apart, never closed. `test_reserved_features_match_the_policy`
    ends with `assertNotIn(feat, features.SUPPORTED_FEATURES)` over a
    `frozenset()`. Non-membership in the empty set holds for every input, so
    that arm cannot fail while v1 supports nothing.

    It is a legitimate future guard, and repointing it would be an amendment
    to an existing test. So this ADDS what it cannot assert: that the REFUSAL
    MECHANISM works, exercised against a non-empty supported set rather than
    against the empty one shipped.

    R2.6 is what makes the emptiness safe — a reader refuses every `requires`
    value it does not support. This asserts that refusal actually depends on
    membership, so the day `SUPPORTED_FEATURES` gains an entry, the sibling
    check stops being vacuous and starts being load-bearing, and this test
    says which behaviour it will then be pinning.
    """

    def test_the_requires_refusal_DEPENDS_on_the_supported_set(self) -> None:
        import canonical
        import features
        self.assertEqual(
            features.SUPPORTED_FEATURES, frozenset(),
            "SUPPORTED_FEATURES is no longer empty; the sibling check "
            "test_reserved_features_match_the_policy has stopped being "
            "vacuous and should now be read as load-bearing")

        reserved = sorted(re.findall(
            r"^\| `([a-z-]+)` \|",
            (ROOT / "docs/spec/JSTG-V1.md").read_text(encoding="utf-8"), re.M))
        self.assertGreaterEqual(
            len(reserved), 6, f"read implausibly few reserved names: {reserved}")

        probe = reserved[0]
        b = canonical.Bundle(
            magic=features.MAGIC,
            headers=(("kind", "x"), ("modules", "M"), ("requires", probe)),
            records=(("stg", ("M", "a" * 64)),))

        refused = features.check(b)
        self.assertNotEqual(
            refused.status, "ACCEPT",
            f"a requires naming the reserved feature {probe!r} was ACCEPTED "
            "while SUPPORTED_FEATURES is empty; R2.6 is not fail-closed")

        # The mechanism: with the name supported, the refusal must go away.
        # Without this half, a reader that refused EVERY requires -- supported
        # or not -- would satisfy the assertion above and be indistinguishable.
        original = features.SUPPORTED_FEATURES
        try:
            features.SUPPORTED_FEATURES = frozenset({probe})
            accepted = features.check(b)
        finally:
            features.SUPPORTED_FEATURES = original
        self.assertEqual(
            accepted.status, "ACCEPT",
            f"with {probe!r} in SUPPORTED_FEATURES the document is STILL "
            "refused, so the refusal does not depend on membership and the "
            "reserved-name check would stay vacuous even once v1 supports "
            "something")
        self.assertEqual(
            features.SUPPORTED_FEATURES, frozenset(),
            "the probe leaked: SUPPORTED_FEATURES was not restored")


if __name__ == "__main__":
    unittest.main()
