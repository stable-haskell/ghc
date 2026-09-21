# SPDX-License-Identifier: Apache-2.0
"""Goal status must agree across state, goal files, and INDEX.

`state/goal-state.json` is machine-readable truth; `goals/NNNN-*.md` headers
and `goals/INDEX.md` are what a human reads. Nothing kept them in sync, so
on 2026-09-03 Goal 0020 was `complete` in state while its own header and the
INDEX still said `active`, and Goal 0001 was `ready` in state while INDEX
said `blocked` -- the two sources of truth disagreed about whether the goal
just closed was closed. Found by adversarial review, not by a gate.
"""
from __future__ import annotations

import json
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
STATE = ROOT / "state" / "goal-state.json"
INDEX = ROOT / "goals" / "INDEX.md"
HEADER = re.compile(r"^- \*\*Status:\*\*\s*(\S+)", re.M)
ORACLE_STATUS = re.compile(r"^\*\*Status:\s*(.+?)\.?\*\*", re.M)
HANDOFF = ROOT / "handoff"

#: A handoff document asserting what a goal's state IS.
#:
#: 2026-09-06 periodic whole-tree review. This module checked state against the
#: goal headers and INDEX, and nothing under handoff/. So
#: handoff/goal-0001/PENDING-OPERATOR-DECISION.md asserted "state/goal-state.json
#: is UNTOUCHED. Goal 0001 is still `active`" long after state recorded it
#: `complete` with active_goal 0002 -- the SAME defect this file was written
#: for, in a directory it did not read.
#:
#: The instance was marked stale by hand. This is the class.
#:
#: Finding M3 of the same review: the first pattern only matched the literal
#: phrasing "Goal NNNN is still X". "Goal 0003 remains blocked" contradicting
#: goal-state.json passed clean. Cover is/remains/stays and an optional
#: "still". A SUPERSEDED marker anywhere in the file used to exempt every
#: claim; it now applies only to the paragraph that contains the claim.
#: Periodic review 928 / decision §6. This captured whatever word followed
#: "is", so "Goal 0001 is a ...", "is the", "is marked", "is not" and
#: "is unblocked" were all read as status claims. Measured across every tracked
#: .md outside handoff/ and oracle/: 8 hits, of which roughly none were
#: contradictions. Only the four real statuses are captured now, which removes
#: that class outright rather than filtering it afterwards.
HANDOFF_CLAIM = re.compile(
    r"Goal\s+(\d{4})\s+(?:is|remains|stays)\s+(?:still\s+)?"
    r"`?(complete|active|blocked|ready)`?\b",
    re.I,
)
#: A claim guarded by a condition is not an assertion about the present.
#: "Goal 0001 stays blocked UNTIL 0020 completes" and "the mission is complete
#: ONLY WHEN Goal 0019 is complete" are both true statements about the future
#: that the old pattern read as present-tense contradictions.
CONDITIONAL = re.compile(
    r"\b(?:until|only\s+when|only\s+after|once|as\s+soon\s+as|"
    r"provided\s+that|unless)\b", re.I)
#: An assertion the author has explicitly retired stays legal.
STALE_MARK = re.compile(r"STALE AS OF|SUPERSEDED|no longer true", re.I)

# Fixture state: 0001 complete, 0002/0003 active. Used only by the class
# tests below; the live handoff walk still reads goal-state.json.
_FIXTURE_STATE = {"0001": "complete", "0002": "active", "0003": "active"}


def _paragraphs(text: str) -> list[str]:
    """Markdown paragraphs: blocks separated by a blank line."""
    return re.split(r"\r?\n[ \t]*\r?\n", text)


def _offending_handoff_claims(
    text: str, by_id: dict[str, str]
) -> list[tuple[str, str, str]]:
    """(goal, claimed, actual) for claims that contradict state and whose
    own paragraph has no stale marker.
    """
    offenders: list[tuple[str, str, str]] = []
    for para in _paragraphs(text):
        stale = bool(STALE_MARK.search(para))
        for m in HANDOFF_CLAIM.finditer(para):
            # The sentence, not the paragraph: a conditional three sentences
            # away says nothing about this claim.
            starts = para.rfind(".", 0, m.start()) + 1
            ends = para.find(".", m.end())
            sentence = para[starts:ends if ends != -1 else len(para)]
            if CONDITIONAL.search(sentence):
                continue
            goal, claimed = m.group(1), m.group(2).lower()
            actual = (by_id.get(goal) or "").lower()
            if actual and claimed != actual and not stale:
                offenders.append((goal, claimed, actual))
    return offenders



def _claim_documents() -> list[Path]:
    """Every tracked Markdown document that could carry a goal-status claim.

    Tracked, so an untracked scratch file cannot redden the gate. `oracle/` is
    excluded for the reason it is excluded everywhere here: it is captured
    EVIDENCE, and a record of what was once true is not a claim about now.
    """
    out = subprocess.run(
        ["git", "ls-files", "-z", "--", "*.md"], cwd=str(ROOT),
        capture_output=True, text=True, check=True).stdout
    paths = [q for q in out.split("\0") if q]
    if len(paths) < 20:
        raise AssertionError(
            f"found only {len(paths)} tracked .md files; a sweep over an "
            "almost-empty set passes while reading nothing")
    return [ROOT / q for q in paths if not q.startswith("oracle/")]


class GoalStatusConsistencyTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.state = json.loads(STATE.read_text(encoding="utf-8"))
        cls.index = INDEX.read_text(encoding="utf-8")

    def test_handoff_claims_match_state_or_are_marked_stale(self) -> None:
        """A handoff doc may not silently contradict goal-state.json.

        Either its claim agrees with state, or the paragraph that contains
        the claim carries an explicit stale marker. A handoff that asserts
        the opposite of state, with nothing reading it, is how the 0001
        decision document came to say "still active" while state said
        complete.
        """
        if not HANDOFF.is_dir():
            self.skipTest("no handoff/ tree")
        by_id = {g["id"]: g.get("status") for g in self.state["goals"]}
        offenders = []
        # Decision §4. The walk covered handoff/ alone -- 3 documents, 1
        # matched claim, and that claim stale-marked, so it evaluated ZERO
        # non-exempt claims and asserted an empty list over an empty set. This
        # file's own comment says the defect it was written for appeared "in a
        # directory it did not read".
        #
        # Widening was blocked by §6: the old pattern captured whatever word
        # followed "is", so a wider walk raised 8 findings of which roughly
        # none were real. With the pattern narrowed to actual statuses and
        # conditionals excluded, the same sweep raises 2, both genuine and now
        # stale-marked. Measured before widening, not after.
        for doc in sorted(_claim_documents()):
            text = doc.read_text(encoding="utf-8")
            for goal, claimed, actual in _offending_handoff_claims(text, by_id):
                offenders.append(
                    f"{doc.relative_to(ROOT)}: claims goal {goal} is "
                    f"{claimed!r}, state says {actual!r}, no stale marker")
        self.assertEqual(offenders, [], "\n".join(offenders))

    def test_original_is_still_phrasing_still_fires(self) -> None:
        """The phrasing the first pattern covered must keep firing."""
        text = "Goal 0001 is still `active`\n"
        self.assertEqual(
            _offending_handoff_claims(text, _FIXTURE_STATE),
            [("0001", "active", "complete")],
        )

    def test_is_without_still_is_a_claim(self) -> None:
        text = "Goal 0003 is blocked.\n"
        self.assertEqual(
            _offending_handoff_claims(text, _FIXTURE_STATE),
            [("0003", "blocked", "active")],
        )

    def test_remains_without_still_is_a_claim(self) -> None:
        """The M3 instance: 'remains blocked' used to pass clean."""
        text = "Goal 0003 remains blocked.\n"
        self.assertEqual(
            _offending_handoff_claims(text, _FIXTURE_STATE),
            [("0003", "blocked", "active")],
        )

    def test_stays_without_still_is_a_claim(self) -> None:
        text = "Goal 0003 stays blocked.\n"
        self.assertEqual(
            _offending_handoff_claims(text, _FIXTURE_STATE),
            [("0003", "blocked", "active")],
        )

    def test_remains_still_is_a_claim(self) -> None:
        text = "Goal 0003 remains still blocked.\n"
        self.assertEqual(
            _offending_handoff_claims(text, _FIXTURE_STATE),
            [("0003", "blocked", "active")],
        )

    def test_stays_still_is_a_claim(self) -> None:
        text = "Goal 0003 stays still blocked.\n"
        self.assertEqual(
            _offending_handoff_claims(text, _FIXTURE_STATE),
            [("0003", "blocked", "active")],
        )

    def test_paragraph_stale_mark_exempts_only_that_paragraph(self) -> None:
        """SUPERSEDED in one paragraph must not exempt an unrelated claim.

        The middle paragraph is the retired 0001 claim; the first and
        last contradict state and must still fire.
        """
        text = (
            "Goal 0003 remains blocked.\n"
            "\n"
            "SUPERSEDED. Goal 0001 is still `active`.\n"
            "\n"
            "Goal 0002 stays blocked.\n"
        )
        got = _offending_handoff_claims(text, _FIXTURE_STATE)
        self.assertEqual(
            got,
            [
                ("0003", "blocked", "active"),
                ("0002", "blocked", "active"),
            ],
        )
        self.assertNotIn(("0001", "active", "complete"), got)

    def test_goal_file_headers_match_state(self) -> None:
        mismatches = []
        for g in self.state["goals"]:
            gf = ROOT / g["goal_file"]
            if not gf.is_file():
                mismatches.append(f"{g['id']}: missing {g['goal_file']}")
                continue
            m = HEADER.search(gf.read_text(encoding="utf-8"))
            if not m:
                mismatches.append(f"{g['id']}: no Status header")
            elif m.group(1) != g["status"]:
                mismatches.append(
                    f"{g['id']}: header {m.group(1)!r} != state {g['status']!r}"
                )
        self.assertEqual(mismatches, [], "goal file headers disagree with state")

    def test_index_rows_match_state(self) -> None:
        mismatches = []
        for g in self.state["goals"]:
            stem = Path(g["goal_file"]).name
            row = next(
                (ln for ln in self.index.splitlines() if f"({stem})" in ln or f"./{stem}" in ln),
                None,
            )
            if row is None:
                mismatches.append(f"{g['id']}: no INDEX row")
                continue
            cells = [c.strip() for c in row.split("|")]
            if g["status"] not in cells:
                mismatches.append(f"{g['id']}: INDEX row lacks state status {g['status']!r}")
        self.assertEqual(mismatches, [], "INDEX rows disagree with state")

    def test_oracle_ac_status_matches_state(self) -> None:
        """oracle/NNNN/AC-STATUS.md status lines must agree with goal-state (G1-1)."""
        mismatches = []
        for g in self.state["goals"]:
            ac = ROOT / "oracle" / g["id"] / "AC-STATUS.md"
            if not ac.is_file():
                continue
            m = ORACLE_STATUS.search(ac.read_text(encoding="utf-8"))
            if not m:
                continue  # legacy AC-STATUS formats omit **Status:** (G1-1 scope)
            raw = m.group(1).strip()
            if raw.upper().startswith("VOID"):
                expected = "active"
            elif raw.upper().startswith("ACTIVE"):
                expected = "active"
            elif raw.upper().startswith("COMPLETE"):
                expected = "complete"
            else:
                mismatches.append(f"{g['id']}: unmapped oracle status {raw!r}")
                continue
            if g["status"] != expected:
                mismatches.append(
                    f"{g['id']}: oracle AC-STATUS implies {expected!r}, "
                    f"state has {g['status']!r}"
                )
        self.assertEqual(mismatches, [], "oracle AC-STATUS disagrees with state")

    def test_active_parallel_with_records_interface_freeze(self) -> None:
        """ADR 0014: active-on-active deps need parallel_with + freeze ref (G1-2)."""
        by_id = {g["id"]: g for g in self.state["goals"]}
        active_ids = {g["id"] for g in self.state["goals"] if g["status"] == "active"}
        mismatches = []
        for g in self.state["goals"]:
            if g["status"] != "active":
                continue
            for dep in g.get("depends_on", []):
                if by_id.get(dep, {}).get("status") != "active":
                    continue
                if dep not in (g.get("parallel_with") or []):
                    mismatches.append(
                        f"{g['id']}: depends on active {dep} without parallel_with"
                    )
                if not g.get("interface_freeze_ref"):
                    mismatches.append(
                        f"{g['id']}: depends on active {dep} without interface_freeze_ref"
                    )
        self.assertEqual(mismatches, [], "parallel active goals lack freeze metadata")


if __name__ == "__main__":
    unittest.main()
