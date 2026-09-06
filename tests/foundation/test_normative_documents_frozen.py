#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Every NORMATIVE document is frozen, and the spec's arrangement with it.

AC10 round 14 found two HIGHs that are one class seen twice.

**The freeze pinned strings, not the partition.** Rules 12 and 13 froze the
words inside each rule and then the words outside every rule, so text can no
longer be added or removed. But which bytes land in which frozen string is
decided by where the `^## ` section headings sit, and nothing pinned those.
Measured: relocating section 6 to just before R5.1 leaves ALL 25 digests
byte-identical while putting v1's one error condition -- R5.1, R5.1a, R5.2 --
underneath the heading "Known unspecified - reserved feature names" and the
sentence "Per ADR 0009 these are NOT v1 rules". A reader implementing from that
document concludes refusing `unpackClosure#` is optional. `validate.py` refuses
it regardless.

**And the freeze was built for one file.** `docs/policy/JSTG-VERSION-POLICY.md`
opens "Normative for Goal 0003", is this goal's own compatibility-policy
deliverable, and is what AC8 is measured against. It restated R2.4, R2.5 and
R2.6 and was frozen by nothing: three inversions contradicting `features.check`
survived the whole gate. ADR 0009 and GOAL-0003-FREEZE.md were equally open --
the latter defines the vacuous-pass bar every review round leans on.

Four rounds repaired this class at the instance reported and left it open at a
new dimension. So this freezes the SET, derived once and pinned together,
rather than the file that happened to be attacked.
"""
from __future__ import annotations

import hashlib
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

NORMATIVE_DOCS = {
    "docs/spec/JSTG-V1.md": "f63b280db4bba6d7",
    "docs/policy/JSTG-VERSION-POLICY.md": "e31840e39fd0c363",
    "docs/adr/0009-jstg-v1-scope-is-corpus-bounded.md": "58879c10b1c46dc2",
    "docs/testing/GOAL-0003-FREEZE.md": "98efdaf6b06c8292",
}

SECTION_ORDER = (
    "## 1. Document and encoding",
    "## 2. Headers",
    "## 3. Records",
    "## 4. Forms the corpus uses",
    "## 5. The one error condition",
    "## 6. Known unspecified — reserved feature names",
)

RULE_SECTION = {
    "R1.1": SECTION_ORDER[0], "R1.2": SECTION_ORDER[0], "R1.3": SECTION_ORDER[0],
    "R1.4": SECTION_ORDER[0], "R1.5": SECTION_ORDER[0], "R1.6": SECTION_ORDER[0],
    "R2.1": SECTION_ORDER[1], "R2.2": SECTION_ORDER[1], "R2.3": SECTION_ORDER[1],
    "R2.4": SECTION_ORDER[1], "R2.5": SECTION_ORDER[1], "R2.6": SECTION_ORDER[1],
    "R3.1": SECTION_ORDER[2], "R3.2": SECTION_ORDER[2], "R3.3": SECTION_ORDER[2],
    "R3.4": SECTION_ORDER[2], "R3.5": SECTION_ORDER[2],
    "R4.1": SECTION_ORDER[3], "R4.2": SECTION_ORDER[3],
    "R4.4": SECTION_ORDER[3], "R4.3": SECTION_ORDER[3],
    "R5.1": SECTION_ORDER[4], "R5.1a": SECTION_ORDER[4], "R5.2": SECTION_ORDER[4],
}

SPEC = ROOT / "docs/spec/JSTG-V1.md"
RULE = re.compile(r"^\*\*(R\d+\.\d+a?)\b", re.M)
HEAD = re.compile(r"^## .*$", re.M)


class NormativeDocumentTests(unittest.TestCase):
    def test_every_normative_document_is_frozen(self) -> None:
        # Control: an empty table would freeze nothing and pass forever.
        self.assertGreaterEqual(len(NORMATIVE_DOCS), 4)
        stale = []
        for rel, want in sorted(NORMATIVE_DOCS.items()):
            p = ROOT / rel
            self.assertTrue(p.is_file(), f"{rel} is gone; retire or repoint this pin")
            text = " ".join(p.read_text(encoding="utf-8").split())
            self.assertGreater(len(text), 500, f"{rel} is implausibly short")
            got = hashlib.sha256(text.encode("utf-8")).hexdigest()[:16]
            if got != want:
                stale.append(f"{rel}: frozen {want}, now {got}")
        self.assertEqual(
            stale, [],
            "a normative document changed:\n" + "\n".join(stale) +
            "\n\nIf intended, update NORMATIVE_DOCS here and say in the commit "
            "what a reader must now do differently.")

    def test_the_spec_SECTION_ARRANGEMENT_is_frozen(self) -> None:
        """Content freezes do not pin where a rule SITS."""
        text = SPEC.read_text(encoding="utf-8")
        heads = tuple(m.group(0).strip() for m in HEAD.finditer(text))
        self.assertEqual(
            list(heads), list(SECTION_ORDER),
            "the spec's section headings changed in name or order; a heading "
            "move relocates rules under prose that may negate them")

    def test_every_rule_is_still_in_its_own_section(self) -> None:
        """The attack round 14 used: move a heading, not a rule."""
        text = SPEC.read_text(encoding="utf-8")
        heads = [(m.start(), m.group(0).strip()) for m in HEAD.finditer(text)]
        self.assertTrue(heads, "no sections found; the scan is broken")
        found = {}
        for m in RULE.finditer(text):
            prior = [h for pos, h in heads if pos < m.start()]
            found[m.group(1)] = prior[-1] if prior else "(preamble)"
        # Control: a scan that matched no rules would compare two empty maps.
        self.assertEqual(len(found), len(RULE_SECTION),
                         f"found {len(found)} rules, pinned {len(RULE_SECTION)}")
        wrong = [f"{r}: pinned under {RULE_SECTION[r]!r}, now under {s!r}"
                 for r, s in sorted(found.items()) if RULE_SECTION.get(r) != s]
        self.assertEqual(
            wrong, [],
            "a rule moved between sections:\n" + "\n".join(wrong) +
            "\n\nRelocating a section heading does this without changing any "
            "rule's own text, which is how all 25 content digests stayed valid "
            "while v1's error condition sat under 'these are NOT v1 rules'.")


if __name__ == "__main__":
    unittest.main()
