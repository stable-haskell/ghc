#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AR-6 must be exact name equality. Debt lists and subset checks fail this test.

W1.8 tip a7b91ea4 (and two earlier family tips) replaced
``names == Primops.names()`` with ``file ⊆ Primops`` plus a Primops-only debt
allowlist. Family tips may not do that. The governor serialises ``primops/**``
at integrate; until then AR-6 on master stays exact and RED if Spec and the
inventory files differ.
"""

from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
ABI = ROOT / "jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java"

# Predicates the live method must contain.
REQUIRED = (
    'check("AR-6 names gate: names == Primops.names()"',
    "onlyFile.isEmpty() && onlyPrimops.isEmpty()",
    "for (String n : fromPrimops)",
)

# Patterns that mean the gate was weakened (SP-1).
FORBIDDEN = (
    "file ⊆",
    "Primops-only debt",
    "onlyPrimops.equals",
    "are skipped here",
    "for (String n : fromFile)",
)


def ar6_method(source: str) -> str:
    start = source.find("void implementedNamesMatchPrimops()")
    if start < 0:
        raise AssertionError("implementedNamesMatchPrimops missing")
    nxt = source.find("\n  private static void ", start + 1)
    if nxt < 0:
        raise AssertionError("no method after implementedNamesMatchPrimops")
    return source[start:nxt]


def ar6_violations(method: str) -> list[str]:
    bad: list[str] = []
    for needle in REQUIRED:
        if needle not in method:
            bad.append(f"missing exact-equality predicate: {needle}")
    for needle in FORBIDDEN:
        if needle in method:
            bad.append(f"weakening present: {needle}")
    return bad


class Ar6ExactEqualityTests(unittest.TestCase):
    def test_live_ar6_is_exact_equality(self) -> None:
        method = ar6_method(ABI.read_text(encoding="utf-8"))
        self.assertEqual(ar6_violations(method), [])

    def test_subset_and_debt_list_are_rejected(self) -> None:
        """The W1.8 shape must not pass the guard."""
        weakened = """
        void implementedNamesMatchPrimops() {
          check("AR-6 names gate: file ⊆ Primops (count)", true, "");
          check("AR-6 names gate: Primops-only debt is W1.8 spark# (or empty)",
              onlyPrimops.isEmpty() || onlyPrimops.equals(sparkDebt), "");
          for (String n : fromFile) {
          }
        }
        """
        violations = ar6_violations(weakened)
        self.assertTrue(any("file ⊆" in v for v in violations), violations)
        self.assertTrue(any("Primops-only debt" in v for v in violations), violations)
        self.assertTrue(any("onlyPrimops.equals" in v for v in violations), violations)
        self.assertTrue(any("fromFile" in v for v in violations), violations)
        self.assertTrue(any("missing exact-equality" in v for v in violations), violations)


if __name__ == "__main__":
    unittest.main()
