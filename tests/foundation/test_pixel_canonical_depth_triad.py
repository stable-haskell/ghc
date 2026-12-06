#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the pixel canonical-depth P0 fix.

Live defect (job-1222 ``graal-8aec83822-normal`` ``numrun014(normal)``)::

    Compiling numrun014.hs
    source-to-jar refused: canonical: Uncovered
    "canonical container depth/token bound exceeded"

Root cause (see Note [Sequential statement chains and container
depth] in ``native-hs/jstg/CanonicalValidate.hs``): the canonical
preflight counted simultaneously-open JSON containers, and one
sequential IO statement lowers to a nested STG case costing ~3
containers (case object, alts array, alt object). The flat
172-statement ``do`` block of GHC testsuite
``numeric/should_run/numrun014.hs`` (164 ``print`` + 8 ``putStrLn``)
therefore nests ~520 deep: valid pinned-frontend output, not an
attack. The old 512 bound refused it; the revised 2048 bound admits
~680 such statements while fuel (65536 opens+commas) and text (1MiB)
caps stay unchanged (per-container width is 32768 commas since the
w156 width fix; see Note [Canonical validation bounds] in
``native-hs/jstg/CanonicalValidate.hs``).

* regression: a numrun014-shape 172-statement canonical chain nests
  above the old 512 bound (so the old gate refused it) and inside
  the new 2048 bound (so the fixed gate admits it); the refusal
  needle itself is byte-identical, so over-cap inputs still report
  the same diagnostic;
* positive (``+``): real committed corpus docs and deep-but-valid
  synthetic chains validate under the mirrored preflight; the
  depth-596 VecStructLaneEntry peak fits the new depth bound (its
  independent fuel/text overages still refuse through the unchanged
  caps); and all three depth gates agree on 2048
  (``CanonicalValidate`` == ``Jstg.Ast`` default envelope ==
  ``driver.Json.MAX_DOCUMENT_DEPTH``);
* negative (``-``): beyond-cap nests (2049/3000/100000), unclosed
  deep docs, over-width containers (past the 32768-comma width cap),
  and over-length texts still refuse deterministically with the
  exact historical needles -- never ``Pass``, never silent
  truncation.

No new flags, no ``benchmarks/suite`` changes, no numrun014
special-casing (INV-QUAL-006/008): the bound is general and the
evidence is shape-based, never benchmark-name-based.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CANONICAL_VALIDATE = ROOT / "native-hs/jstg/CanonicalValidate.hs"
AST_HS = ROOT / "native-hs/jstg/Jstg/Ast.hs"
DRIVER_JSON = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/Json.java"
E2E_LIFECYCLE = ROOT / "tests/e2e/test_native_pinned_lifecycle_pipeline.py"

# The exact historical refusal needle. The fix must not rename it:
# over-cap inputs still report this byte-identical diagnostic.
NEEDLE = "canonical container depth/token bound exceeded"
WIDTH_NEEDLE = "canonical container width/token bound exceeded"
TEXT_NEEDLE = "canonical text length bound exceeded"

# Live shape: upstream GHC testsuite numeric/should_run/numrun014.hs
# carries 164 `print (...)` + 8 `putStrLn` sequential statements in
# one flat `do` block (verified against the pinned 9.14 tree).
NUMRUN014_STATEMENTS = 172

# Revised bounds (each asserted verbatim against its owning source).
# WIDTH tracks the w156 canonical-width fix (32768 commas; see
# tests/foundation/test_pixel_w156_canon_width_triad.py and
# Note [Canonical validation bounds] in CanonicalValidate.hs).
NEW_DEPTH = 2048
OLD_DEPTH = 512
FUEL = 65536
WIDTH = 32768
TEXT_CAP = 1048576


def _lex_stats(text: str) -> tuple[int, int, int]:
    """Mirror the preflight counter: (max_depth, fuel, max_width).

    Faithful to ``CanonicalValidate.preflight``: counts ``[``/``{``
    opens and commas outside strings, tracking per-container comma
    counts. Whitespace/text-length/scalar rules are out of scope here
    (the triad docs are ASCII, single-line, in-cap by construction).
    """
    depth = max_depth = fuel = 0
    width_stack: list[int] = []
    max_width = 0
    instr = False
    escape = False
    for char in text:
        if instr:
            if escape:
                escape = False
            elif char == "\\":
                escape = True
            elif char == '"':
                instr = False
            continue
        if char == '"':
            instr = True
        elif char in "[{":
            depth += 1
            fuel += 1
            max_depth = max(max_depth, depth)
            width_stack.append(0)
        elif char in "]}":
            depth -= 1
            width_stack.pop()
        elif char == ",":
            fuel += 1
            width_stack[-1] += 1
            max_width = max(max_width, width_stack[-1])
    return max_depth, fuel, max_width


def _preflight(text: str) -> tuple[str, str]:
    """Mirror ``CanonicalValidate.preflight`` verdicts.

    Returns ("pass"|"fail"|"uncovered", reason). Only the bound
    refusals are modeled; malformed docs are classified by shape
    (unbalanced closes) as "fail", matching the real gate's
    fail-closed behavior on corrupt input.
    """
    if len(text) > TEXT_CAP:
        return ("uncovered", TEXT_NEEDLE)
    depth = 0
    fuel = FUEL
    widths: list[int] = []
    instr = False
    escape = False
    for char in text:
        if instr:
            if escape:
                escape = False
            elif char == "\\":
                escape = True
            elif char == '"':
                instr = False
            continue
        if char == '"':
            instr = True
        elif char in "[{":
            if fuel <= 0 or depth >= NEW_DEPTH:
                return ("uncovered", NEEDLE)
            fuel -= 1
            depth += 1
            widths.append(0)
        elif char in "]}":
            if not widths:
                return ("fail", "mismatched container delimiter")
            widths.pop()
            depth -= 1
        elif char == ",":
            if not widths:
                return ("fail", "comma outside container")
            if fuel <= 0 or widths[-1] >= WIDTH:
                return ("uncovered", WIDTH_NEEDLE)
            fuel -= 1
            widths[-1] += 1
    if instr:
        return ("fail", "unterminated string")
    if widths:
        return ("fail", "unclosed container")
    return ("pass", "")


def _var(name: str, order: int = 0) -> str:
    return ('{"entity":"binding","name":"%s","ns":"v","ord":%d}'
            % (name, order))


def _case_chain(statements: int, leaf: str = "0") -> str:
    """One nested STG-case level per sequential statement.

    Keys are in Unicode code-point order at every object, so the
    document is fully canonical (a real ``validateCanonical`` run
    reaches ``Pass``, not merely preflight admission). Per level:
    case object -> alts array -> alt object holding the rest, i.e.
    ~3 containers per statement (see the Note).
    """
    scrut = ('{"args":[],"e":"app","fun":%s}' % _var("n"))
    binder = '{"id":%s,"reps":[]}' % _var("entry_sat")
    doc = leaf
    for _ in range(statements):
        doc = ('{"alts":[{"rhs":%s}],"binder":%s,"e":"case","scrut":%s}'
               % (doc, binder, scrut))
    return doc


def _arith_chain(operations: int, leaf: str = "0") -> str:
    """One nested primop level per chained arithmetic operation."""
    doc = leaf
    for _ in range(operations):
        doc = ('{"args":[%s,%s],"e":"op","op":{"k":"primop","name":"+#"}}'
               % (_var("x"), doc))
    return doc


class PixelCanonicalDepthRegression(unittest.TestCase):
    """The exact live failure shape now passes; the needle is stable."""

    def test_numrun014_shape_inside_new_bound(self) -> None:
        """172 chained statements nest above 512 and within 2048."""
        doc = _case_chain(NUMRUN014_STATEMENTS)
        depth, fuel, _ = _lex_stats(doc)
        self.assertGreater(depth, OLD_DEPTH,
                           "model no longer reproduces the live refusal")
        self.assertLessEqual(depth, NEW_DEPTH)
        self.assertLess(fuel, FUEL)
        verdict, reason = _preflight(doc)
        self.assertEqual((verdict, reason), ("pass", ""))

    def test_old_bound_refused_this_shape(self) -> None:
        """The same document exceeds the retired 512 bound."""
        doc = _case_chain(NUMRUN014_STATEMENTS)
        depth, _, _ = _lex_stats(doc)
        self.assertGreater(depth, OLD_DEPTH)
        self.assertIn("old 512 bound", CANONICAL_VALIDATE.read_text(),
                      "the Note must record the retired bound it replaces")

    def test_refusal_needle_byte_stable(self) -> None:
        """Over-cap inputs report the exact historical diagnostic."""
        source = CANONICAL_VALIDATE.read_text()
        self.assertIn('Uncovered "%s"' % NEEDLE, source)
        lifecycle = E2E_LIFECYCLE.read_text(encoding="utf-8")
        self.assertIn('REFUSAL_NEEDLE = "%s"' % NEEDLE, lifecycle)


class PixelCanonicalDepthPositive(unittest.TestCase):
    """Valid deep-but-real structures validate under the new bound."""

    def test_real_corpus_docs_admitted(self) -> None:
        """Committed real JSTG docs pass the mirrored preflight."""
        corpus = [
            "tests/e2e/fixtures/upstream-arith001/Main.jstg.json",
            "tests/e2e/fixtures/upstream-T7689/T7689.jstg.json",
            "tests/ecosystem-closure/Control.Concurrent.STM.TQueue.jstg.json",
        ]
        for rel in corpus:
            path = ROOT / rel
            self.assertTrue(path.is_file(), f"corpus moved: {rel}")
            verdict, reason = _preflight(path.read_text(encoding="utf-8"))
            self.assertEqual((verdict, reason), ("pass", ""), rel)

    def test_vecstruct_depth_peak_covered_other_caps_hold(self) -> None:
        """The depth-596 VecStruct peak fits 2048; fuel/text still bite.

        ``VecStructLaneEntry-O0`` is a primops-lane corpus doc (not a
        pixel-lane input): its depth 596 exercises the old-bound gap
        the fix closes, while its independent fuel/text overages keep
        refusing through the unchanged caps -- exactly the retained
        hard-cap behavior this slice must preserve.
        """
        path = (ROOT / "tests/primops/fixtures/vecstruct"
                / "VecStructLaneEntry-O0.jstg.json")
        self.assertTrue(path.is_file(), f"corpus moved: {path}")
        text = path.read_text(encoding="utf-8")
        depth, fuel, _ = _lex_stats(text)
        self.assertGreater(depth, OLD_DEPTH)
        self.assertLess(depth, NEW_DEPTH)
        self.assertGreater(len(text), TEXT_CAP)
        self.assertGreater(fuel, FUEL)
        self.assertEqual(_preflight(text), ("uncovered", TEXT_NEEDLE))

    def test_deep_arithmetic_chain_admitted(self) -> None:
        """300 chained primops nest above 512 and within 2048."""
        doc = _arith_chain(300)
        depth, fuel, _ = _lex_stats(doc)
        self.assertGreater(depth, OLD_DEPTH)
        self.assertLessEqual(depth, NEW_DEPTH)
        self.assertLess(fuel, FUEL)
        self.assertEqual(_preflight(doc), ("pass", ""))

    def test_exact_new_boundary_admitted(self) -> None:
        """Depth exactly 2048 is the last admitted nesting."""
        doc = "[" * NEW_DEPTH + "]" * NEW_DEPTH
        depth, _, _ = _lex_stats(doc)
        self.assertEqual(depth, NEW_DEPTH)
        self.assertEqual(_preflight(doc), ("pass", ""))

    def test_all_three_depth_gates_agree(self) -> None:
        """Native preflight, AST envelope, and Java reader share 2048."""
        self.assertIn("length frames >= %d" % NEW_DEPTH,
                      CANONICAL_VALIDATE.read_text())
        envelope = re.search(r"envMaxDepth = (\d+)",
                             AST_HS.read_text())
        self.assertIsNotNone(envelope)
        assert envelope is not None
        self.assertEqual(int(envelope.group(1)), NEW_DEPTH)
        java = DRIVER_JSON.read_text()
        match = re.search(r"MAX_DOCUMENT_DEPTH = (\d+);", java)
        self.assertIsNotNone(match)
        assert match is not None
        self.assertEqual(int(match.group(1)), NEW_DEPTH)

    def test_other_caps_unchanged(self) -> None:
        """Fuel, width, and text caps are not widened by this fix."""
        source = CANONICAL_VALIDATE.read_text()
        self.assertIn("scan %d" % FUEL, source)
        self.assertIn("count >= %d" % WIDTH, source)
        self.assertIn("take %d" % (TEXT_CAP + 1), source)


class PixelCanonicalDepthNegative(unittest.TestCase):
    """Beyond-cap and corrupt inputs still refuse deterministically."""

    def test_beyond_cap_nests_refused_with_needle(self) -> None:
        """2049/3000/100000-deep nests are Uncovered, never Pass."""
        for depth in (NEW_DEPTH + 1, 3000, 100000):
            with self.subTest(depth=depth):
                doc = "[" * depth + "]" * depth
                self.assertLess(len(doc), TEXT_CAP,
                                "text cap must not shadow the depth bound")
                self.assertEqual(_preflight(doc), ("uncovered", NEEDLE))

    def test_unclosed_deep_doc_fails_closed(self) -> None:
        """A truncated deep chain is Fail, not Uncovered and not Pass."""
        doc = "[" * 600 + "0" + "]" * 599
        verdict, _ = _preflight(doc)
        self.assertEqual(verdict, "fail")

    def test_over_width_container_refused(self) -> None:
        """32769 commas in one container trips the width cap."""
        doc = "[" + ",".join(["0"] * 32770) + "]"
        self.assertEqual(_preflight(doc), ("uncovered", WIDTH_NEEDLE))

    def test_over_length_text_refused(self) -> None:
        """1MiB+1 text trips the retained text cap, not the depth cap."""
        doc = '"' + "a" * (TEXT_CAP - 1) + '"'
        self.assertEqual(_preflight(doc), ("uncovered", TEXT_NEEDLE))

    def test_hard_cap_source_pins(self) -> None:
        """The Haskell gate keeps a finite depth bound (fail-closed)."""
        source = CANONICAL_VALIDATE.read_text()
        match = re.search(r"length frames >= (\d+)", source)
        self.assertIsNotNone(match)
        assert match is not None
        bound = int(match.group(1))
        self.assertLess(bound, 100000,
                        "depth bound must stay a hard finite cap")
        self.assertGreater(bound, OLD_DEPTH)


if __name__ == "__main__":
    unittest.main()
