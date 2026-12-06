# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the ``$lifted``
``GhostRow`` automatic-selection wave (Pixel ``w156``).

Defect: lambda-lifting synthesizes fresh top-level bindings named
``base$liftedN`` AFTER the entry document is emitted (or floats a nested
binder ``base`` passed into the nested pool). The recorded plan-target
rows therefore carry a ``go$lifted1`` row (``CopySmallArray.hs``) and a
``ds$lifted1`` row (``T9340.hs``) while the entry document binds ``go``
resp. ``ds`` only in a nested position. A pre-fix ``NativePlanAuto`` row
check (exact top-level membership, plus the nested-spelling pool that only
covers the floated spelling itself and the ``$hofspec``-only provenance)
refuses the whole build at link with
``source-to-jar refused: automatic worker selection refused:
BadRecord (GhostRow (WorkerIdent ... "go$lifted1" ...))``.

Fix (general, zero new flags, no worker-name special-casing):
``NativePlanAuto`` admits a recorded row absent from the top-level
identities while its lane is inert (neither ``UniqueAdmitted`` nor
``AmbiguousLanes``) and its ``(name, ns)`` spelling is a ``base$liftedN``
clone whose base is a top-level document worker in the same unit and
module or a nested binder spelling with a document-local unit and module
(``liftedBase`` / ``isDerivedLiftedRow``, chained ``$lifted``/``$hofspec``
suffixes in either order included; see
Note [Derived $lifted worker provenance]). The trailing digit is part of
the base name, never an ordinal to strip. A selectable or routing lane
for a non-document worker still refuses ``GhostRow`` fail-closed, as do
malformed tags (no digits, empty base, zero-padded or junk suffixes),
forged bases bound nowhere, nested-spelling mismatches, and cross-unit
forgeries. The frame lane mirrors the same membership contract.

Failing-first evidence: the pre-fix contract mirror below (exact
top-level membership plus nested spelling plus ``$hofspec``-only
provenance, no ``$lifted`` rule) refuses exactly the live admission legs
(``go$lifted1`` and ``ds$lifted1`` over nested bases, top-level bases,
and chained suffixes) while every fail-closed leg stays refused on both
contracts; with the current decider all ``21`` check-binary legs plus the
``5`` typed parity legs pass and both live rows scope out.

Scope (``INV-TEST-001..004``): this triad pins the decider slice --
the ``$lifted`` contract vectors for top-level, nested, and chained
bases, the check binaries over the real router, and the fail-closed
source shape. Full end-to-end JAR acceptance stays with the pixel
campaign.
"""

from __future__ import annotations

import os
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PLAN_AUTO_HS = ROOT / "native-hs" / "plan" / "NativePlanAuto.hs"
PLAN_AUTO_CHECK_HS = ROOT / "native-hs" / "plan" / "NativePlanAutoCheck.hs"
PLAN_AUTO_AST_CHECK_HS = ROOT / "native-hs" / "plan" / "NativePlanAutoAstCheck.hs"
SOURCE_TO_JAR_HS = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
JSTG_DIR = ROOT / "native-hs" / "jstg"
CODEGEN_DIR = ROOT / "native-hs" / "codegen"

BUILD = ROOT / ".build"
PLAN_AUTO_BIN = BUILD / "native-cli" / "bin" / "plan-auto-check"
PLAN_AUTO_AST_BIN = BUILD / "native-cli" / "bin" / "plan-auto-ast-check"

CHECK_TIMEOUT_S = 600


def run_child(argv: list[str], timeout_s: int) -> tuple[int, str]:
    """Run a child process, capturing combined text output."""
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(ROOT),
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def have_bin(path: Path) -> str | None:
    """None when the check binary is built here, else a skip reason."""
    if not (path.is_file()):
        return f"check binary not built here ({path.relative_to(ROOT)})"
    if not os.access(path, os.X_OK):
        return f"check binary not executable ({path.relative_to(ROOT)})"
    return None


def canonical_nat(text: str) -> bool:
    """Mirror of ``canonicalNat`` in ``NativePlanAuto.hs`` (ASCII only)."""
    if not text or any(not ("0" <= c <= "9") for c in text):
        return False
    if text == "0":
        return True
    if text[0] == "0" or len(text) > 10:
        return False
    return len(text) < 10 or text <= "2147483647"


def base_of(name: str, tag: str) -> str | None:
    """Mirror of ``hofSpecBase`` / ``liftedBase``: strip one trailing tag."""
    splits = [
        (name[:i], name[i + len(tag):])
        for i in range(len(name) - len(tag) + 1)
        if name[i:i + len(tag)] == tag
    ]
    if not splits:
        return None
    base, suffix = splits[-1]
    if not base or not canonical_nat(suffix):
        return None
    return base


def hof_spec_base(name: str) -> str | None:
    """Mirror of ``hofSpecBase``."""
    return base_of(name, "$hofspec")


def lifted_base(name: str) -> str | None:
    """Mirror of ``liftedBase``."""
    return base_of(name, "$lifted")


def strip_suffix(name: str) -> tuple[bool, str] | None:
    """Mirror of ``stripDerivedSuffix``: ``$hofspec`` first, then ``$lifted``."""
    base = hof_spec_base(name)
    if base is not None:
        return (False, base)
    base = lifted_base(name)
    if base is not None:
        return (True, base)
    return None


def is_derived_lifted(row: tuple[str, str, str, str],
                      identities: set[tuple[str, str, str, str]],
                      nested: set[tuple[str, str]],
                      fuel: int = 8) -> bool:
    """Mirror of ``isDerivedLiftedRow`` over (unit, module, name, ns)."""
    unit, modul, name, ns = row
    if ns != "v":
        return False
    # The document-local gate: the nested pool carries no unit/module,
    # so a nested base only counts inside a bound unit/module.
    if not any(u == unit and m == modul for (u, m, _, _) in identities):
        return False
    while fuel > 0:
        fuel -= 1
        stripped = strip_suffix(name)
        if stripped is None:
            return False
        is_lifted, base = stripped
        if is_lifted:
            if (unit, modul, base, "v") in identities or (base, "v") in nested:
                return True
        elif (unit, modul, base, "v") in identities:
            return True
        name = base
    return False


def is_derived_prefix(row: tuple[str, str, str, str],
                      identities: set[tuple[str, str, str, str]],
                      nested: set[tuple[str, str]]) -> bool:
    """Mirror of the pre-fix contract: no ``$lifted`` rule.

    Exact top-level membership, the nested-spelling pool (the floated
    spelling itself, never its ``$lifted`` clone), or ``$hofspec``-only
    provenance with a top-level base.
    """
    unit, modul, name, ns = row
    if (unit, modul, name, ns) in identities:
        return True
    if (name, ns) in nested:
        return True
    fuel, probe = 8, name
    while fuel > 0:
        fuel -= 1
        base = hof_spec_base(probe)
        if base is None:
            return False
        if (unit, modul, base, "v") in identities:
            return True
        probe = base
    return False


BASE_VECTORS: list[tuple[str, str | None]] = [
    ("go$lifted1", "go"),  # the exact CopySmallArray live symptom shape
    ("ds$lifted1", "ds"),  # the exact T9340 live symptom shape
    ("go$lifted12", "go"),  # multi-digit sequence
    ("go$lifted0$lifted1", "go$lifted0"),  # clone of a clone: one suffix stripped
    ("go$hofspec0$lifted1", "go$hofspec0"),  # trailing sibling tag strips here
    ("go$lifted0$hofspec1", None),  # cross-tag chains resolve in the derived rule, not here
    ("a$lifted0$hofspec1", None),  # cross-tag chains resolve in the derived rule, not here
    ("go$lifted", None),  # digitless tag
    ("$lifted1", None),  # empty base
    ("go$lifted01", None),  # zero-padded suffix
    ("go$lifted1x", None),  # junk suffix
    ("go", None),  # bare name carries no provenance
    ("go$hofspec1", None),  # the sibling tag does not strip here
    ("$wc", None),  # nested-worker spelling carries no provenance here
    ("a$lifted0$lifted", None),  # trailing malformed tag
]


class LiftedPositiveTests(unittest.TestCase):
    """Positive (+) leg: derived clones decide ordinary, binaries green."""

    def test_check_binaries_pass(self) -> None:
        for binary in (PLAN_AUTO_BIN, PLAN_AUTO_AST_BIN):
            reason = have_bin(binary)
            if reason is not None:
                self.skipTest(reason)
            code, output = run_child([str(binary)], CHECK_TIMEOUT_S)
            self.assertEqual(code, 0, f"positive: {binary.name} refused:\n{output}")
            self.assertIn("checks passed", output,
                          f"positive: {binary.name} printed no pass line:\n{output}")

    def test_derived_scope_mechanism_pinned(self) -> None:
        text = PLAN_AUTO_HS.read_text(encoding="utf-8")
        for marker in ("liftedBase", "isDerivedLiftedRow", "derivedInert",
                       "Note [Derived $lifted worker provenance]"):
            self.assertIn(marker, text,
                          f"positive: the derived-clone scope {marker} is missing")
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("lifted top-level base scopes out instead of ghost-refusing",
                    "lifted nested base scopes out instead of ghost-refusing",
                    "lifted clone decides ordinary through the real pipeline",
                    "lifted nested clone decides ordinary through the real pipeline",
                    "untyped and typed entries agree on the lifted document",
                    "chained nested-base lifted-hofspec scopes out"):
            self.assertIn(leg, check_text,
                          f"positive: the derived-clone leg {leg!r} is missing")
        ast_text = PLAN_AUTO_AST_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("lifted inert parity",
                    "lifted nested-base parity",
                    "lifted chained parity"):
            self.assertIn(leg, ast_text,
                          f"positive: the parity leg {leg!r} is missing")

    def test_splitter_accepts_live_shapes(self) -> None:
        # The Haskell splitter must accept every lambda-lifted name shape,
        # including the exact live rows and multi-digit sequences.
        for seq in ("0", "1", "12", "103"):
            for base in ("go", "ds"):
                name = f"{base}$lifted{seq}"
                self.assertEqual(lifted_base(name), base,
                                 f"positive: live shape {name} is not admitted")


class LiftedNegativeTests(unittest.TestCase):
    """Negative (-) leg: forged ghosts still refuse fail-closed."""

    def test_ghost_refusals_pinned_in_source(self) -> None:
        text = PLAN_AUTO_HS.read_text(encoding="utf-8")
        self.assertIn("GhostRow (workerOf ident)", text,
                      "negative: the row GhostRow refusal is missing")
        self.assertIn("Left (BadRecord (GhostRow (workerOf ident)))", text,
                      "negative: the frame-lane GhostRow refusal is missing")
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("lifted selectable clone still ghost-refuses",
                    "lifted ambiguous clone still ghost-refuses",
                    "lifted nested-spelling mismatch still ghost-refuses",
                    "cross-unit lifted forgery still ghost-refuses",
                    "forged lifted base still ghost-refuses"):
            self.assertIn(leg, check_text,
                          f"negative: the fail-closed leg {leg!r} is missing")
        ast_text = PLAN_AUTO_AST_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("lifted forged parity",
                    "lifted digitless parity"):
            self.assertIn(leg, ast_text,
                          f"negative: the parity leg {leg!r} is missing")

    def test_no_target_specific_special_casing(self) -> None:
        text = PLAN_AUTO_HS.read_text(encoding="utf-8")
        for banned in ("CopySmallArray", "T9340", "go$lifted1", "ds$lifted1"):
            self.assertNotIn(banned, text,
                             f"negative: the fix must not name {banned}")
        for path in (PLAN_AUTO_CHECK_HS, PLAN_AUTO_AST_CHECK_HS):
            for banned in ("CopySmallArray", "T9340"):
                self.assertNotIn(banned, path.read_text(encoding="utf-8"),
                                 f"negative: {path.name} must not name {banned}")

    def test_no_new_cli_flags(self) -> None:
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        flags = set(re.findall(r'"--[a-z][a-z-]*', check_text))
        self.assertEqual(flags, {'"--field-document-only'},
                         f"negative: unexpected CLI flags {flags}")

    def test_forbidden_surfaces_untouched_by_fix(self) -> None:
        if SOURCE_TO_JAR_HS.is_file():
            self.assertNotIn("$lifted", SOURCE_TO_JAR_HS.read_text(encoding="utf-8"),
                             "negative: the fix leaked into the driver")
        else:
            self.skipTest(f"{SOURCE_TO_JAR_HS.relative_to(ROOT)} not in checkout")
        for surface in (JSTG_DIR, CODEGEN_DIR):
            if not surface.is_dir():
                self.skipTest(f"{surface.relative_to(ROOT)} not in checkout")
            for path in sorted(surface.rglob("*.hs")):
                self.assertNotIn("$lifted", path.read_text(encoding="utf-8"),
                                 f"negative: the fix leaked into {path.name}")

    def test_existing_ghost_legs_still_green(self) -> None:
        reason = have_bin(PLAN_AUTO_BIN)
        if reason is not None:
            self.skipTest(reason)
        code, output = run_child([str(PLAN_AUTO_BIN)], CHECK_TIMEOUT_S)
        self.assertEqual(code, 0,
                         f"negative: ghost legs regressed:\n{output}")


class LiftedRegressionTests(unittest.TestCase):
    """Regression leg: the exact ``go$lifted1`` / ``ds$lifted1`` defect is gone."""

    def test_base_split_vectors(self) -> None:
        for name, base in BASE_VECTORS:
            self.assertEqual(lifted_base(name), base,
                             f"regression: split of {name!r} is wrong")

    def test_prefix_contract_refuses_live_rows(self) -> None:
        # Failing-first evidence: the pre-fix contract (no ``$lifted``
        # rule) refuses both live rows while the current rule admits them.
        doc_top = {("main", "Main", "go", "v"),
                   ("main", "Main", "ds", "v"),
                   ("main", "Main", "main", "v")}
        doc_nested = {("main", "Main", "main", "v")}
        nested = {("go", "v"), ("ds", "v")}
        for row in (("main", "Main", "go$lifted1", "v"),
                    ("main", "Main", "ds$lifted1", "v")):
            self.assertFalse(
                is_derived_prefix(row, doc_top, set()),
                f"regression: pre-fix contract already admits {row[2]}")
            self.assertFalse(
                is_derived_prefix(row, doc_nested, nested),
                f"regression: pre-fix contract already admits nested {row[2]}")
            self.assertTrue(
                is_derived_lifted(row, doc_nested, nested),
                f"regression: the live row {row[2]} is not derived")

    def test_derived_rule_vectors(self) -> None:
        doc_top = {("main", "Main", "go", "v"),
                   ("main", "Main", "ds", "v")}
        doc_nested = {("main", "Main", "main", "v")}
        nested = {("go", "v"), ("ds", "v")}
        self.assertTrue(
            is_derived_lifted(("main", "Main", "go$lifted1", "v"),
                              doc_top, set()),
            "regression: the top-level-base row is not derived")
        self.assertTrue(
            is_derived_lifted(("main", "Main", "ds$lifted1", "v"),
                              doc_nested, nested),
            "regression: the nested-base row is not derived")
        self.assertTrue(
            is_derived_lifted(("main", "Main", "go$lifted0$hofspec1", "v"),
                              doc_nested, nested),
            "regression: the chained row is not derived")
        self.assertTrue(
            is_derived_lifted(("main", "Main", "go$hofspec0$lifted1", "v"),
                              doc_top, set()),
            "regression: the reverse-chained row is not derived")
        self.assertFalse(
            is_derived_lifted(("main", "Main", "evil$lifted0", "v"),
                              doc_top, nested),
            "regression: a forged base is admitted")
        self.assertFalse(
            is_derived_lifted(("main", "Main", "go$lifted1", "v"),
                              {("main", "Main", "main", "v")}, {("$wc", "v")}),
            "regression: a nested-spelling mismatch is admitted")
        self.assertFalse(
            is_derived_lifted(("other", "Other", "go$lifted1", "v"),
                              doc_top, nested),
            "regression: a cross-unit forgery is admitted")
        self.assertFalse(
            is_derived_lifted(("main", "Main", "go$lifted", "v"),
                              doc_top, nested),
            "regression: a digitless tag is admitted")
        self.assertFalse(
            is_derived_lifted(("main", "Main", "go$lifted1", "f"),
                              doc_top, nested),
            "regression: a non-value namespace is admitted")

    def test_fixture_shape_in_check(self) -> None:
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for marker in ('identity "go$lifted1"', 'identity "ds$lifted1"',
                       "nestedGoDoc", "validNestedGoDoc", "liftedChecks",
                       "legLiftedNested"):
            path = PLAN_AUTO_AST_CHECK_HS if marker == "legLiftedNested" else PLAN_AUTO_CHECK_HS
            self.assertIn(marker, path.read_text(encoding="utf-8"),
                          f"regression: the live fixture {marker} is gone")


if __name__ == "__main__":
    unittest.main()
