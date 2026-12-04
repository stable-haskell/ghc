# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the digit-suffixed,
ordinal-carrying ``$hofspec`` ``GhostRow`` automatic-selection wave.

Defect: the JSTG optimizer pass ``known-hof-specialize`` synthesizes
fresh top-level bindings named ``base$hofspecN`` AFTER the entry
document is emitted. The recorded plan-target rows therefore carry a
``table1$hofspec0`` row while the entry document binds only ``table1``
(an internal top-level worker, hence carrying ``ord`` exactly as the
frontend emits non-exported binders) at top level. A pre-fix
``NativePlanAuto`` row check (exact top-level membership, plus the
nested-spelling pool that only covers optimizer-*floated* workers)
refuses the whole build at link with
``source-to-jar refused: automatic worker selection refused:
BadRecord (GhostRow (WorkerIdent ... "table1$hofspec0" ...))``.

Fix (general, zero new flags, no worker-name special-casing):
``NativePlanAuto`` admits a recorded row absent from the top-level
identities while its lane is inert (neither ``UniqueAdmitted`` nor
``AmbiguousLanes``) and its ``(name, ns)`` spelling is a
``base$hofspecN`` clone whose base is a top-level document worker in the
same unit and module (``hofSpecBase`` / ``isDerivedHofSpecRow``,
clones-of-clones included). The trailing digit is part of the base
name, never an ordinal to strip: a document binding only ``table``
does not provision ``table1$hofspec0``. A selectable or routing lane
for a non-document worker still refuses ``GhostRow`` fail-closed, as
do malformed tags (no digits, empty base, zero-padded or junk
suffixes), forged bases bound nowhere, and cross-unit forgeries. The
frame lane mirrors the same membership contract.

Failing-first evidence: the current ``NativePlanAutoCheck`` (with the
digit-suffixed ordinal legs below) rebuilt against the pre-fix
``NativePlanAuto`` (live-run vintage, exact-membership check only)
fails exactly the admission legs (the six earlier ``$hofspec`` legs
plus the five new ordinal admission legs:
``ordinal digit-suffixed base scopes out instead of ghost-refusing``,
``ordinal clone plus genuine eligible still selects``,
``two ordinal digit-suffixed clones scope out``,
``multi-digit ordinal hofspec suffix scopes out``,
``ordinal clone decides ordinary through the real pipeline``) while
every fail-closed leg stays green on both versions; with the current
decider all ``199`` + ``21`` checks pass.

Scope (``INV-TEST-001..004``): this triad pins the decider slice --
the ``$hofspec`` contract vectors for digit-suffixed ordinal bases,
the check binaries over the real router, and the fail-closed source
shape. Full end-to-end JAR acceptance stays with the pixel campaign.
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
HOFSPEC_PASS_JAVA = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "opt" / "KnownHofSpecializePass.java"
)
SOURCE_TO_JAR_HS = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
ADMISSION_JAVA = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Admission.java"
CODEGEN_JAVA = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Codegen.java"
JSTG_OPT_JAVA = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "opt" / "JstgOpt.java"
)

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


def hof_spec_base(name: str) -> str | None:
    """Mirror of ``hofSpecBase``: strip one trailing ``$hofspecN``."""
    tag = "$hofspec"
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


def is_derived(row: tuple[str, str, str, str],
               identities: set[tuple[str, str, str, str]],
               fuel: int = 8) -> bool:
    """Mirror of ``isDerivedHofSpecRow`` over (unit, module, name, ns)."""
    unit, modul, name, ns = row
    if ns != "v":
        return False
    while fuel > 0:
        fuel -= 1
        base = hof_spec_base(name)
        if base is None:
            return False
        if (unit, modul, base, "v") in identities:
            return True
        name = base
    return False


BASE_VECTORS: list[tuple[str, str | None]] = [
    ("table1$hofspec0", "table1"),  # the exact live symptom shape
    ("table2$hofspec1", "table2"),  # second digit-suffixed base
    ("table1$hofspec12", "table1"),  # multi-digit sequence
    ("table1$hofspec0$hofspec1", "table1$hofspec0"),  # one suffix stripped
    ("table1$hofspec", None),  # digitless tag
    ("$hofspec0", None),  # empty base
    ("table1$hofspec01", None),  # zero-padded suffix
    ("table1$hofspec0x", None),  # junk suffix
    ("table1", None),  # no tag at all
    ("table", None),  # bare name carries no provenance
    ("$wc", None),  # nested-worker spelling carries no provenance here
    ("a$hofspec0$hofspec", None),  # trailing malformed tag
]


class HofspecPositiveTests(unittest.TestCase):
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
        for marker in ("hofSpecBase", "isDerivedHofSpecRow", "derivedInert"):
            self.assertIn(marker, text,
                          f"positive: the derived-clone scope {marker} is missing")
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("ordinal digit-suffixed base scopes out instead of ghost-refusing",
                    "ordinal clone decides ordinary through the real pipeline",
                    "untyped and typed entries agree on the ordinal document",
                    "two ordinal digit-suffixed clones scope out"):
            self.assertIn(leg, check_text,
                          f"positive: the derived-clone leg {leg!r} is missing")
        ast_text = PLAN_AUTO_AST_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("hofspec ordinal-base inert parity",):
            self.assertIn(leg, ast_text,
                          f"positive: the parity leg {leg!r} is missing")

    def test_clone_naming_agrees_with_compiler_pass(self) -> None:
        if not HOFSPEC_PASS_JAVA.is_file():
            self.skipTest("KnownHofSpecializePass.java not in checkout")
        text = HOFSPEC_PASS_JAVA.read_text(encoding="utf-8")
        self.assertIn('"$hofspec"', text,
                      "positive: the compiler clone tag is gone")
        self.assertIn("freshCloneIdent(hof.bind().binder().id().name())", text,
                      "positive: clones are no longer based on the HOF name")
        # The Haskell splitter must accept every name the Java pass emits,
        # including digit-suffixed bases with no ordinal carried over.
        for seq in ("0", "1", "12", "103"):
            for base in ("table1", "table2"):
                name = f"{base}$hofspec{seq}"
                self.assertEqual(hof_spec_base(name), base,
                                 f"positive: pass-emitted {name} is not admitted")


class HofspecNegativeTests(unittest.TestCase):
    """Negative (-) leg: forged ghosts still refuse fail-closed."""

    def test_ghost_refusals_pinned_in_source(self) -> None:
        text = PLAN_AUTO_HS.read_text(encoding="utf-8")
        self.assertIn("GhostRow (workerOf ident)", text,
                      "negative: the row GhostRow refusal is missing")
        self.assertIn("Left (BadRecord (GhostRow (workerOf ident)))", text,
                      "negative: the frame-lane GhostRow refusal is missing")
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("ordinal selectable clone still ghost-refuses",
                    "ordinal ambiguous clone still ghost-refuses",
                    "bare table without the digit is not the base",
                    "forged ordinal-document base still ghost-refuses"):
            self.assertIn(leg, check_text,
                          f"negative: the fail-closed leg {leg!r} is missing")
        ast_text = PLAN_AUTO_AST_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("hofspec ordinal-base forged parity",):
            self.assertIn(leg, ast_text,
                          f"negative: the parity leg {leg!r} is missing")

    def test_no_target_specific_special_casing(self) -> None:
        text = PLAN_AUTO_HS.read_text(encoding="utf-8")
        for banned in ("arith011", "table1", "table2"):
            self.assertNotIn(banned, text,
                             f"negative: the fix must not name {banned}")
        for path in (PLAN_AUTO_CHECK_HS, PLAN_AUTO_AST_CHECK_HS):
            self.assertNotIn("arith011", path.read_text(encoding="utf-8"),
                             f"negative: {path.name} must not name the live test")

    def test_no_new_cli_flags(self) -> None:
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        flags = set(re.findall(r'"--[a-z][a-z-]*', check_text))
        self.assertEqual(flags, {'"--field-document-only'},
                         f"negative: unexpected CLI flags {flags}")

    def test_forbidden_surfaces_untouched_by_fix(self) -> None:
        for path in (SOURCE_TO_JAR_HS, ADMISSION_JAVA, CODEGEN_JAVA, JSTG_OPT_JAVA):
            if not path.is_file():
                self.skipTest(f"{path.relative_to(ROOT)} not in checkout")
            self.assertNotIn("hofspec", path.read_text(encoding="utf-8"),
                             f"negative: the fix leaked into {path.name}")

    def test_existing_ghost_legs_still_green(self) -> None:
        reason = have_bin(PLAN_AUTO_BIN)
        if reason is not None:
            self.skipTest(reason)
        code, output = run_child([str(PLAN_AUTO_BIN)], CHECK_TIMEOUT_S)
        self.assertEqual(code, 0,
                         f"negative: ghost legs regressed:\n{output}")


class HofspecRegressionTests(unittest.TestCase):
    """Regression leg: the exact ``table1$hofspec0`` defect shape is gone."""

    def test_base_split_vectors(self) -> None:
        for name, base in BASE_VECTORS:
            self.assertEqual(hof_spec_base(name), base,
                             f"regression: split of {name!r} is wrong")

    def test_derived_rule_vectors(self) -> None:
        doc = {("main", "Main", "table1", "v"), ("main", "Main", "table2", "v")}
        self.assertTrue(
            is_derived(("main", "Main", "table1$hofspec0", "v"), doc),
            "regression: the live row is not derived")
        self.assertTrue(
            is_derived(("main", "Main", "table2$hofspec1", "v"), doc),
            "regression: the second digit-suffixed row is not derived")
        self.assertTrue(
            is_derived(("main", "Main", "table1$hofspec0$hofspec1", "v"), doc),
            "regression: the clone-of-clone row is not derived")
        self.assertFalse(
            is_derived(("main", "Main", "evil$hofspec0", "v"), doc),
            "regression: a forged base is admitted")
        self.assertFalse(
            is_derived(("main", "Main", "table1$hofspec0", "v"),
                       {("main", "Main", "table", "v")}),
            "regression: a bare table provisions the digit-suffixed clone")
        self.assertFalse(
            is_derived(("other", "Other", "table1$hofspec0", "v"), doc),
            "regression: a cross-unit forgery is admitted")
        self.assertFalse(
            is_derived(("main", "Main", "table1$hofspec", "v"), doc),
            "regression: a digitless tag is admitted")

    def test_fixture_shape_in_check(self) -> None:
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for marker in ('identity "table1$hofspec0"', 'identity "table1"',
                       "tableBase", "tableClone", "validTableDoc"):
            self.assertIn(marker, check_text,
                          f"regression: the digit-suffixed fixture {marker} is gone")


if __name__ == "__main__":
    unittest.main()
