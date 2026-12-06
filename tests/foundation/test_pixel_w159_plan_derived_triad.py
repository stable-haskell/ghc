# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the GHC derived-worker
``GhostRow`` automatic-selection wave (Pixel ``w159``).

Defect: GHC's worker/wrapper split, SpecConstr/SPECIALIZE cloning, and
class instance-method elaboration synthesize fresh top-level bindings
(``$wgo``, ``callA_$sspecLoop``, ``$fEqTQueue_$c==``) AFTER the entry
document is emitted, while join points (``$j``, ``$j1``, ...) sit nested
under ``let-no-escape``. The recorded plan-target rows therefore carry a
``$w``-prefixed worker row, a ``_$s``/``_$c`` infix clone row, or a
top-level join row while the entry document binds only the anchor (or
only a nested spelling). A pre-fix ``NativePlanAuto`` row check (exact
top-level membership, plus the nested-spelling pool and the
``$hofspec``/``$lifted``-only provenance) refuses the whole build at
link with
``source-to-jar refused: automatic worker selection refused:
BadRecord (GhostRow (WorkerIdent ... "$wgo" ...))``.

Fix (general, zero new flags, no worker-name special-casing):
``NativePlanAuto`` admits a recorded row absent from the top-level
identities while its lane is inert (neither ``UniqueAdmitted`` nor
``AmbiguousLanes``) and its name strips to a verified top-level anchor
in the same unit and module through ``$w`` prefix, ``_$s``/``_$c``
infix, ``$hofspecN``/``$liftedN`` suffix layers in any order, with fuel
(``workerBase`` / ``specCloneAnchor`` / ``isDerivedGhcWorkerRow``; see
Note [Derived GHC worker provenance]). Only a ``$lifted`` layer may
anchor at a nested binder spelling. Join points need no new rule: the
exact-spelling nested pool already scopes an inert join row out. A
selectable or routing lane for a non-document worker still refuses
``GhostRow`` fail-closed, as do malformed layers (bare ``$w``, empty
anchor or rest, forged anchors bound nowhere, infix ``$w``) and
cross-unit forgeries. The frame lane mirrors the same membership
contract.

Failing-first evidence: the pre-fix contract mirror below (exact
top-level membership plus nested spelling plus ``$hofspec``/``$lifted``
provenance, no ``$w``/``_$s``/``_$c`` rule) refuses exactly the live
admission legs (``$w`` workers, ``_$s``/``_$c`` clones, chained layers,
nested joins) while every fail-closed leg stays refused on both
contracts; with the current decider all check-binary legs plus the
typed parity legs pass and the live rows scope out.

Scope (``INV-TEST-001..004``): this triad pins the decider slice --
the derived-worker contract vectors for worker/spec/method anchors,
chained layers and joins, the check binaries over the real router, and
the fail-closed source shape. Full end-to-end JAR acceptance stays with
the pixel campaign.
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


def worker_base(name: str) -> str | None:
    """Mirror of ``workerBase``: position-zero ``$w`` prefix only."""
    if name.startswith("$w") and len(name) > 2:
        return name[2:]
    return None


def spec_clone_anchor(name: str) -> tuple[str, str] | None:
    """Mirror of ``specCloneAnchor``: rightmost ``_$s`` / ``_$c`` infix."""
    tags = ("_$s", "_$c")
    splits = [
        (name[:i], name[i + 3:])
        for i in range(len(name) - 3 + 1)
        if name[i:i + 3] in tags
    ]
    if not splits:
        return None
    anchor, rest = splits[-1]
    if not anchor or not rest:
        return None
    return (anchor, rest)


def strip_layer(name: str) -> tuple[bool, str] | None:
    """Mirror of ``stripDerivedLayer``: suffixes first, then ``$w``, infix."""
    base = hof_spec_base(name)
    if base is not None:
        return (False, base)
    base = lifted_base(name)
    if base is not None:
        return (True, base)
    base = worker_base(name)
    if base is not None:
        return (False, base)
    anchored = spec_clone_anchor(name)
    if anchored is not None:
        return (False, anchored[0])
    return None


def is_derived_ghc_worker(row: tuple[str, str, str, str],
                          identities: set[tuple[str, str, str, str]],
                          nested: set[tuple[str, str]],
                          fuel: int = 8) -> bool:
    """Mirror of ``isDerivedGhcWorkerRow`` over (unit, module, name, ns)."""
    unit, modul, name, ns = row
    if ns != "v":
        return False
    # The document-local gate: the nested pool carries no unit/module,
    # so a nested base only counts inside a bound unit/module.
    if not any(u == unit and m == modul for (u, m, _, _) in identities):
        return False
    while fuel > 0:
        fuel -= 1
        stripped = strip_layer(name)
        if stripped is None:
            return False
        is_lifted, inner = stripped
        if is_lifted:
            if (unit, modul, inner, "v") in identities or (inner, "v") in nested:
                return True
        elif (unit, modul, inner, "v") in identities:
            return True
        name = inner
    return False


def is_derived_prefix(row: tuple[str, str, str, str],
                      identities: set[tuple[str, str, str, str]],
                      nested: set[tuple[str, str]]) -> bool:
    """Mirror of the pre-fix contract: no ``$w`` / ``_$s`` / ``_$c`` rule.

    Exact top-level membership, the nested-spelling pool, or
    ``$hofspec``/``$lifted``-only provenance with a top-level (resp.
    nested-allowed) base.
    """
    unit, modul, name, ns = row
    if (unit, modul, name, ns) in identities:
        return True
    if (name, ns) in nested:
        return True
    fuel, probe = 8, name
    while fuel > 0:
        fuel -= 1
        stripped = base_of(probe, "$hofspec")
        nested_ok = False
        if stripped is None:
            stripped = base_of(probe, "$lifted")
            nested_ok = True
        if stripped is None:
            return False
        if (unit, modul, stripped, "v") in identities:
            return True
        if nested_ok and (stripped, "v") in nested:
            return True
        probe = stripped
    return False


WORKER_VECTORS: list[tuple[str, str | None]] = [
    ("$wloop", "loop"),  # worker/wrapper prefix strips to the wrapper
    ("$wgo", "go"),  # the exact live STG worker shape
    ("$wreadTQueue", "readTQueue"),  # the live TQueue worker shape
    ("$wwMinInt8X16", "wMinInt8X16"),  # doubled prefix strips one layer
    ("$w", None),  # bare prefix
    ("$Wloop", None),  # constructor wrappers are not workers
    ("a$wb", None),  # infix $w confers no provenance
    ("loop", None),  # bare name carries no provenance
]


SPEC_VECTORS: list[tuple[str, tuple[str, str] | None]] = [
    (("callA_$sspecLoop", ("callA", "specLoop"))),  # the live SpecConstr shape
    (("$fEqTQueue_$c==", ("$fEqTQueue", "=="))),  # the live TQueue method shape
    (("$fEqTQueue_$c/=", ("$fEqTQueue", "/="))),  # symbolic method rest
    (("callA_$s", None)),  # empty rest
    (("_$sfoo", None)),  # empty anchor
    (("_$cfoo", None)),  # empty anchor
    (("callA", None)),  # bare name carries no provenance
]


class DerivedPositiveTests(unittest.TestCase):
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
        for marker in ("workerBase", "specCloneAnchor", "isDerivedGhcWorkerRow",
                       "derivedInert",
                       "Note [Derived GHC worker provenance]"):
            self.assertIn(marker, text,
                          f"positive: the derived-clone scope {marker} is missing")
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("worker wrapper scopes out instead of ghost-refusing",
                    "specconstr clone scopes out on its caller anchor",
                    "instance-method clone scopes out on its dfun anchor",
                    "chained worker-hofspec scopes out",
                    "chained lifted-spec scopes out",
                    "nested join spelling scopes out instead of ghost-refusing",
                    "worker clone decides ordinary through the real pipeline",
                    "untyped and typed entries agree on the worker document"):
            self.assertIn(leg, check_text,
                          f"positive: the derived-clone leg {leg!r} is missing")
        ast_text = PLAN_AUTO_AST_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("worker wrapper inert parity",
                    "specconstr caller-anchor parity",
                    "instance-method dfun-anchor parity",
                    "join nested parity"):
            self.assertIn(leg, ast_text,
                          f"positive: the parity leg {leg!r} is missing")

    def test_splitter_accepts_live_shapes(self) -> None:
        # The Haskell stripper must accept every GHC worker shape,
        # including the exact live rows.
        for name, base in WORKER_VECTORS:
            if base is not None:
                self.assertEqual(worker_base(name), base,
                                 f"positive: live shape {name} is not admitted")
        for name, anchored in SPEC_VECTORS:
            if anchored is not None:
                self.assertEqual(spec_clone_anchor(name), anchored,
                                 f"positive: live shape {name} is not admitted")
        for name in ("$wgo", "$wreadTQueue", "$wwMinInt8X16"):
            self.assertIsNotNone(worker_base(name),
                                 f"positive: STG worker {name} is not admitted")


class DerivedNegativeTests(unittest.TestCase):
    """Negative (-) leg: forged ghosts still refuse fail-closed."""

    def test_ghost_refusals_pinned_in_source(self) -> None:
        text = PLAN_AUTO_HS.read_text(encoding="utf-8")
        self.assertIn("GhostRow (workerOf ident)", text,
                      "negative: the row GhostRow refusal is missing")
        self.assertIn("Left (BadRecord (GhostRow (workerOf ident)))", text,
                      "negative: the frame-lane GhostRow refusal is missing")
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("worker selectable clone still ghost-refuses",
                    "worker ambiguous clone still ghost-refuses",
                    "specconstr selectable clone still ghost-refuses",
                    "instance-method selectable clone still ghost-refuses",
                    "forged worker anchor still ghost-refuses",
                    "bare worker prefix still ghost-refuses",
                    "infix dollar-w confers no provenance",
                    "empty spec anchor still ghost-refuses",
                    "empty spec rest still ghost-refuses",
                    "cross-unit worker forgery still ghost-refuses",
                    "join selectable lane still ghost-refuses"):
            self.assertIn(leg, check_text,
                          f"negative: the fail-closed leg {leg!r} is missing")
        ast_text = PLAN_AUTO_AST_CHECK_HS.read_text(encoding="utf-8")
        self.assertIn("worker forged parity", ast_text,
                      "negative: the parity leg 'worker forged parity' is missing")

    def test_no_target_specific_special_casing(self) -> None:
        text = PLAN_AUTO_HS.read_text(encoding="utf-8")
        for banned in ("TQueue", "VecFma", "CopySmallArray", "T9340"):
            self.assertNotIn(banned, text,
                             f"negative: the fix must not name {banned}")
        for path in (PLAN_AUTO_CHECK_HS, PLAN_AUTO_AST_CHECK_HS):
            for banned in ("TQueue", "VecFma", "CopySmallArray", "T9340"):
                self.assertNotIn(banned, path.read_text(encoding="utf-8"),
                                 f"negative: {path.name} must not name {banned}")

    def test_no_new_cli_flags(self) -> None:
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        flags = set(re.findall(r'"--[a-z][a-z-]*', check_text))
        self.assertEqual(flags, {'"--field-document-only'},
                         f"negative: unexpected CLI flags {flags}")

    def test_forbidden_surfaces_untouched_by_fix(self) -> None:
        if SOURCE_TO_JAR_HS.is_file():
            driver_text = SOURCE_TO_JAR_HS.read_text(encoding="utf-8")
            for marker in ("workerBase", "specCloneAnchor",
                           "isDerivedGhcWorkerRow"):
                self.assertNotIn(marker, driver_text,
                                 "negative: the fix leaked into the driver")
        else:
            self.skipTest(f"{SOURCE_TO_JAR_HS.relative_to(ROOT)} not in checkout")
        for surface in (JSTG_DIR, CODEGEN_DIR):
            if not surface.is_dir():
                continue
            for path in sorted(surface.rglob("*.hs")):
                body = path.read_text(encoding="utf-8")
                for marker in ("workerBase", "specCloneAnchor",
                               "isDerivedGhcWorkerRow",
                               "Derived GHC worker provenance"):
                    self.assertNotIn(marker, body,
                                     f"negative: the fix leaked into {path.name}")

    def test_existing_ghost_legs_still_green(self) -> None:
        reason = have_bin(PLAN_AUTO_BIN)
        if reason is not None:
            self.skipTest(reason)
        code, output = run_child([str(PLAN_AUTO_BIN)], CHECK_TIMEOUT_S)
        self.assertEqual(code, 0,
                         f"negative: ghost legs regressed:\n{output}")


class DerivedRegressionTests(unittest.TestCase):
    """Regression leg: the exact derived-worker defect is gone."""

    def test_base_split_vectors(self) -> None:
        for name, base in WORKER_VECTORS:
            self.assertEqual(worker_base(name), base,
                             f"regression: worker split of {name!r} is wrong")
        for name, anchored in SPEC_VECTORS:
            self.assertEqual(spec_clone_anchor(name), anchored,
                             f"regression: spec split of {name!r} is wrong")

    def test_prefix_contract_refuses_live_rows(self) -> None:
        # Failing-first evidence: the pre-fix contract (no ``$w`` /
        # ``_$s`` / ``_$c`` rule) refuses every live admission leg while
        # the current rule admits it; fail-closed legs stay refused on
        # both contracts.
        doc = {("main", "Main", "loop", "v"),
               ("main", "Main", "go", "v"),
               ("main", "Main", "callA", "v"),
               ("main", "Main", "$fEqTQueue", "v"),
               ("main", "Main", "specLoop", "v"),
               ("main", "Main", "main", "v")}
        # Synthetic fixture rows plus the exact live pipeline rows: the
        # STG worker/wrapper shape (``$wgo``), the SpecConstr shape
        # (``callA_$sspecLoop``), the TQueue instance-method shapes
        # (``$fEqTQueue_$c==``, ``$fEqTQueue_$c/=``), and chained layers.
        live = (("main", "Main", "$wloop", "v"),
                ("main", "Main", "$wgo", "v"),
                ("main", "Main", "callA_$sspecLoop", "v"),
                ("main", "Main", "$fEqTQueue_$c==", "v"),
                ("main", "Main", "$fEqTQueue_$c/=", "v"),
                ("main", "Main", "$wloop$hofspec0", "v"),
                ("main", "Main", "loop$lifted0_$sfoo", "v"))
        for row in live:
            self.assertFalse(
                is_derived_prefix(row, doc, set()),
                f"regression: pre-fix contract already admits {row[2]}")
            self.assertTrue(
                is_derived_ghc_worker(row, doc, set()),
                f"regression: the live row {row[2]} is not derived")
        # Join points need no new rule: the exact-spelling nested pool
        # scopes them on both contracts, and no derived layer may claim
        # the join spelling (the check-binary join legs pin it end to
        # end on both entries).
        nested_doc = {("main", "Main", "main", "v")}
        nested = {("$j", "v")}
        self.assertTrue(
            is_derived_prefix(("main", "Main", "$j", "v"), nested_doc, nested),
            "regression: the nested pool stopped scoping the join row")
        for join_name in ("$j", "$j1", "$j2"):
            self.assertIsNone(strip_layer(join_name),
                              f"regression: a derived layer claims {join_name}")

    def test_derived_rule_vectors(self) -> None:
        doc = {("main", "Main", "loop", "v"),
               ("main", "Main", "callA", "v"),
               ("main", "Main", "$fEqBox", "v")}
        self.assertTrue(
            is_derived_ghc_worker(("main", "Main", "$wloop", "v"),
                                  doc, set()),
            "regression: the worker row is not derived")
        self.assertTrue(
            is_derived_ghc_worker(("main", "Main", "callA_$sspecLoop", "v"),
                                  doc, set()),
            "regression: the caller-anchored spec row is not derived")
        self.assertTrue(
            is_derived_ghc_worker(("main", "Main", "$fEqBox_$cmyEq", "v"),
                                  doc, set()),
            "regression: the dfun-anchored method row is not derived")
        self.assertTrue(
            is_derived_ghc_worker(("main", "Main", "$wloop$hofspec0", "v"),
                                  doc, set()),
            "regression: the chained worker-hofspec row is not derived")
        self.assertTrue(
            is_derived_ghc_worker(("main", "Main", "loop$lifted0_$sfoo", "v"),
                                  doc, set()),
            "regression: the chained lifted-spec row is not derived")
        self.assertFalse(
            is_derived_ghc_worker(("main", "Main", "$wevil", "v"),
                                  doc, set()),
            "regression: a forged worker anchor is admitted")
        self.assertFalse(
            is_derived_ghc_worker(("main", "Main", "evil_$sfoo", "v"),
                                  doc, set()),
            "regression: a forged spec anchor is admitted")
        self.assertFalse(
            is_derived_ghc_worker(("main", "Main", "$w", "v"), doc, set()),
            "regression: a bare worker prefix is admitted")
        self.assertFalse(
            is_derived_ghc_worker(("main", "Main", "_$sfoo", "v"), doc, set()),
            "regression: an empty spec anchor is admitted")
        self.assertFalse(
            is_derived_ghc_worker(("main", "Main", "callA_$s", "v"), doc, set()),
            "regression: an empty spec rest is admitted")
        self.assertFalse(
            is_derived_ghc_worker(("main", "Main", "a$wb", "v"), doc, set()),
            "regression: an infix dollar-w is admitted")
        self.assertFalse(
            is_derived_ghc_worker(("other", "Other", "$wloop", "v"),
                                  doc, set()),
            "regression: a cross-unit forgery is admitted")
        self.assertFalse(
            is_derived_ghc_worker(("main", "Main", "$wloop", "f"),
                                  doc, set()),
            "regression: a non-value namespace is admitted")

    def test_fixture_shape_in_check(self) -> None:
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for marker in ('identity "$wloop"', 'identity "callA_$sspecLoop"',
                       'identity "$fEqBox_$cmyEq"', "nestedJDoc",
                       "validWorkerDoc", "workerSpecChecks"):
            self.assertIn(marker, check_text,
                          f"regression: the live fixture {marker} is gone")
        ast_text = PLAN_AUTO_AST_CHECK_HS.read_text(encoding="utf-8")
        for marker in ("legWorkerInert", "legSpecCallerAnchor",
                       "legDfunAnchor", "legJoinNested"):
            self.assertIn(marker, ast_text,
                          f"regression: the parity leg {marker} is gone")


if __name__ == "__main__":
    unittest.main()

