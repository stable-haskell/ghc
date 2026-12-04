# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the temurin-jar
``GhostRow`` automatic-selection wave (123 failures: ``arr001``,
``arr004``, ``arr009``, ``TcCoercible``, etc.).

Defect: valid compiled workers (the GHC worker/wrapper split binds
``$wc`` -- or a local ``p`` -- nested inside its owner, and the JSTG
optimizer floats the closed local loop to top level under the same
spelling) exist in the recorded plan-target rows without appearing in
the entry document's top-level identities. The pre-fix row check
demanded exact top-level membership and refused the whole build at
link/compile with ``source-to-jar refused: automatic worker selection
refused: BadRecord (GhostRow (WorkerIdent ...))``.

Fix (general, zero new flags): ``NativePlanAuto`` admits a recorded
row absent from the top-level identities while its lane is inert
(neither ``UniqueAdmitted`` nor ``AmbiguousLanes``) and its
``(name, ns)`` spelling is bound in a nested position of the entry
document (``nestedDocNames`` / ``nestedAstNames``), scoping it out
exactly like an unrecorded document worker. A selectable or routing
lane for a non-document worker still refuses ``GhostRow``
fail-closed, and the frame lane only selects exact document workers.
Fabricated rows (names bound nowhere) keep refusing on every lane.

Scope (``INV-TEST-001..004``): this triad pins the decider slice --
the minimal worker/wrapper fixture pair, the check binaries over the
real router, and the fail-closed source shape. Full ``temurin-jar``
end-to-end JAR acceptance stays with the pixel campaign.
"""

from __future__ import annotations

import json
import os
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PLAN_AUTO_HS = ROOT / "native-hs" / "plan" / "NativePlanAuto.hs"
PLAN_AUTO_CHECK_HS = ROOT / "native-hs" / "plan" / "NativePlanAutoCheck.hs"

FIXTURE_HS = ROOT / "tests" / "e2e" / "fixtures" / "upstream-pixel-ghostrow" / "arr001-mini.hs"
FIXTURE_DOC = ROOT / "tests" / "e2e" / "fixtures" / "upstream-pixel-ghostrow" / "Main.jstg.json"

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


def top_idents(doc: dict) -> set[tuple[str, str]]:
    """Top-level (name, ns) binding identities of a JSTG document."""
    out: set[tuple[str, str]] = set()
    for item in doc.get("bindings", []):
        binds = item.get("binds", [item] if "binder" in item else [])
        for bind in binds:
            ident = bind.get("binder", {}).get("id", {})
            if {"entity", "name", "ns"} <= set(ident):
                out.add((ident["name"], ident["ns"]))
    return out


def nested_idents(node: object) -> set[tuple[str, str]]:
    """(name, ns) identities bound under nested let/let-no-escape binds."""
    out: set[tuple[str, str]] = set()
    if isinstance(node, list):
        for value in node:
            out |= nested_idents(value)
    elif isinstance(node, dict):
        if node.get("e") in ("let", "let-no-escape") and isinstance(node.get("binds"), list):
            for bind in node["binds"]:
                ident = bind.get("binder", {}).get("id", {}) if isinstance(bind, dict) else {}
                if isinstance(ident.get("name"), str) and isinstance(ident.get("ns"), str):
                    out.add((ident["name"], ident["ns"]))
        for value in node.values():
            out |= nested_idents(value)
    return out


class GhostrowPositiveTests(unittest.TestCase):
    """Positive (+) leg: derived workers decide ordinary, binaries green."""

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
        for marker in ("nestedDocNames", "nestedAstNames", "derivedInert",
                       "nestedSpelling", "inertLane"):
            self.assertIn(marker, text,
                          f"positive: the derived-worker scope {marker} is missing")
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("derived nested worker scopes out instead of ghost-refusing",
                    "derived worker decides ordinary through the real pipeline",
                    "untyped and typed entries agree on the derived document"):
            self.assertIn(leg, check_text,
                          f"positive: the derived-worker leg {leg!r} is missing")


class GhostrowNegativeTests(unittest.TestCase):
    """Negative (-) leg: genuine ghosts still refuse fail-closed."""

    def test_ghost_refusals_pinned_in_source(self) -> None:
        text = PLAN_AUTO_HS.read_text(encoding="utf-8")
        self.assertIn("GhostRow (workerOf ident)", text,
                      "negative: the row GhostRow refusal is missing")
        self.assertIn("Left (BadRecord (GhostRow (workerOf ident)))", text,
                      "negative: the frame-lane GhostRow refusal is missing")
        check_text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("derived selectable worker still ghost-refuses",
                    "derived ambiguous worker still ghost-refuses",
                    "fabricated name with no nested provenance still ghost-refuses"):
            self.assertIn(leg, check_text,
                          f"negative: the fail-closed leg {leg!r} is missing")

    def test_existing_ghost_legs_still_green(self) -> None:
        reason = have_bin(PLAN_AUTO_BIN)
        if reason is not None:
            self.skipTest(reason)
        code, output = run_child([str(PLAN_AUTO_BIN)], CHECK_TIMEOUT_S)
        self.assertEqual(code, 0,
                         f"negative: ghost legs regressed:\n{output}")


class GhostrowRegressionTests(unittest.TestCase):
    """Regression leg: the exact GhostRow defect shape is gone."""

    def test_minimal_module_has_nested_worker(self) -> None:
        if not FIXTURE_HS.is_file():
            self.skipTest("arr001-mini.hs fixture missing")
        text = FIXTURE_HS.read_text(encoding="utf-8")
        self.assertIn("where", text, "regression: the local loop is gone")
        self.assertIn("$wc", text, "regression: the worker/wrapper worker is undocumented")

    def test_fixture_doc_nests_the_worker(self) -> None:
        if not FIXTURE_DOC.is_file():
            self.skipTest("Main.jstg.json fixture missing")
        with open(FIXTURE_DOC, encoding="utf-8") as fh:
            doc = json.load(fh)
        top = top_idents(doc)
        self.assertIn(("main", "v"), top, "regression: no top-level main worker")
        self.assertNotIn(("$wc", "v"), top,
                         "regression: $wc leaked to top level in the raw document")
        nested = nested_idents(doc.get("bindings", []))
        self.assertIn(("$wc", "v"), nested,
                      "regression: the nested $wc provenance is gone")
