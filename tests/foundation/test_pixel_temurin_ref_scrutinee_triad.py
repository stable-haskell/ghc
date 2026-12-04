# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the temurin-jar
T21962 failure (``REF case scrutinee is not an application``).

Defect: live ``pixel`` Wave 1 (``temurin-jar@64daecef3 opt``) declined
``array/should_run:T21962`` (plus three sibling state-primop cases)
with ``module-envelope: declined: invalid document: envelope request
disagrees with itself: REF case scrutinee is not an application``,
exiting 3. The ``main1`` worker cases on the ``newArray#`` primop
(``case newArray# 0# () void# of MkSolo# ipv -> ...`` at both ``-O0``
and ``-O1``): an ``AstOp`` scrutinee under a single ``Solo#``
``MultiAlt`` alternative. The REF case lane only suspended over
``AstApp`` scrutinees (plus the tag-conversion family), so every
non-application scrutinee declined at the wrong gate.

Fix (general, zero new flags): ``ModuleRefCaseLower`` admits
non-application scrutinees that evaluate without suspension
(``Note [Non-application scrutinees in the REF case lane]``). Word
literals stage and dispatch through the established primitive window;
known constructors wire their argument atoms directly under a void
case binder; empty ``newArray#``/``newSmallArray#`` allocations
evaluate to a fresh ``HsArray`` through the admitted
``FNew``/``dup``/``<init>(I)V`` window and bind the unlifted component.
Nonzero or dynamic sizes, unadmitted state primops, case-of-case
scrutinees and ill-typed combinations keep refusing fail-closed, and
the small-join bounded-RSS refusal is untouched.

Scope (``INV-TEST-001..004``): this triad pins the verifier slice --
the real ``T21962`` envelope admission, the emitted ``HsArray``
window, and the slice's own check binary. Full ``T21962`` end-to-end
JAR acceptance stays with the pixel campaign.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

REF_CASE_HS = ROOT / "native-hs" / "plan" / "ModuleRefCaseLower.hs"
REF_CASE_CHECK_HS = ROOT / "native-hs" / "plan" / "ModuleRefCaseLowerCheck.hs"

FIXTURE_DOC = ROOT / "tests" / "e2e" / "fixtures" / "upstream-t21962" / "Main.jstg.json"
FIXTURE_SRC = ROOT / "tests" / "e2e" / "fixtures" / "upstream-t21962" / "T21962.hs"

BUILD = ROOT / ".build"
ENVELOPE_BIN = BUILD / "native-cli" / "bin" / "ghc-jvm-module-envelope"
REFCASE_BIN = BUILD / "native-cli" / "bin" / "ref-case-check"

NOTE_TITLE = "Non-application scrutinees in the REF case lane"
SHAPE_DEFECT = "REF case scrutinee is not an application"

ENVELOPE_TIMEOUT_S = 180
REFCASE_TIMEOUT_S = 120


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


def have_envelope() -> str | None:
    """None when the envelope CLI is built here, else a skip reason."""
    if not (ENVELOPE_BIN.is_file() and os.access(ENVELOPE_BIN, os.X_OK)):
        return "envelope CLI not built here (.build/native-cli/bin/...) "
    if not (FIXTURE_DOC.is_file() and FIXTURE_SRC.is_file()):
        return "T21962 fixture missing"
    if shutil.which("sha256sum") is None:
        return "no sha256sum on PATH"
    return None


def have_refcase() -> str | None:
    """None when the ref-case check binary is built here, else a skip reason."""
    if not (REFCASE_BIN.is_file() and os.access(REFCASE_BIN, os.X_OK)):
        return "ref-case check binary not built here (.build/native-cli/bin/...) "
    return None


def run_envelope(out_path: Path) -> tuple[int, str]:
    """Run the envelope CLI on the pinned T21962 fixture."""
    return run_child(
        [
            str(ENVELOPE_BIN),
            "--doc", str(FIXTURE_DOC),
            "--source", str(FIXTURE_SRC),
            "--out", str(out_path),
            "--sha256sum", str(shutil.which("sha256sum")),
        ],
        ENVELOPE_TIMEOUT_S,
    )


def load_main1(envelope_path: Path) -> dict:
    """Return the worker method owning the HsArray allocation window."""
    with open(envelope_path, encoding="utf-8") as fh:
        envelope = json.load(fh)
    methods = envelope.get("methods", [])
    owners = [m for m in methods if "HsArray" in json.dumps(m.get("code", []))]
    if len(owners) != 1:
        raise AssertionError(
            f"admitted envelope has {len(owners)} HsArray owners, want 1")
    return owners[0]


class RefScrutineeRegressionTests(unittest.TestCase):
    """Regression leg: the exact T21962 envelope refusal is gone."""

    def test_envelope_admits_t21962(self) -> None:
        reason = have_envelope()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="t21962-triad-") as tmp:
            out = Path(tmp) / "envelope.json"
            code, output = run_envelope(out)
            self.assertEqual(
                code, 0,
                f"regression: T21962 envelope still declined:\n{output}")
            self.assertTrue(out.is_file(), "regression: no envelope written")

    def test_main1_carries_hsarray_window(self) -> None:
        reason = have_envelope()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="t21962-triad-") as tmp:
            out = Path(tmp) / "envelope.json"
            code, output = run_envelope(out)
            self.assertEqual(code, 0, f"regression: envelope declined:\n{output}")
            ops = json.dumps(load_main1(out).get("code", []))
            for marker in ("HsArray", "<init>", "alt0"):
                self.assertIn(marker, ops,
                              f"regression: admitted main1 lost {marker}")

    def test_refcase_check_passes(self) -> None:
        reason = have_refcase()
        if reason is not None:
            self.skipTest(reason)
        code, out = run_child([str(REFCASE_BIN)], REFCASE_TIMEOUT_S)
        self.assertEqual(code, 0, f"regression: ref-case check failed:\n{out}")
        self.assertIn(
            "ModuleRefCaseLowerCheck: direct scrutinees lower inline with refusals",
            out, "regression: direct-scrutinee legs did not run")


class RefScrutineePositiveTests(unittest.TestCase):
    """Positive (+) leg: the new inline lane is source-pinned."""

    def test_note_names_lane(self) -> None:
        text = REF_CASE_HS.read_text(encoding="utf-8")
        self.assertIn(f"Note [{NOTE_TITLE}]", text,
                      "positive: the lane Note is missing")
        self.assertIn(f"(see Note [{NOTE_TITLE}]", text,
                      "positive: a see-Note cross-reference is missing")

    def test_predicate_is_shared(self) -> None:
        text = REF_CASE_HS.read_text(encoding="utf-8")
        for marker in ("inlineDirectScrut", "arrayNewShape", "isArrayNewOp",
                       "emitLitCase", "emitConCase", "emitArrayNewCase"):
            self.assertIn(marker, text,
                          f"positive: the shared {marker} helper is gone")

    def test_array_window_uses_admitted_opcodes(self) -> None:
        text = REF_CASE_HS.read_text(encoding="utf-8")
        for marker in ('FNew "ghcjvm.rts.HsArray"',
                       'FInvokeSpecial "ghcjvm.rts.HsArray" "<init>" "(I)V"'):
            self.assertIn(marker, text,
                          f"positive: the admitted allocation window lost {marker}")


class RefScrutineeNegativeTests(unittest.TestCase):
    """Negative (-) leg: unsupported scrutinees still fail closed."""

    def test_scrutinee_refusal_survives(self) -> None:
        text = REF_CASE_HS.read_text(encoding="utf-8")
        self.assertIn(f'"{SHAPE_DEFECT}"', text,
                      "negative: the scrutinee refusal diagnostic is gone")

    def test_empty_fragment_boundary_is_pinned(self) -> None:
        text = REF_CASE_HS.read_text(encoding="utf-8")
        for marker in ("empty-array fragment", "static word literal",
                       "void lane", "unlifted lane"):
            self.assertIn(marker, text,
                          f"negative: the fail-closed boundary lost {marker!r}")

    def test_check_covers_refusals(self) -> None:
        text = REF_CASE_CHECK_HS.read_text(encoding="utf-8")
        for marker in ("nonzero array size refuses",
                       "dynamic array size refuses",
                       "unadmitted state primop refuses",
                       "non-void constructor binder refuses",
                       "multi-arm constructor dispatch refuses",
                       "non-word literal binder refuses",
                       f"Note [{NOTE_TITLE}]"):
            self.assertIn(marker, text,
                          f"negative: check lost fail-closed pin {marker!r}")

    def test_check_refusals_hold_at_runtime(self) -> None:
        reason = have_refcase()
        if reason is not None:
            self.skipTest(reason)
        code, out = run_child([str(REFCASE_BIN)], REFCASE_TIMEOUT_S)
        self.assertEqual(code, 0, f"negative: ref-case check failed:\n{out}")
        self.assertIn("ModuleRefCaseLowerCheck: direct scrutinees lower inline with refusals",
                      out, "negative: direct-scrutinee refusals did not hold")


if __name__ == "__main__":
    unittest.main()
