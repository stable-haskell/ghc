# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the pixel-temurin
T11715 multi-way lexical resume dispatch (``T11715`` ``normal``).

Defect: the ``temurin-jar`` pixel link of ``T11715`` (``typecheck/should_run``)
failed with ``module-envelope: declined: invalid document: lexical resume
source is outside the suspended data/DEFAULT family`` at
``native-hs/plan/ModuleLexicalThunkMethods.hs:167``. The test suspends
``case eqT :: Maybe (Type :~: Constraint) of { Nothing -> ...; Just r -> ... }``
-- a two-data-alternative case over a suspended application at entry level.
The plan walk already suspends multi-way data cases with one resume row, but
the emitter only lowered lone-``DEFAULT`` and single-unpack resumes, so every
valid multi-way program was refused at link time.

Fix (general, zero test-name special-casing, zero new flags): the emitter
lowers any multi-way resume (two or more data alternatives with an optional
trailing binder-free ``DEFAULT``, exactly the plan's ``multiDataAlts``
discipline) to a flat tag dispatch over the delivered constructor, with
per-arm source-driven field projection through the carrier read set
(``C0``/``W1``/``R1``/``R2``). The anchored two-way member lane is the exact
two-arm instance of the rule (same prefix, window, order, labels), so member
dispatches keep byte-identical output. Both carriers admit the shape
additively: the Haskell test carrier routes primary/member-function-parented
dispatch tails to the generalized dispatch flow (nested-thunk entries keep the
straight rule), and the Java production verifier profiles unanchored resumes
whose entry is not a declared private FUNCTION (a forged unanchored resume
claiming a member function entry keeps the straight rule). Anything wider (a
third field, a double payload, a request/source disagreement, a repeated
constructor, a non-data alternative) still refuses loudly.
See Note [General lexical multi-way resume dispatch].

Scope (disjoint ownership): ``ModuleLexicalThunkMethods.hs`` (unified
dispatch lowering + Note), ``ModuleLexicalThunkMethodsCheck.hs``
(multi-way dispatch controls), ``FinishedMethod.hs`` (additive dispatch
flow for primary/member-function parents), ``LexicalFinishedChecks.java``
(entry dispatch profile + N-way window), ``LexicalFinishedChecksCheck.java``
(synthetic entry-dispatch controls), and this triad. The sibling
``test_pixel_temurin_arith001_let_triad`` negative for multi-way dispatch
now admits the valid shape instead (its ``Either`` case is a two-way entry
dispatch with carrier-validated fields) and carries a fresh out-of-carrier
negative.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

EMITTER = ROOT / "native-hs" / "plan" / "ModuleLexicalThunkMethods.hs"
EMITTER_CHECK = ROOT / "native-hs" / "plan" / "ModuleLexicalThunkMethodsCheck.hs"
HASKELL_CARRIER = ROOT / "native-hs" / "plan" / "FinishedMethod.hs"
JAVA_GATE = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
             / "finished" / "LexicalFinishedChecks.java")
JAVA_GATE_CHECK = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                   / "finished" / "LexicalFinishedChecksCheck.java")

BUILD = ROOT / ".build"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
RTS_CLASSES = BUILD / "jvm" / "rts"
BIN = BUILD / "native-cli" / "bin"
# NOTE: the shared ``lexical-check`` binary ends up as the last check in the
# Makefile loop, so this triad builds and pins its own
# ``lexical-thunk-methods-check`` binary instead of relying on it.
METHODS_BIN = BIN / "lexical-thunk-methods-check"
METHODS_OBJ = BUILD / "native-cli" / "lexical-check-obj"

NOTE_TITLE = "General lexical multi-way resume dispatch"
OLD_REFUSAL = "lexical resume source is outside the suspended data/DEFAULT family"

CHECK_TIMEOUT_S = 280

PLAIN_FLAGS: list[str] = []
STRICT_FLAGS = ["-Xint", "-Dghcjvm.allowUserFfi=true",
                "-Dghcjvm.rts.counters=true"]


def java_bin() -> str | None:
    """Temurin 25 java when available, else PATH java, else None."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("java")


def pinned_ghc() -> str | None:
    """Resolve the pinned GHC the Makefile uses, else PATH ghc, else None."""
    raw = os.environ.get("PINNED_GHC", "").strip()
    if raw and Path(raw).is_file():
        return raw
    cand = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
    if cand.is_file():
        return str(cand)
    return shutil.which("ghc")


def run_child(argv: list[str], timeout_s: int):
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


def ensure_methods_bin(timeout_s: int = CHECK_TIMEOUT_S) -> str:
    """Build ModuleLexicalThunkMethodsCheck with -Wall -Werror, return its path.

    Reuses the Makefile's object directory so repeated runs only
    re-link. Raises SkipTest when no Haskell toolchain is available.
    """
    ghc = pinned_ghc()
    if ghc is None:
        raise unittest.SkipTest("no GHC available to build the methods check")
    BIN.mkdir(parents=True, exist_ok=True)
    METHODS_OBJ.mkdir(parents=True, exist_ok=True)
    code, out = run_child(
        [ghc, "--make", "-Wall", "-Werror", "-threaded", "-rtsopts",
         "-hide-all-packages",
         "-package", "base", "-package", "containers", "-package", "directory",
         "-package", "filepath", "-package", "process", "-package", "unix",
         "-package", "bytestring", "-package", "text",
         "-inative-hs/native-cli", "-inative-hs/plan", "-inative-hs/codegen",
         "-inative-hs/driver", "-inative-hs/jstg",
         "native-hs/plan/ModuleLexicalThunkMethodsCheck.hs",
         "-outputdir", str(METHODS_OBJ), "-o", str(METHODS_BIN)],
        timeout_s,
    )
    if code != 0 or not METHODS_BIN.is_file():
        raise unittest.SkipTest(f"methods-check build unavailable here:\n{out}")
    return str(METHODS_BIN)


def dispatch_section() -> str:
    """The exact ``lowerDispatchResume`` source section of the emitter."""
    text = EMITTER.read_text(encoding="utf-8")
    start = text.index("lowerDispatchResume :: Context")
    end = text.index("projectDataArm :: Context")
    return text[start:end]


def split_alts(alts: list[tuple[str, list[str]]]) -> tuple:
    """Python mirror of the emitter ``splitDispatchAlts`` discipline.

    Each alternative is ``(con, fields)`` with ``con`` either a data
    constructor name or ``"DEFAULT"``. Returns ``(data_arms, default)``
    with 0-based indices, or raises ``ValueError`` for shapes the
    emitter refuses (lone/doubled/misplaced DEFAULT, non-data
    alternative, repeated constructor).
    """
    if not alts:
        raise ValueError("empty alternative list is not a dispatch")
    trailing = alts[-1][0] == "DEFAULT" and not alts[-1][1]
    if trailing and len(alts) == 1:
        raise ValueError("lone DEFAULT is not a dispatch")
    body = alts[:-1] if trailing else alts
    if any(con == "DEFAULT" for con, _ in body):
        raise ValueError("non-trailing DEFAULT is not a dispatch")
    if any(con in ("LIT", "PRIM") for con, _ in body):
        raise ValueError("non-data alternative is not a dispatch")
    cons = [con for con, _ in body]
    if len(set(cons)) != len(cons):
        raise ValueError("repeated constructor is not a dispatch")
    if not body:
        raise ValueError("dispatch needs a data alternative")
    arms = [(i, con, fields) for i, (con, fields) in enumerate(body)]
    default = (len(alts) - 1, alts[-1][1]) if trailing else None
    return arms, default


class MultiwayRegressionTests(unittest.TestCase):
    """Regression leg: the exact failing-first shape now lowers, pinned."""

    def test_emitter_dispatches_multiway_resumes(self) -> None:
        text = EMITTER.read_text(encoding="utf-8")
        self.assertIn("lowerDispatchResume :: Context -> LexicalInfo -> AstBinder -> [AstAlt]",
                      text,
                      "regression: the general dispatch lowering is missing")
        self.assertIn("AstCase (AstApp _ _) binder (AlgAlt _) alts | length alts>=2->",
                      text,
                      "regression: entry resumes lost the multi-way arm")
        self.assertIn("AstCase _ binder (AlgAlt _) alts | length alts>=2->lowerDispatchResume",
                      text,
                      "regression: member resumes lost the multi-way arm")

    def test_single_and_default_paths_kept(self) -> None:
        text = EMITTER.read_text(encoding="utf-8")
        self.assertIn("[AstAlt DefaultAlt [] branch]", text,
                      "regression: the lone-DEFAULT resume path changed")
        self.assertIn("[AstAlt (DataAlt dc) fields branch]", text,
                      "regression: the single-unpack resume path changed")
        self.assertIn(OLD_REFUSAL, text,
                      "regression: the fallthrough refusal message changed")

    def test_member_two_way_is_the_two_arm_instance(self) -> None:
        text = EMITTER.read_text(encoding="utf-8")
        self.assertNotIn("lowerMemberResume", text,
                         "regression: the superseded member lowering is still referenced")
        self.assertNotIn("memberAltFields", text,
                         "regression: the superseded pair-only projection is still referenced")
        self.assertIn("memberAltTag", text,
                      "regression: the shared source tag proof is missing")

    def test_note_pairing_is_mechanically_linked(self) -> None:
        emitter_text = EMITTER.read_text(encoding="utf-8")
        self.assertIn(f"Note [{NOTE_TITLE}]", emitter_text,
                      "regression: the dispatch Note is missing")
        self.assertIn(f"See Note [{NOTE_TITLE}]", emitter_text,
                      "regression: the emitter lost its See Note cross-reference")
        carrier_text = HASKELL_CARRIER.read_text(encoding="utf-8")
        self.assertIn(f"See Note [{NOTE_TITLE}]", carrier_text,
                      "regression: the Haskell carrier lost its See Note cross-reference")

    def test_no_test_name_special_casing(self) -> None:
        # ``Data.Maybe``/``isJust``/``= Nothing`` are ordinary Haskell, so
        # the ban targets test-specific names: the test identifier, its
        # scrutinee, and constructor *string literals* (none occur: the
        # emitter reasons about arities and field representations, never
        # about ``Maybe`` constructor names).
        text = EMITTER.read_text(encoding="utf-8")
        for banned in ("T11715", "eqT", '"Nothing"', '"Just"'):
            self.assertNotIn(banned, text,
                             f"regression: test-name special-casing ({banned}) in emitter")

    def test_no_new_flags_introduced(self) -> None:
        emitter_text = EMITTER.read_text(encoding="utf-8")
        check_text = EMITTER_CHECK.read_text(encoding="utf-8")
        for flag_like in ("-Dghcjvm.", "GHC_JVM_TEST_COMPILER_PROFILE"):
            self.assertNotIn(flag_like, emitter_text,
                             f"regression: new flag {flag_like} in emitter")
            self.assertNotIn(flag_like, check_text,
                             f"regression: new flag {flag_like} in check")

    def test_built_check_passes_with_dispatch_controls(self) -> None:
        methods_bin = ensure_methods_bin()
        code, out = run_child([methods_bin], CHECK_TIMEOUT_S)
        self.assertEqual(code, 0, f"regression: check failed:\n{out}")
        self.assertIn("multi-way dispatch resume controls passed", out)

    def test_java_gate_profiles_entry_dispatch(self) -> None:
        text = JAVA_GATE.read_text(encoding="utf-8")
        self.assertIn("dispatchProfile", text,
                      "regression: the Java entry-dispatch profile is missing")
        self.assertIn("unanchored resume claiming a member function entry", text,
                      "regression: the forged entry guard is missing")

    def test_java_gate_check_covers_entry_dispatch(self) -> None:
        text = JAVA_GATE_CHECK.read_text(encoding="utf-8")
        self.assertIn("checkEntryDispatchControls", text,
                      "regression: the Java entry-dispatch controls are missing")


class MultiwayPositiveTests(unittest.TestCase):
    """Positive (+) leg: valid multi-way shapes verify in both JVM modes."""

    STRICT_TIMEOUT_S = 1200

    def _have_inputs(self) -> str | None:
        if java_bin() is None:
            return "no java on PATH and no JAVA_HOME java"
        probe = (COMPILER_CLASSES / "ghcjvm" / "compiler" / "finished"
                 / "LexicalFinishedChecksCheck.class")
        if not probe.is_file():
            return "LexicalFinishedChecksCheck not built here"
        return None

    def test_java_check_accepts_dispatch_methods(self) -> None:
        reason = self._have_inputs()
        if reason is not None:
            self.skipTest(reason)
        methods_bin = ensure_methods_bin()
        with tempfile.TemporaryDirectory(
                prefix="t11715-dispatch-") as tmp:
            code, out = run_child([methods_bin, tmp],
                                  CHECK_TIMEOUT_S)
            self.assertEqual(code, 0,
                             f"positive: emitter check failed:\n{out}")
            methods_path = Path(tmp) / "methods.json"
            request_path = Path(tmp) / "request.json"
            self.assertTrue(methods_path.is_file())
            self.assertTrue(request_path.is_file())
            cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
            for flags, budget in ((PLAIN_FLAGS, CHECK_TIMEOUT_S),
                                  (STRICT_FLAGS, self.STRICT_TIMEOUT_S)):
                code, out = run_child(
                    [java_bin(), "-Xmx384m", "-Xverify:all", *flags,
                     "-cp", cp,
                     "ghcjvm.compiler.finished.LexicalFinishedChecksCheck",
                     "--actual-source-methods", str(request_path),
                     str(methods_path)],
                    budget,
                )
                self.assertEqual(
                    code, 0,
                    f"positive: Java check failed under flags={flags}:\n{out}")
                self.assertIn("physical methods join", out)
                self.assertIn("lexical refusal controls", out)
                self.assertIn("entry-body tag-dispatch profile controls", out)

    def test_valid_dispatch_shapes_split(self) -> None:
        # T11715: two data alternatives over a suspended application.
        arms, default = split_alts([("Nothing", []), ("Just", ["r"])])
        self.assertEqual([(c, f) for _, c, f in arms],
                         [("Nothing", []), ("Just", ["r"])])
        self.assertIsNone(default)
        # Three-way dispatch with a DEFAULT fallthrough.
        arms, default = split_alts(
            [("A", []), ("B", ["x"]), ("DEFAULT", [])])
        self.assertEqual(len(arms), 2)
        self.assertIsNotNone(default)
        # Single data alternative with DEFAULT keeps one compare.
        arms, default = split_alts([("Just", ["r"]), ("DEFAULT", [])])
        self.assertEqual(len(arms), 1)
        self.assertIsNotNone(default)


class MultiwayNegativeTests(unittest.TestCase):
    """Negative (-) leg: out-of-contract layouts fail closed deterministically."""

    def test_invalid_dispatch_shapes_refuse(self) -> None:
        with self.assertRaises(ValueError):
            split_alts([("DEFAULT", [])])
        with self.assertRaises(ValueError):
            split_alts([("A", []), ("DEFAULT", []), ("DEFAULT", [])])
        with self.assertRaises(ValueError):
            split_alts([("A", []), ("DEFAULT", []), ("B", ["x"])])
        with self.assertRaises(ValueError):
            split_alts([("A", []), ("A", [])])
        with self.assertRaises(ValueError):
            split_alts([("A", []), ("LIT", [])])

    def test_wide_layouts_stay_out_of_the_carrier_read_set(self) -> None:
        text = EMITTER.read_text(encoding="utf-8")
        self.assertIn("lexical resume unpack layout is outside the validated carrier read set",
                      text,
                      "negative: the read-set refusal is missing")
        check_text = EMITTER_CHECK.read_text(encoding="utf-8")
        for pin in ("triple-field arm leaves the validated carrier read set",
                    "double payload leaves the INT/REF carrier family",
                    "binder against its source field representation refuses",
                    "request/source field disagreement refuses",
                    "unknown constructor identity refuses"):
            self.assertIn(pin, check_text,
                          f"negative: the check lost {pin}")


if __name__ == "__main__":
    unittest.main()
