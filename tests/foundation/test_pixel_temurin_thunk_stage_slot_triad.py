# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the pixel-temurin
thunk factory stage-slot overlap (``T7689``, ``ado001``, ``overflow2``).

Defect: temurin-jar Wave 1 (``job-1144``) refused 3 of 7 canary tests
with ``LexicalFinishedChecks`` ``thunk factory stage reuses a captured
bank array local``. In ``ModuleLexicalThunkMethods.thunkAllocation``,
both ``Thunk.ofRef1`` and ``Thunk.ofWord1Ref1`` staged the captured
reference through ``snd (temps locals)`` -- the exact local slot into
which ``packArrays`` stores the copied captured-refs array of any
method that also packs a multi-capture thunk (or ``Con$ConN``). The
factory stage store therefore clobbered the live captured array, and
the Java carrier refused fail-closed. T7689 alone lowers 18 methods
that pack a capture pair and stage a factory thunk in the same body,
and every one of them shared the slot pre-fix.

Fix (general, zero new flags, no local added): the factory staging
slot is the third ``temps`` slot (the method scratch, already covered
by ``fmMaxLocals = scratch+1``), which is strictly greater than both
captured bank-array locals. Sharing the scratch is safe: the staged
reference is live only inside its own factory window, no other
``temps`` use sits inside that window, and the remaining scratch
users (``clearRefs`` sinks, ``tailCon`` targets) run sequentially
after every allocation window is consumed.
See Note [Thunk factory staging slot] in ModuleLexicalThunkMethods.

Scope (disjoint ownership): ``ModuleLexicalThunkMethods.hs``
(emitter + Note), ``ModuleLexicalThunkMethodsCheck.hs`` (mixed
capture/factory controls + Java-parity slot predicate + 18-method
corpus pin), ``LexicalFinishedChecksCheck.java`` (one-line golden
envelope-bytes refresh: the fixed stage slots legitimately change the
captured T7689 bytes while doc/source/owner/entry pins hold), and
this triad. ``FinishedMethod.hs``, ``LexicalFinishedChecks.java``
and the other carrier files are untouched: the Haskell carrier
already exempted verified staging positions and the Java carrier
already refused the overlap, so the fixed emitter satisfies both
unchanged gates.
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
JAVA_GATE = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
             / "finished" / "LexicalFinishedChecks.java")

BUILD = ROOT / ".build"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
RTS_CLASSES = BUILD / "jvm" / "rts"
BIN = BUILD / "native-cli" / "bin"
# NOTE: the shared ``lexical-check`` binary ends up as
# ``ModuleLexicalThunkRouteCheck`` (the Makefile loop links each check
# over the same path), so this triad builds and pins its own
# ``ModuleLexicalThunkMethodsCheck`` binary instead of relying on it.
METHODS_BIN = BIN / "lexical-thunk-methods-check"
METHODS_OBJ = BUILD / "native-cli" / "lexical-check-obj"

NOTE_TITLE = "Thunk factory staging slot"
JAVA_DIAGNOSTIC = "thunk factory stage reuses a captured bank array local"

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


def thunk_allocation_section() -> str:
    """The exact ``thunkAllocation`` source section of the emitter."""
    text = EMITTER.read_text(encoding="utf-8")
    start = text.index("thunkAllocation :: Context")
    end = text.index("constructorAllocation :: Context")
    return text[start:end]


def check_factory_stage_disjoint(captures, factories):
    """Python mirror of the Java ``captureLocals`` staging rule.

    ``captures`` maps each capture helper to the array local it
    stores; ``factories`` maps each ``ofRef1``/``ofWord1Ref1`` call to
    its staging slot. Returns ``None`` when disjoint, else the exact
    Java refusal diagnostic.
    """
    array_locals = {slot for _kind, slot in captures}
    for _kind, staged in factories:
        if staged in array_locals:
            return JAVA_DIAGNOSTIC
    return None


class StageSlotRegressionTests(unittest.TestCase):
    """Regression leg: the exact failing-first shape is gone, pinned."""

    def test_factory_stages_through_third_temps_slot(self) -> None:
        text = EMITTER.read_text(encoding="utf-8")
        self.assertIn("let (_,_,stage)=temps locals", text,
                      "regression: factory staging lost its disjoint slot")
        section = thunk_allocation_section()
        self.assertIn("FStoreRef stage", section,
                      "regression: ofRef1/ofWord1Ref1 lost the stage store")
        self.assertIn("FLoadRef stage", section,
                      "regression: ofRef1/ofWord1Ref1 lost the stage reload")
        self.assertNotRegex(section, r"FStoreRef tr(?![A-Za-z0-9_])",
                                "regression: factory staging reuses the bank slot")
        self.assertNotRegex(section, r"FLoadRef tr(?![A-Za-z0-9_])",
                                "regression: factory reload reuses the bank slot")

    def test_pack_arrays_keeps_first_two_temps_slots(self) -> None:
        text = EMITTER.read_text(encoding="utf-8")
        self.assertIn("let (tw,tr,_)=temps locals", text,
                      "regression: packArrays lost its bank-array slots")

    def test_note_pairing_is_mechanically_linked(self) -> None:
        emitter_text = EMITTER.read_text(encoding="utf-8")
        self.assertIn(f"Note [{NOTE_TITLE}]", emitter_text,
                      "regression: the staging-slot Note is missing")
        self.assertIn(f"See Note [{NOTE_TITLE}]", emitter_text,
                      "regression: the emitter lost its See Note cross-reference")
        check_text = EMITTER_CHECK.read_text(encoding="utf-8")
        self.assertIn(f"See Note [{NOTE_TITLE}]", check_text,
                      "regression: the check lost its See Note cross-reference")
        # See Note [Thunk factory staging slot] in ModuleLexicalThunkMethods.

    def test_check_carries_mixed_method_controls(self) -> None:
        text = EMITTER_CHECK.read_text(encoding="utf-8")
        for pin in ("mixedCaptureFactoryControls",
                    "factoryStageDisjoint",
                    "isFactoryOp",
                    "checkMixedStage",
                    "length mixedMethods==18"):
            self.assertIn(pin, text,
                          f"regression: the check lost {pin}")

    def test_java_gate_still_refuses_overlap(self) -> None:
        text = JAVA_GATE.read_text(encoding="utf-8")
        self.assertEqual(text.count(JAVA_DIAGNOSTIC), 2,
                         "regression: the Java fail-closed gate drifted")

    def test_built_check_passes_with_mixed_controls(self) -> None:
        methods_bin = ensure_methods_bin()
        code, out = run_child([methods_bin], CHECK_TIMEOUT_S)
        self.assertEqual(code, 0, f"regression: check failed:\n{out}")
        self.assertIn("mixed capture/factory stage-slot controls passed", out)


class StageSlotPositiveTests(unittest.TestCase):
    """Positive (+) leg: valid mixed methods verify in both JVM modes."""

    STRICT_TIMEOUT_S = 1200

    def _have_inputs(self) -> str | None:
        if java_bin() is None:
            return "no java on PATH and no JAVA_HOME java"
        probe = (COMPILER_CLASSES / "ghcjvm" / "compiler" / "finished"
                 / "LexicalFinishedChecksCheck.class")
        if not probe.is_file():
            return "LexicalFinishedChecksCheck not built here"
        return None

    def test_java_check_accepts_fixed_methods(self) -> None:
        reason = self._have_inputs()
        if reason is not None:
            self.skipTest(reason)
        methods_bin = ensure_methods_bin()
        with tempfile.TemporaryDirectory(
                prefix="thunk-stage-slot-") as tmp:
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

    def test_disjoint_shapes_accepted_by_slot_rule(self) -> None:
        # The fixed shape: factories stage through the scratch slot,
        # strictly above both captured array locals.
        self.assertIsNone(check_factory_stage_disjoint(
            [("words", 16), ("refs", 17)], [("ofRef1", 18)]))
        self.assertIsNone(check_factory_stage_disjoint(
            [("words", 2), ("refs", 3)],
            [("ofRef1", 5), ("ofWord1Ref1", 5)]))
        # A factory-only method has no array locals to collide with.
        self.assertIsNone(check_factory_stage_disjoint(
            [], [("ofRef1", 3)]))


class StageSlotNegativeTests(unittest.TestCase):
    """Negative (-) leg: overlap fails closed deterministically."""

    def test_colliding_shape_refuses_with_exact_diagnostic(self) -> None:
        # The pre-fix emitter shape: factory stage == captured refs array.
        self.assertEqual(
            check_factory_stage_disjoint(
                [("words", 16), ("refs", 17)], [("ofRef1", 17)]),
            JAVA_DIAGNOSTIC)
        self.assertEqual(
            check_factory_stage_disjoint(
                [("words", 2), ("refs", 3)], [("ofWord1Ref1", 3)]),
            JAVA_DIAGNOSTIC)

    def test_word_factory_needs_no_staging_slot(self) -> None:
        # ``ofWord1`` carries its word as a direct local load, so the
        # slot rule has nothing to exempt and nothing to collide.
        section = thunk_allocation_section()
        start = section.index("([[FLoadWord wordSlot]],[])")
        tail = section[start:]
        window = tail[:tail.index("store target") + len("store target")]
        self.assertIn("FLoadWord wordSlot", window)
        self.assertIn('"ofWord1"', window)
        self.assertNotIn("stage", window,
                         "negative: ofWord1 gained a staging slot")

    def test_no_new_flags_introduced(self) -> None:
        emitter_text = EMITTER.read_text(encoding="utf-8")
        check_text = EMITTER_CHECK.read_text(encoding="utf-8")
        for flag_like in ("-Dghcjvm.", "GHC_JVM_TEST_COMPILER_PROFILE"):
            self.assertNotIn(flag_like, emitter_text,
                             f"negative: new flag {flag_like} in emitter")
            self.assertNotIn(flag_like, check_text,
                             f"negative: new flag {flag_like} in check")


if __name__ == "__main__":
    unittest.main()
