# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the temurin-jar
``HeapClosureOps.refField`` finished-call slice (``cgrun027`` unlock).

Defect: live ``pixel`` job ``1127`` (``temurin-jar-9b96-full``) refused
``cgrun027`` (plus ~10 sibling tests) with ``finished-method refused:
envelope[0] refused: finished-method refused: unlisted static call at
method(hs/main/Main.b1): ghcjvm.rts.HeapClosureOps.refField``. The case
lowering unpacks data constructors through the shape-agnostic RTS field
readers ``HeapClosureOps.refField`` / ``wordField``, but the Java
``FinishedModuleReplay`` exact-triple gate (``ADMITTED_STATICS``) listed
only the capture/size family (``captureWords`` / ``captureRefs`` /
``constructorSizeWords``), so the first field unpack refused the whole
envelope fail-closed.

Fix (general, zero new flags): the two read-only field-reader triples
with their exact JVM descriptors are admitted in ``ADMITTED_STATICS``
(``Note [Heap closure field unpacking]``), verified against the
``HeapClosureOps`` RTS signatures. Both are pure reads (no fiber, no
allocation, no Haskell-visible effect); out-of-shape indexes fault in
the RTS with a named ``REFUSED`` diagnostic. Genuinely unlisted statics
and wrong descriptors still refuse at the same exact-triple gate.

Scope (``INV-TEST-001..004``): this triad pins the verifier slice --
source-contract pins plus the slice's own ``finished/`` check binaries.
``AlgebraicFinishedChecks`` / ``LexicalFinishedChecks`` need no change:
their window gates carry different diagnostics (bounded-frame windows,
exact call counts) and the observed failure is the ``checkOp``
exact-triple refusal, which the lexical/algebraic contextual paths also
funnel through. Full ``cgrun027`` end-to-end acceptance stays with the
pixel campaign.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FINISHED = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "finished"
REPLAY = FINISHED / "FinishedModuleReplay.java"
CHECK_SRC = FINISHED / "FinishedRefFieldCallCheck.java"
RTS_OPS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "HeapClosureOps.java"

BUILD = ROOT / ".build"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
RTS_CLASSES = BUILD / "jvm" / "rts"

NOTE_TITLE = "Heap closure field unpacking"

CHECK_TIMEOUT_S = 180


def java_bin() -> str | None:
    """Temurin 25 java when available, else PATH java, else None."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("java")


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


def have_classes() -> str | None:
    """None when the built compiler+RTS classes exist, else a skip reason."""
    if java_bin() is None:
        return "no java on PATH and no JAVA_HOME java"
    if not (COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()):
        return "compiler/RTS classes not built here (.build/jvm/...) "
    probe = COMPILER_CLASSES / "ghcjvm" / "compiler" / "finished" / (
        "FinishedRefFieldCallCheck.class"
    )
    if not probe.is_file():
        return "FinishedRefFieldCallCheck not built here"
    return None


def run_check(extra_flags: list[str]) -> tuple[int, str]:
    """Run the slice check under -Xverify:all with the given extra flags."""
    cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
    return run_child(
        [java_bin(), "-Xmx384m", "-Xverify:all", *extra_flags,
         "-cp", cp, "ghcjvm.compiler.finished.FinishedRefFieldCallCheck"],
        CHECK_TIMEOUT_S,
    )


PLAIN_FLAGS: list[str] = []
STRICT_FLAGS = ["-Xint", "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"]


class FinishedCallsRegressionTests(unittest.TestCase):
    """Regression leg: the exact cgrun027 refusal is gone, pinned at source."""

    def test_allowlist_carries_exact_field_reader_triples(self) -> None:
        text = REPLAY.read_text(encoding="utf-8")
        # The triples wrap across two source lines, so pin owner+name
        # and the exact descriptor separately.
        for owner_name, descriptor in (
            ('"ghcjvm.rts.HeapClosureOps", "refField"',
             '"(Ljava/lang/Object;I)Ljava/lang/Object;"'),
            ('"ghcjvm.rts.HeapClosureOps", "wordField"',
             '"(Ljava/lang/Object;I)J"'),
        ):
            self.assertIn(owner_name, text,
                          f"regression: ADMITTED_STATICS lost {owner_name}")
            self.assertIn(descriptor, text,
                          f"regression: ADMITTED_STATICS lost {descriptor}")

    def test_note_pairing_is_mechanically_linked(self) -> None:
        text = REPLAY.read_text(encoding="utf-8")
        self.assertIn(f"Note [{NOTE_TITLE}]", text,
                      "regression: the lane Note is missing")
        self.assertIn(f"See Note [{NOTE_TITLE}]", text,
                      "regression: the gate lost its See Note cross-reference")

    def test_descriptors_match_rts_signatures(self) -> None:
        text = RTS_OPS.read_text(encoding="utf-8")
        self.assertIn("public static Object refField(Object closure, int index)", text,
                      "regression: refField RTS signature drifted from the admitted triple")
        self.assertIn("public static long wordField(Object closure, int index)", text,
                      "regression: wordField RTS signature drifted from the admitted triple")

    def test_ref_field_check_passes(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, out = run_check(PLAIN_FLAGS)
        self.assertEqual(code, 0, f"regression: refField check failed:\n{out}")
        self.assertIn("FinishedRefFieldCallCheck: 6 checks passed", out)


class FinishedCallsPositiveTests(unittest.TestCase):
    """Positive (+) leg: the admitted readers verify in both JVM modes."""

    def test_check_passes_default_and_strict_interpreted(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        for flags in (PLAIN_FLAGS, STRICT_FLAGS):
            code, out = run_check(flags)
            self.assertEqual(
                code, 0,
                f"positive: check failed under flags={flags}:\n{out}")
            self.assertIn("PASS refField exact triple verifies", out)
            self.assertIn("PASS wordField exact triple verifies", out)
            self.assertIn("PASS combined refField plus wordField verifies", out)

    def test_envelope_main_check_still_passes(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        main_check = (COMPILER_CLASSES / "ghcjvm" / "compiler" / "finished"
                      / "ModuleEnvelopeMainCheck.class")
        if not main_check.is_file():
            self.skipTest("ModuleEnvelopeMainCheck not built here")
        cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
        for flags in (PLAIN_FLAGS, STRICT_FLAGS):
            code, out = run_child(
                [java_bin(), "-Xmx384m", "-Xverify:all", *flags,
                 "-cp", cp, "ghcjvm.compiler.finished.ModuleEnvelopeMainCheck"],
                CHECK_TIMEOUT_S,
            )
            self.assertEqual(
                code, 0,
                f"positive: ModuleEnvelopeMainCheck failed under flags={flags}:\n{out}")


class FinishedCallsNegativeTests(unittest.TestCase):
    """Negative (-) leg: fail-closed verification is intact."""

    def test_gate_stays_exact_triple_no_prefix_match(self) -> None:
        text = REPLAY.read_text(encoding="utf-8")
        gate = text[text.index("unlisted static call") - 1600:text.index("unlisted static call")]
        self.assertIn("isTriple(triple, call.owner(), call.name(),", gate,
                      "negative: the static gate stopped using exact-triple equality")
        for loose in ("startsWith", ".contains(call", "endsWith(call"):
            self.assertNotIn(loose, gate,
                             f"negative: loose matcher {loose} entered the static gate")

    def test_unlisted_and_wrong_descriptor_refuse_at_runtime(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, out = run_check(PLAIN_FLAGS)
        self.assertEqual(code, 0, f"negative: check failed:\n{out}")
        self.assertIn("PASS unlisted HeapClosureOps.closureSize refuses", out)
        self.assertIn("PASS refField with wordField descriptor refuses", out)
        self.assertIn("PASS arbitrary System.exit refuses", out)


if __name__ == "__main__":
    unittest.main()
