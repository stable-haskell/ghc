# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the temurin-jar
``cgrun007`` failure (``lexical carrier member dispatch shape at b3``).

Defect: live ``pixel`` Wave 1 (``temurin-jar``) declined 25 tests
(including ``cgrun007``) with ``module-envelope: declined: invalid
document: ... lexical carrier member dispatch shape at b3``, exiting 3.
The ``Main.height`` Tree resume (method ``b3``) is an algebraic-lane
resume: it proves its own tag dispatch at the method head and hangs the
Leaf/Branch arms off the dispatch labels. The Branch continuation then
re-enters the shared lexical carrier gates, which unconditionally
demanded a second member-dispatch window that no already-dispatched arm
slice can carry, so every valid algebraic envelope declined fail-closed
at the wrong gate.

Fix (general, zero new flags): ``checkLexicalWindowsWithParents`` takes
an explicit ``CarrierResumeFlow``. Genuine member-anchored resumes keep
``DispatchResumeFlow`` and the exact two-way dispatch window bit for
bit; only the already-dispatched algebraic Branch continuation is
re-validated with ``StraightArmFlow`` (``Note [Post-dispatch algebraic
arm slices]`` in ``FinishedMethod.hs``). Reservation, pop, literal,
allocation and copy proofs still run on the slice, and genuinely
malformed dispatch windows keep refusing with ``member dispatch
shape``. The Java replay needs no change: algebraic and lexical lanes
are mutually exclusive there, so its member-dispatch gate only ever
sees undispatched resumes.

Scope (``INV-TEST-001..004``): this triad pins the verifier slice --
the real ``cgrun007`` envelope admission, the source-contract rule
split, and the slice's own check binaries in both JVM modes. Full
``cgrun007`` end-to-end JAR acceptance stays with the pixel campaign.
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

FINISHED_HS = ROOT / "native-hs" / "plan" / "FinishedMethod.hs"
CAF_CHECK_HS = ROOT / "native-hs" / "plan" / "ModuleLocalFunctionCafCheck.hs"
FINISHED_JAVA = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "finished"
)

FIXTURE_DOC = ROOT / "tests" / "e2e" / "fixtures" / "upstream-cgrun007" / "Main.jstg.json"
FIXTURE_SRC = ROOT / "tests" / "e2e" / "fixtures" / "upstream-cgrun007" / "cgrun007.hs"

BUILD = ROOT / ".build"
ENVELOPE_BIN = BUILD / "native-cli" / "bin" / "ghc-jvm-module-envelope"
CAF_BIN = BUILD / "native-cli" / "bin" / "local-function-caf-check"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
RTS_CLASSES = BUILD / "jvm" / "rts"

NOTE_TITLE = "Post-dispatch algebraic arm slices"
SHAPE_DEFECT = "member dispatch shape"

ENVELOPE_TIMEOUT_S = 180
# Wall-clock budget only (the verdict is the assertion): the reference
# machine clears the interpreted (-Xint) lexical check in under 180 s,
# but this host needs ~210 s wall for the plain leg alone, so the
# interpreted leg gets a generous ceiling instead of a verdict timeout.
# Under heavy lane contention (load 37+ on 10 CPUs observed 2026-12-04:
# the -Xint leg exceeded 1200 s wall without failing), the ceiling is
# raised so the verdict, not the clock, decides.
CHECK_TIMEOUT_S = 3600


def java_bin() -> str | None:
    """Temurin 25 java when available, else PATH java, else None."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which("java")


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
        return "cgrun007 fixture missing"
    if shutil.which("sha256sum") is None:
        return "no sha256sum on PATH"
    return None


def have_classes() -> str | None:
    """None when the built compiler+RTS classes exist, else a skip reason."""
    if java_bin() is None:
        return "no java on PATH and no JAVA_HOME java"
    if not (COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()):
        return "compiler/RTS classes not built here (.build/jvm/...) "
    probe = COMPILER_CLASSES / "ghcjvm" / "compiler" / "finished" / (
        "LexicalFinishedChecksCheck.class"
    )
    if not probe.is_file():
        return "LexicalFinishedChecksCheck not built here"
    return None


def have_caf() -> str | None:
    """None when the CAF check binary is built here, else a skip reason."""
    if not (CAF_BIN.is_file() and os.access(CAF_BIN, os.X_OK)):
        return "CAF check binary not built here (.build/native-cli/bin/...) "
    return None


def run_envelope(out_path: Path) -> tuple[int, str]:
    """Run the envelope CLI on the pinned cgrun007 fixture."""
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


def load_b3(envelope_path: Path) -> dict:
    """Return the b3 method object from an admitted envelope."""
    with open(envelope_path, encoding="utf-8") as fh:
        envelope = json.load(fh)
    methods = envelope.get("methods", [])
    for method in methods:
        if method.get("name") == "b3":
            return method
    raise AssertionError("admitted envelope has no b3 method")


def run_java_check(extra_flags: list[str]) -> tuple[int, str]:
    """Run LexicalFinishedChecksCheck under -Xverify:all."""
    cp = os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)])
    return run_child(
        [java_bin(), "-Xmx384m", "-Xverify:all", *extra_flags,
         "-cp", cp, "ghcjvm.compiler.finished.LexicalFinishedChecksCheck",
         "--actual-envelope",
         str(BUILD / "native-cli" / "lexical-thunk-envelope.json")],
        CHECK_TIMEOUT_S,
    )


PLAIN_FLAGS: list[str] = []
STRICT_FLAGS = ["-Xint", "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"]


class Cgrun007RegressionTests(unittest.TestCase):
    """Regression leg: the exact cgrun007 envelope refusal is gone."""

    def test_envelope_admits_cgrun007(self) -> None:
        reason = have_envelope()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="cgrun007-triad-") as tmp:
            out = Path(tmp) / "envelope.json"
            code, output = run_envelope(out)
            self.assertEqual(
                code, 0,
                f"regression: cgrun007 envelope still declined:\n{output}")
            self.assertTrue(out.is_file(), "regression: no envelope written")

    def test_b3_keeps_dispatch_plus_both_arms(self) -> None:
        reason = have_envelope()
        if reason is not None:
            self.skipTest(reason)
        with tempfile.TemporaryDirectory(prefix="cgrun007-triad-") as tmp:
            out = Path(tmp) / "envelope.json"
            code, output = run_envelope(out)
            self.assertEqual(code, 0, f"regression: envelope declined:\n{output}")
            ops = json.dumps(load_b3(out).get("code", []))
            for marker in ("tree_alt0", "tree_alt1", "tree_branch_ready",
                           "Con$R2", "reserveCurrentSegment"):
                self.assertIn(marker, ops,
                              f"regression: admitted b3 lost {marker}")

    def test_flow_split_is_source_pinned(self) -> None:
        text = FINISHED_HS.read_text(encoding="utf-8")
        self.assertIn("checkMemberResumeFlow", text,
                      "regression: the dispatch rule lost its call site")
        self.assertIn("splitDispatch", text,
                      "regression: the exact window matcher is gone")
        self.assertIn(f"Note [{NOTE_TITLE}]", text,
                      "regression: the lane Note is missing")
        self.assertIn(f"See Note [{NOTE_TITLE}]", text,
                      "regression: a See Note cross-reference is missing")


class Cgrun007PositiveTests(unittest.TestCase):
    """Positive (+) leg: valid slices verify on the repaired path."""

    def test_java_lexical_check_passes_both_modes(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        envelope = BUILD / "native-cli" / "lexical-thunk-envelope.json"
        if not envelope.is_file():
            self.skipTest("T7689 lexical-thunk envelope not built here")
        for flags in (PLAIN_FLAGS, STRICT_FLAGS):
            code, out = run_java_check(flags)
            self.assertEqual(
                code, 0,
                f"positive: Java lexical check failed under flags={flags}:\n{out}")

    def test_caf_check_passes(self) -> None:
        reason = have_caf()
        if reason is not None:
            self.skipTest(reason)
        code, out = run_child([str(CAF_BIN)], CHECK_TIMEOUT_S)
        self.assertEqual(code, 0, f"positive: CAF check failed:\n{out}")
        self.assertIn("ModuleLocalFunctionCafCheck: focused checks passed", out,
                      "positive: CAF check PASS line missing")

    def test_branch_slice_keeps_shared_gates(self) -> None:
        text = FINISHED_HS.read_text(encoding="utf-8")
        self.assertIn(
            "checkLexicalWindowsWithParents StraightArmFlow [Function] "
            "scope [] constructors methods branchMethod",
            text,
            "positive: the branch slice stopped sharing scope, "
            "constructors and methods with the carrier gates")


class Cgrun007NegativeTests(unittest.TestCase):
    """Negative (-) leg: malformed dispatch shapes still fail closed."""

    def test_dispatch_diagnostic_survives(self) -> None:
        text = FINISHED_HS.read_text(encoding="utf-8")
        self.assertIn(f'bad "{SHAPE_DEFECT}"', text,
                      "negative: the window-shape defect diagnostic is gone")
        self.assertIn("flow == DispatchResumeFlow", text,
                      "negative: genuine resumes stopped demanding dispatch")

    def test_straight_arm_flow_is_single_use(self) -> None:
        text = FINISHED_HS.read_text(encoding="utf-8")
        uses = text.count("checkLexicalWindowsWithParents StraightArmFlow")
        self.assertEqual(uses, 1,
                         "negative: the straight-arm flow leaked beyond the "
                         f"branch site (uses={uses})")

    def test_caf_check_covers_window_refusals(self) -> None:
        text = CAF_CHECK_HS.read_text(encoding="utf-8")
        for marker in ("refuses the window shape", SHAPE_DEFECT,
                       f"Note [{NOTE_TITLE}]"):
            self.assertIn(marker, text,
                          f"negative: CAF check lost fail-closed pin {marker!r}")

    def test_caf_window_refusals_hold_at_runtime(self) -> None:
        reason = have_caf()
        if reason is not None:
            self.skipTest(reason)
        code, out = run_child([str(CAF_BIN)], CHECK_TIMEOUT_S)
        self.assertEqual(code, 0, f"negative: CAF check failed:\n{out}")
        self.assertIn("ModuleLocalFunctionCafCheck: focused checks passed", out,
                      "negative: window-shape refusals did not hold")


if __name__ == "__main__":
    unittest.main()
