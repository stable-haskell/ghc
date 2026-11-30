# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the module-envelope
bounded-RSS fix (P0: ``ghc-jvm-module-envelope`` / ``module-envelope``
ate 60GB+ RAM twice on ``master`` after ``1770cd430``).

Defect: ``inlineRefJoins`` (``native-hs/plan/ModuleRefCaseLower.hs``)
substituted every join and only afterwards checked
``countNodes out <= 8 * before + 64``: a cascading ``AstLetNoEscape``
diamond (two saturated calls per level, each join body nesting the
next level) doubles the tree per level, so depth 24 materializes
~2^24 nodes (tens of gigabytes) BEFORE the guard ever ran. Worse,
``bestEffortBody`` ran that same unbounded expansion inside the
``caseShape`` probe for every reentrant binding of every scanned
module. A latent second defect: ``countNodes`` returned the enclosing
expression for constructor-static right-hand sides (infinite
recursion) instead of counting their atoms.

Fix (general, zero new product flags): Note [Join-inline budget] --
the budget (``8 * topSize + 64``) is enforced ONLINE before each
substitution (strict use-count and body-size passes first, exact
arithmetical projection, substitute only when it fits), ``go`` threads
exact subtree sizes bottom-up, a final exact recount defends the
arithmetic, ``bestEffortBody`` skips join-free bodies and declines
huge join bodies without expanding, ``countNodes`` counts both
right-hand-side shapes, and every envelope link rule bakes in
``-with-rtsopts=-M1G``. Refusals cost O(input) counting with O(1)
extra residency instead of O(2^N) materialization.

Scope: this triad pins the fix at small scale -- synthetic cascades
through the slice's own native check binaries under strict RTS caps,
plus source pins. Full Tier-5 end-to-end acceptance stays with the
sibling nested-case triad and the bench corpus triads; the JVM
native/JVM byte-parity probe lives in
``test_module_envelope_nested_case_triad.py`` and is referenced, not
duplicated, here.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PLAN = ROOT / "native-hs" / "plan"
REF_CASE_LOWER = PLAN / "ModuleRefCaseLower.hs"
REF_CASE_CHECK = PLAN / "ModuleRefCaseLowerCheck.hs"
MAKEFILE = ROOT / "Makefile"

BIN = ROOT / ".build" / "native-cli" / "bin"
REF_CASE_CHECK_BIN = BIN / "ref-case-check"
ENVELOPE_CHECK_BIN = BIN / "module-envelope-check"
ENVELOPE_CLI_BIN = BIN / "ghc-jvm-module-envelope"

CASCADE_LINE = "ModuleRefCaseLowerCheck: cascading join diamond refuses within budget in "
RSS_DONE_LINE = "ModuleRefCaseLowerCheck: bounded join-inline RSS legs passed"
# The frozen driver-capture leg fails when its ephemeral /private/tmp
# capture is absent; that failure is unrelated to this slice (same
# policy as the sibling nested-case triad).
CAPTURE_MARKER = "production-catch-stm-frontend-capture-1"

TRIVIAL_TIMEOUT_S = 300


def run_child(argv: list, timeout_s: int, cwd: Path | None = None):
    """Run a child process, capturing combined text output."""
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(cwd) if cwd is not None else None,
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def ref_case_check_bounded() -> tuple[int, str]:
    """Run ref-case-check under a strict 64MB heap cap."""
    return run_child(
        [str(REF_CASE_CHECK_BIN), "+RTS", "-M64m", "-RTS"],
        TRIVIAL_TIMEOUT_S,
        cwd=ROOT,
    )


def rss_legs_passed(out: str) -> bool:
    """True when the bounded-RSS legs ran to completion in this output."""
    return RSS_DONE_LINE in out and CASCADE_LINE in out


def cascade_seconds(out: str) -> float:
    """Parse the printed cascade-refusal wall time."""
    for line in out.splitlines():
        if CASCADE_LINE in line:
            tail = line.split(CASCADE_LINE, 1)[1].rstrip("s")
            return float(tail)
    raise AssertionError("cascade refusal timing line missing")


class BoundedRssRegressionTests(unittest.TestCase):
    """Regression leg: the exact previously-OOMing shape fails closed fast."""

    def test_online_budget_pins_in_source(self) -> None:
        text = REF_CASE_LOWER.read_text(encoding="utf-8")
        for pin in (
            "Note [Join-inline budget]",
            "joinInlineMaxInputNodes",
            "joinInlineBudget",
            "hasLetNoEscape",
            "countUses",
            "projected = contSize + uses * (bodySize - 1 - length formals)",
            "unless (projected <= budget)",
            "countNodesRhs (AstConRhs _ _ args _) = 1 + length args",
            "REF join inline budget exceeded",
        ):
            self.assertIn(pin, text, f"regression: online budget pin lost ({pin})")
        self.assertNotIn("rhsBody _ = e", text,
                         "regression: countNodes divergence fallback is back")
        check = REF_CASE_CHECK.read_text(encoding="utf-8")
        for pin in (
            "checkJoinInlineBudget",
            "cascading join diamond refuses within budget",
            "ModuleRefCaseLowerCheck: bounded join-inline RSS legs passed",
        ):
            self.assertIn(pin, check, f"regression: check leg pin lost ({pin})")

    def test_best_effort_probe_stays_cheap(self) -> None:
        text = REF_CASE_LOWER.read_text(encoding="utf-8")
        start = text.index("bestEffortBody :: AstRhs -> AstExpr")
        body = text[start:start + 1200]
        self.assertIn("not (hasLetNoEscape body)", body,
                      "regression: join-free probe fast path lost")
        self.assertIn("joinInlineMaxInputNodes", body,
                      "regression: huge-body probe cap lost")

    def test_cascade_refuses_fast_under_64m(self) -> None:
        if not REF_CASE_CHECK_BIN.is_file():
            self.skipTest("ref-case-check not built here")
        code, out = ref_case_check_bounded()
        self.assertTrue(
            rss_legs_passed(out),
            f"regression: bounded-RSS legs did not complete under -M64m:\n{out}",
        )
        elapsed = cascade_seconds(out)
        self.assertLess(
            elapsed, 1.0,
            f"regression: cascade refusal took {elapsed}s, want < 1s",
        )
        if code != 0:
            self.assertIn(
                CAPTURE_MARKER, out,
                f"regression: ref-case-check failed before the capture leg:\n{out}",
            )


class BoundedRssPositiveTests(unittest.TestCase):
    """Positive (+) leg: valid shapes still lower and emit byte-identically."""

    def test_small_join_nest_lowers_under_64m(self) -> None:
        if not REF_CASE_CHECK_BIN.is_file():
            self.skipTest("ref-case-check not built here")
        code, out = ref_case_check_bounded()
        self.assertTrue(
            rss_legs_passed(out),
            f"positive: bounded-RSS legs did not complete under -M64m:\n{out}",
        )
        if code != 0:
            self.assertIn(
                CAPTURE_MARKER, out,
                f"positive: ref-case-check failed before the capture leg:\n{out}",
            )

    def test_envelope_binaries_bake_M1G(self) -> None:
        text = MAKEFILE.read_text(encoding="utf-8")
        for rule in (
            "native-module-envelope-build",
            "native-module-envelope-check-build",
            "native-module-envelope-check-reuse-build",
            "native-envelope-reuse-build",
        ):
            self.assertIn(rule, text, f"positive: Makefile rule missing ({rule})")
        self.assertEqual(
            len(re.findall(r"-with-rtsopts=-M1G", text)), 4,
            "positive: want exactly the four envelope link/build rules capped at -M1G",
        )
        if shutil.which("strings") is None:
            self.skipTest("strings not on PATH")
        for binary in (ENVELOPE_CHECK_BIN, ENVELOPE_CLI_BIN):
            if not binary.is_file():
                self.skipTest(f"{binary.name} not built here")
            proc = subprocess.run(
                ["strings", str(binary)],
                stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                timeout=120, stdin=subprocess.DEVNULL, text=True,
            )
            self.assertIn(
                "-M1G", proc.stdout,
                f"positive: {binary.name} lacks the baked -M1G default",
            )

    def test_envelope_check_passes_under_64m(self) -> None:
        if not ENVELOPE_CHECK_BIN.is_file():
            self.skipTest("module-envelope-check not built here")
        code, out = run_child(
            [str(ENVELOPE_CHECK_BIN), "+RTS", "-M64m", "-RTS"],
            TRIVIAL_TIMEOUT_S,
            cwd=ROOT,
        )
        self.assertEqual(code, 0,
                         f"positive: envelope check failed under -M64m:\n{out}")

    def test_envelope_emission_byte_identical_under_cap(self) -> None:
        if not ENVELOPE_CHECK_BIN.is_file():
            self.skipTest("module-envelope-check not built here")
        with tempfile.TemporaryDirectory(prefix="modenv-bounded-rss-") as tmp:
            first = Path(tmp) / "first.json"
            second = Path(tmp) / "second.json"
            for target in (first, second):
                code, out = run_child(
                    [str(ENVELOPE_CHECK_BIN), "+RTS", "-M64m", "-RTS",
                     "--write-envelope", str(target)],
                    TRIVIAL_TIMEOUT_S,
                    cwd=ROOT,
                )
                self.assertEqual(code, 0,
                                 f"positive: envelope write failed:\n{out}")
                self.assertTrue(target.is_file() and target.stat().st_size > 0,
                                "positive: envelope write produced no bytes")
            self.assertEqual(
                first.read_bytes(), second.read_bytes(),
                "positive: envelope emission is not byte-identical run to run",
            )


class BoundedRssNegativeTests(unittest.TestCase):
    """Negative (-) leg: escaping shapes fail closed with zero OOM or hang."""

    def test_join_refusals_are_loud(self) -> None:
        text = REF_CASE_LOWER.read_text(encoding="utf-8")
        for diagnostic in (
            "REF join inline budget exceeded",
            "REF recursive join group needs out-of-line join methods",
            "REF join group is recursive and needs out-of-line join methods",
            "REF join group shares members and needs out-of-line join methods",
            "REF join use escapes saturated calls and needs out-of-line join methods",
            "REF join arity disagrees at use site",
            "REF join binder lacks a function body",
        ):
            self.assertIn(diagnostic, text,
                          f"negative: join refusal lost ({diagnostic})")
        if not REF_CASE_CHECK_BIN.is_file():
            self.skipTest("ref-case-check not built here")
        _, out = ref_case_check_bounded()
        self.assertTrue(
            rss_legs_passed(out),
            f"negative: refusal legs did not complete under -M64m:\n{out}",
        )

    def test_malformed_envelope_fails_closed(self) -> None:
        if not ENVELOPE_CHECK_BIN.is_file():
            self.skipTest("module-envelope-check not built here")
        with tempfile.TemporaryDirectory(prefix="modenv-bounded-rss-neg-") as tmp:
            bad = Path(tmp) / "bad.json"
            bad.write_text("{not json", encoding="utf-8")
            try:
                code, out = run_child(
                    [str(ENVELOPE_CHECK_BIN), "+RTS", "-M64m", "-RTS", str(bad)],
                    120,
                    cwd=ROOT,
                )
            except subprocess.TimeoutExpired:
                self.fail("negative: malformed envelope hung instead of failing closed")
            self.assertNotEqual(code, 0,
                                "negative: malformed envelope unexpectedly admitted")
            self.assertFalse(
                (Path(tmp) / "o.json").exists(),
                "negative: malformed envelope wrote output",
            )


if __name__ == "__main__":
    unittest.main()
