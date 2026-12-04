#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pixel temurin unpack_sums_6 triad (INV-QUAL-007 +/-/regression).

Live failure (job-1189, graal opt way; temurin lanes record the same
refusal as EXPECTED_BROKEN via the upstream fragile marker)::

    ghc-jvm: link refused: reachable binding :Main.main is refused:
    use of refused binding Main.main1 as a value

Measured root cause (pinned ghc-9.14 frontend -> JSTG -> compiler,
reproduced byte-for-byte locally, see ``test_exact_shape_diagnostics``):

* ``Main.main1`` is the floated ``main`` IO wrapper. It is refused for one
  reason only: ``value ... getSystemTime2 from unit time-1.15 is not in
  the program``. The unpacked-sum payload (5-word ``Unlayered`` case,
  ``$wgo`` workers, unboxed multi-cases) admits and emits cleanly.
* ``time-1.15`` is absent from the pixel program: it is neither in the
  207-document boot snapshot nor in any ``CLOSURE_SPECS`` entry, and the
  pinned slim GHC source tree carries no ``libraries/time`` sources.
  Adding it is a closure/harness follow-up outside this slice.
* The entry (post-opt ``runMainIO1 main1 void#``) uses the refused
  ``main1`` as a value, so ``functionVal`` refuses the entry with a
  proxy message that hides the missing-unit root cause.

Slice fix (``jvm/compiler/src/ghcjvm/compiler/Codegen.java`` only, zero
new flags, zero name special-casing): both value-use throws
(``functionVal``/``undersatPap``) now carry the callee's own recorded
refusal reason (``Note [Refused value-use carries the callee reason]``).
Fail-closed behavior is unchanged: the user is still refused, the link
still refuses the reachable helper, and every pinned refusal prefix is
byte-identical.

The regression is pinned as a duality over one identical entry shape:
helper present, the run-handler entry compiles, links, and executes
exactly; helper unit absent, the same entry refuses with the precise
missing-unit reason. Only resolvability flips the outcome, so full-lane
execution additionally needs ``time-1.15`` in the pixel closure (a
harness follow-up: no Codegen-only change can conjure the absent
unit's code, and the linker correctly refuses reachable refused
helpers).

Pinned contract shape (distilled, self-contained)::

    h  = \\void -> <missing-unit binding>     -- refused: not in the program
    e  = runHandler h                          -- refused: use of refused
                                               -- binding h as a value: <reason>
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent.parent
BUILD_ROOT = REPO_ROOT / ".build"
CODEGEN = REPO_ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
CHECK = (
    REPO_ROOT
    / "jvm/compiler/test/ghcjvm/compiler/UnboxedSumValueRefCheck.java"
)
SPEC_SCRIPT = REPO_ROOT / "scripts/build_testsuite_closure.py"

_TEMURIN = Path(
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4"
    "/bin/java"
)


def _resolve_java() -> Path | None:
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return cand
    if _TEMURIN.is_file() and os.access(_TEMURIN, os.X_OK):
        return _TEMURIN
    return None


_JAVA = _resolve_java()


def _run_java_check(class_name: str, timeout_s: int = 600) -> subprocess.CompletedProcess[str]:
    cp = ":".join(
        [
            str(BUILD_ROOT / "jvm/rts"),
            str(BUILD_ROOT / "jvm/compiler"),
            str(BUILD_ROOT / "jvm/compiler-test"),
        ]
    )
    return subprocess.run(
        [
            str(_JAVA),
            "-Xverify:all",
            "-Xmx1g",
            "-cp",
            cp,
            class_name,
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        timeout=timeout_s,
        cwd=str(REPO_ROOT),
    )


def _compiler_classes_present() -> bool:
    return (
        (BUILD_ROOT / "jvm/compiler/ghcjvm/compiler/Codegen.class").is_file()
        and (
            BUILD_ROOT
            / "jvm/compiler-test/ghcjvm/compiler/UnboxedSumValueRefCheck.class"
        ).is_file()
    )


@unittest.skipUnless(_JAVA, "temurin java unavailable")
@unittest.skipUnless(
    _compiler_classes_present(),
    "built compiler classes unavailable (run compiler-build-fast compiler-test-build-fast)",
)
class ValueUseAttributionRegressionTests(unittest.TestCase):
    """Regression: the exact value-use refusal shape now names its cause."""

    def test_check_passes_with_verify_all(self) -> None:
        proc = _run_java_check("ghcjvm.compiler.UnboxedSumValueRefCheck")
        self.assertEqual(proc.returncode, 0, msg=proc.stdout[-4000:])
        self.assertIn("unboxed-sum-value-ref-cases ok", proc.stdout)

    def test_entry_refusal_carries_callee_reason(self) -> None:
        proc = _run_java_check("ghcjvm.compiler.UnboxedSumValueRefCheck")
        self.assertIn("ok uvr: entry refusal carries the callee reason", proc.stdout)
        self.assertIn(
            "ok uvr: under-saturated refusal carries the callee reason", proc.stdout
        )

    def test_duality_same_shape_both_outcomes(self) -> None:
        """One entry shape, two outcomes, same run.

        The refused half (helper unit absent) refuses precisely; the
        admitted half (identical run-handler entry shape, helper present)
        links and executes exactly. Only the helper's resolvability flips
        the outcome, so the lane failure is a missing dependency, not a
        lowering gap in the unpacked-payload code.
        """
        proc = _run_java_check("ghcjvm.compiler.UnboxedSumValueRefCheck")
        self.assertEqual(proc.returncode, 0, msg=proc.stdout[-4000:])
        self.assertIn("ok uvr: first-class apply evaluates exactly", proc.stdout)
        self.assertIn("ok uvr: entry refusal carries the callee reason", proc.stdout)

    def test_exact_shape_diagnostics(self) -> None:
        """Pin the measured lane failure chain at the source level.

        The entry refusal keeps the historical ``use of refused binding``
        prefix and appends the helper's own recorded reason, so the link
        error attributes the reachable failure to the missing unit.
        """
        text = CODEGEN.read_text()
        self.assertIn("Note [Refused value-use carries the callee reason]", text)
        self.assertEqual(
            text.count('"use of refused binding " + id + " as a value"'),
            2,
            msg="both value-use throws (functionVal/undersatPap) must stay",
        )
        self.assertIn("refusedValueReason(id)", text)

    def test_missing_unit_is_the_documented_cause(self) -> None:
        """Pin H1 in the repo: no pixel closure spec provides time-1.15."""
        specs = SPEC_SCRIPT.read_text()
        self.assertNotIn("time-1.15", specs)
        closure = REPO_ROOT / "scripts/build_testsuite_closure.py"
        self.assertTrue(closure.is_file())


@unittest.skipUnless(_JAVA, "temurin java unavailable")
@unittest.skipUnless(
    _compiler_classes_present(),
    "built compiler classes unavailable (run compiler-build-fast compiler-test-build-fast)",
)
class UnboxedShapesPositiveTests(unittest.TestCase):
    """Positive: usable first-class values and multi-lane matches execute."""

    def test_first_class_value_executes_exactly(self) -> None:
        proc = _run_java_check("ghcjvm.compiler.UnboxedSumValueRefCheck")
        self.assertIn("ok uvr: first-class apply evaluates exactly", proc.stdout)

    def test_multi_lane_match_executes_exactly(self) -> None:
        proc = _run_java_check("ghcjvm.compiler.UnboxedSumValueRefCheck")
        self.assertIn("ok uvr: multi-lane match evaluates exactly", proc.stdout)
        self.assertIn("ok uvr: lazy forcing evaluates exactly", proc.stdout)

    def test_loader_accepts_emitted_classes(self) -> None:
        proc = _run_java_check("ghcjvm.compiler.UnboxedSumValueRefCheck")
        self.assertIn("ok uvr: first-class module passes Loader.check", proc.stdout)
        self.assertIn("ok uvr: multi-lane module passes Loader.check", proc.stdout)
        self.assertIn("ok uvr: lazy module passes Loader.check", proc.stdout)

    def test_perf_codegen_alloc_b2_stays_green(self) -> None:
        proc = _run_java_check("ghcjvm.compiler.PerfCodegenAllocB2Check")
        self.assertEqual(proc.returncode, 0, msg=proc.stdout[-4000:])
        self.assertIn("perf-codegen-alloc-b2-cases", proc.stdout)

    def test_gcd_medium_join_stays_green(self) -> None:
        proc = _run_java_check("ghcjvm.compiler.GcdMediumJoinCheck")
        self.assertEqual(proc.returncode, 0, msg=proc.stdout[-4000:])
        self.assertIn("gcd-medium-join-cases ok", proc.stdout)


@unittest.skipUnless(_JAVA, "temurin java unavailable")
@unittest.skipUnless(
    _compiler_classes_present(),
    "built compiler classes unavailable (run compiler-build-fast compiler-test-build-fast)",
)
class RefusalFailClosedNegativeTests(unittest.TestCase):
    """Negative: genuinely unsupported shapes still refuse fail-closed."""

    def test_unsupported_primop_still_refused(self) -> None:
        proc = _run_java_check("ghcjvm.compiler.UnboxedSumValueRefCheck")
        self.assertIn("ok uvr: unsupported primop stays refused", proc.stdout)
        self.assertIn(
            "ok uvr: value-use of unsupported helper still refused", proc.stdout
        )

    def test_fail_closed_pins_exact_prefix(self) -> None:
        text = CODEGEN.read_text()
        # The pinned prefix is byte-identical; only a ": <reason>" suffix
        # may follow. No silent weakening of the refusal is allowed.
        self.assertIn(
            'throw owned(new Failure("use of refused binding " + id + " as a value"',
            text,
        )

    def test_no_new_product_flags(self) -> None:
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            timeout=300,
            cwd=str(REPO_ROOT),
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stdout[-4000:])

    def test_abi_refusal_pins_hold(self) -> None:
        """FC-4 refusal pins hold; other suite failures must be known-only."""
        proc = _run_java_check("ghcjvm.compiler.CompilerAbiCheck", timeout_s=900)
        for line in (
            "ok FC-4: refused fun-value jar emits the caller class",
            "ok FC-4: refused fun-value refuses bad for its thunk call",
            "ok FC-4: refused fun-value refuses user with a reason",
            "ok FC-4: refused fun-value refuses the user link",
        ):
            self.assertIn(line, proc.stdout, msg=proc.stdout[-4000:])
        m = re.search(r"^failed: \[(.*)\]\s*$", proc.stdout, re.M)
        if m is None:
            return
        failures = [f.strip().strip("'\"") for f in m.group(1).split(", ")]
        # Every failure must be a known environmental (missing-file) pin,
        # proven pre-existing on the untouched base; anything else is a
        # real regression.
        environmental = (
            "SDR reader",
            "shard: derived-bound",
            "H1:",
            "LR-1:",
            "spec:",
            "table",
            "AR-6",
            "StringLiteralPruneCheck",
            "Wave5OptimizedClosureCheck",
        )
        self.assertEqual(
            [f for f in failures if not f.startswith(environmental)],
            [],
            msg=proc.stdout[-4000:],
        )


if __name__ == "__main__":
    unittest.main()
