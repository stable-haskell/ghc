# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the pixel temurin branch-range fix.

Defect: the saturated ``integerGcd`` call-site leg in
``emitIntegerCallSite`` (``jvm/compiler/src/ghcjvm/compiler/Codegen.java``)
emitted ``goto mediumBC`` while ``mediumBC`` was bound only inside the
sibling compare/binary legs. Any saturated ``integerGcd`` call in a
document carrying IP/IN descriptors -- live:
``GHC.Internal.Real`` ``b66(Fiber)`` under ``-O1``, via ``gcd`` -- failed
class construction with ``branch target out of bytecode range``.

Fix (general, zero new flags): the GCD leg binds its own medium/done
join inline (``labelBinding(mediumBC)``, ``emitIntegerFastBinary``,
``labelBinding(doneBC)``, falling straight into the medium with no
skip-over since ``outRef`` is computed only by the medium call). Without
IP/IN descriptors the medium path cannot pack wide results, so the leg
fails closed to the normal call (``goto slow``).

Scope (``INV-TEST-001..004``): this triad pins the GCD-leg source shape
plus the fast ``GcdMediumJoinCheck`` Java harness -- which compiles the
saturated-``gcd`` document, runs ``Loader.check``, and evaluates
``gcd(12, 8)`` exactly -- in both JVM modes under ``-Xverify:all``.
Full end-to-end JAR acceptance stays with the pixel campaign.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CODEGEN = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Codegen.java"
CHECK_SRC = (
    ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
    / "GcdMediumJoinCheck.java"
)

BUILD = ROOT / ".build"
RTS_CLASSES = BUILD / "jvm" / "rts"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
TEST_CLASSES = BUILD / "jvm" / "compiler-test"
CHECK_CLASS = TEST_CLASSES / "ghcjvm" / "compiler" / "GcdMediumJoinCheck.class"

CHECK_TIMEOUT_S = 300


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


def have_classes() -> str | None:
    """None when the built compiler+RTS+test classes exist, else a skip reason."""
    if java_bin() is None:
        return "no java on PATH and no JAVA_HOME java"
    for classes in (RTS_CLASSES, COMPILER_CLASSES, TEST_CLASSES):
        if not classes.is_dir():
            return f"{classes.relative_to(ROOT)} not built here"
    if not CHECK_CLASS.is_file():
        return "GcdMediumJoinCheck not built here (.build/jvm/compiler-test)"
    return None


def gcd_leg_text() -> str:
    """The GCD-leg block of emitIntegerCallSite."""
    text = CODEGEN.read_text(encoding="utf-8")
    marker = "bin == IntegerCallSiteIntrinsic.GCD"
    idx = text.find(marker)
    if idx < 0:
        raise AssertionError("GCD leg marker missing from Codegen.java")
    return text[idx:idx + 3000]


def run_gcd_check(extra_flags: list[str]) -> tuple[int, str]:
    """Run GcdMediumJoinCheck under -Xverify:all."""
    cp = os.pathsep.join(
        [str(TEST_CLASSES), str(COMPILER_CLASSES), str(RTS_CLASSES)])
    return run_child(
        [java_bin(), "-Xmx1g", "-Xverify:all", *extra_flags,
         "-cp", cp, "ghcjvm.compiler.GcdMediumJoinCheck"],
        CHECK_TIMEOUT_S,
    )


class BranchRangeRegressionTests(unittest.TestCase):
    """Regression leg: the exact unbound-``mediumBC`` failure is gone."""

    def test_gcd_leg_binds_own_medium_join(self) -> None:
        leg = gcd_leg_text()
        for needle in ("cb.labelBinding(mediumBC);",
                       "emitIntegerFastBinary(cb, bin,",
                       "cb.labelBinding(doneBC);"):
            self.assertIn(needle, leg,
                          f"regression: GCD leg lost its own join ({needle})")

    def test_no_sibling_goto_mediumBC(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        self.assertNotIn("goto_(mediumBC)", text,
                         "regression: jumping to a sibling leg's "
                         "mediumBC join is back")

    def test_gcd_check_passes_loader_and_runs(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_gcd_check([])
        self.assertEqual(
            code, 0, f"regression: GcdMediumJoinCheck failed:\n{output}")
        self.assertIn("gcd-medium-join-cases ok", output,
                      f"regression: harness did not pass:\n{output}")


class BranchRangePositiveTests(unittest.TestCase):
    """Positive (+) leg: the GCD medium path verifies and evaluates."""

    def test_gcd_check_passes_default(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_gcd_check([])
        self.assertEqual(
            code, 0, f"positive: default run failed:\n{output}")
        for needle in ("ok gcd: class builds (no branch-target-out-of-range)",
                       "ok gcd: gcd module passes Loader.check",
                       "ok gcd: medium path wired via IntegerFastOps.evalGcdOrNull",
                       "ok gcd: gcd(12, 8) is exact"):
            self.assertIn(needle, output,
                          f"positive: harness leg missing: {needle}\n{output}")

    def test_gcd_check_passes_allow_user_ffi(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_gcd_check(["-Dghcjvm.allowUserFfi=true"])
        self.assertEqual(
            code, 0, f"positive: allowUserFfi run failed:\n{output}")
        self.assertIn("gcd-medium-join-cases ok", output,
                      f"positive: harness did not pass:\n{output}")


class BranchRangeNegativeTests(unittest.TestCase):
    """Negative (-) leg: shapes outside the contract still fail closed."""

    def test_no_ip_in_fails_closed_to_slow(self) -> None:
        leg = gcd_leg_text()
        self.assertIn("cb.goto_(slow);", leg,
                      "negative: the no-IP/IN fail-closed to slow is gone")
        self.assertIn("fail closed to the normal call", leg,
                      "negative: the fail-closed contract comment is gone")

    def test_gcd_join_not_gated_on_user_ffi(self) -> None:
        leg = gcd_leg_text()
        self.assertNotIn("allowUserFfi", leg,
                         "negative: the GCD join grew an FFI-flag gate")
        self.assertIn("if (hasIPIN)", leg,
                      "negative: the hasIPIN guard is gone")

    def test_refusal_shape_stays_pinned(self) -> None:
        harness = CHECK_SRC.read_text(encoding="utf-8")
        self.assertIn("branch target out of bytecode range", harness,
                      "negative: the harness lost the live refusal shape")
        self.assertIn("Loader.check", harness,
                      "negative: the harness lost its Loader.check leg")


if __name__ == "__main__":
    unittest.main()
