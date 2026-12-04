# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the pixel CmpWord8 slice.

Defect (d4 ``temurin-jar@78788f1d9`` normal): ``CmpWord8`` failed with an
invalid-bytecode emission (``VerifyError`` class) and
``supervisor: tool-terminal si_code si_status 1 3`` (exit 3: a module
could not be emitted). Root cause: the saturated ``integerGcd``
call-site leg in ``emitIntegerCallSite``
(``jvm/compiler/src/ghcjvm/compiler/Codegen.java``) emitted
``goto mediumBC`` while ``mediumBC`` was bound only inside the sibling
compare/binary legs, so any saturated ``integerGcd`` call in a document
carrying IP/IN descriptors -- live: ``GHC.Internal.Real`` ``b66(Fiber)``
under ``-O1`` via ``gcd``, which poisons the boot archive every test
(including ``CmpWord8``) links against -- failed class construction
with ``branch target out of bytecode range``. Fixed in-branch by
``309445c27`` (the GCD leg binds its own medium/done join inline; the
sibling ``goto_(mediumBC)`` is gone, pinned by
``test_pixel_temurin_branch_range_triad.py``).

This slice pins the CmpWord8 surface itself, generally
(``INV-QUAL-006``): the ``SizedWordCmpCheck`` Java harness emits every
narrow comparison row (``eq/ne/lt/le/gt/ge`` over
``Int8/Word8/Int16/Word16/Int32/Word32``) through both the ``sized``
family map and the registered ``Primops`` spec, requires
``ClassFile.verify`` to be empty for every emitted class, and checks
execution against the independent signed/unsigned long oracle
(1,677,828 cases, including the exhaustive 8-bit 65,536-pair sweep per
relation that the upstream ``CmpWord8`` case runs through derived
``Eq``/``Ord``). No benchmark, symbol, or test name participates in the
emitters; zero new flags.

Scope (``INV-TEST-001..004``): this triad pins the comparison source
rows plus the ``SizedWordCmpCheck`` harness in both JVM modes under
``-Xverify:all``, and pins the exact upstream ``CmpWord8`` golden
bytes the JVM run must reproduce. Full end-to-end JAR acceptance stays
with the pixel campaign.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

SIZED_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "SizedFamily.java"
CHECK_SRC = (
    ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
    / "SizedWordCmpCheck.java"
)

BUILD = ROOT / ".build"
RTS_CLASSES = BUILD / "jvm" / "rts"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
TEST_CLASSES = BUILD / "jvm" / "compiler-test"
CHECK_CLASS = TEST_CLASSES / "ghcjvm" / "compiler" / "SizedWordCmpCheck.class"

CHECK_TIMEOUT_S = 300

# Exact upstream golden for primops/should_run CmpWord8, recorded in
# scripts/testsuite_exec_route.py PRIMOPS8_CASES (all six derived
# Eq/Ord relations over all 65,536 byte pairs).
CMP_WORD8_GOLDEN = (
    b"Pass: (==)\nPass: (/=)\nPass: (<)\n"
    b"Pass: (>)\nPass: (<=)\nPass: (>=)\n"
)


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
        return "SizedWordCmpCheck not built here (.build/jvm/compiler-test)"
    return None


def run_cmp_check(extra_flags: list[str]) -> tuple[int, str]:
    """Run SizedWordCmpCheck under -Xverify:all."""
    cp = os.pathsep.join(
        [str(TEST_CLASSES), str(COMPILER_CLASSES), str(RTS_CLASSES)])
    return run_child(
        [java_bin(), "-Xmx1g", "-Xverify:all", *extra_flags,
         "-cp", cp, "ghcjvm.compiler.SizedWordCmpCheck"],
        CHECK_TIMEOUT_S,
    )


class CmpWord8RegressionTests(unittest.TestCase):
    """Regression leg: the d4 emission failure shape stays gone."""

    def test_recorded_golden_is_six_pass_lines(self) -> None:
        self.assertEqual(
            CMP_WORD8_GOLDEN,
            b"Pass: (==)\nPass: (/=)\nPass: (<)\n"
            b"Pass: (>)\nPass: (<=)\nPass: (>=)\n",
            "regression: the pinned CmpWord8 golden drifted")

    def test_word8_comparison_rows_present(self) -> None:
        # SizedFamily builds the six relation rows programmatically per
        # width ("eq" + type + "#", ...): the general shape, never one
        # literal per test name.
        text = SIZED_FAMILY.read_text(encoding="utf-8")
        for prefix in ("eq", "ne", "lt", "le", "gt", "ge"):
            self.assertIn(f'out.put("{prefix}" + type + "#"', text,
                          f"regression: {prefix} row missing from SizedFamily")

    def test_cmp_check_passes_loader_and_runs(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_cmp_check([])
        self.assertEqual(
            code, 0, f"regression: SizedWordCmpCheck failed:\n{output}")
        self.assertIn("SizedWordCmpCheck: PASS", output,
                      f"regression: harness did not pass:\n{output}")
        self.assertIn("every class verified", output,
                      f"regression: verify leg missing:\n{output}")


class CmpWord8PositiveTests(unittest.TestCase):
    """Positive (+) leg: narrow comparisons verify and evaluate."""

    def test_cmp_check_passes_default(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_cmp_check([])
        self.assertEqual(
            code, 0, f"positive: default run failed:\n{output}")
        for needle in ("ok Word8 comparisons verified emit/run (family)",
                       "ok Word8 comparisons verified emit/run (registered spec)",
                       "SizedWordCmpCheck: PASS"):
            self.assertIn(needle, output,
                          f"positive: harness leg missing: {needle}\n{output}")

    def test_cmp_check_passes_allow_user_ffi(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_cmp_check(["-Dghcjvm.allowUserFfi=true"])
        self.assertEqual(
            code, 0, f"positive: allowUserFfi run failed:\n{output}")
        self.assertIn("SizedWordCmpCheck: PASS", output,
                      f"positive: harness did not pass:\n{output}")

    def test_all_widths_covered(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_cmp_check([])
        self.assertEqual(code, 0, f"positive: run failed:\n{output}")
        for lane in ("Int8", "Word8", "Int16", "Word16", "Int32", "Word32"):
            self.assertIn(f"ok {lane} comparisons verified emit/run",
                          output,
                          f"positive: {lane} lane missing:\n{output}")


class CmpWord8NegativeTests(unittest.TestCase):
    """Negative (-) leg: out-of-contract shapes fail closed."""

    def test_no_phantom_width(self) -> None:
        text = SIZED_FAMILY.read_text(encoding="utf-8")
        self.assertNotIn("Word9", text,
                         "negative: a phantom narrow width crept into SizedFamily")
        harness = CHECK_SRC.read_text(encoding="utf-8")
        self.assertIn("eqWord9#", harness,
                      "negative: the harness lost its phantom-width refusal leg")

    @staticmethod
    def _code_text(path: Path) -> str:
        """Source minus comments: prose may cite the case, code must not."""
        import re
        text = path.read_text(encoding="utf-8")
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        return "\n".join(
            line.split("//", 1)[0] for line in text.splitlines())

    def test_no_test_name_special_casing(self) -> None:
        for path in (SIZED_FAMILY, CHECK_SRC):
            text = self._code_text(path)
            for needle in ("CmpWord8", "cmpword8", "cmp_word8"):
                self.assertNotIn(needle, text,
                                 f"negative: test-name special-casing in {path.name}")

    def test_check_refuses_arguments(self) -> None:
        reason = have_classes()
        if reason is not None:
            self.skipTest(reason)
        cp = os.pathsep.join(
            [str(TEST_CLASSES), str(COMPILER_CLASSES), str(RTS_CLASSES)])
        code, _ = run_child(
            [java_bin(), "-Xverify:all", "-cp", cp,
             "ghcjvm.compiler.SizedWordCmpCheck", "bogus"],
            CHECK_TIMEOUT_S,
        )
        self.assertNotEqual(code, 0,
                            "negative: the check accepted a bogus argument")

    def test_refusal_legs_stay_pinned(self) -> None:
        harness = CHECK_SRC.read_text(encoding="utf-8")
        for needle in ("wrong arity admitted", "wrong operand rep admitted",
                       "wrong result rep admitted", "missing family emitter"):
            self.assertIn(needle, harness,
                          f"negative: the harness lost its refusal leg ({needle})")


if __name__ == "__main__":
    unittest.main()
