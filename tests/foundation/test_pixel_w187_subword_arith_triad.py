# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w187-01 subword-arith slice.

Defect (IntFamily 64-bit signed division): ``quotInt#`` and ``quotRemInt#``
silently wrapped the single unrepresentable quotient row
``Long.MIN_VALUE / -1`` (the JVM ``ldiv`` wraps per JLS 15.17.2, the x86
``idiv`` #DE analogue). The pinned native compiler (GHC 9.8.4 bindist,
aarch64-darwin, observed ``./w187_oracle3``) raises ``arithmetic overflow``
on ``quot (minBound :: Int) (-1)`` while ``rem (minBound :: Int) (-1)``
stays ``0``; the narrow lanes agree asymmetrically (``quot`` raises,
``rem`` is ``0`` for Int8/16/32). Pre-fix emission probe (``QuotProbe``
against the pre-fix ``compiler-build-fast`` classes, ``-Xverify:all``)::

    quotInt#(-9223372036854775808,-1) = -9223372036854775808   (wrapped; must raise)
    quotRemInt#(-9223372036854775808,-1) = (-9223372036854775808,0)  (must raise)

Fix (``jvm/compiler/src/ghcjvm/compiler/IntFamily.java`` only):
``truncQuot``/``truncQuotRem`` guard exactly the ``(MIN_VALUE, -1)`` row
with two forward jumps into an outlined cold ``ArithmeticException``
(same carrier and cold-block discipline as
``WordQuotRem2Family`` quotient overflow), before any result store.
``remInt#`` is untouched: the native oracle defines ``0`` there and the
raw ``lrem`` already yields it, so guarding ``rem`` would over-refuse.
Recorded native oracle rows (``w187_oracle3``, exit 0)::

    quot64 MIN -1 => RAISED arithmetic overflow | rem64 MIN -1 => 0
    timesInt2 2 3 => (0,0,6) | MAX 2 => (1,0,-2) | m1 m1 => (0,0,1)
    mulMayOflo MAX 2 => 1 | m1 m1 => 0 | 2 3 => 0
    addC MAX 1 => (MIN,1) | m1 1 => (0,0) | subC MIN 1 => (MAX,1)
    quotI8/16/32 MIN -1 => RAISED | remI8/16/32 => 0
    quotW16 MAX 1 => 65535 | quotW32 MAX 3 => 1431655765

The sibling lanes were verified correct, not changed, and are pinned
here: ``addIntC#``/``subIntC#`` overflow-carry grids, ``timesInt2#`` /
``mulIntMayOflo#`` flags, narrow 8/16/32 sign/zero-extension with
ordinary quot/rem agreement (``SizedQuotRemCheck`` exhaustive 8-bit
sweeps, ``IntegerArithmeticCheck`` 512-case xorshift overflow grids,
``IntegerWideCheck`` 32-bit lanes), ``MinMaxFamily`` NaN/zero policy,
and ``NarrowByteArrayCasFamily`` low-bit truncation with sign-extended
witnesses. No benchmark, symbol, or test name participates in any
emitter; zero new flags.

Scope (``INV-TEST-001..004``): the Python trunc-division oracle below is
independent of the emitters (plain integer arithmetic, no JVM); the
native rows above are the second oracle. Class identity is by exact
``ok``/``PASS`` marker lines from the existing harnesses, never by
timing or stdout volume.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

INT_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "IntFamily.java"
MINMAX_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "MinMaxFamily.java"
NARROW_BACAS_FAMILY = (
    ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "NarrowByteArrayCasFamily.java"
)

BUILD = ROOT / ".build"
RTS_CLASSES = BUILD / "jvm" / "rts"
COMPILER_CLASSES = BUILD / "jvm" / "compiler"
TEST_CLASSES = BUILD / "jvm" / "compiler-test"

CHECK_TIMEOUT_S = 280
PROBE_TIMEOUT_S = 180

LONG_MIN = -(1 << 63)
LONG_MAX = (1 << 63) - 1

QUOT_ROWS: list[tuple[int, int]] = [
    (LONG_MIN, -1), (LONG_MIN, 1), (LONG_MAX, -1),
    (LONG_MIN, LONG_MIN), (-1, LONG_MIN),
    (-7, 3), (7, -3), (7, 3), (LONG_MAX, LONG_MAX),
    (0, -1), (0, 1), (1, 0), (LONG_MIN, 0), (7, 0),
]
REM_ROWS: list[tuple[int, int]] = [
    (LONG_MIN, -1), (LONG_MIN, 1), (LONG_MAX, -1),
    (-7, 3), (7, -3), (7, 3), (LONG_MIN, LONG_MIN),
    (0, 5), (1, 0), (LONG_MIN, 0), (7, 0),
]
PAIR_ROWS: list[tuple[int, int]] = [
    (LONG_MIN, -1), (-7, 3), (7, -3), (LONG_MIN, 1),
    (LONG_MAX, -1), (7, 0), (0, 0), (LONG_MIN, LONG_MIN),
]

PROBE_CLASS = "W187QuotProbe"


def _probe_source() -> str:
    """Emit quot/rem/pair rows through the IntFamily emitters; verify first."""
    quot = ",\n        ".join(f"{{{a}L, {b}L}}" for a, b in QUOT_ROWS)
    rem = ",\n        ".join(f"{{{a}L, {b}L}}" for a, b in REM_ROWS)
    pair = ",\n        ".join(f"{{{a}L, {b}L}}" for a, b in PAIR_ROWS)
    return f"""package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;

/** w187-01 probe: IntFamily signed-quotient edges (scratch shape, kept inline). */
public final class {PROBE_CLASS} {{
  private {PROBE_CLASS}() {{}}

  private static final long[][] QUOT = {{
        {quot}
  }};
  private static final long[][] REM = {{
        {rem}
  }};
  private static final long[][] PAIR = {{
        {pair}
  }};

  private static MethodHandle emitSingle(String name) throws Throwable {{
    Primops.Emitter emitter = new IntFamily().emitters().get(name);
    if (emitter == null) {{
      throw new AssertionError("missing family emitter: " + name);
    }}
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W187QuotSingleStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_long,
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {{
          emitter.emit(cb, new int[] {{0, 2}}, new int[] {{4}});
          cb.lload(4);
          cb.lreturn();
        }}));
    if (!ClassFile.of().verify(bytes).isEmpty()) {{
      throw new AssertionError("verification failed: " + name);
    }}
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class, long.class));
  }}

  private static MethodHandle emitPair(String name) throws Throwable {{
    Primops.Emitter emitter = new IntFamily().emitters().get(name);
    if (emitter == null) {{
      throw new AssertionError("missing family emitter: " + name);
    }}
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W187QuotPairStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {{
          emitter.emit(cb, new int[] {{0, 2}}, new int[] {{4, 6}});
          cb.iconst_2();
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup();
          cb.iconst_0();
          cb.lload(4);
          cb.lastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(6);
          cb.lastore();
          cb.areturn();
        }}));
    if (!ClassFile.of().verify(bytes).isEmpty()) {{
      throw new AssertionError("verification failed: " + name);
    }}
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long[].class, long.class, long.class));
  }}

  private static void single(String name, long a, long b) throws Throwable {{
    MethodHandle op = emitSingle(name);
    try {{
      long got = (long) op.invokeExact(a, b);
      System.out.println(name + "(" + a + "," + b + ") = " + got);
    }} catch (ArithmeticException e) {{
      System.out.println(name + "(" + a + "," + b + ") RAISED " + e.getMessage());
    }}
  }}

  private static void pair(String name, long a, long b) throws Throwable {{
    MethodHandle op = emitPair(name);
    try {{
      long[] got = (long[]) op.invokeExact(a, b);
      System.out.println(name + "(" + a + "," + b + ") = (" + got[0] + "," + got[1] + ")");
    }} catch (ArithmeticException e) {{
      System.out.println(name + "(" + a + "," + b + ") RAISED " + e.getMessage());
    }}
  }}

  public static void main(String[] args) throws Throwable {{
    if (args.length != 0) {{
      System.err.println("usage: {PROBE_CLASS} takes no arguments");
      System.exit(2);
    }}
    int verified = 0;
    for (long[] row : QUOT) {{
      single("quotInt#", row[0], row[1]);
      verified++;
    }}
    for (long[] row : REM) {{
      single("remInt#", row[0], row[1]);
      verified++;
    }}
    for (long[] row : PAIR) {{
      pair("quotRemInt#", row[0], row[1]);
      verified++;
    }}
    System.out.println("{PROBE_CLASS}: every class verified, " + verified + " rows");
  }}
}}
"""


def _wrap64(value: int) -> int:
    """Two's-complement 64-bit wrap (independent of the emitters)."""
    value &= (1 << 64) - 1
    return value - (1 << 64) if value >= (1 << 63) else value


def _expected_line(op: str, a: int, b: int) -> str:
    """Independent trunc-division oracle with the native raise contract."""
    tag = f"{op}({a},{b})"
    if op in ("quotInt#", "quotRemInt#") and b == -1 and a == LONG_MIN:
        return f"{tag} RAISED {op}: signed quotient overflow"
    if b == 0:
        return f"{tag} RAISED / by zero"
    magnitude = abs(a) // abs(b)
    quotient = -magnitude if (a < 0) != (b < 0) else magnitude
    if op == "quotInt#":
        return f"{tag} = {quotient}"
    remainder = a - quotient * b
    if op == "remInt#":
        return f"{tag} = {remainder}"
    return f"{tag} = ({quotient},{remainder})"


def _jdk() -> tuple[str, str] | None:
    """(java, javac) from JAVA_HOME else PATH, else None."""
    home = os.environ.get("JAVA_HOME")
    if home:
        java, javac = Path(home) / "bin" / "java", Path(home) / "bin" / "javac"
        if java.is_file() and javac.is_file():
            return str(java), str(javac)
    java, javac = shutil.which("java"), shutil.which("javac")
    if java is not None and javac is not None:
        return java, javac
    return None


def _have_classes() -> str | None:
    """None when the built compiler+RTS classes exist, else a skip reason."""
    if _jdk() is None:
        return "no JDK (JAVA_HOME/bin or PATH java+javac)"
    for classes in (RTS_CLASSES, COMPILER_CLASSES, TEST_CLASSES):
        if not classes.is_dir():
            return f"{classes.relative_to(ROOT)} not built here"
    return None


def _run_child(argv: list[str], timeout_s: int, cwd: Path | None = None) -> tuple[int, str]:
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(cwd or ROOT),
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def run_probe(extra_args: list[str]) -> tuple[int, str]:
    """Compile the inline probe once per call under tmp, run under -Xverify:all."""
    jdk = _jdk()
    assert jdk is not None
    java, javac = jdk
    with tempfile.TemporaryDirectory(prefix="w187-quot-probe-") as tmp:
        src = Path(tmp) / f"{PROBE_CLASS}.java"
        src.write_text(_probe_source(), encoding="utf-8")
        code, out = _run_child(
            [javac, "-cp",
             os.pathsep.join([str(COMPILER_CLASSES), str(RTS_CLASSES)]),
             "-d", tmp, str(src)],
            PROBE_TIMEOUT_S,
        )
        if code != 0:
            return code, f"probe javac failed:\n{out}"
        cp = os.pathsep.join([tmp, str(COMPILER_CLASSES), str(RTS_CLASSES)])
        return _run_child(
            [java, "-Xmx1g", "-Xverify:all", "-cp", cp,
             f"ghcjvm.compiler.{PROBE_CLASS}", *extra_args],
            PROBE_TIMEOUT_S,
        )


def run_check(main: str, args: list[str]) -> tuple[int, str]:
    """Run a prebuilt compiler-test harness under -Xverify:all."""
    jdk = _jdk()
    assert jdk is not None
    cp = os.pathsep.join(
        [str(TEST_CLASSES), str(COMPILER_CLASSES), str(RTS_CLASSES)])
    return _run_child(
        [jdk[0], "-Xmx1g", "-Xverify:all", "-cp", cp, main, *args],
        CHECK_TIMEOUT_S,
    )


def probe_lines(output: str, op: str) -> list[str]:
    """Exact probe result lines for one emitter (raises and values alike)."""
    return [line for line in output.splitlines()
            if line.startswith(f"{op}(")]


class SubwordArithRegressionTests(unittest.TestCase):
    """Regression leg: the wrapped MIN/-1 quotient shape stays gone."""

    def test_quot_min_neg1_raises(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        self.assertIn(
            f"quotInt#({LONG_MIN},-1) RAISED quotInt#: signed quotient overflow",
            output,
            "regression: quotInt#(MIN,-1) no longer raises "
            f"(pre-fix it wrapped to {LONG_MIN}):\n{output}")

    def test_quotrem_min_neg1_raises_before_store(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        self.assertIn(
            f"quotRemInt#({LONG_MIN},-1) RAISED quotRemInt#: signed quotient overflow",
            output,
            "regression: quotRemInt#(MIN,-1) no longer raises "
            f"(pre-fix it stored ({LONG_MIN},0)):\n{output}")

    def test_rem_min_neg1_stays_zero(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        self.assertIn(
            f"remInt#({LONG_MIN},-1) = 0",
            output,
            "regression: remInt#(MIN,-1) drifted from the native 0 "
            "(quot raises there; rem must not):\n{output}")

    def test_div_zero_carrier_preserved(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        for needle in (f"quotInt#(7,0) RAISED / by zero",
                       f"remInt#(7,0) RAISED / by zero",
                       "quotRemInt#(7,0) RAISED / by zero"):
            self.assertIn(needle, output,
                          f"regression: divide-by-zero carrier drifted ({needle}):\n{output}")

    def test_probe_verifies_every_class(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"regression: probe failed:\n{output}")
        total = len(QUOT_ROWS) + len(REM_ROWS) + len(PAIR_ROWS)
        self.assertIn(
            f"{PROBE_CLASS}: every class verified, {total} rows", output,
            "regression: probe verify leg missing:\n{output}")

    def test_narrow_cas_sign_witness_legs(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        for mode in ("family", "runtime", "registered"):
            code, output = run_check(
                "ghcjvm.compiler.NarrowByteArrayCasFamilyCheck", [mode])
            self.assertEqual(
                code, 0,
                f"regression: narrowbacas {mode} leg failed:\n{output}")
        code, output = run_check(
            "ghcjvm.compiler.NarrowByteArrayCasFamilyCheck", ["runtime"])
        for needle in ("pinned=false", "pinned=true"):
            self.assertIn(needle, output,
                          f"regression: narrowbacas heap/pinned leg missing ({needle}):\n{output}")

    def test_minmax_harness_still_passes(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_check("ghcjvm.compiler.MinMaxCheck", [])
        self.assertEqual(code, 0, f"regression: MinMaxCheck failed:\n{output}")
        self.assertIn("minmax checks passed", output,
                      f"regression: minmax pass marker missing:\n{output}")


class SubwordArithPositiveTests(unittest.TestCase):
    """Positive (+) leg: boundary rows agree with the independent oracle."""

    def test_probe_matches_trunc_oracle(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"positive: probe failed:\n{output}")
        for op, rows in (("quotInt#", QUOT_ROWS), ("remInt#", REM_ROWS),
                         ("quotRemInt#", PAIR_ROWS)):
            got = probe_lines(output, op)
            want = [_expected_line(op, a, b) for a, b in rows]
            self.assertEqual(
                got, want,
                f"positive: {op} drifted from the trunc-division oracle")

    def test_carry_overflow_grids(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        for args in ([], ["--registered"]):
            code, output = run_check(
                "ghcjvm.compiler.IntegerArithmeticCheck", args)
            self.assertEqual(
                code, 0,
                f"positive: IntegerArithmeticCheck{args} failed:\n{output}")
            for needle in ("ok addIntC# verified emit/run",
                           "ok subIntC# verified emit/run",
                           "ok quotRemInt8# verified emit/run",
                           "ok quotRemWord16# verified emit/run"):
                self.assertIn(needle, output,
                              f"positive: harness leg missing ({needle}):\n{output}")

    def test_narrow_word_lanes(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        for args in ([], ["--registered"]):
            code, output = run_check(
                "ghcjvm.compiler.SizedQuotRemCheck", args)
            self.assertEqual(
                code, 0,
                f"positive: SizedQuotRemCheck{args} failed:\n{output}")
            self.assertIn("PASS cases=134960", output,
                          f"positive: narrow sweep count drifted:\n{output}")
        code, output = run_check("ghcjvm.compiler.IntegerWideCheck",
                                 ["--registered"])
        self.assertEqual(
            code, 0, f"positive: IntegerWideCheck failed:\n{output}")
        for needle in ("ok timesInt2# verified emit/run against BigInteger",
                       "ok quotRemInt32# verified emit/run against BigInteger",
                       "ok quotRemWord32# verified emit/run against BigInteger"):
            self.assertIn(needle, output,
                          f"positive: wide leg missing ({needle}):\n{output}")


class SubwordArithNegativeTests(unittest.TestCase):
    """Negative (-) leg: out-of-contract shapes fail closed."""

    @staticmethod
    def _code_text(path: Path) -> str:
        """Source minus comments: prose may cite the case, code must not."""
        text = path.read_text(encoding="utf-8")
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        return "\n".join(
            line.split("//", 1)[0] for line in text.splitlines())

    def test_no_test_name_special_casing(self) -> None:
        for path in (INT_FAMILY, MINMAX_FAMILY, NARROW_BACAS_FAMILY):
            text = self._code_text(path)
            for needle in ("w187", "W187", "subword_arith", "pixel_"):
                self.assertNotIn(needle, text,
                                 f"negative: test-name special-casing in {path.name}")

    def test_no_phantom_width(self) -> None:
        for path in (INT_FAMILY, MINMAX_FAMILY, NARROW_BACAS_FAMILY):
            text = self._code_text(path)
            for needle in ("Word9", "Int9", "Word17", "Int17"):
                self.assertNotIn(needle, text,
                                 f"negative: phantom width in {path.name}")

    def test_probe_refuses_arguments(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, _ = run_probe(["bogus"])
        self.assertNotEqual(code, 0,
                            "negative: the probe accepted a bogus argument")

    def test_rem_must_not_raise_on_min_neg1(self) -> None:
        # Guards against over-correction: a MIN/-1 guard on remInt# would
        # refuse a natively defined 0 (the native oracle stays 0 there).
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"negative: probe failed:\n{output}")
        lines = probe_lines(output, "remInt#")
        hits = [line for line in lines
                if line.startswith(f"remInt#({LONG_MIN},-1)")]
        self.assertEqual(hits, [f"remInt#({LONG_MIN},-1) = 0"],
                         f"negative: remInt#(MIN,-1) must stay a defined 0:\n{output}")

    def test_overflow_messages_name_the_primop(self) -> None:
        reason = _have_classes()
        if reason is not None:
            self.skipTest(reason)
        code, output = run_probe([])
        self.assertEqual(code, 0, f"negative: probe failed:\n{output}")
        for op in ("quotInt#", "quotRemInt#"):
            hits = [line for line in probe_lines(output, op) if "RAISED" in line]
            self.assertTrue(
                hits, f"negative: {op} lost its raise leg:\n{output}")
            for line in hits:
                if "/ by zero" in line:
                    continue
                self.assertIn(f"{op}: signed quotient overflow", line,
                              f"negative: {op} overflow names no primop:\n{output}")


if __name__ == "__main__":
    unittest.main()
