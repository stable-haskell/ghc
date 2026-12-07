# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel float/double arithmetic slice (w190-08).

Audit of ``numeric/should_run`` (``arith*``) and ``libraries/base/tests``
(``readFloat``, ``enumDouble``, ``read-float-double``) primop lowering across
``FloatFamily``, ``DoubleFamily`` and ``FloatLaneLowering`` found one genuine
defect; every other ``-0.0``/NaN/overflow/``decodeFloat``/``decodeDouble`` /
precision-narrowing edge below was audited correct and is pinned here so it
cannot regress.

Defect: the two lowerings of ``fnmaddFloat#``/``fnmsubFloat#`` (and the
``Double#`` twins) fed *different* operand bits into the same single-rounding
``Math.fma``. The bit-lane families negated the first operand
(``fma(-x,y,z)`` / ``fma(-x,y,-z)``) while ``FloatLaneLowering.emitFpFma``
negates the second (``fma(x,-y,z)`` / ``fma(x,-y,-z)``). Finite values share
one real either way, so every finite observation agreed; but IEEE 754 leaves
NaN payload propagation to the implementation, and the two lanes propagated
*different* NaNs whenever ``x`` or ``y`` was NaN (``~7900`` bit mismatches
over the edge corpus, e.g. ``fnmaddFloat#(0, 0x7fc00000, 0)`` returned
``0x7fc00000`` from the bit lane and ``0xffc00000`` from the native lane).
The fix negates the second operand in both bit-lane families, so both lanes
feed bit-identical operands and agree under any propagation rule (NaN
observations stay predicates, never payloads, matching the repo oracles).

* Regression: the exact failing-first shape - the bit-lane FNM emitters must
  negate the *second* operand before ``fma`` (first-negation fails), the
  native FNM rows must keep negate-middle-before-``fma`` with no trailing
  negation, and warmed bit-lane/native-lane agreement over the NaN corpus
  must hold for all four FNM rows (fails pre-fix by the thousands).
* Positive (+): valid arities emit and verify; finite FMA matches ``Math.fma``
  bit-for-bit with exact-zero ``+0`` pins; bit/native lanes agree over
  ``-0.0``/subnormal/infinity/NaN edges for arithmetic, comparisons, ``sqrt``
  and conversions; narrowing ties-to-even/overflow/underflow match an
  independent exact-rational oracle; widening is exact; decodes match the
  ``StgPrimFloat.c`` integer algorithm over all subnormal shift counts, NaN
  payload sweeps and LCG volume; div-by-pow2 accepts exactly the in-range
  normal powers of either sign with exact reciprocal bits and refuses
  zeros/subnormals/infinities/NaNs/non-powers/out-of-range exponents, with
  ``x/P == x*(1/P)`` bit-identity; the repo emit/run legs for the touched
  rows stay green.
* Negative (-): corrupt slot shapes refuse fail-closed naming the exact
  primop; unknown ``emitFp*`` names refuse through the ``refuseFp*``
  defaults; malformed div-by-pow2 literals (non-primop, bad arity, non-hex,
  wrong kind) refuse with empty; decode emitters stay pure integer code with
  no ``Math`` call, FP opcode or float/double constant.
"""

from __future__ import annotations

import os
import re
import shutil
import struct
import subprocess
import tempfile
import unittest
from fractions import Fraction as F
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FLOAT_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "FloatFamily.java")
DOUBLE_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "DoubleFamily.java")
FLOAT_LANE = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
              / "compiler" / "FloatLaneLowering.java")

# op -> (physical arg slots, physical result slots), per the Primops Spec
# shapes (State# is zero-width and elided from both arrays).
FLOAT_ROWS = {
    "plusFloat#": (2, 1),
    "minusFloat#": (2, 1),
    "timesFloat#": (2, 1),
    "divideFloat#": (2, 1),
    "fmaddFloat#": (3, 1),
    "fmsubFloat#": (3, 1),
    "fnmaddFloat#": (3, 1),
    "fnmsubFloat#": (3, 1),
    "eqFloat#": (2, 1),
    "neFloat#": (2, 1),
    "ltFloat#": (2, 1),
    "leFloat#": (2, 1),
    "gtFloat#": (2, 1),
    "geFloat#": (2, 1),
    "negateFloat#": (1, 1),
    "fabsFloat#": (1, 1),
    "castFloatToWord32#": (1, 1),
    "castWord32ToFloat#": (1, 1),
    "sqrtFloat#": (1, 1),
    "float2Int#": (1, 1),
    "float2Double#": (1, 1),
    "decodeFloat_Int#": (1, 2),
}

DOUBLE_ROWS = {
    "+##": (2, 1),
    "-##": (2, 1),
    "*##": (2, 1),
    "/##": (2, 1),
    "fmaddDouble#": (3, 1),
    "fmsubDouble#": (3, 1),
    "fnmaddDouble#": (3, 1),
    "fnmsubDouble#": (3, 1),
    "==##": (2, 1),
    "/=##": (2, 1),
    "<##": (2, 1),
    "<=##": (2, 1),
    ">##": (2, 1),
    ">=##": (2, 1),
    "negateDouble#": (1, 1),
    "double2Int#": (1, 1),
    "sqrtDouble#": (1, 1),
    "fabsDouble#": (1, 1),
    "castDoubleToWord64#": (1, 1),
    "castWord64ToDouble#": (1, 1),
    "double2Float#": (1, 1),
    "decodeDouble_2Int#": (1, 4),
    "decodeDouble_Int64#": (1, 2),
}

ALL_ROWS: dict[str, tuple[str, int, int]] = {}
for _op, (_a, _r) in FLOAT_ROWS.items():
    ALL_ROWS[_op] = ("float", _a, _r)
for _op, (_a, _r) in DOUBLE_ROWS.items():
    ALL_ROWS[_op] = ("double", _a, _r)

FNM_ROWS = ("fnmaddFloat#", "fnmsubFloat#", "fnmaddDouble#", "fnmsubDouble#")

# Rows with a native-lane lowering (FloatLaneLowering.emitFp*): the harness
# instantiates both lanes, so both "emit verifies" and "native verifies"
# lines are required. Casts and decodes are bit-lane-only by construction.
NATIVE_OPS = {
    "plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#",
    "+##", "-##", "*##", "/##",
    "eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#",
    "==##", "/=##", "<##", "<=##", ">##", ">=##",
    "negateFloat#", "fabsFloat#", "sqrtFloat#",
    "negateDouble#", "fabsDouble#", "sqrtDouble#",
    "fmaddFloat#", "fmsubFloat#", "fnmaddFloat#", "fnmsubFloat#",
    "fmaddDouble#", "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#",
    "float2Double#", "double2Float#", "double2Int#", "float2Int#",
}


def round_half_even_frac(s):
    n, r = divmod(s.numerator, s.denominator)
    c = 2 * r - s.denominator
    if c > 0 or (c == 0 and (n & 1)):
        n += 1
    return n


def rn_to_float(frac, mant_bits, exp_bits):
    """Round an exact Fraction to binary32/64, round-to-nearest-even.

    Exact zero maps to +0 (the RN rule); nonzero underflow keeps the true
    sign; overflow maps to infinity. Callers handle signed zeros and NaNs.
    """
    if frac == 0:
        return 0
    emax = (1 << (exp_bits - 1)) - 1
    bias = emax
    sign = 1 if frac < 0 else 0
    a = abs(frac)
    e = a.numerator.bit_length() - a.denominator.bit_length()
    while F(2) ** e > a:
        e -= 1
    while F(2) ** (e + 1) <= a:
        e += 1
    if e > emax:
        return (sign << (mant_bits + exp_bits)) | (((1 << exp_bits) - 1) << mant_bits)
    if e >= 1 - emax:
        m = a / (F(2) ** e)
        mant_full = round_half_even_frac(m * (F(2) ** mant_bits))
        if mant_full >= (1 << (mant_bits + 1)):
            mant_full >>= 1
            e += 1
            if e > emax:
                return ((sign << (mant_bits + exp_bits))
                        | (((1 << exp_bits) - 1) << mant_bits))
        mant_mask = (1 << mant_bits) - 1
        return ((sign << (mant_bits + exp_bits)) | ((e + bias) << mant_bits)
                | (mant_full & mant_mask))
    q = round_half_even_frac(a * (F(2) ** (emax - 1 + mant_bits)))
    if q >= (1 << mant_bits):
        return (sign << (mant_bits + exp_bits)) | (1 << mant_bits)
    return (sign << (mant_bits + exp_bits)) | q


def double_bits_to_frac(bits):
    """Exact rational value of raw binary64 bits (finite nonzero only)."""
    raw = (bits >> 52) & 0x7FF
    if raw == 0:
        mant = bits & 0xFFFFFFFFFFFFF
        exp = -1074
    else:
        mant = (bits & 0xFFFFFFFFFFFFF) | 0x10000000000000
        exp = raw - 1075
    val = F(mant) * (F(2) ** exp)
    return -val if bits >> 63 else val


def narrow_expect(db):
    """Independent double2Float# oracle: (is_nan, expected_float_bits)."""
    if ((db >> 52) & 0x7FF) == 0x7FF and (db & 0xFFFFFFFFFFFFF):
        return (True, 0)
    if db in (0x0000000000000000, 0x8000000000000000):
        return (False, 0x00000000 if db == 0 else 0x80000000)
    if ((db >> 52) & 0x7FF) == 0x7FF:
        return (False, 0x7F800000 if db == 0x7FF0000000000000 else 0xFF800000)
    return (False, rn_to_float(double_bits_to_frac(db), 23, 8))


def widen_expect(fb):
    """Independent float2Double# oracle: exact widening (NaN -> predicate)."""
    if ((fb >> 23) & 0xFF) == 0xFF and (fb & 0x7FFFFF):
        return (True, 0)
    f = struct.unpack(">f", struct.pack(">I", fb))[0]
    return (False, struct.unpack(">Q", struct.pack(">d", float(f)))[0])


def int_to_float_expect(v, mant_bits, exp_bits):
    """Independent int2Float#/int2Double# oracle (exact rounding)."""
    return rn_to_float(F(v), mant_bits, exp_bits)


# double2Float# cases: (double bits, hand-verified float bits or None if NaN).
# Ties computed by hand: 1.0/1.000000059604644775390625 half -> even 0x3F800000.
NARROW_CASES = [
    (0x0000000000000000, 0x00000000),
    (0x8000000000000000, 0x80000000),
    (0x3FF0000000000000, 0x3F800000),
    (0xBFF0000000000000, 0xBF800000),
    (0x0000000000000001, None),  # oracle-computed (underflow to zero)
    (0x000FFFFFFFFFFFFF, None),  # oracle-computed (min subnormal double)
    (0x0010000000000000, None),  # oracle-computed (min normal double)
    (0x7FEFFFFFFFFFFFFF, 0x7F800000),  # max double overflows to +Inf
    (0xFFEFFFFFFFFFFFFF, 0xFF800000),
    (0x7FF0000000000000, 0x7F800000),
    (0xFFF0000000000000, 0xFF800000),
    (0x3FF0000001000000, 0x3F800000),  # 1+2^-25: tie, even side is 1.0
    (0x3FF0000020000000, None),  # just above the tie -> rounds up
    (0x3FF0000010000001, None),  # oracle-computed
    (0xBFF0000001000000, 0xBF800000),  # negative tie -> even
    (0x4000000000000000, 0x40000000),
    (0xC014000000000000, 0xC0A00000),
    (0x3FB999999999999A, 0x3DCCCCCD),
    (0x0000000000000100, None),  # oracle-computed
    (0x7FF8000000000000, None),  # NaN -> predicate
    (0xFFF8123456789ABC, None),  # NaN -> predicate
]

# float2Double# cases: raw float bits (NaN -> predicate, rest exact).
WIDEN_CASES = [
    0x00000000, 0x80000000, 0x3F800000, 0xBF800000, 0x00000001, 0x007FFFFF,
    0x00800000, 0x7F7FFFFF, 0x7F800000, 0xFF800000, 0x3DCCCCCD, 0xC0400000,
    0x7FC00000, 0xFFC12345,
]

# int2Float#/int2Double# cases: raw long values (exact rounding oracle).
INT_CONV_CASES = [
    0, 1, -1, 2**24 - 1, 2**24, 2**24 + 1, -(2**24) - 1,
    2**53 - 1, 2**53, 2**53 + 1, 2**63 - 1, -2**63,
    123456789, -987654321,
]


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _java() -> str:
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH, then Nix)."""
    home = os.environ.get("JAVA_HOME", "")
    if home and Path(home, "bin", "java").is_file():
        return str(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        return found
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


def _jdk_env() -> dict[str, str]:
    """Child env with the resolved JDK on PATH (javac + build script)."""
    env = _env()
    java = _java()
    jdk_bin = str(Path(java).parent)
    jdk_home = str(Path(java).parent.parent)
    env["PATH"] = jdk_bin + os.pathsep + env.get("PATH", "")
    env["JAVA_HOME"] = os.environ.get("JAVA_HOME", jdk_home)
    return env


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build compiler, compile the scratch probe, run it; cache stdout."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    env = _jdk_env()
    java = _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    # Rebuild through the repo fast path so the probe exercises the fix.
    proc = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w190-float-double-"))
    (tmp / "W190FloatDoubleProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W190FloatDoubleProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    narrow = ",".join("%x" % db for db, _ in NARROW_CASES)
    widen = ",".join("%x" % fb for fb in WIDEN_CASES)
    iconv = ",".join("%d" % v for v in INT_CONV_CASES)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx2g",
         "-Dw190.narrow=" + narrow, "-Dw190.widen=" + widen,
         "-Dw190.iconv=" + iconv,
         "-cp", cp + ":" + str(classes), "W190FloatDoubleProbe"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _HARNESS_OUT["out"] = out
    fails = [l for l in out.splitlines() if l.startswith("FAIL w190-float-double:")]
    if fails:
        raise AssertionError(
            "probe reported %d FAILs: %s"
            % (len(fails), "\n".join(fails[:20])))
    return out


def _run_check(cls: str) -> str:
    """Run one repo compiler check; the triad never weakens its assertions."""
    java = _java()
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)"
                % mod)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp, cls],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


HARNESS_JAVA = r"""
import ghcjvm.compiler.DoubleFamily;
import ghcjvm.compiler.FloatFamily;
import ghcjvm.compiler.FloatLaneLowering;
import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Primops;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

public final class W190FloatDoubleProbe {
  static final List<String> FAILURES = new ArrayList<>();
  static final Map<String, MethodHandle> STUBS = new LinkedHashMap<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w190-float-double: " + name);
    } else {
      System.out.println("FAIL w190-float-double: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static int[] slots(int base, int n) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = base + i * 2;
    }
    return s;
  }

  static Map<String, Primops.Emitter> emitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.putAll(new FloatFamily().emitters());
    out.putAll(new DoubleFamily().emitters());
    return out;
  }

  static MethodHandle bitStub(String op, Primops.Emitter e, int nargs, int nres)
      throws Exception {
    String key = "bit/" + op + "/" + nargs + "/" + nres;
    if (STUBS.containsKey(key)) {
      return STUBS.get(key);
    }
    ClassDesc owner = ClassDesc.of("W190FD" + Math.abs(key.hashCode()));
    ClassDesc word = ConstantDescs.CD_long;
    ClassDesc[] ptypes = new ClassDesc[nargs];
    java.util.Arrays.fill(ptypes, word);
    MethodTypeDesc type = MethodTypeDesc.of(word.arrayType(), ptypes);
    int[] argSlots = slots(9, nargs);
    int[] resSlots = slots(29, nres);
    byte[] bytes = ClassFile.of().build(owner, cl -> cl.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {
          for (int i = 0; i < nargs; i++) {
            cb.lload(i * 2);
            cb.lstore(argSlots[i]);
          }
          e.emit(cb, argSlots.clone(), resSlots.clone());
          cb.bipush(nres);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          for (int i = 0; i < nres; i++) {
            cb.dup();
            cb.bipush(i);
            cb.lload(resSlots[i]);
            cb.lastore();
          }
          cb.areturn();
        }));
    check(ClassFile.of().verify(bytes).isEmpty(), "positive emit verifies " + op,
        "verifier");
    Class<?>[] pcs = new Class<?>[nargs];
    java.util.Arrays.fill(pcs, long.class);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    MethodHandle h = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(long[].class, pcs));
    STUBS.put(key, h);
    return h;
  }

  static MethodHandle nativeArithStub(String op, int nargs, boolean isFloat, String kind)
      throws Exception {
    String key = "nat/" + op + "/" + kind;
    if (STUBS.containsKey(key)) {
      return STUBS.get(key);
    }
    ClassDesc owner = ClassDesc.of("W190FN" + Math.abs(key.hashCode()));
    ClassDesc word = ConstantDescs.CD_long;
    ClassDesc[] ptypes = new ClassDesc[nargs];
    java.util.Arrays.fill(ptypes, word);
    MethodTypeDesc type = MethodTypeDesc.of(word.arrayType(), ptypes);
    byte[] bytes = ClassFile.of().build(owner, cl -> cl.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {
          for (int i = 0; i < nargs; i++) {
            cb.lload(i * 2);
            if (isFloat) {
              FloatLaneLowering.emitLongBitsToFloat(cb);
            } else {
              FloatLaneLowering.emitLongBitsToDouble(cb);
            }
          }
          switch (kind) {
            case "binary" -> {
              FloatLaneLowering.emitFpBinary(op, cb);
              if (isFloat) {
                FloatLaneLowering.emitFloatToLongBits(cb);
              } else {
                FloatLaneLowering.emitDoubleToLongBits(cb);
              }
            }
            case "unary" -> {
              FloatLaneLowering.emitFpUnary(op, cb);
              if (isFloat) {
                FloatLaneLowering.emitFloatToLongBits(cb);
              } else {
                FloatLaneLowering.emitDoubleToLongBits(cb);
              }
            }
            case "fma" -> {
              FloatLaneLowering.emitFpFma(op, cb);
              if (isFloat) {
                FloatLaneLowering.emitFloatToLongBits(cb);
              } else {
                FloatLaneLowering.emitDoubleToLongBits(cb);
              }
            }
            case "cmp" -> {
              FloatLaneLowering.emitFpCmp(op, cb);
              var yes = cb.newLabel();
              var done = cb.newLabel();
              FloatLaneLowering.emitFpCmpBranch(op, cb, yes);
              cb.lconst_0();
              cb.goto_(done);
              cb.labelBinding(yes);
              cb.lconst_1();
              cb.labelBinding(done);
            }
            default -> throw new IllegalArgumentException(kind);
          }
          cb.lstore(60);
          cb.bipush(1);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup();
          cb.bipush(0);
          cb.lload(60);
          cb.lastore();
          cb.areturn();
        }));
    check(ClassFile.of().verify(bytes).isEmpty(), "positive native verifies " + op,
        "verifier");
    Class<?>[] pcs = new Class<?>[nargs];
    java.util.Arrays.fill(pcs, long.class);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    MethodHandle h = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(long[].class, pcs));
    STUBS.put(key, h);
    return h;
  }

  static MethodHandle nativeConvStub(String op, String inKind, String outKind)
      throws Exception {
    String key = "natc/" + op;
    if (STUBS.containsKey(key)) {
      return STUBS.get(key);
    }
    ClassDesc owner = ClassDesc.of("W190FC" + Math.abs(key.hashCode()));
    ClassDesc word = ConstantDescs.CD_long;
    MethodTypeDesc type = MethodTypeDesc.of(word.arrayType(), word);
    byte[] bytes = ClassFile.of().build(owner, cl -> cl.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {
          cb.lload(0);
          switch (inKind) {
            case "long" -> { }
            case "floatbits" -> FloatLaneLowering.emitLongBitsToFloat(cb);
            case "doublebits" -> FloatLaneLowering.emitLongBitsToDouble(cb);
            default -> throw new IllegalArgumentException(inKind);
          }
          FloatLaneLowering.emitFpConv(op, cb);
          switch (outKind) {
            case "long" -> { }
            case "floatbits" -> FloatLaneLowering.emitFloatToLongBits(cb);
            case "doublebits" -> FloatLaneLowering.emitDoubleToLongBits(cb);
            default -> throw new IllegalArgumentException(outKind);
          }
          cb.lstore(60);
          cb.bipush(1);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup();
          cb.bipush(0);
          cb.lload(60);
          cb.lastore();
          cb.areturn();
        }));
    check(ClassFile.of().verify(bytes).isEmpty(), "positive native verifies " + op,
        "verifier");
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    MethodHandle h = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(long[].class, long.class));
    STUBS.put(key, h);
    return h;
  }

  static OpE divOp(String name, String kind, String bits) {
    Lit lit = new Lit(kind, null, null, bits, null, null, null, null);
    Op op = new Op("primop", name, null, null, null, null, null);
    List<Rep> reps = List.of("double".equals(kind) ? Rep.DOUBLE : Rep.FLOAT);
    Lit one = new Lit(kind, null, null,
        "double".equals(kind) ? "3ff0000000000000" : "3f800000",
        null, null, null, null);
    return new OpE(op, List.of(new LitArg(one), new LitArg(lit)), reps, null);
  }

  static final long[] FEDGES = {0x00000000L, 0x80000000L, 0x3F800000L, 0xBF800000L,
      0x00000001L, 0x007FFFFFL, 0x00800000L, 0x7F7FFFFFL, 0x7F800000L, 0xFF800000L,
      0x7FC00000L, 0x7FC12345L, 0xFFC12345L, 0xFFFFFFFFL, 0x3DCCCCCDL, 0xC0400000L,
      0x33800000L, 0x4B7FFFFFL, 0x00000100L, 0x7F7FFFFEL};
  static final long[] DEDGES = {0x0000000000000000L, 0x8000000000000000L,
      0x3FF0000000000000L, 0xBFF0000000000000L, 0x0000000000000001L, 0x000FFFFFFFFFFFFFL,
      0x0010000000000000L, 0x7FEFFFFFFFFFFFFFL, 0x7FF0000000000000L, 0xFFF0000000000000L,
      0x7FF8000000000000L, 0x7FF8123456789ABCL, 0xFFF8123456789ABCL, 0xFFFFFFFFFFFFFFFFL,
      0x3FB999999999999AL, 0xC014000000000000L, 0x0000000000000100L, 0x7FEFFFFFFFFFFFFEL};
  // Quiet NaNs only: signalling NaNs are quieted by the JVM lane (a
  // documented transport limit), so exact-payload agreement pins qNaN
  // propagation only. Decodes still sweep every payload bit.
  static final long[] FNAN = {0x7FC00000L, 0x7FC12345L, 0xFFC12345L, 0xFFFFFFFFL,
      0x7FC00001L};
  static final long[] DNAN = {0x7FF8000000000000L, 0x7FF8123456789ABCL,
      0xFFF8123456789ABCL, 0xFFFFFFFFFFFFFFFFL, 0x7FF4000000000001L};
  static final long[] FFIN = {0x00000000L, 0x80000000L, 0x3F800000L, 0xBF800000L,
      0x7F7FFFFFL, 0x00000001L, 0x7F800000L, 0xFF800000L, 0x4B7FFFFFL};
  static final long[] DFIN = {0x0000000000000000L, 0x8000000000000000L,
      0x3FF0000000000000L, 0xBFF0000000000000L, 0x7FEFFFFFFFFFFFFFL,
      0x0000000000000001L, 0x7FF0000000000000L, 0xFFF0000000000000L,
      0xC014000000000000L};

  static long[] concat(long[] a, long[] b) {
    long[] o = new long[a.length + b.length];
    System.arraycopy(a, 0, o, 0, a.length);
    System.arraycopy(b, 0, o, a.length, b.length);
    return o;
  }

  static void finiteFma(Map<String, Primops.Emitter> emitters) throws Throwable {
    // Bit-exact against the same single-rounding call: pins plumbing and the
    // exact-zero +0 rule (negation never trails the fma).
    record Fma(String op, long x, long y, long z, long want, boolean nan) {}
    List<Fma> probes = List.of(
        new Fma("fmaddFloat#", 0x40000000L, 0x40400000L, 0x40800000L, 0x41200000L, false),
        new Fma("fmaddFloat#", 0x0L, 0x3F800000L, 0x80000000L, 0x0L, false),
        new Fma("fmaddFloat#", 0x7F7FFFFFL, 0x40000000L, 0x0L, 0x7F800000L, false),
        new Fma("fmaddFloat#", 0x7FC12345L, 0x3F800000L, 0x0L, 0L, true),
        new Fma("fmsubFloat#", 0x40000000L, 0x40400000L, 0x40800000L, 0x40000000L, false),
        new Fma("fmsubFloat#", 0x7FC12345L, 0x3F800000L, 0x80000000L, 0L, true),
        new Fma("fnmaddFloat#", 0x40000000L, 0x40400000L, 0x40800000L, 0xC0000000L, false),
        new Fma("fnmaddFloat#", 0x3F800000L, 0x3F800000L, 0x3F800000L, 0x0L, false),
        new Fma("fnmaddFloat#", 0x7FC12345L, 0x3F800000L, 0x0L, 0L, true),
        new Fma("fnmsubFloat#", 0x40000000L, 0x40400000L, 0x40800000L, 0xC1200000L, false),
        new Fma("fnmsubFloat#", 0x3F800000L, 0x3F800000L, 0xBF800000L, 0x0L, false),
        new Fma("fnmsubFloat#", 0x7FC12345L, 0x3F800000L, 0xBF800000L, 0L, true),
        new Fma("fmaddDouble#", 0x4000000000000000L, 0x4008000000000000L,
            0x4010000000000000L, 0x4024000000000000L, false),
        new Fma("fmaddDouble#", 0x0L, 0x3FF0000000000000L,
            0x8000000000000000L, 0x0L, false),
        new Fma("fmaddDouble#", 0x7FEFFFFFFFFFFFFFL, 0x4000000000000000L,
            0x0L, 0x7FF0000000000000L, false),
        new Fma("fmaddDouble#", 0x7FF8123456789ABCL, 0x3FF0000000000000L, 0x0L, 0L, true),
        new Fma("fmsubDouble#", 0x4000000000000000L, 0x4008000000000000L,
            0x4010000000000000L, 0x4000000000000000L, false),
        new Fma("fnmaddDouble#", 0x4000000000000000L, 0x4008000000000000L,
            0x4010000000000000L, 0xC000000000000000L, false),
        new Fma("fnmaddDouble#", 0x3FF0000000000000L, 0x3FF0000000000000L,
            0x3FF0000000000000L, 0x0L, false),
        new Fma("fnmaddDouble#", 0x7FF8123456789ABCL, 0x3FF0000000000000L, 0x0L, 0L, true),
        new Fma("fnmsubDouble#", 0x4000000000000000L, 0x4008000000000000L,
            0x4010000000000000L, 0xC024000000000000L, false),
        new Fma("fnmsubDouble#", 0x3FF0000000000000L, 0x3FF0000000000000L,
            0xBFF0000000000000L, 0x0L, false));
    for (Fma p : probes) {
      boolean isF = p.op().endsWith("Float#");
      long got = ((long[]) bitStub(p.op(), emitters.get(p.op()), 3, 1)
          .invokeExact(p.x(), p.y(), p.z()))[0];
      float rf = 0;
      double rd = 0;
      // Plumbing against the same single-rounding call. NaN payloads are
      // tier-dependent across call sites, so exact bits pin finite inputs
      // only; NaN inputs assert predicates below.
      if (!p.nan()) {
        boolean sub = p.op().contains("msub");
        boolean neg = p.op().contains("nm");
        if (isF) {
          float fx = Float.intBitsToFloat((int) p.x());
          float fy = Float.intBitsToFloat((int) p.y());
          float fz = Float.intBitsToFloat((int) p.z());
          rf = Math.fma(fx, neg ? -fy : fy, sub ? -fz : fz);
          check(got == (Float.floatToRawIntBits(rf) & 0xFFFFFFFFL),
              "positive fma-finite-exact",
              p.op() + " plumbing " + Long.toHexString(p.x()));
        } else {
          double dx = Double.longBitsToDouble(p.x());
          double dy = Double.longBitsToDouble(p.y());
          double dz = Double.longBitsToDouble(p.z());
          rd = Math.fma(dx, neg ? -dy : dy, sub ? -dz : dz);
          check(got == Double.doubleToRawLongBits(rd),
              "positive fma-finite-exact",
              p.op() + " plumbing " + Long.toHexString(p.x()));
        }
      } else {
        rf = Float.NaN;
        rd = Double.NaN;
      }
      if (p.nan()) {
        boolean isNaN = isF ? Float.isNaN(rf) : Double.isNaN(rd);
        check(isNaN, "positive fma-finite-exact", p.op() + " expected NaN");
        boolean gotNaN = isF ? Float.isNaN(Float.intBitsToFloat((int) got))
            : Double.isNaN(Double.longBitsToDouble(got));
        check(gotNaN, "positive fma-finite-exact", p.op() + " got NaN");
      } else {
        check(got == p.want(), "positive fma-finite-exact",
            p.op() + " want=" + Long.toHexString(p.want())
            + " got=" + Long.toHexString(got));
      }
      if (isF) {
        check((got & 0xFFFFFFFF00000000L) == 0,
            "positive float-lane-width zero-extends", p.op());
      }
    }
    System.out.println("ok w190-float-double: positive fma-finite-exact done");
  }

  static void laneAgreeArith(Map<String, Primops.Emitter> emitters) throws Throwable {
    String[] fBin = {"plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#"};
    for (String op : fBin) {
      MethodHandle b = bitStub(op, emitters.get(op), 2, 1);
      MethodHandle n = nativeArithStub(op, 2, true, "binary");
      for (long x : FEDGES) {
        for (long y : FEDGES) {
          long gb = ((long[]) b.invokeExact(x, y))[0];
          long gn = ((long[]) n.invokeExact(x, y))[0];
          check(gb == gn, "positive lane-agree-arith",
              op + " " + Long.toHexString(x) + " " + Long.toHexString(y));
        }
      }
    }
    String[] dBin = {"+##", "-##", "*##", "/##"};
    for (String op : dBin) {
      MethodHandle b = bitStub(op, emitters.get(op), 2, 1);
      MethodHandle n = nativeArithStub(op, 2, false, "binary");
      for (long x : DEDGES) {
        for (long y : DEDGES) {
          long gb = ((long[]) b.invokeExact(x, y))[0];
          long gn = ((long[]) n.invokeExact(x, y))[0];
          check(gb == gn, "positive lane-agree-arith",
              op + " " + Long.toHexString(x) + " " + Long.toHexString(y));
        }
      }
    }
    System.out.println("ok w190-float-double: positive lane-agree-arith done");
  }

  static void laneAgreeCompare(Map<String, Primops.Emitter> emitters) throws Throwable {
    String[] fCmp = {"eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#"};
    for (String op : fCmp) {
      MethodHandle b = bitStub(op, emitters.get(op), 2, 1);
      MethodHandle n = nativeArithStub(op, 2, true, "cmp");
      for (long x : FEDGES) {
        for (long y : FEDGES) {
          long gb = ((long[]) b.invokeExact(x, y))[0];
          long gn = ((long[]) n.invokeExact(x, y))[0];
          check(gb == gn, "positive lane-agree-compare",
              op + " " + Long.toHexString(x) + " " + Long.toHexString(y));
        }
      }
    }
    String[] dCmp = {"==##", "/=##", "<##", "<=##", ">##", ">=##"};
    for (String op : dCmp) {
      MethodHandle b = bitStub(op, emitters.get(op), 2, 1);
      MethodHandle n = nativeArithStub(op, 2, false, "cmp");
      for (long x : DEDGES) {
        for (long y : DEDGES) {
          long gb = ((long[]) b.invokeExact(x, y))[0];
          long gn = ((long[]) n.invokeExact(x, y))[0];
          check(gb == gn, "positive lane-agree-compare",
              op + " " + Long.toHexString(x) + " " + Long.toHexString(y));
        }
      }
    }
    System.out.println("ok w190-float-double: positive lane-agree-compare done");
  }

  static void laneAgreeSqrtConv(Map<String, Primops.Emitter> emitters) throws Throwable {
    MethodHandle b = bitStub("sqrtFloat#", emitters.get("sqrtFloat#"), 1, 1);
    MethodHandle n = nativeArithStub("sqrtFloat#", 1, true, "unary");
    for (long x : FEDGES) {
      long gb = ((long[]) b.invokeExact(x))[0];
      long gn = ((long[]) n.invokeExact(x))[0];
      check(gb == gn, "positive lane-agree-sqrt-conv", "sqrtFloat#");
    }
    b = bitStub("sqrtDouble#", emitters.get("sqrtDouble#"), 1, 1);
    n = nativeArithStub("sqrtDouble#", 1, false, "unary");
    for (long x : DEDGES) {
      long gb = ((long[]) b.invokeExact(x))[0];
      long gn = ((long[]) n.invokeExact(x))[0];
      check(gb == gn, "positive lane-agree-sqrt-conv", "sqrtDouble#");
    }
    String[][] convs = {
        {"float2Double#", "floatbits", "doublebits"},
        {"double2Float#", "doublebits", "floatbits"},
        {"double2Int#", "doublebits", "long"},
        {"float2Int#", "floatbits", "long"}};
    for (String[] c : convs) {
      Primops.Emitter owned = emitters.get(c[0]);
      MethodHandle bb = bitStub(c[0], owned, 1, 1);
      MethodHandle nn = nativeConvStub(c[0], c[1], c[2]);
      long[] corp = "floatbits".equals(c[1]) ? FEDGES : DEDGES;
      for (long x : corp) {
        long gb = ((long[]) bb.invokeExact(x))[0];
        long gn = ((long[]) nn.invokeExact(x))[0];
        check(gb == gn, "positive lane-agree-sqrt-conv", c[0]);
      }
    }
    // negate/fabs ride the native lane too: payload-exact sign flips both ways.
    String[][] negs = {{"negateFloat#", "true"}, {"fabsFloat#", "true"},
        {"negateDouble#", "false"}, {"fabsDouble#", "false"}};
    for (String[] u : negs) {
      boolean isF = Boolean.parseBoolean(u[1]);
      MethodHandle bb = bitStub(u[0], emitters.get(u[0]), 1, 1);
      MethodHandle nn = nativeArithStub(u[0], 1, isF, "unary");
      long[] corp = isF ? FEDGES : DEDGES;
      for (long x : corp) {
        long gb = ((long[]) bb.invokeExact(x))[0];
        long gn = ((long[]) nn.invokeExact(x))[0];
        check(gb == gn, "positive lane-agree-negfabs", u[0]);
      }
    }
    System.out.println("ok w190-float-double: positive lane-agree-negfabs done");
    // int2 lanes live outside the owned families; the owned native lane is
    // pinned here against JVM long semantics over edge magnitudes.
    String[][] iconvs = {
        {"int2Float#", "long", "floatbits"}, {"int2Double#", "long", "doublebits"}};
    long[] mags = {0L, 1L, -1L, 16777215L, 16777216L, 16777217L, -16777217L,
        4503599627370495L, 4503599627370496L, 4503599627370497L,
        Long.MAX_VALUE, Long.MIN_VALUE};
    for (String[] c : iconvs) {
      MethodHandle nn = nativeConvStub(c[0], c[1], c[2]);
      for (long v : mags) {
        long got = ((long[]) nn.invokeExact(v))[0];
        long want;
        if ("floatbits".equals(c[2])) {
          want = Float.floatToRawIntBits((float) v) & 0xFFFFFFFFL;
        } else {
          want = Double.doubleToRawLongBits((double) v);
        }
        check(got == want, "positive lane-agree-sqrt-conv", c[0] + " " + v);
      }
    }
    System.out.println("ok w190-float-double: positive lane-agree-sqrt-conv done");
  }

  static void negZeroOverflow(Map<String, Primops.Emitter> emitters) throws Throwable {
    record Z(String op, long x, long y, long want) {}
    List<Z> arith = List.of(
        new Z("plusFloat#", 0x0L, 0x80000000L, 0x0L),
        new Z("plusFloat#", 0x80000000L, 0x80000000L, 0x80000000L),
        new Z("minusFloat#", 0x0L, 0x80000000L, 0x0L),
        new Z("timesFloat#", 0x80000000L, 0x3F800000L, 0x80000000L),
        new Z("divideFloat#", 0x0L, 0xBF800000L, 0x80000000L),
        new Z("divideFloat#", 0x3F800000L, 0x80000000L, 0xFF800000L),
        new Z("divideFloat#", 0x0L, 0x0L, 0x7FC00000L),
        new Z("plusFloat#", 0x7F7FFFFFL, 0x7F7FFFFFL, 0x7F800000L),
        new Z("timesFloat#", 0x7F7FFFFFL, 0x40000000L, 0x7F800000L),
        new Z("timesFloat#", 0x00000001L, 0x3F000000L, 0x0L));
    for (Z z : arith) {
      long got = ((long[]) bitStub(z.op(), emitters.get(z.op()), 2, 1)
          .invokeExact(z.x(), z.y()))[0];
      if (z.want() == 0x7FC00000L) {
        check(Float.isNaN(Float.intBitsToFloat((int) got)),
            "positive neg-zero-overflow", z.op() + " 0/0 is NaN");
      } else {
        check(got == z.want(), "positive neg-zero-overflow",
            z.op() + " want=" + Long.toHexString(z.want())
            + " got=" + Long.toHexString(got));
      }
    }
    record D(String op, long x, long y, long want, boolean nan) {}
    List<D> darith = List.of(
        new D("+##", 0x0L, 0x8000000000000000L, 0x0L, false),
        new D("+##", 0x8000000000000000L, 0x8000000000000000L,
            0x8000000000000000L, false),
        new D("/##", 0x0L, 0xBFF0000000000000L, 0x8000000000000000L, false),
        new D("/##", 0x3FF0000000000000L, 0x0L, 0x7FF0000000000000L, false),
        new D("/##", 0x0L, 0x0L, 0L, true),
        new D("*##", 0x7FEFFFFFFFFFFFFFL, 0x4000000000000000L,
            0x7FF0000000000000L, false),
        new D("*##", 0x1L, 0x3FF0000000000000L, 0x1L, false));
    for (D z : darith) {
      long got = ((long[]) bitStub(z.op(), emitters.get(z.op()), 2, 1)
          .invokeExact(z.x(), z.y()))[0];
      if (z.nan()) {
        check(Double.isNaN(Double.longBitsToDouble(got)),
            "positive neg-zero-overflow", z.op() + " 0/0 is NaN");
      } else {
        check(got == z.want(), "positive neg-zero-overflow",
            z.op() + " want=" + Long.toHexString(z.want())
            + " got=" + Long.toHexString(got));
      }
    }
    // -0.0 through conversions, negation, fabs, sqrt and comparisons.
    long negF = ((long[]) bitStub("negateFloat#",
        emitters.get("negateFloat#"), 1, 1).invokeExact(0x80000000L))[0];
    check(negF == 0x0L, "positive neg-zero-overflow", "negateFloat# -0 -> +0");
    long negD = ((long[]) bitStub("negateDouble#",
        emitters.get("negateDouble#"), 1, 1)
        .invokeExact(0x8000000000000000L))[0];
    check(negD == 0x0L, "positive neg-zero-overflow", "negateDouble# -0 -> +0");
    long absF = ((long[]) bitStub("fabsFloat#",
        emitters.get("fabsFloat#"), 1, 1).invokeExact(0x80000000L))[0];
    check(absF == 0x0L, "positive neg-zero-overflow", "fabsFloat# -0 -> +0");
    long sqrtF = ((long[]) bitStub("sqrtFloat#",
        emitters.get("sqrtFloat#"), 1, 1).invokeExact(0x80000000L))[0];
    check(sqrtF == 0x80000000L, "positive neg-zero-overflow", "sqrtFloat# -0 -> -0");
    long sqrtD = ((long[]) bitStub("sqrtDouble#",
        emitters.get("sqrtDouble#"), 1, 1)
        .invokeExact(0x8000000000000000L))[0];
    check(sqrtD == 0x8000000000000000L, "positive neg-zero-overflow",
        "sqrtDouble# -0 -> -0");
    long f2d = ((long[]) bitStub("float2Double#",
        emitters.get("float2Double#"), 1, 1).invokeExact(0x80000000L))[0];
    check(f2d == 0x8000000000000000L, "positive neg-zero-overflow",
        "float2Double# -0 -> -0");
    long d2f = ((long[]) bitStub("double2Float#",
        emitters.get("double2Float#"), 1, 1)
        .invokeExact(0x8000000000000000L))[0];
    check(d2f == 0x80000000L, "positive neg-zero-overflow", "double2Float# -0 -> -0");
    long maxD2f = ((long[]) bitStub("double2Float#",
        emitters.get("double2Float#"), 1, 1)
        .invokeExact(0x7FEFFFFFFFFFFFFFL))[0];
    check(maxD2f == 0x7F800000L, "positive neg-zero-overflow",
        "double2Float# max-double -> +Inf");
    long eq = ((long[]) bitStub("eqFloat#", emitters.get("eqFloat#"), 2, 1)
        .invokeExact(0x80000000L, 0x0L))[0];
    check(eq == 1L, "positive neg-zero-overflow", "-0.0 == +0.0");
    long lt = ((long[]) bitStub("ltFloat#", emitters.get("ltFloat#"), 2, 1)
        .invokeExact(0x80000000L, 0x0L))[0];
    check(lt == 0L, "positive neg-zero-overflow", "-0.0 < +0.0 is false");
    System.out.println("ok w190-float-double: positive neg-zero-overflow done");
  }

  static void castIdentity(Map<String, Primops.Emitter> emitters) throws Throwable {
    // Bit casts are lane-independent identity over every payload.
    String[] fcasts = {"castFloatToWord32#", "castWord32ToFloat#"};
    for (String op : fcasts) {
      MethodHandle b = bitStub(op, emitters.get(op), 1, 1);
      for (long x : FEDGES) {
        long got = ((long[]) b.invokeExact(x & 0xFFFFFFFFL))[0];
        check(got == (x & 0xFFFFFFFFL), "positive cast-identity", op);
      }
    }
    String[] dcasts = {"castDoubleToWord64#", "castWord64ToDouble#"};
    for (String op : dcasts) {
      MethodHandle b = bitStub(op, emitters.get(op), 1, 1);
      for (long x : DEDGES) {
        long got = ((long[]) b.invokeExact(x))[0];
        check(got == x, "positive cast-identity", op);
      }
    }
    System.out.println("ok w190-float-double: positive cast-identity done");
  }

  static void narrowingLines(Map<String, Primops.Emitter> emitters) throws Throwable {
    // Raw outputs; the Python oracle (exact rationals) asserts each line.
    MethodHandle d2f = bitStub("double2Float#", emitters.get("double2Float#"), 1, 1);
    for (String c : System.getProperty("w190.narrow", "").split(",")) {
      if (c.isEmpty()) {
        continue;
      }
      long db = Long.parseUnsignedLong(c, 16);
      long got = ((long[]) d2f.invokeExact(db))[0];
      System.out.println("narrow " + c + " -> " + Long.toHexString(got));
    }
    MethodHandle f2d = bitStub("float2Double#", emitters.get("float2Double#"), 1, 1);
    for (String c : System.getProperty("w190.widen", "").split(",")) {
      if (c.isEmpty()) {
        continue;
      }
      long fb = Long.parseUnsignedLong(c, 16);
      long got = ((long[]) f2d.invokeExact(fb))[0];
      System.out.println("widen " + c + " -> " + Long.toHexString(got));
    }
    MethodHandle i2f = nativeConvStub("int2Float#", "long", "floatbits");
    MethodHandle i2d = nativeConvStub("int2Double#", "long", "doublebits");
    for (String c : System.getProperty("w190.iconv", "").split(",")) {
      if (c.isEmpty()) {
        continue;
      }
      long v = Long.parseLong(c);
      long gf = ((long[]) i2f.invokeExact(v))[0];
      long gd = ((long[]) i2d.invokeExact(v))[0];
      System.out.println("iconv " + c + " -> " + Long.toHexString(gf)
          + " " + Long.toHexString(gd));
    }
    System.out.println("ok w190-float-double: positive narrowing-lines done");
  }

  // Independent oracles transcribed from StgPrimFloat.c integer paths.
  static long[] decodeFloatOracle(long w) {
    w &= 0xFFFFFFFFL;
    if ((w & 0x7FFFFFFFL) == 0) {
      return new long[] {0L, 0L};
    }
    long e = ((w >>> 23) & 0xFF) - 150;
    long m = w & 0x7FFFFFL;
    if (e != -150) {
      m |= 0x800000L;
    } else {
      e++;
      while ((m & 0x800000L) == 0) {
        m <<= 1;
        e--;
      }
    }
    if ((w & 0x80000000L) != 0) {
      m = -m;
    }
    return new long[] {m, e};
  }

  static long[] decodeDoubleParts(long bits) {
    long m = ((bits >>> 32) & 0xFFFFFL) << 32 | (bits & 0xFFFFFFFFL);
    long i = ((bits >>> 52) & 0x7FFL) - 1075;
    if (i != -1075) {
      m |= (1L << 52);
    } else {
      i++;
      while ((m & (1L << 52)) == 0) {
        m <<= 1;
        i--;
      }
    }
    return new long[] {i, m};
  }

  static long[] decodeDouble2Oracle(long bits) {
    if ((bits & 0x7FFFFFFFFFFFFFFFL) == 0) {
      return new long[] {(bits < 0 ? -1L : 1L), 0L, 0L, 0L};
    }
    long[] parts = decodeDoubleParts(bits);
    long lo = parts[1] & 0xFFFFFFFFL;
    long hi = (parts[1] >>> 32) & 0xFFFFFFFFL;
    return new long[] {(bits < 0 ? -1L : 1L), hi, lo, parts[0]};
  }

  static long[] decodeDouble64Oracle(long bits) {
    if ((bits & 0x7FFFFFFFFFFFFFFFL) == 0) {
      return new long[] {0L, 0L};
    }
    long[] parts = decodeDoubleParts(bits);
    long m = parts[1];
    if (bits < 0) {
      m = -m;
    }
    return new long[] {m, parts[0]};
  }

  static void decodeLegs(Map<String, Primops.Emitter> emitters) throws Throwable {
    MethodHandle decF = bitStub("decodeFloat_Int#", emitters.get("decodeFloat_Int#"), 1, 2);
    MethodHandle dec2 =
        bitStub("decodeDouble_2Int#", emitters.get("decodeDouble_2Int#"), 1, 4);
    MethodHandle dec64 =
        bitStub("decodeDouble_Int64#", emitters.get("decodeDouble_Int64#"), 1, 2);
    // Every subnormal shift count (loop-count coverage past the repo pins).
    for (int k = 0; k < 23; k++) {
      long bits = 1L << k;
      long[] got = (long[]) decF.invokeExact(bits);
      check(java.util.Arrays.equals(got, decodeFloatOracle(bits)),
          "positive decode-loopcounts", "float " + Long.toHexString(bits));
    }
    System.out.println("ok w190-float-double: positive decode-loopcounts float done");
    for (int k = 0; k < 52; k++) {
      long bits = 1L << k;
      long[] got2 = (long[]) dec2.invokeExact(bits);
      check(java.util.Arrays.equals(got2, decodeDouble2Oracle(bits)),
          "positive decode-loopcounts", "double2 " + Long.toHexString(bits));
      long[] got64 = (long[]) dec64.invokeExact(bits);
      check(java.util.Arrays.equals(got64, decodeDouble64Oracle(bits)),
          "positive decode-loopcounts", "double64 " + Long.toHexString(bits));
    }
    System.out.println("ok w190-float-double: positive decode-loopcounts double done");
    // NaN payload sweep: every payload bit plus signs, all three decodes.
    for (int k = 0; k < 23; k++) {
      for (long sign : new long[] {0L, 0x80000000L}) {
        long bits = (sign | 0x7F800000L | (1L << k)) & 0xFFFFFFFFL;
        long[] got = (long[]) decF.invokeExact(bits);
        check(java.util.Arrays.equals(got, decodeFloatOracle(bits)),
            "positive decode-nan", "float " + Long.toHexString(bits));
      }
    }
    System.out.println("ok w190-float-double: positive decode-nan float done");
    for (int k = 0; k < 52; k++) {
      for (long sign : new long[] {0L, 0x8000000000000000L}) {
        long bits = sign | 0x7FF0000000000000L | (1L << k);
        long[] got2 = (long[]) dec2.invokeExact(bits);
        check(java.util.Arrays.equals(got2, decodeDouble2Oracle(bits)),
            "positive decode-nan", "double2 " + Long.toHexString(bits));
        long[] got64 = (long[]) dec64.invokeExact(bits);
        check(java.util.Arrays.equals(got64, decodeDouble64Oracle(bits)),
            "positive decode-nan", "double64 " + Long.toHexString(bits));
      }
    }
    System.out.println("ok w190-float-double: positive decode-nan double done");
    // Representatives: zeros, infinities, normals, negatives.
    long[][] frep = {{0x00000000L}, {0x80000000L}, {0x3F800000L}, {0xBFC00000L},
        {0x7F800000L}, {0xFF800000L}, {0x4B7FFFFFL}, {0x00800000L}};
    for (long[] r : frep) {
      long[] got = (long[]) decF.invokeExact(r[0]);
      check(java.util.Arrays.equals(got, decodeFloatOracle(r[0])),
          "positive decode-representatives", "float");
    }
    long[][] drep = {{0x0000000000000000L}, {0x8000000000000000L},
        {0x3FF0000000000000L}, {0xBFF0000000000000L}, {0x7FF0000000000000L},
        {0xFFF0000000000000L}, {0xC014000000000000L}, {0x0010000000000000L}};
    for (long[] r : drep) {
      long[] got2 = (long[]) dec2.invokeExact(r[0]);
      check(java.util.Arrays.equals(got2, decodeDouble2Oracle(r[0])),
          "positive decode-representatives", "double2");
      long[] got64 = (long[]) dec64.invokeExact(r[0]);
      check(java.util.Arrays.equals(got64, decodeDouble64Oracle(r[0])),
          "positive decode-representatives", "double64");
    }
    System.out.println("ok w190-float-double: positive decode-representatives done");
    // Deterministic volume: LCG sweep over all three decodes.
    long st = 0xDEADBEEFCAFEBABEL;
    for (int i = 0; i < 4000; i++) {
      st = st * 6364136223846793005L + 1442695040888963407L;
      long db = st;
      long fb = st & 0xFFFFFFFFL;
      check(java.util.Arrays.equals((long[]) decF.invokeExact(fb),
          decodeFloatOracle(fb)), "positive decode-lcg", "float");
      check(java.util.Arrays.equals((long[]) dec2.invokeExact(db),
          decodeDouble2Oracle(db)), "positive decode-lcg", "double2");
      check(java.util.Arrays.equals((long[]) dec64.invokeExact(db),
          decodeDouble64Oracle(db)), "positive decode-lcg", "double64");
    }
    System.out.println("ok w190-float-double: positive decode-lcg done");
  }

  static void divPow2Legs() {
    // Accept table: every normal exponent of either sign.
    for (int raw = 1; raw <= 2046; raw++) {
      for (long sign : new long[] {0L, 0x8000000000000000L}) {
        long bits = sign | ((long) raw << 52);
        int e = raw - 1023;
        boolean accept = e >= -1022 && e <= 1022;
        Optional<OpE> r = FloatLaneLowering.tryDivPow2(divOp("/##", "double",
            Long.toHexString(bits)));
        check(r.isPresent() == accept, "positive divpow2-accept",
            "double " + Long.toHexString(bits));
        if (accept) {
          long want = sign | ((long) (1023 - e) << 52);
          String gotBits = ((LitArg) r.get().args().get(1)).lit().bits();
          check(Long.parseUnsignedLong(gotBits, 16) == want,
              "positive divpow2-recip", "double " + Long.toHexString(bits));
          check(r.get().op().name().equals("*##"), "positive divpow2-recip",
              "double rewrites to *##");
        }
      }
    }
    System.out.println("ok w190-float-double: positive divpow2-accept double done");
    for (int raw = 1; raw <= 254; raw++) {
      for (int sign : new int[] {0, 0x80000000}) {
        int bits = sign | (raw << 23);
        int e = raw - 127;
        boolean accept = e >= -126 && e <= 126;
        Optional<OpE> r = FloatLaneLowering.tryDivPow2(divOp("divideFloat#", "float",
            Integer.toHexString(bits)));
        check(r.isPresent() == accept, "positive divpow2-accept",
            "float " + Integer.toHexString(bits));
        if (accept) {
          long want = ((long) (sign | ((127 - e) << 23))) & 0xFFFFFFFFL;
          String gotBits = ((LitArg) r.get().args().get(1)).lit().bits();
          check(Long.parseUnsignedLong(gotBits, 16) == want,
              "positive divpow2-recip", "float " + Integer.toHexString(bits));
          check(r.get().op().name().equals("timesFloat#"), "positive divpow2-recip",
              "float rewrites to timesFloat#");
        }
      }
    }
    System.out.println("ok w190-float-double: positive divpow2-accept float done");
    // Refusal classes: zeros, subnormals, infinities, NaNs, non-powers,
    // and powers whose reciprocal leaves the normal range.
    String[][] refused = {
        {"/##", "double", "0000000000000000"}, {"/##", "double", "8000000000000000"},
        {"/##", "double", "0000000000000001"}, {"/##", "double", "000fffffffffffff"},
        {"/##", "double", "7ff0000000000000"}, {"/##", "double", "fff0000000000000"},
        {"/##", "double", "7ff8000000000000"}, {"/##", "double", "7ff923456789abcd"},
        {"/##", "double", "3ff0000000000001"}, {"/##", "double", "0010000000000001"},
        {"/##", "double", "7ff0000000000001"},
        {"/##", "double", Long.toHexString(2046L << 52)},
        {"divideFloat#", "float", "00000000"}, {"divideFloat#", "float", "80000000"},
        {"divideFloat#", "float", "00000001"}, {"divideFloat#", "float", "007fffff"},
        {"divideFloat#", "float", "7f800000"}, {"divideFloat#", "float", "ff800000"},
        {"divideFloat#", "float", "7fc00000"}, {"divideFloat#", "float", "7fc12345"},
        {"divideFloat#", "float", "3f800001"}, {"divideFloat#", "float", "00800001"},
        {"divideFloat#", "float", "7f800001"},
        {"divideFloat#", "float", Integer.toHexString(254 << 23)}};
    for (String[] t : refused) {
      Optional<OpE> r = FloatLaneLowering.tryDivPow2(divOp(t[0], t[1], t[2]));
      check(r.isEmpty(), "positive divpow2-refuse", t[0] + " " + t[2]);
    }
    System.out.println("ok w190-float-double: positive divpow2-refuse done");
    // Boundary normals just inside the range still rewrite.
    check(FloatLaneLowering.tryDivPow2(
        divOp("/##", "double", Long.toHexString(1L << 52))).isPresent(),
        "positive divpow2-accept", "double 2^-1022 rewrites");
    check(FloatLaneLowering.tryDivPow2(
        divOp("divideFloat#", "float", Integer.toHexString(1 << 23))).isPresent(),
        "positive divpow2-accept", "float 2^-126 rewrites");
    // Semantic bit-identity x/P == x*(1/P) over the edge corpus.
    for (long x : DEDGES) {
      double dx = Double.longBitsToDouble(x);
      for (int raw = 1; raw <= 2046; raw += 97) {
        int e = raw - 1023;
        if (e < -1022 || e > 1022) {
          continue;
        }
        for (long sign : new long[] {0L, 0x8000000000000000L}) {
          long pb = sign | ((long) raw << 52);
          double p = Double.longBitsToDouble(pb);
          long rb = sign | ((long) (1023 - e) << 52);
          double r = Double.longBitsToDouble(rb);
          long a = Double.doubleToRawLongBits(dx / p);
          long b = Double.doubleToRawLongBits(dx * r);
          boolean bothNaN = Double.isNaN(dx / p) && Double.isNaN(dx * r);
          check(bothNaN || a == b, "positive divpow2-semantics",
              "double " + Long.toHexString(x));
        }
      }
    }
    System.out.println("ok w190-float-double: positive divpow2-semantics double done");
    for (long x : FEDGES) {
      float fx = Float.intBitsToFloat((int) x);
      for (int raw = 1; raw <= 254; raw += 17) {
        int e = raw - 127;
        if (e < -126 || e > 126) {
          continue;
        }
        for (int sign : new int[] {0, 0x80000000}) {
          int pb = sign | (raw << 23);
          float p = Float.intBitsToFloat(pb);
          int rb = sign | ((127 - e) << 23);
          float r = Float.intBitsToFloat(rb);
          int a = Float.floatToRawIntBits(fx / p);
          int b = Float.floatToRawIntBits(fx * r);
          boolean bothNaN = Float.isNaN(fx / p) && Float.isNaN(fx * r);
          check(bothNaN || a == b, "positive divpow2-semantics",
              "float " + Long.toHexString(x));
        }
      }
    }
    System.out.println("ok w190-float-double: positive divpow2-semantics float done");
  }

  static void fmaAgree(Map<String, Primops.Emitter> emitters, String[] ops,
      String leg) throws Throwable {
    // Warmed lane agreement: both lanes feed identical operand bits, so NaN
    // payload propagation (tier- and implementation-defined) agrees. The
    // warmup matters: a cold stub may take a different propagation path.
    // Past the observed tier-flip point (~144k): both stubs must be fully
    // compiled before any checked call, or NaN propagation paths can mix.
    for (String op : ops) {
      boolean isF = op.endsWith("Float#");
      MethodHandle b = bitStub(op, emitters.get(op), 3, 1);
      MethodHandle n = nativeArithStub(op, 3, isF, "fma");
      long[] nans = isF ? FNAN : DNAN;
      long[] fins = isF ? FFIN : DFIN;
      long[] corp = concat(fins, nans);
      long dummy = 0;
      for (long y : nans) {
        for (int i = 0; i < 160000; i++) {
          dummy += ((long[]) b.invokeExact(fins[2], y, fins[0]))[0];
          dummy += ((long[]) n.invokeExact(fins[2], y, fins[0]))[0];
        }
      }
      // Keep the warmup live so no tier can eliminate it.
      if (dummy == 0x123456789ABCDEFL) {
        System.out.println("unreachable warmup sink " + op);
      }
      for (long x : corp) {
        for (long y : corp) {
          for (long z : corp) {
            long gb = ((long[]) b.invokeExact(x, y, z))[0];
            long gn = ((long[]) n.invokeExact(x, y, z))[0];
            check(gb == gn, leg + " " + op,
                Long.toHexString(x) + " " + Long.toHexString(y) + " "
                + Long.toHexString(z) + " bit=" + Long.toHexString(gb)
                + " nat=" + Long.toHexString(gn));
          }
        }
      }
    }
    System.out.println("ok w190-float-double: " + leg + " done");
  }

  static void fnmAgree(Map<String, Primops.Emitter> emitters) throws Throwable {
    fmaAgree(emitters,
        new String[] {"fnmaddFloat#", "fnmsubFloat#", "fnmaddDouble#", "fnmsubDouble#"},
        "regression fnm-agree");
  }

  static void fmaAgreePos(Map<String, Primops.Emitter> emitters) throws Throwable {
    fmaAgree(emitters,
        new String[] {"fmaddFloat#", "fmsubFloat#", "fmaddDouble#", "fmsubDouble#"},
        "positive lane-agree-fma");
  }

  static void arityRefusals(Map<String, Primops.Emitter> emitters, boolean regression) {
    for (Map.Entry<String, Primops.Emitter> row : emitters.entrySet()) {
      String op = row.getKey();
      Primops.Spec spec = Primops.spec(op);
      if (spec == null) {
        check(false, "registered " + op, "no spec");
        continue;
      }
      int wa = spec.arity();
      int wr = spec.results();
      int[][] bad = {{wa + 1, wr}, {wa - 1, wr}, {wa, wr + 1}, {wa, wr - 1}};
      for (int[] shape : bad) {
        if (shape[0] < 0 || shape[1] < 0 || (shape[0] == wa && shape[1] == wr)) {
          continue;
        }
        int[] aa = slots(100, shape[0]);
        int[] rr = slots(200, shape[1]);
        String verdict;
        try {
          ClassFile.of().build(ClassDesc.of("W190Arity" + Math.abs((op
                  + shape[0] + shape[1]).hashCode())),
              cl -> cl.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_void),
                  ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {
                    row.getValue().emit(cb, aa, rr);
                    cb.return_();
                  }));
          verdict = "no-throw";
        } catch (IllegalArgumentException expected) {
          verdict = "IAE:" + expected.getMessage();
        } catch (Throwable t) {
          verdict = t.getClass().getName() + ":" + t.getMessage();
        }
        String leg = (regression ? "regression" : "negative") + " arity-refusal " + op
            + " (" + shape[0] + "," + shape[1] + ")";
        check(verdict.startsWith("IAE:") && verdict.contains("arity")
            && verdict.contains(op), leg, "saw " + verdict);
      }
    }
    System.out.println("ok w190-float-double: "
        + (regression ? "regression arity-refusal sweep"
            : "negative arity-refusal sweep"));
  }

  static void unknownNames() {
    // Each emitFp* helper refuses unknown names through its cold default.
    String[] helpers = {"emitFpBinary", "emitFpFma", "emitFpUnary",
        "emitFpConv", "emitFpCmp", "emitFpCmpBranch"};
    for (String helper : helpers) {
      String verdict;
      try {
        byte[] bytes = ClassFile.of().build(
            ClassDesc.of("W190Unk" + Math.abs(helper.hashCode())),
            cl -> cl.withMethodBody("run", MethodTypeDesc.of(ConstantDescs.CD_void),
                ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, (CodeBuilder cb) -> {
                  switch (helper) {
                    case "emitFpBinary" -> FloatLaneLowering.emitFpBinary("bogus#", cb);
                    case "emitFpFma" -> FloatLaneLowering.emitFpFma("bogus#", cb);
                    case "emitFpUnary" -> FloatLaneLowering.emitFpUnary("bogus#", cb);
                    case "emitFpConv" -> FloatLaneLowering.emitFpConv("bogus#", cb);
                    case "emitFpCmp" -> FloatLaneLowering.emitFpCmp("bogus#", cb);
                    default -> FloatLaneLowering.emitFpCmpBranch("bogus#", cb,
                        cb.newLabel());
                  }
                  cb.return_();
                }));
        verdict = "no-throw";
      } catch (IllegalArgumentException expected) {
        verdict = "IAE:" + expected.getMessage();
      } catch (Throwable t) {
        verdict = t.getClass().getName() + ":" + t.getMessage();
      }
      check(verdict.startsWith("IAE:"), "negative unknown-fp-name " + helper,
          "saw " + verdict);
    }
    System.out.println("ok w190-float-double: negative unknown-fp-name done");
  }

  static void malformedDivPow2() {
    record Case(String name, OpE op) {}
    Lit badHex = new Lit("double", null, null, "zz", null, null, null, null);
    Lit badKind = new Lit("int", null, "1", null, null, null, null, null);
    Op div = new Op("primop", "/##", null, null, null, null, null);
    Op call = new Op("primcall", "/##", null, null, null, null, null);
    List<Rep> reps = List.of(Rep.DOUBLE);
    Lit one = new Lit("double", null, null, "3ff0000000000000",
        null, null, null, null);
    List<Case> cases = List.of(
        new Case("non-primop",
            new OpE(call, List.of(new LitArg(one), new LitArg(one)), reps, null)),
        new Case("one-arg",
            new OpE(div, List.of(new LitArg(one)), reps, null)),
        new Case("three-arg",
            new OpE(div, List.of(new LitArg(one), new LitArg(one), new LitArg(one)),
                reps, null)),
        new Case("non-hex",
            new OpE(div, List.of(new LitArg(one), new LitArg(badHex)), reps, null)),
        new Case("wrong-kind",
            new OpE(div, List.of(new LitArg(one), new LitArg(badKind)), reps, null)));
    for (Case c : cases) {
      check(FloatLaneLowering.tryDivPow2(c.op()).isEmpty(),
          "negative divpow2-malformed", c.name());
    }
    // A variable (non-constant) divisor is not a LitArg: build via VarArg.
    OpE varDiv = new OpE(div,
        List.of(new LitArg(one),
            new Jstg.VarArg(new Jstg.Ident("x", null, null, null, null, null, null, 0))),
        reps, null);
    check(FloatLaneLowering.tryDivPow2(varDiv).isEmpty(),
        "negative divpow2-malformed", "var-divisor");
    System.out.println("ok w190-float-double: negative divpow2-malformed done");
  }

  public static void main(String[] args) throws Throwable {
    Map<String, Primops.Emitter> emitters = emitters();
    arityRefusals(emitters, true);
    fnmAgree(emitters);
    fmaAgreePos(emitters);
    finiteFma(emitters);
    laneAgreeArith(emitters);
    laneAgreeCompare(emitters);
    laneAgreeSqrtConv(emitters);
    negZeroOverflow(emitters);
    castIdentity(emitters);
    narrowingLines(emitters);
    decodeLegs(emitters);
    divPow2Legs();
    arityRefusals(emitters, false);
    unknownNames();
    malformedDivPow2();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""


def read(path):
    return path.read_text(encoding="utf-8")


def method_body(text, start_marker):
    """Extract one method body starting at the first start_marker line."""
    start = text.index(start_marker)
    end = text.index("\n  }\n", start)
    return text[start:end]


def fnm_body_float():
    return method_body(read(FLOAT_FAMILY), "negativeFusedMultiplyAdd(boolean subtract)")


def fnm_body_double():
    return method_body(read(DOUBLE_FAMILY), "negativeFusedMultiplyAdd(boolean subtract)")


def lane_case_block(text, name):
    """Extract the switch-case block for one primop name (without braces)."""
    lines = text.splitlines()
    start = next(i for i, line in enumerate(lines)
                 if 'case "%s"' % name in line)
    if "-> {" not in lines[start]:
        return [lines[start]]
    out = []
    for line in lines[start + 1:]:
        if line == "      }":
            break
        out.append(line)
    return out


class FnmRegressionTest(unittest.TestCase):
    def test_bit_lanes_negate_second_operand(self):
        """Failing-first: FNM feeds fma(x,-y,z), never fma(-x,y,z)."""
        body = fnm_body_float()
        loads = [m.start() for m in re.finditer("loadFloat", body)]
        self.assertEqual(len(loads), 3, "three float loads expected")
        first_neg = body.index("cb.fneg();")
        self.assertGreater(first_neg, loads[1],
                            "float FNM negates the first operand (lane divergence)")
        self.assertLess(first_neg, loads[2],
                        "float FNM negation is not on the second operand")
        dbody = fnm_body_double()
        convs = [m.start() for m in re.finditer("longBitsToDouble", dbody)]
        self.assertEqual(len(convs), 3, "three double conversions expected")
        first_dneg = dbody.index("cb.dneg();")
        self.assertGreater(first_dneg, convs[1],
                            "double FNM negates the first operand (lane divergence)")
        self.assertLess(first_dneg, convs[2],
                        "double FNM negation is not on the second operand")

    def test_single_fma_per_row(self):
        """Every FMA row issues exactly one Math.fma (no duplication)."""
        for path in (FLOAT_FAMILY, DOUBLE_FAMILY):
            text = read(path)
            for method in ("fusedMultiplyAdd(boolean subtract)",
                           "negativeFusedMultiplyAdd(boolean subtract)"):
                body = method_body(text, method)
                self.assertEqual(body.count('"fma"'), 1,
                                 "%s in %s must issue exactly one Math.fma"
                                 % (method, path))

    def test_native_fnm_negates_middle_before_fma(self):
        """Native FNM rows negate the middle lane before fma, none after."""
        text = read(FLOAT_LANE)
        for name in FNM_ROWS:
            with self.subTest(row=name):
                block = lane_case_block(text, name)
                fma_at = next(i for i, line in enumerate(block)
                              if '"fma"' in line and "invokestatic" in line)
                leading = [line for line in block[:fma_at]
                           if "dneg()" in line or "fneg()" in line]
                self.assertTrue(leading, "%s has no negate-before-fma" % name)
                trailing = [line for line in block[fma_at + 1:]
                            if "dneg()" in line or "fneg()" in line]
                self.assertEqual(trailing, [],
                                 "%s negates after fma (exact-zero -0 bug)" % name)

    def test_warmed_fnm_agreement(self):
        """Behavioral failing-first: warmed lanes agree over the NaN corpus."""
        out = _harness_out()
        for op in FNM_ROWS:
            self.assertIn("ok w190-float-double: regression fnm-agree %s" % op,
                          out, "regression leg failed for " + op + ":\n" + out[-3000:])
        self.assertIn("ALL OK", out)


class FloatDoublePositiveTest(unittest.TestCase):
    def test_valid_shapes_emit_and_verify(self):
        """Valid arities emit without refusal and verify."""
        out = _harness_out()
        for op in ALL_ROWS:
            self.assertIn("ok w190-float-double: positive emit verifies %s" % op,
                          out, "positive emit failed for " + op)
            if op in NATIVE_OPS:
                self.assertIn(
                    "ok w190-float-double: positive native verifies %s" % op,
                    out, "native emit failed for " + op)

    def test_finite_fma_exact(self):
        """Single-rounding plumbing, exact-zero +0, overflow, NaN predicates."""
        out = _harness_out()
        self.assertIn("ok w190-float-double: positive fma-finite-exact done", out)
        self.assertIn("ALL OK", out)

    def test_lane_agreement(self):
        """Bit/native lanes agree: arith, compares, sqrt, conversions."""
        out = _harness_out()
        for leg in ("positive lane-agree-arith done",
                    "positive lane-agree-compare done",
                    "positive lane-agree-sqrt-conv done",
                    "positive lane-agree-negfabs done"):
            self.assertIn("ok w190-float-double: " + leg, out,
                          "positive leg missing: " + leg)
        for op in ("fmaddFloat#", "fmsubFloat#", "fmaddDouble#", "fmsubDouble#"):
            self.assertIn("ok w190-float-double: positive lane-agree-fma %s" % op,
                          out, "fma agreement missing: " + op)
        self.assertIn("ALL OK", out)

    def test_neg_zero_overflow(self):
        """-0.0 signs, overflow to Inf, underflow, 0/0 NaN predicates."""
        out = _harness_out()
        self.assertIn("ok w190-float-double: positive neg-zero-overflow done", out)
        self.assertIn("ok w190-float-double: positive cast-identity done", out)
        self.assertIn("ALL OK", out)

    def test_narrowing_ties(self):
        """double2Float# matches the independent exact-rational oracle."""
        out = _harness_out()
        for db, pinned in NARROW_CASES:
            is_nan, want = narrow_expect(db)
            if is_nan:
                line = next(l for l in out.splitlines()
                            if l.startswith("narrow %x -> " % db))
                got = int(line.split("->")[1].strip(), 16)
                # NaN predicate: the unpacked value compares unequal to itself.
                f = struct.unpack(">f", struct.pack(">I", got))[0]
                self.assertTrue(f != f, "narrow %x must be NaN" % db)
                continue
            if pinned is not None:
                self.assertEqual(want, pinned,
                                 "oracle disagrees with hand pin %x" % db)
            self.assertIn("narrow %x -> %x" % (db, want), out,
                          "narrowing mismatch for %x" % db)
        self.assertIn("ok w190-float-double: positive narrowing-lines done", out)
        self.assertIn("ALL OK", out)

    def test_widening_exact(self):
        """float2Double# is exact widening (NaN -> predicate)."""
        out = _harness_out()
        for fb in WIDEN_CASES:
            is_nan, want = widen_expect(fb)
            if is_nan:
                line = next(l for l in out.splitlines()
                            if l.startswith("widen %x -> " % fb))
                got = int(line.split("->")[1].strip(), 16)
                d = struct.unpack(">d", struct.pack(">Q", got))[0]
                self.assertTrue(d != d, "widen %x must be NaN" % fb)
                continue
            self.assertIn("widen %x -> %x" % (fb, want & 0xFFFFFFFFFFFFFFFF),
                          out, "widening mismatch for %x" % fb)
        self.assertIn("ALL OK", out)

    def test_int_conv_rounding(self):
        """int2 lanes round to nearest, ties to even (exact oracle)."""
        out = _harness_out()
        for v in INT_CONV_CASES:
            wf = int_to_float_expect(v, 23, 8)
            wd = int_to_float_expect(v, 52, 11)
            self.assertIn("iconv %d -> %x %x"
                          % (v, wf & 0xFFFFFFFF, wd & 0xFFFFFFFFFFFFFFFF), out,
                          "int-conv mismatch for %d" % v)
        self.assertIn("ALL OK", out)

    def test_decode_edges(self):
        """decodeFloat/decodeDouble loop counts, payloads, volume."""
        out = _harness_out()
        for leg in ("positive decode-loopcounts float done",
                    "positive decode-loopcounts double done",
                    "positive decode-nan float done",
                    "positive decode-nan double done",
                    "positive decode-representatives done",
                    "positive decode-lcg done"):
            self.assertIn("ok w190-float-double: " + leg, out,
                          "positive leg missing: " + leg)
        self.assertIn("ALL OK", out)

    def test_div_pow2(self):
        """Accept table, reciprocal bits, refusals, x/P == x*(1/P)."""
        out = _harness_out()
        for leg in ("positive divpow2-accept double done",
                    "positive divpow2-accept float done",
                    "positive divpow2-refuse done",
                    "positive divpow2-semantics double done",
                    "positive divpow2-semantics float done"):
            self.assertIn("ok w190-float-double: " + leg, out,
                          "positive leg missing: " + leg)
        self.assertIn("ALL OK", out)

    def test_repo_legs_stay_green(self):
        """The repo emit/run legs for the touched rows stay green."""
        fp = _run_check("ghcjvm.compiler.FpDecodeCheck")
        self.assertIn("fp-decode checks passed", fp)
        conv = _run_check("ghcjvm.compiler.FloatingConversionsCheck")
        self.assertIn("floating-conversions checks passed", conv)
        dconv = _run_check("ghcjvm.compiler.DoubleConvCheck")
        self.assertIn("double-conv checks passed", dconv)
        fma = _run_check("ghcjvm.compiler.FloatingPointOpsCheck")
        self.assertIn("floating-fma checks passed", fma)
        nfma = _run_check("ghcjvm.compiler.FloatingNegativeFmaCheck")
        self.assertIn("floating-negative-fma checks passed", nfma)


class FloatDoubleNegativeTest(unittest.TestCase):
    def test_corrupt_schedules_refuse(self):
        """Corrupt slot shapes refuse fail-closed naming the exact primop."""
        out = _harness_out()
        for op in ALL_ROWS:
            self.assertIn("ok w190-float-double: negative arity-refusal %s" % op,
                          out, "negative leg failed for " + op)
        self.assertIn("ALL OK", out)

    def test_unknown_fp_names_refuse(self):
        """Unlisted FP names fail closed through the refuseFp* defaults."""
        out = _harness_out()
        for helper in ("emitFpBinary", "emitFpFma", "emitFpUnary",
                       "emitFpConv", "emitFpCmp", "emitFpCmpBranch"):
            self.assertIn("ok w190-float-double: negative unknown-fp-name %s"
                          % helper, out, "unknown-name leg missing: " + helper)
        self.assertIn("ALL OK", out)

    def test_malformed_div_pow2_refuses(self):
        """Non-primop, bad arity, non-hex, wrong kind, var divisor refuse."""
        out = _harness_out()
        self.assertIn("ok w190-float-double: negative divpow2-malformed done", out)
        self.assertIn("ALL OK", out)

    def test_no_math_in_decode(self):
        """Decode emitters stay pure integer code (no Math/FP ops)."""
        for path, anchor in ((FLOAT_FAMILY, 'decodeFloat_Int#"'),
                                (DOUBLE_FAMILY, 'decodeDouble_2Int#"')):
            text = read(path)
            body = text[text.index(anchor):]
            body = body[:body.index("return Map.copyOf(out);")]
            self.assertNotIn("CD_MATH", body,
                             "Math call in decode emitter: %s" % path)
            for token in ("f2d()", "d2f()", "fdiv", "ddiv", "fadd", "dmul",
                          "Math.", '"fma"', '"sqrt"', '"abs"'):
                self.assertNotIn(token, body,
                                 "FP op in decode emitter: %s %s" % (path, token))


if __name__ == "__main__":
    unittest.main()




