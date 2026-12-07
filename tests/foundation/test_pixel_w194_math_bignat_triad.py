# SPDX-License-Identifier: Apache-2.0
"""Pixel W194 math/bignat intrinsic edge-case triad.

Hardens the ``nativemath`` compiler primop family
(``NativeMathFamily``), the BigNat speculation intrinsics
(``BigNatIntrinsic``), and the bytestring pack intrinsic
(``BytePackIntrinsic``): every plain math emitter now fails closed on a
null builder/slot array, an off-arity slot array, and a negative or
past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``) slot value with
an op-attributed ``IllegalArgumentException`` instead of a bare
``NullPointerException``, the JVM's own bounds refusal, or a silently
emitted corrupt classfile; every BigNat/BytePack speculation entry now
declines (``false``/``null`` back to the ordinary STG body) on null
carriers instead of throwing raw, and a negative ``2 ^ k`` literal
exponent declines up front instead of emitting a dead prelude.

Pre-fix defects (one per subject, all in the owned guard paths):

* ``NativeMathFamily`` guarded arity only: null arrays still escaped as
  the raw ``NullPointerException``, a long array was silently admitted,
  and negative slot values were silently emitted.
* ``BigNatIntrinsic`` had no entry guard at all: a null
  fn/closure/method escaped as ``NullPointerException`` deep inside the
  speculation (``boundArgs``/``validatedArgs``/``pow2Exp``/
  ``showLengthArg``), and a negative literal ``2 ^ k`` exponent emitted
  a fast-path prelude that always binds slow.
* ``BytePackIntrinsic`` had no entry guard at all: a null
  closure/ident escaped as the raw ``NullPointerException`` past the
  ``MethodHandle`` catch (which only covers a null ``Codegen``), and a
  null formal list or null result rep escaped the same way.

Value edges stay where the lanes define them (out of the owned emitter
scope, pinned here as oracle legs): both math lanes are raw-bit word
lanes with no conversion and no value-dependent control flow, so NaN,
infinities, and negative zero flow through to the ``NativeMath`` RTS
seam untouched (the probe pins exactly one ``invokestatic`` per
emission plus zero branch/conversion opcodes); limb counts are runtime
values refused inside ``BigNatOps`` (negative/out-of-range
``bigNatIndex`` answers ``false``, ``nLimbs`` answers ``0`` for
null/empty); pack demands are runtime values refused inside
``ByteStringPackOps`` (non-word, negative, past-``MAX_PACK``, and
exact-termination-mismatched demands answer ``NO_PROGRESS``). The
compiler pins the exact formal arities (one spine, or length plus
spine) so every demand still carries its spine.

Fix (owned paths only): a ``checked(op, wantArgs, wantResults)``
wrapper on every math row plus a ``checkSlots`` value gate behind the
arity gate (precedence: null, arity, slots, emit); null-carrier decline
guards on every ``BigNatIntrinsic``/``BytePackIntrinsic`` entry point
plus null-rep tolerance in the lane/result validators and the
negative-literal pow2 decline; null formal-list/rep decline in
``BytePackIntrinsic.liveFormals``/``liveReps``. Valid arities with
in-bounds slots emit byte-identical bodies.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go
  red at runtime (null arrays escape raw, short arrays escape the JVM's
  own refusal, negative slots get silently emitted, null carriers throw
  past the speculation catch) while the fixed tree is green.
* positive (+): every math emitter (34 rows) emits its valid shape, the
  emitted class verifies clean, the single emitted call targets the
  audited RTS entry with the frozen descriptor, and the emission
  carries no value-dependent control flow; the limb-count oracles
  (``nLimbs``/``bigNatSize``/``bigNatIndex``/``bigNatIsZero``) agree.
* negative (-): off-arity shapes, null builder/slots, negative slots,
  and past-limit slots (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``)
  all refuse with the op-attributed text, deterministically, with no
  emission; null intrinsic carriers decline; negative/out-of-range
  limb indexes and invalid/negative/past-cap/zero-mismatched pack
  demands decline with the audited verdicts.

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux; the
``_ghc_link_opts`` helper below still centralizes the Linux-only
``-optl-crypto`` flag for any future leg that links CAS/OpenSSL
(``sys.platform.startswith('linux')``), and classpaths use
``os.pathsep`` so the harness runs under ``nix develop --offline``
on both platforms.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

NATIVEMATH_FAMILY = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "NativeMathFamily.java"
BIGNAT_INTRINSIC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "BigNatIntrinsic.java"
BYTEPACK_INTRINSIC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "BytePackIntrinsic.java"

# (op, RTS facade, binary lane) in probe emission order: 16 double
# unary, the double power, 16 float unary, the float power.
NROWS: tuple[tuple[str, str, bool], ...] = (
    ("expDouble#", "expDouble", False),
    ("expm1Double#", "expm1Double", False),
    ("logDouble#", "logDouble", False),
    ("log1pDouble#", "log1pDouble", False),
    ("sinDouble#", "sinDouble", False),
    ("cosDouble#", "cosDouble", False),
    ("tanDouble#", "tanDouble", False),
    ("asinDouble#", "asinDouble", False),
    ("acosDouble#", "acosDouble", False),
    ("atanDouble#", "atanDouble", False),
    ("sinhDouble#", "sinhDouble", False),
    ("coshDouble#", "coshDouble", False),
    ("tanhDouble#", "tanhDouble", False),
    ("asinhDouble#", "asinhDouble", False),
    ("acoshDouble#", "acoshDouble", False),
    ("atanhDouble#", "atanhDouble", False),
    ("**##", "powerDouble", True),
    ("expFloat#", "expFloat", False),
    ("expm1Float#", "expm1Float", False),
    ("logFloat#", "logFloat", False),
    ("log1pFloat#", "log1pFloat", False),
    ("sinFloat#", "sinFloat", False),
    ("cosFloat#", "cosFloat", False),
    ("tanFloat#", "tanFloat", False),
    ("asinFloat#", "asinFloat", False),
    ("acosFloat#", "acosFloat", False),
    ("atanFloat#", "atanFloat", False),
    ("sinhFloat#", "sinhFloat", False),
    ("coshFloat#", "coshFloat", False),
    ("tanhFloat#", "tanhFloat", False),
    ("asinhFloat#", "asinhFloat", False),
    ("acoshFloat#", "acoshFloat", False),
    ("atanhFloat#", "atanhFloat", False),
    ("powerFloat#", "powerFloat", True),
)

UNARY_BAD = ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1))
BINARY_BAD = ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1))

PROBE_MAIN = "ghcjvm.compiler.W194MathBigNatProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteStringPackOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

public final class W194MathBigNatProbe {
  private W194MathBigNatProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  // ================= NativeMath (34 emitters) =================

  private record NRow(String op, String facade, boolean binary) {}

  private static final List<NRow> NROWS = List.of(
      new NRow("expDouble#", "expDouble", false),
      new NRow("expm1Double#", "expm1Double", false),
      new NRow("logDouble#", "logDouble", false),
      new NRow("log1pDouble#", "log1pDouble", false),
      new NRow("sinDouble#", "sinDouble", false),
      new NRow("cosDouble#", "cosDouble", false),
      new NRow("tanDouble#", "tanDouble", false),
      new NRow("asinDouble#", "asinDouble", false),
      new NRow("acosDouble#", "acosDouble", false),
      new NRow("atanDouble#", "atanDouble", false),
      new NRow("sinhDouble#", "sinhDouble", false),
      new NRow("coshDouble#", "coshDouble", false),
      new NRow("tanhDouble#", "tanhDouble", false),
      new NRow("asinhDouble#", "asinhDouble", false),
      new NRow("acoshDouble#", "acoshDouble", false),
      new NRow("atanhDouble#", "atanhDouble", false),
      new NRow("**##", "powerDouble", true),
      new NRow("expFloat#", "expFloat", false),
      new NRow("expm1Float#", "expm1Float", false),
      new NRow("logFloat#", "logFloat", false),
      new NRow("log1pFloat#", "log1pFloat", false),
      new NRow("sinFloat#", "sinFloat", false),
      new NRow("cosFloat#", "cosFloat", false),
      new NRow("tanFloat#", "tanFloat", false),
      new NRow("asinFloat#", "asinFloat", false),
      new NRow("acosFloat#", "acosFloat", false),
      new NRow("atanFloat#", "atanFloat", false),
      new NRow("sinhFloat#", "sinhFloat", false),
      new NRow("coshFloat#", "coshFloat", false),
      new NRow("tanhFloat#", "tanhFloat", false),
      new NRow("asinhFloat#", "asinhFloat", false),
      new NRow("acoshFloat#", "acoshFloat", false),
      new NRow("atanhFloat#", "atanhFloat", false),
      new NRow("powerFloat#", "powerFloat", true));

  private static Primops.Emitter nemitter(NRow row) {
    Primops.Emitter e = new NativeMathFamily().emitters().get(row.op());
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] nargs(NRow row) {
    return row.binary() ? new int[] {0, 2} : new int[] {0};
  }

  private static int[] nresults(NRow row) {
    return row.binary() ? new int[] {4} : new int[] {2};
  }

  private static MethodTypeDesc nmethod(NRow row) {
    return row.binary()
        ? MethodTypeDesc.of(ConstantDescs.CD_long,
            ConstantDescs.CD_long, ConstantDescs.CD_long)
        : MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);
  }

  private static String tryNBuild(Primops.Emitter e, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w194.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody("p", mt,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, a, r);
            cb.return_();
          }));
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static String tryNDirect(
      Primops.Emitter e, java.lang.classfile.CodeBuilder cb, int[] a, int[] r) {
    try {
      e.emit(cb, a, r);
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static void expectNRefusal(
      String leg, String result, String mark, String kind) {
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark) && result.contains(kind), result);
  }

  private static int[][] nbadShapes(NRow row) {
    return row.binary()
        ? new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}}
        : new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 1}};
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static byte[] nvalidBytes(NRow row) {
    ClassDesc cd = ClassDesc.of("w194.Valid");
    MethodTypeDesc mt = nmethod(row);
    int[] a = nargs(row);
    int[] r = nresults(row);
    String name = "bridge" + row.op().replace("#", "").replace("*", "Pow");
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        name, mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          nemitter(row).emit(cb, a, r);
          cb.lload(r[0]);
          cb.lreturn();
        }));
  }

  /** Raw-bit pass-through: no value-dependent control flow or conversion. */
  private static boolean isEdgeHostile(String op) {
    if (op.startsWith("IF") || op.equals("GOTO") || op.equals("JSR")
        || op.equals("RET") || op.equals("TABLESWITCH") || op.equals("LOOKUPSWITCH")
        || op.equals("LCMP") || op.equals("FCMPL") || op.equals("FCMPG")
        || op.equals("DCMPL") || op.equals("DCMPG")) {
      return true;
    }
    return op.length() == 3 && op.charAt(1) == '2'
        && "ILFDBCSZ".indexOf(op.charAt(0)) >= 0
        && "ILFDBCSZ".indexOf(op.charAt(2)) >= 0;
  }

  private static void nvalidLegs(NRow row) {
    String stem = "w194-nativemath-" + row.op();
    byte[] bytes;
    try {
      bytes = nvalidBytes(row);
    } catch (Throwable t) {
      check(stem + "-valid", false, "threw " + t);
      check(stem + "-verify", false, "no bytes");
      check(stem + "-target", false, "no bytes");
      check(stem + "-edge", false, "no bytes");
      return;
    }
    check(stem + "-valid", true, "emitted");
    var errors = ClassFile.of().verify(bytes);
    check(stem + "-verify", errors.isEmpty(), "verify: " + errors);
    List<InvokeInstruction> calls;
    List<String> opnames;
    try {
      var parsed = ClassFile.of().parse(bytes);
      calls = parsed.methods().stream()
          .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
          .filter(InvokeInstruction.class::isInstance)
          .map(InvokeInstruction.class::cast)
          .toList();
      opnames = parsed.methods().stream()
          .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
          .filter(e -> e instanceof Instruction)
          .map(e -> ((Instruction) e).opcode().name())
          .toList();
    } catch (Throwable t) {
      check(stem + "-target", false, "parse threw " + t);
      check(stem + "-edge", false, "parse threw " + t);
      return;
    }
    String wantDesc = row.binary() ? "(JJ)J" : "(J)J";
    check(stem + "-target",
        calls.size() == 1
            && calls.get(0).opcode() == java.lang.classfile.Opcode.INVOKESTATIC
            && calls.get(0).method().owner().asInternalName().equals("ghcjvm/rts/NativeMath")
            && calls.get(0).method().name().stringValue().equals(row.facade())
            && calls.get(0).method().type().stringValue().equals(wantDesc),
        "calls=" + calls.size());
    List<String> hostile = new ArrayList<>();
    for (String op : opnames) {
      if (isEdgeHostile(op)) {
        hostile.add(op);
      }
    }
    int wantCount = row.binary() ? 6 : 5;
    check(stem + "-edge", hostile.isEmpty() && opnames.size() == wantCount,
        "opnames=" + opnames);
  }

  private static void narityLegs(NRow row) {
    Primops.Emitter e = nemitter(row);
    for (int[] shape : nbadShapes(row)) {
      int[] a = new int[shape[0]];
      int[] r = new int[shape[1]];
      for (int i = 0; i < a.length; i++) {
        a[i] = i;
      }
      for (int i = 0; i < r.length; i++) {
        r[i] = 10 + i;
      }
      expectNRefusal("w194-nativemath-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryNBuild(e, a, r),
          row.op(), "arity");
    }
  }

  private static void nnullLegs(NRow row) {
    Primops.Emitter e = nemitter(row);
    String stem = "w194-nativemath-null-" + row.op() + "-";
    expectNRefusal(stem + "cb",
        tryNDirect(e, null, nargs(row), nresults(row)), row.op(), "arity");
    expectNRefusal(stem + "a",
        tryNDirect(e, null, null, nresults(row)), row.op(), "arity");
    expectNRefusal(stem + "r",
        tryNDirect(e, null, nargs(row), null), row.op(), "arity");
  }

  private static void nslotLegs(NRow row) {
    Primops.Emitter e = nemitter(row);
    String stem = "w194-nativemath-slot-" + row.op() + "-";
    int[] a = nargs(row);
    int[] r = nresults(row);
    expectNRefusal(stem + "neg0", tryNBuild(e, withSlot(a, 0, -1), r),
        row.op(), "slot index out of bounds");
    expectNRefusal(stem + "min0",
        tryNBuild(e, withSlot(a, 0, Integer.MIN_VALUE), r),
        row.op(), "slot index out of bounds");
    expectNRefusal(stem + "bigN",
        tryNBuild(e, withSlot(a, a.length - 1, 65536), r),
        row.op(), "slot index out of bounds");
    expectNRefusal(stem + "maxN",
        tryNBuild(e, withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
        row.op(), "slot index out of bounds");
    expectNRefusal(stem + "negR", tryNBuild(e, a, withSlot(r, 0, -1)),
        row.op(), "slot index out of bounds");
  }

  // ================= BigNat entries + limb oracles =================

  interface BoolCall {
    boolean run() throws Throwable;
  }

  private static String tryDecline(BoolCall c) {
    try {
      return c.run() ? "unexpected-true" : "declined";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static void expectDeclined(String leg, String result) {
    check(leg, "declined".equals(result), result);
  }

  private static Jstg.Ident bignatIdent(String name) {
    return new Jstg.Ident("k." + name, "e", "ghc-internal",
        "GHC.Internal.Bignum.BigNat", "d", name, null, 0);
  }

  private static Jstg.Closure emptyClosure() {
    return new Jstg.Closure("", "", List.of(), List.of(), null, List.of(), false);
  }

  /**
   * A closure with two bound non-void formals, so the pre-fix legacy lane
   * reaches the null {@code Method} dereference in {@code boundArgs}
   * instead of declining early on an arity mismatch.
   */
  private static Jstg.Closure argsClosure() {
    Jstg.Ident x = new Jstg.Ident("k.x", "e", "ghc-internal",
        "GHC.Internal.Bignum.BigNat", "d", "x", null, 0);
    Jstg.Ident y = new Jstg.Ident("k.y", "e", "ghc-internal",
        "GHC.Internal.Bignum.BigNat", "d", "y", null, 0);
    return new Jstg.Closure("", "", List.of(),
        List.of(new Jstg.Binder(x, List.of(Jstg.Rep.LIFTED), false),
            new Jstg.Binder(y, List.of(Jstg.Rep.WORD), false)),
        null, List.of(), false);
  }

  private static void bignatNullLegs() {
    Jstg.Ident fn = bignatIdent("bigNatAdd");
    Jstg.Closure cl = argsClosure();
    expectDeclined("w194-bignat-null-entry-m",
        tryDecline(() -> BigNatIntrinsic.emitFastPathIfApplicable(
            "ghc-internal", "GHC.Internal.Bignum.BigNat", fn, cl, null)));
    expectDeclined("w194-bignat-null-entry-fn",
        tryDecline(() -> BigNatIntrinsic.emitFastPathIfApplicable(
            "ghc-internal", "GHC.Internal.Bignum.BigNat", null, cl, null)));
    expectDeclined("w194-bignat-null-entry-cl",
        tryDecline(() -> BigNatIntrinsic.emitFastPathIfApplicable(
            "ghc-internal", "GHC.Internal.Bignum.BigNat", fn, null, null)));
    expectDeclined("w194-bignat-null-emitwith",
        tryDecline(() -> BigNatIntrinsic.emitWith(
            null, null, "ghc-internal", "GHC.Internal.Bignum.BigNat", fn, cl, null)));
    expectDeclined("w194-bignat-null-trypow2",
        tryDecline(() -> BigNatIntrinsic.tryEmitPow2(null, null, null, null, null)));
    expectDeclined("w194-bignat-null-tryshowlen",
        tryDecline(() -> BigNatIntrinsic.tryEmitShowLength(null, null, null, null, null)));
    expectDeclined("w194-bignat-null-ispow2",
        tryDecline(() -> BigNatIntrinsic.isPow2Shape(null)));
    expectDeclined("w194-bignat-null-isshowlen",
        tryDecline(() -> BigNatIntrinsic.isShowLengthShape(null)));
    String prod;
    try {
      prod = BigNatIntrinsic.showProducerArg(null, null) == null ? "null" : "nonnull";
    } catch (Throwable t) {
      prod = t.getClass().getName() + ": " + t.getMessage();
    }
    check("w194-bignat-null-producerarg", "null".equals(prod), prod);
    String empty;
    try {
      empty = BigNatIntrinsic.showProducerArg(Map.of(), "k") == null ? "null" : "nonnull";
    } catch (Throwable t) {
      empty = t.getClass().getName() + ": " + t.getMessage();
    }
    check("w194-bignat-unknown-producerarg", "null".equals(empty), empty);
  }

  private static void limbLegs() {
    Fiber f = new Fiber(1L << 20, 1024, false);
    check("w194-limb-nlimbs-null", BigNatOps.nLimbs(null) == 0, "nLimbs(null)");
    ByteArray empty = new ByteArray(0);
    check("w194-limb-nlimbs-empty", BigNatOps.nLimbs(empty) == 0, "nLimbs(empty)");
    ByteArray one = new ByteArray(8);
    one.writeInt64(0, 0x0102030405060708L);
    check("w194-limb-nlimbs-one", BigNatOps.nLimbs(one) == 1, "nLimbs(one)");
    check("w194-limb-size-null",
        BigNatOps.bigNatSize(f, null) && f.w[0] == 0L, "w0=" + f.w[0]);
    check("w194-limb-size-empty",
        BigNatOps.bigNatSize(f, empty) && f.w[0] == 0L, "w0=" + f.w[0]);
    check("w194-limb-index-neg", !BigNatOps.bigNatIndex(f, one, -1L), "negative index");
    check("w194-limb-index-oob", !BigNatOps.bigNatIndex(f, empty, 0L), "empty oob");
    check("w194-limb-index-valid",
        BigNatOps.bigNatIndex(f, one, 0L) && f.w[0] == 0x0102030405060708L,
        "w0=" + Long.toHexString(f.w[0]));
    check("w194-limb-iszero-null",
        BigNatOps.bigNatIsZero(f, null) && f.w[0] == 1L, "w0=" + f.w[0]);
    check("w194-limb-iszero-empty",
        BigNatOps.bigNatIsZero(f, empty) && f.w[0] == 1L, "w0=" + f.w[0]);
  }

  // ================= BytePack entries + demand oracles =================

  private static Codegen packCg() {
    Jstg.Doc doc = new Jstg.Doc("ghc-internal", "Data.ByteString",
        List.of(), List.of(), Map.of(), Map.of(), Map.of(), null);
    return new Codegen(null, doc, Map.of());
  }

  private static Jstg.Ident packIdent() {
    return new Jstg.Ident("k.pack", "e", "ghc-internal", "Data.ByteString",
        "d", "pack", null, 0);
  }

  private static void bytepackNullLegs() {
    Codegen cg = packCg();
    expectDeclined("w194-bytepack-null-cl",
        tryDecline(() -> BytePackIntrinsic.emitFastPathIfApplicable(
            cg, packIdent(), null, null)));
    expectDeclined("w194-bytepack-null-fn",
        tryDecline(() -> BytePackIntrinsic.emitFastPathIfApplicable(
            cg, null, emptyClosure(), null)));
    expectDeclined("w194-bytepack-null-all",
        tryDecline(() -> BytePackIntrinsic.emitFastPathIfApplicable(
            null, null, null, null)));
  }

  private static int tryPack(Fiber f, Object spine, Object lenBox) {
    return ByteStringPackOps.tryPackShort(
        f, spine, lenBox, null, null, null, null, null, null, null, false);
  }

  private static void packLegs() {
    Fiber f = new Fiber(1L << 20, 1024, false);
    check("w194-pack-consts",
        ByteStringPackOps.DONE == 2 && ByteStringPackOps.NO_PROGRESS == 0
            && ByteStringPackOps.MAX_PACK == 512, "consts");
    check("w194-pack-count-nonw1",
        tryPack(f, null, new Object()) == ByteStringPackOps.NO_PROGRESS, "verdict");
    check("w194-pack-count-negative",
        tryPack(f, null, new Con.W1(null, -3L)) == ByteStringPackOps.NO_PROGRESS,
        "verdict");
    check("w194-pack-count-overcap",
        tryPack(f, null, new Con.W1(null, 513L)) == ByteStringPackOps.NO_PROGRESS,
        "verdict");
    check("w194-pack-count-zeroexact",
        tryPack(f, new Object(), new Con.W1(null, 0L))
            == ByteStringPackOps.NO_PROGRESS, "verdict");
  }

  public static void main(String[] args) {
    List<String> seen = new ArrayList<>();
    for (NRow row : NROWS) {
      if (!seen.contains(row.op())) {
        seen.add(row.op());
      }
      nvalidLegs(row);
      narityLegs(row);
      nnullLegs(row);
      nslotLegs(row);
    }
    check("w194-rows-registered", seen.size() == 34, "seen=" + seen.size());
    bignatNullLegs();
    limbLegs();
    bytepackNullLegs();
    packLegs();
    if (failures != 0) {
      System.out.println("w194-mathbignat-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w194-mathbignat-driver PASS");
  }
}
"""


def _ghc_link_opts() -> list[str]:
    """Extra ``ghc`` link flags for CAS/OpenSSL legs.

    Linux needs the explicit ``-optl-lcrypto`` so the CAS/OpenSSL
    symbols resolve at link time; macOS frameworks need no such flag.
    This probe links no Haskell, so the flag is unused here, but every
    ``tests/foundation`` harness centralizes it so Linux
    (``sys.platform.startswith('linux')``) legs never drop it.
    """
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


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
    """Resolve the pinned Temurin JDK (JAVA_HOME first, then PATH)."""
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


def _build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        candidate = Path(raw)
        return candidate if candidate.is_absolute() else ROOT / candidate
    return ROOT / ".build"


BUILD_ROOT = _build_root()

_GREEN_OUT: dict[str, str] = {}


def _green_out() -> str:
    """Rebuild the compiler fast path, compile the probe strict, run it."""
    if "out" in _GREEN_OUT:
        return _GREEN_OUT["out"]
    java = _java()
    javac = str(Path(java).parent / "javac")
    for mod in ("rts", "compiler"):
        if not (BUILD_ROOT / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    proc = subprocess.run(
        [sys.executable, "scripts/jvm_module_build_fast.py", "compiler"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "jvm_module_build_fast.py compiler rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    tmp = Path(tempfile.mkdtemp(prefix="w194-mathbignat-"))
    (tmp / "W194MathBigNatProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W194MathBigNatProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    _GREEN_OUT["classes"] = str(classes)
    proc = subprocess.run(
        [java, "-Xverify:all",
         "-Xmx1g", "-cp", cp + os.pathsep + str(classes), PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _GREEN_OUT["out"] = out
    return out


def _overlay_out(source: str, filename: str) -> subprocess.CompletedProcess:
    """Compile one family overlay against built classes; run probe on it."""
    java = _java()
    javac = str(Path(java).parent / "javac")
    env = _env()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    tmp = Path(tempfile.mkdtemp(prefix="w194-mathbignat-red-"))
    overlay_src = tmp / filename
    overlay_src.write_text(source, encoding="utf-8")
    overlay_classes = tmp / "overlay"
    overlay_classes.mkdir()
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror", "-d", str(overlay_classes),
         "-cp", cp, str(overlay_src)],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "overlay javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    driver_classes = _GREEN_OUT.get("classes")
    if driver_classes is None:
        _green_out()
        driver_classes = _GREEN_OUT["classes"]
    full_cp = os.pathsep.join(
        [str(overlay_classes), driver_classes, cp])
    return subprocess.run(
        [java, "-Xmx1g", "-cp", full_cp, PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)


# Exact fixed spans excised for the pre-fix replays. Each replay must still
# compile; only the fail-closed behavior is removed.
FIXED_NMATH_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
"""

FIXED_BIGNAT_ENTRY = """\
    if (fn == null || cl == null || m == null) {
      return false;
    }
"""

FIXED_BIGNAT_EMITWITH = """\
    if (cg == null || doc == null || fn == null || cl == null || m == null
        || cl.free() == null || cl.args() == null) {
      return false;
    }
"""

FIXED_BIGNAT_LEGACY = """\
    if (m == null || cl == null || fn == null) {
      return false;
    }
"""

FIXED_BIGNAT_TRYEMIT = """\
    if (cg == null || doc == null || fn == null || cl == null || m == null) {
      return false;
    }
"""

FIXED_BIGNAT_POWEXP = """\
    if (cl == null || cl.args() == null) {
      return null;
    }
"""

FIXED_BIGNAT_SHOWLEN = """\
    if (cl == null) {
      return null;
    }
"""

FIXED_BIGNAT_PRODUCERARG = """\
    if (env == null || key == null) {
      return null;
    }
"""

FIXED_BIGNAT_PRED = """\
    if (cl == null) {
      return false;
    }
"""

FIXED_BYTEPACK_ENTRY = """\
    if (cg == null || fn == null || cl == null || m == null) {
      return false;
    }
"""

FIXED_BYTEPACK_DOC = """\
    if (doc == null) {
      return false;
    }
"""


def _fix_predicate_nmath(source: str) -> bool:
    """True when the null/arity/slot gates are present."""
    return (FIXED_NMATH_GUARD in source
            and "throw refuseArity(op, a.length" in source
            and "checkSlots(op, a, r);" in source
            and "private static IllegalArgumentException refuseSlot("
            in source
            and "private static Primops.Emitter checked(" in source)


def _fix_predicate_bignat(source: str) -> bool:
    """True when every BigNat entry/decline guard is present."""
    return (source.count(FIXED_BIGNAT_ENTRY) >= 2
            and FIXED_BIGNAT_EMITWITH in source
            and FIXED_BIGNAT_LEGACY in source
            and source.count(FIXED_BIGNAT_TRYEMIT) >= 2
            and FIXED_BIGNAT_POWEXP in source
            and FIXED_BIGNAT_SHOWLEN in source
            and FIXED_BIGNAT_PRODUCERARG in source
            and source.count(FIXED_BIGNAT_PRED) >= 2
            and "if (p.lit() != null && p.lit() < 0) {" in source)


def _fix_predicate_bytepack(source: str) -> bool:
    """True when the BytePack entry/doc guards are present."""
    return (FIXED_BYTEPACK_ENTRY in source
            and FIXED_BYTEPACK_DOC in source
            and "private static List<Binder> liveFormals(" in source)


def _pre_fix(source: str, name: str, spans: list[str], pred) -> str:
    replay = source
    for span in spans:
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % name)
        replay = replay.replace(span, "", 1)
    if pred(replay):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _pre_fix_nmath(source: str) -> str:
    """NativeMathFamily: drop null, arity, and slot gates (had arity)."""
    return _pre_fix(source, "nmath", [FIXED_NMATH_GUARD],
                    _fix_predicate_nmath)


def _pre_fix_bignat(source: str) -> str:
    """BigNatIntrinsic: drop entry, legacy, speculation, and shape guards."""
    out = source
    for span, times in ((FIXED_BIGNAT_ENTRY, 2),
                        (FIXED_BIGNAT_TRYEMIT, 2),
                        (FIXED_BIGNAT_PRED, 2)):
        for _ in range(times):
            if span not in out:
                raise AssertionError(
                    "bignat span changed; update the synthesis replay")
            out = out.replace(span, "", 1)
    for span in (FIXED_BIGNAT_EMITWITH, FIXED_BIGNAT_LEGACY,
                 FIXED_BIGNAT_POWEXP, FIXED_BIGNAT_SHOWLEN,
                 FIXED_BIGNAT_PRODUCERARG):
        out = _pre_fix(out, "bignat-%r" % span[:24], [span],
                       lambda s: False)
    if _fix_predicate_bignat(out):
        raise AssertionError(
            "bignat synthesis replay still passes the predicate")
    return out


def _pre_fix_bytepack(source: str) -> str:
    """BytePackIntrinsic: drop the entry and doc guards (had neither)."""
    return _pre_fix(source, "bytepack",
                    [FIXED_BYTEPACK_ENTRY, FIXED_BYTEPACK_DOC],
                    _fix_predicate_bytepack)


def _markers_for(op: str, binary: bool) -> tuple[list[str], ...]:
    """(valid markers, arity markers, null markers, slot markers)."""
    bad = BINARY_BAD if binary else UNARY_BAD
    valid = ["ok w194-nativemath-%s-valid" % op,
             "ok w194-nativemath-%s-verify" % op,
             "ok w194-nativemath-%s-target" % op,
             "ok w194-nativemath-%s-edge" % op]
    arity = ["ok w194-nativemath-arity-%s-%dx%d" % (op, na, nr)
             for na, nr in bad]
    nulls = ["ok w194-nativemath-null-%s-%s" % (op, lane)
             for lane in ("cb", "a", "r")]
    slots = ["ok w194-nativemath-slot-%s-%s" % (op, attack)
             for attack in ("neg0", "min0", "bigN", "maxN", "negR")]
    return valid, arity, nulls, slots


def _all_markers() -> tuple[list[str], list[str], list[str]]:
    valid: list[str] = []
    arity: list[str] = []
    adverse: list[str] = []
    for op, _facade, binary in NROWS:
        v, a, n, s = _markers_for(op, binary)
        valid.extend(v)
        arity.extend(a)
        adverse.extend(n + s)
    return valid, arity, adverse


BIGNAT_DECLINED = (
    "ok w194-bignat-null-entry-m",
    "ok w194-bignat-null-entry-fn",
    "ok w194-bignat-null-entry-cl",
    "ok w194-bignat-null-emitwith",
    "ok w194-bignat-null-trypow2",
    "ok w194-bignat-null-tryshowlen",
    "ok w194-bignat-null-ispow2",
    "ok w194-bignat-null-isshowlen",
    "ok w194-bignat-null-producerarg",
    "ok w194-bignat-unknown-producerarg",
)

LIMB_ORACLES = (
    "ok w194-limb-nlimbs-null",
    "ok w194-limb-nlimbs-empty",
    "ok w194-limb-nlimbs-one",
    "ok w194-limb-size-null",
    "ok w194-limb-size-empty",
    "ok w194-limb-index-neg",
    "ok w194-limb-index-oob",
    "ok w194-limb-index-valid",
    "ok w194-limb-iszero-null",
    "ok w194-limb-iszero-empty",
)

BYTEPACK_DECLINED = (
    "ok w194-bytepack-null-cl",
    "ok w194-bytepack-null-fn",
    "ok w194-bytepack-null-all",
)

PACK_VERDICTS = (
    "ok w194-pack-consts",
    "ok w194-pack-count-nonw1",
    "ok w194-pack-count-negative",
    "ok w194-pack-count-overcap",
    "ok w194-pack-count-zeroexact",
)


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class MathBigNatFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (NATIVEMATH_FAMILY, BIGNAT_INTRINSIC,
                     BYTEPACK_INTRINSIC):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_nmath_guards_present(self) -> None:
        text = NATIVEMATH_FAMILY.read_text(encoding="utf-8")
        for needle in (
                "private static IllegalArgumentException refuseArity(",
                "private static IllegalArgumentException refuseNullSlots(",
                "private static IllegalArgumentException refuseSlot(",
                "private static void checkSlots(String op, int[] a, int[] r)",
                "private static Primops.Emitter checked(",
                "MAX_LOCAL",
                '"nativemath "',
                "Note [W194-01 NativeMath Emitter Slot Guards]"):
            self.assertIn(needle, text,
                          "%s missing %r" % (NATIVEMATH_FAMILY.name, needle))

    def test_nmath_registrations_checked(self) -> None:
        text = NATIVEMATH_FAMILY.read_text(encoding="utf-8")
        self.assertEqual(text.count('out.put("'), 34,
                         "nativemath must register exactly 34 emitters")
        self.assertIn('return checked(op, 1, 1, body);', text,
                      "unary lane unwrapped")
        self.assertIn('return checked(op, 2, 1, body);', text,
                      "power lane unwrapped")
        self.assertIn('lane2("**##", "powerDouble")', text)
        self.assertIn('lane2("powerFloat#", "powerFloat")', text)

    def test_bignat_guards_present(self) -> None:
        text = BIGNAT_INTRINSIC.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("if (fn == null || cl == null || m == null) {"), 2,
            "entry guards must cover both overloads")
        self.assertGreaterEqual(
            text.count("if (cg == null || doc == null "
                       "|| fn == null || cl == null || m == null) {"), 2,
            "speculation guards must cover both shapes")
        for needle in (
                "|| cl.free() == null || cl.args() == null) {",
                "if (m == null || cl == null || fn == null) {",
                "if (p.lit() != null && p.lit() < 0) {",
                "if (env == null || key == null) {",
                "if (cl == null || cl.args() == null) {",
                "Note [W194-01 BigNat Intrinsic Entry Guards]"):
            self.assertIn(needle, text,
                          "%s missing %r" % (BIGNAT_INTRINSIC.name, needle))
        self.assertGreaterEqual(
            text.count("if (cl == null) {\n      return false;\n    }"), 2,
            "shape predicates must cover both pow2 and showlen")

    def test_bytepack_guards_present(self) -> None:
        text = BYTEPACK_INTRINSIC.read_text(encoding="utf-8")
        for needle in (
                "if (cg == null || fn == null || cl == null || m == null) {",
                "if (doc == null) {",
                "if (args == null) {",
                "if (r == null) {",
                "if (live == null) {",
                "liveRes == null",
                "Note [W194-01 BytePack Intrinsic Entry Guards]"):
            self.assertIn(needle, text,
                          "%s missing %r"
                          % (BYTEPACK_INTRINSIC.name, needle))

    def test_no_benchmark_special_casing(self) -> None:
        for path in (NATIVEMATH_FAMILY, BIGNAT_INTRINSIC,
                     BYTEPACK_INTRINSIC):
            code = _code_without_comments(path).lower()
            for token in ("w194", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))

    def test_linux_crypto_flag_centralized(self) -> None:
        """Linux CAS/OpenSSL legs must carry -optl-lcrypto."""
        if sys.platform.startswith("linux"):
            self.assertEqual(_ghc_link_opts(), ["-optl-lcrypto"])
        else:
            self.assertEqual(_ghc_link_opts(), [])


# (source path, overlay filename, synthesis, expect_red, red legs,
#  legs that stay green on the replay).
REPLAYS = (
    (NATIVEMATH_FAMILY, "NativeMathFamily.java", _pre_fix_nmath, True, (
        "NOT OK w194-nativemath-null-expDouble#-a",
        "NOT OK w194-nativemath-slot-expDouble#-neg0",
        "NOT OK w194-nativemath-slot-expDouble#-negR",
        "NOT OK w194-nativemath-arity-**##-1x1"), (
        "ok w194-nativemath-expDouble#-valid",
        "ok w194-nativemath-expDouble#-edge",
        "ok w194-nativemath-**##-target")),
    (BIGNAT_INTRINSIC, "BigNatIntrinsic.java", _pre_fix_bignat, True, (
        "NOT OK w194-bignat-null-entry-m",
        "NOT OK w194-bignat-null-entry-fn",
        "NOT OK w194-bignat-null-entry-cl",
        "NOT OK w194-bignat-null-emitwith",
        "NOT OK w194-bignat-null-trypow2",
        "NOT OK w194-bignat-null-isshowlen",
        "NOT OK w194-bignat-null-ispow2"), (
        "ok w194-limb-nlimbs-null",
        "ok w194-limb-index-neg",
        "ok w194-nativemath-expDouble#-valid")),
    (BYTEPACK_INTRINSIC, "BytePackIntrinsic.java", _pre_fix_bytepack, True, (
        "NOT OK w194-bytepack-null-cl",
        "NOT OK w194-bytepack-null-fn"), (
        "ok w194-pack-count-negative",
        "ok w194-limb-nlimbs-null")),
)


class MathBigNatRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        cases = (
            (NATIVEMATH_FAMILY, _fix_predicate_nmath, _pre_fix_nmath),
            (BIGNAT_INTRINSIC, _fix_predicate_bignat, _pre_fix_bignat),
            (BYTEPACK_INTRINSIC, _fix_predicate_bytepack,
             _pre_fix_bytepack),
        )
        for path, pred, synth in cases:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = synth(source)
                self.assertFalse(pred(replay),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(pred(source),
                                "predicate must pass on the fixed source")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w194-mathbignat-driver PASS", out)
        for path, filename, synth, expect_red, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(synth(source), filename)
                red = (proc.stdout.decode("utf-8", "replace")
                       + proc.stderr.decode("utf-8", "replace"))
                if expect_red:
                    self.assertNotEqual(
                        proc.returncode, 0,
                        "pre-fix %s overlay must fail:\\n%s" % (filename, red))
                    for leg in red_legs:
                        self.assertIn(leg, red,
                                      "pre-fix leg not red: %s\\n%s" % (leg, red))
                else:
                    self.assertEqual(
                        proc.returncode, 0,
                        "behavior-preserving %s replay must stay green:\\n%s"
                        % (filename, red))
                for leg in green_legs:
                    self.assertIn(leg, red,
                                  "pre-existing guard regressed: %s\\n%s"
                                  % (leg, red))


class MathBigNatPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _arity, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("ok w194-rows-registered", out)
        self.assertIn("w194-mathbignat-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)

    def test_limb_oracles_agree(self) -> None:
        out = _green_out()
        for marker in LIMB_ORACLES:
            self.assertIn(marker, out,
                          "limb leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("w194-mathbignat-driver PASS", out)
        self.assertNotIn("NOT OK ", out)


class MathBigNatNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, arity, adverse = _all_markers()
        for marker in arity + adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("w194-mathbignat-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)

    def test_decline_verdicts(self) -> None:
        out = _green_out()
        for marker in (BIGNAT_DECLINED + BYTEPACK_DECLINED
                       + PACK_VERDICTS):
            self.assertIn(marker, out,
                          "decline leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("w194-mathbignat-driver PASS", out)
        self.assertNotIn("NOT OK ", out)


if __name__ == "__main__":
    unittest.main()


