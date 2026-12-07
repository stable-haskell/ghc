# SPDX-License-Identifier: Apache-2.0
"""Pixel W205 misc-families emitter edge-case triad.

Audits the seven remaining Wave 205 emitter families
(``WordQuotRem2Family``, ``PrefetchFamily``, ``NoDuplicateFamily``,
``ShowBytesFamily``, ``AnnotateStackFamily``, ``EtcTraceFamily``,
``ThreadObserveFamily``): every plain emitter must fail closed on a null
builder/slot array, an off-arity slot array, and a negative or
past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``) slot value,
with an op-attributed ``IllegalArgumentException`` instead of a bare
``NullPointerException``, the JVM's own bounds refusal, or a silently
emitted corrupt classfile. The audit-probe shape ``(null, [], [])``
refuses with the same attributed diagnostic on every plain row here
(``ArrayFamily`` parity) and answers with the owner
``IllegalStateException`` on the single Codegen-owned
``annotateStack#`` stub (``ConcurrencyFamily``/``DelayFamily``
passthrough parity: the probe passes through, every other malformed
shape refuses closed).

Pre-fix defects (owned ``checked`` paths):

* ``WordQuotRem2Family``, ``ShowBytesFamily``, ``EtcTraceFamily``:
  arity guard only; null carriers/slots escaped as the raw
  ``NullPointerException`` and negative or past-limit slots were
  silently emitted.
* ``PrefetchFamily`` / ``NoDuplicateFamily``: arity guard only, and the
  erasure bodies never touch their slots, so null builders succeeded
  silently and every out-of-range slot was silently admitted.
* ``ThreadObserveFamily``: no guard at all; the raw ``r[0]`` indexing
  surfaced as the JVM's own bounds refusal.
* ``AnnotateStackFamily``: the refusing stub threw its owner message
  for every misuse with no arity signal, and the ``emitAnnotate``
  handler dereferenced its inputs unchecked.

Fix (owned paths only): the same ``checked(op, wantArgs, wantResults)``
wrapper plus ``checkSlots`` value gate (precedence null, arity, slot
values, emit) with the null-hostile ``slotCount`` (null saws ``-1``)
and the cold ``refuseBuilder``/``refuseSlot`` builders on every plain
emitter; the ``annotateStack#`` stub uses ``checkedOwned`` with the
exact-probe passthrough; the handler pins its inputs with
``Objects.requireNonNull``. Valid arities emit byte-identical bodies.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard blocks excised, still
  compiling) fails its source predicate, and the pre-fix overlays go
  red at runtime while the fixed tree is green. Arity and null-array
  legs stay green on the plain replays (the surviving ``slotCount``
  arity gate still attributes them); the probe leg goes red on every
  replay, which pins the builder gate exactly: non-(0, 0) plain rows
  fall back to the arity diagnostic instead of the null-builder
  diagnostic, the ``(0, 0)`` ``noDuplicate#`` probe is silently
  admitted by the guard-free erasure, and the owned stub falls back
  to the arity diagnostic instead of the owner refusal.
* positive (+): every registered emitter (25 rows) emits its valid
  shape, the emitted class verifies clean, and the single emitted call
  targets the audited RTS entry with the frozen descriptor (erasure
  rows pin zero invocations); the ``annotateStack#`` stub answers the
  exact probe and the exact shape with its owner refusal; and the
  ``quotRemWord2#`` runtime bridge divides exactly, including the
  overflow and divide-by-zero refusals.
* negative (-): off-arity shapes, null builder/slots, the
  ``(null, [], [])`` audit probe, negative slots, and past-limit slots
  (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``) all refuse with the
  op-attributed text, deterministically, with no emission.

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux; classpaths use
``os.pathsep`` so the harness runs under ``nix develop --offline`` on
both platforms.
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

WORDQUOTREM2_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/WordQuotRem2Family.java"
PREFETCH_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/PrefetchFamily.java"
NODUPLICATE_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/NoDuplicateFamily.java"
SHOWBYTES_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ShowBytesFamily.java"
ANNOTATESTACK_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/AnnotateStackFamily.java"
ETCTRACE_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/EtcTraceFamily.java"
THREADOBSERVE_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ThreadObserveFamily.java"

# (family, op, kind) in probe emission order.
ROWS: tuple[tuple[str, str, str], ...] = (
    ("wordquotrem2", "quotRemWord2#", "QUOTREM"),
    ("prefetch", "prefetchByteArray0#", "PF2"),
    ("prefetch", "prefetchByteArray1#", "PF2"),
    ("prefetch", "prefetchByteArray2#", "PF2"),
    ("prefetch", "prefetchByteArray3#", "PF2"),
    ("prefetch", "prefetchMutableByteArray0#", "PF2"),
    ("prefetch", "prefetchMutableByteArray1#", "PF2"),
    ("prefetch", "prefetchMutableByteArray2#", "PF2"),
    ("prefetch", "prefetchMutableByteArray3#", "PF2"),
    ("prefetch", "prefetchAddr0#", "PF2"),
    ("prefetch", "prefetchAddr1#", "PF2"),
    ("prefetch", "prefetchAddr2#", "PF2"),
    ("prefetch", "prefetchAddr3#", "PF2"),
    ("prefetch", "prefetchValue0#", "PF1"),
    ("prefetch", "prefetchValue1#", "PF1"),
    ("prefetch", "prefetchValue2#", "PF1"),
    ("prefetch", "prefetchValue3#", "PF1"),
    ("noduplicate", "noDuplicate#", "NODUP"),
    ("showbytes", "integerToStringBytes#", "SHOW1"),
    ("showbytes", "foldByteArrayLinear#", "SHOW5"),
    ("annotatestack", "annotateStack#", "ANN0T"),
    ("etctrace", "traceEvent#", "EV1"),
    ("etctrace", "traceBinaryEvent#", "EV2"),
    ("etctrace", "traceMarker#", "EV1"),
    ("threadobserve", "listThreads#", "LIST"),
)

WANT_SHAPE = {"QUOTREM": (3, 2), "PF2": (2, 0), "PF1": (1, 0),
              "NODUP": (0, 0), "SHOW1": (1, 1), "SHOW5": (5, 1),
              "ANN0T": (2, 0), "EV1": (1, 0), "EV2": (2, 0),
              "LIST": (0, 1)}

BAD_SHAPES = {
    "QUOTREM": ((0, 0), (2, 2), (3, 1), (3, 3), (4, 2)),
    "PF2": ((0, 0), (1, 0), (3, 0), (2, 1)),
    "PF1": ((0, 0), (2, 0), (1, 1)),
    "NODUP": ((1, 0), (0, 1), (1, 1)),
    "SHOW1": ((0, 0), (1, 0), (1, 2), (2, 1)),
    "SHOW5": ((0, 0), (4, 1), (5, 0), (5, 2), (6, 1)),
    "ANN0T": ((0, 0), (1, 0), (2, 1), (3, 0)),
    "EV1": ((0, 0), (2, 0), (1, 1)),
    "EV2": ((0, 0), (1, 0), (2, 1), (3, 0)),
    "LIST": ((0, 0), (1, 1), (0, 2)),
}

PROBE_MAIN = "ghcjvm.compiler.W205MiscProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;
import java.util.ArrayList;
import java.util.List;

public final class W205MiscProbe {
  private W205MiscProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum Kind { QUOTREM, PF2, PF1, NODUP, SHOW1, SHOW5, ANN0T, EV1, EV2, LIST }

  private record Row(String family, String op, Kind kind) {}

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_HSARRAY = ClassDesc.of("ghcjvm.rts.HsArray");

  private static final List<Row> ROWS = List.of(
      new Row("wordquotrem2", "quotRemWord2#", Kind.QUOTREM),
      new Row("prefetch", "prefetchByteArray0#", Kind.PF2),
      new Row("prefetch", "prefetchByteArray1#", Kind.PF2),
      new Row("prefetch", "prefetchByteArray2#", Kind.PF2),
      new Row("prefetch", "prefetchByteArray3#", Kind.PF2),
      new Row("prefetch", "prefetchMutableByteArray0#", Kind.PF2),
      new Row("prefetch", "prefetchMutableByteArray1#", Kind.PF2),
      new Row("prefetch", "prefetchMutableByteArray2#", Kind.PF2),
      new Row("prefetch", "prefetchMutableByteArray3#", Kind.PF2),
      new Row("prefetch", "prefetchAddr0#", Kind.PF2),
      new Row("prefetch", "prefetchAddr1#", Kind.PF2),
      new Row("prefetch", "prefetchAddr2#", Kind.PF2),
      new Row("prefetch", "prefetchAddr3#", Kind.PF2),
      new Row("prefetch", "prefetchValue0#", Kind.PF1),
      new Row("prefetch", "prefetchValue1#", Kind.PF1),
      new Row("prefetch", "prefetchValue2#", Kind.PF1),
      new Row("prefetch", "prefetchValue3#", Kind.PF1),
      new Row("noduplicate", "noDuplicate#", Kind.NODUP),
      new Row("showbytes", "integerToStringBytes#", Kind.SHOW1),
      new Row("showbytes", "foldByteArrayLinear#", Kind.SHOW5),
      new Row("annotatestack", "annotateStack#", Kind.ANN0T),
      new Row("etctrace", "traceEvent#", Kind.EV1),
      new Row("etctrace", "traceBinaryEvent#", Kind.EV2),
      new Row("etctrace", "traceMarker#", Kind.EV1),
      new Row("threadobserve", "listThreads#", Kind.LIST));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "wordquotrem2" -> new WordQuotRem2Family().emitters().get(row.op());
      case "prefetch" -> new PrefetchFamily().emitters().get(row.op());
      case "noduplicate" -> new NoDuplicateFamily().emitters().get(row.op());
      case "showbytes" -> new ShowBytesFamily().emitters().get(row.op());
      case "annotatestack" -> new AnnotateStackFamily().emitters().get(row.op());
      case "etctrace" -> new EtcTraceFamily().emitters().get(row.op());
      default -> new ThreadObserveFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] argsFor(Kind kind) {
    return switch (kind) {
      case QUOTREM -> new int[] {0, 2, 4};
      case PF2 -> new int[] {0, 1};
      case PF1 -> new int[] {0};
      case NODUP -> new int[0];
      case SHOW1 -> new int[] {0};
      case SHOW5 -> new int[] {0, 1, 3, 5, 7};
      case ANN0T -> new int[] {0, 1};
      case EV1 -> new int[] {2};
      case EV2 -> new int[] {2, 3};
      case LIST -> new int[0];
    };
  }

  private static int[] resultsFor(Kind kind) {
    return switch (kind) {
      case QUOTREM -> new int[] {6, 8};
      case PF2, PF1, NODUP, ANN0T, EV1, EV2 -> new int[0];
      case SHOW1 -> new int[] {1};
      case SHOW5 -> new int[] {9};
      case LIST -> new int[] {2};
    };
  }

  private static String tryBuild(Primops.Emitter e, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w205.Stub");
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

  private static String tryDirect(
      Primops.Emitter e, CodeBuilder cb, int[] a, int[] r) {
    try {
      e.emit(cb, a, r);
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static void expectRefusal(
      String leg, String result, String mark, String kind) {
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark) && result.contains(kind), result);
  }

  private static void expectOwned(String leg, String result) {
    check(leg, result.startsWith("java.lang.IllegalStateException:")
        && result.contains("annotateStack#")
        && result.contains("must be emitted by Codegen"), result);
  }

  private static int[][] badShapes(Kind kind) {
    return switch (kind) {
      case QUOTREM -> new int[][] {{0, 0}, {2, 2}, {3, 1}, {3, 3}, {4, 2}};
      case PF2 -> new int[][] {{0, 0}, {1, 0}, {3, 0}, {2, 1}};
      case PF1 -> new int[][] {{0, 0}, {2, 0}, {1, 1}};
      case NODUP -> new int[][] {{1, 0}, {0, 1}, {1, 1}};
      case SHOW1 -> new int[][] {{0, 0}, {1, 0}, {1, 2}, {2, 1}};
      case SHOW5 -> new int[][] {{0, 0}, {4, 1}, {5, 0}, {5, 2}, {6, 1}};
      case ANN0T -> new int[][] {{0, 0}, {1, 0}, {2, 1}, {3, 0}};
      case EV1 -> new int[][] {{0, 0}, {2, 0}, {1, 1}};
      case EV2 -> new int[][] {{0, 0}, {1, 0}, {2, 1}, {3, 0}};
      case LIST -> new int[][] {{0, 0}, {1, 1}, {0, 2}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static MethodTypeDesc bridgeFor(Kind kind) {
    return switch (kind) {
      case QUOTREM -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long);
      case PF2, PF1, NODUP -> MethodTypeDesc.of(ConstantDescs.CD_void);
      case SHOW1 -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object);
      case SHOW5 -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long,
          ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long);
      case EV1, EV2 -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, CD_FIBER, CD_ADDR, ConstantDescs.CD_long);
      case LIST -> MethodTypeDesc.of(CD_HSARRAY,
          ConstantDescs.CD_Object, CD_FIBER);
      // ANN0T is Codegen-owned: no valid emission bridge exists.
      case ANN0T -> throw new AssertionError("no bridge for ANN0T");
    };
  }

  private static byte[] validBytes(Row row) {
    ClassDesc cd = ClassDesc.of("w205.Valid");
    MethodTypeDesc mt = bridgeFor(row.kind());
    int[] a = argsFor(row.kind());
    int[] r = resultsFor(row.kind());
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "bridge" + row.op().replace("#", "").replace(":", "_"), mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, a, r);
          if (row.kind() == Kind.LIST) {
            cb.aload(r[0]);
            cb.areturn();
          } else {
            cb.return_();
          }
        }));
  }

  private static List<InvokeInstruction> callsIn(byte[] bytes, String owner) {
    try {
      return ClassFile.of().parse(bytes).methods().stream()
          .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
          .filter(InvokeInstruction.class::isInstance)
          .map(InvokeInstruction.class::cast)
          .filter(i -> i.method().owner().asInternalName().equals(owner))
          .toList();
    } catch (Throwable t) {
      throw new AssertionError("parse threw " + t);
    }
  }

  private static void validLegs(Row row) {
    if (row.kind() == Kind.ANN0T) {
      // Codegen-owned: the exact shape with a live builder reaches the
      // owner refusal, and the exact audit probe does too (parity leg).
      String stem = "w205-" + row.family() + "-";
      expectOwned(stem + "owned-" + row.op(),
          tryBuild(emitter(row), argsFor(row.kind()), resultsFor(row.kind())));
      expectOwned(stem + "probe-" + row.op(),
          tryDirect(emitter(row), null, new int[0], new int[0]));
      return;
    }
    String stem = "w205-" + row.family() + "-" + row.op();
    byte[] bytes;
    try {
      bytes = validBytes(row);
    } catch (Throwable t) {
      check(stem + "-valid", false, "threw " + t);
      check(stem + "-verify", false, "no bytes");
      check(stem + "-target", false, "no bytes");
      return;
    }
    check(stem + "-valid", true, "emitted");
    var errors = ClassFile.of().verify(bytes);
    check(stem + "-verify", errors.isEmpty(), "verify: " + errors);
    switch (row.kind()) {
      case PF2, PF1, NODUP -> {
        List<InvokeInstruction> calls =
            callsIn(bytes, "ghcjvm/rts/BigNatOps");
        check(stem + "-target", calls.isEmpty(), "calls=" + calls.size());
      }
      case QUOTREM -> {
        List<InvokeInstruction> calls = callsIn(bytes, "java/lang/Long");
        long div = calls.stream()
            .filter(i -> i.method().name().stringValue().equals("divideUnsigned"))
            .filter(i -> i.method().type().stringValue().equals("(JJ)J")).count();
        long cmp = calls.stream()
            .filter(i -> i.method().name().stringValue().equals("compareUnsigned"))
            .filter(i -> i.method().type().stringValue().equals("(JJ)I")).count();
        check(stem + "-target", div == 1 && cmp >= 1,
            "div=" + div + " cmp=" + cmp);
      }
      case SHOW1 -> check(stem + "-target",
          callsIn(bytes, "ghcjvm/rts/BigNatOps").stream().anyMatch(
              i -> i.opcode() == Opcode.INVOKESTATIC
                  && i.method().name().stringValue().equals("integerToStringBytesBoxed")
                  && i.method().type().stringValue()
                      .equals("(Ljava/lang/Object;)Lghcjvm/rts/ByteArray;")),
          "boxed show call");
      case SHOW5 -> check(stem + "-target",
          callsIn(bytes, "ghcjvm/rts/BigNatOps").stream().anyMatch(
              i -> i.opcode() == Opcode.INVOKESTATIC
                  && i.method().name().stringValue().equals("foldByteArrayLinear")
                  && i.method().type().stringValue()
                      .equals("(Ljava/lang/Object;JJJJ)J")),
          "fold call");
      case EV1 -> check(stem + "-target",
          callsIn(bytes, "ghcjvm/rts/TraceSink").stream().anyMatch(
              i -> i.opcode() == Opcode.INVOKESTATIC
                  && i.method().name().stringValue()
                      .equals(row.op().equals("traceMarker#")
                          ? "traceMarker" : "traceEvent")
                  && i.method().type().stringValue()
                      .equals("(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)V")),
          "trace call");
      case EV2 -> check(stem + "-target",
          callsIn(bytes, "ghcjvm/rts/TraceSink").stream().anyMatch(
              i -> i.opcode() == Opcode.INVOKESTATIC
                  && i.method().name().stringValue().equals("traceBinaryEvent")
                  && i.method().type().stringValue()
                      .equals("(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;J)V")),
          "binary trace call");
      case LIST -> check(stem + "-target",
          callsIn(bytes, "ghcjvm/rts/ThreadObserveOps").stream().anyMatch(
              i -> i.opcode() == Opcode.INVOKESTATIC
                  && i.method().name().stringValue().equals("listThreads")
                  && i.method().type().stringValue()
                      .equals("(Lghcjvm/rts/Fiber;)Lghcjvm/rts/HsArray;")),
          "listThreads call");
      case ANN0T -> throw new AssertionError("unreachable");
    }
  }

  private static byte[] quotRemRtBytes() {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.W205QuotRemRt");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void,
        ConstantDescs.CD_long, ConstantDescs.CD_long,
        ConstantDescs.CD_long, ClassDesc.ofDescriptor("[J"));
    return ClassFile.of().build(cd, clb -> clb.withMethodBody("quotremProbe",
        mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          new WordQuotRem2Family().emitters().get("quotRemWord2#")
              .emit(cb, new int[] {0, 2, 4}, new int[] {7, 9});
          cb.aload(6);
          cb.iconst_0();
          cb.lload(7);
          cb.lastore();
          cb.aload(6);
          cb.iconst_1();
          cb.lload(9);
          cb.lastore();
          cb.return_();
        }));
  }

  private static long[] invokeRt(java.lang.reflect.Method m,
      String leg, long hi, long lo, long d) {
    try {
      long[] out = new long[2];
      m.invoke(null, hi, lo, d, out);
      return out;
    } catch (Throwable t) {
      check(leg, false, "threw " + t);
      return null;
    }
  }

  private static void runtimeLegs() throws Throwable {
    Class<?> rt =
        MethodHandles.lookup().defineClass(quotRemRtBytes());
    var m = rt.getMethod("quotremProbe",
        long.class, long.class, long.class, long[].class);
    long[] out = invokeRt(m, "w205-wordquotrem2-rt-quotRemWord2#-q0", 0L, 10L, 3L);
    check("w205-wordquotrem2-rt-quotRemWord2#-q0",
        out != null && out[0] == 3L && out[1] == 1L,
        out == null ? "no result" : "q=" + out[0] + " r=" + out[1]);
    out = invokeRt(m, "w205-wordquotrem2-rt-quotRemWord2#-q1", 0L, -1L, 10L);
    check("w205-wordquotrem2-rt-quotRemWord2#-q1",
        out != null && out[0] == 1844674407370955161L && out[1] == 5L,
        out == null ? "no result" : "q=" + out[0] + " r=" + out[1]);
    out = invokeRt(m, "w205-wordquotrem2-rt-quotRemWord2#-q2", 1L, 0L, 2L);
    check("w205-wordquotrem2-rt-quotRemWord2#-q2",
        out != null && out[0] == Long.MIN_VALUE && out[1] == 0L,
        out == null ? "no result" : "q=" + out[0] + " r=" + out[1]);
    try {
      m.invoke(null, 5L, 7L, 5L, new long[2]);
      check("w205-wordquotrem2-rt-quotRemWord2#-overflow",
          false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t instanceof java.lang.reflect.InvocationTargetException
          ? t.getCause() : t;
      check("w205-wordquotrem2-rt-quotRemWord2#-overflow",
          c instanceof ArithmeticException
              && "quotRemWord2#: high word >= divisor".equals(c.getMessage()),
          "threw " + c);
    }
    try {
      m.invoke(null, 0L, 7L, 0L, new long[2]);
      check("w205-wordquotrem2-rt-quotRemWord2#-divzero", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t instanceof java.lang.reflect.InvocationTargetException
          ? t.getCause() : t;
      check("w205-wordquotrem2-rt-quotRemWord2#-divzero",
          c instanceof ArithmeticException
              && "/ by zero".equals(c.getMessage()),
          "threw " + c);
    }
  }

  private static void arityLegs(Row row) {
    Primops.Emitter e = emitter(row);
    for (int[] shape : badShapes(row.kind())) {
      int[] a = new int[shape[0]];
      int[] r = new int[shape[1]];
      for (int i = 0; i < a.length; i++) {
        a[i] = i;
      }
      for (int i = 0; i < r.length; i++) {
        r[i] = 10 + i;
      }
      expectRefusal("w205-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, a, r),
          row.op(), "arity");
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w205-" + row.family() + "-null-" + row.op() + "-";
    // The null-carrier leg drives a null builder directly at the
    // null-builder diagnostic. The null-array legs build with a live
    // builder so the null side saws -1 (never 0) and lands in the
    // attributed arity diagnostic instead; the Codegen-owned stub
    // agrees (its passthrough needs a null carrier, so a live builder
    // with a null array falls through to the same arity gate).
    expectRefusal(stem + "cb",
        tryDirect(e, null, argsFor(row.kind()), resultsFor(row.kind())),
        row.op(), "null CodeBuilder");
    expectRefusal(stem + "a",
        tryBuild(e, null, resultsFor(row.kind())), row.op(), "arity");
    expectRefusal(stem + "r",
        tryBuild(e, argsFor(row.kind()), null), row.op(), "arity");
  }

  private static void probeLeg(Row row) {
    if (row.kind() == Kind.ANN0T) {
      return;
    }
    // Audit-probe parity (ArrayFamily discipline): the (null, [], [])
    // probe refuses with the attributed diagnostic, never a raw
    // NullPointerException and never a silent admit.
    expectRefusal("w205-" + row.family() + "-probe-" + row.op(),
        tryDirect(emitter(row), null, new int[0], new int[0]),
        row.op(), "null CodeBuilder");
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w205-" + row.family() + "-slot-" + row.op() + "-";
    int[] a = argsFor(row.kind());
    int[] r = resultsFor(row.kind());
    if (a.length > 0) {
      expectRefusal(stem + "neg0", tryBuild(e, withSlot(a, 0, -1), r),
          row.op(), "slot index out of bounds");
      expectRefusal(stem + "min0",
          tryBuild(e, withSlot(a, 0, Integer.MIN_VALUE), r),
          row.op(), "slot index out of bounds");
      expectRefusal(stem + "bigN",
          tryBuild(e, withSlot(a, a.length - 1, 65536), r),
          row.op(), "slot index out of bounds");
      expectRefusal(stem + "maxN",
          tryBuild(e, withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
          row.op(), "slot index out of bounds");
    }
    if (r.length > 0) {
      expectRefusal(stem + "negR", tryBuild(e, a, withSlot(r, 0, -1)),
          row.op(), "slot index out of bounds");
      if (a.length == 0) {
        expectRefusal(stem + "minR",
            tryBuild(e, a, withSlot(r, 0, Integer.MIN_VALUE)),
            row.op(), "slot index out of bounds");
        expectRefusal(stem + "bigR",
            tryBuild(e, a, withSlot(r, r.length - 1, 65536)),
            row.op(), "slot index out of bounds");
        expectRefusal(stem + "maxR",
            tryBuild(e, a, withSlot(r, r.length - 1, Integer.MAX_VALUE)),
            row.op(), "slot index out of bounds");
      }
    }
    // NODUP is (0, 0): both lanes are empty, so every non-empty array is
    // off-arity and the slot gate is vacuous (pinned for shape uniformity
    // exactly as ConcurrencyFamily documents for yield#).
  }

  public static void main(String[] args) throws Throwable {
    List<String> seen = new ArrayList<>();
    for (Row row : ROWS) {
      if (!seen.contains(row.op())) {
        seen.add(row.op());
      }
      validLegs(row);
      arityLegs(row);
      nullLegs(row);
      probeLeg(row);
      slotLegs(row);
    }
    runtimeLegs();
    check("w205-rows-registered", seen.size() == 25, "seen=" + seen.size());
    if (failures != 0) {
      System.out.println("w205-misc-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w205-misc-driver PASS");
  }
}
"""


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
    tmp = Path(tempfile.mkdtemp(prefix="w205-misc-"))
    (tmp / "W205MiscProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W205MiscProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    _GREEN_OUT["classes"] = str(classes)
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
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
    tmp = Path(tempfile.mkdtemp(prefix="w205-misc-red-"))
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
        [java, "--enable-native-access=ALL-UNNAMED",
         "-Xmx1g", "-cp", full_cp, PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)


# Exact fixed spans excised for the pre-fix replays. Each replay must still
# compile; only the fail-closed behavior is removed.
FIXED_BUILDER_GUARD = """\
      if (cb == null) {
        throw refuseBuilder(op);
      }
"""

FIXED_SLOT_CALL = "      checkSlots(op, a, r);\n"

FIXED_PROBE_PASSTHROUGH = """\
      if (cb == null && a != null && r != null && a.length == 0 && r.length == 0) {
        body.emit(cb, a, r);
        return;
      }
"""


def _fix_predicate_plain(source: str) -> bool:
    """True when the plain null/arity/slot gate is fully present."""
    return ("throw refuseBuilder(op);" in source
            and "throw refuseArity(op, sawArgs, sawResults" in source
            and FIXED_SLOT_CALL in source
            and "private static IllegalArgumentException refuseSlot(" in source
            and "private static int slotCount(int[] slots)" in source)


def _fix_predicate_owned(source: str) -> bool:
    """True when the Codegen-owned stub gate is fully present."""
    return ("a.length == 0 && r.length == 0" in source
            and "throw refuseBuilder(op);" in source
            and FIXED_SLOT_CALL in source
            and "checkedOwned(\"annotateStack#\", 2, 0," in source)


def _pre_fix(source: str, name: str, spans: list[str],
             predicate) -> str:
    replay = source
    for span in spans:
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % name)
        replay = replay.replace(span, "", 1)
    if predicate(replay):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _pre_fix_plain(source: str) -> str:
    """Plain rows: drop the null-builder and slot gates (arity kept)."""
    return _pre_fix(source, "plain-guard family",
                    [FIXED_BUILDER_GUARD, FIXED_SLOT_CALL],
                    _fix_predicate_plain)


def _pre_fix_owned(source: str) -> str:
    """Owned stub: drop the probe passthrough, builder, and slot gates."""
    return _pre_fix(source, "owned-stub family",
                    [FIXED_PROBE_PASSTHROUGH, FIXED_BUILDER_GUARD,
                     FIXED_SLOT_CALL],
                    _fix_predicate_owned)


def _markers_for(family: str, op: str, kind: str) -> tuple[list[str], ...]:
    """(valid markers, adverse markers incl. the audit-probe leg)."""
    if kind == "ANN0T":
        valid = ["ok w205-%s-owned-%s" % (family, op),
                 "ok w205-%s-probe-%s" % (family, op)]
    else:
        valid = ["ok w205-%s-%s-valid" % (family, op),
                 "ok w205-%s-%s-verify" % (family, op),
                 "ok w205-%s-%s-target" % (family, op)]
    adverse = ["ok w205-%s-arity-%s-%dx%d" % (family, op, na, nr)
               for na, nr in BAD_SHAPES[kind]]
    adverse.extend("ok w205-%s-null-%s-%s" % (family, op, lane)
                   for lane in ("cb", "a", "r"))
    if kind != "ANN0T":
        adverse.append("ok w205-%s-probe-%s" % (family, op))
    want_args, want_results = WANT_SHAPE[kind]
    if want_args > 0:
        adverse.extend("ok w205-%s-slot-%s-%s" % (family, op, attack)
                       for attack in ("neg0", "min0", "bigN", "maxN"))
    if want_results > 0:
        adverse.append("ok w205-%s-slot-%s-negR" % (family, op))
        if want_args == 0:
            adverse.extend("ok w205-%s-slot-%s-%s" % (family, op, attack)
                           for attack in ("minR", "bigR", "maxR"))
    return valid, adverse


def _all_markers() -> tuple[list[str], list[str]]:
    valid: list[str] = ["ok w205-rows-registered"]
    adverse: list[str] = []
    for family, op, kind in ROWS:
        v, a = _markers_for(family, op, kind)
        valid.extend(v)
        adverse.extend(a)
    valid.extend("ok w205-wordquotrem2-rt-quotRemWord2#-%s" % leg
                 for leg in ("q0", "q1", "q2", "overflow", "divzero"))
    return valid, adverse


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\\*.*?\\*/", "", text, flags=re.DOTALL)
    return "\\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class MiscFamiliesFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (WORDQUOTREM2_FAMILY, PREFETCH_FAMILY,
                     NODUPLICATE_FAMILY, SHOWBYTES_FAMILY,
                     ANNOTATESTACK_FAMILY, ETCTRACE_FAMILY,
                     THREADOBSERVE_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        for path, fam in ((WORDQUOTREM2_FAMILY, "wordquotrem2"),
                          (PREFETCH_FAMILY, "prefetch"),
                          (NODUPLICATE_FAMILY, "noduplicate"),
                          (SHOWBYTES_FAMILY, "showbytes"),
                          (ETCTRACE_FAMILY, "etctrace"),
                          (THREADOBSERVE_FAMILY, "threadobserve")):
            text = path.read_text(encoding="utf-8")
            for needle in (
                    "private static IllegalArgumentException refuseArity(",
                    "private static int slotCount(int[] slots)",
                    "private static IllegalArgumentException refuseBuilder(",
                    "private static IllegalArgumentException refuseSlot(",
                    "private static void checkSlots(String op, int[] a, int[] r)",
                    "private static Primops.Emitter checked(",
                    "Objects.requireNonNull(body,",
                    "MAX_LOCAL",
                    '"%s "' % fam):
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))
        text = ANNOTATESTACK_FAMILY.read_text(encoding="utf-8")
        for needle in (
                "private static IllegalArgumentException refuseArity(",
                "private static int slotCount(int[] slots)",
                "private static IllegalArgumentException refuseBuilder(",
                "private static IllegalArgumentException refuseSlot(",
                "private static void checkSlots(String op, int[] a, int[] r)",
                "private static Primops.Emitter checkedOwned(",
                "Objects.requireNonNull(body,",
                "MAX_LOCAL",
                '"annotatestack "',
                "a.length == 0 && r.length == 0"):
            self.assertIn(needle, text,
                          "AnnotateStackFamily missing %r" % needle)

    def test_registrations_checked(self) -> None:
        quot = WORDQUOTREM2_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("quotRemWord2#", 3, 2,', quot,
                      "wordquotrem2 row unwrapped")
        pre = PREFETCH_FAMILY.read_text(encoding="utf-8")
        self.assertIn("checked(name, wantArgs, 0, ERASE)", pre,
                      "prefetch rows unwrapped")
        nod = NODUPLICATE_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("noDuplicate#", 0, 0,', nod,
                      "noduplicate row unwrapped")
        show = SHOWBYTES_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("integerToStringBytes#", 1, 1,', show,
                      "showbytes row unwrapped")
        self.assertIn('checked("foldByteArrayLinear#", 5, 1,', show,
                      "showbytes fold row unwrapped")
        ann = ANNOTATESTACK_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checkedOwned("annotateStack#", 2, 0,', ann,
                      "annotatestack stub unwrapped")
        self.assertIn('throw new IllegalStateException('
                      '"annotateStack# must be emitted by Codegen")', ann,
                      "annotatestack stub body changed")
        etc = ETCTRACE_FAMILY.read_text(encoding="utf-8")
        for op, want in (("traceEvent#", 1), ("traceBinaryEvent#", 2),
                         ("traceMarker#", 1)):
            self.assertIn('checked("%s", %d, 0,' % (op, want), etc,
                          "etctrace row unwrapped: " + op)
        obs = THREADOBSERVE_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("listThreads#", 0, 1,', obs,
                      "threadobserve row unwrapped")

    def test_annotate_handler_owned(self) -> None:
        text = ANNOTATESTACK_FAMILY.read_text(encoding="utf-8")
        self.assertIn("AnnotateStackFamily::emitAnnotate", text,
                      "handler registration changed")
        self.assertIn("HANDLERS.keySet()", text,
                      "codegenOwned must stay handler-owned")
        self.assertIn("CONTROL_EFFECTS", text,
                      "control effects registration changed")
        for needle in (
                'requireNonNull(op, "annotatestack annotateStack# handler null op")',
                'requireNonNull(k, "annotatestack annotateStack# handler null continuation")',
                'requireNonNull(m, "annotatestack annotateStack# handler null method")',
                'requireNonNull(ctx, "annotatestack annotateStack# handler null context")'):
            self.assertIn(needle, text,
                          "handler fail-closed pin missing: %r" % needle)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (WORDQUOTREM2_FAMILY, PREFETCH_FAMILY,
                     NODUPLICATE_FAMILY, SHOWBYTES_FAMILY,
                     ANNOTATESTACK_FAMILY, ETCTRACE_FAMILY,
                     THREADOBSERVE_FAMILY):
            code = _code_without_comments(path).lower()
            for token in ("w205", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, synthesis, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (WORDQUOTREM2_FAMILY, "WordQuotRem2Family.java", _pre_fix_plain, (
        "NOT OK w205-wordquotrem2-null-quotRemWord2#-cb",
        "NOT OK w205-wordquotrem2-probe-quotRemWord2#",
        "NOT OK w205-wordquotrem2-slot-quotRemWord2#-neg0",
        "NOT OK w205-wordquotrem2-slot-quotRemWord2#-negR"), (
        "ok w205-wordquotrem2-arity-quotRemWord2#-0x0",
        "ok w205-wordquotrem2-null-quotRemWord2#-a")),
    (PREFETCH_FAMILY, "PrefetchFamily.java", _pre_fix_plain, (
        "NOT OK w205-prefetch-null-prefetchByteArray0#-cb",
        "NOT OK w205-prefetch-probe-prefetchByteArray0#",
        "NOT OK w205-prefetch-slot-prefetchByteArray0#-neg0"), (
        "ok w205-prefetch-arity-prefetchByteArray0#-0x0",
        "ok w205-prefetch-null-prefetchByteArray0#-a")),
    (NODUPLICATE_FAMILY, "NoDuplicateFamily.java", _pre_fix_plain, (
        "NOT OK w205-noduplicate-null-noDuplicate#-cb",
        "NOT OK w205-noduplicate-probe-noDuplicate#"), (
        "ok w205-noduplicate-arity-noDuplicate#-1x0",
        "ok w205-noduplicate-null-noDuplicate#-a")),
    (SHOWBYTES_FAMILY, "ShowBytesFamily.java", _pre_fix_plain, (
        "NOT OK w205-showbytes-null-integerToStringBytes#-cb",
        "NOT OK w205-showbytes-probe-integerToStringBytes#",
        "NOT OK w205-showbytes-slot-foldByteArrayLinear#-neg0"), (
        "ok w205-showbytes-arity-integerToStringBytes#-0x0",
        "ok w205-showbytes-null-integerToStringBytes#-a")),
    (ANNOTATESTACK_FAMILY, "AnnotateStackFamily.java", _pre_fix_owned, (
        "NOT OK w205-annotatestack-null-annotateStack#-cb",
        "NOT OK w205-annotatestack-probe-annotateStack#",
        "NOT OK w205-annotatestack-slot-annotateStack#-neg0"), (
        "ok w205-annotatestack-arity-annotateStack#-0x0",
        "ok w205-annotatestack-null-annotateStack#-a",
        "ok w205-annotatestack-owned-annotateStack#")),
    (ETCTRACE_FAMILY, "EtcTraceFamily.java", _pre_fix_plain, (
        "NOT OK w205-etctrace-null-traceEvent#-cb",
        "NOT OK w205-etctrace-probe-traceEvent#",
        "NOT OK w205-etctrace-slot-traceBinaryEvent#-neg0"), (
        "ok w205-etctrace-arity-traceEvent#-2x0",
        "ok w205-etctrace-null-traceEvent#-a")),
    (THREADOBSERVE_FAMILY, "ThreadObserveFamily.java", _pre_fix_plain, (
        "NOT OK w205-threadobserve-null-listThreads#-cb",
        "NOT OK w205-threadobserve-probe-listThreads#",
        "NOT OK w205-threadobserve-slot-listThreads#-negR"), (
        "ok w205-threadobserve-arity-listThreads#-0x0",
        "ok w205-threadobserve-null-listThreads#-a")),
)


class MiscFamiliesRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        for path, _filename, synth, _red, _green in REPLAYS:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                predicate = (_fix_predicate_owned
                             if path == ANNOTATESTACK_FAMILY
                             else _fix_predicate_plain)
                replay = synth(source)
                self.assertFalse(predicate(replay),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(predicate(source),
                                "predicate must pass on the fixed source")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w205-misc-driver PASS", out)
        for path, filename, synth, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(synth(source), filename)
                red = (proc.stdout.decode("utf-8", "replace")
                       + proc.stderr.decode("utf-8", "replace"))
                self.assertNotEqual(
                    proc.returncode, 0,
                    "pre-fix %s overlay must fail:\\n%s" % (filename, red))
                for leg in red_legs:
                    self.assertIn(leg, red,
                                  "pre-fix leg not red: %s\\n%s" % (leg, red))
                for leg in green_legs:
                    self.assertIn(leg, red,
                                  "pre-existing guard regressed: %s\\n%s"
                                  % (leg, red))


class MiscFamiliesPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("w205-misc-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class MiscFamiliesNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, adverse = _all_markers()
        for marker in adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\\n"
                          + out[-3000:])
        self.assertIn("w205-misc-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()

