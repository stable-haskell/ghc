# SPDX-License-Identifier: Apache-2.0
"""Pixel W208 addr/bytearray emitter union-hardening triad.

Hardens the seven ``addr``/``bytearray``/``stablename`` compiler primop
families (``AddrAddFamily``, ``AddrPointerFamily``,
``ByteArrayAtomicFamily``, ``ByteArrayContentsFamily``,
``ByteArrayPointerFamily``, ``MutableByteArrayContentsFamily``,
``StableNameFamily``) onto one fail-closed union pattern adopted from the
``AddrPointerAtomicFamily`` / ``ArrayFamily`` precedents: every plain
emitter now fails closed on a null builder/slot array (with an
op-attributed ``IllegalArgumentException`` instead of a bare
``NullPointerException``), an off-arity slot array, and a negative or
past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``) slot value;
the ``checked`` prologue additionally fails fast with
``Objects.requireNonNull`` naming the op/family on a wiring-time null
emitter body; null slot arrays normalize to ``-1`` (never ``0``) so a
null side can never alias a valid shape; and the ``(null, [], [])``
audit probe refuses closed on every row.

Pre-fix gaps (one per group, all in the owned ``checked`` path):

* ``AddrAddFamily``, ``AddrPointerFamily``, ``ByteArrayContentsFamily``,
  ``MutableByteArrayContentsFamily``, ``ByteArrayPointerFamily`` already
  carried the null/arity/negative/u2 gates (W193/W194/W200): the gap was
  the missing fail-fast ``requireNonNull`` prologue (a null emitter body
  escaped as a raw ``NullPointerException`` at wiring time with no op
  attribution) and the missing named ``-1`` normalization sentinel.
* ``ByteArrayAtomicFamily`` and ``StableNameFamily`` already carried the
  null/arity/negative gates (W184/W189/W193-stable): the gap was the
  missing ``u2`` upper bound, so a past-limit slot (``65536``,
  ``Integer.MAX_VALUE``) was silently emitted, plus the same missing
  ``requireNonNull`` prologue.

Fix (owned paths only): a ``requireNonNull(op)``/``requireNonNull(body)``
prologue plus the ``slotCount`` null-hostile counter in every
``checked`` wrapper; a ``MAX_LOCAL`` upper bound behind the existing
value gates in the two ArrayFamily-style files; valid arities with
in-bounds slots emit byte-identical bodies; every row keeps its exact
RTS entry target so the runtime-refusal audit stays bound.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (owned guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go red
  at runtime (null arrays escape raw, past-limit slots get silently
  emitted) while the fixed tree is green; pre-existing legs (arity
  everywhere, negative slots in group B, the ``(null, [], [])`` probe
  where the arity gate stands first) stay green on the replays.
* positive (+): every registered emitter (24 rows) emits its valid shape,
  the emitted class verifies clean, and the single emitted call targets
  the audited RTS entry with the frozen descriptor.
* negative (-): off-arity shapes, null builder/slots, the
  ``(null, [], [])`` audit probe, negative slots, and past-limit slots
  (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``) all refuse with the
  op-attributed text, deterministically, with no emission.

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux
(``sys.platform.startswith('linux')`` needs no branch here); classpaths
use ``os.pathsep`` so the harness runs under ``nix develop --offline``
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

ADD_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/AddrAddFamily.java"
PTR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/AddrPointerFamily.java"
ATOMIC_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ByteArrayAtomicFamily.java"
BACONT_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ByteArrayContentsFamily.java"
BAPTR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ByteArrayPointerFamily.java"
MBACONT_FAMILY = (
    ROOT / "jvm/compiler/src/ghcjvm/compiler/MutableByteArrayContentsFamily.java"
)
STNAME_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/StableNameFamily.java"

# (family, op, refusal mark, kind, guard group) in probe emission order.
# kind: AREF = (ADDR,INT)->ADDR, AAMINUS = (ADDR,ADDR)->long,
#       AALONG = (ADDR,INT)->long, ATREAD = (carrier,index)->long,
#       ATWRITE = (carrier,index,value)->void,
#       ATCAS = (carrier,index,expect,update)->long,
#       ATFETCH = (carrier,index,operand)->long,
#       BACONT = (Object)->Addr contents,
#       BAREAD = (carrier,index)->Addr, BAWRITE = (carrier,index,addr)->void,
#       STMAKE = (Object)->Object, STINT = (Object)->long.
# group: A = explicit null-gate style (refuseNullSlots + checkSlots u2),
#        B = null-hostile sentinel style (refuseBuilder + slotCount + requireSlots u2).
ROWS: tuple[tuple[str, str, str, str, str], ...] = (
    ("addradd", "plusAddr#", "plusAddr#", "AREF", "A"),
    ("addradd", "minusAddr#", "minusAddr#", "AAMINUS", "A"),
    ("addradd", "remAddr#", "remAddr#", "AALONG", "A"),
    ("addrpointer", "readAddrOffAddr#", "readAddrOffAddr#", "AREF", "A"),
    ("bytearrayatomic", "atomicReadIntArray#", "atomicReadIntArray#", "ATREAD", "B"),
    ("bytearrayatomic", "atomicWriteIntArray#", "atomicWriteIntArray#", "ATWRITE", "B"),
    ("bytearrayatomic", "casIntArray#", "casIntArray#", "ATCAS", "B"),
    ("bytearrayatomic", "casInt32Array#", "casInt32Array#", "ATCAS", "B"),
    ("bytearrayatomic", "casInt64Array#", "casInt64Array#", "ATCAS", "B"),
    ("bytearrayatomic", "fetchAddIntArray#", "fetchAddIntArray#", "ATFETCH", "B"),
    ("bytearrayatomic", "fetchSubIntArray#", "fetchSubIntArray#", "ATFETCH", "B"),
    ("bytearrayatomic", "fetchAndIntArray#", "fetchAndIntArray#", "ATFETCH", "B"),
    ("bytearrayatomic", "fetchOrIntArray#", "fetchOrIntArray#", "ATFETCH", "B"),
    ("bytearrayatomic", "fetchXorIntArray#", "fetchXorIntArray#", "ATFETCH", "B"),
    ("bytecontents", "byteArrayContents#", "byteArrayContents#", "BACONT", "A"),
    ("mutablecontents", "mutableByteArrayContents#",
     "mutableByteArrayContents#", "BACONT", "A"),
    ("bytearraypointer", "indexAddrArray#", "indexAddrArray#", "BAREAD", "A"),
    ("bytearraypointer", "readAddrArray#", "readAddrArray#", "BAREAD", "A"),
    ("bytearraypointer", "indexWord8ArrayAsAddr#", "indexWord8ArrayAsAddr#",
     "BAREAD", "A"),
    ("bytearraypointer", "readWord8ArrayAsAddr#", "readWord8ArrayAsAddr#",
     "BAREAD", "A"),
    ("bytearraypointer", "writeAddrArray#", "writeAddrArray#", "BAWRITE", "A"),
    ("bytearraypointer", "writeWord8ArrayAsAddr#", "writeWord8ArrayAsAddr#",
     "BAWRITE", "A"),
    ("stablename", "makeStableName#", "makeStableName#", "STMAKE", "B"),
    ("stablename", "stableNameToInt#", "stableNameToInt#", "STINT", "B"),
)

WANT_SHAPE = {"AREF": (2, 1), "AAMINUS": (2, 1), "AALONG": (2, 1),
              "ATREAD": (2, 1), "ATWRITE": (3, 0), "ATCAS": (4, 1),
              "ATFETCH": (3, 1), "BACONT": (1, 1), "BAREAD": (2, 1),
              "BAWRITE": (3, 0), "STMAKE": (1, 1), "STINT": (1, 1)}

BAD_SHAPES = {
    "AREF": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "AAMINUS": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "AALONG": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "ATREAD": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "ATWRITE": ((0, 0), (2, 0), (4, 0), (3, 1)),
    "ATCAS": ((0, 0), (3, 1), (4, 0), (4, 2), (5, 1)),
    "ATFETCH": ((0, 0), (2, 1), (3, 0), (3, 2), (4, 1)),
    "BACONT": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "BAREAD": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "BAWRITE": ((0, 0), (2, 0), (4, 0), (3, 1)),
    "STMAKE": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "STINT": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
}

PROBE_MAIN = "ghcjvm.compiler.W208AddrByteArrayProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W208AddrByteArrayProbe {
  private W208AddrByteArrayProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum Kind { AREF, AAMINUS, AALONG, ATREAD, ATWRITE, ATCAS, ATFETCH,
      BACONT, BAREAD, BAWRITE, STMAKE, STINT }

  private record Row(String family, String op, String mark, Kind kind, String group,
      String owner, String method, String desc, boolean isStatic) {}

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  private static final List<Row> ROWS = List.of(
      new Row("addradd", "plusAddr#", "plusAddr#", Kind.AREF, "A",
          "ghcjvm/rts/Addr", "plus", "(J)Lghcjvm/rts/Addr;", false),
      new Row("addradd", "minusAddr#", "minusAddr#", Kind.AAMINUS, "A",
          "ghcjvm/rts/Addr", "minusCarrier",
          "(Ljava/lang/Object;Ljava/lang/Object;)J", true),
      new Row("addradd", "remAddr#", "remAddr#", Kind.AALONG, "A",
          "ghcjvm/rts/Addr", "rem", "(J)J", false),
      new Row("addrpointer", "readAddrOffAddr#", "readAddrOffAddr#", Kind.AREF, "A",
          "ghcjvm/rts/Addr", "readAddrOff", "(J)Lghcjvm/rts/Addr;", false),
      new Row("bytearrayatomic", "atomicReadIntArray#", "atomicReadIntArray#",
          Kind.ATREAD, "B", "ghcjvm/rts/ByteArrayOps", "atomicReadWord",
          "(Ljava/lang/Object;J)J", true),
      new Row("bytearrayatomic", "atomicWriteIntArray#", "atomicWriteIntArray#",
          Kind.ATWRITE, "B", "ghcjvm/rts/ByteArrayOps", "atomicWriteWord",
          "(Ljava/lang/Object;JJ)V", true),
      new Row("bytearrayatomic", "casIntArray#", "casIntArray#", Kind.ATCAS, "B",
          "ghcjvm/rts/ByteArrayOps", "casWord",
          "(Ljava/lang/Object;JJJ)J", true),
      new Row("bytearrayatomic", "casInt32Array#", "casInt32Array#", Kind.ATCAS, "B",
          "ghcjvm/rts/ByteArrayOps", "casInt32",
          "(Ljava/lang/Object;JJJ)J", true),
      new Row("bytearrayatomic", "casInt64Array#", "casInt64Array#", Kind.ATCAS, "B",
          "ghcjvm/rts/ByteArrayOps", "casInt64",
          "(Ljava/lang/Object;JJJ)J", true),
      new Row("bytearrayatomic", "fetchAddIntArray#", "fetchAddIntArray#",
          Kind.ATFETCH, "B", "ghcjvm/rts/ByteArrayOps", "fetchAddWord",
          "(Ljava/lang/Object;JJ)J", true),
      new Row("bytearrayatomic", "fetchSubIntArray#", "fetchSubIntArray#",
          Kind.ATFETCH, "B", "ghcjvm/rts/ByteArrayOps", "fetchSubWord",
          "(Ljava/lang/Object;JJ)J", true),
      new Row("bytearrayatomic", "fetchAndIntArray#", "fetchAndIntArray#",
          Kind.ATFETCH, "B", "ghcjvm/rts/ByteArrayOps", "fetchAndWord",
          "(Ljava/lang/Object;JJ)J", true),
      new Row("bytearrayatomic", "fetchOrIntArray#", "fetchOrIntArray#",
          Kind.ATFETCH, "B", "ghcjvm/rts/ByteArrayOps", "fetchOrWord",
          "(Ljava/lang/Object;JJ)J", true),
      new Row("bytearrayatomic", "fetchXorIntArray#", "fetchXorIntArray#",
          Kind.ATFETCH, "B", "ghcjvm/rts/ByteArrayOps", "fetchXorWord",
          "(Ljava/lang/Object;JJ)J", true),
      new Row("bytecontents", "byteArrayContents#", "byteArrayContents#",
          Kind.BACONT, "A", "ghcjvm/rts/ByteArrayOps", "byteArrayContents",
          "(Ljava/lang/Object;)Lghcjvm/rts/Addr;", true),
      new Row("mutablecontents", "mutableByteArrayContents#",
          "mutableByteArrayContents#", Kind.BACONT, "A",
          "ghcjvm/rts/ByteArrayOps", "mutableByteArrayContents",
          "(Ljava/lang/Object;)Lghcjvm/rts/Addr;", true),
      new Row("bytearraypointer", "indexAddrArray#", "indexAddrArray#",
          Kind.BAREAD, "A", "ghcjvm/rts/ByteArrayPointerOps", "indexAddrArray",
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", true),
      new Row("bytearraypointer", "readAddrArray#", "readAddrArray#",
          Kind.BAREAD, "A", "ghcjvm/rts/ByteArrayPointerOps", "readAddrArray",
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", true),
      new Row("bytearraypointer", "indexWord8ArrayAsAddr#", "indexWord8ArrayAsAddr#",
          Kind.BAREAD, "A", "ghcjvm/rts/ByteArrayPointerOps",
          "indexWord8ArrayAsAddr",
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", true),
      new Row("bytearraypointer", "readWord8ArrayAsAddr#", "readWord8ArrayAsAddr#",
          Kind.BAREAD, "A", "ghcjvm/rts/ByteArrayPointerOps",
          "readWord8ArrayAsAddr",
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", true),
      new Row("bytearraypointer", "writeAddrArray#", "writeAddrArray#",
          Kind.BAWRITE, "A", "ghcjvm/rts/ByteArrayPointerOps", "writeAddrArray",
          "(Ljava/lang/Object;JLghcjvm/rts/Addr;)V", true),
      new Row("bytearraypointer", "writeWord8ArrayAsAddr#",
          "writeWord8ArrayAsAddr#", Kind.BAWRITE, "A",
          "ghcjvm/rts/ByteArrayPointerOps", "writeWord8ArrayAsAddr",
          "(Ljava/lang/Object;JLghcjvm/rts/Addr;)V", true),
      new Row("stablename", "makeStableName#", "makeStableName#",
          Kind.STMAKE, "B", "ghcjvm/rts/StableTable", "makeStableName",
          "(Ljava/lang/Object;)Ljava/lang/Object;", true),
      new Row("stablename", "stableNameToInt#", "stableNameToInt#",
          Kind.STINT, "B", "ghcjvm/rts/StableTable", "stableNameToInt",
          "(Ljava/lang/Object;)J", true));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "addradd" -> new AddrAddFamily().emitters().get(row.op());
      case "addrpointer" -> new AddrPointerFamily().emitters().get(row.op());
      case "bytearrayatomic" -> new ByteArrayAtomicFamily().emitters().get(row.op());
      case "bytecontents" -> new ByteArrayContentsFamily().emitters().get(row.op());
      case "mutablecontents" ->
          new MutableByteArrayContentsFamily().emitters().get(row.op());
      case "bytearraypointer" ->
          new ByteArrayPointerFamily().emitters().get(row.op());
      default -> new StableNameFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] argsFor(Kind kind) {
    return switch (kind) {
      case AREF, AAMINUS, AALONG, ATREAD, BAREAD -> new int[] {0, 1};
      case ATWRITE, ATFETCH, BAWRITE -> new int[] {0, 1, 3};
      case ATCAS -> new int[] {0, 1, 3, 5};
      case BACONT, STMAKE, STINT -> new int[] {0};
    };
  }

  private static int[] resultsFor(Kind kind) {
    return switch (kind) {
      case AREF, AALONG, ATREAD, BACONT, BAREAD -> new int[] {3};
      case AAMINUS -> new int[] {2};
      case ATCAS -> new int[] {7};
      case ATFETCH -> new int[] {5};
      case STMAKE, STINT -> new int[] {1};
      case ATWRITE, BAWRITE -> new int[0];
    };
  }

  private static MethodTypeDesc methodFor(Kind kind) {
    return switch (kind) {
      case AREF -> MethodTypeDesc.of(CD_ADDR,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case AAMINUS -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object);
      case AALONG, ATREAD -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case ATWRITE -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long);
      case ATCAS -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long,
          ConstantDescs.CD_long);
      case ATFETCH -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long);
      case BACONT -> MethodTypeDesc.of(CD_ADDR, ConstantDescs.CD_Object);
      case BAREAD -> MethodTypeDesc.of(CD_ADDR,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case BAWRITE -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long, CD_ADDR);
      case STMAKE -> MethodTypeDesc.of(
          ConstantDescs.CD_Object, ConstantDescs.CD_Object);
      case STINT -> MethodTypeDesc.of(
          ConstantDescs.CD_long, ConstantDescs.CD_Object);
    };
  }

  private static String tryBuild(Primops.Emitter e, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w208.Stub");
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
      Primops.Emitter e, int[] a, int[] r) {
    try {
      e.emit(null, a, r);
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

  private static int[][] badShapes(Kind kind) {
    return switch (kind) {
      case AREF, AAMINUS, AALONG, ATREAD, BAREAD ->
          new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
      case ATWRITE, BAWRITE -> new int[][] {{0, 0}, {2, 0}, {4, 0}, {3, 1}};
      case ATCAS -> new int[][] {{0, 0}, {3, 1}, {4, 0}, {4, 2}, {5, 1}};
      case ATFETCH -> new int[][] {{0, 0}, {2, 1}, {3, 0}, {3, 2}, {4, 1}};
      case BACONT, STMAKE, STINT ->
          new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 1}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static String slotMark(Row row) {
    return row.group().equals("A") ? "slot index out of bounds" : "bad physical slot";
  }

  private static byte[] validBytes(Row row) {
    ClassDesc cd = ClassDesc.of("w208.Valid");
    MethodTypeDesc mt = methodFor(row.kind());
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "bridge" + row.op().replace("#", ""), mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, argsFor(row.kind()), resultsFor(row.kind()));
          switch (row.kind()) {
            case AREF, BAREAD, BACONT, STMAKE -> {
              cb.aload(resultsFor(row.kind())[0]);
              cb.areturn();
            }
            case AAMINUS, AALONG, ATREAD, ATCAS, ATFETCH, STINT -> {
              cb.lload(resultsFor(row.kind())[0]);
              cb.lreturn();
            }
            case ATWRITE, BAWRITE -> cb.return_();
          }
        }));
  }

  private static void validLegs(Row row) {
    String stem = "w208-" + row.family() + "-" + row.op();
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
    List<InvokeInstruction> calls;
    try {
      calls = ClassFile.of().parse(bytes).methods().stream()
          .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
          .filter(InvokeInstruction.class::isInstance)
          .map(InvokeInstruction.class::cast)
          .filter(i -> i.method().owner().asInternalName().equals(row.owner()))
          .filter(i -> i.method().name().stringValue().equals(row.method()))
          .toList();
    } catch (Throwable t) {
      check(stem + "-target", false, "parse threw " + t);
      return;
    }
    Opcode want = row.isStatic() ? Opcode.INVOKESTATIC : Opcode.INVOKEVIRTUAL;
    check(stem + "-target", calls.size() == 1 && calls.get(0).opcode() == want
        && calls.get(0).method().type().stringValue().equals(row.desc()),
        "calls=" + calls.size());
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
      expectRefusal("w208-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, a, r),
          row.mark(), "arity");
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w208-" + row.family() + "-null-" + row.op() + "-";
    if (row.group().equals("A")) {
      expectRefusal(stem + "cb",
          tryDirect(e, argsFor(row.kind()), resultsFor(row.kind())),
          row.mark(), "arity");
      expectRefusal(stem + "a",
          tryDirect(e, null, resultsFor(row.kind())), row.mark(), "arity");
      expectRefusal(stem + "r",
          tryDirect(e, argsFor(row.kind()), null), row.mark(), "arity");
    } else {
      expectRefusal(stem + "cb",
          tryDirect(e, argsFor(row.kind()), resultsFor(row.kind())),
          row.mark(), "null CodeBuilder");
      String ra = tryBuild(e, null, resultsFor(row.kind()));
      check(stem + "a", ra.startsWith("java.lang.IllegalArgumentException:")
          && ra.contains(row.mark()) && ra.contains("arity") && ra.contains("(-1,"),
          ra);
      String rr = tryBuild(e, argsFor(row.kind()), null);
      check(stem + "r", rr.startsWith("java.lang.IllegalArgumentException:")
          && rr.contains(row.mark()) && rr.contains("arity") && rr.contains(",-1)"),
          rr);
    }
  }

  private static void probeLeg(Row row) {
    // Audit-probe parity: the (null, [], []) probe refuses closed with the
    // attributed diagnostic on every row, never a raw NullPointerException
    // and never a silent admit. Group A refuses through the null gate
    // ("arity"); group B through the null-builder gate ("CodeBuilder").
    String want = row.group().equals("A") ? "arity" : "null CodeBuilder";
    expectRefusal("w208-" + row.family() + "-probe-" + row.op(),
        tryDirect(emitter(row), new int[0], new int[0]),
        row.mark(), want);
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w208-" + row.family() + "-slot-" + row.op() + "-";
    String mark = slotMark(row);
    int[] a = argsFor(row.kind());
    int[] r = resultsFor(row.kind());
    expectRefusal(stem + "neg0", tryBuild(e, withSlot(a, 0, -1), r),
        row.mark(), mark);
    expectRefusal(stem + "min0",
        tryBuild(e, withSlot(a, 0, Integer.MIN_VALUE), r),
        row.mark(), mark);
    expectRefusal(stem + "bigN",
        tryBuild(e, withSlot(a, a.length - 1, 65536), r),
        row.mark(), mark);
    expectRefusal(stem + "maxN",
        tryBuild(e, withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
        row.mark(), mark);
    if (r.length > 0) {
      expectRefusal(stem + "negR", tryBuild(e, a, withSlot(r, 0, -1)),
          row.mark(), mark);
    }
  }

  public static void main(String[] args) {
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
    check("w208-rows-registered", seen.size() == 24, "seen=" + seen.size());
    if (failures != 0) {
      System.out.println("w208-addr-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w208-addr-driver PASS");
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
    tmp = Path(tempfile.mkdtemp(prefix="w208-addr-"))
    (tmp / "W208AddrByteArrayProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W208AddrByteArrayProbe.java")],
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
    tmp = Path(tempfile.mkdtemp(prefix="w208-addr-red-"))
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
# compile; only the fail-closed behavior is removed. Group A replays drop
# the null gate and the slot gate (the arity gate pre-existed and stays
# green); group B replays drop only the u2 upper bound (null, arity, and
# negative-slot gates pre-existed and stay green).
FIXED_NULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
"""

FIXED_SLOT_CALL = "      checkSlots(op, a, r);\n"

FIXED_U2_BOUND = "|| s > MAX_LOCAL"


def _fix_predicate_guard(source: str) -> bool:
    """True when the group-A null-guard and slot-gate calls are present."""
    return ("throw refuseNullSlots(op, wantArgs, wantResults);" in source
            and FIXED_SLOT_CALL in source
            and "private static IllegalArgumentException refuseSlot("
            in source)


def _fix_predicate_u2(source: str) -> bool:
    """True when the group-B u2 upper bound is present."""
    return FIXED_U2_BOUND in source


def _pre_fix_guard(source: str, name: str) -> str:
    """Group A: drop the null gate and slot gate (arity pre-existed)."""
    replay = source
    for span in (FIXED_NULL_GUARD, FIXED_SLOT_CALL):
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % name)
        replay = replay.replace(span, "", 1)
    if _fix_predicate_guard(replay):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _pre_fix_u2(source: str, name: str) -> str:
    """Group B: drop the u2 upper bound (negative gate pre-existed)."""
    replay = source
    if FIXED_U2_BOUND not in replay:
        raise AssertionError(
            "%s span changed; update the synthesis replay" % name)
    replay = replay.replace(FIXED_U2_BOUND, "")
    if _fix_predicate_u2(replay):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _markers_for(family: str, op: str, kind: str, group: str
                 ) -> tuple[list[str], list[str]]:
    """(valid markers, adverse markers incl. the audit-probe leg)."""
    valid = ["ok w208-%s-%s-valid" % (family, op),
             "ok w208-%s-%s-verify" % (family, op),
             "ok w208-%s-%s-target" % (family, op)]
    adverse = ["ok w208-%s-arity-%s-%dx%d" % (family, op, na, nr)
               for na, nr in BAD_SHAPES[kind]]
    adverse.extend("ok w208-%s-null-%s-%s" % (family, op, lane)
                   for lane in ("cb", "a", "r"))
    adverse.append("ok w208-%s-probe-%s" % (family, op))
    adverse.extend("ok w208-%s-slot-%s-%s" % (family, op, attack)
                   for attack in ("neg0", "min0", "bigN", "maxN"))
    if WANT_SHAPE[kind][1] > 0:
        adverse.append("ok w208-%s-slot-%s-negR" % (family, op))
    return valid, adverse


def _all_markers() -> tuple[list[str], list[str]]:
    valid: list[str] = ["ok w208-rows-registered"]
    adverse: list[str] = []
    for family, op, _mark, kind, group in ROWS:
        v, a = _markers_for(family, op, kind, group)
        valid.extend(v)
        adverse.extend(a)
    return valid, adverse


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


# Exact RTS entry targets pinned per family: the value/ownership refusals
# named in each Note stay inside these entries, so the audit stays bound
# to the emitted call.
RTS_ENTRIES: dict[str, tuple[str, ...]] = {
    "addradd": ("plus", "minusCarrier", "rem"),
    "addrpointer": ("readAddrOff",),
    "bytearrayatomic": ("atomicReadWord", "atomicWriteWord", "casWord",
                        "casInt32", "casInt64", "fetchAddWord",
                        "fetchSubWord", "fetchAndWord", "fetchOrWord",
                        "fetchXorWord"),
    "bytecontents": ("byteArrayContents",),
    "mutablecontents": ("mutableByteArrayContents",),
    "bytearraypointer": ("indexAddrArray", "readAddrArray",
                         "indexWord8ArrayAsAddr", "readWord8ArrayAsAddr",
                         "writeAddrArray", "writeWord8ArrayAsAddr"),
    "stablename": ("makeStableName", "stableNameToInt"),
}

FAMILY_FILES: tuple[tuple[Path, str, str], ...] = (
    (ADD_FAMILY, "addradd", "A"),
    (PTR_FAMILY, "addrpointer", "A"),
    (ATOMIC_FAMILY, "bytearrayatomic", "B"),
    (BACONT_FAMILY, "bytecontents", "A"),
    (MBACONT_FAMILY, "mutablecontents", "A"),
    (BAPTR_FAMILY, "bytearraypointer", "A"),
    (STNAME_FAMILY, "stablename", "B"),
)


class AddrByteArrayFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path, _fam, _group in FAMILY_FILES:
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        for path, fam, group in FAMILY_FILES:
            text = path.read_text(encoding="utf-8")
            for needle in (
                    "Objects.requireNonNull",
                    "private static Primops.Emitter checked(",
                    "private static IllegalArgumentException refuseArity(",
                    "private static IllegalArgumentException refuseSlot(",
                    "private static int slotCount(int[] slots)",
                    "slots == null ? -1 : slots.length",
                    "MAX_LOCAL",
                    '"%s "' % fam):
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))
            self.assertIn('"%s emitter op must not be null"' % fam,
                              text,
                              "%s missing op requireNonNull" % path.name)
            if group == "A":
                for needle in (
                        "private static IllegalArgumentException refuseNullSlots(",
                        "private static void checkSlots(String op, int[] a, int[] r)",
                        "saw null carrier or slots"):
                    self.assertIn(needle, text,
                                  "%s missing %r" % (path.name, needle))
            else:
                for needle in (
                        "private static IllegalArgumentException refuseBuilder(",
                        "private static void requireSlots(String op, int[] args,"
                        " int[] results)",
                        "emitter null CodeBuilder",
                        "emitter bad physical slot: saw ",
                        "|| s > MAX_LOCAL",
                        ", want [0, 65535]"):
                    self.assertIn(needle, text,
                                  "%s missing %r" % (path.name, needle))

    def test_registrations_checked(self) -> None:
        add = ADD_FAMILY.read_text(encoding="utf-8")
        for op in ("plusAddr#", "minusAddr#", "remAddr#"):
            self.assertIn('checked("%s", 2, 1,' % op, add,
                          "addradd row unwrapped: " + op)
        ptr = PTR_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("readAddrOffAddr#", 2, 1,', ptr,
                      "addrpointer row unwrapped")
        atomic = ATOMIC_FAMILY.read_text(encoding="utf-8")
        for needle in ('checked("atomicReadIntArray#", 2, 1,',
                       'checked("atomicWriteIntArray#", 3, 0,',
                       "checked(name, 4, 1,",
                       "checked(name, 3, 1,"):
            self.assertIn(needle, atomic, "unguarded row: " + needle)
        bacont = BACONT_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("byteArrayContents#", 1, 1,', bacont,
                      "bytecontents row unwrapped")
        mbacont = MBACONT_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("mutableByteArrayContents#", 1, 1,', mbacont,
                      "mutablecontents row unwrapped")
        baptr = BAPTR_FAMILY.read_text(encoding="utf-8")
        self.assertIn("checked(name, 2, 1,", baptr,
                      "bytearraypointer read shape changed")
        self.assertIn("checked(name, 3, 0,", baptr,
                      "bytearraypointer write shape changed")
        stname = STNAME_FAMILY.read_text(encoding="utf-8")
        for needle in ('checked("makeStableName#", 1, 1,',
                       'checked("stableNameToInt#", 1, 1,'):
            self.assertIn(needle, stname, "unguarded row: " + needle)

    def test_rts_targets_pinned(self) -> None:
        """Each emitter pins its audited RTS entry (value/ownership)."""
        for path, fam, _group in FAMILY_FILES:
            text = path.read_text(encoding="utf-8")
            for entry in RTS_ENTRIES[fam]:
                self.assertIn('"%s"' % entry, text,
                              "%s entry unpinned: %s" % (path.name, entry))

    def test_cold_builder_concat_shape(self) -> None:
        """Cold builders assemble with .concat, never + (zero invokedynamic)."""
        for path, _fam, _group in FAMILY_FILES:
            text = path.read_text(encoding="utf-8")
            for name in ("refuseArity", "refuseNullSlots", "refuseBuilder",
                         "refuseSlot"):
                match = re.search(
                    r"private static IllegalArgumentException " + name
                    + r"\(.*?\{.*?\n  \}", text, re.DOTALL)
                if match is None:
                    if name in ("refuseNullSlots", "refuseBuilder"):
                        continue
                    raise AssertionError(
                        "%s builder %s missing in %s"
                        % (path.name, name, path.name))
                self.assertNotIn(" + ", match.group(0).split("return ", 1)[1],
                                 "string-plus in %s %s: %s"
                                 % (path.name, name, path.name))

    def test_no_benchmark_special_casing(self) -> None:
        for path, _fam, _group in FAMILY_FILES:
            code = _code_without_comments(path).lower()
            for token in ("w208", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, group, synthesis, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (ADD_FAMILY, "AddrAddFamily.java", "A", _pre_fix_guard, (
        "NOT OK w208-addradd-null-plusAddr#-a",
        "NOT OK w208-addradd-slot-plusAddr#-neg0"), (
        "ok w208-addradd-arity-plusAddr#-1x1",
        "ok w208-addradd-probe-plusAddr#")),
    (PTR_FAMILY, "AddrPointerFamily.java", "A", _pre_fix_guard, (
        "NOT OK w208-addrpointer-null-readAddrOffAddr#-a",
        "NOT OK w208-addrpointer-slot-readAddrOffAddr#-neg0"), (
        "ok w208-addrpointer-arity-readAddrOffAddr#-2x2",
        "ok w208-addrpointer-probe-readAddrOffAddr#")),
    (ATOMIC_FAMILY, "ByteArrayAtomicFamily.java", "B", _pre_fix_u2, (
        "NOT OK w208-bytearrayatomic-slot-casIntArray#-bigN",
        "NOT OK w208-bytearrayatomic-slot-casIntArray#-maxN"), (
        "ok w208-bytearrayatomic-slot-casIntArray#-neg0",
        "ok w208-bytearrayatomic-arity-casIntArray#-3x1",
        "ok w208-bytearrayatomic-null-casIntArray#-cb")),
    (BACONT_FAMILY, "ByteArrayContentsFamily.java", "A", _pre_fix_guard, (
        "NOT OK w208-bytecontents-null-byteArrayContents#-a",
        "NOT OK w208-bytecontents-slot-byteArrayContents#-neg0"), (
        "ok w208-bytecontents-arity-byteArrayContents#-0x0",
        "ok w208-bytecontents-probe-byteArrayContents#")),
    (MBACONT_FAMILY, "MutableByteArrayContentsFamily.java", "A",
     _pre_fix_guard, (
         "NOT OK w208-mutablecontents-null-mutableByteArrayContents#-a",
         "NOT OK w208-mutablecontents-slot-mutableByteArrayContents#-neg0"), (
         "ok w208-mutablecontents-arity-mutableByteArrayContents#-1x0",
         "ok w208-mutablecontents-probe-mutableByteArrayContents#")),
    (BAPTR_FAMILY, "ByteArrayPointerFamily.java", "A", _pre_fix_guard, (
        "NOT OK w208-bytearraypointer-null-indexAddrArray#-a",
        "NOT OK w208-bytearraypointer-slot-indexAddrArray#-bigN"), (
        "ok w208-bytearraypointer-arity-indexAddrArray#-2x2",
        "ok w208-bytearraypointer-probe-indexAddrArray#")),
    (STNAME_FAMILY, "StableNameFamily.java", "B", _pre_fix_u2, (
        "NOT OK w208-stablename-slot-makeStableName#-bigN",
        "NOT OK w208-stablename-slot-makeStableName#-maxN"), (
        "ok w208-stablename-slot-makeStableName#-neg0",
        "ok w208-stablename-arity-makeStableName#-0x1")),
)


class AddrByteArrayRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        for path, _filename, group, synth, _red, _green in REPLAYS:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = synth(source, path.name)
                if group == "A":
                    self.assertFalse(_fix_predicate_guard(replay),
                                     "predicate must fail on the pre-fix replay")
                    self.assertTrue(_fix_predicate_guard(source),
                                    "predicate must pass on the fixed source")
                else:
                    self.assertFalse(_fix_predicate_u2(replay),
                                     "predicate must fail on the pre-fix replay")
                    self.assertTrue(_fix_predicate_u2(source),
                                    "predicate must pass on the fixed source")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w208-addr-driver PASS", out)
        for path, filename, _group, synth, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(synth(source, path.name), filename)
                red = (proc.stdout.decode("utf-8", "replace")
                       + proc.stderr.decode("utf-8", "replace"))
                self.assertNotEqual(
                    proc.returncode, 0,
                    "pre-fix %s overlay must fail:\n%s" % (filename, red))
                for leg in red_legs:
                    self.assertIn(leg, red,
                                  "pre-fix leg not red: %s\n%s" % (leg, red))
                for leg in green_legs:
                    self.assertIn(leg, red,
                                  "pre-existing guard regressed: %s\n%s"
                                  % (leg, red))


class AddrByteArrayPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w208-addr-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class AddrByteArrayNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, adverse = _all_markers()
        for marker in adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w208-addr-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()

