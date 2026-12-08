# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 pixel triad for the Wave 209 spark/word emitter hardening.

Adopts the exact fail-closed null/arity/slot guard pattern from
``AddrPointerAtomicFamily`` / ``ArrayFamily`` across seven emitter
families (``SparkFamily``, ``StablePtrFamily``, ``StablePtrCellFamily``,
``WordArithmeticFamily``, ``WordFamily``, ``VecFmaMinMaxFamily``,
``VecStructFamily``): construction-time ``Objects.requireNonNull``
checks naming the op/family, null-slot-array normalization (a null side
saws ``-1``, never ``0``), negative/u2 (``> 0xFFFF``, JVMS
``max_locals`` is ``u2``) slot guards, and audit-probe ``(null, [],
[])`` fail-closed parity on every row.

Pre-fix defects (owned ``checked`` paths):

* ``VecFmaMinMaxFamily`` / ``VecStructFamily`` guarded arity only: null
  builders/slots escaped as the raw ``NullPointerException`` and
  negative or past-limit slot values were silently emitted.
* ``WordArithmeticFamily`` / ``WordFamily`` guarded arity and null
  only: negative or past-limit slots were silently emitted.
* ``SparkFamily`` / ``StablePtrFamily`` / ``StablePtrCellFamily``
  guarded null/arity/negative slots but admitted past-limit slot
  values and skipped the construction-time op/body null checks.

Fix (owned paths only): the ``checked(op, ...)`` wrapper plus the
``checkSlots``/``requireSlots`` value gate (precedence: null, arity,
slot values, emit) with the cold ``refuseNullSlots``/``refuseBuilder``,
``refuseArity``, and ``refuseSlot`` builders on every row, mirroring
``AddrPointerAtomicFamily``. Pinned third-party refusal text is kept
byte-identical (``PerfCodegenSimdVecB3Check`` arity markers, the w193
``null CodeBuilder``/``bad physical slot``/``(-1,`` markers, the w191
``null slot``/arity markers). Valid arities with in-bounds slots emit
byte-identical bodies.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (added guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go
  red on the newly guarded legs (null carriers/slots escape raw,
  negative/past-limit slots get silently emitted) while the fixed tree
  is green. Kept guards (arity on every family, null on all but the
  vector pair) stay green on the replays.
* positive (+): every registered emitter row (29 audited rows) emits
  its valid shape, the emitted class verifies clean, and the single
  emitted call (or zero calls for the pure rows) targets the audited
  RTS entry with the frozen descriptor; the audit sweep probes every
  registered emitter in all seven families (310 rows) with
  ``(null, [], [])`` and refuses fail-closed with the op-attributed
  text.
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

SPARK_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/SparkFamily.java"
STABLEPTR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/StablePtrFamily.java"
STABLEPTRCELL_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/StablePtrCellFamily.java"
WORDARITH_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/WordArithmeticFamily.java"
WORD_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/WordFamily.java"
VECFMA_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/VecFmaMinMaxFamily.java"
VECSTRUCT_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/VecStructFamily.java"

# (family, op, kind, RTS owner, RTS method, frozen descriptor, static?, calls, pure).
ROWS: tuple[tuple[str, str, str, str, str, str, bool, int, bool], ...] = (
    ("spark", "par#", "SPARK_PAR", "ghcjvm/rts/SparkPrimopOps", "par",
     "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)J", True, 1, False),
    ("spark", "spark#", "SPARK_SPK", "ghcjvm/rts/SparkPrimopOps", "spark",
     "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)Ljava/lang/Object;",
     True, 1, False),
    ("spark", "getSpark#", "SPARK_GET", "ghcjvm/rts/SparkPrimopOps", "getSpark",
     "(Lghcjvm/rts/SparkPool;I)Lghcjvm/rts/SparkPool$Spark;", True, 1, False),
    ("spark", "numSparks#", "SPARK_NUM", "ghcjvm/rts/SparkPrimopOps", "numSparks",
     "(Lghcjvm/rts/SparkPool;I)J", True, 1, False),
    ("stableptr", "makeStablePtr#", "SP11", "ghcjvm/rts/StablePtrOps", "make",
     "(Ljava/lang/Object;)Ljava/lang/Object;", True, 1, False),
    ("stableptr", "deRefStablePtr#", "SP11", "ghcjvm/rts/StablePtrOps", "deRef",
     "(Ljava/lang/Object;)Ljava/lang/Object;", True, 1, False),
    ("stableptr", "eqStablePtr#", "SP21", "ghcjvm/rts/StablePtrOps", "equal",
     "(Ljava/lang/Object;Ljava/lang/Object;)J", True, 1, False),
    ("stableptrcell", "indexStablePtrArray#", "CR", "ghcjvm/rts/StablePtrCells",
     "indexStablePtrArray", "(Ljava/lang/Object;J)Ljava/lang/Object;",
     True, 1, False),
    ("stableptrcell", "readStablePtrArray#", "CR", "ghcjvm/rts/StablePtrCells",
     "readStablePtrArray", "(Ljava/lang/Object;J)Ljava/lang/Object;",
     True, 1, False),
    ("stableptrcell", "writeStablePtrArray#", "CW", "ghcjvm/rts/StablePtrCells",
     "writeStablePtrArray", "(Ljava/lang/Object;JLjava/lang/Object;)V",
     True, 1, False),
    ("stableptrcell", "indexStablePtrOffAddr#", "CR", "ghcjvm/rts/StablePtrCells",
     "indexStablePtrOffAddr", "(Lghcjvm/rts/Addr;J)Ljava/lang/Object;",
     True, 1, False),
    ("stableptrcell", "writeStablePtrOffAddr#", "CW", "ghcjvm/rts/StablePtrCells",
     "writeStablePtrOffAddr", "(Lghcjvm/rts/Addr;JLjava/lang/Object;)V",
     True, 1, False),
    ("wordarithmetic", "addWordC#", "C22", "java/lang/Long", "compareUnsigned",
     "(JJ)I", True, 1, False),
    ("wordarithmetic", "subWordC#", "C22", "java/lang/Long", "compareUnsigned",
     "(JJ)I", True, 1, False),
    ("wordarithmetic", "plusWord2#", "C22", "java/lang/Long", "compareUnsigned",
     "(JJ)I", True, 1, False),
    ("wordarithmetic", "timesWord2#", "C22", "java/lang/Math", "unsignedMultiplyHigh",
     "(JJ)J", True, 1, False),
    ("word", "plusWord#", "WPURE", "", "", "", True, 0, True),
    ("word", "quotWord#", "W21", "java/lang/Long", "divideUnsigned",
     "(JJ)J", True, 1, False),
    ("word", "popCnt#", "W11", "java/lang/Long", "bitCount",
     "(J)I", True, 1, False),
    ("word", "clz#", "W11", "java/lang/Long", "numberOfLeadingZeros",
     "(J)I", True, 1, False),
    ("word", "quotRemWord#", "W22", "java/lang/Long", "divideUnsigned",
     "(JJ)J", True, 1, False),
    ("word", "word2Int#", "W11", "", "", "", True, 0, True),
    ("vecfmaminmax", "fmaddFloatX4#", "FMA", "ghcjvm/rts/VecFmaOps", "fma",
     "(Lghcjvm/rts/VecCarrier$Kind;Lghcjvm/rts/VecFmaOps$FmaOp;"
     "Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)"
     "Lghcjvm/rts/VecCarrier;", True, 1, False),
    ("vecfmaminmax", "minInt8X16#", "MM", "ghcjvm/rts/VecMinMaxOps", "minMax",
     "(Lghcjvm/rts/VecCarrier$Kind;ZLjava/lang/Object;Ljava/lang/Object;)"
     "Lghcjvm/rts/VecCarrier;", True, 1, False),
    ("vecstruct", "broadcastFloatX4#", "VB", "ghcjvm/rts/VecStructOps", "broadcast",
     "(Lghcjvm/rts/VecCarrier$Kind;J)Lghcjvm/rts/VecCarrier;", True, 1, False),
    ("vecstruct", "packFloatX4#", "VP", "ghcjvm/rts/VecStructOps", "pack",
     "(Lghcjvm/rts/VecCarrier$Kind;[J)Lghcjvm/rts/VecCarrier;", True, 1, False),
    ("vecstruct", "unpackFloatX4#", "VU", "ghcjvm/rts/VecStructOps", "lane",
     "(Lghcjvm/rts/VecCarrier$Kind;Lghcjvm/rts/VecCarrier;I)J",
     True, 4, False),
    ("vecstruct", "insertFloatX4#", "VI", "ghcjvm/rts/VecStructOps", "insert",
     "(Lghcjvm/rts/VecCarrier$Kind;Lghcjvm/rts/VecCarrier;JI)"
     "Lghcjvm/rts/VecCarrier;", True, 1, False),
    ("vecstruct", "shuffleFloatX4#", "VS", "ghcjvm/rts/VecStructOps", "shuffle",
     "(Lghcjvm/rts/VecCarrier$Kind;Lghcjvm/rts/VecCarrier;"
     "Lghcjvm/rts/VecCarrier;[I)Lghcjvm/rts/VecCarrier;", True, 1, False),
)

WANT_SHAPE = {"SPARK_PAR": (1, 1), "SPARK_SPK": (1, 1), "SPARK_GET": (0, 2),
              "SPARK_NUM": (0, 1), "SP11": (1, 1), "SP21": (2, 1),
              "CR": (2, 1), "CW": (3, 0), "C22": (2, 2),
              "W21": (2, 1), "W11": (1, 1), "W22": (2, 2), "WPURE": (2, 1),
              "FMA": (3, 1), "MM": (2, 1), "VB": (1, 1), "VP": (4, 1),
              "VU": (1, 4), "VI": (3, 1), "VS": (6, 1)}

BAD_SHAPES = {
    "SPARK_PAR": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "SPARK_SPK": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "SPARK_GET": ((0, 0), (0, 1), (0, 3), (1, 2)),
    "SPARK_NUM": ((0, 0), (0, 2), (1, 1)),
    "SP11": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "SP21": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "CR": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "CW": ((0, 0), (2, 0), (4, 0), (3, 1)),
    "C22": ((0, 0), (1, 1), (2, 1), (2, 3), (3, 2)),
    "W21": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "W11": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "W22": ((0, 0), (1, 1), (2, 1), (2, 3), (3, 2)),
    "WPURE": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "FMA": ((0, 0), (2, 1), (3, 0), (3, 2), (4, 1)),
    "MM": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "VB": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "VP": ((0, 0), (3, 1), (4, 0), (4, 2), (5, 1)),
    "VU": ((0, 0), (1, 1), (1, 3), (2, 4)),
    "VI": ((0, 0), (2, 1), (3, 0), (3, 2), (4, 1)),
    "VS": ((0, 0), (5, 1), (6, 0), (6, 2), (7, 1)),
}

# Registered-emitter census per family (the audit sweep pins the scope).
SWEEP_COUNTS = {"spark": 4, "stableptr": 3, "stableptrcell": 12,
                "wordarithmetic": 4, "word": 53,
                "vecfmaminmax": 84, "vecstruct": 150}

PROBE_MAIN = "ghcjvm.compiler.W209SparkWordProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;

public final class W209SparkWordProbe {
  private W209SparkWordProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum Kind {
    SPARK_PAR, SPARK_SPK, SPARK_GET, SPARK_NUM,
    SP11, SP21, CR, CW, C22, W21, W11, W22, WPURE,
    FMA, MM, VB, VP, VU, VI, VS
  }

  private record Row(String family, String op, Kind kind,
      String owner, String method, String desc, boolean isStatic,
      int calls, boolean pure) {}

  private static final List<Row> ROWS = List.of(
      new Row("spark", "par#", Kind.SPARK_PAR,
          "ghcjvm/rts/SparkPrimopOps", "par",
          "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)J", true, 1, false),
      new Row("spark", "spark#", Kind.SPARK_SPK,
          "ghcjvm/rts/SparkPrimopOps", "spark",
          "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)Ljava/lang/Object;",
          true, 1, false),
      new Row("spark", "getSpark#", Kind.SPARK_GET,
          "ghcjvm/rts/SparkPrimopOps", "getSpark",
          "(Lghcjvm/rts/SparkPool;I)Lghcjvm/rts/SparkPool$Spark;",
          true, 1, false),
      new Row("spark", "numSparks#", Kind.SPARK_NUM,
          "ghcjvm/rts/SparkPrimopOps", "numSparks",
          "(Lghcjvm/rts/SparkPool;I)J", true, 1, false),
      new Row("stableptr", "makeStablePtr#", Kind.SP11,
          "ghcjvm/rts/StablePtrOps", "make",
          "(Ljava/lang/Object;)Ljava/lang/Object;", true, 1, false),
      new Row("stableptr", "deRefStablePtr#", Kind.SP11,
          "ghcjvm/rts/StablePtrOps", "deRef",
          "(Ljava/lang/Object;)Ljava/lang/Object;", true, 1, false),
      new Row("stableptr", "eqStablePtr#", Kind.SP21,
          "ghcjvm/rts/StablePtrOps", "equal",
          "(Ljava/lang/Object;Ljava/lang/Object;)J", true, 1, false),
      new Row("stableptrcell", "indexStablePtrArray#", Kind.CR,
          "ghcjvm/rts/StablePtrCells", "indexStablePtrArray",
          "(Ljava/lang/Object;J)Ljava/lang/Object;", true, 1, false),
      new Row("stableptrcell", "readStablePtrArray#", Kind.CR,
          "ghcjvm/rts/StablePtrCells", "readStablePtrArray",
          "(Ljava/lang/Object;J)Ljava/lang/Object;", true, 1, false),
      new Row("stableptrcell", "writeStablePtrArray#", Kind.CW,
          "ghcjvm/rts/StablePtrCells", "writeStablePtrArray",
          "(Ljava/lang/Object;JLjava/lang/Object;)V", true, 1, false),
      new Row("stableptrcell", "indexStablePtrOffAddr#", Kind.CR,
          "ghcjvm/rts/StablePtrCells", "indexStablePtrOffAddr",
          "(Lghcjvm/rts/Addr;J)Ljava/lang/Object;", true, 1, false),
      new Row("stableptrcell", "writeStablePtrOffAddr#", Kind.CW,
          "ghcjvm/rts/StablePtrCells", "writeStablePtrOffAddr",
          "(Lghcjvm/rts/Addr;JLjava/lang/Object;)V", true, 1, false),
      new Row("wordarithmetic", "addWordC#", Kind.C22,
          "java/lang/Long", "compareUnsigned", "(JJ)I", true, 1, false),
      new Row("wordarithmetic", "subWordC#", Kind.C22,
          "java/lang/Long", "compareUnsigned", "(JJ)I", true, 1, false),
      new Row("wordarithmetic", "plusWord2#", Kind.C22,
          "java/lang/Long", "compareUnsigned", "(JJ)I", true, 1, false),
      new Row("wordarithmetic", "timesWord2#", Kind.C22,
          "java/lang/Math", "unsignedMultiplyHigh", "(JJ)J", true, 1, false),
      new Row("word", "plusWord#", Kind.WPURE,
          "", "", "", true, 0, true),
      new Row("word", "quotWord#", Kind.W21,
          "java/lang/Long", "divideUnsigned", "(JJ)J", true, 1, false),
      new Row("word", "popCnt#", Kind.W11,
          "java/lang/Long", "bitCount", "(J)I", true, 1, false),
      new Row("word", "clz#", Kind.W11,
          "java/lang/Long", "numberOfLeadingZeros", "(J)I", true, 1, false),
      new Row("word", "quotRemWord#", Kind.W22,
          "java/lang/Long", "divideUnsigned", "(JJ)J", true, 1, false),
      new Row("word", "word2Int#", Kind.W11,
          "", "", "", true, 0, true),
      new Row("vecfmaminmax", "fmaddFloatX4#", Kind.FMA,
          "ghcjvm/rts/VecFmaOps", "fma",
          "(Lghcjvm/rts/VecCarrier$Kind;Lghcjvm/rts/VecFmaOps$FmaOp;"
          + "Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)"
          + "Lghcjvm/rts/VecCarrier;", true, 1, false),
      new Row("vecfmaminmax", "minInt8X16#", Kind.MM,
          "ghcjvm/rts/VecMinMaxOps", "minMax",
          "(Lghcjvm/rts/VecCarrier$Kind;ZLjava/lang/Object;Ljava/lang/Object;)"
          + "Lghcjvm/rts/VecCarrier;", true, 1, false),
      new Row("vecstruct", "broadcastFloatX4#", Kind.VB,
          "ghcjvm/rts/VecStructOps", "broadcast",
          "(Lghcjvm/rts/VecCarrier$Kind;J)Lghcjvm/rts/VecCarrier;",
          true, 1, false),
      new Row("vecstruct", "packFloatX4#", Kind.VP,
          "ghcjvm/rts/VecStructOps", "pack",
          "(Lghcjvm/rts/VecCarrier$Kind;[J)Lghcjvm/rts/VecCarrier;",
          true, 1, false),
      new Row("vecstruct", "unpackFloatX4#", Kind.VU,
          "ghcjvm/rts/VecStructOps", "lane",
          "(Lghcjvm/rts/VecCarrier$Kind;Lghcjvm/rts/VecCarrier;I)J",
          true, 4, false),
      new Row("vecstruct", "insertFloatX4#", Kind.VI,
          "ghcjvm/rts/VecStructOps", "insert",
          "(Lghcjvm/rts/VecCarrier$Kind;Lghcjvm/rts/VecCarrier;JI)"
          + "Lghcjvm/rts/VecCarrier;", true, 1, false),
      new Row("vecstruct", "shuffleFloatX4#", Kind.VS,
          "ghcjvm/rts/VecStructOps", "shuffle",
          "(Lghcjvm/rts/VecCarrier$Kind;Lghcjvm/rts/VecCarrier;"
          + "Lghcjvm/rts/VecCarrier;[I)Lghcjvm/rts/VecCarrier;",
          true, 1, false));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "spark" -> new SparkFamily().emitters().get(row.op());
      case "stableptr" -> new StablePtrFamily().emitters().get(row.op());
      case "stableptrcell" -> new StablePtrCellFamily().emitters().get(row.op());
      case "wordarithmetic" -> new WordArithmeticFamily().emitters().get(row.op());
      case "word" -> new WordFamily().emitters().get(row.op());
      case "vecfmaminmax" -> new VecFmaMinMaxFamily().emitters().get(row.op());
      default -> new VecStructFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static Map<String, Primops.Emitter> emittersOf(String family) {
    return switch (family) {
      case "spark" -> new SparkFamily().emitters();
      case "stableptr" -> new StablePtrFamily().emitters();
      case "stableptrcell" -> new StablePtrCellFamily().emitters();
      case "wordarithmetic" -> new WordArithmeticFamily().emitters();
      case "word" -> new WordFamily().emitters();
      case "vecfmaminmax" -> new VecFmaMinMaxFamily().emitters();
      default -> new VecStructFamily().emitters();
    };
  }

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  private static int[] argsFor(Kind kind) {
    return switch (kind) {
      case SPARK_PAR, SPARK_SPK, SP11, W11, VB -> new int[] {0};
      case SPARK_GET, SPARK_NUM -> new int[0];
      case SP21, CR, MM -> new int[] {0, 1};
      case CW -> new int[] {0, 1, 3};
      case C22, W21, W22, WPURE -> new int[] {0, 2};
      case FMA -> new int[] {0, 1, 2};
      case VI -> new int[] {0, 1, 3};
      case VP -> new int[] {0, 2, 4, 6};
      case VS -> new int[] {0, 1, 2, 4, 6, 8};
      default -> new int[] {0};
    };
  }

  private static int[] resultsFor(Kind kind) {
    return switch (kind) {
      case SPARK_GET -> new int[] {2, 3};
      case C22, W22 -> new int[] {4, 6};
      case VU -> new int[] {1, 3, 5, 7};
      case CW -> new int[0];
      case SP11 -> new int[] {1};
      case SPARK_PAR, SPARK_SPK -> new int[] {2};
      case SPARK_NUM -> new int[] {2};
      case W11 -> new int[] {2};
      case VB -> new int[] {2};
      case SP21, MM -> new int[] {2};
      case CR -> new int[] {3};
      case W21, WPURE -> new int[] {4};
      case FMA -> new int[] {3};
      case VP -> new int[] {8};
      case VI -> new int[] {5};
      default -> new int[] {10};
    };
  }

  // Spark bridges carry the calling fiber at slot 1 (the emitters read it
  // there, mirroring production Codegen): (thunk, fiber) with the result
  // past both params, and (reserved, fiber) for the arg-free rows.
  private static MethodTypeDesc methodFor(Kind kind) {
    return switch (kind) {
      case SPARK_PAR -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, CD_FIBER);
      case SPARK_SPK -> MethodTypeDesc.of(ConstantDescs.CD_Object,
          ConstantDescs.CD_Object, CD_FIBER);
      case SP11 -> MethodTypeDesc.of(ConstantDescs.CD_Object,
          ConstantDescs.CD_Object);
      case SPARK_GET, SPARK_NUM -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, CD_FIBER);
      case VU -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object);
      case SP21 -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object);
      case CR -> MethodTypeDesc.of(ConstantDescs.CD_Object,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case CW -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_Object);
      case C22, W22 -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
      case W21, WPURE -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
      case W11 -> MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long);
      case FMA -> MethodTypeDesc.of(ConstantDescs.CD_Object,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
      case MM -> MethodTypeDesc.of(ConstantDescs.CD_Object,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object);
      case VB -> MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case VP -> MethodTypeDesc.of(ConstantDescs.CD_Object,
          ConstantDescs.CD_long, ConstantDescs.CD_long,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
      case VI -> MethodTypeDesc.of(ConstantDescs.CD_Object,
          ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long);
      default -> MethodTypeDesc.of(ConstantDescs.CD_Object,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object,
          ConstantDescs.CD_long, ConstantDescs.CD_long,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
    };
  }

  private static String tryBuild(Primops.Emitter e, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w209.Stub");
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
      String leg, String result, String mark, String word) {
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark) && result.contains(word), result);
  }

  private static String nullCbWord(String family) {
    return switch (family) {
      case "spark" -> "arity";
      case "stableptr", "stableptrcell" -> "null CodeBuilder";
      case "word", "wordarithmetic" -> "null slot";
      default -> "null CodeBuilder";
    };
  }

  private static String nullArrWord(String family) {
    return switch (family) {
      case "word", "wordarithmetic" -> "null slot";
      default -> "arity";
    };
  }

  private static String probeWord(String family) {
    return switch (family) {
      case "spark" -> "arity";
      case "stableptr", "stableptrcell" -> "null CodeBuilder";
      case "word", "wordarithmetic" -> "null slot";
      default -> "arity";
    };
  }

  private static String slotWord(String family) {
    return family.equals("stableptr") || family.equals("stableptrcell")
        ? "bad physical slot" : "slot index out of bounds";
  }

  private static int[][] badShapes(Kind kind) {
    return switch (kind) {
      case SPARK_PAR, SPARK_SPK, SP11, W11, VB ->
          new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 1}};
      case SPARK_NUM -> new int[][] {{0, 0}, {0, 2}, {1, 1}};
      case SPARK_GET -> new int[][] {{0, 0}, {0, 1}, {0, 3}, {1, 2}};
      case SP21, CR, W21, WPURE, MM ->
          new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
      case CW -> new int[][] {{0, 0}, {2, 0}, {4, 0}, {3, 1}};
      case C22, W22 -> new int[][] {{0, 0}, {1, 1}, {2, 1}, {2, 3}, {3, 2}};
      case FMA, VI -> new int[][] {{0, 0}, {2, 1}, {3, 0}, {3, 2}, {4, 1}};
      case VP -> new int[][] {{0, 0}, {3, 1}, {4, 0}, {4, 2}, {5, 1}};
      case VU -> new int[][] {{0, 0}, {1, 1}, {1, 3}, {2, 4}};
      default -> new int[][] {{0, 0}, {5, 1}, {6, 0}, {6, 2}, {7, 1}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static byte[] validBytes(Row row) {
    ClassDesc cd = ClassDesc.of("w209.Valid");
    MethodTypeDesc mt = methodFor(row.kind());
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "bridge" + row.op().replace("#", "").replace(":", "_"), mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, argsFor(row.kind()), resultsFor(row.kind()));
          switch (row.kind()) {
            case SPARK_PAR, SP21, W21, W11, WPURE -> {
              cb.lload(resultsFor(row.kind())[0]);
              cb.lreturn();
            }
            case SPARK_SPK, SP11, CR, FMA, MM, VB, VP, VI, VS -> {
              cb.aload(resultsFor(row.kind())[0]);
              cb.areturn();
            }
            default -> cb.return_();
          }
        }));
  }

  private static void validLegs(Row row) {
    String stem = "w209-" + row.family() + "-" + row.op();
    byte[] bytes;
    try {
      bytes = validBytes(row);
    } catch (Throwable t) {
      check(stem + "-valid", false, "threw " + t);
      check(stem + "-verify", false, "no bytes");
      check(stem + (row.pure() ? "-pure" : "-target"), false, "no bytes");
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
          .toList();
    } catch (Throwable t) {
      check(stem + (row.pure() ? "-pure" : "-target"), false, "parse threw " + t);
      return;
    }
    if (row.pure()) {
      check(stem + "-pure", calls.isEmpty(), "calls=" + calls.size());
      return;
    }
    List<InvokeInstruction> hits = calls.stream()
        .filter(i -> i.method().owner().asInternalName().equals(row.owner())
            && i.method().name().stringValue().equals(row.method()))
        .toList();
    Opcode want = row.isStatic() ? Opcode.INVOKESTATIC : Opcode.INVOKEVIRTUAL;
    check(stem + "-target", hits.size() == row.calls()
        && hits.stream().allMatch(i -> i.opcode() == want
            && i.method().type().stringValue().equals(row.desc())),
        "calls=" + hits.size() + " want=" + row.calls());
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
      expectRefusal("w209-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, a, r),
          row.op(), "arity");
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w209-" + row.family() + "-null-" + row.op() + "-";
    // Null builder with valid shapes: fail closed before any frame is read.
    expectRefusal(stem + "cb",
        tryDirect(e, null, argsFor(row.kind()), resultsFor(row.kind())),
        row.op(), nullCbWord(row.family()));
    // Null slot arrays with a real builder: the null-hostile counts refuse
    // with the attributed shape diagnostic, never a raw NullPointerException.
    expectRefusal(stem + "a",
        tryBuild(e, null, resultsFor(row.kind())),
        row.op(), nullArrWord(row.family()));
    expectRefusal(stem + "r",
        tryBuild(e, argsFor(row.kind()), null),
        row.op(), nullArrWord(row.family()));
  }

  private static void probeLeg(Row row) {
    // Audit-probe parity: the (null, [], []) probe refuses with the
    // attributed diagnostic, never a raw NullPointerException and never
    // a silent admit.
    expectRefusal("w209-" + row.family() + "-probe-" + row.op(),
        tryDirect(emitter(row), null, new int[0], new int[0]),
        row.op(), probeWord(row.family()));
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w209-" + row.family() + "-slot-" + row.op() + "-";
    String word = slotWord(row.family());
    int[] a = argsFor(row.kind());
    int[] r = resultsFor(row.kind());
    if (a.length > 0) {
      expectRefusal(stem + "neg0", tryBuild(e, withSlot(a, 0, -1), r),
          row.op(), word);
      expectRefusal(stem + "min0",
          tryBuild(e, withSlot(a, 0, Integer.MIN_VALUE), r),
          row.op(), word);
      expectRefusal(stem + "bigN",
          tryBuild(e, withSlot(a, a.length - 1, 65536), r),
          row.op(), word);
      expectRefusal(stem + "maxN",
          tryBuild(e, withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
          row.op(), word);
    }
    if (r.length > 0) {
      expectRefusal(stem + "negR", tryBuild(e, a, withSlot(r, 0, -1)),
          row.op(), word);
    }
  }

  private static final List<String> FAMILIES = List.of(
      "spark", "stableptr", "stableptrcell", "wordarithmetic",
      "word", "vecfmaminmax", "vecstruct");

  private static void sweepLeg() {
    int total = 0;
    for (String family : FAMILIES) {
      Map<String, Primops.Emitter> map = emittersOf(family);
      List<String> names = new ArrayList<>(map.keySet());
      Collections.sort(names);
      for (String op : names) {
        expectRefusal("w209-sweep-" + family + "-" + op,
            tryDirect(map.get(op), null, new int[0], new int[0]), op, "emitter");
        total++;
      }
      check("w209-sweep-" + family + "-count-" + names.size(), true, "counted");
    }
    check("w209-sweep-total-" + total, true, "total");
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
    check("w209-rows-registered", seen.size() == 29, "seen=" + seen.size());
    sweepLeg();
    if (failures != 0) {
      System.out.println("w209-spark-word-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w209-spark-word-driver PASS");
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
    tmp = Path(tempfile.mkdtemp(prefix="w209-spark-word-"))
    (tmp / "W209SparkWordProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W209SparkWordProbe.java")],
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
    tmp = Path(tempfile.mkdtemp(prefix="w209-spark-word-red-"))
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
FIXED_SPARK_NULL = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
"""

FIXED_SPARK_SLOT = "      checkSlots(op, a, r);\n"

FIXED_STABLE_NULL = """\
      if (cb == null) {
        throw refuseBuilder(op);
      }
"""

FIXED_STABLE_SLOT = "      requireSlots(op, a, r);\n"

FIXED_WORD_SLOT = "      checkSlots(op, a, r);\n"

FIXED_VEC_NULL = """\
      if (cb == null) {
        throw refuseBuilder(op);
      }
"""

FIXED_VEC_SLOT = "      checkSlots(op, args, results);\n"


def _fix_predicate(source: str, kind: str) -> bool:
    """True when the construction-time and runtime guards are present."""
    if "Objects.requireNonNull(body," not in source:
        return False
    if kind == "spark":
        return (FIXED_SPARK_NULL in source and FIXED_SPARK_SLOT in source)
    if kind == "stable":
        return (FIXED_STABLE_NULL in source and FIXED_STABLE_SLOT in source)
    if kind == "word":
        return ("throw refuseNull(op);" in source
                and FIXED_WORD_SLOT in source)
    return (FIXED_VEC_NULL in source and FIXED_VEC_SLOT in source)


def _pre_fix(source: str, name: str, spans: list[str], kind: str) -> str:
    replay = source
    for span in spans:
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % name)
        replay = replay.replace(span, "", 1)
    if _fix_predicate(replay, kind):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _markers_for(family: str, op: str, kind: str,
                 pure: bool) -> tuple[list[str], ...]:
    """(valid markers, adverse markers incl. the audit-probe leg)."""
    valid = ["ok w209-%s-%s-valid" % (family, op),
             "ok w209-%s-%s-verify" % (family, op),
             "ok w209-%s-%s-%s" % (family, op, "pure" if pure else "target")]
    adverse = ["ok w209-%s-arity-%s-%dx%d" % (family, op, na, nr)
               for na, nr in BAD_SHAPES[kind]]
    adverse.extend("ok w209-%s-null-%s-%s" % (family, op, lane)
                   for lane in ("cb", "a", "r"))
    adverse.append("ok w209-%s-probe-%s" % (family, op))
    adverse.extend("ok w209-%s-slot-%s-%s" % (family, op, attack)
                   for attack in (("neg0", "min0", "bigN", "maxN")
                                  if WANT_SHAPE[kind][0] > 0 else ()))
    if WANT_SHAPE[kind][1] > 0:
        adverse.append("ok w209-%s-slot-%s-negR" % (family, op))
    return valid, adverse


def _all_markers() -> tuple[list[str], list[str]]:
    valid: list[str] = ["ok w209-rows-registered"]
    adverse: list[str] = []
    for family, op, kind, _owner, _method, _desc, _static, _calls, pure in ROWS:
        v, a = _markers_for(family, op, kind, pure)
        valid.extend(v)
        adverse.extend(a)
    for family, op, _kind, _o, _m, _d, _s, _c, _p in ROWS:
        valid.append("ok w209-sweep-%s-%s" % (family, op))
    for family, count in SWEEP_COUNTS.items():
        valid.append("ok w209-sweep-%s-count-%d" % (family, count))
    valid.append("ok w209-sweep-total-%d" % sum(SWEEP_COUNTS.values()))
    return valid, adverse


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


FAMILY_PATHS = (SPARK_FAMILY, STABLEPTR_FAMILY, STABLEPTRCELL_FAMILY,
                WORDARITH_FAMILY, WORD_FAMILY, VECFMA_FAMILY, VECSTRUCT_FAMILY)


class SparkWordFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in FAMILY_PATHS:
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        common = ("private static IllegalArgumentException refuseSlot(",
                  "MAX_LOCAL",
                  "private static Primops.Emitter checked(",
                  "Objects.requireNonNull(op,",
                  "Objects.requireNonNull(body,")
        for path in FAMILY_PATHS:
            text = path.read_text(encoding="utf-8")
            for needle in common:
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))
        spark = SPARK_FAMILY.read_text(encoding="utf-8")
        for needle in ("private static IllegalArgumentException refuseArity(",
                       "private static IllegalArgumentException refuseNullSlots(",
                       "private static IllegalArgumentException refuseSlot(",
                       "private static void checkSlots(String op, int[] a, int[] r)",
                       '"spark "'):
            self.assertIn(needle, spark, "spark missing %r" % needle)
        for path, fam in ((STABLEPTR_FAMILY, "stableptr"),
                          (STABLEPTRCELL_FAMILY, "stableptrcell")):
            text = path.read_text(encoding="utf-8")
            for needle in ("refuseArity", "refuseBuilder", "refuseSlot",
                           "slotCount", "requireSlots", "checked(String op",
                           "slots == null ? -1 : slots.length",
                           "emitter null CodeBuilder",
                           "emitter bad physical slot: saw ",
                           '"%s "' % fam):
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))
        for path, fam in ((WORDARITH_FAMILY, "wordarithmetic"),
                          (WORD_FAMILY, "word")):
            text = path.read_text(encoding="utf-8")
            for needle in ("private static IllegalArgumentException refuseArity(",
                           "private static IllegalArgumentException refuseNull(",
                           "slotCount", "checkSlots",
                           '"%s " + op + " emitter physical slot arity' % fam,
                           "emitter null slot: refusing null builder or slot array"):
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))
        vecfma = VECFMA_FAMILY.read_text(encoding="utf-8")
        for needle in ("refuseFmaArity", "refuseMinMaxArity", "refuseBuilder",
                       "slotCount", "checkSlots",
                       "vector FMA emitter physical slot arity",
                       "vector min/max emitter physical slot arity",
                       '"vecfmaminmax "'):
            self.assertIn(needle, vecfma, "vecfmaminmax missing %r" % needle)
        vecstruct = VECSTRUCT_FAMILY.read_text(encoding="utf-8")
        for needle in ("refuseArity", "refuseBuilder", "slotCount", "checkSlots",
                       "vector struct broadcast emitter physical slot arity",
                       "vector struct pack emitter physical slot arity",
                       "vector struct unpack emitter physical slot arity",
                       "vector struct insert emitter physical slot arity",
                       "vector struct shuffle emitter physical slot arity",
                       '"vecstruct "'):
            self.assertIn(needle, vecstruct, "vecstruct missing %r" % needle)

    def test_registrations_checked(self) -> None:
        spark = SPARK_FAMILY.read_text(encoding="utf-8")
        for op, shape in (("par#", (1, 1)), ("spark#", (1, 1)),
                          ("getSpark#", (0, 2)), ("numSparks#", (0, 1))):
            self.assertIn('checked("%s", %d, %d,' % (op, shape[0], shape[1]),
                          spark, "spark row unwrapped: " + op)
        stableptr = STABLEPTR_FAMILY.read_text(encoding="utf-8")
        for needle in ('checked("makeStablePtr#", 1, 1,',
                       'checked("deRefStablePtr#", 1, 1,',
                       'checked("eqStablePtr#", 2, 1,'):
            self.assertIn(needle, stableptr, "unguarded row: " + needle)
        cell = STABLEPTRCELL_FAMILY.read_text(encoding="utf-8")
        for op, shape in (("indexStablePtrArray#", (2, 1)),
                          ("readStablePtrArray#", (2, 1)),
                          ("indexWord8ArrayAsStablePtr#", (2, 1)),
                          ("readWord8ArrayAsStablePtr#", (2, 1)),
                          ("writeStablePtrArray#", (3, 0)),
                          ("writeWord8ArrayAsStablePtr#", (3, 0)),
                          ("indexStablePtrOffAddr#", (2, 1)),
                          ("readStablePtrOffAddr#", (2, 1)),
                          ("indexWord8OffAddrAsStablePtr#", (2, 1)),
                          ("readWord8OffAddrAsStablePtr#", (2, 1)),
                          ("writeStablePtrOffAddr#", (3, 0)),
                          ("writeWord8OffAddrAsStablePtr#", (3, 0))):
            self.assertIn('checked("%s", %d, %d,' % (op, shape[0], shape[1]),
                          cell, "unguarded cell row: " + op)
        arith = WORDARITH_FAMILY.read_text(encoding="utf-8")
        for op in ("addWordC#", "subWordC#", "plusWord2#", "timesWord2#"):
            self.assertIn('checked("%s", 2, 2,' % op,
                          arith, "arity guard missing: " + op)
        word = WORD_FAMILY.read_text(encoding="utf-8")
        for needle in ('put(out, "quotRemWord#", 2, 2,',
                       'put(out, "uncheckedShiftL#", 2, 1,',
                       'put(out, "uncheckedShiftRL#", 2, 1,',
                       'put(out, "plusWord#", 2, 1,',
                       'put(out, "popCnt#", 1, 1,',
                       'put(out, "pdep64#", 2, 1,',
                       'put(out, "pext64#", 2, 1,'):
            self.assertIn(needle, word, "arity guard missing: " + needle)
        vecfma = VECFMA_FAMILY.read_text(encoding="utf-8")
        for needle in ("checked(op, true, 3, 1,",
                       "checked(op, false, 2, 1,"):
            self.assertIn(needle, vecfma, "unguarded vecfma lane: " + needle)
        vecstruct = VECSTRUCT_FAMILY.read_text(encoding="utf-8")
        for needle in ('checked(op, "broadcast", 1, 1,',
                       'checked(op, "pack", lanes, 1,',
                       'checked(op, "unpack", 1, lanes,',
                       'checked(op, "insert", 3, 1,',
                       'checked(op, "shuffle", 2 + lanes, 1,'):
            self.assertIn(needle, vecstruct,
                          "unguarded vecstruct lane: " + needle)

    def test_no_benchmark_special_casing(self) -> None:
        for path in FAMILY_PATHS:
            code = _code_without_comments(path).lower()
            for token in ("w209", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, guard kind, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (SPARK_FAMILY, "SparkFamily.java", "spark",
     (FIXED_SPARK_NULL, FIXED_SPARK_SLOT), (
        "NOT OK w209-spark-null-par#-cb",
        "NOT OK w209-spark-null-par#-a",
        "NOT OK w209-spark-slot-par#-neg0",
        "NOT OK w209-spark-slot-par#-negR",
        "NOT OK w209-spark-slot-getSpark#-negR"), (
        "ok w209-spark-arity-getSpark#-0x0",
        "ok w209-spark-probe-par#")),
    (STABLEPTR_FAMILY, "StablePtrFamily.java", "stable",
     (FIXED_STABLE_NULL, FIXED_STABLE_SLOT), (
        "NOT OK w209-stableptr-null-makeStablePtr#-cb",
        "NOT OK w209-stableptr-slot-makeStablePtr#-neg0",
        "NOT OK w209-stableptr-slot-makeStablePtr#-negR",
        "NOT OK w209-stableptr-probe-makeStablePtr#"), (
        "ok w209-stableptr-arity-makeStablePtr#-0x0",
        "ok w209-stableptr-null-makeStablePtr#-a")),
    (STABLEPTRCELL_FAMILY, "StablePtrCellFamily.java", "stable",
     (FIXED_STABLE_NULL, FIXED_STABLE_SLOT), (
        "NOT OK w209-stableptrcell-null-writeStablePtrArray#-cb",
        "NOT OK w209-stableptrcell-slot-writeStablePtrArray#-neg0",
        "NOT OK w209-stableptrcell-slot-indexStablePtrArray#-negR",
        "NOT OK w209-stableptrcell-probe-writeStablePtrArray#"), (
        "ok w209-stableptrcell-arity-writeStablePtrArray#-2x0",
        "ok w209-stableptrcell-null-indexStablePtrArray#-a")),
    (WORDARITH_FAMILY, "WordArithmeticFamily.java", "word",
     (FIXED_WORD_SLOT,), (
        "NOT OK w209-wordarithmetic-slot-addWordC#-neg0",
        "NOT OK w209-wordarithmetic-slot-addWordC#-bigN",
        "NOT OK w209-wordarithmetic-slot-addWordC#-negR"), (
        "ok w209-wordarithmetic-arity-addWordC#-1x1",
        "ok w209-wordarithmetic-null-addWordC#-cb",
        "ok w209-wordarithmetic-probe-addWordC#")),
    (WORD_FAMILY, "WordFamily.java", "word",
     (FIXED_WORD_SLOT,), (
        "NOT OK w209-word-slot-quotWord#-neg0",
        "NOT OK w209-word-slot-quotWord#-bigN",
        "NOT OK w209-word-slot-quotWord#-negR"), (
        "ok w209-word-arity-quotWord#-1x1",
        "ok w209-word-null-quotWord#-cb",
        "ok w209-word-probe-quotWord#")),
    (VECFMA_FAMILY, "VecFmaMinMaxFamily.java", "vec",
     (FIXED_VEC_NULL, FIXED_VEC_SLOT), (
        "NOT OK w209-vecfmaminmax-null-fmaddFloatX4#-cb",
        "NOT OK w209-vecfmaminmax-slot-fmaddFloatX4#-neg0",
        "NOT OK w209-vecfmaminmax-slot-fmaddFloatX4#-negR",
        "NOT OK w209-vecfmaminmax-slot-minInt8X16#-bigN"), (
        "ok w209-vecfmaminmax-arity-fmaddFloatX4#-2x1",
        "ok w209-vecfmaminmax-null-fmaddFloatX4#-a",
        "ok w209-vecfmaminmax-probe-fmaddFloatX4#")),
    (VECSTRUCT_FAMILY, "VecStructFamily.java", "vec",
     (FIXED_VEC_NULL, FIXED_VEC_SLOT), (
        "NOT OK w209-vecstruct-null-broadcastFloatX4#-cb",
        "NOT OK w209-vecstruct-slot-packFloatX4#-neg0",
        "NOT OK w209-vecstruct-slot-packFloatX4#-negR",
        "NOT OK w209-vecstruct-slot-shuffleFloatX4#-bigN"), (
        "ok w209-vecstruct-arity-packFloatX4#-3x1",
        "ok w209-vecstruct-null-unpackFloatX4#-a",
        "ok w209-vecstruct-probe-broadcastFloatX4#")),
)


class SparkWordRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        for path, _filename, kind, spans, _red, _green in REPLAYS:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = _pre_fix(source, path.name, list(spans), kind)
                self.assertFalse(_fix_predicate(replay, kind),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(_fix_predicate(source, kind),
                                "predicate must pass on the fixed source")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w209-spark-word-driver PASS", out)
        for path, filename, kind, spans, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(_pre_fix(source, path.name, list(spans),
                                             kind), filename)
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


class SparkWordPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w209-spark-word-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class SparkWordNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, adverse = _all_markers()
        for marker in adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w209-spark-word-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()
