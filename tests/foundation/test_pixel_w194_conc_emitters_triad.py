# SPDX-License-Identifier: Apache-2.0
"""Pixel W194 concurrent-emitter edge-case triad.

Hardens the four concurrency compiler primop families (``MutVarFamily``,
``MVarFamily``, ``ForkFamily``, ``SparkFamily``): every plain emitter now
fails closed on a null builder/slot array, an off-arity slot array, and a
negative or past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``) slot
value, with an op-attributed ``IllegalArgumentException`` instead of a bare
``NullPointerException``, the JVM's own bounds refusal, or a silently
emitted corrupt classfile. The blocking ``takeMVar#``/``readMVar#``/
``putMVar#`` lanes keep their exact Codegen-ownership refusal
(``CatchStmFamily`` parity): the null/arity/slot gates run first so direct
emitter misuse is attributed, and only the exact-shape call reaches the
``IllegalStateException`` owner message.

Pre-fix defects (one per family, all in the owned ``checked`` path):

* ``MutVarFamily`` guarded arity only: null arrays still escaped as the raw
  ``NullPointerException`` and negative slot values were silently emitted
  (holder-transparent identity stays refused inside ``MutVar``).
* ``MVarFamily`` guarded arity only on the five non-blocking lanes, and the
  three blocking lanes had no guard at all: a direct emitter call with any
  malformed shape reached the owner ``IllegalStateException`` (or the raw
  JVM refusal) with no op-attributed arity/null/slot diagnostic. Empty/full
  races stay refused inside the RTS take/put/read entries.
* ``ForkFamily`` guarded arity only (a long array was silently accepted
  before the arity guard; now null arrays and slot values refuse too).
  Capability routing stays inside ``ForkOps.forkOn`` (unsigned Int# CPU
  reduction).
* ``SparkFamily`` guarded arity only: null arrays escaped raw and negative
  slots were silently emitted. Pool/capability selection stays inside the
  ``SparkPrimopOps`` seam (calling fiber's shared pool and capId).

Fix (owned paths only): a ``checked(op, wantArgs, wantResults)`` wrapper
on every row plus a ``checkSlots`` value gate behind the existing arity
gate (precedence: null, arity, slot values, emit/owner). The emitters pin
the exact RTS entry target per op, so the runtime-refusal audit above stays
bound to the emitted call. Valid arities with in-bounds slots emit
byte-identical bodies.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go red
  at runtime (null arrays escape raw, short arrays escape the JVM's own
  refusal, negative slots get silently emitted, blocking lanes misreport
  malformed shapes as ownership failures) while the fixed tree is green.
* positive (+): every registered emitter (22 rows) emits its valid shape,
  the emitted class verifies clean, and the single emitted call targets
  the audited RTS entry with the frozen descriptor; blocking lanes refuse
  the exact shape with the owner message.
* negative (-): off-arity shapes, null builder/slots, negative slots, and
  past-limit slots (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``) all
  refuse with the op-attributed text, deterministically, with no emission.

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

MUTVAR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/MutVarFamily.java"
MVAR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/MVarFamily.java"
FORK_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ForkFamily.java"
SPARK_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/SparkFamily.java"

# (family, op, refusal mark, shape class, blocking-Codegen-owned?).
# Shapes: R11=(1,1) R20=(2,0) R32=(3,2) R21=(2,1) R22=(2,2) R01=(0,1)
#         R12=(1,2) R02=(0,2) R21P=(2,1,args [0,2]) R21O=(2,1,args [2,4]).
ROWS: tuple[tuple[str, str, str, str, bool], ...] = (
    ("mutvar", "newMutVar#", "newMutVar#", "R11", False),
    ("mutvar", "readMutVar#", "readMutVar#", "R11", False),
    ("mutvar", "writeMutVar#", "writeMutVar#", "R20", False),
    ("mutvar", "casMutVar#", "casMutVar#", "R32", False),
    ("mutvar", "reallyUnsafePtrEquality#", "reallyUnsafePtrEquality#",
     "R21", False),
    ("mutvar", "atomicSwapMutVar#", "atomicSwapMutVar#", "R21", False),
    ("mutvar", "atomicModifyMutVar2#", "atomicModifyMutVar2#", "R22", False),
    ("mutvar", "atomicModifyMutVar_#", "atomicModifyMutVar_#", "R22", False),
    ("mvar", "newMVar#", "newMVar#", "R01", False),
    ("mvar", "tryTakeMVar#", "tryTakeMVar#", "R12", False),
    ("mvar", "tryPutMVar#", "tryPutMVar#", "R21P", False),
    ("mvar", "tryReadMVar#", "tryReadMVar#", "R12", False),
    ("mvar", "isEmptyMVar#", "isEmptyMVar#", "R11", False),
    ("mvar", "takeMVar#", "takeMVar#", "R11", True),
    ("mvar", "putMVar#", "putMVar#", "R20", True),
    ("mvar", "readMVar#", "readMVar#", "R11", True),
    ("fork", "fork#", "fork#", "R11", False),
    ("fork", "forkOn#", "forkOn#", "R21O", False),
    ("spark", "par#", "par#", "R11", False),
    ("spark", "spark#", "spark#", "R11", False),
    ("spark", "getSpark#", "getSpark#", "R02", False),
    ("spark", "numSparks#", "numSparks#", "R01", False),
)

WANT_SHAPE = {"R11": (1, 1), "R20": (2, 0), "R32": (3, 2), "R21": (2, 1),
              "R22": (2, 2), "R01": (0, 1), "R12": (1, 2), "R02": (0, 2),
              "R21P": (2, 1), "R21O": (2, 1)}

BAD_SHAPES = {
    "R11": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "R20": ((0, 0), (1, 0), (3, 0), (2, 1)),
    "R32": ((0, 0), (2, 2), (3, 1), (3, 3), (4, 2)),
    "R21": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "R22": ((0, 0), (1, 1), (2, 1), (2, 3), (3, 2)),
    "R01": ((0, 0), (0, 2), (1, 1)),
    "R12": ((0, 0), (1, 1), (1, 3), (0, 2), (2, 2)),
    "R02": ((0, 0), (0, 1), (0, 3), (1, 2)),
    "R21P": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "R21O": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
}

PROBE_MAIN = "ghcjvm.compiler.W194ConcEmittersProbe"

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
import java.util.List;

public final class W194ConcEmittersProbe {
  private W194ConcEmittersProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum SC { R11, R20, R32, R21, R22, R01, R12, R02, R21P, R21O }
  private enum BK { V, O, OO, OOO, OF, OFO, OFLO }

  private record Row(String family, String op, String mark, SC sc, BK bk,
      String owner, String method, String desc, String opcode, int calls,
      boolean blocking) {}

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  private static final List<Row> ROWS = List.of(
      new Row("mutvar", "newMutVar#", "newMutVar#", SC.R11, BK.O,
          "ghcjvm/rts/MutVar", "<init>", "(Ljava/lang/Object;)V",
          "SPECIAL", 1, false),
      new Row("mutvar", "readMutVar#", "readMutVar#", SC.R11, BK.O,
          "ghcjvm/rts/MutVar", "read", "()Ljava/lang/Object;",
          "VIRTUAL", 1, false),
      new Row("mutvar", "writeMutVar#", "writeMutVar#", SC.R20, BK.OO,
          "ghcjvm/rts/MutVar", "write", "(Ljava/lang/Object;)V",
          "VIRTUAL", 1, false),
      new Row("mutvar", "casMutVar#", "casMutVar#", SC.R32, BK.OOO,
          "ghcjvm/rts/MutVar", "compareAndExchange",
          "(Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;",
          "VIRTUAL", 1, false),
      new Row("mutvar", "reallyUnsafePtrEquality#",
          "reallyUnsafePtrEquality#", SC.R21, BK.OO,
          "ghcjvm/rts/Thunk", "derefLinkHolder",
          "(Ljava/lang/Object;)Ljava/lang/Object;", "STATIC", 2, false),
      new Row("mutvar", "atomicSwapMutVar#", "atomicSwapMutVar#", SC.R21,
          BK.OO, "ghcjvm/rts/MutVar", "getAndSet",
          "(Ljava/lang/Object;)Ljava/lang/Object;", "VIRTUAL", 1, false),
      new Row("mutvar", "atomicModifyMutVar2#", "atomicModifyMutVar2#",
          SC.R22, BK.OO, "ghcjvm/rts/MutVar", "modify2",
          "(Lghcjvm/rts/MutVar;Ljava/lang/Object;)[Ljava/lang/Object;",
          "STATIC", 1, false),
      new Row("mutvar", "atomicModifyMutVar_#", "atomicModifyMutVar_#",
          SC.R22, BK.OO, "ghcjvm/rts/MutVar", "modify",
          "(Lghcjvm/rts/MutVar;Ljava/lang/Object;)[Ljava/lang/Object;",
          "STATIC", 1, false),
      new Row("mvar", "newMVar#", "newMVar#", SC.R01, BK.V,
          "ghcjvm/rts/MVar", "<init>", "()V", "SPECIAL", 1, false),
      new Row("mvar", "tryTakeMVar#", "tryTakeMVar#", SC.R12, BK.OF,
          "ghcjvm/rts/MVar", "tryTake", "(Lghcjvm/rts/Fiber;)I",
          "VIRTUAL", 1, false),
      new Row("mvar", "tryPutMVar#", "tryPutMVar#", SC.R21P, BK.OFO,
          "ghcjvm/rts/MVar", "tryPutDirect",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)J", "VIRTUAL", 1, false),
      new Row("mvar", "tryReadMVar#", "tryReadMVar#", SC.R12, BK.OF,
          "ghcjvm/rts/MVar", "tryRead", "(Lghcjvm/rts/Fiber;)I",
          "VIRTUAL", 1, false),
      new Row("mvar", "isEmptyMVar#", "isEmptyMVar#", SC.R11, BK.O,
          "ghcjvm/rts/MVar", "isEmpty", "()Z", "VIRTUAL", 1, false),
      new Row("mvar", "takeMVar#", "takeMVar#", SC.R11, BK.OF,
          "", "", "", "", 0, true),
      new Row("mvar", "putMVar#", "putMVar#", SC.R20, BK.OF,
          "", "", "", "", 0, true),
      new Row("mvar", "readMVar#", "readMVar#", SC.R11, BK.OF,
          "", "", "", "", 0, true),
      new Row("fork", "fork#", "fork#", SC.R11, BK.OF,
          "ghcjvm/rts/ForkOps", "fork",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;",
          "STATIC", 1, false),
      new Row("fork", "forkOn#", "forkOn#", SC.R21O, BK.OFLO,
          "ghcjvm/rts/ForkOps", "forkOn",
          "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)Lghcjvm/rts/ThreadId;",
          "STATIC", 1, false),
      new Row("spark", "par#", "par#", SC.R11, BK.OF,
          "ghcjvm/rts/SparkPrimopOps", "par",
          "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)J",
          "STATIC", 1, false),
      new Row("spark", "spark#", "spark#", SC.R11, BK.OF,
          "ghcjvm/rts/SparkPrimopOps", "spark",
          "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)Ljava/lang/Object;",
          "STATIC", 1, false),
      new Row("spark", "getSpark#", "getSpark#", SC.R02, BK.OF,
          "ghcjvm/rts/SparkPrimopOps", "getSpark",
          "(Lghcjvm/rts/SparkPool;I)Lghcjvm/rts/SparkPool$Spark;",
          "STATIC", 1, false),
      new Row("spark", "numSparks#", "numSparks#", SC.R01, BK.OF,
          "ghcjvm/rts/SparkPrimopOps", "numSparks",
          "(Lghcjvm/rts/SparkPool;I)J", "STATIC", 1, false));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "mutvar" -> new MutVarFamily().emitters().get(row.op());
      case "mvar" -> new MVarFamily().emitters().get(row.op());
      case "fork" -> new ForkFamily().emitters().get(row.op());
      default -> new SparkFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] argsFor(SC sc) {
    return switch (sc) {
      case R11 -> new int[] {0};
      case R20 -> new int[] {0, 1};
      case R32 -> new int[] {0, 1, 2};
      case R21 -> new int[] {0, 1};
      case R22 -> new int[] {0, 1};
      case R01 -> new int[0];
      case R12 -> new int[] {0};
      case R02 -> new int[0];
      case R21P -> new int[] {0, 2};
      case R21O -> new int[] {2, 4};
    };
  }

  private static int[] resultsFor(SC sc) {
    return switch (sc) {
      case R11 -> new int[] {5};
      case R20 -> new int[0];
      case R32 -> new int[] {5, 6};
      case R21 -> new int[] {5};
      case R22 -> new int[] {5, 6};
      case R01 -> new int[] {5};
      case R12 -> new int[] {5, 6};
      case R02 -> new int[] {5, 6};
      case R21P -> new int[] {5};
      case R21O -> new int[] {5};
    };
  }

  private static MethodTypeDesc bridgeFor(BK bk) {
    return switch (bk) {
      case V -> MethodTypeDesc.of(ConstantDescs.CD_void);
      case O -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object);
      case OO -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object);
      case OOO -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_Object,
          ConstantDescs.CD_Object);
      case OF -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, CD_FIBER);
      case OFO -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, CD_FIBER, ConstantDescs.CD_Object);
      case OFLO -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, CD_FIBER, ConstantDescs.CD_long,
          ConstantDescs.CD_Object);
    };
  }

  private static String tryBuild(Primops.Emitter e, BK bk, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w194.Stub");
      MethodTypeDesc mt = bridgeFor(bk);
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

  private static void expectOwner(String leg, String result) {
    check(leg, result.startsWith("java.lang.IllegalStateException:")
        && result.contains("must be emitted by Codegen"), result);
  }

  private static int[][] badShapes(SC sc) {
    return switch (sc) {
      case R11 -> new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 1}};
      case R20 -> new int[][] {{0, 0}, {1, 0}, {3, 0}, {2, 1}};
      case R32 -> new int[][] {{0, 0}, {2, 2}, {3, 1}, {3, 3}, {4, 2}};
      case R21 -> new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
      case R22 -> new int[][] {{0, 0}, {1, 1}, {2, 1}, {2, 3}, {3, 2}};
      case R01 -> new int[][] {{0, 0}, {0, 2}, {1, 1}};
      case R12 -> new int[][] {{0, 0}, {1, 1}, {1, 3}, {0, 2}, {2, 2}};
      case R02 -> new int[][] {{0, 0}, {0, 1}, {0, 3}, {1, 2}};
      case R21P, R21O -> new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static byte[] validBytes(Row row, int seq) {
    ClassDesc cd = ClassDesc.of("w194.Valid" + seq);
    MethodTypeDesc mt = bridgeFor(row.bk());
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "m" + seq, mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, argsFor(row.sc()), resultsFor(row.sc()));
          cb.return_();
        }));
  }

  private static void validLegs(Row row, int seq) {
    String stem = "w194-" + row.family() + "-" + row.op();
    byte[] bytes;
    try {
      bytes = validBytes(row, seq);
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
    Opcode want = switch (row.opcode()) {
      case "STATIC" -> Opcode.INVOKESTATIC;
      case "SPECIAL" -> Opcode.INVOKESPECIAL;
      default -> Opcode.INVOKEVIRTUAL;
    };
    check(stem + "-target", calls.size() == row.calls()
        && calls.stream().allMatch(c -> c.opcode() == want)
        && calls.get(0).method().type().stringValue().equals(row.desc()),
        "calls=" + calls.size());
  }

  private static void ownerLegs(Row row) {
    String stem = "w194-" + row.family() + "-" + row.op() + "-owner";
    Primops.Emitter e = emitter(row);
    expectOwner(stem, tryBuild(e, row.bk(), argsFor(row.sc()),
        resultsFor(row.sc())));
  }

  private static void arityLegs(Row row) {
    Primops.Emitter e = emitter(row);
    for (int[] shape : badShapes(row.sc())) {
      int[] a = new int[shape[0]];
      int[] r = new int[shape[1]];
      for (int i = 0; i < a.length; i++) {
        a[i] = i;
      }
      for (int i = 0; i < r.length; i++) {
        r[i] = 10 + i;
      }
      expectRefusal("w194-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, row.bk(), a, r),
          row.mark(), "arity");
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w194-" + row.family() + "-null-" + row.op() + "-";
    expectRefusal(stem + "cb",
        tryDirect(e, null, argsFor(row.sc()), resultsFor(row.sc())),
        row.mark(), "arity");
    expectRefusal(stem + "a",
        tryDirect(e, null, null, resultsFor(row.sc())), row.mark(), "arity");
    expectRefusal(stem + "r",
        tryDirect(e, null, argsFor(row.sc()), null), row.mark(), "arity");
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w194-" + row.family() + "-slot-" + row.op() + "-";
    int[] a = argsFor(row.sc());
    int[] r = resultsFor(row.sc());
    if (a.length > 0) {
      expectRefusal(stem + "neg0", tryBuild(e, row.bk(), withSlot(a, 0, -1), r),
          row.mark(), "slot index out of bounds");
      expectRefusal(stem + "min0",
          tryBuild(e, row.bk(), withSlot(a, 0, Integer.MIN_VALUE), r),
          row.mark(), "slot index out of bounds");
      expectRefusal(stem + "bigN",
          tryBuild(e, row.bk(), withSlot(a, a.length - 1, 65536), r),
          row.mark(), "slot index out of bounds");
      expectRefusal(stem + "maxN",
          tryBuild(e, row.bk(), withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
          row.mark(), "slot index out of bounds");
    }
    if (r.length > 0) {
      expectRefusal(stem + "negR", tryBuild(e, row.bk(), a, withSlot(r, 0, -1)),
          row.mark(), "slot index out of bounds");
    }
  }

  public static void main(String[] args) {
    List<String> seen = new ArrayList<>();
    int seq = 0;
    for (Row row : ROWS) {
      if (!seen.contains(row.op())) {
        seen.add(row.op());
      }
      if (row.blocking()) {
        ownerLegs(row);
      } else {
        validLegs(row, seq++);
      }
      arityLegs(row);
      nullLegs(row);
      slotLegs(row);
    }
    check("w194-rows-registered", seen.size() == 22, "seen=" + seen.size());
    if (failures != 0) {
      System.out.println("w194-conc-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w194-conc-driver PASS");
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
    tmp = Path(tempfile.mkdtemp(prefix="w194-conc-"))
    (tmp / "W194ConcEmittersProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W194ConcEmittersProbe.java")],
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
    tmp = Path(tempfile.mkdtemp(prefix="w194-conc-red-"))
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
FIXED_FULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
"""

FIXED_NULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
"""

FIXED_SLOT_CALL = "      checkSlots(op, a, r);\n"


def _fix_predicate(source: str, full: bool) -> bool:
    """True when the null-guard and slot-gate calls are present."""
    has_slot = FIXED_SLOT_CALL in source
    if full:
        return (FIXED_NULL_GUARD in source
                and "throw refuseArity(op, a.length" in source
                and has_slot
                and "private static IllegalArgumentException refuseSlot("
                in source)
    return ("throw refuseNullSlots(op, wantArgs, wantResults);" in source
            and has_slot)


def _pre_fix(source: str, name: str, spans: list[str], full: bool) -> str:
    replay = source
    for span in spans:
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % name)
        replay = replay.replace(span, "", 1)
    if _fix_predicate(replay, full):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _pre_fix_guarded(source: str) -> str:
    """Arity-only families: drop the null gate and slot gate (had neither)."""
    return _pre_fix(source, "conc", [FIXED_NULL_GUARD, FIXED_SLOT_CALL], False)


def _pre_fix_bare(source: str) -> str:
    """Unguarded blocking lanes: drop null, arity, and slot gates (had none)."""
    return _pre_fix(source, "conc-blocking", [FIXED_FULL_GUARD], True)


def _markers_for(family: str, op: str, shape: str,
                 blocking: bool) -> tuple[list[str], ...]:
    """(valid markers, owner markers, arity markers, null/slot markers)."""
    valid = ["ok w194-%s-%s-valid" % (family, op),
             "ok w194-%s-%s-verify" % (family, op),
             "ok w194-%s-%s-target" % (family, op)]
    owner = ["ok w194-%s-%s-owner" % (family, op)]
    arity = ["ok w194-%s-arity-%s-%dx%d" % (family, op, na, nr)
             for na, nr in BAD_SHAPES[shape]]
    nulls = ["ok w194-%s-null-%s-%s" % (family, op, lane)
             for lane in ("cb", "a", "r")]
    slots: list[str] = []
    if WANT_SHAPE[shape][0] > 0:
        slots.extend("ok w194-%s-slot-%s-%s" % (family, op, attack)
                     for attack in ("neg0", "min0", "bigN", "maxN"))
    if WANT_SHAPE[shape][1] > 0:
        slots.append("ok w194-%s-slot-%s-negR" % (family, op))
    return valid, owner, arity, nulls + slots


def _all_markers() -> tuple[list[str], list[str], list[str], list[str]]:
    valid: list[str] = ["ok w194-rows-registered"]
    owner: list[str] = []
    arity: list[str] = []
    adverse: list[str] = []
    for family, op, _mark, shape, blocking in ROWS:
        v, o, a, n = _markers_for(family, op, shape, blocking)
        if blocking:
            owner.extend(o)
        else:
            valid.extend(v)
        arity.extend(a)
        adverse.extend(n)
    return valid, owner, arity, adverse


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class ConcEmitterFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (MUTVAR_FAMILY, MVAR_FAMILY, FORK_FAMILY, SPARK_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        for path, fam in ((MUTVAR_FAMILY, "mutvar"),
                          (MVAR_FAMILY, "mvar"),
                          (FORK_FAMILY, "fork"),
                          (SPARK_FAMILY, "spark")):
            text = path.read_text(encoding="utf-8")
            for needle in (
                    "private static IllegalArgumentException refuseArity(",
                    "private static IllegalArgumentException refuseNullSlots(",
                    "private static IllegalArgumentException refuseSlot(",
                    "private static void checkSlots(String op, int[] a, int[] r)",
                    "private static Primops.Emitter checked(",
                    "MAX_LOCAL",
                    '"%s "' % fam):
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))

    def test_registrations_checked(self) -> None:
        mutvar = MUTVAR_FAMILY.read_text(encoding="utf-8")
        for op, shape in (("newMutVar#", (1, 1)), ("readMutVar#", (1, 1)),
                          ("writeMutVar#", (2, 0)), ("casMutVar#", (3, 2)),
                          ("reallyUnsafePtrEquality#", (2, 1)),
                          ("atomicSwapMutVar#", (2, 1)),
                          ("atomicModifyMutVar2#", (2, 2)),
                          ("atomicModifyMutVar_#", (2, 2))):
            self.assertIn('checked("%s", %d, %d,' % (op, shape[0], shape[1]),
                          mutvar, "mutvar row unwrapped: " + op)
        mvar = MVAR_FAMILY.read_text(encoding="utf-8")
        for op, shape in (("newMVar#", (0, 1)), ("tryTakeMVar#", (1, 2)),
                          ("tryPutMVar#", (2, 1)), ("tryReadMVar#", (1, 2)),
                          ("isEmptyMVar#", (1, 1)), ("takeMVar#", (1, 1)),
                          ("putMVar#", (2, 0)), ("readMVar#", (1, 1))):
            self.assertIn('checked("%s", %d, %d,' % (op, shape[0], shape[1]),
                          mvar, "mvar row unwrapped: " + op)
        self.assertIn("blocking MVar primop must be emitted by Codegen",
                      mvar, "mvar owner message changed")
        self.assertIn("return HANDLERS.keySet();", mvar,
                      "mvar codegenOwned contract changed")
        fork = FORK_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("fork#", 1, 1,', fork,
                      "fork row unwrapped: fork#")
        self.assertIn('checked("forkOn#", 2, 1,', fork,
                      "fork row unwrapped: forkOn#")
        spark = SPARK_FAMILY.read_text(encoding="utf-8")
        for op, shape in (("par#", (1, 1)), ("spark#", (1, 1)),
                          ("getSpark#", (0, 2)), ("numSparks#", (0, 1))):
            self.assertIn('checked("%s", %d, %d,' % (op, shape[0], shape[1]),
                          spark, "spark row unwrapped: " + op)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (MUTVAR_FAMILY, MVAR_FAMILY, FORK_FAMILY, SPARK_FAMILY):
            code = _code_without_comments(path).lower()
            for token in ("w194", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, full-guard?, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (MUTVAR_FAMILY, "MutVarFamily.java", False, _pre_fix_guarded, (
        "NOT OK w194-mutvar-null-casMutVar#-a",
        "NOT OK w194-mutvar-slot-casMutVar#-neg0",
        "NOT OK w194-mutvar-slot-casMutVar#-negR",
        "NOT OK w194-mutvar-slot-casMutVar#-bigN"), (
        "ok w194-mutvar-arity-casMutVar#-2x2",)),
    (MVAR_FAMILY, "MVarFamily.java", False, _pre_fix_guarded, (
        "NOT OK w194-mvar-null-tryTakeMVar#-a",
        "NOT OK w194-mvar-slot-tryTakeMVar#-neg0",
        "NOT OK w194-mvar-null-takeMVar#-a",
        "NOT OK w194-mvar-slot-takeMVar#-negR",
        "NOT OK w194-mvar-slot-putMVar#-neg0"), (
        "ok w194-mvar-arity-tryTakeMVar#-0x0",
        "ok w194-mvar-takeMVar#-owner",
        "ok w194-mvar-arity-takeMVar#-0x0")),
    (MVAR_FAMILY, "MVarFamily.java", True, _pre_fix_bare, (
        "NOT OK w194-mvar-arity-takeMVar#-0x0",
        "NOT OK w194-mvar-null-takeMVar#-a",
        "NOT OK w194-mvar-slot-takeMVar#-neg0",
        "NOT OK w194-mvar-arity-tryTakeMVar#-0x0"), (
        "ok w194-mvar-takeMVar#-owner",
        "ok w194-mvar-tryTakeMVar#-valid")),
    (FORK_FAMILY, "ForkFamily.java", False, _pre_fix_guarded, (
        "NOT OK w194-fork-null-forkOn#-a",
        "NOT OK w194-fork-slot-forkOn#-neg0",
        "NOT OK w194-fork-slot-forkOn#-negR"), (
        "ok w194-fork-arity-forkOn#-1x1",)),
    (SPARK_FAMILY, "SparkFamily.java", False, _pre_fix_guarded, (
        "NOT OK w194-spark-null-getSpark#-a",
        "NOT OK w194-spark-slot-getSpark#-negR",
        "NOT OK w194-spark-null-par#-a",
        "NOT OK w194-spark-slot-par#-neg0"), (
        "ok w194-spark-arity-getSpark#-0x0",)),
)


class ConcEmitterRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        for path, _filename, full, synth, _red, _green in REPLAYS:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = synth(source)
                self.assertFalse(_fix_predicate(replay, full),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(_fix_predicate(source, full),
                                "predicate must pass on the fixed source")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w194-conc-driver PASS", out)
        for path, filename, _full, synth, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(synth(source), filename)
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


class ConcEmitterPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, owner, _arity, _adverse = _all_markers()
        for marker in valid + owner:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w194-conc-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class ConcEmitterNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, _owner, arity, adverse = _all_markers()
        for marker in arity + adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w194-conc-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()

