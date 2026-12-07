# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for pixel w199-05: STM/MVar/narrow-addr-CAS parity.

Audits the ``StmFamily``, ``MVarFamily``, and ``NarrowAddrCasFamily``
primop emitters for ``concurrent`` and ``stm`` testsuite parity: every
plain emitter fails closed on a null builder/slot array, an off-arity
slot array, and a negative or past-limit (``> 0xFFFF``, JVMS
``max_locals`` is ``u2``) slot value with an op-attributed
``IllegalArgumentException``; every Codegen-owned lane keeps its exact
ownership refusal and honors the ``CompilerFamiliesAuditCheck``
``(null, [], [])`` probe with the owner ``IllegalStateException``; and
the state-token shapes stay pinned (``atomically#``/``retry#``/
``catchRetry#`` handler arities, emitter physical shapes equal live
``Primops`` Spec arities minus the elided ``State#`` lane).

Pre-fix defects (one per owned file, all in the owned guard paths):

* ``StmFamily`` gated arity only: a null carrier or slot array escaped
  as the raw ``NullPointerException`` (length dereference on ``null``)
  and a negative or past-limit slot value was silently emitted into the
  classfile far from the offending primop site.
* ``MVarFamily`` ran the null/arity/slot gates first on every lane with
  no audit-probe passthrough, so the blocking ``takeMVar#``/
  ``putMVar#``/``readMVar#`` lanes refused the registries probe
  ``(null, [], [])`` with ``IllegalArgumentException`` instead of the
  owner ``IllegalStateException`` (``CatchStmFamily``/``DelayFamily``
  parity), turning the families-audit lane's ``207``-check line red.
* ``NarrowAddrCasFamily`` refused negative slots only: a past-limit
  (``> 0xFFFF``) slot value was silently emitted.

Fix (owned paths only): a null/arity/slot gate on the STM emitters (the
``MVarFamily`` precedent, ``stm`` family prefix, precedence null,
arity, slots, emit); an audit-probe passthrough inside the shared MVar
``checked`` keyed on Codegen ownership (only ``(null, [], [])`` on a
blocking lane reaches the owner message; every other malformed shape
keeps its attributed refusal); and a ``> MAX_LOCAL`` arm on the narrow
address-CAS slot bounds under the unchanged refusal text. Valid arities
emit byte-identical bodies.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard spans excised, still
  compiling) goes red on exactly the new legs (null carriers escape raw,
  bad slots get silently emitted, the audit probe misreports as an
  arity refusal) while the fixed tree is green.
* positive (+): every plain emitter (13 rows) emits its valid shape,
  the emitted class verifies clean, the single emitted call targets
  the audited RTS entry with the frozen descriptor; every Codegen-owned
  lane refuses the exact shape and the audit probe with the owner
  message; every physical shape equals its live Spec arity minus the
  elided ``State#`` lane; and ``CompilerFamiliesAuditCheck`` prints its
  exact ``207``-check line.
* negative (-): off-arity shapes, null builders/slots, negative slots,
  and past-limit slots (``65536``, ``Integer.MAX_VALUE``/
  ``MIN_VALUE``) all refuse with the op-attributed text,
  deterministically, with no emission.

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux; classpaths use
``os.pathsep`` so the harness runs under ``nix develop --offline``
on both platforms.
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
COMP = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
TEST = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
PRIMOPS = COMP / "Primops.java"

STM_FAMILY = COMP / "StmFamily.java"
MVAR_FAMILY = COMP / "MVarFamily.java"
NARROW_FAMILY = COMP / "NarrowAddrCasFamily.java"

# Plain emitter rows: op -> (physical arg slots, physical result slots).
# State# is zero-width and elided from both arrays.
STM_ROWS = {
    "newTVar#": (1, 1),
    "readTVar#": (1, 1),
    "writeTVar#": (2, 0),
    "readTVarIO#": (1, 1),
}

MVAR_ROWS = {
    "newMVar#": (0, 1),
    "tryTakeMVar#": (1, 2),
    "tryPutMVar#": (2, 1),
    "tryReadMVar#": (1, 2),
    "isEmptyMVar#": (1, 1),
}

MVAR_BLOCKED = {
    "takeMVar#": (1, 1),
    "putMVar#": (2, 0),
    "readMVar#": (1, 1),
}

CAS_ROWS = {
    "atomicCasWord32Addr#": (3, 1),
    "atomicCasWord64Addr#": (3, 1),
    "atomicCasWord8Addr#": (3, 1),
    "atomicCasWord16Addr#": (3, 1),
}

# Codegen-owned lanes: exact-shape and audit-probe calls refuse with the
# owner IllegalStateException, never with an arity diagnostic.
OWNED_STM = ("atomically#", "retry#", "catchRetry#")

# Logical Spec arities (State# included) pinned against live Primops rows;
# every plain physical shape must equal (specArgs - 1, specResults - 1).
SPEC_PINS: tuple[tuple[str, int, int], ...] = (
    ("newTVar#", 2, 2),
    ("readTVar#", 2, 2),
    ("writeTVar#", 3, 1),
    ("readTVarIO#", 2, 2),
    ("newMVar#", 1, 2),
    ("takeMVar#", 2, 2),
    ("putMVar#", 3, 1),
    ("readMVar#", 2, 2),
    ("tryTakeMVar#", 2, 3),
    ("tryPutMVar#", 3, 2),
    ("tryReadMVar#", 2, 3),
    ("isEmptyMVar#", 2, 2),
    ("atomically#", 2, 2),
    ("retry#", 1, 2),
    ("catchRetry#", 3, 2),
    ("atomicCasWord32Addr#", 4, 2),
    ("atomicCasWord64Addr#", 4, 2),
    ("atomicCasWord8Addr#", 4, 2),
    ("atomicCasWord16Addr#", 4, 2),
)

SPEC_RE = re.compile(r'SPECS\.put\("%s", new Spec\((\d+), (\d+),')

# (family, op, shape class, bridge kind, blocking?).
# Shapes: R11=(1,1) R20=(2,0) R20F=(2,0,fiber-skipping args [0,2])
#         R01=(0,1) R12=(1,2) R21P=(2,1,args [0,2]) R31=(3,1,args [0,1,3]).
PROBE_ROWS: tuple[tuple[str, str, str, str, bool], ...] = (
    ("stm", "newTVar#", "R11", "O", False),
    ("stm", "readTVar#", "R11", "OF", False),
    ("stm", "writeTVar#", "R20F", "OFO", False),
    ("stm", "readTVarIO#", "R11", "O", False),
    ("mvar", "newMVar#", "R01", "V", False),
    ("mvar", "tryTakeMVar#", "R12", "OF", False),
    ("mvar", "tryPutMVar#", "R21P", "OFO", False),
    ("mvar", "tryReadMVar#", "R12", "OF", False),
    ("mvar", "isEmptyMVar#", "R11", "O", False),
    ("mvar", "takeMVar#", "R11", "OF", True),
    ("mvar", "putMVar#", "R20F", "OFO", True),
    ("mvar", "readMVar#", "R11", "OF", True),
    ("cas", "atomicCasWord32Addr#", "R31", "OLL", False),
    ("cas", "atomicCasWord64Addr#", "R31", "OLL", False),
    ("cas", "atomicCasWord8Addr#", "R31", "OLL", False),
    ("cas", "atomicCasWord16Addr#", "R31", "OLL", False),
)

OWNED_PROBE_ROWS: tuple[tuple[str, str], ...] = (
    ("stm", "atomically#"),
    ("stm", "retry#"),
    ("stm", "catchRetry#"),
)

WANT_SHAPE = {"R11": (1, 1), "R20": (2, 0), "R20F": (2, 0),
              "R01": (0, 1), "R12": (1, 2), "R21P": (2, 1), "R31": (3, 1)}

BAD_SHAPES = {
    "R11": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "R20": ((0, 0), (1, 0), (3, 0), (2, 1)),
    "R20F": ((0, 0), (1, 0), (3, 0), (2, 1)),
    "R01": ((0, 0), (0, 2), (1, 1)),
    "R12": ((0, 0), (1, 1), (1, 3), (0, 2), (2, 2)),
    "R21P": ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1)),
    "R31": ((0, 0), (2, 1), (3, 0), (3, 2), (4, 1)),
}

PROBE_MAIN = "ghcjvm.compiler.W199StmMvarProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.rts.Addr;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.MVar;
import ghcjvm.rts.NarrowAddrCasOps;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Stm;
import ghcjvm.rts.TVar;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W199StmMvarProbe {
  private W199StmMvarProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum SC { R11, R20, R20F, R01, R12, R21P, R31 }
  private enum BK { V, O, OF, OFO, OLL }

  private record Row(String family, String op, String mark, SC sc, BK bk,
      String owner, String method, String desc, String opcode, boolean blocking) {}

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  private static final List<Row> ROWS = List.of(
      new Row("stm", "newTVar#", "stm", SC.R11, BK.O,
          "ghcjvm/rts/Stm", "newTVar",
          "(Ljava/lang/Object;)Lghcjvm/rts/TVar;", "STATIC", false),
      new Row("stm", "readTVar#", "stm", SC.R11, BK.OF,
          "ghcjvm/rts/Stm", "readTVar",
          "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;)Ljava/lang/Object;",
          "STATIC", false),
      new Row("stm", "writeTVar#", "stm", SC.R20, BK.OFO,
          "ghcjvm/rts/Stm", "writeTVar",
          "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V",
          "STATIC", false),
      new Row("stm", "readTVarIO#", "stm", SC.R11, BK.O,
          "ghcjvm/rts/Stm", "readTVarIO",
          "(Lghcjvm/rts/TVar;)Ljava/lang/Object;", "STATIC", false),
      new Row("mvar", "newMVar#", "mvar", SC.R01, BK.V,
          "ghcjvm/rts/MVar", "<init>", "()V", "SPECIAL", false),
      new Row("mvar", "tryTakeMVar#", "mvar", SC.R12, BK.OF,
          "ghcjvm/rts/MVar", "tryTake", "(Lghcjvm/rts/Fiber;)I",
          "VIRTUAL", false),
      new Row("mvar", "tryPutMVar#", "mvar", SC.R21P, BK.OFO,
          "ghcjvm/rts/MVar", "tryPutDirect",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)J", "VIRTUAL", false),
      new Row("mvar", "tryReadMVar#", "mvar", SC.R12, BK.OF,
          "ghcjvm/rts/MVar", "tryRead", "(Lghcjvm/rts/Fiber;)I",
          "VIRTUAL", false),
      new Row("mvar", "isEmptyMVar#", "mvar", SC.R11, BK.O,
          "ghcjvm/rts/MVar", "isEmpty", "()Z", "VIRTUAL", false),
      new Row("mvar", "takeMVar#", "mvar", SC.R11, BK.OF,
          "", "", "", "", true),
      new Row("mvar", "putMVar#", "mvar", SC.R20, BK.OFO,
          "", "", "", "", true),
      new Row("mvar", "readMVar#", "mvar", SC.R11, BK.OF,
          "", "", "", "", true),
      new Row("cas", "atomicCasWord32Addr#", "narrowaddrcas", SC.R31, BK.OLL,
          "ghcjvm/rts/NarrowAddrCasOps", "casWord32",
          "(Lghcjvm/rts/Addr;JJ)J", "STATIC", false),
      new Row("cas", "atomicCasWord64Addr#", "narrowaddrcas", SC.R31, BK.OLL,
          "ghcjvm/rts/NarrowAddrCasOps", "casWord64",
          "(Lghcjvm/rts/Addr;JJ)J", "STATIC", false),
      new Row("cas", "atomicCasWord8Addr#", "narrowaddrcas", SC.R31, BK.OLL,
          "ghcjvm/rts/NarrowAddrCasOps", "casWord8",
          "(Lghcjvm/rts/Addr;JJ)J", "STATIC", false),
      new Row("cas", "atomicCasWord16Addr#", "narrowaddrcas", SC.R31, BK.OLL,
          "ghcjvm/rts/NarrowAddrCasOps", "casWord16",
          "(Lghcjvm/rts/Addr;JJ)J", "STATIC", false));

  private static final List<String> OWNED_STM = List.of(
      "atomically#", "retry#", "catchRetry#");

  private static Primops.Emitter emitter(String family, String op) {
    Primops.Emitter e = switch (family) {
      case "stm" -> new StmFamily().emitters().get(op);
      case "mvar" -> new MVarFamily().emitters().get(op);
      default -> new NarrowAddrCasFamily().emitters().get(op);
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + op);
    }
    return e;
  }

  private static Primops.Emitter emitter(Row row) {
    return emitter(row.family(), row.op());
  }

  private static int[] argsFor(SC sc) {
    return switch (sc) {
      case R11 -> new int[] {0};
      case R20 -> new int[] {0, 1};
      case R20F -> new int[] {0, 2};
      case R01 -> new int[0];
      case R12 -> new int[] {0};
      case R21P -> new int[] {0, 2};
      case R31 -> new int[] {0, 1, 3};
    };
  }

  private static int[] resultsFor(SC sc) {
    return switch (sc) {
      case R11 -> new int[] {5};
      case R20, R20F -> new int[0];
      case R01 -> new int[] {5};
      case R12 -> new int[] {5, 6};
      case R21P -> new int[] {5};
      case R31 -> new int[] {5};
    };
  }

  private static MethodTypeDesc bridgeFor(BK bk) {
    return switch (bk) {
      case V -> MethodTypeDesc.of(ConstantDescs.CD_void);
      case O -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object);
      case OF -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, CD_FIBER);
      case OFO -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, CD_FIBER, ConstantDescs.CD_Object);
      case OLL -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long,
          ConstantDescs.CD_long);
    };
  }

  private static String slotKind(Row row) {
    return row.family().equals("cas") ? "bad physical slot"
        : "slot index out of bounds";
  }

  private static String tryBuild(Primops.Emitter e, BK bk, int[] a, int[] r) {
    try {
      ClassDesc cd = ClassDesc.of("w199.Stub");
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

  private static String tryDirect(Primops.Emitter e, int[] a, int[] r) {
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

  private static void expectOwner(String leg, String result) {
    check(leg, result.startsWith("java.lang.IllegalStateException:")
        && result.contains("must be emitted by Codegen"), result);
  }

  private static void expectProbe(String leg, String result) {
    check(leg, result.startsWith("java.lang.IllegalStateException:")
        && result.contains("Codegen"), result);
  }

  private static int[][] badShapes(SC sc) {
    return switch (sc) {
      case R11 -> new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 1}};
      case R20, R20F -> new int[][] {{0, 0}, {1, 0}, {3, 0}, {2, 1}};
      case R01 -> new int[][] {{0, 0}, {0, 2}, {1, 1}};
      case R12 -> new int[][] {{0, 0}, {1, 1}, {1, 3}, {0, 2}, {2, 2}};
      case R21P -> new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
      case R31 -> new int[][] {{0, 0}, {2, 1}, {3, 0}, {3, 2}, {4, 1}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static byte[] validBytes(Row row, int seq) {
    ClassDesc cd = ClassDesc.of("w199.Valid" + seq);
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
    String stem = "w199-" + row.family() + "-" + row.op();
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
    check(stem + "-target", calls.size() == 1
        && calls.stream().allMatch(c -> c.opcode() == want)
        && calls.get(0).method().type().stringValue().equals(row.desc()),
        "calls=" + calls.size());
  }

  private static void ownerLegs(String family, String op, SC sc, BK bk) {
    String stem = "w199-" + family + "-" + op;
    Primops.Emitter e = emitter(family, op);
    expectOwner(stem + "-owner",
        tryBuild(e, bk, argsFor(sc), resultsFor(sc)));
    expectProbe(stem + "-probe", tryDirect(e, new int[0], new int[0]));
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
      expectRefusal("w199-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, row.bk(), a, r),
          row.op(), "arity");
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w199-" + row.family() + "-null-" + row.op() + "-";
    // The narrow address-CAS null-builder refusal names the null builder
    // (pinned text); the STM/MVar null-carrier refusal names the arity.
    String kind = row.family().equals("cas") ? "null CodeBuilder" : "arity";
    expectRefusal(stem + "cb",
        tryDirect(e, argsFor(row.sc()), resultsFor(row.sc())),
        row.op(), kind);
    expectRefusal(stem + "a",
        tryDirect(e, null, resultsFor(row.sc())), row.op(), kind);
    expectRefusal(stem + "r",
        tryDirect(e, argsFor(row.sc()), null), row.op(), kind);
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w199-" + row.family() + "-slot-" + row.op() + "-";
    int[] a = argsFor(row.sc());
    int[] r = resultsFor(row.sc());
    if (a.length > 0) {
      expectRefusal(stem + "neg0", tryBuild(e, row.bk(), withSlot(a, 0, -1), r),
          row.op(), slotKind(row));
      expectRefusal(stem + "min0",
          tryBuild(e, row.bk(), withSlot(a, 0, Integer.MIN_VALUE), r),
          row.op(), slotKind(row));
      expectRefusal(stem + "bigN",
          tryBuild(e, row.bk(), withSlot(a, a.length - 1, 65536), r),
          row.op(), slotKind(row));
      expectRefusal(stem + "maxN",
          tryBuild(e, row.bk(), withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
          row.op(), slotKind(row));
    }
    if (r.length > 0) {
      expectRefusal(stem + "negR", tryBuild(e, row.bk(), a, withSlot(r, 0, -1)),
          row.op(), slotKind(row));
    }
  }

  private static void positiveTVar() {
    TVar tv = Stm.newTVar("hello");
    check("positive tvar roundtrip", "hello".equals(Stm.readTVarIO(tv)),
        String.valueOf(Stm.readTVarIO(tv)));
  }

  private static void positiveMVar() {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    MVar mv = new MVar();
    check("positive fresh mvar empty", mv.isEmpty(), "");
    check("positive tryTake empty misses",
        mv.tryTake(f) == ghcjvm.rts.Abi.CONTINUE && f.w[0] == 0,
        "w0=" + f.w[0]);
    check("positive tryPut fills", mv.tryPutDirect(f, "x") == 1L, "");
    check("positive full mvar not empty", !mv.isEmpty(), "");
    check("positive tryRead observes",
        mv.tryRead(f) == ghcjvm.rts.Abi.CONTINUE && f.w[0] == 1
        && "x".equals(f.r[0]),
        "w0=" + f.w[0] + " r0=" + f.r[0]);
    check("positive tryTake drains",
        mv.tryTake(f) == ghcjvm.rts.Abi.CONTINUE && f.w[0] == 1
        && "x".equals(f.r[0]),
        "w0=" + f.w[0] + " r0=" + f.r[0]);
    check("positive drained mvar empty", mv.isEmpty(), "");
  }

  private static void positiveNarrowAddr() throws Exception {
    try (NativeSegment segment = new NativeSegment(8)) {
      segment.segment().set(java.lang.foreign.ValueLayout.JAVA_LONG, 0,
          0x1122334455667788L);
      Addr word = segment.addr(0);
      check("positive addr64 cas win",
          NarrowAddrCasOps.casWord64(word, 0x1122334455667788L,
          0x8877665544332211L) == 0x1122334455667788L, "");
      segment.setByte(0, (byte) 0x78);
      segment.setByte(1, (byte) 0x56);
      segment.setByte(2, (byte) 0x34);
      segment.setByte(3, (byte) 0x92);
      Addr address = segment.addr(0);
      check("positive addr32 cas win",
          NarrowAddrCasOps.casWord32(address, 0x1_92345678L, 0x1_FEDCBA98L)
          == 0x92345678L, "");
      check("positive addr32 cas store",
          segment.getByte(0) == (byte) 0x98, "");
      segment.setByte(1, (byte) 0xAA);
      Addr one = segment.addr(1);
      check("positive addr8 cas win",
          NarrowAddrCasOps.casWord8(one, 0xAAL, 0x55L) == 0xAAL, "");
      check("positive addr8 cas store",
          segment.getByte(1) == (byte) 0x55, "");
      segment.setShort(4, (short) 0xAAAA);
      Addr four = segment.addr(4);
      check("positive addr16 cas win",
          NarrowAddrCasOps.casWord16(four, 0xAAAAL, 0x5555L) == 0xAAAAL, "");
      check("positive addr16 cas store",
          segment.getShort(4) == (short) 0x5555, "");
    }
  }

  public static void main(String[] args) throws Exception {
    List<String> seen = new ArrayList<>();
    int seq = 0;
    for (Row row : ROWS) {
      if (!seen.contains(row.op())) {
        seen.add(row.op());
      }
      if (row.blocking()) {
        ownerLegs(row.family(), row.op(), row.sc(), row.bk());
      } else {
        validLegs(row, seq++);
      }
      arityLegs(row);
      nullLegs(row);
      slotLegs(row);
    }
    for (String op : OWNED_STM) {
      if (!seen.contains(op)) {
        seen.add(op);
      }
      SC sc = op.equals("retry#") ? SC.R11 : op.equals("catchRetry#") ? SC.R12 : SC.R20;
      BK bk = op.equals("atomically#") ? BK.OFO : op.equals("catchRetry#") ? BK.OFO : BK.OF;
      ownerLegs("stm", op, sc, bk);
    }
    positiveTVar();
    positiveMVar();
    positiveNarrowAddr();
    check("w199-rows-registered", seen.size() == 19, "seen=" + seen.size());
    if (failures != 0) {
      System.out.println("w199-stm-mvar-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w199-stm-mvar-driver PASS");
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
    """Compile the probe strict, run it, cache stdout."""
    if "out" in _GREEN_OUT:
        return _GREEN_OUT["out"]
    java = _java()
    javac = str(Path(java).parent / "javac")
    for mod in ("rts", "compiler"):
        if not (BUILD_ROOT / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
    tmp = Path(tempfile.mkdtemp(prefix="w199-stm-mvar-"))
    (tmp / "W199StmMvarProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W199StmMvarProbe.java")],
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


def _run_check(cls: str) -> str:
    """Run one repo compiler check; the triad never weakens its assertions."""
    java = _java()
    cp = os.pathsep.join(str(BUILD_ROOT / "jvm" / m)
                         for m in ("rts", "rts-test", "validator",
                                   "compiler", "compiler-test"))
    for mod in ("rts", "compiler", "compiler-test"):
        if not (BUILD_ROOT / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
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


def _overlay_out(source: str, filename: str) -> subprocess.CompletedProcess:
    """Compile one family overlay against built classes; run probe on it."""
    java = _java()
    javac = str(Path(java).parent / "javac")
    env = _env()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    tmp = Path(tempfile.mkdtemp(prefix="w199-stm-mvar-red-"))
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
         "-Xverify:all", "-Xmx1g", "-cp", full_cp, PROBE_MAIN],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)


# Exact fixed spans excised for the pre-fix replays. Each replay must still
# compile; only the fail-closed behavior is removed.
STM_NULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
"""

STM_SLOT_CALL = "      checkSlots(op, a, r);\n"

MVAR_PROBE = """\
      // Audit-probe passthrough (CatchStmFamily parity):
      // CompilerFamiliesAuditCheck.registries() drives every Codegen-owned
      // refusing emitter with (null, [], []) expecting the owner
      // IllegalStateException. Only that exact shape bypasses the gates;
      // every other shape — all non-null CodeBuilder calls and all
      // non-(0,0) null calls — refuses closed below.
      if (cb == null && HANDLERS.containsKey(op) && a != null && r != null
          && a.length == 0 && r.length == 0) {
        body.emit(cb, a, r);
        return;
      }
"""

CAS_BOUND = "if (s < 0 || s > MAX_LOCAL) {"


def _fix_predicate(source: str, family: str) -> bool:
    """True when the family's new fail-closed spans are present."""
    if family == "stm":
        return (STM_NULL_GUARD in source
                and STM_SLOT_CALL in source
                and "private static IllegalArgumentException refuseSlot("
                in source)
    if family == "mvar":
        return MVAR_PROBE in source
    return source.count(CAS_BOUND) == 2


def _pre_fix(source: str, family: str, spans: list[str]) -> str:
    replay = source
    for span in spans:
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % family)
        replay = replay.replace(span, "", 1)
    if family == "cas":
        replay = replay.replace(CAS_BOUND, "if (s < 0) {")
    if _fix_predicate(replay, family):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % family)
    return replay


def _pre_fix_stm(source: str) -> str:
    """Arity-only STM: drop the null gate and slot gate (had neither)."""
    return _pre_fix(source, "stm", [STM_NULL_GUARD, STM_SLOT_CALL])


def _pre_fix_mvar(source: str) -> str:
    """Unguarded probe path: drop the audit-probe passthrough."""
    return _pre_fix(source, "mvar", [MVAR_PROBE])


def _pre_fix_cas(source: str) -> str:
    """Negative-only bounds: drop the past-limit arm (had neither)."""
    return _pre_fix(source, "cas", [])


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class StmMvarFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (STM_FAMILY, MVAR_FAMILY, NARROW_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_stm_guards_present(self) -> None:
        text = STM_FAMILY.read_text(encoding="utf-8")
        for needle in (
                "private static IllegalArgumentException refuseArity(",
                "private static IllegalArgumentException refuseNullSlots(",
                "private static IllegalArgumentException refuseSlot(",
                "private static void checkSlots(String op, int[] a, int[] r)",
                "private static Primops.Emitter checked(",
                "MAX_LOCAL",
                '"stm "'):
            self.assertIn(needle, text, "stm missing %r" % needle)
        for op, shape in (("newTVar#", (1, 1)), ("readTVar#", (1, 1)),
                          ("writeTVar#", (2, 0)),
                          ("readTVarIO#", (1, 1))):
            self.assertIn('checked("%s", %d, %d,' % (op, shape[0], shape[1]),
                          text, "stm row unwrapped: " + op)
        # Control lanes stay unconditionally Codegen-owned (the audit probe
        # expects the owner IllegalStateException on any call shape).
        for op in OWNED_STM:
            self.assertIn('out.put("%s", stmOwned)' % op, text,
                          "stm control lane wrapped: " + op)

    def test_mvar_guards_present(self) -> None:
        text = MVAR_FAMILY.read_text(encoding="utf-8")
        for needle in (
                "private static IllegalArgumentException refuseNullSlots(",
                "Audit-probe passthrough",
                "HANDLERS.containsKey(op)"):
            self.assertIn(needle, text, "mvar missing %r" % needle)
        for op, shape in (("newMVar#", (0, 1)), ("tryTakeMVar#", (1, 2)),
                          ("tryPutMVar#", (2, 1)), ("tryReadMVar#", (1, 2)),
                          ("isEmptyMVar#", (1, 1)), ("takeMVar#", (1, 1)),
                          ("putMVar#", (2, 0)), ("readMVar#", (1, 1))):
            self.assertIn('checked("%s", %d, %d,' % (op, shape[0], shape[1]),
                          text, "mvar row unwrapped: " + op)
        self.assertIn("blocking MVar primop must be emitted by Codegen",
                      text, "mvar owner message changed")

    def test_cas_guards_present(self) -> None:
        text = NARROW_FAMILY.read_text(encoding="utf-8")
        for needle in (
                "private static IllegalArgumentException refuseArity(",
                "slots == null ? -1 : slots.length",
                "emitter null CodeBuilder",
                "emitter bad physical slot: saw ",
                "MAX_LOCAL",
                "s > MAX_LOCAL",
                'checked(row.primop(), 3, 1,'):
            self.assertIn(needle, text, "cas missing %r" % needle)
        self.assertEqual(text.count(CAS_BOUND), 2,
                         "cas past-limit arm must guard both lanes")

    def test_spec_parity(self) -> None:
        """Every physical shape is its Spec arity minus the State# lane."""
        primops = PRIMOPS.read_text(encoding="utf-8")
        physical = dict(STM_ROWS)
        physical.update(MVAR_ROWS)
        physical.update(MVAR_BLOCKED)
        physical.update(CAS_ROWS)
        for op, spec_args, spec_results in SPEC_PINS:
            found = re.search(SPEC_RE.pattern % re.escape(op), primops)
            self.assertIsNotNone(found, "no Spec row for " + op)
            self.assertEqual(int(found.group(1)), spec_args,
                             "Spec arg drift for " + op)
            self.assertEqual(int(found.group(2)), spec_results,
                             "Spec result drift for " + op)
            if op in OWNED_STM:
                # Control lanes lower through Codegen handlers, not
                # through physical slot emitters: no shape to pin.
                continue
            self.assertIn(op, physical, "no emitter row for " + op)
            want = physical[op]
            self.assertEqual(want, (spec_args - 1, spec_results - 1),
                             "physical/Spec drift for " + op)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (STM_FAMILY, MVAR_FAMILY, NARROW_FAMILY):
            code = _code_without_comments(path).lower()
            for token in ("benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, family, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (STM_FAMILY, "StmFamily.java", "stm", _pre_fix_stm, (
        "NOT OK w199-stm-null-newTVar#-cb",
        "NOT OK w199-stm-null-newTVar#-a",
        "NOT OK w199-stm-slot-readTVar#-neg0",
        "NOT OK w199-stm-slot-writeTVar#-bigN"), (
        "ok w199-stm-arity-newTVar#-0x0",
        "ok w199-mvar-takeMVar#-owner")),
    (MVAR_FAMILY, "MVarFamily.java", "mvar", _pre_fix_mvar, (
        "NOT OK w199-mvar-takeMVar#-probe",
        "NOT OK w199-mvar-putMVar#-probe",
        "NOT OK w199-mvar-readMVar#-probe"), (
        "ok w199-mvar-takeMVar#-owner",
        "ok w199-mvar-null-takeMVar#-cb",
        "ok w199-mvar-arity-tryTakeMVar#-0x0")),
    (NARROW_FAMILY, "NarrowAddrCasFamily.java", "cas", _pre_fix_cas, (
        "NOT OK w199-cas-slot-atomicCasWord32Addr#-bigN",
        "NOT OK w199-cas-slot-atomicCasWord64Addr#-maxN"), (
        "ok w199-cas-slot-atomicCasWord32Addr#-neg0",
        "ok w199-cas-arity-atomicCasWord32Addr#-0x0")),
)


class StmMvarRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        for path, _filename, family, synth, _red, _green in REPLAYS:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = synth(source)
                self.assertFalse(_fix_predicate(replay, family),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(_fix_predicate(source, family),
                                "predicate must pass on the fixed source")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w199-stm-mvar-driver PASS", out)
        for path, filename, _family, synth, red_legs, green_legs in REPLAYS:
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
                                  "pre-fix leg must stay green: %s\n%s"
                                  % (leg, red))


def _markers_for(family: str, op: str, shape: str,
                 blocking: bool) -> tuple[list[str], ...]:
    """(valid/target markers, owner/probe markers, arity markers, adverse)."""
    valid = ["ok w199-%s-%s-valid" % (family, op),
             "ok w199-%s-%s-verify" % (family, op),
             "ok w199-%s-%s-target" % (family, op)]
    owner = ["ok w199-%s-%s-owner" % (family, op),
             "ok w199-%s-%s-probe" % (family, op)]
    arity = ["ok w199-%s-arity-%s-%dx%d" % (family, op, na, nr)
             for na, nr in BAD_SHAPES[shape]]
    nulls = ["ok w199-%s-null-%s-%s" % (family, op, lane)
             for lane in ("cb", "a", "r")]
    slots: list[str] = []
    if WANT_SHAPE[shape][0] > 0:
        slots.extend("ok w199-%s-slot-%s-%s" % (family, op, attack)
                     for attack in ("neg0", "min0", "bigN", "maxN"))
    if WANT_SHAPE[shape][1] > 0:
        slots.append("ok w199-%s-slot-%s-negR" % (family, op))
    if blocking:
        return [], owner, arity, nulls + slots
    return valid, [], arity, nulls + slots


def _all_markers() -> tuple[list[str], list[str], list[str], list[str]]:
    valid: list[str] = []
    owner: list[str] = []
    arity: list[str] = []
    adverse: list[str] = []
    for family, op, shape, _bk, blocking in PROBE_ROWS:
        v, o, a, n = _markers_for(family, op, shape, blocking)
        valid.extend(v)
        owner.extend(o)
        arity.extend(a)
        adverse.extend(n)
    for _family, op in OWNED_PROBE_ROWS:
        owner.extend(["ok w199-stm-%s-owner" % op,
                      "ok w199-stm-%s-probe" % op])
    return valid, owner, arity, adverse


class StmMvarPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        """Positive (+): valid shapes emit, verify, and hit their target."""
        out = _green_out()
        valid, owner, _arity, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg failed: " + marker)
        for marker in owner:
            self.assertIn(marker, out, "owner leg failed: " + marker)
        for leg in ("positive tvar roundtrip",
                    "positive fresh mvar empty",
                    "positive tryTake empty misses",
                    "positive tryPut fills",
                    "positive full mvar not empty",
                    "positive tryRead observes",
                    "positive tryTake drains",
                    "positive drained mvar empty",
                    "positive addr64 cas win",
                    "positive addr32 cas win",
                    "positive addr32 cas store",
                    "positive addr8 cas win",
                    "positive addr8 cas store",
                    "positive addr16 cas win",
                    "positive addr16 cas store"):
            self.assertIn("ok " + leg, out,
                          "positive leg missing: " + leg)
        self.assertIn("ok w199-rows-registered", out)
        self.assertIn("w199-stm-mvar-driver PASS", out)

    def test_families_audit_check_green(self) -> None:
        """Audit-probe parity: the repo families-audit lane stays green."""
        out = _run_check("ghcjvm.compiler.CompilerFamiliesAuditCheck")
        self.assertIn("families-audit-checks 207", out)


class StmMvarNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): malformed shapes refuse fail-closed, no emission."""
        out = _green_out()
        _valid, _owner, arity, adverse = _all_markers()
        for marker in arity:
            self.assertIn(marker, out,
                          "negative arity leg missing: " + marker)
        for marker in adverse:
            self.assertIn(marker, out,
                          "negative adverse leg missing: " + marker)


if __name__ == "__main__":
    unittest.main()
