# SPDX-License-Identifier: Apache-2.0
"""Pixel W194 offaddr-atomic/contents emitter edge-case triad.

Hardens the five ``offaddr``/``bytearray`` compiler primop families
(``OffAddrAtomicFamily``, ``OffAddrPointerFamily``,
``ByteArrayContentsFamily``, ``MutableByteArrayContentsFamily``,
``ByteArrayPointerFamily``): every plain emitter now fails closed on a
null builder/slot array, an off-arity slot array, and a negative or
past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``) slot value,
with an op-attributed ``IllegalArgumentException`` instead of a bare
``NullPointerException``, the JVM's own bounds refusal, or a silently
emitted corrupt classfile.

Pre-fix defects (one per family, all in the owned ``checked`` path):

* ``OffAddrAtomicFamily`` guarded arity only: null arrays still escaped
  as the raw ``NullPointerException`` and negative slot values were
  silently emitted (the 8-byte lane alignment, the native-span gate, and
  the pure/static/closed ownership refusals stay inside the ``Addr``
  word-atomic entries).
* ``OffAddrPointerFamily`` guarded arity only (same two failure modes);
  the 8-byte offset alignment of the byte-offset views and the F-A2
  source-scoped trusted-cell ownership refusals stay inside
  ``OffAddrPointerOps``/``Addr``.
* ``ByteArrayContentsFamily`` guarded arity only (same two failure
  modes); the frozen/pinned validation, canonical storage, owner
  lifetime, and unpinned/mutable-carrier ownership refusal stay inside
  ``ByteArrayOps.byteArrayContents``.
* ``MutableByteArrayContentsFamily`` guarded arity only (same two
  failure modes); the pinned/mutable validation, storage aliasing,
  owner lifetime, and frozen-carrier ownership refusal stay inside
  ``ByteArrayOps.mutableByteArrayContents``.
* ``ByteArrayPointerFamily`` guarded arity only (same two failure
  modes); the F-A2-BA trusted-cell contract (frozen vs mutable carrier
  resolution), the 8-byte AsAddr offset alignment, and the stale-cell
  ownership refusals stay inside ``ByteArrayPointerOps``.

Fix (owned paths only): a ``checked(op, wantArgs, wantResults)``
wrapper on every row plus a ``checkSlots`` value gate behind the
existing arity gate (precedence: null, arity, slot values, emit). The
emitter pins the exact RTS entry target per op, so the
runtime-refusal audit above stays bound to the emitted call. Valid
arities with in-bounds slots emit byte-identical bodies.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go red
  at runtime (null arrays escape raw, negative slots get silently
  emitted) while the fixed tree is green; arity legs stay green on the
  replays because the arity guard pre-existed.
* positive (+): every registered emitter (24 rows) emits its valid shape,
  the emitted class verifies clean, and the single emitted call targets
  the audited RTS entry with the frozen descriptor (the ``addr2Int#``
  coercion emits no call by design).
* negative (-): off-arity shapes, null builder/slots, negative slots, and
  past-limit slots (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``) all
  refuse with the op-attributed text, deterministically, with no emission.

Portability: the probe is pure Java compiled with
``javac -Xlint:all -Werror`` and run on the build JVM. No Haskell
compilation and no OpenSSL linkage is involved, so there is no
``-optl-lcrypto`` concern on either macOS or Linux; the
``_ghc_link_opts`` helper below still centralizes the Linux-only
``-optl-lcrypto`` flag for any future leg that links CAS/OpenSSL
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

ATOMIC_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddrAtomicFamily.java"
OFFPTR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddrPointerFamily.java"
BACONT_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ByteArrayContentsFamily.java"
MBACONT_FAMILY = (
    ROOT / "jvm/compiler/src/ghcjvm/compiler/MutableByteArrayContentsFamily.java"
)
BAPTR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ByteArrayPointerFamily.java"

# (family, op, refusal mark, kind) in probe emission order.
# kind: AREAD = (Addr)->long atomic read, AWRITE = (Addr,long)->void,
#       ACAS = (Addr,long,long)->long, ARMW = (Addr,long)->long,
#       PREF = (Addr,long)->Addr element load,
#       PAT = (Addr,long)->Addr byte-offset view,
#       PWRITE = (Addr,long,Addr)->void,
#       TOKEN = (Addr)->long bit-preserving coercion (no call),
#       PURE = (long)->Addr pure token factory,
#       BACONT/MBACONT = (Object)->Addr contents,
#       BAREAD = (Object,long)->Addr, BAWRITE = (Object,long,Addr)->void.
ROWS: tuple[tuple[str, str, str, str], ...] = (
    ("offatomic", "atomicReadWordAddr#", "read:atomic", "AREAD"),
    ("offatomic", "atomicWriteWordAddr#", "write:atomic", "AWRITE"),
    ("offatomic", "atomicCasWordAddr#", "cas:atomic", "ACAS"),
    ("offatomic", "atomicExchangeWordAddr#", "rmw:exchangeWord", "ARMW"),
    ("offatomic", "fetchAddWordAddr#", "rmw:fetchAddWord", "ARMW"),
    ("offatomic", "fetchSubWordAddr#", "rmw:fetchSubWord", "ARMW"),
    ("offatomic", "fetchAndWordAddr#", "rmw:fetchAndWord", "ARMW"),
    ("offatomic", "fetchOrWordAddr#", "rmw:fetchOrWord", "ARMW"),
    ("offatomic", "fetchXorWordAddr#", "rmw:fetchXorWord", "ARMW"),
    ("offptr", "indexAddrOffAddr#", "read:elem-addr", "PREF"),
    ("offptr", "readWord8OffAddrAsAddr#", "read:at-addr", "PAT"),
    ("offptr", "indexWord8OffAddrAsAddr#", "read:at-addr", "PAT"),
    ("offptr", "writeAddrOffAddr#", "write:writeAddrOff", "PWRITE"),
    ("offptr", "writeWord8OffAddrAsAddr#", "write:writeAddrOffAt", "PWRITE"),
    ("offptr", "addr2Int#", "coerce:addr2int", "TOKEN"),
    ("offptr", "int2Addr#", "coerce:int2addr", "PURE"),
    ("bacont", "byteArrayContents#", "byteArrayContents#", "BACONT"),
    ("mbacont", "mutableByteArrayContents#", "mutableByteArrayContents#",
     "MBACONT"),
    ("baptr", "indexAddrArray#", "indexAddrArray#", "BAREAD"),
    ("baptr", "readAddrArray#", "readAddrArray#", "BAREAD"),
    ("baptr", "indexWord8ArrayAsAddr#", "indexWord8ArrayAsAddr#", "BAREAD"),
    ("baptr", "readWord8ArrayAsAddr#", "readWord8ArrayAsAddr#", "BAREAD"),
    ("baptr", "writeAddrArray#", "writeAddrArray#", "BAWRITE"),
    ("baptr", "writeWord8ArrayAsAddr#", "writeWord8ArrayAsAddr#", "BAWRITE"),
)

WANT_SHAPE = {"AREAD": (1, 1), "AWRITE": (2, 0), "ACAS": (3, 1),
              "ARMW": (2, 1), "PREF": (2, 1), "PAT": (2, 1),
              "PWRITE": (3, 0), "TOKEN": (1, 1), "PURE": (1, 1),
              "BACONT": (1, 1), "MBACONT": (1, 1), "BAREAD": (2, 1),
              "BAWRITE": (3, 0)}

_ONE_ONE = ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1))
_TWO_ZERO = ((0, 0), (1, 0), (2, 1), (3, 1), (4, 0))
_THREE_ONE = ((0, 0), (2, 1), (3, 0), (3, 2), (4, 1))
_TWO_ONE = ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1))
_THREE_ZERO = ((0, 0), (2, 0), (4, 0), (3, 1))

BAD_SHAPES = {
    "AREAD": _ONE_ONE, "TOKEN": _ONE_ONE, "PURE": _ONE_ONE,
    "BACONT": _ONE_ONE, "MBACONT": _ONE_ONE,
    "AWRITE": _TWO_ZERO,
    "ACAS": _THREE_ONE,
    "ARMW": _TWO_ONE, "PREF": _TWO_ONE, "PAT": _TWO_ONE,
    "BAREAD": _TWO_ONE,
    "PWRITE": _THREE_ZERO, "BAWRITE": _THREE_ZERO,
}

PROBE_MAIN = "ghcjvm.compiler.W194OffAddrContentsProbe"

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

public final class W194OffAddrContentsProbe {
  private W194OffAddrContentsProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum Kind { AREAD, AWRITE, ACAS, ARMW, PREF, PAT, PWRITE,
      TOKEN, PURE, BACONT, MBACONT, BAREAD, BAWRITE }

  private record Row(String family, String op, String mark, Kind kind,
      String owner, String method, String desc, boolean isStatic) {}

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  private static final List<Row> ROWS = List.of(
      new Row("offatomic", "atomicReadWordAddr#", "read:atomic", Kind.AREAD,
          "ghcjvm/rts/Addr", "atomicReadWord", "()J", false),
      new Row("offatomic", "atomicWriteWordAddr#", "write:atomic", Kind.AWRITE,
          "ghcjvm/rts/Addr", "atomicWriteWord", "(J)V", false),
      new Row("offatomic", "atomicCasWordAddr#", "cas:atomic", Kind.ACAS,
          "ghcjvm/rts/Addr", "casWord", "(JJ)J", false),
      new Row("offatomic", "atomicExchangeWordAddr#", "rmw:exchangeWord",
          Kind.ARMW, "ghcjvm/rts/Addr", "exchangeWord", "(J)J", false),
      new Row("offatomic", "fetchAddWordAddr#", "rmw:fetchAddWord", Kind.ARMW,
          "ghcjvm/rts/Addr", "fetchAddWord", "(J)J", false),
      new Row("offatomic", "fetchSubWordAddr#", "rmw:fetchSubWord", Kind.ARMW,
          "ghcjvm/rts/Addr", "fetchSubWord", "(J)J", false),
      new Row("offatomic", "fetchAndWordAddr#", "rmw:fetchAndWord", Kind.ARMW,
          "ghcjvm/rts/Addr", "fetchAndWord", "(J)J", false),
      new Row("offatomic", "fetchOrWordAddr#", "rmw:fetchOrWord", Kind.ARMW,
          "ghcjvm/rts/Addr", "fetchOrWord", "(J)J", false),
      new Row("offatomic", "fetchXorWordAddr#", "rmw:fetchXorWord", Kind.ARMW,
          "ghcjvm/rts/Addr", "fetchXorWord", "(J)J", false),
      new Row("offptr", "indexAddrOffAddr#", "read:elem-addr", Kind.PREF,
          "ghcjvm/rts/Addr", "readAddrOff", "(J)Lghcjvm/rts/Addr;", false),
      new Row("offptr", "readWord8OffAddrAsAddr#", "read:at-addr", Kind.PAT,
          "ghcjvm/rts/OffAddrPointerOps", "readAddrOffAt",
          "(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;", true),
      new Row("offptr", "indexWord8OffAddrAsAddr#", "read:at-addr", Kind.PAT,
          "ghcjvm/rts/OffAddrPointerOps", "readAddrOffAt",
          "(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;", true),
      new Row("offptr", "writeAddrOffAddr#", "write:writeAddrOff", Kind.PWRITE,
          "ghcjvm/rts/OffAddrPointerOps", "writeAddrOff",
          "(Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V", true),
      new Row("offptr", "writeWord8OffAddrAsAddr#", "write:writeAddrOffAt",
          Kind.PWRITE, "ghcjvm/rts/OffAddrPointerOps", "writeAddrOffAt",
          "(Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V", true),
      new Row("offptr", "addr2Int#", "coerce:addr2int", Kind.TOKEN,
          "", "", "", false),
      new Row("offptr", "int2Addr#", "coerce:int2addr", Kind.PURE,
          "ghcjvm/rts/Addr", "pure", "(J)Lghcjvm/rts/Addr;", true),
      new Row("bacont", "byteArrayContents#", "byteArrayContents#",
          Kind.BACONT, "ghcjvm/rts/ByteArrayOps", "byteArrayContents",
          "(Ljava/lang/Object;)Lghcjvm/rts/Addr;", true),
      new Row("mbacont", "mutableByteArrayContents#",
          "mutableByteArrayContents#", Kind.MBACONT,
          "ghcjvm/rts/ByteArrayOps", "mutableByteArrayContents",
          "(Ljava/lang/Object;)Lghcjvm/rts/Addr;", true),
      new Row("baptr", "indexAddrArray#", "indexAddrArray#", Kind.BAREAD,
          "ghcjvm/rts/ByteArrayPointerOps", "indexAddrArray",
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", true),
      new Row("baptr", "readAddrArray#", "readAddrArray#", Kind.BAREAD,
          "ghcjvm/rts/ByteArrayPointerOps", "readAddrArray",
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", true),
      new Row("baptr", "indexWord8ArrayAsAddr#", "indexWord8ArrayAsAddr#",
          Kind.BAREAD, "ghcjvm/rts/ByteArrayPointerOps",
          "indexWord8ArrayAsAddr",
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", true),
      new Row("baptr", "readWord8ArrayAsAddr#", "readWord8ArrayAsAddr#",
          Kind.BAREAD, "ghcjvm/rts/ByteArrayPointerOps",
          "readWord8ArrayAsAddr",
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", true),
      new Row("baptr", "writeAddrArray#", "writeAddrArray#", Kind.BAWRITE,
          "ghcjvm/rts/ByteArrayPointerOps", "writeAddrArray",
          "(Ljava/lang/Object;JLghcjvm/rts/Addr;)V", true),
      new Row("baptr", "writeWord8ArrayAsAddr#", "writeWord8ArrayAsAddr#",
          Kind.BAWRITE, "ghcjvm/rts/ByteArrayPointerOps",
          "writeWord8ArrayAsAddr",
          "(Ljava/lang/Object;JLghcjvm/rts/Addr;)V", true));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "offatomic" -> new OffAddrAtomicFamily().emitters().get(row.op());
      case "offptr" -> new OffAddrPointerFamily().emitters().get(row.op());
      case "bacont" -> new ByteArrayContentsFamily().emitters().get(row.op());
      case "mbacont" ->
          new MutableByteArrayContentsFamily().emitters().get(row.op());
      default -> new ByteArrayPointerFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] argsFor(Kind kind) {
    return switch (kind) {
      case AREAD, TOKEN, PURE, BACONT, MBACONT -> new int[] {0};
      case AWRITE, ARMW, PREF, PAT, BAREAD -> new int[] {0, 1};
      case ACAS, PWRITE, BAWRITE -> new int[] {0, 1, 3};
    };
  }

  private static int[] resultsFor(Kind kind) {
    return switch (kind) {
      case AWRITE, PWRITE, BAWRITE -> new int[0];
      case BACONT, MBACONT -> new int[] {1};
      case AREAD, TOKEN, PURE -> new int[] {2};
      case ARMW, PREF, PAT, BAREAD -> new int[] {3};
      case ACAS -> new int[] {5};
    };
  }

  private static MethodTypeDesc methodFor(Kind kind) {
    return switch (kind) {
      case AREAD, TOKEN -> MethodTypeDesc.of(ConstantDescs.CD_long, CD_ADDR);
      case AWRITE -> MethodTypeDesc.of(ConstantDescs.CD_void, CD_ADDR,
          ConstantDescs.CD_long);
      case ACAS -> MethodTypeDesc.of(ConstantDescs.CD_long, CD_ADDR,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
      case ARMW -> MethodTypeDesc.of(ConstantDescs.CD_long, CD_ADDR,
          ConstantDescs.CD_long);
      case PREF, PAT -> MethodTypeDesc.of(CD_ADDR, CD_ADDR,
          ConstantDescs.CD_long);
      case PWRITE -> MethodTypeDesc.of(ConstantDescs.CD_void, CD_ADDR,
          ConstantDescs.CD_long, CD_ADDR);
      case PURE -> MethodTypeDesc.of(CD_ADDR, ConstantDescs.CD_long);
      case BACONT, MBACONT -> MethodTypeDesc.of(CD_ADDR,
          ConstantDescs.CD_Object);
      case BAREAD -> MethodTypeDesc.of(CD_ADDR, ConstantDescs.CD_Object,
          ConstantDescs.CD_long);
      case BAWRITE -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long, CD_ADDR);
    };
  }

  private static String tryBuild(Primops.Emitter e, int[] a, int[] r) {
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

  private static int[][] badShapes(Kind kind) {
    return switch (kind) {
      case AREAD, TOKEN, PURE, BACONT, MBACONT ->
          new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 1}};
      case AWRITE -> new int[][] {{0, 0}, {1, 0}, {2, 1}, {3, 1}, {4, 0}};
      case ACAS -> new int[][] {{0, 0}, {2, 1}, {3, 0}, {3, 2}, {4, 1}};
      case ARMW, PREF, PAT, BAREAD ->
          new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
      case PWRITE, BAWRITE ->
          new int[][] {{0, 0}, {2, 0}, {4, 0}, {3, 1}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static byte[] validBytes(Row row) {
    ClassDesc cd = ClassDesc.of("w194.Valid");
    MethodTypeDesc mt = methodFor(row.kind());
    String name = "bridge" + row.op().replace("#", "");
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        name, mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, argsFor(row.kind()), resultsFor(row.kind()));
          switch (row.kind()) {
            case AREAD, ACAS, ARMW, TOKEN -> {
              cb.lload(resultsFor(row.kind())[0]);
              cb.lreturn();
            }
            case PREF, PAT, PURE, BACONT, MBACONT, BAREAD -> {
              cb.aload(resultsFor(row.kind())[0]);
              cb.areturn();
            }
            case AWRITE, PWRITE, BAWRITE -> cb.return_();
          }
        }));
  }

  private static void validLegs(Row row) {
    String stem = "w194-" + row.family() + "-" + row.op();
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
          .toList();
    } catch (Throwable t) {
      check(stem + "-target", false, "parse threw " + t);
      return;
    }
    if (row.kind() == Kind.TOKEN) {
      check(stem + "-target", calls.isEmpty(), "calls=" + calls.size());
      return;
    }
    List<InvokeInstruction> mine = calls.stream()
        .filter(i -> i.method().owner().asInternalName().equals(row.owner()))
        .filter(i -> i.method().name().stringValue().equals(row.method()))
        .toList();
    Opcode want = row.isStatic() ? Opcode.INVOKESTATIC : Opcode.INVOKEVIRTUAL;
    check(stem + "-target", mine.size() == 1 && mine.get(0).opcode() == want
        && mine.get(0).method().type().stringValue().equals(row.desc()),
        "calls=" + mine.size());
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
      expectRefusal("w194-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, a, r),
          row.mark(), "arity");
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w194-" + row.family() + "-null-" + row.op() + "-";
    expectRefusal(stem + "cb",
        tryDirect(e, null, argsFor(row.kind()), resultsFor(row.kind())),
        row.mark(), "arity");
    expectRefusal(stem + "a",
        tryDirect(e, null, null, resultsFor(row.kind())), row.mark(), "arity");
    expectRefusal(stem + "r",
        tryDirect(e, null, argsFor(row.kind()), null), row.mark(), "arity");
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w194-" + row.family() + "-slot-" + row.op() + "-";
    int[] a = argsFor(row.kind());
    int[] r = resultsFor(row.kind());
    expectRefusal(stem + "neg0", tryBuild(e, withSlot(a, 0, -1), r),
        row.mark(), "slot index out of bounds");
    expectRefusal(stem + "min0",
        tryBuild(e, withSlot(a, 0, Integer.MIN_VALUE), r),
        row.mark(), "slot index out of bounds");
    expectRefusal(stem + "bigN",
        tryBuild(e, withSlot(a, a.length - 1, 65536), r),
        row.mark(), "slot index out of bounds");
    expectRefusal(stem + "maxN",
        tryBuild(e, withSlot(a, a.length - 1, Integer.MAX_VALUE), r),
        row.mark(), "slot index out of bounds");
    if (r.length > 0) {
      expectRefusal(stem + "negR", tryBuild(e, a, withSlot(r, 0, -1)),
          row.mark(), "slot index out of bounds");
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
      slotLegs(row);
    }
    check("w194-rows-registered", seen.size() == 24, "seen=" + seen.size());
    if (failures != 0) {
      System.out.println("w194-offaddr-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w194-offaddr-driver PASS");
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
    tmp = Path(tempfile.mkdtemp(prefix="w194-offaddr-"))
    (tmp / "W194OffAddrContentsProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W194OffAddrContentsProbe.java")],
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
    tmp = Path(tempfile.mkdtemp(prefix="w194-offaddr-red-"))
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
# compile; only the fail-closed behavior is removed. All five families
# guarded arity only before this slice, so the arity refusal stays green
# on the replays while the new null/slot legs go red.
FIXED_NULL_GUARD = """\
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
"""

FIXED_SLOT_CALL = "      checkSlots(op, a, r);\n"


def _fix_predicate(source: str) -> bool:
    """True when the null-guard and slot-gate calls are present."""
    return ("throw refuseNullSlots(op, wantArgs, wantResults);" in source
            and FIXED_SLOT_CALL in source
            and "private static IllegalArgumentException refuseSlot(" in source)


def _pre_fix(source: str, name: str) -> str:
    replay = source
    for span in (FIXED_NULL_GUARD, FIXED_SLOT_CALL):
        if span not in replay:
            raise AssertionError(
                "%s span changed; update the synthesis replay" % name)
        replay = replay.replace(span, "", 1)
    if _fix_predicate(replay):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _markers_for(family: str, op: str, kind: str) -> tuple[list[str], ...]:
    """(valid markers, arity markers, null markers, slot markers)."""
    valid = ["ok w194-%s-%s-valid" % (family, op),
             "ok w194-%s-%s-verify" % (family, op),
             "ok w194-%s-%s-target" % (family, op)]
    arity = ["ok w194-%s-arity-%s-%dx%d" % (family, op, na, nr)
             for na, nr in BAD_SHAPES[kind]]
    nulls = ["ok w194-%s-null-%s-%s" % (family, op, lane)
             for lane in ("cb", "a", "r")]
    slots = ["ok w194-%s-slot-%s-%s" % (family, op, attack)
             for attack in ("neg0", "min0", "bigN", "maxN")]
    if WANT_SHAPE[kind][1] > 0:
        slots.append("ok w194-%s-slot-%s-negR" % (family, op))
    return valid, arity, nulls, slots


def _all_markers() -> tuple[list[str], list[str], list[str]]:
    valid: list[str] = ["ok w194-rows-registered"]
    arity: list[str] = []
    adverse: list[str] = []
    for family, op, _mark, kind in ROWS:
        v, a, n, s = _markers_for(family, op, kind)
        valid.extend(v)
        arity.extend(a)
        adverse.extend(n + s)
    return valid, arity, adverse


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


# Exact RTS entry targets pinned per family: the alignment/ownership
# refusals named in each Note stay inside these entries, so the audit
# stays bound to the emitted call.
ATOMIC_ENTRIES = ("atomicReadWord", "atomicWriteWord", "casWord",
                  "exchangeWord", "fetchAddWord", "fetchSubWord",
                  "fetchAndWord", "fetchOrWord", "fetchXorWord")
OFFPTR_ENTRIES = ("readAddrOff", "readAddrOffAt", "writeAddrOff",
                  "writeAddrOffAt", "pure")
BAPTR_ENTRIES = ("indexAddrArray", "readAddrArray",
                 "indexWord8ArrayAsAddr", "readWord8ArrayAsAddr",
                 "writeAddrArray", "writeWord8ArrayAsAddr")

ATOMIC_DIRECT_ROWS = (("atomicReadWordAddr#", "read:atomic", 1, 1),
                      ("atomicWriteWordAddr#", "write:atomic", 2, 0),
                      ("atomicCasWordAddr#", "cas:atomic", 3, 1))

ATOMIC_RMW_ROWS = (("atomicExchangeWordAddr#", "exchangeWord"),
                   ("fetchAddWordAddr#", "fetchAddWord"),
                   ("fetchSubWordAddr#", "fetchSubWord"),
                   ("fetchAndWordAddr#", "fetchAndWord"),
                   ("fetchOrWordAddr#", "fetchOrWord"),
                   ("fetchXorWordAddr#", "fetchXorWord"))

OFFPTR_DIRECT_ROWS = (("indexAddrOffAddr#", "read:elem-addr", 2, 1),
                      ("readWord8OffAddrAsAddr#", "read:at-addr", 2, 1),
                      ("indexWord8OffAddrAsAddr#", "read:at-addr", 2, 1),
                      ("addr2Int#", "coerce:addr2int", 1, 1),
                      ("int2Addr#", "coerce:int2addr", 1, 1))

OFFPTR_WRITE_ROWS = (("writeAddrOffAddr#", "writeAddrOff"),
                     ("writeWord8OffAddrAsAddr#", "writeAddrOffAt"))


class OffAddrContentsFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (ATOMIC_FAMILY, OFFPTR_FAMILY, BACONT_FAMILY,
                     MBACONT_FAMILY, BAPTR_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        for path, fam in ((ATOMIC_FAMILY, "offaddratomic"),
                          (OFFPTR_FAMILY, "offaddrpointer"),
                          (BACONT_FAMILY, "bytecontents"),
                          (MBACONT_FAMILY, "mutablecontents"),
                          (BAPTR_FAMILY, "bytearraypointer")):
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
        atomic = ATOMIC_FAMILY.read_text(encoding="utf-8")
        for op, lane, want_args, want_results in ATOMIC_DIRECT_ROWS:
            self.assertIn('checked("%s", %d, %d,' % (lane, want_args,
                                                     want_results),
                          atomic, "offatomic lane unwrapped: " + lane)
            self.assertIn('"%s"' % op, atomic,
                          "offatomic op missing: " + op)
        for op, method in ATOMIC_RMW_ROWS:
            self.assertIn('{"%s", "%s"}' % (op, method), atomic,
                          "offatomic RMW row missing: " + op)
        self.assertIn('"rmw:" + method, 2, 1,', atomic,
                      "offatomic RMW shape changed")
        offptr = OFFPTR_FAMILY.read_text(encoding="utf-8")
        for op, lane, want_args, want_results in OFFPTR_DIRECT_ROWS:
            self.assertIn('checked("%s", %d, %d,' % (lane, want_args,
                                                     want_results),
                          offptr, "offptr lane unwrapped: " + lane)
            self.assertIn('"%s"' % op, offptr, "offptr op missing: " + op)
        for op, method in OFFPTR_WRITE_ROWS:
            self.assertIn('writeEmitter("%s")' % method, offptr,
                          "offptr write row missing: " + op)
            self.assertIn('"%s"' % op, offptr, "offptr op missing: " + op)
        self.assertIn('"write:" + method, 3, 0,', offptr,
                      "offptr write shape changed")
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
        for op in ("indexAddrArray#", "readAddrArray#",
                   "indexWord8ArrayAsAddr#", "readWord8ArrayAsAddr#",
                   "writeAddrArray#", "writeWord8ArrayAsAddr#"):
            self.assertIn('"%s"' % op, baptr,
                          "bytearraypointer op missing: " + op)

    def test_rts_targets_pinned(self) -> None:
        """Each emitter pins its audited RTS entry (alignment/ownership)."""
        atomic = ATOMIC_FAMILY.read_text(encoding="utf-8")
        for entry in ATOMIC_ENTRIES:
            self.assertIn('"%s"' % entry, atomic,
                          "offatomic entry unpinned: " + entry)
        offptr = OFFPTR_FAMILY.read_text(encoding="utf-8")
        for entry in OFFPTR_ENTRIES:
            self.assertIn('"%s"' % entry, offptr,
                          "offptr entry unpinned: " + entry)
        bacont = BACONT_FAMILY.read_text(encoding="utf-8")
        self.assertIn('"byteArrayContents"', bacont,
                      "bytecontents entry unpinned")
        mbacont = MBACONT_FAMILY.read_text(encoding="utf-8")
        self.assertIn('"mutableByteArrayContents"', mbacont,
                      "mutablecontents entry unpinned")
        baptr = BAPTR_FAMILY.read_text(encoding="utf-8")
        for entry in BAPTR_ENTRIES:
            self.assertIn('"%s"' % entry, baptr,
                          "baptr entry unpinned: " + entry)

    def test_no_benchmark_special_casing(self) -> None:
        for path in (ATOMIC_FAMILY, OFFPTR_FAMILY, BACONT_FAMILY,
                     MBACONT_FAMILY, BAPTR_FAMILY):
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


# (source path, overlay filename, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (ATOMIC_FAMILY, "OffAddrAtomicFamily.java", (
        "NOT OK w194-offatomic-null-atomicReadWordAddr#-a",
        "NOT OK w194-offatomic-slot-atomicReadWordAddr#-neg0",
        "NOT OK w194-offatomic-slot-atomicCasWordAddr#-bigN"), (
        "ok w194-offatomic-arity-atomicReadWordAddr#-0x0",)),
    (OFFPTR_FAMILY, "OffAddrPointerFamily.java", (
        "NOT OK w194-offptr-null-indexAddrOffAddr#-a",
        "NOT OK w194-offptr-slot-indexAddrOffAddr#-neg0",
        "NOT OK w194-offptr-slot-writeAddrOffAddr#-bigN"), (
        "ok w194-offptr-arity-indexAddrOffAddr#-2x2",)),
    (BACONT_FAMILY, "ByteArrayContentsFamily.java", (
        "NOT OK w194-bacont-null-byteArrayContents#-a",
        "NOT OK w194-bacont-slot-byteArrayContents#-neg0",
        "NOT OK w194-bacont-slot-byteArrayContents#-bigN"), (
        "ok w194-bacont-arity-byteArrayContents#-0x0",)),
    (MBACONT_FAMILY, "MutableByteArrayContentsFamily.java", (
        "NOT OK w194-mbacont-null-mutableByteArrayContents#-a",
        "NOT OK w194-mbacont-slot-mutableByteArrayContents#-neg0"), (
        "ok w194-mbacont-arity-mutableByteArrayContents#-1x0",)),
    (BAPTR_FAMILY, "ByteArrayPointerFamily.java", (
        "NOT OK w194-baptr-null-indexAddrArray#-a",
        "NOT OK w194-baptr-slot-indexAddrArray#-neg0",
        "NOT OK w194-baptr-slot-writeAddrArray#-bigN"), (
        "ok w194-baptr-arity-indexAddrArray#-2x2",)),
)


class OffAddrContentsRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        for path, _filename, _red, _green in REPLAYS:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = _pre_fix(source, path.name)
                self.assertFalse(_fix_predicate(replay),
                                 "predicate must fail on the pre-fix replay")
                self.assertTrue(_fix_predicate(source),
                                "predicate must pass on the fixed source")

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w194-offaddr-driver PASS", out)
        for path, filename, red_legs, green_legs in REPLAYS:
            with self.subTest(family=path.name):
                source = path.read_text(encoding="utf-8")
                proc = _overlay_out(_pre_fix(source, path.name), filename)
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


class OffAddrContentsPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _arity, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w194-offaddr-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class OffAddrContentsNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, arity, adverse = _all_markers()
        for marker in arity + adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w194-offaddr-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()
