# SPDX-License-Identifier: Apache-2.0
"""Pixel W208 offaddr/tag emitter-family edge-case triad (INV-QUAL-007).

Hardens seven compiler primop families to the exact fail-closed
null/arity/slot guard pattern of ``AddrPointerAtomicFamily`` /
``ArrayFamily``: every emitter now carries an ``Objects.requireNonNull``
body check naming the op/family, a null-slot-array normalization (``-1``,
never ``0``), a negative/past-limit (``> 0xFFFF``, JVMS ``max_locals`` is
``u2``) slot gate behind the arity gate (precedence: null, arity, slot
values, emit), and audit-probe (``null``, ``[]``, ``[]``) fail-closed
parity — an attributed ``IllegalArgumentException`` for plain emitters,
the owner ``IllegalStateException`` for the three Codegen-owned refusing
rows (``dataToTagSmall#``, ``dataToTagLarge#``, ``tagToEnum#``), which the
standalone ``CompilerFamiliesAuditCheck`` drives with exactly that shape.

Pre-fix defects (one per family, all in the owned ``checked`` path):

* ``OffAddrAtomicFamily`` / ``OffAddrFamily`` / ``OffAddrPointerFamily``
  / ``ReadWord8Family`` guarded null/arity/slots but built the guard
  without the null-hostile contract: no ``requireNonNull`` body check
  naming the op/family and no ``-1`` normalization (a null carrier could
  not alias ``0`` only by accident of gate order, and ``OffAddrFamily``
  accepted a null body at the factory, deferring a raw ``NullPointer-
  Exception`` to emission time).
* ``SizedFamily`` guarded arity only (with ``-1``): a null ``CodeBuilder``
  escaped as the raw ``NullPointerException`` inside the classfile API
  and negative or past-limit slot values were silently emitted into the
  classfile.
* ``TagFamily`` guarded null/arity with the audit passthrough but admitted
  any slot value on the exact-arity shape, so a negative local index fell
  through to the bare Codegen-owned refusal with no slot signal.
* ``TagToEnumFamily`` had no guard at all: the bare Codegen-owned lambda
  refused every malformed shape — off-arity, null arrays, negative slots —
  with the same bare ``IllegalStateException`` and no op-attributed shape
  signal, and a null slot array never produced the arity diagnostic.

Fix (owned paths only): ``Objects.requireNonNull(body, ...)`` plus a
``slotCount`` (``-1``) helper in all seven files; ``refuseBuilder``,
``MAX_LOCAL``, ``refuseSlot``, ``checkSlots`` added to ``SizedFamily``
(plain parity), ``TagFamily`` (slot gate behind the unchanged audit
passthrough), and ``TagToEnumFamily`` (new ``checked("tagToEnum#", 1, 1,
...)`` wrapper with the same audit passthrough, pins ``Spec(1, 1)``).
In the four plain families the arity comparison stays the raw ``a.length``
dereference the ``w193``/``w194`` oracles replay (their pre-fix syntheses
excise the null gate and require the raw shape back), while the arity
diagnostic itself normalizes through ``slotCount`` so any null reaching
it saws ``-1``; the preceding attributed null gate dominates on the fixed
tree, so no null can alias a zero-slot shape at either layer.
Valid arities with in-bounds slots emit byte-identical bodies (the checks
live in the host-side guard, never in the stub); ``w193``/``w194``
span pins (``throw refuseNullSlots(op, wantArgs, wantResults);``,
``checkSlots(op, a, r);``, lane labels) and the audit-check ``(null, [],
[]) -> IllegalStateException("...Codegen...")`` contract are undisturbed.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go red
  at runtime on the new legs (Sized null-builder escapes raw, negative
  slots get emitted; Tag slots fall through to the bare owner refusal;
  TagToEnum off-arity shapes lose the attributed diagnostic) while the
  fixed tree is green. The four already-guarded plain families show
  green/green at runtime (their refusal behavior was already closed) and
  are pinned by the failing-first source predicates for the new
  ``requireNonNull``/``slotCount`` markers.
* positive (+): every registered emitter (49 rows) either emits its valid
  shape (the class verifies clean and the single emitted call/field/opcode
  targets the audited entry) or — for the three Codegen-owned rows —
  refuses the exact-arity shape with the owner ``IllegalStateException``;
  the audit probe refuses closed on every row.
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

ATOMIC_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddrAtomicFamily.java"
OFF_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddrFamily.java"
OFFPTR_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddrPointerFamily.java"
READ8_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/ReadWord8Family.java"
SIZED_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/SizedFamily.java"
TAG_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/TagFamily.java"
TTE_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/TagToEnumFamily.java"

# (family, op, refusal mark, kind, target check, owner, name, desc, opcode).
# kind: AREAD/ACAS/ARMW = atomic (Object,J..)->J; AWRITE = atomic store;
#   RLONG = (Object,J)->J reads; WVOID = (Object,J,J)->V stores;
#   PREF = (Object,J)->Addr; PWRITE = (Object,J,Object)->V;
#   CGET = (Object)->J field; CPURE = (J)->Addr pure call;
#   SBIN/SCMP = (J,J)->J; SUNA = (J)->J; SQR = (J,J)->V emit-only;
#   TREF = Codegen-owned refusing row (1,1).
ROWS: tuple[tuple[str, ...], ...] = (
    ("offaddratomic", "atomicReadWordAddr#", "read:atomic", "AREAD",
     "INVOKE", "ghcjvm/rts/Addr", "atomicReadWord", "()J", "INVOKEVIRTUAL"),
    ("offaddratomic", "atomicWriteWordAddr#", "write:atomic", "AWRITE",
     "INVOKE", "ghcjvm/rts/Addr", "atomicWriteWord", "(J)V", "INVOKEVIRTUAL"),
    ("offaddratomic", "atomicCasWordAddr#", "cas:atomic", "ACAS",
     "INVOKE", "ghcjvm/rts/Addr", "casWord", "(JJ)J", "INVOKEVIRTUAL"),
    ("offaddratomic", "atomicExchangeWordAddr#", "rmw:exchangeWord", "ARMW",
     "INVOKE", "ghcjvm/rts/Addr", "exchangeWord", "(J)J", "INVOKEVIRTUAL"),
    ("offaddratomic", "fetchAddWordAddr#", "rmw:fetchAddWord", "ARMW",
     "INVOKE", "ghcjvm/rts/Addr", "fetchAddWord", "(J)J", "INVOKEVIRTUAL"),
    ("offaddratomic", "fetchSubWordAddr#", "rmw:fetchSubWord", "ARMW",
     "INVOKE", "ghcjvm/rts/Addr", "fetchSubWord", "(J)J", "INVOKEVIRTUAL"),
    ("offaddratomic", "fetchAndWordAddr#", "rmw:fetchAndWord", "ARMW",
     "INVOKE", "ghcjvm/rts/Addr", "fetchAndWord", "(J)J", "INVOKEVIRTUAL"),
    ("offaddratomic", "fetchOrWordAddr#", "rmw:fetchOrWord", "ARMW",
     "INVOKE", "ghcjvm/rts/Addr", "fetchOrWord", "(J)J", "INVOKEVIRTUAL"),
    ("offaddratomic", "fetchXorWordAddr#", "rmw:fetchXorWord", "ARMW",
     "INVOKE", "ghcjvm/rts/Addr", "fetchXorWord", "(J)J", "INVOKEVIRTUAL"),
    ("offaddr", "readInt8OffAddr#", "read:int8", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readInt8Off", "(J)B", "INVOKEVIRTUAL"),
    ("offaddr", "writeInt8OffAddr#", "write:int8", "WVOID",
     "INVOKE", "ghcjvm/rts/Addr", "writeInt8Off", "(JB)V", "INVOKEVIRTUAL"),
    ("offaddr", "readCharOffAddr#", "read:char", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readInt8Off", "(J)B", "INVOKEVIRTUAL"),
    ("offaddr", "writeCharOffAddr#", "write:int8", "WVOID",
     "INVOKE", "ghcjvm/rts/Addr", "writeInt8Off", "(JB)V", "INVOKEVIRTUAL"),
    ("offaddr", "readWord8OffAddrAsChar#", "read:char", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readInt8Off", "(J)B", "INVOKEVIRTUAL"),
    ("offaddr", "writeWord8OffAddrAsChar#", "write:int8", "WVOID",
     "INVOKE", "ghcjvm/rts/Addr", "writeInt8Off", "(JB)V", "INVOKEVIRTUAL"),
    ("offaddr", "readInt32OffAddr#", "read:wide-sign", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", "INVOKEVIRTUAL"),
    ("offaddr", "readWord32OffAddr#", "read:wide-pass", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", "INVOKEVIRTUAL"),
    ("offaddr", "writeInt32OffAddr#", "write:wide", "WVOID",
     "INVOKE", "ghcjvm/rts/Addr", "writeWideCharOff", "(JJ)V", "INVOKEVIRTUAL"),
    ("offaddr", "writeWord32OffAddr#", "write:wide", "WVOID",
     "INVOKE", "ghcjvm/rts/Addr", "writeWideCharOff", "(JJ)V", "INVOKEVIRTUAL"),
    ("offaddr", "readFloatOffAddr#", "read:wide-pass", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", "INVOKEVIRTUAL"),
    ("offaddr", "writeFloatOffAddr#", "write:wide", "WVOID",
     "INVOKE", "ghcjvm/rts/Addr", "writeWideCharOff", "(JJ)V", "INVOKEVIRTUAL"),
    ("offaddr", "indexInt8OffAddr#", "read:int8", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readInt8Off", "(J)B", "INVOKEVIRTUAL"),
    ("offaddr", "indexWord8OffAddr#", "read:char", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readInt8Off", "(J)B", "INVOKEVIRTUAL"),
    ("offaddr", "indexWord8OffAddrAsChar#", "read:char", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readInt8Off", "(J)B", "INVOKEVIRTUAL"),
    ("offaddr", "indexInt32OffAddr#", "read:wide-sign", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", "INVOKEVIRTUAL"),
    ("offaddr", "indexWord32OffAddr#", "read:wide-pass", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", "INVOKEVIRTUAL"),
    ("offaddr", "indexFloatOffAddr#", "read:wide-pass", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", "INVOKEVIRTUAL"),
    ("offaddrpointer", "indexAddrOffAddr#", "read:elem-addr", "PREF",
     "INVOKE", "ghcjvm/rts/Addr", "readAddrOff",
     "(J)Lghcjvm/rts/Addr;", "INVOKEVIRTUAL"),
    ("offaddrpointer", "writeAddrOffAddr#", "write:writeAddrOff", "PWRITE",
     "INVOKE", "ghcjvm/rts/OffAddrPointerOps", "writeAddrOff",
     "(Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V", "INVOKESTATIC"),
    ("offaddrpointer", "indexWord8OffAddrAsAddr#", "read:at-addr", "PREF",
     "INVOKE", "ghcjvm/rts/OffAddrPointerOps", "readAddrOffAt",
     "(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;", "INVOKESTATIC"),
    ("offaddrpointer", "readWord8OffAddrAsAddr#", "read:at-addr", "PREF",
     "INVOKE", "ghcjvm/rts/OffAddrPointerOps", "readAddrOffAt",
     "(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;", "INVOKESTATIC"),
    ("offaddrpointer", "writeWord8OffAddrAsAddr#", "write:writeAddrOffAt",
     "PWRITE", "INVOKE", "ghcjvm/rts/OffAddrPointerOps", "writeAddrOffAt",
     "(Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V", "INVOKESTATIC"),
    ("offaddrpointer", "addr2Int#", "coerce:addr2int", "CGET",
     "FIELD", "ghcjvm/rts/Addr", "token", "J", "GETFIELD"),
    ("offaddrpointer", "int2Addr#", "coerce:int2addr", "CPURE",
     "INVOKE", "ghcjvm/rts/Addr", "pure",
     "(J)Lghcjvm/rts/Addr;", "INVOKESTATIC"),
    ("readword8", "readWord8OffAddr#", "readWord8OffAddr#", "RLONG",
     "INVOKE", "ghcjvm/rts/Addr", "readInt8Off", "(J)B", "INVOKEVIRTUAL"),
    ("sized", "plusInt8#", "plusInt8#", "SBIN",
     "OPCODE", "", "LADD", "", ""),
    ("sized", "subWord16#", "subWord16#", "SBIN",
     "OPCODE", "", "LSUB", "", ""),
    ("sized", "negateInt32#", "negateInt32#", "SUNA",
     "OPCODE", "", "LNEG", "", ""),
    ("sized", "quotWord64#", "quotWord64#", "SBIN",
     "INVOKE", "java/lang/Long", "divideUnsigned", "(JJ)J", "INVOKESTATIC"),
    ("sized", "remInt32#", "remInt32#", "SBIN",
     "OPCODE", "", "LREM", "", ""),
    ("sized", "quotRemWord8#", "quotRemWord8#", "SQR",
     "OPCODE", "", "LDIV", "", ""),
    ("sized", "and64#", "and64#", "SBIN",
     "OPCODE", "", "LAND", "", ""),
    ("sized", "uncheckedShiftLInt8#", "uncheckedShiftLInt8#", "SBIN",
     "OPCODE", "", "LSHL", "", ""),
    ("sized", "eqWord32#", "eqWord32#", "SCMP",
     "OPCODE", "", "LCMP", "", ""),
    ("sized", "narrow8Int#", "narrow8Int#", "SUNA",
     "OPCODE", "", "LSHL", "", ""),
    ("sized", "intToInt8#", "intToInt8#", "SUNA",
     "OPCODE", "", "LSHL", "", ""),
    ("tag", "dataToTagSmall#", "dataToTagSmall#", "TREF",
     "REFUSE", "", "", "", ""),
    ("tag", "dataToTagLarge#", "dataToTagLarge#", "TREF",
     "REFUSE", "", "", "", ""),
    ("tagtoenum", "tagToEnum#", "tagToEnum#", "TREF",
     "REFUSE", "", "", "", ""),
)

WANT_SHAPE = {"AREAD": (1, 1), "AWRITE": (2, 0), "ACAS": (3, 1),
              "ARMW": (2, 1), "RLONG": (2, 1), "WVOID": (3, 0),
              "PREF": (2, 1), "PWRITE": (3, 0), "CGET": (1, 1),
              "CPURE": (1, 1), "SBIN": (2, 1), "SUNA": (1, 1),
              "SQR": (2, 2), "SCMP": (2, 1), "TREF": (1, 1)}

BAD_SHAPES = {
    "AREAD": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "AWRITE": ((0, 0), (1, 0), (2, 1), (3, 1), (4, 0)),
    "ACAS": ((0, 0), (2, 1), (3, 0), (3, 2), (4, 1)),
    "ARMW": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 0)),
    "RLONG": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 0)),
    "WVOID": ((0, 0), (1, 0), (2, 1), (3, 1), (4, 0)),
    "PREF": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 0)),
    "PWRITE": ((0, 0), (1, 0), (2, 1), (3, 1), (4, 0)),
    "CGET": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "CPURE": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "SBIN": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 0)),
    "SUNA": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
    "SQR": ((0, 0), (2, 0), (2, 1), (2, 3), (3, 2)),
    "SCMP": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 0)),
    "TREF": ((0, 0), (0, 1), (1, 0), (1, 2), (2, 1)),
}

PROBE_MAIN = "ghcjvm.compiler.W208OffAddrTagProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W208OffAddrTagProbe {
  private W208OffAddrTagProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum Kind { AREAD, AWRITE, ACAS, ARMW, RLONG, WVOID, PREF, PWRITE,
      CGET, CPURE, SBIN, SUNA, SQR, SCMP, TREF }

  private record Row(String family, String op, String mark, Kind kind,
      String check, String owner, String name, String desc, String opcode) {}

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  private static final List<Row> ROWS = List.of(
      new Row("offaddratomic", "atomicReadWordAddr#", "read:atomic",
          Kind.AREAD, "INVOKE", "ghcjvm/rts/Addr", "atomicReadWord",
          "()J", "INVOKEVIRTUAL"),
      new Row("offaddratomic", "atomicWriteWordAddr#", "write:atomic",
          Kind.AWRITE, "INVOKE", "ghcjvm/rts/Addr", "atomicWriteWord",
          "(J)V", "INVOKEVIRTUAL"),
      new Row("offaddratomic", "atomicCasWordAddr#", "cas:atomic",
          Kind.ACAS, "INVOKE", "ghcjvm/rts/Addr", "casWord",
          "(JJ)J", "INVOKEVIRTUAL"),
      new Row("offaddratomic", "atomicExchangeWordAddr#", "rmw:exchangeWord",
          Kind.ARMW, "INVOKE", "ghcjvm/rts/Addr", "exchangeWord",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddratomic", "fetchAddWordAddr#", "rmw:fetchAddWord",
          Kind.ARMW, "INVOKE", "ghcjvm/rts/Addr", "fetchAddWord",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddratomic", "fetchSubWordAddr#", "rmw:fetchSubWord",
          Kind.ARMW, "INVOKE", "ghcjvm/rts/Addr", "fetchSubWord",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddratomic", "fetchAndWordAddr#", "rmw:fetchAndWord",
          Kind.ARMW, "INVOKE", "ghcjvm/rts/Addr", "fetchAndWord",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddratomic", "fetchOrWordAddr#", "rmw:fetchOrWord",
          Kind.ARMW, "INVOKE", "ghcjvm/rts/Addr", "fetchOrWord",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddratomic", "fetchXorWordAddr#", "rmw:fetchXorWord",
          Kind.ARMW, "INVOKE", "ghcjvm/rts/Addr", "fetchXorWord",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddr", "readInt8OffAddr#", "read:int8",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readInt8Off",
          "(J)B", "INVOKEVIRTUAL"),
      new Row("offaddr", "writeInt8OffAddr#", "write:int8",
          Kind.WVOID, "INVOKE", "ghcjvm/rts/Addr", "writeInt8Off",
          "(JB)V", "INVOKEVIRTUAL"),
      new Row("offaddr", "readCharOffAddr#", "read:char",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readInt8Off",
          "(J)B", "INVOKEVIRTUAL"),
      new Row("offaddr", "writeCharOffAddr#", "write:int8",
          Kind.WVOID, "INVOKE", "ghcjvm/rts/Addr", "writeInt8Off",
          "(JB)V", "INVOKEVIRTUAL"),
      new Row("offaddr", "readWord8OffAddrAsChar#", "read:char",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readInt8Off",
          "(J)B", "INVOKEVIRTUAL"),
      new Row("offaddr", "writeWord8OffAddrAsChar#", "write:int8",
          Kind.WVOID, "INVOKE", "ghcjvm/rts/Addr", "writeInt8Off",
          "(JB)V", "INVOKEVIRTUAL"),
      new Row("offaddr", "readInt32OffAddr#", "read:wide-sign",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddr", "readWord32OffAddr#", "read:wide-pass",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddr", "writeInt32OffAddr#", "write:wide",
          Kind.WVOID, "INVOKE", "ghcjvm/rts/Addr", "writeWideCharOff",
          "(JJ)V", "INVOKEVIRTUAL"),
      new Row("offaddr", "writeWord32OffAddr#", "write:wide",
          Kind.WVOID, "INVOKE", "ghcjvm/rts/Addr", "writeWideCharOff",
          "(JJ)V", "INVOKEVIRTUAL"),
      new Row("offaddr", "readFloatOffAddr#", "read:wide-pass",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddr", "writeFloatOffAddr#", "write:wide",
          Kind.WVOID, "INVOKE", "ghcjvm/rts/Addr", "writeWideCharOff",
          "(JJ)V", "INVOKEVIRTUAL"),
      new Row("offaddr", "indexInt8OffAddr#", "read:int8",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readInt8Off",
          "(J)B", "INVOKEVIRTUAL"),
      new Row("offaddr", "indexWord8OffAddr#", "read:char",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readInt8Off",
          "(J)B", "INVOKEVIRTUAL"),
      new Row("offaddr", "indexWord8OffAddrAsChar#", "read:char",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readInt8Off",
          "(J)B", "INVOKEVIRTUAL"),
      new Row("offaddr", "indexInt32OffAddr#", "read:wide-sign",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddr", "indexWord32OffAddr#", "read:wide-pass",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddr", "indexFloatOffAddr#", "read:wide-pass",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readWideCharOff",
          "(J)J", "INVOKEVIRTUAL"),
      new Row("offaddrpointer", "indexAddrOffAddr#", "read:elem-addr",
          Kind.PREF, "INVOKE", "ghcjvm/rts/Addr", "readAddrOff",
          "(J)Lghcjvm/rts/Addr;", "INVOKEVIRTUAL"),
      new Row("offaddrpointer", "writeAddrOffAddr#", "write:writeAddrOff",
          Kind.PWRITE, "INVOKE", "ghcjvm/rts/OffAddrPointerOps",
          "writeAddrOff", "(Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V",
          "INVOKESTATIC"),
      new Row("offaddrpointer", "indexWord8OffAddrAsAddr#", "read:at-addr",
          Kind.PREF, "INVOKE", "ghcjvm/rts/OffAddrPointerOps",
          "readAddrOffAt", "(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;",
          "INVOKESTATIC"),
      new Row("offaddrpointer", "readWord8OffAddrAsAddr#", "read:at-addr",
          Kind.PREF, "INVOKE", "ghcjvm/rts/OffAddrPointerOps",
          "readAddrOffAt", "(Lghcjvm/rts/Addr;J)Lghcjvm/rts/Addr;",
          "INVOKESTATIC"),
      new Row("offaddrpointer", "writeWord8OffAddrAsAddr#",
          "write:writeAddrOffAt", Kind.PWRITE, "INVOKE",
          "ghcjvm/rts/OffAddrPointerOps", "writeAddrOffAt",
          "(Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V", "INVOKESTATIC"),
      new Row("offaddrpointer", "addr2Int#", "coerce:addr2int",
          Kind.CGET, "FIELD", "ghcjvm/rts/Addr", "token", "J", "GETFIELD"),
      new Row("offaddrpointer", "int2Addr#", "coerce:int2addr",
          Kind.CPURE, "INVOKE", "ghcjvm/rts/Addr", "pure",
          "(J)Lghcjvm/rts/Addr;", "INVOKESTATIC"),
      new Row("readword8", "readWord8OffAddr#", "readWord8OffAddr#",
          Kind.RLONG, "INVOKE", "ghcjvm/rts/Addr", "readInt8Off",
          "(J)B", "INVOKEVIRTUAL"),
      new Row("sized", "plusInt8#", "plusInt8#",
          Kind.SBIN, "OPCODE", "", "LADD", "", ""),
      new Row("sized", "subWord16#", "subWord16#",
          Kind.SBIN, "OPCODE", "", "LSUB", "", ""),
      new Row("sized", "negateInt32#", "negateInt32#",
          Kind.SUNA, "OPCODE", "", "LNEG", "", ""),
      new Row("sized", "quotWord64#", "quotWord64#",
          Kind.SBIN, "INVOKE", "java/lang/Long", "divideUnsigned",
          "(JJ)J", "INVOKESTATIC"),
      new Row("sized", "remInt32#", "remInt32#",
          Kind.SBIN, "OPCODE", "", "LREM", "", ""),
      new Row("sized", "quotRemWord8#", "quotRemWord8#",
          Kind.SQR, "OPCODE", "", "LDIV", "", ""),
      new Row("sized", "and64#", "and64#",
          Kind.SBIN, "OPCODE", "", "LAND", "", ""),
      new Row("sized", "uncheckedShiftLInt8#", "uncheckedShiftLInt8#",
          Kind.SBIN, "OPCODE", "", "LSHL", "", ""),
      new Row("sized", "eqWord32#", "eqWord32#",
          Kind.SCMP, "OPCODE", "", "LCMP", "", ""),
      new Row("sized", "narrow8Int#", "narrow8Int#",
          Kind.SUNA, "OPCODE", "", "LSHL", "", ""),
      new Row("sized", "intToInt8#", "intToInt8#",
          Kind.SUNA, "OPCODE", "", "LSHL", "", ""),
      new Row("tag", "dataToTagSmall#", "dataToTagSmall#",
          Kind.TREF, "REFUSE", "", "", "", ""),
      new Row("tag", "dataToTagLarge#", "dataToTagLarge#",
          Kind.TREF, "REFUSE", "", "", "", ""),
      new Row("tagtoenum", "tagToEnum#", "tagToEnum#",
          Kind.TREF, "REFUSE", "", "", "", ""));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "offaddratomic" -> new OffAddrAtomicFamily().emitters().get(row.op());
      case "offaddr" -> new OffAddrFamily().emitters().get(row.op());
      case "offaddrpointer" -> new OffAddrPointerFamily().emitters()
          .get(row.op());
      case "readword8" -> new ReadWord8Family().emitters().get(row.op());
      case "sized" -> new SizedFamily().emitters().get(row.op());
      case "tag" -> new TagFamily().emitters().get(row.op());
      default -> new TagToEnumFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] argsFor(Kind kind) {
    return switch (kind) {
      case AREAD, CGET, CPURE, SUNA, TREF -> new int[] {0};
      case AWRITE, ARMW, RLONG, PREF -> new int[] {0, 1};
      case PWRITE -> new int[] {0, 1, 3};
      case WVOID -> new int[] {0, 1, 3};
      case ACAS -> new int[] {0, 1, 3};
      case SBIN, SQR, SCMP -> new int[] {0, 2};
    };
  }

  private static int[] resultsFor(Kind kind) {
    return switch (kind) {
      case AREAD, CGET -> new int[] {1};
      case AWRITE, WVOID, PWRITE -> new int[0];
      case ACAS -> new int[] {5};
      case ARMW, RLONG, PREF -> new int[] {3};
      case CPURE, SUNA -> new int[] {2};
      case SBIN, SCMP -> new int[] {4};
      case SQR -> new int[] {4, 6};
      case TREF -> new int[] {3};
    };
  }

  private static MethodTypeDesc methodFor(Kind kind) {
    return switch (kind) {
      case AREAD, CGET -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object);
      case AWRITE, WVOID -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long,
          ConstantDescs.CD_long);
      case ACAS -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_long,
          ConstantDescs.CD_long);
      case ARMW, RLONG -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
      case PREF -> MethodTypeDesc.of(CD_ADDR, ConstantDescs.CD_Object,
          ConstantDescs.CD_long);
      case PWRITE -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long,
          ConstantDescs.CD_Object);
      case CPURE -> MethodTypeDesc.of(CD_ADDR, ConstantDescs.CD_long);
      case SBIN, SCMP -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
      case SUNA -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_long);
      case SQR -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
      case TREF -> MethodTypeDesc.of(ConstantDescs.CD_void,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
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
      Primops.Emitter e, CodeBuilder cb, int[] a, int[] r) {
    try {
      e.emit(cb, a, r);
      return "emitted";
    } catch (Throwable t) {
      return t.getClass().getName() + ": " + t.getMessage();
    }
  }

  private static void expectRefusal(
      String leg, String result, String mark, String... kinds) {
    boolean kindOk = false;
    for (String kind : kinds) {
      if (result.contains(kind)) {
        kindOk = true;
        break;
      }
    }
    check(leg, result.startsWith("java.lang.IllegalArgumentException:")
        && result.contains(mark) && kindOk, result);
  }

  private static void expectOwnerRefusal(String leg, String result) {
    check(leg, result.startsWith("java.lang.IllegalStateException:")
        && result.contains("Codegen"), result);
  }

  private static int[][] badShapes(Kind kind) {
    return switch (kind) {
      case AREAD, CGET, CPURE, SUNA, TREF ->
          new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 1}};
      case ARMW, RLONG, PREF, SBIN, SCMP ->
          new int[][] {{0, 0}, {0, 1}, {1, 0}, {1, 2}, {2, 0}};
      case AWRITE, WVOID, PWRITE ->
          new int[][] {{0, 0}, {1, 0}, {2, 1}, {3, 1}, {4, 0}};
      case ACAS -> new int[][] {{0, 0}, {2, 1}, {3, 0}, {3, 2}, {4, 1}};
      case SQR -> new int[][] {{0, 0}, {2, 0}, {2, 1}, {2, 3}, {3, 2}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static byte[] validBytes(Row row) {
    ClassDesc cd = ClassDesc.of("w208.Valid");
    MethodTypeDesc mt = methodFor(row.kind());
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "bridge" + row.op().replace("#", "").replace(":", "_"), mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, argsFor(row.kind()), resultsFor(row.kind()));
          switch (row.kind()) {
            case AREAD, ACAS, ARMW, RLONG, CGET, SBIN, SUNA, SCMP -> {
              cb.lload(resultsFor(row.kind())[0]);
              cb.lreturn();
            }
            case PREF, CPURE -> {
              cb.aload(resultsFor(row.kind())[0]);
              cb.areturn();
            }
            case AWRITE, WVOID, PWRITE, SQR -> cb.return_();
            case TREF -> throw new AssertionError("no valid shape");
          }
        }));
  }

  private static void checkTarget(Row row, byte[] bytes, String stem) {
    List<String> opcodes = new ArrayList<>();
    List<InvokeInstruction> invokes = new ArrayList<>();
    List<FieldInstruction> fields = new ArrayList<>();
    try {
      ClassFile.of().parse(bytes).methods().stream()
          .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
          .forEach(e -> {
            if (e instanceof Instruction i) {
              opcodes.add(i.opcode().name());
            }
            if (e instanceof InvokeInstruction invoke) {
              invokes.add(invoke);
            }
            if (e instanceof FieldInstruction field) {
              fields.add(field);
            }
          });
    } catch (Throwable t) {
      check(stem + "-target", false, "parse threw " + t);
      return;
    }
    switch (row.check()) {
      case "INVOKE" -> {
        List<InvokeInstruction> calls = invokes.stream()
            .filter(i -> i.method().owner().asInternalName()
                .equals(row.owner()))
            .filter(i -> i.method().name().stringValue().equals(row.name()))
            .toList();
        check(stem + "-target", calls.size() == 1
            && calls.get(0).opcode().name().equals(row.opcode())
            && calls.get(0).method().type().stringValue()
                .equals(row.desc()),
            "calls=" + calls.size());
      }
      case "FIELD" -> {
        List<FieldInstruction> hits = fields.stream()
            .filter(i -> i.opcode() == Opcode.GETFIELD
                && i.field().owner().asInternalName().equals(row.owner())
                && i.field().name().stringValue().equals(row.name())
                && i.field().type().stringValue().equals(row.desc()))
            .toList();
        check(stem + "-target", hits.size() == 1, "fields=" + hits.size());
      }
      case "OPCODE" ->
          check(stem + "-target", opcodes.contains(row.name()),
              "no " + row.name());
      default -> check(stem + "-target", false, "unknown check");
    }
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
    checkTarget(row, bytes, stem);
  }

  private static void ownedLegs(Row row) {
    String stem = "w208-" + row.family() + "-" + row.op();
    expectOwnerRefusal(stem + "-owned",
        tryBuild(emitter(row), argsFor(row.kind()),
            resultsFor(row.kind())));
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
    if (row.kind() == Kind.TREF) {
      expectRefusal(stem + "a",
          tryDirect(e, null, null, resultsFor(row.kind())),
          row.mark(), "arity");
      expectRefusal(stem + "r",
          tryDirect(e, null, argsFor(row.kind()), null), row.mark(), "arity");
      expectOwnerRefusal(stem + "cb-valid-shape",
          tryDirect(e, null, argsFor(row.kind()), resultsFor(row.kind())));
      return;
    }
    expectRefusal(stem + "cb",
        tryDirect(e, null, argsFor(row.kind()), resultsFor(row.kind())),
        row.mark(), "arity", "null CodeBuilder");
    expectRefusal(stem + "a",
        tryDirect(e, null, null, resultsFor(row.kind())),
        row.mark(), "arity", "null CodeBuilder");
    expectRefusal(stem + "r",
        tryDirect(e, null, argsFor(row.kind()), null),
        row.mark(), "arity", "null CodeBuilder");
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w208-" + row.family() + "-slot-" + row.op() + "-";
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

  private static void auditLeg(Row row) {
    String stem = "w208-" + row.family() + "-audit-" + row.op();
    String result = tryDirect(emitter(row), null, new int[0], new int[0]);
    if (row.kind() == Kind.TREF) {
      expectOwnerRefusal(stem, result);
    } else {
      expectRefusal(stem, result, row.mark(), "arity", "null CodeBuilder");
    }
  }

  public static void main(String[] args) {
    List<String> seen = new ArrayList<>();
    for (Row row : ROWS) {
      if (!seen.contains(row.op())) {
        seen.add(row.op());
      }
      if (row.kind() == Kind.TREF) {
        ownedLegs(row);
      } else {
        validLegs(row);
      }
      auditLeg(row);
      arityLegs(row);
      nullLegs(row);
      slotLegs(row);
    }
    check("w208-rows-registered", seen.size() == 49, "seen=" + seen.size());
    if (failures != 0) {
      System.out.println("w208-offaddr-tag-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w208-offaddr-tag-driver PASS");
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
    tmp = Path(tempfile.mkdtemp(prefix="w208-offaddr-tag-"))
    (tmp / "W208OffAddrTagProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W208OffAddrTagProbe.java")],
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
    tmp = Path(tempfile.mkdtemp(prefix="w208-offaddr-tag-red-"))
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
REQUIRE_NONNULL_ATOMIC = """\
    Objects.requireNonNull(body,
        () -> "offaddratomic ".concat(op).concat(" emitter body must not be null"));
"""

REQUIRE_NONNULL_OFF = """\
    Objects.requireNonNull(body,
        () -> "offaddr ".concat(op).concat(" emitter body must not be null"));
"""

REQUIRE_NONNULL_OFFPTR = """\
    Objects.requireNonNull(body,
        () -> "offaddrpointer " + op + " emitter body must not be null");
"""

REQUIRE_NONNULL_READ8 = """\
    Objects.requireNonNull(body,
        () -> "readword8 " + op + " emitter body must not be null");
"""

REQUIRE_NONNULL_SIZED = """\
    Objects.requireNonNull(body,
        () -> "sized " + op + " emitter body must not be null");
"""

REQUIRE_NONNULL_TAG = """\
    Objects.requireNonNull(body,
        () -> "dataToTag " + op + " emitter body must not be null");
"""

REQUIRE_NONNULL_TTE = """\
    Objects.requireNonNull(body,
        () -> "tagtoenum ".concat(op).concat(" emitter body must not be null"));
"""

SIZED_BUILDER_GUARD = """\
      if (cb == null) {
        throw refuseBuilder(op);
      }
"""

SLOT_CALL = "      checkSlots(op, a, r);\n"

TTE_CHECKED_CALL = 'out.put("tagToEnum#", checked("tagToEnum#", 1, 1, codegenOwned));'
TTE_BARE_CALL = 'out.put("tagToEnum#", codegenOwned);'


def _fix_predicate_plain(source: str, prefix: str) -> bool:
    """True when the requireNonNull + slotCount markers are present."""
    return ("Objects.requireNonNull(body," in source
            and "private static int slotCount(int[] slots)" in source
            and "slotCount(a)" in source
            and ('"%s "' % prefix) in source)


def _fix_predicate_sized(source: str) -> bool:
    return ("Objects.requireNonNull(body," in source
            and "private static int slotCount(int[] slots)" in source
            and "throw refuseBuilder(op);" in source
            and SLOT_CALL in source
            and "private static IllegalArgumentException refuseSlot(" in source)


def _fix_predicate_tag(source: str) -> bool:
    return ("Objects.requireNonNull(body," in source
            and "private static int slotCount(int[] slots)" in source
            and SLOT_CALL in source
            and "private static IllegalArgumentException refuseSlot(" in source)


def _fix_predicate_tte(source: str) -> bool:
    return ("Objects.requireNonNull(body," in source
            and TTE_CHECKED_CALL in source
            and "private static IllegalArgumentException refuseSlot(" in source)


def _pre_fix_plain(source: str, name: str, guard: str) -> str:
    """Drop the requireNonNull line and the slotCount uses (still compiles)."""
    if guard not in source:
        raise AssertionError("%s span changed; update the synthesis replay"
                             % name)
    replay = source.replace(guard, "", 1)
    replay = replay.replace("slotCount(a)", "a.length")
    replay = replay.replace("slotCount(r)", "r.length")
    if _fix_predicate_plain(replay, "offaddratomic") \
            or _fix_predicate_plain(replay, "offaddr") \
            or _fix_predicate_plain(replay, "offaddrpointer") \
            or _fix_predicate_plain(replay, "readword8"):
        raise AssertionError(
            "%s synthesis replay still passes the predicate" % name)
    return replay


def _pre_fix_sized(source: str) -> str:
    replay = source
    for span in (SIZED_BUILDER_GUARD, SLOT_CALL):
        if span not in replay:
            raise AssertionError(
                "sized span changed; update the synthesis replay")
        replay = replay.replace(span, "", 1)
    if _fix_predicate_sized(replay):
        raise AssertionError(
            "sized synthesis replay still passes the predicate")
    return replay


def _pre_fix_tag(source: str) -> str:
    if SLOT_CALL not in source:
        raise AssertionError(
            "tag span changed; update the synthesis replay")
    replay = source.replace(SLOT_CALL, "", 1)
    if _fix_predicate_tag(replay):
        raise AssertionError(
            "tag synthesis replay still passes the predicate")
    return replay


def _pre_fix_tte(source: str) -> str:
    if TTE_CHECKED_CALL not in source:
        raise AssertionError(
            "tagtoenum span changed; update the synthesis replay")
    replay = source.replace(TTE_CHECKED_CALL, TTE_BARE_CALL, 1)
    if _fix_predicate_tte(replay):
        raise AssertionError(
            "tagtoenum synthesis replay still passes the predicate")
    return replay


def _markers_for(family: str, op: str, kind: str) -> tuple[list[str], ...]:
    """(valid/owned markers, audit markers, arity markers, null markers,
    slot markers)."""
    if kind == "TREF":
        valid = ["ok w208-%s-%s-owned" % (family, op)]
    else:
        valid = ["ok w208-%s-%s-valid" % (family, op),
                 "ok w208-%s-%s-verify" % (family, op),
                 "ok w208-%s-%s-target" % (family, op)]
    audit = ["ok w208-%s-audit-%s" % (family, op)]
    arity = ["ok w208-%s-arity-%s-%dx%d" % (family, op, na, nr)
             for na, nr in BAD_SHAPES[kind]]
    if kind == "TREF":
        nulls = ["ok w208-%s-null-%s-a" % (family, op),
                 "ok w208-%s-null-%s-r" % (family, op),
                 "ok w208-%s-null-%s-cb-valid-shape" % (family, op)]
    else:
        nulls = ["ok w208-%s-null-%s-%s" % (family, op, lane)
                 for lane in ("cb", "a", "r")]
    slots = ["ok w208-%s-slot-%s-%s" % (family, op, attack)
             for attack in ("neg0", "min0", "bigN", "maxN")]
    if WANT_SHAPE[kind][1] > 0:
        slots.append("ok w208-%s-slot-%s-negR" % (family, op))
    return valid, audit, arity, nulls, slots


def _all_markers() -> tuple[list[str], list[str], list[str], list[str]]:
    valid: list[str] = ["ok w208-rows-registered"]
    audit: list[str] = []
    arity: list[str] = []
    adverse: list[str] = []
    for family, op, _mark, kind, *_rest in ROWS:
        v, au, ar, n, s = _markers_for(family, op, kind)
        valid.extend(v)
        audit.extend(au)
        arity.extend(ar)
        adverse.extend(n + s)
    return valid, audit, arity, adverse


def _family_markers(family: str) -> tuple[list[str], list[str]]:
    """(valid/owned markers, audit markers) for one family's overlay legs."""
    valid: list[str] = []
    audit: list[str] = []
    for fam, op, _mark, kind, *_rest in ROWS:
        if fam != family:
            continue
        v, au, _ar, _n, _s = _markers_for(fam, op, kind)
        valid.extend(v)
        audit.extend(au)
    return valid, audit


def _code_without_comments(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(
        line.split("//", 1)[0] for line in text.splitlines())


class OffAddrTagFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (ATOMIC_FAMILY, OFF_FAMILY, OFFPTR_FAMILY, READ8_FAMILY,
                     SIZED_FAMILY, TAG_FAMILY, TTE_FAMILY):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        for path, fam in ((ATOMIC_FAMILY, "offaddratomic"),
                          (OFF_FAMILY, "offaddr"),
                          (OFFPTR_FAMILY, "offaddrpointer"),
                          (READ8_FAMILY, "readword8"),
                          (SIZED_FAMILY, "sized"),
                          (TAG_FAMILY, "dataToTag"),
                          (TTE_FAMILY, "tagtoenum")):
            text = path.read_text(encoding="utf-8")
            for needle in (
                    "import java.util.Objects;",
                    "private static IllegalArgumentException refuseArity(",
                    "private static int slotCount(int[] slots)",
                    "private static final int MAX_LOCAL = 0xFFFF;",
                    "private static IllegalArgumentException refuseSlot(",
                    "private static void checkSlots(String op, int[] a, int[] r)",
                    "private static Primops.Emitter checked(",
                    "Objects.requireNonNull(body,",
                    '"%s "' % fam):
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))

    def test_registrations_checked(self) -> None:
        atomic = ATOMIC_FAMILY.read_text(encoding="utf-8")
        for lane, want in (("read:atomic", (1, 1)), ("write:atomic", (2, 0)),
                           ("cas:atomic", (3, 1))):
            self.assertIn('checked("%s", %d, %d,' % (lane, want[0], want[1]),
                          atomic, "offatomic lane unwrapped: " + lane)
        self.assertIn('"rmw:" + method, 2, 1,', atomic,
                      "offatomic RMW shape changed")
        off = OFF_FAMILY.read_text(encoding="utf-8")
        for lane, want in (("read:int8", (2, 1)), ("write:int8", (3, 0)),
                           ("read:wide-sign", (2, 1)),
                           ("read:wide-pass", (2, 1)),
                           ("write:wide", (3, 0)), ("read:char", (2, 1))):
            self.assertIn('checked("%s", %d, %d,' % (lane, want[0], want[1]),
                          off, "offaddr lane unwrapped: " + lane)
        offptr = OFFPTR_FAMILY.read_text(encoding="utf-8")
        for lane, want in (("read:elem-addr", (2, 1)),
                           ("read:at-addr", (2, 1)),
                           ("coerce:addr2int", (1, 1)),
                           ("coerce:int2addr", (1, 1))):
            self.assertIn('checked("%s", %d, %d,' % (lane, want[0], want[1]),
                          offptr, "offptr lane unwrapped: " + lane)
        self.assertIn('"write:" + method, 3, 0,', offptr,
                      "offptr write shape changed")
        read8 = READ8_FAMILY.read_text(encoding="utf-8")
        self.assertIn('checked("readWord8OffAddr#", 2, 1,', read8,
                      "readword8 row unwrapped")
        sized = SIZED_FAMILY.read_text(encoding="utf-8")
        for prefix in ("eq", "ne", "lt", "le", "gt", "ge"):
            self.assertIn('put(out, "%s" + type + "#"' % prefix, sized,
                          "sized row missing: " + prefix)
        tag = TAG_FAMILY.read_text(encoding="utf-8")
        for op in ("dataToTagSmall#", "dataToTagLarge#"):
            self.assertIn('checked("%s", 1, 1,' % op, tag,
                          "tag row unwrapped: " + op)
        tte = TTE_FAMILY.read_text(encoding="utf-8")
        self.assertIn(TTE_CHECKED_CALL, tte, "tagtoenum row unwrapped")

    def test_no_benchmark_special_casing(self) -> None:
        for path in (ATOMIC_FAMILY, OFF_FAMILY, OFFPTR_FAMILY, READ8_FAMILY,
                     SIZED_FAMILY, TAG_FAMILY, TTE_FAMILY):
            code = _code_without_comments(path).lower()
            for token in ("w208", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, synthesis, red NOT-OK legs,
#  legs that stay green on the replay).
REPLAYS = (
    (SIZED_FAMILY, "SizedFamily.java", _pre_fix_sized, (
        "NOT OK w208-sized-null-plusInt8#-cb",
        "NOT OK w208-sized-slot-plusInt8#-neg0",
        "NOT OK w208-sized-slot-plusInt8#-negR",
        "NOT OK w208-sized-slot-quotWord64#-bigN"), (
        "ok w208-sized-arity-plusInt8#-0x0",
        "ok w208-sized-audit-plusInt8#",)),
    (TAG_FAMILY, "TagFamily.java", _pre_fix_tag, (
        "NOT OK w208-tag-slot-dataToTagSmall#-neg0",
        "NOT OK w208-tag-slot-dataToTagLarge#-negR"), (
        "ok w208-tag-arity-dataToTagSmall#-0x0",
        "ok w208-tag-null-dataToTagSmall#-a",
        "ok w208-tag-audit-dataToTagSmall#",
        "ok w208-tag-dataToTagSmall#-owned")),
    (TTE_FAMILY, "TagToEnumFamily.java", _pre_fix_tte, (
        "NOT OK w208-tagtoenum-arity-tagToEnum#-0x0",
        "NOT OK w208-tagtoenum-slot-tagToEnum#-neg0",
        "NOT OK w208-tagtoenum-null-tagToEnum#-a"), (
        "ok w208-tagtoenum-audit-tagToEnum#",
        "ok w208-tagtoenum-tagToEnum#-owned")),
)


class OffAddrTagRegression(unittest.TestCase):
    def test_fix_predicates(self) -> None:
        """Pre-fix syntheses fail every predicate; fixed sources pass."""
        cases = (
            (ATOMIC_FAMILY, "offaddratomic", REQUIRE_NONNULL_ATOMIC),
            (OFF_FAMILY, "offaddr", REQUIRE_NONNULL_OFF),
            (OFFPTR_FAMILY, "offaddrpointer", REQUIRE_NONNULL_OFFPTR),
            (READ8_FAMILY, "readword8", REQUIRE_NONNULL_READ8),
        )
        for path, prefix, guard in cases:
            source = path.read_text(encoding="utf-8")
            with self.subTest(family=path.name):
                replay = _pre_fix_plain(source, path.name, guard)
                self.assertTrue(_fix_predicate_plain(source, prefix),
                                "predicate must pass on the fixed source")
                self.assertFalse(_fix_predicate_plain(replay, prefix),
                                 "predicate must fail on the pre-fix replay")
        with self.subTest(family="SizedFamily.java"):
            source = SIZED_FAMILY.read_text(encoding="utf-8")
            self.assertTrue(_fix_predicate_sized(source))
            self.assertFalse(_fix_predicate_sized(_pre_fix_sized(source)))
        with self.subTest(family="TagFamily.java"):
            source = TAG_FAMILY.read_text(encoding="utf-8")
            self.assertTrue(_fix_predicate_tag(source))
            self.assertFalse(_fix_predicate_tag(_pre_fix_tag(source)))
        with self.subTest(family="TagToEnumFamily.java"):
            source = TTE_FAMILY.read_text(encoding="utf-8")
            self.assertTrue(_fix_predicate_tte(source))
            self.assertFalse(_fix_predicate_tte(_pre_fix_tte(source)))

    def test_red_overlays_fail_then_green(self) -> None:
        """Pre-fix overlays go red on the new legs; the fixed tree is green."""
        out = _green_out()
        self.assertIn("w208-offaddr-tag-driver PASS", out)
        for path, filename, synth, red_legs, green_legs in REPLAYS:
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
                valid, audit = _family_markers(
                    "sized" if path is SIZED_FAMILY
                    else "tag" if path is TAG_FAMILY else "tagtoenum")
                for marker in valid + audit:
                    self.assertIn(marker, red,
                                  "valid emission moved on replay: "
                                  + marker)


class OffAddrTagPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _audit, _arity, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w208-offaddr-tag-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)

    def test_audit_probes_refuse_closed(self) -> None:
        out = _green_out()
        _valid, audit, _arity, _adverse = _all_markers()
        for marker in audit:
            self.assertIn(marker, out,
                          "audit leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w208-offaddr-tag-driver PASS", out)
        self.assertNotIn("NOT OK ", out)


class OffAddrTagNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, _audit, arity, adverse = _all_markers()
        for marker in arity + adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w208-offaddr-tag-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()


