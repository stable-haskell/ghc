# SPDX-License-Identifier: Apache-2.0
"""Pixel W205 offaddr-sized/eqaddr emitter edge-case triad.

Hardens the five sized off-address compiler primop families
(``OffAddr16Family``, ``OffAddr32ByteFamily``, ``OffAddr64Family``,
``WriteWord8Family``, ``EqAddrFamily``): every plain emitter must fail
closed on a null builder/slot array, an off-arity slot array, and a
negative or past-limit (``> 0xFFFF``, JVMS ``max_locals`` is ``u2``)
slot value, with an op-attributed ``IllegalArgumentException`` instead
of a bare ``NullPointerException``, the JVM's own bounds refusal, or a
silently emitted corrupt classfile. The audit-probe shape
``(null, [], [])`` refuses with the same attributed arity diagnostic on
every row here, matching the ``ThreadFamily``/``CatchStmFamily`` probe
discipline (attributed refusal, never a raw ``NullPointerException``
or a silent admit). No sub-word width selector exists on the emission
path (widths are frozen per-lane entry targets), so no width guard
applies; the single pinned RTS entry per lane below keeps any future
width-dependent divergence bound.

Pre-fix defect (owned ``checked`` path, all five families): the guard
checked arity only, so null carriers/slots still escaped as the raw
``NullPointerException`` (a null builder with valid shapes reached the
classfile API unchecked) and negative or past-limit slot values were
silently emitted. Lane alignment, span faults, and pure/static/closed
ownership refusals stay inside the ``Addr`` entries (each row pins its
exact entry target so the audit stays bound).

Fix (owned paths only): the same ``checked(op, wantArgs, wantResults)``
wrapper plus the ``checkSlots`` value gate on every row (precedence:
null, arity, slot values, emit), the cold ``refuseNullSlots``/
``refuseSlot`` builders, and ``Objects.requireNonNull`` on the builder
op/body parameters, mirroring ``OffAddrAtomicFamily``. Valid arities
with in-bounds slots emit byte-identical bodies.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: each pre-fix synthesis (guard calls excised, still
  compiling) fails its source predicate, and the pre-fix overlays go
  red at runtime (null arrays escape raw, negative slots get silently
  emitted) while the fixed tree is green. Arity legs stay green on the
  replay (arity pre-existed); the probe-parity leg stays green on every
  replay (the exact-shape probe never reached the excised gates).
* positive (+): every registered emitter (62 rows) emits its valid
  shape, the emitted class verifies clean, the single emitted call
  targets the audited RTS entry with the frozen descriptor, and the
  pinned RTS round-trips execute (sized write/read identity, unsigned
  masking, pure-token order).
* negative (-): off-arity shapes, null builder/slots, the
  ``(null, [], [])`` audit probe, negative slots, and past-limit slots
  (``65536``, ``Integer.MAX_VALUE``/``MIN_VALUE``) all refuse with the
  op-attributed text, deterministically, with no emission; pure-token
  native stores/loads refuse inside ``Addr``.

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
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OFF16_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddr16Family.java"
OFF32B_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddr32ByteFamily.java"
OFF64_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/OffAddr64Family.java"
W8_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/WriteWord8Family.java"
EQ_FAMILY = ROOT / "jvm/compiler/src/ghcjvm/compiler/EqAddrFamily.java"

# (family, op, refusal mark, kind) in probe emission order.
# kind: R16E/R16A = (ADDR, INT) -> INT 16-bit element/byte-offset load,
#       W16E/W16A = (ADDR, INT, INT) -> void 16-bit stores,
#       R32M = (ADDR, INT) -> WORD masked 4-byte load,
#       R32S = (ADDR, INT) -> INT sign-extended 4-byte load,
#       W32 = (ADDR, INT, INT) -> void low-32 store,
#       R32W = (ADDR, INT) -> WORD wide-char element load,
#       R64E/R64A = (ADDR, INT) -> INT 64-bit element/byte-offset load,
#       W64E/W64A = (ADDR, INT, INT) -> void 64-bit stores,
#       W8 = (ADDR, INT, INT) -> void single-byte store,
#       EQC/NEC = (ADDR, ADDR) -> INT carrier-aware equality,
#       LTC/LEC/GTC/GEC = (ADDR, ADDR) -> INT unsigned order.
ROWS: tuple[tuple[str, str, str, str], ...] = (
    ("offaddr16", "readInt16OffAddr#", "read16:readInt16Off:s", "R16E"),
    ("offaddr16", "writeInt16OffAddr#", "write16:writeInt16Off", "W16E"),
    ("offaddr16", "indexInt16OffAddr#", "read16:readInt16Off:s", "R16E"),
    ("offaddr16", "readWord16OffAddr#", "read16:readInt16Off:u", "R16E"),
    ("offaddr16", "writeWord16OffAddr#", "write16:writeInt16Off", "W16E"),
    ("offaddr16", "indexWord16OffAddr#", "read16:readInt16Off:u", "R16E"),
    ("offaddr16", "readWord8OffAddrAsInt16#", "read16:readInt16OffAt:s", "R16A"),
    ("offaddr16", "writeWord8OffAddrAsInt16#", "write16:writeInt16OffAt", "W16A"),
    ("offaddr16", "indexWord8OffAddrAsInt16#", "read16:readInt16OffAt:s", "R16A"),
    ("offaddr16", "readWord8OffAddrAsWord16#", "read16:readInt16OffAt:u", "R16A"),
    ("offaddr16", "writeWord8OffAddrAsWord16#", "write16:writeInt16OffAt", "W16A"),
    ("offaddr16", "indexWord8OffAddrAsWord16#", "read16:readInt16OffAt:u", "R16A"),
    ("offaddr32byte", "readWord8OffAddrAsWideChar#", "read:mask32", "R32M"),
    ("offaddr32byte", "writeWord8OffAddrAsWideChar#", "write:low32", "W32"),
    ("offaddr32byte", "indexWord8OffAddrAsWideChar#", "read:mask32", "R32M"),
    ("offaddr32byte", "readWord8OffAddrAsInt32#", "read:sign32", "R32S"),
    ("offaddr32byte", "writeWord8OffAddrAsInt32#", "write:low32", "W32"),
    ("offaddr32byte", "indexWord8OffAddrAsInt32#", "read:sign32", "R32S"),
    ("offaddr32byte", "readWord8OffAddrAsWord32#", "read:mask32", "R32M"),
    ("offaddr32byte", "writeWord8OffAddrAsWord32#", "write:low32", "W32"),
    ("offaddr32byte", "indexWord8OffAddrAsWord32#", "read:mask32", "R32M"),
    ("offaddr32byte", "readWord8OffAddrAsFloat#", "read:mask32", "R32M"),
    ("offaddr32byte", "writeWord8OffAddrAsFloat#", "write:low32", "W32"),
    ("offaddr32byte", "indexWord8OffAddrAsFloat#", "read:mask32", "R32M"),
    ("offaddr32byte", "indexWideCharOffAddr#", "read:wide-pass", "R32W"),
    ("offaddr64", "readIntOffAddr#", "read:elem64", "R64E"),
    ("offaddr64", "writeIntOffAddr#", "write:elem64", "W64E"),
    ("offaddr64", "indexIntOffAddr#", "read:elem64", "R64E"),
    ("offaddr64", "readWordOffAddr#", "read:elem64", "R64E"),
    ("offaddr64", "writeWordOffAddr#", "write:elem64", "W64E"),
    ("offaddr64", "indexWordOffAddr#", "read:elem64", "R64E"),
    ("offaddr64", "readInt64OffAddr#", "read:elem64", "R64E"),
    ("offaddr64", "writeInt64OffAddr#", "write:elem64", "W64E"),
    ("offaddr64", "indexInt64OffAddr#", "read:elem64", "R64E"),
    ("offaddr64", "readWord64OffAddr#", "read:elem64", "R64E"),
    ("offaddr64", "writeWord64OffAddr#", "write:elem64", "W64E"),
    ("offaddr64", "indexWord64OffAddr#", "read:elem64", "R64E"),
    ("offaddr64", "readDoubleOffAddr#", "read:elem64", "R64E"),
    ("offaddr64", "writeDoubleOffAddr#", "write:elem64", "W64E"),
    ("offaddr64", "indexDoubleOffAddr#", "read:elem64", "R64E"),
    ("offaddr64", "readWord8OffAddrAsInt#", "read:at64", "R64A"),
    ("offaddr64", "writeWord8OffAddrAsInt#", "write:at64", "W64A"),
    ("offaddr64", "indexWord8OffAddrAsInt#", "read:at64", "R64A"),
    ("offaddr64", "readWord8OffAddrAsWord#", "read:at64", "R64A"),
    ("offaddr64", "writeWord8OffAddrAsWord#", "write:at64", "W64A"),
    ("offaddr64", "indexWord8OffAddrAsWord#", "read:at64", "R64A"),
    ("offaddr64", "readWord8OffAddrAsInt64#", "read:at64", "R64A"),
    ("offaddr64", "writeWord8OffAddrAsInt64#", "write:at64", "W64A"),
    ("offaddr64", "indexWord8OffAddrAsInt64#", "read:at64", "R64A"),
    ("offaddr64", "readWord8OffAddrAsWord64#", "read:at64", "R64A"),
    ("offaddr64", "writeWord8OffAddrAsWord64#", "write:at64", "W64A"),
    ("offaddr64", "indexWord8OffAddrAsWord64#", "read:at64", "R64A"),
    ("offaddr64", "readWord8OffAddrAsDouble#", "read:at64", "R64A"),
    ("offaddr64", "writeWord8OffAddrAsDouble#", "write:at64", "W64A"),
    ("offaddr64", "indexWord8OffAddrAsDouble#", "read:at64", "R64A"),
    ("writeword8", "writeWord8OffAddr#", "writeWord8OffAddr#", "W8"),
    ("eqaddr", "eqAddr#", "eqAddr#", "EQC"),
    ("eqaddr", "ltAddr#", "ltAddr#", "LTC"),
    ("eqaddr", "leAddr#", "leAddr#", "LEC"),
    ("eqaddr", "gtAddr#", "gtAddr#", "GTC"),
    ("eqaddr", "geAddr#", "geAddr#", "GEC"),
    ("eqaddr", "neAddr#", "neAddr#", "NEC"),
)

READ_KINDS = frozenset({"R16E", "R16A", "R32M", "R32S", "R32W",
                        "R64E", "R64A", "EQC", "NEC", "LTC", "LEC",
                        "GTC", "GEC"})
WRITE_KINDS = frozenset({"W16E", "W16A", "W32", "W64E", "W64A", "W8"})

WANT_SHAPE = {k: ((2, 1) if k in READ_KINDS else (3, 0))
              for k in list(READ_KINDS) + list(WRITE_KINDS)}

_READ_BAD = ((0, 0), (1, 1), (2, 0), (2, 2), (3, 1))
_WRITE_BAD = ((0, 0), (2, 0), (4, 0), (3, 1))

BAD_SHAPES = {k: (_READ_BAD if k in READ_KINDS else _WRITE_BAD)
              for k in list(READ_KINDS) + list(WRITE_KINDS)}

PROBE_MAIN = "ghcjvm.compiler.W205OffAddrSizedProbe"

HARNESS_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W205OffAddrSizedProbe {
  private W205OffAddrSizedProbe() {}

  private static int failures;

  private static void check(String leg, boolean ok, String detail) {
    if (!ok) {
      System.out.println("NOT OK " + leg + ": " + detail);
      failures++;
      return;
    }
    System.out.println("ok " + leg);
  }

  private enum Kind { R16E, W16E, R16A, W16A, R32M, R32S, W32, R32W,
      R64E, W64E, R64A, W64A, W8, EQC, NEC, LTC, LEC, GTC, GEC }

  private record Row(String family, String op, String mark, Kind kind,
      String owner, String method, String desc, boolean isStatic) {}

  private static final List<Row> ROWS = List.of(
      new Row("offaddr16", "readInt16OffAddr#", "read16:readInt16Off:s",
          Kind.R16E, "ghcjvm/rts/Addr", "readInt16Off", "(J)J", false),
      new Row("offaddr16", "writeInt16OffAddr#", "write16:writeInt16Off",
          Kind.W16E, "ghcjvm/rts/Addr", "writeInt16Off", "(JJ)V", false),
      new Row("offaddr16", "indexInt16OffAddr#", "read16:readInt16Off:s",
          Kind.R16E, "ghcjvm/rts/Addr", "readInt16Off", "(J)J", false),
      new Row("offaddr16", "readWord16OffAddr#", "read16:readInt16Off:u",
          Kind.R16E, "ghcjvm/rts/Addr", "readInt16Off", "(J)J", false),
      new Row("offaddr16", "writeWord16OffAddr#", "write16:writeInt16Off",
          Kind.W16E, "ghcjvm/rts/Addr", "writeInt16Off", "(JJ)V", false),
      new Row("offaddr16", "indexWord16OffAddr#", "read16:readInt16Off:u",
          Kind.R16E, "ghcjvm/rts/Addr", "readInt16Off", "(J)J", false),
      new Row("offaddr16", "readWord8OffAddrAsInt16#",
          "read16:readInt16OffAt:s", Kind.R16A,
          "ghcjvm/rts/Addr", "readInt16OffAt", "(J)J", false),
      new Row("offaddr16", "writeWord8OffAddrAsInt16#",
          "write16:writeInt16OffAt", Kind.W16A,
          "ghcjvm/rts/Addr", "writeInt16OffAt", "(JJ)V", false),
      new Row("offaddr16", "indexWord8OffAddrAsInt16#",
          "read16:readInt16OffAt:s", Kind.R16A,
          "ghcjvm/rts/Addr", "readInt16OffAt", "(J)J", false),
      new Row("offaddr16", "readWord8OffAddrAsWord16#",
          "read16:readInt16OffAt:u", Kind.R16A,
          "ghcjvm/rts/Addr", "readInt16OffAt", "(J)J", false),
      new Row("offaddr16", "writeWord8OffAddrAsWord16#",
          "write16:writeInt16OffAt", Kind.W16A,
          "ghcjvm/rts/Addr", "writeInt16OffAt", "(JJ)V", false),
      new Row("offaddr16", "indexWord8OffAddrAsWord16#",
          "read16:readInt16OffAt:u", Kind.R16A,
          "ghcjvm/rts/Addr", "readInt16OffAt", "(J)J", false),
      new Row("offaddr32byte", "readWord8OffAddrAsWideChar#", "read:mask32",
          Kind.R32M, "ghcjvm/rts/Addr", "readInt32OffAt", "(J)J", false),
      new Row("offaddr32byte", "writeWord8OffAddrAsWideChar#", "write:low32",
          Kind.W32, "ghcjvm/rts/Addr", "writeInt32OffAt", "(JJ)V", false),
      new Row("offaddr32byte", "indexWord8OffAddrAsWideChar#", "read:mask32",
          Kind.R32M, "ghcjvm/rts/Addr", "readInt32OffAt", "(J)J", false),
      new Row("offaddr32byte", "readWord8OffAddrAsInt32#", "read:sign32",
          Kind.R32S, "ghcjvm/rts/Addr", "readInt32OffAt", "(J)J", false),
      new Row("offaddr32byte", "writeWord8OffAddrAsInt32#", "write:low32",
          Kind.W32, "ghcjvm/rts/Addr", "writeInt32OffAt", "(JJ)V", false),
      new Row("offaddr32byte", "indexWord8OffAddrAsInt32#", "read:sign32",
          Kind.R32S, "ghcjvm/rts/Addr", "readInt32OffAt", "(J)J", false),
      new Row("offaddr32byte", "readWord8OffAddrAsWord32#", "read:mask32",
          Kind.R32M, "ghcjvm/rts/Addr", "readInt32OffAt", "(J)J", false),
      new Row("offaddr32byte", "writeWord8OffAddrAsWord32#", "write:low32",
          Kind.W32, "ghcjvm/rts/Addr", "writeInt32OffAt", "(JJ)V", false),
      new Row("offaddr32byte", "indexWord8OffAddrAsWord32#", "read:mask32",
          Kind.R32M, "ghcjvm/rts/Addr", "readInt32OffAt", "(J)J", false),
      new Row("offaddr32byte", "readWord8OffAddrAsFloat#", "read:mask32",
          Kind.R32M, "ghcjvm/rts/Addr", "readInt32OffAt", "(J)J", false),
      new Row("offaddr32byte", "writeWord8OffAddrAsFloat#", "write:low32",
          Kind.W32, "ghcjvm/rts/Addr", "writeInt32OffAt", "(JJ)V", false),
      new Row("offaddr32byte", "indexWord8OffAddrAsFloat#", "read:mask32",
          Kind.R32M, "ghcjvm/rts/Addr", "readInt32OffAt", "(J)J", false),
      new Row("offaddr32byte", "indexWideCharOffAddr#", "read:wide-pass",
          Kind.R32W, "ghcjvm/rts/Addr", "readWideCharOff", "(J)J", false),
      new Row("offaddr64", "readIntOffAddr#", "read:elem64",
          Kind.R64E, "ghcjvm/rts/Addr", "readInt64Off", "(J)J", false),
      new Row("offaddr64", "writeIntOffAddr#", "write:elem64",
          Kind.W64E, "ghcjvm/rts/Addr", "writeInt64Off", "(JJ)V", false),
      new Row("offaddr64", "indexIntOffAddr#", "read:elem64",
          Kind.R64E, "ghcjvm/rts/Addr", "readInt64Off", "(J)J", false),
      new Row("offaddr64", "readWordOffAddr#", "read:elem64",
          Kind.R64E, "ghcjvm/rts/Addr", "readInt64Off", "(J)J", false),
      new Row("offaddr64", "writeWordOffAddr#", "write:elem64",
          Kind.W64E, "ghcjvm/rts/Addr", "writeInt64Off", "(JJ)V", false),
      new Row("offaddr64", "indexWordOffAddr#", "read:elem64",
          Kind.R64E, "ghcjvm/rts/Addr", "readInt64Off", "(J)J", false),
      new Row("offaddr64", "readInt64OffAddr#", "read:elem64",
          Kind.R64E, "ghcjvm/rts/Addr", "readInt64Off", "(J)J", false),
      new Row("offaddr64", "writeInt64OffAddr#", "write:elem64",
          Kind.W64E, "ghcjvm/rts/Addr", "writeInt64Off", "(JJ)V", false),
      new Row("offaddr64", "indexInt64OffAddr#", "read:elem64",
          Kind.R64E, "ghcjvm/rts/Addr", "readInt64Off", "(J)J", false),
      new Row("offaddr64", "readWord64OffAddr#", "read:elem64",
          Kind.R64E, "ghcjvm/rts/Addr", "readInt64Off", "(J)J", false),
      new Row("offaddr64", "writeWord64OffAddr#", "write:elem64",
          Kind.W64E, "ghcjvm/rts/Addr", "writeInt64Off", "(JJ)V", false),
      new Row("offaddr64", "indexWord64OffAddr#", "read:elem64",
          Kind.R64E, "ghcjvm/rts/Addr", "readInt64Off", "(J)J", false),
      new Row("offaddr64", "readDoubleOffAddr#", "read:elem64",
          Kind.R64E, "ghcjvm/rts/Addr", "readInt64Off", "(J)J", false),
      new Row("offaddr64", "writeDoubleOffAddr#", "write:elem64",
          Kind.W64E, "ghcjvm/rts/Addr", "writeInt64Off", "(JJ)V", false),
      new Row("offaddr64", "indexDoubleOffAddr#", "read:elem64",
          Kind.R64E, "ghcjvm/rts/Addr", "readInt64Off", "(J)J", false),
      new Row("offaddr64", "readWord8OffAddrAsInt#", "read:at64",
          Kind.R64A, "ghcjvm/rts/Addr", "readInt64OffAt", "(J)J", false),
      new Row("offaddr64", "writeWord8OffAddrAsInt#", "write:at64",
          Kind.W64A, "ghcjvm/rts/Addr", "writeInt64OffAt", "(JJ)V", false),
      new Row("offaddr64", "indexWord8OffAddrAsInt#", "read:at64",
          Kind.R64A, "ghcjvm/rts/Addr", "readInt64OffAt", "(J)J", false),
      new Row("offaddr64", "readWord8OffAddrAsWord#", "read:at64",
          Kind.R64A, "ghcjvm/rts/Addr", "readInt64OffAt", "(J)J", false),
      new Row("offaddr64", "writeWord8OffAddrAsWord#", "write:at64",
          Kind.W64A, "ghcjvm/rts/Addr", "writeInt64OffAt", "(JJ)V", false),
      new Row("offaddr64", "indexWord8OffAddrAsWord#", "read:at64",
          Kind.R64A, "ghcjvm/rts/Addr", "readInt64OffAt", "(J)J", false),
      new Row("offaddr64", "readWord8OffAddrAsInt64#", "read:at64",
          Kind.R64A, "ghcjvm/rts/Addr", "readInt64OffAt", "(J)J", false),
      new Row("offaddr64", "writeWord8OffAddrAsInt64#", "write:at64",
          Kind.W64A, "ghcjvm/rts/Addr", "writeInt64OffAt", "(JJ)V", false),
      new Row("offaddr64", "indexWord8OffAddrAsInt64#", "read:at64",
          Kind.R64A, "ghcjvm/rts/Addr", "readInt64OffAt", "(J)J", false),
      new Row("offaddr64", "readWord8OffAddrAsWord64#", "read:at64",
          Kind.R64A, "ghcjvm/rts/Addr", "readInt64OffAt", "(J)J", false),
      new Row("offaddr64", "writeWord8OffAddrAsWord64#", "write:at64",
          Kind.W64A, "ghcjvm/rts/Addr", "writeInt64OffAt", "(JJ)V", false),
      new Row("offaddr64", "indexWord8OffAddrAsWord64#", "read:at64",
          Kind.R64A, "ghcjvm/rts/Addr", "readInt64OffAt", "(J)J", false),
      new Row("offaddr64", "readWord8OffAddrAsDouble#", "read:at64",
          Kind.R64A, "ghcjvm/rts/Addr", "readInt64OffAt", "(J)J", false),
      new Row("offaddr64", "writeWord8OffAddrAsDouble#", "write:at64",
          Kind.W64A, "ghcjvm/rts/Addr", "writeInt64OffAt", "(JJ)V", false),
      new Row("offaddr64", "indexWord8OffAddrAsDouble#", "read:at64",
          Kind.R64A, "ghcjvm/rts/Addr", "readInt64OffAt", "(J)J", false),
      new Row("writeword8", "writeWord8OffAddr#", "writeWord8OffAddr#",
          Kind.W8, "ghcjvm/rts/Addr", "writeInt8Off", "(JB)V", false),
      new Row("eqaddr", "eqAddr#", "eqAddr#",
          Kind.EQC, "ghcjvm/rts/Addr", "eqCarrier",
          "(Ljava/lang/Object;Ljava/lang/Object;)Z", true),
      new Row("eqaddr", "ltAddr#", "ltAddr#",
          Kind.LTC, "ghcjvm/rts/Addr", "lt",
          "(Lghcjvm/rts/Addr;)Z", false),
      new Row("eqaddr", "leAddr#", "leAddr#",
          Kind.LEC, "ghcjvm/rts/Addr", "le",
          "(Lghcjvm/rts/Addr;)Z", false),
      new Row("eqaddr", "gtAddr#", "gtAddr#",
          Kind.GTC, "ghcjvm/rts/Addr", "gt",
          "(Lghcjvm/rts/Addr;)Z", false),
      new Row("eqaddr", "geAddr#", "geAddr#",
          Kind.GEC, "ghcjvm/rts/Addr", "ge",
          "(Lghcjvm/rts/Addr;)Z", false),
      new Row("eqaddr", "neAddr#", "neAddr#",
          Kind.NEC, "ghcjvm/rts/Addr", "eqCarrier",
          "(Ljava/lang/Object;Ljava/lang/Object;)Z", true));

  private static Primops.Emitter emitter(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "offaddr16" -> new OffAddr16Family().emitters().get(row.op());
      case "offaddr32byte" -> new OffAddr32ByteFamily().emitters().get(row.op());
      case "offaddr64" -> new OffAddr64Family().emitters().get(row.op());
      case "writeword8" -> new WriteWord8Family().emitters().get(row.op());
      default -> new EqAddrFamily().emitters().get(row.op());
    };
    if (e == null) {
      throw new AssertionError("missing emitter " + row.op());
    }
    return e;
  }

  private static int[] argsFor(Kind kind) {
    return switch (kind) {
      case EQC, NEC, LTC, LEC, GTC, GEC -> new int[] {0, 1};
      // Long lanes are two local slots wide: in the (Object, long, long)
      // bridge the value lane starts at 3, not 2.
      case W16E, W16A, W32, W64E, W64A, W8 -> new int[] {0, 1, 3};
      default -> new int[] {0, 1};
    };
  }

  private static int[] resultsFor(Kind kind) {
    return switch (kind) {
      case W16E, W16A, W32, W64E, W64A, W8 -> new int[0];
      case R16E, R16A, R32M, R32S, R32W, R64E, R64A -> new int[] {3};
      default -> new int[] {2};
    };
  }

  private static MethodTypeDesc methodFor(Kind kind) {
    return switch (kind) {
      case EQC, NEC, LTC, LEC, GTC, GEC -> MethodTypeDesc.of(
          ConstantDescs.CD_long, ConstantDescs.CD_Object,
          ConstantDescs.CD_Object);
      case W16E, W16A, W32, W64E, W64A, W8 -> MethodTypeDesc.of(
          ConstantDescs.CD_void, ConstantDescs.CD_Object,
          ConstantDescs.CD_long, ConstantDescs.CD_long);
      default -> MethodTypeDesc.of(ConstantDescs.CD_long,
          ConstantDescs.CD_Object, ConstantDescs.CD_long);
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

  private static int[][] badShapes(Kind kind) {
    return switch (kind) {
      case W16E, W16A, W32, W64E, W64A, W8 ->
          new int[][] {{0, 0}, {2, 0}, {4, 0}, {3, 1}};
      default ->
          new int[][] {{0, 0}, {1, 1}, {2, 0}, {2, 2}, {3, 1}};
    };
  }

  private static int[] withSlot(int[] base, int index, int slot) {
    int[] out = base.clone();
    out[index] = slot;
    return out;
  }

  private static byte[] validBytes(Row row) {
    ClassDesc cd = ClassDesc.of("w205.Valid");
    MethodTypeDesc mt = methodFor(row.kind());
    return ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "bridge" + row.op().replace("#", "").replace(":", "_"), mt,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        cb -> {
          emitter(row).emit(cb, argsFor(row.kind()), resultsFor(row.kind()));
          switch (row.kind()) {
            case W16E, W16A, W32, W64E, W64A, W8 -> cb.return_();
            case EQC, NEC, LTC, LEC, GTC, GEC -> {
              cb.lload(2);
              cb.lreturn();
            }
            default -> {
              cb.lload(3);
              cb.lreturn();
            }
          }
        }));
  }

  private static void validLegs(Row row) {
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
      expectRefusal("w205-" + row.family() + "-arity-" + row.op()
          + "-" + shape[0] + "x" + shape[1], tryBuild(e, a, r),
          row.mark(), "arity");
    }
  }

  private static void nullLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w205-" + row.family() + "-null-" + row.op() + "-";
    expectRefusal(stem + "cb",
        tryDirect(e, null, argsFor(row.kind()), resultsFor(row.kind())),
        row.mark(), "arity");
    expectRefusal(stem + "a",
        tryDirect(e, null, null, resultsFor(row.kind())), row.mark(), "arity");
    expectRefusal(stem + "r",
        tryDirect(e, null, argsFor(row.kind()), null), row.mark(), "arity");
  }

  private static void probeLeg(Row row) {
    // Audit-probe parity (ThreadFamily/CatchStmFamily discipline): the
    // (null, [], []) probe refuses with the attributed arity diagnostic,
    // never a raw NullPointerException and never a silent admit.
    expectRefusal("w205-" + row.family() + "-probe-" + row.op(),
        tryDirect(emitter(row), null, new int[0], new int[0]),
        row.mark(), "arity");
  }

  private static void slotLegs(Row row) {
    Primops.Emitter e = emitter(row);
    String stem = "w205-" + row.family() + "-slot-" + row.op() + "-";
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

  private static void runtimeLegs() {
    NativeSegment seg = new NativeSegment(64);
    Addr base = Addr.nativeAddr(seg, 0);
    base.writeInt16Off(0, 0x1234L);
    check("w205-rt-16-elem", base.readInt16Off(0) == 0x1234L,
        "got " + base.readInt16Off(0));
    base.writeInt16OffAt(2, -1L);
    check("w205-rt-16-signed", base.readInt16OffAt(2) == -1L,
        "got " + base.readInt16OffAt(2));
    check("w205-rt-16-unsigned",
        (base.readInt16OffAt(2) & 0xFFFFL) == 0xFFFFL, "mask mismatch");
    base.writeInt32OffAt(8, 0x12345678L);
    check("w205-rt-32-roundtrip", base.readInt32OffAt(8) == 0x12345678L,
        "got " + base.readInt32OffAt(8));
    base.writeInt32OffAt(12, -1L);
    check("w205-rt-32-sign", base.readInt32OffAt(12) == -1L,
        "got " + base.readInt32OffAt(12));
    check("w205-rt-32-zero",
        (base.readInt32OffAt(12) & 0xFFFFFFFFL) == 0xFFFFFFFFL,
        "mask mismatch");
    check("w205-rt-32-wide", base.readWideCharOff(2) == 0x12345678L,
        "got " + base.readWideCharOff(2));
    base.writeInt64Off(4, 0x1122334455667788L);
    check("w205-rt-64-elem",
        base.readInt64Off(4) == 0x1122334455667788L, "mismatch");
    base.writeInt64OffAt(40, -2L);
    check("w205-rt-64-at", base.readInt64OffAt(40) == -2L,
        "got " + base.readInt64OffAt(40));
    base.writeInt8Off(48, (byte) 0xAB);
    check("w205-rt-w8", base.readInt8Off(48) == (byte) 0xAB,
        "got " + base.readInt8Off(48));
    Addr a7 = Addr.pure(7);
    Addr b7 = Addr.pure(7);
    Addr a3 = Addr.pure(3);
    Addr a5 = Addr.pure(5);
    check("w205-rt-eq", Addr.eqCarrier(a7, b7) && !Addr.eqCarrier(a7, a3),
        "carrier equality mismatch");
    check("w205-rt-ne", !Addr.eqCarrier(a3, a5) && Addr.eqCarrier(a3, a3),
        "carrier inequality mismatch");
    check("w205-rt-lt", a3.lt(a5) && !a5.lt(a3), "lt mismatch");
    check("w205-rt-le", a3.le(a5) && a5.le(a5) && !a5.le(a3), "le mismatch");
    check("w205-rt-gt", a5.gt(a3) && !a3.gt(a5), "gt mismatch");
    check("w205-rt-ge", a5.ge(a3) && a3.ge(a3) && !a3.ge(a5), "ge mismatch");
    try {
      Addr.pure(9).writeInt16Off(0, 1L);
      check("w205-rt-pure-write-refuses", false, "pure store admitted");
    } catch (IllegalStateException ex) {
      check("w205-rt-pure-write-refuses",
          ex.getMessage() != null && ex.getMessage().contains("REFUSED"),
          String.valueOf(ex.getMessage()));
    }
    try {
      Addr.pure(9).readInt64OffAt(0);
      check("w205-rt-pure-read-refuses", false, "pure load admitted");
    } catch (IllegalStateException ex) {
      check("w205-rt-pure-read-refuses",
          ex.getMessage() != null && ex.getMessage().contains("REFUSED"),
          String.valueOf(ex.getMessage()));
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
    check("w205-rows-registered", seen.size() == 62, "seen=" + seen.size());
    runtimeLegs();
    if (failures != 0) {
      System.out.println("w205-offaddr-driver FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w205-offaddr-driver PASS");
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
    tmp = Path(tempfile.mkdtemp(prefix="w205-offaddr-"))
    (tmp / "W205OffAddrSizedProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = os.pathsep.join(
        str(BUILD_ROOT / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [javac, "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W205OffAddrSizedProbe.java")],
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
    tmp = Path(tempfile.mkdtemp(prefix="w205-offaddr-red-"))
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
    """True when the null-guard, slot-gate, and builder checks are present."""
    return ("throw refuseNullSlots(op, wantArgs, wantResults);" in source
            and FIXED_SLOT_CALL in source
            and "private static IllegalArgumentException refuseSlot(" in source
            and "Objects.requireNonNull(body," in source)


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
    """(valid markers, arity markers, null/probe markers, slot markers)."""
    valid = ["ok w205-%s-%s-valid" % (family, op),
             "ok w205-%s-%s-verify" % (family, op),
             "ok w205-%s-%s-target" % (family, op)]
    arity = ["ok w205-%s-arity-%s-%dx%d" % (family, op, na, nr)
             for na, nr in BAD_SHAPES[kind]]
    nulls = ["ok w205-%s-null-%s-%s" % (family, op, lane)
             for lane in ("cb", "a", "r")]
    nulls.append("ok w205-%s-probe-%s" % (family, op))
    slots = ["ok w205-%s-slot-%s-%s" % (family, op, attack)
             for attack in ("neg0", "min0", "bigN", "maxN")]
    if WANT_SHAPE[kind][1] > 0:
        slots.append("ok w205-%s-slot-%s-negR" % (family, op))
    return valid, arity, nulls, slots


_RT_MARKERS = (
    "ok w205-rt-16-elem", "ok w205-rt-16-signed", "ok w205-rt-16-unsigned",
    "ok w205-rt-32-roundtrip", "ok w205-rt-32-sign", "ok w205-rt-32-zero",
    "ok w205-rt-32-wide", "ok w205-rt-64-elem", "ok w205-rt-64-at",
    "ok w205-rt-w8", "ok w205-rt-eq", "ok w205-rt-ne", "ok w205-rt-lt",
    "ok w205-rt-le", "ok w205-rt-gt", "ok w205-rt-ge",
    "ok w205-rt-pure-write-refuses", "ok w205-rt-pure-read-refuses",
)


def _all_markers() -> tuple[list[str], list[str], list[str]]:
    valid: list[str] = ["ok w205-rows-registered"]
    valid.extend(_RT_MARKERS)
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


FAMILY_FILES = (
    (OFF16_FAMILY, "offaddr16"),
    (OFF32B_FAMILY, "offaddr32byte"),
    (OFF64_FAMILY, "offaddr64"),
    (W8_FAMILY, "writeword8"),
    (EQ_FAMILY, "eqaddr"),
)


class OffAddrSizedFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path, _fam in FAMILY_FILES:
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_guards_present_and_total(self) -> None:
        for path, fam in FAMILY_FILES:
            text = path.read_text(encoding="utf-8")
            for needle in (
                    "private static IllegalArgumentException refuseArity(",
                    "private static IllegalArgumentException refuseNullSlots(",
                    "private static IllegalArgumentException refuseSlot(",
                    "private static void checkSlots(String op, int[] a, int[] r)",
                    "private static Primops.Emitter checked(",
                    "MAX_LOCAL",
                    "Objects.requireNonNull(",
                    '"%s "' % fam):
                self.assertIn(needle, text,
                              "%s missing %r" % (path.name, needle))

    def test_registrations_checked(self) -> None:
        off16 = OFF16_FAMILY.read_text(encoding="utf-8")
        for op in ("readInt16OffAddr#", "writeInt16OffAddr#",
                   "indexInt16OffAddr#", "readWord16OffAddr#",
                   "writeWord16OffAddr#", "indexWord16OffAddr#",
                   "readWord8OffAddrAsInt16#", "writeWord8OffAddrAsInt16#",
                   "indexWord8OffAddrAsInt16#", "readWord8OffAddrAsWord16#",
                   "writeWord8OffAddrAsWord16#",
                   "indexWord8OffAddrAsWord16#"):
            self.assertIn('"%s"' % op, off16, "offaddr16 op missing: " + op)
        self.assertIn("checked(\"read16:\" + helper", off16,
                      "offaddr16 read lane shape changed")
        self.assertIn("checked(\"write16:\" + helper", off16,
                      "offaddr16 write lane shape changed")
        off32b = OFF32B_FAMILY.read_text(encoding="utf-8")
        for op in ("readWord8OffAddrAsWideChar#",
                   "writeWord8OffAddrAsWideChar#",
                   "indexWord8OffAddrAsWideChar#",
                   "readWord8OffAddrAsInt32#", "writeWord8OffAddrAsInt32#",
                   "indexWord8OffAddrAsInt32#", "readWord8OffAddrAsWord32#",
                   "writeWord8OffAddrAsWord32#",
                   "indexWord8OffAddrAsWord32#", "readWord8OffAddrAsFloat#",
                   "writeWord8OffAddrAsFloat#", "indexWord8OffAddrAsFloat#",
                   "indexWideCharOffAddr#"):
            self.assertIn('"%s"' % op, off32b,
                          "offaddr32byte op missing: " + op)
        for lane, want in (("read:mask32", (2, 1)), ("read:sign32", (2, 1)),
                           ("write:low32", (3, 0)),
                           ("read:wide-pass", (2, 1))):
            self.assertIn('checked("%s", %d, %d,' % (lane, want[0], want[1]),
                          off32b, "offaddr32byte lane unwrapped: " + lane)
        off64 = OFF64_FAMILY.read_text(encoding="utf-8")
        for lane, want in (("read:elem64", (2, 1)), ("write:elem64", (3, 0)),
                           ("read:at64", (2, 1)), ("write:at64", (3, 0))):
            self.assertIn('checked("%s", %d, %d,' % (lane, want[0], want[1]),
                          off64, "offaddr64 lane unwrapped: " + lane)
        for op in ("readIntOffAddr#", "writeIntOffAddr#",
                   "indexIntOffAddr#", "readWordOffAddr#",
                   "writeWordOffAddr#", "indexWordOffAddr#",
                   "readInt64OffAddr#", "writeInt64OffAddr#",
                   "indexInt64OffAddr#", "readWord64OffAddr#",
                   "writeWord64OffAddr#", "indexWord64OffAddr#",
                   "readDoubleOffAddr#", "writeDoubleOffAddr#",
                   "indexDoubleOffAddr#", "readWord8OffAddrAsInt#",
                   "writeWord8OffAddrAsInt#", "indexWord8OffAddrAsInt#",
                   "readWord8OffAddrAsWord#", "writeWord8OffAddrAsWord#",
                   "indexWord8OffAddrAsWord#", "readWord8OffAddrAsInt64#",
                   "writeWord8OffAddrAsInt64#",
                   "indexWord8OffAddrAsInt64#", "readWord8OffAddrAsWord64#",
                   "writeWord8OffAddrAsWord64#",
                   "indexWord8OffAddrAsWord64#", "readWord8OffAddrAsDouble#",
                   "writeWord8OffAddrAsDouble#",
                   "indexWord8OffAddrAsDouble#"):
            self.assertIn('"%s"' % op, off64, "offaddr64 op missing: " + op)
        w8 = W8_FAMILY.read_text(encoding="utf-8")
        self.assertIn('"writeWord8OffAddr#"', w8,
                      "writeword8 row unwrapped")
        self.assertIn("checked(spec.op(), 3, 0,", w8,
                      "writeword8 shape changed")
        eq = EQ_FAMILY.read_text(encoding="utf-8")
        for op in ("eqAddr#", "ltAddr#", "leAddr#", "gtAddr#", "geAddr#",
                   "neAddr#"):
            self.assertIn('checked("%s", 2, 1,' % op, eq,
                          "eqaddr row unwrapped: " + op)

    def test_no_benchmark_special_casing(self) -> None:
        for path, _fam in FAMILY_FILES:
            code = _code_without_comments(path).lower()
            for token in ("w205", "pixel_", "benchmark", "nofib"):
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))


# (source path, overlay filename, red NOT-OK legs, legs that stay green).
# The replay excises only the null-guard and the slot-gate call, so the
# arity refusal pre-existed and stays green; only the new null/slot legs
# go red (raw NPE escapes, negative slots get silently emitted).
REPLAYS = (
    (OFF16_FAMILY, "OffAddr16Family.java", (
        "NOT OK w205-offaddr16-null-readInt16OffAddr#-cb",
        "NOT OK w205-offaddr16-null-readInt16OffAddr#-a",
        "NOT OK w205-offaddr16-null-readInt16OffAddr#-r",
        "NOT OK w205-offaddr16-slot-readInt16OffAddr#-neg0",
        "NOT OK w205-offaddr16-slot-readInt16OffAddr#-negR"), (
        "ok w205-offaddr16-arity-readInt16OffAddr#-1x1",
        "ok w205-offaddr16-probe-readInt16OffAddr#")),
    (OFF32B_FAMILY, "OffAddr32ByteFamily.java", (
        "NOT OK w205-offaddr32byte-null-readWord8OffAddrAsWideChar#-cb",
        "NOT OK w205-offaddr32byte-null-readWord8OffAddrAsWideChar#-a",
        "NOT OK w205-offaddr32byte-null-readWord8OffAddrAsWideChar#-r",
        "NOT OK w205-offaddr32byte-slot-readWord8OffAddrAsWideChar#-neg0",
        "NOT OK w205-offaddr32byte-slot-readWord8OffAddrAsWideChar#-negR"), (
        "ok w205-offaddr32byte-arity-readWord8OffAddrAsWideChar#-2x2",
        "ok w205-offaddr32byte-probe-readWord8OffAddrAsWideChar#")),
    (OFF64_FAMILY, "OffAddr64Family.java", (
        "NOT OK w205-offaddr64-null-readIntOffAddr#-cb",
        "NOT OK w205-offaddr64-null-readIntOffAddr#-a",
        "NOT OK w205-offaddr64-null-readIntOffAddr#-r",
        "NOT OK w205-offaddr64-slot-readIntOffAddr#-neg0",
        "NOT OK w205-offaddr64-slot-readIntOffAddr#-negR"), (
        "ok w205-offaddr64-arity-readIntOffAddr#-0x0",
        "ok w205-offaddr64-probe-readIntOffAddr#")),
    (W8_FAMILY, "WriteWord8Family.java", (
        "NOT OK w205-writeword8-null-writeWord8OffAddr#-cb",
        "NOT OK w205-writeword8-null-writeWord8OffAddr#-a",
        "NOT OK w205-writeword8-null-writeWord8OffAddr#-r",
        "NOT OK w205-writeword8-slot-writeWord8OffAddr#-neg0",
        "NOT OK w205-writeword8-slot-writeWord8OffAddr#-bigN"), (
        "ok w205-writeword8-arity-writeWord8OffAddr#-2x0",
        "ok w205-writeword8-probe-writeWord8OffAddr#")),
    (EQ_FAMILY, "EqAddrFamily.java", (
        "NOT OK w205-eqaddr-null-eqAddr#-cb",
        "NOT OK w205-eqaddr-null-eqAddr#-a",
        "NOT OK w205-eqaddr-null-eqAddr#-r",
        "NOT OK w205-eqaddr-slot-eqAddr#-neg0",
        "NOT OK w205-eqaddr-slot-eqAddr#-negR"), (
        "ok w205-eqaddr-arity-eqAddr#-3x1",
        "ok w205-eqaddr-probe-eqAddr#")),
)


class OffAddrSizedRegression(unittest.TestCase):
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
        self.assertIn("w205-offaddr-driver PASS", out)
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


class OffAddrSizedPositive(unittest.TestCase):
    def test_valid_shapes_emit_verify_target(self) -> None:
        out = _green_out()
        valid, _arity, _adverse = _all_markers()
        for marker in valid:
            self.assertIn(marker, out,
                          "positive leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w205-offaddr-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


class OffAddrSizedNegative(unittest.TestCase):
    def test_adverse_inputs_refuse(self) -> None:
        out = _green_out()
        _valid, _arity, adverse = _all_markers()
        for marker in adverse:
            self.assertIn(marker, out,
                          "negative leg missing: " + marker + ":\n"
                          + out[-3000:])
        self.assertIn("w205-offaddr-driver PASS", out)
        self.assertNotIn("NOT OK ", out)
        self.assertNotIn("FAIL ", out)


if __name__ == "__main__":
    unittest.main()

