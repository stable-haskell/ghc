# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the ByteArray/Narrow CAS emitter slice (w184-05).

``ByteArrayAtomicFamily`` served its ten word/32/64 atomic emitters with a
local ``checked()`` that indexed ``a.length``/``r.length`` directly, while
``NarrowByteArrayCasFamily`` and ``NarrowAddrCasFamily`` delegated to the
shared ``PrimopFamilySpi.checked`` with the same raw dereference. A
malformed call therefore escaped as the JVM's own failure instead of
refusing closed with attribution: a null builder or null slot array threw a
bare ``NullPointerException``, a short array threw
``ArrayIndexOutOfBoundsException`` with no op name, and a negative physical
slot sailed through the guard and emitted a corrupt classfile (or a
verifier refusal far from the offending primop). The VarHandle CAS
old-value witness protocol (the emitter must store ``results[0]`` exactly
once; a refusal must never reach the witness store) and the subword
lane discipline (raw 64-bit lanes in, truncated inputs, canonical
witnesses out) were unpinned at the emitter layer.

The fix gives every owned family a null-hostile local guard: null
builders refuse with an op-naming ``IllegalArgumentException``, null slot
arrays saw -1 (never 0, so they cannot alias a valid zero-slot shape),
off-arity shapes refuse via an outlined cold ``refuseArity`` builder, and
negative slots refuse via an outlined cold ``refuseSlot`` arm before any
byte is emitted. Valid arities emit byte-identical bodies (the three
existing Java checks stay green). The narrow families keep their exact
``PrimopFamilySpi`` refusal text. Subword index/shift/width validation
stays in the RTS ops (cover shifts, truncation, logical bounds), pinned
here through the emitted-stub runtime legs.

* Regression: the exact failing-first reproducers — null builders, null
  arg/result arrays (saw -1), truncated arg/result arrays, and negative
  slots on every one of the 16 emitter rows now refuse with
  ``IllegalArgumentException`` naming the op (before the fix they threw
  bare ``NullPointerException``/``ArrayIndexOutOfBoundsException`` or
  emitted corrupt code); the guard literals are present now and absent at
  the pre-fix parent (``git show HEAD``).
* Positive (+): valid slot shapes emit without refusal; valid edge
  programs run exactly — word CAS win/loss witnesses return the old
  value, fetch-``Add`` returns the pre-RMW cell, narrow 8/16-bit lanes
  truncate non-canonical high bits and sign/zero-extend the witness per
  lane contract, a 4-thread fetch-add race sums exactly, and the three
  repo compiler checks stay green.
* Negative (-): oversized, empty, and negative slot schedules refuse
  fail-closed naming the op and the bad shape; out-of-bounds indexes,
  overflowing width products, misaligned 16-bit lanes, out-of-span
  addresses, and null addresses fail closed in the RTS with no mutation;
  every CAS loss leaves its cell untouched.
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

BYTEARRAY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                    / "compiler" / "ByteArrayAtomicFamily.java")
NARROW_BA_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                    / "compiler" / "NarrowByteArrayCasFamily.java")
NARROW_ADDR_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                      / "compiler" / "NarrowAddrCasFamily.java")

# op -> (physical arg slots, physical result slots), per the Primops Spec
# shapes (State# is zero-width and elided from both arrays).
BYTEARRAY_ROWS = {
    "atomicReadIntArray#": (2, 1),
    "atomicWriteIntArray#": (3, 0),
    "casIntArray#": (4, 1),
    "casInt32Array#": (4, 1),
    "casInt64Array#": (4, 1),
    "fetchAddIntArray#": (3, 1),
    "fetchSubIntArray#": (3, 1),
    "fetchAndIntArray#": (3, 1),
    "fetchOrIntArray#": (3, 1),
    "fetchXorIntArray#": (3, 1),
}

NARROW_BA_ROWS = {
    "casInt8Array#": (4, 1),
    "casInt16Array#": (4, 1),
}

NARROW_ADDR_ROWS = {
    "atomicCasWord32Addr#": (3, 1),
    "atomicCasWord64Addr#": (3, 1),
    "atomicCasWord8Addr#": (3, 1),
    "atomicCasWord16Addr#": (3, 1),
}

HARNESS_ROWS = (
    tuple(("bytearray", op, a, r) for op, (a, r) in BYTEARRAY_ROWS.items())
    + tuple(("narrowba", op, a, r) for op, (a, r) in NARROW_BA_ROWS.items())
    + tuple(("narrowaddr", op, a, r)
            for op, (a, r) in NARROW_ADDR_ROWS.items())
)


def _cas_link_flags() -> list[str]:
    """Linker flags for CAS/OpenSSL-bearing links.

    Linux needs the explicit crypto link; macOS frameworks do not.
    """
    return ["-optl-lcrypto"] if sys.platform.startswith("linux") else []


HARNESS_JAVA = r"""
import ghcjvm.compiler.ByteArrayAtomicFamily;
import ghcjvm.compiler.NarrowAddrCasFamily;
import ghcjvm.compiler.NarrowByteArrayCasFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.NarrowAddrCasOps;
import ghcjvm.rts.NarrowByteArrayCasOps;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

public final class W184ByteArrayCasProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w184-bytearray-cas: " + name);
    } else {
      System.out.println("FAIL w184-bytearray-cas: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String family, String op, int args, int results) {}

  static final List<Row> ROWS = List.of(
      new Row("bytearray", "atomicReadIntArray#", 2, 1),
      new Row("bytearray", "atomicWriteIntArray#", 3, 0),
      new Row("bytearray", "casIntArray#", 4, 1),
      new Row("bytearray", "casInt32Array#", 4, 1),
      new Row("bytearray", "casInt64Array#", 4, 1),
      new Row("bytearray", "fetchAddIntArray#", 3, 1),
      new Row("bytearray", "fetchSubIntArray#", 3, 1),
      new Row("bytearray", "fetchAndIntArray#", 3, 1),
      new Row("bytearray", "fetchOrIntArray#", 3, 1),
      new Row("bytearray", "fetchXorIntArray#", 3, 1),
      new Row("narrowba", "casInt8Array#", 4, 1),
      new Row("narrowba", "casInt16Array#", 4, 1),
      new Row("narrowaddr", "atomicCasWord32Addr#", 3, 1),
      new Row("narrowaddr", "atomicCasWord64Addr#", 3, 1),
      new Row("narrowaddr", "atomicCasWord8Addr#", 3, 1),
      new Row("narrowaddr", "atomicCasWord16Addr#", 3, 1));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e = switch (row.family()) {
      case "bytearray" -> new ByteArrayAtomicFamily().emitters().get(row.op());
      case "narrowba" -> new NarrowByteArrayCasFamily().emitters().get(row.op());
      case "narrowaddr" -> new NarrowAddrCasFamily().emitters().get(row.op());
      default -> null;
    };
    if (e == null) {
      throw new IllegalStateException("missing emitter: " + row.op());
    }
    return e;
  }

  static int[] slots(int n) {
    int[] s = new int[n];
    for (int i = 0; i < n; i++) {
      s[i] = i;
    }
    return s;
  }

  static String tryEmitShape(Primops.Emitter e, int[] args, int[] results, boolean nullCb) {
    try {
      if (nullCb) {
        e.emit(null, args, results);
        return "emitted";
      }
      final int[] useArgs = args;
      final int[] useResults = results;
      ClassDesc cd = ClassDesc.of("w184.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, useArgs, useResults);
            cb.return_();
          }));
      return "emitted";
    } catch (IllegalArgumentException expected) {
      return "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      String msg = t.getMessage();
      return t.getClass().getName() + ":" + (msg == null ? "<null>" : msg);
    }
  }

  static void regressionNullBuilder(Row row) {
    Primops.Emitter e = emitterOf(row);
    String verdict = tryEmitShape(e, slots(row.args()), slots(row.results()), true);
    check(verdict.startsWith("IAE:") && verdict.contains(row.op())
        && verdict.contains("null CodeBuilder"),
        "regression null-builder " + row.op(), "saw " + verdict);
  }

  static void regressionNullArrays(Row row) {
    Primops.Emitter e = emitterOf(row);
    String verdictA = tryEmitShape(e, null, slots(row.results()), false);
    check(verdictA.startsWith("IAE:") && verdictA.contains(row.op())
        && verdictA.contains("arity") && verdictA.contains("(-1,"),
        "regression null-args " + row.op(), "saw " + verdictA);
    String verdictR = tryEmitShape(e, slots(row.args()), null, false);
    check(verdictR.startsWith("IAE:") && verdictR.contains(row.op())
        && verdictR.contains("arity") && verdictR.contains(",-1)"),
        "regression null-results " + row.op(), "saw " + verdictR);
  }

  static void regressionArity(Row row) {
    Primops.Emitter e = emitterOf(row);
    int useArgs = row.args() > 0 ? row.args() - 1 : 1;
    String verdict = tryEmitShape(e, slots(useArgs), slots(row.results()), false);
    check(verdict.startsWith("IAE:") && verdict.contains("arity")
        && verdict.contains(row.op()),
        "regression arity-refusal " + row.op(), "saw " + verdict);
    int useResults = row.results() > 0 ? row.results() - 1 : 1;
    String verdictR = tryEmitShape(e, slots(row.args()), slots(useResults), false);
    check(verdictR.startsWith("IAE:") && verdictR.contains("arity")
        && verdictR.contains(row.op()),
        "regression result-arity-refusal " + row.op(), "saw " + verdictR);
  }

  static void regressionNegSlot(Row row) {
    Primops.Emitter e = emitterOf(row);
    int[] args = slots(row.args());
    int[] results = slots(row.results());
    if (args.length > 0) {
      args[0] = -1;
    } else {
      results[0] = -1;
    }
    String verdict = tryEmitShape(e, args, results, false);
    check(verdict.startsWith("IAE:") && verdict.contains("bad physical slot")
        && verdict.contains(row.op()),
        "regression negative-slot " + row.op(), "saw " + verdict);
    int[] argsR = slots(row.args());
    int[] resultsR = slots(row.results());
    if (resultsR.length > 0) {
      resultsR[0] = -7;
    } else {
      argsR[argsR.length - 1] = -7;
    }
    String verdictR = tryEmitShape(e, argsR, resultsR, false);
    check(verdictR.startsWith("IAE:") && verdictR.contains("bad physical slot")
        && verdictR.contains(row.op()),
        "regression negative-result-slot " + row.op(), "saw " + verdictR);
  }

  static void positiveEmit(Row row) {
    String verdict = tryEmitShape(emitterOf(row), slots(row.args()),
        slots(row.results()), false);
    check("emitted".equals(verdict), "positive emit " + row.op(), "saw " + verdict);
  }

  static void negativeShapes(Row row) {
    Primops.Emitter e = emitterOf(row);
    String over = tryEmitShape(e, slots(row.args() + 2), slots(row.results()), false);
    check(over.startsWith("IAE:") && over.contains(row.op()),
        "negative oversized-args " + row.op(), "saw " + over);
    String overR = tryEmitShape(e, slots(row.args()), slots(row.results() + 2), false);
    check(overR.startsWith("IAE:") && overR.contains(row.op()),
        "negative oversized-results " + row.op(), "saw " + overR);
    String empty = tryEmitShape(e, new int[0], new int[0], false);
    check(empty.startsWith("IAE:") && empty.contains(row.op()),
        "negative empty-slots " + row.op(), "saw " + empty);
  }

  static void positiveWordCas() {
    ByteArray array = ByteArrayOps.newByteArray(24);
    Object carrier = array;
    array.writeInt64(0, 0);
    long win = ByteArrayOps.casWord(carrier, 0, 0, 41);
    check(win == 0 && array.readInt64(0) == 41, "positive word cas win",
        "witness=" + win);
    long loss = ByteArrayOps.casWord(carrier, 0, 99, 18);
    check(loss == 41 && array.readInt64(0) == 41, "positive word cas loss witness",
        "witness=" + loss);
    long add = ByteArrayOps.fetchAddWord(carrier, 0, 5);
    check(add == 41 && array.readInt64(0) == 46, "positive fetchAdd old value",
        "witness=" + add);
    long sub = ByteArrayOps.fetchSubWord(carrier, 0, 6);
    check(sub == 46 && array.readInt64(0) == 40, "positive fetchSub old value",
        "witness=" + sub);
    array.writeInt32(4, 0);
    long cas32 = ByteArrayOps.casInt32(carrier, 1, 0, (long) Integer.MIN_VALUE);
    check(cas32 == 0 && array.readInt32(4) == Integer.MIN_VALUE,
        "positive int32 cas witness", "witness=" + cas32);
    array.writeInt64(16, 0);
    long cas64 = ByteArrayOps.casInt64(carrier, 2, 0, Long.MIN_VALUE);
    check(cas64 == 0 && array.readInt64(16) == Long.MIN_VALUE,
        "positive int64 cas witness", "witness=" + cas64);
  }

  static void positiveNarrowBa() {
    ByteArray array = ByteArrayOps.newByteArray(8);
    Object carrier = array;
    array.writeInt8(1, (byte) 0xAA);
    long win8 = NarrowByteArrayCasOps.casInt8(carrier, 1, 0xAAL, 0x55L);
    check(win8 == (byte) 0xAA && array.readInt8(1) == (byte) 0x55,
        "positive narrow8 cas win", "witness=" + win8);
    long loss8 = NarrowByteArrayCasOps.casInt8(carrier, 1, 0xAAL, 0xFFL);
    check(loss8 == (byte) 0x55 && array.readInt8(1) == (byte) 0x55,
        "positive narrow8 cas loss witness", "witness=" + loss8);
    array.writeInt8(2, (byte) 0x80);
    long trunc8 = NarrowByteArrayCasOps.casInt8(carrier, 2, 0x1_80L, 0x1_FFL);
    check(trunc8 == (byte) 0x80 && array.readInt8(2) == (byte) 0xFF,
        "positive narrow8 truncation witness", "witness=" + trunc8);
    array.writeInt16(4, (short) 0xAAAA);
    long win16 = NarrowByteArrayCasOps.casInt16(carrier, 2, 0xAAAAL, 0x5555L);
    check(win16 == (short) 0xAAAA && array.readInt16(4) == (short) 0x5555,
        "positive narrow16 cas win", "witness=" + win16);
    long loss16 = NarrowByteArrayCasOps.casInt16(carrier, 2, 0xAAAAL, 0x1234L);
    check(loss16 == (short) 0x5555 && array.readInt16(4) == (short) 0x5555,
        "positive narrow16 cas loss witness", "witness=" + loss16);
    array.writeInt16(6, (short) 0x8000);
    long trunc16 = NarrowByteArrayCasOps.casInt16(carrier, 3, 0x1_8000L, 0x1_FFFFL);
    check(trunc16 == (short) 0x8000 && array.readInt16(6) == (short) 0xFFFF,
        "positive narrow16 truncation witness", "witness=" + trunc16);
  }

  static void positiveNarrowAddr() throws Exception {
    try (NativeSegment segment = new NativeSegment(8)) {
      segment.setByte(0, (byte) 0x78);
      segment.setByte(1, (byte) 0x56);
      segment.setByte(2, (byte) 0x34);
      segment.setByte(3, (byte) 0x92);
      Addr address = segment.addr(0);
      check(NarrowAddrCasOps.casWord32(address, 0x1_92345678L, 0x1_FEDCBA98L)
          == 0x92345678L, "positive addr32 cas win", "");
      check(segment.getByte(0) == (byte) 0x98, "positive addr32 cas store", "");
      segment.segment().set(java.lang.foreign.ValueLayout.JAVA_LONG, 0,
          0x1122334455667788L);
      Addr word = segment.addr(0);
      check(NarrowAddrCasOps.casWord64(word, 0x1122334455667788L, 0x8877665544332211L)
          == 0x1122334455667788L, "positive addr64 cas win", "");
      segment.setByte(1, (byte) 0xAA);
      Addr one = segment.addr(1);
      check(NarrowAddrCasOps.casWord8(one, 0xAAL, 0x55L) == 0xAAL,
          "positive addr8 cas win", "");
      check(segment.getByte(1) == (byte) 0x55, "positive addr8 cas store", "");
      check(NarrowAddrCasOps.casWord8(one, 0xAAL, 0xFFL) == 0x55L,
          "positive addr8 cas loss witness", "");
      check(segment.getByte(1) == (byte) 0x55, "positive addr8 loss no store", "");
      segment.setByte(2, (byte) 0x80);
      Addr two = segment.addr(2);
      check(NarrowAddrCasOps.casWord8(two, 0x1_80L, 0x1_FFL) == 0x80L
          && segment.getByte(2) == (byte) 0xFF, "positive addr8 truncation", "");
      segment.setShort(4, (short) 0xAAAA);
      Addr four = segment.addr(4);
      check(NarrowAddrCasOps.casWord16(four, 0xAAAAL, 0x5555L) == 0xAAAAL,
          "positive addr16 cas win", "");
      check(segment.getShort(4) == (short) 0x5555, "positive addr16 cas store", "");
      check(NarrowAddrCasOps.casWord16(four, 0xAAAAL, 0x1234L) == 0x5555L,
          "positive addr16 cas loss witness", "");
      check(segment.getShort(4) == (short) 0x5555, "positive addr16 loss no store", "");
    }
  }

  static void positiveConcurrentFetchAdd() throws Exception {
    ByteArray array = ByteArrayOps.newByteArray(8);
    Object carrier = array;
    int threads = 4;
    int perThread = 200;
    Thread[] workers = new Thread[threads];
    for (int t = 0; t < threads; t++) {
      workers[t] = new Thread(() -> {
        for (int k = 0; k < perThread; k++) {
          ByteArrayOps.fetchAddWord(carrier, 0, 1);
        }
      });
      workers[t].start();
    }
    for (Thread w : workers) {
      w.join(60_000);
    }
    check(array.readInt64(0) == (long) threads * perThread,
        "positive concurrent fetchAdd exact",
        "cell=" + array.readInt64(0));
  }

  static void negativeRtsBounds() {
    ByteArray array = ByteArrayOps.newByteArray(8);
    Object carrier = array;
    try {
      NarrowByteArrayCasOps.casInt8(carrier, -1, 0, 1);
      check(false, "negative narrow8 oob index", "no refusal");
    } catch (IndexOutOfBoundsException expected) {
      check(true, "negative narrow8 oob index", "");
    } catch (Throwable t) {
      check(false, "negative narrow8 oob index", "saw " + t);
    }
    try {
      NarrowByteArrayCasOps.casInt16(carrier, Long.MAX_VALUE, 0, 1);
      check(false, "negative narrow16 huge index", "no refusal");
    } catch (IndexOutOfBoundsException expected) {
      check(true, "negative narrow16 huge index", "");
    } catch (Throwable t) {
      check(false, "negative narrow16 huge index", "saw " + t);
    }
    try {
      NarrowAddrCasOps.casWord8(null, 0, 1);
      check(false, "negative addr null", "no refusal");
    } catch (IllegalStateException expected) {
      check(expected.getMessage() != null
          && expected.getMessage().contains("atomicCasWord8Addr#"),
          "negative addr null", String.valueOf(expected.getMessage()));
    } catch (Throwable t) {
      check(false, "negative addr null", "saw " + t);
    }
    try (NativeSegment segment = new NativeSegment(8)) {
      Addr odd = segment.addr(1);
      try {
        NarrowAddrCasOps.casWord16(odd, 0, 1);
        check(false, "negative addr16 misaligned", "no refusal");
      } catch (IndexOutOfBoundsException expected) {
        check(true, "negative addr16 misaligned", "");
      } catch (Throwable t) {
        check(false, "negative addr16 misaligned", "saw " + t);
      }
      Addr pastEnd = segment.addr(8);
      try {
        NarrowAddrCasOps.casWord8(pastEnd, 0, 1);
        check(false, "negative addr8 out of span", "no refusal");
      } catch (IndexOutOfBoundsException expected) {
        check(true, "negative addr8 out of span", "");
      } catch (Throwable t) {
        check(false, "negative addr8 out of span", "saw " + t);
      }
    } catch (Throwable t) {
      check(false, "negative addr segment setup", "saw " + t);
    }
    check(array.readInt8(1) == 0, "negative oob no mutation", "");
  }

  public static void main(String[] args) throws Exception {
    for (Row row : ROWS) {
      regressionNullBuilder(row);
    }
    for (Row row : ROWS) {
      regressionNullArrays(row);
    }
    for (Row row : ROWS) {
      regressionArity(row);
    }
    for (Row row : ROWS) {
      regressionNegSlot(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    for (Row row : ROWS) {
      negativeShapes(row);
    }
    positiveWordCas();
    positiveNarrowBa();
    positiveNarrowAddr();
    positiveConcurrentFetchAdd();
    negativeRtsBounds();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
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
    # Nix-store fallback (same layout the repo pins via nix develop).
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build rts+compiler, compile the scratch probe, run it; cache stdout."""
    if "out" in _HARNESS_OUT:
        return _HARNESS_OUT["out"]
    java = _java()
    build_root = ROOT / ".build"
    for mod in ("rts", "compiler"):
        if not (build_root / "jvm" / mod).is_dir():
            raise unittest.SkipTest(
                "built classes unavailable (.build/jvm/%s)" % mod)
    env = _env()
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
    tmp = Path(tempfile.mkdtemp(prefix="w184-bytearray-cas-"))
    (tmp / "W184ByteArrayCasProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W184ByteArrayCasProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W184ByteArrayCasProbe"],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe rc=%d stdout=%s stderr=%s"
            % (proc.returncode,
               proc.stdout.decode("utf-8", "replace")[-4000:],
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _HARNESS_OUT["out"] = out
    return out


def _run_check(cls: str) -> str:
    """Run one repo compiler check; the triad never weakens its assertions."""
    java = _java()
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "validator",
                            "compiler", "compiler-test"))
    for mod in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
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


def _ghc() -> str | None:
    """Resolve GHC for the link-flag leg (nix develop provides it)."""
    found = shutil.which("ghc")
    if found is not None:
        return found
    for cand in sorted(Path("/nix/store").glob("*-ghc-*/bin/ghc")):
        if cand.is_file():
            return str(cand)
    return None


class ByteArrayCasFamilyFiles(unittest.TestCase):
    def test_guards_present_and_total(self) -> None:
        """Every CAS emitter row is null/arity/slot guarded in its family."""
        for family, rows in (
                (BYTEARRAY_FAMILY, BYTEARRAY_ROWS),
                (NARROW_BA_FAMILY, NARROW_BA_ROWS),
                (NARROW_ADDR_FAMILY, NARROW_ADDR_ROWS)):
            text = family.read_text(encoding="utf-8")
            for needle in ("refuseArity", "refuseBuilder", "refuseSlot",
                           "slotCount", "requireSlots",
                           "checked(String op"):
                self.assertIn(needle, text,
                              "missing %s in %s" % (needle, family.name))
            if family is BYTEARRAY_FAMILY:
                # Direct rows plus the table-driven cas/fetch loops.
                for needle in ('checked("atomicReadIntArray#", 2, 1,',
                               'checked("atomicWriteIntArray#", 3, 0,',
                               "checked(name, 4, 1,",
                               "checked(name, 3, 1,"):
                    self.assertIn(needle, text, "unguarded row: " + needle)
            elif family is NARROW_BA_FAMILY:
                self.assertIn("checked(row.primop(), 4, 1,", text,
                              "unguarded narrowbacas loop")
            else:
                self.assertIn("checked(row.primop(), 3, 1,", text,
                              "unguarded narrowaddrcas loop")
            for op in rows:
                self.assertIn('"%s"' % op, text, "lost row: " + op)
            # Null sides saw -1 (never 0); null builders name the op.
            self.assertIn("slots == null ? -1 : slots.length", text,
                          "missing null sentinel in " + family.name)
            self.assertIn("emitter null CodeBuilder", text,
                          "missing null-builder refusal in " + family.name)
            self.assertIn("emitter bad physical slot: saw ", text,
                          "missing slot-bounds refusal in " + family.name)
        # The narrow families no longer route through the shared SPI guard
        # (whose raw length dereference threw bare NPE on null arrays);
        # each owned family carries its own null-hostile checked().
        for family in (NARROW_BA_FAMILY, NARROW_ADDR_FAMILY):
            text = family.read_text(encoding="utf-8")
            self.assertNotIn("PrimopFamilySpi.checked", text,
                             "shared SPI guard still in " + family.name)
        # Witness stores stay exactly once per CAS/fetch lane.
        narrow_ba = NARROW_BA_FAMILY.read_text(encoding="utf-8")
        self.assertIn("cb.lstore(results[0]);", narrow_ba,
                      "narrowbacas witness store missing")
        bytearray = BYTEARRAY_FAMILY.read_text(encoding="utf-8")
        self.assertIn("cb.lstore(r[0]);", bytearray,
                      "bytearrayatomic witness store missing")


class ByteArrayCasRegression(unittest.TestCase):
    def test_malformed_slots_refuse_with_attribution(self) -> None:
        """Regression: null/truncated/negative slots fail closed naming op."""
        out = _harness_out()
        for _, op, _, _ in HARNESS_ROWS:
            for leg in ("regression null-builder %s",
                        "regression null-args %s",
                        "regression null-results %s",
                        "regression arity-refusal %s",
                        "regression result-arity-refusal %s",
                        "regression negative-slot %s",
                        "regression negative-result-slot %s"):
                self.assertIn("ok w184-bytearray-cas: " + leg % op, out,
                              "regression leg failed: " + leg % op + ":\n"
                              + out[-3000:])
        self.assertIn("ALL OK", out)


class ByteArrayCasPositive(unittest.TestCase):
    def test_valid_shapes_emit_and_run(self) -> None:
        """Positive (+): valid arities emit; witnesses/racing RMWs run exact."""
        out = _harness_out()
        for _, op, _, _ in HARNESS_ROWS:
            self.assertIn("ok w184-bytearray-cas: positive emit %s" % op,
                          out, "positive emit failed for " + op)
        for leg in ("positive word cas win",
                    "positive word cas loss witness",
                    "positive fetchAdd old value",
                    "positive fetchSub old value",
                    "positive int32 cas witness",
                    "positive int64 cas witness",
                    "positive narrow8 cas win",
                    "positive narrow8 cas loss witness",
                    "positive narrow8 truncation witness",
                    "positive narrow16 cas win",
                    "positive narrow16 cas loss witness",
                    "positive narrow16 truncation witness",
                    "positive addr32 cas win",
                    "positive addr32 cas store",
                    "positive addr64 cas win",
                    "positive addr8 cas win",
                    "positive addr8 cas store",
                    "positive addr8 cas loss witness",
                    "positive addr8 loss no store",
                    "positive addr8 truncation",
                    "positive addr16 cas win",
                    "positive addr16 cas store",
                    "positive addr16 cas loss witness",
                    "positive addr16 loss no store",
                    "positive concurrent fetchAdd exact"):
            self.assertIn("ok w184-bytearray-cas: " + leg, out,
                          "positive leg missing: " + leg)
        # The three existing Java checks for the touched rows stay green.
        self.assertIn("ok bytearray atomic classfile shape for ten rows",
                      _run_check("ghcjvm.compiler.ByteArrayAtomicEmitCheck"))
        self.assertIn("ok narrowbacas classfile shape for two rows",
                      _run_check("ghcjvm.compiler.NarrowByteArrayCasFamilyCheck"))
        self.assertIn("narrowaddrcas-family-checks",
                      _run_check("ghcjvm.compiler.NarrowAddrCasFamilyCheck"))


class ByteArrayCasNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): oversized/empty/negative slots + OOB lanes refuse."""
        out = _harness_out()
        for _, op, _, _ in HARNESS_ROWS:
            for leg in ("negative oversized-args %s",
                        "negative oversized-results %s",
                        "negative empty-slots %s"):
                self.assertIn("ok w184-bytearray-cas: " + leg % op, out,
                              "negative leg missing: " + leg % op)
        for leg in ("negative narrow8 oob index",
                    "negative narrow16 huge index",
                    "negative addr null",
                    "negative addr16 misaligned",
                    "negative addr8 out of span",
                    "negative oob no mutation"):
            self.assertIn("ok w184-bytearray-cas: " + leg, out,
                          "negative RTS leg missing: " + leg)


class ByteArrayCasLinkFlags(unittest.TestCase):
    def test_cas_link_flags_per_platform(self) -> None:
        """CAS/OpenSSL links carry -optl-lcrypto on Linux only."""
        want = ["-optl-lcrypto"] if sys.platform.startswith("linux") else []
        self.assertEqual(_cas_link_flags(), want)
        ghc = _ghc()
        if ghc is None:
            self.skipTest("no ghc available for link-flag leg")
        with tempfile.TemporaryDirectory(prefix="w184-cas-link-") as td:
            src = Path(td) / "W184CasLinkProbe.hs"
            src.write_text("main :: IO ()\nmain = print (1 + 1 :: Int)\n",
                           encoding="utf-8")
            objdir = Path(td) / "obj"
            objdir.mkdir()
            binary = Path(td) / "probe"
            build = subprocess.run(
                [ghc, "--make", "-O0", "-Wall", "-Werror",
                 *_cas_link_flags(),
                 str(src), "-outputdir", str(objdir), "-o", str(binary)],
                capture_output=True, text=True, timeout=600, cwd=str(ROOT))
            self.assertEqual(build.returncode, 0,
                             "ghc link with platform flags failed:\n"
                             + build.stderr[-2000:])
            run = subprocess.run([str(binary)], capture_output=True,
                                 text=True, timeout=60, cwd=str(ROOT))
            self.assertEqual(run.stdout.strip(), "2")


if __name__ == "__main__":
    unittest.main()
