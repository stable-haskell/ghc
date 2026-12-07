# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel array-copy/bulk slice (w191-03).

Audit verdict for ``jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/ByteArrayFamily.java`` and
``jvm/compiler/src/ghcjvm/compiler/BulkFamily.java``
(``Codegen.java``, ``Primops.java`` and ``jvm/rts`` are read-only oracles):

* Zero-length copies: ``HsArray.copyTo``, ``ByteArrayOps.copy`` and
  ``Addr.setRange`` all validate every range including ``n == 0`` /
  ``len == 0`` (end-exact offsets pass, negative and past-end offsets
  refuse); no zero-length shortcut lives in the emitters or the entries,
  so the checking lane observes the same refusal a one-element copy or a
  one-byte fill would.
* Overlapping copies: the four array copy rows lower to
  ``HsArray.copyTo`` (``System.arraycopy`` memmove) and the three
  bytearray copy rows share the one ``ByteArrayOps.copy`` memmove entry,
  so overlapping same-array and same-buffer copies land correctly in both
  directions, including a ``copyArray#`` whose frozen source aliases the
  mutable destination through ``unsafeFreezeArray#``. The
  ``copyMutableByteArrayNonOverlapping#`` disjoint-spans promise stays an
  unchecked caller-side contract (the ``AddrCopyFamily`` precedent) and
  routing it through the safe entry keeps a violated promise correct.
* Negative/out-of-bounds: negative offsets/counts/lengths, overruns and
  past-end bases refuse fail-closed from the RTS entries; out-of-int
  ``Int#`` lanes narrow via ``Math.toIntExact`` (array emitters) or
  ``checkSize`` (bytearray emitters), faulting ``ArithmeticException``
  instead of silently truncating.
* Arity: every copy/bulk row is ``checked()``-guarded (array rows keep
  their own op name; the bytearray copy triple pins the shared ``copy``
  attribution; ``setAddrRange#`` pins ``(3, 0)``).

Fix: audit ``Note [W191-03 ...]`` markers in all three families pinning
the contracts above, plus a stale-doc correction in ``BulkFamily`` (the
``Addr.setRange`` entry is live and integrated; the "lands with the F-N2
batch" premise is retired). No emission change: valid arities emit
byte-identical bodies.

* Regression: the new audit markers are present now and absent at the
  pre-fix parent; truncated and surplus slot arrays for all 9 copy/bulk
  rows refuse with an attributed ``IllegalArgumentException`` (the op
  name; the shared ``copy`` entry for the bytearray triple, per the pinned
  instance-sharing shape).
* Positive (+): valid slot shapes emit without refusal; valid edge
  programs run exactly through the emitted stubs (frozen-alias overlap
  memmove both directions, small-row copies, same-buffer byte overlap
  memmove both directions including the ``NonOverlapping`` row, bulk
  fills with low-8 truncation, zero-length end-exact no-ops).
* Negative (-): corrupt schedules refuse fail-closed through the emitted
  stubs — negative/past-end/overrun offsets and counts on every
  copy/set/fill path, out-of-int counts, and past-end bases on empty
  fills; the pure-Python oracles below pin the same boundaries.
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

ARRAY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "ArrayFamily.java")
BYTEARRAY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                    / "compiler" / "ByteArrayFamily.java")
BULK_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
               / "compiler" / "BulkFamily.java")
PRIMOPS = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
           / "compiler" / "Primops.java")

# op -> (physical arg slots, physical result slots, refusal attribution),
# per the live Primops Spec shapes (State# is zero-width and elided).
ARRAY_COPY_ROWS = {
    "copyArray#": (5, 0, "copyArray#"),
    "copySmallArray#": (5, 0, "copySmallArray#"),
    "copyMutableArray#": (5, 0, "copyMutableArray#"),
    "copySmallMutableArray#": (5, 0, "copySmallMutableArray#"),
}

# The copy triple shares one checked emitter instance (pinned by the
# PerfCodegen*B3Check regression-share-copy-triple legs and the w186
# triad), so its refusal names the shared ``copy`` entry.
BYTE_COPY_ROWS = {
    "copyByteArray#": (5, 0, "copy"),
    "copyMutableByteArray#": (5, 0, "copy"),
    "copyMutableByteArrayNonOverlapping#": (5, 0, "copy"),
    "setByteArray#": (4, 0, "setByteArray#"),
}

BULK_ROWS = {
    "setAddrRange#": (3, 0, "setAddrRange#"),
}

# New audit markers landing with this slice (failing-first: absent at the
# pre-fix parent, present after).
NEW_NOTES = (
    (ARRAY_FAMILY, "Note [W191-03 Array bulk-copy audit]"),
    (ARRAY_FAMILY, "See Note [W191-03 Array bulk-copy audit]"),
    (BYTEARRAY_FAMILY, "Note [W191-03 ByteArray bulk-copy audit]"),
    (BYTEARRAY_FAMILY, "See Note [W191-03 ByteArray bulk-copy audit]"),
    (BULK_FAMILY, "Note [W191-03 Bulk fill audit]"),
    (BULK_FAMILY, "see Note [W191-03 Bulk fill audit]"),
)

# Stale premise retired by this slice (present before, gone after).
RETIRED_LINES = (
    (BULK_FAMILY, "lands with the F-N2 batch"),
)

SPEC_RE = re.compile(r'SPECS\.put\("%s", new Spec\((\d+), (\d+),\s*'
                     r'List\.of\(([^()]*)\),\s*List\.of\(([^()]*)\)')


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _git(*argv: str) -> str:
    proc = subprocess.run(
        ["git", *argv], cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError("git %s failed: %s"
                             % (" ".join(argv), proc.stderr[-1000:]))
    return proc.stdout


def _fix_parent(marker: str, rel: str) -> str:
    """Parent commit before the lane's marker landed (sibling-triad pattern)."""
    status = _git("status", "--porcelain", "--", rel)
    if status.strip():
        return "HEAD"
    for line in _git("log", "--reverse", "--format=%P", "-S", marker,
                     "--", rel).splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    return "HEAD"


def _show(rev: str, rel: str) -> str:
    return _git("show", "%s:%s" % (rev, rel))


def _works(java: Path) -> bool:
    """Probe that a candidate java actually runs (rejects OS stubs)."""
    try:
        proc = subprocess.run(
            [str(java), "-version"], stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, timeout=60, check=False)
    except OSError:
        return False
    if proc.returncode != 0:
        return False
    return "version" in proc.stderr.decode("utf-8", "replace").lower()


def _java() -> str:
    """Resolve a working pinned Temurin JDK (JAVA_HOME first, then PATH)."""
    cands: list[Path] = []
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cands.append(Path(home, "bin", "java"))
    found = shutil.which("java")
    if found is not None:
        cands.append(Path(found))
    # Nix-store fallback (same layout the repo pins via nix develop).
    try:
        cands += sorted((p / "bin" / "java")
                        for p in Path("/nix/store").glob("*-temurin-bin-*")
                        if (p / "bin" / "java").is_file())
    except OSError:
        pass
    for cand in cands:
        if cand.is_file() and _works(cand):
            return str(cand)
    raise unittest.SkipTest("no working java runtime available")


class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the JVM bounds guards)."""


def model_checked(want_a: int, want_r: int, got_a: int, got_r: int) -> bool:
    """Mirror of the checked() gate: exact slot shape admits, else refuse."""
    if got_a < 0 or got_r < 0:
        raise ValueError("negative slot count")
    return got_a == want_a and got_r == want_r


def model_copy_range(length: int, off: int, n: int) -> bool:
    """Mirror HsArray.copyTo validation: end-exact passes, else refuse."""
    if length < 0 or off < 0 or n < 0:
        raise _Refused("negative range")
    if off > length or n > length - off:
        raise _Refused("past-end range")
    return True


def model_set_range(size: int, token: int, length: int) -> bool:
    """Mirror Addr.setRange validation (overflow-safe order)."""
    if length < 0:
        raise _Refused("negative length")
    if token < 0 or token > size:
        raise _Refused("base out of span")
    if length > size - token:
        raise _Refused("range overruns span")
    return True


def _nonvoid_slots(rep_list: str) -> int:
    return sum(1 for rep in rep_list.split(",")
               if rep.strip() and "VOID" not in rep)


HARNESS_JAVA = r"""
import ghcjvm.compiler.ArrayFamily;
import ghcjvm.compiler.BulkFamily;
import ghcjvm.compiler.ByteArrayFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;

public final class W191ArrayBulkProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w191-array-bulk: " + name);
    } else {
      System.out.println("FAIL w191-array-bulk: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  record Row(String op, int fam, int args, int results, String attribution) {}

  static final List<Row> ROWS = List.of(
      new Row("copyArray#", 0, 5, 0, "copyArray#"),
      new Row("copySmallArray#", 0, 5, 0, "copySmallArray#"),
      new Row("copyMutableArray#", 0, 5, 0, "copyMutableArray#"),
      new Row("copySmallMutableArray#", 0, 5, 0, "copySmallMutableArray#"),
      new Row("copyByteArray#", 1, 5, 0, "copy"),
      new Row("copyMutableByteArray#", 1, 5, 0, "copy"),
      new Row("copyMutableByteArrayNonOverlapping#", 1, 5, 0, "copy"),
      new Row("setByteArray#", 1, 4, 0, "setByteArray#"),
      new Row("setAddrRange#", 2, 3, 0, "setAddrRange#"));

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e;
    if (row.fam() == 0) {
      e = new ArrayFamily().emitters().get(row.op());
    } else if (row.fam() == 1) {
      e = new ByteArrayFamily().emitters().get(row.op());
    } else {
      e = new BulkFamily().emitters().get(row.op());
    }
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

  static String emitWith(Row row, int args, int results) {
    try {
      ClassDesc cd = ClassDesc.of("w191.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
      Primops.Emitter e = emitterOf(row);
      ClassFile.of().build(cd, clb -> clb.withMethodBody(
          "p", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          cb -> {
            e.emit(cb, slots(args), slots(results));
            cb.return_();
          }));
      return "emitted";
    } catch (IllegalArgumentException expected) {
      return "IAE:" + expected.getMessage();
    } catch (Throwable t) {
      return t.getClass().getName() + ":" + t.getMessage();
    }
  }

  static void regressionArity(Row row) {
    String truncated = emitWith(row, row.args() - 1, row.results());
    boolean okTrunc = truncated.startsWith("IAE:") && truncated.contains("arity")
        && truncated.contains(row.attribution());
    check(okTrunc, "regression truncated-refusal " + row.op(), "saw " + truncated);
    String wide = emitWith(row, row.args() + 1, row.results());
    String tall = emitWith(row, row.args(), row.results() + 1);
    boolean okSurplus = wide.startsWith("IAE:") && wide.contains(row.attribution())
        && tall.startsWith("IAE:") && tall.contains(row.attribution());
    check(okSurplus, "regression surplus-refusal " + row.op(),
        "saw (" + wide + ") / (" + tall + ")");
  }

  static void positiveEmit(Row row) {
    String verdict = emitWith(row, row.args(), row.results());
    check("emitted".equals(verdict), "positive emit " + row.op(), "saw " + verdict);
  }

  interface ThrowingRunnable {
    void run() throws Throwable;
  }

  static void expectRefusedT(ThrowingRunnable r, String name) {
    try {
      r.run();
      check(false, name, "no refusal");
    } catch (IndexOutOfBoundsException | ArithmeticException
        | IllegalArgumentException | IllegalStateException ex) {
      check(true, name, "");
    } catch (Throwable t) {
      check(false, name, "wrong exception: " + t);
    }
  }

  static MethodHandle emitArrayCopy(String op) throws Throwable {
    Primops.Emitter e = new ArrayFamily().emitters().get(op);
    ClassDesc cd = ClassDesc.of("W191ArrayCopyStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
        ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0, 1, 3, 4, 6}, new int[] {});
          cb.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class, long.class,
            Object.class, long.class, long.class));
  }

  static void runArrayCopy(MethodHandle mh, Object src, long so, Object dst,
      long doff, long n) throws Throwable {
    mh.invokeExact(src, so, dst, doff, n);
  }

  static HsArray distinct(int n, String prefix) {
    HsArray a = HsArray.newFilled(n, prefix + "-0");
    for (int i = 0; i < n; i++) {
      a.write(i, prefix + "-" + i);
    }
    return a;
  }

  static void arrayAliasOverlapLegs() throws Throwable {
    MethodHandle copy = emitArrayCopy("copyArray#");
    HsArray m = distinct(6, "a");
    HsArray fz = m.unsafeFreeze();
    runArrayCopy(copy, (Object) fz, 0L, (Object) m, 1L, 5L);
    check("a-0".equals(m.read(1)) && "a-4".equals(m.read(5)),
        "positive copyarray frozen-alias forward memmove",
        m.read(1) + "/" + m.read(5));
    check(fz.isFrozen(), "positive copyarray src stays frozen", "");
    HsArray m2 = distinct(6, "b");
    HsArray fz2 = m2.unsafeFreeze();
    runArrayCopy(copy, (Object) fz2, 1L, (Object) m2, 0L, 5L);
    check("b-1".equals(m2.read(0)) && "b-5".equals(m2.read(4)),
        "positive copyarray frozen-alias reverse memmove",
        m2.read(0) + "/" + m2.read(4));
    MethodHandle copySmall = emitArrayCopy("copySmallArray#");
    MethodHandle copySmallMut = emitArrayCopy("copySmallMutableArray#");
    HsArray fs = distinct(4, "s").freezeCopy();
    HsArray ds = distinct(4, "t");
    runArrayCopy(copySmall, (Object) fs, 0L, (Object) ds, 0L, 4L);
    boolean lands = true;
    for (int i = 0; i < 4; i++) {
      lands &= ("s-" + i).equals(ds.read(i));
    }
    check(lands, "positive copysmallarray full lands", "");
    runArrayCopy(copySmallMut, (Object) ds, 4L, (Object) ds, 4L, 0L);
    check(true, "positive copysmall zero-len end-exact", "");
  }

  static void arrayStubNegativeLegs() throws Throwable {
    MethodHandle copy = emitArrayCopy("copyArray#");
    MethodHandle copyMut = emitArrayCopy("copyMutableArray#");
    HsArray src = distinct(5, "s").freezeCopy();
    HsArray dst = distinct(5, "d");
    expectRefusedT(() -> runArrayCopy(copy, src, -1L, dst, 0L, 1L),
        "negative arraycopy src negative");
    expectRefusedT(() -> runArrayCopy(copy, src, 0L, dst, -1L, 1L),
        "negative arraycopy dst negative");
    expectRefusedT(() -> runArrayCopy(copyMut, dst, 0L, dst, 0L, -1L),
        "negative arraycopy negative count");
    expectRefusedT(() -> runArrayCopy(copy, src, 3L, dst, 0L, 3L),
        "negative arraycopy src overrun");
    expectRefusedT(() -> runArrayCopy(copy, src, 0L, dst, 3L, 3L),
        "negative arraycopy dst overrun");
    expectRefusedT(() -> runArrayCopy(copy, src, 6L, dst, 0L, 0L),
        "negative arraycopy src past-end zero-len");
    expectRefusedT(() -> runArrayCopy(copyMut, dst, 0L, dst, 6L, 0L),
        "negative arraycopy dst past-end zero-len");
    expectRefusedT(() -> runArrayCopy(copy, src, 0L, dst, 0L, 1L << 33),
        "negative arraycopy count overflow");
  }

  static MethodHandle emitByteCopy(String op) throws Throwable {
    Primops.Emitter e = new ByteArrayFamily().emitters().get(op);
    ClassDesc cd = ClassDesc.of("W191ByteCopyStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
        ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0, 1, 3, 4, 6}, new int[] {});
          cb.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: " + op);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class, long.class,
            Object.class, long.class, long.class));
  }

  static void runByteCopy(MethodHandle mh, Object src, long so, Object dst,
      long doff, long n) throws Throwable {
    mh.invokeExact(src, so, dst, doff, n);
  }

  static ByteArray bytes01234567() {
    ByteArray b = ByteArrayOps.newByteArray(8);
    for (long i = 0; i < 8; i++) {
      ByteArrayOps.set(b, i, 1, i);
    }
    return b;
  }

  static boolean byteWindow(ByteArray b, long base, long... want) {
    for (int i = 0; i < want.length; i++) {
      if (ByteArrayOps.indexWord8(b, base + i) != want[i]) {
        return false;
      }
    }
    return true;
  }

  static void byteOverlapLegs() throws Throwable {
    MethodHandle copyMut = emitByteCopy("copyMutableByteArray#");
    MethodHandle copyNo = emitByteCopy("copyMutableByteArrayNonOverlapping#");
    ByteArray fwd = bytes01234567();
    runByteCopy(copyMut, (Object) fwd, 0L, (Object) fwd, 1L, 7L);
    check(byteWindow(fwd, 1, 0, 1, 2, 3, 4, 5, 6),
        "positive bytecopy same-buffer forward memmove", "");
    ByteArray rev = bytes01234567();
    runByteCopy(copyMut, (Object) rev, 1L, (Object) rev, 0L, 7L);
    check(byteWindow(rev, 0, 1, 2, 3, 4, 5, 6, 7),
        "positive bytecopy same-buffer reverse memmove", "");
    ByteArray nov = bytes01234567();
    runByteCopy(copyNo, (Object) nov, 0L, (Object) nov, 1L, 7L);
    check(byteWindow(nov, 1, 0, 1, 2, 3, 4, 5, 6),
        "positive nonoverlapping same-buffer overlap correct", "");
    ByteArray z = bytes01234567();
    runByteCopy(copyMut, (Object) z, 8L, (Object) z, 8L, 0L);
    check(byteWindow(z, 0, 0, 1, 2, 3, 4, 5, 6, 7),
        "positive bytecopy zero-len end-exact", "");
  }

  static void byteStubNegativeLegs() throws Throwable {
    MethodHandle copy = emitByteCopy("copyByteArray#");
    MethodHandle copyMut = emitByteCopy("copyMutableByteArray#");
    ByteArray a = ByteArrayOps.newByteArray(8);
    ByteArray b = ByteArrayOps.newByteArray(8);
    expectRefusedT(() -> runByteCopy(copy, a, -1L, b, 0L, 1L),
        "negative bytecopy src negative");
    expectRefusedT(() -> runByteCopy(copy, a, 0L, b, -1L, 1L),
        "negative bytecopy dst negative");
    expectRefusedT(() -> runByteCopy(copyMut, a, 0L, a, 0L, -1L),
        "negative bytecopy negative count");
    expectRefusedT(() -> runByteCopy(copy, a, 5L, b, 0L, 4L),
        "negative bytecopy src overrun");
    expectRefusedT(() -> runByteCopy(copy, a, 0L, b, 5L, 4L),
        "negative bytecopy dst overrun");
    expectRefusedT(() -> runByteCopy(copy, a, 9L, b, 0L, 0L),
        "negative bytecopy src past-end zero-len");
    expectRefusedT(() -> runByteCopy(copyMut, a, 0L, a, 9L, 0L),
        "negative bytecopy dst past-end zero-len");
    expectRefusedT(() -> runByteCopy(copy, a, 0L, b, 0L, 1L << 33),
        "negative bytecopy count overflow");
  }

  static MethodHandle emitBulkFill() throws Throwable {
    Primops.Emitter e = new BulkFamily().emitters().get("setAddrRange#");
    ClassDesc cd = ClassDesc.of("W191BulkFillStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          e.emit(cb, new int[] {0, 1, 3}, new int[] {});
          cb.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new IllegalStateException("verify failed: setAddrRange#");
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class, long.class, long.class));
  }

  static void runBulkFill(MethodHandle mh, Object dst, long len, long value)
      throws Throwable {
    mh.invokeExact(dst, len, value);
  }

  static void bulkLegs() throws Throwable {
    MethodHandle fill = emitBulkFill();
    try (NativeSegment seg = new NativeSegment(16)) {
      runBulkFill(fill, (Object) seg.addr(0), 16L, 0x41L);
      boolean all = true;
      for (long i = 0; i < 16; i++) {
        all &= seg.getByte(i) == (byte) 0x41;
      }
      check(all, "positive bulk fill lands", "");
      runBulkFill(fill, (Object) seg.addr(4), 4L, 0x1ABL);
      check(seg.getByte(4) == (byte) 0xAB && seg.getByte(3) == (byte) 0x41,
          "positive bulk fill low-8", "");
      runBulkFill(fill, (Object) seg.addr(16), 0L, 0xFFL);
      check(seg.getByte(15) == (byte) 0x41, "positive bulk zero-len end-exact", "");
      expectRefusedT(() -> runBulkFill(fill, seg.addr(17), 0L, 0L),
          "negative bulk zero-len past-end base");
      expectRefusedT(() -> runBulkFill(fill, seg.addr(0), -1L, 0L),
          "negative bulk negative len");
      expectRefusedT(() -> runBulkFill(fill, seg.addr(17), 8L, 0L),
          "negative bulk base past-end");
      expectRefusedT(() -> runBulkFill(fill, seg.addr(0), 17L, 0L),
          "negative bulk overrun");
      expectRefusedT(() -> runBulkFill(fill, seg.addr(0), Long.MAX_VALUE, 0L),
          "negative bulk huge len");
    }
  }

  public static void main(String[] args) throws Throwable {
    for (Row row : ROWS) {
      regressionArity(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    arrayAliasOverlapLegs();
    arrayStubNegativeLegs();
    byteOverlapLegs();
    byteStubNegativeLegs();
    bulkLegs();
    System.out.println(FAILURES.isEmpty() ? "ALL OK" : FAILURES.size() + " FAILURES");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }
}
"""


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Build compiler, compile the scratch probe, run it; cache stdout."""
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
    tmp = Path(tempfile.mkdtemp(prefix="w191-array-bulk-"))
    (tmp / "W191ArrayBulkProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W191ArrayBulkProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W191ArrayBulkProbe"],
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


def _run_check(cls: str, *argv: str) -> str:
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
         "-cp", cp, cls, *argv],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    return proc.stdout.decode("utf-8", "replace")


def _refuse_builder_block(text: str) -> str:
    """Extract the refuseArity builder body (checked helpers stay lean)."""
    match = re.search(r"private static IllegalArgumentException refuseArity"
                      r"\(.*?\{.*?\n  \}", text, re.DOTALL)
    if match is None:
        raise AssertionError("refuseArity builder missing")
    return match.group(0)


class ArrayBulkFiles(unittest.TestCase):
    def test_notes_present(self) -> None:
        for path, marker in NEW_NOTES:
            self.assertIn(marker, path.read_text(encoding="utf-8"),
                          "missing audit marker %s in %s"
                          % (marker, path.name))

    def test_retired_premise_gone(self) -> None:
        for path, stale in RETIRED_LINES:
            self.assertNotIn(stale, path.read_text(encoding="utf-8"),
                             "stale premise remains in %s: %s"
                             % (path.name, stale))

    def test_copy_bulk_rows_guarded(self) -> None:
        family = ARRAY_FAMILY.read_text(encoding="utf-8")
        for op, (want_args, want_results, _) in ARRAY_COPY_ROWS.items():
            needle = 'checked("%s", %d, %d,' % (op, want_args, want_results)
            self.assertIn(needle, family, "unguarded row: " + op)
        sib = BYTEARRAY_FAMILY.read_text(encoding="utf-8")
        needle = 'checked("setByteArray#", 4, 0,'
        self.assertIn(needle, sib, "unguarded row: setByteArray#")
        # The copy triple shares one checked instance (pinned shape).
        for op in ("copyByteArray#", "copyMutableByteArray#",
                   "copyMutableByteArrayNonOverlapping#"):
            self.assertIn('out.put("%s", copy);' % op, sib,
                          "copy triple de-shared: " + op)
        bulk = BULK_FAMILY.read_text(encoding="utf-8")
        # Table-driven shape: the spec record pins (3, 0) and the shared
        # lowering wraps every row in checked(op, wantArgs, wantResults).
        self.assertIn('new BulkSpec("setAddrRange#", "setRange", MT_SET_RANGE,'
                      ' 3, 0)', bulk,
                      "unguarded row: setAddrRange#")
        self.assertIn("checked(op, wantArgs, wantResults,", bulk,
                      "unguarded bulk lowering")

    def test_cold_builder_concat_shape(self) -> None:
        """Cold builders assemble with .concat, never + (zero invokedynamic)."""
        for path in (ARRAY_FAMILY, BYTEARRAY_FAMILY, BULK_FAMILY):
            block = _refuse_builder_block(path.read_text(encoding="utf-8"))
            self.assertIn("refuseArity", block)
            self.assertNotIn(" + ", block.split("return ", 1)[1],
                             "string-plus in cold builder: %s" % path.name)


class ArrayBulkRegression(unittest.TestCase):
    def test_notes_absent_before_fix(self) -> None:
        """Failing-first: the new audit gates postdate the pre-fix parent."""
        for path, marker in NEW_NOTES:
            rel = str(path.relative_to(ROOT))
            parent = _fix_parent(marker, rel)
            old = _show(parent, rel)
            self.assertNotIn(marker, old,
                             "gate predates the fix in %s: %s"
                             % (path.name, marker))

    def test_malformed_slots_refuse_with_arity(self) -> None:
        """Regression: truncated/surplus slots refuse naming arity."""
        out = _harness_out()
        for op in list(ARRAY_COPY_ROWS) + list(BYTE_COPY_ROWS) + list(BULK_ROWS):
            self.assertIn("ok w191-array-bulk: regression truncated-refusal %s"
                          % op, out,
                          "regression truncated leg failed for " + op + ":\n"
                          + out[-3000:])
            self.assertIn("ok w191-array-bulk: regression surplus-refusal %s"
                          % op, out,
                          "regression surplus leg failed for " + op + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class ArrayBulkPositive(unittest.TestCase):
    def test_slot_pins_match_live_spec(self) -> None:
        """Every pinned slot count equals the live Primops Spec slot count."""
        text = PRIMOPS.read_text(encoding="utf-8")
        for op, (want_a, want_r, _) in list(ARRAY_COPY_ROWS.items()) + list(
                BYTE_COPY_ROWS.items()) + list(BULK_ROWS.items()):
            found = re.search(SPEC_RE.pattern % re.escape(op), text)
            self.assertIsNotNone(found, "no Spec row for " + op)
            arg_slots = _nonvoid_slots(found.group(3))
            result_slots = _nonvoid_slots(found.group(4))
            self.assertEqual(want_a, arg_slots, "arg slot drift for " + op)
            self.assertEqual(want_r, result_slots,
                             "result slot drift for " + op)

    def test_valid_shapes_emit_and_run(self) -> None:
        """Positive (+): valid arities emit; valid edge programs run exactly."""
        out = _harness_out()
        for op in list(ARRAY_COPY_ROWS) + list(BYTE_COPY_ROWS) + list(BULK_ROWS):
            self.assertIn("ok w191-array-bulk: positive emit %s" % op, out,
                          "positive emit failed for " + op)
        for leg in ("positive copyarray frozen-alias forward memmove",
                    "positive copyarray src stays frozen",
                    "positive copyarray frozen-alias reverse memmove",
                    "positive copysmallarray full lands",
                    "positive copysmall zero-len end-exact",
                    "positive bytecopy same-buffer forward memmove",
                    "positive bytecopy same-buffer reverse memmove",
                    "positive nonoverlapping same-buffer overlap correct",
                    "positive bytecopy zero-len end-exact",
                    "positive bulk fill lands",
                    "positive bulk fill low-8",
                    "positive bulk zero-len end-exact"):
            self.assertIn("ok w191-array-bulk: " + leg, out,
                          "positive leg missing: " + leg)
        # The repo emit/run legs for the touched rows stay green.
        size = _run_check("ghcjvm.compiler.ArraySizeCheck")
        self.assertIn("PASS cases=316", size)
        view = _run_check("ghcjvm.compiler.ArrayViewCheck")
        self.assertIn("PASS cases=32", view)
        bulk = _run_check("ghcjvm.compiler.BulkFillCheck", "family")
        self.assertIn("bulk-checks ", bulk)

    def test_gate_mirror_accepts_exact(self) -> None:
        for op, (want_a, want_r, _) in list(ARRAY_COPY_ROWS.items()) + list(
                BYTE_COPY_ROWS.items()) + list(BULK_ROWS.items()):
            self.assertTrue(model_checked(want_a, want_r, want_a, want_r),
                            "mirror rejects exact slots for " + op)

    def test_model_oracles_accept_valid_edges(self) -> None:
        self.assertTrue(model_copy_range(5, 0, 5))
        self.assertTrue(model_copy_range(5, 5, 0))
        self.assertTrue(model_copy_range(8, 8, 0))
        self.assertTrue(model_set_range(16, 0, 16))
        self.assertTrue(model_set_range(16, 16, 0))
        self.assertTrue(model_set_range(16, 4, 4))


class ArrayBulkNegative(unittest.TestCase):
    def test_corrupt_schedules_refuse(self) -> None:
        """Negative (-): corrupt schedules refuse fail-closed."""
        out = _harness_out()
        for leg in ("negative arraycopy src negative",
                    "negative arraycopy dst negative",
                    "negative arraycopy negative count",
                    "negative arraycopy src overrun",
                    "negative arraycopy dst overrun",
                    "negative arraycopy src past-end zero-len",
                    "negative arraycopy dst past-end zero-len",
                    "negative arraycopy count overflow",
                    "negative bytecopy src negative",
                    "negative bytecopy dst negative",
                    "negative bytecopy negative count",
                    "negative bytecopy src overrun",
                    "negative bytecopy dst overrun",
                    "negative bytecopy src past-end zero-len",
                    "negative bytecopy dst past-end zero-len",
                    "negative bytecopy count overflow",
                    "negative bulk zero-len past-end base",
                    "negative bulk negative len",
                    "negative bulk base past-end",
                    "negative bulk overrun",
                    "negative bulk huge len"):
            self.assertIn("ok w191-array-bulk: " + leg, out,
                          "negative leg missing: " + leg)

    def test_gate_mirror_refuses_off_arities(self) -> None:
        for op, (want_a, want_r, _) in list(ARRAY_COPY_ROWS.items()) + list(
                BYTE_COPY_ROWS.items()) + list(BULK_ROWS.items()):
            for got in ((want_a - 1, want_r), (want_a + 1, want_r),
                        (want_a, want_r + 1), (99, 99), (0, 99)):
                if got == (want_a, want_r):
                    continue
                self.assertFalse(model_checked(want_a, want_r, got[0], got[1]),
                                 "mirror admits %s/%s" % (op, got))

    def test_model_oracles_refuse_corrupt_edges(self) -> None:
        for args in ((5, -1, 1), (5, 0, -1), (5, 3, 3), (5, 6, 0),
                     (5, 0, 6), (-1, 0, 0)):
            with self.assertRaises(_Refused, msg="model admits %s" % (args,)):
                model_copy_range(*args)
        for args in ((16, 0, -1), (16, -1, 0), (16, 17, 0), (16, 0, 17),
                     (16, 17, 8), (16, 0, 2**63 - 1)):
            with self.assertRaises(_Refused, msg="model admits %s" % (args,)):
                model_set_range(*args)


if __name__ == "__main__":
    unittest.main()
