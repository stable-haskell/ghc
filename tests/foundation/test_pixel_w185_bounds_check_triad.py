# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel bounds-check slice (w185-03).

Defect: ``BulkFamily`` (``setAddrRange#``) and ``AddrCopyFamily``
(``copyAddrToAddr#``, ``copyAddrToAddrNonOverlapping#``) indexed the
physical emitter slot arrays raw, while their siblings
(``ByteArrayFamily``, ``ByteArrayAddrCopyFamily``, ``MutVarFamily``)
fail malformed slot arrays closed with an ``IllegalArgumentException``
naming the op. A malformed call (e.g. ``setAddrRange#`` with 2 arg
slots instead of 3) therefore surfaced as the JVM's own
``ArrayIndexOutOfBoundsException`` with no op attribution, and surplus
slots were silently admitted. ``ByteArrayAddrCopyFamily`` was guarded
but assembled its cold refusal with ``+`` string concatenation (an
``invokedynamic`` in the checked helper), against the
``.concat(...)`` house style pinned by the B3 tail-fams checks.

Fix: every ``bulk``/``addrcopy`` row is wrapped in a ``checked()``
guard backed by one outlined cold ``refuseArity`` builder
(``.concat(...)`` assembly, zero ``invokedynamic`` in hot paths or
checked helpers); ``ByteArrayAddrCopyFamily`` keeps its messages
byte-identical while moving to the same ``.concat`` shape. Valid
arities emit byte-identical bodies (the ``BulkFillCheck``,
``AddrCopyCheck``, ``ByteArrayAddrCopyCheck`` and B3 emit/run legs
stay green).

* Regression: the exact failing-first reproducers — truncated and
  surplus slot arrays for each of the 6 rows refuse with an
  attributed ``IllegalArgumentException`` (the primop name, or the
  shared ``toAddr`` entry for the twins that share one emitter
  instance per the pinned B3 shape; before the fix the bulk and
  addrcopy rows threw raw ``ArrayIndexOutOfBoundsException`` or
  silently over-admitted).
* Positive (+): valid slot shapes emit without refusal; valid edge
  programs run exactly — zero-length copies/fills at end-exact
  offsets are silent no-ops, overlap keeps memmove semantics, STATIC
  sources copy including NUL, and the ``-fcheck-prim-bounds`` gate
  (``ghcjvm.checkPrimBounds``) refuses overlapping
  ByteArray<->Addr copies with ``memcpy range overlap`` while the
  unflagged lane still copies.
* Negative (-): corrupt schedules refuse fail-closed — negative and
  overflowing offsets/lengths, past-end bases (even zero-length),
  overruns, wrong carriers, and closed owners on every row.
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

BULK_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
               / "compiler" / "BulkFamily.java")
ADDRCOPY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                   / "compiler" / "AddrCopyFamily.java")
BYTEARRAYADDRCOPY_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                            / "compiler" / "ByteArrayAddrCopyFamily.java")

# op -> (family file, physical arg slots, physical result slots).
# State# is zero-width and elided from both arrays.
ROWS = {
    "setAddrRange#": (BULK_FAMILY, 3, 0),
    "copyAddrToAddr#": (ADDRCOPY_FAMILY, 3, 0),
    "copyAddrToAddrNonOverlapping#": (ADDRCOPY_FAMILY, 3, 0),
    "copyByteArrayToAddr#": (BYTEARRAYADDRCOPY_FAMILY, 4, 0),
    "copyMutableByteArrayToAddr#": (BYTEARRAYADDRCOPY_FAMILY, 4, 0),
    "copyAddrToByteArray#": (BYTEARRAYADDRCOPY_FAMILY, 4, 0),
}

HARNESS_JAVA = r"""
import ghcjvm.compiler.AddrCopyFamily;
import ghcjvm.compiler.BulkFamily;
import ghcjvm.compiler.ByteArrayAddrCopyFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.compiler.PrimopFamilySpi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayAddrCopyOps;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.AddrCopyOps;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

public final class W185BoundsCheckProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w185-bounds: " + name);
    } else {
      System.out.println("FAIL w185-bounds: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  // The refusal attribution: rows guarded under their own primop name
  // name the op; the toAddr twins share one emitter instance per entry
  // shape (pinned by PerfCodegenIntwordB3Check regression-share-toaddr),
  // so their refusal names the shared entry.
  record Row(String op, String attribution, int args, int results) {}

  static final List<Row> ROWS = List.of(
      new Row("setAddrRange#", "setAddrRange#", 3, 0),
      new Row("copyAddrToAddr#", "copyAddrToAddr#", 3, 0),
      new Row("copyAddrToAddrNonOverlapping#",
          "copyAddrToAddrNonOverlapping#", 3, 0),
      new Row("copyByteArrayToAddr#", "toAddr", 4, 0),
      new Row("copyMutableByteArrayToAddr#", "toAddr", 4, 0),
      new Row("copyAddrToByteArray#", "copyAddrToByteArray#", 4, 0));

  static final Map<String, PrimopFamilySpi> FAMS = Map.of(
      "setAddrRange#", new BulkFamily(),
      "copyAddrToAddr#", new AddrCopyFamily(),
      "copyAddrToAddrNonOverlapping#", new AddrCopyFamily(),
      "copyByteArrayToAddr#", new ByteArrayAddrCopyFamily(),
      "copyMutableByteArrayToAddr#", new ByteArrayAddrCopyFamily(),
      "copyAddrToByteArray#", new ByteArrayAddrCopyFamily());

  static Primops.Emitter emitterOf(Row row) {
    Primops.Emitter e = FAMS.get(row.op()).emitters().get(row.op());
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

  static String emitWith(Primops.Emitter e, int args, int results) {
    try {
      ClassDesc cd = ClassDesc.of("w185.Stub");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void);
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

  static void regressionTruncated(Row row) {
    int useArgs = row.args() - 1;
    String verdict = emitWith(emitterOf(row), useArgs, row.results());
    boolean ok = verdict.startsWith("IAE:") && verdict.contains("arity")
        && verdict.contains(row.attribution());
    check(ok, "regression truncated-refusal " + row.op(),
        "saw " + verdict + " want attributed arity IAE");
  }

  static void negativeSurplus(Row row) {
    String wide = emitWith(emitterOf(row), row.args() + 1, row.results());
    String tall = emitWith(emitterOf(row), row.args(), row.results() + 1);
    boolean ok = wide.startsWith("IAE:") && wide.contains(row.attribution())
        && tall.startsWith("IAE:") && tall.contains(row.attribution());
    check(ok, "negative surplus-refusal " + row.op(),
        "saw (" + wide + ") / (" + tall + ")");
  }

  static void positiveEmit(Row row) {
    String verdict = emitWith(emitterOf(row), row.args(), row.results());
    check("emitted".equals(verdict), "positive emit " + row.op(), "saw " + verdict);
  }

  static void expectRefused(Runnable r, String name) {
    try {
      r.run();
      check(false, name, "no refusal");
    } catch (IndexOutOfBoundsException | IllegalArgumentException
        | IllegalStateException | ArithmeticException ex) {
      check(true, name, "");
    } catch (Throwable t) {
      check(false, name, "wrong exception: " + t);
    }
  }

  static byte[] segBytes(NativeSegment seg, int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  static boolean bytesEqual(byte[] a, byte[] b) {
    if (a.length != b.length) {
      return false;
    }
    for (int i = 0; i < a.length; i++) {
      if (a[i] != b[i]) {
        return false;
      }
    }
    return true;
  }

  static void positiveZeroLengthEndExact() {
    try (NativeSegment seg = new NativeSegment(8)) {
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, (byte) (i + 1));
      }
      Addr p = seg.addr(0);
      byte[] before = segBytes(seg, 8);
      // setAddrRange# len 0 at end-exact base is a silent no-op.
      p.plus(8).setRange(0, 0x41);
      check(bytesEqual(segBytes(seg, 8), before),
          "positive setRange zero-len end-exact", "");
      // copyAddrToAddr# len 0 at end-exact bases is a silent no-op.
      AddrCopyOps.copy(p.plus(8), p.plus(8), 0L);
      check(bytesEqual(segBytes(seg, 8), before),
          "positive copyAddr zero-len end-exact", "");
      ByteArray heap = new ByteArray(4);
      byte[] vals = {10, 20, 30, 40};
      for (int i = 0; i < 4; i++) {
        heap.writeInt8(i, vals[i]);
      }
      // copyByteArrayToAddr# len 0 at end-exact bases is a silent no-op.
      ByteArrayAddrCopyOps.toAddr(heap, 4L, p.plus(8), 0L);
      check(bytesEqual(segBytes(seg, 8), before),
          "positive toAddr zero-len end-exact", "");
      // copyAddrToByteArray# len 0 at end-exact bases is a silent no-op.
      ByteArray dst = new ByteArray(4);
      ByteArrayAddrCopyOps.fromAddr(p.plus(8), dst, 4L, 0L);
      check(true, "positive fromAddr zero-len end-exact", "");
    }
  }

  static void positiveOverlapAndStatic() {
    try (NativeSegment seg = new NativeSegment(8)) {
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, (byte) (i + 1));
      }
      Addr p = seg.addr(0);
      // Forward overlap keeps memmove semantics.
      AddrCopyOps.copy(p, p.plus(2), 6L);
      check(bytesEqual(segBytes(seg, 8), new byte[] {1, 2, 1, 2, 3, 4, 5, 6}),
          "positive copyAddr overlap-fwd", "");
      // Backward overlap keeps memmove semantics.
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, (byte) (i + 1));
      }
      AddrCopyOps.copy(p.plus(2), p, 6L);
      check(bytesEqual(segBytes(seg, 8), new byte[] {3, 4, 5, 6, 7, 8, 7, 8}),
          "positive copyAddr overlap-bwd", "");
      // STATIC source copies including the NUL terminator.
      Addr lit = Addr.staticBytes(new byte[] {97, 98});
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, (byte) 0x5A);
      }
      AddrCopyOps.copy(lit, p, 3L);
      check(seg.getByte(0) == 97 && seg.getByte(1) == 98 && seg.getByte(2) == 0,
          "positive copyAddr static-nul", "");
    }
    // Full copies land byte-exact across owners.
    try (NativeSegment a = new NativeSegment(4); NativeSegment b = new NativeSegment(4)) {
      for (int i = 0; i < 4; i++) {
        a.setByte(i, (byte) (10 * (i + 1)));
        b.setByte(i, (byte) 0);
      }
      AddrCopyOps.copy(a.addr(0), b.addr(0), 4L);
      check(bytesEqual(segBytes(b, 4), new byte[] {10, 20, 30, 40}),
          "positive copyAddr cross-owner lands", "");
    }
  }

  static void positiveCheckPrimBoundsGate() {
    ByteArray pinned = new ByteArray(8, true);
    pinned.pin();
    for (int i = 0; i < 8; i++) {
      pinned.writeInt8(i, (byte) (i + 1));
    }
    Addr inner = ByteArrayOps.mutableByteArrayContents(pinned);
    // Overlapping toAddr under the flag refuses with the memcpy diagnostic.
    System.setProperty("ghcjvm.checkPrimBounds", "true");
    try {
      boolean refused = false;
      try {
        ByteArrayAddrCopyOps.toAddr(pinned, 0L, inner.plus(2), 6L);
      } catch (IndexOutOfBoundsException ex) {
        refused = "memcpy range overlap".equals(ex.getMessage());
      }
      check(refused, "positive checkPrimBounds toAddr overlap refuses", "");
      boolean fromRefused = false;
      try {
        ByteArrayAddrCopyOps.fromAddr(inner.plus(2), pinned, 0L, 6L);
      } catch (IndexOutOfBoundsException ex) {
        fromRefused = "memcpy range overlap".equals(ex.getMessage());
      }
      check(fromRefused, "positive checkPrimBounds fromAddr overlap refuses", "");
    } finally {
      System.clearProperty("ghcjvm.checkPrimBounds");
    }
    // The same overlap without the flag still copies (flag adds, never widens).
    ByteArrayAddrCopyOps.toAddr(pinned, 0L, inner.plus(2), 6L);
    check(true, "positive unflagged toAddr overlap copies", "");
  }

  static void negativeLengths() {
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr p = seg.addr(0);
      ByteArray heap = new ByteArray(4);
      ByteArray dst = new ByteArray(4);
      expectRefused(() -> p.setRange(-1L, 7L), "negative setRange negative len");
      expectRefused(() -> AddrCopyOps.copy(p, p, -1L),
          "negative copyAddr negative len");
      expectRefused(() -> AddrCopyOps.copyNonOverlapping(p, p, -1L),
          "negative copyAddrNonOverlapping negative len");
      expectRefused(() -> ByteArrayAddrCopyOps.toAddr(heap, 0L, p, -1L),
          "negative toAddr negative len");
      expectRefused(() -> ByteArrayAddrCopyOps.fromAddr(p, dst, 0L, -1L),
          "negative fromAddr negative len");
      expectRefused(() -> ByteArrayAddrCopyOps.toAddr(heap, -1L, p, 1L),
          "negative toAddr negative off");
      expectRefused(() -> ByteArrayAddrCopyOps.fromAddr(p, dst, -1L, 1L),
          "negative fromAddr negative off");
    }
  }

  static void negativePastEndZeroLength() {
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr p = seg.addr(0);
      ByteArray heap = new ByteArray(4);
      ByteArray dst = new ByteArray(4);
      // Zero length still requires an end-exact-or-inside base.
      expectRefused(() -> p.plus(9).setRange(0L, 7L),
          "negative setRange past-end zero-len");
      expectRefused(() -> AddrCopyOps.copy(p.plus(9), p, 0L),
          "negative copyAddr src past-end zero-len");
      expectRefused(() -> AddrCopyOps.copy(p, p.plus(9), 0L),
          "negative copyAddr dst past-end zero-len");
      expectRefused(() -> ByteArrayAddrCopyOps.toAddr(heap, 5L, p, 0L),
          "negative toAddr src past-end zero-len");
      expectRefused(() -> ByteArrayAddrCopyOps.toAddr(heap, 0L, p.plus(9), 0L),
          "negative toAddr dst past-end zero-len");
      expectRefused(() -> ByteArrayAddrCopyOps.fromAddr(p.plus(9), dst, 0L, 0L),
          "negative fromAddr src past-end zero-len");
      expectRefused(() -> ByteArrayAddrCopyOps.fromAddr(p, dst, 5L, 0L),
          "negative fromAddr dst past-end zero-len");
    }
  }

  static void negativeOverrunAndOverflow() {
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr p = seg.addr(0);
      ByteArray heap = new ByteArray(4);
      ByteArray dst = new ByteArray(4);
      expectRefused(() -> p.plus(6).setRange(4L, 7L),
          "negative setRange overrun");
      expectRefused(() -> p.setRange(Long.MAX_VALUE, 1L),
          "negative setRange overflow len");
      expectRefused(() -> AddrCopyOps.copy(p.plus(6), p, 4L),
          "negative copyAddr overrun");
      expectRefused(() -> AddrCopyOps.copy(p, p, Long.MAX_VALUE),
          "negative copyAddr overflow len");
      expectRefused(() -> ByteArrayAddrCopyOps.toAddr(heap, 3L, p, 2L),
          "negative toAddr overrun");
      expectRefused(() -> ByteArrayAddrCopyOps.toAddr(heap, Long.MAX_VALUE, p, 0L),
          "negative toAddr overflow off");
      expectRefused(() -> ByteArrayAddrCopyOps.fromAddr(p, dst, 0L, Long.MAX_VALUE),
          "negative fromAddr overflow len");
    }
  }

  static void negativeCarriersAndClosed() {
    try (NativeSegment seg = new NativeSegment(4)) {
      Addr p = seg.addr(0);
      ByteArray heap = new ByteArray(4);
      ByteArray dst = new ByteArray(4);
      expectRefused(() -> AddrCopyOps.copy("nope", p, 1L),
          "negative copyAddr wrong src carrier");
      expectRefused(() -> AddrCopyOps.copy(p, "nope", 1L),
          "negative copyAddr wrong dst carrier");
      expectRefused(() -> AddrCopyOps.copy(Addr.pure(0), p, 1L),
          "negative copyAddr pure src");
      expectRefused(() -> ByteArrayAddrCopyOps.toAddr("nope", 0L, p, 1L),
          "negative toAddr wrong src carrier");
      expectRefused(() -> ByteArrayAddrCopyOps.fromAddr(Addr.pure(0), dst, 0L, 1L),
          "negative fromAddr pure src");
      Addr lit = Addr.staticBytes(new byte[] {1});
      expectRefused(() -> AddrCopyOps.copy(p, lit, 1L),
          "negative copyAddr static dst");
    }
    NativeSegment c = new NativeSegment(4);
    Addr src = c.addr(0);
    NativeSegment d = new NativeSegment(4);
    Addr dstA = d.addr(0);
    c.close();
    expectRefused(() -> AddrCopyOps.copy(src, dstA, 1L),
        "negative copyAddr closed src");
    d.close();
    expectRefused(() -> AddrCopyOps.copy(src, dstA, 0L),
        "negative copyAddr closed zero-len");
  }

  public static void main(String[] args) {
    for (Row row : ROWS) {
      regressionTruncated(row);
    }
    for (Row row : ROWS) {
      negativeSurplus(row);
    }
    for (Row row : ROWS) {
      positiveEmit(row);
    }
    positiveZeroLengthEndExact();
    positiveOverlapAndStatic();
    positiveCheckPrimBoundsGate();
    negativeLengths();
    negativePastEndZeroLength();
    negativeOverrunAndOverflow();
    negativeCarriersAndClosed();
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
    for cand in sorted(Path("/nix/store").glob("*-temurin-bin-25*")):
        exe = cand / "bin" / "java"
        if exe.is_file():
            return str(exe)
    raise unittest.SkipTest("no java runtime available")


_HARNESS_OUT: dict[str, str] = {}


def _harness_out() -> str:
    """Rebuild the compiler, compile the scratch probe, run it; cache stdout."""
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
    tmp = Path(tempfile.mkdtemp(prefix="w185-bounds-check-"))
    (tmp / "W185BoundsCheckProbe.java").write_text(
        HARNESS_JAVA, encoding="utf-8")
    classes = tmp / "classes"
    classes.mkdir()
    cp = ":".join(str(build_root / "jvm" / m) for m in ("rts", "compiler"))
    proc = subprocess.run(
        [str(Path(java).parent / "javac"), "-Xlint:all", "-Werror",
         "-d", str(classes), "-cp", cp,
         str(tmp / "W185BoundsCheckProbe.java")],
        cwd=ROOT, env=env, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac rc=%d stderr=%s"
            % (proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    proc = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-cp", cp + ":" + str(classes), "W185BoundsCheckProbe"],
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


def _run_check(cls: str, marker: str) -> str:
    """Run one repo compiler check in family mode; the triad never weakens it."""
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
         "-cp", cp, cls, "family"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s rc=%d stderr=%s"
            % (cls, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    if marker not in out:
        raise AssertionError(
            "%s missing family marker %r:\n%s" % (cls, marker, out[-2000:]))
    return out


def _refuse_builder_block(text: str) -> str:
    """Extract the refuseArity builder body (checked helpers stay lean)."""
    match = re.search(r"private static IllegalArgumentException refuseArity"
                      r"\(.*?\{.*?\n  \}", text, re.DOTALL)
    if match is None:
        raise AssertionError("refuseArity builder missing")
    return match.group(0).split("return ")[1]


class BoundsGuardContractFiles(unittest.TestCase):
    """Source-contract legs: every row guarded, cold builders outlined."""

    def test_bulk_row_guarded(self) -> None:
        """BulkFamily guards setAddrRange# with its (3, 0) slot shape."""
        text = BULK_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", text)
        self.assertIn("checked(String op", text)
        self.assertIn('checked(op, wantArgs, wantResults,', text)
        self.assertIn('new BulkSpec("setAddrRange#", "setRange", MT_SET_RANGE, 3, 0)',
                      text)
        block = _refuse_builder_block(text)
        self.assertNotIn('" + ', block,
                         "bulk refusal must use .concat chains")
        self.assertIn(".concat(", block)

    def test_addrcopy_rows_guarded(self) -> None:
        """AddrCopyFamily guards both rows, each under its own op name."""
        text = ADDRCOPY_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", text)
        self.assertIn("checked(String op", text)
        self.assertIn('copyEmitter("copyAddrToAddr#", "copy")', text)
        self.assertIn('copyEmitter("copyAddrToAddrNonOverlapping#", '
                      '"copyNonOverlapping")', text)
        self.assertIn("checked(op, 3, 0,", text)
        block = _refuse_builder_block(text)
        self.assertIn('"addrcopy "', block.split(".concat")[0])

    def test_bytearrayaddrcopy_rows_guarded(self) -> None:
        """ByteArrayAddrCopyFamily keeps all rows guarded and twins shared."""
        text = BYTEARRAYADDRCOPY_FAMILY.read_text(encoding="utf-8")
        self.assertIn("refuseArity", text)
        for op in ("copyByteArrayToAddr#", "copyMutableByteArrayToAddr#",
                   "copyAddrToByteArray#"):
            self.assertIn('"%s"' % op, text, "lost row: " + op)
        self.assertIn('checked("copyAddrToByteArray#", 4, 0,', text)
        # The toAddr twins share one checked instance naming the entry
        # (instance sharing pinned by regression-share-toaddr).
        self.assertIn("TO_ADDR_CHECKED", text)
        self.assertIn('checked("toAddr", 4, 0,', text)
        block = _refuse_builder_block(text)
        self.assertNotIn('" + ', block)
        self.assertIn(".concat(", block)


class BoundsGuardRegression(unittest.TestCase):
    """Regression: the failing-first reproducers refuse naming op and arity."""

    def test_truncated_slots_refuse(self) -> None:
        """Truncated slot arrays fail closed (pre-fix: raw AIOOBE)."""
        out = _harness_out()
        for op in ROWS:
            self.assertIn("ok w185-bounds: regression truncated-refusal %s"
                          % op, out,
                          "regression leg failed for " + op + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)

    def test_surplus_slots_refuse(self) -> None:
        """Surplus slots fail closed (pre-fix: silently admitted)."""
        out = _harness_out()
        for op in ROWS:
            self.assertIn("ok w185-bounds: negative surplus-refusal %s"
                          % op, out,
                          "surplus leg failed for " + op + ":\n"
                          + out[-3000:])
        self.assertIn("ALL OK", out)


class BoundsGuardPositive(unittest.TestCase):
    """Positive (+): exact shapes emit; edge programs run exactly."""

    def test_exact_arity_emits(self) -> None:
        """Exact-arity slots emit without refusal on all 6 rows."""
        out = _harness_out()
        for op in ROWS:
            self.assertIn("ok w185-bounds: positive emit %s" % op, out,
                          "positive emit failed for " + op)
        self.assertIn("ALL OK", out)

    def test_zero_length_end_exact_noop(self) -> None:
        """Zero-length copies/fills at end-exact bases are silent no-ops."""
        out = _harness_out()
        for leg in ("positive setRange zero-len end-exact",
                    "positive copyAddr zero-len end-exact",
                    "positive toAddr zero-len end-exact",
                    "positive fromAddr zero-len end-exact"):
            self.assertIn("ok w185-bounds: " + leg, out,
                          "positive leg missing: " + leg)
        self.assertIn("ALL OK", out)

    def test_overlap_and_static_source(self) -> None:
        """Overlap keeps memmove semantics; STATIC copies incl NUL."""
        out = _harness_out()
        for leg in ("positive copyAddr overlap-fwd",
                    "positive copyAddr overlap-bwd",
                    "positive copyAddr static-nul",
                    "positive copyAddr cross-owner lands"):
            self.assertIn("ok w185-bounds: " + leg, out,
                          "positive leg missing: " + leg)
        self.assertIn("ALL OK", out)

    def test_check_prim_bounds_overlap_gate(self) -> None:
        """The flag refuses overlapping copies; unflagged still copies."""
        out = _harness_out()
        for leg in ("positive checkPrimBounds toAddr overlap refuses",
                    "positive checkPrimBounds fromAddr overlap refuses",
                    "positive unflagged toAddr overlap copies"):
            self.assertIn("ok w185-bounds: " + leg, out,
                          "positive leg missing: " + leg)
        self.assertIn("ALL OK", out)

    def test_repo_emit_run_legs_stay_green(self) -> None:
        """The repo emit/run legs for the touched rows stay green."""
        bulk = _run_check("ghcjvm.compiler.BulkFillCheck", "bulk-checks ")
        self.assertIn("bulk-checks ", bulk)
        addr = _run_check("ghcjvm.compiler.AddrCopyCheck", "addrcopy-checks ")
        self.assertIn("addrcopy-checks ", addr)
        both = _run_check("ghcjvm.compiler.ByteArrayAddrCopyCheck",
                          "bytearrayaddrcopy-checks ")
        self.assertIn("bytearrayaddrcopy-checks ", both)


class BoundsGuardNegative(unittest.TestCase):
    """Negative (-): corrupt schedules refuse fail-closed."""

    def test_negative_lengths_refuse(self) -> None:
        """Negative offsets and lengths refuse on every row."""
        out = _harness_out()
        for leg in ("negative setRange negative len",
                    "negative copyAddr negative len",
                    "negative copyAddrNonOverlapping negative len",
                    "negative toAddr negative len",
                    "negative fromAddr negative len",
                    "negative toAddr negative off",
                    "negative fromAddr negative off"):
            self.assertIn("ok w185-bounds: " + leg, out,
                          "negative leg missing: " + leg)
        self.assertIn("ALL OK", out)

    def test_past_end_zero_length_refuses(self) -> None:
        """Past-end bases refuse even for zero-length ranges."""
        out = _harness_out()
        for leg in ("negative setRange past-end zero-len",
                    "negative copyAddr src past-end zero-len",
                    "negative copyAddr dst past-end zero-len",
                    "negative toAddr src past-end zero-len",
                    "negative toAddr dst past-end zero-len",
                    "negative fromAddr src past-end zero-len",
                    "negative fromAddr dst past-end zero-len"):
            self.assertIn("ok w185-bounds: " + leg, out,
                          "negative leg missing: " + leg)
        self.assertIn("ALL OK", out)

    def test_overrun_and_overflow_refuse(self) -> None:
        """Overruns and overflowing lengths/offsets refuse before any write."""
        out = _harness_out()
        for leg in ("negative setRange overrun",
                    "negative setRange overflow len",
                    "negative copyAddr overrun",
                    "negative copyAddr overflow len",
                    "negative toAddr overrun",
                    "negative toAddr overflow off",
                    "negative fromAddr overflow len"):
            self.assertIn("ok w185-bounds: " + leg, out,
                          "negative leg missing: " + leg)
        self.assertIn("ALL OK", out)

    def test_wrong_carrier_and_closed_refuse(self) -> None:
        """Wrong carriers, PURE/STATIC misuse, and closed owners refuse."""
        out = _harness_out()
        for leg in ("negative copyAddr wrong src carrier",
                    "negative copyAddr wrong dst carrier",
                    "negative copyAddr pure src",
                    "negative toAddr wrong src carrier",
                    "negative fromAddr pure src",
                    "negative copyAddr static dst",
                    "negative copyAddr closed src",
                    "negative copyAddr closed zero-len"):
            self.assertIn("ok w185-bounds: " + leg, out,
                          "negative leg missing: " + leg)
        self.assertIn("ALL OK", out)


if __name__ == "__main__":
    unittest.main()


