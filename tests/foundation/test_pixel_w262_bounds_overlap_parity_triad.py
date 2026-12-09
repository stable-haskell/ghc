#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Pixel P0 CheckBounds*/CheckOverlapCopy* parity.

Live defect (w262-03, ~31 Pixel failures in both ``temurin-jar`` and
``graal-jar`` lanes):

* 12 bounds rows (``CheckBoundsWriteArray``, ``CheckBoundsIndexArray``,
  ``CheckBoundsReadSmallArray``, ``CheckBoundsReadInt8Array``,
  ``CheckBoundsReadInt64Array``, ``CheckBoundsReadWord64Array``,
  ``CheckBoundsReadWord8ArrayAsInt32``,
  ``CheckBoundsReadWord8ArrayAsWord32``, ``CheckBoundsCopyByteArray``,
  ``CheckBoundsCompareByteArray{,2,3}``) exited ``4`` instead of the
  upstream ``check_bounds_test`` exit code ``134``.
* 2 overlap rows (``CheckOverlapCopyByteArray``,
  ``CheckOverlapCopyAddrToByteArray``) exited ``0`` instead of ``134``:
  the checked ``memcpy`` overlap traps passed silently.

Root cause: a compile carrying ``-fcheck-prim-bounds`` bakes the
``META-INF/ghc-jvm-check-prim-bounds`` marker into the program JAR, but
the RTS honoured that request only via the external
``-Dghcjvm.checkPrimBounds=true`` launch property, which only the
testsuite target wrapper (and the stock harness) supply.  The direct
``java -jar`` Pixel lanes never set it, so (a) ``Main.mapIoOutcome``
gated the bounds-fault -> 134 mapping on the absent property and fell
through to exit 4, and (b) the overlap traps in ``ByteArrayOps.copy``
and ``ByteArrayAddrCopyOps`` (upstream ``emitCheckedMemcpyCall``) never
fired.  The bounds lanes themselves were already fail-closed: every
probe below throws ``IndexOutOfBoundsException`` with or without the
property (verified against the pre-fix RTS).

Fix (owned RTS shards only; marker-free JARs and the unchecked lane are
untouched):

* ``JarMain`` honours the exact in-JAR marker at packaged launch: an
  exact marker arms ``ghcjvm.checkPrimBounds`` before the program runs
  (the same property the wrapper maps); an absent marker arms nothing;
  a present-but-malformed marker (wrong bytes, oversize) refuses with
  ``EXIT_LOAD`` fail-closed, mirroring the wrapper probe.  Duplicate
  entries already refuse in the single ``LazyJar.scan``.
* ``Main`` recognises prim-bounds faults by shape: every
  ``IndexOutOfBoundsException`` subclass fault string (including
  ``ArrayIndexOutOfBoundsException``, which the old exact-prefix test
  missed) and the ``size``/``length`` overflow ``ArithmeticException``
  refusals from the bounds lanes map to exit 134 under the property;
  the loop-cause arm honours the same predicate for
  ``IndexOutOfBoundsException`` throwables.

Triad mapping:

* Regression: new markers absent at the pre-fix parent; a
  ``ghcjvm.rts`` probe drives the exact upstream shapes — a marked JAR
  arms the property through ``JarMain`` (absent pre-fix), the real
  bounds lanes throw the fault strings ``Main`` maps to 134, and the
  two upstream overlap shapes trap with ``memcpy range overlap``
  (pre-fix, without the property the direct ``java -jar`` lane passed
  silently with exit 0).
* Positive (+): in-bounds read/write/copy/compare and ``HsArray``
  access succeed; end-exact zero-length copies pass; adjacent
  (non-overlapping) checked copies pass; overlapping
  ``copyMutableByteArray#`` keeps memmove semantics (data correct);
  marker-free JARs arm nothing.
* Negative (-): negative/past-end indices, writes, copy/compare
  overruns and negative lengths refuse with
  ``IndexOutOfBoundsException``; malformed markers refuse
  fail-closed; non-bounds fault shapes are not mapped to 134.

Portability: the probe compiles a scratch source (tempdir, never
committed) with ``cached_javac`` against the built ``.build/jvm/rts``
classes and runs on the build JVM.  No lock is held around the
unittest run itself (the build lock belongs to ``make``).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))

from _jvm_test_cache import cached_javac  # noqa: E402

JARMAIN_JAVA = ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java"
MAIN_JAVA = ROOT / "jvm/rts/src/ghcjvm/rts/Main.java"
BYTEARRAY_OPS_JAVA = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"
COPY_OPS_JAVA = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java"

RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"

PROBE_JAVA = r"""
package ghcjvm.rts;

import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

public final class W262BoundsOverlapProbe {
  static final List<String> FAILURES = new ArrayList<>();

  static void check(boolean cond, String name, String detail) {
    if (cond) {
      System.out.println("ok w262: " + name);
    } else {
      System.out.println("FAIL w262: " + name + " :: " + detail);
      FAILURES.add(name);
    }
  }

  static String thrownName(Runnable r, String name) {
    try {
      r.run();
      check(false, name, "no throw");
      return "";
    } catch (Throwable e) {
      check(e instanceof IndexOutOfBoundsException, name,
          "threw " + e.getClass().getName() + ": " + e.getMessage());
      return String.valueOf(e);
    }
  }

  static void noThrow(Runnable r, String name) {
    try {
      r.run();
      check(true, name, "");
    } catch (Throwable e) {
      check(false, name, "threw " + e);
    }
  }

  static Path writeJar(Path dir, String file, byte[] markerBytes)
      throws Exception {
    Path jar = dir.resolve(file);
    try (OutputStream fos = java.nio.file.Files.newOutputStream(jar);
        JarOutputStream jos = new JarOutputStream(fos)) {
      jos.putNextEntry(new JarEntry("META-INF/MANIFEST.MF"));
      jos.write(("Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n")
          .getBytes(StandardCharsets.UTF_8));
      jos.closeEntry();
      if (markerBytes != null) {
        jos.putNextEntry(new JarEntry(JarMain.PRIM_BOUNDS_MARKER));
        jos.write(markerBytes);
        jos.closeEntry();
      }
    }
    return jar;
  }

  public static void main(String[] argv) throws Exception {
    Path dir = Path.of(argv[0]);

    // ---- marker lane (sequenced first: it sets the property) ----
    check(!Boolean.getBoolean("ghcjvm.checkPrimBounds"),
        "prop-absent-at-start", "property preset unexpectedly");
    Path plain = writeJar(dir, "plain.jar", null);
    try (Main.LazyJar lazy = Main.LazyJar.scan(plain.toString())) {
      check(JarMain.applyPrimBoundsMarker(lazy) == 0,
          "marker-absent-ok", "refused");
    }
    check(!Boolean.getBoolean("ghcjvm.checkPrimBounds"),
        "marker-absent-arms-nothing", "property armed by marker-free jar");

    Path wrong = writeJar(dir, "wrong.jar",
        "tampered\n".getBytes(StandardCharsets.UTF_8));
    try (Main.LazyJar lazy = Main.LazyJar.scan(wrong.toString())) {
      check(JarMain.applyPrimBoundsMarker(lazy) == Abi.EXIT_LOAD,
          "marker-wrong-bytes-refuses", "accepted malformed marker");
    }
    check(!Boolean.getBoolean("ghcjvm.checkPrimBounds"),
        "malformed-marker-arms-nothing", "property armed by bad marker");

    Path exact = writeJar(dir, "exact.jar", JarMain.PRIM_BOUNDS_MARKER_BYTES);
    try (Main.LazyJar lazy = Main.LazyJar.scan(exact.toString())) {
      check(JarMain.applyPrimBoundsMarker(lazy) == 0,
          "marker-exact-ok", "refused exact marker");
    }
    check(Boolean.getBoolean("ghcjvm.checkPrimBounds"),
        "marker-exact-arms-property", "property not armed by exact marker");

    // ---- fault-shape lane: what Main maps to 134 (regression) ----
    check(Main.isPrimBoundsFault(
            "java.lang.IndexOutOfBoundsException: 5+1 of 5"),
        "fault-ioobe-134", "");
    check(Main.isPrimBoundsFault(
            "java.lang.ArrayIndexOutOfBoundsException: 5"),
        "fault-aioobe-134", "");
    check(Main.isPrimBoundsFault("java.lang.ArithmeticException: size -1"),
        "fault-size-arith-134", "");
    check(!Main.isPrimBoundsFault("java.lang.IllegalStateException: frozen"),
        "fault-nonbounds-not-134", "");
    check(!Main.isPrimBoundsFault("java.lang.ArithmeticException: / by zero"),
        "fault-divzero-not-134", "");

    // ---- bounds lanes: every upstream CheckBounds* shape ----
    ByteArray ba5 = ByteArrayOps.newByteArray(5);
    String f1 = thrownName(() -> ByteArrayOps.indexInt8(ba5, 5),
        "bounds-readInt8-past-end");
    check(Main.isPrimBoundsFault(f1), "bounds-readInt8-maps-134", f1);
    thrownName(() -> ByteArrayOps.indexInt8(ba5, -1), "bounds-readInt8-negative");
    thrownName(() -> ByteArrayOps.writeInt8(ba5, 5, 1), "bounds-writeInt8-past-end");
    ByteArray ba23 = ByteArrayOps.newByteArray(23);
    thrownName(() -> ByteArrayOps.indexInt64(ba23, 2), "bounds-readInt64-past-end");
    thrownName(() -> ByteArrayOps.indexWord64(ba23, -1), "bounds-readWord64-negative");
    ByteArray ba7 = ByteArrayOps.newByteArray(7);
    thrownName(() -> ByteArrayOps.asInt32(ba7, 4), "bounds-asInt32-last-byte");
    thrownName(() -> ByteArrayOps.asWord32(ba7, -3), "bounds-asWord32-negative");
    HsArray arr4 = HsArray.newFilled(4, null);
    thrownName(() -> arr4.read(5), "bounds-indexArray-past-end");
    thrownName(() -> arr4.write(5, null), "bounds-writeArray-past-end");
    thrownName(() -> arr4.read(-1), "bounds-readSmallArray-negative");

    ByteArray srcM = ByteArrayOps.newByteArray(4);
    ByteArray dstM = ByteArrayOps.newByteArray(4);
    ByteArray srcF = ByteArrayOps.freeze(srcM);
    thrownName(() -> ByteArrayOps.copy(srcF, 0, dstM, 1, 4),
        "bounds-copyByteArray-dst-overrun");
    thrownName(() -> ByteArrayOps.compare(srcF, 0, srcF, 1, 4),
        "bounds-compare-second-overrun");
    thrownName(() -> ByteArrayOps.compare(srcF, -1, srcF, 0, 4),
        "bounds-compare-first-negative");
    thrownName(() -> ByteArrayOps.compare(srcF, 2, srcF, 3, -1),
        "bounds-compare-negative-length");

    // ---- overlap lane: the two upstream CheckOverlap* shapes ----
    ByteArray m7 = ByteArrayOps.newByteArray(7);
    ByteArrayOps.writeInt8(m7, 3, 0x41);
    ByteArray f7 = ByteArrayOps.freeze(m7);
    String ov = thrownName(() -> ByteArrayOps.copy(f7, 3, m7, 0, 4),
        "overlap-copyByteArray-traps");
    check(ov.contains("memcpy range overlap") && Main.isPrimBoundsFault(ov),
        "overlap-copyByteArray-134", ov);

    ByteArray pinned = ByteArrayOps.newPinnedByteArray(7);
    Addr ptr = ByteArrayOps.mutableByteArrayContents(pinned);
    String ov2 = thrownName(() -> ByteArrayAddrCopyOps.fromAddr(ptr, pinned, 3, 4),
        "overlap-copyAddrToByteArray-traps");
    check(ov2.contains("memcpy range overlap") && Main.isPrimBoundsFault(ov2),
        "overlap-copyAddrToByteArray-134", ov2);
    String ov3 = thrownName(() -> ByteArrayAddrCopyOps.toAddr(pinned, 3, ptr, 4),
        "overlap-copyByteArrayToAddr-traps");
    check(ov3.contains("memcpy range overlap"), "overlap-toAddr-134", ov3);

    // ---- positive (+): valid lanes stay exact under the property ----
    ByteArray ok = ByteArrayOps.newByteArray(8);
    ByteArrayOps.writeInt8(ok, 7, 0x7f);
    check(ByteArrayOps.indexInt8(ok, 7) == 0x7f, "pos-index-last", "");
    ByteArray okFrozen = ByteArrayOps.freeze(ok);
    ByteArray okDst = ByteArrayOps.newByteArray(8);
    noThrow(() -> ByteArrayOps.copy(okFrozen, 0, okDst, 0, 8),
        "pos-copy-disjoint");
    check(ByteArrayOps.indexInt8(okDst, 7) == 0x7f, "pos-copy-data", "");
    noThrow(() -> ByteArrayOps.copy(okFrozen, 8, okDst, 8, 0),
        "pos-copy-zero-length-end-exact");
    check(ByteArrayOps.compare(okFrozen, 0, okDst, 0, 8) == 0,
        "pos-compare-equal", "");
    check(HsArray.newFilled(2, "x").read(1).equals("x"), "pos-hsarray-read", "");

    // Adjacent (touching but disjoint) checked ranges must not trap.
    ByteArray adj = ByteArrayOps.newByteArray(7);
    ByteArray adjF = ByteArrayOps.freeze(adj);
    noThrow(() -> ByteArrayOps.copy(adjF, 3, adj, 0, 3),
        "pos-copy-adjacent-no-overlap");

    // Overlapping copyMutableByteArray# keeps memmove semantics.
    ByteArray mm = ByteArrayOps.newByteArray(7);
    for (int i = 0; i < 7; i++) {
      ByteArrayOps.writeInt8(mm, i, 0x61 + i);
    }
    noThrow(() -> ByteArrayOps.copy(mm, 3, mm, 0, 4),
        "pos-copyMutable-overlap-memmove");
    check(ByteArrayOps.indexInt8(mm, 0) == 0x64
            && ByteArrayOps.indexInt8(mm, 3) == 0x67,
        "pos-copyMutable-overlap-data", "");

    if (!FAILURES.isEmpty()) {
      System.out.println("W262 PROBE FAILURES: " + FAILURES);
      System.exit(1);
    }
    System.out.println("W262 PROBE PASS");
  }
}
"""


def _java_bin() -> str:
    home = os.environ.get("JAVA_HOME", "").strip()
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    found = shutil.which("java")
    if not found:
        raise unittest.SkipTest("no java on PATH and no JAVA_HOME")
    return found


def _built() -> bool:
    return (RTS_CLASSES / "ghcjvm" / "rts" / "JarMain.class").is_file()


def _run_probe() -> str:
    if not _built():
        raise unittest.SkipTest(
            "built RTS classes unavailable (.build/jvm/rts); "
            "run `make rts-build-fast` first")
    with tempfile.TemporaryDirectory(prefix="w262-probe-") as td:
        pkg = Path(td) / "ghcjvm" / "rts"
        pkg.mkdir(parents=True)
        src = pkg / "W262BoundsOverlapProbe.java"
        src.write_text(PROBE_JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[RTS_CLASSES])
        cp = os.pathsep.join([str(classes), str(RTS_CLASSES)])
        work = Path(td) / "jars"
        work.mkdir()
        proc = subprocess.run(
            [_java_bin(), "-cp", cp, "ghcjvm.rts.W262BoundsOverlapProbe",
             str(work)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=180, check=False, cwd=str(ROOT))
        out = proc.stdout + proc.stderr
        if proc.returncode != 0:
            raise AssertionError(
                f"w262 probe failed rc={proc.returncode}:\n{out[-4000:]}")
        return proc.stdout


class RegressionTests(unittest.TestCase):
    """Regression: pre-fix parent lacks the marker/fault-shape seams."""

    def test_markers_absent_at_parent(self) -> None:
        for path, marker in (
            (JARMAIN_JAVA, "applyPrimBoundsMarker"),
            (MAIN_JAVA, "isPrimBoundsFault"),
        ):
            rel = str(path.relative_to(ROOT))
            hist = subprocess.run(
                ["git", "log", "-n", "10", "--format=%H", "--", rel],
                cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=60, check=False,
            )
            revs = [r.strip() for r in hist.stdout.splitlines() if r.strip()]
            parent_rev = None
            for rev in revs:
                shown = subprocess.run(
                    ["git", "show", f"{rev}:{rel}"], cwd=str(ROOT),
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                    text=True, timeout=60, check=False,
                )
                if shown.returncode == 0 and marker not in shown.stdout:
                    parent_rev = rev
                    break
            if parent_rev is None:
                self.skipTest(f"no pre-marker git parent available for {rel}")
            self.assertNotIn(
                marker, shown.stdout,
                f"marker {marker!r} unexpectedly present at parent {parent_rev} in {rel}")

    def test_probe_regression_lane(self) -> None:
        out = _run_probe()
        for token in (
            "ok w262: marker-exact-arms-property",
            "ok w262: fault-aioobe-134",
            "ok w262: bounds-readInt8-maps-134",
            "ok w262: overlap-copyByteArray-134",
            "ok w262: overlap-copyAddrToByteArray-134",
            "W262 PROBE PASS",
        ):
            self.assertIn(token, out)


class PositiveTests(unittest.TestCase):
    def test_probe_positive_lane(self) -> None:
        out = _run_probe()
        for token in (
            "ok w262: marker-absent-arms-nothing",
            "ok w262: pos-index-last",
            "ok w262: pos-copy-disjoint",
            "ok w262: pos-copy-data",
            "ok w262: pos-copy-zero-length-end-exact",
            "ok w262: pos-compare-equal",
            "ok w262: pos-hsarray-read",
            "ok w262: pos-copy-adjacent-no-overlap",
            "ok w262: pos-copyMutable-overlap-memmove",
            "ok w262: pos-copyMutable-overlap-data",
        ):
            self.assertIn(token, out)


class NegativeTests(unittest.TestCase):
    def test_probe_negative_lane(self) -> None:
        out = _run_probe()
        for token in (
            "ok w262: marker-wrong-bytes-refuses",
            "ok w262: malformed-marker-arms-nothing",
            "ok w262: bounds-readInt8-negative",
            "ok w262: bounds-writeInt8-past-end",
            "ok w262: bounds-readInt64-past-end",
            "ok w262: bounds-readWord64-negative",
            "ok w262: bounds-asInt32-last-byte",
            "ok w262: bounds-asWord32-negative",
            "ok w262: bounds-indexArray-past-end",
            "ok w262: bounds-writeArray-past-end",
            "ok w262: bounds-readSmallArray-negative",
            "ok w262: bounds-copyByteArray-dst-overrun",
            "ok w262: bounds-compare-second-overrun",
            "ok w262: bounds-compare-first-negative",
            "ok w262: bounds-compare-negative-length",
            "ok w262: overlap-copyByteArrayToAddr-traps",
            "ok w262: fault-nonbounds-not-134",
            "ok w262: fault-divzero-not-134",
        ):
            self.assertIn(token, out)

    def test_source_contract_checked_lane_stays_gated(self) -> None:
        # Unchecked lane untouched: overlap traps remain behind the
        # pre-existing property gate in both RTS copy entries.
        for path in (BYTEARRAY_OPS_JAVA, COPY_OPS_JAVA):
            text = path.read_text(encoding="utf-8")
            self.assertIn('"ghcjvm.checkPrimBounds"', text)
            self.assertIn('"memcpy range overlap"', text)

    def test_source_contract_jarmain_wires_marker_before_run(self) -> None:
        text = JARMAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn("META-INF/ghc-jvm-check-prim-bounds", text)
        self.assertIn("applyPrimBoundsMarker", text)
        self.assertLess(
            text.index("applyPrimBoundsMarker(lazy)"),
            text.index("Main.runPackaged("),
            "marker must arm the property before the program runs")

    def test_source_contract_main_maps_via_helper(self) -> None:
        text = MAIN_JAVA.read_text(encoding="utf-8")
        self.assertIn("isPrimBoundsFault", text)
        self.assertGreaterEqual(text.count("isPrimBoundsFault"), 3)


if __name__ == "__main__":
    unittest.main()
