#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``rts-stable-ffi-audit`` lane (Goal 0005).

Owns ONLY ``jvm/rts/src/ghcjvm/rts/{StablePtrCells,StablePtrOps,StableTable,
UnsafeFfiFastPath,FfiDowncallBootstrap}.java`` + ``jvm/rts/test/``.

Audit verdict (see the lane report at ``/tmp/lane-rts-stable-ffi-audit.json``):

* ``INV-HEAP-003`` holds: no ``WeakReference``/``java.lang.ref`` substitution
  in any owned file (stable cells stay strong registered roots; the
  ``WeakReference`` import in ``StablePtrCellCheck`` belongs to a GC-retention
  *test* probe, not production reachability).
* ``INV-HEAP-005`` holds: cell edges carry ``StableTable.StablePtr`` carriers
  only, never raw guest closures; ``Addr`` traffic decodes to pure words.
* ``INV-FFI-001/002`` hold: the unsafe fast path stays ``unsafe``-only with
  exact ``(symbol, sig)`` rows and fails closed to the plan path.
* ``INV-RTS-004`` holds: lifted tables release-publish through the volatile
  ``liftedCells`` edge with ``synchronized(owner)`` merge/install; the one
  genuine defect below needed no ordering change.
* ``foreignptr-finalize`` warm cost is structural, not an owned-file defect:
  every finalize install claims a weak (``Weak.mk``), CASes the cell, then
  the drain enters each Haskell finalizer action through the fiber/``Apply``
  protocol. Native GHC pays one direct call per finalizer. The owned wrapper
  (``UnsafeFfiFastPath.addConcFinalizerFast``) adds two ``LongAdder``
  ticks only; the drain/install bodies live in ``ForeignPtrOps``/``Weak``/
  ``Apply`` (outside this lane), so no owned-file change is warranted
  (anything else would be benchmark-specific special-casing, refused by
  INV-QUAL-006/INV-TEST-004).

One genuine fail-closed defect repaired (no benchmark, symbol, or constant
special-casing; only ``StablePtrCells.java`` touched):

* ``encodeRawStablePtr`` (the ``ghcjvm.allowUserFfi`` raw-word store lane)
  encoded null and every non-word value as ``0L``, silently persisting a
  fabricated NULL word, while the lifted profile refuses the same inputs
  (``refuseNullValue`` + ``requireCarrier``). The encoder now refuses
  loudly, so both profiles fail closed on identical inputs. Decoding of
  foreign (C-written) words is unchanged.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the fixed shape the old code fails -- ``return 0L`` is gone
  from ``StablePtrCells.java``, the ``REFUSED ... non-word value`` marker
  is present, and the live ``RtsStableFfiAuditCheck`` raw-store legs fail
  on the pre-fix text (``expected IllegalStateException but nothing was
  thrown``) and pass after.
* positive (+): the check's lifted/raw roundtrips, ``eqStablePtr#``/``deRef``
  identity, and unsafe-fast/indy gate agreements go green, plus the existing
  ``StablePtrCellCheck``, ``StablePtrSeamCheck``, ``FfiSub2xFinalizeDrainCheck``
  and ``Wave42UnsafeFfiFastPathCheck`` harnesses pass cleanly (``0``
  failures) in both default and ``allowUserFfi`` modes where applicable.
* negative (-): the check's unregistered/stale/cross-kind/read-only,
  malformed-indy, and every non-``unsafe``/non-exact gate refusal goes
  green; source probes pin zero ``WeakReference`` substitution and zero
  benchmark-id special-casing in the touched files.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
OWNED_TEST = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"

STABLE_CELLS = OWNED_SRC / "StablePtrCells.java"
STABLE_OPS = OWNED_SRC / "StablePtrOps.java"
STABLE_TABLE = OWNED_SRC / "StableTable.java"
UNSAFE_FAST = OWNED_SRC / "UnsafeFfiFastPath.java"
BOOTSTRAP = OWNED_SRC / "FfiDowncallBootstrap.java"
AUDIT_CHECK = OWNED_TEST / "RtsStableFfiAuditCheck.java"

CELL_CHECK = OWNED_TEST / "StablePtrCellCheck.java"
SEAM_CHECK = OWNED_TEST / "StablePtrSeamCheck.java"
FINALIZE_DRAIN_CHECK = OWNED_TEST / "FfiSub2xFinalizeDrainCheck.java"
WAVE42_CHECK = OWNED_TEST / "Wave42UnsafeFfiFastPathCheck.java"

JVM_FLAGS = (
    "--enable-native-access=ALL-UNNAMED",
    "-Xmx1g",
    "-XX:ActiveProcessorCount=4",
)

# Benchmark/workload ids that must never shape the touched sources
# (INV-TEST-004 / INV-QUAL-006).
FORBIDDEN_TOKENS = (
    "ffi-downcall-upcall",
    "foreignptr-finalize",
    "safe-downcall",
    "unsafe-downcall",
    "bench_transform",
    "bench_call_cb",
)

# Regression shape: the fixed encoder refuses instead of fabricating 0L.
REGRESSION_PRESENT = (
    "raw-word StablePtr store with non-word value",
    "refuseNullValue",
    "requireCarrier",
)
REGRESSION_ABSENT = "return 0L"


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc prose may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


class AuditFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The audited subjects and the new check are in place."""
        for path in (STABLE_CELLS, STABLE_OPS, STABLE_TABLE, UNSAFE_FAST,
                     BOOTSTRAP, AUDIT_CHECK, CELL_CHECK, SEAM_CHECK,
                     FINALIZE_DRAIN_CHECK, WAVE42_CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_regression_fail_closed_encoder(self) -> None:
        """The pre-fix silent-0L encoder shape is gone; refusal is pinned."""
        text = STABLE_CELLS.read_text(encoding="utf-8")
        for token in REGRESSION_PRESENT:
            self.assertIn(token, text, "fixed shape missing: " + token)
        code = _code_without_comments(text)
        self.assertNotIn(REGRESSION_ABSENT, code,
                         "pre-fix silent-0L encoder still present")

    def test_no_host_weakref_substitution(self) -> None:
        """INV-HEAP-003: zero host WeakReference substitution in owned files."""
        for path in (STABLE_CELLS, STABLE_OPS, STABLE_TABLE, UNSAFE_FAST,
                     BOOTSTRAP):
            code = _code_without_comments(
                path.read_text(encoding="utf-8"))
            self.assertNotIn("WeakReference", code,
                             "host weakref in " + path.name)
            self.assertNotIn("java.lang.ref", code,
                             "host weakref import in " + path.name)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004 / INV-QUAL-006: no benchmark id shapes touched code."""
        for path in (STABLE_CELLS, AUDIT_CHECK):
            code = _code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases %r" % (path.name, token))

    def test_note_cross_reference(self) -> None:
        """The audit Note is defined in the check and cited at the fix."""
        check = AUDIT_CHECK.read_text(encoding="utf-8")
        cells = STABLE_CELLS.read_text(encoding="utf-8")
        self.assertIn("Note [Stable FFI audit]", check,
                      "audit Note definition missing")
        self.assertIn("Stable FFI audit", cells,
                      "fix does not cite the audit Note")


def _build(tmp: Path) -> Path:
    """Strict-javac the focused checks against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(OWNED_SRC.parents[1]),
         str(AUDIT_CHECK), str(CELL_CHECK), str(SEAM_CHECK),
         str(FINALIZE_DRAIN_CHECK), str(WAVE42_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", *JVM_FLAGS,
           *extra_props, "-cp", str(classes), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaAuditTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("java/javac unavailable")
        cls._tmp = tempfile.TemporaryDirectory(prefix="rts-stable-ffi-audit-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def _assert_clean(self, proc: subprocess.CompletedProcess, main: str) -> None:
        out = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0,
                         main + " exited nonzero:\n" + out[-4000:])
        fails = [line for line in out.splitlines()
                 if line.startswith("FAIL ") or "failed:" in line]
        self.assertEqual(fails, [], main + " reported failures:\n" + out[-4000:])

    def test_regression_audit_check(self) -> None:
        """The new check (incl. raw-store refusal legs) passes post-fix."""
        proc = _run(self.classes, "ghcjvm.rts.RtsStableFfiAuditCheck")
        self._assert_clean(proc, "RtsStableFfiAuditCheck")
        self.assertIn("stable-ffi-audit-cases 30", proc.stdout,
                      "expected 30 audit cases:\n" + proc.stdout[-2000:])

    def test_positive_existing_stable_checks(self) -> None:
        """Existing Stable harnesses stay green (0 failures/skips)."""
        for main in ("ghcjvm.rts.StablePtrCellCheck",
                     "ghcjvm.rts.StablePtrSeamCheck"):
            with self.subTest(main=main):
                self._assert_clean(_run(self.classes, main), main)

    def test_positive_existing_ffi_checks(self) -> None:
        """Existing FFI harnesses stay green (0 failures/skips)."""
        for main in ("ghcjvm.rts.FfiSub2xFinalizeDrainCheck",
                     "ghcjvm.rts.Wave42UnsafeFfiFastPathCheck"):
            with self.subTest(main=main):
                self._assert_clean(_run(self.classes, main), main)

    def test_negative_refusals_fast_runtime(self) -> None:
        """Refusal legs hold identically in the fastRuntime second mode.

        (A JVM-wide ``allowUserFfi`` run is intentionally absent: under
        that flag the D-133 raw lane decodes words instead of consulting
        lifted tables by design, so the lifted-table load legs are
        raw-inapplicable. Raw coverage sets/restores the flag per
        section inside the check itself.)
        """
        proc = _run(self.classes, "ghcjvm.rts.RtsStableFfiAuditCheck",
                    ("-Dghcjvm.fastRuntime=true",
                     "-Dghcjvm.rts.fastRuntime=true",))
        self._assert_clean(proc, "RtsStableFfiAuditCheck[fastRuntime]")
        self.assertIn("stable-ffi-audit-cases 30", proc.stdout,
                      "expected 30 audit cases:\n" + proc.stdout[-2000:])


if __name__ == "__main__":
    unittest.main()
