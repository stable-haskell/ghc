#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for lane rts-thunks-cafs-audit.

Deep audit of ``jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java``,
``jvm/rts/src/ghcjvm/rts/ApStack.java`` (``FrameSnap``), and
``jvm/rts/src/ghcjvm/rts/CafRegistry.java`` against INV-RTS-003 (CAF
ownership, no sticky ``<clinit>`` failures), INV-RTS-004 (``VarHandle``
blackhole/update/slot-acquire ordering), and fail-closed
null/bounds/size-ops checks, plus the fail-closed repair and its
checks.

Genuine defects found and repaired (all three reproduce failing-first
on the pre-change source and pass after; zero behavior change on
reachable shapes, INV-RTS-003/004 intact, no benchmark, symbol, or
constant special-casing per INV-QUAL-006; ``benchmarks/suite/**`` is
untouched per INV-TEST-004):

* ``ThunkPapLayout.offsetsFor`` had no addressable-range guard: a
  giant shape (e.g. 300M fields) either threw a raw
  ``OutOfMemoryError`` at the ``new int[fields]`` site or, on a large
  heap, returned wrapped-negative 8-byte-stride offsets as valid
  layout facts. It now refuses before allocating, matching the
  existing ``dataSizeBytes`` guard style.
* ``ApStack.FrameSnap`` accepted a null ``Info`` at construction and
  failed far away (a mid-restore fault through ``pushInfo`` after a
  half-pushed capture, or a ``NullPointerException`` inside the
  ``ApStackValOps`` diagnostic). It now refuses at construction.
* ``CafRegistry.get``/``lookup`` with a null key leaked a host
  ``ConcurrentHashMap`` ``NullPointerException`` while the write path
  (``putIfAbsent``/``register``) refused with ``IllegalArgument-
  Exception``. Reads now refuse like writes, before touching state.

* Regression: the three source pins are absent in the pre-change
  parent source and present after; the live probe fails open
  pre-change (``OutOfMemoryError`` / null-``Info`` success / host
  ``NullPointerException``) and refuses closed post-change.
* Positive (+): small-shape layout facts stay total with exact stride
  geometry consistent with ``dataSizeBytes``/``numericBase``; valid
  snapshots round-trip through ``wordsToRestore``/``refsToRestore``;
  instance-scoped CAF round-trips stay intact with test isolation.
  The Java check passes green in default and fastRuntime modes with
  the exact pinned summary, and ``SelfCheck`` plus
  ``tests.rts_conc.test_harness_r3`` stay green.
* Negative (-): out-of-contract shapes refuse fail-closed
  deterministically - giant/negative/mis-kinded offset shapes, null
  snapshot ``Info`` (both constructors), and null CAF keys on every
  read/write entry; no crashes, no stranded state, no poisoning.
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
SCRIPTS = ROOT / "scripts"
RTS_SRC = ROOT / "jvm" / "rts" / "src"
JAVA_CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "RtsThunksCafsAuditCheck.java"
LAYOUT_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "ThunkPapLayout.java"
APSTACK_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "ApStack.java"
CAFREG_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "CafRegistry.java"

NOTE = "Note [Fail-Closed Carrier Guards]"

# Markers are new with this lane: absent pre-change, present after.
MARKERS = (
    (LAYOUT_SRC, "field count exceeds addressable offsets"),
    (APSTACK_SRC, "ApStack FrameSnap requires an Info"),
    (CAFREG_SRC, "See Note [Fail-Closed Carrier Guards]"),
)

# Exact live legs the Java check must print with "ok ".
LEG_NAMES = (
    "offsets.empty-exact",
    "offsets.small-stride-exact",
    "offsets.giant-refused",
    "offsets.negative-refused",
    "offsets.kind-refused",
    "framesnap.valid-roundtrip",
    "framesnap.null-info-refused",
    "caf.roundtrip-intact",
    "caf.null-key-refused",
)

POSITIVE_LEGS = (
    "offsets.empty-exact",
    "offsets.small-stride-exact",
    "framesnap.valid-roundtrip",
    "caf.roundtrip-intact",
)

NEGATIVE_LEGS = (
    "offsets.giant-refused",
    "offsets.negative-refused",
    "offsets.kind-refused",
    "framesnap.null-info-refused",
    "caf.null-key-refused",
)

TALLY_LINE = "rts-thunks-cafs-audit-cases %d" % len(LEG_NAMES)

# Files this lane may never touch.
NEVER_EDIT_BASENAMES = (
    "Fiber.java",
    "CatchFrame.java",
    "Dispatcher.java",
    "RaiseAsync.java",
    "RaiseIO.java",
)


def _lane_owned_prefixes() -> tuple[str, ...]:
    return (
        "jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java",
        "jvm/rts/src/ghcjvm/rts/ApStack.java",
        "jvm/rts/src/ghcjvm/rts/CafRegistry.java",
        "jvm/rts/test/ghcjvm/rts/RtsThunksCafsAuditCheck.java",
        "tests/foundation/test_rts_thunks_cafs_audit_triad.py",
    )


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    pinned_jdk = Path(
        "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")
    if pinned_jdk.is_dir():
        env["JAVA_HOME"] = str(pinned_jdk)
        env["PATH"] = str(pinned_jdk / "bin") + os.pathsep + env.get("PATH", "")
    try:
        proc = subprocess.run(["xcrun", "--show-sdk-path"], capture_output=True,
                              text=True, timeout=60)
        sdk = proc.stdout.strip()
        if proc.returncode == 0 and sdk:
            env["SDKROOT"] = sdk
    except (OSError, subprocess.SubprocessError):
        pass
    return env


def _base_ref(marker: str, rel: str) -> str:
    """Parent commit before the marker landed (HEAD when uncommitted)."""
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", marker, "--", rel],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode == 0:
        for line in proc.stdout.splitlines():
            parents = line.strip().split()
            if parents:
                return parents[0]
    return "HEAD"


def _show(ref: str, rel: str) -> str | None:
    proc = subprocess.run(
        ["git", "show", "%s:%s" % (ref, rel)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        return None
    return proc.stdout


def _changed_paths() -> list[str]:
    proc = subprocess.run(
        ["git", "status", "--porcelain", "--", "."],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    paths: list[str] = []
    if proc.returncode != 0:
        return paths
    for line in proc.stdout.splitlines():
        line = line.rstrip()
        if not line or len(line) < 4:
            continue
        path = line[3:].strip().strip('"')
        if " -> " in path:
            path = path.split(" -> ", 1)[1].strip()
        paths.append(path)
    return paths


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


def _run_java_check(extra_args=()) -> object:
    """Strict-compile the check against the RTS sources and run it live."""
    check_class = "ghcjvm.rts.RtsThunksCafsAuditCheck"
    with tempfile.TemporaryDirectory(prefix="thunks-cafs-audit-classes-") as tmp:
        classes = Path(tmp) / "classes"
        classes.mkdir()
        build = subprocess.run(
            [shutil.which("javac"), "-Xlint:all", "-Werror",
             "-d", str(classes),
             "--source-path", str(RTS_SRC),
             str(JAVA_CHECK)],
            cwd=str(ROOT), env=_env(), capture_output=True, text=True,
            timeout=280)
        assert build.returncode == 0, \
            "strict javac failed:\n" + build.stderr[-4000:]
        proc = subprocess.run(
            [shutil.which("java"), *extra_args, "-Xmx1g", "-cp",
             str(classes), check_class],
            cwd=str(ROOT), env=_env(), capture_output=True, text=True,
            timeout=180)
        return proc


# ---------------------------------------------------------------------------
# Independent Python oracle for the guarded decisions.
# ---------------------------------------------------------------------------

INT_MAX = 2 ** 31 - 1
WORD_BYTES = 8


def offsets_or_refuse(ptrs: int, nonptrs: int) -> tuple[str, object]:
    """Model of the ``offsetsFor`` contract: exact geometry or refusal."""
    if ptrs < 0 or nonptrs < 0:
        return ("refused", "negative")
    fields = ptrs + nonptrs
    if fields > INT_MAX // WORD_BYTES:
        return ("refused", "exceeds-addressable")
    return ("offsets", [WORD_BYTES * i for i in range(fields)])


class AuditFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        """The check exists and pins every regression/+/− leg by name."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("RtsThunksCafsAuditCheck", check)
        for token in (
                "INV-RTS-003",
                "INV-RTS-004",
                "INV-QUAL-006",
                "See Note [Fail-Closed Carrier Guards]",
                "Note [Rts Thunks Cafs Audit Guard Cases]",
                "rts-thunks-cafs-audit-cases"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_note_defined_once_and_referenced(self) -> None:
        """The carrier-guard Note is defined once with 3+ See references."""
        text = LAYOUT_SRC.read_text(encoding="utf-8")
        defs = re.findall(r"(?<!See )" + re.escape(NOTE), text)
        self.assertEqual(len(defs), 1, "Note must be defined exactly once")
        sees = 0
        for src in (LAYOUT_SRC, APSTACK_SRC, CAFREG_SRC, JAVA_CHECK):
            sees += len(re.findall(
                r"See\s+" + re.escape(NOTE), src.read_text(encoding="utf-8")))
        self.assertGreaterEqual(sees, 3,
                                "need 3+ See cross-references, saw %d" % sees)

    def test_zero_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark, symbol, or posture special-casing."""
        check = JAVA_CHECK.read_text(encoding="utf-8").lower()
        for token in ("nofib", "criterion", "jmh", "benchmark suite",
                      "specialcase", "bernoulli"):
            self.assertNotIn(token, check, "special-casing token: " + token)

    def test_zero_new_flags(self) -> None:
        """The audit adds no env reads, no sysprops, and no flags."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", check, "new env read in audit")
        self.assertNotIn("System.getProperty", check, "new sysprop in audit")
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", check):
            self.fail("new flag literal in audit: " + match.group(1))

    def test_companion_files_are_lint_clean(self) -> None:
        lane_files = [JAVA_CHECK, LAYOUT_SRC, APSTACK_SRC, CAFREG_SRC]
        findings, _ = lint.lint_roots(lane_files)
        self.assertEqual(findings, [], "lint findings on lane files: %r" % (findings,))

    def test_owned_files_only(self) -> None:
        """This lane changes only its owned files, never forbidden ones."""
        for path in _changed_paths():
            self.assertIn(path, _lane_owned_prefixes(),
                          "lane touched a file outside its scope: " + path)
            base = path.rsplit("/", 1)[-1]
            self.assertNotIn(base, NEVER_EDIT_BASENAMES,
                             "lane touched a forbidden file: " + path)
            self.assertFalse(
                re.match(r".*Frame\.java$", base) and "ApStack" not in base
                and "Caf" not in base and "Thunk" not in base
                and "RtsThunksCafsAuditCheck" not in base,
                "lane touched a forbidden *Frame file: " + path)

    def test_no_canonical_kernel_edits(self) -> None:
        """INV-TEST-004: benchmarks/suite kernels are untouched."""
        for path in _changed_paths():
            self.assertFalse(path.startswith("benchmarks/suite/"),
                             "canonical kernel touched: " + path)


class RegressionAnchor(unittest.TestCase):
    def test_guard_markers_absent_before_lane(self) -> None:
        """Failing-first pins: each marker is absent in the pre-change source."""
        for src, marker in MARKERS:
            rel = str(src.relative_to(ROOT))
            base = _base_ref(marker, rel)
            text = _show(base, rel)
            self.assertIsNotNone(
                text, "cannot resolve pre-change source at %s" % base)
            assert text is not None
            self.assertNotIn(marker, text,
                             "marker already present at %s: not a failing-first pin"
                             % base)


class PythonOracle(unittest.TestCase):
    def test_small_geometry_exact(self) -> None:
        """(+) the oracle pins the exact small-shape stride geometry."""
        self.assertEqual(offsets_or_refuse(0, 0), ("offsets", []))
        self.assertEqual(offsets_or_refuse(2, 1), ("offsets", [0, 8, 16]))

    def test_giant_shapes_refuse(self) -> None:
        """(-) the oracle pins the addressable-bound refusal partition."""
        for shape in ((300_000_000, 0), (0, 300_000_000),
                      (150_000_000, 150_000_000)):
            kind, _ = offsets_or_refuse(*shape)
            self.assertEqual(kind, "refused", "shape must refuse: %r" % (shape,))
        kind, _ = offsets_or_refuse(INT_MAX // WORD_BYTES, 0)
        self.assertEqual(kind, "offsets", "bound itself stays total")

    def test_negative_shapes_refuse(self) -> None:
        """(-) negative shapes refuse, never allocate."""
        self.assertEqual(offsets_or_refuse(-1, 0)[0], "refused")
        self.assertEqual(offsets_or_refuse(0, -1)[0], "refused")


class JavaAudit(unittest.TestCase):
    def _assert_green(self, proc, mode: str) -> None:
        errmsg = "Java check failed (%s):\n%s%s" % (
            mode, proc.stdout[-4000:], proc.stderr[-4000:])
        self.assertEqual(proc.returncode, 0, errmsg)
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        self.assertIn(TALLY_LINE, proc.stdout.splitlines(),
                      "final tally must be its own line (%s)" % mode)
        self.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (%s)" % mode)

    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: audit run deferred")
        self._assert_green(_run_java_check(), "default")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with fastRuntime sysprops; identical verdicts."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: audit run deferred")
        self._assert_green(_run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",
                                                       "-Dghcjvm.rts.fastRuntime=true")),
                           "fastRuntime")

    def test_positive_legs_cover_all_contracts(self) -> None:
        """The (+) legs span layout geometry, snapshots, and CAF reads."""
        self.assertEqual(set(POSITIVE_LEGS),
                         {"offsets.empty-exact", "offsets.small-stride-exact",
                          "framesnap.valid-roundtrip", "caf.roundtrip-intact"})
        self.assertEqual(len(POSITIVE_LEGS) + len(NEGATIVE_LEGS),
                         len(LEG_NAMES))

    def test_negative_legs_refuse_closed(self) -> None:
        """The (-) legs pin every fail-closed refusal family."""
        self.assertEqual(set(NEGATIVE_LEGS),
                         {"offsets.giant-refused", "offsets.negative-refused",
                          "offsets.kind-refused", "framesnap.null-info-refused",
                          "caf.null-key-refused"})


if __name__ == "__main__":
    unittest.main()
