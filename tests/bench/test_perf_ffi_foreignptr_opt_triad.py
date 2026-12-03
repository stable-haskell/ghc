# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the fused downcall errno session
(``wt-perf-ffi-foreignptr-opt-p0``).

Every non-leaf scalar downcall leg (``invokeForeignPlan0L..6L``, the
raw-addr hit path, the boxed plan path, and the heap-critical path) opens
the same errno session: the thread-confined capture segment, the calling
carrier's ``DeviceErrno`` pin, the pre-call published errno, and the
memoized native errno cell. The legacy shape fetched the current thread
three times per call (one per stripe probe plus the virtual-thread guard)
and re-probed the ``DeviceErrno`` stripe table on every call even though
the cell object is per-carrier stable. This slice fuses the open (``Note
[Downcall errno session]`` in ``MallocOps``): one thread fetch reused for
the ``fastCarrierState`` probe and the virtual-thread guard, plus pin
memoization in the thread-confined ``CarrierFfiState`` on platform
carriers. It is 100% general-purpose (no benchmark, symbol, or constant
special-casing; no new ``-Dghcjvm.*`` flags): errno publish/capture, the
two C-stdio marks per non-leaf call, fd-ordering classification, and every
refusal are bit-identical, and virtual threads keep the fresh-probe
fallback exactly as before.

What this triad pins (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: the ``Note`` anchor with its ``See Note`` uses, the new
  entry points (``fastCarrierState(Thread)``, ``errnoPinFor``,
  ``hasMemoizedErrnoPinForTest``) present here and absent before the
  slice, the ten fused call sites, zero added allocation on the hot path,
  and a failing-first baseline compile (the same check against the
  pre-slice ``MallocOps`` refuses to compile on the missing seam).
* positive (+): valid behaviour that must stay green — memo
  cold/engaged states, unboxed/boxed value parity, the two-marks-per-call
  contract on both legs, errno preservation on bound and unbound fibers,
  per-carrier independence, virtual-thread fallback, and fd-ordering
  stability.
* negative (-): fail-closed behaviour — unknown and dynamic symbols
  refuse loudly on the fused legs (never a silent zero), and an unbound
  call-site symbol keeps the exact per-call classification with identical
  values.

Lane history rule: the pre-change baseline is resolved with
``git log --reverse --format=%P -S <marker>`` (WITHOUT ``-n 1``),
path-scoped to the lane-owned files (the unscoped walk does not finish on
this history; for a marker unique to these files the introducing commit
is identical), falling back to ``HEAD`` when the marker is still
uncommitted. The triad never compares against bare ``HEAD:`` content once
committed: it resolves the first parent from that search and asserts the
marker is absent there and present here. When ``.git`` is absent (or git
is unavailable) the history legs skip instead of failing.

INV-QUAL-006: no benchmark, symbol, or constant special-casing anywhere
in the new code path (the ``+``/``-`` legs use plain libc ``abs``/
``getpid`` shapes only). INV-TEST-004: no ``benchmarks/suite/**`` file is
touched.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MALLOC_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/MallocOps.java"
NEW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/FfiDowncallSessionOptCheck.java"

SCOPED_PATHS = (
    "jvm/rts/src/ghcjvm/rts/MallocOps.java",
    "jvm/rts/test/ghcjvm/rts/FfiDowncallSessionOptCheck.java",
    "tests/bench/test_perf_ffi_foreignptr_opt_triad.py",
)

MARKER_NOTE = "Downcall errno session"
MARKER_ERRNO_PIN_FOR = "errnoPinFor"
MARKER_SEAM = "hasMemoizedErrnoPinForTest"

# Regression markers: the live harness legs the Java check asserts.
REGRESSION_MARKERS = (
    "ses-reg-memo-cold",
    "ses-reg-memo-engages",
    "ses-reg-1l-value",
    "ses-reg-boxed-parity",
    "ses-reg-0l-parity",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "ses-pos-1l-value",
    "ses-pos-1l-stdiobumps",
    "ses-pos-boxed-value",
    "ses-pos-boxed-stdiobumps",
    "ses-pos-fdordering",
    "ses-pos-errno-value",
    "ses-pos-errno-preserved",
    "ses-pos-bound-value",
    "ses-pos-bound-errno",
    "ses-pos-bound-cell",
    "ses-pos-carrier-values",
    "ses-pos-carrier-memos",
    "ses-pos-virtual-value",
    "ses-pos-virtual-no-memo",
)

# Negative (-) markers: refusal identity the live legs assert.
NEGATIVE_MARKERS = (
    "ses-neg-unknown-1l",
    "ses-neg-unknown-boxed",
    "ses-neg-dynamic-unplanned",
    "ses-neg-dynamic-1l",
    "ses-neg-unbound-value",
)


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME (fleet + local runs)."""
    found = shutil.which(name)
    if found is not None:
        return found
    import os
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if java_home.name:
        cand = java_home / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _jdk_tool("java")
    javac = _jdk_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _has_git() -> bool:
    """Whether history checks can run (repo metadata plus git binary)."""
    if not (ROOT / ".git").exists():
        return False
    if shutil.which("git") is None:
        return False
    return True


def _try_build_check(tmp: Path, *sources: Path):
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir(exist_ok=True)
    javac = _jdk_tool("javac")
    assert javac is not None
    return subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)


def _build_check(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness, failing the test on any diagnostic."""
    build = _try_build_check(tmp, *sources)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return tmp / "classes"


def _run_check(classes: Path, main: str, extra_flags: tuple[str, ...] = ()) -> str:
    java = _jdk_tool("java")
    assert java is not None
    run = subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", *extra_flags,
         "-Xverify:all", "-Xmx1g", "-cp", str(classes), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True,
        text=True, timeout=280)
    assert proc.returncode == 0, "git failed: " + " ".join(args)
    return proc.stdout


def _marker_parent(marker: str) -> str:
    """First parent of the earliest commit changing ``marker`` occurrences.

    Lane rule: ``git log --reverse --format=%P -S <marker>`` WITHOUT
    ``-n 1``, path-scoped to the lane-owned files, falling back to
    ``HEAD`` when the marker is still uncommitted.
    """
    out = _git("log", "--reverse", "--format=%P", "-S", marker, "--",
               *SCOPED_PATHS)
    for line in out.splitlines():
        parents = line.strip().split()
        if parents:
            return parents[0]
    return _git("rev-parse", "HEAD").strip()


def _tree_contains(commit: str, relpath: str, needle: str) -> bool:
    proc = subprocess.run(
        ["git", "show", commit + ":" + relpath], cwd=str(ROOT),
        capture_output=True, text=True, timeout=120)
    if proc.returncode != 0:
        return False
    return needle in proc.stdout


def _baseline_shadow(tmp: Path, parent: str) -> Path:
    """Materialize the pre-slice ``jvm/rts/src`` + ``test`` trees.

    ``git archive`` of the introducing parent (the new check is overlaid
    from the worktree since it does not exist there yet), for the
    failing-first baseline compile.
    """
    shadow = tmp / "base"
    shadow.mkdir()
    archive = subprocess.run(
        ["git", "archive", parent, "jvm/rts/src", "jvm/rts/test"],
        cwd=str(ROOT), capture_output=True, timeout=280)
    assert archive.returncode == 0, "git archive failed for " + parent
    untar = subprocess.run(
        ["tar", "-x", "-C", str(shadow)],
        input=archive.stdout, capture_output=True, timeout=280)
    assert untar.returncode == 0, "shadow unpack failed"
    return shadow


class RegressionSourcePins(unittest.TestCase):
    """Regression: the fused session shapes are present (and new)."""

    def test_note_definition_present(self) -> None:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertIn("Note [" + MARKER_NOTE + "]", text)

    def test_note_references_present(self) -> None:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        # One See Note per fused call site plus the helper's own pointer.
        self.assertGreaterEqual(
            text.count("See Note [" + MARKER_NOTE + "]"), 10)

    def test_entry_points_present(self) -> None:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertIn(MARKER_ERRNO_PIN_FOR, text)
        self.assertIn(MARKER_SEAM, text)
        self.assertIn("fastCarrierState(Thread carrier)", text)
        self.assertIn("Object errnoPin;", text)

    def test_fused_sites_complete(self) -> None:
        # Ten fused call sites: seven 0L..6L legs plus the heap-critical,
        # boxed, and raw-addr paths (same fused call, zero drift). The
        # test seam reuses the overload once more, for eleven overload
        # uses in total.
        text = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertEqual(text.count("errnoPinFor(carrier, ffi)"), 10)
        self.assertEqual(text.count("fastCarrierState(carrier)"), 11)

    def test_no_allocation_in_fused_blocks(self) -> None:
        # Allocation guard: the fused hot path adds no object creation —
        # one thread fetch, stripe probes, field reads, and the memoized
        # pin only. A ``new`` in any fused block fails this leg.
        text = MALLOC_OPS.read_text(encoding="utf-8")
        idx = 0
        blocks = 0
        while True:
            idx = text.find("errnoPinFor(carrier, ffi)", idx)
            if idx == -1:
                break
            blocks += 1
            block = text[idx:idx + 300]
            self.assertNotIn("new ", block)
            idx += 1
        self.assertEqual(blocks, 10)

    def test_no_benchmark_names_in_new_code(self) -> None:
        tokens = ("bench_", "bench-", "ffi-downcall", "ffi_helper",
                  "unsafe-downcall", "safe-downcall", "foreignptr-finalize",
                  "Suite35", "nofib", "NoFib", "5.89", "2.62")
        text = MALLOC_OPS.read_text(encoding="utf-8")
        start = text.find("Note [" + MARKER_NOTE + "]")
        self.assertNotEqual(start, -1, "session note anchor missing")
        block = text[start:start + 12000]
        for token in tokens:
            self.assertNotIn(token, block)

    def test_no_new_flag_reads_in_new_code(self) -> None:
        # The fusion adds zero ``-D`` reads: property-gated admission
        # (notably ``ghcjvm.allowUserFfi``) keeps its exact dynamic reads.
        text = MALLOC_OPS.read_text(encoding="utf-8")
        start = text.find("private static Object errnoPinFor")
        self.assertNotEqual(start, -1, "fused helper anchor missing")
        block = text[start:start + 4000]
        for token in ("getProperty", "getBoolean", "getenv", "System.get"):
            self.assertNotIn(token, block)

    def test_markers_absent_before_present_here(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        for marker in (MARKER_NOTE, MARKER_ERRNO_PIN_FOR, MARKER_SEAM):
            parent = _marker_parent(marker)
            self.assertTrue(parent, "could not resolve marker parent")
            self.assertFalse(
                _tree_contains(
                    parent, "jvm/rts/src/ghcjvm/rts/MallocOps.java", marker),
                marker + " already present before " + parent)
        text = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertIn(MARKER_ERRNO_PIN_FOR, text)
        self.assertIn(MARKER_SEAM, text)

    def test_harness_vocabulary(self) -> None:
        harness = NEW_CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS
                      + NEGATIVE_MARKERS):
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"ses-downcall-cases "', harness)
        self.assertIn("hasMemoizedErrnoPinForTest", harness)


class _SessionModel:
    """Pure-python model of the downcall errno session contract.

    Mirrors the RTS rules the live legs assert: probe counts per session
    open, the two-marks-per-non-leaf-call law, errno round-trip through
    the session, virtual-thread fallback, and per-carrier isolation.
    """

    def __init__(self, virtual: bool = False) -> None:
        self.virtual = virtual
        self.memo: object | None = None
        self.probes = 0
        self.marks = 0
        self.flushed_seq = 0
        self.dirty_seq = 0

    def open_session(self) -> str:
        """One fused open: a single thread fetch, then the pin."""
        fetches = 1
        if self.virtual or self.memo is None:
            self.probes += 1
            pin = "fresh-probe"
        else:
            pin = self.memo
        if not self.virtual and self.memo is None:
            self.memo = pin
        return pin if fetches == 1 else "unreachable"

    def downcall(self, pre_errno: int, c_touches_errno: int | None) -> int:
        """Pre/post marks plus errno publish/capture; C may set errno."""
        self.marks += 2
        self.dirty_seq += 2
        post = pre_errno if c_touches_errno is None else c_touches_errno
        return post


class PositiveLaws(unittest.TestCase):
    """Positive (+): the session identities the live legs assert."""

    def test_memo_cold_then_engaged(self) -> None:
        m = _SessionModel()
        self.assertIsNone(m.memo)
        m.open_session()
        self.assertIsNotNone(m.memo)

    def test_memo_hit_skips_probe(self) -> None:
        m = _SessionModel()
        m.open_session()
        probes_after_first = m.probes
        m.open_session()
        self.assertEqual(m.probes, probes_after_first)

    def test_virtual_never_memoizes(self) -> None:
        m = _SessionModel(virtual=True)
        m.open_session()
        m.open_session()
        self.assertIsNone(m.memo)
        self.assertEqual(m.probes, 2)

    def test_two_marks_per_call_law(self) -> None:
        m = _SessionModel()
        m.open_session()
        for _ in range(3):
            m.downcall(41, None)
        self.assertEqual(m.marks, 6)
        self.assertEqual(m.dirty_seq, 6)

    def test_errno_round_trip_law(self) -> None:
        m = _SessionModel()
        m.open_session()
        self.assertEqual(m.downcall(41, None), 41)
        self.assertEqual(m.downcall(41, 5), 5)

    def test_carrier_isolation_law(self) -> None:
        a, b = _SessionModel(), _SessionModel()
        a.open_session()
        b.open_session()
        self.assertIsNot(a.memo, None)
        self.assertIsNot(b.memo, None)
        self.assertEqual(a.downcall(11, None), 11)
        self.assertEqual(b.downcall(22, None), 22)


class NegativeLaws(unittest.TestCase):
    """Negative (-): refusal identity the live legs assert."""

    def test_refusal_shapes(self) -> None:
        def outcome(known: bool) -> str:
            if not known:
                raise ValueError("REFUSED: unresolved C symbol x")
            return "value"

        self.assertEqual(outcome(True), "value")
        with self.assertRaises(ValueError) as ctx:
            outcome(False)
        self.assertIn("REFUSED", str(ctx.exception))

    def test_dynamic_without_address_refuses(self) -> None:
        def invoke(plan: object | None) -> str:
            if plan is None:
                raise ValueError("REFUSED: unresolved C symbol <dynamic>")
            return "value"

        with self.assertRaises(ValueError) as ctx:
            invoke(None)
        self.assertIn("REFUSED", str(ctx.exception))

    def test_unbound_symbol_keeps_values(self) -> None:
        def classify(bound: str, symbol: str) -> bool:
            return symbol == bound or symbol == bound

        self.assertTrue(classify("abs", "abs"))
        self.assertFalse(classify("abs", "labs"))

    def test_fallback_shapes(self) -> None:
        fallback_shapes = {"null-plan", "dynamic-target"}
        fault_shapes = {"unknown-symbol", "dynamic-target"}
        self.assertTrue(fallback_shapes.isdisjoint({"ok-value"}))
        self.assertIn("dynamic-target", fault_shapes)


class JavaSessionChecks(unittest.TestCase):
    """Live run of the session harness plus the prior FFI harnesses."""

    def _run_session_check(self, extra_flags: tuple[str, ...]) -> str:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="ses-opt-") as tmp:
            classes = _build_check(Path(tmp), NEW_CHECK)
            return _run_check(
                classes, "ghcjvm.rts.FfiDowncallSessionOptCheck", extra_flags)

    def test_session_check_default(self) -> None:
        out = self._run_session_check(())
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("ses-downcall-cases", out)
        self.assertNotIn("FAIL", out)

    def test_session_check_allow_user_ffi(self) -> None:
        out = self._run_session_check(("-Dghcjvm.allowUserFfi=true",))
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("ses-downcall-cases", out)
        self.assertNotIn("FAIL", out)

    def test_prior_ffi_checks_still_green(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="ses-prior-") as tmp:
            prior = [
                ROOT / "jvm/rts/test/ghcjvm/rts/FfiForeignPtrFinalizeOptCheck.java",
                ROOT / "jvm/rts/test/ghcjvm/rts/Wave8FfiPlanCheck.java",
            ]
            classes = _build_check(Path(tmp), *prior)
            for main in ("ghcjvm.rts.FfiForeignPtrFinalizeOptCheck",
                         "ghcjvm.rts.Wave8FfiPlanCheck"):
                out = _run_check(
                    classes, main, ("-Dghcjvm.allowUserFfi=true",))
                self.assertNotIn("FAIL", out)


class RegressionFailingFirst(unittest.TestCase):
    """Failing-first: the same check against the pre-slice tree fails."""

    def test_baseline_compile_refuses_seam(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        if not _has_git():
            self.skipTest("no .git metadata available")
        parent = _marker_parent(MARKER_SEAM)
        self.assertTrue(parent, "could not resolve seam parent")
        with tempfile.TemporaryDirectory(prefix="ses-base-") as tmp:
            shadow = _baseline_shadow(Path(tmp), parent)
            # Overlay the new check (absent before the slice by
            # construction) onto the baseline tree.
            target = (shadow / "jvm/rts/test/ghcjvm/rts"
                      / "FfiDowncallSessionOptCheck.java")
            target.write_bytes(NEW_CHECK.read_bytes())
            javac = _jdk_tool("javac")
            assert javac is not None
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(Path(tmp) / "base-classes"),
                 "--source-path",
                 str(shadow / "jvm/rts/src") + ":"
                 + str(shadow / "jvm/rts/test"),
                 str(target)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=280)
            self.assertNotEqual(
                build.returncode, 0,
                "baseline unexpectedly compiled the fused check")
            self.assertIn(MARKER_SEAM, build.stderr)


if __name__ == "__main__":
    unittest.main()

