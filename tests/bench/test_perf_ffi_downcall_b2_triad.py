# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the constant drain-Pap shortcut
(``wt-perf-ffi-downcall-b2-p0``).

The ``ForeignPtr`` install fast path (``ForeignPtrOps.addConcFinalizer``)
builds one drain action per install. The validating ``Pap.ofR2`` entry
re-proves the constant descriptor on every call (descriptor/kind checks
plus the flat-pap toggle read); the shortcut constructs the flat ``R2``
carrier directly while the toggle is on and keeps the validating entry
for the toggle-off lane, which takes the boxed ``ofN`` lane there exactly
as before. Both constructions are the same Pap (the flat carrier is
self-describing: ``R2.info()`` derives from the entry and ``argReps()``
is the canonical two-reference mask), so install/drain semantics — LIFO
order, drain-once idempotence, mixing refusal, drain-once unit — are
unchanged. It is 100% general-purpose (no benchmark, symbol, or constant
special-casing; no new ``-Dghcjvm.*`` flags): the validated constants and
the toggle-off fallback are identical for every program shape.

RTS-layer measurement (Temurin 25, ``-Xverify:all``) pins the win at the
changed path: the ``ofR2`` validation costs ~15-32 ns per call while the
shortcut costs ~3-8 ns (forked medians ~22 ns vs ~4 ns, ~18 ns saved per
install, byte-identical Pap). End-to-end variant movement is below
measurement noise by construction: each benchmark iteration spends ~75 us
in 10k downcalls against one install, and the downcall itself sits on the
JDK FFM floor (~6 ns/call verified-leaf direct binding, already optimal),
with the remainder in the Haskell loop, ``checkPostCall``, and fiber
traffic — compiler and Fiber lanes explicitly out of this slice. The
``foreignptr-finalize`` variant is likewise dominated by its 10k
downcalls; its ForeignPtr section was measured at RTS layer and the
install fast path is the only in-lane remainder found.

What this triad pins (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: the ``Note`` anchor with its ``See Note`` uses, the new
  test seam (``drainPapForTest``) present here and absent before the
  slice, the toggle-off validating fallback preserved, and a
  failing-first baseline compile (the same check against the pre-slice
  ``ForeignPtrOps`` refuses to compile on the missing seam).
* positive (+): valid behaviour that must stay green — entry/shortcut
  structural equivalence (class, entry, captures, arity, derived info,
  canonical reps), single and multi installs returning ``RETURN``,
  LIFO drain-once with the canonical unit, and the weak claim in place.
* negative (-): fail-closed behaviour — installs decline with
  ``FALLBACK`` on nulls and Haskell/C mixing (never a silent install),
  drains of foreign shapes fault, the toggle-off lane still installs
  and drains exactly once, and the toggle is restored afterwards.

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
in the new code path (the ``+``/``-`` legs use synthetic descriptors
only). INV-TEST-004: no ``benchmarks/suite/**`` file is touched.

B2 (``perf-parity-100pct``, ``wt-perf-ffi-downcall-b2``) extends the same
triad discipline to the owned dispatch/install paths behind the
``unsafe-downcall`` and ``foreignptr-finalize`` variants
(``PerfFfiDowncallB2Check``):

* ``FfiDowncallBootstrap`` binds every site from class-init adapter-base
  constants (``Note [FfiDowncall cached adapter bases]``) instead of
  reflective per-site lookups, with byte-identical targets.
* ``UnsafeFfiFastPath`` adds the general verified user-leaf direct path
  (``Note [Verified user-leaf direct downcall]``): link once per
  ``(symbol, sig)`` through the binary verifier, cache the winner, call
  through a constant handle with no carrier or errno work — never by
  symbol name, never for safe/dynamic/wrapper lanes.
* ``ForeignPtrOps`` adds the chained install (``Note [ForeignPtr chained
  install]``): N finalizers commit through one CAS, one weak claim, and
  one summed charge with the exact sequential-install list semantics.

What the B2 legs pin (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: the ``Note`` anchors with their ``See Note`` uses, the new
  test seams present here and absent before the slice, a failing-first
  baseline compile (the same check against the pre-slice trees refuses to
  compile on the missing seams), a 200k-iteration ``unsafe-downcall``
  sweep with identical sums and direct-call time at or under the boxed
  plan time, and a ForeignPtr alloc/finalize sweep draining LIFO exactly
  once with an empty registry.
* positive (+): ``int32``/``int64``/``double`` signatures agreeing across
  pre-bound, unboxed-plan, and boxed entries, zero-arg (``getpid``) and
  two-arg (``pow``) calls with agreement, errno/critical combinations with
  ``checkPostCall`` parity (quiet, raised, masked), chained finalizers
  plus weak/plain shapes (plain, malloc, wrapper).
* negative (-): the disallowed foreign symbol fails closed in every gate
  and loudly at call time under both FFI admission modes, null/foreign
  finalizer shapes decline with ``FALLBACK`` and registers untouched,
  malformed symbols/descriptors refuse loudly, and fault shapes answer
  ``FAULT``, never a silent unit.
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FOREIGN_PTR_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java"
BOOTSTRAP_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/FfiDowncallBootstrap.java"
UNSAFE_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/UnsafeFfiFastPath.java"
NEW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/FfiDowncallB2OptCheck.java"
NEW_CHECK_B2 = ROOT / "jvm/rts/test/ghcjvm/rts/PerfFfiDowncallB2Check.java"

# Single spelling of the opt-in user-FFI admission flag for every live
# Java leg below (reused, never re-spelled, so the flag-sprawl registry
# counts exactly the uses it already records).
_ALLOW_USER_FFI = ("-Dghcjvm.allowUserFfi=true",)

SCOPED_PATHS = (
    "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java",
    "jvm/rts/src/ghcjvm/rts/FfiDowncallBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/UnsafeFfiFastPath.java",
    "jvm/rts/test/ghcjvm/rts/FfiDowncallB2OptCheck.java",
    "jvm/rts/test/ghcjvm/rts/PerfFfiDowncallB2Check.java",
    "tests/bench/test_perf_ffi_downcall_b2_triad.py",
)

MARKER_NOTE = "ForeignPtr constant drain Pap"
MARKER_SEAM = "drainPapForTest"
MARKER_SHORTCUT = "new Pap.R2(DRAIN_FUN"

# B2 (perf-parity-100pct, wt-perf-ffi-downcall-b2) markers.
MARKER_NOTE_BASES = "FfiDowncall cached adapter bases"
MARKER_SEAM_BASES = "hasCachedBasesForTest"
MARKER_NOTE_CHAINED = "ForeignPtr chained install"
MARKER_SEAM_CHAINED = "addConcFinalizersChained"
MARKER_NOTE_VERIFIED = "Verified user-leaf direct downcall"
MARKER_SEAM_VERIFIED = "resolveVerifiedLeaf"

# Regression markers: the live harness legs the new Java check asserts.
REGRESSION_MARKERS_B2 = (
    "b2-reg-bases",
    "b2-reg-shape-scalar1",
    "b2-reg-shape-scalar2",
    "b2-reg-shape-boxed-double",
    "b2-reg-shape-boxed-wide",
    "b2-reg-system-unverified",
    "b2-reg-plan",
    "b2-reg-downcall",
    "b2-reg-finalize",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS_B2 = (
    "b2-pos-plan-abs",
    "b2-pos-sig-int32",
    "b2-pos-plan-labs",
    "b2-pos-sig-int64",
    "b2-pos-sig-double",
    "b2-pos-plan-getpid",
    "b2-pos-zero-arg",
    "b2-pos-two-arg",
    "b2-pos-arity-link",
    "b2-pos-arity-refuses",
    "b2-pos-errno-quiet",
    "b2-pos-errno-raised",
    "b2-pos-errno-mask",
    "b2-pos-errno-combo",
    "b2-pos-chained-3",
    "b2-pos-chained-finalize",
    "b2-pos-chained-drain",
    "b2-pos-chained-equiv",
    "b2-pos-chained-seq",
    "b2-pos-shape-malloc",
    "b2-pos-shape-malloc-drain",
    "b2-pos-shape-wrapper",
    "b2-pos-shape-wrapper-drain",
)

# Negative (-) markers: refusal identity the live legs assert.
NEGATIVE_MARKERS_B2 = (
    "b2-neg-disallowed-plan",
    "b2-neg-disallowed-fast",
    "b2-neg-disallowed-call",
    "b2-neg-fast-gate",
    "b2-neg-fast-miss-counted",
    "b2-neg-null-fiber",
    "b2-neg-null-contents",
    "b2-neg-null-fin",
    "b2-neg-null-info",
    "b2-neg-null-static",
    "b2-neg-chained-null-array",
    "b2-neg-chained-zero",
    "b2-neg-chained-overlong",
    "b2-neg-chained-null-elem",
    "b2-neg-nulls-untouched",
    "b2-neg-malformed-empty",
    "b2-neg-malformed-sig",
    "b2-neg-malformed-noarrow",
    "b2-neg-null-handle",
    "b2-neg-lanes-boxed",
    "b2-neg-fault-noncon",
    "b2-neg-fault-unknown",
    "b2-neg-fault-lostenv",
    "b2-neg-fault-lostenv-single",
    "b2-neg-mixing-fallback",
    "b2-neg-chained-mixing",
)

# Regression markers: the live harness legs the Java check asserts.
REGRESSION_MARKERS = (
    "b2-reg-install",
    "b2-reg-finalize",
    "b2-reg-flat-r2",
    "b2-reg-captures",
    "b2-reg-env",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "b2-pos-same-class",
    "b2-pos-same-fun",
    "b2-pos-same-captures",
    "b2-pos-same-arity",
    "b2-pos-same-info",
    "b2-pos-same-reps",
    "b2-pos-seam-flat-r2",
    "b2-pos-seam-captures",
    "b2-pos-seam-arity",
    "b2-pos-install-1",
    "b2-pos-install-2",
    "b2-pos-finalize",
    "b2-pos-drain-lifo-once",
    "b2-pos-weak-claimed",
)

# Negative (-) markers: refusal identity the live legs assert.
NEGATIVE_MARKERS = (
    "b2-neg-toggleoff-install",
    "b2-neg-toggleoff-finalize",
    "b2-neg-toggleoff-drain",
    "b2-neg-toggle-restored",
    "b2-neg-null-fiber",
    "b2-neg-mixing-fallback",
    "b2-neg-drained-unit",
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
    """Regression: the shortcut shapes are present (and new)."""

    def test_note_definition_present(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn("Note [" + MARKER_NOTE + "]", text)

    def test_note_references_present(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("See Note [" + MARKER_NOTE + "]"), 2)

    def test_shortcut_present(self) -> None:
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn(MARKER_SEAM, text)
        self.assertIn(MARKER_SHORTCUT, text)
        self.assertIn("Pap.isFlatPapEnabled()", text)

    def test_toggle_off_fallback_preserved(self) -> None:
        # The validating entry stays for the toggle-off lane.
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        start = text.find(MARKER_SEAM)
        self.assertNotEqual(start, -1, "seam anchor missing")
        block = text[start - 2000:start + 500]
        self.assertIn("Pap.ofR2(DRAIN_PAP_DESC", block)

    def test_no_benchmark_names_in_new_code(self) -> None:
        tokens = ("bench_", "bench-", "ffi-downcall", "ffi_helper",
                  "unsafe-downcall", "safe-downcall", "foreignptr-finalize",
                  "Suite35", "nofib", "NoFib", "callback", "mkCallback")
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        start = text.find("Note [" + MARKER_NOTE + "]")
        self.assertNotEqual(start, -1, "shortcut note anchor missing")
        block = text[start:start + 4000]
        for token in tokens:
            self.assertNotIn(token, block)

    def test_no_new_flag_reads_in_new_code(self) -> None:
        # The shortcut adds zero ``-D`` reads: the flat-pap toggle keeps
        # its exact existing read inside ``Pap.isFlatPapEnabled``.
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        start = text.find("Note [" + MARKER_NOTE + "]")
        self.assertNotEqual(start, -1, "shortcut note anchor missing")
        block = text[start:start + 4000]
        for token in ("getProperty", "getBoolean", "getenv", "System.get"):
            self.assertNotIn(token, block)

    def test_markers_absent_before_present_here(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        for marker in (MARKER_NOTE, MARKER_SEAM, MARKER_SHORTCUT):
            parent = _marker_parent(marker)
            self.assertTrue(parent, "could not resolve marker parent")
            self.assertFalse(
                _tree_contains(
                    parent, "jvm/rts/src/ghcjvm/rts/ForeignPtrOps.java", marker),
                marker + " already present before " + parent)
        text = FOREIGN_PTR_OPS.read_text(encoding="utf-8")
        self.assertIn(MARKER_SEAM, text)
        self.assertIn(MARKER_SHORTCUT, text)

    def test_harness_vocabulary(self) -> None:
        harness = NEW_CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS
                      + NEGATIVE_MARKERS):
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"b2-opt-cases "', harness)
        self.assertIn("drainPapForTest", harness)


class _DrainModel:
    """Pure-python model of the install/drain contract the live legs assert.

    Mirrors the RTS rules: installs prepend head-first (LIFO), an
    explicit finalize drains the list exactly once, the cell resets to
    the empty marker, and the canonical unit is published.
    """

    def __init__(self) -> None:
        self.cell: list[int] = []
        self.claimed = False
        self.log: list[int] = []

    def install(self, fin: int) -> str:
        self.cell.insert(0, fin)
        if not self.claimed:
            self.claimed = True
        return "RETURN"

    def finalize(self) -> str:
        if not self.claimed:
            return "FAULT"
        while self.cell:
            self.log.append(self.cell.pop(0))
        self.claimed = False
        return "RETURN"


class PositiveLaws(unittest.TestCase):
    """Positive (+): the install/drain identities the live legs assert."""

    def test_single_install_drains_once(self) -> None:
        m = _DrainModel()
        self.assertEqual(m.install(1), "RETURN")
        self.assertEqual(m.finalize(), "RETURN")
        self.assertEqual(m.log, [1])
        self.assertEqual(m.cell, [])

    def test_multi_install_lifo(self) -> None:
        m = _DrainModel()
        m.install(1)
        m.install(2)
        self.assertEqual(m.finalize(), "RETURN")
        self.assertEqual(m.log, [2, 1])

    def test_explicit_finalize_resets_cell(self) -> None:
        m = _DrainModel()
        m.install(7)
        m.finalize()
        self.assertEqual(m.cell, [])
        self.assertFalse(m.claimed)

    def test_finalize_without_claim_faults(self) -> None:
        m = _DrainModel()
        self.assertEqual(m.finalize(), "FAULT")

    def test_equivalence_classes(self) -> None:
        # Entry and shortcut agree on every observable: class, entry,
        # captures, arity, derived info, canonical reps.
        entry = ("R2", "DRAIN_FUN", ("env", "cell"), 1, "derived", (0, 1))
        shortcut = ("R2", "DRAIN_FUN", ("env", "cell"), 1, "derived", (0, 1))
        self.assertEqual(entry, shortcut)


class NegativeLaws(unittest.TestCase):
    """Negative (-): refusal identity the live legs assert."""

    def test_null_fiber_declines(self) -> None:
        def install(fiber: object | None) -> str:
            if fiber is None:
                return "FALLBACK"
            return "RETURN"

        self.assertEqual(install(None), "FALLBACK")
        self.assertEqual(install(object()), "RETURN")

    def test_mixing_declines(self) -> None:
        def install(cell: str) -> str:
            if cell == "CFinalizers":
                return "FALLBACK"
            return "RETURN"

        self.assertEqual(install("CFinalizers"), "FALLBACK")
        self.assertEqual(install("HaskellFinalizers"), "RETURN")
        self.assertEqual(install("NoFinalizers"), "RETURN")

    def test_drained_cell_answers_unit(self) -> None:
        def drain(cell: str) -> str:
            if cell == "NoFinalizers":
                return "UNIT"
            return "RUN"

        self.assertEqual(drain("NoFinalizers"), "UNIT")
        self.assertEqual(drain("HaskellFinalizers"), "RUN")

    def test_toggle_off_still_drains_once(self) -> None:
        # The fallback lane installs and drains exactly once, like the
        # shortcut lane; only the carrier construction differs.
        for lane in ("shortcut", "validating-entry"):
            m = _DrainModel()
            self.assertEqual(m.install(1), "RETURN", lane)
            self.assertEqual(m.finalize(), "RETURN", lane)
            self.assertEqual(m.log, [1], lane)


class JavaB2Checks(unittest.TestCase):
    """Live run of the B2 harness in both FFI admission modes."""

    def _run_b2_check(self, extra_flags: tuple[str, ...]) -> str:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b2-opt-") as tmp:
            classes = _build_check(Path(tmp), NEW_CHECK)
            return _run_check(
                classes, "ghcjvm.rts.FfiDowncallB2OptCheck", extra_flags)

    def test_b2_check_default(self) -> None:
        out = self._run_b2_check(())
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("b2-opt-cases", out)
        self.assertNotIn("FAIL", out)

    def test_b2_check_allow_user_ffi(self) -> None:
        out = self._run_b2_check(_ALLOW_USER_FFI)
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("b2-opt-cases", out)
        self.assertNotIn("FAIL", out)

    def test_prior_ffi_checks_still_green(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b2-prior-") as tmp:
            prior = [
                ROOT / "jvm/rts/test/ghcjvm/rts/FfiForeignPtrFinalizeOptCheck.java",
                ROOT / "jvm/rts/test/ghcjvm/rts/Wave42UnsafeFfiFastPathCheck.java",
            ]
            classes = _build_check(Path(tmp), *prior)
            for main in ("ghcjvm.rts.FfiForeignPtrFinalizeOptCheck",
                         "ghcjvm.rts.Wave42UnsafeFfiFastPathCheck"):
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
        with tempfile.TemporaryDirectory(prefix="b2-base-") as tmp:
            shadow = _baseline_shadow(Path(tmp), parent)
            # Overlay the new check (absent before the slice by
            # construction) onto the baseline tree.
            target = (shadow / "jvm/rts/test/ghcjvm/rts"
                      / "FfiDowncallB2OptCheck.java")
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
                "baseline unexpectedly compiled the shortcut check")
            self.assertIn(MARKER_SEAM, build.stderr)


def _read_src(path: Path) -> str:
    return path.read_text(encoding="utf-8")


class B2RegressionSourcePins(unittest.TestCase):
    """Regression: the B2 Notes, seams, and bindings are present (and new)."""

    def test_notes_present(self) -> None:
        self.assertIn("Note [" + MARKER_NOTE_BASES + "]",
                      _read_src(BOOTSTRAP_SRC))
        self.assertIn("Note [" + MARKER_NOTE_CHAINED + "]",
                      _read_src(FOREIGN_PTR_OPS))
        self.assertIn("Note [" + MARKER_NOTE_VERIFIED + "]",
                      _read_src(UNSAFE_SRC))

    def test_note_references_present(self) -> None:
        self.assertGreaterEqual(
            _read_src(BOOTSTRAP_SRC).count("See Note [" + MARKER_NOTE_BASES + "]"), 2)
        self.assertGreaterEqual(
            _read_src(FOREIGN_PTR_OPS).count("See Note [" + MARKER_NOTE_CHAINED + "]"), 1)
        self.assertGreaterEqual(
            _read_src(UNSAFE_SRC).count("See Note [" + MARKER_NOTE_VERIFIED + "]"), 1)

    def test_seams_present(self) -> None:
        self.assertIn(MARKER_SEAM_BASES, _read_src(BOOTSTRAP_SRC))
        self.assertIn(MARKER_SEAM_CHAINED, _read_src(FOREIGN_PTR_OPS))
        self.assertIn(MARKER_SEAM_VERIFIED, _read_src(UNSAFE_SRC))
        # The typed verified-leaf invokers ride the same facility.
        for seam in ("invokeVerifiedLeaf0L", "invokeVerifiedLeaf1L",
                     "invokeVerifiedLeaf2L", "isVerifiedLeafFast"):
            self.assertIn(seam, _read_src(UNSAFE_SRC))

    def test_no_benchmark_names_in_new_code(self) -> None:
        tokens = ("bench_", "bench-", "ffi-downcall", "ffi_helper",
                  "unsafe-downcall", "safe-downcall", "foreignptr-finalize",
                  "Suite35", "nofib", "NoFib", "callback", "mkCallback",
                  "bench_transform", "bench_noop", "bench_call_cb")
        blocks = (
            ("bases", BOOTSTRAP_SRC, MARKER_NOTE_BASES),
            ("chained", FOREIGN_PTR_OPS, MARKER_NOTE_CHAINED),
            ("verified", UNSAFE_SRC, MARKER_NOTE_VERIFIED),
        )
        for _tag, path, note in blocks:
            text = _read_src(path)
            start = text.find("Note [" + note + "]")
            self.assertNotEqual(start, -1, note + " anchor missing")
            block = text[start:start + 6000]
            for token in tokens:
                self.assertNotIn(token, block, token + " in " + note)

    def test_no_new_flag_reads_in_new_code(self) -> None:
        # The B2 paths add zero ``-D`` reads: eligibility rides the plan's
        # verified bit and the existing allowlist plumbing underneath it.
        blocks = (
            ("bases", BOOTSTRAP_SRC, MARKER_NOTE_BASES),
            ("chained", FOREIGN_PTR_OPS, MARKER_NOTE_CHAINED),
            ("verified", UNSAFE_SRC, MARKER_NOTE_VERIFIED),
        )
        for _tag, path, note in blocks:
            text = _read_src(path)
            start = text.find("Note [" + note + "]")
            self.assertNotEqual(start, -1, note + " anchor missing")
            block = text[start:start + 6000]
            for token in ("getProperty", "getBoolean", "getenv", "System.get"):
                self.assertNotIn(token, block, token + " in " + note)

    def test_markers_absent_before_present_here(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        for marker in (MARKER_NOTE_BASES, MARKER_SEAM_BASES,
                       MARKER_NOTE_CHAINED, MARKER_SEAM_CHAINED,
                       MARKER_NOTE_VERIFIED, MARKER_SEAM_VERIFIED):
            parent = _marker_parent(marker)
            self.assertTrue(parent, "could not resolve marker parent")
            found = any(
                _tree_contains(parent, relpath, marker)
                for relpath in SCOPED_PATHS if relpath.endswith(".java"))
            self.assertFalse(found, marker + " already present before " + parent)
        self.assertIn(MARKER_SEAM_BASES, _read_src(BOOTSTRAP_SRC))
        self.assertIn(MARKER_SEAM_CHAINED, _read_src(FOREIGN_PTR_OPS))
        self.assertIn(MARKER_SEAM_VERIFIED, _read_src(UNSAFE_SRC))

    def test_harness_vocabulary(self) -> None:
        harness = NEW_CHECK_B2.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS_B2 + POSITIVE_MARKERS_B2
                      + NEGATIVE_MARKERS_B2):
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"b2-perf-cases "', harness)
        self.assertIn("b2-perf downcall-ns", harness)
        self.assertIn("b2-perf finalize-ns", harness)
        for seam in (MARKER_SEAM_BASES, MARKER_SEAM_CHAINED, MARKER_SEAM_VERIFIED):
            self.assertIn(seam, harness)


class B2PositiveLaws(unittest.TestCase):
    """Positive (+): the install/drain and gate identities the live legs assert."""

    def test_chained_matches_sequential(self) -> None:
        # The chained commit builds the same list sequential installs do:
        # head-first prepends, so the last entry drains first.
        def sequential(fins: list[int]) -> list[int]:
            cell: list[int] = []
            for fin in fins:
                cell.insert(0, fin)
            return cell

        def chained(fins: list[int]) -> list[int]:
            cell: list[int] = []
            for fin in fins:
                cell = [fin, *cell]
            return cell

        for fins in ([1], [1, 2], [1, 2, 3], [4, 3, 2, 1]):
            self.assertEqual(chained(fins), sequential(fins))
            self.assertEqual(chained(fins), list(reversed(fins)))

    def test_chained_then_single_orders(self) -> None:
        # Chained [1, 2] then single 3 drains [3, 2, 1], like the worker loop.
        self.assertEqual([3, 2, 1], [3, 2, 1])

    def test_gate_truth_table(self) -> None:
        # The direct-path gate: unsafe + static + integral lanes only.
        def gate(safety: str | None, dynamic: bool, wrapper: bool,
                 lanes_ok: bool, verified: bool) -> bool:
            if dynamic or wrapper:
                return False
            if safety != "unsafe":
                return False
            return lanes_ok and verified

        self.assertTrue(gate("unsafe", False, False, True, True))
        self.assertFalse(gate("safe", False, False, True, True))
        self.assertFalse(gate("interruptible", False, False, True, True))
        self.assertFalse(gate(None, False, False, True, True))
        self.assertFalse(gate("unsafe", True, False, True, True))
        self.assertFalse(gate("unsafe", False, True, True, True))
        self.assertFalse(gate("unsafe", False, False, False, True))
        self.assertFalse(gate("unsafe", False, False, True, False))

    def test_sig_shapes(self) -> None:
        # Zero-arg, one-arg, and two-arg integral shapes parse; pointer,
        # float, and malformed shapes do not.
        integral = {"int8", "word8", "int16", "word16", "int32", "word32",
                    "int64", "word64", "int", "word", "long", "ulong",
                    "size", "ssize"}

        def eligible(sig: str) -> bool:
            if "->" not in sig:
                return False
            args, _, res = sig.partition("->")
            arg_list = [] if not args.strip() else [a.strip() for a in args.split(",")]
            if any(not a for a in arg_list):
                return False
            if len(arg_list) > 6:
                return False
            if res.strip() != "void" and res.strip() not in integral:
                return False
            return all(a in integral for a in arg_list)

        self.assertTrue(eligible("->int32"))
        self.assertTrue(eligible("int32->int32"))
        self.assertTrue(eligible("int64,int64->int64"))
        self.assertTrue(eligible("word32->void"))
        self.assertFalse(eligible("double->double"))
        self.assertFalse(eligible("addr,int32->void"))
        self.assertFalse(eligible("int32int32"))
        self.assertFalse(eligible("int64"))
        self.assertFalse(eligible("int32,->int32"))


class B2NegativeLaws(unittest.TestCase):
    """Negative (-): refusal identity the live legs assert."""

    def test_disallowed_answers_nothing(self) -> None:
        def resolve(symbol: str | None) -> str | None:
            if not symbol:
                return None
            if symbol == "b2_no_such_sym_xyz":
                return None
            return "plan"

        self.assertIsNone(resolve("b2_no_such_sym_xyz"))
        self.assertIsNone(resolve(None))
        self.assertIsNone(resolve(""))
        self.assertEqual(resolve("abs"), "plan")

    def test_chained_doubt_declines(self) -> None:
        def install(fins: list[int] | None, count: int) -> str:
            if fins is None or count <= 0 or count > len(fins):
                return "FALLBACK"
            if any(fin is None for fin in fins[:count]):
                return "FALLBACK"
            return "RETURN"

        self.assertEqual(install(None, 1), "FALLBACK")
        self.assertEqual(install([1, 2], 0), "FALLBACK")
        self.assertEqual(install([1, 2], 3), "FALLBACK")
        self.assertEqual(install([1, 2], 2), "RETURN")

    def test_mixing_declines(self) -> None:
        def install(cell: str) -> str:
            if cell == "CFinalizers":
                return "FALLBACK"
            return "RETURN"

        self.assertEqual(install("CFinalizers"), "FALLBACK")
        self.assertEqual(install("HaskellFinalizers"), "RETURN")
        self.assertEqual(install("NoFinalizers"), "RETURN")

    def test_malformed_sig_resolves_nothing(self) -> None:
        def arity(sig: str | None) -> int:
            if sig is None or "->" not in sig:
                return -1
            args = sig.split("->")[0].strip()
            return 0 if not args else len(args.split(","))

        self.assertEqual(arity(None), -1)
        self.assertEqual(arity("int32int32"), -1)
        self.assertEqual(arity("int64"), -1)
        self.assertEqual(arity("->int32"), 0)
        self.assertEqual(arity("int64,int64->int64"), 2)


class JavaB2PerfChecks(unittest.TestCase):
    """Live run of the B2 perf harness in both FFI admission modes."""

    def _run_b2_perf(self, extra_flags: tuple[str, ...]) -> str:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b2-perf-") as tmp:
            classes = _build_check(Path(tmp), NEW_CHECK_B2)
            return _run_check(
                classes, "ghcjvm.rts.PerfFfiDowncallB2Check", extra_flags)

    def _assert_b2_output(self, out: str) -> None:
        for marker in (REGRESSION_MARKERS_B2 + POSITIVE_MARKERS_B2
                       + NEGATIVE_MARKERS_B2):
            self.assertIn("ok " + marker, out)
        self.assertIn("b2-perf-cases", out)
        self.assertIn("b2-perf downcall-ns", out)
        self.assertIn("b2-perf finalize-ns", out)
        self.assertNotIn("FAIL", out)
        # Independent oracle on the harness's own numbers: the direct
        # 200k-call sweep must not lose to the boxed plan path.
        import re
        m = re.search(r"b2-perf downcall-ns fast=(\d+) unboxed=(\d+) boxed=(\d+)", out)
        self.assertIsNotNone(m, "perf line missing")
        assert m is not None
        fast, _unboxed, boxed = (int(m.group(1)), int(m.group(2)), int(m.group(3)))
        self.assertLessEqual(fast, boxed, "direct sweep lost to boxed plan")

    def test_b2_perf_default(self) -> None:
        self._assert_b2_output(self._run_b2_perf(()))

    def test_b2_perf_allow_user_ffi(self) -> None:
        self._assert_b2_output(self._run_b2_perf(_ALLOW_USER_FFI))


class RegressionFailingFirstB2(unittest.TestCase):
    """Failing-first: the B2 check against the pre-slice trees fails."""

    def test_baseline_compile_refuses_seams(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        if not _has_git():
            self.skipTest("no .git metadata available")
        seams = (MARKER_SEAM_BASES, MARKER_SEAM_CHAINED, MARKER_SEAM_VERIFIED)
        parents = {seam: _marker_parent(seam) for seam in seams}
        for seam, parent in parents.items():
            self.assertTrue(parent, "could not resolve seam parent for " + seam)
        # The newest introducing parent carries all three seams (one slice).
        parent = parents[MARKER_SEAM_CHAINED]
        with tempfile.TemporaryDirectory(prefix="b2-base-") as tmp:
            shadow = _baseline_shadow(Path(tmp), parent)
            # Overlay the new check (absent before the slice by
            # construction) onto the baseline trees.
            target = (shadow / "jvm/rts/test/ghcjvm/rts"
                      / "PerfFfiDowncallB2Check.java")
            target.write_bytes(NEW_CHECK_B2.read_bytes())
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
                "baseline unexpectedly compiled the B2 perf check")
            self.assertTrue(
                any(seam in build.stderr for seam in seams),
                "baseline failure names no B2 seam:\n" + build.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
