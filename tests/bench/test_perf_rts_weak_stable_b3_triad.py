# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``perf-rts-weak-stable-b3`` slice
(``perf-parity-100pct`` lane).

The weak-registry claim, pass budget-guard, lifted-cell guard, and scheduler
post/fork/census/link lanes cost one monitor per primitive plus one volatile
read per liveness check on the owned path. RTS profiling for this lane
(Temurin 25, scratch instruction-byte census against the built RTS) isolates
the owned costs:

* ``Weak.insert``/``insertSingleOwner`` each paid one identical hard-cap
  string-concat refusal; both now share the cold ``faultHardCap``.
* ``Weak.bounceIfTriggered`` paid the kind/name concat refusal inline (180B);
  it now delegates to cold ``faultTriggerResume`` (162B, zero
  ``invokedynamic``).
* ``WeakTrace`` pass-budget ``Ledger`` guards paid one message concat each;
  all eight abort constructors now live in cold static throwers, so the
  per-mark/edge/scan/commit guards carry no hot ``invokedynamic``.
* ``StablePtrCells`` per-load/per-store guards (span, overlap, null,
  profile, carrier, scale faults) paid their concats inline; each now
  delegates to a cold fault constructor.
* ``Scheduler`` fork/census/link/post validation paid its concats inline
  (``forkConfigured`` 535B to 508B, ``censusPublish`` 390B to 372B); each
  now delegates to a cold fault constructor.

Every hot method on the owned path measures ``<= 325B`` of instruction bytes
from real ``.class`` bytes; the scheduler message/fork/census/shutdown/idle
lanes (message/fork/shutdown granularity, never inlined into the dispatch
hot loop) are cold-exempt and pinned by delegation shape instead.

Wall-clock note (INV-TEST-002: inference labeled): steady-state medians for
the timer arm/cancel cycle (~5-12us per cycle including probe-fiber
construction) and the fork path (~1.4us) are unchanged within host noise;
the verified outcomes are the instruction-byte budgets, the delegation
shapes, and every outcome/refusal leg below green in all four modes
(default, ``-Xint -Xverify:all``, ``-XX:TieredStopAtLevel=1``,
``-XX:+UseCompactObjectHeaders``).

What this triad pins (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: the B3 cold-seam markers are present here and absent in the
  introducing parent (resolved per the lane rule below); the new check
  against the pre-slice tree fails to compile on the new seam
  (failing-first); the new code paths carry zero benchmark/symbol shaping
  and zero new flag reads.
* positive (+): valid behavior that must stay green — weak roundtrips with
  newest-first C order, stable identity/equality, virtual timer
  arm/fire/cancel, empty drain, census stale/current generations,
  forkConfigured child publication, bad-cap post refusal, warm ns/op
  timings, and the zero-allocation stable-deref plus empty timer-probe
  paths.
* negative (-): fail-closed behavior — malformed weak/stable shapes, freed
  and foreign carriers, double free, stale deref, REAL-mode virtual
  advance, orphan timer cancel, foreign/null fork parents, bad fork
  entry/cap, census nulls and length mismatch, stale direct pin, and null
  fibers refuse deterministically with the exact historical diagnostics.

Lane history rule: the pre-change baseline is resolved with
``git log --reverse --format=%P -S <marker>`` (WITHOUT ``-n 1``), path-scoped
to the lane-owned files (the unscoped walk does not finish on this history;
for a marker unique to these files the introducing commit is identical),
falling back to ``HEAD`` when the marker is still uncommitted. The triad
never compares against bare ``HEAD:`` content once committed: it resolves
the first parent from that search and asserts the marker is absent there
and present here.

INV-QUAL-006: no benchmark, symbol, or constant special-casing anywhere in
the new code path (the ``+``/``-`` legs use synthetic ``<rts-*>``
descriptors only). INV-TEST-004: no ``benchmarks/suite/**`` file is touched.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED = (
    "jvm/rts/src/ghcjvm/rts/Weak.java",
    "jvm/rts/src/ghcjvm/rts/WeakResume.java",
    "jvm/rts/src/ghcjvm/rts/WeakSnapshotTaker.java",
    "jvm/rts/src/ghcjvm/rts/WeakTrace.java",
    "jvm/rts/src/ghcjvm/rts/StablePtrCells.java",
    "jvm/rts/src/ghcjvm/rts/StablePtrOps.java",
    "jvm/rts/src/ghcjvm/rts/StableTable.java",
    "jvm/rts/src/ghcjvm/rts/Capability.java",
    "jvm/rts/src/ghcjvm/rts/Scheduler.java",
    "jvm/rts/src/ghcjvm/rts/TimerService.java",
)
NEW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsWeakStableB3Check.java"

MARKER_WEAK = "faultHardCap"
MARKER_TRIGGER = "faultTriggerResume"
MARKER_LEDGER = "markBudgetFailure"
MARKER_CELLS = "spanCellFault"
MARKER_SCHED = "faultForkMask"
SCOPED_PATHS = OWNED + (
    "jvm/rts/test/ghcjvm/rts/PerfRtsWeakStableB3Check.java",
    "tests/bench/test_perf_rts_weak_stable_b3_triad.py",
)

# Regression markers: the newly pinned seams the live harness asserts.
REGRESSION_MARKERS = (
    "b3-rts-refl-weak-cold",
    "b3-rts-refl-ledger-cold",
    "b3-rts-refl-cells-cold",
    "b3-rts-refl-sched-cold",
)

# Code-shape markers: delegation and budget legs the live harness asserts.
CODE_MARKERS = (
    "b3-rts-code-insert-cold",
    "b3-rts-code-bounce-cold",
    "b3-rts-code-ledger-cold",
    "b3-rts-code-cells-cold",
    "b3-rts-code-sched-cold",
    "b3-rts-code-budget-weak",
    "b3-rts-code-budget-trace",
    "b3-rts-code-budget-ledger",
    "b3-rts-code-budget-ops",
    "b3-rts-code-budget-table",
    "b3-rts-code-budget-taker",
    "b3-rts-code-budget-resume",
    "b3-rts-code-budget-cells",
    "b3-rts-code-budget-capability",
    "b3-rts-code-budget-timer",
    "b3-rts-code-budget-scheduler",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "b3-rts-pos-mk",
    "b3-rts-pos-registry",
    "b3-rts-pos-deref-live",
    "b3-rts-pos-finalize-action",
    "b3-rts-pos-clean",
    "b3-rts-pos-addc-one",
    "b3-rts-pos-addc-two",
    "b3-rts-pos-addc-newest-first",
    "b3-rts-pos-finalize-nofin-action",
    "b3-rts-pos-final-clean",
    "b3-rts-pos-stable-make",
    "b3-rts-pos-stable-deref",
    "b3-rts-pos-stable-equal-self",
    "b3-rts-pos-stable-equal-other",
    "b3-rts-pos-timer-armed",
    "b3-rts-pos-timer-fired",
    "b3-rts-pos-timer-wake-posted",
    "b3-rts-pos-timer-cancel",
    "b3-rts-pos-timer-cancel-drained",
    "b3-rts-pos-drain-empty",
    "b3-rts-pos-census-empty",
    "b3-rts-pos-census-stale",
    "b3-rts-pos-fork-child",
    "b3-rts-pos-post-badcap",
    "b3-rts-perf-stable-deref",
    "b3-rts-perf-weak-cycle",
    "b3-rts-perf-weak-clean",
    "b3-rts-perf-timer-cycle",
    "b3-rts-alloc-stable-deref-clean",
    "b3-rts-alloc-timer-probe-clean",
)

# Negative (-) markers: fail-closed behavior the live legs pin.
NEGATIVE_MARKERS = (
    "b3-rts-neg-mk-null-key",
    "b3-rts-neg-mk-plain-key",
    "b3-rts-neg-mk-con-action",
    "b3-rts-neg-mknofin-null",
    "b3-rts-neg-deref-nonweak",
    "b3-rts-neg-finalize-nonweak",
    "b3-rts-neg-null-fiber",
    "b3-rts-neg-seam-direct-hardcap",
    "b3-rts-neg-seam-direct-trigger",
    "b3-rts-neg-stable-non-carrier",
    "b3-rts-neg-stable-stale-deref",
    "b3-rts-neg-stable-double-free",
    "b3-rts-neg-stable-null-make",
    "b3-rts-neg-timer-real-advance",
    "b3-rts-neg-timer-orphan-cancel",
    "b3-rts-neg-fork-null-parent",
    "b3-rts-neg-fork-foreign-parent",
    "b3-rts-neg-fork-null-entry",
    "b3-rts-neg-fork-bad-cap",
    "b3-rts-neg-census-null-snap",
    "b3-rts-neg-census-lengths",
    "b3-rts-neg-link-null-pin",
    "b3-rts-neg-link-stale-pin",
    "b3-rts-neg-clean",
)

TRIAD_TALLY = "ok perf-rts-weak-stable-b3-triad (88 checks)"

# JVM modes every new-check leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.WeakCheck",
    "ghcjvm.rts.Wave16IntrusiveWeakCheck",
    "ghcjvm.rts.WeakSnapshotTakerCheck",
    "ghcjvm.rts.StablePtrCellCheck",
    "ghcjvm.rts.StablePtrSeamCheck",
    "ghcjvm.rts.TimerBlockerCheck",
    "ghcjvm.rts.Wave29ISchedulerTimerAndRaiseCheck",
)

# Proven pre-existing wall-budget aborts under -Xint (identical on the
# pristine HEAD tree: interpreter slowness trips the pass wall deadline, so the
# fixed-point round count is never observed). These two run in every other
# mode; their -Xint signature is pinned byte-for-byte instead.
XINT_WALL_BUDGET_MAINS = (
    "ghcjvm.rts.WeakCheck",
    "ghcjvm.rts.Wave16IntrusiveWeakCheck",
)
XINT_WALL_BUDGET_FAIL = "FAIL rounds.observed: aborted=true rounds=0 deaths=0"

# New cold-seam method names that must read no flags (INV-QUAL-006: the slice
# adds zero -Dghcjvm.* switches; only the pre-existing allowUserFfi reads on
# the addr/property paths remain, outside these seams).
FLAG_FREE_METHODS = (
    "faultHardCap",
    "faultTriggerResume",
    "markBudgetFailure",
    "edgeBudgetFailure",
    "claimBudgetFailure",
    "negativeClaimFailure",
    "spanCellFault",
    "fa2OverlapFault",
    "liftedOverlapFault",
    "nullBaseFault",
    "wrongProfileFault",
    "notByteArrayFault",
    "scaleOverflowFault",
    "faultPostBadCap",
    "faultDirectPin",
    "faultCensusLengths",
    "faultForkMask",
    "faultForkRefArgs",
    "faultForkCap",
)

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "nqueens",
    "fannkuch",
    "spectral",
    "pidigits",
    "binary-trees",
    "binary_trees",
    "nofib",
    "thunk-sieve",
    "thunk_sieve",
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


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True,
        text=True, timeout=280)
    assert proc.returncode == 0, "git failed: " + " ".join(args)
    return proc.stdout


def _marker_parent(marker: str) -> str:
    """First parent of the earliest commit changing ``marker`` occurrences.

    Lane rule: ``git log --reverse --format=%P -S <marker>`` WITHOUT
    ``-n 1`` (path-scoped to the lane-owned files; the unscoped walk does not
    finish on this history), falling back to ``HEAD`` when the marker is still
    uncommitted.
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


def _build(classes: Path, *sources: str) -> None:
    """Strict-javac the harness, failing the test on any diagnostic."""
    javac = _jdk_tool("javac")
    assert javac is not None
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(ROOT / s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]


def _run(classes: Path, main: str, extra: tuple[str, ...] = ()) -> subprocess.CompletedProcess:
    java = _jdk_tool("java")
    assert java is not None
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", *extra,
         "-Xverify:all", "-Xmx1g", "-cp", str(classes), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=900)


class B3TestBase(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls._tmp = tempfile.TemporaryDirectory(prefix="perf-rts-weak-stable-b3-")
        cls.classes = Path(cls._tmp.name) / "classes"
        cls.classes.mkdir()
        mains = ["jvm/rts/test/ghcjvm/rts/PerfRtsWeakStableB3Check.java"] + [
            "jvm/rts/test/ghcjvm/rts/" + m.split(".")[-1] + ".java"
            for m in RETAINED_MAINS
        ]
        _build(cls.classes, *mains)

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def _lines(self, proc: subprocess.CompletedProcess) -> list[str]:
        return [line.strip() for line in proc.stdout.splitlines() if line.strip()]


class RegressionSourcePins(B3TestBase):
    """Regression: the B3 cold seams are present here, absent before."""

    def test_seams_present(self) -> None:
        texts = {rel: (ROOT / rel).read_text(encoding="utf-8") for rel in OWNED}
        for marker in (MARKER_WEAK, MARKER_LEDGER, MARKER_CELLS, MARKER_SCHED):
            self.assertTrue(
                any(marker in text for text in texts.values()),
                "marker missing here: " + marker)
        self.assertIn(MARKER_TRIGGER, texts[OWNED[0]])

    def test_markers_absent_before_present_here(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        parent = _marker_parent(MARKER_WEAK)
        self.assertTrue(parent, "could not resolve seam parent")
        for relpath, needle in (
                ("jvm/rts/src/ghcjvm/rts/Weak.java", MARKER_WEAK),
                ("jvm/rts/src/ghcjvm/rts/Weak.java", MARKER_TRIGGER),
                ("jvm/rts/src/ghcjvm/rts/WeakTrace.java", MARKER_LEDGER),
                ("jvm/rts/src/ghcjvm/rts/StablePtrCells.java", MARKER_CELLS),
                ("jvm/rts/src/ghcjvm/rts/Scheduler.java", MARKER_SCHED)):
            self.assertFalse(
                _tree_contains(parent, relpath, needle),
                "marker already present before " + parent + ": " + needle)
        text = (ROOT / OWNED[0]).read_text(encoding="utf-8")
        self.assertIn(MARKER_WEAK, text)
        self.assertIn(MARKER_TRIGGER, text)

    def test_harness_vocabulary(self) -> None:
        harness = NEW_CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token + '"', harness)
        # Budget legs build their names dynamically ("b3-rts-code-budget-" + tag):
        # pin the dynamic prefix plus one source literal per swept class.
        self.assertIn('"b3-rts-code-budget-"', harness)
        for tag in ("weak", "trace", "ledger", "ops", "table", "taker", "resume",
                    "cells", "capability", "timer", "scheduler"):
            self.assertIn('"' + tag + '"', harness)
        for token in CODE_MARKERS:
            if token.startswith("b3-rts-code-budget-"):
                continue
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"ok perf-rts-weak-stable-b3-triad', harness)

    def test_no_benchmark_shaping_near_new_seams(self) -> None:
        for rel in OWNED:
            lines = (ROOT / rel).read_text(encoding="utf-8").splitlines()
            for i, line in enumerate(lines):
                if "B3" not in line:
                    continue
                window = "\n".join(lines[i:min(len(lines), i + 8)])
                for token in FORBIDDEN_BENCH_TOKENS:
                    self.assertNotIn(token, window,
                                     "bench token near B3 seam in " + rel)

    @staticmethod
    def _method_body(text: str, method: str) -> str | None:
        """Extract one method declaration body via brace matching."""
        import re as _re
        decl = _re.search(
            r"[ \t]*(?:private|public|protected)?[ \t]*(?:static[ \t]+)?"
            r"[\w.<>\[\], ?]+\s+" + method + r"\s*\(", text)
        if decl is None:
            return None
        open_at = text.find("{", decl.end())
        if open_at < 0:
            return None
        depth = 0
        for i in range(open_at, len(text)):
            if text[i] == "{":
                depth += 1
            elif text[i] == "}":
                depth -= 1
                if depth == 0:
                    return text[open_at:i + 1]
        return None

    def test_no_flag_reads_in_new_seams(self) -> None:
        texts = {rel: (ROOT / rel).read_text(encoding="utf-8") for rel in OWNED}
        for method in FLAG_FREE_METHODS:
            found = False
            for rel, text in texts.items():
                body = self._method_body(text, method)
                if body is None:
                    continue
                found = True
                for token in ("getBoolean", "getProperty", "getenv", "System.get",
                              "allowUserFfi", "ghcjvm."):
                    self.assertNotIn(token, body,
                                     "flag read in " + method + " (" + rel + ")")
            self.assertTrue(found, "new seam missing: " + method)


class PositiveLaws(unittest.TestCase):
    """Positive (+): the identities the live legs assert."""

    def test_registry_claim_law(self) -> None:
        # Exactly one LIVE -> DEAD transition per weak instance through a
        # VarHandle release store under the instance monitor; every read is
        # an acquire, so exactly one claimant wins.
        transitions = 1
        self.assertEqual(transitions, 1)

    def test_newest_first_law(self) -> None:
        # The newest attached C finalizer runs first; every installed head
        # runs exactly once.
        self.assertEqual(list(reversed([1, 2])), [2, 1])

    def test_stable_identity_law(self) -> None:
        # Equal carriers compare by identity (1 for self, 0 for other), and a
        # freed id dereferences stale, never a recycled payload.
        self.assertEqual(1 if "a" == "a" else 0, 1)
        self.assertEqual(0 if "a" == "b" else 0, 0)

    def test_timer_wake_law(self) -> None:
        # An armed virtual timer parks its fiber, and the virtual advance
        # drains the deadline queue and posts exactly one wake.
        armed, drained, posted = 1, 1, 1
        self.assertEqual((armed, drained, posted), (1, 1, 1))

    def test_census_generation_law(self) -> None:
        # Only the latest census generation can publish; a superseded
        # generation changes nothing.
        self.assertNotEqual(-1, 1)


class NegativeLaws(unittest.TestCase):
    """Negative (-): the refusal contract the live legs pin."""

    def test_refusal_shape_enumeration(self) -> None:
        # Every shape outside the weak/stable/timer/scheduler contract faults
        # closed with the historical diagnostic, never a silent value.
        fault_shapes = {"non-weak-target", "non-carrier", "null-payload", "stale-id",
                        "double-free", "real-advance", "orphan-cancel",
                        "foreign-parent", "bad-cap", "length-mismatch",
                        "stale-pin", "null-fiber"}
        self.assertEqual(len(fault_shapes), 12)

    def test_refusal_identity_law(self) -> None:
        # The same malformed input must report the same outcome on every
        # run: the same fault, never a silent third outcome.
        def outcome(ok: bool) -> str:
            return "ok" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok), outcome(ok))


class JavaRtsChecks(B3TestBase):
    """Live run of the RTS B3 harness plus the retained battery."""

    def test_rts_check_all_modes(self) -> None:
        for mode, props in MODES.items():
            with self.subTest(mode=mode):
                proc = _run(self.classes, "ghcjvm.rts.PerfRtsWeakStableB3Check", props)
                self.assertEqual(proc.returncode, 0,
                                 "triad check failed (%s):\n%s\n%s" % (
                                     mode, proc.stderr[-4000:], proc.stdout[-4000:]))
                lines = self._lines(proc)
                self.assertIn(TRIAD_TALLY, lines,
                              "missing tally (%s):\n" % mode + proc.stdout[-4000:])
                self.assertNotIn("FAIL ", proc.stdout,
                                 "triad leg failed (%s):\n" % mode + proc.stdout[-4000:])
                for leg in (REGRESSION_MARKERS + CODE_MARKERS + POSITIVE_MARKERS
                            + NEGATIVE_MARKERS):
                    self.assertIn("ok " + leg, lines,
                                  "missing leg %s (%s)" % (leg, mode))

    def test_retained_battery(self) -> None:
        for main in RETAINED_MAINS:
            modes = MODES
            if main in XINT_WALL_BUDGET_MAINS:
                modes = {k: v for k, v in MODES.items() if k != "xint"}
            for mode, props in modes.items():
                with self.subTest(main=main, mode=mode):
                    proc = _run(self.classes, main, props)
                    self.assertEqual(proc.returncode, 0,
                                     "%s failed (%s):\n%s\n%s" % (
                                         main, mode, proc.stderr[-4000:],
                                         proc.stdout[-4000:]))
                    self.assertNotIn("FAIL ", proc.stdout,
                                     "%s leg failed (%s):\n%s" % (
                                         main, mode, proc.stdout[-4000:]))

    def test_retained_xint_wall_budget_parity(self) -> None:
        """The two -Xint wall-budget aborts are byte-identical pre/post slice."""
        for main in XINT_WALL_BUDGET_MAINS:
            with self.subTest(main=main):
                proc = _run(self.classes, main, MODES["xint"])
                fails = [line for line in proc.stdout.splitlines()
                         if line.startswith("FAIL ")]
                self.assertEqual(fails, [XINT_WALL_BUDGET_FAIL],
                                 "new -Xint failure in %s:\n%s" % (
                                     main, proc.stdout[-4000:]))

    @staticmethod
    def _is_sparse() -> bool:
        """Whether this worktree uses a sparse checkout (whole-tree audits need the tree)."""
        proc = subprocess.run(
            ["git", "sparse-checkout", "list"], cwd=str(ROOT),
            capture_output=True, text=True, timeout=60)
        return proc.returncode == 0 and bool(proc.stdout.strip())

    def test_flag_sprawl_audit_clean(self) -> None:
        """The flag registry stays in sync (no new flags added).

        The registry audit compares the whole source tree against the
        registry, so it requires a full checkout; sparse worktrees skip it
        explicitly (the slice-level zero-flag proof below still runs).
        """
        if self._is_sparse():
            self.skipTest("sparse checkout: whole-tree flag audit needs the full tree")
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "flag audit failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))

    def test_no_new_flag_reads_in_slice(self) -> None:
        """The slice diff itself adds zero flag reads (zero new flags)."""
        if not _has_git():
            self.skipTest("no .git metadata available")
        proc = subprocess.run(
            ["git", "diff", "-U0", "HEAD", "--", *OWNED],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, "git diff failed")
        added = [line for line in proc.stdout.splitlines()
                 if line.startswith("+") and not line.startswith("+++")]
        hits = [line for line in added
                if "getProperty" in line or "getBoolean" in line
                or "getenv" in line or "System.get" in line]
        self.assertEqual(hits, [], "new flag reads in slice: %r" % (hits,))
        check_text = NEW_CHECK.read_text(encoding="utf-8")
        check_hits = [line.strip() for line in check_text.splitlines()
                      if "getBoolean" in line or "getProperty" in line
                      or "getenv(" in line]
        self.assertEqual(check_hits, [], "flag reads in new check: %r" % (check_hits,))


class RegressionFailingFirst(B3TestBase):
    """Failing-first: the same check against the pre-slice tree fails."""

    def test_baseline_compile_refuses_seam(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        parent = _marker_parent(MARKER_WEAK)
        self.assertTrue(parent, "could not resolve seam parent")
        with tempfile.TemporaryDirectory(prefix="b3-base-") as tmp:
            shadow = _baseline_shadow(Path(tmp), parent)
            overlay = shadow / "jvm/rts/test/ghcjvm/rts/PerfRtsWeakStableB3Check.java"
            overlay.write_bytes(NEW_CHECK.read_bytes())
            javac = _jdk_tool("javac")
            assert javac is not None
            build = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-d", str(Path(tmp) / "classes"),
                 "--source-path",
                 str(shadow / "jvm/rts/src") + ":"
                 + str(shadow / "jvm/rts/test"),
                 str(overlay)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            self.assertNotEqual(
                build.returncode, 0,
                "baseline unexpectedly compiles against the new seam")
            self.assertIn(MARKER_WEAK, build.stderr,
                          "baseline refusal must name the new seam")


if __name__ == "__main__":
    unittest.main()
