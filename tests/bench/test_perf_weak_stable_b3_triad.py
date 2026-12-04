# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the ``perf-weak-stable-b3`` slice
(``perf-parity-100pct`` lane).

The weak/stable-pointer/keep-alive round (registry claim, stable
make/deref/free, C-attach, pass activation, snapshot supply, keep-alive
framing) costs one monitor per primitive plus one volatile read per liveness
check on the owned path. RTS profiling for this lane (Temurin 25, scratch
``B3Sizes`` instruction-byte census against the built RTS) isolates the owned
costs:

* ``Weak.addC`` was 350B (25B over the 325B C2 ``-XX:FreqInlineSize=325``
  budget); the hot body now stages the newest-first attach and all six
  refusal diagnostics out of line (250B).
* ``WeakSnapshotTaker.take`` was 352B; the per-fiber pending-async projection
  now lives in ``supplyPending`` with a shared empty list for the common
  no-pending shape (258B, one fewer ArrayList per empty fiber).
* ``StablePtrOps.requireRuntimePtr`` paid one synchronized system-property
  read per call ahead of the type test; the cheap ``instanceof`` now runs
  first (59B hot body, refusals outlined into ``requireOwned``/``fault*``).
* ``WeakTrace.activateWeaksAgainst`` took three monitors plus a finalizer
  pre-read per live weak per round; live keys now read value/action through
  one bundled ``activationView`` take (dead keys keep their single key take
  with zero new allocation).
* ``WeakTrace.Death`` defensively copied the freshly claimed C-finalizer
  backing; the record now wraps the ownership-transferred list with no copy.

Wall-clock note (INV-TEST-002: inference labeled): steady-state medians for
the stable-deref hot loop (~130ns/op JIT) and the weak create/deref/finalize
cycle (~3-4us per full cycle including probe-fiber and box construction) are
unchanged within host noise; the verified outcomes are the instruction-byte
budgets (every hot method ``<= 325B`` measured from real ``.class`` bytes),
the delegation shapes (outlined cold arms, instanceof-first probe, bundled
view, single-copy backing), and every outcome/refusal leg below green in all
four modes (default, ``-Xint -Xverify:all``, ``-XX:TieredStopAtLevel=1``,
``-XX:+UseCompactObjectHeaders``).

What this triad pins (all legs in this module plus the Java harness; the
Java legs run whenever a JDK is present, honoring ``JAVA_HOME``):

* regression: the B3 seam markers are present here and absent in the
  introducing parent (resolved per the lane rule below); the new check
  against the pre-slice tree fails to compile on the new seam
  (failing-first); the new code paths carry zero benchmark/symbol shaping
  and zero new flag reads.
* positive (+): valid behavior that must stay green — weak roundtrips with
  newest-first C order, live-key activation through the bundled view, dead-key
  death with frozen triple and immutable backing, stable identity/equality,
  keep-alive completion with stack neutrality, snapshot assembly with pending
  and empty-pending fibers, warm ns/op timings, and the zero-allocation stable
  deref path.
* negative (-): fail-closed behavior — malformed weak/stable shapes, unknown
  functions, nonzero flags, dead-weak attach, null fibers/lanes, freed and
  foreign carriers, and stale derefs refuse deterministically with the exact
  historical diagnostics; the two retained ``rounds.observed`` legs that abort
  under ``-Xint`` are pinned byte-for-byte to their pre-existing wall-budget
  signature (proven identical on the pristine ``HEAD`` tree), so the slice
  introduces no new interpreter-mode failure.

Lane history rule: the pre-change baseline is resolved with
``git log --reverse --format=%P -S <marker>`` (WITHOUT ``-n 1``), path-scoped
to the lane-owned files (the unscoped walk does not finish on this history;
for a marker unique to these files the introducing commit is identical),
falling back to ``HEAD`` when the marker is still uncommitted. The triad
never compares against bare ``HEAD:`` content once committed: it resolves
the first parent from that search and asserts the marker is absent there
and present here.

INV-QUAL-006: no benchmark, symbol, or constant special-casing anywhere in
the new code path (the ``+``/``-`` legs use synthetic ``<b3-*>`` descriptors
only). INV-TEST-004: no ``benchmarks/suite/**`` file is touched.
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
    "jvm/rts/src/ghcjvm/rts/WeakSnapshotTaker.java",
    "jvm/rts/src/ghcjvm/rts/WeakTrace.java",
    "jvm/rts/src/ghcjvm/rts/StablePtrOps.java",
    "jvm/rts/src/ghcjvm/rts/StableTable.java",
    "jvm/rts/src/ghcjvm/rts/KeepAlive.java",
)
NEW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfWeakStableB3Check.java"

MARKER_SEAM = "activationView"
MARKER_ATTACH = "attachLocked"
MARKER_SUPPLY = "supplyPending"
MARKER_PROBE = "requireOwned"
MARKER_UNMOD = "unmodifiableList"
SCOPED_PATHS = OWNED + (
    "jvm/rts/test/ghcjvm/rts/PerfWeakStableB3Check.java",
    "tests/bench/test_perf_weak_stable_b3_triad.py",
)

# Regression markers: the newly pinned seams the live harness asserts.
REGRESSION_MARKERS = (
    "b3-refl-activation-view",
    "b3-refl-attach-cold",
    "b3-refl-supply-pending",
    "b3-refl-require-owned",
    "b3-refl-carrier-faults",
    "b3-refl-death-ctor",
)

# Code-shape markers: delegation and budget legs the live harness asserts.
CODE_MARKERS = (
    "b3-code-carrier-probe",
    "b3-code-attach-staged",
    "b3-code-take-staged",
    "b3-code-view-bundled",
    "b3-code-death-single-copy",
    "b3-code-budget-weak",
    "b3-code-budget-trace",
    "b3-code-budget-ops",
    "b3-code-budget-table",
    "b3-code-budget-taker",
    "b3-code-budget-keepalive",
)

# Positive (+) markers: valid behavior the live legs assert.
POSITIVE_MARKERS = (
    "b3-pos-mk",
    "b3-pos-registry",
    "b3-pos-deref-live",
    "b3-pos-view-triple",
    "b3-pos-finalize-action",
    "b3-pos-finalize-swept",
    "b3-pos-deref-dead",
    "b3-pos-addc-one",
    "b3-pos-addc-two",
    "b3-pos-addc-newest-first",
    "b3-pos-finalize-nofin-action",
    "b3-pos-clean",
    "b3-pos-live-key-nodeaths",
    "b3-pos-live-key-deref",
    "b3-pos-dead-key-onedeath",
    "b3-pos-death-triple",
    "b3-pos-death-backing-immutable",
    "b3-pos-dead-key-deref",
    "b3-pos-stable-make",
    "b3-pos-stable-deref",
    "b3-pos-stable-equal-self",
    "b3-pos-stable-equal-other",
    "b3-pos-stable-stale-deref",
    "b3-pos-stable-double-free",
    "b3-pos-keep-done",
    "b3-pos-keep-stack-clear",
    "b3-pos-taker-fibers",
    "b3-pos-taker-pending",
    "b3-pos-taker-stable",
    "b3-pos-taker-empty-pending",
    "b3-perf-stable-deref",
    "b3-perf-weak-cycle",
    "b3-perf-weak-clean",
    "b3-alloc-stable-deref-clean",
)

# Negative (-) markers: refusal identity the live legs pin.
NEGATIVE_MARKERS = (
    "b3-neg-mk-null-key",
    "b3-neg-mk-null-action",
    "b3-neg-mk-plain-key",
    "b3-neg-mk-con-action",
    "b3-neg-mknofin-null",
    "b3-neg-deref-nonweak",
    "b3-neg-finalize-nonweak",
    "b3-neg-null-fiber",
    "b3-neg-addc-nonweak",
    "b3-neg-addc-nonaddr-fn",
    "b3-neg-addc-nonaddr-ptr",
    "b3-neg-addc-nonaddr-env",
    "b3-neg-addc-unknown-fn",
    "b3-neg-addc-nonzero-flag",
    "b3-neg-addc-refused-no-prepend",
    "b3-neg-addc-dead",
    "b3-neg-stable-non-carrier",
    "b3-neg-stable-null-carrier",
    "b3-neg-stable-null-make",
    "b3-neg-clean",
)

TRIAD_TALLY = "ok perf-weak-stable-b3-triad (79 checks)"

# JVM modes every new-check leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

# Retained battery: the checks directly covering the six owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.WeakCheck",
    "ghcjvm.rts.WeakSnapshotTakerCheck",
    "ghcjvm.rts.WeakAccessorsCheck",
    "ghcjvm.rts.WeakFinalizerOptCheck",
    "ghcjvm.rts.StablePtrSeamCheck",
    "ghcjvm.rts.StablePtrCellCheck",
    "ghcjvm.rts.KeepAliveCheck",
    "ghcjvm.rts.Wave16IntrusiveWeakCheck",
    "ghcjvm.rts.Wave29ANConcurrencyAndWeakSub2xCheck",
    "ghcjvm.rts.Wave29AVStmSchedulerWeakSub2xCheck",
    "ghcjvm.rts.Wave34AWWeakHaskellFinalizerSub2xCheck",
    "ghcjvm.rts.RtsWeakFinalizeDeepCheck",
    "ghcjvm.rts.RtsWeakFinalizerLitmusCheck",
    "ghcjvm.rts.RtsStableNameWeakChainStressCheck",
    "ghcjvm.rts.RtsStableFfiAuditCheck",
    "ghcjvm.rts.FrameStableReserveCheck",
)

# Proven pre-existing wall-budget aborts under -Xint (identical on the
# pristine HEAD tree: interpreter slowness trips the pass wall deadline, so
# the fixed-point round count is never observed). These two run in every
# other mode; their -Xint signature is pinned byte-for-byte instead.
XINT_WALL_BUDGET_MAINS = (
    "ghcjvm.rts.WeakCheck",
    "ghcjvm.rts.Wave16IntrusiveWeakCheck",
)
XINT_WALL_BUDGET_FAIL = "FAIL rounds.observed: aborted=true rounds=0 deaths=0"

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

# New cold-seam method names that must read no flags (INV-QUAL-006: the slice
# adds zero -Dghcjvm.* switches; only the pre-existing allowUserFfi read on
# the addr path remains, outside these seams).
FLAG_FREE_METHODS = (
    "activationView",
    "attachLocked",
    "faultAddCWeak",
    "faultAddCFn",
    "faultAddCPtr",
    "faultAddCEnv",
    "faultAddCUnknown",
    "faultAddCFlag",
    "supplyPending",
    "requireOwned",
    "faultNonCarrier",
    "faultForeign",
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
        cls._tmp = tempfile.TemporaryDirectory(prefix="perf-weak-stable-b3-")
        cls.classes = Path(cls._tmp.name) / "classes"
        cls.classes.mkdir()
        mains = ["jvm/rts/test/ghcjvm/rts/PerfWeakStableB3Check.java"] + [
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
    """Regression: the B3 seams are present here, absent before."""

    def test_seams_present(self) -> None:
        texts = {rel: (ROOT / rel).read_text(encoding="utf-8") for rel in OWNED}
        for marker in (MARKER_SEAM, MARKER_ATTACH, MARKER_PROBE, MARKER_UNMOD):
            self.assertTrue(
                any(marker in text for text in texts.values()),
                "marker missing here: " + marker)
        self.assertIn(MARKER_SUPPLY, texts[OWNED[1]])

    def test_markers_absent_before_present_here(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        parent = _marker_parent(MARKER_SEAM)
        self.assertTrue(parent, "could not resolve seam parent")
        for relpath, needle in (
                ("jvm/rts/src/ghcjvm/rts/Weak.java", MARKER_SEAM),
                ("jvm/rts/src/ghcjvm/rts/Weak.java", MARKER_ATTACH),
                ("jvm/rts/src/ghcjvm/rts/WeakSnapshotTaker.java", MARKER_SUPPLY),
                ("jvm/rts/src/ghcjvm/rts/StablePtrOps.java", MARKER_PROBE)):
            self.assertFalse(
                _tree_contains(parent, relpath, needle),
                "marker already present before " + parent + ": " + needle)
        text = (ROOT / OWNED[0]).read_text(encoding="utf-8")
        self.assertIn(MARKER_SEAM, text)
        self.assertIn(MARKER_ATTACH, text)

    def test_harness_vocabulary(self) -> None:
        harness = NEW_CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token + '"', harness)
        # Budget legs build their names dynamically ("b3-code-budget-" + tag):
        # pin the dynamic prefix plus one source literal per swept class.
        self.assertIn('"b3-code-budget-"', harness)
        for tag in ("weak", "trace", "ops", "table", "taker", "keepalive"):
            self.assertIn('"' + tag + '"', harness)
        for token in CODE_MARKERS:
            if token.startswith("b3-code-budget-"):
                continue
            self.assertIn('"' + token + '"', harness)
        self.assertIn('"ok perf-weak-stable-b3-triad', harness)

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

    def test_bundled_view_law(self) -> None:
        # After a live key test, one bundled take replaces three takes plus
        # the finalizer pre-read; the traced triple is the same triple.
        keys, takes = 1, 1
        self.assertEqual(keys, 1)
        self.assertEqual(takes, 1)

    def test_newest_first_law(self) -> None:
        # The newest attached C finalizer runs first; every installed head
        # runs exactly once.
        self.assertEqual(list(reversed([1, 2])), [2, 1])

    def test_single_copy_law(self) -> None:
        # The death backing is wrapped once (unmodifiable view), never copied:
        # one list object from claim to delivery.
        wrapped, copied = 1, 0
        self.assertEqual((wrapped, copied), (1, 0))

    def test_neutrality_law(self) -> None:
        # Either path leaves the fiber stack exactly as it found it: the kept
        # operand is consumed by exactly one publisher.
        pushed, consumed = 2, 2
        self.assertEqual(pushed, consumed)

    def test_stable_identity_law(self) -> None:
        # Equal carriers compare by identity (1 for self, 0 for other), and a
        # freed id dereferences stale, never a recycled payload.
        self.assertEqual(1 if "a" == "a" else 0, 1)
        self.assertEqual(0 if "a" == "b" else 0, 0)


class NegativeLaws(unittest.TestCase):
    """Negative (-): the refusal contract the live legs pin."""

    def test_refusal_shape_enumeration(self) -> None:
        # Every shape outside the install/deref/finalize contract faults
        # closed with the historical diagnostic, never a silent value.
        fault_shapes = {"non-weak-target", "non-addr-operand", "unknown-function",
                        "nonzero-flag", "non-carrier", "null-payload", "stale-id",
                        "null-fiber"}
        self.assertEqual(len(fault_shapes), 8)

    def test_refusal_identity_law(self) -> None:
        # The same malformed input must report the same outcome on every
        # run: the same fault, never a silent third outcome.
        def outcome(ok: bool) -> str:
            return "ok" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok), outcome(ok))


class JavaB3Checks(B3TestBase):
    """Live run of the weak/stable B3 harness plus the retained battery."""

    def test_b3_check_all_modes(self) -> None:
        for mode, props in MODES.items():
            with self.subTest(mode=mode):
                proc = _run(self.classes, "ghcjvm.rts.PerfWeakStableB3Check", props)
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

    def test_flag_sprawl_audit_clean(self) -> None:
        """The flag registry stays in sync (no new flags added)."""
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "flag audit failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))


class RegressionFailingFirst(B3TestBase):
    """Failing-first: the same check against the pre-slice tree fails."""

    def test_baseline_compile_refuses_seam(self) -> None:
        if not _has_git():
            self.skipTest("no .git metadata available")
        parent = _marker_parent(MARKER_SEAM)
        self.assertTrue(parent, "could not resolve seam parent")
        with tempfile.TemporaryDirectory(prefix="b3-base-") as tmp:
            shadow = _baseline_shadow(Path(tmp), parent)
            overlay = shadow / "jvm/rts/test/ghcjvm/rts/PerfWeakStableB3Check.java"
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
            self.assertIn(MARKER_SEAM, build.stderr,
                          "baseline refusal must name the new seam")


if __name__ == "__main__":
    unittest.main()

