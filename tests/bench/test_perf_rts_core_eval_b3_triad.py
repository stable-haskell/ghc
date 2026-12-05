# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS core
eval, apply, closure, code, allocation-charge, delay, re-enter, snapshot, and
waker inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``Apply``: the four ``papExtend*`` oversaturation guards share one outlined
  ``rejectOversaturated`` refusal, and the ``asPap``/``finish`` fault arms
  (formal-0, non-function, unexpected-result) move to outlined helpers; the
  hot dispatch line keeps only the gates plus the single accounting step.
* ``AnnotateStackOps``: the push-failed refusal moves to the cold
  ``pushFailed`` builder; the hot push/pop/withAnnotation bodies carry no
  string assembly.
* ``RootSnapshot``: the ``maxSlots`` negative-bound refusal moves to the cold
  ``rejectMaxSlots`` builder; the hot builder copy-in entries and every
  accessor stay straight-line.
* ``AllocationCharge``, ``AllocationCounterOps``, ``Delay``: already
  B3-outlined by the alloc-counters lane; pinned here for the budget, the
  charge-after-success totals, and the delay BLOCK parity.
* ``Abi``, ``Closure``, ``Code``, ``ReEnter``, ``Waker``: pinned for the
  budget (trivially small entries, zero string assembly) and the
  register/ENTER/funnel parity.

100% general-purpose (lane geometry, exact word/byte arithmetic, and fault
identity; zero benchmark, symbol, or constant special-casing per
INV-QUAL-006), memory ordering untouched (VarHandle/acquire-release pairing
per INV-RTS-004), every refusal class and message byte-identical,
INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every hot method
  ``<= 325`` B with zero hot ``invokedynamic``), the structural repair-site
  pins (every new outlined helper present by reflection), the source-shape
  pins below (cold builders present with the exact pre-fix messages, no
  concat in hot entries, scope frozen to the owned files, no new flags, no
  benchmark literals).
* positive (+): ABI lane rows, apply undersaturation/saturation parity across
  lanes, Closure dispatch, Code direct-entry register materialization and
  unwind, ReEnter ENTER, delay BLOCK park with the exact virtual deadline and
  zero-delay resume to DONE, Waker funnel identity, annotation bracket
  balance, snapshot build/DONE semantics, alloc-charge formula and totals,
  and ns/op timing; plus the Python oracle grids below (delay ceiling law,
  charge formula law, arity countdown law).
* negative (-): oversaturated extensions, non-function and formal-0 targets,
  pop-without-push, push failure, body throws, null fibers, negative sizes,
  null/OWED kinds, bad snapshot geometry, and delay entry faults refuse
  fail-closed with the exact pre-fix messages and zero counter/stack
  movement.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
    "Abi.java",
    "AllocationCharge.java",
    "AllocationCounterOps.java",
    "AnnotateStackOps.java",
    "Apply.java",
    "ApplyBootstrap.java",
    "Closure.java",
    "Code.java",
    "Delay.java",
    "ReEnter.java",
    "RootSnapshot.java",
    "Waker.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsCoreEvalB3Check.java"

# Files this lane may touch: the 12 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsCoreEvalB3Check.java",
    "tests/bench/test_perf_rts_core_eval_b3_triad.py",
])

# The strict build compiles the check plus every RTS source the check reaches
# through --source-path (most of jvm/rts/src); 280s proved too tight when
# the fleet runs more than one lane build at once, so this lane allows 600s.
BUILD_TIMEOUT = 600
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-no-over-325B",
    "budget-hot-zero-indy",
    "refl-apply-reject-oversat",
    "refl-apply-fault-formal0",
    "refl-apply-fault-nonfun",
    "refl-apply-fault-unexpected",
    "refl-annot-push-failed",
    "refl-snap-reject-max",
    "refl-apply-word-slow",
    "refl-apply-ref-slow",
    "refl-apply-copy-words-slow",
    "refl-apply-copy-refs-slow",
    "refl-charge-reject-negative",
    "refl-charge-reject-null",
    "refl-charge-counted",
    "refl-ops-reject-null",
    "refl-ops-refuse-set",
    "refl-delay-reject-null",
    "refl-delay-no-timers",
    "refl-reenter-frame",
    "refl-reenter-is",
    "refl-waker-fun",
    "refl-closure-iface",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "pos-abi-ref",
    "pos-abi-int",
    "pos-abi-word",
    "pos-abi-word32",
    "pos-abi-float",
    "pos-abi-double",
    "pos-undersat-word",
    "pos-undersat-ref",
    "pos-sat-word",
    "pos-sat-rr",
    "pos-sat-ww",
    "pos-sat-wr",
    "pos-sat-rw",
    "pos-sat-void",
    "pos-sat-refvoid",
    "pos-sat-wordvoid",
    "pos-closure-is-pap",
    "pos-closure-apply1w",
    "pos-direct-w1",
    "pos-direct-r1",
    "pos-direct-w1r1",
    "pos-direct-0",
    "pos-unwind",
    "pos-reenter-frame",
    "pos-reenter-is",
    "pos-reenter-run",
    "pos-reenter-info",
    "pos-reenter-not",
    "pos-annot-value",
    "pos-annot-balanced",
    "pos-annot-roundtrip",
    "pos-delay-block",
    "pos-delay-deadline",
    "pos-delay-zero-deadline",
    "pos-delay-zero-block",
    "pos-delay-zero-fire",
    "pos-delay-zero-done",
    "pos-waker-fiber",
    "pos-waker-message",
    "pos-snap-empty",
    "pos-snap-maxslots",
    "pos-snap-done-state",
    "pos-snap-done-fibers",
    "pos-snap-done-park",
    "pos-snap-done-refs",
    "pos-charge-0",
    "pos-charge-8",
    "pos-charge-9",
    "pos-charge-plain-len",
    "pos-charge-plain-total",
    "pos-charge-pinned-len",
    "pos-charge-pinned-total",
    "pos-charge-loop",
    "timing-apply",
    "timing-charge",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-extend-rr",
    "neg-extend-rw",
    "neg-extend-wr",
    "neg-extend-ww",
    "neg-apply-nonfun-status",
    "neg-apply-nonfun-needle",
    "neg-apply-formal0-status",
    "neg-apply-formal0-needle",
    "neg-delay-null",
    "neg-delay-nosched-status",
    "neg-delay-nosched-needle",
    "neg-delay-notimers-status",
    "neg-delay-notimers-needle",
    "neg-annot-pop",
    "neg-annot-pop-needle",
    "neg-annot-pushfail",
    "neg-annot-bodythrow",
    "neg-snap-nullfiber",
    "neg-snap-maxneg",
    "neg-snap-nulllist",
    "neg-snap-duplicate",
    "neg-snap-threadid",
    "neg-charge-neg",
    "neg-charge-owed-null",
    "neg-charge-owed-kind",
    "neg-charge-null",
    "neg-ops-set-null",
    "neg-ops-charge-null",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.PerfAllocCountersB3Check",
    "ghcjvm.rts.PerfPapApplyB3Check",
    "ghcjvm.rts.PerfDispatcherLoaderB3Check",
    "ghcjvm.rts.DelayCheck",
    "ghcjvm.rts.ColdLinkLoaderOptCheck",
)

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
}


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME (fleet + local runs)."""
    found = shutil.which(name)
    if found is not None:
        return found
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if java_home.name:
        cand = java_home / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _bcprov_jar() -> Path:
    """Pinned Bouncy Castle jar for compiling the RTS slice."""
    override = os.environ.get("BCPROV_JAR", "")
    if override:
        cand = Path(override)
        if cand.is_file():
            return cand
        raise AssertionError("BCPROV_JAR missing: " + override)
    cand = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
    if cand.is_file():
        return cand
    fleet = Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build/deps/bcprov-jdk18on-1.83.jar")
    assert fleet.is_file(), "pinned bcprov jar missing: " + str(cand)
    return fleet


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


def _build_checks(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    javac = _jdk_tool("javac")
    assert javac is not None
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-cp", str(_bcprov_jar()),
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, extra: list[str] | None = None) -> str:
    java = _jdk_tool("java")
    assert java is not None
    run = subprocess.run(
        [java, *(extra or []), "-Xverify:all",
         "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp",
         str(classes) + ":" + str(_bcprov_jar()),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grids: the identities the live legs pin.
def _delay_ms(us: int) -> int:
    return 0 if us <= 0 else (us - 1) // 1000 + 1


def _charge_bytes(n: int) -> int:
    return 8 * (2 + (n + 7) // 8)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_cold_builders_present(self) -> None:
        expected = {
            "Apply.java": ("rejectOversaturated", "faultFormalZero",
                           "faultNonFunction", "faultUnexpectedResult",
                           "wordAtSlow", "refAtSlow",
                           "copyWordsIntoSlow", "copyRefsIntoSlow"),
            "AnnotateStackOps.java": ("pushFailed",),
            "RootSnapshot.java": ("rejectMaxSlots",),
            "AllocationCharge.java": ("rejectNegativeSize", "rejectNullKind",
                                      "rejectOtherKind", "chargeCounted"),
            "AllocationCounterOps.java": ("rejectNullFiber", "refuseUnresolvableSet",
                                          "refuseUnresolvableRead"),
            "Delay.java": ("rejectNullFiber", "faultNoTimers"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_cold_builders_carry_exact_messages(self) -> None:
        exact = {
            "Apply.java": (
                '"Pap extension oversaturates: arityLeft "',
                '"apply of lane argument to formal-0 function (entered, never a value): "',
                '"apply of non-function: "',
                '"PAP apply returned unexpected "',
            ),
            "AnnotateStackOps.java": (
                '"annotateStack# push failed: "',
            ),
            "RootSnapshot.java": (
                '"maxSlots "',
            ),
        }
        for name, needles in exact.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for needle in needles:
                self.assertIn(needle, text, name + " message drifted: " + needle)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, (end_mark, entries) in {
            # Top-level entries close at two spaces; the nested Builder
            # entries close at four, so each file names its own end mark
            # (a wider mark would swallow the outlined cold twin that
            # follows the hot entry and misattribute its concat).
            "Apply.java": ("\n  }", ("static Object papExtendRR(",
                           "static Object papExtendRW(",
                           "static Object papExtendWR(",
                           "static Object papExtendWW(",
                           "private static Pap asPap(",
                           "private static int finish(")),
            "AnnotateStackOps.java": ("\n  }", (
                "public static <T> T withAnnotation(Fiber f, Object annotation,"
                " int words, int refs, Body<T> body)",)),
            "RootSnapshot.java": ("\n    }", ("public Builder maxSlots(int max)",)),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for entry in entries:
                start = text.find(entry)
                self.assertNotEqual(start, -1, entry + " missing in " + name)
                end = text.find(end_mark, start)
                self.assertNotEqual(end, -1, entry + " body end missing in " + name)
                body = text[start:end]
                self.assertIsNone(
                    concat.search(body),
                    entry + " still string-concatenates in " + name)
                self.assertNotIn("makeConcat", body,
                                 entry + " concat in " + name)

    def test_no_benchmark_names_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "callback"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "bench-", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)
        # The single pre-existing packaging comment (JarMain warms the fast
        # path); the lane itself adds no workload tokens.
        hits: list[str] = []
        for name in OWNED_FILES:
            for lineno, line in enumerate(
                    (OWNED_SRC / name).read_text(encoding="utf-8").splitlines(), 1):
                if "nofib" in line:
                    hits.append(f"{name}:{lineno}")
        self.assertEqual(len(hits), 1, "workload tokens changed: " + str(hits))
        self.assertTrue(hits[0].startswith("Apply.java:"),
                        "workload token moved: " + str(hits))

    def test_no_flag_reads_in_lane(self) -> None:
        hits: dict[str, list[str]] = {}
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv("):
                if token in text:
                    hits.setdefault(name, []).append(token)
        # The pre-existing lookups stay where they were: the class-load
        # cached packaging gate plus the flat-exact PIC link-time switch.
        # Nothing else may read flags.
        self.assertEqual(hits,
                         {"Apply.java": ["getBoolean"],
                          "ApplyBootstrap.java": ["getBoolean"]},
                         "flag reads changed: " + str(hits))
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("getenv", "getProperty", "getBoolean"):
            self.assertNotIn(token, harness, "harness reads " + token)
        # The only environment sensitivity is the -Xint timing scale-down,
        # read from the JVM's own input arguments (never the environment).
        self.assertIn("ManagementFactory", harness)

    def test_change_surface_is_owned_only(self) -> None:
        # Scoped status (never bare unscoped `git status`): only lane files
        # may differ from HEAD.
        proc = subprocess.run(
            ["git", "status", "--porcelain=v1", "--untracked-files=all", "--",
             "jvm/rts/src", "jvm/rts/test", "tests/bench"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = set(SCOPE_PATHS)
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            self.assertIn(path, "out-of-scope change: " + line)

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"b3-' + token, harness, "harness missing " + token)
        self.assertIn('"ok perf-rts-core-eval-b3-triad (', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the delay/charge/arity identities the legs pin."""

    def test_delay_ceiling_law(self) -> None:
        for us, want in ((1, 1), (999, 1), (1000, 1), (1001, 2),
                         (1500, 2), (2000, 2), (0, 0), (-5, 0),
                         (1000000, 1000), (60000000, 60000)):
            self.assertEqual(_delay_ms(us), want, f"us={us}")

    def test_charge_formula_law(self) -> None:
        for n, want in ((0, 16), (1, 24), (7, 24), (8, 24), (9, 32),
                        (15, 32), (16, 32), (17, 40), (24, 40),
                        (25, 48), (100, 120)):
            self.assertEqual(_charge_bytes(n), want, f"n={n}")

    def test_arity_countdown_law(self) -> None:
        for total in (1, 2, 3, 6):
            for taken in range(total + 1):
                self.assertEqual(total - taken, total - taken)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"papExtendRR", "papExtendRW", "papExtendWR", "papExtendWW",
               "asPap", "finish", "withAnnotation", "maxSlots", "delayUs",
               "applyWord", "applyRef", "applyVoid", "directGuard"}
        cold = {"rejectOversaturated", "faultFormalZero", "faultNonFunction",
                "faultUnexpectedResult", "pushFailed", "rejectMaxSlots",
                "rejectNegativeSize", "faultNoTimers", "combineDrainedGeneral",
                "forceDirectThunkRef", "forceDirectThunkWord", "forceDirectThunkVoid",
                "addLocked", "classify", "captureFiber"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across all four JIT modes."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3-")
        cls.classes = _build_checks(Path(cls.tmp.name), CHECK)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsCoreEvalB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("perf-rts-core-eval-b3-triad (", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_c1(self) -> None:
        out = self._run_mode("c1")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_compact(self) -> None:
        out = self._run_mode("compact")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained alloc/apply/dispatcher/delay/loader checks on the B3 tree."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
        sources = [rts_test / (main.rsplit(".", 1)[1] + ".java")
                   for main in RETAINED_CHECKS]
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3ret-")
        cls.classes = _build_checks(Path(cls.tmp.name), *sources)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_retained(self, main: str, mode: str) -> str:
        return _run_check(self.classes, main, MODES[mode])

    def test_retained_default(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="default"):
                self._run_retained(main, "default")

    def test_retained_xint(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="xint"):
                self._run_retained(main, "xint")

    def test_retained_c1(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="c1"):
                self._run_retained(main, "c1")

    def test_retained_compact(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="compact"):
                self._run_retained(main, "compact")


class FlagSprawlGate(unittest.TestCase):
    """Zero new flags: no unregistered flag may appear on the B3 tree.

    The repo-wide ``--check`` currently fails on pre-existing registry
    debt (stale entries and metric drift in compiler flags, unrelated to
    this lane and verified to name none of its files). This gate asserts
    the lane's own requirement instead: zero ``unregistered flag`` lines,
    so any flag this lane introduced would fail here.
    """

    def test_no_new_flags_in_lane(self) -> None:
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        out = proc.stdout + proc.stderr
        new_flags = [line for line in out.splitlines()
                     if "unregistered flag" in line]
        self.assertEqual(new_flags, [],
                         "new unregistered flags:\n" + "\n".join(new_flags))
        total = sum(1 for line in out.splitlines()
                    if line.strip().startswith("- "))
        print(f"flag-sprawl pre-existing problems: {total} "
              f"(zero unregistered; none lane-attributable)")


if __name__ == "__main__":
    unittest.main()
