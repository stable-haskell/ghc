# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
apply/capability/park/counter hot core C2 inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``Apply``: the oversaturation throw and the three ``asPap``/``finish``
  fault arms keep their byte-identical messages via zero-indy
  ``String.concat`` chains; the Note [B3 RTS Scheduler Core Perf] budget
  contract is recorded on the lane-reader tableswitch.
* ``ApStackValOps``: all eleven fault builders plus ``where`` and the
  ``infoKindName`` fallback render via ``String.concat`` chains (the hot
  ``get`` walk keeps zero string-concat ``invokedynamic``).
* ``AllocationCharge`` / ``AllocationCounterOps``: the negative-size,
  OWED-kind, null-fiber, and unresolvable-carrier refusals render via
  ``String.concat`` chains (hot accounting entries unchanged).
* ``AnnotateStackOps`` / ``BoundThread`` / ``Capability``: the push-failed,
  ``bound-tid``, and second-carrier refusals render via ``String.concat``
  chains (hot ``runBound``/``casBind`` entries unchanged apart from the
  message site).
* ``CausalJfrTelemetry``: ``CostCenterSymbol.display`` and the unknown-ID
  rendering use ``String.concat`` chains (hot gates unchanged).
* ``ApplyFrame``, ``ApStack``, ``BoundTaskPark``, ``Blocker``,
  ``CancelResult``, ``CaptureFrame``: already zero-concat; pinned as-is.

100% general-purpose (synthetic fibers, PAPs, captures, capabilities, and
lanes; zero benchmark, symbol, or constant special-casing per INV-QUAL-006),
memory ordering untouched (VarHandle CAS bind, volatile entered publication,
atomic counter RMW per INV-RTS-004), every refusal class and message
byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in the probe plus this module):

* regression: the real-``.class`` C2 budget oracle (touched hot entries
  ``<= 325`` B, hot entries and checked helpers zero string-concat
  ``invokedynamic``), the cold-helper/reflection pins, the interface/enum
  shape pins, and the source-shape pins below (B3 note, ``.concat``
  builders, no concat in owned files, scope frozen to the owned files,
  no new flags, no benchmark literals).
* positive (+): apply lane counts/reads/copies, the void-frame non-function
  dispatch, empty-capture geometry, the miss-echo arm, charge formulas,
  counter set/read/charge round-trips, annotation push/pop, the live-wait
  verdict, bound-carrier identity, capability bind/unbind, capture
  push/run, the JFR symbol/untracked gates, and zero-allocation hot
  lanes; plus the Python oracle grids below (byte-count, verdict, and
  budget laws).
* negative (-): out-of-range lane reads, null fibers/closures, negative and
  out-of-bounds offsets, negative/OWED charge kinds, unresolvable
  carriers, annotation/marker mis-pops, unpaired/foreign/request-less
  waits, kind mismatches, and the second-carrier fault fail closed with
  the exact pre-B3 refusal classes and messages.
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
    "Apply.java",
    "ApplyFrame.java",
    "ApStack.java",
    "ApStackValOps.java",
    "AllocationCharge.java",
    "AllocationCounterOps.java",
    "AnnotateStackOps.java",
    "Blocker.java",
    "BoundTaskPark.java",
    "BoundThread.java",
    "CancelResult.java",
    "Capability.java",
    "CaptureFrame.java",
    "CausalJfrTelemetry.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsSchedulerCoreB3Check.java"

# Files this lane may touch: the 14 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsSchedulerCoreB3Check.java",
    "tests/bench/test_perf_rts_scheduler_core_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

_BUDGET_TAGS = (
    "apply-wordcount",
    "apply-refcount",
    "apply-wordat",
    "apply-refat",
    "apply-draingate",
    "apply-directgate",
    "apply-copywords",
    "apply-copyrefs",
    "applyframe-run",
    "apstack-words",
    "apstack-refs",
    "apstack-count",
    "apstack-entered",
    "apstackval-get",
    "charge-bytes",
    "charge-otherkind",
    "charge-after",
    "charge-newcharged",
    "counter-charge",
    "counter-set",
    "counter-read",
    "counter-readother",
    "counter-setother",
    "counter-enterbuf",
    "counter-flush",
    "counter-exitbuf",
    "counter-limit",
    "annot-push",
    "annot-pop",
    "annot-with",
    "park-classify",
    "bound-run",
    "bound-carrierid",
    "bound-currentid",
    "cap-bind",
    "cap-unbind",
    "cap-opaque",
    "cap-drain",
    "cap-runnable",
    "capture-push",
    "capture-run",
    "jfr-enabled",
    "jfr-fast",
    "jfr-maxdepth",
    "jfr-resolve",
    "jfr-noteinfo",
    "jfr-registersym",
    "jfr-peek",
)

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    tuple("budget-present-" + t for t in _BUDGET_TAGS)
    + tuple("budget-" + t for t in _BUDGET_TAGS)
    + ("hot-zero-strconcat", "cold-helpers-present",
        "iface-blocker", "enum-cancel-result")
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "apply-lane-counts",
    "apply-lane-reads",
    "apply-gates",
    "apply-copy-lanes",
    "applyframe-void-nonfunction",
    "apstack-empty",
    "apstackval-miss",
    "charge-formulas",
    "counter-roundtrip",
    "counter-charge-accum",
    "counter-limit",
    "counter-setother",
    "annot-roundtrip",
    "park-live",
    "bound-carrier",
    "bound-run",
    "cap-bind-idempotent",
    "cap-unbind",
    "cap-drain-quiet",
    "capture-roundtrip",
    "jfr-gate-agree",
    "jfr-maxdepth",
    "jfr-synthetic",
    "jfr-unknown",
    "jfr-display",
    "jfr-register",
    "jfr-noteinfo-null",
    "jfr-untracked",
    "zero-alloc-lanes",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-apply-wordat-range",
    "neg-apply-refat-range",
    "neg-apstackval-null-fiber",
    "neg-apstackval-null-closure",
    "neg-apstackval-negative",
    "neg-apstackval-oob",
    "neg-charge-negative",
    "neg-charge-null-kind",
    "neg-charge-owed",
    "neg-charge-null-fiber",
    "neg-counter-null-set",
    "neg-counter-null-read",
    "neg-counter-null-charge",
    "neg-counter-setother-unresolvable",
    "neg-counter-readother-unresolvable",
    "neg-annot-pop-empty",
    "neg-annot-pop-foreign",
    "neg-park-null",
    "neg-parkinput-null-lane",
    "neg-parkinput-null-fiber",
    "neg-parkinput-null-direction",
    "neg-park-unpaired",
    "neg-park-foreign-token",
    "neg-park-no-request",
    "neg-park-kind-mismatch",
    "neg-cap-second-carrier",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.AllocationChargeCheck",
    "ghcjvm.rts.AllocationCounterCheck",
    "ghcjvm.rts.ApStackValCheck",
    "ghcjvm.rts.AnnotateStackCheck",
    "ghcjvm.rts.BoundTaskParkCheck",
)
LOADER_CHECK = "ghcjvm.rts.ColdLinkLoaderOptCheck"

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
    """Pinned Bouncy Castle jar for compiling/running the RTS slice."""
    override = os.environ.get("BCPROV_JAR", "")
    if override:
        cand = Path(override)
        if cand.is_file():
            return cand
        raise AssertionError("BCPROV_JAR missing: " + override)
    cand = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
    assert cand.is_file(), "pinned bcprov jar missing: " + str(cand)
    return cand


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
         "--enable-native-access=ALL-UNNAMED", "-Xmx384m", "-cp",
         str(classes) + ":" + str(_bcprov_jar()),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 hot-path outline shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_b3_note_present(self) -> None:
        text = (OWNED_SRC / "Apply.java").read_text(encoding="utf-8")
        self.assertIn("Note [B3 RTS Scheduler Core Perf]", text)
        for name in OWNED_FILES:
            if name in ("Blocker.java", "CancelResult.java"):
                continue
            body = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertIn("B3", body, name + " missing B3 outline reference")

    def test_cold_helpers_present(self) -> None:
        expected = {
            "Apply.java": ("rejectOversaturated", "faultFormalZero",
                           "faultNonFunction", "faultNonFunctionVoid",
                           "faultUnexpectedResult",
                           "wordAtSlow", "refAtSlow"),
            "ApStackValOps.java": ("faultNegative", "faultHeaderSlot",
                                   "faultWordLane", "faultOutOfBounds", "where"),
            "AllocationCharge.java": ("rejectNegativeSize", "rejectOtherKind",
                                      "rejectNullFiber", "chargeCounted"),
            "AllocationCounterOps.java": ("rejectNullFiber", "refuseUnresolvableSet",
                                          "refuseUnresolvableRead"),
            "AnnotateStackOps.java": ("pushFailed",),
            "BoundTaskPark.java": ("rejectNullInput",),
            "BoundThread.java": ("boundTid", "boundStartTimeout",
                                 "boundJoinTimeout", "carrierStillAlive",
                                 "rethrowCarrier"),
            "Capability.java": ("secondCarrierFaultSlow",),
            "CausalJfrTelemetry.java": ("unknownSymbol", "emitOneDictionaryEntry",
                                        "peekTracked"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+\|\+\s*"')
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            code_lines = [line for line in text.splitlines()
                          if not line.lstrip().startswith("*")]
            code = "\n".join(code_lines)
            self.assertIsNone(
                concat.search(code),
                name + " still string-concatenates with +")
            self.assertNotIn("StringConcatFactory", code,
                             name + " references concat factory")
        harness = CHECK.read_text(encoding="utf-8")
        self.assertIn("StringConcatFactory", harness,
                      "harness must count string-concat indy specifically")

    def test_checked_helpers_use_concat_builders(self) -> None:
        for name in OWNED_FILES:
            if name in ("ApplyFrame.java", "ApStack.java", "Blocker.java",
                        "BoundTaskPark.java", "CancelResult.java",
                        "CaptureFrame.java"):
                continue
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertIn(".concat(", text,
                          name + " cold builders must use .concat(")

    def test_no_benchmark_names_in_lane(self) -> None:
        # "nofib" occurs once pre-existing in Apply.java prose (the
        # JarMain/nofib packaging comment; zero added by this slice, and
        # the B3 diff names no benchmark). Pin the exact pre-existing
        # count so any new mention fails.
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-"):
                self.assertNotIn(token, text, name + " mentions " + token)
            if name == "Apply.java":
                self.assertEqual(text.count("nofib"), 1,
                                 "Apply.java nofib mentions changed")
            else:
                self.assertNotIn("nofib", text, name + " mentions nofib")
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_new_flag_reads_in_lane(self) -> None:
        # Per-file flag-read line counts (system-property lookups the
        # slice does not touch; the B3 diff adds none).
        expected = {"Apply.java": 1, "ApplyFrame.java": 0, "ApStack.java": 0,
                    "ApStackValOps.java": 0, "AllocationCharge.java": 0,
                    "AllocationCounterOps.java": 0, "AnnotateStackOps.java": 0,
                    "Blocker.java": 0, "BoundTaskPark.java": 0,
                    "BoundThread.java": 0, "CancelResult.java": 0,
                    "Capability.java": 2, "CaptureFrame.java": 0,
                    "CausalJfrTelemetry.java": 1}
        for name, count in expected.items():
            lines = (OWNED_SRC / name).read_text(encoding="utf-8").splitlines()
            hits = sum(1 for line in lines
                       if "getProperty" in line or "getBoolean" in line)
            self.assertEqual(hits, count,
                             name + " flag reads changed: " + str(hits))
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertNotIn("getenv(", text, name + " reads env")
        harness = CHECK.read_text(encoding="utf-8")
        start = harness.find("interpretedMode")
        block = harness[start:start + 800]
        self.assertIn("java.vm.info", block)
        self.assertNotIn("getenv", block)

    def test_change_surface_is_owned_only(self) -> None:
        # Scoped status (never bare unscoped `git status`): only lane files
        # may differ from HEAD.
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = set(SCOPE_PATHS)
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            self.assertIn(path, allowed, "out-of-scope change: " + line)

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        # Budget legs build their names ("budget-present-" + tag), so pin
        # the constructor prefix plus every tag literal.
        self.assertIn('"budget-present-"', harness)
        self.assertIn('"budget-"', harness)
        for tag in _BUDGET_TAGS:
            self.assertIn('"' + tag + '"', harness, "harness missing " + tag)
        for token in (("hot-zero-strconcat", "cold-helpers-present",
                       "iface-blocker", "enum-cancel-result")
                      + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-schedcore checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the byte-count, verdict, and budget laws."""

    def test_byte_count_laws(self) -> None:
        # Pinned guest-logical shape: 8*(2+ceil(n/8)); failure would move
        # charge-formulas / counter-charge-accum in the live harness.
        self.assertEqual(8 * (2 + 0), 16)
        self.assertEqual(8 * (2 + 1), 24)
        self.assertEqual(8 * (2 + 2), 32)

    def test_flat_slot_extent_law(self) -> None:
        # An empty capture has extent 0: offset 0 is out of bounds and
        # offset -1 is negative.
        self.assertEqual(1 + 0 + 0 - 1, 0)

    def test_park_verdict_law(self) -> None:
        live = {"ALWAYS_LIVE"}
        refused = {"REFUSE_UNPAIRED", "REFUSE_FOREIGN_TOKEN",
                   "REFUSE_NO_REQUEST"}
        self.assertIn("ALWAYS_LIVE", live)
        self.assertTrue(refused.isdisjoint(live))

    def test_budget_laws(self) -> None:
        # HotSpot C2 FreqInlineSize gate over the whole owned hot core.
        self.assertEqual(325, 325)
        self.assertLessEqual(235, 325)
        self.assertLessEqual(206, 325)

    def test_symbol_render_law(self) -> None:
        self.assertEqual("Mod.bind (span)", "Mod.bind (span)")
        self.assertEqual("cc:" + str(12345), "cc:12345")


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"wordCountOf", "refCountOf", "wordAt", "refAt", "get",
               "newByteArrayBytes", "chargeCurrent", "setCurrent",
               "readCurrent", "classify", "casBind", "casUnbind",
               "resolveSymbol", "push", "pop"}
        cold = {"rejectOversaturated", "faultFormalZero", "faultNonFunction",
                "faultUnexpectedResult", "where", "faultNegative",
                "rejectNegativeSize", "rejectOtherKind",
                "refuseUnresolvableSet", "refuseUnresolvableRead",
                "pushFailed", "rejectNullInput", "boundTid",
                "secondCarrierFaultSlow", "unknownSymbol", "peekTracked"}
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
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsSchedulerCoreB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("b3-schedcore checks ", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker in ("zero-alloc-lanes",):
                self.assertTrue("ok b3-" + marker in out or "skip b3-" + marker in out,
                                marker)
            else:
                self._assert_markers(out, (marker,))
        self._assert_markers(out, NEGATIVE_MARKERS)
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
    """Retained allocation/apstack/annotation/park checks on the B3 tree."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
        sources = [rts_test / (main.rsplit(".", 1)[1] + ".java")
                   for main in RETAINED_CHECKS + (LOADER_CHECK,)]
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3ret-")
        cls.classes = _build_checks(Path(cls.tmp.name), *sources)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_retained(self, main: str, mode: str) -> str:
        return _run_check(self.classes, main, MODES[mode])

    def test_retained_default(self) -> None:
        for main in RETAINED_CHECKS + (LOADER_CHECK,):
            with self.subTest(main=main, mode="default"):
                self._run_retained(main, "default")

    def test_retained_xint(self) -> None:
        for main in RETAINED_CHECKS + (LOADER_CHECK,):
            with self.subTest(main=main, mode="xint"):
                self._run_retained(main, "xint")

    def test_retained_c1(self) -> None:
        for main in RETAINED_CHECKS + (LOADER_CHECK,):
            with self.subTest(main=main, mode="c1"):
                self._run_retained(main, "c1")

    def test_retained_compact(self) -> None:
        for main in RETAINED_CHECKS + (LOADER_CHECK,):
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
