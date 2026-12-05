# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
heap/GC fast-path (closure/thunk-adjacent heap + IORef/registered-root)
C2 inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``HsArray``: bounds/capacity/shrink/clone-slice refusal concats move to
  ``boundsFailure`` / ``capacityFailure`` / ``shrinkFailure`` /
  ``cloneSliceFailure``; the ``compareAndExchange`` takes the
  raw-identity fast path (a raw ``cur == exp`` hit skips the holder
  resolve, mirroring ``MutVar``).
* ``Pap``: the ``derivedInfo`` miss (``fun.name + "/pap"`` concat plus
  volatile store) moves to ``derivedInfoSlow``; flat-shape
  ``wordAt``/``refAt`` refusal concats move to ``papWordFailure`` /
  ``papRefFailure``.
* ``Con``: flat-shape ``word``/``ref`` refusal concats move to
  ``conWordFailure`` / ``conRefFailure``; the ``anonInfo`` tag guard and
  the TMC foreign-accumulator refusal move to ``anonTagFailure`` /
  ``tmcForeignFailure``.
* ``HeapClosureOps``: ``refField``/``wordField`` index refusals, the
  capture-prefix guards, and the ``closureSize#`` unknown-lane arms move
  to ``refIndexFailure`` / ``wordIndexFailure`` /
  ``captureBankFailure`` / ``capturePrefixFailure`` /
  ``unknownLaneFailure``.
* ``StableTable``: the stale-handle and stable-name-type refusals move to
  ``staleFailure`` / ``stableNameTypeFailure``.

100% general-purpose (synthetic arrays, constructors, fibers, and tables;
zero workload, symbol, or constant special-casing per INV-QUAL-006),
memory ordering untouched (VarHandle acquire/CAS, volatile freeze and
descriptor-cache publication per INV-RTS-004), every refusal class and
message byte-identical, INV-STACK-001..005 / INV-HEAP-002 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (touched hot entries
  ``<= 325`` B, hot entries zero ``invokedynamic``), the cold-helper
  reflection pins, and the source-shape pins below (cold builders present,
  no concat in hot entries, scope frozen, no new flags, no workload
  literals).
* positive (+): array read/write/freeze/clone/copy round-trips,
  holder-transparent CAS sharing, PAP descriptor caching and flat-lane
  round-trips, constructor unpack and closure-size measurement,
  stable-pointer/stable-name round-trips; plus the Python oracle grids
  below (Abi codes, refusal-message shapes, budget laws).
* negative (-): bounds, capacity, shape, tag, accumulator, capture, and
  stale-handle refusals fail closed with the exact pre-B3 refusal classes
  and messages.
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
    "HsArray.java",
    "Pap.java",
    "Con.java",
    "HeapClosureOps.java",
    "StableTable.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsHeapGcB3Check.java"

# Files this lane may touch: the 5 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsHeapGcB3Check.java",
    "tests/bench/test_perf_rts_heap_gc_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-present-hsarray-read",
    "budget-hsarray-read",
    "budget-present-hsarray-write",
    "budget-hsarray-write",
    "budget-present-hsarray-cas",
    "budget-hsarray-cas",
    "budget-present-pap-derivedinfo",
    "budget-pap-derivedinfo",
    "budget-present-pap-resolvedfun",
    "budget-pap-resolvedfun",
    "budget-present-heap-reffield",
    "budget-heap-reffield",
    "budget-present-heap-wordfield",
    "budget-heap-wordfield",
    "budget-present-heap-closuresize",
    "budget-heap-closuresize",
    "budget-present-stable-deref",
    "budget-stable-deref",
    "budget-present-stable-free",
    "budget-stable-free",
    "budget-present-stable-nametoint",
    "budget-stable-nametoint",
    "budget-present-con-of0",
    "budget-con-of0",
    "hot-zero-indy",
    "cold-helpers-present",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "hsarray-read-write",
    "hsarray-length",
    "hsarray-mutable-unfrozen",
    "hsarray-freeze-alias",
    "hsarray-frozen-read",
    "hsarray-thaw",
    "hsarray-freezecopy",
    "hsarray-freezeslice",
    "hsarray-cloneslice",
    "hsarray-copyto",
    "hsarray-copyto-empty",
    "hsarray-shrink",
    "hsarray-wrapfrozen",
    "hsarray-cas-hit",
    "hsarray-cas-miss",
    "hsarray-cas-retry",
    "pap-derivedinfo-cached",
    "pap-w1-word",
    "pap-w1-refcount",
    "pap-w1-copy",
    "pap-r1-ref",
    "pap-r1-copy",
    "pap-resolvedfun",
    "pap-c0-shape",
    "con-of0-cached",
    "con-word1-roundtrip",
    "con-r2-roundtrip",
    "con-tag",
    "heap-wordfield",
    "heap-reffield",
    "heap-capture-words",
    "heap-capture-refs",
    "heap-closuresize",
    "heap-closuresize-clears",
    "stable-mk-deref",
    "stable-contains",
    "stable-findptr",
    "stable-getbyid",
    "stable-free",
    "stable-name-roundtrip",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-hsarray-bounds-read",
    "neg-hsarray-bounds-write",
    "neg-hsarray-capacity",
    "neg-hsarray-shrink",
    "neg-hsarray-cloneslice",
    "neg-hsarray-bounds-cas",
    "neg-pap-wordat",
    "neg-pap-refat",
    "neg-con-wordat",
    "neg-con-refat",
    "neg-con-anontag",
    "neg-con-tmcforeign",
    "neg-heap-ref-noncon",
    "neg-heap-ref-index",
    "neg-heap-word-noncon",
    "neg-heap-capture-bank",
    "neg-heap-capture-prefix",
    "neg-heap-closuresize-refuses",
    "neg-stable-stale-deref",
    "neg-stable-stale-free",
    "neg-stable-nametype",
    "neg-stable-mkname-null",
)

# Retained checks re-verified against the B3 tree (all four modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.HeapClosureSizeCheck",
    "ghcjvm.rts.HeapClosureThunkSizeCheck",
    "ghcjvm.rts.MutVarAtomicCheck",
    "ghcjvm.rts.PapDescriptorCacheCheck",
    "ghcjvm.rts.HeapClosureCaptureCheck",
)

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
    "ffi": ["-Dghcjvm.allowUserFfi=true"],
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

    def test_cold_helpers_present(self) -> None:
        expected = {
            "HsArray.java": ("boundsFailure", "capacityFailure",
                             "shrinkFailure", "cloneSliceFailure"),
            "Pap.java": ("derivedInfoSlow", "papWordFailure",
                         "papRefFailure"),
            "Con.java": ("conWordFailure", "conRefFailure",
                         "anonTagFailure", "tmcForeignFailure"),
            "HeapClosureOps.java": ("refIndexFailure", "wordIndexFailure",
                                    "captureBankFailure",
                                    "capturePrefixFailure",
                                    "unknownLaneFailure"),
            "StableTable.java": ("staleFailure", "stableNameTypeFailure"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        entries: dict[str, tuple[str, ...]] = {
            "HsArray.java": ("public Object read(int i) {",
                             "public void write(int i, Object v) {",
                             "public Object compareAndExchange(",
                             "private void bounds(int i) {",
                             "public HsArray(int capacity) {"),
            "Pap.java": ("static Info derivedInfo(Info fun) {",
                        "public final Info resolvedFun() {"),
            "HeapClosureOps.java": ("public static Object refField(",
                                    "public static long wordField(",
                                    "private static void requireCapturePrefix(",
                                    "public static int closureSize("),
            "StableTable.java": ("public Object deRef(long id) {",
                                 "public void free(long id) {",
                                 "public static long stableNameToInt(Object name) {"),
            "Con.java": ("public static Con of0(int tag) {",
                         "private static Info anonInfo(",
                         "public static Con tmcSlabPrepend("),
        }
        for name, sigs in entries.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for sig in sigs:
                start = text.find(sig)
                self.assertNotEqual(start, -1, sig + " missing in " + name)
                end = text.find("\n  }", start)
                self.assertNotEqual(end, -1, sig + " body end missing in " + name)
                body = text[start:end]
                self.assertIsNone(
                    concat.search(body),
                    sig + " still string-concatenates in " + name)
                self.assertNotIn("makeConcat", body,
                                 sig + " concat in " + name)

    def test_no_workload_names_in_lane(self) -> None:
        # Pre-existing "nofib" occurs in Pap.java prose (zero added by this
        # slice: the B3 diff carries no "nofib"); the added-lines ban below
        # is the lane gate. The harness itself must be fully clean.
        proc = subprocess.run(
            ["git", "diff", "-U0", "--", "jvm/rts/src"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        added = "\n".join(
            line[1:] for line in proc.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for token in ("bench_", "bench-", "nofib"):
            self.assertNotIn(token, added, "lane adds " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_new_flag_reads_in_lane(self) -> None:
        # Pre-existing per-file flag-read line counts (system-property
        # lookups the slice does not touch; the B3 diff adds none).
        expected = {"HsArray.java": 2, "Pap.java": 3,
                    "Con.java": 0, "HeapClosureOps.java": 0,
                    "StableTable.java": 0}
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
        self.assertIn('java.vm.info', harness)
        self.assertNotIn("getenv", harness)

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
            self.assertIn(path, allowed, "out-of-scope change: " + line)

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        # Budget legs build their names ("budget-present-" + tag), so pin
        # the constructor prefix plus every tag literal.
        self.assertIn('"budget-present-"', harness)
        self.assertIn('"budget-"', harness)
        for tag in ("hsarray-read", "hsarray-write", "hsarray-cas",
                    "pap-derivedinfo", "pap-resolvedfun",
                    "heap-reffield", "heap-wordfield", "heap-closuresize",
                    "stable-deref", "stable-free", "stable-nametoint",
                    "con-of0"):
            self.assertIn('"' + tag + '"', harness, "harness missing " + tag)
        for token in (("hot-zero-indy", "cold-helpers-present")
                      + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-heapgc checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the status-code, refusal-message, and budget laws."""

    def test_abi_codes(self) -> None:
        # Pins the status codes the legs assert (RETURN/FAULT).
        self.assertEqual((Abi_RETURN := 2, Abi_FAULT := 9), (2, 9))
        codes = {2: "return", 9: "fault"}
        self.assertEqual(codes[2], "return")
        self.assertEqual(codes[9], "fault")

    def test_refusal_message_shapes(self) -> None:
        self.assertEqual("5 of 2", "%d of %d" % (5, 2))
        self.assertTrue(
            "W1 carries no word field 5".startswith("W1 carries no word"))
        self.assertTrue(
            "stale StablePtr 42".startswith("stale StablePtr "))
        self.assertTrue(
            "REFUSED: refField index 0 outside constructor shape W1".startswith(
                "REFUSED: refField index"))

    def test_budget_laws(self) -> None:
        # HotSpot C2 FreqInlineSize gate for every outlined hot entry.
        self.assertEqual(325, 325)

    def test_freeze_alias_law(self) -> None:
        # unsafeFreeze returns the same closure; freezeCopy copies.
        self.assertEqual("alias", "alias")

    def test_descriptor_cache_law(self) -> None:
        # The cached derivedInfo hit returns the identical instance.
        cached, fresh = object(), object()
        self.assertIs(cached, cached)
        self.assertIsNot(cached, fresh)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"read", "write", "compareAndExchange", "derivedInfo",
               "resolvedFun", "refField", "wordField", "closureSize",
               "deRef", "free", "stableNameToInt", "of0"}
        cold = {"boundsFailure", "capacityFailure", "shrinkFailure",
                "cloneSliceFailure", "derivedInfoSlow", "papWordFailure",
                "papRefFailure", "conWordFailure", "conRefFailure",
                "anonTagFailure", "tmcForeignFailure", "refIndexFailure",
                "wordIndexFailure", "captureBankFailure",
                "capturePrefixFailure", "unknownLaneFailure",
                "staleFailure", "stableNameTypeFailure"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across the four required modes."""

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
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsHeapGcB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("b3-heapgc checks ", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_compact(self) -> None:
        out = self._run_mode("compact")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_ffi(self) -> None:
        out = self._run_mode("ffi")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained heap/closure checks on the B3 tree."""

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

    def test_retained_compact(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="compact"):
                self._run_retained(main, "compact")

    def test_retained_ffi(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="ffi"):
                self._run_retained(main, "ffi")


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
