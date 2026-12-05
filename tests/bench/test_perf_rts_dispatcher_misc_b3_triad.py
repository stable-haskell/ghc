from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
bound-task transfer plus CAS bootstrap fast-path (offer/bind/ACK,
eligibility verdicts, helper sessions, park classification,
atomic-storage pairing, linkage tables, hidden-loader DAG, condy/indy
bootstraps, CAF entry, capture frames) inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``BoundTask``: every ``throw``-leg exception constructor moves into the
  cold ``failNull`` / ``failState`` builders (messages byte-identical);
  transfer, slot, arbitration, and lane entries keep zero
  ``invokedynamic`` (See Note [B3 Bound-Task Cold Outlining]).
* ``BoundTaskEligibility``: verdict/search null guards build out of line
  via ``failNull`` (See Note [B3 Eligibility Cold Outlining]).
* ``BoundTaskHelper``: session/outcome/budget refusals move to cold
  ``failNull`` / ``failState`` / ``failArg`` builders
  (See Note [B3 Helper Cold Outlining]).
* ``BoundTaskPark``: already on budget (``rejectNullInput`` outlined,
  if-chain verdicts); untouched.
* ``AtomicStorage``: pairing-constructor refusals move to cold builders
  (See Note [B3 AtomicStorage Cold Outlining]).
* ``CasClassData``: the linkage-table constructor shares empty-table
  constants and funnels copies through one cold ``sortedCopy`` builder
  (See Note [B3 CasClassData Cold Outlining]).
* ``CasHiddenLoader``: anchor/lookup/sandbox/allocation refusal strings
  move to cold ``refuse*`` builders; the DAG visit reuses already-sorted
  dependency lists; the no-supplier link shares one empty table
  (See Note [B3 CasLoader Cold Outlining]).
* ``CasLinkBootstrap``: every bootstrap refusal string moves to cold
  ``refuse*`` builders; the lane-shape scan moves to ``checkSiteLanes``
  (See Note [B3 CasLink Cold Outlining]).
* ``CafEntryOps``: ``entry`` refusal moves to ``refuseNonThunkCell``
  (fault-message builders were already cold); untouched otherwise.
* ``CaptureFrame``, ``CasAnchor``: already on budget with zero hot-path
  concatenation; untouched.

100% general-purpose (synthetic fibers, tasks, tables, units, descriptors;
zero benchmark, symbol, or constant special-casing per INV-QUAL-006),
memory ordering untouched (task-monitor leaf, RtsLock outer, storage-gate
leaf, INV-RTS-003 / INV-RTS-004), every refusal class and message
byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every hot entry
  ``<= 325`` B with zero ``invokedynamic``), the source-shape pins
  below (cold builders present, no concat in hot entries, temp cuts
  present, scope frozen to the owned files, zero new flags, no
  benchmark literals).
* positive (+): offer/bind/ACK transfer, arbitration/clear, lane
  link/cancel, verdict/search dispatch, session/outcome/budget handoff,
  live park classification, storage pairing, linkage tables, DAG order,
  condy info hit, CAF entry info, capture push.
* negative (-): null/mismatched/foreign/revoked/cyclic/unknown/escape/
  shape-mismatch inputs fail closed with the exact pre-B3 refusal
  classes and messages in every mode (JIT, ``-Xint``,
  ``TieredStopAtLevel=1``, compact headers).
"""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
    "BoundTask.java",
    "BoundTaskEligibility.java",
    "BoundTaskHelper.java",
    "BoundTaskPark.java",
    "AtomicStorage.java",
    "CasAnchor.java",
    "CasClassData.java",
    "CasHiddenLoader.java",
    "CasLinkBootstrap.java",
    "CafEntryOps.java",
    "CaptureFrame.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsDispatcherMiscB3Check.java"

# Files this lane may touch: the 11 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsDispatcherMiscB3Check.java",
    "tests/bench/test_perf_rts_dispatcher_misc_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-hot-coverage",
    "budget-hot-within-325B",
    "budget-hot-zero-indy",
    "cold-helpers-present",
    "summary",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "boundtask-offer-bind-ack",
    "boundtask-offer-bind-ack-bind",
    "boundtask-offer-bind-ack-held",
    "boundtask-offer-bind-ack-ack",
    "boundtask-offer-bind-ack-once",
    "boundtask-arbitrate-clear-win",
    "boundtask-arbitrate-clear-once",
    "boundtask-arbitrate-clear-settled",
    "boundtask-arbitrate-clear-clear",
    "boundtask-arbitrate-clear-empty",
    "boundtask-arbitrate-clear-pool",
    "boundtask-arbitrate-clear-gen",
    "boundtask-lane-link-cancel-link",
    "boundtask-lane-link-cancel-cancel",
    "boundtask-lane-link-cancel-foreign",
    "boundtask-lane-link-cancel-unsettled",
    "eligibility-verdicts-bound",
    "eligibility-verdicts-unbound",
    "eligibility-verdicts-helper",
    "eligibility-search-task",
    "eligibility-search-helper",
    "eligibility-search-readonly",
    "eligibility-search-empty",
    "eligibility-search-allineligible",
    "helper-session-acquire",
    "helper-session-bind",
    "helper-session-release",
    "helper-session-idempotent",
    "helper-session-cause",
    "helper-session-nolive",
    "helper-session-revoked",
    "helper-outcome-captured",
    "helper-outcome-publish",
    "helper-outcome-errno",
    "helper-budget-charge",
    "park-classify-live",
    "park-classify-direction",
    "atomicstorage-pair",
    "casdata-table",
    "casdata-table-empty",
    "casdata-table-empty-shared",
    "casloader-topo",
    "casloader-topo-unsorted",
    "casloader-linkempty",
    "casloader-budget-alloc",
    "casloader-budget-wall",
    "casloader-budget-allocskip",
    "casloader-sandbox-inside",
    "caslink-condyinfo",
    "caslink-condyinfo-object",
    "caslink-descriptors",
    "caslink-condyinfo-nulllookup",
    "caslink-indydirect-nulllookup",
    "caslink-condyclosure-nulllookup",
    "caslink-anchor",
    "cafentry-info",
    "captureframe-push",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-null-slot",
    "neg-null-install",
    "neg-null-pooldeath",
    "neg-null-eligsearch",
    "neg-null-boundverdict",
    "neg-null-helperverdict",
    "neg-null-session",
    "neg-null-handback",
    "neg-null-publish",
    "neg-double-capture",
    "neg-uncaptured-publish",
    "neg-budget-zero",
    "neg-null-park",
    "neg-null-parkin",
    "neg-null-storage-env",
    "neg-null-storage-gate",
    "neg-offer-unattached",
    "neg-double-attach",
    "neg-bind-null",
    "neg-bind-foreign",
    "neg-ack-foreign",
    "neg-revoke-idle",
    "neg-slot-mismatch",
    "neg-slot-nolease",
    "neg-cas-cycle",
    "neg-cas-unknown",
    "neg-cas-noroot",
    "neg-cas-absolute",
    "neg-cas-escape",
    "neg-cas-wall",
    "neg-cas-fuel",
    "neg-cas-fuelarg",
    "neg-caslink-negslot",
    "neg-caslink-badtype",
    "neg-caslink-missing",
    "neg-caslink-badsite",
    "neg-caslink-badret",
    "neg-cafentry-cell",
    "neg-cafentry-null",
)

# Retained checks re-verified against the B3 tree (default, -Xint,
# TieredStopAtLevel=1, compact headers): the bound-task transfer suite,
# the park-classifier suite, and the CAF-entry suite.
RETAINED_CHECKS = (
    "ghcjvm.rts.BoundTaskCheck",
    "ghcjvm.rts.BoundTaskParkCheck",
    "ghcjvm.rts.CafEntryCheck",
)

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "tiered1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
}

RTS = os.path.join(str(ROOT), ".build", "jvm", "rts")
RTS_TEST = os.path.join(str(ROOT), ".build", "jvm", "rts-test")

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME (fleet + local runs)."""
    found = shutil.which(name)
    if found is not None:
        return found
    java_home = Path(JAVA_HOME)
    cand = java_home / "bin" / name
    if cand.is_file():
        return str(cand)
    return None


def _run(cmd: list[str], timeout: int = RUN_TIMEOUT) -> subprocess.CompletedProcess[str]:
    try:
        return subprocess.run(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=timeout, cwd=str(ROOT), check=False, text=True)
    except subprocess.TimeoutExpired as e:
        out = e.stdout or ""
        if isinstance(out, bytes):
            out = out.decode("utf-8", "replace")
        raise AssertionError(
            "TIMEOUT after %ss: %s\n%s" % (timeout, " ".join(cmd), out[-4000:]))


def _build_checks(tmp: Path) -> Path:
    """Strict-javac the probe against the RTS sources; no gradle involved.

    The owned sources compile as explicit roots so every owned ``.class``
    (including ones the probe only reads as bytes) lands beside the probe.
    """
    classes = tmp / "classes"
    classes.mkdir()
    javac = _jdk_tool("javac")
    assert javac is not None
    roots = [str(OWNED_SRC / name) for name in OWNED_FILES] + [str(CHECK)]
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *roots],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, extra: list[str] | None = None) -> str:
    java = _jdk_tool("java")
    assert java is not None
    run = subprocess.run(
        [java, "-Xmx1g", "-Xverify:all",
         "--enable-native-access=ALL-UNNAMED", *(extra or []), "-cp",
         str(classes),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:] + run.stdout[-4000:]
    return run.stdout


def _method_region(src: str, sig: str) -> str | None:
    """Slice the method starting at ``sig`` through its closing brace."""
    start = src.find(sig)
    if start < 0:
        return None
    depth = 0
    seen = False
    instr = False
    for i in range(start, len(src)):
        ch = src[i]
        if ch == '"' and (i == 0 or src[i - 1] != '\\'):
            instr = not instr
        if instr:
            continue
        if ch == "{":
            depth += 1
            seen = True
        elif ch == "}":
            depth -= 1
            if seen and depth == 0:
                return src[start:i + 1]
    return None


def _strip_comments(src: str) -> str:
    """Remove // and /* */ comments, keeping string/char literals intact."""
    out: list[str] = []
    i = 0
    n = len(src)
    instr = False
    inchar = False
    while i < n:
        ch = src[i]
        if instr:
            out.append(ch)
            if ch == "\\" and i + 1 < n:
                out.append(src[i + 1])
                i += 2
                continue
            if ch == '"':
                instr = False
            i += 1
            continue
        if inchar:
            out.append(ch)
            if ch == "\\" and i + 1 < n:
                out.append(src[i + 1])
                i += 2
                continue
            if ch == "'":
                inchar = False
            i += 1
            continue
        if ch == '"':
            instr = True
            out.append(ch)
            i += 1
            continue
        if ch == "'":
            inchar = True
            out.append(ch)
            i += 1
            continue
        if ch == "/" and i + 1 < n and src[i + 1] == "/":
            while i < n and src[i] != "\n":
                i += 1
            continue
        if ch == "/" and i + 1 < n and src[i + 1] == "*":
            i += 2
            while i + 1 < n and not (src[i] == "*" and src[i + 1] == "/"):
                i += 1
            i += 2
            continue
        out.append(ch)
        i += 1
    return "".join(out)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_cold_builders_present(self) -> None:
        expected = {
            "BoundTask.java": ("failNull(", "failState(",
                               "Note [B3 Bound-Task Cold Outlining]"),
            "BoundTaskEligibility.java": ("failNull(",
                                          "Note [B3 Eligibility Cold Outlining]"),
            "BoundTaskHelper.java": ("failNull(", "failState(", "failArg(",
                                     "Note [B3 Helper Cold Outlining]"),
            "BoundTaskPark.java": ("rejectNullInput(",
                                   "Note [B3 Bound-ThrowTo Inline Budget]"),
            "AtomicStorage.java": ("refuseNullEnvelope(", "refuseNullGate(",
                                   "Note [B3 AtomicStorage Cold Outlining]"),
            "CasClassData.java": ("sortedCopy(", "EMPTY_INFOS",
                                  "Note [B3 CasClassData Cold Outlining]"),
            "CasHiddenLoader.java": ("refuseCycle(", "refuseUnknownDep(",
                                     "refuseSandboxEscape(", "isSorted(",
                                     "refuseHiddenDefinition(",
                                     "refuseHiddenState(",
                                     "EMPTY_DATA",
                                     "Note [B3 CasLoader Cold Outlining]"),
            "CasLinkBootstrap.java": ("refuseNegativeSlot(", "refuseInfoType(",
                                      "refuseMissingInfo(", "refuseSiteLane(",
                                      "checkSiteLanes(",
                                      "Note [B3 CasLink Cold Outlining]"),
            "CafEntryOps.java": ("refuseNonThunkCell(",
                                 "Note [Caf Entry Cold Fault Outlining]"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, entries in {
            "BoundTask.java": (
                "public long offer(",
                "public boolean bind(",
                "public boolean ack(",
                "public boolean tryArbitrate(",
                "public boolean clearSlotOnOwnerWake(",
                "public void installSlot(",
                "public static boolean poolDeathAffects(",
                "public void link(Fiber fiber, WaitEdge edge)",
                "public CancelResult cancel(",
                "public void afterWake(",
            ),
            "BoundTaskEligibility.java": (
                "public static Verdict boundTaskVerdict(",
                "public static Verdict helperVerdict(",
                "public static SearchResult search(",
            ),
            "BoundTaskHelper.java": (
                "public synchronized boolean acquire(",
                "public synchronized boolean bind(",
                "public synchronized boolean release(",
                "public synchronized void capture(",
                "public void publishTo(",
                "public synchronized boolean tryCharge(",
            ),
            "BoundTaskPark.java": (
                "public static Decision classify(",
            ),
            "CasClassData.java": (
                "public CasClassData(",
                "public Info info(",
                "public MethodHandle direct(",
            ),
            "CasHiddenLoader.java": (
                "public DefinedScc defineScc(",
                "public List<DefinedScc> linkBottomUp(",
                "static List<String> topoOrder(",
                "public Path requireInSandbox(",
                "public static void checkAllocation(",
                "public static void checkWallTime(",
                "public void step(",
            ),
            "CasLinkBootstrap.java": (
                "public static Object condyInfo(",
                "public static Object condyClosure(",
                "public static CallSite indyDirect(",
                "private static void checkSiteType(",
            ),
            "CafEntryOps.java": (
                "public static Info entry(",
                "private static int guardedApply(",
            ),
            "CaptureFrame.java": (
                "public static boolean push(",
                "public int run(",
            ),
            "AtomicStorage.java": (
                "AtomicStorage(MemorySegment envelope, Object gate)",
            ),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for entry in entries:
                region = _method_region(text, entry)
                self.assertIsNotNone(region, entry + " missing in " + name)
                assert region is not None
                code = _strip_comments(region)
                self.assertIsNone(
                    concat.search(code),
                    entry + " still string-concatenates in " + name)
                self.assertNotIn("makeConcat", code,
                                 entry + " concat in " + name)

    def test_temp_cuts_present(self) -> None:
        data = (OWNED_SRC / "CasClassData.java").read_text(encoding="utf-8")
        self.assertIn("EMPTY_INFOS", data, "empty-table sharing missing")
        self.assertIn("sortedCopy(", data, "single copy builder missing")
        loader = (OWNED_SRC / "CasHiddenLoader.java").read_text(encoding="utf-8")
        self.assertIn("EMPTY_DATA", loader, "shared empty table missing")
        self.assertIn("isSorted(", loader, "sorted-reuse fast path missing")
        bootstrap = (OWNED_SRC / "CasLinkBootstrap.java").read_text(encoding="utf-8")
        self.assertIn("checkSiteLanes(", bootstrap, "lane scan outlining missing")
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "nofib(", "callback("):
                self.assertNotIn(token, text, name + " mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv("):
                self.assertNotIn(token, text, name + " reads flags: " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("getProperty", "getBoolean", "getenv(",
                      "System.setProperty", "System.clearProperty"):
            if token == "getProperty":
                # One standard-VM label read only (interpreter detection).
                self.assertEqual(harness.count(token), 1,
                                 "probe flag reads changed: " + token)
                continue
            self.assertNotIn(token, harness, "probe must read no flags: " + token)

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


class LiveTriad(unittest.TestCase):
    """Live (+/-//regression) legs: the probe plus the retained suites."""

    @classmethod
    def setUpClass(cls) -> None:
        java = _jdk_tool("java")
        if java is None:
            raise unittest.SkipTest("no java available")
        r = _run([java, "-version"], timeout=60)
        if "25" not in (r.stdout or ""):
            raise unittest.SkipTest("JDK 25 required")
        for d in (RTS, RTS_TEST):
            if not os.path.isdir(d):
                raise unittest.SkipTest(
                    "rts build outputs missing; run make rts-build-fast first")

    def _probe(self, classes: Path, mode: str, extra: list[str]) -> str:
        out = _run_check(classes, "ghcjvm.rts.PerfRtsDispatcherMiscB3Check", extra)
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok b3-" + marker, out,
                          mode + " missing marker " + marker + "\n" + out[-4000:])
        self.assertNotIn("FAIL b3-", out, mode + " leg failed\n" + out[-4000:])
        return out

    def test_probe_all_modes(self) -> None:
        """The B3 probe passes in default, -Xint, TieredStopAtLevel=1, compact."""
        with tempfile.TemporaryDirectory() as td:
            classes = _build_checks(Path(td))
            for mode, extra in MODES.items():
                with self.subTest(mode=mode):
                    self._probe(classes, mode, extra)

    def _retained(self, main: str, extra: list[str]) -> None:
        java = _jdk_tool("java")
        assert java is not None
        cmd = [java, "-Xmx1g", "-Xverify:all",
               "--enable-native-access=ALL-UNNAMED", *extra, "-cp",
               RTS + ":" + RTS_TEST, main]
        r = _run(cmd)
        self.assertEqual(r.returncode, 0,
                         main + " exited %s\n%s" % (r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, main + " printed FAIL\n" + r.stdout[-4000:])

    def test_retained_default(self) -> None:
        """Retained bound-task/park/CAF-entry suites, JIT."""
        for main in RETAINED_CHECKS:
            with self.subTest(check=main):
                self._retained(main, MODES["default"])

    def test_retained_xint(self) -> None:
        """Retained suites under the interpreter (no-JIT behavior parity)."""
        for main in RETAINED_CHECKS:
            with self.subTest(check=main):
                self._retained(main, MODES["xint"])

    def test_retained_tiered1(self) -> None:
        """Retained suites with C2 disabled (TieredStopAtLevel=1)."""
        for main in RETAINED_CHECKS:
            with self.subTest(check=main):
                self._retained(main, MODES["tiered1"])

    def test_retained_compact(self) -> None:
        """Retained suites under compact object headers."""
        for main in RETAINED_CHECKS:
            with self.subTest(check=main):
                self._retained(main, MODES["compact"])

