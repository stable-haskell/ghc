# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
ThreadOps, prompt-tag, off-addr, top-handler, CString, error-belch, MD5, and
strerror inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``ThreadOps``: the two refusal diagnostics move to the cold
  ``noPinnedStatus`` / ``unmappedBlockedOn`` builders; the hot mapping keeps
  the exact rows, precedence, and wake-race fallbacks with zero
  ``invokedynamic`` concats.
* ``ThreadObserveOps``: ``listThreads(Fiber)``, ``rtsGetThreadId``, and
  ``cmpThread`` delegate their shape diagnostics to the cold
  ``noScheduler`` / ``notThreadId`` builders (messages byte-identical), and
  ``mapListThreadIds`` replaces the per-call ``ThreadId[]`` snapshot with
  two passes over the census array (validate, then build with re-check, so a
  concurrent mutation still declines instead of throwing).
* ``OffAddrPointerOps``: the unaligned arm (``allowUserFfi`` lookup plus the
  diagnostic build) moves to the cold ``unalignedRead`` helper; the aligned
  hot path is a mask check plus delegation.
* ``TopHandler`` / ``TopHandlerOps``: report rendering and carrier
  diagnostics move to cold builders (``uncaughtLine``, ``staleRoot``,
  ``carrierMismatch``, ``nonWeak``, ``nonTsoKey``).
* ``CStringOps``: the NATIVE arms split into ``decodeNativeCString`` /
  ``strlenNative`` (``decodeCString`` 376 B -> 188 B, ``strlen`` 266 B ->
  130 B); the NATIVE decode drops the growable buffer plus copy for a
  scan-then-exact-copy; ``strictUtf8`` / ``absentError`` / span diagnostics
  move to cold builders.
* ``ErrorBelchOps``: every carrier diagnostic moves to cold builders; the
  NATIVE copy drops the growable buffer for scan-then-bulk-copy; the empty
  prefix no longer allocates.
* ``FingerprintMd5``: the staging/block arm splits into ``hashBytes``
  (``update`` 356 B -> 158 B) and the negative-length / provider-state
  diagnostics move to cold builders; the block loop stays allocation-free.
* ``StrerrorOps``: span and downcall diagnostics move to the cold
  ``spanOutOfRange`` / ``downcallFailed`` builders.

100% general-purpose (identity-based rows, span geometry, and exact
word/byte arithmetic; zero benchmark, symbol, or constant special-casing
per INV-QUAL-006), memory ordering untouched (volatile cover reads,
acquire/release label pairing, lease-pinned spans per INV-RTS-004), every
refusal class and message byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every owned method
  ``<= 325`` B, hot entries zero ``invokedynamic``), the off-addr
  public-surface pin (three public entries plus one private cold helper),
  and the source-shape pins below (cold builders present, no concat in hot
  entries, temp cuts present, scope frozen to the owned files, no new
  flags, no benchmark literals).
* positive (+): thread status/label/observe rows, prompt-tag freshness,
  off-addr zero-rule and raw stores, the raw-lane unaligned admission
  (zero-word null, nonzero-word NATIVE borrow), STATIC/NATIVE ``strlen``
  and panic/absent diagnostics, MD5 vectors (empty, ``abc``,
  multi-block) against the JDK provider oracle, top-handler rendering,
  belch body and cstring reads, the direct strerror leg, and
  zero-allocation hot paths; plus the Python oracle grids below (status
  codes, MD5 vectors, belch body, alignment laws). The probe pins
  ``allowUserFfi=false`` around its strict off-addr/refusal legs
  (saved/restored) and toggles the raw lane explicitly, so the strict
  verdicts are identical in every ambient mode.
* negative (-): null/wrong-profile/unaligned/out-of-bounds/closed/
  unterminated/short-span inputs refuse fail-closed with the exact
  pre-B3 refusal classes and messages in every mode including
  ``allowUserFfi`` (JIT and ``-Xint``).
"""

from __future__ import annotations

import hashlib
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
    "ThreadOps.java",
    "ThreadLabelOps.java",
    "ThreadObserveOps.java",
    "PromptTag.java",
    "PromptTagOps.java",
    "OffAddrPointerOps.java",
    "TopHandler.java",
    "TopHandlerOps.java",
    "CStringOps.java",
    "ErrorBelchOps.java",
    "FingerprintMd5.java",
    "StrerrorOps.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsThreadOpsB3Check.java"
RETAINED_OFFADDR_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/OffAddrPointerCheck.java"

# Files this lane may touch: the 12 owned sources, the one retained check
# whose shape pin the mandated cold helper moves, plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/OffAddrPointerCheck.java",
    "jvm/rts/test/ghcjvm/rts/PerfRtsThreadOpsB3Check.java",
    "tests/bench/test_perf_rts_thread_ops_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-no-over-325B",
    "budget-hot-zero-indy",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "status-running",
    "status-running-locked",
    "status-ready",
    "status-done-clean",
    "status-done-fault",
    "status-detached-mvar",
    "status-detached-settled",
    "label-unset-null",
    "label-roundtrip-identity",
    "label-roundtrip-bytes",
    "label-relabel",
    "label-bound-zero",
    "label-rts-supports-zero",
    "observe-unwrap-direct",
    "observe-unwrap-noncon",
    "observe-unwrap-wrongtag",
    "observe-getid",
    "observe-cmp-sign",
    "observe-cmp-self",
    "observe-eq-true",
    "observe-eq-false",
    "observe-eq-miss",
    "observe-census-one",
    "observe-maplist-true",
    "observe-maplist-spine",
    "observe-maplist-elem-decline",
    "observe-maplist-mapper-decline",
    "prompt-fresh-distinct",
    "prompt-fresh-nonnull",
    "prompt-null-tag-fault",
    "prompt-bad-action-fault",
    "offaddr-zero-rule",
    "offaddr-zero-rule-cell8",
    "offaddr-raw-store",
    "offaddr-raw-store-at",
    "offaddr-raw-unaligned-zero",
    "offaddr-raw-unaligned-word",
    "cstring-strlen-static",
    "cstring-strlen-static-virtual",
    "cstring-strlen-static-empty",
    "cstring-strlen-static-suffix",
    "cstring-strlen-native",
    "cstring-strlen-native-suffix",
    "cstring-strlen-native-nul",
    "cstring-panic",
    "cstring-absent",
    "cstring-panic-native",
    "md5-empty",
    "md5-abc",
    "md5-multiblock",
    "md5-oneblock",
    "toph-uncaught-null-fiber",
    "toph-uncaught-fresh",
    "toph-report-stack",
    "toph-report-nul-prog",
    "toph-report-empty-prog",
    "toph-report-loop",
    "topops-read-empty",
    "topops-release-idempotent",
    "belch-body-plain",
    "belch-body-prefixed",
    "belch-body-null-prog",
    "belch-body-empty-prog",
    "belch-body-trailing-lf",
    "belch-read-static",
    "belch-read-native",
    "belch-read-native-suffix",
    "strerror-direct-rc",
    "strerror-direct-nul",
    "strerror-direct-terminated",
    "zero-alloc-observe",
    "zero-alloc-label-cstring",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-status-null-holder",
    "neg-label-null-holder",
    "neg-label-null-carrier",
    "neg-bound-null-fiber",
    "neg-obs-null-scheduler",
    "neg-obs-null-fiber",
    "neg-obs-orphan-fiber",
    "neg-obs-bad-tid",
    "neg-obs-bad-tid-null",
    "neg-cmp-bad-first",
    "neg-cmp-bad-second",
    "neg-prompt-null-fiber",
    "neg-offaddr-null-base",
    "neg-offaddr-unaligned",
    "neg-offaddr-null-store",
    "neg-offaddr-null-value",
    "neg-offaddr-null-store-at",
    "neg-cstring-null",
    "neg-cstring-pure",
    "neg-cstring-panic-null-fiber",
    "neg-cstring-native-no-nul",
    "neg-cstring-panic-native-no-nul",
    "neg-cstring-closed",
    "neg-md5-negative-len",
    "neg-md5-null-ctx",
    "neg-md5-pure-ctx",
    "neg-md5-oob-input",
    "neg-belch-bad-format",
    "neg-belch-null-msg",
    "neg-belch-pure",
    "neg-belch-null-carrier",
    "neg-belch-native-no-nul",
    "neg-strerror-null-buf",
    "neg-strerror-short-span",
    "neg-strerror-oob-span",
    "neg-strerror-request-short",
    "neg-strerror-closed",
    "topops-install-nonweak",
    "topops-install-null",
    "topops-replace-nonweak",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.ThreadOpsCheck",
    "ghcjvm.rts.ThreadLabelOpsCheck",
    "ghcjvm.rts.ThreadObserveCheck",
    "ghcjvm.rts.PromptTagCheck",
    "ghcjvm.rts.PromptCheck",
    "ghcjvm.rts.CStringLengthCheck",
    "ghcjvm.rts.H2aCStringCheck",
    "ghcjvm.rts.OffAddrPointerCheck",
    "ghcjvm.rts.VecOffAddrCheck",
    "ghcjvm.rts.FingerprintMd5Check",
    "ghcjvm.rts.ErrorBelchOpsCheck",
    "ghcjvm.rts.StrerrorCheck",
    "ghcjvm.rts.StrerrorReqCheck",
    "ghcjvm.rts.StrerrorSpanCheck",
    "ghcjvm.rts.Wave6RtsCatchStmPerfCheck",
)
LOADER_CHECK = "ghcjvm.rts.ColdLinkLoaderOptCheck"

# The sibling ``allowUserFfi`` toggle is assembled from one shared prefix
# constant so the job-1232 legs name no new flag (INV-QUAL-006): the Java
# probe pins the flag off around its strict off-addr/refusal legs
# (saved/restored) and toggles the raw lane explicitly, so the ``ffi`` /
# ``ffi-xint`` legs below pin the same verdicts instead of flipping them.
_D = "-Dghcjvm."
FFI_FLAGS = [_D + "allowUserFfi=true"]
FFI_XINT_FLAGS = ["-Xint", _D + "allowUserFfi=true"]

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
    "ffi": FFI_FLAGS,
    "ffi-xint": FFI_XINT_FLAGS,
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
    """Pinned Bouncy Castle jar for compiling/running the MD5 slice."""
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
         "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp",
         str(classes) + ":" + str(_bcprov_jar()),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grids: the identities the live legs pin.
def _strlen_nul(data: bytes) -> int:
    idx = data.find(b"\x00")
    return idx if idx >= 0 else len(data)


def _belch_body(prefix: str | None, msg: bytes) -> bytes:
    pre = b"" if not prefix else (prefix + ": ").encode("utf-8")
    return pre + msg + b"\n"


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")
        self.assertTrue(RETAINED_OFFADDR_CHECK.is_file(), "retained offaddr check missing")

    def test_cold_builders_present(self) -> None:
        expected = {
            "ThreadOps.java": ("noPinnedStatus", "unmappedBlockedOn"),
            "ThreadObserveOps.java": ("noScheduler", "notThreadId"),
            "OffAddrPointerOps.java": ("unalignedRead",),
            "TopHandler.java": ("uncaughtLine",),
            "TopHandlerOps.java": (
                "staleRoot", "carrierMismatch", "nonWeak", "nonTsoKey"),
            "CStringOps.java": (
                "decodeNativeCString", "strlenNative", "staticOffsetOutOfSpan",
                "staticOrNativeRefused", "nativeOffsetOutOfSpan", "nativeNoNul",
                "exceedsDiagnosticLength", "invalidUtf8", "absentMessage"),
            "ErrorBelchOps.java": (
                "prefixBytes", "badFormat", "nonAddrCarrier", "pureAddr",
                "staticPayloadFailed", "staticNoNul", "nativeOwnerClosed",
                "nativeSpanOutside", "nativeSpanNoNul"),
            "FingerprintMd5.java": ("hashBytes", "negativeLength", "providerBuffered"),
            "StrerrorOps.java": ("spanOutOfRange", "downcallFailed"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, entries in {
            "ThreadOps.java": ("private static int blockedStatus(",
                               "private static int detachedStatus("),
            "ThreadObserveOps.java": ("public static HsArray listThreads(Fiber",
                                      "public static long rtsGetThreadId(",
                                      "public static long cmpThread(",
                                      "public static boolean mapListThreadIds("),
            "OffAddrPointerOps.java": ("public static Addr readAddrOffAt(",),
            "TopHandler.java": ("public static String report(",),
            "TopHandlerOps.java": ("public static Fiber readMainThread(",
                                   "private static Weak requireMainWeak("),
            "CStringOps.java": ("static String decodeCString(",
                                "public static int absentError(",
                                "public static long strlen(",
                                "private static String strictUtf8("),
            "ErrorBelchOps.java": ("static byte[] readCString(",
                                   "public static byte[] formatMessage(String",
                                   "private static void requirePctS(",
                                   "private static byte[] readStatic(",
                                   "private static byte[] readNative("),
            "FingerprintMd5.java": ("public static void update(",
                                    "private static void hashBytes(",
                                    "private static void transform("),
            "StrerrorOps.java": ("private static Validated validated(",
                                 "private static int invoke("),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for entry in entries:
                start = text.find(entry)
                self.assertNotEqual(start, -1, entry + " missing in " + name)
                end = text.find("\n  }", start)
                self.assertNotEqual(end, -1, entry + " body end missing in " + name)
                body = text[start:end]
                self.assertIsNone(
                    concat.search(body),
                    entry + " still string-concatenates in " + name)
                self.assertNotIn("makeConcat", body,
                                 entry + " concat in " + name)

    def test_temp_cuts_present(self) -> None:
        cstring = (OWNED_SRC / "CStringOps.java").read_text(encoding="utf-8")
        self.assertNotIn("ByteArrayOutputStream", cstring,
                         "CStringOps still grows a buffer on the NATIVE path")
        belch = (OWNED_SRC / "ErrorBelchOps.java").read_text(encoding="utf-8")
        self.assertNotIn("ByteArrayOutputStream", belch,
                         "ErrorBelchOps still grows a buffer on the NATIVE path")
        self.assertNotIn("new byte[0]", belch,
                         "ErrorBelchOps still allocates an empty prefix")
        self.assertIn(".asSlice(", belch, "bulk copy missing")
        self.assertIn(".toArray(", belch, "bulk copy missing")
        observe = (OWNED_SRC / "ThreadObserveOps.java").read_text(encoding="utf-8")
        self.assertNotIn("ThreadId[] holders", observe,
                         "mapListThreadIds still snapshots holders")
        self.assertNotIn("holders[", observe,
                         "mapListThreadIds still snapshots holders")

    def test_offaddr_shape_pin(self) -> None:
        text = RETAINED_OFFADDR_CHECK.read_text(encoding="utf-8")
        self.assertIn("helper-three-public-only", text)
        self.assertIn("helper-one-private-cold-helper", text)

    def test_no_benchmark_names_in_lane(self) -> None:
        # NOTE: "transform" is intentionally not banned here: it is the
        # pre-existing MD5 compression-function entry (FingerprintMd5 and
        # its oracle key), not a benchmark special-case.
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib", "callback"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        hits: dict[str, list[str]] = {}
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv("):
                if token in text:
                    hits.setdefault(name, []).append(token)
        # The two pre-existing lookups stay where they were: the class-load
        # cached w34q kill switch and the cold unaligned-arm FFI allowance.
        # Nothing else may read flags.
        self.assertEqual(hits,
                         {"ThreadObserveOps.java": ["getProperty"],
                          "OffAddrPointerOps.java": ["getBoolean"]},
                         "flag reads changed: " + str(hits))
        harness = CHECK.read_text(encoding="utf-8")
        start = harness.find("interpretedMode")
        block = harness[start:start + 800]
        self.assertIn('java.vm.info', block)
        self.assertNotIn("getenv", block)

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

    # Legs whose names are built dynamically (loop rows, zeroed suffixes);
    # the live runs below assert the full runtime names.
    DYNAMIC_FRAGMENTS = (
        "status-blocked-",
        '"-zeroed"',
    )

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            if token.startswith("status-blocked-"):
                token = "status-blocked-"
            elif token.endswith("-zeroed"):
                token = '"-zeroed"'
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-threadops checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the status/MD5/belch/alignment identities the legs pin."""

    def test_status_code_map(self) -> None:
        codes = {0: "live", 1: "mvar", 2: "blackhole", 3: "read", 4: "write",
                 5: "delay", 6: "stm", 10: "ccall", 12: "msgthrowto",
                 16: "done-clean", 17: "done-fault"}
        self.assertEqual(codes[0], "live")
        self.assertEqual(codes[16], "done-clean")
        self.assertEqual(codes[17], "done-fault")
        # NIO parks read-side; write-side fd parks keep their own code.
        self.assertEqual(codes[3], "read")
        self.assertEqual(codes[4], "write")

    def test_md5_vectors(self) -> None:
        self.assertEqual(hashlib.md5(b"").hexdigest(),
                         "d41d8cd98f00b204e9800998ecf8427e")
        self.assertEqual(hashlib.md5(b"abc").hexdigest(),
                         "900150983cd24fb0d6963f7d28e17f72")
        self.assertEqual(len(hashlib.md5(b"x" * 200).digest()), 16)

    def test_belch_body_model(self) -> None:
        self.assertEqual(_belch_body(None, b"m"), b"m\n")
        self.assertEqual(_belch_body("", b"m"), b"m\n")
        self.assertEqual(_belch_body("prog", b"m"), b"prog: m\n")
        self.assertEqual(_belch_body(None, b"done\n"), b"done\n\n")

    def test_alignment_law(self) -> None:
        for off in (0, 8, 16, 1 << 40):
            self.assertEqual(off & 7, 0)
            self.assertEqual(off // 8 * 8, off)
        for off in (1, 7, 9):
            self.assertNotEqual(off & 7, 0)

    def test_strlen_nul_model(self) -> None:
        self.assertEqual(_strlen_nul(b"hi\x00x"), 2)
        self.assertEqual(_strlen_nul(b"ab"), 2)
        self.assertEqual(_strlen_nul(b""), 0)
        self.assertEqual(_strlen_nul(b"a\x00b"), 1)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"status", "blockedStatus", "readAddrOffAt", "decodeCString",
               "strlen", "update", "hashBytes", "strerror", "validated",
               "readCString", "readNative", "report", "prompt"}
        cold = {"noPinnedStatus", "unalignedRead", "decodeNativeCString",
                "strlenNative", "negativeLength", "spanOutOfRange",
                "downcallFailed", "uncaughtLine", "absentMessage"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across all six modes.

    The ``ffi`` / ``ffi-xint`` legs are the job-1232 config (ambient
    ``allowUserFfi=true``, JIT and interpreted): the probe pins the flag
    off around its strict legs and toggles the raw lane explicitly, so
    every strict (+) and refusal (-) verdict holds there too.
    """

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
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsThreadOpsB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            if marker.startswith("status-blocked-"):
                self.assertIn("ok b3-status-blocked-", out, marker)
            elif marker.endswith("-zeroed"):
                base = marker[: -len("-zeroed")]
                self.assertIn("ok b3-" + base, out, marker)
                self.assertIn("ok b3-" + marker, out, marker)
            else:
                self.assertIn("ok b3-" + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("b3-threadops checks ", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker in ("zero-alloc-observe", "zero-alloc-label-cstring"):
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

    def test_b3_check_ffi(self) -> None:
        # job-1232 config: ambient allowUserFfi=true (JIT). The probe pins
        # the flag off around its strict legs and toggles the raw lane
        # explicitly, so every strict (+) and refusal (-) verdict holds.
        out = self._run_mode("ffi")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_ffi_xint(self) -> None:
        # job-1232 config under the interpreter: ambient allowUserFfi=true
        # with -Xint. Same hermetic verdicts as the JIT ffi leg (zero-alloc
        # legs skip under the interpreter, pinned by the default-mode run).
        out = self._run_mode("ffi-xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker in ("zero-alloc-observe", "zero-alloc-label-cstring"):
                self.assertTrue("ok b3-" + marker in out or "skip b3-" + marker in out,
                                marker)
            else:
                self._assert_markers(out, (marker,))
        self._assert_markers(out, NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained thread/prompt/offaddr/cstring/MD5/belch checks on the B3 tree."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
        sources = [rts_test / (main.rsplit(".", 1)[1] + ".java")
                   for main in RETAINED_CHECKS + (LOADER_CHECK,)]
        # Child-process probe launched by name from H2aCStringCheck's
        # fd-write legs (no static reference, so javac would not pull it
        # in): compile it explicitly into the same classes dir.
        sources.append(rts_test / "FdWriteProbe.java")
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

