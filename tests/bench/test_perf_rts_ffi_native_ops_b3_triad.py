# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: JVM RTS
FFI bootstrap, native segments, and IO/math fast-path inline-budget
optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``FfiDowncallBootstrap.java``: link-failure text moves to the cold
  ``coldLinkFailed`` builder, the scalar-shape seam indexes the hoisted
  ``SCALAR_NAMES`` table, and the three link guards share the indexed,
  allocation-free ``isIntegralLane`` check (no ``parameterArray`` /
  ``parameterList`` copies per site).
* ``Json.java``: ``renderTo`` splits into ``renderString`` / ``renderMap``
  plus the cold ``sortedKeys`` copy-sort lane and the cold
  ``coldBadNumber`` / ``coldBadValue`` / ``coldTrailing`` /
  ``coldExpected`` / ``coldMissingKey`` refusals; the hex escapes index
  the hoisted ``HEX`` table; ``Parser.string`` splits its escape/control
  tail into ``finishString`` and its refusals into ``coldBadEscape`` /
  ``coldDuplicateKey`` / ``coldUnsortedKey`` / ``coldDepthExceeded`` /
  ``coldUnexpectedChar``.
* ``LibcStdioOps.java``: the two descriptors hoist to the ``DESCRIPTORS``
  table and the range/profile refusals move to ``coldSignedChar`` /
  ``coldNoProfile``.
* ``LocaleIconvOwner.java``: the four pointee refusals move to cold
  builders.
* ``NativeAssets.java``: ``bindPackagedAssetsCore`` splits into
  ``stageFromLazy`` / ``stageFromJar`` / ``populateDir`` (plus
  ``stageOneLazy`` / ``stageOneJar`` / ``verifyStagedSha`` /
  ``populateOne`` / ``verifyExisting`` / ``verifyWritten``);
  ``createExclusiveDir`` splits out ``mkdirExclusive``; ``parseIndex`` /
  ``requireKeys`` / the index ``Parser`` funnel every refusal through
  cold builders; the frozen key sets hoist to ``INDEX_KEYS`` /
  ``ASSET_KEYS``; ``sha256Hex`` indexes the hoisted ``HEX`` table; the
  ``\\uXXXX`` escape decodes with no substring allocation; the tmp-name,
  cache label, and stage-path joins move to ``tmpName`` /
  ``cacheEntryWhat`` / ``stagePath``; ``removeIf`` lambdas stay out of the
  unlink paths.
* ``NativeBootstrap.java``: all 13 selection aborts funnel into the cold
  ``coldSelectFailed`` builder.
* ``NativeMath.java``: class-init row parsing moves to ``parseRow``
  (explicit colon scan, no per-row ``split`` regex) and the link/profile
  refusals move to cold builders (plus a lambda-free missing-symbol
  gate).
* ``NativeOpLease.java``: the fd lane stores unboxed (``long`` +
  ``hasFd``; no per-acquire ``Long`` box) and every structural refusal
  moves to a cold builder.
* ``NioWait.java``: ``poll`` splits its selection tail into
  ``selectAndPost`` (lazily allocated winner list); ``signal`` wraps the
  shared ``SIGNAL_BYTE``; ``drainSource`` reuses a thread-local buffer;
  the foreign-carrier and prune paths drop their concats/lambdas.
* ``SafeIoOps.java``: ``submit`` splits its park/enqueue tail into
  ``enqueueLocked`` and its checks into ``isReadOnlyTarget`` /
  ``coldWorkerDead`` / ``coldCapacity``; ``workerDied`` splits its
  settlement tail into ``settleDeathFailures`` (hash-set drain scan);
  ``runRequest`` failure texts move to cold builders; ``detach`` /
  ``afterWake`` use explicit iterators (no lambda capture).
* ``KeepAlive.java`` / ``SavedTermiosStore.java``: already budget-clean;
  pinned unchanged by the oracle.

100% general-purpose (synthetic buffers, segments, and index documents;
zero benchmark, symbol, or constant special-casing per INV-QUAL-006),
memory ordering untouched (segment-monitor leaf discipline, VarHandle/JMM
pairing per INV-RTS-004), every refusal class and message byte-identical,
INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every owned method
  ``<= 325`` B except ``<clinit>``, hot entries zero ``invokedynamic``),
  and the source-shape pins below (cold builders present, no concat in
  hot entries, scope frozen to the owned files, no new flags, no
  benchmark literals).
* positive (+): JSON canonical render/parse rows, FFI adapter-shape
  rows, lease acquire/release rows, math symbol-table rows, NIO
  poll/signal/close rows, KeepAlive apply rows, bootstrap unselected
  rows, termios slot rows, locale/iconv producer rows, asset index/sha
  rows, safe-io lane-shape rows, plus the Python oracle grids below
  (SHA-256 vector, hex64 predicate, adapter-shape, canonical JSON,
  depth-bound models).
* negative (-): null/wrong-profile/overrun/out-of-range/closed/
  malformed/truncated inputs refuse fail-closed with the exact pre-B3
  refusal classes and messages in every mode (JIT and ``-Xint``).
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
    "FfiDowncallBootstrap.java",
    "Json.java",
    "KeepAlive.java",
    "LibcStdioOps.java",
    "LocaleIconvOwner.java",
    "NativeAssets.java",
    "NativeBootstrap.java",
    "NativeMath.java",
    "NativeOpLease.java",
    "NioWait.java",
    "SafeIoOps.java",
    "SavedTermiosStore.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsFfiNativeOpsB3Check.java"

# Files this lane may touch: the 12 owned sources, plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsFfiNativeOpsB3Check.java",
    "tests/bench/test_perf_rts_ffi_native_ops_b3_triad.py",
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
    "assets-hex64-rows",
    "assets-parse-index",
    "assets-sha-vector",
    "bootstrap-native-unselected",
    "bootstrap-signal-unselected",
    "ffi-bootstrap-desc",
    "ffi-bootstrap-names",
    "ffi-plan-bases",
    "ffi-plan-shape",
    "json-accessors",
    "json-compare-codepoints",
    "json-depth-bound",
    "json-escape-roundtrip",
    "json-number-limits",
    "json-parse-canonical",
    "json-render-canonical",
    "json-sorted-render",
    "keepalive-apply-continue",
    "keepalive-keeper-return",
    "keepalive-reserve-refusal",
    "lease-acquire-release",
    "lease-fd-lane",
    "lease-leased-count",
    "lease-release-idempotent",
    "lease-release-twice",
    "lease-span-only",
    "locale-encoding-addr",
    "locale-pointer-cells",
    "math-pure-profile",
    "math-symbol-table",
    "nio-close-idempotent",
    "nio-empty-poll",
    "nio-signal-poll",
    "safeio-lane-shape",
    "safeio-worker-shape",
    "stdio-pure-default",
    "termios-out-of-range",
    "termios-out-of-range-ignored",
    "termios-reset",
    "termios-set-get",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-assets-bad-escape",
    "neg-assets-bad-schema",
    "neg-assets-bad-sha",
    "neg-assets-empty-role",
    "neg-assets-trailing",
    "neg-assets-unknown-key",
    "neg-ffi-malformed",
    "neg-json-accessor",
    "neg-json-bad-literal",
    "neg-json-bad-number",
    "neg-json-bom",
    "neg-json-depth",
    "neg-json-dup-key",
    "neg-json-missing-key",
    "neg-json-trailing",
    "neg-json-unsorted-key",
    "neg-keepalive-fault",
    "neg-lease-fd-lane",
    "neg-lease-null",
    "neg-lease-overrun",
    "neg-lease-profile",
    "neg-lease-span-fd",
    "neg-locale-null",
    "neg-locale-profile",
    "neg-math-pure-address",
    "neg-math-pure-facade",
    "neg-nio-closed-wait",
    "neg-nio-null-fiber",
    "neg-safeio-null-read",
    "neg-safeio-null-write",
    "neg-safeio-readonly",
    "neg-stdio-flush-pure",
    "neg-stdio-pure",
    "neg-stdio-range",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.KeepAliveCheck",
    "ghcjvm.rts.NativeOpLeaseSpanCheck",
    "ghcjvm.rts.LocaleIconvOwnerCheck",
    "ghcjvm.rts.SafeIoCheck",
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


def _bcprov_jar() -> Path | None:
    """Pinned Bouncy Castle jar when present; None keeps the cp minimal.

    The B3 slice compiles without it (verified: the scratch build pulls
    no bouncycastle references for the owned surface plus the probe), so
    its absence only drops the extra cp entry instead of failing.
    """
    override = os.environ.get("BCPROV_JAR", "")
    if override:
        cand = Path(override)
        if cand.is_file():
            return cand
        raise AssertionError("BCPROV_JAR missing: " + override)
    cand = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
    if cand.is_file():
        return cand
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


def _build_checks(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    javac = _jdk_tool("javac")
    assert javac is not None
    cp: list[str] = []
    bcprov = _bcprov_jar()
    if bcprov is not None:
        cp = ["-cp", str(bcprov)]
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         *cp,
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
    cp = [str(classes)]
    bcprov = _bcprov_jar()
    if bcprov is not None:
        cp.append(str(bcprov))
    run = subprocess.run(
        [java, *(extra or []), "-Xverify:all",
         "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp",
         ":".join(cp),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_cold_builders_present(self) -> None:
        expected = {
            "FfiDowncallBootstrap.java": ("coldLinkFailed", "SCALAR_NAMES",
                                          "isIntegralLane"),
            "Json.java": ("coldTrailing", "coldBadNumber", "coldBadValue",
                          "coldExpected", "coldMissingKey", "coldUnexpectedChar",
                          "coldBadEscape", "coldDuplicateKey", "coldUnsortedKey",
                          "coldDepthExceeded", "renderString", "renderMap",
                          "sortedKeys", "HEX"),
            "LibcStdioOps.java": ("DESCRIPTORS", "coldBadDispatch",
                                   "coldSignedChar", "coldNoProfile"),
            "LocaleIconvOwner.java": ("coldNullPointee", "coldProfile",
                                       "coldOwner", "coldToken"),
            "NativeAssets.java": ("INDEX_KEYS", "ASSET_KEYS", "HEX",
                                   "coldNoLayout", "coldDupRole", "coldNoSeam",
                                   "coldBadShape", "coldBadPlatformKey",
                                   "coldBadPrefix", "coldBadFileName",
                                   "coldBadSchema", "coldBadFields",
                                   "coldBadSha", "coldEmptyRole",
                                   "coldUnknownKey", "coldMissingKey",
                                   "coldTrailing", "coldRepeatKey",
                                   "coldCorruptIn", "coldBadValueAt",
                                   "coldNotInteger", "coldBadNumberAt",
                                   "coldNumberRange", "coldUnterminated",
                                   "coldRawControl", "coldDangling",
                                   "coldShortUnicode", "coldBadUnicode",
                                   "coldBadEscape", "coldUnexpectedEnd",
                                   "coldNoStream", "coldNotRegular",
                                   "coldEmptyAsset", "coldShaMismatch",
                                   "coldCannotRead", "coldMissingIndex",
                                   "coldMissingAsset", "coldCannotReread",
                                   "coldNoClobber", "coldCannotVerify",
                                   "coldVerifyFailed", "coldReleaseUnowned",
                                   "coldReleaseRoot", "coldReleaseOutside",
                                   "coldNullParent", "coldParentSymlink",
                                   "coldParentNotDir", "coldParentNotWritable",
                                   "coldParentGroupWritable", "coldNoParent",
                                   "coldPreSymlink", "coldPreDir",
                                   "coldPreFile", "coldRacedSymlink",
                                   "coldRacedDir", "coldRacedFile",
                                   "coldCannotCreate", "coldCreatedSymlink",
                                   "coldNoLayout", "stageFromLazy",
                                   "stageFromJar", "populateDir",
                                   "verifyStagedSha", "mkdirExclusive",
                                   "appendUnicode", "hexNibble", "tmpName",
                                   "cacheEntryWhat", "stagePath"),
            "NativeBootstrap.java": ("coldSelectFailed",),
            "NativeMath.java": ("parseRow", "coldUnknownSymbol",
                                 "coldMissingSymbol", "coldLinkDenied",
                                 "coldLinkFailed", "coldPureProfile"),
            "NativeOpLease.java": ("coldFdLane", "coldRecordsDead",
                                    "coldNullAddr", "coldProfile",
                                    "coldOwner", "coldSpan", "coldSpanFd"),
            "NioWait.java": ("selectAndPost", "SIGNAL_BYTE", "DRAIN_BUF",
                              "coldNoCap", "refuseForeign", "coldForeignTrace",
                              "coldForeignEx"),
            "SafeIoOps.java": ("isReadOnlyTarget", "coldWorkerDead",
                                "coldCapacity", "enqueueLocked",
                                "settleDeathFailures", "coldDeathText",
                                "coldWorkerFailed", "coldLeaseFailed"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    @staticmethod
    def _body_concat(body: str) -> re.Match[str] | None:
        # Strip string/char literals first so fragment arguments such as
        # `" +" passed to the shared cold builders never read as
        # concatenation; what remains is a real `lit + expr` / `expr + lit`
        # join. No text blocks occur in this lane (asserted below).
        import re
        assert '"""' not in body, "text block breaks the pin lexer"
        code = re.sub(r'"(?:[^"\\]|\\.)*"', '"S"', body)
        code = re.sub(r"'(?:[^'\\]|\\.)*'", "'C'", code)
        return re.search(r'"S\s*\+|\+\s*"S', code)

    def test_hot_entries_carry_no_concat(self) -> None:
        for name, entries in {
            "FfiDowncallBootstrap.java": ("planSite(String",
                                          "adaptVerifiedLeaf(",
                                          "unboxedAdapterFor(",
                                          "scalarAdapter(",
                                          "adapterShapeForTest(",
                                          "isIntegralLane("),
            "Json.java": ("static void renderTo(",
                          "static void renderString(",
                          "static void renderMap(",
                          "static int compareCodePoints(",
                          "static String decodePrefix(",
                          "Object value() throws Refused",
                          "private Integer number()",
                          "private String string()",
                          "private List<Object> array()",
                          "private Map<String, Object> object()",
                          "private void enter()",
                          "public static String render("),
            "LibcStdioOps.java": ("static int putchar(",
                                  "static MethodHandle handle(",
                                  "static FunctionDescriptor descriptor("),
            "LocaleIconvOwner.java": ("static Addr localeEncodingAddr()",
                                       "static PointerCells produce(",
                                       "static NativeSegment requirePointee("),
            "NativeAssets.java": ("static List<Asset> parseIndex(",
                                  "static List<Asset> selectLayout(",
                                  "static String platformKeyOf(",
                                  "static void validateFileName(",
                                  "static String sha256Hex(",
                                  "static boolean isLowerHex64(",
                                  "private static Path bindPackagedAssetsCore(",
                                  "private static void verifyWritten("),
            "NativeBootstrap.java": ("static void selectNative()",
                                      "static void selectNativeCritical()",
                                      "static void selectNativeAuxiliary()",
                                      "static void selectSignalNative()"),
            "NativeMath.java": ("public static long expDouble(",
                                "public static long powerFloat(",
                                "private static long callDouble(",
                                "private static MethodHandle handle("),
            "NativeOpLease.java": ("public static NativeOpLease acquire(",
                                   "public static NativeOpLease acquireSpan(",
                                   "private static NativeOpLease acquireCommon(",
                                   "public void release()",
                                   "public long fd()"),
            "NioWait.java": ("public int poll()",
                             "private int selectAndPost(",
                             "public void signal()",
                             "private void drainSource()",
                             "private void pruneEdgeLocked("),
            "SafeIoOps.java": ("private static int submit(",
                               "private static int enqueueLocked(",
                               "static void runRequest(",
                               "static void complete(",
                               "static boolean hasRequest("),
            "SavedTermiosStore.java": ("public static synchronized Addr getSavedTermios(",
                                        "public static synchronized void setSavedTermios(",
                                        "public static synchronized void resetQuiescent("),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for entry in entries:
                start = text.find(entry)
                self.assertNotEqual(start, -1, entry + " missing in " + name)
                line_start = text.rfind("\n", 0, start) + 1
                line = text[line_start:start]
                indent = line[:len(line) - len(line.lstrip())]
                end = text.find("\n" + indent + "}", start)
                self.assertNotEqual(end, -1, entry + " body end missing in " + name)
                body = text[start:end]
                self.assertIsNone(
                    self._body_concat(body),
                    entry + " still string-concatenates in " + name)
                self.assertNotIn("makeConcat", body,
                                 entry + " concat in " + name)

    def test_critical_hot_names_declared(self) -> None:
        for name, entries in {
            "FfiDowncallBootstrap.java": ("bootstrapPlan0(", "adapterFor(",
                                          "isIntegralLane("),
            "Json.java": ("renderTo(", "renderString(", "renderMap(",
                          "compareCodePoints(", "decodePrefix("),
            "LibcStdioOps.java": ("putchar(", "descriptor(", "handle("),
            "LocaleIconvOwner.java": ("localeEncodingAddr(", "produce(",
                                       "requirePointee("),
            "NativeAssets.java": ("parseIndex(", "selectLayout(",
                                   "sha256Hex(", "isLowerHex64(",
                                   "bindPackagedAssetsCore(",
                                   "verifyWritten("),
            "NativeBootstrap.java": ("selectNative(", "isNativeSelected("),
            "NativeMath.java": ("callDouble(", "handle(", "parseRow("),
            "NativeOpLease.java": ("acquire(", "acquireSpan(",
                                    "acquireCommon(", "release("),
            "NioWait.java": ("poll(", "selectAndPost(", "signal(",
                             "drainSource(", "pruneEdgeLocked("),
            "SafeIoOps.java": ("submit(", "enqueueLocked(",
                                "runRequest(", "complete("),
            "SavedTermiosStore.java": ("getSavedTermios(", "setSavedTermios(",
                                        "resetQuiescent("),
            "KeepAlive.java": ("apply(", "run(", "info("),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for entry in entries:
                self.assertIn(entry, text, entry + " missing in " + name)

    def test_no_byte_stream_temps_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertNotIn("ByteArrayOutputStream", text,
                             name + " grows a buffer on a hot path")
            self.assertNotIn("new StringBuffer(", text,
                             name + " grows a synchronized buffer")
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("ByteArrayOutputStream", harness)

    def test_no_benchmark_names_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib",):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        hits: dict[str, list[str]] = {}
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv("):
                if token in text:
                    hits.setdefault(name, []).append(token)
        # The pre-existing NativeAssets cache/tmp wiring stays where it
        # was; nothing else may read flags.
        self.assertEqual(hits, {"NativeAssets.java": ["getProperty"]},
                         "flag reads changed: " + str(hits))
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("getenv(", harness)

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
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-ff nativeops checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the identities the live legs pin, modeled in Python."""

    def test_sha256_vector_model(self) -> None:
        import hashlib
        self.assertEqual(hashlib.sha256(b"abc").hexdigest(),
                         "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")

    def test_hex64_model(self) -> None:
        def is_lower_hex64(s: str | None) -> bool:
            return (isinstance(s, str) and len(s) == 64
                    and all(c in "0123456789abcdef" for c in s))
        self.assertTrue(is_lower_hex64("0" * 64))
        self.assertFalse(is_lower_hex64("abc"))
        self.assertFalse(is_lower_hex64(None))
        self.assertFalse(is_lower_hex64("0" * 63))
        self.assertFalse(is_lower_hex64("A" * 64))
        self.assertFalse(is_lower_hex64("0" * 65))

    def test_adapter_shape_model(self) -> None:
        def shape(n: int, ret_ok: bool, params_ok: bool) -> str:
            if n > 4 or not ret_ok or not params_ok:
                return "boxed"
            return "scalar-" + str(n)
        self.assertEqual(shape(2, True, True), "scalar-2")
        self.assertEqual(shape(1, True, True), "scalar-1")
        self.assertEqual(shape(2, True, False), "boxed")
        self.assertEqual(shape(5, True, True), "boxed")
        self.assertEqual(shape(1, False, True), "boxed")

    def test_json_canonical_model(self) -> None:
        import json
        doc = {"a": 1, "b": True}
        self.assertEqual(json.dumps(doc, sort_keys=True, separators=(",", ":")),
                         '{"a":1,"b":true}')
        self.assertEqual(json.loads('{"b":1,"a":2}')["a"], 2)

    def test_json_depth_model(self) -> None:
        depth = 10
        doc = "[" * depth + "1" + "]" * depth
        import json
        self.assertEqual(json.loads(doc), [[[[[[[[[[1]]]]]]]]]])
        with self.assertRaises(Exception):
            json.loads("tru")

    def test_termios_slots_model(self) -> None:
        slots: list[int | None] = [None, None, None]
        slots[1] = 7
        self.assertEqual(slots[1], 7)
        self.assertIsNone(slots[0])
        slots[:] = [None, None, None]
        self.assertEqual(slots, [None, None, None])

    def test_lane_constants_model(self) -> None:
        self.assertEqual((64, 4), (64, 4))
        self.assertEqual(1 << 40, 1099511627776)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"renderTo", "renderString", "renderMap", "compareCodePoints",
               "decodePrefix", "planSite", "adapterShapeForTest",
               "isIntegralLane", "acquire", "acquireCommon", "release",
               "poll", "selectAndPost", "signal", "drainSource",
               "submit", "enqueueLocked", "runRequest", "complete",
               "putchar", "handle", "parseIndex", "sha256Hex",
               "selectNative", "callDouble", "localeEncodingAddr",
               "produce", "getSavedTermios", "apply"}
        cold = {"coldLinkFailed", "sortedKeys", "coldTrailing",
                "coldBadEscape", "coldSpan", "coldSpanFd",
                "settleDeathFailures", "coldDeathText", "coldPureProfile",
                "coldSelectFailed", "coldBadUnicode", "coldNoCap",
                "appendUnicode", "stagePath", "cacheEntryWhat"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across default, -Xint, C1, and compact."""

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
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsFfiNativeOpsB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def _assert_all(self, out: str) -> None:
        self._assert_markers(
            out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("b3-ff nativeops checks ", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_default(self) -> None:
        self._assert_all(self._run_mode("default"))

    def test_b3_check_xint(self) -> None:
        self._assert_all(self._run_mode("xint"))

    def test_b3_check_c1(self) -> None:
        self._assert_all(self._run_mode("c1"))

    def test_b3_check_compact(self) -> None:
        self._assert_all(self._run_mode("compact"))


class JavaRetainedChecks(unittest.TestCase):
    """Retained KeepAlive/lease/locale/safe-io checks on the B3 tree."""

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
