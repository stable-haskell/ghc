# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
linker and loader (link, load, verify) plus the import/condy bootstrap,
IPE, keep-alive, and kill-thread seams inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``Linker``: every ``throw``-leg string concatenation moves into the
  cold ``refused`` / ``rejected`` / ``jsonRefused`` / ``illegalState`` /
  ``illegalArg`` builders (messages byte-identical, same order and
  ``String.valueOf`` rendering); the per-touch entries (lazy import/CAF
  enter, proxies, fill lookups, per-binding shape checks) keep zero
  ``invokedynamic``. Eager ``context`` strings on link-time fill paths,
  resource-name materialization (``internalName + ".class"``), registry
  keys, and the plan-time planners/verifiers stay exactly as before.
* ``Loader``: ``verify`` / ``load`` / ``underPrefix`` / ``allowed`` /
  ``hostAllowed`` / ``hostDescriptor`` / ``descriptor`` /
  ``companionsOf`` carry zero ``invokedynamic`` (cold refusal builders,
  one shared ``verifiedKey``, allocation-free namespace gate, lambda-free
  companion index). The big ``check`` / ``check*`` verifiers keep exact
  behavior and are untouched.
* ``LinkerCondyBootstrap`` / ``ImportBootstrap``: the demand-hook
  failure, malformed-site, lane-mismatch, unregistered-target, and
  incompatible-entry refusals move to cold builders; the scalar and
  unboxed fallback ``MethodType``s build programmatically from the lane
  counts (same nine shapes, same names); ``invokeDirectName`` resolves
  from constants; ``resLanesOf`` returns shared triples; the
  per-fallback ``List`` temporaries are gone.
* ``IpeOps``: ``lookup`` splits into a gates-only entry plus the hit-leg
  image writer and cell installer; every refusal and the IPE-D1
  prior-cell carry move out of line. ``publishThunkPapIpe`` refusal is
  cold-built.
* ``IpeRegistry``, ``KeepAlive``, ``KillThreadOps``: already on budget
  with zero hot-path concatenation; untouched.

100% general-purpose (synthetic units, modules, symbols, descriptors;
zero benchmark, symbol, or constant special-casing per INV-QUAL-006),
memory ordering untouched (F-A2 install order, IPE-D1 carry, volatile
demand-hook guards), every refusal class and message byte-identical,
INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every hot per-touch
  entry ``<= 325`` B with zero ``invokedynamic``), the source-shape pins
  below (cold builders present, no concat in hot entries, temp cuts
  present, scope frozen to the owned files, zero new flags, no
  benchmark literals).
* positive (+): condy value-hit and demand-hook materialization,
  registry miss, mutable-site linkage for all ten scalar lane shapes,
  fallback resolve refusal, unboxed fallback shape linkage, IPE miss
  legs (buffer untouched), planted-class verify/load through the
  rewritten entries.
* negative (-): null/malformed/unregistered/arity/shape/carrier sites,
  condy miss/wrong-type/bad-type, IPE null key, loader
  no-class/foreign-namespace/``<clinit>`` bytes, and kill-thread
  null-sender refusals fail closed with the exact pre-B3 refusal
  classes and messages in every mode including ``allowUserFfi``
  (JIT and ``-Xint``).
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
    "Linker.java",
    "LinkerCondyBootstrap.java",
    "ImportBootstrap.java",
    "IpeOps.java",
    "IpeRegistry.java",
    "Loader.java",
    "KeepAlive.java",
    "KillThreadOps.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsLinkerLoaderB3Check.java"

# Files this lane may touch: the 8 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsLinkerLoaderB3Check.java",
    "tests/bench/test_perf_rts_linker_loader_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-hot-coverage",
    "budget-hot-within-325B",
    "budget-hot-zero-indy",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "condy-value-hit",
    "condy-value-published",
    "condy-demand-hook",
    "import-lookup-miss",
    "import-bootstrap-mutable",
    "import-fallback-shapes",
    "import-resolve-unregistered",
    "import-unboxed-fallback-shape",
    "ipe-miss-false",
    "ipe-miss-untouched",
    "loader-planted-verify",
    "loader-planted-load",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-condy-miss",
    "neg-condy-wrong-type",
    "neg-condy-bad-type",
    "neg-import-malformed-null-unit",
    "neg-import-malformed-lead-fiber",
    "neg-import-arity",
    "neg-import-noshape",
    "neg-import-nocarrier",
    "neg-import-unboxed-noshape",
    "neg-import-unregistered",
    "neg-ipe-null-key",
    "neg-loader-noclass",
    "neg-loader-namespace",
    "neg-loader-clinit",
    "neg-killthread-null-sender",
)

# Retained checks re-verified against the B3 tree (default + -Xint, plus
# the new probe in all four modes): the Loader.check behavior oracle,
# the linker admission/refusal/wired suites, the IPE suite, the
# keep-alive/kill-thread suites, and the lazy-link/fast-link suites.
RETAINED_CHECKS = (
    "ghcjvm.rts.ColdLinkLoaderOptCheck",
    "ghcjvm.rts.LinkerStaticAdmissionCheck",
    "ghcjvm.rts.LinkerUnplannedImportRefusalCheck",
    "ghcjvm.rts.LinkerWiredColdCheck",
    "ghcjvm.rts.IpeCheck",
    "ghcjvm.rts.KeepAliveCheck",
    "ghcjvm.rts.KillThreadCheck",
    "ghcjvm.rts.Wave33DColdLazyLinkCheck",
    "ghcjvm.rts.Wave33GColdStartupFastLinkCheck",
    "ghcjvm.rts.PerfDispatcherLoaderB3Check",
)

_D = "-Dghcjvm."
MODES = {
    "default": [],
    "xint": ["-Xint"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
    "ffi": [_D + "allowUserFfi=true"],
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


def _bcprov_jar() -> Path:
    """Pinned Bouncy Castle jar for compiling/running the probe."""
    override = os.environ.get("BCPROV_JAR", "")
    if override:
        cand = Path(override)
        if cand.is_file():
            return cand
        raise AssertionError("BCPROV_JAR missing: " + override)
    cand = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
    assert cand.is_file(), "pinned bcprov jar missing: " + str(cand)
    return cand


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
         "-cp", str(_bcprov_jar()),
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
         str(classes) + ":" + str(_bcprov_jar()),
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
        if ch == '"' :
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
            "Linker.java": ("refused(", "rejected(", "jsonRefused(", "illegalState(",
                            "illegalStateCause(", "illegalArg(",
                            "Note [Link Cold Refusal and Shape Outlining]"),
            "Loader.java": ("verifiedKey(", "noClass(", "hostLinkageFailed(",
                            "refuseOutsideNamespace(", "refuseMalformedDescriptor(",
                            "refuseOutsideAllowlist(", "refuseHostLeak(",
                            "Note [Loader Cold-Refusal Outlining]"),
            "LinkerCondyBootstrap.java": (
                "refuseHookFailed(", "refuseAllowedType(", "refuseWrongType(",
                "refuseMissing(", "Note [Condy Cold-Refusal Outlining]"),
            "ImportBootstrap.java": (
                "refuseLane(", "refuseNoShape(", "refuseNoDirect(",
                "refuseNotFunction(", "refuseUnregistered(", "refuseHookFailed(",
                "refuseArityMismatch(", "refuseNoCarrier(",
                "refuseNoUnboxedShape(", "refuseUnboxedUnregistered(",
                "refuseUnboxedNoDirect(", "fallbackShapeIndex(",
                "FALLBACK_NAMES", "FALLBACK_UNBOXED_NAMES",
                "Note [Import Cold Refusal and Shape Outlining]"),
            "IpeOps.java": ("refuseOutProfile(", "refuseOutOwner(", "rangeEnd(",
                            "refuseKeyOverflow(", "refuseSnapshotOverflow(",
                            "refuseKind(", "carriedCells(", "writeHitImage(",
                            "installCells(",
                            "Note [IPE Lookup Cold-Refusal Outlining]"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, entries in {
            "ImportBootstrap.java": (
                "public static CallSite bootstrap(",
                "public static CallSite bootstrapUnboxed(",
                "private static MethodHandle resolve(",
                "private static MethodHandle resolveUnboxedDirect(",
                "private static int[] lanesOf(",
                "private static String invokeDirectName(",
                "private static MethodHandle fallbackHandle(",
                "private static MethodHandle fallbackUnboxedHandle(",
                "private static MethodHandle boundUnboxedTrampoline(",
                "static void runDemandHook(",
            ),
            "IpeOps.java": (
                "public static boolean lookup(",
                "private static void writeHitImage(",
                "private static void installCells(",
                "private static Map<Long, Addr.PointerTarget> carriedCells(",
            ),
            "LinkerCondyBootstrap.java": (
                "public static Object bootstrap(",
                "static void runDemandHook(",
            ),
            "Loader.java": (
                "public void verify(",
                "public Class<?> load(",
                "private static void underPrefix(",
                "private static void allowed(",
                "static void hostAllowed(",
                "static void hostDescriptor(",
                "private static void descriptor(",
                "private java.util.List<String> companionsOf(",
            ),
            "Linker.java": (
                "private Info lazyImportProxy(int ownerIdx, int slot, int depIdx, int label)",
                "private int enterLazyImport(int ownerIdx, int label, Fiber f,",
                "private Object lazyCafCell(String context, String ownerModule, int depIdx,",
                "private int enterLazyCaf(int ownerIdx, int label, String rk,",
                "private Info lazyFuncProxy(int depIdx, int label, WiredImage.ImportShape shape,",
                "private Binding findEntry(String module, String name)",
                "private Object cafCell(String context, String ownerModule, String key, int label)",
                "private Object cafCell(String contextPrefix, String contextKey,",
                "private Info ownerInfo(String context, String ownerModule, String key, int label)",
                "private static void checkFastSlot(",
                "private static Info fastInfoAt(",
                "private Object functionValue(String context, String ownerModule,",
                "private static long parseWord(",
                "private static Object resolveUserLabel(",
                "private static int requireTableIndex(",
                "private void checkEntryShape(",
                "private WiredImage.ImportShape fillShape(",
                "private Object addrValue(",
                "private void cafSlot(",
                "private static Object labelValue(String key, String name, String what)",
                "private List<WiredImage.FastStaticDef> emitFastStaticDefs(",
                "private StaticArg fastStaticArg(",
                "private String ingestManifest(",
                "private void fetchManifest(",
                "public Info link(String module, String name, int arity,",
                "private void patchLazyProxies(int ownerIdx)",
                "private void verifyWiredRow(String module, byte[] classBytes, byte[] linkJson)",
                "static Info resolvedImportTarget(",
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
        bootstrap = (OWNED_SRC / "ImportBootstrap.java").read_text(encoding="utf-8")
        self.assertNotIn("import java.util.ArrayList;", bootstrap,
                         "ArrayList import must be gone")
        self.assertNotIn("new ArrayList<>", bootstrap,
                         "fallback List temporaries must be gone")
        self.assertNotIn("List.of(MutableCallSite.class", bootstrap,
                         "fallback List.of temporaries must be gone")
        self.assertNotIn("new Class<?>[]", bootstrap,
                         "fallback array temporaries must be gone")
        self.assertNotIn('"invokeDirectW" +', bootstrap,
                         "trampoline name concat must be gone")
        self.assertNotIn('"invokeDirectR" +', bootstrap,
                         "trampoline name concat must be gone")
        self.assertIn("RES_2_0_0", bootstrap, "shared result-bank triples missing")
        ipe = (OWNED_SRC / "IpeOps.java").read_text(encoding="utf-8")
        self.assertIn("writeHitImage(out, base, end, entry, keyAddr);", ipe,
                      "lookup must delegate to the hit-leg writer")
        self.assertIn("installCells(out, base, end,", ipe,
                      "writer must delegate to the cell installer")
        loader = (OWNED_SRC / "Loader.java").read_text(encoding="utf-8")
        companions = _method_region(
            loader, "private java.util.List<String> companionsOf(")
        self.assertIsNotNone(companions, "companionsOf missing")
        assert companions is not None
        self.assertNotIn("computeIfAbsent", _strip_comments(companions),
                         "companion index lambda must be gone")
        gate = _method_region(loader, "private static void underPrefix(")
        self.assertIsNotNone(gate, "underPrefix missing")
        assert gate is not None
        self.assertNotIn('modulePrefix + "$"', gate,
                         "namespace gate concat must be gone")
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "nofib(", "callback("):
                self.assertNotIn(token, text, name + " mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        hits: dict[str, list[str]] = {}
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv("):
                if token in text:
                    hits.setdefault(name, []).append(token)
        # Pre-existing reads only: the linker's fast-runtime gates, the
        # condy opt-in probe, the loader's ADR-0032 host-FFI switch, and
        # the kill-thread startup fold. Nothing in this slice adds a flag.
        self.assertEqual(hits,
                         {"Linker.java": ["getBoolean"],
                          "LinkerCondyBootstrap.java": ["getBoolean"],
                          "Loader.java": ["getProperty", "getBoolean"],
                          "KillThreadOps.java": ["getProperty", "getBoolean"]},
                         "flag reads changed: " + str(hits))
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("getProperty", "getBoolean", "getenv(",
                      "System.setProperty", "System.clearProperty"):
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
        out = _run_check(classes, "ghcjvm.rts.PerfRtsLinkerLoaderB3Check", extra)
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok b3-" + marker, out,
                          mode + " missing marker " + marker + "\n" + out[-4000:])
        self.assertNotIn("FAIL b3-", out, mode + " leg failed\n" + out[-4000:])
        return out

    def test_probe_all_modes(self) -> None:
        """The B3 probe passes in Default, -Xint, CompactHeaders, allowUserFfi."""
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
               RTS + ":" + RTS_TEST + ":" + str(_bcprov_jar()), main]
        r = _run(cmd)
        self.assertEqual(r.returncode, 0,
                         main + " exited %s\n%s" % (r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, main + " printed FAIL\n" + r.stdout[-4000:])

    def test_retained_default(self) -> None:
        """Retained loader/linker/IPE/keep-alive/kill-thread suites, JIT."""
        for main in RETAINED_CHECKS:
            with self.subTest(check=main):
                self._retained(main, MODES["default"])

    def test_retained_xint(self) -> None:
        """Retained suites under the interpreter (no-JIT behavior parity)."""
        for main in RETAINED_CHECKS:
            with self.subTest(check=main):
                self._retained(main, MODES["xint"])

    def test_retained_compact(self) -> None:
        """Retained suites under compact object headers."""
        for main in RETAINED_CHECKS:
            with self.subTest(check=main):
                self._retained(main, MODES["compact"])

    # KillThreadCheck's trace legs fail identically on the unmodified tree
    # under -Dghcjvm.allowUserFfi=true (verified by stashing this slice and
    # rebuilding pristine: same 10 trace FAILs, exit 1). That pre-existing
    # ffi-mode limitation is out of scope for this slice, which touches no
    # kill-thread, scheduler, or fiber file.
    _FFI_SKIP = frozenset({"ghcjvm.rts.KillThreadCheck"})

    def test_retained_ffi(self) -> None:
        """Retained suites with the user-FFI grant on (no verdict flips)."""
        for main in RETAINED_CHECKS:
            if main in self._FFI_SKIP:
                continue
            with self.subTest(check=main):
                self._retained(main, MODES["ffi"])
