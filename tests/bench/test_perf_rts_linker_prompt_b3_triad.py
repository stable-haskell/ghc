# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
linker-adjacent prompt/tag, PAP-specializer, direct-support, libdw-disabled,
and launcher seams inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``PapSpecializer``: every ``bad site`` refusal moves into the cold
  ``refuseBadSite`` builder (message byte-identical); the per-site lane
  tables (``siteNewWords`` / ``siteNewRefs`` / ``siteArity`` /
  ``siteWordSlots`` / ``siteRefSlots`` / ``siteLaneKinds``) keep zero
  ``invokedynamic``. The seven literal ``testTypeFor`` ``MethodType``
  builders collapse into one programmatic shape over ``siteLaneKinds``
  (equal types, same order); the guard-test name renders in the cold
  ``guardTestName`` helper (name byte-identical).
* ``JvmDirectSupport``: ``resolveHo`` splits into the gates-only entry
  plus the cold ``hoResolvablePap`` / ``hoShapeOk`` /
  ``bindHoCaptures`` helpers and the ``directWorkerName`` renderer
  (name byte-identical); the hot body keeps only the gates and the
  table probe with zero ``invokedynamic`` string concatenation.
* ``PromptFrame``: the ``info`` label refusal moves to the cold
  ``refuseBadLabel`` builder (message byte-identical); the valid leg
  carries zero ``invokedynamic``.
* ``LibdwDisabled``: both disabled-profile refusals move to the cold
  ``refuseNotAddr`` / ``refuseUnknownFunction`` builders (messages
  byte-identical); the valid legs carry zero ``invokedynamic``.
* ``JarMain``: both ``requireAppJar`` refusals move to the cold
  ``refuseBadPath`` / ``refuseMissingFile`` builders (messages
  byte-identical).

100% general-purpose (synthetic units, modules, symbols, and descriptors
only, zero benchmark, symbol, or constant special-casing per INV-QUAL-006),
VarHandle/JMM ordering untouched, every refusal class and message
byte-identical, the exact ``resolveHo`` miss behavior intact,
INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every hot per-touch
  entry ``<= 325`` B with zero ``invokedynamic``), the source-shape pins
  below (cold builders present, no concat in hot entries, programmatic
  shapes present, scope frozen to the owned files, zero new flags, no
  benchmark literals).
* positive (+): site-lane tables for all seven sites, programmatic
  guard-test types equal to the literal shapes, resolveHo miss legs,
  prompt install shape and tag freshness, libdw disabled constants and
  stable addresses, launcher path resolution, IPE miss legs, monotonic
  pure seam, NAND/profile frame shape.
* negative (-): bad sites, bad prompt labels, null/mistyped libdw
  actuals, unknown-function addresses, unknown IPE keys, missing/invalid
  launcher paths, and resolveHo miss inputs fail closed with the exact
  pre-B3 refusal classes and messages in every mode including
  ``allowUserFfi`` (JIT and ``-Xint``).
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
    "PapSpecializer.java",
    "PromptFrame.java",
    "JvmDirectSupport.java",
    "LibdwDisabled.java",
    "JarMain.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsLinkerPromptB3Check.java"

# Files this lane may touch: the 5 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsLinkerPromptB3Check.java",
    "tests/bench/test_perf_rts_linker_prompt_b3_triad.py",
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
    "pap-site-arity",
    "pap-site-lanes",
    "pap-sitetype-shapes",
    "pap-fastname-miss",
    "pap-fastname-hit",
    "pap-observe-noop",
    "ho-null-miss",
    "ho-nonpap-miss",
    "ho-badshape-miss",
    "prompt-fresh-distinct",
    "prompt-frame-shape",
    "prompt-null-tag-fault",
    "prompt-bad-action-fault",
    "libdw-pool-take-null",
    "libdw-pool-clear-noop",
    "libdw-getbacktrace-null",
    "libdw-lookup-location",
    "libdw-addresses-stable",
    "libdw-dispatch-noop",
    "jar-require-file",
    "ipe-miss-false",
    "ipe-lookup-unregistered",
    "clock-elapsed",
    "clock-now",
    "nand-frames",
    "profile-frame",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-site-arity",
    "neg-site-words",
    "neg-site-type",
    "neg-prompt-label",
    "neg-libdw-session",
    "neg-libdw-location",
    "neg-libdw-sibling",
    "neg-libdw-nullfn",
    "neg-jar-missing",
    "neg-jar-badpath",
    "neg-ipe-publish",
    "neg-nand-label",
    "neg-prompt-fiber",
)

# Retained checks re-verified against the B3 tree (default + -Xint, plus
# the new probe in all four modes): the prompt/tag suites, the libdw
# disabled suite, the IPE suite, the monotonic-clock suite, and the
# NAND-resume suite.
RETAINED_CHECKS = (
    "ghcjvm.rts.PromptCheck",
    "ghcjvm.rts.PromptTagCheck",
    "ghcjvm.rts.LibdwDisabledCheck",
    "ghcjvm.rts.IpeCheck",
    "ghcjvm.rts.MonotonicClockCheck",
    "ghcjvm.rts.NandResumeCheck",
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
            "PapSpecializer.java": (
                "refuseBadSite(",
                "guardTestName(",
                "siteLaneKinds(site)",
                "Note [B3 Site-Refusal Outlining]",
            ),
            "JvmDirectSupport.java": (
                "hoResolvablePap(",
                "hoShapeOk(",
                "bindHoCaptures(",
                "directWorkerName(",
                "Note [B3 Direct-Worker Name Outlining]",
            ),
            "PromptFrame.java": (
                "refuseBadLabel(",
                "Note [B3 Prompt-Refusal Outlining]",
            ),
            "LibdwDisabled.java": (
                "refuseNotAddr(",
                "refuseUnknownFunction(",
                "Note [B3 Libdw-Refusal Outlining]",
            ),
            "JarMain.java": (
                "refuseBadPath(",
                "refuseMissingFile(",
            ),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, entries in {
            "PapSpecializer.java": (
                "private static int siteNewWords(",
                "private static int siteNewRefs(",
                "siteArity(",
                "siteWordSlots(",
                "siteRefSlots(",
                "private static boolean[] siteLaneKinds(",
                "private static MethodType testTypeFor(",
                "siteTargetFor(",
            ),
            "JvmDirectSupport.java": (
                "public static Object resolveHo(",
                "private static Pap hoResolvablePap(",
                "private static boolean hoShapeOk(",
                "private static Object bindHoCaptures(",
            ),
            "PromptFrame.java": (
                "public Info info(",
            ),
            "LibdwDisabled.java": (
                "private static void requireAddr(",
                "private static void requireFunction(",
            ),
            "JarMain.java": (
                "static Path requireAppJar(",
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

    def test_programmatic_shapes_present(self) -> None:
        pap = (OWNED_SRC / "PapSpecializer.java").read_text(encoding="utf-8")
        region = _method_region(pap, "private static MethodType testTypeFor(")
        self.assertIsNotNone(region, "testTypeFor missing")
        assert region is not None
        code = _strip_comments(region)
        self.assertIn("siteLaneKinds(site)", code,
                      "testTypeFor must build from siteLaneKinds")
        self.assertIn("MethodType.methodType(boolean.class, params)", code,
                      "testTypeFor must use the programmatic shape")
        self.assertNotIn("SITE_VOID -> MethodType", code,
                         "literal per-site MethodType builders must be gone")
        direct = (OWNED_SRC / "JvmDirectSupport.java").read_text(encoding="utf-8")
        resolve = _method_region(direct, "public static Object resolveHo(")
        self.assertIsNotNone(resolve, "resolveHo missing")
        assert resolve is not None
        self.assertIn("directWorkerName(fun.label)", _strip_comments(resolve),
                      "resolveHo must render the name via directWorkerName")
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
        # Pre-existing reads only: the PAP fast-runtime gate, the direct
        # worker property gates, and the launcher app-jar/inner-timer
        # switches. Nothing in this slice adds a flag.
        self.assertEqual(hits,
                         {"PapSpecializer.java": ["getBoolean"],
                          "JvmDirectSupport.java": ["getProperty"],
                          "JarMain.java": ["getProperty", "getBoolean", "getenv("]},
                         "flag reads changed: " + str(hits))
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("getProperty", "getBoolean", "getenv(",
                      "System.setProperty", "System.clearProperty"):
            self.assertNotIn(token, harness, "probe must read no flags: " + token)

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


class LiveTriad(unittest.TestCase):
    """Live (+/-/regression) legs: the probe plus the retained suites."""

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
        out = _run_check(classes, "ghcjvm.rts.PerfRtsLinkerPromptB3Check", extra)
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
        """Retained prompt/libdw/IPE/clock/NAND suites, JIT."""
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

    def test_retained_ffi(self) -> None:
        """Retained suites with the user-FFI grant on (no verdict flips)."""
        for main in RETAINED_CHECKS:
            with self.subTest(check=main):
                self._retained(main, MODES["ffi"])
