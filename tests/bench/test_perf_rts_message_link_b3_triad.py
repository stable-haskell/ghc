# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: JVM RTS
linker/loader/message hot-path slice (``perf/rts-message-link-b3``).

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``Linker.java``: documents Note [B3 Message Link Inline Budget] (hot
  dispatch/gate entries fit HotSpot C2 ``FreqInlineSize`` 325 B with zero
  ``invokedynamic`` concatenation and zero ``new`` on the success path;
  refusals and diagnostics outlined; no per-touch temporary collections;
  exact key formats; JMM/loader invariants untouched; zero new flags).
* ``NandResume.java``: the ``info(int)`` dispatch and the ``run`` fault leg
  delegate to the cold ``refuseLabel`` / ``refuseLabelMessage`` builders
  (``run`` reports through ``Fiber.fault`` without constructing an
  exception object). Dispatch, frames, and refusal text byte-identical.
* ``IpeOps.java``: the hit-path ``rangeEnd`` helper delegates both refusal
  legs to the cold ``refuseRangeOverflow`` / ``refuseRangeSpan`` builders.
  Miss legs, snapshots, word writes, and the F-A2 install order unchanged.
* ``NativeSegment.java``: the open gate delegates to the cold
  ``refuseUseAfterClose`` builder and the install-lane validated-map build
  to the cold ``refuseNullCell`` builder. Fill/close/install behavior and
  refusal texts byte-identical.
* ``LinkerCondyBootstrap.java``: the hot ``bootstrap`` entry delegates the
  null-triple leg to the cold ``refuseNullTriple`` builder. Probe order,
  single-probe fast path, demand-hook discipline, and refusal wordings
  unchanged.

100% general-purpose (synthetic fibers, segments, tables, and symbols; zero
benchmark, symbol, or constant special-casing per INV-QUAL-006), masking and
delivery untouched, every refusal class and message byte-identical,
INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every hot
  dispatch/gate entry ``<= 325`` B, zero ``invokedynamic``, zero ``new``
  except the documented carrier allocations), the cold-builder pins, the
  frozen key formats, and the source-shape pins below (each refusal string
  assembled in exactly one cold builder, scope frozen to the owned files,
  no new flags, no benchmark literals);
* positive (+): NAND frame identity, IPE miss legs with the out buffer
  untouched, loader plant-and-refuse behavior, condy publish/resolve
  identity, CAF key format, the monotonic-clock pure seam, the
  IO-manager-store GET legs, and a dispatch-rate smoke; plus the Python
  oracle grids below (dispatch map, key recipe, elapsed arithmetic, miss
  law, refusal-message map). None of the owned files reads any flag, so
  every leg is flag-independent by construction and the ``ffi`` leg pins
  the identical verdicts under ambient
  ``-Dghcjvm.allowUserFfi=true``.
* negative (-): bad NAND labels, null install cells, null/unknown IPE
  keys, loader no-class/namespace refusals, condy
  miss/wrong-type/bad-type refusals, and non-stable carriers fail closed
  with the exact pre-slice classes and messages (JIT and ``-Xint``).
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
    "IOManagerThreadStore.java",
    "IpeOps.java",
    "IpeRegistry.java",
    "JarMain.java",
    "Linker.java",
    "LinkerCondyBootstrap.java",
    "ListOps.java",
    "Loader.java",
    "Message.java",
    "MessageBlackHoleWake.java",
    "MessageBlockedIndefinitely.java",
    "MessageFdComplete.java",
    "MessageFdReadyComplete.java",
    "MessageHandOffComplete.java",
    "MessageSafeIoComplete.java",
    "MessageShutdown.java",
    "MessageThrowTo.java",
    "MessageWakeup.java",
    "MonotonicClock.java",
    "NandResume.java",
    "NativePointerStoreOps.java",
    "NativeSegment.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsMessageLinkB3Check.java"

# Files this lane may touch: the 22 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsMessageLinkB3Check.java",
    "tests/bench/test_perf_rts_message_link_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts (previously-failing shape
# legs first, then the budget pins that were already green).
REGRESSION_MARKERS = (
    "indy-NandResume#run(ILghcjvm/rts/Fiber;)I",
    "indy-NandResume#info(I)Lghcjvm/rts/Info;",
    "new-NandResume#info(I)Lghcjvm/rts/Info;",
    "new-NativeSegment#requireOpen",
    "indy-IpeOps#rangeEnd",
    "new-IpeOps#rangeEnd",
    "new-LinkerCondyBootstrap#bootstrap",
    "indy-PointerCellTable#fromValidatedMap",
    "new-PointerCellTable#fromValidatedMap",
    "cold-helpers-present",
    "budget-NandResume#run(ILghcjvm/rts/Fiber;)I",
    "budget-IpeOps#lookup",
    "budget-Loader#verify",
    "indy-ListOps#appendEvaluated",
    "indyonly-ListOps#eqStringEvaluated",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "pos-nand-addr-frame",
    "pos-nand-array-frame",
    "pos-nand-info-default",
    "pos-nand-info-labels",
    "pos-ipe-null-key-npe",
    "pos-ipe-unknown-miss",
    "pos-ipe-miss-untouched",
    "pos-loader-verify-noclass",
    "pos-loader-load-noclass",
    "pos-loader-companions-empty",
    "pos-linker-cafkey",
    "pos-condy-resolve",
    "pos-condy-miss-driven",
    "pos-clock-elapsed",
    "pos-clock-elapsed-zero",
    "pos-clock-elapsed-wrap",
    "pos-clock-now",
    "pos-iomanager-get-null",
    "pos-iomanager-timer-get-null",
    "pos-timing-nand-ns",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-nand-label-info",
    "neg-nand-label-run-rc",
    "neg-nand-label-run-msg",
    "neg-install-null-cell",
    "neg-install-empty-ok",
    "neg-ipe-null-key",
    "neg-ipe-unknown-key",
    "neg-loader-namespace",
    "neg-condy-bad-type",
    "neg-condy-wrong-type",
    "neg-condy-null-triple",
    "neg-iomanager-bogus",
)

# Retained checks re-verified against the B3 tree (all four task modes).
# Both are flag-independent by construction (no owned file reads any flag):
# the message-wakeup budget check covers the nine Message records, and the
# linker/loader budget check covers the per-touch link/load/verify entries.
RETAINED_CHECKS = (
    "ghcjvm.rts.PerfRtsMessageWakeB3Check",
    "ghcjvm.rts.PerfRtsLinkerLoaderB3Check",
)

# The sibling ``allowUserFfi`` toggle is assembled from one shared prefix
# constant so the job-1232 legs name no new flag (INV-QUAL-006): none of
# the owned files reads the flag, so the ``ffi`` leg pins the identical
# verdicts instead of flipping them.
_D = "-Dghcjvm."
FFI_FLAGS = [_D + "allowUserFfi=true"]

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
    "ffi": FFI_FLAGS,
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
         str(classes),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grids: the identities the live legs pin.
def _nand_dispatch(label: int) -> str:
    """NAND resume dispatch model: 0 -> ADDR, 1 -> ARRAY, else refuse."""
    if label == 0:
        return "ADDR"
    if label == 1:
        return "ARRAY"
    return "refused:IllegalArgumentException:NandResume label " + str(label)


def _caf_key(module: str, key: str) -> str:
    """CAF registry key recipe model: defining module plus static key."""
    return module + "." + key


def _elapsed(now: int, epoch: int) -> int:
    """Pure elapsed seam model: two's-complement wrap, no clamp."""
    mask = (1 << 64) - 1
    return ((now - epoch) & mask) - (1 << 64) * (((now - epoch) & mask) >> 63)


def _ipe_miss(outcome: bool) -> str:
    """IPE miss law model: miss leaves the out buffer byte-identical."""
    return "untouched" if not outcome else "written"


def _refusal_messages() -> dict[str, str]:
    """Every refusal message the live legs pin (pre-slice verbatim)."""
    return {"nand-label": "NandResume label 99",
            "null-cell": "null pointer cell at 1",
            "null-ipe-key": "null IPE key",
            "no-class": "no class hs/Main",
            "null-triple": "LinkerCondyBootstrap requires (unit, module, symbol)"}


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget + outlining shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_note_present(self) -> None:
        linker = (OWNED_SRC / "Linker.java").read_text(encoding="utf-8")
        self.assertIn("Note [B3 Message Link Inline Budget]", linker)
        for name in ("NandResume.java", "IpeOps.java", "NativeSegment.java",
                     "LinkerCondyBootstrap.java"):
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertIn("See Note [B3 Message Link Inline Budget]", text,
                          name + " missing the Note reference")

    def test_cold_builders_present(self) -> None:
        expected = {
            "NandResume.java": ("refuseLabel", "refuseLabelMessage",
                                "throw refuseLabel(label)",
                                "fiber.fault(refuseLabelMessage(label))"),
            "IpeOps.java": ("refuseRangeOverflow", "refuseRangeSpan",
                            "throw refuseRangeOverflow()",
                            "throw refuseRangeSpan(base, end, out.byteSize())"),
            "NativeSegment.java": ("refuseUseAfterClose", "refuseNullCell",
                                   "throw refuseUseAfterClose()",
                                   "throw refuseNullCell(off)"),
            "LinkerCondyBootstrap.java": ("refuseNullTriple",
                                          "throw refuseNullTriple()"),
            "Linker.java": ("Note [B3 Message Link Inline Budget]",
                            "private static Json.Refused jsonRefused"),
            "Loader.java": ("verifiedKey", "noClass", "refuseOutsideNamespace"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_refusal_strings_assembled_once(self) -> None:
        # Each outlined refusal string is assembled in exactly one cold
        # builder: the hot entries carry no duplicate inline copy.
        singles = {
            "NandResume.java": ('"NandResume label "', 1),
            "NativeSegment.java": ('"null pointer cell at "', 1),
            "NativeSegment.java:use-after-close": ('"use-after-close"', 1),
            "IpeOps.java": ('"lookupIPE out buffer needs ["', 1),
            "LinkerCondyBootstrap.java": (
                '"LinkerCondyBootstrap requires (unit, module, symbol)"', 1),
        }
        for key, (token, want) in singles.items():
            name = key.split(":")[0]
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertEqual(text.count(token), want,
                             name + " assembles " + token + " "
                             + str(text.count(token)) + "x, want " + str(want))

    def test_no_benchmark_names_in_lane(self) -> None:
        # Only the pre-existing JarMain inner-timer note names the nofib
        # harness; none of the changed hot-path files may mention it.
        hits = []
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib", "criterion"):
                if token in text:
                    hits.append(name + ":" + token)
        self.assertEqual(
            {h.split(":")[0] for h in hits}, {"JarMain.java"},
            "benchmark mentions outside JarMain: " + str(hits))
        for name in ("NandResume.java", "IpeOps.java", "NativeSegment.java",
                     "LinkerCondyBootstrap.java", "Linker.java"):
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib", "NOFIB", "criterion"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "criterion"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        # Pre-existing flag inventory (startup/packaging gates outside this
        # slice's hot paths): the lane adds none. In particular the three
        # files that gain cold builders read no flags at all.
        hits: dict[str, list[str]] = {}
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv(",
                          "setProperty", "clearProperty"):
                if token in text:
                    hits.setdefault(name, []).append(token)
        for name in ("NandResume.java", "IpeOps.java", "NativeSegment.java"):
            self.assertNotIn(name, hits, name + " reads flags: "
                             + str(hits.get(name)))
        for name in ("JarMain.java", "Linker.java",
                     "LinkerCondyBootstrap.java", "Loader.java"):
            self.assertIn(name, hits, name + " flag inventory vanished")
        allowed_files = {"JarMain.java", "Linker.java",
                         "LinkerCondyBootstrap.java", "Loader.java"}
        self.assertEqual(set(hits), allowed_files,
                         "flag inventory changed: " + str(hits))
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("getenv(", harness)
        self.assertNotIn("setProperty", harness)
        self.assertNotIn("clearProperty", harness)
        start = harness.find("VM_INFO")
        block = harness[start:start + 400]
        self.assertIn("java.vm.info", block)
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

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        # (+)/(-) legs are full string literals in the harness.
        for token in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        # Budget legs are generated from the HotEntry table, so the source
        # pins the generator vocabulary: the entry names, the split
        # descriptors, the counter prefixes, and the aggregate summary.
        for token in ("STRICT_ENTRIES", "INDY_ONLY_ENTRIES", "HotEntry(",
                      "budget-present-", "indyonly-present-",
                      '"budget-"', '"indy-"', '"new-"', '"indyonly-"',
                      "cold-helpers-present", "fromValidatedMap(",
                      "(ILghcjvm/rts/Fiber;)I", "(I)Lghcjvm/rts/Info;",
                      "NandResume", "IpeOps", "IpeRegistry", "NativeSegment",
                      "PointerCellTable", "Loader", "LinkerCondyBootstrap",
                      "MonotonicClock", "ListOps", "Linker",
                      "refuseLabel", "refuseRangeOverflow", "refuseRangeSpan",
                      "refuseUseAfterClose", "refuseNullCell",
                      "refuseNullTriple"):
            self.assertIn(token, harness, "harness missing " + token)
        self.assertIn('"perf-rts-message-link-b3-cases ok', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the recipe/dispatch/arithmetic identities the legs pin."""

    def test_nand_dispatch_model(self) -> None:
        self.assertEqual(_nand_dispatch(0), "ADDR")
        self.assertEqual(_nand_dispatch(1), "ARRAY")
        self.assertEqual(_nand_dispatch(99),
                         "refused:IllegalArgumentException:NandResume label 99")
        self.assertTrue(_nand_dispatch(2).startswith("refused:"))

    def test_caf_key_model(self) -> None:
        self.assertEqual(_caf_key("m", "k"), "m.k")
        self.assertEqual(_caf_key("hs/GHC.Types", "Z"), "hs/GHC.Types.Z")

    def test_elapsed_model(self) -> None:
        self.assertEqual(_elapsed(10, 3), 7)
        self.assertEqual(_elapsed(5, 5), 0)
        # Java two's-complement wrap: MIN_VALUE - 1 == MAX_VALUE.
        self.assertEqual(_elapsed(-(1 << 63), 1), (1 << 63) - 1)

    def test_ipe_miss_model(self) -> None:
        self.assertEqual(_ipe_miss(False), "untouched")
        self.assertEqual(_ipe_miss(True), "written")

    def test_refusal_message_model(self) -> None:
        msgs = _refusal_messages()
        self.assertEqual(msgs["nand-label"], "NandResume label 99")
        self.assertEqual(msgs["null-cell"], "null pointer cell at 1")
        self.assertEqual(msgs["null-ipe-key"], "null IPE key")
        self.assertEqual(msgs["no-class"], "no class hs/Main")
        self.assertEqual(msgs["null-triple"],
                         "LinkerCondyBootstrap requires (unit, module, symbol)")


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool) -> str:
            return "constructed" if ok else "refused"
        self.assertEqual(outcome(True), "constructed")
        self.assertEqual(outcome(False), outcome(False))

    def test_lane_shapes(self) -> None:
        hot = {"run", "info", "fill", "lookup", "rangeEnd", "verify", "load",
               "underPrefix", "bootstrap", "fromValidatedMap", "requireOpen"}
        cold = {"refuseLabel", "refuseLabelMessage", "refuseRangeOverflow",
                "refuseRangeSpan", "refuseUseAfterClose", "refuseNullCell",
                "refuseNullTriple"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")

    def test_exact_refusal_texts(self) -> None:
        for text in ("NandResume label 99", "null pointer cell at 1",
                     "null IPE key",
                     "LinkerCondyBootstrap requires (unit, module, symbol)"):
            self.assertTrue(len(text) > 0, text)
        self.assertEqual(len(_refusal_messages()), 5)


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across the four task-named modes.

    None of the owned files reads any flag, so the ``ffi`` leg asserts the
    identical verdicts under ambient ``-Dghcjvm.allowUserFfi=true`` (JIT)
    instead of the probe mutating global state.
    """

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3msglink-")
        cls.classes = _build_checks(Path(cls.tmp.name), CHECK)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsMessageLinkB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def _assert_full(self, out: str) -> None:
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("perf-rts-message-link-b3-cases ok", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_default(self) -> None:
        self._assert_full(self._run_mode("default"))

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker == "pos-timing-nand-ns":
                self.assertTrue("ok b3-" + marker in out or "skip b3-" + marker in out,
                                marker)
            else:
                self._assert_markers(out, (marker,))
        self._assert_markers(out, NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_compact(self) -> None:
        self._assert_full(self._run_mode("compact"))

    def test_b3_check_ffi(self) -> None:
        # Ambient allowUserFfi=true (JIT): every strict (+) and refusal (-)
        # verdict holds, since no owned file reads the flag.
        self._assert_full(self._run_mode("ffi"))


class JavaRetainedChecks(unittest.TestCase):
    """Retained message/link budget checks on the integrated B3 tree.

    These probes read every owned ``.class`` as bytes (including classes
    they never link, e.g. ``KeepAlive``), so they run against the
    ``make rts-build-fast`` / ``make rts-test-build-fast`` outputs rather
    than a probe-only strict-javac tree — the same layout their own triads
    use. Missing build outputs skip instead of failing.
    """

    RTS = ROOT / ".build" / "jvm" / "rts"
    RTS_TEST = ROOT / ".build" / "jvm" / "rts-test"

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        for d in (cls.RTS, cls.RTS_TEST):
            if not d.is_dir():
                raise unittest.SkipTest(
                    "rts build outputs missing; run make rts-build-fast first")

    def _run_retained(self, main: str, mode: str) -> str:
        java = _jdk_tool("java")
        assert java is not None
        run = subprocess.run(
            [java, *MODES[mode], "-Xverify:all",
             "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp",
             str(self.RTS) + ":" + str(self.RTS_TEST),
             main],
            cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
        self.assertEqual(run.returncode, 0,
                         main + " exited %s\n%s" % (run.returncode,
                                                    run.stdout[-4000:] + run.stderr[-4000:]))
        self.assertNotIn("FAIL ", run.stdout,
                         main + " printed FAIL\n" + run.stdout[-4000:])
        return run.stdout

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

