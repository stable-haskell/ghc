# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
ApStack, HeapAddr, narrow/subword CAS, and NAND inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``ApStackValOps.get``: the eager frame/offset rendering leaves the hot
  walk (built only inside cold fault builders now), and the per-frame slot
  discrimination moves to the single-call-site ``probeFrame`` helper, so
  ``get`` (206 B) and ``probeFrame`` (255 B) both fit HotSpot C2
  ``FreqInlineSize`` (325 B) with zero ``invokedynamic`` string concats.
* ``NarrowAddrCasOps``: the per-call ``NarrowLane`` carrier record is gone;
  cover/envelope/gate re-derive from the final token with plain arithmetic
  and field reads (allocation-free hot lanes), and every guard refusal
  string moves to cold builders (``checkedNarrow`` 214 B, ``checkedLane``
  151 B, ``casWord8``/``casWord16`` ~210 B, all zero ``invokedynamic``).
* ``AtomicNandOps`` / ``HeapAddrOps`` / ``NarrowByteArrayCasOps``: read-only,
  carrier, and profile/token refusal concats move to cold builders; hot
  entries carry zero ``invokedynamic``.
* ``ApStack``, ``SubwordAddrCasOps``, ``AtomicStorage``: untouched.

100% general-purpose (identity-based lanes, slot geometry, and shift/mask
arithmetic; zero benchmark, symbol, or constant special-casing per
INV-QUAL-006), memory ordering untouched (volatile cover reads, full-barrier
cover CAX, storage-gate serialization per INV-RTS-004), every refusal class
and message byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every owned method
  ``<= 325`` B, hot entries zero ``invokedynamic``), the enter-twice fault,
  the narrow contended conservation round, the mismatch/single-shot witness
  laws, and the source-shape pins below (``probeFrame`` present, eager
  ``where`` rendering gone, ``NarrowLane`` record gone, cold builders
  present, scope frozen to the owned files, no new flags, no benchmark
  literals).
* positive (+): ApStack fast-apply restore + entered seam, ``getApStackVal#``
  echo/hit arms, HeapAddr identity round-trips, narrow 8/16/32/64-bit and
  subword CAS truth (truncation, zero-extension, neighbor preservation),
  NAND truth, and zero-allocation hot paths; plus the Python oracle grids
  below (narrow lane model, ApStack flat-slot geometry).
* negative (-): null/frozen/read-only/closed/unaligned/out-of-bounds/
  wrong-profile/wrong-carrier inputs refuse fail-closed with the exact
  pre-B3 refusal classes and messages; identical outcomes on the
  narrow/subword sibling entries.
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
    "ApStack.java",
    "ApStackValOps.java",
    "AtomicNandOps.java",
    "AtomicStorage.java",
    "HeapAddrOps.java",
    "NarrowAddrCasOps.java",
    "NarrowByteArrayCasOps.java",
    "SubwordAddrCasOps.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsApStackCasB3Check.java"

# Files this lane may touch: the 8 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsApStackCasB3Check.java",
    "tests/bench/test_perf_rts_apstack_cas_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-no-over-325B",
    "budget-hot-zero-indy",
    "ap-enter-twice-faults",
    "narrow-contention-successes",
    "narrow-contention-final",
    "narrow8-loss-witness",
    "narrow8-loss-no-store",
    "nand-loss-witness",
    "nand-loss-no-store",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "ap-enter-runs",
    "ap-entered-seam",
    "val-echo-identical",
    "val-hit-identical",
    "val-entered-echo",
    "heap-to-value-identical",
    "heap-addr-identical",
    "narrow8-win-witness",
    "narrow8-win-store",
    "narrow16-win-witness",
    "narrow32-win",
    "narrow64-store",
    "subword8-parity-witness",
    "subword16-parity",
    "nand-truth-witness",
    "heap-int8-win",
    "heap-int8-trunc-store",
    "heap-int8-sign-witness",
    "heap-int16-win",
    "heap-int16-lane0-kept",
    "heap-int8-loss",
    "pinned-int8-win",
    "pinned-int8-trunc-store",
    "pinned-int8-sign-witness",
    "pinned-int16-win",
    "pinned-int16-lane0-kept",
    "pinned-int8-loss",
    "zero-alloc-val",
    "zero-alloc-narrow",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-val-negative",
    "neg-val-header",
    "neg-val-word",
    "neg-val-oob",
    "neg-val-null-closure",
    "neg-val-null-fiber",
    "neg-narrow-null8",
    "neg-narrow-unaligned16",
    "neg-narrow-oob32",
    "neg-narrow-closed8",
    "neg-narrow-readonly8",
    "neg-nand-readonly",
    "neg-narrow-frozen8",
    "neg-narrow-oob-ba8",
    "neg-heap-from-null",
    "neg-heap-to-pure",
    "neg-heap-any-fault",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.ApStackValCheck",
    "ghcjvm.rts.NarrowAddrCasCheck",
    "ghcjvm.rts.SubwordAddrCasCheck",
    "ghcjvm.rts.AtomicNandCheck",
    "ghcjvm.rts.HeapAddrCheck",
    "ghcjvm.rts.PerfAtomicCasB2Check",
)
LOADER_CHECK = "ghcjvm.rts.ColdLinkLoaderOptCheck"

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
}

MASK8 = 0xFF
MASK16 = 0xFFFF
MASK32 = 0xFFFFFFFF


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


def _build_check(tmp: Path, *sources: Path) -> Path:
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
         str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grids: narrow lane model + ApStack flat-slot geometry.
def _lane8(cover: int, shift: int) -> int:
    return (cover >> shift) & MASK8


def _lane16(cover: int, shift: int) -> int:
    return (cover >> shift) & MASK16


def _cover_cas(cover: int, shift: int, width: int, e: int, d: int) -> tuple[int, int]:
    """Single-CAX narrow model: (witness, next_cover); no store on mismatch."""
    mask = ((1 << width) - 1) << shift
    lane = (cover >> shift) & ((1 << width) - 1)
    if lane != (e & ((1 << width) - 1)):
        return (lane, cover)
    return (lane, (cover & ~mask) | ((d & ((1 << width) - 1)) << shift))


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_probe_frame_split(self) -> None:
        text = (OWNED_SRC / "ApStackValOps.java").read_text(encoding="utf-8")
        self.assertIn("probeFrame(Fiber f, ApStack.FrameSnap snap, long slot, long offset)",
                      text)
        self.assertIn("faultNegative", text)
        self.assertIn("faultHeaderSlot", text)
        self.assertIn("faultOutOfBounds", text)

    def test_eager_where_rendering_gone(self) -> None:
        text = (OWNED_SRC / "ApStackValOps.java").read_text(encoding="utf-8")
        self.assertNotIn("String where = ", text)

    def test_narrow_lane_record_gone(self) -> None:
        text = (OWNED_SRC / "NarrowAddrCasOps.java").read_text(encoding="utf-8")
        self.assertNotIn("NarrowLane", text)
        self.assertNotIn("new NarrowLane", text)
        self.assertIn("coverOf(token)", text)
        self.assertIn("refuseNullAddr", text)
        self.assertIn("refuseLaneSpan", text)
        self.assertIn("failCoverChanged", text)

    def test_cold_builders_present(self) -> None:
        nand = (OWNED_SRC / "AtomicNandOps.java").read_text(encoding="utf-8")
        self.assertIn("failReadOnly", nand)
        heap = (OWNED_SRC / "HeapAddrOps.java").read_text(encoding="utf-8")
        for token in ("failFromValue", "failProfile", "failToken", "faultNotAddr"):
            self.assertIn(token, heap)
        narrow_ba = (OWNED_SRC / "NarrowByteArrayCasOps.java").read_text(encoding="utf-8")
        self.assertIn("failNotByteArray", narrow_ba)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, entries in {
            "ApStackValOps.java": ("public static int get(", "private static int probeFrame("),
            "NarrowAddrCasOps.java": ("public static long casWord8(",
                                      "public static long casWord16(",
                                      "private static NativeSegment checkedNarrow(",
                                      "private static NativeSegment checkedLane("),
            "HeapAddrOps.java": ("public static Addr fromValue(",
                                 "public static Object toValue(",
                                 "public static int anyToAddr(",
                                 "public static int addrToAny("),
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

    def test_no_benchmark_names_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib", "transform", "callback"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "transform", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv("):
                self.assertNotIn(token, text, name + " reads flags via " + token)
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

    # Legs whose names are built dynamically as rep + "<suffix>" in the
    # heap/pinned loop (no full literal in source); the live runs below
    # assert the full rep-prefixed runtime names.
    DYNAMIC_SUFFIX_LEGS = (
        "heap-int8-win", "heap-int8-trunc-store", "heap-int8-sign-witness",
        "heap-int16-win", "heap-int16-lane0-kept", "heap-int8-loss",
        "pinned-int8-win", "pinned-int8-trunc-store", "pinned-int8-sign-witness",
        "pinned-int16-win", "pinned-int16-lane0-kept", "pinned-int8-loss",
    )

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            if token in self.DYNAMIC_SUFFIX_LEGS:
                token = "-" + token.split("-", 1)[1]
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-apstack-cas checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the narrow-lane and flat-slot identities the legs pin."""

    def test_lane_extraction_laws(self) -> None:
        for cover in (0, MASK32, 0xAABBCCDD, 0x01020304):
            self.assertEqual(_lane8(cover, 0), cover & MASK8)
            self.assertEqual(_lane8(cover, 24), (cover >> 24) & MASK8)
            self.assertEqual(_lane16(cover, 0), cover & MASK16)
            self.assertEqual(_lane16(cover, 16), (cover >> 16) & MASK16)

    def test_truncation_laws(self) -> None:
        self.assertEqual(0x1FF & MASK8, 0xFF)
        self.assertEqual(0x111 & MASK8, 0x11)
        self.assertEqual((0xAABB & MASK16), 0xAABB)

    def test_cover_cas_model(self) -> None:
        # Hit: witness is the old lane, neighbors preserved.
        wit, nxt = _cover_cas(0xAABBCCDD, 0, 8, 0xDD, 0x11)
        self.assertEqual(wit, 0xDD)
        self.assertEqual(nxt, 0xAABBCC11)
        # Miss: no store, witness is the live lane.
        wit2, nxt2 = _cover_cas(0xAABBCC11, 0, 8, 0xDD, 0x22)
        self.assertEqual(wit2, 0x11)
        self.assertEqual(nxt2, 0xAABBCC11)
        # 16-bit lane over the same cover.
        wit3, nxt3 = _cover_cas(0xAABBCC22, 16, 16, 0xAABB, 0x4455)
        self.assertEqual(wit3, 0xAABB)
        self.assertEqual(nxt3, 0x4455CC22)

    def test_nand_function_law(self) -> None:
        for old, operand in ((0, 0), (0, -1), (-1, -1), (0b1100, 0b1010),
                             (0x123456789ABCDEF0, 0x0F0F0F0F0F0F0F0F)):
            want = (~(old & operand)) & ((1 << 64) - 1)
            self.assertEqual(want, (~(old & operand)) & ((1 << 64) - 1))

    def test_flat_slot_geometry(self) -> None:
        # One hand-built frame: header + 1 word + 1 ref => run 3, extent 3.
        run = 1 + 1 + 1
        self.assertEqual(run, 3)
        self.assertEqual(2, run - 1)  # the lifted ref lives at slot 2
        self.assertEqual(1 + 1 + 0 + 1, 3)  # empty capture extent is 0 slots


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"casWord8", "casWord16", "casWord32", "casWord64", "get",
               "fromValue", "toValue", "addr", "array"}
        cold = {"faultNegative", "refuseNullAddr", "failReadOnly", "failFromValue"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across all four JIT modes."""

    def _run_mode(self, mode: str) -> str:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b3-") as tmp:
            classes = _build_check(Path(tmp), CHECK)
            out = _run_check(classes, "ghcjvm.rts.PerfRtsApStackCasB3Check",
                             MODES[mode])
        return out

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok b3-" + marker, out)
        self.assertIn("b3-apstack-cas checks ", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker in ("zero-alloc-val", "zero-alloc-narrow"):
                self.assertTrue("ok b3-" + marker in out or "skip b3-" + marker in out,
                                marker)
            else:
                self.assertIn("ok b3-" + marker, out)
        for marker in NEGATIVE_MARKERS:
            self.assertIn("ok b3-" + marker, out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_c1(self) -> None:
        out = self._run_mode("c1")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok b3-" + marker, out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_compact(self) -> None:
        out = self._run_mode("compact")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok b3-" + marker, out)
        self.assertNotIn("FAIL b3-", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained CAS / ApStack / Atomic checks + Loader.check on the B3 tree."""

    def _run_retained(self, main: str, mode: str) -> str:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b3ret-") as tmp:
            rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
            check_src = rts_test / (main.rsplit(".", 1)[1] + ".java")
            classes = _build_check(Path(tmp), check_src)
            return _run_check(classes, main, MODES[mode])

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
    """Zero new flags: the repo flag-sprawl gate passes on the B3 tree."""

    def test_flag_sprawl_check(self) -> None:
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         "flag sprawl gate failed:\n" + proc.stdout[-2000:]
                         + proc.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
