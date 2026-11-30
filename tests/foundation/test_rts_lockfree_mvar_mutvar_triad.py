# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the RTS lock-free/store, MVar wake, MutVar PAP fixes.

Covers the three strict-check failures from the sweep that motivated this
slot (Wave13 ``b2`` acked-write loss, P2 ``inbox-quiet`` fallback +
``dispatch got=null``, MutVarAtomicCheck PAP undersaturation legs):

* ByteArray lock-free stores: every scalar/bulk fast store skipped the
  striped epoch on the zero-volatile (``words[]`` RMW) and zero-fence lanes.
  A store checked before a concurrent ``pin()``/``shrink()`` could land
  after the pin-copy/shrink-zero (lost update, tail resurrection), and
  concurrent same-word ``words[]`` read-modify-writes tore each other (B2
  acked-write loss). Fix: all store lanes delegate to the enrolled
  epoch + exact-width segment lane (``write*Slow`` / ``setRangeSlow`` /
  enrolled ``tryCopyFast``); lifecycle ops already invalidate and drain the
  epoch first. Single-threaded verdicts are unchanged (same gate order,
  bounds, frozen/lifted precedence in the ``*Slow`` tails). Reads keep the
  zero-fence lanes (loads cannot corrupt).
* MVar wake bypass: ``Scheduler.postHandoffWakeLocked`` gated the
  zero-allocation bypass on observability modes (``!recordTrace`` and
  ``fastRuntimeAtInit || isFastRuntime()``) instead of safety only, so every
  traced-harness (default, non-fastRuntime) wake took the allocating inbox
  fallback: the miniature-dispatcher twins saw a non-empty inbox and an
  off-queue waiter on the hot path. Fix: safety-only gate (single cap,
  owning carrier, live dispatch, empty inbox, no migration, BLOCKED with
  matching token); the bypass emits the identical
  ``post MessageHandOffComplete`` line when ``recordTrace`` holds, so traced
  harnesses observe the same event with zero allocation.
* MutVar PAP undersaturation: the two undersaturation legs asserted the
  array-backed sharing accessors (``arrayWordsOrNull``/``arrayRefsOrNull``),
  but flat-preserving adopt (Wave 26A) keeps lane-only extensions in flat
  shapes whose array accessors are the shared EMPTY singletons by contract.
  The results were semantically perfect (arityLeft 1, one captured ref
  identical to old); only the representation-specific view was stale. Fix:
  assert through the lane seams (``wordCount``/``refCount``/``refAt``), which
  verify the same content under flat and array-backed shapes alike.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix shape fails here -- the unenrolled store
  lanes are gone from ``ByteArray`` (write-only gates absent, ``*Slow``
  delegation present), the bypass gate is safety-only with the traced bypass
  line, and the undersaturation legs use the lane seams; the committed Java
  checks fail on pre-fix code and pass here.
* positive (+): valid general, boundary, and real-corpus inputs pass end to
  end -- Wave13 B2/B3/B4 transition stress, disjoint lanes, sub-word
  clobber, and both registered-carrier lifecycle races; P2 ping-pong/ring
  twins with exact ``seed + 2 * rounds`` / ``seed + hops`` finals, waiter
  census steady, FIFO order; MutVar install-shape/selector/``modify_`` legs
  in default (flat) and ``flatPap=false`` (array-backed) modes; Wave10
  unchanged in both runtime modes.
* negative (-): invalid and adverse inputs refuse deterministically --
  shrink-tail OOB discipline inside B3 (any early OOB fails the run),
  P2 empty-take/full-put misses, cancel/double-cancel, stale-token no-op,
  async ``throwTo`` exactly-once delivery, and MutVar install-runs-no-user-code
  plus second-modify2 never forcing the first function.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BYTEARRAY = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArray.java"
SCHED = ROOT / "jvm/rts/src/ghcjvm/rts/Scheduler.java"
MUTVAR = ROOT / "jvm/rts/src/ghcjvm/rts/MutVar.java"
MUTVAR_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MutVarAtomicCheck.java"
MVAR_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MVarCheck.java"
WAVE13 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave13ByteArrayLockFreeCheck.java"
P2CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2MVarThreadRingCheck.java"
WAVE10 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave10MVarFastPathCheck.java"

# Benchmark ids that must never shape the touched RTS code.
FORBIDDEN_BENCH_TOKENS = (
    "mvar-pingpong",
    "thread-ring",
    "threadring",
    "pingpong",
    "ping-pong",
)

# Pre-fix store-lane gates: write-only (reads never carry `!frozen`), so
# their absence proves every fast store enrolls via the *Slow epoch lane.
ABSENT_STORE_GATES = (
    "if (!frozen && HEAP_WORDS_LE && unpinnedBirthFast())",
    "if (!frozen && HEAP_WORDS_LE && singleCapWords())",
    "if (!frozen && zeroFence())",
)

# Post-fix delegation markers (one per repaired store entry).
PRESENT_STORE_DELEGATIONS = (
    "writeInt8Slow(i, v);",
    "writeInt16Slow(i, v);",
    "writeInt32Slow(i, v);",
    "writeInt64Slow(i, v);",
    "writeFloatSlow(i, v);",
    "writeDoubleSlow(i, v);",
    "setRangeSlow(offset, len, value);",
)

# Wave13 positive legs (exact-value / zero-loss evidence).
WAVE13_POSITIVE = (
    "ok b2 1000 transition runs acked-preserved",
    "ok b3 1000 transition runs tail-conserved",
    "ok b4 300 transition runs cover-coherent",
    "ok disjoint fast lanes clean",
    "ok disjoint sub-word byte 0 exact",
    "ok disjoint sub-word bytes 1..15 exact",
    "ok registered-carrier pin race: 300 rounds zero lost updates",
    "ok registered-carrier shrink race: 100 rounds zero loss, zero resurrection",
    "wave13-bytearray-lockfree 38",
)

# P2 positive legs (exact finals + steady census).
P2_POSITIVE = (
    "ok p2:pong-seed3-put-final",
    "ok p2:pong-seed11-put-final",
    "ok p2:ring-seed5-put-final",
    "ok p2:ring-seed17-put-final",
    "ok p2:alloc-steady",
    "ok p2:no-overflow-deque",
    "p2-mvar-thread-ring-cases ok",
)

# P2 negative legs (refusal / adverse inputs).
P2_NEGATIVE = (
    "ok p2:neg-tryTake-empty",
    "ok p2:neg-tryPutDirect-full",
    "ok p2:neg-cancel",
    "ok p2:neg-double-cancel",
    "ok p2:neg-stale-noop",
    "ok p2:throwto-delivered",
)

# MutVar positive legs (install shape + selectors + modify_).
MUTVAR_POSITIVE = (
    "ok modify2: CAS installs an unevaluated selector over the SAME z object",
    "ok selector/R2: cell forces to field 0 (I# 11)",
    "ok selector/R1: cell forces to field 0 (I# 11)",
    "ok modify_: forcing z applies the function (I# 11)",
    "ok thunk-function: forcing to a 2-argument PAP then applying old returns a 1-argument PAP",
    "ok function-value: _# application returns an under-saturated PAP",
    "mutvar-atomic-cases 26",
)

# MutVar negative legs (never-forced / never-executed discipline).
MUTVAR_NEGATIVE = (
    "ok raising: install runs no user code",
    "ok raise-share: forcing the selector re-raises the SAME payload without re-running",
    "ok second-modify2: first update's function never executed",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc prose may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class TriadFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        for path in (BYTEARRAY, SCHED, MUTVAR, MUTVAR_CHECK, WAVE13,
                     P2CHECK, WAVE10, MVAR_CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing(self) -> None:
        for path in (BYTEARRAY, SCHED, MUTVAR, MUTVAR_CHECK):
            code = _code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_regression_store_lanes_enrolled(self) -> None:
        """Pre-fix unenrolled store gates are gone; *Slow delegation present."""
        src = BYTEARRAY.read_text(encoding="utf-8")
        for gate in ABSENT_STORE_GATES:
            self.assertNotIn(gate, src,
                             "unenrolled store lane survives: " + gate)
        for delegation in PRESENT_STORE_DELEGATIONS:
            self.assertIn(delegation, src,
                          "enrolled store delegation missing: " + delegation)

    def test_regression_bypass_gate_safety_only(self) -> None:
        """The wake bypass no longer depends on observability modes."""
        src = _code_without_comments(SCHED.read_text(encoding="utf-8"))
        start = src.index(
            "void postHandoffWakeLocked(Fiber fiber, Object token) {")
        end = src.index("boolean tryDirectWakeLocked", start)
        body = src[start:end]
        self.assertNotIn("!recordTrace", body,
                         "bypass still gated on tracing mode")
        self.assertNotIn("fastRuntimeAtInit || isFastRuntime()", body,
                         "bypass still gated on fast-runtime mode")
        self.assertEqual(
            body.count("post \" + MessageHandOffComplete.class.getSimpleName()"),
            2,
            "bypass and fallback must emit the identical traced post line")

    def test_regression_mutvar_lane_seams(self) -> None:
        """Undersaturation legs hold under flat and array-backed shapes."""
        src = MUTVAR_CHECK.read_text(encoding="utf-8")
        self.assertEqual(
            src.count("p.refCount() == 1 && p.refAt(0) == ten"), 2,
            "both undersaturation legs must assert through the lane seams")
        self.assertNotIn("p.arrayRefsOrNull().length == 1", src,
                         "stale array-backed-only assertion survives")

    def test_jmm_ordering_preserved(self) -> None:
        """INV-RTS-004: lifecycle drain and wake safety legs are intact."""
        src = BYTEARRAY.read_text(encoding="utf-8")
        for token in ("awaitFastQuiescence()", "invalidateNoPinOrShrink()",
                      "EPOCH.getAndIncrement(slot)"):
            self.assertIn(token, src, "ordering mechanism lost: " + token)
        sched = SCHED.read_text(encoding="utf-8")
        for token in ("c.carrierOpaque() == Thread.currentThread()",
                      "fiber.waitToken == token",
                      "pendingMigrationCount == 0"):
            self.assertIn(token, sched, "wake safety leg lost: " + token)


def _products() -> str:
    """Classpath over the repo's built RTS + compiler products."""
    mods = ("rts", "rts-test", "compiler")
    missing = [m for m in mods if not (ROOT / ".build" / "jvm" / m).is_dir()]
    if missing:
        raise unittest.SkipTest(
            "built classes unavailable (.build/jvm/%s); build the RTS first"
            % ", ".join(missing))
    return ":".join(str(ROOT / ".build" / "jvm" / m) for m in mods)


_CACHE: dict = {}


def _run(main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    key = (main, extra_props)
    if key not in _CACHE:
        cmd = [shutil.which("java"), "--enable-native-access=ALL-UNNAMED",
               "-Xverify:all", "-Xmx1g", "-XX:ActiveProcessorCount=4",
               *extra_props, "-cp", _products(), main]
        _CACHE[key] = subprocess.run(
            cmd, cwd=str(ROOT), capture_output=True, text=True, timeout=590)
    return _CACHE[key]


class JavaTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        # Fail fast when the products are missing instead of per-test skips.
        _products()

    @staticmethod
    def _assert_clean(proc: subprocess.CompletedProcess, where: str) -> str:
        self_out = proc.stdout
        assert proc.returncode == 0, \
            "%s failed:\n%s\n%s" % (where, proc.stderr[-4000:], self_out[-4000:])
        assert "FAIL " not in self_out, \
            "%s leg failed:\n%s" % (where, self_out[-4000:])
        return self_out

    def test_regression_wave13_lockfree(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.Wave13ByteArrayLockFreeCheck"),
            "wave13")
        for marker in WAVE13_POSITIVE:
            self.assertIn(marker, out, "missing wave13 marker: " + marker)

    def test_regression_p2_thread_ring(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.P2MVarThreadRingCheck"), "p2")
        for marker in P2_POSITIVE:
            self.assertIn(marker, out, "missing p2 marker: " + marker)
        tally = re.search(r"^ok p2:quiet-steps (\d+)$", out, re.MULTILINE)
        self.assertIsNotNone(tally, "missing p2 quiet-steps tally")
        self.assertGreaterEqual(int(tally.group(1)), 6000,
                                "pump executed too few hot steps")

    def test_regression_mutvar_atomic(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.MutVarAtomicCheck"), "mutvar")
        for marker in MUTVAR_POSITIVE:
            self.assertIn(marker, out, "missing mutvar marker: " + marker)

    def test_positive_wave10_no_regression(self) -> None:
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            out = self._assert_clean(
                _run("ghcjvm.rts.Wave10MVarFastPathCheck", props),
                "wave10 %s" % (props,))
            self.assertIn("Wave10MVarFastPathCheck PASS", out,
                          "missing wave10 PASS")

    def test_positive_p2_fast_runtime(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.P2MVarThreadRingCheck",
                 ("-Dghcjvm.fastRuntime=true",)), "p2-fast")
        for marker in P2_POSITIVE:
            self.assertIn(marker, out, "missing p2-fast marker: " + marker)

    def test_positive_mutvar_array_backed(self) -> None:
        """Lane-seam assertions hold with flat disabled (array-backed N)."""
        out = self._assert_clean(
            _run("ghcjvm.rts.MutVarAtomicCheck",
                 ("-Dghcjvm.rts.flatPap=false",)), "mutvar-flat-off")
        self.assertIn("mutvar-atomic-cases 26", out,
                      "missing mutvar flat-off tally")

    def test_negative_p2_refusals(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.P2MVarThreadRingCheck"),
            "p2-negative")
        for marker in P2_NEGATIVE:
            self.assertIn(marker, out, "missing p2 negative: " + marker)

    def test_negative_mutvar_never_forced(self) -> None:
        out = self._assert_clean(
            _run("ghcjvm.rts.MutVarAtomicCheck"),
            "mutvar-negative")
        for marker in MUTVAR_NEGATIVE:
            self.assertIn(marker, out, "missing mutvar negative: " + marker)


if __name__ == "__main__":
    unittest.main()
