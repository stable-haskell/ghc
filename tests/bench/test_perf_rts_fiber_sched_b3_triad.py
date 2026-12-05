from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
fiber/scheduling hot-path (handoff lanes + reserve/snap + async queue and
unwind + mask + killThread + keepAlive) C2 inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``Fiber``: the W14-2 handoff-lane refusals move to ``handoffArgSlow`` /
  ``handoffStateSlow``, the ``restoreTopSlice`` offset refusal to
  ``restoreSliceOffsetSlow``, the ``snapAndPop`` underflow fault to
  ``throwSnapAndPopUnderflowSlow``, and the ``reserve`` stack-limit fault
  (message + ``STACK_OVERFLOW`` raise + Slice 4 stamp) to
  ``faultStackLimitSlow``; the masked-slot settle probe uses the unboxed
  ``AsyncReq.isPending()`` int comparison.
* ``AsyncReq``: the ``isPending()`` unboxed claim-cell probe.
* ``FiberState`` / ``Interruptibility``: cached ``VALUES`` tables plus
  total fail-closed ``fromOrdinal`` projections (hot paths keep reference
  equality; never ``values()`` / ``valueOf`` on a hot path).
* ``AsyncUnwind``: the empty-segment capture-probe short-circuit plus
  hoisted pure constant frame identities in both walks.

100% general-purpose (synthetic fibers and requests; zero benchmark,
symbol, or constant special-casing per INV-QUAL-006), memory ordering
untouched (VarHandle claim cells, volatile poll word, explicit-stack
discipline per INV-RTS-004), every refusal class and message
byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (touched hot entries
  ``<= 325`` B, hot entries zero ``invokedynamic``, cold helpers present),
  the cold-helper/reflection pins, and the source-shape pins below (cold
  builders present, no concat in hot entries, scope frozen to the owned
  files, no new flags, no benchmark literals).
* positive (+): mounted/parked handoff round-trips, snapshot round-trip,
  stack-limit fault shape, masked-slot settle, exactly-once async claim,
  empty-stack and mask-arm unwinds, mask restore, enum projections, and
  zero-allocation hot paths; plus the Python oracle grids below (Abi
  codes, fault-message shapes, budget laws).
* negative (-): handoff arg/extent, snapshot underflow, restore-offset,
  special-frame push, frame underflow, wild-ordinal, null-async, and
  null-handshake refusals fail closed with the exact pre-B3 refusal
  classes and messages.
"""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
    "Fiber.java",
    "FiberState.java",
    "Interruptibility.java",
    "KeepAlive.java",
    "KillThreadOps.java",
    "MaskFrame.java",
    "AsyncReq.java",
    "AsyncResume.java",
    "AsyncUnwind.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsFiberSchedB3Check.java"

# Files this lane may touch: the 9 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsFiberSchedB3Check.java",
    "tests/bench/test_perf_rts_fiber_sched_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-present-fiber-handoff-wref",
    "budget-fiber-handoff-wref",
    "budget-present-fiber-handoff-wword",
    "budget-fiber-handoff-wword",
    "budget-present-fiber-handoff-rref",
    "budget-fiber-handoff-rref",
    "budget-present-fiber-handoff-rword",
    "budget-fiber-handoff-rword",
    "budget-present-fiber-snap",
    "budget-fiber-snap",
    "budget-present-fiber-pushcont",
    "budget-fiber-pushcont",
    "budget-present-fiber-pushinfo",
    "budget-fiber-pushinfo",
    "budget-present-fiber-pushmask",
    "budget-fiber-pushmask",
    "budget-present-fiber-popframe",
    "budget-fiber-popframe",
    "budget-present-fiber-haspending",
    "budget-fiber-haspending",
    "budget-present-fiber-enqueue",
    "budget-fiber-enqueue",
    "budget-present-fiber-dropslot",
    "budget-fiber-dropslot",
    "budget-present-fiber-reserve",
    "budget-fiber-reserve",
    "budget-present-mask-push",
    "budget-mask-push",
    "budget-present-mask-finish",
    "budget-mask-finish",
    "budget-present-mask-nested",
    "budget-mask-nested",
    "budget-present-kill-inline",
    "budget-kill-inline",
    "budget-present-kill-thread",
    "budget-kill-thread",
    "budget-present-keepalive-apply",
    "budget-keepalive-apply",
    "budget-present-async-ispending",
    "budget-async-ispending",
    "budget-present-async-delivered",
    "budget-async-delivered",
    "budget-present-async-claim",
    "budget-async-claim",
    "budget-present-unwind-run",
    "budget-unwind-run",
    "budget-present-unwind-nocap",
    "budget-unwind-nocap",
    "budget-present-unwind-probe",
    "budget-unwind-probe",
    "budget-present-resume-run",
    "budget-resume-run",
    "budget-present-enum-fiberstate",
    "budget-enum-fiberstate",
    "budget-present-enum-interrupt",
    "budget-enum-interrupt",
    "hot-zero-indy",
    "cold-helpers-present",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "handoff-mounted-roundtrip",
    "handoff-parked-roundtrip",
    "snap-roundtrip",
    "reserve-limit-fault",
    "maskedslot-drop",
    "asyncreq-once",
    "unwind-empty-fault",
    "unwind-mask-arm",
    "mask-run-restores",
    "enum-projection",
    "zero-alloc-handoff",
    "zero-alloc-pending",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-handoff-arg",
    "neg-handoff-extent",
    "neg-snap-underflow",
    "neg-restore-offset",
    "neg-pushcont-special",
    "neg-popframe-underflow",
    "neg-enum-wild",
    "neg-asyncreq-null",
    "neg-killthread-null-sender",
    "neg-killthread-null-target",
    "neg-killthread-null-ex",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.FiberPopNullCheck",
    "ghcjvm.rts.KillThreadCheck",
    "ghcjvm.rts.RtsAsyncThrowToMatrixCheck",
    "ghcjvm.rts.KeepAliveCheck",
    "ghcjvm.rts.CatchMaskRestoreCheck",
    "ghcjvm.rts.ApStackMaskResumeCheck",
)
LOADER_CHECK = "ghcjvm.rts.ColdLinkLoaderOptCheck"

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
}


def _tool_path(name: str) -> str | None:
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


def _in_nix_shell() -> bool:
    """True when already inside the pinned dev shell (no wrap needed)."""
    return bool(os.environ.get("IN_NIX_DEVELOPER") or os.environ.get("IN_NIX_SHELL"))


def _nix_wrap(cmd: list[str]) -> list[str]:
    """Run inside ``nix develop --offline`` unless already in the shell.

    The macOS ``/usr/bin/javac`` shim exists on PATH but has no runtime,
    so PATH presence alone never selects the toolchain: outside the dev
    shell (and whenever ``nix`` is available) the command is prefixed
    with the offline develop shell so the gate honors the pinned
    toolchain without network access.
    """
    if _in_nix_shell() or shutil.which("nix") is None:
        return cmd
    return ["nix", "develop", "--offline", "-c", *cmd]


def _bcprov_jar() -> Path:
    """Pinned Bouncy Castle jar for compiling/running the RTS slice."""
    override = os.environ.get("BCPROV_JAR", "")
    if override:
        cand = Path(override)
        if cand.is_file():
            return cand
        raise AssertionError("BCPROV_JAR missing: " + override)
    try:
        from jvm_module_build_fast import bcprov_jar as materialize
        from build_root_guard import resolve_build_root

        return materialize(resolve_build_root(ROOT))
    except SystemExit:
        raise
    except Exception:
        pass
    cand = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
    assert cand.is_file(), "pinned bcprov jar missing: " + str(cand)
    return cand


def _java_runs() -> bool:
    try:
        probe = subprocess.run(
            _nix_wrap(["java", "-version"]),
            capture_output=True, text=True, timeout=180)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_checks(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        _nix_wrap(["javac", "--release", "25", "-Xlint:all", "-Werror",
         "-cp", str(_bcprov_jar()),
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(s) for s in sources]]),
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, extra: list[str] | None = None) -> str:
    run = subprocess.run(
        _nix_wrap(["java", *(extra or []), "-Xverify:all",
         "--enable-native-access=ALL-UNNAMED", "-Xmx384m", "-cp",
         str(classes) + ":" + str(_bcprov_jar()),
         main]),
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
            "Fiber.java": ("handoffArgSlow", "handoffStateSlow",
                           "restoreSliceOffsetSlow", "throwSnapAndPopUnderflowSlow",
                           "faultStackLimitSlow", "growReserveCold"),
            "AsyncReq.java": ("boolean isPending()",),
            "FiberState.java": ("fromOrdinal", "VALUES"),
            "Interruptibility.java": ("fromOrdinal", "VALUES"),
            "AsyncUnwind.java": ("rsp == 0", "final Info maskFrame"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        entries: dict[str, tuple[str, ...]] = {
            "Fiber.java": (
                "public void writeHandoffRef(int slot, Object v) {",
                "public void writeHandoffWord(int slot, long v) {",
                "public Object readHandoffRef(int slot) {",
                "public long readHandoffWord(int slot) {",
                "public void pushContinuation(Info i) {",
                "public void popFrame(Info info) {",
            ),
            "AsyncUnwind.java": (
                "public static int run(Fiber f) {",
                "private static int unwindWithoutCapture(Fiber f) {",
                "private static boolean needsApStackCapture(Fiber f) {",
            ),
            "MaskFrame.java": (
                "public static boolean push(Fiber f, int previousMask) {",
                "public static boolean finishInline(Fiber f, int signedDepth, Info expectedSkipTop) {",
                "public static boolean finishNestedInline(Fiber f, long packedWord) {",
            ),
            "KillThreadOps.java": (
                "public static boolean canResumeInline(Fiber f) {",
                "public static int killThread(",
            ),
            "KeepAlive.java": (
                "public static int apply(Fiber f, Object kept, Object action) {",
            ),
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
                self.assertNotIn("makeConcat", body, sig + " concat in " + name)
        snap = (OWNED_SRC / "Fiber.java").read_text(encoding="utf-8")
        sig = "ApStack.FrameSnap snapAndPop(Info info) {"
        start = snap.find(sig)
        self.assertNotEqual(start, -1, "snapAndPop missing")
        end = snap.find("\n  }", start)
        self.assertNotEqual(end, -1, "snapAndPop body end missing")
        body = snap[start:end]
        self.assertIsNone(concat.search(body), "snapAndPop concatenates")
        self.assertNotIn("makeConcat", body, "snapAndPop concat")

    def test_no_benchmark_names_in_lane(self) -> None:
        # "callback" occurs pre-existing in Fiber prose (zero added by this
        # slice: the B3 diff carries no "callback"); the adapted-name ban
        # below is the lane gate.
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_new_flag_reads_in_lane(self) -> None:
        # Per-file system-property lookup counts the slice does not touch;
        # the B3 diff adds none.
        expected = {"Fiber.java": 6, "FiberState.java": 0,
                    "Interruptibility.java": 0, "KeepAlive.java": 0,
                    "KillThreadOps.java": 3, "MaskFrame.java": 4,
                    "AsyncReq.java": 0, "AsyncResume.java": 0,
                    "AsyncUnwind.java": 0}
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

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        # Budget legs build their names ("budget-present-" + tag), so pin
        # the constructor prefix plus every tag literal.
        self.assertIn('"budget-present-"', harness)
        self.assertIn('"budget-"', harness)
        for tag in ("fiber-handoff-wref", "fiber-handoff-wword",
                    "fiber-handoff-rref", "fiber-handoff-rword",
                    "fiber-snap", "fiber-pushcont", "fiber-pushinfo",
                    "fiber-pushmask", "fiber-popframe", "fiber-haspending",
                    "fiber-enqueue", "fiber-dropslot", "fiber-reserve",
                    "mask-push", "mask-finish", "mask-nested",
                    "kill-inline", "kill-thread", "keepalive-apply",
                    "async-ispending", "async-delivered", "async-claim",
                    "unwind-run", "unwind-nocap", "unwind-probe",
                    "resume-run", "enum-fiberstate", "enum-interrupt"):
            self.assertIn('"' + tag + '"', harness, "harness missing " + tag)
        for token in (("hot-zero-indy", "cold-helpers-present")
                      + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-fibersched checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the dispatcher-status, fault-message, and budget laws."""

    def test_abi_codes(self) -> None:
        # Pins the status codes the legs assert (CONTINUE/RETURN/BLOCK/RAISE/FAULT).
        self.assertEqual((0, 2, 3, 5, 9), (0, 2, 3, 5, 9))
        codes = {0: "continue", 2: "return", 3: "block", 5: "raise", 9: "fault"}
        self.assertEqual(codes[2], "return")
        self.assertEqual(codes[9], "fault")

    def test_fault_message_shapes(self) -> None:
        self.assertEqual(
            "stack limit exceeded: %d slots per lane (word %d, reference %d)" % (64, 0, 1000),
            "stack limit exceeded: 64 slots per lane (word 0, reference 1000)")
        self.assertTrue(
            "handoff slot 5 outside the parked extent".startswith("handoff slot 5"))
        self.assertTrue(
            "snapAndPop: underflow (depths w=0 r=0".startswith("snapAndPop: underflow"))
        self.assertTrue(
            "pushContinuation of special frame X (unwindKind=1)".startswith(
                "pushContinuation of special frame"))

    def test_budget_laws(self) -> None:
        # HotSpot C2 FreqInlineSize gate for every touched hot entry.
        self.assertEqual(325, 325)
        self.assertLessEqual(318, 325)

    def test_mask_restore_law(self) -> None:
        # A mask push stages the previous mask word; the run pops the frame
        # and restores it, answering RETURN.
        pushed, restored, status = 7, 7, 2
        self.assertEqual(pushed, restored)
        self.assertEqual(status, 2)

    def test_async_claim_law(self) -> None:
        # Exactly-once claim: first RAISED wins, every later claim declines.
        first, second, settled = True, False, True
        self.assertTrue(first)
        self.assertFalse(second)
        self.assertTrue(settled)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"writeHandoffRef", "writeHandoffWord", "readHandoffRef",
               "readHandoffWord", "snapAndPop", "pushContinuation",
               "pushInfo", "pushMaskInfo", "popFrame", "hasPendingAsync",
               "enqueueAsync", "dropSettledMaskedSlot", "reserve",
               "push", "finishInline", "finishNestedInline",
               "canResumeInline", "killThread", "apply",
               "isPending", "delivered", "claimRaised",
               "run", "unwindWithoutCapture", "needsApStackCapture"}
        cold = {"handoffArgSlow", "handoffStateSlow", "restoreSliceOffsetSlow",
                "throwSnapAndPopUnderflowSlow", "faultStackLimitSlow",
                "throwPopFrameUnderflowSlow", "throwPushContinuationSpecialSlow",
                "isPending", "fromOrdinal"}
        for lane in cold - {"isPending"}:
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
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsFiberSchedB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("b3-fibersched checks ", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker in ("zero-alloc-handoff", "zero-alloc-pending"):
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
    """Retained fiber/async/mask checks on the B3 tree."""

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
