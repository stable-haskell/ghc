# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for SLICE G: masked throwTo fast slot + carrier recycling.

General-purpose RTS allocation/lock churn repairs on real ``mask`` /
``forkIO`` / ``restore`` / ``throwTo`` workloads (INV-QUAL-006, INV-RTS-002,
INV-HEAP-002, zero benchmark names, symbol strings, or special-casing):

* ``Fiber.maskedSlot``: single inline pending-``throwTo`` slot for a
  same-capability mask-hidden target with zero queued or deferred requests.
  The owner installs the prepared ``AsyncReq`` with no ``ArrayDeque``, no
  ``ConcurrentHashMap`` map entry, and no ``OwnerActivity`` open/close; the
  sender parks on the ordinary owner-side ``ThrowToBlocker``. A second
  sender escalates to the exact slow path (newer deque entries drain before
  the older slot: native LIFO). Unmask delivery, death drain, snapshot,
  poll-word, cancel/revoke, and cross-capability fallback are untouched.
* Capability-local ``CarrierPool``: bounded pool of scrubbed DONE ``Fiber``
  shells. ``forkConfigured`` checks a shell out (fresh ``allocId`` + fresh
  canonical ``ThreadId`` holder, registry/census membership preserved) and
  the DONE death arms check quiescent shells back in. Check-in is
  fail-closed (scheduled, DONE, drained, unblocked, unbound,
  memo-consistent, released banks, pool space); anything else drops for GC.

INV-QUAL-007 triad mapping (all legs live in this module plus the check):

* regression: source-shape pins (slot field + Note, queue helpers, poll
  legs, fast-path gates, pool + scrub + hooks, id/holder freshness) and the
  no-special-casing scan.
* positive (+): masked hit takes the slot with zero deque/map allocation and
  parks the sender; FIFO escalation (slot oldest, deque newest); unmask
  delivers the slot; target death frees a slotted sender; escaped ThreadId
  stays self-consistent while a recycled shell serves a fresh holder;
  before/after cycle timing is reported in both modes with identical
  ok-sets (default mode is the pre-change oracle: the fast path is gated on
  fast runtime, so default behavior is bit-for-bit unchanged).
* negative (-): double release refused; live/waiting/queued fibers refused;
  corrupt mask/args fail closed with no pool or snapshot drift; sender
  cancel while parked on the slot unlinks cleanly and the stale exception
  never delivers; the check rejects CLI args.
"""
from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
CHECK = RTS_TEST / "ghcjvm/rts/SliceGThrowToRecycleCheck.java"

FIBER = RTS_SRC / "ghcjvm/rts/Fiber.java"
SCHEDULER = RTS_SRC / "ghcjvm/rts/Scheduler.java"
CAPABILITY = RTS_SRC / "ghcjvm/rts/Capability.java"
THREADID = RTS_SRC / "ghcjvm/rts/ThreadId.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_check(tmp: Path) -> Path:
    """Strict-javac the Slice G check against RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(RTS_SRC) + os.pathsep + str(RTS_TEST),
         str(CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, fast: bool,
         args: list[str] | None = None) -> subprocess.CompletedProcess:
    cmd = ["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders", "--enable-native-access=ALL-UNNAMED"]
    if fast:
        cmd.append("-Dghcjvm.fastRuntime=true")
    cmd += ["-cp", str(classes), main]
    cmd += args or []
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _metrics(out: str) -> dict[str, float | str]:
    vals: dict[str, float | str] = {}
    for line in out.splitlines():
        m = re.match(r"metric (\S+)=(\S.*)", line.strip())
        if m:
            raw = m.group(2).strip()
            try:
                vals[m.group(1)] = float(raw)
            except ValueError:
                vals[m.group(1)] = raw
    return vals


def _ok_lines(out: str) -> set[str]:
    return {ln.strip() for ln in out.splitlines() if ln.strip().startswith("ok ")}


def _method_region(src: str, start: str, end: str) -> str:
    i = src.index(start)
    j = src.index(end, i)
    return src[i:j]


FORBIDDEN_TOKENS = (
    "exception-catch-unwind",
    "cancel-O0",
    "nofib",
    "NoFib",
    "shootout",
    "binary-trees",
)


class ToolchainReportTests(unittest.TestCase):
    def test_toolchain_report(self) -> None:
        self.assertTrue(_java_runs(), msg="java+javac are required")
        self.assertTrue(CHECK.is_file(), msg="missing SliceG check")
        for path in (FIBER, SCHEDULER, CAPABILITY, THREADID):
            self.assertTrue(path.is_file(), msg=f"missing {path}")
        digest = hashlib.sha256(CHECK.read_bytes()).hexdigest()
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        print("sliceg sha256: " + digest)


class CheckCache:
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    default: subprocess.CompletedProcess | None = None
    fast: subprocess.CompletedProcess | None = None

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls._ready:
            return
        assert _java_runs(), "java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="slice-g-throwto-recycle-")
        cls._tmpdirs.append(tmpdir)
        classes = _build_check(Path(tmpdir.name))
        default = _run(classes, "ghcjvm.rts.SliceGThrowToRecycleCheck", False)
        assert default.returncode == 0, ("SliceG default failed:\n"
                                        + (default.stdout or "")[-3000:])
        fast = _run(classes, "ghcjvm.rts.SliceGThrowToRecycleCheck", True)
        assert fast.returncode == 0, ("SliceG fast failed:\n"
                                     + (fast.stdout or "")[-3000:])
        cls.classes = classes
        cls.default = default
        cls.fast = fast
        cls._ready = True


class RegressionTests(unittest.TestCase):
    """Regression: the Slice G repair sites are present and general."""

    @classmethod
    def setUpClass(cls) -> None:
        CheckCache.ensure(cls)

    def test_masked_slot_shape(self) -> None:
        fiber = FIBER.read_text()
        for token in ("Note [Slice G masked throwTo slot]",
                      "AsyncReq maskedSlot;",
                      "dropSettledMaskedSlot()",
                      "resetForCarrierReuse()",
                      "isQuiescentForCarrierReuse()",
                      "mountPooledBanks(",
                      "inCarrierPool"):
            self.assertIn(token, fiber, msg=f"missing {token}")
        has = _method_region(fiber, "boolean hasPendingAsync()",
                             "int pendingAsyncCount()")
        self.assertIn("maskedSlot != null", has, msg="slot invisible to gate")
        poll = _method_region(fiber, "AsyncReq pollAsync()",
                              "List<AsyncReq> pendingAsyncSnapshot()")
        self.assertIn("maskedSlot", poll, msg="poll ignores slot")
        self.assertLess(poll.index("pollFirst"), poll.index("maskedSlot"),
                        msg="slot must drain after the deque (LIFO)")
        snap = _method_region(fiber, "List<AsyncReq> pendingAsyncSnapshot()",
                              "java.util.List<AsyncReq> drainPendingAsync()")
        self.assertIn("maskedSlot", snap)
        self.assertIn("pendingAsyncCount()", snap, msg="snapshot must size off count")
        self.assertIn("maskedSlot = null;", fiber, msg="drain must scrub slot")
        queued = _method_region(fiber, "private boolean hasQueuedAsync()",
                                "private boolean unmountedInboxPending")
        self.assertIn("maskedSlot != null", queued, msg="poll word ignores slot")

    def test_fast_path_gates(self) -> None:
        sched = SCHEDULER.read_text()
        for token in ("tryMaskedFastThrowToLocked",
                      "Slice G masked-target single-slot fast path",
                      "in {@link Fiber}",
                      "target.dropSettledMaskedSlot()",
                      "target.maskedSlot = req;",
                      "ThrowToBlocker fb = tryMaskedFastThrowToLocked",
                      "maybeRecycleCarrier(f);",
                      "recycledCarrier",
                      "carrierReuseCountForTest",
                      "void maybeRecycleCarrier(Fiber f)"):
            self.assertIn(token, sched, msg=f"missing {token}")
        gate = _method_region(sched, "private ThrowToBlocker tryMaskedFastThrowToLocked(",
                              "private String selfThrow")
        for token in ("!onOwner", "recordTrace", "pendingMigrationCount != 0",
                      "h != c.async", "sender.blockedOn != null",
                      "target.deliveringAsync", "target.raised != null",
                      "target.deferredAsync != null",
                      "!AsyncHarness.isFastRuntime()",
                      "AsyncHarness.maskAllows(target)",
                      "target.hasPendingAsync()"):
            self.assertIn(token, gate, msg=f"gate missing {token}")
        # The fast path is mask-hidden-only: maskAllows true must decline.
        self.assertIn("|| AsyncHarness.maskAllows(target)) {", gate)
        # Sender parks through the shared owner-path helper (no bespoke wake).
        self.assertIn("ThrowToBlocker.arrangePark(sender, fastBlocker);", sched)

    def test_carrier_pool_shape(self) -> None:
        cap = CAPABILITY.read_text()
        for token in ("CarrierPool", "carrierPool", "MAX_CARRIERS",
                      "acquireHits", "inCarrierPool = false",
                      "f.inCarrierPool = true"):
            self.assertIn(token, cap, msg=f"missing {token}")
        # Bounded: the pool refuses past its cap instead of growing.
        self.assertIn("size >= MAX_CARRIERS", cap)
        fiber = FIBER.read_text()
        # Scrub pins: every reusable shell drops registers, waits, async,
        # STM residue, limits, CCS, and observability counters.
        for token in ("threadId = null;", "blockedOn = null;",
                      "stmWatchTokens = null;", "currentTxn = null;",
                      "allocLimitEnabled = false;", "currentCcs = CostCentreStack.EMPTY;",
                      "directDepth = 0;", "unwindFastJumps = 0L;",
                      "fault = null;", "deviceErrno = 0;"):
            self.assertIn(token, fiber, msg=f"scrub missing {token}")
        # Fail-closed check-in: DONE-only, drained, unblocked, released banks.
        gate = _method_region(fiber, "boolean isQuiescentForCarrierReuse()",
                              "void mountPooledBanks(")
        for token in ("state != FiberState.DONE", "inCarrierPool",
                      "blockedOn != null", "hasPendingAsync()",
                      "faultMessage()", "currentTxn != null",
                      "osBound || isRootFiber", "ws == null || ws.length != 0"):
            self.assertIn(token, gate, msg=f"check-in missing {token}")

    def test_threadid_contract_untouched(self) -> None:
        tid = THREADID.read_text()
        # The holder contract is unchanged: fiber identity Eq, numeric Ord,
        # sole creation site. Recycling cuts the memo at checkout and
        # re-memoizes with a fresh id (see Fiber.resetForCarrierReuse).
        for token in ("t.fiber == fiber", "Long.compare(id, other.id)",
                      "f.threadId = fresh;"):
            self.assertIn(token, tid, msg=f"missing {token}")
        sched = SCHEDULER.read_text()
        self.assertIn("f.id = allocId();", sched)
        self.assertIn("f.threadId = ThreadId.forFiber(f);", sched)

    def test_no_benchmark_special_casing(self) -> None:
        # Only Slice G additions are scanned (pre-existing file history is
        # untouched): added diff lines of the RTS sources plus the whole of
        # the new check file must carry no benchmark names or symbols.
        diff = subprocess.run(
            ["git", "diff", "--", str(FIBER), str(SCHEDULER), str(CAPABILITY)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(diff.returncode, 0, msg="git diff failed")
        added = "\n".join(
            ln[1:] for ln in (diff.stdout or "").splitlines()
            if ln.startswith("+") and not ln.startswith("+++"))
        self.assertTrue(added.strip(), msg="no Slice G RTS diff found")
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token, added.lower(),
                             msg=f"Slice G diff mentions {token}")
        check_src = CHECK.read_text()
        for token in FORBIDDEN_TOKENS:
            self.assertNotIn(token, check_src.lower(),
                             msg=f"check mentions {token}")
        # No new system properties or CLI flags for this slice.
        self.assertNotIn("getProperty(\"ghcjvm.sliceg", added)
        self.assertNotIn("getProperty(\"ghcjvm.slice-g", added)
        registry = FLAG_REGISTRY.read_text() if FLAG_REGISTRY.is_file() else ""
        self.assertNotIn("sliceg", registry.lower())
        self.assertNotIn("slice-g", registry.lower())
        print("generality: no benchmark tokens, no new flags")

    def test_check_runs_green_both_modes(self) -> None:
        assert CheckCache.default is not None and CheckCache.fast is not None
        for name, proc in (("default", CheckCache.default),
                           ("fast", CheckCache.fast)):
            out = proc.stdout or ""
            self.assertNotIn("FAIL", out, msg=f"{name} had failures")
            self.assertIn("SliceGThrowToRecycleCheck PASS", out, msg=name)
        print("check: green in default and fast modes")


class PositiveTests(unittest.TestCase):
    """Positive (+): slot hit, FIFO escalation, unmask, death, reuse, parity."""

    @classmethod
    def setUpClass(cls) -> None:
        CheckCache.ensure(cls)

    def test_masked_hit_zero_alloc_shape(self) -> None:
        assert CheckCache.default is not None and CheckCache.fast is not None
        fast_out = CheckCache.fast.stdout or ""
        default_out = CheckCache.default.stdout or ""
        self.assertIn("ok sg-hit-blocked", fast_out)
        self.assertIn("ok sg-hit-no-deque", fast_out)
        self.assertIn("ok sg-hit-no-map", fast_out)
        self.assertIn("ok sg-hit-slot-live", fast_out)
        self.assertIn("ok sg-hit-deque", default_out)
        print("hit: fast slot, zero deque/map; default deque, same ack")

    def test_fifo_escalation(self) -> None:
        assert CheckCache.fast is not None
        out = CheckCache.fast.stdout or ""
        for leg in ("ok sg-fifo-ack1", "ok sg-fifo-ack2",
                    "ok sg-fifo-count2", "ok sg-fifo-distinct",
                    "ok sg-fifo-order", "ok sg-fifo-slot-clear"):
            self.assertIn(leg, out, msg=f"missing {leg}")
        print("fifo: slot oldest drains after escalated deque (LIFO)")

    def test_unmask_and_death_release(self) -> None:
        assert CheckCache.fast is not None
        out = CheckCache.fast.stdout or ""
        for leg in ("ok sg-unmask-raise", "ok sg-unmask-slot-empty",
                    "ok sg-unmask-sender-free", "ok sg-death-count0",
                    "ok sg-death-sender-free", "ok sg-death-no-raise"):
            self.assertIn(leg, out, msg=f"missing {leg}")
        print("unmask delivers slot; death frees slotted sender, no raise")

    def test_carrier_reuse_and_tid(self) -> None:
        assert CheckCache.default is not None and CheckCache.fast is not None
        fast_vals = _metrics(CheckCache.fast.stdout or "")
        default_vals = _metrics(CheckCache.default.stdout or "")
        self.assertGreater(float(fast_vals.get("carrier-reuses", 0.0)), 0.0,
                           msg=f"no reuse in fast mode: {fast_vals}")
        self.assertEqual(float(default_vals.get("carrier-reuses", -1.0)), 0.0,
                         msg=f"default mode must not recycle: {default_vals}")
        out = CheckCache.fast.stdout or ""
        for leg in ("ok sg-tid-self", "ok sg-tid-hash", "ok sg-tid-id",
                    "ok sg-tid-fresh-holder", "ok sg-tid-registry-once"):
            self.assertIn(leg, out, msg=f"missing {leg}")
        print(f"reuse: fast carrier-reuses={fast_vals.get('carrier-reuses')} "
              f"(default 0); escaped ThreadId self-consistent, fresh holder")

    def test_default_fast_parity(self) -> None:
        # Default mode is the pre-change oracle: the fast path is gated on
        # fast runtime, so every behavior leg must agree across modes and
        # only the documented shape legs may differ.
        assert CheckCache.default is not None and CheckCache.fast is not None
        default_ok = _ok_lines(CheckCache.default.stdout or "")
        fast_ok = _ok_lines(CheckCache.fast.stdout or "")
        self.assertTrue(default_ok and fast_ok, msg="empty ok-sets")
        expected_default_only = {
            "ok sg-hit-deque",
            "ok sg-hit-map",
            "ok sg-hit-no-slot",
            "ok sg-reuse-default-zero",
            "ok sg-dbl-default-quiet",
            "ok sg-dbl-checkout-quiet",
        }
        expected_fast_only = {
            "ok sg-hit-no-deque",
            "ok sg-hit-no-map",
            "ok sg-hit-slot-live",
            "ok sg-reuse-hit",
            "ok sg-dbl-pooled",
            "ok sg-dbl-refused",
            "ok sg-dbl-checkout-draws",
            "ok sg-cancel-slot-fresh",
            "ok sg-death-released",
        }
        self.assertEqual(default_ok - fast_ok, expected_default_only,
                         msg="unexpected default-only legs")
        self.assertEqual(fast_ok - default_ok, expected_fast_only,
                         msg="unexpected fast-only legs")
        print(f"parity: {len(default_ok & fast_ok)} behavior legs identical "
              "across default/fast; only documented shape legs differ")

    def test_cycle_timing_reported(self) -> None:
        assert CheckCache.default is not None and CheckCache.fast is not None
        for name, proc in (("default", CheckCache.default),
                           ("fast", CheckCache.fast)):
            vals = _metrics(proc.stdout or "")
            self.assertIn("throwto-cycle-ns-per-op", vals, msg=name)
            self.assertGreater(float(vals["throwto-cycle-ns-per-op"]), 0.0)
            print(f"{name}: masked throwTo cycle "
                  f"{float(vals['throwto-cycle-ns-per-op']):.1f} ns/op")


class NegativeTests(unittest.TestCase):
    """Negative (-): recycle refusals, corrupt inputs, cancel, CLI args."""

    @classmethod
    def setUpClass(cls) -> None:
        CheckCache.ensure(cls)

    def test_recycle_refusals(self) -> None:
        assert CheckCache.fast is not None
        out = CheckCache.fast.stdout or ""
        for leg in ("ok sg-dbl-refused", "ok sg-dbl-live-refused",
                    "ok sg-dbl-wait-refused", "ok sg-dbl-queued-refused",
                    "ok sg-dbl-checkout-draws"):
            self.assertIn(leg, out, msg=f"missing {leg}")
        print("refusals: double/live/waiting/queued releases fail closed")

    def test_corrupt_inputs_fail_closed(self) -> None:
        assert CheckCache.fast is not None
        out = CheckCache.fast.stdout or ""
        for leg in ("ok sg-corrupt-null-target", "ok sg-corrupt-null-ex",
                    "ok sg-corrupt-bad-mask", "ok sg-corrupt-no-snapshot",
                    "ok sg-corrupt-no-reuse-drift"):
            self.assertIn(leg, out, msg=f"missing {leg}")
        print("corrupt: null target/exception and bad mask refuse cleanly")

    def test_cancel_unlinks_slot(self) -> None:
        assert CheckCache.fast is not None
        out = CheckCache.fast.stdout or ""
        for leg in ("ok sg-cancel-removed", "ok sg-cancel-reuse",
                    "ok sg-cancel-delivers-fresh", "ok sg-cancel-drained"):
            self.assertIn(leg, out, msg=f"missing {leg}")
        print("cancel: parked sender revoked, stale exception never delivers")

    def test_check_rejects_args(self) -> None:
        assert CheckCache.classes is not None
        proc = _run(CheckCache.classes,
                    "ghcjvm.rts.SliceGThrowToRecycleCheck", True, ["bogus"])
        self.assertNotEqual(proc.returncode, 0, msg="check accepted args")


if __name__ == "__main__":
    unittest.main()
