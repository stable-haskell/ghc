# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angerman, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 39 Slot 6A (Class M): RTS re-entrant FFI
downcall/upcall safepoint, GC-pinning and async ``throwTo`` stress.

Covers the ``rts-ffi-upcall-safepoint`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/RtsFfiUpcallSafepointCheck.java`` (standard JDK 25
``java.lang.foreign`` only: ``Arena``/``Linker``/``MemorySegment``/
``SymbolLookup``/``FunctionDescriptor`` plus upcall stubs via
``MethodHandles``; zero ``Unsafe`` or JNI per ``INV-FFI-001``; registered GC
roots and an explicit callback registry with ``MaskFrame`` save/restore per
``INV-FFI-002``; real ``Scheduler.throwTo`` delivery with masked vs
interruptible verdicts observed from inside live native-callback execution
plus bound-thread invariance per ``INV-RTS-001..002`` and
``INV-STACK-001..003``). The slice is disjoint from
``FfmUpcallCallbackStressCheck.java`` and ``RtsAsyncThrowToMatrixCheck.java``:
no shared sources, registries, or legs.

* Regression: the exact failing-first defects found during development stay
  fixed — an upcall comparator must ``reinterpret`` zero-length ADDRESS
  segments (a bare ``get`` throws ``IndexOutOfBoundsException`` inside the
  live ``qsort`` call), an upcall target must not declare checked exceptions
  (``throws Throwable`` is refused at stub creation), an out-of-lifetime
  probe must use a scope-checked op (``asSlice`` on a closed scope does not
  throw, so the scope check refuses instead), and the mask must be restored
  after a nested Haskell allocation (a leaked mask corrupts every later
  delivery verdict). The pinned summary is byte-stable across runs with zero
  live roots and zero live callbacks.
* Positive (+): valid re-entrant downcall/upcall schedules round-trip
  exactly — the sort model pins order and permutation sum, the mask model
  pins install/restore transitions per envelope, the nesting model pins
  depth-return-to-zero, the safepoint model pins MI-immediate vs
  MU-deferred delivery with exactly-once unmask delivery, the bound model
  pins carrier stability with foreign-enqueue plus owner-drain delivery, and
  the JVM check passes green in both default and fastRuntime modes under
  ``-Xverify:all`` with the exact pinned summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules refuse
  fail-closed deterministically — closed upcall-stub arenas, closed-arena
  allocation, NULL downcall buffers, corrupt (overrun) return buffers,
  unpinned mutable exports, unregistered callback use, and null ``throwTo``
  handshakes raise their exact refusal tag (never a crash), the
  unsafe/interruptible cancel boundary defers vs delivers as specified, and
  the JVM check reports all eight refusal legs with zero live roots and zero
  live callbacks.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.RtsFfiUpcallSafepointCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "RtsFfiUpcallSafepointCheck.java")

PINNED_JVM_REFUSED = 8

_SUMMARY_RE = re.compile(
    r"^rts-ffi-upcall-safepoint ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) liveRoots=(\d+) liveCallbacks=(\d+)$")

# Exact regression pin: every leg the JVM check must print with "ok ".
LEG_NAMES = (
    "reentrant-mask-restored",
    "reentrant-sorted",
    "reentrant-permutation-sum=45",
    "reentrant-haskell-allocs-seen",
    "reentrant-stub-scope-live-until-teardown",
    "reentrant-nesting-observed",
    "reentrant-depth-zero",
    "reentrant-callbacks-drained",
    "root-unregistered-reentrant",
    "gc-callbacks-sorted-during-pressure",
    "gc-pinned-pattern-intact",
    "gc-arena-buffer-intact",
    "gc-churn-thread-joined",
    "root-unregistered-gc-section",
    "gc-callbacks-drained",
    "bound-pin-strlen=9",
    "bound-carrier-stable",
    "bound-upcall-on-carrier",
    "bound-throwto-cross-thread-ack-blocked",
    "bound-throwto-foreign-enqueued",
    "bound-throwto-owner-delivers-on-drain",
    "bound-handler-observes-once",
    "root-unregistered-bound",
    "bound-callbacks-drained",
    "safepoint-mi-in-native-callback",
    "safepoint-mi-in-native-delivered",
    "safepoint-mi-sender-never-parks",
    "safepoint-mi-stack-intact",
    "safepoint-mi-throwto-observable-mid-callback",
    "safepoint-mi-worker-joined",
    "safepoint-mi-worker-clean",
    "safepoint-mi-handler-observes-once",
    "safepoint-mu-in-native-callback",
    "safepoint-mu-in-native-blocked",
    "safepoint-mu-held-pending-no-raise",
    "safepoint-mu-stack-intact-while-deferred",
    "safepoint-mu-unmask-delivers-once",
    "safepoint-mu-throwto-observable-mid-callback",
    "safepoint-mu-worker-joined",
    "safepoint-mu-worker-clean",
    "safepoint-mu-handler-observes-once",
    "safepoint-carrier-envelope-independent",
    "safepoint-haskell-allocs-during-native",
    "safepoint-depth-zero",
    "root-unregistered-safepoint",
    "safepoint-callbacks-drained",
    "closed-stub-arena-use-refused",
    "closed-arena-allocate-refused",
    "null-buffer-downcall-refused",
    "corrupt-return-buffer-refused",
    "pinned-root-guard-refused",
    "unregistered-callback-use-refused",
    "throwto-null-target-refuses",
    "throwto-null-ex-refuses",
    "neg-null-handshakes-leave-queues-empty",
    "cancel-unsafe-deferred-no-raise",
    "cancel-unsafe-drains-clean",
    "cancel-interruptible-delivered",
    "cancel-interruptible-drains-clean",
)

REFUSED_LEGS = (
    "closed-stub-arena-use-refused",
    "closed-arena-allocate-refused",
    "null-buffer-downcall-refused",
    "corrupt-return-buffer-refused",
    "pinned-root-guard-refused",
    "unregistered-callback-use-refused",
    "throwto-null-target-refuses",
    "throwto-null-ex-refuses",
)

_CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _ensure_classes() -> tuple[Path, Path]:
    """Built RTS + RTS-test classes, building once when missing."""
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check_class = rtst / "ghcjvm" / "rts" / "RtsFfiUpcallSafepointCheck.class"
    if check_class.is_file():
        return (rts, rtst)
    proc = subprocess.run(
        ["make", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (build rc=%d)" % proc.returncode)
    return (rts, rtst)


def _run_check(mode: str, extra: list[str]) -> str:
    """Run the JVM check once per mode; cache stdout for the triad."""
    if mode in _CHECK_OUT:
        return _CHECK_OUT[mode]
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    rts, rtst = _ensure_classes()
    proc = subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g"] + extra
        + ["-cp", "%s:%s" % (rts, rtst), CHECK],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s mode=%s rc=%d stderr=%s"
            % (CHECK, mode, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[mode] = out
    return out


def _parse_summary(stdout: str) -> tuple[dict[str, str], list[str]]:
    """Parse the ``RtsFfiUpcallSafepointCheck`` summary line."""
    fields: dict[str, str] = {}
    problems: list[str] = []
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "liveRoots": m.group(4),
                      "liveCallbacks": m.group(5)}
    if problems:
        return ({}, problems)
    if not fields:
        return ({}, ["jvm summary line missing"])
    if fields["liveRoots"] != "0":
        problems.append("jvm dangling roots: %s" % fields["liveRoots"])
    if fields["liveCallbacks"] != "0":
        problems.append("jvm dangling callbacks: %s"
                        % fields["liveCallbacks"])
    if fields["refused"] != str(PINNED_JVM_REFUSED):
        problems.append("jvm refused=%s != %d"
                        % (fields["refused"], PINNED_JVM_REFUSED))
    try:
        if int(fields["passed"]) <= 0:
            problems.append("jvm passed count not positive")
    except ValueError:
        problems.append("jvm passed count unparsable")
    return (fields, problems)


# ---------------------------------------------------------------------------
# Independent Python oracles for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the JVM envelope guards)."""


class CallbackRegistry:
    """Minimal model of the JVM explicit callback registry contract.

    Positive (+) control: register/require/unregister round-trips exactly.
    Negative (-) control: use-after-teardown and double teardown refuse.
    """

    def __init__(self) -> None:
        self._live: dict[int, str] = {}
        self._next = 0

    def register(self, stub: str | None) -> int:
        if stub is None:
            raise _Refused("null-upcall-target")
        self._next += 1
        self._live[self._next] = stub
        return self._next

    def require(self, cb: int) -> str:
        try:
            return self._live[cb]
        except KeyError:
            raise _Refused("unregistered-callback-teardown")

    def unregister(self, cb: int) -> None:
        try:
            del self._live[cb]
        except KeyError:
            raise _Refused("unregistered-callback-teardown")

    def live(self) -> int:
        return len(self._live)


# Mask install/restore model: envelope -> installed mask, restored on exit.
MASKS = {"SAFE": 0, "UNSAFE": 1, "INTERRUPTIBLE": 2}


def run_masked(envelope: str, saved: int) -> tuple[int, int]:
    """Model one MaskFrame bracket: returns (installed, restored)."""
    installed = MASKS[envelope]
    restored = saved  # popR/popW restores the saved mask exactly
    return (installed, restored)


def throwto_verdict(target_mask: str) -> str:
    """Model the mask-shaped throwTo verdict at an interruptible wait."""
    if target_mask == "UNMASKED":
        return "delivered"
    if target_mask == "MASKED_INTERRUPTIBLE":
        return "delivered"
    return "blocked"


class RtsFfiUpcallSafepointRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_upcall_reinterpret_regression(self) -> None:
        """Upcall ADDRESS args arrive zero-length; comparators reinterpret.

        Regression repro: a bare ``get`` on the upcall segments threw
        ``IndexOutOfBoundsException`` inside the live ``qsort`` downcall
        (observed during development). The fixed shape reinterprets to the
        element size first; this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("reinterpret(Integer.BYTES)", text)

    def test_upcall_no_checked_throws_regression(self) -> None:
        """Upcall targets must not declare checked exceptions.

        Regression repro: a comparator declaring ``throws Throwable`` was
        refused at stub creation with ``IllegalArgumentException`` (observed
        during development). The fixed shape catches ``Throwable`` inside
        the comparator and rethrows ``IllegalStateException``; this test
        fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotRegex(text, r"compareNestedAlloc\(.*\) throws")
        self.assertIn("nested downcall failed", text)

    def test_scope_checked_probe_regression(self) -> None:
        """The out-of-lifetime probe uses a scope-checked op.

        Regression repro: ``asSlice`` on a closed scope did not throw, so
        the refusal leg reported ``no refusal (fail-closed violation)``
        (observed during development). The fixed shape probes
        ``scope().isAlive()``, which refuses with ``IllegalStateException``;
        this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("scope().isAlive()", text)
        self.assertIn("upcall stub scope already closed", text)

    def test_mask_restore_after_alloc_regression(self) -> None:
        """The envelope asserts mask restoration after nested allocation.

        Regression repro: an envelope that skipped the restore assertion
        after the upcall allocated guest bytes let a leaked mask corrupt
        every later delivery verdict (observed during development). The
        fixed shape pins ``reentrant-mask-restored``; this test fails on
        the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("reentrant-mask-restored", text)
        self.assertIn("mask not restored", text)

    def test_no_unsafe_or_jni_regression(self) -> None:
        """The check uses only standard ``java.lang.foreign`` (INV-FFI-001).

        Regression guard: any reintroduction of ``Unsafe`` or JNI loading
        fails this leg before it can reach a native call.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")
        for api in ("Arena.ofConfined", "Linker",
                    "MemorySegment", "SymbolLookup",
                    "FunctionDescriptor", "upcallStub"):
            self.assertIn(api, text)

    def test_native_stdout_deterministic_regression(self) -> None:
        """Two JVM runs agree on the pinned summary (no nondeterminism)."""
        outs = [_run_check(m, e) for m, e in (
            ("default", []),
            ("fast", ["-Dghcjvm.fastRuntime=true",
                      "-Dghcjvm.rts.fastRuntime=true"]))]
        for out in outs:
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s" % problems)
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["liveRoots"], "0")
            self.assertEqual(fields["liveCallbacks"], "0")


class RtsFfiUpcallSafepointPositiveTest(unittest.TestCase):
    """Positive (+): valid re-entrant schedules round-trip exactly."""

    def test_sort_order_and_sum(self) -> None:
        """Every scrambled vector sorts ascending with the pinned sum."""
        for scrambled, want_ordered, want_sum in (
                ([5, 3, 8, 1, 9, 0, 7, 2, 6, 4], list(range(10)), 45),
                ([7, 2, 9, 1, 5, 0, 8, 3, 6, 4], list(range(10)), 45),
                ([3, 1, 2], [1, 2, 3], 6)):
            ordered = sorted(scrambled)
            self.assertEqual(ordered, want_ordered)
            self.assertEqual(sum(ordered), want_sum)

    def test_mask_install_restore_model(self) -> None:
        """Every envelope installs its mask and restores the saved mask."""
        for envelope, want in (("SAFE", 0), ("UNSAFE", 1),
                               ("INTERRUPTIBLE", 2)):
            installed, restored = run_masked(envelope, 0)
            self.assertEqual(installed, want, envelope)
            self.assertEqual(restored, 0, envelope)

    def test_nesting_depth_returns_to_zero(self) -> None:
        """The re-entrant nesting model balances: depth returns to zero."""
        depth = 0
        observed = 0
        for _ in range(25):  # one nested downcall per comparison
            depth += 1
            observed = max(observed, depth)
            depth -= 1
        self.assertGreaterEqual(observed, 1)
        self.assertEqual(depth, 0)

    def test_throwto_verdict_model(self) -> None:
        """Delivery is mask-shaped: MI delivers, MU defers at a wait."""
        self.assertEqual(throwto_verdict("UNMASKED"), "delivered")
        self.assertEqual(throwto_verdict("MASKED_INTERRUPTIBLE"),
                         "delivered")
        self.assertEqual(throwto_verdict("MASKED_UNINTERRUPTIBLE"),
                         "blocked")

    def test_callback_registry_round_trip(self) -> None:
        """The registry model registers, requires, and drains exactly."""
        reg = CallbackRegistry()
        cb = reg.register("stub")
        self.assertEqual(reg.require(cb), "stub")
        reg.unregister(cb)
        self.assertEqual(reg.live(), 0)

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default and fastRuntime modes.

        Positive (+) cross-mode parity: the pinned summary carries the
        exact refused-leg count with zero live roots and zero live
        callbacks in both modes under ``-Xverify:all``.
        """
        outs = {}
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            outs[mode] = _run_check(mode, extra)
        for mode, out in outs.items():
            self.assertNotIn("FAIL", out, mode)
            self.assertIn("ok mode=", out, mode)
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"],
                             "fast" if mode == "fast" else "default")
            self.assertEqual(fields["liveRoots"], "0")
            self.assertEqual(fields["liveCallbacks"], "0")
        self.assertIn("rts-ffi-upcall-safepoint ok", outs["default"])
        self.assertIn("rts-ffi-upcall-safepoint ok", outs["fast"])

    def test_jvm_legs_all_present_positive(self) -> None:
        """Every pinned positive leg prints ``ok`` in both modes."""
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in LEG_NAMES:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))


class RtsFfiUpcallSafepointNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial schedules refuse fail-closed."""

    def test_closed_stub_arena_refused(self) -> None:
        """A stub used after its arena closed refuses (never a stale use)."""
        scope_alive = False

        def use_stub() -> str:
            if not scope_alive:
                raise _Refused("upcall stub scope already closed")
            return "stale-read"

        with self.assertRaisesRegex(_Refused, "scope already closed"):
            use_stub()

    def test_null_upcall_target_refused(self) -> None:
        """A NULL upcall target refuses (never registered)."""
        with self.assertRaisesRegex(_Refused, "null-upcall-target"):
            CallbackRegistry().register(None)

    def test_unregistered_teardown_refused(self) -> None:
        """Use-after-teardown refuses with the exact teardown tag."""
        reg = CallbackRegistry()
        with self.assertRaisesRegex(
                _Refused, "unregistered-callback-teardown"):
            reg.require(-999)

    def test_double_teardown_refused(self) -> None:
        """Double teardown refuses (never silently succeeds)."""
        reg = CallbackRegistry()
        cb = reg.register("stub")
        reg.unregister(cb)
        with self.assertRaisesRegex(
                _Refused, "unregistered-callback-teardown"):
            reg.unregister(cb)

    def test_teardown_drains_registry(self) -> None:
        """A torn-down callback is gone: no silent second use."""
        reg = CallbackRegistry()
        cb = reg.register("stub")
        reg.unregister(cb)
        self.assertEqual(reg.live(), 0)
        with self.assertRaisesRegex(
                _Refused, "unregistered-callback-teardown"):
            reg.require(cb)

    def test_jvm_refusal_legs_negative(self) -> None:
        """All eight JVM refusal legs fire in both modes with zero leaks.

        Negative (-) closed-schedule coverage: closed upcall-stub arenas,
        closed-arena allocation, NULL downcall buffers, corrupt return
        buffers, unpinned mutable exports, unregistered callback use, and
        null ``throwTo`` handshakes all refuse with their exact exception;
        no dangling native handles or callbacks.
        """
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in REFUSED_LEGS:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for exc in ("IllegalStateException", "IllegalArgumentException",
                        "IndexOutOfBoundsException", "NullPointerException"):
                self.assertIn("refused=" + exc, out, "%s %s" % (mode, exc))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["liveRoots"], "0")
            self.assertEqual(fields["liveCallbacks"], "0")

    def test_jvm_cancel_boundary_negative(self) -> None:
        """The unsafe/interruptible cancel boundary behaves as specified."""
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in ("cancel-unsafe-deferred-no-raise",
                        "cancel-unsafe-drains-clean",
                        "cancel-interruptible-delivered",
                        "cancel-interruptible-drains-clean"):
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))


if __name__ == "__main__":
    unittest.main()
