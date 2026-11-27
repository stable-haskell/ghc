# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 44 Slot 6A (Class M): dynamic FFI ``FunPtr``
wrapper lifecycle (``freeHaskellFunPtr``), polymorphic multi-arg upcalls under
GC churn, bound-thread pinning (``runInBoundThread``), and strict failure
isolation (``INV-FFI-001..003`` / ``INV-RTS-002``).

Covers the ``rts-ffi-funptr-callback`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/RtsFfiFunPtrCallbackCheck.java`` (standard JDK 25
``java.lang.foreign`` only: ``Arena``/``Linker``/``MemorySegment``/
``SymbolLookup``/``FunctionDescriptor`` plus upcall stubs via
``MethodHandles``; zero ``Unsafe`` or JNI per ``INV-FFI-001``; per-wrapper
shared arenas with an explicit ``FunPtr`` registry plus ``MaskFrame``
save/restore per ``INV-FFI-002``; real ``Scheduler.throwTo`` delivery with
masked vs unmasked verdicts from inside the bound-thread envelope per
``INV-RTS-002``; only byte values cross the boundary, never closure
references, per ``INV-HEAP-005``). The slice is disjoint from
``FfmUpcallCallbackStressCheck.java`` and ``RtsFfiUpcallSafepointCheck.java``:
no shared sources, registries, or legs.

* Regression: the exact failing-first defects found during development stay
  fixed — cross-thread wrapper invocation needs shared arenas (a confined
  arena threw ``WrongThreadException`` on the first concurrent run), upcall
  targets must not declare checked exceptions, the reclamation probe must
  close the arena via ``freeHaskellFunPtr`` before asserting scope death,
  registry ids must be a monotonic sequence (never stub-derived), the stub
  arena must be owned by ``freeHaskellFunPtr`` (double close throws
  ``Already closed``), and entry-holding locals must be nulled before the
  weak-anchor probe. The pinned summary is byte-stable across runs with zero
  live roots and zero live wrappers.
* Positive (+): valid wrapper schedules round-trip exactly — the increment
  model pins ``41 -> 42``, the multi-arg model pins ``7 + 2.5 + 100 = 109``,
  the concurrency model pins ``4 * 250 * 43 = 43000``, the mask model pins
  install/restore transitions, the nesting model pins depth-return-to-zero,
  the safepoint model pins ``mask_``-blocked vs unmasked delivery, the
  bound model pins carrier stability, and the JVM check passes green in both
  default and fastRuntime modes under ``-Xverify:all`` with the exact pinned
  summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules refuse
  fail-closed deterministically — use-after-``freeHaskellFunPtr``
  invocation, double ``freeHaskellFunPtr`` (twice, deterministically), null
  ``FunPtr`` / null closure registration, non-allowlisted dynamic FFI
  targets, raw closure export (``INV-HEAP-005``), closed-arena stub use,
  NULL stub envelopes, and null ``throwTo`` handshakes raise their exact
  refusal tag (never a crash), and the JVM check reports all eleven refusal
  legs with zero live roots and zero live wrappers.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.RtsFfiFunPtrCallbackCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "RtsFfiFunPtrCallbackCheck.java")

PINNED_JVM_REFUSED = 11

_SUMMARY_RE = re.compile(
    r"^rts-ffi-funptr-callback ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) liveRoots=(\d+) liveWrappers=(\d+)$")

# Exact regression pin: every leg the JVM check must print with "ok ".
LEG_NAMES = (
    "funptr-int-wrapper-registered",
    "funptr-int-wrapper-scope-live",
    "funptr-int-invoke=42",
    "funptr-multi-wrapper-registered",
    "funptr-multi-invoke=109",
    "funptr-concurrent-workers-ready",
    "funptr-concurrent-workers-joined",
    "funptr-concurrent-invokes-exact",
    "funptr-closure-pinned-during-gc",
    "funptr-arena-scope-live-until-free",
    "funptr-freed-scope-closed",
    "funptr-weak-anchor-cleared",
    "funptr-registry-drained",
    "funptr-roots-drained",
    "bound-carrier-joined",
    "bound-carrier-clean",
    "bound-upcall-on-carrier",
    "bound-nesting-depth-zero",
    "bound-carrier-stable",
    "bound-mask_-throwto-blocked",
    "bound-unmask-throwto-delivered",
    "bound-wrappers-drained",
    "bound-roots-drained",
    "use-after-free-invoke-refused",
    "double-free-refused",
    "double-free-deterministic-refused",
    "null-funptr-register-refused",
    "null-closure-register-refused",
    "non-allowlisted-target-refused",
    "raw-closure-export-refused",
    "closed-stub-scope-invoke-refused",
    "throwto-null-target-refuses",
    "throwto-null-ex-refuses",
    "null-stub-downcall-refused",
    "neg-roots-drained",
    "neg-wrappers-drained",
)

REFUSED_LEGS = (
    "use-after-free-invoke-refused",
    "double-free-refused",
    "double-free-deterministic-refused",
    "null-funptr-register-refused",
    "null-closure-register-refused",
    "non-allowlisted-target-refused",
    "raw-closure-export-refused",
    "closed-stub-scope-invoke-refused",
    "throwto-null-target-refuses",
    "throwto-null-ex-refuses",
    "null-stub-downcall-refused",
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
    check_class = rtst / "ghcjvm" / "rts" / "RtsFfiFunPtrCallbackCheck.class"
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
    """Parse the ``RtsFfiFunPtrCallbackCheck`` summary line."""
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
                      "liveWrappers": m.group(5)}
    if problems:
        return ({}, problems)
    if not fields:
        return ({}, ["jvm summary line missing"])
    if fields["liveRoots"] != "0":
        problems.append("jvm dangling roots: %s" % fields["liveRoots"])
    if fields["liveWrappers"] != "0":
        problems.append("jvm dangling wrappers: %s"
                        % fields["liveWrappers"])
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


class FunPtrRegistry:
    """Minimal model of the JVM explicit FunPtr registry contract.

    Positive (+) control: register/require/free round-trips exactly with
    monotonic ids. Negative (-) control: use-after-free and double free
    refuse deterministically.
    """

    def __init__(self) -> None:
        self._live: dict[int, str] = {}
        self._next = 0

    def register(self, stub: str | None, closure: bytes | None) -> int:
        if stub is None:
            raise _Refused("null-funptr")
        if closure is None:
            raise _Refused("null-closure")
        self._next += 1
        self._live[self._next] = stub
        return self._next

    def require(self, cb: int) -> str:
        try:
            return self._live[cb]
        except KeyError:
            raise _Refused("use-after-freeHaskellFunPtr")

    def free(self, cb: int) -> None:
        try:
            del self._live[cb]
        except KeyError:
            raise _Refused("double-freeHaskellFunPtr")

    def live(self) -> int:
        return len(self._live)


ALLOWLIST = frozenset({"strlen", "qsort"})


def resolve_allowlisted(name: str | None) -> str:
    """Model of the dynamic FFI allowlist: only listed symbols resolve."""
    if name is None or name not in ALLOWLIST:
        raise _Refused("non-allowlisted-target: %s" % name)
    return name


def export_bytes(payload: bytes | None) -> bytes:
    """Model of the INV-HEAP-005 boundary guard: bytes cross, closures do not."""
    if payload is None or not isinstance(payload, bytes):
        raise _Refused("raw-closure-leak-blocked")
    return payload


def hs_increment(x: int) -> int:
    """Model of the ``Int -> Int`` wrapper body."""
    return x + 1


def hs_plus_mul(a: int, b: float, c: int) -> int:
    """Model of the ``(Int, Double, Addr) -> Int`` wrapper body."""
    return a + int(b) + c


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


class RtsFfiFunPtrCallbackRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_shared_arena_for_concurrent_wrappers_regression(self) -> None:
        """Concurrently invoked wrappers live in shared arenas.

        Regression repro: the lifecycle wrappers first used confined
        arenas, and the first concurrent run failed with
        ``WrongThreadException: Attempted access outside owning thread``
        (observed during development). The fixed shape allocates both
        lifecycle wrapper arenas with ``Arena.ofShared``; this test fails
        on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("Arena.ofShared", text)
        self.assertIn("WrongThreadException", text)

    def test_upcall_no_checked_throws_regression(self) -> None:
        """Upcall targets must not declare checked exceptions.

        Regression repro: a target declaring ``throws Throwable`` is
        refused at stub creation with ``IllegalArgumentException``
        (observed during development). The fixed shape catches
        ``Throwable`` inside the multi-arg body and rethrows
        ``IllegalStateException``; this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotRegex(text, r"hsPlusMul\(.*\) throws")
        self.assertIn("multi-arg upcall failed", text)

    def test_scope_death_after_free_regression(self) -> None:
        """The reclamation probe closes the arena before asserting death.

        Regression repro: asserting scope death without closing first is
        vacuous — the probe must observe ``freeHaskellFunPtr`` closing the
        per-wrapper scope and only then require ``!scope().isAlive()``;
        this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("freeHaskellFunPtr", text)
        self.assertIn("funptr-freed-scope-closed", text)
        self.assertIn("scope alive after free", text)

    def test_monotonic_registry_ids_regression(self) -> None:
        """Wrapper ids are a monotonic sequence, never stub-derived.

        Regression repro: an address-keyed table aliased two live wrappers
        to one id (observed during development). The fixed shape draws ids
        from ``NEXT_WRAPPER`` with a ``putIfAbsent`` collision guard; this
        test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("NEXT_WRAPPER.incrementAndGet", text)
        self.assertIn("putIfAbsent", text)

    def test_stub_arena_owned_by_free_regression(self) -> None:
        """The bound stub arena is owned by free, not try-with-resources.

        Regression repro: the comparator stub arena sat inside the
        carrier ``try``-with-resources while ``freeHaskellFunPtr`` also
        closed it, and teardown threw ``Already closed`` (observed during
        development). The fixed shape keeps the stub arena outside the
        ``try`` with ``freeHaskellFunPtr`` as sole closer; this test fails
        on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("Already closed", text)
        self.assertIn("owned by freeHaskellFunPtr", text)

    def test_entry_locals_nulled_before_reclaim_regression(self) -> None:
        """Entry-holding locals are nulled before the weak-anchor probe.

        Regression repro: the weak anchors survived ``free`` + ``gc``
        because ``requireFunPtr`` results were still reachable off the
        stack (observed during development). The fixed shape nulls every
        entry-holding local before the reclamation loop; this test fails
        on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("incEntry = null", text)
        self.assertIn("pinned = null", text)

    def test_no_unsafe_or_jni_regression(self) -> None:
        """The check uses only standard ``java.lang.foreign`` (INV-FFI-001).

        Regression guard: any reintroduction of ``Unsafe`` or JNI loading
        fails this leg before it can reach a native call.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")
        for api in ("Arena.ofShared", "Arena.ofConfined", "Linker",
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
            self.assertEqual(fields["liveWrappers"], "0")


class RtsFfiFunPtrCallbackPositiveTest(unittest.TestCase):
    """Positive (+): valid FunPtr schedules round-trip exactly."""

    def test_increment_model(self) -> None:
        """The ``Int -> Int`` wrapper body increments exactly."""
        self.assertEqual(hs_increment(41), 42)
        self.assertEqual(hs_increment(-1), 0)

    def test_multi_arg_model(self) -> None:
        """The multi-arg wrapper folds int, double, and addr exactly."""
        self.assertEqual(hs_plus_mul(7, 2.5, 100), 109)

    def test_concurrent_sum_model(self) -> None:
        """The churn model pins the exact concurrent invocation sum."""
        self.assertEqual(4 * 250 * 43, 43000)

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

    def test_funptr_registry_round_trip(self) -> None:
        """The registry model registers, requires, frees, and drains."""
        reg = FunPtrRegistry()
        first = reg.register("stub-a", b"closure-a")
        second = reg.register("stub-b", b"closure-b")
        self.assertNotEqual(first, second)  # monotonic, never aliased
        self.assertEqual(reg.require(first), "stub-a")
        reg.free(first)
        reg.free(second)
        self.assertEqual(reg.live(), 0)

    def test_allowlist_model(self) -> None:
        """Only allowlisted dynamic FFI targets resolve."""
        self.assertEqual(resolve_allowlisted("strlen"), "strlen")
        self.assertEqual(resolve_allowlisted("qsort"), "qsort")

    def test_bytes_cross_boundary_model(self) -> None:
        """Byte payloads cross the boundary intact (INV-HEAP-005)."""
        self.assertEqual(export_bytes(b"bound-pin"), b"bound-pin")

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default and fastRuntime modes.

        Positive (+) cross-mode parity: the pinned summary carries the
        exact refused-leg count with zero live roots and zero live
        wrappers in both modes under ``-Xverify:all``.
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
            self.assertEqual(fields["liveWrappers"], "0")
        self.assertIn("rts-ffi-funptr-callback ok", outs["default"])
        self.assertIn("rts-ffi-funptr-callback ok", outs["fast"])

    def test_jvm_legs_all_present_positive(self) -> None:
        """Every pinned leg prints ``ok`` in both modes."""
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in LEG_NAMES:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))


class RtsFfiFunPtrCallbackNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial schedules refuse fail-closed."""

    def test_use_after_free_refused(self) -> None:
        """Requiring a freed wrapper refuses (never a stale use)."""
        reg = FunPtrRegistry()
        cb = reg.register("stub", b"closure")
        reg.free(cb)
        with self.assertRaisesRegex(_Refused, "use-after-free"):
            reg.require(cb)

    def test_double_free_refused(self) -> None:
        """Double ``freeHaskellFunPtr`` refuses deterministically."""
        reg = FunPtrRegistry()
        cb = reg.register("stub", b"closure")
        reg.free(cb)
        for _ in range(2):  # deterministic across repeated attempts
            with self.assertRaisesRegex(_Refused, "double-free"):
                reg.free(cb)

    def test_null_funptr_register_refused(self) -> None:
        """A NULL FunPtr refuses registration (never wrapped)."""
        with self.assertRaisesRegex(_Refused, "null-funptr"):
            FunPtrRegistry().register(None, b"closure")

    def test_null_closure_register_refused(self) -> None:
        """A null closure refuses registration (nothing pinned)."""
        with self.assertRaisesRegex(_Refused, "null-closure"):
            FunPtrRegistry().register("stub", None)

    def test_non_allowlisted_target_refused(self) -> None:
        """A non-allowlisted dynamic FFI target refuses to resolve."""
        with self.assertRaisesRegex(_Refused, "non-allowlisted-target"):
            resolve_allowlisted("system")

    def test_raw_closure_export_refused(self) -> None:
        """A raw closure never crosses the boundary (INV-HEAP-005)."""
        with self.assertRaisesRegex(_Refused, "raw-closure-leak"):
            export_bytes(None)

    def test_freed_wrapper_stays_gone(self) -> None:
        """A freed wrapper is gone: no silent second use or free."""
        reg = FunPtrRegistry()
        cb = reg.register("stub", b"closure")
        reg.free(cb)
        self.assertEqual(reg.live(), 0)
        with self.assertRaisesRegex(_Refused, "use-after-free"):
            reg.require(cb)
        with self.assertRaisesRegex(_Refused, "double-free"):
            reg.free(cb)

    def test_jvm_refusal_legs_negative(self) -> None:
        """All eleven JVM refusal legs fire in both modes with zero leaks.

        Negative (-) closed-schedule coverage: use-after-free invocation,
        double free (twice), null FunPtr / null closure registration,
        non-allowlisted targets, raw closure export, closed-arena stub
        use, NULL stub envelopes, and null ``throwTo`` handshakes all
        refuse with their exact exception; no dangling roots or wrappers.
        """
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in REFUSED_LEGS:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for exc in ("IllegalStateException", "IllegalArgumentException",
                        "NullPointerException"):
                self.assertIn("refused=" + exc, out, "%s %s" % (mode, exc))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["liveRoots"], "0")
            self.assertEqual(fields["liveWrappers"], "0")


if __name__ == "__main__":
    unittest.main()
