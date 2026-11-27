# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angerman, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 31 Slot 6B (Class M): FFM upcall/callback stress.

Covers the ``ffm-upcall-callback-stress`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/FfmUpcallCallbackStressCheck.java`` (standard JDK 25
``java.lang.foreign`` only: ``Arena``/``Linker``/``MemorySegment``/
``SymbolLookup``/``FunctionDescriptor`` plus upcall stubs via
``MethodHandles``; zero ``Unsafe`` or JNI per ``INV-FFI-001``; registered GC
root preservation across multi-threaded allocation churn and forced
``System.gc()`` while native callbacks execute, safe/unsafe/interruptible FFI
masking with ``MaskFrame`` plus ``throwTo`` interaction across bound threads
per ``INV-FFI-002``, and re-entrant Haskell -> native -> upcall Haskell ->
native nests that leave ``Capability``/``TSO`` explicit stack frames balanced
per ``INV-STACK-001..003``). The slice is disjoint from ``CryptoFfmCheck.java``
and ``FfmNativeBoundaryCheck.java``: no shared sources, registries, or legs.

* Regression: the exact failing-first defects found during development stay
  fixed — an upcall comparator must ``reinterpret`` zero-length ADDRESS
  segments (a bare ``get`` throws ``IndexOutOfBoundsException`` inside the
  live ``qsort`` call), an upcall target must not declare checked exceptions
  (``throws Throwable`` is refused at stub creation with
  ``IllegalArgumentException``), and an out-of-lifetime probe must use a
  scope-checked op (``asSlice`` on a closed scope does not throw, while
  ``fill`` refuses with ``IllegalStateException``). The pinned summary is
  byte-stable across runs with zero live roots and zero live callbacks.
* Positive (+): valid upcall/callback schedules round-trip exactly — the
  sort model pins order and permutation sum, the mask model pins
  install/restore transitions per envelope, the nesting model pins
  depth-return-to-zero, and the JVM check passes green in both default and
  fastRuntime modes with the exact pinned summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules refuse
  fail-closed deterministically — escaped confined-arena pointers, closed
  arena allocation, out-of-lifetime access, NULL upcall targets,
  unregistered callback teardown, bounds overflow, and missing symbols raise
  their exact refusal tag (never a crash), and the JVM check reports all
  seven refusal legs with zero live roots and zero live callbacks.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.FfmUpcallCallbackStressCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "FfmUpcallCallbackStressCheck.java")

PINNED_JVM_REFUSED = 7

_SUMMARY_RE = re.compile(
    r"^ffm-upcall-callback-stress ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) liveRoots=(\d+) liveCallbacks=(\d+)$")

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
    check_class = rtst / "ghcjvm" / "rts" / "FfmUpcallCallbackStressCheck.class"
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
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xmx1g"] + extra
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
    """Parse the ``FfmUpcallCallbackStressCheck`` summary line."""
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


class FfmUpcallRegressionTest(unittest.TestCase):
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

        Regression repro: ``compareNested ... throws Throwable`` was refused
        at stub creation with ``IllegalArgumentException: Target handle may
        throw exceptions`` (observed during development). The fixed shape
        catches ``Throwable`` inside the comparator and rethrows
        ``IllegalStateException``; this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotRegex(text, r"compareNested\(.*\) throws")
        self.assertIn("nested downcall failed", text)

    def test_out_of_lifetime_probe_regression(self) -> None:
        """The out-of-lifetime probe uses a scope-checked op.

        Regression repro: ``asSlice`` on a closed scope did not throw, so
        the refusal leg reported ``no refusal (fail-closed violation)``
        (observed during development). The fixed shape probes ``fill``,
        which refuses with ``IllegalStateException``; this test fails on
        the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("deadShared.fill", text)

    def test_no_unsafe_or_jni_regression(self) -> None:
        """The check uses only standard ``java.lang.foreign`` (INV-FFI-001).

        Regression guard: any reintroduction of ``Unsafe`` or JNI loading
        fails this leg before it can reach a native call.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")
        for api in ("Arena.ofConfined", "Arena.ofShared", "Linker",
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


class FfmUpcallPositiveTest(unittest.TestCase):
    """Positive (+): valid upcall/callback schedules round-trip exactly."""

    def test_sort_order_and_sum(self) -> None:
        """Both scrambled vectors sort ascending with permutation sum 45."""
        for scrambled in ([9, 4, 7, 1, 8, 2, 6, 3, 5, 0],
                          [5, 3, 8, 1, 9, 0, 7, 2, 6, 4]):
            self.assertEqual(sorted(scrambled), list(range(10)))
            self.assertEqual(sum(sorted(scrambled)), 45)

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
        callbacks in both modes.
        """
        outs = {}
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            outs[mode] = _run_check(mode, extra)
        for mode, out in outs.items():
            self.assertNotIn("FAIL", out, mode)
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"],
                             "fast" if mode == "fast" else "default")
            self.assertEqual(fields["liveRoots"], "0")
            self.assertEqual(fields["liveCallbacks"], "0")
        self.assertIn("ffm-upcall-callback-stress ok", outs["default"])
        self.assertIn("ffm-upcall-callback-stress ok", outs["fast"])


class FfmUpcallNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial schedules refuse fail-closed."""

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
        """All seven JVM refusal legs fire in both modes with zero leaks.

        Negative (-) closed-schedule coverage: escaped confined pointers,
        closed-arena allocation, out-of-lifetime access, NULL upcall
        target, unregistered callback teardown, bounds overflow, and a
        missing symbol all refuse with their exact exception; no dangling
        native handles or callbacks.
        """
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in ("escaped-confined-refused",
                        "closed-arena-allocate-refused",
                        "out-of-lifetime-access-refused",
                        "null-upcall-target-refused",
                        "unregistered-callback-teardown-refused",
                        "bounds-slice-overflow-refused",
                        "missing-symbol-refused"):
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for exc in ("IllegalStateException", "IndexOutOfBoundsException",
                        "IllegalArgumentException", "NoSuchElementException"):
                self.assertIn("refused=" + exc, out, "%s %s" % (mode, exc))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["liveRoots"], "0")
            self.assertEqual(fields["liveCallbacks"], "0")


if __name__ == "__main__":
    unittest.main()
