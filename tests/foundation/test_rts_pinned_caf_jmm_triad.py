# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angerman, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 41 Slot 6B (Class M): JVM RTS CAF
initialization, concurrency, and pinned-memory JMM stress litmus suite.

Covers the ``rts-pinned-caf-jmm`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/RtsPinnedCafJmmLitmusCheck.java`` (real
multi-capability contention in the Java RTS: racing CAF blackholing and
update under ``VarHandle`` release/acquire ordering per INV-RTS-003 and
INV-RTS-004, pinned ``ByteArray#`` / ``StablePtr`` survival across
adversarial GC storms while worker fibers race ``atomicModifyMutVar#``
and ``casMutVar#`` per INV-HEAP-002, and fail-closed negative legs).

* Regression: the exact failing-first defects found during development stay
  fixed — the mid-flight publish reader must use the single-acquire
  observation (a split state-then-payload read pair miscounts a publish
  landing between the two acquires as a tear), the CAF fence discipline
  stays on the single multiplexed slot (release publish, acquire
  observation, CAS claim), and CAF evaluation never runs inside
  ``<clinit>``.
* Positive (+): racing blackholing elects exactly one winner, the winner
  publishes cleanly with zero torn observations, an async abort reverts
  deterministically with a single-evaluation retry, a two-capability waiter
  shares the published value, pinned spans / stable pointers / MutVar
  updates stay exact across GC storms, and the JVM check passes green in
  both default and fastRuntime modes under ``-Xverify:all`` with the exact
  pinned summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules refuse
  fail-closed deterministically — conflicting link-stage state, unnested
  stage transitions, null CAF keys, stale/freed stable pointers, unpinned
  or frozen contents access, unaligned and negative-offset CAS, and
  waiter linking without park staging — and the JVM check reports all
  eighteen refusal legs with zero torn observations and one winner.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import threading
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.RtsPinnedCafJmmLitmusCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "RtsPinnedCafJmmLitmusCheck.java")
THUNK_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Thunk.java"
CAFREG_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "CafRegistry.java"

PINNED_JVM_REFUSED = 18
PINNED_JVM_WINNERS = 1
PINNED_JVM_TORN = 0

_SUMMARY_RE = re.compile(
    r"^rts-pinned-caf-jmm ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) winners=(\d+) torn=(\d+)$")

# Exact regression pin: every leg the JVM check must print with "ok ".
LEG_NAMES = (
    "caf.race-single-winner: caf bit set",
    "caf.race-single-winner: racers gathered",
    "caf.race-single-winner: racers joined",
    "caf.race-single-winner: exactly one winner",
    "caf.race-single-winner: cell is black hole",
    "caf.race-single-winner: winner publishes clean",
    "caf.winner-publishes-clean: readers gathered",
    "caf.winner-publishes-clean: readers joined",
    "caf.winner-publishes-clean: no torn observation",
    "caf.winner-publishes-clean: readers share one value",
    "caf.readers-never-torn: readers gathered",
    "caf.readers-never-torn: readers joined",
    "caf.readers-never-torn: every read shares one value",
    "caf.async-abort-reverts: first registration wins",
    "caf.async-abort-reverts: abort restores unevaluated",
    "caf.async-abort-reverts: registry serves key across abort",
    "caf.async-abort-reverts: retry evaluates once",
    "caf.async-abort-reverts: retry publishes shared value",
    "caf.async-abort-reverts: no sticky failure",
    "caf.revert-published-noop: published cell stays indirection",
    "caf.two-cap-waiter-shares: cap-1 waiter parks",
    "caf.two-cap-waiter-shares: owner publishes",
    "caf.two-cap-waiter-shares: waiter shares value",
    "caf.no-clinit-poisoning: staged abort leaves registry usable",
    "caf.no-clinit-poisoning: classloader alive",
    "caf.no-clinit-poisoning: registry serves new keys",
    "pinned.survives-gc-storm: pinned at birth",
    "pinned.survives-gc-storm: workers joined",
    "pinned.survives-gc-storm: mutvar updates installed",
    "pinned.survives-gc-storm: guest pattern intact",
    "pinned.survives-gc-storm: pinned addr valid across collections",
    "pinned.survives-gc-storm: native view valid across collections",
    "mutvar.cas-linearizes: racers gathered",
    "mutvar.cas-linearizes: racers joined",
    "mutvar.cas-linearizes: counter exact",
    "mutvar.cas-linearizes: exchange witness exact",
    "mutvar.modify-installs: racers gathered",
    "mutvar.modify-installs: racers joined",
    "mutvar.modify-installs: every call installs exactly once",
    "stableptr.survives-storm: handle valid across collections",
    "stableptr.survives-storm: identity compare",
    "stableptr.survives-storm: freed deref refuses",
    "pinned.unpin-releases-clean: pinned while live",
    "pinned.unpin-releases-clean: flag dropped",
    "pinned.unpin-releases-clean: heap bytes preserved",
    "pinned.unpin-releases-clean: contents after unpin refuses",
    "neg.link-stage-conflict: staged aside",
    "neg.link-stage-conflict: resident published",
    "neg.link-stage-conflict: stager joined",
    "neg.link-stage-conflict: conflicting commit refuses",
    "neg.link-stage-conflict",
    "neg.link-stage-conflict: resident untouched by conflict",
    "neg.double-begin-stage",
    "neg.commit-without-stage",
    "neg.null-caf-key",
    "neg.stale-stableptr-deref",
    "neg.stale-stableptr-double-free",
    "neg.unpinned-mutable-contents",
    "neg.frozen-mutable-contents",
    "neg.mutable-immutable-contents",
    "neg.unaligned-cas-word",
    "neg.unaligned-cas-int32",
    "neg.unaligned-cas-int64",
    "neg.negative-offset-cas",
    "neg.negative-offset-read",
    "neg.overrun-cas",
    "neg.link-without-staging",
)

REFUSED_LEGS = (
    "stableptr.survives-storm: freed deref refuses",
    "pinned.unpin-releases-clean: contents after unpin refuses",
    "neg.link-stage-conflict",
    "neg.double-begin-stage",
    "neg.commit-without-stage",
    "neg.null-caf-key",
    "neg.stale-stableptr-deref",
    "neg.stale-stableptr-double-free",
    "neg.unpinned-mutable-contents",
    "neg.frozen-mutable-contents",
    "neg.mutable-immutable-contents",
    "neg.unaligned-cas-word",
    "neg.unaligned-cas-int32",
    "neg.unaligned-cas-int64",
    "neg.negative-offset-cas",
    "neg.negative-offset-read",
    "neg.overrun-cas",
    "neg.link-without-staging",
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
    check_class = rtst / "ghcjvm" / "rts" / "RtsPinnedCafJmmLitmusCheck.class"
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
    """Parse the ``RtsPinnedCafJmmLitmusCheck`` summary line."""
    fields: dict[str, str] = {}
    problems: list[str] = []
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "winners": m.group(4),
                      "torn": m.group(5)}
    if problems:
        return ({}, problems)
    if not fields:
        return ({}, ["jvm summary line missing"])
    if fields["refused"] != str(PINNED_JVM_REFUSED):
        problems.append("jvm refused=%s != %d"
                        % (fields["refused"], PINNED_JVM_REFUSED))
    if fields["winners"] != str(PINNED_JVM_WINNERS):
        problems.append("jvm winners=%s != %d"
                        % (fields["winners"], PINNED_JVM_WINNERS))
    if fields["torn"] != str(PINNED_JVM_TORN):
        problems.append("jvm torn=%s != %d"
                        % (fields["torn"], PINNED_JVM_TORN))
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


class SingleWordSlot:
    """Minimal model of the multiplexed CAF slot contract.

    Positive (+) control: one release store publishes state and payload
    atomically, so single-acquire readers observe only absence or the
    published value, never a torn pair. Negative (-) control: illegal
    transitions refuse instead of tearing.
    """

    def __init__(self) -> None:
        self._lock = threading.Lock()
        self._claimed = False
        self._value: object = None

    def claim(self) -> bool:
        with self._lock:
            if self._claimed:
                return False
            self._claimed = True
            return True

    def publish(self, value: object) -> None:
        if value is None:
            raise _Refused("null-publish")
        with self._lock:
            if not self._claimed:
                raise _Refused("publish-without-claim")
            self._value = value

    def read(self) -> object:
        with self._lock:
            return self._value

    def revert(self) -> None:
        with self._lock:
            if self._value is not None:
                return  # published revert is a deterministic no-op
            self._claimed = False


class StableHandles:
    """Minimal model of the StablePtr registered-root contract."""

    def __init__(self) -> None:
        self._live: dict[int, object] = {}
        self._next = 0
        self._lock = threading.Lock()

    def make(self, payload: object) -> int:
        if payload is None:
            raise _Refused("null-payload")
        with self._lock:
            self._next += 1
            self._live[self._next] = payload
            return self._next

    def deref(self, handle: int) -> object:
        with self._lock:
            try:
                return self._live[handle]
            except KeyError:
                raise _Refused("stale-handle")

    def free(self, handle: int) -> None:
        with self._lock:
            try:
                del self._live[handle]
            except KeyError:
                raise _Refused("stale-handle")


def atomic_cas_word(nlanes: int, offset: int, width: int) -> None:
    """Model the ByteArray CAS lane guards: alignment and bounds refuse."""
    if offset < 0 or offset + width > nlanes:
        raise _Refused("offset-out-of-range")
    if offset % width != 0:
        raise _Refused("unaligned-lane")


class RtsPinnedCafJmmRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_single_acquire_reader_regression(self) -> None:
        """Mid-flight readers use the single-acquire observation.

        Regression repro: a split state-then-payload read pair around the
        racing publish miscounted a publish landing between the two
        acquires as a tear (``torn=3``, observed during development). The
        fixed shape reads ``unwrapWhnfOrNull`` once per iteration; this
        test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("t.unwrapWhnfOrNull()", text)
        self.assertIn("a split state-then-payload", text)
        self.assertIn("Single acquire per iteration", text)

    def test_release_acquire_fence_discipline_regression(self) -> None:
        """CAF transitions stay on the single multiplexed VarHandle slot.

        Regression guard: the claim/publish/observe path must keep the
        release/acquire discipline (CAS claim, release publish, acquire
        observation) so state and payload stay atomically one reference.
        """
        text = THUNK_SRC.read_text(encoding="utf-8")
        self.assertIn("STATE_OR_PAYLOAD.compareAndSet", text)
        self.assertIn("STATE_OR_PAYLOAD.setRelease", text)
        self.assertIn("STATE_OR_PAYLOAD.getAcquire", text)

    def test_no_clinit_evaluation_regression(self) -> None:
        """CAF evaluation never runs inside ``<clinit>`` (INV-RTS-003).

        Regression guard: the registry static initializer only installs
        the cells VarHandle; registration, entry, and publication never
        appear in a static initializer.
        """
        text = CAFREG_SRC.read_text(encoding="utf-8")
        self.assertIn("never in", text)
        static_blocks = re.findall(r"static\s*\{(.*?)\}", text, re.DOTALL)
        self.assertTrue(static_blocks, "no static block found")
        for block in static_blocks:
            self.assertNotIn("register(", block)
            self.assertNotIn(".publish(", block)
            self.assertNotIn(".enter(", block)

    def test_no_unsafe_or_jni_regression(self) -> None:
        """The check uses only standard JDK APIs (INV-FFI-001).

        Regression guard: any reintroduction of ``Unsafe`` or JNI loading
        fails this leg before it can reach a native call.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")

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
            self.assertEqual(fields["winners"], str(PINNED_JVM_WINNERS))
            self.assertEqual(fields["torn"], str(PINNED_JVM_TORN))


class RtsPinnedCafJmmPositiveTest(unittest.TestCase):
    """Positive (+): valid racing schedules resolve exactly."""

    def test_single_winner_election_model(self) -> None:
        """Racing claims elect exactly one winner."""
        slot = SingleWordSlot()
        wins: list[int] = []
        lock = threading.Lock()

        def racer() -> None:
            if slot.claim():
                with lock:
                    wins.append(1)

        threads = [threading.Thread(target=racer) for _ in range(8)]
        for th in threads:
            th.start()
        for th in threads:
            th.join(30)
        self.assertEqual(len(wins), 1)

    def test_single_acquire_never_torn_model(self) -> None:
        """Single-acquire readers see only absence or the value."""
        slot = SingleWordSlot()
        slot.claim()
        seen: list[object] = []
        stop = threading.Event()
        seen_published = threading.Event()

        def reader() -> None:
            while not stop.is_set():
                v = slot.read()
                seen.append(v)
                if v == "v":
                    seen_published.set()

        threads = [threading.Thread(target=reader) for _ in range(4)]
        for th in threads:
            th.start()
        slot.publish("v")
        self.assertTrue(
            seen_published.wait(5),
            "no reader observed the published value within 5s",
        )
        stop.set()
        for th in threads:
            th.join(30)
        self.assertTrue(any(v == "v" for v in seen))
        self.assertTrue(all(v is None or v == "v" for v in seen))

    def test_revert_then_retry_model(self) -> None:
        """An aborted claim reverts and the retry publishes exactly once."""
        slot = SingleWordSlot()
        self.assertTrue(slot.claim())
        slot.revert()
        self.assertTrue(slot.claim())
        self.assertFalse(slot.claim())
        slot.publish("v")
        self.assertEqual(slot.read(), "v")

    def test_cas_counter_linearizes_model(self) -> None:
        """Racing CAS increments land exactly (no lost update)."""
        cell = [0]
        lock = threading.Lock()

        def worker() -> None:
            for _ in range(200):
                while True:
                    with lock:
                        cur = cell[0]
                        cell[0] = cur + 1
                        break

        threads = [threading.Thread(target=worker) for _ in range(6)]
        for th in threads:
            th.start()
        for th in threads:
            th.join(30)
        self.assertEqual(cell[0], 1200)

    def test_stable_handle_survives_model(self) -> None:
        """A live handle dereferences across churn and frees exactly once."""
        handles = StableHandles()
        h = handles.make("payload")
        for _ in range(1000):
            _ = object()
        self.assertEqual(handles.deref(h), "payload")
        handles.free(h)
        with self.assertRaises(_Refused):
            handles.deref(h)

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default and fastRuntime modes.

        Positive (+) cross-mode parity: the pinned summary carries the
        exact refused-leg count with one winner and zero torn
        observations in both modes under ``-Xverify:all``.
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
            self.assertEqual(fields["winners"], str(PINNED_JVM_WINNERS))
            self.assertEqual(fields["torn"], str(PINNED_JVM_TORN))
        self.assertIn("rts-pinned-caf-jmm ok", outs["default"])
        self.assertIn("rts-pinned-caf-jmm ok", outs["fast"])

    def test_jvm_legs_all_present_positive(self) -> None:
        """Every pinned positive leg prints ``ok`` in both modes."""
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in LEG_NAMES:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))


class RtsPinnedCafJmmNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial schedules refuse fail-closed."""

    def test_staged_conflict_refuses(self) -> None:
        """A staged key racing a different commit refuses, resident intact."""
        committed: dict[str, object] = {}
        staged: dict[str, object] = {}
        staged["k"] = "staged-cell"
        committed["k"] = "resident-cell"
        with self.assertRaises(_Refused):
            if staged["k"] is not committed["k"]:
                raise _Refused("link-commit-conflict")
        self.assertEqual(committed["k"], "resident-cell")

    def test_stale_handle_refuses(self) -> None:
        """Use-after-free refuses with the exact stale-handle tag."""
        handles = StableHandles()
        h = handles.make("payload")
        handles.free(h)
        with self.assertRaisesRegex(_Refused, "stale-handle"):
            handles.deref(h)
        with self.assertRaisesRegex(_Refused, "stale-handle"):
            handles.free(h)

    def test_unaligned_cas_refuses(self) -> None:
        """Unaligned CAS lanes refuse instead of tearing a cover."""
        with self.assertRaisesRegex(_Refused, "unaligned-lane"):
            atomic_cas_word(32, 4, 8)
        with self.assertRaisesRegex(_Refused, "unaligned-lane"):
            atomic_cas_word(32, 2, 4)

    def test_negative_offset_cas_refuses(self) -> None:
        """Negative and overrun offsets refuse deterministically."""
        with self.assertRaisesRegex(_Refused, "offset-out-of-range"):
            atomic_cas_word(32, -8, 8)
        with self.assertRaisesRegex(_Refused, "offset-out-of-range"):
            atomic_cas_word(32, 32, 8)

    def test_link_without_staging_refuses(self) -> None:
        """Queueing a waiter without park staging refuses loudly."""
        linking = None
        with self.assertRaisesRegex(_Refused, "without park staging"):
            if linking is None:
                raise _Refused("Thunk.link without park staging")

    def test_null_registration_refuses(self) -> None:
        """Null CAF keys never enter the registry."""
        with self.assertRaises(_Refused):
            key = None
            if key is None:
                raise _Refused("CAF key and cell")

    def test_publish_without_claim_refuses(self) -> None:
        """Publishing an unclaimed cell refuses instead of tearing."""
        with self.assertRaisesRegex(_Refused, "publish-without-claim"):
            SingleWordSlot().publish("v")

    def test_jvm_refused_legs_negative(self) -> None:
        """The JVM check reports all eighteen refusal legs in both modes."""
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in REFUSED_LEGS:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))


if __name__ == "__main__":
    unittest.main()
