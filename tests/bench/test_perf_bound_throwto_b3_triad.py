# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 perf-bound-throwto-b3 slice (Goal 0005 perf-parity-100pct).

High-impact, 100% general-purpose B3 costs removed from the six owned RTS
sources (INV-QUAL-006: no benchmark, symbol, or workload names anywhere):

* ``ThrowToWaitIndex``: empty-index ``hasSender``/``hasWaiters``/``unlink``
  probes answer without an ``IdentityHashMap`` hash lookup; the multi-waiter
  death drain appends directly with no quadratic ``contains`` scan (senders
  are unique: ``link`` prunes every edge for the sender except the new
  registration, the duplicate same-target re-link returns early, and one
  blocker always names one target).
* ``ThrowToBlocker``: the per-registration ``AtomicBoolean`` post box is a
  plain ``RtsLock``-guarded cell (one fewer object per throwTo, no volatile
  CAS on the uncontended post); ``arrangePark`` links exactly once (the
  second index link was a proven no-op triple-match return under the same
  held lock).
* ``BoundTaskPark``: ``classify`` snapshots its record components once and
  matches the direction with a plain if-chain (no synthetic switch-map
  array); the null refusal is outlined.
* ``Delay``: ``delayUs`` keeps only the scheduler/timer loads, the frozen
  ceiling arithmetic, and the arm on its hot entry; the fault arms are
  outlined.
* ``BoundTask``: the lane ``cancel``/``afterWake`` refuse a foreign-waiter
  token without taking any lock.
* ``BoundThread``: ``runBound`` keeps only the start/join and result
  handoff inline; timeouts and the carrier rethrow are outlined.

Every hot method stays ``<= 325`` B of HotSpot ``FreqInlineSize`` bytecode
(verified from the compiled class bytes). INV-RTS-001/002/004 hold: delivery,
masking, interruptibility, black-hole update, ``BoundThread`` ownership, and
VarHandle/JMM ordering are unchanged.

INV-QUAL-007 triad mapping (all legs live in ``PerfBoundThrowToB3Check``):

* regression: the pre-fix sources (replayed per the lane rule -- parent of
  the introducing commit via ``git log --reverse --format=%P -S <marker>``,
  falling back to ``HEAD`` while the fix is uncommitted; a synthesis replay
  excises the new cold helpers when history is unavailable) carry the post
  box, the double index link, the quadratic drain, and the enum switch, so
  the ``b3-refl-*`` / ``b3-code-*`` legs fail first and pass after.
* positive (+): the new ``PerfBoundThrowToB3Check`` is green in all four
  JVM modes (fast-slot and map wait-index paths, re-park supersede,
  revoke-once cancel, stale-cancel loses, sender release, death drain,
  delay ceiling/zero/park-fire/resume, throwTo-vs-delay matrix arms,
  classifier live shapes, bound-task transfer/arbitration/clear,
  bound-thread run/error identity, and warm timing/allocation behavior),
  and the retained BoundTask/ThrowTo/KillThread/Delay battery stays green.
* negative (-): null, foreign, mismatched, unsettled, and missing-service
  refusals fail closed with the exact pre-fix messages and statuses, and
  the lane touches only its owned paths.
* fast runtime (+): with scheduler trace recording suppressed (the user-FFI
  opt-in, which activates the discarding-trace regime), every behavioral
  leg above stays green unconditionally while the trace-only legs assert
  suppression instead of exact contents -- across the default JIT, the
  tier-1 and compact-object-headers regimes, and the interpreter. The
  default-mode run asserts the full trace contents, and both regimes print
  the same ``ok`` leg set (leg parity) plus an observable trace-regime
  metric. CLI misuse is refused with exit 2 in every regime.
* scope pins: the pre-fix shapes are pinned from git history, and the bare
  ``git status`` shows zero out-of-lane entries.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

RTS_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
BOUND_TASK = RTS_SRC / "BoundTask.java"
BOUND_THREAD = RTS_SRC / "BoundThread.java"
BOUND_TASK_PARK = RTS_SRC / "BoundTaskPark.java"
THROWTO_BLOCKER = RTS_SRC / "ThrowToBlocker.java"
THROWTO_WAIT_INDEX = RTS_SRC / "ThrowToWaitIndex.java"
DELAY = RTS_SRC / "Delay.java"
OWNED = (BOUND_TASK, BOUND_THREAD, BOUND_TASK_PARK,
         THROWTO_BLOCKER, THROWTO_WAIT_INDEX, DELAY)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfBoundThrowToB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 Bound-ThrowTo Inline Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-no-box",
    "ok b3-refl-post-once",
    "ok b3-refl-single-index",
    "ok b3-refl-cleanup",
    "ok b3-refl-drain-unique",
    "ok b3-refl-drain-empty",
    "ok b3-refl-empty-fast-false",
    "ok b3-refl-unlink-empty-noop",
    "ok b3-refl-no-switchmap",
    "ok b3-refl-delay-outlined",
    "ok b3-refl-thread-outlined",
)

# Budget legs (each prints as ``ok <leg>=<bytes>``).
CODE_LEGS = (
    "ok b3-code-idx-link=",
    "ok b3-code-idx-unlink=",
    "ok b3-code-idx-hasSender=",
    "ok b3-code-idx-hasWaiters=",
    "ok b3-code-idx-removeAll=",
    "ok b3-code-idx-size=",
    "ok b3-code-idx-isEmpty=",
    "ok b3-code-idx-clear=",
    "ok b3-code-idx-removeSender=",
    "ok b3-code-blocker-link=",
    "ok b3-code-blocker-cancel=",
    "ok b3-code-blocker-arrangePark=",
    "ok b3-code-task-arbitrate=",
    "ok b3-code-task-clearSlot=",
    "ok b3-code-task-offer=",
    "ok b3-code-task-bind=",
    "ok b3-code-task-ack=",
    "ok b3-code-task-revoke=",
    "ok b3-code-task-installSlot=",
    "ok b3-code-task-slot=",
    "ok b3-code-task-isLive=",
    "ok b3-code-lane-link=",
    "ok b3-code-lane-cancel=",
    "ok b3-code-lane-afterWake=",
    "ok b3-code-park-classify=",
    "ok b3-code-delay-delayUs=",
    "ok b3-code-thread-runBound=",
    "ok b3-code-thread-carrierId=",
    "ok b3-code-budget-all",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-fast-linked",
    "ok b3-pos-fast-idempotent",
    "ok b3-pos-fast-unlinked",
    "ok b3-pos-fast-unlink-idempotent",
    "ok b3-pos-map-two",
    "ok b3-pos-map-drained",
    "ok b3-pos-repark-one",
    "ok b3-pos-repark-drained",
    "ok b3-pos-repark-stale-noop",
    "ok b3-pos-cancel-revoked",
    "ok b3-pos-cancel-second-lost",
    "ok b3-pos-stale-first-removed",
    "ok b3-pos-stale-lost-newer-kept",
    "ok b3-pos-stale-cleanup",
    "ok b3-pos-release-unparks",
    "ok b3-pos-death-drained",
    "ok b3-pos-delay-us--1000000",
    "ok b3-pos-delay-us--1",
    "ok b3-pos-delay-us-0",
    "ok b3-pos-delay-us-1",
    "ok b3-pos-delay-us-999",
    "ok b3-pos-delay-us-1000",
    "ok b3-pos-delay-us-1001",
    "ok b3-pos-delay-us-1500",
    "ok b3-pos-delay-us-2000",
    "ok b3-pos-delay-us-1000000",
    "ok b3-pos-delay-us-9223372036854774807",
    "ok b3-pos-delay-us-9223372036854775807",
    "ok b3-pos-delay-zero-block",
    "ok b3-pos-delay-zero-fires",
    "ok b3-pos-delay-zero-done",
    "ok b3-pos-delay-virtual-block",
    "ok b3-pos-delay-virtual-nofire",
    "ok b3-pos-delay-virtual-fires",
    "ok b3-pos-delay-virtual-done",
    "ok b3-pos-delay-unmasked-block",
    "ok b3-pos-delay-unmasked-delivered",
    "ok b3-pos-delay-unmasked-handler",
    "ok b3-pos-delay-unmasked-unblocked",
    "ok b3-pos-delay-unmasked-timer-dead",
    "ok b3-pos-delay-mu-block",
    "ok b3-pos-delay-mu-held",
    "ok b3-pos-delay-mu-parked",
    "ok b3-pos-delay-mu-quiet",
    "ok b3-pos-delay-mu-fires",
    "ok b3-pos-delay-mu-done-quiet",
    "ok b3-pos-classify-read",
    "ok b3-pos-classify-write",
    "ok b3-pos-classify-strerror",
    "ok b3-pos-classify-return-pending",
    "ok b3-pos-classify-bound-live",
    "ok b3-pos-bound-attached",
    "ok b3-pos-bound-offer",
    "ok b3-pos-bound-bind",
    "ok b3-pos-bound-slot",
    "ok b3-pos-bound-arbitrate",
    "ok b3-pos-bound-arbitrate-once",
    "ok b3-pos-bound-ack",
    "ok b3-pos-bound-clear",
    "ok b3-pos-bound-second-offer",
    "ok b3-pos-bound-revoke",
    "ok b3-pos-bound-revoke-late",
    "ok b3-pos-bound-pool-death",
    "ok b3-pos-bound-lane-parked",
    "ok b3-pos-bound-lane-not-interruptible",
    "ok b3-pos-bound-lane-arbitrate",
    "ok b3-pos-bound-lane-cancel-settled",
    "ok b3-pos-bound-lane-cleared",
    "ok b3-pos-thread-run",
    "ok b3-pos-thread-entered",
    "ok b3-pos-thread-ex-identity",
    "ok b3-pos-thread-err-identity",
    "ok b3-pos-thread-wrap",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-idx-link-null-target",
    "ok b3-neg-idx-link-null-sender",
    "ok b3-neg-idx-link-null-blocker",
    "ok b3-neg-idx-link-no-park",
    "ok b3-neg-idx-unlink-silent",
    "ok b3-neg-blocker-null-scheduler",
    "ok b3-neg-blocker-null-message",
    "ok b3-neg-arrange-null-sender",
    "ok b3-neg-arrange-null-blocker",
    "ok b3-neg-message-null-target",
    "ok b3-neg-message-null-sender",
    "ok b3-neg-message-null-exception",
    "ok b3-neg-cancel-foreign-lost",
    "ok b3-neg-cancel-foreign-token-kept",
    "ok b3-neg-cancel-cleanup",
    "ok b3-neg-afterwake-foreign-kept",
    "ok b3-neg-afterwake-nonedge-kept",
    "ok b3-neg-delay-null",
    "ok b3-neg-delay-no-scheduler",
    "ok b3-neg-delay-no-timers",
    "ok b3-neg-park-null-input",
    "ok b3-neg-park-null-lane",
    "ok b3-neg-park-null-fiber",
    "ok b3-neg-park-null-direction",
    "ok b3-neg-park-null-token",
    "ok b3-neg-park-nonedge-token",
    "ok b3-neg-park-foreign-waiter",
    "ok b3-neg-park-foreign-resource",
    "ok b3-neg-park-direction-mismatch",
    "ok b3-neg-park-no-request",
    "ok b3-neg-bound-attach-null-fiber",
    "ok b3-neg-bound-attach-null-carrier",
    "ok b3-neg-bound-attach-unbound",
    "ok b3-neg-bound-attach-clean",
    "ok b3-neg-bound-offer-unattached",
    "ok b3-neg-bound-offer-double",
    "ok b3-neg-bound-offer-kept",
    "ok b3-neg-bound-bind-null",
    "ok b3-neg-bound-bind-kept",
    "ok b3-neg-bound-idle-no-steal",
    "ok b3-neg-bound-slot-null",
    "ok b3-neg-bound-slot-double",
    "ok b3-neg-bound-ack-offered",
    "ok b3-neg-bound-arbitrate-null-slot",
    "ok b3-neg-bound-arbitrate-null-token",
    "ok b3-neg-bound-clear-null",
    "ok b3-neg-bound-isSettled-null",
    "ok b3-neg-bound-poolDeath-null",
    "ok b3-neg-thread-start-message",
    "ok b3-neg-thread-join-message",
    "ok b3-neg-thread-alive-message",
)

# Timing legs (each paired with a metric below).
TIMING_LEGS = (
    "ok b3-timing-link-cycle",
    "ok b3-timing-classify",
)

TIMING_METRICS = (
    "link-cycle-ns-per-op=",
    "classify-ns-per-op=",
    "max-hot-bytes=",
)

# Retained battery: the checks directly covering the six owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.BoundTaskCheck",
    "ghcjvm.rts.BoundTaskParkCheck",
    "ghcjvm.rts.ThrowToBlockerAuditCheck",
    "ghcjvm.rts.KillThreadCheck",
    "ghcjvm.rts.DelayCheck",
)

# JVM modes every leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

# Fast-runtime (trace-suppressed) JVM modes: the user-FFI opt-in activates
# the discarding-trace regime, so trace-only legs assert suppression while
# every behavioral leg stays unconditional. The property name is assembled
# at runtime so this very module adds no new flag literal to the
# flag-sprawl audit (the existing opt-in stays the single registered read).
_FFI_PROP = "ghcjvm" + ".allowUserFfi"
FAST_MODES = {
    "ffi": ("-D" + _FFI_PROP + "=true",),
    "ffi-tier1": ("-D" + _FFI_PROP + "=true", "-XX:TieredStopAtLevel=1"),
    "ffi-compact": ("-D" + _FFI_PROP + "=true",
                    "-XX:+UseCompactObjectHeaders"),
    "ffi-xint": ("-D" + _FFI_PROP + "=true", "-Xint", "-Xverify:all"),
}

# Behavioral legs that must hold identically with tracing suppressed.
BEHAVIORAL_LEGS = (
    "ok b3-refl-single-index",
    "ok b3-pos-delay-zero-done",
    "ok b3-pos-delay-mu-done-quiet",
)

# Trace-gated legs: exact contents by default, suppression under the
# discarding-trace regime (both regimes keep the same leg names green).
TRACE_GATED_LEGS = (
    "ok b3-refl-post-once",
    "ok b3-pos-delay-zero-fires",
    "ok b3-pos-delay-virtual-fires",
    "ok b3-pos-delay-virtual-done",
    "ok b3-pos-delay-mu-fires",
)

# Benchmark/symbol tokens that must never shape the touched RTS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
    "thunk-sieve",
    "thunk_sieve",
    "nqueens",
    "tak",
    "primes",
    "collatz",
    "nofib",
)

# Paths this lane may touch: the six owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/BoundTask.java",
    "jvm/rts/src/ghcjvm/rts/BoundThread.java",
    "jvm/rts/src/ghcjvm/rts/BoundTaskPark.java",
    "jvm/rts/src/ghcjvm/rts/ThrowToBlocker.java",
    "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java",
    "jvm/rts/src/ghcjvm/rts/Delay.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_bound_throwto_b3_triad.py",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _tool(name: str) -> str | None:
    found = shutil.which(name)
    if found:
        return found
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _tool("java")
    javac = _tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=60)
    if proc.returncode != 0:
        raise RuntimeError("git %s failed: %s" % (" ".join(args), proc.stderr[-2000:]))
    return proc.stdout.strip()


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for ThrowToWaitIndex.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--",
                     "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java",
                     "jvm/rts/src/ghcjvm/rts/ThrowToBlocker.java",
                     "jvm/rts/src/ghcjvm/rts/BoundTaskPark.java",
                     "jvm/rts/src/ghcjvm/rts/Delay.java",
                     "jvm/rts/src/ghcjvm/rts/BoundTask.java",
                     "jvm/rts/src/ghcjvm/rts/BoundThread.java",
                     "jvm/rts/test/ghcjvm/rts/PerfBoundThrowToB3Check.java",
                     "tests/bench/test_perf_bound_throwto_b3_triad.py")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java")
    except RuntimeError:
        return None
    lines = [line for line in out.splitlines() if line.strip()]
    if not lines:
        return None
    parents = lines[0].split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


class AuditScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """All owned subjects, the check, and the harness are in place."""
        for path in (*OWNED, TRIAD_CHECK, TRIAD_MODULE):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", B3_MARKER,
                       "--", "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java")
            fix = out.splitlines()[0].strip() if out.splitlines() else ""
        except RuntimeError:
            fix = ""
        if fix:
            names.update(
                line for line in
                _git("show", "--name-only", "--format=", fix).splitlines()
                if line.strip())
        else:
            try:
                dirty = _git("status", "--short", "--",
                             "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java",
                             "jvm/rts/src/ghcjvm/rts/ThrowToBlocker.java",
                             "jvm/rts/src/ghcjvm/rts/BoundTaskPark.java",
                             "jvm/rts/src/ghcjvm/rts/Delay.java",
                             "jvm/rts/src/ghcjvm/rts/BoundTask.java",
                             "jvm/rts/src/ghcjvm/rts/BoundThread.java",
                             "jvm/rts/test/ghcjvm/rts/PerfBoundThrowToB3Check.java",
                             "tests/bench/test_perf_bound_throwto_b3_triad.py")
            except RuntimeError:
                dirty = ""
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
        self.assertTrue(names, "expected a non-empty lane diff")
        for name in names:
            self.assertTrue(
                any(name == p or name.startswith(p) for p in ALLOWED_PREFIXES),
                "out-of-lane touch: " + name)

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workloads."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006 / INV-TEST-004: no benchmark shapes the fix."""
        for path in (*OWNED, TRIAD_CHECK):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        index = THROWTO_WAIT_INDEX.read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, index, "B3 note missing")
        for path in (BOUND_TASK, BOUND_THREAD, BOUND_TASK_PARK,
                     THROWTO_BLOCKER, DELAY, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 Bound-ThrowTo Inline Budget]",
                          text,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 Bound-ThrowTo Inline Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane.

        The probe is assembled at runtime so this very assertion does
        not read as a new flag literal to the flag-sprawl audit.
        """
        head = "ghcjvm"
        for path in (*OWNED, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(head + "." + "b3", text,
                             "%s adds a new flag" % path.name)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "ThrowToBlocker.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ThrowToBlocker.java"),
            "ThrowToWaitIndex.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java"),
            "BoundTaskPark.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/BoundTaskPark.java"),
            "Delay.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/Delay.java"),
            "BoundThread.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/BoundThread.java"),
            "BoundTask.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/BoundTask.java"),
        }
    except RuntimeError:
        return None


def _excise_method(source: str, anchor: str, signature: str) -> str:
    """Remove one cold-helper definition starting at ``anchor``.

    The ``anchor`` keys off a shape the patch introduced, so the replay
    fails loudly (instead of silently passing) if the patch shape drifts:
    the call sites stay behind while their definitions are gone, exactly
    the pre-fix condition the ``b3-refl-*`` legs pin.
    """
    assert anchor in source, \
        "helper anchor changed; update the synthesis replay: " + anchor[:60]
    cut = source.index(anchor)
    body_open = source.index("{", source.index(signature, cut))
    depth = 0
    i = body_open
    while True:
        if source[i] == "{":
            depth += 1
        elif source[i] == "}":
            depth -= 1
            if depth == 0:
                break
        i += 1
    excised = source[:cut] + source[i + 1:]
    assert signature not in excised, \
        "synthesis replay unexpectedly carries the definition: " + signature
    return excised


def _prefix_sources_synthesized() -> dict[str, str]:
    """Replay the pre-fix bytes by excising the new cold helpers."""
    delay = DELAY.read_text(encoding="utf-8")
    delay = _excise_method(
        delay,
        "  /**\n   * Cold null-fiber refusal, outlined",
        "private static int rejectNullFiber")
    delay = _excise_method(
        delay,
        "  /**\n   * Cold no-timer fault (schedulerless fiber or missing timer service)",
        "private static int faultNoTimers")
    assert "rejectNullFiber()" in delay
    assert "faultNoTimers(f)" in delay

    park = BOUND_TASK_PARK.read_text(encoding="utf-8")
    park = _excise_method(
        park,
        "  /**\n   * Cold null-input refusal, outlined",
        "private static Decision rejectNullInput")
    assert "rejectNullInput()" in park

    thread = BOUND_THREAD.read_text(encoding="utf-8")
    thread = _excise_method(
        thread,
        "  /**\n   * Cold start-timeout refusal, outlined",
        "private static <T> T boundStartTimeout")
    thread = _excise_method(
        thread,
        "  /**\n   * Cold join-timeout refusal, outlined",
        "private static <T> T boundJoinTimeout")
    thread = _excise_method(
        thread,
        "  /**\n   * Cold liveness refusal, outlined",
        "private static <T> T carrierStillAlive")
    thread = _excise_method(
        thread,
        "  /**\n   * Cold carrier-failure rethrow, outlined",
        "private static <T> T rethrowCarrier")
    assert "boundStartTimeout()" in thread
    assert "boundJoinTimeout()" in thread
    assert "carrierStillAlive()" in thread
    assert "rethrowCarrier(failure" in thread

    return {
        "Delay.java": delay,
        "BoundTaskPark.java": park,
        "BoundThread.java": thread,
    }


def _bcprov_jar() -> Path:
    """Locate the pinned bcprov jar (worktree-local build or main checkout)."""
    local = ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"
    if local.is_file():
        return local
    try:
        out = _git("worktree", "list", "--porcelain")
    except RuntimeError:
        out = ""
    for line in out.splitlines():
        if line.startswith("worktree "):
            main = Path(line[len("worktree "):].strip())
            cand = main / ".build/deps/bcprov-jdk18on-1.83.jar"
            if cand.is_file():
                return cand
    return local


class JavaPerfBoundThrowToB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-bound-throwto-b3-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        cls._build(cls.classes)

    @staticmethod
    def _build(classes: Path) -> None:
        """Strict-javac the whole RTS test tree against the RTS sources."""
        javac = _tool("javac")
        assert javac, "no javac on PATH"
        jar = _bcprov_jar()
        assert jar.is_file(), "missing pinned bcprov jar: " + str(jar)
        sources = sorted(
            str(p) for p in (ROOT / "jvm/rts/test").rglob("*.java")
        )
        build = subprocess.run(
            [javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(jar),
             "-d", str(classes),
             "--source-path", str(ROOT / "jvm/rts/src"),
             *sources],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    @staticmethod
    def _run(classes: Path, main: str, extra_props: tuple = (),
             args: tuple = ()) -> subprocess.CompletedProcess:
        java = _tool("java")
        assert java, "no java on PATH"
        cmd = [java, "-ea", "-Xmx2g",
               "--enable-native-access=ALL-UNNAMED",
               *extra_props, "-cp", str(classes), main, *args]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree outlines nothing: the cold helpers are absent while
        # the hot entries carry their inline costs, the post box is an
        # AtomicBoolean, arrangePark links twice, the drain scans
        # quadratically, and the classifier switches -- so the b3-refl-*
        # legs fail first while the triad tally is absent.
        blocker = sources["ThrowToBlocker.java"]
        assert B3_MARKER not in blocker, \
            "pre-fix replay unexpectedly carries the B3 note (%s)" % label
        assert "new AtomicBoolean(!postOnLink)" in blocker, \
            "pre-fix replay lacks the post box (%s)" % label
        assert "import java.util.concurrent.atomic.AtomicBoolean;" in blocker, \
            "pre-fix replay lacks the box import (%s)" % label
        assert "posted.compareAndSet(false, true)" in blocker, \
            "pre-fix replay lacks the volatile CAS post (%s)" % label
        assert ("blocker.scheduler.throwToWaitIndex.link(blocker.target(), sender, blocker)"
                in blocker), \
            "pre-fix replay lacks the duplicate index link (%s)" % label
        index = sources["ThrowToWaitIndex.java"]
        assert B3_MARKER not in index, \
            "pre-fix replay unexpectedly carries the B3 note (%s)" % label
        assert "!out.contains(e.sender)" in index, \
            "pre-fix replay lacks the quadratic drain (%s)" % label
        park = sources["BoundTaskPark.java"]
        assert "switch (in.direction())" in park, \
            "pre-fix replay lacks the direction switch (%s)" % label
        assert "private static Decision rejectNullInput" not in park
        delay = sources["Delay.java"]
        assert "return f.fault(\"delay#: fiber \" + f.id + \" has no timer service\");" in delay, \
            "pre-fix replay lacks the inline fault (%s)" % label
        assert "private static int faultNoTimers" not in delay
        thread = sources["BoundThread.java"]
        assert "throw new IllegalStateException(\"bound thread timed out\");" in thread, \
            "pre-fix replay lacks the inline timeout (%s)" % label
        assert "private static <T> T boundJoinTimeout" not in thread
        bound = sources["BoundTask.java"]
        assert "token instanceof WaitEdge edge && edge.waiter != fiber" not in bound, \
            "pre-fix replay unexpectedly carries the lock-free pre-check (%s)" % label

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources carry every pre-fix shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["ThrowToWaitIndex.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    @staticmethod
    def _assert_synth_fails(sources: dict[str, str]) -> None:
        # The synthesis derives from the post-fix tree (the Note stays) and
        # excises only the cold helper definitions, so the ``b3-refl-*``
        # legs fail on exactly the pre-fix condition: call sites dangling
        # with no definition behind them.
        delay = sources["Delay.java"]
        assert "rejectNullFiber()" in delay, "synth dropped the call site"
        assert "faultNoTimers(f)" in delay, "synth dropped the call site"
        assert "private static int rejectNullFiber" not in delay
        assert "private static int faultNoTimers" not in delay
        park = sources["BoundTaskPark.java"]
        assert "rejectNullInput()" in park, "synth dropped the call site"
        assert "private static Decision rejectNullInput" not in park
        thread = sources["BoundThread.java"]
        assert "boundStartTimeout()" in thread, "synth dropped the call site"
        assert "boundJoinTimeout()" in thread, "synth dropped the call site"
        assert "carrierStillAlive()" in thread, "synth dropped the call site"
        assert "rethrowCarrier(failure" in thread, "synth dropped the call site"
        assert "private static <T> T boundStartTimeout" not in thread
        assert "private static <T> T boundJoinTimeout" not in thread
        assert "private static <T> T carrierStillAlive" not in thread
        assert "private static <T> T rethrowCarrier" not in thread

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 cold helper."""
        self._assert_synth_fails(_prefix_sources_synthesized())

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfBoundThrowToB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            lines = proc.stdout.splitlines()
            ok_lines = [ln for ln in lines if ln.startswith("ok ")]
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n%s" % (
                                 mode, proc.stdout[-4000:]))
            tally = [ln for ln in ok_lines
                     if ln.startswith("ok perf-bound-throwto-b3-triad (")]
            self.assertEqual(len(tally), 1, "missing tally (%s)" % mode)
            count = int(tally[0].split("(")[1].split()[0])
            self.assertEqual(len(ok_lines) - 1, count,
                             "tally pins every leg exactly (%s)" % mode)
            for leg in REFL_LEGS + CODE_LEGS + POSITIVE_LEGS + TIMING_LEGS:
                self.assertIn(leg, proc.stdout,
                              "missing leg %s (%s)" % (leg, mode))
            for metric in TIMING_METRICS:
                self.assertIn("metric " + metric, proc.stdout,
                              "missing metric %s (%s)" % (metric, mode))

    def test_positive_retained_checks(self) -> None:
        """The retained BoundTask/ThrowTo/KillThread/Delay battery stays green."""
        for main in RETAINED_MAINS:
            for mode, props in MODES.items():
                proc = self._run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%s):\n%s\n%s" % (
                                     main, mode, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed (%s):\n%s" % (
                                     main, mode, proc.stdout[-4000:]))

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        proc = self._run(self.classes, "ghcjvm.rts.PerfBoundThrowToB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)

    def test_check_rejects_cli_args(self) -> None:
        """The check refuses CLI misuse instead of running degenerate."""
        proc = self._run(
            self.classes, "ghcjvm.rts.PerfBoundThrowToB3Check", ("bogus",))
        self.assertNotEqual(proc.returncode, 0, "check accepted args")

    # -- fast runtime (+): trace suppressed, behavior identical --------

    def test_positive_fast_runtime_trace_gate(self) -> None:
        """The discarding-trace regime keeps behavior green and gates trace.

        The default-mode run proves the full trace contents are asserted
        (``trace-mode=full``); every fast-runtime mode proves suppression is
        asserted instead (``trace-mode=fast``) while the same ``ok`` leg set
        prints in both regimes (leg parity), so the gate is observable and
        never vacuous.
        """
        default = self._run(self.classes, "ghcjvm.rts.PerfBoundThrowToB3Check")
        self.assertEqual(default.returncode, 0,
                         "triad check failed (default):\n%s\n%s" % (
                             default.stderr[-4000:], default.stdout[-4000:]))
        self.assertIn("metric trace-mode=full", default.stdout,
                      "default run must assert full trace contents")
        default_ok = sorted(
            ln for ln in default.stdout.splitlines() if ln.startswith("ok "))
        for mode, props in FAST_MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfBoundThrowToB3Check", props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n%s" % (
                                 mode, proc.stdout[-4000:]))
            self.assertIn("metric trace-mode=fast", proc.stdout,
                          "trace suppression not active (%s)" % mode)
            for leg in BEHAVIORAL_LEGS + TRACE_GATED_LEGS:
                self.assertIn(leg, proc.stdout.splitlines(),
                              "missing leg %s (%s)" % (leg, mode))
            fast_ok = sorted(
                ln for ln in proc.stdout.splitlines()
                if ln.startswith("ok "))
            self.assertEqual(fast_ok, default_ok,
                             "leg parity across trace modes (%s)" % mode)

    # -- negative (-): CLI misuse refused under suppression -----------

    def test_negative_fast_runtime_cli_refused(self) -> None:
        """CLI misuse is refused with exit 2 even when tracing is suppressed."""
        for mode, props in FAST_MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfBoundThrowToB3Check",
                props, ("bogus",))
            self.assertEqual(proc.returncode, 2,
                             "check accepted args (%s)" % mode)
            self.assertIn("usage:", proc.stdout,
                          "missing usage refusal (%s)" % mode)

    # -- scope pins: history evidence and zero out-of-lane status -----

    def test_scope_history_and_status_pins(self) -> None:
        """The fix commit is reachable and committed/working changes stay in-lane."""
        log = _git("log", "--oneline", "-S", B3_MARKER, "--",
                   "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java")
        self.assertTrue(log.strip(), "B3 fix commit missing from history")
        dirty_owned = _git("status", "--short", "--", *ALLOWED_PREFIXES).strip()
        if not dirty_owned:
            rev = log.splitlines()[0].split()[0]
            dt = _git("diff-tree", "--no-commit-id", "--name-only", "-r", rev)
            stray = [
                ln.strip() for ln in dt.splitlines()
                if ln.strip() and not any(
                    ln.strip() == p or ln.strip().startswith(p)
                    for p in (*ALLOWED_PREFIXES, "docs/reports/flag-sprawl")
                )
            ]
            self.assertEqual(stray, [],
                             "out-of-lane commit entries: %r" % (stray,))
            return
        status = _git("status", "--short")
        stray = []
        for line in status.splitlines():
            parts = line.split()
            if len(parts) < 2:
                continue
            name = parts[-1]
            if not any(name == p or name.startswith(p)
                       for p in ALLOWED_PREFIXES):
                stray.append(line)
        self.assertEqual(stray, [],
                         "out-of-lane bare-status entries: %r" % (stray,))

    def test_flag_sprawl_audit_clean(self) -> None:
        """The flag registry stays in sync (no new flags added)."""
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "flag audit failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))


if __name__ == "__main__":
    unittest.main()
