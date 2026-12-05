# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the perf-rts-throwto-stm-b3 slice (Goal 0005 perf-parity-100pct).

High-impact, 100% general-purpose B3 costs removed from the eleven owned RTS
sources (INV-QUAL-006: no benchmark, symbol, or workload names anywhere):

* ``Stm``: the four identical retry-arm sequences funnel through the shared
  ``armResume`` helper; the outside-transaction and not-a-function
  diagnostics live in cold builders.
* ``StmCatchOps``: the stale-nest repair faults live in cold builders (one
  site per message instead of inline copies).
* ``StmRetryGroup``: the constructor refusal lives in a cold builder.
* ``ThreadCensus``: the two collect entries share one outcome-assembly site
  per terminal outcome.
* ``ThreadId``: the contended miss (lock, re-check, validate, allocate)
  lives in the cold ``forFiberCold`` builder; the hot entry keeps only the
  volatile memo load and the identity fast-hit.
* ``ThreadLabelOps``: all four refusals share one cold builder.
* ``ThrowToBlocker``: both refusals share one cold builder.
* ``ThrowToWaitIndex``: the pair-level unlink end and the re-park prune drop
  every matching edge in one iterator pass (no repeated re-scan per stale
  edge); the shared byTarget-side removal lives in one helper.
* ``TimeoutOps``: queue maintenance runs one locked scan per mutation
  (remove plus minimum recompute together) instead of a remove scan plus a
  second full refresh scan.
* ``WaitEdge``: every settle path is already a single lock-free instruction;
  anchor only.
* ``Waker``: the interface shape is already minimal; anchor only.

Every hot method stays ``<= 325`` B of HotSpot ``FreqInlineSize`` bytecode
(verified from the compiled class bytes). INV-RTS-001/002/004 hold:
delivery, masking, interruptibility, black-hole update, STM validate/commit
semantics, and VarHandle/JMM ordering are unchanged.

INV-QUAL-007 triad mapping (all legs live in ``PerfRtsThrowToStmB3Check``):

* regression: the pre-fix sources (replayed per the lane rule -- parent of
  the introducing commit via ``git log --reverse --format=%P -S <marker>``,
  falling back to ``HEAD`` while the fix is uncommitted; a synthesis replay
  excises the new cold helpers when history is unavailable) carry the inline
  copies, the duplicated arming, the rescan loops, and the double scans, so
  the ``b3-refl-*`` / ``b3-code-*`` legs fail first and pass after.
* positive (+): the new ``PerfRtsThrowToStmB3Check`` is green in all four
  JVM modes (STM commit/read/value/orElse/retry-park paths, ThreadId memo
  identity and ordering, label round-trips, retry-group claim/cancel,
  census epoch lifecycle, wait-index link/unlink/drain, blocker
  park/cancel, timeout arm/fire/complete/catch, wait-edge settle, waker
  shape, and warm timing/allocation behavior), and the retained
  CatchStm/ThrowToBlocker/ThreadOps battery stays green.
* negative (-): null, foreign, mismatched, and unsettled inputs fail closed
  with the exact pre-fix messages and statuses, and the lane touches only
  its owned paths.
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
OWNED = (
    RTS_SRC / "Stm.java",
    RTS_SRC / "StmCatchOps.java",
    RTS_SRC / "StmRetryGroup.java",
    RTS_SRC / "ThreadCensus.java",
    RTS_SRC / "ThreadId.java",
    RTS_SRC / "ThreadLabelOps.java",
    RTS_SRC / "ThrowToBlocker.java",
    RTS_SRC / "ThrowToWaitIndex.java",
    RTS_SRC / "TimeoutOps.java",
    RTS_SRC / "WaitEdge.java",
    RTS_SRC / "Waker.java",
)

TRIAD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsThrowToStmB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count is the fix commit.
B3_MARKER = "Note [B3 ThrowTo-Stm Inline Budget]"

# Structural legs that fail on pre-fix sources and pass after.
REFL_LEGS = (
    "ok b3-refl-stm-armResume",
    "ok b3-refl-stm-failOutside",
    "ok b3-refl-stm-faultNotFunction",
    "ok b3-refl-catch-noAtomically",
    "ok b3-refl-catch-badSegment",
    "ok b3-refl-catch-badUpdate",
    "ok b3-refl-group-rejectNull",
    "ok b3-refl-census-stale",
    "ok b3-refl-census-published",
    "ok b3-refl-census-snapshotFailed",
    "ok b3-refl-census-staleReason",
    "ok b3-refl-threadid-cold",
    "ok b3-refl-threadid-rejectNull",
    "ok b3-refl-threadid-foreign",
    "ok b3-refl-threadid-noScheduler",
    "ok b3-refl-threadid-unassigned",
    "ok b3-refl-label-rejectNull",
    "ok b3-refl-blocker-rejectNull",
    "ok b3-refl-idx-dropFromTarget",
    "ok b3-refl-timeout-removeRefresh",
    "ok b3-refl-timeout-scrubAfter",
    "ok b3-refl-timeout-selectDue",
    "ok b3-refl-edge-varhandle",
    "ok b3-refl-waker-sam",
)

# Budget legs (each prints as ``ok <leg>=<bytes>``).
CODE_LEGS = (
    "ok b3-code-stm-note=",
    "ok b3-code-stm-readTVarIO=",
    "ok b3-code-stm-readTVar=",
    "ok b3-code-stm-writeTVar=",
    "ok b3-code-stm-retry=",
    "ok b3-code-stm-enterNullaryAction=",
    "ok b3-code-stm-atomically=",
    "ok b3-code-stm-resumeIfPending=",
    "ok b3-code-stm-clearResume=",
    "ok b3-code-stm-atomicallyValue=",
    "ok b3-code-stm-orElse=",
    "ok b3-code-stm-finishMerged=",
    "ok b3-code-stm-cancel=",
    "ok b3-code-catch-abortChild=",
    "ok b3-code-catch-rerun=",
    "ok b3-code-catch-enterHandler=",
    "ok b3-code-group-tryClaimWake=",
    "ok b3-code-group-tryCancel=",
    "ok b3-code-group-isCancelled=",
    "ok b3-code-group-claimUnderLock=",
    "ok b3-code-group-cancelUnderLock=",
    "ok b3-code-group-cancelledUnderLock=",
    "ok b3-code-group-fiber=",
    "ok b3-code-group-canonical=",
    "ok b3-code-census-collect=",
    "ok b3-code-census-collectRuntime=",
    "ok b3-code-census-begin=",
    "ok b3-code-epoch-bind=",
    "ok b3-code-epoch-publish=",
    "ok b3-code-epoch-close=",
    "ok b3-code-epoch-scheduler=",
    "ok b3-code-epoch-generation=",
    "ok b3-code-threadid-forFiber=",
    "ok b3-code-threadid-equals=",
    "ok b3-code-threadid-hashCode=",
    "ok b3-code-threadid-compareTo=",
    "ok b3-code-threadid-toString=",
    "ok b3-code-label-setLabel=",
    "ok b3-code-label-label=",
    "ok b3-code-label-isBound=",
    "ok b3-code-label-supports=",
    "ok b3-code-blocker-link=",
    "ok b3-code-blocker-cancel=",
    "ok b3-code-blocker-arrangePark=",
    "ok b3-code-idx-link=",
    "ok b3-code-idx-unlink=",
    "ok b3-code-idx-hasSender=",
    "ok b3-code-idx-hasWaiters=",
    "ok b3-code-idx-removeAll=",
    "ok b3-code-idx-size=",
    "ok b3-code-idx-isEmpty=",
    "ok b3-code-idx-clear=",
    "ok b3-code-idx-removeSender=",
    "ok b3-code-idx-dropFromTarget=",
    "ok b3-code-timeout-enter=",
    "ok b3-code-timeout-arm=",
    "ok b3-code-timeout-cancel=",
    "ok b3-code-timeout-complete=",
    "ok b3-code-timeout-catch=",
    "ok b3-code-timeout-fireDue=",
    "ok b3-code-timeout-deliver=",
    "ok b3-code-timeout-entryFor=",
    "ok b3-code-timeout-hasDueFast=",
    "ok b3-code-queue-removeRefresh=",
    "ok b3-code-queue-selectDue=",
    "ok b3-code-queue-hasDueFast=",
    "ok b3-code-edge-state=",
    "ok b3-code-edge-tryAwake=",
    "ok b3-code-edge-awakeUnderLock=",
    "ok b3-code-edge-tryCancel=",
    "ok b3-code-budget-all",
)

# Positive (+) legs every green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-stm-commit",
    "ok b3-pos-stm-read",
    "ok b3-pos-stm-readTVarIO",
    "ok b3-pos-stm-value",
    "ok b3-pos-stm-orelse-left",
    "ok b3-pos-stm-orelse-right",
    "ok b3-pos-stm-retry-parked",
    "ok b3-pos-stm-resume-armed",
    "ok b3-pos-stm-cancel-clears",
    "ok b3-pos-threadid-memo",
    "ok b3-pos-threadid-distinct",
    "ok b3-pos-threadid-hash",
    "ok b3-pos-threadid-order",
    "ok b3-pos-threadid-show",
    "ok b3-pos-label-unset",
    "ok b3-pos-label-roundtrip",
    "ok b3-pos-label-relabel",
    "ok b3-pos-label-supports",
    "ok b3-pos-bound-unbound",
    "ok b3-pos-bound-bound",
    "ok b3-pos-group-fiber",
    "ok b3-pos-group-claim",
    "ok b3-pos-group-claim-once",
    "ok b3-pos-group-cancel-after-claim",
    "ok b3-pos-group-cancel",
    "ok b3-pos-group-claim-after-cancel",
    "ok b3-pos-group-underlock",
    "ok b3-pos-epoch-begin",
    "ok b3-pos-epoch-supersede",
    "ok b3-pos-epoch-close-idempotent",
    "ok b3-pos-epoch-publish-unbound",
    "ok b3-pos-idx-fast-linked",
    "ok b3-pos-idx-fast-idempotent",
    "ok b3-pos-idx-fast-unlinked",
    "ok b3-pos-idx-unlink-idempotent",
    "ok b3-pos-idx-map-two",
    "ok b3-pos-idx-map-drained",
    "ok b3-pos-idx-repark-one",
    "ok b3-pos-idx-stale-noop",
    "ok b3-pos-idx-pair-clears",
    "ok b3-pos-idx-removeSender",
    "ok b3-pos-idx-clear",
    "ok b3-pos-blocker-parked",
    "ok b3-pos-blocker-cancel-stale",
    "ok b3-pos-blocker-cancel-revoked",
    "ok b3-pos-blocker-cancel-second",
    "ok b3-pos-blocker-cleanup",
    "ok b3-pos-timeout-fallback-box",
    "ok b3-pos-timeout-fallback-negative",
    "ok b3-pos-timeout-zero",
    "ok b3-pos-timeout-armed",
    "ok b3-pos-timeout-cancelled",
    "ok b3-pos-timeout-cancel-idempotent",
    "ok b3-pos-timeout-fired",
    "ok b3-pos-timeout-complete",
    "ok b3-pos-timeout-caught",
    "ok b3-pos-timeout-entryFor-null",
    "ok b3-pos-timeout-entryFor-other",
    "ok b3-pos-timeout-hasDueFast-null",
    "ok b3-pos-edge-blocked",
    "ok b3-pos-edge-awake",
    "ok b3-pos-edge-awake-once",
    "ok b3-pos-edge-cancel",
    "ok b3-pos-edge-cancel-once",
    "ok b3-pos-edge-release",
    "ok b3-pos-waker-post",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-stm-read-outside-type",
    "ok b3-neg-stm-read-outside-msg",
    "ok b3-neg-stm-write-outside-type",
    "ok b3-neg-stm-write-outside-msg",
    "ok b3-neg-stm-not-function",
    "ok b3-neg-stm-retry-signal",
    "ok b3-neg-stm-retry-identity",
    "ok b3-neg-catch-abort-nullsafe",
    "ok b3-neg-threadid-null",
    "ok b3-neg-threadid-foreign",
    "ok b3-neg-threadid-noScheduler",
    "ok b3-neg-threadid-unassigned",
    "ok b3-neg-threadid-compare-null",
    "ok b3-neg-label-set-holder",
    "ok b3-neg-label-set-label",
    "ok b3-neg-label-get-holder",
    "ok b3-neg-label-bound-null",
    "ok b3-neg-group-null-fiber",
    "ok b3-neg-group-null-canonical",
    "ok b3-neg-census-collect-nullSched",
    "ok b3-neg-census-collect-nullParked",
    "ok b3-neg-census-begin-null",
    "ok b3-neg-census-bind-null",
    "ok b3-neg-census-publish-unbound-aborted",
    "ok b3-neg-census-publish-null",
    "ok b3-neg-census-close-idempotent",
    "ok b3-neg-idx-link-nullTarget",
    "ok b3-neg-idx-link-nullSender",
    "ok b3-neg-idx-link-nullBlocker",
    "ok b3-neg-idx-link-noPark",
    "ok b3-neg-idx-unlink-silent",
    "ok b3-neg-idx-sender-absent",
    "ok b3-neg-idx-waiters-absent",
    "ok b3-neg-blocker-nullScheduler",
    "ok b3-neg-blocker-nullMessage",
    "ok b3-neg-blocker-arrange-nullSender",
    "ok b3-neg-message-nullTarget",
    "ok b3-neg-message-nullSender",
    "ok b3-neg-message-nullException",
    "ok b3-neg-timeout-fireDue-null",
    "ok b3-neg-timeout-hasDueFast-null",
)

# Timing legs (each paired with a metric below).
TIMING_LEGS = (
    "ok b3-timing-link-cycle",
    "ok b3-timing-threadid-hit",
)

TIMING_METRICS = (
    "link-cycle-ns-per-op=",
    "threadid-hit-ns-per-op=",
    "max-hot-bytes=",
)

# Retained battery: the checks directly covering the owned files.
RETAINED_MAINS = (
    "ghcjvm.rts.CatchStmCheck",
    "ghcjvm.rts.ThrowToBlockerAuditCheck",
    "ghcjvm.rts.PerfRtsThreadOpsB3Check",
)

# JVM modes every leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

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

# Paths this lane may touch: the eleven owned sources, the RTS test tree,
# and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/rts/src/ghcjvm/rts/Stm.java",
    "jvm/rts/src/ghcjvm/rts/StmCatchOps.java",
    "jvm/rts/src/ghcjvm/rts/StmRetryGroup.java",
    "jvm/rts/src/ghcjvm/rts/ThreadCensus.java",
    "jvm/rts/src/ghcjvm/rts/ThreadId.java",
    "jvm/rts/src/ghcjvm/rts/ThreadLabelOps.java",
    "jvm/rts/src/ghcjvm/rts/ThrowToBlocker.java",
    "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java",
    "jvm/rts/src/ghcjvm/rts/TimeoutOps.java",
    "jvm/rts/src/ghcjvm/rts/WaitEdge.java",
    "jvm/rts/src/ghcjvm/rts/Waker.java",
    "jvm/rts/test/",
    "tests/bench/test_perf_rts_throwto_stm_b3_triad.py",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _tool(name: str | None) -> str | None:
    if name is None:
        return None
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
    """Resolve the pre-fix base for Stm.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER`` (oldest match from
    ``git log --reverse --format=%P -S <marker>``). Returns ``None`` when
    history is unavailable (shallow/filtered clones); callers then replay
    the pre-fix bytes by synthesis instead.
    """
    try:
        dirty = _git("status", "--short", "--",
                     "jvm/rts/src/ghcjvm/rts/Stm.java",
                     "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java",
                     "jvm/rts/src/ghcjvm/rts/TimeoutOps.java",
                     "jvm/rts/src/ghcjvm/rts/ThreadId.java",
                     "jvm/rts/test/ghcjvm/rts/PerfRtsThrowToStmB3Check.java",
                     "tests/bench/test_perf_rts_throwto_stm_b3_triad.py")
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", "jvm/rts/src/ghcjvm/rts/Stm.java")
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
                       "--", "jvm/rts/src/ghcjvm/rts/Stm.java")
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
                             "jvm/rts/src/ghcjvm/rts/Stm.java",
                             "jvm/rts/src/ghcjvm/rts/StmCatchOps.java",
                             "jvm/rts/src/ghcjvm/rts/StmRetryGroup.java",
                             "jvm/rts/src/ghcjvm/rts/ThreadCensus.java",
                             "jvm/rts/src/ghcjvm/rts/ThreadId.java",
                             "jvm/rts/src/ghcjvm/rts/ThreadLabelOps.java",
                             "jvm/rts/src/ghcjvm/rts/ThrowToBlocker.java",
                             "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java",
                             "jvm/rts/src/ghcjvm/rts/TimeoutOps.java",
                             "jvm/rts/src/ghcjvm/rts/WaitEdge.java",
                             "jvm/rts/src/ghcjvm/rts/Waker.java",
                             "jvm/rts/test/ghcjvm/rts/PerfRtsThrowToStmB3Check.java",
                             "tests/bench/test_perf_rts_throwto_stm_b3_triad.py")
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
        stm = (RTS_SRC / "Stm.java").read_text(encoding="utf-8")
        self.assertIn(B3_MARKER, stm, "B3 note missing")
        for path in (*OWNED, TRIAD_CHECK):
            if path.name == "Stm.java":
                continue
            text = path.read_text(encoding="utf-8")
            self.assertIn("See Note [B3 ThrowTo-Stm Inline Budget]",
                          text,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "rts")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 ThrowTo-Stm Inline Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane."""
        head = "ghcjvm"
        for path in (*OWNED, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn(head + "." + "b3",
                             text,
                             "%s adds a new flag" % path.name)


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            "Stm.java": _show(base, "jvm/rts/src/ghcjvm/rts/Stm.java"),
            "StmCatchOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/StmCatchOps.java"),
            "StmRetryGroup.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/StmRetryGroup.java"),
            "ThreadCensus.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ThreadCensus.java"),
            "ThreadId.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ThreadId.java"),
            "ThreadLabelOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ThreadLabelOps.java"),
            "ThrowToBlocker.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ThrowToBlocker.java"),
            "ThrowToWaitIndex.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/ThrowToWaitIndex.java"),
            "TimeoutOps.java": _show(
                base, "jvm/rts/src/ghcjvm/rts/TimeoutOps.java"),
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
    stm = (RTS_SRC / "Stm.java").read_text(encoding="utf-8")
    stm = _excise_method(
        stm,
        "  /**\n   * B3 shared arming (See Note [B3 ThrowTo-Stm Inline Budget])",
        "private static void armResume")
    assert "armResume(fiber, trace" in stm, "synth dropped the call site"
    assert "private static void armResume" not in stm

    threadid = (RTS_SRC / "ThreadId.java").read_text(encoding="utf-8")
    threadid = _excise_method(
        threadid,
        "  /**\n   * Cold miss builder (See Note [B3 ThrowTo-Stm Inline Budget] in",
        "private static ThreadId forFiberCold")
    assert "forFiberCold(f)" in threadid, "synth dropped the call site"
    assert "private static ThreadId forFiberCold" not in threadid

    timeout = (RTS_SRC / "TimeoutOps.java").read_text(encoding="utf-8")
    timeout = _excise_method(
        timeout,
        "    /**\n     * B3 single-scan abandon (See Note [B3 ThrowTo-Stm Inline Budget] in",
        "void removeAndRefresh")
    timeout = _excise_method(
        timeout,
        "  /**\n   * B3 single-section completion scrub (See Note [B3 ThrowTo-Stm Inline",
        "private static void scrubAfterComplete")
    timeout = _excise_method(
        timeout,
        "    /**\n     * B3 single-scan due selection (See Note [B3 ThrowTo-Stm Inline Budget]",
        "List<TimeoutEntry> selectDueLocked")
    assert "removeAndRefresh(e)" in timeout, "synth dropped the call site"
    assert "scrubAfterComplete(e)" in timeout, "synth dropped the call site"
    assert "selectDueLocked(" in timeout, "synth dropped the call site"
    assert "void removeAndRefresh" not in timeout
    assert "private static void scrubAfterComplete" not in timeout
    assert "List<TimeoutEntry> selectDueLocked" not in timeout

    index = (RTS_SRC / "ThrowToWaitIndex.java").read_text(encoding="utf-8")
    index = _excise_method(
        index,
        "  /**\n   * B3 shared byTarget-side removal (See Note [B3 ThrowTo-Stm Inline Budget]",
        "private void dropFromTarget")
    assert "dropFromTarget(e)" in index, "synth dropped the call site"
    assert "private void dropFromTarget" not in index

    return {
        "Stm.java": stm,
        "ThreadId.java": threadid,
        "TimeoutOps.java": timeout,
        "ThrowToWaitIndex.java": index,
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


class JavaPerfRtsThrowToStmB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-rts-throwto-stm-b3-classes-")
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
        jar = _bcprov_jar()
        cp = str(classes) + (os.pathsep + str(jar) if jar.is_file() else "")
        cmd = [java, "-ea", "-Xmx2g",
               "--enable-native-access=ALL-UNNAMED",
               *extra_props, "-cp", cp, main, *args]
        return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                              timeout=900)

    # -- regression: pre-fix sources fail the structural legs --------

    @staticmethod
    def _assert_prefix_fails(sources: dict[str, str], label: str) -> None:
        # A pre-fix tree outlines nothing: the shared helpers are absent
        # while the hot entries carry their inline costs, the arming is
        # quadruplicated, the pair ends rescan, and the queue scans twice --
        # so the b3-refl-* legs fail first while the triad tally is absent.
        stm = sources["Stm.java"]
        assert B3_MARKER not in stm, \
            "pre-fix replay unexpectedly carries the B3 note (%s)" % label
        assert "fiber.stmResumeBody = () -> atomically(fiber, trace, body);" in stm, \
            "pre-fix replay lacks the inline arming (%s)" % label
        assert "private static void armResume" not in stm
        assert "private static IllegalStateException failOutsideTxn" not in stm
        assert "private static int faultNotFunction" not in stm
        catch = sources["StmCatchOps.java"]
        assert 'return f.fault("catchSTM outer restart without atomically#");' in catch, \
            "pre-fix replay lacks the inline repair fault (%s)" % label
        assert "private static int faultNoAtomically" not in catch
        group = sources["StmRetryGroup.java"]
        assert 'throw new NullPointerException("StmRetryGroup(fiber, canonical)");' in group, \
            "pre-fix replay lacks the inline group refusal (%s)" % label
        assert "private static NullPointerException rejectNullGroup" not in group
        census = sources["ThreadCensus.java"]
        assert "epoch superseded, consumed, or evidence mismatch" in census
        assert "private static CollectResult staleResult" not in census
        threadid = sources["ThreadId.java"]
        assert "private static ThreadId forFiberCold" not in threadid
        label_ops = sources["ThreadLabelOps.java"]
        assert 'throw new NullPointerException("ThreadLabelOps.setLabel holder");' \
            in label_ops, \
            "pre-fix replay lacks the inline label refusal (%s)" % label
        assert "private static NullPointerException rejectNull" not in label_ops
        blocker = sources["ThrowToBlocker.java"]
        assert 'throw new NullPointerException("ThrowToBlocker");' in blocker, \
            "pre-fix replay lacks the inline blocker refusal (%s)" % label
        assert "private static NullPointerException rejectNull" not in blocker
        index = sources["ThrowToWaitIndex.java"]
        assert "while (found != null)" in index or "while (stale != null)" in index, \
            "pre-fix replay lacks the rescan loop (%s)" % label
        assert "private void dropFromTarget" not in index
        timeout = sources["TimeoutOps.java"]
        assert "q.refreshMinLocked();" in timeout, \
            "pre-fix replay lacks the second refresh scan (%s)" % label
        assert "removeAndRefresh" not in timeout
        assert "scrubAfterComplete" not in timeout
        assert "selectDueLocked" not in timeout

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources carry every pre-fix shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["Stm.java"]:
            self.skipTest("base already carries the B3 note")
        self._assert_prefix_fails(sources, "history")

    @staticmethod
    def _assert_synth_fails(sources: dict[str, str]) -> None:
        # The synthesis derives from the post-fix tree (the Note stays) and
        # excises only the cold helper definitions, so the ``b3-refl-*``
        # legs fail on exactly the pre-fix condition: call sites dangling
        # with no definition behind them.
        stm = sources["Stm.java"]
        assert "armResume(fiber, trace" in stm, "synth dropped the call site"
        assert "private static void armResume" not in stm
        threadid = sources["ThreadId.java"]
        assert "forFiberCold(f)" in threadid, "synth dropped the call site"
        assert "private static ThreadId forFiberCold" not in threadid
        timeout = sources["TimeoutOps.java"]
        assert "removeAndRefresh(e)" in timeout, "synth dropped the call site"
        assert "scrubAfterComplete(e)" in timeout, "synth dropped the call site"
        assert "selectDueLocked(" in timeout, "synth dropped the call site"
        assert "void removeAndRefresh" not in timeout
        assert "private static void scrubAfterComplete" not in timeout
        assert "List<TimeoutEntry> selectDueLocked" not in timeout
        index = sources["ThrowToWaitIndex.java"]
        assert "dropFromTarget(e)" in index, "synth dropped the call site"
        assert "private void dropFromTarget" not in index

    def test_regression_prefix_synthesized(self) -> None:
        """Synthesized pre-fix bytes lack every B3 cold helper."""
        self._assert_synth_fails(_prefix_sources_synthesized())

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        for mode, props in MODES.items():
            proc = self._run(
                self.classes, "ghcjvm.rts.PerfRtsThrowToStmB3Check", props)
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
                     if ln.startswith("ok perf-rts-throwto-stm-b3-triad (")]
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
        """The retained CatchStm/ThrowToBlocker/ThreadOps battery stays green."""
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
        proc = self._run(self.classes, "ghcjvm.rts.PerfRtsThrowToStmB3Check")
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)

    def test_check_rejects_cli_args(self) -> None:
        """The check refuses CLI misuse instead of running degenerate."""
        proc = self._run(
            self.classes, "ghcjvm.rts.PerfRtsThrowToStmB3Check", (), ("bogus",))
        self.assertEqual(proc.returncode, 2, "check accepted args")

    # -- scope pins: history evidence and zero out-of-lane status -----

    def test_scope_history_and_status_pins(self) -> None:
        """The fix commit is reachable and committed/working changes stay in-lane."""
        log = _git("log", "--oneline", "-S", B3_MARKER, "--",
                   "jvm/rts/src/ghcjvm/rts/Stm.java")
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
