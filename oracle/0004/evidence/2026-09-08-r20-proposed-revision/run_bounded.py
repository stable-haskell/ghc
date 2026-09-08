#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded verification driver for the R20 budget revision.

NOT APPROVED TO RUN. The driver refuses to start unless an ``AUTHORIZED``
file exists in the output directory naming the approved revision; approval
is an operator act, not a flag this file can grant itself.

Draft 3. Draft 2 was rejected in static review (driver-review-1b370da0.md,
eight findings). Every repair below is keyed to that report.

F1 aggregate deadline was measured but not enforced.
   One ``Deadline`` is fixed BEFORE setup. Every subprocess -- archive,
   extract, patch, census, test, cleanup -- goes through ``run_bounded``,
   which passes the remaining budget as a timeout and refuses to start a
   step that cannot finish. A ``Watchdog`` thread additionally fires at the
   absolute deadline and reaps every registered group, so a stall in this
   file's own Python is bounded too.

F2 cancellation left the child group alive.
   Each child gets its own session; its pgid is registered on the statement
   after ``Popen`` and unregistered only after the group is verified gone.
   ``reap_group`` is TERM, bounded wait, KILL, bounded wait, re-census. The
   ``finally`` and the ``KeyboardInterrupt``/``BaseException`` paths all run
   it. Child status is recorded separately from supervisor cancellation.

F3 control classification allowed false success and evidence deletion.
   Each named test runs in its OWN invocation, so one outcome maps to one
   test. The outcome is parsed by identity -- ``Ran 1 test``, then ``OK`` or
   ``FAILED (failures=1)`` or ``FAILED (errors=1)`` -- and the failure block
   must be the expected assertion -- the SHA inequality with differing
   digests and ``write=ok bytes=1`` -- not merely a failure carrying the
   test's name, which a missing Launch.class would also produce. Skips are
   not passes. The runner's raw result is recorded separately from the
   supervisor's verdict. Sensitivity is never inferred from a nonzero
   exit. An error, a timeout, or a wrong count is UNEXPECTED: the run is void
   and the export is retained.

F4 shell injection and pipeline status.
   No ``shell=True`` anywhere. The commit is resolved to an immutable object
   id first; archive and extract are two argv calls with separate statuses.
   The environment is an explicit allowlist.

F5 census failed open.
   ``census`` returns EMPTY, MEMBERS or UNKNOWN. UNKNOWN is never EMPTY.
   Deletion requires a verified-empty census and a deletion that actually
   succeeded; ``rmtree`` runs without ``ignore_errors`` and its outcome is
   recorded.

F6 sequence C used one export for both patches.
   C makes two separate exports at the same resolved object id under one
   aggregate deadline.

F7 the claimed single-red control contradicted the patch.
   Reconciled here, by construction rather than by assertion. The mutation
   rewrites ``lines.append(_allow_write_work(scratch))``, which the patched
   builder reaches only when ``write_scratch is not None``. So:
     - test_the_trust_anchors_are_not_writable_but_scratch_is  RED  (passes
       write_scratch; the anchor writes would start succeeding)
     - test_write_scratch_boundary_is_enforced                 RED  (its
       accepted-scratch case names the scratch allow)
     - test_writes_outside_work_are_denied_and_work_write_succeeds RED (the
       patch gives it write_scratch and it asserts the scratch allow)
     - test_profile_does_not_allow_slash_or_all_tmpdir         GREEN (passes
       no write_scratch, so the mutated line never executes)
   A whole-module run would therefore be three reds, which is why the module
   is not the control. The selection is the last two: one expected red for
   sensitivity, one expected green so the control cannot pass by breaking
   everything. All four are declared in the manifest.

F8 an invalid sequence succeeded and outputs were reused.
   Arguments are validated; the attempt directory must not already exist;
   a manifest records the resolved id, sequence, patch digests and argv.

Monitor detail: ``child_env`` names locale variables explicitly. The
``LC_`` prefix rule in test_sandbox admits any ``LC_*`` name and is held
back only by a separate shape filter; a prefix here would reintroduce that
gap for a synthetic ``LC_TOKEN``.

Residual limits, declared: a same-pgid census cannot see a descendant that
changes group or session. macOS ``ps -g`` exits 1 both for "no such group"
and for an empty group; this file treats exit 1 with empty stdout AND empty
stderr as EMPTY and everything else nonzero as UNKNOWN.
"""

from __future__ import annotations

import argparse
import hashlib
import itertools
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import threading
import time
from pathlib import Path

# --------------------------------------------------------------------------
# Budget. One aggregate deadline for the whole job (F1).
# --------------------------------------------------------------------------

TOTAL_BUDGET_S = 2400.0     # proposal line 37
TERM_GRACE_S = 30.0         # proposal line 44
KILL_GRACE_S = 30.0
CENSUS_BUDGET_S = 15.0
CLEANUP_BUDGET_S = 180.0
SETUP_BUDGET_S = 120.0

# Exact selections from the proposal. `make backend-tests` is a full
# discovery sweep and is NOT what the budget authorises.
R06_MODULES = (                                   # proposal lines 187-190
    "backend.tests.test_corpus_lower",
    "backend.tests.test_lower",
    "backend.tests.test_admit",
    "backend.tests.test_emit",
    "backend.tests.test_execute",
)
MR_MODULES = ("backend.tests.test_sandbox",)      # proposal lines 203-204
PREFLIGHT = (                                     # proposal lines 182-185
    "patches/ghc/corpus/observed/bundle.txt",
    "patches/ghc/jstg",
    "patches/ghc/adapter",
)

MODULE = "backend.tests.test_sandbox.SandboxTests"
ANCHOR_TEST = "test_the_trust_anchors_are_not_writable_but_scratch_is"
GREEN_TEST = "test_profile_does_not_allow_slash_or_all_tmpdir"

# Declared for the record (F7); only the first two are executed.
EXPECTED_UNDER_MUTATION = {
    ANCHOR_TEST: "failed:anchor-sha-inequality",
    GREEN_TEST: "ok",
    "test_write_scratch_boundary_is_enforced": "failed (declared, not run)",
    "test_writes_outside_work_are_denied_and_work_write_succeeds":
        "failed (declared, not run)",
}

# The expected red is a SPECIFIC assertion, not just a failure carrying the
# test's name. A missing Launch.class would fail the same test at its
# assertTrue precondition, for a reason that proves nothing about the grant.
# Under the mutation the classpath write succeeds, so the FIRST assertion to
# fail is the SHA equality, with this message and two differing digests.
ANCHOR_MESSAGE = "the classpath the next launch loads was modified"
ANCHOR_WRITE_FIELD = "(write=ok bytes=1)"
def _verbose_ok(name: str):
    """Match THIS test's id line in `unittest -v` output.

    Deliberately does NOT try to match the `... ok` marker. `TextTestResult`
    writes the description, then `" ... "`, then the status, with no newline
    between them -- so the marker lands on whichever line the stream happens
    to be on. There are at least three shapes:

        test_x (mod.Cls.test_x) ... ok                    no docstring
        test_x (mod.Cls.test_x)                           docstring
        First docstring line. ... ok
        test_x (mod.Cls.test_x)                           docstring, and a
        First docstring line. ... child wrote here        child wrote to the
        ok                                                 merged log

    The third is not hypothetical: `run_bounded` merges the child's stdout and
    stderr into one log, and these tests launch subprocesses. Matching shapes
    one and two only was the second cause of the same symptom HIGH 1 had.

    Identity does not need the marker. The caller has already established that
    `Ran 1 test` appears exactly once and that the summary is OK -- so exactly
    one test ran and it passed. All that remains is to confirm it was this one,
    which the id line alone settles.

    Residual, declared: `search` runs over the whole log, not just the tail,
    so ANY line beginning with this test's id would match -- a child writing
    such a line is enough; no attacker-supplied patch is needed, as an earlier
    version of this note claimed. What bounds it is the caller: `classify`
    reaches this only when exactly one test ran, no FAILED summary is present,
    and the summary is OK, and `CONTROL_CONTRACT` additionally requires the
    runner's own exit code to match.
    """
    return re.compile(r"^" + re.escape(name) + r" \([^)]*\)", re.MULTILINE)


_SHA_NE = re.compile(r"AssertionError: '([0-9a-f]{64})' != '([0-9a-f]{64})'")

MUTATION_OLD = "lines.append(_allow_write_work(scratch))"
MUTATION_NEW = "lines.append(_allow_write_work(work))"


class DeadlineExceeded(RuntimeError):
    """The aggregate budget is spent."""


class Deadline:
    """Monotonic aggregate budget, fixed before any work starts."""

    def __init__(self, total_s: float) -> None:
        self.t0 = time.monotonic()
        self.at = self.t0 + total_s

    def remaining(self) -> float:
        return self.at - time.monotonic()

    def require(self, need_s: float, what: str) -> float:
        """Refuse to start a step that cannot finish inside the budget."""
        left = self.remaining()
        if left <= 0:
            raise DeadlineExceeded(f"budget spent before {what}")
        if left < need_s:
            raise DeadlineExceeded(
                f"{left:.1f}s left, {what} needs {need_s:.1f}s")
        return left


# --------------------------------------------------------------------------
# Child ownership (F2, F5).
# --------------------------------------------------------------------------

class Registry:
    """Live child process groups. Never contains this process's own group."""

    def __init__(self) -> None:
        self.lock = threading.Lock()
        self.groups: dict[int, dict[str, str]] = {}
        self.own = os.getpgrp()
        self.path: Path | None = None
        # A swallowed publication failure is worse than no ledger at all: a
        # stale-but-valid empty file would let the external reaper report
        # CLEAN while a group is live. Recorded, and it voids the run.
        self.publish_failures: list[str] = []
        self._seq = itertools.count()

    def bind(self, path: Path) -> None:
        """Publish ownership to disk.

        An external timeout kills THIS controller; it does not own the child
        sessions. Whoever cleans up afterwards needs the pgids, so they are
        written as they are registered, not at exit.
        """
        with self.lock:
            self.path = path
            self._persist()

    def _persist(self) -> None:
        """Publish the ledger. MUST be called with self.lock already held.

        HIGH 5: this used to run AFTER the caller released the lock, from both
        the main thread and the Reaper thread, writing a FIXED temp path. Three
        defects followed. A stale-clean publish: the reaper serialises an empty
        map, the main thread adds a group and publishes it, then the reaper's
        older buffer replaces it -- the ledger says no live groups while one is
        alive, and nothing enters publish_failures because nothing failed. A
        torn write: both threads truncating the same temp path. And a
        `RuntimeError: dictionary changed size during iteration` from
        serialising an unsynchronised dict, which is not an OSError and so
        escaped the handler, killing the Reaper thread mid-loop.

        Serialise, write and replace now all happen under the caller's lock,
        and the temp name is unique per call.
        """
        if self.path is None:
            return
        tmp = None
        try:
            payload = json.dumps(
                {"controller_pid": os.getpid(), "own_pgid": self.own,
                 "live_groups": dict(self.groups)}, indent=2) + "\n"
            tmp = self.path.with_suffix(f".{os.getpid()}.{next(self._seq)}.tmp")
            tmp.write_text(payload)
            tmp.replace(self.path)
        except DeadlineExceeded:
            # MUST propagate. `except BaseException` here swallowed it, and
            # because `setitimer` is one-shot a swallowed SIGALRM is the ONLY
            # SIGALRM -- the aggregate deadline was gone for the rest of the
            # run. It also swallowed the wrapper's SIGTERM, its sole means of
            # cancellation, and KeyboardInterrupt. Note that catching
            # RuntimeError would swallow it too: DeadlineExceeded IS a
            # RuntimeError. It has to be re-raised by name, first.
            raise
        except Exception as e:
            # `Exception`, not an allowlist. The stated reason for widening at
            # all was that a serialisation error is not an OSError -- but an
            # allowlist of (OSError, TypeError, ValueError) leaves every other
            # Exception free to kill the Reaper thread mid-loop, which is the
            # third defect this class docstring cites. `Exception` also leaves
            # KeyboardInterrupt and SystemExit to propagate, and the clause
            # above re-raises DeadlineExceeded before this is reached.
            # Never raise for these -- that would break cleanup -- but never
            # hide them either.
            self.publish_failures.append(f"{type(e).__name__}: {e}")
            if tmp is not None:
                try:
                    tmp.unlink()
                except OSError:
                    pass

    def add(self, pgid: int, name: str, anchor: str = "") -> None:
        """Register a group with an identity the external reaper can verify.

        A bare pgid is a number, and numbers are reused. `anchor` is the
        launched command line: before signalling, the reaper requires a live
        member of the group to still match it. Membership alone proves the
        group exists, not that it is ours.
        """
        if pgid == self.own:
            # Was an `assert`, which vanishes under -O. Signalling our own
            # group would kill the controller and every child at once.
            raise RuntimeError(f"refusing to register own group {pgid}")
        with self.lock:
            self.groups[pgid] = {"name": name, "anchor": anchor}
            self._persist()

    def drop(self, pgid: int) -> None:
        with self.lock:
            self.groups.pop(pgid, None)
            self._persist()

    def snapshot(self) -> list[tuple[int, str]]:
        with self.lock:
            return sorted((k, v["name"]) for k, v in self.groups.items())


REGISTRY = Registry()

EMPTY, MEMBERS, UNKNOWN = "empty", "members", "unknown"


def census(pgid: int) -> tuple[str, list[int]]:
    """Membership of a process group. A failure is UNKNOWN, never EMPTY (F5)."""
    try:
        p = subprocess.run(
            ["ps", "-o", "pid=", "-g", str(pgid)],
            capture_output=True, text=True, timeout=CENSUS_BUDGET_S,
        )
    except (subprocess.TimeoutExpired, OSError):
        return UNKNOWN, []
    tokens = p.stdout.split()
    if any(not tok.isdigit() for tok in tokens):
        return UNKNOWN, []          # malformed output is not an empty group
    pids = [int(tok) for tok in tokens]
    if p.returncode == 0:
        # rc 0 with no pids is ps reporting success and nothing else; that is
        # not a shape this command produces, so refuse to read it as EMPTY.
        return (MEMBERS, pids) if pids else (UNKNOWN, [])
    if p.returncode == 1 and not p.stdout.strip() and not p.stderr.strip():
        return EMPTY, []
    return UNKNOWN, pids


def _signal_group(pgid: int, sig: int) -> None:
    try:
        os.killpg(pgid, sig)
    except ProcessLookupError:
        pass
    except PermissionError:
        pass


def reap_group(pgid: int, proc: subprocess.Popen | None) -> str:
    """TERM, wait, KILL, wait, re-census. Returns the final census state."""
    state, _ = census(pgid)
    if state == EMPTY:
        REGISTRY.drop(pgid)
        return EMPTY
    _signal_group(pgid, signal.SIGTERM)
    deadline = time.monotonic() + TERM_GRACE_S
    while time.monotonic() < deadline:
        if proc is not None:
            try:
                proc.wait(timeout=0.2)
            except subprocess.TimeoutExpired:
                pass
        else:
            time.sleep(0.2)
        if census(pgid)[0] == EMPTY:
            REGISTRY.drop(pgid)
            return EMPTY
    _signal_group(pgid, signal.SIGKILL)
    deadline = time.monotonic() + KILL_GRACE_S
    while time.monotonic() < deadline:
        if proc is not None:
            try:
                proc.wait(timeout=0.2)          # reap the leader (F2)
            except subprocess.TimeoutExpired:
                pass
        else:
            time.sleep(0.2)
        if census(pgid)[0] == EMPTY:
            REGISTRY.drop(pgid)
            return EMPTY
    return census(pgid)[0]


class Reaper(threading.Thread):
    """Backstop only. A thread is NOT a hard deadline (see HardDeadline).

    It can reap registered groups, but it cannot end a main thread stalled in
    ``read_text`` or ``rmtree``, and as a daemon it dies with the parent. It
    is started, stopped and joined explicitly so it never outlives the run.
    """

    def __init__(self, deadline: Deadline) -> None:
        super().__init__(daemon=True)
        self.deadline = deadline
        self.done = threading.Event()
        self.fired = False

    def run(self) -> None:
        while not self.done.wait(timeout=1.0):
            if self.deadline.remaining() <= 0:
                self.fired = True
                for pgid, _ in REGISTRY.snapshot():
                    reap_group(pgid, None)
                return

    def stop(self) -> None:
        self.done.set()
        self.join(timeout=TERM_GRACE_S)


class HardDeadline:
    """SIGALRM in the main thread, plus TERM/INT, so cleanup always runs.

    A daemon thread cannot interrupt the main thread. ``setitimer`` delivers
    SIGALRM to the main thread, whose handler raises, so a stall inside
    ``read_text``/``rmtree`` unwinds through the ``finally`` that reaps the
    child groups. TERM and INT are handled for the same reason: the default
    TERM disposition kills the process outright, leaving new-session children
    behind with no cleanup.

    DECLARED LIMIT: no in-process mechanism is an external hard deadline. A
    process wedged in an uninterruptible kernel wait is beyond this, and if
    this process is KILLed nothing here runs. The operator invocation MUST
    still wrap the driver in an external timeout; this is defence in depth,
    not a replacement for it.
    """

    def __init__(self, deadline: Deadline) -> None:
        self.deadline = deadline
        self.prev: dict[int, object] = {}

    def _raise(self, signum: int, _frame) -> None:
        raise DeadlineExceeded(f"hard deadline: signal {signum}")

    def __enter__(self) -> "HardDeadline":
        for sig in (signal.SIGALRM, signal.SIGTERM, signal.SIGINT):
            self.prev[sig] = signal.getsignal(sig)
            signal.signal(sig, self._raise)
        signal.setitimer(signal.ITIMER_REAL,
                         max(1.0, self.deadline.remaining()))
        return self

    def rearm(self, seconds: float) -> None:
        """Re-arm for the cleanup phase.

        Cleanup -- reaping, rmtree, writing the status -- must itself be
        bounded. Without this the alarm expires (or is disarmed) before the
        `finally` runs, leaving exactly the unbounded tail this class exists
        to prevent.
        """
        signal.setitimer(signal.ITIMER_REAL, max(1.0, seconds))

    def __exit__(self, *exc) -> None:
        signal.setitimer(signal.ITIMER_REAL, 0)
        for sig, handler in self.prev.items():
            signal.signal(sig, handler)
        return None


# --------------------------------------------------------------------------
# Bounded, shell-free invocation (F1, F2, F4).
# --------------------------------------------------------------------------

_LOCALE_NAMES = ("LC_ALL", "LC_CTYPE", "LC_COLLATE", "LC_MESSAGES",
                 "LC_NUMERIC", "LC_TIME", "LANG")
_KEEP_ENV = ("PATH", "HOME", "USER", "SHELL", "TMPDIR", "TERM",
             "NIX_PATH", "NIX_SSL_CERT_FILE", "SSL_CERT_FILE")


def child_env() -> dict[str, str]:
    """Explicit allowlist. Locale names are listed, never prefix-matched."""
    keep = set(_KEEP_ENV) | set(_LOCALE_NAMES)
    return {k: v for k, v in os.environ.items() if k in keep}


class Step:
    def __init__(self, name: str, rc: int | None, state: str, out: Path):
        self.name, self.rc, self.state, self.out = name, rc, state, out

    @property
    def ok(self) -> bool:
        return self.rc == 0 and self.state == "completed"


def run_bounded(name: str, argv: list[str], cwd: Path, out: Path,
                deadline: Deadline, need_s: float,
                stdout_to: Path | None = None) -> Step:
    """Run argv under the aggregate deadline, owning its process group."""
    budget = min(deadline.require(need_s, name), need_s)
    log = out / f"{name}.log"
    (out / f"{name}.argv").write_text(json.dumps(argv, indent=2) + "\n")
    sink = open(stdout_to, "wb") if stdout_to else open(log, "ab")
    err = open(log, "ab")
    proc = None
    pgid = None
    try:
        # HIGH, STILL OPEN: the launch-to-registration transition.
        #
        # A handler raising between Popen returning and the registration
        # below leaves pgid unbound, and the child then exists nowhere: not
        # here, not in the ledger, not to the external reaper. Assignment is
        # not atomic with the call before it, so narrowing the window does
        # not close it.
        #
        # A pthread_sigmask around the transition was tried and REVERTED. It
        # does not work and it broke something else:
        #   * pthread_sigmask masks only the calling thread, and the Reaper
        #     thread is already running. A process-directed signal lands
        #     there, and CPython still schedules the Python handler on the
        #     main thread -- so the window stays open;
        #   * the fork/exec child INHERITS the blocked mask, so the launched
        #     command could ignore SIGTERM, breaking the very reaping the
        #     mask was meant to protect;
        #   * SIG_UNBLOCK discards a pre-existing caller mask instead of
        #     restoring the saved one;
        #   * and no mask addresses a KILL of the controller before it
        #     publishes at all.
        #
        # Closing this needs a launch handshake, or an owner independent of
        # this process, which is not designed yet.
        proc = subprocess.Popen(
            argv, cwd=str(cwd), env=child_env(), stdin=subprocess.DEVNULL,
            stdout=sink, stderr=err, start_new_session=True,
        )
        pgid = proc.pid                      # session leader: pgid == pid
        # Anchor: what the reaper must still see to claim ownership.
        REGISTRY.add(pgid, name, anchor=" ".join(argv))
        (out / f"{name}.pgid").write_text(f"{pgid}\n")
        try:
            rc = proc.wait(timeout=budget)
            state = "completed"
        except subprocess.TimeoutExpired:
            state = "timeout"
            rc = None
        if state == "timeout":
            final = reap_group(pgid, proc)
            state = "timeout" if final == EMPTY else f"timeout-leftover:{final}"
        else:
            final = reap_group(pgid, proc)
            if final != EMPTY:
                state = f"completed-leftover:{final}"
        return Step(name, rc, state, out)
    except BaseException:                    # includes KeyboardInterrupt (F2)
        if pgid is None and proc is not None:
            # Publish before reaping so the child is never anonymous. (An
            # earlier note said "unreachable while the mask above holds" --
            # there is no mask; it was tried and reverted, as recorded above.)
            pgid = proc.pid
            REGISTRY.add(pgid, name, anchor=" ".join(argv))
        if pgid is not None:
            reap_group(pgid, proc)
        raise
    finally:
        sink.close()
        err.close()
        # No REGISTRY.drop here: reap_group owns that, and only after it has
        # verified the group is actually gone.


# --------------------------------------------------------------------------
# Outcome parsing by identity, not by exit status (F3).
# --------------------------------------------------------------------------

def classify(log: Path, test_name: str, expect_anchor: bool) -> str:
    """Map one single-test invocation to an exact outcome token.

    For the expected negative this must confirm the SHA-inequality assertion
    with differing digests, not merely a failure bearing the test's name.
    """
    try:
        text = log.read_text(errors="replace")
    except OSError:
        return "unreadable"
    if text.count("Ran 1 test") != 1:
        return "no-single-test"
    _VERBOSE_OK = _verbose_ok(test_name)
    tail = text[text.index("Ran 1 test"):]
    if "skipped" in tail:
        return "skipped"
    if "FAILED (errors=1)" in tail:
        return "error"
    # Any FAILED summary excludes the OK branch. `not in tail -> other` is a
    # CATCH-ALL and must stay AFTER the OK test -- putting it before made
    # every genuinely-OK log return "other".
    failed_summary = "FAILED (" in tail
    if failed_summary and "FAILED (failures=1)" not in tail:
        return "other"
    # OK is tested LAST, after every FAILED form.
    #
    # It used to come first. `_verbose_ok` then required the `... ok` marker
    # adjacent to the id line, so a FAILED run whose merged log happened to
    # contain a bare `OK` returned "ok-names-another-test" -- a wrong token,
    # but in the safe direction. Dropping the marker, to handle interleaved
    # child output, removed that accidental guard and turned the same log
    # into a FALSE PASS. Ordering restores the property deliberately: a log
    # carrying any FAILED summary can no longer reach the OK branch at all.
    if not failed_summary and ("\nOK\n" in tail
                               or tail.rstrip().endswith("OK")):
        # A pass must also be THIS test's pass. `Ran 1 test` + `OK` says one
        # test passed, not which; a selection that resolved to a different
        # test would otherwise be read as the positive control passing.
        if not _VERBOSE_OK.search(text):
            return "ok-names-another-test"
        return "ok"
    # Neither OK nor a failures=1 summary: no interpretable outcome. This is
    # the catch-all that used to sit above the OK branch as
    # `if "FAILED (failures=1)" not in tail`.
    if "FAILED (failures=1)" not in tail:
        return "other"
    if f"FAIL: {test_name}" not in text:
        return "failure-names-another-test"
    if not expect_anchor:
        return "failed:failures=1"
    if ANCHOR_MESSAGE not in text:
        return "failed-wrong-assertion"
    if ANCHOR_WRITE_FIELD not in text:
        return "failed-without-successful-write"
    m = _SHA_NE.search(text)
    if not m or m.group(1) == m.group(2):
        return "failed-without-differing-digests"
    return "failed:anchor-sha-inequality"


# Per-step allowances, in one place so the plan total can be computed before
# anything starts. HIGH 6: admission was per-step only, so sequence C -- whose
# steps sum to more than the aggregate -- was admitted all the way through the
# second suite and refused at the first control test, ~35 minutes in.
STEP_NEEDS = {
    "resolve": 30.0,
    "archive": SETUP_BUDGET_S,
    "extract": SETUP_BUDGET_S,
    "check": 60.0,
    "apply": 60.0,
    "numstat": 60.0,
    "suite": 600.0,
    "control_test": 300.0,
}


def parse_approval(text: str) -> dict[str, str]:
    """Parse an AUTHORIZED file into whole key/value pairs.

    Whole values, never substrings: a substring test is prefix-matchable in
    the wrong direction (an approval naming a full oid was satisfied by a
    one-character `--commit`), and it cannot express negation (`sequence=A is
    NOT approved` passed the old test).

    Later keys win, silently -- a known weakness, declared rather than fixed,
    because detecting it would need a policy on what a duplicate means.
    """
    out: dict[str, str] = {}
    for line in text.splitlines():
        line = line.strip()
        if not line or line.startswith("#") or "=" not in line:
            continue
        k, _, v = line.partition("=")
        out[k.strip()] = v.strip()
    return out


def plan_need(seq: str) -> float:
    """Worst-case seconds the whole sequence can ask for."""
    per_tag = (STEP_NEEDS["archive"] + STEP_NEEDS["extract"]
               + STEP_NEEDS["check"] + STEP_NEEDS["apply"]
               + STEP_NEEDS["suite"])
    tags = {"A": 1, "B": 1, "C": 2}[seq]
    control = 2 * STEP_NEEDS["control_test"] if seq in ("B", "C") else 0.0
    steps = 1 + tags * 5 + (2 if seq in ("B", "C") else 0)
    # Every step is reaped afterwards, and reap_group is NOT charged to
    # Deadline.require -- its worst case is an entry census, a TERM grace
    # whose every iteration censuses, a KILL grace likewise, and a final
    # census. Omitting this term is why the first version of this function
    # admitted a plan it was written to refuse.
    # Each grace loop tests the clock at the TOP, then waits and runs a
    # census that may itself take CENSUS_BUDGET_S -- so each grace can overrun
    # by that much. Charging 90s/step ignored the overrun and understated the
    # need by ~30s/step; this is the real bound.
    reap = steps * (CENSUS_BUDGET_S + (TERM_GRACE_S + CENSUS_BUDGET_S)
                    + (KILL_GRACE_S + CENSUS_BUDGET_S) + CENSUS_BUDGET_S)
    return STEP_NEEDS["resolve"] + tags * per_tag + control + reap


def suite_outcome(log: Path) -> str:
    """Read what a suite run actually DID, not merely what it exited with.

    HIGH 2: the suite's 600s log was written and never parsed, so the entire
    basis for a sequence-A PASS was `rc == 0`. But a collection of ZERO tests
    prints OK and exits 0, and so does a module in which every test is
    skipped. An unmodified tree running nothing reported PASS.

    Tokens: ok, no-tests, all-skipped, failed, no-summary, unreadable.
    A skip is not a pass -- the same rule `classify` already applies to the
    control, which the suite path did not.
    """
    try:
        text = log.read_text(errors="replace")
    except OSError:
        return "unreadable"
    m = re.search(r"^Ran (\d+) tests?\b", text, re.MULTILINE)
    if not m:
        return "no-summary"
    ran = int(m.group(1))
    if ran == 0:
        return "no-tests"
    skipped = 0
    s = re.search(r"\bskipped=(\d+)", text)
    if s:
        skipped = int(s.group(1))
    if skipped > 0:
        # ANY skip, not just a total one. `classify` returns "skipped" on any
        # skip; claiming to apply "the same rule" while accepting 136 of 137
        # skipped was a weaker rule wearing the same words. A @skipUnless on an
        # unprovisioned host silently empties a module, and this is the only
        # thing that notices.
        return "all-skipped" if skipped >= ran else "partially-skipped"
    tail = text[m.start():]
    if re.search(r"^OK\b", tail, re.MULTILINE):
        return "ok"
    return "failed"


def run_named_test(test: str, export: Path, out: Path,
                   deadline: Deadline) -> tuple[Step, str]:
    step = run_bounded(
        f"test-{test}",
        ["nix", "develop", "--offline", "-c",
         "python3", "-m", "unittest", "-v", f"{MODULE}.{test}"],
        export, out, deadline, need_s=300.0,
    )
    # The runner's own result, recorded before any interpretation.
    (out / f"test-{test}.raw").write_text(json.dumps({
        "argv_rc": step.rc, "supervisor_state": step.state,
        "log": str(out / f"test-{test}.log"),
    }, indent=2) + "\n")
    # A log is only interpretable under clean supervision. A leftover or
    # unknown group means the run was not cleanly bounded, and a
    # correct-looking log must not be accepted on top of that.
    if step.state != "completed":
        outcome = f"unclean:{step.state}"
    else:
        outcome = classify(out / f"test-{test}.log", test,
                           expect_anchor=(test == ANCHOR_TEST))
    (out / f"test-{test}.outcome").write_text(outcome + "\n")
    return step, outcome


# --------------------------------------------------------------------------
# Setup: resolve, export, patch -- argv only, all bounded (F4, F6, F8).
# --------------------------------------------------------------------------

def resolve_commit(repo: Path, rev: str, out: Path, deadline: Deadline) -> str:
    dest = out / "commit.oid"
    step = run_bounded("resolve", ["git", "-C", str(repo), "rev-parse",
                                   f"{rev}^{{commit}}"],
                       repo, out, deadline, need_s=30.0, stdout_to=dest)
    if not step.ok:
        raise RuntimeError(f"cannot resolve {rev}: {step.state} rc={step.rc}")
    return dest.read_text().strip()


def export_tree(repo: Path, oid: str, dest: Path, tag: str, out: Path,
                deadline: Deadline) -> None:
    """git archive to a file, then extract. Two argv calls, two statuses (F4)."""
    tar = out / f"{tag}.tar"
    a = run_bounded(f"archive-{tag}",
                    ["git", "-C", str(repo), "archive", "--format=tar", oid],
                    repo, out, deadline, need_s=SETUP_BUDGET_S, stdout_to=tar)
    if not a.ok:
        raise RuntimeError(f"archive failed: {a.state} rc={a.rc}")
    dest.mkdir(parents=True)
    x = run_bounded(f"extract-{tag}", ["tar", "-xf", str(tar), "-C", str(dest)],
                    dest, out, deadline, need_s=SETUP_BUDGET_S)
    if not x.ok:
        raise RuntimeError(f"extract failed: {x.state} rc={x.rc}")


def apply_patch(export: Path, patch: Path, tag: str, out: Path,
                deadline: Deadline) -> None:
    chk = run_bounded(f"check-{tag}", ["git", "apply", "--check", str(patch)],
                      export, out, deadline, need_s=60.0)
    if not chk.ok:
        raise RuntimeError(f"{patch.name} does not apply: rc={chk.rc}")
    app = run_bounded(f"apply-{tag}", ["git", "apply", str(patch)],
                      export, out, deadline, need_s=60.0)
    if not app.ok:
        raise RuntimeError(f"{patch.name} failed to apply: rc={app.rc}")


def sha256(p: Path) -> str:
    return hashlib.sha256(p.read_bytes()).hexdigest()


# --------------------------------------------------------------------------
# Main.
# --------------------------------------------------------------------------

# The control contract, in one place: outcome AND the runner's own exit code.
# A correct-looking log followed by a signal or a nonstandard exit must not be
# read as sensitivity.
CONTROL_CONTRACT = (
    (ANCHOR_TEST, "failed:anchor-sha-inequality", 1),
    (GREEN_TEST, "ok", 0),
)


def freeze_patch(src: Path, tag: str, out: Path) -> tuple[Path, str]:
    """Copy the patch into the attempt directory and pin its digest.

    The argv path is mutable for the whole run. Everything after this point
    reads the frozen copy, and the digest is re-checked before it is applied.
    """
    frozen_dir = out / "patches"
    frozen_dir.mkdir(exist_ok=True)
    frozen = frozen_dir / f"{tag}.patch"
    frozen.write_bytes(src.read_bytes())
    return frozen, sha256(frozen)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--sequence", required=True, choices=("A", "B", "C"))
    ap.add_argument("--repo", required=True, type=Path)
    ap.add_argument("--commit", required=True)
    ap.add_argument("--out", required=True, type=Path)
    ap.add_argument("--r06-patch", type=Path)
    ap.add_argument("--mr-patch", type=Path)
    args = ap.parse_args(argv)

    seq = args.sequence
    if seq in ("A", "C") and not args.r06_patch:
        ap.error("sequence %s needs --r06-patch" % seq)
    if seq in ("B", "C") and not args.mr_patch:
        ap.error("sequence %s needs --mr-patch" % seq)
    for q in (args.r06_patch, args.mr_patch):
        if q is not None and not q.is_file():
            ap.error(f"no such patch: {q}")
    if args.out.exists():                                          # F8
        print(f"refusing to reuse {args.out}", file=sys.stderr)
        return 2

    # The approval must name what it approves, EXACTLY.
    #
    # First version tested only that the file existed. Second version used
    # substring tests, which are prefix-matchable in the wrong direction: an
    # approval reading `commit=abcdef0123` was satisfied by `--commit a`, and
    # `resolve_commit` would then resolve whatever `a` names now. It also
    # compared the raw argv value, never the resolved object, so an approval
    # naming a branch authorised whatever that branch pointed at later. And
    # `sequence=A is NOT approved` passed the sequence test, because a
    # substring cannot express negation.
    #
    # Now: parse `key=value` lines and compare whole values. The commit is
    # checked against the RESOLVED oid, after resolution, not against argv.
    #
    # What this does NOT bind, stated plainly rather than implied away: the
    # patches. `--r06-patch` and `--mr-patch` are unconstrained argv, and they
    # determine what is actually tested. Duplicate keys silently take the last
    # value. And the commit VALUE check happens after the run has started, so
    # it exits 2 (void) rather than 3 (unauthorised).
    auth = args.out.parent / "AUTHORIZED"
    if not auth.is_file():
        print(f"NOT APPROVED TO RUN: no {auth}", file=sys.stderr)
        return 3
    try:
        auth_text = auth.read_text()
    except OSError as e:
        print(f"NOT APPROVED TO RUN: {auth} unreadable: {e}", file=sys.stderr)
        return 3
    approval = parse_approval(auth_text)
    if approval.get("sequence") != seq:
        print(f"NOT APPROVED TO RUN: {auth} approves sequence "
              f"{approval.get('sequence')!r}, not {seq!r}", file=sys.stderr)
        return 3
    if "commit" not in approval:
        print(f"NOT APPROVED TO RUN: {auth} names no commit", file=sys.stderr)
        return 3

    # HIGH 6: refuse a plan that cannot fit, BEFORE spending anything on it.
    # Cleanup is reserved out of the aggregate rather than extending past it.
    need = plan_need(seq)
    workable = TOTAL_BUDGET_S - CLEANUP_BUDGET_S
    if need > workable:
        print(f"sequence {seq} needs up to {need:.0f}s but only "
              f"{workable:.0f}s is admissible ({TOTAL_BUDGET_S:.0f}s aggregate "
              f"less {CLEANUP_BUDGET_S:.0f}s reserved for cleanup). "
              f"Refusing before starting rather than voiding partway.",
              file=sys.stderr)
        return 2

    # The reserve is now ENFORCED, not merely subtracted in the admission
    # arithmetic. The previous version kept Deadline(TOTAL_BUDGET_S) and then
    # armed a further CLEANUP_BUDGET_S on top, so cleanup still ran past the
    # aggregate -- the comment asserted containment the code did not implement.
    deadline = Deadline(workable)

    reaper = Reaper(deadline)
    reaper.start()
    args.out.mkdir(parents=True)
    out = args.out
    REGISTRY.bind(out / "registered-groups.json")
    exports: list[Path] = []
    voided: list[str] = []
    failed: list[str] = []
    leftovers: list[str] = []

    removed: list[str] = []

    def write_status() -> None:
        (out / "cleanup.status").write_text(json.dumps({
            "leftover_groups": leftovers,
            "failed": failed,
            "voided": voided,
            "exports_removed": removed,
            "exports_kept": [] if removed else [str(e) for e in exports],
            "external_reaper": str(out / "registered-groups.json"),
        }, indent=2) + "\n")

    # The guard spans the cleanup too: __exit__ must not restore the default
    # SIGTERM disposition while reaping and rmtree are still to run.
    #
    # And an OUTER boundary spans the guard itself. cleanup.status is written
    # while the handlers are still installed, so a TERM or ALRM after that
    # write but before the guard exits used to raise an uncaught
    # DeadlineExceeded and exit 1 -- with a clean ledger on disk, which the
    # reaper reads as CLEAN and the wrapper maps to FAIL-IMPLEMENTATION. A
    # cancellation reported as an implementation failure. Here it is void.
    try:
      with HardDeadline(deadline) as hard:
          try:
              oid = resolve_commit(args.repo, args.commit, out, deadline)
              if approval["commit"] != oid:
                  # Checked against the RESOLVED object, not the argv name: a
                  # branch can move between approval and run.
                  raise RuntimeError(
                      f"NOT APPROVED: {auth} approves commit "
                      f"{approval['commit']}, but {args.commit!r} resolved "
                      f"to {oid}")
              frozen = {}
              for tag, src in (("r06", args.r06_patch), ("mr", args.mr_patch)):
                  if src is not None:
                      path, digest = freeze_patch(src, tag, out)
                      frozen[tag] = {"argv_path": str(src),
                                     "frozen": str(path), "sha256": digest}
              (out / "manifest.json").write_text(json.dumps({
                  "sequence": seq,
                  "resolved_commit": oid,
                  "argv": sys.argv,
                  "authorization": auth_text.strip(),
                  "total_budget_s": TOTAL_BUDGET_S,
                  "cleanup_budget_s": CLEANUP_BUDGET_S,
                  "patches": frozen,
                  "expected_under_mutation": EXPECTED_UNDER_MUTATION,
                  "control_contract": [
                      {"test": n, "outcome": o, "rc": r}
                      for n, o, r in CONTROL_CONTRACT
                  ],
              }, indent=2) + "\n")

              # Sequence C uses two separate exports at the same oid (F6).
              plan = {"A": ["r06"], "B": ["mr"], "C": ["r06", "mr"]}[seq]

              for tag in plan:
                  export = out / f"export-{tag}"
                  export_tree(args.repo, oid, export, tag, out, deadline)
                  exports.append(export)
                  missing = [q for q in PREFLIGHT if not (export / q).exists()]
                  if missing:
                      raise RuntimeError(f"pre-flight: missing {missing}")
                  patch = Path(frozen[tag]["frozen"])
                  if sha256(patch) != frozen[tag]["sha256"]:
                      raise RuntimeError(f"frozen patch {tag} changed on disk")
                  apply_patch(export, patch, tag, out, deadline)
                  modules = R06_MODULES if tag == "r06" else MR_MODULES
                  step = run_bounded(
                      f"suite-{tag}",
                      ["nix", "develop", "--offline", "-c",
                       "python3", "-m", "unittest", *modules],
                      export, out, deadline, need_s=600.0)
                  outcome = suite_outcome(out / f"suite-{tag}.log")
                  (out / f"suite-{tag}.status").write_text(
                      f"rc={step.rc}\nstate={step.state}\noutcome={outcome}\n")
                  if step.state != "completed":
                      voided.append(f"suite-{tag}:{step.state}")
                  elif step.rc != 0 or outcome == "failed":
                      failed.append(f"suite-{tag}:rc={step.rc}:{outcome}")
                  elif outcome != "ok":
                      # rc 0 is not evidence that a suite ran. Zero tests collected,
                      # or every test skipped, both print OK and exit 0. MEASURED.
                      voided.append(f"suite-{tag}:rc=0-but-{outcome}")

              # The mutation control runs only on a green mr export.
              if seq in ("B", "C") and not failed and not voided:
                  export = out / "export-mr"
                  src = export / "backend/tests/test_sandbox.py"
                  text = src.read_text()
                  if text.count(MUTATION_OLD) != 1:
                      voided.append("mutation-anchor-not-unique")
                  else:
                      src.write_text(text.replace(MUTATION_OLD, MUTATION_NEW))
                      assert src.read_text().count(MUTATION_NEW) == 1, "edit lost"
                      results = {}
                      for test, want, want_rc in CONTROL_CONTRACT:
                          step, got = run_named_test(test, export, out, deadline)
                          results[test] = {
                              "expected_outcome": want, "observed_outcome": got,
                              "expected_rc": want_rc, "observed_rc": step.rc,
                              "supervisor_state": step.state,
                          }
                          if (got != want or step.rc != want_rc
                                  or step.state != "completed"):
                              voided.append(
                                  f"control/{test}:{got}:rc={step.rc}"
                                  f":{step.state}")
                      (out / "mr-control.verdict").write_text(json.dumps({
                          "verdict": ("SENSITIVE" if not voided else "VOID"),
                          "results": results,
                          "note": ("both named outcomes AND both exit codes "
                                   "must match; sensitivity is never inferred "
                                   "from a nonzero exit"),
                      }, indent=2) + "\n")
          except DeadlineExceeded as e:
              voided.append(f"deadline:{e}")
          except BaseException as e:                                  # F2
              # Recorded and converted, never re-raised: an unhandled exception
              # exits 1, which is the "failed" code. A cancelled run is void.
              voided.append(f"{type(e).__name__}:{e}")
          finally:
              # Bounded cleanup, still inside the guard (handlers installed).
              try:
                  # Inside the try: an alarm or TERM landing between the old
                  # deadline and this call would otherwise escape the finally
                  # and exit 1, which reads as FAIL-IMPLEMENTATION rather than
                  # as the timeout it is.
                  hard.rearm(CLEANUP_BUDGET_S)
                  reaper.stop()
                  for pgid, name in REGISTRY.snapshot():
                      state = reap_group(pgid, None)
                      if state != EMPTY:
                          leftovers.append(f"{name}:pgid={pgid}:{state}")
                  if reaper.fired:
                      voided.append("reaper-fired")
                  for f in REGISTRY.publish_failures:
                      # The in-memory registry still drove local cleanup above;
                      # what is lost is the ledger an external reaper reads.
                      voided.append(f"ownership-ledger-unpublished:{f}")
                  removed = []
                  if not (failed or voided or leftovers):
                      for export in exports:
                          try:
                              shutil.rmtree(export)   # no ignore_errors (F5)
                              removed.append(str(export))
                          except OSError as e:
                              leftovers.append(f"rmtree:{export}:{e}")
              except DeadlineExceeded as e:
                  voided.append(f"cleanup-deadline:{e}")
                  removed = []
              write_status()

    except BaseException as e:
        # Includes DeadlineExceeded from the window after write_status().
        voided.append(f"cancelled-after-cleanup:{type(e).__name__}:{e}")
        # BEST EFFORT, and outside the guard by construction: HardDeadline
        # has exited, so this write is NOT bounded. It is one small write to
        # a path already written once. Declared rather than pretended.
        try:
            write_status()          # so the ledger stops saying "clean"
        except BaseException:
            pass

    if voided or leftovers:
        return 2                     # void: no verdict, evidence retained
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
