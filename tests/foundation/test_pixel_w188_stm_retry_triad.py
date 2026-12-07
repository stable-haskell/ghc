# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the w188 STM retry,
catchRetry, and catchStm async-delivery & retry-group wakeup hardening
(owned: ``jvm/rts/src/ghcjvm/rts/Stm.java``,
``jvm/rts/src/ghcjvm/rts/StmTxn.java``,
``jvm/rts/src/ghcjvm/rts/StmCatchOps.java``).

Defects (all reproduced against the pre-fix tree by the embedded probe):

* D1: a nested (``orElse`` / ``catchStm`` child) transaction asked to finish
  as-retry parked the child: it registered retry watches, pinned
  ``blockedOn``, and returned ``RETRY``. The enclosing frame then re-raised
  ``STM_RETRY`` and the merged root parked again, leaving the child's group
  OPEN behind the root's park. The child's earlier claim ran the fiber-wide
  cleanup and cancelled the root's group while the root's wake carried a
  stale canonical token -- a lost wakeup with the fiber stranded BLOCKED
  and no watches left to fire.
* D2: ``Stm.retry`` (the ``retry#`` primop) with no live transaction raised
  ``STM_RETRY`` into a stack with nothing to park, instead of faulting
  ``retry# outside atomically#`` like ``readTVar#`` / ``writeTVar#`` /
  ``catchRetry#`` / ``catchStm#``.
* D3: ``StmCatchOps.abortChild`` merged a non-nested (stale or foreign)
  child into the parent, poisoning it with snapshots it never observed.
* D4: ``StmTxn.mergeChild`` merged a retry-flagged child as committed,
  silently losing the retry.
* D5: ``Stm.resumeIfPending`` left a half-armed resume (body without trace
  or vice versa) armed-but-never-resumable instead of dropping the orphan.

Fix (owned files only): a nested as-retry finish returns ``CONFLICT``
without parking (See Note [Nested Retry Never Parks] in ``StmTxn``); the
``retry#`` entry faults when ``currentTxn`` is null; ``abortChild`` condemns
instead of merging when the child is not nested under the parent;
``mergeChild`` condemns a retry-flagged child; a half-armed resume is
cleared. Roots, kin aborts, and the single root park are unchanged.

Scope (INV-TEST-001..004): only the three owned RTS files and this module
change. No upstream ``.T`` file, golden, threshold, or normalizer is
touched; no assertion is weakened. Pre-existing ``RtsPhaseCountersCheck``
``pc-stm-abort`` / ``pc-stm-conflict`` failures reproduce identically on the
pristine HEAD tree (pool-reuse aliasing, out of scope) and are reported, not
fixed, here.

* regression: the pre-fix replay (HEAD bytes of the three owned files as a
  shadowing overlay) goes red on exactly the reproducer legs
  (``w188-neg-nested-no-park``, ``w188-neg-retry-outside-faults``,
  ``w188-neg-foreign-abort-condemns``, ``w188-neg-retry-merge-condemns``,
  ``w188-neg-orphan-resume-cleared``) while the fixed tree runs the whole
  probe green;
* positive (``+``): a root retry parks exactly once (one group, canonical
  head pin) and wakes exactly once on a commit; async cancel clears the
  park and suppresses the wake; ``retry#`` with a live txn marks and raises;
  a kin abort retains reads and discards writes; the direct ``orElse``
  both-retry arm parks the merged root once;
* negative (``-``): a nested retry finish conflicts with zero watches, zero
  pins, and no wake left behind; ``retry#`` outside ``atomically#`` faults
  with the exact message and raises nothing; a foreign abort condemns
  without merging; a retry-flagged merge aborts without publishing; a
  half-armed resume is dropped; double cancel stays idle and a
  commit-after-cancel posts no wake.

Execution note: Java legs compile and run in-process (seconds). The overlay
replay needs the build outputs (``make rts-build-fast rts-test-build-fast``)
and skips without them.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

STM = ROOT / "jvm/rts/src/ghcjvm/rts/Stm.java"
STMTXN = ROOT / "jvm/rts/src/ghcjvm/rts/StmTxn.java"
STMCATCHOPS = ROOT / "jvm/rts/src/ghcjvm/rts/StmCatchOps.java"

if os.environ.get("BUILD_ROOT"):
    _br = Path(os.environ["BUILD_ROOT"])
    BUILD_ROOT = _br if _br.is_absolute() else ROOT / _br
else:
    BUILD_ROOT = ROOT / ".build"
RTS = BUILD_ROOT / "jvm" / "rts"
RTS_TEST = BUILD_ROOT / "jvm" / "rts-test"
BCPROV = BUILD_ROOT / "deps" / "bcprov-jdk18on-1.83.jar"

JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME", "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
    "/Library/Java/JavaVirtualMachines/temurin-25.jdk/Contents/Home"))
JAVA = JAVA_HOME / "bin" / "java"
JAVAC = JAVA_HOME / "bin" / "javac"

PROBE_MAIN = "ghcjvm.rts.W188StmRetryTriad"

# Legs that must FAIL on the pre-fix replay and PASS on the fixed tree: the
# exact failing-first reproducers of D1..D5.
RED_LEGS = [
    "w188-neg-nested-no-park",
    "w188-neg-nested-no-pin",
    "w188-neg-retry-outside-faults",
    "w188-neg-foreign-abort-condemns",
    "w188-neg-retry-merge-condemns",
    "w188-neg-orphan-resume-cleared",
]

POS_LEGS = [
    "w188-pos-root-parks-once",
    "w188-pos-root-canonical-pin",
    "w188-pos-root-wakes-once",
    "w188-pos-cancel-clears-park",
    "w188-pos-cancel-suppresses-wake",
    "w188-pos-retry-marks-and-raises",
    "w188-pos-kin-abort-retains",
    "w188-pos-orelse-parks-root",
]

NEG_LEGS = [
    "w188-neg-nested-no-park",
    "w188-neg-nested-no-pin",
    "w188-neg-nested-no-leftover-wake",
    "w188-neg-nested-refusal-idempotent",
    "w188-neg-retry-outside-faults",
    "w188-neg-foreign-abort-condemns",
    "w188-neg-retry-merge-condemns",
    "w188-neg-orphan-resume-cleared",
    "w188-neg-double-cancel-idle",
]


def _run(cmd: list[str], cwd: Path) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, cwd=str(cwd), capture_output=True, text=True,
                          timeout=600)


def _javac_cp(*entries: Path) -> str:
    return os.pathsep.join(str(e) for e in entries if e.exists())


def _git_show_head(path: Path) -> str:
    """Byte-exact pre-fix source of an owned file from git history."""
    rel = path.relative_to(ROOT).as_posix()
    proc = _run(["git", "show", "HEAD:" + rel], ROOT)
    if proc.returncode != 0:
        raise AssertionError(
            "git show HEAD:%s failed:\n%s%s" % (rel, proc.stdout, proc.stderr))
    head_src = proc.stdout
    try:
        work_src = path.read_text(encoding="utf-8")
    except OSError:
        work_src = None
    if work_src is None or work_src == head_src:
        # Already committed on HEAD: resolve pre-fix parent of the commit
        # that introduced Note [Nested Retry Never Parks] in StmTxn.java.
        stm_rel = STMTXN.relative_to(ROOT).as_posix()
        rev_proc = _run([
            "git", "log", "--reverse", "-S", "Note [Nested Retry Never Parks]",
            "-n", "1", "--format=%H", "--", stm_rel,
        ], ROOT)
        rev = rev_proc.stdout.strip().splitlines()[0] if (
            rev_proc.returncode == 0 and rev_proc.stdout.strip()) else ""
        if rev:
            parent_proc = _run(["git", "show", f"{rev}~1:{rel}"], ROOT)
            if parent_proc.returncode == 0:
                return parent_proc.stdout
    return head_src


def _compile_probe(sources: dict[str, str], workdir: Path) -> Path:
    """Compile probe sources (package path -> text) with strict flags."""
    pkgdir = workdir / "src" / "ghcjvm" / "rts"
    pkgdir.mkdir(parents=True, exist_ok=True)
    outdir = workdir / "classes"
    outdir.mkdir(parents=True, exist_ok=True)
    files = []
    for name, text in sources.items():
        src = pkgdir / name
        src.write_text(text, encoding="utf-8")
        files.append(str(src))
    proc = _run([str(JAVAC), "-Xlint:all", "-Werror", "-d", str(outdir),
                 "-cp", _javac_cp(RTS), *files], ROOT)
    if proc.returncode != 0:
        raise AssertionError(
            "probe javac failed:\n" + proc.stdout + proc.stderr)
    return outdir


def _run_probe(classpath: str) -> subprocess.CompletedProcess:
    return _run([str(JAVA), "-Xmx1g", "-Xverify:all", "-cp", classpath,
                 PROBE_MAIN], ROOT)


def _failed_legs(output: str) -> list[str]:
    legs = [line.split()[1].rstrip(":") for line in output.splitlines()
            if line.startswith("FAIL ") and len(line.split()) > 1]
    return legs


def _ok_legs(output: str) -> list[str]:
    return [line.split()[1].rstrip(":") for line in output.splitlines()
            if line.startswith("ok ") and len(line.split()) > 1]


class PixelW188StmRetryTriad(unittest.TestCase):
    probe_source: str = ""
    own_sources: dict[str, str] = {}
    prefix_sources: dict[str, str] = {}

    @classmethod
    def setUpClass(cls) -> None:
        missing = [p for p in (RTS, RTS_TEST) if not p.exists()]
        if missing or not JAVA.is_file() or not JAVAC.is_file():
            raise unittest.SkipTest(
                "missing build inputs (run make rts-build-fast "
                "rts-test-build-fast): %s" % missing)
        cls.own_sources = {
            "Stm.java": STM.read_text(encoding="utf-8"),
            "StmTxn.java": STMTXN.read_text(encoding="utf-8"),
            "StmCatchOps.java": STMCATCHOPS.read_text(encoding="utf-8"),
        }
        cls.prefix_sources = {
            name: _git_show_head(path) for name, path in
            (("Stm.java", STM), ("StmTxn.java", STMTXN),
             ("StmCatchOps.java", STMCATCHOPS))
        }
        cls.probe_source = PROBE
        with tempfile.TemporaryDirectory(prefix="w188-green-") as tmp:
            green = _compile_probe({"W188StmRetryTriad.java": cls.probe_source},
                                   Path(tmp))
            cp = _javac_cp(green, RTS, RTS_TEST, BCPROV)
            green_result = _run_probe(cp)
            if green_result.returncode != 0:
                raise AssertionError(
                    "probe red on the fixed tree:\n" + green_result.stdout
                    + green_result.stderr)
        cls.green_output = green_result.stdout
        with tempfile.TemporaryDirectory(prefix="w188-red-") as tmp:
            overlay = _compile_probe(
                {"Stm.java": cls.prefix_sources["Stm.java"],
                 "StmTxn.java": cls.prefix_sources["StmTxn.java"],
                 "StmCatchOps.java": cls.prefix_sources["StmCatchOps.java"],
                 "W188StmRetryTriad.java": cls.probe_source},
                Path(tmp))
            cp = _javac_cp(overlay, RTS, RTS_TEST, BCPROV)
            cls.red_result = _run_probe(cp)

    def test_regression_fix_spans_present(self) -> None:
        """The fail-closed guards are present in the owned sources."""
        txn = self.own_sources["StmTxn.java"]
        stm = self.own_sources["Stm.java"]
        ops = self.own_sources["StmCatchOps.java"]
        self.assertIn("Note [Nested Retry Never Parks]", txn)
        self.assertIn("See Note [Nested Retry Never Parks] in StmTxn", stm)
        self.assertIn("parent != null && (asRetry || retryRequested)", txn)
        self.assertIn("if (child.retryRequested())", txn)
        self.assertIn("isAncestorOfOrSelf", txn)
        self.assertIn("markCondemned", txn)
        self.assertIn("!parent.isAncestorOfOrSelf(child)", ops)
        self.assertIn("retry# outside atomically#", stm)
        self.assertIn("if (txn == null)", stm)
        self.assertIn("clearResume(fiber)", stm)

    def test_regression_prefixed_red_then_green(self) -> None:
        """Pre-fix overlay goes red on the reproducer legs; tree is green."""
        red = self.red_result
        self.assertNotEqual(
            red.returncode, 0,
            "pre-fix replay must fail:\n" + red.stdout + red.stderr)
        failed = _failed_legs(red.stdout)
        for leg in RED_LEGS:
            self.assertIn(leg, failed,
                          "red replay must fail %s, got failures=%s\n%s"
                          % (leg, failed, red.stdout))
        green_failed = _failed_legs(self.green_output)
        self.assertEqual(green_failed, [],
                         "fixed tree must be green, got %s" % green_failed)

    def test_positive_root_park_wake_and_cancel(self) -> None:
        """Single root park, single wake, clean async cancel, live retry."""
        ok = _ok_legs(self.green_output)
        for leg in POS_LEGS:
            self.assertIn(leg, ok,
                          "green run must pass %s, ok=%s\n%s"
                          % (leg, ok, self.green_output))

    def test_negative_fail_closed(self) -> None:
        """Nested/aborted invariants fail closed with no leftover wakeup."""
        ok = _ok_legs(self.green_output)
        for leg in NEG_LEGS:
            self.assertIn(leg, ok,
                          "green run must pass %s, ok=%s\n%s"
                          % (leg, ok, self.green_output))


PROBE = r"""// SPDX-License-Identifier: Apache-2.0
// Embedded w188 probe: compiled and run by
// tests/foundation/test_pixel_w188_stm_retry_triad.py, never committed.
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

public final class W188StmRetryTriad {
  private W188StmRetryTriad() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name
        + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static long wakeCount(List<String> t) {
    long n = 0;
    for (String s : t) {
      if ("stm-wake".equals(s)) {
        n++;
      }
    }
    return n;
  }

  /** Drain one write of {@code v} into {@code tv} without waking. */
  private static boolean drainWrite(TVar tv, Object v,
      List<TVar.Watch> deferred) {
    tv.commitLock.lock();
    try {
      return tv.applyWriteLocked(tv.snapshot().version, v, deferred);
    } finally {
      tv.commitLock.unlock();
    }
  }

  // ---- negative: a nested as-retry finish never parks (D1)

  private static void nestedRetryRefusesPark() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    FiberState before = f.state;
    StmTxn root = new StmTxn(t);
    StmTxn child = root.beginOrElse();
    child.read(a);
    child.requestRetry();
    check("w188-neg-nested-no-park",
        child.finish(f, true) == StmTxn.Outcome.CONFLICT,
        "nested retry parked");
    check("w188-neg-nested-no-pin",
        f.blockedOn == null && f.waitToken == null && f.state == before
            && (f.stmWatchTokens == null || f.stmWatchTokens.isEmpty()),
        "blockedOn=" + f.blockedOn + " waitToken=" + f.waitToken
            + " state=" + f.state + " tokens=" + f.stmWatchTokens);
    // Refusal is idempotent: a second finish still parks nothing.
    check("w188-neg-nested-refusal-idempotent",
        child.finish(f, true) == StmTxn.Outcome.CONFLICT
            && f.blockedOn == null
            && (f.stmWatchTokens == null || f.stmWatchTokens.isEmpty()),
        "second nested finish parked");
    // No group left behind: a commit to the read TVar wakes nobody.
    List<TVar.Watch> deferred = new ArrayList<>();
    check("w188-neg-nested-drained", drainWrite(a, 1, deferred), "no drain");
    List<MessageWakeup> pending = new ArrayList<>();
    TVar.collectRetryWakes(deferred, pending);
    check("w188-neg-nested-no-leftover-wake", pending.isEmpty(),
        "pending=" + pending.size());
  }

  // ---- negative: retry# outside atomically# faults (D2)

  private static void retryOutsideAtomicallyFaults() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    int st = Stm.retry(f);
    check("w188-neg-retry-outside-faults",
        st == Abi.FAULT && "retry# outside atomically#".equals(f.faultMessage())
            && f.raised == null,
        "status=" + st + " fault=" + f.faultMessage() + " raised=" + f.raised);
  }

  // ---- positive: retry# with a live txn marks and raises

  private static void retryMarksAndRaises() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    StmTxn root = new StmTxn(new ArrayList<>());
    f.currentTxn = root;
    Stm.retry(f);
    check("w188-pos-retry-marks-and-raises",
        root.retryRequested() && f.raised != null
            && HsException.STM_RETRY.equals(f.raised.tag()),
        "requested=" + root.retryRequested() + " raised=" + f.raised);
    f.currentTxn = null;
    f.raised = null;
  }

  // ---- negative: a foreign abort condemns without merging (D3)

  private static void foreignAbortCondemns() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(1, t);
    StmTxn parent = new StmTxn(t);
    parent.read(a);
    StmTxn foreign = new StmTxn(t);
    foreign.read(b);
    StmCatchOps.abortChild(parent, foreign);
    check("w188-neg-foreign-abort-condemns",
        parent.readsSnapshot().size() == 1
            && parent.readsSnapshot().containsKey(a)
            && !parent.validate()
            && parent.finish(f, false) == StmTxn.Outcome.ABORTED,
        "reads=" + parent.readsSnapshot());
  }

  // ---- positive: a kin abort retains reads and discards writes

  private static void kinAbortRetains() {
    List<String> t = new ArrayList<>();
    TVar a = Stm.newTVar(0, t);
    StmTxn parent = new StmTxn(t);
    parent.read(a);
    StmTxn child = parent.beginOrElse();
    child.read(a);
    child.write(a, 9);
    StmCatchOps.abortChild(parent, child);
    check("w188-pos-kin-abort-retains",
        parent.readsSnapshot().containsKey(a) && parent.validate()
            && !parent.writesSnapshot().containsKey(a),
        "reads=" + parent.readsSnapshot() + " writes=" + parent.writesSnapshot());
  }

  // ---- negative: merging a retry-flagged child condemns (D4)

  private static void retryMergeCondemns() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar a = Stm.newTVar(0, t);
    StmTxn parent = new StmTxn(t);
    parent.read(a);
    StmTxn child = parent.beginOrElse();
    child.read(a);
    child.write(a, 7);
    child.requestRetry();
    parent.mergeChild(child);
    check("w188-neg-retry-merge-condemns",
        parent.finish(f, false) == StmTxn.Outcome.ABORTED
            && Integer.valueOf(0).equals(a.readRaw()),
        "published=" + a.readRaw());
  }

  // ---- positive: a root retry parks exactly once with one group

  private static void rootParksOnce() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    StmTxn root = new StmTxn(t);
    root.read(a);
    root.read(b);
    check("w188-pos-root-parks-once",
        root.finish(f, true) == StmTxn.Outcome.RETRY
            && f.state == FiberState.BLOCKED && f.blockedOn == a
            && f.stmWatchTokens != null && f.stmWatchTokens.size() == 2,
        "state=" + f.state + " blockedOn=" + f.blockedOn);
    check("w188-pos-root-canonical-pin",
        f.waitToken != null
            && f.stmWatchTokens.get(0).group == f.stmWatchTokens.get(1).group
            && f.waitToken == f.stmWatchTokens.get(0).group.canonical(),
        "waitToken=" + f.waitToken);
  }

  // ---- positive: one commit wakes the parked root exactly once

  private static void rootWakesOnce() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    StmTxn root = new StmTxn(t);
    root.read(a);
    root.read(b);
    check("w188-pos-wake-parked", root.finish(f, true) == StmTxn.Outcome.RETRY,
        "no park");
    Fiber w = s.newFiber(0);
    StmTxn txn = new StmTxn(t);
    txn.write(a, 1);
    check("w188-pos-wake-committed",
        txn.finish(w, false) == StmTxn.Outcome.COMMITTED, "no commit");
    check("w188-pos-root-wakes-once", wakeCount(t) == 1, t.toString());
    s.caps.get(0).drainInbox();
    check("w188-pos-wake-ready",
        f.state == FiberState.READY && f.blockedOn == null,
        "state=" + f.state + " blockedOn=" + f.blockedOn);
  }

  // ---- positive: async cancel clears the whole park, suppressing the wake

  private static void cancelClearsPark() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    Fiber f = s.newFiber(0);
    StmTxn root = new StmTxn(t);
    root.read(a);
    root.read(b);
    check("w188-pos-cancel-parked",
        root.finish(f, true) == StmTxn.Outcome.RETRY, "no park");
    Stm.cancel(f);
    check("w188-pos-cancel-clears-park",
        f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null
            && (f.stmWatchTokens == null || f.stmWatchTokens.isEmpty()),
        "state=" + f.state + " blockedOn=" + f.blockedOn);
    // A commit after the cancel wakes nobody: the group is gone.
    List<TVar.Watch> deferred = new ArrayList<>();
    check("w188-pos-cancel-drained", drainWrite(b, 2, deferred), "no drain");
    int[] hookRan = {0};
    List<MessageWakeup> pending = new ArrayList<>();
    TVar.collectRetryWakesSeam(deferred, pending, () -> hookRan[0]++);
    TVar.postRetryWakes(pending, t);
    check("w188-pos-cancel-suppresses-wake",
        hookRan[0] == 0 && pending.isEmpty() && wakeCount(t) == 0,
        "hookRan=" + hookRan[0] + " pending=" + pending.size() + " " + t);
    // Double cancel stays idle.
    Stm.cancel(f);
    check("w188-neg-double-cancel-idle",
        f.state == FiberState.READY && f.blockedOn == null, "state=" + f.state);
  }

  // ---- positive: the direct orElse both-retry arm parks the merged root

  private static void orElseParksRoot() {
    List<String> t = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    TVar a = Stm.newTVar(0, t);
    TVar b = Stm.newTVar(0, t);
    StmTxn.Outcome out = Stm.orElse(f, t,
        left -> {
          left.read(a);
          Stm.retry();
        },
        right -> {
          right.read(b);
          Stm.retry();
        });
    check("w188-pos-orelse-parks-root",
        out == StmTxn.Outcome.RETRY && f.stmResumeBody != null
            && f.stmResumeTrace == t,
        "out=" + out);
    Stm.cancel(f);
  }

  // ---- negative: a half-armed resume is dropped, never stuck (D5)

  private static void orphanResumeCleared() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    f.stmResumeBody = () -> StmTxn.Outcome.ABORTED;
    f.stmResumeTrace = null;
    check("w188-neg-orphan-resume-cleared",
        Stm.resumeIfPending(f) == null && f.stmResumeBody == null
            && f.stmResumeTrace == null,
        "orphan body stuck");
    Fiber g = s.newFiber(0);
    g.stmResumeBody = null;
    g.stmResumeTrace = new ArrayList<>();
    check("w188-neg-orphan-trace-cleared",
        Stm.resumeIfPending(g) == null && g.stmResumeBody == null
            && g.stmResumeTrace == null,
        "orphan trace stuck");
  }

  public static void main(String[] args) {
    nestedRetryRefusesPark();
    retryOutsideAtomicallyFaults();
    retryMarksAndRaises();
    foreignAbortCondemns();
    kinAbortRetains();
    retryMergeCondemns();
    rootParksOnce();
    rootWakesOnce();
    cancelClearsPark();
    orElseParksRoot();
    orphanResumeCleared();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("w188-cases " + passed);
  }
}
"""


if __name__ == "__main__":
    unittest.main()
