# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel weak finalizer/trace hardening (w189-07).

The Java check class under test is embedded below as ``JAVA_CHECK_SRC``
(``ghcjvm.rts.W189WeakTraceTriadCheck``): it is written to a scratch
directory, strict-compiled against the RTS sources (``javac -Xlint:all
-Werror``), and run live whenever a JDK is present (otherwise those legs
skip loudly instead of faking green). The three owned production files
under test are ``Weak.java`` / ``WeakResume.java`` / ``WeakTrace.java``.

Regression: the six ``trace.regression.*`` legs below are the
failing-first pin for this slice. The shape-guard arms
(``faultLiveNullValue`` / ``faultDeadAction``), the null-candidate abort
seam (``checkNoNullCandidates``), the lock-order seams
(``stripeLockFor`` / ``holdsInstanceLock``), the ``sweepDead`` message
contracts, and the ``WeakResume.run`` null guard do not exist (or throw
nothing) on the pre-change tree: the embedded check fails to compile
there, and the runtime-message legs print FAIL. They pass after.

Positive (+): live ``deRefWeak#`` reads, explicit-finalize publish /
clear / sweep, newest-first C attach order, key-live pass survival,
pass death followed by miss-shaped ``deRefWeak#`` / ``finalizeWeak#``,
batch sweep accounting, resume return/info shapes, lock-seam
observability, and the bounded concurrent hammer completing.

Negative (-): non-heap keys, data finalizer actions, and null lanes
fault closed without touching the registry; double finalization,
dead-weak attach, and post-death dereference report the miss shape
(w0=0 plus the canonical DUMMY sentinel, never a bare null); non-Weak
lanes refuse; null fibers throw; null candidate lists and null sweep
inputs refuse deterministically; null resume fibers throw.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
RTS_SRC = ROOT / "jvm/rts/src"
WEAK_SRC = RTS_SRC / "ghcjvm/rts/Weak.java"
WEAK_TRACE = RTS_SRC / "ghcjvm/rts/WeakTrace.java"
WEAK_RESUME = RTS_SRC / "ghcjvm/rts/WeakResume.java"
FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

JAVA_CHECK_CLASS = "ghcjvm.rts.W189WeakTraceTriadCheck"
JAVA_CHECK_FILE = "W189WeakTraceTriadCheck.java"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "trace.regression-deref-null-value-arm",
    "trace.regression-dead-action-arm",
    "trace.regression-null-candidate-abort",
    "trace.regression-lock-seams",
    "trace.regression-resume-null-guard",
    "trace.regression-sweep-contracts",
    "trace.deref-live-reads-value",
    "trace.finalize-winner-publishes-action",
    "trace.finalize-clears-and-sweeps",
    "trace.addc-live-newest-first",
    "trace.pass-keeps-live-key",
    "trace.pass-death-then-deref-misses",
    "trace.pass-death-then-finalize-misses",
    "trace.pass-batch-sweeps-registry",
    "trace.resume-run-returns",
    "trace.resume-info-shapes",
    "trace.lock-seams-observable",
    "trace.concurrent-hammer-completes",
    "trace.non-heap-key-refuses",
    "trace.data-action-refuses",
    "trace.null-lanes-refuse",
    "trace.non-weak-lanes-refuse",
    "trace.double-finalize-misses",
    "trace.dead-addc-zero-no-prepend",
    "trace.null-fibers-throw",
    "trace.sweep-null-contracts",
    "trace.null-candidates-refuse",
    "trace.resume-null-fiber-throws",
)

# Failing-first subset: the shape-guard arms, the null-candidate seam,
# the lock seams, and the resume null guard do not exist (or throw
# nothing) on the pre-change tree, and the sweep messages differ there.
REGRESSION_LEGS = (
    "trace.regression-deref-null-value-arm",
    "trace.regression-dead-action-arm",
    "trace.regression-null-candidate-abort",
    "trace.regression-lock-seams",
    "trace.regression-resume-null-guard",
    "trace.regression-sweep-contracts",
)

# Markers introduced by this slice; the pre-change baseline is the
# parent of the commit that first carries them (never bare HEAD:).
DEREF_MARKER = "live weak with null value"
ACTION_MARKER = "finalizeWeak# action is the dead sentinel"
CANDIDATE_MARKER = "null weak candidate in registry snapshot"
LOCK_MARKER = "Weak lock order and deadlock diagnosis"
RESUME_MARKER = "WeakResume.run fiber"
NOTE_TITLES = {
    "Weak live-read and delivery shape guards": WEAK_SRC,
    "Weak lock order and deadlock diagnosis": WEAK_SRC,
    "Weak null-candidate fail-closed abort": WEAK_TRACE,
}


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _resolve_head_source() -> str:
    """Parent commit(s) before the shape-guard marker, or HEAD fallback."""
    try:
        proc = subprocess.run(
            ["git", "log", "-n", "1", "--reverse", "--format=%P",
             "-S", DEREF_MARKER, "--", "jvm/rts/src/ghcjvm/rts/Weak.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return "HEAD"
    parents = (proc.stdout or "").strip()
    if proc.returncode != 0 or not parents:
        return "HEAD"
    return parents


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


JAVA_CHECK_SRC = """// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

// Focused w189 weak finalizer/trace probe: live-read and delivery shape
// guards, bounded candidate handling, lock-order seams, and the resume
// null guard. JVM-only; no native builds, no GC timing, no host
// weak-reference mechanism anywhere in this file.
public final class W189WeakTraceTriadCheck {
  private W189WeakTraceTriadCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static final Info BOX_INFO =
      Info.constructor("W189WeakTraceTriadCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "w189-weak-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during w189 weak-trace check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  public static void main(String[] args) throws Exception {
    deregLiveRead();
    finalizeWinner();
    attachOrder();
    passLiveAndDeath();
    resumeShapes();
    lockSeams();
    refusals();
    seamContracts();
    hammer();
    if (!FAILURES.isEmpty()) {
      System.out.println("w189-weak-trace-triad FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("w189-weak-trace-triad ok");
  }

  private static void deregLiveRead() {
    Weak.resetForTest();
    Fiber f = fresh();
    Object k = box("k");
    Object v = box("v");
    int st = Weak.mk(f, k, v, act());
    Weak w = (Weak) f.r[0];
    check("trace.deref-live-reads-value",
        st == Abi.RETURN && Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 1 && f.r[0] == v,
        "status=" + st + " w0=" + f.w[0]);
  }

  private static void finalizeWinner() {
    Weak.resetForTest();
    Fiber f = fresh();
    Object fin = act();
    Weak.mk(f, box("k"), box("v"), fin);
    Weak w = (Weak) f.r[0];
    int before = Weak.registrySize();
    int st = Weak.finalizeExplicit(f, w);
    check("trace.finalize-winner-publishes-action",
        st == Abi.RETURN && f.w[0] == 1 && f.r[0] == fin,
        "status=" + st + " w0=" + f.w[0]);
    check("trace.finalize-clears-and-sweeps",
        w.key() == null && w.value() == null && w.action() == null
            && Weak.registrySize() == before - 1,
        "size=" + Weak.registrySize());
    int again = Weak.finalizeExplicit(f, w);
    check("trace.double-finalize-misses",
        again == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY,
        "status=" + again + " w0=" + f.w[0]);
  }

  private static void attachOrder() {
    Weak.resetForTest();
    Fiber f = fresh();
    Weak.mkNoFinalizer(f, box("k"), box("v"));
    Weak w = (Weak) f.r[0];
    Addr release = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    int a1 = Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    int a2 = Weak.addC(f, free, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    List<Weak.CFinalizer> peek = Weak.peekCFinalizers(w);
    check("trace.addc-live-newest-first",
        a1 == Abi.RETURN && a2 == Abi.RETURN && peek.size() == 2
            && peek.get(0).fp == free && peek.get(1).fp == release,
        "size=" + peek.size());
    int fin = Weak.finalizeExplicit(f, w);
    int dead = Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("trace.dead-addc-zero-no-prepend",
        fin == Abi.RETURN && dead == Abi.RETURN && f.w[0] == 0
            && Weak.peekCFinalizers(w).isEmpty(),
        "w0=" + f.w[0]);
  }

  private static void passLiveAndDeath() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Object k = box("k");
    Object v = box("v");
    int built = Weak.mk(mut, k, v, act());
    Weak w = (Weak) mut.r[0];
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("trace.pass-keeps-live-key",
        built == Abi.RETURN && !live.aborted && live.deaths == 0,
        "aborted=" + live.aborted + " deaths=" + live.deaths);
    RootSnapshot deadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    boolean missed =
        Weak.deRef(mut, w) == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY;
    check("trace.pass-death-then-deref-misses",
        !dead.aborted && dead.deaths == 1 && dead.deathRecords.size() == 1 && missed,
        "aborted=" + dead.aborted + " deaths=" + dead.deaths);
    int fin = Weak.finalizeExplicit(mut, w);
    check("trace.pass-death-then-finalize-misses",
        fin == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY,
        "status=" + fin + " w0=" + mut.w[0]);
    check("trace.pass-batch-sweeps-registry", Weak.registrySize() == 0,
        "size=" + Weak.registrySize());
  }

  private static void resumeShapes() {
    Fiber f = fresh();
    Info create = WeakResume.createFrame();
    Info attach = WeakResume.attachFrame();
    Code code = create.code;
    int r0 = code.run(0, f);
    int r1 = code.run(1, f);
    check("trace.resume-run-returns", r0 == Abi.RETURN && r1 == Abi.RETURN,
        "r0=" + r0 + " r1=" + r1);
    check("trace.resume-info-shapes",
        create != null && attach != null && Dispatcher.hasResumeNext(create)
            && Dispatcher.hasResumeNext(attach) && code.info(0) == create
            && code.info(1) == attach,
        "resume descriptor mismatch");
  }

  private static void lockSeams() {
    Weak.resetForTest();
    Fiber f = fresh();
    Weak.mkNoFinalizer(f, box("k1"), box("v1"));
    Weak w1 = (Weak) f.r[0];
    Weak.mkNoFinalizer(f, box("k2"), box("v2"));
    Weak w2 = (Weak) f.r[0];
    Object lock = Weak.stripeLockFor(w1);
    boolean sameStripe = w1.stripeIndex() == w2.stripeIndex();
    check("trace.lock-seams-observable",
        lock != null && (!sameStripe || Weak.stripeLockFor(w2) == lock)
            && !Weak.holdsInstanceLock(w1),
        "sameStripe=" + sameStripe);
    final boolean[] held = new boolean[1];
    synchronized (w1) {
      held[0] = Weak.holdsInstanceLock(w1);
    }
    boolean stripeNull = false;
    try {
      Weak.stripeLockFor(null);
    } catch (NullPointerException e) {
      stripeNull = "Weak.stripeLockFor".equals(e.getMessage());
    }
    boolean holdsNull = false;
    try {
      Weak.holdsInstanceLock(null);
    } catch (NullPointerException e) {
      holdsNull = "Weak.holdsInstanceLock".equals(e.getMessage());
    }
    check("trace.regression-lock-seams", held[0] && stripeNull && holdsNull,
        "held=" + held[0]);
  }

  private static void refusals() {
    Weak.resetForTest();
    Fiber f = fresh();
    Object key = box("key");
    Object val = box("val");
    Object fin = act();
    int size0 = Weak.registrySize();
    boolean heapRefused = Weak.mk(f, "nope", val, fin) == Abi.FAULT;
    boolean dataRefused = Weak.mk(f, key, val, box("d")) == Abi.FAULT;
    check("trace.non-heap-key-refuses", heapRefused && Weak.registrySize() == size0,
        "size=" + Weak.registrySize());
    check("trace.data-action-refuses", dataRefused && Weak.registrySize() == size0,
        "size=" + Weak.registrySize());
    boolean nullsRefused = Weak.mk(f, null, val, fin) == Abi.FAULT
        && Weak.mk(f, key, null, fin) == Abi.FAULT
        && Weak.mk(f, key, val, null) == Abi.FAULT
        && Weak.mkNoFinalizer(f, null, val) == Abi.FAULT
        && Weak.mkNoFinalizer(f, key, null) == Abi.FAULT;
    check("trace.null-lanes-refuse", nullsRefused && Weak.registrySize() == size0,
        "size=" + Weak.registrySize());
    Addr release = LibdwDisabled.poolReleaseAddress();
    boolean lanesRefuse = Weak.deRef(f, new Object()) == Abi.FAULT
        && Weak.deRef(f, null) == Abi.FAULT
        && Weak.finalizeExplicit(f, "w") == Abi.FAULT
        && Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), box("x"))
            == Abi.FAULT;
    check("trace.non-weak-lanes-refuse", lanesRefuse && Weak.registrySize() == size0,
        "size=" + Weak.registrySize());
    int npe = 0;
    try {
      Weak.mk(null, key, val, fin);
    } catch (NullPointerException e) {
      npe++;
    }
    try {
      Weak.mkNoFinalizer(null, key, val);
    } catch (NullPointerException e) {
      npe++;
    }
    try {
      Weak.deRef(null, key);
    } catch (NullPointerException e) {
      npe++;
    }
    try {
      Weak.addC(null, release, Addr.nullAddr(), 0L, Addr.nullAddr(), key);
    } catch (NullPointerException e) {
      npe++;
    }
    try {
      Weak.finalizeExplicit(null, key);
    } catch (NullPointerException e) {
      npe++;
    }
    try {
      Weak.mkProven(null, key, val, fin);
    } catch (NullPointerException e) {
      npe++;
    }
    check("trace.null-fibers-throw", npe == 6 && Weak.registrySize() == size0,
        "npe=" + npe);
  }

  private static void seamContracts() {
    Fiber f = fresh();
    boolean sweepListType = false;
    String sweepListMsg = null;
    try {
      Weak.sweepDead(null);
    } catch (NullPointerException e) {
      sweepListType = true;
      sweepListMsg = e.getMessage();
    }
    boolean sweepElemType = false;
    String sweepElemMsg = null;
    try {
      List<Weak> one = new ArrayList<>();
      one.add(null);
      Weak.sweepDead(one);
    } catch (IllegalArgumentException e) {
      sweepElemType = true;
      sweepElemMsg = e.getMessage();
    }
    check("trace.sweep-null-contracts", sweepListType && sweepElemType, "no refusal");
    check("trace.regression-sweep-contracts",
        "Weak.sweepDead".equals(sweepListMsg)
            && "Weak.sweepDead null element".equals(sweepElemMsg),
        "list=" + sweepListMsg + " elem=" + sweepElemMsg);
    boolean cleanSilent = false;
    try {
      WeakTrace.checkNoNullCandidates(new ArrayList<>());
      cleanSilent = true;
    } catch (RuntimeException e) {
      cleanSilent = false;
    }
    boolean elemType = false;
    String elemMsg = null;
    try {
      List<Weak> one = new ArrayList<>();
      one.add(null);
      WeakTrace.checkNoNullCandidates(one);
    } catch (WeakTrace.UnsupportedRootException e) {
      elemType = true;
      elemMsg = e.getMessage();
    }
    boolean listType = false;
    String listMsg = null;
    try {
      WeakTrace.checkNoNullCandidates(null);
    } catch (NullPointerException e) {
      listType = true;
      listMsg = e.getMessage();
    }
    check("trace.null-candidates-refuse", cleanSilent && elemType && listType,
        "no refusal");
    check("trace.regression-null-candidate-abort",
        "null weak candidate in registry snapshot".equals(elemMsg)
            && "WeakTrace null candidate list".equals(listMsg),
        "elem=" + elemMsg + " list=" + listMsg);
    int arm1 = Weak.faultLiveNullValue(f);
    int arm2 = Weak.faultDeadAction(f);
    check("trace.regression-deref-null-value-arm", arm1 == Abi.FAULT, "arm=" + arm1);
    check("trace.regression-dead-action-arm", arm2 == Abi.FAULT, "arm=" + arm2);
    boolean resumeNullType = false;
    String resumeNullMsg = null;
    try {
      WeakResume.createFrame().code.run(0, null);
    } catch (NullPointerException e) {
      resumeNullType = true;
      resumeNullMsg = e.getMessage();
    }
    check("trace.resume-null-fiber-throws", resumeNullType, "no throw");
    check("trace.regression-resume-null-guard",
        "WeakResume.run fiber".equals(resumeNullMsg), "msg=" + resumeNullMsg);
  }

  private static void hammer() throws Exception {
    Weak.resetForTest();
    final int iters = 50;
    final CountDownLatch start = new CountDownLatch(1);
    final CountDownLatch done = new CountDownLatch(8);
    final AtomicReference<String> err = new AtomicReference<>();
    List<Thread> workers = new ArrayList<>();
    for (int t = 0; t < 8; t++) {
      Thread th = new Thread(() -> {
        try {
          start.await();
          for (int i = 0; i < iters; i++) {
            Fiber f = fresh();
            Object v = box("v");
            int st = Weak.mkNoFinalizer(f, box("k"), v);
            if (st != Abi.RETURN) {
              err.compareAndSet(null, "mk=" + st);
              return;
            }
            Weak w = (Weak) f.r[0];
            int d = Weak.deRef(f, w);
            if (d != Abi.RETURN || f.w[0] != 1 || f.r[0] != v) {
              err.compareAndSet(null, "deref");
              return;
            }
            int ac = Weak.addC(f, LibdwDisabled.poolReleaseAddress(), Addr.nullAddr(),
                0L, Addr.nullAddr(), w);
            if (ac != Abi.RETURN || f.w[0] != 1) {
              err.compareAndSet(null, "addc=" + ac);
              return;
            }
            int fn = Weak.finalizeExplicit(f, w);
            if (fn != Abi.RETURN || f.w[0] != 0 || f.r[0] != Weak.DUMMY) {
              err.compareAndSet(null, "fin=" + fn);
              return;
            }
          }
        } catch (Throwable thrown) {
          err.compareAndSet(null, thrown.toString());
        } finally {
          done.countDown();
        }
      });
      th.setDaemon(true);
      workers.add(th);
    }
    for (Thread th : workers) {
      th.start();
    }
    start.countDown();
    boolean joined = done.await(60, TimeUnit.SECONDS);
    check("trace.concurrent-hammer-completes", joined && err.get() == null,
        "joined=" + joined + " err=" + err.get());
    Weak.resetForTest();
  }
}
"""


def _run_java_check(extra_args=()):
    """Strict-compile the embedded check against the RTS sources, run it live."""
    with tempfile.TemporaryDirectory(prefix="w189-weak-trace-classes-") as tmp:
        srcdir = Path(tmp) / "src" / "ghcjvm" / "rts"
        srcdir.mkdir(parents=True)
        (srcdir / JAVA_CHECK_FILE).write_text(JAVA_CHECK_SRC, encoding="utf-8")
        classes = Path(tmp) / "classes"
        classes.mkdir()
        build = subprocess.run(
            [shutil.which("javac"), "-Xlint:all", "-Werror",
             "-d", str(classes),
             "--source-path", str(RTS_SRC),
             str(srcdir / JAVA_CHECK_FILE)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        assert build.returncode == 0, \
            "strict javac failed:\n" + build.stderr[-4000:]
        proc = subprocess.run(
            [shutil.which("java"), *extra_args, "-Xmx1g", "-cp", str(classes),
             JAVA_CHECK_CLASS],
            cwd=str(ROOT), capture_output=True, text=True, timeout=180)
        return proc


def _write_embedded_to_tmp():
    """Materialize the embedded check so the source linter can read it."""
    tmp = Path(tempfile.mkdtemp(prefix="w189-weak-trace-lint-"))
    path = tmp / JAVA_CHECK_FILE
    path.write_text(JAVA_CHECK_SRC, encoding="utf-8")
    return path


class StaticChecks(unittest.TestCase):
    def test_check_embeds_all_legs(self) -> None:
        """Every + / - / regression leg is pinned by name in the check."""
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, JAVA_CHECK_SRC, "leg not pinned: " + leg)
        for leg in REGRESSION_LEGS:
            self.assertIn(leg, LEG_NAMES, "regression leg outside leg list: " + leg)

    def test_fix_markers_present_in_current_tree(self) -> None:
        """The hardening markers are in the current owned sources."""
        weak = WEAK_SRC.read_text(encoding="utf-8")
        self.assertIn(DEREF_MARKER, weak, "deRef shape guard missing from Weak")
        self.assertIn(ACTION_MARKER, weak, "finalize shape guard missing from Weak")
        self.assertIn(LOCK_MARKER, weak, "lock-order Note missing from Weak")
        self.assertIn("See Note [Weak live-read and delivery shape guards]", weak,
                      "shape-guard cross-reference missing from Weak")
        self.assertIn("See Note [Weak lock order and deadlock diagnosis]", weak,
                      "lock-order cross-reference missing from Weak")
        self.assertIn("See Note [Weak null-candidate fail-closed abort]", WEAK_TRACE.read_text(
            encoding="utf-8"), "candidate-abort cross-reference missing from WeakTrace")
        self.assertIn(CANDIDATE_MARKER, WEAK_TRACE.read_text(encoding="utf-8"),
                      "null-candidate abort missing from WeakTrace")
        self.assertIn(RESUME_MARKER, WEAK_RESUME.read_text(encoding="utf-8"),
                      "null guard missing from WeakResume")

    def test_head_source_baseline_predates_fix(self) -> None:
        """The pre-change baseline (marker parent, else HEAD) lacks the fix."""
        baseline = _resolve_head_source()
        self.assertTrue(
            baseline == "HEAD"
            or re.fullmatch(r"[0-9a-f]{40}( [0-9a-f]{40})*", baseline),
            "baseline is not a parent list or HEAD: " + baseline)
        if baseline == "HEAD":
            return
        parent = baseline.split()[0]
        proc = subprocess.run(
            ["git", "show", "%s:jvm/rts/src/ghcjvm/rts/Weak.java" % parent],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, "cannot read baseline: " + proc.stderr[-500:])
        self.assertNotIn(DEREF_MARKER, proc.stdout,
                         "baseline already carries the fix: " + parent)

    def test_no_host_weak_ref_mechanism(self) -> None:
        """INV-HEAP-003: no host weak-ref mechanism (prose excluded)."""
        self.assertNotIn("import java.lang.ref", JAVA_CHECK_SRC,
                         "host weak-ref import in embedded check")
        self.assertNotIn("WeakReference", JAVA_CHECK_SRC,
                         "host WeakReference in embedded check")
        for path in (WEAK_SRC, WEAK_TRACE, WEAK_RESUME):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("import java.lang.ref", text,
                             "host weak-ref import in " + path.name)

    def test_zero_new_flags(self) -> None:
        """The check reads no sysprop and names no CLI flags."""
        self.assertNotIn("System.getenv", JAVA_CHECK_SRC, "new env read in check")
        self.assertNotIn("getProperty", JAVA_CHECK_SRC, "new sysprop read in check")
        self.assertNotIn("setProperty", JAVA_CHECK_SRC, "sysprop write in check")
        self.assertNotIn("clearProperty", JAVA_CHECK_SRC, "sysprop clear in check")
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", JAVA_CHECK_SRC):
            self.fail("new flag literal in check: " + match.group(1))

    def test_flag_sprawl_registry_untouched(self) -> None:
        """The registry records no new flag: this lane adds none."""
        if not FLAG_REGISTRY.is_file():
            self.skipTest("flag-sprawl registry absent from this sparse checkout")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", str(FLAG_REGISTRY)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, "git status failed: " + proc.stderr[-1000:])
        self.assertEqual(proc.stdout.strip(), "",
                         "flag-sprawl registry modified: " + proc.stdout.strip())

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        for title, path in NOTE_TITLES.items():
            text = path.read_text(encoding="utf-8")
            bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", text)
            self.assertEqual(
                len(re.findall(r"Note \[" + re.escape(title) + r"\]", bare)), 1,
                "Note [%s] not defined exactly once in %s" % (title, path.name))
        owned = {
            name: path.read_text(encoding="utf-8")
            for name, path in (("Weak.java", WEAK_SRC),
                               ("WeakTrace.java", WEAK_TRACE),
                               ("WeakResume.java", WEAK_RESUME))
        }
        for name, text in owned.items():
            for match in re.finditer(r"See\s+Note\s*\[([^\]\n]+)\]", text):
                title = match.group(1).strip()
                if title in NOTE_TITLES:
                    defining = NOTE_TITLES[title].read_text(encoding="utf-8")
                    defining_bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", defining)
                    self.assertIn("Note [%s]" % title, defining_bare,
                                  "dangling See Note [%s] in %s" % (title, name))
        self.assertNotIn("See Note", JAVA_CHECK_SRC,
                         "dangling cross-file See Note in the embedded check")
        self.assertNotIn("Note [", JAVA_CHECK_SRC,
                         "Note definition inside the embedded check")

    def test_embedded_check_is_lint_clean(self) -> None:
        path = _write_embedded_to_tmp()
        try:
            findings, _ = lint.lint_roots([path])
        finally:
            shutil.rmtree(path.parent, ignore_errors=True)
        self.assertEqual(findings, [], "lint findings on the check: %r" % (findings,))


class JavaWeakTraceTriad(unittest.TestCase):
    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: run deferred to a JDK gate")
        proc = _run_java_check()
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:])
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        self.assertIn("w189-weak-trace-triad ok",
                      proc.stdout.splitlines(),
                      "final tally must be its own line")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with -Dghcjvm.fastRuntime=true; identical verdicts."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: run deferred to a JDK gate")
        proc = _run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",))
        self.assertEqual(proc.returncode, 0,
                         "Java check failed (fastRuntime):\n" + proc.stderr[-4000:])
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout,
                          "missing leg marker (fastRuntime): " + leg)
        self.assertIn("w189-weak-trace-triad ok",
                      proc.stdout.splitlines(),
                      "final tally must be its own line (fastRuntime)")


if __name__ == "__main__":
    unittest.main()
