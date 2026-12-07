# SPDX-License-Identifier: Apache-2.0
"""Pixel W187 bound-thread ownership triad: isCurrentThreadBound# carrier proof,
bound-task affinity on safe FFI reentry, and illegal unbound release refusal.

Scope (owned only): ``jvm/rts/src/ghcjvm/rts/BoundThread.java``,
``jvm/rts/src/ghcjvm/rts/BoundTask.java``,
``jvm/rts/src/ghcjvm/rts/BoundTaskEligibility.java``, plus this module.

Finding: the three owned modules tracked bound-thread state without owning
it. ``BoundThread`` recorded the carrier but exposed no ``isCurrentThreadBound#``
proof (the fiber ``osBound`` flag alone is carrier-blind: a flagged fiber
evaluated off its carrier, or any foreign thread, could not be told apart),
and its join-timeout path called ``Thread.setDaemon`` on a live carrier,
which always throws ``IllegalThreadStateException`` instead of the documented
refusal. ``BoundTask.bind`` accepted the bound carrier as its own helper,
aliasing owner and helper on safe-FFI reentry instead of routing the carrier
through the owner path, and offered no carrier-gated reentry at all (any
thread could absorb an outstanding offer). ``BoundTaskEligibility.search``
dropped the asking carrier on the HELPER site, so a HELPER search issued from
the bound carrier released unbound work onto the bound task's carrier.

INV-QUAL-007 triad mapping (all legs in this module):

* regression: the fixed sources pin the new ownership spans while three
  single-span syntheses (carrier-blind ``isCurrentThreadBound``, admitted
  self-bind, carrier-dropping HELPER search) each fail the same driver legs
  at runtime and go red; the fixed tree runs every harness green.
* positive (+): valid, boundary, and state-machine inputs end to end:
  inside/outside/foreign ``isCurrentThreadBound#`` legs, carrier/tid identity
  with ownership cleared at scope exit, self-bind refusal without mutation,
  owner-only reentry absorb/pending/no-op legs, HELPER release refusal from
  the bound carrier with queue untouched, plus the committed
  ``BoundTaskCheck``/``ThreadLabelOpsCheck`` harnesses.
* negative (-): out-of-contract shapes fail closed at runtime with counters
  and phases untouched: null carriers/callers, foreign reentry callers,
  foreign bind generations, and HELPER null carriers; the owned sources
  carry no test-name special-casing and none of the three broken shapes.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BOUNDTHREAD = ROOT / "jvm/rts/src/ghcjvm/rts/BoundThread.java"
BOUNDTASK = ROOT / "jvm/rts/src/ghcjvm/rts/BoundTask.java"
ELIGIBILITY = ROOT / "jvm/rts/src/ghcjvm/rts/BoundTaskEligibility.java"

if os.environ.get("BUILD_ROOT"):
    _br = Path(os.environ["BUILD_ROOT"])
    BUILD_ROOT = _br if _br.is_absolute() else ROOT / _br
else:
    BUILD_ROOT = ROOT / ".build"
RTS = BUILD_ROOT / "jvm" / "rts"
RTS_TEST = BUILD_ROOT / "jvm" / "rts-test"

_PINNED_JAVA_HOME = Path(
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
    "/Library/Java/JavaVirtualMachines/temurin-25.jdk/Contents/Home")


def _java_home() -> Path | None:
    for cand in (os.environ.get("JAVA_HOME"), str(_PINNED_JAVA_HOME)):
        if cand:
            home = Path(cand)
            if (home / "bin" / "java").is_file() and (home / "bin" / "javac").is_file():
                return home
    return None


CHECK_TIMEOUT_S = 300

# Embedded runtime driver (package ghcjvm.rts): pins exactly the ownership
# edges no committed harness covers. Compiled to a temp dir against the
# built RTS; every leg prints "ok <name>" and any failure exits nonzero.
DRIVER_SRC = r"""// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

public final class W187BoundThreadDriver {
  private W187BoundThreadDriver() {}

  static int checks;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
  }

  static Fiber fiber(boolean osBound, FiberState state) {
    Fiber f = new Fiber(1000L, 64, false);
    f.osBound = osBound;
    f.state = state;
    return f;
  }

  static BoundTask attached() {
    Fiber f = fiber(true, FiberState.RUNNING);
    BoundTask t = new BoundTask();
    t.attach(f, new Thread("w187-task"));
    return t;
  }

  static void boundOwnership() throws Exception {
    BoundThread bt = new BoundThread(new ArrayList<>());
    check("bound-preentry-false", !bt.isCurrentThreadBound(), "true before entry");
    check("bound-preentry-carrier-false",
        !bt.isBoundCarrier(Thread.currentThread()), "carrier before entry");
    AtomicReference<Thread> insideCarrier = new AtomicReference<>();
    AtomicReference<Boolean> insideBound = new AtomicReference<>();
    AtomicReference<Boolean> insideIsCarrier = new AtomicReference<>();
    AtomicReference<Long> insideTid = new AtomicReference<>();
    String out =
        bt.runBound(
            () -> {
              insideCarrier.set(Thread.currentThread());
              insideBound.set(bt.isCurrentThreadBound());
              insideIsCarrier.set(bt.isBoundCarrier(Thread.currentThread()));
              insideTid.set(bt.carrierJvmThreadId());
              return "w187-ok";
            });
    check("bound-result", "w187-ok".equals(out), String.valueOf(out));
    check("bound-inside-true", Boolean.TRUE.equals(insideBound.get()), "false on carrier");
    check("bound-inside-carrier", Boolean.TRUE.equals(insideIsCarrier.get()),
        "not carrier inside");
    check("bound-inside-tid",
        insideTid.get() != null
            && insideTid.get() == insideCarrier.get().threadId()
            && insideTid.get() == bt.carrierJvmThreadId(),
        "tid mismatch");
    check("bound-entered", bt.wasEntered(), "not entered");
    check("bound-outside-false", !bt.isCurrentThreadBound(), "stale true after exit");
    check("bound-ownership-cleared",
        !bt.isBoundCarrier(insideCarrier.get()), "carrier record kept");
    check("bound-tid-kept", bt.carrierJvmThreadId() == insideTid.get(), "tid diagnostic lost");
    AtomicReference<Boolean> foreignHit = new AtomicReference<>(null);
    Thread q =
        new Thread(
            () -> foreignHit.set(
                bt.isCurrentThreadBound() || bt.isBoundCarrier(Thread.currentThread())),
            "w187-foreign");
    q.setDaemon(true);
    q.start();
    q.join(5000L);
    check("bound-foreign-joined", !q.isAlive(), "foreign thread hung");
    check("bound-foreign-false", Boolean.FALSE.equals(foreignHit.get()), "foreign bound");
    RuntimeException boom = new RuntimeException("w187-boom");
    try {
      String ignored = bt.runBound(
          () -> {
            throw boom;
          });
      check("bound-rethrow", false, "swallowed, returned " + ignored);
    } catch (RuntimeException e) {
      check("bound-rethrow", e == boom, "wrapped: " + e);
    }
    try {
      bt.isBoundCarrier(null);
      check("bound-null-refused", false, "admitted");
    } catch (NullPointerException e) {
      check("bound-null-refused", true, "thrown");
    }
  }

  static void taskAffinity() {
    BoundTask t = attached();
    Thread carrier = t.boundCarrier();
    check("task-iscarrier-true", t.isBoundCarrier(carrier), "not carrier");
    check("task-iscarrier-false", !t.isBoundCarrier(new Thread("w187-x")), "stranger bound");
    try {
      t.isBoundCarrier(null);
      check("task-iscarrier-null", false, "admitted");
    } catch (NullPointerException e) {
      check("task-iscarrier-null", true, "thrown");
    }
    check("task-iscarrier-unattached",
        !new BoundTask().isBoundCarrier(new Thread("w187-y")), "unattached bound");

    // Self-bind: the bound carrier never binds its own offer as a helper.
    BoundTask s = attached();
    Thread sc = s.boundCarrier();
    long g = s.offer();
    check("task-selfbind-refused", !s.bind(g, sc), "self-bind won");
    check("task-selfbind-phase", s.phase() == BoundTask.Phase.OFFERED,
        String.valueOf(s.phase()));
    check("task-selfbind-nocarrier", s.helperCarrier() == null, "carrier set");
    check("task-selfbind-live", s.isLive(g), "generation disturbed");
    Thread h = new Thread("w187-helper");
    check("task-selfbind-then-bind", s.bind(g, h), "real bind refused");
    check("task-selfbind-then-ack", s.ack(g), "ack refused");

    // Reentry absorb: owner-only revoke of a live OFFERED offer.
    BoundTask r = attached();
    Thread rc = r.boundCarrier();
    long rg = r.offer();
    check("task-reenter-foreign", !r.reenterOnBoundCarrier(new Thread("w187-stranger")),
        "foreigner absorbed");
    check("task-reenter-foreign-kept",
        r.phase() == BoundTask.Phase.OFFERED && r.isLive(rg), "foreigner mutated");
    check("task-reenter-absorb", r.reenterOnBoundCarrier(rc), "not absorbed");
    check("task-reenter-idle", r.phase() == BoundTask.Phase.IDLE, String.valueOf(r.phase()));
    check("task-reenter-gen-dead",
        !r.isLive(rg) && !r.bind(rg, new Thread("w187-late")) && !r.ack(rg),
        "dead generation live");
    long rg2 = r.offer();
    check("task-reenter-next", rg2 == rg + 1 && r.isLive(rg2), "g2=" + rg2);

    // Reentry while HELD arms return-pending; the helper ACK is still required.
    BoundTask v = attached();
    Thread vc = v.boundCarrier();
    long vg = v.offer();
    Thread vh = new Thread("w187-vh");
    check("task-reenter-held-bind", v.bind(vg, vh), "bind refused");
    check("task-reenter-held", !v.reenterOnBoundCarrier(vc), "HELD absorbed");
    check("task-reenter-held-pending",
        v.isReturnPending() && v.phase() == BoundTask.Phase.HELD,
        String.valueOf(v.phase()));
    check("task-reenter-held-ack", v.ack(vg), "ACK refused");
    check("task-reenter-held-released", v.isReleased(), "not released");

    // IDLE and RELEASED reentry are no-ops.
    BoundTask w = attached();
    check("task-reenter-idle-noop", !w.reenterOnBoundCarrier(w.boundCarrier()),
        "absorbed IDLE");
    try {
      w.reenterOnBoundCarrier(null);
      check("task-reenter-null", false, "admitted");
    } catch (NullPointerException e) {
      check("task-reenter-null", true, "thrown");
    }
  }

  static void eligibilityRelease() {
    BoundTask t = attached();
    Thread carrier = t.boundCarrier();
    Thread helper = new Thread("w187-h");
    Fiber bound = t.boundFiber();
    bound.state = FiberState.READY;
    Fiber child = fiber(false, FiberState.READY);

    check("elig-helper3-helper-ok",
        BoundTaskEligibility.helperVerdict(child, t, helper)
            == BoundTaskEligibility.Verdict.ELIGIBLE,
        "helper refused");
    check("elig-helper3-carrier-refuses",
        BoundTaskEligibility.helperVerdict(child, t, carrier)
            == BoundTaskEligibility.Verdict.UNBOUND_FIBER_ON_BOUND_TASK,
        "unbound work released onto the bound carrier");
    check("elig-helper3-bound-precedence",
        BoundTaskEligibility.helperVerdict(bound, t, carrier)
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK,
        "precedence lost");
    check("elig-helper2-blind",
        BoundTaskEligibility.helperVerdict(child, t)
            == BoundTaskEligibility.Verdict.ELIGIBLE,
        "per-fiber rule moved");
    try {
      BoundTaskEligibility.helperVerdict(child, t, null);
      check("elig-helper3-null", false, "admitted");
    } catch (NullPointerException e) {
      check("elig-helper3-null", true, "thrown");
    }

    ArrayDeque<Fiber> runq = new ArrayDeque<>(List.of(bound, child));
    List<Fiber> before = new ArrayList<>(runq);
    BoundTaskEligibility.SearchResult fromCarrier =
        BoundTaskEligibility.search(
            runq, BoundTaskEligibility.Site.HELPER, t, carrier);
    check("elig-search-carrier-refuses",
        fromCarrier.outcome() == BoundTaskEligibility.Outcome.ALL_INELIGIBLE,
        String.valueOf(fromCarrier.outcome()));
    check("elig-search-carrier-nofound", fromCarrier.fiber() == null, "released");
    check("elig-search-no-drop", new ArrayList<>(runq).equals(before), "queue mutated");
    BoundTaskEligibility.SearchResult fromHelper =
        BoundTaskEligibility.search(
            runq, BoundTaskEligibility.Site.HELPER, t, helper);
    check("elig-search-helper-found",
        fromHelper.outcome() == BoundTaskEligibility.Outcome.FOUND
            && fromHelper.fiber() == child,
        String.valueOf(fromHelper.outcome()));
    BoundTaskEligibility.SearchResult boundSite =
        BoundTaskEligibility.search(
            runq, BoundTaskEligibility.Site.BOUND_TASK, t, carrier);
    check("elig-search-bound-found",
        boundSite.outcome() == BoundTaskEligibility.Outcome.FOUND
            && boundSite.fiber() == bound,
        String.valueOf(boundSite.outcome()));
    try {
      BoundTaskEligibility.search(runq, BoundTaskEligibility.Site.HELPER, t, null);
      check("elig-search-null", false, "admitted");
    } catch (NullPointerException e) {
      check("elig-search-null", true, "thrown");
    }
  }

  public static void main(String[] args) throws Exception {
    boundOwnership();
    taskAffinity();
    eligibilityRelease();
    System.out.println("w187-driver-cases " + checks);
  }
}
"""

# Exact single-span pre-fix syntheses; each replaces one frozen line with the
# real historical/broken shape. Kept literal so any reshaping of the fix
# loudly updates the synthesis instead of silently testing the wrong delta.
_S1_OWNERSHIP_SPAN = "    return entered && Thread.currentThread() == carrier.get();"
_S1_OWNERSHIP_BROKEN = "    return entered;"
_S2_SELFBIND_SPAN = """\
      if (helper == boundCarrier) {
        return false;
      }
"""
_S2_SELFBIND_BROKEN = ""
_S3_SEARCH_SPAN = (
    "site == Site.BOUND_TASK ? boundTaskVerdict(f, task, self) : helperVerdict(f, task, self);"
)
_S3_SEARCH_BROKEN = (
    "site == Site.BOUND_TASK ? boundTaskVerdict(f, task, self) : helperVerdict(f, task);"
)


def _s1_prefixed(source: str) -> str:
    if _S1_OWNERSHIP_SPAN not in source:
        raise AssertionError("S1 ownership span changed; update the synthesis")
    replay = source.replace(_S1_OWNERSHIP_SPAN, _S1_OWNERSHIP_BROKEN, 1)
    if _S1_OWNERSHIP_SPAN in replay:
        raise AssertionError("S1 synthesis failed to excise the span")
    return replay


def _s2_prefixed(source: str) -> str:
    if _S2_SELFBIND_SPAN not in source:
        raise AssertionError("S2 self-bind span changed; update the synthesis")
    replay = source.replace(_S2_SELFBIND_SPAN, _S2_SELFBIND_BROKEN, 1)
    if _S2_SELFBIND_SPAN in replay:
        raise AssertionError("S2 synthesis failed to excise the span")
    return replay


def _s3_prefixed(source: str) -> str:
    if _S3_SEARCH_SPAN not in source:
        raise AssertionError("S3 search span changed; update the synthesis")
    replay = source.replace(_S3_SEARCH_SPAN, _S3_SEARCH_BROKEN, 1)
    if _S3_SEARCH_SPAN in replay:
        raise AssertionError("S3 synthesis failed to excise the span")
    return replay


def _run_child(argv: list[str], timeout_s: int) -> tuple[int, str]:
    proc = subprocess.run(
        [str(a) for a in argv],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout_s,
        cwd=str(ROOT),
        stdin=subprocess.DEVNULL,
        text=True,
    )
    return proc.returncode, proc.stdout


def _code_text(path: Path) -> str:
    """Source minus comments: prose may cite the case, code must not."""
    import re

    text = path.read_text(encoding="utf-8")
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    return "\n".join(line.split("//", 1)[0] for line in text.splitlines())


class PixelW187BoundThreadTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.java_home = _java_home()
        missing = [p for p in (RTS, RTS_TEST) if not p.exists()]
        if cls.java_home is None or missing:
            raise unittest.SkipTest(
                "missing build inputs (run make rts-build-fast "
                "rts-test-build-fast): %s" % (missing or ["no working JDK"]))
        cls.java = str(cls.java_home / "bin" / "java")
        cls.javac = str(cls.java_home / "bin" / "javac")
        code, out = _run_child([cls.java, "-version"], 60)
        if code != 0:
            raise unittest.SkipTest("no working java: %s" % out)
        cls.workdir = Path(tempfile.mkdtemp(prefix="w187-driver-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.workdir), True)
        srcdir = cls.workdir / "src"
        srcdir.mkdir(parents=True, exist_ok=True)
        cls.driver_classes = cls.workdir / "classes"
        cls.driver_classes.mkdir(parents=True, exist_ok=True)
        driver_src = srcdir / "W187BoundThreadDriver.java"
        driver_src.write_text(DRIVER_SRC, encoding="utf-8")
        code, out = _run_child(
            [cls.javac, "-Xlint:all", "-Werror", "-d", str(cls.driver_classes),
             "-cp", str(RTS), str(driver_src)], CHECK_TIMEOUT_S)
        if code != 0:
            raise AssertionError("driver javac failed:\n" + out)
        cls.thread_src = BOUNDTHREAD.read_text(encoding="utf-8")
        cls.task_src = BOUNDTASK.read_text(encoding="utf-8")
        cls.elig_src = ELIGIBILITY.read_text(encoding="utf-8")
        cls._fixed_cache: dict[tuple[str, tuple[str, ...]], tuple[int, str]] = {}

    def _run_main(self, main: str, extra_cp: list[str] | None = None,
                  extra_flags: list[str] | None = None) -> tuple[int, str]:
        if extra_cp is None:
            key = (main, tuple(extra_flags or ()))
            if key not in self._fixed_cache:
                cp = os.pathsep.join([str(self.driver_classes), str(RTS_TEST), str(RTS)])
                self._fixed_cache[key] = _run_child(
                    [self.java, "-Xmx1g", "-Xverify:all",
                     "--enable-native-access=ALL-UNNAMED",
                     *(extra_flags or ()), "-cp", cp, main], CHECK_TIMEOUT_S)
            return self._fixed_cache[key]
        cp = os.pathsep.join(
            [str(p) for p in extra_cp]
            + [str(self.driver_classes), str(RTS_TEST), str(RTS)])
        return _run_child(
            [self.java, "-Xmx1g", "-Xverify:all", "--enable-native-access=ALL-UNNAMED",
             *(extra_flags or ()), "-cp", cp, main], CHECK_TIMEOUT_S)

    def _compile_overlay(self, filename: str, source_text: str, workdir: Path) -> Path:
        src = workdir / filename
        src.write_text(source_text, encoding="utf-8")
        outdir = workdir / "classes"
        outdir.mkdir(parents=True, exist_ok=True)
        code, out = _run_child(
            [self.javac, "-Xlint:all", "-Werror", "-d", str(outdir),
             "-cp", str(RTS), str(src)], CHECK_TIMEOUT_S)
        if code != 0:
            raise AssertionError("overlay javac failed:\n" + out)
        return outdir

    # ---- regression: predicates pin the frozen shapes ----

    def test_regression_ownership_spans_pinned(self) -> None:
        self.assertIn(
            "return entered && Thread.currentThread() == carrier.get();",
            self.thread_src,
            "regression: BoundThread lost the carrier-identity ownership proof")
        self.assertIn(
            "carrier.set(null);", self.thread_src,
            "regression: BoundThread lost the scope-exit ownership drop")
        self.assertNotIn(
            "t.setDaemon(true);", self.thread_src,
            "regression: BoundThread still detaches the live carrier (always throws)")
        self.assertIn(
            "if (helper == boundCarrier) {", self.task_src,
            "regression: BoundTask lost the self-bind affinity refusal")
        self.assertIn(
            "public boolean reenterOnBoundCarrier(Thread caller) {", self.task_src,
            "regression: BoundTask lost the owner-only reentry gate")
        self.assertIn(
            "public boolean isBoundCarrier(Thread thread) {", self.task_src,
            "regression: BoundTask lost the carrier affinity predicate")
        self.assertIn(
            "helperVerdict(Fiber f, BoundTask task, Thread self) {", self.elig_src,
            "regression: BoundTaskEligibility lost the carrier-aware helper verdict")
        self.assertIn(
            _S3_SEARCH_SPAN, self.elig_src,
            "regression: BoundTaskEligibility.search dropped the HELPER carrier")

    def test_regression_s1_carrier_blind_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w187-s1-") as tmp:
            overlay = self._compile_overlay(
                "BoundThread.java", _s1_prefixed(self.thread_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.W187BoundThreadDriver", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S1 overlay must fail:\n" + output)
        self.assertIn("FAIL bound-outside-false", output,
                      "S1 must report bound off the dead scope:\n" + output)

    def test_regression_s2_selfbind_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w187-s2-") as tmp:
            overlay = self._compile_overlay(
                "BoundTask.java", _s2_prefixed(self.task_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.W187BoundThreadDriver", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S2 overlay must fail:\n" + output)
        self.assertIn("FAIL task-selfbind-refused", output,
                      "S2 must let the carrier bind its own offer:\n" + output)

    def test_regression_s3_carrier_release_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w187-s3-") as tmp:
            overlay = self._compile_overlay(
                "BoundTaskEligibility.java", _s3_prefixed(self.elig_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.W187BoundThreadDriver", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S3 overlay must fail:\n" + output)
        self.assertIn("FAIL elig-search-carrier-refuses", output,
                      "S3 must release unbound work onto the bound carrier:\n" + output)

    def test_regression_fixed_tree_green(self) -> None:
        for main, needle in (
                ("ghcjvm.rts.W187BoundThreadDriver", "w187-driver-cases "),
                ("ghcjvm.rts.BoundTaskCheck", " failed=0"),
                ("ghcjvm.rts.ThreadLabelOpsCheck", "threadlabel-checks ")):
            with self.subTest(main=main):
                code, output = self._run_main(main)
                self.assertEqual(code, 0, "fixed tree must pass %s:\n%s" % (main, output))
                self.assertIn(needle, output,
                              "fixed tree %s missing summary:\n%s" % (main, output))

    # ---- positive (+) ----

    def _driver_output(self) -> str:
        code, output = self._run_main("ghcjvm.rts.W187BoundThreadDriver")
        self.assertEqual(code, 0, "positive: driver failed:\n" + output)
        return output

    def test_positive_bound_ownership(self) -> None:
        output = self._driver_output()
        for needle in ("ok bound-preentry-false",
                       "ok bound-preentry-carrier-false",
                       "ok bound-result",
                       "ok bound-inside-true",
                       "ok bound-inside-carrier",
                       "ok bound-inside-tid",
                       "ok bound-entered",
                       "ok bound-outside-false",
                       "ok bound-ownership-cleared",
                       "ok bound-tid-kept",
                       "ok bound-foreign-false",
                       "ok bound-foreign-joined",
                       "ok bound-rethrow",
                       "w187-driver-cases "):
            self.assertIn(needle, output,
                          "positive: ownership leg missing: %s\n%s" % (needle, output))

    def test_positive_task_affinity_reentry(self) -> None:
        output = self._driver_output()
        for needle in ("ok task-iscarrier-true",
                       "ok task-iscarrier-false",
                       "ok task-selfbind-refused",
                       "ok task-selfbind-phase",
                       "ok task-selfbind-nocarrier",
                       "ok task-selfbind-live",
                       "ok task-selfbind-then-bind",
                       "ok task-selfbind-then-ack",
                       "ok task-reenter-foreign",
                       "ok task-reenter-foreign-kept",
                       "ok task-reenter-absorb",
                       "ok task-reenter-idle",
                       "ok task-reenter-gen-dead",
                       "ok task-reenter-next",
                       "ok task-reenter-held-bind",
                       "ok task-reenter-held",
                       "ok task-reenter-held-pending",
                       "ok task-reenter-held-ack",
                       "ok task-reenter-held-released",
                       "ok task-reenter-idle-noop"):
            self.assertIn(needle, output,
                          "positive: affinity leg missing: %s\n%s" % (needle, output))

    def test_positive_eligibility_release_gate(self) -> None:
        output = self._driver_output()
        for needle in ("ok elig-helper3-helper-ok",
                       "ok elig-helper3-carrier-refuses",
                       "ok elig-helper3-bound-precedence",
                       "ok elig-helper2-blind",
                       "ok elig-search-carrier-refuses",
                       "ok elig-search-carrier-nofound",
                       "ok elig-search-no-drop",
                       "ok elig-search-helper-found",
                       "ok elig-search-bound-found"):
            self.assertIn(needle, output,
                          "positive: eligibility leg missing: %s\n%s" % (needle, output))

    def test_positive_existing_harnesses(self) -> None:
        code, output = self._run_main("ghcjvm.rts.BoundTaskCheck")
        self.assertEqual(code, 0, "positive: BoundTaskCheck failed:\n" + output)
        self.assertIn(" failed=0", output,
                      "positive: BoundTaskCheck reports failures:\n" + output)
        code, output = self._run_main("ghcjvm.rts.ThreadLabelOpsCheck")
        self.assertEqual(code, 0, "positive: ThreadLabelOpsCheck failed:\n" + output)
        self.assertIn("threadlabel-checks ", output,
                      "positive: ThreadLabelOpsCheck missing summary:\n" + output)

    def test_positive_green_under_fast_runtime(self) -> None:
        code, output = self._run_main(
            "ghcjvm.rts.W187BoundThreadDriver",
            extra_flags=["-Dghcjvm.rts.fastRuntime=true"])
        self.assertEqual(code, 0, "positive: fastRuntime driver failed:\n%s" % output)
        self.assertIn("w187-driver-cases ", output)

    # ---- negative (-) ----

    def test_negative_no_test_name_special_casing(self) -> None:
        for path in (BOUNDTHREAD, BOUNDTASK, ELIGIBILITY):
            text = _code_text(path)
            for needle in ("bound-outside-false", "task-selfbind-refused",
                           "elig-search-carrier-refuses", "w187-driver",
                           "W187BoundThreadDriver"):
                self.assertNotIn(
                    needle, text,
                    "negative: test-name special-casing in %s" % path.name)

    def test_negative_no_broken_shapes(self) -> None:
        body = self.thread_src.split(
            "public boolean isCurrentThreadBound() {", 1)[1].split("}", 1)[0]
        self.assertIn("carrier.get()", body,
                      "negative: BoundThread answers bound without carrier identity")
        self.assertNotIn("t.setDaemon(true);", self.thread_src,
                         "negative: BoundThread still calls setDaemon on the live carrier")
        self.assertNotIn(
            "helperVerdict(f, task);", self.elig_src,
            "negative: BoundTaskEligibility.search still drops the HELPER carrier")

    def test_negative_refusals_observed(self) -> None:
        output = self._driver_output()
        for needle in ("ok bound-null-refused",
                       "ok task-iscarrier-null",
                       "ok task-iscarrier-unattached",
                       "ok task-reenter-null",
                       "ok elig-helper3-null",
                       "ok elig-search-null"):
            self.assertIn(needle, output,
                          "negative: refusal leg missing: %s\n%s" % (needle, output))


if __name__ == "__main__":
    unittest.main()
