# SPDX-License-Identifier: Apache-2.0
"""Pixel W188 thread/label/census triad: myThreadId#, labelThread#, listThreads#.

Scope (owned only): ``jvm/rts/src/ghcjvm/rts/ThreadOps.java``,
``jvm/rts/src/ghcjvm/rts/ThreadLabelOps.java``,
``jvm/rts/src/ghcjvm/rts/ThreadCensus.java``, plus this module.

Finding: the three owned modules exposed the fork-family primop surface
without fail-closed edges. ``ThreadOps`` offered no ``myThreadId#`` entry at
all (callers had to reach past it into ``ThreadId.forFiber`` and inherited
that site's foreign-memo message instead of a ``ThreadOps``-scoped refusal),
and ``status`` dereferenced the holder fiber without a null-fiber guard.
``ThreadLabelOps.setLabel`` wrote into DONE fibers silently, mutating a
terminated TSO no observer can consume, and neither label entry guarded a
null fiber. ``ThreadCensus`` had no bounded snapshot for ``listThreads#``:
the only census readers served the whole eligible set, so one call's
allocation grew with history and a hostile limit could force it.

Fix (kept in the owned files): ``ThreadOps.myThreadId`` (null fails closed
with a ``ThreadOps``-scoped message, DONE-tolerant canonical holder) plus
``ThreadOps.isTerminated`` and a null-fiber guard in ``status``;
``ThreadLabelOps.setLabel`` refuses DONE fibers loudly while ``label`` stays
readable on DONE (retention); ``ThreadCensus.boundedThreadIds`` serves the
spawn-ordered eligible prefix truncated to ``min(limit,
MAX_CENSUS_SNAPSHOT)`` as a fresh canonical array.

INV-QUAL-007 triad mapping (all legs in this module):

* regression: the fixed sources pin the new guard spans while three
  single-span syntheses (dropped ``myThreadId`` null guard, dropped DONE
  refusal, dropped truncation) each fail the same driver legs at runtime
  and go red; the fixed tree runs every harness green.
* positive (+): valid, boundary, and state-machine inputs end to end:
  canonical/stable/DONE-tolerant ``myThreadId``, status DONE rows,
  label roundtrip/relabel/retention, prefix/full/huge-limit/fiber-entry
  bounded snapshots, DONE-included census, ``listThreads`` agreement, plus
  the committed ``ThreadOpsCheck``/``ThreadLabelOpsCheck``/
  ``ThreadObserveCheck`` harnesses.
* negative (-): out-of-contract shapes fail closed at runtime with arrays
  and census untouched: null holders/fibers/schedulers, dead-thread
  relabel, detached fibers, non-positive limits; the owned sources carry
  no test-name special-casing and none of the three broken shapes.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

THREADOPS = ROOT / "jvm/rts/src/ghcjvm/rts/ThreadOps.java"
THREADLABELOPS = ROOT / "jvm/rts/src/ghcjvm/rts/ThreadLabelOps.java"
THREADCENSUS = ROOT / "jvm/rts/src/ghcjvm/rts/ThreadCensus.java"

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

# Embedded runtime driver (package ghcjvm.rts): pins exactly the new guard
# edges no committed harness covers. Compiled to a temp dir against the
# built RTS; every leg prints "ok <name>" and any failure exits nonzero.
DRIVER_SRC = r"""// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.HashSet;
import java.util.Set;

public final class W188ThreadCensusDriver {
  private W188ThreadCensusDriver() {}

  static int checks;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name) + (ok ? "" : ": " + detail));
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
  }

  static void expectMsg(String name, Class<? extends Throwable> want, String part,
      Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t)
          && t.getMessage() != null && t.getMessage().contains(part),
          t + " msg=" + t.getMessage());
      return;
    }
    check(name, false, "admitted");
  }

  static void myThreadIdLegs() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    ThreadId h = ThreadId.forFiber(f);
    check("mytid-canonical", ThreadOps.myThreadId(f) == h, "not canonical");
    check("mytid-stable", ThreadOps.myThreadId(f) == ThreadOps.myThreadId(f), "unstable");
    expectMsg("mytid-null", NullPointerException.class, "ThreadOps.myThreadId",
        () -> ThreadOps.myThreadId(null));
    Fiber d = s.newFiber(0);
    ThreadId dh = ThreadId.forFiber(d);
    d.state = FiberState.DONE;
    check("mytid-done", ThreadOps.myThreadId(d) == dh, "dead fiber refused");
    check("isterm-live-false", !ThreadOps.isTerminated(h), "live reads terminated");
    check("isterm-done-true", ThreadOps.isTerminated(dh), "DONE reads live");
    expectMsg("isterm-null", NullPointerException.class, "ThreadOps.status",
        () -> ThreadOps.isTerminated(null));
    expectMsg("status-null", NullPointerException.class, "ThreadOps.status",
        () -> ThreadOps.status(null));
    check("status-done-clean", ThreadOps.status(dh)[0] == 16, "want 16");
    Fiber faulted = s.newFiber(0);
    faulted.fault("w188-boom");
    faulted.state = FiberState.DONE;
    check("status-done-fault",
        ThreadOps.status(ThreadId.forFiber(faulted))[0] == 17, "want 17");
  }

  static void labelLegs() {
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    ThreadId h = ThreadId.forFiber(f);
    check("label-unset-null", ThreadLabelOps.label(h) == null, "preset label");
    ByteArray b = new ByteArray(4);
    ThreadLabelOps.setLabel(h, b);
    check("label-roundtrip", ThreadLabelOps.label(h) == b, "not aliased");
    ByteArray c = new ByteArray(8);
    ThreadLabelOps.setLabel(h, c);
    check("label-relabel", ThreadLabelOps.label(h) == c, "not replaced");
    expectMsg("label-set-null-holder", NullPointerException.class,
        "ThreadLabelOps.setLabel", () -> ThreadLabelOps.setLabel(null, b));
    expectMsg("label-set-null-label", NullPointerException.class,
        "ThreadLabelOps.setLabel", () -> ThreadLabelOps.setLabel(h, null));
    expectMsg("label-get-null", NullPointerException.class,
        "ThreadLabelOps.label", () -> ThreadLabelOps.label(null));
    expectMsg("label-bound-null", NullPointerException.class,
        "ThreadLabelOps.isCurrentThreadBound",
        () -> ThreadLabelOps.isCurrentThreadBound(null));
    Fiber g = s.newFiber(0);
    ThreadId gh = ThreadId.forFiber(g);
    ByteArray keep = new ByteArray(2);
    ThreadLabelOps.setLabel(gh, keep);
    g.state = FiberState.DONE;
    check("label-done-retained", ThreadLabelOps.label(gh) == keep, "lost on DONE");
    try {
      ThreadLabelOps.setLabel(gh, new ByteArray(2));
      check("label-dead-set-refused", false, "wrote into a DONE fiber");
    } catch (IllegalStateException e) {
      check("label-dead-set-refused",
          e.getMessage() != null && e.getMessage().contains("dead thread"),
          String.valueOf(e));
    }
    check("label-dead-untouched", ThreadLabelOps.label(gh) == keep, "dead write landed");
  }

  static void censusLegs() {
    check("census-max-pinned", ThreadCensus.MAX_CENSUS_SNAPSHOT == 4096, "cap moved");
    Scheduler s = new Scheduler(1);
    check("census-empty", ThreadCensus.boundedThreadIds(s, 10).length == 0, "nonempty");
    Fiber[] fs = new Fiber[5];
    ThreadId[] hs = new ThreadId[5];
    for (int i = 0; i < 5; i++) {
      fs[i] = s.newFiber(0);
      hs[i] = ThreadId.forFiber(fs[i]);
    }
    ThreadId[] full = ThreadCensus.boundedThreadIds(s, 10);
    check("census-full-5", full.length == 5, "len=" + full.length);
    boolean canonical = true;
    Set<Long> ids = new HashSet<>();
    for (int i = 0; i < 5; i++) {
      canonical &= full[i] == hs[i];
      ids.add(full[i].id);
    }
    check("census-full-canonical", canonical, "not canonical/prefix");
    check("census-full-unique", ids.size() == 5, "dup ids");
    check("census-ascending",
        hs[0].id < hs[1].id && hs[1].id < hs[2].id
            && hs[2].id < hs[3].id && hs[3].id < hs[4].id,
        "ids not ordered");
    ThreadId[] three = ThreadCensus.boundedThreadIds(s, 3);
    check("census-limit-3", three.length == 3
        && three[0] == hs[0] && three[1] == hs[1] && three[2] == hs[2],
        "len=" + three.length);
    ThreadId[] huge = ThreadCensus.boundedThreadIds(s, Integer.MAX_VALUE);
    check("census-huge", huge.length == 5, "len=" + huge.length);
    ThreadId[] viaFiber = ThreadCensus.boundedThreadIds(fs[0], 2);
    check("census-fiber-entry", viaFiber.length == 2
        && viaFiber[0] == hs[0] && viaFiber[1] == hs[1], "fiber entry diverged");
    expectMsg("census-limit-zero", IllegalArgumentException.class, "must be positive",
        () -> ThreadCensus.boundedThreadIds(s, 0));
    expectMsg("census-limit-negative", IllegalArgumentException.class, "must be positive",
        () -> ThreadCensus.boundedThreadIds(s, -7));
    expectMsg("census-null-sched", NullPointerException.class,
        "ThreadCensus.boundedThreadIds",
        () -> ThreadCensus.boundedThreadIds((Scheduler) null, 4));
    expectMsg("census-null-fiber", NullPointerException.class,
        "ThreadCensus.boundedThreadIds",
        () -> ThreadCensus.boundedThreadIds((Fiber) null, 4));
    Fiber detached = new Fiber(1000L, 64, false);
    expectMsg("census-detached", IllegalStateException.class, "no scheduler",
        () -> ThreadCensus.boundedThreadIds(detached, 4));
    ThreadId[] a = ThreadCensus.boundedThreadIds(s, 5);
    ThreadId[] b2 = ThreadCensus.boundedThreadIds(s, 5);
    check("census-fresh", a != b2, "aliased array");
    a[0] = null;
    ThreadId[] again = ThreadCensus.boundedThreadIds(s, 5);
    check("census-fresh-intact", again[0] == hs[0], "mutation leaked");
    fs[4].state = FiberState.DONE;
    ThreadId[] withDone = ThreadCensus.boundedThreadIds(s, 10);
    check("census-done-included",
        withDone.length == 5 && withDone[4] == hs[4], "len=" + withDone.length);
    boolean nonNull = true;
    for (ThreadId t : withDone) {
      nonNull &= t != null;
    }
    check("census-no-nulls", nonNull, "null element");
    HsArray listed = ThreadObserveOps.listThreads(s);
    check("census-agrees-listthreads",
        listed.length() == withDone.length && listed.read(4) == hs[4], "diverged");
  }

  public static void main(String[] args) {
    myThreadIdLegs();
    labelLegs();
    censusLegs();
    System.out.println("w188-driver-cases " + checks);
  }
}
"""

# Exact single-span pre-fix syntheses; each replaces one frozen line with the
# real historical/broken shape. Kept literal so any reshaping of the fix
# loudly updates the synthesis instead of silently testing the wrong delta.
_S1_MYTHREADID_SPAN = """\
    if (current == null) {
      throw refuseNullCurrent();
    }
"""
_S1_MYTHREADID_BROKEN = ""

_S2_DEADSET_SPAN = """\
    if (f.state == FiberState.DONE) {
      throw refuseDeadThread();
    }
"""
_S2_DEADSET_BROKEN = ""

_S3_TRUNCATE_SPAN = "    int n = full.length > capped ? capped : full.length;"
_S3_TRUNCATE_BROKEN = "    int n = full.length;"


def _s1_prefixed(source: str) -> str:
    if _S1_MYTHREADID_SPAN not in source:
        raise AssertionError("S1 myThreadId span changed; update the synthesis")
    replay = source.replace(_S1_MYTHREADID_SPAN, _S1_MYTHREADID_BROKEN, 1)
    if _S1_MYTHREADID_SPAN in replay:
        raise AssertionError("S1 synthesis failed to excise the span")
    return replay


def _s2_prefixed(source: str) -> str:
    if _S2_DEADSET_SPAN not in source:
        raise AssertionError("S2 dead-set span changed; update the synthesis")
    replay = source.replace(_S2_DEADSET_SPAN, _S2_DEADSET_BROKEN, 1)
    if _S2_DEADSET_SPAN in replay:
        raise AssertionError("S2 synthesis failed to excise the span")
    return replay


def _s3_prefixed(source: str) -> str:
    if _S3_TRUNCATE_SPAN not in source:
        raise AssertionError("S3 truncate span changed; update the synthesis")
    replay = source.replace(_S3_TRUNCATE_SPAN, _S3_TRUNCATE_BROKEN, 1)
    if _S3_TRUNCATE_SPAN in replay:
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


class PixelW188ThreadCensusTriad(unittest.TestCase):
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
        cls.workdir = Path(tempfile.mkdtemp(prefix="w188-driver-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.workdir), True)
        srcdir = cls.workdir / "src"
        srcdir.mkdir(parents=True, exist_ok=True)
        cls.driver_classes = cls.workdir / "classes"
        cls.driver_classes.mkdir(parents=True, exist_ok=True)
        driver_src = srcdir / "W188ThreadCensusDriver.java"
        driver_src.write_text(DRIVER_SRC, encoding="utf-8")
        code, out = _run_child(
            [cls.javac, "-Xlint:all", "-Werror", "-d", str(cls.driver_classes),
             "-cp", str(RTS), str(driver_src)], CHECK_TIMEOUT_S)
        if code != 0:
            raise AssertionError("driver javac failed:\n" + out)
        cls.ops_src = THREADOPS.read_text(encoding="utf-8")
        cls.label_src = THREADLABELOPS.read_text(encoding="utf-8")
        cls.census_src = THREADCENSUS.read_text(encoding="utf-8")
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

    def test_regression_guard_spans_pinned(self) -> None:
        self.assertIn(
            "public static ThreadId myThreadId(Fiber current) {",
            self.ops_src,
            "regression: ThreadOps lost the myThreadId# entry")
        self.assertIn(
            "throw refuseNullCurrent();", self.ops_src,
            "regression: ThreadOps.myThreadId lost the null-fiber guard")
        self.assertIn(
            "ThreadOps.myThreadId fiber", self.ops_src,
            "regression: ThreadOps.myThreadId lost its scoped refusal message")
        self.assertIn(
            "public static boolean isTerminated(ThreadId holder) {",
            self.ops_src,
            "regression: ThreadOps lost the dead-TSO predicate")
        self.assertIn(
            "throw refuseDeadThread();", self.label_src,
            "regression: ThreadLabelOps.setLabel lost the DONE refusal")
        self.assertIn(
            "ThreadLabelOps.setLabel: dead thread", self.label_src,
            "regression: dead-thread refusal message moved")
        self.assertIn(
            "public static final int MAX_CENSUS_SNAPSHOT = 4096;",
            self.census_src,
            "regression: ThreadCensus lost the snapshot bound")
        self.assertIn(
            "public static ThreadId[] boundedThreadIds(Scheduler sched, int limit) {",
            self.census_src,
            "regression: ThreadCensus lost the bounded scheduler snapshot")
        self.assertIn(
            "public static ThreadId[] boundedThreadIds(Fiber current, int limit) {",
            self.census_src,
            "regression: ThreadCensus lost the bounded codegen entry")
        self.assertIn(
            _S3_TRUNCATE_SPAN, self.census_src,
            "regression: ThreadCensus lost the prefix truncation")

    def test_regression_s1_mythreadid_guard_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w188-s1-") as tmp:
            overlay = self._compile_overlay(
                "ThreadOps.java", _s1_prefixed(self.ops_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.W188ThreadCensusDriver", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S1 overlay must fail:\n" + output)
        self.assertIn("FAIL mytid-null", output,
                      "S1 must lose the scoped null refusal:\n" + output)

    def test_regression_s2_deadset_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w188-s2-") as tmp:
            overlay = self._compile_overlay(
                "ThreadLabelOps.java", _s2_prefixed(self.label_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.W188ThreadCensusDriver", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S2 overlay must fail:\n" + output)
        self.assertIn("FAIL label-dead-set-refused", output,
                      "S2 must write into the DONE fiber:\n" + output)

    def test_regression_s3_unbounded_goes_red(self) -> None:
        with tempfile.TemporaryDirectory(prefix="w188-s3-") as tmp:
            overlay = self._compile_overlay(
                "ThreadCensus.java", _s3_prefixed(self.census_src), Path(tmp))
            code, output = self._run_main(
                "ghcjvm.rts.W188ThreadCensusDriver", extra_cp=[overlay])
        self.assertNotEqual(code, 0, "S3 overlay must fail:\n" + output)
        self.assertIn("FAIL census-limit-3", output,
                      "S3 must serve the untruncated census:\n" + output)

    def test_regression_fixed_tree_green(self) -> None:
        for main, needle in (
                ("ghcjvm.rts.W188ThreadCensusDriver", "w188-driver-cases "),
                ("ghcjvm.rts.ThreadOpsCheck", "threadops-checks "),
                ("ghcjvm.rts.ThreadLabelOpsCheck", "threadlabel-checks "),
                ("ghcjvm.rts.ThreadObserveCheck", "threadobserve-checks ")):
            with self.subTest(main=main):
                code, output = self._run_main(main)
                self.assertEqual(code, 0, "fixed tree must pass %s:\n%s" % (main, output))
                self.assertIn(needle, output,
                              "fixed tree %s missing summary:\n%s" % (main, output))

    # ---- positive (+) ----

    def _driver_output(self) -> str:
        code, output = self._run_main("ghcjvm.rts.W188ThreadCensusDriver")
        self.assertEqual(code, 0, "positive: driver failed:\n" + output)
        return output

    def test_positive_mythreadid(self) -> None:
        output = self._driver_output()
        for needle in ("ok mytid-canonical",
                       "ok mytid-stable",
                       "ok mytid-null",
                       "ok mytid-done",
                       "ok isterm-live-false",
                       "ok isterm-done-true",
                       "ok isterm-null",
                       "ok status-null",
                       "ok status-done-clean",
                       "ok status-done-fault",
                       "w188-driver-cases "):
            self.assertIn(needle, output,
                          "positive: myThreadId leg missing: %s\n%s" % (needle, output))

    def test_positive_labels(self) -> None:
        output = self._driver_output()
        for needle in ("ok label-unset-null",
                       "ok label-roundtrip",
                       "ok label-relabel",
                       "ok label-set-null-holder",
                       "ok label-set-null-label",
                       "ok label-get-null",
                       "ok label-bound-null",
                       "ok label-done-retained",
                       "ok label-dead-set-refused",
                       "ok label-dead-untouched"):
            self.assertIn(needle, output,
                          "positive: label leg missing: %s\n%s" % (needle, output))

    def test_positive_bounded_census(self) -> None:
        output = self._driver_output()
        for needle in ("ok census-max-pinned",
                       "ok census-empty",
                       "ok census-full-5",
                       "ok census-full-canonical",
                       "ok census-full-unique",
                       "ok census-ascending",
                       "ok census-limit-3",
                       "ok census-huge",
                       "ok census-fiber-entry",
                       "ok census-limit-zero",
                       "ok census-limit-negative",
                       "ok census-null-sched",
                       "ok census-null-fiber",
                       "ok census-detached",
                       "ok census-fresh",
                       "ok census-fresh-intact",
                       "ok census-done-included",
                       "ok census-no-nulls",
                       "ok census-agrees-listthreads"):
            self.assertIn(needle, output,
                          "positive: census leg missing: %s\n%s" % (needle, output))

    def test_positive_existing_harnesses(self) -> None:
        for main, needle in (
                ("ghcjvm.rts.ThreadOpsCheck", "threadops-checks "),
                ("ghcjvm.rts.ThreadLabelOpsCheck", "threadlabel-checks "),
                ("ghcjvm.rts.ThreadObserveCheck", "threadobserve-checks ")):
            with self.subTest(main=main):
                code, output = self._run_main(main)
                self.assertEqual(code, 0, "positive: %s failed:\n%s" % (main, output))
                self.assertIn(needle, output,
                              "positive: %s missing summary:\n%s" % (main, output))

    def test_positive_green_under_fast_runtime(self) -> None:
        code, output = self._run_main(
            "ghcjvm.rts.W188ThreadCensusDriver",
            extra_flags=["-Dghcjvm.fastRuntime=true"])
        self.assertEqual(code, 0, "positive: fastRuntime driver failed:\n%s" % output)
        self.assertIn("w188-driver-cases ", output)

    # ---- negative (-) ----

    def test_negative_no_test_name_special_casing(self) -> None:
        for path in (THREADOPS, THREADLABELOPS, THREADCENSUS):
            text = _code_text(path)
            for needle in ("w188", "W188ThreadCensusDriver",
                           "mytid-null", "label-dead-set-refused", "census-limit-3"):
                self.assertNotIn(
                    needle, text,
                    "negative: test-name special-casing in %s" % path.name)

    def test_negative_no_broken_shapes(self) -> None:
        guard = self.ops_src.index(_S1_MYTHREADID_SPAN)
        delegate = self.ops_src.index("return ThreadId.forFiber(current);", guard)
        self.assertLess(
            guard, delegate,
            "negative: ThreadOps.myThreadId delegates without its guard")
        self.assertIn(
            _S2_DEADSET_SPAN, self.label_src,
            "negative: ThreadLabelOps.setLabel still writes into DONE fibers")
        self.assertNotIn(
            _S3_TRUNCATE_BROKEN, self.census_src,
            "negative: ThreadCensus still serves the untruncated census")

    def test_negative_refusals_observed(self) -> None:
        output = self._driver_output()
        for needle in ("ok mytid-null",
                       "ok isterm-null",
                       "ok status-null",
                       "ok label-set-null-holder",
                       "ok label-set-null-label",
                       "ok label-get-null",
                       "ok label-bound-null",
                       "ok label-dead-set-refused",
                       "ok census-limit-zero",
                       "ok census-limit-negative",
                       "ok census-null-sched",
                       "ok census-null-fiber",
                       "ok census-detached"):
            self.assertIn(needle, output,
                          "negative: refusal leg missing: %s\n%s" % (needle, output))


if __name__ == "__main__":
    unittest.main()

