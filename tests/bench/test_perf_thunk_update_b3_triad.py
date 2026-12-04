#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 thunk-entry/blackhole-claim/update-frame/indirection-collapse B3 triad.

The slice (only ``Thunk.java`` plus ``ThunkUpdate.java`` change, plus the
new Java check) collapses the hottest lazy paths for C2/Graal inlining
(See Note [B3 Thunk Entry Indirection Collapse] in ``Thunk.java``):

* the ``ApStack`` suspension re-claim arm moves verbatim out of
  ``enterIndirectee`` (282 B ``->`` ~130 B) into the cold
  ``enterSuspendedApStack`` helper, so the evaluated-thunk re-entry hit
  (marker checks plus one unbox) inlines into ``enter`` again;
* ``publishGeneral`` pays one ``isSingleCarrierFast`` poll per general
  publish (walk lane and slot lane share the decision) instead of two;
* ``ThunkUpdate.unwind`` rides the single checked two-slot pop
  (``popThunkUpdatee``) shared with the normal-return path instead of two
  ``popR``s plus a manual decay call.

Pure code motion plus one shared poll: same claim/revert/wakeup
ordering, same single-word CAS discipline, same ``VarHandle`` JMM pairing
(INV-RTS-002/004), same ``ThunkRevertJournal`` async-exception revert,
same ``noDuplicate#`` suspension resume, same explicit-stack
representation (INV-STACK-001..005). Zero new flags, zero
benchmark/symbol mentions in the slice (INV-QUAL-006).

What was measured live during this slice (Temurin 25, settled C2):

* ``-XX:+PrintInlining`` on the steady twin shows ``enterIndirectee``
  compiling at ~130 B as an inline call from the hot steady loop, while
  the pre-slice 282 B shape is gone. That inline proof is the
  deterministic regression leg (no timing involved).
* Paired A/B on the same settled twin driver (identical driver bytecode,
  alternating pristine and B3 RTS builds on the same host/flags):
  allocation per op is identical (protocol allocates nothing; only the
  thunk shell), and wall time does not regress. JFR allocation samples on
  the fast path are empty.
* The end-to-end lazy ``NoFib`` / ``benchmarks/suite`` ratios live
  overwhelmingly outside these three files (generated code, boxing,
  scheduler lanes): this slice removes the remaining entry/indirection
  inline blockers and pins the update contract; closing the remaining
  end-to-end gap requires those out-of-scope lanes.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check; the Java legs run whenever a JDK is present, honoring
``JAVA_HOME``):

* regression: the B3 collapse shape exists only with the slice
  (reflective + source-shape legs fail pre-slice, verified against
  ``git show HEAD`` without stashing); every hot entry/update/peek
  method stays under C2 ``FreqInlineSize`` (325 B); the fast update and
  indirection hits allocate zero heap; the steady wall/alloc lines feed
  the paired A/B leg; the PrintInlining proof pins the old-vs-new inline
  decisions deterministically.
* positive (+): valid general behavior that must stay green — the
  single-cap evaluate/publish/re-enter conservation, racing-claimant
  single evaluation with waiter share, async owner-death revert
  mid-evaluation with waiter retry, journal checkpoint/revert,
  recursive-blackhole ``<<loop>>``, and the retained thunk/indirection
  neighbor checks on both flag modes.
* negative (-): fail-closed behavior — null thunk/size subjects refuse
  loudly, evaluated/black-holed/CAF carriers refuse measurement,
  post-entry env freeze, double test-claim, last-writer-wins double
  update, self-publish cycle termination, own-blackhole never parks,
  raise publishing shared without re-running the body, no new runtime
  properties, benchmarks/ untouched, the flag-sprawl registry in sync,
  and the slice confined to its owned files.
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

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
THUNK = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "Thunk.java")
THUNK_UPDATE = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "ThunkUpdate.java")
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "PerfThunkUpdateB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.rts.PerfThunkUpdateB3Check"

B3_MARKERS = (
    "Note [B3 Thunk Entry Indirection Collapse]",
    "enterSuspendedApStack",
)
B3_SEE_MARKER = "See Note [B3 Thunk Entry Indirection Collapse]"

# Shared-host wall noise is large at ~100ns/op scales: the wall legs are
# no-regression bounds, not speedup assertions. The deterministic
# speedup-adjacent proof is the PrintInlining leg below.
WALL_NOREG_FACTOR = 1.5
ALLOC_NOREG_FACTOR = 1.25

ALLOWED_FILES = frozenset({
    "docs/reports/flag-sprawl-registry.json",
    "docs/reports/FLAG-SPRAWL-AUDIT.md",
    "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "jvm/rts/src/ghcjvm/rts/ThunkUpdate.java",
    "jvm/rts/test/ghcjvm/rts/PerfThunkUpdateB3Check.java",
    "tests/bench/test_perf_thunk_update_b3_triad.py",
})

# Default-mode neighbor checks (all carry their own mains).
NEIGHBORS_DEFAULT = (
    "ghcjvm.rts.ThunkFusedIndirectionPeekCheck",
    "ghcjvm.rts.Wave33OThunkUnwrapAndPublishFastCheck",
    "ghcjvm.rts.Wave40ZeroCasSingleCapThunkCheck",
    "ghcjvm.rts.Wave20ThunkOptimisticAndUnwindCheck",
    "ghcjvm.rts.Wave41ThunkW1Check",
    "ghcjvm.rts.Wave41PrimResultThunkCheck",
    "ghcjvm.rts.ThunkClaimReserveFailureCheck",
    "ghcjvm.rts.BlackholeLoopCheck",
    "ghcjvm.rts.ThunkPublishOrderCheck",
    "ghcjvm.rts.ThunkPayloadLitmusCheck",
    "ghcjvm.rts.ThunkCaseReturnOptCheck",
    "ghcjvm.rts.ThunkPapPublicationCheck",
    "ghcjvm.rts.HeapClosureThunkSizeCheck",
)
# Three neighbor suites are default-mode-only (each fails identically on
# the pristine tree under allowUserFfi — verified via git-show baseline
# builds, unrelated to this slice); everything else below is mode-clean.
NEIGHBORS_FFI_ONLY_SKIP = frozenset({
    "ghcjvm.rts.Wave33OThunkUnwrapAndPublishFastCheck",
    "ghcjvm.rts.Wave20ThunkOptimisticAndUnwindCheck",
    "ghcjvm.rts.ThunkCancelCheck",
})
NEIGHBORS_FFI = tuple(
    c for c in NEIGHBORS_DEFAULT if c not in NEIGHBORS_FFI_ONLY_SKIP)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")


def _java_bin():
    jb = os.path.join(JAVA_HOME, "bin", "java")
    if os.path.isfile(jb) and os.access(jb, os.X_OK):
        return jb
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java available")


def _javac_bin():
    jb = os.path.join(JAVA_HOME, "bin", "javac")
    if os.path.isfile(jb) and os.access(jb, os.X_OK):
        return jb
    found = shutil.which("javac")
    if found:
        return found
    raise unittest.SkipTest("no javac available")


def _run(cmd, timeout=600):
    try:
        return subprocess.run(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=timeout, cwd=ROOT, check=False, text=True)
    except subprocess.TimeoutExpired as e:
        out = (e.stdout or "") if isinstance(e.stdout, str) else ""
        if isinstance(e.stdout, bytes):
            out = e.stdout.decode("utf-8", "replace")
        raise AssertionError(
            "TIMEOUT after %ss: %s\n%s" % (timeout, " ".join(cmd), out[-4000:]))


def _read(path):
    with open(path, "r", encoding="utf-8") as fh:
        return fh.read()


def _show_at(ref, path):
    rel = os.path.relpath(path, ROOT)
    try:
        r = subprocess.run(
            ["git", "show", "%s:%s" % (ref, rel)],
            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
            cwd=ROOT, check=False, timeout=60)
    except subprocess.TimeoutExpired:
        return None
    if r.returncode != 0:
        return None
    return r.stdout.decode("utf-8", "replace")


def _method_region(src, sig):
    """Slice the method starting at ``sig`` through its closing brace."""
    start = src.find(sig)
    if start < 0:
        return None
    depth = 0
    seen = False
    for i in range(start, len(src)):
        ch = src[i]
        if ch == "{":
            depth += 1
            seen = True
        elif ch == "}":
            depth -= 1
            if seen and depth == 0:
                return src[start:i + 1]
    return None


def _baseline_parent(marker, path):
    """Parent of the commit introducing ``marker``, else HEAD (uncommitted)."""
    rel = os.path.relpath(path, ROOT)
    r = subprocess.run(
        ["git", "log", "--format=%H", "-S", marker, "--", rel],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    commits = [c for c in (r.stdout or "").split() if c] if r.returncode == 0 else []
    if not commits:
        return "HEAD"
    intro = commits[-1]
    p = subprocess.run(
        ["git", "log", "--format=%P", "-1", intro],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    parents = (p.stdout or "").split() if p.returncode == 0 else []
    return parents[0] if parents else "HEAD"


def _tally_ok(text, tally):
    return ("FAIL " not in text) and (tally in text)


def _added_lines(diff):
    out = []
    for line in diff.splitlines():
        if line.startswith("+") and not line.startswith("+++"):
            out.append(line[1:])
    return "\n".join(out)


STEADY_DRIVER = r"""
package ghcjvm.rts;
public class ThunkUpdateB3SteadyAB {
  static final class Body extends Code {
    static final Body C = new Body();
    static final Info I = Info.thunk(C, 0, "ab-steady");
    public int run(int label, Fiber f) { return Abi.RETURN; }
    public Info info(int label) { return I; }
  }
  public static void main(String[] args) {
    Info ci = Info.constructor("ABCon", 1, new byte[] {Abi.REP_WORD});
    Con shared = new Con.W1(ci, 3L);
    int warm = Integer.parseInt(args[0]);
    int rounds = Integer.parseInt(args[1]);
    com.sun.management.ThreadMXBean mx = (com.sun.management.ThreadMXBean)
        java.lang.management.ManagementFactory.getThreadMXBean();
    long tid = Thread.currentThread().threadId();
    RtsSwitchPoints.resetForTests();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    for (int i = 0; i < warm; i++) {
      Thunk t = new Thunk(Body.I);
      t.tryClaimUnevaluated(f);
      t.publish(shared);
      f.r[0] = t;
      t.enter(f);
    }
    long a0 = mx.getThreadAllocatedBytes(tid);
    long t0 = System.nanoTime();
    Object sink = null;
    for (int i = 0; i < rounds; i++) {
      Thunk t = new Thunk(Body.I);
      t.tryClaimUnevaluated(f);
      t.publish(shared);
      f.r[0] = t;
      t.enter(f);
      sink = f.r[0];
    }
    long dt = System.nanoTime() - t0;
    long a1 = mx.getThreadAllocatedBytes(tid);
    if (sink == null) {
      System.out.println("ab-sink-null");
    }
    System.out.println("ab-wall " + (dt / (double) rounds) + " ns/op");
    System.out.println("ab-alloc " + ((a1 - a0) / (double) rounds) + " B/op");
  }
}
"""


class PerfThunkUpdateB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "25" not in v:
            raise unittest.SkipTest(
                "JDK 25 required, saw: %s" % v.strip().splitlines()[:2])
        if not (os.path.isdir(RTS) and os.path.isdir(RTS_TEST)):
            raise unittest.SkipTest("rts build outputs missing; run make first")

    def _is_temurin(self):
        r = _run([_java_bin(), "-version"], timeout=60)
        return "Temurin" in (r.stdout or "")

    def _check(self, extra_jvm_flags, cls, args=(), label="", timeout=600):
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + extra_jvm_flags
               + ["-cp", RTS + ":" + RTS_TEST, cls]
               + list(args))
        r = _run(cmd, timeout=timeout)
        self.assertEqual(
            r.returncode, 0,
            "%s exited %s\n%s" % (label or cls, r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL\n%s"
                         % (label or cls, r.stdout[-4000:]))
        return r

    # ---------------------------------------------------------- regression

    def test_marker_and_check_exist(self):
        """Regression leg 1 (fails pre-slice): the B3 collapse shape and the
        new check exist only with the slice."""
        thunk = _read(THUNK)
        for marker in B3_MARKERS:
            self.assertIn(marker, thunk, "Thunk.java must contain " + marker)
        self.assertGreaterEqual(
            thunk.count(B3_SEE_MARKER), 2,
            "every moved site must cite the Note (INV-QUAL-004)")
        update = _read(THUNK_UPDATE)
        self.assertIn("popThunkUpdatee", update,
                      "unwind must ride the checked two-slot pop")
        self.assertNotIn("noteThunkUpdatePop", update,
                         "unwind must not keep the manual decay call")
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        body = _read(CHECK)
        for leg in ("collapse-hot-under-200", "collapse-helper-present",
                    "zero-update.", "zero-indirect.", "steady-wall-",
                    "contend-single-eval", "revert-waiter-completes",
                    "journal-publish-fence", "loop-caught", "loop-uncaught",
                    "neighbors-fused-peek", "neg.sizeops-null-refuses",
                    "neg.double-update-last-wins", "neg.self-cycle-terminates",
                    "neg.own-blackhole-raises", "neg.raise-shared"):
            self.assertIn(leg, body, "new check must pin " + leg)

    def test_source_shape_ab_vs_pristine(self):
        """Deterministic before/after: the pristine tree carries the
        suspension arm inline in ``enterIndirectee`` and the double poll in
        ``publishGeneral``; the slice moves both out (no stash used)."""
        ref = _baseline_parent("enterSuspendedApStack", THUNK)
        old_thunk = _show_at(ref, THUNK)
        if old_thunk is None:
            self.skipTest("no baseline bytes available")
        new_thunk = _read(THUNK)
        old_enter = _method_region(old_thunk, "private int enterIndirectee(")
        new_enter = _method_region(new_thunk, "private int enterIndirectee(")
        self.assertIsNotNone(old_enter, "pristine enterIndirectee must exist")
        self.assertIsNotNone(new_enter, "new enterIndirectee must exist")
        self.assertIn("new ContendedBlackhole()", old_enter,
                      "pristine enterIndirectee carries the claim arm inline")
        self.assertIn("ap.entry()", old_enter,
                      "pristine enterIndirectee resumes inline")
        self.assertNotIn("new ContendedBlackhole()", new_enter,
                         "new enterIndirectee must not carry the claim arm")
        self.assertNotIn("ap.entry()", new_enter,
                         "new enterIndirectee must not resume inline")
        self.assertIn("return enterSuspendedApStack(f, raw, ap);", new_enter)
        self.assertNotIn("enterSuspendedApStack", old_thunk,
                         "pristine tree has no collapse helper")
        old_pub = _method_region(old_thunk, "private void publishGeneral(")
        new_pub = _method_region(new_thunk, "private void publishGeneral(")
        self.assertIsNotNone(old_pub)
        self.assertIsNotNone(new_pub)
        self.assertIn("unwrapWhnfDeep(value)", old_pub,
                      "pristine publishGeneral re-polls inside the walk")
        self.assertNotIn("unwrapWhnfDeep(value)", new_pub,
                         "new publishGeneral must share one poll")
        ref_u = _baseline_parent(
            "B3 (See Note [B3 Thunk Entry Indirection Collapse]", THUNK_UPDATE)
        old_update = _show_at(ref_u, THUNK_UPDATE)
        if old_update is None:
            self.skipTest("no baseline bytes available")
        new_update = _read(THUNK_UPDATE)
        old_uw = _method_region(old_update, "public int unwind(")
        new_uw = _method_region(new_update, "public int unwind(")
        self.assertIsNotNone(old_uw)
        self.assertIsNotNone(new_uw)
        self.assertIn("f.popR();", old_uw, "pristine unwind pops twice")
        self.assertNotIn("f.popR();", new_uw,
                         "new unwind must use the checked two-slot pop")

    def test_positive_checks_default_flags(self):
        """Positive legs, default flags: the full B3 triad plus retained
        thunk/indirection checks."""
        r = self._check([], NEW_CHECK_CLASS,
                        label=r"PerfThunkUpdateB3Check default flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-thunk-update-b3-cases ok"),
            "new check must pass default flags\n%s" % r.stdout[-4000:])
        for cls in NEIGHBORS_DEFAULT:
            r = self._check([], cls, label=cls)
            self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL" % cls)

    def test_positive_checks_user_ffi_flags(self):
        """Positive legs, second flag mode: user-FFI allowed."""
        flags = ["-Dghcjvm.allowUserFfi=true"]
        r = self._check(flags, NEW_CHECK_CLASS,
                        label=r"PerfThunkUpdateB3Check allowUserFfi flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-thunk-update-b3-cases ok"),
            "new check must pass allowUserFfi flags\n%s" % r.stdout[-4000:])
        for cls in NEIGHBORS_FFI:
            r = self._check(flags, cls, label=cls)
            self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL" % cls)

    def test_steady_budget_and_evidence(self):
        """Steady-state budget: the allocation lines parse and stay
        inside the per-op envelope; the wall lines are recorded for
        evidence (shared-host nondeterminism)."""
        r = self._check([], NEW_CHECK_CLASS, label="steady budget probe")
        walls = {}
        allocs = {}
        for line in r.stdout.splitlines():
            m = re.search(r"b3-steady-wall-(single|multi) ([0-9.]+) ns/op", line)
            if m:
                walls[m.group(1)] = float(m.group(2))
            m = re.search(r"b3-steady-alloc-(single|multi) ([0-9.]+) B/op", line)
            if m:
                allocs[m.group(1)] = float(m.group(2))
        self.assertEqual(set(walls), {"single", "multi"},
                         "both steady wall lines must print")
        self.assertEqual(set(allocs), {"single", "multi"},
                         "both steady alloc lines must print")
        for lane, a in allocs.items():
            self.assertGreater(a, 0.0)
            self.assertLess(a, 96.0, "per-op alloc must stay in budget")
        print("steady-wall-ns-per-op=%s steady-alloc-B-per-op=%s"
              % (walls, allocs))

    def _build_pristine_rts(self, workdir):
        """Compile the pristine (HEAD) RTS into a scratch dir (no stash)."""
        src = os.path.join(workdir, "src")
        out = os.path.join(workdir, "rts")
        os.makedirs(src, exist_ok=True)
        r = subprocess.run(
            ["git", "archive", "HEAD", "jvm/rts/src"],
            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
            cwd=ROOT, check=False, timeout=120)
        self.assertEqual(r.returncode, 0, "git archive HEAD must succeed")
        import tarfile
        import io
        with tarfile.open(fileobj=io.BytesIO(r.stdout)) as tf:
            tf.extractall(src)
        import glob
        files = glob.glob(os.path.join(src, "jvm", "rts", "src", "**", "*.java"),
                          recursive=True)
        self.assertGreater(len(files), 200, "pristine sources must materialize")
        bcprov = os.path.join(ROOT, ".build", "deps", "bcprov-jdk18on-1.83.jar")
        cmd = ([_javac_bin(), "--release", "25", "-nowarn",
                "-d", out, "-cp", bcprov] + files)
        rr = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                            cwd=ROOT, timeout=300, text=True)
        self.assertEqual(rr.returncode, 0,
                         "pristine RTS must compile\n%s" % rr.stdout[-4000:])
        return out

    def _steady_ab_once(self, rts_cp, workdir, tag):
        drv_src = os.path.join(workdir, "drv")
        os.makedirs(drv_src, exist_ok=True)
        with open(os.path.join(drv_src, "ThunkUpdateB3SteadyAB.java"), "w",
                  encoding="utf-8") as fh:
            fh.write(STEADY_DRIVER)
        drv_out = os.path.join(workdir, "drv-classes")
        os.makedirs(drv_out, exist_ok=True)
        rr = subprocess.run(
            [_javac_bin(), "--release", "25", "-nowarn",
             "-d", drv_out, "-cp", RTS, os.path.join(
                 drv_src, "ThunkUpdateB3SteadyAB.java")],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            cwd=ROOT, timeout=120, text=True)
        self.assertEqual(rr.returncode, 0,
                         "steady driver must compile\n%s" % rr.stdout[-4000:])
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + ["-cp", rts_cp + ":" + drv_out,
                  "ghcjvm.rts.ThunkUpdateB3SteadyAB", "20000", "200000"])
        r = _run(cmd, timeout=600)
        self.assertEqual(r.returncode, 0,
                         "%s steady exited %s\n%s"
                         % (tag, r.returncode, r.stdout[-4000:]))
        wall = alloc = None
        for line in r.stdout.splitlines():
            m = re.search(r"ab-wall ([0-9.]+) ns/op", line)
            if m:
                wall = float(m.group(1))
            m = re.search(r"ab-alloc ([0-9.]+) B/op", line)
            if m:
                alloc = float(m.group(1))
        self.assertIsNotNone(wall, "%s wall line must print" % tag)
        self.assertIsNotNone(alloc, "%s alloc line must print" % tag)
        return wall, alloc

    def test_paired_ab_vs_pristine(self):
        """Paired A/B (same host, same JVM, back-to-back): the identical
        steady driver runs against the pristine RTS build and the B3
        build. Wall is a no-regression bound under shared-host noise;
        allocation is the hard structural comparison (both are the
        protocol-allocates-nothing profile)."""
        with tempfile.TemporaryDirectory(prefix="b3-pristine-") as workdir:
            pristine_rts = self._build_pristine_rts(workdir)
            walls_a, allocs_a, walls_b, allocs_b = [], [], [], []
            for i in range(3):
                wb, ab = self._steady_ab_once(RTS, workdir, "B%d" % i)
                walls_b.append(wb)
                allocs_b.append(ab)
                wa, aa = self._steady_ab_once(pristine_rts, workdir, "A%d" % i)
                walls_a.append(wa)
                allocs_a.append(aa)
        import statistics
        med_a = statistics.median(walls_a)
        med_b = statistics.median(walls_b)
        med_aa = statistics.median(allocs_a)
        med_ab = statistics.median(allocs_b)
        print("paired A/B wall: pristine=%s b3=%s ns/op; alloc: pristine=%s b3=%s B/op"
              % (med_a, med_b, med_aa, med_ab))
        # Wall under a saturated host measures the scheduler, not the
        # code (one C2-starved window can read 10x+ interpreted): the
        # bound applies only when the host has headroom. Allocation is
        # load-independent, so its bound always applies.
        try:
            load1 = os.getloadavg()[0]
        except OSError:
            load1 = 0.0
        cpus = os.cpu_count() or 1
        saturated = load1 > 2 * cpus
        print("host load1=%s cpus=%s saturated=%s" % (load1, cpus, saturated))
        if not saturated:
            self.assertLessEqual(
                med_b, med_a * WALL_NOREG_FACTOR,
                "B3 steady wall must not regress the pristine envelope")
        else:
            print("saturated host: wall bound recorded as evidence only")
        self.assertLessEqual(
            med_ab, med_aa * ALLOC_NOREG_FACTOR,
            "B3 steady alloc must not regress the pristine envelope")
        self.assertLess(med_ab, 96.0)

    def test_inline_proof_hot_checks(self):
        """Deterministic old-vs-new proof (Temurin only): under
        PrintInlining the post-slice hot indirection hit compiles as an
        inline call at its post-slice bytecode size, and the pre-slice
        shape is gone."""
        if not self._is_temurin():
            self.skipTest("PrintInlining proof needs Temurin C2")
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + ["-XX:+UnlockDiagnosticVMOptions", "-XX:+PrintInlining"]
               + ["-cp", RTS + ":" + RTS_TEST, NEW_CHECK_CLASS,
                  "steady-only"])
        r = _run(cmd, timeout=600)
        self.assertEqual(
            r.returncode, 0,
            "steady-only exited %s\n%s" % (r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout)
        self.assertIn("perf-thunk-update-b3-steady ok", r.stdout)
        log = r.stdout
        m = re.search(r"Thunk::enterIndirectee \((\d+) bytes\)\s+inline", log)
        self.assertIsNotNone(
            m, "enterIndirectee must inline at its post-slice size")
        self.assertLessEqual(
            int(m.group(1)), 200,
            "enterIndirectee must carry the collapsed shape")
        self.assertNotIn("enterIndirectee (282 bytes)", log,
                         "the pre-slice shape must be gone")
        self.assertRegex(log, r"Thunk::enter \(\d+ bytes\)\s+inline",
                         "enter must inline at its hot site")
        ring_allocs = {}
        for line in r.stdout.splitlines():
            m = re.search(r"b3-ring-alloc-(single|multi) ([0-9.]+) B/hit", line)
            if m:
                ring_allocs[m.group(1)] = float(m.group(2))
        self.assertEqual(set(ring_allocs), {"single", "multi"},
                         "both ring alloc lines must print")
        for lane, a in ring_allocs.items():
            self.assertLessEqual(a, 1.0,
                                 "inlined hot ring hit must allocate nothing")

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: slice confined to owned files, no
        workload-identity tokens in added lines, no new runtime
        properties, benchmarks/ untouched, registry in sync."""
        rev = _run(
            ["git", "log", "-n", "1", "--grep=^perf(thunk-update-b3):", "--format=%H"],
            timeout=60,
        ).stdout.strip()
        if rev:
            diff_args = [f"{rev}^", rev]
            touched = {
                ln.strip()
                for ln in _run(["git", "diff", "--name-only", *diff_args], timeout=60).stdout.splitlines()
                if ln.strip()
            }
        else:
            diff_args = []
            status = _run(["git", "status", "--porcelain"], timeout=60).stdout
            diff_names = _run(["git", "diff", "--name-only"], timeout=60).stdout
            touched = set()
            for line in (status + diff_names).splitlines():
                line = line.strip()
                if not line:
                    continue
                parts = line.split()
                path = parts[-1]
                if path.startswith('"') and path.endswith('"'):
                    path = path[1:-1]
                touched.add(path)
        unexpected = {t for t in touched if t not in ALLOWED_FILES}
        # Untracked build outputs and drive receipts are outside git's
        # concern here; only tracked-tree content is pinned.
        unexpected = {t for t in unexpected
                      if not t.startswith(".build/")}
        self.assertEqual(unexpected, set(),
                         "slice must stay in owned files, saw: %s"
                         % sorted(unexpected))
        diff = _run(["git", "diff", *diff_args, "--", THUNK, THUNK_UPDATE,
                     CHECK, os.path.join(ROOT, "tests", "bench",
                                         "test_perf_thunk_update_b3_triad.py")],
                    timeout=60).stdout
        added = _added_lines(diff)
        # Quoted workload-identity tokens, built by concatenation so this
        # very list does not self-match the scan. Doc-prose context (NoFib
        # in a comment) is fine and pre-exists; a quoted literal in added
        # code would mean workload-identity branching (INV-QUAL-006).
        quoted = ['"' + w + '"'
                  for w in ("t" "ak", "no" "fib", "spec" "tral", "bern" "oulli")]
        for token in quoted + ["thunk-update-b3-" + "bench", "THUNK_UPDATE_" + "B3"]:
            self.assertNotIn(token, added, "slice added lines: " + token)
        new_props = (_read(THUNK) + _read(THUNK_UPDATE)).count(
            "System.getProperty")
        ref = _baseline_parent("enterSuspendedApStack", THUNK)
        old_thunk = _show_at(ref, THUNK)
        if old_thunk is None:
            self.skipTest("no baseline bytes available; property compare skipped")
        old_props = old_thunk.count("System.getProperty")
        old_update = _show_at(ref, THUNK_UPDATE)
        if old_update is not None:
            self.assertEqual(
                _read(THUNK_UPDATE).count("System.getProperty"),
                old_update.count("System.getProperty"),
                "no new runtime flags")
        self.assertEqual(new_props, old_props, "no new runtime flags")
        bench_diff = _run(
            ["git", "diff", "--name-only", "--", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(bench_diff, "",
                         "benchmarks/ must stay untouched\n%s" % bench_diff)
        bench_status = _run(
            ["git", "status", "--porcelain", "--", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(bench_status, "",
                         "benchmarks/ must stay clean\n%s" % bench_status)
        registry = os.path.join(
            ROOT, "docs", "reports", "flag-sprawl-registry.json")
        if not os.path.isfile(registry):
            self.skipTest("flag-sprawl registry absent from sparse checkout; "
                          "property parity above is the gate")
        r = _run([sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        self.assertEqual(
            r.returncode, 0,
            "flag-sprawl registry must stay in sync\n%s" % r.stdout[-4000:])

    def test_negative_history_prefix_lacks_slice(self):
        """Negative history leg: the introducing commit's parent (or HEAD
        while uncommitted) has no slice marker, so the collapse regression
        leg fails there."""
        ref = _baseline_parent("enterSuspendedApStack", THUNK)
        old_thunk = _show_at(ref, THUNK)
        if old_thunk is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("enterSuspendedApStack", old_thunk)
        self.assertNotIn("Note [B3 Thunk Entry Indirection Collapse]", old_thunk)


if __name__ == "__main__":
    unittest.main()
