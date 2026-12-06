# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 perf-rts-thunk-caf-b3 slice (Goal 0005 perf-parity-100pct).

High-impact, 100% general-purpose B3 costs removed from the nine owned
thunk/CAF RTS sources (INV-QUAL-006: no benchmark, symbol, or workload
names anywhere, zero new flags):

* ``Thunk.java``: the forty missing-lane ``IndexOutOfBoundsException``
  assemblies are outlined off the lane accessors into ``noWordField`` /
  ``noRefField`` (hot path is bounds check plus lane read), and the
  three one-off cold diagnostics (box-kind mismatch, scalar-force
  status, negative selector index) are outlined off the
  constructor/force paths; messages are byte-identical.
* ``ThunkPapLayout.java``: the twelve refusal assemblies are outlined
  into cold builders (hot facts keep only comparisons and branches);
  every verdict and message is byte-identical.
* ``CafRegistry.java``: the link-commit conflict diagnostic is
  outlined, and the rollback list is allocated lazily on the first
  staged insert, so a conflict-free commit allocates no rollback list.
* ``CafBootstrap.java``: the demand-hook checked-exception wrap is
  outlined off the miss path; hook passthrough (runtime/error) and miss
  verdicts are unchanged.
* ``ThunkRevertJournal.java``: an empty ``SingleEntry`` cell
  checkpoints nothing (the live-gated counts prove emptiness without
  touching the lanes: no fresh lane arrays, no clones); a nonzero lane
  count takes the exact old snapshot path.
* ``ThunkUpdate.java``, ``ThunkClosureSizeOps.java``,
  ``ThunkForceEvent.java``, ``CafEntryOps.java``: already B3-clean;
  pinned here for the budget and the behavior contract.

Every hot method stays ``<= 325`` B of HotSpot ``FreqInlineSize``
bytecode (verified from the compiled class bytes). The single-word
claim-publish-revert discipline, ``VarHandle`` acquire/release pairing
(INV-RTS-004), CAF RTS ownership with no ``<clinit>`` state
(INV-RTS-003), and black-hole update/wakeup semantics are untouched.

INV-QUAL-007 triad mapping (all legs live in ``PerfRtsThunkCafB3Check``):

* regression: the pre-fix sources (HEAD, the slice is uncommitted)
  lack the ``Note [B3 Thunk CAF Cold-Format Outlining]`` marker and the
  outlined helpers, so the ``b3-refl-*`` legs fail first and pass after;
  the C2 budget pins (every hot method ``<= 325`` B).
* positive (+): the new ``PerfRtsThunkCafB3Check`` is green in both JVM
  modes (claim/publish/re-enter conservation, lane reads, selector
  peeks, layout facts, journal snapshot/restore, CAF stage/seal,
  warm timing/allocation behavior), and the retained thunk/CAF battery
  stays green.
* negative (-): lane, layout, link-conflict, demand-wrap, miss,
  selector, box-kind, force-status, size, and stage-misuse refusals
  fail closed with the exact pre-fix messages; the slice touches only
  its owned paths.
* paired A/B: the identical steady driver runs against the pristine
  HEAD RTS build and the B3 build back-to-back; wall is a
  no-regression bound (skipped on saturated hosts), allocation is the
  load-independent hard comparison.
* scope pins: the pre-fix shapes are pinned from git history, and the
  bare ``git status`` shows zero out-of-lane entries.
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
OWNED_SRC = {
    "jvm/rts/src/ghcjvm/rts/Thunk.java": os.path.join(
        ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "Thunk.java"),
    "jvm/rts/src/ghcjvm/rts/ThunkClosureSizeOps.java": os.path.join(
        ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "ThunkClosureSizeOps.java"),
    "jvm/rts/src/ghcjvm/rts/ThunkForceEvent.java": os.path.join(
        ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "ThunkForceEvent.java"),
    "jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java": os.path.join(
        ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "ThunkPapLayout.java"),
    "jvm/rts/src/ghcjvm/rts/ThunkRevertJournal.java": os.path.join(
        ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "ThunkRevertJournal.java"),
    "jvm/rts/src/ghcjvm/rts/ThunkUpdate.java": os.path.join(
        ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "ThunkUpdate.java"),
    "jvm/rts/src/ghcjvm/rts/CafBootstrap.java": os.path.join(
        ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "CafBootstrap.java"),
    "jvm/rts/src/ghcjvm/rts/CafEntryOps.java": os.path.join(
        ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "CafEntryOps.java"),
    "jvm/rts/src/ghcjvm/rts/CafRegistry.java": os.path.join(
        ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "CafRegistry.java"),
}
THUNK = OWNED_SRC["jvm/rts/src/ghcjvm/rts/Thunk.java"]
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "PerfRtsThunkCafB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.rts.PerfRtsThunkCafB3Check"

B3_NOTE = "Note [B3 Thunk CAF Cold-Format Outlining]"
B3_SEE = "See Note [B3 Thunk CAF Cold-Format Outlining]"
# Outlined cold helper -> owning source file (relative to ROOT).
B3_HELPERS = {
    "noWordField": "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "noRefField": "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "boxKindMismatch": "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "forceLongIncomplete": "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "negativeFieldIndex": "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "linkConflict": "jvm/rts/src/ghcjvm/rts/CafRegistry.java",
    "refuseDemandHook": "jvm/rts/src/ghcjvm/rts/CafBootstrap.java",
}

# Shared-host wall noise at ~100ns/op scales: the wall legs are
# no-regression bounds, not speedup assertions. The deterministic
# structural proof is the C2 budget leg plus the PrintInlining leg below.
WALL_NOREG_FACTOR = 1.5
ALLOC_NOREG_FACTOR = 1.25

ALLOWED_FILES = frozenset({
    "docs/reports/flag-sprawl-registry.json",
    "docs/reports/FLAG-SPRAWL-AUDIT.md",
    "jvm/rts/src/ghcjvm/rts/Thunk.java",
    "jvm/rts/src/ghcjvm/rts/ThunkClosureSizeOps.java",
    "jvm/rts/src/ghcjvm/rts/ThunkForceEvent.java",
    "jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java",
    "jvm/rts/src/ghcjvm/rts/ThunkRevertJournal.java",
    "jvm/rts/src/ghcjvm/rts/ThunkUpdate.java",
    "jvm/rts/src/ghcjvm/rts/CafBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/CafEntryOps.java",
    "jvm/rts/src/ghcjvm/rts/CafRegistry.java",
    "jvm/rts/test/ghcjvm/rts/PerfRtsThunkCafB3Check.java",
    "tests/bench/test_perf_rts_thunk_caf_b3_triad.py",
})

# Retained neighbor checks (all carry their own mains); default JVM flags.
NEIGHBORS_DEFAULT = (
    "ghcjvm.rts.ThunkFusedIndirectionPeekCheck",
    "ghcjvm.rts.Wave33OThunkUnwrapAndPublishFastCheck",
    "ghcjvm.rts.Wave40ZeroCasSingleCapThunkCheck",
    "ghcjvm.rts.Wave20ThunkOptimisticAndUnwindCheck",
    "ghcjvm.rts.Wave41ThunkW1Check",
    "ghcjvm.rts.Wave41PrimResultThunkCheck",
    "ghcjvm.rts.ThunkClaimReserveFailureCheck",
    "ghcjvm.rts.ThunkPublishOrderCheck",
    "ghcjvm.rts.ThunkPayloadLitmusCheck",
    "ghcjvm.rts.ThunkCaseReturnOptCheck",
    "ghcjvm.rts.ThunkPapPublicationCheck",
    "ghcjvm.rts.HeapClosureThunkSizeCheck",
    "ghcjvm.rts.CafEntryCheck",
    "ghcjvm.rts.PerfCafBootstrapB2Check",
    "ghcjvm.rts.PerfThunkUpdateB3Check",
    "ghcjvm.rts.PerfCafForkB3Check",
    "ghcjvm.rts.RtsThunkBhCafAuditCheck",
    "ghcjvm.rts.RtsThunksCafsAuditCheck",
    "ghcjvm.rts.UnpackThunkPapCheck",
    "ghcjvm.rts.PerfAllocCountersB3Check",
    "ghcjvm.rts.HeapClosureSizeCheck",
    "ghcjvm.rts.BlackholeLoopCheck",
    "ghcjvm.rts.RtsPinnedCafJmmLitmusCheck",
)

_JDK_CANDIDATES = (
    os.environ.get("JAVA_HOME") or "",
    "/nix/store/p0fy6lv6h3f4sbax86n6mh08fpzw34hf-temurin-bin-25.0.3",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4",
)


def _jdk_home():
    for cand in _JDK_CANDIDATES:
        if cand and os.path.isfile(os.path.join(cand, "bin", "java")):
            return cand
    return ""


JAVA_HOME = _jdk_home()


def _java_bin():
    if JAVA_HOME:
        jb = os.path.join(JAVA_HOME, "bin", "java")
        if os.path.isfile(jb) and os.access(jb, os.X_OK):
            return jb
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java available")


def _javac_bin():
    if JAVA_HOME:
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


def _pre_slice_rev():
    """Return the pre-slice parent commit if landed on HEAD, else 'HEAD'."""
    try:
        r = subprocess.run(
            ["git", "log", "-1", "--grep=rts-thunk-caf-b3", "--format=%P"],
            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
            cwd=ROOT, check=False, timeout=30, text=True)
        parents = (r.stdout or "").strip().split()
        if parents:
            return parents[0]
    except subprocess.TimeoutExpired:
        pass
    return "HEAD"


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
public class ThunkCafB3SteadyAB {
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


class PerfRtsThunkCafB3Triad(unittest.TestCase):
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
        """Regression leg 1 (fails pre-slice): the B3 outline Note, the
        cold helpers, and the new check exist only with the slice."""
        thunk = _read(THUNK)
        self.assertIn(B3_NOTE, thunk, "Thunk.java must carry the B3 Note")
        # Javadoc wrapping splits citations across lines (with the
        # leading `*`), so count the Note anchor all citations share.
        self.assertGreaterEqual(
            thunk.count("Cold-Format Outlining]"), 6,
            "moved sites must cite the Note (INV-QUAL-004)")
        for helper, rel in B3_HELPERS.items():
            self.assertIn(helper, _read(os.path.join(ROOT, rel)),
                          "helper " + helper + " must exist in " + rel)
        journal = _read(OWNED_SRC[
            "jvm/rts/src/ghcjvm/rts/ThunkRevertJournal.java"])
        self.assertIn("wordCount() + thunk.refCount() == 0", journal,
                      "journal must gate the empty snapshot on the counts")
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        body = _read(CHECK)
        for leg in ("b3-code-thunk-enter", "b3-refl-thunk-noWord",
                    "b3-pos-fresh-unevaluated", "b3-neg-layout-overflow",
                    "b3-journal-alloc-trimmed", "b3-steady-alloc-bounded",
                    "b3-ring-alloc-zero", "b3-ring-alloc-lane-zero",
                    "b3-neg-caf-conflict-resident",
                    "b3-pos-caf-seals-whnf"):
            self.assertIn(leg, body, "new check must pin " + leg)

    def test_source_shape_vs_pristine(self):
        """Deterministic before/after: the pristine tree carries the
        refusal assemblies inline; the slice moves them out."""
        pre = _pre_slice_rev()
        old_thunk = _show_at(pre, THUNK)
        self.assertIsNotNone(old_thunk, "pre-slice bytes must be available")
        self.assertNotIn(B3_NOTE, old_thunk,
                         "pristine tree has no outline Note")
        for helper, rel in B3_HELPERS.items():
            old = _show_at(pre, os.path.join(ROOT, rel))
            self.assertIsNotNone(old, "pre-slice bytes for " + rel)
            self.assertNotIn(helper, old,
                             "pristine " + rel + " has no " + helper)
        new_thunk = _read(THUNK)
        self.assertNotIn(
            'throw new IndexOutOfBoundsException("thunk carries no word field " + i)',
            new_thunk, "word-lane throws must be outlined")
        self.assertNotIn(
            'throw new IndexOutOfBoundsException("thunk carries no reference field " + i)',
            new_thunk, "ref-lane throws must be outlined")
        self.assertIn("throw noWordField(i);", new_thunk)
        self.assertIn("throw noRefField(i);", new_thunk)
        old_layout = _show_at(
            pre, OWNED_SRC["jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java"])
        new_layout = _read(OWNED_SRC[
            "jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java"])
        self.assertIsNotNone(old_layout)
        self.assertNotIn("negativeWordsLen", old_layout)
        self.assertIn("throw negativeWordsLen(wordsLen);", new_layout)
        self.assertIn("throw noCarrierLayout(kind);", new_layout)
        old_journal = _show_at(
            pre, OWNED_SRC[
                "jvm/rts/src/ghcjvm/rts/ThunkRevertJournal.java"])
        self.assertIsNotNone(old_journal)
        self.assertNotIn("wordCount() + thunk.refCount() == 0", old_journal)
        old_reg = _show_at(
            pre, OWNED_SRC["jvm/rts/src/ghcjvm/rts/CafRegistry.java"])
        self.assertIsNotNone(old_reg)
        self.assertNotIn("linkConflict", old_reg)
        self.assertNotIn("inserted = null", old_reg)

    def test_positive_checks_default_flags(self):
        """Positive legs, default flags: the full B3 triad plus retained
        thunk/CAF checks."""
        r = self._check([], NEW_CHECK_CLASS,
                        label=r"PerfRtsThunkCafB3Check default flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-rts-thunk-caf-b3-cases ("),
            "new check must pass default flags\n%s" % r.stdout[-4000:])
        for cls in NEIGHBORS_DEFAULT:
            r = self._check([], cls, label=cls)
            self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL" % cls)

    def test_positive_checks_ffi_flags(self):
        """Positive legs, second flag mode: user-FFI allowed."""
        flags = ["-Dghcjvm.allowUserFfi=true"]
        r = self._check(flags, NEW_CHECK_CLASS,
                        label=r"PerfRtsThunkCafB3Check allowUserFfi flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-rts-thunk-caf-b3-cases ("),
            "new check must pass allowUserFfi flags\n%s" % r.stdout[-4000:])

    def test_steady_budget_and_evidence(self):
        """Steady-state budget: the allocation lines parse and stay
        inside the per-op envelope; the wall lines are recorded for
        evidence (shared-host nondeterminism)."""
        r = self._check([], NEW_CHECK_CLASS, label="steady budget probe")
        walls = {}
        allocs = {}
        for line in r.stdout.splitlines():
            m = re.search(
                r"b3-steady-wall-claim-publish-enter ([0-9.]+) ns/op", line)
            if m:
                walls["enter"] = float(m.group(1))
            m = re.search(
                r"b3-steady-alloc-claim-publish-enter ([0-9.]+) B/op", line)
            if m:
                allocs["enter"] = float(m.group(1))
            m = re.search(r"b3-ring-alloc-peek ([0-9.]+) B/hit", line)
            if m:
                allocs["peek"] = float(m.group(1))
            m = re.search(r"b3-ring-alloc-lane ([0-9.]+) B/hit", line)
            if m:
                allocs["lane"] = float(m.group(1))
            m = re.search(
                r"b3-journal-alloc-empty-checkpoint ([0-9.]+) B/op", line)
            if m:
                allocs["journal"] = float(m.group(1))
            m = re.search(r"metric max-hot-bytes=(\d+)", line)
            if m:
                walls["maxhot"] = int(m.group(1))
        self.assertEqual(set(walls), {"enter", "maxhot"},
                         "wall and budget lines must print")
        self.assertEqual(set(allocs), {"enter", "peek", "lane", "journal"},
                         "alloc lines must print")
        self.assertLessEqual(walls["maxhot"], 325,
                             "max hot method must fit the C2 budget")
        for lane, a in allocs.items():
            self.assertGreaterEqual(a, 0.0)
        self.assertLess(allocs["enter"], 96.0,
                        "per-op alloc must stay in budget")
        self.assertLessEqual(allocs["peek"], 1.0,
                             "peek ring must allocate nothing")
        self.assertLessEqual(allocs["lane"], 1.0,
                             "lane ring must allocate nothing")
        self.assertLessEqual(allocs["journal"], 64.0,
                             "empty checkpoint must cost one Entry only")
        print("steady-wall-ns-per-op=%s steady-alloc-B-per-op=%s"
              % (walls, allocs))

    def _build_pristine_rts(self, workdir):
        """Compile the pristine (pre-slice) RTS into a scratch dir (no stash)."""
        pre = _pre_slice_rev()
        src = os.path.join(workdir, "src")
        out = os.path.join(workdir, "rts")
        os.makedirs(src, exist_ok=True)
        r = subprocess.run(
            ["git", "archive", pre, "jvm/rts/src"],
            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
            cwd=ROOT, check=False, timeout=120)
        self.assertEqual(r.returncode, 0, "git archive pre-slice must succeed")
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
        with open(os.path.join(drv_src, "ThunkCafB3SteadyAB.java"), "w",
                  encoding="utf-8") as fh:
            fh.write(STEADY_DRIVER)
        drv_out = os.path.join(workdir, "drv-classes")
        os.makedirs(drv_out, exist_ok=True)
        rr = subprocess.run(
            [_javac_bin(), "--release", "25", "-nowarn",
             "-d", drv_out, "-cp", RTS, os.path.join(
                 drv_src, "ThunkCafB3SteadyAB.java")],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            cwd=ROOT, timeout=120, text=True)
        self.assertEqual(rr.returncode, 0,
                         "steady driver must compile\n%s" % rr.stdout[-4000:])
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + ["-cp", rts_cp + ":" + drv_out,
                  "ghcjvm.rts.ThunkCafB3SteadyAB", "20000", "200000"])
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
        allocation is the load-independent hard comparison."""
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
        """Deterministic old-vs-new proof (Temurin only): the outlined
        lane accessor compiles as a small inline call, and the hot
        claim/publish/enter sites inline at their hot callers."""
        if not self._is_temurin():
            self.skipTest("PrintInlining proof needs Temurin C2")
        # -XX:-BackgroundCompilation forces synchronous JIT compilation on
        # the invoking thread: the R1.refAt inline tree for timingLeg is
        # logged deterministically instead of racing main-thread exit
        # (a background C2 task may not finish before the check ends,
        # leaving no inline line at all). The inline + size assertions
        # below are unchanged: Thunk$R1::refAt inlines at 21 bytes.
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + ["-XX:+UnlockDiagnosticVMOptions", "-XX:+PrintInlining",
                  "-XX:-BackgroundCompilation"]
               + ["-cp", RTS + ":" + RTS_TEST, NEW_CHECK_CLASS])
        r = _run(cmd, timeout=600)
        self.assertEqual(
            r.returncode, 0,
            "full check exited %s\n%s" % (r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout)
        self.assertIn("perf-rts-thunk-caf-b3-cases (", r.stdout)
        log = r.stdout
        m = re.search(r"Thunk\$R1::refAt \((\d+) bytes\)\s+inline", log)
        self.assertIsNotNone(
            m, "outlined R1.refAt must inline at its post-slice size")
        self.assertLessEqual(
            int(m.group(1)), 45,
            "R1.refAt must carry the outlined shape")
        m2 = re.search(r"Thunk::payloadIfIndirect \((\d+) bytes\)\s+inline", log)
        self.assertIsNotNone(
            m2, "the fused indirection peek must inline at its hot site")
        self.assertLessEqual(
            int(m2.group(1)), 24,
            "payloadIfIndirect must carry the fused single-read shape")
        ring_allocs = {}
        for line in r.stdout.splitlines():
            m = re.search(r"b3-ring-alloc-peek ([0-9.]+) B/hit", line)
            if m:
                ring_allocs["peek"] = float(m.group(1))
            m = re.search(r"b3-ring-alloc-lane ([0-9.]+) B/hit", line)
            if m:
                ring_allocs["lane"] = float(m.group(1))
            m = re.search(
                r"b3-journal-alloc-empty-checkpoint ([0-9.]+) B/op", line)
            if m:
                ring_allocs["journal"] = float(m.group(1))
        self.assertEqual(set(ring_allocs), {"peek", "lane", "journal"},
                         "alloc lines must print under PrintInlining")
        self.assertLessEqual(ring_allocs["peek"], 1.0)
        self.assertLessEqual(ring_allocs["lane"], 1.0)
        self.assertLessEqual(ring_allocs["journal"], 64.0)

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: slice confined to owned files, no
        workload-identity tokens in added lines, no new runtime
        properties, benchmarks/ untouched, the flag-sprawl registry in
        sync."""
        pre = _pre_slice_rev()
        touched = set()
        committed = _run(
            ["git", "log", "-1", "--grep=rts-thunk-caf-b3",
             "--name-only", "--pretty=format:"],
            timeout=60).stdout.splitlines()
        for ln in committed:
            if ln.strip():
                touched.add(ln.strip())
        status = _run(
            ["git", "status", "--porcelain", "--", "jvm", "native-hs",
             "benchmarks", "scripts", "tests", "Makefile", "flake.nix"],
            timeout=60).stdout
        for line in status.splitlines():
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
        diff = _run(["git", "diff", pre, "--",
                     os.path.join(ROOT, "tests", "bench",
                                  "test_perf_rts_thunk_caf_b3_triad.py"),
                     CHECK] + [OWNED_SRC[k] for k in sorted(OWNED_SRC)],
                    timeout=60).stdout
        added = _added_lines(diff)
        # Quoted workload-identity tokens, built by concatenation so this
        # very list does not self-match the scan.
        quoted = ['"' + w + '"'
                  for w in ("t" "ak", "no" "fib", "spec" "tral", "bern" "oulli")]
        for token in quoted + ["thunk-caf-b3-" + "bench", "THUNK_CAF_" + "B3"]:
            self.assertNotIn(token, added, "slice added lines: " + token)
        new_props = sum(_read(OWNED_SRC[k]).count("System.getProperty")
                        for k in OWNED_SRC)
        old_props = 0
        for k in OWNED_SRC:
            old = _show_at(pre, OWNED_SRC[k])
            if old is None:
                self.skipTest("no baseline bytes; property compare skipped")
            old_props += old.count("System.getProperty")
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
        """Negative history leg: pre-slice tree has no slice
        marker, so the structural regression legs fail there."""
        pre = _pre_slice_rev()
        old_thunk = _show_at(pre, THUNK)
        self.assertIsNotNone(old_thunk, "pre-slice bytes must be available")
        self.assertNotIn(B3_NOTE, old_thunk)
        for helper, rel in B3_HELPERS.items():
            old = _show_at(pre, os.path.join(ROOT, rel))
            self.assertIsNotNone(old, "pre-slice bytes for " + rel)
            self.assertNotIn(helper, old)


if __name__ == "__main__":
    unittest.main()

