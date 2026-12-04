"""B3 RTS spark/spec/PAP-specializer/closure-inspect triad.

Covers the C2/Graal cold-path-outlining slice in
``jvm/rts/src/ghcjvm/rts/UnpackClosureOps.java`` (plus the allocation-free
``SparkPool.capCount`` and the ``SparkPrimopOps.getSpark#`` hot path they
serve) and the new ``PerfRtsSparkSpecB3Check``.

INV-QUAL-007 triad mapping:

* regression: the new cold helpers are absent pre-fix and present
  post-fix; pre-fix hot methods keep the cold arms inline (so the
  ``b3-refl-*`` / ``b3-code-*`` / ``b3-noconcat-*`` legs fail first and
  pass after). A pre/post overlay compile measures the paired
  bytecode-size A/B (``unpack`` 484 B -> <=325 B, ``shapeWords``
  443 B -> <=325 B, ``unpackThunk`` 370 B -> <=325 B) against the 325 B
  C2 ``FreqInlineSize`` budget.
* positive (+): spark enqueue/steal/convert/fizzle parity (victim sweep
  order, dud rules, ``capCount`` vs snapshot agreement); speculation
  accounting trajectories (success/abort/discard, flip thresholds,
  settle-freeze, fast/lazy/evaluate equivalence, bootstrap link);
  PAP specialization (pre-threshold MISS, threshold crossing, hidden-class
  enter parity, per-site MISS on arity mismatch); closure-inspect facts
  (layout arithmetic, guest-pointer set, admitted W1/W2 unpack
  end-to-end, IPE miss order); every leg re-run under default C2,
  ``-XX:TieredStopAtLevel=1``, ``-XX:+UseCompactObjectHeaders`` and
  ``-Xint``.
* negative (-): null pools/payloads/fibers, out-of-range capabilities,
  unknown slots/sites, malformed carriers (PAP, non-constructor, legacy,
  empty, bad tag, heapless, heap-disagreeing, shape-mismatched),
  gate-refused thunks, and bootstrap link faults — all fail closed
  deterministically.
"""

import os
import re
import shutil
import struct
import subprocess
import tempfile
import unittest

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

CHECK = "ghcjvm.rts.PerfRtsSparkSpecB3Check"
TRIAD_TALLY = "ok perf-rts-spark-spec-b3-triad (180 checks)"

B3_MARKER = "Note [B3 RTS Spark/Spec Inline Budget]"

OWNED_SOURCES = [
    # UnpackClosureOps first: it carries the B3 marker the history A/B keys on.
    "jvm/rts/src/ghcjvm/rts/UnpackClosureOps.java",
    "jvm/rts/src/ghcjvm/rts/PapSpecializer.java",
    "jvm/rts/src/ghcjvm/rts/SparkPool.java",
    "jvm/rts/src/ghcjvm/rts/SparkPrimopOps.java",
    "jvm/rts/src/ghcjvm/rts/SpeculationProfiler.java",
    "jvm/rts/src/ghcjvm/rts/SpeculativeEvalBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/ThunkClosureSizeOps.java",
    "jvm/rts/src/ghcjvm/rts/ThunkPapLayout.java",
    "jvm/rts/src/ghcjvm/rts/WhereFromOps.java",
]
OWNED_CHECK = "jvm/rts/test/ghcjvm/rts/PerfRtsSparkSpecB3Check.java"
OWNED_TRIAD = "tests/bench/test_perf_rts_spark_spec_b3_triad.py"

REFL_LEGS = [
    "ok b3-refl-capCount",
    "ok b3-refl-refusePap",
    "ok b3-refl-refuseNonConstructor",
    "ok b3-refl-refuseBadKind",
    "ok b3-refl-refuseLegacy",
    "ok b3-refl-refuseEmpty",
    "ok b3-refl-refuseHuge",
    "ok b3-refl-refuseBadTag",
    "ok b3-refl-refuseNoHeap",
    "ok b3-refl-shapeMatchesHeap",
    "ok b3-refl-refuseHeapDisagree",
    "ok b3-refl-refuseThunkHuge",
    "ok b3-refl-refuseThunkAttach",
    "ok b3-refl-publishUnpackedWords",
    "ok b3-refl-publishUnpackedThunk",
    "ok b3-refl-refuseShapeWords",
    "ok b3-refl-conNWords",
    "ok b3-refl-refuseShortShape",
    "ok b3-refl-refuseEmptyShape",
    "ok b3-refl-refuseRefShape",
    "ok b3-refl-refuseUnknownShape",
    "ok b3-refl-isRefShape",
]

CODE_LEGS = [
    "ok b3-code-spark-budget",
    "ok b3-code-primop-budget",
    "ok b3-code-profiler-budget",
    "ok b3-code-bootstrap-budget",
    "ok b3-code-pap-budget",
    "ok b3-code-layout-budget",
    "ok b3-code-size-budget",
    "ok b3-code-unpack-budget",
    "ok b3-code-wherefrom-budget",
]

NOCONCAT_LEGS = [
    "ok b3-noconcat-spark",
    "ok b3-noconcat-primop",
    "ok b3-noconcat-size",
    "ok b3-noconcat-unpack",
]

POSITIVE_LEGS = [
    "ok b3-spark-par-one",
    "ok b3-spark-par-local",
    "ok b3-spark-par-other",
    "ok b3-spark-created",
    "ok b3-spark-capcount",
    "ok b3-spark-capcount-agrees",
    "ok b3-spark-ident",
    "ok b3-spark-pushed",
    "ok b3-spark-value-dud",
    "ok b3-spark-evaluated-dud",
    "ok b3-spark-duds-unrecorded",
    "ok b3-spark-fizzled-false",
    "ok b3-spark-fizzled-value",
    "ok b3-spark-fizzled-null",
    "ok b3-spark-fizzled-eval",
    "ok b3-spark-local-first",
    "ok b3-spark-converted",
    "ok b3-spark-victim-sweep",
    "ok b3-spark-stolen",
    "ok b3-spark-empty",
    "ok b3-spark-numsparks-zero",
    "ok b3-spark-fizzle-status",
    "ok b3-spark-fizzle-count",
    "ok b3-spark-getspark-skips-dead",
    "ok b3-spark-reclassified",
    "ok b3-spec-success-count",
    "ok b3-spec-clean-schemes",
    "ok b3-spec-clean-settled",
    "ok b3-spec-force-rate",
    "ok b3-spec-abort-rate",
    "ok b3-spec-abort-flip",
    "ok b3-spec-abort-count",
    "ok b3-spec-flip-sticky",
    "ok b3-spec-mixed-schemes",
    "ok b3-spec-discard-flip",
    "ok b3-spec-discards",
    "ok b3-spec-slot",
    "ok b3-spec-fast",
    "ok b3-spec-lazy",
    "ok b3-spec-evaluate",
    "ok b3-spec-settarget-zero",
    "ok b3-spec-revert-value",
    "ok b3-spec-revert-abort",
    "ok b3-spec-budget-under",
    "ok b3-spec-budget-at",
    "ok b3-spec-fresh-schemes",
    "ok b3-spec-fresh-rate",
    "ok b3-spec-boot-link",
    "ok b3-spec-boot-desc",
    "ok b3-spec-boot-allowed",
    "ok b3-spec-boot-eval",
    "ok b3-spec-reprobe-zero",
    "ok b3-spec-reprobe-hit",
    "ok b3-spec-reprobe-miss",
    "ok b3-spec-peek-ident",
    "ok b3-spec-peek-settled",
    "ok b3-spec-peek-abort",
    "ok b3-spec-sync-empty",
    "ok b3-spec-snapshot",
    "ok b3-spec-reset",
    "ok b3-pap-cold-miss",
    "ok b3-pap-cold-count",
    "ok b3-pap-cold-unspec",
    "ok b3-pap-count-trajectory",
    "ok b3-pap-target-fun",
    "ok b3-pap-target-noop",
    "ok b3-pap-dictless",
    "ok b3-pap-hot-spec",
    "ok b3-pap-hot-enter",
    "ok b3-pap-hot-next",
    "ok b3-pap-hot-fuel",
    "ok b3-pap-hot-hits",
    "ok b3-pap-twin-agrees",
    "ok b3-pap-ref-miss",
    "ok b3-pap-word-miss",
    "ok b3-pap-rr-miss",
    "ok b3-pap-rw-miss",
    "ok b3-pap-wr-miss",
    "ok b3-pap-ww-miss",
    "ok b3-pap-site-void",
    "ok b3-pap-site-rr",
    "ok b3-pap-site-bad",
    "ok b3-pap-guard-void",
    "ok b3-pap-guard-ref",
    "ok b3-pap-guard-word",
    "ok b3-pap-guard-arity",
    "ok b3-pap-guard-nopap",
    "ok b3-pap-reset",
    "ok b3-layout-offsets",
    "ok b3-layout-datasize",
    "ok b3-layout-numericbase",
    "ok b3-layout-tags",
    "ok b3-layout-headers",
    "ok b3-layout-guestset",
    "ok b3-layout-ptrcount",
    "ok b3-layout-nonptr",
    "ok b3-unpack-w1-status",
    "ok b3-unpack-w1-struct",
    "ok b3-unpack-w1-ordinal",
    "ok b3-unpack-w1-word",
    "ok b3-unpack-w1-array",
    "ok b3-unpack-w1-cleared",
    "ok b3-unpack-w2",
    "ok b3-wherefrom-miss",
    "ok b3-wherefrom-miss-buffer",
    "ok b3-wherefrom-clears",
    "ok b3-wherefrom-pap",
]

NEGATIVE_LEGS = [
    "ok b3-neg-unpack-null-fiber",
    "ok b3-neg-wherefrom-null-fiber",
    "ok b3-neg-par-null-pool",
    "ok b3-neg-par-null-payload",
    "ok b3-neg-spark-null-pool",
    "ok b3-neg-spark-null-payload",
    "ok b3-neg-getspark-null-pool",
    "ok b3-neg-numsparks-null-pool",
    "ok b3-neg-getspark-oob-cap",
    "ok b3-neg-numsparks-oob-cap",
    "ok b3-neg-par-live-bad-cap",
    "ok b3-neg-spec-slot",
    "ok b3-neg-spec-eval",
    "ok b3-neg-boot-slot",
    "ok b3-neg-boot-type",
    "ok b3-neg-v2stats",
    "ok b3-neg-layout-null-refs",
    "ok b3-neg-layout-neg-words",
    "ok b3-neg-layout-neg-offsets",
    "ok b3-neg-layout-huge-data",
    "ok b3-neg-layout-bad-kind",
    "ok b3-neg-layout-pap-offsets",
    "ok b3-neg-layout-pap-header",
    "ok b3-neg-size-null",
    "ok b3-neg-size-null-text",
    "ok b3-neg-size-gate",
    "ok b3-neg-unpack-pap",
    "ok b3-neg-unpack-noncon",
    "ok b3-neg-unpack-legacy",
    "ok b3-neg-unpack-empty",
    "ok b3-neg-unpack-badtag",
    "ok b3-neg-unpack-noheap",
    "ok b3-neg-unpack-disagree",
    "ok b3-neg-unpack-mismatch",
    "ok b3-neg-unpack-refshape",
    "ok b3-neg-unpack-thunk-gate",
    "ok b3-neg-wherefrom-noncon",
    "ok b3-neg-wherefrom-noheap",
]

# Methods the size A/B compares pre-fix against post-fix. All three
# exceeded the 325 B budget before the slice; the helpers only grow the
# cold set.
SIZE_AB_METHODS = [
    "unpack",
    "shapeWords",
    "unpackThunk",
]

# Overlay sources for the pre/post A/B: the files whose hot bodies shrank.
OVERLAY_SOURCES = [
    "jvm/rts/src/ghcjvm/rts/UnpackClosureOps.java",
    "jvm/rts/src/ghcjvm/rts/SparkPool.java",
    "jvm/rts/src/ghcjvm/rts/SparkPrimopOps.java",
]

INLINE_BUDGET = 325

RETAINED_MAINS = [
    "ghcjvm.rts.SparkPrimopCheck",
    "ghcjvm.rts.SparkAccountingCheck",
    "ghcjvm.rts.RtsSparkParGcStressCheck",
    "ghcjvm.rts.SpecSnapshotChargeCheck",
    "ghcjvm.rts.WhereFromCheck",
    "ghcjvm.rts.WhereFromThunkPapCheck",
    "ghcjvm.rts.UnpackClosureCheck",
    "ghcjvm.rts.UnpackThunkPapCheck",
    "ghcjvm.rts.HeapClosureSizeCheck",
    "ghcjvm.rts.HeapClosureThunkSizeCheck",
    "ghcjvm.rts.PapDescriptorCacheCheck",
    "ghcjvm.rts.PapSaturatedEnterDevirtCheck",
    "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
    "ghcjvm.rts.ThunkPapPublicationCheck",
]

# Run in default mode only: SelfCheck covers the whole tree
# (noise-sensitive under fastRuntime).
DEFAULT_ONLY_MAINS = [
    "ghcjvm.rts.SelfCheck",
]


def _run(cmd, **kwargs):
    return subprocess.run(cmd, capture_output=True, text=True, **kwargs)


def _git(*args):
    return _run(["git", "-C", ROOT] + list(args))


def _code_without_comments(text):
    text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
    text = re.sub(r"//[^\n]*", "", text)
    return text


def _code_size_map(class_path):
    """Map method name -> max Code.code_length for one .class file."""
    with open(class_path, "rb") as fh:
        d = fh.read()
    assert d[:4] == b"\xca\xfe\xba\xbe"
    pos = 8
    (n,) = struct.unpack(">H", d[pos : pos + 2])
    pos += 2
    cp = [None] * n
    i = 1
    while i < n:
        tag = d[pos]
        pos += 1
        if tag == 1:
            (ln,) = struct.unpack(">H", d[pos : pos + 2])
            pos += 2
            cp[i] = d[pos : pos + ln].decode("utf-8", "replace")
            pos += ln
        elif tag in (7, 8, 16, 19, 20):
            pos += 2
        elif tag in (3, 4, 9, 10, 11, 12, 17, 18):
            pos += 4
        elif tag in (5, 6):
            pos += 8
            i += 1
        elif tag == 15:
            pos += 3
        else:
            raise ValueError("bad cp tag %d" % tag)
        i += 1
    pos += 6
    (nc,) = struct.unpack(">H", d[pos : pos + 2])
    pos += 2 + 2 * nc
    (nf,) = struct.unpack(">H", d[pos : pos + 2])
    pos += 2
    for _ in range(nf):
        pos += 6
        (na,) = struct.unpack(">H", d[pos : pos + 2])
        pos += 2
        for _ in range(na):
            pos += 2
            (ln,) = struct.unpack(">I", d[pos : pos + 4])
            pos += 4 + ln
    out = {}
    (nm,) = struct.unpack(">H", d[pos : pos + 2])
    pos += 2
    for _ in range(nm):
        pos += 2
        name = cp[struct.unpack(">H", d[pos : pos + 2])[0]]
        pos += 4
        (na,) = struct.unpack(">H", d[pos : pos + 2])
        pos += 2
        size = None
        for _ in range(na):
            aname = cp[struct.unpack(">H", d[pos : pos + 2])[0]]
            pos += 2
            (ln,) = struct.unpack(">I", d[pos : pos + 4])
            pos += 4
            if aname == "Code" and size is None:
                (size,) = struct.unpack(">I", d[pos + 4 : pos + 8])
            pos += ln
        if size is not None:
            out[name] = max(out.get(name, -1), size)
    return out


class B3Harness(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls._tmp = tempfile.mkdtemp(prefix="b3-spark-spec-triad-")
        cls.classes = os.path.join(cls._tmp, "classes")
        cls.overlay = os.path.join(cls._tmp, "overlay")
        os.makedirs(cls.classes)
        os.makedirs(cls.overlay)
        cls._build()

    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls._tmp, ignore_errors=True)

    @classmethod
    def _build(cls):
        bcprov = os.path.join(ROOT, ".build", "deps", "bcprov-jdk18on-1.83.jar")
        test_srcs = []
        test_root = os.path.join(ROOT, "jvm", "rts", "test")
        for dirpath, _, filenames in os.walk(test_root):
            for fn in filenames:
                if fn.endswith(".java"):
                    test_srcs.append(os.path.join(dirpath, fn))
        cmd = [
            "javac",
            "--release",
            "25",
            "-Xlint:all",
            "-Werror",
            "-nowarn",
            "-cp",
            bcprov,
            "-d",
            cls.classes,
            "--source-path",
            os.path.join(ROOT, "jvm", "rts", "src"),
        ] + sorted(test_srcs)
        proc = _run(cmd, cwd=ROOT, timeout=900)
        if proc.returncode != 0:
            raise RuntimeError(
                "B3 harness build failed:\n" + proc.stdout + "\n" + proc.stderr
            )

    @classmethod
    def _java(cls, main, props):
        bcprov = os.path.join(ROOT, ".build", "deps", "bcprov-jdk18on-1.83.jar")
        cmd = [
            "java",
            "-ea",
            "-Xmx2g",
            "-Xverify:all",
            "--enable-native-access=ALL-UNNAMED",
        ]
        cmd += props
        cmd += ["-cp", bcprov + ":" + cls.classes, main]
        return _run(cmd, cwd=ROOT, timeout=900)

    def _check_output(self, proc, legs, tally, label):
        self.assertEqual(
            proc.returncode, 0, label + " exit " + str(proc.returncode) + ":\n" + proc.stdout
        )
        self.assertNotIn("FAIL ", proc.stdout, label + " reported failures:\n" + proc.stdout)
        for leg in legs:
            self.assertIn(leg, proc.stdout, label + " missing " + leg)
        self.assertIn(tally, proc.stdout, label + " missing tally")

    @classmethod
    def _is_dirty(cls, rel):
        proc = _git("status", "--porcelain=v1", "--untracked-files=all", "--", rel)
        return bool(proc.stdout.strip())

    @classmethod
    def _pre_change_base(cls):
        if any(cls._is_dirty(rel) for rel in OWNED_SOURCES):
            return "HEAD", "worktree-HEAD"
        proc = _git("log", "--format=%H", "-S", B3_MARKER, "--", OWNED_SOURCES[0])
        revs = proc.stdout.split()
        if not revs:
            return None, "no-history"
        # Pre-fix bytes live at the parent of the commit that introduced
        # the marker (oldest changer first when several commits mention it).
        return revs[-1] + "^", "history-parent"

    @classmethod
    def _prefix_sources_from_history(cls, base):
        sources = {}
        for rel in OVERLAY_SOURCES:
            proc = _git("show", "%s:%s" % (base, rel))
            if proc.returncode != 0:
                raise RuntimeError("cannot resolve %s at %s" % (rel, base))
            sources[rel] = proc.stdout
        return sources

    @classmethod
    def _overlay_sizes(cls, base):
        pre_dir = os.path.join(cls._tmp, "prefix-src")
        if os.path.isdir(pre_dir):
            shutil.rmtree(pre_dir)
        os.makedirs(pre_dir)
        sources = cls._prefix_sources_from_history(base)
        files = []
        for rel in OVERLAY_SOURCES:
            dst = os.path.join(pre_dir, os.path.basename(rel))
            with open(dst, "w", encoding="utf-8") as fh:
                fh.write(sources[rel])
            files.append(dst)
        bcprov = os.path.join(ROOT, ".build", "deps", "bcprov-jdk18on-1.83.jar")
        cmd = [
            "javac",
            "--release",
            "25",
            "-Xlint:all",
            "-nowarn",
            "-cp",
            cls.classes + ":" + bcprov,
            "-d",
            cls.overlay,
        ] + files
        proc = _run(cmd, cwd=ROOT, timeout=600)
        if proc.returncode != 0:
            raise RuntimeError(
                "prefix overlay compile failed:\n" + proc.stdout + "\n" + proc.stderr
            )
        pre = _code_size_map(
            os.path.join(cls.overlay, "ghcjvm", "rts", "UnpackClosureOps.class")
        )
        post = _code_size_map(
            os.path.join(cls.classes, "ghcjvm", "rts", "UnpackClosureOps.class")
        )
        return pre, post

    def test_positive_triad_check(self):
        for props in ([], ["-Dghcjvm.fastRuntime=true"]):
            label = "b3-check%s" % ("-fast" if props else "-default")
            proc = self._java(CHECK, props)
            self._check_output(
                proc, REFL_LEGS + CODE_LEGS + NOCONCAT_LEGS + POSITIVE_LEGS + NEGATIVE_LEGS,
                TRIAD_TALLY, label,
            )

    # B3 tier matrix (INV-TEST-003 guard): every leg must stay green under
    # every HotSpot tier, not just default C2. The paired ratio binds
    # everywhere (the interpreter only vacates the absolute ceiling); a
    # real fast-path blowup fails these legs.
    TIER_MATRIX = [
        ("c1", ["-XX:TieredStopAtLevel=1"]),
        ("compact", ["-XX:+UseCompactObjectHeaders"]),
        ("c1-compact", ["-XX:TieredStopAtLevel=1", "-XX:+UseCompactObjectHeaders"]),
        ("xint", ["-Xint"]),
    ]

    def test_positive_tier_matrix(self):
        legs = REFL_LEGS + CODE_LEGS + NOCONCAT_LEGS + POSITIVE_LEGS + NEGATIVE_LEGS
        for label, extra in self.TIER_MATRIX:
            for props in ([], ["-Dghcjvm.fastRuntime=true"]):
                tag = "b3-tier-%s%s" % (label, "-fast" if props else "-default")
                proc = self._java(CHECK, extra + props)
                self._check_output(proc, legs, TRIAD_TALLY, tag)

    def test_positive_retained_checks(self):
        for main in RETAINED_MAINS:
            for props in ([], ["-Dghcjvm.fastRuntime=true"]):
                label = main + ("-fast" if props else "-default")
                proc = self._java(main, props)
                self.assertEqual(
                    proc.returncode, 0,
                    label + " exit " + str(proc.returncode) + ":\n" + proc.stdout,
                )
                self.assertNotIn(
                    "FAIL ", proc.stdout, label + " reported failures:\n" + proc.stdout
                )

    def test_positive_default_only_checks(self):
        for main in DEFAULT_ONLY_MAINS:
            proc = self._java(main, [])
            self.assertEqual(
                proc.returncode, 0,
                main + " exit " + str(proc.returncode) + ":\n" + proc.stdout,
            )
            self.assertNotIn(
                "FAIL ", proc.stdout, main + " reported failures:\n" + proc.stdout
            )

    def test_regression_prefix_from_history(self):
        base, label = self._pre_change_base()
        if base is None:
            self.skipTest("no git history for the B3 marker; overlay A/B skipped")
        sources = self._prefix_sources_from_history(base)
        unpack_pre = sources["jvm/rts/src/ghcjvm/rts/UnpackClosureOps.java"]
        for helper in (
            "refusePap",
            "shapeMatchesHeap",
            "conNWords",
            "isRefShape",
            "publishUnpackedWords",
            "publishUnpackedThunk",
            "refuseHeapDisagree",
        ):
            self.assertNotIn(helper, unpack_pre, label + " already has " + helper)
        self.assertIn(
            "REFUSED: unpackClosure# on a PAP",
            unpack_pre,
            label + " lacks the inline PAP refusal arm",
        )
        pool_pre = sources["jvm/rts/src/ghcjvm/rts/SparkPool.java"]
        self.assertNotIn("capCount", pool_pre, label + " already has capCount")
        primop_pre = sources["jvm/rts/src/ghcjvm/rts/SparkPrimopOps.java"]
        self.assertIn(
            "pool.pendingAll().size()",
            primop_pre,
            label + " lacks the snapshotting pool count",
        )

    def test_regression_size_ab_overlay(self):
        base, label = self._pre_change_base()
        if base is None:
            self.skipTest("no git history for the B3 marker; overlay A/B skipped")
        pre_sizes, post_sizes = self._overlay_sizes(base)
        shrank = []
        for method in SIZE_AB_METHODS:
            self.assertIn(method, pre_sizes, label + " pre-fix lacks " + method)
            self.assertIn(method, post_sizes, "post-fix lacks " + method)
            pre = pre_sizes[method]
            post = post_sizes[method]
            self.assertLess(
                post, pre, "%s did not shrink: pre=%d post=%d" % (method, pre, post)
            )
            self.assertLessEqual(
                post, INLINE_BUDGET, "%s still over budget: %d" % (method, post)
            )
            shrank.append("%s %d->%d" % (method, pre, post))
        print("b3-size-ab [%s]: %s" % (label, ", ".join(shrank)))

    def test_negative_legs_in_tally_run(self):
        proc = self._java(CHECK, [])
        self._check_output(proc, NEGATIVE_LEGS, TRIAD_TALLY, "b3-neg")

    def test_lane_touches_only_owned_paths(self):
        allowed = OWNED_SOURCES + [OWNED_CHECK, OWNED_TRIAD]
        revs_proc = _git("log", "--format=%H", "--grep=^perf(rts-spark-spec-b3")
        revs = [r.strip() for r in revs_proc.stdout.splitlines() if r.strip()]
        bad = []
        if revs and not any(self._is_dirty(rel) for rel in OWNED_SOURCES):
            for rev in revs:
                dt = _git("diff-tree", "--no-commit-id", "--name-only", "-r", rev)
                self.assertEqual(dt.returncode, 0, dt.stderr)
                for path in dt.stdout.splitlines():
                    path = path.strip()
                    if not path or path.startswith(".build/") or path == ".build":
                        continue
                    if not any(path == a or path.startswith(a) for a in allowed):
                        bad.append("%s:%s" % (rev[:9], path))
        else:
            # Pre-commit: every dirty lane path must be an allowed lane path.
            # Each status call is scoped to one lane path (never bare).
            for rel in allowed:
                proc = _git(
                    "status", "--porcelain=v1", "--untracked-files=all", "--", rel
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                for line in proc.stdout.splitlines():
                    path = line[3:].strip().strip('"')
                    if not path or path.startswith(".build/") or path == ".build":
                        continue
                    if path not in allowed:
                        bad.append(line)
        self.assertEqual(bad, [], "lane touched files outside its scope: %r" % (bad,))

    def test_no_benchmark_name_or_symbol_special_casing(self):
        for rel in OWNED_SOURCES:
            with open(os.path.join(ROOT, rel), encoding="utf-8") as fh:
                code = _code_without_comments(fh.read()).lower()
            for token in (
                "higher-order-pap",
                "higher_order_pap",
                "higherorderpap",
                "parser-comb",
                "parser_comb",
                "parsercomb",
                "digits-of-e",
                "digits_of_e",
                "digitsofe",
                "nqueens",
                "nofib",
                "criterion",
            ):
                self.assertNotIn(token, code, "%s mentions %s" % (rel, token))


if __name__ == "__main__":
    unittest.main()

