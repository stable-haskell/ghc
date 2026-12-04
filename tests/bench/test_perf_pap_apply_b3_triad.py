"""B3 higher-order closure application and PAP/Fun saturation triad.

Covers the C2/Graal cold-path-outlining slice in
``jvm/rts/src/ghcjvm/rts/Apply.java``,
``jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java``,
``jvm/rts/src/ghcjvm/rts/ApplyFrame.java`` and
``jvm/rts/src/ghcjvm/rts/ApStack.java`` (plus the new
``PerfPapApplyB3Check``), targeting the ``higher-order-pap``,
``parser-comb``, ``digits-of-e`` and ``nqueens`` shapes.

INV-QUAL-007 triad mapping:

* regression: the new cold helpers are absent pre-fix and present
  post-fix; pre-fix hot methods keep the cold arms inline (so the
  ``b3-refl-*`` / ``b3-code-*`` legs fail first and pass after).
  A pre/post overlay compile measures the paired bytecode-size A/B
  (``directVoid`` 497 B -> 218 B, ``tryDirectVoid`` 368 B -> 251 B,
  ``directThunk*`` 702-813 B -> 151-156 B, ``foldDrained`` 413 B -> 200 B,
  lane readers/twins shrink) against the 325 B C2 ``FreqInlineSize``
  budget.
* positive (+): exact 1..6 argument chains over word, reference and
  mixed lanes (including double/float bit patterns carried on the word
  lane); over-saturated frame protocol; under-saturated thunk-returning
  PAPs (1-hop and chained indirections, slow-path oracle parity);
  ``k = 2..4`` drain combines through the split ``foldDrained`` path;
  paired A/B equivalence across the ``Apply``, ``Closure`` and PIC fast
  entries plus a bounded A/B timing comparison on all three single lanes
  (``b3-timing-sat``/``-ref``/``-void``), each re-run under default C2,
  ``-XX:TieredStopAtLevel=1``, ``-XX:+UseCompactObjectHeaders`` and
  ``-Xint``; a ``b3-fast-single-pass`` structural leg pins the shared
  ``*Known`` probe shape; zero heap allocation on every saturated/exact
  apply step; and the retained neighbor battery
  (``RtsDispatcherInfoApplyOptTriadCheck``,
  ``Wave16PapDirectAndCombinatorCloneCheck``,
  ``Wave20PapCoalesceAndCombinatorWidenCheck``,
  ``PerfHigherOrderPapB2Check``) stays green.
* negative (-): null closures/frames, arity mismatch (oversaturated
  extension refused), truncated/corrupt stack frames (the drain walk
  stops fail-closed), illegal underflow (reserve exhaustion and
  ``popFrame`` underflow fault instead of smashing the stack, never
  ``StackOverflowError``), double-enter and malformed resume snaps, and
  direct-entry guard mismatches declining to the exact slow path.
"""

import os
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

CHECK = "ghcjvm.rts.PerfPapApplyB3Check"
TRIAD_TALLY = "ok perf-pap-apply-b3-triad (102 checks)"

B3_MARKER = "Note [B3 Cold-Path Outlining for C2/Graal]"

OWNED_SOURCES = [
    "jvm/rts/src/ghcjvm/rts/Apply.java",
    "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java",
    "jvm/rts/src/ghcjvm/rts/ApplyFrame.java",
    "jvm/rts/src/ghcjvm/rts/ApStack.java",
]
OWNED_CHECK = "jvm/rts/test/ghcjvm/rts/PerfPapApplyB3Check.java"

REFL_LEGS = [
    "ok b3-refl-wordAtSlow",
    "ok b3-refl-refAtSlow",
    "ok b3-refl-copyWordsIntoSlow",
    "ok b3-refl-copyRefsIntoSlow",
    "ok b3-refl-storeDrainedWords",
    "ok b3-refl-storeDrainedRefs",
    "ok b3-refl-drainedSuffixReps",
    "ok b3-refl-recheckDirectThunk",
    "ok b3-refl-tryDirectVoidWords",
    "ok b3-refl-tryDirectVoidRefs",
    "ok b3-refl-tryDirectVoidMixed",
    "ok b3-refl-directVoidWords",
    "ok b3-refl-directVoidRefs",
    "ok b3-refl-directVoidMixed",
    "ok b3-refl-directRefCaptured",
    "ok b3-refl-directWordCaptured",
    "ok b3-refl-directRVCaptured",
    "ok b3-refl-directWVCaptured",
    "ok b3-refl-forceDirectThunkRef",
    "ok b3-refl-forceDirectThunkWord",
    "ok b3-refl-forceDirectThunkVoid",
]

CODE_LEGS = [
    "ok b3-code-apply-entry-budget",
    "ok b3-code-apply-drain-budget",
    "ok b3-code-apply-readers-budget",
    "ok b3-code-apply-probes-budget",
    "ok b3-code-bootstrap-tests-budget",
    "ok b3-code-bootstrap-fast-budget",
    "ok b3-code-bootstrap-try-budget",
    "ok b3-code-bootstrap-direct-budget",
    "ok b3-code-bootstrap-tails-budget",
    "ok b3-code-frame-budget",
    "ok b3-code-apstack-budget",
    "ok b3-code-calldirect-budget",
    "ok b3-code-wordat-outlined",
    "ok b3-code-refat-outlined",
    "ok b3-code-copy-outlined",
    "ok b3-code-direct-recheck-outlined",
    "ok b3-code-direct-split",
    "ok b3-code-tryvoid-first",
    "ok b3-code-drain-split",
    "ok b3-code-thunk-split",
    "ok b3-fast-single-pass",
]

POSITIVE_LEGS = [
    "ok b3-chain-6w",
    "ok b3-chain-6r",
    "ok b3-chain-mixed-3w3r",
    "ok b3-chain-closure",
    "ok b3-chain-bootstrap",
    "ok b3-over-2ww",
    "ok b3-over-2rr",
    "ok b3-over-rv",
    "ok b3-under-thunk-1hop",
    "ok b3-under-thunk-slow",
    "ok b3-under-thunk-2hop",
    "ok b3-under-combine-k2",
    "ok b3-under-combine-k3",
    "ok b3-carrier-double-bits",
    "ok b3-carrier-float-bits",
    "ok b3-carrier-2wr",
    "ok b3-carrier-2rw",
    "ok b3-carrier-wv",
    "ok b3-carrier-rv",
    "ok b3-alloc-sat-word",
    "ok b3-alloc-sat-ref",
    "ok b3-alloc-sat-void",
    "ok b3-alloc-sat-rr",
    "ok b3-alloc-sat-ww",
    "ok b3-ab-apply-vs-closure",
    "ok b3-ab-bootstrap-vs-apply",
    "ok b3-ab-direct-words",
    "ok b3-ab-direct-mixed",
    "ok b3-ab-direct-captured",
    "ok b3-timing-sat",
    "ok b3-timing-sat-ref",
    "ok b3-timing-sat-void",
    "ok b3-timing-sat-void-stability",
    "ok b3-ab-direct-void-probe",
    "ok b3-frame-word",
    "ok b3-frame-ref",
    "ok b3-frame-void",
    "ok b3-frame-void-abi",
    "ok b3-apstack-restore",
    "ok b3-apstack-double-enter",
    "ok b3-apstack-resume-not-top",
    "ok b3-apstack-null-info",
]

NEGATIVE_LEGS = [
    "ok b3-neg-null-word",
    "ok b3-neg-null-ref",
    "ok b3-neg-null-void",
    "ok b3-neg-null-rr",
    "ok b3-neg-null-rw",
    "ok b3-neg-null-wr",
    "ok b3-neg-null-ww",
    "ok b3-neg-null-frame",
    "ok b3-neg-arity-mismatch",
    "ok b3-neg-truncated-frame",
    "ok b3-neg-corrupt-frame",
    "ok b3-neg-underflow",
    "ok b3-neg-popframe-null",
    "ok b3-neg-formal0",
    "ok b3-neg-overflow-word",
    "ok b3-neg-direct-fun-mismatch",
    "ok b3-neg-direct-arity-mismatch",
    "ok b3-neg-direct-void-decline",
]

# Methods the size A/B compares pre-fix against post-fix. The first ten
# exceeded the 325 B budget before the slice; the lane readers shrink too.
SIZE_AB_METHODS = [
    "directVoid",
    "directWord",
    "directRef",
    "directWV",
    "directRV",
    "tryDirectVoid",
    "directThunkVoid",
    "directThunkWord",
    "directThunkRef",
    "foldDrained",
    "wordAt",
    "refAt",
    "copyWordsInto",
    "copyRefsInto",
]

INLINE_BUDGET = 325

RETAINED_MAINS = [
    "ghcjvm.rts.RtsDispatcherInfoApplyOptTriadCheck",
    "ghcjvm.rts.Wave16PapDirectAndCombinatorCloneCheck",
    "ghcjvm.rts.Wave20PapCoalesceAndCombinatorWidenCheck",
    "ghcjvm.rts.PerfHigherOrderPapB2Check",
    "ghcjvm.rts.PapSaturatedEnterDevirtCheck",
    "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
    "ghcjvm.rts.Wave10PapApplyCheck",
    "ghcjvm.rts.RtsPapApplyAuditTriadCheck",
]

# Run in default mode only, mirroring the B2 lane: SelfCheck covers the
# whole test tree (noise-sensitive under fastRuntime) and Wave9 pins the
# default-mode indirection slow path.
DEFAULT_ONLY_MAINS = [
    "ghcjvm.rts.SelfCheck",
    "ghcjvm.rts.Wave9ApplyCheck",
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
        cls._tmp = tempfile.mkdtemp(prefix="b3-triad-")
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
        proc = _git("status", "--short", "--", rel)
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
        for rel in OWNED_SOURCES:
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
        for rel in OWNED_SOURCES:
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
        pre = {}
        for cls_name in ("Apply", "ApplyBootstrap"):
            pre.update(
                _code_size_map(
                    os.path.join(cls.overlay, "ghcjvm", "rts", cls_name + ".class")
                )
            )
        post = {}
        for cls_name in ("Apply", "ApplyBootstrap"):
            post.update(
                _code_size_map(
                    os.path.join(cls.classes, "ghcjvm", "rts", cls_name + ".class")
                )
            )
        return pre, post

    def test_positive_triad_check(self):
        for props in ([], ["-Dghcjvm.fastRuntime=true"]):
            label = "b3-check%s" % ("-fast" if props else "-default")
            proc = self._java(CHECK, props)
            self._check_output(
                proc, REFL_LEGS + CODE_LEGS + POSITIVE_LEGS + NEGATIVE_LEGS,
                TRIAD_TALLY, label,
            )

    # B3Sat tier matrix (INV-TEST-003 guard): b3-timing-sat and its ref/void
    # twins must stay green under every HotSpot tier, not just default C2.
    # The paired ratio binds everywhere (the interpreter only vacates the
    # absolute ceiling); a real fast-path blowup fails these legs.
    TIER_MATRIX = [
        ("c1", ["-XX:TieredStopAtLevel=1"]),
        ("compact", ["-XX:+UseCompactObjectHeaders"]),
        ("c1-compact", ["-XX:TieredStopAtLevel=1", "-XX:+UseCompactObjectHeaders"]),
        ("xint", ["-Xint"]),
    ]

    def test_positive_tier_matrix(self):
        legs = REFL_LEGS + CODE_LEGS + POSITIVE_LEGS + NEGATIVE_LEGS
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
        apply_pre = sources["jvm/rts/src/ghcjvm/rts/Apply.java"]
        bootstrap_pre = sources["jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java"]
        for helper in (
            "wordAtSlow",
            "refAtSlow",
            "copyWordsIntoSlow",
            "copyRefsIntoSlow",
            "storeDrainedWords",
            "storeDrainedRefs",
            "drainedSuffixReps",
        ):
            self.assertNotIn(helper, apply_pre, label + " already has " + helper)
        for helper in (
            "recheckDirectThunk",
            "tryDirectVoidWords",
            "tryDirectVoidRefs",
            "directVoidWords",
            "directVoidRefs",
            "directVoidMixed",
            "directRefCaptured",
            "directWordCaptured",
            "directRVCaptured",
            "directWVCaptured",
            "forceDirectThunkRef",
            "forceDirectThunkWord",
            "forceDirectThunkVoid",
        ):
            self.assertNotIn(helper, bootstrap_pre, label + " already has " + helper)
        self.assertIn(
            "case Pap.TAG_N -> ((Pap.N) pap).words[index];",
            apply_pre,
            label + " lacks the inline N word arm",
        )
        self.assertIn(
            "case Pap.TAG_N -> ((Pap.N) pap).refs[index];",
            apply_pre,
            label + " lacks the inline N ref arm",
        )
        self.assertIn(
            "nw[wi++] = w0;", apply_pre, label + " lacks the inline drain fills"
        )
        self.assertIn(
            "if (Apply.resolveIndirectionPap(f, t, 0, 1) != p) {",
            bootstrap_pre,
            label + " lacks the inline torn-read recheck",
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
        allowed = [
            "jvm/rts/src/ghcjvm/rts/Apply.java",
            "jvm/rts/src/ghcjvm/rts/ApplyBootstrap.java",
            "jvm/rts/src/ghcjvm/rts/ApplyFrame.java",
            "jvm/rts/src/ghcjvm/rts/ApStack.java",
            "jvm/rts/test/",
            "tests/bench/test_perf_pap_apply_b3_triad.py",
            "docs/reports/flag-sprawl-registry.json",
            "docs/reports/FLAG-SPRAWL-AUDIT.md",
        ]
        revs_proc = _git("log", "--format=%H", "--grep=^perf(pap-apply-b3")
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
                        bad.append(f"{rev[:9]}:{path}")
        else:
            proc = _git("status", "--short", "--untracked-files=all", "--", ".")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            for line in proc.stdout.splitlines():
                path = line[3:].strip().strip('"')
                if not path or path.startswith(".build/") or path == ".build":
                    continue
                if not any(path == a or path.startswith(a) for a in allowed):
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
                "perf-dash",
                "perf_dash",
                "perfhistory",
                "benchmark",
            ):
                self.assertNotIn(
                    token, code, "%s mentions benchmark token %r" % (rel, token)
                )

    def test_no_new_flags(self):
        for rel in OWNED_SOURCES:
            with open(os.path.join(ROOT, rel), encoding="utf-8") as fh:
                code = fh.read()
            probe = "ghcjvm." + "b3"
            self.assertNotIn(probe, code, "%s introduces a lane flag" % rel)

    def test_flag_sprawl_audit_counts_synced(self):
        proc = _run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=ROOT,
            timeout=600,
        )
        out = (proc.stdout or "") + (proc.stderr or "")
        drift = [ln for ln in out.splitlines() if "drift" in ln]
        mine = [
            ln
            for ln in drift
            if ("ghcjvm.allowUserFfi" in ln or "ghcjvm.fastRuntime" in ln)
            and "test_refs" in ln
        ]
        self.assertEqual(
            mine,
            [],
            "B3 test_refs out of sync (sync docs/reports/flag-sprawl-registry.json):\n"
            + "\n".join(mine),
        )
        print("b3-flag-audit: %d pre-existing drift line(s) outside this lane" % len(drift))


if __name__ == "__main__":
    unittest.main()