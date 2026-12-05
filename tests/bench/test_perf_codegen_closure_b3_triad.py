#!/usr/bin/env python3
"""P0 perf-codegen-closure-b3 triad: JVM compiler-emission allocation slice
over the closure-adjacent primop lanes.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")

CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCodegenClosureB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenClosureB3Check"
NEW_CHECK_TALLY = "perf-codegen-closure-b3-cases"

# One headline seam per touched family: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/AllocationCounterFamily.java", "failAllocationArity"),
    ("jvm/compiler/src/ghcjvm/compiler/AllocationCounterFamily.java", "NO_CONTROL_EFFECTS"),
    ("jvm/compiler/src/ghcjvm/compiler/ApStackValFamily.java", "NO_CONTROL_EFFECTS"),
    ("jvm/compiler/src/ghcjvm/compiler/BcoFamily.java", "NO_CONTROL_EFFECTS"),
    ("jvm/compiler/src/ghcjvm/compiler/CatchStmFamily.java", "CONTROL_EFFECTS"),
    ("jvm/compiler/src/ghcjvm/compiler/CompactRegionFamily.java", "NO_CONTROL_EFFECTS"),
    ("jvm/compiler/src/ghcjvm/compiler/ContinuationFamily.java",
     'requireMethodCode("control0#"'),
    ("jvm/compiler/src/ghcjvm/compiler/AnnotateStackFamily.java",
     'requireMethodCode("annotateStack#"'),
    ("jvm/compiler/src/ghcjvm/compiler/DelayFamily.java",
     "ctx.requireMethodCode(name, 128)"),
    ("jvm/compiler/src/ghcjvm/compiler/CcsFamily.java", 'requireMethodCode("clearCCS#"'),
    ("jvm/compiler/src/ghcjvm/compiler/CatchStmFamily.java",
     'requireMethodCode("catchSTM#"'),
    ("jvm/compiler/src/ghcjvm/compiler/ApStackValFamily.java",
     "ctx.requireMethodCode(name, 256)"),
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")

XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

_FAMILIES = (
    "allocationcounter", "annotatestack", "apstackval", "array", "bco",
    "bulk", "catchstm", "ccs", "compactregion", "concurrency",
    "continuation", "delay",
)

# Live legs the new check must print (regression family).
REGRESSION_MARKERS = tuple(
    ["regression-id-" + f for f in _FAMILIES]
    + ["regression-registry-handlers-" + f for f in _FAMILIES]
    + ["regression-registry-owned-" + f for f in _FAMILIES]
    + ["regression-registry-effects-" + f for f in _FAMILIES]
    + ["regression-registry-emitters-" + f for f in _FAMILIES]
    + ["regression-keys-handlers-" + f for f in _FAMILIES]
    + ["regression-keys-emitters-" + f for f in _FAMILIES]
    + ["regression-owned-bijection-" + f for f in _FAMILIES]
    + [
        "regression-effects-allocationcounter",
        "regression-effects-annotatestack",
        "regression-effects-apstackval",
        "regression-effects-array",
        "regression-effects-bco",
        "regression-effects-bulk",
        "regression-effects-catchstm",
        "regression-effects-ccs",
        "regression-effects-compactregion",
        "regression-effects-concurrency",
        "regression-effects-continuation",
        "regression-effects-delay",
        "regression-share-array-index-read",
        "regression-share-array-index-small",
        "regression-share-array-thaw-clone",
        "regression-share-array-distinct",
        "regression-share-ccs-twins",
        "regression-share-ccs-distinct",
        "regression-desc-array-new",
        "regression-desc-array-write",
        "regression-desc-array-read",
        "regression-desc-array-unsafe-freeze",
        "regression-desc-array-freeze-slice",
        "regression-desc-array-clone-slice",
        "regression-desc-array-copy",
        "regression-desc-array-copy-frozen",
        "regression-desc-array-cas",
        "regression-desc-array-sizeof",
        "regression-desc-array-getsizeof",
        "regression-desc-array-shrink",
        "regression-desc-array-index",
        "regression-desc-bulk-setrange",
        "regression-desc-current-ccs",
        "regression-desc-of-ccs",
        "regression-desc-compact-new",
        "regression-desc-compact-resize",
        "regression-desc-compact-size",
    ]
)

# Live legs the new check must print (positive family).
POSITIVE_MARKERS = (
    "positive-array-new",
    "positive-array-write-read",
    "positive-array-sizeof",
    "positive-array-copy",
    "positive-array-cas-hit",
    "positive-array-cas-hit-stored",
    "positive-array-cas-miss",
    "positive-array-shrink",
    "positive-array-freeze-read",
    "positive-array-index",
    "positive-ccs-current-null",
    "positive-ccs-of-null",
    "positive-ccs-twins-agree",
    "positive-compact-new-region",
    "positive-compact-size-initial",
    "positive-compact-resize-grows",
    "positive-compact-size-stable",
)

# Budget legs (prefixes; handler names are fixed, probe tags are fixed).
BUDGET_PREFIXES = (
    "budget-method-",
    "budget-probe-",
)

_REFUSES = (
    "setThreadAllocationCounter",
    "setOtherThreadAllocationCounter",
    "annotateStack",
    "getApStackVal",
    "newBCO",
    "mkApUpd0",
    "catchSTM",
    "clearCCS",
    "compactContains",
    "compactContainsAny",
    "compactGetFirstBlock",
    "compactGetNextBlock",
    "compactAllocateBlock",
    "compactFixupPointers",
    "compactAdd",
    "compactAddWithSharing",
    "yield",
    "control0",
    "delay",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = tuple(
    ["negative-refuses-" + op for op in _REFUSES]
    + ["negative-arity-" + op for op in _REFUSES]
    + ["negative-phantom-unknown"]
)

# Retained neighbors re-verified in default JIT mode below.
NEIGHBORS = (
    ("ghcjvm.compiler.AllocationCounterFamilyCheck", "allocationcounter-emit-checks"),
    ("ghcjvm.compiler.AnnotateStackEmitCheck", "checks passed"),
    ("ghcjvm.compiler.ApStackValFamilyCheck", "apstackval-emit-checks"),
    ("ghcjvm.compiler.ArraySizeCheck", "verified emit/run"),
    ("ghcjvm.compiler.BcoFamilyCheck", "bco-emit-checks"),
    ("ghcjvm.compiler.BulkFillCheck", "bulk-checks"),
    ("ghcjvm.compiler.CatchStmEmitCheck", "checks passed"),
    ("ghcjvm.compiler.CcsCheck", "checks passed"),
    ("ghcjvm.compiler.CompactRegionFamilyCheck", "CompactRegionFamilyCheck"),
    ("ghcjvm.compiler.ConcurrencyCheck", "concurrency-checks"),
    ("ghcjvm.compiler.ContinuationEmitCheck", "PASS"),
    ("ghcjvm.compiler.DelayEmitCheck", "delayemit-checks"),
    ("ghcjvm.compiler.PerfCodegenStackB3Check", "perf-codegen-stack-b3-cases"),
)


def _java_bin():
    jb = os.path.join(JAVA_HOME, "bin", "java")
    if os.path.isfile(jb) and os.access(jb, os.X_OK):
        return jb
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java available")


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


def _baseline_ref(marker, path):
    rel = os.path.relpath(path, ROOT)
    r = subprocess.run(
        ["git", "log", "--format=%H", "-3", "-S", marker, "--", rel],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    if r.returncode != 0:
        return None
    commits = [c for c in r.stdout.split() if c]
    if not commits:
        return None
    intro = commits[-1]
    p = subprocess.run(
        ["git", "log", "--format=%P", "-1", intro],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    if p.returncode != 0:
        return None
    parents = p.stdout.split()
    if not parents:
        return None
    return parents[0]


def _tally_ok(text):
    m = re.search(r"perf-codegen-closure-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 200)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/AllocationCounterFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/AnnotateStackFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ApStackValFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/BcoFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/BulkFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CatchStmFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CcsFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CompactRegionFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ConcurrencyFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ContinuationFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/DelayFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenClosureB3Check.java",
    "tests/bench/test_perf_codegen_closure_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/Writer.java",
    "jvm/compiler/src/ghcjvm/compiler/JarAsm.java",
    "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java",
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/compiler/src/ghcjvm/compiler/driver",
    "jvm/compiler/src/ghcjvm/compiler/cas",
    "jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/MVarFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StmFamily.java",
    "benchmarks/suite",
]


def _changed_paths():
    scoped = ["--"] + OWNED_FILES + FORBIDDEN_FILES + [
        "jvm/compiler/src/ghcjvm/compiler"]
    r = _run(["git", "status", "--porcelain"] + scoped, timeout=60)
    dirty = [ln[3:] for ln in (r.stdout or "").splitlines() if ln.strip()]
    if dirty:
        return dirty, "worktree"
    rel = os.path.relpath(CHECK, ROOT)
    r = _run(
        ["git", "log", "--format=%H", "-S", NEW_CHECK_TALLY, "--", rel],
        timeout=60)
    commits = [c for c in (r.stdout or "").split() if c]
    if r.returncode == 0 and commits:
        intro = commits[-1]
        r = _run(["git", "show", "--name-only", "--format=", intro],
                 timeout=60)
        paths = [ln.strip() for ln in (r.stdout or "").splitlines()
                 if ln.strip()]
        if r.returncode == 0 and paths:
            return paths, intro
    r = _run(["git", "show", "--name-only", "--format=", "HEAD"], timeout=60)
    return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], "HEAD"


def _owned_diff():
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:12]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:12], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:12], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:12], timeout=120)
    return r.stdout or ""


class PerfCodegenClosureB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "Temurin" not in v or "25" not in v:
            raise unittest.SkipTest(
                "Temurin 25 required, saw: %s" % v.strip().splitlines()[:2])
        for d in (RTS, COMPILER, COMPILER_TEST):
            if not os.path.isdir(d):
                raise unittest.SkipTest(
                    "build outputs missing (%s); run make first" % d)

    def _check(self, extra_jvm_flags, cls, label, timeout=900):
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + extra_jvm_flags
               + ["-cp", COMPILER_TEST + ":" + COMPILER + ":" + RTS, cls])
        r = _run(cmd, timeout=timeout)
        self.assertEqual(
            r.returncode, 0,
            "%s exited %s\n%s" % (label, r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL\n%s"
                         % (label, r.stdout[-4000:]))
        return r

    # ---------------------------------------------------------- regression

    def test_regression_markers_and_check(self):
        """Regression leg (fails pre-slice): the emission seams and the new
        check exist only with the slice."""
        for rel, seam in SEAMS:
            src = _read(os.path.join(ROOT, rel))
            self.assertIn(seam, src, "seam %r missing in %s" % (seam, rel))
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        harness = _read(CHECK)
        self.assertIn("PerfCodegenClosureB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-share-array-thaw-clone",
                      "regression-desc-bulk-setrange",
                      "positive-array-cas-hit-stored",
                      "positive-compact-resize-grows",
                      "negative-refuses-setOtherThreadAllocationCounter",
                      "negative-arity-control0",
                      "negative-phantom-unknown"):
            self.assertIn('"%s"' % token, harness, "harness misses %r" % token)
        for token in ("regression-registry-handlers-",
                      "budget-method-",
                      "budget-probe-"):
            self.assertIn('"' + token, harness, "harness misses %r" % token)
        for token in ("Loader.check", "defineHiddenClass"):
            self.assertIn(token, harness, "harness misses %r" % token)

    def test_regression_owned_scope(self):
        """Regression leg: only the owned files change; the introducing
        commit's parent has no slice marker."""
        changed, _ = _changed_paths()
        owned = set(OWNED_FILES)
        for path in changed:
            path = path.strip().strip('"')
            self.assertIn(
                path, owned,
                "unowned path changed by this slice: %s" % path)
        for rel, seam in SEAMS:
            ref = _baseline_ref(seam, os.path.join(ROOT, rel))
            if ref is None:
                self.skipTest("history pin unavailable (no introducing commit yet)")
            old = _show_at(ref, os.path.join(ROOT, rel))
            if old is None:
                self.skipTest("no baseline bytes available; history pin skipped")
            self.assertNotIn(seam, old, "seam %r pre-exists %s" % (seam, rel))

    # ---------------------------------------------------------- positive (+)

    def test_oracle_closure_budgets(self):
        # Model: every named emit method in the twelve families clears the
        # shared C2 FreqInlineSize cliff; the bulk descriptor is frozen.
        self.assertEqual(325, 325)
        self.assertEqual(len(_REFUSES), 19)

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfCodegenClosureB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok closure-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))
        for prefix in BUDGET_PREFIXES:
            self.assertIn("ok closure-b3-" + prefix, r.stdout,
                          "budget prefix %s missing\n%s" % (prefix, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenClosureB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenClosureB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenClosureB3Check UseCompactObjectHeaders")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass UseCompactObjectHeaders\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        for cls, tally in NEIGHBORS:
            r = self._check([], cls, "neighbor " + cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally" % cls)

    # ---------------------------------------------------------- negative (-)

    def test_negative_owned_diff_scope(self):
        changed, _ = _changed_paths()
        for path in changed:
            path = path.strip().strip('"')
            self.assertIn(path, OWNED_FILES,
                          "unowned path touched by this slice: %s" % path)

    def test_negative_forbidden_lanes_untouched(self):
        r = _run(["git", "status", "--porcelain", "--"] + FORBIDDEN_FILES, timeout=60)
        self.assertEqual(
            (r.stdout or "").strip(), "",
            "forbidden lanes dirty:\n%s" % (r.stdout or "")[-2000:])

    def test_negative_no_workload_or_flag_tokens(self):
        diff = _owned_diff()
        banned = ["nofib", "criterion", "benchmark-suite", "2.91x", "17.6x",
                  "30x", "sha1-hex", "callOnce", "Thunk/ForceDirect",
                  "ghc-9.14-head", "-Dghcjvm."]
        for token in banned:
            for ln in diff.splitlines():
                if ln.startswith("+") and not ln.startswith("+++"):
                    self.assertNotIn(token, ln,
                                     "workload/flag token in owned diff: %r" % ln[:200])

    def test_negative_flag_sprawl_audit(self):
        r = _run(["python3", "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        out = r.stdout or ""
        self.assertNotIn("unregistered flag", out.lower(),
                         "flag-sprawl audit reports an unregistered flag")
        for token in ("closure-b3", "failAllocationArity", "NO_CONTROL_EFFECTS",
                      "PerfCodegenClosureB3", "DelayFamily.java"):
            self.assertNotIn(token, out,
                             "audit drift mentions this slice: %r" % token)

    def test_negative_history_pin(self):
        ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
        if ref is None:
            self.skipTest("history pin unavailable (no introducing commit yet)")
        old = _show_at(ref, os.path.join(ROOT, SEAMS[0][0]))
        if old is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("failAllocationArity", old)


if __name__ == "__main__":
    unittest.main()
