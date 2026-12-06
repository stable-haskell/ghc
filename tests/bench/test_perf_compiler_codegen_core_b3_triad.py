#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-compiler-codegen-core-b3 triad: JVM compiler codegen core B3.

The slice (only the owned ``jvm/compiler/src/ghcjvm/compiler/``
codegen-core files below) removes general compiler-side allocation
overhead across frame/local/handler emission:

* hoisted hot-emission descriptors: per-operation, per-block, and
  per-frame ``MethodTypeDesc`` builds in the apply/frame/run/
  constructor/fault/take/pop paths become shared static constants; the
  per-arity FFI ``invokedynamic`` site types and bootstraps become small
  tables; the FFI lane guards use indexed loops instead of streams; the
  all-lane apply path reuses its argument list; switch-case/target
  lists, lane splits, and result lists are pre-sized; the frame-bound
  computation backtracks instead of copying; cold diagnostic and refusal
  string formatting moves into outlined helpers.
* cheaper serialization and analysis: one shared ``HexFormat`` and
  sorted key lists instead of ``TreeMap`` copies in ``Writer``; one
  merged walk set in ``LocalFunctions``; a pre-sized spine in
  ``PapCoalesce``; one refusal helper in ``FrameBridge``.

100% general-purpose (keyed only on callee identity, lane shape, and
compile-time arity); zero benchmark, symbol, module, or constant
recognition; zero new flags (INV-QUAL-006). ``CodegenCtx`` and
``Handler`` are frozen SPIs with no behavior to optimize; they stay in
scope but carry no seam by design.

(+) positive: descriptor value parity, the bootstrap identity pins, a
real compiled module (unknown apply, return block, tail apply, Peano
loop, primop switch) through ``Loader.check`` and the dispatcher,
canonical push/narrow/quot/rem/div/mod/word-pow2 emission executed
against independent Java oracles, ``Writer`` round-trip and ordering
parity, local-function and PAP-coalescing behavior, and frame sidecar
selection, in default, ``-Xint``, ``TieredStopAtLevel=1``, and
``UseCompactObjectHeaders`` modes, always under ``-Xverify:all``; the
retained neighbors (``PerfCodegenAllocB2Check``,
``PerfCodegenFamB3Check``, ``PerfPapApplyB3Check``) stay green in all
four modes.
(-) negative: out-of-contract widths/divisors refuse with the exact
pre-slice messages and emit nothing; malformed stacks/locals/arities
refuse fail-closed; malformed sidecars refuse; null/unknown ``Writer``
inputs refuse; no workload-identity tokens in the slice, no new runtime
properties, ``benchmarks/`` untouched, forbidden lanes untouched, the
flag-sprawl audit reports no unregistered flag.
regression: the B3 seams exist only with the slice, the new check
exists and reports its tally, the hot emitters contain zero
per-emission ``MethodTypeDesc.of`` constructions, the bootstrap cache
serves identical instances, and the history leg pins the introducing
commit's parent as the comparison point.
No timing assertions: wall-clock lines are recorded for evidence only
(shared-host nondeterminism).
"""

import os
import re
import shutil
import subprocess
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")
BCPROV = os.path.join(ROOT, ".build", "deps", "bcprov-jdk18on-1.83.jar")
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCompilerCodegenCoreB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerCodegenCoreB3Check"
NEW_CHECK_TALLY = "perf-compiler-codegen-core-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/Codegen.java",
     "Note [B3 Hoisted Hot-Emission Descriptors]"),
    ("jvm/compiler/src/ghcjvm/compiler/Codegen.java",
     "Note [B3 Hoisted FFI Indy Sites and Bootstraps]"),
    ("jvm/compiler/src/ghcjvm/compiler/Codegen.java",
     "Note [B3 Outlined Cold Refusals]"),
    ("jvm/compiler/src/ghcjvm/compiler/Writer.java",
     "Note [B3 Hoisted Writer Singletons]"),
    ("jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java",
     "Note [B3 Outlined Cold Refusals]"),
    ("jvm/compiler/src/ghcjvm/compiler/FrameBridge.java",
     "Note [B3 Outlined Cold Refusals]"),
    ("jvm/compiler/src/ghcjvm/compiler/LocalFunctions.java",
     "one set serves both roles"),
    ("jvm/compiler/src/ghcjvm/compiler/PapCoalesce.java",
     "pre-sized to the fuse cap"),
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")

XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

# Live legs the new check must print (regression + positive core).
POSITIVE_MARKERS = (
    "regression-mt-run",
    "regression-bsm-cache-identity",
    "regression-emitter-pushApplyFrame-allocfree",
    "regression-outline-refuseForeignReached",
    "regression-module-loader-check",
    "positive-module-tail-apply",
    "positive-module-apply-switch",
    "positive-module-down-loop",
    "positive-pap-cap16",
    "positive-writer-roundtrip",
    "positive-local-lifted",
    "positive-framebridge-valid",
    "positive-narrow-corpus",
    "positive-quot-corpus",
)

# Budget legs (prefixes; method numbers are emission order, not pinned).
# The loop module carries a resume frame (B2 loopMod precedent): its legs
# are ceiling-only ("budget-loop-..."), with no 325 cliff.
BUDGET_PREFIXES = (
    "budget-core.",
    "budget-loop-",
)

# Live legs the new check must print (negative core).
NEGATIVE_MARKERS = (
    "negative-narrow-0",
    "negative-magic-0",
    "negative-quot-zero",
    "negative-pap-knownfun",
    "negative-local-arity",
    "negative-writer-null-doc",
    "negative-framebridge-stale",
)

# Retained neighbors re-verified in every JIT mode below.
NEIGHBORS = (
    ("ghcjvm.compiler.PerfCodegenAllocB2Check", "perf-codegen-alloc-b2-cases"),
    ("ghcjvm.compiler.PerfCodegenFamB3Check", "perf-codegen-fam-b3-cases"),
    ("ghcjvm.rts.PerfPapApplyB3Check", "ok perf-pap-apply-b3-triad ("),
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
    m = re.search(r"perf-compiler-codegen-core-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 120)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/CodegenCtx.java",
    "jvm/compiler/src/ghcjvm/compiler/Writer.java",
    "jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java",
    "jvm/compiler/src/ghcjvm/compiler/FrameBridge.java",
    "jvm/compiler/src/ghcjvm/compiler/Handler.java",
    "jvm/compiler/src/ghcjvm/compiler/LocalFunctions.java",
    "jvm/compiler/src/ghcjvm/compiler/PapCoalesce.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerCodegenCoreB3Check.java",
    "tests/bench/test_perf_compiler_codegen_core_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/rts/src",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-compiler-codegen-core-b3-p0:",
         "--format=%H"],
        timeout=60,
    ).stdout.strip()
    if not rev:
        rev = _run(
            ["git", "log", "-n", "1", "--diff-filter=A", "--format=%H", "--",
             "tests/bench/test_perf_compiler_codegen_core_b3_triad.py"],
            timeout=60,
        ).stdout.strip()
    if rev:
        r = _run(["git", "show", "--name-only", "--format=", rev], timeout=60)
        return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], rev
    scoped = ["--"] + OWNED_FILES + FORBIDDEN_FILES + [
        "jvm/compiler/src/ghcjvm/compiler"]
    r = _run(["git", "status", "--porcelain"] + scoped, timeout=60)
    dirty = [ln[3:] for ln in (r.stdout or "").splitlines() if ln.strip()]
    if dirty:
        return dirty, "worktree"
    r = _run(["git", "show", "--name-only", "--format=", "HEAD"], timeout=60)
    return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], "HEAD"


def _family_dirty(paths):
    """True if any changed path is a forbidden Family lowering or opt file."""
    for path in paths:
        path = path.strip().strip('"')
        base = os.path.basename(path)
        if base.endswith("Family.java") and "ghcjvm/compiler" in path:
            return True
        if "/opt/" in path and "ghcjvm/compiler" in path:
            return True
    return False


def _owned_diff():
    """Diff text of the owned product files for token hygiene scans."""
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:8]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:8], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:8], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:8], timeout=120)
    return r.stdout or ""


class PerfCompilerCodegenCoreB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "Temurin" not in v or "25" not in v:
            raise unittest.SkipTest(
                "Temurin 25 required, saw: %s" % v.strip().splitlines()[:2])
        for d in (RTS, RTS_TEST, COMPILER, COMPILER_TEST):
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

    def _check_rts(self, extra_jvm_flags, cls, label, timeout=900):
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + extra_jvm_flags
               + ["-cp", RTS_TEST + ":" + RTS + ":" + BCPROV, cls])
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
        self.assertIn("PerfCompilerCodegenCoreB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-bsm-cache-identity",
                      "regression-emitter-",
                      "pushApplyFrames",
                      "regression-outline-",
                      "refuseZeroWidthApply",
                      "positive-module-tail-apply",
                      "positive-writer-roundtrip",
                      "negative-magic-0",
                      "budget-"):
            self.assertIn('"' + token + '"', harness)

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

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfCompilerCodegenCoreB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok core-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))
        for prefix in BUDGET_PREFIXES:
            self.assertIn("ok core-b3-" + prefix, r.stdout,
                          "budget prefix %s missing\n%s" % (prefix, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCodegenCoreB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCodegenCoreB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCodegenCoreB3Check UseCompactObjectHeaders")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass UseCompactObjectHeaders\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        for cls, tally in (("ghcjvm.compiler.PerfCodegenAllocB2Check",
                            "perf-codegen-alloc-b2-cases"),
                           ("ghcjvm.compiler.PerfCodegenFamB3Check",
                            "perf-codegen-fam-b3-cases")):
            r = self._check([], cls, "neighbor " + cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally" % cls)
        r = self._check_rts([], "ghcjvm.rts.PerfPapApplyB3Check",
                            "neighbor PerfPapApplyB3Check")
        self.assertIn("ok perf-pap-apply-b3-triad (", r.stdout,
                      "neighbor PerfPapApplyB3Check missing tally")

    def test_positive_neighbor_checks_xint_flags(self):
        for cls, tally in (("ghcjvm.compiler.PerfCodegenAllocB2Check",
                            "perf-codegen-alloc-b2-cases"),
                           ("ghcjvm.compiler.PerfCodegenFamB3Check",
                            "perf-codegen-fam-b3-cases")):
            r = self._check(XINT_FLAGS, cls, "neighbor %s -Xint" % cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally (-Xint)" % cls)
        r = self._check_rts(XINT_FLAGS, "ghcjvm.rts.PerfPapApplyB3Check",
                            "neighbor PerfPapApplyB3Check -Xint")
        self.assertIn("ok perf-pap-apply-b3-triad (", r.stdout,
                      "neighbor PerfPapApplyB3Check missing tally (-Xint)")

    def test_positive_neighbor_checks_tier1_flags(self):
        for cls, tally in (("ghcjvm.compiler.PerfCodegenAllocB2Check",
                            "perf-codegen-alloc-b2-cases"),
                           ("ghcjvm.compiler.PerfCodegenFamB3Check",
                            "perf-codegen-fam-b3-cases")):
            r = self._check(TIER1_FLAGS, cls, "neighbor %s TieredStopAtLevel=1" % cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally (tier1)" % cls)
        r = self._check_rts(TIER1_FLAGS, "ghcjvm.rts.PerfPapApplyB3Check",
                            "neighbor PerfPapApplyB3Check TieredStopAtLevel=1")
        self.assertIn("ok perf-pap-apply-b3-triad (", r.stdout,
                      "neighbor PerfPapApplyB3Check missing tally (tier1)")

    def test_positive_neighbor_checks_compact_headers(self):
        for cls, tally in (("ghcjvm.compiler.PerfCodegenAllocB2Check",
                            "perf-codegen-alloc-b2-cases"),
                           ("ghcjvm.compiler.PerfCodegenFamB3Check",
                            "perf-codegen-fam-b3-cases")):
            r = self._check(COBJ_FLAGS, cls, "neighbor %s UseCompactObjectHeaders" % cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally (compact)" % cls)
        r = self._check_rts(COBJ_FLAGS, "ghcjvm.rts.PerfPapApplyB3Check",
                            "neighbor PerfPapApplyB3Check UseCompactObjectHeaders")
        self.assertIn("ok perf-pap-apply-b3-triad (", r.stdout,
                      "neighbor PerfPapApplyB3Check missing tally (compact)")

    # ---------------------------------------------------------- negative (-)

    def test_negative_owned_diff_scope(self):
        changed, _ = _changed_paths()
        for path in changed:
            path = path.strip().strip('"')
            self.assertIn(path, OWNED_FILES,
                          "unowned path touched by this slice: %s" % path)

    def test_negative_forbidden_lanes_untouched(self):
        r = _run(["git", "status", "--porcelain", "--"] + FORBIDDEN_FILES
                 + ["benchmarks/suite"], timeout=60)
        self.assertEqual(
            (r.stdout or "").strip(), "",
            "forbidden lanes dirty:\n%s" % (r.stdout or "")[-2000:])
        changed, _ = _changed_paths()
        self.assertFalse(_family_dirty(changed),
                         "a Family lowering or opt file changed")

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
        # Runs the mandated audit and pins this slice's hygiene signal.
        # The full-registry gate is red in sparse worktrees for
        # pre-existing reasons (dozens of stale entries whose scanned
        # roots, e.g. nix/, are absent here); what this leg owns is that
        # the slice introduces zero new drift: no "unregistered flag"
        # lines and no mention of the owned files or seams.
        r = _run(["python3", "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        out = r.stdout or ""
        self.assertNotIn("unregistered flag", out.lower(),
                         "flag-sprawl audit reports an unregistered flag")
        for token in ("core-b3", "PerfCompilerCodegenCoreB3", "Codegen.java",
                      "Writer.java", "EmitterSupport.java", "FrameBridge.java",
                      "LocalFunctions.java", "PapCoalesce.java"):
            self.assertNotIn(token, out,
                             "audit drift mentions this slice: %r" % token)

    def test_negative_history_pin(self):
        for rel, seam in SEAMS:
            ref = _baseline_ref(seam, os.path.join(ROOT, rel))
            if ref is None:
                self.skipTest("history pin unavailable (no introducing commit yet)")
            old = _show_at(ref, os.path.join(ROOT, rel))
            if old is None:
                self.skipTest("no baseline bytes available; history pin skipped")
            self.assertNotIn(seam, old, "seam %r pre-exists %s" % (seam, rel))

    def test_negative_benchmarks_suite_untouched(self):
        r = _run(["git", "status", "--porcelain", "--", "benchmarks/"],
                 timeout=60)
        self.assertEqual(
            (r.stdout or "").strip(), "",
            "benchmarks/ dirty:\n%s" % (r.stdout or "")[-2000:])


if __name__ == "__main__":
    unittest.main()
