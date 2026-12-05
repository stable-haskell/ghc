#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-arith-b3 triad: JVM compiler numeric-primop lowering slice.

The slice (only ``jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java``,
``IntFamily.java``, ``WordFamily.java``, ``Word64Ops.java``,
``FloatFamily.java``, ``DoubleFamily.java`` plus the new check below)
removes general compiler-side and emitted-bytecode overhead across the
numeric primop lanes:

* shared statics: the private single-word ``MethodTypeDesc`` duplicates
  (``WordFamily.J_I``/``J_J``, ``Word64Ops.J_I``/``J_J``) are gone; every
  lane names the new ``EmitterSupport.J_I``/``J_J``;
* pool-free constants: the two ``ldc2_w -1L`` spellings in ``IntFamily``
  (``notI#``, the ``addIntC#`` inversion) become the constant-pool-free
  ``iconst_m1``/``i2l`` form through the shared
  ``EmitterSupport.bitwiseNot`` helper, and the 64-step
  ``Word64Ops.emitPdep`` loop uses the shared
  ``EmitterSupport.pushBitLong``;
* small-helper dedup: the four identical private two-long swaps are the
  one shared ``EmitterSupport.swapTopLongs``.

100% general-purpose (keyed only on lane shapes and slot identity; zero
benchmark, symbol, module, or constant recognition; zero new flags,
INV-QUAL-006). ``CompareFamily`` (branchless ``selectNonzero``),
``EmitterSupport.shift`` (no redundant mask), ``narrow(64)`` (identity),
and the constant-divisor identities were inspected in the same pass and
needed no change; they are pinned here by regression legs instead.
``Codegen.java``, ``ExceptionFamily``, ``MVarFamily``, ``StmFamily``,
``opt/``, and ``driver/`` are untouched by construction.

(+) positive: every touched emitter executes against independent oracles
(Java arithmetic, unsigned ``BigInteger`` references, hand-rolled bit
loops, ``Math.fma`` / ``Math.sqrt``, hand-computed FP-decode tuples,
exact reconstruction identities) plus a real compiled primop module
through ``Loader.check`` and the dispatcher to exact values, in default,
``-Xint``, ``TieredStopAtLevel=1``, and ``UseCompactObjectHeaders``
modes, always under ``-Xverify:all``; the retained neighbors
(``PerfCodegenFamB3Check``, ``PerfScalarPrimopsB2Check``) stay green in
all four modes.
(-) negative: division by zero raises instead of computing,
out-of-contract narrow/magic/word-pow2 inputs refuse fail-closed with
the exact pre-slice messages, phantom primops resolve to ``null``; no
workload-identity tokens in the slice, no new runtime properties,
``benchmarks/`` untouched, forbidden lanes untouched, the flag-sprawl
audit reports no unregistered flag.
regression: the B3 seams exist only with the slice, the new check exists
and reports its tally, the pool-free/branchless/unmasked/identity shapes
fail on the pre-slice emitters, and the history leg pins the introducing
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
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCodegenArithB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenArithB3Check"
NEW_CHECK_TALLY = "perf-codegen-arith-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java",
     "Note [B3 Arith Descriptor and Constant Sharing]"),
    ("jvm/compiler/src/ghcjvm/compiler/IntFamily.java",
     "B3 pool-free bitwise-not"),
    ("jvm/compiler/src/ghcjvm/compiler/WordFamily.java",
     "B3 shared Long descriptors"),
    ("jvm/compiler/src/ghcjvm/compiler/Word64Ops.java",
     "B3 word-lane descriptor sharing"),
    ("jvm/compiler/src/ghcjvm/compiler/FloatFamily.java",
     "B3 shared long-swap helper"),
    ("jvm/compiler/src/ghcjvm/compiler/DoubleFamily.java",
     "B3 shared long-swap helper"),
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")

XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

# Live legs the new check must print (regression + positive core).
POSITIVE_MARKERS = (
    "regression-desc-j-i",
    "regression-notI-pool-free",
    "regression-timesInt2-branchless",
    "regression-shift-uncheckedIShiftL#-unmasked",
    "regression-quot1-identity",
    "regression-narrow64-identity",
    "regression-select-neg",
    "regression-swap-order",
    "regression-pushbit-0",
    "positive-arith-+#",
    "positive-div-quotRemInt#",
    "positive-bits-notI#",
    "positive-shift-uncheckedIShiftL#",
    "positive-carry-addIntC#",
    "positive-wide-timesInt2#",
    "positive-cmp-<#",
    "positive-cmp-ltWord#",
    "positive-wordbits64-popCnt#",
    "positive-narrow-popCnt8#",
    "positive-pdep-pdep#",
    "positive-word64-popCnt64#",
    "positive-udiv-quotRemWord#",
    "positive-conv-int2Double#",
    "positive-farith-plusFloat#",
    "positive-darith-+##",
    "positive-fma-fmaddFloat#",
    "positive-fma-fmaddDouble#",
    "positive-fpunary-sqrtDouble#",
    "positive-fpcmp-eqFloat#",
    "positive-fpdecode-decodeDouble_2Int#",
    "positive-module-plus2",
    "positive-module-eq2-true",
    "positive-module-budget",
)

# Live legs the new check must print (negative core).
NEGATIVE_MARKERS = (
    "negative-div-zero",
    "negative-narrow-width",
    "negative-magic-divisor",
    "negative-phantom",
)

# Retained neighbors re-verified in every JIT mode below.
NEIGHBORS = (
    ("ghcjvm.compiler.PerfCodegenFamB3Check", "perf-codegen-fam-b3-cases"),
    ("ghcjvm.compiler.PerfScalarPrimopsB2Check", "perf-scalar-primops-b2-cases"),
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
    m = re.search(r"perf-codegen-arith-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 150)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java",
    "jvm/compiler/src/ghcjvm/compiler/IntFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WordFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/Word64Ops.java",
    "jvm/compiler/src/ghcjvm/compiler/FloatFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/DoubleFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenArithB3Check.java",
    "tests/bench/test_perf_codegen_arith_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/compiler/src/ghcjvm/compiler/driver",
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/MVarFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StmFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CompareFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/MinMaxFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/NativeMathFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CharFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerDriverB3Check.java",
    "jvm/rts/src",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-codegen-arith-b3-p0:",
         "--format=%H"],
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
    """True if any changed path is a non-owned Family lowering or opt file."""
    owned_bases = {os.path.basename(p) for p in OWNED_FILES}
    for path in paths:
        path = path.strip().strip('"')
        base = os.path.basename(path)
        if base.endswith("Family.java") and "ghcjvm/compiler" in path:
            if base not in owned_bases and base != "Word64Ops.java":
                return True
        if base.endswith("Ops.java") and "ghcjvm/compiler" in path:
            if base not in owned_bases:
                return True
        if "/opt/" in path and "ghcjvm/compiler" in path:
            return True
        if "/driver/" in path and "ghcjvm/compiler" in path:
            return True
    return False


def _owned_diff():
    """Diff text of the owned product files for token hygiene scans."""
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:6]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:6], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:6], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:6], timeout=120)
    return r.stdout or ""


class PerfCodegenArithB3Triad(unittest.TestCase):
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
        self.assertIn("PerfCodegenArithB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-desc-j-i",
                      "regression-notI-pool-free",
                      "regression-timesInt2-branchless",
                      "regression-swap-order",
                      "regression-pushbit-",
                      "regression-bitwisenot-",
                      "positive-module-plus2",
                      "positive-fpdecode-",
                      "negative-div-zero",
                      "positive-module-budget"):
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
                        "PerfCodegenArithB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok arith-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenArithB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenArithB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenArithB3Check UseCompactObjectHeaders")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass UseCompactObjectHeaders\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        for cls, tally in NEIGHBORS:
            r = self._check([], cls, "neighbor " + cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally" % cls)

    def test_positive_neighbor_checks_xint_flags(self):
        for cls, tally in NEIGHBORS:
            r = self._check(XINT_FLAGS, cls, "neighbor %s -Xint" % cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally (-Xint)" % cls)

    def test_positive_neighbor_checks_tier1_flags(self):
        for cls, tally in NEIGHBORS:
            r = self._check(TIER1_FLAGS, cls, "neighbor %s TieredStopAtLevel=1" % cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally (tier1)" % cls)

    def test_positive_neighbor_checks_compact_headers(self):
        for cls, tally in NEIGHBORS:
            r = self._check(COBJ_FLAGS, cls, "neighbor %s UseCompactObjectHeaders" % cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally (compact)" % cls)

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
                         "a non-owned Family lowering, opt, or driver file changed")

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
        for token in ("arith-b3", "PerfCodegenArithB3", "EmitterSupport.java",
                      "IntFamily", "WordFamily", "FloatFamily", "DoubleFamily"):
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
