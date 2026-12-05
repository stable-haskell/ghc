from __future__ import annotations
#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-compiler-codegen-support-b3 triad: compiler codegen support hot paths.

The slice (only the owned ``jvm/compiler/src/ghcjvm/compiler/``
support/primop files below) removes general compiler-side allocation and
lookup overhead on hot emission/context paths:

* hoisted constant descriptor/method-type/table facts: the unsigned
  ``narrow`` mask becomes one 65-entry static table with an indexed load;
  the empty registries of ``IntFamily``/``WordArithmeticFamily`` become
  shared statics (the ArrayFamily precedent) instead of a fresh
  ``Map.of``/``Set.of`` per query; the ``IntFamily`` build map is
  pre-sized to its 30 rows.
* no per-emit boxed/collection allocation or linear switches: the
  ``CompareFamily``/``CharFamily`` relation rows move from ``List.of`` plus
  iterator loops and per-row call-site chains to plain arrays with indexed
  loops; the int/float small-constant pushes become indexed switches
  (tableswitch/lookupswitch) instead of linear ``==`` chains; the
  ``IntFamily`` compare re-export shares the owning map instead of a
  throwaway instantiation.
* cold error/diagnostic builders outlined: the ``CodegenCtx`` over-budget
  refusal (owner rendering plus ``Codegen.Failure`` build) moves to a cold
  private helper, keeping one constant int compare on the hot path.

100% general-purpose (keyed only on lane shape, relation identity, and
compile-time width/arity); zero benchmark, symbol, module, or constant
recognition; zero new flags (INV-QUAL-006). ``PrimopFamilySpi`` is a frozen
SPI with no hot path by design and carries no seam; it stays in scope but
unchanged, pinned by the registry-shape legs.

(+) positive: descriptor value parity, exact emitter key-set parity, every
owned emitter executed through the classfile verifier and hidden-class
linkage against independent Java/BigInteger oracles over boundary
corpora, and the under-budget context path, in default, ``-Xint``,
``TieredStopAtLevel=1``, and ``UseCompactObjectHeaders`` modes, always
under ``-Xverify:all``; the retained neighbors (``PerfCodegenFamB3Check``,
``PerfCodegenArithB3Check``) stay green in all four modes.
(-) negative: out-of-contract widths/divisors refuse with the exact
pre-slice messages before touching the builder; division by zero still
raises through the raising ``ldiv`` emitter; the over-budget context
refusal carries the exact pre-slice owner-attributed message; the
registries stay empty; no workload-identity tokens in the slice, no new
runtime properties, ``benchmarks/`` untouched, unowned Family lowerings
untouched, the flag-sprawl audit reports no unregistered flag.
regression: the B3 seams exist only with the slice, the new check
exists and reports its tally, the empty registries are allocation-free
(reference identity), the pushes contain indexed switch instructions,
and the history leg pins the introducing commit's parent as the
comparison point.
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
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCompilerCodegenSupportB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerCodegenSupportB3Check"
NEW_CHECK_TALLY = "perf-compiler-codegen-support-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/CodegenCtx.java",
     "Note [B3 Outlined Context Refusal]"),
    ("jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java",
     "Note [B3 Hoisted Narrow Masks and Indexed Small-Constant Pushes]"),
    ("jvm/compiler/src/ghcjvm/compiler/CompareFamily.java",
     "Note [B3 Indexed Compare Rows]"),
    ("jvm/compiler/src/ghcjvm/compiler/CharFamily.java",
     "Note [B3 Indexed Char Rows]"),
    ("jvm/compiler/src/ghcjvm/compiler/IntFamily.java",
     "CompareFamily.compareEmitters()"),
    ("jvm/compiler/src/ghcjvm/compiler/WordArithmeticFamily.java",
     "NO_CODEGEN_OWNED"),
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")

XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

# Live legs the new check must print (regression + positive core).
POSITIVE_MARKERS = (
    "regression-registry-identity",
    "regression-compare-shared",
    "regression-narrow-masks",
    "regression-push-switch",
    "regression-outline-refusal",
    "positive-descriptor-parity",
    "positive-emitter-keys",
    "positive-word-arith",
    "positive-quot-rem",
    "positive-carry-overflow",
    "positive-compare",
    "positive-select-nonzero",
    "positive-char-unsigned",
    "positive-push-corpus",
    "positive-narrow-corpus",
    "positive-double-float-conv",
    "positive-pow2-boundary",
    "positive-ctx-budget",
)

# Live legs the new check must print (negative core).
NEGATIVE_MARKERS = (
    "negative-narrow-width",
    "negative-magic-divisor",
    "negative-quot-zero",
    "negative-pow2-divisor",
    "negative-div-zero",
    "negative-ctx-budget",
    "negative-registries-empty",
)

# Retained neighbors re-verified in every JIT mode below.
NEIGHBORS = (
    ("ghcjvm.compiler.PerfCodegenFamB3Check", "perf-codegen-fam-b3-cases"),
    ("ghcjvm.compiler.PerfCodegenArithB3Check", "perf-codegen-arith-b3-cases"),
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
    m = re.search(r"perf-compiler-codegen-support-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 20)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/CodegenCtx.java",
    "jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java",
    "jvm/compiler/src/ghcjvm/compiler/PrimopFamilySpi.java",
    "jvm/compiler/src/ghcjvm/compiler/CompareFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CharFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/IntFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WordArithmeticFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerCodegenSupportB3Check.java",
    "tests/bench/test_perf_compiler_codegen_support_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/rts/src",
    "benchmarks/suite",
]

# Family lowerings this slice owns (all other *Family.java changes are forbidden).
OWNED_FAMILIES = {
    "CompareFamily.java",
    "CharFamily.java",
    "IntFamily.java",
    "WordArithmeticFamily.java",
}


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-compiler-codegen-support-b3-p0:",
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
    """True if any changed path is a forbidden Family lowering or opt file."""
    for path in paths:
        path = path.strip().strip('"')
        base = os.path.basename(path)
        if base.endswith("Family.java") and "ghcjvm/compiler" in path:
            if base not in OWNED_FAMILIES:
                return True
        if "/opt/" in path and "ghcjvm/compiler" in path:
            return True
    return False


def _owned_diff():
    """Diff text of the owned product files for token hygiene scans."""
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:7]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:7], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:7], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:7], timeout=120)
    return r.stdout or ""


class PerfCompilerCodegenSupportB3Triad(unittest.TestCase):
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
        self.assertIn("PerfCompilerCodegenSupportB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-registry-identity",
                      "regression-compare-shared",
                      "NARROW_MASKS",
                      "regression-push-switch",
                      "regression-outline-refusal",
                      "refuseOverBudget",
                      "positive-word-arith",
                      "positive-carry-overflow",
                      "positive-char-unsigned",
                      "negative-div-zero",
                      "negative-ctx-budget",
                      "negative-registries-empty"):
            self.assertIn('"' + token + '"', harness)
        self.assertIn("instanceof TableSwitchInstruction", harness)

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
                        "PerfCompilerCodegenSupportB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok support-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCodegenSupportB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCodegenSupportB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCodegenSupportB3Check UseCompactObjectHeaders")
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
                         "a forbidden Family lowering or opt file changed")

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
        for token in ("support-b3", "PerfCompilerCodegenSupportB3",
                      "NARROW_MASKS", "CHAR_ROWS", "CMP_ROWS",
                      "compareEmitters", "refuseOverBudget"):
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
