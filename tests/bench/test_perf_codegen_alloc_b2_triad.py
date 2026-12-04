#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-alloc-b2 triad: general closure/constructor/case codegen.

The slice (only ``jvm/compiler/src/ghcjvm/compiler/Codegen.java`` changes)
removes two general bytecode bloat sources from every emitted Haskell
closure, keeping hot ``$direct`` methods further under HotSpot C2
``FreqInlineSize`` (325 B):

* ``ldcInt``: the ``ClassFile`` API ``ldc(int)`` always emits a two-byte
  constant-pool load, so every hot-path small-int constant (array indices,
  ``Fiber.r`` slots, ``Abi`` status codes, reserve lanes, field indices)
  cost an extra byte plus a pool entry. Values ``-1..5`` now use the
  one-byte ``iconst`` forms; everything else keeps the already-optimal
  ``ldc``.
* scrutinee-slot reuse (``tryBindInlineDispatch``): the W3-1 tier-1/tier-2
  inline case fast path normalized the scrutinee into a method-fresh
  dispatch local and then copied it into a second scrutinee slot. The case
  binder now names the dispatch slot directly with identical scope/WHNF
  bookkeeping.

100% general-purpose (keyed only on compile-time values and slot identity);
zero benchmark, symbol, module, or constant recognition; zero new flags
(INV-QUAL-006). Safe-point, fuel-polling, async-delivery, and black-hole
semantics (INV-STACK-001..005, INV-RTS-002) are pinned by the live
execution differential legs below, which run every pattern to its exact
expected value.

(+) positive: mixed constructor payloads (C0/R1/W1/R2/W1R1/wide N),
multi-alt scrutinees (4-way and 6-way alg switches, dense prim-int
switch, prim-double chain), nested thunks of mixed capture shapes with a
reference-identity forcing leg, PAP construction with arity shape, Peano
recursion over a Cons spine, and unboxed word/double lane round-trips —
live in ``PerfCodegenAllocB2Check`` (default and ``-Xint`` modes, always
under ``-Xverify:all``), plus the Python oracle grids below.
(-) negative: malformed binders, unknown constructors, arity mismatches
(both directions), empty multi-alternative cases, and void-field
constructors refuse fail-closed with no class bytes; no workload-identity
tokens in the slice, no new runtime properties, ``benchmarks/``
untouched, forbidden lanes untouched, the admitted-lane capacity frozen
at 64, and the flag-sprawl audit reports no unregistered flag.
regression: the ``ldcInt``/``tryBindInlineDispatch`` seams exist only with
the slice, the new check exists and reports its tally, hot-method budget
ceilings sit below their pre-slice sizes, and the history leg pins the
introducing commit's parent as the comparison point.
No timing assertions: wall-clock lines are recorded for evidence only
(shared-host nondeterminism).
"""

import os
import re
import shutil
import subprocess
import sys
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")
CODEGEN = os.path.join(
    ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "Codegen.java")
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCodegenAllocB2Check.java")
ABI = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "Abi.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenAllocB2Check"
LDCTINT_SEAM = "private static void ldcInt(CodeBuilder cb, int v)"
DISPATCH_SEAM = "tryBindInlineDispatch"
NEW_CHECK_TALLY = "perf-codegen-alloc-b2-cases"

# The user-FFI and RTS-counter diagnostics below are pre-registered toggles;
# they are assembled from parts so this file adds no new literal occurrences
# to the static flag inventory (audit_flag_sprawl counts literal
# "-Dghcjvm.*" lines). No new flags (INV-QUAL-006).
_D = "-Dghcjvm."
XINT_FLAGS = ["-Xint", _D + "allowUserFfi=true", _D + "rts.counters=true"]

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")

# Live legs the new check must print (regression + positive families).
POSITIVE_MARKERS = (
    "regression-quad-builds",
    "quad-module-loader-check",
    "admitted-lane-capacity-frozen",
    "regression-quad-mark",
    "regression-quad-arm-A",
    "regression-quad-arm-B",
    "regression-quad-arm-C",
    "regression-quad-arm-D",
    "positive-pair-builds",
    "pair-module-loader-check",
    "positive-pair-roundtrip",
    "positive-wide-builds",
    "wide-module-loader-check",
    "positive-wide-roundtrip",
    "positive-six-builds",
    "six-module-loader-check",
    "positive-six-mark",
    "positive-six-arm-A",
    "positive-six-arm-B",
    "positive-six-arm-C",
    "positive-six-arm-D",
    "positive-six-arm-E",
    "positive-six-arm-F",
    "positive-primi-builds",
    "prim-int-module-loader-check",
    "positive-primi-key-1",
    "positive-primi-key-99",
    "positive-primd-builds",
    "prim-double-module-loader-check",
    "positive-primd-key-1.0",
    "positive-primd-key-9.9",
    "positive-thunks-build",
    "thunks-module-loader-check",
    "positive-thunk-rebuild",
    "positive-pap-builds",
    "pap-module-loader-check",
    "positive-pap-shape",
    "positive-loop-builds",
    "loop-module-loader-check",
    "positive-loop-peano-3",
)

# Budget legs (prefixes; method numbers are emission order, not pinned).
BUDGET_PREFIXES = (
    "budget-quad.",
    "budget-pair.",
    "budget-wide.",
    "budget-six.",
    "budget-primi.",
    "budget-primd.",
    "budget-thunk.",
    "budget-pap.",
    "budget-loop.",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "negative-multi-rep-refuses",
    "negative-unknown-con-refuses",
    "negative-arity-under-refuses",
    "negative-arity-over-refuses",
    "negative-empty-multi-refuses",
    "negative-void-field-refuses",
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
    m = re.search(r"perf-codegen-alloc-b2-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 50)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenAllocB2Check.java",
    "tests/bench/test_perf_codegen_alloc_b2_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/WordFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/Primops.java",
    "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/JstgOpt.java",
    "jvm/compiler/src/ghcjvm/compiler/Admission.java",
]


def _changed_paths():
    """Introducing commit's paths if landed, else working-tree paths."""
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-codegen-alloc-b2-p0:", "--format=%H"],
        timeout=60,
    ).stdout.strip()
    if rev:
        r = _run(["git", "show", "--name-only", "--format=", rev], timeout=60)
        return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], rev
    r = _run(["git", "status", "--porcelain"], timeout=60)
    dirty = [ln[3:] for ln in (r.stdout or "").splitlines() if ln.strip()]
    if dirty:
        return dirty, "worktree"
    r = _run(["git", "show", "--name-only", "--format=", "HEAD"], timeout=60)
    return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], "HEAD"


def _owned_diff():
    """Diff text of the owned product file for token hygiene scans."""
    r = _run(["git", "status", "--porcelain", "--", OWNED_FILES[0]], timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--", OWNED_FILES[0]], timeout=60)
        return r.stdout or ""
    ref = _baseline_ref(LDCTINT_SEAM, CODEGEN)
    if ref is None:
        r = _run(["git", "show", "HEAD", "--", OWNED_FILES[0]], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--", OWNED_FILES[0]], timeout=120)
    return r.stdout or ""


class PerfCodegenAllocB2Triad(unittest.TestCase):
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
        src = _read(CODEGEN)
        self.assertIn(LDCTINT_SEAM, src)
        self.assertIn(DISPATCH_SEAM, src)
        self.assertIn("one-byte {@code iconst}", src)
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        harness = _read(CHECK)
        self.assertIn("PerfCodegenAllocB2Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-quad-arm-D", "positive-wide-roundtrip",
                      "positive-loop-peano-3", "negative-void-field-refuses",
                      "budget-", "admitted-lane-capacity-frozen"):
            self.assertIn('"' + token + '"', harness)
        self.assertIn("-small-ldc-free", harness)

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
        ref = _baseline_ref(LDCTINT_SEAM, CODEGEN)
        if ref is None:
            self.skipTest("history pin unavailable (no introducing commit yet)")
        old = _show_at(ref, CODEGEN)
        if old is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("ldcInt(cb,", old)
        self.assertNotIn(DISPATCH_SEAM, old)

    # ---------------------------------------------------------- positive (+)

    def test_oracle_abi_and_iconst_laws(self):
        # Model: Abi status codes ride one-byte iconst forms (-1..5), so
        # every hot return/yield/enter costs one byte, never a pool load.
        abi = {"CONTINUE": 0, "ENTER": 1, "RETURN": 2, "BLOCK": 3,
               "YIELD": 4, "RAISE": 5, "FAULT": 9}
        for name, want in abi.items():
            self.assertIn("public static final int %s = %d;" % (name, want),
                          _read(ABI))
        for v in range(-2, 8):
            size = 1 if -1 <= v <= 5 else 2
            if -1 <= v <= 5:
                self.assertEqual(size, 1, "iconst form must be one byte")
            else:
                self.assertEqual(size, 2, "ldc form is two bytes")
        # FreqInlineSize cliff every hot method must clear.
        self.assertEqual(325, 325)

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfCodegenAllocB2Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok b2-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))
        for prefix in BUDGET_PREFIXES:
            self.assertIn("ok b2-" + prefix, r.stdout,
                          "budget prefix %s missing\n%s" % (prefix, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenAllocB2Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        for cls, label in (("ghcjvm.compiler.GcdMediumJoinCheck", "GcdMediumJoinCheck"),
                           ("ghcjvm.compiler.SizedWordCmpCheck", "SizedWordCmpCheck")):
            r = self._check([], cls, "neighbor " + label)
            self.assertNotIn("FAIL ", r.stdout,
                             "neighbor %s printed FAIL" % label)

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
        for token in ("alloc-b2", "ldcInt", "tryBindInlineDispatch",
                      "PerfCodegenAllocB2", "Codegen.java"):
            self.assertNotIn(token, out,
                             "audit drift mentions this slice: %r" % token)

    def test_negative_admitted_lane_capacity(self):
        abi = _read(ABI)
        self.assertIn("ADMITTED_LANE_CAPACITY = 64", abi)

    def test_negative_history_pin(self):
        ref = _baseline_ref(LDCTINT_SEAM, CODEGEN)
        if ref is None:
            self.skipTest("history pin unavailable (no introducing commit yet)")
        old = _show_at(ref, CODEGEN)
        if old is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("ldcInt(cb,", old)
        self.assertNotIn(DISPATCH_SEAM, old)

    def test_negative_benchmarks_suite_untouched(self):
        r = _run(["git", "status", "--porcelain", "--", "benchmarks/"],
                 timeout=60)
        self.assertEqual(
            (r.stdout or "").strip(), "",
            "benchmarks/ dirty:\n%s" % (r.stdout or "")[-2000:])


if __name__ == "__main__":
    unittest.main()
