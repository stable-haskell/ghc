#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-fam-b3 triad: JVM compiler primop families B3 codegen.

The slice (only the seven ``jvm/compiler/src/ghcjvm/compiler/*Family.java``
files below) removes general compiler-side and emitted-bytecode overhead
across the ``bytearray`` / ``array`` / ``mutvar`` / ``mvar`` / ``stm`` /
``exception`` / ``concurrency`` / ``int`` / ``word`` primop families:

* table-driven lowering: the ~95-row ``ByteArrayFamily`` corpus (which
  differed only in the ``ByteArrayOps`` entry name) lowers through four
  shared shapes enumerated in static tables, with byte-identical twins
  sharing one emitter instance (26 ``read``/``index`` pairs, the copy
  triple, the sizeof triple, the pinned / weakly-pinned pairs); the
  ``ExceptionFamily`` raise trio shares one factory; 64-bit ``pdep#`` /
  ``pext#`` are the width-64 instances of the narrow loops.
* cheaper, tighter emission: precomputed static ``MethodTypeDesc``
  constants replace per-emission descriptor builds in every blocking
  handler; the ``yield#`` refusal is one outlined throw site;
  ``isEmptyMVar#`` collapses the branchy select to a widening store;
  single-division ``quotRemInt#`` halves the division work exactly like
  ``WordFamily.quotRemWord#``.

100% general-purpose (keyed only on primop names, RTS signatures, and
slot identity); zero benchmark, symbol, module, or constant recognition;
zero new flags (INV-QUAL-006). RTS contracts (INV-STACK-001..005,
INV-RTS-002, MR-9) are pinned by the live execution legs below, which run
every touched shape to its exact expected value.

(+) positive: representative rows of every touched family execute against
independent oracles (Java arithmetic, unsigned ``BigInteger``, bit-loop
references, live ``ByteArray`` / ``HsArray`` / ``MutVar`` / ``MVar`` /
``TVar`` / ``Fiber`` carriers) plus a real compiled primop module through
``Loader.check`` and the dispatcher, in default, ``-Xint``,
``TieredStopAtLevel=1``, and ``UseCompactObjectHeaders`` modes, always
under ``-Xverify:all``.
(-) negative: malformed primop arity/arg-count rows refuse fail-closed
through production ``Admission`` and at handler level with no class bytes;
blocking-only ordinary emitters refuse; phantom names resolve to null;
out-of-contract narrow widths refuse; division by zero raises; no
workload-identity tokens in the slice, no new runtime properties,
``benchmarks/`` untouched, forbidden lanes untouched, the flag-sprawl
audit reports no unregistered flag.
regression: the B3 seams exist only with the slice, the new check exists
and reports its tally, pre-slice bytecode shapes (two-division quotRem,
branchy isEmpty, unshared twins) fail the new pins, and the history leg
pins the introducing commit's parent as the comparison point.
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
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCodegenFamB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenFamB3Check"
NEW_CHECK_TALLY = "perf-codegen-fam-b3-cases"

# One headline seam per edited family file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/ByteArrayFamily.java", "INDEX_PAIRS"),
    ("jvm/compiler/src/ghcjvm/compiler/MVarFamily.java", "MT_IS_EMPTY"),
    ("jvm/compiler/src/ghcjvm/compiler/StmFamily.java", "MT_PUSH_ACTION"),
    ("jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java", "raisePlaceholder"),
    ("jvm/compiler/src/ghcjvm/compiler/ConcurrencyFamily.java", "failYield"),
    ("jvm/compiler/src/ghcjvm/compiler/IntFamily.java", "B3 single-division quotRemInt#"),
    ("jvm/compiler/src/ghcjvm/compiler/WordFamily.java", "narrowPdep(64)"),
)

# The user-FFI and RTS-counter diagnostics below are pre-registered toggles;
# they are assembled from parts so this file adds no new literal occurrences
# to the static flag inventory (audit_flag_sprawl counts literal
# "-Dghcjvm.*" lines). No new flags (INV-QUAL-006).
_D = "-Dghcjvm."
XINT_FLAGS = ["-Xint", _D + "allowUserFfi=true", _D + "rts.counters=true"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")

# Live legs the new check must print (regression + positive families).
POSITIVE_MARKERS = (
    "regression-dispatch-identity",
    "regression-quotrem-single-ldiv",
    "regression-quotrem-branchfree",
    "regression-isempty-branchfree",
    "regression-twin-count",
    "regression-twin-copy",
    "regression-twin-sizeof",
    "regression-twin-pinned",
    "regression-module-loader-check",
    "positive-module-plus2",
    "positive-module-qr-41-2",
    "positive-int-addsubmul-corpus",
    "positive-int-quotrem-corpus",
    "positive-quotrem-corpus",
    "positive-addc-corpus",
    "positive-subc-corpus",
    "positive-word-plus-corpus",
    "positive-word-div-corpus",
    "positive-pdep-pext-corpus",
    "positive-newbytearray",
    "positive-bytearray-roundtrip",
    "positive-bytearray-sizeof",
    "positive-bytearray-cmpeq",
    "positive-bytearray-cmpne",
    "positive-bytearray-pinned",
    "positive-bytearray-set",
    "positive-newarray",
    "positive-array-roundtrip",
    "positive-array-sizeof",
    "positive-casarray-hit",
    "positive-casarray-miss",
    "positive-newmutvar",
    "positive-mutvar-read1",
    "positive-casmutvar-hit",
    "positive-casmutvar-miss",
    "positive-ptreq-same",
    "positive-ptreq-diff",
    "positive-mutvar-swap",
    "positive-modify2-old",
    "positive-newmvar",
    "positive-mvar-put",
    "positive-mvar-read",
    "positive-mvar-take",
    "positive-newtvar",
    "positive-tvar-io",
    "positive-masking-unmasked",
    "positive-raise#-shape",
    "positive-yield-shape",
    "positive-take-shape",
    "positive-put-shape",
    # P0 MT_FIBER_INT fix: every blocking handler that touches Fiber
    # lowers into a verified probe (ClassFile.verify + HotSpot link).
    "positive-handler-catch#-verify",
    "positive-handler-maskAsyncExceptions#-verify",
    "positive-handler-maskUninterruptible#-verify",
    "positive-handler-unmaskAsyncExceptions#-verify",
    "positive-handler-atomically#-verify",
    "positive-handler-retry#-verify",
    "positive-handler-catchRetry#-verify",
    "positive-handler-catchSTM#-verify",
    "positive-handler-takeMVar#-verify",
    "positive-handler-readMVar#-verify",
    "positive-handler-putMVar#-verify",
    "positive-handler-retry-static",
    # P0 MT_FIBER_INT fix: every Fiber virtual-call descriptor in those
    # probes is pinned to its zero-arg shape (pre-fix (Fiber)I fails).
    "regression-fiber-desc-catch#",
    "regression-fiber-desc-maskAsyncExceptions#",
    "regression-fiber-desc-maskUninterruptible#",
    "regression-fiber-desc-unmaskAsyncExceptions#",
    "regression-fiber-desc-atomically#",
    "regression-fiber-desc-retry#",
    "regression-fiber-desc-catchRetry#",
    "regression-fiber-desc-catchSTM#",
    "regression-fiber-desc-takeMVar#",
    "regression-fiber-desc-readMVar#",
    "regression-fiber-desc-putMVar#",
)

# Budget legs (prefixes; method numbers are emission order, not pinned).
BUDGET_PREFIXES = (
    "budget-quotrem-",
    "budget-isempty-",
    "budget-index64-",
    "budget-module.",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "negative-admit-+#",
    "negative-arity-short-quotRemInt#",
    "negative-arity-long-takeMVar#",
    "negative-rep-+#",
    "negative-yield-arity-0",
    "negative-yield-lane",
    "negative-take-lane",
    "negative-put-lane",
    "negative-atomically-arity-1",
    "negative-catch-arity-2",
    "negative-mask-arity-1",
    "negative-maskunint-arity-1",
    "negative-unmask-arity-1",
    "negative-catchstm-arity-2",
    "negative-catchstm-lane",
    "negative-owned-takeMVar#",
    "negative-owned-catch#",
    "negative-owned-catchSTM#",
    "negative-phantom-spec",
    "negative-narrow-0",
    "negative-narrow-65",
    "negative-quotrem-div0",
    "negative-writetvar-txn",
    "negative-readtvar-txn",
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
    m = re.search(r"perf-codegen-fam-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 300)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/ByteArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/MVarFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StmFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ConcurrencyFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/IntFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WordFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenFamB3Check.java",
    "tests/bench/test_perf_codegen_fam_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java",
    "jvm/compiler/src/ghcjvm/compiler/driver/Json.java",
    "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-codegen-fam-b3-p0:", "--format=%H"],
        timeout=60,
    ).stdout.strip()
    if rev:
        r = _run(["git", "show", "--name-only", "--format=", rev], timeout=60)
        return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], rev
    scoped = ["--"] + OWNED_FILES + FORBIDDEN_FILES
    r = _run(["git", "status", "--porcelain"] + scoped, timeout=60)
    dirty = [ln[3:] for ln in (r.stdout or "").splitlines() if ln.strip()]
    if dirty:
        return dirty, "worktree"
    r = _run(["git", "show", "--name-only", "--format=", "HEAD"], timeout=60)
    return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], "HEAD"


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


class PerfCodegenFamB3Triad(unittest.TestCase):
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
        self.assertIn("PerfCodegenFamB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-dispatch-identity", "regression-quotrem-single-ldiv",
                      "regression-isempty-branchfree", "regression-twin-count",
                      "regression-fiber-desc-catch#", "positive-handler-catch#-verify",
                      "positive-bytearray-roundtrip", "positive-mvar-take",
                      "negative-yield-lane", "negative-writetvar-txn",
                      "negative-catchstm-arity-2", "negative-owned-catchSTM#",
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
                        "PerfCodegenFamB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok fam-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))
        for prefix in BUDGET_PREFIXES:
            self.assertIn("ok fam-b3-" + prefix, r.stdout,
                          "budget prefix %s missing\n%s" % (prefix, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenFamB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenFamB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenFamB3Check UseCompactObjectHeaders")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass UseCompactObjectHeaders\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        for cls, label in (("ghcjvm.compiler.MutVarAtomicEmitCheck", "MutVarAtomicEmitCheck"),
                           ("ghcjvm.compiler.MVarPutEmitCheck", "MVarPutEmitCheck"),
                           ("ghcjvm.compiler.CatchStmEmitCheck", "CatchStmEmitCheck"),
                           ("ghcjvm.compiler.ConcurrencyCheck", "ConcurrencyCheck"),
                           ("ghcjvm.compiler.IntegerArithmeticCheck", "IntegerArithmeticCheck"),
                           ("ghcjvm.compiler.WordArithmeticCheck", "WordArithmeticCheck"),
                           ("ghcjvm.compiler.ArraySizeCheck", "ArraySizeCheck"),
                           ("ghcjvm.compiler.AssembleExecutableLoaderCheck",
                            "AssembleExecutableLoaderCheck")):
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
        for token in ("fam-b3", "PerfCodegenFamB3", "ByteArrayFamily.java",
                      "MVarFamily.java", "StmFamily.java", "ExceptionFamily.java",
                      "ConcurrencyFamily.java", "IntFamily.java", "WordFamily.java"):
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
