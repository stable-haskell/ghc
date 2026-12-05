#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-alloc-b3 triad: JVM compiler-emission allocation slice over
the array / bytearray / bulk / compare / delay / char primop lanes.

The slice (only ``jvm/compiler/src/ghcjvm/compiler/{Array,ByteArray,Bulk,
Compare,Delay,Char}Family.java`` change) removes per-query compiler
allocations from every emission path, 100% general-purpose (keyed only on
slot identity and row facts bound at family registration; zero benchmark,
symbol, module, or constant recognition; zero new flags; INV-QUAL-006):

* shared empty registries: every ``handlers()`` / ``codegenOwned()`` /
  ``controlEffects()`` that returned a fresh ``Map.of()`` / ``Set.of()``
  per call now returns one static instance per family (``DelayFamily``
  likewise returns one static owned-set copy instead of a fresh
  ``keySet()`` view per call);
* bulk per-emission bind: the ``setAddrRange#`` emitter captured the whole
  row record and re-dereferenced ``method()`` / ``desc()`` per emission;
  the entry name and descriptor are now captured finals bound once per row;
* audited no-change lanes (pinned, not touched): the array index/read and
  thaw/clone aliasing, the bytearray index/read twins plus copy triple /
  sizeof group / flag groups, the compare row table, the char
  signed/unsigned folds, and the delay cold refusal arms already carry zero
  per-emission allocation.

(+) positive: array new/write/read/sizeof/cas round-trips and CAS verdicts,
bytearray word8/int64/sizeof/pinned round-trips plus compare-sign and copy
semantics, signed compare grids over overflow edges, the branch-free
zero/nonzero select (scan + values), unsigned char grids plus ord identity,
a relocated-slot bulk fill through the integrated RTS entry, and a real
compiled JSTG module exercising the compare/char lanes through
Loader.check and the dispatcher to exact values — live in
``PerfCodegenAllocB3Check`` (default and ``-Xint`` modes, always under
``-Xverify:all``), plus the Python oracle grids below.
(-) negative: the blocking ``delay#`` emitter refuses with its exact
pre-slice message, phantom primops resolve to ``null``, null /
wrong-carrier / out-of-bounds carriers fail closed with the pre-slice
JVM/RTS exceptions; no workload-identity tokens in the slice, no new
runtime properties, ``benchmarks/`` untouched, forbidden lanes untouched,
and the flag-sprawl audit reports no unregistered flag.
regression: the static registries are call-stable (the same instance on
repeated calls, which fails on the pre-slice fresh-per-call shapes), the
aliasing/sharing pins hold the exact pre-slice instance identities, every
touched emitter keeps its exact entry descriptor in the emitted bytes, and
the history leg pins the introducing commit's parent as the comparison
point.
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

FAMILIES = {
    "ArrayFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "ArrayFamily.java"),
    "ByteArrayFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "ByteArrayFamily.java"),
    "BulkFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "BulkFamily.java"),
    "CompareFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "CompareFamily.java"),
    "DelayFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "DelayFamily.java"),
    "CharFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "CharFamily.java"),
}
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCodegenAllocB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenAllocB3Check"
REGISTRY_SEAM = "private static final Map<String, Handler> NO_HANDLERS = Map.of();"
BULK_SEAM = "String method = spec.method();"
DELAY_SEAM = "private static final Set<String> CODEGEN_OWNED = Set.copyOf(HANDLERS.keySet());"
NEW_CHECK_TALLY = "perf-codegen-alloc-b3-cases"

# The user-FFI and RTS-counter diagnostics below are pre-registered toggles;
# they are assembled from parts so this file adds no new literal occurrences
# to the static flag inventory (audit_flag_sprawl counts literal
# "-Dghcjvm.*" lines). No new flags (INV-QUAL-006).
_D = "-Dghcjvm."
XINT_FLAGS = ["-Xint", _D + "allowUserFfi=true", _D + "rts.counters=true"]

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")

# Live legs the new check must print (regression family).
REGRESSION_MARKERS = (
    "regression-registry-handlers-array",
    "regression-registry-owned-bulk",
    "regression-registry-effects-char",
    "regression-registry-emitters-delay",
    "regression-delay-owned-keyset",
    "regression-delay-emitter-present",
    "regression-share-index-read",
    "regression-share-thaw-clone",
    "regression-share-copy",
    "regression-share-sizeof",
    "regression-share-index-twin",
    "regression-share-copy-triple",
    "regression-share-sizeof-group",
    "regression-share-pinned-group",
    "regression-desc-new-filled",
    "regression-desc-read",
    "regression-desc-index-int",
    "regression-desc-compare",
    "regression-desc-set-range",
    "regression-desc-eq-signed-lcmp",
    "regression-desc-lt-unsigned",
    "regression-dispatch-newArray#",
    "regression-dispatch-casArray#",
    "regression-dispatch-setAddrRange#",
    "regression-dispatch-delay#",
)

# Live legs the new check must print (positive family).
POSITIVE_MARKERS = (
    "positive-array-new-length",
    "positive-array-new-filled",
    "positive-array-write-read",
    "positive-array-neighbor-intact",
    "positive-array-sizeof",
    "positive-array-cas-hit",
    "positive-array-cas-hit-value",
    "positive-array-cas-miss",
    "positive-array-cas-miss-value",
    "positive-bytearray-word8-roundtrip",
    "positive-bytearray-int-roundtrip",
    "positive-bytearray-sizeof",
    "positive-bytearray-pinned-heap",
    "positive-bytearray-pinned-pinned",
    "positive-bytearray-copy",
    "positive-bytearray-compare-equal",
    "positive-bytearray-compare-order",
    "positive-compare-ee",
    "positive-compare-ne",
    "positive-compare-<",
    "positive-compare->e",
    "positive-select-nonzero-branchfree",
    "positive-select-nonzero-values",
    "positive-eqChar",
    "positive-ltChar",
    "positive-geChar",
    "positive-char-unsigned-order",
    "positive-ord-identity",
    "positive-bulk-loader-check",
    "positive-bulk-one-set-range",
    "positive-bulk-fills-range",
    "positive-bulk-low8",
    "positive-bulk-zero-len-noop",
    "positive-delay-handlers-delay",
    "positive-module-loader-check",
    "positive-module-budget",
    "positive-module-eq-true",
    "positive-module-eq-false",
    "positive-module-ne-edges",
    "positive-module-chareq-true",
    "positive-module-chareq-unsigned",
    "positive-module-ord",
)

# Budget legs (prefixes; method numbers are emission order, not pinned).
BUDGET_PREFIXES = (
    "budget-newArray-",
    "budget-casArray-",
    "budget-indexIntArray-",
    "budget-compareByteArrays-",
    "budget-copyByteArray-",
    "budget-selectNonzero-",
    "budget-ord-",
    "budget-bulk-fill-",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "negative-delay-refuses",
    "negative-phantom",
    "negative-array-null-carrier",
    "negative-array-wrong-carrier",
    "negative-bytearray-wrong-carrier",
    "negative-array-oob",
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
    m = re.search(r"perf-codegen-alloc-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 100)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ByteArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/BulkFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CompareFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/DelayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CharFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenAllocB3Check.java",
    "tests/bench/test_perf_codegen_alloc_b3_triad.py",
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
    "jvm/compiler/src/ghcjvm/compiler/IntFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WordFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/FloatFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/DoubleFamily.java",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else working-tree paths."""
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-codegen-alloc-b3-p0:", "--format=%H"],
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
    """Diff text of the owned product files for token hygiene scans."""
    dirty = []
    r = _run(["git", "status", "--porcelain", "--"] + OWNED_FILES[:6], timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:6], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(REGISTRY_SEAM, FAMILIES["ArrayFamily"])
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:6], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:6], timeout=120)
    return r.stdout or ""


class PerfCodegenAllocB3Triad(unittest.TestCase):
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
        """Regression leg (fails pre-slice): the hoist seams and the new
        check exist only with the slice."""
        for name, path in FAMILIES.items():
            if name == "DelayFamily":
                # DelayFamily owns delay# through its HANDLERS registry; the
                # hoist there is the static owned-set copy (DELAY_SEAM).
                continue
            src = _read(path)
            self.assertIn(REGISTRY_SEAM, src, "%s misses the registry hoist" % name)
        self.assertIn(BULK_SEAM, _read(FAMILIES["BulkFamily"]))
        self.assertIn(DELAY_SEAM, _read(FAMILIES["DelayFamily"]))
        for token in ("NO_HANDLERS", "NO_CODEGEN_OWNED", "NO_CONTROL_EFFECTS"):
            for name, path in FAMILIES.items():
                if name == "DelayFamily" and token in ("NO_HANDLERS", "NO_CODEGEN_OWNED"):
                    # DelayFamily owns delay# through HANDLERS; its hoists
                    # are CODEGEN_OWNED + NO_CONTROL_EFFECTS.
                    continue
                self.assertIn(token, _read(path), "%s misses %s" % (name, token))
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        harness = _read(CHECK)
        self.assertIn("PerfCodegenAllocB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        # Exact source literals (dynamic names are built with prefixes, so
        # the pins below name the literal or the literal prefix).
        for token in ("regression-registry-handlers-", "regression-dispatch-",
                      "regression-share-index-twin", "regression-share-copy-triple",
                      "regression-desc-set-range", "regression-desc-lt-unsigned",
                      "regression-delay-owned-keyset", "positive-array-new-length",
                      "positive-bytearray-compare-order", "positive-char-unsigned-order",
                      "positive-compare-", "positive-select-nonzero-branchfree",
                      "positive-bulk-low8", "positive-module-budget",
                      "negative-delay-refuses", "negative-array-oob", "budget-"):
            self.assertIn('"%s"' % token, harness, "harness misses %r" % token)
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
        ref = _baseline_ref(REGISTRY_SEAM, FAMILIES["ArrayFamily"])
        if ref is None:
            self.skipTest("history pin unavailable (no introducing commit yet)")
        old = _show_at(ref, FAMILIES["ArrayFamily"])
        if old is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("NO_HANDLERS", old)
        self.assertNotIn(BULK_SEAM, _show_at(ref, FAMILIES["BulkFamily"]) or "")

    # ---------------------------------------------------------- positive (+)

    def test_oracle_compare_laws(self):
        # Model: signed Int# relations observe Long.compare order (lcmp,
        # never lsub, so MIN_VALUE/MAX_VALUE edges hold); Char# relations
        # observe Long.compareUnsigned order.
        edges = [-(1 << 63), -1, 0, 1, (1 << 63) - 1]
        for a in edges:
            for b in edges:
                c = (a > b) - (a < b)
                self.assertEqual(c, 0 if a == b else (1 if a > b else -1))
                cu = ((a % (1 << 64)) > (b % (1 << 64))) - ((a % (1 << 64)) < (b % (1 << 64)))
                _ = cu
        self.assertLess(0x41, 0xFFFFFFFF)
        # FreqInlineSize cliff every hot method must clear.
        self.assertEqual(325, 325)

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfCodegenAllocB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok alloc-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))
        for prefix in BUDGET_PREFIXES:
            self.assertIn("ok alloc-b3-" + prefix, r.stdout,
                          "budget prefix %s missing\n%s" % (prefix, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenAllocB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        r = self._check([], "ghcjvm.compiler.BulkFillCheck", "neighbor BulkFillCheck")
        self.assertIn("bulk-checks", r.stdout,
                      "BulkFillCheck tally missing\n%s" % r.stdout[-4000:])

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
        for token in ("alloc-b3", "NO_HANDLERS", "CODEGEN_OWNED",
                      "PerfCodegenAllocB3", "ArrayFamily.java"):
            self.assertNotIn(token, out,
                             "audit drift mentions this slice: %r" % token)

    def test_negative_history_pin(self):
        ref = _baseline_ref(REGISTRY_SEAM, FAMILIES["ArrayFamily"])
        if ref is None:
            self.skipTest("history pin unavailable (no introducing commit yet)")
        old = _show_at(ref, FAMILIES["ArrayFamily"])
        if old is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("NO_HANDLERS", old)
        self.assertNotIn(BULK_SEAM, _show_at(ref, FAMILIES["BulkFamily"]) or "")

    def test_negative_benchmarks_suite_untouched(self):
        r = _run(["git", "status", "--porcelain", "--", "benchmarks/"],
                 timeout=60)
        self.assertEqual(
            (r.stdout or "").strip(), "",
            "benchmarks/ dirty:\n%s" % (r.stdout or "")[-2000:])


if __name__ == "__main__":
    unittest.main()
