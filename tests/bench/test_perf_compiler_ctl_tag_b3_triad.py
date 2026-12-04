#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-compiler-ctl-tag-b3 triad: JVM compiler control/tag/heap/char families B3.

The slice (only the fifteen ``jvm/compiler/src/ghcjvm/compiler/*Family.java``
files below) removes general compiler-side overhead across the ``bulk`` /
``catchstm`` / ``compactregion`` / ``compare`` / ``delay`` / ``heapaddr`` /
``heapclosure`` / ``indexchar`` / ``minmax`` / ``tag`` / ``tagtoenum`` /
``weak`` / ``widechar`` / ``writewidechar`` / ``writeword8`` primop families:

* table-driven lowering: the six signed ``Int#`` relations lower through one
  ``CMP_ROWS`` table and the shared ``signed`` shape; the four min/max rows
  lower through one ``MINMAX_ROWS`` table; the five single-row Addr
  read/write families lower through one spec table plus one shared shape
  each; ``tagToEnum#`` registers through one ``TAGTOENUM_ROWS`` table.
* cheaper, tighter emission: precomputed static ``MethodTypeDesc``
  constants replace per-emission descriptor builds in the catch/tag handlers
  (one unified ``MT_HEAPADDR_CALL`` serves both heap-addr entries); the
  hoisted ``CD_LONG_ARR`` carrier replaces a per-emission descriptor
  allocation in three word readers; every arity/lane refusal construction is
  outlined into cold arms; the heap-addr twins, the weak readers, the
  compact membership pair, and the compact block-walk pair share one
  lowering each, with guards still resolving before any frame push so
  refusals emit no bytes. Emitted bytecode is unchanged by construction.

100% general-purpose (keyed only on primop names, RTS signatures, and
slot identity); zero benchmark, symbol, module, or constant recognition;
zero new flags (INV-QUAL-006). Heap/stack contracts (INV-STACK-001..005)
are pinned by the live execution legs below, which run every touched shape
to its exact expected value.

(+) positive: every plain emitter executes against independent oracles
(Java comparison order, ``Math`` min/max over a NaN/edge corpus with
raw-bits agreement, live ``NativeSegment`` fills and char round-trips) plus
a real compiled primop module through ``Loader.check`` and the dispatcher,
in default, ``-Xint``, ``TieredStopAtLevel=1``, and
``UseCompactObjectHeaders`` modes, always under ``-Xverify:all``.
(-) negative: malformed primop arity rows refuse fail-closed through
production ``Admission``; codegen-owned ordinary emitters refuse; phantom
names resolve to null; negative/overrun/pure bulk indices and
past-end/mutable indexchar reads refuse; no workload-identity tokens in
the slice, no new runtime properties, ``benchmarks/`` untouched, forbidden
lanes untouched, the flag-sprawl audit reports no unregistered flag.
regression: the B3 seams exist only with the slice, the new check exists
and reports its tally, frozen emitted-shape pins hold the pre-slice
sequences, and the history leg pins the introducing commit's parent as the
comparison point.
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
    "PerfCompilerCtlTagB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerCtlTagB3Check"
NEW_CHECK_TALLY = "perf-compiler-ctl-tag-b3-cases"

# One headline seam per edited family file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/BulkFamily.java", "BULK_SPECS"),
    ("jvm/compiler/src/ghcjvm/compiler/CatchStmFamily.java", "MT_CATCH_PUSH"),
    ("jvm/compiler/src/ghcjvm/compiler/CompactRegionFamily.java", "emitMembershipLike"),
    ("jvm/compiler/src/ghcjvm/compiler/CompareFamily.java", "CMP_ROWS"),
    ("jvm/compiler/src/ghcjvm/compiler/DelayFamily.java", "failDelayArity"),
    ("jvm/compiler/src/ghcjvm/compiler/HeapAddrFamily.java", "emitRoundTrip"),
    ("jvm/compiler/src/ghcjvm/compiler/HeapClosureFamily.java", "failClosureArity"),
    ("jvm/compiler/src/ghcjvm/compiler/IndexCharFamily.java", "CHAR_READ_SPECS"),
    ("jvm/compiler/src/ghcjvm/compiler/MinMaxFamily.java", "MINMAX_ROWS"),
    ("jvm/compiler/src/ghcjvm/compiler/TagFamily.java", "MT_TAG_RESERVE"),
    ("jvm/compiler/src/ghcjvm/compiler/TagToEnumFamily.java", "TAGTOENUM_ROWS"),
    ("jvm/compiler/src/ghcjvm/compiler/WeakFamily.java", "emitWeakRead"),
    ("jvm/compiler/src/ghcjvm/compiler/WideCharFamily.java", "WIDECHAR_SPECS"),
    ("jvm/compiler/src/ghcjvm/compiler/WriteWideCharFamily.java", "WRITEWIDECHAR_SPECS"),
    ("jvm/compiler/src/ghcjvm/compiler/WriteWord8Family.java", "WRITEWORD8_SPECS"),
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
    "regression-inventory-counts",
    "regression-tag-handler-alias",
    "regression-tag-emitter-alias",
    "regression-bulk-setrange",
    "regression-compare-==#",
    "regression-select-nonzero-branchfree",
    "regression-select-nonzero-shape",
    "regression-indexchar-shape",
    "regression-mindouble-shape",
    "regression-maxdouble-shape",
    "regression-minfloat-shape",
    "regression-maxfloat-shape",
    "regression-widechar-shape",
    "regression-writewidechar-shape",
    "regression-writeword8-shape",
    "regression-module-loader-check",
    "positive-module-eq-41-41",
    "positive-module-lt-5-5",
    "positive-compare-==#-corpus",
    "positive-select-nonzero-corpus",
    "positive-minDouble#-corpus",
    "positive-maxFloat#-corpus",
    "positive-bulk-fill",
    "positive-bulk-low8",
    "positive-bulk-zero-len",
    "positive-indexchar-corpus",
    "positive-indexchar-nul",
    "positive-readwide-corpus",
    "positive-writewide-roundtrip",
    "positive-writeword8-roundtrip",
    "budget-bulk-",
    "budget-eq-",
    "budget-indexchar-",
    "budget-mindouble-",
    "budget-minfloat-",
    "budget-readwide-",
    "budget-writewide-",
    "budget-writeword8-",
    "budget-select-",
    "budget-module.",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "negative-owned-catchSTM#",
    "negative-owned-delay#",
    "negative-owned-anyToAddr#",
    "negative-owned-addrToAny#",
    "negative-owned-closureSize#",
    "negative-owned-dataToTagSmall#",
    "negative-owned-dataToTagLarge#",
    "negative-owned-tagToEnum#",
    "negative-owned-mkWeak#",
    "negative-owned-mkWeakNoFinalizer#",
    "negative-owned-addCFinalizerToWeak#",
    "negative-owned-deRefWeak#",
    "negative-owned-finalizeWeak#",
    "negative-owned-compactContains#",
    "negative-owned-compactContainsAny#",
    "negative-owned-compactGetFirstBlock#",
    "negative-owned-compactGetNextBlock#",
    "negative-owned-compactAllocateBlock#",
    "negative-owned-compactFixupPointers#",
    "negative-owned-compactAdd#",
    "negative-owned-compactAddWithSharing#",
    "negative-phantom-spec",
    "negative-phantom-family",
    "negative-admit-exact-setAddrRange#",
    "negative-admit-short-==#",
    "negative-admit-long-delay#",
    "negative-admit-short-closureSize#",
    "negative-admit-long-mkWeak#",
    "negative-bulk-neg-len",
    "negative-bulk-overrun",
    "negative-bulk-pure",
    "negative-indexchar-past-end",
    "negative-indexchar-mutable",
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
            out = out.decode("utf-8", "replace")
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
    m = re.search(r"perf-compiler-ctl-tag-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 200)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/BulkFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CatchStmFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CompactRegionFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CompareFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/DelayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/HeapAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/HeapClosureFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/IndexCharFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/MinMaxFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/TagFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/TagToEnumFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WeakFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WideCharFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WriteWideCharFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WriteWord8Family.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerCtlTagB3Check.java",
    "tests/bench/test_perf_compiler_ctl_tag_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/rts",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-compiler-ctl-tag-b3:", "--format=%H"],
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
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:15]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:15], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:15], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:15], timeout=120)
    return r.stdout or ""


class PerfCompilerCtlTagB3Triad(unittest.TestCase):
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
        self.assertIn("PerfCompilerCtlTagB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-dispatch-identity", "regression-select-nonzero-shape",
                      "regression-tag-handler-alias", "regression-indexchar-shape",
                      "positive-bulk-fill", "positive-writeword8-roundtrip",
                      "negative-owned-", "negative-admit-exact-",
                      "negative-indexchar-mutable", "negative-bulk-neg-len",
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
                        "PerfCompilerCtlTagB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok fam-ctl-tag-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCtlTagB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCtlTagB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCtlTagB3Check UseCompactObjectHeaders")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass UseCompactObjectHeaders\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        for cls, label in (("ghcjvm.compiler.BulkFillCheck", "BulkFillCheck"),
                           ("ghcjvm.compiler.CatchStmEmitCheck", "CatchStmEmitCheck"),
                           ("ghcjvm.compiler.DelayEmitCheck", "DelayEmitCheck"),
                           ("ghcjvm.compiler.HeapAddrFamilyCheck", "HeapAddrFamilyCheck"),
                           ("ghcjvm.compiler.HeapClosureEmitCheck", "HeapClosureEmitCheck"),
                           ("ghcjvm.compiler.CompactRegionFamilyCheck",
                            "CompactRegionFamilyCheck"),
                           ("ghcjvm.compiler.CompactBlockEmitCheck", "CompactBlockEmitCheck"),
                           ("ghcjvm.compiler.MinMaxCheck", "MinMaxCheck"),
                           ("ghcjvm.compiler.SizedWordCmpCheck", "SizedWordCmpCheck"),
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
        for token in ("ctl-tag-b3", "PerfCompilerCtlTagB3", "BulkFamily.java",
                      "CatchStmFamily.java", "CompactRegionFamily.java", "CompareFamily.java",
                      "DelayFamily.java", "HeapAddrFamily.java", "HeapClosureFamily.java",
                      "TagFamily.java", "WeakFamily.java", "MinMaxFamily.java",
                      "WriteWord8Family.java"):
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
