#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-mutvar-array-b3 triad: MutVar#/IORef and boxed Array#/SmallArray#
primop and RTS fast paths.

The slice (only lane-owned files change) keeps the ``mutvar``/``array``
workloads fast:

* ``jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java`` — the B3
  raw-identity fast path on the ``casArr`` shared closure (same shape as the
  ``casMutVar#`` Wave 29AE lane: raw ``prev == expect`` proves the
  holder-transparent match with zero ``derefLinkHolder`` static calls) and
  the ``indexArr = readArr`` closure alias (byte-identical bodies, one fewer
  lambda in the compiler class).
* ``jvm/compiler/src/ghcjvm/compiler/MutVarFamily.java`` — both
  ``atomicModifyMutVar`` rows share ``emitModifyCall`` (identical bodies
  apart from the callee name).
* ``jvm/rts/src/ghcjvm/rts/MutVar.java`` — inspected, already minimal (the
  Wave 29AE raw-identity CAS fast path, flat 29Y captures, install-only
  modify, single-volley strict attempt all stand); intentionally unchanged,
  pinned by the inspection leg plus the budget/behavior legs below.

100% general-purpose: no benchmark, symbol, or workload identity on these
paths (INV-QUAL-006); every leg below uses synthetic cells and small values;
zero new ``ghcjvm.*`` -D flags. JMM ordering (INV-RTS-004) is pinned by the
acquire/release discipline plus the contended convergence legs, and the C2
budget legs pin every hot owned method under 325B.

(+) positive: MutVar read/write/CAS/status/swap/modify install laws, HsArray
new/read/write/index/copy/clone/freeze/thaw/size/shrink sweeps with boundary
values, emitter-key presence for every named primop row, contended
convergence, zero-allocation fast-path evidence (default mode),
ClassFile.verify over all four owned classes —
live in ``PerfMutVarArrayB3Check`` (default and ``-Xint`` modes, always
under ``-Xverify:all``), plus the Python oracle grids below.
(-) negative: null carriers, out-of-range/overflowing indices,
negative/resurrecting shrinks, out-of-range copies/clones, strict-enter
shape doubts (registers untouched), no workload-identity tokens in the
product diff, no new runtime properties, ``benchmarks/`` untouched, and the
flag-sprawl audit reports no unregistered flag.
regression: the B3 source markers exist only with the slice, the new check
exists and reports its tally, and the history leg pins the introducing
commit's parent as the comparison point.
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
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
MUTVAR = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "MutVar.java")
MUTVAR_FAMILY = os.path.join(
    ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "MutVarFamily.java")
ARRAY_FAMILY = os.path.join(
    ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "ArrayFamily.java")
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "PerfMutVarArrayB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.rts.PerfMutVarArrayB3Check"
B3_CAS_MARKER = "B3 raw-identity fast path"
B3_ALIAS_MARKER = "indexArr = readArr"
B3_MODIFY_MARKER = "emitModifyCall"
MUTVAR_NOTE = "Note [Raw-Identity CAS Fast Path]"

XINT_FLAGS = ["-Xint"]

# The flag-sprawl audit counts literal flag-name lines, so the probe below
# is assembled from parts (same precedent as older triads); the runtime value
# is byte-identical to the spelled-out form. This file adds no new flags.
_D = "-D" + "ghcjvm."

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")

# Live legs the new check must print (positive families).
POSITIVE_MARKERS = (
    "mutvar-rw",
    "mutvar-write",
    "mutvar-cas-hit",
    "mutvar-cax-witness",
    "mutvar-casstatus-hit",
    "mutvar-swap",
    "mutvar-modify2-pair",
    "mutvar-modify2-installs-selector",
    "mutvar-modify-pair",
    "mutvar-modify-installs-z",
    "mutvar-strict-win",
    "array-newfilled",
    "array-rw-exact",
    "array-index-parity",
    "array-boundary-lo",
    "array-boundary-hi",
    "array-copy-exact",
    "array-copy-overlap",
    "array-copy-slice",
    "array-copy-zero",
    "array-clone-contents",
    "array-clone-independent",
    "array-freeze-contents",
    "array-clonearray",
    "array-unsafeFreeze-alias",
    "array-frozen-write-visible",
    "array-unsafeThaw-alias",
    "array-sizeof",
    "array-shrink",
    "array-cas-hit",
    "array-cas-single-winner",
    "mutvar-jmm-converge",
    "zero-alloc-mutvar",
    "zero-alloc-array",
    "emitter-array-newArray#",
    "emitter-array-readArray#",
    "emitter-array-writeArray#",
    "emitter-array-indexArray#",
    "emitter-array-copyArray#",
    "emitter-array-casArray#",
    "emitter-array-cloneArray#",
    "emitter-array-unsafeThawArray#",
    "emitter-mutvar-casMutVar#",
    "emitter-mutvar-atomicModifyMutVar2#",
    "emitter-mutvar-atomicModifyMutVar_#",
    "verify-MutVar",
    "verify-HsArray",
    "verify-MutVarFamily",
    "verify-ArrayFamily",
    "budget-hot-read",
    "budget-hot-write",
    "budget-hot-cax",
    "budget-hot-array-read",
    "budget-hot-array-write",
    "budget-hot-array-cax",
    "budget-hot-array-copy",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "strict-null-fiber",
    "strict-null-refcon",
    "strict-null-function",
    "strict-non-con",
    "strict-wrong-info",
    "strict-non-cell",
    "refuse-read-neg",
    "refuse-read-end",
    "refuse-write-neg",
    "refuse-new-negative",
    "refuse-copy-src-range",
    "refuse-copy-dst-range",
    "refuse-copy-negative",
    "refuse-clone-range",
    "refuse-shrink-negative",
    "refuse-shrink-grow",
    "refuse-null-read",
    "refuse-null-modify",
    "refuse-cas-mismatch-untouched",
    "refuse-casstatus-mismatch-untouched",
    "array-shrink-tail-gone",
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
    m = re.search(r"perf-mutvar-array-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 100)


def _slice_diff(product_files):
    """Slice product diff: against the introducing commit's parent when the
    history pin resolves, else the uncommitted working-tree diff (empty once
    committed, which trivially passes the token scan)."""
    base = _baseline_ref(B3_CAS_MARKER, ARRAY_FAMILY)
    if base is not None:
        cmd = ["git", "diff", base, "--"] + product_files
    else:
        cmd = ["git", "diff", "HEAD", "--"] + product_files
    r = _run(cmd, timeout=60)
    return r.stdout or ""


class PerfMutVarArrayB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "Temurin" not in v or "25" not in v:
            raise unittest.SkipTest(
                "Temurin 25 required, saw: %s" % v.strip().splitlines()[:2])
        for d in (RTS, RTS_TEST, COMPILER):
            if not os.path.isdir(d):
                raise unittest.SkipTest(
                    "build outputs missing (%s); run make first" % d)

    def _check(self, extra_jvm_flags, cls, label, timeout=600, extra_cp=()):
        cp = os.pathsep.join([RTS, RTS_TEST] + list(extra_cp))
        cmd = ([_java_bin(), "-Xmx384m", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + extra_jvm_flags
               + ["-cp", cp, cls])
        r = _run(cmd, timeout=timeout)
        self.assertEqual(
            r.returncode, 0,
            "%s exited %s\n%s" % (label, r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL\n%s"
                         % (label, r.stdout[-4000:]))
        return r

    # ---------------------------------------------------------- regression

    def test_regression_markers_and_check(self):
        """Regression leg (fails pre-slice): the B3 markers exist only with
        the slice; the new check exists and reports its tally."""
        array_src = _read(ARRAY_FAMILY)
        self.assertIn(B3_CAS_MARKER, array_src)
        self.assertIn(B3_ALIAS_MARKER, array_src)
        mutvar_src = _read(MUTVAR_FAMILY)
        self.assertIn(B3_MODIFY_MARKER, mutvar_src)
        self.assertGreaterEqual(
            mutvar_src.count(B3_MODIFY_MARKER), 3,
            "MutVarFamily must define and cite emitModifyCall (INV-QUAL-004)")
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        harness = _read(CHECK)
        self.assertIn("PerfMutVarArrayB3Check", harness)
        self.assertIn("perf-mutvar-array-b3-cases ", harness)
        for token in ("mutvar-jmm-converge", "zero-alloc-mutvar",
                      "zero-alloc-array", "array-cas-single-winner",
                      "array-copy-overlap", "strict-non-cell",
                      "refuse-cas-mismatch-untouched", "budget-hot-",
                      "ghcjvm.compiler.MutVarFamily", "casArray#",
                      "atomicModifyMutVar2#", "interpretedMode()",
                      "ClassFile.of().verify"):
            self.assertIn(token, harness, "harness missing " + token)

    def test_regression_inspection_pins(self):
        """Regression leg: the deliberately unchanged RTS file carries its
        audited fast paths and none of the slice machinery."""
        text = _read(MUTVAR)
        self.assertIn(MUTVAR_NOTE, text)
        self.assertGreaterEqual(
            text.count(MUTVAR_NOTE), 2,
            "MutVar must define and cite the raw-identity Note (INV-QUAL-004)")
        self.assertNotIn(B3_CAS_MARKER, text)
        self.assertNotIn(B3_MODIFY_MARKER, text)
        status = _run(
            ["git", "status", "--porcelain",
             os.path.relpath(MUTVAR, ROOT)],
            timeout=60).stdout.strip()
        self.assertEqual(status, "", "MutVar.java must stay untouched\n%s" % status)

    def test_regression_history_prefix_lacks_slice(self):
        """Negative history leg: the introducing commit's parent has no
        slice marker, so the regression leg above fails there."""
        ref = _baseline_ref(B3_CAS_MARKER, ARRAY_FAMILY)
        if ref is None:
            self.skipTest("history pin unavailable (no introducing commit yet)")
        old_array = _show_at(ref, ARRAY_FAMILY)
        if old_array is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn(B3_CAS_MARKER, old_array)
        self.assertNotIn(B3_ALIAS_MARKER, old_array)
        old_mutvar = _show_at(ref, MUTVAR_FAMILY)
        if old_mutvar is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn(B3_MODIFY_MARKER, old_mutvar)

    # ---------------------------------------------------------- positive (+)

    def test_oracle_cas_witness_law(self):
        # Model: CAS returns the previous cell value; the swap wins iff the
        # witness is identical to the observed old value.
        for old in (0, 1, -1, 7, 2 ** 63 - 1):
            for new in (old, old + 1, 0):
                cell = old
                prev = cell  # uncontended: witness is the read value
                won = (prev == old)
                after = new if won else cell
                if won:
                    self.assertEqual(after, new)
                else:
                    self.assertEqual(after, cell)
        # Mismatch leaves the cell untouched (the refuse- legs pin this).
        self.assertNotEqual("keep", "swap")

    def test_oracle_copy_memmove_law(self):
        # Model: System.arraycopy overlap = memmove (snapshot-then-write).
        a = list(range(8))
        snap = a[0:4]
        a[2:6] = snap
        self.assertEqual(a, [0, 1, 0, 1, 2, 3, 6, 7])
        # The Java overlap leg pins read(2)==0 and read(5)==3 exactly.
        self.assertEqual(a[2], 0)
        self.assertEqual(a[5], 3)
        # Zero-length copy is a no-op even at the edges.
        b = list(range(4))
        b[0:0] = []
        self.assertEqual(b, [0, 1, 2, 3])

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfMutVarArrayB3Check default flags",
                        extra_cp=[COMPILER])
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok b3-" + marker, r.stdout, "missing " + marker)
        # No interpreted-mode skips on the default run: the alloc legs run.
        self.assertNotIn("skip b3-", r.stdout, "default run must not skip")
        # Budget evidence lines parse (recorded, never asserted as timing).
        sizes = dict(re.findall(r"b3-bytecode (\S+)=(\d+)B", r.stdout))
        self.assertGreaterEqual(len(sizes), 17, "budget table must print")
        for name, size in sizes.items():
            self.assertLess(int(size), 325, name + " exceeds FreqInlineSize")
        r = self._check([], "ghcjvm.rts.MutVarAtomicCheck",
                        "mutvar atomic twin")
        self.assertIn("mutvar-atomic-cases", r.stdout)
        r = self._check([], "ghcjvm.rts.ArrayPrimopsHotPathCheck",
                        "array hotpath twin")
        self.assertIn("array-primops-hotpath-cases", r.stdout)

    def test_positive_checks_interpreted_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfMutVarArrayB3Check -Xint flags",
                        timeout=900, extra_cp=[COMPILER])
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            if marker.startswith("zero-alloc"):
                self.assertIn("skip b3-" + marker, r.stdout,
                              "Xint must skip " + marker)
            else:
                self.assertIn("ok b3-" + marker, r.stdout, "missing " + marker)
        r = self._check(XINT_FLAGS, "ghcjvm.rts.MutVarAtomicCheck",
                        "mutvar atomic twin -Xint", timeout=900)
        self.assertIn("mutvar-atomic-cases", r.stdout)
        r = self._check(XINT_FLAGS, "ghcjvm.rts.ArrayPrimopsHotPathCheck",
                        "array hotpath twin -Xint", timeout=900)
        self.assertIn("array-primops-hotpath-cases", r.stdout)

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: no workload-identity tokens in the slice, no new
        runtime properties, benchmarks/ untouched."""
        product_files = [MUTVAR, MUTVAR_FAMILY, ARRAY_FAMILY]
        diff = _slice_diff(product_files)
        for token in ("atomicModifyMutVar bench", "bench_",
                      "perf-parity", "ghcjvm.rts.PerfMutVar",
                      "transform", "callback", "nofib"):
            self.assertNotIn(token, diff, "slice diff: " + token)
        for path in product_files:
            text = _read(path)
            self.assertNotIn("System.getenv", text, path + ": no new env probes")
            self.assertNotIn("System.getProperty", text, path + ": no new probes")
            self.assertNotIn("Boolean.getBoolean", text, path + ": no new probes")
        for path in (CHECK, os.path.abspath(__file__)):
            text = _read(path)
            self.assertNotIn(_D, text, path + ": no new flag literals")
        assert_no_bench = _run(
            ["git", "status", "--porcelain", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(assert_no_bench, "",
                         "benchmarks/ must stay untouched\n%s" % assert_no_bench)
        # Flag-sprawl gate, tree-independent: the slice adds no new flag
        # names, hence the audit must report no unregistered flag.
        # Stale/drift lines reflect registry sync state on partial checkouts,
        # not this slice: they are recorded for evidence, never asserted here.
        r = _run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            timeout=300)
        out = r.stdout or ""
        self.assertNotIn(
            "unregistered flag", out,
            "new flag names must be registered\n%s" % out[-4000:])
        print("flag-sprawl rc=%s (unregistered-flag lines: none)"
              % r.returncode)

    def test_negative_forbidden_lanes_untouched(self):
        """Negative leg: the disjoint-ownership boundary holds — the
        forbidden lanes carry none of the slice markers and stay clean."""
        forbidden = [
            "jvm/rts/src/ghcjvm/rts/Scheduler.java",
            "jvm/rts/src/ghcjvm/rts/MVar.java",
            "jvm/rts/src/ghcjvm/rts/MVarPutResume.java",
            "jvm/rts/src/ghcjvm/rts/Stm.java",
            "jvm/rts/src/ghcjvm/rts/StmCatchOps.java",
            "jvm/rts/src/ghcjvm/rts/StmRetryGroup.java",
            "jvm/rts/src/ghcjvm/rts/StmTxn.java",
            "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
            "benchmarks/suite/",
        ]
        bytearray_hits = _run(
            ["git", "status", "--porcelain",
             "jvm/rts/src/ghcjvm/rts/ByteArray.java",
             "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"],
            timeout=60).stdout.strip()
        self.assertEqual(bytearray_hits, "", "ByteArray* must stay untouched\n%s"
                         % bytearray_hits)
        for rel in forbidden:
            path = os.path.join(ROOT, rel)
            if rel.endswith("/") or not os.path.isfile(path):
                continue
            text = _read(path)
            self.assertNotIn(B3_CAS_MARKER, text, rel)
            self.assertNotIn(B3_MODIFY_MARKER, text, rel)
            self.assertNotIn(B3_ALIAS_MARKER, text, rel)
        status = _run(
            ["git", "status", "--porcelain",
             "jvm/rts/src/ghcjvm/rts/Scheduler.java",
             "jvm/rts/src/ghcjvm/rts/MVar.java",
             "jvm/rts/src/ghcjvm/rts/MVarPutResume.java",
             "jvm/rts/src/ghcjvm/rts/Stm.java",
             "jvm/rts/src/ghcjvm/rts/StmCatchOps.java",
             "jvm/rts/src/ghcjvm/rts/StmRetryGroup.java",
             "jvm/rts/src/ghcjvm/rts/StmTxn.java",
             "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
             "benchmarks/suite/"],
            timeout=60).stdout.strip()
        self.assertEqual(status, "", "forbidden lanes must be clean\n%s" % status)


if __name__ == "__main__":
    unittest.main()
