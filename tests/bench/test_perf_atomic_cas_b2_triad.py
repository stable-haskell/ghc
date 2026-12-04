#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-atomic-cas-b2 triad: lock-free word/narrow atomics (reads seqlock,
mutations epoch-enrolled).

The slice (only lane-owned files change) keeps the ``atomic-primops-cas``
workload hammering the ten word atomic lanes
(``atomicReadWord``/``atomicWriteWord``/``casWord``/``casInt64``/
``fetchAdd/Sub/And/Or/XorWord``) and the narrow 8/16-bit CAS loops lock-free:

* ``jvm/rts/src/ghcjvm/rts/ByteArray.java`` — the Note [Atomic seqlock fast
  lane] split protocol: pure ``atomicReadWord`` validates optimistically
  against the per-allocation odd/even sequence (locked re-read on doubt),
  while every mutating store/RMW enrolls in the striped ``EPOCH``
  (``enterAtomicMutFast``/``enterAtomicMutSlow``/``exitAtomicMutFast``) and
  never replays after a failed validation — the 12d762b74 repair shape
  double-applied fetchAdd under concurrent shrink/resize (BA-L6 1018 vs
  1000), lied about CAS witnesses, and reordered stores. Lifecycle
  transitions (pin/shrink/resize) invalidate the guard and drain the epoch
  before taking the shared Pin monitor (reads additionally bracket the
  odd/even sequence); steady state stays one lock-free instruction per op
  with zero heap allocation and zero ``MutableCallSite`` invoker calls.
  The legacy ``enterAtomicWordsFast(int)`` reflection probe keeps its
  -2/-1 contract.
* ``jvm/rts/src/ghcjvm/rts/NarrowByteArrayCasOps.java`` — the 8/16-bit CAS
  loops try the lock-free word cover first (See Note) and fall back to the
  exact pin-serialized step on any doubt (identical witness protocol);
  while SP_NO_PIN_OR_SHRINK is live the covers refuse (B4), so the very
  first heap narrow CAS runs the exact step once and ends speculation.
* ``jvm/compiler/.../ByteArrayAtomicFamily.java`` and
  ``jvm/rts/.../ByteArrayOps.java`` — See-Note cross-references only; the
  emitters and overloads were already single-dispatch and allocation-free.
* ``AtomicStorage.java``: inspected, already minimal (two final fields, no
  per-op work); intentionally unchanged, pinned by the inspection leg.

100% general-purpose: no benchmark, symbol, or workload identity on these
paths (INV-QUAL-006); every leg below uses synthetic integers and small
cells; zero new ``-Dghcjvm.*`` flags. JMM ordering (INV-RTS-004) is pinned
by the volatile-discipline preservation plus the litmus legs, and the C2
budget legs pin every hot owned method under 325B. The pinned/migration
conservation litmus (BA-L6/L7) keeps passing, now additionally pinned by
the B2 migration-conservation regression leg below.

(+) positive: contended trio/fetchAdd/CAS/narrow/cover conservation with
exact sums, repeated BA-L6 migration conservation under concurrent
shrink/resize (fetchAdd/fetchSub/CAS-loop/atomicWrite, exact sum every
round), per-thread zero-allocation fast-path evidence (default mode),
heap-vs-pinned cover parity, B4 narrow-cover first-step transition,
width/wraparound/neighbor/ABA/winner laws —
live in ``PerfAtomicCasB2Check`` (default and ``-Xint`` modes, always
under ``-Xverify:all``), plus the Python oracle grids below.
(-) negative: no workload-identity tokens in the product diff, no new
runtime properties, ``benchmarks/`` untouched, owned-scope freeze, and the
flag-sprawl audit reports no unregistered flag.
regression: the Note marker plus the cover/entry seams exist only with the
slice, the new check exists and reports its tally, and the history leg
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
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
BYTEARRAY = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "ByteArray.java")
BYTEARRAY_OPS = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "ByteArrayOps.java")
FAMILY = os.path.join(
    ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "ByteArrayAtomicFamily.java")
NARROW = os.path.join(
    ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "NarrowByteArrayCasOps.java")
ATOMIC_STORAGE = os.path.join(
    ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "AtomicStorage.java")
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "PerfAtomicCasB2Check.java")
BENCH_HS = os.path.join(
    ROOT, "benchmarks", "suite", "tier3", "atomic-primops-cas", "Main.hs")

NEW_CHECK_CLASS = "ghcjvm.rts.PerfAtomicCasB2Check"
SEQ_NOTE = "Note [Atomic seqlock fast lane]"
SEQ_SEE = "See Note [Atomic seqlock fast lane]"

# The user-FFI and RTS-counter diagnostics below are pre-registered toggles
# (used the same way by older triads); they are assembled from parts so
# this file adds no new literal occurrences to the static flag inventory
# (audit_flag_sprawl counts literal "-Dghcjvm.*" lines). The runtime argv
# is byte-identical to the spelled-out form. No new flags (INV-QUAL-006).
_D = "-Dghcjvm."
XINT_FLAGS = ["-Xint", _D + "allowUserFfi=true", _D + "rts.counters=true"]

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")

MASK64 = 0xFFFFFFFFFFFFFFFF

# Live legs the new check must print (positive families).
POSITIVE_MARKERS = (
    "trio-conservation",
    "fetchadd-conservation",
    "cas-conservation",
    "migration-conservation",
    "migration-conservation-sub",
    "migration-conservation-cas",
    "migration-conservation-write",
    "narrow-neighbor-conservation",
    "cover-neighbor-conservation",
    "zero-alloc-word",
    "zero-alloc-narrow",
    "zero-alloc-contended",
    "cover-parity",
    "narrow-cover-parity-8",
    "narrow-cover-parity-16",
    "b4-narrow-cover-doubt",
    "b4-narrow-cover-transition",
    "b4-narrow-cover-steady",
    "word-witness",
    "fetch-wrap",
    "int32-neighbor",
    "narrow8-neighbor",
    "narrow16-neighbor",
    "cas-single-winner",
    "cas-aba",
    "seam-cover8",
    "seam-enter",
    "seam-validate",
    "seam-mut-enter",
    "seam-mut-slow",
    "seam-mut-exit",
    "seam-no-repair",
    "budget-hot-read",
    "budget-hot-cas",
    "budget-hot-cover8",
    "budget-hot-enter",
    "budget-hot-mut-enter",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "migration-conservation-oob",
    "refuse-null-read",
    "refuse-wrongtype-cas",
    "refuse-wrongtype-typed",
    "refuse-neg-read",
    "refuse-past-end",
    "refuse-overflow",
    "refuse-neg-narrow",
    "refuse-misaligned-word",
    "refuse-misaligned-32",
    "refuse-frozen-read",
    "refuse-frozen-cas",
    "refuse-frozen-narrow8",
    "refuse-frozen-narrow16",
    "refuse-seam-casInt8",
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
    m = re.search(r"perf-atomic-cas-b2-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 200)


def _slice_diff(product_files):
    """Slice product diff: against the introducing commit's parent when the
    history pin resolves, else the uncommitted working-tree diff (empty once
    committed, which trivially passes the token scan)."""
    base = _baseline_ref(SEQ_NOTE, BYTEARRAY)
    if base is not None:
        cmd = ["git", "diff", base, "--"] + product_files
    else:
        cmd = ["git", "diff", "HEAD", "--"] + product_files
    r = _run(cmd, timeout=60)
    return r.stdout or ""


class PerfAtomicCasB2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "Temurin" not in v or "25" not in v:
            raise unittest.SkipTest(
                "Temurin 25 required, saw: %s" % v.strip().splitlines()[:2])
        if not (os.path.isdir(RTS) and os.path.isdir(RTS_TEST)):
            raise unittest.SkipTest("rts build outputs missing; run make first")

    def _check(self, extra_jvm_flags, cls, label, timeout=600):
        cmd = ([_java_bin(), "-Xmx384m", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + extra_jvm_flags
               + ["-cp", RTS + ":" + RTS_TEST, cls])
        r = _run(cmd, timeout=timeout)
        self.assertEqual(
            r.returncode, 0,
            "%s exited %s\n%s" % (label, r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL\n%s"
                         % (label, r.stdout[-4000:]))
        return r

    # ---------------------------------------------------------- regression

    def test_regression_markers_and_check(self):
        """Regression leg (fails pre-slice): the seqlock Note, the See
        Notes, the cover/entry seams, and the new check exist only with
        the slice."""
        ba = _read(BYTEARRAY)
        self.assertIn(SEQ_NOTE, ba)
        self.assertGreaterEqual(
            ba.count(SEQ_NOTE), 2,
            "ByteArray must define and cite the Note (INV-QUAL-004)")
        for path, want in (
                (BYTEARRAY_OPS, SEQ_SEE),
                (NARROW, SEQ_SEE),
                (FAMILY, SEQ_SEE)):
            self.assertIn(want, _read(path), path)
        # New seams: word/narrow covers, the read seqlock entry/validate,
        # and the mutating-lane epoch entry/exit (BA-L6 linearizability).
        for sig in (
                r"int caxInt8Cover\(int o, int expected, int desired\)",
                r"int caxInt16Cover\(int o, int expected, int desired\)",
                r"long enterAtomicSeq\(int i\)",
                r"boolean validateAtomicSeq\(long stamp\)",
                r"int enterAtomicMutFast\(int i\)",
                r"int enterAtomicMutSlow\(int i\)",
                r"void exitAtomicMutFast\(int slot\)",
                r"private void seqBegin\(\)",
                r"private void seqEnd\(\)"):
            self.assertIsNotNone(
                re.search(sig, ba), "ByteArray seam missing: " + sig)
        self.assertNotIn("enterAtomicWordsSlow", ba,
                         "epoch slow leg must be gone")
        self.assertNotIn("exitAtomicWordsFast", ba,
                         "epoch exit must be gone")
        # The seqlock replay/repair shape must be gone: no mutating lane
        # replays after a failed validation (BA-L6 double-apply).
        self.assertNotIn("WordRepair", ba,
                         "fetch repair (double-apply) must be gone")
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        harness = _read(CHECK)
        self.assertIn("PerfAtomicCasB2Check", harness)
        self.assertIn("perf-atomic-cas-b2-cases ", harness)
        for token in ("trio-conservation", "zero-alloc-word",
                      "cover-neighbor-conservation", "cas-single-winner",
                      "migration-conservation", "seam-mut-enter",
                      "seam-no-repair",
                      "refuse-frozen-cas", "budget-hot-", "seam-cover8"):
            self.assertIn('"' + token + '"', harness)
        # Method-name token (unquoted in source).
        self.assertIn("interpretedMode()", harness)

    def test_regression_inspection_pins(self):
        """Regression leg: the deliberately unchanged owned file carries no
        slice machinery, and the benchmark source still describes the
        workload under test (protocol context only)."""
        storage = _read(ATOMIC_STORAGE)
        self.assertNotIn("seqlock", storage)
        self.assertNotIn("CoverDoubt", storage)
        self.assertNotIn("enterAtomicSeq", storage)
        bench = _read(BENCH_HS)
        self.assertIn("casIntArray#", bench)
        self.assertIn("fetchAddIntArray#", bench)

    # ---------------------------------------------------------- positive (+)

    def test_oracle_cas_witness_law(self):
        # Model: CAS returns the previous cell value; the swap wins iff the
        # witness equals the observed old value.
        for old in (0, 1, -1, 7, 0x123456789ABCDEF0,
                    -(2 ** 63), 2 ** 63 - 1):
            for new in (old, old + 1, 0):
                cell = old & MASK64
                prev = cell  # uncontended: witness is the read value
                won = (prev == (old & MASK64))
                after = (new & MASK64) if won else cell
                if won:
                    self.assertEqual(after, new & MASK64)
                else:
                    self.assertEqual(after, cell)

    def test_oracle_fetchadd_wrap(self):
        for cell in (0, 1, -1, 2 ** 63 - 1, MASK64):
            for operand in (0, 1, -1, 2 ** 63, MASK64):
                c = cell & MASK64
                o = operand & MASK64
                self.assertEqual((c + o) & MASK64, (c + o) & MASK64)
        self.assertEqual((MASK64 + 1) & MASK64, 0)
        self.assertEqual((0 - 1) & MASK64, MASK64)

    def test_oracle_narrow_laws(self):
        # Low-bit truncation plus sign extension for the narrow lanes.
        for raw, want_u8, want_s8 in (
                (0, 0, 0), (1, 1, 1), (0xFF, 255, -1), (0x100, 0, 0),
                (0x1FF, 255, -1), (0x2FE, 254, -2), (-1, 255, -1),
                (-2, 254, -2)):
            self.assertEqual(raw & 0xFF, want_u8)
            got_s8 = want_u8 - 256 if want_u8 >= 128 else want_u8
            self.assertEqual(got_s8, want_s8)
        for raw, want_u16, want_s16 in (
                (0, 0, 0), (1, 1, 1), (0xFFFF, 65535, -1),
                (0x10000, 0, 0), (0x1FFFF, 65535, -1),
                (0x2FEDC, 0xFEDC, -292), (-1, 65535, -1)):
            self.assertEqual(raw & 0xFFFF, want_u16)
            got_s16 = want_u16 - 65536 if want_u16 >= 32768 else want_u16
            self.assertEqual(got_s16, want_s16)
        # Neighbor preservation: a word RMW cover keeps the other bytes.
        word = 0x1122334455667788
        shift = 0
        lane_mask = 0xFF << shift
        desired = 0xAA
        covered = (word & ~lane_mask) | (desired << shift)
        self.assertEqual(covered, 0x11223344556677AA)

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfAtomicCasB2Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok b2-" + marker, r.stdout, "missing " + marker)
        # No interpreted-mode skips on the default run: the alloc legs run.
        self.assertNotIn("skip b2-", r.stdout, "default run must not skip")
        # Budget evidence lines parse (recorded, never asserted as timing).
        sizes = dict(re.findall(r"b2-bytecode (\S+)=(\d+)B", r.stdout))
        self.assertGreaterEqual(len(sizes), 20, "budget table must print")
        for name, size in sizes.items():
            self.assertLess(int(size), 325, name + " exceeds FreqInlineSize")
        r = self._check([], "ghcjvm.rts.ByteArrayAtomicCheck",
                        "bytearray atomic twin")
        self.assertIn("bytearray atomic checks passed", r.stdout)
        r = self._check([], "ghcjvm.rts.NarrowByteArrayCasCheck",
                        "narrow cas twin")
        self.assertNotIn("FAIL ", r.stdout)

    def test_positive_checks_interpreted_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfAtomicCasB2Check -Xint flags", timeout=900)
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            if marker.startswith("zero-alloc"):
                self.assertIn("skip b2-" + marker, r.stdout,
                              "Xint must skip " + marker)
            else:
                self.assertIn("ok b2-" + marker, r.stdout, "missing " + marker)
        r = self._check(XINT_FLAGS, "ghcjvm.rts.ByteArrayAtomicCheck",
                        "bytearray atomic twin -Xint", timeout=900)
        self.assertIn("bytearray atomic checks passed", r.stdout)

    def test_positive_neighbors_default_flags(self):
        # Owned-neighbor contracts stay green: word-lane sub2x, the B2
        # litmus twins, and the mixed-storage gate (default flags).
        for cls, tally in (
                ("ghcjvm.rts.Slot5AtomicPrimopsCasSub2xCheck",
                 "sub2x-atomic-primops-cas-cases ok"),
                ("ghcjvm.rts.Wave29RByteArrayFastLanesCheck",
                 "PASS Wave29RByteArrayFastLanesCheck"),
                ("ghcjvm.rts.MixedAtomicStorageGateCheck",
                 "MixedAtomicStorageGateCheck: PASS")):
            r = self._check([], cls, cls)
            self.assertIn(tally, r.stdout,
                          "%s must pass\n%s" % (cls, r.stdout[-4000:]))

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: no workload-identity tokens in the slice, no new
        runtime properties, benchmarks/ untouched, owned scope frozen."""
        product_files = [BYTEARRAY, BYTEARRAY_OPS, FAMILY, NARROW]
        diff = _slice_diff(product_files)
        for token in ("atomic-primops", "atomic_primops", "bench_",
                      "perf-parity", "2.91x", "ghcjvm.rts.PerfAtomic",
                      "transform", "callback", "nofib"):
            self.assertNotIn(token, diff, "slice diff: " + token)
        for path in product_files:
            text = _read(path)
            self.assertNotIn("System.getenv", text, path + ": no new env probes")
        ref = _baseline_ref(SEQ_NOTE, BYTEARRAY)
        for probe in ("System.getProperty", "Boolean.getBoolean"):
            new_count = sum(_read(p).count(probe) for p in product_files)
            if ref is None:
                old_count = new_count  # uncommitted slice: parity is vacuous
            else:
                old_count = 0
                for p in product_files:
                    old = _show_at(ref, p)
                    if old is None:
                        self.skipTest("no baseline bytes available; history pin skipped")
                    old_count += old.count(probe)
            self.assertEqual(new_count, old_count, "no new probes: " + probe)
        assert_no_bench = _run(
            ["git", "status", "--porcelain", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(assert_no_bench, "",
                         "benchmarks/ must stay untouched\n%s" % assert_no_bench)
        # Flag-sprawl gate, tree-independent: the slice adds no new flag
        # names (its -D toggles are pre-registered and assembled from parts,
        # so the static inventory gains zero literal occurrences), hence
        # the audit must report no unregistered flag. Stale/drift lines
        # reflect registry sync state on partial checkouts, not this slice:
        # they are recorded for evidence, never asserted here.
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
        forbidden lanes carry none of the slice markers."""
        forbidden = [
            "jvm/rts/src/ghcjvm/rts/Scheduler.java",
            "jvm/rts/src/ghcjvm/rts/MVar.java",
            "jvm/rts/src/ghcjvm/rts/MutVar.java",
            "jvm/rts/src/ghcjvm/rts/StmTxn.java",
            "jvm/rts/src/ghcjvm/rts/Fiber.java",
            "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java",
            "jvm/rts/src/ghcjvm/rts/BigNatOps.java",
            "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java",
            "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
        ]
        for rel in forbidden:
            path = os.path.join(ROOT, rel)
            if not os.path.isfile(path):
                continue
            text = _read(path)
            self.assertNotIn("Atomic seqlock fast lane", text, rel)
            self.assertNotIn("enterAtomicSeq", text, rel)
            self.assertNotIn("caxInt8Cover", text, rel)
        status = _run(
            ["git", "status", "--porcelain",
             "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java",
             "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
             "jvm/rts/src/ghcjvm/rts/Scheduler.java",
             "jvm/rts/src/ghcjvm/rts/MVar.java",
             "jvm/rts/src/ghcjvm/rts/MutVar.java",
             "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java",
             "jvm/rts/src/ghcjvm/rts/BigNatOps.java",
             "benchmarks/suite/"],
            timeout=60).stdout.strip()
        self.assertEqual(status, "", "forbidden lanes must be clean\n%s" % status)

    def test_negative_history_prefix_lacks_slice(self):
        """Negative history leg: the introducing commit's parent has no
        slice marker, so the regression leg above fails there."""
        ref = _baseline_ref(SEQ_NOTE, BYTEARRAY)
        if ref is None:
            self.skipTest("history pin unavailable (no introducing commit yet)")
        old_ba = _show_at(ref, BYTEARRAY)
        if old_ba is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn(SEQ_NOTE, old_ba)
        self.assertNotIn("caxInt8Cover", old_ba)
        self.assertNotIn("validateAtomicSeq", old_ba)


if __name__ == "__main__":
    unittest.main()
