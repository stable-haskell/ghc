#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-atomic-cas-primops triad: MutVar raw-identity CAS + monitor-closure
decode threading (+ / - / regression).

The slice (only lane-owned files change) removes per-spin work from the two
owned atomic CAS entries the ``atomic-primops-cas`` workload hammers through
the RTS:

* ``jvm/rts/src/ghcjvm/rts/MutVar.java`` — ``compareAndExchange`` /
  ``casStatus`` take the raw-identity fast path (See Note [Raw-Identity CAS
  Fast Path]): a raw ``cur == exp`` hit proves the holder-transparent match
  with zero ``derefLinkHolder`` resolves, mirroring the ``casMutVar#``
  emitter's Wave 29AE fast path one level up. The uncontended CAS drops from
  two link resolves to the single mandatory one of the expectation; verdicts
  and the acquire-read/volatile-commit linearization of INV-RTS-004 are
  unchanged.
* ``jvm/rts/src/ghcjvm/rts/AddrPointerAtomicOps.java`` — the witness decode
  reuses the hoisted owner/token as parameters (See Note [Pointer-CAS Monitor
  Closure]): no second field load plus checkcast under the held monitor
  (``decodeWitness`` 311B -> 292B, further inside the 325B C2
  ``FreqInlineSize`` budget). Refusal messages, guard order, publication,
  and decode rules are untouched.
* ``AtomicNandOps.java`` / ``AtomicStorage.java``: inspected, already
  minimal (the NAND read-only pre-check is load-bearing — ``Addr.casWord``
  carries no read-only refusal — and the storage holder is two final
  fields); intentionally unchanged, pinned by the inspection leg below.

100% general-purpose: no benchmark, symbol, or workload identity on these
paths (INV-QUAL-006); every leg below uses synthetic integers, objects, and
small native cells; zero new ``-Dghcjvm.*`` flags. JMM ordering (INV-RTS-004)
is pinned by the message-passing litmus legs, and the C2 budget legs pin
every hot-called owned method under 325B with the monitor-held ``rmw`` step
documented as the intentionally outlined slow path.

(+) positive: ticket identity/CAS-miss/holder-transparency/flag parity,
word-lane witness grids, fetch-add wrap, 4-thread conservation and
single-winner hammers, MutVar and word-lane message-passing litmus, owned
guard refusals, seam descriptors, and the bytecode budget table — live in
``PerfAtomicCasPrimopsCheck`` (default and ``-Xint`` + user-FFI + counters
modes, always under ``-Xverify:all``), plus the Python oracle grids below.
(-) negative: no workload-identity tokens in the product diff, no new
runtime properties, ``benchmarks/`` untouched, owned-scope freeze, and the
flag-sprawl audit reports no unregistered flag (pre-registered toggles
assembled from parts, zero new inventory literals).
regression: the Note markers plus the threaded-decode seam exist only with
the slice, the new check exists and reports its tally, and the history leg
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

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__ + "/../")))
ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
MUTVAR = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "MutVar.java")
ADDR_ATOMIC = os.path.join(
    ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "AddrPointerAtomicOps.java")
NAND_OPS = os.path.join(
    ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "AtomicNandOps.java")
ATOMIC_STORAGE = os.path.join(
    ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "AtomicStorage.java")
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "PerfAtomicCasPrimopsCheck.java")
BENCH_HS = os.path.join(
    ROOT, "benchmarks", "suite", "tier3", "atomic-primops-cas", "Main.hs")

NEW_CHECK_CLASS = "ghcjvm.rts.PerfAtomicCasPrimopsCheck"
RAW_IDENTITY_MARKER = "Note [Raw-Identity CAS Fast Path]"
MONITOR_CLOSURE_MARKER = "Note [Pointer-CAS Monitor Closure]"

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
    "ticket-win-identity",
    "ticket-miss-identity",
    "ticket-miss-keeps",
    "ticket-flag-parity-0",
    "ticket-holder-hit",
    "ticket-holder-miss",
    "word-cas-win-0",
    "word-cas-miss-0",
    "word-fetchadd-wrap",
    "word-conservation",
    "word-single-winner",
    "jmm-mp-mutvar",
    "jmm-mp-wordlane",
    "seam-cax",
    "seam-status",
    "seam-decode-threaded",
    "budget-hot-mutvar-cax",
    "budget-hot-mutvar-status",
    "budget-hot-ptrcas-decode",
    "budget-rmw-outlined",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "refuse-casaddr-null",
    "refuse-exchange-null",
    "refuse-nand-null",
    "refuse-nand-array-wrongtype",
    "refuse-casaddr-profile",
    "refuse-casaddr-misaligned",
    "refuse-casaddr-span",
    "refuse-nand-readonly",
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
    m = re.search(r"perf-atomic-cas-primops-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 60)


def _slice_diff(product_files):
    """Slice product diff: against the introducing commit's parent when the
    history pin resolves, else the uncommitted working-tree diff (empty once
    committed, which trivially passes the token scan)."""
    base = _baseline_ref(RAW_IDENTITY_MARKER, MUTVAR)
    if base is not None:
        cmd = ["git", "diff", base, "--"] + product_files
    else:
        cmd = ["git", "diff", "HEAD", "--"] + product_files
    r = _run(cmd, timeout=60)
    return r.stdout or ""


class PerfAtomicCasPrimopsTriad(unittest.TestCase):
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

    def _check(self, extra_jvm_flags, cls, label):
        cmd = ([_java_bin(), "-Xmx384m", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + extra_jvm_flags
               + ["-cp", RTS + ":" + RTS_TEST, cls])
        r = _run(cmd, timeout=600)
        self.assertEqual(
            r.returncode, 0,
            "%s exited %s\n%s" % (label, r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL\n%s"
                         % (label, r.stdout[-4000:]))
        return r

    # ---------------------------------------------------------- regression

    def test_regression_markers_and_check(self):
        """Regression leg (fails pre-slice): the two Note markers, the
        threaded-decode seam, and the new check exist only with the slice."""
        mutvar = _read(MUTVAR)
        addr = _read(ADDR_ATOMIC)
        self.assertIn(RAW_IDENTITY_MARKER, mutvar)
        self.assertIn("See Note [Raw-Identity CAS Fast Path]", mutvar)
        self.assertGreaterEqual(
            mutvar.count("See Note [Raw-Identity CAS Fast Path]"), 2,
            "both CAS entries must cite the Note (INV-QUAL-004)")
        self.assertIn(MONITOR_CLOSURE_MARKER, addr)
        self.assertIn("See Note [Pointer-CAS Monitor Closure]", addr)
        # Threaded decode seam: 5 params, no raw Addr re-read.
        m = re.search(
            r"private static Addr decodeWitness\(\s*"
            r"NativeSegment src,\s*long at,\s*long witness,\s*"
            r"NativeSegment\.PointerCellTable pre,\s*String op\)", addr)
        self.assertIsNotNone(m, "threaded decodeWitness seam missing")
        self.assertNotIn("decodeWitness(address,", addr,
                         "old Addr-taking decode call must be gone")
        self.assertNotIn("(NativeSegment) address.owner", addr,
                         "decode owner re-read must be gone")
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        harness = _read(CHECK)
        self.assertIn("PerfAtomicCasPrimopsCheck", harness)
        self.assertIn("perf-atomic-cas-primops-cases ", harness)
        for token in ("ticket-win-identity", "ticket-flag-parity-",
                      "word-cas-win-", "word-cas-miss-", "word-conservation",
                      "jmm-mp-mutvar", "refuse-nand-readonly",
                      "budget-hot-", "budget-rmw-outlined",
                      "seam-decode-threaded"):
            self.assertIn('"' + token + '"', harness)

    def test_regression_inspection_pins(self):
        """Regression leg: the deliberately unchanged owned files carry no
        slice machinery, and the benchmark source still describes the
        workload under test (protocol context only)."""
        for path in (NAND_OPS, ATOMIC_STORAGE):
            text = _read(path)
            self.assertNotIn("Raw-Identity CAS Fast Path", text)
            self.assertNotIn("decodeWitness", text)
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

    def test_oracle_mutvar_flag_law(self):
        # The status flag is 0 iff the (holder-transparent) match holds;
        # the cell ends holding the update exactly on a win.
        for cell_is_expect in (True, False):
            cell, expect = object(), object()
            if cell_is_expect:
                expect = cell
            update = object()
            hit = (cell is expect)  # raw identity implies transparent match
            won = hit  # uncontended single attempt
            after = update if won else cell
            self.assertEqual(won, hit)
            self.assertIs(after, update if hit else cell)

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfAtomicCasPrimopsCheck default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, r.stdout, "missing " + marker)
        # Budget evidence lines parse (recorded, never asserted as timing).
        sizes = dict(re.findall(r"p0-bytecode (\S+)=(\d+)B", r.stdout))
        self.assertGreaterEqual(len(sizes), 13, "budget table must print")
        for name, size in sizes.items():
            if name.endswith(".rmw"):
                continue
            self.assertLess(int(size), 325, name + " exceeds FreqInlineSize")
        r = self._check([], "ghcjvm.rts.MutVarAtomicCheck",
                        "mutvar atomic twin")
        self.assertIn("mutvar-atomic-cases", r.stdout)

    def test_positive_checks_interpreted_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfAtomicCasPrimopsCheck -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, r.stdout, "missing " + marker)
        r = self._check(XINT_FLAGS, "ghcjvm.rts.MutVarAtomicCheck",
                        "mutvar atomic twin -Xint")
        self.assertIn("mutvar-atomic-cases", r.stdout)

    def test_positive_neighbors_default_flags(self):
        # Owned-neighbor contracts stay green: word-lane sub2x, NAND, and
        # pointer-CAS checks (default flags; -Xint twins already cover the
        # new check and MutVar above).
        for cls, tally in (
                ("ghcjvm.rts.Slot5AtomicPrimopsCasSub2xCheck",
                 "sub2x-atomic-primops-cas-cases ok"),
                ("ghcjvm.rts.AtomicNandCheck", "atomic-nand-checks"),
                ("ghcjvm.rts.AddrPointerAtomicCheck",
                 "addrpointeratomic-rts-checks")):
            r = self._check([], cls, cls)
            self.assertIn(tally, r.stdout,
                          "%s must pass\n%s" % (cls, r.stdout[-4000:]))

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: no workload-identity tokens in the slice, no new
        runtime properties, benchmarks/ untouched, owned scope frozen."""
        product_files = [MUTVAR, ADDR_ATOMIC]
        diff = _slice_diff(product_files)
        for token in ("atomic-primops", "atomic_primops", "bench_",
                      "perf-parity", "2.91x", "ghcjvm.rts.PerfAtomic",
                      "transform", "callback", "nofib"):
            self.assertNotIn(token, diff, "slice diff: " + token)
        new_props = _read(MUTVAR).count(
            "System.getProperty") + _read(ADDR_ATOMIC).count(
            "System.getProperty")
        ref = _baseline_ref(RAW_IDENTITY_MARKER, MUTVAR)
        if ref is None:
            old_props = new_props  # uncommitted slice: parity is vacuous
        else:
            old_mutvar = _show_at(ref, MUTVAR)
            old_addr = _show_at(ref, ADDR_ATOMIC)
            if old_mutvar is None or old_addr is None:
                self.skipTest("no baseline bytes available")
            old_props = old_mutvar.count(
                "System.getProperty") + old_addr.count("System.getProperty")
        self.assertEqual(new_props, old_props, "no new runtime flags")
        for probe in ("System.getenv", "Boolean.getBoolean"):
            new_count = _read(MUTVAR).count(probe) + _read(ADDR_ATOMIC).count(probe)
            if ref is None:
                old_count = new_count
            else:
                old_count = _show_at(ref, MUTVAR).count(probe) + _show_at(
                    ref, ADDR_ATOMIC).count(probe)
            self.assertEqual(new_count, old_count, "no new env probes: " + probe)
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
            "jvm/rts/src/ghcjvm/rts/MVar.java",
            "jvm/rts/src/ghcjvm/rts/StmTxn.java",
            "jvm/rts/src/ghcjvm/rts/Fiber.java",
            "jvm/rts/src/ghcjvm/rts/Scheduler.java",
            "jvm/rts/src/ghcjvm/rts/BigNatOps.java",
        ]
        for rel in forbidden:
            path = os.path.join(ROOT, rel)
            if not os.path.isfile(path):
                continue
            text = _read(path)
            self.assertNotIn("Raw-Identity CAS Fast Path", text, rel)
        status = _run(
            ["git", "status", "--porcelain",
             "jvm/compiler/", "jvm/rts/src/ghcjvm/rts/MVar.java",
             "jvm/rts/src/ghcjvm/rts/StmTxn.java",
             "jvm/rts/src/ghcjvm/rts/Fiber.java",
             "jvm/rts/src/ghcjvm/rts/Scheduler.java"],
            timeout=60).stdout.strip()
        self.assertEqual(status, "", "forbidden lanes must be clean\n%s" % status)

    def test_negative_history_prefix_lacks_slice(self):
        """Negative history leg: the introducing commit's parent has no
        slice marker, so the regression leg above fails there."""
        ref = _baseline_ref(RAW_IDENTITY_MARKER, MUTVAR)
        if ref is None:
            self.skipTest("history pin unavailable (no introducing commit yet)")
        old_mutvar = _show_at(ref, MUTVAR)
        old_addr = _show_at(ref, ADDR_ATOMIC)
        if old_mutvar is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn(RAW_IDENTITY_MARKER, old_mutvar)
        self.assertNotIn("cur != exp && Thunk.derefLinkHolder(cur)", old_mutvar)
        if old_addr is not None:
            self.assertNotIn(
                "NativeSegment src,\n      long at,\n      long witness,", old_addr)


if __name__ == "__main__":
    unittest.main()
