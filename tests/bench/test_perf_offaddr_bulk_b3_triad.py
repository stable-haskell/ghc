#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-parity-b3 triad: Addr#/OffAddr# arithmetic, bulk scan/copy, lane parity.

The B3-BULK slice keeps every emitter shape unchanged (the five OffAddr*
families and AddrAddFamily stay single-call) and moves the hot-path wins
into the RTS helpers they lower to: a word-SWAR bulk ``memchr``, single
static bulk span transfers, single-capability fast paths closing the
16-bit / wide-char / byte-offset lane gaps, same-operation open-segment
folding in the copy rows, and validation-trimmed compare/minus/rem words
(INV-FFI-001/002: every null/OOB/overflow refusal stays fail-closed with
identical types).

What was verified live during this slice (Temurin 25, ``-Xverify:all``):

* ``PerfOffAddrBulkB3Check`` runs 3946 legs and passes in three modes:
  default flags, ``-Xint``, and ``-Dghcjvm.allowUserFfi=true``. Each leg
  runs twice per JVM: once on the single-capability fast paths and once
  after ``invalidateSingleCapability`` on the unchanged legacy sequences.
* The in-check bulk-vs-scalar evidence line prints both timings
  (``memchr-bulk-ns-per-scan`` vs ``scalar-ref-ns-per-scan``); the wall
  comparison is evidence only (shared-host noise), the oracle equality
  is the hard leg.
* Retained emitter gates ``AddrArithCheck`` / ``AddrCmpCheck`` /
  ``AddrCopyCheck`` (family mode) plus the RTS lane/pointer checks still
  pass in default and ``-Xint`` modes.

INV-QUAL-007 triad mapping:

* regression: the B3-BULK shape exists only with the slice (marker +
  method-shape legs fail pre-slice via ``git show``); every arith/cmp/
  copy/scan leg pins old-vs-new behavior; the introducing commit's
  parent lacks the markers.
* positive (+): valid general behavior — wraparound minus / unsigned rem
  against BigInteger oracles, unsigned ordering, same-owner native words,
  fused-Plus and 2-lane equivalence, lawful copies (exact, overlapping
  memmove both directions, STATIC+NUL, zero-length end-exact), full
  8/16/32/64-bit round-trips at aligned and unaligned bases, char/widechar
  rules, memchr hit/miss/NUL/truncation legs, and the retained checks on
  all flag modes.
* negative (-): fail-closed behavior — OOB/overflow/closed/profile/
  read-only/span refusals with exact exception types, refusal-before-
  mutation on copies, null/non-address carriers, no new runtime flags,
  benchmarks/ untouched, the flag-sprawl registry in sync, and the
  slice confined to its owned files.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")
ADDR = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "Addr.java")
ADDR_COPY = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "AddrCopyOps.java")
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "PerfOffAddrBulkB3Check.java")
FAMILIES = (
    "AddrAddFamily",
    "OffAddrFamily",
    "OffAddr64Family",
    "OffAddr32ByteFamily",
    "OffAddr16Family",
)

NEW_CHECK_CLASS = "ghcjvm.rts.PerfOffAddrBulkB3Check"

B3_MARKERS = (
    "B3-BULK",
    "memchrNativeBulk",
    "memchrStaticScan",
    "memchrSwarHit",
    "wordBitsValidated",
)

ALLOWED_FILES = frozenset({
    "docs/reports/flag-sprawl-registry.json",
    "jvm/rts/src/ghcjvm/rts/Addr.java",
    "jvm/rts/src/ghcjvm/rts/AddrCopyOps.java",
    "jvm/compiler/src/ghcjvm/compiler/AddrAddFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/OffAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/OffAddr64Family.java",
    "jvm/compiler/src/ghcjvm/compiler/OffAddr32ByteFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/OffAddr16Family.java",
    "jvm/rts/test/ghcjvm/rts/PerfOffAddrBulkB3Check.java",
    "tests/bench/test_perf_offaddr_bulk_b3_triad.py",
})

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")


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


def _show_at(rev, path):
    rel = os.path.relpath(path, ROOT)
    try:
        r = subprocess.run(
            ["git", "show", "%s:%s" % (rev, rel)],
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


def _tally_ok(text, tally):
    return ("FAIL " not in text) and (tally in text)


def _added_lines(diff):
    out = []
    for line in diff.splitlines():
        if line.startswith("+") and not line.startswith("+++"):
            out.append(line[1:])
    return "\n".join(out)


class PerfOffAddrBulkB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "25" not in v:
            raise unittest.SkipTest(
                "JDK 25 required, saw: %s" % v.strip().splitlines()[:2])
        for d in (RTS, RTS_TEST, COMPILER, COMPILER_TEST):
            if not os.path.isdir(d):
                raise unittest.SkipTest(
                    "build outputs missing (need %s); run make first" % d)

    def _check(self, extra_jvm_flags, cls, args=(), label="", timeout=600,
               cp=None):
        if cp is None:
            cp = RTS + ":" + RTS_TEST
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + extra_jvm_flags
               + ["-cp", cp, cls]
               + list(args))
        r = _run(cmd, timeout=timeout)
        self.assertEqual(
            r.returncode, 0,
            "%s exited %s\n%s" % (label or cls, r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL\n%s"
                         % (label or cls, r.stdout[-4000:]))
        return r

    # ---------------------------------------------------------- regression

    def test_marker_and_check_exist(self):
        """Regression leg 1 (fails pre-slice): the B3-BULK shape and the
        new check exist only with the slice."""
        addr = _read(ADDR)
        for marker in B3_MARKERS:
            self.assertIn(marker, addr, "Addr.java must contain " + marker)
        copy = _read(ADDR_COPY)
        self.assertIn("B3-BULK", copy, "AddrCopyOps.java must contain B3-BULK")
        self.assertIn("segmentOpen()", copy)
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        body = _read(CHECK)
        for leg in ("addr-arith", "addr-cmp", "addr-copy", "offaddr-lanes",
                    "bulk-scan", '"fast"', '"legacy"',
                    "memchr-bulk-ns-per-scan",
                    "perf-offaddr-bulk-b3-cases ok"):
            self.assertIn(leg, body, "new check must pin " + leg)
        for fam in FAMILIES:
            path = os.path.join(
                ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler",
                fam + ".java")
            self.assertTrue(os.path.isfile(path), fam + ".java must exist")

    def test_positive_checks_default_flags(self):
        """Positive legs, default flags: the full B3 triad plus retained
        emitter and lane checks."""
        r = self._check([], NEW_CHECK_CLASS,
                        label=r"PerfOffAddrBulkB3Check default flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-offaddr-bulk-b3-cases ok"),
            "new check must pass default flags\n%s" % r.stdout[-4000:])
        self.assertIn("fast-arith-pure-minus", r.stdout)
        self.assertIn("legacy-arith-pure-minus", r.stdout)
        self.assertIn("fast-scan-hit", r.stdout)
        self.assertIn("legacy-scan-hit", r.stdout)
        for cls, tally in (
                ("ghcjvm.compiler.AddrArithCheck", "AddrArithCheck: PASS"),
                ("ghcjvm.compiler.AddrCmpCheck", "spec shape and admission"),
                ("ghcjvm.compiler.AddrCopyCheck", "addrcopy-checks"),
                ("ghcjvm.rts.OffAddrPointerCheck", "offaddrpointer-checks"),
                ("ghcjvm.rts.Wave5AddrCopyNofibCheck", "wave5-nofib-checks")):
            cp = RTS + ":" + RTS_TEST
            if cls.startswith("ghcjvm.compiler."):
                cp = RTS + ":" + COMPILER + ":" + COMPILER_TEST
            rr = self._check([], cls, label=cls, cp=cp)
            self.assertTrue(
                _tally_ok(rr.stdout, tally),
                "%s must print %s\n%s" % (cls, tally, rr.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        """Positive legs, second flag mode: the interpreter (no C2/Graal,
        so every fast path runs uncompiled but must agree bit for bit)."""
        flags = ["-Xint"]
        r = self._check(flags, NEW_CHECK_CLASS,
                        label=r"PerfOffAddrBulkB3Check -Xint flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-offaddr-bulk-b3-cases ok"),
            "new check must pass -Xint flags\n%s" % r.stdout[-4000:])
        for cls in ("ghcjvm.compiler.AddrArithCheck",
                    "ghcjvm.compiler.AddrCmpCheck",
                    "ghcjvm.compiler.AddrCopyCheck",
                    "ghcjvm.rts.OffAddrPointerCheck"):
            cp = RTS + ":" + RTS_TEST
            if cls.startswith("ghcjvm.compiler."):
                cp = RTS + ":" + COMPILER + ":" + COMPILER_TEST
            rr = self._check(flags, cls, label=cls, cp=cp)
            self.assertNotIn("FAIL", rr.stdout,
                             "%s must pass -Xint\n%s" % (cls, rr.stdout[-4000:]))

    def test_positive_checks_user_ffi_flags(self):
        """Positive legs, third flag mode: user-FFI allowed."""
        flags = ["-Dghcjvm.allowUserFfi=true"]
        r = self._check(flags, NEW_CHECK_CLASS,
                        label=r"PerfOffAddrBulkB3Check allowUserFfi flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-offaddr-bulk-b3-cases ok"),
            "new check must pass allowUserFfi flags\n%s" % r.stdout[-4000:])

    def test_bulk_evidence(self):
        """Bulk evidence: the memchr bulk-vs-scalar timing lines parse and
        stay sane; the oracle equality (not the wall delta) is the gate."""
        r = self._check([], NEW_CHECK_CLASS, label="bulk evidence probe")
        bulk = None
        scalar = None
        for line in r.stdout.splitlines():
            m = re.search(r"memchr-bulk-ns-per-scan=([0-9]+)", line)
            if m:
                bulk = int(m.group(1))
            m = re.search(r"scalar-ref-ns-per-scan=([0-9]+)", line)
            if m:
                scalar = int(m.group(1))
        self.assertIsNotNone(bulk, "bulk timing line must print")
        self.assertIsNotNone(scalar, "scalar timing line must print")
        self.assertGreater(bulk, 0)
        self.assertGreater(scalar, 0)
        print("memchr-bulk-ns-per-scan=%s scalar-ref-ns-per-scan=%s"
              % (bulk, scalar))

    def test_negative_product_hygiene(self):
        """Negative legs: slice confined to owned files, no new runtime
        flags, no workload-identity tokens in added lines, zero flag or
        benchmark-symbol sprawl, benchmarks/ untouched, registry in sync."""
        rev = _run(
            ["git", "log", "-n", "1", "--grep=^perf(offaddr-bulk-b3-p0):",
             "--format=%H"],
            timeout=60,
        ).stdout.strip()
        if rev:
            diff_args = [f"{rev}^", rev]
            touched = {
                ln.strip()
                for ln in _run(["git", "diff", "--name-only", *diff_args], timeout=60).stdout.splitlines()
                if ln.strip()
            }
        else:
            diff_args = []
            status = _run(["git", "status", "--porcelain"], timeout=60).stdout
            diff_names = _run(["git", "diff", "--name-only"], timeout=60).stdout
            touched = set()
            for line in (status + diff_names).splitlines():
                line = line.strip()
                if not line:
                    continue
                parts = line.split()
                path = parts[-1]
                if path.startswith('"') and path.endswith('"'):
                    path = path[1:-1]
                touched.add(path)
        unexpected = {t for t in touched if t not in ALLOWED_FILES}
        unexpected = {t for t in unexpected
                      if not t.startswith(".build/")}
        self.assertEqual(unexpected, set(),
                         "slice must stay in owned files, saw: %s"
                         % sorted(unexpected))
        diff = _run(["git", "diff", *diff_args, "--", ADDR, ADDR_COPY],
                    timeout=60).stdout
        added = _added_lines(diff)
        for token in ("nofib", "fannkuch", "spectral", "tak", "wheel",
                      "NO FIB", "benchmark", "BENCHMARK"):
            self.assertNotIn(token, added, "slice added lines: " + token)
        new_props = (_read(ADDR) + _read(ADDR_COPY)).count(
            "System.getProperty")
        ref = _baseline_ref("memchrNativeBulk", ADDR)
        if ref is None:
            self.skipTest("no .git history available; property compare skipped")
        old_addr = _show_at(ref, ADDR)
        if old_addr is None:
            self.skipTest("no baseline bytes available; property compare skipped")
        old_props = old_addr.count("System.getProperty")
        self.assertEqual(new_props, old_props, "no new runtime flags")
        bench_diff = _run(
            ["git", "diff", "--name-only", "--", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(bench_diff, "",
                         "benchmarks/ must stay untouched\n%s" % bench_diff)
        bench_status = _run(
            ["git", "status", "--porcelain", "--", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(bench_status, "",
                         "benchmarks/ must stay clean\n%s" % bench_status)
        registry = os.path.join(
            ROOT, "docs", "reports", "flag-sprawl-registry.json")
        if not os.path.isfile(registry):
            self.skipTest("flag-sprawl registry absent from sparse checkout; "
                          "property parity above is the gate")
        r = _run([sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        if r.returncode == 0:
            return
        # Sparse worktrees distort absence-driven counts (files the audit
        # scans are simply not checked out), so a worktree --check failure
        # alone is not a slice verdict. The true gate is the same --check
        # over a pristine full-tree export of the committed HEAD with the
        # worktree registry: it must be fully clean, which pins that the
        # slice's own count sync (allowUserFfi test/override refs for this
        # triad's two -D strings) is exact and nothing else drifted.
        print("worktree audit rc=%s; verifying full-export gate"
              % r.returncode)
        rev = _run(["git", "rev-parse", "HEAD"], timeout=60).stdout.strip()
        self.assertRegex(rev, r"^[0-9a-f]{40}$")
        export = os.path.join("/tmp", "offaddr-b3-audit-" + rev)
        if not os.path.isfile(os.path.join(export, "scripts",
                                           "audit_flag_sprawl.py")):
            shutil.rmtree(export, ignore_errors=True)
            os.makedirs(export, exist_ok=True)
            # Pipeline needs a shell; _run takes argv lists only.
            a = subprocess.run(
                "git archive HEAD | tar -x -C '%s'" % export,
                shell=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                cwd=ROOT, check=False, text=True, timeout=600)
            self.assertEqual(a.returncode, 0,
                             "git archive HEAD export failed\n%s" % a.stdout[-2000:])
        f = _run([sys.executable, "scripts/audit_flag_sprawl.py", "--check",
                  "--root", export, "--registry", registry],
                 timeout=600)
        self.assertEqual(
            f.returncode, 0,
            "full-export flag-sprawl audit must be clean\n%s"
            % f.stdout[-4000:])
        self.assertNotIn("allowUserFfi", f.stdout)

    def test_negative_history_prefix_lacks_slice(self):
        """Negative history leg: the introducing commit's parent has no
        slice markers, so the split-shape regression leg fails there."""
        ref = _baseline_ref("memchrNativeBulk", ADDR)
        if ref is None:
            self.skipTest("no .git history available; history pin skipped")
        old_addr = _show_at(ref, ADDR)
        if old_addr is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("memchrNativeBulk", old_addr)
        self.assertNotIn("B3-BULK", old_addr)
        old_copy = _show_at(ref, ADDR_COPY)
        if old_copy is not None:
            self.assertNotIn("B3-BULK", old_copy)


if __name__ == "__main__":
    unittest.main()
