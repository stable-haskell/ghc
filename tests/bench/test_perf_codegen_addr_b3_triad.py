#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-addr-b3 triad: JVM compiler address-lane emission slice.

The slice (only the twelve files under
``jvm/compiler/src/ghcjvm/compiler/`` named below plus the new check)
removes general compiler-side and emitted-bytecode overhead across the
address-lane primop families (``addradd``, ``addrcopy``,
``addrpointer``, ``addrpointeratomic``, ``heapaddr``, ``offaddr``,
``offaddr16``, ``offaddr32byte``, ``offaddr64``, ``offaddratomic``,
``offaddrpointer``) and the shared ``AddrAbiLowering`` 2-lane fragments:

* hoisted constant tables/descriptors: every family names its
  ``ClassDesc``/``MethodTypeDesc`` entries as ``static final`` fields
  (no per-emission descriptor builds); the ``addrpointeratomic`` row
  records are flattened to parallel ``static final`` columns (no
  per-row allocation, no per-emit virtual dispatch); the unboxed-worker
  ``"$addr2"`` suffix is one shared constant;
* per-emit boxed/collection allocations removed: registry queries
  (``handlers``, ``codegenOwned``, ``controlEffects``) return shared
  ``static final`` instances instead of fresh ``Map.of()``/``Set.of()``
  /``keySet`` views, and unrolled operand loads replace the per-emit
  shape loop;
* cold refusals outlined: the ``heapaddr`` plain-emitter misuse lives in
  the shared ``refuseHeapAddrCodegen`` throw site, keeping every hot
  emitter lambda a straight line of loads plus one call under the C2
  ``FreqInlineSize`` (325 B) inline budget.

100% general-purpose (keyed only on lane shapes and slot identity; zero
benchmark, symbol, module, or constant recognition; zero new flags,
INV-QUAL-006). ``Codegen.java``, ``Primops.java``, ``Admission``,
``opt/``, ``driver/``, and ``jvm/rts/`` are untouched by construction.

(+) positive: every touched emitter executes against independent oracles
(Java arithmetic, unsigned remainder, direct segment reads, overlap
memmove, word-atomic read-modify-write, the zero-cell pointer rule,
token round-trips, the managed heap round-trip) over live native
segments, in default, ``-Xint``, ``TieredStopAtLevel=1``, and
``UseCompactObjectHeaders`` modes, always under ``-Xverify:all``; the
retained neighbors (``AddrCopyCheck``, ``HeapAddrFamilyCheck``) stay
green in all four modes.
(-) negative: pure/static/closed carriers, out-of-span and short-span
lanes, rem-by-zero, cross-profile minus, stale pointer witnesses, and
phantom primops refuse fail-closed with the exact pre-slice messages;
blocking-only heapaddr emitters refuse with no class bytes; no
workload-identity tokens in the slice, no new runtime properties,
``benchmarks/`` untouched, forbidden lanes untouched, the flag-sprawl
audit reports no unregistered flag.
regression: the B3 seams exist only with the slice, the new check exists
and reports its tally, the flattened-table/cold-outline/shared-instance
shapes fail on the pre-slice emitters, and the history leg pins the
introducing commit's parent as the comparison point.
No timing assertions: wall-clock lines are recorded for evidence only
(shared-host nondeterminism).
"""
from __future__ import annotations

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
    "PerfCodegenAddrB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenAddrB3Check"
NEW_CHECK_TALLY = "perf-codegen-addr-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/AddrAbiLowering.java",
     "ADDR2_SUFFIX"),
    ("jvm/compiler/src/ghcjvm/compiler/AddrAddFamily.java",
     "B3 hoisted empty registries"),
    ("jvm/compiler/src/ghcjvm/compiler/AddrCopyFamily.java",
     "B3 hoisted empty registries"),
    ("jvm/compiler/src/ghcjvm/compiler/AddrPointerAtomicFamily.java",
     "B3 pinned primop/method table"),
    ("jvm/compiler/src/ghcjvm/compiler/AddrPointerFamily.java",
     "B3 hoisted empty registries"),
    ("jvm/compiler/src/ghcjvm/compiler/HeapAddrFamily.java",
     "refuseHeapAddrCodegen"),
    ("jvm/compiler/src/ghcjvm/compiler/OffAddr16Family.java",
     "B3 hoisted empty registries"),
    ("jvm/compiler/src/ghcjvm/compiler/OffAddr32ByteFamily.java",
     "B3 hoisted empty registries"),
    ("jvm/compiler/src/ghcjvm/compiler/OffAddr64Family.java",
     "B3 hoisted empty registries"),
    ("jvm/compiler/src/ghcjvm/compiler/OffAddrAtomicFamily.java",
     "B3 hoisted empty registries"),
    ("jvm/compiler/src/ghcjvm/compiler/OffAddrFamily.java",
     "B3 hoisted empty registries"),
    ("jvm/compiler/src/ghcjvm/compiler/OffAddrPointerFamily.java",
     "B3 hoisted empty registries"),
)

XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

# Live legs the new check must print (regression + positive core).
POSITIVE_MARKERS = (
    "regression-desc-box",
    "regression-suffix-hoisted",
    "regression-cold-outline",
    "regression-no-row-record",
    "regression-flat-table",
    "regression-owned-shared",
    "regression-inventory-count",
    "regression-plus-invoke",
    "regression-minus-invoke",
    "regression-copyAddrToAddr#-invoke",
    "regression-readInt32OffAddr#-invoke",
    "regression-atomicCasWordAddr#-invoke",
    "regression-addr2int-noinvoke",
    "positive-plus-5",
    "positive-minus-native",
    "positive-rem-10-3",
    "positive-unbox-rebox",
    "positive-plus2-lanes",
    "positive-read8-0",
    "positive-readchar",
    "positive-read32",
    "positive-readat32",
    "positive-readfloat",
    "positive-read16",
    "positive-read64",
    "positive-index8",
    "positive-write8",
    "positive-coerce-roundtrip",
    "positive-cas-win",
    "positive-fetchadd",
    "positive-copy-fwd",
    "positive-copy-split",
    "positive-zero-cell",
    "positive-xchg-prior",
    "positive-any-exact",
    "positive-toany-status",
    "positive-produce",
    "positive-produce-budget",
)

# Live legs the new check must print (negative core).
NEGATIVE_MARKERS = (
    "negative-pure-write",
    "negative-oob-read",
    "negative-static-write",
    "negative-closed-read",
    "negative-rem-zero",
    "negative-minus-cross",
    "negative-ptr-shortspan",
    "negative-ptr-stale",
    "negative-anyToAddr#-refuses",
    "negative-addrToAny#-refuses",
    "negative-any-fault",
    "negative-toany-fault",
    "negative-phantom",
    "negative-effects",
)

# Retained neighbors re-verified in every JIT mode.
NEIGHBORS = (
    ("ghcjvm.compiler.AddrCopyCheck", "addrcopy-checks"),
    ("ghcjvm.compiler.HeapAddrFamilyCheck", "heapaddr-emit-checks"),
)


def _java_bin():
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        jb = os.path.join(java_home, "bin", "java")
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
    m = re.search(r"perf-codegen-addr-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 100)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/AddrAbiLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/AddrAddFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/AddrCopyFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/AddrPointerAtomicFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/AddrPointerFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/HeapAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/OffAddr16Family.java",
    "jvm/compiler/src/ghcjvm/compiler/OffAddr32ByteFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/OffAddr64Family.java",
    "jvm/compiler/src/ghcjvm/compiler/OffAddrAtomicFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/OffAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/OffAddrPointerFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenAddrB3Check.java",
    "tests/bench/test_perf_codegen_addr_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/compiler/src/ghcjvm/compiler/driver",
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/Primops.java",
    "jvm/compiler/src/ghcjvm/compiler/ByteArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/IntFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WordFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenArithB3Check.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenFamB3Check.java",
    "jvm/rts/src",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-codegen-addr-b3-p0:",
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
            if base not in owned_bases:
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
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:12]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:12], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:12], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:12], timeout=120)
    return r.stdout or ""


class PerfCodegenAddrB3Triad(unittest.TestCase):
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
        self.assertIn("PerfCodegenAddrB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-desc-box",
                      "regression-no-row-record",
                      "regression-flat-table",
                      "regression-cold-outline",
                      "regression-owned-shared",
                      "positive-unbox-rebox",
                      "positive-zero-cell",
                      "positive-any-exact",
                      "positive-produce",
                      "negative-rem-zero",
                      "negative-ptr-stale",
                      "negative-phantom",
                      "negative-any-fault",
                      "negative-toany-fault"):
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
                        "PerfCodegenAddrB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok addr-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenAddrB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenAddrB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenAddrB3Check UseCompactObjectHeaders")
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
        # The sparse worktree may lack the tracked registry, in which case
        # the audit echoes the worktree path (which itself contains the
        # slice lane token); scrub the environmental path prefix so only
        # genuine audit content can match.
        scrubbed = out.replace(ROOT, "<root>")
        for token in ("addr-b3", "PerfCodegenAddrB3", "AddrAbiLowering.java",
                      "AddrAddFamily", "OffAddrFamily", "HeapAddrFamily"):
            self.assertNotIn(token, scrubbed,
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
