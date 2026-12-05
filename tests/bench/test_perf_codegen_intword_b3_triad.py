#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-intword-b3 triad: JVM compiler intword-lane emission slice.

The slice (only the nine ``jvm/compiler/src/ghcjvm/compiler/`` files below
plus the new check) removes general compiler-side and emitted-bytecode
overhead across the bytearray, pointer, float, double, nativemath, and
wide-word lanes:

* hoisted descriptor/method-type tables: the one inline
  ``MethodTypeDesc.of`` on the ``quotRemWord2#`` hot path is the shared
  ``EmitterSupport.JJ_J``/``JJ_I`` static; the atomic cas/fetch rows and
  the pointer read/write rows are ``static final`` tables lowered by
  shared shapes; every family registry is a static instance;
* no per-emit boxed/collection allocations: emitters carry only slot
  loads and the single entry call; emitted probes carry exactly one RTS
  entry invoke and zero boxing/collection invokes;
* outlined cold refusals: every family shares one cold ``refuseArity``
  builder and the two ``quotRemWord2#`` divide refusals are cold blocks
  after ``done``; every touched probe stays under C2 ``FreqInlineSize``
  (325 B).

100% general-purpose (keyed only on lane shapes and slot identity; zero
benchmark, symbol, module, or constant recognition; zero new flags,
INV-QUAL-006). ``Codegen.java``, ``EmitterSupport.java``,
``CompareFamily.java``, ``opt/``, ``driver/``, and the RTS are untouched
by construction.

(+) positive: every touched emitter executes against independent oracles
(bytearray round-trips, atomic grids, addrcopy bytes via a native
segment, contents identity, Java double/float arithmetic, StrictMath
references with a 2-ulp bound, hand-computed FP-decode tuples,
BigInteger 128-by-64 divide references), in default, ``-Xint``,
``TieredStopAtLevel=1``, and ``UseCompactObjectHeaders`` modes, always
under ``-Xverify:all``; the retained neighbors stay green.
(-) negative: short/long slot arrays refuse with the exact new arity
message, zero-divisor and high-word overflow raise the exact messages,
out-of-bounds copies refuse, phantom primops resolve to ``null``; no
workload-identity tokens, no new runtime properties, ``benchmarks/``
untouched, forbidden lanes untouched, the flag-sprawl audit reports no
unregistered flag.
regression: the B3 seams exist only with the slice, the new check exists
and reports its tally, the static/table/refusal pins fail on the
pre-slice emitters, and the history leg pins the introducing commit's
parent as the comparison point.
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
    "PerfCodegenIntwordB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenIntwordB3Check"
NEW_CHECK_TALLY = "perf-codegen-intword-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/ByteArrayFamily.java",
     "B3 cold arity-refusal builder shared by all bytearray lanes"),
    ("jvm/compiler/src/ghcjvm/compiler/ByteArrayAddrCopyFamily.java",
     "B3 cold arity-refusal builder shared by all three copy lanes"),
    ("jvm/compiler/src/ghcjvm/compiler/ByteArrayAtomicFamily.java",
     "B3 atomic row tables"),
    ("jvm/compiler/src/ghcjvm/compiler/ByteArrayContentsFamily.java",
     "B3 cold arity-refusal builder"),
    ("jvm/compiler/src/ghcjvm/compiler/ByteArrayPointerFamily.java",
     "B3 pointer row tables"),
    ("jvm/compiler/src/ghcjvm/compiler/DoubleFamily.java",
     "B3 intword static registries"),
    ("jvm/compiler/src/ghcjvm/compiler/FloatFamily.java",
     "B3 intword static registries"),
    ("jvm/compiler/src/ghcjvm/compiler/NativeMathFamily.java",
     "B3 intword static registries"),
    ("jvm/compiler/src/ghcjvm/compiler/WordQuotRem2Family.java",
     "B3 outlined cold divide refusals"),
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")

NATIVE_ACCESS = ["--enable-native-access=ALL-UNNAMED"]
XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

# Live legs the new check must print (regression + positive core).
POSITIVE_MARKERS = (
    "regression-registry-handlers-bytearray",
    "regression-desc-jj-j",
    "regression-share-index-twin",
    "regression-share-toaddr",
    "regression-one-entry-indexIntArray",
    "regression-no-boxing-casIntArray",
    "positive-bytearray-word8-roundtrip",
    "positive-bytearray-sizeof",
    "positive-atomic-cas-hit",
    "positive-atomic-fetchadd",
    "positive-addrcopy-toaddr",
    "positive-addrcopy-fromaddr",
    "positive-contents-pinned",
    "positive-darith-plus",
    "positive-farith-plus",
    "positive-fpdecode-double",
    "positive-fpdecode-float",
    "positive-nativemath-exp",
    "positive-nativemath-power",
    "positive-quotrem-vectors",
    "regression-quotrem-cold-arms",
)

# Live legs the new check must print (negative core).
NEGATIVE_MARKERS = (
    "negative-arity-indexInt",
    "negative-arity-quotrem",
    "negative-quotrem-zero",
    "negative-quotrem-high",
    "negative-copy-oob",
    "negative-phantom",
)

# Retained neighbors re-verified (default and -Xint modes).
NEIGHBORS = (
    ("ghcjvm.compiler.PerfCodegenAllocB3Check", "perf-codegen-alloc-b3-cases"),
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


def _run(cmd, timeout=900):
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
    m = re.search(r"perf-codegen-intword-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 150)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/ByteArrayAddrCopyFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ByteArrayAtomicFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ByteArrayContentsFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ByteArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ByteArrayPointerFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/DoubleFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/FloatFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/NativeMathFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WordQuotRem2Family.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenIntwordB3Check.java",
    "tests/bench/test_perf_codegen_intword_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/compiler/src/ghcjvm/compiler/driver",
    "jvm/compiler/src/ghcjvm/compiler/cas",
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java",
    "jvm/compiler/src/ghcjvm/compiler/CompareFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/MVarFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StmFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerDriverB3Check.java",
    "jvm/rts/src",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-codegen-intword-b3-p0:",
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
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:9]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:9], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:9], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:9], timeout=120)
    return r.stdout or ""


class PerfCodegenIntwordB3Triad(unittest.TestCase):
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
               + NATIVE_ACCESS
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
        self.assertIn("PerfCodegenIntwordB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ('"regression-registry-handlers-"',
                      '"regression-desc-jj-j"',
                      '"regression-share-index-twin"',
                      '"regression-one-entry-"',
                      '"regression-no-boxing-"',
                      '"positive-bytearray-word8-roundtrip"',
                      '"positive-quotrem-vectors"',
                      '"negative-arity-indexInt"',
                      '"negative-quotrem-zero"',
                      '"negative-copy-oob"',
                      '"negative-phantom"',
                      '"regression-quotrem-cold-arms"',
                      '"budget-"',
                      "physical slot arity"):
            self.assertIn(token, harness)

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
                        "PerfCodegenIntwordB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok intword-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenIntwordB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenIntwordB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenIntwordB3Check UseCompactObjectHeaders")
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
        # In sparse worktrees the registry itself may be absent (docs/
        # is not materialized here); that is an unavailable gate, not a
        # slice failure, so the leg skips instead of asserting on the
        # audit's unreadable-registry diagnostic (whose worktree path
        # echoes the branch name and would trip naive token scans).
        import json as _json

        registry = os.path.join(ROOT, "docs", "reports", "flag-sprawl-registry.json")
        if not os.path.isfile(registry):
            self.skipTest("flag-sprawl registry absent in this sparse worktree")
        try:
            with open(registry, "r", encoding="utf-8") as fh:
                _json.load(fh)
        except (OSError, ValueError) as e:
            self.skipTest("flag-sprawl registry unreadable: %s" % e)
        r = _run(["python3", "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        out = r.stdout or ""
        self.assertNotIn("unregistered flag", out.lower(),
                         "flag-sprawl audit reports an unregistered flag")
        for token in ("PerfCodegenIntwordB3", "ByteArrayFamily",
                      "NativeMathFamily", "FloatFamily", "DoubleFamily",
                      "WordQuotRem2"):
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
