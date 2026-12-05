#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-prim-misc-b3 triad: JVM compiler misc-lane emission slice.

The slice (only the twenty ``jvm/compiler/src/ghcjvm/compiler/`` files below
plus the new check) removes general compiler-side and emitted-bytecode
overhead across the eqaddr, etctrace, wait, keepalive, minmax, mutvar, nand,
noduplicate, prefetch, readword8, showbytes, sized, spark, subwordaddrcas,
touch, unpackclosure, wherefrom, widechar, writewidechar, and writeword8
lanes:

* hoisted descriptor/method-type/row tables: the sized width table, the
  prefetch/minmax/subword/widechar row tables, and the shared min/max,
  erasure, and modify-call shapes are ``static final``; every family
  registry is a static instance;
* no per-emit boxed/collection allocations: emitters carry only slot
  loads and the single entry call; emitted probes carry exactly one RTS
  entry invoke and zero boxing/collection invokes (erasure/arithmetic
  probes carry zero invokes at all);
* outlined cold refusals: every executing family shares one cold
  ``refuseArity`` builder; every touched probe stays under C2
  ``FreqInlineSize`` (325 B).

100% general-purpose (keyed only on lane shapes and slot identity; zero
benchmark, symbol, module, or constant recognition; zero new flags,
INV-QUAL-006). ``Codegen.java``, ``EmitterSupport.java``,
``CompareFamily.java``, ``opt/``, ``driver/``, and the RTS are untouched
by construction.

(+) positive: every touched executing emitter runs against independent
oracles (pure/native/static address comparison grids, sink event/marker/
binary posts, Java double/float arithmetic, MutVar CAS/swap/modify
lifecycles, native byte/char round-trips, show-bytes rendering plus the
affine fold, sized wrap/divide/shift vectors, spark pool accounting,
subword CAS), in default, ``-Xint``, ``TieredStopAtLevel=1``, and
``UseCompactObjectHeaders`` modes, always under ``-Xverify:all``; the
retained neighbors stay green.
(-) negative: short/long slot arrays refuse with the exact new arity
message, handler-owned emitters keep their exact codegen-owned
refusals, zero divisors raise the exact messages, phantom primops
resolve to ``null``; no workload-identity tokens, no new runtime
properties, ``benchmarks/`` untouched, forbidden lanes untouched, the
flag-sprawl audit reports no unregistered flag.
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
    "PerfCodegenPrimMiscB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenPrimMiscB3Check"
NEW_CHECK_TALLY = "perf-codegen-prim-misc-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/EqAddrFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/EtcTraceFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/FdWaitFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/KeepAliveFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/MinMaxFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/MutVarFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/NandFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/NoDuplicateFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/PrefetchFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/ReadWord8Family.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/ShowBytesFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/SizedFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/SparkFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/SubwordAddrCasFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/TouchFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/UnpackClosureFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/WhereFromFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/WideCharFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/WriteWideCharFamily.java",
     "B3 prim-misc"),
    ("jvm/compiler/src/ghcjvm/compiler/WriteWord8Family.java",
     "B3 prim-misc"),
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
    "regression-registry-handlers-eqaddr",
    "regression-registry-owned-wait",
    "regression-static-EqAddrFamily-NO_HANDLERS",
    "regression-static-PrefetchFamily-PREFETCH_ROWS",
    "regression-static-SizedFamily-WIDTHS",
    "regression-refuse-MutVarFamily",
    "regression-census-sized",
    "regression-dispatch-eqAddr",
    "regression-dispatch-whereFrom",
    "regression-entry-eqAddr",
    "regression-entry-ptrEq",
    "regression-entry-noDuplicate",
    "regression-no-boxing-casMutVar",
    "budget-casMutVar-under-325",
    "positive-eqaddr-eq",
    "positive-eqaddr-native",
    "positive-etctrace-drains-2",
    "positive-etctrace-binary",
    "positive-minmax-double-nan",
    "positive-mutvar-cas-hit",
    "positive-mutvar-modify",
    "positive-noop-prefetch-present-prefetchAddr3",
    "positive-readwrite-cas16",
    "positive-showbytes-fold",
    "positive-sized-quotrem",
    "positive-sized-convert",
    "positive-spark-get-live",
    "positive-wiring-whereFrom",
)

# Live legs the new check must print (negative core).
NEGATIVE_MARKERS = (
    "negative-arity-eqaddr",
    "negative-arity-casmutvar",
    "negative-arity-getspark",
    "negative-arity-fold",
    "negative-arity-writeword8",
    "negative-owned-waitRead",
    "negative-owned-keepAlive",
    "negative-owned-unpackClosure",
    "negative-owned-whereFrom",
    "negative-sized-zerodiv",
    "negative-sized-zerodiv-word64",
    "negative-phantom",
)

# Retained neighbors re-verified (default and -Xint modes).
NEIGHBORS = (
    ("ghcjvm.compiler.PerfCodegenMiscB3Check", "perf-codegen-misc-b3-cases"),
    ("ghcjvm.compiler.PerfCodegenFamB3Check", "perf-codegen-fam-b3-cases"),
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
    m = re.search(r"perf-codegen-prim-misc-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 400)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/EqAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/EtcTraceFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/FdWaitFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/KeepAliveFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/MinMaxFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/MutVarFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/NandFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/NoDuplicateFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/PrefetchFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ReadWord8Family.java",
    "jvm/compiler/src/ghcjvm/compiler/ShowBytesFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/SizedFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/SparkFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/SubwordAddrCasFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/TouchFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/UnpackClosureFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WhereFromFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WideCharFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WriteWideCharFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WriteWord8Family.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenPrimMiscB3Check.java",
    "tests/bench/test_perf_codegen_prim_misc_b3_triad.py",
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
        ["git", "log", "-n", "1", "--grep=^perf-codegen-prim-misc-b3-p0:",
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
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:20]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:20], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:20], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:20], timeout=120)
    return r.stdout or ""


class PerfCodegenPrimMiscB3Triad(unittest.TestCase):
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
        self.assertIn("PerfCodegenPrimMiscB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ('"regression-registry-handlers-"',
                      '"regression-static-"',
                      '"regression-refuse-"',
                      '"regression-dispatch-"',
                      '"regression-entry-"',
                      '"regression-no-boxing-"',
                      '"positive-eqaddr-eq"',
                      '"positive-etctrace-drains-2"',
                      '"positive-minmax-double-nan"',
                      '"positive-mutvar-cas-hit"',
                      '"positive-showbytes-fold"',
                      '"positive-sized-quotrem"',
                      '"positive-spark-get-live"',
                      '"negative-arity-eqaddr"',
                      '"negative-owned-"',
                      '"negative-sized-zerodiv"',
                      '"negative-phantom"',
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
                        "PerfCodegenPrimMiscB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok primmisc-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenPrimMiscB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenPrimMiscB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenPrimMiscB3Check UseCompactObjectHeaders")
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
        for token in ("PerfCodegenPrimMiscB3", "MutVarFamily",
                      "SizedFamily", "SparkFamily", "SubwordAddrCas",
                      "WriteWord8"):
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
