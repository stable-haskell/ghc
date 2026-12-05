#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 misc compiler-family lowering slice (batch 129).

The slice (only the six files below plus the new check;
``Codegen.java`` and ``PureWorkerLowering.java`` untouched) removes
general compiler-side and emitted-bytecode overhead across the remaining
misc primop-lowering families:

* hoisted registries: ``IndexCharFamily``, ``NarrowAddrCasFamily`` and
  ``NarrowByteArrayCasFamily`` allocated fresh ``Map.of``/``Set.of`` per
  query (``CcsFamily``/``HeapClosureFamily`` a fresh ``keySet`` view);
  every registry is now a shared class-load ``static final`` instance
  (identity across instantiations);
* shared cold builders: the three guarded families above had no
  physical-slot arity guard (a short slot array surfaced as the JVM's own
  bounds refusal); every hot entry now carries only the length tests plus
  the throw via the shared ``PrimopFamilySpi.checked`` guard, with
  message formatting plus exception construction in the shared
  ``PrimopFamilySpi.refuseArity`` cold builder;
* row-loop capture: ``IndexCharFamily`` dereferenced its spec record per
  emission; the row facts are now bound to captured finals (the
  ``BulkFamily`` precedent).

All under Note [B3 Misc Families Perf] (``PrimopFamilySpi``):
descriptors/lookup tables/empty registries are class-load ``static
final`` constants, duplicated emit shapes live in exactly one shared
emitter instance per shape, and every refusal's string formatting plus
exception construction sits in an outlined cold builder (hot entries
carry only the length tests plus the throw). 100% general-purpose
(keyed only on lane shapes and slot identity; zero workload, symbol,
module, or constant recognition; zero new flags, INV-QUAL-006).

(+) positive: every touched executable emitter runs live against real
memory: ``indexCharOffAddr#`` over a real STATIC literal (64-byte
corpus plus the virtual NUL terminator), ``atomicCasWord8Addr#``
win/loss over live native memory, and ``casInt8Array#`` win/loss over a
real heap ``ByteArray``, in default, ``-Xint``,
``TieredStopAtLevel=1``, and ``UseCompactObjectHeaders`` modes, always
under ``-Xverify:all``; the retained neighbors
(``NarrowAddrCasFamilyCheck``, ``NarrowByteArrayCasFamilyCheck``) stay
green in all four modes.
(-) negative: malformed physical slot arrays refuse fail-closed with the
exact new cold-builder texts, the ``clearCCS#`` refusing emitter still
throws, plain families own no Codegen dispatch and no control effects,
phantom primops resolve to ``null``; no workload-identity tokens in the
slice, no new runtime properties, ``benchmarks/`` untouched, forbidden
lanes untouched.
regression: the B3 seams exist only with the slice, the new check exists
and reports its tally, and the history leg pins the introducing
commit's parent as the comparison point.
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
    "PerfCompilerFamiliesMiscB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerFamiliesMiscB3Check"
NEW_CHECK_TALLY = "perf-compiler-families-misc-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/PrimopFamilySpi.java",
     "Note [B3 Misc Families Perf]"),
    ("jvm/compiler/src/ghcjvm/compiler/IndexCharFamily.java",
     'PrimopFamilySpi.checked("indexchar"'),
    ("jvm/compiler/src/ghcjvm/compiler/NarrowAddrCasFamily.java",
     'PrimopFamilySpi.checked("narrowaddrcas"'),
    ("jvm/compiler/src/ghcjvm/compiler/NarrowByteArrayCasFamily.java",
     'PrimopFamilySpi.checked("narrowbacas"'),
    ("jvm/compiler/src/ghcjvm/compiler/CcsFamily.java",
     "private static final Set<String> OWNED"),
    ("jvm/compiler/src/ghcjvm/compiler/HeapClosureFamily.java",
     "private static final Set<String> CODEGEN_OWNED"),
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")

XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

_FAMILIES = (
    "BulkFamily", "CcsFamily", "EqAddrFamily", "EtcTraceFamily",
    "IndexCharFamily", "NarrowAddrCasFamily", "NarrowByteArrayCasFamily",
    "PrefetchFamily", "ShowBytesFamily", "SizedFamily", "WideCharFamily",
    "HeapAddrFamily", "HeapClosureFamily", "NandFamily",
    "UnpackClosureFamily", "WhereFromFamily",
)

# Live legs the new check must print (regression + positive core).
POSITIVE_MARKERS = (
    tuple("regression-registry-" + f for f in _FAMILIES)
    + tuple("regression-dispatch-" + f for f in _FAMILIES)
    + (
        "regression-phantom",
        "regression-verify-IndexChar",
        "regression-verify-NarrowAddr8",
        "regression-verify-NarrowBa8",
        "regression-verify-indexchar-live",
        "regression-verify-narrowaddr-live",
        "regression-verify-narrowba-live",
        "regression-shape-indexchar",
        "regression-shape-narrowaddr8",
        "regression-shape-narrowba8",
        "regression-intrinsic-integer",
        "regression-intrinsic-wordbit",
        "regression-intrinsic-memchr",
        "regression-intrinsic-foreignptr",
        "positive-indexchar-corpus",
        "positive-indexchar-nul",
        "positive-narrowaddr-cas8-win",
        "positive-narrowaddr-cas8-store",
        "positive-narrowaddr-cas8-loss",
        "positive-narrowba-cas8-win",
        "positive-narrowba-cas8-store",
        "positive-narrowba-cas8-loss",
    )
)

# Live legs the new check must print (negative core).
NEGATIVE_MARKERS = (
    "negative-arity-indexchar",
    "negative-arity-narrowaddr",
    "negative-arity-narrowba",
    "negative-clearccs-refusal",
    "negative-codegenowned-plain",
    "negative-effects-plain",
)

# Retained neighbors re-verified in every JIT mode below.
NEIGHBORS = (
    ("ghcjvm.compiler.NarrowAddrCasFamilyCheck", "narrowaddrcas-family-checks"),
    ("ghcjvm.compiler.NarrowByteArrayCasFamilyCheck",
     "narrowbacas classfile shape for two rows"),
)

# Tokens that must never appear in slice sources (workload,
# symbol, or value special-casing) or toggle mechanisms.
BANNED_TOKENS = (
    "nofib", "NoFib", "NOFIB",
    "queens", "spectral", "knights",
    "bernoulli", "tak", "sieve",
)

MECHANISM_TOKENS = (
    "getenv", "System.getenv",
    "-Dghcjvm.", "System.getProperty",
)

# Slice sources scanned by the hygiene legs (this triad file itself is
# never scanned: its marker names legitimately mention primop symbols).
SLICE_SOURCES = (
    "jvm/compiler/src/ghcjvm/compiler/PrimopFamilySpi.java",
    "jvm/compiler/src/ghcjvm/compiler/IndexCharFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/NarrowAddrCasFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/NarrowByteArrayCasFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CcsFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/HeapClosureFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerFamiliesMiscB3Check.java",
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
    m = re.search(r"perf-compiler-families-misc-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 60)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/BulkFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CcsFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/EqAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/EtcTraceFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ForeignPtrIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/HeapAddrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/HeapClosureFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/IndexCharFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/IntegerCallSiteIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/ListIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/MemchrIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/NandFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/NarrowAddrCasFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/NarrowByteArrayCasFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/PrefetchFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/PrimopFamilySpi.java",
    "jvm/compiler/src/ghcjvm/compiler/ShowBytesFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/SizedFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/UnpackClosureFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WhereFromFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WideCharFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WordBitCallSiteIntrinsic.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerFamiliesMiscB3Check.java",
    "tests/bench/test_perf_compiler_families_misc_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/compiler/src/ghcjvm/compiler/driver",
    "jvm/rts/src",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf/compiler-families-misc-b3:",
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
        if base.endswith("Intrinsic.java") and "ghcjvm/compiler" in path:
            if base not in owned_bases:
                return True
        if base == "AddrAbiLowering.java" and "ghcjvm/compiler" in path:
            if base not in owned_bases:
                return True
        if "/opt/" in path and "ghcjvm/compiler" in path:
            return True
        if "/driver/" in path and "ghcjvm/compiler" in path:
            return True
    return False


def _owned_diff():
    """Diff text of the owned product files for token hygiene scans."""
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:22]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:22], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:22], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:22], timeout=120)
    return r.stdout or ""


class PerfCompilerFamiliesMiscB3Triad(unittest.TestCase):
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
        self.assertIn("PerfCompilerFamiliesMiscB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        # Registry/dispatch markers are built dynamically in the harness
        # ("regression-registry-" + simple), so pin the prefix plus each
        # family name instead of a full literal.
        for prefix in ("regression-registry-", "regression-dispatch-"):
            self.assertIn('"' + prefix + '" + fam.simple()', harness)
        self.assertIn('"regression-verify-" + tag', harness)
        self.assertIn('"regression-shape-', harness)
        self.assertIn('"regression-intrinsic-', harness)
        self.assertIn('"positive-indexchar-', harness)
        self.assertIn('"positive-narrowaddr-', harness)
        self.assertIn('"positive-narrowba-', harness)
        self.assertIn('"negative-arity-', harness)
        self.assertIn("bogusMiscPrimop#", harness)
        for fam in ("BulkFamily", "CcsFamily", "EqAddrFamily", "EtcTraceFamily",
                    "IndexCharFamily", "NarrowAddrCasFamily",
                    "NarrowByteArrayCasFamily", "PrefetchFamily",
                    "ShowBytesFamily", "SizedFamily", "WideCharFamily",
                    "HeapAddrFamily", "HeapClosureFamily", "NandFamily",
                    "UnpackClosureFamily", "WhereFromFamily"):
            self.assertIn('"' + fam + '"', harness)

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
                        "PerfCompilerFamiliesMiscB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok fammisc-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerFamiliesMiscB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerFamiliesMiscB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerFamiliesMiscB3Check UseCompactObjectHeaders")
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
                         "a non-owned Family lowering, intrinsic, or opt file changed")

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

    def test_no_benchmark_special_casing(self):
        # INV-QUAL-006: no workload or symbol name is
        # special-cased by the repair. Every rule is keyed on lane
        # shapes and slot identity only. Scoped to slice sources (never
        # this triad file, whose marker names mention primop symbols).
        for rel in SLICE_SOURCES:
            text = _read(os.path.join(ROOT, rel))
            for token in BANNED_TOKENS:
                self.assertNotIn(token, text, rel + ": " + token)

    def test_no_new_toggle_mechanisms(self):
        # Zero new toggles: no file in the slice gains a toggle
        # mechanism relative to the fix's parent. Compared as a delta
        # so pre-existing uses never fail this gate.
        cur_rev = _run(
            ["git", "log", "-n", "1", "--grep=^perf/compiler-families-misc-b3:",
             "--format=%H"], timeout=60).stdout.strip()
        if not cur_rev:
            self.skipTest("B3 intro commit not found")
        parent = subprocess.run(
            ["git", "rev-parse", cur_rev + "^"],
            cwd=ROOT, capture_output=True, text=True, timeout=60)
        if parent.returncode != 0:
            self.skipTest("B3 intro commit has no parent")
        base_rev = parent.stdout.strip()
        for rel in SLICE_SOURCES:
            src = os.path.join(ROOT, rel)
            cur = _read(src)
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
                cwd=ROOT, capture_output=True, text=True, timeout=60)
            base = run.stdout if run.returncode == 0 else ""
            for token in MECHANISM_TOKENS:
                self.assertLessEqual(
                    cur.count(token), base.count(token),
                    rel + " gains " + token,
                )


if __name__ == "__main__":
    unittest.main()

