#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 compiler tail-families lowering slice (batch 138).

The slice (only the ten files below plus the new check; ``Codegen.java``
and every other ``*Family.java`` untouched) removes general compiler-side
and emitted-bytecode overhead across the remaining untouched tail
primop-lowering families:

* hoisted descriptors: every ``ClassDesc``/``MethodTypeDesc`` is a
  class-load ``static final``; duplicate shapes share one instance (the
  Array freeze/clone ``(HsArray,int,int)->HsArray`` slice, the StablePtr
  make/deRef ``(Object)->Object`` shape);
* table-driven duplicate shapes: Array freeze/clone/thaw/read aliasing,
  the StablePtrCell four-lowering split (``emitBaRead``/``emitBaWrite``/
  ``emitOffRead``/``emitOffWrite``), and the Bulk single-row spec loop
  each lower every duplicate row through exactly one shared emitter body;
* outlined cold refusals: the Tag arity/lane builders, the Ar6Gate
  count/name/spec/arity details, the six ClassLimits limit builders, and
  the Features FE-3 static-init diagnostics are built with ``.concat()``
  (never ``+``: zero ``invokedynamic`` string-concat in hot paths and
  checked helpers).

All under Note [B3 Compiler Tail Fams Perf] (``ArrayFamily``):
descriptors/lookup tables/empty registries are class-load ``static
final`` constants, duplicated emit shapes live in exactly one shared
emitter instance per shape, and every refusal's string formatting plus
exception construction sits in an outlined cold builder. 100%
general-purpose (keyed only on lane shapes and slot identity; zero
workload, symbol, module, or constant recognition; zero new flags,
INV-QUAL-006). Byte-identical emission and refusal contracts throughout.

(+) positive: every touched executable emitter runs live against real
state: ``newArray#``/``writeArray#``/``readArray#``/``sizeofArray#``/
``casArray#`` win/loss over a real ``HsArray``, ``setAddrRange#`` fill
plus negative-length refusal over live native memory, ``makeStableName#``/
``stableNameToInt#`` determinism plus distinctness, ``makeStablePtr#``/
``deRefStablePtr#``/``eqStablePtr#`` roundtrips, and
``writeStablePtrArray#``/``readStablePtrArray#`` identity over a real
heap carrier (raw-words profile), all under ``-Xverify:all``; the
retained neighbors (``ArrayViewCheck``, ``BulkFillCheck``,
``ConcurrencyCheck``) stay green in the default mode.
(-) negative: the codegen-owned refusing emitters throw with the exact
texts, the Ar6Gate count/name/missing/arity details refuse with the
exact new cold-builder texts, all six ClassLimits caps refuse with the
exact new texts (under-cap passes), the FE-3 tables stay total, phantom
primops resolve to ``null``, plain families own no Codegen dispatch and
no control effects; no workload-identity tokens in the slice, no new
runtime properties, ``benchmarks/`` untouched, forbidden lanes untouched.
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
    "PerfCompilerTailFamsB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerTailFamsB3Check"
NEW_CHECK_TALLY = "perf-compiler-tail-fams-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java",
     "Note [B3 Compiler Tail Fams Perf]"),
    ("jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java",
     "MT_CLONE_SLICE = MT_FREEZE_SLICE"),
    ("jvm/compiler/src/ghcjvm/compiler/StablePtrFamily.java",
     "MT_DEREF = MT_MAKE"),
    ("jvm/compiler/src/ghcjvm/compiler/TagFamily.java",
     '.concat(" expects a single lifted argument")'),
    ("jvm/compiler/src/ghcjvm/compiler/Ar6Gate.java",
     ".concat(String.valueOf(fromFile.size()))"),
    ("jvm/compiler/src/ghcjvm/compiler/ClassLimits.java",
     ".concat(String.valueOf(codeBytes))"),
    ("jvm/compiler/src/ghcjvm/compiler/Features.java",
     '"FE-3: UNSUPPORTED_CONSTRUCT missing ".concat(f)'),
    ("jvm/compiler/src/ghcjvm/compiler/BulkFamily.java",
     "See Note [B3 Compiler Tail Fams Perf]"),
    ("jvm/compiler/src/ghcjvm/compiler/ConcurrencyFamily.java",
     "See Note [B3 Compiler Tail Fams Perf]"),
    ("jvm/compiler/src/ghcjvm/compiler/StableNameFamily.java",
     "See Note [B3 Compiler Tail Fams Perf]"),
    ("jvm/compiler/src/ghcjvm/compiler/StablePtrCellFamily.java",
     "See Note [B3 Compiler Tail Fams Perf]"),
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")

XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

_FAMILIES = (
    "ArrayFamily", "BulkFamily", "ConcurrencyFamily", "StableNameFamily",
    "StablePtrCellFamily", "StablePtrFamily", "TagFamily",
)

# Live legs the new check must print (regression core).
REGRESSION_MARKERS = (
    tuple("regression-registry-" + f for f in _FAMILIES)
    + tuple("regression-dispatch-" + f for f in _FAMILIES)
    + (
        "regression-phantom",
        "regression-shape-newarray",
        "regression-shape-readarray",
        "regression-shape-casarray",
        "regression-shape-sizeofarray",
        "regression-shape-setrange",
        "regression-shape-makestablename",
        "regression-shape-stablenametoint",
        "regression-shape-makestableptr",
        "regression-shape-derefstableptr",
        "regression-shape-eqstableptr",
        "regression-shape-readstableptrcell",
        "regression-shape-indexstableptrcell",
        "regression-shape-readoffcell",
        "regression-shape-writecell",
        "regression-shape-writeoffcell",
        "regression-shape-alias-freeze-clone",
        "regression-shape-alias-make-deref",
        "regression-shape-alias-bareads",
        "regression-shape-alias-bawrites",
        "regression-refusal-yield",
        "regression-refusal-datatagsmall",
        "regression-refusal-datataglarge",
        "regression-rts-owners-linked",
        "regression-ar6gate-clean",
        "regression-ar6gate-count",
        "regression-ar6gate-missing",
        "regression-limits-pass",
        "regression-limits-shards",
        "regression-limits-methodcode",
        "regression-limits-nullowner",
        "regression-limits-pool",
        "regression-limits-methodcount",
        "regression-limits-shardest",
        "regression-limits-shardcode",
        "regression-limits-stagepool",
        "regression-limits-stagemethods",
        "regression-features-tables",
        "regression-features-unsupported",
        "regression-features-knownlist",
    )
)

# Live legs the new check must print (positive core).
POSITIVE_MARKERS = (
    "positive-array-new",
    "positive-array-write-read",
    "positive-array-sizeof",
    "positive-array-cas-win",
    "positive-array-cas-store",
    "positive-array-cas-loss",
    "positive-bulk-fill",
    "positive-bulk-neglen",
    "positive-stablename-deterministic",
    "positive-stablename-distinct",
    "positive-stableptr-deref",
    "positive-stableptr-self",
    "positive-stableptr-distinct",
    "positive-stableptr-java-oracle",
    "positive-stablecell-write-read",
    "positive-stablecell-second",
    "positive-stablecell-eq",
)

# Live legs the new check must print (negative core).
NEGATIVE_MARKERS = (
    "negative-datatag-small",
    "negative-yield",
    "negative-plain-ownership",
    "negative-overflow-estimate",
)

# Retained neighbors re-verified (default JIT mode only).
NEIGHBORS = (
    ("ghcjvm.compiler.ArrayViewCheck", "PASS cases="),
    ("ghcjvm.compiler.BulkFillCheck", "bulk-checks "),
    ("ghcjvm.compiler.ConcurrencyCheck", "concurrency-checks "),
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

# Slice product sources scanned by the hygiene legs (the new check and
# this triad file itself are never scanned: their marker names
# legitimately mention primop symbols and refusal texts).
SLICE_SOURCES = (
    "jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/BulkFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ConcurrencyFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StableNameFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StablePtrCellFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StablePtrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/TagFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/Ar6Gate.java",
    "jvm/compiler/src/ghcjvm/compiler/ClassLimits.java",
    "jvm/compiler/src/ghcjvm/compiler/Features.java",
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
    m = re.search(r"perf-compiler-tail-fams-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 90)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/ArrayFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/BulkFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ConcurrencyFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StableNameFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StablePtrCellFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StablePtrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/TagFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/Ar6Gate.java",
    "jvm/compiler/src/ghcjvm/compiler/ClassLimits.java",
    "jvm/compiler/src/ghcjvm/compiler/Features.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerTailFamsB3Check.java",
    "tests/bench/test_perf_compiler_tail_fams_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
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
        ["git", "log", "-n", "1", "--grep=^perf/compiler-tail-fams-b3:",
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
        if "/opt/" in path and "ghcjvm/compiler" in path:
            return True
        if "/driver/" in path and "ghcjvm/compiler" in path:
            return True
    return False


def _owned_diff():
    """Diff text of the owned product files for token hygiene scans."""
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:10]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:10], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:10], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:10], timeout=120)
    return r.stdout or ""


class PerfCompilerTailFamsB3Triad(unittest.TestCase):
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
        self.assertIn("PerfCompilerTailFamsB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        self.assertIn('"regression-registry-" + fam.simple()', harness)
        self.assertIn('"regression-dispatch-" + fam.simple()', harness)
        self.assertIn('"regression-shape-" + label', harness)
        self.assertIn('"regression-verify-" + label', harness)
        self.assertIn('"positive-array-', harness)
        self.assertIn('"positive-stablecell-', harness)
        self.assertIn('"negative-', harness)

    def test_regression_history_leg(self):
        """History leg: the introducing commit's parent predates the seams."""
        ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
        if ref is None:
            paths, _ = _changed_paths()
            self.assertFalse(_family_dirty(paths),
                             "unowned family files touched: %s" % (paths,))
            return
        for rel, seam in SEAMS:
            old = _show_at(ref, os.path.join(ROOT, rel))
            if old is not None:
                self.assertNotIn(
                    seam, old,
                    "seam %r already present at baseline %s in %s"
                    % (seam, ref[:12], rel))

    def test_regression_scope(self):
        """Scope leg (INV-QUAL-007): only owned files changed, no
        forbidden lanes, triad scoped via git status."""
        paths, _ = _changed_paths()
        self.assertFalse(_family_dirty(paths),
                         "unowned family/opt/driver files touched: %s" % (paths,))
        for path in paths:
            p = path.strip().strip('"')
            for forbidden in FORBIDDEN_FILES:
                self.assertFalse(
                    p == forbidden or p.startswith(forbidden.rstrip("/") + "/")
                    or p.startswith(forbidden),
                    "forbidden path touched: %s" % p)
        arg = ["git", "status", "--porcelain", "--untracked-files=no", "--",
               "jvm", "native-hs", "scripts", "tests"]
        r = _run(arg, timeout=60)
        touched = [ln[3:] for ln in (r.stdout or "").splitlines() if ln.strip()]
        owned = set(OWNED_FILES)
        for t in touched:
            self.assertIn(t, owned, "out-of-scope change: %s" % t)

    # ---------------------------------------------------------- positive

    def _assert_markers(self, text, markers, label):
        for marker in markers:
            self.assertIn("ok tailfams-b3-" + marker, text,
                          "%s missing marker %s\n%s" % (label, marker, text[-2000:]))

    def test_positive_default_mode(self):
        """Positive leg: every touched emitter runs live (default JIT)."""
        r = self._check([], NEW_CHECK_CLASS, "tailfams-b3 default")
        self.assertTrue(_tally_ok(r.stdout), "tally\n%s" % r.stdout[-2000:])
        self._assert_markers(r.stdout, REGRESSION_MARKERS, "default")
        self._assert_markers(r.stdout, POSITIVE_MARKERS, "default")
        self._assert_markers(r.stdout, NEGATIVE_MARKERS, "default")

    def test_positive_xint_mode(self):
        """Positive leg: same live corpus under -Xint."""
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS, "tailfams-b3 -Xint")
        self.assertTrue(_tally_ok(r.stdout), "tally\n%s" % r.stdout[-2000:])
        self._assert_markers(r.stdout, POSITIVE_MARKERS, "-Xint")

    def test_positive_tier1_mode(self):
        """Positive leg: same live corpus under TieredStopAtLevel=1."""
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS, "tailfams-b3 tier1")
        self.assertTrue(_tally_ok(r.stdout), "tally\n%s" % r.stdout[-2000:])
        self._assert_markers(r.stdout, POSITIVE_MARKERS, "tier1")

    def test_positive_cobj_mode(self):
        """Positive leg: same live corpus under UseCompactObjectHeaders."""
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS, "tailfams-b3 cobj")
        self.assertTrue(_tally_ok(r.stdout), "tally\n%s" % r.stdout[-2000:])
        self._assert_markers(r.stdout, POSITIVE_MARKERS, "cobj")

    def test_positive_neighbors(self):
        """Positive leg: retained neighbors stay green."""
        for cls, tally in NEIGHBORS:
            r = self._check([], cls, "neighbor " + cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally %r\n%s"
                          % (cls, tally, r.stdout[-2000:]))

    # ---------------------------------------------------------- negative

    def test_negative_hygiene(self):
        """Negative leg: no workload/symbol special-casing, no toggle
        mechanisms, and zero ``+`` string-concat in the owned product
        sources (``.concat(...)`` only)."""
        diff = _owned_diff()
        for tok in BANNED_TOKENS:
            self.assertNotIn(tok, diff, "banned token %r in slice diff" % tok)
        for tok in MECHANISM_TOKENS:
            self.assertNotIn(tok, diff, "mechanism token %r in slice diff" % tok)
        for rel in SLICE_SOURCES:
            src = _read(os.path.join(ROOT, rel))
            for i, line in enumerate(src.splitlines(), 1):
                stripped = line.lstrip()
                if stripped.startswith("*") or stripped.startswith("//"):
                    continue
                self.assertNotIn(
                    '+ "', line,
                    "string-concat in `%s:%d: %s` (use .concat)"
                    % (rel, i, line.strip()))
        harness = _read(CHECK)
        for marker in ("negative-datatag-small", "negative-yield",
                       "negative-plain-ownership", "negative-overflow-estimate"):
            self.assertIn('"' + marker + '"', harness,
                          "negative marker %r missing in check" % marker)


if __name__ == "__main__":
    unittest.main()

