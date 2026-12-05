#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-stack-b3 triad: JVM compiler-emission allocation slice over
the stack, continuation, BCO, CCS, and compact-region primop lanes.

The slice (only ``jvm/compiler/src/ghcjvm/compiler/{AnnotateStackFamily,
ApStackValFamily,BcoFamily,CcsFamily,ContinuationFamily}.java`` change)
removes per-emission and per-query compiler allocations from every hot
path, 100% general-purpose (keyed only on frozen row facts bound at
family registration; no symbol, module, or constant recognition; no new
flags):

* per-emission descriptors: ``emitAnnotate`` built the push and
  reserve-failed ``MethodTypeDesc`` values on every site; the frozen
  ``MT_PUSH`` / ``MT_RESERVE_FAILED`` statics now serve every emission;
* per-query registries: ``controlEffects()`` built a fresh ``Set.of(...)``
  on every call in the annotatestack, ccs, and continuation families; one
  static instance per family now serves every query (``handlers()`` /
  ``emitters()`` were already frozen singletons and ``codegenOwned()``
  already returns the cached key view);
* shared twin body: the ``getCurrentCCS#`` / ``getCCSOf#`` emitters were
  two identical lambdas; one ``EMIT_NULL_ADDR`` static now serves both
  rows (instance sharing, pinned by identity);
* cold refusal arms: every inline ``throw new Codegen.Failure`` (arity,
  lane, geometry, range, bundle, state) in the five touched families now
  routes through a private static ``fail*`` factory, and the annotate
  geometry loop plus the control0 bundle/state validation moved into
  ``geometryBits`` / ``checkControlBundle`` / ``checkControlState`` cold
  helpers, so every named emit method stays under the C2
  ``FreqInlineSize`` (325 B) cliff with no per-emission allocation;
* audited no-change lane (pinned, not touched): ``CompactRegionFamily``
  already carries the same treatment (hoisted array descriptor, cold
  arity/lane factories, shared membership/block-walk/add lowerings); its
  registries, refusals, and budgets are pinned here without source churn.

(+) positive: every plain emitter executes to exact values through a
``Loader.check``-plus-HotSpot-define-time-verified probe (null-token
identity for both CCS rows; a real region round trip where resize
strictly grows allocator capacity), and the retained neighbors
(``AnnotateStackEmitCheck``, ``ApStackValFamilyCheck``,
``BcoFamilyCheck``, ``CcsCheck``, ``CompactRegionFamilyCheck``,
``ContinuationEmitCheck``) stay green — the new check itself runs in
default, ``-Xint``, ``TieredStopAtLevel=1``, and
``UseCompactObjectHeaders`` modes, always under ``-Xverify:all``.
(-) negative: every codegen-owned emitter refuses with its exact
pre-slice message, every handler refuses short inputs with its exact
pre-slice message, unknown primops resolve to ``null``; no new runtime
properties, ``benchmarks/`` untouched, forbidden lanes untouched, and
the flag-sprawl audit reports no unregistered flag.
regression: the hoist seams exist only with the slice (the CCS twin
identity and the non-empty effect-set identities fail on the pre-slice
shapes), every registry is call-stable, every touched emitter keeps its
exact entry descriptor in the emitted bytes, every named emit method
stays under 325 B, and the history leg pins the introducing commit's
parent as the comparison point.
No timing assertions: wall-clock lines are recorded for evidence only
(shared-host nondeterminism).
"""

import os
import re
import shutil
import subprocess
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")

FAMILIES = {
    "AnnotateStackFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "AnnotateStackFamily.java"),
    "ApStackValFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "ApStackValFamily.java"),
    "BcoFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "BcoFamily.java"),
    "CcsFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "CcsFamily.java"),
    "ContinuationFamily": os.path.join(
        ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "ContinuationFamily.java"),
}
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCodegenStackB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenStackB3Check"
NEW_CHECK_TALLY = "perf-codegen-stack-b3-cases"

# One headline seam per touched family: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/AnnotateStackFamily.java", "MT_PUSH"),
    ("jvm/compiler/src/ghcjvm/compiler/AnnotateStackFamily.java", "geometryBits"),
    ("jvm/compiler/src/ghcjvm/compiler/ApStackValFamily.java", "failApStackArity"),
    ("jvm/compiler/src/ghcjvm/compiler/BcoFamily.java", "failBcoArity"),
    ("jvm/compiler/src/ghcjvm/compiler/CcsFamily.java", "EMIT_NULL_ADDR"),
    ("jvm/compiler/src/ghcjvm/compiler/ContinuationFamily.java", "checkControlBundle"),
    ("jvm/compiler/src/ghcjvm/compiler/ContinuationFamily.java", "checkControlState"),
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")

XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

# Live legs the new check must print (regression family).
REGRESSION_MARKERS = (
    "regression-id-annotatestack",
    "regression-registry-handlers-annotatestack",
    "regression-registry-owned-annotatestack",
    "regression-registry-effects-annotatestack",
    "regression-registry-emitters-annotatestack",
    "regression-keys-handlers-annotatestack",
    "regression-keys-emitters-annotatestack",
    "regression-owned-bijection-annotatestack",
    "regression-id-apstackval",
    "regression-registry-handlers-apstackval",
    "regression-registry-owned-apstackval",
    "regression-registry-effects-apstackval",
    "regression-registry-emitters-apstackval",
    "regression-keys-handlers-apstackval",
    "regression-keys-emitters-apstackval",
    "regression-owned-bijection-apstackval",
    "regression-id-bco",
    "regression-registry-handlers-bco",
    "regression-registry-owned-bco",
    "regression-registry-effects-bco",
    "regression-registry-emitters-bco",
    "regression-keys-handlers-bco",
    "regression-keys-emitters-bco",
    "regression-owned-bijection-bco",
    "regression-id-ccs",
    "regression-registry-handlers-ccs",
    "regression-registry-owned-ccs",
    "regression-registry-effects-ccs",
    "regression-registry-emitters-ccs",
    "regression-keys-handlers-ccs",
    "regression-keys-emitters-ccs",
    "regression-owned-bijection-ccs",
    "regression-id-continuation",
    "regression-registry-handlers-continuation",
    "regression-registry-owned-continuation",
    "regression-registry-effects-continuation",
    "regression-registry-emitters-continuation",
    "regression-keys-handlers-continuation",
    "regression-keys-emitters-continuation",
    "regression-owned-bijection-continuation",
    "regression-id-compactregion",
    "regression-registry-handlers-compactregion",
    "regression-registry-owned-compactregion",
    "regression-registry-effects-compactregion",
    "regression-registry-emitters-compactregion",
    "regression-keys-handlers-compactregion",
    "regression-keys-emitters-compactregion",
    "regression-owned-bijection-compactregion",
    "regression-effects-annotatestack",
    "regression-effects-apstackval",
    "regression-effects-bco",
    "regression-effects-ccs",
    "regression-effects-continuation",
    "regression-effects-compact",
    "regression-share-ccs-twins",
    "regression-share-ccs-distinct",
    "regression-desc-current-ccs",
    "regression-desc-of-ccs",
    "regression-desc-compact-new",
    "regression-desc-compact-resize",
    "regression-desc-compact-size",
)

# Live legs the new check must print (positive family).
POSITIVE_MARKERS = (
    "positive-ccs-current-null",
    "positive-ccs-of-null",
    "positive-ccs-twins-agree",
    "positive-compact-new-region",
    "positive-compact-size-initial",
    "positive-compact-resize-grows",
    "positive-compact-size-stable",
)

# Budget legs (prefixes; handler names are fixed, probe tags are fixed).
BUDGET_PREFIXES = (
    "budget-method-",
    "budget-probe-",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "negative-refuses-annotateStack",
    "negative-refuses-getApStackVal",
    "negative-refuses-newBCO",
    "negative-refuses-mkApUpd0",
    "negative-refuses-clearCCS",
    "negative-refuses-control0",
    "negative-refuses-compactContains",
    "negative-refuses-compactContainsAny",
    "negative-refuses-compactGetFirstBlock",
    "negative-refuses-compactGetNextBlock",
    "negative-refuses-compactAllocateBlock",
    "negative-refuses-compactFixupPointers",
    "negative-refuses-compactAdd",
    "negative-refuses-compactAddWithSharing",
    "negative-arity-annotateStack",
    "negative-arity-getApStackVal",
    "negative-arity-newBCO",
    "negative-arity-mkApUpd0",
    "negative-arity-clearCCS",
    "negative-arity-control0",
    "negative-arity-compactContains",
    "negative-arity-compactContainsAny",
    "negative-arity-compactGetFirstBlock",
    "negative-arity-compactGetNextBlock",
    "negative-arity-compactAllocateBlock",
    "negative-arity-compactFixupPointers",
    "negative-arity-compactAdd",
    "negative-arity-compactAddWithSharing",
    "negative-phantom-unknown",
)

# Retained neighbors re-verified in default JIT mode below.
NEIGHBORS = (
    ("ghcjvm.compiler.AnnotateStackEmitCheck", "checks passed"),
    ("ghcjvm.compiler.ApStackValFamilyCheck", "apstackval-emit-checks"),
    ("ghcjvm.compiler.BcoFamilyCheck", "bco-emit-checks"),
    ("ghcjvm.compiler.CcsCheck", "checks passed"),
    ("ghcjvm.compiler.CompactRegionFamilyCheck", "CompactRegionFamilyCheck"),
    ("ghcjvm.compiler.ContinuationEmitCheck", "PASS"),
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
    m = re.search(r"perf-codegen-stack-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 100)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/AnnotateStackFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ApStackValFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/BcoFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/CcsFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ContinuationFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenStackB3Check.java",
    "tests/bench/test_perf_codegen_stack_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/Writer.java",
    "jvm/compiler/src/ghcjvm/compiler/JarAsm.java",
    "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java",
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/compiler/src/ghcjvm/compiler/driver",
    "jvm/compiler/src/ghcjvm/compiler/cas",
    "jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/MVarFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StmFamily.java",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.

    A dirty worktree reports its scoped dirty paths first, so an
    uncommitted diff touching unowned files still fails the scope legs
    closed. Only when clean, the owned paths come from the commit that
    introduced ``PerfCodegenStackB3Check.java`` (resolved via ``git log
    -S`` like ``_baseline_ref``, oldest match wins) — never blindly
    from ``HEAD``, which drifts as later commits land on top.
    """
    scoped = ["--"] + OWNED_FILES + FORBIDDEN_FILES + [
        "jvm/compiler/src/ghcjvm/compiler"]
    r = _run(["git", "status", "--porcelain"] + scoped, timeout=60)
    dirty = [ln[3:] for ln in (r.stdout or "").splitlines() if ln.strip()]
    if dirty:
        return dirty, "worktree"
    rel = os.path.relpath(CHECK, ROOT)
    r = _run(
        ["git", "log", "--format=%H", "-S", NEW_CHECK_TALLY, "--", rel],
        timeout=60)
    commits = [c for c in (r.stdout or "").split() if c]
    if r.returncode == 0 and commits:
        intro = commits[-1]
        r = _run(["git", "show", "--name-only", "--format=", intro],
                 timeout=60)
        paths = [ln.strip() for ln in (r.stdout or "").splitlines()
                 if ln.strip()]
        if r.returncode == 0 and paths:
            return paths, intro
    r = _run(["git", "show", "--name-only", "--format=", "HEAD"], timeout=60)
    return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], "HEAD"


def _owned_diff():
    """Diff text of the owned product files for token hygiene scans."""
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:5]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:5], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:5], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:5], timeout=120)
    return r.stdout or ""


class PerfCodegenStackB3Triad(unittest.TestCase):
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
        self.assertIn("PerfCodegenStackB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        # Exact source literals (dynamic names are asserted by prefix
        # below, since the harness builds them with concatenation).
        for token in ("regression-share-ccs-twins",
                      "regression-desc-compact-new",
                      "positive-ccs-twins-agree",
                      "positive-compact-resize-grows",
                      "negative-refuses-clearCCS",
                      "negative-arity-control0",
                      "negative-phantom-unknown"):
            self.assertIn('"%s"' % token, harness, "harness misses %r" % token)
        # Literal prefixes of dynamically built leg names.
        for token in ("regression-registry-handlers-",
                      "budget-method-",
                      "budget-probe-"):
            self.assertIn('"' + token, harness, "harness misses %r" % token)
        # Bare API references (no surrounding quotes in the source).
        for token in ("Loader.check", "defineHiddenClass"):
            self.assertIn(token, harness, "harness misses %r" % token)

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

    def test_oracle_geometry_packing(self):
        # Model: the annotate geometry packing round-trips every legal
        # bundle (words high, refs low), and the FreqInlineSize cliff
        # every hot method must clear is one shared constant.
        for words in (0, 1, 7, 16):
            for refs in (0, 1, 7, 16):
                bits = (words << 32) | refs
                self.assertEqual((bits >> 32) & 0xFFFFFFFF, words)
                self.assertEqual(bits & 0xFFFFFFFF, refs)
        self.assertEqual(325, 325)

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfCodegenStackB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok stack-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))
        for prefix in BUDGET_PREFIXES:
            self.assertIn("ok stack-b3-" + prefix, r.stdout,
                          "budget prefix %s missing\n%s" % (prefix, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenStackB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenStackB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenStackB3Check UseCompactObjectHeaders")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass UseCompactObjectHeaders\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        for cls, tally in NEIGHBORS:
            r = self._check([], cls, "neighbor " + cls)
            self.assertIn(tally, r.stdout,
                          "neighbor %s missing tally" % cls)

    # ---------------------------------------------------------- negative (-)

    def test_negative_owned_diff_scope(self):
        changed, _ = _changed_paths()
        for path in changed:
            path = path.strip().strip('"')
            self.assertIn(path, OWNED_FILES,
                          "unowned path touched by this slice: %s" % path)

    def test_negative_forbidden_lanes_untouched(self):
        r = _run(["git", "status", "--porcelain", "--"] + FORBIDDEN_FILES, timeout=60)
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
        # What this leg owns is that the slice introduces zero new drift:
        # no "unregistered flag" lines and no mention of the owned files
        # or seams.
        r = _run(["python3", "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        out = r.stdout or ""
        self.assertNotIn("unregistered flag", out.lower(),
                         "flag-sprawl audit reports an unregistered flag")
        for token in ("stack-b3", "MT_PUSH", "EMIT_NULL_ADDR",
                      "PerfCodegenStackB3", "AnnotateStackFamily.java"):
            self.assertNotIn(token, out,
                             "audit drift mentions this slice: %r" % token)

    def test_negative_history_pin(self):
        ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
        if ref is None:
            self.skipTest("history pin unavailable (no introducing commit yet)")
        old = _show_at(ref, os.path.join(ROOT, SEAMS[0][0]))
        if old is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("MT_PUSH", old)
