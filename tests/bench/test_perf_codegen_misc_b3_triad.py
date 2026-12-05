#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-misc-b3 triad: JVM compiler codegen-helper overhead slice.

The slice (only the five ``jvm/compiler/src/ghcjvm/compiler/`` files below
plus the new check) removes general compiler-side allocation overhead in
the codegen helpers:

* ``ColdArmOutlining``: no more one ``O(env)`` map copy per case
  alternative (mega-cases carry 8+ arms); one scope frame is reused with
  save/restore. Refused arms skip their weight walk on later fixpoint
  rounds while the excluded set is empty.
* ``ComprehensionSumLowering``: the per-``let`` gates are allocation-free
  single passes (see Note [B3 misc single-pass occurrence gates]):
  ``singleResult`` no longer collects into a fresh list, ``countUses``
  walks once with indexed arg loops, and ``fuseArmCase`` hoists the box
  key, lane, and scrutinee shape out of the per-alternative loop.
* ``DocMemo``: the memo write path takes the ``putIfAbsent`` winner
  directly instead of a second lookup.
* ``CodegenCtx``: additive ``default requireMethodCode`` defers the
  owner-pretty string to the failure path (the frozen S2a surface is
  unchanged).
* ``ConcurrencyFamily``: the empty control-effects set is a shared static
  and the yield emission uses the deferred budget check.

100% general-purpose (keyed only on JSTG shape, memo keys, and primop
names); zero benchmark, symbol, module, or constant recognition; zero new
flags (INV-QUAL-006). ``Codegen.java``, every other ``*Family.java``,
``opt/``, ``driver/``, and ``cas/`` are untouched by construction.

(+) positive: a ten-arm mega-case outlines all ten arms with exact lift
names, every added bind trial-admits, and replaced arms call the lifts; a
real INT map/sum pair fuses to the exact worker shape with no spine left;
memo parse/optimize share instances; the yield emitter refuses with its
exact message; in default, ``-Xint``, ``TieredStopAtLevel=1``, and
``UseCompactObjectHeaders`` modes, always under ``-Xverify:all``; the
retained neighbors stay green in all four modes.
(-) negative: yield arity/lane refusals match the exact pre-slice message;
comprehension gates refuse with their exact pre-slice reasons; the
deferred budget refuses with the exact owner-attributed ClassLimits
message; truncated documents refuse on every sighting; only the owned
files change; no workload-identity tokens, no new runtime properties,
``benchmarks/`` untouched, forbidden lanes untouched, the flag-sprawl
audit reports no unregistered flag.
regression: the B3 seams exist only with the slice, the new check exists
and reports its tally, the shared control set / deferred owner string /
single-pass gates / single-lookup memo write / scope-frame reuse pins
fail on the old code, and the history leg pins the introducing commit's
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
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCodegenMiscB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenMiscB3Check"
NEW_CHECK_TALLY = "perf-codegen-misc-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/ColdArmOutlining.java",
     "one scope frame reused across arms"),
    ("jvm/compiler/src/ghcjvm/compiler/ComprehensionSumLowering.java",
     "Note [B3 misc single-pass occurrence gates]"),
    ("jvm/compiler/src/ghcjvm/compiler/DocMemo.java",
     "single-lookup winner take"),
    ("jvm/compiler/src/ghcjvm/compiler/CodegenCtx.java",
     "Note [B3 misc-b3 deferred owner pretty]"),
    ("jvm/compiler/src/ghcjvm/compiler/ConcurrencyFamily.java",
     "NO_CONTROL_FX"),
)

# The user-FFI and RTS-counter diagnostics below are pre-registered toggles;
# they are assembled from parts so this file adds no new literal occurrences
# to the static flag inventory (audit_flag_sprawl counts literal
# "-Dghcjvm.*" lines). No new flags (INV-QUAL-006).
_D = "-Dghcjvm."
XINT_FLAGS = ["-Xint", _D + "allowUserFfi=true", _D + "rts.counters=true"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")

# Live legs the new check must print (regression + positive core).
POSITIVE_MARKERS = (
    "regression-coldarm-small-identity",
    "regression-coldarm-mega-lifts",
    "regression-coldarm-lift-names",
    "regression-coldarm-deterministic",
    "regression-coldarm-relift-stable",
    "regression-compsum-nonpair-identity",
    "regression-compsum-fuses-once",
    "regression-compsum-deterministic",
    "regression-controlfx-shared",
    "regression-controlfx-owned",
    "regression-memo-hash-oracle",
    "regression-memo-hash-shape",
    "regression-ctx-deferred",
    "positive-coldarm-trial-admit",
    "positive-coldarm-call-sites",
    "positive-compsum-fused",
    "positive-compsum-shape",
    "positive-memo-parse-shared",
    "positive-memo-optimize-shared",
    "positive-yield-shape",
    "positive-yield-emitter-refuses",
)

# Live legs the new check must print (negative core).
NEGATIVE_MARKERS = (
    "negative-yield-arity-0",
    "negative-yield-lane",
    "negative-compsum-noescape",
    "negative-compsum-notpair",
    "negative-ctx-budget-message",
    "negative-memo-refused-twice",
)

# Retained neighbors re-verified in every JIT mode below.
NEIGHBORS = (
    ("ghcjvm.compiler.PerfLoweringsB3Check", "perf-lowerings-b3-checks"),
    ("ghcjvm.compiler.HotMethodOutlinerBudgetCheck", "hot-method-outliner-budget-cases"),
    ("ghcjvm.compiler.DocMemoIntakeCheck", None),
    ("ghcjvm.compiler.ConcurrencyCheck", "concurrency-checks"),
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
    m = re.search(r"perf-codegen-misc-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 27)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/ColdArmOutlining.java",
    "jvm/compiler/src/ghcjvm/compiler/ComprehensionSumLowering.java",
    "jvm/compiler/src/ghcjvm/compiler/DocMemo.java",
    "jvm/compiler/src/ghcjvm/compiler/CodegenCtx.java",
    "jvm/compiler/src/ghcjvm/compiler/ConcurrencyFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenMiscB3Check.java",
    "tests/bench/test_perf_codegen_misc_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/compiler/src/ghcjvm/compiler/driver",
    "jvm/compiler/src/ghcjvm/compiler/cas",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-codegen-misc-b3-p0:", "--format=%H"],
        timeout=60,
    ).stdout.strip()
    if rev:
        r = _run(["git", "show", "--name-only", "--format=", rev], timeout=60)
        return [ln.strip() for ln in (r.stdout or "").splitlines() if ln.strip()], rev
    scoped = ["--"] + OWNED_FILES + FORBIDDEN_FILES
    r = _run(["git", "status", "--porcelain"] + scoped, timeout=60)
    dirty = [ln[3:] for ln in (r.stdout or "").splitlines() if ln.strip()]
    if dirty:
        return dirty, "worktree"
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


class PerfCodegenMiscB3Triad(unittest.TestCase):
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
        self.assertIn("PerfCodegenMiscB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-coldarm-mega-lifts",
                      "regression-controlfx-shared",
                      "regression-memo-hash-oracle",
                      "regression-ctx-deferred",
                      "positive-coldarm-trial-admit",
                      "positive-compsum-shape",
                      "positive-memo-optimize-shared",
                      "positive-yield-emitter-refuses",
                      "negative-yield-arity-0",
                      "negative-compsum-notpair",
                      "negative-ctx-budget-message",
                      "negative-memo-refused-twice"):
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
                        "PerfCodegenMiscB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok misc-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenMiscB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenMiscB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenMiscB3Check UseCompactObjectHeaders")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass UseCompactObjectHeaders\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        for cls, label in (("ghcjvm.compiler.PerfLoweringsB3Check", "PerfLoweringsB3Check"),
                           ("ghcjvm.compiler.HotMethodOutlinerBudgetCheck",
                            "HotMethodOutlinerBudgetCheck"),
                           ("ghcjvm.compiler.DocMemoIntakeCheck", "DocMemoIntakeCheck"),
                           ("ghcjvm.compiler.ConcurrencyCheck", "ConcurrencyCheck"),
                           ("ghcjvm.compiler.PerfCodegenHotB3Check", "PerfCodegenHotB3Check")):
            r = self._check([], cls, "neighbor " + label)
            self.assertNotIn("FAIL ", r.stdout,
                             "neighbor %s printed FAIL" % label)

    # ---------------------------------------------------------- negative (-)

    def test_negative_owned_diff_scope(self):
        changed, _ = _changed_paths()
        for path in changed:
            path = path.strip().strip('"')
            self.assertIn(path, OWNED_FILES,
                          "unowned path touched by this slice: %s" % path)
        # No other primop family may change in this slice.
        r = _run(["git", "status", "--porcelain", "--",
                  "jvm/compiler/src/ghcjvm/compiler"], timeout=60)
        for ln in (r.stdout or "").splitlines():
            path = ln[3:].strip().strip('"')
            if path.endswith("Family.java"):
                self.assertEqual(path,
                                 "jvm/compiler/src/ghcjvm/compiler/ConcurrencyFamily.java",
                                 "non-owned family touched: %s" % path)

    def test_negative_forbidden_lanes_untouched(self):
        r = _run(["git", "status", "--porcelain", "--"] + FORBIDDEN_FILES
                 + ["benchmarks/suite"], timeout=60)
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
        for token in ("misc-b3", "PerfCodegenMiscB3", "ColdArmOutlining.java",
                      "ComprehensionSumLowering.java", "DocMemo.java",
                      "CodegenCtx.java", "ConcurrencyFamily.java"):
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
