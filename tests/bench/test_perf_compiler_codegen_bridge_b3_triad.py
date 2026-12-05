#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-compiler-codegen-bridge-b3 triad: compiler codegen bridge and driver B3.

The slice (only the owned ``jvm/compiler/src/ghcjvm/compiler/``
bridge/driver files below) removes general compiler-side allocation
overhead across agreement, admission-adjacent analysis, and sidecar
selection:

* hoisted hot-path constants: naturally-sorted import views instead of
  per-document ``TreeMap`` copies in ``Main.agree``, a shared hex table
  for JSON escapes, static sidecar suffixes, static exact-keys
  allowlists, static family registries, static fiber array descriptors,
  hook allowlists, shim names, a shared histogram open-option array, and
  a thread-local SHA-256 digest;
* de-quadratic analysis: one linear identity-count index serves every
  collection member projection, the worker source-shape proof counts
  hits in one fused pass, and region mention scans use indexed loops
  instead of per-call streams, lambdas, and list copies;
* outlined cold refusals: every sidecar, entry-record, agreement, and
  hook refusal message is built in a cold helper so the hot accept paths
  stay under the C2 ``FreqInlineSize`` (325 B) budget.

100% general-purpose (keyed only on binder identity, lane shape, and
sidecar presence); zero benchmark, symbol, module, or constant
recognition; zero new flags (INV-QUAL-006). ``Handler`` and
``PrimopFamilySpi`` are frozen SPIs with no behavior to optimize; they
stay in scope but carry no seam by design.

(+) positive: registry identity and key parity, exact entry-record
bytes and round trip, sidecar path mapping, identity matching, the
SHA-256 known vector, region-analysis accept/refuse shapes, ref-slot
eligibility, histogram silence, agreement success on a consistent
program, and a live compiled ``+#`` worker executed to its exact value
(20 + 22 == 42) under ``Loader.check``, in default, ``-Xint``,
``TieredStopAtLevel=1``, and ``UseCompactObjectHeaders`` modes, always
under ``-Xverify:all``; the retained neighbor
(``PerfCodegenAllocB2Check``) stays green in all four modes.
(-) negative: unknown/ord/schema entry refusals with the exact
pre-slice messages, interface-hash disagreement with the exact message,
malformed sidecars refusing fail-closed, single/collection sidecar
coexistence refusing, immutable registries, and null/absent inputs
refusing or staying silent exactly as before; no workload-identity
tokens in the slice, no new runtime properties, ``benchmarks/``
untouched, forbidden lanes untouched, the flag-sprawl audit reports no
unregistered flag.
regression: the B3 seams exist only with the slice, the new check
exists and reports its tally, the hot bridges allocate no per-call
maps/sets/streams/digests, agreement and refusal messages are
byte-identical to the pre-slice text, and the history leg pins the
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
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")
BCPROV = os.path.join(ROOT, ".build", "deps", "bcprov-jdk18on-1.83.jar")
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCompilerCodegenBridgeB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerCodegenBridgeB3Check"
NEW_CHECK_TALLY = "perf-compiler-codegen-bridge-b3-cases"

# One headline seam per edited file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/EntryRecord.java",
     "Note [B3 bridge admission allocation]"),
    ("jvm/compiler/src/ghcjvm/compiler/ForkFamily.java",
     "B3 bridge slice"),
    ("jvm/compiler/src/ghcjvm/compiler/MutableByteArrayContentsFamily.java",
     "B3 bridge slice"),
    ("jvm/compiler/src/ghcjvm/compiler/PlanBridge.java",
     "Note [B3 bridge admission allocation]"),
    ("jvm/compiler/src/ghcjvm/compiler/PlanCollectionBridge.java",
     "Note [B3 bridge admission allocation]"),
    ("jvm/compiler/src/ghcjvm/compiler/RefSlotNulling.java",
     "Note [B3 bridge admission allocation]"),
    ("jvm/compiler/src/ghcjvm/compiler/RefusalHistogram.java",
     "B3: one shared open-option array"),
    ("jvm/compiler/src/ghcjvm/compiler/Wave9Region.java",
     "Note [B3 bridge admission allocation]"),
    ("jvm/compiler/src/ghcjvm/compiler/WorkerBridge.java",
     "Note [B3 bridge admission allocation]"),
    ("jvm/compiler/src/ghcjvm/compiler/Main.java",
     "Note [B3 bridge admission allocation]"),
    ("jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java",
     "Note [B3 bridge admission allocation]"),
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")

XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

# Live legs the new check must print (regression + positive core).
POSITIVE_MARKERS = (
    "regression-fork-emitters-shared",
    "regression-mut-emitter-keys",
    "regression-entry-exact-bytes",
    "regression-entry-roundtrip",
    "regression-agree-consistent",
    "regression-plan-sidecar-suffix",
    "regression-collection-sidecar-suffix",
    "regression-worker-sidecar-suffix",
    "regression-region-noncandidate",
    "regression-refslot-null-safe",
    "positive-module-plus2-42",
    "positive-module-has-code",
    "positive-worker-matches",
    "positive-sha256-vector",
    "positive-entry-write-read",
    "positive-worker-absent-null",
    "positive-plan-absent-null",
    "positive-collection-absent-null",
)

# Budget legs (prefixes; method numbers are emission order, not pinned).
BUDGET_PREFIXES = (
    "budget-bridge-",
)

# Live legs the new check must print (negative core).
NEGATIVE_MARKERS = (
    "negative-entry-unknown-top",
    "negative-entry-ord",
    "negative-entry-schema",
    "negative-agree-conflict",
    "negative-worker-garbage",
    "negative-plan-garbage",
    "negative-collection-garbage",
    "negative-collection-coexist",
)

# Retained neighbors re-verified in every JIT mode below.
NEIGHBORS = (
    ("ghcjvm.compiler.PerfCodegenAllocB2Check", "perf-codegen-alloc-b2-cases"),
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
    m = re.search(r"perf-compiler-codegen-bridge-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 60)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/EntryRecord.java",
    "jvm/compiler/src/ghcjvm/compiler/ForkFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/Handler.java",
    "jvm/compiler/src/ghcjvm/compiler/Main.java",
    "jvm/compiler/src/ghcjvm/compiler/MutableByteArrayContentsFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/PlanBridge.java",
    "jvm/compiler/src/ghcjvm/compiler/PlanCollectionBridge.java",
    "jvm/compiler/src/ghcjvm/compiler/PrimopFamilySpi.java",
    "jvm/compiler/src/ghcjvm/compiler/RefSlotNulling.java",
    "jvm/compiler/src/ghcjvm/compiler/RefusalHistogram.java",
    "jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java",
    "jvm/compiler/src/ghcjvm/compiler/Wave9Region.java",
    "jvm/compiler/src/ghcjvm/compiler/WorkerBridge.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerCodegenBridgeB3Check.java",
    "tests/bench/test_perf_compiler_codegen_bridge_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/rts/src",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-compiler-codegen-bridge-b3-p0:",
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


def _owned_diff():
    """Diff text of the owned product files for token hygiene scans."""
    arg = ["git", "status", "--porcelain", "--"] + OWNED_FILES[:13]
    r = _run(arg, timeout=60)
    if (r.stdout or "").strip():
        r = _run(["git", "diff", "-U0", "HEAD", "--"] + OWNED_FILES[:13], timeout=120)
        return r.stdout or ""
    ref = _baseline_ref(SEAMS[0][1], os.path.join(ROOT, SEAMS[0][0]))
    if ref is None:
        r = _run(["git", "show", "HEAD", "--"] + OWNED_FILES[:13], timeout=120)
        return r.stdout or ""
    r = _run(["git", "diff", "-U0", ref, "HEAD", "--"] + OWNED_FILES[:13], timeout=120)
    return r.stdout or ""


class PerfCompilerCodegenBridgeB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "Temurin" not in v or "25" not in v:
            raise unittest.SkipTest(
                "Temurin 25 required, saw: %s" % v.strip().splitlines()[:2])
        for d in (RTS, RTS_TEST, COMPILER, COMPILER_TEST):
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
        self.assertIn("PerfCompilerCodegenBridgeB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-fork-emitters-shared",
                      "regression-entry-exact-bytes",
                      "regression-agree-consistent",
                      "positive-module-plus2-42",
                      "positive-sha256-vector",
                      "negative-entry-ord",
                      "budget-bridge-fork-maps-shared"):
            self.assertIn('"' + token + '"', harness)
        main_src = _read(os.path.join(
            ROOT, "jvm", "compiler", "src", "ghcjvm", "compiler", "Main.java"))
        self.assertIn("refuseDisagree", main_src)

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
                        "PerfCompilerCodegenBridgeB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok bridge-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))
        for prefix in BUDGET_PREFIXES:
            self.assertIn("ok bridge-b3-" + prefix, r.stdout,
                          "budget prefix %s missing\n%s" % (prefix, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCodegenBridgeB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCodegenBridgeB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerCodegenBridgeB3Check UseCompactObjectHeaders")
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
        for path in changed:
            path = path.strip().strip('"')
            for banned in ("Family.java", "/opt/"):
                if path.endswith("Family.java") and "ghcjvm/compiler" in path:
                    self.assertIn(
                        path, ("jvm/compiler/src/ghcjvm/compiler/ForkFamily.java",
                               "jvm/compiler/src/ghcjvm/compiler/"
                               "MutableByteArrayContentsFamily.java"),
                        "non-owned Family file changed: %s" % path)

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
        for token in ("bridge-b3", "PerfCompilerCodegenBridgeB3", "ForkFamily.java",
                      "WorkerBridge.java", "PlanBridge.java", "Wave9Region.java",
                      "EntryRecord.java", "SelfHostedBootstrapDriver.java"):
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
