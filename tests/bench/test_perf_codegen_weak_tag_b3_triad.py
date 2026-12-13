#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-codegen-weak-tag-b3 triad: JVM compiler-emission allocation slice over
the prompt-tag, stable-name, stable-pointer (cell and plain), tag,
tag-to-enum, thread, thread-observe, and weak primop lanes.

The slice (only the nine ``jvm/compiler/src/ghcjvm/compiler/{PromptTag,
StableName,StablePtrCell,StablePtr,Tag,TagToEnum,Thread,ThreadObserve,
Weak}Family.java`` files change) removes per-emission and per-query
compiler allocations from every hot path, 100% general-purpose (keyed only
on frozen row facts bound at family registration; no symbol, module, or
constant recognition; no new flags):

* per-query registries: ``handlers()`` / ``codegenOwned()`` /
  ``controlEffects()`` built a fresh immutable per call in the prompt-tag
  (non-empty effect set), thread (fresh single-row map and sets), and the
  seven empty-registry families; one static instance per family now serves
  every query (the ``EMITTERS`` maps and the ``HANDLERS.keySet()`` owned
  views were already frozen singletons);
* per-emission descriptors and shapes: the prompt handler rebuilt its
  single-element result-reps list on every site (now ``LIFTED_RESULTS``);
  the kill-thread handler rebuilt the resume-probe descriptor and the empty
  tail-delivery list on every site (now ``MT_CAN_RESUME`` / ``NO_VALS``);
* shared row lowerings: the twelve stable-cell emitters were twelve
  near-identical lambdas; four shared lowerings (``emitBaRead`` /
  ``emitBaWrite`` / ``emitOffRead`` / ``emitOffWrite``) now serve all twelve
  rows with byte-identical emission;
* cold refusal arms: every remaining inline ``throw new Codegen.Failure``
  in the prompt and kill-thread handlers now routes through a private
  static ``fail*`` factory, so the hot emit methods carry the branch but not
  the construction (the tag, tag-to-enum, and weak families already carried
  that treatment; their registries are pinned here with one added shared
  empty set each, and the three larger control-flow lowerings keep their
  exact emission above the 325 B cliff with no budget leg claiming them).

(+) positive: the fiber-free plain emitters execute to exact values
through ``Loader.check``-plus-HotSpot-define-time-verified probes (fresh
prompt tags are distinct; stable-name ids are identity-memoized and
distinct across entries; stable-pointer deref returns the identical payload
with carrier-identity equality), and the retained neighbors
(``PromptTagEmitCheck``, ``StablePtrCheck``, ``StablePtrCellEmitCheck``,
``ThreadEmitCheck``, ``KillThreadResumeCheck``) stay green — the new check
itself runs in default, ``-Xint``, ``TieredStopAtLevel=1``, and
``UseCompactObjectHeaders`` modes, always under ``-Xverify:all``.
(-) negative: every codegen-owned emitter refuses with its exact
pre-slice message, every handler refuses short inputs with its exact
pre-slice message, the validating plain emitter refuses bad shapes, and
unknown primops resolve to ``null``; no new runtime properties,
``benchmarks/`` untouched, forbidden lanes untouched, and the
flag-sprawl audit reports no unregistered flag.
regression: the hoist seams exist only with the slice (the kill-thread
registry identities and the tag-handler alias fail on the pre-slice
shapes), every registry is call-stable, every touched emitter keeps its
exact entry descriptor in the emitted bytes, every pinned emit method and
probe stays under 325 B, and the history leg pins the introducing
commit's parent as the comparison point.
No timing assertions: wall-clock lines are recorded for evidence only
(shared-host nondeterminism).

Excluded neighbors (pre-existing environmental gaps in this sparse
worktree, unrelated to the slice: the slice touches no fixtures and no
native code): ``ThreadObserveEmitCheck`` aborts on a missing committed
fixture (``tests/fixtures/ghcjvm/compiler/threadobserve/LPositive.jstg.json`` exists nowhere in
the repo), and ``WeakQualSourceCheck`` fails its ``native signal lib
present`` leg with no built native signal library here.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCodegenWeakTagB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCodegenWeakTagB3Check"
NEW_CHECK_TALLY = "perf-codegen-weak-tag-b3-cases"

# One headline seam per touched family: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/PromptTagFamily.java", "LIFTED_RESULTS"),
    ("jvm/compiler/src/ghcjvm/compiler/StableNameFamily.java", "EMPTY_HANDLERS"),
    ("jvm/compiler/src/ghcjvm/compiler/StablePtrCellFamily.java", "emitBaRead"),
    ("jvm/compiler/src/ghcjvm/compiler/StablePtrFamily.java", "NO_OWNED"),
    ("jvm/compiler/src/ghcjvm/compiler/TagFamily.java", "NO_FX"),
    ("jvm/compiler/src/ghcjvm/compiler/TagToEnumFamily.java", "NO_FX"),
    ("jvm/compiler/src/ghcjvm/compiler/ThreadFamily.java", "MT_CAN_RESUME"),
    ("jvm/compiler/src/ghcjvm/compiler/ThreadObserveFamily.java", "NO_OWNED"),
    ("jvm/compiler/src/ghcjvm/compiler/WeakFamily.java", "NO_FX"),
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")

XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COBJ_FLAGS = ["-XX:+UseCompactObjectHeaders"]

_FAM_IDS = (
    "prompttag",
    "stablename",
    "stableptrcell",
    "stableptr",
    "tag",
    "tagtoenum",
    "thread",
    "threadobserve",
    "weak",
)

_REG_KINDS = (
    "regression-id-",
    "regression-registry-handlers-",
    "regression-registry-owned-",
    "regression-registry-effects-",
    "regression-registry-emitters-",
    "regression-keys-handlers-",
    "regression-keys-emitters-",
    "regression-owned-bijection-",
)

# Live legs the new check must print (regression family).
REGRESSION_MARKERS = tuple(
    kind + fam for fam in _FAM_IDS for kind in _REG_KINDS
) + (
    "regression-effects-prompttag",
    "regression-effects-stablename",
    "regression-effects-stableptrcell",
    "regression-effects-stableptr",
    "regression-effects-tag",
    "regression-effects-tagtoenum",
    "regression-effects-thread",
    "regression-effects-threadobserve",
    "regression-effects-weak",
    "regression-owned-thread",
    "regression-share-tag-alias",
    "regression-share-tag-distinct",
    "regression-share-thread-handlers",
    "regression-share-thread-owned",
    "regression-share-thread-effects",
    "regression-share-prompt-effects",
    "regression-share-cell-emitBaRead",
    "regression-share-cell-emitBaWrite",
    "regression-share-cell-emitOffRead",
    "regression-share-cell-emitOffWrite",
    "regression-desc-new-prompt-tag",
    "regression-desc-make-stable-name",
    "regression-desc-stable-name-to-int",
    "regression-desc-make-stable-ptr",
    "regression-desc-deref-stable-ptr",
    "regression-desc-eq-stable-ptr",
) + tuple(
    "regression-desc-cell-" + op.replace("#", "").replace("StablePtr", "-stable-ptr")
    for op in (
        "indexStablePtrArray#",
        "readStablePtrArray#",
        "indexWord8ArrayAsStablePtr#",
        "readWord8ArrayAsStablePtr#",
        "writeStablePtrArray#",
        "writeWord8ArrayAsStablePtr#",
        "indexStablePtrOffAddr#",
        "readStablePtrOffAddr#",
        "indexWord8OffAddrAsStablePtr#",
        "readWord8OffAddrAsStablePtr#",
        "writeStablePtrOffAddr#",
        "writeWord8OffAddrAsStablePtr#",
    )
) + (
    "regression-desc-my-thread-id",
    "regression-desc-thread-status",
    "regression-desc-label-thread",
    "regression-desc-thread-label",
    "regression-desc-is-current-thread-bound",
    "regression-desc-list-threads",
)

# Live legs the new check must print (positive family).
POSITIVE_MARKERS = (
    "positive-fresh-nonnull",
    "positive-fresh-distinct",
    "positive-stable-name-memoized",
    "positive-stable-name-distinct",
    "positive-stable-ptr-deref",
    "positive-stable-ptr-self-eq",
    "positive-stable-ptr-cross-ne",
)

# Budget legs (prefixes; probe tags are fixed, method names are fixed).
BUDGET_PREFIXES = (
    "budget-method-",
    "budget-probe-",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "negative-owned-prompt",
    "negative-owned-dataToTagSmall",
    "negative-owned-dataToTagLarge",
    "negative-owned-tagToEnum",
    "negative-owned-killThread",
    "negative-owned-mkWeak",
    "negative-owned-mkWeakNoFinalizer",
    "negative-owned-addCFinalizerToWeak",
    "negative-owned-deRefWeak",
    "negative-owned-finalizeWeak",
    "negative-arity-prompt",
    "negative-arity-dataToTagSmall",
    "negative-arity-dataToTagLarge",
    "negative-arity-tagToEnum",
    "negative-arity-killThread",
    "negative-arity-mkWeak",
    "negative-arity-mkWeakNoFinalizer",
    "negative-arity-addC",
    "negative-arity-deRefWeak",
    "negative-arity-finalizeWeak",
    "negative-shape-newPromptTag",
    "negative-phantom-unknown",
)

# Retained neighbors re-verified in default JIT mode (all green in this
# worktree; the two excluded neighbors are documented in the module
# docstring).
NEIGHBORS = (
    ("ghcjvm.compiler.PromptTagEmitCheck", "PromptTagEmitCheck PASS "),
    ("ghcjvm.compiler.StablePtrCheck", "StablePtrCheck family "),
    ("ghcjvm.compiler.StablePtrCellEmitCheck", "stableptrcell-emit-checks "),
    ("ghcjvm.compiler.ThreadEmitCheck", "thread-emit-checks "),
    ("ghcjvm.compiler.KillThreadResumeCheck", "KillThreadResumeCheck: "),
)


def _java_bin():
    jb = os.path.join(JAVA_HOME, "bin", "java")
    if os.path.isfile(jb) and os.access(jb, os.X_OK):
        return jb
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java available")


def _javac_bin():
    jb = os.path.join(JAVA_HOME, "bin", "javac")
    if os.path.isfile(jb) and os.access(jb, os.X_OK):
        return jb
    found = shutil.which("javac")
    if found:
        return found
    raise unittest.SkipTest("no javac available")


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
    m = re.search(r"perf-codegen-weak-tag-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 150)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/PromptTagFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StableNameFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StablePtrCellFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/StablePtrFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/TagFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/TagToEnumFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ThreadFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/ThreadObserveFamily.java",
    "jvm/compiler/src/ghcjvm/compiler/WeakFamily.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCodegenWeakTagB3Check.java",
    "tests/bench/test_perf_codegen_weak_tag_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/Writer.java",
    "jvm/compiler/src/ghcjvm/compiler/JarAsm.java",
    "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java",
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/compiler/src/ghcjvm/compiler/driver",
    "jvm/compiler/src/ghcjvm/compiler/cas",
    "jvm/rts",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-codegen-weak-tag-b3:", "--format=%H"],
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


class PerfCodegenWeakTagB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "Temurin" not in v or "25" not in v:
            raise unittest.SkipTest(
                "Temurin 25 required, saw: %s" % v.strip().splitlines()[:2])
        env = dict(os.environ)
        env["JAVA_HOME"] = JAVA_HOME
        env["PATH"] = os.path.join(JAVA_HOME, "bin") + os.pathsep + env.get("PATH", "")
        try:
            proc = subprocess.run(
                ["make", "rts-build-fast", "compiler-build-fast"],
                stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                cwd=ROOT, check=False, text=True, timeout=1500, env=env)
        except subprocess.TimeoutExpired:
            raise AssertionError("TIMEOUT building rts/compiler fast")
        if proc.returncode != 0:
            raise AssertionError(
                "make rts/compiler-build-fast failed\n%s" % (proc.stdout or "")[-4000:])
        for d in (RTS, COMPILER, COMPILER_TEST):
            if not os.path.isdir(d):
                raise unittest.SkipTest(
                    "build outputs missing (%s); run make first" % d)
        cls._tmp = tempfile.TemporaryDirectory(prefix="perf-codegen-weak-tag-b3-")
        cls.classes = os.path.join(cls._tmp.name, "classes")
        os.makedirs(cls.classes)
        jc = _javac_bin()
        b = subprocess.run(
            [jc, "--release", "25", "-Xlint:all", "-Werror",
             "-d", cls.classes, "-cp", COMPILER + ":" + RTS, CHECK],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            cwd=ROOT, text=True, timeout=600)
        if b.returncode != 0:
            raise AssertionError("targeted javac failed\n%s" % (b.stdout or "")[-4000:])

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _check(self, extra_jvm_flags, cls, label, timeout=900):
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + extra_jvm_flags
               + ["-cp", self.classes + ":" + COMPILER_TEST + ":" + COMPILER + ":"
                  + RTS, cls])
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
        self.assertIn("PerfCodegenWeakTagB3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        # Exact source literals (descriptor and owned legs build names
        # dynamically with concatenation; their dynamic prefixes are
        # asserted by prefix below).
        for token in ("regression-share-tag-alias",
                      "positive-stable-ptr-cross-ne",
                      "negative-arity-addC",
                      "negative-shape-newPromptTag",
                      "negative-phantom-unknown"):
            self.assertIn('"%s"' % token, harness, "harness misses %r" % token)
        # Literal prefixes of dynamically built leg names.
        for token in ("regression-registry-handlers-",
                      "negative-owned-",
                      "negative-arity-",
                      "regression-desc-",
                      "regression-share-cell-",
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

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfCodegenWeakTagB3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok weak-tag-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))
        for prefix in BUDGET_PREFIXES:
            self.assertIn("ok weak-tag-b3-" + prefix, r.stdout,
                          "budget prefix %s missing\n%s" % (prefix, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenWeakTagB3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenWeakTagB3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCodegenWeakTagB3Check UseCompactObjectHeaders")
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
        for token in ("weak-tag-b3", "PerfCodegenWeakTagB3", "PromptTagFamily.java",
                      "StableNameFamily.java", "StablePtrCellFamily.java",
                      "StablePtrFamily.java", "TagFamily.java", "TagToEnumFamily.java",
                      "ThreadFamily.java", "ThreadObserveFamily.java", "WeakFamily.java"):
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

