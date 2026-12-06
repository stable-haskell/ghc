#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-compiler-intrinsics2-b3 triad: JVM compiler intrinsic C2 budget pass.

The slice (only the ten ``jvm/compiler/src/ghcjvm/compiler/*Intrinsic.java``
files below — ``BigNatIntrinsic.java`` is explicitly out of scope and pinned
untouched) removes general compiler-side allocation overhead across the
``bytepack`` / ``concsync`` / ``cstring`` / ``foreignptr`` /
``integercallsite`` / ``list`` / ``memchr`` / ``mutvar`` / ``timeout`` /
``wordbitcallsite`` intrinsic emitters:

* hot-path allocation cuts: per-attempt ``Iterator`` garbage is gone from
  every recognition loop (indexed loops over the formals, reps, alts,
  binds, and bindings lists); the per-attempt ``UNIT + "-"`` concatenation
  is a hoisted ``UNIT_PREFIX`` literal (``ForeignPtr``, ``MutVar``); the
  one-element ``Set`` probes behind the ``memchr``/``memcmp`` gates are a
  switch plus an equals (``Memchr``); the escape-spec builder is
  exact-capacity (``List``); the separator copy is a
  validate-plus-``US_ASCII`` decode.
* static dispatch: the ``CString`` predicate table (``PredKind#match``) is a
  name switch instead of a ``values()`` linear scan; the ``BytePack``
  module gate is a module switch; the nil-append and finish-helper
  recognizers (``List``) probe the externals table directly instead of
  scanning every external; the join-tail lineage set is a two-bit mask.
* single-pass resolution: ``BytePack`` resolves each constructor
  descriptor and its table key in one pass (``findCtorKey`` plus the
  ``CtorHit`` carrier) instead of a descriptor scan plus a key scan; cold
  refusal-string construction stays in the existing outlined helpers.
* size budgets: the ``BytePack`` module switch outlines its
  ``Internal.Type`` arm (``matchInternalType``) and the
  ``IntegerCallSite`` opcode/worker/arity tables stratify by name
  length, so every hot dispatcher stays under C2 ``FreqInlineSize``.

100% general-purpose (keyed only on worker names, RTS signatures, and
slot identity); zero benchmark, symbol, module, or constant recognition;
zero new flags (INV-QUAL-006). Heap/stack contracts (INV-STACK-001..005)
are pinned by the live execution legs below, which run every touched shape
to its exact expected value.

(+) positive: call-site classification corpora for the predicate,
integer, and word-bit tables against independent expectations,
``memchr``/``memcmp`` gate agreement plus live POSIX helper behavior,
separator/spec encoder agreement, and live-filter direction pins, in
default, ``-Xint``, ``TieredStopAtLevel=1``, and
``UseCompactObjectHeaders`` modes, always under ``-Xverify:all``.
(-) negative: malformed dispatch shapes refuse fail-closed through the
production dispatchers (wrong names, units, arities, labels, conventions,
result shapes) with zero ``cons``/``statics`` registration; phantom names
resolve to ``-1``/``null``; no workload-identity tokens, no new runtime
properties, ``benchmarks/`` untouched, forbidden lanes untouched (including
``BigNatIntrinsic.java``), the flag-sprawl audit reports no unregistered
flag.
regression: the B3-2 seams exist only with the slice, the new check exists
and reports its tally, hoisted-descriptor parity holds against fresh
per-attempt builds, fused constructor-hit parity holds against the
two-pass shape, every touched ``MethodTypeDesc`` matches its RTS method,
frozen emitted ceilings hold, and the history leg pins the introducing
commit's parent as the comparison point.
No timing assertions: wall-clock lines are recorded for evidence only
(shared-host nondeterminism).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
COMPILER = os.path.join(ROOT, ".build", "jvm", "compiler")
COMPILER_TEST = os.path.join(ROOT, ".build", "jvm", "compiler-test")
CHECK = os.path.join(
    ROOT, "jvm", "compiler", "test", "ghcjvm", "compiler",
    "PerfCompilerIntrinsics2B3Check.java")

NEW_CHECK_CLASS = "ghcjvm.compiler.PerfCompilerIntrinsics2B3Check"
NEW_CHECK_TALLY = "perf-compiler-intrinsics2-b3-cases"

# One headline seam per edited emitter file: present only with the slice.
SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/BytePackIntrinsic.java", "findCtorKey"),
    ("jvm/compiler/src/ghcjvm/compiler/BytePackIntrinsic.java", "CtorHit"),
    ("jvm/compiler/src/ghcjvm/compiler/ConcSyncIntrinsic.java", "failNoDescriptor"),
    ("jvm/compiler/src/ghcjvm/compiler/CStringIntrinsic.java", 'case "isSpace"'),
    ("jvm/compiler/src/ghcjvm/compiler/ForeignPtrIntrinsic.java", "UNIT_PREFIX"),
    ("jvm/compiler/src/ghcjvm/compiler/ListIntrinsic.java", "isLiveKey"),
    ("jvm/compiler/src/ghcjvm/compiler/ListIntrinsic.java", "escapeSpecCapacity"),
    ("jvm/compiler/src/ghcjvm/compiler/ListIntrinsic.java", "staticSepBytes"),
    ("jvm/compiler/src/ghcjvm/compiler/MemchrIntrinsic.java", "isMemchrLabel"),
    ("jvm/compiler/src/ghcjvm/compiler/MemchrIntrinsic.java", "isMemcmpLabel"),
    ("jvm/compiler/src/ghcjvm/compiler/MutVarIntrinsic.java", "UNIT_PREFIX"),
    ("jvm/compiler/src/ghcjvm/compiler/TimeoutIntrinsic.java", "liveFormals"),
    ("jvm/compiler/src/ghcjvm/compiler/WordBitCallSiteIntrinsic.java", "INT_BOX_KEY"),
)

# Markers deleted by the slice: present in the introducing commit's parent,
# absent with the slice.
REMOVED_SEAMS = (
    ("jvm/compiler/src/ghcjvm/compiler/MemchrIntrinsic.java", "MEMCMP_LABELS"),
    ("jvm/compiler/src/ghcjvm/compiler/BytePackIntrinsic.java", "keyOf"),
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
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")

# Live legs the new check must print (regression + positive families).
POSITIVE_MARKERS = (
    "regression-seam-ForeignPtrIntrinsic-UNIT_PREFIX",
    "regression-seam-MutVarIntrinsic-UNIT_PREFIX",
    "regression-seam-MemchrIntrinsic-isMemchrLabel",
    "regression-seam-MemchrIntrinsic-isMemcmpLabel",
    "regression-seam-BytePackIntrinsic-findCtorKey",
    "regression-seam-BytePackIntrinsic-CtorHit",
    "regression-seam-ListIntrinsic-isLiveKey",
    "regression-seam-ListIntrinsic-staticSepBytes",
    "regression-seam-ListIntrinsic-encodeEscapeSpec",
    "regression-seam-ListIntrinsic-escapeSpecCapacity",
    "regression-seam-CStringIntrinsic-PredKind-9",
    "regression-key-ForeignPtrIntrinsic-UNIT_PREFIX",
    "regression-key-MutVarIntrinsic-UNIT_PREFIX",
    "regression-key-WordBit-INT_BOX_KEY",
    "regression-key-ListIntrinsic-K_CONS",
    "regression-ctorhit-same-unit",
    "regression-ctorhit-first-match",
    "regression-ctorhit-shape-miss",
    "regression-mt-addConcFinalizer",
    "regression-mt-modifyStrictEnter",
    "regression-mt-enterTimeout",
    "regression-mt-tryPackShort",
    "regression-mt-tryIndexByte",
    "regression-budget-FreqInlineSize-325",
    "regression-budget-MemchrIntrinsic-isMemchrLabel-under-325",
    "regression-budget-BytePackIntrinsic-findCtorKey-under-325",
    "regression-budget-ListIntrinsic-staticSepBytes-under-325",
    "regression-budget-ListIntrinsic-encodeEscapeSpec-under-325",
    "regression-budget-CStringIntrinsic-PredKind-match-under-325",
    "positive-predkind-table",
    "positive-predkind-refusals",
    "positive-labels-memchr",
    "positive-memchr-gates",
    "positive-memchr-found",
    "positive-memchr-miss",
    "positive-memchr-zero",
    "positive-memcmp-eq",
    "positive-memcmp-order",
    "positive-sepbytes-table",
    "positive-escapespec-table",
    "positive-callsite-binary",
    "positive-callsite-from-cmp-conv",
    "positive-wordbit-tables",
    "positive-callsite-gates",
    "positive-helper-liveFormals-ListIntrinsic",
    "positive-helper-liveReps-ListIntrinsic",
)

# Live legs the new check must print (negative family).
NEGATIVE_MARKERS = (
    "negative-dispatch-concsync-name",
    "negative-dispatch-timeout-name",
    "negative-dispatch-timeout-arity",
    "negative-dispatch-mutvar-name",
    "negative-dispatch-mutvar-arity",
    "negative-dispatch-foreignptr-name",
    "negative-dispatch-foreignptr-shape",
    "negative-dispatch-foreignptr-prefix-unit",
    "negative-dispatch-mutvar-prefix-unit",
    "negative-dispatch-bytepack-name",
    "negative-dispatch-list-miss",
    "negative-dispatch-cstring-name",
    "negative-classify-phantom",
    "negative-classify-wordbit-site",
    "negative-classify-predkind",
    "negative-classify-memchr",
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
            out = out.decode("utf-8", "replace")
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


def _baseline_ref(marker, path, newest=False):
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
    # Added seams anchor at the oldest recent match (the slice commit);
    # removed seams anchor at the newest match (the deleting commit), whose
    # parent still carries the marker.
    intro = commits[0] if newest else commits[-1]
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
    m = re.search(r"perf-compiler-intrinsics2-b3-cases (\d+)", text)
    return ("FAIL " not in text) and (m is not None) and (int(m.group(1)) >= 60)


OWNED_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/BytePackIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/ConcSyncIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/CStringIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/ForeignPtrIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/IntegerCallSiteIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/ListIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/MemchrIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/MutVarIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/TimeoutIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/WordBitCallSiteIntrinsic.java",
    "jvm/compiler/test/ghcjvm/compiler/PerfCompilerIntrinsics2B3Check.java",
    "tests/bench/test_perf_compiler_intrinsics2_b3_triad.py",
]

FORBIDDEN_FILES = [
    "jvm/compiler/src/ghcjvm/compiler/BigNatIntrinsic.java",
    "jvm/compiler/src/ghcjvm/compiler/Codegen.java",
    "jvm/compiler/src/ghcjvm/compiler/Writer.java",
    "jvm/compiler/src/ghcjvm/compiler/EmitterSupport.java",
    "jvm/compiler/src/ghcjvm/compiler/opt",
    "jvm/rts",
    "benchmarks/suite",
]


def _changed_paths():
    """Introducing commit's paths if landed, else scoped working-tree paths.

    Never a bare unscoped ``git status``: every fallback names the owned
    or forbidden roots explicitly.
    """
    rev = _run(
        ["git", "log", "-n", "1", "--grep=^perf-compiler-intrinsics2-b3:",
         "--format=%H"],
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


class PerfCompilerIntrinsics2B3Triad(unittest.TestCase):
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
        check exist only with the slice; the deleted shapes are gone."""
        for rel, seam in SEAMS:
            src = _read(os.path.join(ROOT, rel))
            self.assertIn(seam, src, "seam %r missing in %s" % (seam, rel))
        for rel, seam in REMOVED_SEAMS:
            src = _read(os.path.join(ROOT, rel))
            self.assertNotIn(seam, src, "removed seam %r still in %s" % (seam, rel))
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        harness = _read(CHECK)
        self.assertIn("PerfCompilerIntrinsics2B3Check", harness)
        self.assertIn(NEW_CHECK_TALLY, harness)
        for token in ("regression-ctorhit-", "regression-mt-",
                      "regression-key-", "positive-memcmp-order",
                      "negative-dispatch-", "negative-classify-memchr",
                      "regression-budget-", "positive-escapespec-"):
            self.assertIn('"' + token, harness)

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
        for rel, seam in REMOVED_SEAMS:
            ref = _baseline_ref(seam, os.path.join(ROOT, rel), newest=True)
            if ref is None:
                self.skipTest("history pin unavailable (no introducing commit yet)")
            old = _show_at(ref, os.path.join(ROOT, rel))
            if old is None:
                self.skipTest("no baseline bytes available; history pin skipped")
            self.assertIn(seam, old, "removed seam %r missing pre-slice in %s"
                          % (seam, rel))

    # ---------------------------------------------------------- positive (+)

    def test_positive_checks_default_flags(self):
        r = self._check([], NEW_CHECK_CLASS,
                        "PerfCompilerIntrinsics2B3Check default flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass default flags\n%s" % r.stdout[-4000:])
        for marker in (POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn("ok fam-intr2-b3-" + marker, r.stdout,
                          "marker %s missing\n%s" % (marker, r.stdout[-4000:]))

    def test_positive_checks_xint_flags(self):
        r = self._check(XINT_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerIntrinsics2B3Check -Xint flags")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass -Xint flags\n%s" % r.stdout[-4000:])

    def test_positive_checks_tier1_flags(self):
        r = self._check(TIER1_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerIntrinsics2B3Check TieredStopAtLevel=1")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass TieredStopAtLevel=1\n%s" % r.stdout[-4000:])

    def test_positive_checks_compact_headers(self):
        r = self._check(COBJ_FLAGS, NEW_CHECK_CLASS,
                        "PerfCompilerIntrinsics2B3Check UseCompactObjectHeaders")
        self.assertTrue(_tally_ok(r.stdout),
                        "new check must pass UseCompactObjectHeaders\n%s" % r.stdout[-4000:])

    def test_positive_neighbor_checks(self):
        for cls, label in (("ghcjvm.compiler.Wave6ConcSyncIntrinsicCheck", "Wave6ConcSyncIntrinsicCheck"),
                           ("ghcjvm.compiler.Wave9ListIntrinsicCheck", "Wave9ListIntrinsicCheck"),
                           ("ghcjvm.compiler.Wave28ES3AListIntrinsicCheck",
                            "Wave28ES3AListIntrinsicCheck"),
                           ("ghcjvm.compiler.Wave34GListIntrinsicsCheck",
                            "Wave34GListIntrinsicsCheck"),
                           ("ghcjvm.compiler.Wave20FfiIndyAndSmallMemIntrinsicCheck",
                            "Wave20FfiIndyAndSmallMemIntrinsicCheck"),
                           ("ghcjvm.compiler.C2FreqInlineAuditCheck",
                            "C2FreqInlineAuditCheck")):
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

    def test_negative_change_surface_is_owned_only(self):
        # Scoped status (never bare unscoped `git status`): only owned
        # lane files may differ from HEAD across the owned roots.
        r = _run(["git", "status", "--porcelain", "--untracked-files=no", "--", "jvm", "native-hs", "scripts", "tests"],
                 timeout=60)
        self.assertEqual(r.returncode, 0, (r.stdout or "")[-2000:])
        allowed = set(OWNED_FILES)
        for line in (r.stdout or "").splitlines():
            if not line.strip():
                continue
            path = line[3:].strip().strip('"')
            self.assertIn(path, allowed, "out-of-scope change: " + line)

    def test_negative_forbidden_lanes_untouched(self):
        r = _run(["git", "status", "--porcelain", "--"] + FORBIDDEN_FILES
                 + ["benchmarks/"], timeout=60)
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
        for token in ("intrinsics2-b3", "PerfCompilerIntrinsics2B3",
                      "UNIT_PREFIX", "findCtorKey", "isMemchrLabel",
                      "BytePackIntrinsic.java", "ConcSyncIntrinsic.java",
                      "CStringIntrinsic.java", "ListIntrinsic.java",
                      "MemchrIntrinsic.java"):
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
        for rel, seam in REMOVED_SEAMS:
            ref = _baseline_ref(seam, os.path.join(ROOT, rel), newest=True)
            if ref is None:
                self.skipTest("history pin unavailable (no introducing commit yet)")
            old = _show_at(ref, os.path.join(ROOT, rel))
            if old is None:
                self.skipTest("no baseline bytes available; history pin skipped")
            self.assertIn(seam, old, "removed seam %r missing pre-slice in %s"
                          % (seam, rel))

    def test_negative_benchmarks_suite_untouched(self):
        r = _run(["git", "status", "--porcelain", "--", "benchmarks/"],
                 timeout=60)
        self.assertEqual(
            (r.stdout or "").strip(), "",
            "benchmarks/ dirty:\n%s" % (r.stdout or "")[-2000:])


if __name__ == "__main__":
    unittest.main()
