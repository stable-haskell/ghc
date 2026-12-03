# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-pixel
cross-facet cluster-adapter drain batch4 (``temurin-jar``, ``graal-jar``,
``ghc-ng-ncg``, ``ghc-ng-llvm``).

Cluster: after batch3 (pretty-printing width value flag), the remaining
highest-impact harness refusal on live upstream demand/arity ``compile``
rows is one whole valid GHC sibling family: the late-demand/call-arity
optimizer pass toggles ``-flate-dmd-anal`` / ``-fno-call-arity``
(ordinary ``flagSpec`` entries in pinned ``Session.hs``) and the two
oracle-compared demand dumps they feed, ``-ddump-exitify`` /
``-ddump-dmdanal`` (ordinary ``make_ord_flag`` dumps). Seven live
upstream ``should_compile`` goldens carry them -- ``dmdanal``
``T18894`` / ``T18894b`` / ``T20510`` / ``T20817`` / ``T21150`` and
``cpranal`` ``T18401`` / ``T18824`` (three of them beside
``-dppr-cols``) -- and every one of them refused with
``unsupported compiler flag ...`` before this fix.

Fix: forward the two dumps via ``_UNBOUNDED_DUMP_FLAGS`` and the two
optimizer spellings via the new ``_OPTIMIZER_TOGGLES`` tuple (exact
spellings only, never a per-test list; see Note [Adapter demand/arity
optimizer toggles]). The pinned real-GHC frontend implements every
one identically to stock, and the goldens compare dump output on
stderr, so forwarding preserves golden semantics exactly like the
riding ``-ddump-simpl`` lane. Pure pipeline: no codegen, no execution
model, no package surface. Variant-agnostic (no per-test, per-suite,
or per-facet branching): the same argv path serves ``temurin-jar``,
``graal-jar``, ``ghc-ng-ncg``, and ``ghc-ng-llvm``.

Regression legs: the exact failing-first harness argv shapes (every
live row, link profile) forward after the fix while the resolved
pre-change git source refuses them (``AdapterError``); neither witness
test name nor suite literal appears in the adapter; the four
spellings ride via the two shared tuples; the pinned upstream
sources exist.

Positive (+) legs: every drained spelling rides in every profile
(``-c``, ``--make`` link, ``--make`` no-link, plain link), repeats,
combines with every previously-forwarded shape, and a pinned-tree
sweep proves all seven single-family rows forward.

Negative (-) legs: unevidenced reverse polarities
(``-fno-late-dmd-anal``, ``-fcall-arity``), near-miss and
``=``-payload spellings, the deprecated demand-dump aliases
(``-ddump-stranal``, ``-ddump-str-signatures``), the sibling
still-unevidenced optimizer/dump singletons (``-fspec-constr``,
``-fstrictness``, ``-fworker-wrapper``, ``-fexitification``,
``-fno-exitification``, ``-flate-specialise``,
``-ddump-worker-wrapper``, ``-ddump-dmd-signatures``,
``-ddump-cpr-signatures``, ``-ddump-spec-constr``, ``-ddump-cse``,
``-ddump-stg-from-core``) and the execution-model and package
surfaces refuse.

Execution note: all legs are in-process adapter calls plus
pinned-source reads and local ``git show`` history reads
(milliseconds); no compiler, JVM, or leased execution runs here. A
live ``run_upstream_runtests.py --use-test-mk --target temurin-jar
--only <tests>`` reproduction needs an installed ``TEST_HC``
compiler, which this environment does not provide (the runner exits
``no compiler: pass --hc or set $TEST_HC``); the exact harness argv
shapes it would pass are reproduced in-process instead, exactly like
batches 1-3. History legs skip gracefully when ``.git`` is absent.
"""

import importlib.util as _ilu
import subprocess
import sys
import unittest
from pathlib import Path
from types import ModuleType

REPO = Path(__file__).resolve().parents[2]
ADAPTER_PATH = REPO / "scripts" / "ghc_testsuite_compiler_adapter.py"
PINNED = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")

# Exact ``-S`` pickaxe marker for :func:`_pre_change_commit`: the Note
# title this lane adds. It occurs in exactly one owned script, so the
# path-restricted query resolves the introducing commit.
ADAPTER_MARKER = "Adapter demand/arity optimizer toggles"

# (pixel test id, pinned source file, exact upstream harness argv
# shape after testlib shell splitting). One witness per live row,
# carrying every recorded flag in harness order.
FAILING_FIRST = (
    ("dmdanal-should_compile:T18894",
     "testsuite/tests/dmdanal/should_compile/T18894.hs",
     ["-o", "T18894", "T18894.hs", "-O0",
      "-ddump-dmdanal", "-dsuppress-uniques"]),
    ("dmdanal-should_compile:T18894b",
     "testsuite/tests/dmdanal/should_compile/T18894b.hs",
     ["-o", "T18894b", "T18894b.hs", "-O0",
      "-ddump-dmdanal", "-dsuppress-uniques",
      "-fno-call-arity", "-dppr-cols=200"]),
    ("dmdanal-should_compile:T20510",
     "testsuite/tests/dmdanal/should_compile/T20510.hs",
     ["-o", "T20510", "T20510.hs", "-O0",
      "-dsuppress-uniques", "-ddump-exitify"]),
    ("dmdanal-should_compile:T20817",
     "testsuite/tests/dmdanal/should_compile/T20817.hs",
     ["-o", "T20817", "T20817.hs", "-O0",
      "-dsuppress-uniques", "-ddump-dmdanal"]),
    ("dmdanal-should_compile:T21150",
     "testsuite/tests/dmdanal/should_compile/T21150.hs",
     ["-o", "T21150", "T21150.hs", "-O0",
      "-dsuppress-uniques", "-ddump-exitify"]),
    ("cpranal-should_compile:T18401",
     "testsuite/tests/cpranal/should_compile/T18401.hs",
     ["-o", "T18401", "T18401.hs", "-O0",
      "-ddump-simpl", "-dsuppress-idinfo",
      "-dppr-cols=9999", "-flate-dmd-anal"]),
    ("cpranal-should_compile:T18824",
     "testsuite/tests/cpranal/should_compile/T18824.hs",
     ["-o", "T18824", "T18824.hs", "-O0",
      "-ddump-exitify", "-dppr-cols=1000", "-dsuppress-uniques"]),
)

# The four drained spellings: two demand dumps plus two optimizer
# pass toggles.
DRAINED_FLAGS = ("-ddump-exitify", "-ddump-dmdanal",
                 "-flate-dmd-anal", "-fno-call-arity")


def _load_current(path, name):
    spec = _ilu.spec_from_file_location(name, str(path))
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


def _has_git():
    """True only when this checkout carries git metadata to query."""
    return (REPO / ".git").exists()


def _pre_change_commit(marker, relpath):
    """Resolve the parent commit before the Note/marker.

    ``git log --reverse --format=%P -S <marker>`` (no ``-n 1``) lists
    the parent hashes of every commit touching the marker, earliest
    first; the first line's first parent is the pre-change source.
    Falls back to ``HEAD`` when uncommitted (the marker is absent
    from history, so ``HEAD`` is pre-change). Never bare ``HEAD:``
    once committed: the query resolves the true parent then. Callers
    skip when :func:`_has_git` is false, so this never runs git
    without metadata.
    """
    try:
        proc = subprocess.run(
            ["git", "log", "--reverse", "--format=%P",
             "-S", marker, "--", relpath],
            capture_output=True, text=True, cwd=str(REPO), timeout=60)
    except (OSError, subprocess.SubprocessError):
        return "HEAD"
    if proc.returncode != 0:
        return "HEAD"
    lines = [ln.strip() for ln in proc.stdout.splitlines() if ln.strip()]
    if not lines:
        return "HEAD"
    parents = lines[0].split()
    return parents[0] if parents else "HEAD"


def _source_at(commit, relpath, name):
    proc = subprocess.run(
        ["git", "show", "%s:%s" % (commit, relpath)],
        capture_output=True, text=True, cwd=str(REPO), timeout=60)
    assert proc.returncode == 0, "git show failed: %s" % proc.stderr[:200]
    mod = ModuleType(name)
    mod.__dict__["__file__"] = str(REPO / relpath)
    mod.__dict__["__name__"] = name
    sys.modules[name] = mod
    exec(compile(proc.stdout, relpath, "exec"), mod.__dict__)
    return mod


def _require_git(testcase):
    if not _has_git():
        testcase.skipTest(".git absent: history check skipped")


class ClusterDrainRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first shapes forward; history refused."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b4_adapter")

    def test_regression_witness_argvs_forward(self):
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)

    def test_regression_pre_change_adapter_refused(self):
        _require_git(self)
        commit = _pre_change_commit(
            ADAPTER_MARKER, "scripts/ghc_testsuite_compiler_adapter.py")
        old = _source_at(commit, "scripts/ghc_testsuite_compiler_adapter.py",
                         "cluster_b4_adapter_old")
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid, commit=commit):
                with self.assertRaises(old.AdapterError):
                    old.compile_arguments(list(argv))

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is two shared spelling tuples, never
        # per-test branching -- every witness test id occurs only in
        # evidence comments (the file's established convention, e.g.
        # ``T17270b`` / ``T10267`` in ``_DIAGNOSTIC_TOGGLES``), never
        # in executable code, and every drained spelling rides via
        # exactly one of the two shared tuples.
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        for token in ("T18894b", "T18894", "T20510", "T20817", "T21150",
                      "T18401", "T18824"):
            with self.subTest(token=token):
                hits = [ln for ln in text.splitlines() if token in ln]
                self.assertTrue(hits, "evidence comment missing: %s" % token)
                for line in hits:
                    self.assertTrue(line.strip().startswith("#"),
                                    "code branches on test id: %r" % line)
        dumps = self.adapter._UNBOUNDED_DUMP_FLAGS
        opts = self.adapter._OPTIMIZER_TOGGLES
        for flag in DRAINED_FLAGS:
            with self.subTest(flag=flag):
                home = (dumps if flag.startswith("-ddump-") else opts)
                self.assertIn(flag, home, "shared tuple missing flag")
                other = (opts if flag.startswith("-ddump-") else dumps)
                self.assertNotIn(flag, other, "flag in both tuples")

    def test_regression_pinned_sources_exist(self):
        # Every witness is a real upstream row: the .hs source exists
        # and the all.T declaration carries the recorded flags.
        if not PINNED.is_dir():
            self.skipTest("pinned GHC source absent")
        session = PINNED / "compiler/GHC/Driver/Session.hs"
        self.assertTrue(session.is_file(), "pinned Session.hs missing")
        sess_text = session.read_text(encoding="utf-8")
        for entry in ('"ddump-exitify"', '"ddump-dmdanal"',
                      '"late-dmd-anal"', '"call-arity"'):
            self.assertIn(entry, sess_text,
                          "pinned flag entry missing: %s" % entry)
        for pid, relsrc, argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                src = PINNED / relsrc
                self.assertTrue(src.is_file(),
                                "pinned source missing: %s" % relsrc)
                suite = relsrc.split("testsuite/tests/")[1]
                allt = PINNED / "testsuite/tests" / suite.rsplit("/", 1)[0] \
                    / "all.T"
                tname = pid.split(":")[1]
                hits = [ln for ln in allt.read_text(encoding="utf-8")
                        .splitlines()
                        if ln.startswith("test('%s'" % tname)]
                self.assertEqual(len(hits), 1, "all.T row missing: %s" % pid)
                for flag in argv:
                    if flag in ("-o", "-O0") or not flag.startswith("-"):
                        continue
                    if flag in ("T18894.hs", "T18894b.hs", "T20510.hs",
                                "T20817.hs", "T21150.hs", "T18401.hs",
                                "T18824.hs"):
                        continue
                    if flag.startswith("-dppr-cols"):
                        payload = flag.split("=", 1)[1]
                    else:
                        payload = flag
                    self.assertIn(payload, hits[0],
                                  "flag missing in all.T row: %s" % flag)

    def test_regression_variant_routing_untouched(self):
        # The fix adds no per-facet branching: wrapper routing and the
        # variant registry are exactly the established six plus legacy.
        self.assertEqual(
            self.adapter.HARNESS_VARIANTS,
            self.adapter.JAR_BACKEND_VARIANTS
            | self.adapter.NATIVE_BACKEND_VARIANTS)
        for variant in ("temurin-jar", "graal-jar", "ghc-ng-ncg",
                        "ghc-ng-llvm", "temurin-ncg", "temurin-llvm"):
            self.assertIn(variant, self.adapter.HARNESS_VARIANTS)
        for variant, wrapped in (("", True), ("temurin-jar", True),
                                 ("graal-jar", True), ("ghc-ng-ncg", False),
                                 ("ghc-ng-llvm", False), ("temurin-ncg", False),
                                 ("temurin-llvm", False)):
            self.assertEqual(
                self.adapter.needs_target_wrapper_for_variant(variant),
                wrapped, "routing changed for %r" % variant)


class ClusterDrainPositiveTest(unittest.TestCase):
    """Positive (+): the general repaired lane."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b4_adapter_pos")

    def test_positive_every_flag_rides_every_profile(self):
        # Every drained spelling rides in -c, --make link, --make
        # no-link, and plain-link profiles alike ('--make' itself is
        # consumed, never forwarded).
        for flag in DRAINED_FLAGS:
            with self.subTest(flag=flag):
                self.assertEqual(self.adapter.compile_arguments(
                    ["-c", "M.hs", "-O0", flag, "-dsuppress-uniques"]),
                    ["-c", "M.hs", "-O0", flag, "-dsuppress-uniques"])
                self.assertEqual(self.adapter.compile_arguments(
                    ["--make", "-o", "prog", "M", "-O0", flag]),
                    ["-o", "prog", "M", "-O0", flag])
                self.assertEqual(self.adapter.compile_arguments(
                    ["--make", "M", "-O0", flag]),
                    ["M", "-O0", flag])
                self.assertEqual(self.adapter.compile_arguments(
                    ["-o", "prog", "M.hs", "-O0", flag]),
                    ["-o", "prog", "M.hs", "-O0", flag])

    def test_positive_repeats_and_combos_ride(self):
        argv = ["--make", "-o", "prog", "M", "-O",
                "-v1", "-dcore-lint", "-dsuppress-uniques",
                "-dsuppress-idinfo", "-ddump-simpl", "-ddump-prep",
                "-ddump-exitify", "-ddump-dmdanal",
                "-flate-dmd-anal", "-fno-call-arity",
                "-dppr-cols=200",
                "-fdefer-type-errors",
                "-XTemplateHaskell", "-package", "template-haskell",
                "-unit", "@u", "-main-is", "M.m",
                "-this-unit-id=foo",
                "-ddump-exitify", "-flate-dmd-anal"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])

    def test_positive_pinned_cluster_sweep_forwards(self):
        # Every upstream row carrying a drained spelling forwards
        # after the fix (parsed from the pinned tree exactly like the
        # harness sees them after testlib shell splitting).
        if not PINNED.is_dir():
            self.skipTest("pinned GHC source absent")
        import ast as _ast
        import shlex as _shlex
        count = 0
        for allt in sorted((PINNED / "testsuite" / "tests").rglob("all.T")):
            try:
                tree = _ast.parse(allt.read_text(encoding="utf-8"))
            except (OSError, SyntaxError):
                continue
            for node in _ast.walk(tree):
                if not isinstance(node, _ast.Call):
                    continue
                func = node.func
                name = func.attr if isinstance(func, _ast.Attribute) \
                    else getattr(func, "id", "")
                if name != "test" or len(node.args) < 2:
                    continue
                try:
                    tname = _ast.literal_eval(node.args[0])
                except (ValueError, SyntaxError):
                    continue
                flaglists = []
                for arg in list(node.args[2:]) + [kw.value
                                                  for kw in node.keywords]:
                    if isinstance(arg, _ast.List):
                        try:
                            vals = _ast.literal_eval(arg)
                        except (ValueError, SyntaxError):
                            continue
                        if isinstance(vals, list) and all(
                                isinstance(x, str) for x in vals):
                            flaglists.append(vals)
                flat = [tok for fl in flaglists for s in fl
                        for tok in _shlex.split(s)]
                if not any(t in DRAINED_FLAGS for t in flat):
                    continue
                dash = [t for t in flat if t.startswith("-")]
                argv = ["--make", "-o", str(tname), str(tname) + ".hs",
                        "-O0"] + dash
                try:
                    self.adapter.compile_arguments(argv)
                except self.adapter.AdapterError as err:
                    self.fail("cluster row still refused: %s (%s)"
                              % (tname, err))
                count += 1
        self.assertGreaterEqual(count, 7, "cluster sweep too small")


class ClusterDrainNegativeTest(unittest.TestCase):
    """Negative (-): fail-closed shapes stay closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b4_adapter_neg")

    def test_negative_reverse_polarities_refuse(self):
        # Exact spellings only: the unevidenced reverse polarities of
        # both optimizer toggles and both dumps refuse -- no polarity
        # escape beside the four drained spellings.
        for argv in (["-o", "p", "M.hs", "-fno-late-dmd-anal"],
                     ["-o", "p", "M.hs", "-fcall-arity"],
                     ["-o", "p", "M.hs", "-dno-dump-exitify"],
                     ["-o", "p", "M.hs", "-dno-dump-dmdanal"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_payload_and_near_miss_spellings_refuse(self):
        # Neither optimizer toggle nor demand dump takes a payload,
        # and near-miss prefixes/suffixes/case never ride.
        for argv in (["-o", "p", "M.hs", "-flate-dmd-anal=1"],
                     ["-o", "p", "M.hs", "-fno-call-arity=x"],
                     ["-o", "p", "M.hs", "-ddump-exitify=1"],
                     ["-o", "p", "M.hs", "-ddump-dmdanal=yes"],
                     ["-o", "p", "M.hs", "-flate-dmd"],
                     ["-o", "p", "M.hs", "-flate-dmd-analyze"],
                     ["-o", "p", "M.hs", "-flate-dmd-anals"],
                     ["-o", "p", "M.hs", "-fno-call-arit"],
                     ["-o", "p", "M.hs", "-fno-call-arity2"],
                     ["-o", "p", "M.hs", "-fcall-arity-off"],
                     ["-o", "p", "M.hs", "-ddump-exiti"],
                     ["-o", "p", "M.hs", "-ddump-exitifyy"],
                     ["-o", "p", "M.hs", "-ddump-dmdana"],
                     ["-o", "p", "M.hs", "-ddump-dmdanall"],
                     ["-o", "p", "M.hs", "-ddump-DMDANAL"],
                     ["-o", "p", "M.hs", "-ddump-stranal"],
                     ["-o", "p", "M.hs", "-ddump-str-signatures"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_neighbor_families_stay_closed(self):
        # No optimizer/dump namespace escape opens beside the four
        # drained spellings: sibling pass toggles, sibling
        # still-unevidenced dumps, execution-model flags, and the
        # package surface still refuse. ``-fno-exitification`` is a
        # real live row (``simplCore:T14152a``) reserved for a future
        # batch, like the worker-wrapper/dmd-signature singletons.
        # The batch6 simplifier spelling ``-fno-full-laziness`` is
        # intentionally absent: it forwards since batch6 and is
        # covered by ``test_pixel_cluster_drain_batch6_triad.py``.
        # The three batch7 SpecConstr/worker-wrapper spellings
        # (``-fspec-constr``, ``-fworker-wrapper-cbv``,
        # ``-fno-worker-wrapper``) are intentionally absent too: they
        # forward since batch7 and are covered by
        # ``test_pixel_cluster_drain_batch7_triad.py``.
        for argv in (["-o", "p", "M.hs", "-fstrictness"],
                     ["-o", "p", "M.hs", "-fworker-wrapper"],
                     ["-o", "p", "M.hs", "-fexitification"],
                     ["-o", "p", "M.hs", "-fno-exitification"],
                     ["-o", "p", "M.hs", "-flate-specialise"],
                     ["-o", "p", "M.hs", "-ddump-worker-wrapper"],
                     ["-o", "p", "M.hs", "-ddump-dmd-signatures"],
                     ["-o", "p", "M.hs", "-ddump-cpr-signatures"],
                     ["-o", "p", "M.hs", "-ddump-spec-constr"],
                     ["-o", "p", "M.hs", "-ddump-cse"],
                     ["-o", "p", "M.hs", "-ddump-stg-from-core"],
                     ["-o", "p", "M.hs", "-ddump-call-arity"],
                     ["-o", "p", "M.hs", "-prof"],
                     ["-o", "p", "M.hs", "-threaded"],
                     ["-o", "p", "M.hs", "-package", "ghc"],
                     ["-o", "p", "M.hs", "--backpack"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
