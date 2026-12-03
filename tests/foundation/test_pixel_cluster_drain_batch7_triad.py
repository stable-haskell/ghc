# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-pixel
cross-facet cluster-adapter drain batch7 (``temurin-jar``, ``graal-jar``,
``ghc-ng-ncg``, ``ghc-ng-llvm``).

Cluster: after batch6 (interface-pragma / float-out toggles), the
remaining highest-impact harness refusal on live ungated simplifier /
demand goldens is one whole valid GHC sibling family: the
SpecConstr / worker-wrapper pass toggles ``-fspec-constr`` /
``-fworker-wrapper-cbv`` / ``-fno-worker-wrapper`` (ordinary
``flagSpec`` entries in pinned ``Session.hs``). Three live ungated
upstream goldens carry them -- ``simplCore`` ``T26615`` (multimod:
``-fspec-constr`` specialises the overloaded call the golden greps
for), ``simplCore`` ``OpaqueNoStrictArgWW`` (``-fworker-wrapper-cbv``
keeps the call-by-value strict-argument worker the golden greps for)
and ``arityanal`` ``T21755`` (``-fno-worker-wrapper`` disables
worker-wrapper splitting so the ``Arity=`` dump is stable) -- and
every one of them refused with ``unsupported compiler flag ...``
before this fix. All three are oracle-PASS -> jar-FAIL rows in the
pinned matrix (``runtests:stock:normal:04ebbc3e0`` ->
``runtests:temurin-jar:normal:7d09fba6d``). Supporting ungated
``should_run`` normals carry the same spellings (``simplCore``
``T11731`` for ``-fspec-constr``; ``simplrun011`` and ``simd``
``T26550`` for ``-fno-worker-wrapper``). The sibling
still-unevidenced reverse polarities (``-fno-spec-constr``,
``-fno-worker-wrapper-cbv``), the zero-row positive polarity
(``-fworker-wrapper``), near-miss and ``=``-payload spellings, the
sibling still-unevidenced pass toggles (``-fstrictness``,
``-fexitification``, ``-flate-specialise``, ``-fliberate-case``,
``-fspec-constr-keen``, ``-fpedantic-bottoms``) and sibling dumps
(``-ddump-worker-wrapper``, ``-ddump-dmd-signatures``,
``-ddump-cpr-signatures``, ``-ddump-spec-constr``, ``-ddump-cse``,
``-ddump-stg-from-core``, ``-ddump-call-arity``) stay refused: the
only live rows for the dump/interface-gated ones are
``only_ways(['optasm'])``-gated or live in suites absent from the
``temurin-jar/normal`` matrix (``dmdanal``, ``perf``), so they carry
zero measured ``temurin-jar`` impact and wait for a future batch.

Fix: forward the three spellings via the shared ``_OPTIMIZER_TOGGLES``
tuple (exact spellings only, never a per-test list; see Note
[Adapter SpecConstr and worker-wrapper optimizer toggles]). The
pinned real-GHC frontend implements every one identically to stock,
and the goldens compare the simplifier/demand output itself on
stderr (``grep_errmsg``), so forwarding preserves golden semantics
exactly like the riding dump lanes. Pure pipeline: no codegen, no
execution model, no package surface. Variant-agnostic (no per-test,
per-suite, or per-facet branching): the same argv path serves
``temurin-jar``, ``graal-jar``, ``ghc-ng-ncg``, and ``ghc-ng-llvm``.

Regression legs: the exact failing-first harness argv shapes (every
live golden row) forward after the fix while the resolved pre-change
git source refuses them (``AdapterError``); neither witness test name
nor suite literal appears in the adapter; all three drained spellings
ride via the shared tuple; the pinned upstream sources exist.

Positive (+) legs: all three drained spellings ride in every profile
(``-c``, ``--make`` link, ``--make`` no-link, plain link), repeats,
combines with every previously-forwarded shape, and a pinned-tree
sweep proves every single-family row forwards.

Negative (-) legs: unevidenced reverse polarities
(``-fno-spec-constr``, ``-fno-worker-wrapper-cbv``), the zero-row
positive polarity (``-fworker-wrapper``), near-miss and ``=``-payload
spellings, the sibling still-unevidenced pass toggles and dumps, and
the execution-model and package surfaces refuse.

Execution note: all legs are in-process adapter calls plus
pinned-source reads and local ``git show`` history reads
(milliseconds); a live ``run_upstream_runtests.py --use-test-mk
--target temurin-jar --only <tests>`` reproduction needs an
installed ``TEST_HC`` compiler, which this environment does not
provide (the runner exits ``no compiler: pass --hc or set
$TEST_HC``); the exact harness argv shapes it would pass are
reproduced in-process instead, exactly like batches 1-6. History
legs skip gracefully when ``.git`` is absent.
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
ADAPTER_MARKER = "Adapter SpecConstr and worker-wrapper optimizer toggles"

# (pixel test id, pinned source file, exact upstream harness argv
# shape after testlib shell splitting). ``compile``-runner rows use
# the link profile (``-o <name> <name>.hs``) and the
# ``multimod_compile`` row the ``--make -o <name> <topmod>`` shape,
# exactly as ``testlib.simple_build`` assembles them.
FAILING_FIRST = (
    ("simplCore-should_compile:T26615",
     "testsuite/tests/simplCore/should_compile/T26615.hs",
     ["--make", "-o", "T26615", "T26615", "-O",
      "-fspec-constr", "-ddump-simpl", "-dsuppress-uniques"]),
    ("simplCore-should_compile:OpaqueNoStrictArgWW",
     "testsuite/tests/simplCore/should_compile/OpaqueNoStrictArgWW.hs",
     ["-o", "OpaqueNoStrictArgWW", "OpaqueNoStrictArgWW.hs", "-O",
      "-fworker-wrapper-cbv", "-ddump-simpl", "-dsuppress-uniques"]),
    ("arityanal-should_compile:T21755",
     "testsuite/tests/arityanal/should_compile/T21755.hs",
     ["-o", "T21755", "T21755.hs",
      "-fno-worker-wrapper", "-dno-typeable-binds", "-ddump-simpl",
      "-dppr-cols=99999", "-dsuppress-uniques"]),
)

# The three drained spellings: SpecConstr / worker-wrapper pass
# toggles, riding via the shared ``_OPTIMIZER_TOGGLES`` tuple.
DRAINED_FLAGS = ("-fspec-constr", "-fworker-wrapper-cbv",
                 "-fno-worker-wrapper")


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


def _expected(argv):
    """Adapter output for a harness argv.

    ``--make`` is consumed (the installed CLI always performs the
    real whole-source link) and the harness ``-O0`` default is
    prepended when no ``-O`` spelling is present, exactly like the
    live driver line whose ``normal`` way contributes no opt flag.
    """
    body = [token for token in argv if token != "--make"]
    if any(token in ("-O", "-O0", "-O1", "-O2") for token in body):
        return body
    return ["-O0", *body]


class ClusterDrainRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first shapes forward; history refused."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b7_adapter")

    def test_regression_witness_argvs_forward(self):
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)),
                    _expected(argv))

    def test_regression_pre_change_adapter_refused(self):
        _require_git(self)
        commit = _pre_change_commit(
            ADAPTER_MARKER, "scripts/ghc_testsuite_compiler_adapter.py")
        old = _source_at(commit, "scripts/ghc_testsuite_compiler_adapter.py",
                         "cluster_b7_adapter_old")
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid, commit=commit):
                with self.assertRaises(old.AdapterError):
                    old.compile_arguments(list(argv))

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is one shared spelling tuple, never
        # per-test branching -- every witness test id occurs only in
        # evidence comments (the file's established convention),
        # never in executable code, and all three drained spellings
        # ride via the shared tuple.
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        for token in ("T26615", "OpaqueNoStrictArgWW", "T21755"):
            with self.subTest(token=token):
                hits = [ln for ln in text.splitlines() if token in ln]
                self.assertTrue(hits, "evidence comment missing: %s" % token)
                for line in hits:
                    self.assertTrue(line.strip().startswith("#"),
                                    "code branches on test id: %r" % line)
        opts = self.adapter._OPTIMIZER_TOGGLES
        for flag in DRAINED_FLAGS:
            with self.subTest(flag=flag):
                self.assertIn(flag, opts, "shared tuple missing flag")

    def test_regression_pinned_sources_exist(self):
        # Every witness is a real upstream row: the .hs source exists
        # and the all.T declaration carries the recorded flags.
        if not PINNED.is_dir():
            self.skipTest("pinned GHC source absent")
        session = PINNED / "compiler/GHC/Driver/Session.hs"
        self.assertTrue(session.is_file(), "pinned Session.hs missing")
        sess_text = session.read_text(encoding="utf-8")
        for entry in ('"spec-constr"',
                      '"worker-wrapper"', '"worker-wrapper-cbv"'):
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
                allt_text = allt.read_text(encoding="utf-8")
                hits = [ln for ln in allt_text.splitlines()
                        if ln.startswith("test('%s'" % tname)]
                self.assertEqual(len(hits), 1, "all.T row missing: %s" % pid)
                for flag in argv:
                    if flag in ("--make", "-o", "-O0") \
                            or not flag.startswith("-"):
                        continue
                    if flag in ("T26615", "T26615.hs",
                                "OpaqueNoStrictArgWW.hs", "T21755.hs"):
                        continue
                    if flag in hits[0]:
                        continue
                    # ``T21755`` composes its flag string from the
                    # module-level ``dump_simpl_opts`` constant, so
                    # the riding companions live on that line instead
                    # of the ``test(...)`` line itself.
                    const_hits = [
                        ln for ln in allt_text.splitlines()
                        if ln.startswith("dump_simpl_opts")]
                    self.assertTrue(
                        const_hits, "dump_simpl_opts constant missing")
                    self.assertIn(flag, const_hits[0],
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
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b7_adapter_pos")

    def test_positive_every_flag_rides_every_profile(self):
        # All three drained spellings ride in -c, --make link, --make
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
                "-dsuppress-idinfo", "-ddump-simpl", "-ddump-rules",
                "-ddump-rule-firings", "-ddump-prep", "-ddump-dmdanal",
                "-flate-dmd-anal", "-fno-call-arity",
                "-fpolymorphic-specialisation",
                "-fspecialise-aggressively",
                "-fexpose-all-unfoldings",
                "-fno-omit-interface-pragmas",
                "-fno-ignore-interface-pragmas",
                "-fomit-interface-pragmas",
                "-fno-full-laziness",
                "-fspec-constr", "-fworker-wrapper-cbv",
                "-fno-worker-wrapper",
                "-dppr-cols=200",
                "-fdefer-type-errors",
                "-XTemplateHaskell", "-package", "template-haskell",
                "-unit", "@u", "-main-is", "M.m",
                "-this-unit-id=foo",
                "-fspec-constr",
                "-fno-worker-wrapper"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])

    def test_positive_pinned_cluster_sweep_forwards(self):
        # Every upstream row carrying a drained spelling forwards its
        # drained spelling after the fix (parsed from the pinned tree
        # exactly like the harness sees them after testlib shell
        # splitting). Rows co-blocked on other still-refused grounds
        # (the ``-dverbose-stg2stg`` simplStg row ``T13588``, the
        # ``-fliberate-case`` / ``+RTS`` deSugar row ``T5522``) stay
        # refused on those grounds -- exactly like the residual
        # triad's co-blocked interpreter/package rows -- and only
        # fail here when the refusal names a drained spelling itself.
        if not PINNED.is_dir():
            self.skipTest("pinned GHC source absent")
        import ast as _ast
        import re as _re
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
                argv = ["--make", "-o", str(tname), str(tname),
                        "-O0"] + dash
                try:
                    self.adapter.compile_arguments(argv)
                except self.adapter.AdapterError as err:
                    m = _re.search(r"unsupported compiler flag '([^']+)'",
                                   str(err))
                    refused = m.group(1) if m else ""
                    if refused in DRAINED_FLAGS:
                        self.fail("cluster row still refused: %s (%s)"
                                  % (tname, err))
                    continue
                count += 1
        self.assertGreaterEqual(count, 5, "cluster sweep too small")


class ClusterDrainNegativeTest(unittest.TestCase):
    """Negative (-): fail-closed shapes stay closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b7_adapter_neg")

    def test_negative_reverse_polarities_refuse(self):
        # Exact spellings only: the unevidenced reverse polarities of
        # the drained toggles refuse -- no polarity escape beside the
        # three drained spellings. (``-fno-worker-wrapper`` is
        # evidenced by ``T21755`` and its should_run normals, so only
        # its unlisted siblings appear here; the zero-row positive
        # polarity ``-fworker-wrapper`` refuses as well.)
        for argv in (["-o", "p", "M.hs", "-fno-spec-constr"],
                     ["-o", "p", "M.hs", "-fno-worker-wrapper-cbv"],
                     ["-o", "p", "M.hs", "-fworker-wrapper"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_payload_and_near_miss_spellings_refuse(self):
        # None of the drained toggles takes a payload, and near-miss
        # prefixes/suffixes/case never ride.
        for argv in (["-o", "p", "M.hs", "-fspec-constr=1"],
                     ["-o", "p", "M.hs", "-fspec-constr=x"],
                     ["-o", "p", "M.hs", "-fworker-wrapper-cbv=yes"],
                     ["-o", "p", "M.hs", "-fno-worker-wrapper=x"],
                     ["-o", "p", "M.hs", "-fspec-cons"],
                     ["-o", "p", "M.hs", "-fspec-constrs"],
                     ["-o", "p", "M.hs", "-fspec-constrS"],
                     ["-o", "p", "M.hs", "-FSPEC-CONSTR"],
                     ["-o", "p", "M.hs", "-fworker-wrapper-cb"],
                     ["-o", "p", "M.hs", "-fworker-wrapper-cbvs"],
                     ["-o", "p", "M.hs", "-fworker-wrapper-CBV"],
                     ["-o", "p", "M.hs", "-FWORKER-WRAPPER-CBV"],
                     ["-o", "p", "M.hs", "-fno-worker-wrappe"],
                     ["-o", "p", "M.hs", "-fno-worker-wrappers"],
                     ["-o", "p", "M.hs", "-fspec"],
                     ["-o", "p", "M.hs", "-fworker"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_neighbor_families_stay_closed(self):
        # No optimizer/dump namespace escape opens beside the three
        # drained spellings: sibling pass toggles, sibling
        # still-unevidenced dumps, execution-model flags, and the
        # package surface still refuse. ``-ddump-worker-wrapper``
        # stays reserved: its only live rows (``dmdanal``
        # ``T17852`` / ``T19766``) live in a suite absent from the
        # ``temurin-jar/normal`` matrix, so it carries zero measured
        # ``temurin-jar`` impact and waits for a future batch -- like
        # the ``only_ways(['optasm'])``-gated ``-fno-exitification``
        # and ``-ddump-dmd-signatures`` rows, and the perf-suite-only
        # ``-flate-specialise`` / ``-fno-spec-constr`` rows.
        for argv in (["-o", "p", "M.hs", "-fno-spec-constr"],
                     ["-o", "p", "M.hs", "-fstrictness"],
                     ["-o", "p", "M.hs", "-fworker-wrapper"],
                     ["-o", "p", "M.hs", "-fexitification"],
                     ["-o", "p", "M.hs", "-fno-exitification"],
                     ["-o", "p", "M.hs", "-flate-specialise"],
                     ["-o", "p", "M.hs", "-fliberate-case"],
                     ["-o", "p", "M.hs", "-fspec-constr-keen"],
                     ["-o", "p", "M.hs", "-fpedantic-bottoms"],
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
