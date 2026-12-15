# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-pixel
cross-facet cluster-adapter drain batch6 (``temurin-jar``, ``graal-jar``,
``ghc-ng-ncg``, ``ghc-ng-llvm``).

Cluster: after batch5 (specialisation optimizer toggles), the remaining
highest-impact harness refusal on live upstream simplifier-pipeline
``should_compile`` / ``multimod_compile`` goldens is one whole valid
GHC sibling family: the interface-pragma / float-out simplifier pass
toggles ``-fexpose-all-unfoldings`` / ``-fno-omit-interface-pragmas`` /
``-fno-ignore-interface-pragmas`` / ``-fomit-interface-pragmas`` /
``-fno-full-laziness`` (ordinary ``flagSpec`` entries in pinned
``Session.hs``). Five live ungated upstream goldens carry them --
``simplCore`` ``T22112`` (expose-all-unfoldings beside the riding
dump/normalization spellings) / ``T22272`` (multimod: expose plus
both negative interface-pragma polarities) / ``T22347`` /
``T22347a`` (``-O`` / ``-O2`` full-laziness off) and ``driver``
``T22048`` (``only_ways(['normal'])``: omit-interface-pragmas beside
the riding ``-ddump-simpl``) -- and every one of them refused with
``unsupported compiler flag ...`` before this fix. (The batch5-
deferred ``-fspec-constr`` / ``-fworker-wrapper`` /
``-fno-exitification`` / ``-ddump-worker-wrapper`` /
``-ddump-dmd-signatures`` singletons stay refused: the only live
rows for the dump/interface-gated ones are ``only_ways``-gated or
carry zero ``temurin-jar`` impact, and ``-fspec-constr`` /
``-fworker-wrapper`` have no ungated ``simple_build`` row in the
``temurin-jar/normal`` regression population.)

Fix: forward the five spellings via the shared ``_OPTIMIZER_TOGGLES``
tuple (exact spellings only, never a per-test list; see Note
[Adapter interface-pragma and full-laziness optimizer toggles]). The
pinned real-GHC frontend implements every one identically to stock,
and the goldens compare the simplifier output itself on stderr
(``grep_errmsg``) or compile cleanly under ``normal``, so forwarding
preserves golden semantics exactly like the riding dump lanes. Pure
pipeline: no codegen, no execution model, no package surface.
Variant-agnostic (no per-test, per-suite, or per-facet branching):
the same argv path serves ``temurin-jar``, ``graal-jar``,
``ghc-ng-ncg``, and ``ghc-ng-llvm``.

Regression legs: the exact failing-first harness argv shapes (every
live row) forward after the fix while the resolved pre-change git
source refuses them (``AdapterError``); neither witness test name
nor suite literal appears in the adapter; all five drained spellings
ride via the shared tuple; the pinned upstream sources exist.

Positive (+) legs: all five drained spellings ride in every profile
(``-c``, ``--make`` link, ``--make`` no-link, plain link), repeats,
combines with every previously-forwarded shape, and a pinned-tree
sweep proves all single-family rows forward. Pinned-frontend
evidence also admits the two former reverse-polarity refusals
``-ffull-laziness`` (Pixel ``T23491a(normal)``: ``unsupported
compiler flag '-ffull-laziness'; not dropped or translated``) and
``-fignore-interface-pragmas`` (Pixel ``T22272(normal)`` production
door): both pinned ``flagSpec`` spellings now ride verbatim in every
profile beside their batch6 reverse polarities.

Negative (-) legs: the still-unevidenced reverse polarity
(``-fno-expose-all-unfoldings``), near-miss and ``=``-payload
spellings (including on the newly evidenced ``-ffull-laziness`` /
``-fignore-interface-pragmas``), the
sibling still-unevidenced optimizer/dump singletons
(``-fspec-constr``, ``-fstrictness``, ``-fworker-wrapper``,
``-fno-worker-wrapper``, ``-fexitification``,
``-fno-exitification``, ``-flate-specialise``,
``-ddump-worker-wrapper``, ``-ddump-dmd-signatures``,
``-ddump-cpr-signatures``, ``-ddump-spec-constr``, ``-ddump-cse``,
``-ddump-stg-from-core``, ``-ddump-call-arity``) and the
execution-model and package surfaces refuse.

Execution note: all legs are in-process adapter calls plus
pinned-source reads and local ``git show`` history reads
(milliseconds); a live ``run_upstream_runtests.py --use-test-mk
--target temurin-jar --only <tests>`` reproduction needs an
installed ``TEST_HC`` compiler, which this environment does not
provide (the runner exits ``no compiler: pass --hc or set
$TEST_HC``); the exact harness argv shapes it would pass are
reproduced in-process instead, exactly like batches 1-5. History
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
ADAPTER_MARKER = "Adapter interface-pragma and full-laziness optimizer toggles"

# (pixel test id, pinned source file, exact upstream harness argv
# shape after testlib shell splitting). ``compile``-runner rows use
# the link profile (``-o <name> <name>.hs``) and the
# ``multimod_compile`` row the ``--make -o <name> <topmod>`` shape,
# exactly as ``testlib.simple_build`` assembles them.
FAILING_FIRST = (
    ("simplCore-should_compile:T22112",
     "testsuite/tests/simplCore/should_compile/T22112.hs",
     ["-o", "T22112", "T22112.hs", "-O",
      "-dsuppress-uniques", "-dno-typeable-binds",
      "-fexpose-all-unfoldings", "-ddump-simpl"]),
    ("simplCore-should_compile:T22272",
     "testsuite/tests/simplCore/should_compile/T22272.hs",
     ["--make", "-o", "T22272", "T22272", "-O",
      "-fexpose-all-unfoldings", "-fno-omit-interface-pragmas",
      "-fno-ignore-interface-pragmas"]),
    ("simplCore-should_compile:T22347",
     "testsuite/tests/simplCore/should_compile/T22347.hs",
     ["-o", "T22347", "T22347.hs", "-O",
      "-fno-full-laziness"]),
    ("simplCore-should_compile:T22347a",
     "testsuite/tests/simplCore/should_compile/T22347a.hs",
     ["-o", "T22347a", "T22347a.hs", "-O2",
      "-fno-full-laziness"]),
    ("driver:T22048",
     "testsuite/tests/driver/T22048.hs",
     ["-o", "T22048", "T22048.hs", "-O",
      "-fomit-interface-pragmas", "-ddump-simpl"]),
)

# The five drained spellings: interface-pragma / float-out
# simplifier pass toggles, riding via the shared
# ``_OPTIMIZER_TOGGLES`` tuple.
DRAINED_FLAGS = ("-fexpose-all-unfoldings", "-fno-omit-interface-pragmas",
                 "-fno-ignore-interface-pragmas",
                 "-fomit-interface-pragmas", "-fno-full-laziness")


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
    """Adapter output for a harness argv: ``--make`` is consumed."""
    if argv[0] == "--make":
        return argv[1:]
    return list(argv)


class ClusterDrainRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first shapes forward; history refused."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b6_adapter")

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
                         "cluster_b6_adapter_old")
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid, commit=commit):
                with self.assertRaises(old.AdapterError):
                    old.compile_arguments(list(argv))

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is one shared spelling tuple, never
        # per-test branching -- every witness test id occurs only in
        # evidence comments (the file's established convention),
        # never in executable code, and all five drained spellings
        # ride via the shared tuple.
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        for token in ("T22112", "T22272", "T22347", "T22347a", "T22048"):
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
        for entry in ('"expose-all-unfoldings"',
                      '"omit-interface-pragmas"',
                      '"ignore-interface-pragmas"',
                      '"full-laziness"'):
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
                    if flag in ("--make", "-o", "-O0") \
                            or not flag.startswith("-"):
                        continue
                    if flag in ("T22112.hs", "T22272",
                                "T22347.hs", "T22347a.hs", "T22048.hs"):
                        continue
                    self.assertIn(flag, hits[0],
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
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b6_adapter_pos")

    def test_positive_every_flag_rides_every_profile(self):
        # All five drained spellings ride in -c, --make link, --make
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

    def test_positive_evidenced_reverse_polarities_ride(self):
        # Evidenced reverse polarities: -ffull-laziness / -fignore-interface-pragmas are
        # pinned flagSpec spellings evidenced by live Pixel refusals
        # (T23491a adapter door, T22272 production door). Both ride
        # verbatim in every profile, repeated and ordered beside
        # their batch6 reverse polarities.
        for flag in ("-ffull-laziness", "-fignore-interface-pragmas"):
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
        argv = ["--make", "-o", "prog", "M", "-O",
                "-ffull-laziness", "-fno-full-laziness",
                "-fignore-interface-pragmas",
                "-fno-ignore-interface-pragmas",
                "-ffull-laziness"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])

    def test_positive_repeats_and_combos_ride(self):
        argv = ["--make", "-o", "prog", "M", "-O",
                "-v1", "-dcore-lint", "-dsuppress-uniques",
                "-dsuppress-idinfo", "-ddump-simpl", "-ddump-rules",
                "-ddump-rule-firings", "-ddump-prep",
                "-flate-dmd-anal", "-fno-call-arity",
                "-fpolymorphic-specialisation",
                "-fspecialise-aggressively",
                "-fexpose-all-unfoldings",
                "-fno-omit-interface-pragmas",
                "-fno-ignore-interface-pragmas",
                "-fomit-interface-pragmas",
                "-fno-full-laziness",
                "-dppr-cols=200",
                "-fdefer-type-errors",
                "-XTemplateHaskell", "-package", "template-haskell",
                "-unit", "@u", "-main-is", "M.m",
                "-this-unit-id=foo",
                "-fexpose-all-unfoldings",
                "-fno-full-laziness"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])

    def test_positive_pinned_cluster_sweep_forwards(self):
        # Every upstream row carrying a drained spelling forwards its
        # drained spelling after the fix (parsed from the pinned tree
        # exactly like the harness sees them after testlib shell
        # splitting). Rows co-blocked on other still-refused grounds
        # (``-fno-break-points`` ghci row ``T25975``, ``-fprof-*`` /
        # ``-fno-state-hack`` profiling rows) stay refused on those
        # grounds -- exactly like the residual triad's co-blocked
        # interpreter/package rows -- and only fail here when the
        # refusal names a drained spelling itself.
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
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b6_adapter_neg")

    def test_negative_reverse_polarities_refuse(self):
        # Exact spellings only: the still-unevidenced reverse polarity
        # refuses -- no polarity escape beside the drained spellings.
        # (Both polarities of omit-interface-pragmas and of
        # ignore-interface-pragmas are evidenced, and both
        # full-laziness polarities ride, so none of
        # those appears here; see the positive leg above.)
        for argv in (["-o", "p", "M.hs", "-fno-expose-all-unfoldings"],):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_payload_and_near_miss_spellings_refuse(self):
        # None of the drained toggles takes a payload, and near-miss
        # prefixes/suffixes/case never ride.
        for argv in (["-o", "p", "M.hs", "-fexpose-all-unfoldings=1"],
                     ["-o", "p", "M.hs", "-fno-full-laziness=x"],
                     ["-o", "p", "M.hs", "-fomit-interface-pragmas=yes"],
                     ["-o", "p", "M.hs", "-fexpose-all-unfolding"],
                     ["-o", "p", "M.hs", "-fexpose-all-unfoldingss"],
                     ["-o", "p", "M.hs", "-fexpose-all-unfoldingS"],
                     ["-o", "p", "M.hs", "-FEXPOSE-ALL-UNFOLDINGS"],
                     ["-o", "p", "M.hs", "-fno-omit-interface-pragma"],
                     ["-o", "p", "M.hs", "-fno-ignore-interface-pragma"],
                     ["-o", "p", "M.hs", "-fomit-interface-pragma"],
                     ["-o", "p", "M.hs", "-fno-full-lazy"],
                     ["-o", "p", "M.hs", "-fno-full-lazyness"],
                     ["-o", "p", "M.hs", "-fno-FULL-LAZINESS"],
                     ["-o", "p", "M.hs", "-ffull-laziness=1"],
                     ["-o", "p", "M.hs", "-ffull-lazines"],
                     ["-o", "p", "M.hs", "-ffull-lazinessx"],
                     ["-o", "p", "M.hs", "-ffull-lazy"],
                     ["-o", "p", "M.hs", "-fignore-interface-pragmas=1"],
                     ["-o", "p", "M.hs", "-fignore-interface-pragma"],
                     ["-o", "p", "M.hs", "-fexpose"],
                     ["-o", "p", "M.hs", "-ffull"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_neighbor_families_stay_closed(self):
        # No optimizer/dump namespace escape opens beside the five
        # drained spellings: sibling pass toggles, sibling
        # still-unevidenced dumps, execution-model flags, and the
        # package surface still refuse. ``-fno-exitification`` and
        # ``-ddump-dmd-signatures`` stay reserved: their only live
        # rows are ``only_ways(['optasm'])``-gated (skipped on every
        # managed/jar facet), so they carry zero ``temurin-jar``
        # impact and wait for a future batch. The three batch7
        # SpecConstr/worker-wrapper spellings (``-fspec-constr``,
        # ``-fworker-wrapper-cbv``, ``-fno-worker-wrapper``) are
        # intentionally absent: they forward since batch7 and are
        # covered by ``test_pixel_cluster_drain_batch7_triad.py``.
        for argv in (["-o", "p", "M.hs", "-fno-spec-constr"],
                     ["-o", "p", "M.hs", "-fstrictness"],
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
