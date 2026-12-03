# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-pixel
cross-facet cluster-adapter drain batch3 (``temurin-jar``, ``graal-jar``,
``ghc-ng-ncg``, ``ghc-ng-llvm``).

Cluster: after batch2 (home-unit identity + install-JDK record), the
remaining highest-impact harness refusal on live normal-way upstream
rows is one whole valid GHC family: the pretty-printing width value
flag ``-dppr-cols``. Twenty-one live upstream ``compile`` rows
(``dmdanal``, ``cpranal``, ``callarity``, ``simplCore`` and
``arityanal`` ``should_compile`` demand/arity goldens) pin the width
explicitly beside ``-ddump-simpl`` / ``-ddump-prep`` / ``-ddump-spec``
so wrapped dump lines compare byte-stable; every one of them refused
with ``unsupported compiler flag '-dppr-cols=...'`` before this fix.

Fix: forward ``-dppr-cols`` under the single open
``_DPPR_COLS_INT_RE`` decimal grammar (``=``-joined and joined
spellings, exactly GHC's ``IntSuffix``/``parseInt``/``dropEq``
surface; see Note [Adapter pretty-printing width value flag]) with
missing/blank/whitespace/NUL/non-decimal payloads refusing loudly.
Pure rendering: no codegen, no execution model, no package surface.
Variant-agnostic (no per-test, per-suite, or per-facet branching):
the same argv path serves ``temurin-jar``, ``graal-jar``,
``ghc-ng-ncg``, and ``ghc-ng-llvm``.

Regression legs: the exact failing-first harness argv shapes (every
live width, every link profile) forward after the fix while the
resolved pre-change git source refuses them (``AdapterError``);
neither witness test name nor width literal appears in the adapter;
the pinned upstream sources exist.

Positive (+) legs: every live width rides in every profile (``-c``,
``--make`` link, ``--make`` no-link, plain link), repeats, combines
with every previously-forwarded shape, samples the open decimal
grammar (joined form, explicit sign, zero, seven digits), and a
pinned-tree sweep proves all 18 single-family rows forward.

Negative (-) legs: malformed ``-dppr-cols`` shapes (bare, empty,
non-decimal, hex/octal/float, doubled ``=``, whitespace/NUL,
space-separated value, near-miss spellings) and the still-closed
neighbor families (``-frefinement-level-hole-fits=``,
``-dppr-user-length=``, other ``=``-payloads, sibling still-unevidenced
dump/optimizer flags, execution-model and package surfaces) refuse;
the three sibling-flagged ``-dppr-cols`` rows stay refused on their
other flags.

Execution note: all legs are in-process adapter calls plus
pinned-source reads and local ``git show`` history reads
(milliseconds); no compiler, JVM, or leased execution runs here.
History legs skip gracefully when ``.git`` is absent.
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
ADAPTER_MARKER = "Adapter pretty-printing width value flag"

# (pixel test id, pinned source file, exact upstream harness argv
# shape after testlib shell splitting). One witness per live width;
# the pinned all.T lines are quoted verbatim in the pinned-source leg.
FAILING_FIRST = (
    ("dmdanal-should_compile:T10482",
     "testsuite/tests/dmdanal/should_compile/T10482.hs",
     ["-o", "T10482", "T10482.hs", "-O0",
      "-dppr-cols=200", "-ddump-simpl"]),
    ("callarity-should_compile:T20283",
     "testsuite/tests/callarity/should_compile/T20283.hs",
     ["-o", "T20283", "T20283.hs", "-O0",
      "-dppr-cols=1000", "-ddump-simpl"]),
    ("cpranal-should_compile:T18109",
     "testsuite/tests/cpranal/should_compile/T18109.hs",
     ["-o", "T18109", "T18109.hs", "-O0",
      "-ddump-simpl", "-dsuppress-idinfo", "-dppr-cols=9999"]),
    ("simplCore-should_compile:T24229a",
     "testsuite/tests/simplCore/should_compile/T24229a.hs",
     ["-o", "T24229a", "T24229a.hs", "-O0", "-O2",
      "-ddump-simpl", "-dno-typeable-binds", "-dsuppress-all",
      "-dsuppress-uniques", "-dppr-cols=99999"]),
)

# Live widths evidenced across the 21-row cluster.
LIVE_WIDTHS = ("200", "1000", "9999", "99999")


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
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b3_adapter")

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
                         "cluster_b3_adapter_old")
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid, commit=commit):
                with self.assertRaises(old.AdapterError):
                    old.compile_arguments(list(argv))

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is one value flag plus the shared
        # decimal grammar, never a per-test allowlist -- no witness
        # test id and no width literal appears in the adapter, and the
        # new branch shares _DPPR_COLS_INT_RE.
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        for token in ("T10482", "T20283", "T18109", "T24229a",
                      "dppr-cols=200", "dppr-cols=1000",
                      "dppr-cols=9999", "dppr-cols=99999"):
            self.assertNotIn(token, text, "per-test special-casing")
        branch = text[text.index('"-dppr-cols"'):]
        branch = branch[:branch.index("--backpack")]
        self.assertIn("_DPPR_COLS_INT_RE", branch, "shared width grammar")
        self.assertIn("_DPPR_COLS_JOINED_RE", branch, "joined spelling")

    def test_regression_pinned_sources_exist(self):
        # Every witness is a real upstream row: the .hs source exists
        # and the all.T declaration carries the recorded width flag.
        if not PINNED.is_dir():
            self.skipTest("pinned GHC source absent")
        session = PINNED / "compiler/GHC/Driver/Session.hs"
        self.assertTrue(session.is_file(), "pinned Session.hs missing")
        sess_text = session.read_text(encoding="utf-8")
        self.assertIn('"dppr-cols"', sess_text, "intSuffix flag missing")
        self.assertIn("intSuffix", sess_text, "intSuffix missing")
        for pid, relsrc, argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                src = PINNED / relsrc
                self.assertTrue(src.is_file(),
                                "pinned source missing: %s" % relsrc)
                width = [a for a in argv if a.startswith("-dppr-cols")][0]
                flag = width.split("=", 1)[1] if "=" in width else width
                suite = relsrc.split("testsuite/tests/")[1]
                allt = PINNED / "testsuite/tests" / suite.rsplit("/", 1)[0] \
                    / "all.T"
                hits = [ln for ln in allt.read_text(encoding="utf-8")
                        .splitlines()
                        if ln.startswith("test('%s'" % pid.split(":")[1])]
                self.assertEqual(len(hits), 1, "all.T row missing: %s" % pid)
                self.assertIn(flag, hits[0], "width missing in all.T row")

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
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b3_adapter_pos")

    def test_positive_every_width_rides_every_profile(self):
        # Every live width rides in -c, --make link, --make no-link,
        # and plain-link profiles alike ('--make' itself is consumed,
        # never forwarded).
        for width in LIVE_WIDTHS:
            flag = "-dppr-cols=" + width
            with self.subTest(width=width):
                self.assertEqual(self.adapter.compile_arguments(
                    ["-c", "M.hs", "-O0", flag, "-ddump-simpl"]),
                    ["-c", "M.hs", "-O0", flag, "-ddump-simpl"])
                self.assertEqual(self.adapter.compile_arguments(
                    ["--make", "-o", "prog", "M", "-O0", flag]),
                    ["-o", "prog", "M", "-O0", flag])
                self.assertEqual(self.adapter.compile_arguments(
                    ["--make", "M", "-O0", flag]),
                    ["M", "-O0", flag])
                self.assertEqual(self.adapter.compile_arguments(
                    ["-o", "prog", "M.hs", "-O0", flag]),
                    ["-o", "prog", "M.hs", "-O0", flag])

    def test_positive_width_grammar_is_open(self):
        # The decimal grammar is open by pinned GHC IntSuffix shape,
        # not a width allowlist: joined, signed, zero, and wide
        # payloads ride verbatim; the pinned frontend validates.
        for flag in ("-dppr-cols200", "-dppr-cols=+200", "-dppr-cols=-0",
                     "-dppr-cols=1000000", "-dppr-cols201"):
            with self.subTest(flag=flag):
                self.assertEqual(self.adapter.compile_arguments(
                    ["-o", "p", "M.hs", "-O0", flag]),
                    ["-o", "p", "M.hs", "-O0", flag])

    def test_positive_repeats_and_combos_ride(self):
        argv = ["--make", "-o", "prog", "M", "-O",
                "-v1", "-dcore-lint", "-dsuppress-uniques",
                "-ddump-simpl", "-ddump-prep", "-fdefer-type-errors",
                "-XTemplateHaskell", "-package", "template-haskell",
                "-unit", "@u", "-main-is", "M.m",
                "-this-unit-id=foo",
                "-dppr-cols=200", "-dppr-cols=99999"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])

    def test_positive_pinned_cluster_sweep_forwards(self):
        # Every upstream row whose only refusal was -dppr-cols
        # forwards after the fix (parsed from the pinned tree exactly
        # like the harness sees them after testlib shell splitting).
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
                if not any(t.startswith("-dppr-cols") for t in flat):
                    continue
                if any(t in ("-flate-dmd-anal", "-ddump-exitify",
                             "-ddump-dmdanal", "-fno-call-arity")
                       for t in flat):
                    continue  # sibling-family rows: negative leg below
                argv = ["--make", "-o", str(tname), str(tname) + ".hs",
                        "-O0"] + flat
                try:
                    self.adapter.compile_arguments(argv)
                except self.adapter.AdapterError as err:
                    self.fail("cluster row still refused: %s (%s)"
                              % (tname, err))
                count += 1
        self.assertGreaterEqual(count, 15, "cluster sweep too small")


class ClusterDrainNegativeTest(unittest.TestCase):
    """Negative (-): fail-closed shapes stay closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b3_adapter_neg")

    def test_negative_dppr_cols_values_refuse(self):
        for argv in (["-o", "p", "M.hs", "-dppr-cols"],
                     ["-o", "p", "M.hs", "-dppr-cols="],
                     ["-o", "p", "M.hs", "-dppr-cols=abc"],
                     ["-o", "p", "M.hs", "-dppr-cols=0xC8"],
                     ["-o", "p", "M.hs", "-dppr-cols=0o310"],
                     ["-o", "p", "M.hs", "-dppr-cols=200.5"],
                     ["-o", "p", "M.hs", "-dppr-cols==200"],
                     ["-o", "p", "M.hs", "-dppr-cols= 200"],
                     ["-o", "p", "M.hs", "-dppr-cols=\t200"],
                     ["-o", "p", "M.hs", "-dppr-cols=200 "],
                     ["-o", "p", "M.hs", "-dppr-cols=20\x000"],
                     ["-o", "p", "M.hs", "-dppr-cols=20\n0"],
                     ["-o", "p", "M.hs", "-dppr-cols", "200"],
                     ["-o", "p", "M.hs", "-dppr-col=200"],
                     ["-o", "p", "M.hs", "-dppr-cols2x"],
                     ["-o", "p", "M.hs", "-dppr-cols="]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_neighbor_families_stay_closed(self):
        # No generic =-payload escape opens beside the width lane:
        # sibling numeric payloads, other =-payload spellings,
        # sibling dump/optimizer flags, execution-model flags, and
        # the package surface still refuse.
        for argv in (["-o", "p", "M.hs", "-frefinement-level-hole-fits=2"],
                     ["-o", "p", "M.hs", "-dppr-user-length=80"],
                     ["-o", "p", "M.hs", "-Werror=x-dangerous"],
                     ["-o", "p", "M.hs", "-fdiagnostics-color=auto"],
                     ["-o", "p", "M.hs", "-flate-dmd-anal"],
                     ["-o", "p", "M.hs", "-ddump-exitify"],
                     ["-o", "p", "M.hs", "-ddump-dmdanal"],
                     ["-o", "p", "M.hs", "-fno-call-arity"],
                     ["-o", "p", "M.hs", "-fno-full-laziness"],
                     ["-o", "p", "M.hs", "-prof"],
                     ["-o", "p", "M.hs", "-threaded"],
                     ["-o", "p", "M.hs", "-package", "ghc"],
                     ["-o", "p", "M.hs", "--backpack"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_sibling_flagged_rows_stay_refused(self):
        # The three cluster rows carrying additional unevidenced
        # sibling flags stay refused on those flags (future batches),
        # never silently dropped.
        for argv in (["-o", "T18401", "T18401.hs", "-O0",
                      "-ddump-simpl", "-dsuppress-idinfo",
                      "-dppr-cols=9999", "-flate-dmd-anal"],
                     ["-o", "T18824", "T18824.hs", "-O0",
                      "-ddump-exitify", "-dppr-cols=1000",
                      "-dsuppress-uniques"],
                     ["-o", "T18894b", "T18894b.hs", "-O0",
                      "-ddump-dmdanal", "-dsuppress-uniques",
                      "-fno-call-arity", "-dppr-cols=200"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
