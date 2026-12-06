# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-pixel
cross-facet cluster-adapter drain batch2 (``temurin-jar``, ``graal-jar``,
``ghc-ng-ncg``, ``ghc-ng-llvm``).

Cluster: after the batch82 mega-cluster and the residual replay, the
remaining ``scripts/ghc_testsuite_compiler_adapter.py`` harness
refusals on live normal-way upstream rows were whole valid GHC
families, not per-test semantics. This batch drains two of them:

* home-unit identity (``driver:T23613``, ``normal, compile_and_run``,
  ``['-this-unit-id=foo']``): the only live row naming its home unit
  explicitly. ``Session.hs`` defines ``-this-unit-id`` as an ordinary
  ``hasArg`` flag (``setUnitId``), so both the space form and the
  ``=``-joined form ride under the single shared ``_UNIT_ID_RE``
  unit-id grammar (see Note [Adapter home-unit identity value flag]).
  The pinned real-GHC frontend validates each loudly, exactly like the
  stock oracle run; the package-database/trust surface stays refused.
* install-JDK record normalization (``scripts/testsuite_exec_route.py``
  ``resolve_install_jdk``): a blank record indexed
  ``splitlines()[0]`` into an ``IndexError`` escaping ``run_case``,
  and non-UTF-8 bytes escaped as ``UnicodeError`` the same way. Both
  now fail closed as ``ValueError`` -- a setup refusal
  (``unsupported``), never a crash and never a compile verdict (see
  Note [Install JDK record failures are setup refusals]).

Both fixes are variant-agnostic (no per-test, per-suite, or per-facet
branching): the same argv path serves ``temurin-jar``, ``graal-jar``,
``ghc-ng-ncg``, and ``ghc-ng-llvm``.

Regression legs: the exact failing-first harness argv shapes (space
and ``=`` forms, every link profile) forward after the fix while the
resolved pre-change git source refuses them (``AdapterError`` for the
flag, ``IndexError`` for the blank record); neither witness test name
nor value appears in the adapter; the pinned upstream sources exist.

Positive (+) legs: both spellings ride in every profile (``-c``,
``--make`` link, ``--make`` no-link, plain link), repeat, combine
with every previously-forwarded shape, and sample the open unit-id
grammar; a valid install record still resolves; a missing record
still refuses as before.

Negative (-) legs: malformed ``-this-unit-id`` shapes (missing,
flag-led, blank, whitespace/NUL, empty or grammar-invalid ``=``
payload, near-miss spellings) and the still-closed neighbor families
(optimizer/codegen toggles, package/trust surface, execution-model
flags, pinned dumps, ``-no-haddock`` per the job0119 pin,
``=``-payloads) refuse; missing, blank, and undecodable install
records refuse as setup ``ValueError``.

Execution note: all legs are in-process adapter/route calls plus
pinned-source reads and local ``git show`` history reads
(milliseconds); no compiler, JVM, or leased execution runs here.
"""

import importlib.util as _ilu
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from types import ModuleType

REPO = Path(__file__).resolve().parents[2]
ADAPTER_PATH = REPO / "scripts" / "ghc_testsuite_compiler_adapter.py"
EXEC_ROUTE_PATH = REPO / "scripts" / "testsuite_exec_route.py"
PINNED = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")

# Exact ``-S`` pickaxe markers for :func:`_pre_change_commit`: the Note
# titles this lane adds. Each occurs in exactly one owned script, so
# the path-restricted query resolves the introducing commit.
ADAPTER_MARKER = "Adapter home-unit identity value flag"
EXEC_MARKER = "Install JDK record failures are setup refusals"

# (pixel test id, pinned source file, exact upstream harness argv
# shape after testlib shell splitting).
FAILING_FIRST = (
    ("driver:T23613",
     "testsuite/tests/driver/T23613.hs",
     ["-o", "T23613", "T23613.hs", "-O0", "-this-unit-id=foo"]),
    ("driver:T23613-space-form",
     "testsuite/tests/driver/T23613.hs",
     ["-o", "T23613", "T23613.hs", "-O0", "-this-unit-id", "foo"]),
)


def _load_current(path, name):
    spec = _ilu.spec_from_file_location(name, str(path))
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


def _pre_change_commit(marker, relpath):
    """Resolve the parent commit before the Note/marker.

    ``git log --reverse --format=%P -S <marker>`` (no ``-n 1``) lists
    the parent hashes of every commit touching the marker, earliest
    first; the first line's first parent is the pre-change source.
    Falls back to ``HEAD`` when uncommitted (the marker is absent
    from history, so ``HEAD`` is pre-change). Never bare ``HEAD:``
    once committed: the query resolves the true parent then.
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


class ClusterAdapterRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first shapes forward; history refused."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b2_adapter")
        cls.execroute = _load_current(EXEC_ROUTE_PATH, "cluster_b2_execroute")

    def test_regression_witness_argvs_forward(self):
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)

    def test_regression_pre_change_adapter_refused(self):
        commit = _pre_change_commit(
            ADAPTER_MARKER, "scripts/ghc_testsuite_compiler_adapter.py")
        old = _source_at(commit, "scripts/ghc_testsuite_compiler_adapter.py",
                         "cluster_b2_adapter_old")
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid, commit=commit):
                with self.assertRaises(old.AdapterError):
                    old.compile_arguments(list(argv))

    def test_regression_pre_change_blank_record_crashed(self):
        # The legacy indexing raised IndexError (not ValueError) on a
        # blank record; the current code fails closed as ValueError.
        commit = _pre_change_commit(
            EXEC_MARKER, "scripts/testsuite_exec_route.py")
        old = _source_at(commit, "scripts/testsuite_exec_route.py",
                         "cluster_b2_execroute_old")
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp)
            (home / "bin").mkdir()
            (home / "libexec" / "ghc-jvm").mkdir(parents=True)
            rec = home / "libexec" / "ghc-jvm" / "jdk-home.txt"
            rec.write_bytes(b"")
            demo = home / "bin" / "jvm-unknown-java25-ghc"
            with self.assertRaises(IndexError):
                old.resolve_install_jdk(demo)
            with self.assertRaises(ValueError):
                self.execroute.resolve_install_jdk(demo)

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is one flag plus the shared unit-id
        # grammar, never a per-test allowlist -- the witness test
        # name and value appear nowhere in the adapter, and the new
        # branch shares _UNIT_ID_RE with the -unit lane.
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        self.assertNotIn("T23613", text, "per-test special-casing")
        branch = text[text.index('"-this-unit-id"'):]
        branch = branch[:branch.index("--backpack")]
        self.assertIn("_UNIT_ID_RE", branch, "shared unit-id grammar")
        self.assertNotIn("foo", branch, "per-test value in branch")

    def test_regression_pinned_sources_exist(self):
        # T23613 is a real upstream row with an empty golden (trivial
        # main = return ()): .hs exists, no .stdout file is needed,
        # and the all.T declaration is exactly the recorded line.
        if not PINNED.is_dir():
            self.skipTest("pinned GHC source absent")
        src = PINNED / FAILING_FIRST[0][1]
        self.assertTrue(src.is_file(), "pinned source missing: %s" % src)
        self.assertFalse(
            src.with_suffix(".stdout").exists(),
            "T23613 carries no .stdout (empty golden)")
        allt = PINNED / "testsuite/tests/driver/all.T"
        want = "test('T23613', normal, compile_and_run, ['-this-unit-id=foo'])"
        hits = [ln for ln in allt.read_text(encoding="utf-8").splitlines()
                if ln.startswith("test('T23613'")]
        self.assertEqual(hits, [want])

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


class ClusterAdapterPositiveTest(unittest.TestCase):
    """Positive (+): the general repaired lanes."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b2_adapter_pos")
        cls.execroute = _load_current(EXEC_ROUTE_PATH,
                                      "cluster_b2_execroute_pos")

    def test_positive_both_forms_ride_every_profile(self):
        # Space and =-joined forms ride in -c, --make link, --make
        # no-link, and plain-link profiles alike ('--make' itself is
        # consumed, never forwarded).
        self.assertEqual(self.adapter.compile_arguments(
            ["-c", "M.hs", "-O0", "-this-unit-id=foo"]),
            ["-c", "M.hs", "-O0", "-this-unit-id=foo"])
        self.assertEqual(self.adapter.compile_arguments(
            ["-c", "M.hs", "-O0", "-this-unit-id", "foo"]),
            ["-c", "M.hs", "-O0", "-this-unit-id", "foo"])
        self.assertEqual(self.adapter.compile_arguments(
            ["--make", "-o", "prog", "M", "-O0", "-this-unit-id", "main"]),
            ["-o", "prog", "M", "-O0", "-this-unit-id", "main"])
        self.assertEqual(self.adapter.compile_arguments(
            ["--make", "M", "-O0", "-this-unit-id=main"]),
            ["M", "-O0", "-this-unit-id=main"])
        self.assertEqual(self.adapter.compile_arguments(
            ["-o", "prog", "M.hs", "-O0", "-this-unit-id=foo"]),
            ["-o", "prog", "M.hs", "-O0", "-this-unit-id=foo"])

    def test_positive_value_grammar_is_open(self):
        # The unit-id grammar is shared with -unit: sampled valid
        # values ride verbatim in either spelling.
        for value in ("main", "foo-1.0", "A.B_C9+x", "m"):
            with self.subTest(value=value):
                self.assertEqual(self.adapter.compile_arguments(
                    ["-o", "p", "M.hs", "-O0", "-this-unit-id", value]),
                    ["-o", "p", "M.hs", "-O0", "-this-unit-id", value])
                self.assertEqual(self.adapter.compile_arguments(
                    ["-o", "p", "M.hs", "-O0", "-this-unit-id=" + value]),
                    ["-o", "p", "M.hs", "-O0", "-this-unit-id=" + value])

    def test_positive_combines_with_forwarded_shapes(self):
        argv = ["--make", "-o", "prog", "M", "-O",
                "-v1", "-dcore-lint", "-dsuppress-uniques",
                "-ddump-splices", "-fdefer-type-errors",
                "-XTemplateHaskell", "-package", "template-haskell",
                "-unit", "@u", "-main-is", "M.m",
                "-this-unit-id=foo", "-this-unit-id", "bar-2"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])

    def test_positive_valid_install_record_resolves(self):
        # An intact record still derives java exactly as before.
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp)
            (home / "bin").mkdir()
            (home / "libexec" / "ghc-jvm").mkdir(parents=True)
            jdk = home / "jdk"
            (jdk / "bin").mkdir(parents=True)
            (jdk / "bin" / "java").write_bytes(b"x")
            (home / "libexec" / "ghc-jvm" / "jdk-home.txt").write_text(
                str(jdk) + "\n", encoding="utf-8")
            demo = home / "bin" / "jvm-unknown-java25-ghc"
            java, jdk_home, digest = self.execroute.resolve_install_jdk(demo)
            self.assertEqual(java, jdk / "bin" / "java")
            self.assertEqual(jdk_home, str(jdk))
            self.assertEqual(len(digest), 64)

    def test_positive_missing_record_still_refuses(self):
        # The long-standing missing-record refusal is unchanged.
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp)
            (home / "bin").mkdir()
            demo = home / "bin" / "jvm-unknown-java25-ghc"
            with self.assertRaisesRegex(ValueError, "missing"):
                self.execroute.resolve_install_jdk(demo)


class ClusterAdapterNegativeTest(unittest.TestCase):
    """Negative (-): fail-closed shapes stay closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_current(ADAPTER_PATH, "cluster_b2_adapter_neg")
        cls.execroute = _load_current(EXEC_ROUTE_PATH,
                                      "cluster_b2_execroute_neg")

    def test_negative_this_unit_id_values_refuse(self):
        for argv in (["-o", "p", "M.hs", "-this-unit-id"],
                     ["-o", "p", "M.hs", "-this-unit-id", "-O0"],
                     ["-o", "p", "M.hs", "-this-unit-id", ""],
                     ["-o", "p", "M.hs", "-this-unit-id", "a b"],
                     ["-o", "p", "M.hs", "-this-unit-id", "M\nm"],
                     ["-o", "p", "M.hs", "-this-unit-id="],
                     ["-o", "p", "M.hs", "-this-unit-id= "],
                     ["-o", "p", "M.hs", "-this-unit-id=foo bar"],
                     ["-o", "p", "M.hs", "-this-unit-id=foo\n"],
                     ["-o", "p", "M.hs", "-this-unit-id=.foo"],
                     ["-o", "p", "M.hs", "-this-unit-idx"],
                     ["-o", "p", "M.hs", "-this-unit-idfoo"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_neighbor_families_stay_closed(self):
        # No generic escape opens beside the new spelling: optimizer /
        # codegen toggles, execution-model flags, the package/trust
        # surface, pinned dumps, -no-haddock (job0119 pin), and every
        # other =-payload spelling still refuse. The batch6-drained
        # simplifier spellings (``-fno-full-laziness``,
        # ``-fexpose-all-unfoldings``) are intentionally absent: they
        # forward since batch6 and are covered by
        # ``test_pixel_cluster_drain_batch6_triad.py``; ``+RTS`` is
        # intentionally absent too: the ``+RTS ... -RTS`` word bracket
        # forwards since the RTS-bracket lane, covered by
        # ``test_pixel_temurin_t25198_cli_triad.py``. ``-package ghc``
        # and ``-package ghc-bignum`` are intentionally blessed since
        # w147-pkgflags (``test_pixel_w147_pkgflags_triad.py``), while
        # unblessed package names stay refused fail-closed.
        for argv in (["-o", "p", "M.hs", "--backpack"],
                     ["-o", "p", "M.hs", "-package", "unblessed-unknown-pkg"],
                     ["-o", "p", "M.hs", "-package-db", "x.db"],
                     ["-o", "p", "M.hs", "-fexternal-interpreter"],
                     ["-o", "p", "M.hs", "-threaded"],
                     ["-o", "p", "M.hs", "-prof"],
                     ["-o", "p", "M.hs", "-no-haddock"],
                     ["-o", "p", "M.hs", "-ddump-tc-trace"],
                     ["-o", "p", "M.hs", "-Wfoo"],
                     ["-o", "p", "M.hs", "-O3"],
                     ["-o", "p", "M.hs", "-static"],
                     ["-o", "p", "M.hs", "-optc-DFOO"]):
            with self.subTest(argv=argv):
                with self.assertRaises(self.adapter.AdapterError):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_malformed_install_records_refuse(self):
        # Missing, blank, and undecodable records are setup refusals
        # (ValueError), never crashes and never compile verdicts; a
        # missing java binary refuses the same way.
        with tempfile.TemporaryDirectory() as tmp:
            home = Path(tmp)
            (home / "bin").mkdir()
            (home / "libexec" / "ghc-jvm").mkdir(parents=True)
            rec = home / "libexec" / "ghc-jvm" / "jdk-home.txt"
            demo = home / "bin" / "jvm-unknown-java25-ghc"
            for content in (b"", b"   \n  \n", b"\xff\xfe\x00bad"):
                with self.subTest(content=content[:8]):
                    rec.write_bytes(content)
                    with self.assertRaises(ValueError):
                        self.execroute.resolve_install_jdk(demo)
            jdk = home / "jdk"
            (jdk / "bin").mkdir(parents=True)
            rec.write_text(str(jdk) + "\n", encoding="utf-8")
            with self.assertRaisesRegex(ValueError, "java missing"):
                self.execroute.resolve_install_jdk(demo)


if __name__ == "__main__":
    unittest.main()
