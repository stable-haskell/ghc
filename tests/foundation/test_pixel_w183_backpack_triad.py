# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: w183 Backpack unit-flag lane refusal (temurin-jar/normal).

The ``temurin-jar/normal`` pixel run (``runtests:temurin-jar:normal:7d09fba6d``)
records 135 ``backpack`` FAILs, 113 of them across the ``backpack_compile``
(60) and ``backpack_compile_fail`` (53) runners. Every one of those driver
invocations reaches ``scripts/ghc_testsuite_compiler_adapter.py`` as
``ghc [--backpack <name>.bkp ...]`` (upstream ``testlib.simple_build`` with
``backpack=True`` always appends ``--backpack`` plus
``-outputdir <name>.out``), and indefinite-unit ``ghc -c`` rows carry the
Backpack unit-identity flags ``-unit-id`` / ``-instantiated-with`` beside
``.hsig`` companions. There is no Backpack elaboration on this JVM lane, so
the adapter must refuse the whole family naming the ``--backpack`` lane
(exit 2), exactly like the ``--backpack`` token itself, so the harness lane
classifier fires on one signal.

Defect: ``-instantiated-with`` (bare and ``=``-joined) matched the joined
``-i<dir>`` import-path grammar and rode as a search path -- a silent
rewrite the pinned frontend then parses as its own Backpack flag, so a
half-elaboration could proceed on a lane the adapter claims to refuse.
``-unit-id`` (bare and ``=``-joined) refused generically without the lane
signal, so the classifier never fired on it. Diagnosis of the remaining
task surface, unchanged by this fix: ``--backpack`` / ``-outputdir`` /
bare ``-i`` refuse (pinned by ``test_pixel_adapter_batch2``,
``test_pixel_adapter_batch5``, ``test_pixel_temurin_cc_flags``);
``.bkp`` / ``.hsig`` / ``.hi`` positionals refuse as non-``.hs`` inputs
(``.hi`` pinned by ``test_pixel_adapter_batch2``); ``-working-dir``
space/``=`` spellings forward verbatim (the adapter never performs a
``chdir``); ``compile_fail`` refusal diagnostics flow byte-identically
through ``normalize_cli_stderr`` with the exit code preserved.

Fix (general, zero per-test carve-out, zero new product flags): explicit
``-unit-id`` / ``-instantiated-with`` space-form (consuming the next token
literally under the ``-unit`` / ``-this-unit-id`` pair-lane hygiene) and
``=``-joined branches that refuse naming the ``--backpack`` lane, placed
ahead of the joined ``-i<dir>`` grammar. No oracle, threshold, golden, or
existing pin is touched: every previously-refused shape still refuses and
every previously-forwarded shape still forwards.

Scope (INV-TEST-001..004): the pinned GHC 9.14 ``all.T``/``.bkp`` sources
are read live from the store path the adapter itself pins
(``PINNED_SOURCE``); run anatomy is pinned from the committed pixel store
(labeled as such); nothing is claimed from sources not read.
"""

import importlib.util
import json
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
ADAPTER_PATH = SCRIPTS / "ghc_testsuite_compiler_adapter.py"
STORE_PATH = REPO / "docs/reports/testsuite-pixel-normal.json"

sys.path.insert(0, str(SCRIPTS))
from run_full_testsuite_matrix import backpack_lane_refused  # noqa: E402

JAR_RUN = "runtests:temurin-jar:normal:7d09fba6d"

# Exact pickaxe marker for :func:`_head_source`: the new lane Note added
# by this fix. It never appears in the pre-fix adapter, and the
# ``git log -S`` below is path-limited to the adapter so this file's
# own citations of the Note cannot affect the pickaxe.
MARKER = "Adapter Backpack unit-flag lane refusal"

# The upstream default compile line every driver compile carries
# (``DEFAULT_COMPILER_ALWAYS_FLAGS`` in the runner).
ALWAYS = ("-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
          "-no-user-package-db -rtsopts -fno-warn-missed-specialisations "
          "-fshow-warning-groups -fdiagnostics-color=never "
          "-fno-diagnostics-show-caret -fprint-error-index-links=never "
          "-Werror=compat -dno-debug-output").split()

# Well-formed unit-identity spellings: refused naming the lane after
# the fix, silently rewritten (bare/``=`` instantiated-with) or
# generically refused (unit-id) before it.
LANE_SPELLINGS = (
    ["-unit-id", "foo-1.0"],
    ["-unit-id=foo-1.0"],
    ["-unit-id", "p[H=H]"],
    ["-instantiated-with", "Str=str-1.0"],
    ["-instantiated-with=Str=str-1.0"],
)

# Malformed unit specs: missing, empty, or hygiene-violating values
# refuse as malformed (never forwarded, never silently dropped).
MALFORMED_ARGV = (
    ["-unit-id"],
    ["-unit-id="],
    ["-unit-id", ""],
    ["-unit-id", "a b"],
    ["-unit-id", "a\tb"],
    ["-unit-id", "-O0"],
    ["-instantiated-with"],
    ["-instantiated-with="],
    ["-instantiated-with", ""],
    ["-instantiated-with", "A=B C=D"],
    ["-instantiated-with", "-O0"],
)


def _load(name, path):
    key = "_w183_" + name
    spec = importlib.util.spec_from_file_location(key, path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


def _current_adapter():
    return _load("adapter", ADAPTER_PATH)


def _head_source():
    """Pre-change adapter source for the failing-first comparison.

    Resolves the parent commit before this lane's Note
    (``git log --reverse --format=%P -S <marker>``, first line) so
    the comparison never pins bare ``HEAD:`` once later commits
    land; falls back to ``HEAD`` while the fix is still uncommitted.
    """
    try:
        proc = subprocess.run(
            ["git", "log", "--reverse", "--format=%P",
             "-S", MARKER, "--",
             "scripts/ghc_testsuite_compiler_adapter.py"],
            capture_output=True, text=True, timeout=60, cwd=str(REPO),
            check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise unittest.SkipTest("git unavailable: %s" % exc)
    if proc.returncode != 0:
        raise unittest.SkipTest("git log failed: %s"
                                % ((proc.stderr or proc.stdout or "").strip()))
    lines = [(line or "").strip().split()
             for line in (proc.stdout or "").splitlines()]
    lines = [words for words in lines if words]
    parent = lines[0] if lines else []
    rev = parent[0] if parent else "HEAD"
    try:
        blob = subprocess.run(
            ["git", "show",
             "%s:scripts/ghc_testsuite_compiler_adapter.py" % rev],
            capture_output=True, text=True, timeout=60, cwd=str(REPO),
            check=False)
    except (OSError, subprocess.SubprocessError) as exc:
        raise unittest.SkipTest("git show unavailable: %s" % exc)
    if blob.returncode != 0 or not blob.stdout:
        raise unittest.SkipTest("no pre-change adapter at %s" % rev)
    key = "_w183_head_adapter"
    spec = importlib.util.spec_from_file_location(key, ADAPTER_PATH)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    exec(compile(blob.stdout, str(ADAPTER_PATH), "exec"), mod.__dict__)
    return mod


def _runs():
    return {run["run_id"]: run for run in json.loads(
        STORE_PATH.read_text(encoding="utf-8"))["runs"]}


def _has_pinned_src():
    try:
        import importlib.util as _ilu
        spec = _ilu.spec_from_file_location(
            "_w183_pin", str(ADAPTER_PATH))
        mod = _ilu.module_from_spec(spec)
        # Register before exec: dataclass processing resolves
        # sys.modules[cls.__module__].
        sys.modules["_w183_pin"] = mod
        spec.loader.exec_module(mod)
        return Path(mod.PINNED_SOURCE).is_dir()
    except Exception:
        return False


class BackpackUnitFlagRegressionTest(unittest.TestCase):
    """Regression: the pixel anatomy pins and the old code failed first."""

    def test_jar_backpack_anatomy_is_pinned(self):
        runs = _runs()
        outs = runs[JAR_RUN]["outcomes"]
        failed = {k: v for k, v in outs.items() if "backpack" in k}
        self.assertEqual(len(failed), 135)
        self.assertEqual(set(failed.values()), {"FAIL"})
        by_suite = {}
        for key in failed:
            by_suite[key.split(":")[0]] = by_suite.get(
                key.split(":")[0], 0) + 1
        # 60 backpack_compile + 53 backpack_compile_fail (+ 13 run,
        # 7 reexport/typecheck rows outside this lane's 113).
        self.assertEqual(by_suite.get("backpack/should_compile"), 60)
        self.assertEqual(by_suite.get("backpack/should_fail"), 55)

    @unittest.skipUnless(_has_pinned_src(),
                         "needs pinned GHC testsuite tree")
    def test_live_allT_runner_split_is_pinned(self):
        adapter = _current_adapter()
        base = Path(str(adapter.PINNED_SOURCE)) / "testsuite" / "tests" / "backpack"
        compile_stanzas = (base / "should_compile" / "all.T").read_text(
            encoding="utf-8").count("backpack_compile,")
        fail_stanzas = (base / "should_fail" / "all.T").read_text(
            encoding="utf-8").count("backpack_compile_fail,")
        # 61 backpack_compile stanzas (one expect_broken, absent from
        # the jar run: 60 observed) and 53 backpack_compile_fail
        # stanzas -- the task's 113 across the two runners.
        self.assertEqual(compile_stanzas, 61)
        self.assertEqual(fail_stanzas, 53)
        self.assertEqual(compile_stanzas + fail_stanzas - 1, 113)

    def test_instantiated_with_rewritten_before_fix(self):
        old = _head_source()
        # Failing-first reproducer: before the fix the Backpack flag
        # rode as a joined -i<dir> search path instead of refusing.
        for extra in (["-instantiated-with"],
                      ["-instantiated-with=Str=str-1.0"]):
            with self.subTest(extra=extra):
                forwarded = old.compile_arguments(
                    ["-c", "M.hs", "-O0", *extra])
                self.assertIn(extra[0], forwarded)

    def test_unit_id_generic_before_fix(self):
        old = _head_source()
        # Before the fix -unit-id refused without the lane signal,
        # so the harness classifier never fired on it.
        for extra in (["-unit-id", "foo-1.0"],
                      ["-unit-id=foo-1.0"]):
            with self.subTest(extra=extra):
                with self.assertRaises(old.AdapterError) as ctx:
                    old.compile_arguments(["-c", "M.hs", "-O0", *extra])
                self.assertNotIn("--backpack", str(ctx.exception))

    def test_repaired_shapes_refuse_naming_lane(self):
        adapter = _current_adapter()
        for extra in LANE_SPELLINGS:
            with self.subTest(extra=extra):
                with self.assertRaisesRegex(
                        adapter.AdapterError,
                        "unsupported.*--backpack"):
                    adapter.compile_arguments(["-c", "M.hs", "-O0", *extra])


class BackpackUnitFlagPositiveTest(unittest.TestCase):
    """Positive (+): valid inputs across the repaired path refuse loudly."""

    def test_wellformed_spellings_refuse_in_every_lane(self):
        adapter = _current_adapter()
        for extra in LANE_SPELLINGS:
            with self.subTest(extra=extra):
                for argv in (["-c", "M.hs", *extra],
                             ["-o", "prog", "M.hs", *extra],
                             ["--make", "-o", "prog", "M", *extra]):
                    with self.subTest(argv=argv):
                        with self.assertRaisesRegex(
                                adapter.AdapterError,
                                "unsupported.*--backpack"):
                            adapter.compile_arguments(list(argv))

    def test_full_testlib_backpack_argv_still_names_lane(self):
        # The exact upstream shapes (compile, typecheck, run lanes)
        # keep refusing on the first token with the lane signal.
        adapter = _current_adapter()
        shapes = (
            ["--backpack", "bkp01.bkp", *ALWAYS,
             "-O", "-outputdir", "bkp01.out"],
            ["--backpack", "bkp01.bkp", *ALWAYS,
             "-fno-code", "-fwrite-interface",
             "-outputdir", "bkp01.out"],
            ["-o", "bkprun01", "--backpack", "bkprun01.bkp", *ALWAYS,
             "-outputdir", "bkprun01.out"],
        )
        for argv in shapes:
            with self.subTest(argv=argv[:4]):
                with self.assertRaisesRegex(
                        adapter.AdapterError,
                        "unsupported.*--backpack"):
                    adapter.compile_arguments(list(argv))

    def test_lane_signal_fires_harness_classifier(self):
        adapter = _current_adapter()
        for extra in LANE_SPELLINGS:
            with self.subTest(extra=extra):
                try:
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-O0", *extra])
                    self.fail("expected AdapterError")
                except adapter.AdapterError as error:
                    rendered = ("ghc-testsuite compiler adapter: %s"
                                % error)
                self.assertTrue(backpack_lane_refused(2, "", rendered))
        # Stock's genuine elaboration failures never trigger the rule.
        self.assertFalse(backpack_lane_refused(
            1, "", "error: GHC-58481: unsatisfied signature hole"))

    def test_refusal_diagnostics_flow_byte_identical(self):
        # compile_fail goldens compare stderr: the adapter refusal
        # wrapper passes normalize_cli_stderr untouched and the exit
        # code contract is preserved by main().
        adapter = _current_adapter()
        try:
            adapter.compile_arguments(
                ["--backpack", "mini.bkp", *ALWAYS,
                 "-outputdir", "mini.out"])
            self.fail("expected AdapterError")
        except adapter.AdapterError as error:
            rendered = ("ghc-testsuite compiler adapter: %s\n"
                        % error).encode("utf-8")
        self.assertIn(b"--backpack", rendered)
        self.assertEqual(adapter.normalize_cli_stderr(rendered), rendered)

    def test_neighbor_search_and_workdir_lanes_unchanged(self):
        # No collateral change: genuine -i<dir> search paths and both
        # -working-dir spellings still forward verbatim.
        adapter = _current_adapter()
        cases = (
            ["-c", "M.hs", "-O0", "-isrc"],
            ["-c", "M.hs", "-O0", "-iT17045"],
            ["-c", "M.hs", "-O0", "-working-dir", "src"],
            ["-c", "M.hs", "-O0", "-working-dir=src"],
            ["--make", "M", "-O0", "-working-dir", "t25150/dir"],
        )
        for argv in cases:
            with self.subTest(argv=argv):
                forwarded = adapter.compile_arguments(list(argv))
                body = [token for token in argv if token != "--make"]
                if any(token in ("-O", "-O0", "-O1", "-O2")
                       for token in body):
                    self.assertEqual(forwarded, body)
                else:
                    self.assertEqual(forwarded, ["-O0", *body])


class BackpackUnitFlagNegativeTest(unittest.TestCase):
    """Negative (-): malformed/missing Backpack inputs fail closed."""

    def test_malformed_unit_specs_refuse(self):
        adapter = _current_adapter()
        for extra in MALFORMED_ARGV:
            with self.subTest(extra=extra):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-O0", *extra])

    def test_malformed_never_names_a_forward(self):
        # Malformed specs refuse as malformed (missing/empty/whitespace
        # values), never as a forwarded search path or source.
        adapter = _current_adapter()
        for extra in MALFORMED_ARGV:
            with self.subTest(extra=extra):
                try:
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-O0", *extra])
                    self.fail("expected AdapterError")
                except adapter.AdapterError as error:
                    self.assertNotIn("-i<dir>", str(error))

    def test_missing_bkp_and_nonhs_inputs_refuse(self):
        adapter = _current_adapter()
        cases = (
            # Missing recipe: --backpack alone still names the lane.
            ["--backpack"],
            ["--backpack", "-outputdir", "mini.out"],
            # Bare recipe with no lane token: no elaboration without
            # --backpack, refused as a non-.hs input.
            ["mini.bkp"],
            ["-c", "mini.bkp"],
            # Indefinite-unit companions: .hsig signatures and .hi
            # locations stay refused as non-.hs inputs.
            ["-c", "Sig.hsig", "-O0"],
            ["-c", "M.hi", "-O0"],
            # Output-dir and bare -i lanes stay closed.
            ["-c", "M.hs", "-O0", "-outputdir", "M.out"],
            ["-c", "M.hs", "-O0", "-i"],
        )
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        adapter.AdapterError, "unsupported"):
                    adapter.compile_arguments(list(argv))

    def test_no_silent_forward_or_drop(self):
        # Every repaired spelling raises in every lane: nothing rides,
        # nothing is silently dropped from a partially-forwarded argv.
        adapter = _current_adapter()
        for extra in LANE_SPELLINGS:
            with self.subTest(extra=extra):
                for argv in (["-c", "M.hs", *extra],
                             ["-o", "prog", "M.hs", *extra],
                             ["--make", "M", *extra],
                             ["--backpack", "mini.bkp", *extra]):
                    with self.subTest(argv=argv):
                        with self.assertRaises(adapter.AdapterError):
                            adapter.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
