# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite Backpack cluster.

Defect -- ``backpack/*`` reported ``BLOCKED`` on every matrix target (135
stock-PASS tests: ``backpack_compile`` / ``backpack_compile_fail`` /
``backpack_run`` / ``backpack_typecheck`` / ``backpack_typecheck_fail``):
the matrix runner sets knew no ``backpack_*`` runner, so ``run_one``
returned ``BLOCKED:UNSUPPORTED_RUNNER`` without invoking any compiler,
and the ``.T`` parser implied no goldens for ``backpack_run``
(``stdout``) or ``backpack_typecheck_fail`` (``stderr``) because neither
runner name contains the ``and_run`` / ``compile_fail`` substrings the
implication matched on.

A second, subtler defect surfaced while validating the new lane against
the pinned oracle: GHC writes Backpack elaboration progress to stdout
and diagnostics to stderr, and upstream ``testlib.simple_build``
redirects both into one ``comp.stderr`` file (write-order interleave).
The matrix concatenated ``stdout``-then-``stderr``, so every recipe whose
transcript mixes progress with a warning/error (``bkp09``, ``bkp15``,
``bkp47``, ``bkpfail25``, ``bkpfail28``, ``bkpfail49``) failed with
``FAIL:STDERR_MISMATCH`` against a byte-correct golden. The Backpack
compile phase now captures merged streams (``stderr=subprocess.STDOUT``),
exactly like upstream; every other lane keeps split streams. Full-suite
proof after the fix: 135 ``PASS`` + 4 ``EXPECTED_BROKEN`` (gated) + 2
``UNEXPECTED_PASS`` (gated) + 2 ``BLOCKED:makefile_test`` over
``backpack/should_compile,should_fail,should_run,reexport`` on
``stock-ghc-oracle/normal``.

Scope (``INV-TEST-001..004``): the five static ``ghc --backpack`` lanes
are executed; ``cabal``/``makefile_test``/``run_command`` Backpack entries
still report ``BLOCKED:UNSUPPORTED_RUNNER`` (they need cabal or make, not
just ``ghc --backpack``), and the catalog itself is untouched. On targets
whose compiler refuses ``--backpack`` (the ``jvm-unknown-java25-ghc``
driver: ``unrecognized arguments`` exit 2, observed live) the harness
reports the missing product feature explicitly: success-expected lanes
(``backpack_compile``, ``backpack_typecheck``, ``backpack_run``) report
``BLOCKED:UNSUPPORTED_BACKPACK`` with the driver's own diagnostic, while
``_fail`` lanes keep ``FAIL:COMPILE`` (a refusal is still a compile
failure there, never a golden comparison) -- never a faked ``PASS``,
never a silent skip, never a swallowed golden.

Regression leg: the exact previously-``BLOCKED`` shapes (one test per
static runner) now execute and verdict honestly; the parser now records
``exec.backpack.mode`` and the missing goldens. Positive (``+``) leg:
valid boundary/general inputs across the repaired path -- all five lanes
against a recorded-stock oracle stub, ``-O`` / recipe-dedup / ``-o`` /
``-fno-code`` / ``-outputdir`` argv contract, ``<name>.bkp`` resolution
(incl. the ``bkp1`` vs ``bkp10.bkp`` prefix-collision shape), run stdout
byte-identical to stock, exit codes honored, plus a live pinned-GHC
parity leg re-verifying every committed transcript byte-for-byte.
Negative (``-``) leg: corrupt recipes (``GHC-58481`` parse refusal),
self-dependent units (cyclic ``-unit-id`` refusal), missing recipes,
``makefile_test`` / empty runners, unexpected compile success, tampered
goldens, nonzero program exits, and a refusing (JVM-shape) compiler all
fail closed deterministically.

Recorded-stock design: ``fixtures/testsuite_backpack/`` holds verbatim
pinned-GHC 9.14.1 transcripts (``ghc --backpack``, split streams, plus
run stdout/exit codes), captured live and committed as data -- the oracle
stub replays them like a VCR cassette (never synthesizes compiler
output), and ``BackpackStockParityTest`` re-runs the real compiler over
the same recipes whenever one is available, failing if any cassette byte
drifts from stock.
"""

import importlib.util
import json
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
FIXTURES = REPO / "tests" / "foundation" / "fixtures" / "testsuite_backpack"


def _load(mod_name):
    spec = importlib.util.spec_from_file_location(
        mod_name, SCRIPTS / (mod_name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[mod_name] = mod
    spec.loader.exec_module(mod)
    return mod


parser = _load("testsuite_t_parser")
matrix = _load("run_full_testsuite_matrix")
warm = _load("testsuite_warm_worker")

# Every fixture recipe; the harness derives the recipe path from the test
# name exactly like upstream ``add_suffix(name, 'bkp')``.
RECIPE_NAMES = ("bktricompile", "bktritc", "bktrirun", "bktrifail",
                "bktricyc", "bktribad", "bktriexit")


def _fixture(stem, kind):
    return (FIXTURES / f"{stem}.{kind}").read_bytes()


def _fixture_int(stem, kind):
    return int((FIXTURES / f"{stem}.{kind}").read_text(encoding="utf-8"))


# ---------------------------------------------------------------------------
# Stub compilers (subprocess-executed, so the real run_bounded -- including
# merged-stderr capture -- is exercised, never reimplemented).
# ---------------------------------------------------------------------------

ORACLE_STUB = """#!/usr/bin/env python3
import json
import os
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent


def _sh_single_quote(text):
    return "'" + text.replace("'", "'\\\\''") + "'"


def main(argv):
    with open(HERE / "calls.jsonl", "a", encoding="utf-8") as fh:
        fh.write(json.dumps(argv) + "\\n")
    cassettes = json.loads((HERE / "cassettes.json").read_text(
        encoding="utf-8"))
    if "--backpack" not in argv:
        sys.stderr.write("oracle-stub: no --backpack in argv\\n")
        return 2
    recipe = Path(argv[argv.index("--backpack") + 1]).stem
    if recipe not in cassettes:
        sys.stderr.write(f"oracle-stub: unknown recipe {recipe}\\n")
        return 1
    rec = cassettes[recipe]
    # Flush between streams: stdout to a pipe is block-buffered while
    # stderr is not, so without this the merged capture (which preserves
    # write order, like upstream) would see the diagnostics first.
    sys.stdout.write(rec["compile_stdout"])
    sys.stdout.flush()
    sys.stderr.write(rec["compile_stderr"])
    sys.stderr.flush()
    if "-o" in argv and rec["compile_rc"] == 0:
        prog = Path(argv[argv.index("-o") + 1])
        run_out = rec.get("run_stdout", "")
        run_rc = rec.get("run_rc", 0)
        prog.write_text("#!/bin/sh\\nprintf '%s' " +
                        _sh_single_quote(run_out) +
                        f"\\nexit {run_rc}\\n", encoding="utf-8")
        prog.chmod(0o755)
    return rec["compile_rc"]


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
"""

REFUSING_STUB = """#!/usr/bin/env python3
import sys

if "--backpack" in sys.argv[1:]:
    sys.stderr.write(
        "jvm-unknown-java25-ghc: unrecognized arguments: --backpack\\n")
    sys.exit(2)
sys.stderr.write("refusing-stub: no --backpack, nothing to do\\n")
sys.exit(2)
"""


def _write_executable(path, text):
    p = Path(path)
    p.write_text(text, encoding="utf-8")
    p.chmod(p.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return p


def _cassette(stem):
    rec = {
        "compile_rc": _fixture_int(stem, "compile.rc"),
        "compile_stdout": _fixture(stem, "compile.stdout").decode("utf-8"),
        "compile_stderr": _fixture(stem, "compile.stderr").decode("utf-8"),
    }
    run_out = FIXTURES / f"{stem}.run.stdout"
    run_rc = FIXTURES / f"{stem}.run.rc"
    if run_out.is_file():
        rec["run_stdout"] = run_out.read_bytes().decode("utf-8")
    if run_rc.is_file():
        rec["run_rc"] = int(run_rc.read_text(encoding="utf-8"))
    return rec


def _oracle_tree(parent):
    """Fake ghcsource root with the Backpack suite and goldens on disk.

    Golden contract mirrors upstream exactly: ``<stem>.stderr`` is the
    compile transcript for compile/typecheck/fail lanes (compared by
    ``check_compile_stderr``) but the *program* stderr for run lanes
    (compared by ``check_oracle``) -- upstream run recipes carry no
    compile transcript in ``.stderr`` (cf. ``bkprun01``), so the run
    recipes get no ``.stderr`` golden here and the stub programs stay
    stderr-silent.
    """
    root = Path(parent) / "ghcsource"
    suite = root / "testsuite" / "tests" / "backpack" / "triad"
    suite.mkdir(parents=True, exist_ok=True)
    for stem in RECIPE_NAMES:
        (suite / f"{stem}.bkp").write_bytes(_fixture(stem, "bkp"))
        if stem in ("bktrirun", "bktriexit"):
            continue
        merged = _fixture(stem, "compile.stdout") + _fixture(
            stem, "compile.stderr")
        (suite / f"{stem}.stderr").write_bytes(merged)
    # Run goldens: byte-identical program stdout.
    (suite / "bktrirun.stdout").write_bytes(_fixture(
        "bktrirun", "run.stdout"))
    (suite / "bktriexit.stdout").write_bytes(_fixture(
        "bktriexit", "run.stdout"))
    return root


def _stub_dir(parent, names=RECIPE_NAMES):
    d = Path(parent) / "stubs"
    d.mkdir(parents=True, exist_ok=True)
    comp = _write_executable(d / "oracle-ghc", ORACLE_STUB)
    (d / "cassettes.json").write_text(
        json.dumps({n: _cassette(n) for n in names}),
        encoding="utf-8")
    (d / "calls.jsonl").write_text("", encoding="utf-8")
    return comp


def _calls(stub):
    lines = (stub.parent / "calls.jsonl").read_text(encoding="utf-8")
    return [json.loads(line) for line in lines.splitlines() if line.strip()]


def _test(suite, name, runner, **extra):
    t = {"id": "%s:%s" % (suite, name), "b": 16, "s": suite,
         "f": "testsuite/tests/backpack/triad/all.T", "l": 1, "n": name,
         "r": runner, "col": 0}
    t.update(extra)
    return t


def _args(ghcsource, compiler, way="normal", target="stock-ghc-oracle",
          **extra):
    ns = {"way": way, "target": target, "ghcsource": str(ghcsource),
          "compiler": str(compiler), "test_timeout": 60}
    ns.update(extra)
    return SimpleNamespace(**ns)


class _Harness(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="bkptriad-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        (self.tmp / "out" / ".scratch").mkdir(parents=True, exist_ok=True)
        self.ghcsource = _oracle_tree(self.tmp)
        self.compiler = _stub_dir(self.tmp)
        self.out = self.tmp / "out"

    def _run(self, test, **kw):
        return matrix.run_one(test, _args(self.ghcsource, self.compiler,
                                          **kw), self.out)

    def _compile_argvs(self):
        return [c for c in _calls(self.compiler) if "--backpack" in c]


class ParserBackpackTest(unittest.TestCase):
    """Regression + positive contract for ``.T`` Backpack extraction."""

    _T = """test('bkp01', normal, backpack_compile, ['-O'])
test('bkprun01', [exit_code(1), req_c], backpack_run, [''])
test('bkpreex01', normal, backpack_typecheck, [''])
test('bkpfail05', normal, backpack_compile_fail, [''])
test('bkpfail01', normal, backpack_typecheck_fail, [''])
"""

    def _execs(self):
        parsed = parser.parse_t_source(
            self._T, t_relpath="backpack/all.T", suite_relpath="backpack")
        self.assertEqual(len(parsed.records), 5)
        return {r["name"]: r["exec"] for r in parsed.records}

    def test_backpack_modes_recorded_not_guessed(self):
        # Pre-fix the exec summary carried no backpack record at all, so
        # downstream consumers could not tell a recipe from a module.
        execs = self._execs()
        self.assertEqual(execs["bkp01"]["backpack"],
                         {"mode": "backpack_compile"})
        self.assertEqual(execs["bkprun01"]["backpack"],
                         {"mode": "backpack_run"})
        self.assertEqual(execs["bkpreex01"]["backpack"],
                         {"mode": "backpack_typecheck"})
        self.assertEqual(execs["bkpfail05"]["backpack"],
                         {"mode": "backpack_compile_fail"})
        self.assertEqual(execs["bkpfail01"]["backpack"],
                         {"mode": "backpack_typecheck_fail"})

    def test_backpack_goldens_follow_upstream_convention(self):
        # Pre-fix both were []: neither runner name contains the
        # ``and_run`` / ``compile_fail`` substrings. Upstream compares
        # run stdout and failure stderr for exactly these lanes.
        execs = self._execs()
        self.assertEqual(execs["bkp01"]["goldens"], [])
        self.assertEqual(execs["bkpreex01"]["goldens"], [])
        self.assertEqual(execs["bkprun01"]["goldens"], ["stdout"])
        self.assertEqual(execs["bkpfail05"]["goldens"], ["stderr"])
        self.assertEqual(execs["bkpfail01"]["goldens"], ["stderr"])

    def test_backpack_flags_ride_hc(self):
        execs = self._execs()
        self.assertEqual(execs["bkp01"]["hc"], ["-O"])
        self.assertEqual(execs["bkpfail05"]["hc"], [""])
        # exit_code still parses for the run lane (bkprun05 shape).
        parsed = parser.parse_t_source(
            self._T, t_relpath="backpack/all.T", suite_relpath="backpack")
        by_name = {r["name"]: r for r in parsed.records}
        self.assertEqual(by_name["bkprun01"]["exec"]["ec"], 1)

    def test_non_backpack_records_unchanged(self):
        parsed = parser.parse_t_source(
            "test('T1', normal, multimod_compile, ['T1', '-O'])\n"
            "test('T2', normal, compile, ['-Wall'])\n",
            t_relpath="s/all.T", suite_relpath="s")
        by_name = {r["name"]: r["exec"] for r in parsed.records}
        self.assertIsNone(by_name["T1"]["backpack"])
        self.assertEqual(by_name["T1"]["multimod"],
                         {"top": "T1", "hc": "-O"})
        self.assertIsNone(by_name["T2"]["backpack"])
        self.assertEqual(by_name["T2"]["goldens"], [])


class BackpackLaneRegressionTest(_Harness):
    """The exact previously-``BLOCKED`` shapes now execute and verdict."""

    def test_compile_lane_unblocked_and_passes(self):
        # Exact failing-first repro: pre-fix this returned
        # ``BLOCKED:UNSUPPORTED_RUNNER`` without invoking any compiler.
        rec = self._run(_test("backpack/triad", "bktricompile",
                              "backpack_compile"))
        self.assertEqual(rec["status"], "PASS")
        self.assertIn("stderr vs bktricompile.stderr", rec["detail"])
        argv = self._compile_argvs()
        self.assertEqual(len(argv), 1)
        self.assertIn("--backpack", argv[0])
        self.assertIn("bktricompile.bkp", argv[0])

    def test_typecheck_lane_unblocked_and_passes(self):
        rec = self._run(_test("backpack/triad", "bktritc",
                              "backpack_typecheck"))
        self.assertEqual(rec["status"], "PASS")
        argv = self._compile_argvs()
        self.assertIn("-fno-code", argv[0])
        self.assertIn("-fwrite-interface", argv[0])

    def test_run_lane_unblocked_and_byte_identical(self):
        rec = self._run(_test("backpack/triad", "bktrirun",
                              "backpack_run"))
        self.assertEqual(rec["status"], "PASS")
        self.assertEqual(rec["detail"], "exit 0")
        argv = [c for c in _calls(self.compiler) if "-o" in c]
        self.assertTrue(argv)

    def test_fail_lanes_unblocked_and_correctly_rejected(self):
        for name, runner in (("bktrifail", "backpack_compile_fail"),
                             ("bktrifail", "backpack_typecheck_fail")):
            with self.subTest(runner=runner):
                rec = self._run(_test("backpack/triad", name, runner))
                self.assertEqual(rec["status"], "PASS")
                self.assertIn("correctly rejected", rec["detail"])

    def test_make_and_empty_runners_stay_blocked(self):
        # No relaxation: cabal/make recipes and unknown runners still
        # report BLOCKED, never a fabricated PASS.
        for runner in ("makefile_test", "run_command", ""):
            with self.subTest(runner=runner or "<empty>"):
                rec = self._run(_test("backpack/triad", "bktricompile",
                                      runner))
                self.assertEqual(rec["status"], "BLOCKED")
                self.assertIn("BLOCKED:UNSUPPORTED_RUNNER", rec["detail"])
        self.assertEqual(self._compile_argvs(), [])


class BackpackLanePositiveTest(_Harness):
    """Valid boundary/general inputs across the repaired path."""

    def test_hc_flags_and_outputdir_ride_argv(self):
        rec = self._run(_test("backpack/triad", "bktricompile",
                              "backpack_compile", hc="-O -Werror"),
                        way="O2")
        self.assertEqual(rec["status"], "PASS")
        argv = self._compile_argvs()[0]
        self.assertIn("-O", argv)
        self.assertIn("-Werror", argv)
        self.assertIn("-O2", argv)  # the way survives as the opt flag
        self.assertIn("-outputdir", argv)
        self.assertEqual(argv[argv.index("-outputdir") + 1],
                         "bktricompile.out")

    def test_recipe_naming_tokens_are_not_repassed(self):
        # A catalog ``hc`` token naming the recipe (exact file or bare
        # stem, the native no-double-source rule) is dropped; real flags
        # and distinct files ride along.
        rec = self._run(_test("backpack/triad", "bktricompile",
                              "backpack_compile",
                              hc="bktricompile.bkp bktricompile -O"))
        self.assertEqual(rec["status"], "PASS")
        argv = self._compile_argvs()[0]
        self.assertEqual(argv.count("bktricompile.bkp"), 1)
        self.assertNotIn("bktricompile", [
            a for a in argv if not a.endswith(".bkp")])
        self.assertIn("-O", argv)

    def test_run_links_named_program_and_compares_stdout(self):
        rec = self._run(_test("backpack/triad", "bktrirun",
                              "backpack_run"))
        self.assertEqual(rec["status"], "PASS")
        link = [c for c in _calls(self.compiler) if "-o" in c][0]
        self.assertEqual(link[link.index("-o") + 1], "bktrirun")
        # The program itself executes outside the compiler stub; its
        # execution is proven by the verdict (program stdout compared
        # byte-for-byte against the stock golden) and the exit report.
        self.assertEqual(rec["detail"], "exit 0")

    def test_run_exit_code_honored(self):
        # bkprun05 shape: the suite expects exit 3.
        rec = self._run(_test("backpack/triad", "bktriexit",
                              "backpack_run", ec=3))
        self.assertEqual(rec["status"], "PASS")
        self.assertEqual(rec["detail"], "exit 3")

    def test_prefix_collision_resolves_by_exact_stem(self):
        # The staging prefix scan stages ``bktrirun_extra.bkp`` for test
        # ``bktrirun``; the lane must still elaborate the exact recipe.
        suite = (self.ghcsource / "testsuite" / "tests"
                 / "backpack" / "triad")
        (suite / "bktrirun_extra.bkp").write_text(
            "this is not a backpack recipe at all\n", encoding="utf-8")
        rec = self._run(_test("backpack/triad", "bktrirun",
                              "backpack_run"))
        self.assertEqual(rec["status"], "PASS")
        argv = self._compile_argvs()[0]
        self.assertIn("bktrirun.bkp", argv)
        self.assertNotIn("bktrirun_extra.bkp", argv)

    def test_lone_staged_recipe_covers_hand_staged_trees(self):
        # ``ef``-staged recipes whose stem differs from the test name
        # still elaborate (single candidate, never a guess).
        rec = self._run(_test("backpack/triad", "solo",
                              "backpack_compile_fail",
                              ef=["bktribad.bkp"]))
        self.assertEqual(rec["status"], "PASS")
        self.assertIn("correctly rejected", rec["detail"])

    def test_way_gating_still_applies(self):
        rec = self._run(_test("backpack/triad", "bktricompile",
                              "backpack_compile", wl={"only": ["O2"]}),
                        way="normal")
        self.assertEqual(rec["status"], "SKIPPED")
        self.assertIn("SKIPPED:WAY_NA", rec["detail"])
        self.assertEqual(self._compile_argvs(), [])


class BackpackLaneNegativeTest(_Harness):
    """Corrupt/adversarial inputs fail closed deterministically."""

    def test_corrupt_recipe_fails_closed(self):
        # Stock oracle: ``GHC-58481`` parse refusal, exit 1.
        rec = self._run(_test("backpack/triad", "bktribad",
                              "backpack_compile"))
        self.assertEqual(rec["status"], "FAIL:COMPILE")

    def test_cyclic_unit_fails_closed(self):
        # Stock oracle: self-dependent unit refused, exit 1 (no hang:
        # the bounded lane, not the recipe, owns the timeout).
        rec = self._run(_test("backpack/triad", "bktricyc",
                              "backpack_compile"))
        self.assertEqual(rec["status"], "FAIL:COMPILE")

    def test_cyclic_recipe_correctly_rejected_in_fail_lane(self):
        rec = self._run(_test("backpack/triad", "bktricyc",
                              "backpack_compile_fail"))
        self.assertEqual(rec["status"], "PASS")
        self.assertIn("correctly rejected", rec["detail"])

    def test_missing_recipe_skipped_never_passed(self):
        rec = self._run(_test("backpack/triad", "nosuchrecipe",
                              "backpack_compile"))
        self.assertEqual(rec["status"], "SKIPPED")
        self.assertIn("SKIPPED:MISSING_BACKPACK_RECIPE", rec["detail"])
        self.assertEqual(self._compile_argvs(), [])

    def test_unexpected_compile_success_is_failure(self):
        # A ``_fail`` lane whose recipe compiles cleanly must not PASS.
        # (Coarse status is ``FAIL``; the lane kind rides the detail,
        # exactly like every other ``classify_result`` verdict path.)
        rec = self._run(_test("backpack/triad", "bktricompile",
                              "backpack_compile_fail"))
        self.assertEqual(rec["status"], "FAIL")
        self.assertIn("FAIL:UNEXPECTED_COMPILE_SUCCESS", rec["detail"])

    def test_tampered_golden_mismatches(self):
        # The comparison is live: a one-word golden edit must flip the
        # verdict (never a vacuous PASS).
        suite = (self.ghcsource / "testsuite" / "tests"
                 / "backpack" / "triad")
        golden = suite / "bktricompile.stderr"
        golden.write_bytes(golden.read_bytes().replace(
            b"Instantiating q", b"Instantiating Q"))
        rec = self._run(_test("backpack/triad", "bktricompile",
                              "backpack_compile"))
        self.assertEqual(rec["status"], "FAIL")
        self.assertIn("FAIL:STDERR_MISMATCH", rec["detail"])

    def test_nonzero_program_exit_fails_closed_by_default(self):
        rec = self._run(_test("backpack/triad", "bktriexit",
                              "backpack_run"))
        self.assertEqual(rec["status"], "FAIL:RUNTIME")
        self.assertIn("exit 3 want 0", rec["detail"])

    def test_refusing_compiler_blocked_honestly_on_jvm_target(self):
        # The JVM-shape driver refuses ``--backpack`` (exit 2, observed
        # live): the success-expected lane reports the missing feature
        # explicitly, never FAIL and never PASS.
        refusing = _write_executable(self.tmp / "refusing-ghc",
                                      REFUSING_STUB)
        args = _args(self.ghcsource, refusing, target="jvm-temurin")
        rec = matrix.run_one(
            _test("backpack/triad", "bktricompile", "backpack_compile"),
            args, self.out)
        self.assertEqual(rec["status"], "BLOCKED")
        self.assertIn("BLOCKED:UNSUPPORTED_BACKPACK", rec["detail"])
        self.assertIn("runner=backpack_compile", rec["detail"])
        self.assertIn("unrecognized arguments: --backpack", rec["detail"])
        self.assertEqual(rec.get("actual_exit"), 2)

    def test_refusing_compiler_run_lane_blocked_never_executes(self):
        refusing = _write_executable(self.tmp / "refusing-ghc",
                                      REFUSING_STUB)
        args = _args(self.ghcsource, refusing, target="jvm-temurin")
        rec = matrix.run_one(
            _test("backpack/triad", "bktrirun", "backpack_run"),
            args, self.out)
        self.assertEqual(rec["status"], "BLOCKED")
        self.assertIn("BLOCKED:UNSUPPORTED_BACKPACK", rec["detail"])
        self.assertIn("runner=backpack_run", rec["detail"])


class BackpackReuseTest(unittest.TestCase):
    """``--reuse-compile-from`` covers the compile-only Backpack lanes."""

    def test_compile_only_lanes_are_reusable(self):
        for runner in ("backpack_compile", "backpack_compile_fail",
                       "backpack_typecheck", "backpack_typecheck_fail"):
            self.assertTrue(warm.is_reusable_runner(runner), runner)

    def test_run_lane_and_legacy_spellings_are_not(self):
        for runner in ("backpack_run", "backpack-compile",
                       "backpack-compile-fail"):
            self.assertFalse(warm.is_reusable_runner(runner), runner)


def _pinned_ghc():
    """Locate a real GHC for the parity leg; ``None`` when absent."""
    for cand in (shutil.which("ghc"),
                 "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x"
                 "-ghc-jvm-native-oracle-9.14/bin/ghc"):
        if cand and Path(cand).is_file():
            return cand
    return None


class BackpackStockParityTest(unittest.TestCase):
    """Committed cassettes are byte-identical stock oracle output.

    Skipped with an explicit reason when no GHC is available; the
    stub-driven legs above always run. Every recipe here is hash-free
    (definite units only), so the transcript is stable across machines
    for a given pinned compiler.
    """

    def test_cassettes_match_live_stock(self):
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no GHC available for live stock parity")
        for stem in RECIPE_NAMES:
            with self.subTest(recipe=stem):
                with tempfile.TemporaryDirectory(
                        prefix="bkpparity-") as tmp:
                    recipe = Path(tmp) / f"{stem}.bkp"
                    recipe.write_bytes(_fixture(stem, "bkp"))
                    # Run recipes link (upstream ``compile_and_run__``
                    # passes ``-o``); a bare ``--backpack`` over a
                    # ``Main`` unit takes the link path with no output
                    # name, which is not the recorded shape.
                    link = ["-o", stem] if stem in ("bktrirun",
                                                    "bktriexit") else []
                    proc = subprocess.run(
                        [ghc] + link + ["--backpack", f"{stem}.bkp",
                                        "-outputdir", f"{stem}.out"],
                        stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                        cwd=tmp, timeout=120)
                    want_rc = _fixture_int(stem, "compile.rc")
                    want = (_fixture(stem, "compile.stdout")
                            + _fixture(stem, "compile.stderr"))
                    self.assertEqual(proc.returncode, want_rc, stem)
                    self.assertEqual(proc.stdout, want, stem)

    def test_run_programs_match_live_stock(self):
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no GHC available for live stock parity")
        for stem, want_rc in (("bktrirun", 0), ("bktriexit", 3)):
            with self.subTest(recipe=stem):
                with tempfile.TemporaryDirectory(
                        prefix="bkpparity-") as tmp:
                    recipe = Path(tmp) / f"{stem}.bkp"
                    recipe.write_bytes(_fixture(stem, "bkp"))
                    comp = subprocess.run(
                        [ghc, "-o", stem, "--backpack", f"{stem}.bkp",
                         "-outputdir", f"{stem}.out"],
                        stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                        cwd=tmp, timeout=120)
                    self.assertEqual(comp.returncode, 0, stem)
                    prog = subprocess.run(
                        [f"./{stem}"], stdout=subprocess.PIPE,
                        stderr=subprocess.PIPE, cwd=tmp, timeout=60)
                    self.assertEqual(prog.returncode, want_rc, stem)
                    self.assertEqual(
                        prog.stdout, _fixture(stem, "run.stdout"), stem)


if __name__ == "__main__":
    unittest.main()
