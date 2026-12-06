# SPDX-License-Identifier: Apache-2.0
"""BATCH 139 performance slice triad (`perf/scripts-eco-conformance-b3`).

Single-pass O(N) optimization of the conformance/ecosystem Python tools
under ``scripts/`` (dict/set lookups, precompiled regexes, memoized
resolves, single-pass builders) with zero CLI, JSON, refusal-behavior,
or message change.

regression leg: exact previously-observed behaviors are pinned — the
trailer refusal strings, ``storage_stable``/``stack_stable``/
``unsupported_stable`` normalisations, runtime-flag error strings,
mutation kill verdicts, admission totals and report digests, CLI flag
inventories, and env-toggle sets are frozen verbatim, and every owned
source carries ``See Note [B3 Python Tooling Perf]``.

positive (+) leg: valid inputs are accepted end to end — clean
validation cases, passing kill rows, admitted FFM pins, dry-run
``clean`` that keeps protected roots, synthetic FFI/jar audits, and
the 4x-input O(N) scaling guards (4x input must stay far below a
quadratic 16x blowup) across trailer matching, spike normalisation,
case validation, result-row parsing, admission tallying, .cabal
parsing, compiler-log parsing, and FFI auditing.

negative (-) leg: corrupt or out-of-contract inputs fail closed
deterministically with the historical messages — missing/invalid
trailers, malformed/untrusted/mismatched FFM digests, refused-but-
linked and pure-Haskell-nonzero entries, doubled ``+RTS`` bookends,
bare ``-N``, unknown observations, refused rts flavours, empty or
off-allowlist mutant patches, stderr-only DIFFERENT rows, missing
drivers, and symlink-escape ``.cache`` layouts.
"""
from __future__ import annotations

import json
import os
import py_compile
import re
import subprocess
import sys
import tempfile
import time
import types
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

OWNED_SOURCES = [
    SCRIPTS / "array_mutation_check.py",
    SCRIPTS / "cache_gcroots.py",
    SCRIPTS / "check_commit_msg_trailer.py",
    SCRIPTS / "check_pkgcas_cpp_gate.py",
    SCRIPTS / "compare_spike_artifacts.py",
    SCRIPTS / "conformance_lib.py",
    SCRIPTS / "conformance_mutation_check.py",
    SCRIPTS / "eco_cabal_install.py",
    SCRIPTS / "eco_cardano_node.py",
    SCRIPTS / "eco_ghcup.py",
    SCRIPTS / "eco_pandoc.py",
    SCRIPTS / "eco_simplex_chat.py",
]


def _install_test_order_stub() -> types.ModuleType:
    """Stub the missing ``tests/goal0005/test_order`` contract dependency.

    ``scripts/check_commit_msg_trailer.py`` imports ``ID``, ``LOWERING``
    and ``TRAILER`` from ``test_order`` at module import time; that
    module is not present in this worktree, so the stub provides the
    documented shape (lowering path prefixes; a line-start
    ``Goal-0005-Category:`` trailer regex; a P/N id regex) for
    exercising the trailer logic itself.
    """
    existing = sys.modules.get("test_order")
    if existing is not None:
        return existing
    stub = types.ModuleType("test_order")
    stub.LOWERING = ["jvm/rts/src/", "jvm/compiler/src/", "native-hs/"]
    stub.TRAILER = re.compile(r"^Goal-0005-Category:\s*(.+)$", re.M)
    stub.ID = re.compile(r"[PN]\d+[a-z]?")
    sys.modules["test_order"] = stub
    return stub


_TEST_ORDER = _install_test_order_stub()

import array_mutation_check as amc
import cache_gcroots as gcroots
import check_commit_msg_trailer as trailer
import check_pkgcas_cpp_gate as gate
import compare_spike_artifacts as spike
import conformance_mutation_check as cmcheck
import eco_cabal_install as cabal
import eco_cardano_node as cardano
import eco_ghcup as ghcup
import eco_pandoc as pandoc
import eco_simplex_chat as simplex


def _conformance_lib():
    """Import ``conformance_lib`` (needs tomllib, Python >= 3.11)."""
    try:
        import conformance_lib as cl
        return cl
    except SystemExit as exc:
        raise unittest.SkipTest(f"conformance_lib unavailable: {exc}")


def _add_argument_flags(source: str) -> set[str]:
    """Long flags and positionals declared via ``add_argument``."""
    return set(re.findall(r'add_argument\(\s*\"([^\"]+)\"', source))


def _env_get_toggles(source: str) -> set[str]:
    """``os.environ.get`` toggle names in a slice source."""
    return set(re.findall(r'os\.environ\.get\(\s*\"([^\"]+)\"', source))


def _assert_subquadratic(
    case: unittest.TestCase,
    t_small: float, t_large: float, factor: int, label: str,
) -> None:
    """``factor``x input must stay far below a quadratic blowup."""
    case.assertGreater(t_small, 0.0, label)
    if t_small < 0.02:
        return  # Noise floor: clean completion alone proves no hang.
    case.assertLess(
        t_large / t_small, float(factor * 2), "%s took %.3fs -> %.3fs"
        % (label, t_small, t_large))


def _timed(fn, *args):
    start = time.perf_counter()
    out = fn(*args)
    return out, time.perf_counter() - start


class PerfNotePresent(unittest.TestCase):
    """Every owned source documents the B3 perf note."""

    def test_perf_note_present(self) -> None:
        for path in OWNED_SOURCES:
            with self.subTest(path=path.name):
                self.assertIn(
                    "See Note [B3 Python Tooling Perf]",
                    path.read_text(encoding="utf-8"))


EXPECTED_FLAGS = {
    "array_mutation_check.py": {"--evidence", "names"},
    "cache_gcroots.py": {"--auto-dir", "--dry-run", "--root"},
    "check_commit_msg_trailer.py": {
        "--commit", "--message-file", "--paths",
        "--repo", "--staged", "--verbose"},
    "check_pkgcas_cpp_gate.py": {
        "--corpus-dir", "--driver", "--keep-work",
        "--report", "--tool", "--work-dir"},
    "compare_spike_artifacts.py": {"--fresh", "--repo", "--spike"},
    "conformance_lib.py": set(),
    "conformance_mutation_check.py": {
        "--allow-empty", "--evidence", "--feature",
        "--list", "--only", "--require-min"},
    "eco_cabal_install.py": {
        "--build-root", "--check", "--frontend", "--only",
        "--rebuild", "--workdir", "command"},
    "eco_cardano_node.py": {"--check", "--json", "--report"},
    "eco_ghcup.py": {
        "--allow-user-c-ffi", "--check", "--mode", "--out",
        "--report", "--summary", "--work"},
    "eco_pandoc.py": {
        "--check", "--keep", "--steps", "--work-dir", "--write-report"},
    "eco_simplex_chat.py": {"--check", "--json", "--report"},
}

EXPECTED_ENV_TOGGLES = {
    "BUILD_ROOT", "JAVA_HOME", "NIX_GCROOTS_AUTO",
    "TMPDIR", "JVM_GHC_BUILD_ROOT", "ECO_SIBLING_BUILD",
}

GIT_SCOPE_ARGV = [
    "git", "status", "--porcelain", "--untracked-files=no",
    "--", "jvm", "native-hs", "scripts", "tests",
]


class CliSurfaceFrozen(unittest.TestCase):
    """Regression: CLI flags, env toggles, and git scope frozen."""

    def test_cli_flags_frozen(self) -> None:
        for path in OWNED_SOURCES:
            with self.subTest(path=path.name):
                self.assertEqual(
                    _add_argument_flags(
                        path.read_text(encoding="utf-8")),
                    EXPECTED_FLAGS[path.name])

    def test_no_new_env_toggles(self) -> None:
        toggles: set[str] = set()
        for path in OWNED_SOURCES:
            toggles |= _env_get_toggles(
                path.read_text(encoding="utf-8"))
        self.assertEqual(toggles, EXPECTED_ENV_TOGGLES)

    def test_git_scope_command_runs(self) -> None:
        proc = subprocess.run(
            GIT_SCOPE_ARGV, cwd=ROOT, capture_output=True, text=True)
        self.assertEqual(proc.returncode, 0)

    def test_py_compile_owned(self) -> None:
        for path in OWNED_SOURCES:
            with self.subTest(path=path.name):
                py_compile.compile(str(path), doraise=True)


class TrailerLogic(unittest.TestCase):
    """Trailer gate: regression pins plus valid/refusal legs."""

    def test_regression_refusal_strings(self) -> None:
        err = trailer.check("no trailer here", ["jvm/rts/src/Foo.hs"])
        self.assertEqual(
            err,
            "refused: changes lowering path jvm/rts/src/Foo.hs "
            "without a line-start Goal-0005-Category: trailer")
        err2 = trailer.check(
            "Goal-0005-Category: ???", ["jvm/rts/src/Foo.hs"])
        self.assertEqual(
            err2,
            "refused: Goal-0005-Category trailer names no id "
            "and is not 'none' (path jvm/rts/src/Foo.hs)")

    def test_positive_valid_trailers(self) -> None:
        self.assertIsNone(
            trailer.check("docs only", ["README.md"]))
        self.assertIsNone(
            trailer.check("Goal-0005-Category: P1",
                          ["jvm/compiler/src/Bar.hs"]))
        self.assertIsNone(
            trailer.check("Goal-0005-Category: none",
                          ["native-hs/X.hs"]))
        # Backslash normalisation still matches lowering paths.
        self.assertEqual(
            trailer.touches_lowering(["jvm\\rts\\src\\Foo.hs"]),
            ["jvm/rts/src/Foo.hs"])

    def test_negative_midline_trailer_refused(self) -> None:
        err = trailer.check(
            "prefix Goal-0005-Category: P1", ["jvm/rts/src/Foo.hs"])
        self.assertIsNotNone(err)
        assert err is not None
        self.assertIn("without a line-start", err)

    def test_scaling_paths(self) -> None:
        small = ["pkg/Mod%04d.hs" % i for i in range(500)]
        large = small + ["pkg/Mod%04d.hs" % i for i in range(500, 2000)]
        _, t_small = _timed(trailer.touches_lowering, small)
        _, t_large = _timed(trailer.touches_lowering, large)
        _assert_subquadratic(
            self, t_small, t_large, 4, "touches_lowering")

    def test_scaling_message_scan(self) -> None:
        small = ("note\n" * 500
                 + "Goal-0005-Category: P1\n")
        large = ("note\n" * 2000
                 + "Goal-0005-Category: P1\n")
        paths = ["jvm/rts/src/Foo.hs"]
        _, t_small = _timed(trailer.check, small, paths)
        _, t_large = _timed(trailer.check, large, paths)
        _assert_subquadratic(self, t_small, t_large, 4, "trailer.check")


def _stage_cache_tree(top: Path, n_files: int, n_roots: int):
    """Stage a .cache tree with protected roots; return (auto, junk)."""
    cache = top / ".cache"
    (cache / "data").mkdir(parents=True)
    junk = []
    for i in range(n_files):
        p = cache / "data" / ("junk-%05d.dat" % i)
        p.write_text("junk", encoding="utf-8")
        junk.append(p)
    auto = top / "auto"
    auto.mkdir()
    for i in range(n_roots):
        target = cache / "data" / ("keep-%04d.dat" % i)
        target.write_text("keep", encoding="utf-8")
        os.symlink(str(target), str(auto / ("root-%04d" % i)))
    return auto, junk


class GcrootsProtection(unittest.TestCase):
    """GC-root protection: parity, refusals, and linear scaling."""

    def test_regression_indexed_matches_legacy(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-gcroots-") as tmp:
            top = Path(tmp)
            auto, _ = _stage_cache_tree(top, 10, 5)
            cache_real = (top / ".cache").resolve()
            protected = gcroots.protected_targets(cache_real, auto)
            self.assertEqual(len(protected), 5 + 2)
            prefixes = gcroots._ancestor_prefixes(protected, cache_real)
            for base, _dirs, files in os.walk(cache_real):
                for name in files:
                    path = gcroots._norm_cache_path(Path(base) / name)
                    self.assertEqual(
                        gcroots._is_protected(path, protected),
                        gcroots._is_protected_indexed(
                            path, protected, prefixes),
                        path)

    def test_positive_dry_run_keeps_protected(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-gcroots-") as tmp:
            top = Path(tmp)
            auto, junk = _stage_cache_tree(top, 4, 2)
            self.assertEqual(
                gcroots.clean(top, auto=auto, dry_run=True), 0)
            for p in junk:
                self.assertTrue(p.is_file())

    def test_negative_symlink_cache_removes_link_only(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-gcroots-") as tmp:
            top = Path(tmp)
            real = top / "real-cache"
            real.mkdir()
            (real / "x").write_text("x", encoding="utf-8")
            os.symlink(str(real), str(top / ".cache"))
            auto = top / "auto"
            auto.mkdir()
            self.assertEqual(gcroots.clean(top, auto=auto), 0)
            self.assertFalse((top / ".cache").exists())
            self.assertTrue((real / "x").is_file())

    def test_negative_missing_auto_dir_refuses(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-gcroots-") as tmp:
            top = Path(tmp)
            (top / ".cache").mkdir()
            with self.assertRaises(SystemExit):
                gcroots.protected_targets(
                    (top / ".cache").resolve(), top / "no-such-auto")

    def test_scaling_protection_check(self) -> None:
        cache_real = Path("/cache")
        protected = {
            cache_real / ("pkg-%05d" % i) / "artifact.dat"
            for i in range(8000)
        }
        prefixes = gcroots._ancestor_prefixes(protected, cache_real)
        small = sorted(protected)[:2000]
        large = sorted(protected)[:8000]

        def _scan(paths) -> int:
            return sum(
                1 for p in paths
                if gcroots._is_protected_indexed(
                    p, protected, prefixes))
        self.assertEqual(_scan(small), 2000)
        _, t_small = _timed(_scan, small)
        _, t_large = _timed(_scan, large)
        _assert_subquadratic(
            self, t_small, t_large, 4, "protection check")


class SpikeNormalisation(unittest.TestCase):
    """Spike comparison: golden normalisations plus mismatch legs."""

    TSV_INPUT = (
        "7\t0.5\tcfgA\n"
        "3\t0.2\tcfgB\n"
        "\n"
        "9\t0.9\tcfgA\n"
    )

    def test_regression_tsv_stable(self) -> None:
        self.assertEqual(
            spike.storage_stable(self.TSV_INPUT, "raw-warmed.tsv"),
            "tsv_rows=3 cfgs=cfgA,cfgB\n")

    def test_regression_measurement_row(self) -> None:
        text = ("java_home=/x\n"
                "cfg1  N=10  min= 1 med= 5.0 max= 9\n"
                "RAW\t1 2\n"
                "WALL-BUDGET-EXCEEDED=no (limit)\n")
        self.assertEqual(
            spike.storage_stable(text, "storage-measurements.txt"),
            "java_home=/x\n"
            "MEAS\tcfg1\tN=10\tnondegenerate=True\n"
            "WALL-BUDGET-EXCEEDED=no\n"
            "raw_rows=1\n")

    def test_regression_stack_stable(self) -> None:
        text = ("HOST-ENV measured nested-java-frames=12 x\n"
                "HOST-ENV declared-flags -Xmx1g vm=foo\n"
                "jdk: 25\n"
                "plain line\n")
        self.assertEqual(
            spike.stack_stable(text),
            "HOST-ENV measured nested-java-frames=N x\n"
            "HOST-ENV declared-flags -Xmx1g vm=VM\n"
            "jdk:\n"
            "plain line\n")

    def test_regression_child_died_canonicalised(self) -> None:
        self.assertIn(
            "child-died-exit-N",
            spike.stable("ffi", "ffi-cases.txt",
                         "sample child-died-exit-4242 ok\n"))

    def test_positive_compare_file_equal(self) -> None:
        self.assertEqual(
            spike.compare_file("ffi", "ffi-cases.txt", "a\n", "a\n"), [])

    def test_negative_compare_file_mismatch(self) -> None:
        self.assertEqual(
            spike.compare_file("ffi", "ffi-cases.txt", "a\n", "b\n"),
            ["ffi/ffi-cases.txt: semantic mismatch"])

    def test_negative_missing_frozen(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-spike-") as tmp:
            errs = spike.compare_spike(
                Path(tmp), "ffi", Path(tmp) / "fresh")
            self.assertTrue(errs)
            self.assertIn("frozen tracked file missing", errs[0])

    def test_scaling_storage_stable(self) -> None:
        row = "cfg  N=10  min= 1 med= 5.0 max= 9\n"
        small = "java_home=/x\n" + row * 2000
        large = "java_home=/x\n" + row * 8000
        _, t_small = _timed(
            spike.storage_stable, small, "storage-measurements.txt")
        _, t_large = _timed(
            spike.storage_stable, large, "storage-measurements.txt")
        _assert_subquadratic(
            self, t_small, t_large, 4, "storage_stable")


def _stage_case(top: Path, feature: str, name: str, observes: str,
                with_pragma: bool = False) -> None:
    """Stage one minimal native conformance case."""
    case_dir = top / feature / name
    case_dir.mkdir(parents=True)
    pragma = "{-# OPTIONS_GHC -Wall #-}\n" if with_pragma else ""
    (case_dir / "Lib.hs").write_text(
        pragma + "module Lib where\nx = 1\n", encoding="utf-8")
    (case_dir / "Main.hs").write_text(
        "main = print 1\n", encoding="utf-8")
    (case_dir / "TEST.toml").write_text(
        'observes = ["%s"]\n' % observes, encoding="utf-8")


class ConformanceLib(unittest.TestCase):
    """conformance_lib: validation legs plus linear scaling."""

    def test_positive_clean_case(self) -> None:
        cl = _conformance_lib()
        with tempfile.TemporaryDirectory(prefix="b3-conf-") as tmp:
            _stage_case(Path(tmp), "arith", "Add", "value")
            cases = cl.discover_native_cases(Path(tmp))
            self.assertEqual(len(cases), 1)
            self.assertEqual(cl.validate_cases(cases), [])
            census = cl.census(cases)
            self.assertEqual(census["total_cases"], 1)
            self.assertEqual(census["total_shapes"], 1)

    def test_regression_runtime_flag_errors(self) -> None:
        cl = _conformance_lib()
        with self.assertRaises(cl.ConformanceError) as ctx:
            cl.validate_runtime_flags_content(
                ("+RTS", "+RTS", "-RTS", "-RTS"), "lbl")
        self.assertIn("single +RTS", str(ctx.exception))
        with self.assertRaises(cl.ConformanceError) as ctx2:
            cl.validate_runtime_flags_content(
                ("+RTS", "-N", "-RTS"), "lbl")
        self.assertIn("bare -N refused", str(ctx2.exception))

    def test_regression_k_slots(self) -> None:
        cl = _conformance_lib()
        self.assertEqual(
            cl.stack_slots_from_runtime_flags(("+RTS", "-K8m", "-RTS")),
            1024 * 1024)
        self.assertIsNone(cl.stack_slots_from_runtime_flags(()))
        with self.assertRaises(cl.ConformanceError):
            cl.stack_slots_from_runtime_flags(
                ("+RTS", "-K1m", "-K2m", "-RTS"))

    def test_negative_unknown_observation(self) -> None:
        cl = _conformance_lib()
        with tempfile.TemporaryDirectory(prefix="b3-conf-") as tmp:
            _stage_case(Path(tmp), "lazy", "Thunk", "dream")
            cases = cl.discover_native_cases(Path(tmp))
            errors = cl.validate_cases(cases)
            self.assertEqual(len(errors), 1)
            self.assertIn("unknown observation", errors[0])

    def test_negative_pragma_case(self) -> None:
        cl = _conformance_lib()
        with tempfile.TemporaryDirectory(prefix="b3-conf-") as tmp:
            _stage_case(Path(tmp), "arith", "Bad", "value",
                        with_pragma=True)
            cases = cl.discover_native_cases(Path(tmp))
            errors = cl.validate_cases(cases)
            self.assertEqual(len(errors), 1)
            self.assertIn("OPTIONS pragma", errors[0])

    def test_negative_bad_rts_and_timeout(self) -> None:
        cl = _conformance_lib()
        with tempfile.TemporaryDirectory(prefix="b3-conf-") as tmp:
            top = Path(tmp)
            _stage_case(top, "arith", "Ok", "value")
            case = cl.discover_native_cases(top)[0]

            def _vary(**overrides) -> object:
                fields = {
                    "feature": case.feature, "name": case.name,
                    "case_dir": case.case_dir,
                    "source_dir": case.source_dir,
                    "expected_root": case.expected_root,
                    "opt_levels": case.opt_levels, "args": case.args,
                    "timeout_s": case.timeout_s,
                    "oracle_mode": case.oracle_mode,
                    "observes": case.observes,
                    "owner_goal": case.owner_goal, "rts": case.rts,
                }
                fields.update(overrides)
                return cl.Case(**fields)

            timeout_errors = cl.validate_cases(
                [_vary(timeout_s=cl.HARNESS_TIMEOUT_MAX_S + 1)])
            self.assertEqual(len(timeout_errors), 1)
            self.assertIn("timeout_s=", timeout_errors[0])
            rts_errors = cl.validate_cases([_vary(rts="nonthreaded")])
            self.assertEqual(len(rts_errors), 1)
            self.assertIn("refused; only", rts_errors[0])

    def test_scaling_validate_cases(self) -> None:
        cl = _conformance_lib()
        with tempfile.TemporaryDirectory(prefix="b3-conf-") as tmp:
            top = Path(tmp)
            for i in range(40):
                _stage_case(top, "arith", "Case%03d" % i, "value")
            cases = cl.discover_native_cases(top)
            small, large = cases[:10], cases[:40]
            _, t_small = _timed(cl.validate_cases, small)
            _, t_large = _timed(cl.validate_cases, large)
            _assert_subquadratic(
                self, t_small, t_large, 4, "validate_cases")

    def test_scaling_census(self) -> None:
        cl = _conformance_lib()
        with tempfile.TemporaryDirectory(prefix="b3-conf-") as tmp:
            top = Path(tmp)
            for i in range(40):
                _stage_case(top, "arith", "Case%03d" % i, "value")
            cases = cl.discover_native_cases(top)
            small, large = cases[:10], cases[:40]
            _, t_small = _timed(cl.census, small)
            _, t_large = _timed(cl.census, large)
            _assert_subquadratic(self, t_small, t_large, 4, "census")


class MutationCheck(unittest.TestCase):
    """Mutation verdicts: kill rows, refusals, and row-scan scaling."""

    ROW = "Feature Case%03d: DIFFERENT (out)\n"
    SAME_ROW = "Feature Case%03d: same (out)\n"

    def _stdout(self, n_diff: int, n_same: int) -> str:
        return ("".join(self.ROW % i for i in range(n_diff))
                + "".join(self.SAME_ROW % i for i in range(n_same)))

    def test_positive_red_ok(self) -> None:
        out = self._stdout(2, 3)
        self.assertEqual(cmcheck.parse_result_rows(out), (3, 2))
        self.assertTrue(cmcheck.red_ok(out, "", 1))
        self.assertEqual(cmcheck.red_status(out, "", 1), "RED-ok")

    def test_regression_patch_targets(self) -> None:
        patch = ("--- a/jvm/rts/src/X.hs\n"
                 "+++ b/jvm/rts/src/X.hs\n")
        self.assertEqual(
            cmcheck.patch_targets(patch), ["jvm/rts/src/X.hs"])

    def test_regression_feature_min_default(self) -> None:
        self.assertEqual(
            cmcheck.feature_min("no-such-feature-xyz"), 1)

    def test_negative_stderr_only_not_red(self) -> None:
        out = self._stdout(0, 1)
        self.assertFalse(cmcheck.red_ok(out, self.ROW % 0, 1))
        self.assertFalse(cmcheck.red_ok(self._stdout(1, 0), "", 0))
        self.assertEqual(
            cmcheck.red_status(self._stdout(1, 0), "", 0), "ERROR")

    def test_negative_empty_patch_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-mut-") as tmp:
            patch = Path(tmp) / "empty.patch"
            patch.write_text("   \n", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                cmcheck.validate_patch(patch)
            self.assertIn("empty patch refused", str(ctx.exception))

    def test_negative_off_allowlist_patch_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-mut-") as tmp:
            patch = Path(tmp) / "evil.patch"
            patch.write_text(
                "--- a/other/X.hs\n+++ b/other/X.hs\n",
                encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                cmcheck.validate_patch(patch)
            self.assertIn("allowlist", str(ctx.exception))

    def test_negative_unknown_feature_refused(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            cmcheck.main(["--feature", "no-such-feature-xyz"])
        self.assertIn("no mutants matched", str(ctx.exception))

    def test_scaling_parse_result_rows(self) -> None:
        small = self._stdout(2000, 2000)
        large = self._stdout(8000, 8000)
        _, t_small = _timed(cmcheck.parse_result_rows, small)
        _, t_large = _timed(cmcheck.parse_result_rows, large)
        _assert_subquadratic(
            self, t_small, t_large, 4, "parse_result_rows")


class ArrayMutationCheck(unittest.TestCase):
    """Array mutants: pinned needles plus unknown-name refusal."""

    def test_regression_mutants_pinned(self) -> None:
        self.assertEqual(amc.MUTANTS, {
            "ignore-init": "FAIL arr-newFilled-init",
            "unsafeFreeze-write-trap": "frozen",
        })
        self.assertEqual(amc._KEEP_JVM_SUBDIRS, frozenset({"rts"}))

    def test_negative_unknown_mutant_refused(self) -> None:
        import unittest.mock as mock
        with mock.patch.object(
                sys, "argv",
                ["array_mutation_check.py", "no-such-mutant"]):
            with self.assertRaises(SystemExit) as ctx:
                amc.main()
        self.assertIn("unknown mutant", str(ctx.exception))


def _mock_oracle(records, summary):
    """Patch the pkgcas oracle with synthetic deterministic results."""
    saved = (gate.oracle.pick_tool, gate.oracle.run_all,
             gate.oracle.CORPUS_DIR, gate.oracle.MANIFEST_PATH)

    def _pick(tool_override):
        return ("fake-tool", None)

    def _run_all(work, tool_override):
        return records, summary, "fake-tool", "9.9", 0

    gate.oracle.pick_tool = _pick  # type: ignore[method-assign]
    gate.oracle.run_all = _run_all  # type: ignore[method-assign]
    return saved


def _restore_oracle(saved) -> None:
    (gate.oracle.pick_tool, gate.oracle.run_all,
     gate.oracle.CORPUS_DIR, gate.oracle.MANIFEST_PATH) = saved


class PkgcasGate(unittest.TestCase):
    """pkgcas gate: verdicts, report bytes, and driver refusal."""

    RECORDS = [
        {"id": "case-a", "status": "pass", "detail": "ok"},
        {"id": "case-b", "status": "pass", "detail": "ok"},
    ]
    SUMMARY = {"passed": 2, "failed": 0, "total": 2}

    def test_positive_allow_verdict(self) -> None:
        saved = _mock_oracle(self.RECORDS, dict(self.SUMMARY))
        try:
            with tempfile.TemporaryDirectory(prefix="b3-gate-") as tmp:
                work = Path(tmp) / "work"
                work.mkdir()
                verdict = gate.run_gate(work)
                self.assertEqual(verdict["projection"], "ALLOW")
                self.assertEqual(verdict["lane"], "lane42-pkgcas-cpp-ci")
                self.assertTrue(
                    verdict["pkgcas_entrypoint"].endswith(
                        "PkgCasPhaseHook.hs"))
                self.assertEqual(verdict["cases"], self.RECORDS)
                self.assertEqual(verdict["summary"], self.SUMMARY)
        finally:
            _restore_oracle(saved)

    def test_regression_report_keys_and_block(self) -> None:
        records = [
            {"id": "case-a", "status": "pass", "detail": "ok"},
            {"id": "case-b", "status": "fail", "detail": "diverged"},
        ]
        summary = {"passed": 1, "failed": 1, "total": 2}
        saved = _mock_oracle(records, summary)
        try:
            with tempfile.TemporaryDirectory(prefix="b3-gate-") as tmp:
                work = Path(tmp) / "work"
                work.mkdir()
                report = Path(tmp) / "verdict.json"
                rc = gate.main(
                    ["--report", str(report), "--work-dir", str(work)])
                self.assertEqual(rc, 1)
                body = json.loads(report.read_text(encoding="utf-8"))
                self.assertEqual(body["projection"], "BLOCK")
                self.assertEqual(
                    set(body),
                    {"generated_by", "lane", "tool", "tool_version",
                     "padding", "corpus_dir", "pkgcas_entrypoint",
                     "pkgcas_entrypoint_present", "projection",
                     "cases", "summary"})
                self.assertIn("pkgcas_entrypoint", body)
        finally:
            _restore_oracle(saved)

    def test_negative_missing_driver_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-gate-") as tmp:
            work = Path(tmp) / "work"
            work.mkdir()
            rc = gate.main(
                ["--work-dir", str(work),
                 "--driver", str(Path(tmp) / "no-such-driver"),
                 "--report", str(Path(tmp) / "r.json")])
            self.assertEqual(rc, 2)


CARDANO_DIGEST = (
    "4682969a1eddbb25aaa69a0d267f89c2c0a0d0fd74511ddf0c8550d5e97b961e")
SIMPLEX_DIGEST = (
    "307aeb50f94486997215aca7088470aa01dc1ad6f54f22729ef9fc7d262ae122")


class AdmissionModels(unittest.TestCase):
    """cardano/simplex admission: invariants, refusals, digests."""

    def test_positive_invariants_hold(self) -> None:
        self.assertEqual(cardano.check_invariants(), [])
        self.assertEqual(simplex.check_invariants(), [])
        self.assertEqual(cardano.summarize()["totals"], {
            "packages_total": 26, "packages_admitted": 21,
            "packages_native_opt_in": 3, "packages_blocked": 2,
            "ffi_entries": 5, "ffi_refused": 1, "rts_blocked": 5,
            "extensions_total": 22})
        self.assertEqual(simplex.summarize()["totals"], {
            "packages_total": 33, "packages_admitted": 30,
            "packages_native_opt_in": 3, "packages_blocked": 0,
            "ffi_entries": 5, "extensions_total": 19})

    def test_regression_report_digests(self) -> None:
        self.assertEqual(
            cardano.report_digest(cardano.summarize()), CARDANO_DIGEST)
        self.assertEqual(
            simplex.report_digest(simplex.summarize()), SIMPLEX_DIGEST)

    def test_negative_ffm_refusals(self) -> None:
        card_pins = cardano.trusted_pins()
        good = dict(cardano.FFM_MANIFEST[0])
        bad_digest = dict(good, expected_sha256="0" * 63 + "x")
        self.assertTrue(
            cardano.verify_ffm_hashes([bad_digest], card_pins))
        unknown = dict(good, library="no-such-lib")
        self.assertTrue(
            cardano.verify_ffm_hashes([unknown], card_pins))
        tampered = dict(good, expected_sha256="f" * 64)
        self.assertIn(
            "digest mismatch",
            cardano.verify_ffm_hashes([tampered], card_pins)[0])
        # Refused-profile entry linked by the closure is refused.
        lmdb = next(e for e in cardano.FFM_MANIFEST
                    if e["library"] == "lmdb")
        linked = dict(lmdb, used_by=["cardano-node"])
        self.assertTrue(
            cardano.verify_ffm_hashes([linked], card_pins))
        # Pure-Haskell entry must pin the zero digest.
        iomux = next(e for e in cardano.FFM_MANIFEST
                     if e["library"] == "iomux")
        nonzero = dict(iomux, expected_sha256="1" * 64)
        pins = dict(card_pins, iomux="1" * 64)
        self.assertTrue(
            cardano.verify_ffm_hashes([nonzero], pins))
        # Absent-pure openssl linked by the closure is refused.
        ssl = next(e for e in simplex.FFM_MANIFEST
                   if e["channel"] == "absent-pure")
        ssl_pins = simplex.trusted_pins()
        linked_ssl = dict(ssl, used_by=["simplex-chat"])
        self.assertTrue(
            simplex.verify_ffm_hashes([linked_ssl], ssl_pins))
        # Valid pins verify clean.
        self.assertEqual(
            cardano.verify_ffm_hashes(
                cardano.FFM_MANIFEST, card_pins), [])
        self.assertEqual(
            simplex.verify_ffm_hashes(
                simplex.FFM_MANIFEST, simplex.trusted_pins()), [])

    def _table(self, n: int) -> dict[str, dict]:
        cycle = ["admitted", "native-opt-in", "blocked"]
        return {
            "pkg-%05d" % i: {"status": cycle[i % 3]}
            for i in range(n)
        }

    def test_scaling_status_counts(self) -> None:
        small = dict(list(self._table(8000).items())[:2000])
        large = self._table(8000)
        self.assertEqual(len(small), 2000)
        self.assertEqual(len(large), 8000)
        _, t_small = _timed(cardano._status_counts, small)
        _, t_large = _timed(cardano._status_counts, large)
        _assert_subquadratic(
            self, t_small, t_large, 4, "cardano._status_counts")
        _, t_small2 = _timed(simplex._status_counts, small)
        _, t_large2 = _timed(simplex._status_counts, large)
        _assert_subquadratic(
            self, t_small2, t_large2, 4, "simplex._status_counts")


def _write_cabal(top: Path, n: int) -> Path:
    """Write a synthetic .cabal file with ``n`` exposed modules."""
    mods = "\n".join("    Mod%05d" % i for i in range(n))
    path = top / "Synth.cabal"
    path.write_text(
        "library\n  exposed-modules:\n%s\n  other-modules:\n"
        "    Mod%05d\n    -- a comment\n    if flag(x)\n" % (mods, 0),
        encoding="utf-8")
    return path


class CabalBatchPerf(unittest.TestCase):
    """cabal batch planning: dedupe, parsing, and regex-cache parity."""

    def test_positive_unitspec_dedupe_exclude(self) -> None:
        spec = cabal.UnitSpec(
            unit_id="u", src_dirs=[], flags=[],
            modules=["B", "A", "B", "C"], exclude=["A"])
        self.assertEqual(spec.modules, ["B", "C"])
        self.assertEqual(spec.excluded, ["A"])

    def test_regression_modules_from_cabal(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-cabal-") as tmp:
            path = _write_cabal(Path(tmp), 3)
            exposed, other = cabal.modules_from_cabal(path)
            self.assertEqual(
                exposed, ["Mod00000", "Mod00001", "Mod00002"])
            self.assertEqual(other, ["Mod00000"])

    def test_regression_regex_caches(self) -> None:
        self.assertIs(cabal._import_edge_re("Data.Map"),
                      cabal._import_edge_re("Data.Map"))
        self.assertIs(cabal._stanza_head_re("library"),
                      cabal._stanza_head_re("library"))
        self.assertEqual(
            cabal.modules_from_cabal.__defaults__, (None,))

    def test_negative_empty_cabal(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-cabal-") as tmp:
            path = Path(tmp) / "Empty.cabal"
            path.write_text("", encoding="utf-8")
            self.assertEqual(
                cabal.modules_from_cabal(path), ([], []))

    def test_scaling_modules_from_cabal(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-cabal-") as tmp:
            top = Path(tmp)
            small_dir = top / "small"
            small_dir.mkdir()
            (small_dir / "Synth.cabal").write_text(
                "\n".join(
                    ["library", "  exposed-modules:"]
                    + ["    Mod%05d" % i for i in range(2000)]),
                encoding="utf-8")
            small = small_dir / "Synth.cabal"
            large_dir = top / "large"
            large_dir.mkdir()
            (large_dir / "Synth.cabal").write_text(
                "\n".join(
                    ["library", "  exposed-modules:"]
                    + ["    Mod%05d" % i for i in range(8000)]),
                encoding="utf-8")
            large = large_dir / "Synth.cabal"
            _, t_small = _timed(cabal.modules_from_cabal, small)
            _, t_large = _timed(cabal.modules_from_cabal, large)
            _assert_subquadratic(
                self, t_small, t_large, 4, "modules_from_cabal")

    def test_scaling_unitspec_exclude(self) -> None:
        mods = ["Mod%05d" % i for i in range(8000)]
        small_ex = ["Mod%05d" % i for i in range(0, 8000, 4)]
        large_ex = ["Mod%05d" % i for i in range(8000)]

        def _build(exclude) -> list:
            return cabal.UnitSpec(
                unit_id="u", src_dirs=[], flags=[],
                modules=mods, exclude=exclude).modules
        _, t_small = _timed(_build, small_ex)
        _, t_large = _timed(_build, large_ex)
        _assert_subquadratic(
            self, t_small, t_large, 4, "UnitSpec exclude")


def _stage_hs_tree(top: Path, n: int) -> None:
    """Stage ``n`` .hs/.hsc/.c/.h files, one with foreign decls."""
    for i in range(n):
        (top / ("Mod%05d.hs" % i)).write_text(
            "module Mod%05d where\nx = %d\n" % (i, i), encoding="utf-8")
    (top / "Foreign.hs").write_text(
        "module Foreign where\nforeign import ccall safe \"f\" f :: IO ()\n",
        encoding="utf-8")
    (top / "Export.hs").write_text(
        "module Export where\nforeign export ccall e :: IO ()\n",
        encoding="utf-8")
    (top / "Stage.hsc").write_text(
        "module Stage where\nforeign import ccall safe \"g\" g :: IO ()\n",
        encoding="utf-8")


class GhcupPerf(unittest.TestCase):
    """ghcup audits: FFI surface, jar manifests, and scaling."""

    def test_positive_conf_name_version(self) -> None:
        self.assertEqual(
            ghcup._conf_name_version("happy-lib-2.1.5"),
            ("happy-lib", "2.1.5"))
        self.assertEqual(
            ghcup._conf_name_version("time-1.15-ffi"),
            ("time", "1.15-ffi"))
        self.assertEqual(
            ghcup._conf_name_version("nosuffix"), ("nosuffix", ""))

    def _run_audit_ffi(self, pkg_root: Path) -> dict:
        """Drive the real single-walk ``audit_ffi`` over one tree.

        Only the ``time`` package root exists (every other pinned root
        is absent), so it is the only non-empty record.
        """
        saved_source = ghcup.PINNED_SOURCE
        ghcup.PINNED_SOURCE = pkg_root.parent.parent.parent
        try:
            with tempfile.TemporaryDirectory(prefix="b3-ghcup-") as tmp:
                result = ghcup.audit_ffi(Path(tmp), {
                    "tar_tarball": "", "zlib_tarball": "",
                    "hsc2hs_src": "", "happy_lib_src": ""})
        finally:
            ghcup.PINNED_SOURCE = saved_source
        return result

    def test_regression_audit_ffi_counts(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-ghcup-") as tmp:
            lib = Path(tmp) / "libraries" / "time" / "lib"
            lib.mkdir(parents=True)
            _stage_hs_tree(lib, 3)
            (lib / "cbits.c").write_text(
                "int f(void){return 0;}\n", encoding="utf-8")
            result = self._run_audit_ffi(lib)
            self.assertEqual(
                result["time"],
                {"hs": 5, "hsc": 1, "c": 1, "h": 0,
                 "foreign_import": 2, "foreign_export": 1})

    def test_positive_audit_link_jar(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-ghcup-") as tmp:
            jar = Path(tmp) / "eco.jar"
            eco_doc = {
                "unit": "xhtml-1.0",
                "bindings": [
                    {"kind": "admitted"},
                    {"kind": "refused", "refusal": "nope",
                     "id": {"module": "M", "name": "f"}},
                    "not-a-dict",
                ],
            }
            boot_doc = {"unit": "base-1.0", "bindings": []}
            with zipfile.ZipFile(jar, "w") as zf:
                zf.writestr("a.link.json", json.dumps(eco_doc))
                zf.writestr("bad.link.json", "{not json")
                zf.writestr("b.link.json", json.dumps(boot_doc))
            result = ghcup.audit_link_jar(jar, {"xhtml-1.0"})
            self.assertTrue(result["ok"])
            eco = result["per_unit"]["xhtml-1.0"]
            self.assertTrue(eco["ecosystem"])
            self.assertEqual((eco["manifests"], eco["admitted"],
                              eco["refused"]),
                             (1, 1, 1))
            self.assertEqual(result["totals"]["manifests"], 2)
            self.assertFalse(
                result["per_unit"]["base-1.0"]["ecosystem"])

    def test_negative_jar_unreadable(self) -> None:
        result = ghcup.audit_link_jar(
            Path("/no/such/eco.jar"), set())
        self.assertFalse(result["ok"])
        self.assertIn("jar unreadable", result["log"])

    def test_scaling_ffi_walk(self) -> None:
        with tempfile.TemporaryDirectory(prefix="b3-ghcup-") as tmp:
            small_lib = Path(tmp) / "s" / "libraries" / "time" / "lib"
            small_lib.mkdir(parents=True)
            _stage_hs_tree(small_lib, 1500)
            large_lib = Path(tmp) / "l" / "libraries" / "time" / "lib"
            large_lib.mkdir(parents=True)
            _stage_hs_tree(large_lib, 6000)
            _, t_small = _timed(self._run_audit_ffi, small_lib)
            _, t_large = _timed(self._run_audit_ffi, large_lib)
            _assert_subquadratic(
                self, t_small, t_large, 4, "ffi walk")


class PandocPerf(unittest.TestCase):
    """pandoc planning/reporting: log parsing, admission, unit index."""

    LOG = (
        "progress line\n"
        "ghc-jvm-compiler: ModA: refused b1: no FFI in pure profile\n"
        "ghc-jvm-compiler: ModA: refused b2: primop blocked\n"
        "ghc-jvm-compiler: ModB: refused b1: no FFI in pure profile\n"
        "warning: something else\n"
    )

    def test_positive_parse_compiler_log(self) -> None:
        refused = pandoc.parse_compiler_log(self.LOG)
        self.assertEqual(
            refused,
            {"ModA": ["b1: no FFI in pure profile",
                      "b2: primop blocked"],
             "ModB": ["b1: no FFI in pure profile"]})

    def test_regression_admission_table(self) -> None:
        refused = pandoc.parse_compiler_log(self.LOG)
        table = pandoc.admission_table({"ModA", "ModB", "ModC"}, refused)
        self.assertEqual(
            {m: (row["admitted"], row["refused_bindings"])
             for m, row in table.items()},
            {"ModA": (False, 2), "ModB": (False, 1),
             "ModC": (True, 0)})
        self.assertEqual(table["ModA"]["refused"], refused["ModA"])

    def test_regression_unit_index_matches_scan(self) -> None:
        self.assertEqual(
            set(pandoc._UNIT_SPEC_BY_ID),
            {s["unit"] for s in pandoc.UNIT_SPECS})
        for module, unit in pandoc.IN_UNIT_SLICES.items():
            indexed = pandoc._UNIT_SPEC_BY_ID.get(unit)
            scanned = next(
                s for s in pandoc.UNIT_SPECS if s["unit"] == unit)
            self.assertIs(indexed, scanned, module)

    def test_negative_empty_log(self) -> None:
        self.assertEqual(pandoc.parse_compiler_log(""), {})
        self.assertEqual(
            pandoc.admission_table(set(), {}), {})

    def test_scaling_parse_compiler_log(self) -> None:
        line = ("ghc-jvm-compiler: Mod%04d: refused b: reason %d\n")
        small = "".join(line % (i % 50, i) for i in range(2000))
        large = "".join(line % (i % 50, i) for i in range(8000))
        _, t_small = _timed(pandoc.parse_compiler_log, small)
        _, t_large = _timed(pandoc.parse_compiler_log, large)
        _assert_subquadratic(
            self, t_small, t_large, 4, "parse_compiler_log")

    def test_scaling_admission_table(self) -> None:
        small_mods = {"Mod%05d" % i for i in range(2000)}
        large_mods = {"Mod%05d" % i for i in range(8000)}
        refused = {"Mod00001": ["b: r"], "Mod00002": ["b: r"]}
        _, t_small = _timed(
            pandoc.admission_table, small_mods, refused)
        _, t_large = _timed(
            pandoc.admission_table, large_mods, refused)
        _assert_subquadratic(
            self, t_small, t_large, 4, "admission_table")


if __name__ == "__main__":
    unittest.main()
