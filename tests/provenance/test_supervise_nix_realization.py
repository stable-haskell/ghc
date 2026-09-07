#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Tests for supervise_nix_realization's progress detector and the path_info_ok call site.

Everything here drives the detector with an INJECTED clock (a plain float
we advance ourselves) and, where a filesystem is needed at all, real files
under ``tempfile.TemporaryDirectory()`` standing in for ``$out`` -- never a
real nix build. Run directly:

    python3 agent-scratch/2026-09-02-supervisor-v2/test_supervise_nix_realization.py
"""
from __future__ import annotations

import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
# Promoted from agent-scratch to tests/provenance: the module under test now
# lives in the repo's scripts/ directory, not beside this file.
ROOT = HERE.parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from supervise_nix_realization import (  # noqa: E402
    ProgressState,
    assert_envelope,
    build_argv,
    evaluate_success,
    initial_state,
    poll_progress,
    sample_nix_log,
    sample_out_logs,
    stop_reason,
)
from nix_realization_evaluate import path_info_ok  # noqa: E402


class _StubProc:
    """Stand-in for subprocess.CompletedProcess."""

    def __init__(self, returncode: int, stdout: str = "", stderr: str = ""):
        self.returncode = returncode
        self.stdout = stdout
        self.stderr = stderr


# ---------------------------------------------------------------------------
# 1. Silent nix log AND silent $out logs past the cap -> kill (cap still
#    works when there is genuinely no signal on either channel).
# ---------------------------------------------------------------------------
class BothSignalsSilentTests(unittest.TestCase):
    def test_kill_when_both_signals_flat_past_no_output_cap(self) -> None:
        no_output_cap, wall_cap = 3600, 14400
        state = initial_state(0.0)
        # Same nix log size and same out-log map on every poll: nothing
        # ever grows.
        flat_out = {"stage2/logs/ghc": 1000}
        state = poll_progress(state, 0.0, nix_log_size=500, out_log_sizes=flat_out)
        for t in (900.0, 1800.0, 2700.0, 3599.0):
            state = poll_progress(state, t, nix_log_size=500, out_log_sizes=flat_out)
            self.assertIsNone(stop_reason(state, t, wall_cap, no_output_cap), msg=f"t={t}")
        t = 3601.0  # > 3600s since last (and only) growth at t=0
        state = poll_progress(state, t, nix_log_size=500, out_log_sizes=flat_out)
        self.assertEqual(stop_reason(state, t, wall_cap, no_output_cap), "no_output_cap")


# ---------------------------------------------------------------------------
# 2. Silent nix log but $out/stage2/logs/** GROWING -> no kill. This is the
#    actual bug: a serial store compile writes progress only here.
# ---------------------------------------------------------------------------
class OutLogGrowthKeepsAliveTests(unittest.TestCase):
    def test_no_kill_while_out_logs_grow_and_nix_log_never_moves(self) -> None:
        no_output_cap, wall_cap = 3600, 100000  # generous wall cap: isolate no-output behaviour
        state = initial_state(0.0)
        t = 0.0
        size = 0
        # 60 ticks, 900s apart (15h of simulated serial-compile time), nix
        # log fixed at 12345 bytes throughout (a v1 detector watching only
        # this would starve and kill at t=3600+); $out log grows every
        # tick, well under the no-output cap's spacing.
        for i in range(60):
            t = i * 900.0
            size += 4096  # cabal-install appended another chunk of module output
            state = poll_progress(state, t, nix_log_size=12345, out_log_sizes={"stage2/logs/ghc": size})
            self.assertIsNone(
                stop_reason(state, t, wall_cap, no_output_cap),
                msg=f"spurious kill at t={t} despite continuous $out log growth",
            )


# ---------------------------------------------------------------------------
# 3. Growth in a NEWLY CREATED log file, not just growth of an existing
#    one -> no kill. Guards against an implementation that only compares
#    a fixed, start-of-build file list.
# ---------------------------------------------------------------------------
class NewOutLogFileTests(unittest.TestCase):
    def test_new_file_appearing_counts_as_growth(self) -> None:
        no_output_cap, wall_cap = 3600, 100000
        state = initial_state(0.0)
        # t=0: only package A's log exists, and never changes again.
        state = poll_progress(state, 0.0, nix_log_size=100, out_log_sizes={"stage2/logs/pkgA": 500})
        # Silence on both signals right up to (but not past) the cap...
        t = 3500.0
        state = poll_progress(state, t, nix_log_size=100, out_log_sizes={"stage2/logs/pkgA": 500})
        self.assertIsNone(stop_reason(state, t, wall_cap, no_output_cap))
        # ...then cabal-install starts a NEW package and its log file
        # appears for the first time -- pkgA's entry is unchanged.
        t = 3550.0
        state = poll_progress(
            state, t, nix_log_size=100,
            out_log_sizes={"stage2/logs/pkgA": 500, "stage2/logs/pkgB": 42},
        )
        self.assertIsNone(stop_reason(state, t, wall_cap, no_output_cap))
        # From here the cap resets relative to t=3550, not t=0: silence
        # for another 3600s (both files now flat) should NOT kill before
        # t=3550+3600, and SHOULD kill just after.
        t = 7100.0  # 3550s after the new-file growth: still under cap
        state = poll_progress(
            state, t, nix_log_size=100,
            out_log_sizes={"stage2/logs/pkgA": 500, "stage2/logs/pkgB": 42},
        )
        self.assertIsNone(stop_reason(state, t, wall_cap, no_output_cap))
        t = 7200.0  # 3650s after t=3550: past cap
        state = poll_progress(
            state, t, nix_log_size=100,
            out_log_sizes={"stage2/logs/pkgA": 500, "stage2/logs/pkgB": 42},
        )
        self.assertEqual(stop_reason(state, t, wall_cap, no_output_cap), "no_output_cap")


# ---------------------------------------------------------------------------
# 4. Growth that STOPS for longer than the cap after earlier progress ->
#    kill. The detector must not "remember forever" from early progress.
# ---------------------------------------------------------------------------
class GrowthThenStallTests(unittest.TestCase):
    def test_kill_fires_cap_seconds_after_growth_stops(self) -> None:
        no_output_cap, wall_cap = 3600, 100000
        state = initial_state(0.0)
        size = 0
        # Healthy growth for the first 10 ticks (900s apart).
        for i in range(10):
            t = i * 900.0
            size += 1000
            state = poll_progress(state, t, nix_log_size=10, out_log_sizes={"stage2/logs/ghc": size})
        last_growth_t = 9 * 900.0  # 8100.0
        self.assertEqual(state.last_growth, last_growth_t)

        # Then it stalls: neither signal moves again.
        frozen_out = {"stage2/logs/ghc": size}
        t = last_growth_t + no_output_cap - 1  # just under the cap
        state = poll_progress(state, t, nix_log_size=10, out_log_sizes=frozen_out)
        self.assertIsNone(stop_reason(state, t, wall_cap, no_output_cap))

        t = last_growth_t + no_output_cap + 1  # just over the cap
        state = poll_progress(state, t, nix_log_size=10, out_log_sizes=frozen_out)
        self.assertEqual(stop_reason(state, t, wall_cap, no_output_cap), "no_output_cap")


# ---------------------------------------------------------------------------
# 5. $out not yet existing at all (early build) -> falls back to nix-log
#    growth, no crash.
# ---------------------------------------------------------------------------
class OutMissingFallsBackTests(unittest.TestCase):
    def test_sample_out_logs_on_missing_path_returns_empty_no_raise(self) -> None:
        self.assertEqual(sample_out_logs(None), {})
        self.assertEqual(sample_out_logs(""), {})
        self.assertEqual(sample_out_logs("/definitely/does/not/exist/on/this/host"), {})

    def test_sample_out_logs_on_dir_with_no_stage_logs_yet_returns_empty(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            # $out exists (nix created the directory) but the build has
            # not gotten as far as `mkdir -p $out/stage2/logs` yet.
            self.assertEqual(sample_out_logs(tmp), {})

    def test_no_output_cap_uses_nix_log_growth_alone_when_out_absent(self) -> None:
        no_output_cap, wall_cap = 3600, 100000
        state = initial_state(0.0)
        nix_size = 0
        for i in range(20):
            t = i * 300.0
            nix_size += 64
            # $out sampled as {} throughout -- as it would be before nix
            # has created the store path at all.
            state = poll_progress(state, t, nix_log_size=nix_size, out_log_sizes=sample_out_logs(None))
            self.assertIsNone(stop_reason(state, t, wall_cap, no_output_cap))

    def test_real_missing_directory_end_to_end_no_crash(self) -> None:
        """Exercise sample_out_logs -> poll_progress -> stop_reason back
        to back against a real (but nonexistent) path, proving the full
        chain never raises during the early-build window."""
        expected_out = "/tmp/this-store-path-does-not-exist-yet-2026-09-02"
        state = initial_state(0.0)
        for i in range(5):
            t = i * 10.0
            out_sizes = sample_out_logs(expected_out)  # must not raise
            nix_size = sample_nix_log(Path("/tmp/also-does-not-exist.log"))  # must not raise -> 0
            state = poll_progress(state, t, nix_log_size=nix_size, out_log_sizes=out_sizes)
            stop_reason(state, t, 100000, 3600)  # must not raise


# ---------------------------------------------------------------------------
# 6. Wall cap independently enforced regardless of progress.
# ---------------------------------------------------------------------------
class WallCapIndependentTests(unittest.TestCase):
    def test_wall_cap_fires_even_with_continuous_growth(self) -> None:
        no_output_cap, wall_cap = 3600, 14400
        state = initial_state(0.0)
        size = 0
        t = 0.0
        for i in range(1, 20):
            t = i * 900.0  # every 900s, well inside the no-output cap
            size += 1000
            state = poll_progress(state, t, nix_log_size=10, out_log_sizes={"stage2/logs/ghc": size})
            reason = stop_reason(state, t, wall_cap, no_output_cap)
            if t <= wall_cap:
                self.assertIsNone(reason, msg=f"unexpected stop at t={t}")
            else:
                self.assertEqual(reason, "wall_cap", msg=f"expected wall_cap at t={t}")
        self.assertGreater(t, wall_cap)  # sanity: the loop actually crossed the cap


# ---------------------------------------------------------------------------
# 7. Direct call-signature test of the path_info_ok invocation with a
#    stubbed `run`. This is the exact seam the earlier bug slipped
#    through: path_info_ok's own unit tests always pass `run=`
#    correctly, but the v1 supervisor's CALL SITE omitted it and the
#    mismatch was never caught until it broke a live, already-finished
#    43-minute build.
# ---------------------------------------------------------------------------
class PathInfoOkCallSignatureTests(unittest.TestCase):
    def test_evaluate_success_passes_run_as_keyword_and_succeeds(self) -> None:
        calls = []

        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "abc-pkg"
            out.mkdir()

            def stub_run(argv, **kwargs):
                calls.append((argv, kwargs))
                return _StubProc(0, stdout=f"{out}\n")

            ok, detail = evaluate_success(str(out), run=stub_run)

        self.assertTrue(ok, msg=detail)
        self.assertEqual(len(calls), 1)
        argv, kwargs = calls[0]
        self.assertEqual(argv, ["nix", "path-info", str(out)])
        # capture_output/text/timeout are path_info_ok's own concern; the
        # regression-relevant fact is simply that the call did not raise.

    def test_evaluate_success_out_absent_short_circuits_without_calling_run(self) -> None:
        calls = []

        def stub_run(argv, **kwargs):
            calls.append(argv)
            return _StubProc(0, stdout="")

        ok, detail = evaluate_success("/no/such/store/path", run=stub_run)
        self.assertFalse(ok)
        self.assertEqual(detail, "out absent")
        self.assertEqual(calls, [])

    def test_evaluate_success_reports_failure_from_stub(self) -> None:
        def stub_run(argv, **kwargs):
            return _StubProc(1, stdout="", stderr="error: path is not valid")

        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "broken-pkg"
            out.mkdir()
            ok, detail = evaluate_success(str(out), run=stub_run)
        self.assertFalse(ok)
        self.assertIn("error", detail)

    def test_the_original_bug_reproduced_directly_against_path_info_ok(self) -> None:
        """path_info_ok(expected_out, *, run) declares run keyword-only
        with NO default (scripts/nix_realization_evaluate.py:48). Calling
        it the way the v1 supervisor did -- positionally, omitting `run`
        entirely -- must raise TypeError. This is the regression itself,
        pinned so nobody "fixes" it back into existence by giving `run` a
        default instead of fixing call sites."""
        with self.assertRaises(TypeError):
            path_info_ok("/nix/store/does-not-matter-pkg")  # type: ignore[call-arg]

    def test_supervise_nix_realization_call_site_always_passes_run_keyword(self) -> None:
        """Static guard alongside the behavioural one above: the only
        path_info_ok(...) call in supervise_nix_realization.py must spell `run=` on
        the same statement, so a future edit that silently drops it is
        caught by grep-level inspection too."""
        text = (ROOT / "scripts" / "supervise_nix_realization.py").read_text(encoding="utf-8")
        # Only real call statements -- exclude the `def path_info_ok(...)`
        # import/definition and the docstring's prose mentions of the old,
        # broken call shape (``path_info_ok(EXPECTED_OUT)``, backtick-quoted).
        call_lines = [
            ln for ln in text.splitlines()
            if "path_info_ok(" in ln and "def " not in ln and "``" not in ln
        ]
        self.assertTrue(call_lines, "expected at least one path_info_ok(...) call site")
        for ln in call_lines:
            self.assertIn("run=", ln, msg=f"call site missing run= keyword: {ln!r}")


# ---------------------------------------------------------------------------
# Envelope sanity (not in the required list, but cheap and directly
# protects the "keep the full Rule-14 envelope" requirement).
# ---------------------------------------------------------------------------
class EnvelopeTests(unittest.TestCase):
    def test_build_argv_shape(self) -> None:
        argv = build_argv("/nix/store/xxx-pkg.drv", Path("/tmp/out-link"), max_jobs=1, cores=4)
        self.assertEqual(argv[0:2], ["nix", "build"])
        self.assertEqual(argv[2], "/nix/store/xxx-pkg.drv^out")
        self.assertIn("--offline", argv)
        self.assertIn("--max-jobs", argv)
        self.assertEqual(argv[argv.index("--max-jobs") + 1], "1")
        self.assertIn("--cores", argv)
        self.assertEqual(argv[argv.index("--cores") + 1], "4")
        self.assertIn("--option", argv)
        self.assertEqual(argv[argv.index("--option") + 1], "substitute")
        self.assertEqual(argv[argv.index("--option") + 2], "false")
        self.assertNotIn("--check", argv)
        self.assertNotIn("--rebuild", argv)
        self.assertNotIn("--store", argv)  # never `--store local`
        assert_envelope(argv)  # must not raise

    def test_assert_envelope_rejects_check_and_rebuild(self) -> None:
        base = build_argv("/nix/store/xxx-pkg.drv", Path("/tmp/out-link"))
        with self.assertRaises(ValueError):
            assert_envelope(base + ["--check"])
        with self.assertRaises(ValueError):
            assert_envelope(base + ["--rebuild"])
        with self.assertRaises(ValueError):
            assert_envelope(base + ["--store", "local"])

    def test_assert_envelope_rejects_flake_refs(self) -> None:
        with self.assertRaises(ValueError):
            assert_envelope(["nix", "build", ".#packages.x86_64-linux.default"])
        with self.assertRaises(ValueError):
            assert_envelope(["nix", "build", "git+file:///repo#pkg"])



class SupervisorRootAnchorTests(unittest.TestCase):
    """Review 983, H4 -- ROOT pointed outside the repository.

    The module read `HERE.parents[1]` under the comment
    "agent-scratch/<dir> -> repo root". That was correct while the file lived
    in `agent-scratch/<dir>/`; after the move to `scripts/` it overshot by one,
    so SCRIPTS named a non-existent directory and `run_build(cwd=ROOT)` ran the
    nix build outside the tree. The import that the dead sys.path insert was
    meant to enable kept working, because a script's own directory is on
    sys.path anyway -- which is why nothing noticed.

    These assert the anchor rather than the spelling, so moving the file again
    fails here instead of silently resolving somewhere else.
    """

    def _mod(self):
        import importlib
        return importlib.import_module("supervise_nix_realization")

    def test_ROOT_is_the_repository_root(self) -> None:
        mod = self._mod()
        self.assertTrue(
            (mod.ROOT / ".git").exists(),
            f"ROOT {mod.ROOT} is not the repository root")
        self.assertTrue(
            (mod.ROOT / "Makefile").is_file(),
            f"ROOT {mod.ROOT} has no Makefile")

    def test_SCRIPTS_exists_and_holds_the_evaluator_it_imports(self) -> None:
        mod = self._mod()
        self.assertTrue(
            mod.SCRIPTS.is_dir(),
            f"SCRIPTS {mod.SCRIPTS} does not exist; the sys.path insert is "
            "inert and the evaluator import survives only by accident")
        self.assertTrue(
            (mod.SCRIPTS / "nix_realization_evaluate.py").is_file(),
            "SCRIPTS does not contain the module this file imports from it")

if __name__ == "__main__":
    unittest.main()
