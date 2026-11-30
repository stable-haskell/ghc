#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 90 INV-QUAL-007 triad: incremental & parallel dashboard refresh.

Positive (+): two back-to-back incremental refreshes over an unchanged
fixture repo skip every step on the second run (0 renderer subprocesses);
touching one input (``estimation-calibration.json``) rebuilds ONLY
``estimation`` + ``project`` (not ``perf``, ``testsuite-pixel``,
``ghc-ng-guide``).

Negative (-): a corrupt cache file degrades safely to a full rebuild
without raising; a failing renderer does NOT poison the cache (the step
is retried on the next run); a missing output file forces a rebuild even
when the input fingerprint still matches.

Regression: ``--force`` rebuilds every step unconditionally, the
``DASHBOARD_DEPS`` map covers every ``STEPS`` entry, and
``--check-only`` passes cleanly without spawning renderers.
"""

from __future__ import annotations

import contextlib
import importlib.util
import io
import os
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


rad = _load("refresh_all_dashboards")


class _FakeRunner:
    """Stand-in for ``_run_step``: materializes a step's declared outputs."""

    def __init__(self, repo: Path, fail: set[str] | None = None):
        self.repo = repo
        self.fail = set(fail or [])
        self.calls: list[list[str]] = []
        self.by_script = {tuple(argv): name for name, argv in rad.STEPS}

    def __call__(self, repo: Path, argv: list[str]) -> tuple[int, str]:
        self.calls.append(list(argv))
        name = self.by_script.get(tuple(argv))
        assert name is not None, f"unexpected argv: {argv}"
        if name in self.fail:
            return 1, "fake renderer boom"
        for rel in rad.DASHBOARD_DEPS[name]["outputs"]:
            out = Path(repo) / rel
            out.parent.mkdir(parents=True, exist_ok=True)
            out.write_text(f"<fake {name}>\n", encoding="utf-8")
        return 0, ""

    def step_names(self) -> list[str]:
        return [self.by_script[tuple(argv)] for argv in self.calls]


def _touch(path: Path) -> None:
    """Bump mtime deterministically (immune to coarse clock granularity)."""
    try:
        old = path.stat().st_mtime_ns
    except OSError:
        old = 0
    bumped = old + 2_000_000_000
    os.utime(path, ns=(bumped, bumped))


class _RefreshHarness(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.repo = Path(self.tmp.name) / "repo"
        (self.repo / "docs" / "reports").mkdir(parents=True)
        # The spec-named estimation input: an ``estimation``-only input,
        # so touching it can only reach ``project`` via the sibling path.
        (self.repo / "docs" / "reports"
         / "estimation-calibration.json").write_text("{}\n")
        self.cache = Path(self.tmp.name) / "cache.json"
        self.runner = _FakeRunner(self.repo)
        self._orig_run_step = rad._run_step
        self._orig_run_gate = rad._run_gate
        rad._run_step = self.runner  # type: ignore[method-assign]
        rad._run_gate = (  # type: ignore[method-assign]
            lambda repo, strict: (
                0, "check_all_dashboards OK (fake)", "", []))
        self.addCleanup(self._restore)

    def _restore(self) -> None:
        rad._run_step = self._orig_run_step  # type: ignore[method-assign]
        rad._run_gate = self._orig_run_gate  # type: ignore[method-assign]

    def _refresh(self, *extra: str) -> tuple[int, str]:
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf):
            code = rad.main(["--repo-root", str(self.repo),
                             "--cache-file", str(self.cache), *extra])
        return code, buf.getvalue()

    def _refresh_clean_twice(self) -> None:
        code, _ = self._refresh()
        self.assertEqual(code, 0)
        self.runner.calls.clear()
        code, out = self._refresh()
        self.assertEqual(code, 0)
        self.assertEqual(self.runner.calls, [],
                         f"second run must spawn 0 renderers, got: {out}")


class IncrementalPositiveTest(_RefreshHarness):
    def test_second_run_skips_everything(self) -> None:
        code, _ = self._refresh()
        self.assertEqual(code, 0)
        first_calls = self.runner.step_names()
        self.assertEqual(len(first_calls), len(rad.STEPS),
                         "cold cache must rebuild every step")
        self.runner.calls.clear()
        code, out = self._refresh()
        self.assertEqual(code, 0)
        self.assertEqual(self.runner.calls, [],
                         "warm cache with unchanged inputs spawns 0 "
                         "subprocesses")
        for name, _ in rad.STEPS:
            self.assertIn(f"refresh: [{name}] up-to-date (skipped)", out)

    def test_touch_estimation_rebuilds_only_estimation_and_project(
            self) -> None:
        self._refresh_clean_twice()
        _touch(self.repo / "docs" / "reports"
               / "estimation-calibration.json")
        code, _ = self._refresh()
        self.assertEqual(code, 0)
        # ONLY estimation + project rebuild: perf, testsuite-pixel,
        # ghc-ng-guide (and every other sibling) stay skipped.
        self.assertEqual(sorted(self.runner.step_names()),
                         ["estimation", "project"])
        for untouched in ("perf", "testsuite-pixel", "ghc-ng-guide",
                          "flagship", "stackage", "remediation-backlog"):
            self.assertNotIn(untouched, self.runner.step_names())


class IncrementalNegativeTest(_RefreshHarness):
    def test_corrupt_cache_degrades_to_full_rebuild(self) -> None:
        self._refresh_clean_twice()
        self.cache.write_text("{ this is not json !!", encoding="utf-8")
        code, _ = self._refresh()
        self.assertEqual(code, 0)
        self.assertEqual(len(self.runner.calls), len(rad.STEPS),
                         "corrupt cache must degrade to a full rebuild")

    def test_failing_renderer_does_not_poison_cache(self) -> None:
        self.runner.fail.add("perf")
        code, _ = self._refresh()
        self.assertNotEqual(code, 0, "a failing renderer must fail closed")
        self.runner.fail.clear()
        self.runner.calls.clear()
        # The failed step left no cache entry, so it is retried — and its
        # rebuilt output then pulls ``project`` along via the sibling path.
        code, _ = self._refresh()
        self.assertEqual(code, 0)
        self.assertIn("perf", self.runner.step_names(),
                      "failed step must be retried, not cached as green")

    def test_missing_output_forces_rebuild(self) -> None:
        self._refresh_clean_twice()
        (self.repo / "docs" / "reports"
         / "perf-dashboard.html").unlink()
        code, _ = self._refresh()
        self.assertEqual(code, 0)
        self.assertIn("perf", self.runner.step_names(),
                      "missing output must force a rebuild even when the "
                      "input fingerprint matches")


class IncrementalRegressionTest(_RefreshHarness):
    def test_force_rebuilds_all_steps(self) -> None:
        self._refresh_clean_twice()
        code, _ = self._refresh("--force")
        self.assertEqual(code, 0)
        self.assertEqual(len(self.runner.calls), len(rad.STEPS),
                         "--force must rebuild every step unconditionally")

    def test_dep_map_covers_every_step(self) -> None:
        step_names = {name for name, _ in rad.STEPS}
        self.assertEqual(set(rad.DASHBOARD_DEPS), step_names)
        self.assertEqual(set(rad.INDEPENDENT_STEPS),
                         step_names - {"project"})
        for name, deps in rad.DASHBOARD_DEPS.items():
            self.assertTrue(deps["inputs"], f"{name} has no inputs")
            self.assertTrue(deps["outputs"], f"{name} has no outputs")

    def test_check_only_passes_cleanly_without_renderers(self) -> None:
        # No cache, no outputs on disk: --check-only must still succeed
        # (read-only gate path) and spawn zero render subprocesses.
        code, _ = self._refresh("--check-only")
        self.assertEqual(code, 0)
        self.assertEqual(self.runner.calls, [])

    def test_backwards_compatible_flags_parse(self) -> None:
        code, _ = self._refresh("--check-only", "--probe-remotes",
                                "--strict-freshness", "--jobs", "2")
        self.assertEqual(code, 0)
        self.assertEqual(self.runner.calls, [])


if __name__ == "__main__":
    unittest.main()
