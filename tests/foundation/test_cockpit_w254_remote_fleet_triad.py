# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for w254-12.

Covers:

1. Cockpit Grok quota card: ``render_project_dashboard`` static
   providers and ``cockpit_server.probe_quotas`` consume ``"grok"``
   cleanly (5 cards), with fallback when ``agent_quotas`` predates the
   provider.
2. Remote 16-lane ``x86_64-linux-9`` fleet visibility:
   ``fleet_remote_reconcile`` dispatch/status/harvest builders and
   atomic snapshot I/O, plus ``collect_remote_fleet_linux9`` /
   ``render_remote_fleet_lanes`` / ``remote_fleet_snapshot`` ingestion
   in both dashboard and server.
"""

from __future__ import annotations

import importlib.util as _ilu
import json
import os
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))


def _load(name: str):
    spec = _ilu.spec_from_file_location(name, ROOT / "scripts" / (name + ".py"))
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


rpd = _load("render_project_dashboard")
srv = _load("cockpit_server")
frr = _load("fleet_remote_reconcile")

FIVE = ("muse", "antigravity", "claude", "codex", "grok")

STATUS_FIXTURE = (
    "FLEET_BEGIN\n"
    "SLOT|00|active|fleet/linux9/slot-00/alpha|3723|alpha\n"
    "SLOT|01|finished|fleet/linux9/slot-01/beta|900|beta\n"
    "SLOT|02|missing|||0|\n"
    "garbage line\n"
    "SLOT|99|active|nope|1|x\n"
    "SLOT|notanint|active|nope|1|x\n"
    "FLEET_END\n"
)


def _git_env() -> dict:
    env = dict(os.environ)
    env["GIT_CONFIG_NOSYSTEM"] = "1"
    env["GIT_CONFIG_GLOBAL"] = os.devnull
    env["GIT_CONFIG_SYSTEM"] = os.devnull
    env["GIT_AUTHOR_NAME"] = "t"
    env["GIT_AUTHOR_EMAIL"] = "t@t"
    env["GIT_COMMITTER_NAME"] = "t"
    env["GIT_COMMITTER_EMAIL"] = "t@t"
    return env


def _git(repo: Path, *args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        ["git", "-C", str(repo), *args],
        capture_output=True, text=True, timeout=60, env=_git_env())


class GrokCardTests(unittest.TestCase):
    """Regression: the Grok card must render among the 5 provider cards."""

    def test_regression_static_providers_include_grok(self):
        provs = [p for p, _, _ in rpd._QUOTA_STATIC_PROVIDERS]
        self.assertEqual(provs, list(FIVE))

    def test_positive_panel_renders_five_chips(self):
        html = rpd.render_quotas_panel()
        for prov in FIVE:
            self.assertIn('data-quota-provider="%s"' % prov, html)
        self.assertEqual(html.count("data-quota-provider="), 5)

    def _fresh_state(self):
        import threading as _th

        state = srv.CockpitState.__new__(srv.CockpitState)
        state.lock = _th.Lock()
        state.quotas = {}
        state.last_quota_probe = 0.0
        return state

    def _patch_agent_quotas(self, fake):
        """Install *fake* where ``probe_quotas`` looks (never raises).

        ``cockpit_server.probe_quotas`` uses ``from scripts import
        agent_quotas`` (namespace package), so the fake must occupy the
        ``scripts.agent_quotas`` key, not just top-level ``agent_quotas``.
        Returns a restore callable.
        """
        keys = ("scripts.agent_quotas", "agent_quotas")
        saved = {key: sys.modules.get(key) for key in keys}
        parent = sys.modules.get("scripts")
        saved_attr = getattr(parent, "agent_quotas", None) \
            if parent is not None else None
        had_attr = parent is not None and hasattr(parent, "agent_quotas")
        for key in keys:
            sys.modules[key] = fake  # type: ignore[assignment]
        if parent is not None:
            parent.agent_quotas = fake  # type: ignore[attr-defined]

        def _restore():
            for key in keys:
                if saved[key] is not None:
                    sys.modules[key] = saved[key]
                else:
                    sys.modules.pop(key, None)
            if parent is not None:
                if had_attr:
                    parent.agent_quotas = saved_attr  # type: ignore[attr-defined]
                else:
                    try:
                        delattr(parent, "agent_quotas")
                    except AttributeError:
                        pass

        return _restore

    def test_positive_probe_quotas_passes_grok(self):
        calls: dict = {}

        class _AQ:
            @staticmethod
            def probe_agent_quotas(**kwargs):
                calls.update(kwargs)
                return {"providers": [
                    {"provider": p} for p in kwargs.get("providers", [])]}

        state = self._fresh_state()
        restore = self._patch_agent_quotas(_AQ)
        try:
            srv.probe_quotas(state)
        finally:
            restore()
        self.assertEqual(
            list(calls.get("providers", [])),
            ["muse", "antigravity", "claude", "codex", "grok"])
        self.assertEqual(
            [p["provider"] for p in state.quotas["providers"]], list(FIVE))
        self.assertGreater(state.last_quota_probe, 0.0)

    def test_negative_probe_quotas_falls_back_without_providers_kwarg(self):
        class _OldAQ:
            @staticmethod
            def probe_agent_quotas():
                return {"providers": [{"provider": "codex"}]}

        state = self._fresh_state()
        restore = self._patch_agent_quotas(_OldAQ)
        try:
            srv.probe_quotas(state)
        finally:
            restore()
        # Old agent_quotas (no providers kwarg) falls back cleanly.
        self.assertEqual(state.quotas,
                         {"providers": [{"provider": "codex"}]})


class RemoteFleetIngestTests(unittest.TestCase):
    """+ / - ingestion of the linux-9 fleet snapshot in both surfaces."""

    def test_positive_round_trip_status_parse_and_snapshot(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "remote-fleet-linux9.json"
            lanes = frr.parse_status_text(STATUS_FIXTURE)
            self.assertEqual([lane["slot"] for lane in lanes], [0, 1, 2])
            self.assertEqual(lanes[0]["task"], "alpha")
            self.assertEqual(lanes[1]["state"], "finished")
            self.assertAlmostEqual(lanes[0]["elapsed_s"], 3723.0)
            dest = frr.write_snapshot_atomic(lanes, path=out)
            self.assertTrue(dest.exists())
            data = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(data["host"], "x86_64-linux-9")
            self.assertEqual(len(data["lanes"]), 3)
            snap = srv.remote_fleet_snapshot(path=out)
            self.assertEqual(len(snap["lanes"]), 3)
            self.assertEqual(snap["lanes"][0]["branch"],
                             "fleet/linux9/slot-00/alpha")

    def test_positive_render_lanes_panel(self):
        snap = {"host": "x86_64-linux-9",
                "lanes": [{"slot": 3, "task": "gamma",
                           "branch": "fleet/linux9/slot-03/gamma",
                           "elapsed_s": 61.0, "state": "active"}],
                "updated_at": "t", "stale": False}
        html = rpd.render_remote_fleet_lanes(snap)
        self.assertIn("linux-9/slot-3", html)
        self.assertIn("gamma", html)
        self.assertIn("x86_64-linux-9", html)
        self.assertIn("1/16 lanes", html)

    def test_negative_missing_file_yields_zero_lanes(self):
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "nope.json"
            snap = srv.remote_fleet_snapshot(path=missing)
            self.assertEqual(snap["lanes"], [])
            self.assertTrue(snap["stale"])
            html = rpd.render_remote_fleet_lanes(snap)
            self.assertIn("remote-fleet-linux9-panel", html)
            self.assertIn("No active linux-9 fleet lanes", html)

    def test_negative_corrupt_and_oversized_dropped(self):
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.json"
            bad.write_text("{not json", encoding="utf-8")
            self.assertEqual(
                rpd.collect_remote_fleet_linux9(path=bad)["lanes"], [])
            evil = Path(tmp) / "evil.json"
            evil.write_text(json.dumps({
                "host": "x", "lanes": [
                    {"slot": 99, "task": "t", "branch": "b",
                     "elapsed_s": 1, "state": "active"},
                    {"slot": -1, "task": "t", "branch": "b",
                     "elapsed_s": 1, "state": "active"},
                    "not-a-dict",
                    {"slot": 0, "task": "ok", "branch": "b",
                     "elapsed_s": "bogus", "state": "active"},
                ]}), encoding="utf-8")
            snap = rpd.collect_remote_fleet_linux9(path=evil)
            self.assertEqual(len(snap["lanes"]), 1)
            self.assertEqual(snap["lanes"][0]["slot"], 0)
            self.assertEqual(snap["lanes"][0]["elapsed_s"], 0.0)

    def test_regression_snapshot_atomic_no_partial_file(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "sub" / "snap.json"
            dest = frr.write_snapshot_atomic(
                [{"slot": 0, "task": "a", "branch": "b",
                  "elapsed_s": 1.0, "state": "active"}], path=out)
            self.assertTrue(dest.is_file())
            before = sorted(os.listdir(tmp))
            # A regular file blocking the parent dir must raise OSError
            # (no partial snapshot, no stray temp files left behind).
            blocker = Path(tmp) / "blocker"
            blocker.write_text("x", encoding="utf-8")
            with self.assertRaises(OSError):
                frr.write_snapshot_atomic([], path=blocker / "snap.json")
            self.assertFalse((blocker / "snap.json").exists())
            stray = [name for name in os.listdir(tmp)
                     if name.startswith("remote-fleet-linux9-")]
            self.assertEqual(stray, [])
            self.assertEqual(sorted(os.listdir(tmp)),
                             sorted(before + ["blocker"]))


class DispatchHarvestGuardTests(unittest.TestCase):
    """+ dispatch disjointness / - collision + conflict guards."""

    def test_positive_dispatch_scripts_disjoint_paths(self):
        scripts = [frr.build_dispatch_script(
            repo="/build/ghc-jvm", slot=s, branch="br-%d" % s,
            base="master", sparse=["docs"]) for s in (0, 1, 15)]
        paths = ["/build/fleet/slot-%02d" % s for s in (0, 1, 15)]
        for script, path in zip(scripts, paths):
            self.assertIn(path, script)
            self.assertIn("SLOT_COLLISION", script)
            self.assertIn("sparse-checkout", script)
        self.assertEqual(len(set(paths)), 3)

    def test_positive_parse_slots_ranges(self):
        self.assertEqual(frr.parse_slots(["0", "15"], "1-3,7"),
                         [0, 15, 1, 2, 3, 7])

    def test_negative_slot_and_slug_validation(self):
        with self.assertRaises(ValueError):
            frr.validate_slot(16)
        with self.assertRaises(ValueError):
            frr.validate_slot(-1)
        with self.assertRaises(ValueError):
            frr.validate_slug("../escape")
        with self.assertRaises(ValueError):
            frr.validate_slug("ok task!")
        with self.assertRaises(ValueError):
            frr.parse_slots([], "5-2")

    def test_negative_harvest_dest_collision(self):
        with tempfile.TemporaryDirectory() as tmp:
            dest = Path(tmp) / "bundle.bundle"
            dest.write_text("x", encoding="utf-8")
            with self.assertRaises(FileExistsError):
                frr.check_harvest_dest(dest)
            rc = frr.cmd_harvest(branch="fleet/linux9/slot-00/a",
                                 dest=str(dest),
                                 integration_branch="master",
                                 dry_run=True)
            self.assertEqual(rc, 2)

    def test_regression_cherry_pick_conflict_guard(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp) / "repo"
            repo.mkdir()
            env = _git_env()
            self.assertEqual(_git(repo, "init", "-b", "master").returncode, 0)
            (repo / "file.txt").write_text("base\n", encoding="utf-8")
            self.assertEqual(_git(repo, "add", ".").returncode, 0)
            self.assertEqual(_git(repo, "commit", "-m", "base").returncode, 0)
            # Diverging integration head.
            (repo / "file.txt").write_text("integration\n", encoding="utf-8")
            self.assertEqual(
                _git(repo, "commit", "-am", "integration").returncode, 0)
            # Bundle tip changes the same line -> must conflict.
            self.assertEqual(
                _git(repo, "checkout", "-b", "lane", "HEAD~1").returncode, 0)
            (repo / "file.txt").write_text("lane\n", encoding="utf-8")
            self.assertEqual(
                _git(repo, "commit", "-am", "lane").returncode, 0)
            bundle = Path(tmp) / "lane.bundle"
            self.assertEqual(
                _git(repo, "bundle", "create", str(bundle),
                     "master..lane").returncode, 0)
            self.assertEqual(
                _git(repo, "checkout", "-q", "master").returncode, 0)
            clean, detail = frr.cherry_pick_dry_run(
                repo=repo, integration_branch="master", bundle=bundle)
            self.assertFalse(clean)
            self.assertIn("conflict", detail.lower())
            # Working tree untouched by the dry run.
            self.assertEqual((repo / "file.txt").read_text(
                encoding="utf-8"), "integration\n")

    def test_positive_cherry_pick_clean_bundle(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp) / "repo"
            repo.mkdir()
            self.assertEqual(_git(repo, "init", "-b", "master").returncode, 0)
            (repo / "a.txt").write_text("a\n", encoding="utf-8")
            self.assertEqual(_git(repo, "add", ".").returncode, 0)
            self.assertEqual(_git(repo, "commit", "-m", "base").returncode, 0)
            self.assertEqual(
                _git(repo, "checkout", "-b", "lane").returncode, 0)
            (repo / "b.txt").write_text("b\n", encoding="utf-8")
            self.assertEqual(_git(repo, "add", ".").returncode, 0)
            self.assertEqual(_git(repo, "commit", "-m", "lane").returncode, 0)
            bundle = Path(tmp) / "lane.bundle"
            self.assertEqual(
                _git(repo, "bundle", "create", str(bundle),
                     "master..lane").returncode, 0)
            self.assertEqual(
                _git(repo, "checkout", "-q", "master").returncode, 0)
            clean, detail = frr.cherry_pick_dry_run(
                repo=repo, integration_branch="master", bundle=bundle)
            self.assertTrue(clean, detail)


if __name__ == "__main__":
    unittest.main()
