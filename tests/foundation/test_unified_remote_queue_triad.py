#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 97 INV-QUAL-007 triad: ONE single server-owned remote queue.

Target architecture: ``remote-queue.json`` (``scripts/remote_queue.py``) is
the single canonical runtime queue; ``BUILDQUEUE.md`` (``scripts/buildqueue.py``)
is a declarative standing-rules + human-intake layer synced into it via
``buildqueue.sync_into_remote_queue()``; ``cockpit_server.probe_remotes()``
runs ONE clean flow (sync -> ``dispatch_once`` -> snapshot) with no
dual-dispatch and no ``_merge_buildqueue_snapshot`` dance.

Regression:
- ``probe_remotes()`` no longer calls ``buildqueue.dispatch_idle_hosts``
  (or ``auto_refill``); ``remote_queue.dispatch_once`` runs exactly once;
  ``remote_queue.snapshot()`` holds the BUILDQUEUE.md + standing-rule jobs
  with zero duplicate ids.

Positive (+):
- ``sync_into_remote_queue()`` imports a ``## Queued`` preset entry
  (preset resolved to its full Nix-runnable command) and evaluates a
  standing rule for an uncovered idle host; a repeated tick is idempotent;
  ``remote_queue.dispatch_once(..., dry_run=True)`` assigns cleanly.

Negative (-):
- Missing/corrupt ``BUILDQUEUE.md``, an unknown preset, or an
  active/busy host never double-enqueues and never raises; the
  ``remote-queue.json`` file is left byte-identical (fail-closed).
"""

from __future__ import annotations

import importlib.util
import inspect
import json
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


buildqueue = _load("buildqueue")
cockpit = _load("cockpit_server")
remote_queue = _load("remote_queue")

# Register the file-loaded modules under their top-level names so the
# lazy ``import buildqueue`` / ``import remote_queue`` fallbacks inside
# ``cockpit_server.probe_remotes`` resolve to these same objects (the
# ``scripts`` package does not exist, so the ``from scripts import ...``
# branch always falls through). Patches applied below then take effect.
sys.modules.setdefault("buildqueue", buildqueue)
sys.modules.setdefault("remote_queue", remote_queue)
sys.modules.setdefault("cockpit_server", cockpit)
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

MINI_QUEUE = """# Mini Intake Queue

## Queued

- [ ] **pinned preset job** `[id:q-pin] [P0] [host:aarch64-darwin-3.lan] [timeout:600s] [preset:stock-runtests-refresh]`

## Standing Auto-Refill

- [ ] **stackage-next-shard** — prose here.
  `[rule:stackage-next-shard] [host:any] [cooldown:15m] [priority:P1] [timeout:3600s] [preset:stackage-next-shard]`
- [ ] **flagship-next-app** — prose here.
  `[rule:flagship-next-app] [host:any] [cooldown:15m] [priority:P2] [timeout:3600s] [preset:flagship-next-app]`

## Completed (Recent)

<!-- none yet -->
"""


def _write(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")


def _write_json(path: Path, obj) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(obj), encoding="utf-8")


def _fresh_perf_history(repo: Path) -> None:
    now = buildqueue._utcnow().strftime("%Y-%m-%dT%H:%M:%SZ")
    _write_json(repo / "docs" / "reports" / "perf-history.json",
                {"snapshots": [{"id": "s1", "timestamp": now}]})
    _write_json(repo / "docs" / "reports" / "ghc-stock-runtests.json",
                {"generated_at_utc": now})


def _pending_stackage(repo: Path) -> None:
    _write_json(repo / "docs" / "reports" / "stackage-matrix-runs.json",
                {"cells": {"Diff\x00ghc-ng-ncg": {"status": "PENDING"}}})
    _write_json(repo / "docs" / "reports" / "flagship-apps-status.json",
                {"apps": [{"name": "cabal-install", "status": "pass"}]})


class UnifiedRemoteQueueTriad(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="lane97-"))
        self.repo = self.tmp / "repo"
        _write(self.repo / "BUILDQUEUE.md", MINI_QUEUE)
        _fresh_perf_history(self.repo)
        _pending_stackage(self.repo)
        self.rq_path = str(self.tmp / "remote-queue.json")
        self.rt_path = str(self.tmp / "runtime.json")
        self.old_rq = os.environ.get("JVM_GHC_REMOTE_QUEUE_FILE")
        os.environ["JVM_GHC_REMOTE_QUEUE_FILE"] = self.rq_path
        self.old_rt = os.environ.get("JVM_GHC_BUILDQUEUE_RUNTIME")
        os.environ["JVM_GHC_BUILDQUEUE_RUNTIME"] = self.rt_path

    def tearDown(self) -> None:
        if self.old_rq is None:
            os.environ.pop("JVM_GHC_REMOTE_QUEUE_FILE", None)
        else:
            os.environ["JVM_GHC_REMOTE_QUEUE_FILE"] = self.old_rq
        if self.old_rt is None:
            os.environ.pop("JVM_GHC_BUILDQUEUE_RUNTIME", None)
        else:
            os.environ["JVM_GHC_BUILDQUEUE_RUNTIME"] = self.old_rt
        import shutil
        shutil.rmtree(str(self.tmp), ignore_errors=True)

    def _hosts(self, *states: tuple[str, str]) -> list[dict]:
        return [{"host": h, "state": s} for h, s in states]

    # -- Regression ------------------------------------------------------

    def test_probe_remotes_single_queue_flow(self) -> None:
        """probe_remotes: sync once -> dispatch_once once -> snapshot only."""
        src = inspect.getsource(cockpit.probe_remotes)
        self.assertNotIn("dispatch_idle_hosts", src)
        self.assertNotIn("auto_refill", src)
        self.assertIn("sync_into_remote_queue", src)
        self.assertNotIn("_merge_buildqueue_snapshot",
                         inspect.getsource(cockpit._refresh_queue_snapshot))
        live = self.repo / "docs" / "reports" / "project-live-remotes.json"
        _write_json(live, {"probed": True, "hosts": [
            {"host": "aarch64-darwin-3.lan", "state": "idle"},
            {"host": "aarch64-darwin-4.lan", "state": "idle"},
        ]})
        state = cockpit.CockpitState(self.repo, dispatch_queue=True,
                                      no_tmux_feedback=True)
        # NOTE: ``probe_remotes`` imports via ``from scripts import ...``
        # (namespace package), which yields distinct module objects from
        # the file-loaded ones above — patch exactly what the probe uses.
        import scripts.buildqueue as scripts_bq
        import scripts.remote_queue as scripts_rq
        real_dispatch = scripts_rq.dispatch_once
        calls: list = []

        def _fake_dispatch(hosts, state_file=None, dry_run=False,
                           launcher=None):
            calls.append(list(hosts or []))
            return real_dispatch(hosts, state_file=state_file,
                                 dry_run=dry_run,
                                 launcher=lambda *a: True)

        legacy_calls: list = []

        def _forbidden(*a, **k):
            legacy_calls.append((a, k))
            raise AssertionError("legacy dual-dispatch path must stay unused")

        with mock.patch.object(scripts_rq, "dispatch_once",
                               side_effect=_fake_dispatch,
                               autospec=True), \
            mock.patch.object(scripts_bq, "dispatch_idle_hosts",
                              side_effect=_forbidden), \
            mock.patch.object(scripts_bq, "auto_refill",
                              side_effect=_forbidden), \
            mock.patch("subprocess.run") as run, \
            mock.patch("subprocess.Popen"):
            import subprocess as _sp
            run.return_value = _sp.CompletedProcess([], 0, "", "")
            cockpit.probe_remotes(state)
        self.assertEqual(legacy_calls, [])
        self.assertEqual(len(calls), 1)  # dispatched exactly once
        snap = remote_queue.snapshot(self.rq_path)
        queued_ids = [r["id"] for r in snap["queued"]]
        running_ids = [r["id"] for r in snap["running"]]
        self.assertEqual(len(set(queued_ids + running_ids)),
                         len(queued_ids + running_ids))  # zero duplicates
        labels = [r["label"] for r in snap["queued"] + snap["running"]]
        self.assertIn("pinned preset job", labels)
        # The pinned job targets darwin-3 only, so idle darwin-4 must have
        # received a standing-rule job through the same single queue.
        rules = [r.get("rule") for r in
                 remote_queue._read_state_locked(Path(self.rq_path))["jobs"]]
        self.assertIn("stackage-next-shard", rules)
        with state.lock:
            queue = state.queue
        self.assertEqual(queue["counts"]["queued"] + queue["counts"]["running"],
                         len(queued_ids) + len(running_ids))

    # -- Positive (+) ----------------------------------------------------

    def test_sync_imports_preset_and_standing_rule_idempotently(self) -> None:
        hosts = self._hosts(("aarch64-darwin-3.lan", "idle"),
                            ("aarch64-darwin-4.lan", "idle"))
        first = buildqueue.sync_into_remote_queue(
            hosts, str(self.repo / "BUILDQUEUE.md"), str(self.repo),
            state_file=self.rq_path, runtime_path=self.rt_path)
        self.assertEqual(len(first["imported"]), 1)
        self.assertEqual(len(first["standing"]), 1)
        self.assertNotIn("error", first)
        snap = remote_queue.snapshot(self.rq_path)
        by_label = {r["label"]: r for r in snap["queued"]}
        # Nix-wrapped preset cmd: the preset name resolved to its full shell
        # command (Nix wrapping itself is applied at launch, Lane 89).
        pinned = by_label["pinned preset job"]
        self.assertEqual(pinned["cmd"],
                         buildqueue.PRESETS["stock-runtests-refresh"])
        self.assertIn("nix develop", remote_queue._wrap_remote_cmd(
            {"id": pinned["id"], "cmd": pinned["cmd"], "timeout_s": 600,
             "remote_log": "/tmp/jvm-ghc-events/builders/x.log"},
            self.rq_path))
        self.assertEqual(pinned["priority"], "P0")
        self.assertEqual(pinned["host"], "aarch64-darwin-3.lan")
        standing_rows = [
            r for r in remote_queue._read_state_locked(
                Path(self.rq_path))["jobs"]
            if r.get("rule") == "stackage-next-shard"]
        self.assertEqual(len(standing_rows), 1)
        self.assertTrue(
            standing_rows[0]["cmd"].startswith("python3 scripts/run_stackage"))
        # Repeated tick: idempotent, zero duplicate ids.
        second = buildqueue.sync_into_remote_queue(
            hosts, str(self.repo / "BUILDQUEUE.md"), str(self.repo),
            state_file=self.rq_path, runtime_path=self.rt_path)
        self.assertEqual(second["imported"], [])
        self.assertEqual(second["standing"], [])
        snap2 = remote_queue.snapshot(self.rq_path)
        all_ids = ([r["id"] for r in snap2["queued"]]
                   + [r["id"] for r in snap2["running"]])
        self.assertEqual(len(set(all_ids)), len(all_ids))
        self.assertEqual(snap["counts"], snap2["counts"])
        # Dry-run dispatch assigns cleanly and changes nothing.
        plans = remote_queue.dispatch_once(hosts, state_file=self.rq_path,
                                           dry_run=True)
        self.assertTrue(all(p["dry_run"] for p in plans))
        self.assertEqual({p["host"] for p in plans},
                         {"aarch64-darwin-3.lan", "aarch64-darwin-4.lan"})
        self.assertEqual(remote_queue.snapshot(self.rq_path)["counts"],
                         snap2["counts"])

    # -- Negative (-) ----------------------------------------------------

    def test_sync_fail_closed_leaves_state_intact(self) -> None:
        hosts = self._hosts(("aarch64-darwin-3.lan", "idle"))
        seed = buildqueue.sync_into_remote_queue(
            hosts, str(self.repo / "BUILDQUEUE.md"), str(self.repo),
            state_file=self.rq_path, runtime_path=self.rt_path)
        self.assertEqual(len(seed["imported"]), 1)
        with open(self.rq_path, "rb") as fh:
            before = fh.read()

        # Missing BUILDQUEUE.md: fail closed, never raises.
        missing = buildqueue.sync_into_remote_queue(
            hosts, str(self.repo / "NOPE.md"), str(self.repo),
            state_file=self.rq_path, runtime_path=self.rt_path)
        self.assertEqual(missing["imported"], [])
        self.assertEqual(missing["standing"], [])

        # Corrupt BUILDQUEUE.md (a directory): fail closed, never raises.
        corrupt = buildqueue.sync_into_remote_queue(
            hosts, str(self.repo / "docs"), str(self.repo),
            state_file=self.rq_path, runtime_path=self.rt_path)
        self.assertEqual(corrupt["imported"], [])
        self.assertEqual(corrupt["standing"], [])

        # Unknown preset: skipped, never enqueued, never raises.
        bad = self.repo / "BADQUEUE.md"
        _write(bad, MINI_QUEUE.replace(
            "[preset:stock-runtests-refresh]", "[preset:no-such-preset]"))
        unknown = buildqueue.sync_into_remote_queue(
            hosts, str(bad), str(self.repo),
            state_file=self.rq_path, runtime_path=self.rt_path)
        self.assertEqual(unknown["imported"], [])
        self.assertEqual(unknown["standing"], [])
        # Nothing valid to import and the standing rule is already live
        # from the seed: the state file is byte-identical (fail-closed).
        with open(self.rq_path, "rb") as fh:
            self.assertEqual(fh.read(), before)

        # Busy host (already running a remote job): no standing job is
        # double-booked onto it, and the queued set does not grow.
        rq_state = remote_queue._read_state_locked(Path(self.rq_path))
        rq_state["jobs"][0]["status"] = "running"
        rq_state["jobs"][0]["assigned_host"] = "aarch64-darwin-3.lan"
        rq_state["jobs"][0]["started_at"] = 1.0
        remote_queue._write_state_locked(Path(self.rq_path), rq_state)
        with open(self.rq_path, "rb") as fh:
            busy_before = fh.read()
        busy_hosts = self._hosts(("aarch64-darwin-3.lan", "idle"))
        res = buildqueue.sync_into_remote_queue(
            busy_hosts, str(self.repo / "BUILDQUEUE.md"), str(self.repo),
            state_file=self.rq_path, runtime_path=self.rt_path)
        self.assertEqual(res["standing"], [])
        with open(self.rq_path, "rb") as fh:
            self.assertEqual(fh.read(), busy_before)

        # The seeded state survived every negative case intact apart from
        # the deliberate busy-mark above.
        with open(self.rq_path, "rb") as fh:
            after = fh.read()
        self.assertNotEqual(before, after)  # only the busy-mark changed it
        snap = remote_queue.snapshot(self.rq_path)
        self.assertEqual(snap["counts"]["running"], 1)


if __name__ == "__main__":
    unittest.main()
