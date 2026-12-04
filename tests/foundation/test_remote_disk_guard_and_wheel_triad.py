#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad tests (regression / positive / negative) for:
1. Pre-dispatch remote disk space guard in ``scripts/remote_queue.py``
   (prevents ``OSError: [Errno 28] No space left on device`` crashes).
2. Builder disk-space SVG donut wheel in ``scripts/render_project_dashboard.py``
   and live SSE patching in ``scripts/dashboard_chrome.py``.
"""

from __future__ import annotations

import json
import math
import os
import stat
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))

from scripts import dashboard_chrome as dc
from scripts import remote_queue as rq
from scripts import render_project_dashboard as rpd


def _make_queue(tmpdir: Path, jobs: list[dict]) -> Path:
    sf = tmpdir / "remote-queue.json"
    sf.write_text(json.dumps({
        "schema_version": 1,
        "updated_at": 1700000000.0,
        "jobs": jobs,
    }), encoding="utf-8")
    return sf


class TestRemoteDiskGuardAndWheelTriad(unittest.TestCase):
    # --- Regression ---

    def test_regression_low_disk_host_skipped_and_routed_to_healthy_peer(self) -> None:
        """Reproduces darwin-4 (3.0 GiB free, 99% full) ENOSPC crash:
        dispatch_once MUST skip the low-disk host and route to a healthy host.
        """
        with tempfile.TemporaryDirectory() as td:
            sf = _make_queue(Path(td), [
                {
                    "id": "job-0001",
                    "label": "any-bench",
                    "cmd": "echo hi",
                    "host_affinity": "any",
                    "priority": "P0",
                    "status": "queued",
                    "assigned_host": None,
                    "remote_log": None,
                    "enqueued_at": 1.0,
                    "started_at": None,
                    "finished_at": None,
                    "rc": None,
                    "timeout_s": 600,
                },
                {
                    "id": "job-0002",
                    "label": "pinned-full-host",
                    "cmd": "echo hi",
                    "host_affinity": "aarch64-darwin-4.lan",
                    "priority": "P0",
                    "status": "queued",
                    "assigned_host": None,
                    "remote_log": None,
                    "enqueued_at": 2.0,
                    "started_at": None,
                    "finished_at": None,
                    "rc": None,
                    "timeout_s": 600,
                },
            ])
            hosts = [
                {"host": "aarch64-darwin-4.lan", "state": "idle",
                 "disk_avail_gb": 25.0, "disk_used_pct": 89},
                {"host": "aarch64-darwin-3.lan", "state": "idle",
                 "disk_avail_gb": 44.0, "disk_used_pct": 77},
            ]
            self.assertEqual(rq.DEFAULT_MIN_FREE_DISK_GB, 30.0)
            launched: list[tuple[str, str]] = []
            assigned = rq.dispatch_once(
                hosts, state_file=sf,
                launcher=lambda _sf, j, h: launched.append((j["id"], h)) or True,
            )
            self.assertEqual(len(assigned), 1)
            self.assertEqual(assigned[0]["id"], "job-0001")
            self.assertEqual(assigned[0]["host"], "aarch64-darwin-3.lan")
            self.assertEqual(launched, [("job-0001", "aarch64-darwin-3.lan")])

            st = json.loads(sf.read_text(encoding="utf-8"))
            by_id = {j["id"]: j for j in st["jobs"]}
            self.assertEqual(by_id["job-0001"]["status"], "running")
            self.assertEqual(by_id["job-0002"]["status"], "queued")
            self.assertIsNone(by_id["job-0002"]["assigned_host"])

    def test_regression_live_launch_preflight_refuses_low_disk_ssh(self) -> None:
        """Even when cached host metadata omits disk_avail_gb, _launch()
        probes live free space and refuses dispatch if < min_free_disk_gb.
        """
        with tempfile.TemporaryDirectory() as td:
            fake_repo = Path(td)
            (fake_repo / "scripts").mkdir()
            ssh = fake_repo / "scripts" / "remote_ssh.sh"
            # Return 2 GiB (2097152 KiB) free on df -Pk /tmp
            ssh.write_text("#!/bin/sh\necho 2097152\n", encoding="utf-8")
            ssh.chmod(ssh.stat().st_mode | stat.S_IXUSR)

            ok, avail_gb = rq._check_remote_disk_gb(
                "aarch64-darwin-4.lan", 10.0, repo=fake_repo)
            self.assertFalse(ok)
            self.assertAlmostEqual(avail_gb or 0.0, 2.0, places=2)

            sf = _make_queue(fake_repo, [{
                "id": "job-0099", "label": "test", "cmd": "true",
                "host_affinity": "aarch64-darwin-4.lan", "priority": "P0",
                "status": "queued", "assigned_host": None, "remote_log": None,
                "enqueued_at": 1.0, "started_at": None, "finished_at": None,
                "rc": None, "timeout_s": 60,
            }])
            res = rq._launch(
                str(sf),
                {"id": "job-0099", "label": "test", "cmd": "true",
                 "remote_log": "/tmp/x.log", "timeout_s": 60},
                "aarch64-darwin-4.lan",
                repo=fake_repo,
                min_free_disk_gb=10.0,
            )
            self.assertFalse(res)

    # --- Positive (+) ---

    def test_positive_parse_disk_kb_and_render_wheels_and_js(self) -> None:
        parsed = rpd._parse_disk_kb_line("DISK_KB:239075328:199229440:3145728:99%")
        self.assertIsNotNone(parsed)
        assert parsed is not None
        self.assertEqual(parsed["disk_used_pct"], 99)
        self.assertAlmostEqual(parsed["disk_avail_gb"], 3.0, places=1)
        self.assertAlmostEqual(parsed["disk_total_gb"], 228.0, places=1)

        html = rpd.render_remotes_cards([
            {"host": "aarch64-darwin-3.lan", "state": "active", "detail": "ok",
             "disk_used_pct": 75, "disk_avail_gb": 55.0, "disk_total_gb": 228.0},
            {"host": "aarch64-darwin-4.lan", "state": "idle", "detail": "low",
             "disk_used_pct": 99, "disk_avail_gb": 3.0, "disk_total_gb": 228.0},
            {"host": "aarch64-darwin-5.lan", "state": "idle", "detail": "warn",
             "disk_used_pct": 84, "disk_avail_gb": 35.0, "disk_total_gb": 228.0},
        ])
        self.assertIn('data-disk-level="ok"', html)
        self.assertIn('data-disk-level="crit"', html)
        self.assertIn('data-disk-level="warn"', html)
        self.assertIn("75%", html)
        self.assertIn("55.0G free", html)
        self.assertIn("99%", html)
        self.assertIn("3.0G free", html)
        self.assertIn('class="disk-ring-arc"', html)

        js = dc.live_client_js()
        self.assertIn(".remote-disk-wheel", js)
        self.assertIn("disk_used_pct", js)
        self.assertIn("disk_avail_gb", js)

    # --- Negative (-) ---

    def test_negative_malformed_disk_inputs_fail_closed(self) -> None:
        # Malformed disk_avail_gb in host entry fails closed
        for bad in (-1.0, "bad", float("nan"), float("inf"), True):
            ok, _ = rq._host_disk_ok({"disk_avail_gb": bad}, 10.0)
            self.assertFalse(ok, f"expected fail-closed for {bad!r}")

        # Malformed DISK_KB lines return None
        for bad_line in (
            "",
            "DISK_KB:0:0:0:0%",
            "DISK_KB:-10:5:5:50%",
            "DISK_KB:notanint:1:2:3%",
            "OTHER:100:50:50:50%",
        ):
            self.assertIsNone(rpd._parse_disk_kb_line(bad_line))

        # Malformed wheel inputs render safe unknown fallback
        wheel_unknown = rpd._render_disk_wheel_svg(None, None, None)
        self.assertIn('data-disk-level="unknown"', wheel_unknown)
        self.assertIn("disk n/a", wheel_unknown)
        wheel_bad = rpd._render_disk_wheel_svg("nan", True, -5)
        self.assertIn('data-disk-level="unknown"', wheel_bad)

        # SSH failure in _check_remote_disk_gb fails closed
        with tempfile.TemporaryDirectory() as td:
            fake_repo = Path(td)
            (fake_repo / "scripts").mkdir()
            ssh = fake_repo / "scripts" / "remote_ssh.sh"
            ssh.write_text("#!/bin/sh\nexit 255\n", encoding="utf-8")
            ssh.chmod(ssh.stat().st_mode | stat.S_IXUSR)
            ok, avail = rq._check_remote_disk_gb(
                "aarch64-darwin-4.lan", 10.0, repo=fake_repo)
            self.assertFalse(ok)
            self.assertIsNone(avail)


if __name__ == "__main__":
    unittest.main()
