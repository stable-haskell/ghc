# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for scripts/supervisor_daemon.py.

(+) Positive: healthy tick is silent, authorized failover suppresses
    false fleet-shape warnings, real burn/dashboard/disk/idle-Mac
    violations each raise exactly one named-target notify-pane event,
    heartbeat fires after a quiet period.
(-) Negative: missing/unauthorized/unknown provider files never
    suppress, corrupt queue payloads and unparseable `df` output fail
    closed, invalid CLI flags are rejected, resolver never emits raw %N.
(regression): exact reproducers — healthy tick emits 0 notifications;
    corrupt provider_state.json fails closed with full escalation.
"""
from __future__ import annotations

import json
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import supervisor_daemon as sd

NAMED_TARGET = "test-session:0.0"

# Real implementation captured at import (DaemonTickCase.setUp patches
# sd.probe_remote_disks per-test; this alias stays pristine).
_REAL_PROBE_REMOTE_DISKS = sd.probe_remote_disks


class DaemonTickCase(unittest.TestCase):
    """Tick harness with all side effects captured (no subprocesses)."""

    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        (self.root / "scripts").mkdir()
        self.log_file = str(self.root / "health.jsonl")
        self.provider_file = str(self.root / "provider_state.json")
        self.heartbeat_file = str(self.root / "heartbeat")
        self.sent: list[tuple[str, str, bool]] = []
        self._env = os.environ.get("SUPERVISOR_DAEMON_TEST")
        os.environ["SUPERVISOR_DAEMON_TEST"] = "1"
        self.addCleanup(self._restore_env)
        self._patches = [
            mock.patch.object(sd, "run_token_audit", return_value=[]),
            mock.patch.object(sd, "run_integrity_checks", return_value=[]),
            mock.patch.object(
                sd, "fetch_queue_snapshot",
                return_value=(self._idle_queue(), None)),
            mock.patch.object(sd, "probe_remote_disks", return_value=[]),
            mock.patch.object(sd, "resolve_notify_target",
                              return_value=NAMED_TARGET),
        ]
        for patcher in self._patches:
            mocked = patcher.start()
            self.addCleanup(patcher.stop)
            name = patcher.attribute
            if name == "run_token_audit":
                self.mock_audit = mocked
            elif name == "run_integrity_checks":
                self.mock_integrity = mocked
            elif name == "fetch_queue_snapshot":
                self.mock_queue = mocked
            elif name == "probe_remote_disks":
                self.mock_disk = mocked
        real_send = sd.send_alert

        def _capture(target: str, message: str, dry_run: bool,
                     timeout_s: int = 30) -> bool:
            self.sent.append((target, message, dry_run))
            self.assertFalse(real_send is None)
            return True

        send_patcher = mock.patch.object(sd, "send_alert",
                                         side_effect=_capture)
        send_patcher.start()
        self.addCleanup(send_patcher.stop)

    def _restore_env(self) -> None:
        if self._env is None:
            os.environ.pop("SUPERVISOR_DAEMON_TEST", None)
        else:
            os.environ["SUPERVISOR_DAEMON_TEST"] = self._env

    @staticmethod
    def _idle_queue() -> dict:
        """Queue snapshot with nothing queued/running (no idle action)."""
        return {"queued": [], "running": [], "recent": []}

    def _args(self, **overrides: object) -> object:
        argv = ["--once", "--repo-root", str(self.root),
                "--log-file", self.log_file,
                "--provider-state", self.provider_file,
                "--heartbeat-file", self.heartbeat_file,
                "--heartbeat-every-s", "0"]
        ns = sd.build_parser().parse_args(argv)
        for key, value in overrides.items():
            setattr(ns, key, value)
        return ns

    def _write_provider(self, payload: object) -> None:
        Path(self.provider_file).write_text(json.dumps(payload),
                                            encoding="utf-8")

    def _last_record(self) -> dict:
        lines = Path(self.log_file).read_text(
            encoding="utf-8").strip().splitlines()
        self.assertTrue(lines, "health log must carry one record per tick")
        return json.loads(lines[-1])

    # -- regression ----------------------------------------------------

    def test_regression_healthy_tick_zero_notifications(self) -> None:
        """Exact reproducer: all green => rc 0, 0 alerts, healthy record."""
        rc = sd.tick(self._args())
        self.assertEqual(rc, 0)
        self.assertEqual(self.sent, [])
        record = self._last_record()
        self.assertTrue(record["healthy"])
        self.assertEqual(record["warnings"], [])
        self.assertFalse(record["notified"])

    def test_regression_corrupt_provider_state_fails_closed(self) -> None:
        """Corrupt JSON => no suppression + PROVIDER_STATE_CORRUPT alert."""
        Path(self.provider_file).write_text("{not json",
                                            encoding="utf-8")
        self.mock_audit.return_value = ["LOW_CONCURRENCY: live_muse_count=0"]
        rc = sd.tick(self._args())
        self.assertEqual(rc, 1)
        self.assertEqual(len(self.sent), 1)
        target, message, _ = self.sent[0]
        self.assertEqual(target, NAMED_TARGET)
        self.assertIn("PROVIDER_STATE_CORRUPT", message)
        self.assertIn("LOW_CONCURRENCY", message)
        record = self._last_record()
        self.assertFalse(record["healthy"])
        self.assertTrue(record["notified"])

    # -- positive (+) --------------------------------------------------

    def test_positive_authorized_claude_failover_suppresses_shape(self) -> None:
        """Authorized claude failover hides false LOW_CONCURRENCY/DRIFT."""
        self._write_provider({"active_provider": "claude",
                              "authorized": True})
        self.mock_audit.return_value = [
            "LOW_CONCURRENCY: live_muse_count=0 (< 8 floor)",
            "DRIFT muse: 3 non-muse-spark-1.3 worker(s)",
        ]
        rc = sd.tick(self._args())
        self.assertEqual(rc, 0)
        self.assertEqual(self.sent, [])
        self.assertTrue(self._last_record()["healthy"])

    def test_positive_grok_failover_suppresses_shape(self) -> None:
        """Authorized grok failover behaves identically to claude."""
        self._write_provider({"active_provider": "grok"})
        self.mock_audit.return_value = ["LOW_CONCURRENCY: live_muse_count=0"]
        rc = sd.tick(self._args())
        self.assertEqual(rc, 0)
        self.assertEqual(self.sent, [])

    def test_positive_real_burn_still_escalates_during_failover(self) -> None:
        """BURN findings are never suppressed, even during failover."""
        self._write_provider({"active_provider": "claude"})
        self.mock_audit.return_value = [
            "BURN tier2_hydrogen: 41.0/hr turns in 2h (> 35.0/hr budget)",
        ]
        rc = sd.tick(self._args())
        self.assertEqual(rc, 1)
        self.assertEqual(len(self.sent), 1)
        self.assertIn("BURN", self.sent[0][1])

    def test_positive_dashboard_failure_single_named_alert(self) -> None:
        """A failed integrity gate raises exactly one named-target event."""
        self.mock_integrity.return_value = [
            "CHECK_FAILED project (rc=1): nav: project-dashboard.html drifted"
        ]
        rc = sd.tick(self._args(notify_target=None))
        self.assertEqual(rc, 1)
        self.assertEqual(len(self.sent), 1)
        target, message, _ = self.sent[0]
        self.assertEqual(target, NAMED_TARGET)
        self.assertFalse(target.startswith("%"))
        self.assertIn("CHECK_FAILED project", message)

    def test_positive_idle_mac_with_queued_work_alerts_once(self) -> None:
        """Idle darwin-5 while darwin-3 holds queued work => one alert."""
        self.mock_queue.return_value = ({
            "queued": [{"id": "j1", "host": "aarch64-darwin-3.lan"}],
            "running": [{"id": "j0", "host": "aarch64-darwin-4.lan"}],
            "recent": [],
        }, None)
        rc = sd.tick(self._args(notify_target=None))
        self.assertEqual(rc, 1)
        self.assertEqual(len(self.sent), 1)
        target, message, _ = self.sent[0]
        self.assertFalse(target.startswith("%"))
        self.assertIn("IDLE_MAC", message)
        self.assertIn("darwin-5", message)

    def test_positive_disk_low_alerts(self) -> None:
        """Remote disk under the 30 GiB floor raises one alert."""
        self.mock_disk.return_value = ["DISK_LOW darwin-4 free=11.2GiB"]
        rc = sd.tick(self._args())
        self.assertEqual(rc, 1)
        self.assertEqual(len(self.sent), 1)
        self.assertIn("DISK_LOW", self.sent[0][1])

    def test_positive_heartbeat_after_quiet_period(self) -> None:
        """Healthy + stale heartbeat => one quiet heartbeat, then silence."""
        Path(self.heartbeat_file).write_text("0.0", encoding="utf-8")
        rc = sd.tick(self._args(notify_target=NAMED_TARGET,
                                heartbeat_every_s=43200))
        self.assertEqual(rc, 0)
        self.assertEqual(len(self.sent), 1)
        self.assertIn("heartbeat", self.sent[0][1])

    # -- negative (-) --------------------------------------------------

    def test_negative_missing_provider_file_no_suppression(self) -> None:
        """Absent provider file is not a failover: warnings stand."""
        self.assertFalse(Path(self.provider_file).exists())
        self.mock_audit.return_value = ["LOW_CONCURRENCY: live_muse_count=0"]
        rc = sd.tick(self._args())
        self.assertEqual(rc, 1)
        self.assertEqual(len(self.sent), 1)

    def test_negative_unauthorized_flag_no_suppression(self) -> None:
        """Explicit authorized:false never suppresses fleet warnings."""
        self._write_provider({"active_provider": "claude",
                              "authorized": False})
        self.mock_audit.return_value = ["LOW_CONCURRENCY: live_muse_count=0"]
        rc = sd.tick(self._args())
        self.assertEqual(rc, 1)
        self.assertEqual(len(self.sent), 1)

    def test_negative_unknown_provider_no_suppression(self) -> None:
        """Unknown provider names never suppress fleet warnings."""
        self._write_provider({"active_provider": "other"})
        self.mock_audit.return_value = ["LOW_CONCURRENCY: live_muse_count=1"]
        rc = sd.tick(self._args())
        self.assertEqual(rc, 1)
        self.assertEqual(len(self.sent), 1)

    def test_negative_unreachable_queue_stays_silent(self) -> None:
        """Cockpit down is 'if reachable': no false alarm, noted only."""
        self.mock_queue.return_value = (None, "unreachable: refused")
        rc = sd.tick(self._args())
        self.assertEqual(rc, 0)
        self.assertEqual(self.sent, [])
        self.assertIn("unreachable", self._last_record()["details"]["queue"])

    def test_negative_invalid_cli_flags_rejected(self) -> None:
        """Non-positive intervals fail closed with usage errors."""
        self.assertEqual(sd.main(["--once", "--interval-s", "0"]), 2)
        self.assertEqual(sd.main(["--once", "--heartbeat-every-s", "-1"]), 2)

    def test_negative_unparseable_df_warns_not_crashes(self) -> None:
        """Garbage df output becomes a probe warning, never a crash."""
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.object(sd, "run_check",
                                   return_value=(0, "total garbage\n")):
                warns = _REAL_PROBE_REMOTE_DISKS(
                    Path(tmp) / "scripts")
        # Fleet-wide probe: 3 Darwin Macs + x86_64-linux-9 (linux-9
        # wiring); every host fails closed with its own warning.
        self.assertEqual(len(warns), 3 + len(sd.REMOTE_LINUX_HOSTS))
        self.assertTrue(all(w.startswith("DISK_PROBE_UNPARSEABLE")
                            for w in warns))
        self.assertTrue(any("x86_64-linux-9" in w for w in warns))


class PureFunctionCase(unittest.TestCase):
    """Unit coverage for the failover/queue/disk pure functions."""

    def test_filter_keeps_burn_and_thrash_during_failover(self) -> None:
        """Only fleet-shape warnings are suppressed, nothing else."""
        warns = ["BURN tier2_hydrogen: 40/hr",
                 "THRASH tier2_tmux: task_count=5",
                 "LOW_CONCURRENCY: live_muse_count=0",
                 "DRIFT muse: 1 non-muse-spark-1.3 worker(s)",
                 "STALE_PERF: latest snap is 30.0h old"]
        self.assertEqual(
            sd.filter_failover_warnings(warns, True),
            ["BURN tier2_hydrogen: 40/hr",
             "THRASH tier2_tmux: task_count=5",
             "STALE_PERF: latest snap is 30.0h old"])
        self.assertEqual(sd.filter_failover_warnings(warns, False), warns)

    def test_read_provider_state_variants(self) -> None:
        """Missing/corrupt/schema-bad files all fail closed, never raise."""
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "absent.json"
            self.assertEqual(sd.read_provider_state(missing),
                             (None, False, None))
            bad = Path(tmp) / "bad.json"
            bad.write_text("{oops", encoding="utf-8")
            provider, active, err = sd.read_provider_state(bad)
            self.assertFalse(active)
            self.assertIsNotNone(err)
            schema = Path(tmp) / "schema.json"
            schema.write_text(json.dumps(["not", "an", "object"]),
                              encoding="utf-8")
            self.assertEqual(sd.read_provider_state(schema)[1], False)
            empty = Path(tmp) / "empty.json"
            empty.write_text(json.dumps({}), encoding="utf-8")
            self.assertIsNotNone(sd.read_provider_state(empty)[2])

    def test_analyze_queue_empty_and_malformed(self) -> None:
        """Empty queue is silent; malformed bands fail closed loudly."""
        self.assertEqual(sd.analyze_queue({"queued": [], "running": []}), [])
        warns = sd.analyze_queue({"queued": "nope", "running": []})
        self.assertTrue(any(w.startswith("QUEUE_UNPARSEABLE") for w in warns))

    def test_parse_df_available_gib(self) -> None:
        """512-byte `df -k` parsing with GiB conversion and garbage guard."""
        out = ("Filesystem 1024-blocks Used Available Capacity\n"
               "/dev/disk3s1 100000000 80000000 20971520 80% /\n")
        self.assertAlmostEqual(sd.parse_df_available_gib(out), 20.0)
        self.assertIsNone(sd.parse_df_available_gib("garbage"))
        self.assertIsNone(sd.parse_df_available_gib(""))

    def test_resolve_never_returns_raw_percent(self) -> None:
        """%N hits promote to named targets; tmux failure falls back."""
        fake_roles = mock.MagicMock()
        fake_roles.resolve_pane.return_value = "%37"
        with mock.patch.dict(sys.modules, {"tmux_roles": fake_roles}):
            good = mock.Mock(returncode=0,
                             stdout="neon-sess:main.2\n")
            with mock.patch.object(sd.subprocess, "run",
                                   return_value=good):
                self.assertEqual(sd.resolve_notify_target(),
                                 "neon-sess:main.2")
            with mock.patch.object(sd.subprocess, "run",
                                   side_effect=OSError("no tmux")):
                self.assertEqual(sd.resolve_notify_target(),
                                 sd.SUPERVISOR_ROLE)
        fake_roles.resolve_pane.return_value = "named:0.1"
        with mock.patch.dict(sys.modules, {"tmux_roles": fake_roles}):
            self.assertEqual(sd.resolve_notify_target(), "named:0.1")

    def test_regression_long_audit_json_parses_fully(self) -> None:
        """Defect reproducer: >15-line --json must not be tail-shredded."""
        payload = {"warnings": ["BURN tier2_hydrogen: 40/hr"],
                   "pad": ["x"] * 40}
        full = json.dumps(payload, indent=2)
        self.assertGreater(len(full.splitlines()), 15)
        proc = mock.Mock(returncode=0, stdout=full, stderr="")
        with mock.patch.object(sd.subprocess, "run", return_value=proc):
            self.assertEqual(sd.run_token_audit(Path("/nonexistent")),
                             ["BURN tier2_hydrogen: 40/hr"])

    def test_negative_audit_timeout_fails_closed(self) -> None:
        """Audit timeout yields an escalation, never silent health."""
        with mock.patch.object(sd.subprocess, "run",
                               side_effect=sd.subprocess.TimeoutExpired(
                                   cmd="audit", timeout=120)):
            warns = sd.run_token_audit(Path("/nonexistent"))
        self.assertEqual(len(warns), 1)
        self.assertTrue(warns[0].startswith("TOKEN_AUDIT_UNAVAILABLE"))

    def test_alert_message_single_line_bounded(self) -> None:
        """Alert is one compact line even with many warnings."""
        msg = sd.build_alert_message(["w" + str(i) for i in range(10)])
        self.assertNotIn("\n", msg)
        self.assertIn("10 exception(s)", msg)
        self.assertIn("+4 more", msg)


class RepoScopedMuseCountTest(unittest.TestCase):
    """INV-QUAL-007 triad: audit_token_burn counts only the jvm-ghc fleet.

    Regression anchor: on 2026-12-07 live_muse_count covered every muse
    process on the Mac (iohk/redeye, bean-index workers included), so the
    supervisor never fired LOW_CONCURRENCY while jvm-ghc sat at 0 workers.
    """

    REDEYE_LINES = [
        "24209 muse exec --model muse-spark-1.3 --contributor-mode on "
        "--reasoning-effort high --trust-workspace --yolo --worktree off "
        "--workspace /Users/angerman/Projects/iohk/redeye "
        "--prompt-file /tmp/exploit-suite-2026-12-07/scouts/scout-73.md --json",
        "24459 muse exec --model muse-spark-1.3 --contributor-mode on "
        "--reasoning-effort high --trust-workspace --yolo --worktree off "
        "--workspace /Users/angerman/Projects/iohk/redeye "
        "--prompt-file /tmp/style-suite-2026-12-07/scouts/w60.md --json",
    ]
    BEAN_LINES = [
        "99991 muse exec --model muse-spark-1.3 --yolo --worktree off "
        "--workspace /Users/angerman/Projects/iohk/bean-index "
        "--prompt-file /tmp/bean-suite/scouts/b7.md --json",
    ]
    JVM_LINES = [
        "55555 muse exec --model muse-spark-1.3 --yolo --worktree off "
        "--workspace /Users/angerman/Projects/jvm-ghc/fleet/worktrees/wt-foo "
        "--prompt-file /tmp/y.md --json",
        "55556 muse exec --model muse-spark-1.3 --yolo "
        "--prompt-file /Users/angerman/.gemini/antigravity-cli/brain/abc/"
        "scratch/speed_s3_harvest_and_burn.md --json",
    ]

    def setUp(self) -> None:
        sys.path.insert(0, str(ROOT / "scripts")) \
            if str(ROOT / "scripts") not in sys.path else None
        import audit_token_burn as atb
        self.atb = atb

    # -- positive (+) --------------------------------------------------

    def test_positive_jvm_ghc_markers_counted(self) -> None:
        """Explicit jvm-ghc markers (workspace, worktrees, wt-) all count."""
        lines = [
            "1 muse exec --model muse-spark-1.3 --workspace /x/jvm-ghc --json",
            "2 muse exec --model muse-spark-1.3 --workspace /x/batch18/wt-a --json",
            "3 muse exec --model muse-spark-1.3 --workspace /x/w18 --json",
            "4 muse exec --model muse-spark-1.3 --workspace /x/fleet/pool/s1 --json",
            "5 muse exec --model muse-spark-1.3 --workspace /x/fleet/worktrees/wt-b --json",
        ]
        ps = self.atb.audit_muse_ps_lines(lines)
        self.assertEqual(ps["live_muse_count"], 5)
        self.assertEqual(ps["live_muse_total_host"], 5)
        self.assertEqual(ps["foreign_muse_count"], 0)

    def test_positive_ambiguous_coordinator_lines_still_count(self) -> None:
        """Marker-free coordinator scratch lines stay counted (no overcut)."""
        ps = self.atb.audit_muse_ps_lines([
            "100 muse exec --yolo --model muse-spark-1.3 --prompt-file a.md",
        ])
        self.assertEqual(ps["live_muse_count"], 1)

    # -- negative (-) --------------------------------------------------

    def test_negative_foreign_repos_excluded_zero_live(self) -> None:
        """Only redeye/bean-index workers => live_muse_count is 0."""
        ps = self.atb.audit_muse_ps_lines(
            self.REDEYE_LINES + self.BEAN_LINES)
        self.assertEqual(ps["live_muse_count"], 0)
        self.assertEqual(ps["live_muse_total_host"], 3)
        self.assertEqual(ps["foreign_muse_count"], 3)
        warns = self.atb.evaluate_findings(
            {"coordinators": {}, "muse": ps, "tier2_tmux": {}})
        low = [w for w in warns if w.startswith("LOW_CONCURRENCY")]
        self.assertEqual(len(low), 1)
        self.assertIn("live_muse_count=0", low[0])
        self.assertIn("host_total=3", low[0])

    def test_negative_mixed_fleet_counts_only_jvm_ghc(self) -> None:
        """2 jvm-ghc + 3 foreign => live 2, total 5, LOW_CONCURRENCY fires."""
        ps = self.atb.audit_muse_ps_lines(
            self.JVM_LINES + self.REDEYE_LINES + self.BEAN_LINES)
        self.assertEqual(ps["live_muse_count"], 2)
        self.assertEqual(ps["live_muse_total_host"], 5)
        self.assertEqual(ps["foreign_muse_count"], 3)
        warns = self.atb.evaluate_findings(
            {"coordinators": {}, "muse": ps, "tier2_tmux": {}})
        self.assertTrue(any(w.startswith("LOW_CONCURRENCY") for w in warns))

    def test_negative_wrappers_still_ignored_with_foreign_mix(self) -> None:
        """timeout/kill-trap wrappers never count, even beside foreign lines."""
        ps = self.atb.audit_muse_ps_lines([
            "101 timeout -k 30 2400 muse exec --model muse-spark-1.3 --json",
            "102 /path/muse-kill-trap/bin/muse exec --model muse-spark-1.3",
        ] + self.REDEYE_LINES)
        self.assertEqual(ps["live_muse_count"], 0)
        self.assertEqual(ps["live_muse_total_host"], 2)
        self.assertEqual(ps["foreign_muse_count"], 2)

    def test_negative_foreign_wrong_model_not_attributed(self) -> None:
        """A foreign worker's model flag is not our fleet's DRIFT."""
        ps = self.atb.audit_muse_ps_lines([
            "1 muse exec --model other-model --workspace /x/redeye --json",
        ])
        self.assertEqual(ps["live_muse_count"], 0)
        self.assertEqual(ps["wrong_model"], [])

    # -- regression ------------------------------------------------------

    def test_regression_2026_12_07_live_shape(self) -> None:
        """Exact live shape: redeye + wrapped coords + bare coord prompts."""
        lines = list(self.REDEYE_LINES)
        lines += [
            "28055 timeout 1800 muse exec --yolo --model muse-spark-1.3 "
            "--prompt-file /x/scratch/speed_s3_harvest_and_burn.md",
            "28057 muse exec --yolo --model muse-spark-1.3 "
            "--prompt-file /x/scratch/speed_s3_harvest_and_burn.md",
            "28059 muse exec --yolo --model muse-spark-1.3 "
            "--prompt-file /x/scratch/speed_s2_wave_runner.md",
        ]
        ps = self.atb.audit_muse_ps_lines(lines)
        self.assertEqual(ps["live_muse_count"], 2)
        self.assertEqual(ps["live_muse_total_host"], 4)
        self.assertEqual(ps["foreign_muse_count"], 2)
        warns = self.atb.evaluate_findings(
            {"coordinators": {}, "muse": ps, "tier2_tmux": {}})
        self.assertTrue(any(w.startswith("LOW_CONCURRENCY") for w in warns))

    def test_regression_classify_units(self) -> None:
        """Foreign wins over jvm markers; matching is case-insensitive."""
        self.assertEqual(
            self.atb.classify_muse_worker("muse exec --workspace /x/REDEYE"),
            "foreign")
        self.assertEqual(
            self.atb.classify_muse_worker(
                "muse exec --workspace /x/jvm-ghc /x/redeye"),
            "foreign")
        self.assertEqual(
            self.atb.classify_muse_worker("muse exec --workspace /x/wt-7"),
            "jvm-ghc")
        self.assertEqual(
            self.atb.classify_muse_worker("muse exec --prompt-file a.md"),
            "ambiguous")


if __name__ == "__main__":
    unittest.main()
