# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for scripts/wake_coordinator.py."""

from __future__ import annotations

import json
import os
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "wake_coordinator.py"

if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import wake_coordinator as wc  # noqa: E402


def run_cli(*argv: str, env_extra: dict | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if env_extra:
        env.update(env_extra)
    return subprocess.run(
        [sys.executable, str(SCRIPT), *argv],
        capture_output=True,
        text=True,
        timeout=60,
        env=env,
    )


def last_json(proc: subprocess.CompletedProcess) -> dict:
    lines = [ln for ln in proc.stdout.splitlines() if ln.strip()]
    assert lines, f"expected JSON output, got stdout={proc.stdout!r} stderr={proc.stderr!r}"
    return json.loads(lines[-1])


def emit(state_dir: str, queue: str, slot: str, *extra: str) -> subprocess.CompletedProcess:
    return run_cli(
        "emit", "--queue", queue, "--slot", slot, "--rc", "0",
        "--state-dir", state_dir, "--dry-run", *extra,
    )


class WakeCoordinatorTriadTest(unittest.TestCase):
    """Positive, negative, and regression tests for the wake coordinator."""

    # ---- Positive (+) ----

    def test_positive_builders_coalesce_rate_limit_and_wake_on_batch(self):
        with tempfile.TemporaryDirectory() as tmp:
            first = last_json(emit(tmp, "builders", "darwin-1"))
            self.assertEqual(first["action"], "coalesced", first)
            self.assertEqual(first["pending_count"], 1)

            # Second drained builder satisfies >=2 threshold and wakes immediately on cold clock.
            second = last_json(emit(tmp, "builders", "darwin-3"))
            self.assertEqual(second["action"], "wake", second)
            self.assertEqual(second["pending_count"], 2)

            # 10s later a 2-builder batch is still rate-limited under 1800s cooldown.
            emit(tmp, "builders", "darwin-4")
            fourth = last_json(emit(tmp, "builders", "darwin-5"))
            self.assertEqual(fourth["action"], "rate_limited", fourth)

            # After 1800s cooldown elapses, the next pending >=2 batch wakes again.
            lw = Path(tmp, "builders", ".last_wake.json")
            doc = json.loads(lw.read_text())
            doc["last_wake_ts"] = time.time() - 1801.0
            lw.write_text(json.dumps(doc))
            fifth = last_json(emit(tmp, "builders", "darwin-1"))
            self.assertEqual(fifth["action"], "wake", fifth)

    def test_positive_muse_coalesces_then_wakes_on_batch(self):
        with tempfile.TemporaryDirectory() as tmp:
            for i in range(1, 5):
                res = last_json(emit(tmp, "muse", f"slot{i}"))
                self.assertEqual(res["action"], "coalesced", res)
            fifth = last_json(emit(tmp, "muse", "slot5"))
            self.assertEqual(fifth["action"], "wake", fifth)
            for slot in ("slot1", "slot2", "slot3", "slot4", "slot5"):
                self.assertIn(f"{slot}(rc=0)", fifth["payload"], fifth)

    def test_positive_muse_wakes_on_max_wait(self):
        with tempfile.TemporaryDirectory() as tmp:
            stale = last_json(emit(tmp, "muse", "slot-old", "--max-wait-s", "3600"))
            self.assertEqual(stale["action"], "coalesced", stale)
            # Age the first receipt past max_wait_s and reset the wake clock.
            rec = Path(tmp, "muse", "slot-old.done.json")
            doc = json.loads(rec.read_text())
            doc["finished_at"] = time.time() - 2000.0
            rec.write_text(json.dumps(doc))
            Path(tmp, "muse", ".last_wake.json").write_text(
                json.dumps({"last_wake_ts": time.time() - 3600.0})
            )
            wake = last_json(emit(tmp, "muse", "slot1", "--max-wait-s", "1800"))
            self.assertEqual(wake["action"], "wake", wake)
            self.assertEqual(wake["pending_count"], 2, wake)

    def test_positive_drain_and_status(self):
        with tempfile.TemporaryDirectory() as tmp:
            emit(tmp, "builders", "darwin-1", "--job", "perf")
            emit(tmp, "muse", "slot1")
            emit(tmp, "muse", "slot2")

            st = last_json(run_cli("status", "--queue", "all", "--state-dir", tmp, "--json"))
            self.assertEqual(st["queues"]["muse"]["pending_count"], 2, st)
            self.assertEqual(st["queues"]["builders"]["pending_count"], 1, st)

            drained = last_json(run_cli("drain", "--queue", "all", "--state-dir", tmp, "--json"))
            self.assertEqual(drained["count"], 3, drained)
            slots = [
                r["slot"] for receipts in drained["receipts"].values() for r in receipts
            ]
            self.assertCountEqual(slots, ["darwin-1", "slot1", "slot2"])

            # Drain clears cleanly: second drain is empty.
            empty = last_json(run_cli("drain", "--queue", "all", "--state-dir", tmp, "--json"))
            self.assertEqual(empty["count"], 0, empty)
            st2 = last_json(run_cli("status", "--queue", "all", "--state-dir", tmp, "--json"))
            self.assertEqual(st2["queues"]["muse"]["pending_count"], 0, st2)

    def test_positive_concurrent_emits_stay_atomic(self):
        with tempfile.TemporaryDirectory() as tmp:
            errors: list = []

            def worker(i: int) -> None:
                try:
                    proc = emit(tmp, "muse", f"slot{i:02d}")
                    if proc.returncode != 0:
                        errors.append((i, proc.stderr))
                except Exception as exc:  # noqa: BLE001
                    errors.append((i, repr(exc)))

            threads = [threading.Thread(target=worker, args=(i,)) for i in range(8)]
            for t in threads:
                t.start()
            for t in threads:
                t.join()
            self.assertEqual(errors, [])

            # Zero lost receipts, zero corrupted JSON.
            drained = last_json(run_cli("drain", "--queue", "muse", "--state-dir", tmp, "--json"))
            self.assertEqual(drained["count"], 8, drained)
            self.assertCountEqual(
                [r["slot"] for r in drained["receipts"]["muse"]],
                [f"slot{i:02d}" for i in range(8)],
            )

    # ---- Negative (-) ----

    def test_negative_bad_slot_names_fail_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            for bad in ("../evil", "a/b", "", "   ", "..", "-x"):
                proc = run_cli(
                    "emit", "--queue", "muse", "--slot", bad, "--rc", "0",
                    "--state-dir", tmp, "--dry-run",
                )
                self.assertNotEqual(proc.returncode, 0, f"slot={bad!r}")
            # NUL bytes cannot cross execve: exercise the guard in-process.
            import contextlib  # noqa: PLC0415
            import io  # noqa: PLC0415

            with contextlib.redirect_stdout(io.StringIO()):
                with self.assertRaises(SystemExit):
                    wc.sanitize_slot("a\x00b")
            # No receipt file escaped the queue dir.
            leftovers = [p for p in Path(tmp).rglob("*.done.json")]
            self.assertEqual(leftovers, [])

    def test_negative_unknown_queue_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            proc = run_cli(
                "emit", "--queue", "bogus", "--slot", "slot1", "--rc", "0",
                "--state-dir", tmp, "--dry-run",
            )
            self.assertNotEqual(proc.returncode, 0, proc.stdout)
            proc2 = run_cli("drain", "--queue", "bogus", "--state-dir", tmp, "--json")
            self.assertNotEqual(proc2.returncode, 0, proc2.stdout)

    def test_negative_missing_tmux_keeps_receipt_for_fallback(self):
        with tempfile.TemporaryDirectory() as tmp:
            empty_path = tempfile.mkdtemp()  # no tmux, no timeout on PATH
            run_cli(
                "emit", "--queue", "builders", "--slot", "darwin-3", "--rc", "0",
                "--state-dir", tmp,
                env_extra={"PATH": empty_path},
            )
            proc = run_cli(
                "emit", "--queue", "builders", "--slot", "darwin-1", "--rc", "0",
                "--state-dir", tmp,
                env_extra={"PATH": empty_path},
            )
            decision = last_json(proc)
            self.assertFalse(decision.get("delivered", True), decision)
            # Receipt stays pending for the safety-net fallback timer.
            pending = Path(tmp, "builders", "darwin-1.done.json")
            self.assertTrue(pending.exists(), decision)
            rec = json.loads(pending.read_text())
            self.assertEqual(rec["slot"], "darwin-1")

    # ---- Regression ----

    def test_regression_debounce_cooldown_and_batch_thresholds(self):
        self.assertGreaterEqual(wc.QUEUE_DEFAULTS["builders"]["cooldown_s"], 1800)
        self.assertGreaterEqual(wc.QUEUE_DEFAULTS["builders"]["min_batch"], 2)
        self.assertGreaterEqual(wc.QUEUE_DEFAULTS["muse"]["cooldown_s"], 1800)
        self.assertGreaterEqual(wc.QUEUE_DEFAULTS["muse"]["min_batch"], 5)

    def test_regression_tmux_uses_two_calls_with_bounded_timeout(self):
        calls: list = []
        real_run = subprocess.run

        def fake_run(argv, **kwargs):
            calls.append((argv, kwargs))
            return real_run(["true"], **{k: v for k, v in kwargs.items() if k != "timeout"})

        import unittest.mock as mock  # noqa: PLC0415

        with mock.patch.object(wc.subprocess, "run", side_effect=fake_run):
            wc._deliver_tmux_wake("%37", "[EVENT:BUILDER_DONE count=1 slots=<s1(rc=0)>] x")

        self.assertEqual(len(calls), 2, calls)
        first_argv, first_kw = calls[0]
        second_argv, second_kw = calls[1]
        # Message and Enter are never combined in one send-keys call.
        self.assertIn("-l", first_argv)
        self.assertNotIn("C-m", first_argv)
        self.assertEqual(second_argv[-1], "C-m")
        self.assertNotIn("-l", second_argv)
        for _argv, kw in calls:
            bound = kw.get("timeout", None)
            self.assertIsNotNone(bound, kw)
            self.assertLessEqual(bound, 10, kw)
        wrapped = [c[0] for c in calls if c[0][0] == "timeout"]
        for argv in wrapped:
            self.assertLessEqual(int(argv[1]), 10, argv)

    def test_regression_ten_rapid_muse_completions_cause_at_most_one_wake(self):
        with tempfile.TemporaryDirectory() as tmp:
            wakes = 0
            for i in range(10):
                decision = last_json(emit(tmp, "muse", f"slot{i}"))
                if decision["action"] == "wake":
                    wakes += 1
            self.assertLessEqual(wakes, 1, f"thrash: {wakes} wakes for 10 rapid completions")


if __name__ == "__main__":
    unittest.main()
