#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""034500Z: no-token soft-continue must retain args-queried rows for process-shape.

Committed capture
``2026-08-29T034500Z-0020-rev47-d9c-one-shot-execution-clearance-v5`` (immutable):

- ``attribution-probe-result.json`` sha256
  ``78784d49bd5578e51d32881c27014d7044c535d5ecd6f210776e34137914e831``:
  ``zero_daemon_candidates_while_alive``, ``worst_state`` ok, soft-continue,
  169 polls, ``polls_with_daemon_candidate`` 0, ``pid_reuse_detected`` false.
- ``bounded-discovery-trace.json``: client_pgid 94604; candidates 63990 /
  94604 / 94611; ``step_4_nix_args_pids`` [63990, 94611]; associated null.
- ``process-shape-snapshot.json``: ``no_process_rows_recorded`` even though
  step_4 args queries returned.

Defect: ``fail(..., 'no drv-token daemon candidate')`` omits ``rows=``, so
``_bounded_sample_fail`` defaults to ``[]`` and process-shape loses argv
evidence required to see ``drv_token_present_in_argv``.
"""
from __future__ import annotations

import hashlib
import json
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import nix_tree_attribution as nta  # noqa: E402
from nix_tree_attribution import (  # noqa: E402
    AttributionState,
    BOUNDED_PS_COMM_ONLY,
    BOUNDED_PS_GROUP,
    BOUNDED_PS_IDENTITY,
    BOUNDED_PS_TOPOLOGY,
)

EVIDENCE_034500Z = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-29T034500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)
RESULT_SHA256 = (
    "78784d49bd5578e51d32881c27014d7044c535d5ecd6f210776e34137914e831"
)
TRACE_SHA256 = (
    "d3b22733f628518a9eadf007999f93c1cf985aa35697b95002041e808b9884f1"
)
SHAPE_SHA256 = (
    "a23ea3949b5d69d2de60d661f627078e7f660d5b89022bae787f75460ab742f4"
)
DRV_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"
DAEMON_FULL = (
    "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon"
)
DAEMON_TRUNC = "/nix/store/8hznc"
CLIENT = 94604
IDLE = 63990
WORKER = 94611
LSTART_IDLE = "Fri Aug 28 14:04:55 2026"
LSTART_CLIENT = "Sat Aug 29 12:53:34 2026"
LSTART_WORKER = "Sat Aug 29 12:53:34 2026"


def _sha(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _line(
    pid: int,
    ppid: int,
    pgid: int,
    uid: int,
    lstart: str,
    comm: str,
    args: str = "",
) -> str:
    base = f"{pid} {ppid} {pgid} {uid} {lstart}     {comm}"
    return f"{base} {args}" if args else base


class Preserved034500ZCaptureFactsTests(unittest.TestCase):
    def test_committed_result_bytes_and_zero_daemon_shape(self) -> None:
        result_path = EVIDENCE_034500Z / "attribution-probe-result.json"
        self.assertEqual(_sha(result_path), RESULT_SHA256)
        row = json.loads(result_path.read_text(encoding="utf-8"))
        self.assertEqual(row["outcome"], "token-association-failure")
        self.assertEqual(row["classification_reason"], "zero_daemon_candidates_while_alive")
        self.assertEqual(row["attribution_worst_state"], "ok")
        self.assertIs(row["stop_reason"], None)
        self.assertIs(row["pid_reuse_detected"], False)
        self.assertEqual(row["polls_while_client_alive"], 169)
        self.assertEqual(row["polls_with_daemon_candidate"], 0)
        self.assertIs(row["associated_daemon_pid"], None)
        self.assertGreater(row["client_exit_elapsed_seconds"], 40.0)

    def test_committed_discovery_queried_both_non_client_daemons(self) -> None:
        trace_path = EVIDENCE_034500Z / "bounded-discovery-trace.json"
        self.assertEqual(_sha(trace_path), TRACE_SHA256)
        trace = json.loads(trace_path.read_text(encoding="utf-8"))
        self.assertEqual(trace["status"], "ok")
        self.assertEqual(trace["step_2_client_pgid"], CLIENT)
        self.assertEqual(trace["step_4_nix_args_pids"], [IDLE, WORKER])
        self.assertIs(trace["associated_daemon_pid"], None)
        pids = [c["pid"] for c in trace["nix_candidates"]]
        self.assertEqual(pids, [IDLE, CLIENT, WORKER])

    def test_committed_process_shape_empty_rows_fail_path(self) -> None:
        shape_path = EVIDENCE_034500Z / "process-shape-snapshot.json"
        self.assertEqual(_sha(shape_path), SHAPE_SHA256)
        shape = json.loads(shape_path.read_text(encoding="utf-8"))
        self.assertEqual(shape["status"], "unavailable")
        self.assertEqual(shape["reason"], "no_process_rows_recorded")

    def test_probe_stderr_shows_build_started(self) -> None:
        stderr = (EVIDENCE_034500Z / "probe.stderr").read_text(encoding="utf-8")
        self.assertIn(
            f"/nix/store/{DRV_TOKEN}-d9c-attribution-probe-stimulus.drv",
            stderr,
        )
        self.assertIn("building '", stderr)


class ZeroDaemonCandidatesRowRetentionTests(unittest.TestCase):
    """Evidence-shaped: idle + worker daemons args-queried, neither holds token."""

    def _handler(self, argv, *args, **kwargs) -> str:
        argv = list(argv)
        if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
            return (
                f"{IDLE} {DAEMON_FULL}\n"
                f"{CLIENT} nix\n"
                f"{WORKER} {DAEMON_FULL}\n"
            )
        if argv == ["ps", "-p", str(CLIENT), "-o", BOUNDED_PS_IDENTITY]:
            return (
                _line(
                    CLIENT,
                    1,
                    CLIENT,
                    501,
                    LSTART_CLIENT,
                    "nix",
                    f"nix build --no-link /nix/store/{DRV_TOKEN}-x.drv^out",
                )
                + "\n"
            )
        if argv == ["ps", "-g", str(CLIENT), "-o", BOUNDED_PS_GROUP]:
            return _line(CLIENT, 1, CLIENT, 501, LSTART_CLIENT, "nix") + "\n"
        if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
            return (
                _line(CLIENT, 1, CLIENT, 501, LSTART_CLIENT, "nix")
                + "\n"
                + _line(IDLE, 1, IDLE, 0, LSTART_IDLE, DAEMON_TRUNC)
                + "\n"
                + _line(WORKER, 1, WORKER, 0, LSTART_WORKER, DAEMON_TRUNC)
                + "\n"
            )
        if argv == ["ps", "-p", str(IDLE), "-o", BOUNDED_PS_IDENTITY]:
            # Idle daemon: executable path only — no drv token (034500Z class).
            return (
                _line(IDLE, 1, IDLE, 0, LSTART_IDLE, DAEMON_TRUNC, DAEMON_FULL)
                + "\n"
            )
        if argv == ["ps", "-p", str(WORKER), "-o", BOUNDED_PS_IDENTITY]:
            # Worker daemon args-queried but token absent (034500Z remaining uncertainty
            # shape: association fail-closed; rows must still be retained).
            return (
                _line(
                    WORKER,
                    1,
                    WORKER,
                    0,
                    LSTART_WORKER,
                    DAEMON_TRUNC,
                    f"{DAEMON_FULL} --stdio",
                )
                + "\n"
            )
        raise AssertionError(f"unexpected ps argv: {argv}")

    def test_no_token_fail_retains_args_queried_rows(self) -> None:
        with mock.patch("subprocess.check_output", side_effect=self._handler):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=CLIENT, drv_token=DRV_TOKEN
            )
        self.assertEqual(result.worst_state, AttributionState.UNAVAILABLE)
        self.assertEqual(result.note, "no drv-token daemon candidate")
        self.assertFalse(result.pid_reuse_detected)
        self.assertEqual(result.discovery_trace.step_4_nix_args_pids, [IDLE, WORKER])
        self.assertIs(result.discovery_trace.associated_daemon_pid, None)
        # Failing-first obligation: rows must not be discarded.
        pids = {row.pid for row in result.rows}
        self.assertIn(CLIENT, pids)
        self.assertIn(IDLE, pids)
        self.assertIn(WORKER, pids)
        by_pid = {row.pid: row for row in result.rows}
        self.assertNotIn(DRV_TOKEN, by_pid[IDLE].args)
        self.assertNotIn(DRV_TOKEN, by_pid[WORKER].args)

    def test_token_bearing_worker_still_associates(self) -> None:
        """Positive: worker args contain token → OK association (fail-closed peer)."""

        def handler(argv, *args, **kwargs) -> str:
            argv = list(argv)
            if argv == ["ps", "-p", str(WORKER), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    _line(
                        WORKER,
                        1,
                        WORKER,
                        0,
                        LSTART_WORKER,
                        DAEMON_TRUNC,
                        f"{DAEMON_FULL} {DRV_TOKEN}",
                    )
                    + "\n"
                )
            return self._handler(argv, *args, **kwargs)

        with mock.patch("subprocess.check_output", side_effect=handler):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=CLIENT, drv_token=DRV_TOKEN
            )
        self.assertEqual(result.worst_state, AttributionState.OK)
        self.assertEqual(result.discovery_trace.associated_daemon_pid, WORKER)
        self.assertTrue(any(DRV_TOKEN in row.args for row in result.rows))

    def test_token_bearer_identity_drift_still_refused(self) -> None:
        """Boundary: token in args + topology uid drift → REFUSED + pid_reuse."""

        def handler(argv, *args, **kwargs) -> str:
            argv = list(argv)
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    _line(CLIENT, 1, CLIENT, 501, LSTART_CLIENT, "nix")
                    + "\n"
                    + _line(IDLE, 1, IDLE, 0, LSTART_IDLE, DAEMON_TRUNC)
                    + "\n"
                    # uid drift vs identity query (uid 0)
                    + _line(WORKER, 1, WORKER, 501, LSTART_WORKER, DAEMON_TRUNC)
                    + "\n"
                )
            if argv == ["ps", "-p", str(WORKER), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    _line(
                        WORKER,
                        1,
                        WORKER,
                        0,
                        LSTART_WORKER,
                        DAEMON_TRUNC,
                        f"{DAEMON_FULL} {DRV_TOKEN}",
                    )
                    + "\n"
                )
            return self._handler(argv, *args, **kwargs)

        with mock.patch("subprocess.check_output", side_effect=handler):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=CLIENT, drv_token=DRV_TOKEN
            )
        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)
        self.assertIn("topology uid/lstart drift", result.note)


if __name__ == "__main__":
    unittest.main()
