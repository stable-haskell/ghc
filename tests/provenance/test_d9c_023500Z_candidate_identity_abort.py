#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""023500Z: non-associated candidate identity REFUSED must not abort remaining queries.

Committed capture facts (immutable package
``2026-08-29T023500Z-0020-rev47-d9c-one-shot-execution-clearance-v5``):

- ``attribution-probe-result.json``: outcome ``probe-refused``,
  ``attribution_worst_state`` ``refused``, ``pid_reuse_detected`` true,
  ``first_poll_unavailable_race`` true, ``polls_while_client_alive`` 15,
  ``polls_with_daemon_candidate`` 0, ``associated_daemon_pid`` null.
- ``bounded-discovery-trace.json``: client_pgid 70394; candidates ordered
  63990 (nix-daemon), 70394 (nix/client), 70411 (nix-daemon), 70587 (nix),
  70592 (nix-daemon); ``step_4_nix_args_pids`` == [63990, 70411, 70587]
  (70592 never queried); associated_daemon_pid null.
- ``process-shape-snapshot.json``: ``no_process_rows_recorded`` (fail path
  returns empty rows).
- ``probe.stderr``: nix began building the stimulus ``.drv``.

Code path: ``_sample_ps_rows_impl`` returns on the first per-candidate identity
REFUSED, so a later token-holding daemon is never args-queried. Soft-continue
covers only ``no drv-token daemon candidate`` UNAVAILABLE, not this abort.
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

EVIDENCE_023500Z = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-29T023500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)
RESULT_SHA256 = (
    "6ac5e648dc28c736bf2a5ca88d4eac2998e1f1d237694f7d96142743a91289f0"
)
DRV_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"
FULL_DAEMON = (
    "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon"
)
LSTART_IDLE = "Fri Aug 28 14:04:55 2026"
LSTART_CLIENT = "Sat Aug 29 11:45:00 2026"
LSTART_A = "Sat Aug 29 11:45:01 2026"
LSTART_EPHEMERAL = "Sat Aug 29 11:45:02 2026"
LSTART_TOKEN = "Sat Aug 29 11:45:03 2026"
# Ephemeral basename worker: topology vs args identity disagree (uid/lstart).
LSTART_EPHEMERAL_ARGS = "Sat Aug 29 11:45:09 2026"


class Preserved023500ZCaptureFactsTests(unittest.TestCase):
    def test_committed_result_bytes_and_refusal_shape(self) -> None:
        path = EVIDENCE_023500Z / "attribution-probe-result.json"
        raw = path.read_bytes()
        self.assertEqual(hashlib.sha256(raw).hexdigest(), RESULT_SHA256)
        row = json.loads(raw.decode("utf-8"))
        self.assertEqual(row["outcome"], "probe-refused")
        self.assertEqual(row["stop_reason"], "attribution-refused")
        self.assertEqual(row["attribution_worst_state"], "refused")
        self.assertIs(row["pid_reuse_detected"], True)
        self.assertIs(row["first_poll_unavailable_race"], True)
        self.assertEqual(row["polls_while_client_alive"], 15)
        self.assertEqual(row["polls_with_daemon_candidate"], 0)
        self.assertIsNone(row["associated_daemon_pid"])
        self.assertEqual(row["builder_window_classification"], "token_association_failure")
        self.assertEqual(row["classification_reason"], "attribution_refused_while_alive")
        self.assertEqual(row["drv_token"], DRV_TOKEN)

    def test_committed_discovery_stopped_before_later_daemon(self) -> None:
        trace = json.loads(
            (EVIDENCE_023500Z / "bounded-discovery-trace.json").read_text(
                encoding="utf-8"
            )
        )
        self.assertEqual(trace["step_2_client_pgid"], 70394)
        cands = [(c["pid"], c["normalized_comm"]) for c in trace["nix_candidates"]]
        self.assertEqual(
            cands,
            [
                (63990, "nix-daemon"),
                (70394, "nix"),
                (70411, "nix-daemon"),
                (70587, "nix"),
                (70592, "nix-daemon"),
            ],
        )
        self.assertEqual(trace["step_4_nix_args_pids"], [63990, 70411, 70587])
        self.assertNotIn(70592, trace["step_4_nix_args_pids"])
        self.assertIsNone(trace["associated_daemon_pid"])
        self.assertEqual(trace["complete_tree_pids"], [])
        self.assertEqual(trace["daemon_descendant_pids"], [])

    def test_committed_process_shape_empty_rows_fail_path(self) -> None:
        shape = json.loads(
            (EVIDENCE_023500Z / "process-shape-snapshot.json").read_text(
                encoding="utf-8"
            )
        )
        self.assertEqual(shape["status"], "unavailable")
        self.assertEqual(shape["reason"], "no_process_rows_recorded")

    def test_probe_stderr_shows_build_started(self) -> None:
        text = (EVIDENCE_023500Z / "probe.stderr").read_text(encoding="utf-8")
        self.assertIn("this derivation will be built:", text)
        self.assertIn(f"{DRV_TOKEN}-d9c-attribution-probe-stimulus.drv", text)
        self.assertIn("building '", text)


class CandidateIdentityAbortRegressionTests(unittest.TestCase):
    """Failing-first: ephemeral non-associated REFUSED must not hide token daemon."""

    def test_topology_uid_lstart_drift_on_early_candidate_still_queries_token_daemon(
        self,
    ) -> None:
        """Evidence-shaped order: idle, client, ok-daemon, ephemeral nix, token daemon.

        Current defect: topology uid/lstart drift on ephemeral 70587 returns
        REFUSED immediately; step_4 never includes the later token-holding
        daemon (70592). Required: continue, associate 70592, OK.
        """
        client = 70394
        idle = 63990
        mid = 70411
        ephemeral = 70587
        token_daemon = 70592
        calls: list[list[str]] = []

        def fake_check_output(argv, *args, **kwargs):
            calls.append(list(argv))
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return (
                    f"{client} nix\n"
                    f"{idle} {FULL_DAEMON}\n"
                    f"{mid} {FULL_DAEMON}\n"
                    f"{ephemeral} nix\n"
                    f"{token_daemon} {FULL_DAEMON}\n"
                )
            if argv == ["ps", "-p", str(client), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    f"{client} 1 {client} 501 {LSTART_CLIENT}     "
                    f"nix nix build --no-link "
                    f"/nix/store/{DRV_TOKEN}-d9c-attribution-probe-stimulus.drv^out\n"
                )
            if argv == ["ps", "-g", str(client), "-o", BOUNDED_PS_GROUP]:
                return f"{client} 1 {client} 501 {LSTART_CLIENT}     nix\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    f"{client} 1 {client} 501 {LSTART_CLIENT}     nix\n"
                    f"{idle} 1 {idle} 0 {LSTART_IDLE}     {FULL_DAEMON}\n"
                    f"{mid} 1 {mid} 0 {LSTART_A}     {FULL_DAEMON}\n"
                    f"{ephemeral} 1 {ephemeral} 501 {LSTART_EPHEMERAL}     nix\n"
                    f"{token_daemon} 1 {token_daemon} 0 {LSTART_TOKEN}     "
                    f"{FULL_DAEMON}\n"
                )
            if argv == ["ps", "-p", str(idle), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    f"{idle} 1 {idle} 0 {LSTART_IDLE}     "
                    f"{FULL_DAEMON} {FULL_DAEMON}\n"
                )
            if argv == ["ps", "-p", str(mid), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    f"{mid} 1 {mid} 0 {LSTART_A}     "
                    f"{FULL_DAEMON} {FULL_DAEMON}\n"
                )
            if argv == ["ps", "-p", str(ephemeral), "-o", BOUNDED_PS_IDENTITY]:
                # Same PID/comm, different lstart vs topology → local identity refuse.
                return (
                    f"{ephemeral} 1 {ephemeral} 501 {LSTART_EPHEMERAL_ARGS}     "
                    f"nix nix\n"
                )
            if argv == ["ps", "-p", str(token_daemon), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    f"{token_daemon} 1 {token_daemon} 0 {LSTART_TOKEN}     "
                    f"{FULL_DAEMON} {FULL_DAEMON} {DRV_TOKEN}\n"
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=client, drv_token=DRV_TOKEN
            )

        self.assertEqual(result.worst_state, AttributionState.OK)
        self.assertEqual(result.discovery_trace.associated_daemon_pid, token_daemon)
        self.assertEqual(
            result.discovery_trace.step_4_nix_args_pids,
            [idle, mid, ephemeral, token_daemon],
        )
        self.assertFalse(result.pid_reuse_detected)
        self.assertIn(
            ["ps", "-p", str(token_daemon), "-o", BOUNDED_PS_IDENTITY],
            calls,
        )

    def test_associated_daemon_topology_drift_still_refused(self) -> None:
        """Positive/fail-closed: identity drift on the token daemon stays REFUSED."""
        client = 5000
        daemon = 5100

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"{client} nix\n{daemon} {FULL_DAEMON}\n"
            if argv == ["ps", "-p", str(client), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    f"{client} 1 {client} 501 {LSTART_CLIENT}     "
                    f"nix nix build --no-link /nix/store/{DRV_TOKEN}-x.drv^out\n"
                )
            if argv == ["ps", "-g", str(client), "-o", BOUNDED_PS_GROUP]:
                return f"{client} 1 {client} 501 {LSTART_CLIENT}     nix\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    f"{client} 1 {client} 501 {LSTART_CLIENT}     nix\n"
                    f"{daemon} 1 {daemon} 0 {LSTART_A}     {FULL_DAEMON}\n"
                )
            if argv == ["ps", "-p", str(daemon), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    f"{daemon} 1 {daemon} 0 {LSTART_TOKEN}     "
                    f"{FULL_DAEMON} {FULL_DAEMON} {DRV_TOKEN}\n"
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=client, drv_token=DRV_TOKEN
            )
        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)
        self.assertIn("topology", (result.note or "").lower())
        self.assertIsNone(result.discovery_trace.associated_daemon_pid)

    def test_all_non_client_candidates_excluded_yields_no_token_unavailable(
        self,
    ) -> None:
        """Boundary: every non-client candidate identity-fails → no-token UNAVAILABLE."""
        client = 5000
        ephemeral = 5100

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"{client} nix\n{ephemeral} nix\n"
            if argv == ["ps", "-p", str(client), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    f"{client} 1 {client} 501 {LSTART_CLIENT}     "
                    f"nix nix build --no-link /nix/store/{DRV_TOKEN}-x.drv^out\n"
                )
            if argv == ["ps", "-g", str(client), "-o", BOUNDED_PS_GROUP]:
                return f"{client} 1 {client} 501 {LSTART_CLIENT}     nix\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    f"{client} 1 {client} 501 {LSTART_CLIENT}     nix\n"
                    f"{ephemeral} 1 {ephemeral} 501 {LSTART_EPHEMERAL}     nix\n"
                )
            if argv == ["ps", "-p", str(ephemeral), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    f"{ephemeral} 1 {ephemeral} 501 {LSTART_EPHEMERAL_ARGS}     "
                    f"nix nix\n"
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=client, drv_token=DRV_TOKEN
            )
        self.assertEqual(result.worst_state, AttributionState.UNAVAILABLE)
        self.assertEqual(result.note, "no drv-token daemon candidate")
        self.assertFalse(result.pid_reuse_detected)
        self.assertIsNone(result.discovery_trace.associated_daemon_pid)


if __name__ == "__main__":
    unittest.main()
