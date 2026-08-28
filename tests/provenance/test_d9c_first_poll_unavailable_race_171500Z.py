#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""171500Z first_poll_unavailable_race: preserve reproducer + observer soft-continue."""
from __future__ import annotations

import hashlib
import json
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_live_attribution_probe import (  # noqa: E402
    ProbeAttributionRecordingObserver,
    classify_builder_window,
)
from d9c_supervision_contract import (  # noqa: E402
    d9c_supervision_deadlines_from_probe_contract,
)
from d9c_live_attribution_probe import load_probe_contract  # noqa: E402
from nix_tree_attribution import (  # noqa: E402
    AttributionState,
    BoundedDiscoveryTrace,
    BoundedSampleResult,
)

EVIDENCE_171500Z = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-28T171500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)
RESULT_SHA256 = (
    "f484f04e9833d1ef7dd1d2771f3dc2cf3d4ecfd5d25b840fb33197d639c8d8be"
)
NO_TOKEN_NOTE = "no drv-token daemon candidate"
PINNED_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"
SLICE1 = ROOT / "tests/provenance/test_d9c_p0_slice1_subprocess_deadlines.py"


def _deadlines():
    return d9c_supervision_deadlines_from_probe_contract(load_probe_contract())


def _empty_trace(**kwargs: object) -> BoundedDiscoveryTrace:
    base = dict(
        step_1_command=["ps", "-ax", "-o", "pid=,comm="],
        nix_candidates=[],
        step_2_client_pgid=None,
        step_3_command=None,
        step_4_nix_args_pids=[],
        step_5_topology_command=None,
        associated_daemon_pid=None,
        daemon_descendant_pids=[],
        complete_tree_pids=[],
    )
    base.update(kwargs)
    return BoundedDiscoveryTrace(**base)  # type: ignore[arg-type]


class Preserved171500ZReproducerTests(unittest.TestCase):
    def test_committed_result_bytes_and_timing_shape(self) -> None:
        path = EVIDENCE_171500Z / "attribution-probe-result.json"
        raw = path.read_bytes()
        self.assertEqual(hashlib.sha256(raw).hexdigest(), RESULT_SHA256)
        row = json.loads(raw.decode("utf-8"))
        self.assertAlmostEqual(row["client_exit_elapsed_seconds"], 0.133902208, places=6)
        self.assertAlmostEqual(row["first_poll_elapsed_seconds"], 0.012415, places=5)
        self.assertEqual(row["polls_while_client_alive"], 1)
        self.assertIs(row["first_poll_unavailable_race"], True)
        self.assertEqual(row["classification_reason"], "first_poll_unavailable_race")
        self.assertEqual(row["outcome"], "probe-unavailable")
        self.assertEqual(row["stop_reason"], "attribution-unavailable")
        self.assertEqual(row["drv_token"], PINNED_TOKEN)

    def test_committed_discovery_matches_no_token_fail_path_shape(self) -> None:
        trace = json.loads(
            (EVIDENCE_171500Z / "bounded-discovery-trace.json").read_text(encoding="utf-8")
        )
        self.assertEqual(trace["step_2_client_pgid"], 17983)
        self.assertEqual(trace["step_4_nix_args_pids"], [63990])
        self.assertIsNotNone(trace["step_5_topology_command"])
        self.assertIsNone(trace["associated_daemon_pid"])
        self.assertEqual(trace["complete_tree_pids"], [])
        self.assertEqual(trace["daemon_descendant_pids"], [])

    def test_slice1_byte_identical(self) -> None:
        digest = __import__("subprocess").check_output(
            ["git", "hash-object", str(SLICE1)], text=True
        ).strip()
        self.assertEqual(digest, "602d20cad31cc85ea269863a8a9f24b5a34a7857")


class FirstPollNoTokenSoftContinueTests(unittest.TestCase):
    """Failing-first: no-token UNAVAILABLE must not hard-stop the client."""

    def test_no_token_unavailable_does_not_stop_and_allows_later_ok_poll(self) -> None:
        clock = iter([1000.0, 1000.012, 1000.2, 1000.21, 1000.5, 1001.0, 1002.0])

        def fake_now() -> float:
            try:
                return next(clock)
            except StopIteration:
                return 1010.0

        observer = ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_deadlines(),
            started_monotonic=1000.0,
            monotonic_now=fake_now,
        )
        calls = {"n": 0}

        def fake_sample(client_pid, drv_token=None, prior_identities=None, **kwargs):
            calls["n"] += 1
            if calls["n"] == 1:
                return BoundedSampleResult(
                    rows=[],
                    worst_state=AttributionState.UNAVAILABLE,
                    discovery_trace=_empty_trace(
                        step_2_client_pgid=client_pid,
                        step_4_nix_args_pids=[63990],
                        step_5_topology_command=[
                            "ps",
                            "-ax",
                            "-o",
                            "pid=,ppid=,pgid=,uid=,lstart=,comm=",
                        ],
                    ),
                    note=NO_TOKEN_NOTE,
                )
            from nix_tree_attribution import PsRow

            row = PsRow(
                pid=client_pid,
                ppid=1,
                pgid=client_pid,
                comm="nix",
                args=f"nix build {PINNED_TOKEN}",
            )
            return BoundedSampleResult(
                rows=[row],
                worst_state=AttributionState.OK,
                discovery_trace=_empty_trace(
                    step_2_client_pgid=client_pid,
                    associated_daemon_pid=63990,
                    complete_tree_pids=[client_pid, 63990],
                    daemon_descendant_pids=[],
                    step_4_nix_args_pids=[63990],
                    step_5_topology_command=[
                        "ps",
                        "-ax",
                        "-o",
                        "pid=,ppid=,pgid=,uid=,lstart=,comm=",
                    ],
                ),
                note=None,
                identity_snapshots={},
            )

        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            side_effect=fake_sample,
        ):
            with mock.patch(
                "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
            ) as obs:
                from nix_tree_attribution import TreeObservation

                obs.return_value = TreeObservation(
                    peak_nproc_client_pgid=1,
                    peak_nproc_complete_tree=2,
                    worst_state=AttributionState.OK,
                    client_pgid=999,
                    complete_tree_pids=frozenset({999, 63990}),
                    observed_daemon_pids=frozenset({63990}),
                    associated_daemon_pid=63990,
                )
                first = observer(999)
                self.assertIsNone(first.stop_reason)
                self.assertTrue(observer.first_poll_unavailable_race)
                second = observer(999)
                self.assertIsNone(second.stop_reason)

        self.assertEqual(calls["n"], 2)
        self.assertEqual(observer.polls_while_client_alive, 2)
        tel = observer.to_builder_window_telemetry(
            client_exit_elapsed_seconds=45.0,
            build_phase_seconds_expected=45,
        )
        classification, reason = classify_builder_window(tel)
        # More than one poll ⇒ do not collapse to first_poll_unavailable_race alone.
        self.assertNotEqual(reason, "first_poll_unavailable_race")
        self.assertEqual(classification, "ok")
        self.assertEqual(reason, "stimulus_window_and_daemon_candidate_ok")

    def test_client_disappeared_unavailable_still_hard_stops(self) -> None:
        observer = ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_deadlines(),
            started_monotonic=1000.0,
        )

        def fake_sample(client_pid, drv_token=None, prior_identities=None, **kwargs):
            return BoundedSampleResult(
                rows=[],
                worst_state=AttributionState.UNAVAILABLE,
                discovery_trace=_empty_trace(),
                note="client pid disappeared",
            )

        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            side_effect=fake_sample,
        ):
            with mock.patch("time.monotonic", side_effect=[1000.0, 1000.1]):
                sample = observer(999)
        self.assertEqual(sample.stop_reason, "attribution-unavailable")
        self.assertTrue(observer.first_poll_unavailable_race)

    def test_refused_still_hard_stops(self) -> None:
        observer = ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_deadlines(),
            started_monotonic=1000.0,
        )

        def fake_sample(client_pid, drv_token=None, prior_identities=None, **kwargs):
            return BoundedSampleResult(
                rows=[],
                worst_state=AttributionState.REFUSED,
                discovery_trace=_empty_trace(),
                note="discovery comm drift from args query",
                pid_reuse_detected=True,
            )

        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            side_effect=fake_sample,
        ):
            with mock.patch("time.monotonic", side_effect=[1000.0, 1000.1]):
                sample = observer(999)
        self.assertEqual(sample.stop_reason, "attribution-refused")

    def test_repeated_no_token_polls_soft_continue_until_deadline_path(self) -> None:
        ticks = {"t": 1000.0}

        def fake_now() -> float:
            ticks["t"] += 0.05
            return ticks["t"]

        observer = ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_deadlines(),
            started_monotonic=1000.0,
            monotonic_now=fake_now,
        )

        def fake_sample(client_pid, drv_token=None, prior_identities=None, **kwargs):
            return BoundedSampleResult(
                rows=[],
                worst_state=AttributionState.UNAVAILABLE,
                discovery_trace=_empty_trace(step_2_client_pgid=client_pid),
                note=NO_TOKEN_NOTE,
            )

        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            side_effect=fake_sample,
        ):
            s1 = observer(999)
            s2 = observer(999)
            s3 = observer(999)
        self.assertIsNone(s1.stop_reason)
        self.assertIsNone(s2.stop_reason)
        self.assertIsNone(s3.stop_reason)
        self.assertEqual(observer.polls_while_client_alive, 3)
        # Soft-continued no-token polls do not sticky-poison worst-state; without a
        # daemon candidate the window classifies as token_association_failure.
        tel = observer.to_builder_window_telemetry(
            client_exit_elapsed_seconds=0.5,
            build_phase_seconds_expected=45,
        )
        classification, reason = classify_builder_window(tel)
        self.assertEqual(classification, "token_association_failure")
        self.assertEqual(reason, "zero_daemon_candidates_while_alive")


if __name__ == "__main__":
    unittest.main()
