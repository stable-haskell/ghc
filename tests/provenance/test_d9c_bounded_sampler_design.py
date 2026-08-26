#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first D9c bounded sampler + comm normalization design (094600Z follow-up)."""
from __future__ import annotations

import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import nix_tree_attribution as nta  # noqa: E402
from nix_tree_attribution import (  # noqa: E402
    AttributionState,
    parse_ps_rows,
)

DRV_TOKEN = "c6x86xrqcx6f5sdcdcwyzcmk8phsy82i"
STORE_HASH = "8hzncq3haxk8l16y480hrxkhrap926px"
STORE_DRV = "nix-2.35.2"
NIX_BASE32_ALPHABET = "0123456789abcdfghijklmnpqrsvwxyz"
BOUNDED_PS_IDENTITY = "pid=,ppid=,pgid=,uid=,lstart=,comm=,args="
BOUNDED_PS_GROUP = "pid=,ppid=,pgid=,uid=,lstart=,comm="
BOUNDED_PS_COMM_ONLY = "pid=,comm="
BOUNDED_PS_TOPOLOGY = "pid=,ppid=,pgid=,uid=,lstart=,comm="

EXPECTED_ALLOWED_BASENAMES = frozenset({"nix", "nix-build", "nix-daemon"})


def store_comm(basename: str, *, store_hash: str = STORE_HASH) -> str:
    return f"/nix/store/{store_hash}-{STORE_DRV}/bin/{basename}"


def _client_identity_line() -> str:
    return (
        f"5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build "
        f"nix-build --check /nix/store/{DRV_TOKEN}.drv\n"
    )


def _daemon_identity_line(
    *,
    lstart: str = "Wed Aug 26 17:00:00 2026",
    comm: str | None = None,
    uid: int = 0,
) -> str:
    raw_comm = comm if comm is not None else store_comm("nix-daemon")
    return (
        f"5100 1 5100 {uid} {lstart} {raw_comm} "
        f"{raw_comm} {DRV_TOKEN}\n"
    )


def _external_builder_topology_snapshot(
    *,
    daemon_comm: str | None = None,
    daemon_uid: int = 0,
    daemon_lstart: str = "Wed Aug 26 17:00:00 2026",
) -> str:
    raw_comm = daemon_comm if daemon_comm is not None else store_comm("nix-daemon")
    return (
        "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
        f"5100 1 5100 {daemon_uid} {daemon_lstart} {raw_comm}\n"
        "5101 5100 5100 501 Wed Aug 26 18:00:01 2026 bash\n"
        "5102 5101 5100 501 Wed Aug 26 18:00:02 2026 clang\n"
    )


def _standard_external_builder_ps_handler(argv: list[str]) -> str:
    if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
        return f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
    if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
        return _client_identity_line()
    if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
        return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
    if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
        return _daemon_identity_line()
    if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
        return _external_builder_topology_snapshot()
    raise AssertionError(f"unexpected ps argv: {argv}")


def _assert_no_system_wide_args_capture(calls: list[list[str]]) -> None:
    broad_args = [
        c for c in calls if c[:3] == ["ps", "-ax", "-o"] and "args=" in c[3]
    ]
    self_fail = broad_args
    assert self_fail == [], f"system-wide args capture: {self_fail}"


class CommNormalizationDesignTests(unittest.TestCase):
    def test_allowed_basenames_constant_is_finite_exact_set(self) -> None:
        self.assertTrue(hasattr(nta, "ALLOWED_NIX_COMM_BASENAMES"))
        self.assertEqual(nta.ALLOWED_NIX_COMM_BASENAMES, EXPECTED_ALLOWED_BASENAMES)

    def test_nix_base32_alphabet_constant_matches_normative_set(self) -> None:
        self.assertTrue(hasattr(nta, "NIX_BASE32_ALPHABET"))
        self.assertEqual(nta.NIX_BASE32_ALPHABET, NIX_BASE32_ALPHABET)

    def test_normalize_accepts_literal_nix(self) -> None:
        self.assertTrue(hasattr(nta, "normalize_nix_comm"))
        self.assertEqual(nta.normalize_nix_comm("nix"), "nix")

    def test_normalize_accepts_literal_nix_build(self) -> None:
        self.assertEqual(nta.normalize_nix_comm("nix-build"), "nix-build")

    def test_normalize_accepts_literal_nix_daemon(self) -> None:
        self.assertEqual(nta.normalize_nix_comm("nix-daemon"), "nix-daemon")

    def test_normalize_accepts_store_path_nix(self) -> None:
        self.assertEqual(nta.normalize_nix_comm(store_comm("nix")), "nix")

    def test_normalize_accepts_store_path_nix_build(self) -> None:
        self.assertEqual(nta.normalize_nix_comm(store_comm("nix-build")), "nix-build")

    def test_normalize_accepts_store_path_nix_daemon(self) -> None:
        self.assertEqual(nta.normalize_nix_comm(store_comm("nix-daemon")), "nix-daemon")

    def test_normalize_rejects_non_store_path(self) -> None:
        self.assertIsNone(nta.normalize_nix_comm("/tmp/evil/bin/nix-daemon"))

    def test_normalize_rejects_short_store_hash(self) -> None:
        self.assertIsNone(nta.normalize_nix_comm("/nix/store/abc-nix/bin/nix-daemon"))

    def test_normalize_rejects_extra_path_component(self) -> None:
        self.assertIsNone(
            nta.normalize_nix_comm(
                f"/nix/store/{STORE_HASH}-{STORE_DRV}/bin/extra/nix-daemon"
            )
        )

    def test_normalize_rejects_nix_daemon_evil_near_miss(self) -> None:
        self.assertIsNone(nta.normalize_nix_comm(store_comm("nix-daemon-evil")))

    def test_normalize_rejects_evil_nix_daemon_near_miss(self) -> None:
        self.assertIsNone(nta.normalize_nix_comm(store_comm("evil-nix-daemon")))

    def test_normalize_rejects_hash_containing_e(self) -> None:
        bad = "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee"
        self.assertIsNone(nta.normalize_nix_comm(store_comm("nix-daemon", store_hash=bad)))

    def test_normalize_rejects_hash_containing_o(self) -> None:
        bad = "oooooooooooooooooooooooooooooooo"
        self.assertIsNone(nta.normalize_nix_comm(store_comm("nix-daemon", store_hash=bad)))

    def test_normalize_rejects_hash_containing_u(self) -> None:
        bad = "uuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuu"
        self.assertIsNone(nta.normalize_nix_comm(store_comm("nix-daemon", store_hash=bad)))

    def test_normalize_rejects_hash_containing_t(self) -> None:
        bad = "tttttttttttttttttttttttttttttttt"
        self.assertIsNone(nta.normalize_nix_comm(store_comm("nix-daemon", store_hash=bad)))

    def test_normalize_rejects_uppercase_store_hash(self) -> None:
        upper = STORE_HASH.upper()
        self.assertIsNone(nta.normalize_nix_comm(store_comm("nix-daemon", store_hash=upper)))

    def test_is_nix_worker_comm_uses_normalization(self) -> None:
        self.assertTrue(hasattr(nta, "is_nix_worker_comm"))
        self.assertTrue(nta.is_nix_worker_comm(store_comm("nix-daemon")))
        self.assertFalse(nta.is_nix_worker_comm(store_comm("nix-daemon-evil")))


class BoundedSamplerDesignTests(unittest.TestCase):
    def test_bounded_sampler_entry_point_exists(self) -> None:
        self.assertTrue(hasattr(nta, "sample_ps_rows_bounded"))

    def test_sampler_uses_topology_snapshot_without_system_wide_args(self) -> None:
        calls: list[list[str]] = []

        def fake_check_output(argv, *args, **kwargs):
            calls.append(list(argv))
            return _standard_external_builder_ps_handler(list(argv))

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(client_pid=5000, drv_token=DRV_TOKEN)

        self.assertEqual(result.worst_state, AttributionState.OK)
        _assert_no_system_wide_args_capture(calls)
        self.assertEqual(
            calls[-1],
            ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY],
        )
        pids = {row.pid for row in result.rows}
        self.assertIn(5000, pids)
        self.assertIn(5100, pids)
        self.assertIn(5101, pids)
        self.assertIn(5102, pids)

    def test_non_nix_client_group_child_included_without_broad_args(self) -> None:
        calls: list[list[str]] = []

        def fake_check_output(argv, *args, **kwargs):
            calls.append(list(argv))
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return "5000 nix-build\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return (
                    "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
                    "5200 5000 5000 501 Wed Aug 26 18:00:02 2026 bash\n"
                )
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
                    "5200 5000 5000 501 Wed Aug 26 18:00:02 2026 bash\n"
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(client_pid=5000, drv_token=DRV_TOKEN)

        self.assertEqual(result.worst_state, AttributionState.OK)
        _assert_no_system_wide_args_capture(calls)
        self.assertEqual({row.pid for row in result.rows}, {5000, 5200})

    def test_per_pid_nix_args_query_uses_single_coherent_invocation(self) -> None:
        calls: list[list[str]] = []

        def fake_check_output(argv, *args, **kwargs):
            calls.append(list(argv))
            return _standard_external_builder_ps_handler(list(argv))

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            nta.sample_ps_rows_bounded(client_pid=5000, drv_token=DRV_TOKEN)

        nix_args = [c for c in calls if c == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]]
        self.assertEqual(len(nix_args), 1)
        builder_args = [c for c in calls if c[:3] == ["ps", "-p", "5101"]]
        self.assertEqual(builder_args, [])

    def test_sampler_emits_structured_discovery_trace_with_topology(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            return _standard_external_builder_ps_handler(list(argv))

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(client_pid=5000, drv_token=DRV_TOKEN)

        trace = result.discovery_trace
        self.assertEqual(trace.step_1_command, ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY])
        self.assertEqual(trace.step_2_client_pgid, 5000)
        self.assertEqual(
            trace.step_5_topology_command,
            ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY],
        )
        self.assertEqual(trace.associated_daemon_pid, 5100)
        self.assertEqual(set(trace.daemon_descendant_pids), {5101, 5102})
        self.assertIn(5101, trace.complete_tree_pids)
        self.assertIn(5102, trace.complete_tree_pids)


class CompleteTreeTopologyDesignTests(unittest.TestCase):
    def test_external_daemon_builder_descendants_in_complete_tree_not_signals(self) -> None:
        calls: list[list[str]] = []

        def fake_check_output(argv, *args, **kwargs):
            calls.append(list(argv))
            return _standard_external_builder_ps_handler(list(argv))

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(client_pid=5000, drv_token=DRV_TOKEN)

        self.assertEqual(result.worst_state, AttributionState.OK)
        _assert_no_system_wide_args_capture(calls)

        obs = nta.observe_nix_build_tree_bounded(5000, result.rows, drv_token=DRV_TOKEN)
        self.assertEqual(obs.worst_state, AttributionState.OK)
        self.assertIn(5100, obs.complete_tree_pids)
        self.assertIn(5101, obs.complete_tree_pids)
        self.assertIn(5102, obs.complete_tree_pids)
        self.assertGreaterEqual(obs.peak_nproc_complete_tree, 4)

        plan = nta.plan_owned_client_cancel_bounded(5000, result.rows, drv_token=DRV_TOKEN)
        self.assertEqual(plan.signal_pids, frozenset({5000}))
        self.assertIn(5100, plan.external_pids)
        self.assertIn(5101, plan.external_pids)
        self.assertIn(5102, plan.external_pids)
        self.assertFalse(plan.signal_pids & {5100, 5101, 5102})


class SamplerFailClosedDesignTests(unittest.TestCase):
    def test_sampler_detects_nix_candidate_disappearance_unavailable(self) -> None:
        import subprocess

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                raise subprocess.CalledProcessError(1, argv)
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(client_pid=5000, drv_token=DRV_TOKEN)

        self.assertEqual(result.worst_state, AttributionState.UNAVAILABLE)
        self.assertIn("disappeared", (result.note or "").lower())

    def test_sampler_detects_daemon_missing_from_topology_unavailable(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return _daemon_identity_line()
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(client_pid=5000, drv_token=DRV_TOKEN)

        self.assertEqual(result.worst_state, AttributionState.UNAVAILABLE)
        self.assertIn("topology", (result.note or "").lower())

    def test_sampler_detects_incomplete_required_fields_error(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return "5000 nix-build\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return "5000 4999 5000 nix-build nix-build\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(client_pid=5000, drv_token=DRV_TOKEN)

        self.assertEqual(result.worst_state, AttributionState.ERROR)
        self.assertIn("incomplete", (result.note or "").lower())

    def test_sampler_detects_lstart_identity_mismatch_refused(self) -> None:
        self.assertTrue(hasattr(nta, "ProcessIdentitySnapshot"))
        prior = nta.ProcessIdentitySnapshot(
            pid=5100,
            lstart="Wed Aug 26 17:00:00 2026",
            normalized_comm="nix-daemon",
            uid=0,
        )

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return _daemon_identity_line(lstart="Wed Aug 26 19:00:00 2026")
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return _external_builder_topology_snapshot(
                    daemon_lstart="Wed Aug 26 19:00:00 2026"
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(
                client_pid=5000,
                drv_token=DRV_TOKEN,
                prior_identities={5100: prior},
            )

        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)

    def test_sampler_detects_normalized_comm_identity_mismatch_refused(self) -> None:
        self.assertTrue(hasattr(nta, "ProcessIdentitySnapshot"))
        prior = nta.ProcessIdentitySnapshot(
            pid=5100,
            lstart="Wed Aug 26 17:00:00 2026",
            normalized_comm="nix-daemon",
            uid=0,
        )

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return (
                    "5100 1 5100 0 Wed Aug 26 17:00:00 2026 nix-build "
                    f"nix-build {DRV_TOKEN}\n"
                )
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return _external_builder_topology_snapshot()
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(
                client_pid=5000,
                drv_token=DRV_TOKEN,
                prior_identities={5100: prior},
            )

        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)

    def test_sampler_detects_uid_identity_mismatch_refused(self) -> None:
        self.assertTrue(hasattr(nta, "ProcessIdentitySnapshot"))
        prior = nta.ProcessIdentitySnapshot(
            pid=5100,
            lstart="Wed Aug 26 17:00:00 2026",
            normalized_comm="nix-daemon",
            uid=0,
        )

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return _daemon_identity_line(uid=501)
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return _external_builder_topology_snapshot(daemon_uid=501)
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(
                client_pid=5000,
                drv_token=DRV_TOKEN,
                prior_identities={5100: prior},
            )

        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)

    def test_sampler_detects_args_topology_daemon_drift_refused(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return _daemon_identity_line(lstart="Wed Aug 26 17:00:00 2026")
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return _external_builder_topology_snapshot(
                    daemon_lstart="Wed Aug 26 18:30:00 2026"
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_bounded(client_pid=5000, drv_token=DRV_TOKEN)

        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)


class AttributionFailClosedDesignTests(unittest.TestCase):
    def test_ambiguous_daemon_candidates_remain_refused(self) -> None:
        rows = parse_ps_rows(
            [
                "PID PPID PGID COMM ARGS",
                f"5000 4999 5000 nix-build nix-build --check {DRV_TOKEN}",
                f"5100 1 5100 nix-daemon nix-daemon {DRV_TOKEN}",
                f"5999 1 5999 nix-daemon nix-daemon decoy {DRV_TOKEN}",
            ]
        )
        self.assertTrue(hasattr(nta, "observe_nix_build_tree_bounded"))
        obs = nta.observe_nix_build_tree_bounded(5000, rows, drv_token=DRV_TOKEN)
        self.assertEqual(obs.worst_state, AttributionState.REFUSED)
        self.assertTrue(obs.same_drv_ambiguity)


class ObserverEndToEndDesignTests(unittest.TestCase):
    def test_observer_associates_store_path_daemon_with_builder_tree(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            return _standard_external_builder_ps_handler(list(argv))

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            observer = nta.make_complete_tree_process_cap_observer(DRV_TOKEN)
            sample = observer(5000)

        self.assertIsNone(sample.stop_reason)
        self.assertGreaterEqual(sample.count, 4)

    def test_make_observer_uses_bounded_sampler_result_not_broad_sample(self) -> None:
        self.assertTrue(hasattr(nta, "BoundedSampleResult"))
        unavailable = nta.BoundedSampleResult(
            rows=[],
            worst_state=AttributionState.UNAVAILABLE,
            discovery_trace=nta.BoundedDiscoveryTrace(
                step_1_command=["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY],
                nix_candidates=[],
                step_2_client_pgid=None,
                step_3_command=None,
                step_4_nix_args_pids=[],
                step_5_topology_command=None,
                associated_daemon_pid=None,
                daemon_descendant_pids=[],
                complete_tree_pids=[],
            ),
            note="stub",
        )
        with mock.patch.object(
            nta, "sample_ps_rows_bounded", return_value=unavailable
        ) as bounded:
            with mock.patch.object(nta, "sample_ps_rows") as broad:
                observer = nta.make_complete_tree_process_cap_observer(DRV_TOKEN)
                sample = observer(5000)
        bounded.assert_called_once()
        broad.assert_not_called()
        self.assertEqual(sample.stop_reason, "attribution-unavailable")


class ObserveOnlyCancelPreservationTests(unittest.TestCase):
    def test_bounded_cancel_plan_never_signals_external_pids(self) -> None:
        rows = parse_ps_rows(
            [
                "PID PPID PGID COMM ARGS",
                f"5000 4999 5000 nix-build nix-build --check {DRV_TOKEN}",
                f"5100 1 5100 {store_comm('nix-daemon')} {store_comm('nix-daemon')} {DRV_TOKEN}",
                "5101 5100 5100 bash bash -e builder.sh",
            ]
        )
        self.assertTrue(hasattr(nta, "plan_owned_client_cancel_bounded"))
        plan = nta.plan_owned_client_cancel_bounded(5000, rows, drv_token=DRV_TOKEN)
        self.assertEqual(plan.signal_pids, frozenset({5000}))
        self.assertIn(5100, plan.external_pids)
        self.assertFalse(plan.signal_pids & plan.external_pids)


if __name__ == "__main__":
    unittest.main()
