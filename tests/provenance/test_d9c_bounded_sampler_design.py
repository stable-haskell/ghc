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
from d9c_subprocess_budget import BoundedSubprocessResult  # noqa: E402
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


def _bounded_completed(cmd, *, returncode=0, stdout="", stderr="") -> BoundedSubprocessResult:
    return BoundedSubprocessResult(
        args=list(cmd),
        returncode=returncode,
        stdout=stdout,
        stderr=stderr,
        child_pid=4242,
        reaped=True,
    )


def _observer_deadlines():
    from d9c_supervision_contract import (
        d9c_supervision_deadlines_from_probe_contract,
        load_probe_contract,
    )

    return d9c_supervision_deadlines_from_probe_contract(load_probe_contract())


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
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)

        self.assertEqual(result.worst_state, AttributionState.OK)
        _assert_no_system_wide_args_capture(calls)
        topo = ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]
        ident = ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]
        self.assertIn(topo, calls)
        self.assertIn(ident, calls)
        self.assertLess(calls.index(topo), calls.index(ident))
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
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=None)

        self.assertEqual(result.worst_state, AttributionState.OK)
        _assert_no_system_wide_args_capture(calls)
        self.assertEqual({row.pid for row in result.rows}, {5000, 5200})

    def test_per_pid_nix_args_query_is_post_topology_exact_identity(self) -> None:
        calls: list[list[str]] = []

        def fake_check_output(argv, *args, **kwargs):
            calls.append(list(argv))
            return _standard_external_builder_ps_handler(list(argv))

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)

        nix_args = [c for c in calls if c == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]]
        # Single args-bearing query after argv-free topology (still 5 commands total).
        self.assertEqual(len(nix_args), 1)
        self.assertLess(
            calls.index(["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]),
            calls.index(nix_args[0]),
        )
        self.assertIsNone(
            getattr(result.discovery_trace, "step_6_daemon_post_topology_identity_command", None)
        )
        builder_args = [c for c in calls if c[:3] == ["ps", "-p", "5101"]]
        self.assertEqual(builder_args, [])

    def test_sampler_emits_structured_discovery_trace_with_topology(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            return _standard_external_builder_ps_handler(list(argv))

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)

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
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)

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
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return _external_builder_topology_snapshot()
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                raise subprocess.CalledProcessError(1, argv)
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)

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
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)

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
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)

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
            result = nta.sample_ps_rows_legacy_unbounded(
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
            result = nta.sample_ps_rows_legacy_unbounded(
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
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=5000,
                drv_token=DRV_TOKEN,
                prior_identities={5100: prior},
            )

        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)

    def test_sampler_detects_post_topology_daemon_identity_drift_refused(self) -> None:
        """Topology uid/lstart must match the post-topology args identity query."""
        identity_calls = {"n": 0}

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return _external_builder_topology_snapshot(
                    daemon_lstart="Wed Aug 26 18:30:00 2026"
                )
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                identity_calls["n"] += 1
                return _daemon_identity_line(lstart="Wed Aug 26 17:00:00 2026")
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)

        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)
        self.assertIn("topology", (result.note or "").lower())
        self.assertEqual(identity_calls["n"], 1)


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
        def bounded_side_effect(cmd, **kwargs):
            out = _standard_external_builder_ps_handler(list(cmd))
            return _bounded_completed(cmd, stdout=out)

        with mock.patch(
            "d9c_subprocess_budget.run_bounded_subprocess",
            side_effect=bounded_side_effect,
        ):
            observer = nta.make_complete_tree_process_cap_observer(
                DRV_TOKEN,
                supervision_deadlines=_observer_deadlines(),
            )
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
            identity_snapshots={},
        )
        with mock.patch.object(
            nta, "sample_ps_rows_bounded", return_value=unavailable
        ) as bounded:
            with mock.patch.object(nta, "sample_ps_rows") as broad:
                observer = nta.make_complete_tree_process_cap_observer(
                DRV_TOKEN,
                supervision_deadlines=_observer_deadlines(),
            )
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


class ImplementationReviewRegressionTests(unittest.TestCase):
    def test_step1_comm_discovery_failure_never_unbound_local(self) -> None:
        with mock.patch("subprocess.check_output", side_effect=FileNotFoundError("ps")):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertIn(
            result.worst_state,
            (AttributionState.ERROR, AttributionState.UNAVAILABLE),
        )
        self.assertIsNotNone(result.note)

    def test_malformed_comm_discovery_nonempty_row_fails_closed_error(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return "not-a-pid nix-build\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.ERROR)

    def test_comm_discovery_skips_non_nix_processes(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return (
                    "1 /sbin/launchd\n"
                    f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
                )
            return _standard_external_builder_ps_handler(list(argv))

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.OK)
        self.assertIn(5100, {row.pid for row in result.rows})

    def test_invalid_comm_discovery_pid_fails_closed_error(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return "abc nix-build\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.ERROR)

    def test_malformed_topology_nonempty_row_fails_closed_error(self) -> None:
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
                return "partial row only\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.ERROR)

    def test_duplicate_topology_pid_fails_closed_error(self) -> None:
        dup = "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return dup
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return _daemon_identity_line()
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return dup + dup
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.ERROR)

    def test_per_pid_response_pid_mismatch_refused(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return _external_builder_topology_snapshot()
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return _daemon_identity_line().replace("5100", "9999", 1)
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)

    def test_client_query_pid_mismatch_refused(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return "5000 nix-build\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line().replace("5000", "6000", 1)
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)

    def test_discovery_comm_drift_from_args_query_refused(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5100 {store_comm('nix-daemon')}\n5000 nix-build\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return _external_builder_topology_snapshot(
                    daemon_lstart="Wed Aug 26 17:00:00 2026"
                )
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return (
                    "5100 1 5100 0 Wed Aug 26 17:00:00 2026 nix-build "
                    f"nix-build {DRV_TOKEN}\n"
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)

    def test_sampler_zero_daemon_matches_unavailable_e2e(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return "5000 nix-build\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.UNAVAILABLE)
        self.assertIn("daemon", (result.note or "").lower())

    def test_sampler_multiple_daemon_matches_refused_e2e(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return (
                    f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
                    f"5999 {store_comm('nix-daemon')}\n"
                )
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
                    f"5100 1 5100 0 Wed Aug 26 17:00:00 2026 {store_comm('nix-daemon')}\n"
                    f"5999 1 5999 0 Wed Aug 26 17:00:00 2026 {store_comm('nix-daemon')}\n"
                )
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return _daemon_identity_line()
            if argv == ["ps", "-p", "5999", "-o", BOUNDED_PS_IDENTITY]:
                return _daemon_identity_line().replace("5100", "5999")
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertIn("multiple", (result.note or "").lower())

    def test_observer_cross_poll_identity_drift_refused(self) -> None:
        phase = {"value": "first"}

        def bounded_side_effect(cmd, **kwargs):
            if phase["value"] == "first":
                out = _standard_external_builder_ps_handler(list(cmd))
                return _bounded_completed(cmd, stdout=out)
            argv = list(cmd)
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return _bounded_completed(
                    argv, stdout=f"5000 nix-build\n5100 {store_comm('nix-daemon')}\n"
                )
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _bounded_completed(argv, stdout=_client_identity_line())
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return _bounded_completed(
                    argv,
                    stdout="5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n",
                )
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return _bounded_completed(
                    argv,
                    stdout=_daemon_identity_line(lstart="Wed Aug 26 20:00:00 2026"),
                )
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return _bounded_completed(
                    argv,
                    stdout=_external_builder_topology_snapshot(
                        daemon_lstart="Wed Aug 26 20:00:00 2026"
                    ),
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch(
            "d9c_subprocess_budget.run_bounded_subprocess",
            side_effect=bounded_side_effect,
        ):
            observer = nta.make_complete_tree_process_cap_observer(
                DRV_TOKEN,
                supervision_deadlines=_observer_deadlines(),
            )
            first = observer(5000)
            phase["value"] = "second"
            second = observer(5000)
        self.assertIsNone(first.stop_reason)
        self.assertEqual(second.stop_reason, "attribution-refused")

    def test_step3_group_scan_malformed_row_fails_closed_error(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return "5000 nix-build\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "broken row\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.ERROR)

    def test_step3_group_scan_members_used_when_topology_omits_child(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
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
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=None)
        self.assertEqual(result.worst_state, AttributionState.OK)
        self.assertIn(5200, {row.pid for row in result.rows})

    def test_topology_unions_child_started_between_snapshots(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return "5000 nix-build\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
                    "5300 5000 5000 501 Wed Aug 26 18:00:03 2026 bash\n"
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=None)
        self.assertEqual(result.worst_state, AttributionState.OK)
        self.assertFalse(result.pid_reuse_detected)
        self.assertEqual({row.pid for row in result.rows}, {5000, 5300})

    def test_darwin_packed_exact_prefix_recovers_canonical_path(self) -> None:
        """Positive: truncated ``/nix/store/…`` comm is an exact prefix of valid argv0.

        Fixture lstart ``Fri Aug 28 14:04:55 2026`` follows the independent-review
        Darwin ``ps -o lstart`` token order. Raw 170000Z ``ps`` bytes were not
        preserved; packed-row truncation shape remains inferred, not verified.
        """
        full = (
            "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon"
        )
        trunc = "/nix/store/8hznc"
        lstart = "Fri Aug 28 14:04:55 2026"
        client_lstart = "Fri Aug 28 21:31:28 2026"
        self.assertTrue(full.startswith(trunc))
        darwin_daemon = (
            f"63990     1 63990     0 {lstart}     "
            f"{trunc} {full} {DRV_TOKEN}"
        )
        fields = nta._parse_bounded_line(darwin_daemon, with_args=True)
        self.assertIsNotNone(fields)
        assert fields is not None
        self.assertEqual(fields.lstart, lstart)
        self.assertEqual(fields.comm, trunc)
        self.assertTrue(nta.is_plausible_truncated_nix_store_comm(fields.comm))
        self.assertIsNone(nta.normalize_nix_comm(fields.comm))
        self.assertEqual(
            nta.effective_normalized_nix_comm(comm=fields.comm, args=fields.args),
            "nix-daemon",
        )
        ident = nta._identity_of(fields)
        self.assertEqual(ident.normalized_comm, "nix-daemon")
        self.assertEqual(ident.canonical_executable_path, full)

        client = 81809

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"{client} nix\n63990 {full}\n"
            if argv == ["ps", "-p", str(client), "-o", BOUNDED_PS_IDENTITY]:
                return (
                    f"{client} 1 {client} 501 {client_lstart}     "
                    f"nix nix build --no-link /nix/store/{DRV_TOKEN}-x.drv\n"
                )
            if argv == ["ps", "-g", str(client), "-o", BOUNDED_PS_GROUP]:
                return f"{client} 1 {client} 501 {client_lstart}     nix\n"
            if argv == ["ps", "-p", "63990", "-o", BOUNDED_PS_IDENTITY]:
                return darwin_daemon + "\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    f"{client} 1 {client} 501 {client_lstart}     nix\n"
                    f"63990 1 63990 0 {lstart}     {trunc}\n"
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=client, drv_token=DRV_TOKEN
            )
        self.assertEqual(result.worst_state, AttributionState.OK)
        self.assertFalse(result.pid_reuse_detected)
        self.assertEqual(result.discovery_trace.associated_daemon_pid, 63990)
        self.assertFalse(
            hasattr(result.discovery_trace, "step_6_daemon_post_topology_identity_command")
        )
        snap = result.identity_snapshots[63990]
        self.assertEqual(snap.normalized_comm, "nix-daemon")
        self.assertEqual(snap.canonical_executable_path, full)
        self.assertEqual(snap.lstart, lstart)

    def test_post_topology_refuses_different_canonical_same_truncated_prefix(self) -> None:
        """Discovery full path A vs post-topology args path B (same trunc) refuses."""
        trunc = "/nix/store/8hznc"
        full_a = (
            "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon"
        )
        full_b = (
            "/nix/store/8hzncq3haxk8l16y480hrxkhrap926py-nix-2.35.2/bin/nix-daemon"
        )
        lstart = "Fri Aug 28 14:04:55 2026"
        self.assertTrue(full_a.startswith(trunc))
        self.assertTrue(full_b.startswith(trunc))
        self.assertNotEqual(full_a, full_b)
        identity_calls = {"n": 0}

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {full_a}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
                    f"5100 1 5100 0 {lstart} {trunc}\n"
                )
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                identity_calls["n"] += 1
                return f"5100 1 5100 0 {lstart} {trunc} {full_b} {DRV_TOKEN}\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=5000, drv_token=DRV_TOKEN
            )
        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)
        self.assertIn("canonical path drift", (result.note or "").lower())
        self.assertEqual(identity_calls["n"], 1)

    def test_post_topology_refuses_inplace_exec_same_pid_uid_lstart(self) -> None:
        """In-place exec: discovery path A, post-topology args path B, same UID/lstart."""
        trunc = "/nix/store/8hznc"
        full_a = (
            "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon"
        )
        full_b = (
            "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix"
        )
        lstart = "Fri Aug 28 14:04:55 2026"
        self.assertTrue(full_a.startswith(trunc))
        self.assertTrue(full_b.startswith(trunc))
        identity_calls = {"n": 0}

        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {full_a}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
                    f"5100 1 5100 0 {lstart} {trunc}\n"
                )
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                identity_calls["n"] += 1
                return f"5100 1 5100 0 {lstart} {trunc} {full_b} {DRV_TOKEN}\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=5000, drv_token=DRV_TOKEN
            )
        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)
        self.assertIn("drift", (result.note or "").lower())
        self.assertEqual(identity_calls["n"], 1)

    def test_post_topology_accepts_unchanged_daemon_exact_canonical(self) -> None:
        """Valid unchanged daemon: discovery path matches single post-topology args query."""
        trunc = "/nix/store/8hznc"
        full = (
            "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon"
        )
        lstart = "Fri Aug 28 14:04:55 2026"
        identity_calls = {"n": 0}
        calls: list[list[str]] = []

        def fake_check_output(argv, *args, **kwargs):
            calls.append(list(argv))
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {full}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
                    f"5100 1 5100 0 {lstart} {trunc}\n"
                )
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                identity_calls["n"] += 1
                return f"5100 1 5100 0 {lstart} {trunc} {full} {DRV_TOKEN}\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=5000, drv_token=DRV_TOKEN
            )
        self.assertEqual(result.worst_state, AttributionState.OK)
        self.assertFalse(result.pid_reuse_detected)
        self.assertEqual(identity_calls["n"], 1)
        self.assertEqual(len(calls), 5)
        self.assertLess(
            calls.index(["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]),
            calls.index(["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]),
        )
        self.assertEqual(
            result.identity_snapshots[5100].canonical_executable_path, full
        )

    def test_topology_full_canonical_path_mismatch_refused_five_commands(self) -> None:
        """Topology full store path must equal discovery and post-topology args paths.

        Exact 5-command poll: discovery+args use ``8hzn…/nix-daemon`` while
        topology uses ``aaaa…/nix-daemon`` → REFUSED with ``pid_reuse``.
        """
        full_8hzn = (
            "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon"
        )
        full_aaaa = (
            "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-nix-2.35.2/bin/nix-daemon"
        )
        lstart = "Fri Aug 28 14:04:55 2026"
        self.assertNotEqual(full_8hzn, full_aaaa)
        self.assertEqual(
            nta.recover_canonical_nix_executable(comm=full_aaaa, args="")[1],
            full_aaaa,
        )
        calls: list[list[str]] = []

        def fake_check_output(argv, *args, **kwargs):
            calls.append(list(argv))
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return f"5000 nix-build\n5100 {full_8hzn}\n"
            if argv == ["ps", "-p", "5000", "-o", BOUNDED_PS_IDENTITY]:
                return _client_identity_line()
            if argv == ["ps", "-g", "5000", "-o", BOUNDED_PS_GROUP]:
                return "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]:
                return (
                    "5000 4999 5000 501 Wed Aug 26 18:00:00 2026 nix-build\n"
                    f"5100 1 5100 0 {lstart} {full_aaaa}\n"
                )
            if argv == ["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]:
                return (
                    f"5100 1 5100 0 {lstart} {full_8hzn} "
                    f"{full_8hzn} {DRV_TOKEN}\n"
                )
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(
                client_pid=5000, drv_token=DRV_TOKEN
            )
        self.assertEqual(result.worst_state, AttributionState.REFUSED)
        self.assertTrue(result.pid_reuse_detected)
        self.assertIn("topology", (result.note or "").lower())
        self.assertIn("canonical", (result.note or "").lower())
        self.assertEqual(len(calls), 5)
        self.assertLess(
            calls.index(["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]),
            calls.index(["ps", "-p", "5100", "-o", BOUNDED_PS_IDENTITY]),
        )

    def test_args_fallback_rejects_unrelated_comm_with_spoofed_argv0(self) -> None:
        spoofed = (
            "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon"
        )
        norm, canonical = nta.recover_canonical_nix_executable(
            comm="bash", args=f"{spoofed} --evil"
        )
        self.assertIsNone(norm)
        self.assertIsNone(canonical)
        self.assertIsNone(
            nta.effective_normalized_nix_comm(comm="bash", args=f"{spoofed} --evil")
        )

    def test_args_fallback_rejects_nonmatching_truncated_prefix(self) -> None:
        full = (
            "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon"
        )
        # Same length class but not a prefix of this argv0.
        bad_trunc = "/nix/store/zzzzz"
        self.assertTrue(nta.is_plausible_truncated_nix_store_comm(bad_trunc))
        self.assertFalse(full.startswith(bad_trunc))
        norm, canonical = nta.recover_canonical_nix_executable(
            comm=bad_trunc, args=f"{full} {DRV_TOKEN}"
        )
        self.assertIsNone(norm)
        self.assertIsNone(canonical)

    def test_exact_identity_rejects_different_store_path_same_pid_lstart_uid(
        self,
    ) -> None:
        full_a = (
            "/nix/store/8hzncq3haxk8l16y480hrxkhrap926px-nix-2.35.2/bin/nix-daemon"
        )
        full_b = (
            "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-nix-2.35.2/bin/nix-daemon"
        )
        prior = nta.ProcessIdentitySnapshot(
            pid=63990,
            lstart="Fri Aug 28 14:04:55 2026",
            normalized_comm="nix-daemon",
            uid=0,
            canonical_executable_path=full_a,
        )
        current = nta.ProcessIdentitySnapshot(
            pid=63990,
            lstart="Fri Aug 28 14:04:55 2026",
            normalized_comm="nix-daemon",
            uid=0,
            canonical_executable_path=full_b,
        )
        self.assertFalse(nta.exact_full_canonical_identity_equal(prior, current))
        self.assertTrue(nta.identity_snapshot_conflict(prior, current))

    def test_group_topology_parser_preserves_spaced_comm(self) -> None:
        line = "5200 5000 5000 501 Wed Aug 26 18:00:02 2026 my spaced comm"
        fields = nta._parse_bounded_line(line, with_args=False)
        self.assertIsNotNone(fields)
        assert fields is not None
        self.assertEqual(fields.comm, "my spaced comm")

    def test_duplicate_nix_pid_in_comm_discovery_fails_closed_error(self) -> None:
        def fake_check_output(argv, *args, **kwargs):
            if argv == ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]:
                return "5000 nix-build\n5000 nix-build\n"
            raise AssertionError(f"unexpected ps argv: {argv}")

        with mock.patch("subprocess.check_output", side_effect=fake_check_output):
            result = nta.sample_ps_rows_legacy_unbounded(client_pid=5000, drv_token=DRV_TOKEN)
        self.assertEqual(result.worst_state, AttributionState.ERROR)
        self.assertIn("duplicate", (result.note or "").lower())

    def test_legacy_observe_accepts_nix_custom_bounded_rejects(self) -> None:
        rows = parse_ps_rows(
            [
                "PID PPID PGID COMM ARGS",
                f"5000 4999 5000 nix-build nix-build --check {DRV_TOKEN}",
                f"5100 1 5100 nix-custom nix-custom {DRV_TOKEN}",
            ]
        )
        legacy = nta.observe_nix_build_tree(5000, rows, drv_token=DRV_TOKEN)
        bounded = nta.observe_nix_build_tree_bounded(5000, rows, drv_token=DRV_TOKEN)
        self.assertEqual(legacy.worst_state, AttributionState.OK)
        self.assertEqual(bounded.worst_state, AttributionState.UNAVAILABLE)
        self.assertFalse(nta.is_nix_worker_comm("nix-custom"))
        self.assertTrue(nta._daemon_comm("nix-custom"))


if __name__ == "__main__":
    unittest.main()
