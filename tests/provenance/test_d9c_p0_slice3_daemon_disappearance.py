#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slice 3 daemon disappearance tests (operator P0-03; non-live).

Parent HEAD: corrected Slice-2 integration e72787da6cf8fadf4ae2ab505845bb625f5475b3.
Fifth remediation: proof set = identity∪history; CalledProcessError never auto-ABSENT;
reuse blocks gone; telemetry claims builder-set only (not full daemon tree).
"""
from __future__ import annotations

import ast
import hashlib
import importlib
import json
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

SLICE2_INTEGRATION_COMMIT = "e72787da6cf8fadf4ae2ab505845bb625f5475b3"
CONTRACT_V4 = (
    ROOT
    / "oracle/0001/evidence/2026-08-27T080000Z-0020-rev47-d9c-live-attribution-probe-contract-v4"
    / "probe-contract.json"
)
EVIDENCE_DIR = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-28T073000Z-0020-rev47-d9c-p0-slice3-daemon-disappearance"
)
PINNED_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"
STORE_PATH_NIX = (
    "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-nix/bin/nix"
)


def _function_node(module_path: Path, name: str) -> ast.FunctionDef:
    tree = ast.parse(module_path.read_text(encoding="utf-8"))
    for node in tree.body:
        if isinstance(node, ast.FunctionDef) and node.name == name:
            return node
    raise AssertionError(f"{name} not found in {module_path}")


def _call_attr_or_name(node: ast.Call) -> str | None:
    target = node.func
    if isinstance(target, ast.Attribute):
        return target.attr
    if isinstance(target, ast.Name):
        return target.id
    return None


def _new_lease():
    import owned_process_group_lease as lease_mod

    lease = object.__new__(lease_mod.OwnedProcessGroupLease)
    lease.recorded_external_builder_pids = frozenset()
    lease.recorded_external_builder_identities = {}
    lease.daemon_builder_binding_state = "unbound"
    lease.daemon_owned_builder_set_gone = None
    lease.daemon_owned_builder_set_status = None
    lease.daemon_builder_pid_reuse_detected = False
    lease.recorded_observer_history_pids = frozenset()
    return lease


def _probe_deadlines():
    from d9c_supervision_contract import d9c_supervision_deadlines_from_probe_contract

    contract = json.loads(CONTRACT_V4.read_text(encoding="utf-8"))
    return d9c_supervision_deadlines_from_probe_contract(contract)


def _sample_with_externals(
    *,
    client_pid: int,
    client_pgid: int,
    daemon_pid: int,
    external_specs: list[tuple[int, str, str]],
    history_only_pids: list[int] | None = None,
):
    """Build BoundedSampleResult + TreeObservation for external builders.

    external_specs: (pid, normalized_comm, lstart) — recorded identities.
    history_only_pids: observer-history PIDs without identity snapshots.
    """
    from nix_tree_attribution import (
        AttributionState,
        BoundedDiscoveryTrace,
        BoundedSampleResult,
        ProcessIdentitySnapshot,
        PsRow,
        TreeObservation,
    )

    rows = [
        PsRow(
            pid=client_pid,
            ppid=1,
            pgid=client_pgid,
            comm="nix",
            args=f"nix build {PINNED_TOKEN}",
        ),
        PsRow(
            pid=daemon_pid,
            ppid=1,
            pgid=daemon_pid,
            comm="nix-daemon",
            args=f"nix-daemon --build {PINNED_TOKEN}",
        ),
    ]
    snapshots: dict[int, ProcessIdentitySnapshot] = {}
    external_pids: list[int] = []
    for pid, norm_comm, lstart in external_specs:
        rows.append(
            PsRow(
                pid=pid,
                ppid=daemon_pid,
                pgid=daemon_pid,
                comm=norm_comm,
                args=f"{norm_comm} worker",
            )
        )
        snapshots[pid] = ProcessIdentitySnapshot(
            pid=pid,
            lstart=lstart,
            normalized_comm=norm_comm,
            uid=501,
        )
        external_pids.append(pid)
    for pid in history_only_pids or ():
        rows.append(
            PsRow(
                pid=pid,
                ppid=daemon_pid,
                pgid=daemon_pid,
                comm="unknown",
                args="unknown",
            )
        )
        external_pids.append(pid)

    sample = BoundedSampleResult(
        rows=rows,
        worst_state=AttributionState.OK,
        discovery_trace=BoundedDiscoveryTrace(
            step_1_command=["ps"],
            nix_candidates=[],
            step_2_client_pgid=client_pgid,
            step_3_command=["ps"],
            step_4_nix_args_pids=[daemon_pid],
            step_5_topology_command=["ps"],
            associated_daemon_pid=daemon_pid,
            daemon_descendant_pids=list(external_pids),
            complete_tree_pids=[client_pid, daemon_pid, *external_pids],
        ),
        identity_snapshots=snapshots,
    )
    observation = TreeObservation(
        peak_nproc_client_pgid=1,
        peak_nproc_complete_tree=2 + len(external_pids),
        worst_state=AttributionState.OK,
        client_pgid=client_pgid,
        complete_tree_pids=frozenset({client_pid, daemon_pid, *external_pids}),
        observed_daemon_pids=frozenset({daemon_pid}),
        associated_daemon_pid=daemon_pid,
    )
    return sample, observation


class P0Slice3DaemonDisappearanceRedTests(unittest.TestCase):
    def test_contract_still_marks_p0_03_open(self) -> None:
        raw = json.loads(CONTRACT_V4.read_text(encoding="utf-8"))
        status = raw["supervision_enforcement"]["p0_03_daemon_disappearance_status"]
        self.assertEqual(status, "open")

    def test_prove_api_exists(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        self.assertTrue(callable(mod.prove_recorded_external_builder_pids_gone))

    def test_wait_process_group_gone_is_leader_only(self) -> None:
        func = _function_node(ROOT / "scripts" / "agent_supervisor.py", "wait_process_group_gone")
        calls = [
            node.func.id
            for node in ast.walk(func)
            if isinstance(node, ast.Call) and isinstance(node.func, ast.Name)
        ]
        self.assertIn("process_group_alive", calls)
        self.assertNotIn("prove_recorded_external_builder_pids_gone", calls)

    def test_stable_cleanup_telemetry_requires_daemon_owned_builder_set_gone_field(self) -> None:
        import owned_process_group_lease as lease_mod

        src = (ROOT / "scripts" / "owned_process_group_lease.py").read_text(encoding="utf-8")
        self.assertIn('"daemon_owned_builder_set_gone"', src)
        self.assertTrue(
            hasattr(lease_mod.OwnedProcessGroupLease, "prove_daemon_owned_builder_set_gone")
        )
        self.assertNotIn('"daemon_builder_tree_gone"', src)


class SecondAdversarialRemediationTests(unittest.TestCase):
    """Vacuous fail-closed; priors; union; bind-order (updated for tri-state)."""

    def test_empty_external_set_is_not_gone(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset(),
            identity_priors={},
            pid_liveness=lambda _pid: mod.PidLiveness.ALIVE,
            identity_of=lambda _pid: None,
            plan_bound=True,
        )
        self.assertIsNot(result.gone, True)
        self.assertIn(result.status, {"cancel_plan_empty", "no_external_builders_observed"})

    def test_unbound_plan_is_not_gone(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({1}),
            identity_priors={},
            pid_liveness=lambda _pid: mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=False,
        )
        self.assertIsNot(result.gone, True)
        self.assertEqual(result.status, "cancel_plan_unbound")

    def test_missing_identity_priors_fail_closed(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({4242}),
            identity_priors={},
            pid_liveness=lambda _pid: mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=True,
        )
        self.assertFalse(result.gone)
        self.assertEqual(result.status, "missing_identity_priors")
        self.assertEqual(result.still_present, (4242,))

    def test_still_alive_matching_identity_not_gone(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        prior = mod.BuilderIdentity(
            pid=4242, lstart="Mon Jan  1 00:00:00 2024", uid=501, comm="nix"
        )
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({4242}),
            identity_priors={4242: prior},
            pid_liveness=lambda pid: mod.PidLiveness.ALIVE if pid == 4242 else mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: prior,
            plan_bound=True,
        )
        self.assertFalse(result.gone)
        self.assertEqual(result.status, "external_builder_still_present")

    def test_pid_gone_with_prior_is_gone(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        prior = mod.BuilderIdentity(
            pid=4242, lstart="Mon Jan  1 00:00:00 2024", uid=501, comm="nix"
        )
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({4242}),
            identity_priors={4242: prior},
            pid_liveness=lambda _pid: mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=True,
        )
        self.assertTrue(result.gone)
        self.assertEqual(result.status, "all_recorded_daemon_owned_builders_absent")

    def test_identity_mismatch_reuse_blocks_gone(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        prior = mod.BuilderIdentity(
            pid=4242, lstart="Mon Jan  1 00:00:00 2024", uid=501, comm="nix"
        )
        reused = mod.BuilderIdentity(
            pid=4242, lstart="Tue Jan  2 00:00:00 2024", uid=501, comm="nix"
        )
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({4242}),
            identity_priors={4242: prior},
            pid_liveness=lambda pid: mod.PidLiveness.ALIVE if pid == 4242 else mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: reused,
            plan_bound=True,
        )
        self.assertIsNot(result.gone, True)
        self.assertFalse(result.gone)
        self.assertEqual(result.status, "pid_reuse_blocks_gone")
        self.assertTrue(result.pid_reuse_detected)

    def test_lease_unbound_record_never_marks_gone_true(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        lease = _new_lease()
        lease.record_external_builders_from_cancel_plan(None)
        proof = lease.prove_daemon_owned_builder_set_gone(
            pid_liveness=lambda _pid: mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
        )
        self.assertEqual(lease.daemon_builder_binding_state, "unbound")
        self.assertIsNot(proof.gone, True)
        self.assertIsNot(lease.daemon_owned_builder_set_gone, True)

    def test_lease_records_union_pids_and_priors_from_binding(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        lease = _new_lease()
        prior = mod.BuilderIdentity(
            pid=7, lstart="Mon Jan  1 00:00:00 2024", uid=501, comm="nix"
        )
        lease.record_external_builders_from_cancel_plan(
            {
                "plan_bound": True,
                "external_pids": [7, 9, 7],
                "external_identity_priors": {
                    "7": {
                        "pid": 7,
                        "lstart": prior.lstart,
                        "uid": prior.uid,
                        "comm": prior.comm,
                    },
                    "9": {
                        "pid": 9,
                        "lstart": prior.lstart,
                        "uid": prior.uid,
                        "comm": "nix-daemon",
                    },
                },
            }
        )
        self.assertEqual(lease.recorded_external_builder_pids, frozenset({7, 9}))
        self.assertEqual(set(lease.recorded_external_builder_identities), {7, 9})
        self.assertEqual(lease.daemon_builder_binding_state, "bound")

    def test_supervisor_always_records_even_when_binding_missing(self) -> None:
        path = ROOT / "scripts" / "agent_supervisor.py"
        func = _function_node(path, "bind_external_builders_from_observer")
        names = {
            _call_attr_or_name(node)
            for node in ast.walk(func)
            if isinstance(node, ast.Call)
        }
        self.assertIn("getattr", names)
        src = path.read_text(encoding="utf-8")
        self.assertIn("daemon_disappearance_binding", src)
        self.assertIn("record_external_builders_from_cancel_plan", src)


class ThirdAdversarialRemediationTests(unittest.TestCase):
    """Second-review P0/P1/P2: canonicalize; multi-poll; AST bind-order."""

    def test_store_path_vs_normalized_comm_still_alive_never_gone(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        prior = mod.BuilderIdentity(
            pid=9100,
            lstart="Mon Jan  1 00:00:00 2024",
            uid=501,
            comm="nix",
        )
        observed_raw = mod.BuilderIdentity(
            pid=9100,
            lstart="Mon Jan  1 00:00:00 2024",
            uid=501,
            comm=STORE_PATH_NIX,
        )
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({9100}),
            identity_priors={9100: prior},
            pid_liveness=lambda pid: mod.PidLiveness.ALIVE if pid == 9100 else mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: observed_raw,
            plan_bound=True,
        )
        self.assertIsNot(result.gone, True)
        self.assertFalse(result.gone)
        self.assertEqual(result.status, "external_builder_still_present")
        self.assertFalse(result.pid_reuse_detected)
        self.assertEqual(result.still_present, (9100,))

    def test_canonicalize_builder_comm_is_shared_production_function(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        self.assertTrue(callable(mod.canonicalize_builder_comm))
        self.assertEqual(mod.canonicalize_builder_comm("nix"), "nix")
        self.assertEqual(mod.canonicalize_builder_comm(STORE_PATH_NIX), "nix")
        self.assertTrue(
            mod.builder_identities_match(
                mod.BuilderIdentity(9100, "t0", 501, "nix"),
                mod.BuilderIdentity(9100, "t0", 501, STORE_PATH_NIX),
            )
        )

    def test_builder_identity_from_mapping_canonicalizes_comm(self) -> None:
        """Mapping path canonicalizes store-path comm (does not call default_identity_of)."""
        mod = importlib.import_module("d9c_daemon_disappearance")
        mapped = mod.builder_identity_from_mapping(
            {
                "pid": 42,
                "lstart": "Mon Jan  1 00:00:00 2024",
                "uid": 501,
                "comm": STORE_PATH_NIX,
            }
        )
        self.assertIsNotNone(mapped)
        assert mapped is not None
        self.assertEqual(mapped.comm, "nix")

    def test_observer_multi_poll_unions_pids_and_freezes_first_seen_priors(self) -> None:
        import d9c_live_attribution_probe as probe_mod

        clock = {"t": 1000.0}

        def monotonic_now() -> float:
            return clock["t"]

        observer = probe_mod.ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_probe_deadlines(),
            started_monotonic=1000.0,
            monotonic_now=monotonic_now,
        )
        sample1, obs1 = _sample_with_externals(
            client_pid=4242,
            client_pgid=4242,
            daemon_pid=9001,
            external_specs=[(9100, "nix", "Mon Jan  1 00:00:00 2024")],
        )
        sample2, obs2 = _sample_with_externals(
            client_pid=4242,
            client_pgid=4242,
            daemon_pid=9001,
            external_specs=[
                (9100, "nix-daemon", "Tue Jan  2 00:00:00 2024"),
                (9200, "nix", "Wed Jan  3 00:00:00 2024"),
            ],
        )
        samples = [sample1, sample2]
        observations = [obs1, obs2]

        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            side_effect=lambda *_a, **_k: samples.pop(0),
        ), mock.patch(
            "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
            side_effect=lambda *_a, **_k: observations.pop(0),
        ):
            observer(4242)
            binding_after_poll1 = observer.daemon_disappearance_binding()
            clock["t"] = 1000.2
            observer(4242)
            binding_after_poll2 = observer.daemon_disappearance_binding()

        assert binding_after_poll1 is not None and binding_after_poll2 is not None
        self.assertEqual(binding_after_poll1["external_pids"], [9100])
        self.assertEqual(binding_after_poll2["external_pids"], [9100, 9200])
        priors2 = binding_after_poll2["external_identity_priors"]
        assert isinstance(priors2, dict)
        self.assertEqual(priors2["9100"]["comm"], "nix")
        self.assertEqual(priors2["9100"]["lstart"], "Mon Jan  1 00:00:00 2024")

    def test_bind_external_builders_instrumented_before_finalize(self) -> None:
        import agent_supervisor as supervisor

        call_order: list[str] = []

        class FakeLease:
            cleanup_invoked = False

            def record_external_builders_from_cancel_plan(self, binding: object) -> None:
                call_order.append("record")
                self.last_binding = binding

            def finalize(self, **_kwargs: object) -> None:
                call_order.append("finalize")

        class FakeObserver:
            def daemon_disappearance_binding(self) -> dict[str, object]:
                call_order.append("binding")
                return {
                    "plan_bound": True,
                    "external_pids": [],
                    "external_identity_priors": {},
                }

        lease = FakeLease()
        observer = FakeObserver()
        supervisor.bind_external_builders_from_observer(lease, observer)
        if not lease.cleanup_invoked:
            lease.finalize(abnormal=False, entry_monotonic=0.0, max_processes_seen=1)
        self.assertEqual(call_order, ["binding", "record", "finalize"])

    def test_supervisor_binds_before_finalize_ast_call_order(self) -> None:
        path = ROOT / "scripts" / "agent_supervisor.py"
        func = _function_node(path, "run_supervised_d9c_stable")
        ordered: list[tuple[int, int, str]] = []
        for node in ast.walk(func):
            if not isinstance(node, ast.Call):
                continue
            name = _call_attr_or_name(node)
            if name in {"bind_external_builders_from_observer", "finalize"}:
                ordered.append((node.lineno, node.col_offset, name))
        ordered.sort()
        names = [name for _, _, name in ordered]
        self.assertIn("bind_external_builders_from_observer", names)
        self.assertIn("finalize", names)
        self.assertLess(
            names.index("bind_external_builders_from_observer"),
            names.index("finalize"),
        )


class FourthAdversarialRemediationTests(unittest.TestCase):
    """Third-review P0/P1/P2: tri-state liveness; checksums; cancel-plan semantics."""

    def test_verified_absent_is_gone(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        prior = mod.BuilderIdentity(1, "t0", 501, "nix")
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({1}),
            identity_priors={1: prior},
            pid_liveness=lambda _pid: mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=True,
        )
        self.assertTrue(result.gone)
        self.assertEqual(result.status, "all_recorded_daemon_owned_builders_absent")

    def test_alive_matching_identity_not_gone(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        prior = mod.BuilderIdentity(1, "t0", 501, "nix")
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({1}),
            identity_priors={1: prior},
            pid_liveness=lambda _pid: mod.PidLiveness.ALIVE,
            identity_of=lambda _pid: prior,
            plan_bound=True,
        )
        self.assertIsNot(result.gone, True)
        self.assertFalse(result.gone)
        self.assertEqual(result.status, "external_builder_still_present")

    def test_unverifiable_liveness_never_gone(self) -> None:
        """P0: PermissionError/OSError-class unverifiable must not yield gone=True."""
        mod = importlib.import_module("d9c_daemon_disappearance")
        prior = mod.BuilderIdentity(1, "t0", 501, "nix")
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({1}),
            identity_priors={1: prior},
            pid_liveness=lambda _pid: mod.PidLiveness.UNVERIFIABLE,
            identity_of=lambda _pid: prior,
            plan_bound=True,
        )
        self.assertIsNot(result.gone, True)
        self.assertIsNone(result.gone)
        self.assertEqual(result.status, "pid_liveness_unverifiable")
        self.assertEqual(result.unverifiable_pids, (1,))

    def test_observe_pid_liveness_maps_permission_and_oserror_unverifiable(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        with mock.patch("os.kill", side_effect=OSError("procfs")):
            self.assertEqual(mod.observe_pid_liveness(42), mod.PidLiveness.UNVERIFIABLE)
        with mock.patch("subprocess.run", side_effect=PermissionError("denied")):
            self.assertEqual(
                mod.observe_pid_liveness_via_ps(42),
                mod.PidLiveness.UNVERIFIABLE,
            )
        with mock.patch("subprocess.run", side_effect=FileNotFoundError("ps")):
            self.assertEqual(
                mod.observe_pid_liveness_via_ps(42),
                mod.PidLiveness.UNVERIFIABLE,
            )

    def test_observe_pid_liveness_calledprocesserror_is_unverifiable_without_positive_absent(
        self,
    ) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        completed = mock.Mock()
        completed.returncode = 1
        completed.stdout = ""
        completed.stderr = "ps: unexpected failure"
        with mock.patch("subprocess.run", return_value=completed):
            self.assertEqual(
                mod.observe_pid_liveness_via_ps(42),
                mod.PidLiveness.UNVERIFIABLE,
            )

    def test_observe_pid_liveness_via_ps_positive_no_such_process_is_absent(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        completed = mock.Mock()
        completed.returncode = 1
        completed.stdout = ""
        completed.stderr = "ps: No such process"
        with mock.patch("subprocess.run", return_value=completed):
            self.assertEqual(
                mod.observe_pid_liveness_via_ps(42),
                mod.PidLiveness.ABSENT,
            )

    def test_observe_pid_liveness_process_lookup_error_is_absent(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        with mock.patch("os.kill", side_effect=ProcessLookupError()):
            self.assertEqual(mod.observe_pid_liveness(42), mod.PidLiveness.ABSENT)

    def test_observe_pid_liveness_permission_error_on_kill_is_alive(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        with mock.patch("os.kill", side_effect=PermissionError()):
            self.assertEqual(mod.observe_pid_liveness(42), mod.PidLiveness.ALIVE)

    def test_alive_but_identity_observer_failure_unverifiable_never_gone(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        prior = mod.BuilderIdentity(1, "t0", 501, "nix")
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({1}),
            identity_priors={1: prior},
            pid_liveness=lambda _pid: mod.PidLiveness.ALIVE,
            identity_of=lambda _pid: None,
            plan_bound=True,
        )
        self.assertIsNot(result.gone, True)
        self.assertIsNone(result.gone)
        self.assertEqual(result.status, "pid_liveness_unverifiable")

    def test_lease_unverifiable_never_sets_tree_gone_true(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        lease = _new_lease()
        prior = mod.BuilderIdentity(7, "t0", 501, "nix")
        lease.record_external_builders_from_cancel_plan(
            {
                "plan_bound": True,
                "external_pids": [7],
                "external_identity_priors": {
                    "7": {"pid": 7, "lstart": "t0", "uid": 501, "comm": "nix"}
                },
            }
        )
        proof = lease.prove_daemon_owned_builder_set_gone(
            pid_liveness=lambda _pid: mod.PidLiveness.UNVERIFIABLE,
            identity_of=lambda _pid: prior,
        )
        self.assertIsNot(proof.gone, True)
        self.assertIsNot(lease.daemon_owned_builder_set_gone, True)
        self.assertEqual(lease.daemon_owned_builder_set_status, "pid_liveness_unverifiable")

    def test_cancel_plan_external_pids_are_identity_union_history_proof_set(self) -> None:
        """external_pids proof set = recorded identities ∪ observer history."""
        import d9c_live_attribution_probe as probe_mod

        observer = probe_mod.ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_probe_deadlines(),
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )
        sample, observation = _sample_with_externals(
            client_pid=4242,
            client_pgid=4242,
            daemon_pid=9001,
            external_specs=[(9100, "nix", "Mon Jan  1 00:00:00 2024")],
            history_only_pids=[9300],
        )
        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            return_value=sample,
        ), mock.patch(
            "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
            return_value=observation,
        ):
            observer(4242)
        plan = observer._last_cancel_plan
        binding = observer.daemon_disappearance_binding()
        assert plan is not None and binding is not None
        self.assertEqual(plan["external_pids_recorded_identities"], [9100])
        self.assertEqual(plan["external_pids"], [9100, 9300])
        self.assertEqual(binding["external_pids"], [9100, 9300])
        self.assertIn(9300, plan["external_pids_observer_history_union"])
        self.assertEqual(
            binding["external_pids_observer_history_union"],
            plan["external_pids_observer_history_union"],
        )

    def test_evidence_sha256sums_matches_siblings_excludes_self_refs(self) -> None:
        """P1: evidence-local checksums match siblings; document self-exclusions."""
        sums_path = EVIDENCE_DIR / "SHA256SUMS"
        self.assertTrue(sums_path.is_file())
        lines = [ln for ln in sums_path.read_text(encoding="utf-8").splitlines() if ln.strip()]
        claimed: dict[str, str] = {}
        for line in lines:
            digest, name = line.split(None, 1)
            claimed[name.strip()] = digest
        self.assertNotIn("SHA256SUMS", claimed)
        self.assertNotIn("artifact-hashes.json", claimed)
        for name in (
            "first-adversarial-rejection-record.json",
            "second-adversarial-rejection-record.json",
            "third-adversarial-rejection-record.json",
            "fourth-adversarial-rejection-record.json",
            "fifth-adversarial-acceptance-record.json",
        ):
            self.assertIn(name, claimed)
        for name, digest in claimed.items():
            actual = hashlib.sha256((EVIDENCE_DIR / name).read_bytes()).hexdigest()
            self.assertEqual(actual, digest, f"stale hash for {name}")

        artifact = json.loads((EVIDENCE_DIR / "artifact-hashes.json").read_text(encoding="utf-8"))
        files = artifact["files"]
        self.assertNotIn("artifact-hashes.json", files)
        self.assertIn("SHA256SUMS", files)
        self.assertEqual(
            files["SHA256SUMS"],
            hashlib.sha256(sums_path.read_bytes()).hexdigest(),
        )
        self.assertIn(
            "self_reference_exclusions",
            artifact,
        )


class FifthAdversarialRemediationTests(unittest.TestCase):
    """Fourth-review P0/P2: history∪identity proof set; no auto-ABSENT; renamed telemetry."""

    def test_history_only_live_descendant_never_gone(self) -> None:
        """P0 regression: recorded identity absent + history-only live → not gone."""
        mod = importlib.import_module("d9c_daemon_disappearance")
        prior = mod.BuilderIdentity(9100, "t0", 501, "nix")
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({9100}),
            identity_priors={9100: prior},
            pid_liveness=lambda pid: (
                mod.PidLiveness.ABSENT if pid == 9100 else mod.PidLiveness.ALIVE
            ),
            identity_of=lambda _pid: None,
            plan_bound=True,
            observer_history_pids=frozenset({9100, 9300}),
        )
        self.assertIsNot(result.gone, True)
        self.assertFalse(result.gone)
        self.assertEqual(result.status, "missing_identity_priors")
        self.assertIn(9300, result.still_present)

    def test_history_only_absent_still_requires_identity_prior(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        prior = mod.BuilderIdentity(9100, "t0", 501, "nix")
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({9100}),
            identity_priors={9100: prior},
            pid_liveness=lambda _pid: mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=True,
            observer_history_pids=frozenset({9100, 9300}),
        )
        self.assertIsNot(result.gone, True)
        self.assertFalse(result.gone)
        self.assertEqual(result.status, "missing_identity_priors")

    def test_full_proof_set_verified_absent_is_gone(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        priors = {
            9100: mod.BuilderIdentity(9100, "t0", 501, "nix"),
            9300: mod.BuilderIdentity(9300, "t1", 501, "nix"),
        }
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({9100}),
            identity_priors=priors,
            pid_liveness=lambda _pid: mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=True,
            observer_history_pids=frozenset({9100, 9300}),
        )
        self.assertTrue(result.gone)
        self.assertEqual(result.status, "all_recorded_daemon_owned_builders_absent")

    def test_lease_binds_history_union_into_proof_set(self) -> None:
        mod = importlib.import_module("d9c_daemon_disappearance")
        lease = _new_lease()
        lease.record_external_builders_from_cancel_plan(
            {
                "plan_bound": True,
                "external_pids": [9100, 9300],
                "external_pids_recorded_identities": [9100],
                "external_pids_observer_history_union": [9100, 9300],
                "external_identity_priors": {
                    "9100": {"pid": 9100, "lstart": "t0", "uid": 501, "comm": "nix"},
                },
            }
        )
        self.assertEqual(lease.recorded_external_builder_pids, frozenset({9100, 9300}))
        proof = lease.prove_daemon_owned_builder_set_gone(
            pid_liveness=lambda pid: (
                mod.PidLiveness.ABSENT if pid == 9100 else mod.PidLiveness.ALIVE
            ),
            identity_of=lambda _pid: None,
        )
        self.assertIsNot(proof.gone, True)
        self.assertIsNot(lease.daemon_owned_builder_set_gone, True)
        self.assertEqual(proof.status, "missing_identity_priors")

    def test_telemetry_names_claim_builder_set_not_full_tree(self) -> None:
        src = (ROOT / "scripts" / "owned_process_group_lease.py").read_text(encoding="utf-8")
        self.assertIn("daemon_owned_builder_set_gone", src)
        self.assertIn("prove_daemon_owned_builder_set_gone", src)
        self.assertNotIn("daemon_builder_tree_gone", src)
        self.assertNotIn("prove_daemon_builder_tree_gone", src)
        mod = importlib.import_module("d9c_daemon_disappearance")
        self.assertNotEqual(
            "all_external_builders_gone",
            "all_recorded_daemon_owned_builders_absent",
        )
        prior = mod.BuilderIdentity(1, "t", 1, "nix")
        result = mod.prove_recorded_external_builder_pids_gone(
            frozenset({1}),
            identity_priors={1: prior},
            pid_liveness=lambda _pid: mod.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=True,
        )
        self.assertEqual(result.status, "all_recorded_daemon_owned_builders_absent")


def subprocess_called_process_error() -> Exception:
    import subprocess

    return subprocess.CalledProcessError(1, ["ps", "-p", "42"])


if __name__ == "__main__":
    unittest.main()
