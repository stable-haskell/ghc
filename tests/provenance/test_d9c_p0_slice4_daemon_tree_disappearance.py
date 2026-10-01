#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Slice 4 full daemon-owned process-tree disappearance tests (operator P0-03; non-live).

Parent HEAD: cb7a48c (Slice 3 fifth package integrated). Maps to immutable 003500Z
P0-02 wording (daemon-owned builder *tree* disappearance). Distinct from accepted
Slice 3 recorded builder-set proof — must not equate the two.
"""
from __future__ import annotations

import importlib
import json
import sys
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

PARENT_HEAD = "cb7a48c"
# Prefer full commit if available; tests accept prefix match via git.
CONTRACT_V4 = (
    ROOT
    / "oracle/0001/evidence/2026-08-27T080000Z-0020-rev47-d9c-live-attribution-probe-contract-v4"
    / "probe-contract.json"
)
SLICE3_TEST = ROOT / "tests/provenance/test_d9c_p0_slice3_daemon_disappearance.py"
SLICE1_TEST = ROOT / "tests/provenance/test_d9c_p0_slice1_subprocess_deadlines.py"
PINNED_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"


def _probe_deadlines():
    from d9c_supervision_contract import d9c_supervision_deadlines_from_probe_contract

    return d9c_supervision_deadlines_from_probe_contract(
        json.loads(CONTRACT_V4.read_text(encoding="utf-8"))
    )


def _new_lease():
    import owned_process_group_lease as lease_mod

    lease = object.__new__(lease_mod.OwnedProcessGroupLease)
    lease.recorded_external_builder_pids = frozenset()
    lease.recorded_external_builder_identities = {}
    lease.recorded_observer_history_pids = frozenset()
    lease.daemon_builder_binding_state = "unbound"
    lease.daemon_owned_builder_set_gone = None
    lease.daemon_owned_builder_set_status = None
    lease.daemon_builder_pid_reuse_detected = False
    lease.recorded_daemon_owned_tree_pids = frozenset()
    lease.recorded_daemon_owned_tree_identities = {}
    lease.daemon_tree_binding_state = "unbound"
    lease.daemon_owned_process_tree_gone = None
    lease.daemon_owned_process_tree_status = None
    lease.daemon_tree_pid_reuse_detected = False
    return lease


class P0Slice4DaemonTreeDisappearanceRedTests(unittest.TestCase):
    def test_contract_still_marks_p0_03_open(self) -> None:
        raw = json.loads(CONTRACT_V4.read_text(encoding="utf-8"))
        status = raw["supervision_enforcement"]["p0_03_daemon_disappearance_status"]
        self.assertEqual(status, "open")

    def test_tree_prove_api_exists_and_is_distinct_from_builder_set(self) -> None:
        tree = importlib.import_module("d9c_daemon_tree_disappearance")
        builders = importlib.import_module("d9c_daemon_disappearance")
        self.assertTrue(callable(tree.prove_daemon_owned_process_tree_gone))
        self.assertTrue(callable(builders.prove_recorded_external_builder_pids_gone))
        self.assertIsNot(
            tree.prove_daemon_owned_process_tree_gone,
            builders.prove_recorded_external_builder_pids_gone,
        )

    def test_slice1_byte_for_byte_unchanged(self) -> None:
        import subprocess

        digest = subprocess.check_output(
            ["git", "hash-object", str(SLICE1_TEST)], text=True
        ).strip()
        self.assertEqual(digest, "e2822142166eadb3dc463c7b07ab216f9b36f0b9")

    def test_builder_set_gone_does_not_imply_tree_gone(self) -> None:
        """Builders absent while associated daemon still alive → tree not gone."""
        builders = importlib.import_module("d9c_daemon_disappearance")
        tree = importlib.import_module("d9c_daemon_tree_disappearance")
        builder_prior = builders.BuilderIdentity(9100, "t0", 501, "nix")
        daemon_prior = builders.BuilderIdentity(9001, "t0", 501, "nix-daemon")

        builder_proof = builders.prove_recorded_external_builder_pids_gone(
            frozenset({9100}),
            identity_priors={9100: builder_prior},
            pid_liveness=lambda _pid: builders.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=True,
        )
        self.assertTrue(builder_proof.gone)

        tree_proof = tree.prove_daemon_owned_process_tree_gone(
            frozenset({9001, 9100}),
            identity_priors={9001: daemon_prior, 9100: builder_prior},
            pid_liveness=lambda pid: (
                builders.PidLiveness.ABSENT
                if pid == 9100
                else builders.PidLiveness.ALIVE
            ),
            identity_of=lambda pid: daemon_prior if pid == 9001 else None,
            plan_bound=True,
        )
        self.assertIsNot(tree_proof.gone, True)
        self.assertFalse(tree_proof.gone)
        self.assertEqual(tree_proof.status, "external_builder_still_present")
        self.assertIn(9001, tree_proof.still_present)

    def test_tree_success_status_is_not_builder_set_status(self) -> None:
        builders = importlib.import_module("d9c_daemon_disappearance")
        tree = importlib.import_module("d9c_daemon_tree_disappearance")
        prior = builders.BuilderIdentity(9001, "t0", 501, "nix-daemon")
        proof = tree.prove_daemon_owned_process_tree_gone(
            frozenset({9001}),
            identity_priors={9001: prior},
            pid_liveness=lambda _pid: builders.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=True,
        )
        self.assertTrue(proof.gone)
        self.assertEqual(proof.status, "all_daemon_owned_process_tree_absent")
        self.assertNotEqual(proof.status, "all_recorded_daemon_owned_builders_absent")

    def test_tree_pid_set_includes_daemon_descendants_and_excludes_client_pgid(self) -> None:
        tree = importlib.import_module("d9c_daemon_tree_disappearance")
        pids = tree.daemon_owned_process_tree_pid_set(
            associated_daemon_pid=9001,
            daemon_descendant_pids={9100, 9200},
            complete_tree_pids={4242, 9001, 9100, 9200, 9300},
            client_pgid_member_pids={4242},
        )
        self.assertEqual(pids, frozenset({9001, 9100, 9200, 9300}))
        self.assertNotIn(4242, pids)

    def test_escaped_pid_retained_via_prior_union(self) -> None:
        tree = importlib.import_module("d9c_daemon_tree_disappearance")
        # Later poll no longer lists 9300 as descendant, but history retains it.
        pids = tree.daemon_owned_process_tree_pid_set(
            associated_daemon_pid=9001,
            daemon_descendant_pids={9100},
            complete_tree_pids={4242, 9001, 9100},
            client_pgid_member_pids={4242},
            prior_tree_union={9001, 9100, 9300},
        )
        self.assertIn(9300, pids)
        self.assertEqual(pids, frozenset({9001, 9100, 9300}))

    def test_missing_tree_identity_prior_never_gone(self) -> None:
        builders = importlib.import_module("d9c_daemon_disappearance")
        tree = importlib.import_module("d9c_daemon_tree_disappearance")
        prior = builders.BuilderIdentity(9001, "t0", 501, "nix-daemon")
        proof = tree.prove_daemon_owned_process_tree_gone(
            frozenset({9001, 9300}),
            identity_priors={9001: prior},
            pid_liveness=lambda _pid: builders.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=True,
        )
        self.assertIsNot(proof.gone, True)
        self.assertFalse(proof.gone)
        self.assertEqual(proof.status, "missing_identity_priors")

    def test_unverifiable_tree_member_never_gone(self) -> None:
        builders = importlib.import_module("d9c_daemon_disappearance")
        tree = importlib.import_module("d9c_daemon_tree_disappearance")
        prior = builders.BuilderIdentity(9001, "t0", 501, "nix-daemon")
        proof = tree.prove_daemon_owned_process_tree_gone(
            frozenset({9001}),
            identity_priors={9001: prior},
            pid_liveness=lambda _pid: builders.PidLiveness.UNVERIFIABLE,
            identity_of=lambda _pid: prior,
            plan_bound=True,
        )
        self.assertIsNot(proof.gone, True)
        self.assertIsNone(proof.gone)

    def test_reuse_blocks_tree_gone(self) -> None:
        builders = importlib.import_module("d9c_daemon_disappearance")
        tree = importlib.import_module("d9c_daemon_tree_disappearance")
        prior = builders.BuilderIdentity(9001, "t0", 501, "nix-daemon")
        reused = builders.BuilderIdentity(9001, "t1", 501, "nix-daemon")
        proof = tree.prove_daemon_owned_process_tree_gone(
            frozenset({9001}),
            identity_priors={9001: prior},
            pid_liveness=lambda _pid: builders.PidLiveness.ALIVE,
            identity_of=lambda _pid: reused,
            plan_bound=True,
        )
        self.assertIsNot(proof.gone, True)
        self.assertFalse(proof.gone)
        self.assertTrue(proof.pid_reuse_detected)

    def test_lease_tree_telemetry_distinct_from_builder_set(self) -> None:
        import owned_process_group_lease as lease_mod

        src = (ROOT / "scripts" / "owned_process_group_lease.py").read_text(encoding="utf-8")
        self.assertIn('"daemon_owned_process_tree_gone"', src)
        self.assertIn('"daemon_owned_builder_set_gone"', src)
        self.assertTrue(
            hasattr(lease_mod.OwnedProcessGroupLease, "prove_daemon_owned_process_tree_gone")
        )
        self.assertTrue(
            hasattr(lease_mod.OwnedProcessGroupLease, "prove_daemon_owned_builder_set_gone")
        )

    def test_lease_tree_bind_and_prove_roundtrip(self) -> None:
        builders = importlib.import_module("d9c_daemon_disappearance")
        lease = _new_lease()
        prior_d = builders.BuilderIdentity(9001, "t0", 501, "nix-daemon")
        prior_b = builders.BuilderIdentity(9100, "t0", 501, "nix")
        lease.record_daemon_tree_from_binding(
            {
                "plan_bound": True,
                "tree_pids": [9001, 9100],
                "tree_identity_priors": {
                    "9001": {
                        "pid": 9001,
                        "lstart": "t0",
                        "uid": 501,
                        "comm": "nix-daemon",
                    },
                    "9100": {
                        "pid": 9100,
                        "lstart": "t0",
                        "uid": 501,
                        "comm": "nix",
                    },
                },
            }
        )
        self.assertEqual(lease.daemon_tree_binding_state, "bound")
        self.assertEqual(lease.recorded_daemon_owned_tree_pids, frozenset({9001, 9100}))
        proof = lease.prove_daemon_owned_process_tree_gone(
            pid_liveness=lambda _pid: builders.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
        )
        self.assertTrue(proof.gone)
        self.assertTrue(lease.daemon_owned_process_tree_gone)
        self.assertEqual(
            lease.daemon_owned_process_tree_status,
            "all_daemon_owned_process_tree_absent",
        )
        # Builder-set telemetry remains untouched by tree prove.
        self.assertIsNone(lease.daemon_owned_builder_set_gone)

    def test_lease_tree_unbound_never_gone(self) -> None:
        builders = importlib.import_module("d9c_daemon_disappearance")
        lease = _new_lease()
        lease.record_daemon_tree_from_binding(None)
        proof = lease.prove_daemon_owned_process_tree_gone(
            pid_liveness=lambda _pid: builders.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
        )
        self.assertIsNot(proof.gone, True)
        self.assertIsNone(proof.gone)
        self.assertEqual(proof.status, "cancel_plan_unbound")

    def test_builder_set_binding_does_not_populate_tree(self) -> None:
        lease = _new_lease()
        lease.record_external_builders_from_cancel_plan(
            {
                "plan_bound": True,
                "external_pids": [9100],
                "external_pids_observer_history_union": [9100],
                "external_identity_priors": {
                    "9100": {
                        "pid": 9100,
                        "lstart": "t0",
                        "uid": 501,
                        "comm": "nix",
                    }
                },
            }
        )
        self.assertEqual(lease.daemon_builder_binding_state, "bound")
        self.assertEqual(lease.daemon_tree_binding_state, "unbound")
        self.assertEqual(lease.recorded_daemon_owned_tree_pids, frozenset())

    def test_slice3_builder_set_success_status_unchanged(self) -> None:
        builders = importlib.import_module("d9c_daemon_disappearance")
        prior = builders.BuilderIdentity(9100, "t0", 501, "nix")
        proof = builders.prove_recorded_external_builder_pids_gone(
            frozenset({9100}),
            identity_priors={9100: prior},
            pid_liveness=lambda _pid: builders.PidLiveness.ABSENT,
            identity_of=lambda _pid: None,
            plan_bound=True,
        )
        self.assertTrue(proof.gone)
        self.assertEqual(proof.status, "all_recorded_daemon_owned_builders_absent")

    def test_observer_accumulates_tree_union_including_daemon_and_escape(self) -> None:
        import d9c_live_attribution_probe as probe_mod
        from nix_tree_attribution import (
            AttributionState,
            BoundedDiscoveryTrace,
            BoundedSampleResult,
            ProcessIdentitySnapshot,
            PsRow,
            TreeObservation,
        )

        observer = probe_mod.ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_probe_deadlines(),
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )

        def make_sample(*, descendants, complete, snaps):
            rows = [
                PsRow(4242, 1, 4242, "nix", f"nix build {PINNED_TOKEN}"),
                PsRow(9001, 1, 9001, "nix-daemon", f"nix-daemon {PINNED_TOKEN}"),
            ]
            for pid in descendants:
                rows.append(PsRow(pid, 9001, 9001, "nix", "worker"))
            return BoundedSampleResult(
                rows=rows,
                worst_state=AttributionState.OK,
                discovery_trace=BoundedDiscoveryTrace(
                    step_1_command=["ps"],
                    nix_candidates=[],
                    step_2_client_pgid=4242,
                    step_3_command=["ps"],
                    step_4_nix_args_pids=[9001],
                    step_5_topology_command=["ps"],
                    associated_daemon_pid=9001,
                    daemon_descendant_pids=list(descendants),
                    complete_tree_pids=list(complete),
                ),
                identity_snapshots=snaps,
            ), TreeObservation(
                peak_nproc_client_pgid=1,
                peak_nproc_complete_tree=len(complete),
                worst_state=AttributionState.OK,
                client_pgid=4242,
                complete_tree_pids=frozenset(complete),
                observed_daemon_pids=frozenset({9001}),
                associated_daemon_pid=9001,
            )

        snaps1 = {
            9001: ProcessIdentitySnapshot(9001, "t0", "nix-daemon", 501),
            9100: ProcessIdentitySnapshot(9100, "t0", "nix", 501),
            9300: ProcessIdentitySnapshot(9300, "t0", "nix", 501),
        }
        sample1, obs1 = make_sample(
            descendants=[9100, 9300],
            complete=[4242, 9001, 9100, 9300],
            snaps=snaps1,
        )
        # Second poll: 9300 escaped (no longer descendant); must remain in union.
        snaps2 = {
            9001: ProcessIdentitySnapshot(9001, "t0", "nix-daemon", 501),
            9100: ProcessIdentitySnapshot(9100, "t1", "nix", 501),  # mutated — prior frozen
        }
        sample2, obs2 = make_sample(
            descendants=[9100],
            complete=[4242, 9001, 9100],
            snaps=snaps2,
        )
        samples = [sample1, sample2]
        observations = [obs1, obs2]
        clock = {"t": 1000.0}

        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            side_effect=lambda *_a, **_k: samples.pop(0),
        ), mock.patch(
            "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
            side_effect=lambda *_a, **_k: observations.pop(0),
        ):
            observer(4242)
            clock["t"] = 1000.2
            observer._monotonic_now = lambda: clock["t"]
            observer(4242)

        binding = observer.daemon_tree_disappearance_binding()
        self.assertIsNotNone(binding)
        assert binding is not None
        self.assertEqual(binding["plan_bound"], True)
        self.assertEqual(set(binding["tree_pids"]), {9001, 9100, 9300})
        priors = binding["tree_identity_priors"]
        self.assertEqual(priors["9001"]["comm"], "nix-daemon")
        self.assertEqual(priors["9100"]["lstart"], "t0")  # frozen first-seen
        self.assertIn("9300", priors)

    def test_supervisor_binds_tree_before_finalize(self) -> None:
        import ast

        path = ROOT / "scripts" / "agent_supervisor.py"
        src = path.read_text(encoding="utf-8")
        tree = ast.parse(src)
        func = None
        for node in tree.body:
            if isinstance(node, ast.FunctionDef) and node.name == "run_supervised_d9c_stable":
                func = node
        self.assertIsNotNone(func)
        ordered = []
        for node in ast.walk(func):
            if isinstance(node, ast.Call):
                name = None
                if isinstance(node.func, ast.Attribute):
                    name = node.func.attr
                elif isinstance(node.func, ast.Name):
                    name = node.func.id
                if name in {
                    "bind_external_builders_from_observer",
                    "bind_daemon_tree_from_observer",
                    "finalize",
                }:
                    ordered.append((node.lineno, node.col_offset, name))
        ordered.sort()
        names = [n for _, _, n in ordered]
        self.assertIn("bind_daemon_tree_from_observer", names)
        self.assertIn("finalize", names)
        self.assertLess(
            names.index("bind_daemon_tree_from_observer"),
            names.index("finalize"),
        )


if __name__ == "__main__":
    unittest.main()
