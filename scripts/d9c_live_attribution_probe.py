#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D9c live Darwin attribution probe helpers (113500Z rev2 design slice)."""
from __future__ import annotations

import argparse
import hashlib
import json
import re
import subprocess
import sys
import time
from dataclasses import dataclass, field
from pathlib import Path
from typing import Callable, Mapping, Sequence

from d9c_subprocess_budget import PreflightDeadline

from nix_tree_attribution import (
    AttributionState,
    BoundedDiscoveryTrace,
    NIX_BASE32_ALPHABET,
    PsRow,
    observe_nix_build_tree_bounded,
    plan_owned_client_cancel_bounded,
    sample_ps_rows_bounded,
)

ROOT = Path(__file__).resolve().parents[1]
ORACLE_0001_EVIDENCE_ROOT = ROOT / "oracle" / "0001" / "evidence"
DEFAULT_PROBE_EVIDENCE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T113500Z-0020-rev47-d9c-live-attribution-probe-design"
)
FROZEN_PROBE_CONTRACT_EVIDENCE = DEFAULT_PROBE_EVIDENCE
DEFAULT_CONTRACT_EVIDENCE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3"
)
DEFAULT_CONTRACT_PATH = DEFAULT_CONTRACT_EVIDENCE / "probe-contract.json"


def parse_probe_contract_bytes(raw: bytes) -> dict:
    """Parse contract mapping from exact bound bytes (fresh dict every call)."""
    try:
        data = json.loads(raw.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        raise ValueError(f"probe contract is not valid UTF-8 JSON: {exc}") from exc
    if not isinstance(data, dict):
        raise ValueError("probe contract root must be an object")
    return data


@dataclass(frozen=True)
class ResolvedProbeContract:
    """One filesystem read: path, raw bytes, and digest.

    Parsed mapping is never stored. ``data`` always derives a fresh dict from
    ``raw_bytes``, so mutating a previously returned mapping cannot retarget
    digest, validation, authorization, or argv binding.
    """

    path: Path
    raw_bytes: bytes
    sha256: str

    @property
    def data(self) -> dict:
        return parse_probe_contract_bytes(self.raw_bytes)


def resolve_probe_contract_source(
    path: Path,
    *,
    require_schema_version: int | None = 4,
) -> ResolvedProbeContract:
    """Read exactly one contract path once; digest and parse the same bytes."""
    from d9c_supervision_contract import (
        D9cSupervisionContractError,
        d9c_supervision_deadlines_from_probe_contract,
        validate_probe_contract_schema_aware,
    )

    resolved_path = path.resolve()
    raw = resolved_path.read_bytes()
    digest = hashlib.sha256(raw).hexdigest()
    data = parse_probe_contract_bytes(raw)
    if require_schema_version is not None:
        if data.get("schema_version") != require_schema_version:
            raise ValueError(
                "probe contract schema_version must be "
                f"{require_schema_version}, got {data.get('schema_version')!r}"
            )
    try:
        validate_probe_contract_schema_aware(data)
        d9c_supervision_deadlines_from_probe_contract(data)
    except (D9cSupervisionContractError, ValueError, TypeError) as exc:
        raise ValueError(f"invalid probe contract: {exc}") from exc
    return ResolvedProbeContract(
        path=resolved_path,
        raw_bytes=raw,
        sha256=digest,
    )


def assert_mapping_matches_resolved(
    resolved: ResolvedProbeContract,
    mapping: Mapping[str, object],
) -> dict:
    """Injected mapping must equal the bytes-derived mapping or fail closed."""
    bound = parse_probe_contract_bytes(resolved.raw_bytes)
    if dict(mapping) != bound:
        raise ValueError(
            "injected contract mapping does not match bound contract bytes"
        )
    return bound
SIDECAR_NAME = "attribution-probe-result.json"
DISCOVERY_TRACE_NAME = "bounded-discovery-trace.json"
PROCESS_SHAPE_NAME = "process-shape-snapshot.json"
STORE_HASH_RE = re.compile(r"^/nix/store/([0-9a-z]{32})-[^/]+\.drv$")
NIX_BASE32 = frozenset(NIX_BASE32_ALPHABET)
_SUPERVISOR_STOP_REASONS = frozenset({"timeout", "no-output", "log-cap", "process-cap"})
_ATTRIBUTION_STOP_OUTCOMES = {
    "attribution-unavailable": "probe-unavailable",
    "attribution-refused": "probe-refused",
    "attribution-error": "probe-error",
}
_ATTRIBUTION_STATE_RANK = {
    AttributionState.OK: 0,
    AttributionState.UNAVAILABLE: 1,
    AttributionState.ERROR: 2,
    AttributionState.REFUSED: 3,
}

HOLD_NO_LAUNCH = "HOLD_NO_LAUNCH"
HOLD_OUTPUT_PRESENT = "HOLD_OUTPUT_PRESENT"
HOLD_PREFLIGHT_INCONCLUSIVE = "HOLD_PREFLIGHT_INCONCLUSIVE"
HOLD_UNPINNED_DRV = "HOLD_UNPINNED_DRV"
HOLD_EXECUTION_REVIEW = "HOLD_EXECUTION_REVIEW"
OUTCOME_EXECUTION_PREFLIGHT_HOLD = "execution-preflight-hold"

# Exact queried-path invalid-store diagnostics accepted from supported Nix wordings.
_INVALID_STORE_PATH_PATTERNS = (
    re.compile(r"is not a valid store path", re.IGNORECASE),
    re.compile(r"is not valid(?:\s|$)", re.IGNORECASE),
)
# Single-pass equivalent of trying each member of _INVALID_STORE_PATH_PATTERNS
# in order: a match by either alternative proves the same invalid-store fact.
_INVALID_STORE_PATH_RE = re.compile(
    r"is not a valid store path|is not valid(?:\s|$)", re.IGNORECASE
)


class ProbePreflightHold(Exception):
    def __init__(self, outcome: str, detail: str = ""):
        super().__init__(detail or outcome)
        self.outcome = outcome
        self.detail = detail


@dataclass(frozen=True)
class BuilderWindowTelemetry:
    stimulus_window_observed: bool
    polls_while_client_alive: int
    polls_with_daemon_candidate: int
    polls_with_external_builder_pids: int
    attribution_worst_state: str
    same_drv_ambiguity: bool
    pid_reuse_detected: bool
    first_poll_elapsed_seconds: float | None
    client_exit_elapsed_seconds: float | None
    build_phase_seconds_expected: int
    first_poll_unavailable_race: bool = False


@dataclass(frozen=True)
class PreflightOutputAbsentResult:
    output_absent_proven: bool
    outcome: str | None
    out_path: str | None
    detail: str = ""


@dataclass(frozen=True)
class PreflightLaunchResult:
    launch_decision: str
    output_absent_proven: bool
    drv_path: str | None
    drv_token: str | None
    client_argv: list[str]
    detail: str = ""
    outcome: str | None = None
    launch_env: Mapping[str, str] = field(default_factory=dict)


@dataclass(frozen=True)
class ExecutionPreflightDeps:
    """Injectable fail-closed execution preflight checks."""

    check_resources: Callable[[], tuple[bool, str]]
    check_closed_closure: Callable[[str, object], tuple[bool, str]]
    check_sandbox_config: Callable[[], tuple[bool, str]]
    check_no_concurrent_heavy_job: Callable[[], tuple[bool, str]]
    check_stripped_env: Callable[[Mapping[str, str]], tuple[bool, str]]


def _default_fail_closed_check(*_args: object, **_kwargs: object) -> tuple[bool, str]:
    return False, "not verified without injectable preflight hook"


def default_execution_preflight_deps(
    *,
    launch_env: Mapping[str, str] | None = None,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> ExecutionPreflightDeps:
    from d9c_probe_execution_preflight import (
        build_default_execution_preflight_deps,
        sanitize_probe_launch_env,
    )

    return build_default_execution_preflight_deps(
        launch_env=(
            sanitize_probe_launch_env(None)
            if launch_env is None
            else dict(launch_env)
        ),
        preflight_deadline=preflight_deadline,
        monotonic_now=monotonic_now,
    )


SubprocessRunner = Callable[..., subprocess.CompletedProcess[str]]


class ProbeAttributionRecordingObserver:
    """Stateful bounded observer: cross-poll identity + probe telemetry for sidecar."""

    probe_success_guaranteed = False

    def __init__(
        self,
        drv_token: str,
        *,
        started_monotonic: float | None = None,
        supervision_deadlines: object,
        observer_session: object | None = None,
        monotonic_now: Callable[[], float] = time.monotonic,
    ) -> None:
        if supervision_deadlines is None:
            raise ValueError("supervision_deadlines is required")
        self.drv_token = drv_token
        self._monotonic_now = monotonic_now
        self._started = (
            started_monotonic if started_monotonic is not None else monotonic_now()
        )
        self._deadlines = supervision_deadlines
        if observer_session is not None:
            self._observer_session = observer_session
        else:
            from d9c_subprocess_budget import ObserverSession

            self._observer_session = ObserverSession.start(
                started_monotonic=self._started,
                monotonic_now=monotonic_now,
            )
        self._prior_identities: dict[int, object] = {}
        self.polls_while_client_alive = 0
        self.first_poll_elapsed_seconds: float | None = None
        self.first_poll_unavailable_race = False
        self.polls_with_daemon_candidate = 0
        self.polls_with_external_builder_pids = 0
        self.peak_nproc_client_pgid = 0
        self.peak_nproc_complete_tree = 0
        self.attribution_worst_state = "ok"
        self.same_drv_ambiguity = False
        self.pid_reuse_detected = False
        self.decoy_detected = False
        self.associated_daemon_pid: int | None = None
        self._worst_rank = -1
        self._last_discovery_trace: BoundedDiscoveryTrace | None = None
        self._last_rows: list[PsRow] = []
        self._last_cancel_plan: dict[str, object] | None = None
        self._last_budget_telemetry: Mapping[str, object] | None = None
        self._external_builder_pid_union: set[int] = set()
        self._external_builder_identity_priors: dict[int, object] = {}
        self._daemon_disappearance_plan_bound = False
        self._daemon_owned_tree_pid_union: set[int] = set()
        self._daemon_owned_tree_identity_priors: dict[int, object] = {}
        self._daemon_tree_plan_bound = False

    def _note_state(
        self,
        state: AttributionState,
        *,
        same_drv_ambiguity: bool = False,
        pid_reuse: bool = False,
        decoy: bool = False,
    ) -> None:
        rank = _ATTRIBUTION_STATE_RANK[state]
        if rank >= self._worst_rank:
            self._worst_rank = rank
            self.attribution_worst_state = state.value
        self.same_drv_ambiguity = self.same_drv_ambiguity or same_drv_ambiguity
        self.pid_reuse_detected = self.pid_reuse_detected or pid_reuse
        self.decoy_detected = self.decoy_detected or decoy

    @staticmethod
    def _external_builder_pids_outside_client_pgid(
        trace: BoundedDiscoveryTrace,
        client_pgid: int,
        rows: Sequence[PsRow],
        client_member_pids: set[int] | None = None,
    ) -> set[int]:
        # Callers that already hold the per-poll client-membership set pass it
        # in so the same O(N) set is not rebuilt twice per poll.
        members = (
            client_member_pids
            if client_member_pids is not None
            else {row.pid for row in rows if row.pgid == client_pgid}
        )
        return {
            pid
            for pid in trace.daemon_descendant_pids
            if pid not in members
        }

    def __call__(self, client_pid: int) -> object:
        from agent_supervisor import ProcessCapSample

        elapsed = self._monotonic_now() - self._started
        self.polls_while_client_alive += 1
        if self.first_poll_elapsed_seconds is None:
            self.first_poll_elapsed_seconds = elapsed

        priors = self._prior_identities if self._prior_identities else None
        from d9c_subprocess_budget import ObserverCommandBudget

        command_budget = ObserverCommandBudget.from_deadlines(
            self._deadlines,
            session=self._observer_session,
            monotonic_now=self._monotonic_now,
        )
        sample = sample_ps_rows_bounded(
            client_pid,
            drv_token=self.drv_token,
            prior_identities=priors,
            command_budget=command_budget,
            monotonic_now=self._monotonic_now,
        )
        self._last_budget_telemetry = sample.budget_telemetry
        self._last_discovery_trace = sample.discovery_trace
        self._last_rows = list(sample.rows)

        if (
            self.polls_while_client_alive == 1
            and sample.worst_state == AttributionState.UNAVAILABLE
        ):
            self.first_poll_unavailable_race = True

        # 171500Z: early polls often see a live client + nix-daemon before the
        # drv token appears in daemon args. Hard-stopping (or sticky-noting
        # UNAVAILABLE) on that specific note aborts/poisons the 45s stimulus
        # before any token window. Soft-continue without updating worst-state;
        # other UNAVAILABLE notes and REFUSED/ERROR remain fail-closed.
        if (
            sample.worst_state == AttributionState.UNAVAILABLE
            and sample.note == "no drv-token daemon candidate"
        ):
            return ProcessCapSample(count=max(1, len(sample.rows)))

        self._note_state(
            sample.worst_state,
            pid_reuse=sample.pid_reuse_detected,
        )

        if sample.worst_state != AttributionState.OK:
            return ProcessCapSample(
                count=max(1, len(sample.rows)),
                stop_reason=f"attribution-{sample.worst_state.value}",
            )

        self._prior_identities = dict(sample.identity_snapshots)
        obs = observe_nix_build_tree_bounded(
            client_pid,
            sample.rows,
            drv_token=self.drv_token,
        )
        self._note_state(
            obs.worst_state,
            same_drv_ambiguity=obs.same_drv_ambiguity,
            pid_reuse=obs.pid_reuse_detected,
            decoy=obs.decoy_detected,
        )

        self.peak_nproc_client_pgid = max(
            self.peak_nproc_client_pgid,
            obs.peak_nproc_client_pgid,
        )
        self.peak_nproc_complete_tree = max(
            self.peak_nproc_complete_tree,
            obs.peak_nproc_complete_tree,
        )

        if obs.associated_daemon_pid is not None or obs.observed_daemon_pids:
            self.polls_with_daemon_candidate += 1
            if obs.associated_daemon_pid is not None:
                self.associated_daemon_pid = obs.associated_daemon_pid

        # Single per-poll client-membership set shared by the builder-set
        # filter below and the daemon-tree union computation that follows.
        client_member_pids = {
            row.pid for row in sample.rows if row.pgid == obs.client_pgid
        }
        external_builders = self._external_builder_pids_outside_client_pgid(
            sample.discovery_trace,
            obs.client_pgid,
            sample.rows,
            client_member_pids,
        )
        if external_builders:
            self.polls_with_external_builder_pids += 1
        from d9c_daemon_disappearance import (
            BuilderIdentity,
            canonicalize_builder_comm,
        )

        for pid in external_builders:
            self._external_builder_pid_union.add(pid)
            if pid in self._external_builder_identity_priors:
                continue
            snap = sample.identity_snapshots.get(pid)
            if snap is None:
                continue
            self._external_builder_identity_priors[pid] = BuilderIdentity(
                pid=int(snap.pid),
                lstart=str(snap.lstart),
                uid=int(snap.uid),
                comm=canonicalize_builder_comm(str(snap.normalized_comm)),
            )

        from d9c_daemon_tree_disappearance import daemon_owned_process_tree_pid_set

        tree_pids = daemon_owned_process_tree_pid_set(
            associated_daemon_pid=obs.associated_daemon_pid,
            daemon_descendant_pids=sample.discovery_trace.daemon_descendant_pids,
            complete_tree_pids=sample.discovery_trace.complete_tree_pids,
            client_pgid_member_pids=client_member_pids,
            prior_tree_union=self._daemon_owned_tree_pid_union,
        )
        self._daemon_owned_tree_pid_union = set(tree_pids)
        for pid in tree_pids:
            if pid in self._daemon_owned_tree_identity_priors:
                continue
            snap = sample.identity_snapshots.get(pid)
            if snap is None:
                continue
            self._daemon_owned_tree_identity_priors[pid] = BuilderIdentity(
                pid=int(snap.pid),
                lstart=str(snap.lstart),
                uid=int(snap.uid),
                comm=canonicalize_builder_comm(str(snap.normalized_comm)),
            )
        self._daemon_tree_plan_bound = True

        cancel = plan_owned_client_cancel_bounded(
            client_pid,
            sample.rows,
            drv_token=self.drv_token,
        )
        self._daemon_disappearance_plan_bound = True
        # Proof-set external_pids := recorded identities ∪ observer history.
        # The union folds directly off the live key-view/set (no sorted-list
        # round-trips); each sorted view below is byte-identical to before.
        recorded_identity_pids = sorted(self._external_builder_identity_priors.keys())
        history_pids = sorted(self._external_builder_pid_union)
        proof_pids = sorted(
            self._external_builder_identity_priors.keys()
            | self._external_builder_pid_union
        )
        self._last_cancel_plan = {
            "client_pgid": cancel.client_pgid,
            "signal_pids": sorted(cancel.signal_pids),
            "external_pids": proof_pids,
            "external_pids_recorded_identities": recorded_identity_pids,
            "external_pids_last_poll": sorted(external_builders),
            "external_pids_observer_history_union": history_pids,
            "external_identity_priors": {
                str(pid): {
                    "pid": identity.pid,
                    "lstart": identity.lstart,
                    "uid": identity.uid,
                    "comm": identity.comm,
                }
                for pid, identity in self._external_builder_identity_priors.items()
            },
            "plan_bound": True,
            "token_matched_pids": sorted(cancel.token_matched_pids),
            "external_never_signaled": not bool(
                set(proof_pids) & cancel.signal_pids
            ),
            "refused": cancel.refused,
            "proof_required": (
                "Cancel plan must never intersect external_pids with signal_pids; "
                "live proof requires supervised teardown observation."
            ),
        }

        if obs.worst_state == AttributionState.OK:
            return ProcessCapSample(count=obs.peak_nproc_complete_tree)
        return ProcessCapSample(
            count=max(1, obs.peak_nproc_complete_tree),
            stop_reason=f"attribution-{obs.worst_state.value}",
        )

    def daemon_disappearance_binding(self) -> dict[str, object] | None:
        """Identity∪history proof set + priors for recorded builder-set prove."""
        if not self._daemon_disappearance_plan_bound:
            return None
        recorded_identity_pids = sorted(self._external_builder_identity_priors.keys())
        history_pids = sorted(self._external_builder_pid_union)
        proof_pids = sorted(
            self._external_builder_identity_priors.keys()
            | self._external_builder_pid_union
        )
        return {
            "plan_bound": True,
            "external_pids": proof_pids,
            "external_pids_recorded_identities": recorded_identity_pids,
            "external_pids_observer_history_union": history_pids,
            "external_identity_priors": {
                str(pid): {
                    "pid": identity.pid,
                    "lstart": identity.lstart,
                    "uid": identity.uid,
                    "comm": identity.comm,
                }
                for pid, identity in self._external_builder_identity_priors.items()
            },
        }

    def daemon_tree_disappearance_binding(self) -> dict[str, object] | None:
        """Full daemon-owned process-tree proof set + immutable first-seen priors.

        Distinct from daemon_disappearance_binding (builder-set). Includes
        associated daemon, descendants, and escaped/reparented history PIDs.
        """
        if not self._daemon_tree_plan_bound:
            return None
        return {
            "plan_bound": True,
            "tree_pids": sorted(self._daemon_owned_tree_pid_union),
            "tree_identity_priors": {
                str(pid): {
                    "pid": identity.pid,
                    "lstart": identity.lstart,
                    "uid": identity.uid,
                    "comm": identity.comm,
                }
                for pid, identity in self._daemon_owned_tree_identity_priors.items()
            },
        }

    def to_builder_window_telemetry(
        self,
        *,
        client_exit_elapsed_seconds: float | None,
        build_phase_seconds_expected: int,
    ) -> BuilderWindowTelemetry:
        worst = self.attribution_worst_state
        if self.polls_while_client_alive == 0:
            worst = AttributionState.UNAVAILABLE.value
        return BuilderWindowTelemetry(
            stimulus_window_observed=self.polls_while_client_alive > 0,
            polls_while_client_alive=self.polls_while_client_alive,
            polls_with_daemon_candidate=self.polls_with_daemon_candidate,
            polls_with_external_builder_pids=self.polls_with_external_builder_pids,
            attribution_worst_state=worst,
            same_drv_ambiguity=self.same_drv_ambiguity,
            pid_reuse_detected=self.pid_reuse_detected,
            first_poll_elapsed_seconds=self.first_poll_elapsed_seconds,
            client_exit_elapsed_seconds=client_exit_elapsed_seconds,
            build_phase_seconds_expected=build_phase_seconds_expected,
            first_poll_unavailable_race=self.first_poll_unavailable_race,
        )

    def discovery_trace_payload(self) -> dict[str, object]:
        trace = self._last_discovery_trace
        if trace is None:
            return {
                "schema_version": 1,
                "status": "unavailable",
                "reason": "no_discovery_trace_recorded",
                "polls_while_client_alive": self.polls_while_client_alive,
            }
        return {
            "schema_version": 1,
            "status": "ok",
            "step_1_command": trace.step_1_command,
            "nix_candidates": trace.nix_candidates,
            "step_2_client_pgid": trace.step_2_client_pgid,
            "step_3_command": trace.step_3_command,
            "step_4_nix_args_pids": trace.step_4_nix_args_pids,
            "step_5_topology_command": trace.step_5_topology_command,
            "associated_daemon_pid": trace.associated_daemon_pid,
            "daemon_descendant_pids": trace.daemon_descendant_pids,
            "complete_tree_pids": trace.complete_tree_pids,
            "polls_while_client_alive": self.polls_while_client_alive,
            "first_poll_unavailable_race": self.first_poll_unavailable_race,
            "observer_budget_telemetry": self._last_budget_telemetry,
        }

    def process_shape_payload(self) -> dict[str, object]:
        if not self._last_rows:
            return {
                "schema_version": 1,
                "status": "unavailable",
                "reason": "no_process_rows_recorded",
                "drv_token": self.drv_token,
                "polls_while_client_alive": self.polls_while_client_alive,
                "first_poll_unavailable_race": self.first_poll_unavailable_race,
                "cancel_plan": self._last_cancel_plan,
                "observer_budget_telemetry": self._last_budget_telemetry,
            }
        return {
            "schema_version": 1,
            "status": "ok",
            "drv_token": self.drv_token,
            "peak_nproc_client_pgid": self.peak_nproc_client_pgid,
            "peak_nproc_complete_tree": self.peak_nproc_complete_tree,
            "associated_daemon_pid": self.associated_daemon_pid,
            "process_rows": [
                {
                    "pid": row.pid,
                    "ppid": row.ppid,
                    "pgid": row.pgid,
                    "comm": row.comm,
                    "args": row.args,
                    "drv_token_present_in_argv": self.drv_token in row.args,
                }
                for row in self._last_rows
            ],
            "cancel_plan": self._last_cancel_plan,
            "observer_budget_telemetry": self._last_budget_telemetry,
        }


def load_probe_contract(path: Path | None = None, *, validate: bool = True) -> dict:
    """Load a probe contract path. Prefer resolve_probe_contract_source for V4 CLI."""
    contract_path = path or DEFAULT_CONTRACT_PATH
    data = json.loads(contract_path.read_text(encoding="utf-8"))
    if validate:
        from d9c_supervision_contract import (
            d9c_supervision_deadlines_from_probe_contract,
            validate_probe_contract_schema_aware,
        )

        validate_probe_contract_schema_aware(data)
        d9c_supervision_deadlines_from_probe_contract(data)
    return data


def _resolve_probe_contract(
    contract: Mapping[str, object] | ResolvedProbeContract | None,
    *,
    contract_path: Path | None = None,
) -> ResolvedProbeContract:
    """Resolve one exact contract source; injected mapping must match those bytes.

    Production default (contract is None, no path) is the exact V4 file.
    An explicit ``contract_path`` binds that file's bytes.
    A mapping without a path selects the schema-matching default file (V3 or V4)
    and still requires exact equality with those bound bytes.
    """
    from d9c_supervision_contract import (
        DEFAULT_PROBE_CONTRACT,
        V4_PROBE_CONTRACT,
        V5_PROBE_CONTRACT,
        V6_PROBE_CONTRACT,
    )

    if isinstance(contract, ResolvedProbeContract):
        return contract

    if contract_path is not None:
        resolved = resolve_probe_contract_source(
            contract_path, require_schema_version=None
        )
        if contract is not None:
            assert_mapping_matches_resolved(resolved, contract)
        return resolved

    if contract is None:
        return resolve_probe_contract_source(
            V4_PROBE_CONTRACT, require_schema_version=4
        )

    schema = dict(contract).get("schema_version")
    if schema == 6:
        path, required = V6_PROBE_CONTRACT, 6
    elif schema == 5:
        path, required = V5_PROBE_CONTRACT, 5
    elif schema == 4:
        path, required = V4_PROBE_CONTRACT, 4
    elif schema == 3:
        path, required = DEFAULT_PROBE_CONTRACT, 3
    else:
        raise ValueError(
            "unsupported or missing schema_version for contract resolve: "
            f"{schema!r}"
        )
    resolved = resolve_probe_contract_source(path, require_schema_version=required)
    assert_mapping_matches_resolved(resolved, contract)
    return resolved


def _resolve_probe_contract_path(
    contract: Mapping[str, object] | ResolvedProbeContract | None,
) -> Path:
    """Filesystem path whose bytes must match verify_execution_review contract_hash."""
    if isinstance(contract, ResolvedProbeContract):
        return contract.path
    return _resolve_probe_contract(contract).path


def probe_contract_hash(
    contract_path: Path | None = None,
    *,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
    raw_bytes: bytes | None = None,
) -> str:
    from d9c_probe_execution_preflight import _preflight_hold_if_expired

    if not isinstance(preflight_deadline, PreflightDeadline):
        raise TypeError("PreflightDeadline is required")
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="contract_hash", monotonic_now=monotonic_now
    )
    if hold is not None:
        raise ValueError(hold[1])
    if raw_bytes is not None:
        raw = raw_bytes
    else:
        path = contract_path or DEFAULT_CONTRACT_PATH
        raw = path.read_bytes()
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="contract_hash", monotonic_now=monotonic_now
    )
    if hold is not None:
        raise ValueError(hold[1])
    return hashlib.sha256(raw).hexdigest()


def _validate_store_hash(token: str) -> None:
    if len(token) != 32 or any(ch not in NIX_BASE32 for ch in token):
        raise ValueError(f"store hash is not valid Nix base32: {token!r}")


def parse_drv_token(drv_path: str) -> str:
    match = STORE_HASH_RE.match(drv_path.strip())
    if not match:
        raise ValueError(f"not a store drv path: {drv_path!r}")
    token = match.group(1)
    _validate_store_hash(token)
    return token


def resolve_pinned_client_argv(contract: Mapping[str, object]) -> list[str]:
    stim = contract["stimulus_derivation"]
    if not isinstance(stim, dict):
        raise ValueError("missing stimulus_derivation")
    drv_path = stim.get("pinned_drv_path")
    if not isinstance(drv_path, str) or not drv_path:
        raise ProbePreflightHold(HOLD_UNPINNED_DRV, "pinned_drv_path missing")
    path_token = parse_drv_token(drv_path)
    token = stim.get("pinned_drv_token")
    if not isinstance(token, str) or not token:
        token = path_token
    _validate_store_hash(token)
    if token != path_token:
        raise ValueError(
            f"pinned_drv_token {token!r} does not match drv path hash {path_token!r}"
        )
    argv = contract.get("client_argv_exact")
    if not isinstance(argv, list):
        raise ValueError("missing client_argv_exact")
    resolved: list[str] = []
    for part in argv:
        if not isinstance(part, str):
            raise ValueError("client_argv_exact entries must be strings")
        resolved.append(part.replace("@probe_drv_hash@", token))
    # Single-pass pinned-drv reference check (exact or `.drv^<output>` form).
    drv_prefix = f"{drv_path}^"
    for part in resolved:
        if part == drv_path or part.startswith(drv_prefix):
            break
    else:
        raise ValueError(
            "client_argv_exact must reference pinned drv path "
            "(bare .drv or .drv^<output>)"
        )
    _launch_argv_checks(contract, resolved)
    return resolved


def _run_checked(
    cmd: Sequence[str],
    *,
    preflight_deadline: "PreflightDeadline",
    launch_env: Mapping[str, str] | None = None,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> object:
    from d9c_subprocess_budget import PreflightDeadline, run_preflight_subprocess

    if not isinstance(preflight_deadline, PreflightDeadline):
        raise TypeError("PreflightDeadline is required")
    return run_preflight_subprocess(
        cmd,
        deadline=preflight_deadline,
        env=launch_env,
        monotonic_now=monotonic_now,
    )


def _path_info_proves_output_absent(out_path: str, proc: subprocess.CompletedProcess[str]) -> bool:
    if proc.returncode == 0 and (proc.stdout or "").strip():
        return False
    text = f"{proc.stdout or ''}\n{proc.stderr or ''}"
    if out_path not in text:
        return False
    return _INVALID_STORE_PATH_RE.search(text) is not None


def _verify_authorized_gate(
    evidence_dir: Path,
    gate: Mapping[str, object],
    *,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> tuple[bool, str]:
    from d9c_probe_execution_preflight import _preflight_hold_if_expired

    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="authorized_gate", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    marker_name = str(gate.get("marker_file", "AUTHORIZED"))
    companion_name = str(gate.get("companion_record", "authorized.json"))
    marker = evidence_dir / marker_name
    companion = evidence_dir / companion_name
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="authorized_gate", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    marker_is_file = marker.is_file()
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="authorized_gate", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    if not marker_is_file:
        return False, f"missing {marker_name}"
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="authorized_gate", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    companion_is_file = companion.is_file()
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="authorized_gate", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    if not companion_is_file:
        return False, f"missing {companion_name}"
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="authorized_gate", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    marker_body = marker.read_bytes()
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="authorized_gate", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    if marker_body != b"":
        return False, f"{marker_name} must be empty"
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="authorized_gate", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    companion_raw = companion.read_bytes()
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="authorized_gate", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    companion_body = companion_raw.strip()
    if companion_body not in (b"", b"{}"):
        return False, f"{companion_name} must be empty record"
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="authorized_gate", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    return True, ""


def _execution_review_path(evidence_dir: Path, contract: Mapping[str, object]) -> Path:
    gate = contract.get("execution_gate")
    if isinstance(gate, dict):
        name = gate.get("review_record")
        if isinstance(name, str) and name:
            return evidence_dir / name
    return evidence_dir / "execution-review.json"


def verify_execution_review(
    review: Mapping[str, object],
    contract: Mapping[str, object],
    *,
    drv_token: str,
    preflight_deadline: PreflightDeadline,
    contract_path: Path | None = None,
    resolved: ResolvedProbeContract | None = None,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> tuple[bool, str]:
    from d9c_probe_execution_preflight import _preflight_hold_if_expired

    if not isinstance(preflight_deadline, PreflightDeadline):
        raise TypeError("PreflightDeadline is required")
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="execution_review_verify", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    if review.get("schema_version") != 1:
        return False, "execution review schema_version must be 1"
    if review.get("probe_execution_permitted") is not True:
        return False, "probe_execution_permitted is not true"
    if review.get("pinned_drv_token") != drv_token:
        return False, "pinned_drv_token mismatch"
    if resolved is not None:
        try:
            bound = parse_probe_contract_bytes(resolved.raw_bytes)
        except ValueError as exc:
            return False, f"resolved contract bytes unreadable: {exc}"
        if dict(contract) != bound:
            return False, "contract mapping does not match resolved contract bytes"
        # Authorization and hash below use only the bytes-derived mapping.
        contract = bound
    # Schema-6 one-shot clearance: require live permission + exact one-attempt scope.
    if contract.get("schema_version") == 6:
        if review.get("live_probe_permitted") is not True:
            return False, "live_probe_permitted is not true"
        if review.get("one_attempt_only") is not True:
            return False, "one_attempt_only must be true"
        if review.get("attempt_budget") != 1:
            return False, "attempt_budget must be 1"
        if review.get("retry_permitted") is not False:
            return False, "retry_permitted must be false"
        if review.get("p0_03_status") != "open_outcome_based_until_capture":
            return False, "p0_03_status must remain open_outcome_based_until_capture"
        if review.get("d9c_impl_p1_06_status") != "open_outcome_based_until_capture":
            return (
                False,
                "d9c_impl_p1_06_status must remain open_outcome_based_until_capture",
            )
    gate = contract.get("execution_gate")
    if not isinstance(gate, dict):
        return False, "missing execution_gate in contract"
    expected_evidence = gate.get("required_execution_evidence_id")
    if (
        not isinstance(expected_evidence, str)
        or review.get("evidence_id") != expected_evidence
    ):
        return False, "execution evidence_id mismatch"
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="execution_review_verify", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    if resolved is not None:
        expected_hash = probe_contract_hash(
            resolved.path,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
            raw_bytes=resolved.raw_bytes,
        )
    else:
        expected_hash = probe_contract_hash(
            contract_path,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        )
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="execution_review_verify", monotonic_now=monotonic_now
    )
    if hold is not None:
        return hold
    if review.get("contract_hash") != expected_hash:
        return False, "contract_hash mismatch"
    allowed_commits = {
        str(contract.get("baseline_commit", "")),
        str(contract.get("implementation_commit", "")),
    }
    impl_baseline = gate.get("implementation_baseline_commit")
    if isinstance(impl_baseline, str):
        allowed_commits.add(impl_baseline)
        if review.get("baseline_commit") != impl_baseline:
            return False, "baseline_commit must match implementation_baseline_commit"
    integrated = gate.get("integrated_implementation_commit")
    if isinstance(integrated, str) and integrated:
        allowed_commits.add(integrated)
        if review.get("implementation_commit") != integrated:
            return False, "implementation_commit must match integrated_implementation_commit"
    integrated_preflight = gate.get("integrated_preflight_implementation_commit")
    if isinstance(integrated_preflight, str) and integrated_preflight:
        allowed_commits.add(integrated_preflight)
        if review.get("preflight_implementation_commit") != integrated_preflight:
            return (
                False,
                "preflight_implementation_commit must match "
                "integrated_preflight_implementation_commit",
            )
    review_commits = {
        str(review.get("baseline_commit", "")),
        str(review.get("implementation_commit", "")),
        str(review.get("preflight_implementation_commit", "")),
    }
    if not review_commits & allowed_commits - {""}:
        return False, "commit binding mismatch"
    for flag in (
        "rev47_build_permitted",
        "wire20_permitted",
        "retry_permitted",
        "push_permitted",
    ):
        if review.get(flag) is not False:
            return False, f"{flag} must be false"
    return True, ""


def load_execution_review(
    path: Path,
    *,
    preflight_deadline: PreflightDeadline,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> dict[str, object]:
    from d9c_probe_execution_preflight import _preflight_hold_if_expired

    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="execution_review", monotonic_now=monotonic_now
    )
    if hold is not None:
        raise ValueError(hold[1])
    review_is_file = path.is_file()
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="execution_review", monotonic_now=monotonic_now
    )
    if hold is not None:
        raise ValueError(hold[1])
    if not review_is_file:
        raise FileNotFoundError(f"missing execution review: {path}")
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="execution_review", monotonic_now=monotonic_now
    )
    if hold is not None:
        raise ValueError(hold[1])
    raw = path.read_text(encoding="utf-8")
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="execution_review", monotonic_now=monotonic_now
    )
    if hold is not None:
        raise ValueError(hold[1])
    data = json.loads(raw)
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="execution_review_parse", monotonic_now=monotonic_now
    )
    if hold is not None:
        raise ValueError(hold[1])
    if not isinstance(data, dict):
        raise ValueError("execution review must be a JSON object")
    hold = _preflight_hold_if_expired(
        preflight_deadline, stage="execution_review", monotonic_now=monotonic_now
    )
    if hold is not None:
        raise ValueError(hold[1])
    return data


def preflight_probe_output_absent(
    drv_path: str,
    *,
    preflight_deadline: PreflightDeadline,
    launch_env: Mapping[str, str] | None = None,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> PreflightOutputAbsentResult:
    """Fail-closed: prove probe drv output is not already in the local store."""
    from d9c_probe_execution_preflight import sanitize_probe_launch_env
    from d9c_subprocess_budget import PreflightDeadlineExceeded

    env = dict(launch_env if launch_env is not None else sanitize_probe_launch_env(None))
    try:
        outputs = _run_checked(
            ["nix-store", "-q", "--outputs", drv_path],
            launch_env=env,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        )
    except PreflightDeadlineExceeded as exc:
        return PreflightOutputAbsentResult(
            output_absent_proven=False,
            outcome=HOLD_PREFLIGHT_INCONCLUSIVE,
            out_path=None,
            detail=str(exc),
        )
    except (OSError, subprocess.SubprocessError) as exc:
        return PreflightOutputAbsentResult(
            output_absent_proven=False,
            outcome=HOLD_PREFLIGHT_INCONCLUSIVE,
            out_path=None,
            detail=f"nix-store outputs query failed: {exc}",
        )
    if outputs.returncode != 0:
        return PreflightOutputAbsentResult(
            output_absent_proven=False,
            outcome=HOLD_PREFLIGHT_INCONCLUSIVE,
            out_path=None,
            detail=(outputs.stderr or outputs.stdout or "nix-store outputs failed").strip(),
        )
    output_paths = (outputs.stdout or "").strip().split()
    if len(output_paths) != 1:
        return PreflightOutputAbsentResult(
            output_absent_proven=False,
            outcome=HOLD_PREFLIGHT_INCONCLUSIVE,
            out_path=None,
            detail=f"expected exactly one output path, got {len(output_paths)}",
        )
    out_path = output_paths[0]
    try:
        path_info = _run_checked(
            ["nix", "path-info", out_path],
            launch_env=env,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        )
    except PreflightDeadlineExceeded as exc:
        return PreflightOutputAbsentResult(
            output_absent_proven=False,
            outcome=HOLD_PREFLIGHT_INCONCLUSIVE,
            out_path=out_path,
            detail=str(exc),
        )
    except (OSError, subprocess.SubprocessError) as exc:
        return PreflightOutputAbsentResult(
            output_absent_proven=False,
            outcome=HOLD_PREFLIGHT_INCONCLUSIVE,
            out_path=out_path,
            detail=f"path-info failed: {exc}",
        )
    if path_info.returncode == 0 and (path_info.stdout or "").strip():
        return PreflightOutputAbsentResult(
            output_absent_proven=False,
            outcome=HOLD_OUTPUT_PRESENT,
            out_path=out_path,
            detail="output already present in store",
        )
    if _path_info_proves_output_absent(out_path, path_info):
        return PreflightOutputAbsentResult(
            output_absent_proven=True,
            outcome=None,
            out_path=out_path,
            detail="output absent",
        )
    detail = (path_info.stderr or path_info.stdout or "path-info inconclusive").strip()
    return PreflightOutputAbsentResult(
        output_absent_proven=False,
        outcome=HOLD_PREFLIGHT_INCONCLUSIVE,
        out_path=out_path,
        detail=detail,
    )


def _requires_pinned_sandbox_true_option(data: Mapping[str, object]) -> bool:
    """Schema-6 / Goal 0020 rule-14 captures must pin sandbox via argv."""
    schema = data.get("schema_version")
    if isinstance(schema, int) and schema >= 6:
        return True
    gate = data.get("authorized_gate")
    if isinstance(gate, dict) and gate.get("agents_rule_14_applies") is True:
        return True
    return False


def _fold_launch_argv_shape(client_argv: list[str]) -> dict[str, object]:
    """Single-pass fold of the standing Goal 0020 argv shape.

    One scan collects flag membership, adjacent ``--option`` triples, and the
    first ``--max-jobs``/``--cores`` value slots, replacing the former
    repeated ``in`` scans, ``list.index`` rescans, and sliding-window passes.
    """
    present: set[str] = set()
    substitute_false = False
    sandbox_true = False
    jobs_value: str | None = None
    jobs_seen = False
    cores_value: str | None = None
    cores_seen = False
    argc = len(client_argv)
    for index, token in enumerate(client_argv):
        present.add(token)
        if token == "--max-jobs" and not jobs_seen:
            jobs_seen = True
            jobs_value = client_argv[index + 1] if index + 1 < argc else None
        elif token == "--cores" and not cores_seen:
            cores_seen = True
            cores_value = client_argv[index + 1] if index + 1 < argc else None
        if index + 2 < argc and token == "--option":
            if client_argv[index + 1] == "substitute" and client_argv[index + 2] == "false":
                substitute_false = True
            if client_argv[index + 1] == "sandbox" and client_argv[index + 2] == "true":
                sandbox_true = True
    return {
        "present": present,
        "substitute_false": substitute_false,
        "sandbox_true": sandbox_true,
        "jobs_seen": jobs_seen,
        "jobs_value": jobs_value,
        "cores_seen": cores_seen,
        "cores_value": cores_value,
    }


def _launch_argv_checks(data: Mapping[str, object], client_argv: list[str]) -> None:
    shape = _fold_launch_argv_shape(client_argv)
    present = shape["present"]
    assert isinstance(present, set)
    if "--offline" not in present:
        raise ValueError("client argv must include --offline")
    if "--rebuild" in present:
        raise ValueError("client argv must not include --rebuild")
    if "--impure" in present:
        raise ValueError("client argv must not include --impure")
    if not shape["substitute_false"]:
        raise ValueError("client argv must include adjacent --option substitute false")
    if _requires_pinned_sandbox_true_option(data) and not shape["sandbox_true"]:
        raise ValueError(
            "client argv must include adjacent --option sandbox true "
            "(effective sandbox without host-wide nix config change)"
        )
    # Standing Goal 0020 shape for one-shot / rule-14 launches.
    if shape["jobs_seen"]:
        if shape["jobs_value"] != "1":
            raise ValueError("client argv --max-jobs must be 1")
    if shape["cores_seen"]:
        if shape["cores_value"] != "4":
            raise ValueError("client argv --cores must be 4")
    rev47 = data.get("explicitly_not")
    if isinstance(rev47, dict):
        forbidden = rev47.get("rev47_oracle_drv")
        if isinstance(forbidden, str) and forbidden in " ".join(client_argv):
            raise ValueError("client argv must not reference Rev47 oracle drv")
    caps = data.get("caps")
    if isinstance(caps, dict):
        wall = caps.get("wall_seconds")
        no_output = caps.get("no_output_seconds")
        if isinstance(wall, int) and wall > 14400:
            raise ValueError("caps.wall_seconds exceeds standing Goal 0020 wall 14400")
        if isinstance(no_output, int) and no_output > 3600:
            raise ValueError(
                "caps.no_output_seconds exceeds standing Goal 0020 silence 3600"
            )


def _assert_schema6_authorized_output_installable(client_argv: list[str]) -> None:
    """Schema-6 launch gate: require ``.drv^out`` before Popen.

    Kept out of generic ``resolve_pinned_client_argv`` / ``_launch_argv_checks`` so
    historical denied/consumed bare-``.drv`` contracts remain readable and
    verifiable; they still cannot become launchable once AUTHORIZED preflight
    reaches this boundary.
    """
    from d9c_one_shot_execution_clearance import (
        OneShotClearanceError,
        assert_client_argv_requests_derivation_outputs,
    )

    try:
        assert_client_argv_requests_derivation_outputs(client_argv)
    except OneShotClearanceError as exc:
        raise ValueError(str(exc)) from exc


def preflight_probe_launch(
    evidence_dir: Path,
    contract: Mapping[str, object] | ResolvedProbeContract | None = None,
    *,
    preflight_deadline: PreflightDeadline,
    launch_env: Mapping[str, str] | None = None,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> PreflightLaunchResult:
    """Empty AUTHORIZED + authorized.json + pinned drv + output-absent preflight."""
    from d9c_probe_execution_preflight import sanitize_probe_launch_env

    if not isinstance(preflight_deadline, PreflightDeadline):
        raise TypeError("PreflightDeadline is required")

    entry_monotonic = monotonic_now()
    if preflight_deadline.expired(entry_monotonic):
        return PreflightLaunchResult(
            launch_decision=HOLD_NO_LAUNCH,
            output_absent_proven=False,
            drv_path=None,
            drv_token=None,
            client_argv=[],
            detail="preflight deadline exceeded before launch preflight",
            outcome="preflight-hold",
        )

    env = dict(launch_env if launch_env is not None else sanitize_probe_launch_env(None))
    # Prefer an already-resolved object: never reread or reconstruct from a mapping.
    resolved = _resolve_probe_contract(contract)
    data = resolved.data
    gate = data.get("authorized_gate")
    if not isinstance(gate, dict):
        raise ValueError("missing authorized_gate")
    ok, detail = _verify_authorized_gate(
        evidence_dir,
        gate,
        preflight_deadline=preflight_deadline,
        monotonic_now=monotonic_now,
    )
    if not ok:
        return PreflightLaunchResult(
            launch_decision=HOLD_NO_LAUNCH,
            output_absent_proven=False,
            drv_path=None,
            drv_token=None,
            client_argv=[],
            detail=detail,
            outcome="preflight-hold",
        )

    stim = data.get("stimulus_derivation")
    if not isinstance(stim, dict):
        raise ValueError("missing stimulus_derivation")
    drv_path = stim.get("pinned_drv_path")
    if not isinstance(drv_path, str) or not drv_path:
        return PreflightLaunchResult(
            launch_decision=HOLD_UNPINNED_DRV,
            output_absent_proven=False,
            drv_path=None,
            drv_token=None,
            client_argv=[],
            detail="pinned_drv_path missing",
            outcome="preflight-hold",
        )
    drv_token = stim.get("pinned_drv_token")
    if not isinstance(drv_token, str) or not drv_token:
        drv_token = parse_drv_token(drv_path)
    else:
        _validate_store_hash(drv_token)
        if drv_token != parse_drv_token(drv_path):
            raise ValueError("pinned_drv_token mismatch")

    absent = preflight_probe_output_absent(
        drv_path,
        launch_env=env,
        preflight_deadline=preflight_deadline,
        monotonic_now=monotonic_now,
    )
    if not absent.output_absent_proven:
        outcome = "preflight-inconclusive-hold"
        if absent.outcome == HOLD_OUTPUT_PRESENT:
            outcome = "preflight-output-present-hold"
        return PreflightLaunchResult(
            launch_decision=absent.outcome or HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=False,
            drv_path=drv_path,
            drv_token=drv_token,
            client_argv=[],
            detail=absent.detail,
            outcome=outcome,
        )

    client_argv = resolve_pinned_client_argv(data)
    _launch_argv_checks(data, client_argv)

    # Schema-6 one-shot: after AUTHORIZED gate, refuse bare/wrong selectors
    # before LAUNCH_OK (and thus before Popen). Schema <6 historical contracts
    # remain resolvable with bare .drv for read-only verification.
    if data.get("schema_version") == 6:
        try:
            _assert_schema6_authorized_output_installable(client_argv)
        except ValueError as exc:
            return PreflightLaunchResult(
                launch_decision=HOLD_NO_LAUNCH,
                output_absent_proven=True,
                drv_path=drv_path,
                drv_token=drv_token,
                client_argv=[],
                detail=str(exc),
                outcome="preflight-hold",
            )

    if preflight_deadline.expired(monotonic_now()):
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=True,
            drv_path=drv_path,
            drv_token=drv_token,
            client_argv=[],
            detail="preflight deadline exceeded before LAUNCH_OK",
            outcome="preflight-hold",
        )

    return PreflightLaunchResult(
        launch_decision="LAUNCH_OK",
        output_absent_proven=True,
        drv_path=drv_path,
        drv_token=drv_token,
        client_argv=client_argv,
        detail="preflight passed",
        outcome=None,
    )


def preflight_probe_execution(
    evidence_dir: Path,
    contract: Mapping[str, object] | ResolvedProbeContract | None = None,
    *,
    contract_path: Path | None = None,
    env: Mapping[str, str] | None = None,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> PreflightLaunchResult:
    """Full execution preflight: launch checks + review + environment checks."""
    from d9c_probe_execution_preflight import (
        build_default_execution_preflight_deps,
        sanitize_probe_launch_env,
        verify_execution_preflight_contract,
    )
    from d9c_subprocess_budget import PreflightDeadline
    from d9c_supervision_contract import (
        D9cSupervisionContractError,
        d9c_supervision_deadlines_from_probe_contract,
        validate_probe_contract_schema_aware,
    )

    entry_monotonic = monotonic_now()
    try:
        resolved = _resolve_probe_contract(contract, contract_path=contract_path)
        data = resolved.data
        validate_probe_contract_schema_aware(data)
        deadlines = d9c_supervision_deadlines_from_probe_contract(data)
    except (D9cSupervisionContractError, ValueError, OSError, json.JSONDecodeError) as exc:
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=False,
            drv_path="",
            drv_token="",
            client_argv=[],
            detail=str(exc),
            outcome="preflight-hold",
        )
    preflight_deadline = PreflightDeadline.from_deadlines(
        deadlines,
        started_monotonic=entry_monotonic,
        monotonic_now=monotonic_now,
    )
    if env is None:
        launch_env = sanitize_probe_launch_env(None)
    else:
        launch_env = sanitize_probe_launch_env(env)
    hook_ok, hook_detail = verify_execution_preflight_contract(data)
    if not hook_ok:
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=False,
            drv_path="",
            drv_token="",
            client_argv=[],
            detail=hook_detail,
            outcome="preflight-hold",
        )
    if preflight_deadline.expired(monotonic_now()):
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=False,
            drv_path="",
            drv_token="",
            client_argv=[],
            detail="preflight deadline exceeded before launch preflight",
            outcome="preflight-hold",
        )
    launch = preflight_probe_launch(
        evidence_dir,
        resolved,
        launch_env=launch_env,
        preflight_deadline=preflight_deadline,
        monotonic_now=monotonic_now,
    )
    if launch.launch_decision != "LAUNCH_OK":
        return launch

    review_path = _execution_review_path(evidence_dir, data)
    try:
        review = load_execution_review(
            review_path,
            preflight_deadline=preflight_deadline,
            monotonic_now=monotonic_now,
        )
    except (OSError, json.JSONDecodeError, ValueError) as exc:
        return PreflightLaunchResult(
            launch_decision=HOLD_EXECUTION_REVIEW,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail=str(exc),
            outcome="preflight-hold",
        )
    ok, detail = verify_execution_review(
        review,
        data,
        drv_token=str(launch.drv_token),
        preflight_deadline=preflight_deadline,
        contract_path=resolved.path,
        resolved=resolved,
        monotonic_now=monotonic_now,
    )
    if not ok:
        return PreflightLaunchResult(
            launch_decision=HOLD_EXECUTION_REVIEW,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail=detail,
            outcome="preflight-hold",
        )

    deadlines = d9c_supervision_deadlines_from_probe_contract(data)

    deps = build_default_execution_preflight_deps(
        launch_env=launch_env,
        client_argv=list(launch.client_argv),
        require_sandbox_true_option=_requires_pinned_sandbox_true_option(data),
        preflight_deadline=preflight_deadline,
        monotonic_now=monotonic_now,
    )

    passed, reason = deps.check_resources()
    if preflight_deadline.expired(monotonic_now()):
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail="preflight deadline exceeded after check_resources",
            outcome=OUTCOME_EXECUTION_PREFLIGHT_HOLD,
            launch_env=launch_env,
        )
    if not passed:
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail=f"resources: {reason}",
            outcome=OUTCOME_EXECUTION_PREFLIGHT_HOLD,
            launch_env=launch_env,
        )

    passed, reason = deps.check_closed_closure(str(launch.drv_path), None)
    if preflight_deadline.expired(monotonic_now()):
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail="preflight deadline exceeded after check_closed_closure",
            outcome=OUTCOME_EXECUTION_PREFLIGHT_HOLD,
            launch_env=launch_env,
        )
    if not passed:
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail=f"closed_closure: {reason}",
            outcome=OUTCOME_EXECUTION_PREFLIGHT_HOLD,
            launch_env=launch_env,
        )

    passed, reason = deps.check_sandbox_config()
    if preflight_deadline.expired(monotonic_now()):
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail="preflight deadline exceeded after check_sandbox_config",
            outcome=OUTCOME_EXECUTION_PREFLIGHT_HOLD,
            launch_env=launch_env,
        )
    if not passed:
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail=f"sandbox_config: {reason}",
            outcome=OUTCOME_EXECUTION_PREFLIGHT_HOLD,
            launch_env=launch_env,
        )

    passed, reason = deps.check_no_concurrent_heavy_job()
    if preflight_deadline.expired(monotonic_now()):
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail="preflight deadline exceeded after check_no_concurrent_heavy_job",
            outcome=OUTCOME_EXECUTION_PREFLIGHT_HOLD,
            launch_env=launch_env,
        )
    if not passed:
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail=f"no_concurrent_heavy_job: {reason}",
            outcome=OUTCOME_EXECUTION_PREFLIGHT_HOLD,
            launch_env=launch_env,
        )

    passed, reason = deps.check_stripped_env(launch_env)
    if preflight_deadline.expired(monotonic_now()):
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail="preflight deadline exceeded after check_stripped_env",
            outcome=OUTCOME_EXECUTION_PREFLIGHT_HOLD,
            launch_env=launch_env,
        )
    if not passed:
        return PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=launch.output_absent_proven,
            drv_path=launch.drv_path,
            drv_token=launch.drv_token,
            client_argv=[],
            detail=f"stripped_env: {reason}",
            outcome=OUTCOME_EXECUTION_PREFLIGHT_HOLD,
            launch_env=launch_env,
        )

    return PreflightLaunchResult(
        launch_decision="LAUNCH_OK",
        output_absent_proven=launch.output_absent_proven,
        drv_path=launch.drv_path,
        drv_token=launch.drv_token,
        client_argv=launch.client_argv,
        detail=launch.detail,
        outcome=launch.outcome,
        launch_env=launch_env,
    )


def classify_builder_window(
    telemetry: BuilderWindowTelemetry,
) -> tuple[str, str]:
    """Return (builder_window_classification, classification_reason)."""
    if telemetry.first_poll_unavailable_race and telemetry.polls_while_client_alive == 1:
        return (
            "no_builder_window",
            "first_poll_unavailable_race",
        )
    if telemetry.polls_while_client_alive <= 0:
        return (
            "no_builder_window",
            "zero_polls_while_alive",
        )
    if (
        telemetry.first_poll_elapsed_seconds is not None
        and telemetry.client_exit_elapsed_seconds is not None
        and telemetry.client_exit_elapsed_seconds < telemetry.first_poll_elapsed_seconds
    ):
        return (
            "no_builder_window",
            "client_exited_before_first_poll",
        )
    if not telemetry.stimulus_window_observed:
        return (
            "no_builder_window",
            "stimulus_window_not_observed",
        )
    if (
        telemetry.polls_with_daemon_candidate == 0
        or telemetry.attribution_worst_state != "ok"
        or telemetry.same_drv_ambiguity
        or telemetry.pid_reuse_detected
    ):
        reason = "zero_daemon_candidates_while_alive"
        if telemetry.attribution_worst_state != "ok":
            reason = f"attribution_{telemetry.attribution_worst_state}_while_alive"
        elif telemetry.same_drv_ambiguity:
            reason = "same_drv_ambiguity_while_alive"
        elif telemetry.pid_reuse_detected:
            reason = "pid_reuse_while_alive"
        return ("token_association_failure", reason)
    return ("ok", "stimulus_window_and_daemon_candidate_ok")


def _supervision_cleanup_complete(supervisor_result: object | None) -> bool:
    if supervisor_result is None:
        return False
    if getattr(supervisor_result, "client_cleanup", None) is not True:
        return False
    telemetry = getattr(supervisor_result, "cleanup_telemetry", None)
    if not isinstance(telemetry, dict):
        return False
    if telemetry.get("wait_count") != 1:
        return False
    if telemetry.get("anchor_registered") is not True:
        return False
    if telemetry.get("anchor_closed") is not True:
        return False
    if telemetry.get("owned_process_group_gone") is not True:
        return False
    if telemetry.get("group_probe_status") != "gone":
        return False
    return True


def _supervisor_cleanup_telemetry_incomplete(supervisor_result: object | None) -> bool:
    if supervisor_result is None:
        return True
    telemetry = getattr(supervisor_result, "cleanup_telemetry", None)
    if not isinstance(telemetry, dict):
        return True
    required = (
        "wait_count",
        "anchor_registered",
        "anchor_closed",
        "owned_process_group_gone",
        "group_probe_status",
        "child_pid",
        "owned_pgid",
        "cleanup_invoked",
    )
    if any(field not in telemetry for field in required):
        return True
    if telemetry.get("wait_count") != 1:
        return True
    if telemetry.get("anchor_registered") is not True:
        return True
    if telemetry.get("anchor_closed") is not True:
        return True
    if telemetry.get("owned_process_group_gone") is not True:
        return True
    if telemetry.get("group_probe_status") != "gone":
        return True
    if telemetry.get("cleanup_invoked") is not True:
        return True
    return False


def _injected_supervisor_incomplete(supervisor_result: object | None) -> bool:
    """Refuse only when cleanup telemetry is explicitly present and incomplete.

    Stubs without a cleanup_telemetry attribute (legacy stop-reason fixtures) are
    not treated as injected incomplete telemetry. Explicit None / wrong-type /
    partial / false-field telemetry on a real supervisor payload still refuses.
    """
    if supervisor_result is None:
        return False
    if not hasattr(supervisor_result, "cleanup_telemetry"):
        return False
    return _supervisor_cleanup_telemetry_incomplete(supervisor_result)


def derive_probe_outcome(
    *,
    preflight: PreflightLaunchResult,
    telemetry: BuilderWindowTelemetry,
    builder_classification: str,
    supervisor_result: object | None = None,
    stop_reason: str | None = None,
    associated_daemon_pid: int | None = None,
) -> str:
    if preflight.outcome:
        return preflight.outcome
    if _injected_supervisor_incomplete(supervisor_result):
        return "probe-refused"
    if stop_reason in _SUPERVISOR_STOP_REASONS:
        return "supervisor-stop"
    if stop_reason in _ATTRIBUTION_STOP_OUTCOMES:
        return _ATTRIBUTION_STOP_OUTCOMES[stop_reason]
    exit_code = getattr(supervisor_result, "exit_code", None)
    if exit_code not in (None, 0):
        return "builder-failure"
    if builder_classification == "no_builder_window":
        return "no-builder-window"
    if builder_classification == "token_association_failure":
        return "token-association-failure"
    if telemetry.same_drv_ambiguity or telemetry.pid_reuse_detected:
        return "probe-refused"
    if telemetry.attribution_worst_state == "error":
        return "probe-error"
    if telemetry.attribution_worst_state == "refused":
        return "probe-refused"
    if telemetry.attribution_worst_state == "unavailable":
        return "probe-unavailable"
    if (
        builder_classification == "ok"
        and preflight.output_absent_proven
        and associated_daemon_pid is not None
        and _supervision_cleanup_complete(supervisor_result)
    ):
        return "probe-success"
    if builder_classification == "ok":
        return "token-association-failure"
    return "probe-unavailable"


def build_attribution_probe_sidecar(
    contract: Mapping[str, object],
    *,
    preflight: PreflightLaunchResult,
    supervisor_result: object | None = None,
    telemetry: BuilderWindowTelemetry | None = None,
    peak_nproc_client_pgid: int = 0,
    peak_nproc_complete_tree: int = 0,
    associated_daemon_pid: int | None = None,
    decoy_detected: bool = False,
    same_drv_ambiguity: bool = False,
    pid_reuse_detected: bool = False,
    client_cleanup: bool | None = None,
    stop_reason: str | None = None,
    outcome: str | None = None,
    first_poll_unavailable_race: bool = False,
    external_signal_safety_verified: bool | None = None,
    cancel_plan: Mapping[str, object] | None = None,
) -> dict[str, object]:
    required = contract.get("required_sidecar_fields")
    if not isinstance(required, list):
        raise ValueError("missing required_sidecar_fields")

    stim = contract.get("stimulus_derivation")
    build_phase = 45
    if isinstance(stim, dict):
        build_phase = int(stim.get("build_phase_seconds", 45))

    tel = telemetry or BuilderWindowTelemetry(
        stimulus_window_observed=False,
        polls_while_client_alive=0,
        polls_with_daemon_candidate=0,
        polls_with_external_builder_pids=0,
        attribution_worst_state="unavailable",
        same_drv_ambiguity=same_drv_ambiguity,
        pid_reuse_detected=pid_reuse_detected,
        first_poll_elapsed_seconds=None,
        client_exit_elapsed_seconds=None,
        build_phase_seconds_expected=build_phase,
        first_poll_unavailable_race=first_poll_unavailable_race,
    )
    classification, reason = classify_builder_window(tel)
    resolved_outcome = outcome or derive_probe_outcome(
        preflight=preflight,
        telemetry=tel,
        builder_classification=classification,
        supervisor_result=supervisor_result,
        stop_reason=stop_reason,
        associated_daemon_pid=associated_daemon_pid,
    )

    if client_cleanup is None and supervisor_result is not None:
        client_cleanup = getattr(supervisor_result, "client_cleanup", None)
    if client_cleanup is not True and resolved_outcome == "probe-success":
        resolved_outcome = "supervisor-stop"
    if external_signal_safety_verified is None and supervisor_result is not None:
        telemetry = getattr(supervisor_result, "cleanup_telemetry", None)
        if isinstance(telemetry, dict):
            external_signal_safety_verified = telemetry.get("external_signal_safety_verified")

    payload: dict[str, object] = {
        "peak_nproc_client_pgid": peak_nproc_client_pgid,
        "peak_nproc_complete_tree": peak_nproc_complete_tree,
        "attribution_worst_state": tel.attribution_worst_state,
        "associated_daemon_pid": associated_daemon_pid,
        "decoy_detected": decoy_detected,
        "same_drv_ambiguity": tel.same_drv_ambiguity,
        "pid_reuse_detected": tel.pid_reuse_detected,
        "client_cleanup": client_cleanup,
        "stop_reason": stop_reason,
        "probe_drv_path": preflight.drv_path,
        "drv_token": preflight.drv_token,
        "outcome": resolved_outcome,
        "stimulus_window_observed": tel.stimulus_window_observed,
        "polls_while_client_alive": tel.polls_while_client_alive,
        "polls_with_daemon_candidate": tel.polls_with_daemon_candidate,
        "polls_with_external_builder_pids": tel.polls_with_external_builder_pids,
        "builder_window_classification": classification,
        "classification_reason": reason,
        "first_poll_elapsed_seconds": tel.first_poll_elapsed_seconds,
        "client_exit_elapsed_seconds": tel.client_exit_elapsed_seconds,
        "build_phase_seconds_expected": tel.build_phase_seconds_expected,
        "output_absent_proven": preflight.output_absent_proven,
        "first_poll_unavailable_race": tel.first_poll_unavailable_race,
        "probe_success_guaranteed": False,
        "external_signal_safety_verified": external_signal_safety_verified,
        "cancel_plan": cancel_plan,
    }
    if supervisor_result is not None:
        payload["supervisor_exit_code"] = getattr(supervisor_result, "exit_code", None)
        payload["supervisor_stop_reason"] = getattr(supervisor_result, "stop_reason", None)

    missing = [field for field in required if field not in payload]
    if missing:
        raise ValueError(f"missing sidecar fields: {missing}")
    return payload


def write_attribution_probe_result(path: Path, payload: Mapping[str, object]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(dict(payload), indent=2, sort_keys=True) + "\n", encoding="utf-8")


def write_probe_artifacts(
    evidence_dir: Path,
    recorder: ProbeAttributionRecordingObserver | None = None,
) -> None:
    if recorder is None:
        from d9c_supervision_contract import (
            V4_PROBE_CONTRACT,
            d9c_supervision_deadlines_from_probe_contract,
        )

        deadlines = d9c_supervision_deadlines_from_probe_contract(
            resolve_probe_contract_source(
                V4_PROBE_CONTRACT, require_schema_version=4
            ).data
        )
        observer = ProbeAttributionRecordingObserver(
            "",
            supervision_deadlines=deadlines,
        )
    else:
        observer = recorder
    write_attribution_probe_result(
        evidence_dir / DISCOVERY_TRACE_NAME,
        observer.discovery_trace_payload(),
    )
    write_attribution_probe_result(
        evidence_dir / PROCESS_SHAPE_NAME,
        observer.process_shape_payload(),
    )


def run_supervised_attribution_probe(
    evidence_dir: Path,
    *,
    contract: Mapping[str, object] | ResolvedProbeContract | None = None,
    cwd: Path | None = None,
    env: Mapping[str, str] | None = None,
    stdout_path: Path | None = None,
    stderr_path: Path | None = None,
    sidecar_path: Path | None = None,
    supervise: Callable[..., object] | None = None,
    recording_observer: ProbeAttributionRecordingObserver | None = None,
) -> dict[str, object]:
    """Run bounded supervised probe when execution preflight passes."""
    from d9c_supervision_contract import D9cSupervisionContractError

    try:
        resolved = _resolve_probe_contract(contract)
        data = resolved.data
    except (D9cSupervisionContractError, ValueError, OSError, json.JSONDecodeError) as exc:
        sidecar = sidecar_path or (evidence_dir / SIDECAR_NAME)
        hold = PreflightLaunchResult(
            launch_decision=HOLD_PREFLIGHT_INCONCLUSIVE,
            output_absent_proven=False,
            drv_path="",
            drv_token="",
            client_argv=[],
            detail=str(exc),
            outcome="preflight-hold",
        )
        write_attribution_probe_result(
            sidecar,
            {
                "schema_version": 1,
                "outcome": hold.outcome or "preflight-hold",
                "stop_reason": hold.launch_decision,
                "preflight_hold_detail": hold.detail,
            },
        )
        write_probe_artifacts(evidence_dir)
        raise ProbePreflightHold(hold.launch_decision, hold.detail)

    preflight = preflight_probe_execution(
        evidence_dir,
        resolved,
        env=env,
    )
    sidecar = sidecar_path or (evidence_dir / SIDECAR_NAME)

    if preflight.launch_decision != "LAUNCH_OK":
        payload = build_attribution_probe_sidecar(
            data,
            preflight=preflight,
            outcome=preflight.outcome or "preflight-hold",
            stop_reason=preflight.launch_decision,
        )
        write_attribution_probe_result(sidecar, payload)
        write_probe_artifacts(evidence_dir)
        raise ProbePreflightHold(preflight.launch_decision, preflight.detail)

    # Last schema-6 gate immediately before supervised Popen: authorized active
    # contracts must request .drv^out; never relaunch bare historical installables.
    if data.get("schema_version") == 6:
        try:
            _assert_schema6_authorized_output_installable(list(preflight.client_argv))
        except ValueError as exc:
            hold = PreflightLaunchResult(
                launch_decision=HOLD_NO_LAUNCH,
                output_absent_proven=preflight.output_absent_proven,
                drv_path=preflight.drv_path,
                drv_token=preflight.drv_token,
                client_argv=[],
                detail=str(exc),
                outcome="preflight-hold",
            )
            payload = build_attribution_probe_sidecar(
                data,
                preflight=hold,
                outcome=hold.outcome or "preflight-hold",
                stop_reason=hold.launch_decision,
            )
            write_attribution_probe_result(sidecar, payload)
            write_probe_artifacts(evidence_dir)
            raise ProbePreflightHold(hold.launch_decision, hold.detail)

    import sys

    scripts_dir = Path(__file__).resolve().parent
    if str(scripts_dir) not in sys.path:
        sys.path.insert(0, str(scripts_dir))
    from d9c_subprocess_budget import ObserverSession
    from d9c_supervision_contract import (
        d9c_supervision_deadlines_from_probe_contract,
        run_supervised_d9c_check,
    )

    caps = data.get("caps")
    if not isinstance(caps, dict):
        raise ValueError("missing caps")
    deadlines = d9c_supervision_deadlines_from_probe_contract(data)
    work = cwd or evidence_dir
    out = stdout_path or (evidence_dir / "probe.stdout")
    err = stderr_path or (evidence_dir / "probe.stderr")
    supervise_fn = supervise or run_supervised_d9c_check
    observer_session = ObserverSession.start()
    recorder = recording_observer or ProbeAttributionRecordingObserver(
        str(preflight.drv_token),
        supervision_deadlines=deadlines,
        observer_session=observer_session,
        started_monotonic=observer_session.launch_started_monotonic,
    )
    result = supervise_fn(
        preflight.client_argv,
        work,
        dict(preflight.launch_env),
        out,
        err,
        no_output_seconds=int(caps["no_output_seconds"]),
        wall_seconds=int(caps["wall_seconds"]),
        max_processes=int(caps.get("max_processes", 8)),
        max_log_bytes=int(caps.get("max_log_bytes", 64 * 1024 * 1024)),
        poll_seconds=float(caps.get("poll_seconds", 0.2)),
        drv_token=str(preflight.drv_token),
        process_cap_observer=recorder,
        observer_session=observer_session,
        probe_contract=data,
    )
    build_phase = 45
    stim = data.get("stimulus_derivation")
    if isinstance(stim, dict):
        build_phase = int(stim.get("build_phase_seconds", 45))
    telemetry = recorder.to_builder_window_telemetry(
        client_exit_elapsed_seconds=getattr(result, "wall_seconds", None),
        build_phase_seconds_expected=build_phase,
    )
    classification, _ = classify_builder_window(telemetry)
    resolved_outcome = derive_probe_outcome(
        preflight=preflight,
        telemetry=telemetry,
        builder_classification=classification,
        supervisor_result=result,
        stop_reason=getattr(result, "stop_reason", None),
        associated_daemon_pid=recorder.associated_daemon_pid,
    )
    cancel_plan = recorder._last_cancel_plan
    cleanup_telemetry = getattr(result, "cleanup_telemetry", None)
    external_verified = None
    if isinstance(cleanup_telemetry, dict):
        external_verified = cleanup_telemetry.get("external_signal_safety_verified")
    payload = build_attribution_probe_sidecar(
        data,
        preflight=preflight,
        supervisor_result=result,
        telemetry=telemetry,
        peak_nproc_client_pgid=recorder.peak_nproc_client_pgid,
        peak_nproc_complete_tree=recorder.peak_nproc_complete_tree,
        associated_daemon_pid=recorder.associated_daemon_pid,
        decoy_detected=recorder.decoy_detected,
        same_drv_ambiguity=recorder.same_drv_ambiguity,
        pid_reuse_detected=recorder.pid_reuse_detected,
        client_cleanup=getattr(result, "client_cleanup", None),
        outcome=resolved_outcome,
        stop_reason=getattr(result, "stop_reason", None),
        first_poll_unavailable_race=recorder.first_poll_unavailable_race,
        external_signal_safety_verified=external_verified,
        cancel_plan=cancel_plan,
    )
    write_attribution_probe_result(sidecar, payload)
    write_probe_artifacts(evidence_dir, recorder)
    return payload


def validate_probe_evidence_directory(
    evidence_dir: Path,
    contract: Mapping[str, object],
) -> tuple[bool, str]:
    gate = contract.get("execution_gate")
    if not isinstance(gate, dict):
        return False, "missing execution_gate in contract"
    expected_id = gate.get("required_execution_evidence_id")
    if not isinstance(expected_id, str) or not expected_id:
        return False, "missing required_execution_evidence_id in contract"
    if not evidence_dir.exists():
        return False, f"evidence directory does not exist: {evidence_dir}"
    if not evidence_dir.is_dir():
        return False, f"evidence path is not a directory: {evidence_dir}"

    root = ORACLE_0001_EVIDENCE_ROOT.resolve()
    try:
        resolved = evidence_dir.resolve(strict=True)
    except OSError:
        return False, f"evidence directory does not exist: {evidence_dir}"

    if resolved == root:
        return False, "evidence root directory is not a valid probe evidence target"

    try:
        real = resolved.resolve()
        root_real = root.resolve()
    except OSError as exc:
        return False, f"evidence path resolution failed: {exc}"

    try:
        relative = real.relative_to(root_real)
    except ValueError:
        return False, "evidence directory must be under oracle/0001/evidence"

    if len(relative.parts) != 1:
        return False, "evidence directory must be a direct child of oracle/0001/evidence"

    if relative.parts[0] != expected_id:
        return False, "evidence directory basename must match required_execution_evidence_id"

    return True, ""


def run_probe_cli(argv: Sequence[str] | None = None) -> int:
    """CLI entry: supervised probe with all gates; never creates permission files."""
    from d9c_supervision_contract import V4_PROBE_CONTRACT, V6_PROBE_CONTRACT

    parser = argparse.ArgumentParser(
        prog="d9c_live_attribution_probe.py",
        allow_abbrev=False,
        description=(
            "Run bounded supervised D9c attribution probe. Requires an existing "
            "evidence directory with AUTHORIZED, authorized.json, and bound "
            "execution-review.json. Never creates permission files. "
            "Default contract is schema v4; pass --contract-path for v5/v6."
        ),
    )
    parser.add_argument(
        "--evidence-dir",
        type=Path,
        required=True,
        help="Existing oracle/0001/evidence child directory (required).",
    )
    parser.add_argument(
        "--contract-path",
        type=Path,
        default=None,
        help=(
            "Exact probe-contract.json path. Default: schema v4 contract, or the "
            "evidence directory's probe-contract.json when present for schema 6."
        ),
    )
    args = parser.parse_args(list(argv) if argv is not None else None)
    contract_path = args.contract_path
    if contract_path is None:
        local = args.evidence_dir / "probe-contract.json"
        if local.is_file():
            contract_path = local
        else:
            contract_path = V4_PROBE_CONTRACT
    try:
        resolved = resolve_probe_contract_source(
            contract_path,
            require_schema_version=None,
        )
    except (ValueError, OSError, json.JSONDecodeError) as exc:
        parser.error(f"probe contract required: {exc}")
    schema = resolved.data.get("schema_version")
    if schema not in (3, 4, 5, 6):
        parser.error(f"unsupported probe contract schema_version: {schema!r}")
    if schema == 6 and resolved.path.resolve() != V6_PROBE_CONTRACT.resolve():
        # Allow the evidence-local schema-6 contract only when it is the bound V6 path.
        if resolved.path.resolve() != (args.evidence_dir / "probe-contract.json").resolve():
            parser.error("schema-6 contract path must be the bound one-shot clearance contract")
        try:
            from d9c_supervision_contract import validate_d9c_v6_supervision_enforcement

            validate_d9c_v6_supervision_enforcement(resolved.data)
        except Exception as exc:  # noqa: BLE001 - surface as CLI error
            parser.error(f"schema-6 contract invalid: {exc}")
    ok, detail = validate_probe_evidence_directory(args.evidence_dir, resolved.data)
    if not ok:
        parser.error(detail)
    evidence = args.evidence_dir.resolve()
    try:
        run_supervised_attribution_probe(evidence, contract=resolved)
    except ProbePreflightHold as exc:
        print(f"preflight hold: {exc.outcome}: {exc}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    raise SystemExit(run_probe_cli())
