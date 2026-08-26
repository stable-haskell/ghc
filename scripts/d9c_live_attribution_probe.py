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
DEFAULT_CONTRACT_PATH = DEFAULT_PROBE_EVIDENCE / "probe-contract.json"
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
    runner: SubprocessRunner = subprocess.run,
    launch_env: Mapping[str, str] | None = None,
) -> ExecutionPreflightDeps:
    from d9c_probe_execution_preflight import (
        build_default_execution_preflight_deps,
        sanitize_probe_launch_env,
    )

    return build_default_execution_preflight_deps(
        runner=runner,
        launch_env=(
            sanitize_probe_launch_env(None)
            if launch_env is None
            else dict(launch_env)
        ),
    )


SubprocessRunner = Callable[..., subprocess.CompletedProcess[str]]


class ProbeAttributionRecordingObserver:
    """Stateful bounded observer: cross-poll identity + probe telemetry for sidecar."""

    probe_success_guaranteed = False

    def __init__(self, drv_token: str, *, started_monotonic: float | None = None) -> None:
        self.drv_token = drv_token
        self._started = started_monotonic if started_monotonic is not None else time.monotonic()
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
    ) -> set[int]:
        client_member_pids = {row.pid for row in rows if row.pgid == client_pgid}
        return {
            pid
            for pid in trace.daemon_descendant_pids
            if pid not in client_member_pids
        }

    def __call__(self, client_pid: int) -> object:
        from agent_supervisor import ProcessCapSample

        elapsed = time.monotonic() - self._started
        self.polls_while_client_alive += 1
        if self.first_poll_elapsed_seconds is None:
            self.first_poll_elapsed_seconds = elapsed

        priors = self._prior_identities if self._prior_identities else None
        sample = sample_ps_rows_bounded(
            client_pid,
            drv_token=self.drv_token,
            prior_identities=priors,
        )
        self._last_discovery_trace = sample.discovery_trace
        self._last_rows = list(sample.rows)

        if (
            self.polls_while_client_alive == 1
            and sample.worst_state == AttributionState.UNAVAILABLE
        ):
            self.first_poll_unavailable_race = True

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

        external_builders = self._external_builder_pids_outside_client_pgid(
            sample.discovery_trace,
            obs.client_pgid,
            sample.rows,
        )
        if external_builders:
            self.polls_with_external_builder_pids += 1

        cancel = plan_owned_client_cancel_bounded(
            client_pid,
            sample.rows,
            drv_token=self.drv_token,
        )
        self._last_cancel_plan = {
            "client_pgid": cancel.client_pgid,
            "signal_pids": sorted(cancel.signal_pids),
            "external_pids": sorted(cancel.external_pids),
            "token_matched_pids": sorted(cancel.token_matched_pids),
            "external_never_signaled": not bool(
                cancel.external_pids & cancel.signal_pids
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
        }


def load_probe_contract(path: Path | None = None) -> dict:
    contract_path = path or DEFAULT_CONTRACT_PATH
    return json.loads(contract_path.read_text(encoding="utf-8"))


def probe_contract_hash(contract_path: Path | None = None) -> str:
    path = contract_path or DEFAULT_CONTRACT_PATH
    return hashlib.sha256(path.read_bytes()).hexdigest()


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
    if drv_path not in resolved:
        raise ValueError("client_argv_exact must reference pinned drv path")
    _launch_argv_checks(contract, resolved)
    return resolved


def _run_checked(
    cmd: Sequence[str],
    *,
    runner: SubprocessRunner = subprocess.run,
    launch_env: Mapping[str, str] | None = None,
) -> subprocess.CompletedProcess[str]:
    from d9c_probe_execution_preflight import resolve_subprocess_env

    return runner(
        list(cmd),
        capture_output=True,
        text=True,
        env=resolve_subprocess_env(launch_env),
    )


def _path_info_proves_output_absent(out_path: str, proc: subprocess.CompletedProcess[str]) -> bool:
    if proc.returncode == 0 and proc.stdout.strip():
        return False
    text = f"{proc.stdout or ''}\n{proc.stderr or ''}"
    if out_path not in text:
        return False
    for pattern in _INVALID_STORE_PATH_PATTERNS:
        if pattern.search(text):
            return True
    return False


def _verify_authorized_gate(evidence_dir: Path, gate: Mapping[str, object]) -> tuple[bool, str]:
    marker_name = str(gate.get("marker_file", "AUTHORIZED"))
    companion_name = str(gate.get("companion_record", "authorized.json"))
    marker = evidence_dir / marker_name
    companion = evidence_dir / companion_name
    if not marker.is_file():
        return False, f"missing {marker_name}"
    if not companion.is_file():
        return False, f"missing {companion_name}"
    if marker.read_bytes() != b"":
        return False, f"{marker_name} must be empty"
    companion_body = companion.read_bytes().strip()
    if companion_body not in (b"", b"{}"):
        return False, f"{companion_name} must be empty record"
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
    contract_path: Path | None = None,
) -> tuple[bool, str]:
    if review.get("schema_version") != 1:
        return False, "execution review schema_version must be 1"
    if review.get("probe_execution_permitted") is not True:
        return False, "probe_execution_permitted is not true"
    if review.get("pinned_drv_token") != drv_token:
        return False, "pinned_drv_token mismatch"
    gate = contract.get("execution_gate")
    if not isinstance(gate, dict):
        return False, "missing execution_gate in contract"
    expected_evidence = gate.get("required_execution_evidence_id")
    if (
        not isinstance(expected_evidence, str)
        or review.get("evidence_id") != expected_evidence
    ):
        return False, "execution evidence_id mismatch"
    expected_hash = probe_contract_hash(contract_path)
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


def load_execution_review(path: Path) -> dict[str, object]:
    if not path.is_file():
        raise FileNotFoundError(f"missing execution review: {path}")
    data = json.loads(path.read_text(encoding="utf-8"))
    if not isinstance(data, dict):
        raise ValueError("execution review must be a JSON object")
    return data


def preflight_probe_output_absent(
    drv_path: str,
    *,
    runner: SubprocessRunner = subprocess.run,
    launch_env: Mapping[str, str] | None = None,
) -> PreflightOutputAbsentResult:
    """Fail-closed: prove probe drv output is not already in the local store."""
    from d9c_probe_execution_preflight import sanitize_probe_launch_env

    env = dict(launch_env if launch_env is not None else sanitize_probe_launch_env(None))
    try:
        outputs = _run_checked(
            ["nix-store", "-q", "--outputs", drv_path],
            runner=runner,
            launch_env=env,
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
    output_paths = outputs.stdout.strip().split()
    if len(output_paths) != 1:
        return PreflightOutputAbsentResult(
            output_absent_proven=False,
            outcome=HOLD_PREFLIGHT_INCONCLUSIVE,
            out_path=None,
            detail=f"expected exactly one output path, got {len(output_paths)}",
        )
    out_path = output_paths[0]
    try:
        path_info = _run_checked(["nix", "path-info", out_path], runner=runner, launch_env=env)
    except (OSError, subprocess.SubprocessError) as exc:
        return PreflightOutputAbsentResult(
            output_absent_proven=False,
            outcome=HOLD_PREFLIGHT_INCONCLUSIVE,
            out_path=out_path,
            detail=f"path-info failed: {exc}",
        )
    if path_info.returncode == 0 and path_info.stdout.strip():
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


def _launch_argv_checks(data: Mapping[str, object], client_argv: list[str]) -> None:
    if "--offline" not in client_argv:
        raise ValueError("client argv must include --offline")
    substitute_false = False
    for index in range(len(client_argv) - 2):
        if client_argv[index : index + 3] == ["--option", "substitute", "false"]:
            substitute_false = True
            break
    if not substitute_false:
        raise ValueError("client argv must include adjacent --option substitute false")
    rev47 = data.get("explicitly_not")
    if isinstance(rev47, dict):
        forbidden = rev47.get("rev47_oracle_drv")
        if isinstance(forbidden, str) and forbidden in " ".join(client_argv):
            raise ValueError("client argv must not reference Rev47 oracle drv")


def preflight_probe_launch(
    evidence_dir: Path,
    contract: Mapping[str, object] | None = None,
    *,
    runner: SubprocessRunner = subprocess.run,
    launch_env: Mapping[str, str] | None = None,
) -> PreflightLaunchResult:
    """Empty AUTHORIZED + authorized.json + pinned drv + output-absent preflight."""
    from d9c_probe_execution_preflight import sanitize_probe_launch_env

    env = dict(launch_env if launch_env is not None else sanitize_probe_launch_env(None))
    data = dict(contract or load_probe_contract())
    gate = data.get("authorized_gate")
    if not isinstance(gate, dict):
        raise ValueError("missing authorized_gate")
    ok, detail = _verify_authorized_gate(evidence_dir, gate)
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

    absent = preflight_probe_output_absent(drv_path, runner=runner, launch_env=env)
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
    contract: Mapping[str, object] | None = None,
    *,
    runner: SubprocessRunner = subprocess.run,
    env: Mapping[str, str] | None = None,
    execution_preflight_deps: ExecutionPreflightDeps | None = None,
) -> PreflightLaunchResult:
    """Full execution preflight: launch checks + review + injectable environment checks."""
    from d9c_probe_execution_preflight import (
        build_default_execution_preflight_deps,
        sanitize_probe_launch_env,
        verify_execution_preflight_contract,
    )

    data = dict(contract or load_probe_contract())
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
    launch = preflight_probe_launch(
        evidence_dir,
        data,
        runner=runner,
        launch_env=launch_env,
    )
    if launch.launch_decision != "LAUNCH_OK":
        return launch

    review_path = _execution_review_path(evidence_dir, data)
    try:
        review = load_execution_review(review_path)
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

    deps = execution_preflight_deps or build_default_execution_preflight_deps(
        runner=runner,
        launch_env=launch_env,
    )

    passed, reason = deps.check_resources()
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

    passed, reason = deps.check_closed_closure(str(launch.drv_path), runner)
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
        launch_decision=launch.launch_decision,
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
    observer = recorder or ProbeAttributionRecordingObserver("")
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
    contract: Mapping[str, object] | None = None,
    cwd: Path | None = None,
    env: Mapping[str, str] | None = None,
    stdout_path: Path | None = None,
    stderr_path: Path | None = None,
    sidecar_path: Path | None = None,
    runner: SubprocessRunner = subprocess.run,
    supervise: Callable[..., object] | None = None,
    recording_observer: ProbeAttributionRecordingObserver | None = None,
    execution_preflight_deps: ExecutionPreflightDeps | None = None,
) -> dict[str, object]:
    """Run bounded supervised probe when execution preflight passes."""
    data = dict(contract or load_probe_contract())
    preflight = preflight_probe_execution(
        evidence_dir,
        data,
        runner=runner,
        env=env,
        execution_preflight_deps=execution_preflight_deps,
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

    import sys

    scripts_dir = Path(__file__).resolve().parent
    if str(scripts_dir) not in sys.path:
        sys.path.insert(0, str(scripts_dir))
    from d9c_supervision_contract import run_supervised_d9c_check

    caps = data.get("caps")
    if not isinstance(caps, dict):
        raise ValueError("missing caps")
    work = cwd or evidence_dir
    out = stdout_path or (evidence_dir / "probe.stdout")
    err = stderr_path or (evidence_dir / "probe.stderr")
    supervise_fn = supervise or run_supervised_d9c_check
    recorder = recording_observer or ProbeAttributionRecordingObserver(
        str(preflight.drv_token),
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
        external_signal_safety_verified=None,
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
    parser = argparse.ArgumentParser(
        prog="d9c_live_attribution_probe.py",
        description=(
            "Run bounded supervised D9c attribution probe. Requires an existing "
            "evidence directory with AUTHORIZED, authorized.json, and bound "
            "execution-review.json. Never creates permission files."
        ),
    )
    parser.add_argument(
        "--evidence-dir",
        type=Path,
        required=True,
        help="Existing oracle/0001/evidence child directory (required).",
    )
    args = parser.parse_args(list(argv) if argv is not None else None)
    contract = load_probe_contract()
    ok, detail = validate_probe_evidence_directory(args.evidence_dir, contract)
    if not ok:
        parser.error(detail)
    evidence = args.evidence_dir.resolve()
    try:
        run_supervised_attribution_probe(evidence, contract=contract)
    except ProbePreflightHold as exc:
        print(f"preflight hold: {exc.outcome}: {exc}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    raise SystemExit(run_probe_cli())
