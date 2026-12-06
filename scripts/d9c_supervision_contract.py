#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D9c supervision contract constants and cap validation."""
from __future__ import annotations

import json
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Callable, Mapping, Sequence

ROOT = Path(__file__).resolve().parents[1]

GOAL_0020_NO_OUTPUT_SECONDS = 1200
GOAL_0020_WALL_SECONDS = 14400
PRE_LAUNCH_MANIFEST_NAME = "manifest.sha256"
D9C_PROCESS_CAP_METRIC = "complete_tree"

DEFAULT_PROBE_CONTRACT = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
)
V4_PROBE_CONTRACT = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T080000Z-0020-rev47-d9c-live-attribution-probe-contract-v4/probe-contract.json"
)
REQUIRED_PROBE_CONTRACT_SCHEMA_VERSION = 3
REQUIRED_V4_PROBE_CONTRACT_SCHEMA_VERSION = 4
REQUIRED_V5_PROBE_CONTRACT_SCHEMA_VERSION = 5
REQUIRED_V6_PROBE_CONTRACT_SCHEMA_VERSION = 6
REQUIRED_EXECUTION_EVIDENCE_ID = (
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-execution-v3"
)
REQUIRED_V4_EXECUTION_EVIDENCE_ID = (
    "2026-08-27T080000Z-0020-rev47-d9c-live-attribution-probe-execution-v4"
)
REQUIRED_V5_EXECUTION_EVIDENCE_ID = (
    "2026-08-28T120000Z-0020-rev47-d9c-live-attribution-probe-execution-v5"
)
REQUIRED_V6_EXECUTION_EVIDENCE_ID = (
    "2026-08-29T034500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)
V5_PROBE_CONTRACT = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-28T120000Z-0020-rev47-d9c-live-attribution-probe-contract-v5/probe-contract.json"
)
V6_PROBE_CONTRACT = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-29T034500Z-0020-rev47-d9c-one-shot-execution-clearance-v5/probe-contract.json"
)
PARENT_V5_CONTRACT_SHA256 = (
    "c7d3d0dada9158bdcab69e228b4ca4787545bf161ba79ba6a7357e9bccca7422"
)

LAUNCH_CONTRACT_SCHEMA = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T054000Z-0020-rev47-d9c-instrumented-same-drv-check-design-adversarial-review/"
    "fixtures/launch-contract-schema.json"
)

KEEP_FAILED_FIXTURE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T054000Z-0020-rev47-d9c-instrumented-same-drv-check-design-adversarial-review/"
    "fixtures/keep-failed-preservation.json"
)


class D9cSupervisionContractError(ValueError):
    pass


@dataclass(frozen=True)
class D9cSupervisionCaps:
    no_output_seconds: int
    wall_seconds: int
    max_jobs: int
    cores: int


@dataclass(frozen=True)
class D9cSupervisionDeadlines:
    wall_seconds: int
    cleanup_reserve_seconds: int
    normal_work_deadline_seconds: int
    observer_call_budget_seconds: float
    individual_ps_budget_seconds: float
    max_nix_candidates: int
    max_ps_commands_per_poll: int
    final_evidence_reserve_seconds: float
    preflight_total_deadline_seconds: float


def load_launch_contract_schema(path: Path = LAUNCH_CONTRACT_SCHEMA) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


def load_probe_contract(path: Path = DEFAULT_PROBE_CONTRACT) -> dict:
    data = json.loads(path.read_text(encoding="utf-8"))
    validate_d9c_supervision_enforcement(data)
    d9c_supervision_deadlines_from_probe_contract(data)
    return data


def load_v4_probe_contract(path: Path = V4_PROBE_CONTRACT) -> dict:
    data = json.loads(path.read_text(encoding="utf-8"))
    validate_d9c_v4_supervision_enforcement(data)
    d9c_supervision_deadlines_from_probe_contract(data)
    return data


def load_v5_probe_contract(path: Path = V5_PROBE_CONTRACT) -> dict:
    data = json.loads(path.read_text(encoding="utf-8"))
    validate_d9c_v5_supervision_enforcement(data)
    d9c_supervision_deadlines_from_probe_contract(data)
    return data


def load_v6_probe_contract(path: Path = V6_PROBE_CONTRACT) -> dict:
    data = json.loads(path.read_text(encoding="utf-8"))
    validate_d9c_v6_supervision_enforcement(data)
    d9c_supervision_deadlines_from_probe_contract(data)
    return data


def validate_d9c_v6_supervision_enforcement(contract: Mapping[str, object]) -> None:
    schema_version = contract.get("schema_version")
    if schema_version != REQUIRED_V6_PROBE_CONTRACT_SCHEMA_VERSION:
        raise D9cSupervisionContractError(
            f"schema_version must be {REQUIRED_V6_PROBE_CONTRACT_SCHEMA_VERSION}, "
            f"got {schema_version!r}"
        )
    gate = contract.get("execution_gate")
    if not isinstance(gate, dict):
        raise D9cSupervisionContractError("missing execution_gate")
    evidence_id = gate.get("required_execution_evidence_id")
    if evidence_id != REQUIRED_V6_EXECUTION_EVIDENCE_ID:
        raise D9cSupervisionContractError(
            "required_execution_evidence_id must be "
            f"{REQUIRED_V6_EXECUTION_EVIDENCE_ID!r}, got {evidence_id!r}"
        )
    parent = contract.get("parent_v5_contract_sha256")
    if parent != PARENT_V5_CONTRACT_SHA256:
        raise D9cSupervisionContractError(
            "parent_v5_contract_sha256 must bind exact immutable v5 bytes "
            f"{PARENT_V5_CONTRACT_SHA256}"
        )
    raw = contract.get("supervision_enforcement")
    if not isinstance(raw, dict):
        raise D9cSupervisionContractError("missing supervision_enforcement")
    if raw.get("stable_owned_client_supervisor_path") != "run_supervised_d9c_stable":
        raise D9cSupervisionContractError(
            "stable_owned_client_supervisor_path must be run_supervised_d9c_stable"
        )
    if raw.get("execution_permitted") is not False:
        raise D9cSupervisionContractError("execution_permitted must be false")
    if raw.get("live_probe_permitted") is not False:
        raise D9cSupervisionContractError("live_probe_permitted must be false")
    if raw.get("hard_105_75_180_split_enforced_by_supervisor") is not True:
        raise D9cSupervisionContractError(
            "hard_105_75_180_split_enforced_by_supervisor must be true on v6"
        )
    if raw.get("one_attempt_scope") is not True:
        raise D9cSupervisionContractError("one_attempt_scope must be true")
    if raw.get("attempt_budget") != 1:
        raise D9cSupervisionContractError("attempt_budget must be 1")
    if raw.get("p0_03_daemon_disappearance_status") != "open_outcome_based_until_capture":
        raise D9cSupervisionContractError(
            "p0_03_daemon_disappearance_status must remain "
            "open_outcome_based_until_capture"
        )
    if raw.get("d9c_impl_p1_06_status") != "open_outcome_based_until_capture":
        raise D9cSupervisionContractError(
            "d9c_impl_p1_06_status must remain open_outcome_based_until_capture"
        )
    standing = contract.get("standing_goal_0020_limits")
    if not isinstance(standing, Mapping):
        raise D9cSupervisionContractError("missing standing_goal_0020_limits")
    if standing.get("wall_seconds") != 14400:
        raise D9cSupervisionContractError("standing wall_seconds must be 14400")
    if standing.get("no_output_seconds") != 3600:
        raise D9cSupervisionContractError("standing no_output_seconds must be 3600")
    if standing.get("max_jobs") != 1:
        raise D9cSupervisionContractError("standing max_jobs must be 1")
    if standing.get("cores") != 4:
        raise D9cSupervisionContractError("standing cores must be 4")
    if standing.get("offline") is not True:
        raise D9cSupervisionContractError("standing offline must be true")
    if standing.get("rebuild") is not False:
        raise D9cSupervisionContractError("standing rebuild must be false")
    if standing.get("one_attempt") is not True:
        raise D9cSupervisionContractError("standing one_attempt must be true")


def validate_d9c_v5_supervision_enforcement(contract: Mapping[str, object]) -> None:
    schema_version = contract.get("schema_version")
    if schema_version != REQUIRED_V5_PROBE_CONTRACT_SCHEMA_VERSION:
        raise D9cSupervisionContractError(
            f"schema_version must be {REQUIRED_V5_PROBE_CONTRACT_SCHEMA_VERSION}, "
            f"got {schema_version!r}"
        )
    gate = contract.get("execution_gate")
    if not isinstance(gate, dict):
        raise D9cSupervisionContractError("missing execution_gate")
    evidence_id = gate.get("required_execution_evidence_id")
    if evidence_id != REQUIRED_V5_EXECUTION_EVIDENCE_ID:
        raise D9cSupervisionContractError(
            "required_execution_evidence_id must be "
            f"{REQUIRED_V5_EXECUTION_EVIDENCE_ID!r}, got {evidence_id!r}"
        )
    raw = contract.get("supervision_enforcement")
    if not isinstance(raw, dict):
        raise D9cSupervisionContractError("missing supervision_enforcement")
    if raw.get("stable_owned_client_supervisor_path") != "run_supervised_d9c_stable":
        raise D9cSupervisionContractError(
            "stable_owned_client_supervisor_path must be run_supervised_d9c_stable"
        )
    if raw.get("execution_permitted") is not False:
        raise D9cSupervisionContractError("execution_permitted must be false")
    if raw.get("live_probe_permitted") is not False:
        raise D9cSupervisionContractError("live_probe_permitted must be false")
    if raw.get("hard_105_75_180_split_enforced_by_supervisor") is not True:
        raise D9cSupervisionContractError(
            "hard_105_75_180_split_enforced_by_supervisor must be true on v5"
        )
    if raw.get("cleanup_reserve_seconds_status") != "enforced_hard_split_non_live":
        raise D9cSupervisionContractError(
            "cleanup_reserve_seconds_status must be enforced_hard_split_non_live"
        )
    if (
        raw.get("final_evidence_reserve_seconds_status")
        != "enforced_non_live_pending_live_p0_03"
    ):
        raise D9cSupervisionContractError(
            "final_evidence_reserve_seconds_status must be "
            "enforced_non_live_pending_live_p0_03"
        )
    if raw.get("p0_03_daemon_disappearance_status") != "open":
        raise D9cSupervisionContractError(
            "p0_03_daemon_disappearance_status must remain open"
        )
    if raw.get("d9c_impl_p1_06_status") != "open_blocks_launch":
        raise D9cSupervisionContractError(
            "d9c_impl_p1_06_status must be open_blocks_launch"
        )


def validate_d9c_v4_supervision_enforcement(contract: Mapping[str, object]) -> None:
    schema_version = contract.get("schema_version")
    if schema_version != REQUIRED_V4_PROBE_CONTRACT_SCHEMA_VERSION:
        raise D9cSupervisionContractError(
            f"schema_version must be {REQUIRED_V4_PROBE_CONTRACT_SCHEMA_VERSION}, "
            f"got {schema_version!r}"
        )
    gate = contract.get("execution_gate")
    if not isinstance(gate, dict):
        raise D9cSupervisionContractError("missing execution_gate")
    evidence_id = gate.get("required_execution_evidence_id")
    if evidence_id != REQUIRED_V4_EXECUTION_EVIDENCE_ID:
        raise D9cSupervisionContractError(
            "required_execution_evidence_id must be "
            f"{REQUIRED_V4_EXECUTION_EVIDENCE_ID!r}, got {evidence_id!r}"
        )
    raw = contract.get("supervision_enforcement")
    if not isinstance(raw, dict):
        raise D9cSupervisionContractError("missing supervision_enforcement")
    if raw.get("stable_owned_client_supervisor_path") != "run_supervised_d9c_stable":
        raise D9cSupervisionContractError(
            "stable_owned_client_supervisor_path must be run_supervised_d9c_stable"
        )
    if raw.get("execution_permitted") is not False:
        raise D9cSupervisionContractError("execution_permitted must be false")
    if raw.get("live_probe_permitted") is not False:
        raise D9cSupervisionContractError("live_probe_permitted must be false")
    cleanup_status = raw.get("cleanup_reserve_seconds_status")
    if cleanup_status != "pending_p0_02_adversarial_review":
        raise D9cSupervisionContractError(
            "cleanup_reserve_seconds_status must be pending_p0_02_adversarial_review"
        )
    if raw.get("p0_03_daemon_disappearance_status") != "open":
        raise D9cSupervisionContractError(
            "p0_03_daemon_disappearance_status must be open"
        )


def validate_probe_contract_schema_aware(contract: Mapping[str, object]) -> None:
    """Route enforcement validation by schema_version (V3 vs V4 vs V5 vs V6)."""
    schema_version = contract.get("schema_version")
    if schema_version == REQUIRED_V6_PROBE_CONTRACT_SCHEMA_VERSION:
        validate_d9c_v6_supervision_enforcement(contract)
        return
    if schema_version == REQUIRED_V5_PROBE_CONTRACT_SCHEMA_VERSION:
        validate_d9c_v5_supervision_enforcement(contract)
        return
    if schema_version == REQUIRED_V4_PROBE_CONTRACT_SCHEMA_VERSION:
        validate_d9c_v4_supervision_enforcement(contract)
        return
    if schema_version == REQUIRED_PROBE_CONTRACT_SCHEMA_VERSION:
        validate_d9c_supervision_enforcement(contract)
        return
    raise D9cSupervisionContractError(
        f"unsupported probe contract schema_version: {schema_version!r}"
    )


def d9c_caps_from_schema(schema: Mapping[str, object] | None = None) -> D9cSupervisionCaps:
    data = dict(schema or load_launch_contract_schema())
    caps = data.get("caps")
    if not isinstance(caps, dict):
        raise D9cSupervisionContractError("missing caps")
    return D9cSupervisionCaps(
        no_output_seconds=int(caps["no_output_seconds"]),
        wall_seconds=int(caps["wall_seconds"]),
        max_jobs=int(caps["max_jobs"]),
        cores=int(caps["cores"]),
    )


def _require_supervision_deadline_field(raw: Mapping[str, object], key: str) -> object:
    if key not in raw:
        raise D9cSupervisionContractError(f"missing supervision_deadlines.{key}")
    return raw[key]


# Note [B3 contract deadline single pass]: the nine supervision_deadlines
# fields are read in one ordered table pass instead of nine separate helper
# calls. Field order is the historical one, so the first missing-key error
# raised (and its message) is unchanged; converters match the per-field
# int()/float() casts above exactly.
_DEADLINE_FIELDS: tuple[tuple[str, Callable[[object], Any]], ...] = (
    ("wall_seconds", int),
    ("cleanup_reserve_seconds", int),
    ("normal_work_deadline_seconds", int),
    ("observer_call_budget_seconds", float),
    ("individual_ps_budget_seconds", float),
    ("max_nix_candidates", int),
    ("max_ps_commands_per_poll", int),
    ("final_evidence_reserve_seconds", float),
    ("preflight_total_deadline_seconds", float),
)


def d9c_supervision_deadlines_from_probe_contract(
    contract: Mapping[str, object] | None = None,
) -> D9cSupervisionDeadlines:
    if contract is None:
        data = load_probe_contract()
    else:
        if not contract:
            raise D9cSupervisionContractError("explicit empty contract forbidden")
        data = dict(contract)
    raw = data.get("supervision_deadlines")
    if not isinstance(raw, dict):
        raise D9cSupervisionContractError("missing supervision_deadlines")
    converted: dict[str, Any] = {}
    for field_key, convert in _DEADLINE_FIELDS:
        if field_key not in raw:
            raise D9cSupervisionContractError(
                f"missing supervision_deadlines.{field_key}")
        converted[field_key] = convert(raw[field_key])
    deadlines = D9cSupervisionDeadlines(
        wall_seconds=int(converted["wall_seconds"]),
        cleanup_reserve_seconds=int(converted["cleanup_reserve_seconds"]),
        normal_work_deadline_seconds=int(converted["normal_work_deadline_seconds"]),
        observer_call_budget_seconds=float(converted["observer_call_budget_seconds"]),
        individual_ps_budget_seconds=float(converted["individual_ps_budget_seconds"]),
        max_nix_candidates=int(converted["max_nix_candidates"]),
        max_ps_commands_per_poll=int(converted["max_ps_commands_per_poll"]),
        final_evidence_reserve_seconds=float(
            converted["final_evidence_reserve_seconds"]),
        preflight_total_deadline_seconds=float(
            converted["preflight_total_deadline_seconds"]),
    )
    validate_d9c_supervision_deadlines(deadlines)
    return deadlines


def validate_d9c_supervision_enforcement(contract: Mapping[str, object]) -> None:
    schema_version = contract.get("schema_version")
    if schema_version != REQUIRED_PROBE_CONTRACT_SCHEMA_VERSION:
        raise D9cSupervisionContractError(
            f"schema_version must be {REQUIRED_PROBE_CONTRACT_SCHEMA_VERSION}, got {schema_version!r}"
        )
    gate = contract.get("execution_gate")
    if not isinstance(gate, dict):
        raise D9cSupervisionContractError("missing execution_gate")
    evidence_id = gate.get("required_execution_evidence_id")
    if evidence_id != REQUIRED_EXECUTION_EVIDENCE_ID:
        raise D9cSupervisionContractError(
            "required_execution_evidence_id must be "
            f"{REQUIRED_EXECUTION_EVIDENCE_ID!r}, got {evidence_id!r}"
        )
    raw = contract.get("supervision_enforcement")
    if not isinstance(raw, dict):
        raise D9cSupervisionContractError("missing supervision_enforcement")
    if raw.get("normal_work_deadline_enforced_via") != "observer_clamping":
        raise D9cSupervisionContractError(
            "normal_work_deadline must be enforced via observer_clamping"
        )
    if raw.get("cleanup_reserve_seconds_status") != "target_pending_p0_02":
        raise D9cSupervisionContractError(
            "cleanup_reserve_seconds must be target_pending_p0_02"
        )
    if raw.get("final_evidence_reserve_seconds_status") != "target_pending_p0_03":
        raise D9cSupervisionContractError(
            "final_evidence_reserve_seconds must be target_pending_p0_03"
        )
    if raw.get("wall_seconds_supervisor_check") is not True:
        raise D9cSupervisionContractError(
            "wall_seconds_supervisor_check must be true"
        )
    if raw.get("hard_105_75_180_split_enforced_by_supervisor") is not False:
        raise D9cSupervisionContractError(
            "hard_105_75_180_split_enforced_by_supervisor must be false"
        )


def validate_d9c_supervision_deadlines(deadlines: D9cSupervisionDeadlines) -> None:
    if deadlines.wall_seconds != 180:
        raise D9cSupervisionContractError(
            f"wall_seconds must be 180, got {deadlines.wall_seconds}"
        )
    if deadlines.cleanup_reserve_seconds != 75:
        raise D9cSupervisionContractError(
            f"cleanup_reserve_seconds must be 75, got {deadlines.cleanup_reserve_seconds}"
        )
    if deadlines.normal_work_deadline_seconds != 105:
        raise D9cSupervisionContractError(
            "normal_work_deadline_seconds must be 105, "
            f"got {deadlines.normal_work_deadline_seconds}"
        )
    if (
        deadlines.normal_work_deadline_seconds + deadlines.cleanup_reserve_seconds
        != deadlines.wall_seconds
    ):
        raise D9cSupervisionContractError(
            "normal_work_deadline_seconds + cleanup_reserve_seconds must equal wall_seconds"
        )
    if deadlines.observer_call_budget_seconds != 2:
        raise D9cSupervisionContractError(
            "observer_call_budget_seconds must be 2"
        )
    if deadlines.individual_ps_budget_seconds != 0.5:
        raise D9cSupervisionContractError(
            "individual_ps_budget_seconds must be 0.5"
        )
    if deadlines.max_nix_candidates != 8:
        raise D9cSupervisionContractError("max_nix_candidates must be 8")
    if deadlines.max_ps_commands_per_poll != 12:
        raise D9cSupervisionContractError("max_ps_commands_per_poll must be 12")
    if deadlines.final_evidence_reserve_seconds != 2:
        raise D9cSupervisionContractError("final_evidence_reserve_seconds must be 2")
    if deadlines.preflight_total_deadline_seconds != 30:
        raise D9cSupervisionContractError("preflight_total_deadline_seconds must be 30")


def validate_d9c_supervision_caps(
    *,
    no_output_seconds: int,
    wall_seconds: int,
) -> None:
    if no_output_seconds > GOAL_0020_NO_OUTPUT_SECONDS:
        raise D9cSupervisionContractError(
            f"no_output_seconds {no_output_seconds} exceeds Goal 0020 hard cap "
            f"{GOAL_0020_NO_OUTPUT_SECONDS}"
        )
    if wall_seconds > GOAL_0020_WALL_SECONDS:
        raise D9cSupervisionContractError(
            f"wall_seconds {wall_seconds} exceeds Goal 0020 hard cap {GOAL_0020_WALL_SECONDS}"
        )


def effective_d9c_no_output_seconds(no_output_seconds: int | None) -> int:
    if no_output_seconds is not None:
        return no_output_seconds
    return d9c_caps_from_schema().no_output_seconds


def validate_d9c_required_cleanup_policy(cleanup_policy: str) -> None:
    from agent_supervisor import STABLE_OWNED_CLIENT_CLEANUP_POLICY

    if cleanup_policy != STABLE_OWNED_CLIENT_CLEANUP_POLICY:
        raise D9cSupervisionContractError(
            "D9c requires supervision cleanup policy "
            f"{STABLE_OWNED_CLIENT_CLEANUP_POLICY!r}, got {cleanup_policy!r}"
        )


def run_supervised_d9c_check(
    argv: Sequence[str],
    cwd: Path,
    env: Mapping[str, str],
    stdout_path: Path,
    stderr_path: Path,
    *,
    no_output_seconds: int | None = None,
    wall_seconds: int | None = None,
    max_processes: int = 8,
    max_log_bytes: int = 64 * 1024 * 1024,
    poll_seconds: float = 0.2,
    drv_token: str | None = None,
    process_cap_observer: object | None = None,
    observer_session: object | None = None,
    monotonic_now: Callable[[], float] | None = None,
    probe_contract: Mapping[str, object] | None = None,
) -> object:
    """Bounded D9c wrapper: stable owned-client path + complete-tree process cap."""
    import time as _time

    from agent_supervisor import (
        STABLE_OWNED_CLIENT_CLEANUP_POLICY,
        fail_closed_complete_tree_process_cap_observer,
        run_supervised,
    )
    from d9c_subprocess_budget import ObserverSession
    from d9c_supervision_timeline import D9cSupervisionTimeline
    from nix_tree_attribution import make_complete_tree_process_cap_observer

    now_fn = monotonic_now or _time.monotonic
    contract = probe_contract
    if contract is None:
        contract = load_v4_probe_contract()
    caps_raw = contract.get("caps")
    if not isinstance(caps_raw, dict):
        raise D9cSupervisionContractError("missing caps")
    probe_wall = int(caps_raw["wall_seconds"])
    probe_no_output = int(caps_raw["no_output_seconds"])
    effective_no_output = (
        no_output_seconds if no_output_seconds is not None else probe_no_output
    )
    effective_wall = wall_seconds if wall_seconds is not None else probe_wall
    validate_d9c_supervision_caps(
        no_output_seconds=effective_no_output,
        wall_seconds=effective_wall,
    )
    session = observer_session
    if session is None:
        session = ObserverSession.start(monotonic_now=now_fn)
    t0 = session.launch_started_monotonic
    deadlines = d9c_supervision_deadlines_from_probe_contract(contract)
    timeline = D9cSupervisionTimeline.from_d9c_supervision_deadlines(t0, deadlines)
    observer = process_cap_observer
    if observer is None:
        if drv_token:
            observer = make_complete_tree_process_cap_observer(
                drv_token,
                supervision_deadlines=deadlines,
                observer_session=session,
                monotonic_now=now_fn,
            )
        else:
            observer = fail_closed_complete_tree_process_cap_observer
    cleanup_policy = STABLE_OWNED_CLIENT_CLEANUP_POLICY
    validate_d9c_required_cleanup_policy(cleanup_policy)
    return run_supervised(
        argv=argv,
        cwd=cwd,
        env=env,
        stdout_path=stdout_path,
        stderr_path=stderr_path,
        wall_seconds=effective_wall,
        no_output_seconds=effective_no_output,
        max_processes=max_processes,
        max_log_bytes=max_log_bytes,
        poll_seconds=poll_seconds,
        cleanup_policy=cleanup_policy,
        process_cap_metric=D9C_PROCESS_CAP_METRIC,
        process_cap_observer=observer,
        launch_started_monotonic=t0,
        supervision_timeline=timeline,
        monotonic_now=now_fn,
    )
