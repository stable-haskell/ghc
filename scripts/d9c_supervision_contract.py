#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D9c supervision contract constants and cap validation."""
from __future__ import annotations

import json
from dataclasses import dataclass
from pathlib import Path
from typing import Mapping, Sequence

ROOT = Path(__file__).resolve().parents[1]

GOAL_0020_NO_OUTPUT_SECONDS = 1200
GOAL_0020_WALL_SECONDS = 14400
PRE_LAUNCH_MANIFEST_NAME = "manifest.sha256"
D9C_PROCESS_CAP_METRIC = "complete_tree"

DEFAULT_PROBE_CONTRACT = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
)
REQUIRED_PROBE_CONTRACT_SCHEMA_VERSION = 3
REQUIRED_EXECUTION_EVIDENCE_ID = (
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-execution-v3"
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
    deadlines = D9cSupervisionDeadlines(
        wall_seconds=int(_require_supervision_deadline_field(raw, "wall_seconds")),
        cleanup_reserve_seconds=int(
            _require_supervision_deadline_field(raw, "cleanup_reserve_seconds")
        ),
        normal_work_deadline_seconds=int(
            _require_supervision_deadline_field(raw, "normal_work_deadline_seconds")
        ),
        observer_call_budget_seconds=float(
            _require_supervision_deadline_field(raw, "observer_call_budget_seconds")
        ),
        individual_ps_budget_seconds=float(
            _require_supervision_deadline_field(raw, "individual_ps_budget_seconds")
        ),
        max_nix_candidates=int(
            _require_supervision_deadline_field(raw, "max_nix_candidates")
        ),
        max_ps_commands_per_poll=int(
            _require_supervision_deadline_field(raw, "max_ps_commands_per_poll")
        ),
        final_evidence_reserve_seconds=float(
            _require_supervision_deadline_field(raw, "final_evidence_reserve_seconds")
        ),
        preflight_total_deadline_seconds=float(
            _require_supervision_deadline_field(raw, "preflight_total_deadline_seconds")
        ),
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
) -> object:
    """Bounded D9c wrapper: 1200s no-output default, complete-tree process cap."""
    from agent_supervisor import run_supervised
    from nix_tree_attribution import make_complete_tree_process_cap_observer

    caps = d9c_caps_from_schema()
    effective_no_output = effective_d9c_no_output_seconds(no_output_seconds)
    effective_wall = wall_seconds if wall_seconds is not None else caps.wall_seconds
    validate_d9c_supervision_caps(
        no_output_seconds=effective_no_output,
        wall_seconds=effective_wall,
    )
    observer = process_cap_observer
    if observer is None and drv_token:
        deadlines = d9c_supervision_deadlines_from_probe_contract()
        observer = make_complete_tree_process_cap_observer(
            drv_token,
            supervision_deadlines=deadlines,
        )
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
        process_cap_metric=D9C_PROCESS_CAP_METRIC,
        process_cap_observer=observer,
    )
