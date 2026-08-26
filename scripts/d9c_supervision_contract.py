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


def load_launch_contract_schema(path: Path = LAUNCH_CONTRACT_SCHEMA) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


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
        observer = make_complete_tree_process_cap_observer(drv_token)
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
