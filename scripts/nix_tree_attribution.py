#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Observe-only Nix build process-tree attribution for D9c (design slice)."""
from __future__ import annotations

from dataclasses import dataclass
from enum import Enum
from typing import Iterable, Sequence


class AttributionState(str, Enum):
    OK = "ok"
    UNAVAILABLE = "unavailable"
    REFUSED = "refused"
    ERROR = "error"


@dataclass(frozen=True)
class PsRow:
    pid: int
    ppid: int
    pgid: int
    comm: str
    args: str


@dataclass(frozen=True)
class TreeObservation:
    peak_nproc_client_pgid: int
    peak_nproc_complete_tree: int
    worst_state: AttributionState
    client_pgid: int
    complete_tree_pids: frozenset[int]
    observed_daemon_pids: frozenset[int]
    associated_daemon_pid: int | None = None
    decoy_detected: bool = False
    same_drv_ambiguity: bool = False
    pid_reuse_detected: bool = False
    note: str | None = None


@dataclass(frozen=True)
class CancelPlan:
    """Owned-client-only cancellation targets."""

    client_pgid: int
    signal_pids: frozenset[int]
    external_pids: frozenset[int]
    token_matched_pids: frozenset[int]
    refused: bool = False


def parse_ps_rows(lines: Iterable[str]) -> list[PsRow]:
    rows: list[PsRow] = []
    for line in lines:
        line = line.strip()
        if not line or line.lower().startswith("pid"):
            continue
        parts = line.split(None, 4)
        if len(parts) < 5:
            continue
        pid, ppid, pgid, comm, args = parts
        rows.append(
            PsRow(
                pid=int(pid),
                ppid=int(ppid),
                pgid=int(pgid),
                comm=comm,
                args=args,
            )
        )
    return rows


def _client_pgid_rows(client_pid: int, rows: Sequence[PsRow]) -> list[PsRow]:
    client = next((r for r in rows if r.pid == client_pid), None)
    if client is None:
        return []
    return [r for r in rows if r.pgid == client.pgid]


def _daemon_comm(comm: str) -> bool:
    return comm in {"nix", "nix-daemon"} or comm.startswith("nix-")


def _builder_descendants(root_pid: int, rows: Sequence[PsRow]) -> set[int]:
    by_ppid: dict[int, list[PsRow]] = {}
    for row in rows:
        by_ppid.setdefault(row.ppid, []).append(row)
    seen: set[int] = {root_pid}
    stack = [root_pid]
    while stack:
        parent = stack.pop()
        for child in by_ppid.get(parent, []):
            if child.pid in seen:
                continue
            seen.add(child.pid)
            stack.append(child.pid)
    return seen


def _token_daemon_candidates(
    rows: Sequence[PsRow],
    client_pid: int,
    drv_token: str | None,
) -> list[PsRow]:
    if not drv_token:
        return []
    client = next((r for r in rows if r.pid == client_pid), None)
    client_pgid = client.pgid if client else None
    out: list[PsRow] = []
    for row in rows:
        if row.pid == client_pid:
            continue
        if client_pgid is not None and row.pgid == client_pgid:
            continue
        if not _daemon_comm(row.comm):
            continue
        if drv_token in row.args:
            out.append(row)
    return out


def observe_nix_build_tree(
    client_pid: int,
    ps_rows: Sequence[PsRow],
    *,
    drv_token: str | None = None,
) -> TreeObservation:
    """Observe owned client PGID plus externally parented daemon/builder association.

    Association is observe-only: drv/store token may identify daemon *candidates*,
    but the client must never be assumed to be the PPID parent of nix-daemon on Darwin.
    Ambiguous candidates, token decoys, or unverifiable identity yield REFUSED.
    """
    if client_pid <= 0:
        return TreeObservation(
            peak_nproc_client_pgid=0,
            peak_nproc_complete_tree=0,
            worst_state=AttributionState.ERROR,
            client_pgid=0,
            complete_tree_pids=frozenset(),
            observed_daemon_pids=frozenset(),
            note="invalid client pid",
        )
    if not ps_rows:
        return TreeObservation(
            peak_nproc_client_pgid=0,
            peak_nproc_complete_tree=0,
            worst_state=AttributionState.UNAVAILABLE,
            client_pgid=0,
            complete_tree_pids=frozenset(),
            observed_daemon_pids=frozenset(),
            note="empty ps sample",
        )

    client = next((r for r in ps_rows if r.pid == client_pid), None)
    if client is None:
        return TreeObservation(
            peak_nproc_client_pgid=0,
            peak_nproc_complete_tree=0,
            worst_state=AttributionState.UNAVAILABLE,
            client_pgid=0,
            complete_tree_pids=frozenset(),
            observed_daemon_pids=frozenset(),
            note="client pid missing from ps sample",
        )

    client_members = _client_pgid_rows(client_pid, ps_rows)
    client_pids = {r.pid for r in client_members}
    complete = set(client_pids)

    if not drv_token:
        return TreeObservation(
            peak_nproc_client_pgid=len(client_pids),
            peak_nproc_complete_tree=len(complete),
            worst_state=AttributionState.UNAVAILABLE,
            client_pgid=client.pgid,
            complete_tree_pids=frozenset(complete),
            observed_daemon_pids=frozenset(),
            note="drv token required for daemon association",
        )

    candidates = _token_daemon_candidates(ps_rows, client_pid, drv_token)
    if len(candidates) > 1:
        return TreeObservation(
            peak_nproc_client_pgid=len(client_pids),
            peak_nproc_complete_tree=len(complete),
            worst_state=AttributionState.REFUSED,
            client_pgid=client.pgid,
            complete_tree_pids=frozenset(complete),
            observed_daemon_pids=frozenset({c.pid for c in candidates}),
            decoy_detected=True,
            same_drv_ambiguity=True,
            note="multiple drv-token daemon candidates",
        )

    if len(candidates) == 0:
        return TreeObservation(
            peak_nproc_client_pgid=len(client_pids),
            peak_nproc_complete_tree=len(complete),
            worst_state=AttributionState.UNAVAILABLE,
            client_pgid=client.pgid,
            complete_tree_pids=frozenset(complete),
            observed_daemon_pids=frozenset(),
            note="no drv-token daemon candidate",
        )

    daemon = candidates[0]
    if daemon.ppid == client_pid:
        return TreeObservation(
            peak_nproc_client_pgid=len(client_pids),
            peak_nproc_complete_tree=len(complete),
            worst_state=AttributionState.REFUSED,
            client_pgid=client.pgid,
            complete_tree_pids=frozenset(complete),
            observed_daemon_pids=frozenset({daemon.pid}),
            note="daemon must not be modeled as PPID child of nix-build client",
        )

    daemon_tree = _builder_descendants(daemon.pid, ps_rows)
    complete |= daemon_tree
    external_daemons = {daemon.pid}

    return TreeObservation(
        peak_nproc_client_pgid=len(client_pids),
        peak_nproc_complete_tree=len(complete),
        worst_state=AttributionState.OK,
        client_pgid=client.pgid,
        complete_tree_pids=frozenset(complete),
        observed_daemon_pids=frozenset(external_daemons),
        associated_daemon_pid=daemon.pid,
        decoy_detected=False,
        same_drv_ambiguity=False,
    )


def plan_owned_client_cancel(
    client_pid: int,
    ps_rows: Sequence[PsRow],
    *,
    drv_token: str | None = None,
) -> CancelPlan:
    """Plan cancellation for owned client session only; never signal external PIDs."""
    obs = observe_nix_build_tree(client_pid, ps_rows, drv_token=drv_token)
    client_members = _client_pgid_rows(client_pid, ps_rows)
    signal_pids = {r.pid for r in client_members}

    token_matched: set[int] = set()
    if drv_token:
        for row in ps_rows:
            if drv_token in row.args and row.pid not in signal_pids and _daemon_comm(row.comm):
                token_matched.add(row.pid)

    external = set(obs.complete_tree_pids) - signal_pids
    return CancelPlan(
        client_pgid=obs.client_pgid,
        signal_pids=frozenset(signal_pids),
        external_pids=frozenset(external),
        token_matched_pids=frozenset(token_matched),
        refused=obs.worst_state == AttributionState.REFUSED,
    )


def sample_ps_rows() -> list[PsRow]:
    import subprocess

    try:
        out = subprocess.check_output(
            ["ps", "-ax", "-o", "pid=,ppid=,pgid=,comm=,args="],
            text=True,
            stderr=subprocess.DEVNULL,
        )
    except (subprocess.CalledProcessError, FileNotFoundError):
        return []
    return parse_ps_rows(["PID PPID PGID COMM ARGS", *out.splitlines()])


def make_complete_tree_process_cap_observer(drv_token: str):
    from agent_supervisor import ProcessCapSample

    def observer(client_pid: int) -> ProcessCapSample:
        rows = sample_ps_rows()
        obs = observe_nix_build_tree(client_pid, rows, drv_token=drv_token)
        if obs.worst_state == AttributionState.OK:
            return ProcessCapSample(count=obs.peak_nproc_complete_tree)
        return ProcessCapSample(
            count=obs.peak_nproc_complete_tree,
            stop_reason=f"attribution-{obs.worst_state.value}",
        )

    return observer
