#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Observe-only Nix build process-tree attribution for D9c (design slice)."""
from __future__ import annotations

import re
import subprocess
import time
from dataclasses import dataclass, field
from enum import Enum
from typing import Callable, Iterable, Mapping, Sequence

NIX_BASE32_ALPHABET = "0123456789abcdfghijklmnpqrsvwxyz"
# Note [B3 base32 membership sets]: ``normalize_nix_comm`` and
# ``is_plausible_truncated_nix_store_comm`` tested every hash character with
# ``ch not in <32-char str>`` (and ``ch in <str> or ch in "-."``), an O(N)
# scan per character of every candidate path. The frozensets below make
# each test O(1) with identical accept/reject behavior.
_NIX_BASE32_SET = frozenset(NIX_BASE32_ALPHABET)
_NIX_TRUNCATED_SET = frozenset(NIX_BASE32_ALPHABET + "-.")
ALLOWED_NIX_COMM_BASENAMES = frozenset({"nix", "nix-build", "nix-daemon"})

BOUNDED_PS_COMM_ONLY = "pid=,comm="
BOUNDED_PS_IDENTITY = "pid=,ppid=,pgid=,uid=,lstart=,comm=,args="
BOUNDED_PS_GROUP = "pid=,ppid=,pgid=,uid=,lstart=,comm="
BOUNDED_PS_TOPOLOGY = "pid=,ppid=,pgid=,uid=,lstart=,comm="

_STORE_COMM_RE = re.compile(
    r"^/nix/store/([0-9a-z]{32})-([^/]+)/bin/([^/]+)$"
)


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


@dataclass(frozen=True)
class ProcessIdentitySnapshot:
    pid: int
    lstart: str
    normalized_comm: str
    uid: int
    # Full canonical store executable path when recovered from packed-ps args;
    # None when identity is a bare basename (e.g. ``nix``) or unrecovered.
    canonical_executable_path: str | None = None


@dataclass(frozen=True)
class BoundedDiscoveryTrace:
    step_1_command: list[str]
    nix_candidates: list[dict[str, object]]
    step_2_client_pgid: int | None
    step_3_command: list[str] | None
    step_4_nix_args_pids: list[int]
    step_5_topology_command: list[str] | None
    associated_daemon_pid: int | None
    daemon_descendant_pids: list[int]
    complete_tree_pids: list[int]


@dataclass(frozen=True)
class BoundedSampleResult:
    rows: list[PsRow]
    worst_state: AttributionState
    discovery_trace: BoundedDiscoveryTrace
    note: str | None = None
    pid_reuse_detected: bool = False
    identity_snapshots: Mapping[int, ProcessIdentitySnapshot] = field(
        default_factory=dict
    )
    budget_telemetry: Mapping[str, object] | None = None


class _BoundedParseError(ValueError):
    pass


@dataclass(frozen=True)
class _BoundedFields:
    pid: int
    ppid: int
    pgid: int
    uid: int
    lstart: str
    comm: str
    args: str


def normalize_nix_comm(raw: str) -> str | None:
    if raw in ALLOWED_NIX_COMM_BASENAMES:
        return raw
    match = _STORE_COMM_RE.match(raw)
    if not match:
        return None
    store_hash, basename = match.group(1), match.group(3)
    if any(ch not in _NIX_BASE32_SET for ch in store_hash):
        return None
    if basename not in ALLOWED_NIX_COMM_BASENAMES:
        return None
    return basename


def is_plausible_truncated_nix_store_comm(comm: str) -> bool:
    """True when ``comm`` looks like a truncated ``/nix/store/…`` path, not a full path."""
    if not isinstance(comm, str) or not comm.startswith("/nix/store/"):
        return False
    # A fully valid canonical store path is not "truncated".
    if normalize_nix_comm(comm) is not None:
        return False
    rest = comm[len("/nix/store/") :]
    if not rest:
        return False
    # Truncation mid-hash or mid-name: only nix base32 / hyphen / dot fragments.
    for ch in rest:
        if ch in _NIX_TRUNCATED_SET:
            continue
        return False
    return True


def recover_canonical_nix_executable(
    *,
    comm: str,
    args: str = "",
) -> tuple[str | None, str | None]:
    """Return ``(normalized_basename, canonical_executable_path)``.

    Args argv0 is used only when raw ``comm`` is a plausible truncated
    ``/nix/store`` path **and** that truncated string is an exact prefix of a
    fully valid canonical argv0 store executable path.
    """
    direct = normalize_nix_comm(comm)
    if direct is not None:
        # Note [B3 prefix instead of re-match]: a non-None ``direct`` comes
        # either from the bare-basename allowlist (never a ``/nix/store/``
        # path) or from ``_STORE_COMM_RE`` (which is start-anchored on
        # ``/nix/store/``), so ``startswith`` decides the same branch with
        # no second regex evaluation.
        if comm.startswith("/nix/store/"):
            return direct, comm
        return direct, None
    if not args or not is_plausible_truncated_nix_store_comm(comm):
        return None, None
    argv0 = args.split(None, 1)[0]
    argv_norm = normalize_nix_comm(argv0)
    if argv_norm is None:
        return None, None
    # Exact prefix: truncated comm is a prefix of the canonical argv0 path.
    if not argv0.startswith(comm):
        return None, None
    return argv_norm, argv0


def effective_normalized_nix_comm(*, comm: str, args: str = "") -> str | None:
    """Normalize worker identity; see ``recover_canonical_nix_executable``."""
    norm, _canonical = recover_canonical_nix_executable(comm=comm, args=args)
    return norm


def is_nix_worker_comm(raw: str) -> bool:
    return normalize_nix_comm(raw) is not None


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


def _parse_bounded_line(line: str, *, with_args: bool) -> _BoundedFields | None:
    parts = line.strip().split()
    if len(parts) < 10:
        return None
    try:
        pid = int(parts[0])
        ppid = int(parts[1])
        pgid = int(parts[2])
        uid = int(parts[3])
    except ValueError:
        return None
    lstart = " ".join(parts[4:9])
    if with_args:
        comm = parts[9]
        args = " ".join(parts[10:]) if len(parts) > 10 else ""
    else:
        comm = " ".join(parts[9:])
        args = ""
    return _BoundedFields(pid, ppid, pgid, uid, lstart, comm, args)


def _fields_to_row(fields: _BoundedFields) -> PsRow:
    return PsRow(
        pid=fields.pid,
        ppid=fields.ppid,
        pgid=fields.pgid,
        comm=fields.comm,
        args=fields.args,
    )


def _identity_of(fields: _BoundedFields) -> ProcessIdentitySnapshot:
    norm, canonical = recover_canonical_nix_executable(
        comm=fields.comm, args=fields.args
    )
    return ProcessIdentitySnapshot(
        pid=fields.pid,
        lstart=fields.lstart,
        normalized_comm=norm if norm is not None else fields.comm,
        uid=fields.uid,
        canonical_executable_path=canonical,
    )


def _identity_conflict(
    prior: ProcessIdentitySnapshot,
    current: ProcessIdentitySnapshot,
) -> bool:
    if prior.lstart != current.lstart or prior.uid != current.uid:
        return True
    if prior.normalized_comm == current.normalized_comm:
        # When both sides recovered a canonical store path, require exact equality.
        # Never treat truncated ``comm`` as proof of the same executable.
        if (
            prior.canonical_executable_path is not None
            and current.canonical_executable_path is not None
            and prior.canonical_executable_path != current.canonical_executable_path
        ):
            return True
        return False
    return True


def exact_full_canonical_identity_equal(
    prior: ProcessIdentitySnapshot,
    current: ProcessIdentitySnapshot,
) -> bool:
    """Exact PID/UID/lstart + full canonical executable path equality.

    Used after topology: never infer sameness from a truncated ``comm`` prefix.

    Observability residual (P2): when executable path, UID, PID, and
    second-resolution ``lstart`` are identical, a same-second in-place reuse
    of that identity is indistinguishable from continuity. This check does not
    claim proof beyond what ``ps`` columns observe.
    """
    if prior.pid != current.pid or prior.uid != current.uid or prior.lstart != current.lstart:
        return False
    if (
        prior.canonical_executable_path is None
        or current.canonical_executable_path is None
    ):
        return False
    return prior.canonical_executable_path == current.canonical_executable_path


def identity_snapshot_conflict(
    prior: ProcessIdentitySnapshot,
    current: ProcessIdentitySnapshot,
) -> bool:
    return _identity_conflict(prior, current)


def _ps(args: list[str]) -> str:
    return subprocess.check_output(args, text=True, stderr=subprocess.DEVNULL)


def _ps_fail_closed(args: list[str]) -> str | None:
    try:
        return _ps(args)
    except (subprocess.CalledProcessError, FileNotFoundError):
        return None


def _parse_comm_discovery(output: str) -> list[tuple[int, str, str]]:
    found: list[tuple[int, str, str]] = []
    seen_nix_pids: set[int] = set()
    for line in output.splitlines():
        line = line.strip()
        if not line:
            continue
        parts = line.split(None, 1)
        if len(parts) != 2:
            raise _BoundedParseError(f"malformed comm discovery row: {line!r}")
        pid_s, raw_comm = parts
        try:
            pid = int(pid_s)
        except ValueError as exc:
            raise _BoundedParseError(
                f"invalid comm discovery pid: {pid_s!r}"
            ) from exc
        norm = normalize_nix_comm(raw_comm)
        if norm is None:
            continue
        if pid in seen_nix_pids:
            raise _BoundedParseError(f"duplicate comm discovery nix pid: {pid}")
        seen_nix_pids.add(pid)
        found.append((pid, raw_comm, norm))
    return found


def _parse_identity_rows(output: str, *, with_args: bool) -> list[_BoundedFields]:
    rows: list[_BoundedFields] = []
    seen: set[int] = set()
    for line in output.splitlines():
        line = line.strip()
        if not line:
            continue
        parsed = _parse_bounded_line(line, with_args=with_args)
        if parsed is None:
            raise _BoundedParseError(f"malformed identity row: {line!r}")
        if parsed.pid in seen:
            raise _BoundedParseError(f"duplicate identity pid: {parsed.pid}")
        seen.add(parsed.pid)
        rows.append(parsed)
    return rows


def _parse_topology(output: str) -> list[_BoundedFields]:
    return _parse_identity_rows(output, with_args=False)


def _descendant_pids(root_pid: int, rows: Sequence[_BoundedFields]) -> list[int]:
    by_ppid: dict[int, list[int]] = {}
    for row in rows:
        by_ppid.setdefault(row.ppid, []).append(row.pid)
    seen = {root_pid}
    stack = [root_pid]
    while stack:
        parent = stack.pop()
        for child in by_ppid.get(parent, []):
            if child in seen:
                continue
            seen.add(child)
            stack.append(child)
    return sorted(seen)


def _daemon_token_candidates(
    rows: Mapping[int, PsRow],
    *,
    client_pid: int,
    client_pgid: int,
    drv_token: str,
) -> list[PsRow]:
    out: list[PsRow] = []
    for row in rows.values():
        if row.pid == client_pid or row.pgid == client_pgid:
            continue
        if effective_normalized_nix_comm(comm=row.comm, args=row.args) is None:
            continue
        if drv_token in row.args:
            out.append(row)
    return out


def _bounded_sample_fail(
    *,
    step_1: list[str],
    trace_candidates: list[dict[str, object]],
    state: AttributionState,
    note: str,
    pid_reuse: bool = False,
    rows: list[PsRow] | None = None,
    step_2_pgid: int | None = None,
    step_3: list[str] | None = None,
    step_4: list[int] | None = None,
    step_5: list[str] | None = None,
    daemon_pid: int | None = None,
    daemon_desc: list[int] | None = None,
    complete: list[int] | None = None,
    identity_snapshots: Mapping[int, ProcessIdentitySnapshot] | None = None,
    budget_telemetry: Mapping[str, object] | None = None,
) -> BoundedSampleResult:
    return BoundedSampleResult(
        rows=rows or [],
        worst_state=state,
        discovery_trace=BoundedDiscoveryTrace(
            step_1_command=step_1,
            nix_candidates=trace_candidates,
            step_2_client_pgid=step_2_pgid,
            step_3_command=step_3,
            step_4_nix_args_pids=step_4 or [],
            step_5_topology_command=step_5,
            associated_daemon_pid=daemon_pid,
            daemon_descendant_pids=daemon_desc or [],
            complete_tree_pids=complete or [],
        ),
        note=note,
        pid_reuse_detected=pid_reuse,
        identity_snapshots=identity_snapshots or {},
        budget_telemetry=budget_telemetry,
    )


def sample_ps_rows_legacy_unbounded(
    client_pid: int,
    drv_token: str | None = None,
    *,
    prior_identities: Mapping[int, ProcessIdentitySnapshot] | None = None,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> BoundedSampleResult:
    """Non-D9c design-test API with unbounded ps subprocesses."""
    return _sample_ps_rows_impl(
        client_pid,
        drv_token,
        prior_identities=prior_identities,
        command_budget=None,
        monotonic_now=monotonic_now,
    )


def sample_ps_rows_bounded(
    client_pid: int,
    drv_token: str | None = None,
    *,
    prior_identities: Mapping[int, ProcessIdentitySnapshot] | None = None,
    command_budget: object,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> BoundedSampleResult:
    from d9c_subprocess_budget import ObserverCommandBudget

    if command_budget is None or not isinstance(command_budget, ObserverCommandBudget):
        raise TypeError("ObserverCommandBudget is required")
    return _sample_ps_rows_impl(
        client_pid,
        drv_token,
        prior_identities=prior_identities,
        command_budget=command_budget,
        monotonic_now=monotonic_now,
    )


def _sample_ps_rows_impl(
    client_pid: int,
    drv_token: str | None = None,
    *,
    prior_identities: Mapping[int, ProcessIdentitySnapshot] | None = None,
    command_budget: object | None = None,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> BoundedSampleResult:
    priors = prior_identities or {}
    step_1 = ["ps", "-ax", "-o", BOUNDED_PS_COMM_ONLY]
    trace_candidates: list[dict[str, object]] = []

    def budget_telemetry() -> Mapping[str, object] | None:
        if command_budget is None:
            return None
        return command_budget.as_telemetry(monotonic_now=monotonic_now)

    def fail(
        state: AttributionState,
        note: str,
        *,
        pid_reuse: bool = False,
        rows: list[PsRow] | None = None,
        step_2_pgid: int | None = None,
        step_3: list[str] | None = None,
        step_4: list[int] | None = None,
        step_5: list[str] | None = None,
        daemon_pid: int | None = None,
        daemon_desc: list[int] | None = None,
        complete: list[int] | None = None,
        identity_snapshots: Mapping[int, ProcessIdentitySnapshot] | None = None,
    ) -> BoundedSampleResult:
        return _bounded_sample_fail(
            step_1=step_1,
            trace_candidates=trace_candidates,
            state=state,
            note=note,
            pid_reuse=pid_reuse,
            rows=rows,
            step_2_pgid=step_2_pgid,
            step_3=step_3,
            step_4=step_4,
            step_5=step_5,
            daemon_pid=daemon_pid,
            daemon_desc=daemon_desc,
            complete=complete,
            identity_snapshots=identity_snapshots,
            budget_telemetry=budget_telemetry(),
        )

    def run_ps(args: list[str], *, required: bool = False) -> str | None:
        if command_budget is None:
            if required:
                try:
                    return _ps(args)
                except subprocess.CalledProcessError:
                    return None
            return _ps_fail_closed(args)
        from d9c_subprocess_budget import run_ps_with_budget

        out, _telemetry = run_ps_with_budget(
            args,
            command_budget,
            monotonic_now=monotonic_now,
        )
        if out is None and command_budget.stopped_early:
            return None
        return out

    comm_out = run_ps(step_1)
    if comm_out is None:
        reason = "comm discovery failed"
        if command_budget is not None and command_budget.stop_reason:
            reason = command_budget.stop_reason
        return fail(AttributionState.UNAVAILABLE, reason)
    try:
        from d9c_subprocess_budget import ObserverBudgetExceeded, bounded_ps_output

        parsed_comm = (
            bounded_ps_output(comm_out, command_budget, monotonic_now=monotonic_now)
            if command_budget is not None
            else comm_out
        )
        nix_candidates = _parse_comm_discovery(parsed_comm)
    except ObserverBudgetExceeded as exc:
        reason = command_budget.stop_reason if command_budget is not None else str(exc)
        return fail(AttributionState.UNAVAILABLE, reason or str(exc))
    except _BoundedParseError as exc:
        return fail(AttributionState.ERROR, str(exc))
    if command_budget is not None and len(nix_candidates) > command_budget.max_nix_candidates:
        command_budget.stop("nix_candidate_overflow")
        return fail(AttributionState.ERROR, "nix candidate overflow")
    trace_candidates = [
        {"pid": pid, "raw_comm": raw, "normalized_comm": norm}
        for pid, raw, norm in nix_candidates
    ]

    client_out = run_ps(["ps", "-p", str(client_pid), "-o", BOUNDED_PS_IDENTITY], required=True)
    if client_out is None:
        reason = "client pid disappeared"
        if command_budget is not None and command_budget.stop_reason:
            reason = command_budget.stop_reason
        return fail(AttributionState.UNAVAILABLE, reason)

    client_fields = _parse_bounded_line(client_out.strip(), with_args=True)
    if client_fields is None:
        return fail(AttributionState.ERROR, "incomplete client identity query")
    if client_fields.pid != client_pid:
        return fail(
            AttributionState.REFUSED,
            "client response pid mismatch",
            pid_reuse=True,
        )

    client_pgid = client_fields.pgid
    step_3 = ["ps", "-g", str(client_pgid), "-o", BOUNDED_PS_GROUP]
    group_out = run_ps(step_3)
    if group_out is None:
        reason = "client pgid scan failed"
        if command_budget is not None and command_budget.stop_reason:
            reason = command_budget.stop_reason
        return fail(
            AttributionState.UNAVAILABLE,
            reason,
            step_2_pgid=client_pgid,
            step_3=step_3,
        )
    try:
        group_rows = _parse_identity_rows(group_out, with_args=False)
    except _BoundedParseError as exc:
        return fail(
            AttributionState.ERROR,
            str(exc),
            step_2_pgid=client_pgid,
            step_3=step_3,
        )
    group_by_pid = {row.pid: row for row in group_rows}
    group_pids = set(group_by_pid)
    if client_pid not in group_pids:
        return fail(
            AttributionState.ERROR,
            "client missing from pgid scan",
            step_2_pgid=client_pgid,
            step_3=step_3,
        )
    for row in group_rows:
        if row.pgid != client_pgid:
            return fail(
                AttributionState.ERROR,
                "pgid scan row outside client pgid",
                step_2_pgid=client_pgid,
                step_3=step_3,
            )

    rows_by_pid: dict[int, PsRow] = {client_fields.pid: _fields_to_row(client_fields)}
    identities: dict[int, ProcessIdentitySnapshot] = {
        client_fields.pid: _identity_of(client_fields)
    }
    # Args-queried rows retained for observability even when a non-token candidate
    # is identity-excluded before association (034500Z process-shape gap).
    args_queried_rows: dict[int, PsRow] = {
        client_fields.pid: rows_by_pid[client_fields.pid]
    }
    for pid, row in group_by_pid.items():
        if pid == client_pid:
            continue
        rows_by_pid[pid] = _fields_to_row(
            _BoundedFields(row.pid, row.ppid, row.pgid, row.uid, row.lstart, row.comm, "")
        )
        identities[pid] = _identity_of(row)
        args_queried_rows[pid] = rows_by_pid[pid]

    # Take argv-free topology BEFORE per-candidate args identity so the existing
    # args-bearing query is the post-topology exact identity check (no sixth ps).
    step_5 = ["ps", "-ax", "-o", BOUNDED_PS_TOPOLOGY]
    if command_budget is not None and not command_budget.can_run_ps(monotonic_now()):
        command_budget.stop(
            command_budget.stop_reason or "observer_ps_command_budget_exhausted"
        )
        return fail(
            AttributionState.UNAVAILABLE,
            command_budget.stop_reason or "observer ps budget exhausted",
            step_2_pgid=client_pgid,
            step_3=step_3,
            step_5=step_5,
            identity_snapshots=identities,
        )
    topo_out = run_ps(step_5)
    if topo_out is None:
        reason = "topology snapshot failed"
        if command_budget is not None and command_budget.stop_reason:
            reason = command_budget.stop_reason
        return fail(
            AttributionState.UNAVAILABLE,
            reason,
            step_2_pgid=client_pgid,
            step_3=step_3,
            step_5=step_5,
            identity_snapshots=identities,
        )
    try:
        topology = _parse_topology(topo_out)
    except _BoundedParseError as exc:
        return fail(
            AttributionState.ERROR,
            str(exc),
            step_2_pgid=client_pgid,
            step_3=step_3,
            step_5=step_5,
            identity_snapshots=identities,
        )
    topo_by_pid = {row.pid: row for row in topology}

    step_4_pids: list[int] = []
    for pid, raw_comm, discovery_norm in nix_candidates:
        if pid == client_pid:
            continue
        if command_budget is not None and not command_budget.can_run_ps(monotonic_now()):
            command_budget.stop(
                command_budget.stop_reason or "observer_ps_command_budget_exhausted"
            )
            return fail(
                AttributionState.UNAVAILABLE,
                command_budget.stop_reason or "observer ps budget exhausted",
                step_2_pgid=client_pgid,
                step_3=step_3,
                step_4=step_4_pids,
                step_5=step_5,
                identity_snapshots=identities,
            )
        step_4_pids.append(pid)
        out = run_ps(["ps", "-p", str(pid), "-o", BOUNDED_PS_IDENTITY], required=True)
        if out is None:
            reason = "nix candidate disappeared"
            if command_budget is not None and command_budget.stop_reason:
                reason = command_budget.stop_reason
            return fail(
                AttributionState.UNAVAILABLE,
                reason,
                step_2_pgid=client_pgid,
                step_3=step_3,
                step_4=step_4_pids,
                step_5=step_5,
                identity_snapshots=identities,
            )
        fields = _parse_bounded_line(out.strip(), with_args=True)
        if fields is None:
            return fail(
                AttributionState.ERROR,
                "incomplete nix candidate identity query",
                step_2_pgid=client_pgid,
                step_3=step_3,
                step_4=step_4_pids,
                step_5=step_5,
                identity_snapshots=identities,
            )
        if fields.pid != pid:
            return fail(
                AttributionState.REFUSED,
                "per-pid response pid mismatch",
                pid_reuse=True,
                step_2_pgid=client_pgid,
                step_3=step_3,
                step_4=step_4_pids,
                step_5=step_5,
                identity_snapshots=identities,
            )

        # 023500Z: local identity failure on a non-token candidate must not abort
        # the poll before later daemons are args-queried. Token-bearing identity
        # failure stays fail-closed (associated-daemon class).
        def _refuse_token_bearer_or_exclude(note: str) -> BoundedSampleResult | None:
            if drv_token and drv_token in fields.args:
                return fail(
                    AttributionState.REFUSED,
                    note,
                    pid_reuse=True,
                    step_2_pgid=client_pgid,
                    step_3=step_3,
                    step_4=step_4_pids,
                    step_5=step_5,
                    identity_snapshots=identities,
                )
            # Non-token: keep args row for process-shape; do not associate.
            args_queried_rows[pid] = _fields_to_row(fields)
            return None

        args_norm, args_canonical = recover_canonical_nix_executable(
            comm=fields.comm, args=fields.args
        )
        if args_norm != discovery_norm:
            refused = _refuse_token_bearer_or_exclude(
                "discovery comm drift from args query"
            )
            if refused is not None:
                return refused
            continue
        _disc_norm, discovery_canonical = recover_canonical_nix_executable(
            comm=raw_comm, args=""
        )
        if discovery_canonical is not None:
            if args_canonical is None or discovery_canonical != args_canonical:
                refused = _refuse_token_bearer_or_exclude(
                    "discovery canonical path drift from post-topology args query"
                )
                if refused is not None:
                    return refused
                continue
        topo = topo_by_pid.get(pid)
        if topo is not None and (topo.uid != fields.uid or topo.lstart != fields.lstart):
            refused = _refuse_token_bearer_or_exclude(
                "topology uid/lstart drift from post-topology args identity"
            )
            if refused is not None:
                return refused
            continue
        if topo is not None:
            _topo_norm, topo_canonical = recover_canonical_nix_executable(
                comm=topo.comm, args=""
            )
            # When topology ``comm`` is itself a fully canonical store executable,
            # require exact path equality with discovery (when known) and args.
            if topo_canonical is not None:
                if args_canonical is None or topo_canonical != args_canonical:
                    refused = _refuse_token_bearer_or_exclude(
                        "topology canonical path drift from post-topology args identity"
                    )
                    if refused is not None:
                        return refused
                    continue
                if (
                    discovery_canonical is not None
                    and topo_canonical != discovery_canonical
                ):
                    refused = _refuse_token_bearer_or_exclude(
                        "topology canonical path drift from discovery"
                    )
                    if refused is not None:
                        return refused
                    continue
        ident = _identity_of(fields)
        if args_canonical is None or ident.canonical_executable_path is None:
            # Store-path workers must recover a full canonical path for exact checks.
            if raw_comm.startswith("/nix/store/") or fields.comm.startswith("/nix/store/"):
                refused = _refuse_token_bearer_or_exclude(
                    "missing canonical executable path after topology"
                )
                if refused is not None:
                    return refused
                continue
        if pid in priors:
            poll_prior = priors[pid]
            if poll_prior.canonical_executable_path is not None:
                if not exact_full_canonical_identity_equal(poll_prior, ident):
                    refused = _refuse_token_bearer_or_exclude(
                        "identity revalidation failed"
                    )
                    if refused is not None:
                        return refused
                    continue
            elif _identity_conflict(poll_prior, ident):
                refused = _refuse_token_bearer_or_exclude(
                    "identity revalidation failed"
                )
                if refused is not None:
                    return refused
                continue
        rows_by_pid[pid] = _fields_to_row(fields)
        args_queried_rows[pid] = rows_by_pid[pid]
        identities[pid] = ident

    associated_daemon_pid: int | None = None
    if drv_token:
        matches = _daemon_token_candidates(
            rows_by_pid,
            client_pid=client_pid,
            client_pgid=client_pgid,
            drv_token=drv_token,
        )
        if len(matches) > 1:
            return fail(
                AttributionState.REFUSED,
                "multiple drv-token daemon candidates",
                step_2_pgid=client_pgid,
                step_3=step_3,
                step_4=step_4_pids,
                step_5=step_5,
                identity_snapshots=identities,
            )
        if len(matches) == 0:
            # 034500Z: retain args-queried rows so process-shape can record
            # drv_token_present_in_argv; association stays fail-closed.
            return fail(
                AttributionState.UNAVAILABLE,
                "no drv-token daemon candidate",
                rows=[args_queried_rows[pid] for pid in sorted(args_queried_rows)],
                step_2_pgid=client_pgid,
                step_3=step_3,
                step_4=step_4_pids,
                step_5=step_5,
                identity_snapshots=identities,
            )
        associated_daemon_pid = matches[0].pid
        if associated_daemon_pid not in topo_by_pid:
            return fail(
                AttributionState.UNAVAILABLE,
                "associated daemon missing from topology snapshot",
                step_2_pgid=client_pgid,
                step_3=step_3,
                step_4=step_4_pids,
                step_5=step_5,
                daemon_pid=associated_daemon_pid,
                identity_snapshots=identities,
            )
        daemon_ident = identities[associated_daemon_pid]
        # P3 portability: basename-only associated daemons (no recoverable store
        # path) are fail-closed here. Does not block the pinned Darwin D9c package:
        # preserved 170000Z discovery recorded the full store executable path.
        if daemon_ident.canonical_executable_path is None:
            return fail(
                AttributionState.REFUSED,
                "associated daemon missing canonical executable path",
                pid_reuse=True,
                step_2_pgid=client_pgid,
                step_3=step_3,
                step_4=step_4_pids,
                step_5=step_5,
                daemon_pid=associated_daemon_pid,
                identity_snapshots=identities,
            )

    topo_client_pids = {row.pid for row in topology if row.pgid == client_pgid}
    client_pgid_members = group_pids | topo_client_pids

    complete: set[int] = set(client_pgid_members)
    daemon_desc: list[int] = []
    if associated_daemon_pid is not None:
        daemon_desc = [
            pid
            for pid in _descendant_pids(associated_daemon_pid, topology)
            if pid != associated_daemon_pid
        ]
        complete.update(daemon_desc)
        complete.add(associated_daemon_pid)

    for pid in sorted(complete):
        if pid in rows_by_pid:
            continue
        topo = topo_by_pid.get(pid)
        if topo is None:
            continue
        rows_by_pid[pid] = _fields_to_row(
            _BoundedFields(
                topo.pid, topo.ppid, topo.pgid, topo.uid, topo.lstart, topo.comm, ""
            )
        )
        identities[pid] = _identity_of(topo)

    final_rows = [rows_by_pid[pid] for pid in sorted(rows_by_pid) if pid in complete]
    return BoundedSampleResult(
        rows=final_rows,
        worst_state=AttributionState.OK,
        discovery_trace=BoundedDiscoveryTrace(
            step_1_command=step_1,
            nix_candidates=trace_candidates,
            step_2_client_pgid=client_pgid,
            step_3_command=step_3,
            step_4_nix_args_pids=step_4_pids,
            step_5_topology_command=step_5,
            associated_daemon_pid=associated_daemon_pid,
            daemon_descendant_pids=daemon_desc,
            complete_tree_pids=sorted(complete),
        ),
        identity_snapshots=dict(identities),
        budget_telemetry=budget_telemetry(),
    )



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
    *,
    comm_filter=_daemon_comm,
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
        if not comm_filter(row.comm):
            continue
        if drv_token in row.args:
            out.append(row)
    return out


def _observe_tree(
    client_pid: int,
    ps_rows: Sequence[PsRow],
    *,
    drv_token: str | None,
    daemon_filter,
) -> TreeObservation:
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

    candidates = _token_daemon_candidates(
        ps_rows, client_pid, drv_token, comm_filter=daemon_filter
    )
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

    complete |= _builder_descendants(daemon.pid, ps_rows)
    return TreeObservation(
        peak_nproc_client_pgid=len(client_pids),
        peak_nproc_complete_tree=len(complete),
        worst_state=AttributionState.OK,
        client_pgid=client.pgid,
        complete_tree_pids=frozenset(complete),
        observed_daemon_pids=frozenset({daemon.pid}),
        associated_daemon_pid=daemon.pid,
    )


def observe_nix_build_tree(
    client_pid: int,
    ps_rows: Sequence[PsRow],
    *,
    drv_token: str | None = None,
) -> TreeObservation:
    """Observe owned client PGID plus externally parented daemon/builder association."""
    return _observe_tree(client_pid, ps_rows, drv_token=drv_token, daemon_filter=_daemon_comm)


def observe_nix_build_tree_bounded(
    client_pid: int,
    ps_rows: Sequence[PsRow],
    *,
    drv_token: str | None = None,
) -> TreeObservation:
    return _observe_tree(client_pid, ps_rows, drv_token=drv_token, daemon_filter=is_nix_worker_comm)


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


def plan_owned_client_cancel_bounded(
    client_pid: int,
    ps_rows: Sequence[PsRow],
    *,
    drv_token: str | None = None,
) -> CancelPlan:
    obs = observe_nix_build_tree_bounded(client_pid, ps_rows, drv_token=drv_token)
    client_members = _client_pgid_rows(client_pid, ps_rows)
    signal_pids = {r.pid for r in client_members}

    token_matched: set[int] = set()
    if drv_token:
        for row in ps_rows:
            if (
                drv_token in row.args
                and row.pid not in signal_pids
                and effective_normalized_nix_comm(comm=row.comm, args=row.args)
                    is not None
            ):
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
    try:
        out = subprocess.check_output(
            ["ps", "-ax", "-o", "pid=,ppid=,pgid=,comm=,args="],
            text=True,
            stderr=subprocess.DEVNULL,
        )
    except (subprocess.CalledProcessError, FileNotFoundError):
        return []
    return parse_ps_rows(["PID PPID PGID COMM ARGS", *out.splitlines()])


def make_complete_tree_process_cap_observer(
    drv_token: str,
    *,
    supervision_deadlines: object,
    observer_session: object | None = None,
    monotonic_now: Callable[[], float] = time.monotonic,
):
    if supervision_deadlines is None:
        raise ValueError("supervision_deadlines is required")
    from agent_supervisor import ProcessCapSample

    prior_identities: dict[int, ProcessIdentitySnapshot] = {}
    session = observer_session
    if supervision_deadlines is not None and session is None:
        from d9c_subprocess_budget import ObserverSession

        session = ObserverSession.start(monotonic_now=monotonic_now)

    def observer(client_pid: int) -> ProcessCapSample:
        nonlocal prior_identities
        priors = prior_identities if prior_identities else None
        command_budget = None
        if supervision_deadlines is not None:
            from d9c_subprocess_budget import ObserverCommandBudget

            command_budget = ObserverCommandBudget.from_deadlines(
                supervision_deadlines,
                session=session,
                monotonic_now=monotonic_now,
            )
        sample = sample_ps_rows_bounded(
            client_pid,
            drv_token=drv_token,
            prior_identities=priors,
            command_budget=command_budget,
            monotonic_now=monotonic_now,
        )
        if sample.worst_state != AttributionState.OK:
            return ProcessCapSample(
                count=len(sample.rows),
                stop_reason=f"attribution-{sample.worst_state.value}",
            )
        prior_identities = dict(sample.identity_snapshots)
        obs = observe_nix_build_tree_bounded(client_pid, sample.rows, drv_token=drv_token)
        if obs.worst_state == AttributionState.OK:
            return ProcessCapSample(count=obs.peak_nproc_complete_tree)
        return ProcessCapSample(
            count=obs.peak_nproc_complete_tree,
            stop_reason=f"attribution-{obs.worst_state.value}",
        )

    return observer
