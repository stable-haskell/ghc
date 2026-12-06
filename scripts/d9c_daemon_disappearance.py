#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Prove recorded daemon-owned external builder PIDs disappeared (operator P0-03).

Non-live helper: does not signal Nix daemons. The prove set is the immutable
union of bound cancel-plan builder identities and every PID observed across the
complete polling history. Missing trustworthy priors, live matches, identity
reuse, or unverifiable observations never yield gone=True.

Only positively verified absence of every PID in that set may prove gone.
This proves recorded daemon-owned builder-set disappearance only — not full
daemon-tree disappearance (v4 P0-03 remains open until separately proven).
"""
from __future__ import annotations

import os
import subprocess
from dataclasses import dataclass
from enum import Enum
from typing import Callable, Mapping

from nix_tree_attribution import normalize_nix_comm


class PidLiveness(str, Enum):
    """Truthful tri-state process observation."""

    ALIVE = "alive"
    ABSENT = "absent"
    UNVERIFIABLE = "unverifiable"


@dataclass(frozen=True)
class BuilderIdentity:
    pid: int
    lstart: str
    uid: int
    comm: str


@dataclass(frozen=True)
class DaemonDisappearanceProof:
    gone: bool | None
    status: str
    pid_reuse_detected: bool = False
    still_present: tuple[int, ...] = ()
    unverifiable_pids: tuple[int, ...] = ()


def canonicalize_builder_comm(raw: str) -> str:
    """Shared production canonical form for prior and observed builder commands."""
    normalized = normalize_nix_comm(raw)
    return normalized if normalized is not None else raw


def builder_identities_match(prior: BuilderIdentity, current: BuilderIdentity) -> bool:
    """Compare identities after shared command canonicalization."""
    return (
        current.pid == prior.pid
        and current.lstart == prior.lstart
        and current.uid == prior.uid
        and canonicalize_builder_comm(current.comm)
        == canonicalize_builder_comm(prior.comm)
    )


# Note [B3 disappearance single pass]: the no-such-process needles are
# module constants so every ps-stderr probe is one lowered scan with O(1)
# needle membership; the proof loop below is a single O(N) pass with dict
# lookups only (no list membership, no repeated walks).
_NO_SUCH_PROCESS_NEEDLES = ("no such process", "no such proc")


def _stderr_positively_no_such_process(stderr: str) -> bool:
    text = stderr.lower()
    return any(needle in text for needle in _NO_SUCH_PROCESS_NEEDLES)


def observe_pid_liveness(pid: int) -> PidLiveness:
    """Observe whether a PID is alive, verified-absent, or unverifiable.

    Positively verified absence uses ProcessLookupError from kill(pid, 0).
    CalledProcessError from auxiliary probes is never treated as ABSENT unless
    stderr positively reports no-such-process; bare command failure is
    UNVERIFIABLE. PermissionError / generic OSError / missing tools are
    UNVERIFIABLE (except EPERM on kill(0), which means the process exists).
    """
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return PidLiveness.ABSENT
    except PermissionError:
        # POSIX: EPERM on kill(0) means the process exists but signal is denied.
        return PidLiveness.ALIVE
    except OSError:
        return PidLiveness.UNVERIFIABLE
    return PidLiveness.ALIVE


def observe_pid_liveness_via_ps(pid: int) -> PidLiveness:
    """Optional ps-based observation; CalledProcessError is never auto-ABSENT."""
    try:
        completed = subprocess.run(
            ["ps", "-p", str(pid), "-o", "pid="],
            capture_output=True,
            text=True,
            check=False,
        )
    except FileNotFoundError:
        return PidLiveness.UNVERIFIABLE
    except PermissionError:
        return PidLiveness.UNVERIFIABLE
    except OSError:
        return PidLiveness.UNVERIFIABLE

    if completed.returncode == 0:
        if completed.stdout.strip():
            return PidLiveness.ALIVE
        # Empty stdout with success is not a positive no-such-process proof.
        return PidLiveness.UNVERIFIABLE

    # Non-zero: only ABSENT when stderr positively reports no such process.
    if _stderr_positively_no_such_process(completed.stderr or ""):
        return PidLiveness.ABSENT
    return PidLiveness.UNVERIFIABLE


def default_identity_of(pid: int) -> BuilderIdentity | None:
    """Lookup identity; command failure returns None (prove treats as unverifiable)."""
    try:
        completed = subprocess.run(
            ["ps", "-p", str(pid), "-o", "pid=,lstart=,uid=,comm="],
            capture_output=True,
            text=True,
            check=False,
        )
    except (FileNotFoundError, PermissionError, OSError):
        return None
    if completed.returncode != 0:
        # Never infer absence-of-identity from bare CalledProcessError semantics.
        return None
    line = completed.stdout.strip()
    if not line:
        return None
    parts = line.split()
    if len(parts) < 7:
        return None
    try:
        parsed_pid = int(parts[0])
        uid = int(parts[-2])
    except ValueError:
        return None
    lstart = " ".join(parts[1:-2])
    comm = canonicalize_builder_comm(parts[-1])
    return BuilderIdentity(pid=parsed_pid, lstart=lstart, uid=uid, comm=comm)


def builder_identity_from_mapping(raw: Mapping[str, object]) -> BuilderIdentity | None:
    try:
        return BuilderIdentity(
            pid=int(raw["pid"]),
            lstart=str(raw["lstart"]),
            uid=int(raw["uid"]),
            comm=canonicalize_builder_comm(str(raw["comm"])),
        )
    except (KeyError, TypeError, ValueError):
        return None


def proof_pid_set(
    *,
    recorded_identity_pids: frozenset[int] | set[int],
    observer_history_pids: frozenset[int] | set[int] | None = None,
) -> frozenset[int]:
    """Immutable union of bound identities and complete polling-history PIDs."""
    combined = set(int(pid) for pid in recorded_identity_pids)
    if observer_history_pids is not None:
        combined.update(int(pid) for pid in observer_history_pids)
    return frozenset(combined)


def prove_recorded_external_builder_pids_gone(
    external_pids: frozenset[int] | set[int],
    *,
    identity_priors: Mapping[int, BuilderIdentity],
    pid_liveness: Callable[[int], PidLiveness],
    identity_of: Callable[[int], BuilderIdentity | None],
    plan_bound: bool,
    observer_history_pids: frozenset[int] | set[int] | None = None,
) -> DaemonDisappearanceProof:
    """Prove every PID in the identity∪history set is verified absent.

    Unbound / empty plans are indeterminate (gone is not True). Missing priors,
    still-alive matching identities, identity reuse, and unverifiable
    observations never yield gone=True. Only verified ABSENT for every member
    of the proof set may yield gone=True.
    """
    if not plan_bound:
        return DaemonDisappearanceProof(
            gone=None,
            status="cancel_plan_unbound",
        )

    proof_pids = proof_pid_set(
        recorded_identity_pids=external_pids,
        observer_history_pids=observer_history_pids,
    )
    ordered = tuple(sorted(proof_pids))
    if not ordered:
        return DaemonDisappearanceProof(
            gone=None,
            status="cancel_plan_empty",
        )

    # Note [B3 disappearance proof single pass]: identity_priors is a
    # Mapping, so both the missing-prior filter and the per-pid fetch below
    # are O(1) dict lookups; the loop body is one pass with list appends.
    missing_priors = tuple(pid for pid in ordered if pid not in identity_priors)
    if missing_priors:
        return DaemonDisappearanceProof(
            gone=False,
            status="missing_identity_priors",
            still_present=missing_priors,
        )

    still_present: list[int] = []
    unverifiable: list[int] = []
    reuse = False
    for pid in ordered:
        state = pid_liveness(pid)
        if state is PidLiveness.UNVERIFIABLE:
            unverifiable.append(pid)
            continue
        if state is PidLiveness.ABSENT:
            continue
        if state is not PidLiveness.ALIVE:
            unverifiable.append(pid)
            continue
        prior = identity_priors[pid]
        try:
            current = identity_of(pid)
        except (PermissionError, OSError, FileNotFoundError):
            unverifiable.append(pid)
            continue
        except Exception:
            unverifiable.append(pid)
            continue
        if current is None:
            unverifiable.append(pid)
            continue
        if builder_identities_match(prior, current):
            still_present.append(pid)
            continue
        # Identity reuse: prior is not verified absent; do not treat as gone.
        reuse = True
        still_present.append(pid)

    if unverifiable:
        return DaemonDisappearanceProof(
            gone=None,
            status="pid_liveness_unverifiable",
            pid_reuse_detected=reuse,
            still_present=tuple(still_present),
            unverifiable_pids=tuple(unverifiable),
        )
    if still_present:
        return DaemonDisappearanceProof(
            gone=False,
            status=(
                "pid_reuse_blocks_gone"
                if reuse
                else "external_builder_still_present"
            ),
            pid_reuse_detected=reuse,
            still_present=tuple(still_present),
        )
    return DaemonDisappearanceProof(
        gone=True,
        status="all_recorded_daemon_owned_builders_absent",
        pid_reuse_detected=False,
    )
