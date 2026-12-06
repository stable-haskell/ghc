#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Prove full daemon-owned process-tree disappearance (operator P0-03).

Non-live helper. Distinct from recorded daemon-owned *builder-set* disappearance
(Slice 3): this proof set includes the associated daemon, every daemon
descendant, and any reparented/escaped daemon-owned PID observed across the
complete polling history.

Never equates the Slice 3 builder-set with the full tree. Reuses tri-state
liveness and identity canonicalization from d9c_daemon_disappearance.
"""
from __future__ import annotations

from typing import Callable, Mapping

from d9c_daemon_disappearance import (
    BuilderIdentity,
    DaemonDisappearanceProof,
    PidLiveness,
    prove_recorded_external_builder_pids_gone,
)


def daemon_owned_process_tree_pid_set(
    *,
    associated_daemon_pid: int | None,
    daemon_descendant_pids: frozenset[int] | set[int] | list[int],
    complete_tree_pids: frozenset[int] | set[int] | list[int],
    client_pgid_member_pids: frozenset[int] | set[int] | list[int],
    prior_tree_union: frozenset[int] | set[int] | None = None,
) -> frozenset[int]:
    """Compute daemon-owned process-tree PIDs for one observation, unioned with history.

    Includes associated daemon, all daemon descendants, and every complete-tree
    PID outside the owned client PGID (covers reparented/escaped daemon-owned
    workers that remain in the historical union via prior_tree_union).
    """
    # Note [B3 tree-set single pass]: each input PID is int-normalized
    # exactly once into a set; daemon-external members come from one set
    # difference instead of a per-PID membership test interleaved with
    # inserts. Result equals the historical per-PID filter exactly.
    out: set[int] = {int(pid) for pid in (prior_tree_union or ())}
    if associated_daemon_pid is not None:
        out.add(int(associated_daemon_pid))
    out.update(int(pid) for pid in daemon_descendant_pids)
    client_members = {int(pid) for pid in client_pgid_member_pids}
    out |= {int(pid) for pid in complete_tree_pids} - client_members
    return frozenset(out)


def prove_daemon_owned_process_tree_gone(
    tree_pids: frozenset[int] | set[int],
    *,
    identity_priors: Mapping[int, BuilderIdentity],
    pid_liveness: Callable[[int], PidLiveness],
    identity_of: Callable[[int], BuilderIdentity | None],
    plan_bound: bool,
) -> DaemonDisappearanceProof:
    """Prove every daemon-owned process-tree PID is verified absent.

    Fail-closed: unbound/empty → gone is not True; missing priors, live match,
    identity reuse, or unverifiable observation → gone is not True.
    Success status is tree-specific and must not be confused with builder-set.
    """
    proof = prove_recorded_external_builder_pids_gone(
        tree_pids,
        identity_priors=identity_priors,
        pid_liveness=pid_liveness,
        identity_of=identity_of,
        plan_bound=plan_bound,
        observer_history_pids=None,
    )
    if proof.gone is True:
        return DaemonDisappearanceProof(
            gone=True,
            status="all_daemon_owned_process_tree_absent",
            pid_reuse_detected=False,
            still_present=(),
            unverifiable_pids=(),
        )
    return proof
