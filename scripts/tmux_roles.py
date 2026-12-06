#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Named tmux pane role registry and resolver (stdlib only).

Avoids hardcoding fragile tmux pane IDs (``%2``, ``%37``) or window/pane
indices. Each long-lived agent pane is tagged with a persistent tmux pane
user option ``@jvm_ghc_role`` (never overwritten by shell prompts or TUI
title escapes) plus a matching ``pane_title``:

- ``jvm-ghc-neon-supervisor`` (aliases: ``neon-supervisor``, ``supervisor``, ``tier1``)
- ``jvm-ghc-hydrogen-coordinator`` (aliases: ``hydrogen-coordinator``, ``coordinator``, ``tier2``)

Usage::

    python3 scripts/tmux_roles.py list
    python3 scripts/tmux_roles.py tag %2 jvm-ghc-neon-supervisor
    python3 scripts/tmux_roles.py resolve jvm-ghc-hydrogen-coordinator
"""

from __future__ import annotations

import argparse
import re
import subprocess
import sys

OPTION_NAME = "@jvm_ghc_role"

ROLE_SUPERVISOR = "jvm-ghc-neon-supervisor"
ROLE_COORDINATOR = "jvm-ghc-hydrogen-coordinator"

ROLE_ALIASES = {
    "jvm-ghc-neon-supervisor": ROLE_SUPERVISOR,
    "neon-supervisor": ROLE_SUPERVISOR,
    "neon": ROLE_SUPERVISOR,
    "supervisor": ROLE_SUPERVISOR,
    "tier1": ROLE_SUPERVISOR,
    "jvm-ghc-hydrogen-coordinator": ROLE_COORDINATOR,
    "hydrogen-coordinator": ROLE_COORDINATOR,
    "hydrogen": ROLE_COORDINATOR,
    "coordinator": ROLE_COORDINATOR,
    "tier2": ROLE_COORDINATOR,
}

_PANE_ID_RE = re.compile(r"^%[0-9]+$")
_ROLE_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{0,63}$")


def canonical_role(role: str) -> str:
    """Normalize known role aliases; return stripped valid role or empty str."""
    raw = str(role or "").strip()
    if not raw:
        return ""
    low = raw.lower()
    if low in ROLE_ALIASES:
        return ROLE_ALIASES[low]
    return raw if _ROLE_RE.match(raw) else ""


def _run_tmux(args: list[str], timeout_s: float = 5.0) -> tuple[int, str]:
    try:
        proc = subprocess.run(
            ["tmux", *args],
            capture_output=True,
            text=True,
            timeout=timeout_s,
            check=False,
        )
        return proc.returncode, proc.stdout
    except (OSError, subprocess.TimeoutExpired):
        return 1, ""


def parse_pane_listing(output: str) -> list[dict[str, str]]:
    """Parse ``tmux list-panes -a -F '#{pane_id}\\t#{@jvm_ghc_role}\\t#{pane_title}\\t#{session_name}:#{window_index}.#{pane_index}'``."""
    panes: list[dict[str, str]] = []
    for line in str(output or "").splitlines():
        if not line.strip():
            continue
        parts = line.split("\t")
        pane_id = parts[0].strip() if len(parts) > 0 else ""
        if not _PANE_ID_RE.match(pane_id):
            continue
        panes.append({
            "pane_id": pane_id,
            "role": parts[1].strip() if len(parts) > 1 else "",
            "title": parts[2].strip() if len(parts) > 2 else "",
            "addr": parts[3].strip() if len(parts) > 3 else "",
        })
    return panes


def list_panes(timeout_s: float = 5.0) -> list[dict[str, str]]:
    rc, out = _run_tmux(
        [
            "list-panes", "-a", "-F",
            f"#{{pane_id}}\t#{{{OPTION_NAME}}}\t#{{pane_title}}\t"
            "#{session_name}:#{window_index}.#{pane_index}",
        ],
        timeout_s=timeout_s,
    )
    if rc != 0:
        return []
    return parse_pane_listing(out)


def resolve_pane_from_list(target: str,
                           panes: list[dict[str, str]],
                           fallback: str | None = None) -> str | None:
    """Resolve *target* (either ``%N`` or logical role name) against *panes*."""
    raw = str(target or "").strip()
    if not raw:
        return fallback
    if _PANE_ID_RE.match(raw):
        return raw
    role = canonical_role(raw)
    if not role:
        return fallback
    # Note [B3 single resolve sweep]: role-then-title used to scan
    # ``panes`` twice (each pane paying two ``canonical_role`` regex
    # evaluations per sweep). One ordered pass returns the first role hit
    # immediately -- which is exactly the two-pass winner -- and otherwise
    # remembers the first title hit; the fallback is unchanged.
    title_hit: str | None = None
    for p in panes:
        if canonical_role(p.get("role", "")) == role:
            return p["pane_id"]
        if title_hit is None and canonical_role(p.get("title", "")) == role:
            title_hit = p["pane_id"]
    return title_hit if title_hit is not None else fallback


def resolve_pane(target: str,
                 fallback: str | None = None,
                 timeout_s: float = 5.0) -> str | None:
    """Resolve a logical role name (or explicit ``%N`` pane ID) to ``%N``."""
    raw = str(target or "").strip()
    if not raw:
        return fallback
    if _PANE_ID_RE.match(raw):
        return raw
    return resolve_pane_from_list(raw, list_panes(timeout_s=timeout_s),
                                  fallback=fallback)


def tag_pane(pane_id: str, role: str, unique: bool = True) -> bool:
    """Assign ``@jvm_ghc_role`` and ``pane_title`` to *pane_id*."""
    pid = str(pane_id or "").strip()
    canon = canonical_role(role)
    if not _PANE_ID_RE.match(pid) or not canon:
        return False
    if unique:
        for existing in list_panes():
            if (existing["pane_id"] != pid
                    and canonical_role(existing.get("role", "")) == canon):
                _run_tmux(["set-option", "-p", "-u", "-t",
                           existing["pane_id"], OPTION_NAME])
    rc1, _ = _run_tmux(["set-option", "-p", "-t", pid, OPTION_NAME, canon])
    if rc1 != 0:
        return False
    _run_tmux(["select-pane", "-t", pid, "-T", canon])
    return True


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Manage named tmux pane roles (@jvm_ghc_role).")
    sub = parser.add_subparsers(dest="cmd", required=True)
    sub.add_parser("list", help="List tmux panes with @jvm_ghc_role tags")
    p_tag = sub.add_parser("tag", help="Tag a pane with a logical role")
    p_tag.add_argument("pane_id", help="Target tmux pane ID (e.g. %2)")
    p_tag.add_argument("role", help="Logical role name (e.g. jvm-ghc-neon-supervisor)")
    p_self = sub.add_parser(
        "tag-self",
        help="Tag the current pane ($TMUX_PANE) with a logical role (restore-script friendly)",
    )
    p_self.add_argument("role", help="Logical role name")
    p_res = sub.add_parser("resolve", help="Resolve a logical role to %N")
    p_res.add_argument("role", help="Logical role name or %N")
    args = parser.parse_args(argv)
    if args.cmd == "list":
        for p in list_panes():
            if p["role"]:
                print(f"{p['pane_id']}\t{p['role']}\t{p['addr']}\t{p['title']}")
        return 0
    if args.cmd == "tag":
        ok = tag_pane(args.pane_id, args.role)
        if not ok:
            print(f"error: failed to tag {args.pane_id} as {args.role}",
                  file=sys.stderr)
            return 1
        print(f"tagged {args.pane_id} -> {canonical_role(args.role)}")
        return 0
    if args.cmd == "tag-self":
        import os
        pane_id = os.environ.get("TMUX_PANE", "").strip()
        if not pane_id:
            print("error: $TMUX_PANE is not set (not inside tmux)",
                  file=sys.stderr)
            return 1
        ok = tag_pane(pane_id, args.role)
        if not ok:
            print(f"error: failed to tag {pane_id} as {args.role}",
                  file=sys.stderr)
            return 1
        print(f"tagged {pane_id} -> {canonical_role(args.role)}")
        return 0
    if args.cmd == "resolve":
        pid = resolve_pane(args.role)
        if not pid:
            print(f"error: role not found: {args.role}", file=sys.stderr)
            return 1
        print(pid)
        return 0
    return 1


if __name__ == "__main__":
    raise SystemExit(main())
