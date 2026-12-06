#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import argparse
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
state = json.loads((ROOT / "state/goal-state.json").read_text(encoding="utf-8"))
goals = {g["id"]: g for g in state["goals"]}

parser = argparse.ArgumentParser()
parser.add_argument("--list", action="store_true")
args = parser.parse_args()


def deps_complete(g):
    return all(goals[d]["status"] == "complete" for d in g["depends_on"])

if args.list:
    print(f"{'ID':<6} {'STATUS':<12} {'DEPENDENCIES':<20} TITLE")
    for g in state["goals"]:
        deps = ",".join(g["depends_on"]) or "-"
        blocked_reason = "" if deps_complete(g) else " (dependency blocked)"
        print(f"{g['id']:<6} {g['status']:<12} {deps:<20} {g['title']}{blocked_reason}")
else:
    active = [g for g in state["goals"] if g["status"] == "active"]
    # ADR 0014: several goals may be active. Prefer state["active_goal"] when it
    # names one of them; otherwise the lowest id.
    # Note [B3 active-goal index]: the preferred-goal lookup used to scan
    # ``active`` twice (``any`` + ``next``). One dict serves both the
    # membership test and the selection; ids are unique (``goals`` above is
    # keyed by id), so the chosen goal is identical.
    preferred = state.get("active_goal")
    if active:
        active_by_id = {g["id"]: g for g in active}
        if preferred and preferred in active_by_id:
            g = active_by_id[preferred]
        else:
            g = sorted(active, key=lambda x: x["id"])[0]
        extras = [a["id"] for a in active if a["id"] != g["id"]]
        extra = f"\nALSO_ACTIVE {' '.join(extras)}" if extras else ""
        print(f"ACTIVE {g['id']} {g['goal_file']}\nPROMPT {g['prompt_file']}{extra}")
    else:
        ready = [g for g in state["goals"] if g["status"] == "ready" and deps_complete(g)]
        if not ready:
            latent = [g for g in state["goals"] if g["status"] == "blocked" and deps_complete(g)]
            if latent:
                g = latent[0]
                raise SystemExit(
                    f"no ready goal; dependency-satisfied goal {g['id']} remains "
                    "blocked and requires a reviewed state transition"
                )
            print("No dependency-satisfied goal is ready.")
        else:
            g = sorted(ready, key=lambda x: x["id"])[0]
            print(f"NEXT {g['id']} {g['goal_file']}\nPROMPT {g['prompt_file']}")
