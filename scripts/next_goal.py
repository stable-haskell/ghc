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
    if active:
        if len(active) != 1:
            raise SystemExit("invalid state: more than one active goal")
        g = active[0]
        print(f"ACTIVE {g['id']} {g['goal_file']}\nPROMPT {g['prompt_file']}")
    else:
        ready = [g for g in state["goals"] if g["status"] == "ready" and deps_complete(g)]
        if not ready:
            # Also show a blocked item whose deps are complete but status wasn't advanced.
            latent = [g for g in state["goals"] if g["status"] == "blocked" and deps_complete(g)]
            if latent:
                g = latent[0]
                raise SystemExit(f"no ready goal; dependency-satisfied goal {g['id']} remains blocked and requires a reviewed state transition")
            print("No dependency-satisfied goal is ready.")
        else:
            g = sorted(ready, key=lambda x: x["id"])[0]
            print(f"NEXT {g['id']} {g['goal_file']}\nPROMPT {g['prompt_file']}")
