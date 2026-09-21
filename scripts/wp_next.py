#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""List wave-plan work packages that are not blocked (ADR 0014 / W0.1).

Makefile target `wp-next` is owned by W0.3; until that lands, run:
  python3 scripts/wp_next.py
"""
from __future__ import annotations

import json
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
state = json.loads((ROOT / "state/goal-state.json").read_text(encoding="utf-8"))
wp = state.get("work_packages") or {}
packages = wp.get("packages") or []

doneish = {"integrated", "done", "complete", "accepted"}
running = {"running", "drafting", "mapping", "ready", "review"}

print(f"{'ID':<10} {'STATE':<12} BLOCKS")
unblocked = []
for p in packages:
    pid = p.get("id", "?")
    st = p.get("state", "?")
    blocks = p.get("blocks") or []
    # A block is cleared when the named WP is doneish or absent from the graph.
    by_id = {x.get("id"): x for x in packages}
    pending = []
    for b in blocks:
        other = by_id.get(b)
        if other is None or other.get("state") in doneish:
            continue
        pending.append(b)
    flag = "UNBLOCKED" if not pending and st not in doneish else ("WAITING" if pending else st.upper())
    print(f"{pid:<10} {st:<12} {','.join(pending) or '-'}  [{flag}]")
    if not pending and st not in doneish:
        unblocked.append(pid)

print("---")
if unblocked:
    print("NEXT " + " ".join(unblocked))
else:
    print("No unblocked work packages.")
