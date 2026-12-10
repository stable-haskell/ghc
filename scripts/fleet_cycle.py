#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Single-command wave wakeup compound helper: harvest, ingest, status."""

from __future__ import annotations

import argparse
import json
import os
import shutil
import subprocess
import sys
import xml.etree.ElementTree as ET
from pathlib import Path
from typing import Any, Dict, List

REPO = Path(__file__).resolve().parents[1]
QUEUE_JSON = Path("/tmp/jvm-ghc-events/remote-queue.json")
FLEET_STATUS = REPO / ".build/fleet/status.json"
HOST_DIR = {
    "aarch64-darwin-3.lan": ("d3", 1),
    "aarch64-darwin-4.lan": ("d4", 2),
    "aarch64-darwin-5.lan": ("d5", 3),
}


def _run(cmd: List[str], timeout: int = 300) -> subprocess.CompletedProcess[str]:
    return subprocess.run(cmd, cwd=REPO, text=True, capture_output=True, timeout=timeout)


def _prune_dead_locks() -> List[str]:
    removed: List[str] = []
    live = _run(["pgrep", "-f", "muse exec"], timeout=10).stdout.strip()
    if live:
        return removed
    for lock in (REPO / ".git/worktrees").glob("slot-*/index.lock"):
        try:
            lock.unlink()
            removed.append(lock.parent.name)
        except OSError:
            pass
    return removed


def _discover_unmerged_branches(prefix: str) -> List[str]:
    out = _run(["git", "for-each-ref", "--format=%(refname:short)", f"refs/heads/{prefix}*"], timeout=30).stdout
    branches: List[str] = []
    for raw in out.splitlines():
        b = raw.strip()
        if not b:
            continue
        cnt = _run(["git", "rev-list", "--count", f"master..{b}"], timeout=10).stdout.strip()
        if cnt.isdigit() and int(cnt) > 0:
            branches.append(b)
    return sorted(branches)


def collect_ready_pixel_runs(apply: bool = False) -> List[Dict[str, Any]]:
    if not QUEUE_JSON.is_file():
        return []
    qdata = json.loads(QUEUE_JSON.read_text(encoding="utf-8"))
    jobs = qdata if isinstance(qdata, list) else qdata.get("jobs", [])
    groups: Dict[tuple[str, str], List[Dict[str, Any]]] = {}
    for j in jobs:
        name = str(j.get("label") or j.get("name") or "")
        for variant in ("temurin-jar", "graal-jar"):
            prefix = f"pixel-{variant}-normal-shard-"
            if prefix in name:
                tail = name.split(prefix, 1)[1]
                parts = tail.split("-", 2)
                if len(parts) == 3:
                    k_s, n_s, rev = parts
                    groups.setdefault((variant, rev), []).append({**j, "k": int(k_s), "n": int(n_s)})
    results: List[Dict[str, Any]] = []
    seen_variants: set[str] = set()
    for (variant, rev), items in sorted(groups.items(), key=lambda x: max(i.get("id", "") for i in x[1]), reverse=True):
        if variant in seen_variants:
            continue
        expected = items[0]["n"]
        if len({i["k"] for i in items}) < expected:
            continue
        if any(i.get("status") in ("running", "queued", "cancelled") for i in items):
            continue
        if any(float(i.get("finished_at") or 0) - float(i.get("started_at") or 0) < 120 for i in items):
            continue
        seen_variants.add(variant)
        stamp = REPO / ".build" / f"pixel-ingested-{variant}-{rev}"
        if stamp.exists():
            continue
        rec: Dict[str, Any] = {"variant": variant, "rev": rev, "shards": expected, "ingested": False}
        if not apply:
            results.append(rec)
            continue
        out_dir = REPO / ".build" / f"pixel-collect-{rev[:9]}-{variant}"
        out_dir.mkdir(parents=True, exist_ok=True)
        xmls: List[Path] = []
        ok = True
        for item in sorted(items, key=lambda x: x["k"]):
            host = str(item.get("assigned_host") or item.get("assigned") or item.get("host") or "")
            tag, idx = HOST_DIR.get(host, ("", item["k"]))
            rdir = f"/private/tmp/jvm-ghc-{tag}-clean/pixel-out/{variant}-shard-{idx}"
            sdir = out_dir / f"shard-{item['k']}"
            sdir.mkdir(parents=True, exist_ok=True)
            for fname in ("junit.xml", "summary.txt"):
                r2 = _run(["scp", "-p", "-o", "BatchMode=yes", "-o", "IdentityAgent=none", "-o", "ConnectTimeout=10",
                           f"{host}:{rdir}/{fname}", str(sdir / fname)], timeout=120)
                if r2.returncode != 0 and fname == "junit.xml":
                    ok = False
            jx = sdir / "junit.xml"
            started = float(item.get("started_at") or 0)
            if not jx.is_file() or jx.stat().st_size < 100 or (started and jx.stat().st_mtime + 60 < started):
                ok = False
            else:
                xmls.append(jx)
        if ok and len(xmls) == expected:
            cmd = [
                sys.executable, str(REPO / "scripts/pixel_auto_ingest.py"),
                "--host", "local", "--variant", variant, "--way", "normal",
                "--commit", rev, "--local-dir", str(out_dir),
            ]
            for x in xmls:
                cmd += ["--shard-xml", str(x)]
            ir = _run(cmd, timeout=900)
            rec["ingest_rc"] = ir.returncode
            rec["ingest_tail"] = (ir.stdout + ir.stderr).splitlines()[-3:]
            if ir.returncode == 0:
                rec["ingested"] = True
                stamp.write_text("ok\n", encoding="utf-8")
        results.append(rec)
    return results


def main(argv: List[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Compound wave harvest, shard ingest & status summary.")
    ap.add_argument("--collect-pixel", action="store_true")
    ap.add_argument("--harvest-fleet", action="store_true")
    ap.add_argument("--branch-prefix", default="w271-")
    ap.add_argument("--enqueue-remote", action="store_true")
    args = ap.parse_args(argv)

    removed_locks = _prune_dead_locks()
    pixel_res = collect_ready_pixel_runs(apply=args.collect_pixel)
    harvest_res: Dict[str, Any] = {}
    branches = _discover_unmerged_branches(args.branch_prefix) if args.harvest_fleet else []
    if branches:
        cmd = [sys.executable, str(REPO / "scripts/fleet_harvest.py")]
        for b in branches:
            cmd += ["--branch", b]
        if args.enqueue_remote:
            cmd.append("--auto-enqueue-remote")
        hr = _run(cmd, timeout=1200)
        harvest_res = {"branches": branches, "rc": hr.returncode, "tail": (hr.stdout or hr.stderr).splitlines()[-25:]}
    elif args.harvest_fleet:
        harvest_res = {"branches": [], "rc": 0, "tail": ["no unmerged branches matching prefix"]}
    head = _run(["git", "rev-parse", "--short", "HEAD"], timeout=10).stdout.strip()
    df = _run(["df", "-h", "."], timeout=10).stdout.splitlines()[-1]
    print(json.dumps({
        "head": head,
        "removed_locks": removed_locks,
        "pixel": pixel_res,
        "harvest": harvest_res,
        "disk": df,
    }, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
