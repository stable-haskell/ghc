#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Project progress and live-operations cockpit renderer (WO-PROJECT-PROGRESS-DASHBOARD).

Reads ``docs/reports/project-tracks.json`` plus live repository signals
(``docs/reports/perf-history.json``, ``docs/reports/testsuite-pixel-*.json``,
``docs/reports/flag-sprawl-registry.json``, ``native-hs/*`` directory count,
``TODO.md`` checkboxes, ``git worktree list``, ``git log``) and renders three
deterministic, zero-LLM, fully offline artifacts:

- ``docs/reports/project-dashboard.html`` (self-contained, inline CSS/SVG/JS)
- ``docs/reports/PROJECT-DASHBOARD.md`` (human-readable summary table)
- ``docs/reports/project-dashboard.json`` (machine-readable snapshot)

Only the Python standard library is used. Output is deterministic: every
collection is sorted, every float is formatted to fixed precision, and the
only time-varying field is the explicit ``generated_utc`` stamp.

Usage::

    python3 scripts/render_project_dashboard.py
    python3 scripts/render_project_dashboard.py --check
    python3 scripts/render_project_dashboard.py --probe-remotes
    python3 scripts/render_project_dashboard.py --audit-breakdown
"""

from __future__ import annotations

import argparse
import datetime
import html
import json
import math
import re
import subprocess
from collections import Counter
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]

TRACKS_REL = Path("docs/reports/project-tracks.json")
HTML_REL = Path("docs/reports/project-dashboard.html")
MD_REL = Path("docs/reports/PROJECT-DASHBOARD.md")
JSON_REL = Path("docs/reports/project-dashboard.json")
REMOTES_REL = Path("docs/reports/project-live-remotes.json")
PERF_REL = Path("docs/reports/perf-history.json")
FLAG_REG_REL = Path("docs/reports/flag-sprawl-registry.json")
TODO_REL = Path("TODO.md")
NATIVE_HS_REL = Path("native-hs")

SCHEMA_VERSION = 1
PEAK_NATIVE_HS = 228
BASELINE_NATIVE_HS = 12
REMOTE_HOSTS = (
    "aarch64-darwin-1.lan",
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
)
STATUSES = ("ACTIVE", "PROD CUTOVER", "QUALIFYING", "DONE", "ISOLATED")
STATES = ("IN_FLIGHT", "READY_PARALLEL", "DEP_GATED")

# Emoji / pictograph guard: fail --check when any of these appear in output.
# (Typographic glyphs the spec mandates - chevron ›, arrow ↗, middot · -
# live outside these ranges and are allowed.)
_EMOJI_RE = re.compile(
    "["
    "\U0001F000-\U0001FAFF"
    "\u2600-\u27BF"
    "\u2B00-\u2BFF"
    "\uFE0F"
    "\u200D"
    "]"
)
_EXTERNAL_TAG_RE = re.compile(
    r"<(?:link[^>]+href|script[^>]+src)\s*=\s*[\"']https?://", re.IGNORECASE
)

_DOMAIN_RULES = (
    ("PERF", ("perf", "wave", "nofib", "bench", "geomean")),
    ("PIXEL", ("pixel", "testsuite", "runtests", "matrix")),
    ("CONSOLIDATION", ("fold", "island", "native-hs", "flag-sprawl", "q5")),
    ("CAS/IR", ("cas", "declscc", "scc", "hash", "content-address")),
    ("MULTIBACKEND", ("clr", "wasmgc", "llvm", "multibackend", "aot", "mach-o", "canon-mb")),
    ("RTS", ("rts", "thunk", "mvar", "stm", "jfr", "ccs")),
    ("STACKAGE", ("stackage", "cabal", "ghcup", "pandoc", "eco")),
)


def _run(cmd: list[str], cwd: Path | None = None, timeout: int = 10) -> str | None:
    try:
        proc = subprocess.run(
            cmd, cwd=str(cwd or REPO), capture_output=True, text=True,
            timeout=timeout,
        )
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout


def _load_json(path: Path) -> dict | list | None:
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None


def _esc(text: object) -> str:
    return html.escape(str(text), quote=True)


# ---------------------------------------------------------------------------
# Live KPI collectors
# ---------------------------------------------------------------------------

def collect_perf(repo: Path) -> dict:
    """Latest full (>=35-cell) canonical snapshot; partial A/B slices never win."""
    out: dict = {
        "warm_geomean": None, "snapshot_id": None, "paired_cells": 0,
        "lt1": 0, "lt2": 0, "cold_geomean": None, "nofib_geomean": None,
        "series": [],
    }
    data = _load_json(repo / PERF_REL)
    if not isinstance(data, dict):
        return out
    snaps = data.get("snapshots", [])
    if not isinstance(snaps, list):
        return out
    full = [
        s for s in snaps
        if isinstance(s, dict)
        and isinstance(s.get("suite_summary"), dict)
        and (s["suite_summary"].get("paired_cells") or 0) >= 35
    ]
    for s in full:
        try:
            g = float(s["suite_summary"]["geomean_warm_ratio"])
        except (TypeError, ValueError, KeyError):
            continue
        out["series"].append({"id": str(s.get("id", "")), "warm": g})
    if not full:
        return out
    last = full[-1]
    ss = last["suite_summary"]
    out["snapshot_id"] = str(last.get("id", ""))
    out["paired_cells"] = int(ss.get("paired_cells") or 0)
    try:
        out["warm_geomean"] = float(ss["geomean_warm_ratio"])
    except (TypeError, ValueError, KeyError):
        pass
    try:
        out["cold_geomean"] = float(ss.get("geomean_cold_ratio"))
    except (TypeError, ValueError):
        pass
    cells = last.get("cells", {})
    if isinstance(cells, dict):
        ratios = [
            float(v["warm_ratio"]) for v in cells.values()
            if isinstance(v, dict) and v.get("warm_ratio") is not None
        ]
        out["lt1"] = sum(1 for r in ratios if r < 1.0)
        out["lt2"] = sum(1 for r in ratios if r < 2.0)
    nofib = last.get("nofib_summary", {})
    if isinstance(nofib, dict) and nofib.get("geomean_ratio") is not None:
        try:
            out["nofib_geomean"] = float(nofib["geomean_ratio"])
        except (TypeError, ValueError):
            pass
    return out


def collect_pixel(repo: Path) -> dict:
    out: dict = {
        "stock_pass": 0, "jvm_pass": 0, "jvm_fail": 0, "jvm_blocked": 0,
        "jvm_skipped": 0, "total": 0, "parity_pct": None,
        "stock_run": None, "jvm_run": None,
    }
    files = sorted((repo / "docs" / "reports").glob("testsuite-pixel-*.json"))
    outcomes_stock: dict = {}
    outcomes_jvm: dict = {}
    for path in files:
        data = _load_json(path)
        if not isinstance(data, dict):
            continue
        for run in data.get("runs", []):
            if not isinstance(run, dict):
                continue
            rid = str(run.get("run_id", ""))
            outcomes = run.get("outcomes", {})
            if not isinstance(outcomes, dict):
                continue
            target = str(run.get("target", ""))
            way = str(run.get("way", ""))
            if target.startswith("stock") and way == "normal" and not outcomes_stock:
                outcomes_stock = outcomes
                out["stock_run"] = rid
            if target == "jvm-temurin" and way == "normal" and not outcomes_jvm:
                outcomes_jvm = outcomes
                out["jvm_run"] = rid
    if outcomes_stock:
        out["stock_pass"] = sum(1 for v in outcomes_stock.values() if v == "PASS")
    if outcomes_jvm:
        counts = Counter(outcomes_jvm.values())
        out["jvm_pass"] = int(counts.get("PASS", 0))
        out["jvm_fail"] = int(counts.get("FAIL", 0))
        out["jvm_blocked"] = int(counts.get("BLOCKED", 0))
        out["jvm_skipped"] = int(counts.get("SKIPPED", 0))
        out["total"] = len(outcomes_jvm)
    if out["stock_pass"]:
        out["parity_pct"] = 100.0 * out["jvm_pass"] / out["stock_pass"]
    return out


def collect_islands(repo: Path) -> dict:
    native = repo / NATIVE_HS_REL
    try:
        current = sum(1 for p in sorted(native.iterdir()) if p.is_dir())
    except OSError:
        current = 0
    retired = max(0, PEAK_NATIVE_HS - current)
    span = max(1, PEAK_NATIVE_HS - BASELINE_NATIVE_HS)
    return {
        "current": current, "peak": PEAK_NATIVE_HS,
        "retired_pct": 100.0 * retired / span,
    }


def collect_todo(repo: Path) -> dict:
    done = todo = 0
    try:
        text = (repo / TODO_REL).read_text(encoding="utf-8")
    except OSError:
        return {"done": 0, "total": 0, "pct": None}
    for line in text.splitlines():
        m = re.match(r"\s*[-*]\s+\[([ xX])\]", line)
        if not m:
            continue
        todo += 1
        if m.group(1).lower() == "x":
            done += 1
    return {"done": done, "total": todo,
            "pct": (100.0 * done / todo) if todo else None}


def collect_flags(repo: Path) -> dict:
    out = {"keep": 0, "retire": 0, "total": 0}
    data = _load_json(repo / FLAG_REG_REL)
    if not isinstance(data, dict):
        return out
    summary = data.get("summary", {})
    if isinstance(summary, dict):
        out["keep"] = int(summary.get("keep-user", 0)) + int(summary.get("keep-diagnostic", 0))
        out["retire"] = int(summary.get("retire-commit-default", 0)) + int(summary.get("retire-dead", 0))
        out["total"] = int(summary.get("total", out["keep"] + out["retire"]))
    return out


def collect_commits(repo: Path) -> dict:
    last12: list[dict] = []
    raw = _run(
        ["git", "log", "-n", "12", "--format=%h%x1f%ad%x1f%s",
         "--date=format:%Y-%m-%d %H:%M"],
        cwd=repo, timeout=20,
    )
    if raw:
        for line in raw.splitlines():
            parts = line.split("\x1f")
            if len(parts) != 3:
                continue
            sha, when, subject = parts
            last12.append({"sha": sha.strip(), "when": when.strip(),
                           "subject": subject.strip(),
                           "domain": infer_domain(subject)})
    day = _run(["git", "log", "--since=24 hours ago", "--oneline"],
               cwd=repo, timeout=20)
    head = _run(["git", "rev-parse", "--short=9", "HEAD"], cwd=repo, timeout=10)
    branch = _run(["git", "rev-parse", "--abbrev-ref", "HEAD"], cwd=repo, timeout=10)
    return {
        "recent": last12,
        "commits_24h": len(day.splitlines()) if day and day.strip() else 0,
        "head": (head or "").strip(),
        "branch": (branch or "").strip() or "master",
    }


def infer_domain(subject: str) -> str:
    low = subject.lower()
    for domain, keys in _DOMAIN_RULES:
        if any(k in low for k in keys):
            return domain
    return "GEN"


def collect_worktrees(repo: Path) -> list[dict]:
    raw = _run(["git", "worktree", "list", "--porcelain"], cwd=repo, timeout=20)
    if not raw:
        return []
    entries: list[dict] = []
    cur: dict = {}
    for line in raw.splitlines():
        if line.startswith("worktree "):
            if cur:
                entries.append(cur)
            cur = {"path": line[len("worktree "):].strip(), "head": "",
                   "branch": "detached"}
        elif line.startswith("HEAD "):
            cur["head"] = line[len("HEAD "):].strip()[:9]
        elif line.startswith("branch "):
            cur["branch"] = line[len("branch "):].strip().replace(
                "refs/heads/", "")
        elif line == "" and cur:
            entries.append(cur)
            cur = {}
    if cur:
        entries.append(cur)
    common_raw = _run(["git", "rev-parse", "--git-common-dir"], cwd=repo, timeout=5)
    common_root = repo.resolve()
    if common_raw and common_raw.strip():
        cpath = Path(common_raw.strip())
        if not cpath.is_absolute():
            cpath = (repo / cpath).resolve()
        if cpath.name == ".git":
            common_root = cpath.parent.resolve()
    root_str = str(common_root)
    kept = []
    for e in entries:
        p_str = e["path"]
        if "/.muse/worktrees/" in p_str or p_str.startswith(("/tmp/", "/private/tmp/")):
            continue
        try:
            rp = str(Path(p_str).resolve())
        except OSError:
            continue
        if rp == root_str:
            continue
        if rp.startswith(root_str + "/.worktrees/"):
            kept.append(e)
    # Detect live muse/build CWDs via lsof + ps (bounded, best-effort).
    ps_full = _run(["ps", "-ax", "-o", "pid=,command="], timeout=10) or ""
    ps = ps_full
    muse_prompt_by_pid: dict[str, str] = {}
    for ln in ps_full.splitlines():
        parts = ln.strip().split(None, 1)
        if len(parts) == 2 and "muse" in parts[1] and "--prompt-file" in parts[1]:
            m = re.search(r"--prompt-file\s+(\S+)", parts[1])
            if m:
                muse_prompt_by_pid[parts[0]] = Path(m.group(1)).stem
    lsof_cwds = _run(["lsof", "-a", "-d", "cwd", "-c", "muse", "-Fpn"], timeout=5) or ""
    active_cwd_task: dict[str, str] = {}
    cur_pid = ""
    for ln in lsof_cwds.splitlines():
        if ln.startswith("p"):
            cur_pid = ln[1:].strip()
        elif ln.startswith("n/"):
            cwd_p = ln[1:].strip()
            active_cwd_task[cwd_p] = muse_prompt_by_pid.get(cur_pid, "")
    now_ts = int(datetime.datetime.now(datetime.timezone.utc).timestamp())
    master_sha = (_run(["git", "rev-parse", "--short=9", "master"],
                       cwd=repo, timeout=5) or "").strip()
    rev_cache: dict[str, tuple[int | None, int | None, int | None]] = {}
    for e in kept:
        path = e["path"]
        try:
            rpath = str(Path(path).resolve())
        except OSError:
            rpath = path
        cwd_task = ""
        cwd_hit = False
        for c_path, task_name in active_cwd_task.items():
            if c_path == rpath or c_path.startswith(rpath + "/"):
                cwd_hit = True
                if task_name:
                    cwd_task = task_name
                break
        ps_hit = bool(
            path in ps and ("muse" in ps or "make" in ps or "ghc" in ps
                            or "cabal" in ps or "gradle" in ps))
        e["running"] = cwd_hit or ps_hit
        e["task"] = cwd_task
        e["isolated"] = e["branch"] in ("feat/dependent-haskell-slice1",)
        sha = e.get("head", "")
        if sha and master_sha and sha == master_sha:
            behind, ahead, commit_ts = 0, 0, now_ts
        elif sha:
            if sha not in rev_cache:
                cnt = _run(["git", "rev-list", "--left-right", "--count",
                            f"master...{sha}"], cwd=repo, timeout=4)
                b_val = a_val = ts_val = None
                if cnt and "..." not in cnt:
                    try:
                        sides = cnt.strip().split()
                        if len(sides) == 2:
                            b_val, a_val = int(sides[0]), int(sides[1])
                    except ValueError:
                        pass
                ts_raw = _run(["git", "show", "-s", "--format=%ct", sha],
                              cwd=repo, timeout=4)
                if ts_raw and ts_raw.strip().isdigit():
                    ts_val = int(ts_raw.strip())
                rev_cache[sha] = (b_val, a_val, ts_val)
            behind, ahead, commit_ts = rev_cache[sha]
        else:
            behind = ahead = commit_ts = None
        # Stale already-cherry-picked worktrees sit far behind master or >6h old;
        # do not present them as actively ready-to-merge AHEAD (+1).
        is_stale_ahead = bool(
            (ahead or 0) > 0
            and not e["running"]
            and not e["isolated"]
            and ((behind or 0) > 25 or (commit_ts is not None and now_ts - commit_ts > 21600))
        )
        e["stale"] = is_stale_ahead
        dirty = False
        if e["running"]:
            st = _run(["git", "status", "--porcelain", "-uno"],
                      cwd=Path(path), timeout=2)
            if st is not None:
                dirty = bool(st.strip())
        e["ahead"] = ahead
        e["behind"] = behind
        e["dirty"] = dirty
    kept.sort(key=lambda e: (
        0 if e.get("running") else (
            1 if ((e.get("ahead") or 0) > 0 and not e.get("stale")) else (
                2 if e.get("isolated") else (
                    3 if not e.get("stale") else 4))),
        e["path"],
    ))
    return kept


def collect_remotes(repo: Path, probe: bool,
                    cache_rel: Path = REMOTES_REL) -> dict:
    hosts = []
    cache_path = cache_rel if cache_rel.is_absolute() else repo / cache_rel
    cached = _load_json(cache_path)
    cache_map: dict = {}
    if isinstance(cached, dict) and isinstance(cached.get("hosts"), list):
        for h in cached["hosts"]:
            if isinstance(h, dict) and h.get("host"):
                cache_map[str(h["host"])] = h
    for host in REMOTE_HOSTS:
        entry = {"host": host, "state": "not probed", "detail": "",
                 "progress_pct": None, "eta": ""}
        if host in cache_map:
            entry.update({k: cache_map[host].get(k, entry.get(k))
                          for k in ("state", "detail", "progress_pct", "eta")})
        if probe:
            probed = probe_remote(repo, host)
            if probed is not None:
                entry.update(probed)
        hosts.append(entry)
    result = {"hosts": hosts, "probed": bool(probe)}
    if probe:
        try:
            cache_path.parent.mkdir(parents=True, exist_ok=True)
            cache_path.write_text(
                json.dumps(result, indent=2, sort_keys=True) + "\n",
                encoding="utf-8",
            )
        except OSError:
            pass
    return result


def probe_remote(repo: Path, host: str) -> dict | None:
    """Bounded read-only remote check; None when unreachable."""
    ssh_script = repo / "scripts" / "remote_ssh.sh"
    if not ssh_script.exists():
        return {"host": host, "state": "offline", "detail": "remote_ssh.sh missing",
                "progress_pct": None, "eta": ""}
    # Important: remote login shell may be zsh (where unmatched globs exit 1)
    # and hosts without /private/tmp/pixel-runs (e.g. darwin-4) must still exit 0
    # so _run() does not misclassify an online host as offline.
    cmd = (
        "/bin/sh -c '"
        "echo HOST_UP; "
        "ps aux | grep -E \"[r]un_full_testsuite_matrix|[r]un_ab_reeval|[r]un_nofib|[r]un_native_vs_jvm\" | head -n 2; "
        "f=$(ls -t /private/tmp/pixel-runs/*/outcomes.jsonl 2>/dev/null | head -n 1); "
        "if [ -n \"$f\" ] && [ -f \"$f\" ]; then echo PIXEL_OUT:$f:$(wc -l < \"$f\"); fi; "
        "true'"
    )
    out = _run(["timeout", "6", str(ssh_script), host, cmd], cwd=repo, timeout=9)
    if out is None or "HOST_UP" not in out:
        return {"host": host, "state": "offline", "detail": "",
                "progress_pct": None, "eta": ""}
    job_lines = []
    px_detail = ""
    pct = None
    for raw_ln in out.splitlines():
        ln = raw_ln.strip()
        if not ln or ln == "HOST_UP":
            continue
        if ln.startswith("PIXEL_OUT:"):
            parts = ln.split(":")
            if len(parts) >= 3:
                facet = Path(parts[1]).parent.name
                try:
                    n = int(parts[2].strip())
                    pct = round(min(100.0, n * 100.0 / 10796.0), 1)
                    px_detail = f"{facet}: {n:,}/10,796 ({pct:.1f}%)"
                except ValueError:
                    pass
        else:
            short = ln.split("python3 ")[-1] if "python3 " in ln else ln
            job_lines.append(short[:120])
    if not job_lines:
        return {"host": host, "state": "idle", "detail": "reachable, queue idle",
                "progress_pct": None, "eta": ""}
    detail = px_detail if ("run_full_testsuite_matrix" in " ".join(job_lines) and px_detail) else job_lines[0]
    return {"host": host, "state": "active", "detail": detail,
            "progress_pct": pct if "run_full_testsuite_matrix" in " ".join(job_lines) else None,
            "eta": ""}


# ---------------------------------------------------------------------------
# Tracks: validation + live enrichment
# ---------------------------------------------------------------------------

def load_tracks(repo: Path, tracks_rel: Path = TRACKS_REL) -> list[dict]:
    path = tracks_rel if tracks_rel.is_absolute() else repo / tracks_rel
    data = _load_json(path)
    if not isinstance(data, dict) or not isinstance(data.get("tracks"), list):
        raise ValueError("project-tracks.json must hold {schema_version, tracks[]}")
    if data.get("schema_version") != SCHEMA_VERSION:
        raise ValueError("project-tracks.json schema_version must be 1")
    return data["tracks"]


def validate_tracks(tracks: list[dict]) -> list[str]:
    errors = []
    seen: set[str] = set()
    for i, t in enumerate(tracks):
        where = t.get("id", f"index {i}") if isinstance(t, dict) else f"index {i}"
        if not isinstance(t, dict):
            errors.append(f"{where}: track must be an object")
            continue
        for key in ("id", "title", "status", "engine_pct", "prod_pct",
                    "evidence", "blocker", "missing_to_100"):
            if key not in t:
                errors.append(f"{where}: missing {key}")
        tid = t.get("id")
        if tid in seen:
            errors.append(f"{tid}: duplicate track id")
        seen.add(tid)
        if t.get("status") not in STATUSES:
            errors.append(f"{where}: unknown status {t.get('status')!r}")
        for key in ("engine_pct", "prod_pct"):
            v = t.get(key)
            if not isinstance(v, (int, float)) or isinstance(v, bool) \
                    or not (0 <= v <= 100):
                errors.append(f"{where}: {key} {v!r} not in 0..100")
        missing = t.get("missing_to_100", [])
        if not isinstance(missing, list):
            errors.append(f"{where}: missing_to_100 must be a list")
            continue
        for m in missing:
            if not isinstance(m, dict):
                errors.append(f"{where}: missing_to_100 entry must be an object")
                continue
            if m.get("state") not in STATES:
                errors.append(f"{where}: unknown slice state {m.get('state')!r}")
            for key in ("id", "title", "state"):
                if key not in m:
                    errors.append(f"{where}: slice missing {key}")
    return errors


def enrich_tracks(tracks: list[dict], ctx: dict) -> list[dict]:
    enriched = []
    for t in tracks:
        t = dict(t)
        if t.get("compute") == "island-retirement":
            pct = round(ctx["islands"]["retired_pct"], 1)
            t["engine_pct"] = pct
            t["prod_pct"] = pct
            t["evidence"] = (
                f"{PEAK_NATIVE_HS} -> {ctx['islands']['current']} dirs "
                f"({pct:.1f}% retired toward GHC.* hierarchy)")
        if t["id"] == "jvm-performance" and ctx["perf"]["warm_geomean"]:
            p = ctx["perf"]
            t["evidence"] = (
                f"{p['warm_geomean']:.2f}x warm {p['paired_cells']}/"
                f"{p['paired_cells']} Temurin ({p['lt1']}/{p['paired_cells']} "
                f"<1.0x, {p['lt2']}/{p['paired_cells']} <2.0x)")
            if p.get("nofib_geomean"):
                t["evidence"] += f" - NoFib {p['nofib_geomean']:.2f}x"
        if t["id"] == "testsuite-pixel" and ctx["pixel"]["stock_pass"]:
            px = ctx["pixel"]
            t["evidence"] = (
                f"{px['jvm_pass']:,}/{px['stock_pass']:,} stock "
                f"({px['parity_pct']:.1f}%)")
        enriched.append(t)
    return enriched


def breakdown_audit(tracks: list[dict]) -> list[str]:
    problems = []
    for t in tracks:
        if t.get("status") == "ISOLATED":
            continue
        eng = t.get("engine_pct", 0)
        prod = t.get("prod_pct", 0)
        if (eng < 100 or prod < 100) and not t.get("missing_to_100"):
            problems.append(
                f"{t.get('id')}: incomplete (Engine {eng}% / Prod {prod}%) "
                "but missing_to_100[] is empty")
    return problems


def build_context(repo: Path, probe: bool,
                  tracks_rel: Path = TRACKS_REL,
                  remotes_rel: Path = REMOTES_REL) -> dict:
    generated = datetime.datetime.now(datetime.timezone.utc).strftime(
        "%Y-%m-%d %H:%M UTC")
    perf = collect_perf(repo)
    pixel = collect_pixel(repo)
    islands = collect_islands(repo)
    todo = collect_todo(repo)
    flags = collect_flags(repo)
    commits = collect_commits(repo)
    worktrees = collect_worktrees(repo)
    remotes = collect_remotes(repo, probe, cache_rel=remotes_rel)
    tracks = load_tracks(repo, tracks_rel=tracks_rel)
    errors = validate_tracks(tracks)
    if errors:
        raise ValueError("track validation failed:\n- " + "\n- ".join(errors))
    ctx = {
        "generated_utc": generated, "perf": perf, "pixel": pixel,
        "islands": islands, "todo": todo, "flags": flags,
        "commits": commits, "worktrees": worktrees, "remotes": remotes,
    }
    ctx["tracks"] = enrich_tracks(tracks, ctx)
    counts = Counter()
    for t in ctx["tracks"]:
        for m in t.get("missing_to_100", []):
            if t.get("status") != "ISOLATED":
                counts[m.get("state", "")] += 1
    incomplete = sum(
        1 for t in ctx["tracks"]
        if t.get("status") != "ISOLATED"
        and (t.get("engine_pct", 0) < 100 or t.get("prod_pct", 0) < 100))
    ctx["breakdown"] = {
        "in_flight": counts.get("IN_FLIGHT", 0),
        "ready_parallel": counts.get("READY_PARALLEL", 0),
        "dep_gated": counts.get("DEP_GATED", 0),
        "incomplete_tracks": incomplete,
    }
    return ctx


# ---------------------------------------------------------------------------
# HTML rendering
# ---------------------------------------------------------------------------

CSS = """:root {
  --bg-page: #f8fafc;
  --bg-surface: #ffffff;
  --bg-subtle: #f1f5f9;
  --bg-hover: #f8fafc;
  --border-hairline: #e2e8f0;
  --border-strong: #cbd5e1;
  --text-primary: #0f172a;
  --text-secondary: #475569;
  --text-muted: #64748b;
  --accent-engine: #0d9488;
  --accent-prod: #2563eb;
  --accent-complete: #16a34a;
  --accent-active: #d97706;
  --accent-blocked: #dc2626;
  --accent-isolated: #7c3aed;
  --pill-green-bg: #dcfce7; --pill-green-fg: #166534; --pill-green-bd: #bbf7d0;
  --pill-blue-bg: #dbeafe;  --pill-blue-fg: #1e40af;  --pill-blue-bd: #bfdbfe;
  --pill-amber-bg: #fef3c7; --pill-amber-fg: #92400e; --pill-amber-bd: #fde68a;
  --pill-slate-bg: #f1f5f9; --pill-slate-fg: #334155; --pill-slate-bd: #cbd5e1;
  --pill-violet-bg: #ede9fe;--pill-violet-fg: #5b21b6;--pill-violet-bd: #ddd6fe;
  --shadow-card: 0 1px 2px rgba(15, 23, 42, 0.04);
}
[data-theme="dark"] {
  --bg-page: #0b1120;
  --bg-surface: #111827;
  --bg-subtle: #0f172a;
  --bg-hover: #1e293b;
  --border-hairline: #1f2937;
  --border-strong: #334155;
  --text-primary: #f1f5f9;
  --text-secondary: #cbd5e1;
  --text-muted: #94a3b8;
  --accent-engine: #14b8a6;
  --accent-prod: #3b82f6;
  --accent-complete: #22c55e;
  --accent-active: #f59e0b;
  --accent-blocked: #ef4444;
  --accent-isolated: #a78bfa;
  --pill-green-bg: rgba(34,197,94,0.14);  --pill-green-fg: #86efac;  --pill-green-bd: rgba(34,197,94,0.32);
  --pill-blue-bg: rgba(59,130,246,0.14);  --pill-blue-fg: #93c5fd;   --pill-blue-bd: rgba(59,130,246,0.32);
  --pill-amber-bg: rgba(245,158,11,0.14); --pill-amber-fg: #fcd34d;  --pill-amber-bd: rgba(245,158,11,0.32);
  --pill-slate-bg: rgba(148,163,184,0.12);--pill-slate-fg: #cbd5e1;  --pill-slate-bd: rgba(148,163,184,0.26);
  --pill-violet-bg: rgba(167,139,250,0.14);--pill-violet-fg:#ddd6fe; --pill-violet-bd: rgba(167,139,250,0.32);
  --shadow-card: none;
}
* { box-sizing: border-box; }
body { margin: 0; background: var(--bg-page); color: var(--text-primary);
  font-family: system-ui, -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif;
  font-size: 14px; line-height: 1.45; }
.mono, .k-val, td.num, .sha, .pct, .ratio { font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-variant-numeric: tabular-nums; }
.shell { max-width: 1380px; margin: 0 auto; padding: 20px 24px 56px; }
header.topbar { display: flex; justify-content: space-between; align-items: flex-end; gap: 16px;
  border-bottom: 1px solid var(--border-hairline); padding-bottom: 14px; margin-bottom: 18px; flex-wrap: wrap; }
header.topbar h1 { font-size: 20px; font-weight: 650; letter-spacing: -0.015em; margin: 0; }
header.topbar .sub { color: var(--text-secondary); font-size: 13px; margin: 2px 0 0; }
header.topbar .meta { color: var(--text-muted); font-size: 12px; margin: 4px 0 0;
  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-variant-numeric: tabular-nums; }
.nav { display: flex; gap: 8px; align-items: center; flex-wrap: wrap; }
.nav a, .nav button { border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; padding: 5px 12px; font-size: 12px;
  text-decoration: none; cursor: pointer; font-family: inherit; }
.nav a:hover, .nav button:hover { background: var(--bg-hover); color: var(--text-primary); }
section h2 { font-size: 13px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.05em;
  color: var(--text-secondary); margin: 26px 0 10px; display: flex; justify-content: space-between;
  align-items: baseline; gap: 12px; }
section h2 .side { font-weight: 400; text-transform: none; letter-spacing: 0; font-size: 12px;
  color: var(--text-muted); }
.kpi-grid { display: grid; grid-template-columns: repeat(5, minmax(0, 1fr)); gap: 12px; }
@media (max-width: 960px) { .kpi-grid { grid-template-columns: repeat(2, 1fr); } }
.card { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 8px; padding: 14px 16px; box-shadow: var(--shadow-card); }
.k-label { font-size: 11px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.04em;
  color: var(--text-muted); margin-bottom: 6px; }
.k-val { font-size: 24px; font-weight: 700; line-height: 1.15; font-variant-numeric: tabular-nums; }
.k-sub { font-size: 12px; color: var(--text-secondary); margin-top: 4px; font-variant-numeric: tabular-nums; }
.bar { height: 6px; background: var(--bg-subtle); border: 1px solid var(--border-hairline);
  border-radius: 3px; overflow: hidden; margin-top: 8px; }
.bar > i { display: block; height: 100%; border-radius: 2px; }
.bar.engine > i { background: var(--accent-engine); }
.bar.prod > i { background: var(--accent-prod); }
.bar.prod.complete > i, .bar.retire > i { background: var(--accent-complete); }
.segbar { display: flex; height: 8px; border-radius: 4px; overflow: hidden; margin-top: 8px;
  border: 1px solid var(--border-hairline); }
.segbar > i { display: block; height: 100%; }
.split { display: grid; grid-template-columns: 1.15fr 0.85fr; gap: 16px; }
@media (max-width: 960px) { .split { grid-template-columns: 1fr; } }
h3.block { font-size: 12px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.04em;
  color: var(--text-muted); margin: 14px 0 8px; }
h3.block:first-child { margin-top: 0; }
table { border-collapse: collapse; width: 100%; font-size: 12.5px; }
th { font-size: 11px; text-transform: uppercase; letter-spacing: 0.04em; color: var(--text-muted);
  text-align: left; padding: 6px 8px; border-bottom: 1px solid var(--border-strong); }
td { padding: 6px 8px; border-bottom: 1px solid var(--border-hairline); vertical-align: top; }
td.num, th.num { text-align: right; font-variant-numeric: tabular-nums; }
tr:last-child td { border-bottom: 0; }
.pill { display: inline-block; font-size: 11px; font-weight: 600; border-radius: 999px;
  padding: 1px 9px; border: 1px solid; white-space: nowrap; }
.pill.green { background: var(--pill-green-bg); color: var(--pill-green-fg); border-color: var(--pill-green-bd); }
.pill.blue { background: var(--pill-blue-bg); color: var(--pill-blue-fg); border-color: var(--pill-blue-bd); }
.pill.amber { background: var(--pill-amber-bg); color: var(--pill-amber-fg); border-color: var(--pill-amber-bd); }
.pill.slate { background: var(--pill-slate-bg); color: var(--pill-slate-fg); border-color: var(--pill-slate-bd); }
.pill.violet { background: var(--pill-violet-bg); color: var(--pill-violet-fg); border-color: var(--pill-violet-bd); }
.dot { display: inline-block; width: 8px; height: 8px; border-radius: 50%; margin-right: 6px;
  vertical-align: baseline; }
.dot.g { background: var(--accent-complete); } .dot.a { background: var(--accent-active); }
.dot.r { background: var(--accent-blocked); } .dot.s { background: var(--text-muted); }
.dot.v { background: var(--accent-isolated); }
.feed { list-style: none; margin: 0; padding: 0; }
.feed li { display: flex; gap: 8px; align-items: baseline; padding: 5px 0;
  border-bottom: 1px solid var(--border-hairline); font-size: 12.5px; }
.feed li:last-child { border-bottom: 0; }
.feed .sha { color: var(--text-muted); font-size: 12px; }
.feed .when { color: var(--text-muted); font-size: 12px; white-space: nowrap; }
.feed .subj { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.controls { display: flex; gap: 8px; align-items: center; flex-wrap: wrap; margin-bottom: 10px; }
.controls button { border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; padding: 4px 12px; font-size: 12px;
  cursor: pointer; font-family: inherit; font-variant-numeric: tabular-nums; }
.controls button.on { background: var(--text-primary); color: var(--bg-surface);
  border-color: var(--text-primary); }
.controls input { border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-primary); border-radius: 6px; padding: 5px 10px; font-size: 12px;
  font-family: inherit; min-width: 280px; }
.legend { margin-left: auto; font-size: 12px; color: var(--text-muted); display: flex; gap: 12px; }
.sw { display: inline-block; width: 10px; height: 10px; border-radius: 2px; margin-right: 5px;
  vertical-align: baseline; }
.track-head { display: grid;
  grid-template-columns: minmax(180px,1.5fr) 110px 96px 96px minmax(150px,1.4fr) minmax(160px,1.5fr) 20px;
  gap: 12px; align-items: center; padding: 6px 14px; font-size: 11px; font-weight: 600;
  text-transform: uppercase; letter-spacing: 0.04em; color: var(--text-muted); }
.track-head .r { text-align: right; }
details.track-row { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 8px; margin-bottom: 8px; box-shadow: var(--shadow-card); }
details.track-row > summary { list-style: none; cursor: pointer; display: grid;
  grid-template-columns: minmax(180px,1.5fr) 110px 96px 96px minmax(150px,1.4fr) minmax(160px,1.5fr) 20px;
  gap: 12px; align-items: center; padding: 11px 14px; font-size: 12.5px; }
details.track-row > summary::-webkit-details-marker { display: none; }
details.track-row > summary:hover { background: var(--bg-hover); border-radius: 8px; }
details.track-row[open] > summary { border-radius: 8px 8px 0 0; }
.t-title { font-weight: 600; color: var(--text-primary); }
.t-tags { font-size: 11px; color: var(--text-muted); font-family: ui-monospace, SFMono-Regular, Menlo, monospace; }
.t-num { font-variant-numeric: tabular-nums; text-align: right; font-weight: 600; }
.t-ev { font-size: 12px; color: var(--text-secondary); font-variant-numeric: tabular-nums; }
.t-blocker { font-size: 12px; color: var(--text-secondary); }
.chev { color: var(--text-muted); text-align: right; display: inline-block; transition: transform 0.12s ease; }
details.track-row[open] > summary .chev { transform: rotate(90deg); color: var(--text-primary); }
.drawer { display: grid; grid-template-columns: 1fr 1.15fr 0.85fr; gap: 16px; background: var(--bg-subtle);
  border-top: 1px solid var(--border-hairline); padding: 12px 16px; border-radius: 0 0 8px 8px; }
@media (max-width: 960px) { .drawer { grid-template-columns: 1fr; }
  .track-head { display: none; }
  details.track-row > summary { grid-template-columns: 1fr 110px 20px; } }
.drawer h4 { font-size: 11px; text-transform: uppercase; letter-spacing: 0.04em;
  color: var(--text-muted); margin: 0 0 6px; }
.drawer ul { margin: 0; padding-left: 16px; font-size: 12.5px; }
.drawer li { margin-bottom: 4px; }
.drawer code { font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-size: 12px; background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 4px; padding: 0 5px; }
.audit-strip { font-size: 12px; color: var(--text-secondary); background: var(--bg-surface);
  border: 1px solid var(--border-hairline); border-radius: 8px; padding: 8px 14px; margin-bottom: 10px;
  font-variant-numeric: tabular-nums; }
footer { margin-top: 26px; color: var(--text-muted); font-size: 12px; }
"""

JS = """var root=document.documentElement;
function theme(){var s=null;try{s=localStorage.getItem('ghcjvm-theme')}catch(e){}
if(!s){s=(window.matchMedia&&matchMedia('(prefers-color-scheme: dark)').matches)?'dark':'light'}
root.setAttribute('data-theme',s==='dark'?'dark':'light')}
function toggle(){var d=root.getAttribute('data-theme')==='dark'?'light':'dark';
root.setAttribute('data-theme',d);try{localStorage.setItem('ghcjvm-theme',d)}catch(e){}}
theme();
var cur='all',q='';
function vis(r){var st=r.getAttribute('data-status'),e=parseFloat(r.getAttribute('data-eng')),
p=parseFloat(r.getAttribute('data-prod')),m=Math.max(e,p);
if(cur==='active'&&st!=='ACTIVE')return false;
if(cur==='cutover'&&st!=='PROD CUTOVER')return false;
if(cur==='near'&&m<80)return false;
if(cur==='done'&&st!=='DONE')return false;
if(cur==='isolated'&&st!=='ISOLATED')return false;
if(q&&r.textContent.toLowerCase().indexOf(q)<0)return false;return true}
function apply(){document.querySelectorAll('details.track-row').forEach(function(r){
r.style.display=vis(r)?'':'none'});
document.querySelectorAll('.controls button[data-f]').forEach(function(b){
b.classList.toggle('on',b.getAttribute('data-f')===cur)})}
document.querySelectorAll('.controls button[data-f]').forEach(function(b){
b.addEventListener('click',function(){cur=b.getAttribute('data-f');apply()})});
var si=document.getElementById('q');if(si){si.addEventListener('input',function(){
q=si.value.toLowerCase();apply()})}apply();"""


def _fmt_float(value: object, digits: int = 2) -> str:
    try:
        return f"{float(value):.{digits}f}"
    except (TypeError, ValueError):
        return "n/a"


def sparkline(series: list[dict], width: int = 120, height: int = 26) -> str:
    if not series:
        return '<svg width="120" height="26" role="img" aria-label="no data"></svg>'
    vals = [math.log10(max(s["warm"], 1e-9)) for s in series]
    lo, hi = min(vals), max(vals)
    span = (hi - lo) or 1.0
    n = len(vals)
    pts = []
    for i, v in enumerate(vals):
        x = 2 + (i * (width - 4) / max(1, n - 1)) if n > 1 else width / 2
        y = 2 + (1 - (v - lo) / span) * (height - 4)
        pts.append(f"{x:.1f},{y:.1f}")
    first = vals[0]
    last = vals[-1]
    color = "#16a34a" if last <= first else "#d97706"
    return (
        f'<svg width="{width}" height="{height}" viewBox="0 0 {width} {height}" '
        'role="img" aria-label="warm geomean log10 trend">'
        f'<polyline points="{" ".join(pts)}" fill="none" stroke="{color}" '
        'stroke-width="1.5" stroke-linejoin="round" stroke-linecap="round"/>'
        f'<circle cx="{pts[-1].split(",")[0]}" cy="{pts[-1].split(",")[1]}" '
        f'r="2" fill="{color}"/></svg>'
    )


def status_pill(status: str) -> str:
    cls = {"ACTIVE": "amber", "PROD CUTOVER": "blue", "QUALIFYING": "green",
           "DONE": "green", "ISOLATED": "violet"}.get(status, "slate")
    return f'<span class="pill {cls}">{_esc(status)}</span>'


def slice_pill(state: str) -> str:
    cls = {"IN_FLIGHT": "amber", "READY_PARALLEL": "blue",
           "DEP_GATED": "slate"}.get(state, "slate")
    return f'<span class="pill {cls}">{_esc(state)}</span>'


def _mini_bar(pct: float, kind: str) -> str:
    pct = max(0.0, min(100.0, float(pct)))
    eff_kind = "prod complete" if (kind == "prod" and pct >= 100.0) else kind
    return (
        f'<div class="bar {eff_kind}" style="width:100%;margin-top:4px">'
        f'<i style="width:{pct:.1f}%"></i></div>'
    )


def render_kpi_strip(ctx: dict) -> str:
    p, px = ctx["perf"], ctx["pixel"]
    warm = _fmt_float(p["warm_geomean"]) + "x" if p["warm_geomean"] else "n/a"
    cells = p["paired_cells"]
    sub1 = (f"{p['lt1']}/{cells} &lt; 1.0x &middot; {p['lt2']}/{cells} &lt; 2.0x"
            + (f" &middot; NoFib {p['nofib_geomean']:.2f}x" if p.get("nofib_geomean") else ""))
    card1 = (
        '<div class="card"><div class="k-label">JVM Warm Geomean (Temurin 25)</div>'
        f'<div class="k-val">{warm}</div><div class="k-sub">vs ghc -O2 &middot; {sub1}</div>'
        f'{sparkline(p["series"])}'
        f'<div class="k-sub mono">{_esc(p["snapshot_id"] or "no snapshot")}</div></div>')
    if px["stock_pass"]:
        head = f"{px['parity_pct']:.1f}%"
        sub2 = (f"{px['jvm_pass']:,} PASS &middot; {px['jvm_fail']:,} FAIL &middot; "
                f"{px['jvm_blocked']:,} BLOCKED ({px['total']:,} total)")
        total = max(1, px["total"])
        seg = (
            '<div class="segbar">'
            f'<i style="width:{100*px["jvm_pass"]/total:.1f}%;background:#22c55e"></i>'
            f'<i style="width:{100*px["jvm_fail"]/total:.1f}%;background:#ef4444"></i>'
            f'<i style="width:{100*px["jvm_blocked"]/total:.1f}%;background:#a855f7"></i>'
            f'<i style="width:{100*px["jvm_skipped"]/total:.1f}%;background:#64748b"></i>'
            "</div>")
    else:
        head, sub2, seg = "n/a", "no pixel data", ""
    card2 = (
        '<div class="card"><div class="k-label">Upstream GHC 9.14 Testsuite</div>'
        f'<div class="k-val">{head}</div>'
        f'<div class="k-sub">{px["jvm_pass"]:,}/{px["stock_pass"]:,} stock-passing '
        "on normal (-O0)</div>"
        f'<div class="k-sub">{sub2}</div>{seg}</div>')
    isl = ctx["islands"]
    card3 = (
        '<div class="card"><div class="k-label">INV-QUAL-001 Island Consolidation</div>'
        f'<div class="k-val">{isl["peak"]} -&gt; {isl["current"]} dirs</div>'
        f'<div class="k-sub">{isl["retired_pct"]:.1f}% retired toward unified GHC.* hierarchy</div>'
        f'<div class="bar retire"><i style="width:{isl["retired_pct"]:.1f}%"></i></div>'
        f'<div class="k-sub">{isl["current"]} active native-hs/* packages</div></div>')
    todo, flags = ctx["todo"], ctx["flags"]
    thead = _fmt_float(todo["pct"], 1) + "%" if todo["pct"] is not None else "n/a"
    card4 = (
        '<div class="card"><div class="k-label">Flag Sprawl and Roadmap Closure</div>'
        f'<div class="k-val">TODO {todo["done"]} / {todo["total"]}</div>'
        f'<div class="k-sub">{thead} [x]</div>'
        f'<div class="k-sub">Flags: {flags["keep"]} permanent &middot; '
        f'{flags["retire"]} slated for retirement</div></div>')
    wt_paths = {w["path"] for w in ctx["worktrees"]}
    wt_active = sum(1 for w in ctx["worktrees"] if w.get("running"))
    remote_active = sum(1 for h in ctx["remotes"]["hosts"] if h["state"] == "active")
    card5 = (
        '<div class="card"><div class="k-label">Live Fleet and 24h Velocity</div>'
        f'<div class="k-val">{ctx["commits"]["commits_24h"]} commits / 24h</div>'
        f'<div class="k-sub">{wt_active} running slots &middot; {remote_active} '
        "remote hosts active</div>"
        f'<div class="k-sub mono">{len(wt_paths)} worktrees tracked</div></div>')
    return f'<div class="kpi-grid">{card1}{card2}{card3}{card4}{card5}</div>'


def render_worktrees(ctx: dict) -> str:
    all_wts = ctx["worktrees"]
    interesting = [
        w for w in all_wts
        if w.get("running")
        or ((w.get("ahead") or 0) > 0 and not w.get("stale"))
        or w.get("isolated")
    ]
    idle = [w for w in all_wts if w not in interesting]
    shown = interesting + [w for w in idle if not w.get("stale")][:max(0, 6 - len(interesting))]
    hidden_idle = max(0, len(all_wts) - len(shown))
    rows = []
    for w in shown:
        name = _esc(Path(w["path"]).name or w["path"])
        branch = _esc(w["branch"])
        if w.get("isolated"):
            pill = '<span class="pill violet">ISOLATED</span>'
        elif w.get("running"):
            task_tag = (
                f' <span class="t-tags">{_esc(w["task"])}</span>'
                if w.get("task") else ""
            )
            pill = f'<span class="pill green"><span class="dot g"></span>RUNNING</span>{task_tag}'
        elif (w.get("ahead") or 0) > 0 and not w.get("stale"):
            pill = f'<span class="pill blue">AHEAD (+{w["ahead"]})</span>'
        elif w.get("dirty") is False:
            pill = '<span class="pill slate">CLEAN</span>'
        elif w.get("dirty"):
            pill = '<span class="pill amber">DIRTY</span>'
        else:
            pill = '<span class="pill slate">n/a</span>'
        rows.append(
            f"<tr><td class=\"mono\">{name}</td><td class=\"mono\">{branch}</td>"
            f"<td>{pill}</td><td class=\"mono\">{_esc(w['head'])}</td></tr>")
    extra_note = (
        f'<p class="k-sub">+ {hidden_idle} idle/historical worktrees on disk</p>'
        if hidden_idle else ""
    )
    table = (
        '<table><thead><tr><th>Worktree</th><th>Branch</th><th>Status</th>'
        '<th>HEAD</th></tr></thead><tbody>' + "".join(rows) + "</tbody></table>"
        + extra_note
        if rows else '<p class="k-sub">No worktrees reported.</p>')
    hosts = []
    for h in ctx["remotes"]["hosts"]:
        state = _esc(h["state"])
        dot = {"active": "g", "idle": "s", "offline": "r"}.get(h["state"], "s")
        prog = ""
        if h.get("progress_pct") is not None:
            prog = (f'<div class="bar prod"><i style="width:{h["progress_pct"]:.0f}%">'
                    "</i></div>")
        hosts.append(
            f"<tr><td class=\"mono\">{_esc(h['host'])}</td>"
            f"<td><span class=\"dot {dot}\"></span>{state}</td>"
            f"<td class=\"mono\">{_esc(h.get('detail', ''))}{prog}</td></tr>")
    host_table = (
        '<table><thead><tr><th>Remote Host</th><th>State</th><th>Detail</th></tr>'
        "</thead><tbody>" + "".join(hosts) + "</tbody></table>")
    probed = "live probed" if ctx["remotes"]["probed"] else "cached snapshot"
    return (
        f'<h3 class="block">Remote Hosts &middot; {probed}</h3>{host_table}'
        f'<h3 class="block">Local Worktrees and Rolling Muse Queue</h3>{table}')


def _domain_pill_cls(domain: str) -> str:
    return {
        "PERF": "green",
        "PIXEL": "blue",
        "CONSOLIDATION": "violet",
        "CAS/IR": "amber",
        "MULTIBACKEND": "amber",
        "RTS": "amber",
        "STACKAGE": "blue",
    }.get(domain, "slate")


def render_feed(ctx: dict) -> str:
    items = []
    for c in ctx["commits"]["recent"][:12]:
        cls = _domain_pill_cls(c["domain"])
        items.append(
            f'<li title="{_esc(c["subject"])}"><span class="sha mono">{_esc(c["sha"])}'
            f'</span><span class="when mono">{_esc(c["when"])}</span>'
            f'<span class="pill {cls}">{_esc(c["domain"])}</span>'
            f'<span class="subj">{_esc(c["subject"])}</span></li>')
    return '<ul class="feed">' + "".join(items) + "</ul>" if items else \
        '<p class="k-sub">No commits found.</p>'


def render_tracks(ctx: dict) -> str:
    tracks = ctx["tracks"]
    n = len(tracks)
    n_active = sum(1 for t in tracks if t["status"] == "ACTIVE")
    n_cut = sum(1 for t in tracks if t["status"] == "PROD CUTOVER")
    n_near = sum(1 for t in tracks
                 if max(t["engine_pct"], t["prod_pct"]) >= 80
                 and t["status"] not in ("ISOLATED", "DONE"))
    n_done = sum(1 for t in tracks if t["status"] == "DONE")
    n_iso = sum(1 for t in tracks if t["status"] == "ISOLATED")
    controls = (
        '<div class="controls">'
        f'<button data-f="all" class="on">All ({n})</button>'
        f'<button data-f="active">Active Now ({n_active})</button>'
        f'<button data-f="cutover">Needs Prod Cutover ({n_cut})</button>'
        f'<button data-f="near">Near Complete (&gt;=80%) ({n_near})</button>'
        f'<button data-f="done">Done ({n_done})</button>'
        f'<button data-f="isolated">Isolated ({n_iso})</button>'
        '<input id="q" type="search" placeholder="Filter tracks, invariants, files, or blockers...">'
        '<span class="legend"><span><span class="sw" style="background:var(--accent-engine)">'
        "</span>Core Engine and Verifiers</span><span>"
        '<span class="sw" style="background:var(--accent-prod)"></span>'
        "Production ghc and Real-Corpus Gate (INV-QUAL-001/002)</span></span>"
        "</div>")
    b = ctx["breakdown"]
    strip = (
        '<div class="audit-strip">Parallelism and Work-Breakdown Audit: '
        f'{b["in_flight"]} IN_FLIGHT &middot; {b["ready_parallel"]} READY_PARALLEL '
        f'&middot; {b["dep_gated"]} DEP_GATED across {b["incomplete_tracks"]} '
        "incomplete tracks.</div>")
    rows = []
    for t in tracks:
        eng = float(t["engine_pct"])
        prod = float(t["prod_pct"])
        prod_kind = "prod"
        tags = " ".join(_esc(x) for x in t.get("invariants", []))
        delivered = "".join(f"<li>{_esc(d)}</li>" for d in t.get("delivered", []))
        missing = "".join(
            f"<li>{slice_pill(m['state'])} {_esc(m['title'])}"
            + (f' <span class="t-tags">dep: {_esc(m.get("dep", ""))}</span>'
               if m.get("dep") and m["dep"] != "none" else "")
            + "</li>"
            for m in t.get("missing_to_100", []))
        sources = "".join(f"<li><code>{_esc(s)}</code></li>"
                          for s in t.get("sources", []))
        checks = "".join(f"<li><code>{_esc(c)}</code></li>"
                         for c in t.get("checks", []))
        rows.append(
            f'<details class="track-row" data-status="{_esc(t["status"])}" '
            f'data-eng="{eng:.1f}" data-prod="{prod:.1f}">'
            "<summary>"
            f'<span><span class="t-title">{_esc(t["title"])}</span><br>'
            f'<span class="t-tags">{tags}</span></span>'
            f"<span>{status_pill(t['status'])}</span>"
            f'<span class="t-num pct">{eng:.0f}%{_mini_bar(eng, "engine")}</span>'
            f'<span class="t-num pct">{prod:.0f}%{_mini_bar(prod, prod_kind)}</span>'
            f'<span class="t-ev">{_esc(t["evidence"])}</span>'
            f'<span class="t-blocker">{_esc(t["blocker"])}</span>'
            '<span class="chev">▸</span>'
            "</summary>"
            '<div class="drawer">'
            f"<div><h4>Delivered Architecture and Proofs</h4><ul>{delivered}</ul></div>"
            f"<div><h4>Remaining Work Breakdown to 100%</h4><ul>{missing or '<li>Complete.</li>'}</ul></div>"
            f"<div><h4>Key Source Paths and Check Targets</h4><ul>{sources}{checks}</ul></div>"
            "</div></details>")
    thead = (
        '<div class="track-head">'
        "<span>Track and Invariants</span>"
        "<span>Status</span>"
        '<span class="r">Core Engine</span>'
        '<span class="r">Prod and Corpus</span>'
        "<span>Verified Evidence</span>"
        "<span>Primary Remaining Blocker</span>"
        "<span></span></div>"
    )
    return controls + strip + thead + "".join(rows)


def render_html(ctx: dict) -> str:
    c = ctx["commits"]
    topbar = (
        "<header class=\"topbar\"><div>"
        "<h1>GHC-JVM and Multi-Target Compiler</h1>"
        "<p class=\"sub\">Architecture Progress and Live Operations Cockpit</p>"
        f"<p class=\"meta\">HEAD {_esc(c['head'])} &middot; {_esc(c['branch'])} "
        f"&middot; Generated {_esc(ctx['generated_utc'])}</p></div>"
        '<nav class="nav">'
        '<a href="perf-dashboard.html">Performance (log10) &#8599;</a>'
        '<a href="testsuite-pixel-normal.html">10,796 Testsuite Matrix &#8599;</a>'
        '<a href="PERF-DASHBOARD.md">PERF-DASHBOARD.md</a>'
        '<a href="FLAG-SPRAWL-AUDIT.md">FLAG-SPRAWL-AUDIT.md</a>'
        '<button onclick="toggle()">Theme</button>'
        "</nav></header>")
    kpi = render_kpi_strip(ctx)
    live = (
        '<section><h2>Currently In Progress <span class="side">live worktrees, '
        "worker pool, remote qualification, latest master landings</span></h2>"
        '<div class="split">'
        f'<div class="card">{render_worktrees(ctx)}</div>'
        f'<div class="card"><h3 class="block">Recent master Landings (Last 12 '
        f"Commits)</h3>{render_feed(ctx)}</div>"
        "</div></section>")
    tracks = (
        f'<section class="tracks-section"><h2>All {len(ctx["tracks"])} Big-Ticket Architecture and '
        'Qualification Tracks <span class="side">click a row to expand</span></h2>'
        f"{render_tracks(ctx)}</section>")
    foot = (
        "<footer>Deterministic zero-LLM render from project-tracks.json plus live "
        "repo signals. Sibling views: perf-dashboard.html, testsuite-pixel-normal.html, "
        "PERF-DASHBOARD.md, FLAG-SPRAWL-AUDIT.md.</footer>")
    return (
        "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
        "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
        "<title>GHC-JVM Project Dashboard</title>\n<style>\n" + CSS + "\n</style>\n"
        "</head>\n<body>\n<script>try{var s=null;try{s=localStorage.getItem("
        "'ghcjvm-theme')}catch(e){}if(s){document.documentElement.setAttribute("
        "'data-theme',s)}}catch(e){}</script>\n"
        f'<div class="shell">{topbar}'
        f'<section><h2>Executive KPI Strip <span class="side">computed live from '
        f"repo state</span></h2>{kpi}</section>{live}{tracks}{foot}</div>\n"
        "<script>\n" + JS + "\n</script>\n</body>\n</html>\n")


def render_md(ctx: dict) -> str:
    lines = ["# GHC-JVM Project Dashboard",
             "",
             f"HEAD `{ctx['commits']['head']}` - "
             f"{ctx['commits']['branch']} - Generated {ctx['generated_utc']}.",
             "",
             "Sibling views: `perf-dashboard.html`, `testsuite-pixel-normal.html`, "
             "`PERF-DASHBOARD.md`, `FLAG-SPRAWL-AUDIT.md`.",
             "",
             "## Executive KPIs",
             ""]
    p, px = ctx["perf"], ctx["pixel"]
    lines.append(f"- JVM warm geomean (Temurin 25): "
                 f"{_fmt_float(p['warm_geomean'])}x vs ghc -O2 "
                 f"({p['lt1']}/{p['paired_cells']} < 1.0x, "
                 f"{p['lt2']}/{p['paired_cells']} < 2.0x)")
    lines.append(f"- Upstream testsuite: {px['jvm_pass']:,}/{px['stock_pass']:,} "
                 f"stock-passing ({px['parity_pct']:.1f}%) on normal (-O0)")
    lines.append(f"- Island consolidation: {ctx['islands']['peak']} -> "
                 f"{ctx['islands']['current']} dirs "
                 f"({ctx['islands']['retired_pct']:.1f}% retired)")
    lines.append(f"- TODO: {ctx['todo']['done']} / {ctx['todo']['total']} "
                 f"({ctx['todo']['pct']:.1f}% [x]); flags: "
                 f"{ctx['flags']['keep']} permanent, "
                 f"{ctx['flags']['retire']} slated for retirement")
    lines.append(f"- Fleet: {ctx['commits']['commits_24h']} commits / 24h; "
                 f"{len(ctx['worktrees'])} worktrees tracked")
    lines += ["", "## Tracks (Engine % | Prod ghc and Corpus %)", "",
              "| Track | Status | Engine | Prod | Evidence | Blocker |",
              "| --- | --- | ---: | ---: | --- | --- |"]
    for t in ctx["tracks"]:
        lines.append(
            f"| {t['title']} | {t['status']} | {float(t['engine_pct']):.0f}% | "
            f"{float(t['prod_pct']):.0f}% | {t['evidence']} | {t['blocker']} |")
    b = ctx["breakdown"]
    lines += ["",
              f"Work-breakdown audit: {b['in_flight']} IN_FLIGHT, "
              f"{b['ready_parallel']} READY_PARALLEL, {b['dep_gated']} DEP_GATED "
              f"across {b['incomplete_tracks']} incomplete tracks.",
              "",
              "## Recent master Landings",
              ""]
    for cmt in ctx["commits"]["recent"][:12]:
        lines.append(f"- `{cmt['sha']}` {cmt['when']} [{cmt['domain']}] "
                     f"{cmt['subject']}")
    lines += ["", "## Remote Hosts", ""]
    for hst in ctx["remotes"]["hosts"]:
        lines.append(f"- {hst['host']}: {hst['state']}"
                     + (f" - {hst['detail']}" if hst.get("detail") else ""))
    lines.append("")
    return "\n".join(lines)


def render_snapshot(ctx: dict) -> dict:
    return {
        "schema_version": SCHEMA_VERSION,
        "generated_utc": ctx["generated_utc"],
        "head": ctx["commits"]["head"],
        "branch": ctx["commits"]["branch"],
        "perf": ctx["perf"],
        "pixel": {k: v for k, v in ctx["pixel"].items()},
        "islands": ctx["islands"],
        "todo": ctx["todo"],
        "flags": ctx["flags"],
        "commits_24h": ctx["commits"]["commits_24h"],
        "recent_commits": ctx["commits"]["recent"],
        "worktrees": ctx["worktrees"],
        "remotes": ctx["remotes"],
        "breakdown": ctx["breakdown"],
        "tracks": ctx["tracks"],
    }


def check_outputs(html_text: str, md_text: str, snapshot: dict) -> list[str]:
    problems = []
    for name, text in (("HTML", html_text), ("Markdown", md_text),
                       ("JSON", json.dumps(snapshot, sort_keys=True))):
        if _EMOJI_RE.search(text):
            problems.append(f"{name}: emoji/pictograph character detected")
    if _EXTERNAL_TAG_RE.search(html_text):
        problems.append("HTML: external <link>/<script> URL detected")
    if "backdrop-filter" in html_text:
        problems.append("HTML: backdrop-filter is banned")
    for token in ("linear-gradient", "radial-gradient", "conic-gradient"):
        if token in html_text:
            problems.append(f"HTML: {token} gradient is banned")
    return problems


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Render project dashboard")
    ap.add_argument("--repo-root", default=".")
    ap.add_argument("--tracks-json", default=str(TRACKS_REL))
    ap.add_argument("--out-html", default=str(HTML_REL))
    ap.add_argument("--out-md", default=str(MD_REL))
    ap.add_argument("--out-json", default=str(JSON_REL))
    ap.add_argument("--live-remotes-json", default=str(REMOTES_REL))
    ap.add_argument("--probe-remotes", action="store_true")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--audit-breakdown", action="store_true")
    args = ap.parse_args(argv)

    repo = Path(args.repo_root).resolve()
    ctx = build_context(repo, probe=args.probe_remotes,
                        tracks_rel=Path(args.tracks_json),
                        remotes_rel=Path(args.live_remotes_json))

    problems = validate_tracks(ctx["tracks"])
    if args.audit_breakdown:
        problems += breakdown_audit(ctx["tracks"])
    html_text = render_html(ctx)
    md_text = render_md(ctx)
    snapshot = render_snapshot(ctx)
    problems += check_outputs(html_text, md_text, snapshot)
    # Determinism: identical context must render byte-identical artifacts.
    if render_html(ctx) != html_text or render_md(ctx) != md_text:
        problems.append("render is not deterministic")

    if args.check:
        if problems:
            print("project-dashboard --check FAILED:")
            for prob in problems:
                print(f"- {prob}")
            return 1
        print("project-dashboard --check OK "
              f"({len(ctx['tracks'])} tracks, "
              f"{ctx['commits']['commits_24h']} commits/24h)")
        return 0
    if problems:
        print("project-dashboard FAILED:")
        for prob in problems:
            print(f"- {prob}")
        return 1
    (repo / args.out_html).write_text(html_text, encoding="utf-8")
    (repo / args.out_md).write_text(md_text, encoding="utf-8")
    (repo / args.out_json).write_text(
        json.dumps(snapshot, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(f"wrote {args.out_html}, {args.out_md}, {args.out_json}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
