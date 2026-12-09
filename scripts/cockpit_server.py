#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Local live cockpit server (Lane 69).

Zero-dependency stdlib server that makes the 7 cockpit dashboards live at
``http://127.0.0.1:8787/`` while keeping ``file://`` 100% static/offline:

- ``GET /`` -> redirect to ``/docs/reports/project-dashboard.html``
- ``GET /docs/...`` (plus the ``/project-dashboard.html`` shorthand) ->
  static files from the repo root with strict path-traversal protection
- ``GET /api/live`` -> fast (<150ms) JSON: HEAD, recent commits,
  live muse count, worktree count, cached remotes, dashboard mtimes
- ``GET /api/activity`` -> recent activity events (commits, remote job
  transitions, RCA/feedback signals); ``limit`` clamped to 1..100,
  optional ``kind`` filter (``commit``/``job``/``signal``), fail-closed
- ``GET /events`` -> Server-Sent Events: ``live`` heartbeat every 5s plus
  ``reload`` events when ``master`` HEAD or a dashboard HTML mtime advances,
  plus ``event: activity`` diffs carrying only genuinely new activity events
- ``POST /api/refresh`` -> serialized background ``refresh_all_dashboards.py``
  run (coalescing concurrent clicks), ``202 Accepted``

Background threads: a remote-status refresher (every 45s via
``scripts/remote_ssh.sh`` with ``timeout 10``, never blocking requests),
an agent-quota refresher (every 180s via ``scripts/agent_quotas.py``,
disabled by ``--no-quota-probe``) and
--watch mode (default ON) polling ``.git/refs/heads/master`` plus
``docs/reports/*.json`` plus ``.build/fleet/status.json`` and the active
``remote-queue.json`` every 2s, auto-running the refresh driver (debounced
3s) and pushing a ``reload`` SSE event on change. Queue-file changes also
set ``remote_wake`` at once so ``remote_daemon`` dispatches in <2s.

Usage::

    python3 scripts/cockpit_server.py [--port 8787] [--watch/--no-watch]
        [--dispatch-queue/--no-dispatch-queue] [--quota-probe/--no-quota-probe]
    make cockpit-live
"""

from __future__ import annotations

import argparse
import fcntl
import html
import io
import json
import os
import re
import shlex
import subprocess
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from urllib.parse import parse_qsl, urlsplit

REPO = Path(__file__).resolve().parents[1]

# Note [Cockpit feedback delivery]: POST /api/feedback appends one JSON line
# per annotation to FEEDBACK_JSONL (flock-guarded) and forwards a one-line
# bracketed-paste-safe summary to the operator's tmux pane
# (--feedback-pane, default "%2") via two bounded ``timeout 5`` send-keys
# calls: ``-l <msg>`` (literal, no interpretation) then ``C-m`` after a 0.4s
# pause. Missing tmux never fails the request: logged=true, delivered=false.
FEEDBACK_JSONL = Path("/tmp/jvm-ghc-events/cockpit-feedback.jsonl")
FEEDBACK_MAX_BYTES = 16 * 1024

# Note [Lane 78B milestone combobox + MCP mount]: ``POST /api/todo/milestone``
# assigns a freetext milestone (or clears it) on one ``TODO.md`` item via
# ``controller_mcp.todo_set_milestone`` (atomic ``flock``); ``POST /mcp``
# mounts ``controller_mcp.handle_jsonrpc`` directly over HTTP (bounded body
# <= 64 KiB, ``204`` for notifications). Milestone slugs are fail-closed
# ``400``-validated here (stricter 32-char cap than the controller's own).
_MILESTONE_HTTP_RE = re.compile(r"^[a-zA-Z0-9][a-zA-Z0-9._-]{0,31}$")
MCP_MAX_BYTES = 64 * 1024

# Note [Batch 139 single-pass hot paths]: the per-row/per-request ``re.sub``
# string patterns below are precompiled once so the queue-HTML render and
# log-path helpers never recompile a pattern per row (O(N) compiles for N
# rows). Outputs are byte-identical to the inline ``re.sub`` forms.
_SHORT_HOST_RE = re.compile(r"^aarch64-darwin-(\d+)\.lan$")
_SHORT_LINUX_HOST_RE = re.compile(r"^x86_64-linux-(\d+)$")
_SAFE_JOB_CHARS_RE = re.compile(r"[^A-Za-z0-9._-]")


def _active_todo_milestones(repo: Path) -> list[str]:
    """Distinct non-``undecided`` milestones live in ``TODO.md`` (never raises)."""
    try:
        from scripts import render_project_dashboard as _rpd
    except ImportError:
        try:
            import render_project_dashboard as _rpd  # type: ignore[no-redef]
        except ImportError:
            return []
    try:
        items = _rpd.collect_todo(repo).get("open_items", []) or []
    except Exception:
        return []
    return sorted({str(i.get("milestone") or "undecided") for i in items
                   if isinstance(i, dict)
                   and str(i.get("milestone") or "undecided") != "undecided"})

HTMX_LOCAL_PATH = Path(__file__).resolve().parent / "static" / "htmx.min.js"

# Note [Live cockpit dashboard set]: the 7 shipped cockpit tabs whose mtimes
# drive /api/live freshness and SSE reload events.
DASHBOARD_HTML = (
    "docs/reports/project-dashboard.html",
    "docs/reports/perf-dashboard.html",
    "docs/reports/testsuite-pixel-normal.html",
    "docs/reports/estimation-dashboard.html",
    "docs/reports/flagship-dashboard.html",
    "docs/reports/stackage-dashboard.html",
    "docs/reports/ghc-ng-architecture.html",
)

# Note [x86_64-linux-9 builder wiring]: the Hetzner NixOS builder is a
# first-class live remote: it is polled, displayed, and auto-dispatched
# like the Darwin Macs. Hosts absent from the dashboard ``--probe-remotes``
# JSON (which only knows the Darwin fleet) are probed directly via
# ``_REMOTE_PROBE_CMD`` below and merged into ``state.remotes``.
REMOTE_HOSTS = (
    "aarch64-darwin-1.lan",
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
    "x86_64-linux-9",
)

# Note [Portable direct probe (Linux + macOS)]: this command must run
# cleanly on both families -- no macOS-only ``sysctl`` and no Linux-only
# tools. ``/build`` is probed first with a ``/tmp`` fallback (the Linux
# builder's scratch lives on the XFS NVMe volume at ``/build``); CPU
# count tries ``nproc`` (Linux) then ``sysctl -n hw.ncpu`` (macOS) then
# POSIX ``getconf``; ``ps auxww`` exists on both.
_REMOTE_PROBE_CMD = (
    "/bin/sh -c '"
    "echo HOST_UP; "
    "{ df -Pk /build 2>/dev/null || df -Pk /tmp 2>/dev/null; } | "
    "awk \"NR==2{printf \\\"DISK_KB:%s:%s:%s:%s\\\\n\\\",\\$2,\\$3,\\$4,\\$5}\"; "
    "uptime; "
    "{ command -v nproc >/dev/null 2>&1 && nproc || "
    "sysctl -n hw.ncpu 2>/dev/null || "
    "getconf _NPROCESSORS_ONLN 2>/dev/null; } | "
    "sed \"s/^/NCPU:/\"; "
    "ps auxww 2>/dev/null | "
    "grep -iE \"[r]untests|[g]hc|[j]ava|[m]ake|[n]ix (develop|build)|[h]adrian|[p]ixel_remote|[j]vm-unknown\" | "
    "grep -viE \"grep -iE|systemd|nix-daemon|sshd|mdadm|dbus-broker|node_exporter|monitor-nix\" | head -n 3; "
    "true'"
)

MIME = {
    ".html": "text/html; charset=utf-8",
    ".css": "text/css; charset=utf-8",
    ".js": "text/javascript; charset=utf-8",
    ".json": "application/json; charset=utf-8",
    ".md": "text/markdown; charset=utf-8",
    ".svg": "image/svg+xml",
    ".png": "image/png",
    ".txt": "text/plain; charset=utf-8",
}


class CockpitState:
    """Mutable shared server state (guarded by ``lock``)."""

    # Note [Flicker-free remote/queue updates]: ``probe_remotes`` refreshes
    # ``remotes`` and ``queue`` WITHOUT bumping ``gen``: the 45s remote
    # probes must never trigger a full-page ``reload``. Instead the 5s
    # ``live`` SSE payload carries both snapshots and the live client JS
    # patches them in place (See ``dashboard_chrome.live_client_js``).
    # Only master HEAD / dashboard mtime changes (via ``watch_daemon``)
    # bump ``gen`` into a ``reload`` event.
    def __init__(self, repo: Path, dispatch_queue: bool = True,
                 feedback_pane: str = "jvm-ghc-neon-supervisor",
                 no_tmux_feedback: bool = False) -> None:
        self.repo = repo
        self.lock = threading.Lock()
        self.feedback_pane = feedback_pane
        self.no_tmux_feedback = no_tmux_feedback
        self.gen = 0  # bumped on every reload-worthy change
        # Note [Event-driven remote wake]: ``remote_wake`` lets enqueue /
        # HTTP ``POST /api/wake`` / ``watch_daemon`` file-change events wake
        # ``remote_daemon`` in <2s instead of waiting out the 45s poll
        # fallback (kept for external host events: MDM reboots, live
        # CPU/disk telemetry).
        self.remote_wake = threading.Event()
        self.refreshing = False
        self.refresh_thread: threading.Thread | None = None
        self.remotes = [
            {"host": h, "state": "unknown", "detail": "",
             "progress_pct": None, "eta": ""} for h in REMOTE_HOSTS
        ]
        self.last_remote_probe = 0.0
        # Note [Agent quotas (Lane 82)]: cached CodexBarCLI quota snapshot
        # (``scripts/agent_quotas.py``), refreshed by ``quota_daemon`` every
        # 180s and patched live into ``#agent-quotas-panel`` by
        # ``dashboard_chrome.patchQuotas``. Never raises; never carries PII.
        self.quotas: dict = {}
        self.last_quota_probe = 0.0
        self.dispatch_queue = dispatch_queue
        self.queue: dict = {
            "counts": {"queued": 0, "running": 0, "done": 0,
                       "failed": 0, "cancelled": 0},
            "running": [], "queued": [], "recent": [],
        }
        self.watchdog_idle_ticks: dict[str, int] = {}
        self.watchdog_alerted: set[str] = set()


def _run(cmd: list[str], timeout: int = 10) -> str | None:
    try:
        proc = subprocess.run(
            cmd, cwd=str(REPO), capture_output=True, text=True,
            timeout=timeout)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout


def _git_head() -> dict:
    out = _run(["git", "log", "-n", "1",
                "--format=%h%x1f%s%x1f%ct", "master"], timeout=10)
    if not out:
        return {"sha": "", "subject": "", "epoch": 0}
    parts = out.strip().split("\x1f")
    if len(parts) != 3:
        return {"sha": "", "subject": "", "epoch": 0}
    try:
        epoch = int(parts[2])
    except ValueError:
        epoch = 0
    return {"sha": parts[0], "subject": parts[1], "epoch": epoch}


def _recent_commits(n: int = 5) -> list[dict]:
    out = _run(["git", "log", "-n", str(n),
                "--format=%h%x1f%s%x1f%ct", "master"], timeout=10)
    commits: list[dict] = []
    if not out:
        return commits
    for line in out.splitlines():
        parts = line.split("\x1f")
        if len(parts) != 3:
            continue
        try:
            epoch = int(parts[2])
        except ValueError:
            epoch = 0
        commits.append({"sha": parts[0], "subject": parts[1],
                        "epoch": epoch})
    return commits


# Note [Lane 101 activity feed]: ``collect_activity_events`` merges three
# fail-closed sources into one newest-first feed for ``GET /api/activity``
# and ``event: activity`` SSE diffs:
# - commits: ``_recent_commits`` (real git epochs),
# - jobs: ``remote_queue.snapshot()`` running + recent bands (transitions
#   ``running``/``done``/``failed``/``cancelled``; epoch is the queue state
#   file mtime as a last-change proxy),
# - signals: saved RCA records (``*.json`` mtime) + ``cockpit-feedback.jsonl``
#   tail (record ``epoch``). Missing/corrupt inputs yield empty partial
#   lists, never an exception: ``/api/activity`` stays ``200`` and ``/events``
#   keeps flowing.
_ACTIVITY_KINDS = ("commit", "job", "signal")
_ACTIVITY_DEFAULT_LIMIT = 50
_ACTIVITY_MAX_LIMIT = 100


def _clamp_activity_limit(limit: object) -> int:
    """Clamp an activity ``limit`` to ``1..100`` (default 50, never raises)."""
    try:
        n = int(str(limit).strip()) if isinstance(limit, str) else int(limit)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return _ACTIVITY_DEFAULT_LIMIT
    if n < 1:
        return 1
    if n > _ACTIVITY_MAX_LIMIT:
        return _ACTIVITY_MAX_LIMIT
    return n


def _activity_commit_events(limit: int) -> list:
    """Newest commits as activity events (fail closed to [])."""
    try:
        commits = _recent_commits(min(limit, 36))
    except Exception:
        return []
    events = []
    for c in commits or []:
        if not isinstance(c, dict):
            continue
        sha = str(c.get("sha") or "")
        if not sha:
            continue
        try:
            epoch = float(c.get("epoch") or 0)
        except (TypeError, ValueError):
            epoch = 0.0
        events.append({"id": "commit-" + sha, "kind": "commit",
                       "title": str(c.get("subject") or sha),
                       "detail": sha, "epoch": epoch})
    return events


def _activity_job_events() -> list:
    """Running + recently finished queue jobs as events (fail closed)."""
    try:
        try:
            from scripts import remote_queue as _rq
        except ImportError:
            import remote_queue as _rq  # type: ignore[no-redef]
        snap = _rq.snapshot()
    except Exception:
        return []
    if not isinstance(snap, dict):
        return []
    try:
        state_path = _rq.resolve_state_file(None)
        epoch = float(state_path.stat().st_mtime)
    except (OSError, ValueError):
        epoch = 0.0
    rows = []
    for band in ("running", "recent"):
        band_rows = snap.get(band, [])
        if isinstance(band_rows, list):
            rows.extend(band_rows)
    events = []
    seen = set()
    for row in rows:
        if not isinstance(row, dict):
            continue
        jid = str(row.get("id") or "")
        status = str(row.get("status") or "unknown")
        if not jid or status not in ("running", "done", "failed",
                                     "cancelled"):
            continue
        if (jid, status) in seen:
            continue
        seen.add((jid, status))
        label = str(row.get("label") or jid)
        host = str(row.get("host") or "any")
        events.append({"id": "job-" + jid + "-" + status, "kind": "job",
                       "title": label,
                       "detail": status + " on " + host,
                       "epoch": epoch, "status": status})
    return events


def _activity_signal_events(limit: int) -> list:
    """Saved RCA records + feedback notes as events (fail closed)."""
    events = []
    try:
        rca_dirname = None
        try:
            try:
                from scripts import job_rca as _rca
            except ImportError:
                import job_rca as _rca  # type: ignore[no-redef]
            rca_dirname = _rca.rca_dir()
        except Exception:
            rca_dirname = None
        if rca_dirname:
            # Note [Batch 139 single-pass RCA stat]: one ``stat`` per
            # candidate feeds both the newest-first ordering and the event
            # epoch. The previous sort-key ``stat`` plus the per-row
            # re-``stat`` issued N+limit syscalls for N candidates with
            # identical output; a stat failure still aborts the whole RCA
            # section via the surrounding fail-closed ``except``.
            cand = sorted(
                ((p.stat().st_mtime, p)
                 for p in Path(str(rca_dirname)).glob("*.json")),
                key=lambda t: t[0],
                reverse=True)[:limit]
            for mtime_raw, path in cand:
                try:
                    mtime = float(mtime_raw)
                    data = json.loads(path.read_text(encoding="utf-8"))
                except (OSError, ValueError):
                    continue
                if not isinstance(data, dict):
                    continue
                jid = str(data.get("id") or data.get("job_id")
                          or path.stem)
                if not jid:
                    continue
                cat = str(data.get("category") or "rca")
                sev = str(data.get("severity") or "info")
                events.append({"id": "rca-" + jid + "-" + str(int(mtime)),
                               "kind": "signal",
                               "title": "RCA " + jid + ": " + cat,
                               "detail": sev, "epoch": mtime,
                               "source": "rca"})
    except Exception:
        pass
    try:
        lines = []
        try:
            text = feedback_jsonl_path().read_text(encoding="utf-8")
            lines = text.splitlines()[-limit:]
        except (OSError, ValueError):
            lines = []
        for i, line in enumerate(lines):
            try:
                rec = json.loads(line)
            except ValueError:
                continue
            if not isinstance(rec, dict):
                continue
            try:
                epoch = float(rec.get("epoch") or 0)
            except (TypeError, ValueError):
                epoch = 0.0
            kind = str(rec.get("kind") or "")
            if kind == "job-investigate":
                title = ("Investigate " + str(rec.get("id") or "?")
                         + " [" + str(rec.get("status") or "?") + "]")
                detail = str(rec.get("rca_summary") or
                             rec.get("label") or "")[:160]
            else:
                note = str(rec.get("note") or "")
                title = ("Feedback: " + note[:80]) if note else "Feedback note"
                detail = (str(rec.get("page") or "")
                          + " " + str(rec.get("selector") or "")).strip()
            events.append({"id": "feedback-" + str(int(epoch)) + "-"
                           + str(i),
                           "kind": "signal", "title": title,
                           "detail": detail, "epoch": epoch,
                           "source": "feedback"})
    except Exception:
        pass
    return events


def _activity_sort_key(event: dict) -> tuple:
    """Newest-first sort key (never raises on hostile epochs)."""
    try:
        epoch = float(event.get("epoch") or 0.0)
    except (TypeError, ValueError):
        epoch = 0.0
    try:
        ident = str(event.get("id") or "")
    except Exception:
        ident = ""
    return (epoch, ident)


def collect_activity_events(limit: int = 50,
                            kind: object = None) -> list:
    """Merged newest-first activity feed (never raises, never empty-raises).

    *limit* is clamped to ``1..100`` (garbage -> 50); *kind* selects one of
    ``commit``/``job``/``signal`` (unknown/empty -> all). Every event carries
    ``id``/``kind``/``title``/``detail``/``epoch``.
    """
    try:
        n = _clamp_activity_limit(limit)
        selected = str(kind or "all").strip().lower()
        if selected not in _ACTIVITY_KINDS:
            selected = "all"
        events: list = []
        if selected in ("all", "commit"):
            events.extend(_activity_commit_events(n))
        if selected in ("all", "job"):
            events.extend(_activity_job_events())
        if selected in ("all", "signal"):
            events.extend(_activity_signal_events(n))
        events.sort(key=_activity_sort_key, reverse=True)
        return events[:n]
    except Exception:
        return []


def _diff_activity_events(known_ids: object, current: object) -> list:
    """Events in *current* whose id is absent from *known_ids* (never raises).

    The SSE loop snapshots ids at connect time so the initial backlog is
    never pushed; only genuinely new events diff out afterwards.
    """
    try:
        known = set(str(i) for i in (known_ids or []))
    except Exception:
        known = set()
    fresh = []
    try:
        rows = list(current or [])  # type: ignore[arg-type]
    except Exception:
        return []
    for event in rows:
        if not isinstance(event, dict):
            continue
        try:
            ident = str(event.get("id") or "")
        except Exception:
            continue
        if ident and ident not in known:
            fresh.append(event)
    return fresh


def _live_muse_count() -> int:
    out = _run(["ps", "-ax", "-o", "command="], timeout=5)
    if out is None:
        return 0
    return sum(1 for ln in out.splitlines()
               if "muse" in ln and "exec" in ln)


def _worktree_count() -> int:
    out = _run(["git", "worktree", "list", "--porcelain"], timeout=10)
    if not out:
        return 0
    return sum(1 for ln in out.splitlines() if ln.startswith("worktree "))


def _dashboard_mtimes(repo: Path) -> dict[str, float | None]:
    mtimes: dict[str, float | None] = {}
    for rel in DASHBOARD_HTML:
        try:
            mtimes[rel.split("/")[-1]] = (repo / rel).stat().st_mtime
        except OSError:
            mtimes[rel.split("/")[-1]] = None
    return mtimes


def _refresh_queue_snapshot(state: CockpitState) -> None:
    """Best-effort queue snapshot refresh (never raises, never blocks).

    Note [Single server-owned remote queue (Lane 97)]:
    ``remote_queue.snapshot()`` is the single source of truth — no merge
    with ``BUILDQUEUE.md`` ground truth (that file is declarative intake
    only, synced into the queue by ``probe_remotes`` before dispatch).
    """
    try:
        from scripts import remote_queue as _rq
    except ImportError:
        try:
            import remote_queue as _rq  # type: ignore[no-redef]
        except ImportError:
            return
    try:
        snap = _rq.snapshot()
    except Exception:
        return
    with state.lock:
        state.queue = snap


def _merge_buildqueue_snapshot(snap: dict, repo: Path) -> None:
    """Fold ``BUILDQUEUE.md`` queued/completed + runtime running rows in.

    ``BUILDQUEUE.md`` is the live ground truth feeding idle Macs (See Lane
    79/78B): its ``## Queued`` and ``## Completed (Recent)`` items plus the
    ephemeral ``buildqueue-runtime.json`` running map are appended to the
    server-owned ``remote_queue`` snapshot (deduplicated by job id) so
    ``/api/queue`` and ``/partials/queue`` reflect both. Never raises.
    """
    try:
        from scripts import buildqueue as _bq
    except ImportError:
        try:
            import buildqueue as _bq  # type: ignore[no-redef]
        except ImportError:
            return
    try:
        runtime_path = os.environ.get("JVM_GHC_BUILDQUEUE_RUNTIME",
                                      _bq.DEFAULT_RUNTIME)
        st = _bq.list_state(str(repo / "BUILDQUEUE.md"), runtime_path)
    except Exception:
        return
    if not isinstance(st, dict):
        return
    queued = snap.setdefault("queued", [])
    recent = snap.setdefault("recent", [])
    running = snap.setdefault("running", [])
    counts = snap.setdefault("counts", {})
    seen = {str(r.get("id")) for rows in (queued, recent, running)
            for r in (rows if isinstance(rows, list) else [])
            if isinstance(r, dict) and r.get("id")}

    def _bump(key: str) -> None:
        try:
            counts[key] = int(counts.get(key, 0)) + 1
        except (TypeError, ValueError):
            counts[key] = 1

    for job in st.get("queued", []) or []:
        if not isinstance(job, dict):
            continue
        jid = str(job.get("id") or "")
        if not jid or jid in seen:
            continue
        seen.add(jid)
        _cmd = job.get("cmd")
        if not isinstance(_cmd, str) and isinstance(job.get("preset"), str):
            _cmd = "preset:" + str(job.get("preset"))
        queued.append({"id": jid, "label": job.get("title", jid),
                       "priority": job.get("priority", "P1"),
                       "host": job.get("host", "any"), "status": "queued",
                       "rc": None, "elapsed_s": None,
                       "remote_log": None, "cmd": _cmd})
        _bump("queued")
    running_map = st.get("running", {}) or {}
    if isinstance(running_map, dict):
        for jid, info in running_map.items():
            jid = str(jid)
            if jid in seen:
                continue
            seen.add(jid)
            info = info if isinstance(info, dict) else {}
            running.append({"id": jid,
                            "label": info.get("label", jid),
                            "priority": info.get("priority", "P1"),
                            "host": info.get("host", "any"),
                            "status": "running", "rc": None,
                            "elapsed_s": None,
                            "remote_log": info.get("remote_log"),
                            "cmd": info.get("cmd")})
            _bump("running")
    for job in st.get("completed", []) or []:
        if not isinstance(job, dict):
            continue
        jid = str(job.get("id") or "")
        if not jid or jid in seen:
            continue
        seen.add(jid)
        recent.append({"id": jid, "label": job.get("title", jid),
                       "priority": job.get("priority", "P1"),
                       "host": job.get("host", "any"), "status": "done",
                       "rc": job.get("rc"), "elapsed_s": None})
        _bump("done")


def _offline_remote_entry(host: str, detail: str) -> dict:
    """Offline-shaped remote entry for *host* (never raises)."""
    return {"host": host, "state": "offline", "detail": detail,
            "progress_pct": None, "eta": "",
            "disk_used_pct": None, "disk_avail_gb": None,
            "disk_total_gb": None, "disk_used_gb": None}


def _parse_direct_probe(host: str, out: str) -> dict:
    """Parse ``_REMOTE_PROBE_CMD`` output into a remote entry (never raises).

    Portable across Linux and macOS: ``HOST_UP`` gates reachability,
    ``DISK_KB`` carries ``df -Pk`` numbers, ``NCPU`` is informational,
    and any other non-empty line is a worker-job line (``active``).
    """
    if not out or "HOST_UP" not in out:
        return _offline_remote_entry(
            host, "SSH unreachable (direct probe timeout)")
    entry = _offline_remote_entry(host, "reachable, queue idle")
    entry["state"] = "idle"
    ncpu = ""
    jobs: list[str] = []
    try:
        for raw_ln in out.splitlines():
            ln = raw_ln.strip()
            if not ln or ln == "HOST_UP":
                continue
            if ln.startswith("DISK_KB:"):
                parts = ln.split(":")
                try:
                    total_kb = int(parts[1].strip())
                    used_kb = int(parts[2].strip())
                    avail_kb = int(parts[3].strip())
                except (ValueError, IndexError):
                    continue
                if total_kb <= 0 or used_kb < 0 or avail_kb < 0:
                    continue
                kib_per_gib = 1024.0 * 1024.0
                entry["disk_total_gb"] = round(total_kb / kib_per_gib, 1)
                entry["disk_used_gb"] = round(used_kb / kib_per_gib, 1)
                entry["disk_avail_gb"] = round(avail_kb / kib_per_gib, 1)
                try:
                    cap_raw = parts[4].strip().rstrip("%")
                    entry["disk_used_pct"] = max(
                        0, min(100, int(round(float(cap_raw)))))
                except (ValueError, IndexError):
                    pass
                continue
            if ln.startswith("NCPU:"):
                ncpu = ln[5:].strip()
                continue
            if "load average" in ln:
                continue
            jobs.append(ln[:120])
    except Exception:
        pass
    if jobs:
        entry["state"] = "active"
        entry["detail"] = jobs[0]
    elif ncpu:
        entry["detail"] = "reachable, queue idle (ncpu=" + ncpu + ")"
    return entry


def _probe_remote_direct(repo: Path, host: str,
                         timeout_s: int = 15) -> dict | None:
    """Direct bounded SSH probe of one builder (never raises).

    Uses ``scripts/remote_ssh.sh`` (which rewrites the ``x86_64-linux-9``
    alias) with the portable ``_REMOTE_PROBE_CMD``; returns ``None``
    when the script is missing, SSH fails, or output is unusable.
    """
    try:
        script = repo / "scripts" / "remote_ssh.sh"
        if not script.exists():
            return None
        proc = subprocess.run(
            ["timeout", str(timeout_s), str(script), host,
             _REMOTE_PROBE_CMD],
            cwd=str(repo), capture_output=True, text=True,
            timeout=timeout_s + 5)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    try:
        return _parse_direct_probe(host, proc.stdout or "")
    except Exception:
        return None


def probe_remotes(state: CockpitState) -> None:
    """Refresh cached remote status (background thread; never blocks HTTP).

    Delegates to ``render_project_dashboard.py --probe-remotes`` so the live
    Project Cockpit HTML/JSON and ``project-live-remotes.json`` always reflect
    real running jobs (``active`` / ``idle`` / ``offline``), not just SSH ping.
    When ``state.dispatch_queue`` is on, idle hosts are then fed from the
    server-owned ``remote_queue`` (See Note [Flicker-free remote/queue
    updates]: no ``gen`` bump here, the live SSE payload patches in place).
    """
    try:
        subprocess.run(
            ["timeout", "60", "python3",
             "scripts/render_project_dashboard.py", "--probe-remotes"],
            cwd=str(state.repo), capture_output=True, text=True,
            timeout=65)
    except (OSError, subprocess.TimeoutExpired):
        pass
    live_path = state.repo / "docs" / "reports" / "project-live-remotes.json"
    fresh = None
    try:
        data = json.loads(live_path.read_text(encoding="utf-8"))
        if isinstance(data, dict) and isinstance(data.get("hosts"), list):
            fresh = data["hosts"]
    except (OSError, ValueError):
        fresh = None
    if fresh is not None:
        with state.lock:
            state.remotes = fresh
            state.last_remote_probe = time.time()
        # Note [x86_64-linux-9 direct-probe merge]: the dashboard probe
        # only knows the Darwin fleet, so any ``REMOTE_HOSTS`` entry it
        # did not report (today: ``x86_64-linux-9``) is probed directly
        # here -- one bounded SSH call per missing host -- and merged in.
        # This keeps the cockpit display complete and lets
        # ``dispatch_once`` below feed idle linux-9 automatically. Only
        # missing hosts are probed, so the Darwin tick cost is unchanged.
        try:
            with state.lock:
                known = {str(r.get("host", ""))
                         for r in state.remotes if isinstance(r, dict)}
            missing = [h for h in REMOTE_HOSTS if h not in known]
        except Exception:
            missing = []
        extra: list[dict] = []
        for host in missing:
            try:
                entry = _probe_remote_direct(state.repo, host)
            except Exception:
                entry = None
            extra.append(entry if isinstance(entry, dict)
                         else _offline_remote_entry(
                             host, "direct probe unavailable"))
        if extra:
            try:
                with state.lock:
                    have = {str(r.get("host", ""))
                            for r in state.remotes if isinstance(r, dict)}
                    state.remotes.extend(
                        e for e in extra if e.get("host") not in have)
            except Exception:
                pass
    else:
        with state.lock:
            state.last_remote_probe = time.time()
    # Note [Single server-owned remote queue (Lane 97)]: ONE clean flow —
    # (1) sync BUILDQUEUE.md intake + standing rules into remote-queue.json
    # (guarded by ``state.dispatch_queue``, fail-closed, never raises),
    # (2) dispatch queued jobs onto idle Macs via ``remote_queue`` ONCE,
    # (3) refresh ``state.queue`` from ``remote_queue.snapshot()``.
    # The legacy dual-dispatch and snapshot-merge paths are retired from
    # the live tick: intake now flows through the sync helper above.
    if getattr(state, "dispatch_queue", False):
        try:
            try:
                from scripts import buildqueue as _bq
            except ImportError:
                import buildqueue as _bq  # type: ignore[no-redef]
            with state.lock:
                _hosts_now = [dict(r) for r in state.remotes]
            if hasattr(_bq, "sync_into_remote_queue"):
                _bq.sync_into_remote_queue(
                    _hosts_now, str(state.repo / "BUILDQUEUE.md"),
                    str(state.repo))
        except Exception:
            pass
        try:
            from scripts import remote_queue as _rq
        except ImportError:
            try:
                import remote_queue as _rq  # type: ignore[no-redef]
            except ImportError:
                _rq = None  # type: ignore[assignment]
        if _rq is not None:
            try:
                with state.lock:
                    hosts_now = [dict(r) for r in state.remotes]
                _rq.dispatch_once(hosts_now)
            except Exception:
                pass
    _refresh_queue_snapshot(state)
    # Lane 91: auto-diagnose failed/warn remote jobs via the dedicated
    # RCA worker without waiting for a human click. Guarded by
    # dispatch_queue so unit tests (dispatch off) stay isolated; never
    # raises and never blocks the probe tick.
    if getattr(state, "dispatch_queue", False):
        try:
            try:
                from scripts import rca_worker as _rca_w
            except ImportError:
                import rca_worker as _rca_w  # type: ignore[no-redef]
            _rca_w.sweep(state.repo)
        except Exception:
            pass
    if getattr(state, "dispatch_queue", False):
        _watchdog_check_running_jobs(state)
    # Note [Remote linux-9 fleet tick (w254-12)]: refresh the reconciled
    # fleet snapshot when stale (background tick only, bounded, never
    # raises) so ``/api/live`` + ``/api/remote-fleet`` stay fresh without
    # SSH on the HTTP request path.
    try:
        refresh_remote_fleet_linux9(state.repo)
    except Exception:
        pass


def _watchdog_check_running_jobs(state: CockpitState) -> None:
    """Detect ghost/stalled running jobs on every remote probe tick.

    - If a running job's host is probed ``idle`` for 2 consecutive ticks
      (~90s), alert once so ghost entries never linger silently.
    - If a running job exceeds 2h elapsed without finishing, emit a single
      ``[STUCK JOB WATCHDOG]`` alert to ``feedback_pane`` (never repeats
      for the same job id).
    """
    try:
        with state.lock:
            probed_by_host = {
                str(r.get("host") or ""): str(r.get("state") or "")
                for r in state.remotes if isinstance(r, dict)
            }
            running = list((state.queue or {}).get("running") or [])
        active_ids: set[str] = set()
        for job in running:
            if not isinstance(job, dict):
                continue
            jid = str(job.get("id") or "")
            host = str(job.get("host") or "")
            elapsed = float(job.get("elapsed_s") or 0.0)
            if not jid:
                continue
            active_ids.add(jid)
            if probed_by_host.get(host) == "idle" and elapsed > 90.0:
                ticks = state.watchdog_idle_ticks.get(jid, 0) + 1
                state.watchdog_idle_ticks[jid] = ticks
                if ticks >= 2 and jid not in state.watchdog_alerted:
                    state.watchdog_alerted.add(jid)
                    msg = (f"[STUCK JOB WATCHDOG | {jid} | {host}] "
                           f"Marked running ({int(elapsed)}s) but host probed "
                           f"idle for {ticks} consecutive ticks — inspect/reap.")
                    if not getattr(state, "no_tmux_feedback", False):
                        send_feedback_to_tmux(
                            msg, getattr(state, "feedback_pane",
                                         feedback_pane_default()))
            else:
                state.watchdog_idle_ticks.pop(jid, None)
            try:
                job_to_s = float(job.get("timeout_s") or 0)
            except (TypeError, ValueError):
                job_to_s = 0.0
            limit_s = max(7200.0, job_to_s * 0.90)
            if elapsed > limit_s and jid not in state.watchdog_alerted:
                liveness = None
                try:
                    try:
                        from scripts import remote_queue as _rq
                    except ImportError:
                        import remote_queue as _rq  # type: ignore[no-redef]
                    liveness = _rq.probe_job_liveness(
                        job, log_path=job.get("log_path"))
                except Exception:
                    liveness = None
                if liveness is not None and not liveness.get("should_alert", True):
                    continue
                state.watchdog_alerted.add(jid)
                reason_tag = ""
                if isinstance(liveness, dict) and liveness.get("reason"):
                    reason_tag = f" [liveness={liveness['reason']}]"
                msg = (f"[STUCK JOB WATCHDOG | {jid} | {host}] "
                       f"Running for {int(elapsed // 60)}m (>{int(limit_s // 60)}m) — "
                       f"label={job.get('label', '')}{reason_tag}. Check if stalled.")
                if not getattr(state, "no_tmux_feedback", False):
                    send_feedback_to_tmux(
                        msg, getattr(state, "feedback_pane",
                                     feedback_pane_default()))
        for old_id in list(state.watchdog_idle_ticks.keys()):
            if old_id not in active_ids:
                state.watchdog_idle_ticks.pop(old_id, None)
    except Exception:
        pass


def remote_daemon(state: CockpitState,
                  stop: threading.Event | None = None,
                  interval: float = 45.0) -> None:
    # Note [Event-driven remote wake with poll fallback]: the 45s ``interval``
    # is strictly a poll fallback for external host events (MDM reboots,
    # live CPU/disk telemetry). ``state.remote_wake`` wakes the tick
    # immediately on enqueue / ``POST /api/wake`` / queue-file changes.
    while True:
        if stop is not None and stop.is_set():
            return
        wake = getattr(state, "remote_wake", None)
        # Clear before the tick (never after): a wake set during
        # ``probe_remotes`` stays set so the wait below returns at once;
        # clearing after the probe could wipe such a wake and stall the
        # tick for a full ``interval``.
        if wake is not None:
            try:
                wake.clear()
            except Exception:
                pass
        probe_remotes(state)
        if wake is None:
            if stop is None:
                time.sleep(interval)
            elif stop.wait(interval):
                return
            continue
        if stop is None:
            wake.wait(timeout=interval)
            continue
        deadline = time.monotonic() + interval
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                break
            # ``wake.wait`` returns immediately when set; the short
            # slice bounds ``stop`` latency to ~50ms either way.
            try:
                if wake.wait(timeout=min(remaining, 0.05)):
                    break
            except Exception:
                if wake.is_set():
                    break
            if stop.is_set():
                return


def probe_quotas(state: CockpitState) -> None:
    """Refresh the cached agent-quota snapshot (never raises, never blocks).

    Delegates to ``scripts/agent_quotas.probe_agent_quotas`` (parallel
    CodexBarCLI probes, ``timeout_s=15``) across all five providers
    (``muse``, ``antigravity``, ``claude``, ``codex``, ``grok``). The
    normalized snapshot is PII-free by construction (See ``agent_quotas``
    Note on privacy). ``grok`` is consumed cleanly: when the installed
    ``agent_quotas`` predates the provider (absent ``PROVIDER_LABELS``
    entry or rejected ``providers`` kwarg), the probe falls back to the
    default provider set and ``normalize_entry``'s capitalized fallback
    label, so the Grok card still renders instead of failing the probe.
    """
    try:
        try:
            from scripts import agent_quotas as _aq
        except ImportError:
            import agent_quotas as _aq  # type: ignore[no-redef]
        try:
            snap = _aq.probe_agent_quotas(
                providers=("muse", "antigravity", "claude", "codex", "grok"))
        except TypeError:
            snap = _aq.probe_agent_quotas()
    except Exception:
        return
    if not isinstance(snap, dict):
        return
    try:
        with state.lock:
            state.quotas = snap
            state.last_quota_probe = time.time()
    except Exception:
        pass


def quota_daemon(state: CockpitState,
                 stop: threading.Event | None = None,
                 interval: float = 180.0) -> None:
    """Background agent-quota refresher (every 180s; never raises)."""
    while True:
        if stop is not None and stop.is_set():
            return
        probe_quotas(state)
        if stop is None:
            time.sleep(interval)
        elif stop.wait(interval):
            return


def quota_snapshot(state: CockpitState) -> dict:
    """Thread-safe copy of the cached quota snapshot (never raises)."""
    try:
        with state.lock:
            quotas = state.quotas
        return json.loads(json.dumps(quotas)) if quotas else {}
    except Exception:
        return {}


# Note [Remote linux-9 fleet visibility (w254-12)]: the 16-lane
# ``x86_64-linux-9`` fleet snapshot written by
# ``scripts/fleet_remote_reconcile.py status`` is ingested read-only here.
# ``remote_fleet_snapshot`` fails closed to zero lanes; ``live_payload``
# and ``GET /api/remote-fleet`` surface it; the background ``probe_remotes``
# tick refreshes a stale snapshot via the reconciler (bounded, never
# raises, never on the HTTP request path).
REMOTE_FLEET_LINUX9_HOST = "x86_64-linux-9"
REMOTE_FLEET_LINUX9_PATH = Path("/tmp/jvm-ghc-events/remote-fleet-linux9.json")
REMOTE_FLEET_MAX_LANES = 16
REMOTE_FLEET_STALE_AFTER_S = 300.0


def remote_fleet_snapshot(path: object = None) -> dict:
    """Read-only linux-9 remote-fleet snapshot (never raises).

    Returns ``{"host": ..., "lanes": [...], "updated_at": ...,
    "stale": bool}``; missing/corrupt content yields zero lanes.
    """
    empty: dict = {"host": REMOTE_FLEET_LINUX9_HOST, "lanes": [],
                   "updated_at": "", "stale": True}
    try:
        src = Path(path) if path is not None else REMOTE_FLEET_LINUX9_PATH
        raw = src.read_text(encoding="utf-8")
        data = json.loads(raw)
    except (OSError, ValueError, TypeError):
        return dict(empty)
    if not isinstance(data, dict):
        return dict(empty)
    lanes_raw = data.get("lanes")
    if not isinstance(lanes_raw, list):
        lanes_raw = []
    lanes: list[dict] = []
    for entry in lanes_raw[:REMOTE_FLEET_MAX_LANES]:
        if not isinstance(entry, dict):
            continue
        try:
            slot = int(entry.get("slot", len(lanes)))
        except (TypeError, ValueError):
            continue
        if slot < 0 or slot >= REMOTE_FLEET_MAX_LANES:
            continue
        try:
            elapsed = float(entry.get("elapsed_s", 0.0))
        except (TypeError, ValueError):
            elapsed = 0.0
        lanes.append({
            "slot": slot,
            "task": str(entry.get("task", "") or "")[:160],
            "branch": str(entry.get("branch", "") or "")[:160],
            "elapsed_s": max(0.0, elapsed),
            "state": str(entry.get("state", "") or "")[:32],
        })
    lanes.sort(key=lambda lane: lane["slot"])
    stale = True
    try:
        src_path = Path(path) if path is not None \
            else REMOTE_FLEET_LINUX9_PATH
        stale = (time.time() - src_path.stat().st_mtime) > \
            REMOTE_FLEET_STALE_AFTER_S
    except OSError:
        stale = True
    try:
        updated_at = str(data.get("updated_at", "") or "")
    except Exception:
        updated_at = ""
    return {"host": REMOTE_FLEET_LINUX9_HOST, "lanes": lanes,
            "updated_at": updated_at, "stale": stale}


def refresh_remote_fleet_linux9(repo: Path,
                                max_age_s: float = REMOTE_FLEET_STALE_AFTER_S,
                                timeout_s: int = 120) -> None:
    """Refresh a stale linux-9 snapshot via the reconciler (never raises).

    Background-tick only: skips when the snapshot is fresh, otherwise runs
    ``fleet_remote_reconcile.py status --json`` bounded by ``timeout_s``.
    """
    try:
        try:
            age = time.time() - REMOTE_FLEET_LINUX9_PATH.stat().st_mtime
        except OSError:
            age = float("inf")
        if age <= max_age_s:
            return
        script = Path(repo) / "scripts" / "fleet_remote_reconcile.py"
        if not script.exists():
            return
        subprocess.run(
            ["python3", str(script), "status", "--json"],
            cwd=str(repo), capture_output=True, text=True,
            timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired, ValueError):
        pass
    except Exception:
        pass


def run_refresh(state: CockpitState) -> None:
    """Run the refresh driver once; always clears ``refreshing``."""
    try:
        subprocess.run(
            ["python3", "scripts/refresh_all_dashboards.py"],
            cwd=str(state.repo), capture_output=True, text=True,
            timeout=1500)
    except (OSError, subprocess.TimeoutExpired):
        pass
    finally:
        with state.lock:
            state.refreshing = False
            state.refresh_thread = None
            state.gen += 1


def request_refresh(state: CockpitState) -> bool:
    """Start one serialized background refresh; False when already running."""
    with state.lock:
        if state.refreshing:
            return False
        state.refreshing = True
        thread = threading.Thread(target=run_refresh, args=(state,),
                                  daemon=True)
        state.refresh_thread = thread
        thread.start()
        return True


def feedback_jsonl_path() -> Path:
    """JSONL sink for annotations (env-overridable for hermetic tests)."""
    override = os.environ.get("JVM_GHC_FEEDBACK_JSONL")
    if override:
        return Path(override)
    return FEEDBACK_JSONL


def feedback_pane_default() -> str:
    """Default tmux target pane (env-overridable, CLI wins)."""
    return os.environ.get("JVM_GHC_FEEDBACK_PANE", "jvm-ghc-neon-supervisor")


def format_feedback_message(page: str, selector: str, note: str,
                             text_snippet: str,
                             selected_text: str = "") -> str:
    """One-line ``[COCKPIT FEEDBACK | page | selector] note`` summary.

    Non-empty *selected_text* (trimmed, capped at 240 chars) is appended
    as ``sel="..."`` so the ``--feedback-pane`` session sees the exact
    highlighted passage.
    """
    base = ("[COCKPIT FEEDBACK | %s | %s] %s (context: %s)"
            % (page or "?", selector or "?", note or "",
               (text_snippet or "")[:140]))
    sel = (selected_text or "").strip()[:240]
    if sel:
        base += ' sel="%s"' % sel
    return base


def log_feedback(record: dict,
                 path: Path | None = None) -> Path:
    """Append one JSON line to the feedback sink (flock-guarded)."""
    dest = path if path is not None else feedback_jsonl_path()
    dest.parent.mkdir(parents=True, exist_ok=True)
    line = json.dumps(record, sort_keys=True) + "\n"
    with open(dest, "a", encoding="utf-8") as fh:
        try:
            fcntl.flock(fh, fcntl.LOCK_EX)
            fh.write(line)
            fh.flush()
        finally:
            try:
                fcntl.flock(fh, fcntl.LOCK_UN)
            except OSError:
                pass
    return dest


def send_feedback_to_tmux(message: str,
                          pane: str = "jvm-ghc-neon-supervisor") -> bool:
    """Forward *message* to tmux *pane* (or logical role) via bounded send-keys.

    First ``send-keys -t <pane> -l <message>`` (literal, bracketed-paste
    safe: no key interpretation), then after a 0.4s pause ``send-keys -t
    <pane> C-m`` (Enter). Each call is bounded by ``timeout 5``. Returns
    True only when both succeed; missing tmux (or any failure) returns
    False instead of raising.
    """
    if not pane:
        return False
    target = pane
    if not str(pane).startswith("%"):
        try:
            from scripts import tmux_roles as _tr
        except ImportError:
            try:
                import tmux_roles as _tr  # type: ignore[no-redef]
            except ImportError:
                _tr = None  # type: ignore[assignment]
        if _tr is not None:
            resolved = _tr.resolve_pane(str(pane))
            if not resolved:
                return False
            target = resolved
    try:
        first = subprocess.run(
            ["timeout", "5", "tmux", "send-keys", "-t", target,
             "-l", message],
            capture_output=True, text=True, timeout=10)
    except (OSError, subprocess.SubprocessError):
        return False
    if first.returncode != 0:
        return False
    try:
        time.sleep(0.4)
    except Exception:
        pass
    try:
        second = subprocess.run(
            ["timeout", "5", "tmux", "send-keys", "-t", target, "C-m"],
            capture_output=True, text=True, timeout=10)
    except (OSError, subprocess.SubprocessError):
        return False
    return second.returncode == 0


def cancel_queued_job(job_id: str) -> tuple[bool, str]:
    """Cancel one queued job via ``remote_queue``; (ok, message)."""
    job_id = (job_id or "").strip()
    if not job_id:
        return False, "missing job id"
    try:
        from scripts import remote_queue as _rq
    except ImportError:
        try:
            import remote_queue as _rq  # type: ignore[no-redef]
        except ImportError:
            return False, "remote_queue unavailable"
    import types
    args = types.SimpleNamespace(id=job_id, state_file=None)
    buf = io.StringIO()
    try:
        import contextlib
        with contextlib.redirect_stdout(buf):
            code = _rq.cmd_cancel(args)
    except SystemExit as exc:
        code = int(exc.code or 1)
    except Exception as exc:
        return False, "cancel failed: %s" % exc
    if code != 0:
        err = buf.getvalue().strip()
        return False, err or ("unknown job id %r" % job_id)
    return True, "cancelled"


def _queue_pill(counts: dict, key: str, label: str, cls: str) -> str:
    try:
        n = int(counts.get(key, 0))
    except (TypeError, ValueError):
        n = 0
    return ('<span class="pill %s" data-qpill="%s">%s (%d)</span>'
            % (cls, html.escape(key, quote=True),
               html.escape(label), n))


_QUEUE_PRI_RANK = {"P0": 0, "P1": 1, "P2": 2}


def _row_warn_info(row: dict | None) -> tuple[bool, int]:
    """``(is_warn, fail_count)`` for a queue row (never raises).

    Closed-loop RCA (Lane 85): a completed ``rc=0`` job whose log hides
    failures (``masked_failure`` on the row, an embedded ``rca`` dict,
    or a saved RCA with ``severity == "warn"``) renders an amber
    ``warn`` pill instead of green ``done``.
    """
    try:
        if isinstance(row, dict):
            if row.get("masked_failure") is True:
                try:
                    return True, int(row.get("fail_count") or 1)
                except (TypeError, ValueError):
                    return True, 1
            rca = row.get("rca")
            if isinstance(rca, dict) and (
                    rca.get("masked_failure") is True
                    or rca.get("severity") == "warn"):
                try:
                    return True, int(rca.get("fail_count") or 1)
                except (TypeError, ValueError):
                    return True, 1
            jid = str(row.get("id") or "")
            if row.get("status") in ("done", "failed") and jid:
                try:
                    from scripts import job_rca as _rca
                except ImportError:
                    import job_rca as _rca  # type: ignore[no-redef]
                saved = _rca.load_rca(jid)
                if isinstance(saved, dict) and (
                        saved.get("masked_failure") is True
                        or saved.get("severity") == "warn"):
                    try:
                        return True, int(saved.get("fail_count") or 1)
                    except (TypeError, ValueError):
                        return True, 1
    except Exception:
        pass
    return False, 0


def _queue_status_cell(status: str, rc: object,
                       row: dict | None = None) -> str:
    """Compact status pill; exit code / fail count live in the ``title`` tooltip."""
    rc_s = "n/a" if rc is None else html.escape(str(rc))
    is_warn, fails = _row_warn_info(row)
    if is_warn and (status in ("done", "failed") or rc == 0):
        return ('<span class="pill amber" title="rc=%s \u00b7 %d fails">warn</span>'
                % (rc_s, fails))
    if status == "done":
        return ('<span class="pill slate" title="rc=%s">done</span>' % rc_s)
    if status == "failed":
        return ('<span class="pill amber" title="rc=%s">failed</span>' % rc_s)
    if status == "running":
        return ('<span class="pill green">%s</span>'
                % html.escape(status))
    if status == "queued":
        return ('<span class="pill blue">%s</span>'
                % html.escape(status))
    return ('<span class="pill slate">%s</span>' % html.escape(status))


def _queue_log_button(job_id: object, remote_log: object = None) -> str:
    """Compact ``Log`` button opening the ``#jobLogModal`` viewer (Lane 81)."""
    job = html.escape(str(job_id), quote=True)
    title = html.escape(str(remote_log or job_id), quote=True)
    return (
        ' <button type="button" class="q-log-btn" '
        'data-job-id="%s" title="%s">Log</button>' % (job, title))


def _queue_investigate_button(row: dict) -> str:
    """Compact ``Investigate`` button (Lane 85: Running/Failed/Warn rows)."""
    if not isinstance(row, dict) or not row.get("id"):
        return ""
    st = str(row.get("status", ""))
    if st not in ("running", "failed"):
        show, _ = _row_warn_info(row)
        if not show:
            return ""
    job = html.escape(str(row.get("id")), quote=True)
    return (
        ' <button type="button" class="q-inv-btn" '
        'data-job-id="%s" title="Investigate %s">Investigate</button>'
        % (job, job))


def _queue_cancel_button(job_id: object) -> str:
    job = html.escape(str(job_id), quote=True)
    return (
        ' <button type="button" class="queue-cancel" '
        'hx-post="/api/queue/cancel" hx-target="#remote-queue-panel" '
        'hx-swap="innerHTML" hx-vals="{&quot;id&quot;: &quot;%s&quot;}"'
        '>Cancel</button>' % job)


def queue_partial_html(queue: dict) -> str:
    """Inner HTML for ``#remote-queue-panel`` (HTMX partial + static).

    Three bands in fixed order: ``Waiting (Queued)`` (priority-ordered
    ``P0 > P1 > P2`` with ``Cancel``), ``Active (Running)`` in the
    middle (green dot + host + elapsed), then ``Last 5 Completed``
    (strictly the 5 most recent, ``done (rc=0)`` / ``failed (rc=N)``).
    """
    queue = queue if isinstance(queue, dict) else {}
    counts = queue.get("counts", {}) if isinstance(
        queue.get("counts", {}), dict) else {}
    running = queue.get("running", [])
    queued = queue.get("queued", [])
    recent = queue.get("recent", [])
    if not isinstance(running, list):
        running = []
    if not isinstance(queued, list):
        queued = []
    if not isinstance(recent, list):
        recent = []
    pills = (
        _queue_pill(counts, "running", "Running", "green")
        + _queue_pill(counts, "queued", "Queued", "blue")
        + _queue_pill(counts, "done", "Recent Done", "slate"))
    pri_cls = {"P0": "amber", "P1": "blue", "P2": "slate"}
    waiting = sorted(
        [r for r in queued if isinstance(r, dict)],
        key=lambda r: _QUEUE_PRI_RANK.get(str(r.get("priority", "P1")), 1))
    def _fmt_elapsed_s(val: object) -> str:
        try:
            s = float(val)  # type: ignore[arg-type]
        except (TypeError, ValueError):
            return "n/a"
        if s != s or s < 0:
            return "n/a"
        if s < 60:
            return f"{int(s)}s"
        if s < 3600:
            return f"{int(s // 60)}m"
        return f"{int(s // 3600)}h {int((s % 3600) // 60)}m"

    def _short_host(host: object) -> str:
        short = _SHORT_HOST_RE.sub(r"mac-\1", str(host or ""))
        return _SHORT_LINUX_HOST_RE.sub(r"linux-\1", short)

    wrows: list[str] = []
    for row in waiting:
        pri = str(row.get("priority", "P1"))
        st = str(row.get("status", "queued"))
        cancel = (_queue_cancel_button(row.get("id"))
                  if st == "queued" and row.get("id") else "")
        lbl = html.escape(str(row.get("label", "")))
        host_raw = str(row.get("host", ""))
        wait_s = html.escape(_fmt_elapsed_s(row.get("elapsed_s")))
        if row.get("rc") is not None:
            wait_s += " &middot; rc=" + html.escape(str(row.get("rc")))
        wrows.append(
            "<tr>"
            '<td><span class="pill %s">%s</span></td>'
            '<td class="mono q-job" title="%s">%s</td>'
            '<td class="mono" title="%s">%s</td>'
            '<td class="q-status">%s%s</td>'
            '<td class="mono">%s</td></tr>'
            % (pri_cls.get(pri, "slate"), html.escape(pri),
               lbl, lbl,
               html.escape(host_raw), html.escape(_short_host(host_raw)),
               _queue_status_cell(st, row.get("rc"), row), cancel,
               wait_s))
    if not wrows:
        wrows.append('<tr><td colspan="5"><p class="k-sub">'
                     'No waiting builds</p></td></tr>')
    waiting_html = (
        "<table><thead><tr><th>Priority</th><th>Job</th><th>Host</th>"
        "<th>Status</th><th>Wait</th></tr></thead><tbody>"
        + "".join(wrows) + "</tbody></table>")
    actives = [r for r in running if isinstance(r, dict)]
    arows: list[str] = []
    for row in actives:
        st = str(row.get("status", "running"))
        log_btn = (_queue_log_button(row.get("id"), row.get("remote_log"))
                   if row.get("id") else "")
        lbl = html.escape(str(row.get("label", "")))
        host_raw = str(row.get("host", ""))
        arows.append(
            "<tr>"
            '<td class="mono q-job" title="%s">%s</td>'
            '<td class="mono" title="%s"><span class="dot g"></span>%s</td>'
            '<td class="mono">%s</td>'
            '<td class="q-status">%s%s</td></tr>'
            % (lbl, lbl,
               html.escape(host_raw), html.escape(_short_host(host_raw)),
               html.escape(_fmt_elapsed_s(row.get("elapsed_s"))),
               _queue_status_cell(st, row.get("rc"), row),
               log_btn + _queue_investigate_button(row)))
    if not arows:
        arows.append('<tr><td colspan="4"><p class="k-sub">'
                     'No active builds</p></td></tr>')
    active_html = (
        "<table><thead><tr><th>Job</th><th>Host</th>"
        "<th>Elapsed</th><th>Status</th></tr></thead><tbody>"
        + "".join(arows) + "</tbody></table>")
    dones = [r for r in recent[:5] if isinstance(r, dict)]
    drows: list[str] = []
    for row in dones:
        st = str(row.get("status", "done"))
        log_btn = (_queue_log_button(row.get("id"), row.get("remote_log"))
                   if row.get("id") else "")
        lbl = html.escape(str(row.get("label", "")))
        host_raw = str(row.get("host", ""))
        drows.append(
            "<tr>"
            '<td class="mono q-job" title="%s">%s</td>'
            '<td class="mono" title="%s">%s</td>'
            '<td class="mono">%s</td>'
            '<td class="q-status">%s%s</td></tr>'
            % (lbl, lbl,
               html.escape(host_raw), html.escape(_short_host(host_raw)),
               html.escape(_fmt_elapsed_s(row.get("elapsed_s"))),
               _queue_status_cell(st, row.get("rc"), row),
               log_btn + _queue_investigate_button(row)))
    if not drows:
        drows.append('<tr><td colspan="4"><p class="k-sub">'
                     'No completed builds yet</p></td></tr>')
    done_html = (
        "<table><thead><tr><th>Job</th><th>Host</th>"
        "<th>Duration</th><th>Status</th></tr></thead><tbody>"
        + "".join(drows) + "</tbody></table>")
    body = ('<h4 class="qband">Waiting (Queued)</h4>%s'
            '<h4 class="qband">Active (Running)</h4>%s'
            '<h4 class="qband">Last 5 Completed</h4>%s'
            % (waiting_html, active_html, done_html))
    return ('<h3 class="block">Remote Build Queue</h3>'
            '<div class="queue-pills" data-qpills="1" '
            'hx-get="/partials/queue" hx-trigger="every 45s" '
            'hx-target="#remote-queue-panel" hx-swap="innerHTML">%s</div>'
            '<div data-qtable="1">%s</div>' % (pills, body))


def queue_snapshot(state: CockpitState) -> dict:
    """Thread-safe copy of the cached queue snapshot (never raises)."""
    try:
        with state.lock:
            queue = state.queue
        return json.loads(json.dumps(queue))
    except Exception:
        return {"counts": {"queued": 0, "running": 0, "done": 0,
                           "failed": 0, "cancelled": 0},
                "running": [], "queued": [], "recent": []}


# Note [Full compressed log archival] (Lane 84): ``GET /api/queue/log``
# serves full compressed local logs (``zstd``/``gzip``, 7-day TTL).
# ``job_id`` is strictly validated (``^[A-Za-z0-9._-]{1,80}$``:
# invalid/missing/unknown ids fail closed with 400/404 and zero file
# leakage). The job is looked up across both backends (server-owned
# ``remote_queue`` + ``BUILDQUEUE.md``); the default serves the last
# 400 lines (``truncated``/``total_lines``/``compressed``/``size_bytes``),
# ``?full=1`` serves the whole decompressed log, and completed jobs
# fetched over SSH are archived on-the-fly via ``job_log_store``.
_JOB_ID_RE = re.compile(r"^[A-Za-z0-9._-]{1,80}$")


def lookup_queue_job(job_id: str, repo: Path) -> dict | None:
    """Find one job across both queue backends (never raises).

    Returns ``{id, label, host, status, rc, cmd, remote_log}`` or None.
    """
    jid = str(job_id or "")
    if not jid:
        return None
    try:
        try:
            from scripts import remote_queue as _rq
        except ImportError:
            import remote_queue as _rq  # type: ignore[no-redef]
        snap = _rq.snapshot()
        # Note [Batch 139 single-pass band index]: one pass over the three
        # bands records the first row per id (band priority
        # running > queued > recent, first row wins within a band), then a
        # single O(1) lookup replaces the repeated per-band linear scans.
        by_id: dict[str, dict] = {}
        for band in ("running", "queued", "recent"):
            rows = snap.get(band, [])
            if not isinstance(rows, list):
                continue
            for row in rows:
                if not isinstance(row, dict):
                    continue
                # Note: keyed by ``str(id)`` exactly as the previous
                # per-band equality scan (including null/empty ids).
                rid = str(row.get("id"))
                if rid not in by_id:
                    by_id[rid] = row
        row = by_id.get(jid)
        if row is not None:
            return {
                "id": jid,
                "label": str(row.get("label", jid)),
                "host": row.get("host"),
                "status": str(row.get("status", "unknown")),
                "rc": row.get("rc"),
                "cmd": row.get("cmd"),
                "remote_log": row.get("remote_log"),
            }
    except Exception:
        pass
    try:
        try:
            from scripts import buildqueue as _bq
        except ImportError:
            import buildqueue as _bq  # type: ignore[no-redef]
        runtime_path = os.environ.get("JVM_GHC_BUILDQUEUE_RUNTIME",
                                      _bq.DEFAULT_RUNTIME)
        st = _bq.list_state(str(repo / "BUILDQUEUE.md"), runtime_path)
        running = st.get("running", {})
        if isinstance(running, dict) and jid in running:
            info = running[jid] if isinstance(running[jid], dict) else {}
            return {
                "id": jid,
                "label": str(info.get("label", jid)),
                "host": info.get("host"),
                "status": "running",
                "rc": None,
                "cmd": info.get("cmd"),
                "remote_log": info.get("remote_log"),
            }
        for job in st.get("queued", []) or []:
            if isinstance(job, dict) and str(job.get("id")) == jid:
                cmd = job.get("cmd")
                if not isinstance(cmd, str) and isinstance(
                        job.get("preset"), str):
                    cmd = "preset:" + str(job.get("preset"))
                return {
                    "id": jid,
                    "label": str(job.get("title", jid)),
                    "host": job.get("host"),
                    "status": "queued",
                    "rc": None,
                    "cmd": cmd,
                    "remote_log": None,
                }
        for job in st.get("completed", []) or []:
            if isinstance(job, dict) and str(job.get("id")) == jid:
                try:
                    rc = int(str(job.get("rc", "0")))
                except (TypeError, ValueError):
                    rc = None
                return {
                    "id": jid,
                    "label": str(job.get("title", jid)),
                    "host": job.get("host"),
                    "status": "done" if rc == 0 else "failed",
                    "rc": rc,
                    "cmd": job.get("cmd"),
                    "remote_log": None,
                }
    except Exception:
        pass
    return None


def builder_local_log_path(job_id: str) -> Path:
    """Local cache path for a job log (env-overridable dir, never raises)."""
    try:
        try:
            from scripts import buildqueue as _bq
        except ImportError:
            import buildqueue as _bq  # type: ignore[no-redef]
        base = Path(_bq.builder_logs_dir())
    except Exception:
        base = Path("/tmp/jvm-ghc-events/builders/logs")
    safe = _SAFE_JOB_CHARS_RE.sub("_", str(job_id))[:80] or "job"
    return base / f"{safe}.log"


def fetch_remote_log_tail(host: str, remote_log: str,
                          lines: int = 250, timeout_s: int = 10) -> str | None:
    """Bounded SSH ``tail`` of a remote builder log (never raises)."""
    try:
        script = str(REPO / "scripts" / "remote_ssh.sh")
        proc = subprocess.run(
            ["timeout", str(timeout_s), script, str(host),
             f"tail -n {int(lines)} {shlex.quote(str(remote_log))}"
             " 2>/dev/null || true"],
            cwd=str(REPO), capture_output=True, text=True,
            timeout=timeout_s + 20)
        blob = proc.stdout or ""
        if not blob.strip():
            return None
        return blob[-65536:]
    except (OSError, subprocess.SubprocessError, ValueError):
        return None


def _rca_for_log_text(job_id: str, rc: object, cmd: object,
                      log_text: str | None) -> dict | None:
    """Saved RCA when present, else on-the-fly analysis (never raises).

    Closed-loop job RCA (Lane 85): ``GET /api/queue/log`` always carries
    an ``"rca"`` dict so the modal banner and ``warn`` pills render even
    before any supervisor persisted one.
    """
    try:
        try:
            from scripts import job_rca as _rca
        except ImportError:
            import job_rca as _rca  # type: ignore[no-redef]
        saved = _rca.load_rca(str(job_id))
        if isinstance(saved, dict):
            return saved
        if log_text:
            try:
                rc_i = None if rc is None else int(rc)  # type: ignore[arg-type]
            except (TypeError, ValueError):
                rc_i = None
            return _rca.analyze_log_text(str(job_id), rc_i, log_text,
                                         str(cmd or ""))
    except Exception:
        pass
    return None


def queue_log_response(job_id: str, repo: Path,
                       full: bool = False,
                       tail_lines: int | None = 400,
                       ) -> tuple[int, dict]:
    """Build the ``GET /api/queue/log`` status + payload (never raises).

    ``full=True`` (``?full=1``) returns the whole decompressed log;
    otherwise the last ``tail_lines`` lines (default 400) are served.
    Every ``200`` payload carries an ``"rca"`` dict (saved when present,
    computed on-the-fly otherwise; ``None`` when no log exists yet).
    """
    code, payload = _queue_log_response_inner(
        job_id, repo, full=full, tail_lines=tail_lines)
    if code == 200 and isinstance(payload, dict) and "rca" not in payload:
        try:
            payload["rca"] = _rca_for_log_text(
                str(payload.get("id") or job_id), payload.get("rc"),
                payload.get("cmd"), payload.get("log"))
        except Exception:
            payload["rca"] = None
    return code, payload


def _queue_log_response_inner(job_id: str, repo: Path,
                              full: bool = False,
                              tail_lines: int | None = 400,
                              ) -> tuple[int, dict]:
    """Inner ``GET /api/queue/log`` builder (see :func:`queue_log_response`)."""
    raw = str(job_id or "")
    if not raw or not _JOB_ID_RE.match(raw):
        return (400, {"ok": False, "error": "invalid or missing job id"})
    try:
        eff_tail: int | None = None if full else int(tail_lines or 400)
        if eff_tail is not None and eff_tail < 0:
            eff_tail = 400
    except (TypeError, ValueError):
        eff_tail = 400
    try:
        found = lookup_queue_job(raw, repo)
    except Exception:
        found = None
    if found is None:
        return (404, {"ok": False, "error": f"unknown job id {raw!r}"})
    host = found.get("host")
    remote_log = found.get("remote_log")
    status = str(found.get("status", "unknown"))
    try:
        try:
            from scripts import job_log_store as _jls
        except ImportError:  # pragma: no cover - direct-script fallback
            import job_log_store as _jls  # type: ignore[no-redef]
        text, hit_path, total, truncated = _jls.read_cached_log(
            raw, tail_lines=eff_tail)
    except Exception:
        text, hit_path, total, truncated = (None, None, 0, False)
    if text is not None and (status != "running" or full):
        try:
            size_bytes = hit_path.stat().st_size if hit_path else 0
        except OSError:
            size_bytes = 0
        try:
            fmt = _jls.cache_format(hit_path)
        except Exception:
            fmt = "none"
        return (200, {"ok": True, "id": raw,
                      "label": found.get("label"),
                      "host": host, "status": status, "rc": found.get("rc"),
                      "cmd": found.get("cmd"),
                      "remote_log": remote_log,
                      "local_log": str(hit_path) if hit_path else None,
                      "log": text[-65536:] if eff_tail is not None else text,
                      "source": "local",
                      "truncated": truncated if eff_tail is not None else False,
                      "total_lines": total,
                      "compressed": fmt,
                      "size_bytes": size_bytes})
    if host and remote_log:
        fetched = fetch_remote_log_tail(str(host), str(remote_log))
        if fetched is not None:
            # Archive completed-job fetches on-the-fly for instant reopens.
            if status != "running":
                try:
                    _jls.archive_remote_log(
                        raw, str(host), str(remote_log), repo)
                except Exception:
                    pass
                try:
                    text2, hit2, total2, trunc2 = _jls.read_cached_log(
                        raw, tail_lines=eff_tail)
                except Exception:
                    text2, hit2, total2, trunc2 = (None, None, 0, False)
                if text2 is not None:
                    try:
                        size2 = hit2.stat().st_size if hit2 else 0
                    except OSError:
                        size2 = 0
                    try:
                        fmt2 = _jls.cache_format(hit2)
                    except Exception:
                        fmt2 = "none"
                    return (200, {"ok": True, "id": raw,
                                  "label": found.get("label"),
                                  "host": host, "status": status,
                                  "rc": found.get("rc"),
                                  "cmd": found.get("cmd"),
                                  "remote_log": remote_log,
                                  "local_log": str(hit2) if hit2 else None,
                                  "log": text2[-65536:]
                                  if eff_tail is not None else text2,
                                  "source": "remote",
                                  "truncated": trunc2
                                  if eff_tail is not None else False,
                                  "total_lines": total2,
                                  "compressed": fmt2,
                                  "size_bytes": size2})
            lines = fetched.splitlines()
            total_fetch = len(lines)
            if eff_tail is None:
                shown, trunc_fetch = fetched, False
            elif total_fetch > eff_tail:
                shown = "\n".join(lines[-eff_tail:]) + "\n"
                trunc_fetch = True
            else:
                shown, trunc_fetch = fetched, False
            return (200, {"ok": True, "id": raw,
                          "label": found.get("label"),
                          "host": host, "status": status,
                          "rc": found.get("rc"),
                          "cmd": found.get("cmd"),
                          "remote_log": remote_log,
                          "local_log": None,
                          "log": shown,
                          "source": "remote",
                          "truncated": trunc_fetch,
                          "total_lines": total_fetch,
                          "compressed": "none",
                          "size_bytes": len(fetched.encode("utf-8"))})
        try:
            local_hint = str(builder_local_log_path(raw))
        except Exception:
            local_hint = None
        return (200, {"ok": False, "id": raw,
                      "label": found.get("label"),
                      "host": host, "status": status, "rc": found.get("rc"),
                      "cmd": found.get("cmd"),
                      "remote_log": remote_log,
                      "local_log": local_hint,
                      "log": "", "available": False,
                      "error": f"log not available yet on {host}: "
                               f"{remote_log}",
                      "source": "none"})
    try:
        local_hint2 = str(builder_local_log_path(raw))
    except Exception:
        local_hint2 = None
    return (200, {"ok": False, "id": raw,
                  "label": found.get("label"),
                  "host": host, "status": status, "rc": found.get("rc"),
                  "cmd": found.get("cmd"),
                  "remote_log": remote_log,
                  "local_log": local_hint2,
                  "log": "", "available": False,
                  "error": "no log captured for this job yet",
                  "source": "none"})


def _reconcile_remotes(remotes: list[dict], queue: dict) -> list[dict]:
    """Reconcile live-probed remotes with active queue jobs & darwin-1 load."""
    running_by_host = {
        str(j.get("host") or ""): j
        for j in (queue.get("running") or [])
        if isinstance(j, dict) and j.get("host")
    }
    try:
        local_load1 = float(os.getloadavg()[0])
    except OSError:
        local_load1 = 0.0
    out: list[dict] = []
    for raw in remotes:
        r = dict(raw)
        host = str(r.get("host") or "")
        if host in running_by_host and r.get("state") == "idle":
            job = running_by_host[host]
            r["state"] = "active"
            r["detail"] = str(job.get("label") or job.get("cmd")
                              or r.get("detail") or "running")
        elif (host == "aarch64-darwin-1.lan" and r.get("state") == "idle"
              and local_load1 >= 6.0):
            r["state"] = "paused"
            r["detail"] = f"load {local_load1:.1f} >= 6.0 (dispatch throttled)"
        out.append(r)
    return out


def live_payload(state: CockpitState) -> dict:
    head = _git_head()
    with state.lock:
        raw_remotes = [dict(r) for r in state.remotes]
        refreshing = state.refreshing
    queue = queue_snapshot(state)
    remotes = _reconcile_remotes(raw_remotes, queue)
    return {
        "head": head["sha"],
        "subject": head["subject"],
        "epoch": head["epoch"],
        "recent_commits": _recent_commits(5),
        "live_muse_count": _live_muse_count(),
        "worktree_count": _worktree_count(),
        "remotes": remotes,
        "remote_fleet": remote_fleet_snapshot(),
        "queue": queue,
        "quotas": quota_snapshot(state),
        "dashboard_mtimes": _dashboard_mtimes(state.repo),
        "refreshing": refreshing,
    }


def _master_ref_mtime(repo: Path) -> float | None:
    for cand in (repo / ".git" / "refs" / "heads" / "master",
                 repo / ".git" / "refs" / "heads" / "main",
                 repo / ".git" / "HEAD"):
        try:
            return cand.stat().st_mtime
        except OSError:
            continue
    return None


_SELF_GENERATED_REPORT_JSONS = frozenset({
    "project-live-remotes.json",
    "project-dashboard.json",
    "estimation-dashboard.json",
    "flagship-dashboard.json",
    "stackage-dashboard.json",
})


def _receipt_mtimes(repo: Path) -> dict[str, float | None]:
    stamps: dict[str, float | None] = {}
    try:
        paths = sorted((repo / "docs" / "reports").glob("*.json"))
    except OSError:
        return stamps
    for path in paths:
        if path.name in _SELF_GENERATED_REPORT_JSONS:
            continue
        try:
            stamps[path.name] = path.stat().st_mtime
        except OSError:
            stamps[path.name] = None
    return stamps


def _fleet_and_queue_mtimes(repo: Path,
                            queue_state_file: object = None
                            ) -> tuple[float | None, float | None]:
    """Mtimes of the fleet status + queue state files (never raises).

    Returns ``(fleet_status_mtime, queue_json_mtime)`` where the fleet
    stamp comes from ``<repo>/.build/fleet/status.json`` and the queue
    stamp from the active ``remote-queue.json``
    (``remote_queue.resolve_state_file(None)``). Missing/unreadable
    files read as ``None`` so absent backends never break the watch loop.
    """
    fleet_mtime: float | None = None
    try:
        fleet_mtime = (Path(repo) / ".build" / "fleet"
                       / "status.json").stat().st_mtime
    except (OSError, ValueError):
        fleet_mtime = None
    queue_mtime: float | None = None
    try:
        try:
            from scripts import remote_queue as _rq
        except ImportError:
            import remote_queue as _rq  # type: ignore[no-redef]
        qpath = _rq.resolve_state_file(
            str(queue_state_file)
            if queue_state_file is not None else None)
        queue_mtime = Path(qpath).stat().st_mtime
    except Exception:
        queue_mtime = None
    return fleet_mtime, queue_mtime


def watch_daemon(state: CockpitState, stop: threading.Event | None = None,
                 poll: float = 2.0, debounce: float = 3.0) -> None:
    """--watch: poll master + receipts + fleet/queue; refresh + reload SSE.

    ``poll``/``debounce`` default to 2s/3s so UI updates feel snappy
    without thrashing. Fleet (``.build/fleet/status.json``) and queue
    (``remote-queue.json``) changes also trigger ``request_refresh`` +
    a ``gen`` bump so SSE clients reload Wave Runner slots and queue
    state at once; queue changes additionally set ``state.remote_wake``
    immediately (even when the full refresh is debounced) so
    ``remote_daemon`` dispatches newly queued jobs in <2s even when
    HTTP ``POST /api/wake`` was bypassed.
    """
    last_master = _master_ref_mtime(state.repo)
    last_receipts = _receipt_mtimes(state.repo)
    last_fleet, last_queue = _fleet_and_queue_mtimes(state.repo)
    last_change = 0.0
    while True:
        if stop is not None and stop.is_set():
            return
        time.sleep(poll)
        cur_master = _master_ref_mtime(state.repo)
        cur_receipts = _receipt_mtimes(state.repo)
        cur_fleet, cur_queue = _fleet_and_queue_mtimes(state.repo)
        changed = (cur_master != last_master
                   or cur_receipts != last_receipts)
        fleet_changed = (cur_fleet != last_fleet)
        queue_changed = (cur_queue != last_queue)
        last_master, last_receipts = cur_master, cur_receipts
        last_fleet, last_queue = cur_fleet, cur_queue
        if queue_changed:
            # Immediate dispatch wake: never debounced, never raises.
            try:
                wake = getattr(state, "remote_wake", None)
                if wake is not None:
                    wake.set()
            except Exception:
                pass
        if not (changed or fleet_changed or queue_changed):
            continue
        now = time.time()
        if now - last_change < debounce:
            continue
        last_change = now
        started = request_refresh(state)
        if started:
            with state.lock:
                state.gen += 1
        else:
            with state.lock:
                state.gen += 1


class CockpitHandler(BaseHTTPRequestHandler):
    state: CockpitState = CockpitState(REPO)

    def log_message(self, fmt: str, *args: object) -> None:
        pass

    def _send_json(self, payload: object, status: int = 200) -> None:
        body = json.dumps(payload).encode("utf-8")
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.send_header("Cache-Control", "no-store")
        self.end_headers()
        self.wfile.write(body)

    def _send_html(self, fragment: str, status: int = 200) -> None:
        body = fragment.encode("utf-8")
        self.send_response(status)
        self.send_header("Content-Type", "text/html; charset=utf-8")
        self.send_header("Content-Length", str(len(body)))
        self.send_header("Cache-Control", "no-store")
        self.end_headers()
        self.wfile.write(body)

    def _read_body(self) -> bytes | None:
        """Read the request body; None when it exceeds the 16 KiB cap."""
        try:
            length = int(self.headers.get("Content-Length") or 0)
        except (TypeError, ValueError):
            length = 0
        if length <= 0:
            return b""
        if length > FEEDBACK_MAX_BYTES + 4096:
            try:
                self.rfile.read(length)
            except Exception:
                pass
            return None
        try:
            data = self.rfile.read(length)
        except Exception:
            return b""
        if len(data) > FEEDBACK_MAX_BYTES:
            return None
        return data

    def _resolve_static(self, url_path: str) -> Path | None:
        """Map a URL path to a repo-root file; None means forbidden."""
        repo = self.state.repo.resolve()
        if url_path == "/project-dashboard.html":
            url_path = "/docs/reports/project-dashboard.html"
        rel = url_path.lstrip("/")
        if not rel or rel.startswith(".."):
            return None
        cand = (repo / rel).resolve()
        try:
            cand.relative_to(repo)
        except ValueError:
            return None
        if ".." in Path(rel).parts:
            return None
        return cand

    def do_GET(self) -> None:  # noqa: N802
        path = urlsplit(self.path).path
        if path == "/":
            self.send_response(302)
            self.send_header(
                "Location", "/docs/reports/project-dashboard.html")
            self.end_headers()
            return
        if path == "/api/live":
            self._send_json(live_payload(self.state))
            return
        if path == "/api/queue":
            self._send_json(queue_snapshot(self.state))
            return
        if path == "/api/activity":
            query = dict(parse_qsl(urlsplit(self.path).query,
                                   keep_blank_values=True))
            try:
                events = collect_activity_events(
                    query.get("limit", 50), query.get("kind"))
            except Exception:
                events = []
            try:
                self._send_json({"ok": True, "events": events,
                                 "count": len(events)})
            except Exception:
                pass
            return
        if path == "/api/queue/log":
            query = dict(parse_qsl(urlsplit(self.path).query,
                                   keep_blank_values=True))
            _full = str(query.get("full", "")).strip().lower() in (
                "1", "true", "yes")
            try:
                _tail: int | None = int(str(query.get("tail", "400")))
            except (TypeError, ValueError):
                _tail = 400
            code, payload = queue_log_response(
                str(query.get("id", "")), self.state.repo,
                full=_full, tail_lines=_tail)
            self._send_json(payload, status=code)
            return
        if path == "/api/muse/session-log":
            query = dict(parse_qsl(urlsplit(self.path).query,
                                   keep_blank_values=True))
            _full = str(query.get("full", "")).strip().lower() in (
                "1", "true", "yes")
            try:
                _max_ev = int(str(query.get("max_events", "120")))
            except (TypeError, ValueError):
                _max_ev = 120
            try:
                try:
                    from scripts import muse_session_log as _msl
                except ImportError:
                    import muse_session_log as _msl  # type: ignore[no-redef]
                code, payload = _msl.muse_session_log_response(
                    str(query.get("worktree", "")),
                    task=str(query.get("task", "")),
                    repo=self.state.repo,
                    full=_full,
                    max_events=_max_ev,
                )
            except Exception as exc:
                code, payload = 500, {"ok": False, "error": str(exc)}
            self._send_json(payload, status=code)
            return
        if path == "/api/quotas":
            query = dict(parse_qsl(urlsplit(self.path).query,
                                   keep_blank_values=True))
            if query.get("refresh") == "1":
                probe_quotas(self.state)
            self._send_json(quota_snapshot(self.state))
            return
        if path == "/api/remote-fleet":
            self._send_json(remote_fleet_snapshot())
            return
        if path == "/partials/remote-fleet":
            try:
                from scripts import render_project_dashboard as _rpd
            except ImportError:
                import render_project_dashboard as _rpd  # type: ignore[no-redef]
            try:
                html = _rpd.render_remote_fleet_lanes(
                    remote_fleet_snapshot())
            except Exception:
                html = ("<div id=\"remote-fleet-linux9-panel\">"
                        "<p class=\"k-sub\">Remote fleet unavailable.</p>"
                        "</div>")
            self._send_html(html)
            return
        if path == "/static/htmx.min.js":
            try:
                data = HTMX_LOCAL_PATH.read_bytes()
            except OSError:
                self.send_error(404, "Not found")
                return
            self.send_response(200)
            self.send_header(
                "Content-Type", "text/javascript; charset=utf-8")
            self.send_header("Content-Length", str(len(data)))
            self.send_header("Cache-Control", "no-store")
            self.end_headers()
            self.wfile.write(data)
            return
        if path == "/partials/queue":
            self._send_html(queue_partial_html(
                queue_snapshot(self.state)))
            return
        if path == "/events":
            self._serve_events()
            return
        if path == "/project-dashboard.html" or path.startswith("/docs/"):
            target = self._resolve_static(path)
            if target is None:
                self.send_error(403, "Forbidden")
                return
            if not target.is_file():
                self.send_error(404, "Not found")
                return
            try:
                data = target.read_bytes()
            except OSError:
                self.send_error(404, "Not found")
                return
            self.send_response(200)
            self.send_header(
                "Content-Type",
                MIME.get(target.suffix.lower(),
                         "application/octet-stream"))
            self.send_header("Content-Length", str(len(data)))
            self.send_header("Cache-Control", "no-store")
            self.end_headers()
            self.wfile.write(data)
            return
        self.send_error(404, "Not found")

    def do_POST(self) -> None:  # noqa: N802
        path = urlsplit(self.path).path
        if path == "/api/refresh":
            length = int(self.headers.get("Content-Length") or 0)
            if length:
                self.rfile.read(length)
            request_refresh(self.state)
            self._send_json({"status": "accepted"}, status=202)
            return
        if path == "/api/wake":
            self._handle_wake()
            return
        if path == "/api/todo/milestone":
            self._handle_todo_milestone()
            return
        if path == "/mcp":
            self._handle_mcp()
            return
        if path == "/api/queue/cancel":
            self._handle_queue_cancel()
            return
        if path == "/api/queue/investigate":
            self._handle_queue_investigate()
            return
        if path == "/api/feedback":
            self._handle_feedback()
            return
        self.send_error(404, "Not found")

    def _handle_wake(self) -> None:
        """Wake ``remote_daemon`` at once (event-driven enqueue/complete).

        Parses an optional JSON body (``{"reason": "..."}``; missing or
        corrupt bodies wake with ``reason == ""``). Sets
        ``state.remote_wake`` so the next dispatch tick runs immediately
        instead of waiting out the 45s poll fallback, bumps ``state.gen``
        so SSE ``/events`` clients reload Wave Runner slots and queue
        state at once, and runs ``request_refresh`` for queue-lifecycle
        reasons (``fleet``/``refresh``/``enqueue``/``complete``).
        Always ``200 {"ok": true, "reason": reason}`` (never raises).
        """
        reason = ""
        try:
            raw = self._read_body()
        except Exception:
            raw = b""
        if raw:
            try:
                payload = json.loads(raw.decode("utf-8") or "{}")
            except (ValueError, UnicodeDecodeError):
                payload = {}
            if isinstance(payload, dict):
                try:
                    reason = str(payload.get("reason") or "")
                except Exception:
                    reason = ""
        try:
            wake = getattr(self.state, "remote_wake", None)
            if wake is not None:
                wake.set()
        except Exception:
            pass
        try:
            with self.state.lock:
                self.state.gen += 1
        except Exception:
            pass
        if reason in ("fleet", "refresh", "enqueue", "complete"):
            try:
                request_refresh(self.state)
            except Exception:
                pass
        try:
            self._send_json({"ok": True, "reason": reason})
        except Exception:
            pass

    def _read_body_capped(self, cap: int) -> bytes | None:
        """Read the request body; None when it exceeds *cap* bytes."""
        try:
            length = int(self.headers.get("Content-Length") or 0)
        except (TypeError, ValueError):
            length = 0
        if length <= 0:
            return b""
        if length > cap:
            try:
                self.rfile.read(length)
            except Exception:
                pass
            return None
        try:
            return self.rfile.read(length)
        except Exception:
            return b""

    def _handle_todo_milestone(self) -> None:
        """Assign/clear one TODO milestone (Lane 78B combobox backend)."""
        raw = self._read_body()
        if raw is None:
            self._send_json({"ok": False, "error": "payload too large"},
                            status=413)
            return
        try:
            payload = json.loads(raw.decode("utf-8") or "{}")
        except (ValueError, UnicodeDecodeError):
            self._send_json({"ok": False, "error": "invalid JSON"},
                            status=400)
            return
        if not isinstance(payload, dict):
            self._send_json({"ok": False, "error": "invalid JSON"},
                            status=400)
            return
        if "milestone" not in payload:
            self._send_json({"ok": False, "error": "missing milestone"},
                            status=400)
            return
        ms_raw = payload.get("milestone")
        ms = "" if ms_raw is None else str(ms_raw).strip()
        if ms == "" or ms == "undecided":
            new_ms: str | None = None
        elif _MILESTONE_HTTP_RE.match(ms):
            new_ms = ms
        else:
            self._send_json({"ok": False,
                             "error": "invalid milestone slug"},
                            status=400)
            return
        ref = str(payload.get("title") or "").strip()
        if not ref:
            line = payload.get("line")
            if (isinstance(line, bool) or not isinstance(line, int)
                    or line < 1):
                self._send_json({"ok": False,
                                 "error": "missing title or line"},
                                status=400)
                return
            ref = self._todo_ref_for_line(line)
            if not ref:
                self._send_json({"ok": False,
                                 "error": "no TODO item on that line"},
                                status=400)
                return
        try:
            from scripts import controller_mcp as _mcp
        except ImportError:
            try:
                import controller_mcp as _mcp  # type: ignore[no-redef]
            except ImportError:
                self._send_json({"ok": False,
                                 "error": "controller unavailable"},
                                status=500)
                return
        try:
            result = _mcp.todo_set_milestone(
                str(self.state.repo / "TODO.md"), ref, new_ms)
        except _mcp.TodoError as exc:
            self._send_json({"ok": False, "error": str(exc)}, status=400)
            return
        except Exception:
            self._send_json({"ok": False, "error": "internal error"},
                            status=500)
            return
        milestones = _active_todo_milestones(self.state.repo)
        request_refresh(self.state)
        self._send_json({"ok": True,
                         "milestone": result.get("milestone") or "undecided",
                         "milestones": milestones})

    def _todo_ref_for_line(self, line: int) -> str:
        """Title-or-id of the TODO item on 1-based TODO.md *line* ("" if none)."""
        try:
            from scripts import controller_mcp as _mcp
        except ImportError:
            try:
                import controller_mcp as _mcp  # type: ignore[no-redef]
            except ImportError:
                return ""
        try:
            parsed = _mcp.parse_todo_file(str(self.state.repo / "TODO.md"))
        except Exception:
            return ""
        for item in parsed.get("items", []) or []:
            if isinstance(item, dict) and item.get("lineno") == line:
                return str(item.get("id") or item.get("title") or "")
        return ""

    def _handle_mcp(self) -> None:
        """Mount ``controller_mcp.handle_jsonrpc`` at ``POST /mcp`` (Lane 78B)."""
        raw = self._read_body_capped(MCP_MAX_BYTES)
        if raw is None:
            self._send_json({"ok": False, "error": "payload too large"},
                            status=413)
            return
        try:
            payload = json.loads(raw.decode("utf-8") or "null")
        except (ValueError, UnicodeDecodeError):
            self._send_json({"jsonrpc": "2.0", "id": None,
                             "error": {"code": -32700,
                                       "message": "parse error"}},
                            status=400)
            return
        if not isinstance(payload, dict):
            self._send_json({"jsonrpc": "2.0", "id": None,
                             "error": {"code": -32600,
                                       "message": "invalid request"}},
                            status=400)
            return
        try:
            from scripts import controller_mcp as _mcp
        except ImportError:
            try:
                import controller_mcp as _mcp  # type: ignore[no-redef]
            except ImportError:
                self._send_json({"jsonrpc": "2.0", "id": payload.get("id"),
                                 "error": {"code": -32603,
                                           "message": "controller "
                                                      "unavailable"}},
                                status=500)
                return
        try:
            resp = _mcp.handle_jsonrpc(payload,
                                       repo_root=str(self.state.repo))
        except Exception:
            self._send_json({"jsonrpc": "2.0", "id": payload.get("id"),
                             "error": {"code": -32603,
                                       "message": "internal error"}},
                            status=500)
            return
        if resp is None:
            self.send_response(204)
            self.end_headers()
            return
        self._send_json(resp)

    def _handle_queue_cancel(self) -> None:
        ctype = self.headers.get("Content-Type") or ""
        raw = self._read_body()
        if raw is None:
            self._send_json({"ok": False, "error": "payload too large"},
                            status=413)
            return
        job_id = ""
        try:
            text = raw.decode("utf-8", errors="replace")
        except Exception:
            text = ""
        if "application/json" in ctype:
            try:
                payload = json.loads(text or "{}")
            except ValueError:
                self._send_json({"ok": False,
                                 "error": "invalid JSON"}, status=400)
                return
            if isinstance(payload, dict):
                job_id = str(payload.get("id", ""))
        else:
            fields = dict(parse_qsl(text, keep_blank_values=True))
            job_id = str(fields.get("id", ""))
        ok, message = cancel_queued_job(job_id)
        if ok:
            _refresh_queue_snapshot(self.state)
        wants_partial = (self.headers.get("HX-Request") == "true")
        if wants_partial:
            if not ok:
                self._send_html(
                    "<p class=\"k-sub\">Cancel refused: %s</p>"
                    % html.escape(message), status=400)
                return
            self._send_html(queue_partial_html(
                queue_snapshot(self.state)))
            return
        if not ok:
            self._send_json({"ok": False, "error": message}, status=400)
            return
        self._send_json({"ok": True, "id": job_id.strip()})

    def _handle_queue_investigate(self) -> None:
        """Route one job to the operator pane (Lane 85).

        Accepts ``{"id": "<job_id>"}`` (strict ``job_id`` validation:
        bad ids fail closed with ``400``, unknown ids with ``404``).
        Appends an investigate record (job metadata + RCA summary + last
        25 log lines) to the cockpit feedback JSONL sink and forwards a
        concise ``[JOB INVESTIGATE | id | host | status]`` prompt to the
        feedback tmux pane (skipped when ``no_tmux_feedback`` is set,
        e.g. in tests: ``logged=true, delivered=false``).
        """
        raw = self._read_body()
        if raw is None:
            self._send_json({"ok": False, "error": "payload too large"},
                            status=413)
            return
        try:
            text = raw.decode("utf-8", errors="replace")
        except Exception:
            text = ""
        try:
            payload = json.loads(text or "{}")
        except ValueError:
            self._send_json({"ok": False,
                             "error": "invalid JSON"}, status=400)
            return
        if isinstance(payload, dict):
            job_id = str(payload.get("id", ""))
        else:
            fields = dict(parse_qsl(text, keep_blank_values=True))
            job_id = str(fields.get("id", ""))
        if not job_id or not _JOB_ID_RE.match(job_id):
            self._send_json({"ok": False,
                             "error": "invalid or missing job id"},
                            status=400)
            return
        try:
            found = lookup_queue_job(job_id, self.state.repo)
        except Exception:
            found = None
        if found is None:
            self._send_json({"ok": False,
                             "error": f"unknown job id {job_id!r}"},
                            status=404)
            return
        host = str(found.get("host") or "n/a")
        status = str(found.get("status") or "unknown")
        rc = found.get("rc")
        # Note [Investigate log tail (Lane 85)]: last 25 lines from the
        # local cache first (zero SSH), falling back to a bounded remote
        # tail. Never raises; an empty tail still logs + delivers.
        tail_text = ""
        try:
            try:
                from scripts import job_log_store as _jls
            except ImportError:
                import job_log_store as _jls  # type: ignore[no-redef]
            cached, _, _, _ = _jls.read_cached_log(job_id, tail_lines=25)
            if cached:
                tail_text = cached
        except Exception:
            tail_text = ""
        if not tail_text and found.get("host") and found.get("remote_log"):
            fetched = fetch_remote_log_tail(str(found.get("host")),
                                            str(found.get("remote_log")),
                                            lines=25)
            if fetched:
                tail_text = fetched
        tail_lines = tail_text.splitlines()[-25:] if tail_text else []
        rca_summary = ""
        try:
            rca = _rca_for_log_text(job_id, rc, found.get("cmd"),
                                    "\n".join(tail_lines) if tail_lines
                                    else None)
            if isinstance(rca, dict):
                rca_summary = str(rca.get("summary") or "")
        except Exception:
            rca_summary = ""
        record = {
            "kind": "job-investigate",
            "id": job_id,
            "label": str(found.get("label") or job_id),
            "host": host,
            "status": status,
            "rc": rc,
            "cmd": str(found.get("cmd") or "")[:500],
            "rca_summary": rca_summary[:500],
            "log_tail": tail_lines,
            "epoch": time.time(),
        }
        try:
            log_feedback(record)
            logged = True
        except (OSError, ValueError):
            logged = False
        delivered = False
        message = f"[JOB INVESTIGATE | {job_id} | {host} | {status}]"
        if rca_summary:
            message += " " + rca_summary[:300]
        if logged and not getattr(self.state, "no_tmux_feedback", False):
            pane = getattr(self.state, "feedback_pane", None) \
                or feedback_pane_default()
            delivered = send_feedback_to_tmux(message, pane)
        # Lane 91: offload agent forensics to the dedicated RCA worker
        # (muse-spark-1.3, read-only, capped at MAX_CONCURRENT_RCA).
        # Never raises; a worker failure must not break investigate.
        rca_triggered = False
        try:
            try:
                from scripts import rca_worker as _rca_worker
            except ImportError:
                import rca_worker as _rca_worker  # type: ignore[no-redef]
            res = _rca_worker.trigger_rca(job_id, self.state.repo)
            rca_triggered = bool(isinstance(res, dict)
                                 and res.get("status") in (
                                     "triggered", "already_diagnosed",
                                     "already_in_flight"))
        except Exception:
            rca_triggered = False
        self._send_json({"ok": True, "id": job_id,
                         "delivered": delivered, "logged": logged,
                         "rca_triggered": rca_triggered})

    def _handle_feedback(self) -> None:
        raw = self._read_body()
        if raw is None:
            self._send_json({"ok": False, "error": "payload too large"},
                            status=413)
            return
        try:
            text = raw.decode("utf-8")
        except UnicodeDecodeError:
            self._send_json({"ok": False,
                             "error": "invalid encoding"}, status=400)
            return
        try:
            payload = json.loads(text or "{}")
        except ValueError:
            self._send_json({"ok": False,
                             "error": "invalid JSON"}, status=400)
            return
        if not isinstance(payload, dict):
            self._send_json({"ok": False,
                             "error": "invalid JSON"}, status=400)
            return
        note = payload.get("note")
        if not isinstance(note, str) or not note.strip():
            self._send_json({"ok": False,
                             "error": "empty note"}, status=400)
            return
        page = str(payload.get("page", ""))[:120]
        selector = str(payload.get("selector", ""))[:300]
        snippet = str(payload.get("text_snippet", ""))[:140]
        attrs = payload.get("attrs", {})
        if not isinstance(attrs, dict):
            attrs = {}
        raw_sel = payload.get("selected_text", "")
        selected_text = str(raw_sel).strip()[:240] if isinstance(
            raw_sel, str) else ""
        record = {
            "page": page,
            "selector": selector,
            "text_snippet": snippet,
            "attrs": {str(k)[:64]: str(v)[:256]
                      for k, v in list(attrs.items())[:16]},
            "note": note.strip()[:4000],
            "url": str(payload.get("url", ""))[:500],
            "viewport": str(payload.get("viewport", ""))[:32],
            "gantt": str(payload.get("gantt", ""))[:160],
            "epoch": time.time(),
        }
        if selected_text:
            record["selected_text"] = selected_text
        try:
            log_feedback(record)
            logged = True
        except (OSError, ValueError):
            logged = False
        delivered = False
        if logged and not getattr(self.state, "no_tmux_feedback", False):
            message = format_feedback_message(
                page, selector, note.strip(), snippet, selected_text)
            pane = getattr(self.state, "feedback_pane", None) \
                or feedback_pane_default()
            delivered = send_feedback_to_tmux(message, pane)
        self._send_json({"ok": True, "delivered": delivered,
                         "logged": logged})

    def _serve_events(self) -> None:
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.send_header("Cache-Control", "no-cache")
        self.send_header("Connection", "keep-alive")
        self.end_headers()
        assert self.wfile is not None
        last_gen = self.state.gen
        # Note [Lane 101 no-spam activity diffing]: snapshot the ids of
        # every known activity event at connect time so the pre-existing
        # backlog is never pushed on page load/refresh; each heartbeat then
        # diffs the current feed and emits ``event: activity`` only for
        # genuinely new events.
        try:
            known_activity = set(
                str(e.get("id") or "")
                for e in collect_activity_events(limit=50))
            known_activity.discard("")
        except Exception:
            known_activity = set()
        next_heartbeat = 0.0
        try:
            while True:
                now = time.time()
                with self.state.lock:
                    gen = self.state.gen
                if gen != last_gen:
                    last_gen = gen
                    head = _git_head()
                    self._sse({"reload": True, "head": head["sha"],
                               "dashboard_mtimes": _dashboard_mtimes(
                                   self.state.repo)})
                    next_heartbeat = now + 5.0
                elif now >= next_heartbeat:
                    head = _git_head()
                    with self.state.lock:
                        raw_remotes = [dict(r) for r in self.state.remotes]
                    q_snap = queue_snapshot(self.state)
                    remotes = _reconcile_remotes(raw_remotes, q_snap)
                    self._sse({"type": "live", "head": head["sha"],
                               "epoch": head["epoch"], "remotes": remotes,
                               "queue": q_snap,
                               "quotas": quota_snapshot(self.state)})
                    try:
                        current = collect_activity_events(limit=50)
                        fresh = _diff_activity_events(known_activity,
                                                      current)
                        known_activity = set(
                            str(e.get("id") or "") for e in current
                            if isinstance(e, dict))
                        known_activity.discard("")
                    except Exception:
                        fresh = []
                    if fresh:
                        self._sse({"type": "activity", "events": fresh},
                                  event="activity")
                    next_heartbeat = now + 5.0
                else:
                    time.sleep(min(1.0, next_heartbeat - now))
        except (ConnectionError, BrokenPipeError, ValueError):
            return

    def _sse(self, payload: dict, event: object = None) -> None:
        assert self.wfile is not None
        text = ""
        if event:
            text += "event: " + str(event) + "\n"
        text += "data: " + json.dumps(payload) + "\n\n"
        self.wfile.write(text.encode("utf-8"))
        self.wfile.flush()


def build_server(repo: Path, port: int,
                 watch: bool,
                 dispatch_queue: bool = True,
                 feedback_pane: str | None = None,
                 no_tmux_feedback: bool = False,
                 quota_probe: bool = True,
                 ) -> tuple[ThreadingHTTPServer, threading.Event]:
    if feedback_pane is None:
        feedback_pane = feedback_pane_default()
    CockpitHandler.state = CockpitState(
        repo, dispatch_queue=dispatch_queue,
        feedback_pane=feedback_pane,
        no_tmux_feedback=no_tmux_feedback)
    _refresh_queue_snapshot(CockpitHandler.state)
    stop = threading.Event()
    remote_thread = threading.Thread(
        target=remote_daemon, args=(CockpitHandler.state, stop),
        daemon=True)
    remote_thread.start()
    if quota_probe:
        quota_thread = threading.Thread(
            target=quota_daemon, args=(CockpitHandler.state, stop),
            daemon=True)
        quota_thread.start()
    if watch:
        watch_thread = threading.Thread(
            target=watch_daemon, args=(CockpitHandler.state, stop),
            daemon=True)
        watch_thread.start()
    server = ThreadingHTTPServer(("127.0.0.1", port), CockpitHandler)
    return server, stop


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Local live cockpit server (stdlib only).")
    parser.add_argument("--port", type=int, default=8787)
    parser.add_argument("--repo-root", default=str(REPO))
    watch_group = parser.add_mutually_exclusive_group()
    watch_group.add_argument("--watch", dest="watch", action="store_true",
                             default=True)
    watch_group.add_argument("--no-watch", dest="watch",
                             action="store_false")
    queue_group = parser.add_mutually_exclusive_group()
    queue_group.add_argument("--dispatch-queue", dest="dispatch_queue",
                             action="store_true", default=True)
    queue_group.add_argument("--no-dispatch-queue", dest="dispatch_queue",
                             action="store_false")
    parser.add_argument("--feedback-pane",
                        default=feedback_pane_default(),
                        help="tmux target pane for /api/feedback delivery "
                             "(default %(default)s; "
                             "env JVM_GHC_FEEDBACK_PANE)")
    tmux_group = parser.add_mutually_exclusive_group()
    tmux_group.add_argument("--tmux-feedback", dest="no_tmux_feedback",
                            action="store_false", default=False,
                            help="deliver /api/feedback notes to tmux")
    tmux_group.add_argument("--no-tmux-feedback", dest="no_tmux_feedback",
                            action="store_true",
                            help="log /api/feedback notes without tmux")
    quota_group = parser.add_mutually_exclusive_group()
    quota_group.add_argument("--quota-probe", dest="quota_probe",
                             action="store_true", default=True,
                             help="probe CodexBarCLI agent quotas every 180s "
                                  "(default on)")
    quota_group.add_argument("--no-quota-probe", dest="quota_probe",
                             action="store_false",
                             help="disable background agent-quota probes")
    args = parser.parse_args(argv)
    repo = Path(args.repo_root).resolve()
    server, _stop = build_server(repo, args.port, args.watch,
                                 dispatch_queue=args.dispatch_queue,
                                 feedback_pane=args.feedback_pane,
                                 no_tmux_feedback=args.no_tmux_feedback,
                                 quota_probe=args.quota_probe)
    addr = server.server_address
    print(f"cockpit live at http://127.0.0.1:{addr[1]}/ "
          f"(watch={'on' if args.watch else 'off'}, "
          f"dispatch-queue={'on' if args.dispatch_queue else 'off'}, "
          f"quota-probe={'on' if args.quota_probe else 'off'}, "
          f"feedback-pane={args.feedback_pane})",
          flush=True)
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        pass
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
