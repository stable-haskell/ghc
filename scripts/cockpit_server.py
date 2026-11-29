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
- ``GET /events`` -> Server-Sent Events: ``live`` heartbeat every 5s plus
  ``reload`` events when ``master`` HEAD or a dashboard HTML mtime advances
- ``POST /api/refresh`` -> serialized background ``refresh_all_dashboards.py``
  run (coalescing concurrent clicks), ``202 Accepted``

Background threads: a remote-status refresher (every 45s via
``scripts/remote_ssh.sh`` with ``timeout 10``, never blocking requests) and
--watch mode (default ON) polling ``.git/refs/heads/master`` plus
``docs/reports/*.json`` every 5s, auto-running the refresh driver (debounced
5s) and pushing a ``reload`` SSE event on change.

Usage::

    python3 scripts/cockpit_server.py [--port 8787] [--watch/--no-watch]
        [--dispatch-queue/--no-dispatch-queue]
    make cockpit-live
"""

from __future__ import annotations

import argparse
import json
import subprocess
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from urllib.parse import urlsplit

REPO = Path(__file__).resolve().parents[1]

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

REMOTE_HOSTS = (
    "aarch64-darwin-1.lan",
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
)

_REMOTE_PROBE_CMD = (
    "/bin/sh -c '"
    "echo HOST_UP; "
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
    def __init__(self, repo: Path, dispatch_queue: bool = True) -> None:
        self.repo = repo
        self.lock = threading.Lock()
        self.gen = 0  # bumped on every reload-worthy change
        self.refreshing = False
        self.refresh_thread: threading.Thread | None = None
        self.remotes = [
            {"host": h, "state": "unknown", "detail": "",
             "progress_pct": None, "eta": ""} for h in REMOTE_HOSTS
        ]
        self.last_remote_probe = 0.0
        self.dispatch_queue = dispatch_queue
        self.queue: dict = {
            "counts": {"queued": 0, "running": 0, "done": 0,
                       "failed": 0, "cancelled": 0},
            "running": [], "queued": [], "recent": [],
        }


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
    """Best-effort queue snapshot refresh (never raises, never blocks)."""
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
    else:
        with state.lock:
            state.last_remote_probe = time.time()
    if getattr(state, "dispatch_queue", False):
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


def remote_daemon(state: CockpitState,
                  stop: threading.Event | None = None,
                  interval: float = 45.0) -> None:
    while True:
        if stop is not None and stop.is_set():
            return
        probe_remotes(state)
        if stop is None:
            time.sleep(interval)
        elif stop.wait(interval):
            return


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


def live_payload(state: CockpitState) -> dict:
    head = _git_head()
    with state.lock:
        remotes = [dict(r) for r in state.remotes]
        refreshing = state.refreshing
    return {
        "head": head["sha"],
        "subject": head["subject"],
        "epoch": head["epoch"],
        "recent_commits": _recent_commits(5),
        "live_muse_count": _live_muse_count(),
        "worktree_count": _worktree_count(),
        "remotes": remotes,
        "queue": queue_snapshot(state),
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


def _receipt_mtimes(repo: Path) -> dict[str, float | None]:
    stamps: dict[str, float | None] = {}
    try:
        paths = sorted((repo / "docs" / "reports").glob("*.json"))
    except OSError:
        return stamps
    for path in paths:
        try:
            stamps[path.name] = path.stat().st_mtime
        except OSError:
            stamps[path.name] = None
    return stamps


def watch_daemon(state: CockpitState, stop: threading.Event | None = None,
                 poll: float = 5.0, debounce: float = 5.0) -> None:
    """--watch: poll master + receipts; auto-refresh + reload SSE on change."""
    last_master = _master_ref_mtime(state.repo)
    last_receipts = _receipt_mtimes(state.repo)
    last_change = 0.0
    while True:
        if stop is not None and stop.is_set():
            return
        time.sleep(poll)
        cur_master = _master_ref_mtime(state.repo)
        cur_receipts = _receipt_mtimes(state.repo)
        changed = (cur_master != last_master
                   or cur_receipts != last_receipts)
        last_master, last_receipts = cur_master, cur_receipts
        if not changed:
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
        self.send_error(404, "Not found")

    def _serve_events(self) -> None:
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.send_header("Cache-Control", "no-cache")
        self.send_header("Connection", "keep-alive")
        self.end_headers()
        assert self.wfile is not None
        last_gen = self.state.gen
        next_heartbeat = 0.0
        try:
            while True:
                now = time.time()
                with self.state.lock:
                    gen = self.state.gen
                if gen != last_gen:
                    last_gen = gen
                    head = _git_head()
                    self._sse({"reload": True, "head": head["sha"]})
                    next_heartbeat = now + 5.0
                elif now >= next_heartbeat:
                    head = _git_head()
                    with self.state.lock:
                        remotes = [dict(r) for r in self.state.remotes]
                    self._sse({"type": "live", "head": head["sha"],
                               "epoch": head["epoch"], "remotes": remotes,
                               "queue": queue_snapshot(self.state)})
                    next_heartbeat = now + 5.0
                else:
                    time.sleep(min(1.0, next_heartbeat - now))
        except (ConnectionError, BrokenPipeError, ValueError):
            return

    def _sse(self, payload: dict) -> None:
        assert self.wfile is not None
        line = "data: " + json.dumps(payload) + "\n\n"
        self.wfile.write(line.encode("utf-8"))
        self.wfile.flush()


def build_server(repo: Path, port: int,
                 watch: bool,
                 dispatch_queue: bool = True
                 ) -> tuple[ThreadingHTTPServer, threading.Event]:
    CockpitHandler.state = CockpitState(repo, dispatch_queue=dispatch_queue)
    _refresh_queue_snapshot(CockpitHandler.state)
    stop = threading.Event()
    remote_thread = threading.Thread(
        target=remote_daemon, args=(CockpitHandler.state, stop),
        daemon=True)
    remote_thread.start()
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
    args = parser.parse_args(argv)
    repo = Path(args.repo_root).resolve()
    server, _stop = build_server(repo, args.port, args.watch,
                                 dispatch_queue=args.dispatch_queue)
    addr = server.server_address
    print(f"cockpit live at http://127.0.0.1:{addr[1]}/ "
          f"(watch={'on' if args.watch else 'off'}, "
          f"dispatch-queue={'on' if args.dispatch_queue else 'off'})",
          flush=True)
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        pass
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
