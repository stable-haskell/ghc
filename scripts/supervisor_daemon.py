#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Zero-LLM event-driven ops daemon (Tier-1 supervisor tick).

Runs all routine Tier-1 supervisor checks deterministically in Python
with zero LLM tokens, appends a structured health record per tick, stays
silent when healthy, and wakes Neon ONLY on real exceptions via
``notify-pane`` (one compact alert per failing tick).

Tick steps (``--once`` or ``--interval-s`` daemon loop):

1. Launches a detached incremental Google Drive transcript sync
   (``scripts/archive_agent_transcripts.py``, 600s cap; skipped with
   ``--skip-gdrive`` or in test mode).
2. Runs ``scripts/audit_token_burn.py --json`` and parses its warnings;
   failover-aware: an authorized ``claude``/``grok`` entry in
   ``.build/fleet/provider_state.json`` suppresses false
   ``LOW_CONCURRENCY`` / ``DRIFT muse`` escalations. A corrupt provider
   file fails closed (no suppression + a ``PROVIDER_STATE_CORRUPT``
   warning).
3. Runs dashboard & backlog integrity gates (``--check`` modes).
4. Queries cockpit ``/api/queue`` (if reachable) for idle remote Macs
   with queued work elsewhere, and probes remote disk free space
   (``< 30 GiB`` warns) via ``scripts/remote_ssh.sh``.
5. Pixel freshness: ``STALE_PIXEL`` when the latest temurin-jar/normal
   run in ``testsuite-pixel-normal.json`` is >24h old, and
   ``UNINGESTED_SHARDS`` when a complete shard triple sits in the
   on-disk queue state with no matching store run (``--skip-pixel``).

Usage::

    python3 scripts/supervisor_daemon.py --once
    python3 scripts/supervisor_daemon.py --interval-s 7200
    python3 scripts/supervisor_daemon.py --once --dry-run --skip-gdrive

Only the Python standard library is used. Every subprocess/SSH call
carries an explicit timeout. Invalid inputs fail closed.
"""

from __future__ import annotations

import argparse
import datetime
import json
import re
import os
import subprocess
import sys
import time
import urllib.request
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parent

SUPERVISOR_ROLE = "jvm-ghc-neon-supervisor"
NOTIFY_PANE = Path.home() / ".config" / "ai" / "bin" / "notify-pane"

DEFAULT_INTERVAL_S = 7200
DEFAULT_HEARTBEAT_S = 43200
GDRIVE_SYNC_CAP_S = 600
GDRIVE_OUT_DIR = (
    "/Users/angerman/Library/CloudStorage/"
    "GoogleDrive-moritz.angermann@gmail.com/My Drive/"
    "jvm-ghc-agent-logs"
)

PROVIDER_STATE_REL = Path(".build") / "fleet" / "provider_state.json"
HEALTH_LOG_REL = Path(".build") / "logs" / "supervisor-daemon.jsonl"
HEARTBEAT_REL = Path(".build") / "supervisor-daemon-heartbeat"

FAILOVER_PROVIDERS = ("claude", "grok")

REMOTE_MACS = (
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
)
# Note [x86_64-linux-9 builder wiring]: the Hetzner NixOS builder joins
# disk monitoring alongside the Macs. ``REMOTE_MACS`` stays strictly
# Darwin (``IDLE_MAC`` queue analysis); ``REMOTE_LINUX_HOSTS`` carries
# the Linux builders. ``probe_remote_disks`` covers both fleets against
# the same ``DISK_FLOOR_GIB`` floor, probing ``/build`` on Linux (where
# ``/tmp`` is a small tmpfs over the 1.9 TiB XFS NVMe volume) and ``/``
# on the Macs.
REMOTE_LINUX_HOSTS = (
    "x86_64-linux-9",
)
DISK_FLOOR_GIB = 30.0

# Note [W294 stale pixel / uningested shards]: the longitudinal pixel
# store must keep moving.  ``STALE_PIXEL`` fires when the latest
# temurin-jar/normal run is older than 24h (or the store is missing /
# corrupt / holds no such run -- all fail closed), and
# ``UNINGESTED_SHARDS`` fires when a complete N/N shard triple sits in
# the on-disk queue state with no matching run in the store.  Grouping
# mirrors ``pixel_auto_ingest.find_complete_shard_triples``.
PIXEL_STORE_REL = Path("docs") / "reports" / "testsuite-pixel-normal.json"
PIXEL_QUEUE_STATE = "/tmp/jvm-ghc-events/remote-queue.json"
PIXEL_QUEUE_ENV = "JVM_GHC_REMOTE_QUEUE_FILE"
STALE_PIXEL_THRESHOLD_S = 86400
STALE_PIXEL_TARGET = "temurin-jar"
STALE_PIXEL_WAY = "normal"
_SHARD_LABEL_RE = re.compile(
    r"^pixel-(?P<variant>stock-stable-ghc|stock-ghc-oracle|temurin-ncg|temurin-llvm|temurin-jar|graal-jar|ghc-ng-ncg|ghc-ng-llvm|stock|jvm-temurin|jvm-graal|jvm)-(?P<way>threaded2_O2|profthreaded|threaded1|threaded2|optllvm|optasm|profasm|ghci-opt|normal|opt|O2|O1|prof|ghci|-O1|-O)-shard-(?P<k>\d+)-(?P<n>\d+)-"
    r"(?P<commit>[0-9a-fA-F]{7,40})$")
_SHARD_VARIANTS = frozenset({
    "stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
    "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
    "stock-ghc-oracle", "jvm", "jvm-temurin", "jvm-graal"})
_SHARD_WAYS = frozenset({
    "normal", "optasm", "optllvm", "opt", "O1", "O2", "prof", "profasm",
    "profthreaded", "threaded1", "threaded2", "threaded2_O2", "ghci",
    "ghci-opt", "-O", "-O1"})

CHECK_CMDS: tuple[tuple[str, tuple[str, ...], int], ...] = (
    ("todo-tracks", ("sync_todo_tracks.py", "--check"), 120),
    ("estimation", ("render_estimation_dashboard.py", "--check"), 300),
    ("project",
     ("render_project_dashboard.py", "--probe-remotes",
      "--audit-breakdown", "--check"), 600),
    ("dashboard-js", ("check_dashboard_js.py",), 300),
    ("remediation-backlog",
     ("generate_remediation_backlog.py", "--check"), 300),
)

# Note [Failover-aware burn audit]
# During an authorized user-approved provider failover (``claude`` or
# ``grok`` active in ``provider_state.json``) the fleet legitimately runs
# zero live ``muse`` workers, so ``LOW_CONCURRENCY`` and ``DRIFT muse``
# findings describe the approved configuration, not drift. Only those two
# muse-fleet-shape categories are suppressed; burn/drift findings about
# coordinator behavior (``BURN``, ``DRIFT tier2``, ``THRASH``,
# ``STALE_PERF``) still escalate. A missing file means no failover; a
# corrupt file fails closed (no suppression + ``PROVIDER_STATE_CORRUPT``).
_FAILOVER_SUPPRESSED_PREFIXES = ("LOW_CONCURRENCY", "DRIFT muse")


def utc_now_iso() -> str:
    """Current UTC time as an ISO-8601 string."""
    return datetime.datetime.now(datetime.timezone.utc).isoformat()


def is_test_mode() -> bool:
    """True when running under the unit-test harness (no side effects)."""
    return os.environ.get("SUPERVISOR_DAEMON_TEST") == "1"


def read_provider_state(path: Path) -> tuple[str | None, bool, str | None]:
    """Read the fleet provider-failover file (never raises).

    Returns ``(provider, failover_active, error)``. ``failover_active``
    is True only for a valid file naming an authorized ``claude``/``grok``
    provider. Missing file => ``(None, False, None)``. Corrupt file or
    schema violation => ``(None, False, <reason>)`` (fail closed).
    """
    try:
        raw = path.read_text(encoding="utf-8")
    except FileNotFoundError:
        return None, False, None
    except OSError as exc:
        return None, False, "unreadable: " + str(exc)
    try:
        data = json.loads(raw)
    except ValueError as exc:
        return None, False, "corrupt JSON: " + str(exc)
    if not isinstance(data, dict):
        return None, False, "schema: top-level object required"
    provider = data.get("active_provider", data.get("provider"))
    if provider is None:
        return None, False, "schema: missing active_provider"
    name = str(provider).strip().lower()
    if not name:
        return None, False, "schema: empty active_provider"
    if data.get("authorized") is False:
        return name, False, None
    if name in FAILOVER_PROVIDERS:
        return name, True, None
    return name, False, None


def filter_failover_warnings(warnings: list[str],
                             failover_active: bool) -> list[str]:
    """Drop approved-failover fleet-shape warnings (pure function)."""
    if not failover_active:
        return list(warnings)
    kept: list[str] = []
    for warn in warnings:
        text = str(warn)
        if text.startswith(_FAILOVER_SUPPRESSED_PREFIXES):
            continue
        kept.append(text)
    return kept


def run_check(argv: list[str], timeout_s: int) -> tuple[int, str]:
    """Run one gate command; return ``(rc, output_tail)`` (never raises).

    ``rc`` is ``-1`` on timeout, ``-2`` on launch failure; both fail
    closed downstream.
    """
    try:
        proc = subprocess.run(
            argv,
            capture_output=True,
            text=True,
            timeout=timeout_s,
            check=False,
        )
    except subprocess.TimeoutExpired:
        return -1, "TIMEOUT after " + str(timeout_s) + "s: " + " ".join(argv)
    except OSError as exc:
        return -2, "LAUNCH FAILED: " + str(exc)
    tail = (proc.stdout + "\n" + proc.stderr).strip().splitlines()
    tail = tail[-15:]
    return proc.returncode, "\n".join(tail)


def run_token_audit(scripts_dir: Path,
                    timeout_s: int = 120) -> list[str]:
    """Run the token-burn audit; return warnings (fail-closed list)."""
    # Note [Full-output audit parse]: ``run_check`` truncates to a
    # 15-line tail for alert text, which shreds multi-line ``--json``.
    # The audit therefore runs its own subprocess call and parses the
    # complete stdout (never the tail, never stderr).
    argv = [sys.executable, str(scripts_dir / "audit_token_burn.py"),
            "--json"]
    try:
        proc = subprocess.run(
            argv,
            capture_output=True,
            text=True,
            timeout=timeout_s,
            check=False,
        )
    except subprocess.TimeoutExpired:
        return ["TOKEN_AUDIT_UNAVAILABLE (timeout " + str(timeout_s)
                + "s)"]
    except OSError as exc:
        return ["TOKEN_AUDIT_UNAVAILABLE (launch): " + str(exc)[:160]]
    if proc.returncode != 0:
        # Note [JSON-first audit parse]: ``--json`` is the machine
        # contract; stdout scanning is only a best-effort fallback so a
        # changed human-readable line never hides a burn escalation.
        found = [line.strip() for line in proc.stdout.splitlines()
                 if line.strip().startswith("WARN:")]
        if found:
            return found
        tail = (proc.stdout + "\n" + proc.stderr).strip().splitlines()
        tail = tail[-5:]
        return ["TOKEN_AUDIT_UNAVAILABLE (rc=" + str(proc.returncode)
                + "): " + "\n".join(tail)[:300]]
    try:
        data = json.loads(proc.stdout)
    except ValueError as exc:
        return ["TOKEN_AUDIT_UNPARSEABLE: " + str(exc)]
    if not isinstance(data, dict):
        return ["TOKEN_AUDIT_UNPARSEABLE: top-level object required"]
    warns = data.get("warnings", [])
    if not isinstance(warns, list):
        return ["TOKEN_AUDIT_UNPARSEABLE: warnings list required"]
    return [str(w) for w in warns]


def run_integrity_checks(scripts_dir: Path) -> list[str]:
    """Run every dashboard/backlog ``--check`` gate; return warnings."""
    warns: list[str] = []
    for name, rel_argv, timeout_s in CHECK_CMDS:
        argv = [sys.executable, str(scripts_dir / rel_argv[0]),
                *rel_argv[1:]]
        rc, out = run_check(argv, timeout_s)
        if rc != 0:
            first = out.splitlines()[0] if out.splitlines() else ""
            warns.append("CHECK_FAILED " + name + " (rc=" + str(rc) + "): "
                         + first[:200])
    return warns


def fetch_queue_snapshot(cockpit_url: str,
                         timeout_s: int = 15) -> tuple[dict | None, str | None]:
    """GET the cockpit ``/api/queue`` snapshot (never raises)."""
    url = cockpit_url.rstrip("/") + "/api/queue"
    try:
        with urllib.request.urlopen(url, timeout=timeout_s) as resp:
            raw = resp.read().decode("utf-8", errors="replace")
    except Exception as exc:
        return None, "unreachable: " + str(exc)[:160]
    try:
        data = json.loads(raw)
    except ValueError as exc:
        return None, "corrupt JSON: " + str(exc)[:160]
    if not isinstance(data, dict):
        return None, "schema: top-level object required"
    return data, None


def _canonical_mac(host: object) -> str | None:
    """Map a queue ``host`` value to ``darwin-N`` (None when unknown)."""
    text = str(host or "").strip().lower()
    for mac in REMOTE_MACS:
        short = mac.split(".")[0].replace("aarch64-", "")
        if text in (mac.lower(), short):
            return short
    if text in ("any", "", "local", "localhost"):
        return "any"
    return None


def analyze_queue(snapshot: dict) -> list[str]:
    """Detect idle Macs with queued work elsewhere (pure function)."""
    warns: list[str] = []
    queued = snapshot.get("queued", [])
    running = snapshot.get("running", [])
    if not isinstance(queued, list) or not isinstance(running, list):
        return ["QUEUE_UNPARSEABLE: queued/running lists required"]
    queued_hosts: set[str] = set()
    for row in queued:
        if not isinstance(row, dict):
            continue
        mac = _canonical_mac(row.get("host"))
        queued_hosts.add(mac or "unknown")
    busy: set[str] = set()
    for row in running:
        if not isinstance(row, dict):
            continue
        mac = _canonical_mac(row.get("host"))
        if mac and mac != "any":
            busy.add(mac)
    if not queued:
        return []
    idle = [mac.split(".")[0].replace("aarch64-", "")
            for mac in REMOTE_MACS
            if mac.split(".")[0].replace("aarch64-", "") not in busy]
    if idle:
        details = ",".join(sorted(queued_hosts))
        warns.append("IDLE_MAC queued=" + str(len(queued))
                     + " hosts=[" + details + "] idle=["
                     + ",".join(idle) + "]")
    return warns


def parse_df_available_gib(df_out: str) -> float | None:
    """Parse ``df -k /`` output to free GiB (None when unparseable)."""
    lines = [ln.split() for ln in df_out.strip().splitlines() if ln.split()]
    if len(lines) < 2:
        return None
    for parts in lines[1:]:
        if len(parts) >= 4 and parts[0].startswith("/"):
            try:
                return float(parts[3]) / 1024.0 / 1024.0
            except ValueError:
                return None
    try:
        return float(lines[1][3]) / 1024.0 / 1024.0
    except (IndexError, ValueError):
        return None


def probe_remote_disks(scripts_dir: Path,
                       timeout_s: int = 30) -> list[str]:
    """Warn for remote builders with ``< 30 GiB`` free (fail-closed).

    Covers the Darwin Macs (``df -k /``) and the Linux builders
    (``df -k /build``); every target shares ``DISK_FLOOR_GIB``.
    """
    warns: list[str] = []
    targets = ([(host, "/") for host in REMOTE_MACS]
               + [(host, "/build") for host in REMOTE_LINUX_HOSTS])
    for host, mount in targets:
        rc, out = run_check(
            [str(scripts_dir / "remote_ssh.sh"), "--timeout",
             str(timeout_s), host, "df", "-k", mount],
            timeout_s + 10,
        )
        if rc != 0:
            short = _canonical_mac(host) or host
            warns.append("DISK_PROBE_FAILED " + short + " (rc="
                         + str(rc) + ")")
            continue
        free = parse_df_available_gib(out)
        if free is None:
            short = _canonical_mac(host) or host
            warns.append("DISK_PROBE_UNPARSEABLE " + short)
        elif free < DISK_FLOOR_GIB:
            short = _canonical_mac(host) or host
            warns.append("DISK_LOW " + short + " free="
                         + ("%.1f" % free) + "GiB (< "
                         + ("%.0f" % DISK_FLOOR_GIB) + "GiB floor)")
    return warns


def launch_gdrive_sync(scripts_dir: Path, log_dir: Path) -> str:
    """Launch the detached incremental Drive sync (never raises).

    Returns a short status string for the health record.
    """
    if is_test_mode():
        return "skipped (test mode)"
    cmd = ["timeout", str(GDRIVE_SYNC_CAP_S), sys.executable,
           str(scripts_dir / "archive_agent_transcripts.py"),
           "--jobs", "6", "--no-receipt",
           "--out-dir", GDRIVE_OUT_DIR]
    try:
        log_dir.mkdir(parents=True, exist_ok=True)
        sink = open(str(log_dir / "gdrive-sync.log"), "ab")
    except OSError as exc:
        return "skip: cannot open sync log: " + str(exc)[:120]
    try:
        proc = subprocess.Popen(
            cmd,
            stdout=sink,
            stderr=subprocess.STDOUT,
            stdin=subprocess.DEVNULL,
            start_new_session=True,
            close_fds=True,
        )
        return "launched pid=" + str(proc.pid)
    except OSError as exc:
        return "launch failed: " + str(exc)[:160]
    finally:
        try:
            sink.close()
        except OSError:
            pass


def resolve_notify_target(timeout_s: int = 10) -> str | None:
    """Resolve the Neon pane to a named ``session:window.pane`` target.

    Never returns a raw ``%N`` id: ``%N`` hits are promoted via
    ``tmux display-message``; when tmux resolution is unavailable the
    canonical role name is returned for ``notify-pane --name``.
    Returns None only when even the role name is unusable (never here).
    """
    pane_id: str | None = None
    try:
        sys.path.insert(0, str(HERE))
        import tmux_roles as _tr
        try:
            pane_id = _tr.resolve_pane(SUPERVISOR_ROLE)
        finally:
            try:
                sys.path.remove(str(HERE))
            except ValueError:
                pass
    except Exception:
        pane_id = None
    if pane_id and not pane_id.startswith("%"):
        return pane_id
    if pane_id:
        try:
            proc = subprocess.run(
                ["tmux", "display-message", "-p", "-t", pane_id,
                 "#{session_name}:#{window_name}.#{pane_index}"],
                capture_output=True,
                text=True,
                timeout=timeout_s,
                check=False,
            )
            named = proc.stdout.strip()
            if proc.returncode == 0 and named and not named.startswith("%"):
                return named
        except (OSError, subprocess.TimeoutExpired):
            pass
    return SUPERVISOR_ROLE


def send_alert(target: str, message: str, dry_run: bool,
               timeout_s: int = 30) -> bool:
    """Send ONE compact alert via ``notify-pane`` (never raises)."""
    if dry_run:
        print("DRY-RUN alert -> " + target + ": " + message)
        return True
    argv = [str(NOTIFY_PANE)]
    if target == SUPERVISOR_ROLE:
        argv += ["--name", target]
    else:
        argv += ["--pane", target]
    argv += ["--label", "supervisor-daemon", "--message", message]
    try:
        proc = subprocess.run(
            argv,
            capture_output=True,
            text=True,
            timeout=timeout_s,
            check=False,
        )
        return proc.returncode == 0
    except (OSError, subprocess.TimeoutExpired):
        return False


def append_health_record(log_path: Path, record: dict) -> None:
    """Append one JSON health record (never raises; fails open)."""
    try:
        log_path.parent.mkdir(parents=True, exist_ok=True)
        with open(str(log_path), "a", encoding="utf-8") as fh:
            fh.write(json.dumps(record, sort_keys=True) + "\n")
    except OSError as exc:
        print("warning: cannot append health record: " + str(exc),
              file=sys.stderr)


def read_heartbeat(state_path: Path) -> float:
    """Last heartbeat epoch (0.0 when missing/corrupt: heartbeat due)."""
    try:
        return float(state_path.read_text(encoding="utf-8").strip())
    except (OSError, ValueError):
        return 0.0


def write_heartbeat(state_path: Path, now: float) -> None:
    """Persist the heartbeat epoch (never raises)."""
    try:
        state_path.parent.mkdir(parents=True, exist_ok=True)
        state_path.write_text(str(now), encoding="utf-8")
    except OSError as exc:
        print("warning: cannot persist heartbeat: " + str(exc),
              file=sys.stderr)


def build_alert_message(warnings: list[str]) -> str:
    """One compact single-line Neon alert (no newlines for TUI safety)."""
    joined = " | ".join(str(w)[:160] for w in warnings[:6])
    extra = ""
    if len(warnings) > 6:
        extra = " (+" + str(len(warnings) - 6) + " more)"
    return "[supervisor-daemon] " + str(len(warnings)) + " exception(s): " \
        + joined + extra


def _parse_run_timestamp(value: object) -> float | None:
    """Epoch seconds for an ISO-8601 / epoch store timestamp (None = bad)."""
    if isinstance(value, (int, float)) and not isinstance(value, bool):
        return float(value)
    if not isinstance(value, str) or not value.strip():
        return None
    text = value.strip()
    try:
        parsed = datetime.datetime.fromisoformat(
            text[:-1] + "+00:00" if text.endswith(("Z", "z")) else text)
    except ValueError:
        return None
    if parsed.tzinfo is None:
        parsed = parsed.replace(tzinfo=datetime.timezone.utc)
    return parsed.timestamp()


def _canonical_target(target: object) -> str:
    text = str(target or "")
    return "stock" if text == "stock-ghc-oracle" else text


def _commit_matches(stored: object, token: str) -> bool:
    """True when a stored commit and a short label token name one commit."""
    text = str(stored or "")
    return bool(text) and (text == token or text.startswith(token)
                           or token.startswith(text))


def check_stale_pixel(store: object, now_epoch: float,
                      threshold_s: float = STALE_PIXEL_THRESHOLD_S,
                      target: str = STALE_PIXEL_TARGET,
                      way: str = STALE_PIXEL_WAY) -> list[str]:
    """``STALE_PIXEL`` warnings for the latest *target*/*way* run.

    *store* is a parsed store dict, ``None``, or a ``Path`` to one.
    Missing/corrupt stores, a non-list ``runs``, no matching run, and an
    unparseable latest timestamp all fail closed with a warning; a run
    younger than *threshold_s* (24h default) is silent.
    """
    if isinstance(store, Path):
        loaded, err = _load_pixel_store(store)
        if err is not None:
            return ["STALE_PIXEL " + target + "/" + way + " " + err]
        store = loaded
    label = target + "/" + way
    if not isinstance(store, dict):
        return ["STALE_PIXEL " + label + " store missing or unparseable"]
    runs = store.get("runs")
    if not isinstance(runs, list):
        return ["STALE_PIXEL " + label + " store unparseable: runs list required"]
    latest: float | None = None
    latest_raw: object = None
    for run in runs:
        if not isinstance(run, dict):
            continue
        if _canonical_target(run.get("target")) != _canonical_target(target) \
                or run.get("way") != way:
            continue
        ts = _parse_run_timestamp(run.get("timestamp"))
        if ts is not None and (latest is None or ts >= latest):
            latest, latest_raw = ts, run.get("timestamp")
    if latest is None:
        return ["STALE_PIXEL " + label + " no parseable run in store"]
    age_s = float(now_epoch) - latest
    if age_s > threshold_s:
        return ["STALE_PIXEL " + label + " latest=" + str(latest_raw)
                + " age_h=" + ("%.1f" % (age_s / 3600.0))
                + " (>24h)"]
    return []


def parse_shard_label(label: object) -> dict | None:
    """Parse ``pixel-<variant>-<way>-shard-K-N-<commit>`` (None if malformed)."""
    if not isinstance(label, str):
        return None
    match = _SHARD_LABEL_RE.match(label.strip())
    if match is None:
        return None
    variant = match.group("variant")
    way = {"-O": "opt", "-O1": "opt", "O1": "opt"}.get(
        match.group("way"), match.group("way"))
    if variant not in _SHARD_VARIANTS or way not in _SHARD_WAYS:
        return None
    k, n = int(match.group("k")), int(match.group("n"))
    if n < 1 or not 1 <= k <= n:
        return None
    return {"variant": variant, "way": way, "k": k, "n": n,
            "commit": match.group("commit")}


def _shard_junit_present(job: dict) -> bool:
    for key in ("pixel_junit_path", "pixel_junit", "remote_junit",
                "junit_xml", "junit"):
        val = job.get(key)
        if isinstance(val, str) and val.strip():
            return True
    cmd = job.get("cmd")
    return isinstance(cmd, str) and "--out-dir" in cmd


def find_uningested_shard_triples(jobs: object,
                                  store: object) -> list[str]:
    """``UNINGESTED_SHARDS`` warnings for complete triples absent the store.

    A triple is complete when every K in 1..N appears exactly once with
    status done/done_with_failures and a junit path; it is uningested
    when no store run matches (variant, way, commit-token).  The store
    is ground truth: a ``shard_triple_ingested`` stamp without a store
    run still alerts.
    """
    if not isinstance(jobs, list):
        return []
    groups: dict[tuple, dict] = {}
    for job in jobs:
        if not isinstance(job, dict):
            continue
        parsed = parse_shard_label(job.get("label"))
        if parsed is None:
            continue
        key = (parsed["commit"], parsed["variant"], parsed["way"])
        group = groups.setdefault(
            key, {"n": parsed["n"], "by_k": {}, "bad": False})
        if group["n"] != parsed["n"] or parsed["k"] in group["by_k"]:
            group["bad"] = True
        group["by_k"][parsed["k"]] = job
    runs = store.get("runs") if isinstance(store, dict) else None
    runs = runs if isinstance(runs, list) else []
    warns: list[str] = []
    for (commit, variant, way), group in sorted(groups.items()):
        if group["bad"]:
            continue
        n = int(group["n"])
        by_k = group["by_k"]
        if set(by_k) != set(range(1, n + 1)):
            continue
        if any(by_k[k].get("status") not in ("done", "done_with_failures")
               or not _shard_junit_present(by_k[k])
               for k in range(1, n + 1)):
            continue
        ingested = any(
            isinstance(run, dict)
            and _canonical_target(run.get("target")) == _canonical_target(variant)
            and run.get("way") == way
            and _commit_matches(run.get("commit"), commit)
            for run in runs)
        if ingested:
            continue
        label = "pixel-%s-%s-shard-%d-%d-%s" % (variant, way, 1, n, commit)
        ids = ",".join(str(by_k[k].get("id") or "") for k in range(1, n + 1))
        warns.append("UNINGESTED_SHARDS " + label + " jobs=[" + ids + "]")
    return warns


def _load_pixel_store(path: Path) -> tuple[dict | None, str | None]:
    """Load the pixel store; ``(store, None)`` or ``(None, reason)``."""
    try:
        raw = path.read_text(encoding="utf-8")
    except FileNotFoundError:
        return None, "store missing: " + str(path)
    except OSError as exc:
        return None, "store unreadable: " + str(exc)[:120]
    try:
        data = json.loads(raw)
    except ValueError as exc:
        return None, "store corrupt JSON: " + str(exc)[:120]
    if not isinstance(data, dict):
        return None, "store corrupt: top-level object required"
    return data, None


def check_pixel_health(store_path: Path, queue_state_path: Path,
                       now_epoch: float) -> list[str]:
    """STALE_PIXEL + UNINGESTED_SHARDS for one tick (never raises)."""
    warns = check_stale_pixel(store_path, now_epoch)
    store, err = _load_pixel_store(Path(store_path))
    if err is not None or store is None:
        return warns
    try:
        raw = Path(queue_state_path).read_text(encoding="utf-8")
    except FileNotFoundError:
        return warns
    except OSError as exc:
        return warns + ["UNINGESTED_SHARDS queue state unreadable: "
                        + str(exc)[:120]]
    try:
        queue = json.loads(raw)
    except ValueError as exc:
        return warns + ["UNINGESTED_SHARDS queue state corrupt JSON: "
                        + str(exc)[:120]]
    jobs = queue.get("jobs") if isinstance(queue, dict) else None
    if not isinstance(jobs, list):
        return warns + ["UNINGESTED_SHARDS queue state corrupt: "
                        "jobs list required"]
    return warns + find_uningested_shard_triples(jobs, store)


def tick(args: argparse.Namespace) -> int:
    """Run one full supervisor tick; 0 == healthy, 1 == exception."""
    repo = Path(args.repo_root).resolve()
    scripts_dir = repo / "scripts"
    log_path = Path(args.log_file) if args.log_file else repo / HEALTH_LOG_REL
    provider_path = (Path(args.provider_state) if args.provider_state
                     else repo / PROVIDER_STATE_REL)
    now = time.time()
    warnings: list[str] = []
    details: dict = {}

    if args.skip_gdrive or is_test_mode():
        details["gdrive"] = "skipped (test mode)" if is_test_mode() \
            else "skipped (--skip-gdrive)"
    else:
        details["gdrive"] = launch_gdrive_sync(scripts_dir, log_path.parent)

    provider, failover, provider_err = read_provider_state(provider_path)
    details["provider"] = provider
    details["failover_active"] = failover
    if provider_err is not None:
        warnings.append("PROVIDER_STATE_CORRUPT: " + provider_err[:160])

    burn_warns = run_token_audit(scripts_dir)
    burn_warns = filter_failover_warnings(burn_warns, failover)
    warnings.extend(burn_warns)
    details["burn_warnings"] = burn_warns

    integrity_warns = run_integrity_checks(scripts_dir)
    warnings.extend(integrity_warns)
    details["integrity_warnings"] = integrity_warns

    if args.skip_queue:
        details["queue"] = "skipped"
    else:
        snapshot, queue_err = fetch_queue_snapshot(args.cockpit_url)
        if snapshot is None:
            details["queue"] = "unreachable: " + str(queue_err)
        else:
            queue_warns = analyze_queue(snapshot)
            warnings.extend(queue_warns)
            details["queue_warnings"] = queue_warns

    if args.skip_disk:
        details["disk"] = "skipped"
    else:
        disk_warns = probe_remote_disks(scripts_dir)
        warnings.extend(disk_warns)
        details["disk_warnings"] = disk_warns

    if getattr(args, "skip_pixel", False):
        details["pixel"] = "skipped"
    else:
        pixel_store = (Path(args.pixel_store) if args.pixel_store
                       else repo / PIXEL_STORE_REL)
        queue_state = (Path(args.queue_state) if args.queue_state
                       else Path(os.environ.get(PIXEL_QUEUE_ENV)
                                 or PIXEL_QUEUE_STATE))
        if not pixel_store.is_file():
            # Sparse/test checkouts carry no pixel store; the standalone
            # check_stale_pixel still fails closed on a missing store.
            details["pixel"] = "skipped (store absent)"
        else:
            pixel_warns = check_pixel_health(pixel_store, queue_state, now)
            warnings.extend(pixel_warns)
            details["pixel_warnings"] = pixel_warns

    healthy = not warnings
    notified = False
    heartbeat_sent = False
    if not healthy:
        target = args.notify_target or resolve_notify_target()
        notified = send_alert(target, build_alert_message(warnings),
                              args.dry_run)
    elif args.heartbeat_every_s > 0:
        state_path = (Path(args.heartbeat_file) if args.heartbeat_file
                      else repo / HEARTBEAT_REL)
        last = read_heartbeat(state_path)
        if now - last >= args.heartbeat_every_s:
            target = args.notify_target or resolve_notify_target()
            notified = send_alert(
                target,
                "[supervisor-daemon] healthy heartbeat: all checks green",
                args.dry_run)
            heartbeat_sent = notified
            if notified and not args.dry_run:
                write_heartbeat(state_path, now)

    record = {
        "ts": utc_now_iso(),
        "healthy": healthy,
        "warnings": warnings,
        "notified": notified,
        "heartbeat": heartbeat_sent,
        "failover_active": failover,
        "details": details,
    }
    append_health_record(log_path, record)
    if args.dry_run:
        print(json.dumps(record, indent=2, sort_keys=True))
    return 0 if healthy else 1


def build_parser() -> argparse.ArgumentParser:
    """CLI parser (see module docstring for the ops contract)."""
    ap = argparse.ArgumentParser(
        description="Zero-LLM event-driven Tier-1 supervisor daemon.")
    ap.add_argument("--once", action="store_true",
                    help="run a single tick and exit")
    ap.add_argument("--interval-s", type=int, default=DEFAULT_INTERVAL_S,
                    help="daemon loop period in seconds (default: %(default)s)")
    ap.add_argument("--heartbeat-every-s", type=int,
                    default=DEFAULT_HEARTBEAT_S,
                    help="quiet healthy heartbeat period; 0 disables "
                    "(default: %(default)s)")
    ap.add_argument("--dry-run", action="store_true",
                    help="print the alert instead of calling notify-pane")
    ap.add_argument("--skip-gdrive", action="store_true",
                    help="skip the detached Drive transcript sync")
    ap.add_argument("--skip-queue", action="store_true",
                    help="skip the cockpit /api/queue probe")
    ap.add_argument("--skip-disk", action="store_true",
                    help="skip remote disk-free probes")
    ap.add_argument("--skip-pixel", action="store_true",
                    help="skip STALE_PIXEL / UNINGESTED_SHARDS checks")
    ap.add_argument("--pixel-store", default=None,
                    help="testsuite-pixel-normal.json path override (tests)")
    ap.add_argument("--queue-state", default=None,
                    help="remote-queue state JSON override for "
                    "UNINGESTED_SHARDS (tests)")
    ap.add_argument("--cockpit-url", default="http://127.0.0.1:8787",
                    help="cockpit base URL (default: %(default)s)")
    ap.add_argument("--repo-root", default=str(REPO),
                    help="repository root (default: %(default)s)")
    ap.add_argument("--log-file", default=None,
                    help="health JSONL path (default: <repo>/"
                    + str(HEALTH_LOG_REL) + ")")
    ap.add_argument("--provider-state", default=None,
                    help="provider_state.json path override (tests)")
    ap.add_argument("--heartbeat-file", default=None,
                    help="heartbeat epoch file override (tests)")
    ap.add_argument("--notify-target", default=None,
                    help="notify-pane target override (tests)")
    return ap


def main(argv: list[str] | None = None) -> int:
    """Entry point: ``--once`` for one tick, else daemon loop."""
    args = build_parser().parse_args(argv)
    if args.interval_s <= 0:
        print("error: --interval-s must be positive", file=sys.stderr)
        return 2
    if args.heartbeat_every_s < 0:
        print("error: --heartbeat-every-s must be >= 0", file=sys.stderr)
        return 2
    if args.once:
        return tick(args)
    rc = 0
    while True:
        try:
            rc = tick(args)
        except KeyboardInterrupt:
            break
        except Exception as exc:  # fail closed: record, alert, continue
            try:
                repo = Path(args.repo_root).resolve()
                log_path = (Path(args.log_file) if args.log_file
                            else repo / HEALTH_LOG_REL)
                append_health_record(log_path, {
                    "ts": utc_now_iso(),
                    "healthy": False,
                    "warnings": ["DAEMON_TICK_CRASH: " + str(exc)[:200]],
                    "notified": False,
                    "heartbeat": False,
                    "failover_active": False,
                    "details": {},
                })
            except Exception:
                pass
            rc = 1
        try:
            time.sleep(args.interval_s)
        except KeyboardInterrupt:
            break
    return rc


if __name__ == "__main__":
    raise SystemExit(main())
