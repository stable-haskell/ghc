#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Coalesced event-driven coordinator wakeup helper (Lane 73).

Moves the Three-Tier autonomous engineering fleet from pure polling to a
coalesced event-driven wakeup architecture with dual safety-net fallback
timers (zero token-burn thrash, deterministic wrapper-level exit hooks,
safe for live interactive coordinator tmux panes).

Two queues:

- ``builders`` (remote Macs ``darwin-1``/``3``/``4``/``5``, perf/testsuite/
  flagship/Stackage jobs): batched coalesced wake requiring ``min_batch = 2``
  drained builders (or ``max_wait_s = 1800`` for a lone straggler) AND
  rate-limited to ``cooldown_s = 1800`` so builder wakes never exceed ~2/hr.
- ``muse`` (local 8-12 ``muse-spark-1.3`` pool): batched coalesced wake
  preserving the Single-Runner / Zero-Thrash Rule. Fires ONLY when
  ``pending_count >= min_batch`` (default 5 commits/lanes) OR
  ``now - oldest_pending_ts >= max_wait_s`` (default 1800s), AND
  ``now - last_wake_ts >= cooldown_s`` (default 1800s).

Zero runtime dependencies: Python 3 stdlib only (``fcntl``-based locking,
so POSIX/macOS/Linux only).

Typical wrapper usage (``runner_slot*.sh`` / remote builder wrappers)::

    trap 'python3 scripts/wake_coordinator.py emit --queue muse \\
      --slot "$SLOT" --rc "$?" || true' EXIT

Note [Dry-run semantics]
~~~~~~~~~~~~~~~~~~~~~~~~
``--dry-run`` skips the ``tmux`` delivery call but otherwise performs the
full state transition (receipt write, policy evaluation, ``.last_wake.json``
bookkeeping, notified rotation). This keeps sequential dry-run probes
policy-consistent: a wake followed 10s later by another finish on the same
queue still reports ``rate_limited``. See Note [Coalescing policy].
"""

from __future__ import annotations

import argparse
import fcntl
import json
import os
import re
import subprocess
import sys
import tempfile
import time

DEFAULT_STATE_DIR = "/tmp/jvm-ghc-events"
DEFAULT_PANE = "jvm-ghc-hydrogen-coordinator"

QUEUES = ("builders", "muse")

# Queue defaults: (min_batch, max_wait_s, cooldown_s).
# Require >=2 drained builders or >=5 muse commits AND >=1800s debounce cooldown
# so turn rate stays <= 25/hr (max_wait_s=1800 still surfaces lone stragglers).
QUEUE_DEFAULTS = {
    "builders": {"min_batch": 2, "max_wait_s": 1800, "cooldown_s": 1800},
    "muse": {"min_batch": 5, "max_wait_s": 1800, "cooldown_s": 1800},
}

# Dual safety-net fallback timers (documented here so the playbook and the
# implementation cannot drift): Queue A (builders) 30m fallback, Queue B
# (muse) 30m fallback. The fallback timers live in the coordinator loop,
# not in this helper; this helper only provides the event-driven leg plus
# `drain`/`status` inspection for the fallback path.
SAFETY_NET_FALLBACK_S = {
    "builders": 30 * 60,
    "muse": 30 * 60,
}

_SLOT_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]*$")

# Bounded delivery timeout (seconds). Must stay <= 10 (regression gate).
DELIVERY_TIMEOUT_S = 5
# Pause between the message write and the Enter keystroke.
DELIVERY_PAUSE_S = 0.4


def _fail(msg: str, *, code: int = 1) -> None:
    print(json.dumps({"action": "error", "ok": False, "error": msg}))
    raise SystemExit(code)


def sanitize_slot(slot: str) -> str:
    """Validate a slot/host label. Fail closed on traversal or junk."""
    if slot is None or slot == "" or slot.strip() == "":
        _fail("refusing empty/whitespace-only --slot")
    if "\x00" in slot or "/" in slot or "\\" in slot or slot == ".." or ".." in slot.split("/"):
        _fail(f"refusing unsafe --slot: {slot!r}")
    if _SLOT_RE.match(slot) is None:
        _fail(f"refusing unsafe --slot: {slot!r}")
    return slot


def _ensure_dirs(state_dir: str, queue: str) -> tuple[str, str, str]:
    """Create state dirs fail-closed. Returns (queue_dir, notified_dir, lock_path)."""
    try:
        queue_dir = os.path.join(state_dir, queue)
        notified_dir = os.path.join(queue_dir, "notified")
        os.makedirs(notified_dir, exist_ok=True)
    except OSError as exc:
        _fail(f"cannot create state dir {state_dir!r}: {exc}")
    return queue_dir, notified_dir, os.path.join(state_dir, ".wake.lock")


class _Locked:
    """Exclusive flock guard on <state-dir>/.wake.lock (fail-closed)."""

    def __init__(self, state_dir: str):
        self.state_dir = state_dir
        self.lock_path = os.path.join(state_dir, ".wake.lock")
        self._fh = None

    def __enter__(self):
        try:
            os.makedirs(self.state_dir, exist_ok=True)
            # Open (creating) the lock file fail-closed.
            self._fh = open(self.lock_path, "a+b")
        except OSError as exc:
            _fail(f"cannot create lock file {self.lock_path!r}: {exc}")
        try:
            fcntl.flock(self._fh.fileno(), fcntl.LOCK_EX)
        except OSError as exc:
            try:
                self._fh.close()
            except OSError:
                pass
            _fail(f"cannot acquire lock {self.lock_path!r}: {exc}")
        return self

    def __exit__(self, *exc_info):
        try:
            if self._fh is not None:
                fcntl.flock(self._fh.fileno(), fcntl.LOCK_UN)
                self._fh.close()
        except OSError:
            pass
        return False


def _atomic_write_json(path: str, payload: dict) -> None:
    data = (json.dumps(payload, sort_keys=True) + "\n").encode("utf-8")
    fd, tmp = tempfile.mkstemp(dir=os.path.dirname(path), prefix=".tmp-", suffix=".json")
    try:
        with os.fdopen(fd, "wb") as fh:
            fh.write(data)
            fh.flush()
            os.fsync(fh.fileno())
        os.replace(tmp, path)
    except BaseException:
        try:
            os.unlink(tmp)
        except OSError:
            pass
        raise


def _read_json(path: str, default):
    try:
        with open(path, "r", encoding="utf-8") as fh:
            return json.load(fh)
    except (OSError, ValueError):
        return default


def _pending_receipts(queue_dir: str) -> list[dict]:
    receipts = []
    try:
        names = sorted(os.listdir(queue_dir))
    except OSError:
        return receipts
    for name in names:
        if not name.endswith(".done.json"):
            continue
        rec = _read_json(os.path.join(queue_dir, name), None)
        if isinstance(rec, dict):
            receipts.append(rec)
    return receipts


def _pane_has_queued_event(target: str, msg: str) -> bool:
    """True when *target* tmux pane already shows an unread queued event of the same kind."""
    m = re.match(r"^(\[EVENT:[A-Z0-9_]+)", str(msg or "").strip())
    if not m:
        return False
    prefix = m.group(1)
    try:
        proc = subprocess.run(
            ["timeout", "3", "tmux", "capture-pane", "-t", target, "-p", "-S", "-25"],
            capture_output=True, text=True, timeout=6, check=False,
        )
        if proc.returncode != 0:
            return False
        for line in proc.stdout.splitlines():
            if f"\u25b8 {prefix}" in line:
                return True
    except (OSError, subprocess.TimeoutExpired):
        return False
    return False


def _deliver_tmux_wake(pane: str, msg: str) -> None:
    """Deliver a wake message to a live tmux pane.

    Uses two separate ``send-keys`` calls: first the literal message
    (``-l`` so bracketed-paste cannot swallow it), a short pause, then a
    bare ``C-m`` (Enter). Never combines message + Enter in one call.
    Each subprocess call is bounded by ``DELIVERY_TIMEOUT_S`` (<= 10s)
    via the external ``timeout`` wrapper when available plus the
    ``subprocess`` timeout as a backstop.
    """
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
                raise RuntimeError(f"cannot resolve tmux pane {pane}")
            target = resolved
    for argv in (
        ["tmux", "send-keys", "-t", target, "-l", msg],
        ["tmux", "send-keys", "-t", target, "C-m"],
    ):
        wrapped = ["timeout", str(DELIVERY_TIMEOUT_S)] + argv
        try:
            subprocess.run(
                wrapped,
                check=True,
                timeout=DELIVERY_TIMEOUT_S + 5,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.PIPE,
            )
        except FileNotFoundError:
            # No `timeout(1)` on this host: retry bare with hard timeout.
            if argv[0] == "timeout":
                raise
            subprocess.run(
                argv,
                check=True,
                timeout=DELIVERY_TIMEOUT_S + 5,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.PIPE,
            )


def _format_payload(queue: str, receipts: list[dict]) -> str:
    parts = ",".join(f"{r.get('slot')}(rc={r.get('rc')})" for r in sorted(receipts, key=lambda r: str(r.get("slot"))))
    if queue == "builders":
        return (
            f"[EVENT:BUILDER_DONE count={len(receipts)} slots=<{parts}>] "
            "Harvest & refill idle remote builders now."
        )
    return (
        f"[EVENT:MUSE_DONE count={len(receipts)} slots=<{parts}>] "
        "Batch-harvest finished muse lanes & refill pool."
    )


def cmd_emit(args: argparse.Namespace) -> dict:
    queue = args.queue
    if queue not in QUEUES:
        _fail(f"unknown --queue: {queue!r} (expected one of {list(QUEUES)})")
    slot = sanitize_slot(args.slot)
    try:
        rc = int(args.rc)
    except (TypeError, ValueError):
        _fail(f"invalid --rc: {args.rc!r}")

    qdef = QUEUE_DEFAULTS[queue]
    min_batch = qdef["min_batch"] if args.min_batch is None else args.min_batch
    max_wait_s = qdef["max_wait_s"] if args.max_wait_s is None else args.max_wait_s
    cooldown_s = qdef["cooldown_s"] if args.cooldown_s is None else args.cooldown_s

    now = time.time()
    receipt = {
        "queue": queue,
        "slot": slot,
        "rc": rc,
        "job": args.job,
        "branch": args.branch,
        "commit": args.commit,
        "elapsed_s": args.elapsed_s,
        "finished_at": now,
    }

    with _Locked(args.state_dir):
        queue_dir, notified_dir, _ = _ensure_dirs(args.state_dir, queue)
        _atomic_write_json(os.path.join(queue_dir, f"{slot}.done.json"), receipt)

        pending = _pending_receipts(queue_dir)
        last_wake = _read_json(os.path.join(queue_dir, ".last_wake.json"), {})
        try:
            last_wake_ts = float(last_wake.get("last_wake_ts", 0.0))
        except (TypeError, ValueError):
            last_wake_ts = 0.0

        finished_list = [float(r.get("finished_at", now)) for r in pending if isinstance(r.get("finished_at"), (int, float))]
        oldest_pending_ts = min(finished_list) if finished_list else now
        pending_count = len(pending)

        batch_ready = pending_count >= min_batch
        if max_wait_s is not None and (now - oldest_pending_ts) >= max_wait_s:
            batch_ready = True
        cooldown_ok = (now - last_wake_ts) >= cooldown_s
        cooldown_remaining = max(0.0, cooldown_s - (now - last_wake_ts))

        payload = _format_payload(queue, pending)

        if not batch_ready:
            decision = {
                "action": "coalesced",
                "ok": True,
                "queue": queue,
                "slot": slot,
                "pending_count": pending_count,
                "min_batch": min_batch,
                "max_wait_s": max_wait_s,
                "cooldown_remaining_s": round(cooldown_remaining, 3),
                "payload": payload,
                "delivered": False,
            }
            print(json.dumps(decision, sort_keys=True))
            return decision

        if not cooldown_ok:
            decision = {
                "action": "rate_limited",
                "ok": True,
                "queue": queue,
                "slot": slot,
                "pending_count": pending_count,
                "cooldown_remaining_s": round(cooldown_remaining, 3),
                "payload": payload,
                "delivered": False,
            }
            print(json.dumps(decision, sort_keys=True))
            return decision

        # Wake: attempt delivery, then rotate receipts on success.
        if args.dry_run:
            decision = {
                "action": "wake",
                "ok": True,
                "queue": queue,
                "slot": slot,
                "pending_count": pending_count,
                "payload": payload,
                "delivered": False,
                "dry_run": True,
            }
            _atomic_write_json(
                os.path.join(queue_dir, ".last_wake.json"),
                {"last_wake_ts": now, "queue": queue, "count": pending_count, "dry_run": True},
            )
            for rec in pending:
                name = f"{rec.get('slot')}.done.json"
                src = os.path.join(queue_dir, name)
                try:
                    os.replace(src, os.path.join(notified_dir, name))
                except OSError:
                    pass
            print(json.dumps(decision, sort_keys=True))
            return decision

        # Deduplicate unread queued events of the same kind in the target pane
        # tray so a busy coordinator never accumulates 25+ duplicate wakeups.
        tray_target = args.pane
        if not str(tray_target).startswith("%"):
            try:
                from scripts import tmux_roles as _tr2
            except ImportError:
                try:
                    import tmux_roles as _tr2  # type: ignore[no-redef]
                except ImportError:
                    _tr2 = None  # type: ignore[assignment]
            if _tr2 is not None:
                tray_target = _tr2.resolve_pane(str(tray_target)) or tray_target
        if str(tray_target).startswith("%") and _pane_has_queued_event(
                str(tray_target), payload):
            decision = {
                "action": "tray_dedup",
                "ok": True,
                "queue": queue,
                "slot": slot,
                "pending_count": pending_count,
                "payload": payload,
                "delivered": False,
                "reason": "unread event already queued in coordinator tray",
            }
            print(json.dumps(decision, sort_keys=True))
            return decision

        try:
            _deliver_tmux_wake(args.pane, payload)
        except Exception as exc:  # fail-closed: keep receipt for fallback timer
            decision = {
                "action": "delivery_failed",
                "ok": False,
                "queue": queue,
                "slot": slot,
                "pending_count": pending_count,
                "payload": payload,
                "delivered": False,
                "error": f"{type(exc).__name__}: {exc}",
            }
            print(json.dumps(decision, sort_keys=True))
            raise SystemExit(1)

        _atomic_write_json(
            os.path.join(queue_dir, ".last_wake.json"),
            {"last_wake_ts": now, "queue": queue, "count": pending_count, "pane": args.pane},
        )
        for rec in pending:
            name = f"{rec.get('slot')}.done.json"
            src = os.path.join(queue_dir, name)
            try:
                os.replace(src, os.path.join(notified_dir, name))
            except OSError:
                pass
        decision = {
            "action": "wake",
            "ok": True,
            "queue": queue,
            "slot": slot,
            "pending_count": pending_count,
            "payload": payload,
            "delivered": True,
        }
        print(json.dumps(decision, sort_keys=True))
        return decision


def _collect_all(queue_dirs: list[str]) -> dict[str, list[dict]]:
    out: dict[str, list[dict]] = {}
    for qdir in queue_dirs:
        receipts = _pending_receipts(qdir)
        notified_dir = os.path.join(qdir, "notified")
        try:
            names = sorted(os.listdir(notified_dir))
        except OSError:
            names = []
        for name in names:
            if not name.endswith(".done.json"):
                continue
            rec = _read_json(os.path.join(notified_dir, name), None)
            if isinstance(rec, dict):
                rec = dict(rec)
                rec["_notified"] = True
                receipts.append(rec)
        receipts.sort(key=lambda r: (str(r.get("finished_at", "")), str(r.get("slot"))))
        out[os.path.basename(qdir)] = receipts
    return out


def cmd_drain(args: argparse.Namespace) -> dict:
    if args.queue not in QUEUES and args.queue != "all":
        _fail(f"unknown --queue: {args.queue!r} (expected one of {list(QUEUES) + ['all']})")
    queues = list(QUEUES) if args.queue == "all" else [args.queue]
    with _Locked(args.state_dir):
        queue_dirs = []
        for q in queues:
            queue_dirs.append(_ensure_dirs(args.state_dir, q)[0])
        collected = _collect_all(queue_dirs)
        total = 0
        for q, receipts in collected.items():
            qdir = os.path.join(args.state_dir, q)
            for rec in receipts:
                name = f"{rec.get('slot')}.done.json"
                for loc in (os.path.join(qdir, name), os.path.join(qdir, "notified", name)):
                    try:
                        os.unlink(loc)
                    except OSError:
                        pass
            total += len(receipts)
    if args.json:
        result = {"action": "drain", "ok": True, "receipts": collected, "count": total, "cleared": total}
        print(json.dumps(result, sort_keys=True))
        return result
    lines = [f"drained {total} receipt(s)"]
    for q, receipts in collected.items():
        lines.append(f"[{q}] {len(receipts)} receipt(s)")
        for rec in receipts:
            flag = " (notified)" if rec.get("_notified") else ""
            lines.append(
                f"  - {rec.get('slot')}(rc={rec.get('rc')}) job={rec.get('job')}{flag}"
            )
    print("\n".join(lines))
    return {"action": "drain", "ok": True, "receipts": collected, "count": total, "cleared": total}


def cmd_status(args: argparse.Namespace) -> dict:
    if args.queue not in QUEUES and args.queue != "all":
        _fail(f"unknown --queue: {args.queue!r} (expected one of {list(QUEUES) + ['all']})")
    queues = list(QUEUES) if args.queue == "all" else [args.queue]
    now = time.time()
    # Read-only: no lock taken (flock is only for mutating paths).
    per_queue: dict = {}
    for q in queues:
        qdir = os.path.join(args.state_dir, q)
        pending = _pending_receipts(qdir)
        last_wake = _read_json(os.path.join(qdir, ".last_wake.json"), {})
        try:
            last_wake_ts = float(last_wake.get("last_wake_ts", 0.0))
        except (TypeError, ValueError):
            last_wake_ts = 0.0
        cooldown_s = QUEUE_DEFAULTS[q]["cooldown_s"]
        per_queue[q] = {
            "pending_count": len(pending),
            "pending_slots": sorted(str(r.get("slot")) for r in pending),
            "last_wake_ts": last_wake_ts,
            "cooldown_s": cooldown_s,
            "cooldown_remaining_s": round(max(0.0, cooldown_s - (now - last_wake_ts)), 3),
            "safety_net_fallback_s": SAFETY_NET_FALLBACK_S[q],
        }
    if args.json:
        result = {"action": "status", "ok": True, "queues": per_queue}
        print(json.dumps(result, sort_keys=True))
        return result
    lines = []
    for q, info in per_queue.items():
        lines.append(
            f"[{q}] pending={info['pending_count']} slots={info['pending_slots']} "
            f"last_wake_ts={info['last_wake_ts']:.1f} "
            f"cooldown_remaining_s={info['cooldown_remaining_s']:.1f} "
            f"fallback_s={info['safety_net_fallback_s']}"
        )
    print("\n".join(lines) if lines else "no queues")
    return {"action": "status", "ok": True, "queues": per_queue}


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(description=__doc__)
    sub = p.add_subparsers(dest="cmd", required=True)

    e = sub.add_parser("emit", help="record a finished slot and maybe wake the coordinator")
    e.add_argument("--queue", required=True, help="builders|muse")
    e.add_argument("--slot", required=True, help="slot or host label")
    e.add_argument("--rc", required=True, help="exit code of the finished job")
    e.add_argument("--job", default=None)
    e.add_argument("--branch", default=None)
    e.add_argument("--commit", default=None)
    e.add_argument("--elapsed-s", default=None, type=float)
    e.add_argument("--pane", default=DEFAULT_PANE)
    e.add_argument("--state-dir", default=DEFAULT_STATE_DIR)
    e.add_argument("--dry-run", action="store_true")
    e.add_argument("--cooldown-s", default=None, type=float)
    e.add_argument("--min-batch", default=None, type=int)
    e.add_argument("--max-wait-s", default=None, type=float)
    e.set_defaults(func=cmd_emit)

    d = sub.add_parser("drain", help="read and clear pending/notified receipts")
    d.add_argument("--queue", required=True, help="builders|muse|all")
    d.add_argument("--state-dir", default=DEFAULT_STATE_DIR)
    d.add_argument("--json", action="store_true")
    d.set_defaults(func=cmd_drain)

    s = sub.add_parser("status", help="read-only inspection of queues")
    s.add_argument("--queue", default="all", help="builders|muse|all")
    s.add_argument("--state-dir", default=DEFAULT_STATE_DIR)
    s.add_argument("--json", action="store_true")
    s.set_defaults(func=cmd_status)
    return p


def main(argv: list[str] | None = None) -> dict:
    args = build_parser().parse_args(argv)
    return args.func(args)


if __name__ == "__main__":
    main()
