#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Read-only Muse session-log discovery and prettifier for the Project Cockpit.

Maps a local `.worktrees/<name>` worker (e.g. from the ``RUNNING <prompt>``
tag in ``project-dashboard.html``) to its latest Muse ``session.jsonl`` in
``~/.local/share/muse/session-index.db`` and renders a compact, human-readable
transcript (timestamps, prompt, assistant commentary, reasoning summaries,
tool calls, truncated tool results, and todo snapshots).
"""

from __future__ import annotations

import datetime
import json
import os
import re
import sqlite3
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]
DEFAULT_MUSE_HOME = Path(
    os.environ.get("MUSE_HOME") or (Path.home() / ".local" / "share" / "muse")
)
_SAFE_WT_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$")


def validate_worktree_name(worktree: str) -> str | None:
    """Validate and return a safe `.worktrees/<name>` basename, or None."""
    if not isinstance(worktree, str):
        return None
    name = worktree.strip()
    if not name or "/" in name or "\\" in name or name in (".", ".."):
        return None
    if not _SAFE_WT_RE.match(name):
        return None
    return name


def find_muse_session(worktree: str,
                      repo: Path = REPO,
                      muse_home: Path | None = None) -> dict | None:
    """Look up the newest Muse session for `.worktrees/<worktree>` (read-only)."""
    wt_name = validate_worktree_name(worktree)
    if wt_name is None:
        return None
    mhome = muse_home or DEFAULT_MUSE_HOME
    db = mhome / "session-index.db"
    if not db.is_file():
        return None
    exact_ws = str((repo.resolve() / ".worktrees" / wt_name))
    suffix_pat = f"%/.worktrees/{wt_name}"
    con = None
    try:
        con = sqlite3.connect(f"file:{db}?mode=ro", uri=True, timeout=5.0)
        row = con.execute(
            "SELECT session_id, workspace_root, session_log_path, model_id, "
            "title, updated_at_us FROM sessions "
            "WHERE workspace_root = ? OR workspace_root LIKE ? "
            "ORDER BY (workspace_root = ?) DESC, updated_at_us DESC LIMIT 1",
            (exact_ws, suffix_pat, exact_ws),
        ).fetchone()
    except (sqlite3.Error, OSError):
        return None
    finally:
        if con is not None:
            try:
                con.close()
            except Exception:
                pass
    if not row:
        return None
    sid, ws, log_path, model_id, title, updated_at_us = row[:6]
    if not log_path:
        return None
    lp = Path(str(log_path))
    if not lp.is_file():
        return None
    return {
        "session_id": str(sid or ""),
        "workspace_root": str(ws or ""),
        "session_log_path": str(lp),
        "model_id": str(model_id or ""),
        "title": str(title or ""),
        "updated_at_us": updated_at_us,
    }


def _fmt_ts(recorded_at: object) -> str:
    """Format Muse microsecond epoch timestamp as local ``HH:MM:SS``."""
    try:
        us = int(recorded_at)  # type: ignore[arg-type]
        if us <= 0:
            return "--:--:--"
        dt = datetime.datetime.fromtimestamp(us / 1_000_000.0).astimezone()
        return dt.strftime("%H:%M:%S")
    except (TypeError, ValueError, OSError, OverflowError):
        return "--:--:--"


def _clip(text: str, limit: int) -> str:
    s = text.strip()
    if len(s) <= limit:
        return s
    return s[:limit].rstrip() + f" ... (+{len(s) - limit} chars)"


def _format_tool_call(tc: dict) -> str:
    name = str(tc.get("name") or tc.get("tool_name") or "tool")
    raw_args = tc.get("args") if "args" in tc else tc.get("arguments")
    arg_summary = ""
    if isinstance(raw_args, str):
        try:
            parsed = json.loads(raw_args)
        except ValueError:
            parsed = None
        if isinstance(parsed, dict):
            parts = []
            for k in ("command", "path", "file_path", "pattern", "query",
                      "description", "url"):
                if k in parsed and parsed[k] is not None:
                    parts.append(f"{k}={_clip(str(parsed[k]), 120)!r}")
            if not parts:
                for k, v in list(parsed.items())[:3]:
                    parts.append(f"{k}={_clip(str(v), 80)!r}")
            arg_summary = ", ".join(parts)
        else:
            arg_summary = _clip(raw_args, 140)
    elif isinstance(raw_args, dict):
        arg_summary = ", ".join(
            f"{k}={_clip(str(v), 80)!r}" for k, v in list(raw_args.items())[:3]
        )
    return f"{name}({arg_summary})"


def _format_tool_result(res: dict) -> str:
    raw = str(res.get("text") or res.get("output") or "").strip()
    if not raw:
        return "(empty result)"
    try:
        parsed = json.loads(raw)
    except ValueError:
        parsed = None
    if isinstance(parsed, dict):
        bits = []
        if "exit_code" in parsed:
            bits.append(f"exit={parsed['exit_code']}")
        elif "status" in parsed:
            bits.append(f"status={parsed['status']}")
        if parsed.get("command"):
            bits.append(f"cmd={_clip(str(parsed['command']), 90)!r}")
        out = (parsed.get("output") or parsed.get("stdout")
               or parsed.get("stderr") or parsed.get("error") or "")
        head = " ".join(bits)
        if out:
            out_s = _clip(str(out), 420)
            return f"{head}\n    {out_s.replace(chr(10), chr(10) + '    ')}" if head else out_s
        if head:
            return head
    return _clip(raw, 420)


def prettify_muse_session_jsonl(path: Path,
                                max_events: int = 120,
                                full: bool = False) -> dict:
    """Parse a Muse ``session.jsonl`` file into a prettified text transcript."""
    blocks: list[str] = []
    model = ""
    turns = 0
    tool_calls_count = 0
    in_toks = 0
    out_toks = 0
    size_bytes = 0
    try:
        size_bytes = path.stat().st_size
    except OSError:
        pass
    try:
        with path.open("r", encoding="utf-8", errors="replace") as fh:
            for raw_ln in fh:
                ln = raw_ln.strip()
                if not ln:
                    continue
                try:
                    obj = json.loads(ln)
                except ValueError:
                    continue
                if not isinstance(obj, dict):
                    continue
                if obj.get("payload_type") != "runtime.session":
                    continue
                pl = obj.get("payload")
                if not isinstance(pl, dict):
                    continue
                ev = pl.get("event")
                if not isinstance(ev, dict):
                    continue
                ek = ev.get("kind")
                ts = _fmt_ts(obj.get("recorded_at"))

                if pl.get("kind") == "run" and ek == "started":
                    prompt = str(ev.get("prompt") or "").strip()
                    if prompt:
                        blocks.append(
                            f"[{ts}] === PROMPT ===\n{_clip(prompt, 900)}"
                        )
                elif ek == "reasoning_summary_committed":
                    txt = str(ev.get("text") or "").strip()
                    if txt:
                        blocks.append(f"[{ts}] THINKING: {_clip(txt, 500)}")
                elif ek == "assistant_message_committed":
                    txt = str(ev.get("text") or "").strip()
                    phase = str(ev.get("phase") or "").strip()
                    tag = f"ASSISTANT ({phase})" if phase else "ASSISTANT"
                    if txt:
                        blocks.append(f"[{ts}] {tag}:\n{txt}")
                elif ek == "assistant_tool_calls_committed":
                    tcs = ev.get("tool_calls")
                    if isinstance(tcs, list) and tcs:
                        lines = [f"[{ts}] TOOL CALLS ({len(tcs)}):"]
                        for tc in tcs:
                            if isinstance(tc, dict):
                                tool_calls_count += 1
                                lines.append(f"  -> {_format_tool_call(tc)}")
                        blocks.append("\n".join(lines))
                elif ek == "tool_result_batch_committed":
                    results = ev.get("results")
                    if isinstance(results, list) and results:
                        lines = [f"[{ts}] TOOL RESULTS ({len(results)}):"]
                        for res in results:
                            if isinstance(res, dict):
                                lines.append(f"  <- {_format_tool_result(res)}")
                        blocks.append("\n".join(lines))
                elif ek == "todo_snapshot_updated":
                    items = ev.get("items")
                    if isinstance(items, list) and items:
                        icon = {"completed": "[x]", "in_progress": "[~]",
                                "pending": "[ ]"}
                        lines = [f"[{ts}] TODOS:"]
                        for it in items:
                            if isinstance(it, dict):
                                st = icon.get(str(it.get("status", "")), "[ ]")
                                lines.append(f"  {st} {it.get('text', '')}")
                        blocks.append("\n".join(lines))
                elif ek == "model_completed":
                    turns += 1
                    if ev.get("model"):
                        model = str(ev["model"])
                    usage = ev.get("usage")
                    if isinstance(usage, dict):
                        try:
                            in_toks += int(usage.get("input_tokens") or 0)
                            out_toks += int(usage.get("output_tokens") or 0)
                        except (TypeError, ValueError):
                            pass
    except OSError as exc:
        return {
            "ok": False,
            "error": f"cannot read session log: {exc}",
            "log": "",
            "size_bytes": size_bytes,
            "total_events": 0,
            "truncated": False,
            "turns": 0,
            "tool_calls": 0,
            "model": "",
            "input_tokens": 0,
            "output_tokens": 0,
        }

    total_events = len(blocks)
    truncated = False
    if not full and max_events > 0 and total_events > max_events:
        # Keep the opening PROMPT block (if present) + the newest tail events.
        if blocks and "=== PROMPT ===" in blocks[0]:
            shown = [
                blocks[0],
                f"... ({total_events - max_events} earlier events omitted; "
                "click 'Show Full Log' to load all) ...",
            ] + blocks[-(max_events - 1):]
        else:
            shown = [
                f"... ({total_events - max_events} earlier events omitted; "
                "click 'Show Full Log' to load all) ...",
            ] + blocks[-max_events:]
        truncated = True
    else:
        shown = blocks

    return {
        "ok": True,
        "log": "\n\n".join(shown) if shown else "(no conversation events recorded yet)",
        "size_bytes": size_bytes,
        "total_events": total_events,
        "truncated": truncated,
        "turns": turns,
        "tool_calls": tool_calls_count,
        "model": model,
        "input_tokens": in_toks,
        "output_tokens": out_toks,
    }


def muse_session_log_response(worktree: str,
                              task: str = "",
                              repo: Path = REPO,
                              full: bool = False,
                              max_events: int = 120,
                              muse_home: Path | None = None) -> tuple[int, dict]:
    """Build ``(http_status, json_payload)`` for ``GET /api/muse/session-log``."""
    wt_name = validate_worktree_name(worktree)
    if wt_name is None:
        return 400, {
            "ok": False,
            "error": "invalid worktree name",
            "worktree": str(worktree or ""),
        }
    sess = find_muse_session(wt_name, repo=repo, muse_home=muse_home)
    if sess is None:
        return 404, {
            "ok": False,
            "error": f"no Muse session log found for worktree {wt_name!r}",
            "worktree": wt_name,
            "task": str(task or ""),
        }
    pretty = prettify_muse_session_jsonl(
        Path(sess["session_log_path"]), max_events=max_events, full=full
    )
    payload = {
        "ok": bool(pretty.get("ok")),
        "worktree": wt_name,
        "task": str(task or ""),
        "session_id": sess["session_id"],
        "model": pretty.get("model") or sess.get("model_id") or "",
        "log_path": sess["session_log_path"],
        "size_bytes": pretty.get("size_bytes", 0),
        "total_events": pretty.get("total_events", 0),
        "truncated": bool(pretty.get("truncated")),
        "turns": pretty.get("turns", 0),
        "tool_calls": pretty.get("tool_calls", 0),
        "input_tokens": pretty.get("input_tokens", 0),
        "output_tokens": pretty.get("output_tokens", 0),
        "log": pretty.get("log", ""),
    }
    if pretty.get("error"):
        payload["error"] = pretty["error"]
    return (200 if payload["ok"] else 500), payload
