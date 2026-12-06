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


def _infer_lang_from_arg(tool: str, arg: str) -> str:
    low = arg.lower()
    if tool == "bash":
        return "text"
    for ext, lang in ((".java", "java"), (".hs", "haskell"), (".py", "python"),
                      (".sh", "bash"), (".diff", "diff"), (".patch", "diff"),
                      (".json", "json")):
        if ext in low:
            return lang
    return "text"


def _extract_tool_call_info(tc: dict) -> tuple[str, str, str]:
    """Return ``(call_id, tool_name, concise_arg)`` for a Muse tool call."""
    cid = str(tc.get("call_id") or tc.get("id") or "")
    name = str(tc.get("name") or tc.get("tool_name") or "tool")
    raw_args = tc.get("args") if "args" in tc else tc.get("arguments")
    arg = ""
    if isinstance(raw_args, str):
        try:
            parsed = json.loads(raw_args)
        except ValueError:
            parsed = None
        if isinstance(parsed, dict):
            for k in ("command", "path", "file_path", "Path", "CommandLine",
                      "pattern", "query", "url"):
                if k in parsed and parsed[k] is not None:
                    arg = str(parsed[k])
                    break
            if not arg:
                arg = ", ".join(
                    f"{k}={_clip(str(v), 80)}" for k, v in list(parsed.items())[:3]
                )
        else:
            arg = raw_args
    elif isinstance(raw_args, dict):
        for k in ("command", "path", "file_path", "Path", "CommandLine"):
            if k in raw_args and raw_args[k] is not None:
                arg = str(raw_args[k])
                break
        if not arg:
            arg = ", ".join(
                f"{k}={_clip(str(v), 80)}" for k, v in list(raw_args.items())[:3]
            )
    return cid, name, _clip(arg, 320)


def _extract_tool_result_info(res: dict) -> tuple[str, int, str]:
    """Return ``(call_id, exit_code, output_text)`` for a Muse tool result."""
    cid = str(res.get("tool_call_id") or res.get("call_id") or "")
    raw = str(res.get("text") or res.get("output") or "").strip()
    exit_code = 0
    out_text = raw
    if raw:
        try:
            parsed = json.loads(raw)
        except ValueError:
            parsed = None
        if isinstance(parsed, dict):
            if "exit_code" in parsed:
                try:
                    exit_code = int(parsed["exit_code"])
                except (TypeError, ValueError):
                    exit_code = 0
            elif str(parsed.get("status", "")).lower() in ("error", "failed"):
                exit_code = 1
            out = (parsed.get("output") or parsed.get("stdout")
                   or parsed.get("stderr") or parsed.get("error") or "")
            out_text = str(out) if out else raw
    return cid, exit_code, _clip(out_text, 2400)


def prettify_muse_session_jsonl(path: Path,
                                max_events: int = 120,
                                full: bool = False) -> dict:
    """Parse a Muse ``session.jsonl`` into both plain text and structured events."""
    blocks: list[str] = []
    events: list[dict] = []
    pending_calls: dict[str, dict] = {}
    # Note [B3 id-keyed pending queue]: ``pending_order`` used to be a list,
    # so every tool-result paid O(N) ``pop(0)`` (memmove), O(N) ``in``, and
    # O(N) ``remove``. It is now an insertion-ordered ``{id(ev): ev}`` map:
    # FIFO order is preserved by dict insertion order, the head pops in
    # O(1), and membership/removal are O(1) identity tests. Identity is
    # exact here because every ``target`` compared below is the same object
    # that was appended (``in`` on equal-but-distinct dicts could differ,
    # but that case cannot arise: targets come only from this map).
    pending_order: dict[int, dict] = {}
    model = ""
    turns = 0
    tool_calls_count = 0
    in_toks = 0
    out_toks = 0
    size_bytes = 0
    last_us: int | None = None
    first_us: int | None = None
    try:
        size_bytes = path.stat().st_size
    except OSError:
        pass

    def _delta_s(rec_at: object) -> float:
        nonlocal last_us, first_us
        try:
            us = int(rec_at)  # type: ignore[arg-type]
        except (TypeError, ValueError):
            return 0.0
        if us <= 0:
            return 0.0
        if first_us is None:
            first_us = us
        if last_us is None:
            last_us = us
            return 0.0
        dt = max(0.0, (us - last_us) / 1_000_000.0)
        last_us = us
        return round(dt, 1)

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
                        dt = _delta_s(obj.get("recorded_at"))
                        blocks.append(
                            f"[{ts}] === PROMPT ===\n{_clip(prompt, 900)}"
                        )
                        events.append({
                            "t": ts, "dt": dt, "k": "prompt",
                            "text": _clip(prompt, 3000),
                        })
                elif ek == "reasoning_summary_committed":
                    txt = str(ev.get("text") or "").strip()
                    if txt:
                        dt = _delta_s(obj.get("recorded_at"))
                        blocks.append(f"[{ts}] THINKING: {_clip(txt, 500)}")
                        events.append({
                            "t": ts, "dt": dt, "k": "thinking",
                            "text": _clip(txt, 1500),
                        })
                elif ek == "assistant_message_committed":
                    txt = str(ev.get("text") or "").strip()
                    phase = str(ev.get("phase") or "").strip()
                    tag = f"MUSE ({phase})" if phase else "MUSE"
                    if txt:
                        dt = _delta_s(obj.get("recorded_at"))
                        blocks.append(f"[{ts}] {tag}:\n{txt}")
                        events.append({
                            "t": ts, "dt": dt, "k": "assistant",
                            "ch": phase, "text": _clip(txt, 6000),
                        })
                elif ek == "assistant_tool_calls_committed":
                    tcs = ev.get("tool_calls")
                    if isinstance(tcs, list) and tcs:
                        dt = _delta_s(obj.get("recorded_at"))
                        lines = [f"[{ts}] TOOL CALLS ({len(tcs)}):"]
                        for idx, tc in enumerate(tcs):
                            if isinstance(tc, dict):
                                tool_calls_count += 1
                                lines.append(f"  -> {_format_tool_call(tc)}")
                                cid, tname, arg = _extract_tool_call_info(tc)
                                ev_obj = {
                                    "t": ts,
                                    "dt": dt if idx == 0 else 0.0,
                                    "k": "tool_pair",
                                    "tool": tname,
                                    "arg": arg,
                                    "exit": 0,
                                    "out": "(running / no output yet)",
                                    "lang": _infer_lang_from_arg(tname, arg),
                                }
                                events.append(ev_obj)
                                if cid:
                                    pending_calls[cid] = ev_obj
                                pending_order[id(ev_obj)] = ev_obj
                        blocks.append("\n".join(lines))
                elif ek == "tool_result_batch_committed":
                    results = ev.get("results")
                    if isinstance(results, list) and results:
                        dt = _delta_s(obj.get("recorded_at"))
                        lines = [f"[{ts}] TOOL RESULTS ({len(results)}):"]
                        for idx, res in enumerate(results):
                            if isinstance(res, dict):
                                lines.append(f"  <- {_format_tool_result(res)}")
                                cid, exit_code, out_text = _extract_tool_result_info(res)
                                target = pending_calls.pop(cid, None) if cid else None
                                if target is None and pending_order:
                                    target = pending_order.pop(next(iter(pending_order)))
                                elif target is not None and id(target) in pending_order:
                                    del pending_order[id(target)]
                                if target is not None:
                                    target["exit"] = exit_code
                                    target["out"] = out_text or "(empty output)"
                                    if idx == 0 and dt > 0.0:
                                        target["dt"] = round(float(target["dt"]) + dt, 1)
                        blocks.append("\n".join(lines))
                elif ek == "todo_snapshot_updated":
                    items = ev.get("items")
                    if isinstance(items, list) and items:
                        dt = _delta_s(obj.get("recorded_at"))
                        icon = {"completed": "[x]", "in_progress": "[~]",
                                "pending": "[ ]"}
                        sym_map = {"completed": "x", "in_progress": "~",
                                   "pending": " "}
                        lines = [f"[{ts}] TODOS:"]
                        ev_items = []
                        for it in items:
                            if isinstance(it, dict):
                                st_str = str(it.get("status", ""))
                                st = icon.get(st_str, "[ ]")
                                txt_it = str(it.get("text", ""))
                                lines.append(f"  {st} {txt_it}")
                                ev_items.append([sym_map.get(st_str, " "), txt_it])
                        blocks.append("\n".join(lines))
                        events.append({
                            "t": ts, "dt": dt, "k": "todos", "items": ev_items,
                        })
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
            "events": [],
            "size_bytes": size_bytes,
            "total_events": 0,
            "truncated": False,
            "turns": 0,
            "tool_calls": 0,
            "model": "",
            "input_tokens": 0,
            "output_tokens": 0,
        }

    # Append derived telemetry summary event when there are real events.
    # Note [B3 single telemetry fold]: the wall fallback, tool counts, and
    # slowest-event scan used to cost three extra full passes over
    # ``events``. One loop tallies tool pairs, failures, and the maximum
    # ``dt`` together; ``max`` keeps the first maximal element and so does
    # the strict ``>`` below, keeping the telemetry event byte-identical.
    if events:
        wall_s = (
            round(max(0.0, (last_us - first_us) / 1_000_000.0), 1)
            if (first_us is not None and last_us is not None)
            else round(sum(float(e.get("dt") or 0.0) for e in events), 1)
        )
        tool_count = 0
        failed_tools = 0
        slow_ev = events[0]
        slow_dt = float(slow_ev.get("dt") or 0.0)
        for e in events:
            if e.get("k") == "tool_pair":
                tool_count += 1
                if e.get("exit"):
                    failed_tools += 1
            dt = float(e.get("dt") or 0.0)
            if dt > slow_dt:
                slow_dt = dt
                slow_ev = e
        slow_lbl = str(slow_ev.get("tool") or slow_ev.get("k") or "")
        events.append({
            "t": events[-1]["t"],
            "dt": 0.0,
            "k": "telemetry",
            "kv": [
                ["Wall", f"{wall_s:.1f}s"],
                ["Turns", str(turns)],
                ["Tools", str(tool_count)],
                ["Failed", str(failed_tools)],
                ["Slowest", f"+{slow_dt:.1f}s {slow_lbl}".strip()],
            ],
        })

    total_events = len(events)
    truncated = False
    if not full and max_events > 0 and len(blocks) > max_events:
        if blocks and "=== PROMPT ===" in blocks[0]:
            shown_blocks = [
                blocks[0],
                f"... ({len(blocks) - max_events} earlier events omitted; "
                "click 'Show Full Log' to load all) ...",
            ] + blocks[-(max_events - 1):]
        else:
            shown_blocks = [
                f"... ({len(blocks) - max_events} earlier events omitted; "
                "click 'Show Full Log' to load all) ...",
            ] + blocks[-max_events:]
        truncated = True
    else:
        shown_blocks = blocks

    if not full and max_events > 0 and len(events) > max_events:
        if events and events[0].get("k") == "prompt":
            shown_events = [events[0]] + events[-(max_events - 1):]
        else:
            shown_events = events[-max_events:]
        truncated = True
    else:
        shown_events = events

    return {
        "ok": True,
        "log": "\n\n".join(shown_blocks) if shown_blocks else "(no conversation events recorded yet)",
        "events": shown_events,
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
        "agent_name": "Muse",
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
        "events": pretty.get("events", []),
        "log": pretty.get("log", ""),
    }
    if pretty.get("error"):
        payload["error"] = pretty["error"]
    return (200 if payload["ok"] else 500), payload
