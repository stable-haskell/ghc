#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Zero-dependency stdlib MCP JSON-RPC 2.0 server for BUILDQUEUE.md + TODO.md.

Exposes 5 build-queue tools (``BUILDQUEUE.md`` via ``buildqueue.py``) and 6
unified-``TODO.md`` tools (top-level ``- [ ]`` tracks plus indented ``  - [ ]``
sub-checkbox steps with inline ``[id:...] [milestone:...] [P0..P2]
[class:L|M|H|X] [est:Nm] [deps:...] [state:...]`` tags).

Two integration points (no glue changes needed):

1. :func:`handle_jsonrpc` — pure function ``(request_dict, repo_root=REPO)``
   mountable directly at ``POST /mcp`` in ``cockpit_server.py``.
2. ``main()`` — stdio loop (newline-delimited JSON-RPC over stdin/stdout) so
   Hydrogen, Muse, or ``agy mcp add`` can connect directly.

Stdlib only.
"""

from __future__ import annotations

import json
import os
import re
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import buildqueue
from buildqueue import QueueError

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
DEFAULT_REMOTES = os.path.join(REPO, "docs", "reports", "project-live-remotes.json")

MCP_VERSION = "2024-11-05"
SERVER_NAME = "jvm-ghc-controller"
SERVER_VERSION = "1.0.0"

TOP_ITEM_RE = re.compile(r"^- \[( |x)\]\s+(.*)$")
STEP_ITEM_RE = re.compile(r"^(\s+)- \[( |x)\]\s+(.*)$")
HEADING_RE = re.compile(r"^(#{1,6})\s+(.*?)\s*$")
BOLD_RE = re.compile(r"\*\*(.+?)\*\*")
MILESTONE_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{0,63}$")
EST_RE = re.compile(r"^(\d+)m$")
TODO_ID_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{0,63}$")

# Note [Batch 139 single-pass hot paths]: patterns evaluated per TODO
# title (``_norm_title_for_match`` runs once per item per ``_find_item``
# scan) and per mutation line are precompiled once so repeated lookups
# never recompile. All substitutions are byte-identical to the previous
# inline ``re`` string forms.
_MD_LINK_RE = re.compile(r"\[([^\]]+)\]\([^)]+\)")
_WS_RUN_RE = re.compile(r"\s+")
_MILESTONE_TAG_RE = re.compile(r"\[milestone:[^\]]*\]")
_DEPS_TAG_RE = re.compile(r"\[deps:[^\]]*\]")
_EMPTY_TICKS_RE = re.compile(r"`\s*`")
_WS2_RE = re.compile(r"\s{2,}")
_TODO_BOX_RE = re.compile(r"^(\s*)- \[( |x)\](.*)$")
RESOURCE_CLASSES = ("L", "M", "H", "X")

TAG_RE = buildqueue.TAG_RE
PRIORITIES = buildqueue.PRIORITIES


class TodoError(ValueError):
    """Fail-closed TODO validation error; files are left unmodified."""


def _todo_paths(repo_root: str) -> tuple[str, str, str, str]:
    queue = os.path.join(repo_root, "BUILDQUEUE.md")
    todo = os.path.join(repo_root, "TODO.md")
    runtime = os.environ.get(
        "JVM_GHC_BUILDQUEUE_RUNTIME", buildqueue.DEFAULT_RUNTIME
    )
    remotes = os.path.join(repo_root, "docs", "reports", "project-live-remotes.json")
    return queue, todo, runtime, remotes


# ---------------------------------------------------------------------------
# TODO.md parsing
# ---------------------------------------------------------------------------

def _parse_todo_tags(text: str) -> tuple[dict, list[str]]:
    tags: dict = {}
    errors: list[str] = []
    for m in TAG_RE.finditer(text):
        key, val = m.group(1), m.group(2)
        if val is None:
            if key in PRIORITIES:
                if "priority" in tags:
                    errors.append(f"duplicate priority tag [{key}]")
                tags["priority"] = key
            continue  # ignore other bare [...] (links use (...), not [...])
        if key in tags:
            errors.append(f"duplicate tag [{key}:...]")
        tags[key] = val
    return tags, errors


def _todo_item_from_match(
    done: bool, rest: str, lineno: int, section: str, indent: str
) -> dict:
    tags, tag_errors = _parse_todo_tags(rest)
    title_m = BOLD_RE.search(rest)
    title = title_m.group(1).strip() if title_m else rest.strip()
    deps_raw = tags.get("deps", "")
    deps = [d.strip() for d in str(deps_raw).split(",") if d.strip()]
    est_min: int | None = None
    if isinstance(tags.get("est"), str) and tags["est"]:
        em = EST_RE.match(tags["est"])
        est_min = int(em.group(1)) if em else None
    return {
        "title": title,
        "raw": rest.strip(),
        "done": done,
        "id": tags.get("id"),
        "milestone": tags.get("milestone"),
        "priority": tags.get("priority"),
        "resource_class": tags.get("class"),
        "est_min": est_min,
        "deps": deps,
        "state": tags.get("state"),
        "section": section,
        "lineno": lineno,
        "indent": indent,
        "tag_errors": tag_errors,
    }


def parse_todo_file(path: str) -> dict:
    """Parse TODO.md into top-level items with nested sub-checkbox steps."""
    with open(path, "r", encoding="utf-8") as fh:
        lines = fh.readlines()
    items: list[dict] = []
    section = ""
    current: dict | None = None
    for i, line in enumerate(lines):
        hm = HEADING_RE.match(line.strip())
        if hm and hm.group(1) == "##":
            section = hm.group(2).strip()
            current = None
            continue
        m = TOP_ITEM_RE.match(line.rstrip("\n"))
        if m:
            current = _todo_item_from_match(m.group(1) == "x", m.group(2), i + 1, section, "")
            current["steps"] = []
            items.append(current)
            continue
        s = STEP_ITEM_RE.match(line.rstrip("\n"))
        if s and current is not None:
            step = _todo_item_from_match(
                s.group(2) == "x", s.group(3), i + 1, section, s.group(1)
            )
            current["steps"].append(step)
    for item in items:
        steps = item["steps"]
        if steps:
            item["completion_pct"] = round(
                100.0 * sum(1 for st in steps if st["done"]) / len(steps), 1
            )
        else:
            item["completion_pct"] = 100.0 if item["done"] else 0.0
    milestones = sorted({it["milestone"] for it in items if it.get("milestone")})
    return {
        "path": path,
        "lines": lines,
        "items": items,
        "milestones": milestones,
    }


def todo_list(
    todo_path: str, milestone: str | None = None, include_done: bool = False
) -> dict:
    parsed = parse_todo_file(todo_path)
    items = parsed["items"]
    for it in items:
        if it["tag_errors"]:
            raise TodoError(
                f"line {it['lineno']}: {'; '.join(it['tag_errors'])}"
            )
        for st in it["steps"]:
            if st["tag_errors"]:
                raise TodoError(
                    f"line {st['lineno']}: {'; '.join(st['tag_errors'])}"
                )
    if milestone is not None:
        items = [it for it in items if it.get("milestone") == milestone]
    if not include_done:
        items = [it for it in items if not it["done"]]
    return {
        "items": items,
        "milestones": parsed["milestones"],
        "count": len(items),
    }


def _norm_title_for_match(s: str) -> str:
    t = _MD_LINK_RE.sub(r"\1", str(s or "")).strip()
    if t.endswith("..."):
        t = t[:-3].rstrip()
    elif t.endswith("\u2026"):
        t = t[:-1].rstrip()
    t = t.replace("*", "").replace("`", "")
    t = _WS_RUN_RE.sub(" ", t).strip()
    return t.lower()


def _find_item(items: list[dict], title_or_id: str) -> dict:
    for it in items:
        if it.get("id") == title_or_id or it["title"] == title_or_id:
            return it
    lowered = _norm_title_for_match(title_or_id)
    if not lowered:
        raise TodoError(f"no TODO item matching [{title_or_id}]")
    partial = [it for it in items if lowered in _norm_title_for_match(it["title"])]
    if len(partial) == 1:
        return partial[0]
    if not partial:
        raise TodoError(f"no TODO item matching [{title_or_id}]")
    raise TodoError(f"ambiguous TODO reference [{title_or_id}] ({len(partial)} matches)")


def _find_step(item: dict, step_title_or_id: str) -> dict | None:
    for st in item["steps"]:
        if st.get("id") == step_title_or_id or st["title"] == step_title_or_id:
            return st
    lowered = step_title_or_id.lower()
    partial = [st for st in item["steps"] if lowered in st["title"].lower()]
    if len(partial) == 1:
        return partial[0]
    return None


def _ids_and_graph(items: list[dict]) -> tuple[set[str], dict[str, list[str]]]:
    """Single-pass id set + dependency graph over items and steps.

    Note [Batch 139 single-pass id/graph]: the add/step/deps mutations
    previously walked the item tree once for ``_all_ids`` (up to twice)
    and again for ``_dep_graph``; this one pass derives both with
    identical contents.
    """
    ids: set[str] = set()
    graph: dict[str, list[str]] = {}
    for it in items:
        if it.get("id"):
            ids.add(it["id"])
            graph[it["id"]] = [d for d in it["deps"] if d]
        for st in it["steps"]:
            if st.get("id"):
                ids.add(st["id"])
                graph[st["id"]] = [d for d in st["deps"] if d]
    return ids, graph


def _all_ids(items: list[dict]) -> set[str]:
    ids, _ = _ids_and_graph(items)
    return ids


def _dep_graph(items: list[dict]) -> dict[str, list[str]]:
    _, graph = _ids_and_graph(items)
    return graph


def _check_no_cycle(graph: dict[str, list[str]]) -> None:
    visiting: set[str] = set()
    visited: set[str] = set()

    def _visit(node: str, chain: list[str]) -> None:
        if node in visited:
            return
        if node in visiting:
            raise TodoError(
                "dependency cycle refused: " + " -> ".join([*chain, node])
            )
        visiting.add(node)
        for dep in graph.get(node, []):
            if dep in graph:
                _visit(dep, [*chain, node])
        visiting.discard(node)
        visited.add(node)

    for node in graph:
        _visit(node, [])


def _mutate_todo(path: str, mutate) -> None:
    fd, lines = buildqueue._lock_and_read(path)
    try:
        new_lines = mutate(lines)
        buildqueue._atomic_replace_locked(fd, path, new_lines)
    except Exception:
        try:
            import fcntl

            fcntl.flock(fd, fcntl.LOCK_UN)
            os.close(fd)
        except OSError:
            pass
        raise


def _format_tags(
    item_id=None, milestone=None, priority=None, resource_class=None,
    est_min=None, deps=None, state=None,
) -> str:
    parts: list[str] = []
    if item_id:
        parts.append(f"[id:{item_id}]")
    if milestone:
        parts.append(f"[milestone:{milestone}]")
    if priority:
        parts.append(f"[{priority}]")
    if resource_class:
        parts.append(f"[class:{resource_class}]")
    if est_min is not None:
        parts.append(f"[est:{est_min}m]")
    if deps:
        parts.append(f"[deps:{','.join(deps)}]")
    if state:
        parts.append(f"[state:{state}]")
    return (" `" + " ".join(parts) + "`") if parts else ""


def _next_todo_id(items: list[dict], prefix: str = "todo") -> str:
    existing = _all_ids(items)
    n = 1
    while f"{prefix}-{n:03d}" in existing:
        n += 1
    return f"{prefix}-{n:03d}"


def todo_set_milestone(
    todo_path: str, title_or_id: str, milestone: str | None
) -> dict:
    parsed = parse_todo_file(todo_path)
    item = _find_item(parsed["items"], title_or_id)
    lineno = item["lineno"]
    if milestone is None or str(milestone).strip() == "" or milestone == "undecided":
        new_milestone = None
    else:
        new_milestone = str(milestone).strip()
        if not MILESTONE_RE.match(new_milestone):
            raise TodoError(f"invalid milestone slug [{milestone}]")

    def _mut(lines: list[str]) -> list[str]:
        line = lines[lineno - 1].rstrip("\n")
        line = _MILESTONE_TAG_RE.sub("", line).rstrip()
        line = _EMPTY_TICKS_RE.sub("", line).rstrip()
        line = _WS2_RE.sub(" ", line).rstrip()
        if new_milestone:
            bm = BOLD_RE.search(line)
            insert = f" [milestone:{new_milestone}]"
            if bm and line.endswith("`"):
                line = line[:-1] + insert + "`"
            elif bm:
                line = line[: bm.end()] + " `" + insert.strip() + "`" + line[bm.end():]
            else:
                line = line + " `" + insert.strip() + "`"
        out = list(lines)
        out[lineno - 1] = line + "\n" if lines[lineno - 1].endswith("\n") else line
        return out

    _mutate_todo(todo_path, _mut)
    return {"id": item.get("id"), "title": item["title"], "milestone": new_milestone}


def todo_add_item(
    todo_path: str, section: str, title: str, milestone: str | None = None,
    priority: str | None = None, item_id: str | None = None,
    deps: list[str] | None = None,
) -> dict:
    if not title or not title.strip():
        raise TodoError("invalid/empty title")
    if not section or not section.strip():
        raise TodoError("invalid/empty section")
    if milestone is not None and not MILESTONE_RE.match(milestone):
        raise TodoError(f"invalid milestone slug [{milestone}]")
    if priority is not None and priority not in PRIORITIES:
        raise TodoError(f"invalid priority [{priority}] (want P0/P1/P2)")
    parsed = parse_todo_file(todo_path)
    if item_id is None:
        item_id = _next_todo_id(parsed["items"])
    elif not TODO_ID_RE.match(item_id):
        raise TodoError(f"invalid item id [{item_id}]")
    known, graph = _ids_and_graph(parsed["items"])
    if item_id in known:
        raise TodoError(f"duplicate id [{item_id}]")
    for d in deps or []:
        if d not in known:
            raise TodoError(f"unknown dep [{d}]")
    graph[item_id] = list(deps or [])
    _check_no_cycle(graph)
    line = f"- [ ] **{title.strip()}**" + _format_tags(
        item_id=item_id, milestone=milestone, priority=priority, deps=deps or None
    ) + "\n"

    def _mut(lines: list[str]) -> list[str]:
        bounds = buildqueue._section_bounds(lines, section)
        if bounds is None:
            lines = list(lines)
            if lines and not lines[-1].endswith("\n"):
                lines[-1] += "\n"
            if lines and lines[-1].strip():
                lines.append("\n")
            lines.append(f"## {section}\n\n")
            lines.append(line)
            return lines
        insert_at = bounds[1]
        for i in range(bounds[0], bounds[1]):
            if TOP_ITEM_RE.match(lines[i].rstrip("\n")):
                insert_at = i + 1
        out = lines[:insert_at] + [line] + lines[insert_at:]
        return out

    _mutate_todo(todo_path, _mut)
    return {"id": item_id, "title": title.strip(), "section": section}


def todo_add_step(
    todo_path: str, parent_title_or_id: str, step_title: str,
    step_id: str | None = None, resource_class: str = "M",
    est_min: int = 30, deps: list[str] | None = None,
) -> dict:
    if not step_title or not step_title.strip():
        raise TodoError("invalid/empty step title")
    if resource_class not in RESOURCE_CLASSES:
        raise TodoError(f"invalid resource class [{resource_class}] (want L/M/H/X)")
    if est_min is not None and (not isinstance(est_min, int) or est_min < 0):
        raise TodoError(f"invalid est_min [{est_min}]")
    parsed = parse_todo_file(todo_path)
    parent = _find_item(parsed["items"], parent_title_or_id)
    if step_id is None:
        step_id = _next_todo_id(parsed["items"], prefix="step")
    elif not TODO_ID_RE.match(step_id):
        raise TodoError(f"invalid step id [{step_id}]")
    known, graph = _ids_and_graph(parsed["items"])
    if step_id in known:
        raise TodoError(f"duplicate id [{step_id}]")
    for d in deps or []:
        if d not in known:
            raise TodoError(f"unknown dep [{d}]")
    graph[step_id] = list(deps or [])
    _check_no_cycle(graph)
    line = f"  - [ ] **{step_title.strip()}**" + _format_tags(
        item_id=step_id, resource_class=resource_class,
        est_min=est_min, deps=deps or None,
    ) + "\n"

    def _mut(lines: list[str]) -> list[str]:
        parent_idx = parent["lineno"] - 1
        insert_at = parent_idx + 1
        j = parent_idx + 1
        while j < len(lines):
            if TOP_ITEM_RE.match(lines[j].rstrip("\n")) or (
                HEADING_RE.match(lines[j].strip())
            ):
                break
            if STEP_ITEM_RE.match(lines[j].rstrip("\n")):
                insert_at = j + 1
            j += 1
        return lines[:insert_at] + [line] + lines[insert_at:]

    _mutate_todo(todo_path, _mut)
    return {"id": step_id, "title": step_title.strip(), "parent": parent.get("id") or parent["title"]}


def todo_check_step(
    todo_path: str, parent_title_or_id: str, step_title_or_id: str,
    done: bool = True,
) -> dict:
    parsed = parse_todo_file(todo_path)
    parent = _find_item(parsed["items"], parent_title_or_id)
    step = _find_step(parent, step_title_or_id)
    target = step or _find_item(parsed["items"], step_title_or_id)
    lineno = target["lineno"]

    def _mut(lines: list[str]) -> list[str]:
        line = lines[lineno - 1]
        new_box = "x" if done else " "
        m = _TODO_BOX_RE.match(line.rstrip("\n"))
        if not m:
            raise TodoError(f"line {lineno} is not a checkbox line")
        newline = f"{m.group(1)}- [{new_box}]{m.group(3)}"
        out = list(lines)
        out[lineno - 1] = newline + ("\n" if lines[lineno - 1].endswith("\n") else "")
        return out

    _mutate_todo(todo_path, _mut)
    return {"id": target.get("id"), "title": target["title"], "done": done}


def todo_set_deps(todo_path: str, item_or_step_id: str, deps: list[str]) -> dict:
    parsed = parse_todo_file(todo_path)
    known, graph = _ids_and_graph(parsed["items"])
    if item_or_step_id not in known:
        raise TodoError(f"unknown id [{item_or_step_id}]")
    for d in deps:
        if d not in known:
            raise TodoError(f"unknown dep [{d}]")
    graph[item_or_step_id] = list(deps)
    _check_no_cycle(graph)
    target_lineno = None
    for it in parsed["items"]:
        if it.get("id") == item_or_step_id:
            target_lineno = it["lineno"]
        for st in it["steps"]:
            if st.get("id") == item_or_step_id:
                target_lineno = st["lineno"]
    assert target_lineno is not None

    def _mut(lines: list[str]) -> list[str]:
        line = lines[target_lineno - 1].rstrip("\n")
        line = _DEPS_TAG_RE.sub("", line).rstrip()
        line = _EMPTY_TICKS_RE.sub("", line).rstrip()
        if deps:
            insert = f"[deps:{','.join(deps)}]"
            if line.endswith("`"):
                line = line[:-1] + f" {insert}`"
            else:
                line = line + f" `{insert}`"
        line = re.sub(r"\s{2,}", " ", line).rstrip()
        out = list(lines)
        out[target_lineno - 1] = line + ("\n" if lines[target_lineno - 1].endswith("\n") else "")
        return out

    _mutate_todo(todo_path, _mut)
    return {"id": item_or_step_id, "deps": list(deps)}


# ---------------------------------------------------------------------------
# MCP tool implementations (build queue side)
# ---------------------------------------------------------------------------

def tool_buildqueue_list(repo_root: str, _args: dict) -> dict:
    queue, _todo, runtime, _remotes = _todo_paths(repo_root)
    return buildqueue.list_state(queue, runtime)


def tool_buildqueue_enqueue(repo_root: str, args: dict) -> dict:
    queue, _todo, runtime, _remotes = _todo_paths(repo_root)
    title = args.get("title", "")
    cmd = args.get("cmd")
    preset = args.get("preset")
    if (not cmd) and (not preset):
        raise TodoError("either cmd or preset is required")
    timeout = args.get("timeout_s", 3600)
    try:
        timeout_s = int(timeout)
    except (TypeError, ValueError):
        raise TodoError(f"invalid timeout_s [{timeout}]")
    return buildqueue.enqueue(
        title, cmd=cmd or None, preset=preset or None,
        priority=args.get("priority", "P1"), host=args.get("host", "any"),
        timeout_s=timeout_s, queue_path=queue, runtime_path=runtime,
    )


def tool_buildqueue_cancel(repo_root: str, args: dict) -> dict:
    queue, _todo, runtime, _remotes = _todo_paths(repo_root)
    job_id = args.get("job_id", "")
    if not job_id:
        raise TodoError("job_id is required")
    return buildqueue.cancel(job_id, queue, runtime)


def tool_buildqueue_hosts(repo_root: str, _args: dict) -> dict:
    _queue, _todo, _runtime, remotes_path = _todo_paths(repo_root)
    try:
        with open(remotes_path, "r", encoding="utf-8") as fh:
            data = json.load(fh)
        hosts = data.get("hosts", []) if isinstance(data, dict) else []
        return {"hosts": hosts, "probed": data.get("probed", True) if isinstance(data, dict) else False}
    except (FileNotFoundError, json.JSONDecodeError, OSError) as exc:
        return {"hosts": [], "probed": False, "error": str(exc)}


def tool_buildqueue_auto_refill(repo_root: str, args: dict) -> dict:
    queue, _todo, runtime, remotes_path = _todo_paths(repo_root)
    dry_run = bool(args.get("dry_run", True))
    return buildqueue.auto_refill(
        remotes_path, queue, runtime, repo_root, dry_run=dry_run
    )


def tool_todo_list(repo_root: str, args: dict) -> dict:
    _queue, todo, _runtime, _remotes = _todo_paths(repo_root)
    return todo_list(todo, args.get("milestone"), bool(args.get("include_done", False)))


def tool_todo_set_milestone(repo_root: str, args: dict) -> dict:
    _queue, todo, _runtime, _remotes = _todo_paths(repo_root)
    ref = args.get("title_or_id", "")
    if not ref:
        raise TodoError("title_or_id is required")
    return todo_set_milestone(todo, ref, args.get("milestone"))


def tool_todo_add_item(repo_root: str, args: dict) -> dict:
    _queue, todo, _runtime, _remotes = _todo_paths(repo_root)
    section = args.get("section", "")
    title = args.get("title", "")
    if not section or not title:
        raise TodoError("section and title are required")
    return todo_add_item(
        todo, section, title, args.get("milestone"), args.get("priority"),
        args.get("item_id"), args.get("deps"),
    )


def tool_todo_add_step(repo_root: str, args: dict) -> dict:
    _queue, todo, _runtime, _remotes = _todo_paths(repo_root)
    parent = args.get("parent_title_or_id", "")
    title = args.get("step_title", "")
    if not parent or not title:
        raise TodoError("parent_title_or_id and step_title are required")
    return todo_add_step(
        todo, parent, title, args.get("step_id"),
        args.get("resource_class", "M"), int(args.get("est_min", 30)),
        args.get("deps"),
    )


def tool_todo_check_step(repo_root: str, args: dict) -> dict:
    _queue, todo, _runtime, _remotes = _todo_paths(repo_root)
    parent = args.get("parent_title_or_id", "")
    step = args.get("step_title_or_id", "")
    if not parent or not step:
        raise TodoError("parent_title_or_id and step_title_or_id are required")
    return todo_check_step(todo, parent, step, bool(args.get("done", True)))


def tool_todo_set_deps(repo_root: str, args: dict) -> dict:
    _queue, todo, _runtime, _remotes = _todo_paths(repo_root)
    ref = args.get("item_or_step_id", "")
    if not ref:
        raise TodoError("item_or_step_id is required")
    deps = args.get("deps", [])
    if not isinstance(deps, list):
        raise TodoError("deps must be a list of ids")
    return todo_set_deps(todo, ref, [str(d) for d in deps])


TOOL_DEFS = [
    {
        "name": "buildqueue_list",
        "description": "List BUILDQUEUE.md state: queued, running, completed, standing_rules.",
        "inputSchema": {"type": "object", "properties": {}, "additionalProperties": False},
        "handler": tool_buildqueue_list,
    },
    {
        "name": "buildqueue_enqueue",
        "description": "Validate and append a job to BUILDQUEUE.md ## Queued.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "title": {"type": "string"},
                "cmd": {"type": "string"},
                "preset": {"type": "string"},
                "priority": {"type": "string", "enum": ["P0", "P1", "P2"]},
                "host": {"type": "string"},
                "timeout_s": {"type": "integer", "minimum": 1},
            },
            "required": ["title"],
            "additionalProperties": False,
        },
        "handler": tool_buildqueue_enqueue,
    },
    {
        "name": "buildqueue_cancel",
        "description": "Remove a queued job from BUILDQUEUE.md.",
        "inputSchema": {
            "type": "object",
            "properties": {"job_id": {"type": "string"}},
            "required": ["job_id"],
            "additionalProperties": False,
        },
        "handler": tool_buildqueue_cancel,
    },
    {
        "name": "buildqueue_hosts",
        "description": "Return live/cached builder host states from project-live-remotes.json.",
        "inputSchema": {"type": "object", "properties": {}, "additionalProperties": False},
        "handler": tool_buildqueue_hosts,
    },
    {
        "name": "buildqueue_auto_refill",
        "description": "Evaluate the standing refill policy against idle hosts.",
        "inputSchema": {
            "type": "object",
            "properties": {"dry_run": {"type": "boolean"}},
            "additionalProperties": False,
        },
        "handler": tool_buildqueue_auto_refill,
    },
    {
        "name": "todo_list",
        "description": "Parse TODO.md tracks, sub-steps, completion %% and milestones.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "milestone": {"type": "string"},
                "include_done": {"type": "boolean"},
            },
            "additionalProperties": False,
        },
        "handler": tool_todo_list,
    },
    {
        "name": "todo_set_milestone",
        "description": "Set, update, or clear [milestone:...] on a TODO item (empty/undecided clears).",
        "inputSchema": {
            "type": "object",
            "properties": {
                "title_or_id": {"type": "string"},
                "milestone": {"type": "string"},
            },
            "required": ["title_or_id"],
            "additionalProperties": False,
        },
        "handler": tool_todo_set_milestone,
    },
    {
        "name": "todo_add_item",
        "description": "Append a top-level - [ ] item under ## <section> in TODO.md.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "section": {"type": "string"},
                "title": {"type": "string"},
                "milestone": {"type": "string"},
                "priority": {"type": "string", "enum": ["P0", "P1", "P2"]},
                "item_id": {"type": "string"},
                "deps": {"type": "array", "items": {"type": "string"}},
            },
            "required": ["section", "title"],
            "additionalProperties": False,
        },
        "handler": tool_todo_add_item,
    },
    {
        "name": "todo_add_step",
        "description": "Append an indented sub-checkbox step under a TODO item.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "parent_title_or_id": {"type": "string"},
                "step_title": {"type": "string"},
                "step_id": {"type": "string"},
                "resource_class": {"type": "string", "enum": ["L", "M", "H", "X"]},
                "est_min": {"type": "integer", "minimum": 0},
                "deps": {"type": "array", "items": {"type": "string"}},
            },
            "required": ["parent_title_or_id", "step_title"],
            "additionalProperties": False,
        },
        "handler": tool_todo_add_step,
    },
    {
        "name": "todo_check_step",
        "description": "Toggle a sub-checkbox step (or top-level item) done/not-done.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "parent_title_or_id": {"type": "string"},
                "step_title_or_id": {"type": "string"},
                "done": {"type": "boolean"},
            },
            "required": ["parent_title_or_id", "step_title_or_id"],
            "additionalProperties": False,
        },
        "handler": tool_todo_check_step,
    },
    {
        "name": "todo_set_deps",
        "description": "Update [deps:...] on a TODO item/step; refuses dependency cycles.",
        "inputSchema": {
            "type": "object",
            "properties": {
                "item_or_step_id": {"type": "string"},
                "deps": {"type": "array", "items": {"type": "string"}},
            },
            "required": ["item_or_step_id", "deps"],
            "additionalProperties": False,
        },
        "handler": tool_todo_set_deps,
    },
]

TOOL_MAP = {t["name"]: t for t in TOOL_DEFS}


def _tools_for_list() -> list[dict]:
    return [
        {"name": t["name"], "description": t["description"], "inputSchema": t["inputSchema"]}
        for t in TOOL_DEFS
    ]


def _err(req_id, code: int, message: str) -> dict:
    return {"jsonrpc": "2.0", "id": req_id, "error": {"code": code, "message": message}}


def handle_jsonrpc(request: dict, repo_root: str = REPO) -> dict | None:
    """Handle one MCP JSON-RPC 2.0 request. Returns a response dict, or None
    for notifications (e.g. ``notifications/initialized``)."""
    if not isinstance(request, dict):
        return _err(None, -32600, "invalid request: not an object")
    method = request.get("method")
    req_id = request.get("id")
    params = request.get("params", {})
    if not isinstance(params, dict):
        params = {}
    if method == "notifications/initialized":
        return None
    if method == "initialize":
        return {
            "jsonrpc": "2.0",
            "id": req_id,
            "result": {
                "protocolVersion": MCP_VERSION,
                "capabilities": {"tools": {}},
                "serverInfo": {"name": SERVER_NAME, "version": SERVER_VERSION},
            },
        }
    if method == "tools/list":
        return {"jsonrpc": "2.0", "id": req_id, "result": {"tools": _tools_for_list()}}
    if method == "tools/call":
        name = params.get("name", "")
        arguments = params.get("arguments", {})
        if not isinstance(arguments, dict):
            arguments = {}
        tool = TOOL_MAP.get(name)
        if tool is None:
            return _err(req_id, -32602, f"unknown tool [{name}]")
        try:
            result = tool["handler"](repo_root, arguments)
        except (TodoError, QueueError) as exc:
            return _err(req_id, -32602, str(exc))
        except Exception as exc:  # fail closed, never leak tracebacks
            return _err(req_id, -32603, f"tool [{name}] failed: {exc}")
        return {
            "jsonrpc": "2.0",
            "id": req_id,
            "result": {
                "content": [{"type": "text", "text": json.dumps(result, indent=2, default=str)}]
            },
        }
    return _err(req_id, -32601, f"method not found: {method}")


def main() -> int:
    """Stdio loop: newline-delimited JSON-RPC over stdin/stdout."""
    for raw in sys.stdin:
        raw = raw.strip()
        if not raw:
            continue
        try:
            request = json.loads(raw)
        except json.JSONDecodeError as exc:
            print(json.dumps(_err(None, -32700, f"parse error: {exc}")), flush=True)
            continue
        if isinstance(request, list):
            responses = [
                handle_jsonrpc(r) for r in request if isinstance(r, dict)
            ]
            responses = [r for r in responses if r is not None]
            if responses:
                print(json.dumps(responses), flush=True)
            continue
        response = handle_jsonrpc(request)
        if response is not None:
            print(json.dumps(response), flush=True)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
