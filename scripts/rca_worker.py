#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Dedicated automated RCA & triage worker (Lane 91).

Stdlib-only forensics offload: failed-job and false-green (``rc=0`` with
masked failures) log forensics run under ``muse-spark-1.3`` instead of
burning Hydrogen coordinator context. Agent-authored RCAs land in::

    /tmp/jvm-ghc-events/builders/rca/<job_id>.json   (source="muse-rca")

(displayed at the top of ``#jobLogModal``) and ready-to-dispatch fix specs
accumulate in::

    /tmp/jvm-ghc-events/rca-fix-queue.jsonl

one JSON object per diagnosed failure. Concurrency is capped at
:data:`MAX_CONCURRENT_RCA` (default 2) via an ``flock``-guarded
``_in_flight.json`` in the RCA dir, and a job is never RCA'd twice
concurrently.

Read-only forensics only: the agent prompt forbids code edits and heavy
builds. A malformed agent reply degrades cleanly to the heuristic
:mod:`job_rca` result — this module never raises out of its public entry
points (CLI exits nonzero instead).
"""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
import time
from pathlib import Path

try:
    import fcntl  # type: ignore[import-not-found]
except ImportError:  # pragma: no cover - non-POSIX fallback
    fcntl = None  # type: ignore[assignment]

_JOB_ID_RE = re.compile(r"^[A-Za-z0-9._-]{1,80}$")

MAX_CONCURRENT_RCA = 2
MUSE_MODEL = "muse-ember-1.1"
MUSE_TIMEOUT_S = 300

RCA_DIR_ENV = "JVM_GHC_BUILDER_RCA_DIR"
DEFAULT_RCA_DIR = "/tmp/jvm-ghc-events/builders/rca"
FIX_QUEUE_ENV = "JVM_GHC_RCA_FIX_QUEUE"
DEFAULT_FIX_QUEUE = "/tmp/jvm-ghc-events/rca-fix-queue.jsonl"
IN_FLIGHT_NAME = "_in_flight.json"

# Note [RCA agent JSON contract]: the forensics agent must emit one
# strict JSON block with exactly these keys so the cockpit banner and
# the fix-spec queue can render without further LLM calls.
AGENT_FIELDS = ("category", "summary", "likely_files", "suggested_fix",
                "prevention")


def valid_job_id(job_id: str) -> bool:
    """Strict job-id validation (fail closed on traversal/empties)."""
    return bool(job_id) and bool(_JOB_ID_RE.match(str(job_id)))


def rca_dir(rca_dir: str | Path | None = None) -> Path:
    """RCA storage dir (explicit > env > default)."""
    if rca_dir is not None:
        return Path(rca_dir)
    return Path(os.environ.get(RCA_DIR_ENV, DEFAULT_RCA_DIR))


def fix_queue_path(queue: str | Path | None = None) -> Path:
    """Fix-spec queue path (explicit > env > default)."""
    if queue is not None:
        return Path(queue)
    return Path(os.environ.get(FIX_QUEUE_ENV, DEFAULT_FIX_QUEUE))


def _in_flight_path(base: Path) -> Path:
    return Path(base) / IN_FLIGHT_NAME


def _pid_alive(pid: int) -> bool:
    try:
        os.kill(int(pid), 0)
    except (OSError, ValueError, OverflowError):
        return False
    return True


def _locked(path: Path, mode: str):
    """Open *path* holding an exclusive ``flock`` (best effort)."""
    path.parent.mkdir(parents=True, exist_ok=True)
    fh = open(path, mode, encoding="utf-8")
    try:
        if fcntl is not None:
            fcntl.flock(fh.fileno(), fcntl.LOCK_EX)
    except OSError:
        pass
    return fh


def _read_in_flight(base: Path) -> dict:
    try:
        raw = _in_flight_path(base).read_text(encoding="utf-8")
        data = json.loads(raw)
    except (OSError, ValueError):
        return {}
    return data if isinstance(data, dict) else {}


def _prune_in_flight(entries: dict) -> dict:
    """Drop entries whose runner pid is gone (never raises)."""
    kept: dict = {}
    for jid, info in entries.items():
        if not isinstance(info, dict):
            continue
        try:
            pid = int(info.get("pid", 0))
        except (TypeError, ValueError):
            continue
        if pid > 0 and _pid_alive(pid):
            kept[str(jid)] = info
    return kept


def in_flight_jobs(base: str | Path | None = None) -> dict:
    """Live in-flight map after pruning dead pids (never raises)."""
    try:
        return _prune_in_flight(
            _read_in_flight(rca_dir(base)))
    except Exception:
        return {}


def _acquire_slot(job_id: str, base: Path) -> tuple[bool, str]:
    """Claim an RCA slot; ``(True, "acquired")`` or ``(False, reason)``."""
    try:
        fh = _locked(_in_flight_path(base), "a+")
    except OSError:
        return False, "lock_unavailable"
    try:
        try:
            fh.seek(0)
            data = json.load(fh)
            if not isinstance(data, dict):
                data = {}
        except (ValueError, OSError):
            data = {}
        live = _prune_in_flight(data)
        if str(job_id) in live:
            _rewrite_locked(fh, data)
            return False, "already_in_flight"
        if len(live) >= MAX_CONCURRENT_RCA:
            _rewrite_locked(fh, live)
            return False, "at_capacity"
        live[str(job_id)] = {"pid": os.getpid(),
                             "started": time.time()}
        _rewrite_locked(fh, live)
        return True, "acquired"
    finally:
        try:
            fh.close()
        except OSError:
            pass


def _rewrite_locked(fh, data: dict) -> None:
    try:
        fh.seek(0)
        fh.truncate()
        fh.write(json.dumps(data))
        fh.flush()
    except OSError:
        pass


def _release_slot(job_id: str, base: Path) -> None:
    try:
        fh = _locked(_in_flight_path(base), "a+")
    except OSError:
        return
    try:
        try:
            fh.seek(0)
            data = json.load(fh)
            if not isinstance(data, dict):
                data = {}
        except (ValueError, OSError):
            data = {}
        data.pop(str(job_id), None)
        _rewrite_locked(fh, data)
    finally:
        try:
            fh.close()
        except OSError:
            pass


def _import(name: str):
    try:
        return __import__(f"scripts.{name}", fromlist=[name])
    except ImportError:
        return __import__(name)


_FAIL_LINE_RE = re.compile(
    r"^(?:FAIL[: ]|ERROR[: ]|FATAL[: ]|AssertionError:|"
    r".*(?:BUILD FAILED|FAIL_OR_MISSING|REMOTE_QUEUE_DONE|Segmentation fault|"
    r"ClassNotFoundException|NoClassDefFoundError|OutOfMemoryError))"
)

# Note [B3 rca-worker hoisted fence scan]: the fenced-codeblock pattern is
# compiled once at import; extract_agent_json previously recompiled it on
# every agent-output parse (O(pattern) per call).
_FENCE_RE = re.compile(r"```(?:json)?\s*(.*?)```", re.IGNORECASE | re.DOTALL)


def _extract_failure_digest(full_text: str, max_lines: int = 40,
                            max_chars: int = 2400) -> str:
    """Extract concise failure/error lines across the entire log.

    Prevents tail-blindness when a multi-test sweep log ends in a giant
    source-file diff or verbose assertion payload.
    """
    if not full_text:
        return ""
    hits: list[str] = []
    seen: set[str] = set()
    total = 0
    for raw in full_text.splitlines():
        s = raw.strip()
        if not s or not _FAIL_LINE_RE.match(s):
            continue
        clipped = s[:200]
        if clipped in seen:
            continue
        seen.add(clipped)
        if total + len(clipped) + 1 > max_chars or len(hits) >= max_lines:
            break
        hits.append(clipped)
        total += len(clipped) + 1
    return "\n".join(hits)


def _cached_tail(job_id: str, tail_lines: int = 250) -> str:
    try:
        _jls = _import("job_log_store")
        tail, _, _, _ = _jls.read_cached_log(job_id,
                                             tail_lines=tail_lines)
        full_text, _, _, _ = _jls.read_cached_log(job_id, tail_lines=None)
    except Exception:
        return ""
    tail = tail or ""
    digest = _extract_failure_digest(full_text or "")
    if digest:
        return (
            "=== FAILURE DIGEST (extracted across full log) ===\n"
            + digest
            + "\n=== LOG TAIL ===\n"
            + tail[-3200:]
        )
    return tail


def _heuristic_rca(job_id: str):
    try:
        _rca = _import("job_rca")
        return _rca.load_rca(job_id)
    except Exception:
        return None


def _muse_cmd(prompt_path: Path) -> list[str]:
    return ["timeout", str(MUSE_TIMEOUT_S), "muse", "exec", "--yolo",
            "--model", MUSE_MODEL, "--reasoning-effort", "medium",
            "--prompt-file", str(prompt_path)]


def build_prompt(job_id: str, log_tail: str, heuristic: dict | None,
                 repo_dir: Path) -> str:
    """Concise bounded read-only forensics prompt (no edits/builds)."""
    heur = ""
    if isinstance(heuristic, dict):
        heur = (
            f"Heuristic RCA: category={heuristic.get('category')}, "
            f"severity={heuristic.get('severity')}, "
            f"summary={str(heuristic.get('summary') or '')[:400]}"
        )
    tail = (log_tail or "(no cached log tail available)")[-6000:]
    return (
        "You are doing READ-ONLY log forensics for a failed CI builder "
        f"job '{job_id}'. Rules: NO code edits, NO file writes, NO builds, "
        "NO test runs, NO network calls. Only read the log excerpt below "
        "and the relevant source/script lines in the repo at "
        f"{repo_dir} (read-only).\n\n"
        f"{heur}\n\n"
        "Failing log excerpt (tail, truncated to fit):\n"
        "```\n" + tail + "\n```\n\n"
        "Reply with exactly ONE strict JSON block (no prose outside it) "
        "with these keys:\n"
        '- "category": one of masked-test-failure, timeout, oom-resource, '
        "cli-contract, build-compile, infra-env, test-failure, unknown\n"
        '- "summary": concise 1-2 sentence root cause\n'
        '- "likely_files": list of repo-relative suspect paths (may be [])\n'
        '- "suggested_fix": 1-2 sentence concrete fix spec\n'
        '- "prevention": how to prevent recurrence (1 sentence)\n'
        '- "confidence": one of high, medium, low\n'
        '- "needs_senior_rca": true if subtle JMM/concurrency/STM/miscompilation '
        'or uncertain root cause, else false\n'
    )


def extract_agent_json(text: str) -> dict | None:
    """Parse the strict JSON block from agent output (None on failure)."""
    blob = str(text or "")
    candidates: list[str] = []
    for m in _FENCE_RE.finditer(blob):
        candidates.append(m.group(1))
    candidates.append(blob)
    for cand in candidates:
        cand = cand.strip()
        if not cand:
            continue
        # Prefer the largest {...} span when prose wraps the block.
        spans: list[str] = []
        start = cand.find("{")
        end = cand.rfind("}")
        if start >= 0 and end > start:
            spans.append(cand[start:end + 1])
        spans.append(cand)
        for span in spans:
            try:
                data = json.loads(span)
            except (ValueError, TypeError):
                continue
            if isinstance(data, dict) and any(
                    k in data for k in AGENT_FIELDS):
                return data
    return None


def _lookup_job(job_id: str, repo_dir: Path) -> dict | None:
    try:
        _cockpit = _import("cockpit_server")
        found = _cockpit.lookup_queue_job(job_id, Path(repo_dir))
        return found if isinstance(found, dict) else None
    except Exception:
        return None


def trigger_rca(job_id: str, repo_dir: Path,
                dry_run: bool = False,
                force: bool = False) -> dict:
    """Trigger (or plan, with ``dry_run``) an agent RCA for *job_id*."""
    jid = str(job_id or "")
    if not valid_job_id(jid):
        return {"ok": False, "error": f"invalid job id {job_id!r}",
                "job_id": jid}
    repo = Path(repo_dir)
    base = rca_dir()
    try:
        existing = _heuristic_rca(jid)
    except Exception:
        existing = None
    if (isinstance(existing, dict)
            and existing.get("source") == "muse-rca" and not force):
        return {"ok": True, "status": "already_diagnosed", "job_id": jid}
    log_tail = _cached_tail(jid, tail_lines=250)
    prompt = build_prompt(jid, log_tail, existing
                          if isinstance(existing, dict) else None, repo)
    try:
        base.mkdir(parents=True, exist_ok=True)
        prompt_path = base / f"{jid}.prompt.md"
        prompt_path.write_text(prompt, encoding="utf-8")
    except OSError as exc:
        return {"ok": False, "error": f"prompt write failed: {exc}",
                "job_id": jid}
    cmd = _muse_cmd(prompt_path)
    if dry_run:
        return {"ok": True, "status": "planned", "job_id": jid,
                "cmd": cmd, "prompt_path": str(prompt_path)}
    ok, reason = _acquire_slot(jid, base)
    if not ok:
        return {"ok": True, "status": reason, "job_id": jid}
    try:
        runner = [sys.executable, "scripts/rca_worker.py", "_run",
                  "--id", jid, "--repo", str(repo)]
        subprocess.Popen(runner, cwd=str(repo),
                         stdin=subprocess.DEVNULL,
                         stdout=subprocess.DEVNULL,
                         stderr=subprocess.DEVNULL,
                         start_new_session=True)
    except (OSError, ValueError) as exc:
        _release_slot(jid, base)
        return {"ok": False, "error": f"spawn failed: {exc}",
                "job_id": jid}
    return {"ok": True, "status": "triggered", "job_id": jid,
            "cmd": cmd, "prompt_path": str(prompt_path)}


def _write_muse_rca(job_id: str, agent: dict | None,
                    heuristic: dict | None, found: dict | None) -> dict:
    """Merge agent output over the heuristic and persist (never raises)."""
    base = dict(heuristic) if isinstance(heuristic, dict) else {}
    if isinstance(agent, dict) and agent:
        likely = agent.get("likely_files")
        if not isinstance(likely, list):
            likely = []
        conf = str(agent.get("confidence") or "medium").strip().lower()
        if conf not in ("high", "medium", "low"):
            conf = "medium"
        needs_senior = bool(agent.get("needs_senior_rca", False))
        base.update({
            "source": "muse-rca",
            "category": str(agent.get("category") or base.get(
                "category") or "unknown")[:64],
            "agent_summary": str(agent.get("summary") or "")[:1000],
            "likely_files": [str(p)[:300] for p in likely[:10]],
            "suggested_fix": str(agent.get("suggested_fix") or "")[:1000],
            "prevention": str(agent.get("prevention") or base.get(
                "prevention") or "")[:500],
            "confidence": conf,
            "needs_senior_rca": needs_senior,
        })
        summary = str(agent.get("summary") or base.get("summary") or "")
        if summary:
            base["summary"] = summary[:500]
    else:
        base.setdefault("source", "heuristic")
    base["id"] = job_id
    try:
        _rca = _import("job_rca")
        saved = dict(base)
        saved["epoch"] = time.time()
        _rca.save_rca(job_id, saved)
    except Exception:
        pass
    return base


def _append_fix_spec(job_id: str, merged: dict,
                     found: dict | None) -> None:
    entry = {
        "job_id": job_id,
        "label": str((found or {}).get("label") or job_id),
        "host": str((found or {}).get("host") or "n/a"),
        "category": str(merged.get("category") or "unknown"),
        "root_cause": str(merged.get("agent_summary")
                          or merged.get("summary") or "")[:1000],
        "likely_files": merged.get("likely_files") if isinstance(
            merged.get("likely_files"), list) else [],
        "suggested_fix": str(merged.get("suggested_fix") or "")[:1000],
        "prevention": str(merged.get("prevention") or "")[:500],
        "timestamp": time.time(),
    }
    if not entry["root_cause"] and not entry["suggested_fix"]:
        return
    try:
        queue = fix_queue_path()
        queue.parent.mkdir(parents=True, exist_ok=True)
        fh = _locked(queue, "a")
        try:
            fh.write(json.dumps(entry) + "\n")
            fh.flush()
        finally:
            try:
                fh.close()
            except OSError:
                pass
    except OSError:
        pass


_SENIOR_RCA_KEYWORDS = (
    "jmm", "data race", "deadlock", "miscompil", "heisenbug",
    "segfault", "sigsegv", "sigbus", "memory corruption",
)


def should_escalate_to_neon(
    merged: dict,
    label: str = "",
    recent_fixes: list[dict] | None = None,
) -> tuple[bool, str]:
    """Decide whether a Muse Tier-1 RCA should escalate to Neon Tier-1."""
    if not isinstance(merged, dict):
        return False, ""
    # Note [B3 rca-worker escalation single pass]: each merged field is read
    # exactly once into a local; the keyword loop keeps tuple order so the
    # first matching reason string is unchanged.
    needs_senior = merged.get("needs_senior_rca")
    confidence = str(merged.get("confidence") or "").lower()
    category = str(merged.get("category") or "").lower()
    agent_summary = str(merged.get("agent_summary") or "")
    summary = str(merged.get("summary") or "")
    if needs_senior is True:
        return True, "muse flagged needs_senior_rca"
    if confidence == "low":
        return True, "low confidence muse RCA"
    if category == "unknown":
        return True, "unknown failure category"
    blob = (agent_summary + " " + summary).lower()
    for kw in _SENIOR_RCA_KEYWORDS:
        if kw in blob:
            return True, f"complex failure signature ({kw})"
    norm_lbl = str(label or "").strip().lower()
    if norm_lbl and recent_fixes:
        hits = sum(
            1 for f in recent_fixes
            if isinstance(f, dict)
            and str(f.get("label") or "").strip().lower() == norm_lbl
        )
        if hits >= 2:
            return True, f"recurring failure ({hits}x on {label})"
    return False, ""


def _escalate_to_neon(job_id: str, reason: str, merged: dict,
                      found: dict | None) -> bool:
    """Deliver a concise escalation notice to jvm-ghc-neon-supervisor."""
    if os.environ.get("JVM_GHC_NO_NEON_ESCALATE") == "1":
        return False
    try:
        cs = _import("cockpit_server")
        host = str((found or {}).get("host") or "n/a")
        lbl = str((found or {}).get("label") or job_id)
        summ = str(merged.get("agent_summary") or merged.get("summary") or "")[:240]
        msg = (f"[SENIOR RCA ESCALATION | {job_id} | {lbl} | {host}] "
               f"reason={reason} :: {summ}")
        return bool(cs.send_feedback_to_tmux(msg, "jvm-ghc-neon-supervisor"))
    except Exception:
        return False


def run_diagnosis(job_id: str, repo_dir: Path) -> dict:
    """Synchronous diagnose path (used by ``_run`` + unit tests)."""
    jid = str(job_id or "")
    if not valid_job_id(jid):
        return {"ok": False, "error": "invalid job id"}
    repo = Path(repo_dir)
    base = rca_dir()
    log_tail = _cached_tail(jid, tail_lines=250)
    try:
        heuristic = _heuristic_rca(jid)
    except Exception:
        heuristic = None
    prompt_path = base / f"{jid}.prompt.md"
    try:
        base.mkdir(parents=True, exist_ok=True)
        if not prompt_path.is_file():
            prompt_path.write_text(
                build_prompt(jid, log_tail, heuristic
                             if isinstance(heuristic, dict) else None,
                             repo), encoding="utf-8")
    except OSError:
        pass
    agent: dict | None = None
    try:
        proc = subprocess.run(
            _muse_cmd(prompt_path), cwd=str(repo),
            capture_output=True, text=True, timeout=MUSE_TIMEOUT_S + 10)
        agent = extract_agent_json(proc.stdout or "")
    except (OSError, subprocess.SubprocessError, ValueError):
        agent = None
    try:
        found = _lookup_job(jid, repo)
    except Exception:
        found = None
    merged = _write_muse_rca(jid, agent, heuristic
                             if isinstance(heuristic, dict) else None,
                             found)
    if isinstance(agent, dict) and agent:
        _append_fix_spec(jid, merged, found)
        lbl = str((found or {}).get("label") or jid)
        esc, reason = should_escalate_to_neon(
            merged, label=lbl, recent_fixes=list_fixes(limit=50))
        if esc:
            merged["escalated_to_neon"] = True
            merged["escalation_reason"] = reason
            _escalate_to_neon(jid, reason, merged, found)
            try:
                _import("job_rca").save_rca(jid, dict(merged, epoch=time.time()))
            except Exception:
                pass
    return {"ok": True, "job_id": jid,
            "agent_parsed": bool(agent), "rca": merged}


def _cmd_run(job_id: str, repo_dir: Path) -> int:
    try:
        run_diagnosis(job_id, repo_dir)
    except Exception:
        pass
    finally:
        try:
            _release_slot(str(job_id), rca_dir())
        except Exception:
            pass
    return 0


def sweep(repo_dir: Path | None = None,
          dry_run: bool = False) -> dict:
    """Trigger agent RCAs for recent failed/warn jobs lacking one."""
    out: dict = {"ok": True, "triggered": [], "skipped": 0,
                 "dry_run": bool(dry_run)}
    try:
        repo = Path(repo_dir) if repo_dir is not None else Path(".")
        _rq = _import("remote_queue")
        snap = _rq.snapshot()
    except Exception:
        return out
    seen: set[str] = set()
    candidates: list[dict] = []
    # Note [B3 rca-worker sweep single pass]: heuristic RCA results are
    # cached per job id so the severity probe and the saved-RCA check share
    # one load instead of two imports+reads per candidate row.
    heur_cache: dict[str, object] = {}

    def _cached_heuristic(jid: str) -> object:
        if jid not in heur_cache:
            try:
                heur_cache[jid] = _heuristic_rca(jid)
            except Exception:
                heur_cache[jid] = None
        return heur_cache[jid]

    for band in ("recent", "running"):
        try:
            rows = snap.get(band, [])
        except AttributeError:
            rows = []
        if not isinstance(rows, list):
            continue
        for row in rows:
            if not isinstance(row, dict):
                continue
            jid = str(row.get("id") or "")
            if not valid_job_id(jid) or jid in seen:
                continue
            seen.add(jid)
            status = str(row.get("status") or "")
            try:
                rc = None if row.get("rc") is None else int(row.get("rc"))
            except (TypeError, ValueError):
                rc = None
            bad_status = status in ("failed", "fail", "error", "warn",
                                    "timeout")
            bad_rc = rc is not None and rc != 0
            if not (bad_status or bad_rc):
                # False-green check: heuristic severity warn/error/fail.
                heur = _cached_heuristic(jid)
                sev = str((heur or {}).get("severity") or "")
                masked = bool((heur or {}).get("masked_failure"))
                if not (masked or sev in ("warn", "error", "fail")):
                    continue
            saved = _cached_heuristic(jid)
            if isinstance(saved, dict) and saved.get(
                    "source") == "muse-rca":
                continue
            if not saved and not _cached_tail(jid, tail_lines=10).strip():
                out["skipped"] = int(out.get("skipped", 0)) + 1
                continue
            candidates.append(row)
    # Note [B3 rca-worker in-flight snapshot]: in_flight_jobs() re-reads and
    # reprunes _in_flight.json on every call, so gating per candidate was
    # O(candidates x in-flight). Snapshot once; slots claimed by this sweep's
    # own trigger_rca calls are counted locally (triggered_new), which equals
    # a per-candidate re-read when no external process claims/releases slots
    # mid-sweep (concurrent churn stays racy in both versions).
    live_baseline = len(in_flight_jobs()) if not dry_run else 0
    triggered_new = 0
    for row in candidates:
        if live_baseline + triggered_new >= MAX_CONCURRENT_RCA and not dry_run:
            out["skipped"] += 1
            continue
        try:
            res = trigger_rca(str(row.get("id")), repo, dry_run=dry_run)
        except Exception:
            out["skipped"] += 1
            continue
        if res.get("status") in ("triggered", "planned"):
            out["triggered"].append(res.get("job_id"))
            if res.get("status") == "triggered" and not dry_run:
                triggered_new += 1
        else:
            out["skipped"] += 1
        if len(out["triggered"]) >= MAX_CONCURRENT_RCA and not dry_run:
            out["skipped"] += max(0, len(candidates)
                                  - len(out["triggered"]) - out["skipped"])
            break
    return out


def list_fixes(limit: int = 20) -> list[dict]:
    """Newest-first fix specs from the queue (never raises)."""
    try:
        lines = fix_queue_path().read_text(
            encoding="utf-8").splitlines()
    except (OSError, ValueError):
        return []
    try:
        lim = max(1, int(limit))
    except (TypeError, ValueError):
        lim = 20
    items: list[dict] = []
    for line in lines[-lim:]:
        try:
            data = json.loads(line)
        except ValueError:
            continue
        if isinstance(data, dict):
            items.append(data)
    items.reverse()
    return items


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(prog="rca_worker.py",
                                 description=__doc__)
    sub = ap.add_subparsers(dest="cmd", required=True)
    p_tr = sub.add_parser("trigger", help="trigger one agent RCA")
    p_tr.add_argument("--id", required=True)
    p_tr.add_argument("--repo", default=".")
    p_tr.add_argument("--dry-run", action="store_true")
    p_tr.add_argument("--force", action="store_true")
    p_sw = sub.add_parser("sweep", help="diagnose failed/warn jobs")
    p_sw.add_argument("--repo", default=".")
    p_sw.add_argument("--dry-run", action="store_true")
    p_lf = sub.add_parser("list-fixes", help="print recent fix specs")
    p_lf.add_argument("--limit", type=int, default=20)
    p_run = sub.add_parser("_run", help="detached runner (internal)")
    p_run.add_argument("--id", required=True)
    p_run.add_argument("--repo", default=".")
    args = ap.parse_args(argv)
    if args.cmd == "trigger":
        res = trigger_rca(args.id, Path(args.repo),
                          dry_run=args.dry_run, force=args.force)
        print(json.dumps(res, indent=2, sort_keys=True))
        return 0 if res.get("ok") else 1
    if args.cmd == "sweep":
        res = sweep(Path(args.repo), dry_run=args.dry_run)
        print(json.dumps(res, indent=2, sort_keys=True))
        return 0
    if args.cmd == "list-fixes":
        for item in list_fixes(args.limit):
            print(json.dumps(item, sort_keys=True))
        return 0
    if args.cmd == "_run":
        return _cmd_run(args.id, Path(args.repo))
    return 2


if __name__ == "__main__":
    raise SystemExit(main())
