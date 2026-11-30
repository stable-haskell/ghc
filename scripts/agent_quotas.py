#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Live agent quota probes via the local ``CodexBarCLI`` binary (Lane 82).

Queries per-provider usage (``muse``, ``antigravity``, ``claude``, ``codex``)
through::

    <cli> usage --format json --web-timeout 8 --provider <p>

and normalizes each provider entry into a compact, deterministic,
privacy-safe dict. **CRITICAL PRIVACY RULE:** ``accountEmail``,
``accountOrganization`` and ``identity`` payloads are stripped and NEVER
appear in the normalized output, the atomic snapshot, or any HTML.

Only the Python standard library is used. All entry points are fail-closed
and never raise: missing binaries, timeouts, malformed JSON and provider
``error`` objects degrade to ``status`` ``unavailable``/``error`` cards.

Usage::

    python3 scripts/agent_quotas.py [--json]
"""

from __future__ import annotations

import concurrent.futures as _futures
import datetime as _dt
import json as _json
import os as _os
import shutil as _shutil
import subprocess as _subprocess
import sys as _sys
import tempfile as _tempfile
from pathlib import Path as _Path

DEFAULT_PROVIDERS = ("muse", "antigravity", "claude", "codex")

# Note [Agent quota display labels]: short, human-friendly provider names.
# ``antigravity`` renders as ``Antigravity (agy)`` to match the dashboard card.
PROVIDER_LABELS = {
    "muse": "Muse",
    "antigravity": "Antigravity (agy)",
    "claude": "Claude",
    "codex": "Codex",
}

DEFAULT_CLI_PATH = (
    "/Applications/CodexBar.app/Contents/Helpers/CodexBarCLI"
)

SNAPSHOT_PATH = _Path("/tmp/jvm-ghc-events/agent-quotas.json")

_ERROR_TRUNCATE = 220


def find_cli(cli_path: str | None = None) -> str | None:
    """Locate the ``CodexBarCLI`` binary (never raises).

    Precedence: explicit *cli_path* (or ``CODEXBAR_CLI`` env override),
    then ``codexbar`` on ``PATH``, then the bundled macOS app path.
    Returns the executable path or ``None`` when unavailable.
    """
    override = (cli_path or _os.environ.get("CODEXBAR_CLI") or "").strip()
    if override:
        try:
            if _os.path.isfile(override) and _os.access(override, _os.X_OK):
                return override
        except (OSError, ValueError):
            pass
        return None
    candidates: list[str] = []
    found = _shutil.which("codexbar")
    if found:
        candidates.append(found)
    candidates.append(DEFAULT_CLI_PATH)
    for cand in candidates:
        try:
            if cand and _os.path.isfile(cand) and _os.access(cand, _os.X_OK):
                return cand
        except (OSError, ValueError):
            continue
    return None


def _num(value: object) -> float | None:
    try:
        num = float(value)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return None
    if num != num or num in (float("inf"), float("-inf")):
        return None
    return num


def _clean_str(value: object, limit: int = 300) -> str:
    if value is None:
        return ""
    try:
        text = str(value)
    except Exception:
        return ""
    text = " ".join(text.split())
    if len(text) > limit:
        text = text[:limit].rstrip()
    return text


def _window_entry(title: object, node: object) -> dict | None:
    """Normalize one rate-window node (never raises, None when unusable)."""
    if not isinstance(node, dict):
        return None
    name = _clean_str(title, 80)
    if not name:
        return None
    used = _num(node.get("usedPercent"))
    if used is None:
        return None
    used_pct = round(max(0.0, min(100.0, used)), 1)
    remaining_pct = round(max(0.0, min(100.0, 100.0 - used_pct)), 1)
    resets_at = _clean_str(node.get("resetsAt"), 64)
    reset_desc = _clean_str(
        node.get("resetDescription", ""), 160)
    return {
        "name": name,
        "used_pct": used_pct,
        "remaining_pct": remaining_pct,
        "resets_at": resets_at,
        "reset_desc": reset_desc,
    }


def _windows_from_usage(usage: dict, labels: dict) -> list[dict]:
    """Collect primary/secondary/tertiary + extraRateWindows (never raises)."""
    windows: list[dict] = []
    try:
        for key in ("primary", "secondary", "tertiary"):
            node = usage.get(key)
            label = labels.get(key, key.capitalize())
            entry = (_window_entry(label, node)
                     if isinstance(node, dict) else None)
            if entry is not None:
                windows.append(entry)
        extra = usage.get("extraRateWindows")
        if isinstance(extra, list):
            for item in extra:
                if not isinstance(item, dict):
                    continue
                title = item.get("title", "")
                node = item.get("window")
                entry = (_window_entry(title, node)
                         if isinstance(node, dict) else None)
                if entry is not None:
                    windows.append(entry)
    except Exception:
        pass
    return windows


def normalize_entry(entry: dict,
                    provider_fallback: str = "") -> dict:
    """Normalize one CodexBar JSON array entry (never raises, PII-free).

    See Note [Agent quota privacy]: ``accountEmail``,
    ``accountOrganization`` and ``identity`` are dropped on the floor here.
    The normalized dict only carries aggregate percentages, reset times,
    plan labels and pace summaries.
    """
    try:
        provider = str(entry.get("provider") or provider_fallback or "")
    except Exception:
        provider = provider_fallback or ""
    provider = provider.strip().lower()
    label = PROVIDER_LABELS.get(provider,
                                provider.capitalize() if provider else "")
    err = entry.get("error") if isinstance(entry, dict) else None
    err_msg = ""
    if isinstance(err, dict):
        err_msg = _clean_str(err.get("message", ""), _ERROR_TRUNCATE)
    elif isinstance(err, str):
        err_msg = _clean_str(err, _ERROR_TRUNCATE)
    usage = entry.get("usage") if isinstance(entry, dict) else None
    if not isinstance(usage, dict):
        usage = {}
    labels_raw = entry.get("rateWindowLabels") \
        if isinstance(entry, dict) else None
    labels = labels_raw if isinstance(labels_raw, dict) else {}
    windows = _windows_from_usage(usage, labels)
    # Note [Agent quota plan label]: surfaced from the login/subscription
    # method only (``loginMethod`` / ``planObservation.rawPlan``); account
    # identity fields are never consulted.
    plan = ""
    try:
        plan = _clean_str(usage.get("loginMethod", ""), 80)
        if not plan:
            obs = usage.get("planObservation")
            if isinstance(obs, dict):
                plan = _clean_str(obs.get("rawPlan", ""), 80)
    except Exception:
        plan = ""
    pace_text = ""
    try:
        pace = entry.get("pace") if isinstance(entry, dict) else None
        if isinstance(pace, dict):
            summaries = []
            for _key, node in pace.items():
                if isinstance(node, dict):
                    summ = _clean_str(node.get("summary", ""), 160)
                    if summ:
                        summaries.append(summ)
            summaries = sorted(set(summaries))
            pace_text = summaries[0] if summaries else ""
            if len(pace_text) > 160:
                pace_text = pace_text[:160].rstrip()
    except Exception:
        pace_text = ""
    updated = ""
    try:
        updated = _clean_str(usage.get("updatedAt", ""), 64)
        if not updated and isinstance(entry, dict):
            updated = _clean_str(entry.get("updatedAt", ""), 64)
    except Exception:
        updated = ""
    if err_msg or not windows:
        status = "error" if err_msg else "unavailable"
    else:
        status = "ok"
    if status != "ok":
        windows = windows  # keep any partial windows alongside the error
    return {
        "provider": provider,
        "label": label,
        "status": status,
        "error": err_msg if err_msg else None,
        "plan": plan,
        "windows": windows,
        "pace": pace_text,
        "updated_at": updated,
    }


def parse_codexbar_payload(raw_json: str,
                           provider_fallback: str = "") -> list[dict]:
    """Parse a CodexBar JSON array payload into normalized dicts.

    Never raises: malformed JSON yields ``[]``; non-dict entries are
    skipped; per-entry failures degrade to an ``error`` card.
    """
    try:
        payload = _json.loads(raw_json or "null")
    except (ValueError, TypeError):
        return []
    if isinstance(payload, dict):
        payload = [payload]
    if not isinstance(payload, list):
        return []
    out: list[dict] = []
    for item in payload:
        try:
            if isinstance(item, dict):
                out.append(normalize_entry(
                    item, provider_fallback=provider_fallback))
            elif item is None:
                continue
            else:
                out.append({
                    "provider": str(provider_fallback or "").lower(),
                    "label": PROVIDER_LABELS.get(
                        str(provider_fallback or "").lower(), ""),
                    "status": "error",
                    "error": "malformed entry",
                    "plan": "",
                    "windows": [],
                    "pace": "",
                    "updated_at": "",
                })
        except Exception:
            continue
    return out


def _utc_now_iso() -> str:
    try:
        return _dt.datetime.now(_dt.timezone.utc).isoformat(
            timespec="seconds").replace("+00:00", "Z")
    except Exception:
        return ""


def _probe_one(cli: str, provider: str,
               timeout_s: float = 15.0) -> dict:
    """Probe one provider (never raises)."""
    cmd = [cli, "usage", "--format", "json",
           "--web-timeout", "8", "--provider", provider]
    try:
        proc = _subprocess.run(cmd, capture_output=True, text=True,
                               timeout=max(1.0, float(timeout_s)))
    except _subprocess.TimeoutExpired:
        return normalize_entry(
            {"provider": provider,
             "error": {"message": "probe timed out after %ss"
                       % str(timeout_s)}},
            provider_fallback=provider)
    except (OSError, ValueError) as exc:
        return normalize_entry(
            {"provider": provider,
             "error": {"message": "probe failed: %s" % exc}},
            provider_fallback=provider)
    except Exception as exc:
        return normalize_entry(
            {"provider": provider,
             "error": {"message": "probe failed: %s" % exc}},
            provider_fallback=provider)
    if proc.returncode != 0:
        # Note: CodexBarCLI emits a well-formed JSON error payload on
        # stdout (e.g. Keychain Access Control) even with a nonzero exit;
        # prefer that structured error over a bare exit-code message.
        parsed_err = parse_codexbar_payload(proc.stdout or "",
                                            provider_fallback=provider)
        if parsed_err:
            for item in parsed_err:
                if item.get("provider") == provider:
                    return item
            return parsed_err[0]
        detail = _clean_str((proc.stderr or proc.stdout or ""),
                            _ERROR_TRUNCATE)
        return normalize_entry(
            {"provider": provider,
             "error": {"message": "cli exit %d%s"
                       % (proc.returncode,
                          (": " + detail) if detail else "")}},
            provider_fallback=provider)
    parsed = parse_codexbar_payload(proc.stdout or "",
                                    provider_fallback=provider)
    if not parsed:
        detail = _clean_str(proc.stdout or "", _ERROR_TRUNCATE)
        return normalize_entry(
            {"provider": provider,
             "error": {"message": "unparseable cli output%s"
                       % ((": " + detail) if detail else "")}},
            provider_fallback=provider)
    if len(parsed) == 1:
        single = parsed[0]
        if not single.get("provider"):
            single["provider"] = provider
            single["label"] = PROVIDER_LABELS.get(provider, provider)
        return single
    # Multiple entries: keep the one matching this provider, else first.
    for item in parsed:
        if item.get("provider") == provider:
            return item
    return parsed[0]


def _write_snapshot_atomic(payload: dict) -> None:
    """Write the snapshot atomically (never raises; best effort)."""
    try:
        SNAPSHOT_PATH.parent.mkdir(parents=True, exist_ok=True)
        fd, tmp = _tempfile.mkstemp(prefix="agent-quotas-",
                                    suffix=".json",
                                    dir=str(SNAPSHOT_PATH.parent))
        try:
            with open(fd, "w", encoding="utf-8") as fh:
                _json.dump(payload, fh, sort_keys=True)
                fh.flush()
                try:
                    _os.fsync(fh.fileno())
                except OSError:
                    pass
            _os.replace(tmp, SNAPSHOT_PATH)
        except Exception:
            try:
                _os.unlink(tmp)
            except OSError:
                pass
    except Exception:
        pass


def probe_agent_quotas(providers: tuple[str, ...] | list[str]
                       = DEFAULT_PROVIDERS,
                       timeout_s: float = 25.0,
                       cli_path: str | None = None) -> dict:
    """Probe all providers in parallel (never raises).

    Returns ``{"probed": ..., "probed_at": ..., "cli_found": ...,
    "providers": [...]}`` and writes it atomically to
    ``/tmp/jvm-ghc-events/agent-quotas.json``.
    """
    try:
        wanted = [str(p).strip().lower() for p in (providers or [])]
        wanted = [p for p in wanted if p]
    except Exception:
        wanted = []
    if not wanted:
        wanted = list(DEFAULT_PROVIDERS)
    cli = find_cli(cli_path)
    probed_at = _utc_now_iso()
    if cli is None:
        result = {
            "probed": False,
            "probed_at": probed_at,
            "cli_found": False,
            "providers": [
                {**normalize_entry(
                    {"provider": p,
                     "error": {"message": "CodexBarCLI not found"}},
                    provider_fallback=p), "status": "unavailable"}
                for p in wanted
            ],
        }
        _write_snapshot_atomic(result)
        return result
    workers = max(1, min(4, len(wanted)))
    results: dict[str, dict] = {}
    try:
        with _futures.ThreadPoolExecutor(
                max_workers=workers) as pool:
            future_map = {pool.submit(_probe_one, cli, p,
                                      timeout_s): p for p in wanted}
            for fut in _futures.as_completed(future_map,
                                             timeout=max(
                                                 1.0, float(timeout_s))
                                             + 5.0):
                prov = future_map[fut]
                try:
                    results[prov] = fut.result(timeout=5.0)
                except Exception as exc:
                    results[prov] = normalize_entry(
                        {"provider": prov,
                         "error": {"message": "probe failed: %s" % exc}},
                        provider_fallback=prov)
    except Exception:
        pass
    ordered: list[dict] = []
    for prov in wanted:
        item = results.get(prov)
        if item is None:
            item = normalize_entry(
                {"provider": prov,
                 "error": {"message": "probe timed out"}},
                provider_fallback=prov)
        ordered.append(item)
    result = {
        "probed": True,
        "probed_at": probed_at,
        "cli_found": True,
        "providers": ordered,
    }
    _write_snapshot_atomic(result)
    return result


def main(argv: list[str] | None = None) -> int:
    """CLI entrypoint for manual testing (never raises)."""
    args = list(_sys.argv[1:] if argv is None else argv)
    as_json = "--json" in args
    try:
        result = probe_agent_quotas()
    except Exception:
        result = {"probed": False, "probed_at": _utc_now_iso(),
                  "cli_found": False, "providers": []}
    if as_json:
        try:
            print(_json.dumps(result, indent=2, sort_keys=True))
        except Exception:
            print("{}")
    else:
        try:
            for item in result.get("providers", []):
                if not isinstance(item, dict):
                    continue
                wins = item.get("windows") or []
                win_txt = ", ".join(
                    "%s %.0f%% left" % (w.get("name", "?"),
                                        w.get("remaining_pct", 0))
                    for w in wins if isinstance(w, dict)) or "no windows"
                err = item.get("error") or ""
                print("%s (%s): %s %s" % (
                    item.get("label") or item.get("provider"),
                    item.get("status"), win_txt,
                    ("[%s]" % err) if err else ""))
        except Exception:
            pass
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
