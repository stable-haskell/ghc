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
    "antigravity": "Antigravity",
    "claude": "Claude",
    "codex": "Codex",
}

DEFAULT_CLI_PATH = (
    "/Applications/CodexBar.app/Contents/Helpers/CodexBarCLI"
)

SNAPSHOT_PATH = _Path("/tmp/jvm-ghc-events/agent-quotas.json")

# Note [Agent quota LKG cache (Lane 87)]: PII-free last-known-good cache so a
# timed-out/failed probe still renders its last known bar/pace while clearly
# flagging staleness. Written atomically (temp + ``os.replace``); every
# reader fails closed to ``{}`` on missing/corrupt content.
LKG_PATH = _Path("/tmp/jvm-ghc-events/agent-quotas-lkg.json")

_ERROR_TRUNCATE = 220

# A full weekly window in minutes; windows at/above this size qualify as the
# primary weekly window for pace computation (See _pick_weekly_window).
_WEEKLY_MINUTES = 4320.0

# Note [Single-pass quota scan]: failure statuses are a frozenset for O(1)
# membership in the per-provider merge instead of a linear tuple scan.
_FAILURE_STATUSES = frozenset({"error", "unavailable"})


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
    window_minutes = _num(node.get("windowMinutes"))
    if window_minutes is not None:
        window_minutes = round(max(0.0, window_minutes), 1)
    else:
        window_minutes = 0.0
    return {
        "name": name,
        "used_pct": used_pct,
        "remaining_pct": remaining_pct,
        "resets_at": resets_at,
        "reset_desc": reset_desc,
        "window_minutes": window_minutes,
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


def _parse_resets_epoch(resets_at: object) -> float | None:
    """Parse an ISO UTC ``resetsAt`` string to epoch seconds (never raises)."""
    if not isinstance(resets_at, str) or not resets_at.strip():
        return None
    text = resets_at.strip().replace("Z", "+00:00")
    try:
        moment = _dt.datetime.fromisoformat(text)
    except ValueError:
        return None
    try:
        if moment.tzinfo is None:
            moment = moment.replace(tzinfo=_dt.timezone.utc)
        return float(moment.timestamp())
    except (OverflowError, OSError, ValueError):
        return None


def _pick_weekly_window(windows: list[dict]) -> dict | None:
    """Pick the primary weekly window (never raises).

    Prefer the first window whose name contains ``"weekly"``, else the
    first window sized at/above a full week
    (``window_minutes >= 4320``), else the first window.
    """
    try:
        # See Note [Single-pass quota scan]: one pass tracks the first
        # weekly-named, first full-size, and first dict window, preserving
        # the historical preference order with identical results.
        first_dict = None
        first_sized = None
        for window in windows:
            if not isinstance(window, dict):
                continue
            if first_dict is None:
                first_dict = window
            if "weekly" in str(window.get("name", "")).lower():
                return window
            if first_sized is None:
                minutes = window.get("window_minutes") or 0.0
                try:
                    size = float(minutes)  # type: ignore[arg-type]
                except (TypeError, ValueError):
                    size = 0.0
                if size >= _WEEKLY_MINUTES:
                    first_sized = window
        if first_sized is not None:
            return first_sized
        return first_dict
    except Exception:
        pass
    return None


def _expected_used_pct(window: dict,
                       pace_expected: float | None,
                       now_epoch: float) -> float | None:
    """Expected % of the window consumed by now (never raises, None unknown).

    Uses CodexBar's ``pace.secondary.expectedUsedPercent`` when provided;
    otherwise derives it from the reset clock: ``100 * (1 - remaining /
    total)`` clamped to ``[0, 100]``.
    """
    if pace_expected is not None:
        try:
            return round(max(0.0, min(100.0, float(pace_expected))), 1)
        except (TypeError, ValueError):
            pass
    try:
        total_s = float(window.get("window_minutes") or 0.0) * 60.0
    except (TypeError, ValueError):
        total_s = 0.0
    if total_s <= 0.0:
        return None
    resets_epoch = _parse_resets_epoch(window.get("resets_at"))
    if resets_epoch is None:
        return None
    try:
        remaining_s = max(0.0, resets_epoch - float(now_epoch))
        return round(max(0.0, min(100.0, 100.0 * (1.0 - remaining_s / total_s))), 1)
    except (TypeError, ValueError, ZeroDivisionError):
        return None


def _classify_pace_status(remaining_pct: float | None,
                          burn_delta: float | None) -> str:
    """Classify weekly pace (never raises): red/amber/green."""
    try:
        if remaining_pct is not None and float(remaining_pct) <= 5.0:
            return "red"
        if burn_delta is not None and float(burn_delta) > 15.0:
            return "red"
        if burn_delta is not None and float(burn_delta) > 0.0:
            return "amber"
    except (TypeError, ValueError):
        pass
    return "green"


def attach_weekly_meta(card: dict,
                       pace_expected: float | None = None,
                       now_epoch: float | None = None) -> dict:
    """Attach ``card["weekly"]`` pace metadata (never raises, returns card).

    Picks the primary weekly window (See :func:`_pick_weekly_window`),
    derives ``expected_used_pct`` (CodexBar value preferred, reset-clock
    fallback), ``burn_delta = used_pct - expected_used_pct``, and the
    ``green``/``amber``/``red`` pace status (See Lane 87 spec). Cards
    without a usable window get ``card["weekly"] = None``.
    """
    try:
        windows = card.get("windows") if isinstance(card, dict) else None
        if not isinstance(windows, list):
            windows = []
        weekly = _pick_weekly_window([w for w in windows
                                      if isinstance(w, dict)])
        if weekly is None:
            card["weekly"] = None
            return card
        if now_epoch is None:
            try:
                now_epoch = _dt.datetime.now(
                    _dt.timezone.utc).timestamp()
            except Exception:
                now_epoch = 0.0
        expected = _expected_used_pct(weekly, pace_expected, now_epoch)
        try:
            used = float(weekly.get("used_pct"))
            remaining = float(weekly.get("remaining_pct"))
        except (TypeError, ValueError):
            card["weekly"] = None
            return card
        burn = (round(used - expected, 1)
                if expected is not None else None)
        card["weekly"] = {
            "used_pct": weekly.get("used_pct"),
            "remaining_pct": weekly.get("remaining_pct"),
            "expected_used_pct": expected,
            "burn_delta": burn,
            "pace_status": _classify_pace_status(remaining, burn),
            "name": weekly.get("name", ""),
        }
    except Exception:
        try:
            card["weekly"] = None
        except Exception:
            pass
    return card


def _read_lkg(lkg_path: object = None) -> dict:
    """Read the LKG cache (never raises; corrupt/missing files yield ``{}``).

    Only ``"ok"`` provider dicts are PII-free normalized cards by
    construction, so only those are returned to callers.
    """
    try:
        path = _Path(str(lkg_path)) if lkg_path else LKG_PATH
        raw = path.read_text(encoding="utf-8")
        data = _json.loads(raw)
    except (OSError, ValueError, TypeError):
        return {}
    if not isinstance(data, dict):
        return {}
    providers = data.get("providers")
    if not isinstance(providers, dict):
        return {}
    out: dict = {}
    for name, card in providers.items():
        if isinstance(card, dict) and card.get("status") == "ok":
            out[str(name)] = card
    return out


def _write_lkg_atomic(lkg_path: object, cache: dict) -> None:
    """Persist the LKG cache atomically (never raises; best effort)."""
    try:
        path = _Path(str(lkg_path)) if lkg_path else LKG_PATH
        path.parent.mkdir(parents=True, exist_ok=True)
        fd, tmp = _tempfile.mkstemp(prefix="agent-quotas-lkg-",
                                    suffix=".json",
                                    dir=str(path.parent))
        try:
            with open(fd, "w", encoding="utf-8") as fh:
                _json.dump({"providers": cache}, fh, sort_keys=True)
                fh.flush()
                try:
                    _os.fsync(fh.fileno())
                except OSError:
                    pass
            _os.replace(tmp, path)
        except Exception:
            try:
                _os.unlink(tmp)
            except OSError:
                pass
    except Exception:
        pass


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
    if provider == "antigravity":
        windows = [
            w for w in windows
            if not any(tok in str(w.get("name", "")).lower()
                       for tok in ("claude", "gpt"))
        ]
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
    pace_expected: float | None = None
    try:
        pace = entry.get("pace") if isinstance(entry, dict) else None
        if isinstance(pace, dict):
            summaries = []
            for _key, node in pace.items():
                if isinstance(node, dict):
                    summ = _clean_str(node.get("summary", ""), 160)
                    if summ:
                        summaries.append(summ)
            # Note [Agent quota expected pace (Lane 87)]: CodexBar reports
            # how far through the window we *should* be under
            # ``pace.secondary.expectedUsedPercent``; it drives the
            # weekly burn-delta when present (reset-clock fallback else).
            secondary = pace.get("secondary")
            if isinstance(secondary, dict):
                pace_expected = _num(
                    secondary.get("expectedUsedPercent"))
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
    card = {
        "provider": provider,
        "label": label,
        "status": status,
        "error": err_msg if err_msg else None,
        "plan": plan,
        "windows": windows,
        "pace": pace_text,
        "updated_at": updated,
        "stale": False,
    }
    return attach_weekly_meta(card, pace_expected=pace_expected)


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
                    "stale": False,
                    "weekly": None,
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


def _apply_lkg(ordered: list[dict], probed_at: str,
               lkg_path: object = None) -> list[dict]:
    """Merge probe results with the LKG cache (never raises).

    Successful (``status == "ok"``) cards are stamped with ``cached_at``
    and saved into the LKG cache under their provider. Failed or timed-out
    cards (``status in ("error", "unavailable")``) fall back to a copy of
    the cached entry with ``stale: True``, ``stale_reason`` set to the
    probe error, and the cached ``cached_at`` preserved (``status`` stays
    ``"ok"`` so the last known bar/pace still renders). Providers with no
    cached entry keep their error card with ``stale: False``.
    """
    try:
        cache = _read_lkg(lkg_path)
    except Exception:
        cache = {}
    if not isinstance(cache, dict):
        cache = {}
    merged: list[dict] = []
    dirty = False
    for item in ordered:
        try:
            if not isinstance(item, dict):
                merged.append(item)
                continue
            status = item.get("status")
            provider = str(item.get("provider") or "")
            if status == "ok" and provider:
                fresh = dict(item)
                fresh["cached_at"] = probed_at
                fresh["stale"] = False
                try:
                    cache[provider] = dict(fresh)
                except Exception:
                    pass
                dirty = True
                merged.append(fresh)
            elif status in _FAILURE_STATUSES and provider \
                    and provider in cache:
                prior = cache[provider]
                if isinstance(prior, dict):
                    stale_card = dict(prior)
                    stale_card["stale"] = True
                    stale_card["stale_reason"] = item.get("error") \
                        or "probe failed"
                    stale_card["cached_at"] = prior.get("cached_at")
                    merged.append(stale_card)
                    continue
                merged.append(item)
            else:
                if isinstance(item, dict) and "stale" not in item:
                    item["stale"] = False
                merged.append(item)
        except Exception:
            try:
                merged.append(item)
            except Exception:
                pass
    if dirty:
        _write_lkg_atomic(lkg_path, cache)
    return merged


def probe_agent_quotas(providers: tuple[str, ...] | list[str]
                       = DEFAULT_PROVIDERS,
                       timeout_s: float = 25.0,
                       cli_path: str | None = None,
                       lkg_path: object = None) -> dict:
    """Probe all providers in parallel (never raises).

    Returns ``{"probed": ..., "probed_at": ..., "cli_found": ...,
    "providers": [...]}`` and writes it atomically to
    ``/tmp/jvm-ghc-events/agent-quotas.json``.

    Successful probes are additionally saved into the PII-free
    last-known-good cache (``/tmp/jvm-ghc-events/agent-quotas-lkg.json``,
    overrideable via *lkg_path* for tests); failed probes fall back to
    the cached entry with ``stale: True`` when one exists.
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
            "providers": _apply_lkg([
                {**normalize_entry(
                    {"provider": p,
                     "error": {"message": "CodexBarCLI not found"}},
                    provider_fallback=p), "status": "unavailable"}
                for p in wanted
            ], probed_at, lkg_path),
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
        "providers": _apply_lkg(ordered, probed_at, lkg_path),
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
