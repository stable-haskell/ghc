#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Live agent quota probes via ``CodexBarCLI`` plus native PTY fallback (w254).

Queries per-provider usage (``muse``, ``antigravity``, ``claude``, ``codex``,
``grok``) through::

    <cli> usage --format json --web-timeout 8 --provider <p>

and normalizes each provider entry into a compact, deterministic,
privacy-safe dict. **CRITICAL PRIVACY RULE:** ``accountEmail``,
``accountOrganization`` and ``identity`` payloads are stripped and NEVER
appear in the normalized output, the atomic snapshot, or any HTML.

When ``CodexBarCLI`` is missing (or a provider probe fails), each provider
falls back to a native headless PTY ``/usage`` probe (fast print mode where
the CLI offers one, else the interactive TUI driven with ``/usage``
keystrokes under ``pty.openpty`` with a bounded non-blocking read so the
child is reaped cleanly in ~5s), then to the last-known-good cache.
PTY text is parsed for aggregate percentages/resets only; raw TUI text and
emails never enter cards or snapshots.

Only the Python standard library is used. All entry points are fail-closed
and never raise: missing binaries, timeouts, malformed JSON and provider
``error`` objects degrade to ``status`` ``unavailable``/``error`` cards.

Usage::

    python3 scripts/agent_quotas.py [--json | --self-test]
"""

from __future__ import annotations

import concurrent.futures as _futures
import datetime as _dt
import fcntl as _fcntl
import json as _json
import os as _os
import pty as _pty
import re as _re
import select as _select
import shutil as _shutil
import signal as _signal
import subprocess as _subprocess
import sys as _sys
import tempfile as _tempfile
import termios as _termios
import time as _time
from pathlib import Path as _Path

DEFAULT_PROVIDERS = ("muse", "antigravity", "claude", "codex", "grok")

# Note [Agent quota display labels]: short, human-friendly provider names.
# ``antigravity`` renders as ``Antigravity (agy)`` to match the dashboard card.
PROVIDER_LABELS = {
    "muse": "Muse",
    "antigravity": "Antigravity",
    "claude": "Claude",
    "codex": "Codex",
    "grok": "Grok",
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


# Note [Native headless PTY /usage probes (w254)]: ``codexbar`` is the
# primary structured source, but ``grok`` has no codexbar coverage and the
# remaining CLIs only render quota state inside their TUIs. Each provider
# therefore has a bounded native probe: fast non-interactive print mode
# where the CLI offers one (``claude -p /usage`` prints
# ``Current week (all models): 51% used ...``; ``agy -p /usage`` prints
# ``<plan>\\t<window> Limit Remaining\\t<NN>%\\t<ISO>`` TSV rows), else the
# interactive TUI driven under a headless pty with ``/usage`` keystrokes
# (``pty.openpty`` + non-blocking ``select`` reads + an absolute deadline so
# the child is SIGKILLed and reaped cleanly in ~5s). Every PTY entry point
# is fail-closed: slow, missing or unparseable CLIs yield ``None``/error
# cards and degrade to the codexbar card and then the LKG cache, never
# stalling the 180s Cockpit quota daemon. ``AGENT_QUOTAS_NO_PTY=1``
# disables PTY probing; ``AGENT_QUOTAS_PTY_BIN_<PROVIDER>`` overrides the
# CLI binary (tests); ``AGENT_QUOTAS_PTY_TIMEOUT_S`` caps the per-provider
# PTY budget.
_PTY_TIMEOUT_S = 9.0
_PTY_MAX_BYTES = 256 * 1024
_PTY_SEND_DELAY_S = 1.5
# Note [w259 grok/codex PTY tolerance]: the ``grok`` and ``codex`` TUIs start
# noticeably slower than ``muse``/``claude``/``agy`` and swallow a single
# early ``/usage`` keystroke while their splash screen is still painting
# (live ``stale: true, stale_reason: 'pty probe failed or timed out'`` cards
# for grok/codex while the other three providers succeed). Each provider
# therefore gets its own budget/send-delay below; ``grok``/``codex`` tolerate
# a slower boot and re-send ``/usage`` until output settles (See
# _run_headless_pty). Caps stay small so the 180s Cockpit quota daemon never
# stalls: worst case ~14s for one grok probe, still bounded and parallel.
_PTY_PROVIDER_TIMEOUT_S = {
    "grok": 14.0,
    "codex": 12.0,
}
_PTY_PROVIDER_SEND_DELAY_S = {
    "grok": 2.5,
    "codex": 2.0,
}
# Re-send ``/usage`` while the TUI has shown no ``%`` yet (slow-boot splash
# swallowed the first keystrokes); stops resending once output settles or
# less than this many seconds of budget remain.
_PTY_RESEND_INTERVAL_S = 2.5
_PTY_RESEND_TAIL_S = 2.0
# Grace between SIGTERM and SIGKILL when reaping a lingering PTY child.
_PTY_TERM_GRACE_S = 0.5
_PTY_FALLBACK_BIN_DIRS = (
    "/etc/profiles/per-user/angerman/bin",
    "~/.nix-profile/bin",
)
_CODEXBAR_UNSUPPORTED = frozenset({"grok"})

_PTY_PRINT_COMMANDS: dict[str, tuple[str, ...]] = {
    "claude": ("claude", "-p", "/usage"),
    "antigravity": ("agy", "-p", "/usage"),
}

_PTY_TUI_COMMANDS: dict[str, tuple[str, ...]] = {
    "muse": ("muse",),
    "antigravity": ("agy",),
    "claude": ("claude",),
    "codex": ("codex",),
    "grok": ("grok",),
}

_PTY_TUI_SEND = "/usage\r"

_ANSI_CSI_RE = _re.compile(r"\x1b\[[0-9;?]*[a-zA-Z]")
_ANSI_OSC_RE = _re.compile(r"\x1b\][^\x07\x1b]*(?:\x07|\x1b\\)")
_EMAIL_RE = _re.compile(r"[\w.+-]+@[\w.-]+\.[A-Za-z]{2,}")

# ``Weekly limit (SuperGrok Heavy)████░░░░░░40%Resets: December 10, 12:00`` —
# the live ``grok`` TUI dashboard renders plan in parens + unicode block
# progress bar directly before ``<used>%`` + ``Resets: <desc>``, sometimes
# followed by a braille spinner or status bar separator.
_PTY_WEEKLY_PAREN_PLAN_RE = _re.compile(
    r"[Ww]eekly\s+limit\s*\((?P<plan>[^)\n\r]{1,60})\)"
    r"[^\d%\n\r]{0,80}(?P<used>\d+(?:\.\d+)?)\s*%\s*"
    r"[Rr]esets?:?\s*(?P<reset>[^\n\r\u2500-\u259f\u2800-\u28ff]{1,80})")

# ``<Plan words> <used>% Resets: <desc>`` — e.g. the grok TUI
# ``SuperGrok Heavy 39% Resets: December 10, 12:00`` line.
_PTY_PLAN_PERCENT_RESET_RE = _re.compile(
    r"(?P<plan>[A-Za-z][A-Za-z0-9+._-]*"
    r"(?:[ \t]+[A-Za-z][A-Za-z0-9+._-]*){0,2})"
    r"[ \t]+(?P<used>\d+(?:\.\d+)?)\s*%\s*"
    r"[Rr]esets?:?\s*(?P<reset>[^\n\r]{1,80})")

# ``Current week (all models): 51% used · resets Dec 14 at 6:59am``.
_PTY_CLAUDE_WEEK_RE = _re.compile(
    r"Current week\s*\((?P<scope>[^)\n\r]{1,40})\)\s*:\s*"
    r"(?P<used>\d+(?:\.\d+)?)\s*%\s*used\s*"
    r"[·•\-–—|]?\s*resets?\s*(?P<reset>[^\n\r]{1,80})",
    _re.IGNORECASE)

# ``<plan>\\t<window> Limit Remaining\\t<NN>%\\t<ISO>`` (``agy -p /usage``).
_PTY_AGY_TSV_RE = _re.compile(
    r"^(?P<plan>[^\t\r\n]{1,60})\t"
    r"(?P<window>[^\t\r\n]{1,60}?)\s+[Ll]imit [Rr]emaining\t"
    r"(?P<remaining>\d+(?:\.\d+)?)\s*%\t"
    r"(?P<resets>[^\t\r\n]{1,64})\s*$",
    _re.MULTILINE)

# ``Weekly limit remaining 61%`` / ``Weekly limit ... 39% used``.
_PTY_WEEKLY_REMAINING_RE = _re.compile(
    r"[Ww]eekly limit remaining\s+(?P<num>\d+(?:\.\d+)?)\s*%")
_PTY_WEEKLY_USED_RE = _re.compile(
    r"[Ww]eekly limit[^\n\r]{0,80}?(?P<num>\d+(?:\.\d+)?)\s*%\s*"
    r"(?:used|consumed)")


def _pty_enabled() -> bool:
    """True unless PTY probing is explicitly disabled (never raises)."""
    try:
        return _os.environ.get(
            "AGENT_QUOTAS_NO_PTY", "").strip().lower() not in (
            "1", "true", "yes", "on")
    except Exception:
        return True


def _pty_budget_s(timeout_s: object, provider: str = "") -> float:
    """Per-provider PTY budget in seconds (never raises).

    ``min(caller timeout, provider cap)`` clamped to ``[1.0, 30.0]``;
    ``grok``/``codex`` get the roomier w259 caps, the rest share the
    default. Overridable via ``AGENT_QUOTAS_PTY_TIMEOUT_S`` for tests.
    """
    try:
        override = _os.environ.get("AGENT_QUOTAS_PTY_TIMEOUT_S", "")
        if override.strip():
            return max(0.5, min(30.0, float(override)))
    except (TypeError, ValueError):
        pass
    try:
        cap = _PTY_PROVIDER_TIMEOUT_S.get(str(provider or "").lower(),
                                          _PTY_TIMEOUT_S)
    except Exception:
        cap = _PTY_TIMEOUT_S
    try:
        return max(1.0, min(float(timeout_s), cap))  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return cap


def _pty_send_delay_s(provider: str = "") -> float:
    """Initial ``/usage`` keystroke delay for a provider (never raises)."""
    try:
        return max(0.0, float(_PTY_PROVIDER_SEND_DELAY_S.get(
            str(provider or "").lower(), _PTY_SEND_DELAY_S)))
    except (TypeError, ValueError):
        return _PTY_SEND_DELAY_S


def _resolve_pty_cmd(provider: str,
                     cmd: tuple[str, ...]) -> tuple[str, ...] | None:
    """Resolve a PTY probe command to an executable argv (never raises).

    Honors ``AGENT_QUOTAS_PTY_BIN_<PROVIDER>`` overrides (tests), else
    ``PATH`` lookup. Returns ``None`` when the binary is missing.
    """
    try:
        key = ("AGENT_QUOTAS_PTY_BIN_"
               + _re.sub(r"[^A-Za-z0-9]", "_", provider).upper())
        override = _os.environ.get(key, "").strip()
        if override:
            override = _expand_headless_path(override)
            if _os.path.isfile(override) and _os.access(override, _os.X_OK):
                return (override,) + tuple(cmd[1:])
            return None
        found = _shutil.which(cmd[0])
        if not found:
            # Note [w259 launchd fallback bindirs]: launchd/headless
            # daemons run with a minimal ``PATH`` (and sometimes no
            # ``HOME`` at all, which makes ``~`` expansion a no-op), so
            # resolve the per-user profile bindirs explicitly with a
            # headless-safe home lookup instead of bare ``expanduser``.
            for bindir in _PTY_FALLBACK_BIN_DIRS:
                cand = _Path(_expand_headless_path(bindir)) / cmd[0]
                try:
                    usable = cand.is_file() and _os.access(
                        str(cand), _os.X_OK)
                except (OSError, ValueError):
                    usable = False
                if usable:
                    found = str(cand)
                    break
        if not found:
            return None
        return (found,) + tuple(cmd[1:])
    except Exception:
        return None


def _expand_headless_path(path: str) -> str:
    """Expand ``~`` without relying on ``HOME`` (never raises).

    ``Path.expanduser`` is a no-op when ``HOME`` is unset (typical for
    launchd agents), which silently disables the per-user profile fallback
    bindirs. Fall back to the password database, then the well-known
    macOS home for this fleet, so
    ``/etc/profiles/per-user/angerman/bin/...`` and
    ``~/.nix-profile/bin`` resolve cleanly in headless environments.
    """
    try:
        text = str(path or "")
    except Exception:
        return ""
    if not text.startswith("~"):
        return text
    try:
        expanded = _os.path.expanduser(text)
    except Exception:
        expanded = text
    if not expanded.startswith("~"):
        return expanded
    home = ""
    try:
        home = (_os.environ.get("HOME") or "").strip()
    except Exception:
        home = ""
    if not home:
        try:
            import pwd as _pwd
            home = str(_pwd.getpwuid(_os.getuid()).pw_dir or "")
        except Exception:
            home = ""
    if not home:
        home = "/Users/angerman"
    try:
        if text == "~":
            return home
        if text.startswith("~/"):
            return home + text[1:]
    except Exception:
        pass
    return text


# Lone ESC charset selects (``ESC ( B`` / ``ESC ) 0``), ``ESC 7/8/M/E``
# save/restore/cursor motions and single-character CSI (``\x9b``) are not
# ``ESC [`` sequences but show up in slow TUI dumps (grok/codex splash).
_ANSI_ESC_SIMPLE_RE = _re.compile(r"\x1b[()][0-9A-B]|\x1b[=>MEH789c]")
_ANSI_C1_CSI_RE = _re.compile(r"\x9b[0-9;?]*[a-zA-Z]")


def _strip_pty_text(raw: bytes) -> str:
    """Decode PTY bytes and strip ANSI/OSC/control sequences (never raises).

    Carriage returns become newlines first so ``\\r``-overwritten progress
    bars (``39%\\r40%``) survive as separate parseable lines instead of one
    fused blob; braille spinners and box-drawing residue are kept (the
    weekly parsers already skip them) while ESC/CSI/OSC/C1 noise goes.
    """
    try:
        text = raw.decode("utf-8", "replace")
    except Exception:
        return ""
    try:
        text = _ANSI_OSC_RE.sub("", text)
        text = _ANSI_CSI_RE.sub("", text)
        text = _ANSI_C1_CSI_RE.sub("", text)
        text = _ANSI_ESC_SIMPLE_RE.sub("", text)
        text = text.replace("\r\n", "\n").replace("\r", "\n")
        text = _re.sub(r"[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]", "", text)
    except Exception:
        pass
    return text


def _reap_pty_child(proc: object) -> None:
    """Terminate and reap a PTY child process (never raises, no zombies).

    Sends ``SIGTERM`` to the child's process group first so slow TUIs
    (grok/codex) exit gracefully, escalates to ``SIGKILL`` after a short
    grace, and always ``wait()``s so no zombie PTY child lingers — even
    when the child already exited on its own (``poll``/``wait`` reaps it).
    File descriptors are owned by the caller.
    """
    try:
        poll = getattr(proc, "poll", None)
        if not callable(poll):
            return
        try:
            alive = proc.poll() is None  # type: ignore[union-attr]
        except Exception:
            alive = True
        if alive:
            try:
                _os.killpg(int(proc.pid), _signal.SIGTERM)  # type: ignore[union-attr]
            except (OSError, ProcessLookupError, TypeError, ValueError):
                try:
                    proc.terminate()  # type: ignore[union-attr]
                except Exception:
                    pass
            try:
                proc.wait(timeout=_PTY_TERM_GRACE_S)  # type: ignore[union-attr]
            except Exception:
                try:
                    try:
                        _os.killpg(int(proc.pid),  # type: ignore[union-attr]
                                   _signal.SIGKILL)
                    except (OSError, ProcessLookupError,
                            TypeError, ValueError):
                        proc.kill()  # type: ignore[union-attr]
                except Exception:
                    pass
                try:
                    proc.wait(timeout=2.0)  # type: ignore[union-attr]
                except Exception:
                    pass
        else:
            try:
                proc.wait(timeout=2.0)  # type: ignore[union-attr]
            except Exception:
                pass
    except Exception:
        pass


def _run_headless_pty(argv: tuple[str, ...] | list[str],
                     send_text: str | None = None,
                     timeout_s: float = _PTY_TIMEOUT_S,
                     send_delay_s: float | None = None) -> str:
    """Run *argv* under a headless pty and capture output (never raises).

    Uses ``pty.openpty`` with an 80x24 window, non-blocking ``select`` reads,
    and an absolute deadline; the child runs in its own session and is
    SIGTERMed, then SIGKILLed, and reaped (See _reap_pty_child) so this
    returns cleanly within budget and leaves no zombie PTY children and no
    open fds behind. The ``send_text`` keystrokes (``/usage``) go out after
    *send_delay_s* and are re-sent while the TUI shows no ``%`` yet, so a
    slow-boot splash that swallows the first keystrokes (grok/codex) still
    settles. Returns ``""`` on any failure (missing pty, spawn error,
    timeout with no output). Raw output is ANSI-stripped; callers must
    parse, never echo.
    """
    try:
        budget = max(0.5, min(30.0, float(timeout_s)))  # type: ignore[arg-type]
    except (TypeError, ValueError):
        budget = _PTY_TIMEOUT_S
    try:
        first_delay = max(0.0, float(send_delay_s)
                          if send_delay_s is not None
                          else _PTY_SEND_DELAY_S)
    except (TypeError, ValueError):
        first_delay = _PTY_SEND_DELAY_S
    try:
        master, slave = _pty.openpty()
    except Exception:
        return ""
    proc = None
    try:
        try:
            import struct as _struct
            _fcntl.ioctl(slave, _termios.TIOCSWINSZ,
                         _struct.pack("HHHH", 24, 100, 0, 0))
        except Exception:
            pass
        try:
            proc = _subprocess.Popen(
                [str(a) for a in argv],
                stdin=slave, stdout=slave, stderr=slave,
                close_fds=True, start_new_session=True)
        except Exception:
            return ""
        finally:
            try:
                _os.close(slave)
            except OSError:
                pass
        try:
            _os.set_blocking(master, False)
        except Exception:
            pass
        chunks: list[bytes] = []
        total = 0
        saw_percent = send_text is None
        deadline = _time.monotonic() + budget
        next_send_at = _time.monotonic() + first_delay
        # Settle break: once a ``%`` reading arrived and the child goes
        # quiet for a moment, the TUI has settled — no need to hold the
        # full budget while a lingering TUI idles (keeps the 180s daemon
        # snappy and responders reaped promptly).
        last_data_at = _time.monotonic()
        while True:
            now = _time.monotonic()
            if now >= deadline:
                break
            # (Re-)send ``/usage`` once the TUI had time to boot, and keep
            # re-sending while it shows no ``%`` yet: slow grok/codex
            # splashes swallow the first keystrokes. Stop resending in the
            # tail so the last output can settle before the deadline.
            if (send_text is not None and now >= next_send_at
                    and now + _PTY_RESEND_TAIL_S < deadline
                    and not saw_percent):
                try:
                    _os.write(master, send_text.encode(  # type: ignore[union-attr]
                        "utf-8", "replace"))
                except OSError:
                    pass
                next_send_at = now + _PTY_RESEND_INTERVAL_S
            wait = min(0.25, max(0.0, deadline - now))
            try:
                ready, _, _ = _select.select([master], [], [], wait)
            except (OSError, ValueError):
                break
            if not ready:
                try:
                    alive = proc.poll() is None
                except Exception:
                    alive = True
                if not alive:
                    break
                if saw_percent and (now - last_data_at) > 1.0:
                    break
                continue
            try:
                chunk = _os.read(master, 65536)
            except (OSError, BlockingIOError):
                try:
                    alive = proc.poll() is None
                except Exception:
                    alive = True
                if not alive:
                    break
                continue
            if not chunk:
                try:
                    alive = proc.poll() is None
                except Exception:
                    alive = True
                if not alive:
                    break
                continue
            chunks.append(chunk)
            total += len(chunk)
            last_data_at = _time.monotonic()
            if not saw_percent and b"%" in chunk:
                saw_percent = True
            if total >= _PTY_MAX_BYTES:
                break
        return _strip_pty_text(b"".join(chunks))
    except Exception:
        return ""
    finally:
        # Graceful SIGTERM first, SIGKILL escalation, always reaped; then
        # the master fd is closed so neither zombies nor fds linger.
        try:
            if proc is not None:
                _reap_pty_child(proc)
        except Exception:
            pass
        try:
            _os.close(master)
        except (OSError, NameError):
            pass


def _pty_window(used_pct: float, reset_desc: str = "",
                resets_at: str = "", name: str = "Weekly",
                window_minutes: float = 10080.0) -> dict | None:
    """Build one PTY-derived window via the shared normalizer (never raises)."""
    try:
        node = {"usedPercent": used_pct,
                "resetsAt": resets_at,
                "resetDescription": reset_desc,
                "windowMinutes": window_minutes}
        return _window_entry(name, node)
    except Exception:
        return None


def parse_pty_usage(provider: str, text: object) -> dict:
    """Parse headless PTY ``/usage`` text into a normalized card.

    Never raises and never leaks PII: emails are scrubbed before parsing
    and the card is constructed only from matched percentages, reset
    strings and short plan tokens — raw TUI text is never echoed into the
    card, the snapshot, or HTML. Unparseable/empty text yields an ``error``
    card (callers keep the codexbar card and LKG fallback).
    """
    try:
        prov = str(provider or "").strip().lower()
    except Exception:
        prov = ""
    label = PROVIDER_LABELS.get(prov, prov.capitalize() if prov else "")
    try:
        scrubbed = _EMAIL_RE.sub("", str(text or ""))
    except Exception:
        scrubbed = ""
    windows: list[dict] = []
    seen: dict[str, int] = {}
    plan = ""

    def _clean_reset(text: str) -> str:
        """Collapse whitespace, trim spinner residue (never raises)."""
        try:
            collapsed = " ".join(str(text or "").split())
            return _re.sub(r"[\u2800-\u28ff\u2500-\u259f\s]+$", "",
                           collapsed).strip()
        except Exception:
            try:
                return " ".join(str(text or "").split())
            except Exception:
                return ""

    def _add(entry: dict | None) -> None:
        # Last match wins per window name: TUIs repaint the same line as
        # output settles (``39%`` splash, then the real ``40%``), so the
        # later (settled) reading replaces the earlier one in place.
        if not isinstance(entry, dict):
            return
        key = str(entry.get("name", ""))
        if key in seen:
            try:
                windows[seen[key]] = entry
            except (IndexError, KeyError):
                windows.append(entry)
                seen[key] = len(windows) - 1
            return
        seen[key] = len(windows)
        windows.append(entry)

    try:
        for match in _PTY_AGY_TSV_RE.finditer(scrubbed):
            try:
                remaining = float(match.group("remaining"))
            except (TypeError, ValueError):
                continue
            title = " ".join(str(match.group("window")).split())
            resets = _clean_reset(match.group("resets"))
            if resets.startswith("1970-"):
                # Epoch-zero reset clock = no live quota data behind this
                # row (e.g. the ``Claude and GPT models`` filler); emitting
                # it as ``used 0.0%`` would fake a full quota and clobber
                # the genuine window under last-wins settling. Skip it.
                continue
            lowered = title.lower()
            if "weekly" in lowered or "week" in lowered:
                minutes = 10080.0
                name = "Weekly" if "gemini" in lowered or not title \
                    else title[:60]
            elif "five" in lowered or "5-hour" in lowered or "5 hour" in lowered:
                minutes = 300.0
                name = title[:60] or "5-hour"
            else:
                minutes = 0.0
                name = title[:60] or "Limit"
            used = max(0.0, min(100.0, 100.0 - remaining))
            _add(_pty_window(used, "", resets, name, minutes))
            if not plan:
                plan = _clean_str(match.group("plan"), 80)
        for match in _PTY_CLAUDE_WEEK_RE.finditer(scrubbed):
            try:
                used = max(0.0, min(100.0, float(match.group("used"))))
            except (TypeError, ValueError):
                continue
            scope = " ".join(str(match.group("scope")).split()).lower()
            name = "Weekly" if scope == "all models" else (scope.title()
                                                           or "Weekly")
            reset = _clean_reset(match.group("reset"))
            _add(_pty_window(used, reset, "", name, 10080.0))
        for match in _PTY_WEEKLY_PAREN_PLAN_RE.finditer(scrubbed):
            raw_plan = " ".join(str(match.group("plan")).split())
            if "@" in raw_plan:
                continue
            try:
                used = max(0.0, min(100.0, float(match.group("used"))))
            except (TypeError, ValueError):
                continue
            reset = _clean_reset(match.group("reset"))
            _add(_pty_window(used, reset, "", "Weekly", 10080.0))
            if not plan:
                plan = _clean_str(raw_plan, 80)
        for match in _PTY_PLAN_PERCENT_RESET_RE.finditer(scrubbed):
            raw_plan = " ".join(str(match.group("plan")).split())
            if "@" in raw_plan:
                continue
            try:
                used = max(0.0, min(100.0, float(match.group("used"))))
            except (TypeError, ValueError):
                continue
            # Skip lines already claimed by the Claude-week pattern.
            line_start = scrubbed.rfind("\n", 0, match.start()) + 1
            prefix = scrubbed[line_start:match.start()]
            if "Current week" in prefix:
                continue
            reset = _clean_reset(match.group("reset"))
            lowered_plan = raw_plan.lower()
            name = ("Weekly" if "weekly" in lowered_plan
                    else raw_plan[:60] or "Usage")
            _add(_pty_window(used, reset, "", name, 10080.0))
            if not plan and name != "Weekly":
                plan = _clean_str(raw_plan, 80)
        if "Weekly" not in seen:
            weekly_match = _PTY_WEEKLY_REMAINING_RE.search(scrubbed)
            if weekly_match:
                try:
                    remaining = float(weekly_match.group("num"))
                    _add(_pty_window(max(0.0, min(100.0, 100.0 - remaining)),
                                     "", "", "Weekly", 10080.0))
                except (TypeError, ValueError):
                    pass
            else:
                used_match = _PTY_WEEKLY_USED_RE.search(scrubbed)
                if used_match:
                    try:
                        _add(_pty_window(max(0.0, min(
                            100.0, float(used_match.group("num")))),
                            "", "", "Weekly", 10080.0))
                    except (TypeError, ValueError):
                        pass
    except Exception:
        pass
    if not windows:
        return normalize_entry(
            {"provider": prov,
             "error": {"message": "unparseable pty output"}},
            provider_fallback=prov)
    card = {
        "provider": prov,
        "label": label,
        "status": "ok",
        "error": None,
        "plan": plan,
        "windows": windows,
        "pace": "",
        "updated_at": _utc_now_iso(),
        "stale": False,
    }
    return attach_weekly_meta(card)


def _probe_pty(provider: str, timeout_s: float = 15.0) -> dict | None:
    """Probe one provider via native headless PTY ``/usage`` (never raises).

    Tries fast print mode first (``claude``/``antigravity``), then the
    interactive TUI with ``/usage`` keystrokes. ``grok``/``codex`` get a
    roomier budget and later, repeated keystrokes for their slow-boot TUIs
    (See _pty_budget_s). Returns the normalized ``ok`` card, or ``None``
    when PTY probing is disabled, the binary is missing, the child times
    out silently, or nothing parses — callers then keep the codexbar card
    (and the LKG fallback below it).
    """
    try:
        prov = str(provider or "").strip().lower()
    except Exception:
        return None
    if not prov or not _pty_enabled():
        return None
    try:
        budget = _pty_budget_s(timeout_s, prov)
    except Exception:
        budget = _PTY_TIMEOUT_S
    try:
        send_delay = _pty_send_delay_s(prov)
    except Exception:
        send_delay = _PTY_SEND_DELAY_S
    candidates: list[tuple[bool, tuple[str, ...]]] = []
    try:
        if prov in _PTY_PRINT_COMMANDS:
            candidates.append((False, _PTY_PRINT_COMMANDS[prov]))
        if prov in _PTY_TUI_COMMANDS:
            candidates.append((True, _PTY_TUI_COMMANDS[prov]))
    except Exception:
        return None
    for interactive, cmd in candidates:
        try:
            resolved = _resolve_pty_cmd(prov, cmd)
        except Exception:
            continue
        if resolved is None:
            continue
        try:
            text = _run_headless_pty(
                resolved, _PTY_TUI_SEND if interactive else None, budget,
                send_delay if interactive else 0.0)
        except Exception:
            continue
        if not text or not text.strip():
            continue
        try:
            card = parse_pty_usage(prov, text)
        except Exception:
            continue
        try:
            if (isinstance(card, dict) and card.get("status") == "ok"
                    and card.get("windows")):
                return card
        except Exception:
            continue
    return None


def _utc_now_iso() -> str:
    try:
        return _dt.datetime.now(_dt.timezone.utc).isoformat(
            timespec="seconds").replace("+00:00", "Z")
    except Exception:
        return ""


def _probe_codexbar(cli: str, provider: str,
                    timeout_s: float = 15.0) -> dict:
    """Probe one provider via CodexBarCLI (never raises)."""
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


def _probe_one(cli: str, provider: str,
               timeout_s: float = 15.0) -> dict:
    """Probe one provider: codexbar first (where supported), then native PTY.

    A successful codexbar card (``status == "ok"`` with windows) is
    returned directly. Providers without codexbar support (``grok``)
    skip CodexBarCLI entirely and go straight to native headless PTY
    ``/usage``. Other failures fall back to native PTY and then LKG.
    """
    prov = str(provider or "").strip().lower()
    if prov in _CODEXBAR_UNSUPPORTED:
        try:
            pty_card = _probe_pty(prov, timeout_s)
        except Exception:
            pty_card = None
        if (isinstance(pty_card, dict)
                and pty_card.get("status") == "ok"
                and pty_card.get("windows")):
            return pty_card
        return normalize_entry(
            {"provider": prov,
             "error": {"message": "pty probe failed or timed out"}},
            provider_fallback=prov)
    try:
        card = _probe_codexbar(cli, provider, timeout_s)
    except Exception as exc:
        card = normalize_entry(
            {"provider": provider,
             "error": {"message": "probe failed: %s" % exc}},
            provider_fallback=provider)
    try:
        codex_ok = (isinstance(card, dict)
                    and card.get("status") == "ok"
                    and bool(card.get("windows")))
    except Exception:
        codex_ok = False
    if codex_ok:
        return card
    try:
        pty_card = _probe_pty(provider, timeout_s)
    except Exception:
        pty_card = None
    try:
        if (isinstance(pty_card, dict)
                and pty_card.get("status") == "ok"
                and pty_card.get("windows")):
            return pty_card
    except Exception:
        pass
    return card


def _unavailable_card(provider: str, message: str) -> dict:
    """Build an ``unavailable`` card for a provider (never raises)."""
    try:
        return {**normalize_entry(
            {"provider": provider, "error": {"message": message}},
            provider_fallback=provider), "status": "unavailable"}
    except Exception:
        return {"provider": str(provider or ""), "label": "",
                "status": "unavailable", "error": message, "plan": "",
                "windows": [], "pace": "", "updated_at": "",
                "stale": False, "weekly": None}


def _probe_pty_guarded(provider: str, timeout_s: float) -> dict | None:
    """PTY probe returning only usable ``ok`` cards (never raises)."""
    try:
        card = _probe_pty(provider, timeout_s)
    except Exception:
        return None
    try:
        if (isinstance(card, dict) and card.get("status") == "ok"
                and card.get("windows")):
            return card
    except Exception:
        pass
    return None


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

    Each provider is probed via CodexBarCLI first, then via the native
    headless PTY ``/usage`` probe (short per-provider budget); failures
    fall back to the LKG cache with ``stale: True``.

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
        # No CodexBarCLI: attempt native headless PTY /usage probes in
        # parallel (each bounded by its own short budget), then LKG.
        pty_results: dict[str, dict] = {}
        try:
            no_pty_workers = max(1, min(6, len(wanted)))
            with _futures.ThreadPoolExecutor(
                    max_workers=no_pty_workers) as pool:
                future_map = {pool.submit(
                    _probe_pty_guarded, p, timeout_s): p for p in wanted}
                for fut in _futures.as_completed(
                        future_map,
                        timeout=max(1.0, float(timeout_s)) + 5.0):
                    prov = future_map[fut]
                    try:
                        card = fut.result(timeout=5.0)
                    except Exception:
                        card = None
                    if card is not None:
                        pty_results[prov] = card
        except Exception:
            pass
        ordered_fallback: list[dict] = []
        for prov in wanted:
            item = pty_results.get(prov)
            if item is None:
                item = _unavailable_card(prov, "CodexBarCLI not found")
            ordered_fallback.append(item)
        any_ok = any(isinstance(item, dict)
                     and item.get("status") == "ok"
                     for item in ordered_fallback)
        result = {
            "probed": bool(any_ok),
            "probed_at": probed_at,
            "cli_found": False,
            "providers": _apply_lkg(ordered_fallback, probed_at, lkg_path),
        }
        _write_snapshot_atomic(result)
        return result
    workers = max(1, min(6, len(wanted)))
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


def self_test(timeout_s: float = 10.0) -> dict:
    """Probe all providers and summarize health as JSON (never raises).

    Emits the exact ``cockpit_server`` quota-snapshot schema (``probed``,
    ``probed_at``, ``cli_found``, ``providers`` with per-provider
    ``provider``/``label``/``status``/``error``/``plan``/``windows``/
    ``pace``/``updated_at``/``stale``/``weekly`` cards) plus a ``self_test``
    summary (``ok`` + per-provider statuses). Powers ``--self-test`` and
    stays byte-shape compatible with the snapshot ``cockpit_server``
    consumes, so Cockpit never chokes on a missing/timed-out CLI.
    """
    try:
        result = probe_agent_quotas(timeout_s=timeout_s)
    except Exception:
        result = {"probed": False, "probed_at": _utc_now_iso(),
                  "cli_found": False, "providers": []}
    if not isinstance(result, dict):
        result = {"probed": False, "probed_at": _utc_now_iso(),
                  "cli_found": False, "providers": []}
    try:
        providers = result.get("providers")
        if not isinstance(providers, list):
            providers = []
        by_status = {}
        for card in providers:
            if isinstance(card, dict):
                by_status[str(card.get("provider") or "?")] = str(
                    card.get("status") or "?")
        summary = {"ok": bool(result.get("probed")),
                   "cli_found": bool(result.get("cli_found")),
                   "providers": by_status}
    except Exception:
        summary = {"ok": False, "cli_found": False, "providers": {}}
    try:
        result = dict(result)
        result["self_test"] = summary
    except Exception:
        pass
    return result


def main(argv: list[str] | None = None) -> int:
    """CLI entrypoint for manual testing (never raises)."""
    args = list(_sys.argv[1:] if argv is None else argv)
    as_json = "--json" in args
    want_self_test = "--self-test" in args
    if want_self_test:
        try:
            result = self_test()
        except Exception:
            result = {"probed": False, "probed_at": _utc_now_iso(),
                      "cli_found": False, "providers": [],
                      "self_test": {"ok": False}}
        try:
            print(_json.dumps(result, indent=2, sort_keys=True))
        except Exception:
            print("{}")
        try:
            return 0 if result.get("self_test", {}).get("ok") else 1
        except Exception:
            return 1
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
