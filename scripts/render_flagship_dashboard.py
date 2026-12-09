#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Flagship Applications dashboard (Lane 56).

Reads ``docs/reports/flagship-apps-status.json`` (written by
``scripts/run_flagship_apps_matrix.py --check``, including its per-(app,
variant) ``targets`` telemetry matrix) plus the evidence files it pins
on disk, and renders three deterministic, zero-LLM, fully offline
artifacts:

- ``docs/reports/flagship-dashboard.html`` (self-contained, inline CSS/JS)
- ``docs/reports/flagship-dashboard.json`` (machine-readable snapshot)
- ``docs/reports/FLAGSHIP-DASHBOARD.md`` (human-readable summary table)

Only the Python standard library is used. Canonical variant columns come
from ``scripts/compiler_variants.py`` (keys, short labels, hover
descriptions); this module defines no duplicate variant registry. Every
number shown was recorded by a real sampled build
(``scripts/flagship_telemetry.py``); targets with no recorded run render
an honest ``PENDING`` / ``NOT YET RUN`` with empty samples, never
fabricated telemetry (``INV-TEST-002``).

Usage::

    python3 scripts/render_flagship_dashboard.py
    python3 scripts/render_flagship_dashboard.py --check

Visual style matches the sibling dashboards exactly: the shared palette,
``scrollbar-gutter: stable``, ``max-width: 1440px`` and ``ghc_jvm_theme``
Moon/Sun toggle come from ``scripts/dashboard_chrome.py``. The cockpit
nav is rendered by a local helper with the identical pixel-locked
``.cockpit-nav-wrap`` / ``.cockpit-nav`` geometry (the shared helper only
accepts the 4 original dashboard ids, and the 5th Flagship tab lands
after the sibling lane merges).
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import html
import json
import math
import re
from pathlib import Path

try:
    from scripts.dashboard_chrome import (
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from dashboard_chrome import (
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )

try:
    from scripts.compiler_variants import (
        VARIANT_ORDER as _VARIANT_ORDER,
        variant_dicts as _variant_dicts,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from compiler_variants import (
        VARIANT_ORDER as _VARIANT_ORDER,
        variant_dicts as _variant_dicts,
    )

try:
    from scripts.check_dashboard_js import (
        lint_html_js as _lint_html_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    try:
        from check_dashboard_js import (
            lint_html_js as _lint_html_js,
        )
    except ImportError:
        _lint_html_js = None  # type: ignore[assignment]


# Note [Dashboard JS lint gate]: every rendered dashboard carries inline
# JavaScript (early theme restore, Moon/Sun toggle, chart hover tooltips,
# details expand-on-hash). A stray brace kills all of it at runtime, so
# --check lints the final HTML with the external node parser (See
# scripts/check_dashboard_js.py, INV-QUAL-002) and any syntax error fails
# the gate immediately.
def check_inline_js(html_text: str,
                    label: str = "flagship-dashboard.html") -> list[str]:
    """Lint inline ``<script>`` blocks; [] means valid (or no linter)."""
    if _lint_html_js is None:
        return []
    try:
        return list(_lint_html_js(html_text, label=label))
    except Exception as exc:  # fail closed: a crashing lint is a problem
        return [f"{label}: JS lint crashed: {exc}"]

REPO = Path(__file__).resolve().parents[1]

STATUS_REL = Path("docs/reports/flagship-apps-status.json")
WAVE1_REL = Path("docs/reports/flagships_wave1.json")
HTML_REL = Path("docs/reports/flagship-dashboard.html")
MD_REL = Path("docs/reports/FLAGSHIP-DASHBOARD.md")
JSON_REL = Path("docs/reports/flagship-dashboard.json")

SCHEMA_VERSION = 2

# The nine flagship applications, in canonical display order.
EXPECTED_APPS = (
    "cabal-install", "ghcup", "pandoc", "simplex-chat", "cardano-node",
    "alex", "happy", "hscolour", "ShellCheck",
)

# Canonical build-target columns: imported, never redefined here.
VARIANT_ORDER: tuple[str, ...] = tuple(_VARIANT_ORDER)
_VARIANT_META: dict[str, dict[str, str]] = {
    v["key"]: v for v in _variant_dicts() if isinstance(v, dict)}

# Display statuses for a per-(app, variant) target cell.
# Note [No PASS promotion (INV-TEST-001/003)]: the real matrix
# (``scripts/run_flagship_apps_matrix.py`` ``ALLOWED_TARGET_STATUS``)
# only ever emits PROBED / FAIL / BLOCKED / PENDING — a toolchain
# availability probe is the strongest per-cell claim, never a full
# upstream executable build. ``PASS`` is therefore not a displayable
# status: any raw ``PASS`` record is refused in ``_normalize_target``
# (PENDING with empty samples plus a refusal note).
TARGET_CLASSES = {
    "PROBED": "blue",
    "FAIL": "red",
    "BLOCKED": "amber",
    "PENDING": "slate",
}

# Build products pinned per app: (repo-relative path, kind label). These
# mirror the evidence map in ``scripts/run_flagship_apps_matrix.py``
# (APPS ``evidence`` entries); each file is stated on disk with its real
# size and SHA-256, or reported missing (never fabricated).
EVIDENCE: dict[str, list[tuple[str, str]]] = {
    "cabal-install": [
        ("docs/reports/ECO-CABAL-INSTALL.md", "report"),
        ("scripts/eco_cabal_install.py", "driver script"),
    ],
    "ghcup": [
        ("docs/reports/ECO-GHCUP.md", "report"),
        ("scripts/eco_ghcup.py", "driver script"),
    ],
    "pandoc": [
        ("docs/reports/ECO-PANDOC.md", "report"),
        ("scripts/eco_pandoc.py", "driver script"),
    ],
    "simplex-chat": [
        ("scripts/eco_simplex_chat.py", "driver script"),
    ],
    "cardano-node": [
        ("scripts/eco_cardano_node.py", "driver script"),
    ],
    "alex": [
        ("native-hs/driver/DemoHighlightsPins.hs", "driver script"),
    ],
    "happy": [
        ("native-hs/driver/DemoHighlightsPins.hs", "driver script"),
    ],
    "hscolour": [
        ("native-hs/driver/DemoHighlightsPins.hs", "driver script"),
    ],
    "ShellCheck": [
        ("native-hs/driver/DemoHighlightsPins.hs", "driver script"),
    ],
}

MATRIX_CHECK = "python3 scripts/run_flagship_apps_matrix.py --check"

# Per-app reproduction command shown in each dossier.
CHECK_CMD: dict[str, str] = {
    "cabal-install": "python3 scripts/eco_cabal_install.py --check",
    "ghcup": "python3 scripts/eco_ghcup.py --check",
    "pandoc": "python3 scripts/eco_pandoc.py --check",
    "simplex-chat": "python3 scripts/eco_simplex_chat.py --check",
    "cardano-node": "python3 scripts/eco_cardano_node.py --check",
    "alex": MATRIX_CHECK,
    "happy": MATRIX_CHECK,
    "hscolour": MATRIX_CHECK,
    "ShellCheck": MATRIX_CHECK,
}

# Emoji / pictograph guard: fail --check when any of these appear in output.
_EMOJI_RE = re.compile(
    "["
    "\U0001F000-\U0001FAFF"
    "\u2600-\u27BF"
    "\u2B00-\u2BFF"
    "\uFE0F"
    "\u200D"
    "]"
)
_EXTERNAL_TAG_RE = re.compile(
    r"<(?:link[^>]+href|script[^>]+src)\s*=\s*[\"']https?://", re.IGNORECASE
)
# Note [B3 hoisted slug pattern]: ``_target_anchor`` runs per app, so the
# separator-collapse pattern compiles once instead of per call.
_SLUG_RE = re.compile(r"[^a-zA-Z0-9]+")


def _esc(text: object) -> str:
    return html.escape(str(text), quote=True)


def _load_json(path: Path) -> dict | None:
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None
    return data if isinstance(data, dict) else None


def _human_size(n: int) -> str:
    units = ("B", "KiB", "MiB", "GiB")
    size = float(n)
    for unit in units:
        if size < 1024 or unit == units[-1]:
            return f"{size:.1f} {unit}" if unit != "B" else f"{n} B"
        size /= 1024.0
    return f"{n} B"


def _finite_nonneg(value: object) -> float | None:
    """Return ``value`` as a float when finite and >= 0, else ``None``."""
    if isinstance(value, bool):
        return None
    if isinstance(value, (int, float)) and math.isfinite(float(value)):
        if float(value) >= 0:
            return float(value)
    return None


def _file_identity(path: Path) -> tuple[int, str] | None:
    """Return (size_bytes, sha256_hex) for a file, or None when unreadable."""
    try:
        digest = hashlib.sha256()
        size = 0
        with open(path, "rb") as fh:
            for chunk in iter(lambda: fh.read(65536), b""):
                digest.update(chunk)
                size += len(chunk)
        return (size, digest.hexdigest())
    except OSError:
        return None


def collect_products(repo: Path, app_name: str) -> list[dict]:
    """Stat pinned evidence files; missing files stay missing (never stubbed)."""
    products: list[dict] = []
    for rel, kind in EVIDENCE.get(app_name, []):
        ident = _file_identity(repo / rel)
        if ident is None:
            products.append({
                "path": rel, "kind": kind, "present": False,
                "size_bytes": None, "size_human": "missing",
                "sha_prefix": "missing", "sha_full": "",
                "verifier": "not built locally",
            })
        else:
            size, sha = ident
            products.append({
                "path": rel, "kind": kind, "present": True,
                "size_bytes": size, "size_human": _human_size(size),
                "sha_prefix": sha[:12], "sha_full": sha,
                "verifier": "present on disk, SHA-256 pinned",
            })
    return products


def _build_verdict(raw_status: object) -> tuple[str, str]:
    """Map recorded status to (pill text, pill class), fail closed."""
    if raw_status == "probed-pass":
        return ("PROBE_PASS", "green")
    if raw_status == "driver-evidence":
        return ("PROBE_PASS (driver)", "amber")
    if raw_status == "fail":
        return ("FAIL", "red")
    return ("UNRUN", "slate")


def _scope_badge(kind: object) -> tuple[str, str]:
    """Strictly truthful scope: the matrix builds probe kernels and library
    drivers only, so no app may ever claim Full Upstream here."""
    if kind == "live-probe":
        return ("Probe Closure", "blue")
    if kind == "library-driver":
        return ("Admission Evidence", "amber")
    return ("Unknown scope", "slate")


def _normalize_target(app_name: str, key: str, raw: object) -> dict:
    """Normalize one raw target record; malformed input degrades to PENDING.

    Strict honesty rule: anything that is not a well-formed executed
    record renders ``PENDING`` with empty ``samples`` and ``None`` peaks,
    never zeros-as-data and never invented samples.
    """
    meta = _VARIANT_META.get(key, {})
    base = {
        "app": app_name,
        "variant": key,
        "label": meta.get("label", key),
        "short_label": meta.get("short_label", key),
        "description": meta.get("description", ""),
    }
    pending = dict(base, status="PENDING",
                   status_class=TARGET_CLASSES["PENDING"],
                   wall_seconds=None, peak_rss_mb=None, avg_cpu_pct=None,
                   peak_cpu_pct=None, samples=[], truncated=False,
                   build={"command": [], "exit_code": None,
                          "timed_out": False, "stdout": "", "stderr": ""},
                   tests={"command": [], "exit_code": None, "passed": 0,
                          "failed": 0, "total": 0, "stdout": "", "stderr": ""},
                   products=[], product_bytes=0,
                   note=("No build telemetry recorded yet for this target."),
                   invalid=False)
    if not isinstance(raw, dict):
        return pending
    status = str(raw.get("status", "PENDING")).upper()
    if status not in TARGET_CLASSES:
        if status == "PASS":
            # Refuse to promote a synthetic full-build PASS: the matrix
            # never claims one (See Note [No PASS promotion]).
            return dict(pending, note=(
                "Recorded status 'PASS' is refused: the matrix never "
                "claims a full upstream executable build (at most a "
                "toolchain PROBE); shown as PENDING instead of "
                "promoting a synthetic record."))
        return dict(pending, note=("Recorded status "
                                   f"{raw.get('status')!r} is not a known "
                                   "target status; shown as PENDING."))
    if status == "PENDING":
        note = raw.get("note")
        if isinstance(note, str) and note.strip():
            pending["note"] = note
        build = raw.get("build")
        if isinstance(build, dict):
            pending["build"] = {
                "command": build.get("command", []),
                "exit_code": build.get("exit_code"),
                "timed_out": bool(build.get("timed_out", False)),
                "stdout": str(build.get("stdout", "")),
                "stderr": str(build.get("stderr", "")),
            }
        return pending
    wall = _finite_nonneg(raw.get("wall_seconds"))
    rss = _finite_nonneg(raw.get("peak_rss_mb"))
    avg = _finite_nonneg(raw.get("avg_cpu_pct"))
    peak_cpu = _finite_nonneg(raw.get("peak_cpu_pct"))
    samples: list[dict] = []
    valid = (wall is not None and rss is not None and avg is not None
             and peak_cpu is not None)
    raw_samples = raw.get("samples")
    if valid and isinstance(raw_samples, list) and raw_samples:
        last_t = -math.inf
        for entry in raw_samples:
            if not isinstance(entry, dict):
                valid = False
                break
            t = _finite_nonneg(entry.get("t"))
            r = _finite_nonneg(entry.get("rss_mb"))
            c = _finite_nonneg(entry.get("cpu_pct"))
            if t is None or r is None or c is None or t < last_t:
                valid = False
                break
            last_t = t
            samples.append({"t": t, "rss_mb": r, "cpu_pct": c})
        valid = valid and bool(samples)
    else:
        valid = False
    if not valid:
        return dict(pending, status="PENDING",
                    note=("Recorded telemetry for this target is malformed "
                          "or empty; shown as PENDING instead of inventing "
                          "values."))
    build_raw = raw.get("build") if isinstance(raw.get("build"), dict) \
        else {}
    tests_raw = raw.get("tests") if isinstance(raw.get("tests"), dict) \
        else {}
    products_raw = raw.get("products")
    products = [p for p in products_raw
                if isinstance(p, dict)] if isinstance(
                    products_raw, list) else []
    product_bytes = sum(p.get("size_bytes", 0) for p in products
                        if isinstance(p.get("size_bytes"), int))
    note = raw.get("note")
    return dict(base, status=status,
                status_class=TARGET_CLASSES[status],
                wall_seconds=wall, peak_rss_mb=rss, avg_cpu_pct=avg,
                peak_cpu_pct=peak_cpu, samples=samples,
                truncated=bool(raw.get("truncated", False)),
                build={
                    "command": list(build_raw.get("command", [])),
                    "exit_code": build_raw.get("exit_code"),
                    "timed_out": bool(build_raw.get("timed_out", False)),
                    "stdout": str(build_raw.get("stdout", "")),
                    "stderr": str(build_raw.get("stderr", "")),
                },
                tests={
                    "command": list(tests_raw.get("command", [])),
                    "exit_code": tests_raw.get("exit_code"),
                    "passed": tests_raw.get("passed", 0),
                    "failed": tests_raw.get("failed", 0),
                    "total": tests_raw.get("total", 0),
                    "stdout": str(tests_raw.get("stdout", "")),
                    "stderr": str(tests_raw.get("stderr", "")),
                },
                products=products, product_bytes=product_bytes,
                note=(note if isinstance(note, str) else ""), invalid=False)


def _target_anchor(app_name: str, key: str) -> str:
    slug = _SLUG_RE.sub("-", app_name).strip("-")
    return f"app-{slug}--{key}"


# Note [Live Linux-9 wave receipt (INV-TEST-004/005)]: ``flagships_wave1``
# rows are consumed only with same-source provenance (valid SHA-256,
# passing seeded canary, x86_64-linux platform, canonical variant).
# Synthetic/hand-emitted or unprovenanced executed rows are refused
# fail-closed: the target degrades to PENDING, the refusal is pinned
# in the snapshot, and --check fails. Stale receipts (>14d) render
# with a freshness warning but keep their provenanced data.
LIVE_PLATFORM = "x86_64-linux"
LIVE_STALE_AFTER_SECONDS = 14 * 24 * 3600
_SHA256_RE = re.compile(r"\A[0-9a-f]{64}\Z")
# Mirrors perf_dashboard.HAND_EMITTER_MARKERS (single upstream list;
# copied to keep this renderer import-light and offline).
HAND_EMITTER_MARKERS = (
    "WasmGcLiveWasiEmitter", "LlvmPhaseBExpandedCorpus",
    "ClrLiveKernels", "LiveWasiEmitter", "LiveKernels",
    "ExpandedCorpus", "LiveBenchCorpus",
)
_LIVE_EXECUTED = frozenset({"PROBED", "PASS", "FAIL"})
_LIVE_TS_KEYS = ("timestamp", "generated_at", "recorded_at",
                 "generated_utc", "created_at")


def _parse_generated(value: object) -> datetime.datetime | None:
    if isinstance(value, datetime.datetime):
        return value if value.tzinfo else value.replace(
            tzinfo=datetime.timezone.utc)
    if isinstance(value, str) and value.strip():
        text = value.strip().replace(" UTC", "+00:00")
        try:
            parsed = datetime.datetime.fromisoformat(text)
        except ValueError:
            return None
        return parsed if parsed.tzinfo else parsed.replace(
            tzinfo=datetime.timezone.utc)
    return None


def parse_live_timestamp(value: object) -> datetime.datetime | None:
    """Parse an ISO-8601 live-receipt timestamp (``Z`` accepted)."""
    if isinstance(value, str) and value.strip():
        return _parse_generated(value.strip().replace("Z", "+00:00"))
    return None


def live_freshness(doc: object, generated: object = None,
                   now: object = None) -> dict:
    """Freshness of a live receipt relative to the render instant."""
    stamp_raw = None
    if isinstance(doc, dict):
        for key in _LIVE_TS_KEYS:
            if isinstance(doc.get(key), str) and doc[key].strip():
                stamp_raw = doc[key]
                break
    stamp = parse_live_timestamp(stamp_raw)
    ref = (_parse_generated(now) or _parse_generated(generated)
           or datetime.datetime.now(datetime.timezone.utc))
    age = None
    stale = False
    warning = None
    if stamp is None:
        warning = "UNKNOWN AGE: live receipt carries no timestamp"
    else:
        age = int((ref - stamp).total_seconds())
        if age < 0:
            warning = (f"FUTURE-DATED live receipt: timestamp "
                       f"{stamp_raw} is ahead of the render time")
        elif age > LIVE_STALE_AFTER_SECONDS:
            stale = True
            warning = (f"STALE live receipt: age {age // 86400}d "
                       f"exceeds {LIVE_STALE_AFTER_SECONDS // 86400}d")
    return {"timestamp": stamp_raw, "age_seconds": age, "stale": stale,
            "badge": ("STALE" if stale else
                      ("UNKNOWN AGE" if stamp is None else "FRESH")),
            "warning": warning}


def _synthetic_markers(payload: object) -> list[str]:
    try:
        blob = json.dumps(payload, sort_keys=True, default=str)
    except (TypeError, ValueError):
        blob = str(payload)
    return sorted({m for m in HAND_EMITTER_MARKERS if m in blob})


def _live_prov(row: dict) -> dict:
    merged = dict(row)
    nested = row.get("provenance")
    if isinstance(nested, dict):
        for key, val in nested.items():
            merged.setdefault(key, val)
    return merged


def _live_sha256(prov: dict) -> str | None:
    for key in ("canonical_source_sha256", "source_sha256"):
        val = prov.get(key)
        if isinstance(val, str) and _SHA256_RE.match(val.strip()):
            return val.strip()
    return None


def live_row_refusals(row: object) -> list[str]:
    """Fail-closed refusal reasons for one live row ([] = accepted)."""
    if not isinstance(row, dict):
        return ["live row is not an object; refusing"]
    prov = _live_prov(row)
    refusals: list[str] = []
    markers = _synthetic_markers(row)
    if markers:
        refusals.append(
            f"synthetic-corpus fingerprints {markers} in live row "
            "(INV-TEST-004); refusing")
    if prov.get("synthetic") is True or (
            isinstance(prov.get("provenance_mode"), str)
            and ("synthetic" in prov["provenance_mode"].lower()
                 or "hand" in prov["provenance_mode"].lower())):
        refusals.append("row declares synthetic provenance "
                        "(INV-TEST-004); refusing")
    variant = prov.get("variant")
    if variant is not None and variant not in VARIANT_ORDER:
        refusals.append(f"unknown canonical variant {variant!r}; refusing")
    platform = prov.get("platform")
    if platform is not None and platform != LIVE_PLATFORM:
        refusals.append(
            f"platform {platform!r} is not {LIVE_PLATFORM!r}; "
            "refusing Linux-9 claim")
    status = str(prov.get("status", "")).upper()
    if status in _LIVE_EXECUTED:
        if _live_sha256(prov) is None:
            refusals.append(
                "executed live row lacks a valid "
                "canonical_source_sha256 (INV-TEST-004); refusing")
        if prov.get("seeded_canary_passed") is not True:
            refusals.append(
                "executed live row lacks seeded_canary_passed=True "
                "(INV-TEST-004); refusing")
    return refusals


def live_provenance_badge(row: object) -> tuple[str, str]:
    """(badge text, pill class) for one live row, fail closed."""
    if not isinstance(row, dict):
        return ("UNPROVENANCED REFUSED", "red")
    refusals = live_row_refusals(row)
    status = str(row.get("status", "")).upper()
    if refusals:
        if _synthetic_markers(row) or _live_prov(row).get(
                "synthetic") is True:
            return ("SYNTHETIC REFUSED", "red")
        if status in _LIVE_EXECUTED:
            return ("UNPROVENANCED REFUSED", "red")
        return ("NO LIVE RUN", "slate")
    if status in _LIVE_EXECUTED:
        return ("LIVE Linux-9", "green")
    return ("NO LIVE RUN", "slate")


def _live_rows_of(doc: object) -> list[dict]:
    """Flatten supported live-receipt row shapes into row dicts."""
    rows: list[dict] = []
    if not isinstance(doc, dict):
        return rows
    for key in ("rows", "cells", "results"):
        raw = doc.get(key)
        if isinstance(raw, list):
            rows.extend(r for r in raw if isinstance(r, dict))
    apps = doc.get("apps")
    if isinstance(apps, list):
        for app in apps:
            if not isinstance(app, dict):
                continue
            name = app.get("name") or app.get("app")
            targets = app.get("targets")
            if isinstance(targets, dict):
                for variant, trow in targets.items():
                    if isinstance(trow, dict):
                        rows.append(dict(trow, app=name,
                                         variant=trow.get("variant",
                                                          variant)))
            elif isinstance(targets, list):
                for trow in targets:
                    if isinstance(trow, dict):
                        rows.append(dict(trow, app=name))
    targets = doc.get("targets")
    if isinstance(targets, dict):
        for app_name, per_variant in targets.items():
            if isinstance(per_variant, dict):
                for variant, trow in per_variant.items():
                    if isinstance(trow, dict):
                        rows.append(dict(trow, app=app_name,
                                         variant=trow.get("variant",
                                                          variant)))
    return rows


def validate_live_receipt(doc: object) -> list[str]:
    """Receipt-level fail-closed problems for a live wave receipt."""
    if not isinstance(doc, dict):
        return ["live receipt is not a JSON object; refusing"]
    problems: list[str] = []
    markers = _synthetic_markers(doc)
    if markers:
        problems.append(f"synthetic-corpus fingerprints {markers} in "
                        "live receipt (INV-TEST-004); refusing")
    platform = doc.get("platform")
    if platform is not None and platform != LIVE_PLATFORM:
        problems.append(f"receipt platform {platform!r} is not "
                        f"{LIVE_PLATFORM!r}; refusing")
    rows = _live_rows_of(doc)
    counts = doc.get("counts")
    if isinstance(counts, dict):
        for key in ("cells", "rows"):
            if isinstance(counts.get(key), int) and counts[key] != len(rows):
                problems.append(
                    f"receipt counts.{key}={counts[key]} disagrees "
                    f"with {len(rows)} row records; refusing")
    for row in rows:
        variant = row.get("variant")
        if variant is not None and variant not in VARIANT_ORDER:
            problems.append(
                f"live row names unknown variant {variant!r}; refusing")
    return problems


def collect_live_wave1(doc: object, generated: object = None,
                       now: object = None) -> dict:
    """Validate + badge every live row; refusals are pinned, not dropped."""
    freshness = live_freshness(doc, generated=generated, now=now)
    rows: list[dict] = []
    refusals: list[str] = []
    if isinstance(doc, dict):
        for idx, row in enumerate(_live_rows_of(doc)):
            prov = _live_prov(row)
            row_refusals = live_row_refusals(row)
            badge, bclass = live_provenance_badge(row)
            app = prov.get("app") or prov.get("name") or prov.get("package")
            where = f"{app}/{prov.get('variant')}"
            for reason in row_refusals:
                refusals.append(f"row #{idx} ({where}): {reason}")
            rows.append({
                "app": str(app or ""), "variant": str(
                    prov.get("variant") or ""),
                "status": str(prov.get("status", "")).upper(),
                "badge": badge, "badge_class": bclass,
                "refused": bool(row_refusals), "refusals": row_refusals,
                "canonical_source_sha256": _live_sha256(prov),
                "platform": prov.get("platform"),
                "host": prov.get("host"), "commit": prov.get("commit"),
                "compiler_bin": prov.get("compiler_bin"),
                "compiler_version": prov.get("compiler_version"),
                "timestamp": prov.get("timestamp")
                or prov.get("recorded_at"),
            })
    return {
        "present": True, "freshness": freshness,
        "receipt_problems": validate_live_receipt(doc),
        "rows": rows,
        "rows_accepted": sum(1 for r in rows if not r["refused"]),
        "rows_refused": sum(1 for r in rows if r["refused"]),
        "refusals": refusals,
    }


def apply_live_wave1(records: list[dict], live: dict) -> list[dict]:
    """Join live badges onto targets; refused rows degrade to PENDING."""
    by_key = {(r["app"], r["variant"]): r for r in live.get("rows", [])}
    for rec in records:
        for idx, target in enumerate(rec["targets"]):
            row = by_key.get((rec["name"], target["variant"]))
            if row is None:
                target.setdefault("live_badge", "")
                target.setdefault("live_badge_class", "slate")
                target.setdefault("live_refused", False)
                target.setdefault("live_warning",
                                  live.get("freshness", {}).get("warning"))
                continue
            if row["refused"] and target["status"] in _LIVE_EXECUTED:
                fresh = _normalize_target(rec["name"], target["variant"],
                                          None)
                fresh.update(live_badge=row["badge"],
                             live_badge_class=row["badge_class"],
                             live_refused=True,
                             note=("Live row refused fail-closed "
                                   "(INV-TEST-004): "
                                   + "; ".join(row["refusals"])))
                rec["targets"][idx] = fresh
            else:
                target["live_badge"] = row["badge"]
                target["live_badge_class"] = row["badge_class"]
                target["live_refused"] = bool(row["refused"])
                target["live_warning"] = live.get(
                    "freshness", {}).get("warning")
    return records


def _live_banner(live: dict | None) -> str:
    if not live:
        return ""
    warning = live.get("freshness", {}).get("warning")
    text = (f"Live Linux-9 wave1 receipt: {live.get('rows_accepted', 0)} "
            f"accepted, {live.get('rows_refused', 0)} refused")
    if warning:
        text += f" — {warning}"
    cls = "red" if live.get("rows_refused") else (
        "amber" if warning else "blue")
    return (f'<p><span class="pill {cls}">{_esc(text)}</span></p>')


def collect_apps(repo: Path, doc: dict) -> list[dict]:
    """Join recorded apps with recorded probes; unknown shapes fail closed."""
    raw_apps = doc.get("apps")
    raw_probes = doc.get("probes")
    if not isinstance(raw_apps, list) or not isinstance(raw_probes, list):
        return []
    by_probe: dict[str, dict] = {}
    for probe in raw_probes:
        if isinstance(probe, dict) and isinstance(probe.get("probe"), str):
            by_probe.setdefault(str(probe["probe"]), probe)
    raw_targets = doc.get("targets")
    targets_by_app: dict[str, dict] = (raw_targets if isinstance(
        raw_targets, dict) else {})
    records: list[dict] = []
    order = {name: idx for idx, name in enumerate(EXPECTED_APPS)}
    seen: set[str] = set()
    for app in raw_apps:
        if not isinstance(app, dict):
            continue
        name = app.get("name")
        if not isinstance(name, str) or name in seen:
            continue
        seen.add(name)
        probe_names = app.get("probes") if isinstance(
            app.get("probes"), list) else []
        probes = [by_probe[p] for p in probe_names
                  if isinstance(p, str) and p in by_probe]
        passed = sum(1 for p in probes if p.get("verdict") == "pass")
        total = len(probes)
        byte_identical = (total > 0 and all(
            p.get("verdict") == "pass"
            and p.get("detail") == "byte-identical stdout" for p in probes))
        verdict, vclass = _build_verdict(app.get("status"))
        scope, sclass = _scope_badge(app.get("kind"))
        products = collect_products(repo, name)
        verified = sum(1 for pr in products if pr["present"])
        prod_bytes = sum(pr["size_bytes"] for pr in products
                         if pr["present"] and pr["size_bytes"] is not None)
        pass_pct = (100.0 * passed / total) if total else None
        per_app_targets = targets_by_app.get(name)
        if not isinstance(per_app_targets, dict):
            per_app_targets = {}
        targets = [_normalize_target(name, key, per_app_targets.get(key))
                   for key in VARIANT_ORDER]
        records.append({
            "name": name,
            "package": app.get("package") if isinstance(
                app.get("package"), str) else name,
            "version": app.get("version") if isinstance(
                app.get("version"), str) else "unknown",
            "kind": app.get("kind") if isinstance(
                app.get("kind"), str) else "unknown",
            "raw_status": app.get("status"),
            "verdict": verdict, "verdict_class": vclass,
            "scope": scope, "scope_class": sclass,
            "blocker": app.get("blocker") if isinstance(
                app.get("blocker"), str) else "",
            "wall_time": "n/a (matrix records no wall clock)",
            "commit": "not recorded by matrix",
            "probes": [
                {"probe": str(p.get("probe", "")),
                 "verdict": str(p.get("verdict", "unknown")),
                 "compile_rc": p.get("compile_rc"),
                 "run_rc": p.get("run_rc"),
                 "detail": str(p.get("detail", "")),
                 "source_sha256": str(p.get("source_sha256", "")),
                 "stdout": str(p.get("stdout", ""))}
                for p in probes
            ],
            "probes_pass": passed, "probes_total": total,
            "pass_pct": pass_pct,
            "cli_parity": ("byte-identical" if byte_identical
                           else ("n/a (driver evidence, no CLI probe)"
                                 if total == 0 else "n/a (see probe detail)")),
            "cli_byte_identical": byte_identical,
            "products": products,
            "products_verified": verified,
            "products_total": len(products),
            "products_bytes": prod_bytes,
            "check_cmd": CHECK_CMD.get(name, MATRIX_CHECK),
            "targets": targets,
        })
    records.sort(key=lambda r: (order.get(r["name"], 999), r["name"]))
    return records


def summarize(records: list[dict]) -> dict:
    """KPIs over the collected per-app records (honest, recomputed here)."""
    passing = sum(1 for r in records if r["verdict"].startswith("PROBE_PASS"))
    verified = sum(r["products_verified"] for r in records)
    probe_pass = sum(r["probes_pass"] for r in records)
    probe_total = sum(r["probes_total"] for r in records)
    cli_ok = sum(1 for r in records if r["cli_byte_identical"])
    cli_apps = sum(1 for r in records if r["probes_total"] > 0)
    cells = [t for r in records for t in r["targets"]]
    target_apps_built = sum(
        1 for r in records
        if any(
            t["variant"] not in ("stock", "stock-stable-ghc")
            and t["status"] == "PASS"
            for t in r["targets"]
        )
    )
    return {
        "apps_total": len(records),
        "apps_passing": passing,
        "target_apps_built": target_apps_built,
        "products_verified": verified,
        "probe_pass": probe_pass,
        "probe_total": probe_total,
        "probe_pass_pct": (100.0 * probe_pass / probe_total
                           if probe_total else None),
        "cli_byte_identical_apps": cli_ok,
        "cli_probed_apps": cli_apps,
        "target_cells_total": len(cells),
        "target_probed": sum(1 for t in cells if t["status"] == "PROBED"),
        # Always 0 by construction: PASS never survives _normalize_target
        # (see Note [No PASS promotion]); kept so the snapshot schema and
        # KPI arithmetic stay stable.
        "target_pass": sum(1 for t in cells if t["status"] == "PASS"),
        "target_fail": sum(1 for t in cells if t["status"] == "FAIL"),
        "target_blocked": sum(1 for t in cells
                              if t["status"] == "BLOCKED"),
        "target_pending": sum(1 for t in cells
                              if t["status"] == "PENDING"),
    }


def _render_nav() -> str:
    return _render_cockpit_nav("flagship")


CSS = """
body { font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto,
  Helvetica, Arial, sans-serif; background: var(--bg-page);
  color: var(--text-primary); margin: 0; padding: 0; font-size: 14px;
  line-height: 1.45; }
.shell a { color: var(--accent-prod); }
.kpis { display: grid; grid-template-columns: repeat(6, minmax(0, 1fr));
  gap: 12px; margin: 16px 0; }
.kpi { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 10px; padding: 12px 14px; box-shadow: var(--shadow-card); }
.kpi .v { font-size: 24px; font-weight: 700; letter-spacing: -0.01em; }
.kpi .l { font-size: 12px; color: var(--text-muted); margin-top: 2px; }
.card { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 10px; box-shadow: var(--shadow-card); overflow: hidden; }
.matrix-wrap { overflow-x: auto; }
section { margin: 22px 0; }
section h2 { font-size: 16px; font-weight: 700; margin: 0 0 10px; }
section h2 .side { font-size: 12px; font-weight: 400;
  color: var(--text-muted); }
section h3.apphead { font-size: 14px; margin: 18px 0 8px; }
section h3.apphead .meta { font-weight: 400; font-size: 12px;
  color: var(--text-muted); }
table.grid { width: 100%; border-collapse: collapse; font-size: 13px; }
table.grid th, table.grid td { text-align: left; padding: 8px 10px;
  border-bottom: 1px solid var(--border-hairline); vertical-align: top; }
table.grid th { font-size: 12px; color: var(--text-muted); font-weight: 600;
  background: var(--bg-subtle); }
table.grid tr:last-child td { border-bottom: none; }
table.matrix td.cell { padding: 4px; }
a.cell-link { display: block; border: 1px solid var(--border-hairline);
  border-radius: 8px; padding: 6px 8px; text-decoration: none;
  color: var(--text-primary); background: var(--bg-surface); }
a.cell-link:hover { border-color: var(--border-strong);
  background: var(--bg-hover); }
.cell-suite { display: block; font-size: 12px; font-weight: 600;
  margin-top: 3px; }
.cell-tele { display: block; font-size: 11px; color: var(--text-muted);
  margin-top: 1px; }
tr.agg td { font-size: 12px; color: var(--text-secondary);
  background: var(--bg-subtle); }
.pill { display: inline-block; border: 1px solid; border-radius: 999px;
  padding: 2px 9px; font-size: 12px; font-weight: 600; white-space: nowrap; }
.pill.green { background: var(--pill-green-bg); color: var(--pill-green-fg);
  border-color: var(--pill-green-bd); }
.pill.blue { background: var(--pill-blue-bg); color: var(--pill-blue-fg);
  border-color: var(--pill-blue-bd); }
.pill.amber { background: var(--pill-amber-bg); color: var(--pill-amber-fg);
  border-color: var(--pill-amber-bd); }
.pill.slate { background: var(--pill-slate-bg); color: var(--pill-slate-fg);
  border-color: var(--pill-slate-bd); }
.pill.red { background: #fee2e2; color: #991b1b; border-color: #fecaca; }
[data-theme="dark"] .pill.red { background: rgba(239,68,68,0.14);
  color: #fca5a5; border-color: rgba(239,68,68,0.32); }
.chips { display: flex; flex-wrap: wrap; gap: 8px; margin: 10px 0; }
.chip { border: 1px solid var(--border-hairline); border-radius: 8px;
  padding: 6px 10px; font-size: 12px; background: var(--bg-subtle); }
.chip b { display: block; font-size: 14px; }
.chip span { color: var(--text-muted); font-size: 11px; }
.tchart { position: relative; border: 1px solid var(--border-hairline);
  border-radius: 8px; background: var(--bg-surface); margin: 6px 0 0; }
.tchart svg { display: block; width: 100%; height: auto; }
.tchart .tip { position: absolute; display: none; pointer-events: none;
  background: var(--bg-surface); border: 1px solid var(--border-strong);
  border-radius: 6px; padding: 4px 8px; font-size: 12px; white-space: nowrap;
  box-shadow: var(--shadow-card); z-index: 2; }
.empty { border: 1px dashed var(--border-strong); border-radius: 8px;
  padding: 14px; font-size: 12px; color: var(--text-muted); margin: 6px 0 0; }
.bar { position: relative; height: 8px; min-width: 90px;
  background: var(--bg-subtle); border: 1px solid var(--border-hairline);
  border-radius: 999px; overflow: hidden; }
.bar i { display: block; height: 100%; background: var(--accent-complete); }
details.dossier { background: var(--bg-surface);
  border: 1px solid var(--border-hairline); border-radius: 10px;
  box-shadow: var(--shadow-card); margin: 10px 0; }
details.dossier > summary { cursor: pointer; padding: 12px 14px;
  font-weight: 700; font-size: 14px; list-style: none; }
details.dossier > summary::-webkit-details-marker { display: none; }
details.dossier > summary .meta { font-weight: 400; font-size: 12px;
  color: var(--text-muted); }
details.dossier .body { padding: 0 14px 14px; }
details.dossier h3 { font-size: 13px; margin: 14px 0 6px; }
pre.log { background: var(--bg-subtle); border: 1px solid var(--border-hairline);
  border-radius: 8px; padding: 10px 12px; font-size: 12px; line-height: 1.5;
  max-height: 320px; overflow: auto; white-space: pre-wrap;
  word-break: break-word; margin: 6px 0 0; }
code.cmd { font-size: 12px; background: var(--bg-subtle);
  border: 1px solid var(--border-hairline); border-radius: 6px;
  padding: 1px 6px; }
.notice { font-size: 12px; color: var(--text-muted); margin: 6px 0; }
.sha { font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
  font-size: 12px; }
footer { font-size: 12px; color: var(--text-muted); margin-top: 18px; }
@media (max-width: 1100px) { .kpis { grid-template-columns: 1fr 1fr 1fr; } }
@media (max-width: 900px) { .kpis { grid-template-columns: 1fr 1fr; } }
"""


def _pct_text(passed: int, total: int) -> str:
    if not total:
        return "n/a"
    return f"{100.0 * passed / total:.1f}%"


def _tele_summary(target: dict) -> str:
    if target["wall_seconds"] is None or target["peak_rss_mb"] is None:
        return "no telemetry"
    return f"{target['wall_seconds']:.1f}s · {target['peak_rss_mb']:.0f} MB"


def _suite_badge(target: dict) -> str:
    total = target["tests"].get("total", 0)
    if not isinstance(total, int) or total <= 0:
        return "—"
    return f"{target['tests'].get('passed', 0)}/{total}"


def render_kpi_strip(summary: dict) -> str:
    pass_rate = summary["probe_pass_pct"]
    rate_txt = f"{pass_rate:.1f}%" if pass_rate is not None else "n/a"
    cli_txt = (f"{summary['cli_byte_identical_apps']}/"
               f"{summary['cli_probed_apps']}")
    cells = summary["target_cells_total"]
    probed = summary["target_probed"] + summary["target_pass"]
    cards = (
        (str(summary["apps_total"]), "Flagship apps"),
        (f"{summary['target_pass']}/{cells}",
         "Full upstream builds passing (none claimed)"),
        (f"{summary['target_probed']}/{cells} ({summary['target_pending']} pending)",
         "Variant target cells probed"),
        (f"{summary['probe_pass']}/{summary['probe_total']} ({rate_txt})",
         "Synthetic probes passing"),
        (cli_txt, "CLI differential parity (byte-identical)"),
        (str(summary["products_verified"]), "Probe artifacts verified"),
    )
    return '<div class="kpis">' + "".join(
        f'<div class="kpi"><div class="v">{_esc(v)}</div>'
        f'<div class="l">{_esc(label)}</div></div>'
        for v, label in cards
    ) + "</div>"


def render_target_matrix(records: list[dict], summary: dict) -> str:
    header_cells = "".join(
        f"<th><span title=\"{_esc(_VARIANT_META[key]['description'])}\">"
        f"{_esc(_VARIANT_META[key]['short_label'])}</span></th>"
        for key in VARIANT_ORDER
    )
    rows = []
    for rec in records:
        cells = []
        for target in rec["targets"]:
            anchor = _target_anchor(rec["name"], target["variant"])
            tip = (f"{rec['name']} on {target['label']}: "
                   f"{target['description']}")
            cells.append(
                f"<td class=\"cell\"><a class=\"cell-link\" href=\"#{anchor}\" "
                f"title=\"{_esc(tip)}\">"
                f"<span class=\"pill {target['status_class']}\">"
                f"{_esc(target['status'])}</span>"
                f"<span class=\"cell-suite\">{_esc(_suite_badge(target))}</span>"
                f"<span class=\"cell-tele\">"
                f"{_esc(_tele_summary(target))}</span></a></td>"
            )
        rows.append(
            "<tr>"
            f"<td><strong>{_esc(rec['name'])}</strong><br>"
            f"<span class=\"notice\">{_esc(rec['package'])} "
            f"{_esc(rec['version'])}</span></td>"
            + "".join(cells) + "</tr>"
        )
    # Note [B3 single-pass aggregate rollup]: the old code filtered every
    # target once per variant (O(V*T)) plus one counting pass per status.
    # One fold buckets targets in order; per-variant statuses tally into
    # a fixed-order counter so the ``parts`` join order is unchanged.
    by_variant_targets: dict[str, list[dict]] = {}
    for _r in records:
        for _t in _r["targets"]:
            by_variant_targets.setdefault(_t["variant"], []).append(_t)
    agg = []
    for key in VARIANT_ORDER:
        col = by_variant_targets.get(key, [])
        counts = {"PASS": 0, "PROBED": 0, "FAIL": 0, "BLOCKED": 0,
                  "PENDING": 0}
        for _t in col:
            # ``isinstance`` first: the old ``==`` test tolerated
            # unhashable status values (they simply never matched).
            _st = _t["status"]
            if isinstance(_st, str) and _st in counts:
                counts[_st] += 1
        parts = [f"{n} {s}" for s, n in counts.items() if n]
        agg.append(f"<td>{_esc(' · '.join(parts) if parts else '—')}</td>")
    rows.append("<tr class=\"agg\"><td><strong>All apps "
                "(aggregate)</strong></td>" + "".join(agg) + "</tr>")
    return (
        '<div class="card matrix-wrap"><table class="grid matrix">'
        f"<thead><tr><th>App</th>{header_cells}</tr></thead><tbody>"
        + "".join(rows) + "</tbody></table></div>"
        f"<p class=\"notice\">All {len(VARIANT_ORDER)} columns come from "
        "<code class=\"cmd\">scripts/compiler_variants.py</code> "
        "(canonical <code class=\"cmd\">VARIANT_ORDER</code>; every variant "
        "is in principle a cross-compiler). Clicking a cell jumps to and "
        "expands that (app, target) detail panel below.</p>"
    )


# Note [Dual-axis telemetry charts]: each executed (app, target) cell
# renders one inline SVG: elapsed build time on the X axis, Memory RSS
# (MiB) as a teal filled area + line on the left axis, CPU utilization
# (%) as an amber dashed line on the right axis. Colors come from the
# shared theme variables (See scripts/dashboard_chrome.py) via inline
# ``style`` so light and dark mode both stay legible. Hover tooltips are
# driven by the ``.tchart`` script in ``CHART_JS`` reading the numeric
# ``data-t``/``data-r``/``data-c`` attributes. Points are downsampled to
# at most 240 for SVG size; the JSON snapshot keeps every sample.
_CHART_W = 640
_CHART_H = 230
_CHART_PAD_L = 46
_CHART_PAD_R = 46
_CHART_PAD_T = 12
_CHART_PAD_B = 24
_CHART_MAX_POINTS = 240


def _fmt_num(value: float) -> str:
    text = f"{value:.3f}"
    return text


def render_telemetry_chart(target: dict) -> str:
    """Inline SVG memory/CPU-over-time chart, or an honest empty-state box."""
    samples = target["samples"]
    if not samples:
        return (
            '<div class="empty">No build telemetry recorded yet for this '
            "target: no sampled build has been executed, so there is no "
            "memory/CPU-over-time series to chart.</div>"
        )
    stride = max(1, -(-len(samples) // _CHART_MAX_POINTS))
    pts = samples[::stride]
    if len(pts) == 1:
        pts = [pts[0], dict(pts[0], t=pts[0]["t"] + 0.001)]
    wall = target["wall_seconds"] or 0.0
    x_max = max(wall, pts[-1]["t"], 0.001)
    y_max_l = max(target["peak_rss_mb"] or 0.0,
                  max(p["rss_mb"] for p in pts), 0.001)
    y_max_r = max(target["peak_cpu_pct"] or 0.0,
                  max(p["cpu_pct"] for p in pts), 1.0)
    plot_w = _CHART_W - _CHART_PAD_L - _CHART_PAD_R
    plot_h = _CHART_H - _CHART_PAD_T - _CHART_PAD_B

    def x_of(t: float) -> float:
        return _CHART_PAD_L + (t / x_max) * plot_w

    def yl_of(v: float) -> float:
        return _CHART_PAD_T + plot_h - (v / y_max_l) * plot_h

    def yr_of(v: float) -> float:
        return _CHART_PAD_T + plot_h - (v / y_max_r) * plot_h

    coords = [(x_of(p["t"]), yl_of(p["rss_mb"]), yr_of(p["cpu_pct"]))
              for p in pts]
    line = "M" + " L".join(f"{x:.1f},{y:.1f}" for x, y, _ in coords)
    base = _CHART_PAD_T + plot_h
    area = (f"M{coords[0][0]:.1f},{base:.1f} L"
            + " L".join(f"{x:.1f},{y:.1f}" for x, y, _ in coords)
            + f" L{coords[-1][0]:.1f},{base:.1f} Z")
    cpu_line = "M" + " L".join(f"{x:.1f},{yc:.1f}" for x, _, yc in coords)
    grid = []
    for frac, lab_l, lab_r in ((0.0, "0", "0"),
                               (0.5, f"{y_max_l / 2:.0f}",
                                f"{y_max_r / 2:.0f}"),
                               (1.0, f"{y_max_l:.0f}", f"{y_max_r:.0f}")):
        gy = _CHART_PAD_T + plot_h - frac * plot_h
        grid.append(
            f"<line x1=\"{_CHART_PAD_L}\" y1=\"{gy:.1f}\" "
            f"x2=\"{_CHART_W - _CHART_PAD_R}\" y2=\"{gy:.1f}\" "
            "style=\"stroke:var(--border-hairline);stroke-width:1\"/>"
            f"<text x=\"{_CHART_PAD_L - 5}\" y=\"{gy + 4:.1f}\" "
            "text-anchor=\"end\" font-size=\"10\" "
            f"style=\"fill:var(--text-muted)\">{_esc(lab_l)}</text>"
            f"<text x=\"{_CHART_W - _CHART_PAD_R + 5}\" y=\"{gy + 4:.1f}\" "
            "text-anchor=\"start\" font-size=\"10\" "
            f"style=\"fill:var(--text-muted)\">{_esc(lab_r)}</text>"
        )
    xticks = []
    for frac in (0.0, 0.5, 1.0):
        gx = _CHART_PAD_L + frac * plot_w
        xticks.append(
            f"<text x=\"{gx:.1f}\" y=\"{_CHART_H - 6}\" "
            "text-anchor=\"middle\" font-size=\"10\" "
            f"style=\"fill:var(--text-muted)\">{x_max * frac:.1f}s</text>")
    cpu_dots = "".join(
        f"<circle cx=\"{x:.1f}\" cy=\"{yc:.1f}\" r=\"1.6\" "
        "style=\"fill:var(--accent-active)\"/>"
        for x, _, yc in coords[:: max(1, len(coords) // 60)])
    data_t = ",".join(_fmt_num(p["t"]) for p in pts)
    data_r = ",".join(_fmt_num(p["rss_mb"]) for p in pts)
    data_c = ",".join(_fmt_num(p["cpu_pct"]) for p in pts)
    return (
        f"<div class=\"tchart\" data-t=\"{data_t}\" data-r=\"{data_r}\" "
        f"data-c=\"{data_c}\" data-w=\"{_CHART_W}\" "
        f"data-pad=\"{_CHART_PAD_L}\" data-plot=\"{plot_w}\">"
        f"<svg viewBox=\"0 0 {_CHART_W} {_CHART_H}\" role=\"img\" "
        f"aria-label=\"Memory RSS and CPU utilization over "
        f"{x_max:.1f} seconds\">"
        + "".join(grid) + "".join(xticks) +
        f"<text x=\"{_CHART_PAD_L - 5}\" y=\"{_CHART_PAD_T - 2}\" "
        "text-anchor=\"end\" font-size=\"10\" "
        "style=\"fill:var(--accent-engine)\">MiB</text>"
        f"<text x=\"{_CHART_W - _CHART_PAD_R + 5}\" "
        f"y=\"{_CHART_PAD_T - 2}\" text-anchor=\"start\" font-size=\"10\" "
        "style=\"fill:var(--accent-active)\">%</text>"
        f"<path d=\"{area}\" style=\"fill:var(--accent-engine)\" "
        "fill-opacity=\"0.18\" stroke=\"none\"/>"
        f"<path d=\"{line}\" fill=\"none\" "
        "style=\"stroke:var(--accent-engine)\" stroke-width=\"2\"/>"
        f"<path d=\"{cpu_line}\" fill=\"none\" "
        "style=\"stroke:var(--accent-active)\" stroke-width=\"1.5\" "
        "stroke-dasharray=\"5,3\"/>"
        + cpu_dots +
        f"<rect x=\"{_CHART_PAD_L}\" y=\"{_CHART_PAD_T}\" width=\"{plot_w}\" "
        f"height=\"{plot_h}\" fill=\"transparent\" class=\"hover-zone\"/>"
        "</svg><div class=\"tip\"></div></div>"
    )


CHART_JS = """
(function(){
function openHash(){
  var h=location.hash;
  if(!h||h.length<2){return;}
  var el=document.getElementById(h.slice(1));
  if(el&&el.tagName==="DETAILS"){el.open=true;}
}
window.addEventListener("hashchange",openHash);
openHash();
document.querySelectorAll("a.cell-link").forEach(function(a){
  a.addEventListener("click",function(){
    var id=a.getAttribute("href");
    if(!id||id.charAt(0)!=="#"){return;}
    var el=document.getElementById(id.slice(1));
    if(el&&el.tagName==="DETAILS"){el.open=true;}
  });
});
document.querySelectorAll(".tchart").forEach(function(box){
  var svg=box.querySelector("svg");
  var tip=box.querySelector(".tip");
  if(!svg||!tip){return;}
  var ts=box.getAttribute("data-t").split(",").map(Number);
  var rs=box.getAttribute("data-r").split(",").map(Number);
  var cs=box.getAttribute("data-c").split(",").map(Number);
  var w=parseFloat(box.getAttribute("data-w"));
  var pad=parseFloat(box.getAttribute("data-pad"));
  var plot=parseFloat(box.getAttribute("data-plot"));
  if(!ts.length||!w||!plot){return;}
  svg.addEventListener("mousemove",function(ev){
    var rect=svg.getBoundingClientRect();
    var sx=(ev.clientX-rect.left)/rect.width*w;
    var idx=Math.round((sx-pad)/plot*(ts.length-1));
    if(idx<0){idx=0;}
    if(idx>=ts.length){idx=ts.length-1;}
    tip.style.display="block";
    tip.textContent="t="+ts[idx].toFixed(2)+"s RSS="+rs[idx].toFixed(1)+
      " MiB CPU="+cs[idx].toFixed(1)+"%";
    var px=(pad+plot*(ts[idx]/ts[ts.length-1]||0))/w*100;
    if(!isFinite(px)){px=(sx-pad)/plot*100;}
    if(px<0){px=0;}
    if(px>100){px=100;}
    tip.style.left=px+"%";
    tip.style.top="4px";
  });
  svg.addEventListener("mouseleave",function(){tip.style.display="none";});
});
})();
"""


def _metric_chips(target: dict) -> str:
    wall = ("—" if target["wall_seconds"] is None
            else f"{target['wall_seconds']:.2f} s")
    rss = ("—" if target["peak_rss_mb"] is None
           else f"{target['peak_rss_mb']:.1f} MiB")
    avg = ("—" if target["avg_cpu_pct"] is None
           else f"{target['avg_cpu_pct']:.1f}%")
    peak = ("—" if target["peak_cpu_pct"] is None
            else f"{target['peak_cpu_pct']:.1f}%")
    size = (_human_size(target["product_bytes"])
            if target["product_bytes"] else "—")
    total = target["tests"].get("total", 0)
    suite = ("—" if not isinstance(total, int) or total <= 0
             else f"{target['tests'].get('passed', 0)}/{total}")
    chips = (
        (wall, "Build Time"),
        (rss, "Peak RSS"),
        (avg, "Avg CPU"),
        (peak, "Peak CPU"),
        (size, "Product Size"),
        (suite, "Test Suite"),
    )
    return '<div class="chips">' + "".join(
        f'<div class="chip"><b>{_esc(v)}</b><span>{_esc(label)}</span></div>'
        for v, label in chips
    ) + "</div>"


def _target_products_table(target: dict) -> str:
    rows = []
    for prod in target["products"]:
        present = bool(prod.get("present", False))
        size = prod.get("size_bytes")
        size_cell = (_human_size(size) if present and isinstance(
            size, int) else "<span class=\"notice\">missing</span>")
        sha = prod.get("sha_full", "") if present else ""
        sha_cell = (f"<span class=\"sha\">"
                    f"{_esc(prod.get('sha_prefix', ''))}</span>"
                    if present else "<span class=\"notice\">missing</span>")
        rows.append(
            "<tr>"
            f"<td><span class=\"sha\">{_esc(prod.get('path', ''))}</span></td>"
            f"<td>{_esc(prod.get('kind', ''))}</td>"
            f"<td>{size_cell}</td>"
            f"<td>{sha_cell}</td>"
            f"<td>{_esc(prod.get('verifier', ''))}</td>"
            "</tr>"
        )
    if not rows:
        return ("<p class=\"notice\">No build products recorded for this "
                "target yet: the sampled probe build emits no "
                "``.jar``/native-binary artifact. Full-executable linkage "
                "stays pending per the app blocker.</p>")
    return (
        '<table class="grid">'
        "<thead><tr><th>Artifact</th><th>Kind</th><th>Size</th><th>SHA-256</th>"
        "<th>Verifier</th></tr></thead><tbody>"
        + "".join(rows) + "</tbody></table>"
    )


def _target_log_block(title: str, cmd: list, exit_code: object,
                      timed_out: bool, stdout: str, stderr: str,
                      empty_note: str) -> str:
    if not cmd and not stdout and not stderr:
        return f"<p class=\"notice\">{_esc(empty_note)}</p>"
    cmd_txt = " ".join(str(c) for c in cmd) if cmd else "(no command recorded)"
    header = (f"$ {cmd_txt}\nexit_code={exit_code} "
              f"timed_out={timed_out}")
    body = header + "\n" + stdout
    if stderr:
        body += "\n--- stderr ---\n" + stderr
    return (
        f"<details><summary>{_esc(title)}</summary>"
        f"<pre class=\"log\">{_esc(body.rstrip(chr(10)))}\n</pre></details>"
    )


def _probe_kernel_log_block(rec: dict) -> str:
    """Recorded oracle probe stdout per app (escaped), or an honest note."""
    if not rec["probes"]:
        return (
            "<p class=\"notice\">No probe kernel ran for this app "
            "(library-driver admission: no oracle probe kernel was "
            "compiled or executed).</p>"
        )
    parts = []
    for probe in rec["probes"]:
        header = (f"$ probe {probe['probe']}: "
                  f"compile_rc={probe['compile_rc']} "
                  f"run_rc={probe['run_rc']} verdict={probe['verdict']} "
                  f"detail={probe['detail']}")
        parts.append(_esc(header) + "\n" + _esc(probe["stdout"]).rstrip("\n"))
    return (
        "<p class=\"notice\">Recorded oracle probe stdout from "
        "flagship-apps-status.json (byte-compared differential kernels; "
        "see each target panel for sampled build logs).</p>"
        "<details><summary>Probe kernel logs</summary>"
        f"<pre class=\"log\">{chr(10).join(parts)}\n</pre></details>"
    )


def render_dossiers(records: list[dict]) -> str:
    out = []
    for rec in records:
        head = (
            f"<h3 class=\"apphead\">{_esc(rec['name'])} "
            f"{_esc(rec['package'])} {_esc(rec['version'])} "
            f"<span class=\"pill {rec['verdict_class']}\">"
            f"{_esc(rec['verdict'])}</span> "
            f"<span class=\"pill {rec['scope_class']}\">"
            f"{_esc(rec['scope'])}</span><br>"
            f"<span class=\"meta\">{_esc(rec['cli_parity'])} &middot; "
            f"probes {_esc(str(rec['probes_pass']))}/"
            f"{_esc(str(rec['probes_total']))} &middot; blocker: "
            f"{_esc(rec['blocker'])}</span></h3>"
            f"{_probe_kernel_log_block(rec)}"
        )
        panels = [head]
        for target in rec["targets"]:
            anchor = _target_anchor(rec["name"], target["variant"])
            title = (f"{rec['name']} on {target['label']} "
                     f"{target['status']} "
                     f"{_suite_badge(target)} {_tele_summary(target)}")
            build = target["build"]
            tests = target["tests"]
            panels.append(
                f"<details class=\"dossier\" id=\"{_esc(anchor)}\">"
                f"<summary>{_esc(title)}"
                + (f" <span class=\"pill {target.get('live_badge_class', 'slate')}\">"
                   f"{_esc(target.get('live_badge', ''))}</span>"
                   if target.get("live_badge") else "")
                + f"<br>"
                f"<span class=\"meta\">{_esc(target['label'])} &middot; "
                f"{_esc(target['note'] if target['note'] else '')}</span>"
                "</summary>"
                '<div class="body">'
                f"{_metric_chips(target)}"
                "<h3>Memory &amp; CPU over time</h3>"
                f"{render_telemetry_chart(target)}"
                "<h3>Build products</h3>"
                f"{_target_products_table(target)}"
                "<h3>Build log</h3>"
                + _target_log_block(
                    "Build log", build.get("command", []),
                    build.get("exit_code"), bool(build.get("timed_out")),
                    str(build.get("stdout", "")),
                    str(build.get("stderr", "")),
                    "No captured build stdout/stderr log exists for this "
                    "target yet (no sampled build has been executed).")
                + "<h3>Test-suite run log</h3>"
                + _target_log_block(
                    "Test-suite run log", tests.get("command", []),
                    tests.get("exit_code"), False,
                    str(tests.get("stdout", "")),
                    str(tests.get("stderr", "")),
                    "No test-suite run log recorded for this target yet.")
                + "<h3>Check commands</h3>"
                f"<p><code class=\"cmd\">{_esc(rec['check_cmd'])}</code><br>"
                f"<code class=\"cmd\">{_esc(MATRIX_CHECK)}</code></p>"
                "</div></details>"
            )
        out.append("".join(panels))
    return "".join(out)


def render_html(generated: str, records: list[dict], summary: dict,
                live: dict | None = None) -> str:
    topbar = (
        '<header class="topbar cockpit-header"><div>'
        "<h1>Flagship Applications</h1>"
        '<p class="sub">Build logs, build products, and test-suite results '
        f"for all nine flagship applications across all {len(VARIANT_ORDER)} "
        "canonical compiler/runtime target variants</p>"
        f"<p class=\"meta\">Generated {_esc(generated)} &middot; "
        f"source: {_esc(str(STATUS_REL))}</p>{_live_banner(live)}</div></header>")
    return (
        "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
        "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
        "<title>Flagship Applications Dashboard</title>\n<style>\n" + CSS
        + "\n" + _chrome_css()
        + "\n</style>\n</head>\n<body>\n<script>try{var s=null;try{s=localStorage.getItem("
        "'ghc_jvm_theme')}catch(e){}if(s){document.documentElement.setAttribute("
        "'data-theme',s)}}catch(e){}try{if(location.protocol!=='file:')document.documentElement.setAttribute('data-live','1')}catch(e){}</script>\n"
        + _render_nav() + "\n"
        f'<div class="shell cockpit-page">{topbar}'
        '<section><h2>Executive KPIs <span class="side">recomputed from '
        "recorded probe verdicts, on-disk evidence, and sampled target "
        "telemetry</span></h2>"
        f"{render_kpi_strip(summary)}</section>"
        '<section><h2>Conformance &amp; Target Matrix <span class="side">'
        "rows: 9 flagship apps plus aggregate footer; columns: canonical "
        "VARIANT_ORDER</span></h2>"
        f"{render_target_matrix(records, summary)}</section>"
        '<section><h2>Build Telemetry Dossiers <span class="side">'
        "expandable (app, target) panels: metric chips, memory/CPU-over-time "
        "charts, build products, build logs, and test-suite run logs</span></h2>"
        f"{render_dossiers(records)}</section>"
        "<footer>Deterministic zero-LLM render of flagship-apps-status.json. "
        "Every variant column comes from scripts/compiler_variants.py; "
        "every telemetry number comes from a real sampled build, and "
        "targets with no recorded run stay honestly PENDING. No "
        "full-executable upstream build is claimed: every app is a probe "
        "closure or admission-evidence slice until its blocker is linked. "
        'Sibling view: <a href="project-dashboard.html">'
        "project-dashboard.html</a>.</footer></div>\n"
        "<script>\n" + _theme_toggle_js() + "\n</script>\n"
        "<script>\n" + _redact_toggle_js() + "\n</script>\n"
        "<script>\n" + _live_client_js() + "\n</script>\n"
        "<script>\n" + _annotate_client_js() + "\n</script>\n"
        "<script>\n" + CHART_JS + "\n</script>\n"
        "</body>\n</html>\n")


def render_snapshot(generated: str, records: list[dict],
                    summary: dict, live: dict | None = None) -> dict:
    snapshot = {
        "schema_version": SCHEMA_VERSION,
        "generated_utc": generated,
        "source": {"file": str(STATUS_REL)},
        "summary": summary,
        "variants": _variant_dicts(),
        "apps": [
            {
                "name": r["name"], "package": r["package"],
                "version": r["version"], "kind": r["kind"],
                "verdict": r["verdict"], "scope": r["scope"],
                "blocker": r["blocker"],
                "probes_pass": r["probes_pass"],
                "probes_total": r["probes_total"],
                "pass_pct": r["pass_pct"],
                "cli_parity": r["cli_parity"],
                "products_verified": r["products_verified"],
                "products_total": r["products_total"],
                "products_bytes": r["products_bytes"],
                "check_cmd": r["check_cmd"],
                "products": r["products"],
                "targets": [
                    {
                        "variant": t["variant"],
                        "label": t["label"],
                        "short_label": t["short_label"],
                        "status": t["status"],
                        "wall_seconds": t["wall_seconds"],
                        "peak_rss_mb": t["peak_rss_mb"],
                        "avg_cpu_pct": t["avg_cpu_pct"],
                        "peak_cpu_pct": t["peak_cpu_pct"],
                        "samples": t["samples"],
                        "truncated": t["truncated"],
                        "build": t["build"],
                        "tests": t["tests"],
                        "products": t["products"],
                        "note": t["note"],
                        "live_badge": t.get("live_badge", ""),
                        "live_badge_class": t.get("live_badge_class",
                                                   "slate"),
                        "live_refused": bool(t.get("live_refused", False)),
                    }
                    for t in r["targets"]
                ],
            }
            for r in records
        ],
    }
    if live is not None:
        snapshot["live_wave1"] = live
    return snapshot


def render_markdown(generated: str, records: list[dict], summary: dict) -> str:
    short = {key: _VARIANT_META[key]["short_label"]
             for key in VARIANT_ORDER}
    _live_acc = sum(1 for r in records for t in r["targets"]
                    if t.get("live_badge") == "LIVE Linux-9")
    _live_ref = sum(1 for r in records for t in r["targets"]
                    if t.get("live_refused"))
    _live_warn = next((t.get("live_warning") for r in records
                       for t in r["targets"] if t.get("live_warning")),
                      None)
    _live_lines = ([f"Live Linux-9 wave1 (`{WAVE1_REL}`): {_live_acc} "
                    f"accepted / {_live_ref} refused"
                    + (f"; {_live_warn}" if _live_warn else "") + ".", ""]
                   if _live_acc or _live_ref else [])
    lines = [
        f"# FLAGSHIP-DASHBOARD — nine-app, {len(VARIANT_ORDER)}-variant build & telemetry status",
        "",
        f"Generated {generated}; source `{STATUS_REL}`.",
        "",
        "Canonical variants (from `scripts/compiler_variants.py`, "
        "`VARIANT_ORDER`; all in principle cross-compilers): "
        + "; ".join(f"{key} ({short[key]})" for key in VARIANT_ORDER)
        + ".",
        "",
        *_live_lines,
    ] + [
        f"Probe stubs passing: {summary['apps_passing']}/{summary['apps_total']}; "
        f"Target-built apps passing: {summary.get('target_apps_built', 0)}/{summary['apps_total']}; "
        f"build products verified: {summary['products_verified']}; "
        f"test-suite: {summary['probe_pass']}/{summary['probe_total']}; "
        f"CLI byte-identical apps: {summary['cli_byte_identical_apps']}/"
        f"{summary['cli_probed_apps']}; target cells with telemetry: "
        f"{summary['target_probed'] + summary['target_pass']}/"
        f"{summary['target_cells_total']} "
        f"({summary['target_pending']} pending, "
        f"{summary['target_fail']} fail).",
        "",
        "| app | " + " | ".join(short[k] for k in VARIANT_ORDER)
        + " | probe suite |",
        "| --- | " + " | ".join("---" for _ in VARIANT_ORDER) + " | --- |",
    ]
    for rec in records:
        cells = []
        for target in rec["targets"]:
            if target["wall_seconds"] is None:
                cells.append(target["status"])
            else:
                cells.append(
                    f"{target['status']} "
                    f"{target['wall_seconds']:.1f}s/"
                    f"{target['peak_rss_mb']:.0f}MB")
        suite = (f"{rec['probes_pass']}/{rec['probes_total']}"
                 if rec["probes_total"] else "n/a (driver)")
        lines.append(
            f"| {rec['name']} | " + " | ".join(cells) + f" | {suite} |"
        )
    lines += [
        "",
        "Each variant cell shows the recorded build status plus wall time "
        "and peak RSS when telemetry exists (PENDING = no sampled build "
        "recorded yet). Probe suite is the oracle-compiled live-probe or "
        "driver-admission result per app.",
        "",
        "No full-executable upstream build is claimed: every app is a probe "
        "closure or admission-evidence slice until its blocker links.",
        "",
    ]
    return "\n".join(lines)


def check_outputs(html_text: str, snapshot: dict,
                  records: list[dict]) -> list[str]:
    problems = []
    for name, text in (("HTML", html_text),
                       ("JSON", json.dumps(snapshot, sort_keys=True))):
        if _EMOJI_RE.search(text):
            problems.append(f"{name}: emoji/pictograph character detected")
    if _EXTERNAL_TAG_RE.search(html_text):
        problems.append("HTML: external <link>/<script> URL detected")
    if "backdrop-filter" in html_text:
        problems.append("HTML: backdrop-filter is banned")
    for token in ("linear-gradient", "radial-gradient", "conic-gradient"):
        if token in html_text:
            problems.append(f"HTML: {token} gradient is banned")
    if "Full Upstream" in html_text:
        problems.append("HTML: must not claim Full Upstream scope")
    names = [r["name"] for r in records]
    if sorted(names) != sorted(EXPECTED_APPS):
        problems.append(
            f"apps mismatch: got {sorted(names)}, want {sorted(EXPECTED_APPS)}")
    for rec in records:
        got = [t["variant"] for t in rec["targets"]]
        if got != list(VARIANT_ORDER):
            problems.append(
                f"{rec['name']}: target columns {got} != "
                f"{list(VARIANT_ORDER)}")
    for token in ("Executive KPIs", "Conformance &amp; Target Matrix",
                  "Build Telemetry Dossiers", "Memory &amp; CPU over time",
                  "Build products", "Build log", "Test-suite run log",
                  "Probe kernel logs", "Check commands", "cockpit-nav-wrap",
                  "ghc_jvm_theme", "scrollbar-gutter: stable",
                  "max-width: 1440px", "scripts/compiler_variants.py",
                  "VARIANT_ORDER"):
        if token not in html_text:
            problems.append(f"HTML: missing required section/token {token!r}")
    for key in VARIANT_ORDER:
        meta = _VARIANT_META[key]
        if _esc(meta["short_label"]) not in html_text:
            problems.append(f"HTML: missing variant header {key!r}")
        if f'title="{_esc(meta["description"])}"' not in html_text:
            problems.append(f"HTML: missing hover description {key!r}")
    has_samples = any(t["samples"] for r in records for t in r["targets"])
    if has_samples:
        if "tchart" not in html_text or "<svg" not in html_text:
            problems.append("HTML: executed targets must render SVG charts")
    pending = sum(1 for r in records for t in r["targets"]
                  if t["status"] == "PENDING")
    if ("No build telemetry recorded yet for this target" not in html_text
            and pending > 0):
        problems.append("HTML: missing honest empty-state box")
    for rec in records:
        for target in rec["targets"]:
            if target["status"] == "PASS":
                problems.append(
                    f"{rec['name']}/{target['variant']}: PASS target "
                    "status must never render (no full upstream build "
                    "is claimed; see Note [No PASS promotion])")
            anchor = _target_anchor(rec["name"], target["variant"])
            if f'id="{anchor}"' not in html_text:
                problems.append(f"HTML: missing dossier anchor #{anchor}")
            cell_href = f'href="#{anchor}"'
            if cell_href not in html_text:
                problems.append(f"HTML: matrix cell missing link {cell_href}")
    live = snapshot.get("live_wave1") if isinstance(snapshot, dict) else None
    if isinstance(live, dict):
        for reason in live.get("receipt_problems", []):
            problems.append(f"live_wave1: {reason}")
        for reason in live.get("refusals", []):
            problems.append(f"live_wave1: refused row: {reason}")
    problems += check_inline_js(html_text)
    return problems


def build(repo: Path, status_rel: Path = STATUS_REL,
          generated: str | None = None, *,
          wave1_rel: Path | None = None,
          live_now: str | None = None
          ) -> tuple[str, list[dict], dict, dict, str]:
    doc = _load_json(repo / status_rel)
    if generated is None:
        generated = datetime.datetime.now(datetime.timezone.utc).replace(
            second=0, microsecond=0).strftime("%Y-%m-%d %H:%M UTC")
    live_path = repo / (wave1_rel if wave1_rel is not None else WAVE1_REL)
    live_doc = _load_json(live_path) if live_path.is_file() else None
    live = (collect_live_wave1(live_doc, generated=live_now or generated)
            if live_doc is not None else None)
    if doc is None:
        snapshot: dict = {
            "schema_version": SCHEMA_VERSION,
            "generated_utc": generated,
            "source": {"file": str(status_rel)},
            "summary": summarize([]), "variants": _variant_dicts(),
            "apps": []}
        if live is not None:
            snapshot["live_wave1"] = live
        return (generated, [], summarize([]), snapshot, "")
    records = collect_apps(repo, doc)
    if live is not None:
        records = apply_live_wave1(records, live)
    summary = summarize(records)
    snapshot = render_snapshot(generated, records, summary, live=live)
    return (generated, records, summary, snapshot,
            render_html(generated, records, summary, live=live))


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Render flagship dashboard")
    ap.add_argument("--repo-root", default=".")
    ap.add_argument("--status-json", default=str(STATUS_REL))
    ap.add_argument("--wave1-json", default=str(WAVE1_REL))
    ap.add_argument("--out-html", default=str(HTML_REL))
    ap.add_argument("--out-json", default=str(JSON_REL))
    ap.add_argument("--out-md", default=str(MD_REL))
    ap.add_argument("--check", action="store_true")
    args = ap.parse_args(argv)

    repo = Path(args.repo_root).resolve()
    generated, records, summary, snapshot, html_text = build(
        repo, Path(args.status_json), wave1_rel=Path(args.wave1_json))
    problems = check_outputs(html_text, snapshot, records)
    # Determinism: identical inputs (including timestamp) must render byte-identical artifacts.
    _, records2, summary2, _, html_text2 = build(
        repo, Path(args.status_json), generated=generated,
        wave1_rel=Path(args.wave1_json))
    if html_text2 != html_text or summary2 != summary:
        problems.append("render is not deterministic")

    if args.check:
        if problems:
            print("flagship-dashboard --check FAILED:")
            for prob in problems:
                print(f"- {prob}")
            return 1
        print(f"flagship-dashboard --check OK ({summary['apps_total']} apps, "
              f"{summary['probe_pass']}/{summary['probe_total']} probes pass, "
              f"{summary['target_probed'] + summary['target_pass']}/"
              f"{summary['target_cells_total']} target cells with telemetry)")
        return 0
    if problems:
        print("flagship-dashboard FAILED:")
        for prob in problems:
            print(f"- {prob}")
        return 1
    (repo / args.out_html).write_text(html_text, encoding="utf-8")
    (repo / args.out_json).write_text(
        json.dumps(snapshot, indent=2, sort_keys=True) + "\n",
        encoding="utf-8")
    (repo / args.out_md).write_text(
        render_markdown(generated, records, summary), encoding="utf-8")
    print(f"wrote {args.out_html}, {args.out_json}, {args.out_md}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
