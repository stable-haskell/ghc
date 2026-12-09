#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Validate inline JavaScript and static-HTML hygiene across all dashboards.

Extracts every ``<script>`` block from each generated HTML dashboard and
parses them with the real ``node`` V8 parser (external third-party JS
parser, INV-QUAL-002) so syntax errors such as a stray brace can never
silently disable hover tooltips, theme toggles, or auto-scroll again.

Note [Single node invocation batching]: every inline ``<script>`` block
used to spawn its own cold ``node --check`` subprocess (~44 blocks across
7 dashboards), which timed out past 300s under fleet CPU load. All blocks
are now validated in ONE ``node`` invocation via a small harness that runs
``new vm.Script(code)`` per block (the same V8 parser ``node --check``
uses). A batch-harness infrastructure failure falls back to per-block
``node --check`` so diagnostics stay exact either way.

Usage::

    python3 scripts/check_dashboard_js.py
    python3 scripts/check_dashboard_js.py docs/reports/project-dashboard.html
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

DEFAULT_DASHBOARDS = (
    Path("docs/reports/project-dashboard.html"),
    Path("docs/reports/estimation-dashboard.html"),
    Path("docs/reports/perf-dashboard.html"),
    Path("docs/reports/testsuite-pixel-normal.html"),
    Path("docs/reports/flagship-dashboard.html"),
    Path("docs/reports/stackage-dashboard.html"),
    Path("docs/reports/ghc-ng-architecture.html"),
)

_SCRIPT_OPEN_RE = re.compile(r"<script\b([^>]*)>", re.IGNORECASE)
_SCRIPT_BLOCK_RE = re.compile(
    r"<script\b([^>]*)>(.*?)</script>", re.IGNORECASE | re.DOTALL
)
_EXTERNAL_SRC_RE = re.compile(r"""\bsrc\s*=\s*["']\s*https?:""", re.IGNORECASE)


_BATCH_HARNESS_JS = r"""'use strict';
// Single-invocation V8 syntax gate: parse every inline <script> block with
// `new vm.Script` (the same V8 parser `node --check` uses) and report per-
// block SyntaxErrors as JSON on stdout. Blocks arrive as JSON on stdin:
// [{"label": "...", "index": 0, "code": "..."}, ...].
const vm = require('vm');
let src = '';
process.stdin.setEncoding('utf8');
process.stdin.on('data', (c) => { src += c; });
process.stdin.on('end', () => {
  const blocks = JSON.parse(src);
  const results = [];
  for (const b of blocks) {
    try {
      new vm.Script(b.code, { filename: String(b.label) + '#script[' + b.index + ']' });
    } catch (e) {
      const stack = String((e && e.stack) || e);
      results.push({
        label: b.label,
        index: b.index,
        error: stack.split('\n').slice(0, 5).join('\n'),
      });
    }
  }
  process.stdout.write(JSON.stringify(results));
});
"""

_BATCH_TIMEOUT_S = 90
_FALLBACK_TIMEOUT_S = 45


def _check_one_block(node: str, label: str, idx: int, body: str) -> str | None:
    """Legacy per-block ``node --check``; returns an error string or None."""
    tmp_path = None
    try:
        with tempfile.NamedTemporaryFile(
            "w", suffix=".js", encoding="utf-8", delete=False
        ) as tf:
            tf.write(body)
            tmp_path = tf.name
        proc = subprocess.run(
            [node, "--check", tmp_path],
            capture_output=True,
            text=True,
            timeout=_FALLBACK_TIMEOUT_S,
        )
        if proc.returncode != 0:
            detail = (proc.stderr or proc.stdout or "").strip()
            first_lines = "\n".join(detail.splitlines()[:5])
            return (
                f"{label}: script[{idx}] JS syntax error:\n{first_lines}"
            )
        return None
    finally:
        if tmp_path and os.path.exists(tmp_path):
            try:
                os.unlink(tmp_path)
            except OSError:
                pass


def _split_inline(label: str, html: str) -> tuple[list[str], list[tuple[int, str]]]:
    """Split ``html`` into (static errors, [(block idx, code), ...]).

    Static errors (unbalanced tags, external src) need no node parser.
    """
    errors: list[str] = []
    opens = _SCRIPT_OPEN_RE.findall(html)
    blocks = _SCRIPT_BLOCK_RE.findall(html)
    if len(opens) != len(blocks):
        errors.append(
            f"{label}: unbalanced <script> tags "
            f"(open={len(opens)}, closed={len(blocks)})"
        )
        return errors, []
    inline: list[tuple[int, str]] = []
    for idx, (attrs, body) in enumerate(blocks):
        if _EXTERNAL_SRC_RE.search(attrs):
            errors.append(
                f"{label}: script[{idx}] references external HTTP(S) src"
            )
            continue
        if not body.strip():
            continue
        inline.append((idx, body))
    return errors, inline


def _run_batch(node: str,
               payload: list[dict]) -> list[dict] | None:
    """Parse every block in ONE ``node -e`` run; None on infra failure.

    Zero temp files by design: blocks travel over stdin, results come back
    over stdout, so a contended ``$TMPDIR`` cannot stall the gate.
    """
    try:
        proc = subprocess.run(
            [node, "-e", _BATCH_HARNESS_JS],
            input=json.dumps(payload),
            capture_output=True,
            text=True,
            timeout=_BATCH_TIMEOUT_S,
        )
        if proc.returncode != 0:
            return None
        results = json.loads(proc.stdout or "null")
        if not isinstance(results, list):
            return None
        return results
    except (OSError, ValueError, subprocess.SubprocessError):
        return None


def _format_batch_errors(results: list[dict]) -> dict[str, list[str]]:
    """Group harness results by label into ``lint_html_js``-shaped errors."""
    grouped: dict[str, list[str]] = {}
    for entry in results:
        if not isinstance(entry, dict):
            continue
        label = str(entry.get("label", "<input>"))
        idx = entry.get("index")
        detail = str(entry.get("error", "")).strip()
        first_lines = "\n".join(detail.splitlines()[:5])
        grouped.setdefault(label, []).append(
            f"{label}: script[{idx}] JS syntax error:\n{first_lines}"
        )
    return grouped


def lint_many_html(pairs: list[tuple[str, str]], *,
                   node_bin: str | None = None) -> dict[str, list[str]]:
    """Lint many ``(label, html)`` inputs in ONE node invocation.

    Returns ``{label: [errors]}`` (empty list == valid). Used by ``main``
    so a full run spawns exactly one ``node`` process no matter how many
    dashboards are checked.
    """
    node = node_bin or shutil.which("node")
    out: dict[str, list[str]] = {}
    payload: list[dict] = []
    fallback: dict[str, list[tuple[int, str]]] = {}
    for label, html in pairs:
        static_errors, inline = _split_inline(label, html)
        out[label] = static_errors
        if inline:
            fallback[label] = inline
            payload.extend(
                {"label": label, "index": idx, "code": body}
                for idx, body in inline
            )
    if not payload:
        return out
    if node is None:
        for label in fallback:
            out[label].append(
                f"{label}: 'node' binary not found for JS syntax check")
        return out
    # See Note [Single node invocation batching]: one node process parses
    # every block of every file; per-block `node --check` is only the
    # infra-failure fallback so diagnostics stay exact either way.
    results = _run_batch(node, payload)
    if results is not None:
        for label, errs in _format_batch_errors(results).items():
            out.setdefault(label, []).extend(errs)
        return out
    for label, inline in fallback.items():
        for idx, body in inline:
            err = _check_one_block(node, label, idx, body)
            if err is not None:
                out[label].append(err)
    return out


def lint_html_js(html: str, *, label: str = "<input>",
                 node_bin: str | None = None) -> list[str]:
    """Return a list of lint errors for ``html`` (empty list == valid)."""
    node = node_bin or shutil.which("node")
    static_errors, inline = _split_inline(label, html)
    if not inline:
        if node is None and not static_errors:
            # No blocks to parse, but node is still required to exist so a
            # missing parser can never silently pass a future block.
            return [f"{label}: 'node' binary not found for JS syntax check"]
        return static_errors
    if node is None:
        return static_errors + [
            f"{label}: 'node' binary not found for JS syntax check"]
    batched = _run_batch(
        node, [{"label": label, "index": idx, "code": body}
               for idx, body in inline])
    if batched is not None:
        return static_errors + _format_batch_errors(batched).get(label, [])
    errors = list(static_errors)
    for idx, body in inline:
        err = _check_one_block(node, label, idx, body)
        if err is not None:
            errors.append(err)
    return errors


def lint_file(path: Path, *, node_bin: str | None = None) -> list[str]:
    if not path.is_file():
        return [f"{path}: file not found"]
    html = path.read_text(encoding="utf-8")
    return lint_html_js(html, label=str(path), node_bin=node_bin)


def main(argv: list[str] | None = None) -> int:
    args = sys.argv[1:] if argv is None else argv
    targets = [Path(a) for a in args] if args else [
        p for p in DEFAULT_DASHBOARDS if p.is_file()
    ]
    if not targets:
        print("check_dashboard_js FAILED: no dashboard HTML files found",
              file=sys.stderr)
        return 1
    all_errors: list[str] = []
    # Single read per file, single node invocation for the whole run: lint
    # the in-memory texts in one batch instead of spawning node per block
    # (or even per file), which timed out past 300s under fleet CPU load.
    pairs: list[tuple[str, str]] = []
    for path in targets:
        if not path.is_file():
            all_errors.append(f"{path}: file not found")
            continue
        pairs.append((str(path), path.read_text(encoding="utf-8")))
    by_label = lint_many_html(pairs)
    for label, _html in pairs:
        errs = by_label.get(label, [])
        if errs:
            all_errors.extend(errs)
        else:
            blocks = len(_SCRIPT_BLOCK_RE.findall(_html))
            print(f"js-lint OK: {label} ({blocks} script blocks)")
    if all_errors:
        for err in all_errors:
            print(f"js-lint FAILED: {err}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
