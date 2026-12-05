#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Validate inline JavaScript and static-HTML hygiene across all dashboards.

Extracts every ``<script>`` block from each generated HTML dashboard and runs
``node --check`` (external third-party JS parser, INV-QUAL-002) so syntax
errors such as a stray brace can never silently disable hover tooltips,
theme toggles, or auto-scroll again.

Usage::

    python3 scripts/check_dashboard_js.py
    python3 scripts/check_dashboard_js.py docs/reports/project-dashboard.html
"""

from __future__ import annotations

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


def lint_html_js(html: str, *, label: str = "<input>",
                 node_bin: str | None = None) -> list[str]:
    """Return a list of lint errors for ``html`` (empty list == valid)."""
    errors: list[str] = []
    opens = _SCRIPT_OPEN_RE.findall(html)
    blocks = _SCRIPT_BLOCK_RE.findall(html)
    if len(opens) != len(blocks):
        errors.append(
            f"{label}: unbalanced <script> tags "
            f"(open={len(opens)}, closed={len(blocks)})"
        )
        return errors

    node = node_bin or shutil.which("node")
    if not node:
        errors.append(f"{label}: 'node' binary not found for JS syntax check")
        return errors

    for idx, (attrs, body) in enumerate(blocks):
        if _EXTERNAL_SRC_RE.search(attrs):
            errors.append(
                f"{label}: script[{idx}] references external HTTP(S) src"
            )
            continue
        if not body.strip():
            continue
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
                timeout=45,
            )
            if proc.returncode != 0:
                detail = (proc.stderr or proc.stdout or "").strip()
                first_lines = "\n".join(detail.splitlines()[:5])
                errors.append(
                    f"{label}: script[{idx}] JS syntax error:\n{first_lines}"
                )
        finally:
            if tmp_path and os.path.exists(tmp_path):
                try:
                    os.unlink(tmp_path)
                except OSError:
                    pass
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
    for path in targets:
        # Single read per file: lint the in-memory text instead of
        # re-reading from disk for the success-path block count.
        if not path.is_file():
            all_errors.append(f"{path}: file not found")
            continue
        html = path.read_text(encoding="utf-8")
        errs = lint_html_js(html, label=str(path))
        if errs:
            all_errors.extend(errs)
        else:
            blocks = len(_SCRIPT_BLOCK_RE.findall(html))
            print(f"js-lint OK: {path} ({blocks} script blocks)")
    if all_errors:
        for err in all_errors:
            print(f"js-lint FAILED: {err}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
