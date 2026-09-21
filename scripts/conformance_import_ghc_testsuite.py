#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""GHC testsuite importer for primops/should_run and codeGen/should_run.

Headline metric (C6-3): *admitted fraction* =
  (compile-admit AND differential-pass) / (all.T entries of selected directories).

Until a real compile+run differential pipeline exists for upstream GHC tests,
this importer reports **admitted = 0** and explains why. Regex / text screens
are recorded only as ``text_screen_*`` diagnostics and never as admission.

Pinned source::

    $GHC_JVM_SRC/testsuite/tests/primops/should_run
    $GHC_JVM_SRC/testsuite/tests/codeGen/should_run

  --dry-run     scan all.T and report honest counts (default)
  --emit DIR    refused until stubs can carry .hs that --validate would accept
"""
from __future__ import annotations

import argparse
import os
import re
import sys
from dataclasses import dataclass
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

GHC_REV_DEFAULT = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
SUITES = (
    "testsuite/tests/primops/should_run",
    "testsuite/tests/codeGen/should_run",
)

# Diagnostic text screen only — never counts as admitted (C6-3).
REFUSE_PATTERNS = (
    re.compile(r"TemplateHaskell"),
    re.compile(r"QuasiQuotes"),
    re.compile(r"\{-#\s*LANGUAGE\s+[^#]*\bCPP\b"),
    re.compile(r"\bforeign\s+import\b"),
    re.compile(r"\bforeign\s+export\b"),
    re.compile(r"Language\.Haskell\.TH"),
    re.compile(r"\{-#\s*OPTIONS_GHC\b", re.I),
)

TEST_NAME_RE = re.compile(r"""test\s*\(\s*['\"]([^'\"]+)['\"]""")

# Pipeline gate: set when a real compile+differential driver exists.
DIFFERENTIAL_PIPELINE_READY = False
PIPELINE_BLOCK_REASON = (
    "no compile+run differential pipeline for upstream GHC should_run yet; "
    "admitted stays 0 until compile exit 0 AND differential pass are measured"
)


@dataclass
class UpstreamCase:
    suite: str
    name: str
    hs_path: Path | None
    rel_path: str
    # Honest admission (pipeline): always False until DIFFERENTIAL_PIPELINE_READY.
    admitted: bool
    reason: str
    # Diagnostic-only text screen (not admission).
    text_screen: str = "unknown"
    status: str = "refused"  # refused | compile_fail | run_diff | pass


def resolve_ghc_src(explicit: Path | None) -> Path:
    if explicit is not None:
        return explicit.resolve()
    env = os.environ.get("GHC_JVM_SRC")
    if env:
        return Path(env).resolve()
    raise SystemExit(
        "GHC_JVM_SRC is unset and --ghc-src was not given; "
        "run inside nix develop or pass --ghc-src"
    )


def parse_all_t(all_t: Path) -> list[str]:
    """Return test names declared in all.T (denominator units)."""
    if not all_t.is_file():
        return []
    text = all_t.read_text(encoding="utf-8", errors="replace")
    return TEST_NAME_RE.findall(text)


def text_screen_classify(hs_path: Path | None, suite: str) -> str:
    """Regex heuristic for diagnostics only — never admission."""
    if hs_path is None or not hs_path.is_file():
        return "refused:missing-hs"
    text = hs_path.read_text(encoding="utf-8", errors="replace")
    for pat in REFUSE_PATTERNS:
        if pat.search(text):
            return f"refused:{pat.pattern}"
    if "module Main" not in text and not re.search(r"(?m)^main\s*=", text):
        if "module " in text:
            return "refused:non-Main-module"
    if suite.endswith("primops/should_run"):
        if not (re.search(r"MagicHash", text) or re.search(r"GHC\.Exts", text)):
            return "refused:primops-without-MagicHash"
    if "main" not in text:
        return "refused:no-main-hint"
    return "text_screen:candidate"


def find_hs(suite_dir: Path, name: str) -> Path | None:
    direct = suite_dir / f"{name}.hs"
    if direct.is_file():
        return direct
    # Search one level of subdirectories (codeGen helpers live beside all.T).
    matches = list(suite_dir.glob(f"**/{name}.hs"))
    return matches[0] if matches else None


def scan(ghc_src: Path) -> list[UpstreamCase]:
    cases: list[UpstreamCase] = []
    for suite in SUITES:
        directory = ghc_src / suite
        if not directory.is_dir():
            raise SystemExit(f"missing suite directory: {directory}")
        names = parse_all_t(directory / "all.T")
        if not names:
            # Empty all.T: still a valid suite with zero tests.
            continue
        for name in names:
            hs = find_hs(directory, name)
            rel = str(hs.relative_to(ghc_src)) if hs is not None else f"{suite}/{name}.hs"
            screen = text_screen_classify(hs, suite)
            if not DIFFERENTIAL_PIPELINE_READY:
                cases.append(
                    UpstreamCase(
                        suite=suite,
                        name=name,
                        hs_path=hs,
                        rel_path=rel,
                        admitted=False,
                        reason=PIPELINE_BLOCK_REASON,
                        text_screen=screen,
                        status="refused",
                    )
                )
                continue
            # Future path: compile admit + differential pass (not wired yet).
            cases.append(
                UpstreamCase(
                    suite=suite,
                    name=name,
                    hs_path=hs,
                    rel_path=rel,
                    admitted=False,
                    reason="pipeline-not-implemented",
                    text_screen=screen,
                    status="refused",
                )
            )
    return cases


def report(cases: list[UpstreamCase]) -> dict[str, object]:
    total = len(cases)
    admitted = sum(1 for c in cases if c.admitted)
    pass_n = sum(1 for c in cases if c.status == "pass")
    compile_fail = sum(1 for c in cases if c.status == "compile_fail")
    run_diff = sum(1 for c in cases if c.status == "run_diff")
    refused = sum(1 for c in cases if c.status == "refused")
    fraction = (admitted / total) if total else 0.0
    by_suite: dict[str, dict[str, int]] = {}
    for c in cases:
        bucket = by_suite.setdefault(
            c.suite,
            {"total": 0, "admitted": 0, "refused": 0, "pass": 0, "compile_fail": 0, "run_diff": 0},
        )
        bucket["total"] += 1
        bucket["admitted"] += int(c.admitted)
        bucket[c.status] = bucket.get(c.status, 0) + 1
    text_candidates = sum(1 for c in cases if c.text_screen.startswith("text_screen:"))
    return {
        "total": total,
        "admitted": admitted,
        "admitted_fraction": fraction,
        "admitted_reason": PIPELINE_BLOCK_REASON if not DIFFERENTIAL_PIPELINE_READY else "",
        "refused": refused,
        "compile_fail": compile_fail,
        "run_diff": run_diff,
        "pass": pass_n,
        "text_screen_candidates": text_candidates,
        "by_suite": by_suite,
        "ghc_rev": os.environ.get("GHC_SRC_REV", GHC_REV_DEFAULT),
        "denominator": "all.T entries of selected directories",
        "numerator": "compile admit (exit 0) AND differential pass",
    }


def emit_stubs(cases: list[UpstreamCase], out_root: Path, ghc_rev: str) -> int:
    """Refuse to emit stubs without .hs that --validate would accept (C6-3)."""
    del cases, out_root, ghc_rev
    print(
        "REFUSED: --emit disabled until stubs include .hs (or source_dir) that "
        "--validate would accept; regex admission must not mint empty TEST.toml trees",
        file=sys.stderr,
    )
    return 0


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--ghc-src", type=Path, help="pinned GHC source root (default: $GHC_JVM_SRC)")
    parser.add_argument("--dry-run", action="store_true", default=True, help="report admitted fraction (default)")
    parser.add_argument("--emit", type=Path, help="write admitted TEST.toml stubs under this directory")
    parser.add_argument("--json", action="store_true", help="print the summary as JSON")
    args = parser.parse_args(argv)

    ghc_src = resolve_ghc_src(args.ghc_src)
    cases = scan(ghc_src)
    summary = report(cases)
    if args.emit:
        n = emit_stubs(cases, args.emit, str(summary["ghc_rev"]))
        summary["stubs_written"] = n
    if args.json:
        import json

        json.dump(summary, sys.stdout, indent=2, sort_keys=True)
        sys.stdout.write("\n")
    else:
        print(
            f"admitted_fraction={summary['admitted_fraction']:.4f} "
            f"admitted={summary['admitted']} total={summary['total']} "
            f"refused={summary['refused']} compile_fail={summary['compile_fail']} "
            f"run_diff={summary['run_diff']} pass={summary['pass']}"
        )
        print(f"admitted_reason={summary['admitted_reason']}")
        print(
            f"text_screen_candidates={summary['text_screen_candidates']} "
            f"(diagnostic only; not admission)"
        )
        for suite, info in summary["by_suite"].items():  # type: ignore[union-attr]
            print(
                f"  {suite}: admitted={info['admitted']}/{info['total']} "
                f"refused={info.get('refused', 0)} pass={info.get('pass', 0)}"
            )
        if args.emit:
            print(f"stubs_written={summary.get('stubs_written', 0)} -> {args.emit}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
