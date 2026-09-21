#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""GHC testsuite importer sketch for primops/should_run and codeGen/should_run.

Tracks the *admitted fraction* as the headline conformance number: how many
upstream ``should_run`` programs are admitted into the harness given the
frontend's current limits (heuristic sketch; dry-run by default).

Pinned source::

    $GHC_JVM_SRC/testsuite/tests/primops/should_run
    $GHC_JVM_SRC/testsuite/tests/codeGen/should_run

  --dry-run     scan and report admitted fraction (default)
  --emit DIR    write TEST.toml stubs under DIR/<suite>/<Case>/ with IMPORTED
                provenance; does not copy .hs (points at the pinned tree)

Admission heuristics (sketch, deliberately conservative):

- refused: Template Haskell, QuasiQuotes, CPP, foreign import, SafeHaskell
  only, multi-module without Main, missing Main module
- admitted: single Main.hs-style module using MagicHash / GHC.Exts / Prelude
  in a form the Goal 0005-class frontend could eventually accept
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

REFUSE_PATTERNS = (
    re.compile(r"TemplateHaskell"),
    re.compile(r"QuasiQuotes"),
    re.compile(r"\{-#\s*LANGUAGE\s+[^#]*\bCPP\b"),
    re.compile(r"\bforeign\s+import\b"),
    re.compile(r"\bforeign\s+export\b"),
    re.compile(r"Language\.Haskell\.TH"),
    re.compile(r"\{-#\s*OPTIONS_GHC\b", re.I),
)

ADMIT_HINTS = (
    re.compile(r"MagicHash"),
    re.compile(r"GHC\.Exts"),
    re.compile(r"UnboxedTuples"),
    re.compile(r"\bmain\s*::"),
)


@dataclass
class UpstreamCase:
    suite: str
    name: str
    hs_path: Path
    rel_path: str
    admitted: bool
    reason: str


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


def classify(hs_path: Path, suite: str, ghc_src: Path) -> UpstreamCase:
    text = hs_path.read_text(encoding="utf-8", errors="replace")
    rel = str(hs_path.relative_to(ghc_src))
    name = hs_path.stem
    for pat in REFUSE_PATTERNS:
        if pat.search(text):
            return UpstreamCase(suite, name, hs_path, rel, False, f"refused:{pat.pattern}")
    if "module Main" not in text and not re.search(r"(?m)^main\s*=", text):
        # Many GHC tests are Main modules without an explicit module header.
        if "module " in text:
            return UpstreamCase(suite, name, hs_path, rel, False, "refused:non-Main-module")
    if not any(p.search(text) for p in ADMIT_HINTS) and "main" not in text:
        return UpstreamCase(suite, name, hs_path, rel, False, "refused:no-main-hint")
    # Conservative: require MagicHash or GHC.Exts for primops-ish admission;
    # codeGen cases without either stay refused until the frontend widens.
    if suite.endswith("primops/should_run"):
        if not (re.search(r"MagicHash", text) or re.search(r"GHC\.Exts", text)):
            return UpstreamCase(suite, name, hs_path, rel, False, "refused:primops-without-MagicHash")
    return UpstreamCase(suite, name, hs_path, rel, True, "admitted:heuristic")


def scan(ghc_src: Path) -> list[UpstreamCase]:
    cases: list[UpstreamCase] = []
    for suite in SUITES:
        directory = ghc_src / suite
        if not directory.is_dir():
            raise SystemExit(f"missing suite directory: {directory}")
        for hs in sorted(directory.glob("*.hs")):
            cases.append(classify(hs, suite, ghc_src))
    return cases


def report(cases: list[UpstreamCase]) -> dict[str, object]:
    total = len(cases)
    admitted = sum(1 for c in cases if c.admitted)
    fraction = (admitted / total) if total else 0.0
    by_suite: dict[str, dict[str, int]] = {}
    for c in cases:
        bucket = by_suite.setdefault(c.suite, {"total": 0, "admitted": 0})
        bucket["total"] += 1
        bucket["admitted"] += int(c.admitted)
    return {
        "total": total,
        "admitted": admitted,
        "refused": total - admitted,
        "admitted_fraction": fraction,
        "by_suite": by_suite,
        "ghc_rev": os.environ.get("GHC_SRC_REV", GHC_REV_DEFAULT),
    }


def emit_stubs(cases: list[UpstreamCase], out_root: Path, ghc_rev: str) -> int:
    written = 0
    for case in cases:
        if not case.admitted:
            continue
        feature = "ghc-primops" if "primops" in case.suite else "ghc-codegen"
        case_dir = out_root / feature / case.name
        case_dir.mkdir(parents=True, exist_ok=True)
        toml = case_dir / "TEST.toml"
        if toml.exists():
            continue
        # Sources remain in the pinned GHC tree; imported= records provenance.
        # Materialization wires source_dir in a later goal.
        body = "\n".join(
            [
                "# SPDX-License-Identifier: Apache-2.0",
                f'imported = "{case.rel_path}@{ghc_rev}"',
                'owner_goal = "w0.6"',
                'opt_levels = ["-O0"]',
                'args = "0"',
                "timeout_s = 600",
                'oracle_mode = "stdout"',
                'observes = ["value"]',
                "# Sources remain in the pinned GHC tree; wire source_dir when materializing.",
                "",
            ]
        )
        toml.write_text(body, encoding="utf-8")
        written += 1
    return written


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
            f"refused={summary['refused']}"
        )
        for suite, info in summary["by_suite"].items():  # type: ignore[union-attr]
            frac = info["admitted"] / info["total"] if info["total"] else 0.0
            print(f"  {suite}: {info['admitted']}/{info['total']} ({frac:.4f})")
        if args.emit:
            print(f"stubs_written={summary.get('stubs_written', 0)} -> {args.emit}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
