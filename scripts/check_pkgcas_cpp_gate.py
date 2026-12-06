#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""CI gate: NativeHsCpp-vs-``clang -E`` differential check for .pkg-cas.

Lane 42 (``[P0] zero-io-pkg-cas``): ``.pkg-cas`` projection is gated on a
deterministic ``NativeHsCpp``-vs-reference differential check. The reference
is the pinned external oracle (``clang -E -undef -traditional -x c``,
``cpp`` fallback) over the canonical ``native-hs/frontend-tools/corpus``
corpus plus generated real-pattern cases (see
``scripts/run_hs_cpp_oracle.py``).

Fail-closed contract: exit 0 ALLOWS ``.pkg-cas`` projection (every case
byte-identical or jointly refused); any divergence or one-sided refusal
BLOCKS projection with exit 1 and a per-case diagnostic diff. Environment
failures (no reference tool, no GHC driver build) BLOCK with exit 2 --
never a silent allow. Only the Python standard library is used.

Usage::

    python3 scripts/check_pkgcas_cpp_gate.py [--report PATH]
        [--work-dir DIR] [--keep-work] [--tool clang] [--driver PATH]
        [--corpus-dir DIR]

``--driver`` reuses a prebuilt oracle driver (see ``ensure_driver``) to
keep the gate fast; ``--corpus-dir`` pins an alternate corpus root
(must carry its own ``manifest.txt``) for adversarial probing.
"""

from __future__ import annotations

import argparse
import json
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

import run_hs_cpp_oracle as oracle

GATE_LANE = "lane42-pkgcas-cpp-ci"
DEFAULT_REPORT = ROOT / "docs" / "reports" / "pkgcas-cpp-ci-gate.json"
PKG_CAS_ENTRYPOINT = ROOT / "native-hs" / "pkg-cas" / "PkgCasPhaseHook.hs"

# Note [B3 Python Tooling Perf]
# Single-pass O(N) verdict assembly: the entrypoint display path is
# resolved with one ``relative_to`` attempt (no separate
# ``is_relative_to`` pre-scan), and BLOCK diagnostics stream in a
# single pass over the case records. Verdict JSON, stdout, and exit
# codes are unchanged.
# See Note [B3 Python Tooling Perf].

ALLOW = "ALLOW"
BLOCK = "BLOCK"


def run_gate(
    work: Path,
    tool_override: str | None = None,
    corpus_dir: Path | None = None,
    driver: Path | None = None,
) -> dict:
    """Run the differential oracle; return a JSON-serializable verdict.

    Never raises on case failures: they are recorded as ``projection:
    BLOCK``. Raises ``RuntimeError`` only on environment failures
    (missing tool/driver), which the caller also maps to BLOCK.
    """
    if corpus_dir is not None:
        oracle.CORPUS_DIR = Path(corpus_dir)
        oracle.MANIFEST_PATH = Path(corpus_dir) / "manifest.txt"
    if driver is not None:
        fixed = Path(driver)
        if not fixed.is_file():
            raise RuntimeError(f"pkgcas-cpp-ci-gate: driver not found: {fixed}")
        oracle.ensure_driver = lambda _work: fixed  # noqa: E731
    binary, _ = oracle.pick_tool(tool_override)
    records, summary, tool, version, padding = oracle.run_all(work, tool_override)
    _ = binary
    allowed = summary["failed"] == 0
    try:
        entrypoint = str(PKG_CAS_ENTRYPOINT.relative_to(ROOT))
    except ValueError:
        entrypoint = str(PKG_CAS_ENTRYPOINT)
    return {
        "generated_by": "scripts/check_pkgcas_cpp_gate.py",
        "lane": GATE_LANE,
        "tool": tool,
        "tool_version": version,
        "padding": padding,
        "corpus_dir": str(oracle.CORPUS_DIR),
        "pkgcas_entrypoint": entrypoint,
        "pkgcas_entrypoint_present": PKG_CAS_ENTRYPOINT.is_file(),
        "projection": ALLOW if allowed else BLOCK,
        "cases": records,
        "summary": summary,
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="NativeHsCpp-vs-clang CI gate for .pkg-cas projection."
    )
    parser.add_argument("--report", type=Path, default=DEFAULT_REPORT)
    parser.add_argument("--work-dir", type=Path, default=None)
    parser.add_argument("--keep-work", action="store_true")
    parser.add_argument("--tool", default=None)
    parser.add_argument("--driver", type=Path, default=None)
    parser.add_argument("--corpus-dir", type=Path, default=None)
    args = parser.parse_args(argv)

    work = args.work_dir
    temp_work = work is None
    if temp_work:
        work = Path(tempfile.mkdtemp(prefix="pkgcas-cpp-gate-"))
    try:
        try:
            verdict = run_gate(work, args.tool, args.corpus_dir, args.driver)
        except RuntimeError as exc:
            print(f"pkgcas-cpp-ci-gate: environment error: {exc}", file=sys.stderr)
            print("pkgcas-cpp-ci-gate: BLOCKED (.pkg-cas projection refused)",
                  file=sys.stderr)
            return 2
        args.report.parent.mkdir(parents=True, exist_ok=True)
        args.report.write_text(json.dumps(verdict, indent=2) + "\n",
                               encoding="utf-8")
        summary = verdict["summary"]
        if verdict["projection"] == ALLOW:
            print(
                f"pkgcas-cpp-ci-gate: PASS {summary['passed']}/"
                f"{summary['total']} ({verdict['tool']}); "
                ".pkg-cas projection ALLOWED"
            )
            return 0
        for record in verdict["cases"]:
            if record["status"] != "pass":
                print(f"FAIL {record['id']}: {record['detail']}")
        print(
            f"pkgcas-cpp-ci-gate: BLOCKED {summary['failed']}/"
            f"{summary['total']} failed; .pkg-cas projection refused",
            file=sys.stderr,
        )
        return 1
    finally:
        if temp_work and not args.keep_work:
            import shutil

            shutil.rmtree(work, ignore_errors=True)


if __name__ == "__main__":
    raise SystemExit(main())
