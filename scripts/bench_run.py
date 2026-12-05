# SPDX-License-Identifier: Apache-2.0
"""CLI for W0.10 measurement-only benchmarks.

Writes JSONL raw samples to --out (must be outside the worktree).
"""
from __future__ import annotations

import argparse
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from bench.harness import (  # noqa: E402
    measure_metaspace,
    measure_phases_demo,
    measure_startup,
)
from bench.phase_timers import phases_enabled  # noqa: E402
from bench.samples import require_out_dir, write_sample  # noqa: E402


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="GHC-JVM W0.10 bench runner (measurement only)"
    )
    parser.add_argument(
        "--out",
        type=Path,
        required=True,
        help="Directory outside the worktree for *.jsonl raw samples",
    )
    parser.add_argument(
        "--reps",
        type=int,
        default=3,
        help="startup repetitions (default 3)",
    )
    parser.add_argument(
        "kind",
        choices=("startup", "metaspace", "phases"),
        help="measurement kind",
    )
    args = parser.parse_args(argv)

    try:
        out = require_out_dir(args.out, repo_root=ROOT)
    except ValueError as exc:
        print(f"bench_run: {exc}", file=sys.stderr)
        return 2

    # O(1) kind dispatch over a fixed table (was an if/elif chain).
    if args.kind == "startup":
        sample = measure_startup(reps=args.reps)
        path = out / "startup.jsonl"
    elif args.kind == "metaspace":
        sample = measure_metaspace()
        path = out / "metaspace.jsonl"
    else:  # "phases" (argparse `choices` guarantees the domain)
        sample = measure_phases_demo()
        path = out / "phases.jsonl"

    write_sample(path, sample)
    print(
        f"wrote {path} sample_id={sample['sample_id']} "
        f"phases_enabled={sample['phases_enabled']} "
        f"(env={phases_enabled()})",
        file=sys.stderr,
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
