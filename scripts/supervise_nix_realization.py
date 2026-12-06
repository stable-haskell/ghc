#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Rule-14 supervisor, v2: fixes the blocking "silent store build" defect.

## The defect this fixes

The v1 supervisors (e.g. ``oracle/0001/evidence/
2026-09-02T100000Z-0020-c3-host-link-first-realization/supervise.py`` and
``agent-scratch/2026-09-02-second-realization/delete_and_rebuild.py``'s
``rebuild`` subcommand) measure "no output" purely from the byte size of
their own captured ``nix build -L`` log. That is correct for a link pass
or a small package, but the *next* realization coerces ``-j1`` for ALL
host compiles, not just link passes: ~3,051 modules serialised, with a
single package (``ghc``, ~690 modules) able to compile for over 60
minutes. GHC's own per-module progress output for a store build does not
reach the nix log at all -- cabal-install captures it into
``$out/stage*/logs/<pkg>`` instead, and those files are written directly
into the (not-yet-registered) store path and are visible on disk *during*
the build. So the v1 no-output detector goes silent for the length of an
entire serial package compile and kills a perfectly healthy build well
before the (unchanged) 3600s cap should ever fire.

## The fix

The progress detector below treats growth under BOTH signals as progress:

  1. the captured nix log's byte size (as before), and
  2. any file under ``$out/stage*/logs/**`` -- new or growing, resampled
     from disk on every poll (not a fixed list decided at start, so a
     freshly created per-package log file counts the moment it appears).

The 3600s no-output cap and the 14400s wall cap are themselves UNCHANGED:
a genuinely hung build must still be killed. Only the source of the
"is anything happening" signal changed.

## Rule-14 envelope (unchanged from the reference implementations)

Build by drv path with no flake evaluation; ``--offline --option
substitute false --max-jobs 1 --cores 4``; never ``--check`` or
``--rebuild``; 14400s wall cap; 3600s no-output cap; SIGTERM-then-SIGKILL
process-group cleanup on either cap; refuses to run without an
``AUTHORIZED`` marker; success is decided with
``scripts/nix_realization_evaluate.py::path_info_ok`` on the
*default* store -- never ``nix path-info --store local``, which fails on
this multi-user host with a big-lock permission error.

``path_info_ok`` declares its ``run`` parameter keyword-only with NO
default (``scripts/nix_realization_evaluate.py:48``). The v1 first-
realization supervisor called it as ``path_info_ok(EXPECTED_OUT)`` --
missing ``run=`` -- which raised ``TypeError`` only AFTER a 43-minute
build had already finished, discarding the outcome record. ``evaluate_
success`` below is the one call site that matters; it is exercised
directly in the test suite with a stubbed ``run``, not just indirectly
through ``path_info_ok``'s own unit tests -- that gap is exactly how the
original defect survived.
"""
from __future__ import annotations

import argparse
import dataclasses
import json
import os
import signal
import subprocess
import sys
import time
from pathlib import Path
from typing import Callable, Dict, Optional, Tuple

HERE = Path(__file__).resolve().parent
# Review 983, H4. This read `HERE.parents[1]` with the comment
# "agent-scratch/<dir> -> repo root", which was true while the file lived in
# `agent-scratch/<dir>/`. It now lives in `scripts/`, so parents[1] overshot by
# one and ROOT pointed at the directory ABOVE the repository. Consequences:
# SCRIPTS named a path that does not exist, so the sys.path insert below was
# inert and the `nix_realization_evaluate` import succeeded only because a
# script's own directory is added to sys.path automatically; and the nix build
# at run_build(cwd=ROOT) ran outside the repository.
ROOT = HERE.parent  # scripts/ -> repo root
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

from nix_realization_evaluate import path_info_ok  # noqa: E402

WALL_CAP_DEFAULT = 14400
NO_OUTPUT_CAP_DEFAULT = 3600
POLL_INTERVAL_DEFAULT = 15.0

# $out/stage1/logs/<pkg>, $out/stage2/logs/<pkg>, ... -- cabal-install's
# per-package build logs, written directly into the (pre-registration)
# store path while a store build is running.
OUT_LOG_GLOB = "stage*/logs/**/*"


# ---------------------------------------------------------------------------
# Progress detector: pure core. No filesystem, no clock, no subprocess --
# takes already-sampled values so it is exhaustively unit-testable with
# injected clock and filesystem (see test_supervise_v2.py).
# ---------------------------------------------------------------------------


@dataclasses.dataclass
class ProgressState:
    """``last_out_sizes`` is the FULL re-sampled {relpath: size} map from
    the previous poll, not a fixed set of paths decided at start -- a
    per-package log file that did not exist yet at the previous poll
    compares as "new" (``prev is None``) the moment it is first seen, and
    counts as growth exactly like an existing file's size increasing
    would."""

    started: float
    last_growth: float
    last_nix_size: int = -1
    last_out_sizes: Dict[str, int] = dataclasses.field(default_factory=dict)


def initial_state(now: float) -> ProgressState:
    return ProgressState(started=now, last_growth=now, last_nix_size=-1, last_out_sizes={})


def poll_progress(
    state: ProgressState,
    now: float,
    nix_log_size: int,
    out_log_sizes: Dict[str, int],
) -> ProgressState:
    """One polling tick. "Growth" (progress) is:

      - the captured nix log's byte size increased since the last poll, OR
      - any path under ``$out/stage*/logs/**`` is new since the last poll
        (not present in ``state.last_out_sizes``), OR
      - any such path's size increased since the last poll.

    Shrinking or disappearing files (log rotation, a file vanishing
    between polls) never counts as growth; they simply update the
    baseline for the next comparison.
    """
    grew = nix_log_size > state.last_nix_size
    if not grew:
        for path, size in out_log_sizes.items():
            prev = state.last_out_sizes.get(path)
            if prev is None or size > prev:
                grew = True
                break
    return ProgressState(
        started=state.started,
        last_growth=now if grew else state.last_growth,
        last_nix_size=nix_log_size,
        last_out_sizes=dict(out_log_sizes),
    )


def stop_reason(
    state: ProgressState,
    now: float,
    wall_cap: float,
    no_output_cap: float,
) -> Optional[str]:
    """The two caps are independent and neither is changed by this fix:

      - ``wall_cap`` fires on elapsed time since start, regardless of how
        much progress has been observed -- a build that never stops
        "growing" can still legitimately run out its wall budget.
      - ``no_output_cap`` fires on elapsed time since the last observed
        growth on EITHER signal (nix log or $out/stage*/logs).
    """
    if now - state.started > wall_cap:
        return "wall_cap"
    if now - state.last_growth > no_output_cap:
        return "no_output_cap"
    return None


# ---------------------------------------------------------------------------
# Filesystem sampling: the only pieces that touch real disk. Kept tiny and
# separate from poll_progress/stop_reason so the detector logic itself
# never needs a real file.
# ---------------------------------------------------------------------------


def sample_nix_log(log_path: Path) -> int:
    try:
        return log_path.stat().st_size
    except OSError:
        return 0


def sample_out_logs(expected_out: Optional[str]) -> Dict[str, int]:
    """Sizes of every file under ``$out/stage*/logs/**``.

    Returns ``{}`` -- never raises -- when ``expected_out`` is falsy, or
    the path does not exist yet (early in the build, before nix creates
    ``$out``), or the tree under it does not exist yet. This is the exact
    "early build" case: the detector simply falls back to nix-log growth
    until $out and its stage*/logs appear.
    """
    sizes: Dict[str, int] = {}
    if not expected_out:
        return sizes
    root = Path(expected_out)
    if not root.is_dir():
        return sizes
    try:
        for p in root.glob(OUT_LOG_GLOB):
            try:
                if p.is_file():
                    sizes[str(p.relative_to(root))] = p.stat().st_size
            except OSError:
                continue  # rotated/removed mid-glob; next poll resamples
    except OSError:
        pass
    return sizes


# ---------------------------------------------------------------------------
# Rule-14 envelope: argv construction and static guards.
# ---------------------------------------------------------------------------


def build_argv(drv: str, out_link: Path, *, max_jobs: int = 1, cores: int = 4) -> list:
    """Builds by drv path (``drv + "^out"``) -- no flake reference, hence
    no flake evaluation at launch."""
    return [
        "nix", "build", drv + "^out", "-L",
        "--max-jobs", str(max_jobs), "--cores", str(cores),
        "--offline", "--option", "substitute", "false",
        "--out-link", str(out_link),
    ]


def assert_envelope(argv: list) -> None:
    """Regression guard for the envelope itself: raises if a forbidden
    flag or a flake/file evaluation argument is present."""
    # Note [B3 envelope membership set]: each forbidden flag used to scan
    # the whole argv list (O(3N)). One set build serves all three ordered
    # checks with identical errors and precedence; the flake/file scan
    # below still walks argv in order afterwards.
    present = set(argv)
    for bad in ("--rebuild", "--check", "--store"):
        if bad in present:
            raise ValueError(f"envelope violation: {bad!r} present in argv")
    for a in argv:
        if a.startswith(".#") or a.startswith("git+") or a.endswith(".nix"):
            raise ValueError(f"envelope violation: flake/file evaluation argument {a!r}")


# ---------------------------------------------------------------------------
# Success evaluation -- the exact call site the v1 supervisor broke on.
# ---------------------------------------------------------------------------

Run = Callable[..., subprocess.CompletedProcess]


def evaluate_success(expected_out: str, *, run: Run = subprocess.run) -> Tuple[bool, str]:
    """Default store only, via ``nix_realization_evaluate.path_info_ok``.

    ``path_info_ok`` is ``def path_info_ok(expected_out: str, *, run: Run)``
    -- ``run`` is keyword-only with no default. Calling it as
    ``path_info_ok(expected_out)`` (as the v1 first-realization supervisor
    did) raises ``TypeError`` at the call site. Threading ``run`` through
    this wrapper (production default ``subprocess.run``, a stub in tests)
    means the exact call shape is exercised by the test suite, not just
    ``path_info_ok``'s own unit tests.
    """
    if not Path(expected_out).exists():
        return False, "out absent"
    return path_info_ok(expected_out, run=run)


# ---------------------------------------------------------------------------
# The supervised run loop.
# ---------------------------------------------------------------------------


def run_build(
    argv: list,
    *,
    cwd: Path,
    log_path: Path,
    expected_out: str,
    wall_cap: float,
    no_output_cap: float,
    poll_interval: float = POLL_INTERVAL_DEFAULT,
    monotonic: Callable[[], float] = time.monotonic,
    sleep: Callable[[float], None] = time.sleep,
    log_event: Callable[[str], None] = lambda msg: None,
) -> Tuple[int, Optional[str], ProgressState]:
    started = monotonic()
    with log_path.open("wb") as logf:
        proc = subprocess.Popen(
            argv, stdout=logf, stderr=subprocess.STDOUT, cwd=str(cwd), start_new_session=True
        )
        log_event(f"child_started pid={proc.pid} pgid={os.getpgid(proc.pid)}")
        state = initial_state(started)
        stop: Optional[str] = None
        while proc.poll() is None:
            sleep(poll_interval)
            now = monotonic()
            nix_size = sample_nix_log(log_path)
            out_sizes = sample_out_logs(expected_out)
            state = poll_progress(state, now, nix_size, out_sizes)
            stop = stop_reason(state, now, wall_cap, no_output_cap)
            if stop:
                log_event(f"killing pgid on {stop}")
                try:
                    os.killpg(os.getpgid(proc.pid), signal.SIGTERM)
                    sleep(10)
                    os.killpg(os.getpgid(proc.pid), signal.SIGKILL)
                except ProcessLookupError:
                    pass
                break
            log_event(
                f"heartbeat wall={now - started:.0f}s no_output={now - state.last_growth:.0f}s "
                f"nix_log_bytes={nix_size} out_log_files={len(out_sizes)}"
            )
        rc = proc.wait()
    return rc, stop, state


# ---------------------------------------------------------------------------
# CLI.
# ---------------------------------------------------------------------------


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--drv", required=True, help="path to the .drv to realise")
    p.add_argument("--expected-out", required=True, help="expected $out store path")
    p.add_argument("--evidence-dir", default=str(HERE), help="where logs/outcome.json/AUTHORIZED live")
    p.add_argument("--gate", default=None, help="AUTHORIZED marker path (default: <evidence-dir>/AUTHORIZED)")
    p.add_argument("--out-link", default=None, help="--out-link target (default: <evidence-dir>/out-link)")
    p.add_argument("--wall-cap", type=float, default=WALL_CAP_DEFAULT)
    p.add_argument("--no-output-cap", type=float, default=NO_OUTPUT_CAP_DEFAULT)
    p.add_argument("--poll-interval", type=float, default=POLL_INTERVAL_DEFAULT)
    p.add_argument("--max-jobs", type=int, default=1)
    p.add_argument("--cores", type=int, default=4)
    p.add_argument("--dry-run", action="store_true", help="print argv and gate results; launch nothing")
    return p


def main(argv: Optional[list] = None) -> int:
    args = build_parser().parse_args(argv)

    evidence_dir = Path(args.evidence_dir)
    evidence_dir.mkdir(parents=True, exist_ok=True)

    gate = Path(args.gate) if args.gate else evidence_dir / "AUTHORIZED"
    if not gate.is_file():
        print(f"refused: no AUTHORIZED marker at {gate}", file=sys.stderr)
        return 2
    if not Path(args.drv).is_file():
        print(f"refused: drv missing {args.drv}", file=sys.stderr)
        return 2
    if Path(args.expected_out).exists():
        print(f"refused: out already exists {args.expected_out}", file=sys.stderr)
        return 2
    if args.max_jobs != 1:
        print("refused: --max-jobs must be 1 (Rule-14 envelope)", file=sys.stderr)
        return 2

    out_link = Path(args.out_link) if args.out_link else evidence_dir / "out-link"
    argv_build = build_argv(args.drv, out_link, max_jobs=args.max_jobs, cores=args.cores)
    try:
        assert_envelope(argv_build)
    except ValueError as exc:
        print(f"refused: {exc}", file=sys.stderr)
        return 2

    if args.dry_run:
        print("DRY RUN (--dry-run): argv=" + " ".join(argv_build))
        return 0

    log_path = evidence_dir / "nix-build.stderr.log"
    wrap_path = evidence_dir / "wrapper.log"

    def log_event(msg: str) -> None:
        line = f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} {msg}"
        with wrap_path.open("a", encoding="utf-8") as f:
            f.write(line + "\n")
        print(line, flush=True)

    log_event(
        f"supervisor-v2 drv={args.drv} out={args.expected_out} wall={args.wall_cap}s "
        f"no_output={args.no_output_cap}s out_log_glob={OUT_LOG_GLOB!r} argv={' '.join(argv_build)}"
    )
    rc, stop, state = run_build(
        argv_build,
        cwd=ROOT,
        log_path=log_path,
        expected_out=args.expected_out,
        wall_cap=args.wall_cap,
        no_output_cap=args.no_output_cap,
        poll_interval=args.poll_interval,
        log_event=log_event,
    )

    ok, detail = evaluate_success(args.expected_out, run=subprocess.run)
    bin_ghc = Path(args.expected_out) / "bin" / "ghc"
    outcome = {
        "schema_version": 1,
        "kind": "supervisor-v2-outcome",
        "drv": args.drv,
        "expected_out": args.expected_out,
        "nix_exit": rc,
        "stop_reason": stop,
        "wall_seconds": time.monotonic() - state.started,
        "expected_out_exists": Path(args.expected_out).exists(),
        "path_info_ok": bool(ok),
        "path_info_detail": str(detail),
        "path_info_probe": "nix_realization_evaluate.path_info_ok (default store, run=subprocess.run)",
        "bin_ghc_ok": bin_ghc.is_file(),
        "out_link_target": os.readlink(out_link) if out_link.is_symlink() else None,
        "valid_realization": rc == 0 and bool(ok) and bin_ghc.is_file(),
        "progress_signals": ["nix_log_bytes", f"out:{OUT_LOG_GLOB}"],
    }
    (evidence_dir / "outcome.json").write_text(json.dumps(outcome, indent=2) + "\n", encoding="utf-8")
    log_event(
        f"done exit={rc} stop={stop} path_info_ok={ok} bin_ghc_ok={bin_ghc.is_file()} "
        f"valid={outcome['valid_realization']} wall={outcome['wall_seconds']:.1f}s"
    )
    return 0 if outcome["valid_realization"] else 1


if __name__ == "__main__":
    sys.exit(main())
