#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Native GHC 9.14 vs. JVM-GHC benchmark campaign runner (Section 12).

Orchestrates the three runtime modes (cold-e2e, phase-split, warm-jit) and
the five-category compiler matrix over the 25-family corpus, with byte-exact
differential oracle gating, paired-block statistics, and automatic JFR
diagnostic reruns. Raw evidence goes to append-only JSONL; the derived
summary is written separately.

Python is repository validation/orchestration tooling (INV-COMP-006): it never
becomes a dependency of a shipped compiler, launcher, daemon, or generated
program. Generated artifacts, logs, JFR files, and raw samples go to an
explicitly owned directory outside the repository.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import math
import os
import platform as platform_mod
import re
import shlex
import shutil
import signal
import socket
import subprocess
import sys
import time
from collections.abc import Callable, Sequence
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"
# perf_dashboard (canonical .hs hashing) lives in scripts/, harness
# modules in benchmarks/harness/; both must resolve identically no
# matter how this file is invoked (script, module, or wave wrapper).
for _dir in (str(HARNESS_DIR), str(ROOT / "scripts")):
    if _dir not in sys.path:
        sys.path.insert(0, _dir)

from collectors import (  # noqa: E402
    DEFAULT_COMPILE_TIMEOUT_S,
    DEFAULT_FORK_TIMEOUT_S,
    classify_wait,
    ensure_supervisor_binary,
    normalize_rss,
    run_supervised,
    split_daemon_accounting,
    track_child_pgid,
)


def _run_in_process_group(
    argv: Sequence[str],
    *,
    timeout_s: float,
    cwd: str | Path | None = None,
    env: dict[str, str] | None = None,
    capture_output: bool = True,
    check: bool = False,
) -> subprocess.CompletedProcess[bytes]:
    """Run ``argv`` in its own session and kill its process group on timeout/abort."""
    proc = subprocess.Popen(
        list(argv),
        stdout=subprocess.PIPE if capture_output else None,
        stderr=subprocess.PIPE if capture_output else None,
        stdin=subprocess.DEVNULL,
        start_new_session=True,
        cwd=str(cwd) if cwd is not None else None,
        env=env,
    )
    with track_child_pgid(proc.pid):
        try:
            stdout_b, stderr_b = proc.communicate(timeout=timeout_s)
        except subprocess.TimeoutExpired as exc:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except (ProcessLookupError, PermissionError):
                pass
            try:
                out_tail, err_tail = proc.communicate(timeout=5.0)
            except (OSError, subprocess.TimeoutExpired):
                out_tail, err_tail = b"", b""
            raise subprocess.TimeoutExpired(
                exc.cmd, exc.timeout, output=out_tail, stderr=err_tail
            ) from exc
        except BaseException:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except (ProcessLookupError, PermissionError):
                pass
            try:
                proc.wait(timeout=5.0)
            except (OSError, subprocess.TimeoutExpired):
                pass
            raise
    completed = subprocess.CompletedProcess(
        argv, proc.returncode, stdout_b or b"", stderr_b or b""
    )
    if check and proc.returncode != 0:
        raise subprocess.CalledProcessError(
            proc.returncode, argv, output=completed.stdout, stderr=completed.stderr
        )
    return completed
from compile_adapters import (  # noqa: E402
    BUILD_ROOT as FULL_BACKEND_BUILD_ROOT,
    COMPILERS,
    EXE_GHC_ENV,
    FRONTEND_COTUNE_FLAGS,
    SOURCE_REPO as FULL_BACKEND_SOURCE_REPO,
    CompileFailed,
    CompileRefused,
    ExeGhcDriver,
    FullBackendDriver,
    PRODUCTION_BOOT_JAR_ENV,
    artifact_footprint,
    boot_archive_provenance,
    build_command,
    build_composite_steps,
    ensure_fresh_boot_archive,
    exe_ghc_provenance,
    frontend_cotune_enabled,
    full_backend_provenance,
    generate_exports_stub_text,
    jvm_profile_defines,
    package_self_contained_jar,
    required_production_boot_jar,
    resolve_toolchain,
    suite_aot_state,
)
from protocol import (  # noqa: E402
    aggregate_phase_images,
    check_baseline_compatible,
    check_metrics_file,
    check_oracle,
    new_sample,
    parse_startup_trace,
    validate_sample,
)
from statistics import (  # noqa: E402
    block_bootstrap_ci,
    classify_compare,
    drop_censored_blocks,
    fork_statistic,
    log_mean_ratio,
    paired_ratios,
)
from jfr_hotlist import (  # noqa: E402
    DEFAULT_JFR_THRESHOLD,
    jfr_launch_argv,
    parse_jfr_hot_methods,
    should_trigger_jfr,
    write_hot_lists,
)

try:
    from perf_dashboard import (  # noqa: E402
        PROVENANCE_MODE_CANONICAL,
        canonical_source_hashes,
    )
except ImportError:  # pragma: no cover - sibling import surface
    PROVENANCE_MODE_CANONICAL = "canonical-hs-pipeline"

    def canonical_source_hashes(*args, **kwargs):  # type: ignore[no-redef]
        """Fail-closed fallback: no resolvable canonical sources."""
        return {}

MODE_ALIASES = {"cold": "cold-e2e", "phase": "phase-split", "warm": "warm-jit"}
# Note [Tier-4 Cold-Only Single-Shot Cells]:
# compile-module-graph and self-compile-hello execute bare single-shot
# `print` programs (the generated module-graph Main.hs, Hello.hs) that do
# not speak the BenchmarkHarness `--metrics-out` protocol which
# run_warm_cell mandates: the program exits 0 but never writes the
# metrics file, so every warm-jit fork on BOTH arms is ineligible and the
# cells summarize to `unpaired: native side has <2 blocks`,
# ratio=None, classification="unresolved" (Tier-4 remote campaigns run
# `--tier all --mode warm`). These cells are cold-only by nature (see the
# "Cold-only cells" accommodation in load_reuse_native); the campaign
# routes them through cold-e2e execution even in warm campaigns and
# records the honest cold-e2e per-cell mode. Tier 1-3 cells are untouched.
TIER4_COLD_ONLY_CELL_IDS = frozenset(
    {"compile-module-graph", "self-compile-hello"}
)


def aot_training_profile_for_mode(mode: str) -> str:
    """Shared-cache training profile for a campaign mode (pure).

    Both single-shot modes reuse the RTS-only ``"warm"`` recording: each
    program jar already embeds its own reachable ``hs/*`` set, so the
    shared cache only needs the RTS turn. Phase-split keeps the full
    boot-including ``"cold"`` recording. Unknown modes refuse loudly.
    """
    canonical = MODE_ALIASES.get(mode, mode)
    if canonical in ("cold-e2e", "warm-jit"):
        return "warm"
    if canonical == "phase-split":
        return "cold"
    raise ValueError(
        f"run_native_vs_jvm_bench: unknown AOT campaign mode {mode!r}"
    )


def aot_mode_label(aot_cache: object, training_profile: str) -> str:
    """Suite telemetry label for a resolved shared cache (pure).

    A missing cache always reports ``"disabled"``; otherwise the label
    follows the training profile (``"warm"`` -> ``"core-slim"``,
    ``"cold"`` -> ``"full"``). Unknown profiles refuse loudly.
    """
    if aot_cache is None:
        return "disabled"
    if training_profile == "warm":
        return "core-slim"
    if training_profile == "cold":
        return "full"
    raise ValueError(
        "run_native_vs_jvm_bench: unknown AOT training profile "
        f"{training_profile!r}"
    )


def build_suite_aot_block(
    aot_cache: object,
    train_ms: object,
    wall_start_s: object,
    mode: str,
) -> dict:
    """Top-level ``"aot"`` telemetry block (pure, never raises).

    Strictly OUTSIDE cell execution timings: ``aot_train_ms`` is the
    one-time shared-cache training/preparation elapsed,
    ``aot_cache_bytes`` the on-disk cache size, ``aot_cache_hit`` whether
    the cache was reused pre-existing (mtime predates ``wall_start_s``)
    rather than trained this campaign, and ``aot_mode`` one of
    ``"full"`` / ``"core-slim"`` / ``"disabled"``. Malformed inputs
    degrade to honest ``None``/``False``, never to fabricated numbers
    (INV-TEST-002).
    """
    try:
        train_value = float(train_ms)
        if not math.isfinite(train_value) or train_value < 0:
            train_value = None
    except (TypeError, ValueError):
        train_value = None
    cache_bytes: int | None = None
    cache_hit = False
    try:
        if aot_cache is not None:
            probe = Path(str(aot_cache))
            if probe.is_file():
                cache_bytes = probe.stat().st_size
                if isinstance(wall_start_s, (int, float)) and math.isfinite(
                    wall_start_s
                ):
                    cache_hit = (
                        probe.stat().st_mtime < float(wall_start_s)
                    )
    except (OSError, ValueError):
        cache_bytes = None
        cache_hit = False
    return {
        "aot_train_ms": train_value,
        "aot_cache_bytes": cache_bytes,
        "aot_cache_hit": bool(cache_hit),
        "aot_mode": str(mode),
    }


def cell_execution_mode(cell: dict, campaign_mode: str) -> str:
    """Per-cell execution mode honoring Note [Tier-4 Cold-Only Cells].

    Bare single-shot Tier-4 programs cannot satisfy the warm-jit metrics
    protocol, so under a warm-jit campaign they execute cold-e2e. Every
    other cell runs the campaign mode unchanged.
    """
    try:
        cell_id = cell.get("id")
    except AttributeError:
        return campaign_mode
    if (
        campaign_mode == "warm-jit"
        and cell_id in TIER4_COLD_ONLY_CELL_IDS
    ):
        return "cold-e2e"
    return campaign_mode


def reuse_record_for(
    reuse_native: dict,
    cell: dict,
    exec_mode: str,
    campaign_mode: str,
    opt: str,
) -> dict | None:
    """Native reuse entry for a cell executed under ``exec_mode``.

    Prefers the entry recorded under the cell's effective execution
    mode. A legacy warm-campaign summary records Tier-4 cold-only cells
    as zero-block ``unpaired_zero_blocks`` entries under warm-jit (see
    Note [Tier-4 Cold-Only Single-Shot Cells]); such an entry is
    accepted as-is so established warm A/B flows keep validating, and
    the existing ``unpaired_zero_blocks`` guard still skips any
    denominator substitution for it.
    """
    key = (cell["id"], cell["variant"], exec_mode, opt)
    recorded = reuse_native.get(key)
    if recorded is None and exec_mode != campaign_mode:
        legacy = reuse_native.get(
            (cell["id"], cell["variant"], campaign_mode, opt)
        )
        if isinstance(legacy, dict) and legacy.get(
            "unpaired_zero_blocks"
        ):
            return legacy
    return recorded


RUNTIMES = ("native", "temurin", "graalvm")
SUPERVISOR_BIN = HARNESS_DIR / "bench_supervisor"


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(65536), b""):
            h.update(chunk)
    return h.hexdigest()


def require_out_dir(out: Path) -> Path:
    """Raw evidence must live outside the worktree."""
    root = ROOT.resolve()
    candidate = out.resolve()
    if candidate == root or root in candidate.parents:
        raise ValueError(f"--out must be outside the repository: {out}")
    candidate.mkdir(parents=True, exist_ok=True)
    return candidate


def load_manifest() -> dict:
    with (SUITE_DIR / "manifest.json").open(encoding="utf-8") as fh:
        return json.load(fh)


def load_calibration(path: Path | None) -> dict:
    target = Path(path) if path else SUITE_DIR / "calibration" / "baseline-inputs.json"
    with target.open(encoding="utf-8") as fh:
        return json.load(fh)


def select_cells(manifest: dict, *, tier: str, only: list[str]) -> list[dict]:
    """Bound the campaign to the requested tier/family subset (Section 16).

    A full 25-family, three-runtime, multi-optimization campaign exceeds one
    shard; selection keeps every launch inside the bounded schedule.
    """
    wanted_tiers = (
        {1, 2, 3, 4}
        if tier == "all"
        else {int(part) for part in tier.split(",") if part}
    )
    only_set = set(only or [])
    cells = []
    for family in manifest["families"]:
        if family["tier"] not in wanted_tiers:
            continue
        if only_set and family["id"] not in only_set:
            continue
        for variant in family["variants"]:
            params = dict(family.get("parameters", {}))
            params.update(
                family.get("variant_parameters", {}).get(variant, {})
            )
            cells.append(
                {
                    "id": family["id"],
                    "tier": family["tier"],
                    "path": family["path"],
                    "variant": variant,
                    "parameters": params,
                }
            )
    return cells


def cell_key(cell: dict, runtime: str, mode: str, opt: str) -> str:
    return f"{cell['id']}:{cell['variant']}:{runtime}:{mode}:{opt}"


# Note [Budget-Truncated Campaigns]:
# `--budget-seconds` stops the campaign loop between cells. The cells
# that never execute must stay machine-readable on the summary
# (``skipped_cells``) and must never be covered by the top-level
# provenance claim: ``canonical_source_sha256`` names exactly the
# executed cells, so a truncated campaign is never mistaken for a
# complete one downstream (INV-TEST-002, INV-TEST-004).
def split_completed_cells(
    cells: Sequence[dict], completed_count: int
) -> tuple[list[dict], list[str]]:
    """Executed cells plus skipped ``<family>:<variant>`` slugs (pure).

    Splits the selected cells at ``completed_count``: the executed
    prefix keeps full cell dicts (for provenance scoping) while the
    unexecuted suffix is reduced to stable slugs. Never raises on
    malformed input (fail-closed to empty).
    """
    if isinstance(cells, (str, bytes)):
        return [], []
    try:
        total = list(cells or [])
    except TypeError:
        return [], []
    try:
        done = int(completed_count)
    except (TypeError, ValueError):
        done = 0
    done = max(0, min(done, len(total)))
    skipped: list[str] = []
    for cell in total[done:]:
        if not isinstance(cell, dict):
            continue
        skipped.append(f"{cell.get('id')}:{cell.get('variant')}")
    return total[:done], skipped


def load_resume(path: Path) -> set[str]:
    done = set()
    with path.open(encoding="utf-8") as fh:
        for line in fh:
            line = line.strip()
            if not line:
                continue
            try:
                record = json.loads(line)
            except json.JSONDecodeError:
                continue
            key = record.get("cell_key")
            if key:
                done.add(key)
    return done


def _reuse_entry_is_degenerate(entry: dict) -> bool:
    """True when a recorded cell has degenerate sub-tick native forks.

    A recorded ``native_fork_ns`` list containing a non-positive fork, or
    a present-but-missing ``native_geomean_ns`` alongside a recorded fork
    list, means the native timer could not resolve that cell (e.g. a
    sub-tick ``0 ns`` fork); such cells must stay ``unresolved`` and must
    never be replayed as positive ``[native_mean_ns, ...]`` forks.
    """
    fork_ns = entry.get("native_fork_ns")
    if isinstance(fork_ns, list) and fork_ns:
        for value in fork_ns:
            if isinstance(value, bool):
                return True
            if not isinstance(value, (int, float)):
                return True
            if not math.isfinite(value) or value <= 0:
                return True
        geomean_ns = entry.get("native_geomean_ns")
        if not (
            isinstance(geomean_ns, (int, float))
            and not isinstance(geomean_ns, bool)
            and math.isfinite(geomean_ns)
            and geomean_ns > 0
        ):
            return True
    return False


def _reuse_positive_finite(value: object) -> float | None:
    """Positive finite float value, else None (bools excluded)."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return None
    if not math.isfinite(value) or value <= 0:
        return None
    return float(value)


def _reuse_recorded_fork_values(entry: dict) -> list[float] | None:
    """Recorded per-fork native values, or None when unusable/legacy."""
    fork_ns = entry.get("native_fork_ns")
    if not isinstance(fork_ns, list) or len(fork_ns) < 2:
        return None
    values: list[float] = []
    for value in fork_ns:
        positive = _reuse_positive_finite(value)
        if positive is None:
            return None
        values.append(positive)
    return values


def load_reuse_native(
    path: Path,
) -> tuple[dict[tuple[str, str, str, str], dict], dict]:
    """Load recorded native denominators from a ``summary.json`` campaign.

    Returns ``(native_by_key, file_meta)`` where keys are
    ``(benchmark, variant, mode, opt_level)`` and values carry
    per-fork ``native_fork_ns`` / ``native_geomean_ns`` when recorded so
    replay keeps ``GM(native)`` exact (never substituting the arithmetic
    mean into geometric-mean ratios). Legacy summaries without per-fork
    data fall back to ``native_geomean_ns``, a ``ratio`` + JVM-mean
    reconstruction, and finally ``native_mean_ns``. Sub-tick
    ``unresolved`` cells are recorded with ``unpaired_degenerate`` so
    they replay as degenerate (never as a fabricated positive ratio).
    ``file_meta`` carries ``seed`` (the campaign ``--seed`` recorded in
    ``environment``, or None for older files) and ``path``. Accepts a
    ``summary.json`` object (``{"cells": [...]}``) or a bare cell list.
    Raises ValueError on missing/unreadable files or invalid shapes;
    cells without a usable native denominator are skipped (per-cell
    verification in :py:func:`main` fails closed).
    """
    try:
        raw = json.loads(Path(path).read_text(encoding="utf-8"))
    except FileNotFoundError as exc:
        raise ValueError(
            f"run_native_vs_jvm_bench: --reuse-native-from {path}: {exc}"
        ) from exc
    except (OSError, json.JSONDecodeError) as exc:
        raise ValueError(
            f"run_native_vs_jvm_bench: --reuse-native-from {path}: "
            f"cannot read campaign JSON: {exc}"
        ) from exc
    provenance_claim: dict | None = None
    if isinstance(raw, dict):
        cells = raw.get("cells")
        env = raw.get("environment") if isinstance(raw, dict) else None
        if isinstance(raw.get("provenance"), dict):
            provenance_claim = raw["provenance"]
    elif isinstance(raw, list):
        cells = raw
        env = None
    else:
        raise ValueError(
            f"run_native_vs_jvm_bench: --reuse-native-from {path}: "
            "expected a summary object or cell list"
        )
    if not isinstance(cells, list):
        raise ValueError(
            f"run_native_vs_jvm_bench: --reuse-native-from {path}: "
            "missing required field 'cells'"
        )
    class _ReuseMap(dict):  # key -> denominator record
        """Fail closed on conflicting duplicate keys (per-runtime cells
        legitimately repeat a key with the identical denominator)."""

        def __setitem__(self, key, value):  # type: ignore[override]
            pending = getattr(self, "_pending", None)
            if pending is not None:
                value.setdefault("canonical_source_sha256", pending[0])
                value.setdefault("stdout_byte_identical", pending[1])
            prior = self.get(key)
            if prior is not None:
                sig = ("native_mean_ns", "native_geomean_ns",
                       "native_fork_ns", "unpaired_degenerate",
                       "unpaired_zero_blocks")
                if any(prior.get(f) != value.get(f) for f in sig):
                    raise ValueError(
                        f"run_native_vs_jvm_bench: --reuse-native-from "
                        f"{path}: conflicting duplicate native "
                        f"records for {key}")
                return
            super().__setitem__(key, value)

    native_by_key: dict[tuple[str, str, str, str], dict] = _ReuseMap()

    for entry in cells:
        if not isinstance(entry, dict):
            continue
        benchmark = entry.get("benchmark")
        variant = entry.get("variant")
        if not benchmark or not variant:
            continue
        # INV-TEST-004 binding (w280-s5d): carry the recorded canonical
        # `.hs` hash and stdout-identity flag with the denominator so
        # reuse can refuse source/stdout drift instead of trusting it.
        entry_canonical = entry.get("canonical_source_sha256")
        if not isinstance(entry_canonical, str) and provenance_claim:
            _claim = provenance_claim.get("canonical_source_sha256")
            if isinstance(_claim, dict):
                entry_canonical = _claim.get(
                    f"{benchmark}:{variant}", _claim.get(str(benchmark)))
        entry_stdout = entry.get("stdout_byte_identical")
        native_by_key._pending = (  # type: ignore[attr-defined]
            entry_canonical if isinstance(entry_canonical, str) else None,
            entry_stdout)
        mean_ns = entry.get("native_mean_ns")
        try:
            blocks = int(entry.get("native_blocks", 0) or 0)
        except (TypeError, ValueError):
            blocks = 0
        try:
            jvm_blocks = int(entry.get("jvm_blocks", 0) or 0)
        except (TypeError, ValueError):
            jvm_blocks = 0
        key = (
            str(benchmark),
            str(variant),
            str(entry.get("mode", "")),
            str(entry.get("opt_level", entry.get("opt", ""))),
        )
        if (
            blocks == 0
            and jvm_blocks == 0
            and entry.get("classification") == "unresolved"
        ):
            # Cold-only cells (e.g. Tier-4 compile-module-graph /
            # self-compile-hello) record 0 blocks on both sides under
            # --tier all --mode warm; preserve that fact so warm A/B
            # --reuse-native-from runs do not reject the campaign while
            # crashed native cells (jvm_blocks > 0, native_blocks < 2)
            # still fail closed.
            native_by_key[key] = {
                "native_mean_ns": None,
                "native_blocks": 0,
                "unpaired_zero_blocks": True,
                "input_manifest_sha256": entry.get("input_manifest_sha256"),
            }
            continue
        fork_values = _reuse_recorded_fork_values(entry)
        geomean_ns = _reuse_positive_finite(entry.get("native_geomean_ns"))
        if fork_values is not None and isinstance(mean_ns, (int, float)) and not isinstance(mean_ns, bool) and math.isfinite(mean_ns) and mean_ns > 0 and blocks >= 2:
            # Healthy positive per-fork native samples: replay them even if
            # the reference JVM arm failed/mismatched (ratio is None).
            if geomean_ns is None:
                geomean_ns = float(math.exp(sum(
                    math.log(v) for v in fork_values
                ) / len(fork_values)))
            native_by_key[key] = {
                "native_mean_ns": float(mean_ns),
                "native_blocks": int(blocks),
                "native_fork_ns": list(fork_values),
                "native_geomean_ns": float(geomean_ns),
                "input_manifest_sha256": entry.get(
                    "input_manifest_sha256"),
            }
            continue
        if blocks >= 2 and (
            _reuse_entry_is_degenerate(entry)
            or (
                fork_values is None
                and (jvm_blocks is None or jvm_blocks >= 2)
                and _reuse_positive_finite(mean_ns) is not None
                and (
                    entry.get("classification") == "unresolved"
                    or entry.get("ratio") is None
                )
            )
        ):
            # Degenerate / unresolved sub-tick native cells (e.g.
            # bignum-arith-show:sentinel-t22671 warm, whose 0 ns fork
            # admits no ratio): never synthesize positive
            # [native_mean_ns, ...] forks. Record the degenerate fact so
            # --tier all --reuse-native-from runs accept the cell while
            # main replays a 0.0 fork that keeps it unresolved.
            mean_value = _reuse_positive_finite(mean_ns)
            native_by_key[key] = {
                "native_mean_ns": (
                    float(mean_value) if mean_value is not None else 0.0
                ),
                "native_blocks": int(blocks),
                "unpaired_degenerate": True,
                "input_manifest_sha256": entry.get("input_manifest_sha256"),
            }
            continue
        if (
            not isinstance(mean_ns, (int, float))
            or isinstance(mean_ns, bool)
            or not math.isfinite(mean_ns)
            or mean_ns <= 0
            or blocks < 2
        ):
            continue
        if geomean_ns is not None:
            native_by_key[key] = {
                "native_mean_ns": float(mean_ns),
                "native_blocks": int(blocks),
                "native_fork_ns": None,
                "native_geomean_ns": float(geomean_ns),
                "input_manifest_sha256": entry.get(
                    "input_manifest_sha256"),
            }
            continue
        ratio_value = _reuse_positive_finite(entry.get("ratio"))
        jvm_reference = _reuse_positive_finite(
            entry.get("jvm_geomean_ns"))
        if jvm_reference is None:
            jvm_reference = _reuse_positive_finite(
                entry.get("jvm_mean_ns"))
        if ratio_value is not None and jvm_reference is not None:
            # Legacy summary without per-fork data: reconstruct the
            # geometric-mean denominator GM(native) = GM(jvm) / ratio so
            # replay keeps GM(native) exact (GM is preserved; the stored
            # arithmetic native_mean_ns stays documented as-is).
            reconstructed = float(jvm_reference) / float(ratio_value)
            native_by_key[key] = {
                "native_mean_ns": float(mean_ns),
                "native_blocks": int(blocks),
                "native_fork_ns": None,
                "native_geomean_ns": float(reconstructed),
                "input_manifest_sha256": entry.get(
                    "input_manifest_sha256"),
            }
            continue
        native_by_key[key] = {
            "native_mean_ns": float(mean_ns),
            "native_blocks": int(blocks),
            "native_fork_ns": None,
            "native_geomean_ns": None,
            "input_manifest_sha256": entry.get("input_manifest_sha256"),
        }
    seed = None
    seed_src: dict = {}
    if isinstance(env, dict) and "seed" in env:
        seed_src = env
    elif isinstance(raw, dict) and "seed" in raw:
        seed_src = raw
    if seed_src:
        raw_seed = seed_src.get("seed")
        if isinstance(raw_seed, bool) or not isinstance(raw_seed, int):
            raise ValueError(
                f"run_native_vs_jvm_bench: --reuse-native-from {path}: "
                f"recorded seed {raw_seed!r} is not an int; refusing "
                "an unbindable reuse denominator")
        seed = int(raw_seed)
    return native_by_key, {"seed": seed, "path": str(path),
                            "provenance": provenance_claim}


def reuse_native_problems(
    native_by_key: dict,
    file_meta: dict | None,
    cells: Sequence[dict],
    *,
    mode: str,
    opt: str,
    seed: int | None = None,
    canonical_hashes: dict | None = None,
) -> list[str]:
    """Fail-closed binding check for ``--reuse-native-from`` (pure).

    A recorded denominator may be replayed only when every selected
    cell matches on benchmark+variant+mode+opt (via
    :func:`reuse_record_for`), the recorded ``--seed`` equals the
    current seed, the recorded input-manifest SHA-256 equals the
    current cell parameters hash, the recorded canonical ``.hs``
    SHA-256 equals the committed suite source hash, and stdout was
    recorded byte-identical (per entry or campaign provenance).
    Legacy bare-list summaries carry no provenance claim and skip the
    canonical/stdout legs; a present claim is verified strictly.
    Positive denominators without an input-manifest hash refuse;
    zero-block/degenerate records (no ratio is ever derived) keep
    their established accommodation.
    """
    problems: list[str] = []
    meta = file_meta if isinstance(file_meta, dict) else {}
    recorded_seed = meta.get("seed")
    if recorded_seed is not None and seed is not None \
            and recorded_seed != seed:
        problems.append(
            f"seed mismatch (recorded {recorded_seed} != current "
            f"{seed}); A/B arms must share the same --seed")
    provenance = meta.get("provenance")
    if not isinstance(provenance, dict):
        provenance = None
    if provenance is not None \
            and provenance.get("stdout_byte_identical") is not True:
        problems.append(
            "recorded provenance stdout_byte_identical is not True; "
            "refusing to reuse denominators from a campaign whose "
            "canonical .hs stdout did not match identically")
    claim_map = provenance.get("canonical_source_sha256") \
        if provenance else None
    hashes: dict = canonical_hashes if canonical_hashes is not None else {}
    for cell in cells or []:
        if not isinstance(cell, dict) or "id" not in cell \
                or "variant" not in cell:
            continue
        slug = f"{cell['id']}:{cell['variant']}"
        exec_mode = cell_execution_mode(cell, mode)
        recorded = reuse_record_for(
            native_by_key, cell, exec_mode, mode, opt)
        if recorded is None:
            problems.append(
                f"{slug}: no recorded native cell for "
                f"mode={exec_mode} opt={opt}")
            continue
        current_sha = hashlib.sha256(json.dumps(
            cell.get("parameters", {}), sort_keys=True).encode()
        ).hexdigest()
        recorded_sha = recorded.get("input_manifest_sha256")
        has_denominator = (
            recorded.get("native_mean_ns") is not None
            and not recorded.get("unpaired_zero_blocks")
            and not recorded.get("unpaired_degenerate"))
        if recorded_sha != current_sha \
                and (recorded_sha is not None or has_denominator):
            problems.append(
                f"{slug}: input-manifest mismatch (recorded "
                f"{recorded_sha} != current {current_sha}); "
                "re-record the native baseline")
        claimed = recorded.get("canonical_source_sha256")
        if isinstance(claim_map, dict) and claimed is None \
                and slug not in claim_map \
                and str(cell["id"]) not in claim_map:
            problems.append(
                f"{slug}: recorded provenance carries no "
                "canonical_source_sha256 for this cell")
        elif claimed is not None:
            expected = hashes.get(slug, hashes.get(str(cell["id"])))
            if expected is None or str(claimed) != str(expected):
                problems.append(
                    f"{slug}: canonical_source_sha256 mismatch "
                    f"(recorded {claimed} != canonical {expected}); "
                    "reused denominator must come from the identical "
                    "committed .hs sources")
        entry_stdout = recorded.get("stdout_byte_identical")
        if entry_stdout is not None and entry_stdout is not True:
            problems.append(
                f"{slug}: recorded stdout_byte_identical is not True")
    return problems


def _module_graph_cache_key(
    *, modules: int, functions: int, seed: str, generator: Path,
) -> str:
    """Content key for one materialized module graph.

    The generator is deterministic in (modules, functions, seed), so
    identical parameters yield byte-identical trees; hashing the
    generator script itself invalidates the cache when the generator
    changes. The exact argv values ride the key so a future seed/flag
    parametrization can never alias an older tree.
    """
    digest = hashlib.sha256()
    digest.update(f"{modules}\0{functions}\0{seed}\0".encode())
    try:
        digest.update(generator.read_bytes())
    except OSError:
        digest.update(str(generator).encode())
    return digest.hexdigest()


def _module_graph_cache_dir(build_dir: Path, key: str) -> Path | None:
    """Campaign cache dir for one module-graph key, if resolvable.

    ``build_dir`` is ``<out>/build/<cell>/<variant>/<compiler>/<opt>``,
    so the cache lives at ``<out>/build/_module-graph-cache/<key>`` and
    is shared by every Tier-4 compile cell with identical graph
    parameters. Returns None when the layout is unexpected (callers
    fall back to uncached generation).
    """
    try:
        if build_dir.parents[3].name != "build":
            return None
        return build_dir.parents[3] / "_module-graph-cache" / key
    except IndexError:
        return None


def materialize_module_graph(cell: dict, build_dir: Path) -> Path:
    """Freeze the 16-module Haskell graph into the staging directory.

    Runs generate_modules.py (never passed to GHC as a source) and returns
    the generated Main.hs that the compiler actually consumes.

    Identical graphs are generated once per campaign and shared: the
    --compile matrix fans one (modules, functions, seed) triple out over
    compilers x scopes x prunes x opts, and every Tier-4 runtime build
    re-derives the same tree. The cache is content-keyed (parameters +
    generator bytes), so sharing is byte-identical by construction; a
    partial cache (no Main.hs) or a generator failure regenerates (or
    fails closed with CompileRefused) exactly as before.
    """
    params = cell.get("parameters", {})
    modules = int(params.get("modules", 16))
    functions = int(params.get("functions_per_module", 32))
    srcgen = build_dir / "srcgen"
    main_hs = srcgen / "Main.hs"
    if main_hs.is_file():
        return main_hs
    generator = SUITE_DIR / "tier4" / "compile-module-graph" / "generate_modules.py"
    key = _module_graph_cache_key(
        modules=modules, functions=functions, seed="0",
        generator=generator,
    )
    cache_srcgen: Path | None = None
    cache_dir = _module_graph_cache_dir(build_dir, key)
    if cache_dir is not None:
        cache_srcgen = cache_dir / "srcgen"
        if (cache_srcgen / "Main.hs").is_file():
            try:
                shutil.copytree(cache_srcgen, srcgen, dirs_exist_ok=True)
            except OSError:
                pass
            if main_hs.is_file():
                return main_hs
    srcgen.mkdir(parents=True, exist_ok=True)
    try:
        proc = _run_in_process_group(
            [sys.executable, str(generator),
             "--modules", str(modules),
             "--functions", str(functions),
             "--seed", "0",
             "--out", str(srcgen)],
            timeout_s=120.0,
        )
    except (OSError, subprocess.TimeoutExpired) as exc:
        raise CompileRefused(f"module-graph generation failed: {exc}")
    if proc.returncode != 0 or not main_hs.is_file():
        raise CompileRefused(
            "module-graph generation failed: "
            + proc.stderr.decode("utf-8", "replace")[-500:]
        )
    if cache_srcgen is not None and not (cache_srcgen / "Main.hs").is_file():
        try:
            cache_srcgen.parent.mkdir(parents=True, exist_ok=True)
            shutil.copytree(srcgen, cache_srcgen, dirs_exist_ok=True)
        except OSError:
            pass
    return main_hs


def resolve_cell_source(cell: dict, build_dir: Path) -> Path:
    """Map a family descriptor to the compilable source file.

    The compile-module-graph family materializes its generated Main.hs in
    the staging directory; generate_modules.py itself is never compiler
    input.
    """
    if cell["id"] == "compile-module-graph":
        return materialize_module_graph(cell, build_dir)
    src_dir = SUITE_DIR / cell["path"]
    descriptor = json.loads((src_dir / "bench.json").read_text(encoding="utf-8"))
    source = src_dir / descriptor["source"]
    if source.name == "generate_modules.py":
        return materialize_module_graph(cell, build_dir)
    return source


def harness_include_dirs(cell: dict) -> list[Path]:
    """Extra GHC -i roots: harness always, jstg for json-parse-render."""
    dirs = [HARNESS_DIR]
    if cell["id"] == "json-parse-render":
        dirs.append(ROOT / "native-hs" / "jstg")
    return dirs


_FULL_BACKEND_DRIVER: FullBackendDriver | None = None
_FULL_BACKEND_DRIVER_JAVA: str | None = None
_FULL_BACKEND_DRIVER_OPTS: tuple[str, ...] = ()


def get_full_backend_driver(
    java: str, compiler_java_opts: Sequence[str] = ()
) -> FullBackendDriver:
    """Return the shared warm batch driver, starting it once per campaign.

    The cache is keyed by ``(java, tuple(compiler_java_opts))``: changing
    the compiler flags restarts the batch driver cleanly so a treatment
    arm never inherits a baseline-compiled warm JVM (or vice versa).
    """
    global _FULL_BACKEND_DRIVER, _FULL_BACKEND_DRIVER_JAVA
    global _FULL_BACKEND_DRIVER_OPTS
    key = (java, tuple(compiler_java_opts))
    if _FULL_BACKEND_DRIVER is not None:
        if (
            _FULL_BACKEND_DRIVER_JAVA == java
            and _FULL_BACKEND_DRIVER_OPTS == key[1]
        ):
            return _FULL_BACKEND_DRIVER
        try:
            _FULL_BACKEND_DRIVER.stop()
        except Exception:  # noqa: BLE001
            pass
        _FULL_BACKEND_DRIVER = None
    driver = FullBackendDriver(
        java=java, compiler_java_opts=list(compiler_java_opts)
    )
    driver.start()
    _FULL_BACKEND_DRIVER = driver
    _FULL_BACKEND_DRIVER_JAVA = java
    _FULL_BACKEND_DRIVER_OPTS = key[1]
    return driver


def stop_full_backend_driver() -> None:
    global _FULL_BACKEND_DRIVER, _FULL_BACKEND_DRIVER_JAVA
    global _FULL_BACKEND_DRIVER_OPTS
    driver, _FULL_BACKEND_DRIVER = _FULL_BACKEND_DRIVER, None
    _FULL_BACKEND_DRIVER_JAVA = None
    _FULL_BACKEND_DRIVER_OPTS = ()
    if driver is not None:
        try:
            driver.stop()
        except Exception:  # noqa: BLE001
            pass


def _stage_full_backend_sources(
    cell: dict, build_dir: Path
) -> tuple[Path, list[Path], list[Path]]:
    """Copy benchmark Haskell (and FFI C) sources into isolated scratch."""
    import shutil as _shutil

    staging = build_dir / "full-backend-staging"
    if staging.exists():
        _shutil.rmtree(staging, ignore_errors=True)
    staging.mkdir(parents=True, exist_ok=True)
    harness_hs = HARNESS_DIR / "BenchmarkHarness.hs"
    if harness_hs.is_file():
        _shutil.copy2(harness_hs, staging / "BenchmarkHarness.hs")
    if cell["id"] == "compile-module-graph":
        main_hs = materialize_module_graph(cell, build_dir)
        srcgen = main_hs.parent
        for hs in sorted(srcgen.glob("*.hs")):
            if hs.name != "generate_modules.py":
                _shutil.copy2(hs, staging / hs.name)
    else:
        src_dir = SUITE_DIR / cell["path"]
        for hs in sorted(src_dir.glob("*.hs")):
            _shutil.copy2(hs, staging / hs.name)
        for extra in sorted(src_dir.glob("*.h")):
            _shutil.copy2(extra, staging / extra.name)
        for extra in sorted(src_dir.glob("*.c")):
            _shutil.copy2(extra, staging / extra.name)
    if cell["id"] == "json-parse-render":
        json_hs = ROOT / "native-hs" / "jstg" / "Jstg" / "Json.hs"
        if json_hs.is_file():
            dest = staging / "Jstg" / "Json.hs"
            dest.parent.mkdir(parents=True, exist_ok=True)
            _shutil.copy2(json_hs, dest)
    hs_files = sorted(staging.glob("*.hs"))
    hs_files += sorted((staging / "Jstg").glob("*.hs")) if (
        staging / "Jstg"
    ).exists() else []
    c_files = sorted(staging.glob("*.c"))
    return staging, hs_files, c_files


def _run_full_backend_frontend(
    staging: Path,
    hs_files: list[Path],
    opt: str,
    build_dir: Path,
    driver: FullBackendDriver,
) -> tuple[Path, Path, list[Path]]:
    """Run the pinned frontend; return (jstg_dir, ghc_dir, emitted)."""
    import os as _os
    import subprocess as _subprocess

    jstg_dir = build_dir / "full-backend-jstg"
    ghc_dir = build_dir / "full-backend-ghc"
    jstg_dir.mkdir(parents=True, exist_ok=True)
    ghc_dir.mkdir(parents=True, exist_ok=True)
    for old in jstg_dir.glob("*.jstg.json"):
        try:
            old.unlink()
        except OSError:
            pass
    frontend = driver.info.get("frontend") if driver.info else None
    if not frontend or not Path(frontend).is_file():
        frontend = str(FULL_BACKEND_BUILD_ROOT / "frontend" / "bin"
                       / "ghc-jvm-frontend")
    env = dict(_os.environ)
    try:
        tools_dir = (
            FULL_BACKEND_BUILD_ROOT / "boot-archive"
            / "frontend-tools-path.txt"
        ).read_text(encoding="utf-8").strip().splitlines()[0].strip()
        if tools_dir:
            env["PATH"] = tools_dir + _os.pathsep + env.get("PATH", "")
    except (OSError, IndexError):
        pass
    level = opt if opt in ("O0", "O1", "O2") else "O1"
    cotune_flags = (
        list(FRONTEND_COTUNE_FLAGS)
        if frontend_cotune_enabled(None, level)
        else []
    )
    argv = [
        str(frontend), "--jstg-out", str(jstg_dir), "-no-link",
        "-outputdir", str(ghc_dir), f"-i{staging}", f"-{level}",
        *cotune_flags,
        *[str(p) for p in hs_files],
    ]
    try:
        proc = _run_in_process_group(
            argv, timeout_s=120.0, cwd=str(staging), env=env,
        )
    except _subprocess.TimeoutExpired:
        raise
    except OSError as exc:
        raise CompileRefused(f"full-backend frontend not found: {exc}")
    if proc.returncode != 0:
        tail = proc.stderr.decode("utf-8", "replace")[-500:]
        raise CompileFailed(f"full-backend frontend failed: {tail}")
    emitted = sorted(jstg_dir.glob("*.jstg.json"))
    if not emitted:
        raise CompileFailed("full-backend frontend produced no JSTG")
    return jstg_dir, ghc_dir, emitted


def _compile_full_backend_c(
    staging: Path,
    ghc_dir: Path,
    jstg_dir: Path,
    c_files: list[Path],
    build_dir: Path,
) -> Path | None:
    """Compile companion C sources + exports stub into libffi_helper.dylib."""
    import subprocess as _subprocess

    if not c_files:
        return None
    headers: list[str] = []
    for search in (ghc_dir, jstg_dir):
        try:
            names = sorted(search.glob("*_stub.h"))
        except OSError:
            names = []
        for header in names:
            try:
                headers.append(header.read_text(encoding="utf-8"))
            except OSError:
                pass
    stub_text = generate_exports_stub_text(headers)
    stub_c = staging / "ghc_jvm_exports_stub.c"
    stub_c.write_text(stub_text, encoding="utf-8")
    dylib = build_dir / "libffi_helper.dylib"
    argv = [
        "/usr/bin/cc", "-dynamiclib", "-O1", "-Wno-everything",
        f"-I{FULL_BACKEND_SOURCE_REPO / 'include'}",
        f"-I{staging}", f"-I{ghc_dir}",
        *[str(p) for p in c_files], str(stub_c), "-o", str(dylib),
    ]
    try:
        proc = _run_in_process_group(argv, timeout_s=120.0)
    except _subprocess.TimeoutExpired:
        raise
    except OSError as exc:
        raise CompileRefused(f"full-backend C compiler not found: {exc}")
    if proc.returncode != 0 or not dylib.is_file():
        tail = proc.stderr.decode("utf-8", "replace")[-500:]
        raise CompileFailed(f"full-backend C compile failed: {tail}")
    return dylib


def build_full_backend_program(
    cell: dict,
    *,
    opt: str,
    build_dir: Path,
    out_jar: Path,
    driver: FullBackendDriver,
) -> dict:
    """Stage, frontend, batch-compile, and package one benchmark program."""
    staging, hs_files, c_files = _stage_full_backend_sources(cell, build_dir)
    if not hs_files:
        raise CompileRefused("full-backend found no Haskell sources")
    _jstg_dir, ghc_dir, emitted = _run_full_backend_frontend(
        staging, hs_files, opt, build_dir, driver
    )
    raw_jar = build_dir / "raw_program.jar"
    test_id = f"{cell['id']}:{cell['variant']}:{opt}"
    try:
        response = driver.compile(test_id, emitted, raw_jar)
    except (CompileRefused, CompileFailed, subprocess.TimeoutExpired):
        raise
    except Exception as exc:  # noqa: BLE001
        raise CompileFailed(f"full-backend batch compile failed: {exc}")
    if response.get("status") != "ok" or not raw_jar.is_file():
        raise CompileFailed(
            "full-backend batch compile refused: "
            f"{response.get('status')}: {response.get('message')}"
        )
    user_dylib = _compile_full_backend_c(
        staging, ghc_dir, _jstg_dir, c_files, build_dir
    )
    package_self_contained_jar(raw_jar, out_jar, user_dylib=user_dylib)
    return response


def hs_exe_ghc_selected(use_exe_ghc: bool | None = None) -> bool:
    """Production ``exe:ghc`` route for ``.hs`` JVM cells (Goal 0037).

    Default-on: an unspecified choice (``None``, the normal runner path)
    selects the unified stage1/ghc production door. Only an explicit
    ``False`` (``--no-use-exe-ghc`` / API ``use_exe_ghc=False``) or the
    adapter env opt-out ``GHC_JVM_USE_EXE_GHC=0`` selects the legacy
    batch route, preserving it as an expressly chosen diagnostic.
    Explicit compiler names (stage1-cli/ghcd/stage2/java-batch) are
    unaffected: they never consult this switch.
    """
    if use_exe_ghc is not None:
        return bool(use_exe_ghc)
    if os.environ.get(EXE_GHC_ENV) == "0":
        return False
    return True


def warm_persistent_compilers(
    *,
    out: Path,
    repo_root: Path,
    stage1: str | None,
    java: str,
    want_ghcd: bool,
    compiler_java_opts: Sequence[str] | None = None,
    use_exe_ghc: bool | None = None,
) -> None:
    """Best-effort pre-start of the persistent compiler JVMs (W20-6).

    The ``jvm-ghcd`` client connects-or-spawns its daemon and
    ``jvm-full-backend`` starts its batch JVM lazily on first use; without a
    warmup the first timed cell of a Tier-4/``--compile`` campaign would
    absorb the cold spawn. A tiny probe compile through the daemon client
    and a batch-driver start move both spawns out of the timed region.
    Every failure is swallowed: timed cells still report the real
    missing-prerequisite/compile-failed status exactly as before.

    The batch driver is warmed only when the legacy route was expressly
    selected (``use_exe_ghc=False``): the default production ``exe:ghc``
    route spawns no warm Java batch JVM, so starting one here would be
    implicit legacy startup in the normal ``.hs`` runner.
    """
    if not hs_exe_ghc_selected(use_exe_ghc):
        try:
            get_full_backend_driver(
                java, compiler_java_opts=list(compiler_java_opts or ())
            )
        except Exception:  # noqa: BLE001
            pass
    if not want_ghcd:
        return
    try:
        tool = resolve_toolchain(stage1 or "jvm-unknown-java25-ghc", name="jvm-ghcd")
        probe_dir = out / "build" / "_warm-ghcd"
        probe_dir.mkdir(parents=True, exist_ok=True)
        probe = probe_dir / "Warm.hs"
        probe.write_text("module Warm where\nwarm :: Int\nwarm = 1\n", encoding="utf-8")
        argv = build_command(
            "jvm-ghcd", tool=tool, source=probe,
            output=probe_dir / "warm.jar", opt="O1",
            repo_root=repo_root, socket=out / "ghcd.sock", profile="native",
        )
        _run_in_process_group(argv, timeout_s=180.0, check=False)
    except Exception:  # noqa: BLE001
        pass


# ``PRODUCTION_BOOT_JAR_ENV`` / ``required_production_boot_jar`` are
# imported from ``compile_adapters`` (single fail-closed definition:
# missing, blank, or non-file refuses as a missing prerequisite; the
# exe-ghc branch never falls back to the legacy batch route or to a
# default boot archive).


def compile_cell(
    cell: dict,
    *,
    compiler: str,
    opt: str,
    out_dir: Path,
    repo_root: Path,
    native_ghc: str | None,
    stage1: str | None,
    stage2_jar: Path | None,
    java: str,
    artifact: str,
    profile: str,
    timeout_s: float,
    scope: str = "backend",
    prune: str = "host-assisted",
    compiler_java_opts: Sequence[str] | None = None,
    use_exe_ghc: bool | None = None,
) -> dict:
    """Time one compilation through the selected category (Section 10).

    Returns a record with status, artifact identity, footprint, and phase
    spans. Missing toolchains produce a missing-prerequisite record, never a
    silent rebuild or a timed bootstrap. The source_composite scope executes
    two real sequential steps (pinned native frontend to JSTG, then Stage 2
    JSTG to JAR), never a COMPOSITE pseudo-executable.
    """
    record: dict = {
        "benchmark": cell["id"],
        "variant": cell["variant"],
        "compiler": compiler,
        "opt": opt,
        "profile": profile,
        "scope": scope,
        "prune": prune,
        "status": "unknown",
    }
    build_dir = out_dir / "build" / cell["id"] / cell["variant"] / compiler / opt
    build_dir.mkdir(parents=True, exist_ok=True)
    try:
        source = resolve_cell_source(cell, build_dir)
    except CompileRefused as exc:
        record["status"] = "missing-prerequisite"
        record["note"] = str(exc)
        return record
    if cell["id"] == "self-compile-hello" and compiler == "jvm-stage2":
        if cell["variant"] == "backend":
            frozen = source.parent / "Hello.jstg.json"
            if frozen.is_file():
                source = frozen
            else:
                record["status"] = "missing-prerequisite"
                record["note"] = (
                    "stage2.backend requires the frozen Hello.jstg.json fixture"
                )
                return record
        elif cell["variant"] == "source_composite":
            scope = "source_composite"
            record["scope"] = scope

    def _timed(argv: list[str]) -> dict:
        start_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
        try:
            proc = _run_in_process_group(argv, timeout_s=timeout_s)
            wall_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC) - start_ns
            return {
                "wall_ns": wall_ns,
                "exit_code": proc.returncode,
                "status": "ok" if proc.returncode == 0 else "compile-failed",
                "stderr_tail": proc.stderr.decode("utf-8", "replace")[-500:],
            }
        except subprocess.TimeoutExpired as exc:
            return {
                "status": "compile-timeout",
                "censored": True,
                "note": f"compile timed out after {timeout_s}s: {exc}",
            }
        except FileNotFoundError as exc:
            return {
                "status": "missing-prerequisite",
                "note": f"toolchain not found: {exc}",
            }

    try:
        if compiler == "native-ghc":
            tool = resolve_toolchain(native_ghc or "ghc", name="native-ghc")
            includes = harness_include_dirs(cell)
            if cell["id"] == "compile-module-graph":
                # Sibling generated modules live next to Main.hs.
                includes = includes + [source.parent]
            argv = build_command(
                compiler, tool=tool, source=source,
                output=build_dir / "program", opt=opt,
                include_dirs=includes, profile=profile,
            )
            # Companion C helpers (e.g. ffi_helper.c) link into the
            # native program exactly as into the JVM dylib; without them
            # the native link fails on undefined C symbols.
            if cell["id"] != "compile-module-graph":
                for c_src in sorted((SUITE_DIR / cell["path"]).glob("*.c")):
                    argv.append(str(c_src))
            outcome = _timed(argv)
        elif compiler in ("jvm-stage1-cli", "jvm-ghcd"):
            tool = resolve_toolchain(stage1 or "jvm-unknown-java25-ghc", name=compiler)
            argv = build_command(
                compiler, tool=tool, source=source,
                output=build_dir / "program.jar", opt=opt,
                repo_root=repo_root,
                socket=out_dir / "ghcd.sock", profile=profile,
                include_dirs=harness_include_dirs(cell),
            )
            outcome = _timed(argv)
        elif compiler == "jvm-stage2" and scope == "source_composite":
            if stage2_jar is None:
                raise CompileRefused("jvm-stage2 requires --stage2-jar")
            tool = resolve_toolchain(
                stage1 or "jvm-unknown-java25-ghc", name="jvm-stage1-cli"
            )
            step1, jstg_path, step2 = build_composite_steps(
                stage1_tool=tool, stage2_jar=stage2_jar, source=source,
                output=build_dir / "program.jar", opt=opt,
                repo_root=repo_root, java=java, prune=prune,
                profile=profile,
            )
            jstg_path.parent.mkdir(parents=True, exist_ok=True)
            first = _timed(step1)
            if first.get("status") != "ok" or not jstg_path.is_file():
                outcome = first
                if outcome.get("status") == "ok":
                    outcome = {
                        "status": "compile-failed",
                        "note": "frontend step produced no JSTG document",
                    }
            else:
                outcome = _timed(step2)
                for key in ("step1_wall_ns",):
                    outcome[key] = first.get("wall_ns")
        elif compiler == "jvm-stage2":
            if stage2_jar is None:
                raise CompileRefused("jvm-stage2 requires --stage2-jar")
            if source.suffix != ".json":
                raise CompileRefused(
                    "stage2.backend accepts frozen JSTG JSON only, "
                    f"not {source.suffix}"
                )
            argv = build_command(
                compiler, tool="stage2", source=source,
                output=build_dir / "program.jar", opt=opt,
                repo_root=repo_root, stage2_jar=stage2_jar, java=java,
                scope="backend", prune=prune, profile=profile,
            )
            outcome = _timed(argv)
        elif compiler == "jvm-exe-ghc" or (
            compiler == "jvm-full-backend" and hs_exe_ghc_selected(use_exe_ghc)
        ):
            # Unified exe:ghc path (Goal 0037 M2; default for .hs JVM
            # cells): .hs -> .jar via stage1/ghc --target=jvm
            # in-process, zero jvm/compiler subprocesses. The
            # production boot jar is a required prerequisite
            # (fail-closed CompileRefused, never a silent fallback to
            # the legacy batch route); real staged sources and
            # opt/include flags ride the driver unchanged, and the
            # packaged standalone jar runs via java -jar. Canonical
            # provenance fields are untouched. Companion C sources
            # have no production leg: refuse them by name instead of
            # silently dropping them (expressly select the legacy
            # batch route with --no-use-exe-ghc for C cells).
            start_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
            boot_jar = required_production_boot_jar()
            staging, hs_files, c_files = _stage_full_backend_sources(
                cell, build_dir
            )
            if c_files:
                raise CompileRefused(
                    "jvm-exe-ghc production route does not support "
                    f"companion C sources {[p.name for p in c_files]}; "
                    "refusing instead of dropping them silently "
                    "(select the legacy batch route explicitly with "
                    "--no-use-exe-ghc for C cells)"
                )
            driver = ExeGhcDriver(entry="main", production_boot_jar=boot_jar)
            driver.start()
            # ``--make`` + ``-i`` through to GhcdMain (via the driver):
            # the staging dir roots the sibling modules exactly as on
            # the legacy frontend path (``-i<staging>``, cwd=staging),
            # and harness dirs follow. Without staging on the search
            # path, multi-module cells cannot resolve their imports.
            result = driver.compile(
                hs_files, build_dir / "program.jar", opt=opt,
                include_dirs=[staging, *harness_include_dirs(cell)],
                timeout_s=timeout_s, cwd=staging,
            )
            wall_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC) - start_ns
            outcome = {
                "wall_ns": wall_ns,
                "exit_code": 0,
                "status": "ok",
                "compiler": "jvm-exe-ghc",
                "provenance": result["provenance"],
                "production_boot_jar": result["provenance"].get(
                    "production_boot_jar", str(boot_jar)),
                "production_boot_jar_sha256": result["provenance"].get(
                    "production_boot_sha256"),
                "exe_ghc": result["provenance"].get("exe_ghc"),
                "exe_ghc_sha256": result["provenance"].get(
                    "exe_ghc_sha256"),
            }
        elif compiler == "jvm-full-backend":
            start_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
            try:
                driver = get_full_backend_driver(
                    java,
                    compiler_java_opts=list(compiler_java_opts or ()),
                )
                out_jar = build_dir / "program.jar"
                response = build_full_backend_program(
                    cell, opt=opt, build_dir=build_dir,
                    out_jar=out_jar, driver=driver,
                )
                wall_ns = (
                    time.clock_gettime_ns(time.CLOCK_MONOTONIC) - start_ns
                )
                outcome = {
                    "wall_ns": wall_ns,
                    "exit_code": 0,
                    "status": "ok",
                    "modules": response.get("modules", []),
                }
                outcome["provenance"] = full_backend_provenance()
            except (CompileRefused, CompileFailed, subprocess.TimeoutExpired):
                raise
            except Exception as exc:  # noqa: BLE001
                raise CompileFailed(
                    f"jvm-full-backend failed: {exc}"
                )
        else:
            tool = resolve_toolchain(stage1 or "jvm-unknown-java25-ghc", name=compiler)
            argv = build_command(
                compiler, tool=tool, source=source,
                output=build_dir / "program.jar", opt=opt, repo_root=repo_root,
                profile=profile,
            )
            outcome = _timed(argv)
    except CompileRefused as exc:
        record["status"] = "missing-prerequisite"
        record["note"] = str(exc)
        return record
    except CompileFailed as exc:
        record["status"] = "compile-failed"
        record["note"] = str(exc)
        return record
    except subprocess.TimeoutExpired as exc:
        record["status"] = "compile-timeout"
        record["note"] = f"compile timed out after {timeout_s}s: {exc}"
        return record

    record.update({k: v for k, v in outcome.items() if k != "stderr_tail"})
    if outcome.get("status") not in ("ok",):
        if "note" not in record and outcome.get("stderr_tail"):
            record["note"] = outcome["stderr_tail"]
        return record
    for artifact_path in (build_dir / "program", build_dir / "program.jar"):
        if artifact_path.is_file():
            record["artifact_sha256"] = sha256_file(artifact_path)
            break
    jar = build_dir / "program.jar"
    if jar.is_file() and record.get("status") == "ok":
        fp = artifact_footprint(jar)
        record["footprint"] = {
            "compressed": fp.categories_compressed,
            "expanded": fp.categories_expanded,
            "entries": fp.entry_count,
            "generated_classes": fp.generated_class_count,
        }
    return record


# Reexec-owned JVM ergonomics preserved when bypassing the re-exec
# (``-Dghcjvm.reexec.xrs=true`` runs in-process, so Reexec never forwards
# its owned ``-Djava.io.tmpdir`` or appends its JIT/CPU defaults).
JVM_HUGE_METHODS_FLAG = "-XX:-DontCompileHugeMethods"
JVM_DEFAULT_CPU_FLAG = "-XX:ActiveProcessorCount=4"
# Perf Wave 11-6 (JEP 519, JDK 25 product flag): compact object headers.
# Mirrors ``Reexec.COMPACT_HEADERS_FLAG`` so direct harness launches execute
# under the exact same VM header configuration as packaged ``java -jar``
# runs (which gain the flag via ``Reexec.withJitDefaults``).
JVM_COMPACT_HEADERS_FLAG = "-XX:+UseCompactObjectHeaders"
JVM_COMPACT_HEADERS_OPT_OUT = "-XX:-UseCompactObjectHeaders"

#: W27 opt-in GC profiles (--gc). ``default`` keeps the campaign baseline
#: byte-identical (no collector flag; the JVM picks its default). ``g1``
#: and ``parallel`` pin the classic collectors. ``zgc`` selects the
#: generational ZGC that is the sole ZGC mode on JDK 25 (exactly one flag,
#: ``-XX:+UseZGC``: the old ``-XX:+ZGenerational`` opt-in was removed, so
#: it is never emitted). The flags ride inside the validated extra-flags
#: list, so the existing explicit-override machinery (heap, CPU, headers,
#: huge-methods) applies unchanged, and provenance records them verbatim.
GC_CHOICES = ("default", "g1", "zgc", "parallel")
GC_FLAGS: dict[str, tuple[str, ...]] = {
    "default": (),
    "g1": ("-XX:+UseG1GC",),
    "zgc": ("-XX:+UseZGC",),
    "parallel": ("-XX:+UseParallelGC",),
}
#: Collector selectors that conflict with --gc (any polarity): an explicit
#: collector in --jvm-extra-flags plus a non-default --gc refuses fail-fast
#: instead of relying on JVM last-wins ordering.
GC_CONFLICT_MARKERS = (
    "UseG1GC",
    "UseParallelGC",
    "UseZGC",
    "UseSerialGC",
    "UseShenandoahGC",
    "UseEpsilonGC",
)


def gc_flags(gc: str) -> list[str]:
    """Collector flags for a ``--gc`` choice (pure; ``default`` is empty)."""
    try:
        return list(GC_FLAGS[gc])
    except KeyError:
        raise ValueError(
            f"--gc refuses unknown collector {gc!r} (want one of {', '.join(GC_CHOICES)})"
        ) from None


def with_gc_flags(gc: str, extra_flags: list[str]) -> list[str]:
    """Prepend ``--gc`` collector flags to validated extra flags.

    Fail-fast when the extras already name a collector: two collector
    selections would leave the fork to JVM last-wins ordering. ``default``
    returns the extras unchanged, so existing baselines stay
    apples-to-apples.
    """
    selected = gc_flags(gc)
    if not selected:
        return list(extra_flags)
    for flag in extra_flags:
        if any(marker in flag for marker in GC_CONFLICT_MARKERS):
            raise ValueError(
                f"--gc {gc} conflicts with explicit collector flag {flag!r}; "
                "pick one source"
            )
    return selected + list(extra_flags)


def jvm_compact_headers_disabled() -> bool:
    """Whether the compact-headers default is explicitly opted out.

    ``GHCJVM_NO_COMPACT_HEADERS=1`` (also ``true``/``yes``) suppresses the
    ``-XX:+UseCompactObjectHeaders`` default, mirroring an explicit
    ``-XX:-UseCompactObjectHeaders`` user flag. Any other value (including
    unset) keeps the default.
    """
    return os.environ.get("GHCJVM_NO_COMPACT_HEADERS", "").strip().lower() in (
        "1", "true", "yes",
    )


def ensure_private_jvm_tmpdir(parent: Path, name: str = "jvm-tmp") -> Path:
    """Create a private writable JVM temp dir under ``parent``.

    Returns the resolved ``0700`` directory for ``-Djava.io.tmpdir``.
    Temurin 25 on macOS ignores ``$TMPDIR`` (``confstr`` user temp dir
    wins), and bypassing Reexec skips its owned-TMPDIR forwarding, so
    every in-process JVM launch needs this explicit resolved dir —
    never a literal ``"{work}"`` template (only ``jvm_sandbox.launch``
    substitutes that, and this harness runs unsandboxed).
    """
    tmpdir = parent / name
    tmpdir.mkdir(parents=True, exist_ok=True)
    try:
        os.chmod(tmpdir, 0o700)
    except OSError:
        pass
    return tmpdir.resolve()


#: Environment fallback for ``--jvm-extra-flags`` (used only when the
#: flag is not passed): a ``shlex``-splittable extra-flag string.
JVM_EXTRA_FLAGS_ENV = "GHCJVM_BENCH_JVM_EXTRA_FLAGS"

#: Explicit ``-Xmx`` heap cap shape mirrored from ``Reexec.SIZE_FLAG``.
_JVM_HEAP_FLAG_RE = re.compile(r"-Xmx[0-9]+[kKmMgGtT]?$")


def parse_jvm_extra_flags(
    raws: list[str] | str | None,
) -> list[str]:
    """Flatten ``--jvm-extra-flags`` values into validated extra JVM flags.

    Each repeatable value is ``shlex``-split (so both ``--jvm-extra-flags
    "-XX:+UseParallelGC -XX:NewRatio=1"`` and repeated single-token uses
    work); when ``raws`` is None (flag not passed), the
    ``GHCJVM_BENCH_JVM_EXTRA_FLAGS`` environment string is split instead
    (empty/missing means no extra flags). Every token is validated by
    :py:func:`validate_jvm_extra_flags`; a bad token raises ValueError.
    """
    if raws is None:
        env = os.environ.get(JVM_EXTRA_FLAGS_ENV, "")
        if not env.strip():
            return []
        try:
            tokens = shlex.split(env)
        except ValueError as exc:
            raise ValueError(
                f"{JVM_EXTRA_FLAGS_ENV} does not shlex-split: {exc}"
            )
        return validate_jvm_extra_flags(tokens)
    if isinstance(raws, str):
        raws = [raws]
    tokens: list[str] = []
    for raw in raws:
        if not raw.strip():
            continue
        try:
            tokens.extend(shlex.split(raw))
        except ValueError as exc:
            raise ValueError(f"--jvm-extra-flags does not shlex-split: {exc}")
    return validate_jvm_extra_flags(tokens)


def validate_jvm_extra_flags(flags: list[str]) -> list[str]:
    """Fail-closed validation for extra JVM benchmark flags.

    Each token must be a safe single-token JVM flag: it must start with
    ``-X`` or ``-Djdk.graal.`` and contain no whitespace, NUL, or newline characters.
    ``-jar``/``-cp`` (and ``-classpath``) injection is refused outright,
    as is everything else outside the prefix set (``-javaagent:``,
    ``-Xbootclasspath:``, arbitrary ``-D``, ``-XX:OnOutOfMemoryError=``,
    whitespace-split or empty tokens). Returns a copy of the flags.

    ``-Dghcjvm.innerTimer=`` is a runtime-only measurement marker: it is
    accepted here for the timed fork but never forwarded to the batch
    compiler driver (see :func:`extract_compiler_java_opts`).
    """
    clean: list[str] = []
    for flag in flags:
        if not isinstance(flag, str) or not flag:
            raise ValueError("--jvm-extra-flags refuses empty flag tokens")
        if (
            "\0" in flag or "\n" in flag or "\r" in flag
            or any(c.isspace() for c in flag)
        ):
            raise ValueError(
                "--jvm-extra-flags refuses whitespace/NUL/newline flag tokens"
            )
        if (
            flag in ("-jar", "-cp", "-classpath")
            or flag.startswith("-jar")
            or flag.startswith("-cp")
            or flag.startswith("-classpath")
            or flag.startswith("-Xbootclasspath")
            or flag.startswith("-XX:OnOutOfMemoryError")
            or flag.startswith("--")
        ):
            raise ValueError(
                f"--jvm-extra-flags refuses jar/classpath injection: {flag!r}"
            )
        if not (
            flag.startswith("-X")
            or flag.startswith("-Djdk.graal.")
            or flag.startswith(
                (
                    "-Dghcjvm.codegen.",
                    "-Dghcjvm.opt.",
                    "-Dghcjvm.rts.",
                    "-Dghcjvm.tracejit",
                    "-Dghcjvm.loader.",
                    "-Dghcjvm.aot=",
                    "-Dghcjvm.fastRuntime=",
                    "-Dghcjvm.lazySpillWindow=",
                    "-Dghcjvm.innerTimer=",
                )
            )
        ):
            raise ValueError(
                f"--jvm-extra-flags refuses unsafe flag (want -X*, "
                f"-Djdk.graal.*, or safe -Dghcjvm.* tuning flag): {flag!r}"
            )
        clean.append(flag)
    return clean


#: Compiler-relevant ``-Dghcjvm.*`` property prefixes: the
#: ``--jvm-extra-flags`` subset that must ALSO reach the warm
#: :class:`FullBackendDriver` JVM. Everything else (``-X*``,
#: ``-Djdk.graal.*``, ``-Dghcjvm.rts.*``, ``-Dghcjvm.aot=``,
#: ``-Dghcjvm.fastRuntime=``, ``-Dghcjvm.lazySpillWindow=``,
#: ``-Dghcjvm.innerTimer=``) is runtime-only and never forwarded, so the
#: batch compiler driver refuses nothing a campaign may legally pass.
COMPILER_JAVA_OPTS_PREFIXES = (
    "-Dghcjvm.codegen.", "-Dghcjvm.loader.", "-Dghcjvm.opt.",
)


def extract_compiler_java_opts(
    jvm_extra_flags: Sequence[str] | None,
) -> list[str]:
    """Compiler-relevant subset of ``--jvm-extra-flags`` (order-preserving).

    Returns every token starting with one of
    :data:`COMPILER_JAVA_OPTS_PREFIXES` (deduplicated in order).
    Runtime-only flags (``-Dghcjvm.lazySpillWindow=``,
    ``-Dghcjvm.innerTimer=``, ``-X*`` ...) are dropped so the batch
    compiler driver never refuses them.
    """
    out: list[str] = []
    for tok in jvm_extra_flags or []:
        if tok.startswith(COMPILER_JAVA_OPTS_PREFIXES) and tok not in out:
            out.append(tok)
    return out


def _jvm_extra_heap_override(extra_flags: list[str]) -> str | None:
    """Explicit ``-Xmx`` heap cap from extra flags, if any (last wins)."""
    heap: str | None = None
    for flag in extra_flags:
        if _JVM_HEAP_FLAG_RE.match(flag):
            heap = flag
    return heap


def with_reexec_jvm_defaults(argv: list[str]) -> list[str]:
    """Append Reexec's JIT/CPU/header defaults unless explicitly overridden.

    Mirrors ``Reexec.withJitDefaults``/``withDefaultCaps``: a present
    ``DontCompileHugeMethods`` polarity of either sign, a present
    ``UseCompactObjectHeaders`` polarity of either sign, or a present
    ``-XX:ActiveProcessorCount=N``, suppresses that default (never
    duplicated). Each dimension is independent: an explicit huge-methods
    choice still gains the compact-headers default and vice versa. The
    ``GHCJVM_NO_COMPACT_HEADERS`` env opt-out (see
    :py:func:`jvm_compact_headers_disabled`) suppresses only the
    compact-headers default. Applied to the flag prefix only: callers add
    ``-jar`` after, so the defaults stay JVM flags, never program args.
    """
    out = list(argv)
    if not any("DontCompileHugeMethods" in flag for flag in out):
        out.append(JVM_HUGE_METHODS_FLAG)
    if not any(
        flag.startswith("-XX:ActiveProcessorCount=") for flag in out
    ):
        out.append(JVM_DEFAULT_CPU_FLAG)
    if not jvm_compact_headers_disabled() and not any(
        "UseCompactObjectHeaders" in flag for flag in out
    ):
        out.append(JVM_COMPACT_HEADERS_FLAG)
    return out


def effective_jvm_flags(
    java: str, profile: str, *,
    jvm_extra_flags: list[str] | None = None,
) -> list[str]:
    """Effective JVM flags for one campaign launch (provenance record).

    Builds the representative ``jvm_runtime_argv`` flag prefix (no tmpdir,
    no program) so ``summary.json`` records the exact VM header/CPU/JIT
    configuration every timed JVM fork executes under, including
    ``-XX:+UseCompactObjectHeaders`` unless opted out and any
    ``--jvm-extra-flags`` matrix flags.
    """
    argv = jvm_runtime_argv(
        java, Path("program.jar"), profile, jvm_extra_flags=jvm_extra_flags
    )
    return argv[1:argv.index("-jar")]


def bench_metrics_property(path: Path | str | None) -> list[str]:
    """Fail-closed ``-Dghcjvm.bench.metrics=...`` flag for one fork.

    Returns ``[]`` when no sidecar path is requested. The value is an
    absolute path with no whitespace/NUL/newline characters (rejected
    with ValueError otherwise); plain benchmark jars ignore the unknown
    property, while ``BenchLauncher`` appends one JSON record per run.
    """
    if path is None:
        return []
    text = str(Path(path).absolute())
    if (
        not text
        or "\0" in text
        or "\n" in text
        or "\r" in text
        or any(c.isspace() for c in text)
    ):
        raise ValueError(
            "run_native_vs_jvm_bench: refusing bench metrics path "
            f"with whitespace/control characters: {path!r}"
        )
    return [f"-Dghcjvm.bench.metrics={text}"]


def jvm_runtime_argv(
    java: str, program: Path, profile: str,
    *, tmpdir: Path | str | None = None,
    jvm_extra_flags: list[str] | None = None,
    aot: tuple | None = None,
    bench_metrics_path: Path | str | None = None,
) -> list[str]:
    """Launch argv for a JVM program JAR under the campaign profile.

    JarMain runs directly in-process: ``-Xrs`` plus the Reexec in-process
    marker (``ghcjvm.rts.Reexec.MARKER_PROPERTY == "ghcjvm.reexec.xrs"``)
    keep Reexec from replacing the image via ``execv``, with FFM native
    access on JDK 25 and the campaign profile flags. The profile defines
    already carry the correct allowUserFfi value (native=true,
    pure=false), so no unconditional override is appended.

    ``tmpdir`` pins ``-Djava.io.tmpdir`` to an explicit resolved private
    ``0700`` directory (see :py:func:`ensure_private_jvm_tmpdir`):
    required for every in-process launch because bypassing Reexec skips
    its owned-TMPDIR forwarding and this JDK ignores ``$TMPDIR``.

    ``jvm_extra_flags`` (already validated) splice before ``-jar`` with
    explicit overrides respected: an explicit ``-Xmx`` suppresses the
    default ``-Xmx1g``, and explicit ``ActiveProcessorCount`` /
    ``UseCompactObjectHeaders`` / ``DontCompileHugeMethods`` polarities
    suppress their ``with_reexec_jvm_defaults`` counterpart (each
    dimension independent, mirroring ``Reexec``).

    ``aot`` is the ``suite_aot_state`` triple ``(helper, shared_jar,
    aot_path)`` (Wave 19-5 default shared Leyden cache): when usable, the
    ``-jar <program>`` tail is replaced by ``-XX:AOTCache=<cache> -cp
    <shared>:<program> -Dghcjvm.app.jar=<program> ghcjvm.rts.JarMain``
    (the flag prefix is built identically either way, so cached and
    uncached forks differ only in the launch tail). None (or an unusable
    triple) keeps the plain ``-jar`` launch byte-identical to before.
    """
    extra = validate_jvm_extra_flags(list(jvm_extra_flags or []))
    argv: list[str] = [
        java, "-Xrs", "-Dghcjvm.reexec.xrs=true",
    ]
    if tmpdir is not None:
        argv.append(f"-Djava.io.tmpdir={Path(tmpdir).resolve()}")
    # BenchLauncher sidecar destination (ignored by plain program jars);
    # a JVM flag, never a program arg.
    argv += bench_metrics_property(bench_metrics_path)
    argv += [
        *jvm_profile_defines(profile),
        "--enable-native-access=ALL-UNNAMED",
        *extra,
    ]
    # W3-6: HotSpot skips C2 for methods above 8000 bytecodes by default;
    # generated Haskell module methods would run interpreted forever.
    # Defaults land before "-jar" (JVM flags, never program args).
    argv = with_reexec_jvm_defaults(argv)
    if _jvm_extra_heap_override(extra) is None:
        argv += ["-Xmx1g"]
    if aot is not None:
        helper, shared_jar, aot_path = aot
        cached_tail = _cached_launch_tail(
            helper, shared_jar=shared_jar,
            program_jar=program, aot_path=aot_path,
        )
        if cached_tail is not None:
            return [*argv, *cached_tail]
    argv += ["-jar", str(program)]
    return argv


def _cached_launch_tail(
    helper, *, shared_jar, program_jar, aot_path,
) -> list[str] | None:
    """Shared-cache launch tail (None when any input is unusable).

    Pure argv splice (no process launch): callers fall back to ``-jar``
    on None. Paths ride as single argv elements (no shell), so no
    allowlist validation is needed here — the cache files themselves were
    content-hash resolved by ``suite_aot_state``.
    """
    if helper is None or shared_jar is None or aot_path is None:
        return None
    try:
        shared = str(shared_jar)
        program = str(program_jar)
        cache = str(aot_path)
        if not shared or not program or not cache:
            return None
        for value in (shared, program, cache):
            if "\0" in value or "\n" in value or "\r" in value:
                return None
    except Exception:  # noqa: BLE001 - fall back to uncached launch
        return None
    return [
        f"-XX:AOTCache={cache}",
        # Cache diagnostics to stderr: a graceful-fallback refusal must
        # never pollute the program's byte-exact stdout (verified on
        # Temurin 25.0.3; mirrors leyden_aot_cache.AOT_LOG_STDERR).
        "-Xlog:aot:stderr",
        "-cp", f"{shared}{os.pathsep}{program}",
        f"-Dghcjvm.app.jar={program}",
        "ghcjvm.rts.JarMain",
    ]


# Note [Cold-E2E Page-Cache & Geomean Consistency]
# ------------------------------------------------
# Cold-e2e forks are fresh processes, but the OS page cache is shared
# state: the first timed fork after a build faults the native binary
# (and the JVM JAR/classes) in from disk and measures an uncached
# dyld/page-in spike (W43 ``fib:default`` fork #0: 578 ms vs ~37 ms
# for forks 1..11), while every later fork hits warm page cache. The
# single uncached fork drags the arithmetic mean far above the
# geometric mean (W43 fib: 83.38 ms AM vs 48.09 ms GM), so the
# geometric-mean paired ratio (12.51x) disagrees with the ratio of the
# reported arithmetic means (7.22x) by ~1.7x (W40: ~1.75x). That gap
# is a measurement artifact, not a performance change.
#
# The fix equalizes the starting state instead of editing the
# estimator: one untimed priming run per binary/JAR faults pages into
# the OS cache before the timed forks, so every timed fork measures
# fresh-process/warm-page-cache cold-e2e on both runtimes
# (INV-TEST-001/004: the oracle, the GM paired-ratio estimator, and
# the raw JSONL evidence are unchanged; priming output is discarded,
# never recorded, never oracle-gated). The per-cell ``ratio`` stays
# the geometric mean of paired per-fork ratios (Section 7); dashboards
# must therefore display geometric-mean milliseconds alongside it
# (see Note [Cold-E2E Page-Cache & Geomean Consistency] in
# ``scripts/perf_dashboard.py``), never AM millis beside a GM ratio.
COLD_PRIME_FORK_OFFSET = 1000003


def cold_prime_seed(seed_base: int) -> int:
    """Reserved seed for the untimed page-cache priming run.

    Offset ``COLD_PRIME_FORK_OFFSET`` past the timed fork schedule, so
    the priming seed can never collide with a timed fork seed for any
    realistic fork count; the priming output is discarded anyway, so
    even a collision could not pollute the oracle reference.
    """
    return 1 + (
        (seed_base + 104729 * COLD_PRIME_FORK_OFFSET) % 2147483646
    )


def prime_cold_page_cache(
    cell: dict,
    *,
    base_argv: list[str],
    seed_base: int,
    extra_args: list[str],
    timeout_s: float,
    supervisor_dir: Path | str | None = None,
) -> None:
    """One untimed run faulting program pages into the OS page cache.

    Best-effort by design: the result is discarded (never appended to
    samples, raw JSONL, or oracle state). A priming failure falls
    through silently so the timed forks still surface the real error
    with byte-exact oracle evidence.
    """
    try:
        run_cold_fork(
            cell, runtime="prime", base_argv=base_argv,
            fork=-1, seed=cold_prime_seed(seed_base),
            extra_args=extra_args, timeout_s=timeout_s,
            supervisor_dir=supervisor_dir,
        )
    except Exception:  # noqa: BLE001 - priming must never fail the cell
        pass


def run_cold_cell(
    cell: dict,
    *,
    runtime: str,
    program: Path,
    java: str,
    forks: int,
    seed_base: int,
    extra_args: list[str],
    timeout_s: float,
    out_dir: Path,
    profile: str = "native",
    jvm_extra_flags: list[str] | None = None,
    aot: tuple | None = None,
    supervisor_dir: Path | str | None = None,
) -> list[dict]:
    """Fresh-process randomized paired blocks for cold-e2e (Section 3)."""
    sup_dir = supervisor_dir if supervisor_dir is not None else out_dir
    if runtime == "native":
        base_argv = [str(program)]
    else:
        jvm_tmp = ensure_private_jvm_tmpdir(
            out_dir, f"jvm-tmp-{cell['id']}-{cell['variant']}-cold"
        )
        base_argv = jvm_runtime_argv(
            java, program, profile, tmpdir=jvm_tmp,
            jvm_extra_flags=jvm_extra_flags, aot=aot,
        )
    # See Note [Cold-E2E Page-Cache & Geomean Consistency]: equalize the
    # OS page cache before the timed forks (output discarded).
    prime_cold_page_cache(
        cell, base_argv=base_argv, seed_base=seed_base,
        extra_args=extra_args, timeout_s=timeout_s,
        supervisor_dir=sup_dir,
    )
    samples = []
    for fork in range(forks):
        seed = 1 + ((seed_base + 104729 * fork) % 2147483646)
        samples.append(
            run_cold_fork(
                cell, runtime=runtime, base_argv=base_argv,
                fork=fork, seed=seed, extra_args=extra_args,
                timeout_s=timeout_s, supervisor_dir=sup_dir,
            )
        )
    return samples


def run_cold_fork(
    cell: dict,
    *,
    runtime: str,
    base_argv: list[str],
    fork: int,
    seed: int,
    extra_args: list[str],
    timeout_s: float,
    supervisor_dir: Path | str | None = None,
) -> dict:
    """One cold-e2e fork: a single fresh supervised process.

    Split out of run_cold_cell so the campaign can interleave one fork
    across runtimes (ABBA order); run_cold_cell keeps its public
    signature and calls this per fork in order.
    """
    argv = base_argv + [f"--seed={seed}", f"--variant={cell['variant']}"] + extra_args
    result = run_supervised(
        argv, timeout_s=timeout_s, supervisor_dir=supervisor_dir)
    return {
        "wall_ns": result.wall_ns,
        "user_cpu_ns": result.user_cpu_ns,
        "system_cpu_ns": result.system_cpu_ns,
        "peak_rss_bytes": result.peak_rss_bytes,
        "outcome": result.exit_kind,
        "exit_code": result.exit_code,
        "censored": result.censored,
        "stdout": result.stdout,
        "stderr": result.stderr,
        "seed": seed,
        "fork": fork,
    }


def run_warm_cell(
    cell: dict,
    *,
    runtime: str,
    program: Path,
    java: str,
    warmup: int,
    iterations: int,
    seed_base: int,
    timeout_s: float,
    out_dir: Path,
    cell_label: str,
    extra_args: list[str] | None = None,
    profile: str = "native",
    jvm_extra_flags: list[str] | None = None,
    aot: tuple | None = None,
    bench_metrics_path: Path | str | None = None,
    supervisor_dir: Path | str | None = None,
) -> tuple[list[dict], dict]:
    """One warm-jit fork: single process, W warmup + N measured iterations.

    Returns (per-iteration records, diagnostics). Whole-process RTS counters
    are never relabelled as measured-iteration statistics.
    """
    metrics_path = out_dir / "metrics" / f"{cell_label}.json"
    metrics_path.parent.mkdir(parents=True, exist_ok=True)
    if runtime == "native":
        argv = [str(program)]
    else:
        jvm_tmp = ensure_private_jvm_tmpdir(out_dir, f"jvm-tmp-{cell_label}")
        argv = jvm_runtime_argv(
            java, program, profile, tmpdir=jvm_tmp,
            jvm_extra_flags=jvm_extra_flags, aot=aot,
            bench_metrics_path=bench_metrics_path,
        )
    argv += [
        f"--seed={seed_base}",
        f"--variant={cell['variant']}",
        f"--warmup={warmup}",
        f"--iterations={iterations}",
        f"--metrics-out={metrics_path}",
    ]
    argv += list(extra_args or [])
    result = run_supervised(
        argv, timeout_s=timeout_s,
        supervisor_dir=supervisor_dir if supervisor_dir is not None else out_dir,
    )
    check = check_metrics_file(metrics_path, iterations)
    diagnostics = {
        "metrics_ok": check.ok,
        "metrics_reason": check.reason,
        "exit_kind": result.exit_kind,
        "user_cpu_ns": result.user_cpu_ns,
        "system_cpu_ns": result.system_cpu_ns,
        "peak_rss_bytes": result.peak_rss_bytes,
    }
    records: list[dict] = []
    if check.ok:
        for line in metrics_path.read_text(encoding="utf-8").splitlines():
            if not line.startswith("sample "):
                continue
            parts = dict(
                kv.split("=", 1) for kv in line.split()[1:] if "=" in kv
            )
            records.append(
                {
                    "wall_ns": int(parts.get("wall_ns", "0")),
                    "result": int(parts.get("result", "0")),
                    "seed": int(parts.get("seed", "0")),
                }
            )
    return records, diagnostics


JVM_RUNTIMES = ("temurin", "graalvm")


def host_loadavg_1m() -> float | None:
    """One-minute host load average, or None when unavailable.

    Tolerant of OSError (and missing os.getloadavg on exotic platforms):
    a failed reading yields None rather than aborting the campaign.
    """
    try:
        return float(os.getloadavg()[0])
    except (OSError, AttributeError, IndexError, TypeError, ValueError):
        return None


def fork_runtime_order(
    available_runtimes: list[str] | tuple[str, ...], fork: int
) -> list[str]:
    """ABBA fork execution order across the runnable runtimes.

    Even forks run in forward order; odd forks run in reversed order, so
    a transient thermal/load spike biases no single runtime systematically.
    """
    ordered = list(available_runtimes)
    if fork % 2 == 1:
        ordered.reverse()
    return ordered


def _fork_entry_fork_value(entry, pos: int) -> tuple[int, float | None, bool]:
    """Normalize one fork sample to (fork, value, eligible).

    Dict entries (as recorded by main()) carry their own ``fork``/``block``
    identity; plain floats are the legacy positional form (eligible by
    construction). Only entries that are eligible, uncensored, and carry a
    non-None value ever pair.
    """
    if isinstance(entry, dict):
        fork = entry.get("fork", entry.get("block", pos))
        try:
            fork = int(fork)
        except (TypeError, ValueError):
            fork = pos
        eligible = bool(entry.get("eligible", entry.get("value") is not None))
        eligible = eligible and not entry.get("censored", False)
        eligible = eligible and entry.get("value") is not None
        return fork, entry.get("value"), eligible
    return pos, entry, entry is not None


def _eligible_fork_map(samples: list) -> dict[int, float]:
    """Fork index -> value for eligible, uncensored, non-None samples."""
    out: dict[int, float] = {}
    for pos, entry in enumerate(samples):
        fork, value, eligible = _fork_entry_fork_value(entry, pos)
        if eligible and value is not None and fork not in out:
            out[fork] = value
    return out


def _fork_load_values(samples: list) -> list[float]:
    """Finite ``loadavg_1m`` readings carried on fork entries."""
    loads: list[float] = []
    for entry in samples:
        if not isinstance(entry, dict):
            continue
        load = entry.get("loadavg_1m")
        if isinstance(load, bool):
            continue
        if isinstance(load, (int, float)) and math.isfinite(load):
            loads.append(float(load))
    return loads


def _sidecar_count(value: object) -> int | float | None:
    """Non-negative finite sidecar counter, else None (bools excluded)."""
    if isinstance(value, bool):
        return None
    if isinstance(value, int) and value >= 0:
        return value
    if (
        isinstance(value, float)
        and math.isfinite(value)
        and value >= 0
    ):
        return value
    return None


def _sidecar_number(value: object) -> float | None:
    """Finite sidecar gauge value as float, else None (bools excluded)."""
    if isinstance(value, bool):
        return None
    if isinstance(value, (int, float)) and math.isfinite(value):
        return float(value)
    return None


def parse_bench_metrics_sidecar(path: Path | str) -> dict:
    """Parse one ``BenchLauncher`` sidecar JSONL file.

    Returns the last valid JSON object record (sidecar files hold one
    record per run), or ``{}`` when the file is absent, unreadable, or
    holds no valid record. Never raises: a missing sidecar means the
    fork did not run through ``BenchLauncher``, not a failure.
    """
    try:
        lines = Path(path).read_text(encoding="utf-8").splitlines()
    except OSError:
        return {}
    record: dict = {}
    for line in lines:
        line = line.strip()
        if not line:
            continue
        try:
            obj = json.loads(line)
        except (json.JSONDecodeError, ValueError):
            continue
        if isinstance(obj, dict):
            record = obj
    return record


def _sidecar_alloc_bytes(metrics: dict) -> float | None:
    """Carrier allocation delta from sidecar spellings (new, then old)."""
    value = _sidecar_number(metrics.get("carrier_alloc_delta_bytes"))
    if value is None:
        value = _sidecar_number(metrics.get("alloc_bytes"))
    return value


def _sidecar_single_fiber(metrics: dict) -> bool | None:
    """``single_fiber_unbounded`` from sidecar spellings, else None."""
    switch = metrics.get("switch_points")
    if isinstance(switch, dict):
        flag = switch.get("single_fiber_unbounded")
        if isinstance(flag, bool):
            return flag
    flag = metrics.get("sp_single_fiber_unbounded")
    return flag if isinstance(flag, bool) else None


def detect_sidecar_anomalies(
    metrics: dict,
    *,
    expect_single_fiber: bool = False,
    baseline_alloc_bytes: int | None = None,
) -> list[str]:
    """Flag silent-regression anomalies in sidecar telemetry.

    Checks ``SPECULATION_ABORT_STORM`` (``spec_attempts >= 10_000`` with
    ``spec_aborts / spec_attempts > 0.50``), ``SWITCHPOINT_SINGLE_FIBER_
    INVALIDATED`` (``expect_single_fiber`` but the unbounded-fiber
    switch point reads ``False``), and ``ALLOCATION_SPIKE`` (carrier
    allocation above ``baseline_alloc_bytes * 1.25`` with a ``>= 65536``
    byte baseline). Returns the anomaly tokens (possibly empty); never
    raises on missing or malformed telemetry.
    """
    anomalies: list[str] = []
    if not isinstance(metrics, dict):
        return anomalies
    attempts = _sidecar_count(metrics.get("spec_attempts"))
    aborts = _sidecar_count(metrics.get("spec_aborts"))
    if (
        attempts is not None
        and aborts is not None
        and attempts >= 10_000
        and attempts > 0
        and aborts / attempts > 0.50
    ):
        anomalies.append(
            "SPECULATION_ABORT_STORM: "
            f"{aborts:g}/{attempts:g} "
            f"({aborts / attempts * 100.0:.1f}%) aborts"
        )
    if expect_single_fiber and _sidecar_single_fiber(metrics) is False:
        anomalies.append(
            "SWITCHPOINT_SINGLE_FIBER_INVALIDATED: "
            "single_fiber_unbounded is False"
        )
    alloc = _sidecar_alloc_bytes(metrics)
    baseline = _sidecar_number(baseline_alloc_bytes)
    if (
        alloc is not None
        and baseline is not None
        and baseline >= 65536
        and alloc > baseline * 1.25
    ):
        anomalies.append(
            f"ALLOCATION_SPIKE: {alloc:g} > 1.25 * baseline {baseline:g}"
        )
    return anomalies


def aggregate_sidecar_metrics(records: list[dict]) -> dict:
    """Aggregate per-fork sidecar records onto one summary cell.

    ``alloc_bytes`` is the median carrier delta across reporting forks;
    speculation counters sum; ``sp_single_fiber_unbounded`` is the
    conjunction of reporting forks (``None`` when none reported);
    ``anomalies`` unions per-fork ``detect_sidecar_anomalies`` findings.
    Missing telemetry yields ``None`` fields and no anomalies (never a
    fabricated zero).
    """
    allocs: list[float] = []
    attempts_total = 0
    aborts_total = 0
    saw_spec = False
    fiber_flags: list[bool] = []
    anomalies: list[str] = []
    for record in records:
        if not isinstance(record, dict):
            continue
        alloc = _sidecar_alloc_bytes(record)
        if alloc is not None:
            allocs.append(alloc)
        attempts = _sidecar_count(record.get("spec_attempts"))
        aborts = _sidecar_count(record.get("spec_aborts"))
        if attempts is not None or aborts is not None:
            saw_spec = True
            attempts_total += attempts or 0
            aborts_total += aborts or 0
        flag = _sidecar_single_fiber(record)
        if flag is not None:
            fiber_flags.append(flag)
        for anomaly in detect_sidecar_anomalies(record):
            if anomaly not in anomalies:
                anomalies.append(anomaly)
    allocs_sorted = sorted(allocs)
    if allocs_sorted:
        mid = len(allocs_sorted) // 2
        if len(allocs_sorted) % 2:
            alloc_median: float | None = allocs_sorted[mid]
        else:
            alloc_median = (
                allocs_sorted[mid - 1] + allocs_sorted[mid]) / 2.0
    else:
        alloc_median = None
    fiber_flag = all(fiber_flags) if fiber_flags else None
    aggregate = {
        "alloc_bytes": alloc_median,
        "spec_attempts": attempts_total if saw_spec else None,
        "spec_aborts": aborts_total if saw_spec else None,
        "sp_single_fiber_unbounded": fiber_flag,
    }
    # Cross-fork slow-burn storms: re-check the summed totals (a fork
    # under the per-fork evidence mass can still storm in aggregate).
    for anomaly in detect_sidecar_anomalies(aggregate):
        if anomaly not in anomalies:
            anomalies.append(anomaly)
    aggregate["anomalies"] = anomalies
    return aggregate


def mode_split_geomeans(cells: list[dict]) -> dict:
    """Clean cold/warm/phase geomeans over summary ``cells`` (pure).

    Cells are classified by ``mode``/``execution_mode`` through
    ``MODE_ALIASES`` (cold-e2e->cold, warm-jit->warm, phase-split->
    phase). Only finite positive non-bool ``ratio`` values count;
    unknown-mode or invalid-ratio cells are excluded everywhere
    (fail-closed: an unclassifiable cell must not distort any split
    or the overall geomean). Returns per-mode and per-runtime splits
    with ``None`` for empty groups, never mixing modes into one claim.
    """
    def _geo(vals: list[float]) -> float | None:
        return (float(math.exp(sum(math.log(v) for v in vals) / len(vals)))
                if vals else None)

    groups: dict[str, list[float]] = {"cold": [], "warm": [], "phase": []}
    by_runtime: dict[str, dict[str, list[float]]] = {}
    overall: list[float] = []
    for cell in cells if isinstance(cells, list) else []:
        if not isinstance(cell, dict):
            continue
        ratio = cell.get("ratio")
        if (isinstance(ratio, bool) or not isinstance(ratio, (int, float))
                or not math.isfinite(ratio) or ratio <= 0):
            continue
        raw = cell.get("mode") or cell.get("execution_mode")
        mode = MODE_ALIASES.get(raw, raw) if isinstance(raw, str) else None
        short = {"cold-e2e": "cold", "warm-jit": "warm",
                 "phase-split": "phase"}.get(mode)  # type: ignore[arg-type]
        if short is None:
            continue
        groups[short].append(float(ratio))
        overall.append(float(ratio))
        runtime = cell.get("runtime") or cell.get("variant") or "unknown"
        by_runtime.setdefault(str(runtime), {"cold": [], "warm": [],
                                              "phase": []})[short].append(
            float(ratio))
    return {"overall": _geo(overall), "cold": _geo(groups["cold"]),
            "warm": _geo(groups["warm"]), "phase": _geo(groups["phase"]),
            "by_runtime": {rt: {m: _geo(v[m]) for m in v}
                           for rt, v in by_runtime.items()}}


def summarize_cells(
    samples_by_cell: dict[str, dict[str, list]],
    cell_meta: dict[str, dict],
    *,
    threshold: float,
    jfr_threshold: float,
    runtimes: tuple[str, ...] | list[str] | None = None,
    sidecar_by_cell: dict[tuple[str, str], dict] | None = None,
) -> list[dict]:
    """Paired-block ratios, bootstrap CIs, and materiality labels (Section 7).

    samples_by_cell maps campaign keys ``benchmark:variant:mode:opt`` to
    per-runtime fork-statistic lists. Entries may be plain floats (legacy
    positional form, eligible by construction) or dicts carrying their own
    ``fork``/``block`` identity; dicts pair by fork index and only pairs
    where both sides are eligible, uncensored, and non-None are used, so a
    failed fork on one side never shifts later forks into the wrong slot.
    One summary cell is emitted per JVM
    runtime pairing native against that runtime; every cell carries its full
    cell_key so --compare matches accurately. Unpaired sides yield real
    per-runtime statistics with an unresolved classification and a note,
    never invented ratios. When ``runtimes`` is given, only the active JVM
    runtimes are emitted (e.g. ``--jvm temurin`` emits temurin only);
    the default preserves JVM_RUNTIMES for existing unit tests.
    """
    active = tuple(runtimes) if runtimes is not None else JVM_RUNTIMES
    wanted = tuple(r for r in active if r in JVM_RUNTIMES)
    if not wanted:
        wanted = JVM_RUNTIMES
    cells = []
    for key, series in samples_by_cell.items():
        benchmark, variant, mode, opt = key.split(":")
        meta = cell_meta.get(key, {})
        # Note [B3 Perf Runner Tooling]
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # BATCH 134 linearizes the O(N^2) / repeated-scan hot paths in the
        # perf runners without touching any INV-TEST-001..004 gate: guard
        # predicates, SHA-256 same-source verification, the seeded canary,
        # ratio/geomean formulas, CLI flags, and JSON schemas are
        # byte-for-byte preserved. The pattern throughout is the same:
        # build an indexed dict/set (or read a file) ONCE, then answer
        # every per-cell / per-runtime query from the index in O(1). Hot
        # regexes live precompiled at module level; no `re.compile` /
        # `re.search` with a pattern string remains on any per-cell path.
        # The native side is runtime-independent: scan its forks (and its
        # carried load readings) ONCE per cell instead of once per JVM
        # runtime in the loop below.
        native = series.get("native", [])
        native_by_fork = _eligible_fork_map(native)
        native_vals = list(native_by_fork.values())
        native_fork_loads = _fork_load_values(native)
        for jvm_runtime in wanted:
            jvm = series.get(jvm_runtime, [])
            jvm_by_fork = _eligible_fork_map(jvm)
            blocks = [
                {"native": native_by_fork[fork], "jvm": jvm_by_fork[fork],
                 "censored": False}
                for fork in sorted(native_by_fork)
                if fork in jvm_by_fork
            ]
            complete, censored = drop_censored_blocks(blocks)
            jvm_vals = list(jvm_by_fork.values())
            fork_loads = native_fork_loads + _fork_load_values(jvm)
            max_load = max(fork_loads) if fork_loads else None
            ncpu = meta.get("ncpu")
            try:
                ncpu_num = (
                    float(ncpu)
                    if isinstance(ncpu, (int, float)) and not isinstance(ncpu, bool)
                    else None
                )
            except (TypeError, ValueError):
                ncpu_num = None
            noisy = (
                max_load is not None and ncpu_num is not None
                and ncpu_num > 0 and max_load > ncpu_num
            )
            cell: dict = {
                "max_loadavg_1m": max_load,
                "noisy_host": bool(noisy),
                "benchmark": benchmark, "variant": variant, "mode": mode,
                "runtime": jvm_runtime, "opt_level": opt,
                "cell_key": cell_key(
                    {"id": benchmark, "variant": variant}, jvm_runtime,
                    mode, opt,
                ),
                "input_manifest_sha256": meta.get("input_manifest_sha256"),
                "artifact_packaging": meta.get("artifact_packaging"),
                "compiler": meta.get("compiler"),
                "jdk_version": meta.get("jdk_version"),
                "platform": meta.get("platform"),
                "blocks": len(complete),
                "censored_blocks": censored,
                "native_blocks": len(native_vals),
                "jvm_blocks": len(jvm_vals),
                "native_mean_ns": (
                    sum(native_vals) / len(native_vals)
                    if native_vals else None
                ),
                "jvm_mean_ns": (
                    sum(jvm_vals) / len(jvm_vals) if jvm_vals else None
                ),
                # Per-fork native wall times in fork order plus geometric
                # means. --reuse-native-from replays native_fork_ns (or
                # native_geomean_ns) so the shared denominator keeps
                # GM(native) exact instead of substituting the arithmetic
                # mean native_mean_ns into geometric-mean ratios
                # (AM-vs-GM distortion, Wave 25 post-mortem).
                "native_fork_ns": (
                    [float(native_by_fork[f])
                     for f in sorted(native_by_fork)]
                    if native_vals else None
                ),
                "native_geomean_ns": (
                    float(math.exp(sum(
                        math.log(v) for v in native_vals
                    ) / len(native_vals)))
                    if native_vals and all(
                        isinstance(v, (int, float))
                        and not isinstance(v, bool) and v > 0
                        for v in native_vals
                    ) else None
                ),
                "jvm_geomean_ns": (
                    float(math.exp(sum(
                        math.log(v) for v in jvm_vals
                    ) / len(jvm_vals)))
                    if jvm_vals and all(
                        isinstance(v, (int, float))
                        and not isinstance(v, bool) and v > 0
                        for v in jvm_vals
                    ) else None
                ),
            }
            if len(complete) < 2:
                missing = (
                    "native" if len(native_vals) < 2
                    else jvm_runtime
                )
                cell.update(
                    ratio=None, ci_lo=None, ci_hi=None,
                    classification="unresolved",
                    note=f"unpaired: {missing} side has <2 blocks",
                    jfr_triggered=False,
                )
            else:
                try:
                    ratios = paired_ratios(
                        [b["jvm"] for b in complete],
                        [b["native"] for b in complete],
                    )
                    ratio = log_mean_ratio(ratios)
                    ci_lo, ci_hi = block_bootstrap_ci(ratios, seed=0xC10C)
                except ValueError as exc:
                    # Degenerate fork statistics (e.g. a zero-work kernel
                    # timing 0ns) admit no ratio; report unresolved with a
                    # note instead of aborting the campaign or inventing
                    # a ratio.
                    cell.update(
                        ratio=None, ci_lo=None, ci_hi=None,
                        classification="unresolved",
                        note=f"degenerate fork statistics: {exc}",
                        jfr_triggered=False,
                    )
                else:
                    cell.update(
                        ratio=ratio, ci_lo=ci_lo, ci_hi=ci_hi,
                        classification=classify_compare(
                            ci_lo, ci_hi, threshold=threshold
                        ),
                        jfr_triggered=should_trigger_jfr(
                            ratio, ci_lo, ci_hi, threshold=jfr_threshold
                        ),
                    )
            if sidecar_by_cell is not None:
                sidecar = sidecar_by_cell.get((key, jvm_runtime))
                if isinstance(sidecar, dict):
                    cell.update(
                        alloc_bytes=sidecar.get("alloc_bytes"),
                        spec_attempts=sidecar.get("spec_attempts"),
                        spec_aborts=sidecar.get("spec_aborts"),
                        sp_single_fiber_unbounded=sidecar.get(
                            "sp_single_fiber_unbounded"),
                        anomalies=list(
                            sidecar.get("anomalies") or []),
                    )
            cells.append(cell)
    return cells


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Native GHC vs. JVM-GHC benchmark campaign"
    )
    # W20-6: tier default stays "1" (fast); Tier 4 (compile-module-graph,
    # self-compile-hello) and --compile campaigns reuse the persistent ghcd
    # daemon and the warm full-backend batch JVM (warmed before the timed
    # region) instead of cold-spawning per module.
    parser.add_argument("--tier", default="1",
                        choices=["1", "2", "3", "4", "1,2", "1,2,3", "all"],
                        help="benchmark tier subset (default: 1; '1,2,3' "
                        "selects all warm-capable runtime tiers; tier 4 runs "
                        "the compile-module-graph and self-compile-hello "
                        "cells through the warm persistent compilers)")
    parser.add_argument("--only", default="", help="comma-separated family IDs")
    parser.add_argument("--mode", default="cold", choices=["cold", "phase", "warm"])
    parser.add_argument("--opt", default="O1", choices=["O0", "O1", "O2"])
    parser.add_argument("--jvm", default="both", choices=["temurin", "graal", "both"])
    parser.add_argument(
        "--jvm-extra-flags", action="append", default=None,
        help="extra JVM flags for every JVM benchmark fork (repeatable; "
        "each value shlex-split; use the equals form "
        "--jvm-extra-flags=\"-XX:+UseParallelGC -XX:NewRatio=1\" since "
        "values start with -; spliced before -jar; explicit -Xmx / "
        "ActiveProcessorCount / UseCompactObjectHeaders / "
        f"DontCompileHugeMethods override defaults; env fallback "
        f"{JVM_EXTRA_FLAGS_ENV} when not passed)",
    )
    parser.add_argument("--gc", default="default", choices=list(GC_CHOICES),
                        help="opt-in GC profile for every JVM fork (default: "
                        "no collector flag, JVM default collector, baselines "
                        "unchanged; g1: -XX:+UseG1GC, zgc: -XX:+UseZGC "
                        "(generational ZGC is the sole ZGC mode on JDK 25), "
                        "parallel: -XX:+UseParallelGC; refuses when "
                        "--jvm-extra-flags already names a collector)")
    parser.add_argument("--no-aot-cache", action="store_true", default=False,
                        help="disable the default shared Leyden -XX:AOTCache "
                        "(RTS+boot-archive content-hashed cache mapped on "
                        "Leyden-capable cold-e2e forks: Temurin and GraalVM "
                        "25+; also disabled by "
                        "GHC_JVM_NO_AOT=1, -Dghcjvm.aot=false, explicit "
                        "-XX:AOT* flags, or a runtime without Leyden support)")
    parser.add_argument("--compiler", default="all",
                        choices=["native", "stage1", "ghcd", "stage2", "java-batch", "exe-ghc", "all"])
    parser.add_argument("--use-exe-ghc",
                        action=argparse.BooleanOptionalAction, default=None,
                        help="compile JVM .hs programs through unified "
                        "exe:ghc (stage1/ghc --target=jvm, MstgToJvmClass "
                        "in-process; zero jvm/compiler subprocesses). "
                        "DEFAULT ON for the normal .hs runner (Goal 0037); "
                        "--no-use-exe-ghc expressly selects the legacy "
                        "batch diagnostic route, as do the explicit "
                        "--compiler stage1/ghcd/stage2/java-batch tools. "
                        "Env opt-out GHC_JVM_USE_EXE_GHC=0; requires "
                        "GHC_JVM_PRODUCTION_BOOT_JAR and a stage1 exe:ghc "
                        "(fail-closed, no legacy fallback, no stale "
                        "boot-archive/AOT cache)")
    parser.add_argument("--compile", action="store_true",
                        help="run the compile matrix (default off: the runtime "
                        "builds already compile through the warm persistent "
                        "compilers; the matrix additionally times every "
                        "compiler category)")
    parser.add_argument("--compile-scope", default="backend", choices=["source", "backend", "both"])
    parser.add_argument("--artifact", default="both", choices=["pruned", "unpruned", "both"])
    parser.add_argument("--profile", default="native", choices=["native", "pure"])
    parser.add_argument("--forks", type=int, default=12)
    parser.add_argument("--warmup", type=int, default=5)
    parser.add_argument("--iterations", type=int, default=15)
    parser.add_argument("--seed", type=int, default=0)
    parser.add_argument("--calibrate", action="store_true")
    parser.add_argument("--input-manifest", type=Path, default=None)
    parser.add_argument("--jfr", action="store_true")
    parser.add_argument("--jfr-threshold", type=float, default=DEFAULT_JFR_THRESHOLD)
    parser.add_argument("--collect-sidecar-metrics", action="store_true",
                        default=False,
                        help="pass -Dghcjvm.bench.metrics=<per-fork-tmp> on "
                        "every JVM fork and aggregate any emitted "
                        "BenchLauncher sidecar (alloc_bytes, "
                        "spec_attempts/aborts, "
                        "sp_single_fiber_unbounded, anomalies) onto the "
                        "summary cell")
    parser.add_argument("--perf", action="store_true")
    parser.add_argument("--json", type=Path, default=None)
    parser.add_argument("--compare", type=Path, default=None)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--budget-seconds", type=float, default=7200.0)
    parser.add_argument("--resume", type=Path, default=None)
    parser.add_argument("--reuse-native-from", type=Path, default=None,
                        help="reuse recorded native denominators from a "
                        "previous summary.json so A/B arms share the EXACT "
                        "same native denominator: per selected cell the "
                        "recorded per-fork native_fork_ns/native_geomean_ns "
                        "(never the arithmetic mean native_mean_ns, "
                        "avoiding AM-vs-GM distortion of geometric-mean "
                        "ratios) and native_blocks are verified "
                        "(benchmark+variant+mode+opt match, seed match when "
                        "recorded, input-manifest match when recorded) and "
                        "substituted at summarize time, while the native "
                        "oracle binary is still compiled fresh and every "
                        "fork's JVM measurement stays oracle-gated against "
                        "its live stdout/exit; unresolved sub-tick native "
                        "cells stay unresolved (never fabricated ratios)")
    parser.add_argument("--native-ghc", default=None)
    parser.add_argument("--stage1", default=None)
    parser.add_argument("--stage2-jar", type=Path, default=None)
    parser.add_argument("--java", default="java")
    return parser


COMPILER_FOR_FLAG = {
    "native": ["native-ghc"],
    "stage1": ["jvm-stage1-cli"],
    "ghcd": ["jvm-ghcd"],
    "stage2": ["jvm-stage2"],
    "java-batch": ["jvm-java-batch"],
    "exe-ghc": ["jvm-exe-ghc"],
    "all": list(COMPILERS),
}

SCOPE_FOR_FLAG = {
    "backend": ["backend"],
    "source": ["source_composite"],
    "both": ["backend", "source_composite"],
}

PRUNE_FOR_ARTIFACT = {
    "pruned": ["host-assisted"],
    "unpruned": ["pure-haskell"],
    "both": ["host-assisted", "pure-haskell"],
}


def capture_environment(java: str) -> tuple[str | None, str, str]:
    """Record the JDK version, platform, and host once per campaign."""
    jdk_version: str | None = None
    try:
        proc = subprocess.run(
            [java, "-version"], capture_output=True, timeout=30.0
        )
        blob = (proc.stderr or b"") + (proc.stdout or b"")
        text = blob.decode("utf-8", "replace")
        first = text.splitlines()[0].strip() if text.splitlines() else ""
        jdk_version = first or None
    except (OSError, subprocess.TimeoutExpired):
        jdk_version = None
    try:
        host = socket.gethostname()
    except OSError:
        host = "unknown"
    plat = f"{sys.platform}-{platform_mod.machine()}"
    return jdk_version, plat, host


def _git_line(*argv: str) -> str | None:
    """One git plumbing line (None when git is missing/failing)."""
    try:
        proc = subprocess.run(
            ["git", *argv], capture_output=True, timeout=10.0,
            cwd=str(ROOT),
        )
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.decode("utf-8", "replace").strip() or None


def git_provenance() -> dict[str, str | None]:
    """Source-commit provenance for the campaign (never raises).

    Records the exact ``git_commit`` (full SHA) and ``git_branch`` the
    campaign ran from, so A/B arms are never silently confounded by
    lineage drift (audit §2.3). Missing git metadata degrades to None.
    """
    return {
        "git_commit": _git_line("rev-parse", "HEAD"),
        "git_branch": _git_line("rev-parse", "--abbrev-ref", "HEAD"),
    }


def ghcjvm_sysprops(
    extra_flags: list[str] | None = None,
) -> list[str]:
    """Sorted unique ``-Dghcjvm.*`` system properties for the campaign.

    Collects every ``-Dghcjvm.*`` token from ``JAVA_TOOL_OPTIONS`` (the
    channel the audit found invisible: raw JSONs recorded
    ``jvm_extra_flags: []`` while ``-Dghcjvm.codegen.*`` toggles rode the
    environment) plus any in the validated ``--jvm-extra-flags`` list.
    """
    found: set[str] = set()
    try:
        tool_options = shlex.split(os.environ.get("JAVA_TOOL_OPTIONS", ""))
    except ValueError:
        tool_options = []
    for token in list(tool_options) + list(extra_flags or []):
        if isinstance(token, str) and token.startswith("-Dghcjvm."):
            found.add(token)
    return sorted(found)


def boot_archive_sha256() -> str | None:
    """Boot-archive digest for the campaign (None when unavailable).

    Prefers the recorded bytecode digest from
    ``.build/boot-archive/producer-evidence.txt``; falls back to the
    SHA-256 of ``boot-archive.jar`` when present. Never raises.
    """
    try:
        recorded = boot_archive_provenance()
    except Exception:  # noqa: BLE001 - provenance must never break a run
        recorded = {}
    sha = recorded.get("boot_archive_compiler_rts_sha256")
    if isinstance(sha, str) and sha:
        return sha
    for candidate in (
        FULL_BACKEND_BUILD_ROOT / "boot-archive" / "boot-archive.jar",
        FULL_BACKEND_BUILD_ROOT / "boot-archive.jar",
    ):
        try:
            if candidate.is_file():
                return "sha256:" + sha256_file(candidate)
        except OSError:
            continue
    return None


# ---------------------------------------------------------------------------
# INV-TEST-004: genuine cryptographic canonical-`.hs` provenance + 2-seed
# canary. The campaign's top-level ``provenance`` claim must carry
# ``provenance_mode == "canonical-hs-pipeline"`` with per-cell
# ``canonical_source_sha256`` (verified by
# ``perf_dashboard.verify_nonjvm_provenance`` against
# ``perf_dashboard.canonical_source_hashes``), identical program argv,
# byte-identical stdout, and a passing seeded canary -- otherwise
# ``run_ab_reeval.py`` refuses the JSON fail-closed. Nothing here is
# hardcoded True: every flag derives from actual campaign outcomes.
# ---------------------------------------------------------------------------


def verify_two_seed_canary(
    run_native: Callable[[list[str]], bytes | None],
    run_jvm: Callable[[list[str]], bytes | None],
    seed_argvs: Sequence[Sequence[str]],
) -> bool:
    """Return True only for genuinely seed-sensitive, agreeing outputs.

    Each ``run_*`` callable executes its side's already-compiled artifact
    with the given extra argv suffix and returns the raw stdout bytes
    (None when the run failed or timed out). ``seed_argvs`` carries at
    least two DISTINCT per-seed argv suffixes (e.g. ``[["--seed=1"],
    ["--seed=2"]]``). The canary passes only when the JVM side agrees
    byte-for-byte with native on EVERY seed and outputs DIFFER across
    seeds on both sides (constant stdout across seeds means the binary
    ignores its input -- the classic prebaked-stdout cheat). Mirrors the
    semantics of ``run_canonical_multibackend.verify_seeded_canary``;
    never raises (any failure fails closed to False).

    Strictness (w281-s5d): EVERY distinct seed is executed and must
    agree byte-for-byte; outputs must be pairwise distinct across
    seeds on both sides; non-bytes stdout (``str``/``int``/``None``)
    fails closed instead of raising; and the first seed is re-run
    last on both sides and must reproduce its first bytes exactly,
    which exposes cached-output replay (a side serving stale bytes
    on repeat) that a single pass cannot see.
    """
    try:
        distinct: list[list[str]] = []
        for argv in seed_argvs or []:
            if isinstance(argv, (str, bytes)):
                return False  # bare string is not an argv suffix list
            item = [str(token) for token in argv]
            if item not in distinct:
                distinct.append(item)
    except TypeError:
        return False
    if len(distinct) < 2:
        return False

    def _raw(run: Callable[[list[str]], bytes | None],
             suffix: list[str]) -> bytes | None:
        try:
            out = run(list(suffix))
        except Exception:  # noqa: BLE001 - launch failure fails closed
            return None
        if isinstance(out, (bytes, bytearray, memoryview)):
            return bytes(out)
        return None

    native = [_raw(run_native, argv) for argv in distinct]
    jvm = [_raw(run_jvm, argv) for argv in distinct]
    # Cached-replay probe: repeat the first seed on both sides.
    native.append(_raw(run_native, distinct[0]))
    jvm.append(_raw(run_jvm, distinct[0]))
    if any(out is None for out in (*native, *jvm)):
        return False
    if native[-1] != native[0] or jvm[-1] != jvm[0]:
        return False
    if any(n_out != j_out for n_out, j_out in zip(native[:-1], jvm[:-1])):
        return False
    return (len(set(native[:-1])) == len(native[:-1])
            and len(set(jvm[:-1])) == len(jvm[:-1]))


def build_bench_provenance(
    cells: Sequence[dict],
    *,
    oracle_mismatches: int = 0,
    canary_passed: bool = False,
    same_argv: bool = False,
    suite_root: Path | str = SUITE_DIR,
    manifest_path: Path | str | None = None,
) -> dict:
    """Build the top-level INV-TEST-004 provenance claim for a campaign.

    ``canonical_source_sha256`` maps each selected ``"<family>:<variant>"``
    cell to the SHA-256 of the exact committed ``.hs`` source compiled for
    it, computed with the same ``perf_dashboard.canonical_source_hashes``
    algorithm the ingest gate verifies against (hashes match 100% for
    every cell id / family). ``stdout_byte_identical`` is True only when
    at least one cell resolved AND the campaign recorded zero oracle
    mismatches; ``seeded_canary_passed`` is passed through honestly from
    the campaign canary (never defaulted True).
    """
    try:
        if manifest_path is None:
            hashes = canonical_source_hashes(suite_root=suite_root)
        else:
            hashes = canonical_source_hashes(
                suite_root=suite_root, manifest_path=manifest_path)
    except Exception:  # noqa: BLE001 - unresolvable sources fail closed
        hashes = {}
    if not isinstance(hashes, dict):
        hashes = {}
    per_cell: dict[str, str] = {}
    requested: set[str] = set()
    for cell in cells or []:
        if not isinstance(cell, dict):
            continue
        family = str(cell.get("id", ""))
        variant = str(cell.get("variant", "default"))
        if not family:
            continue
        key = f"{family}:{variant}"
        requested.add(key)
        sha = hashes.get(key, hashes.get(family))
        if not isinstance(sha, str) or len(sha) != 64:
            continue
        try:
            int(sha, 16)
        except ValueError:
            continue
        per_cell[key] = sha
    try:
        mismatches = int(oracle_mismatches)
    except (TypeError, ValueError):
        mismatches = 1
    # Fail closed: the canonical mode is claimed only when every
    # requested cell resolved to a SHA-256 (never for an empty or
    # partial map, e.g. the ImportError fallback above). Downstream
    # ingest refuses any non-canonical mode.
    complete = bool(requested) and set(per_cell) == requested
    return {
        "provenance_mode": (PROVENANCE_MODE_CANONICAL if complete
                            else "unresolved-canonical-hs"),
        "canonical_source_sha256": per_cell,
        "same_argv": bool(same_argv),
        "stdout_byte_identical": complete and mismatches == 0,
        "seeded_canary_passed": bool(canary_passed),
    }


def run_bench_two_seed_canary(
    cells: Sequence[dict],
    programs: dict[str, Path],
    *,
    mode: str,
    opt: str,
    java: str,
    profile: str = "native",
    jvm_extra_flags: Sequence[str] | None = None,
    aot: tuple | None = None,
    out: Path | None = None,
    timeout_s: float = DEFAULT_FORK_TIMEOUT_S,
    seed_base: int = 0,
) -> bool:
    """Execute the genuine campaign 2-seed canary on one compiled cell.

    Picks the first selected cell with both a native binary and a JVM
    program present, runs each side under two distinct ``--seed=`` values
    through the same cold-fork argv construction (identical program argv
    on both sides; only the launcher prefix differs), and checks JVM /
    native agreement plus seed-sensitivity via
    :func:`verify_two_seed_canary`. Returns False when no cell has both
    artifacts (nothing compiled), when either side fails to launch, or
    when outputs mismatch or are seed-constant. Never raises: the canary
    must never break a campaign.
    """
    try:
        ordered = list(cells or [])
    except TypeError:
        return False
    for cell in ordered:
        if not isinstance(cell, dict):
            continue
        try:
            # Note [Tier-4 Cold-Only Single-Shot Cells]: programs are
            # keyed by effective execution mode (cold-e2e for rerouted
            # Tier-4 cells even in warm campaigns).
            exec_mode = cell_execution_mode(cell, mode)
            native_program = programs.get(
                cell_key(cell, "native", exec_mode, opt))
            jvm_program = None
            for runtime in JVM_RUNTIMES:
                candidate = programs.get(
                    cell_key(cell, runtime, exec_mode, opt))
                if candidate is not None:
                    jvm_program = candidate
                    break
            if native_program is None or jvm_program is None:
                continue
            if not (Path(native_program).is_file()
                    and Path(jvm_program).is_file()):
                continue
        except Exception:  # noqa: BLE001 - unusable cell: try the next
            continue
        try:
            if out is None:
                return False
            extra = cell_param_args(cell)
            if cell.get("id") == "json-parse-render":
                extra.append(f"--fixture={json_fixture_path()}")
            native_base = [str(native_program)]
            fork_tmp = ensure_private_jvm_tmpdir(
                out,
                f"jvm-tmp-canary-{cell.get('id')}-{cell.get('variant')}",
            )
            jvm_base = jvm_runtime_argv(
                java, Path(jvm_program), profile, tmpdir=fork_tmp,
                jvm_extra_flags=list(jvm_extra_flags or []), aot=aot)
            variant_arg = f"--variant={cell.get('variant')}"
            try:
                base_seed = int(seed_base)
            except (TypeError, ValueError):
                base_seed = 0
            seeds = [
                1 + (base_seed + 104729 * fork) % 2147483646
                for fork in (0, 1)
            ]
            seed_argvs = [[f"--seed={seed}"] for seed in seeds]

            def _run(base: list[str], tail: list[str]) -> bytes | None:
                try:
                    result = run_supervised(
                        [*base, *tail], timeout_s=timeout_s,
                        supervisor_dir=out)
                except Exception:  # noqa: BLE001 - launch failure: None
                    return None
                if result.exit_code != 0:
                    return None
                return bytes(result.stdout or b"")

            def run_native(suffix: list[str]) -> bytes | None:
                return _run(native_base, [*suffix, variant_arg, *extra])

            def run_jvm(suffix: list[str]) -> bytes | None:
                return _run(jvm_base, [*suffix, variant_arg, *extra])

            return verify_two_seed_canary(run_native, run_jvm, seed_argvs)
        except Exception:  # noqa: BLE001 - canary never breaks a campaign
            return False
    return False


def json_fixture_path() -> Path:
    """Absolute 1 MiB json-parse-render fixture (generated if stale)."""
    path = SUITE_DIR / "fixtures" / "jstg-sample.json"
    try:
        if path.is_file() and path.stat().st_size == 1048576:
            return path.resolve()
    except OSError:
        pass
    generator = SUITE_DIR / "fixtures" / "generate_json_fixture.py"
    subprocess.run(
        [sys.executable, str(generator), "--out", str(path)],
        check=True, timeout=300.0,
    )
    return path.resolve()


def cell_param_args(cell: dict) -> list[str]:
    """Manifest family parameters as --key=value kernel arguments."""
    args = []
    for key in sorted(cell.get("parameters", {})):
        if key == "seed":
            continue
        args.append(f"--{key}={cell['parameters'][key]}")
    return args


# Bounded calibration pilot (Section 4): scale one linear repetition
# parameter toward the 50-500ms single-fork window. At most
# CALIBRATE_MAX_ADJUSTMENTS adjustments per cell; the pilot never runs
# measured forks itself.
CALIBRATE_MIN_NS = 50_000_000
CALIBRATE_MAX_NS = 500_000_000
CALIBRATE_TARGET_NS = 150_000_000
CALIBRATE_MAX_ADJUSTMENTS = 8
CALIBRATE_SEED_OFFSET = 104729 * 100003

LINEAR_PARAM_EXCLUDE = ("seed", "seed_base")


def select_linear_param(params: dict) -> str | None:
    """Pick the cell's linear repetition parameter, if any.

    Heuristic: the first sorted numeric parameter outside the seed
    schedule. Families expose one scale knob each (n, starts, items,
    board, keys, ...); non-numeric-only cells report None and skip.
    """
    for key in sorted(params):
        if key in LINEAR_PARAM_EXCLUDE:
            continue
        value = params[key]
        if isinstance(value, bool):
            continue
        if isinstance(value, (int, float)) and value > 0:
            return key
    return None


def scale_linear_param(
    current: int | float,
    measured_ns: int | None,
    *,
    target_ns: int = CALIBRATE_TARGET_NS,
) -> int | float | None:
    """Scale one repetition parameter toward the target runtime.

    Returns the adjusted value, or None when no adjustment applies
    (unmeasurable sample or already proportional). The per-step factor is
    clamped to [0.1, 10] so one noisy probe cannot explode the workload.
    """
    if measured_ns is None or measured_ns <= 0:
        return None
    if isinstance(current, bool) or not isinstance(current, (int, float)):
        return None
    if current <= 0:
        return None
    factor = target_ns / measured_ns
    factor = min(10.0, max(0.1, factor))
    if isinstance(current, int):
        return max(1, round(current * factor))
    return max(1e-9, current * factor)


def pilot_calibrate(
    initial: int | float,
    measure_ns,
    *,
    max_adjustments: int = CALIBRATE_MAX_ADJUSTMENTS,
    target_ns: int = CALIBRATE_TARGET_NS,
    min_ns: int = CALIBRATE_MIN_NS,
    max_ns: int = CALIBRATE_MAX_NS,
) -> tuple[int | float, list[dict]]:
    """Bounded pilot loop over a measurement callable (pure; unit-testable).

    measure_ns(value) returns single-fork wall_ns or None when the probe
    failed. Probes at most max_adjustments + 1 times and adjusts at most
    max_adjustments times; returns (final_value, adjustment_log).
    """
    current = initial
    log: list[dict] = []
    for step in range(max_adjustments + 1):
        measured = measure_ns(current)
        entry: dict = {"value": current, "measured_ns": measured}
        if measured is None or measured <= 0:
            entry["action"] = "stop-unmeasurable"
            log.append(entry)
            break
        if min_ns <= measured <= max_ns:
            entry["action"] = "in-window"
            log.append(entry)
            break
        if step >= max_adjustments:
            entry["action"] = "budget-exhausted"
            log.append(entry)
            break
        scaled = scale_linear_param(current, measured, target_ns=target_ns)
        if scaled is None or scaled == current:
            entry["action"] = "stable"
            log.append(entry)
            break
        entry["action"] = "adjust"
        entry["next"] = scaled
        log.append(entry)
        current = scaled
    return current, log


def write_calibration(out_dir: Path, calibrated: dict[str, dict]) -> Path:
    """Persist the calibrated input record for the campaign."""
    path = out_dir / "calibration.json"
    payload = {"schema": "ghcjvm-calibration-v1", "cells": calibrated}
    path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return path


def calibrate_cell(
    cell: dict,
    *,
    runtime: str,
    program: Path,
    java: str,
    seed_base: int,
    timeout_s: float,
    profile: str = "native",
    max_adjustments: int = CALIBRATE_MAX_ADJUSTMENTS,
    out_dir: Path | None = None,
    jvm_extra_flags: list[str] | None = None,
    supervisor_dir: Path | str | None = None,
) -> dict:
    """Run the bounded pilot for one cell and fix its input parameters.

    Times single pilot forks (on a fixed off-schedule seed so the measured
    seed schedule is untouched), scales the linear repetition parameter,
    and writes the result back into ``cell["parameters"]`` in place.
    Returns the calibration record for calibration.json.
    """
    params = dict(cell.get("parameters", {}))
    key = select_linear_param(params)
    record: dict = {
        "benchmark": cell["id"],
        "variant": cell["variant"],
        "parameter": key,
        "target_window_ns": [CALIBRATE_MIN_NS, CALIBRATE_MAX_NS],
        "max_adjustments": max_adjustments,
    }
    if key is None:
        record["status"] = "skipped-no-linear-param"
        record["parameters"] = params
        return record
    pilot_seed = 1 + ((seed_base + CALIBRATE_SEED_OFFSET) % 2147483646)
    if program.suffix == ".jar":
        tmp_base = out_dir if out_dir is not None else program.parent
        jvm_tmp = ensure_private_jvm_tmpdir(
            tmp_base, f"jvm-tmp-{cell['id']}-{cell['variant']}-calibrate"
        )
        base = jvm_runtime_argv(
            java, program, profile, tmpdir=jvm_tmp,
            jvm_extra_flags=jvm_extra_flags,
        )
    else:
        base = [str(program)]

    def measure(value: int | float) -> int | None:
        trial = dict(params)
        trial[key] = value
        extra = [
            f"--{k}={trial[k]}" for k in sorted(trial) if k != "seed"
        ]
        if cell["id"] == "json-parse-render":
            extra.append(f"--fixture={json_fixture_path()}")
        argv = (
            base + [f"--seed={pilot_seed}",
                    f"--variant={cell['variant']}"] + extra
        )
        try:
            result = run_supervised(
                argv, timeout_s=timeout_s,
                supervisor_dir=(
                    supervisor_dir if supervisor_dir is not None else out_dir),
            )
        except Exception:
            return None
        if result.censored or result.exit_kind != "exit":
            return None
        if (result.exit_code or 0) != 0 or result.wall_ns <= 0:
            return None
        return result.wall_ns

    initial = params[key]
    final, log = pilot_calibrate(
        initial, measure, max_adjustments=max_adjustments
    )
    params[key] = final
    cell["parameters"] = params
    record.update(
        status="calibrated",
        initial=initial,
        final=final,
        parameters=params,
        adjustments=log,
        pilot_seed=pilot_seed,
        in_window=any(e.get("action") == "in-window" for e in log),
    )
    return record


def maybe_perf_rerun(
    *,
    cell_summary: dict,
    base_argv: list[str] | None,
    program: Path | None,
    benchmark_argv: list[str],
    out_dir: Path,
    timeout_s: float,
    supervisor_dir: Path | str | None = None,
) -> None:
    """Bounded diagnostic perf/time probe for a threshold-exceeding cell.

    Runs one single-seed probe (plus ``perf stat`` hardware counters when
    the tool exists) and records a structured native-perf diagnostic
    summary under <out>/perf/. Diagnostic probes are excluded from headline
    timing. A missing program or absent perf tool yields an explicit
    skipped/absent record, never silence.
    """
    dest = (
        out_dir / "perf"
        / f"{cell_summary['benchmark']}-{cell_summary['variant']}"
        f"-{cell_summary.get('runtime', 'unknown')}"
    )
    dest.mkdir(parents=True, exist_ok=True)
    summary: dict = {
        "benchmark": cell_summary["benchmark"],
        "variant": cell_summary["variant"],
        "runtime": cell_summary.get("runtime"),
        "program": str(program) if program is not None else None,
        "benchmark_argv": list(benchmark_argv),
    }
    if base_argv is None or program is None or not program.is_file():
        summary["status"] = "skipped-no-program"
        (dest / "perf-summary.json").write_text(
            json.dumps(summary, indent=2) + "\n", encoding="utf-8"
        )
        cell_summary["perf_note"] = "perf skipped: no program artifact"
        return
    try:
        result = run_supervised(
            base_argv + benchmark_argv, timeout_s=timeout_s,
            supervisor_dir=(
                supervisor_dir if supervisor_dir is not None else out_dir),
        )
        summary["probe"] = {
            "wall_ns": result.wall_ns,
            "exit_code": result.exit_code,
            "exit_kind": result.exit_kind,
            "censored": result.censored,
        }
    except Exception as exc:
        summary["probe_error"] = str(exc)
    perf = shutil.which("perf")
    if perf is None:
        summary["tool"] = "perf-absent"
        summary["status"] = (
            "summary-without-perf-counters"
            if "probe" in summary else "probe-failed-no-perf"
        )
    else:
        argv = [
            perf, "stat", "-x,", "-e",
            "cycles,instructions,cache-misses",
            "--", *base_argv, *benchmark_argv,
        ]
        try:
            proc = _run_in_process_group(argv, timeout_s=timeout_s)
            summary["tool"] = "perf-stat"
            summary["returncode"] = proc.returncode
            summary["stderr_tail"] = proc.stderr.decode(
                "utf-8", "replace"
            )[-2000:]
            summary["status"] = (
                "ok" if proc.returncode == 0 else "perf-failed"
            )
        except (OSError, subprocess.TimeoutExpired) as exc:
            summary["tool"] = "perf-stat"
            summary["status"] = f"perf-failed: {exc}"
    (dest / "perf-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    cell_summary["perf_note"] = (
        f"perf diagnostic written ({summary['status']})"
    )


def run_perf_diagnostics(
    summary: dict,
    programs: dict[str, Path],
    *,
    java: str,
    profile: str,
    mode: str,
    opt: str,
    out_dir: Path,
    timeout_s: float,
    jvm_extra_flags: list[str] | None = None,
    supervisor_dir: Path | str | None = None,
) -> None:
    """Probe every threshold-exceeding cell once --perf is passed.

    Prefers the native reference binary for the diagnostic probe (a
    native-perf diagnostic); falls back to the cell's JVM program with
    the campaign profile flags. Untriggered cells are left alone.
    """
    for cell_summary in summary["cells"]:
        if not cell_summary.get("jfr_triggered"):
            continue
        benchmark = cell_summary["benchmark"]
        variant = cell_summary["variant"]
        cell_mode = cell_summary.get("mode", mode)
        native_key = f"{benchmark}:{variant}:native:{cell_mode}:{opt}"
        native_program = programs.get(native_key)
        if native_program is not None and native_program.is_file():
            # Native diagnostic probe: the reference binary itself.
            base_argv: list[str] | None = [str(native_program)]
            probe_program: Path | None = native_program
        else:
            jvm_program = programs.get(cell_summary["cell_key"])
            if jvm_program is not None and jvm_program.is_file():
                probe_tmp = ensure_private_jvm_tmpdir(
                    out_dir, f"jvm-tmp-{benchmark}-{variant}-perf"
                )
                base_argv = jvm_runtime_argv(
                    java, jvm_program, profile, tmpdir=probe_tmp,
                    jvm_extra_flags=jvm_extra_flags,
                )
            else:
                base_argv = None
            probe_program = jvm_program
        maybe_perf_rerun(
            cell_summary=cell_summary, base_argv=base_argv,
            program=probe_program,
            benchmark_argv=[
                f"--variant={variant}",
                "--seed=1",
            ],
            out_dir=out_dir, timeout_s=timeout_s,
            supervisor_dir=supervisor_dir,
        )


def ensure_runtime_program(
    cell: dict,
    *,
    runtime: str,
    out_dir: Path,
    repo_root: Path,
    native_ghc: str | None,
    stage1: str | None,
    stage2_jar: Path | None,
    java: str,
    opt: str,
    profile: str,
    prune: str,
    compile_timeout_s: float,
    compiler_java_opts: Sequence[str] | None = None,
    use_exe_ghc: bool | None = None,
) -> tuple[Path | None, str, str | None, str | None]:
    """Build (or reuse) the executable program for one runtime.

    Returns (program_path or None, builder_label, compile_status or None,
    note or None). compile_status preserves the compile_cell status
    ("ok", "missing-prerequisite", "compile-failed", "compile-timeout")
    so callers can propagate the real failure kind instead of collapsing
    every failed build into "missing-prerequisite".
    Only the runtime/compiler whose binary or jar is actually missing yields
    a missing-prerequisite; available toolchains are executed.
    """
    if runtime == "native":
        rec = compile_cell(
            cell, compiler="native-ghc", opt=opt, out_dir=out_dir,
            repo_root=repo_root, native_ghc=native_ghc, stage1=stage1,
            stage2_jar=stage2_jar, java=java, artifact="pruned",
            profile=profile, timeout_s=compile_timeout_s,
        )
        program = (
            out_dir / "build" / cell["id"] / cell["variant"]
            / "native-ghc" / opt / "program"
        )
        if rec.get("status") == "ok" and program.is_file():
            return program, "native-ghc", "ok", None
        return None, "native-ghc", str(
            rec.get("status", "unknown")
        ), str(rec.get("note", rec.get("status", "unknown")))
    if cell["id"] == "self-compile-hello":
        frozen = SUITE_DIR / cell["path"] / "Hello.jstg.json"
        if cell["variant"] != "source_composite" and frozen.is_file():
            # Frozen JSTG fixture: the Stage 2 backend-only path stays
            # available for jvm-stage2 coverage.
            if stage2_jar is not None and stage2_jar.is_file():
                rec = compile_cell(
                    cell, compiler="jvm-stage2", opt=opt, out_dir=out_dir,
                    repo_root=repo_root, native_ghc=native_ghc,
                    stage1=stage1, stage2_jar=stage2_jar, java=java,
                    artifact="pruned", profile=profile,
                    timeout_s=compile_timeout_s, scope="backend",
                    prune=prune,
                )
                program = (
                    out_dir / "build" / cell["id"] / cell["variant"]
                    / "jvm-stage2" / opt / "program.jar"
                )
                if rec.get("status") == "ok" and program.is_file():
                    return program, "jvm-stage2", "ok", None
            else:
                try:
                    resolve_toolchain(
                        stage1 or "jvm-unknown-java25-ghc",
                        name="jvm-stage1-cli",
                    )
                except CompileRefused:
                    pass
                else:
                    rec = compile_cell(
                        cell, compiler="jvm-stage1-cli", opt=opt,
                        out_dir=out_dir, repo_root=repo_root,
                        native_ghc=native_ghc, stage1=stage1,
                        stage2_jar=stage2_jar, java=java, artifact="pruned",
                        profile=profile, timeout_s=compile_timeout_s,
                    )
                    program = (
                        out_dir / "build" / cell["id"] / cell["variant"]
                        / "jvm-stage1-cli" / opt / "program.jar"
                    )
                    if rec.get("status") == "ok" and program.is_file():
                        return program, "jvm-stage1-cli", "ok", None
    # Every multi-module .hs benchmark (and any declined Stage 1/2 build)
    # goes through the production exe:ghc door by default (Goal 0037):
    # hs_exe_ghc_selected(None) is True inside compile_cell, so no warm
    # Java batch JVM starts implicitly. The legacy batch route remains
    # only when expressly selected (use_exe_ghc=False).
    rec = compile_cell(
        cell, compiler="jvm-full-backend", opt=opt, out_dir=out_dir,
        repo_root=repo_root, native_ghc=native_ghc, stage1=stage1,
        stage2_jar=stage2_jar, java=java, artifact="pruned",
        profile=profile, timeout_s=compile_timeout_s,
        compiler_java_opts=compiler_java_opts, use_exe_ghc=use_exe_ghc,
    )
    program = (
        out_dir / "build" / cell["id"] / cell["variant"]
        / "jvm-full-backend" / opt / "program.jar"
    )
    if rec.get("status") == "ok" and program.is_file():
        return program, "jvm-full-backend", "ok", None
    return None, "jvm-full-backend", str(
        rec.get("status", "unknown")
    ), str(rec.get("note", rec.get("status", "unknown")))


JFR_SHORT_KERNEL_BUDGET_NS = 250_000_000
JFR_DELAY_WARMUP_THRESHOLD_S = 1.0
JFR_MAX_DIAGNOSTIC_ITERATIONS = 2000


def _jfr_arg_value(argv: list[str], name: str) -> int | None:
    """Integer value of --name=N in a workload argv, or None."""
    prefix = f"--{name}="
    for arg in argv:
        if arg.startswith(prefix):
            try:
                return int(arg[len(prefix):])
            except (TypeError, ValueError):
                return None
    return None


def _jfr_set_arg(argv: list[str], name: str, value: object) -> list[str]:
    """Workload argv with --name=value replaced or appended."""
    prefix = f"--{name}="
    out = list(argv)
    replacement = f"--{name}={value}"
    for i, arg in enumerate(out):
        if arg.startswith(prefix):
            out[i] = replacement
            return out
    out.append(replacement)
    return out


def _jfr_merge_extra_args(
    workload: list[str], extra_args: list[str] | None
) -> list[str]:
    """Workload argv plus the timed run's extra args (exact same workload).

    Extra args are authoritative: a --key=value already present with a
    stale value is replaced, otherwise the arg is appended. Order of the
    original workload is preserved for backward compatibility.
    """
    out = list(workload)
    for extra in extra_args or []:
        if extra.startswith("--") and "=" in extra:
            key = extra.split("=", 1)[0] + "="
            replaced = False
            for i, arg in enumerate(out):
                if arg.startswith(key):
                    out[i] = extra
                    replaced = True
                    break
            if not replaced:
                out.append(extra)
        elif extra not in out:
            out.append(extra)
    return out


def maybe_jfr_rerun(
    *,
    cell_summary: dict,
    program: Path | None,
    benchmark_argv: list[str],
    java: str,
    out_dir: Path,
    jfr_threshold: float,
    profile: str = "native",
    extra_args: list[str] | None = None,
    seed: int | None = None,
    warmup_iterations: int | None = None,
    measured_iterations: int | None = None,
    jvm_extra_flags: list[str] | None = None,
) -> None:
    """Best-effort JFR diagnostic rerun for a triggered cell (Section 15).

    Diagnostic reruns never affect headline ABBA timing. The diagnostic
    workload mirrors the timed JVM workload exactly: ``benchmark_argv``
    plus the timed run's ``extra_args`` and deterministic ``seed`` (a
    ``--seed`` already in ``benchmark_argv`` wins for backward
    compatibility). Short kernels scale diagnostic ``--iterations`` toward
    a 250ms measured budget, and materially measurable warmups use a
    steady-state JFR ``delay=`` with undelayed fallback, so whole-process
    startup/classloading never empties the recording.
    """
    if program is None or program.suffix != ".jar":
        cell_summary["jfr_note"] = "jfr skipped: no JVM program artifact"
        return
    settings = HARNESS_DIR / "jfr" / "benchmark.jfc"
    if not settings.is_file():
        cell_summary["jfr_note"] = "jfr skipped: settings file absent"
        return
    if shutil.which("jfr") is None:
        cell_summary["jfr_note"] = "jfr skipped: jfr tool absent"
        return
    recording = (
        out_dir / "jfr"
        / f"{cell_summary['benchmark']}-{cell_summary['variant']}"
        / "recording.jfr"
    )
    recording.parent.mkdir(parents=True, exist_ok=True)
    # Exact timed-workload fidelity: extra args first, then seed, then
    # explicit warmup/measured overrides (caller-provided values win).
    workload = _jfr_merge_extra_args(list(benchmark_argv), extra_args)
    if seed is not None and _jfr_arg_value(workload, "seed") is None:
        workload.append(f"--seed={seed}")
    if not any(a.startswith("--variant=") for a in workload):
        workload.append(f"--variant={cell_summary['variant']}")
    if warmup_iterations is not None:
        workload = _jfr_set_arg(workload, "warmup", warmup_iterations)
    if measured_iterations is not None:
        workload = _jfr_set_arg(workload, "iterations", measured_iterations)
    requested_warmup = _jfr_arg_value(workload, "warmup")
    requested_iterations = _jfr_arg_value(workload, "iterations")
    # Phase attribution: estimate timed windows from the cell's
    # per-iteration mean (fork-statistic mean, ns). Diagnostic-only.
    per_iter_ns = cell_summary.get("jvm_mean_ns")
    if not isinstance(per_iter_ns, (int, float)) or not math.isfinite(
        per_iter_ns
    ) or per_iter_ns <= 0:
        per_iter_ns = None
    estimated_warmup_ns = (
        int(requested_warmup * per_iter_ns)
        if requested_warmup is not None and per_iter_ns is not None
        else None
    )
    estimated_measured_ns = (
        int(requested_iterations * per_iter_ns)
        if requested_iterations is not None and per_iter_ns is not None
        else None
    )
    effective_iterations = requested_iterations
    scaled = False
    if (
        per_iter_ns is not None
        and requested_iterations is not None
        and requested_iterations > 0
        and estimated_measured_ns is not None
        and estimated_measured_ns < JFR_SHORT_KERNEL_BUDGET_NS
    ):
        scaled_target = int(
            math.ceil(JFR_SHORT_KERNEL_BUDGET_NS / per_iter_ns)
        )
        scaled_target = max(scaled_target, requested_iterations + 1)
        scaled_target = min(scaled_target, JFR_MAX_DIAGNOSTIC_ITERATIONS)
        if scaled_target > requested_iterations:
            workload = _jfr_set_arg(
                workload, "iterations", scaled_target
            )
            effective_iterations = scaled_target
            scaled = True
            estimated_measured_ns = int(scaled_target * per_iter_ns)
    delay_s: float | None = None
    if (
        estimated_warmup_ns is not None
        and estimated_warmup_ns
        >= JFR_DELAY_WARMUP_THRESHOLD_S * 1_000_000_000
    ):
        delay_s = estimated_warmup_ns / 1_000_000_000
        delay_s = min(delay_s, 120.0)
    # Profiled image runs in-process: -Xrs plus the Reexec in-process
    # marker (ghcjvm.rts.Reexec.MARKER_PROPERTY) keep Reexec from
    # replacing the image via execv mid-recording. Mirrors
    # jvm_runtime_argv (owned tmpdir, profile defines, native access,
    # C2/huge-method, compact-header and heap flags) with
    # -XX:StartFlightRecording=... before -jar. The private tmpdir is
    # required: bypassing Reexec skips its owned-TMPDIR forwarding and
    # this JDK ignores $TMPDIR.
    jfr_extra = validate_jvm_extra_flags(list(jvm_extra_flags or []))
    jfr_tmp = ensure_private_jvm_tmpdir(recording.parent, "tmp")
    jfr_flags: list[str] = [
        "-Xrs", "-Dghcjvm.reexec.xrs=true",
        f"-Djava.io.tmpdir={jfr_tmp}",
        *jvm_profile_defines(profile),
        "--enable-native-access=ALL-UNNAMED",
        *jfr_extra,
    ]
    if _jvm_extra_heap_override(jfr_extra) is None:
        jfr_flags.append("-Xmx1g")
    delay_used: float | None = None
    fallback_used = False

    def _launch(delay: float | None) -> list[str]:
        prefix = jfr_launch_argv(
            java=java, settings=settings, recording_path=recording,
            delay_s=delay,
        )
        prefix[1:1] = with_reexec_jvm_defaults(list(jfr_flags))
        return prefix + ["-jar", str(program)] + workload

    def _write_meta(
        argv: list[str], *, recording_exists: bool, status: str
    ) -> None:
        meta = {
            "benchmark": cell_summary.get("benchmark"),
            "variant": cell_summary.get("variant"),
            "mode": cell_summary.get("mode"),
            "runtime": cell_summary.get("runtime"),
            "program": str(program),
            "argv": list(argv),
            "workload_argv": list(workload),
            "extra_args": list(extra_args or []),
            "seed": (
                seed if seed is not None
                else _jfr_arg_value(workload, "seed")
            ),
            "warmup_iterations": {
                "requested": requested_warmup,
                "effective": requested_warmup,
            },
            "measured_iterations": {
                "requested": requested_iterations,
                "effective": effective_iterations,
                "scaled": scaled,
                "budget_ns": JFR_SHORT_KERNEL_BUDGET_NS,
            },
            "per_iteration_mean_ns": per_iter_ns,
            "estimated_warmup_wall_ns": estimated_warmup_ns,
            "estimated_measured_wall_ns": estimated_measured_ns,
            "jfr_delay_s": delay_used,
            "jfr_delay_fallback": fallback_used,
            "recording": str(recording),
            "recording_exists": recording_exists,
            "settings": str(settings),
            "profile": profile,
            "status": status,
        }
        try:
            (recording.parent / "jfr-meta.json").write_text(
                json.dumps(meta, indent=2) + "\n", encoding="utf-8"
            )
        except OSError:
            pass

    argv = _launch(delay_s)
    delay_used = delay_s

    def _attempt(run_argv: list[str]) -> tuple[
        dict | list | None, str | None, str | None
    ]:
        """Run one diagnostic JVM launch plus ``jfr print``.

        Returns ``(payload, jvm_error, exc_error)`` with exactly one
        entry set: a payload (possibly sample-free) on success, a plain
        ``jvm_error`` when the JVM exited non-zero or left no usable
        recording file, or a detailed ``exc_error`` when ``jfr print``
        failed or its output did not parse.
        """
        try:
            proc = _run_in_process_group(run_argv, timeout_s=600.0)
        except (OSError, subprocess.TimeoutExpired) as exc:
            return None, None, str(exc)
        if proc.returncode != 0 or not recording.is_file():
            return None, "jfr rerun failed", None
        try:
            if recording.stat().st_size == 0:
                return None, None, "empty recording.jfr"
        except OSError:
            return None, "jfr rerun failed", None
        try:
            dump = _run_in_process_group(
                ["jfr", "print", "--json", str(recording)],
                timeout_s=300.0,
            )
            if dump.returncode != 0:
                return (
                    None, None,
                    f"jfr print exited with {dump.returncode}",
                )
            return json.loads(dump.stdout.decode("utf-8")), None, None
        except (OSError, subprocess.TimeoutExpired, ValueError) as exc:
            return None, None, str(exc)

    payload, jvm_error, exc_error = _attempt(argv)
    # Safe fallback: when the initial run used a steady-state delay, ANY
    # failure to obtain non-empty execution samples (non-zero exit,
    # missing/0-byte recording, jfr print/parse failure, or zero samples)
    # is retried once without delay so a JVM that exits before the delay
    # elapses still yields a recording. The partial recording is removed
    # first so the undelayed rerun starts from a clean file.
    try:
        from jfr_hotlist import jfr_sample_attribution as _attrib
        _, _, _total = (
            _attrib(payload) if payload is not None else (None, None, 0)
        )
    except Exception:
        _total = 0
    if (
        delay_s is not None
        and delay_s > 0
        and (payload is None or (_total or 0) == 0)
    ):
        fallback_used = True
        delay_used = None
        try:
            recording.unlink()
        except OSError:
            pass
        argv = _launch(None)
        payload, jvm_error, exc_error = _attempt(argv)
    if payload is None:
        if exc_error is not None:
            _write_meta(argv, recording_exists=recording.is_file(),
                        status=f"jfr rerun failed: {exc_error}")
            try:
                hot_empty: list = []
                write_hot_lists(
                    recording.parent, hot_empty, total_samples=None,
                    jfr_json={"events": []},
                )
            except OSError:
                pass
            cell_summary["jfr_note"] = f"jfr rerun failed: {exc_error}"
        else:
            _write_meta(argv, recording_exists=recording.is_file(),
                        status="jfr rerun failed")
            cell_summary["jfr_note"] = "jfr rerun failed"
        return
    hot = parse_jfr_hot_methods(payload)
    total = sum(h.samples for h in hot) or None
    write_hot_lists(recording.parent, hot, total_samples=total, jfr_json=payload)
    _write_meta(argv, recording_exists=True,
                status=f"jfr hot list written ({len(hot)} methods)")
    cell_summary["jfr_note"] = f"jfr hot list written ({len(hot)} methods)"


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    try:
        out = require_out_dir(args.out)
    except ValueError as exc:
        print(f"run_native_vs_jvm_bench: {exc}", file=sys.stderr)
        return 2

    mode = MODE_ALIASES[args.mode]
    # Goal 0037 default flip, resolved once from the CLI tri-state so
    # every consumer below (boot-archive refresh, AOT cache, warm
    # startup, compile matrix, runtime builds, summary provenance)
    # uses the same route the cells actually compile through.
    use_exe_ghc = hs_exe_ghc_selected(args.use_exe_ghc)
    _selected_compilers = COMPILER_FOR_FLAG[args.compiler] if args.compile else []
    legacy_batch_selected = (not use_exe_ghc) and (
        not args.compile
        or "jvm-full-backend" in _selected_compilers
        or "jvm-java-batch" in _selected_compilers
    )
    production_hs = use_exe_ghc and not legacy_batch_selected
    try:
        jvm_extra_flags = parse_jvm_extra_flags(args.jvm_extra_flags)
        jvm_extra_flags = with_gc_flags(args.gc, jvm_extra_flags)
    except ValueError as exc:
        print(f"run_native_vs_jvm_bench: {exc}", file=sys.stderr)
        return 2
    # Compiler-relevant subset: forwarded to the warm batch driver JVM
    # (keyed into its cache) AND stamped into environment so re-eval can
    # prove the treatment arm really compiled under the claimed gate.
    effective_compiler_java_opts = extract_compiler_java_opts(
        jvm_extra_flags
    )
    reuse_native: dict[tuple[str, str, str, str], dict] | None = None
    reuse_meta: dict = {}
    if args.reuse_native_from is not None:
        try:
            reuse_native, reuse_meta = load_reuse_native(
                args.reuse_native_from
            )
        except ValueError as exc:
            print(f"{exc}", file=sys.stderr)
            return 2
    manifest = load_manifest()
    calibration = load_calibration(args.input_manifest)
    only = [c for c in args.only.split(",") if c] if args.only else []
    cells = select_cells(manifest, tier=args.tier, only=only)
    if not cells:
        print("run_native_vs_jvm_bench: no cells selected", file=sys.stderr)
        return 2
    if reuse_native is not None:
        try:
            _reuse_hashes = canonical_source_hashes()
        except Exception:  # noqa: BLE001 - unresolvable hashes fail closed
            _reuse_hashes = {}
        reuse_problems = reuse_native_problems(
            reuse_native, reuse_meta, cells, mode=mode, opt=args.opt,
            seed=args.seed,
            canonical_hashes=_reuse_hashes
            if isinstance(_reuse_hashes, dict) else {})
        if reuse_problems:
            for problem in reuse_problems:
                print(
                    f"run_native_vs_jvm_bench: --reuse-native-from "
                    f"{args.reuse_native_from}: {problem}",
                    file=sys.stderr,
                )
            return 2

    done: set[str] = set()
    if args.resume:
        done = load_resume(args.resume)

    jdk_version, plat, host = capture_environment(args.java)
    ensure_supervisor_binary(out)
    prune_default = PRUNE_FOR_ARTIFACT[args.artifact][0]

    # Legacy route only: guarantee boot-archive matches current
    # compiler+RTS jars before building the shared Leyden AOT cache or
    # compiling any JVM benchmark (fail-closed auto-refresh; <50ms no-op
    # when already fresh). The production exe:ghc route consumes the
    # stage1 binary + production boot jar directly (fresh Driver compile
    # per cell, SHA stamped in provenance), so the normal .hs runner
    # neither refreshes nor reads the legacy boot-archive at all.
    if not production_hs:
        _boot_state = ensure_fresh_boot_archive(
            build_root=FULL_BACKEND_BUILD_ROOT,
            source_repo=FULL_BACKEND_SOURCE_REPO,
            auto_refresh=True,
        )
        if _boot_state.get("status") == "refreshed":
            print(
                "run_native_vs_jvm_bench: auto-refreshed stale boot-archive "
                f"({_boot_state.get('boot_archive_compiler_rts_sha256')})",
                flush=True,
            )

    # Shared Leyden cache: build/reuse the content-hashed -XX:AOTCache
    # ONCE at suite start (Temurin cold-e2e forks map it on the appended
    # -cp prefix; every other shape falls back to plain -jar launches
    # with zero warnings). Cold-e2e reuses the RTS-only warm recording
    # (core-slim): program jars carry their own hs/* set, so archiving
    # the whole boot set only slows training and mapping.
    _aot_variant = "temurin" if args.jvm in ("temurin", "both") else "graalvm"
    _aot_profile = aot_training_profile_for_mode(mode)
    # AOT cache training/preparation is timed ONCE here, strictly outside
    # cell execution timings; per-cell forks never include it (Lane 105:
    # AOT is listed separately, not in perf).
    _aot_wall_start_s = time.time()
    _aot_train_start = time.monotonic()
    _aot_helper, _aot_shared, _aot_cache = suite_aot_state(
        java=args.java, variant=_aot_variant,
        extra_jvm_flags=jvm_extra_flags,
        # exe:ghc jars are standalone (RTS/boot/manifest packaged in)
        # and launch via plain ``java -jar``; the shared Leyden cache
        # is incompatible with that shape, so never train one for the
        # exe route (mirrors run_nofib).
        disabled=args.no_aot_cache or production_hs,
        training_profile=_aot_profile,
    )
    _aot_train_ms = (time.monotonic() - _aot_train_start) * 1000.0
    _aot_mode = aot_mode_label(_aot_cache, _aot_profile)
    suite_aot_block = build_suite_aot_block(
        _aot_cache, _aot_train_ms, _aot_wall_start_s, mode=_aot_mode,
    )
    suite_aot = (_aot_helper, _aot_shared, _aot_cache)
    if _aot_cache is not None:
        print(f"run_native_vs_jvm_bench: shared AOT cache {_aot_cache} "
              f"(shared {_aot_shared})", flush=True)
    else:
        print("run_native_vs_jvm_bench: shared AOT cache disabled/unavailable "
              "(plain -jar launches)", flush=True)

    deadline = time.monotonic() + args.budget_seconds
    raw_path = out / "samples.jsonl"
    samples_by_cell: dict[str, dict[str, list[dict]]] = {}
    cell_meta: dict[str, dict] = {}
    programs: dict[str, Path] = {}
    # INV-TEST-004: every JVM-side oracle evaluation that is not
    # byte-identical (stdout or exit), plus every cell side with no
    # compiled artifact to compare at all, increments this counter. The
    # top-level ``stdout_byte_identical`` claim is True only when the
    # counter stays at zero (never hardcoded True).
    oracle_mismatches = 0
    calibrated: dict[str, dict] = {}
    campaign_loads: list[float] = []
    # Per-fork BenchLauncher sidecar records keyed (cell_key, runtime):
    # (benchmark:variant:mode:opt, jvm_runtime) -> [record, ...].
    sidecar_records: dict[tuple[str, str], list[dict]] = {}
    ncpu = os.cpu_count()
    reuse_live_means: dict[str, float | None] = {}

    # W20-6: warm the persistent compiler JVMs before the timed region so
    # Tier-4/--compile campaigns reuse a hot ghcd daemon and batch driver
    # instead of cold-spawning per module. Best-effort: failures leave the
    # timed cells to report the real status.
    warm_persistent_compilers(
        out=out, repo_root=ROOT, stage1=args.stage1, java=args.java,
        want_ghcd=bool(args.compile) and "jvm-ghcd" in COMPILER_FOR_FLAG[args.compiler],
        compiler_java_opts=effective_compiler_java_opts,
        use_exe_ghc=use_exe_ghc,
    )
    with raw_path.open("a", encoding="utf-8") as raw:
        if args.compile:
            scopes = SCOPE_FOR_FLAG[args.compile_scope]
            for cell in cells:
                for compiler in COMPILER_FOR_FLAG[args.compiler]:
                    for scope in scopes:
                        if compiler != "jvm-stage2" and scope != "backend":
                            continue
                        for prune in PRUNE_FOR_ARTIFACT[args.artifact]:
                            rec = compile_cell(
                                cell, compiler=compiler, opt=args.opt,
                                out_dir=out, repo_root=ROOT,
                                native_ghc=args.native_ghc,
                                stage1=args.stage1,
                                stage2_jar=args.stage2_jar, java=args.java,
                                artifact=args.artifact, profile=args.profile,
                                timeout_s=DEFAULT_COMPILE_TIMEOUT_S,
                                scope=scope, prune=prune,
                                compiler_java_opts=(
                                    effective_compiler_java_opts
                                ),
                                use_exe_ghc=use_exe_ghc,
                            )
                            rec["type"] = "compile"
                            raw.write(json.dumps(rec) + "\n")
        completed_count = 0
        budget_exhausted = False
        for cell in cells:
            if time.monotonic() > deadline:
                print("run_native_vs_jvm_bench: campaign budget exhausted",
                      file=sys.stderr)
                budget_exhausted = True
                break
            seed_base = calibration["inputs"].get(cell["id"], {}).get(
                "seed_base", args.seed
            )
            input_sha = hashlib.sha256(
                json.dumps(cell["parameters"], sort_keys=True).encode()
            ).hexdigest()
            # Note [Tier-4 Cold-Only Single-Shot Cells]: bare Tier-4
            # programs execute cold-e2e even in warm campaigns; the
            # per-cell key, samples, and summary honestly carry cold-e2e.
            exec_mode = cell_execution_mode(cell, mode)
            ck = f"{cell['id']}:{cell['variant']}:{exec_mode}:{args.opt}"
            cell_meta[ck] = {
                "input_manifest_sha256": input_sha,
                "artifact_packaging": args.artifact,
                "compiler": None,
                "jdk_version": jdk_version,
                "platform": plat,
                "ncpu": os.cpu_count(),
            }
            samples_by_cell.setdefault(ck, {})
            runtimes = (
                ["native", "temurin"] if args.jvm == "temurin"
                else ["native", "graalvm"] if args.jvm == "graal"
                else ["native", "temurin", "graalvm"]
            )
            reference: dict[int, tuple[bytes, int | None]] = {}
            prepared: dict[str, dict] = {}
            for runtime in runtimes:
                key = cell_key(cell, runtime, exec_mode, args.opt)
                if key in done:
                    continue
                program, builder, compile_status, missing = (
                    ensure_runtime_program(
                        cell, runtime=runtime, out_dir=out, repo_root=ROOT,
                        native_ghc=args.native_ghc, stage1=args.stage1,
                        stage2_jar=args.stage2_jar, java=args.java,
                        opt=args.opt,
                        profile=args.profile, prune=prune_default,
                        compile_timeout_s=DEFAULT_COMPILE_TIMEOUT_S,
                        compiler_java_opts=effective_compiler_java_opts,
                        use_exe_ghc=use_exe_ghc,
                    )
                )
                if runtime == "native" and cell_meta[ck]["compiler"] is None:
                    cell_meta[ck]["compiler"] = builder
                if program is None:
                    # INV-TEST-004: no artifact on this side means this
                    # cell's outputs can never be proven byte-identical.
                    oracle_mismatches += 1
                    outcome_kind = (
                        compile_status
                        if compile_status in (
                            "missing-prerequisite", "compile-failed",
                            "compile-timeout",
                        )
                        else "missing-prerequisite"
                    )
                    record = new_sample(
                        benchmark=cell["id"], variant=cell["variant"],
                        mode=exec_mode, runtime=runtime, block=0, fork=0,
                        input_manifest_sha256=input_sha,
                        artifact_sha256="missing-prerequisite",
                        wall_ns=None, outcome_kind=outcome_kind,
                        oracle=check_oracle(b"", 0, b"", 1),
                        campaign=args.tier, cell_key=key,
                        opt_level=args.opt,
                        artifact_packaging=args.artifact, compiler=builder,
                        jdk_version=jdk_version, platform=plat,
                        argv=[builder], host=host, clock="CLOCK_MONOTONIC",
                    )
                    record["note"] = (
                        f"{outcome_kind} for {runtime}: {missing}"
                    )
                    raw.write(json.dumps(record) + "\n")
                    continue
                programs[key] = program
                if runtime != "native" and cell_meta[ck]["compiler"] in (
                    None, "native-ghc",
                ):
                    cell_meta[ck]["compiler"] = builder
                cal_key = f"{cell['id']}:{cell['variant']}"
                if args.calibrate and cal_key not in calibrated:
                    calibrated[cal_key] = calibrate_cell(
                        cell, runtime=runtime, program=program,
                        java=args.java, seed_base=seed_base,
                        timeout_s=DEFAULT_FORK_TIMEOUT_S,
                        profile=args.profile, out_dir=out,
                        jvm_extra_flags=jvm_extra_flags,
                        supervisor_dir=out,
                    )
                    write_calibration(out, calibrated)
                extra = cell_param_args(cell)
                if cell["id"] == "json-parse-render":
                    extra.append(f"--fixture={json_fixture_path()}")
                label = (
                    f"{cell['id']}-{cell['variant']}-{runtime}-{exec_mode}"
                )
                prepared[runtime] = {
                    "key": key,
                    "program": program,
                    "builder": builder,
                    "extra": extra,
                    "label": label,
                }
            available_runtimes = [r for r in runtimes if r in prepared]
            fork_samples_by_runtime: dict[str, list[dict]] = {
                runtime: [] for runtime in available_runtimes
            }
            if exec_mode == "warm-jit":
                for fork in range(args.forks):
                    order = fork_runtime_order(available_runtimes, fork)
                    collected: dict[str, tuple[list, dict, float | None]] = {}
                    for runtime in order:
                        prep = prepared[runtime]
                        fork_seed = 1 + (
                            (seed_base + 104729 * fork) % 2147483646
                        )
                        fork_label = f"{prep['label']}-fork{fork}"
                        sidecar_path = None
                        if (
                            args.collect_sidecar_metrics
                            and runtime != "native"
                        ):
                            sidecar_dir = out / "sidecar"
                            sidecar_dir.mkdir(
                                parents=True, exist_ok=True)
                            sidecar_path = (
                                sidecar_dir / f"{fork_label}.jsonl"
                            )
                        records, diagnostics = run_warm_cell(
                            cell, runtime=runtime,
                            program=prep["program"],
                            java=args.java, warmup=args.warmup,
                            iterations=args.iterations,
                            seed_base=fork_seed,
                            timeout_s=DEFAULT_FORK_TIMEOUT_S, out_dir=out,
                            cell_label=fork_label,
                            extra_args=prep["extra"],
                            profile=args.profile,
                            jvm_extra_flags=jvm_extra_flags,
                            aot=suite_aot,
                            bench_metrics_path=sidecar_path,
                            supervisor_dir=out,
                        )
                        load = host_loadavg_1m()
                        if load is not None:
                            campaign_loads.append(load)
                        collected[runtime] = (records, diagnostics, load)
                        if sidecar_path is not None:
                            sidecar_records.setdefault(
                                (ck, runtime), []).append(
                                parse_bench_metrics_sidecar(sidecar_path))
                    # Oracles run after every runtime in the fork has
                    # executed (native first), so odd forks — where a JVM
                    # runtime executes before native — pair byte-exactly.
                    for runtime in available_runtimes:
                        prep = prepared[runtime]
                        records, diagnostics, load = collected[runtime]
                        key = prep["key"]
                        program = prep["program"]
                        builder = prep["builder"]
                        if not diagnostics.get("metrics_ok"):
                            record = new_sample(
                                benchmark=cell["id"],
                                variant=cell["variant"],
                                mode=exec_mode, runtime=runtime,
                                block=fork, fork=fork,
                                input_manifest_sha256=input_sha,
                                artifact_sha256=sha256_file(program)
                                if program.is_file() else "unknown",
                                wall_ns=None,
                                outcome_kind="missing-diagnostic",
                                oracle=check_oracle(b"", 0, b"", 1),
                                campaign=args.tier, cell_key=key,
                                opt_level=args.opt,
                                artifact_packaging=args.artifact,
                                compiler=builder, jdk_version=jdk_version,
                                platform=plat, host=host,
                                clock="CLOCK_MONOTONIC",
                            )
                            record["note"] = (
                                "warm metrics invalid: "
                                + str(diagnostics.get("metrics_reason"))
                            )
                            record["loadavg_1m"] = load
                            raw.write(json.dumps(record) + "\n")
                            # Keep the fork index: later forks must not
                            # shift into this slot during pairing.
                            fork_samples_by_runtime[runtime].append(
                                {"fork": fork, "value": None,
                                 "censored": False, "eligible": False,
                                 "loadavg_1m": load}
                            )
                            if runtime != "native":
                                # INV-TEST-004: unverifiable JVM fork can
                                # never be claimed byte-identical.
                                oracle_mismatches += 1
                            continue
                        result_blob = "\n".join(
                            f"{r['seed']}={r['result']}" for r in records
                        ).encode()
                        if runtime == "native":
                            reference[fork] = (result_blob, 0)
                            oracle = check_oracle(
                                result_blob, 0, result_blob, 0
                            )
                        else:
                            native_blob = reference.get(fork, (b"", 1))[0]
                            oracle = check_oracle(
                                native_blob, 0, result_blob,
                                0 if native_blob == result_blob else 1,
                            )
                            # INV-TEST-004: genuine mismatch evidence.
                            if not (oracle.stdout_equal
                                    and oracle.exit_equal):
                                oracle_mismatches += 1
                        eligible = oracle.measurement_eligible
                        for i, rec in enumerate(records):
                            sample = new_sample(
                                benchmark=cell["id"],
                                variant=cell["variant"],
                                mode=exec_mode, runtime=runtime,
                                block=fork, fork=fork,
                                input_manifest_sha256=input_sha,
                                artifact_sha256=sha256_file(program),
                                wall_ns=rec["wall_ns"],
                                outcome_kind="exit", oracle=oracle,
                                campaign=args.tier, cell_key=key,
                                opt_level=args.opt,
                                artifact_packaging=args.artifact,
                                compiler=builder, jdk_version=jdk_version,
                                platform=plat, host=host,
                                clock="CLOCK_MONOTONIC",
                            )
                            sample["iteration"] = i
                            sample["seed"] = rec["seed"]
                            sample["loadavg_1m"] = load
                            sample["proc_user_cpu_ns"] = diagnostics.get(
                                "user_cpu_ns"
                            )
                            sample["proc_system_cpu_ns"] = diagnostics.get(
                                "system_cpu_ns"
                            )
                            raw.write(json.dumps(sample) + "\n")
                        try:
                            fork_stat = (
                                fork_statistic(
                                    [r["wall_ns"] for r in records]
                                )
                                if records and eligible else None
                            )
                        except ValueError:
                            fork_stat = None
                        fork_samples_by_runtime[runtime].append(
                            {"fork": fork, "value": fork_stat,
                             "censored": False,
                             "eligible": eligible and fork_stat is not None,
                             "loadavg_1m": load}
                        )
            else:
                # See Note [Cold-E2E Page-Cache & Geomean Consistency]:
                # one untimed priming run per binary/JAR equalizes the
                # OS page cache before the timed forks (output
                # discarded, never recorded or oracle-gated). No
                # sidecar path: priming must not pollute per-fork
                # BenchLauncher telemetry.
                for runtime in available_runtimes:
                    prep = prepared[runtime]
                    if runtime == "native":
                        prime_argv = [str(prep["program"])]
                    else:
                        prime_tmp = ensure_private_jvm_tmpdir(
                            out,
                            f"jvm-tmp-{cell['id']}-{cell['variant']}-"
                            "cold-prime",
                        )
                        prime_argv = jvm_runtime_argv(
                            args.java, prep["program"], args.profile,
                            tmpdir=prime_tmp,
                            jvm_extra_flags=jvm_extra_flags,
                            aot=suite_aot,
                        )
                    prime_cold_page_cache(
                        cell, base_argv=prime_argv,
                        seed_base=seed_base,
                        extra_args=prep["extra"],
                        timeout_s=DEFAULT_FORK_TIMEOUT_S,
                        supervisor_dir=out,
                    )
                for fork in range(args.forks):
                    order = fork_runtime_order(available_runtimes, fork)
                    collected_cold: dict[str, tuple[dict, float | None]] = {}
                    for runtime in order:
                        prep = prepared[runtime]
                        seed = 1 + (
                            (seed_base + 104729 * fork) % 2147483646
                        )
                        if runtime == "native":
                            base_argv = [str(prep["program"])]
                            cold_sidecar_path = None
                        else:
                            fork_tmp = ensure_private_jvm_tmpdir(
                                out,
                                f"jvm-tmp-{cell['id']}-{cell['variant']}-cold",
                            )
                            cold_sidecar_path = None
                            if args.collect_sidecar_metrics:
                                cold_sidecar_dir = out / "sidecar"
                                cold_sidecar_dir.mkdir(
                                    parents=True, exist_ok=True)
                                cold_sidecar_path = (
                                    cold_sidecar_dir
                                    / f"{cell['id']}-{cell['variant']}-"
                                    f"{runtime}-{exec_mode}-fork{fork}.jsonl"
                                )
                            base_argv = jvm_runtime_argv(
                                args.java, prep["program"], args.profile,
                                tmpdir=fork_tmp,
                                jvm_extra_flags=jvm_extra_flags,
                                aot=suite_aot,
                                bench_metrics_path=cold_sidecar_path,
                            )
                        sample_rec = run_cold_fork(
                            cell, runtime=runtime, base_argv=base_argv,
                            fork=fork, seed=seed,
                            extra_args=prep["extra"],
                            timeout_s=DEFAULT_FORK_TIMEOUT_S,
                            supervisor_dir=out,
                        )
                        load = host_loadavg_1m()
                        if load is not None:
                            campaign_loads.append(load)
                        collected_cold[runtime] = (sample_rec, load)
                        if cold_sidecar_path is not None:
                            sidecar_records.setdefault(
                                (ck, runtime), []).append(
                                parse_bench_metrics_sidecar(
                                    cold_sidecar_path))
                    # Oracles run after every runtime in the fork has
                    # executed (native first), so odd forks — where a JVM
                    # runtime executes before native — pair byte-exactly.
                    for runtime in available_runtimes:
                        prep = prepared[runtime]
                        sample_rec, load = collected_cold[runtime]
                        key = prep["key"]
                        program = prep["program"]
                        builder = prep["builder"]
                        seed = sample_rec["seed"]
                        if runtime == "native":
                            reference[seed] = (
                                sample_rec["stdout"],
                                sample_rec["exit_code"],
                            )
                            oracle = check_oracle(
                                sample_rec["stdout"],
                                sample_rec["exit_code"] or 0,
                                sample_rec["stdout"],
                                sample_rec["exit_code"] or 0,
                            )
                        else:
                            native_out = reference.get(seed)
                            if native_out is None:
                                oracle = check_oracle(b"", 0, b"", 1)
                            else:
                                oracle = check_oracle(
                                    native_out[0], native_out[1] or 0,
                                    sample_rec["stdout"],
                                    sample_rec["exit_code"] or 0,
                                )
                            # INV-TEST-004: genuine mismatch evidence.
                            if not (oracle.stdout_equal
                                    and oracle.exit_equal):
                                oracle_mismatches += 1
                        eligible = (
                            oracle.measurement_eligible
                            and not sample_rec["censored"]
                        )
                        record = new_sample(
                            benchmark=cell["id"], variant=cell["variant"],
                            mode=exec_mode, runtime=runtime, block=fork, fork=fork,
                            input_manifest_sha256=input_sha,
                            artifact_sha256=sha256_file(program),
                            wall_ns=sample_rec["wall_ns"],
                            outcome_kind=sample_rec["outcome"],
                            oracle=oracle, campaign=args.tier, cell_key=key,
                            opt_level=args.opt,
                            artifact_packaging=args.artifact,
                            compiler=builder, jdk_version=jdk_version,
                            platform=plat, host=host, clock="CLOCK_MONOTONIC",
                        )
                        record["user_cpu_ns"] = sample_rec["user_cpu_ns"]
                        record["system_cpu_ns"] = sample_rec["system_cpu_ns"]
                        record["peak_rss_bytes"] = sample_rec["peak_rss_bytes"]
                        record["loadavg_1m"] = load
                        if exec_mode == "phase-split":
                            record["phases"] = []
                        raw.write(json.dumps(record) + "\n")
                        if eligible:
                            fork_samples_by_runtime[runtime].append(
                                {"fork": fork,
                                 "value": float(sample_rec["wall_ns"]),
                                 "censored": False, "eligible": True,
                                 "loadavg_1m": load}
                            )
                        elif sample_rec["censored"]:
                            fork_samples_by_runtime[runtime].append(
                                {"fork": fork, "value": None,
                                 "censored": True, "eligible": False,
                                 "loadavg_1m": load}
                            )
                        else:
                            # Oracle mismatch without censoring: keep the
                            # fork index so later forks never shift slots.
                            fork_samples_by_runtime[runtime].append(
                                {"fork": fork, "value": None,
                                 "censored": False, "eligible": False,
                                 "loadavg_1m": load}
                            )
            for runtime in available_runtimes:
                series = samples_by_cell[ck].setdefault(runtime, [])
                series.extend(fork_samples_by_runtime[runtime])
            if reuse_native is not None and "native" in available_runtimes:
                # Shared native denominator: the freshly compiled native
                # binary above still ran every fork as the byte-exact
                # oracle reference (JVM eligibility is unchanged), but the
                # recorded native wall median/blocks supersede the live
                # native timings at summarize time so both A/B arms divide
                # by the EXACT same denominator.
                # Note [Tier-4 Cold-Only Single-Shot Cells]: look the
                # denominator up under the effective execution mode
                # (preflight above guarantees an entry: a live cold-e2e
                # recording, or the legacy warm zero-block accommodation
                # which the guard below still skips).
                recorded = reuse_record_for(
                    reuse_native, cell, exec_mode, mode, args.opt
                )
                if not recorded.get("unpaired_zero_blocks"):
                    live_vals = list(_eligible_fork_map(
                        samples_by_cell[ck].get("native", [])
                    ).values())
                    reuse_live_means[ck] = (
                        sum(live_vals) / len(live_vals)
                        if live_vals else None
                    )
                    if recorded.get("unpaired_degenerate"):
                        # Degenerate sub-tick cell (e.g. sentinel-t22671
                        # warm): replay a 0.0 fork alongside positive
                        # forks so summarize_cells still reports
                        # classification="unresolved", ratio=None instead
                        # of fabricating a positive ratio.
                        reuse_count = int(
                            recorded.get("native_blocks") or 0)
                        if reuse_count < 2:
                            reuse_count = 2
                        reuse_mean = _reuse_positive_finite(
                            recorded.get("native_mean_ns"))
                        if reuse_mean is not None and reuse_count > 1:
                            rest_value = (
                                reuse_mean * reuse_count
                                / (reuse_count - 1)
                            )
                        else:
                            rest_value = 0.0
                        samples_by_cell[ck]["native"] = [
                            {
                                "fork": fork,
                                "value": (
                                    0.0 if fork == 0 else rest_value
                                ),
                                "censored": False,
                                "eligible": True,
                                "loadavg_1m": None,
                                "native_reused": True,
                            }
                            for fork in range(reuse_count)
                        ]
                    else:
                        fork_values = recorded.get("native_fork_ns")
                        if (
                            not isinstance(fork_values, list)
                            or len(fork_values) < 2
                            or any(
                                _reuse_positive_finite(v) is None
                                for v in fork_values
                            )
                        ):
                            fork_values = None
                        geomean_value = _reuse_positive_finite(
                            recorded.get("native_geomean_ns"))
                        if fork_values is not None:
                            if len(fork_values) != args.forks:
                                # Fork-count mismatch: replay the
                                # geometric mean so GM(native) stays
                                # exact for the requested fork count.
                                if geomean_value is None:
                                    geomean_value = float(math.exp(sum(
                                        math.log(float(v))
                                        for v in fork_values
                                    ) / len(fork_values)))
                                replay_values = [
                                    geomean_value
                                    for _ in range(args.forks)
                                ]
                            else:
                                replay_values = [
                                    float(fork_values[fork % len(
                                        fork_values)])
                                    for fork in range(args.forks)
                                ]
                        else:
                            scalar = (
                                geomean_value
                                if geomean_value is not None
                                else float(
                                    recorded["native_mean_ns"])
                            )
                            replay_values = [
                                scalar for _ in range(args.forks)
                            ]
                        samples_by_cell[ck]["native"] = [
                            {
                                "fork": fork,
                                "value": replay_values[fork],
                                "censored": False,
                                "eligible": True,
                                "loadavg_1m": None,
                                "native_reused": True,
                            }
                            for fork in range(len(replay_values))
                        ]
            if args.calibrate:
                missing_key = f"{cell['id']}:{cell['variant']}"
                if missing_key not in calibrated:
                    calibrated[missing_key] = {
                        "benchmark": cell["id"],
                        "variant": cell["variant"],
                        "status": "skipped-no-program",
                    }
                    write_calibration(out, calibrated)
            completed_count += 1

    flat: dict[str, dict[str, list]] = {}
    for ck, series in samples_by_cell.items():
        # Keep full fork entries (with fork identity); summarize_cells
        # pairs by fork index and filters to eligible, uncensored forks.
        flat[ck] = {
            runtime: list(samples)
            for runtime, samples in series.items()
        }
    if args.jvm == "temurin":
        active_jvm: tuple[str, ...] = ("temurin",)
    elif args.jvm == "graal":
        active_jvm = ("graalvm",)
    else:
        active_jvm = ("temurin", "graalvm")
    provenance_stamp = git_provenance()
    provenance_stamp["seed"] = args.seed
    provenance_stamp["jvm_extra_flags"] = list(jvm_extra_flags)
    provenance_stamp["ghcjvm_sysprops"] = ghcjvm_sysprops(jvm_extra_flags)
    provenance_stamp["compiler_java_opts"] = list(
        effective_compiler_java_opts
    )
    provenance_stamp["native_ghc_flags"] = [f"-{args.opt}", "-rtsopts"]
    provenance_stamp["boot_archive_sha256"] = boot_archive_sha256()
    provenance_stamp["native_reused_from"] = (
        str(args.reuse_native_from)
        if args.reuse_native_from is not None
        else None
    )
    sidecar_by_cell: dict[tuple[str, str], dict] = {}
    if args.collect_sidecar_metrics:
        for sidecar_key, records in sidecar_records.items():
            if records:
                sidecar_by_cell[sidecar_key] = aggregate_sidecar_metrics(
                    records)
    # See Note [Budget-Truncated Campaigns]: the canary and the
    # provenance claim cover exactly the executed cells, never cells
    # the budget break skipped.
    executed_cells, skipped_cells = split_completed_cells(
        cells, completed_count
    )
    # INV-TEST-004: genuine campaign canary over the compiled artifacts
    # (never hardcoded: False when nothing compiled or a side fails).
    # same_argv is claimed only from the executed canary, which runs
    # both sides under identical seed/variant/extra argv (only the
    # launcher prefix differs) and passes only on byte agreement;
    # never synthesized from construction alone.
    try:
        canary_passed = run_bench_two_seed_canary(
            executed_cells, programs, mode=mode, opt=args.opt,
            java=args.java, profile=args.profile,
            jvm_extra_flags=jvm_extra_flags, aot=suite_aot, out=out,
            timeout_s=DEFAULT_FORK_TIMEOUT_S, seed_base=args.seed,
        )
    except Exception:  # noqa: BLE001 - canary never breaks a campaign
        canary_passed = False
    provenance_claim = build_bench_provenance(
        executed_cells, oracle_mismatches=oracle_mismatches,
        canary_passed=canary_passed, same_argv=bool(canary_passed),
    )
    try:
        _summary_boot_jar = required_production_boot_jar()
    except CompileRefused:
        _summary_boot_jar = None
    summary = {
        "schema": "ghcjvm-native-jvm-summary-v1",
        "materiality_threshold": 0.05,
        "mode": mode,
        "opt": args.opt,
        "tier": args.tier,
        "jvm_extra_flags": list(jvm_extra_flags),
        "environment": {
            "jdk_version": jdk_version,
            "platform": plat,
            "host": host,
            "provenance": {
                **full_backend_provenance(),
                **(
                    {"exe_ghc": exe_ghc_provenance(
                        production_boot_jar=_summary_boot_jar)}
                    if production_hs
                    else {}
                ),
            },
            "jvm_flags": effective_jvm_flags(
                args.java, args.profile, jvm_extra_flags=jvm_extra_flags
            ),
            "ncpu": ncpu,
            "max_loadavg_1m": (
                max(campaign_loads) if campaign_loads else None
            ),
            "mean_loadavg_1m": (
                sum(campaign_loads) / len(campaign_loads)
                if campaign_loads else None
            ),
            **provenance_stamp,
        },
        "cells": summarize_cells(flat, cell_meta, threshold=0.05,
                                 jfr_threshold=args.jfr_threshold,
                                 runtimes=active_jvm,
                                 sidecar_by_cell=sidecar_by_cell),
        # INV-TEST-004: top-level canonical-hs-pipeline claim consumed by
        # run_ab_reeval.check_warm_provenance (fail-closed without it).
        "provenance": provenance_claim,
        # See Note [Budget-Truncated Campaigns]: machine-readable
        # truncation record so ingest never mistakes a truncated
        # campaign for a complete one.
        "budget_exhausted": budget_exhausted,
        "completed_cells": completed_count,
        "selected_cells": len(cells),
        "skipped_cells": skipped_cells,
        # Lane 105: one-time AOT training/preparation telemetry, strictly
        # outside per-cell execution timings.
        "aot": suite_aot_block,
    }
    if reuse_native is not None:
        for cell_summary in summary["cells"]:
            key = (
                cell_summary.get("benchmark"),
                cell_summary.get("variant"),
                cell_summary.get("mode"),
                cell_summary.get("opt_level"),
            )
            if key not in reuse_native:
                continue
            ck = ":".join(str(part) for part in key)
            cell_summary["native_reused_from"] = str(
                args.reuse_native_from
            )
            cell_summary["native_live_mean_ns"] = reuse_live_means.get(ck)

    try:
        stop_full_backend_driver()
    except Exception:  # noqa: BLE001
        pass

    if args.compare:
        try:
            baseline = json.loads(args.compare.read_text(encoding="utf-8"))
        except (FileNotFoundError, json.JSONDecodeError) as exc:
            print(f"run_native_vs_jvm_bench: cannot read baseline: {exc}",
                  file=sys.stderr)
            return 2
        base_cells = {
            c.get("cell_key", ""): c for c in baseline.get("cells", [])
        }
        for cell_summary in summary["cells"]:
            base = base_cells.get(cell_summary.get("cell_key", ""))
            if base is None:
                cell_summary["classification"] = "unresolved"
                cell_summary["baseline_note"] = "no baseline cell"
                continue
            problems = check_baseline_compatible(cell_summary, base)
            if problems:
                cell_summary["classification"] = "unresolved"
                cell_summary["baseline_note"] = "; ".join(problems)
                continue
            candidate_ratio = cell_summary.get("ratio")
            baseline_ratio = base.get("ratio")
            if candidate_ratio is None or not baseline_ratio:
                cell_summary["classification"] = "unresolved"
                cell_summary["baseline_note"] = (
                    "missing ratio for candidate/baseline comparison"
                )
                continue
            relative = candidate_ratio / baseline_ratio
            cell_summary["baseline_ratio"] = baseline_ratio
            cell_summary["baseline_relative"] = relative
            if relative > 1 + 0.05:
                cell_summary["classification"] = "regression"
            elif relative < 1 - 0.05:
                cell_summary["classification"] = "improvement"
            else:
                cell_summary["classification"] = "inconclusive"

    if args.jfr:
        # Calibrated parameters live on the (possibly mutated) cell
        # objects; map them for exact diagnostic-workload fidelity.
        cell_by_slug = {
            (c["id"], c["variant"]): c for c in cells
        }
        for cell_summary in summary["cells"]:
            if not cell_summary.get("jfr_triggered"):
                continue
            program = programs.get(cell_summary["cell_key"])
            slug = (
                cell_summary["benchmark"], cell_summary["variant"]
            )
            timed_cell = cell_by_slug.get(slug, {"parameters": {}})
            timed_extra = cell_param_args(timed_cell)
            if timed_cell.get("id") == "json-parse-render":
                timed_extra.append(f"--fixture={json_fixture_path()}")
            timed_seed_base = calibration["inputs"].get(
                cell_summary["benchmark"], {}
            ).get("seed_base", args.seed)
            try:
                timed_seed = 1 + (
                    (int(timed_seed_base) + 104729 * 0) % 2147483646
                )
            except (TypeError, ValueError):
                timed_seed = None
            maybe_jfr_rerun(
                cell_summary=cell_summary, program=program,
                benchmark_argv=[
                    f"--variant={cell_summary['variant']}",
                    f"--warmup={args.warmup}",
                    f"--iterations={args.iterations}",
                ],
                java=args.java, out_dir=out,
                jfr_threshold=args.jfr_threshold,
                profile=args.profile,
                extra_args=timed_extra,
                seed=timed_seed,
                warmup_iterations=args.warmup,
                measured_iterations=args.iterations,
                jvm_extra_flags=jvm_extra_flags,
            )

    try:
        stop_full_backend_driver()
    except Exception:  # noqa: BLE001
        pass

    if args.perf:
        run_perf_diagnostics(
            summary, programs, java=args.java, profile=args.profile,
            mode=mode, opt=args.opt, out_dir=out,
            timeout_s=DEFAULT_FORK_TIMEOUT_S,
            jvm_extra_flags=jvm_extra_flags,
            supervisor_dir=out,
        )

    json_path = args.json or (out / "summary.json")
    json_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    print(
        f"wrote {raw_path} and {json_path} "
        f"({completed_count}/{len(cells)} cells completed)"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
