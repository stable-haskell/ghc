#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Periodic paired-ABBA re-evaluator for stale A/B experiments (PRD §8.2).

Reads ``docs/reports/perf-history.json``, lists ``ab_experiments[]``
entries whose watched CompilerEpoch components advanced past their
recorded ``compiler_epoch`` (``stale-needs-reeval``), and re-runs the
paired ``ABBA`` rig (``>= 5`` blocks, Temurin 25 + GraalVM 25 warm legs
plus the NoFib fast gate) from already-measured campaign JSON files.

A re-evaluation updates **only** ``ab_experiments[]`` and the entry's
``eval_history[]`` — the longitudinal ``snapshots[]`` array is never
touched (``M-07``; any drift aborts fail-closed before the ledger is
written) — and re-renders ``PERF-DASHBOARD.md`` + ``perf-dashboard.html``.

Every ingested campaign payload must carry an ``INV-TEST-004``
``canonical-hs-pipeline`` provenance claim with per-cell
``canonical_source_sha256`` plus identical argv, byte-identical stdout,
and a passing seeded canary; missing or mismatched provenance refuses
fail-closed with exit ``2`` and leaves the ledger untouched.

Wave 41 experiment toggles (PRD §§1–7; user-facing ``-f*`` label plus the
``-Dghcjvm.*`` kill-switch mirror on ``master``).

The ``-f*`` spellings are opt-in contract labels (PRD §8.2); no driver
switch parses them on ``master`` — the treatment arm is the ``-D``
system property passed to the compiler/runtime JVM (baseline omits it).
All seven arms are operable on ``master`` (each ``-D`` below names a
live property read); ``--flag`` claims naming any other ``ghcjvm.*``
property are refused fail-closed::

    iso-w41-01  -fstingy-selector-peek   -Dghcjvm.codegen.stingySelectorPeek=true
    iso-w41-02  -funboxed-scalar-thunks  -Dghcjvm.codegen.unboxedPrimThunk=true
    iso-w41-03  -fcondy-cross-module     -Dghcjvm.codegen.condyCrossModule=true
    iso-w41-04  -flazy-spill-window      -Dghcjvm.lazySpillWindow=true
    iso-w41-05  -fgrin-eval-devirt       -Dghcjvm.codegen.grinPointsToEvalDevirt=true
    iso-w41-06  -fdemand-producer-clone  -Dghcjvm.codegen.demandProducerCloning=true
    iso-w41-07  -foptimistic-eval-v2     -Dghcjvm.codegen.optimisticEvalV2=true
"""
from __future__ import annotations

import argparse
import copy
import hashlib
import json
import shlex
import sys
from pathlib import Path

try:
    from scripts import perf_dashboard as dash
except ImportError:
    import perf_dashboard as dash  # type: ignore[no-redef]

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_HISTORY = dash.DEFAULT_HISTORY
DEFAULT_MD_OUT = dash.DEFAULT_MD_OUT
DEFAULT_HTML_OUT = dash.DEFAULT_HTML_OUT

# Paired-ABBA rig floor (PRD §8.2): every paired warm cell must show at
# least this many JVM and native blocks on both arms.
MIN_ABBA_BLOCKS = 5

# Warm legs that must both be present for a full re-evaluation.
REQUIRED_WARM_RUNTIMES = ("temurin", "graalvm")

# Experiment id -> (user-facing -f* label, -Dghcjvm.* kill-switch or
# None when no operable runtime kill-switch exists on master). The -f*
# spellings are PRD §8.2 opt-in contract labels; the treatment arm is
# the -D property (baseline omits it). All seven arms are operable on
# master; None entries (with W41_NO_KILLSWITCH_REASON below) would mark
# an arm NOT OPERABLE. Verified against master:
#   w41-01  Codegen.STINGY_SELECTOR_PEEK_PROPERTY -> stingySelectorPeekEnabled()
#   w41-02  Codegen.UNBOXED_PRIM_THUNK_PROPERTY -> unboxedPrimThunk()
#   w41-03  Codegen.CONDY_CROSS_MODULE_PROPERTY -> condyCrossModuleEnabled()
#           (hotCondyInfoCon0 was never read anywhere on master)
#   w41-04  Dispatcher.LAZY_SPILL_WINDOW <- Boolean.getBoolean("ghcjvm.lazySpillWindow")
#           (ghcjvm.codegen.boundedLazySpillWindow was never read anywhere)
#   w41-05  GrinPointsToEvalDevirtPass.PROPERTY -> isEnabled()
#           (wired via JstgOpt)
#   w41-06  DemandProducerCloningPass.PROPERTY -> isEnabled()
#           (wired via JstgOpt)
#   w41-07  SpeculativeEvalBootstrap.OPTIMISTIC_EVAL_V2
#           <- Boolean.getBoolean("ghcjvm.codegen.optimisticEvalV2")
W41_TOGGLES: dict[str, tuple[str, str | None]] = {
    "iso-w41-01": (
        "-fstingy-selector-peek",
        "-Dghcjvm.codegen.stingySelectorPeek=true",
    ),
    "iso-w41-02": (
        "-funboxed-scalar-thunks",
        "-Dghcjvm.codegen.unboxedPrimThunk=true",
    ),
    "iso-w41-03": (
        "-fcondy-cross-module",
        "-Dghcjvm.codegen.condyCrossModule=true",
    ),
    "iso-w41-04": (
        "-flazy-spill-window",
        "-Dghcjvm.lazySpillWindow=true",
    ),
    "iso-w41-05": (
        "-fgrin-eval-devirt",
        "-Dghcjvm.codegen.grinPointsToEvalDevirt=true",
    ),
    "iso-w41-06": (
        "-fdemand-producer-clone",
        "-Dghcjvm.codegen.demandProducerCloning=true",
    ),
    "iso-w41-07": (
        "-foptimistic-eval-v2",
        "-Dghcjvm.codegen.optimisticEvalV2=true",
    ),
}

# Arms without an operable kill-switch: where the real gate lives, so a
# campaign is not mistaken for a measured treatment (baseline vs
# baseline). Empty on master: all seven Wave 41 arms landed their wiring
# slices (w41-02 Codegen.unboxedPrimThunk; w41-05/w41-06 JstgOpt pass
# gates; w41-07 SpeculativeEvalBootstrap optimisticEvalV2). Kept (empty)
# so toggle_gate()/validate_flag_against_toggle() keep their fail-closed
# shape for any future non-operable arm.
W41_NO_KILLSWITCH_REASON: dict[str, str] = {}

# Inner-timer marker: measurement-only, never a treatment arm. Always
# allowed in --flag; it keeps HotSpot -XX:AOTCache fully active (zero
# -javaagent) per 97f8dcfca.
INNER_TIMER_DPROP = "ghcjvm.innerTimer"


def toggle_gate(exp_id: str) -> tuple[str, str | None, str | None]:
    """Return ``(f_label, sysprop_or_None, reason_or_None)`` for *exp_id*.

    Raises :class:`ReevalRefused` for ids with no recorded Wave 41
    toggle (historical entries such as ``iso-06-tmc`` carry their own
    ``flag`` text and bypass this map).
    """
    try:
        label, sysprop = W41_TOGGLES[exp_id]
    except KeyError:
        raise ReevalRefused(
            f"no Wave 41 toggle recorded for {exp_id!r}"
        ) from None
    if sysprop is None:
        return label, None, W41_NO_KILLSWITCH_REASON.get(exp_id)
    return label, sysprop, None


# Note [B3 single flag tokenization]: ``validate_flag_against_toggle``
# used to walk the ``--flag`` string twice (once per ``-D`` token class
# below). Both helpers now share one ``_flag_tokens`` split so the flag
# text is scanned exactly once; outputs are byte-identical.
def _flag_tokens(flag: str) -> list[str]:
    """Split a ``--flag`` string on parens/whitespace (single pass)."""
    return flag.replace("(", " ").replace(")", " ").split()


def _flag_dprops(flag: str) -> list[str]:
    """Extract ``-D<name>`` property names claimed by a ``--flag`` string."""
    props: list[str] = []
    for token in _flag_tokens(flag):
        if token.startswith("-D"):
            props.append(token[2:].split("=", 1)[0])
    return props


def validate_flag_against_toggle(
    exp_id: str, flag: str, experiment_environment: dict | None = None
) -> None:
    """Fail closed when ``--flag`` claims a treatment that cannot exist.

    A ``-Dghcjvm.*`` treatment claim for a Wave 41 arm with no operable
    kill-switch (or naming a property other than the recorded toggle)
    would record baseline-vs-baseline as a measured treatment, so it is
    refused with exit 2. Historical non-Wave-41 entries bypass this map.

    When ``experiment_environment`` (an experiment campaign JSON's
    ``environment`` dict) is given, a ``-Dghcjvm.codegen.*`` /
    ``-Dghcjvm.loader.*`` / ``-Dghcjvm.opt.*`` claim must ALSO be
    present verbatim in the merged ``compiler_java_opts`` evidence, or
    the run is refused: the treatment JVM must have compiled under the
    claimed gate, never baseline bytecode measured as a treatment.
    """
    if exp_id not in W41_TOGGLES:
        return
    _label, sysprop, _reason = toggle_gate(exp_id)
    wanted = sysprop[2:].split("=", 1)[0] if sysprop is not None else None
    for prop in _flag_dprops(flag):
        if prop == INNER_TIMER_DPROP or not prop.startswith("ghcjvm."):
            continue
        if wanted is None or prop != wanted:
            raise ReevalRefused(
                f"refusing --flag for {exp_id!r}: -D{prop} is not the "
                f"recorded treatment gate"
                + (f" (-D{wanted})" if wanted is not None
                   else " (this arm has no operable kill-switch on master; "
                   "see W41_NO_KILLSWITCH_REASON)")
            )
    if experiment_environment is not None:
        validate_experiment_compiler_opts(
            flag, experiment_environment, exp_id=exp_id
        )


#: Treatment-gate property prefixes that MUST have compiled the
#: experiment arm. A ``--flag`` claiming one of these without matching
#: ``environment.compiler_java_opts`` evidence is baseline-vs-baseline.
COMPILER_GATE_DPROP_PREFIXES = (
    "ghcjvm.codegen.", "ghcjvm.loader.", "ghcjvm.opt.",
)


def _flag_compiler_tokens(flag: str) -> list[str]:
    """Full ``-D<prop>=<value>`` tokens in ``--flag`` claiming a compiler gate."""
    toks: list[str] = []
    for token in _flag_tokens(flag):
        if not token.startswith("-D"):
            continue
        if token[2:].split("=", 1)[0].startswith(
            COMPILER_GATE_DPROP_PREFIXES
        ):
            toks.append(token)
    return toks


def experiment_compiler_java_opts(environment: dict | None) -> list[str]:
    """Merged compiler-opts evidence from an experiment ``environment`` dict.

    Merges ``environment["compiler_java_opts"]`` (stamped by
    ``run_native_vs_jvm_bench.py`` / ``run_nofib.py``) with any
    ``GHC_JVM_COMPILER_JAVA_OPTS`` provenance string present on the
    environment (or its nested ``provenance`` dict), deduplicated in
    order. Missing/empty evidence yields ``[]`` (fail-closed downstream).
    """
    merged: list[str] = []
    if not isinstance(environment, dict):
        return merged
    raw = environment.get("compiler_java_opts")
    if isinstance(raw, list):
        merged.extend(t for t in raw if isinstance(t, str))
    sources: list[object] = [
        environment.get("GHC_JVM_COMPILER_JAVA_OPTS"),
        environment.get("ghc_jvm_compiler_java_opts"),
    ]
    provenance = environment.get("provenance")
    if isinstance(provenance, dict):
        sources.extend((
            provenance.get("GHC_JVM_COMPILER_JAVA_OPTS"),
            provenance.get("ghc_jvm_compiler_java_opts"),
        ))
    for source in sources:
        if not isinstance(source, str) or not source.strip():
            continue
        try:
            tokens = shlex.split(source)
        except ValueError:
            continue
        merged.extend(tokens)
    # Note [B3 order-preserving dedup set]: ``tok not in out`` scanned
    # the growing output list per token (O(N^2) on long provenance
    # strings). The ``seen`` set makes membership O(1) while ``out``
    # keeps first-occurrence order byte-identical.
    out: list[str] = []
    seen: set[str] = set()
    for tok in merged:
        if tok not in seen:
            seen.add(tok)
            out.append(tok)
    return out


def validate_experiment_compiler_opts(
    flag: str, environment: dict | None, *, exp_id: str | None = None
) -> None:
    """Fail closed when the experiment arm lacks the claimed gate evidence.

    Every ``-Dghcjvm.codegen.*`` / ``-Dghcjvm.loader.*`` /
    ``-Dghcjvm.opt.*`` token in ``flag`` must appear verbatim in
    :func:`experiment_compiler_java_opts`; otherwise the campaign
    compiled baseline bytecode and the A/B run is refused with
    :class:`ReevalRefused` (exit 2). Measurement-only markers such as
    ``-Dghcjvm.innerTimer`` never claim a gate and are ignored.
    """
    wanted = _flag_compiler_tokens(flag)
    if not wanted:
        return
    # Note [B3 evidence membership set]: ``tok not in have`` scanned the
    # evidence list per claimed gate (O(gates x evidence)). One set
    # build makes each lookup O(1) with identical refusal text.
    have = set(experiment_compiler_java_opts(environment))
    missing = [tok for tok in wanted if tok not in have]
    if missing:
        whose = f" for {exp_id!r}" if exp_id is not None else ""
        raise ReevalRefused(
            f"refusing --flag{whose}: experiment environment lacks "
            f"compiler_java_opts evidence for {', '.join(missing)} "
            f"(baseline-vs-baseline A/B runs cannot be ingested)"
        )


def validate_experiment_campaign_env(
    exp_id: str, flag: str, exp_paths: list[Path | None]
) -> None:
    """Fail closed unless every present experiment arm proves the gate.

    Loads each present experiment campaign JSON and runs
    :func:`validate_experiment_compiler_opts` against its
    ``environment`` dict. Unreadable files and missing/empty evidence
    refuse fail-closed.
    """
    if not _flag_compiler_tokens(flag):
        return
    seen = False
    for exp in exp_paths:
        if exp is None:
            continue
        seen = True
        try:
            payload = json.loads(exp.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise ReevalRefused(
                f"cannot read experiment campaign JSON {exp}: {exc}"
            ) from exc
        environment = (
            payload.get("environment") if isinstance(payload, dict) else None
        )
        validate_experiment_compiler_opts(
            flag, environment, exp_id=exp_id,
        )
    if not seen:
        raise ReevalRefused(
            f"refusing --flag for {exp_id!r}: no experiment campaign "
            f"path to verify compiler_java_opts evidence against"
        )


class ReevalRefused(ValueError):
    """Fail-closed refusal: the ledger is left untouched."""


def _snapshots_fingerprint(history: dict) -> str:
    """Canonical fingerprint of the longitudinal ``snapshots[]`` array."""
    return hashlib.sha256(
        json.dumps(
            history.get("snapshots", []), sort_keys=True, default=str
        ).encode("utf-8")
    ).hexdigest()


def assert_no_snapshot_mutation(fingerprint_before: str, history: dict) -> None:
    """Fail closed when ``snapshots[]`` drifted during re-evaluation."""
    if _snapshots_fingerprint(history) != fingerprint_before:
        raise ReevalRefused(
            "INV-TEST-001/M-07: refusing to write: snapshots[] mutated "
            "during A/B re-evaluation (ab_experiments[] may only update "
            "ab_experiments[] and eval_history[])"
        )


def _warm_rows_by_cell(cells: list[dict], runtime: str) -> dict[str, list[dict]]:
    """Warm-kind raw campaign rows for *runtime*, keyed by cell id."""
    out: dict[str, list[dict]] = {}
    for entry in cells or []:
        if not isinstance(entry, dict) or entry.get("runtime") != runtime:
            continue
        parts = dash._bench_cell_parts(entry)
        if parts is None:
            continue
        cell_id, kind = parts
        if kind != "warm":
            continue
        out.setdefault(cell_id, []).append(entry)
    return out


def _row_blocks(entry: dict, prefix: str) -> int:
    """Block count for the ``jvm`` / ``native`` side of a campaign row."""
    for key in (f"{prefix}_blocks", "blocks"):
        try:
            value = int(entry.get(key, 0) or 0)
        except (TypeError, ValueError):
            continue
        if value > 0:
            return value
    return 0


def check_abba_blocks(
    base_cells: list[dict],
    exp_cells: list[dict],
    runtime: str,
    paired_ids: list[str],
) -> None:
    """Enforce the ``>= 5`` paired-ABBA block floor (fail-closed)."""
    base_rows = _warm_rows_by_cell(base_cells, runtime)
    exp_rows = _warm_rows_by_cell(exp_cells, runtime)
    short: list[str] = []
    for cell_id in paired_ids:
        for side, rows in (("base", base_rows), ("exp", exp_rows)):
            entries = rows.get(cell_id, [])
            jvm = sum(_row_blocks(e, "jvm") for e in entries)
            native = sum(_row_blocks(e, "native") for e in entries)
            if jvm < MIN_ABBA_BLOCKS or native < MIN_ABBA_BLOCKS:
                short.append(f"{cell_id} {side} (jvm={jvm}, native={native})")
    if short:
        raise ReevalRefused(
            f"paired ABBA block floor not met on {runtime}: "
            f"{len(short)} paired cell(s) below {MIN_ABBA_BLOCKS} blocks: "
            + "; ".join(short[:8])
        )


def _provenance_claim(payload: dict, path: Path) -> dict:
    claim = dash.extract_ingest_provenance(payload)
    if not claim:
        raise ReevalRefused(
            f"INV-TEST-004: missing provenance in {path}: re-evaluation "
            "requires a canonical-hs-pipeline claim with per-cell "
            "canonical_source_sha256, same_argv, stdout_byte_identical, "
            "and seeded_canary_passed"
        )
    return claim


def check_warm_provenance(
    base_path: Path, exp_path: Path, runtime: str
) -> dict[str, str]:
    """Validate warm-leg provenance; return ``{cell_id: sha256}`` claims."""
    try:
        base_payload = json.loads(base_path.read_text(encoding="utf-8"))
        exp_payload = json.loads(exp_path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise ReevalRefused(f"cannot read warm campaign JSON: {exc}") from exc
    base_cells = dash.load_bench_cells(base_path)
    exp_cells = dash.load_bench_cells(exp_path)
    base_map = dash.bench_cells_to_map(base_cells, runtime=runtime)
    exp_map = dash.bench_cells_to_map(exp_cells, runtime=runtime)
    paired = sorted(set(base_map) & set(exp_map))
    if not paired:
        raise ReevalRefused(
            f"no paired warm cells for {runtime}: "
            f"{base_path.name} vs {exp_path.name}"
        )
    claims: dict[str, str] = {}
    for path, payload in ((base_path, base_payload), (exp_path, exp_payload)):
        claim = _provenance_claim(payload, path)
        ok, reason = dash.verify_nonjvm_provenance(claim, paired)
        if not ok:
            raise ReevalRefused(f"{path.name}: {reason}")
        digest = claim.get("canonical_source_sha256")
        if not isinstance(digest, dict) or not digest:
            raise ReevalRefused(
                f"INV-TEST-004: {path.name}: re-evaluation requires "
                "per-cell canonical_source_sha256 (dict form) for the "
                "suite-manifest rollup; manifest pins are not paired "
                "per-cell evidence"
            )
        for cell_id in paired:
            family = str(cell_id).split(":")[0]
            sha = digest.get(str(cell_id), digest.get(family))
            if not isinstance(sha, str) or not dash._SHA256_HEX_RE.match(sha):
                raise ReevalRefused(
                    f"INV-TEST-004: {path.name}: no canonical_source_sha256 "
                    f"for paired cell {cell_id!r}"
                )
            if cell_id in claims and claims[cell_id] != sha:
                raise ReevalRefused(
                    f"INV-TEST-004: {path.name}: canonical_source_sha256 "
                    f"for {cell_id!r} disagrees between arms: same-source "
                    ".hs (SHA-256) is required on both sides"
                )
            claims[cell_id] = sha
    check_abba_blocks(base_cells, exp_cells, runtime, paired)
    return claims


def check_nofib_provenance(
    base_path: Path, exp_path: Path
) -> dict[str, str]:
    """Validate NoFib-leg provenance; return ``{benchmark: sha256}`` claims."""
    try:
        base_payload = dash.load_nofib_json(base_path)
        exp_payload = dash.load_nofib_json(exp_path)
    except (OSError, ValueError) as exc:
        raise ReevalRefused(f"cannot read nofib JSON: {exc}") from exc
    base_ok = dash._nofib_ok_records(base_payload)
    exp_ok = dash._nofib_ok_records(exp_payload)
    paired = sorted(set(base_ok) & set(exp_ok))
    if not paired:
        raise ReevalRefused(
            f"no paired byte-identical nofib benchmarks: "
            f"{base_path.name} vs {exp_path.name}"
        )
    claims: dict[str, str] = {}
    for path, payload in ((base_path, base_payload), (exp_path, exp_payload)):
        claim = _provenance_claim(payload, path)
        ok, reason = dash.verify_nofib_provenance(claim)
        if not ok:
            raise ReevalRefused(f"{path.name}: {reason}")
        digest = claim.get("canonical_source_sha256")
        if not isinstance(digest, dict) or not digest:
            raise ReevalRefused(
                f"INV-TEST-004: {path.name}: re-evaluation requires "
                "per-benchmark canonical_source_sha256 (dict form)"
            )
        for name in paired:
            sha = digest.get(name)
            if not isinstance(sha, str) or not dash._SHA256_HEX_RE.match(sha):
                raise ReevalRefused(
                    f"INV-TEST-004: {path.name}: no canonical_source_sha256 "
                    f"for paired benchmark {name!r}"
                )
            if name in claims and claims[name] != sha:
                raise ReevalRefused(
                    f"INV-TEST-004: {path.name}: canonical_source_sha256 "
                    f"for {name!r} disagrees between arms"
                )
            claims[name] = sha
    return claims


def suite_manifest_rollup(per_cell_claims: dict[str, str]) -> str:
    """PRD M-09 rollup: SHA-256 over sorted ``cell:sha`` lines."""
    lines = [f"{cell}:{per_cell_claims[cell]}" for cell in sorted(per_cell_claims)]
    return hashlib.sha256(("\n".join(lines) + "\n").encode("utf-8")).hexdigest()


def build_eval_record(
    verdict: str,
    eval_commit: str,
    compiler_epoch: dict[str, str],
    rollup: str,
    legs: dict[str, int],
    notes: str,
) -> dict:
    return {
        "timestamp": dash.utc_now_iso(),
        "commit": eval_commit,
        "verdict": verdict,
        "compiler_epoch": dict(compiler_epoch),
        "suite_manifest_sha256": rollup,
        "paired_cells": dict(legs),
        "notes": notes,
    }


def reevaluate_entry(
    history: dict,
    exp_id: str,
    *,
    metrics: dict,
    per_cell_claims: dict[str, str],
    verdict: str,
    eval_commit: str,
    notes: str,
    flag: str | None = None,
) -> dict:
    """Refresh one ``ab_experiments[]`` entry in place (M-07 safe).

    Returns the updated entry. Raises :class:`ReevalRefused` on any
    verdict/provenance violation. Never touches ``snapshots[]``.
    """
    if verdict not in dash.AB_VERDICTS:
        raise ReevalRefused(
            f"unsupported verdict {verdict!r} "
            f"(expected one of {', '.join(dash.AB_VERDICTS)})"
        )
    entry = next(
        (
            e
            for e in history.get("ab_experiments", [])
            if isinstance(e, dict) and e.get("id") == exp_id
        ),
        None,
    )
    if entry is None:
        raise ReevalRefused(f"unknown ab_experiment {exp_id!r}")
    crashed: list[str] = []
    for metric in metrics.values():
        if isinstance(metric, dict):
            crashed.extend(metric.get("crashed_or_dropped_cells") or [])
            if metric.get("has_crashes"):
                crashed.append("<metric has_crashes>")
    if verdict == "promote" and crashed:
        raise ReevalRefused(
            f"refusing --verdict promote for {exp_id!r}: "
            f"crashed/dropped cell(s) present ({', '.join(sorted(set(crashed)))})"
        )
    current_epoch = dash.compute_compiler_epoch()
    rollup = suite_manifest_rollup(per_cell_claims)
    legs = {
        key: int(metric.get("paired", 0))
        for key, metric in metrics.items()
        if isinstance(metric, dict)
    }
    prior = (
        entry.get("eval_history")
        if isinstance(entry.get("eval_history"), list)
        else []
    )
    migrated = list(prior)
    if not migrated:
        seed: dict = {
            "timestamp": entry.get("timestamp"),
            "commit": entry.get("commit"),
            "verdict": entry.get("verdict"),
            "compiler_epoch": entry.get("compiler_epoch"),
            "suite_manifest_sha256": entry.get("suite_manifest_sha256"),
            "migrated_prior_measurement": True,
        }
        for key in ("temurin_warm", "graal_warm",
                    "temurin_nofib", "graal_nofib"):
            if isinstance(entry.get(key), dict):
                seed[key] = copy.deepcopy(entry[key])
        migrated.append(seed)
    migrated.append(
        build_eval_record(
            verdict, eval_commit, current_epoch, rollup, legs, notes
        )
    )
    entry.update(metrics)
    entry["verdict"] = verdict
    entry["timestamp"] = dash.utc_now_iso()
    entry["commit"] = eval_commit
    entry["last_eval_commit"] = eval_commit
    entry["compiler_epoch"] = current_epoch
    entry["staleness_state"] = dash.STALENESS_FRESH
    entry["suite_manifest_sha256"] = rollup
    entry["eval_history"] = migrated
    if flag is not None:
        entry["flag"] = flag
    elif exp_id in W41_TOGGLES and "flag" not in entry:
        _label, sysprop, _reason = toggle_gate(exp_id)
        if sysprop is not None:
            entry["flag"] = f"{sysprop} ({_label})"
        # Arms with no operable kill-switch keep whatever flag text the
        # entry already carries (or none): writing a fabricated -D
        # string would fake a treatment that cannot exist on master.
    if notes:
        entry["notes"] = notes
    dash.upsert_ab_experiment(history, entry)
    if dash.ab_staleness_state(entry, current_epoch) != dash.STALENESS_FRESH:
        raise ReevalRefused(
            f"internal error: {exp_id!r} still stale after re-evaluation"
        )
    return entry


def find_experiment(history: dict, exp_id: str) -> dict | None:
    for entry in history.get("ab_experiments", []) or []:
        if isinstance(entry, dict) and entry.get("id") == exp_id:
            return entry
    return None


def describe_plan(exp_id: str, entry: dict | None) -> list[str]:
    lines = [f"re-evaluation plan for {exp_id}:"]
    if entry is None:
        lines.append("  entry: MISSING (register it as pending first)")
        return lines
    lines.append(
        f"  verdict {entry.get('verdict')} -> (operator --verdict); "
        f"last_eval_commit {entry.get('last_eval_commit')}; "
        f"staleness {entry.get('staleness_state')}"
    )
    if exp_id in W41_TOGGLES:
        label, sysprop, reason = toggle_gate(exp_id)
        if sysprop is not None:
            lines.append(f"  toggles: {label} / {sysprop}")
        else:
            lines.append(f"  toggles: {label} / NOT OPERABLE: {reason}")
    elif entry.get("flag"):
        lines.append(f"  toggle: {entry.get('flag')}")
    triggers = entry.get("reeval_triggers") or []
    lines.append(f"  triggers: {', '.join(triggers) if triggers else '(none)'}")
    lines.append(
        "  rig: paired ABBA >= 5 blocks, Temurin 25 + GraalVM 25 warm, "
        "NoFib fast gate; INV-TEST-004 per-cell canonical_source_sha256 "
        "+ seeded canary on every leg"
    )
    return lines


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Periodic paired-ABBA re-evaluator for stale A/B "
        "experiments (PRD §8.2). Updates only ab_experiments[] / "
        "eval_history[]; snapshots[] are never touched."
    )
    parser.add_argument("--history", type=Path, default=DEFAULT_HISTORY)
    parser.add_argument("--md-out", type=Path, default=DEFAULT_MD_OUT)
    parser.add_argument("--html-out", type=Path, default=DEFAULT_HTML_OUT)
    parser.add_argument(
        "--list-stale",
        action="store_true",
        help="list stale-needs-reeval entries and exit 0 (read-only)",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="validate the rig + provenance and print the plan without "
        "writing the ledger",
    )
    parser.add_argument("--reeval-ab", default=None, metavar="ID")
    parser.add_argument("--verdict", default=None,
                        choices=list(dash.AB_VERDICTS))
    parser.add_argument("--flag", default=None)
    parser.add_argument("--eval-commit", default=None)
    parser.add_argument("--notes", default=None)
    parser.add_argument("--base-temurin-warm", type=Path, default=None)
    parser.add_argument("--exp-temurin-warm", type=Path, default=None)
    parser.add_argument("--base-graal-warm", type=Path, default=None)
    parser.add_argument("--exp-graal-warm", type=Path, default=None)
    parser.add_argument("--base-temurin-nofib", type=Path, default=None)
    parser.add_argument("--exp-temurin-nofib", type=Path, default=None)
    parser.add_argument("--base-graal-nofib", type=Path, default=None)
    parser.add_argument("--exp-graal-nofib", type=Path, default=None)
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    history = dash.load_history(args.history)

    if args.list_stale:
        current = dash.compute_compiler_epoch()
        stale = dash.stale_ab_experiments(history, current)
        if not stale:
            print("run_ab_reeval: 0 stale A/B entries")
        for item in stale:
            print(
                f"run_ab_reeval: stale-needs-reeval {item.get('id')} "
                f"(verdict {item.get('verdict')}; triggers: "
                f"{', '.join(item.get('reeval_triggers') or [])})"
            )
        return 0

    if args.reeval_ab is None:
        build_parser().print_help()
        return 2
    exp_id = args.reeval_ab
    entry = find_experiment(history, exp_id)
    for line in describe_plan(exp_id, entry):
        print(f"run_ab_reeval: {line}")
    if entry is None:
        print(
            f"run_ab_reeval: refusing: unknown ab_experiment {exp_id!r}",
            file=sys.stderr,
        )
        return 2
    if args.verdict is None and not args.dry_run:
        print(
            "run_ab_reeval: refusing: --verdict is required "
            "(promote | opt-in | reject | pending)",
            file=sys.stderr,
        )
        return 2
    pairs = [
        ("temurin_warm", args.base_temurin_warm, args.exp_temurin_warm,
         "temurin", True),
        ("graal_warm", args.base_graal_warm, args.exp_graal_warm,
         "graalvm", True),
        ("temurin_nofib", args.base_temurin_nofib, args.exp_temurin_nofib,
         None, False),
        ("graal_nofib", args.base_graal_nofib, args.exp_graal_nofib,
         None, False),
    ]
    try:
        if args.flag is not None:
            validate_flag_against_toggle(exp_id, args.flag)
            # Baseline-vs-baseline guard: every present experiment arm
            # must carry compiler_java_opts evidence for the claimed
            # codegen/loader/opt gate (refuses with exit 2 otherwise).
            validate_experiment_campaign_env(
                exp_id, args.flag,
                [args.exp_temurin_warm, args.exp_graal_warm,
                 args.exp_temurin_nofib, args.exp_graal_nofib],
            )
        for key, base, exp, _runtime, _warm in pairs:
            if (base is None) != (exp is None):
                raise ReevalRefused(
                    f"{key}: requires both base and experiment paths"
                )
        for runtime in REQUIRED_WARM_RUNTIMES:
            key = "temurin_warm" if runtime == "temurin" else "graal_warm"
            base = (args.base_temurin_warm if runtime == "temurin"
                    else args.base_graal_warm)
            exp = (args.exp_temurin_warm if runtime == "temurin"
                   else args.exp_graal_warm)
            if base is None or exp is None:
                raise ReevalRefused(
                    f"full re-evaluation requires both warm legs "
                    f"(Temurin 25 + GraalVM 25); missing {key}"
                )
        metrics: dict = {}
        per_cell_claims: dict[str, str] = {}
        for key, base, exp, runtime, _warm in pairs:
            if base is None or exp is None:
                continue
            if runtime is not None:
                claims = check_warm_provenance(base, exp, runtime)
                metric = dash.ab_compute_warm_metric(
                    base, exp, runtime,
                    shared_native=_shared_native_hint(base, exp),
                )
            else:
                claims = check_nofib_provenance(base, exp)
                metric = dash.ab_compute_nofib_metric(base, exp)
            for cell, sha in claims.items():
                if cell in per_cell_claims and per_cell_claims[cell] != sha:
                    raise ReevalRefused(
                        f"canonical_source_sha256 for {cell!r} disagrees "
                        "across legs"
                    )
                per_cell_claims[cell] = sha
            metrics[key] = metric
        verdict = args.verdict or str(entry.get("verdict", "pending"))
        eval_commit = args.eval_commit or dash._current_commit_short()
        notes = (
            args.notes if args.notes is not None else str(entry.get("notes", ""))
        )
        if args.dry_run:
            rollup = suite_manifest_rollup(per_cell_claims)
            print(f"run_ab_reeval: dry-run OK for {exp_id}")
            print(f"run_ab_reeval: verdict -> {verdict}")
            print(f"run_ab_reeval: suite_manifest_sha256 -> {rollup}")
            for key, metric in metrics.items():
                print(
                    f"run_ab_reeval: {key}: paired={metric.get('paired')} "
                    f"pct={metric.get('pct_change')}"
                )
            print("run_ab_reeval: dry-run: ledger untouched")
            return 0
        snapshots_before = _snapshots_fingerprint(history)
        reevaluate_entry(
            history,
            exp_id,
            metrics=metrics,
            per_cell_claims=per_cell_claims,
            verdict=verdict,
            eval_commit=eval_commit,
            notes=notes,
            flag=args.flag,
        )
        assert_no_snapshot_mutation(snapshots_before, history)
        dash.save_history(args.history, history)
        refreshed = dash.load_history(args.history)
        args.md_out.parent.mkdir(parents=True, exist_ok=True)
        args.md_out.write_text(dash.render_markdown(refreshed),
                               encoding="utf-8")
        args.html_out.parent.mkdir(parents=True, exist_ok=True)
        args.html_out.write_text(dash.render_html(refreshed),
                                 encoding="utf-8")
        print(f"run_ab_reeval: re-evaluated {exp_id} -> {verdict}")
        print(f"run_ab_reeval: wrote {args.md_out} and {args.html_out}")
        return 0
    except ReevalRefused as exc:
        print(f"run_ab_reeval: refusing: {exc}", file=sys.stderr)
        return 2


def _shared_native_hint(base: Path, exp: Path) -> bool | None:
    """Shared-native auto-detect stays inside the metric (None = auto)."""
    return None


if __name__ == "__main__":
    raise SystemExit(main())
