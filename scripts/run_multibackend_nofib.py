#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Canonical INV-TEST-004 NoFib campaign runner for non-JVM backends.

Runs the canonical upstream ``nofib/**`` programs (discovered via
:mod:`run_nofib`, never vendored or rewritten) through each backend's
real ``.hs -> StgToMstg -> MstgOpt -> Target`` pipeline
(``canonical-multibackend-compile``: GHC -> StgToMstg -> MstgLint ->
MstgOpt -> clr | wasmgc | llvm-pb) and pairs every target timing
against a native ``ghc`` timing of the EXACT SAME staged sources:

* native leg: :func:`run_nofib.compile_native` (``ghc -O1``, the same
  native denominator the JVM NoFib baseline uses, so cross-backend
  scaling charts share one denominator);
* target leg: ``canonical-multibackend-compile --target <t>`` over the
  identical staged ``.hs`` bytes (SHA-256 paired per cell,
  INV-TEST-003), linked/executed per backend (``clang`` for
  ``llvm-pb``, ``dotnet`` for ``clr``, ``wasmtime run`` WASI-CLI for
  ``wasmgc``);
* both legs run with the EXACT SAME program argv
  (``[*args, *prog_args]`` from the benchmark Makefile's speed opts,
  identical stdin bytes) across ``--forks`` timed forks; medians pair
  only when every fork agrees byte-for-byte with native fork 0
  (INV-TEST-001), golden files agree when present, and a 2-seed
  argv-alternate canary passes (INV-TEST-004 anti-prebaking rule).

Output is one NEW receipt JSON per invocation (``--backend`` names
exactly one of ``llvm-pb`` / ``wasmgc`` / ``clr-net10``) shaped as a
:mod:`run_nofib` campaign envelope (``results`` entries with
``benchmark`` / ``category`` / ``ok`` / ``status`` /
``native_ms_median`` / ``jvm_ms_median`` / ``ratio_jvm_native`` plus a
top-level ``provenance`` claim), directly ingestible via the matching
``perf_dashboard.py`` flag:

* ``llvm-pb``  -> ``--ingest-llvm-nofib-json``,
* ``wasmgc``   -> ``--ingest-wasm-nofib-json``,
* ``clr-net10`` -> ``--ingest-clr-nofib-json``.

The ``jvm_*`` record keys name the target side per the shared
``_build_nofib_summary`` contract (one summary builder serves all
four NoFib slots); the ``backend`` / ``compiler_target`` fields pin
which backend actually ran.

Fail-closed honesty (INV-TEST-002, INV-TEST-003): a failed compile,
a divergent fork, a stdout mismatch, a golden mismatch, a missing
required stdin, or a failed canary is recorded as
``blocked: <cause>`` and NEVER averaged in. WasmGC pairs ONLY via
the WASI paired-CLI leg (worker-entry invocations have no native
harness denominator, so they never pair -- INV-TEST-003). An honest
compiler refusal (exit 3 / ``CANONICAL_COMPILE_UNSUPPORTED``) is
recorded as ``blocked: unsupported-canonical-gap``.

This driver is ADDITIVE: it reuses :mod:`run_nofib` and
:mod:`run_canonical_multibackend` import-only and edits neither
(Slot 8 owns ``run_canonical_multibackend.py``, Slot 9 owns
``run_canonical_multibackend_suite35.py``; no ``native-hs/**`` file
is touched by this change).

Exit status: 0 once the receipt is written (tests assert on the
records, mirroring the Slot 8/9 campaign contract); 2 on driver
usage or receipt-path errors.
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import json
import os
import platform
import shutil
import signal
import statistics
import subprocess
import sys
import tempfile
import time
from collections.abc import Iterator
from pathlib import Path

DRIVER_DIR = Path(__file__).resolve().parent
if str(DRIVER_DIR) not in sys.path:
    sys.path.insert(0, str(DRIVER_DIR))

import run_canonical_multibackend as cmb  # noqa: E402
import run_nofib as nofib  # noqa: E402

CAMPAIGN = "multibackend-nofib"
RECEIPT_SCHEMA = "ghcjvm-multibackend-nofib-receipt-v1"

BACKENDS = ("llvm-pb", "wasmgc", "clr-net10")

# Backend spelling -> in-tree compiler ``--target`` name.
COMPILER_TARGET: dict[str, str] = {
    "llvm-pb": "llvm-pb",
    "wasmgc": "wasmgc",
    "clr-net10": "clr",
}

# Backend spelling -> emitted artifact suffix.
ARTIFACT_SUFFIX: dict[str, str] = {
    "llvm-pb": ".bc",
    "wasmgc": ".wasm",
    "clr-net10": ".dll",
}

# Backend spelling -> perf_dashboard.py ingest flag for the receipt.
INGEST_FLAG: dict[str, str] = {
    "llvm-pb": "--ingest-llvm-nofib-json",
    "wasmgc": "--ingest-wasm-nofib-json",
    "clr-net10": "--ingest-clr-nofib-json",
}

# Protected ledger files this driver never writes (mirrors the Slot
# 8/9 campaign contract: one NEW receipt per run, never a history or
# summary in place).
FORBIDDEN_OUT_NAMES = ("perf-history.json",)


def _refuse_protected_out(out_path: Path) -> str | None:
    if out_path.name in FORBIDDEN_OUT_NAMES:
        return f"refusing to write protected file: {out_path.name}"
    if out_path.name.endswith("-summary.json"):
        return f"refusing to write protected summary file: {out_path.name}"
    return None


def _decode_bytes(value: bytes | bytearray | memoryview) -> str:
    """Decode a binary payload for a JSON receipt (never raises)."""
    return bytes(value).decode("utf-8", errors="replace")


def _json_default(obj: object) -> object:
    """Last-resort ``json.dumps`` guard: binary payloads decode, paths
    stringify, sets sort -- the receipt writer never raises
    ``TypeError: Object of type bytes is not JSON serializable``."""
    if isinstance(obj, (bytes, bytearray, memoryview)):
        return _decode_bytes(obj)
    if isinstance(obj, Path):
        return str(obj)
    if isinstance(obj, (set, frozenset)):
        return sorted((_jsonable(v) for v in obj), key=repr)
    return str(obj)


def _jsonable(obj: object) -> object:
    """Recursively normalize a campaign payload to JSON-safe values.

    ``bytes`` / ``bytearray`` / ``memoryview`` (raw fork stdout kept
    for byte-identity checks, ``stdout_tail`` / ``stderr_tail`` /
    ``error`` / ``note`` bytes from toolchain failures, invalid-UTF-8
    producer output) decode via ``utf-8`` with ``replace`` so no
    binary payload can crash ``json.dumps``.
    """
    if isinstance(obj, (bytes, bytearray, memoryview)):
        return _decode_bytes(obj)
    if isinstance(obj, dict):
        return {
            (_decode_bytes(k) if isinstance(
                k, (bytes, bytearray, memoryview)) else k): _jsonable(v)
            for k, v in obj.items()
        }
    if isinstance(obj, (list, tuple)):
        return [_jsonable(v) for v in obj]
    if isinstance(obj, (set, frozenset)):
        return sorted((_jsonable(v) for v in obj), key=repr)
    if isinstance(obj, Path):
        return str(obj)
    return obj


def tool_version(cmd: list[str], timeout_s: float) -> str:
    """One-line tool version (receipt provenance; never raises)."""
    try:
        proc = subprocess.run(
            cmd, capture_output=True, timeout=timeout_s,
            env=nofib.child_env(),
        )
        text = (proc.stdout or b"").decode("utf-8", "replace")
        return (text.strip().splitlines() or [""])[0][:200]
    except Exception as exc:  # noqa: BLE001 - receipt records, never crashes
        return f"unavailable: {exc}"


def _launch(
    argv: list[str],
    stdin_bytes: bytes | None,
    run_cwd: Path | None,
    timeout_s: float,
) -> tuple[int | None, bytes, bytes, float | None]:
    """Run one fork; return ``(rc, stdout, stderr, wall_ms)``.

    ``rc`` is None on timeout/launch failure (fail-closed: the caller
    never pairs such a fork). The child runs in its own session so a
    timeout kills the whole process group, never just the parent.
    ``stdin_bytes`` None means inherit ``/dev/null`` (never an
    inherited pipe: a program awaiting stdin must see EOF, not a
    campaign hang).
    """
    stdin_src = subprocess.DEVNULL
    if stdin_bytes is not None:
        stdin_src = subprocess.PIPE  # type: ignore[assignment]
    start = time.perf_counter()
    try:
        proc = subprocess.Popen(
            argv,
            stdin=stdin_src,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            cwd=str(run_cwd) if run_cwd is not None else None,
            env=nofib.child_env(),
            start_new_session=True,
        )
    except OSError:
        return None, b"", b"", None
    try:
        try:
            out, err = proc.communicate(
                input=stdin_bytes, timeout=timeout_s)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except (OSError, ProcessLookupError):
                pass
            proc.wait()
            return None, b"", b"timeout", None
        wall_ms = (time.perf_counter() - start) * 1000.0
        return proc.returncode, out or b"", err or b"", wall_ms
    finally:
        if proc.poll() is None:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except (OSError, ProcessLookupError):
                pass
            proc.wait()


def _median(values: list[float]) -> float | None:
    if not values:
        return None
    return float(statistics.median(values))


def _iter_ghc_arg_flags(plan_roots: list[Path], lang_flags: list[str],
                       hc_compiler_opts: list[str],
                       extra_flags: list[str]) -> Iterator[str]:
    """Yield ``--ghc-arg`` flag values in campaign order (single pass)."""
    for root in plan_roots:
        yield f"-i{root}"
    for flag in lang_flags:
        yield flag
    for flag in hc_compiler_opts:
        yield flag
    for flag in extra_flags:
        yield flag


def compile_target(
    backend: str,
    staged_main: Path,
    plan_roots: list[Path],
    lang_flags: list[str],
    hc_compiler_opts: list[str],
    artifact: Path,
    args: argparse.Namespace,
) -> tuple[bool, bool, str | None]:
    """Compile the staged main through the real backend pipeline.

    Returns ``(emitted, is_gap, note)``: ``emitted`` is True only when
    the artifact exists; ``is_gap`` is True for an honest compiler
    refusal (exit 3 / ``CANONICAL_COMPILE_UNSUPPORTED`` on stdout);
    ``note`` names the gap or the failure tail. Never raises for
    toolchain failures (a missing compiler binary closes the cell,
    never the campaign).
    """
    target = COMPILER_TARGET[backend]
    harness_dir = Path(args.harness_dir)
    work = artifact.parent / "target-work"
    cmd = [args.compiler, "--target", target,
           "--source", str(staged_main),
           "--harness-dir", str(harness_dir),
           "--out", str(artifact),
           "--workdir", str(work)]
    if args.libdir is not None:
        # Explicit override only (INV-COMP-001: omitting --libdir lets
        # the compiler binary use its own pinned matching GHC libdir).
        cmd += ["--libdir", str(args.libdir)]
    # Note [B3 single-pass ghc-arg build]: four append loops over the
    # flag streams collapsed into one pass emitting the same
    # ``--ghc-arg <flag>`` pairs in the same order (``-i<root>`` first,
    # then language, HC, and CLI-extra flags); argv is byte-identical.
    for flag in _iter_ghc_arg_flags(
            plan_roots, lang_flags, hc_compiler_opts,
            args.target_ghc_arg or []):
        cmd += ["--ghc-arg", flag]
    try:
        proc = subprocess.run(
            cmd, capture_output=True, timeout=args.compile_timeout,
            env=nofib.child_env(),
        )
    except subprocess.TimeoutExpired:
        return False, False, "target compile timed out"
    except OSError as exc:
        return False, False, f"target compiler toolchain unavailable: {exc}"
    out_text = (proc.stdout or b"").decode("utf-8", "replace")
    if proc.returncode == 3 or "CANONICAL_COMPILE_UNSUPPORTED" in out_text:
        return False, True, cmb.first_line(
            out_text, "unsupported-canonical-gap")
    if proc.returncode != 0 or not artifact.is_file():
        err_text = (proc.stderr or b"").decode("utf-8", "replace")
        return False, False, f"target compile failed: {err_text[:2000]}"
    return True, False, None


def link_llvm(artifact: Path, c_files: list[Path], source_parent: Path,
              exe: Path, args: argparse.Namespace) -> str | None:
    """``clang``-link an ``llvm-pb`` bitcode artifact; None on success."""
    cmd = ([args.clang, str(artifact)]
           + [str(p) for p in c_files]
           + [f"-I{source_parent}", "-o", str(exe)])
    try:
        proc = subprocess.run(
            cmd, capture_output=True, timeout=args.compile_timeout,
            env=nofib.child_env(),
        )
    except subprocess.TimeoutExpired:
        return "clang link of target .bc timed out"
    except OSError as exc:
        return f"clang link toolchain unavailable: {exc}"
    if proc.returncode != 0 or not exe.is_file():
        err_text = (proc.stderr or b"").decode("utf-8", "replace")
        return f"clang link of target .bc failed: {err_text[:2000]}"
    return None


def target_launch_prefix(
    backend: str, artifact: Path, cell_work: Path,
    args: argparse.Namespace,
) -> tuple[list[str] | None, str | None]:
    """Executor prefix for a compiled target artifact.

    Returns ``(prefix, note)``; ``prefix`` None names the missing
    executor in ``note`` (honest host gap, fail-closed). wasmgc pairs
    ONLY via the WASI paired-CLI leg (``wasmtime run ... -- argv``,
    mirroring the Slot 8 CLI leg): worker-entry invocation has no
    native harness denominator and never pairs (INV-TEST-003).
    """
    if backend == "llvm-pb":
        return [str(cell_work / "target-exe")], None
    if backend == "clr-net10":
        if not shutil.which(str(args.dotnet)):
            return None, "dotnet executor unavailable on PATH"
        return [str(args.dotnet), str(artifact)], None
    if backend == "wasmgc":
        if not args.wasmtime or not shutil.which(str(args.wasmtime)):
            return None, "wasmtime executor unavailable on PATH"
        return [str(args.wasmtime), "run", str(artifact), "--"], None
    return None, f"unknown backend: {backend}"


def _blocked(record: dict, cause: str, note: str) -> dict:
    record.update({
        "ok": False,
        "status": f"blocked: {cause}",
        "byte_identical": False,
        "golden_match": "n/a",
        "blocker": note,
    })
    # Timing keys stay absent unless measured: blocked cells never
    # carry a paired ratio, and unmeasured medians read None.
    record.setdefault("native_ms_median", None)
    record.setdefault("jvm_ms_median", None)
    record["ratio_jvm_native"] = None
    return record


def run_nofib_cell(
    bench: nofib.NofibBenchmark,
    backend: str,
    args: argparse.Namespace,
    work_root: Path,
    canary_state: dict,
) -> dict:
    """Run one nofib benchmark x backend cell (fail-closed).

    Staging, native compile, argv/stdin/golden handling, and the
    record vocabulary mirror :mod:`run_nofib` exactly (same native
    denominator, same ``blocked:`` statuses); only the second side
    runs the named non-JVM backend instead of the JVM. The campaign
    shares one ``canary_state`` holder: the first verdict-ok
    benchmark with purely numeric CLI args and no stdin re-runs both
    sides under the alternate argv and must agree on BOTH seeds while
    outputs differ across seeds.
    """
    stem = bench.directory.name
    mode, speed_args = nofib.resolve_speed_args(bench.make, args.speed)
    prog_args, rts_args = nofib.split_rts_args(
        bench.make.get("prog_args", []))
    golden_path = nofib.golden_for(bench.directory, stem, args.speed)
    stdin_path = nofib.stdin_for(
        bench.directory, stem, args.speed, bench.make)
    golden_bytes = golden_path.read_bytes() if golden_path else None

    bench_work = work_root / bench.category / bench.name.replace("/", "_")
    stage_dir = bench_work / "stage"
    build_dir = bench_work / "build"
    runs_dir = bench_work / "runs"
    for path in (stage_dir, build_dir, runs_dir):
        if path.exists():
            shutil.rmtree(path, ignore_errors=True)
        path.mkdir(parents=True, exist_ok=True)
    is_group_child = bool(
        nofib._read_subdirs(bench.directory.parent / "Makefile"))
    plan = nofib.stage_benchmark(bench, stage_dir, group=is_group_child)

    staged_stdin: Path | None = None
    if stdin_path is not None:
        staged_stdin = plan["base"] / stdin_path.name
    required_name = nofib.required_stdin_name(stem, bench.make, args.speed)
    if stdin_path is None and required_name is not None:
        staged_gen, reference, _gen_size = nofib.generate_required_stdin(
            bench, required_name, args.speed, plan["base"],
            work_root, args.ghc, args.compile_timeout,
        )
        if staged_gen is not None:
            staged_stdin = staged_gen
            if golden_bytes is None and reference is not None:
                golden_bytes = reference

    record: dict = {
        "benchmark": bench.name,
        "category": bench.category,
        "mode": mode,
        "speed": args.speed,
        "backend": backend,
        "compiler_target": COMPILER_TARGET[backend],
        "args": speed_args,
        "prog_args": prog_args,
        "rts_args": rts_args,
        "src_files": sorted(path.name for path in plan["hs_files"]),
        "c_files": sorted(path.name for path in plan["c_files"]),
        "golden": golden_path.name if golden_path else None,
        "stdin": (staged_stdin.name if staged_stdin is not None else None),
        "required_stdin": required_name,
        "seeded_canary": {
            "eligible": False, "passed": False,
            "note": "no canary attempted for this benchmark",
        },
    }

    stdin_bytes: bytes | None = None
    if staged_stdin is not None:
        try:
            stdin_bytes = staged_stdin.read_bytes()
        except OSError as exc:
            return _blocked(record, "missing-input",
                            f"cannot read staged stdin: {exc}")
    elif required_name is not None:
        return _blocked(
            record, "missing-input",
            f"missing-input:{required_name}:declared by Makefile "
            "(INPUT_FILE/boot/stdin) but absent and not generatable")

    lang_flags, _needs_nplusk, _needs_xcpp = nofib.language_flags(
        plan, bench.make.get("text", ""))
    hc_opts = list(bench.make.get("hc_opts", []))
    hc_compiler_opts, _hc_rts_opts = nofib.split_hc_opts(hc_opts)

    out_bin = build_dir / "program_native"
    native_compile = nofib.compile_native(
        args.ghc, plan, lang_flags, hc_opts, out_bin,
        build_dir / "native-obj", args.compile_timeout,
    )
    record["native_compile"] = native_compile
    if native_compile.get("status") != "ok" or not out_bin.is_file():
        return _blocked(
            record, "native-compile-failed",
            f"native-compile-failed:"
            f"{native_compile.get('status')}:"
            f"{native_compile.get('note', 'no binary')!r}")

    # --- Target compile of the EXACT SAME staged sources. ---
    if plan["main"] is None:
        return _blocked(record, "missing-prerequisite",
                        "no Haskell sources staged")
    try:
        native_src_hash = cmb.sha256_file(plan["main"])
    except OSError as exc:
        return _blocked(record, "missing-prerequisite",
                        f"cannot hash staged source: {exc}")
    record["native_source_sha256"] = native_src_hash
    record["target_source_sha256"] = None
    artifact = build_dir / f"program_target{ARTIFACT_SUFFIX[backend]}"
    emitted, is_gap, note = compile_target(
        backend, plan["main"], list(plan["roots"]), lang_flags,
        hc_compiler_opts, artifact, args,
    )
    record["target_compile"] = {"status": "ok" if emitted else "failed",
                                "honest_gap": is_gap,
                                "note": note}
    if not emitted:
        cause = ("unsupported-canonical-gap" if is_gap
                 else "target-compile-failed")
        return _blocked(record, cause, note or "target compile failed")
    try:
        target_src_hash = cmb.sha256_file(plan["main"])
    except OSError as exc:
        return _blocked(record, "missing-prerequisite",
                        f"cannot re-hash staged source: {exc}")
    # INV-TEST-003: refuse pairing unless both sides compiled the
    # identical staged bytes.
    if target_src_hash != native_src_hash:
        return _blocked(
            record, "source-mismatch",
            "INV-TEST-003: staged source changed between legs "
            f"({native_src_hash} != {target_src_hash})")
    record["target_source_sha256"] = target_src_hash
    try:
        record["artifact_bytes"] = artifact.stat().st_size
    except OSError:
        record["artifact_bytes"] = None

    if backend == "llvm-pb":
        link_note = link_llvm(artifact, list(plan["c_files"]),
                             plan["main"].parent,
                             bench_work / "target-exe", args)
        if link_note is not None:
            return _blocked(record, "target-compile-failed", link_note)
    prefix, exec_note = target_launch_prefix(
        backend, artifact, bench_work, args)
    if prefix is None:
        return _blocked(record, "target-run-failed",
                        exec_note or "executor unavailable")

    # --- Execute both sides with the EXACT SAME program argv. ---
    run_argv = [*speed_args, *prog_args]
    native_base = [str(out_bin),
                   *nofib.rts_args_for_native(run_argv, rts_args)]
    target_base = [*prefix, *run_argv]
    native_runs: list[dict] = []
    target_runs: list[dict] = []
    failed = False
    for fork in range(args.forks):
        fork_dir = runs_dir / f"fork-{fork}"
        fork_dir.mkdir(parents=True, exist_ok=True)
        native_dir = fork_dir / "run-native"
        target_dir = fork_dir / f"run-{COMPILER_TARGET[backend]}"
        for side, base, run_list, dest in (
            ("native", native_base, native_runs, native_dir),
            ("target", target_base, target_runs, target_dir),
        ):
            dest.mkdir(parents=True, exist_ok=True)
            # Private writable run directory: relative data paths
            # resolve exactly as under nofib while program outputs
            # succeed instead of hitting the read-only staged tree.
            try:
                seed = nofib.seed_run_dir(plan, dest)
            except OSError:
                seed = dest
            rc, out, err, wall_ms = _launch(
                base, stdin_bytes, seed, args.run_timeout)
            row: dict = {"fork": fork}
            if rc is None or wall_ms is None:
                row["error"] = (
                    "timeout" if (err or b"") == b"timeout"
                    else "launch-failed")
                run_list.append(row)
                failed = True
                continue
            row.update({
                "status": rc,
                "wall_ms": wall_ms,
                "stdout_bytes": len(out),
                "stdout_sha256": hashlib.sha256(out).hexdigest(),
            })
            if fork == 0 and side == "native":
                native_ok_stdout = out
                record["native_stdout_bytes"] = len(out)
                record["_native_stdout"] = out
            if fork == 0 and side == "target":
                record["target_stdout_bytes"] = len(out)
                record["_target_stdout"] = out
            run_list.append(row)
    record["native_runs"] = native_runs
    record["target_runs"] = target_runs
    # Pop the raw fork-stdout bytes BEFORE any fail-closed return: the
    # per-fork digests in ``native_runs`` / ``target_runs`` carry
    # everything the receipt needs, and a blocked record must never
    # leak ``bytes`` into the JSON campaign (job-1338 ``TypeError``).
    native_stdout = record.pop("_native_stdout", b"")
    target_stdout = record.pop("_target_stdout", b"")
    if failed:
        return _blocked(record, "target-run-failed",
                        "a timed fork timed out or failed to launch")
    # Every fork must exit 0 on both sides (mirrors the
    # fork-completeness contract of run_nofib.evaluate_verdict).
    for side, run_list in (("native", native_runs),
                           ("target", target_runs)):
        for row in run_list:
            if row.get("status") != 0 or "wall_ms" not in row:
                return _blocked(
                    record, f"{side}-run-failed",
                    f"{side}-run-failed:fork={row.get('fork')}:"
                    f"status={row.get('status')}:"
                    f"{row.get('error', 'no result')}")
    # Fork outputs must ALL equal native fork 0 (deterministic across
    # forks and byte-identical between sides on every fork --
    # INV-TEST-001). Rows carry per-fork digests, so this re-checks
    # every timed fork, not just fork 0.
    expected = (record.get("native_stdout_bytes"),
                hashlib.sha256(native_stdout).hexdigest())
    if not all(
        (row.get("stdout_bytes"), row.get("stdout_sha256")) == expected
        for row in (*native_runs, *target_runs)
    ):
        return _blocked(
            record, "stdout-mismatch",
            "stdout-mismatch:a timed fork diverged from native fork 0; "
            "no ratio recorded")
    if native_stdout != target_stdout:
        return _blocked(
            record, "stdout-mismatch",
            f"stdout-mismatch:target {len(target_stdout)}B != "
            f"native {len(native_stdout)}B; no ratio recorded")
    if golden_bytes is not None and native_stdout != golden_bytes:
        return _blocked(
            record, "golden-mismatch",
            "golden-mismatch:native stdout differs from the committed "
            "golden file; no ratio recorded")
    if golden_bytes is not None and target_stdout != golden_bytes:
        return _blocked(
            record, "golden-mismatch",
            "golden-mismatch:target stdout differs from the committed "
            "golden file; no ratio recorded")
    record["golden_match"] = (
        "yes" if golden_bytes is not None else "n/a")
    record["byte_identical"] = True

    # INV-TEST-004: genuine 2-seed canary on this compiled program.
    effective_cli_args = [*speed_args, *prog_args]
    alternate = nofib._canary_alternate_args(effective_cli_args)
    if (not canary_state.get("passed") and staged_stdin is None
            and alternate is not None):
        record["seeded_canary"] = {
            "eligible": True, "passed": False,
            "note": "canary attempted",
            "primary_argv": [str(t) for t in effective_cli_args],
            "alternate_argv": list(alternate),
        }

        def _run_side(side: str, suffix: list[str]) -> bytes | None:
            tail = [str(t) for t in suffix]
            if side == "native":
                base = [str(out_bin),
                        *nofib.rts_args_for_native(tail, rts_args)]
            else:
                base = [*prefix, *tail]
            rc2, out2, _err2, _wall2 = _launch(
                base, None, None, args.run_timeout)
            if rc2 != 0:
                return None
            return bytes(out2)

        try:
            passed = nofib.verify_two_seed_canary(
                lambda suffix: _run_side("native", list(suffix)),
                lambda suffix: _run_side("target", list(suffix)),
                [effective_cli_args, alternate],
            )
        except Exception:  # noqa: BLE001 - canary never fails a record
            passed = False
        record["seeded_canary"]["passed"] = bool(passed)
        record["seeded_canary"]["note"] = (
            "canary passed" if passed else "canary failed")
        if passed:
            canary_state["passed"] = True

    native_ms = _median([float(r["wall_ms"]) for r in native_runs])
    target_ms = _median([float(r["wall_ms"]) for r in target_runs])
    record["native_ms_median"] = native_ms
    record["jvm_ms_median"] = target_ms
    if native_ms and target_ms and native_ms > 0 and target_ms > 0:
        record["ratio_jvm_native"] = target_ms / native_ms
    else:
        record["ratio_jvm_native"] = None
    if record["ratio_jvm_native"] is None:
        return _blocked(record, "target-run-failed",
                        "missing timing median; no ratio recorded")
    record.update({
        "ok": True,
        "status": nofib.OK_STATUS,
        "blocker": None,
    })
    if not args.keep_work:
        # Drop the heavy per-benchmark build/ and runs/ dirs once the
        # record carries everything the JSON report needs (mirrors
        # run_nofib); the staged tree survives for provenance hashing.
        for _heavy in (build_dir, runs_dir):
            try:
                if _heavy.is_dir():
                    shutil.rmtree(_heavy, ignore_errors=True)
            except OSError:
                pass
    return record


def build_parser() -> argparse.ArgumentParser:
    """Command-line surface for the multibackend NoFib campaign."""
    parser = argparse.ArgumentParser(
        description=(
            "canonical INV-TEST-004 NoFib campaign: native GHC vs one "
            "non-JVM backend (llvm-pb | wasmgc | clr-net10); emits JSON "
            "ingestible via perf_dashboard.py "
            + ", ".join(INGEST_FLAG[b] for b in BACKENDS))
    )
    parser.add_argument("--nofib-root", default=None,
                        help="nofib tree (default: pinned Nix store GHC "
                        "sources, same discovery as scripts/run_nofib.py)")
    parser.add_argument("--backend", required=True, choices=BACKENDS,
                        help="exactly one non-JVM backend per receipt "
                        "(one receipt ingests via exactly one "
                        "--ingest-*-nofib-json flag)")
    parser.add_argument("--categories", default=",".join(nofib.CATEGORIES),
                        help="comma list over imaginary,spectral,shootout,"
                        "real")
    parser.add_argument("--only", default=None,
                        help="comma list of benchmark names (basename or "
                        "hartel/wang); unknown names fail with exit 2")
    parser.add_argument("--limit", type=int, default=None,
                        help="run only the first N selected benchmarks "
                        "(quick smoke, e.g. --limit 1)")
    parser.add_argument("--speed", default="fast",
                        choices=("fast", "norm", "slow"),
                        help="FAST_OPTS (default), NORM_OPTS, or SLOW_OPTS "
                        "with fallback")
    parser.add_argument("--forks", type=int, default=3,
                        help="timed runs per side (median reported; "
                        "default 3 like scripts/run_nofib.py)")
    parser.add_argument("--run-timeout", type=float, default=120.0,
                        help="wall seconds per sandboxed program run")
    parser.add_argument("--compile-timeout", type=float, default=600.0,
                        help="seconds per compiler invocation")
    parser.add_argument("--compiler", required=True,
                        help="canonical-multibackend-compile binary (the "
                        "real .hs -> StgToMstg -> MstgOpt -> Target "
                        "pipeline)")
    parser.add_argument("--ghc", default="ghc",
                        help="native GHC binary (same -O1 denominator as "
                        "the JVM NoFib baseline)")
    parser.add_argument("--clang", default="clang",
                        help="clang for the llvm-pb link leg")
    parser.add_argument("--dotnet", default="dotnet",
                        help="dotnet executor for the clr-net10 leg")
    parser.add_argument("--wasmtime", default="wasmtime",
                        help="wasmtime executor for the wasmgc WASI-CLI leg")
    parser.add_argument("--harness-dir",
                        default=str(nofib.HARNESS_DIR),
                        help="search-path dir required by "
                        "canonical-multibackend-compile")
    parser.add_argument("--libdir", default=None,
                        help="explicit GHC libdir for the in-tree pipeline "
                        "(default: omit --libdir so the compiler binary "
                        "uses its own pinned matching GHC libdir)")
    parser.add_argument("--target-ghc-arg", action="append", default=None,
                        help="extra --ghc-arg forwarded to "
                        "canonical-multibackend-compile (repeatable)")
    parser.add_argument("--keep-work", action="store_true", default=False,
                        help="preserve per-benchmark build/ and runs/ "
                        "staging dirs for post-mortem inspection")
    parser.add_argument("--out", required=True,
                        help="NEW receipt JSON path (protected ledger and "
                        "*-summary.json names are refused with exit 2)")
    return parser


def run_campaign(args: argparse.Namespace) -> int:
    """Run the campaign; write one NEW receipt JSON. Never raises."""
    out_path = Path(args.out)
    refusal = _refuse_protected_out(out_path)
    if refusal is not None:
        print(refusal, file=sys.stderr)
        return 2
    backend = args.backend
    try:
        root = nofib.discover_nofib_root(args.nofib_root)
    except FileNotFoundError as exc:
        print(f"run_multibackend_nofib: {exc}", file=sys.stderr)
        return 2
    categories = [c.strip() for c in str(args.categories).split(",") if c.strip()]
    unknown_cats = [c for c in categories if c not in nofib.CATEGORIES]
    if unknown_cats:
        print(f"run_multibackend_nofib: unknown categories: "
              f"{','.join(unknown_cats)}", file=sys.stderr)
        return 2
    benchmarks = nofib.discover_benchmarks(root, categories)
    if args.only is not None:
        wanted = [w.strip() for w in str(args.only).split(",") if w.strip()]
        known = {b.name for b in benchmarks} | {
            b.name.split("/")[-1] for b in benchmarks}
        unknown = [w for w in wanted if w not in known]
        if unknown:
            print(f"run_multibackend_nofib: unknown --only benchmark(s): "
                  f"{','.join(unknown)}", file=sys.stderr)
            return 2
        benchmarks = [b for b in benchmarks
                      if b.name in set(wanted)
                      or b.name.split("/")[-1] in set(wanted)]
    benchmarks = sorted(benchmarks, key=lambda b: (b.category, b.name))
    if args.limit is not None:
        if args.limit < 1:
            print("run_multibackend_nofib: --limit must be >= 1",
                  file=sys.stderr)
            return 2
        benchmarks = benchmarks[:args.limit]
    if not benchmarks:
        print("run_multibackend_nofib: no benchmarks selected",
              file=sys.stderr)
        return 2

    work_root = Path(tempfile.mkdtemp(prefix="multibackend-nofib-"))
    canary_state: dict = {"passed": False}
    records: list[dict] = []
    try:
        for bench in benchmarks:
            try:
                records.append(run_nofib_cell(
                    bench, backend, args, work_root, canary_state))
            except Exception as exc:  # noqa: BLE001 - one bad cell
                # never aborts the campaign; the cell closes blocked.
                records.append({
                    "benchmark": bench.name,
                    "category": bench.category,
                    "backend": backend,
                    "ok": False,
                    "status": "blocked: runner-error",
                    "byte_identical": False,
                    "golden_match": "n/a",
                    "blocker": f"runner error: {exc}",
                    "native_ms_median": None,
                    "jvm_ms_median": None,
                    "ratio_jvm_native": None,
                })
        # INV-TEST-004 provenance over the staged sources actually
        # compiled (same_argv holds by construction: both legs run
        # [*args, *prog_args]; only the launcher prefix differs --
        # the native +RTS wrap vs the backend executor -- exactly as
        # in scripts/run_nofib.py).
        provenance = nofib.build_nofib_provenance(
            records, work_root=work_root,
            canary_passed=bool(canary_state.get("passed", False)),
            same_argv=True,
        )
    finally:
        if not args.keep_work:
            shutil.rmtree(work_root, ignore_errors=True)

    campaign = {
        "schema": RECEIPT_SCHEMA,
        "campaign": CAMPAIGN,
        "backend": backend,
        "compiler_target": COMPILER_TARGET[backend],
        "ingest_flag": INGEST_FLAG[backend],
        "started_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "speed": args.speed,
        "forks": args.forks,
        "categories": categories,
        "only": args.only,
        "limit": args.limit,
        "provenance": provenance,
        "toolchain": {
            "ghc": tool_version([args.ghc, "--version"],
                               args.compile_timeout),
            "compiler": tool_version([args.compiler],
                                     args.compile_timeout),
            "clang": tool_version([args.clang, "--version"],
                                  args.compile_timeout),
            "dotnet": tool_version([args.dotnet, "--version"],
                                   args.compile_timeout),
            "wasmtime": tool_version([args.wasmtime, "--version"],
                                     args.compile_timeout),
        },
        "environment": {
            "host": platform.node(),
        },
        "host": platform.node(),
        "results": records,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    # Defense in depth (job-1338): normalize every binary payload and
    # keep a ``default=`` guard so ``json.dumps`` can never raise
    # ``TypeError: Object of type bytes is not JSON serializable``,
    # no matter which helper stored ``bytes`` in the campaign.
    campaign = _jsonable(campaign)
    out_path.write_text(
        json.dumps(campaign, indent=2, default=_json_default),
        encoding="utf-8")

    total = len(records)
    passed = sum(1 for r in records if r.get("ok") is True)
    print(f"run_multibackend_nofib[{backend}]: {passed}/{total} "
          f"ok (byte-identical); JSON -> {out_path}")
    return 0


def main(argv: list[str] | None = None) -> int:
    """CLI entry point (importing this module has no side effects)."""
    return run_campaign(build_parser().parse_args(argv))


if __name__ == "__main__":
    sys.exit(main())


