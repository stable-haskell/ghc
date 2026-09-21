#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Conformance runner: validate, census, capture, and native-oracle check.

Usage (inside ``nix develop``)::

    python3 scripts/run_conformance.py --list
    python3 scripts/run_conformance.py --features strict,laziness --census
    python3 scripts/run_conformance.py --validate --features harness
    python3 scripts/run_conformance.py --check-native --features strict --shard 1/4 --jobs 2
    python3 scripts/run_conformance.py --capture --features harness

``--check-native`` rebuilds with the pinned native GHC oracle and compares
stdout/status to frozen expected files. It does **not** run the JVM target.
``--check`` remains as a deprecated alias for ``--check-native``.

Native-GHC capture writes ``expected/`` (or adapter expected roots only when
explicitly allowed — adapter roots are protected and refuse writes) plus a
transcript beside the case. Expected oracle trees under ``oracle/*/expected``
are never overwritten. Capture runs the same admission as ``--validate``
before any write (C6-1).
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
from datetime import datetime, timezone
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import conformance_lib as lib  # noqa: E402
import jvm_sandbox  # noqa: E402
import procgroup  # noqa: E402
from agent_env import sanitize_env  # noqa: E402

ROOT = lib.ROOT


def _is_under(path: Path, root: Path) -> bool:
    try:
        path.resolve().relative_to(root.resolve())
        return True
    except ValueError:
        return False


def native_run(case: lib.Case, level: str) -> subprocess.CompletedProcess:
    work = lib.outside_tempdir(prefix="conf-run-")
    try:
        for src in case.hs_sources():
            shutil.copy(src, work / src.name)
        ghc = lib.oracle_ghc(ROOT)
        build = procgroup.run(
            [str(ghc), "--make", level, "-outputdir", "out", "-o", "prog", "Main.hs"],
            cwd=work,
            timeout=case.timeout_s,
            env=sanitize_env(),
        )
        if build.returncode != 0:
            raise lib.ConformanceError(
                f"{case.case_id} {level}: oracle build failed:\n{build.stderr}"
            )
        prog = work / "prog"
        argv = [str(prog)]
        if case.args != "":
            argv.append(case.args)
        record = jvm_sandbox.launch(
            argv,
            readable=jvm_sandbox.native_inputs(prog),
            timeout=case.timeout_s,
            cpu_seconds=4 * case.timeout_s,
            jdk=None,
        )
        if record.ended is not None:
            raise lib.ConformanceError(
                f"{case.case_id} {level}: native run ended by the {record.ended}"
            )
        return subprocess.CompletedProcess(
            argv,
            record.status,
            record.stdout,
            record.stderr,
        )
    finally:
        shutil.rmtree(work, ignore_errors=True)


def capture_bytes(case: lib.Case, level: str) -> bytes:
    run = native_run(case, level)
    if case.oracle_mode == "status":
        return f"{run.returncode}\n".encode()
    if run.returncode != 0:
        raise lib.ConformanceError(
            f"{case.case_id} {level}: native run exited {run.returncode}"
        )
    out = run.stdout
    return out if isinstance(out, bytes) else out.encode("utf-8")


def _oracle_manifest_digest(root: Path = ROOT) -> str:
    manifest = root / "artifacts" / "native-ghc" / "manifest.json"
    if not manifest.is_file():
        return ""
    return hashlib.sha256(manifest.read_bytes()).hexdigest()


def write_transcript(
    case: lib.Case,
    level: str,
    target: Path,
    payload: bytes,
    mode: str,
    *,
    command: list[str] | None = None,
    exit_code: int | None = None,
) -> Path:
    """Record capture provenance next to expected output (never under oracle/).

    Writes atomically via temp+rename. Returns the transcript path.
    """
    if case.adapter is not None:
        raise lib.ConformanceError(f"{case.case_id}: adapter cases have no transcript dir")
    assert case.case_dir is not None
    transcript_dir = case.case_dir / "transcripts"
    transcript_dir.mkdir(parents=True, exist_ok=True)
    ghc = lib.oracle_ghc(ROOT)
    version = subprocess.run(
        [str(ghc), "--numeric-version"],
        capture_output=True,
        text=True,
        timeout=60,
        env=sanitize_env(),
    )
    record = {
        "case": case.case_id,
        "level": level,
        "mode": mode,
        "oracle_mode": case.oracle_mode,
        "args": case.args,
        "command": command or [str(ghc), "--make", level, "Main.hs"],
        "exit_code": 0 if exit_code is None else exit_code,
        "ghc": str(ghc),
        "ghc_numeric_version": version.stdout.strip(),
        "oracle_manifest_sha256": _oracle_manifest_digest(ROOT),
        "target": str(target.relative_to(ROOT)) if _is_under(target, ROOT) else str(target),
        "sha256": hashlib.sha256(payload).hexdigest(),
        "captured_at": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "observes": list(case.observes),
        "owner_goal": case.owner_goal,
    }
    path = transcript_dir / f"{case.name}{level}.json"
    fd, tmp_name = tempfile.mkstemp(prefix=path.name + ".", dir=str(transcript_dir))
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            fh.write(json.dumps(record, indent=2, sort_keys=True) + "\n")
        os.replace(tmp_name, path)
    except Exception:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise
    return path


def _atomic_write_bytes(path: Path, payload: bytes) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp_name = tempfile.mkstemp(prefix=path.name + ".", dir=str(path.parent))
    try:
        with os.fdopen(fd, "wb") as fh:
            fh.write(payload)
        os.replace(tmp_name, path)
    except Exception:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


def protected_expected(case: lib.Case) -> bool:
    """Adapter-backed cases point at oracle expected trees (INV-TEST-001)."""
    try:
        expected = case.expected_root.resolve()
        oracle = (ROOT / "oracle").resolve()
        return oracle in expected.parents or expected == oracle
    except OSError:
        return True


def cmd_list(cases: list[lib.Case]) -> int:
    for case in cases:
        origin = f"adapter:{case.adapter}" if case.adapter else "native"
        print(f"{case.case_id}\t{origin}\tobserves={','.join(case.observes)}\tmode={case.oracle_mode}")
    print(f"# {len(cases)} cases", file=sys.stderr)
    return 0


def cmd_validate(cases: list[lib.Case]) -> int:
    if not cases:
        print("REFUSED: no cases discovered (need at least one)", file=sys.stderr)
        return 1
    errors = lib.validate_cases(cases)
    for err in errors:
        print(err, file=sys.stderr)
    if errors:
        print(f"REFUSED: {len(errors)} case(s)", file=sys.stderr)
        return 1
    print(f"validated {len(cases)} cases")
    return 0


def cmd_census(cases: list[lib.Case]) -> int:
    summary = lib.census(cases)
    # Human-readable summary; full hashes available via --census-json.
    print(f"total_cases={summary['total_cases']} total_shapes={summary['total_shapes']}")
    for feature, info in summary["features"].items():
        print(f"{feature}: cases={info['cases']} shapes={info['shapes']}")
    return 0


def cmd_census_json(cases: list[lib.Case]) -> int:
    json.dump(lib.census(cases), sys.stdout, indent=2, sort_keys=True)
    sys.stdout.write("\n")
    return 0


def cmd_capture(cases: list[lib.Case], jobs: int) -> int:
    # C6-1: full validation (observes + ARGS/OPTIONS) before any write.
    errors = lib.validate_cases(cases)
    if errors:
        for err in errors:
            print(err, file=sys.stderr)
        print(f"REFUSED: {len(errors)} case(s) failed validation before capture", file=sys.stderr)
        return 1
    if not cases:
        print("REFUSED: no cases to capture", file=sys.stderr)
        return 1

    targets: list[tuple[lib.Case, str, Path]] = []
    for case in cases:
        if protected_expected(case):
            try:
                shown = case.expected_root.relative_to(ROOT)
            except ValueError:
                shown = case.expected_root
            print(
                f"REFUSED: {case.case_id} expected root is protected ({shown})",
                file=sys.stderr,
            )
            return 1
        for level in case.opt_levels:
            targets.append((case, level, case.expected_path(level)))
    frozen = [t for _, _, t in targets if t.exists()]
    for t in frozen:
        try:
            shown = t.relative_to(ROOT)
        except ValueError:
            shown = t
        print(f"refusing to replace {shown}", file=sys.stderr)
    if frozen:
        return 1

    def one(case: lib.Case) -> list[tuple[str, Path, bytes]]:
        out: list[tuple[str, Path, bytes]] = []
        for level in case.opt_levels:
            payload = capture_bytes(case, level)
            # Re-check observes against the bytes about to be frozen.
            text = payload.decode("utf-8", "replace")
            for kind in case.observes:
                if not lib.observation_can_appear(
                    kind,
                    lib.source_blob(case),
                    text,
                    case.oracle_mode,
                    case.expected_exit,
                    expect_present=True,
                ):
                    raise lib.ConformanceError(
                        f"{case.case_id} {level}: captured output cannot evidence observes {[kind]}"
                    )
            out.append((level, case.expected_path(level), payload))
        return out

    failed = 0
    for case, result, exc in lib.map_jobs(cases, one, jobs=jobs):
        if exc is not None:
            print(f"{case.case_id}: {exc}", file=sys.stderr)
            failed += 1
            continue
        assert result is not None
        for level, target, payload in result:
            # Transcript first, then expected, both atomic (temp+rename).
            write_transcript(
                case,
                level,
                target,
                payload,
                mode="capture",
                command=["native-ghc", "--make", level, "Main.hs"],
                exit_code=0,
            )
            _atomic_write_bytes(target, payload)
            preview = payload.decode("utf-8", "replace").strip()
            try:
                shown = target.relative_to(ROOT)
            except ValueError:
                shown = target
            print(f"{shown}: {preview}")
    return 1 if failed else 0


def cmd_check_native(cases: list[lib.Case], jobs: int) -> int:
    """Compare native-GHC oracle output to frozen expected files (no JVM)."""
    def one(case: lib.Case) -> list[tuple[str, bool, str]]:
        rows: list[tuple[str, bool, str]] = []
        for level in case.opt_levels:
            target = case.expected_path(level)
            got = capture_bytes(case, level)
            recorded = target.read_bytes() if target.exists() else None
            ok = recorded == got
            preview = got.decode("utf-8", "replace").strip()
            rows.append((level, ok, preview))
        return rows

    failed = 0
    for case, result, exc in lib.map_jobs(cases, one, jobs=jobs):
        if exc is not None:
            print(f"{case.case_id}: {exc}", file=sys.stderr)
            failed += 1
            continue
        assert result is not None
        for level, ok, preview in result:
            print(f"{case.case_id} {level}: {'same' if ok else 'DIFFERENT'} ({preview})")
            failed += not ok
    return 1 if failed else 0


def parse_features(raw: str | None) -> list[str] | None:
    if raw is None:
        return None
    return [p.strip() for p in raw.split(",") if p.strip()]


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--list", action="store_true", help="list discovered cases")
    mode.add_argument("--validate", action="store_true", help="refuse unobservable observes / bad TEST.toml")
    mode.add_argument("--census", action="store_true", help="print structural shape counts per feature")
    mode.add_argument("--census-json", action="store_true", help="JSON census including shape hashes")
    mode.add_argument("--capture", action="store_true", help="native-GHC capture with transcripts")
    mode.add_argument(
        "--check-native",
        action="store_true",
        help="rebuild with native GHC oracle and compare expected (does not run JVM)",
    )
    mode.add_argument(
        "--check",
        action="store_true",
        help="deprecated alias for --check-native (native oracle only; no JVM)",
    )
    parser.add_argument("--features", help="comma-separated feature filter")
    parser.add_argument("--shard", help="k/n over the sorted case list")
    parser.add_argument("--jobs", type=int, default=1, help="parallel case workers")
    parser.add_argument(
        "--no-adapters",
        action="store_true",
        help="skip Goal 0005..0007 adapter discovery",
    )
    parser.add_argument(
        "--root",
        type=Path,
        default=ROOT,
        help=argparse.SUPPRESS,
    )
    args = parser.parse_args(argv)

    root = args.root.resolve()
    # Allow tests to point ROOT-relative discovery at a temp tree via --root.
    lib_root = root
    cases = lib.discover_all_cases(
        root=lib_root,
        conformance_root=lib_root / "conformance",
        adapters_path=lib_root / "conformance" / "adapters.toml",
        include_adapters=not args.no_adapters,
    )
    cases = lib.filter_features(cases, parse_features(args.features))
    cases = lib.shard_cases(cases, args.shard)

    if args.list:
        return cmd_list(cases)
    if args.validate:
        return cmd_validate(cases)
    if args.census:
        return cmd_census(cases)
    if args.census_json:
        return cmd_census_json(cases)
    if args.capture:
        return cmd_capture(cases, jobs=args.jobs)
    if args.check_native or args.check:
        return cmd_check_native(cases, jobs=args.jobs)
    return 2


# Back-compat for unit tests and callers that still name cmd_check.
cmd_check = cmd_check_native


if __name__ == "__main__":
    sys.exit(main())
