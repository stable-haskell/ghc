#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Conformance runner: validate, census, capture, and check cases.

Usage (inside ``nix develop``)::

    python3 scripts/run_conformance.py --list
    python3 scripts/run_conformance.py --features strict,laziness --census
    python3 scripts/run_conformance.py --validate --features harness
    python3 scripts/run_conformance.py --check --features strict --shard 1/4 --jobs 2
    python3 scripts/run_conformance.py --capture --features harness

Native-GHC capture writes ``expected/`` (or adapter expected roots only when
explicitly allowed — adapter roots are protected and refuse writes) plus a
transcript beside the case. Expected oracle trees under ``oracle/*/expected``
are never overwritten.
"""
from __future__ import annotations

import argparse
import json
import shutil
import subprocess
import sys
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


def write_transcript(case: lib.Case, level: str, target: Path, payload: bytes, mode: str) -> None:
    """Record capture provenance next to expected output (never under oracle/)."""
    if case.adapter is not None:
        return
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
        "ghc": str(ghc),
        "ghc_numeric_version": version.stdout.strip(),
        "target": str(target.relative_to(ROOT)) if _is_under(target, ROOT) else str(target),
        "sha256": __import__("hashlib").sha256(payload).hexdigest(),
        "captured_at": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "observes": list(case.observes),
        "owner_goal": case.owner_goal,
    }
    path = transcript_dir / f"{case.name}{level}.json"
    path.write_text(json.dumps(record, indent=2, sort_keys=True) + "\n", encoding="utf-8")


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
    targets: list[tuple[lib.Case, str, Path]] = []
    for case in cases:
        if protected_expected(case):
            print(
                f"REFUSED: {case.case_id} expected root is protected "
                f"({case.expected_root.relative_to(ROOT)})",
                file=sys.stderr,
            )
            return 1
        case.expected_root.mkdir(parents=True, exist_ok=True)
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
            target.write_bytes(payload)
            write_transcript(case, level, target, payload, mode="capture")
            preview = payload.decode("utf-8", "replace").strip()
            try:
                shown = target.relative_to(ROOT)
            except ValueError:
                shown = target
            print(f"{shown}: {preview}")
    return 1 if failed else 0


def cmd_check(cases: list[lib.Case], jobs: int) -> int:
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
    mode.add_argument("--check", action="store_true", help="rebuild and compare with expected outputs")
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
    if args.check:
        return cmd_check(cases, jobs=args.jobs)
    return 2


if __name__ == "__main__":
    sys.exit(main())
