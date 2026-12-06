#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Compile and run Goal 0001 native GHC oracle programs."""
from __future__ import annotations

import argparse
import json
import os
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
from agent_env import sanitize_env  # noqa: E402
from verify_native_ghc_provenance import OracleGhcError, resolve_oracle_ghc  # noqa: E402

SRC = ROOT / "oracle/0001/src"
EXPECTED = ROOT / "oracle/expected/0001/programs.json"
CONTRACT = ROOT / "oracle/0001/contract.json"
MANIFEST = ROOT / "artifacts/native-ghc/manifest.json"


class CaptureError(RuntimeError):
    pass


def write_expected_preflight(
    *, dirty: bool, expected_exists: bool, compile_failures: list[str]
) -> None:
    if dirty:
        raise CaptureError("refusing --write-expected on a dirty tree")
    if expected_exists:
        raise CaptureError("refusing --write-expected: expected file already exists")
    if compile_failures:
        raise CaptureError(
            "refusing --write-expected: compile failures " + ",".join(compile_failures)
        )


def git_is_dirty() -> bool:
    proc = subprocess.run(
        ["git", "status", "--porcelain"],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
    )
    if proc.returncode != 0:
        raise CaptureError("git status failed; refusing --write-expected")
    return bool(proc.stdout.strip())


def run(
    argv: list[str], env: dict[str, str] | None, timeout: int
) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(
            argv,
            cwd=str(ROOT),
            capture_output=True,
            text=True,
            env=env,
            timeout=timeout,
        )
    except subprocess.TimeoutExpired as exc:
        stdout = exc.stdout if isinstance(exc.stdout, str) else ""
        stderr = exc.stderr if isinstance(exc.stderr, str) else ""
        return subprocess.CompletedProcess(argv, 124, stdout, stderr + "\ntimeout\n")


def smoke_one(
    ghc: Path,
    hs: Path,
    out_dir: Path,
    flags: list[str],
    env: dict[str, str],
    timeout: int,
) -> dict:
    name = hs.stem
    bin_path = out_dir / name
    compile = run(
        [str(ghc), *flags, "-outputdir", str(out_dir), "-o", str(bin_path), str(hs)],
        env,
        timeout,
    )
    record = {
        "id": name,
        "source": str(hs.relative_to(ROOT).as_posix()),
        "compile_exit": compile.returncode,
        "compile_stderr": compile.stderr[-2000:],
        "run_exit": None,
        "stdout": "",
    }
    if compile.returncode != 0:
        return record
    exe = run([str(bin_path)], env, timeout)
    record["run_exit"] = exe.returncode
    record["stdout"] = exe.stdout
    return record


def normalize(record: dict) -> dict:
    return {
        "id": record["id"],
        "source": record["source"],
        "compile_exit": record["compile_exit"],
        "run_exit": record["run_exit"],
        "stdout": record["stdout"],
    }


def comparable(payload: dict) -> dict:
    return {
        "profile_id": payload.get("profile_id"),
        "ghc_rev": payload.get("ghc_rev"),
        "compiler_version": payload.get("compiler_version"),
        "flags": payload.get("flags"),
        "cases": payload.get("cases"),
    }


def _ghc_override(cli: Path | None) -> Path | None:
    if cli is not None:
        return cli
    env = os.environ.get("GHC_ORACLE")
    if env:
        return Path(env)
    return None


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--ghc",
        type=Path,
        default=None,
        help="Must be the binary_path in artifacts/native-ghc/manifest.json when set",
    )
    parser.add_argument("--write-expected", action="store_true")
    args = parser.parse_args()
    contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
    timeout = int(contract["thresholds"]["spike_no_output_seconds"])
    flags = list(contract["oracle"]["flags"])
    env = sanitize_env()

    if args.write_expected:
        try:
            write_expected_preflight(
                dirty=git_is_dirty(),
                expected_exists=EXPECTED.is_file(),
                compile_failures=[],
            )
        except CaptureError as exc:
            print(str(exc), file=sys.stderr)
            return 2

    try:
        ghc = resolve_oracle_ghc(override=_ghc_override(args.ghc))
    except OracleGhcError as exc:
        print(str(exc), file=sys.stderr)
        print(f"native oracle GHC is only the compiler bound by {MANIFEST}", file=sys.stderr)
        return 2
    if contract.get("oracle", {}).get("network") != "disabled":
        print("oracle network policy must be disabled", file=sys.stderr)
        return 2

    out_dir = ROOT / ".cache/oracle-0001"
    out_dir.mkdir(parents=True, exist_ok=True)
    sources = sorted(SRC.glob("*.hs"))
    named = [
        case["oracle_program"]
        for case in contract.get("cases", [])
        if case.get("oracle_program")
    ]
    # Note [B3 oracle-0001 single-pass contract sets]: ``named`` is
    # scanned once for missing sources and once for the extras diff;
    # the set is built a single time so neither scan re-hashes the
    # contract list. Order and messages are unchanged.
    named_set = set(named)
    missing = [name for name in named if not (SRC / name).is_file()]
    if missing:
        print(f"contract names missing sources: {missing}", file=sys.stderr)
        return 2
    extra = sorted({p.name for p in sources} - named_set)
    if extra:
        print(f"sources not named in contract: {extra}", file=sys.stderr)
        return 2
    records = [
        smoke_one(ghc, SRC / name, out_dir, flags, env, timeout) for name in named
    ]
    version = run([str(ghc), "--version"], env, timeout).stdout.strip()
    payload = {
        "profile_id": contract["profile_id"],
        "ghc_rev": contract["ghc_rev"],
        "compiler_version": version,
        "flags": flags,
        "cases": [normalize(r) for r in records],
    }
    if args.write_expected:
        failed = [r["id"] for r in records if r["compile_exit"] != 0]
        try:
            write_expected_preflight(
                dirty=False,
                expected_exists=EXPECTED.is_file(),
                compile_failures=failed,
            )
        except CaptureError as exc:
            print(str(exc), file=sys.stderr)
            for r in records:
                if r["compile_exit"] != 0:
                    print(r["compile_stderr"], file=sys.stderr)
            return 2
        EXPECTED.parent.mkdir(parents=True, exist_ok=True)
        EXPECTED.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
        print(f"wrote {EXPECTED}")
        return 0
    if not EXPECTED.is_file():
        print(f"missing {EXPECTED}", file=sys.stderr)
        return 2
    expected = json.loads(EXPECTED.read_text(encoding="utf-8"))
    if comparable(payload) != comparable(expected):
        print("oracle 0001 mismatch", file=sys.stderr)
        print(
            json.dumps({"expected": comparable(expected), "got": comparable(payload)}, indent=2),
            file=sys.stderr,
        )
        return 1
    print(f"oracle 0001 passed ({len(payload['cases'])} programs)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
