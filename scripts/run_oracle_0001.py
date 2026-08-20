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
SRC = ROOT / "oracle/0001/src"
EXPECTED = ROOT / "oracle/expected/0001/programs.json"
DEFAULT_GHC = ROOT / ".cache/ghc-native/src/_build/dist/bin/ghc"
CONTRACT = ROOT / "oracle/0001/contract.json"


def run(argv: list[str]) -> subprocess.CompletedProcess:
    return subprocess.run(argv, cwd=str(ROOT), capture_output=True, text=True)


def smoke_one(ghc: Path, hs: Path, out_dir: Path) -> dict:
    name = hs.stem
    bin_path = out_dir / name
    compile = run(
        [str(ghc), "-O0", "-outputdir", str(out_dir), "-o", str(bin_path), str(hs)]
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
    exe = run([str(bin_path)])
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


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--ghc", type=Path, default=Path(os.environ.get("GHC_ORACLE", str(DEFAULT_GHC))))
    parser.add_argument("--write-expected", action="store_true")
    args = parser.parse_args()
    if not args.ghc.is_file():
        print(f"native oracle GHC not found: {args.ghc}", file=sys.stderr)
        return 2
    contract = json.loads(CONTRACT.read_text(encoding="utf-8"))
    out_dir = ROOT / ".cache/oracle-0001"
    out_dir.mkdir(parents=True, exist_ok=True)
    sources = sorted(SRC.glob("*.hs"))
    named = [
        case["oracle_program"]
        for case in contract.get("cases", [])
        if case.get("oracle_program")
    ]
    missing = [name for name in named if not (SRC / name).is_file()]
    if missing:
        print(f"contract names missing sources: {missing}", file=sys.stderr)
        return 2
    extra = sorted({p.name for p in sources} - set(named))
    if extra:
        print(f"sources not named in contract: {extra}", file=sys.stderr)
        return 2
    records = [smoke_one(args.ghc, SRC / name, out_dir) for name in named]
    version = run([str(args.ghc), "--version"]).stdout.strip()
    payload = {
        "profile_id": contract["profile_id"],
        "ghc_rev": contract["ghc_rev"],
        "compiler_version": version,
        "flags": contract["oracle"]["flags"],
        "cases": [normalize(r) for r in records],
    }
    if args.write_expected:
        EXPECTED.parent.mkdir(parents=True, exist_ok=True)
        EXPECTED.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
        print(f"wrote {EXPECTED}")
        failed = [r for r in records if r["compile_exit"] != 0]
        if failed:
            print("compile failures:", [r["id"] for r in failed], file=sys.stderr)
            for r in failed:
                print(r["compile_stderr"], file=sys.stderr)
            return 1
        return 0
    if not EXPECTED.is_file():
        print(f"missing {EXPECTED}", file=sys.stderr)
        return 2
    expected = json.loads(EXPECTED.read_text(encoding="utf-8"))
    if payload["cases"] != expected.get("cases"):
        print("oracle 0001 mismatch", file=sys.stderr)
        print(json.dumps({"expected": expected.get("cases"), "got": payload["cases"]}, indent=2), file=sys.stderr)
        return 1
    print(f"oracle 0001 passed ({len(payload['cases'])} programs)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
