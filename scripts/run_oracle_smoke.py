#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Compile and run the native GHC oracle smoke corpus."""
from __future__ import annotations

import argparse
import json
import os
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
from verify_native_ghc_provenance import OracleGhcError, resolve_oracle_ghc  # noqa: E402

SRC = ROOT / "oracle/src"
EXPECTED = ROOT / "oracle/expected"
MANIFEST = ROOT / "artifacts/native-ghc/manifest.json"


def run(argv: list[str], cwd: Path | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(argv, cwd=str(cwd or ROOT), capture_output=True, text=True)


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
        "compile_stderr": compile.stderr[-4000:],
        "run_exit": None,
        "stdout": "",
        "stderr": "",
    }
    if compile.returncode != 0:
        return record
    exe = run([str(bin_path)])
    record["run_exit"] = exe.returncode
    record["stdout"] = exe.stdout
    record["stderr"] = exe.stderr[-4000:]
    return record


def normalize(record: dict) -> dict:
    return {
        "id": record["id"],
        "source": record["source"],
        "compile_exit": record["compile_exit"],
        "run_exit": record["run_exit"],
        "stdout": record["stdout"],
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
    try:
        ghc = resolve_oracle_ghc(override=_ghc_override(args.ghc))
    except OracleGhcError as exc:
        print(str(exc), file=sys.stderr)
        print(f"native oracle GHC is only the compiler bound by {MANIFEST}", file=sys.stderr)
        return 2
    out_dir = ROOT / ".cache/oracle-smoke"
    out_dir.mkdir(parents=True, exist_ok=True)
    sources = sorted(SRC.glob("*.hs"))
    if not sources:
        print("no oracle sources", file=sys.stderr)
        return 2
    # Note [B3 oracle-smoke single-pass cases]: both the
    # ``--write-expected`` payload and the check-path ``got`` previously
    # built a full-record list and then re-traversed it through
    # ``normalize``; neither path reads the un-normalized fields, so
    # each case is smoked and normalized in one pass with no
    # intermediate list. Payloads and messages are unchanged.
    expected_path = EXPECTED / "smoke.json"
    if args.write_expected:
        EXPECTED.mkdir(parents=True, exist_ok=True)
        version = run([str(ghc), "--version"]).stdout.strip()
        payload = {
            "profile_id": "stable-ghc-9.14",
            "ghc_rev": "2c2ebfa8a18a017f023d3681efc98e6731281abd",
            "compiler_version": version,
            "cases": [normalize(smoke_one(ghc, hs, out_dir)) for hs in sources],
        }
        expected_path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
        print(f"wrote {expected_path}")
        return 0
    if not expected_path.is_file():
        print(f"missing {expected_path}; run with --write-expected after a trusted native build", file=sys.stderr)
        return 2
    expected = json.loads(expected_path.read_text(encoding="utf-8"))
    got = [normalize(smoke_one(ghc, hs, out_dir)) for hs in sources]
    if expected.get("profile_id") != "stable-ghc-9.14":
        print("oracle expected profile_id mismatch", file=sys.stderr)
        return 1
    if got != expected.get("cases"):
        print("oracle smoke mismatch", file=sys.stderr)
        print(json.dumps({"expected": expected.get("cases"), "got": got}, indent=2), file=sys.stderr)
        return 1
    print(f"oracle smoke passed ({len(got)} cases)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
