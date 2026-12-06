#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Capture or check the Goal 0022 corpus's expected outputs.

Expected outputs come only from the oracle `ghc` binary bound in
`artifacts/native-ghc/manifest.json`. For each positive program
`oracle/0022/corpus/Sxx*/` and each level (-O0, -O1), this copies the
program's sources to a scratch directory, builds its native harness
`Main.hs` with `ghc --make <level>` and no other flags, runs it with `ARGS`,
and takes its standard output.

  --write  record `oracle/0022/expected/<Id><level>.out`; refuses to replace
           a file that already exists, because expected outputs are
           protected once frozen.
  --check  compare fresh outputs with the recorded ones; exit 1 on a
           difference.

Run inside `nix develop`, which puts the C toolchain the oracle names on PATH.
"""
from __future__ import annotations

import argparse
import json
import shutil
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

ROOT = Path(__file__).resolve().parents[1]
CORPUS = ROOT / "oracle" / "0022" / "corpus"
EXPECTED = ROOT / "oracle" / "0022" / "expected"
LEVELS = ("-O0", "-O1")
TIMEOUT = 600


# Note [B3 oracle bind-once]
# `native_output` calls `oracle_ghc` once per program per level, and the old
# form re-read and re-parsed `manifest.json` every time. The manifest is a
# frozen input within a run, so the resolved path is bound once.
_ORACLE_GHC: Path | None = None


def oracle_ghc() -> Path:
    global _ORACLE_GHC
    if _ORACLE_GHC is None:
        path = json.loads((ROOT / "artifacts" / "native-ghc" / "manifest.json").read_text(encoding="utf-8"))["nix_output_path"]
        _ORACLE_GHC = Path(path) / "bin" / "ghc"
    return _ORACLE_GHC


def native_output(program: Path, level: str) -> bytes:
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        for src in program.glob("*.hs"):
            shutil.copy(src, work / src.name)
        build = procgroup.run([str(oracle_ghc()), "--make", level, "-threaded", "-outputdir", "out", "-o", "prog", "Main.hs"],
                              cwd=work, timeout=TIMEOUT)
        if build.returncode != 0:
            raise RuntimeError(f"{program.name} {level}: oracle build failed:\n{build.stderr}")
        arg = (program / "ARGS").read_text(encoding="utf-8").strip()
        run = procgroup.run([str(work / "prog"), arg], cwd=work, timeout=TIMEOUT, text=False)
        if run.returncode != 0:
            raise RuntimeError(f"{program.name} {level}: native run exited {run.returncode}")
        return run.stdout


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--write", action="store_true")
    mode.add_argument("--check", action="store_true")
    args = parser.parse_args()
    programs = sorted(p for p in CORPUS.iterdir() if p.is_dir() and p.name.startswith("S"))
    if not programs:
        print("no positive programs found", file=sys.stderr)
        return 1
    failed = 0
    EXPECTED.mkdir(parents=True, exist_ok=True)
    if args.write:
        # Refuse before writing anything: a partial capture would leave some
        # new outputs beside the frozen ones (review of c6d5c74d, L7).
        frozen = [EXPECTED / f"{p.name}{level}.out" for p in programs for level in LEVELS]
        frozen = [t for t in frozen if t.exists()]
        for target in frozen:
            print(f"refusing to replace {target.relative_to(ROOT)}", file=sys.stderr)
        if frozen:
            return 1
    for program in programs:
        for level in LEVELS:
            target = EXPECTED / f"{program.name}{level}.out"
            out = native_output(program, level)
            if args.write:
                target.write_bytes(out)
                print(f"{target.relative_to(ROOT)}: {out.decode().strip()}")
            else:
                recorded = target.read_bytes() if target.exists() else None
                ok = recorded == out
                failed += not ok
                print(f"{program.name} {level}: {'same' if ok else 'DIFFERENT'} ({out.decode().strip()})")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
