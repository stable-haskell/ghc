#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Capture or check Goal 0006's expected outputs from the oracle alone.

Same protocol as `scripts/goal0005_expected.py` (native `ghc` from
`artifacts/native-ghc/manifest.json`, sandbox launch, refuse-before-overwrite),
but over `oracle/0006/corpus/` for positive programs whose `CATEGORY` starts
with `L` (lazy/application corpus).

  --write [PROGRAM...]  record `oracle/0006/expected/<P><level>.out`
  --check [PROGRAM...]  rebuild and compare with the recorded outputs

Run inside `nix develop`.
"""
from __future__ import annotations

import argparse
import json
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import jvm_sandbox  # noqa: E402
from agent_env import sanitize_env  # noqa: E402
import procgroup  # noqa: E402

ROOT = Path(__file__).resolve().parents[1]
CORPUS = ROOT / "oracle" / "0006" / "corpus"
EXPECTED = ROOT / "oracle" / "0006" / "expected"
LEVELS = ("-O0", "-O1")
TIMEOUT = 600
ARGS_RE = re.compile(r"-?(0|[1-9][0-9]*)")
PRAGMA_RE = re.compile(r"\{-#\s*OPTIONS(_GHC)?\b", re.I)
INT64 = (-(2 ** 63), 2 ** 63 - 1)


# Note [B3 oracle bind-once]
# `native_run` calls `oracle_ghc` once per program per level, and the old
# form re-read and re-parsed `manifest.json` every time. The manifest is a
# frozen input within a run, so the resolved path is bound once.
_ORACLE_GHC: Path | None = None


def oracle_ghc() -> Path:
    global _ORACLE_GHC
    if _ORACLE_GHC is None:
        path = json.loads((ROOT / "artifacts" / "native-ghc" / "manifest.json").read_text(encoding="utf-8"))["nix_output_path"]
        _ORACLE_GHC = Path(path) / "bin" / "ghc"
    return _ORACLE_GHC


def category(p: Path) -> str:
    return (p / "CATEGORY").read_text(encoding="utf-8").strip() if (p / "CATEGORY").is_file() else ""


def corpus_dirs() -> list[Path]:
    return sorted(q for q in CORPUS.iterdir() if q.is_dir()) if CORPUS.is_dir() else []


def positive_programs() -> list[Path]:
    return [p for p in corpus_dirs() if category(p).startswith("L")]


def admission_errors(program: Path) -> list[str]:
    # Note [B3 precompiled admission scan]
    # ARGS_RE/PRAGMA_RE are compiled once at module level and never inside
    # the per-file loop; binding the matchers to locals skips a global
    # lookup per source file. One pass over the sources, errors appended in
    # sorted filename order, exactly as before.
    fullmatch = ARGS_RE.fullmatch
    pragma_search = PRAGMA_RE.search
    errors = []
    args_file = program / "ARGS"
    text = args_file.read_text(encoding="utf-8").strip() if args_file.is_file() else ""
    if not fullmatch(text) or not INT64[0] <= int(text) <= INT64[1]:
        errors.append(f"{program.name}: ARGS {text!r} is not a signed 64-bit decimal integer")
    for src in sorted(program.glob("*.hs")):
        if src.name != "Main.hs" and pragma_search(src.read_text(encoding="utf-8", errors="replace")):
            errors.append(f"{program.name}: {src.name} carries an OPTIONS pragma")
    return errors


def native_run(program: Path, level: str):
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        for src in program.glob("*.hs"):
            shutil.copy(src, work / src.name)
        build = procgroup.run([str(oracle_ghc()), "--make", level, "-threaded", "-outputdir", "out", "-o", "prog", "Main.hs"],
                              cwd=work, timeout=TIMEOUT, env=sanitize_env())
        if build.returncode != 0:
            raise RuntimeError(f"{program.name} {level}: oracle build failed:\n{build.stderr}")
        arg = (program / "ARGS").read_text(encoding="utf-8").strip()
        prog = work / "prog"
        record = jvm_sandbox.launch([str(prog), arg], readable=jvm_sandbox.native_inputs(prog), timeout=TIMEOUT,
                                    cpu_seconds=4 * TIMEOUT, jdk=None)
        if record.ended is not None:
            raise RuntimeError(f"{program.name} {level}: native run ended by the {record.ended}")
        return subprocess.CompletedProcess([str(prog), arg], record.status, record.stdout, record.stderr)


def native_output(program: Path, level: str) -> bytes:
    run = native_run(program, level)
    if run.returncode != 0:
        raise RuntimeError(f"{program.name} {level}: native run exited {run.returncode}")
    return run.stdout


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--write", action="store_true")
    mode.add_argument("--check", action="store_true")
    parser.add_argument("programs", nargs="*", metavar="PROGRAM", help="only these positive programs")
    args = parser.parse_args()
    programs = positive_programs()
    if not programs:
        print("no positive programs found", file=sys.stderr)
        return 1
    by_name = {p.name: p for p in programs}
    unknown = [n for n in args.programs if n not in by_name]
    for n in unknown:
        print(f"{n} is not a positive program in {CORPUS.relative_to(ROOT)}", file=sys.stderr)
    if unknown:
        return 1
    # See Note [B3 precompiled admission scan]: one pass, locally bound.
    check = admission_errors
    errors = [e for p in programs for e in check(p)]
    for e in errors:
        print(e, file=sys.stderr)
    if errors:
        return 1
    EXPECTED.mkdir(parents=True, exist_ok=True)
    selected = [by_name[n] for n in dict.fromkeys(args.programs)] or programs
    targets = [(p, level, EXPECTED / f"{p.name}{level}.out") for p in selected for level in LEVELS]
    if args.write:
        frozen = [t for _, _, t in targets if t.exists()]
        for t in frozen:
            print(f"refusing to replace {t.relative_to(ROOT)}", file=sys.stderr)
        if frozen:
            return 1
    failed = 0
    for program, level, target in targets:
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
