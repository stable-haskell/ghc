#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Capture or check Goal 0005's expected outputs from the oracle alone.

docs/testing/GOAL-0005-FREEZE.md §7.1 and §7.4. Expected outputs come only
from the oracle `ghc` binary bound in `artifacts/native-ghc/manifest.json`.
For each positive program `oracle/0005/corpus/<P>/` (one whose `CATEGORY`
starts with `P`) and each level, this copies the program's sources to a
scratch directory, builds its native harness `Main.hs` with `ghc --make
<level>` and no other flag, runs it with `ARGS`, and takes its standard
output.

  --write [PROGRAM...]  record `oracle/0005/expected/<P><level>.out` for
           every positive program, or only for the named ones; refuses before
           building or writing anything if any file it would write already
           exists, because expected outputs are protected once frozen. Naming
           programs is how a later commit adds programs beside frozen outputs.
  --check [PROGRAM...]  rebuild and compare with the recorded outputs; exit 1
           on a difference or a missing file.
  --write-status [CASE...]  for every negative case outside N11, or only the
           named ones, build the harness the same way, run it with `ARGS`, and
           record its exit status, which may be non-zero (for example `raise#`),
           as `oracle/0005/expected/<N><level>.status`, one decimal line; refuses
           before building or writing if any file it would write exists. The
           oracle does not build N11 cases (freeze §7.3).
  --check-status [CASE...]  rebuild and compare with the recorded statuses.

A name that is not a positive program (for --write, --check) or a negative
case outside N11 (for --write-status, --check-status) is refused.

Before any build it checks, for every positive program, named or not: `ARGS` is a decimal
integer in the signed 64-bit range, and no module carries an `OPTIONS` or
`OPTIONS_GHC` pragma (case-insensitive). A native run that does not exit 0
fails the capture.

Run inside `nix develop`, which puts the C toolchain the oracle names on PATH.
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
import jvm_sandbox  # noqa: E402  -- freeze §8: the harness runs in the sandbox
from agent_env import sanitize_env  # noqa: E402  -- the oracle build sees no credentials
import procgroup  # noqa: E402  -- a timeout ends the whole process group

ROOT = Path(__file__).resolve().parents[1]
CORPUS = ROOT / "oracle" / "0005" / "corpus"
EXPECTED = ROOT / "oracle" / "0005" / "expected"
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
    return [p for p in corpus_dirs() if category(p).startswith("P")]


def oracle_negatives() -> list[Path]:
    """The negative cases the oracle builds: every N case outside N11 (freeze §7.3)."""
    return [p for p in corpus_dirs() if category(p).startswith("N") and category(p) != "N11"]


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
    """Build the harness with the oracle and run it once with `ARGS`."""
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


def native_status(program: Path, level: str) -> bytes:
    return f"{native_run(program, level).returncode}\n".encode()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--write", action="store_true")
    mode.add_argument("--check", action="store_true")
    mode.add_argument("--write-status", action="store_true")
    mode.add_argument("--check-status", action="store_true")
    parser.add_argument("programs", nargs="*", metavar="PROGRAM", help="only these positive programs")
    args = parser.parse_args()
    status = args.write_status or args.check_status
    programs = oracle_negatives() if status else positive_programs()
    kind = "a negative case outside N11" if status else "a positive program"
    if not programs:
        print(f"no {'negative cases' if status else 'positive programs'} found", file=sys.stderr)
        return 1
    by_name = {p.name: p for p in programs}
    unknown = [n for n in args.programs if n not in by_name]
    for n in unknown:
        print(f"{n} is not {kind} in {CORPUS.relative_to(ROOT)}", file=sys.stderr)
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
    suffix = ".status" if status else ".out"
    targets = [(p, level, EXPECTED / f"{p.name}{level}{suffix}") for p in selected for level in LEVELS]
    writing = args.write or args.write_status
    if writing:
        frozen = [t for _, _, t in targets if t.exists()]
        for t in frozen:
            print(f"refusing to replace {t.relative_to(ROOT)}", file=sys.stderr)
        if frozen:
            return 1
    failed = 0
    for program, level, target in targets:
        out = native_status(program, level) if status else native_output(program, level)
        if writing:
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
