#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Apply replayable ByteArray mutants; assert each goes RED on corpus probe.

Each patch under scripts/bytearray_mutations/<name>.patch is applied into
BUILD_ROOT/mutants/bytearray/<name>, built with host javac, and run against
ghcjvm.rts.ByteArrayCorpusProbe. The probe must exit non-zero and print
BYTEARRAY-CORPUS-PROBE: RED. Production sources are never modified.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
PATCH_DIR = ROOT / "scripts" / "bytearray_mutations"

# name -> which fingerprint line must show DIFFERENT (documentation / needle)
MUTANTS: dict[str, str] = {
    "float-noop": "leWidths=",
    "float-width-8": "leWidths=",
    "float-width-2": "leWidths=",
    "double-noop": "leWidths=",
    "as-word16-be": "leWidths=",
    "as-word16-scaled-off": "leWidths=",
    "int16-width-1": "leWidths=",
    "int16-be": "leWidths=",
    "compare-signed": "compare=",
    "compare-ignore-off": "compare=",
    "char-4byte": "char=",
}


def build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        p = Path(raw)
        if not p.is_absolute():
            p = ROOT / p
        return p.resolve()
    return (ROOT / ".build").resolve()


def java_tool(name: str) -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / name)
    return name


def compile_tree(mut_root: Path, out_rts: Path, out_test: Path) -> None:
    javac = java_tool("javac")
    srcs = sorted((mut_root / "jvm/rts/src").rglob("*.java"))
    tests = sorted((mut_root / "jvm/rts/test").rglob("*.java"))
    if not srcs or not tests:
        raise SystemExit(f"missing sources under {mut_root}")
    if out_rts.exists():
        shutil.rmtree(out_rts)
    if out_test.exists():
        shutil.rmtree(out_test)
    out_rts.mkdir(parents=True, exist_ok=True)
    out_test.mkdir(parents=True, exist_ok=True)
    subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror", "-d", str(out_rts), *map(str, srcs)],
        check=True,
        cwd=mut_root,
    )
    subprocess.run(
        [
            javac,
            "--release",
            "25",
            "-Xlint:all",
            "-Werror",
            "-cp",
            str(out_rts),
            "-d",
            str(out_test),
            *map(str, tests),
        ],
        check=True,
        cwd=mut_root,
    )


def run_one(name: str, needle: str, evidence: Path | None) -> None:
    patch = PATCH_DIR / f"{name}.patch"
    if not patch.is_file():
        raise SystemExit(f"missing patch {patch}")
    br = build_root()
    mut_root = br / "mutants" / "bytearray" / name
    if mut_root.exists():
        shutil.rmtree(mut_root)
    mut_root.mkdir(parents=True)
    shutil.copytree(ROOT / "jvm" / "rts" / "src", mut_root / "jvm" / "rts" / "src")
    shutil.copytree(ROOT / "jvm" / "rts" / "test", mut_root / "jvm" / "rts" / "test")
    r = subprocess.run(
        ["patch", "-p1", "--forward", "--batch", "-i", str(patch)],
        cwd=mut_root,
        capture_output=True,
        text=True,
    )
    if r.returncode != 0:
        sys.stderr.write(r.stdout + r.stderr)
        raise SystemExit(f"patch failed for {name}")
    out_rts = mut_root / "out-rts"
    out_test = mut_root / "out-test"
    compile_tree(mut_root, out_rts, out_test)
    java = java_tool("java")
    proc = subprocess.run(
        [java, "-cp", f"{out_rts}:{out_test}", "ghcjvm.rts.ByteArrayCorpusProbe"],
        capture_output=True,
        text=True,
    )
    out = (proc.stdout or "") + (proc.stderr or "")
    if evidence is not None:
        evidence.mkdir(parents=True, exist_ok=True)
        (evidence / f"{name}.log").write_text(out)
        (evidence / f"{name}.rc").write_text(str(proc.returncode) + "\n")
        (evidence / f"{name}.verdict").write_text(
            "RED\n" if proc.returncode != 0 else "UNEXPECTED-GREEN\n"
        )
    ok_red = (
        proc.returncode != 0
        and "BYTEARRAY-CORPUS-PROBE: RED" in out
        and "DIFFERENT" in out
        and needle in out
    )
    status = "RED-ok" if ok_red else "UNEXPECTED"
    print(f"### mutation {name} -> rc={proc.returncode} {status}")
    if not ok_red:
        sys.stderr.write(out)
        raise SystemExit(
            f"mutation {name}: expected RED with DIFFERENT and needle {needle!r}"
        )


def main(argv: list[str]) -> int:
    evidence: Path | None = None
    names = list(MUTANTS)
    args = argv[1:]
    while args:
        if args[0] == "--evidence" and len(args) >= 2:
            evidence = Path(args[1])
            if not evidence.is_absolute():
                evidence = ROOT / evidence
            args = args[2:]
        elif args[0] == "--only" and len(args) >= 2:
            names = [args[1]]
            args = args[2:]
        else:
            raise SystemExit(
                "usage: bytearray_mutation_check.py [--evidence DIR] [--only NAME]"
            )
    for name in names:
        if name not in MUTANTS:
            raise SystemExit(f"unknown mutant {name}; known={sorted(MUTANTS)}")
        run_one(name, MUTANTS[name], evidence)
    print(f"bytearray-mutation-check: {len(names)} mutants RED")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
