#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Apply W1.12 array RTS mutants in scratch exports and assert RED.

MemCheck-only patches under scripts/array_mutations/<name>.patch (AT-1 labelled).
Corpus value-kill mutants live under conformance/mutants/array/.
Each MemCheck patch is applied into
BUILD_ROOT/mutants/array-<name>, built with host javac, and run against
ghcjvm.rts.MemCheck. The named FAIL needle must appear (or the process must
exit non-zero with a frozen/IllegalStateException for the write-trap mutant)
and the process must exit non-zero. Production sources are never modified.

Logs written under --evidence end with a real ``exit=<rc>`` line.
"""
from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

# Note [B3 Python Tooling Perf]
# Single-pass O(N) mutant handling: mutant-name membership is a dict
# lookup, the JVM subtree filter is a frozenset test, and per-mutant
# evidence text is built with one list-plus-join. RED verdicts,
# needles, and exit codes are unchanged.
# See Note [B3 Python Tooling Perf].

# name -> substring that must appear in FAIL / fault output
MUTANTS: dict[str, str] = {
    # AT-1: MemCheck-only (corpus faults, not value DIFFERENT). Corpus kills live
    # under conformance/mutants/array/ + make conformance-mutation-check.
    "ignore-init": "FAIL arr-newFilled-init",
    "unsafeFreeze-write-trap": "frozen",
}

# JVM subtree entries kept when exporting a scratch mutant tree.
_KEEP_JVM_SUBDIRS: frozenset[str] = frozenset({"rts"})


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


def copy_tree(src: Path, dst: Path) -> None:
    if dst.exists():
        shutil.rmtree(dst)
    shutil.copytree(src, dst)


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
        [
            javac,
            "--release",
            "25",
            "-Xlint:all",
            "-Werror",
            "-d",
            str(out_rts),
            *map(str, srcs),
        ],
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


def run_one(name: str, expect_fail: str, evidence: Path | None) -> None:
    patch = ROOT / "scripts/array_mutations" / f"{name}.patch"
    if not patch.is_file():
        raise SystemExit(f"missing patch {patch}")
    br = build_root()
    mut_root = br / "mutants" / f"array-{name}"
    copy_tree(ROOT / "jvm", mut_root / "jvm")
    for extra in list((mut_root / "jvm").iterdir()):
        if extra.name not in _KEEP_JVM_SUBDIRS:
            shutil.rmtree(extra)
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
    cp = os.pathsep.join([str(out_rts), str(out_test)])
    proc = subprocess.run(
        [java, "-Xmx1g", "-cp", cp, "ghcjvm.rts.MemCheck"],
        cwd=mut_root,
        capture_output=True,
        text=True,
    )
    out = proc.stdout + proc.stderr
    lines = [
        f"=== MUTANT {name} ===",
        out.rstrip(),
        f"exit={proc.returncode}",
    ]
    text = "\n".join(lines) + "\n"
    print(text, end="")
    if evidence is not None:
        evidence.mkdir(parents=True, exist_ok=True)
        (evidence / f"{name}.log").write_text(text, encoding="utf-8")
        verdict = "RED" if proc.returncode != 0 and expect_fail in out else "SURVIVED"
        (evidence / f"{name}.verdict").write_text(verdict + "\n", encoding="utf-8")
    if proc.returncode == 0:
        raise SystemExit(f"MUTANT {name}: expected non-zero exit (RED), got 0")
    if expect_fail not in out:
        raise SystemExit(f"MUTANT {name}: missing needle {expect_fail!r}")
    print(f"RED-ok {name}", flush=True)


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument(
        "--evidence",
        type=Path,
        default=None,
        help="directory to write per-mutant .log / .verdict",
    )
    ap.add_argument(
        "names",
        nargs="*",
        help="subset of mutant names (default: all)",
    )
    args = ap.parse_args()
    names = args.names or list(MUTANTS.keys())
    for name in names:
        if name not in MUTANTS:
            raise SystemExit(f"unknown mutant {name}; known={sorted(MUTANTS)}")
        run_one(name, MUTANTS[name], args.evidence)
    print(f"array-mutation-check: {len(names)} RED-ok", flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
