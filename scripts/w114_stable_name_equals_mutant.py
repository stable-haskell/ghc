#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W1.14 Addr family mutant: StableName keyed by equals must fail MemCheck.

Applies a surgical equals-key regression into a scratch copy of StableTable,
rebuilds RTS+MemCheck under BUILD_ROOT/mutants/stable-name-equals-key, and
requires MemCheck to exit non-zero with FAIL sname-eq-payload-diff-id.
Production sources are never modified.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MUTANT = "stable-name-equals-key"
FAIL_NEEDLE = "FAIL sname-eq-payload-diff-id"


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


def main() -> int:
    br = build_root()
    mut_root = br / "mutants" / MUTANT
    if mut_root.exists():
        shutil.rmtree(mut_root)
    mut_root.mkdir(parents=True)
    src_rts = ROOT / "jvm" / "rts" / "src"
    src_test = ROOT / "jvm" / "rts" / "test"
    dst_rts = mut_root / "jvm" / "rts" / "src"
    dst_test = mut_root / "jvm" / "rts" / "test"
    shutil.copytree(src_rts, dst_rts)
    shutil.copytree(src_test, dst_test)

    stable = dst_rts / "ghcjvm" / "rts" / "StableTable.java"
    text = stable.read_text(encoding="utf-8")
    if "class IdKey" not in text:
        print("mutant setup: IdKey missing in StableTable", file=sys.stderr)
        return 2

    # MUTANT: ConcurrentHashMap keyed by Object.equals (pre-MM-3).
    text = text.replace(
        "private final ConcurrentHashMap<IdKey, StableName> names = new ConcurrentHashMap<>();",
        "private final ConcurrentHashMap<Object, StableName> names = new ConcurrentHashMap<>();",
        1,
    )
    text = text.replace(
        "return names.computeIfAbsent(\n"
        "        new IdKey(referent), k -> new StableName(next.getAndIncrement(), k.obj));",
        "return names.computeIfAbsent(\n"
        "        referent, r -> new StableName(next.getAndIncrement(), r));",
        1,
    )
    stable.write_text(text, encoding="utf-8")

    out_rts = mut_root / "out-rts"
    out_test = mut_root / "out-test"
    out_rts.mkdir()
    out_test.mkdir()
    javac = java_tool("javac")
    srcs = sorted(dst_rts.rglob("*.java"))
    tests = sorted(dst_test.rglob("*.java"))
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
    java = java_tool("java")
    cp = os.pathsep.join([str(out_rts), str(out_test)])
    r = subprocess.run(
        [java, "-Xmx1g", "-cp", cp, "ghcjvm.rts.MemCheck"],
        cwd=mut_root,
        capture_output=True,
        text=True,
    )
    out = r.stdout + r.stderr
    print(out)
    if r.returncode == 0:
        print(f"MUTANT {MUTANT}: expected non-zero exit (RED), got 0", file=sys.stderr)
        return 1
    if FAIL_NEEDLE not in out:
        print(f"MUTANT {MUTANT}: missing needle {FAIL_NEEDLE!r}", file=sys.stderr)
        return 1
    print(f"MUTANT {MUTANT}: RED as required ({FAIL_NEEDLE})")
    return 0


if __name__ == "__main__":
    sys.exit(main())
