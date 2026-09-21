#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W1.14 Addr family mutant: plusAddr that ignores the delta must fail MemCheck.

Scratch-only mutation of Addr.plus; requires FAIL native-plus.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MUTANT = "addr-plus-ignored"
FAIL_NEEDLE = "FAIL native-plus"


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
    shutil.copytree(ROOT / "jvm" / "rts" / "src", mut_root / "jvm" / "rts" / "src")
    shutil.copytree(ROOT / "jvm" / "rts" / "test", mut_root / "jvm" / "rts" / "test")

    addr = mut_root / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Addr.java"
    text = addr.read_text(encoding="utf-8")
    old = """  public Addr plus(long bytes) {
    if (profile == Profile.NATIVE) {
      requireOpenOwner();
      return new Addr(Profile.NATIVE, token + bytes, owner);
    }
    return new Addr(Profile.PURE, token + bytes, null);
  }"""
    new = """  public Addr plus(long bytes) {
    // MUTANT: ignore delta
    if (profile == Profile.NATIVE) {
      requireOpenOwner();
      return new Addr(Profile.NATIVE, token, owner);
    }
    return new Addr(Profile.PURE, token, null);
  }"""
    if old not in text:
        print("mutant setup: Addr.plus block missing", file=sys.stderr)
        return 2
    addr.write_text(text.replace(old, new, 1), encoding="utf-8")

    out_rts = mut_root / "out-rts"
    out_test = mut_root / "out-test"
    out_rts.mkdir()
    out_test.mkdir()
    javac = java_tool("javac")
    srcs = sorted((mut_root / "jvm" / "rts" / "src").rglob("*.java"))
    tests = sorted((mut_root / "jvm" / "rts" / "test").rglob("*.java"))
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
