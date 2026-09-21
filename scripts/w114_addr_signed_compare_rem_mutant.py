#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W1.14-r2 mutant: signed Addr compares/rem must fail MemCheck unsigned probes.

Scratch-only mutation of Addr.gt/lt/rem back to signed < / %; requires
FAIL unsigned-gt-neg1-null (and typically unsigned-rem-neg8-5).
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MUTANT = "addr-signed-compare-rem"
FAIL_NEEDLE = "FAIL unsigned-gt-neg1-null"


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
    replacements = [
        (
            """  public long rem(long modulus) {
    if (modulus == 0L) {
      throw new IllegalStateException("REFUSED: remAddr# by zero");
    }
    if (profile == Profile.NATIVE) {
      requireOpenOwner();
    }
    return Long.remainderUnsigned(wordBits(), modulus);
  }""",
            """  public long rem(long modulus) {
    // MUTANT: signed remainder of token/offset only
    if (modulus == 0L) {
      throw new IllegalStateException("REFUSED: remAddr# by zero");
    }
    if (profile == Profile.NATIVE) {
      requireOpenOwner();
    }
    return token % modulus;
  }""",
        ),
        (
            """  public boolean lt(Addr other) {
    requireCompatible(other, "ltAddr#");
    return Long.compareUnsigned(wordBits(), other.wordBits()) < 0;
  }""",
            """  public boolean lt(Addr other) {
    // MUTANT: signed compare
    requireCompatible(other, "ltAddr#");
    return token < other.token;
  }""",
        ),
        (
            """  public boolean le(Addr other) {
    requireCompatible(other, "leAddr#");
    return Long.compareUnsigned(wordBits(), other.wordBits()) <= 0;
  }""",
            """  public boolean le(Addr other) {
    requireCompatible(other, "leAddr#");
    return token <= other.token;
  }""",
        ),
        (
            """  public boolean gt(Addr other) {
    requireCompatible(other, "gtAddr#");
    return Long.compareUnsigned(wordBits(), other.wordBits()) > 0;
  }""",
            """  public boolean gt(Addr other) {
    requireCompatible(other, "gtAddr#");
    return token > other.token;
  }""",
        ),
        (
            """  public boolean ge(Addr other) {
    requireCompatible(other, "geAddr#");
    return Long.compareUnsigned(wordBits(), other.wordBits()) >= 0;
  }""",
            """  public boolean ge(Addr other) {
    requireCompatible(other, "geAddr#");
    return token >= other.token;
  }""",
        ),
    ]
    for old, new in replacements:
        if old not in text:
            print("mutant setup: Addr unsigned block missing", file=sys.stderr)
            return 2
        text = text.replace(old, new, 1)
    addr.write_text(text, encoding="utf-8")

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
