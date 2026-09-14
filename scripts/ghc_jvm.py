#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""ghc_jvm: the Goal 0022 driver (ADR 0010-0012).

  ghc_jvm.py build --out DIR --entry Module.name [-O0|-O1] MODULE.hs...
  ghc_jvm.py run [LAUNCHER-OPTIONS] PROGRAM.jar Module.name N [--jvm OPTION]...

`build` runs, in order: the frontend (`.build/frontend`), the JSTG v2
validator (`jstg2`), the compiler (`.build/jvm/ghc-jvm-compiler.jar`), and a
link check of the entry (`ghcjvm.rts.Main --link-only`). It writes
`DIR/program.jar` only when every step succeeds; on any failure no JAR
remains. There is no way to skip the validator.

`run` starts the launcher on a built program. LAUNCHER-OPTIONS are passed
through (`--stack-limit`, `--fuel`, `--check-live-extent`, `--stats`);
`--jvm OPTION` adds a JVM option such as `-Xss256k`.

Exit status of `build`: 0 success; 1 frontend failed; 2 usage; 3 the
validator refused a document; 4 the compiler failed; 5 the link was refused
or the program failed its load checks. `run` exits with the launcher's
status (USAGE.md).
"""
from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

ROOT = Path(__file__).resolve().parents[1]
FRONTEND =ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
TIMEOUT = 1800


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def step(name: str, argv: list[str], cwd: Path) -> subprocess.CompletedProcess:
    """Run one build step. Its output goes to standard error: the validator
    prints its findings on standard output, and a refusal must be visible."""
    r = procgroup.run(argv, cwd=cwd, timeout=TIMEOUT)
    sys.stderr.write(r.stdout)
    sys.stderr.write(r.stderr)
    return r


def build(args: argparse.Namespace) -> int:
    out = Path(args.out).resolve()
    jar = out / "program.jar"
    if jar.exists():
        jar.unlink()
    for tool in (FRONTEND, COMPILER_JAR, RTS_JAR):
        if not tool.exists():
            print(f"ghc_jvm: {tool} is missing; run `make frontend jvm`", file=sys.stderr)
            return 2
    src = out / "src"
    jstg = out / "jstg"
    shutil.rmtree(src, ignore_errors=True)
    shutil.rmtree(jstg, ignore_errors=True)
    src.mkdir(parents=True)
    names = []
    for m in args.modules:
        p = Path(m)
        shutil.copy(p, src / p.name)
        names.append(p.name)
    fe = step("frontend", [str(FRONTEND), "--jstg-out", str(jstg), args.opt, "-no-link",
                           "-outputdir", str(out / "ghc"), *names], src)
    if fe.returncode != 0:
        return 1
    docs = sorted(str(p) for p in jstg.glob("*.jstg.json"))
    v = step("validator", [sys.executable, "-m", "jstg2", *docs], ROOT)
    if v.returncode != 0:
        return 3
    tmp = out / "program.jar.building"
    classpath = os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)])
    c = step("compiler", [java(), "-Xmx1g", "-cp", classpath, "ghcjvm.compiler.Main", "--jar", str(tmp), *docs], ROOT)
    if c.returncode != 0:
        tmp.unlink(missing_ok=True)
        return 4
    link = step("link", [java(), "-Xmx1g", "-cp", str(RTS_JAR), "ghcjvm.rts.Main", "--link-only", str(tmp), args.entry, "0"], ROOT)
    if link.returncode != 0:
        tmp.unlink(missing_ok=True)
        return 5
    tmp.rename(jar)
    return 0


def run(rest: list[str]) -> int:
    jvm_opts = []
    launcher = []
    it = iter(rest)
    for a in it:
        if a == "--jvm":
            opt = next(it, None)
            if opt is None:
                print("ghc_jvm: --jvm needs a JVM option", file=sys.stderr)
                return 2
            jvm_opts.append(opt)
        else:
            launcher.append(a)
    if not RTS_JAR.exists():
        print(f"ghc_jvm: {RTS_JAR} is missing; run `make jvm`", file=sys.stderr)
        return 2
    return procgroup.run([java(), *jvm_opts, "-cp", str(RTS_JAR), "ghcjvm.rts.Main", *launcher], timeout=TIMEOUT,
                         capture_output=False).returncode


def main() -> int:
    if len(sys.argv) >= 2 and sys.argv[1] == "run":
        return run(sys.argv[2:])
    parser = argparse.ArgumentParser(prog="ghc_jvm.py build")
    parser.add_argument("command", choices=["build"])
    parser.add_argument("--out", required=True)
    parser.add_argument("--entry", required=True)
    level = parser.add_mutually_exclusive_group()
    level.add_argument("-O0", dest="opt", action="store_const", const="-O0")
    level.add_argument("-O1", dest="opt", action="store_const", const="-O1")
    parser.add_argument("modules", nargs="+")
    args = parser.parse_args()
    args.opt = args.opt or "-O0"
    return build(args)


if __name__ == "__main__":
    sys.exit(main())
