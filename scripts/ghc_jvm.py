#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""ghc_jvm: the Goal 0022 driver (ADR 0010-0012).

  ghc_jvm.py build --out DIR --entry Module.name [-O0|-O1] [--timeout SECONDS]
                   [--initial-unique N] [--unique-increment N] MODULE.hs...
  ghc_jvm.py run [LAUNCHER-OPTIONS] PROGRAM.jar Module.name N [--jvm OPTION]...

`build` runs, in order: the frontend (`.build/frontend`), the JSTG v2
validator (`jstg2`), the compiler (`.build/jvm/ghc-jvm-compiler.jar`), and a
link check of the entry (`ghcjvm.rts.Main --link-only`). It writes
`DIR/program.jar` only when every step succeeds. On any failure, a timeout
included, no `program.jar`, `program.jar.building` or
`program.jar.building.tmp` remains. There is no way to skip the validator.
Each step has a wall-clock limit (`--timeout`, default 1800 seconds); a step
that exceeds it is killed with its whole process group. `--initial-unique` and
`--unique-increment` pass `-dinitial-unique` and `-dunique-increment` to the
frontend, for the determinism builds (Goal 0005 freeze §10).

`run` starts the launcher on a built program. LAUNCHER-OPTIONS are passed
through (`--stack-limit`, `--fuel`, `--check-live-extent`, `--stats`);
`--jvm OPTION` adds a JVM option such as `-Xss256k`.

Exit status of `build`: 0 success; 1 frontend failed; 2 usage; 3 the
validator refused a document; 4 the compiler failed; 5 the link was refused
or the program failed its load checks; 6 a step timed out. `run` launches the
JVM in the sandbox (`scripts/jvm_sandbox.py`, Goal 0005 freeze §8) and exits
with the launcher's status (USAGE.md), 6 if the launcher timed out, or 7 if
its output passed the cap.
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
TIMED_OUT = 6
OUTPUT_CAPPED = 7
RUN_CPU_SECONDS = 4 * TIMEOUT
# `{work}` is the run's work directory, filled in by jvm_sandbox.launch.
RUN_JVM_OPTIONS = ("-XX:-UsePerfData", "-XX:ErrorFile={work}/hs_err_pid%p.log")


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


class StepTimedOut(Exception):
    """A build step exceeded its wall-clock limit; its process group is gone."""


def step(name: str, argv: list[str], cwd: Path, timeout: float) -> subprocess.CompletedProcess:
    """Run one build step. Its output goes to standard error: the validator
    prints its findings on standard output, and a refusal must be visible."""
    try:
        r = procgroup.run(argv, cwd=cwd, timeout=timeout)
    except subprocess.TimeoutExpired:
        print(f"ghc_jvm: {name} timed out after {timeout:g} s", file=sys.stderr)
        raise StepTimedOut(name) from None
    sys.stderr.write(r.stdout)
    sys.stderr.write(r.stderr)
    return r


def build(args: argparse.Namespace) -> int:
    """Run the steps; on any failure remove every partial JAR."""
    out = Path(args.out).resolve()
    partial = [out / "program.jar", out / "program.jar.building", out / "program.jar.building.tmp"]
    for p in partial:
        p.unlink(missing_ok=True)
    try:
        status = build_steps(args, out)
    except StepTimedOut:
        status = TIMED_OUT
    if status != 0:
        for p in partial:
            p.unlink(missing_ok=True)
    return status


def build_steps(args: argparse.Namespace, out: Path) -> int:
    jar = out / "program.jar"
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
    uniques = [f"-dinitial-unique={args.initial_unique}"] if args.initial_unique is not None else []
    uniques += [f"-dunique-increment={args.unique_increment}"] if args.unique_increment is not None else []
    fe = step("frontend", [str(FRONTEND), "--jstg-out", str(jstg), args.opt, *uniques, "-no-link",
                           "-outputdir", str(out / "ghc"), *names], src, args.timeout)
    if fe.returncode != 0:
        return 1
    docs = sorted(str(p) for p in jstg.glob("*.jstg.json"))
    v = step("validator", [sys.executable, "-m", "jstg2", *docs], ROOT, args.timeout)
    if v.returncode != 0:
        return 3
    tmp = out / "program.jar.building"
    classpath = os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)])
    c = step("compiler", [java(), "-Xmx1g", "-cp", classpath, "ghcjvm.compiler.Main", "--jar", str(tmp), *docs], ROOT,
             args.timeout)
    if c.returncode != 0:
        return 4
    link = step("link", [java(), "-Xmx1g", "-cp", str(RTS_JAR), "ghcjvm.rts.Main", "--link-only", str(tmp), args.entry, "0"], ROOT,
                args.timeout)
    if link.returncode != 0:
        return 5
    tmp.rename(jar)
    return 0


def sandbox():
    """scripts/jvm_sandbox.py, imported only to launch a program: a copy of this
    script that only builds (the stub roots in tests/e2e) runs without it."""
    import jvm_sandbox

    return jvm_sandbox


def java_path() -> Path:
    return Path(shutil.which(java()) or java()).resolve()


def launch(classpath: list[Path], main: str, jvm_opts: list[str], args: list[str], inputs: list[Path],
           **controls) -> jvm_sandbox.Record:
    """Launch a JVM in the sandbox: every run of a generated program, and the §8 probe.

    Only `classpath`, `main`, `args` and `inputs` differ between them. `controls`
    passes `timeout`, `cpu_seconds` and the control-only arguments of
    `jvm_sandbox.launch`.
    """
    exe = java_path()
    return sandbox().launch(
        [str(exe), *RUN_JVM_OPTIONS, *jvm_opts, "-cp", os.pathsep.join(map(str, classpath)), main, *args],
        readable=[*classpath, *inputs], timeout=controls.pop("timeout", TIMEOUT),
        cpu_seconds=controls.pop("cpu_seconds", RUN_CPU_SECONDS), jdk=exe.parent.parent, **controls)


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
    record = launch([RTS_JAR], "ghcjvm.rts.Main", jvm_opts, launcher, [Path(a) for a in launcher if a.endswith(".jar")])
    sys.stdout.buffer.write(record.stdout)
    sys.stdout.buffer.flush()
    sys.stderr.buffer.write(record.stderr)
    if record.fatal_error_report is not None:
        sys.stderr.buffer.write(b"ghc_jvm: the JVM wrote a fatal error report:\n" + record.fatal_error_report.encode())
    sys.stderr.buffer.flush()
    if record.ended == "timeout":
        print(f"ghc_jvm: the launcher timed out after {TIMEOUT} s", file=sys.stderr)
        return TIMED_OUT
    if record.ended == "output cap":
        print(f"ghc_jvm: the launcher's output passed {sandbox().OUTPUT_CAP} bytes on one stream", file=sys.stderr)
        return OUTPUT_CAPPED
    return record.status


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
    parser.add_argument("--timeout", type=float, default=TIMEOUT, help="wall-clock seconds per step")
    parser.add_argument("--initial-unique", type=int, help="pass -dinitial-unique=N to the frontend")
    parser.add_argument("--unique-increment", type=int, help="pass -dunique-increment=N to the frontend")
    parser.add_argument("modules", nargs="+")
    args = parser.parse_args()
    args.opt = args.opt or "-O0"
    return build(args)


if __name__ == "__main__":
    sys.exit(main())
