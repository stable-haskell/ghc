#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""ghc_jvm: the Goal 0022 driver (ADR 0010-0012).

  ghc_jvm.py build [--io] --out DIR --entry Module.name [-O0|-O1] [--timeout SECONDS]
                   [--initial-unique N] [--unique-increment N] MODULE.hs...
  ghc_jvm.py run [LAUNCHER-OPTIONS] PROGRAM.jar Module.name N [--jvm OPTION]...
  ghc_jvm.py run [LAUNCHER-OPTIONS] --io PROGRAM.jar Module.main [--jvm OPTION]...
  ghc_jvm.py bundle --bundle DIR --entry Module.name [-O0|-O1] --args=N --expected FILE MODULE.hs...
  ghc_jvm.py replay DIR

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
The default entry takes and returns one `Int#`; `build --io` selects the
launcher's existing `IO ()` entry contract instead.

`run` starts the launcher on a built program. LAUNCHER-OPTIONS are passed
through (`--io`, `--stack-limit`, `--fuel`, `--check-live-extent`, `--stats`);
`--jvm OPTION` adds a JVM option such as `-Xss256k`.

Exit status of `build`: 0 success; 1 frontend failed; 2 usage; 3 the
validator refused a document; 4 the compiler failed; 5 the link was refused
or the program failed its load checks; 6 a step timed out. `run` launches the
JVM in the sandbox (`scripts/jvm_sandbox.py`, Goal 0005 freeze §8) and exits
with the launcher's status (USAGE.md), 6 if the launcher timed out, or 7 if
its output passed the cap.

`bundle` builds and runs one program at one level and writes a reproduction
bundle to DIR (Goal 0005 freeze §12): the program's modules, `ARGS`, the
invocation, the argv of every step, the tool and JAR hashes, the sandbox
profile, the JSTG documents, the expected output and the run's output. It
exits 0 when the run matches FILE, 1 when it does not or the build failed, and
2 on usage or a non-empty DIR. `replay` copies a bundle to a fresh directory,
refuses with 2 if a tool's hash differs, rebuilds and reruns from the copy, and
exits 0 when the recorded result reproduces, or 1, naming what differs.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

ROOT = Path(__file__).resolve().parents[1]


def _build_root() -> Path:
    """Absolute BUILD_ROOT. Relative values resolve against the repo root (B3-1).

    The frontend step runs with cwd under a temp tree; a relative tool path
    then breaks argv[0]. Makefile exports an abspath BUILD_ROOT; this mirrors
    that resolution when the env is unset or still relative. A work-package
    tree cannot select another checkout's BUILD_ROOT.
    """
    import build_root_guard  # noqa: E402  -- scripts/ is on sys.path above

    return build_root_guard.resolve_build_root(ROOT)


FRONTEND = _build_root() / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = _build_root() / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = _build_root() / "jvm" / "ghc-jvm-rts.jar"
# Pinned Bouncy Castle provider for the MD5 Fingerprint bridge (Goal 0024).
# A missing -cp entry is ignored by java and a missing readable entry is a
# dead sandbox literal, so this stays unconditional: programs that never
# touch MD5 behave identically with the jar absent.
BCPROV_JAR = _build_root() / "deps" / "bcprov-jdk18on-1.83.jar"
TIMEOUT = 1800
TIMED_OUT = 6
OUTPUT_CAPPED = 7
RUN_CPU_SECONDS = 4 * TIMEOUT
# `{work}` is the run's work directory, filled in by jvm_sandbox.launch.
# `-Xmx1g` is freeze §8's heap bound. Every instrument used to pass it itself, so
# nothing observed the shipped path, which ran with the default maximum heap
# (measured 8192 MB on this host against 1024 MB with the bound). A later
# `--jvm -Xmx...` still wins, because jvm_opts follow these.
RUN_JVM_OPTIONS = ("-XX:-UsePerfData", "-Xmx1g", "-XX:ErrorFile={work}/hs_err_pid%p.log")


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def build_env() -> dict[str, str] | None:
    """The build steps' environment, with credential-shaped variables removed (scripts/agent_env.py).

    A copy of this script without agent_env.py beside it (the stub roots in
    tests/e2e) inherits the environment.
    """
    try:
        from agent_env import sanitize_env
    except ImportError:
        return None
    return sanitize_env()


class StepTimedOut(Exception):
    """A build step exceeded its wall-clock limit; its process group is gone."""


def step(name: str, argv: list[str], cwd: Path, timeout: float) -> subprocess.CompletedProcess:
    """Run one build step. Its output goes to standard error: the validator
    prints its findings on standard output, and a refusal must be visible."""
    try:
        r = procgroup.run(argv, cwd=cwd, timeout=timeout, env=build_env())
    except subprocess.TimeoutExpired:
        print(f"ghc_jvm: {name} timed out after {timeout:g} s", file=sys.stderr)
        raise StepTimedOut(name) from None
    sys.stderr.write(r.stdout)
    sys.stderr.write(r.stderr)
    return r


def noted_step(args: argparse.Namespace, name: str, argv: list[str], cwd: Path) -> subprocess.CompletedProcess:
    """`step`, first noting the argv in `args.steps` when a bundle records the build."""
    steps = getattr(args, "steps", None)
    if steps is not None:
        steps.append({"step": name, "argv": list(argv), "cwd": str(cwd)})
    return step(name, argv, cwd, args.timeout)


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
    fe = noted_step(args, "frontend", [str(FRONTEND), "--jstg-out", str(jstg), args.opt, *uniques, "-no-link",
                                       "-outputdir", str(out / "ghc"), *names], src)
    if fe.returncode != 0:
        return 1
    docs = sorted(str(p) for p in jstg.glob("*.jstg.json"))
    v = noted_step(args, "validator", [sys.executable, "-m", "jstg2", *docs], ROOT)
    if v.returncode != 0:
        return 3
    tmp = out / "program.jar.building"
    classpath = os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR), str(BCPROV_JAR)])
    c = noted_step(args, "compiler", [java(), "-Xmx1g", "-cp", classpath, "ghcjvm.compiler.Main", "--jar", str(tmp),
                                      *docs], ROOT)
    if c.returncode != 0:
        return 4
    entry_args = ["--io", str(tmp), args.entry] if getattr(args, "io", False) else [str(tmp), args.entry, "0"]
    link = noted_step(args, "link", [java(), "-Xmx1g", "-cp", os.pathsep.join([str(RTS_JAR), str(BCPROV_JAR)]),
                                     "ghcjvm.rts.Main", "--link-only",
                                     *entry_args], ROOT)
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
    return sandbox().launch(launch_argv(classpath, main, jvm_opts, args), readable=[*classpath, *inputs],
                            timeout=controls.pop("timeout", TIMEOUT),
                            cpu_seconds=controls.pop("cpu_seconds", RUN_CPU_SECONDS), jdk=exe.parent.parent, **controls)


def launch_argv(classpath: list[Path], main: str, jvm_opts: list[str], args: list[str]) -> list[str]:
    return [str(java_path()), *RUN_JVM_OPTIONS, *jvm_opts, "-cp", os.pathsep.join(map(str, classpath)), main, *args]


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
    # The JVM runs in its own work directory, so a relative JAR path is resolved here.
    launcher = [str(Path(a).resolve()) if a.endswith(".jar") else a for a in launcher]
    try:
        record = launch([RTS_JAR, BCPROV_JAR], "ghcjvm.rts.Main", jvm_opts, launcher, [Path(a) for a in launcher if a.endswith(".jar")])
    except sandbox().UnsafePath as e:
        print(f"ghc_jvm: {e}", file=sys.stderr)
        return 2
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
    return exit_status(record.status)


def exit_status(status: int) -> int:
    """A process status as a shell exit status: a signal-ended JVM gives 128 + the signal number."""
    return 128 - status if status < 0 else status


# ---------------------------------------------------------------- bundles

TOOLS = ("frontend", "validator", "compiler.jar", "rts.jar", "java")


def sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def tool_hashes() -> dict[str, str]:
    """The tools a build and a run use: content hashes, and the JVM's resolved path."""
    validator = hashlib.sha256()
    for p in sorted((ROOT / "jstg2").glob("*.py")):
        if not p.name.startswith("test_"):
            validator.update(p.name.encode() + b"\0" + p.read_bytes() + b"\0")
    return {"frontend": sha256(FRONTEND.resolve().read_bytes()), "validator": validator.hexdigest(),
            "compiler.jar": sha256(COMPILER_JAR.read_bytes()), "rts.jar": sha256(RTS_JAR.read_bytes()),
            "bcprov.jar": sha256(BCPROV_JAR.read_bytes()) if BCPROV_JAR.exists() else "absent",
            "java": str(java_path())}


def placeholders(value, out: Path):
    """`value` (a string or a list of them) with this run's paths named, so bundles compare across directories."""
    if isinstance(value, list):
        return [placeholders(v, out) for v in value]
    exe = java_path()
    marks = [(str(out), "{out}"), (str(ROOT), "{root}"), (str(exe.parent.parent), "{jdk}"), (sys.executable, "{python}")]
    if os.path.isabs(java()):
        marks.append((java(), "{java}"))
    for real, mark in marks:
        value = value.replace(real, mark)
    return value


def reproduce(work: Path, invocation: dict, modules: list[Path]) -> dict:
    """Build and run one program as `bundle` records it."""
    out = (work / "out").resolve()
    args = argparse.Namespace(out=str(out), entry=invocation["entry"], opt=invocation["level"], timeout=TIMEOUT,
                              initial_unique=None, unique_increment=None, modules=[str(m) for m in modules], steps=[])
    built = build(args)
    steps = [{"step": s["step"], "argv": placeholders(s["argv"], out), "cwd": placeholders(s["cwd"], out)} for s in args.steps]
    result = {"status": {"build": built, "run": None, "ended": None}, "stdout": b"", "stderr": b"",
              "jstg": {p.name: p.read_bytes() for p in sorted((out / "jstg").glob("*.jstg.json"))},
              "hashes": tool_hashes(), "steps": steps}
    if built != 0:
        return result
    jar = out / "program.jar"
    launcher = [str(jar), invocation["entry"], invocation["args"]]
    steps.append({"step": "launch", "argv": placeholders(launch_argv([RTS_JAR, BCPROV_JAR], "ghcjvm.rts.Main", [], launcher), out),
                  "readable": placeholders([str(RTS_JAR), str(BCPROV_JAR), str(jar)], out)})
    record = launch([RTS_JAR, BCPROV_JAR], "ghcjvm.rts.Main", [], launcher, [jar])
    result["status"].update(run=record.status, ended=record.ended)
    result["stdout"], result["stderr"] = record.stdout, record.stderr
    result["hashes"]["program.jar"] = sha256(jar.read_bytes())
    exe = java_path()
    result["profile"] = placeholders(sandbox().profile(Path("{work}"), exe, [RTS_JAR.resolve(), BCPROV_JAR.resolve(), jar], exe.parent.parent), out)
    return result


def dump(path: Path, data) -> None:
    path.write_text(json.dumps(data, indent=1, sort_keys=True) + "\n", encoding="utf-8")


def matched(result: dict, expected: bytes) -> bool:
    return result["status"] == {"build": 0, "run": 0, "ended": None} and result["stdout"] == expected


def bundle_command(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(prog="ghc_jvm.py bundle")
    parser.add_argument("--bundle", required=True)
    parser.add_argument("--entry", required=True)
    level = parser.add_mutually_exclusive_group()
    level.add_argument("-O0", dest="opt", action="store_const", const="-O0")
    level.add_argument("-O1", dest="opt", action="store_const", const="-O1")
    parser.add_argument("--args", required=True, help="the program's argument; write --args=N")
    parser.add_argument("--expected", required=True)
    parser.add_argument("modules", nargs="+")
    a = parser.parse_args(argv)
    target = Path(a.bundle)
    if target.exists() and any(target.iterdir()):
        print(f"ghc_jvm: {target} exists and is not empty", file=sys.stderr)
        return 2
    invocation = {"entry": a.entry, "level": a.opt or "-O0", "args": a.args, "modules": [Path(m).name for m in a.modules]}
    with tempfile.TemporaryDirectory(prefix="ghc-jvm-bundle-") as tmp:
        result = reproduce(Path(tmp), invocation, [Path(m) for m in a.modules])
    target.mkdir(parents=True, exist_ok=True)
    (target / "modules").mkdir()
    for m in a.modules:
        shutil.copy(m, target / "modules" / Path(m).name)
    shutil.copy(a.expected, target / "expected.out")
    (target / "ARGS").write_text(a.args + "\n", encoding="utf-8")
    dump(target / "invocation.json", invocation)
    dump(target / "steps.json", result["steps"])
    dump(target / "hashes.json", result["hashes"])
    dump(target / "status.json", result["status"])
    if "profile" in result:
        (target / "profile.sb").write_text(result["profile"], encoding="utf-8")
    (target / "jstg").mkdir()
    for name, data in result["jstg"].items():
        (target / "jstg" / name).write_bytes(data)
    (target / "actual.out").write_bytes(result["stdout"])
    (target / "actual.err").write_bytes(result["stderr"])
    ok = matched(result, Path(a.expected).read_bytes())
    print(f"ghc_jvm: bundle {target}: the run {'matches' if ok else 'does not match'} expected.out", file=sys.stderr)
    return 0 if ok else 1


def replay_command(argv: list[str]) -> int:
    if len(argv) != 1:
        print("usage: ghc_jvm.py replay DIR", file=sys.stderr)
        return 2
    source = Path(argv[0])
    with tempfile.TemporaryDirectory(prefix="ghc-jvm-replay-") as tmp:
        copy = Path(tmp) / "bundle"
        shutil.copytree(source, copy)
        recorded = json.loads((copy / "hashes.json").read_text(encoding="utf-8"))
        current = tool_hashes()
        tools = [t for t in TOOLS if recorded.get(t) != current.get(t)]
        if tools:
            print(f"ghc_jvm: replay {source}: these tools differ from the bundle's: {', '.join(tools)}", file=sys.stderr)
            return 2
        invocation = json.loads((copy / "invocation.json").read_text(encoding="utf-8"))
        result = reproduce(Path(tmp) / "run", invocation, [copy / "modules" / m for m in invocation["modules"]])
        diffs = []
        if json.loads((copy / "status.json").read_text(encoding="utf-8")) != result["status"]:
            diffs.append("status.json")
        if json.loads((copy / "steps.json").read_text(encoding="utf-8")) != result["steps"]:
            diffs.append("steps.json")
        if (copy / "actual.out").read_bytes() != result["stdout"]:
            diffs.append("actual.out")
        if {p.name: p.read_bytes() for p in sorted((copy / "jstg").glob("*.jstg.json"))} != result["jstg"]:
            diffs.append("jstg/")
        if recorded.get("program.jar") != result["hashes"].get("program.jar"):
            diffs.append("program.jar")
        profile = copy / "profile.sb"
        if (profile.read_text(encoding="utf-8") if profile.exists() else None) != result.get("profile"):
            diffs.append("profile.sb")
        expected = (copy / "expected.out").read_bytes()
    if diffs:
        print(f"ghc_jvm: replay {source}: not reproduced; differs in {', '.join(diffs)}", file=sys.stderr)
        return 1
    verdict = "matches" if matched(result, expected) else "does not match"
    print(f"ghc_jvm: replay {source}: reproduced; the run {verdict} expected.out", file=sys.stderr)
    return 0


def main() -> int:
    if len(sys.argv) >= 2 and sys.argv[1] == "run":
        return run(sys.argv[2:])
    if len(sys.argv) >= 2 and sys.argv[1] == "bundle":
        return bundle_command(sys.argv[2:])
    if len(sys.argv) >= 2 and sys.argv[1] == "replay":
        return replay_command(sys.argv[2:])
    parser = argparse.ArgumentParser(prog="ghc_jvm.py build")
    parser.add_argument("command", choices=["build"])
    parser.add_argument("--out", required=True)
    parser.add_argument("--entry", required=True)
    parser.add_argument("--io", action="store_true", help="link an IO () entry instead of an Int# -> Int# entry")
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
