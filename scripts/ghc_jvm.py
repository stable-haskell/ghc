#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""ghc_jvm: the Goal 0022 driver (ADR 0010-0012).

  ghc_jvm.py build [--io] --out DIR --entry Module.name [-O0|-O1|-O2] [--timeout SECONDS]
                   [--initial-unique N] [--unique-increment N] MODULE.hs...
  ghc_jvm.py run [LAUNCHER-OPTIONS] PROGRAM.jar Module.name N [--jvm OPTION]...
  ghc_jvm.py run [LAUNCHER-OPTIONS] --io PROGRAM.jar Module.main [--jvm OPTION]...
  ghc_jvm.py bundle --bundle DIR --entry Module.name [-O0|-O1|-O2] --args=N --expected FILE MODULE.hs...
  ghc_jvm.py replay DIR
  ghc_jvm.py executable [-o OUT] [-O0|-O1|-O2] [--timeout S] [--home DIR] [--version] Main.hs

  (-O also accepts bare -O (= -O1), -Onot (= -O0), and -O<n> with n >= 2
  clamped to -O2, mirroring GHC DynFlags; malformed -O shapes exit 2.)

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
import re
import shutil
import subprocess
import sys
import tempfile
import time
import zipfile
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


def _inside_git_checkout() -> bool:
    """True when this copy lives inside a git checkout.

    A normal clone carries ``ROOT/.git`` as a directory; a linked worktree
    carries it as a file. Either shape (or any other existing ``.git``
    entry, including a dangling symlink) marks a checkout whose BUILD_ROOT
    isolation the guard below must still enforce. An installed copy has no
    ``.git`` entry at all, so the guard -- which refuses whenever git
    cannot answer -- must never run there.
    """
    marker = ROOT / ".git"
    return marker.exists() or marker.is_symlink()


def _checkout_build_root_or_none() -> Path | None:
    """The checkout BUILD_ROOT, or None for an installed (non-git) copy.

    The guard runs only inside an actual git checkout, where its refusal
    still fails closed. Outside a checkout there is no build root; the
    checkout ops fail closed per-tool below, and the executable op uses
    its own install-tree discovery instead.
    """
    if not _inside_git_checkout():
        return None
    return _build_root()


try:
    _CHECKOUT_BUILD_ROOT: Path | None = _checkout_build_root_or_none()
except SystemExit:
    # Inside a real checkout the guard refuses loudly (a foreign-worktree
    # BUILD_ROOT, or git unable to answer isolation): propagate, never
    # weaken checkout worktree isolation. Importing the installed copy
    # never reaches here -- it returns None above without invoking the
    # guard -- so importing must never fail there.
    raise
except Exception:
    # Outside a checkout (an installed copy) there is no build root; the
    # checkout ops fail closed per-tool below, and the executable op uses
    # its own install-tree discovery instead. Importing must never fail.
    _CHECKOUT_BUILD_ROOT = None


def _checkout_tool(*parts: str) -> Path | None:
    return _CHECKOUT_BUILD_ROOT.joinpath(*parts) if _CHECKOUT_BUILD_ROOT is not None else None


FRONTEND = _checkout_tool("frontend", "bin", "ghc-jvm-frontend")
COMPILER_JAR = _checkout_tool("jvm", "ghc-jvm-compiler.jar")
RTS_JAR = _checkout_tool("jvm", "ghc-jvm-rts.jar")
# Pinned Bouncy Castle provider for the MD5 Fingerprint bridge (Goal 0024).
# A missing -cp entry is ignored by java and a missing readable entry is a
# dead sandbox literal, so this stays unconditional: programs that never
# touch MD5 behave identically with the jar absent.
BCPROV_JAR = _checkout_tool("deps", "bcprov-jdk18on-1.83.jar")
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


def resolve_boot_docs(boot_docs: list[str] | None) -> tuple[list[str], str | None]:
    """Resolve ``--boot-docs`` directories to positional snapshot docs.

    Returns ``(docs, error)``: the concatenated sorted ``*.jstg.json``
    documents of every directory, or ``([], reason)`` when the flag is
    absent (``None``, meaning a closed program with no base visibility)
    or unusable (a missing path, a non-directory, or a directory with
    no snapshot documents). Anything unusable fails closed here so the
    compiler never silently links a partial base.
    """
    if not boot_docs:
        return [], None
    docs: list[str] = []
    for boot_dir in boot_docs:
        try:
            d = Path(boot_dir)
            if not d.is_dir():
                return [], f"--boot-docs is not a directory: {boot_dir}"
            found = sorted(str(p) for p in d.glob("*.jstg.json"))
        except (OSError, ValueError) as exc:
            return [], f"--boot-docs unreadable ({exc})"
        if not found:
            return [], f"--boot-docs has no .jstg.json documents: {boot_dir}"
        docs.extend(found)
    return docs, None


def build_steps(args: argparse.Namespace, out: Path) -> int:
    jar = out / "program.jar"
    for name, tool in (("frontend", FRONTEND), ("compiler.jar", COMPILER_JAR), ("rts.jar", RTS_JAR)):
        if tool is None or not tool.exists():
            print(f"ghc_jvm: {name} ({tool}) is missing; run `make frontend jvm`", file=sys.stderr)
            return 2
    assert FRONTEND is not None and COMPILER_JAR is not None and RTS_JAR is not None
    boot_docs, boot_err = resolve_boot_docs(getattr(args, "boot_docs", None))
    if boot_err is not None:
        print(f"ghc_jvm: {boot_err}", file=sys.stderr)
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
    extra = list(getattr(args, "extra_frontend_args", []) or [])
    fe = noted_step(args, "frontend", [str(FRONTEND), "--jstg-out", str(jstg), args.opt, *uniques, *extra, "-no-link",
                                       "-outputdir", str(out / "ghc"), *names], src)
    if fe.returncode != 0:
        return 1
    docs = sorted(str(p) for p in jstg.glob("*.jstg.json"))
    # The boot snapshot compiles positionally with the user documents
    # (the ordinary full compile owns the boot documents itself, exactly
    # like the no-bound-archive lane): user diagnostics stay at the
    # tail of step output, after the pinned snapshot's.
    all_docs = [*boot_docs, *docs]
    v = noted_step(args, "validator", [sys.executable, "-m", "jstg2", *all_docs], ROOT)
    if v.returncode != 0:
        # See Note [W263 validator exit-3 attribution].
        print(f"ghc_jvm: validator refused: lane=validator rc={v.returncode} "
              f"lib_docs={len(boot_docs)} user_docs={len(docs)}",
              file=sys.stderr, flush=True)
        return 3
    # Bound prebuilt boot archive reuse: when the checkout ships an
    # archive bound to the current jars (strict manifest, index, and
    # producer binding, never assumed), the snapshot docs ride as
    # reference-only (--ref-doc: resolved, never compiled) and only
    # the closure extras plus the user documents compile
    # positionally, so the -Xmx1g compiler step no longer pays the
    # whole-snapshot budget. A stale or missing archive keeps the
    # ordinary full compile above, byte for byte.
    archive_refs: list[str] = []
    archive_jar: Path | None = None
    positional_docs = all_docs
    if boot_docs:
        bound, bound_reason = inspect_checkout_boot_archive()
        if bound is None and require_boot_archive():
            print(f"ghc_jvm: {REQUIRE_BOOT_ARCHIVE_ENV} is set but {bound_reason}; "
                  f"refusing the silent full-compile fallback", file=sys.stderr)
            return 2
        if bound is not None:
            refs, extra = partition_snapshot_docs(
                boot_docs, CHECKOUT_BOOT_SNAPSHOT_DIR / "bootlib.index.json")
            if refs:
                archive_refs, positional_docs = refs, [*extra, *docs]
                archive_jar = bound
    tmp = out / "program.jar.building"
    classpath = os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR), str(BCPROV_JAR)])
    if archive_jar is not None:
        c = noted_step(args, "compiler", compiler_argv(
            java(), classpath, str(tmp), positional_docs,
            ref_docs=archive_refs), ROOT)
    else:
        c = noted_step(args, "compiler", [java(), "-Xmx1g", "-cp", classpath, "ghcjvm.compiler.Main", "--jar", str(tmp),
                                          *all_docs], ROOT)
    if c.returncode != 0:
        return 4
    if archive_jar is not None:
        merge_err = merge_boot_archive_into_program(tmp, archive_jar)
        if merge_err is not None:
            print(f"ghc_jvm: {merge_err}", file=sys.stderr)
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
    if RTS_JAR is None or not RTS_JAR.exists():
        print(f"ghc_jvm: rts.jar ({RTS_JAR}) is missing; run `make jvm`", file=sys.stderr)
        return 2
    assert RTS_JAR is not None and BCPROV_JAR is not None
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


def _encode_unit(unit: str) -> str:
    """Class-safe unit encoding, mirroring ghcjvm.rts.UnitPaths (Goal 0026).

    Injective on all printable ASCII unit identifiers; refuses empty,
    control (< 0x20) and non-ASCII (> 0x7E) identifiers. Identity on
    dot-free units without 'z', preserving hyphenated boot unit IDs
    (main, base, ghc-prim, ghc-bignum, ghc-internal). The native-hs
    plan-model lowering operates on simple dot-free unit identifiers
    where this encoding is the identity.
    """
    if not unit:
        raise ValueError(f"invalid unit identifier: {unit!r}")
    out: list[str] = []
    for ch in unit:
        code = ord(ch)
        if code < 0x20 or code > 0x7E:
            raise ValueError(f"invalid unit identifier: {unit!r}")
        if ch == "z":
            out.append("zz")
        elif ch == ".":
            out.append("zi")
        elif ch.isascii() and (ch.isalnum() or ch in ("_", "-")):
            out.append(ch)
        else:
            out.append("zx%02x" % code)
    return "".join(out)


def tool_hashes() -> dict[str, str]:
    """The tools a build and a run use: content hashes, and the JVM's resolved path."""
    if FRONTEND is None or COMPILER_JAR is None or RTS_JAR is None:
        raise RuntimeError("ghc_jvm: no checkout build root; run `make frontend jvm` in a checkout")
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


_OPT_DIGITS_RE = re.compile(r"-O([0-9]+)$")


def normalize_opt_level(flag: str) -> str | None:
    """Canonicalize a GHC ``-O`` spelling to ``-O0``/``-O1``/``-O2``.

    Mirrors GHC ``DynFlags`` semantics: ``-O0``/``-Onot`` is ``-O0``,
    bare ``-O``/``-O1`` is ``-O1``, and any ``-O<n>`` with ``n >= 2``
    clamps to ``-O2`` (GHC has no level above ``-O2``, so ``-O3+``
    behaves as ``-O2``). Returns ``None`` when *flag* is not a valid
    ``-O`` spelling at all (malformed shapes like ``-Ofoo`` or
    ``-O-1`` fail closed at the call site with exit 2, never a
    silent default).
    """
    if flag in ("-O0", "-Onot"):
        return "-O0"
    if flag in ("-O", "-O1"):
        return "-O1"
    if flag == "-O2":
        return "-O2"
    m = _OPT_DIGITS_RE.match(flag)
    if m:
        digits = m.group(1).lstrip("0") or "0"
        if digits == "0":
            return "-O0"
        if digits == "1":
            return "-O1"
        return "-O2"
    return None


# GHC flags the executable driver accepts verbatim for the pinned
# frontend, beyond the ``-d``/``-f``/``-W``/``-X`` single tokens
# (WO-COMPILE-TRIAGE root causes 1-2: the driver used to reject
# valid GHC testsuite invocations with exit 2 -- 139 of 362
# JVM-only ``FAIL:COMPILE`` rows carry only these shapes; WO-STDERR-
# FRONTEND-GAP extends the set below with the further shapes the
# testsuite matrix carries: ``-rtsopts``/``-rtsopts=``,
# ``+RTS ... -RTS``, ``-j``/``-j<n>``, ``-m`` machine flags,
# ``-g``/``-g<n>``, ``-prof``/``-fhpc``/``-px``/``-threaded``,
# ``-fplugin*``/``-ffrontend-opt``,
# ``-dinline-check``/``-drule-check``, and ``-I``/``-i`` lone-shape
# corrections; WO-OPTASM-COMPILE-BUCKET-8-3A adds the remaining
# standard value shapes the optasm ``FAIL:COMPILE`` bucket carries
# (``-package-db``/``-with-rtsopts``) -- every one grounded in the
# pinned GHC flag table (``compiler/GHC/Driver/Session.hs``) and
# oracle probes).
#
# Boolean (standalone) flags ride verbatim; the pinned frontend
# (real GHC) validates them loudly. Every ``-v<n>`` spelling rides
# verbatim (see ``extract_frontend_passthrough``): the frontend owns
# verbosity, defaulting to the ``ghc``-binary level.
# ``-prof`` rides verbatim: profiling/HPC only add ``StgTick``
# cost-centre annotations that the JSTG pipeline carries transparently
# (see Note [Profiling ticks are backend-transparent] in
# ``frontend/app/Main.hs``), so the frontend accepts them exactly as
# GHC does; ``-fhpc`` rides alongside as the coverage half (GHC
# ``flagSpec "hpc"``; the pinned frontend validates it loudly and,
# on backends without HPC support, warns ``Ignoring -fhpc`` exactly
# like stock -- see Note [HPC coverage is backend-transparent]
# below). ``-px`` rides alongside as the compile-time half of
# ``+RTS -xc`` (``CcsProfPhaseHook`` maps both onto
# ``-Dghcjvm.rts.xc=true`` at launch). ``-threaded`` rides verbatim
# the same way: GHC validates it loudly, codegen stays backend-
# transparent (SMP is inherent to the JVM scheduler; the CCS hook
# ignores it), and the frontend runs ``-no-link`` so no threaded
# RTS library is ever linked.
_FRONTEND_BOOL_FLAGS = frozenset({
    "-w", "-cpp", "-haddock", "-no-haddock", "-no-hs-main",
    "-static", "-hide-all-packages", "-prof", "-fhpc", "-px",
    # ``-no-user-package-db``: the upstream default ``TEST_HC_OPTS``
    # line carries it on every driver compile and the adapter
    # forwards it as a hermetic no-op (this lane has no package
    # database at all); the pinned frontend accepts it natively, so
    # it rides verbatim instead of dying as ``unrecognized
    # arguments``. Neighboring database spellings (``-package-db``,
    # ``-hide-package``, ``-trust``, ...) keep their own value lanes
    # or refusals below -- only this evidenced default-line spelling
    # joins the boolean set.
    "-no-user-package-db",
    # ``-threaded``: accepted by GHC and inert under the driver's
    # ``-no-link`` frontend step (like ``-static``/``-prof`` above),
    # so the Tier-5 canonical benchmark argv
    # (``-O1 -Wall -Werror -threaded -rtsopts ...``) and SMP-enabled
    # profiling ways reach the real pipeline instead of dying in
    # argparse. Threading on the JVM target is RTS-managed.
    "-threaded",
})


# Note [HPC coverage is backend-transparent]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``-fhpc`` annotates the program for Haskell Program Coverage
# (``StgTick``-carried, like ``-prof`` above); the JSTG pipeline
# carries the ticks transparently and the pinned frontend (real
# GHC) validates the spelling loudly. The unstable part of HPC
# -- ``.mix``/``.tix`` file emission beside the build products --
# stays the frontend's own behavior, exactly like stock: the
# driver never invents, renames, or cleans those files, so a
# coverage build in a writable cwd behaves byte-identically to
# ``ghc -fhpc``. See ``_FRONTEND_BOOL_FLAGS``.

# Flags taking a separate value token (``-package base``,
# ``-package-env FILE``, ``-outputdir DIR``, ...). The value is
# consumed with the flag and
# both ride verbatim -- literally, like GHC (even ``-optc -O2``,
# whose value is dash-led). A trailing flag with no following token
# rides lone: GHC itself reports the missing argument loudly
# (``ghc: on the commandline: missing argument for flag: -I``,
# testsuite ``driver:T12625``), so the driver never invents its own
# wording for a condition GHC defines. Output-dir shapes stay
# confined: the driver's own owned ``-outputdir`` follows them in
# the frontend argv, so artifacts never escape to the source tree.
#
# ``-I`` and ``-i`` are deliberately absent: in GHC's flag table
# ``-I`` is ``Prefix`` (a bare ``-I`` is a missing-argument error
# and never consumes the next token) and ``-i`` is ``OptPrefix``
# (a bare ``-i`` adds an empty path and never consumes either), so
# consuming a following token would misread the source file.
# Both live in _FRONTEND_LONE_FLAGS below. Exact-value matching
# runs before the joined ``-D``/``-U``/``-I``/``-i`` prefix rule:
# ``-ignore-package`` starts with ``-i`` and must pair with its
# value (testsuite ``package:T4806``), never ride as a joined
# include path while its package name leaks into the sources.
_FRONTEND_VALUE_FLAGS = frozenset({
    "-package", "-package-id", "-package-db", "-package-env", "-hide-package", "-trust", "-distrust",
    "-ignore-package", "-main-is", "-this-unit-id", "-with-rtsopts",
    "-outputdir", "-odir", "-hidir", "-stubdir", "-dumpdir",
    "-hiedir", "-hpcdir", "-tmpdir",
    "-ohi", "-osuf", "-odsuf",
    "-fplugin", "-fplugin-opt", "-fplugin-library", "-ffrontend-opt",
    "-dinline-check", "-drule-check",
    # ``-pgmL`` (the literate preprocessor command, GHC ``HasArg`` in
    # ``compiler/GHC/Driver/Session.hs``): rides with its value so a
    # caller can name the real ``unlit`` explicitly. An absent value
    # rides lone and the pinned frontend reports GHC's own
    # missing-argument error downstream, like every other value flag.
    "-pgmL",
})

# Standalone single-dash shapes GHC accepts without a separate value
# token; they ride verbatim. ``-I``/``-i`` are the GHC ``Prefix``/
# ``OptPrefix`` include/import shapes (never consume); ``-D``/``-U``
# are ``AnySuffix`` (a bare one is passed to the C preprocessor as
# is); a lone ``-RTS`` closes no bracket and GHC accepts it.
_FRONTEND_LONE_FLAGS = frozenset({"-I", "-i", "-D", "-U", "-RTS"})

# Bare ``-opt<phase>`` flags (GHC ``HasArg``: ``-optc arg`` or glued
# ``-optcarg``, plus the ``=``-joined spelling). The set mirrors
# ``compiler/GHC/Driver/Session.hs`` (``optlm``, ``optlo``,
# ``optlc``, ``optlas``, ``opti``, ``optL``, ``optP``, ``optJSP``,
# ``optCmmP``, ``optF``, ``optc``, ``optcxx``, ``opta``, ``optl``,
# ``optwindres``). A token exactly equal to one of these takes a
# separate value; anything longer (e.g. ``-optc-Wno-implicit``) is
# the glued ``HasArg`` spelling and rides whole, consuming nothing.
_OPT_BARE_FLAGS = frozenset({
    "-optlm", "-optlo", "-optlc", "-optlas", "-opti", "-optL",
    "-optP", "-optJSP", "-optCmmP", "-optF", "-optc", "-optcxx",
    "-opta", "-optl", "-optwindres",
})

_VERBOSITY_RE = re.compile(r"-v([0-9]+)$")


def _is_j_digits(tok: str) -> bool:
    """True for ``-j<n>`` with all-digit ``n`` (GHC ``OptIntSuffix``)."""
    return tok.startswith("-j") and len(tok) > 2 and tok[2:].isdigit()


def extract_frontend_passthrough(argv: list[str]) -> tuple[list[str], list[str], bool, str | None]:
    """Split frontend-bound GHC flags out of *argv* (WO-COMPILE-TRIAGE,
    extended by WO-STDERR-FRONTEND-GAP).

    Returns ``(cleaned_argv, extra, verbose, error)``: *cleaned_argv*
    without the passthrough tokens, *extra* in original order for
    the frontend, *verbose* when ``-v<n>`` (n > 0) was seen, and an
    error message (or ``None``) when a value flag lacks its value.
    Callers must not treat *verbose* as driver-chatter authorization:
    only the driver's own ``-v``/``--verbose`` arms driver-authored
    output (see ``driver_verbose`` in ``executable_command``).
    Unknown dash tokens stay in *cleaned_argv* for the caller's
    usage-error path -- this never invents acceptance. Every ``-v<n>``
    spelling (including ``-v0``) rides verbatim to the frontend, which
    owns verbosity: an explicit ``-v0`` silences (testsuite goldens
    with ``-v0`` in their flags carry no progress), anything else
    selects that level, and the absence of ``-v`` leaves the
    frontend's ``ghc``-binary default (verbosity 1, progress for
    multi-module builds only).

    Order is load-bearing: exact value flags match before the joined
    ``-D``/``-U``/``-I``/``-i`` prefix rule (``-ignore-package`` must
    pair with its value, never ride as a joined include path), and
    before the ``-m`` machine-flag rule (``-main-is`` pairs with its
    value, never rides as a machine flag).
    """
    cleaned: list[str] = []
    extra: list[str] = []
    verbose = False
    i = 0
    n = len(argv)
    while i < n:
        tok = argv[i]
        m = _VERBOSITY_RE.match(tok)
        if m:
            if int(m.group(1)) > 0:
                verbose = True
            extra.append(tok)
            i += 1
            continue
        if tok in _FRONTEND_BOOL_FLAGS:
            extra.append(tok)
            i += 1
            continue
        if tok in _FRONTEND_VALUE_FLAGS:
            if i + 1 >= n:
                # A trailing value flag rides lone: GHC reports the
                # missing argument itself (``ghc: on the commandline:
                # missing argument for flag``), so the driver never
                # invents wording for a condition GHC defines.
                extra.append(tok)
                i += 1
                continue
            extra.extend((tok, argv[i + 1]))
            i += 2
            continue
        if tok == "-unit":
            # Note [Wrapper multi-unit response-file lane]
            # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            # Upstream ``testlib.simple_build``'s units branch emits
            # ``--make`` with one ``-unit @<file>`` pair per home
            # unit (``-unit @unitB``, ``-unit @t25139/u1``). GHC
            # declares ``-unit`` ``SepArg`` (``ghc/GHC/Driver/
            # Session/Mode.hs`` ``addUnit``): the space form consumes
            # the next token literally -- even dash-led -- exactly
            # like the sibling value flags above, and the pinned
            # frontend expands ``@<file>`` relative to the invocation
            # directory (``GHC.ResponseFile`` ``expandResponse``).
            # A trailing ``-unit`` rides lone so the lane below
            # refuses it loudly with the missing wording (never
            # silently dropped). The ``=``-joined spelling has no
            # GHC ``SepArg`` precedent and stays a usage refusal
            # below, exactly like every other unknown dash shape.
            # ``-unit`` pairs are split back out by
            # ``_split_unit_pairs``: with ``--make`` they select the
            # multi-unit lane (one frontend session per unit); without
            # ``--make`` the flag stays refused there, exactly as
            # before (multi-unit identity has no evidenced shape
            # outside ``--make``).
            if i + 1 >= n:
                extra.append(tok)
                i += 1
                continue
            extra.extend((tok, argv[i + 1]))
            i += 2
            continue
        if tok == "--make":
            # ``--make`` mode: emitted by every upstream testsuite
            # compile shape (``testlib.simple_build``) and honored
            # natively by the pinned frontend (real GHC --make:
            # multi-root union, module-target search, unit graph).
            # Rides verbatim; the driver never invents its own make
            # semantics. (Not a machine flag: ``--make`` starts with
            # ``--``, so the ``-m`` prefix lane below never sees it.)
            extra.append(tok)
            i += 1
            continue
        if "=" in tok and tok.split("=", 1)[0] in _FRONTEND_VALUE_FLAGS:
            # ``-package=ghc-prim``: GHC ``HasArg`` flags accept the
            # ``=``-joined spelling (``dropEq``); the whole token
            # rides verbatim and consumes nothing further.
            extra.append(tok)
            i += 1
            continue
        if (tok.startswith(("-D", "-U")) and len(tok) > 2) or (
                tok.startswith(("-I", "-i")) and len(tok) > 2):
            extra.append(tok)
            i += 1
            continue
        if tok.startswith("-pgmL") and len(tok) > len("-pgmL"):
            # Glued ``-pgmL<cmd>`` (the sibling tools-real harness
            # pins the oracle companion this way): GHC ``HasArg``
            # accepts the glued spelling, so it rides whole and
            # consumes nothing further. The exact ``-pgmL`` shape is
            # consumed with its value by _FRONTEND_VALUE_FLAGS above.
            extra.append(tok)
            i += 1
            continue
        if tok in _FRONTEND_LONE_FLAGS:
            # Bare ``-I``/``-i``/``-D``/``-U``/``-RTS``: GHC's
            # ``Prefix``/``OptPrefix``/``AnySuffix`` shapes accept
            # these without consuming a following token (a bare
            # ``-I`` is GHC's own missing-argument error downstream).
            extra.append(tok)
            i += 1
            continue
        if tok.startswith("-opt") and len(tok) > 4:
            # ``-optc``/``-optP``/``-optl``/... pass one option to a
            # downstream phase; the value rides along verbatim --
            # literally like GHC (``-optc -O2`` keeps its dash-led
            # value; the frontend validates it; inert under
            # ``-no-link``). GHC ``HasArg`` also accepts the glued
            # (``-optc-Wno-implicit``) and ``=``-joined
            # (``-optc=-O2``) spellings, which ride whole and consume
            # nothing further; only the bare flag takes a separate
            # value token.
            if "=" in tok or tok not in _OPT_BARE_FLAGS:
                extra.append(tok)
                i += 1
                continue
            if i + 1 >= n:
                extra.append(tok)
                i += 1
                continue
            extra.extend((tok, argv[i + 1]))
            i += 2
            continue
        if tok == "+RTS":
            # ``+RTS ... -RTS`` brackets runtime flags; everything
            # through the matching ``-RTS`` rides verbatim. Without
            # a terminator GHC consumes to the end of the command
            # line, so the driver does the same and lets the
            # frontend report GHC's own error for the degenerate
            # shape. A lone ``-RTS`` is covered by _FRONTEND_LONE_FLAGS.
            j = i + 1
            while j < n and argv[j] != "-RTS":
                j += 1
            end = min(j + 1, n)
            extra.extend(argv[i:end])
            i = end
            continue
        if tok == "-rtsopts" or tok.startswith("-rtsopts="):
            # ``-rtsopts``/``-rtsopts=...``: GHC accepts the bare
            # shape and rejects bad values itself (``ghc:
            # unrecognised flag: -rtsopts=somw``, testsuite
            # ``driver/should_fail:T11789b``).
            extra.append(tok)
            i += 1
            continue
        if tok == "-j" or _is_j_digits(tok):
            # ``-j``/``-j<n>`` parallelism: the frontend runs the
            # pinned GHC deterministically single-job (parallel make
            # would perturb unique allocation), so an explicit
            # parallel request normalizes to ``-j1`` -- outputs are
            # identical, only wall time differs. ``-j0`` is invalid
            # in GHC itself (``Syntax: -j[n] where n > 0``,
            # testsuite ``driver:T12062``) and rides verbatim so GHC
            # reports it; a non-digit suffix (``-jx``) likewise
            # rides for GHC's malformed-integer error.
            if tok == "-j" or int(tok[2:]) != 0:
                extra.append("-j1")
            else:
                extra.append(tok)
            i += 1
            continue
        if tok.startswith("-j") and len(tok) > 2:
            extra.append(tok)
            i += 1
            continue
        if (tok.startswith("-m") and len(tok) > 2
                and tok != "-main-is"):
            # ``-m`` machine/arch flags (``-msse4.2``, ``-march=...``):
            # GHC accepts them (``NoArg`` per arch) and the frontend
            # has no refusal for them. ``-main-is`` is an exact value
            # flag consumed above, never a machine flag.
            extra.append(tok)
            i += 1
            continue
        if tok == "-m":
            # A bare ``-m`` matches no GHC flag; it rides so the
            # frontend reports GHC's own unrecognised-flag error.
            extra.append(tok)
            i += 1
            continue
        if tok == "-g" or (tok.startswith("-g") and len(tok) > 2):
            # ``-g``/``-g<n>`` debug info: accepted by GHC, rides
            # verbatim; the frontend accepts it too (backend-transparent
            # DWARF/object emission -- see Note [Debug info is
            # backend-transparent] in frontend/app/Main.hs).
            extra.append(tok)
            i += 1
            continue
        if tok.startswith("-o") and len(tok) > 2:
            # No other ``-o*`` shape may silently cluster into the
            # driver's ``-o`` output option (``-outputdir`` used to
            # set the jar name to ``utputdir``). Fail closed here;
            # known shapes are consumed above, so this is unreachable
            # for every documented flag.
            return argv, [], False, f"unrecognized arguments: {tok}"
        cleaned.append(tok)
        i += 1
    return cleaned, extra, verbose, None


def extract_opt_level(argv: list[str]) -> tuple[list[str], str | None, str | None]:
    """Split GHC ``-O`` spellings out of *argv* (last wins, like GHC).

    Returns ``(cleaned_argv, opt, error)``: *cleaned_argv* without the
    ``-O`` tokens, the canonical ``-O0``/``-O1``/``-O2`` level (or
    ``None`` when no ``-O`` token was present), and an error message
    (or ``None``) for the first malformed ``-O`` shape encountered.
    """
    opt: str | None = None
    cleaned: list[str] = []
    for tok in argv:
        if tok.startswith("-O"):
            # Every -O spelling normalizes here (last wins, like GHC)
            # so argparse never sees one: its mutually exclusive
            # -O0/-O1 group stays for --help display only.
            level = normalize_opt_level(tok)
            if level is None:
                return argv, None, f"unrecognized arguments: {tok}"
            opt = level
        else:
            cleaned.append(tok)
    return cleaned, opt, None


def _resolve_source_operand(inv_cwd: Path, spelling: str) -> Path | None:
    """Resolve one source operand the way GHC guesses targets: the path
    itself when it names an existing file, else the same spelling with
    a Haskell suffix (``Foo`` beside ``Foo.hs``). ``None`` when neither
    names a file -- the caller reports the driver's own missing-file
    wording, never GHC's. Only the spelled directory is searched (the
    driver's ``-i`` covers the source's own directory, like the
    frontend step); a stem living in another include directory stays a
    usage refusal, not a guessed file.
    """
    if not spelling or "\0" in spelling:
        return None
    direct = inv_cwd / spelling
    try:
        if direct.is_file():
            return direct.resolve()
        for ext in (".hs", ".lhs"):
            cand = inv_cwd / (spelling + ext)
            if cand.is_file():
                return cand.resolve()
    except (OSError, ValueError):
        return None
    return None


def _select_source_spellings(positionals: list[str]) -> tuple[str | None, list[str], str | None]:
    """Pick the entry spelling plus redundant same-file spellings.

    Returns ``(entry, extras, error)``: ``entry`` is the first spelling
    resolving to an existing ``.hs`` file -- spelled with the suffix
    (``Foo.hs``, the ``ghc -c`` shape whose objects take the module
    name) or bare (``Foo``, the ``ghc --make`` top shape whose objects
    take the file stem, exactly like upstream ``multimod_compile``
    passing its bare top). The entry keeps the CALLER spelling: the
    frontend receives it verbatim, so module targets compile to
    file-stem objects (``Completesig03.o``, not ``Module.o``) and
    diagnostics render the caller-relative name. The entry is the
    driver's build identity (``-o`` naming, ``-i`` parent, worker
    bindings); ``extras`` are the remaining spellings in typed order,
    each resolving to that same file, forwarded so GHC itself reports
    the duplicate (``GHC-29235``, byte-identical to stock).
    ``error`` carries the driver's own wording when nothing resolves
    (missing file or non-Haskell input -- the ``need one existing .hs
    file`` refusal, exactly as before) or when two spellings resolve
    to distinct files (the single-source refusal, exactly as before).
    A ``None`` entry with ``None`` error means no spellings at all
    (the caller prints usage).
    """
    if not positionals:
        return None, [], None
    inv_cwd = Path.cwd()
    resolved = [(sp, _resolve_source_operand(inv_cwd, sp)) for sp in positionals]
    hits = [i for i, (_sp, path) in enumerate(resolved)
            if path is not None and path.suffix == ".hs"]
    if not hits:
        return None, [], f"need one existing .hs file, got: {positionals[0]}"
    # Prefer an explicitly ``.hs``-suffixed spelling as the entry (the
    # historical order, so duplicate-input diagnostics render exactly as
    # before); a bare top resolves to the entry only when no suffixed
    # spelling names the file.
    suffixed = [i for i in hits if resolved[i][0].endswith(".hs")]
    entry_index = suffixed[0] if suffixed else hits[0]
    entry_path = resolved[entry_index][1]
    extras: list[str] = []
    for i, (sp, path) in enumerate(resolved):
        if i == entry_index:
            continue
        if path is None:
            return None, [], f"need one existing .hs file, got: {sp}"
        if path != entry_path:
            return None, [], f"only one source file is supported, got: {sp}"
        extras.append(sp)
    return resolved[entry_index][0], extras, None


# Note [Wrapper multi-unit and multi-root make lanes]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``testlib.simple_build`` drives three ``--make`` shapes
# beyond the driver's historical single source file, and stock GHC
# accepts every one (verified against the pinned 9.14 oracle):
#
# * multi-unit (``--make -unit @<file> ...``): each ``@<file>`` is a
#   GHC response file (``GHC.ResponseFile`` word splitting: blank
#   separation with single/double-quote and backslash handling)
#   holding one home unit's flags plus its module targets. Stock
#   (``ghc/Main.hs`` ``doMake``) ignores leftover positionals in
#   this mode (the dummy ``<test>.hs`` names no file) and compiles
#   each unit with its own flags, in order.
# * multi-root (``--make A B ...``): every ``.hs`` file is a root;
#   stock compiles the union.
# * bare module roots (``--make Main -isrc-exe -isrc-lib``): a
#   suffix-less word is a module target resolved through the ``-i``
#   import path; stock keeps the caller spelling for diagnostics
#   (``Compiling Main ( src-exe/Main.hs, ... )``) while the import
#   search stays directory-relative.
#
# The single-file contract without ``--make`` is unchanged
# (``_select_source_spellings`` still refuses a second distinct
# file, exactly as the pinned triads require): the helpers below
# serve only the ``--make`` lane, selected in ``executable_command``.
_UNIT_FILE_COMPONENT_RE = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_.\-]*")


def _is_unit_file_value(value: str) -> bool:
    """Whether ``value`` is a ``-unit @<file>`` response-file reference.

    Exactly ``@`` followed by a relative path whose components share
    the single directory-component grammar above: no NUL/CR/LF,
    no whitespace, never dash-led (a flag is never eaten as the
    file), never absolute, and no ``.`` / ``..`` / empty components
    (no traversal out of the invocation directory). Mirrors the
    adapter's ``_is_unit_response_path`` (same grammar, same
    evidence: ``@unitB``, ``@t25139/u1``); a bare unit id without
    ``@`` has no file to expand and refuses in ``_split_unit_pairs``
    with guidance, exactly like the missing-file case.
    """
    if not value.startswith("@") or len(value) < 2:
        return False
    path = value[1:]
    if any(c in path for c in '\0\r\n \t'):
        return False
    if path.startswith('-') or path.startswith('/'):
        return False
    for component in path.split('/'):
        if _UNIT_FILE_COMPONENT_RE.fullmatch(component) is None:
            return False
    return True


def _split_unit_pairs(extra: list[str]) -> tuple[list[str], list[str], str | None]:
    """Pull adjacent ``-unit <value>`` pairs out of frontend extras.

    Returns ``(units, rest, error)``: ``units`` holds each pair's
    value in order, ``rest`` the remaining flags untouched. A dangling
    ``-unit`` (trailing lone spelling, exactly what the extractor
    rides for a missing value) refuses with the missing wording; a
    value that is not a ``@<file>`` reference refuses with guidance
    (a bare unit id names no expandable file on this single-home-unit
    lane). Anything else -- including NUL/CR/LF/whitespace-carrying,
    dash-led, absolute, or traversing values -- refuses here,
    fail-closed, before any filesystem use.
    """
    units: list[str] = []
    rest: list[str] = []
    i = 0
    n = len(extra)
    while i < n:
        if extra[i] == "-unit":
            if i + 1 >= n or not extra[i + 1]:
                return [], [], ("-unit needs one nonempty value, "
                                "got a trailing -unit with nothing after it")
            value = extra[i + 1]
            if not _is_unit_file_value(value):
                return [], [], ("-unit needs a @file response-file value "
                                f"like @unitB, got: {value!r}")
            units.append(value)
            i += 2
            continue
        rest.append(extra[i])
        i += 1
    return units, rest, None


def _expand_unit_file(value: str, inv_cwd: Path) -> tuple[list[str], str | None]:
    """Expand one ``-unit @<file>`` value to its response-file words.

    Reads ``<invocation>/<file>`` as UTF-8 and splits it the way GHC
    does (blank separation with single/double-quote and backslash
    handling); a missing/unreadable file, undecodable bytes, an empty
    word list, or NUL/CR/LF-smuggled words refuse fail-closed with
    the file named. Newlines separate words (unit files are one
    logical line); they never survive inside a word.
    """
    path = inv_cwd / value[1:]
    try:
        if not path.is_file():
            return [], f"-unit response file is missing: {value[1:]}"
        raw = path.read_text(encoding="utf-8")
    except (OSError, ValueError, UnicodeError) as exc:
        return [], f"-unit response file unreadable ({value[1:]}): {exc}"
    if '\0' in raw or '\r' in raw:
        return [], f"-unit response file carries NUL/CR: {value[1:]}"
    try:
        import shlex as _shlex
        words = _shlex.split(raw, posix=True)
    except ValueError as exc:
        return [], f"-unit response file does not split ({value[1:]}): {exc}"
    if not words:
        return [], f"-unit response file has no words: {value[1:]}"
    if any('\0' in w or '\r' in w or '\n' in w for w in words):
        return [], f"-unit response file carries NUL/CR/LF words: {value[1:]}"
    return words, None


# Value-taking flags that can appear inside a ``-unit @<file>``
# response file with a separate value word (``-this-unit-id b``,
# ``-o ./c/C``). The extractor's own value sets
# (``_FRONTEND_VALUE_FLAGS`` for GHC ``HasArg``/``SepArg`` shapes,
# ``_OPT_BARE_FLAGS`` for bare ``-opt<phase>``) cover most of them;
# three more ride only here: ``-this-package-name`` (the unit's
# package name, evidenced in every ``unitB``-style file),
# ``-working-dir`` (the unit's relative-path offset, space form --
# the ``=``-joined form rides whole and consumes nothing), and
# ``-o`` (the unit's own link/output name -- a frontend detail,
# never the driver's ``-o``). Bare ``-i`` takes no value (GHC
# ``OptPrefix``), exactly like the extractor lane.
_UNIT_VALUE_FLAGS = frozenset({
    "-this-package-name", "-working-dir", "-o",
})


def _partition_unit_words(words: list[str]) -> tuple[list[str], list[str]]:
    """Split expanded unit words into ``(flags, targets)``.

    Value-taking flags (the extractor's value sets plus
    ``_UNIT_VALUE_FLAGS``) consume the next word exactly like GHC's
    ``SepArg``/``HasArg`` -- even dash-led -- so ``-this-unit-id
    b`` never leaks its ``b`` into the targets. The ``=``-joined
    spelling and every other dash-led word rides whole as one flag
    (``-optP-include``, ``-working-dir=b2``); a lone ``-`` counts as
    a target word (GHC's stdin marker -- the frontend, which is real
    GHC, reports it loudly). Anything else is a module/file target.
    """
    flags: list[str] = []
    targets: list[str] = []
    i = 0
    n = len(words)
    while i < n:
        word = words[i]
        if (word in _FRONTEND_VALUE_FLAGS or word in _UNIT_VALUE_FLAGS
                or word in _OPT_BARE_FLAGS) and i + 1 < n:
            flags.extend((word, words[i + 1]))
            i += 2
            continue
        if word.startswith("-") and len(word) > 1:
            flags.append(word)
            i += 1
            continue
        targets.append(word)
        i += 1
    return flags, targets


def _working_dir_of(words: list[str]) -> str | None:
    """Last ``-working-dir`` value among flag words, or None.

    Both the space form (consuming the next word) and the ``=``-joined
    form count, exactly like the adapter lane; anything else
    (including a trailing lone flag) is left for the frontend, which
    validates loudly. Used only to anchor target and ``-i``-dir
    resolution the way GHC offsets relative paths
    (``augmentByWorkingDirectory``), never to change directories.
    """
    base: str | None = None
    i = 0
    n = len(words)
    while i < n:
        word = words[i]
        if word == "-working-dir" and i + 1 < n:
            base = words[i + 1]
            i += 2
            continue
        if word.startswith("-working-dir=") and len(word) > len("-working-dir="):
            base = word[len("-working-dir="):]
            i += 1
            continue
        i += 1
    return base


def _include_dirs_of(words: list[str]) -> list[str]:
    """Joined ``-i<dir>`` import dirs among flag words, in order.

    A bare ``-i`` clears the path (GHC ``OptPrefix`` semantics: the
    default ``.`` is dropped); every other word is ignored here (in
    particular ``-ignore-package`` consumes its own value and never
    contributes a directory). The invocation directory itself stays
    the default first entry, exactly like GHC's default import path.
    """
    dirs = ["."]
    skip_next = False
    for word in words:
        if skip_next:
            skip_next = False
            continue
        if word == "-i":
            dirs = []
        elif word == "-ignore-package":
            skip_next = True
        elif word.startswith("-i") and len(word) > 2:
            dirs.append(word[2:])
    return dirs


def _resolve_make_target(inv_cwd: Path, spelling: str, include_dirs: list[str],
                         base: str | None) -> Path | None:
    """Resolve one ``--make`` root the way GHC guesses targets.

    ``base`` is the ``-working-dir`` offset (or None for the
    invocation directory); ``include_dirs`` is the ordered
    ``-i`` path from ``_include_dirs_of`` (relative entries anchor
    under ``base``, exactly like GHC offsets them). A spelling with
    a directory part or a Haskell suffix is a file target (tried
    as-is, then with ``.hs``/``.lhs``); a bare word is a module
    target (each ``-i`` dir in order, dots spelling subdirectories,
    ``.hs`` then ``.lhs``). ``None`` when nothing names a file --
    the caller reports the driver's own missing-file wording, never
    GHC's. Only the spelled directory and the include path are
    searched; the frontend remains the loud validator of every
    forwarded spelling.
    """
    if not spelling or "\0" in spelling:
        return None
    try:
        root = inv_cwd if base is None else inv_cwd / base
    except ValueError:
        return None
    try:
        if "/" in spelling or spelling.endswith((".hs", ".lhs")):
            candidates = ([spelling] if spelling.endswith((".hs", ".lhs"))
                          else [spelling, spelling + ".hs", spelling + ".lhs"])
            for candidate in candidates:
                probe = root / candidate
                try:
                    if probe.is_file():
                        return probe.resolve()
                except (OSError, ValueError):
                    return None
            return None
        stem = spelling.replace(".", "/")
        search: list[Path] = [root]
        for entry in include_dirs:
            anchor = Path(entry) if os.path.isabs(entry) else root / entry
            if anchor not in search:
                search.append(anchor)
        for directory in search:
            for ext in (".hs", ".lhs"):
                try:
                    probe = directory / (stem + ext)
                except ValueError:
                    continue
                try:
                    if probe.is_file():
                        return probe.resolve()
                except (OSError, ValueError):
                    return None
        return None
    except (OSError, ValueError):
        return None


def _select_make_sources(positionals: list[str], inv_cwd: Path,
                         include_dirs: list[str], base: str | None
                         ) -> tuple[str | None, Path | None, list[str], str | None]:
    """Pick the ``--make`` entry plus redundant/extra source spellings.

    Returns ``(entry, entry_path, extras, error)``. Like
    ``_select_source_spellings`` (same-file duplicates keep the
    ``.hs``-suffixed entry first so GHC's own duplicate report
    renders byte-identically, and the same missing-file wording),
    but every DISTINCT resolving ``.hs`` file rides as an extra root
    instead of refusing: stock ``ghc --make`` compiles the union.
    Bare module words resolve through ``include_dirs`` (see
    ``_resolve_make_target``) while keeping the caller spelling for
    diagnostics. A ``None`` entry with a ``None`` error means no
    spellings at all (the caller prints usage).
    """
    if not positionals:
        return None, None, [], None
    resolved = [(sp, _resolve_make_target(inv_cwd, sp, include_dirs, base))
                for sp in positionals]
    hits = [i for i, (_sp, path) in enumerate(resolved)
            if path is not None and path.suffix == ".hs"]
    if not hits:
        return None, None, [], f"need one existing .hs file, got: {positionals[0]}"
    # Prefer an explicitly ``.hs``-suffixed spelling as the entry (the
    # historical order, so duplicate-input diagnostics render exactly
    # as before); a bare module top resolves to the entry only when no
    # suffixed spelling names a file.
    suffixed = [i for i in hits if resolved[i][0].endswith(".hs")]
    entry_index = suffixed[0] if suffixed else hits[0]
    entry_path = resolved[entry_index][1]
    assert entry_path is not None
    extras: list[str] = []
    for i, (sp, path) in enumerate(resolved):
        if i == entry_index:
            continue
        if path is None or path.suffix not in (".hs", ".lhs"):
            return None, None, [], f"need one existing .hs file, got: {sp}"
        extras.append(sp)
    return resolved[entry_index][0], entry_path, extras, None


# Output-dir shapes the extractor accepts with a separate value (kept
# beside the driver's forced ``-outputdir`` below): only the exact
# ``-outputdir`` spelling (space or ``=``-joined) redirects the
# object path the progress lines render, so only it flips the owned
# default. Every other directory shape (``-odir``/``-hidir``/...) has
# no evidenced golden impact and rides through untouched, exactly
# like stock.
_CALLER_OUTPUTDIR_SPELLINGS = ("-outputdir",)


def _has_caller_outputdir(words: list[str]) -> bool:
    """Whether flag words carry a caller ``-outputdir`` shape.

    Exactly ``-outputdir`` (whose value the extractor already paired)
    or the ``-outputdir=`` prefix. The testsuite adapter refuses
    ``-outputdir`` outright, so only direct-driver invocations can
    carry it; the frontend builder then keeps the historical forced
    ``-outputdir .`` so caller shapes can never redirect artifacts
    outside the invocation directory.
    """
    for word in words:
        if word in _CALLER_OUTPUTDIR_SPELLINGS:
            return True
        for flag in _CALLER_OUTPUTDIR_SPELLINGS:
            if word.startswith(flag + "="):
                return True
    return False


def bundle_command(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(prog="ghc_jvm.py bundle")
    parser.add_argument("--bundle", required=True)
    parser.add_argument("--entry", required=True)
    level = parser.add_mutually_exclusive_group()
    level.add_argument("-O0", dest="opt", action="store_const", const="-O0")
    level.add_argument("-O1", dest="opt", action="store_const", const="-O1")
    level.add_argument("-O2", dest="opt", action="store_const", const="-O2",
                       help="like GHC: no level above -O2 exists, so -O3+ clamps here")
    level.add_argument("-O", dest="opt", action="store_const", const="-O1",
                       help="bare -O means -O1, like GHC")
    level.add_argument("-Onot", dest="opt", action="store_const", const="-O0",
                       help="-Onot means -O0, like GHC")
    parser.add_argument("--args", required=True, help="the program's argument; write --args=N")
    parser.add_argument("--expected", required=True)
    parser.add_argument("modules", nargs="+")
    # Canonical -O handling lives in extract_opt_level (last wins,
    # -O3+ clamps to -O2); the group above stays for --help display.
    argv, pre_opt, opt_err = extract_opt_level(list(argv))
    if opt_err is not None:
        parser.error(opt_err)
    a = parser.parse_args(argv)
    a.opt = pre_opt or a.opt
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


# ------------------------------------------------------- executable jars
#
# `executable_command` is the canonical source-to-executable-JAR operation
# (Goal 0028 early demo). The installed `jvm-unknown-java25-ghc` wrapper is
# thin: it puts this file's directory on sys.path and calls
# `executable_command(sys.argv[1:])`. The same op runs from a checkout as
# `ghc_jvm.py executable ...` with GHC_JVM_HOME naming an install tree.
#
# Pipeline (the qualified one, no second framework): pinned matching GHC
# frontend (`ghc-jvm-frontend --jstg-out`, --make semantics) -> JSTG v2
# validator (`jstg2`, unskippable) -> compiler (`ghcjvm.compiler.Main
# --require-entry`, which records the entry) -> executable assembly
# (`ghcjvm.compiler.AssembleExecutable` + `ghcjvm.rts.JarMain` manifest).
# `-c`/`-fno-link` selects the compile-only lane instead: the compiler
# runs without `--require-entry`, the classes pass `Loader.check`
# (`ghcjvm.compiler.LoaderCheck`), and the thin compiler jar publishes
# directly -- no `:Main.main` entry, no Main-pruning, no fat-JAR
# packaging. The driver is quiet by default like `ghc`: single-module
# builds print nothing on success (like `ghc -c`), multi-module builds
# print GHC's own `[i of n] Compiling` lines (like `ghc --make`), and
# successful step output otherwise stays silent unless `-v`/`--verbose`
# is passed; a frontend failure forwards the frontend's exact
# stdout/stderr verbatim and exits with the frontend's status.
# An explicit caller `-v0` always silences. PureTH splicing is on by
# default: pure
# splice/quote sources flow to real frontend expansion while impure
# ones fail closed with exit 3 and no artifact (`-fno-pureth` /
# `GHC_JVM_PURETH=0` opts out, `-fpureth` re-enables).
# The user's source compiles fresh every run; only the validated
# boot-library cache (`bootlib.index.json`) is reused, after per-file
# sha256 re-verification. Exit codes mirror `build`: 0 success;
# 1 frontend failed; 2 usage/unsupported option/missing resource;
# 3 validator refused; 4 compiler failed; 5 assembly failed; 6 timeout
# (-c failures of the compiler or loader check report 4).

DEMO_PROG = "jvm-unknown-java25-ghc"
DEMO_VERSION = "jvm-unknown-java25-ghc 0.1 (target jvm-unknown-java25, profile: pinned GHC 9.14 + Temurin 25)"
REQUIRED_JAVA_MAJOR = "25"

# Precompiled from ``REQUIRED_JAVA_MAJOR`` at import (see Note [B3 PureTH
# single-pass scans]): the version probe ran ``re.search`` on a fresh
# f-string pattern per call.
_JAVA_VERSION_RE = re.compile('version "%s(?:[."]|$)' % (REQUIRED_JAVA_MAJOR,))


def install_home(explicit: str | None = None) -> Path:
    """The install prefix: --home wins, then GHC_JVM_HOME, then the prefix
    above this file when it sits at <prefix>/libexec/ghc-jvm/ghc_jvm.py."""
    if explicit:
        return Path(explicit)
    env = os.environ.get("GHC_JVM_HOME")
    if env:
        return Path(env)
    here = Path(__file__).resolve()
    if here.parent.name == "ghc-jvm" and here.parents[1].name == "libexec":
        return here.parents[2]
    return here.parents[1]


def discover_executable_tools(home: Path) -> tuple[dict[str, Path], str | None]:
    """Validate the install tree. Returns (tools, error)."""
    lib = home / "libexec" / "ghc-jvm"
    share = home / "share" / "ghc-jvm"
    tools = {
        "frontend": lib / "frontend" / "bin" / "ghc-jvm-frontend",
        "compiler_jar": lib / "jvm" / "ghc-jvm-compiler.jar",
        "rts_jar": lib / "jvm" / "ghc-jvm-rts.jar",
        "bcprov_jar": lib / "deps" / "bcprov-jdk18on-1.83.jar",
        "rts_classes": lib / "jvm" / "rts",
        "nativedir": lib / "native",
        "licenses": lib / "licenses",
        "bootlib_index": share / "bootlib.index.json",
        "validator_home": lib,
        "validator_pythonpath": lib / "validator-pythonpath.txt",
        "validator_schema": lib / "schemas" / "jstg-v2.schema.json",
        "jdk_home": lib / "jdk-home.txt",
        "frontend_tools": lib / "frontend-tools-path.txt",
    }
    missing = [k for k, p in tools.items() if not p.exists()]
    if missing:
        return tools, f"install tree {home} is missing: {', '.join(missing)}"
    if not (lib / "jstg2").is_dir():
        return tools, f"install tree {home} is missing: jstg2 validator package"
    return tools, None


def read_frontend_tools(lib: Path) -> tuple[list[str], str | None]:
    """The recorded frontend tool PATH (one colon-separated line of absolute
    dirs). Malformed or missing entries fail closed with a reason; the
    caller (never the tool lookup) decides how to report it."""
    try:
        raw = (lib / "frontend-tools-path.txt").read_text(encoding="utf-8").strip()
    except OSError as exc:
        return [], f"frontend tools record unreadable: {exc}"
    dirs = [d for d in raw.split(os.pathsep) if d]
    if not dirs:
        return [], "frontend tools record is empty"
    for d in dirs:
        if not os.path.isabs(d):
            return [], f"frontend tools record has a non-absolute entry: {d}"
        if not Path(d).is_dir():
            return [], f"frontend tools record names a missing dir: {d}"
    return dirs, None


def frontend_env(tools: dict[str, Path]) -> dict[str, str]:
    """Child env for the frontend step: sanitized, with the RECORDED pinned
    tool roots prepended to PATH (so a bare `clang` resolves to the
    declared Nix toolchain even under a minimal ambient PATH). Raises
    ValueError on a malformed record; executable_command pre-validates
    and reports rc 2 instead."""
    base = build_env()
    env = dict(base) if base is not None else dict(os.environ)
    lib = tools["frontend_tools"].parent
    dirs, err = read_frontend_tools(lib)
    if err is not None:
        raise ValueError(err)
    prior = env.get("PATH")
    env["PATH"] = os.pathsep.join(dirs) if not prior else os.pathsep.join(dirs) + os.pathsep + prior
    return env


def validator_env(tools: dict[str, Path]) -> dict[str, str]:
    """Child env for the validator step: sanitized, plus the install's
    recorded jsonschema path (a compile-time Nix dep, never ambient)."""
    base = build_env()
    env = dict(base) if base is not None else dict(os.environ)
    recorded = tools["validator_pythonpath"].read_text(encoding="utf-8").strip()
    if recorded:
        prior = env.get("PYTHONPATH")
        env["PYTHONPATH"] = recorded if not prior else recorded + os.pathsep + prior
    return env


def check_java25(exe: str) -> str | None:
    """Refuse every JDK that is not the pinned Java 25 profile.

    Exact: the version probe must exit 0 and its first line must name
    major 25 (`version "25..."`). Substring matching is NOT used: it
    would accept JDK 250 or stray `25.` diagnostics.
    """
    try:
        r = procgroup.run([exe, "-version"], timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return f"{exe} is not runnable; set JAVA_HOME to pinned Temurin 25"
    out = (r.stderr or "") + (r.stdout or "")
    first = next((ln for ln in out.splitlines() if ln.strip()), "")
    if r.returncode != 0:
        return f"{exe} -version failed (rc={r.returncode}); refusing this JDK"
    # See Note [B3 PureTH single-pass scans].
    if not _JAVA_VERSION_RE.search(first):
        return f"requires Java 25 (got: {first.strip() or 'no version output'}); refusing other JDKs"
    return None


def resolve_java(home: Path) -> str:
    """The demo JDK: JAVA_HOME wins when set, else the install's recorded
    JDK, else PATH. Works with no inherited JAVA_HOME after setup."""
    jh = os.environ.get("JAVA_HOME")
    if jh:
        return str(Path(jh) / "bin" / "java")
    try:
        recorded = (home / "libexec" / "ghc-jvm" / "jdk-home.txt").read_text(encoding="utf-8").strip()
    except OSError:
        recorded = ""
    if recorded:
        return str(Path(recorded) / "bin" / "java")
    return "java"


def load_bootlib_docs(index_path: Path) -> tuple[list[Path], str | None]:
    """Re-verify the validated boot-library cache. Never substitutes: a
    missing/changed/empty index refuses, and only library docs listed here
    are linked (the user's fresh JSTG is compiled separately)."""
    try:
        index = json.loads(index_path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as e:
        return [], f"bootlib index unreadable: {e}"
    if index.get("schema") != 1 or not isinstance(index.get("docs"), list):
        return [], "bootlib index has unknown schema; refusing to guess"
    root = index_path.parent
    docs = []
    for row in index["docs"]:
        if not isinstance(row, dict):
            return [], "bootlib index has a malformed row; refusing to guess"
        p = Path(row["path"]) if os.path.isabs(row.get("path", "")) else root / row.get("path", "")
        if not p.is_file():
            return [], f"bootlib doc missing: {p}"
        if hashlib.sha256(p.read_bytes()).hexdigest() != row.get("sha256"):
            return [], f"bootlib doc changed, refusing substitution: {p}"
        docs.append(p)
    if not docs:
        return [], "bootlib index lists no docs; refusing empty library"
    return docs, None


# Build JVMs (compiler, assembler, prune prevalidation) run under the same
# declared lease as the product: heap 1g + four CPUs. (The OLD build/link
# path keeps its frozen flags; Reexec bounds only the exec'd product.)
BUILD_JVM_OPTS = ["-Xmx1g", "-XX:ActiveProcessorCount=4"]


def jvm_build_argv(exe: str, cp: str, extra: list[str] | None = None) -> list[str]:
    """[exe, *extra, lease flags, -cp, cp] for every executable-op build JVM."""
    return [exe, *(extra or []), *BUILD_JVM_OPTS, "-cp", cp]


def compiler_argv(exe: str, cp: str, jar: str, user_docs: list[str],
                  ref_docs: list[str] | None = None,
                  require_entry: bool = False) -> list[str]:
    """``ghcjvm.compiler.Main`` argv with user-only emission.

    Reference documents ride repeatable ``--ref-doc`` flags (loaded
    for symbol resolution, Admission, and agree, but never compiled);
    user documents stay positional so the output JAR holds exactly
    the freshly compiled modules. The default (``require_entry``
    false, ``ref_docs`` empty) preserves the exact legacy argv; the
    link lane passes ``require_entry`` with boot reference documents
    only when a bound boot archive is reused (see Note [Bound boot
    archive reuse] in
    ``jvm/compiler/src/ghcjvm/compiler/driver/BootArchive.java``).
    """
    argv = [*jvm_build_argv(exe, cp), "ghcjvm.compiler.Main"]
    if require_entry:
        argv += ["--require-entry"]
    for ref in ref_docs or []:
        argv += ["--ref-doc", str(ref)]
    return [*argv, "--jar", str(jar), *[str(d) for d in user_docs]]


# Note [Bound boot archive reuse]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# (Java home: ``jvm/compiler/src/ghcjvm/compiler/driver/BootArchive.java``.)
# The install tree may ship a bound prebuilt boot archive
# (``share/ghc-jvm/boot-archive.jar`` plus ``.sha256`` and
# ``-manifest.json``) carrying the exact classes a fresh full
# compile of the snapshotted boot documents emits. Reuse is never
# assumed: any missing, unreadable, or mismatching artifact (hash,
# manifest version, snapshot index, or toolchain binding) resolves
# to None and the link lane falls back to the ordinary full
# compile. A stale or tampered artifact costs wall time, never
# correctness.
BOOT_ARCHIVE_MANIFEST_VERSION = "boot-archive-manifest/2"


# Opt-in fail-closed boot-archive discipline for managed runs (pixel;
# mirrors Note [Required bound boot archive] in
# native-hs/driver/SourceToJar.hs): when truthy, a fallback compile
# that finds no usable bound archive refuses instead of silently
# recompiling every boot document. Unset/empty/``0`` keeps the legacy
# silent ordinary-compile fallback byte-for-byte.
REQUIRE_BOOT_ARCHIVE_ENV = "GHC_JVM_TEST_REQUIRE_BOOT_ARCHIVE"


def require_boot_archive(environ: dict[str, str] | None = None) -> bool:
    """True when the operator requires a bound boot archive.

    Truthy values are ``1``/``true``/``yes``/``on`` (case-insensitive,
    surrounding whitespace ignored), mirroring the native lane; anything
    else (including unset) keeps the legacy fallback.
    """
    raw = (os.environ if environ is None else environ).get(REQUIRE_BOOT_ARCHIVE_ENV, "")
    return raw.strip().lower() in ("1", "true", "yes", "on")


def boot_archive_for_link(tools: dict[str, Path]) -> Path | None:
    """Usable bound prebuilt boot archive, or None (see Note [Bound
    boot archive reuse] above). Mirrors
    ``ghcjvm.compiler.driver.BootArchive.discover`` exactly: the
    archive hash, the manifest version and archive hash, the
    snapshot index hash, and every producer toolchain hash must
    bind, or nothing is reused."""
    archive, _reason = inspect_boot_archive(tools)
    return archive


def inspect_boot_archive(tools: dict[str, Path]) -> tuple[Path | None, str]:
    """Bound prebuilt boot archive plus the human-readable verdict.

    Returns ``(jar, "")`` when the archive binds exactly (same strict
    checks as :func:`boot_archive_for_link`), else ``(None, reason)``
    naming the first binding that failed: missing files, a digest
    mismatch, a malformed manifest, or an unreadable artifact. The
    reason is diagnostic only (see the ``GHC_JVM_TEST_REQUIRE_BOOT_ARCHIVE``
    gate at the call sites); quiet builds stay silent unless the
    driver runs driver-verbose.
    """
    try:
        share = Path(tools["bootlib_index"]).parent
        jar = share / "boot-archive.jar"
        sha_file = share / "boot-archive.jar.sha256"
        manifest_file = share / "boot-archive-manifest.json"
        missing = [str(p) for p in (jar, sha_file, manifest_file)
                   if not p.is_file()]
        if missing:
            return None, "bound boot archive absent: %s" % ", ".join(missing)
        jar_sha = hashlib.sha256(jar.read_bytes()).hexdigest()
        if jar_sha != sha_file.read_text(encoding="utf-8").strip().lower():
            return None, "bound boot archive digest mismatch: %s" % jar
        try:
            manifest = json.loads(manifest_file.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            return None, "bound boot archive manifest unreadable: %s (%s)" % (manifest_file, exc)
        if not isinstance(manifest, dict):
            return None, "bound boot archive manifest malformed: %s" % manifest_file
        if manifest.get("manifest") != BOOT_ARCHIVE_MANIFEST_VERSION:
            return None, ("bound boot archive manifest version mismatch: %r (want %r)"
                           % (manifest.get("manifest"), BOOT_ARCHIVE_MANIFEST_VERSION))
        archive = manifest.get("archive")
        if not isinstance(archive, dict) or archive.get("sha256") != jar_sha:
            return None, "bound boot archive manifest archive binding mismatch"
        index = manifest.get("index")
        if not isinstance(index, dict):
            return None, "bound boot archive manifest index binding malformed"
        bootlib_index = Path(tools["bootlib_index"])
        if (hashlib.sha256(bootlib_index.read_bytes()).hexdigest()
                != index.get("sha256")):
            return None, "bound boot archive manifest index mismatch"
        tool_files = {"compiler.jar": tools.get("compiler_jar"),
                      "rts.jar": tools.get("rts_jar"),
                      "bcprov.jar": tools.get("bcprov_jar")}
        producer_inputs = manifest.get("producer_inputs")
        if not isinstance(producer_inputs, list):
            return None, "bound boot archive manifest producer inputs malformed"
        for row in producer_inputs:
            if not isinstance(row, dict):
                return None, "bound boot archive manifest producer row malformed"
            tool_file = tool_files.get(row.get("name"))
            if tool_file is None or not Path(tool_file).is_file():
                return None, ("bound boot archive producer input unavailable: %r"
                               % (row.get("name"),))
            if (hashlib.sha256(Path(tool_file).read_bytes()).hexdigest()
                    != row.get("sha256")):
                return None, ("bound boot archive producer input mismatch: %r"
                               % (row.get("name"),))
        return jar, ""
    except (OSError, ValueError) as exc:
        return None, "bound boot archive unreadable: %s" % (exc,)


CHECKOUT_BOOT_SNAPSHOT_DIR = ROOT / ".build" / "boot-archive"


def bound_checkout_boot_archive() -> Path | None:
    """Usable prebuilt boot archive from this checkout, or None.

    Mirrors ``boot_archive_for_link`` (same strict manifest, index,
    and producer-toolchain binding; never assumed), but rooted at
    the checkout's own ``.build/boot-archive`` with the checkout
    build tools instead of an install tree. A stale archive (any
    jar rebuilt since the mint) or a missing one resolves to None
    and the caller keeps the ordinary full compile.
    """
    archive, _reason = inspect_checkout_boot_archive()
    return archive


def inspect_checkout_boot_archive() -> tuple[Path | None, str]:
    """Checkout boot archive plus the human-readable verdict.

    Same binding as :func:`inspect_boot_archive`, rooted at the
    checkout's own ``.build/boot-archive``. Returns ``(None, reason)``
    when the checkout build tools are unavailable or the archive does
    not bind (see the ``GHC_JVM_TEST_REQUIRE_BOOT_ARCHIVE`` gate at
    the call sites).
    """
    index = CHECKOUT_BOOT_SNAPSHOT_DIR / "bootlib.index.json"
    tools: dict[str, Path | None] = {"bootlib_index": index,
                                     "compiler_jar": COMPILER_JAR,
                                     "rts_jar": RTS_JAR,
                                     "bcprov_jar": BCPROV_JAR}
    if any(v is None for v in tools.values()):
        return None, "checkout build tools are unavailable (run `make frontend jvm`)"
    return inspect_boot_archive(tools)  # type: ignore[arg-type]


def partition_snapshot_docs(boot_docs: list[str], index: Path) -> tuple[list[str], list[str]]:
    """Split resolved ``--boot-docs`` into snapshot-bound refs and extras.

    Returns ``(refs, positional)``: ``refs`` are the documents whose
    bytes are members of the bound snapshot index (covered by the
    prebuilt archive, so they ride ``--ref-doc`` and are never
    recompiled); ``positional`` is everything else (the library
    closure and any caller extras, compiled positionally exactly
    like today). An unreadable index or unreadable document degrades
    to all-positional, so the ordinary full compile owns the leg
    instead of failing closed on bookkeeping.
    """
    try:
        raw = json.loads(index.read_bytes().decode("utf-8"))
        rows = raw.get("docs", []) if isinstance(raw, dict) else []
        wanted = {r["sha256"] for r in rows
                  if isinstance(r, dict) and isinstance(r.get("sha256"), str)}
    except (OSError, ValueError):
        return [], list(boot_docs)
    refs, positional = [], []
    for doc in boot_docs:
        try:
            digest = hashlib.sha256(Path(doc).read_bytes()).hexdigest()
        except OSError:
            digest = ""
        (refs if digest in wanted else positional).append(doc)
    return refs, positional


def merge_boot_archive_into_program(user_jar: Path, archive: Path) -> str | None:
    """Append a bound boot archive into a freshly compiled program jar.

    The user image owns the program: its entries (order and bytes)
    are preserved verbatim. Archive entries append in archive order
    (deterministic for fixed inputs); a name already present with
    identical bytes is skipped, ``META-INF/*`` packaging metadata
    from the archive is skipped (the user image owns it), and any
    other same-name/different-bytes collision fails closed.
    Returns None on success, else a refusal reason.
    """
    try:
        with zipfile.ZipFile(archive) as zin:
            archived = [(info, zin.read(info.filename))
                        for info in zin.infolist()]
        with zipfile.ZipFile(user_jar) as zuser:
            present = {info.filename: zuser.read(info.filename)
                       for info in zuser.infolist()}
    except (OSError, ValueError, zipfile.BadZipFile) as exc:
        return f"boot archive merge unreadable ({exc})"
    if not archived:
        return "boot archive has no entries; refusing an empty base"
    extra: list[tuple[zipfile.ZipInfo, bytes]] = []
    for info, data in archived:
        old = present.get(info.filename)
        if old is None:
            if info.filename.startswith("META-INF/"):
                continue
            extra.append((info, data))
        elif old != data and not info.filename.startswith("META-INF/"):
            return (f"boot archive entry collides with the program image: "
                    f"{info.filename}")
    if not extra:
        return None
    try:
        with zipfile.ZipFile(user_jar) as zuser:
            ordered = [(info, zuser.read(info.filename))
                       for info in zuser.infolist()]
        with zipfile.ZipFile(user_jar, "w") as zout:
            for info, data in ordered:
                zout.writestr(info, data)
            for info, data in extra:
                zout.writestr(info, data)
    except (OSError, ValueError, zipfile.BadZipFile) as exc:
        return f"boot archive merge failed ({exc})"
    return None


def docs_fingerprint(paths: list[str]) -> list[str] | None:
    """Ordered sha256 of doc bytes, or None when any file is unreadable."""
    out = []
    for p in paths:
        try:
            out.append(hashlib.sha256(Path(p).read_bytes()).hexdigest())
        except OSError:
            return None
    return out


def check_receipt(tools: dict[str, Path], verbose: bool = False) -> tuple[bool, str]:
    """Ask the index tool whether the installed receipt exactly covers the
    current library + validator + interpreter + frontend. The verdict line
    is echoed to stderr only in driver-verbose mode (the driver's own
    ``-v``/``--verbose``; it explains a full revalidation). GHC ``-v<n>``
    never arms it: quiet and routine-verbosity builds stay byte-silent
    like ``ghc`` so compile goldens compare exactly.
    Any doubt (no receipt file, probe failure, stale) returns False and
    the caller fully validates. Never raises for tool failures."""
    receipt = tools["bootlib_index"].parent / "validation-receipt.json"
    if not receipt.is_file():
        return False, "no receipt"
    helper = Path(__file__).resolve().parent / "demo_bootlib_index.py"
    try:
        r = procgroup.run(
            [sys.executable, "-B", str(helper), "reuse",
             "--index", str(tools["bootlib_index"]),
             "--receipt", str(receipt),
             "--frontend", str(tools["frontend"]),
             "--validator-home", str(tools["validator_home"])],
            timeout=300, env=validator_env(tools))
    except (OSError, subprocess.TimeoutExpired) as exc:
        return False, f"reuse probe failed: {exc}"
    line = next((ln.strip() for ln in reversed((r.stdout or "").splitlines()) if ln.strip()),
                f"rc={r.returncode}")
    if verbose:
        print(f"{DEMO_PROG}: {line}", file=sys.stderr, flush=True)
    return r.returncode == 0, line


# Note [W263 validator exit-3 attribution]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Pixel's temurin-jar JUnit bucketed 368 compile_and_run failures as
# bare ``bad exit code (3)``. Exit 3 has two independent owners: this
# validator refusal and the JVM run lane's link-refused verdict
# (relayed through the testsuite target wrapper's exec, never minted
# by the wrapper itself). The compile-side sites were bare or silent,
# so a validator dying with empty output (or a library fingerprint
# mismatch) was indistinguishable from a run-lane refusal.
# ``_validator_refusal`` now attributes every compile-side refusal
# (lane, validator rc, doc counts, cause) on stderr while keeping the
# exit-3 contract and success-path silence byte-identical.
def _validator_refusal(lane: str, rc: int | None, lib_count: int, user_count: int,
                       cause: str | None = None) -> None:
    """Attribute one validator refusal on stderr (see Note [W263 validator exit-3 attribution]).

    Printed on every refusal path so a bare exit 3 is never the only
    diagnostic: a silently dying validator (crash/signal/import
    failure, empty relayed output) and a library fingerprint
    mismatch both name their lane here. Success paths print nothing,
    preserving byte-identical quiet builds.
    """
    detail = f"lane={lane} rc={rc} lib_docs={lib_count} user_docs={user_count}"
    if cause is not None:
        detail += f" cause={cause}"
    print(f"{DEMO_PROG}: validator refused: {detail}", file=sys.stderr, flush=True)


def validate_docs(tools: dict[str, Path], lib_docs: list[str], user_docs: list[str], timeout: float,
                  mark, done, verbose: bool = False) -> int:
    """Validate library + fresh user docs; 0 on success, 3 on refusal.

    A FRESH receipt proves the library bytes were already validated by
    this exact validator stack, so only the fresh user docs run jstg2;
    anything else (no/stale receipt, library mutation mid-run) falls
    back to full validation, and a mutation across full validation
    refuses. The compiler ALWAYS receives every doc either way.
    Successful steps stay silent unless driver-verbose (the driver's
    own ``-v``/``--verbose``; GHC ``-v<n>`` never arms chatter, so
    routine-verbosity builds stay byte-identical to ``ghc``); refusals
    always report.
    """
    before = docs_fingerprint(lib_docs)
    fresh, _ = check_receipt(tools, verbose)
    if fresh and before is not None:
        if not user_docs:
            if docs_fingerprint(lib_docs) == before:
                return 0
            # See Note [W263 validator exit-3 attribution].
            _validator_refusal("validator[receipt]", None, len(lib_docs),
                               len(user_docs), "library-changed")
            return 3
        mark("validator[receipt]")
        # -B: the validator imports live in the installed tree, which is
        # fingerprinted before/after acceptance; it must never gain caches.
        v = executable_step("validator", [sys.executable, "-B", "-m", "jstg2", *user_docs],
                            tools["validator_home"], timeout, validator_env(tools),
                            quiet_ok=not verbose)
        done("validator[receipt]")
        if v.returncode != 0:
            # See Note [W263 validator exit-3 attribution].
            _validator_refusal("validator[receipt]", v.returncode,
                               len(lib_docs), len(user_docs))
            return 3
        if docs_fingerprint(lib_docs) == before:
            return 0
        print(f"{DEMO_PROG}: library changed during validation; falling back to full validation",
              file=sys.stderr, flush=True)
    mark("validator[full]")
    v = executable_step("validator", [sys.executable, "-B", "-m", "jstg2", *lib_docs, *user_docs],
                        tools["validator_home"], timeout, validator_env(tools),
                        quiet_ok=not verbose)
    done("validator[full]")
    if v.returncode != 0:
        # See Note [W263 validator exit-3 attribution].
        _validator_refusal("validator[full]", v.returncode,
                           len(lib_docs), len(user_docs))
        return 3
    if docs_fingerprint(lib_docs) != before:
        print(f"{DEMO_PROG}: library unreadable or changed during validation; refusing",
              file=sys.stderr, flush=True)
        # See Note [W263 validator exit-3 attribution].
        _validator_refusal("validator[full]", None, len(lib_docs),
                           len(user_docs), "library-changed")
        return 3
    return 0


def executable_step(name: str, argv: list[str], cwd: Path, timeout: float,
                  env: dict[str, str] | None = None, *,
                  quiet_ok: bool = False, verbatim: bool = False) -> subprocess.CompletedProcess:
    """One executable-pipeline step; a timeout ends the whole process group.

    ``verbatim`` forwards the step's stdout to our stdout and its stderr to
    our stderr byte-for-byte, with zero wrapper framing (the frontend
    contract: its diagnostics reach the caller exactly as GHC emitted
    them, and the driver's exit status is the frontend's). ``quiet_ok``
    drops the relayed output when the step succeeds so quiet builds stay
    silent like ``ghc -c``; failures still relay to stderr. Both default
    off, preserving the historical relay-everything-to-stderr behavior for
    the link-path steps.
    """
    if env is None:
        env = build_env()
    try:
        r = procgroup.run(argv, cwd=cwd, timeout=timeout, env=env)
    except subprocess.TimeoutExpired:
        print(f"{DEMO_PROG}: {name} timed out after {timeout:g} s", file=sys.stderr)
        raise SystemExit(TIMED_OUT)
    if verbatim:
        sys.stdout.write(r.stdout or "")
        sys.stdout.flush()
        sys.stderr.write(r.stderr or "")
        sys.stderr.flush()
    elif not (quiet_ok and r.returncode == 0):
        sys.stderr.write(r.stdout or "")
        sys.stderr.write(r.stderr or "")
    return r


def doc_base_separator_bad(doc_base: str) -> bool:
    """True unless the document base is a plain module file stem."""
    return not doc_base or "/" in doc_base or "\\" in doc_base or doc_base in (".", "..")


def lower_worker(args: argparse.Namespace, stage: Path, src: Path, user_docs: list[str]) -> int:
    """Opt-in Haskell worker lowering: run the encoder tool on the selected
    exported user document and write the sidecar the Java bridge discovers.
    Returns 0 on success (or when the flag is absent), 1 on build failure,
    2 on flag usage errors. The compiler re-validates everything; a bad T1
    fails the module loudly there, never silently."""
    spec = getattr(args, "worker_lowering", None)
    if not spec:
        return 0
    enc = getattr(args, "t1_encoder_bin", None)
    if not enc or not Path(enc).is_file():
        print(f"{DEMO_PROG}: --worker-lowering needs an existing --t1-encoder-bin", file=sys.stderr)
        return 2
    if "=" not in spec:
        print(f"{DEMO_PROG}: --worker-lowering wants DOC=unit:module:name:ns, got: {spec}", file=sys.stderr)
        return 2
    doc_base, _, ident = spec.partition("=")
    parts = ident.split(":")
    if not doc_base or len(parts) != 4 or not all(parts):
        print(f"{DEMO_PROG}: --worker-lowering wants DOC=unit:module:name:ns, got: {spec}", file=sys.stderr)
        return 2
    unit, module, name, ns = parts
    want = doc_base + ".jstg.json"
    doc = next((p for p in user_docs if Path(p).name == want), None)
    if doc is None:
        print(f"{DEMO_PROG}: --worker-lowering document {want} not among exported user docs", file=sys.stderr)
        return 1
    doc_bytes = Path(doc).read_bytes()
    # The only Haskell source this script can prove the frontend
    # consumed is `src` itself (it is passed explicitly on the
    # frontend command line). The lowered document's source is bound
    # to that exact file: <doc_base>.hs must BE the compiled source,
    # never merely a same-directory guess. In particular a supplied
    # A.hs declaring `module Main` next to an untouched Main.hs
    # refuses: binding Main.hs would hash a file the frontend never
    # read. Documents reached only through sibling imports likewise
    # refuse until a module-to-file mapping is proven.
    if doc_base_separator_bad(doc_base):
        print(f"{DEMO_PROG}: --worker-lowering document {want} is not a plain module file name",
              file=sys.stderr)
        return 1
    hs = src.parent / (doc_base + ".hs")
    try:
        same_file = hs.resolve() == src.resolve()
    except OSError:
        same_file = False
    if not same_file or not hs.is_file():
        print(f"{DEMO_PROG}: --worker-lowering source {hs} is not the compiled source {src}",
              file=sys.stderr)
        return 1
    try:
        # Production selection: exact qualified identity via the
        # encoder's --worker mode (never the TEST-ONLY short-name CLI).
        r = procgroup.run([str(enc), str(doc), "--worker", unit, module, name, ns],
                          cwd=str(stage), timeout=args.timeout,
                          env=build_env())
    except subprocess.TimeoutExpired:
        print(f"{DEMO_PROG}: worker-encode timed out", file=sys.stderr)
        return 1
    sys.stderr.write(r.stdout or "")
    sys.stderr.write(r.stderr or "")
    if r.returncode != 0:
        print(f"{DEMO_PROG}: worker-encode refused {doc_base} {name}", file=sys.stderr)
        return 1
    t1 = (r.stdout or "").splitlines()
    if len(t1) != 1 or not t1[0].startswith("(irv0 0 ") or any(ord(c) > 127 for c in t1[0]):
        print(f"{DEMO_PROG}: worker-encode emitted no single T1 line", file=sys.stderr)
        return 1
    sidecar = {"doc_sha256": hashlib.sha256(doc_bytes).hexdigest(),
               "source_sha256": hashlib.sha256(hs.read_bytes()).hexdigest(),
               "t1": t1[0],
               "worker": {"module": module, "name": name, "ns": ns, "unit": unit}}
    side_path = str(Path(doc).parent / (doc_base + ".worker.json"))
    # Canonical compact JSON (no spaces): the Java reader requires V1.1 canonical form.
    Path(side_path).write_text(json.dumps(sidecar, sort_keys=True, separators=(",", ":")),
                               encoding="utf-8")
    return 0


def lower_plan(args: argparse.Namespace, stage: Path, src: Path, user_docs: list[str]) -> int:
    """Opt-in whole-method plan lowering: run the native plan encoder on the
    selected exported user document and write the sidecar the Java plan
    bridge discovers. Returns 0 on success (or when the flag is absent),
    1 on build failure, 2 on flag usage errors. The compiler re-validates
    everything (contract, bindings, method target); a bad plan fails the
    module loudly there, never silently. This function chooses no opcodes,
    no slots, and no method labels: the method owner derives
    deterministically (hs/unit/module, the exact rule the verifier
    enforces) and the method name is the caller-supplied
    compiler-resolved b<label>, re-verified at code generation.
    Stable first-target contract: a direct compiler run with
    --trace-phases records the final admitted map as
    `ghc-jvm-compiler: <class>: plan-target <b-label> <worker-key>`
    lines on stderr, independent of any plan sidecar, so the FIRST
    exact target for a fresh worker comes from the compiler instead
    of a guessed bN. Later runs reuse the recorded binding; every
    compile still re-verifies it."""
    spec = getattr(args, "plan_lowering", None)
    if not spec:
        return 0
    enc = getattr(args, "plan_encoder_bin", None)
    if not enc or not Path(enc).is_file():
        print(f"{DEMO_PROG}: --plan-lowering needs an existing --plan-encoder-bin", file=sys.stderr)
        return 2
    method_name = getattr(args, "plan_method_name", None)
    if not method_name:
        print(f"{DEMO_PROG}: --plan-lowering needs --plan-method-name b<label>", file=sys.stderr)
        return 2
    if "=" not in spec:
        print(f"{DEMO_PROG}: --plan-lowering wants DOC=unit:module:name:ns, got: {spec}", file=sys.stderr)
        return 2
    doc_base, _, ident = spec.partition("=")
    parts = ident.split(":")
    if not doc_base or len(parts) != 4 or not all(parts):
        print(f"{DEMO_PROG}: --plan-lowering wants DOC=unit:module:name:ns, got: {spec}", file=sys.stderr)
        return 2
    unit, module, name, ns = parts
    want = doc_base + ".jstg.json"
    doc = next((p for p in user_docs if Path(p).name == want), None)
    if doc is None:
        print(f"{DEMO_PROG}: --plan-lowering document {want} not among exported user docs", file=sys.stderr)
        return 1
    doc_bytes = Path(doc).read_bytes()
    # Same source-binding discipline as the worker lane: the only Haskell
    # source this script can prove the frontend consumed is `src` itself.
    if doc_base_separator_bad(doc_base):
        print(f"{DEMO_PROG}: --plan-lowering document {want} is not a plain module file name",
              file=sys.stderr)
        return 1
    hs = src.parent / (doc_base + ".hs")
    try:
        same_file = hs.resolve() == src.resolve()
    except OSError:
        same_file = False
    if not same_file or not hs.is_file():
        print(f"{DEMO_PROG}: --plan-lowering source {hs} is not the compiled source {src}", file=sys.stderr)
        return 1
    # Unit identifiers are Z-encoded in class paths (ghcjvm.rts.UnitPaths):
    # raw dotted/dashed units are illegal Java class-path segments.
    owner = "hs/" + _encode_unit(unit) + "/" + module.replace(".", "/")
    try:
        # Established-provider digests (hashlib) carried as explicit
        # producer assertions; the encoder is pure projection, the
        # compiler re-checks the doc digest against these exact bytes.
        r = procgroup.run([str(enc), str(doc), "--worker", unit, module, name, ns,
                           "--source", str(hs),
                           "--doc-sha256", hashlib.sha256(doc_bytes).hexdigest(),
                           "--source-sha256", hashlib.sha256(hs.read_bytes()).hexdigest(),
                           "--method-owner", owner, "--method-name", method_name],
                          cwd=str(stage), timeout=args.timeout,
                          env=build_env())
    except subprocess.TimeoutExpired:
        print(f"{DEMO_PROG}: plan-encode timed out", file=sys.stderr)
        return 1
    sys.stderr.write(r.stdout or "")
    sys.stderr.write(r.stderr or "")
    if r.returncode != 0:
        print(f"{DEMO_PROG}: plan-encode refused {doc_base} {name}", file=sys.stderr)
        return 1
    plan_text = r.stdout or ""
    try:
        plan_doc = json.loads(plan_text)
    except ValueError:
        print(f"{DEMO_PROG}: plan-encode emitted no single plan document", file=sys.stderr)
        return 1
    if not isinstance(plan_doc, dict) or plan_doc.get("plan_schema") != 1 \
            or plan_doc.get("profile") != "mplan-blockInt-v1":
        print(f"{DEMO_PROG}: plan-encode emitted no single plan document", file=sys.stderr)
        return 1
    side_path = str(Path(doc).parent / (doc_base + ".plan.json"))
    # Exact encoder bytes: the Java reader requires canonical form and
    # the receipt binds these exact bytes.
    Path(side_path).write_bytes(plan_text.encode("utf-8"))
    return 0


def frontend_typecheck_only(returncode: int, user_docs: list[str]) -> bool:
    """True when a successful frontend run emitted no JSTG documents.

    The only producer of this outcome is the frontend's NoBackend lane
    (effective ``-fno-code``, from argv or an ``OPTIONS_GHC`` pragma;
    see Note [No-code backend is typecheck-only success] in
    ``frontend/app/Main.hs``): GHC typechecked successfully and emitted
    no code, exactly like ``ghc -fno-code``. A nonzero frontend status
    is never typecheck-only (diagnostics failed the compile), and
    documents present always take the normal validator/compiler lane
    (even when ``-fno-code`` merely rides along as a downstream-phase
    value, e.g. ``-optc -fno-code``).
    """
    return returncode == 0 and not user_docs


# Byte-exact GHC diagnostic for ``-o`` with no entry module (oracle
# GHC 9.14.1, ``ghc --make NotMain -o <out>``: exit 1, stdout empty,
# this text on stderr). Quotation marks are U+2018/U+2019, spelled
# here as escapes so the source stays encoding-explicit.
NO_MAIN_OUTPUT_DIAGNOSTIC = (
    "<no location info>: error: [GHC-95379]\n"
    "    Output was redirected with -o, but no output will be generated.\n"
    "    There is no module named \u2018Main\u2019.\n"
    "\n"
)


def compile_only_output_without_main(compile_only: bool, explicit_output: bool,
                                     extra_frontend_args, user_docs) -> str | None:
    """GHC-95379 parity for the compile-only lane: refuse an explicit
    ``-o`` when no entry module was compiled.

    Upstream ``ghc --make <non-Main top> -o <out>`` fails the whole
    build (testsuite ``driver/should_fail:T10895``): the ``-o`` names
    link output, but with no ``Main`` module nothing will be generated.
    The driver's ``-c`` lane runs with ``--make`` semantics over the
    source directory, so the ``--make`` ``-o`` rule applies here --
    even though one-shot ``ghc -c <file> -o <out>`` would merely rename
    its output (the single-source spelling cannot tell the two modes
    apart: ``T10895`` itself arrives suffixed). The refusal fires only
    on the proven shape -- compile-only lane, caller-supplied ``-o``
    (never the driver's own ``<Stem>.jar`` default), a successful
    frontend step that exported documents, and no ``Main`` document
    among them (any ``Main.jstg.json`` in the closure counts, exactly
    like GHC, which links when a ``Main`` module is present; a
    hierarchical ``Foo.Main`` is not the link entry and never counts).

    Two caller-defined entries suppress the refusal, mirroring GHC
    itself: ``-main-is`` (GHC resolves the custom entry and reports
    its own errors -- ``GHC-67120`` for a missing ``main``, GHC-95379
    naming the entry for an unknown module -- and the pinned frontend
    already validated it loudly) and ``-no-hs-main`` (GHC attempts the
    foreign-main link instead of refusing). An empty document set
    never refuses (the ``-fno-code`` typecheck-only lane returns
    earlier with success, exactly like ``ghc --make -fno-code -o``).

    Returns the byte-exact diagnostic (the caller prints it to stderr
    and exits 1), or ``None`` when the build may proceed. The rule
    names no test and no module: it is one general driver semantic.
    """
    if not (compile_only and explicit_output):
        return None
    if not user_docs:
        return None
    if any(Path(p).name == "Main.jstg.json" for p in user_docs):
        return None
    extras = list(extra_frontend_args or [])
    if any(t == "-main-is" or t.startswith("-main-is=")
           for t in extras):
        return None
    if "-no-hs-main" in extras:
        return None
    return NO_MAIN_OUTPUT_DIAGNOSTIC


# ---------------------------------------------------------------------------
# PureTH default-on gate (lane 41: pureth-default-on).
#
# PureTH splicing is ON by default in this driver: marker-free (non-TH)
# sources pass through untouched, marker-carrying sources with a pure
# splice/quote vocabulary pass through to the pinned frontend for real
# expansion, and sources naming impure effects fail closed here with
# an attributed diagnostic (exit 3, no artifact), never reaching an
# interpreter round-trip (INV-COMP-006: zero iserv).
#
# Escape hatch (differential fallback): ``-fno-pureth`` on the command
# line, or ``GHC_JVM_PURETH=0`` (also ``false``/``no``/``off``,
# case-insensitive) in the environment, restores the pre-cutover
# behavior of forwarding every source straight to the frontend.
# ``-fpureth`` explicitly re-enables it. A CLI flag always wins over
# the environment; among CLI flags the last one wins, like GHC ``-f``
# flags. Both spellings are consumed by the driver and never reach
# the frontend (GHC would reject them as unknown flags).
#
# The scan below is the file-local mirror of
# ``GhcJvm.Frontend.PureThSplice`` (``pureThSpliceHook`` with an empty
# define environment) over the raw source text: directive-free sources
# agree with the committed Haskell gate verdict-for-verdict (the
# maintained triad asserts banned-table parity against the ``.hs``
# source). Sources carrying column-zero CPP directives are the
# documented boundary: the Haskell gate threads ``#define``/``#include``
# environments before classifying, while this driver gate classifies
# the raw text (a macro body still names its identifiers, so impure
# bodies fail closed; a macro *name* aliasing an impure effect is
# judged by the Haskell reference gate, not here).
# ---------------------------------------------------------------------------

PURETH_OPT_IN = "-fpureth"
PURETH_OPT_OUT = "-fno-pureth"
PURETH_ENV_VAR = "GHC_JVM_PURETH"

# Splice and quotation markers requiring PureTH attention (mirrors
# ``spliceTokens`` in PureThSplice.hs; a false positive only costs an
# impurity scan, never a wrong refusal).
PURETH_SPLICE_TOKENS = ("$(", "$$(", "[|", "[e|", "[d|", "[t|", "[p|", "[||")

# Single-letter quote brackets are quotation kinds, not quoters.
PURETH_QUOTE_KINDS = frozenset(("e", "d", "t", "p"))

# The blessed pure quasi-quoters (mirrors ``blessedQuoters``).
PURETH_BLESSED_QUOTERS = frozenset(("sql", "regex", "uri", "fmt"))

# (category, token) in deterministic scan order (mirrors
# ``bannedTokens`` in PureThSplice.hs: the same categories, matched
# with token boundaries so a pure identifier that merely contains a
# banned word (``spoke`` vs ``poke``) never refuses). Remediation
# advice lives in the Haskell table; the driver diagnostic points at
# the category and symbol.
PURETH_BANNED_TOKENS: tuple[tuple[str, str], ...] = (
    ("CatRunIO", "runIO"),
    ("CatRunIO", "runQ"),
    ("CatRunIO", "qRunIO"),
    ("CatRunIO", "qAddModFinalizer"),
    ("CatFileIO", "qAddDependentFile"),
    ("CatFileIO", "addDependentFile"),
    ("CatFileIO", "qAddTempFile"),
    ("CatFileIO", "qAddForeignFile"),
    ("CatFileIO", "qAddForeignFilePath"),
    ("CatFileIO", "qAddCorePlugin"),
    ("CatFileIO", "readFile"),
    ("CatFileIO", "writeFile"),
    ("CatDirIO", "getDirectoryContents"),
    ("CatDirIO", "listDirectory"),
    ("CatDirIO", "createDirectory"),
    ("CatDirIO", "getCurrentDirectory"),
    ("CatEnvIO", "getEnv"),
    ("CatEnvIO", "lookupEnv"),
    ("CatClockIO", "getCurrentTime"),
    ("CatClockIO", "getPOSIXTime"),
    ("CatNetworkIO", "socket"),
    ("CatNetworkIO", "getAddrInfo"),
    ("CatProcessIO", "readProcess"),
    ("CatProcessIO", "callProcess"),
    ("CatProcessIO", "createProcess"),
    ("CatForeignPtr", "Foreign.Ptr"),
    ("CatForeignPtr", "FunPtr"),
    ("CatForeignPtr", "Addr#"),
    ("CatStorable", "Storable"),
    ("CatStorable", "sizeOf"),
    ("CatStorable", "peek"),
    ("CatStorable", "poke"),
    ("CatWordSizeProbe", "bitSize"),
    ("CatWordSizeProbe", "finiteBitSize"),
    ("CatSystemInfo", "System.Info"),
    ("CatSystemInfo", "compilerVersion"),
    ("CatForeignImport", "foreign import"),
    ("CatForeignImport", "foreign export"),
    ("CatIservRpc", "iserv"),
    ("CatIservRpc", "dlopen"),
    ("CatUnsafePerform", "unsafePerformIO"),
    ("CatUnsafePerform", "unsafeDupablePerformIO"),
    ("CatUnsafePerform", "unsafeInterleaveIO"),
    ("CatFileIO", "appendFile"),
    ("CatFileIO", "withFile"),
    ("CatFileIO", "openFile"),
    ("CatFileIO", "hGetContents"),
    ("CatFileIO", "hPutStr"),
    ("CatFileIO", "doesFileExist"),
    ("CatFileIO", "getFileSize"),
    ("CatDirIO", "doesDirectoryExist"),
    ("CatDirIO", "setCurrentDirectory"),
    ("CatEnvIO", "getEnvironment"),
    ("CatEnvIO", "setEnv"),
    ("CatClockIO", "getCPUTime"),
    ("CatNetworkIO", "connect"),
    ("CatNetworkIO", "simpleHttp"),
    ("CatProcessIO", "readCreateProcess"),
    ("CatProcessIO", "getProcessID"),
    ("CatForeignPtr", "Foreign.ForeignPtr"),
    ("CatForeignPtr", "Foreign.StablePtr"),
    ("CatForeignPtr", "Ptr"),
    ("CatStorable", "alignment"),
    ("CatStorable", "peekByteOff"),
    ("CatStorable", "pokeByteOff"),
    ("CatWordSizeProbe", "bitSizeMaybe"),
    ("CatWordSizeProbe", "wordSizeAsInt"),
    ("CatWordSizeProbe", "intSizeInBits"),
    ("CatEndiannessProbe", "getSystemEndianness"),
    ("CatEndiannessProbe", "targetByteOrder"),
    ("CatIservRpc", "dlsym"),
)


def _pureth_is_token_char(ch: str) -> bool:
    """Identifier characters for boundary purposes (mirrors
    ``isTokenChar``: dots excluded so qualified names still match)."""
    return ("a" <= ch <= "z" or "A" <= ch <= "Z" or "0" <= ch <= "9"
            or ch in "_'#")


def _pureth_token_hit(token: str, source: str) -> bool:
    """Token match with identifier boundaries (mirrors ``tokenHit``)."""
    start = 0
    while True:
        at = source.find(token, start)
        if at < 0:
            return False
        before_ok = at == 0 or not _pureth_is_token_char(source[at - 1])
        end = at + len(token)
        after_ok = end >= len(source) or not _pureth_is_token_char(source[end])
        if before_ok and after_ok:
            return True
        start = at + 1


def _pureth_is_ascii_letter(ch: str) -> bool:
    """ASCII letter test (mirrors ``isQuoterHead`` exactly)."""
    return "a" <= ch <= "z" or "A" <= ch <= "Z"


def _pureth_span_quoter_at(source: str, start: int) -> tuple[str, int] | None:
    """Quoter name and ``|`` index at ``start`` (mirrors ``spanQuoter``).

    Index-based twin of the old slicing helper: the caller guarantees
    ``source[start]`` is an ASCII letter (as both call sites check), so
    the scan starts at ``start + 1`` and no ``source[start:]`` copy is
    made. Returns ``(name, pipe_index)`` or ``None`` exactly when the
    old helper returned a pair or ``None``.
    """
    i = start + 1
    n = len(source)
    while i < n and (_pureth_is_ascii_letter(source[i])
                     or "0" <= source[i] <= "9" or source[i] in "_'"):
        i += 1
    if i < n and source[i] == "|":
        return source[start:i], i
    return None


def _pureth_find_quasi(source: str) -> str | None:
    """First quasi-quoter name in the source, if any (mirrors ``findQuasi``)."""
    i = 0
    while i < len(source):
        if source[i] == "[" and i + 1 < len(source) \
                and _pureth_is_ascii_letter(source[i + 1]):
            # See Note [B3 PureTH single-pass scans]: index arithmetic
            # replaces the ``source[i + 1:]`` copy; ``pipe + 1`` is the
            # old ``i + 1 + len(name) + 1``.
            hit = _pureth_span_quoter_at(source, i + 1)
            if hit is not None:
                name, pipe = hit
                if name not in PURETH_QUOTE_KINDS:
                    return name
                i = pipe + 1
                continue
        i += 1
    return None


def pureth_has_splice_markers(source: str) -> bool:
    """Whether the source carries any splice or quotation marker
    (mirrors ``hasSpliceMarkers``). A single-dollar ``$name`` splice
    counts as well; a false positive only costs a scan."""
    return (any(tok in source for tok in PURETH_SPLICE_TOKENS)
            or _pureth_has_dollar_name(source)
            or _pureth_find_quasi(source) is not None)


def _pureth_has_dollar_name(source: str) -> bool:
    """Whether the source carries a single-dollar ``$name`` splice:
    a ``$`` followed by a name-start character (mirrors
    ``hasDollarNameSplice``)."""
    # See Note [B3 PureTH single-pass scans]: one C-level scan instead
    # of a per-character Python loop; ``[A-Za-z_]`` is exactly the
    # name-start test above (a trailing lone ``$`` cannot match).
    return _PURETH_DOLLAR_NAME_RE.search(source) is not None


def pureth_has_executable_splice(gate: str) -> bool:
    """Whether the gate text carries a compile-time splice position.

    Mirrors ``hasExecutableSplice``.
    See Note [PureTH splice-scoped admission].
    An untyped ``$(...)`` or typed ``$$(...)`` splice, a
    single-dollar ``$name`` splice, or a top-level ``do`` line, which
    the oracle parses as a declaration splice. Bracket quotations on
    their own are data, and quasi-quoters need no clause: an unknown
    one fails closed in the quoter check first, while a blessed one
    executes nothing the banned table polices. Runs on the
    dependency-stripped raw source (this lane documents the raw-text
    boundary); strings or comments can only over-trigger toward a
    scan, never toward a wrong admission, because the banned table
    still judges every executable unit.
    """
    n = len(gate)
    i = 0
    while i < n:
        if gate[i] == "$" and i + 1 < n:
            following = gate[i + 1]
            if following == "(":
                return True
            if following == "$" and i + 2 < n and gate[i + 2] == "(":
                return True
            if ("a" <= following <= "z") or ("A" <= following <= "Z") \
                    or following == "_":
                return True
        i += 1
    for line in gate.split("\n"):
        if line.startswith("do") and (len(line) == 2
                                      or not _pureth_is_token_char(line[2])):
            return True
    return False


def _pureth_has_empty_splice(source: str) -> bool:
    """Whether the source carries an empty splice (mirrors
    ``hasEmptySplice``)."""
    for marker in ("$$(", "$("):
        start = 0
        while True:
            at = source.find(marker, start)
            if at < 0:
                break
            # See Note [B3 PureTH single-pass scans].
            if _PURETH_EMPTY_CLOSE_RE.match(source, at + len(marker)):
                return True
            start = at + 1
    return False


def _pureth_has_unclosed_quasi(source: str) -> bool:
    """Whether the source opens a quasi-quote that never closes
    (mirrors ``hasUnclosedQuasi``)."""
    i = 0
    # See Note [B3 PureTH single-pass scans]: ``find`` with a start
    # offset replaces the ``source[...]`` tail copies (``in`` on a
    # slice copies the tail); a missing closer is found identically.
    n = len(source)
    while i < n:
        if source.startswith("[|", i):
            if source.find("|]", i + 2) < 0:
                return True
            i += 2
            continue
        if source[i] == "[" and i + 1 < n \
                and _pureth_is_ascii_letter(source[i + 1]):
            hit = _pureth_span_quoter_at(source, i + 1)
            if hit is not None:
                if source.find("|]", hit[1] + 1) < 0:
                    return True
                i = hit[1] + 1
                continue
        i += 1
    return False


def _pureth_is_sandboxed_dep(path: str) -> bool:
    """Whether a ``qAddDependentFile`` path stays inside the hermetic
    sandbox (mirrors ``isSandboxedDepPath``)."""
    if not path or "\0" in path:
        return False
    if path[0] in ("/", "\\"):
        return False
    if len(path) >= 2 and path[1] == ":" \
            and _pureth_is_ascii_letter(path[0]):
        return False
    # See Note [B3 PureTH single-pass scans].
    return all(seg != ".." for seg in _PURETH_PATH_SEP_RE.split(path))


def _pureth_strip_sandboxed_deps(source: str) -> str:
    """Blank sandboxed ``qAddDependentFile`` / ``addDependentFile``
    ``"path"`` occurrences (mirrors ``stripSandboxedDeps``); anything
    else stays visible and fails closed through the banned table."""
    syms = ("qAddDependentFile", "addDependentFile")

    def is_tok(ch: str | None) -> bool:
        return ch is not None and _pureth_is_token_char(ch)

    out: list[str] = []
    i = 0
    while i < len(source):
        # See Note [B3 PureTH single-pass scans]: one tuple ``startswith``
        # (single C call) replaces the generator of per-symbol probes;
        # first characters (``q``/``a``) are distinct so at most one
        # symbol matches.
        sym = ""
        if source.startswith(syms, i):
            sym = syms[0] if source.startswith(syms[0], i) else syms[1]
        if sym \
                and not is_tok(source[i - 1] if i > 0 else None) \
                and not is_tok(source[i + len(sym)] if i + len(sym) < len(source) else None):
            j = i + len(sym)
            while j < len(source) and source[j] in " \t\n\r":
                j += 1
            if j < len(source) and source[j] == '"':
                k = j + 1
                body: list[str] = []
                closed = False
                while k < len(source):
                    c = source[k]
                    if c == "\\" and k + 1 < len(source):
                        body.append(source[k + 1])
                        k += 2
                        continue
                    if c == '"':
                        closed = True
                        break
                    body.append(c)
                    k += 1
                if closed and _pureth_is_sandboxed_dep("".join(body)):
                    out.append(" " * (k + 1 - i))
                    i = k + 1
                    continue
        out.append(source[i])
        i += 1
    return "".join(out)


# Note [PureTH quote-mask parity]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Quotation payloads (``[| |]``, ``[e| |]``, ``[d| |]``, ``[t| |]``,
# ``[p| |]``, ``[|| ||]``) and type/class declaration binders can never
# execute at compile time, so the banned-table scan only sees regions
# the oracle actually evaluates while expanding splices -- exactly the
# ``PureThQuoteMask`` masking the in-JVM lane applies.
# See Note [PureTH Slice 3 splice shapes] in the frontend hook.
# This cold lane
# documents the raw-text boundary (no CPP expansion, unlike the Java
# and Haskell lanes), so the mask runs on the dependency-stripped raw
# source: a ``[d|`` opener inside a string literal would over-blank,
# exactly as scanning the raw source can already over-trigger toward a
# scan -- both stay on the refusal side, never toward a wrong
# admission, and the parity sweep in
# ``tests/foundation/test_pixel_th_next_cluster_triad.py`` pins
# file-by-file agreement with the Java lane over the real corpus.
def _pureth_is_splice_name_start(ch: str) -> bool:
    """First character of a single-dollar splice name (mirrors
    ``isSpliceNameStart`` in ``PureThQuoteMask``)."""
    return ("a" <= ch <= "z" or "A" <= ch <= "Z" or ch == "_")


def _pureth_is_splice_name_char(ch: str) -> bool:
    """Continuation character of a single-dollar splice name (mirrors
    ``isSpliceNameChar`` in ``PureThQuoteMask``)."""
    return _pureth_is_splice_name_start(ch) or "0" <= ch <= "9" or ch == "'"


def _pureth_is_gate_blank(ch: str) -> bool:
    """Horizontal blank characters (mirrors ``isGateBlank``: newlines
    delimit binder lines)."""
    return ch in " \t\r"


def _pureth_quote_kind_open_at(gate: str, at: int, end: int) -> str | None:
    """Bracket-kind quotation opener at ``at`` (``[|``, ``[e|``,
    ``[d|``, ``[t|``, ``[p|``, ``[||``), or ``None`` (mirrors
    ``quoteKindOpenAt``)."""
    if at + 1 >= end or gate[at] != "[":
        return None
    if gate[at + 1] == "|":
        if at + 2 < end and gate[at + 2] == "|":
            return "[||"
        return "[|"
    if at + 2 < end and gate[at + 2] == "|" and gate[at + 1] in "edtp":
        return gate[at:at + 3]
    return None


def _pureth_named_quoter_open_at(gate: str, at: int, end: int) -> str | None:
    """Named quasi-quote opener at ``at`` (``[name|``, quote kinds
    excluded), or ``None`` (mirrors ``namedQuoterOpenAt``)."""
    if at >= end or gate[at] != "[" or at + 1 >= end:
        return None
    nxt = gate[at + 1]
    if not ("a" <= nxt <= "z" or "A" <= nxt <= "Z"):
        return None
    k = at + 2
    while k < end and (("a" <= gate[k] <= "z" or "A" <= gate[k] <= "Z")
                       or "0" <= gate[k] <= "9" or gate[k] in "_'"):
        k += 1
    if k >= end or gate[k] != "|":
        return None
    # See Note [B3 PureTH single-pass scans]: a one-character slice is
    # in the 4-tuple exactly when the character is in the quote-kind
    # set, with no slice copy.
    if k - (at + 1) == 1 and gate[at + 1] in PURETH_QUOTE_KINDS:
        return None
    return gate[at:k + 1]


def _pureth_copy_balanced_splice(gate: str, at: int, end: int,
                                 out: list[str]) -> int:
    """Copy a balanced ``$(...)`` / ``$$(...)`` splice opening at
    ``at`` verbatim; return the index just past the balancing paren,
    or ``-1`` when unbalanced (mirrors ``copyBalancedSplice``)."""
    depth = 0
    i = at
    while i < end:
        c = gate[i]
        out.append(c)
        i += 1
        if c == "(":
            depth += 1
        elif c == ")":
            depth -= 1
            if depth == 0:
                return i
    return -1


def _pureth_blank_quote_body_into(gate: str, at: int, end: int, closer: str,
                                  body: list[str]) -> int:
    """Blank one quotation body up to (and past) ``closer`` into
    ``body``; nested executable positions stay verbatim, everything
    else blanks with newlines preserved. Return the index just past
    ``closer``, or ``-1`` when no closer follows (mirrors
    ``blankQuoteBodyInto``)."""
    i = at
    while i < end:
        if gate.startswith(closer, i):
            body.append(closer)
            return i + len(closer)
        c = gate[i]
        if c == "$" and i + 1 < end and gate[i + 1] == "(":
            after = _pureth_copy_balanced_splice(gate, i, end, body)
            if after < 0:
                return -1
            i = after
            continue
        if c == "$" and gate.startswith("$(", i + 1):
            after = _pureth_copy_balanced_splice(gate, i, end, body)
            if after < 0:
                return -1
            i = after
            continue
        if c == "$" and i + 1 < end and _pureth_is_splice_name_start(gate[i + 1]):
            j = i + 1
            body.append("$")
            while j < end and _pureth_is_splice_name_char(gate[j]):
                body.append(gate[j])
                j += 1
            i = j
            continue
        opener = _pureth_quote_kind_open_at(gate, i, end)
        if opener is not None:
            nested_closer = "||]" if opener == "[||" else "|]"
            nested: list[str] = []
            after = _pureth_blank_quote_body_into(gate, i + len(opener), end,
                                                  nested_closer, nested)
            if after < 0:
                return -1
            body.append(opener)
            body.extend(nested)
            i = after
            continue
        named = _pureth_named_quoter_open_at(gate, i, end)
        if named is not None:
            body.append(named)
            i += len(named)
            continue
        body.append("\n" if c == "\n" else " ")
        i += 1
    return -1


def _pureth_mask_quote_bodies(gate: str) -> str:
    """Copy ``gate`` with bracket-kind quotation bodies blanked
    (mirrors ``maskQuoteBodies``)."""
    out: list[str] = []
    i, end = 0, len(gate)
    while i < end:
        opener = _pureth_quote_kind_open_at(gate, i, end)
        if opener is None:
            out.append(gate[i])
            i += 1
            continue
        closer = "||]" if opener == "[||" else "|]"
        body: list[str] = []
        after = _pureth_blank_quote_body_into(gate, i + len(opener), end,
                                              closer, body)
        if after < 0:
            out.append(gate[i:end])
            return "".join(out)
        out.append(opener)
        out.extend(body)
        i = after
    return "".join(out)


def _pureth_mask_declaration_binders(gate: str) -> str:
    """Blank type/class declaration binders line by line (mirrors
    ``maskDeclarationBinders``)."""
    out: list[str] = []
    for line in gate.split("\n"):
        out.append(_pureth_mask_binder_on_line(line))
    return "\n".join(out)


def _pureth_mask_binder_on_line(line: str) -> str:
    """Blank the declaration binder on one line, if any (mirrors
    ``maskBinderOnLine``)."""
    stop = len(line)
    i = 0
    while i < stop and _pureth_is_gate_blank(line[i]):
        i += 1
    keyword = None
    for cand in ("class", "data", "newtype", "type"):
        if line.startswith(cand, i) and (i + len(cand) == stop
                                         or not _pureth_is_splice_name_char(
                                             line[i + len(cand)])):
            keyword = cand
            break
    if keyword is None:
        return line
    j = i + len(keyword)
    while j < stop and _pureth_is_gate_blank(line[j]):
        j += 1
    if keyword in ("data", "type"):
        k = j
        while k < stop and _pureth_is_splice_name_char(line[k]):
            k += 1
        word = line[j:k]
        if word == "instance":
            return line
        if word == "family":
            j = k
            while j < stop and _pureth_is_gate_blank(line[j]):
                j += 1
    name_at = j
    if name_at >= stop or not _pureth_is_splice_name_start(line[name_at]):
        return line
    name_end = name_at
    while name_end < stop and _pureth_is_splice_name_char(line[name_end]):
        name_end += 1
    return line[:name_at] + " " * (name_end - name_at) + line[name_end:]


def _pureth_mask_inert_quote_regions(gate: str) -> str:
    """Blank inert quotation bodies and declaration binders (mirrors
    ``maskInertQuoteRegions``). Inputs without quotations or binders
    pass through byte-identical."""
    return _pureth_mask_declaration_binders(_pureth_mask_quote_bodies(gate))


def pureth_find_impurity(source: str) -> tuple[str, str] | None:
    """First impurity finding in deterministic table order, if any:
    ``(category, symbol)`` (mirrors ``findImpurity`` over raw source).
    ``None`` means the source is clean for hermetic splice expansion."""
    gate = _pureth_mask_inert_quote_regions(
        _pureth_strip_sandboxed_deps(source))
    # See Note [PureTH splice-scoped admission] in
    # ``frontend/src/GhcJvm/Frontend/PureThSplice.hs``: units with no
    # executable splice position skip the banned table; ill-scoped
    # shapes and unknown quoters still fail closed below.
    if pureth_has_executable_splice(gate):
        # See Note [B3 PureTH single-pass scans]: one lookahead-regex
        # pass collects every boundary-matching token; the table-order
        # select below returns exactly the old first hit (tokens are
        # unique, so a set holds the same existence facts as the ~70
        # ``find`` scans).
        present = {m.group(1) for m in _PURETH_BANNED_RE.finditer(gate)}
        for category, token in PURETH_BANNED_TOKENS:
            if token in present:
                return (category, token)
    quoter = _pureth_find_quasi(gate)
    if quoter is not None and quoter not in PURETH_BLESSED_QUOTERS:
        return ("CatRunIO", "quasiquoter " + quoter)
    if _pureth_has_empty_splice(gate):
        return ("CatRunIO", "empty splice")
    if _pureth_has_unclosed_quasi(gate):
        return ("CatRunIO", "unclosed quasiquoter")
    return None


def pureth_gate_source(module: str, source: str) -> str | None:
    """Classify one source for default-on PureTH (mirrors
    ``pureThSpliceHook``): marker-free sources pass untouched, pure
    splice sources pass through for frontend expansion, impure sources
    return an attributed refusal diagnostic. Never raises on ``str``
    input; never performs I/O."""
    if not pureth_has_splice_markers(source):
        return None
    hit = pureth_find_impurity(source)
    if hit is None:
        return None
    category, symbol = hit
    return ("pureth: module " + module + " refused [" + category + "] "
            + symbol + " -- express the splice purely (no iserv)")


# Note [PureTH cold-lane sibling fast-fail]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The in-JVM lanes classify the entry plus every sibling the oracle
# compiles with it (``PureThPhaseHook.checkSiblingSources``: same-dir
# imports and includes, transitively bounded). The cold lane used to
# classify only the entry file, so an impure helper behind a pure
# entry burned the full 207-document link compile into a
# COMPILE_TIMEOUT (testsuite ``th:T25083``/``th:T7064``) instead of
# refusing in milliseconds. ``pureth_gate_tree`` closes that gap with
# a bounded same-directory walk over the entry's ``import`` lines
# (transitive, visited, depth/cap bounded exactly like the Java
# walk's 8/128): resolution is deliberately syntactic (no CPP
# expansion, no quote-``#include`` threading) so the scan stays
# dependency-free; a macro-hidden import the walk cannot see is
# judged exactly as before (entry-only), never refused on a guess.
# Unreadable siblings pass: the frontend owns the genuine
# missing-file diagnostic and this gate must not mask it. See Note
# [PureTH default-on fast-fail wiring] in
# ``jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java``.
PURETH_SIBLING_MAX_DEPTH = 8
PURETH_SIBLING_CAP = 128

# Note [B3 PureTH single-pass scans]:
# The PureTH cold-lane scanners are hot on large generated sources, so
# every repeated ``re.<op>`` inline compile is hoisted to one module
# import (the import-line pattern eagerly: the lazy getter recompiled
# nothing after the first call but paid a function call plus
# ``import re`` statement on every import line). Concretely:
# ``_JAVA_VERSION_RE`` (version probe), ``_IMPORT_LINE_RE`` (sibling
# import lines), ``_PURETH_DOLLAR_NAME_RE`` (the old per-character
# ``$name`` Python loop is one C scan), ``_PURETH_EMPTY_CLOSE_RE``
# (empty-splice closers), ``_PURETH_PATH_SEP_RE`` (sandbox path
# separators), ``_PURETH_MODULE_RE`` (module headers),
# ``_PURETH_SHA_RE`` (attestation digests), and ``_PURETH_BANNED_RE``
# (below). Slice copies (``source[i + 1:]``) become index arithmetic
# via ``_pureth_span_quoter_at``; the ``queue.pop(0)`` BFS becomes a
# head index; the ``{- -}`` comment strip builds the line in one
# pass; and the ~70 banned-token ``find`` loop becomes one combined
# lookahead-regex pass whose hit set is resolved in deterministic
# table order (tokens are unique, so the first table hit is unchanged
# -- see ``test_banned_token_table_unique``). Every diagnostic string
# and verdict is unchanged.
_IMPORT_LINE_RE = re.compile(
    r"^[ \t]*import[ \t]+"
    r"(?:qualified[ \t]+)?(?:safe[ \t]+)?"
    r"(?:\{-#\s*SOURCE\s*#\-\}[ \t]+)?"
    r"([A-Z][\w.']*)")
_PURETH_DOLLAR_NAME_RE = re.compile(r"\$[A-Za-z_]")
_PURETH_EMPTY_CLOSE_RE = re.compile(r"[ \t\n\r]*\)")
_PURETH_PATH_SEP_RE = re.compile(r"[/\\]")
_PURETH_MODULE_RE = re.compile(r"\s*module\s+([A-Za-z][\w.']*)")
_PURETH_SHA_RE = re.compile(r"[0-9a-f]{64}")
_PURETH_BANNED_RE = re.compile(
    "(?=(?<![A-Za-z0-9_'#])("
    + "|".join(re.escape(_tok) for _, _tok in PURETH_BANNED_TOKENS)
    + r")(?![A-Za-z0-9_'#]))")


def _pureth_strip_line_block_comments(code: str) -> tuple[str, bool]:
    """Strip one-line ``{- -}`` spans, each replaced by one space.

    Single left-to-right pass: the old loop rebuilt the whole line per
    comment (``code[:start] + " " + code[end + 2:]``, O(comments x
    line)). Pairing is identical (first ``{-}`` with the first
    following ``-}``); an unclosed opener truncates the tail exactly
    like the old ``code[:start]``. Returns ``(stripped, unclosed)``.
    """
    pieces: list[str] = []
    pos = 0
    while True:
        start = code.find("{-", pos)
        if start < 0:
            pieces.append(code[pos:])
            return "".join(pieces), False
        end = code.find("-}", start + 2)
        if end < 0:
            pieces.append(code[pos:start])
            return "".join(pieces), True
        pieces.append(code[pos:start])
        pieces.append(" ")
        pos = end + 2


def pureth_sibling_modules(source: str) -> list[str]:
    """Module names from the source's ``import`` lines (mirrors
    ``PureThPhaseHook.importsOfText`` modulo CPP expansion: one
    module per line, ``--`` and ``{- -}`` comments cut). Never
    raises on ``str`` input."""
    out: list[str] = []
    in_block = False
    for line in source.splitlines():
        code = line
        if in_block:
            end = code.find("-}")
            if end < 0:
                continue
            code = code[end + 2:]
            in_block = False
        # See Note [B3 PureTH single-pass scans].
        code, unclosed = _pureth_strip_line_block_comments(code)
        if unclosed:
            in_block = True
        cut = code.find("--")
        if cut >= 0:
            code = code[:cut]
        match = _IMPORT_LINE_RE.match(code)
        if match is not None:
            out.append(match.group(1))
    return out


def _pureth_import_dirs(extra_frontend_args: list[str],
                        start_dir: str) -> list[str]:
    """Where sibling imports resolve (mirrors
    ``PureThPhaseHook.importDirsFromFlags``): the entry's own
    directory first, then joined ``-i<dir>`` spellings resolved
    against the invocation directory."""
    dirs = [start_dir]
    for tok in extra_frontend_args or []:
        if tok.startswith("-i") and len(tok) > 2:
            dirs.append(tok[2:])
    return dirs


def pureth_gate_tree(source_path: str, source_text: str,
                     extra_frontend_args: list[str] | None = None,
                     invocation_cwd: str | None = None) -> str | None:
    """Classify the entry plus its bounded sibling imports (see Note
    [PureTH cold-lane sibling fast-fail]). The entry refusal wins;
    otherwise the first impure sibling refuses with a ``(via
    <entry>)`` attribution naming the top module. Pass-through and
    unreadable-skip semantics match ``pureth_gate_source``; never
    raises on ``str`` input, never reads outside the resolved
    sibling directories."""
    import os as _os
    entry_module = pureth_module_of(source_path, source_text)
    refusal = pureth_gate_source(entry_module, source_text)
    if refusal is not None:
        return refusal
    start_dir = _os.path.dirname(_os.path.abspath(source_path))
    if not start_dir:
        return None
    cwd = invocation_cwd or _os.getcwd()
    dirs: list[str] = []
    for raw in _pureth_import_dirs(extra_frontend_args or [], start_dir):
        if _os.path.isabs(raw):
            dirs.append(_os.path.normpath(raw))
        else:
            dirs.append(_os.path.normpath(_os.path.join(cwd, raw)))
    entry_abs = _os.path.normpath(_os.path.abspath(source_path))
    visited = {entry_abs}
    queue: list[tuple[str, int]] = [
        (mod, 0) for mod in pureth_sibling_modules(source_text)]
    classified = 0
    # See Note [B3 PureTH single-pass scans]: dequeuing from the front
    # memmoves the whole backlog per dequeue (O(N^2) on wide sibling
    # fans); the head index dequeues in O(1) with identical FIFO order.
    qh = 0
    while qh < len(queue) and classified < PURETH_SIBLING_CAP:
        module, depth = queue[qh]
        qh += 1
        rel = module.replace(".", _os.path.sep)
        candidate = None
        for base in dirs:
            for ext in (".hs", ".lhs"):
                path = _os.path.normpath(_os.path.join(base, rel + ext))
                if path in visited:
                    candidate = False
                    break
                if _os.path.isfile(path):
                    candidate = path
                    break
            if candidate is not None:
                break
        if not candidate:
            continue
        visited.add(candidate)
        classified += 1
        try:
            with open(candidate, encoding="utf-8") as handle:
                dep_text = handle.read()
        except OSError:
            continue
        hit = pureth_gate_source(
            pureth_module_of(candidate, dep_text), dep_text)
        if hit is not None:
            return hit + " (via " + entry_module + ")"
        if depth < PURETH_SIBLING_MAX_DEPTH:
            for mod in pureth_sibling_modules(dep_text):
                queue.append((mod, depth + 1))
    return None


def split_pureth_flags(extra: list[str]) -> tuple[list[str], str | None]:
    """Pull driver-level ``-fpureth``/``-fno-pureth`` out of the
    frontend-bound extras. Returns ``(cleaned, decision)`` where
    *decision* is ``"on"``/``"off"`` from the last flag seen, or
    ``None`` when neither was passed."""
    cleaned: list[str] = []
    decision: str | None = None
    for tok in extra:
        if tok == PURETH_OPT_IN:
            decision = "on"
        elif tok == PURETH_OPT_OUT:
            decision = "off"
        else:
            cleaned.append(tok)
    return cleaned, decision


def pureth_is_enabled(cli: str | None, env: dict[str, str] | None = None) -> tuple[bool, str | None]:
    """Resolve whether default-on PureTH applies. The CLI decision
    (``split_pureth_flags``) always wins; otherwise ``GHC_JVM_PURETH``
    ``0``/``false``/``no``/``off`` disables and ``1``/``true``/
    ``yes``/``on`` (or unset/empty) enables. Returns
    ``(enabled, error)``: an unrecognized non-empty env value is a
    usage error, never a silent default."""
    if cli == "off":
        return False, None
    if cli == "on":
        return True, None
    raw = (env if env is not None else os.environ).get(PURETH_ENV_VAR, "")
    norm = raw.strip().lower()
    if norm in ("", "1", "true", "yes", "on"):
        return True, None
    if norm in ("0", "false", "no", "off"):
        return False, None
    return True, (PURETH_ENV_VAR + "=" + raw
                  + ": expected 0/1, true/false, yes/no, or on/off")


def pureth_module_of(source_path: str, source: str) -> str:
    """Module name for PureTH diagnostics: the ``module M`` header when
    present, else the file stem (deterministic either way)."""
    # See Note [B3 PureTH single-pass scans].
    match = _PURETH_MODULE_RE.match(source)
    if match:
        return match.group(1)
    return Path(source_path).stem


def executable_frontend_argv(args: argparse.Namespace, tools: dict[str, Path],
                             src: Path, stage: Path) -> list[str]:
    """Frontend argv for the executable pipeline.

    The pinned frontend runs with ``--jstg-out``, the bare opt level,
    ``-no-link``, a fresh owned ``-outputdir``, ``-i`` over the source's
    own directory, and the source operand exactly as the caller spelled
    it (see Note [Frontend source spelling is caller-relative] below).
    Caller-supplied GHC
    flags (``extra_frontend_args``: ``-d``/``-f``/``-W``/``-X`` single
    tokens such as the upstream ``TEST_HC_OPTS`` diagnostic baseline,
    plus the WO-COMPILE-TRIAGE passthrough shapes (extended by
    WO-STDERR-FRONTEND-GAP) -- boolean ``-w``/``-haddock``/``-cpp``/
    ``-no-hs-main``/``-static``/``-hide-all-packages``/``-prof``/``-fhpc``/
    ``-threaded``,
    joined ``-D``/``-U``/``-I``/``-i`` and lone ``-I``/``-i``/
    ``-D``/``-U``/``-RTS``, ``-v<n>``, value-taking ``-package``/
    ``-package-db``/``-package-env``/``-main-is``/``-this-unit-id``/
    ``-with-rtsopts``/
    ``-outputdir``/``-odir``/``-hidir``/``-stubdir``/``-dumpdir``/
    ``-fplugin``/``-dinline-check``/``-optc``/... pairs
    (plus their ``=``-joined spellings), ``+RTS ... -RTS`` brackets,
    ``-rtsopts``/``-rtsopts=``, ``-j``/``-j<n>`` (normalized to
    ``-j1``, except invalid ``-j0`` which rides for GHC's own
    error), ``-m`` machine flags, and ``-g``/``-g<n>``) travel
    verbatim right after the opt level -- the frontend (GHC)
    validates them loudly. The driver's own
    ``-outputdir`` follows them, so caller output-dir shapes can never
    redirect artifacts outside the invocation directory. The output
    directory is always the invocation directory itself (``.``, exactly
    like ``ghc --make``), so GHC renders stock-identical relative
    object paths in its ``[i of n] Compiling`` progress lines
    (testsuite ``driver/T20030/test2`` goldens carry no driver framing).
    Verbosity is never injected here: an explicit caller ``-v<n>``
    (including ``-v0`` from tests whose goldens carry no progress)
    rides verbatim in the extras, and its absence leaves the
    frontend's ``ghc``-binary default (verbosity 1, progress only for
    multi-module builds, silence for single-module ``-c``-like
    compiles). An empty list keeps the argv byte-identical to the
    plain form above.
    """
    # Note [Frontend source spelling is caller-relative]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # The source operand travels exactly as the caller spelled it
    # (``args.source``), never resolved to an absolute path: GHC prints
    # the operand spelling in diagnostics, so resolving it would paint
    # absolute scratch paths into stderr where the upstream oracle (and
    # every testsuite ``.stderr`` golden, compared by
    # ``check_compile_stderr``) spells the caller-relative name --
    # exactly how upstream ``testlib`` runs GHC with cwd=scratch and
    # relative names. This mirrors the repo's own Java lane
    # (``SourceCompile.frontendArgv`` takes ``identity.sourceSpelling``
    # and runs the frontend with ``invocationCwd``). Callers without an
    # ``args.source`` spelling (unit probes) keep the legacy resolved
    # operand. ``-i`` stays absolute (the resolved parent): include
    # search never leaks into diagnostics, and sibling imports resolve
    # no matter which directory the frontend step runs in.
    spelling = getattr(args, "source", None) or str(src)
    # ``-outputdir`` defaults to the invocation directory (``.``),
    # exactly like ``ghc --make``: GHC then renders stock-identical
    # relative object paths in progress lines. The ``--make`` lane
    # (``args.frontend_outputdir``) omits it unless the caller
    # carried an ``-outputdir`` shape (see ``_has_caller_outputdir``):
    # forcing ``.`` diverts subdirectory objects (``M.o`` instead of
    # ``src/M.o``) while flat layouts render identically either way.
    # No ``-v0`` is injected: callers that need silence pass it
    # explicitly (it rides verbatim in the extras), and its absence
    # leaves the frontend's ``ghc``-binary default (verbosity 1,
    # progress only for multi-module builds) -- except the multi-unit
    # single-module lane, whose goldens carry the stock ``[1 of 1]``
    # line (see ``args.frontend_verbosity_prefix``). Extra resolved
    # include parents (``args.make_extra_include_dirs``) cover
    # multi-root ``--make`` invocations whose roots span directories.
    return _frontend_argv_for_session(
        tools, args.opt, list(getattr(args, "extra_frontend_args", [])),
        [], [spelling, *getattr(args, "extra_source_spellings", [])],
        [src.parent, *getattr(args, "make_extra_include_dirs", [])],
        getattr(args, "frontend_outputdir", "."),
        list(getattr(args, "frontend_verbosity_prefix", [])),
        stage)


def _frontend_argv_for_session(tools: dict[str, Path], opt: str,
                               shared_extras: list[str], session_flags: list[str],
                               targets: list[str], include_parents: list[Path],
                               outputdir: str | None, verbosity_prefix: list[str],
                               stage: Path) -> list[str]:
    """One frontend session argv for the owned ``--jstg-out`` hook route.

    ``shared_extras`` are the invocation-wide caller flags;
    ``session_flags`` the per-unit response-file flags (empty outside
    the multi-unit lane). ``targets`` travel verbatim as spelled
    (GHC resolves module/file targets itself, relative to the
    invocation directory it runs in); ``include_parents`` become
    absolute ``-i<dir>`` entries so sibling imports resolve when the
    session's own flags name none. ``outputdir`` ``None`` means no
    ``-outputdir`` at all (objects beside sources, stock-identical
    rendering); otherwise it is forced after every caller shape, so
    caller output dirs can never redirect artifacts outside the
    invocation directory. ``verbosity_prefix`` (at most ``-v1`` from
    the multi-unit single-module lane) precedes caller flags so an
    explicit caller ``-v<n>`` still wins under last-wins.
    """
    fe_argv = [str(tools["frontend"]), "--jstg-out", str(stage / "jstg"), opt,
               *verbosity_prefix, *shared_extras, *session_flags, "-no-link"]
    if outputdir is not None:
        fe_argv += ["-outputdir", outputdir]
    for parent in include_parents:
        fe_argv += ["-i" + str(parent)]
    fe_argv += list(targets)
    return fe_argv


def executable_build(args: argparse.Namespace, tools: dict[str, Path], boot_docs: list[Path], exe: str) -> int:
    out = Path(args.output).resolve()
    # Default-off phase timings (stderr only; the stdout contract stays
    # empty unless -v). Instrumentation lands BEFORE any performance
    # work; nothing here changes behavior.
    want_timings = bool(getattr(args, "timings", False))
    # Quiet by default like ghc: successful step output stays silent
    # unless -v/--verbose is passed (the only progress output is GHC's
    # own, printed by the frontend itself when verbose).
    # Frontend diagnostics always forward verbatim (see executable_step).
    verbose = bool(getattr(args, "verbose", False))
    # Driver chatter flag: bare -v/--verbose only, never GHC -v<n> (a
    # hand-built Namespace without it falls back to verbose, preserving
    # the historical behavior for non-CLI callers).
    chatty = bool(getattr(args, "driver_verbose", verbose))
    compile_only = bool(getattr(args, "compile_only", False))
    marks: dict[str, float] = {}

    def mark(phase: str) -> None:
        if want_timings:
            marks[phase] = time.monotonic()

    def done(phase: str) -> None:
        if want_timings and phase in marks:
            print(f"timing: {phase} {time.monotonic() - marks[phase]:.1f}s", file=sys.stderr, flush=True)

    # No driver progress chatter in any mode: GHC's own ``[i of n]
    # Compiling`` lines (printed by the frontend itself for multi-module
    # builds, exactly like ``ghc --make``) are the only progress output,
    # so builds stay byte-identical to ``ghc --make`` (testsuite
    # ``driver/T20030`` goldens carry no driver framing) while
    # single-module builds stay silent like ``ghc -c``. An explicit
    # caller ``-v0`` (testsuite goldens with no progress) still
    # silences. (``verbose`` still gates step output.)
    # Atomic publish through a unique owned staging dir on the OUTPUT
    # filesystem (same dir => same filesystem => atomic os.replace). We
    # never delete a predictable OUT.building we do not own; the previous
    # successful artifact stays untouched until the rename.
    # WO-P1 zero-/tmp cutover (default-on): the single output-adjacent
    # stage owns every intermediate (the fresh JSTG export, the
    # unverified program jar); no jvm-unknown-java25-* /tmp staging
    # directory is created, so default builds succeed with a read-only
    # or unwritable TMPDIR and produce byte-identical outputs.
    stage = Path(tempfile.mkdtemp(prefix=out.name + ".staging-", dir=out.parent))
    building = stage / "out.jar"
    try:
        jstg = stage / "jstg"
        jstg.mkdir()
        src = Path(args.source).resolve()
        # Pinned GHC dependency handling for the documented local-module
        # subset: the frontend runs with --make semantics, -i over the
        # source's own directory, and a fresh owned -outputdir. The source
        # is never copied-and-flattened; sibling imports resolve in place.
        # See Note [Frontend source spelling is caller-relative] in
        # executable_frontend_argv: the frontend step runs with the
        # invocation directory (not the owned scratch) so the
        # caller-spelled operand resolves and GHC prints caller-relative
        # diagnostics, exactly like upstream testlib (cwd=scratch,
        # relative names) and the repo's own Java lane
        # (SourceCompile: invocationCwd + sourceSpelling).
        inv_cwd = Path.cwd()
        mark("frontend")
        # ghc-faithful progress: the frontend prints its own [i of n]
        # Compiling lines for multi-module builds (like ``ghc --make``)
        # and stays silent for single-module builds (like ``ghc -c``);
        # warnings and errors always print (they are diagnostics, not
        # progress). GHC-namespaced extras (upstream TEST_HC_OPTS
        # baseline) ride along verbatim. The multi-unit lane runs one
        # frontend session per home unit (in ``-unit`` order) against
        # the SHARED owned stage: every session exports its JSTG docs
        # into the same ``<stage>/jstg`` tree the validator globs, so
        # downstream stages see the union, exactly like stock's
        # multi-unit session. A failed session aborts with its own
        # exit status (stock stops at the first failing unit too).
        sessions = getattr(args, "frontend_sessions", None)
        if sessions is None:
            src = Path(args.source).resolve()
            fe_argvs = [executable_frontend_argv(args, tools, src, stage)]
        else:
            # No single source in the multi-unit lane (each session
            # resolves its own); lowering helpers take ``None`` and
            # stay inert without their opt-in specs, exactly as when
            # those specs are absent.
            src = None
            shared_extras = list(getattr(args, "extra_frontend_args", []))
            outputdir = getattr(args, "frontend_outputdir", None)
            fe_argvs = [
                _frontend_argv_for_session(
                    tools, args.opt, shared_extras,
                    list(session["flags"]), list(session["targets"]),
                    [Path(p) for p in session.get("parents", [])],
                    outputdir,
                    ["-v1"] if session.get("v1") else [],
                    stage)
                for session in sessions
            ]
        fe = None
        # Verbatim: the frontend's exact stdout/stderr reach the caller
        # unframed, and its exit status is the driver's (zero wrapper
        # framing: no "failed: frontend exited N" / "--- stderr ---").
        for fe_argv in fe_argvs:
            fe = executable_step("frontend", fe_argv, inv_cwd,
                                 args.timeout, frontend_env(tools), verbatim=True)
            if fe.returncode != 0:
                break
        done("frontend")
        if fe.returncode != 0:
            return fe.returncode
        user_docs = sorted(str(p) for p in jstg.glob("*.jstg.json"))
        if frontend_typecheck_only(fe.returncode, user_docs):
            # Typecheck-only outcome (effective -fno-code): the frontend
            # typechecked successfully and, exactly like `ghc -fno-code`,
            # emitted no documents. There is nothing for the
            # validator/compiler to consume, so frontend success (rc 0,
            # diagnostics already forwarded verbatim above for oracle
            # matching) is the whole result -- no downstream stage runs,
            # no artifact publishes. See Note [No-code backend is
            # typecheck-only success] in frontend/app/Main.hs.
            return 0
        if not user_docs:
            print(f"{DEMO_PROG}: frontend produced no JSTG document", file=sys.stderr)
            return 1
        # GHC-95379 parity (see compile_only_output_without_main): an
        # explicit -o with no entry module fails the build before any
        # downstream stage runs, so no artifact publishes and the
        # diagnostic -- not a jar -- is the outcome.
        no_main_err = compile_only_output_without_main(
            compile_only, bool(getattr(args, "explicit_output", False)),
            list(getattr(args, "extra_frontend_args", [])), user_docs)
        if no_main_err is not None:
            sys.stderr.write(no_main_err)
            return 1
        mark("worker-lowering")
        if lower_worker(args, stage, src, user_docs) != 0:
            return 1
        done("worker-lowering")
        mark("plan-lowering")
        if lower_plan(args, stage, src, user_docs) != 0:
            return 1
        done("plan-lowering")
        all_docs = [str(p) for p in boot_docs] + user_docs
        if validate_docs(tools, [str(p) for p in boot_docs], user_docs, args.timeout, mark, done,
                         chatty) != 0:
            return 3
        cp = os.pathsep.join([str(tools["compiler_jar"]), str(tools["rts_jar"]), str(tools["bcprov_jar"])])
        if compile_only:
            # Compile-only lane (-c/-fno-link, like ghc -c): .hs -> .jstg
            # -> .class plus Loader.check, with no :Main.main entry
            # requirement, no Main-pruning, and no fat-JAR packaging.
            # FIX-CLI3-FAST-C: the boot snapshot travels as
            # reference-only documents (--ref-doc: resolved but never
            # compiled) so the thin compiler jar holds exactly the user
            # modules; it publishes atomically as the -o artifact.
            mark("compiler")
            c = executable_step("compiler", compiler_argv(
                exe, cp, str(building), user_docs,
                [str(p) for p in boot_docs]),
                                tools["validator_home"], args.timeout,
                                quiet_ok=not verbose)
            done("compiler")
            if c.returncode != 0:
                return 4
            mark("loader-check")
            lc = executable_step("loader-check",
                                 [*jvm_build_argv(exe, cp), "ghcjvm.compiler.LoaderCheck",
                                  "--program", str(building)],
                                 tools["validator_home"], args.timeout,
                                 quiet_ok=not verbose)
            done("loader-check")
            if lc.returncode != 0:
                return 4
            os.replace(building, out)
            return 0
        prog = stage / "program.jar"
        # See Note [Bound boot archive reuse] above: when the
        # install tree ships a bound prebuilt boot archive, the
        # link lane compiles only the fresh user documents (the
        # boot snapshot travels as reference-only documents,
        # exactly like the compile-only lane) and the assembly
        # merges the prebuilt boot classes. Otherwise the
        # ordinary compile owns the boot documents itself (all
        # positional), preserving the exact legacy behavior, unless
        # GHC_JVM_TEST_REQUIRE_BOOT_ARCHIVE opts into fail-closed
        # discipline (refuse instead of silently recompiling).
        boot_archive, archive_reason = inspect_boot_archive(tools)
        if boot_archive is not None:
            link_docs, link_refs = user_docs, [str(p) for p in boot_docs]
        elif require_boot_archive():
            print(f"{DEMO_PROG}: {REQUIRE_BOOT_ARCHIVE_ENV} is set but {archive_reason}; "
                  f"refusing the silent full-compile fallback", file=sys.stderr, flush=True)
            return 2
        else:
            if chatty:
                print(f"{DEMO_PROG}: {archive_reason}; ordinary compile owns boot docs",
                      file=sys.stderr, flush=True)
            link_docs, link_refs = all_docs, []
        mark("compiler")
        c = executable_step("compiler", compiler_argv(
            exe, cp, str(prog), link_docs, link_refs, require_entry=True),
            tools["validator_home"], args.timeout,
                            quiet_ok=not verbose)
        done("compiler")
        if c.returncode != 0:
            return 4
        asm_programs = ["--program", str(prog)]
        if boot_archive is not None:
            asm_programs += ["--program", str(boot_archive)]
        mark("assembly")
        a = executable_step("assembly", [*jvm_build_argv(exe, cp, ["--enable-native-access=ALL-UNNAMED"]),
                                         "ghcjvm.compiler.AssembleExecutable",
                                         *asm_programs, "--rts",
                                         str(tools["rts_classes"]), "--dep", str(tools["bcprov_jar"]), "--native",
                                         str(tools["nativedir"]), "--licenses", str(tools["licenses"]), "--out",
                                         str(building)], tools["validator_home"], args.timeout,
                            quiet_ok=not verbose)
        done("assembly")
        if a.returncode != 0:
            return 5
        # Atomic publish: the previous successful artifact (if any) stays
        # untouched until this rename; a failure above leaves no OUT.
        if getattr(args, "prune_metadata", False):
            return prune_validated_build(tools=tools, assembled=building, out=out, exe=exe,
                                         timeout=args.timeout)
        os.replace(building, out)
        return 0
    finally:
        shutil.rmtree(stage, ignore_errors=True)


def parse_prune_attestation(output: str) -> str | None:
    """The attested sha from PrePruneValidate output: the LAST line that
    parses as `{"validated":true,"jar":<str>,"sha256":<64hex>}` wins.
    Structured JSON (paths with spaces round-trip); never a regex."""
    sha = None
    for line in output.splitlines():
        line = line.strip()
        if not line.startswith('{"validated"'):
            continue
        try:
            doc = json.loads(line)
        except ValueError:
            continue
        if (isinstance(doc, dict) and doc.get("validated") is True
                and isinstance(doc.get("jar"), str)
                and isinstance(doc.get("sha256"), str)
                # See Note [B3 PureTH single-pass scans].
                and _PURETH_SHA_RE.fullmatch(doc["sha256"])):
            sha = doc["sha256"]
    return sha


def prune_validated_build(tools: dict[str, Path], assembled: Path, out: Path, exe: str,
                          timeout: float) -> int:
    """Opt-in metadata pruning after production validation (Luna helper).

    Order is load-bearing: (1) PrePruneValidate runs the FULL production
    validation (entry record, Linker, linkRoot) on the ORIGINAL assembled
    bytes and attests their sha; (2) the pruning helper filters to a
    staged file bound to that exact sha (it refuses any post-validation
    change itself); (3) atomic publish. Default builds never call this:
    full exports are the default, pruning is strictly opt-in.
    """
    cp = os.pathsep.join([str(tools["compiler_jar"]), str(tools["rts_jar"]), str(tools["bcprov_jar"])])
    v = executable_step("prune-validate",
                        [*jvm_build_argv(exe, cp), "ghcjvm.rts.PrePruneValidate", "--jar", str(assembled)],
                        tools["validator_home"], timeout)
    if v.returncode != 0:
        return 5
    sha = parse_prune_attestation((v.stdout or "") + "\n" + (v.stderr or ""))
    if sha is None:
        print(f"{DEMO_PROG}: prune validation attestation unparseable", file=sys.stderr)
        return 5
    helper = Path(__file__).resolve().parent / "prune_executable_metadata.py"
    if not helper.is_file():
        print(f"{DEMO_PROG}: pruning helper missing: {helper}", file=sys.stderr)
        return 2
    prune_stage = Path(tempfile.mkdtemp(prefix=out.name + ".prune-", dir=out.parent))
    try:
        staged = prune_stage / "out.jar"
        p = executable_step("prune", [sys.executable, str(helper), "--program", str(assembled), "--out",
                                      str(staged), "--validated-sha256", sha], tools["validator_home"], timeout)
        if p.returncode != 0:
            return 5
        os.replace(staged, out)
        return 0
    finally:
        shutil.rmtree(prune_stage, ignore_errors=True)


def executable_command(rest: list[str], prog: str = DEMO_PROG) -> int:
    parser = argparse.ArgumentParser(prog=prog, description="Compile Haskell source to an executable JAR "
                                     "(target jvm-unknown-java25).",
                                     allow_abbrev=False)
    parser.add_argument("source", nargs="?", help="one Haskell source file (module Main, main :: IO ())")
    parser.add_argument("-o", "--output", default=None, help="output jar (default: Main.jar beside cwd; "
                                                             "<Stem>.jar beside cwd with -c)")
    parser.add_argument("-c", dest="compile_only", action="store_true",
                        help="compile only: .hs -> .jstg -> .class plus Loader.check, "
                        "with no :Main.main entry, no Main-pruning, and no fat-JAR "
                        "packaging (like ghc -c)")
    parser.add_argument("-fno-link", dest="no_link", action="store_true",
                        help="same as -c (mirrors ghc -fno-link)")
    parser.add_argument("-v", "--verbose", dest="verbose", action="store_true",
                        help="print GHC's own progress and successful step "
                        "output (default: quiet like ghc; only this flag "
                        "arms driver-authored chatter, never GHC -v<n>)")
    level = parser.add_mutually_exclusive_group()
    level.add_argument("-O0", dest="opt", action="store_const", const="-O0")
    level.add_argument("-O1", dest="opt", action="store_const", const="-O1")
    # Display-only: canonical -O handling lives in extract_opt_level
    # below (last wins, -O/-Onot/-O2/-O3+ normalized); argparse never
    # sees an -O token, so this group only documents the spellings.
    level.add_argument("-O2", dest="opt", action="store_const", const="-O2",
                       help="like GHC: no level above -O2 exists, so -O3+ clamps here")
    level.add_argument("-O", dest="opt", action="store_const", const="-O1",
                       help="bare -O means -O1, like GHC")
    level.add_argument("-Onot", dest="opt", action="store_const", const="-O0",
                       help="-Onot means -O0, like GHC")
    parser.add_argument("--timeout", type=float, default=TIMEOUT)
    parser.add_argument("--home", default=None, help="install prefix (default: GHC_JVM_HOME or prefix above install)")
    parser.add_argument("--prune-metadata", action="store_true",
                        help="opt-in: prune unreachable executable metadata after full validation "
                        "(default: full exports)")
    parser.add_argument("--timings", action="store_true",
                        help="print per-phase wall times to stderr (default off; "
                        "instrumentation only, no behavior change)")
    parser.add_argument("--worker-lowering", default=None, metavar="DOC=unit:module:name:ns",
                        help="opt-in: lower one worker binding through the Haskell "
                        "Gate/Lowerer/Encoder (DOC.jstg.json among the exported user docs, "
                        "selected by full qualified identity) and substitute its body at "
                        "code generation with receipt attribution (default off)")
    parser.add_argument("--t1-encoder-bin", default=None, metavar="PATH",
                        help="Haskell worker-encode binary (required with --worker-lowering)")
    parser.add_argument("--plan-lowering", default=None, metavar="DOC=unit:module:name:ns",
                        help="opt-in: lower one worker binding through the native plan "
                        "encoder (DOC.jstg.json among the exported user docs, selected "
                        "by full qualified identity) and substitute its whole method at "
                        "code generation with receipt attribution (default off)")
    parser.add_argument("--plan-encoder-bin", default=None, metavar="PATH",
                        help="native plan-encode binary (required with --plan-lowering)")
    parser.add_argument("--plan-method-name", default=None, metavar="b<label>",
                        help="compiler-resolved target method for --plan-lowering "
                        "(re-verified at code generation; never a guessed name)")
    parser.add_argument("--version", action="store_true")
    # WO-COMPILE-TRIAGE: pull frontend-bound GHC flags out before
    # anything else runs, so value-taking shapes (``-package base``,
    # ``-outputdir DIR``, ``-optc -O2``) are consumed with their
    # values instead of dying as ``unrecognized arguments`` -- or
    # worse, being eaten as ``-o <rest>`` by short-option clustering
    # (``-outputdir`` used to set the output jar to ``utputdir``),
    # or having a dash-led value (``-optc -O2``) stolen by the -O
    # extractor below (extraction order is load-bearing: passthrough
    # pairs win over bare -O tokens). ``allow_abbrev`` is off, so
    # surviving ``-o*`` shapes fail closed instead.
    # See Note [Wrapper multi-unit and multi-root make lanes]: the
    # ``--make`` shape (emitted by every upstream testsuite compile)
    # selects the make lane in the source-selection block below. It is
    # detected here on the raw argv -- the extractor below forwards it
    # into the frontend extras (its own mode branch), so a later
    # membership test on the cleaned argv would never see it.
    raw_make = "--make" in rest
    rest, pass_extra, pass_verbose, pass_err = extract_frontend_passthrough(rest)
    if pass_err is not None:
        parser.error(pass_err)
    rest, pre_opt, opt_err = extract_opt_level(rest)
    if opt_err is not None:
        parser.error(opt_err)
    a, unknown = parser.parse_known_args(rest)
    # GHC-namespaced single-token flags (-d, -f, -W, -X) are not
    # driver options: they travel verbatim to the frontend (which
    # is GHC and validates them loudly). This is how the upstream
    # TEST_HC_OPTS diagnostic/lint baseline (-fshow-warning-groups,
    # -fno-diagnostics-show-caret, -fprint-error-index-links=never,
    # -fdiagnostics-color=never, -fno-warn-missed-specialisations,
    # -fno-dump-with-ways, -Werror=compat, -dno-debug-output,
    # -dcore-lint, -dstg-lint) reaches the frontend through this
    # driver, alongside the WO-COMPILE-TRIAGE passthrough shapes
    # (extended by WO-STDERR-FRONTEND-GAP: boolean -w/-haddock/-cpp/
    # -no-hs-main/-static/-hide-all-packages/-prof/-fhpc/-threaded, -v<n> verbosity,
    # value-taking -package/-package-db/-package-env/-main-is/-this-unit-id/
    # -with-rtsopts/-outputdir/-odir/-hidir/-stubdir/-dumpdir/
    # -fplugin/-dinline-check/-optc/... pairs plus
    # their =-joined spellings, joined -D/-U/-I/-i and lone -I/-i/
    # -D/-U/-RTS, +RTS...-RTS brackets, -rtsopts/-rtsopts=, -j/-j<n>
    # (normalized to -j1 except invalid -j0), -m machine flags, and
    # -g/-g<n>, extracted before argparse so values are never
    # misread as sources). Anything else unknown stays a usage
    # error, exactly as before (exit 2, "unrecognized arguments").
    extra_frontend: list[str] = list(pass_extra)
    extra_positionals: list[str] = []
    for tok in unknown:
        if tok.startswith(("-d", "-f", "-W", "-X")):
            extra_frontend.append(tok)
        elif tok.startswith("-"):
            parser.error(f"unrecognized arguments: {tok}")
        else:
            extra_positionals.append(tok)
    # Driver-authored chatter (the receipt verdict, ...) arms on the
    # driver's own -v/--verbose only. A GHC -v<n> (including the routine
    # -v1 progress level) rides verbatim to the pinned frontend but never
    # authorizes driver lines upstream never prints: compile goldens
    # compare exact bytes, so a -v1 multimod build must stay
    # byte-identical to `ghc --make -v1` (testsuite driver/T20030).
    a.driver_verbose = bool(a.verbose)
    a.verbose = bool(a.verbose or pass_verbose)
    # PureTH default-on (lane 41): -fpureth/-fno-pureth are driver
    # flags consumed here, never forwarded to the frontend.
    extra_frontend, pureth_cli = split_pureth_flags(extra_frontend)
    pureth_on, pureth_err = pureth_is_enabled(pureth_cli)
    if pureth_err is not None:
        parser.error(pureth_err)
    a.extra_frontend_args = extra_frontend
    a.pureth_enabled = pureth_on
    if a.version:
        print(f"{DEMO_VERSION}; java: {java()}")
        return 0
    # Redundant same-file spellings (``ghc A.hs A``): GHC collects every
    # non-flag operand as a target wherever it appears and reports the
    # duplicate itself (``GHC-29235``, byte-identical to stock), so the
    # driver forwards every spelling resolving to the single entry file
    # instead of refusing it. Distinct files stay a usage error (exit 2),
    # exactly as before -- the single-source refusal never silently
    # compiles half the program. The entry keeps the first ``.hs``
    # spelling; the remaining spellings ride in typed order for GHC's
    # own duplicate report.
    #
    # See Note [Wrapper multi-unit and multi-root make lanes]: the
    # ``--make`` shape (emitted by every upstream testsuite compile,
    # detected on the raw argv before extraction forwards it to the
    # frontend extras) selects the make lane -- multi-unit sessions
    # for ``-unit @<file>`` pairs, multi-root plus bare-module
    # resolution otherwise. Every other invocation keeps the
    # historical single-source contract above and below, byte for
    # byte (the pinned triads require it). ``raw_make`` was captured
    # on the raw argv before extraction (see above).
    # The make lane only applies outside explicit compile-only mode:
    # upstream never combines ``--make`` with ``-c``/``-fno-link``
    # (``testlib.simple_build`` emits ``--make`` xor ``-c``), so a
    # ``-c --make`` spelling stays refused exactly as before (exit 2,
    # "unrecognized arguments"), and the pinned triads keep holding.
    # ``a.compile_only``/``a.no_link`` are argparse-known here.
    make_lane = raw_make and not (a.compile_only or a.no_link)
    # Defaults for the plain lane; the make lane overrides below.
    a.frontend_sessions = None
    a.make_extra_include_dirs = []
    a.frontend_outputdir = "."
    a.frontend_verbosity_prefix = []
    make_entry_path: Path | None = None
    make_resolved_extras: list[Path] = []
    if make_lane:
        unit_values, unit_rest, unit_err = _split_unit_pairs(extra_frontend)
        if unit_err is not None:
            print(f"{prog}: {unit_err}", file=sys.stderr)
            return 2
        if unit_values:
            # Multi-unit mode: expand each response file in order.
            # Stock ignores leftover positionals here (the dummy
            # ``<test>.hs`` names no file), so no source is required.
            inv_cwd = Path.cwd()
            sessions: list[dict] = []
            for value in unit_values:
                words, expand_err = _expand_unit_file(value, inv_cwd)
                if expand_err is not None:
                    print(f"{prog}: {expand_err}", file=sys.stderr)
                    return 2
                flags, targets = _partition_unit_words(words)
                sessions.append({"flags": flags, "targets": targets})
            a.extra_frontend_args = unit_rest
            # Per-session render data: resolved absolute ``-i`` parents
            # (so sibling imports resolve when the session's own flags
            # name none) and the ``-v1`` gate bypass for single-target
            # sessions without explicit verbosity (stock prints the
            # ``[1 of 1]`` line; the frontend's single-module silence
            # gate would swallow it). The output directory is forced
            # only when some session carries a caller ``-outputdir``
            # shape; otherwise it is omitted for stock-identical
            # beside-sources rendering (see ``_has_caller_outputdir``).
            all_unit_words = [w for session in sessions for w in session["flags"]]
            a.frontend_outputdir = (
                "." if _has_caller_outputdir(unit_rest + all_unit_words)
                else None)
            shared_for_v = list(unit_rest)
            for session in sessions:
                words = shared_for_v + session["flags"]
                base = _working_dir_of(words)
                idirs = _include_dirs_of(words)
                parents: list[str] = []
                for target in session["targets"]:
                    if target.startswith("-") and len(target) > 1:
                        continue
                    resolved = _resolve_make_target(inv_cwd, target, idirs, base)
                    if resolved is not None:
                        parent = str(resolved.parent)
                        if parent not in parents:
                            parents.append(parent)
                session["parents"] = parents
                explicit_v = any(_VERBOSITY_RE.match(w) for w in words)
                session["v1"] = len(session["targets"]) == 1 and not explicit_v
            a.frontend_sessions = sessions
            a.source = None
            a.extra_source_spellings = []
        else:
            flag_words = list(extra_frontend)
            include_dirs = _include_dirs_of(flag_words)
            work_base = _working_dir_of(flag_words)
            positionals = ([a.source] if a.source else []) + extra_positionals
            entry, entry_path, make_extras, make_err = _select_make_sources(
                positionals, Path.cwd(), include_dirs, work_base)
            if make_err is not None:
                print(f"{prog}: {make_err}", file=sys.stderr)
                return 2
            if entry is None:
                parser.print_usage(sys.stderr)
                return 2
            assert entry_path is not None
            a.source = entry
            a.extra_source_spellings = make_extras
            make_entry_path = entry_path
            parents: list[Path] = []
            for spelling in [entry, *make_extras]:
                resolved = _resolve_make_target(Path.cwd(), spelling,
                                                include_dirs, work_base)
                if resolved is not None:
                    make_resolved_extras.append(resolved)
                    if resolved.parent not in parents:
                        parents.append(resolved.parent)
            # The entry parent rides in the frontend argv's own
            # ``-i``; only genuinely new directories join it.
            a.make_extra_include_dirs = [p for p in parents[1:]
                                         if p != parents[0]] if parents else []
            a.frontend_outputdir = ("." if _has_caller_outputdir(flag_words)
                                    else None)
    else:
        if raw_make:
            # ``--make`` with ``-c``/``-fno-link``: upstream never
            # combines them (``--make`` xor ``-c``), so the mode flag
            # the extractor forwarded stays refused exactly as before
            # (exit 2, "unrecognized arguments").
            parser.error("unrecognized arguments: --make")
        if "-unit" in extra_frontend:
            # Multi-unit identity has no evidenced shape outside
            # ``--make``: the flag stays refused exactly as before
            # (exit 2, "unrecognized arguments").
            parser.error("unrecognized arguments: -unit")
        positionals = ([a.source] if a.source else []) + extra_positionals
        if positionals:
            entry, extra_sources, source_err = _select_source_spellings(positionals)
            if source_err is not None:
                print(f"{prog}: {source_err}", file=sys.stderr)
                return 2
            assert entry is not None
            a.source = entry
            a.extra_source_spellings = extra_sources
        else:
            a.extra_source_spellings = []
        if not a.source:
            parser.print_usage(sys.stderr)
            return 2
    if a.frontend_sessions is None and not a.source:
        parser.print_usage(sys.stderr)
        return 2
    # ``a.source`` keeps the caller spelling (a bare multimod top stays
    # bare for the frontend's module target); resolve it for every local
    # filesystem use (suffix check, ``-i`` parent, ``-o`` stem, reads).
    # The make lane reuses its already-resolved entry path; the unit
    # lane has no single source (each session resolves its own).
    src: Path | None
    if a.frontend_sessions is not None:
        src = None
    elif make_lane:
        assert make_entry_path is not None
        src = make_entry_path
    else:
        src = (_resolve_source_operand(Path.cwd(), a.source)
               or Path(a.source))
        if src.suffix != ".hs" or not src.is_file():
            print(f"{prog}: need one existing .hs file, got: {a.source}", file=sys.stderr)
            return 2
    # No module-header sniffing: the pinned frontend compiles what it is
    # given and the compiler's --require-entry records (or refuses) the
    # entry. A wrong-module file fails with real diagnostics, never a guess.
    # PureTH default-on gate (lane 41): with PureTH enabled, classify
    # the entry plus its bounded sibling imports before tool discovery
    # runs (see Note [PureTH cold-lane sibling fast-fail]). Pure
    # splice/quote sources and marker-free (non-TH) sources pass
    # through to the real pipeline; impure sources fail closed here
    # with exit 3 and no published artifact (no toolchain step runs,
    # and no interpreter is consulted). Disabled via -fno-pureth /
    # GHC_JVM_PURETH=0.
    if bool(getattr(a, "pureth_enabled", True)):
        # Gate every compiled root: the entry (plain and make lanes),
        # every extra make root, and every resolving unit target (with
        # that session's shared-plus-unit flags for sibling import
        # search). Unresolvable unit targets skip the gate -- the
        # frontend reports them loudly, exactly like stock -- while a
        # resolved-but-unreadable root fails closed, exactly as before.
        shared_flags = list(getattr(a, "extra_frontend_args", []))
        gate_roots: list[tuple[Path, list[str]]] = []
        if a.frontend_sessions is not None:
            inv_cwd = Path.cwd()
            for session in a.frontend_sessions:
                words = shared_flags + list(session["flags"])
                base = _working_dir_of(words)
                idirs = _include_dirs_of(words)
                for target in session["targets"]:
                    if target.startswith("-") and len(target) > 1:
                        continue
                    resolved = _resolve_make_target(inv_cwd, target, idirs, base)
                    if resolved is not None:
                        gate_roots.append((resolved, words))
        elif make_lane:
            assert src is not None
            gate_roots = [(src, shared_flags),
                          *((p, shared_flags) for p in make_resolved_extras
                            if p != src)]
        else:
            assert src is not None
            gate_roots = [(src, shared_flags)]
        for gate_path, gate_flags in gate_roots:
            try:
                gate_text = gate_path.read_text(encoding="utf-8")
            except OSError as exc:
                print(f"{prog}: cannot read source {gate_path}: {exc}",
                      file=sys.stderr)
                return 2
            refusal = pureth_gate_tree(str(gate_path), gate_text, gate_flags)
            if refusal is not None:
                print(f"{prog}: {refusal}", file=sys.stderr)
                return 3
    # Explicit-output bit for GHC-95379 parity (see
    # compile_only_output_without_main): only a caller-supplied -o can
    # refuse a Main-less compile-only build; the driver's own default
    # below never does.
    a.explicit_output = bool(a.output)
    # Stock ``ghc --make`` without ``-o`` links only around a Main
    # module -- and this lane never replays a native link step (the
    # frontend always runs ``-no-link``, so no ``[N of N] Linking``
    # line is ever printed). Run the compile-only lane instead (no
    # ``--require-entry``, no link step): Main-less multi-root and
    # multi-unit builds exit 0 with exact diagnostics, exactly like
    # stock's no-link decision, and Main-ful ones keep every compared
    # byte except the link-lane line. With ``-o`` (or ``-c``/
    # ``-fno-link``) nothing changes: the link lane still applies.
    if (make_lane and not a.explicit_output
            and not a.compile_only and not a.no_link):
        a.compile_only = True
    a.compile_only = bool(a.compile_only or a.no_link)
    if a.compile_only and a.prune_metadata:
        print(f"{prog}: -c cannot be combined with --prune-metadata",
              file=sys.stderr)
        return 2
    if not a.output:
        a.output = ((src.stem + ".jar")
                    if a.compile_only and src is not None else "Main.jar")
    a.opt = pre_opt or a.opt or "-O1"
    home = install_home(a.home)
    tools, err = discover_executable_tools(home)
    if err:
        print(f"{prog}: {err}", file=sys.stderr)
        return 2
    _, err = read_frontend_tools(tools["frontend_tools"].parent)
    if err:
        print(f"{prog}: {err}", file=sys.stderr)
        return 2
    exe = resolve_java(home)
    err = check_java25(exe)
    if err:
        print(f"{prog}: {err}", file=sys.stderr)
        return 2
    boot_docs, err = load_bootlib_docs(tools["bootlib_index"])
    if err:
        print(f"{prog}: {err}", file=sys.stderr)
        return 2
    try:
        probe = procgroup.run([sys.executable, "-B", "-c", "import jsonschema"], timeout=60,
                              env=validator_env(tools))
    except (OSError, subprocess.TimeoutExpired):
        probe = None
    if probe is None or probe.returncode != 0:
        print(f"{prog}: {sys.executable} cannot import jsonschema with the install's recorded path; "
              f"the validator needs the pinned python environment", file=sys.stderr)
        return 2
    return executable_build(a, tools, boot_docs, exe)


def parse_build_argv(argv: list[str]) -> argparse.Namespace:
    """Parse one ``ghc_jvm.py build`` command line (test seam for main).

    GHC-bound flags travel verbatim to the pinned frontend (which is
    GHC and validates them loudly): the shared
    ``extract_frontend_passthrough`` shapes (``-rtsopts``, ``-opt*``,
    ``-j``, ``-pgmL``, ...) plus single-token ``-X``/``-f``/``-W``/``-d``
    flags (e.g. ``-XPatternSynonyms`` from a package's
    ``default-extensions``) land in ``extra_frontend_args`` in original
    order; the canonical ``-O`` spelling lands in ``opt``. Anything else
    dash-led fails closed with exit 2, exactly like the ``executable``
    driver.
    """
    parser = argparse.ArgumentParser(prog="ghc_jvm.py build")
    parser.add_argument("command", choices=["build"])
    parser.add_argument("--out", required=True)
    parser.add_argument("--entry", required=True)
    parser.add_argument("--io", action="store_true", help="link an IO () entry instead of an Int# -> Int# entry")
    level = parser.add_mutually_exclusive_group()
    level.add_argument("-O0", dest="opt", action="store_const", const="-O0")
    level.add_argument("-O1", dest="opt", action="store_const", const="-O1")
    level.add_argument("-O2", dest="opt", action="store_const", const="-O2",
                       help="like GHC: no level above -O2 exists, so -O3+ clamps here")
    level.add_argument("-O", dest="opt", action="store_const", const="-O1",
                       help="bare -O means -O1, like GHC")
    level.add_argument("-Onot", dest="opt", action="store_const", const="-O0",
                       help="-Onot means -O0, like GHC")
    parser.add_argument("--boot-docs", default=None, action="append",
                        help="directory of pinned snapshot *.jstg.json docs (repeatable: "
                        "boot-archive, then the library closure); they compile "
                        "positionally with the user modules so base stays visible (absent: "
                        "closed program, base references refuse)")
    parser.add_argument("--timeout", type=float, default=TIMEOUT, help="wall-clock seconds per step")
    parser.add_argument("--initial-unique", type=int, help="pass -dinitial-unique=N to the frontend")
    parser.add_argument("--unique-increment", type=int, help="pass -dunique-increment=N to the frontend")
    parser.add_argument("modules", nargs="+")
    # Canonical -O handling lives in extract_opt_level (last wins,
    # -O3+ clamps to -O2); the group above stays for --help display.
    # Passthrough extraction runs first so value-taking shapes (e.g.
    # ``-rtsopts``) and ``-o*`` clustering traps never misread an
    # adjacent flag or module path.
    rest, pass_extra, _, pass_err = extract_frontend_passthrough(argv)
    if pass_err is not None:
        parser.error(pass_err)
    rest, pre_opt, opt_err = extract_opt_level(rest)
    if opt_err is not None:
        parser.error(opt_err)
    args, unknown = parser.parse_known_args(rest)
    extra_frontend: list[str] = list(pass_extra)
    for tok in unknown:
        if tok.startswith(("-X", "-f", "-W", "-d")):
            extra_frontend.append(tok)
        else:
            parser.error(f"unrecognized arguments: {tok}")
    args.extra_frontend_args = extra_frontend
    args.opt = pre_opt or args.opt or "-O0"
    return args


def main() -> int:
    if len(sys.argv) >= 2 and sys.argv[1] == "run":
        return run(sys.argv[2:])
    if len(sys.argv) >= 2 and sys.argv[1] == "bundle":
        return bundle_command(sys.argv[2:])
    if len(sys.argv) >= 2 and sys.argv[1] == "replay":
        return replay_command(sys.argv[2:])
    if len(sys.argv) >= 2 and sys.argv[1] == "executable":
        return executable_command(sys.argv[2:])
    return build(parse_build_argv(sys.argv[1:]))


if __name__ == "__main__":
    sys.exit(main())
