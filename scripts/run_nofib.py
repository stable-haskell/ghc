#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""nofib differential campaign: native GHC vs ghc-jvm (``jvm-exe-ghc``).

Discover the upstream GHC ``nofib`` suite in the Nix store and compile each
selected benchmark with native GHC and the unified ``exe:ghc`` compiler.
The default JVM route combines ``GHC_JVM_PRODUCTION_BOOT_JAR`` with the
matching testsuite library closure once per campaign and records both
the original and combined archive hashes. The legacy warm
:py:class:`FullBackendDriver` runs only when explicitly selected.

Run both artifacts inside :py:func:`jvm_sandbox.launch` and compare
stdout byte-for-byte, including the speed-appropriate golden file
when one ships with the benchmark.

Python here is repository validation/orchestration tooling (INV-COMP-006): it
never becomes a dependency of a shipped compiler, launcher, or generated
program. Every child process runs with :py:func:`agent_env.sanitize_env`
credentials stripped. Failures are recorded with exact root-cause blockers
(INV-TEST-002): a failed or timed-out run is never averaged in and never
reported as byte-identical.
"""
from __future__ import annotations

import argparse
import contextlib
import glob
import hashlib
import json
import math
import os
import platform
import re
import shlex
import shutil
import signal
import stat
import subprocess
import sys
import tarfile
import tempfile
import zipfile
import time
from collections.abc import Callable, Sequence
from dataclasses import dataclass, field
from pathlib import Path
from typing import Iterator, TypeVar

ROOT = Path(__file__).resolve().parents[1]
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SCRIPTS_DIR = ROOT / "scripts"
for _entry in (str(HARNESS_DIR), str(SCRIPTS_DIR)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

from build_testsuite_closure import (  # noqa: E402
    _doc_module_name,
    ensure_testsuite_closure,
)
from compile_adapters import (  # noqa: E402
    BUILD_ROOT,
    SOURCE_REPO,
    CompileFailed,
    CompileRefused,
    ExeGhcDriver,
    FullBackendDriver,
    PRODUCTION_BOOT_JAR_ENV,
    aot_program_argv,
    boot_archive_provenance,
    build_command,
    ensure_fresh_boot_archive,
    exe_ghc_enabled,
    exe_ghc_provenance,
    full_backend_provenance,
    generate_exports_stub_text,
    jvm_profile_defines,
    package_self_contained_jar,
    required_production_boot_jar,
    resolve_exe_ghc,
    resolve_toolchain,
    suite_aot_state,
)
from agent_env import sanitize_env  # noqa: E402
from production_boot_closure import (  # noqa: E402
    combine_boot_closure,
    validate_installed_link_archive,
)
import jvm_sandbox  # noqa: E402

CATEGORIES = ("imaginary", "spectral", "shootout", "real")

OK_STATUS = "ok (byte-identical)"

#: Process-group ids of live nested child sessions. Every child below runs
#: with ``start_new_session=True`` (or inside ``jvm_sandbox.launch``, which
#: does the same), so an outer supervisor's process-group kill cannot reach
#: them; ``_handle_termination`` ends every registered group when this
#: coordinator is told to stop, and the per-spawn timeout path below ends its
#: own group with SIGTERM, a grace poll, then SIGKILL.
_ACTIVE_CHILD_PGIDS: set[int] = set()

#: Seconds a terminating coordinator gives each nested child session to exit
#: on SIGTERM before escalating to SIGKILL (bounded: the handler must not
#: hang shutdown).
_TERMINATION_GRACE = 2.0


def _handle_termination(signum: int, _frame: object) -> None:
    """End every tracked nested child session, then exit 128+signum.

    Installed for SIGTERM/SIGINT while the campaign runs: each tracked
    process group gets SIGTERM, a bounded grace poll, then SIGKILL for
    survivors. Never raises anything but ``SystemExit``.
    """
    terminate_tracked_groups()
    raise SystemExit(128 + signum)


def terminate_tracked_groups(grace: float = _TERMINATION_GRACE) -> None:
    """SIGTERM every tracked group, give ``grace`` seconds, SIGKILL survivors."""
    for pgid in sorted(_ACTIVE_CHILD_PGIDS):
        try:
            os.killpg(pgid, signal.SIGTERM)
        except OSError:
            continue
    deadline = time.monotonic() + grace
    for pgid in sorted(_ACTIVE_CHILD_PGIDS):
        try:
            while time.monotonic() < deadline:
                try:
                    os.killpg(pgid, 0)
                except OSError:
                    break
                time.sleep(0.05)
            else:
                try:
                    os.killpg(pgid, signal.SIGKILL)
                except OSError:
                    pass
                continue
            try:
                os.killpg(pgid, signal.SIGKILL)
            except OSError:
                pass
        except OSError:
            pass


def install_signal_handlers() -> None:
    """Route SIGTERM/SIGINT through the tracked-group cleanup handler."""
    signal.signal(signal.SIGTERM, _handle_termination)
    signal.signal(signal.SIGINT, _handle_termination)


@contextlib.contextmanager
def _child_env_process_scope() -> Iterator[None]:
    """Run an env-inheriting spawn under the credential-stripped environment.

    Some helper spawns (notably the ``otool`` probe inside
    ``jvm_sandbox.native_inputs``) inherit the process environment. This
    scope swaps ``os.environ`` for the sanitized mapping for exactly the
    wrapped call, then restores it.
    """
    saved = dict(os.environ)
    sanitized = child_env()
    os.environ.clear()
    os.environ.update(sanitized)
    try:
        yield
    finally:
        os.environ.clear()
        os.environ.update(saved)


@contextlib.contextmanager
def _sanitized_process_env() -> Iterator[None]:
    """Run a driver interaction with secrets stripped from ``os.environ``.

    ``FullBackendDriver.start()`` copies ``os.environ`` when spawning the
    persistent Java compiler process, and a batch compile may internally
    restart that driver. This scope swaps the live process environment for
    :py:func:`agent_env.sanitize_env` for exactly the wrapped call (saving
    and restoring the original mapping in ``finally``), so no secret env
    var can ever leak into the warm Java driver on start or restart.
    """
    saved = dict(os.environ)
    clean = sanitize_env()
    os.environ.clear()
    os.environ.update(clean)
    try:
        yield
    finally:
        os.environ.clear()
        os.environ.update(saved)


@contextlib.contextmanager
def _child_session_scope() -> Iterator[object]:
    """Register nested child sessions for ``_handle_termination``.

    Yields a ``started`` callback in the shape ``jvm_sandbox.launch`` calls
    it with (``(proc, work)``); every registered pgid is unregistered on
    exit, including timeouts and failures.
    """
    box: list[int] = []

    def _started(proc: object, *_args: object) -> None:
        pid = getattr(proc, "pid", None)
        if isinstance(pid, int):
            box.append(pid)
            _ACTIVE_CHILD_PGIDS.add(pid)

    try:
        yield _started
    finally:
        for pid in box:
            _ACTIVE_CHILD_PGIDS.discard(pid)


def child_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    """Credential-stripped child environment for every spawned subprocess."""
    env = sanitize_env()
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    if extra:
        env.update(extra)
    return env


def run_tracked(
    argv: list[str],
    *,
    cwd: Path,
    env: dict[str, str],
    timeout: float,
) -> subprocess.CompletedProcess[bytes]:
    """Run one child in a new session, tracked while it is alive.

    On timeout the group first gets SIGTERM and up to ``_TERMINATION_GRACE``
    seconds to clean up nested sessions before escalating to SIGKILL, then
    ``subprocess.TimeoutExpired`` is raised. The pgid is unregistered on
    every path so no child process group ever leaks.
    """
    proc = subprocess.Popen(
        argv,
        cwd=str(cwd),
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        start_new_session=True,
    )
    _ACTIVE_CHILD_PGIDS.add(proc.pid)
    try:
        try:
            out, err = proc.communicate(timeout=timeout)
        except subprocess.TimeoutExpired as exc:
            try:
                os.killpg(proc.pid, signal.SIGTERM)
            except ProcessLookupError:
                pass
            grace_deadline = time.monotonic() + _TERMINATION_GRACE
            while time.monotonic() < grace_deadline:
                if proc.poll() is not None:
                    break
                time.sleep(0.05)
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            out, err = proc.communicate()
            raise subprocess.TimeoutExpired(
                exc.cmd, exc.timeout, output=out, stderr=err
            ) from None
        return subprocess.CompletedProcess(argv, proc.returncode, out, err)
    finally:
        _ACTIVE_CHILD_PGIDS.discard(proc.pid)
        if proc.poll() is None:
            try:
                proc.wait(timeout=_TERMINATION_GRACE)
            except subprocess.TimeoutExpired:
                pass


# ---------------------------------------------------------------------------
# nofib discovery and Makefile parsing
# ---------------------------------------------------------------------------

_ASSIGN_RE = re.compile(r"^([A-Za-z_][A-Za-z0-9_]*)\s*(\+?=)\s*(.*?)\s*$")
_HC_OPTS_RE = re.compile(r"^[A-Za-z_][A-Za-z0-9_]*_HC_OPTS$")
_NPLUSK_BINDING_RE = re.compile(
    r"^\s*[A-Za-z_][\w']*((?:\s*\([^()]*\))+)\s*(?:\|.*)?="
)
_NPLUSK_PATTERN_RE = re.compile(r"[A-Za-z_][\w']*\s*\+\s*\d+")
#: A real C-preprocessor directive line: ``#`` followed by a directive keyword.
#: ``#`` characters anywhere else — LaTeX ``#1`` parameters, ``#!`` shebangs,
#: ``#`` inside string literals, option pragmas — never enable ``-XCPP`` on
#: their own. Without this gate the flag is passed to every module in the
#: benchmark, and CPP's backslash-newline splicing breaks the ``\\\n``
#: string gaps of sibling modules that never used CPP (``real/hpg``,
#: ``real/mkhprog``).
_CPP_DIRECTIVE_RE = re.compile(r"^#\s*(if|ifdef|ifndef|elif|else|endif|include|define|undef)\b")
#: A file that enables CPP for itself needs no global flag: a
#: ``{-# LANGUAGE CPP ... #-}`` pragma or a ``{-# OPTIONS_GHC -XCPP ... #-}``
#: pragma makes GHC run CPP over exactly that module, mirroring what
#: upstream nofib relies on (``NofibUtils.hs`` carries its own pragma while
#: ``Main.lhs`` beside it must never see CPP).
_CPP_SELF_PRAGMA_RE = re.compile(
    r"^\s*\{-#\s*(?:LANGUAGE\b[^-]*\bCPP\b|OPTIONS_GHC\b[^-]*-XCPP\b)")


@dataclass
class NofibBenchmark:
    """One benchmark directory: category, name, sources, and Makefile record."""

    category: str
    name: str
    directory: Path
    make: dict = field(default_factory=dict)


def discover_nofib_root(explicit: str | Path | None = None) -> Path:
    """Locate the upstream ``nofib`` tree.

    ``explicit`` (``--nofib-root``) wins when it names a directory holding a
    ``nofib`` tree (either the tree itself or its parent). Otherwise the
    pinned Nix store copies are searched, ``-raw-src`` first.
    """
    if explicit is not None:
        candidate = Path(explicit)
        if (candidate / "imaginary").is_dir():
            return candidate
        if (candidate / "nofib" / "imaginary").is_dir():
            return candidate / "nofib"
        raise FileNotFoundError(f"nofib tree not found under --nofib-root {candidate}")
    patterns = (
        "/nix/store/*-ghc-9.14*-raw-src/nofib",
        "/nix/store/*-ghc-9.14*-source/nofib",
        "/nix/store/*-ghc-*-raw-src/nofib",
        "/nix/store/*-ghc-*-source/nofib",
    )
    for pattern in patterns:
        for hit in sorted(glob.glob(pattern)):
            if Path(hit).is_dir():
                return Path(hit)
    raise FileNotFoundError(
        "nofib root not found in /nix/store/*-ghc-*-raw-src/nofib or "
        "/nix/store/*-ghc-*-source/nofib; pass --nofib-root <path>"
    )


def _read_makefile_assignments(path: Path) -> dict:
    """Parse the small assignment subset of a nofib benchmark ``Makefile``.

    Understands ``VAR = value`` (reset) and ``VAR += value`` (append) for
    ``FAST_OPTS``/``NORM_OPTS``/``SLOW_OPTS``, ``PROG_ARGS``, ``SRCS``,
    ``STDIN_FILE``, and any ``*_HC_OPTS``. Comment lines, blank lines,
    ``include`` directives, and backslash continuations are handled;
    everything else is ignored. Values are ``shlex``-split so quoted
    arguments survive intact.
    """
    rec: dict = {
        "fast_opts": None,
        "norm_opts": None,
        "slow_opts": None,
        "prog_args": [],
        "srcs": None,
        "excluded_srcs": [],
        "hc_opts": [],
        "stdin_file": None,
        "text": "",
    }
    try:
        raw = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return rec
    rec["text"] = raw
    logical: list[str] = []
    for line in raw.replace("\\\n", " ").splitlines():
        code = line.split("#", 1)[0].rstrip()
        if not code.strip():
            continue
        if code.strip().startswith(("include", "-include")):
            continue
        logical.append(code)
    opt_keys = {"FAST_OPTS": "fast_opts", "NORM_OPTS": "norm_opts", "SLOW_OPTS": "slow_opts"}
    for line in logical:
        match = _ASSIGN_RE.match(line.strip())
        if not match:
            continue
        key, op, value = match.group(1), match.group(2), match.group(3)
        try:
            words = shlex.split(value) if value.strip() else []
        except ValueError:
            words = value.split()
        if key in opt_keys:
            slot = opt_keys[key]
            if op == "=" or rec[slot] is None:
                rec[slot] = list(words)
            else:
                rec[slot].extend(words)
        elif key == "PROG_ARGS":
            if op == "=":
                rec["prog_args"] = list(words)
            else:
                rec["prog_args"].extend(words)
        elif key == "SRCS":
            if op == "=" or rec["srcs"] is None:
                rec["srcs"] = list(words)
            else:
                rec["srcs"].extend(words)
        elif key == "EXCLUDED_SRCS":
            if op == "=":
                rec["excluded_srcs"] = list(words)
            else:
                rec["excluded_srcs"].extend(words)
        elif key == "STDIN_FILE":
            rec["stdin_file"] = value.strip()
        elif _HC_OPTS_RE.match(key):
            rec["hc_opts"].extend(words)
    return rec


def _subdirs_with_makefile(parent: Path) -> list[Path]:
    try:
        entries = sorted(parent.iterdir())
    except OSError:
        return []
    return [e for e in entries if e.is_dir() and (e / "Makefile").is_file()]


def _read_subdirs(makefile: Path) -> list[str]:
    """Names from a group ``Makefile``'s ``SUBDIRS`` assignment, if any."""
    try:
        raw = makefile.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return []
    names: list[str] = []
    for line in raw.replace("\\\n", " ").splitlines():
        code = line.split("#", 1)[0].strip()
        if not code:
            continue
        match = re.match(r"^SUBDIRS\s*\+?=\s*(.*?)\s*$", code)
        if match:
            try:
                names.extend(shlex.split(match.group(1)))
            except ValueError:
                names.extend(match.group(1).split())
    return names


def discover_benchmarks(
    root: Path, categories: tuple[str, ...] | list[str] = CATEGORIES
) -> list[NofibBenchmark]:
    """Enumerate benchmark directories under ``root/<category>/``.

    A directory holding a ``Makefile`` and Haskell sources is one benchmark.
    ``spectral/hartel``-style group directories (a ``Makefile`` with
    ``SUBDIRS`` but no Haskell sources of their own) expand to one benchmark
    per subdirectory named ``hartel/<sub>``; the parent's shared ``.hs``
    companions are resolved at stage time from imports.
    """
    found: list[NofibBenchmark] = []
    for category in categories:
        cat_dir = root / category
        if not cat_dir.is_dir():
            continue
        for sub in _subdirs_with_makefile(cat_dir):
            names = [
                name for name in _read_subdirs(sub / "Makefile")
                if (sub / name).is_dir() and (sub / name / "Makefile").is_file()
            ]
            if names:
                for name in names:
                    bench_dir = sub / name
                    found.append(
                        NofibBenchmark(
                            category=category,
                            name=f"{sub.name}/{name}",
                            directory=bench_dir,
                            make=_read_makefile_assignments(bench_dir / "Makefile"),
                        )
                    )
                continue
            found.append(
                NofibBenchmark(
                    category=category,
                    name=sub.name,
                    directory=sub,
                    make=_read_makefile_assignments(sub / "Makefile"),
                )
            )
    return sorted(found, key=lambda bench: (bench.category, bench.name))


def select_benchmarks(
    benchmarks: list[NofibBenchmark],
    only: list[str] | None,
) -> list[NofibBenchmark]:
    """Restrict to ``--only`` names (full ``hartel/wang`` or basename ``wang``)."""
    if not only:
        return list(benchmarks)
    wanted = {name.strip() for name in only if name.strip()}
    selected = [
        bench
        for bench in benchmarks
        if bench.name in wanted or bench.name.split("/")[-1] in wanted
    ]
    missing = wanted - {
        bench.name for bench in selected
    } - {
        bench.name.split("/")[-1] for bench in selected
    }
    if missing:
        known = ", ".join(bench.name for bench in benchmarks[:20])
        raise SystemExit(
            f"unknown --only benchmark(s): {sorted(missing)} "
            f"(showing first 20 known: {known} ...)"
        )
    return selected


def split_rts_args(args: list[str]) -> tuple[list[str], list[str]]:
    """Split ``+RTS ... -RTS`` segments out of ``PROG_ARGS``.

    The GHC RTS flag surface does not exist on the JVM: RTS segments are
    passed to the native binary (built with ``-rtsopts``) and withheld from
    the JVM run, which receives exactly the program-argument remainder. Both
    halves are recorded per benchmark so the split is auditable.
    """
    prog: list[str] = []
    rts: list[str] = []
    in_rts = False
    for token in args:
        if token == "+RTS":
            in_rts = True
            continue
        if token == "-RTS":
            in_rts = False
            continue
        (rts if in_rts else prog).append(token)
    return prog, rts


def resolve_speed_args(make: dict, speed: str) -> tuple[str, list[str]]:
    """Pick the argument list for ``--speed fast|norm|slow`` with fallback.

    ``fast`` prefers ``FAST_OPTS``, then ``NORM_OPTS``, then ``SLOW_OPTS``;
    ``norm`` prefers ``NORM_OPTS`` first; ``slow`` prefers ``SLOW_OPTS``,
    then ``NORM_OPTS``, then ``FAST_OPTS``. An empty list means the benchmark
    takes no arguments.
    """
    order = (
        ("fast_opts", "FAST"),
        ("norm_opts", "NORM"),
        ("slow_opts", "SLOW"),
    )
    if speed == "norm":
        order = (order[1], order[0], order[2])
    elif speed == "slow":
        order = (order[2], order[1], order[0])
    for key, _label in order:
        if make.get(key):
            return key, list(make[key])
    return "none", []


def golden_for(directory: Path, stem: str, speed: str) -> Path | None:
    """Speed-appropriate golden stdout: ``<stem>.{faststdout,stdout,slowstdout}``."""
    if speed == "fast":
        candidates = (f"{stem}.faststdout", f"{stem}.stdout", f"{stem}.slowstdout")
    elif speed == "slow":
        candidates = (f"{stem}.slowstdout", f"{stem}.stdout", f"{stem}.faststdout")
    else:
        candidates = (f"{stem}.stdout", f"{stem}.faststdout", f"{stem}.slowstdout")
    for name in candidates:
        path = directory / name
        if path.is_file():
            return path
    return None


def stdin_for(directory: Path, stem: str, speed: str, make: dict) -> Path | None:
    """Speed-appropriate stdin file, honouring ``STDIN_FILE`` when set."""
    if make.get("stdin_file"):
        explicit = directory / make["stdin_file"]
        if explicit.is_file():
            return explicit
    if speed == "fast":
        names = (f"{stem}.faststdin", f"{stem}.stdin", f"{stem}.slowstdin")
    elif speed == "slow":
        names = (f"{stem}.slowstdin", f"{stem}.stdin", f"{stem}.faststdin")
    else:
        names = (f"{stem}.stdin", f"{stem}.faststdin", f"{stem}.slowstdin")
    for name in names:
        path = directory / name
        if path.is_file():
            return path
    return None


_STDIN_TOKEN_RE = re.compile(r"[\w][\w.\-]*\.(?:faststdin|slowstdin|stdin)")


def _input_file_options(make_text: str) -> list[str]:
    """Every ``INPUT_FILE = <name>`` value in mode-conditional Makefile text."""
    return re.findall(r"(?m)^\s*INPUT_FILE\s*=\s*(\S+)\s*$", make_text or "")


def _pick_speed_stdin(candidates: list[str], speed: str) -> str | None:
    """Speed-appropriate stdin name from Makefile references.

    ``fast`` prefers ``*.faststdin``, ``slow`` prefers ``*.slowstdin``,
    otherwise plain ``*.stdin``; falls back to the first candidate.
    """
    if not candidates:
        return None
    ordered = sorted(set(candidates))
    if speed == "fast":
        suffixes = (".faststdin", ".stdin", ".slowstdin")
    elif speed == "slow":
        suffixes = (".slowstdin", ".stdin", ".faststdin")
    else:
        suffixes = (".stdin", ".faststdin", ".slowstdin")
    for suffix in suffixes:
        for name in ordered:
            if name.endswith(suffix):
                return name
    return ordered[0]


def required_stdin_name(stem: str, make: dict, speed: str) -> str | None:
    """Stdin file a benchmark's Makefile declares, or None when stdin is free.

    A benchmark *requires* stdin when its Makefile names an input file via
    ``INPUT_FILE`` (mode-conditional branches included), ``STDIN_FILE``, a
    ``boot`` target (``boot :: banner.stdout banner.stdin``), or a ``<``
    redirection / ``*.stdin`` reference. Such benchmarks must never run
    with ``stdin_bytes = None``: when the file is absent from the tree it
    has to be generated in staging, else the benchmark is
    ``blocked: missing-input``.
    """
    make_text = make.get("text", "") or ""
    options = _input_file_options(make_text)
    if options:
        return _pick_speed_stdin(options, speed)
    if make.get("stdin_file"):
        return Path(make["stdin_file"]).name
    refs: list[str] = []
    for line in make_text.splitlines():
        code = line.split("#", 1)[0]
        refs.extend(_STDIN_TOKEN_RE.findall(code))
    return _pick_speed_stdin(refs, speed)


#: Sandbox output ceiling (bytes per stream) for nofib campaign runs and
#: fasta-derived stdin generation. ``jvm_sandbox.OUTPUT_CAP`` (16 MiB)
#: stays the default everywhere else; the campaign passes this wider
#: ceiling explicitly so the genuine ``shootout/reverse-complement`` fast
#: workload fits untruncated: ``fasta 5000000`` emits ~51 MB (2N+3N+5N
#: bases plus line breaks) and reverse-complement echoes roughly as much.
#: Benchmarks whose output fits 16 MiB produce byte-identical results
#: under either ceiling, so widening admits only the genuine workload.
NOFIB_OUTPUT_CAP = 64 * 1024 * 1024

#: Absolute ceiling for adaptive output-cap escalation (see the timed
#: fork loop in :py:func:`run_benchmark`). Doubling stops here so a
#: genuinely unbounded emitter still fails closed instead of filling
#: the disk; slow ``fasta`` (25M units, ~255 MB) fits under it.
ADAPTIVE_OUTPUT_CAP_MAX = 1024 * 1024 * 1024


def _boot_mode_count(bench_dir: Path, speed: str) -> int | None:
    """Replication count from ``boot.sh`` (``FAST_OPTS=...``) for templates."""
    try:
        text = (bench_dir / "boot.sh").read_text(encoding="utf-8",
                                                 errors="replace")
    except OSError:
        return None
    key = {"fast": "FAST_OPTS", "slow": "SLOW_OPTS"}.get(speed, "NORM_OPTS")
    match = re.search(rf"(?m)^\s*{key}\s*=\s*(\d+)\s*$", text)
    return int(match.group(1)) if match else None


def _ensure_fasta_generator(nofib_root: Path, ghc: str, work_root: Path,
                            timeout: float) -> Path:
    """Native ``shootout/fasta`` stdin generator, compiled once per campaign.

    ``shootout/reverse-complement`` and ``shootout/k-nucleotide`` document
    their input as ``fasta <FAST_OPTS>`` (see their ``boot.sh``); the
    Haskell ``fasta`` program is compiled with native GHC ``-O2`` into the
    campaign work root and reused for every benchmark needing it.
    """
    gen_dir = work_root / "fasta-gen"
    gen_dir.mkdir(parents=True, exist_ok=True)
    binary = gen_dir / "fasta"
    if binary.is_file():
        return binary
    fasta_main = nofib_root / "shootout" / "fasta" / "Main.hs"
    if not fasta_main.is_file():
        raise FileNotFoundError(f"fasta generator source missing: {fasta_main}")
    # Object files must land in the writable campaign directory: the
    # upstream source lives in a read-only Nix store.
    obj_dir = gen_dir / "obj"
    obj_dir.mkdir(parents=True, exist_ok=True)
    argv = [ghc, "-O2", "-outputdir", str(obj_dir),
            str(fasta_main), "-o", str(binary)]
    try:
        proc = run_tracked(
            argv, cwd=fasta_main.parent, env=child_env(), timeout=timeout)
    except subprocess.TimeoutExpired as exc:
        raise CompileFailed(f"fasta generator compile timed out: {exc}") from None
    if proc.returncode != 0 or not binary.is_file():
        tail = proc.stderr.decode("utf-8", "replace")[-1000:]
        raise CompileFailed(f"fasta generator compile failed: {tail}")
    return binary


#: Bytes of fasta-family output per requested size unit. ``fasta 5000000``
#: emits ~51 MB (the ``2N+3N+5N`` expansions plus line breaks, ~10.2
#: bytes/unit), so generator and run ceilings scale from the requested
#: size instead of truncating genuine workloads at norm/slow speeds.
FASTA_BYTES_PER_UNIT = 16


def _run_fasta_generator_sandboxed(binary: Path, size: int,
                                    *, timeout: float,
                                    cap: int | None = None) -> bytes | None:
    """Run the cached native ``fasta`` generator sandboxed; return stdout.

    Fail closed: the only execution path is :py:func:`jvm_sandbox.launch`
    with the :py:func:`native_readable` allowlist (the binary plus its
    linked store directories), stdout captured under ``cap``
    (:py:data:`NOFIB_OUTPUT_CAP` by default), and the child session
    tracked in ``_ACTIVE_CHILD_PGIDS`` — generated code never runs
    unsandboxed. When the sandbox launcher is unavailable (``launch`` is
    None) or either :py:func:`native_readable` or ``launch`` raises
    (``FileNotFoundError``, ``UnsafePath``, ``OSError``, ...), return None
    with no fallback. A nonzero status, a reader-ended run (timeout or
    output cap), or empty stdout likewise yields None.
    """
    argv = [str(binary), str(size)]
    launch = getattr(jvm_sandbox, "launch", None)
    if launch is None:
        return None
    try:
        readable = native_readable(binary)
    except Exception:  # noqa: BLE001
        return None
    try:
        with _child_session_scope() as started:
            record = launch(
                argv, readable=readable, timeout=timeout,
                cpu_seconds=max(1, int(timeout)), jdk=None,
                cap=NOFIB_OUTPUT_CAP if cap is None else cap,
                started=started,
            )
    except Exception:  # noqa: BLE001
        return None
    if (record.status == 0 and record.ended is None
            and record.stdout):
        return record.stdout
    return None


def _generate_fasta_stdin(bench: NofibBenchmark, required_name: str,
                          speed: str, stage_base: Path, work_root: Path,
                          ghc: str, timeout: float) -> tuple[Path, int] | None:
    """Generate ``shootout`` fasta-derived stdin at the exact Makefile size.

    Runs the cached native ``fasta`` generator with the benchmark's own
    mode size (``FAST_OPTS``/``NORM_OPTS``/``SLOW_OPTS`` from its Makefile,
    e.g. ``5000000`` for ``reverse-complement`` fast) into the staged file.
    The requested size is used exactly — never silently clamped — so the
    report's ``fast_opts`` and the staged workload always agree; the
    staged file lives in the benchmark's temporary ``stage_base`` (removed
    with the campaign work root, never persisted in ``.build``), and the
    generator itself always executes sandboxed via
    :py:func:`_run_fasta_generator_sandboxed`. Returns
    ``(staged path, units used)``, or None when generation is unavailable.
    """
    _mode, args = resolve_speed_args(bench.make, speed)
    if not args:
        return None
    try:
        size = int(args[0])
    except ValueError:
        return None
    nofib_root = next(
        (parent for parent in [bench.directory, *bench.directory.parents]
         if (parent / "shootout" / "fasta" / "Main.hs").is_file()),
        None,
    )
    if nofib_root is None:
        return None
    try:
        binary = _ensure_fasta_generator(nofib_root, ghc, work_root, timeout)
    except (CompileFailed, CompileRefused, FileNotFoundError, OSError):
        return None
    gen_cap = max(NOFIB_OUTPUT_CAP, FASTA_BYTES_PER_UNIT * size)
    stdout = _run_fasta_generator_sandboxed(
        binary, size, timeout=timeout, cap=gen_cap)
    if not stdout:
        return None
    staged = stage_base / required_name
    try:
        staged.write_bytes(stdout)
    except OSError:
        return None
    if not staged.is_file() or staged.stat().st_size == 0:
        return None
    return staged, size


def _find_fasta_c_source(bench: NofibBenchmark) -> Path | None:
    """Locate the ``fasta-c.c`` generator next to the benchmark tree.

    Upstream ``shootout`` Makefiles build the C generator from the
    sibling ``fasta`` directory (``../fasta/fasta-c.c``); fall back to
    ``<nofib>/shootout/fasta/fasta-c.c`` for any depth.
    """
    candidates = [
        bench.directory.parent / "fasta" / "fasta-c.c",
        *[
            parent / "shootout" / "fasta" / "fasta-c.c"
            for parent in [bench.directory, *bench.directory.parents]
        ],
    ]
    for candidate in candidates:
        try:
            if candidate.is_file():
                return candidate
        except OSError:
            continue
    return None


def _find_c_compiler() -> str | None:
    """System C compiler for Makefile-recipe C generators (``cc`` first)."""
    for candidate in ("/usr/bin/cc", shutil.which("cc"),
                      shutil.which("clang"), shutil.which("gcc")):
        if candidate:
            return candidate
    return None


def _ensure_fasta_c_generator(source: Path, work_root: Path,
                              timeout: float) -> Path | None:
    """Compile ``fasta-c.c`` with the Makefile recipe (``-std=gnu99 -O3``).

    Mirrors the ``reverse-complement``/``k-nucleotide`` Makefile rule
    (``$(CC) -std=gnu99 -O3 -fomit-frame-pointer``) into the campaign
    work root (never the read-only nofib tree). Returns the binary, or
    None when no C compiler exists or compilation fails.
    """
    cc = _find_c_compiler()
    if cc is None:
        return None
    gen_dir = work_root / "fasta-c-gen"
    gen_dir.mkdir(parents=True, exist_ok=True)
    binary = gen_dir / "fasta-c"
    if binary.is_file():
        return binary
    argv = [cc, "-std=gnu99", "-O3", "-fomit-frame-pointer",
            str(source), "-o", str(binary)]
    try:
        proc = run_tracked(
            argv, cwd=source.parent, env=child_env(), timeout=timeout)
    except (subprocess.TimeoutExpired, OSError):
        return None
    if proc.returncode != 0 or not binary.is_file():
        return None
    return binary


def _generate_fasta_c_stdin(bench: NofibBenchmark, required_name: str,
                            speed: str, stage_base: Path, work_root: Path,
                            timeout: float) -> tuple[Path, int] | None:
    """Generate stdin with the Makefile ``fasta-c`` C recipe at exact size.

    Compiles ``../fasta/fasta-c.c`` per the benchmark Makefile's own
    rule and runs it sandboxed with the mode's exact
    ``FAST_OPTS``/``NORM_OPTS``/``SLOW_OPTS`` size; the ``tr -d '\\r'``
    Makefile pipe is applied in Python (byte-identical: every carriage
    return removed). Returns ``(staged path, units used)``, or None
    when the recipe is unavailable (no ``fasta-c.c``, no C compiler,
    generator failure) — the caller then reports missing-input.
    """
    _mode, args = resolve_speed_args(bench.make, speed)
    if not args:
        return None
    try:
        size = int(args[0])
    except ValueError:
        return None
    source = _find_fasta_c_source(bench)
    if source is None:
        return None
    binary = _ensure_fasta_c_generator(source, work_root, timeout)
    if binary is None:
        return None
    gen_cap = max(NOFIB_OUTPUT_CAP, FASTA_BYTES_PER_UNIT * size)
    stdout = _run_fasta_generator_sandboxed(
        binary, size, timeout=timeout, cap=gen_cap)
    if not stdout:
        return None
    staged = stage_base / required_name
    try:
        staged.write_bytes(stdout.replace(b"\r", b""))
    except OSError:
        return None
    if not staged.is_file() or staged.stat().st_size == 0:
        return None
    return staged, size


def _generate_template_stdin(bench: NofibBenchmark, required_name: str,
                             speed: str,
                             stage_base: Path) -> tuple[Path | None, bytes | None]:
    """Generate stdin (and the reference stdout) from ``*.stdin.template``.

    ``spectral/banner`` ships ``banner.stdin.template`` /
    ``banner.stdout.template`` plus a ``boot.sh`` replication count
    (``FAST_OPTS=3500``): the staged stdin is the template replicated that
    many times, and the replicated stdout template is the reference output
    the campaign compares against (no ``banner.stdout`` golden ships).
    Returns ``(staged_stdin, reference_stdout)``; either may be None.
    """
    stem = bench.directory.name
    in_tpl = bench.directory / f"{stem}.stdin.template"
    if not in_tpl.is_file():
        return None, None
    count = _boot_mode_count(bench.directory, speed)
    if count is None or count <= 0:
        return None, None
    try:
        chunk = in_tpl.read_bytes()
    except OSError:
        return None, None
    if not chunk:
        return None, None
    if len(chunk) * count > 256 * 1024 * 1024:
        return None, None
    staged = stage_base / required_name
    try:
        with staged.open("wb") as fh:
            for _ in range(count):
                fh.write(chunk)
    except OSError:
        return None, None
    reference: bytes | None = None
    out_tpl = bench.directory / f"{stem}.stdout.template"
    try:
        out_chunk = out_tpl.read_bytes() if out_tpl.is_file() else b""
    except OSError:
        out_chunk = b""
    if out_chunk and len(out_chunk) * count <= 16 * 1024 * 1024:
        reference = out_chunk * count
    return staged, reference


def generate_required_stdin(bench: NofibBenchmark, required_name: str,
                            speed: str, stage_base: Path, work_root: Path,
                            ghc: str, timeout: float
                            ) -> tuple[Path | None, bytes | None, int | None]:
    """Stage a Makefile-required stdin file.

    Dispatches on the benchmark's own generation recipe: ``fasta-c``
    Makefile inputs (``reverse-complement``/``k-nucleotide``, whose
    Makefiles build the C generator from ``../fasta/fasta-c.c``) are
    produced with the recipe-exact C binary at the mode size;
    fasta-derived inputs (``shootout`` programs whose ``boot.sh`` runs
    the ``fasta`` generator) use the cached native ``fasta`` binary;
    template inputs (``banner.stdin.template``) are replicated per
    ``boot.sh`` counts, which also yields the reference stdout. Returns
    ``(staged path, reference stdout, fasta units used or None)``;
    ``(None, None, None)`` means the input is required but cannot be
    generated in staging.
    """
    make_text = bench.make.get("text", "") or ""
    if "fasta-c" in make_text:
        generated = _generate_fasta_c_stdin(
            bench, required_name, speed, stage_base, work_root,
            timeout)
        if generated is not None:
            staged, size = generated
            return staged, None, size
    if (bench.directory / "boot.sh").is_file():
        try:
            boot_text = (bench.directory / "boot.sh").read_text(
                encoding="utf-8", errors="replace")
        except OSError:
            boot_text = ""
        if "fasta" in boot_text:
            generated = _generate_fasta_stdin(
                bench, required_name, speed, stage_base, work_root, ghc,
                timeout)
            if generated is not None:
                staged, size = generated
                return staged, None, size
    staged, reference = _generate_template_stdin(
        bench, required_name, speed, stage_base)
    return staged, reference, None


_HASKELL_SYMBOL_CHARS = frozenset("!#$%&*+./<=>?@\\^|-~:")


def _strip_haskell_block_comments(text: str) -> str:
    """Remove ``{- ... -}`` block comments, preserving ``{-# ... #-}`` pragmas.

    Haskell block comments nest, so a depth counter is used. ``{-#``
    opens a pragma instead (copied through to its ``#-}`` close), string
    and character literals are honored so a ``{-`` inside ``"..."`` does
    not start a comment, and ``--`` line comments (``--`` not followed by
    a symbol character, per the Haskell report) are skipped so a ``{-``
    inside one is not treated as a comment opener either.
    """
    out: list[str] = []
    i = 0
    n = len(text)
    while i < n:
        two = text[i:i + 2]
        if two == "{-":
            if text[i:i + 3] == "{-#":
                end = text.find("#-}", i + 3)
                end = n if end < 0 else end + 3
                out.append(text[i:end])
                i = end
            else:
                depth = 1
                i += 2
                while i < n and depth > 0:
                    if text.startswith("{-", i):
                        depth += 1
                        i += 2
                    elif text.startswith("-}", i):
                        depth -= 1
                        i += 2
                    else:
                        i += 1
        elif text[i] in ("\"", "'"):
            quote = text[i]
            prev_c = text[i - 1] if i > 0 else ""
            if quote == "'" and (
                    prev_c.isalnum() or prev_c in ("_", "'")):
                # Trailing apostrophe of an identifier (``f' x = 1``):
                # in Haskell ``'`` preceded by an identifier character
                # is part of the identifier, never a character literal.
                out.append(text[i])
                i += 1
                continue
            start = i
            i += 1
            while i < n:
                if text[i] == "\\":
                    i += 2
                    continue
                if text[i] == quote:
                    i += 1
                    break
                if text[i] == "\n":
                    # A character (or string) literal never spans lines:
                    # a stray quote must never swallow a following
                    # ``{- ... -}`` block comment.
                    break
                i += 1
            out.append(text[start:i])
        elif two == "--" and (i + 2 >= n or text[i + 2] not in _HASKELL_SYMBOL_CHARS):
            end = text.find("\n", i)
            if end < 0:
                break
            out.append(text[i:end])
            i = end
        else:
            out.append(text[i])
            i += 1
    return "".join(out)


def _expand_tabs(text: str, start_col: int = 0) -> str:
    """Expand tabs like GHC's unlit ``egetc`` (tab stops every 8 columns).

    ``start_col`` is the column the first character sits at (the bird
    ``>`` it replaces already advanced past column 0).
    """
    out: list[str] = []
    col = start_col
    for char in text:
        if char == "\t":
            spaces = 8 - (col % 8)
            out.append(" " * spaces)
            col += spaces
        else:
            out.append(char)
            col += 1
    return "".join(out)


def unlit_lhs(text: str) -> str:
    """Unliterate ``.lhs`` source, mirroring GHC's ``unlit`` output text.

    Every input line maps to exactly one output line (code or blank) so
    reported line numbers still match the original file. Semantics follow
    ``utils/unlit/unlit.c`` in the pinned GHC tree:

    - bird-track lines (``>``-prefixed) become code with the ``>``
      replaced by a single space (column-preserving, not stripped) and
      tabs expanded;
    - column-0 ``#`` lines pass through verbatim (``leavecpp`` default),
      except ``#!`` shebang lines, which become blank to preserve the
      line count;
    - ``\\begin{code}`` (after leading whitespace) opens a code region
      whose lines copy verbatim; a column-0 ``\\end{code}`` prefix
      closes it; anything else outside code is blank.
    """
    out: list[str] = []
    in_code = False
    for line in text.splitlines():
        if in_code:
            if line.startswith("\\end{code}"):
                in_code = False
                out.append("")
            else:
                out.append(line)
        elif line.startswith("#"):
            if line.startswith("#!"):
                out.append("")
            else:
                out.append("#" + _expand_tabs(line[1:], start_col=1))
        elif line.startswith(">"):
            out.append(" " + _expand_tabs(line[1:], start_col=1))
        elif line.lstrip().startswith("\\begin{code}"):
            in_code = True
            out.append("")
        else:
            out.append("")
    # Every input line yields exactly one output line plus a terminator, so
    # ``splitlines`` counts agree and line numbers match the original file
    # (a missing final newline in the input gains a harmless terminator).
    return "".join(line + "\n" for line in out)


def _scan_text_for_scan(path: Path) -> str:
    """File text as the compiler sees it: ``.lhs`` unliterated first."""
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return ""
    if path.suffix == ".lhs":
        text = unlit_lhs(text)
    return text


def detect_source_flags(sources: list[Path]) -> tuple[bool, bool]:
    """Detect legacy ``NPlusKPatterns`` use and ``-XCPP`` need in sources.

    Returns ``(needs_nplusk, needs_xcpp)``. NPlusK detection looks for
    ``(n+k)`` shapes in function-binding pattern position (not arithmetic in
    expression position); CPP detection looks for real preprocessor
    directive lines (``#`` followed by ``if``/``ifdef``/``ifndef``/``elif``/
    ``else``/``endif``/``include``/``define``/``undef``). A bare ``#``
    elsewhere — LaTeX ``#1`` parameters, ``#!`` shebangs, ``#`` inside
    string literals — never triggers the flag, and a file that enables CPP
    for itself (``{-# LANGUAGE CPP #-}`` or ``{-# OPTIONS_GHC -XCPP #-}``)
    does not force the global flag onto its siblings. Haskell block
    comments ``{- ... -}`` are stripped first (illustrative C++ inside a
    comment, e.g. ``spectral/cryptarithm1``, must never trigger ``-XCPP``),
    and ``.lhs`` sources are unliterated before scanning.
    """
    needs_xcpp = False
    needs_nplusk = False
    for source in sources:
        text = _scan_text_for_scan(source)
        if not text:
            continue
        text = _strip_haskell_block_comments(text)
        lines = text.splitlines()
        self_cpp = any(_CPP_SELF_PRAGMA_RE.match(line) for line in lines)
        for line in lines:
            if not self_cpp and _CPP_DIRECTIVE_RE.match(line.lstrip()):
                needs_xcpp = True
            binding = _NPLUSK_BINDING_RE.match(line)
            if binding and _NPLUSK_PATTERN_RE.search(binding.group(1)):
                needs_nplusk = True
        if needs_xcpp and needs_nplusk:
            break
    return needs_nplusk, needs_xcpp


def makefile_needs_cpp(text: str) -> bool:
    """True when the Makefile itself names a C-preprocessor option."""
    return bool(re.search(r"-XCPP|-cpp\b|\bCPP\b", text))


# ---------------------------------------------------------------------------
# Staging and compilation
# ---------------------------------------------------------------------------

_IMPORT_RE = re.compile(r"^\s*import\s+(?:qualified\s+)?([A-Za-z_][\w.']*)", re.M)
_MODULE_RE = re.compile(r"^\s*module\s+([A-Za-z_][\w.']*)", re.M)


def main_module_of(path: Path) -> str:
    """Declared module name of a Haskell source (``Main`` when absent).

    ``.lhs`` sources are unliterated first: bird-tracked ``> module ...``
    lines are code, and LaTeX-style headers only appear inside code blocks.
    """
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return "Main"
    if path.suffix == ".lhs":
        text = unlit_lhs(text)
    match = _MODULE_RE.search(text)
    return match.group(1).split()[0] if match else "Main"


def _run_real_unlit(
    unlit_bin: str,
    text: str,
    timeout: float = 60.0,
) -> str | None:
    """Unliterate via the real ``unlit`` binary filter (None when unusable).

    Runs ``unlit`` as a stdin-to-stdout filter (the interface GHC's own
    literate phase uses) and validates the authoritative output before
    trusting it: exit 0, UTF-8-decodable stdout, and exact line-count
    preservation against the input (the twin contract
    :func:`unlit_lhs` documents, so downstream line numbers still match
    the original ``.lhs``). Anything else — missing/non-executable
    binary, timeout, nonzero exit, undecodable bytes, line-count drift —
    returns None so the caller falls back to hand-rolled
    :func:`unlit_lhs`. Never raises; never accepts diverging output.
    """
    if not unlit_bin or not _nofib_executable(unlit_bin):
        return None
    try:
        proc = subprocess.run(
            [unlit_bin],
            input=text.encode("utf-8", errors="replace"),
            capture_output=True,
            timeout=timeout,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        return None
    if proc.returncode != 0:
        return None
    try:
        out = proc.stdout.decode("utf-8")
    except ValueError:
        return None
    if len(out.splitlines()) != len(text.splitlines()):
        return None
    return out


def write_unlit_twins(
    hs_files: list[Path],
    unlit_bin: str | None = None,
    methods: dict | None = None,
) -> dict[Path, Path]:
    """Write line-count-preserving ``.hs`` twins next to staged ``.lhs`` files.

    The real ``unlit`` binary is authoritative when available: every
    staged ``.lhs`` compile target whose text the resolved ``unlit``
    validates (exit 0 with line-count-preserving output) gets a twin
    unliterated by that binary. Otherwise the hand-rolled
    :func:`unlit_lhs` twin is written (same directory, same stem;
    ``<stem>.unlit.hs`` when that name is taken): the JVM frontend tree
    has no ``unlit`` binary of its own, so a missing/unusable ``unlit``
    must never block JVM-side staging. Native GHC keeps compiling the
    ``.lhs`` originals. Returns ``{original: twin}``; when ``methods``
    is a dict it is filled with ``{original.name: "real-unlit" |
    "hand-rolled"}`` provenance per twin. ``unlit_bin`` defaults to the
    ``PATH`` ``unlit`` (``""`` when absent).
    """
    if unlit_bin is None:
        unlit_bin = shutil.which("unlit") or ""
    twins: dict[Path, Path] = {}
    for path in hs_files:
        if path.suffix != ".lhs":
            continue
        twin = path.with_suffix(".hs")
        if twin.exists():
            twin = path.with_name(path.stem + ".unlit.hs")
        try:
            text = path.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        twin_text = _run_real_unlit(unlit_bin, text)
        method = "real-unlit" if twin_text is not None else "hand-rolled"
        if twin_text is None:
            twin_text = unlit_lhs(text)
        try:
            twin.write_text(twin_text, encoding="utf-8")
        except OSError:
            continue
        twins[path] = twin
        if methods is not None:
            methods[path.name] = method
    return twins


def jvm_sources(plan: dict) -> list[Path]:
    """Explicit JVM compile targets: ``.lhs`` entries replaced by unlit twins."""
    twins = plan.get("lhs_unlit", {})
    return [twins.get(path, path) for path in plan["hs_files"]]


def is_group_child(bench: NofibBenchmark) -> bool:
    """True exactly for ``hartel``-style group children.

    :py:func:`discover_benchmarks` expands a group directory into one
    benchmark per child named ``"<group>/<name>"``; leaf benchmarks keep
    plain names. The slash mirrors discovery with no per-benchmark
    recognition and no tree I/O. Reading the parent ``Makefile`` for
    ``SUBDIRS`` instead misfires on every leaf: the *category*
    ``Makefile`` (``spectral/Makefile``, ...) always lists ``SUBDIRS``,
    so every benchmark would stage group-shaped (``src/`` + a spare
    ``-i`` root, silently shadowing any future category-level ``.hs``
    helper into all its stages).
    """
    return "/" in bench.name


def stage_benchmark(
    bench: NofibBenchmark, dest: Path, group: bool = False
) -> dict:
    """Copy a benchmark into isolated ``dest``; resolve the compile file list.

    Copies every regular file except ``Makefile``/``opts.mk`` (sources, data
    files, stdin files, companion C). The compile list is ``SRCS`` when the
    Makefile sets it, else ``Main.hs``/``Main.lhs``, else every ``.hs``/``.lhs``
    file. Missing modules imported by staged sources are pulled from the
    benchmark's parent (``hartel``-style group sharing) when present there,
    then from an ancestor's ``nofib-common/`` (upstream ``boilerplate.mk``
    compiles ``$(TOP)/nofib-common/*.hs`` as ``EXTRA_SRCS`` of every
    benchmark).
    For group children (``hartel/wang``), bench files live in ``dest/src/``
    with the parent's shared sources at ``dest/`` so ``#include "../X.hs"``
    keeps resolving; otherwise everything is flat in ``dest/``.
    Returns a plan dict with ``main``, ``base``, ``roots``, ``hs_files``,
    ``c_files``, ``data``.
    """
    dest.mkdir(parents=True, exist_ok=True)
    base = dest / "src" if group else dest
    base.mkdir(parents=True, exist_ok=True)
    # Note [B3 Perf Runner Tooling]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # BATCH 134 linearizes the O(N^2) / repeated-scan hot paths in the
    # perf runners without touching any INV-TEST-001..004 gate: guard
    # predicates, SHA-256 same-source verification, the seeded canary,
    # ratio/geomean formulas, CLI flags, and JSON schemas are
    # byte-for-byte preserved. The pattern throughout is the same:
    # build an indexed dict/set (or read a file) ONCE, then answer every
    # per-cell / per-module query from the index in O(1). Hot regexes
    # live precompiled at module level; no `re.compile` / `re.search`
    # with a pattern string remains on any per-cell path.
    # Single directory listing partitioned in memory (was: two full
    # `iterdir()` scans of the benchmark directory).
    dir_entries = sorted(bench.directory.iterdir())
    for entry in dir_entries:
        if not entry.is_file():
            continue
        if entry.name in ("Makefile", "opts.mk"):
            continue
        shutil.copy2(entry, base / entry.name)
    for entry in dir_entries:
        if entry.is_dir() and not entry.name.startswith("."):
            target = base / entry.name
            if not target.exists():
                shutil.copytree(entry, target, ignore_dangling_symlinks=True)
    if group:
        parent = bench.directory.parent
        try:
            siblings = sorted(parent.iterdir())
        except OSError:
            siblings = []
        for sibling in siblings:
            if sibling.is_file() and sibling.suffix in (".hs", ".lhs"):
                if not (dest / sibling.name).exists():
                    shutil.copy2(sibling, dest / sibling.name)
    staged_hs = sorted(base.glob("*.hs")) + sorted(base.glob("*.lhs"))
    excluded = {Path(name).name for name in bench.make.get("excluded_srcs", [])}
    srcs = bench.make.get("srcs")
    if srcs:
        hs_files: list[Path] = []
        c_files: list[Path] = []
        for name in srcs:
            if Path(name).name in excluded:
                continue
            candidate = base / name
            if candidate.suffix in (".hs", ".lhs"):
                hs_files.append(candidate)
            elif candidate.suffix == ".c":
                c_files.append(candidate)
    else:
        main_hs = base / "Main.hs"
        main_lhs = base / "Main.lhs"
        if main_hs.is_file():
            hs_files = [main_hs]
        elif main_lhs.is_file():
            hs_files = [main_lhs]
        else:
            hs_files = [path for path in staged_hs
                        if path.name not in excluded]
        c_files = []
    hs_files = [path for path in hs_files if path.name not in excluded]
    wanted_modules: set[str] = set()
    for hs_file in list(hs_files):
        try:
            text = hs_file.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        if hs_file.suffix == ".lhs":
            text = unlit_lhs(text)
        wanted_modules.update(_IMPORT_RE.findall(text))
    have = {path.stem for path in staged_hs}
    parent = bench.directory.parent
    # B3: index each donor directory ONCE (filename -> path) instead of
    # issuing one `is_file()` stat probe per (module, suffix, directory).
    # Lookup order (parent first, `.hs` before `.lhs`) is unchanged, so
    # the staged file set is identical.
    def _donor_index(directory: Path) -> dict[str, Path]:
        try:
            candidates = sorted(directory.iterdir())
        except OSError:
            return {}
        index: dict[str, Path] = {}
        for candidate in candidates:
            try:
                candidate_is_file = candidate.is_file()
            except OSError:
                continue
            if candidate_is_file:
                index.setdefault(candidate.name, candidate)
        return index

    parent_donors = _donor_index(parent)
    for module in sorted(wanted_modules):
        if "." in module or module in have:
            continue
        for suffix in (".hs", ".lhs"):
            donor = parent_donors.get(f"{module}{suffix}")
            if donor is not None and not (dest / donor.name).exists():
                shutil.copy2(donor, dest / donor.name)
                hs_files.append(dest / donor.name)
                have.add(module)
                break
    # Upstream ``mk/boilerplate.mk`` adds ``$(TOP)/nofib-common/*.hs`` to
    # every benchmark's ``EXTRA_SRCS``; the parent loop above cannot cover
    # helpers that live outside the benchmark's own directory. Mirror that
    # rule without naming any benchmark or module: any still-missing
    # wanted module found under an ancestor's ``nofib-common/`` is staged
    # as an explicit source exactly like a parent donor. A helper absent
    # from the tree keeps the original missing-module verdict (fail
    # closed), and ``nofib-common`` helpers only ever import boot
    # libraries, so no further donor pass is required.
    try:
        anchors = (bench.directory, *bench.directory.parents)
    except OSError:
        anchors = ()
    commons: list[Path] = []
    for anchor in anchors:
        candidate = anchor / "nofib-common"
        try:
            if candidate.is_dir() and candidate not in commons:
                commons.append(candidate)
        except OSError:
            continue
    common_donors = [(common, _donor_index(common)) for common in commons]
    for module in sorted(wanted_modules):
        if "." in module or module in have:
            continue
        for _common, _donor_names in common_donors:
            if module in have:
                break
            for suffix in (".hs", ".lhs"):
                donor = _donor_names.get(f"{module}{suffix}")
                if donor is not None:
                    if not (dest / donor.name).exists():
                        shutil.copy2(donor, dest / donor.name)
                    hs_files.append(dest / donor.name)
                    have.add(module)
                    break
    # At most one explicit target per module: old trees ship alternate
    # drivers (``TestTerm.hs`` declaring ``module Main``), headerless
    # helpers (implicit ``Main``), and same-module copies (``PureEngine.hs``
    # declaring ``module Engine``). The filename-matching file wins each
    # module; the rest stay staged for ``-i`` discovery but are never
    # passed as explicit targets (native ``--make`` never needed them).
    pairs = [(path, main_module_of(path)) for path in hs_files]
    by_module: dict[str, Path] = {}
    for path, module in pairs:
        by_module.setdefault(module, path)
    for path, module in pairs:
        if path.stem == module:
            by_module[module] = path
    winners = set(by_module.values())
    hs_files = [path for path, _ in pairs if path in winners]
    claimed = set(by_module)
    mains = [path for path in hs_files if path.name in ("Main.hs", "Main.lhs")]
    main = mains[0] if mains else (hs_files[0] if hs_files else None)
    if srcs is None and main is not None:
        for extra in sorted(base.glob("*.hs")) + sorted(base.glob("*.lhs")):
            if extra in winners or extra.name in excluded:
                continue
            module = main_module_of(extra)
            if module in claimed:
                continue
            hs_files.append(extra)
            winners.add(extra)
            claimed.add(module)
    roots = [base] if base == dest else [base, dest]
    data = sorted(
        path.name
        for root in roots
        for path in root.iterdir()
        if path.is_file()
        and path.suffix not in (".hs", ".lhs", ".hi", ".o", ".stdout",
                                ".faststdout", ".slowstdout")
        and not path.name.endswith((".stdin", ".faststdin", ".slowstdin"))
    )
    lhs_unlit_methods: dict[str, str] = {}
    lhs_unlit = write_unlit_twins(hs_files, methods=lhs_unlit_methods)
    return {"main": main, "base": base, "roots": roots, "hs_files": hs_files,
            "c_files": c_files, "data": data, "lhs_unlit": lhs_unlit,
            "lhs_unlit_method": lhs_unlit_methods}


def seed_run_dir(plan: dict, dest: Path) -> Path:
    """Seed a private writable run directory as a copy of the staged base.

    The sandboxed run executes with ``cwd`` in this copy (never in the
    staged tree itself): relative data paths keep resolving exactly as
    under nofib (``runtime_files/fast``), while program outputs written
    next to the inputs (``real/maillist`` writes ``runtime_files/fast.tex``
    beside the file named by its argv, and echoes that relative path into
    stdout) land in the disposable copy instead of failing against the
    sandbox's read-only staged tree or polluting it across forks. Every
    entry of ``plan["base"]`` (sources, data, goldens, stdin files) is
    replicated so reads observe byte-identical contents; symlinks are
    never created (files resolve through ``copy2``, directories through
    ``copytree`` with dangling links ignored, mirroring
    :py:func:`stage_benchmark`).
    """
    base = plan["base"]
    dest.mkdir(parents=True, exist_ok=True)
    for entry in sorted(base.iterdir()):
        target = dest / entry.name
        if target.exists():
            continue
        if entry.is_dir() and not entry.is_symlink():
            shutil.copytree(entry, target, ignore_dangling_symlinks=True)
        elif entry.is_file():
            shutil.copy2(entry, target)
    # The staged tree preserves the Nix store's read-only modes; the run
    # copy must be user-writable instead (maillist creates
    # ``runtime_files/fast.tex`` next to its input). Add the owner-write
    # bit to the copy and everything under it; nothing else changes.
    for root, dirs, files in os.walk(dest):
        for name in [root, *[os.path.join(root, d) for d in dirs],
                     *[os.path.join(root, f) for f in files]]:
            if os.path.islink(name):
                continue
            mode = os.stat(name).st_mode
            if not mode & stat.S_IWUSR:
                os.chmod(name, mode | stat.S_IWUSR)
    # Resolved: sandbox ``subpath`` rules match canonical paths
    # (``/var`` vs ``/private/var``).
    return dest.resolve()


def farm_entries(plan: dict) -> list[Path]:
    """Staged data entries (files and directories) for the run-time farm.

    nofib programs open data files by paths relative to the benchmark
    directory (``runtime_files/animals``) or take them as relative argv
    arguments and may echo those arguments into stdout (``mate`` prints
    ``File: runtime_files/heathcote3.prob``). The sandboxed run executes
    with ``cwd`` in a private seeded copy of the staged base (see
    :py:func:`seed_run_dir`), so the farm replicates the staged data
    entries there. Sources, goldens, stdin files, and build metadata are
    excluded; only genuine data entries are copied.
    """
    entries: list[Path] = []
    seen: set[str] = set()
    for root in plan["roots"]:
        try:
            children = sorted(root.iterdir())
        except OSError:
            continue
        for child in children:
            if child.name in seen or child.name.startswith("."):
                continue
            if child.name in ("Makefile", "opts.mk"):
                continue
            if child.is_file() and (
                child.suffix in (".hs", ".lhs", ".hi", ".o", ".c", ".h",
                                 ".stdout", ".faststdout", ".slowstdout")
                or child.name.endswith((".stdin", ".faststdin", ".slowstdin"))
            ):
                continue
            seen.add(child.name)
            entries.append(child)
    return entries


def argv_staged_inputs(run_argv: list[str], base: Path) -> list[str]:
    """Program argv tokens naming files inside the staged base.

    Some nofib programs take their input file as a plain argv token
    (``spectral/sorting`` reads the ``Main.hs``/``Sort.hs`` file named by
    its ``*_OPTS``). Those names are program sources, so
    :py:func:`farm_entries` excludes them, and a benchmark with no other
    data would run in the empty ``sandbox-work`` directory, where both
    sides fail the open identically. The general rule names no benchmark
    and no suffix: a relative argv token resolving to an existing regular
    file under the staged base is a run input, and the per-fork run
    directories are seeded from the base exactly as for farm data, so
    both sides observe byte-identical inputs under a faithful nofib cwd.
    Option tokens (``-...``/``+...``), absolute paths, and tokens escaping
    the base (``..``) never qualify; containment is checked on the
    resolved path, so even a symlinked staged tree cannot smuggle an
    outside read into the sandbox.
    """
    inputs: list[str] = []
    try:
        anchor = base.resolve()
    except OSError:
        return []
    for token in run_argv:
        if not token or token.startswith(("-", "+")):
            continue
        candidate = Path(token)
        if candidate.is_absolute() or ".." in candidate.parts:
            continue
        try:
            resolved = (anchor / token).resolve()
            inside = resolved.relative_to(anchor)
        except (OSError, ValueError):
            continue
        if resolved.is_file() and str(inside) not in inputs:
            inputs.append(token)
    return inputs


_RTS_HC_OPT_RE = re.compile(r"^-[HKMA]")


def split_hc_opts(hc_opts: list[str]) -> tuple[list[str], list[str]]:
    """Split ``*_HC_OPTS`` into compiler flags and withheld RTS/heap flags.

    ``-H``/``-K``/``-M``/``-A`` tokens address the GHC RTS heap/stack
    surface, which does not exist on the JVM: they ride the native compile
    and are withheld from ``ghc-jvm-frontend``. Everything else
    (``-f...``, ``-X...``, ``-package``, ``-i...``, ...) is a language or
    compiler flag forwarded to both compilers.
    """
    compiler: list[str] = []
    rts: list[str] = []
    for flag in hc_opts:
        (rts if _RTS_HC_OPT_RE.match(flag) else compiler).append(flag)
    return compiler, rts


def language_flags(plan: dict, make_text: str) -> tuple[list[str], bool, bool]:
    """Extra GHC flags from Makefile/source inspection.

    ``-XCPP`` is passed when the Makefile names a preprocessor option or a
    source carries a real preprocessor directive without enabling CPP for
    itself; ``-XNPlusKPatterns`` when a source uses legacy ``(n+k)``
    patterns; ``*_HC_OPTS`` tokens (e.g. ``-H110m``) are passed through.
    Returns ``(flags, needs_nplusk, needs_xcpp)``.
    """
    sources = [plan["main"]] if plan["main"] else []
    sources += [path for path in plan["hs_files"] if path != plan["main"]]
    needs_nplusk, needs_xcpp = detect_source_flags(sources)
    if makefile_needs_cpp(make_text):
        needs_xcpp = True
    flags: list[str] = []
    if needs_xcpp:
        flags.append("-XCPP")
    if needs_nplusk:
        flags.append("-XNPlusKPatterns")
    return flags, needs_nplusk, needs_xcpp


#: ``ghc --print-libdir`` results per compiler path: one cheap probe per
#: campaign, not one per benchmark.
_LIBDIR_CACHE: dict[str, str] = {}

#: Compiler paths already warned about for the settings-baked ``unlit``
#: gap: the fail-open diagnostic fires once per ``ghc``, not once per
#: benchmark.
_WARNED_UNLIT_GAP: set[str] = set()


def _nofib_executable(path: str | Path | None) -> bool:
    """True when ``path`` names an existing executable file."""
    return (
        bool(path)
        and Path(path).is_file()
        and os.access(str(path), os.X_OK)
    )


def _nofib_sibling(ghc: str, name: str) -> str:
    """Tool ``name`` sitting beside ``ghc`` (``""`` when absent).

    A relocatable bindist ships its companion tools next to the compiler
    driver, so the sibling is always the right same-toolchain ``unlit``
    when present.
    """
    cand = Path(ghc).parent / name
    if _nofib_executable(cand):
        return str(cand)
    return ""


def _nofib_settings_unlit_path(libdir: str) -> str:
    """Settings-baked ``unlit`` path GHC itself will exec (or ``""``).

    Pinned GHC 9.14 reads ``("unlit command", "$topdir/../bin/unlit")``
    from its installed ``settings`` file, expanded against the libdir.
    """
    if not libdir:
        return ""
    return os.path.normpath(os.path.join(libdir, "..", "bin", "unlit"))


def native_libdir(ghc: str) -> str:
    """``ghc --print-libdir`` output (``""`` when the probe fails).

    Results are cached per compiler path: the campaign compiles dozens
    of benchmarks with one compiler. A failed probe fails open (``""``
    means no baked path, no gap, no flag).
    """
    if ghc in _LIBDIR_CACHE:
        return _LIBDIR_CACHE[ghc]
    try:
        proc = subprocess.run(
            [ghc, "--print-libdir"],
            capture_output=True,
            text=True,
            timeout=120,
            check=False,
        )
    except (OSError, subprocess.SubprocessError):
        _LIBDIR_CACHE[ghc] = ""
        return ""
    libdir = (proc.stdout or "").strip() if proc.returncode == 0 else ""
    _LIBDIR_CACHE[ghc] = libdir
    return libdir


def resolve_unlit_companion(ghc: str) -> str:
    """Same-toolchain-or-PATH ``unlit`` for ``ghc`` (``""`` when absent).

    Precedence mirrors ``run_upstream_runtests.resolve_tool`` (exact
    ``339946b25`` ``-pgmL`` companion fix): the sibling beside ``ghc``
    wins, then that module's own ``resolve_tool`` chain (oracle host
    bindir, stage2, ``PATH``) when importable, else the sibling plus a
    direct ``PATH`` probe here (which covers the companion Nix ``ghc``
    ``unlit`` inside ``nix develop``). Never raises: ``""`` fails open
    downstream with a loud warning.
    """
    sibling = _nofib_sibling(ghc, "unlit")
    if sibling:
        return sibling
    try:
        from run_upstream_runtests import (  # noqa: E402
            resolve_tool as _resolve_tool,
        )
    except ImportError:
        _resolve_tool = None  # type: ignore[assignment]
    if _resolve_tool is not None:
        try:
            resolved = _resolve_tool("unlit", ghc, "", None) or ""
        except Exception:  # noqa: BLE001
            resolved = ""
        if resolved:
            return resolved
    return shutil.which("unlit") or ""


def unlit_pgm_flag_for_ghc(
    ghc: str,
    libdir: str | None = None,
    resolved_unlit: str | None = None,
) -> str:
    """``-pgmL`` override closing the settings-baked ``unlit`` gap (or ``""``).

    Returns the attached-form flag (``-pgmL<path>``) when GHC's
    settings-baked ``../bin/unlit`` is missing AND a companion ``unlit``
    was resolved (sibling, oracle host bindir, stage2, or ``PATH``) AND
    the path carries no whitespace (it travels as one argv word, but a
    spaced path still warns loudly rather than emitting a flag that
    splits mid-path downstream). ``""`` otherwise: no gap (nothing to
    do), no companion (fail open: :func:`native_unlit_flags` already
    reports it), or an untransportable path. Mirrors
    ``run_upstream_runtests.unlit_pgm_flag`` (``339946b25``); when that
    module is importable its implementation is authoritative.
    """
    if libdir is None:
        libdir = native_libdir(ghc)
    if resolved_unlit is None:
        resolved_unlit = resolve_unlit_companion(ghc)
    try:
        from run_upstream_runtests import (  # noqa: E402
            unlit_pgm_flag as _rts_unlit_pgm_flag,
        )
    except ImportError:
        _rts_unlit_pgm_flag = None  # type: ignore[assignment]
    if _rts_unlit_pgm_flag is not None:
        try:
            return _rts_unlit_pgm_flag(libdir, resolved_unlit)
        except Exception:  # noqa: BLE001
            pass
    if not libdir or not resolved_unlit:
        return ""
    if _nofib_executable(_nofib_settings_unlit_path(libdir)):
        return ""
    if any(ch.isspace() for ch in resolved_unlit):
        print(
            "run_nofib: warning: not overriding -pgmL with "
            f"whitespace-carrying unlit path {resolved_unlit!r} "
            f"(the baked {_nofib_settings_unlit_path(libdir)} stays "
            "missing: .lhs benchmarks will fail)",
            file=sys.stderr,
        )
        return ""
    return "-pgmL" + resolved_unlit


def native_unlit_flags(ghc: str, plan: dict) -> list[str]:
    """``-pgmL`` override for native compiles staging ``.lhs`` sources.

    Returns ``["-pgmL<unlit>"]`` when any staged source (``main`` or
    ``hs_files``) is literate Haskell and the settings-baked ``unlit``
    is missing but a companion resolved; ``[]`` otherwise (pure ``.hs``
    benchmarks never gain a flag, and a missing companion fails open
    with one loud ``stderr`` warning per compiler path -- the compile
    still runs and fails loudly in the driver, never skipped, never
    normalized away).
    """
    sources: list[Path] = []
    if plan.get("main") is not None:
        sources.append(plan["main"])
    sources.extend(
        path for path in plan.get("hs_files", []) if path != plan.get("main")
    )
    if not any(Path(path).suffix == ".lhs" for path in sources):
        return []
    libdir = native_libdir(ghc)
    baked = _nofib_settings_unlit_path(libdir)
    if not baked or _nofib_executable(baked):
        return []
    resolved = resolve_unlit_companion(ghc)
    flag = unlit_pgm_flag_for_ghc(ghc, libdir=libdir, resolved_unlit=resolved)
    if flag:
        print(f"run_nofib: closing settings-baked unlit gap with {flag}")
        return [flag]
    if ghc not in _WARNED_UNLIT_GAP:
        _WARNED_UNLIT_GAP.add(ghc)
        print(
            f"run_nofib: warning: compiler {ghc} has no settings-baked "
            f"unlit at {baked} and no unlit was resolved beside it or "
            "on PATH: .lhs benchmarks compiled by this compiler will "
            "fail (ship ../bin/unlit with the compiler or provide a "
            "companion unlit on PATH)",
            file=sys.stderr,
        )
    return []


def compile_native(
    ghc: str,
    plan: dict,
    extra_flags: list[str],
    hc_opts: list[str],
    out_bin: Path,
    obj_dir: Path,
    timeout: float,
) -> dict:
    """Compile with native GHC ``-O1``; time the invocation (integer ns)."""
    if plan["main"] is None:
        return {"status": "missing-prerequisite", "note": "no Haskell sources staged"}
    try:
        argv = build_command(
            "native-ghc",
            tool=ghc,
            source=plan["main"],
            output=out_bin,
            opt="O1",
            include_dirs=plan["roots"],
        )
    except (CompileRefused, CompileFailed) as exc:
        return {"status": "missing-prerequisite", "note": str(exc)}
    argv += native_unlit_flags(ghc, plan)
    module = main_module_of(plan["main"])
    argv += [f"-main-is", f"{module}.main", *extra_flags, *hc_opts]
    for c_src in plan["c_files"]:
        argv.append(str(c_src))
    start_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
    try:
        proc = run_tracked(
            argv, cwd=plan["main"].parent, env=child_env(), timeout=timeout
        )
        wall_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC) - start_ns
    except subprocess.TimeoutExpired as exc:
        return {"status": "compile-timeout",
                "note": f"native GHC timed out after {timeout}s"}
    if proc.returncode != 0 or not out_bin.is_file():
        tail = proc.stderr.decode("utf-8", "replace")[-2000:]
        return {"status": "compile-failed", "wall_ns": wall_ns, "note": tail}
    return {"status": "ok", "wall_ns": wall_ns}


def _frontend_candidates() -> list[Path]:
    candidates = []
    info_roots = [BUILD_ROOT, SOURCE_REPO / ".build"]
    seen: set[Path] = set()
    for root in info_roots:
        for rel in (
            "boot-archive/frontend/bin/ghc-jvm-frontend",
            "frontend/bin/ghc-jvm-frontend",
        ):
            path = root / rel
            if path not in seen:
                seen.add(path)
                candidates.append(path)
    return candidates


def resolve_frontend(driver: FullBackendDriver) -> str:
    """Frontend binary: the warm driver's own path, else the built tree."""
    if driver.info:
        frontend = driver.info.get("frontend")
        if frontend and Path(frontend).is_file():
            return str(frontend)
    for candidate in _frontend_candidates():
        if candidate.is_file():
            return str(candidate)
    raise CompileRefused(
        "ghc-jvm-frontend not found (driver reported none and no "
        ".build frontend binary exists)"
    )


def _is_driver_dead_note(note: str) -> bool:
    """True when a batch-driver failure means the driver process is gone.

    Only the no-response shapes qualify (broken stdin pipe, closed stdout,
    EOF, desynchronized stream): a well-formed error *response* (link
    refusal, prune gap) proves the driver is alive and must never trigger
    a restart.
    """
    markers = (
        "batch driver write failed",
        "batch driver read failed",
        "batch driver exited",
        "batch driver bad response",
        "batch driver id mismatch",
    )
    return any(marker in note for marker in markers)


def _start_fresh_driver(
    java: str, compiler_java_opts: Sequence[str] = (),
    timeout: float = 300.0,
) -> FullBackendDriver:
    """Start a new warm batch driver (raises on refusal or startup failure).

    ``compiler_java_opts`` is the campaign's
    :func:`extract_compiler_java_opts` subset: it rides the batch driver
    JVM so a treatment arm compiles under the claimed gate. ``timeout``
    bounds the READY-line wait (campaign ``--driver-timeout``).
    """
    driver = FullBackendDriver(
        java=java, compiler_java_opts=list(compiler_java_opts)
    )
    with _sanitized_process_env():
        driver.start(timeout=timeout)
    return driver


def _driver_compile(
    holder: dict | None,
    instance: FullBackendDriver | None,
    test_id: str,
    emitted: list[Path],
    raw_jar: Path,
) -> tuple[dict | None, str | None, bool]:
    """``driver.compile`` with one fresh-driver retry on driver-death shapes.

    ``holder`` (``{"java", "driver", "restarts", "max_restarts"}``) makes the
    campaign resilient to a transient warm-driver death: on a no-response
    failure a fresh driver is started once and the request retried. Restarts
    are capped per campaign so a deterministically fatal input fails fast
    instead of burning a JVM start per benchmark. Both the initial compile
    and the retried compile (which may restart the driver internally) run
    under :py:func:`_sanitized_process_env` so secrets never reach the
    warm driver. Returns ``(response, note, restarted)``; ``response`` is
    None on failure.
    """
    if instance is None:
        if holder is not None:
            note = holder.get("driver_note") or "full-backend driver unavailable"
            return None, note, False
        return None, "full-backend driver unavailable", False
    try:
        with _sanitized_process_env():
            return instance.compile(test_id, emitted, raw_jar), None, False
    except subprocess.TimeoutExpired:
        note = "batch driver compile timed out"
    except (CompileRefused, CompileFailed) as exc:
        note = str(exc)
    except Exception as exc:  # noqa: BLE001
        note = f"full-backend batch compile failed: {exc}"
    if holder is None or not _is_driver_dead_note(note):
        return None, note, False
    if holder.get("restarts", 0) >= holder.get("max_restarts", 0):
        return None, note, False
    holder["restarts"] = holder.get("restarts", 0) + 1
    try:
        old, holder["driver"] = holder.get("driver"), None
        if old is not None:
            try:
                old.stop()
            except Exception:  # noqa: BLE001
                pass
        fresh = _start_fresh_driver(
            holder["java"],
            compiler_java_opts=list(holder.get("compiler_java_opts", ())),
            timeout=float(holder.get("driver_timeout", 300.0)),
        )
        holder["driver"] = fresh
    except Exception as exc:  # noqa: BLE001
        holder["driver_note"] = f"driver restart failed: {exc}"
        return None, f"{note}; driver restart failed: {exc}", True
    try:
        with _sanitized_process_env():
            return fresh.compile(test_id, emitted, raw_jar), None, True
    except subprocess.TimeoutExpired:
        retry_note = "batch driver compile timed out"
    except (CompileRefused, CompileFailed) as exc:
        retry_note = str(exc)
    except Exception as exc:  # noqa: BLE001
        retry_note = f"full-backend batch compile failed: {exc}"
    if _is_driver_dead_note(retry_note):
        try:
            fresh.stop()
        except Exception:  # noqa: BLE001
            pass
        holder["driver"] = None
        holder["driver_note"] = retry_note
    return None, f"{note}; retried on fresh driver: {retry_note}", True


#: Out-of-tree boot-package support exports for benchmarks whose imports are
#: absent from the pre-exported closure (neither ``boot-archive/docs`` nor
#: ``testsuite-closure`` ships them): the ``transformers`` closure holds
#: only ``Signatures``/``Class``/``Reader`` (``real/eff/VSM`` needs
#: ``State.Strict``), and ``pretty`` rides here only as a fallback for
#: trees whose ``testsuite-closure`` predates the ``pretty-1.1.3.6``
#: specs in ``scripts/build_testsuite_closure.py`` (current closures ship
#: all six ``pretty`` modules as one whole-unit batch, so
#: ``spectral/last-piece`` needs no support export there).
#:
#: Non-boot ``SRC_DEPS`` are deliberately NOT covered here: they ride
#: ``_NOFIB_SRC_DEPS`` instead — pinned vendored Hackage sources staged
#: with ``-i`` on both compilers, so both sides resolve the identical
#: sources with identical CLI args (``real/smallpt`` via ``unboxed-ref``
#: + ``primitive``; ``spectral/secretary`` via ``random-1.1``, whose
#: pre-1.2 ``StdGen`` stream matches the upstream golden;
#: ``real/ben-raytrace`` via ``random-1.3.1`` + ``splitmix`` +
#: ``parallel`` + ``primitive``). When the pinned tarballs are absent the
#: staging fails closed with the original missing-module block, exactly
#: as upstream nofib behaves without the packages installed
#: (``mk/ghc-opts.mk`` passes ``-package`` for ``SRC_DEPS``).
#:
#: Keys are ``"<category>/<name>"`` with a bare-name fallback. Each entry
#: lists ``(unit_id, store_glob, src_subdir, modules, extra_flags)``; sources
#: resolve under the pinned ``/nix/store/*-<unit>-src`` trees (the same
#: out-of-tree roots the closure builder uses), one frontend batch per unit
#: with ``-this-unit-id`` so same-unit interface hashes stay self-consistent.
#: Request documents that collide with a frozen-program module are refused
#: by the driver (``Main`` D-121 ``module <M> given twice`` — there is no
#: shadowing of frozen modules), so :py:func:`export_support_jstg` skips
#: every support module the frozen program already provides instead of
#: re-exporting it. Units already present in the frozen program must NOT
#: be re-exported with a different interface: ``bytestring``
#: (``shootout/fasta`` needs an ``-O2``-only specialization) stays a
#: closure-producer fix and is deliberately absent here.
_T = TypeVar("_T")


def _bench_entry(mapping: dict[str, _T], bench_id: str, default: _T) -> _T:
    """Per-benchmark map lookup with a real bare-name fallback.

    The full ``"<category>/<name>"`` id wins, then a bare-name key, then
    the unique key sharing the same basename (``hartel``-style group
    children arrive as ``"<category>/<group>/<name>"`` while maps key the
    shorter form). An ambiguous basename fails closed to ``default``
    instead of guessing. No benchmark names live here: the rule is
    uniform over every per-benchmark map.
    """
    if bench_id in mapping:
        return mapping[bench_id]
    short = bench_id.split("/")[-1]
    if short in mapping:
        return mapping[short]
    hits = [key for key in mapping if key.split("/")[-1] == short]
    if len(hits) == 1:
        return mapping[hits[0]]
    return default


_SUPPORT_EXPORTS: dict[str, list[tuple[str, str, str, list[str], list[str]]]] = {
    "spectral/last-piece": [
        ("pretty-1.1.3.6", "*-pretty-1.1.3.6-src", "src",
         ["Text.PrettyPrint",
          "Text.PrettyPrint.HughesPJ",
          "Text.PrettyPrint.HughesPJClass",
          "Text.PrettyPrint.Annotated",
          "Text.PrettyPrint.Annotated.HughesPJ",
          "Text.PrettyPrint.Annotated.HughesPJClass"],
         ["-XCPP"]),
    ],
    "real/eff/VSM": [
        ("transformers-0.6.1.2", "*-transformers-0.6.1.2-src", "",
         ["Control.Monad.Trans.State.Strict"],
         []),
    ],
}


def _support_source_root(store_glob: str) -> Path | None:
    """First existing ``/nix/store/<glob>`` directory, or None."""
    try:
        hits = sorted(glob.glob("/nix/store/" + store_glob))
    except OSError:
        return None
    for hit in hits:
        if Path(hit).is_dir():
            return Path(hit)
    return None


#: Campaign-frozen provided-module sets, keyed by build-root string.
#: ``ensure_testsuite_closure`` completes before the warm driver starts and
#: neither ``boot-archive/docs`` nor ``testsuite-closure`` changes
#: mid-campaign, so one scan per build root per process is sound (and keeps
#: per-benchmark support exports O(1) instead of re-parsing ~500 documents
#: for every benchmark; see Note [B3 Python Tooling Perf]).
_FROZEN_MODULE_CACHE: dict[str, frozenset[str]] = {}


def frozen_program_modules(
    build_root: Path | None = None,
) -> frozenset[str]:
    """Module names the warm batch driver's frozen program already provides.

    Unions the declared modules of ``<build>/boot-archive/docs`` and
    ``<build>/testsuite-closure`` — the two trees the driver loads into its
    frozen program before admitting request documents (``Main`` D-121
    refuses any request module already present as ``module <M> given
    twice``). Names parse exactly like the closure builder's
    ``_doc_module_name`` (the driver's own module key). Unreadable or
    malformed documents are ignored: they neither crash the scan nor veto
    an export, and a genuinely duplicated export still fails closed at the
    driver with the exact module name.
    """
    root = Path(build_root) if build_root is not None else BUILD_ROOT
    key = str(root)
    cached = _FROZEN_MODULE_CACHE.get(key)
    if cached is not None:
        return cached
    provided: set[str] = set()
    for tree in ("boot-archive/docs", "testsuite-closure"):
        directory = root / tree
        try:
            names = sorted(
                p.name for p in directory.iterdir()
                if p.name.endswith(".jstg.json")
            )
        except OSError:
            continue
        for name in names:
            try:
                doc = json.loads(
                    (directory / name).read_text(encoding="utf-8"))
            except (OSError, ValueError):
                continue
            module = _doc_module_name(doc)
            if isinstance(module, str) and module:
                provided.add(module)
    frozen = frozenset(provided)
    _FROZEN_MODULE_CACHE[key] = frozen
    return frozen


def export_support_jstg(
    bench_id: str,
    frontend: str,
    support_dir: Path,
    obj_dir: Path,
    timeout: float,
    build_root: Path | None = None,
) -> tuple[list[Path], list[str], str | None]:
    """Export missing-unit support modules for ``bench_id``.

    Runs one ``ghc-jvm-frontend`` batch per support unit (mirroring the
    closure builder's out-of-tree recipe: ``-O1``, ``-XHaskell2010``,
    ``-this-unit-id``) into ``support_dir``. Modules the frozen program
    (``boot-archive/docs`` plus ``testsuite-closure``) already provides are
    skipped — re-exporting one trips the driver's D-121 ``given twice``
    admission refusal (P0: ``spectral/last-piece`` vs the closure's
    ``pretty-1.1.3.6`` batch). Returns ``(docs, names, note)`` with the
    emitted ``*.jstg.json`` paths, ``"<unit> <module>"`` names for the
    record, and a note when nothing (or not everything) was exported
    (unknown benchmark, frozen-provided skip, a missing source tree, or a
    failed export — the caller then compiles without (some) support docs
    and the driver refusal names the gap exactly).
    """
    entries = _bench_entry(_SUPPORT_EXPORTS, bench_id, [])
    if not entries:
        return [], [], None
    provided = frozen_program_modules(build_root)
    support_dir.mkdir(parents=True, exist_ok=True)
    obj_dir.mkdir(parents=True, exist_ok=True)
    docs: list[Path] = []
    names: list[str] = []
    notes: list[str] = []
    for unit_id, store_glob, src_subdir, modules, extra_flags in entries:
        needed = [m for m in modules if m not in provided]
        dropped = [m for m in modules if m in provided]
        if dropped:
            notes.append(
                f"support {unit_id} already in frozen program: "
                f"skipped {', '.join(dropped)}")
        if not needed:
            continue
        root = _support_source_root(store_glob)
        if root is None:
            notes.append(f"support source missing: {store_glob}")
            continue
        mod_dir = root / src_subdir if src_subdir else root
        targets = [
            str(mod_dir / (module.replace(".", "/") + ".hs"))
            for module in needed
        ]
        missing = [t for t in targets if not Path(t).is_file()]
        if missing:
            notes.append(f"support module missing under {root}: {missing[0]}")
            continue
        inc_dirs = [
            str(candidate)
            for candidate in (root / "include", mod_dir / "include")
            if candidate.is_dir()
        ]
        argv = [
            frontend, "--jstg-out", str(support_dir),
            "-O1", "-no-link", "-this-unit-id", unit_id,
            "-XHaskell2010",
            *extra_flags,
            f"-i{mod_dir}",
            *[f"-I{inc}" for inc in inc_dirs],
            "-outputdir", str(obj_dir),
            *targets,
        ]
        try:
            proc = run_tracked(
                argv, cwd=mod_dir, env=child_env(), timeout=timeout)
        except subprocess.TimeoutExpired:
            notes.append(f"support export timed out: {unit_id}")
            continue
        if proc.returncode != 0:
            tail = proc.stderr.decode("utf-8", "replace")[-500:]
            notes.append(f"support export failed: {unit_id}: {tail}")
            continue
        for module in needed:
            doc = support_dir / f"{module}.jstg.json"
            if doc.is_file():
                docs.append(doc)
                names.append(f"{unit_id} {module}")
            else:
                notes.append(f"support export produced no JSTG: {module}")
    note = "; ".join(notes) if notes else None
    return docs, names, note


#: Vendored Hackage sources for nofib ``SRC_DEPS`` (pinned, offline).
#: Benchmarks importing units outside the boot set (``System.Random``,
#: ``Data.STRef.Unboxed``, ``System.Random.Stateful``, ...) cannot use
#: an installed package DB: the campaign never mutates the global GHC
#: environment, and the tree-local ``mk/ghc-opts.mk`` ``-package`` flags
#: name units the bare toolchain does not ship. Instead the exact same
#: ``.hs`` sources are staged with ``-i`` on **both** sides (native
#: ``--make`` chases imports through ``plan["roots"]``; the frontend
#: takes the same ``-i`` roots), satisfying INV-TEST-004 (identical
#: sources, identical CLI args, byte-identical stdout) with no stubs,
#: no reimplementation, and no benchmark-specific codegen.
#:
#: ``random-1.1`` (not 1.2+) is staged for ``spectral/secretary`` because
#: its golden (``secretary.stdout``) records the pre-1.2 ``StdGen``
#: stream: the 1.2 rewrite prints a different stream, so only 1.1
#: reproduces the golden on both sides. ``ben-raytrace`` needs the 1.3
#: line: its ``SamplerMonad/Naive.hs`` implements ``uniformByteArrayM``,
#: a ``StatefulGen`` method that ``random-1.2.1.3`` does not declare, so
#: the 1.2 pin can never satisfy either the 9.14.1 or the current nofib
#: tree. ``random-1.3.1`` (with its ``splitmix`` dependency),
#: ``parallel``, and ``primitive`` complete the stack; ``smallpt`` needs
#: ``unboxed-ref`` (which itself needs ``primitive``).
#: Each tarball is a pinned ``fetchurl`` entry in
#: ``nix/hackage-tarballs.nix`` (same offline mechanism as the closure
#: builder's boot tarballs), landed in ``_NOFIB_HACKAGE_TARBALLS``.
#: The pinned store path below is the derivation output for the current
#: ``nix/hackage-tarballs.nix`` (same hash on every host once built);
#: an explicit ``HACKAGE_TARBALL_DIR``/``NOFIB_HACKAGE_TARBALLS_DIR``
#: override or any realized ``*-ghc-hackage-offline-tarballs`` closure
#: holding the required tarball is accepted first, so a host that has
#: not (re)built the pinned derivation yet still resolves instead of
#: failing closed on a machine-local path.
def _resolve_hackage_tarball_dir(pinned: Path, sentinel: str) -> Path:
    """Resolve the offline tarball directory without hardcoding one host."""
    for var in ("HACKAGE_TARBALL_DIR", "NOFIB_HACKAGE_TARBALLS_DIR"):
        override = os.environ.get(var, "")
        if override and Path(override).is_dir():
            return Path(override)
    try:
        if (pinned / sentinel).is_file():
            return pinned
    except OSError:
        pass
    try:
        fallbacks = sorted(Path("/nix/store").glob(
            "*-ghc-hackage-offline-tarballs"))
    except OSError:
        fallbacks = []
    for candidate in fallbacks:
        try:
            if (candidate / sentinel).is_file():
                return candidate
        except OSError:
            continue
    return pinned


_NOFIB_HACKAGE_TARBALLS = _resolve_hackage_tarball_dir(
    Path("/nix/store/68i012dd53n7gl9i90fcwvx9hhj7pd3c-ghc-hackage-offline-tarballs"),
    "random-1.3.1.tar.gz")

#: Per vendored dependency: tarball name, Haskell source subdir inside
#: the extracted tree (``""`` for the package root), companion C
#: sources (precompiled to ``.o`` at staging with ``ghc -c``, which
#: knows its own ``HsFFI.h`` include path), and the package units it
#: provides (whose ``-package`` flags are stripped when staged, since
#: source staging replaces package resolution).
_NOFIB_DEP_SOURCES: dict[str, dict] = {
    "random-1.1": {
        "tarball": "random-1.1.tar.gz",
        "hs_subdir": "",
        "c_sources": [],
        "units": ["random"],
    },
    "random-1.3.1": {
        "tarball": "random-1.3.1.tar.gz",
        "hs_subdir": "src",
        "c_sources": [],
        "units": ["random"],
    },
    "splitmix-0.1.3.2": {
        "tarball": "splitmix-0.1.3.2.tar.gz",
        "hs_subdir": "src",
        "c_sources": [],
        "units": ["splitmix"],
    },
    "parallel-3.2.2.0": {
        "tarball": "parallel-3.2.2.0.tar.gz",
        "hs_subdir": "",
        "c_sources": [],
        "units": ["parallel"],
    },
    "primitive-0.9.1.0": {
        "tarball": "primitive-0.9.1.0.tar.gz",
        "hs_subdir": "",
        "c_sources": ["cbits/primitive-memops.c"],
        "units": ["primitive"],
    },
    "unboxed-ref-0.4.0.0": {
        "tarball": "unboxed-ref-0.4.0.0.tar.gz",
        "hs_subdir": "",
        "c_sources": [],
        "units": ["unboxed-ref"],
    },
}

#: Benchmarks needing vendored dependencies (``"<category>/<name>"``
#: with a bare-name fallback, mirroring :py:data:`_SUPPORT_EXPORTS`).
#: Only the listed benchmarks stage these sources; every other
#: benchmark compiles exactly as before (no new ``-i`` roots, no flag
#: changes), so the change is additive, never benchmark-recognizing
#: in codegen or measurement.
_NOFIB_SRC_DEPS: dict[str, list[str]] = {
    "spectral/secretary": ["random-1.1"],
    "real/smallpt": ["unboxed-ref-0.4.0.0", "primitive-0.9.1.0"],
    "real/ben-raytrace": [
        "random-1.3.1",
        "splitmix-0.1.3.2",
        "parallel-3.2.2.0",
        "primitive-0.9.1.0",
    ],
}


def nofib_deps_for(bench_id: str) -> list[str]:
    """Vendored dependency names for ``bench_id`` (bare-name fallback)."""
    return list(_bench_entry(_NOFIB_SRC_DEPS, bench_id, []))


def _extract_dep_tarball(dep: str, dest: Path) -> Path | None:
    """Extract one vendored tarball under ``dest``; return the tree root.

    Returns None when the pinned tarballs directory or the tarball is
    absent (fail closed: the caller records the gap and compiles without
    staging, preserving the original missing-module verdict).
    """
    meta = _NOFIB_DEP_SOURCES.get(dep)
    if meta is None:
        return None
    archive = _NOFIB_HACKAGE_TARBALLS / meta["tarball"]
    if not archive.is_file():
        return None
    dest.mkdir(parents=True, exist_ok=True)
    try:
        with tarfile.open(archive, "r:gz") as tar:
            # Allowlist (no filter= so this also runs on Python < 3.12):
            # regular files only, no absolute paths, no ``..`` component
            # anywhere (``a/../../evil`` must not pass a prefix check).
            # Directories are structural; anything else unsafe (symlink,
            # hardlink, device, fifo, or an unsafe file name) refuses the
            # whole archive — fail closed instead of partially extracting
            # an untrusted tree.
            def _safe(name: str) -> bool:
                if name.startswith(("/", "\\")):
                    return False
                return all(part not in ("", ".", "..")
                           for part in name.replace("\\", "/").split("/"))
            all_members = tar.getmembers()
            members = [m for m in all_members
                       if m.isfile() and _safe(m.name)]
            if any(not (m.isdir() or (m.isfile() and _safe(m.name)))
                   for m in all_members):
                return None
            top = {m.name.split("/", 1)[0] for m in members if "/" in m.name}
            if len(top) != 1:
                return None
            tar.extractall(dest, members=members)
            return dest / next(iter(top))
    except (OSError, tarfile.TarError):
        return None


def _compile_dep_c(ghc: str, c_file: Path, out_o: Path,
                   timeout: float) -> bool:
    """Precompile one vendored C source with GHC (knows its own includes).

    Raw ``cc`` cannot find the toolchain's ``HsFFI.h`` (the oracle GHC
    ships no top-level include dir), but ``ghc -c`` drives its own
    include path, so dep C files are object-compiled here: the ``.o``
    links everywhere it is needed (native GHC link, ``cc -dynamiclib``
    user dylib) while the frontend (``-no-link``, ``.hs`` targets only)
    never sees it.
    """
    try:
        proc = run_tracked(
            [ghc, "-c", "-O2", str(c_file), "-o", str(out_o)],
            cwd=c_file.parent, env=child_env(), timeout=timeout)
    except (subprocess.TimeoutExpired, OSError):
        return False
    return proc.returncode == 0 and out_o.is_file()


def stage_nofib_deps(bench_id: str, plan: dict, ghc: str,
                     timeout: float) -> dict:
    """Stage vendored Hackage sources for ``bench_id`` into ``plan``.

    Extracts :py:func:`nofib_deps_for` tarballs under
    ``plan["base"] / "dep-src"``, appends each source root to
    ``plan["roots"]`` (both compilers take ``-i`` roots, so the same
    sources feed native ``--make`` chasing and the frontend
    invocation), and precompiles companion C sources to ``.o`` (appended
    to ``plan["c_files"]`` for the native link and the user dylib).
    Returns ``{"roots", "objects", "units", "needs_xcpp", "note"}``;
    empty (all fields falsy) when the benchmark needs no deps or the
    tarballs are unavailable — the caller then compiles unchanged and
    the original missing-module verdict stands.
    """
    deps = nofib_deps_for(bench_id)
    staged: dict = {
        "roots": [], "objects": [], "units": [],
        "needs_xcpp": False, "note": None,
    }
    if not deps:
        return staged
    notes: list[str] = []
    dep_base = plan["base"] / "dep-src"
    for dep in deps:
        meta = _NOFIB_DEP_SOURCES.get(dep)
        if meta is None:
            notes.append(f"unknown nofib dep: {dep}")
            continue
        root = _extract_dep_tarball(dep, dep_base / dep)
        if root is None:
            notes.append(f"nofib dep source missing: {dep}")
            continue
        hs_root = root / meta["hs_subdir"] if meta["hs_subdir"] else root
        if not hs_root.is_dir():
            notes.append(f"nofib dep source dir missing: {dep}")
            continue
        staged["roots"].append(hs_root)
        staged["units"].extend(meta["units"])
        for c_rel in meta["c_sources"]:
            c_file = root / c_rel
            if not c_file.is_file():
                notes.append(f"nofib dep C source missing: {dep}:{c_rel}")
                continue
            out_o = dep_base / dep / (Path(c_rel).stem + ".o")
            if not _compile_dep_c(ghc, c_file, out_o, timeout):
                notes.append(f"nofib dep C compile failed: {dep}:{c_rel}")
                continue
            staged["objects"].append(out_o)
    if not staged["roots"]:
        if notes:
            staged["note"] = "; ".join(notes)
        return staged
    plan["roots"].extend(staged["roots"])
    plan["c_files"].extend(staged["objects"])
    try:
        for root in staged["roots"]:
            for hs_file in (*root.rglob("*.hs"), *root.rglob("*.lhs")):
                try:
                    text = hs_file.read_text(encoding="utf-8",
                                             errors="replace")
                except OSError:
                    continue
                # Per-line match like the benchmark-source scan above:
                # ``^`` anchors a line, not the whole file.
                if any(_CPP_DIRECTIVE_RE.match(line.lstrip())
                       for line in text.splitlines()):
                    staged["needs_xcpp"] = True
                    break
            if staged["needs_xcpp"]:
                break
    except OSError:
        pass
    if notes:
        staged["note"] = "; ".join(notes)
    return staged


def strip_dep_packages(hc_opts: list[str], units: list[str]) -> list[str]:
    """Drop ``-package <unit>`` pairs for source-staged ``units``.

    The tree-local ``mk/ghc-opts.mk`` ``-package`` flags document the
    upstream package dependency, but with the vendored sources on the
    ``-i`` path there is no installed package to name: keeping the flag
    fails compilation (``can't find package``) on both compilers.
    Only the staged units are stripped; every other flag passes through
    untouched.
    """
    if not units:
        return list(hc_opts)
    wanted = set(units)
    kept: list[str] = []
    idx = 0
    while idx < len(hc_opts):
        token = hc_opts[idx]
        unit: str | None = None
        if token == "-package" or token == "-package-id":
            if idx + 1 < len(hc_opts):
                unit = hc_opts[idx + 1]
        elif token.startswith("-package="):
            unit = token.split("=", 1)[1]
        elif token.startswith("-package-id="):
            unit = None  # package-ids are never staged; keep verbatim
        if unit is not None and token.startswith("-package") and unit in wanted:
            idx += 1 if "=" in token else 2
            continue
        kept.append(token)
        idx += 1
    return kept


#: Per-benchmark frontend optimization-level overrides (default ``-O1``).
#: The override touches just the JVM frontend invocation (the native side
#: stays at ``-O1``; same program, same oracle):
#:
#: No benchmark is overridden today: W5-1 fixed the ``bytestring`` ``-O2``
#: closure, so ``shootout/fasta`` compiles and runs cleanly at ``-O1``.
#:
#: Two overrides were measured and reverted because no frontend level
#: passes: ``spectral/dom-lt`` (``-O1`` prunes a reachable ``Main`` binding
#: at compile time, ``-O0`` links-fails on unexported
#: ``Data.IntMap.Internal.lookup``, ``-O2`` links-fails on pruned ``Main``
#: bindings) and ``shootout/fannkuch-redux`` (``-O1``/``-O2`` trip the RTS
#: ``copyAddrToAddr#`` bounds fault; ``-O0`` avoids the fault but still
#: exceeds a 600s run timeout). Keys are ``"<category>/<name>"`` with a
#: bare-name fallback.
_FRONTEND_OPT_OVERRIDES: dict[str, str] = {}


#: Campaign-uniform CLI override for the JVM frontend ``-O`` level
#: (``--frontend-opt``). Applies to every selected benchmark alike: it is a
#: measurement control, never a per-benchmark recognition. ``None`` keeps
#: the per-benchmark ``frontend_opt_for`` default (``-O1``); the native
#: side always stays at ``-O1`` (same program, same oracle).
_FRONTEND_OPT_CLI: str | None = None


def set_frontend_opt_override(level: str | None) -> None:
    """Arm the campaign-uniform frontend ``-O`` override (``None`` clears)."""
    global _FRONTEND_OPT_CLI
    if level is None:
        _FRONTEND_OPT_CLI = None
        return
    normalized = level.strip().lstrip("-").upper()
    if normalized not in ("O0", "O1", "O2"):
        raise ValueError(f"bad frontend opt level {level!r} (expected O0/O1/O2)")
    _FRONTEND_OPT_CLI = f"-{normalized}"


def frontend_opt_for(bench_id: str) -> str:
    """Frontend ``-O`` level for ``bench_id`` (default ``-O1``)."""
    if _FRONTEND_OPT_CLI is not None:
        return _FRONTEND_OPT_CLI
    return _bench_entry(_FRONTEND_OPT_OVERRIDES, bench_id, "-O1")


#: W25 selective GHC frontend co-tuning passes, appended after the
#: frontend opt level on the real ``ghc-jvm-frontend`` invocation.
#: Mirrors ``benchmarks/harness/compile_adapters.FRONTEND_COTUNE_FLAGS``.
FRONTEND_COTUNE_FLAGS = (
    "-fdicts-strict",
    "-fspec-constr",
    "-flate-dmd-anal",
    "-funbox-small-strict-fields",
)

#: Env override mirror of the CLI-level ``--frontend-cotune`` /
#: ``--no-frontend-cotune`` switches: ``=1`` enables, ``=0`` disables.
FRONTEND_COTUNE_ENV = "GHC_JVM_FRONTEND_COTUNE"


def frontend_cotune_enabled(explicit: bool | None = None, opt: str = "O1") -> bool:
    """Whether selective frontend co-tuning applies.

    An explicit argument wins; otherwise ``GHC_JVM_FRONTEND_COTUNE=1``
    enables and ``GHC_JVM_FRONTEND_COTUNE=0`` disables. Default
    (neither) is level-gated: on at ``-O1``/``-O2``, never at ``-O0``.
    ``opt`` may carry the leading dash (``frontend_opt_for`` returns
    ``-O1``-style levels); strip it before the level comparison.
    """
    if explicit is not None:
        return bool(explicit)
    env = os.environ.get(FRONTEND_COTUNE_ENV)
    if env == "1":
        return True
    if env == "0":
        return False
    return opt.lstrip("-") in ("O1", "O2")


#: Campaign-uniform unified-compiler switch (``--use-exe-ghc`` /
#: ``GHC_JVM_USE_EXE_GHC=1``): JVM programs compile via ``exe:ghc``
#: (``stage1/ghc --target=jvm``) in-process instead of the warm Java
#: batch driver, with zero ``jvm/compiler`` subprocesses. Goal 0037
#: production default: an unrequested JVM campaign compiles through
#: ``exe:ghc``; the legacy warm batch driver runs only when explicitly
#: requested (``--legacy-java-compiler`` / ``--backend-driver
#: java-compiler`` / ``GHC_JVM_BACKEND_DRIVER=java-compiler`` /
#: ``GHC_JVM_USE_EXE_GHC=0``). ``run_campaign`` always resolves this to
#: an explicit bool via :func:`resolve_use_exe_ghc`; the ``None``
#: initial value means no campaign has resolved it yet, so a direct
#: :func:`compile_jvm` call resolves the env/default precedence itself
#: via :func:`resolve_use_exe_ghc` (production ``exe:ghc`` default, no
#: silent legacy fallback).
_USE_EXE_GHC: bool | None = None

BACKEND_DRIVER_ENV = "GHC_JVM_BACKEND_DRIVER"
#: ``scripts/pixel.sh`` and the suite-37 closure builders name the
#: unified binary ``GHC_JVM_EXE``; ``compile_adapters`` reads
#: ``GHC_JVM_EXE_GHC``. Bridging the pixel spelling into the adapter
#: spelling keeps one resolution story across both entrypoints.
EXE_GHC_PIXEL_ENV = "GHC_JVM_EXE"


def bridge_exe_ghc_env(environ=None) -> None:
    """Mirror ``GHC_JVM_EXE`` (pixel spelling) into ``GHC_JVM_EXE_GHC``.

    An already-set ``GHC_JVM_EXE_GHC`` always wins (explicit adapter
    pin is authoritative); the pixel variable only fills the gap.
    """
    env = os.environ if environ is None else environ
    if not env.get("GHC_JVM_EXE_GHC") and env.get(EXE_GHC_PIXEL_ENV):
        env["GHC_JVM_EXE_GHC"] = env[EXE_GHC_PIXEL_ENV]


def resolve_use_exe_ghc(args) -> bool:
    """Resolve the JVM compile route for one campaign, fail-closed.

    Precedence: ``--backend-driver`` > ``--legacy-java-compiler`` /
    ``--no-use-exe-ghc`` > ``--use-exe-ghc`` > ``GHC_JVM_BACKEND_DRIVER``
    > ``GHC_JVM_USE_EXE_GHC`` (``1``/``0``) > production default
    (``exe:ghc``). Conflicting explicit requests and malformed env
    values raise ``ValueError`` instead of silently picking a lane.
    """
    backend_driver = getattr(args, "backend_driver", None)
    legacy = bool(getattr(args, "legacy_java_compiler", False))
    use_exe = bool(getattr(args, "use_exe_ghc", False))
    if backend_driver is not None:
        if backend_driver == "exe-ghc":
            chosen = True
        elif backend_driver == "java-compiler":
            chosen = False
        else:
            raise ValueError(
                f"unknown --backend-driver {backend_driver!r} "
                "(want exe-ghc|java-compiler)")
        if (chosen and legacy) or (not chosen and use_exe):
            raise ValueError(
                "--backend-driver conflicts with "
                "--legacy-java-compiler/--use-exe-ghc")
        return chosen
    if legacy and use_exe:
        raise ValueError(
            "--use-exe-ghc conflicts with --legacy-java-compiler")
    if legacy:
        return False
    if use_exe:
        return True
    env_driver = os.environ.get(BACKEND_DRIVER_ENV, "").strip()
    if env_driver:
        if env_driver == "exe-ghc":
            return True
        if env_driver == "java-compiler":
            return False
        raise ValueError(
            f"{BACKEND_DRIVER_ENV}={env_driver!r} is not recognised "
            "(want exe-ghc|java-compiler)")
    env_use = os.environ.get("GHC_JVM_USE_EXE_GHC", "").strip()
    if env_use == "1":
        return True
    if env_use == "0":
        return False
    if env_use:
        raise ValueError(
            f"GHC_JVM_USE_EXE_GHC={env_use!r} must be '1' or '0'")
    return True


def _compile_jvm_use_exe_ghc() -> bool:
    """Lane for one direct :func:`compile_jvm` call, fail-closed.

    A campaign-resolved ``_USE_EXE_GHC`` (explicit bool) wins as-is.
    While it is still ``None`` (no campaign ran), resolve env plus the
    production default exactly like a campaign with no CLI flags:
    ``GHC_JVM_BACKEND_DRIVER`` > ``GHC_JVM_USE_EXE_GHC`` > ``exe:ghc``.
    Malformed env raises ``ValueError`` (via
    :func:`resolve_use_exe_ghc`) instead of silently picking legacy.
    """
    if _USE_EXE_GHC is not None:
        return bool(_USE_EXE_GHC)
    return resolve_use_exe_ghc(argparse.Namespace(
        backend_driver=None, legacy_java_compiler=False,
        use_exe_ghc=False))


def production_boot_jar_candidates() -> list[Path]:
    """Staged production-boot-jar locations, mirroring ``pixel.sh``.

    ``pixel.sh`` discovers against the entry build root plus every
    ancestor ``.build`` root, trying ``production-boot.jar``,
    ``production-boot/boot.jar``,
    ``production-boot/production-boot.jar`` and
    ``goal0037/production-boot.jar`` under each. ``BUILD_ROOT`` here
    already resolves a sparse worktree to the main checkout's
    ``.build``; the ancestor roots cover the remaining layouts.
    """
    rels = (
        Path("production-boot.jar"),
        Path("production-boot") / "boot.jar",
        Path("production-boot") / "production-boot.jar",
        Path("goal0037") / "production-boot.jar",
    )
    roots: list[Path] = [BUILD_ROOT]
    ancestor = ROOT
    while True:
        roots.append(ancestor / ".build")
        parent = ancestor.parent
        if parent == ancestor:
            break
        ancestor = parent
    seen: set[Path] = set()
    candidates: list[Path] = []
    for root in roots:
        for rel in rels:
            cand = root / rel
            if cand not in seen:
                seen.add(cand)
                candidates.append(cand)
    return candidates


def resolve_production_boot_jar(environ=None) -> Path:
    """Resolve the production boot jar fail-closed (no legacy fallback).

    A set ``GHC_JVM_PRODUCTION_BOOT_JAR`` is authoritative: it must
    name a readable non-empty file (``pixel.sh`` absolutizes it the
    same way). When unset, the staged candidates from
    :func:`production_boot_jar_candidates` are tried in order and the
    winner is exported back into the environment so every later
    consumer (driver, provenance) sees the same path. No candidate
    at all is a ``CompileRefused`` -- never a silent legacy lane.
    """
    env = os.environ if environ is None else environ
    raw = env.get(PRODUCTION_BOOT_JAR_ENV, "")
    if raw is not None and str(raw).strip():
        boot = required_production_boot_jar(env)
        if boot.stat().st_size <= 0:
            raise CompileRefused(
                "missing prerequisite for jvm-exe-ghc production "
                f"boot jar: not a readable non-empty file: {boot}")
        return boot
    candidates = production_boot_jar_candidates()
    for cand in candidates:
        try:
            if cand.is_file() and cand.stat().st_size > 0:
                env[PRODUCTION_BOOT_JAR_ENV] = str(cand)
                return cand
        except OSError:
            continue
    raise CompileRefused(
        f"missing prerequisite for jvm-exe-ghc: "
        f"{PRODUCTION_BOOT_JAR_ENV} is unset and no staged production "
        f"boot jar exists (tried {[str(c) for c in candidates]}); "
        f"refusing (export {PRODUCTION_BOOT_JAR_ENV}=<production boot jar>)")


#: Combined production boot+closure jar (Pixel parity): pixel.sh builds
#: closure docs + ``closure-archive.jar`` riding the original production
#: boot jar, then combines them with ``production_boot_closure.py`` and
#: points the runner at the combined jar. The plain boot jar alone is
#: closure-less (job-1943: ``unknown import ... in precompiled archive``
#: for ghc-internal/base/transformers/containers closure bindings).
#: run_nofib.py is the only invoker: ``run_campaign`` preflight (once,
#: after lane/selector/toolchain validation, before ``work_root``;
#: cheap exe+boot resolution stays early) builds into campaign-private
#: scratch under the
#: existing build root. No cache, stat signature, digest sidecar, or
#: basename short-circuit: an arbitrary file merely named
#: ``production-boot-closure.jar`` is an ordinary input, never accepted
#: as already-combined. The existing closure builders' own validation
#: and fingerprinted stamps are relied on unchanged.
COMBINED_BOOT_JAR_NAME = "production-boot-closure.jar"
_CLOSURE_JAR_NAME = "closure-archive.jar"


def _validate_checked_boot_archive(path: Path, label: str) -> None:
    try:
        validate_installed_link_archive(Path(path))
    except (ValueError, OSError, zipfile.BadZipFile,
            zipfile.LargeZipFile) as exc:
        raise CompileRefused(
            f"missing prerequisite for jvm-exe-ghc production closure: "
            f"{label} {path} failed checked-archive validation: {exc}; "
            f"refusing (no fallback to an unchecked or closure-less "
            f"boot jar)") from exc


def _run_production_closure_builders(original: Path, exe: Path,
                                     build_root: Path) -> Path:
    """Prepare the checked companion to this campaign's original boot jar.

    Note [NoFib boot capture lifetime]
    prepare-boot-archive-data normally discards its temporary JSTG tree.
    A bare archive passes compiler preflight but the closure builder
    needs those documents to check dependencies and exclude boot modules.
    Use a retained capture when supplied. Otherwise capture the pinned
    sources with this executable in private scratch. The jar builder
    itself ensures the documents and verifies their producer stamp.
    """
    with tempfile.TemporaryDirectory(prefix="nofib-docs-", dir=build_root) as tmp:
        env = child_env({"GHC_JVM_EXE_GHC": str(exe),
                         PRODUCTION_BOOT_JAR_ENV: str(original)})

        # sanitize_env removes compiler-specific paths. Forward only the
        # selected inputs and sandbox needed by the two producer scripts.
        for key in ("GHC_JVM_BOOT_DOCS_DIR", "GHC_JVM_CAPTURE_LIBDIR",
                    "GHC_JVM_SANDBOX_PROFILE", "GHC_PINNED_SRC",
                    "HACKAGE_TARBALL_DIR", "GHC_JVM_TEST_COMPILER_PROFILE"):
            if os.environ.get(key):
                env[key] = os.environ[key]

        def checked(argv: list[str], wall: int) -> None:
            try:
                result = run_tracked(argv, cwd=ROOT, env=env, timeout=wall)
            except (OSError, subprocess.TimeoutExpired) as exc:
                raise CompileRefused(f"closure preparation failed: {exc}") from exc
            if result.returncode:
                detail = (result.stderr or result.stdout)[-2000:].decode("utf-8", "replace")
                raise CompileRefused(
                    f"closure preparation failed (rc={result.returncode}): {argv[1]}: {detail}")

        if not env.get("GHC_JVM_BOOT_DOCS_DIR"):
            capture = Path(tmp) / "capture"
            checked(["bash", str(SCRIPTS_DIR / "production_boot_docs.sh"),
                     "--out", str(capture)], 1900)
            env["GHC_JVM_BOOT_DOCS_DIR"] = str(capture / "docs")
        checked([sys.executable, str(SCRIPTS_DIR / "build_testsuite_closure_jar.py"),
                 "--backend-driver", "exe-ghc", "--exe", str(exe),
                 "--production-boot-jar", str(original),
                 "--build-dir", str(build_root)], 3600)
    return build_root / "testsuite-closure" / _CLOSURE_JAR_NAME


def ensure_combined_production_boot_jar(environ=None, *, build_root=None,
                                        _runner=None) -> Path:
    """Return a freshly combined checked boot+closure jar.

    Campaign-preflight only (``run_campaign``, once after lane,
    selector and toolchain validation, before ``work_root``):
    validate the original production boot jar, run the
    existing closure builders (their own validation/stamps), combine
    original+closure into campaign-private scratch under the existing
    build root, validate the combined archive, and export it as
    ``GHC_JVM_PRODUCTION_BOOT_JAR`` for the campaign (provenance keeps
    recording original boot / combined hash metadata downstream).
    No cache, sidecar, or basename acceptance, and no fallback to the
    plain closure-less boot jar. On any failure the caller's original
    env value is restored before ``CompileRefused`` propagates.
    """
    env = os.environ if environ is None else environ
    _had_env = PRODUCTION_BOOT_JAR_ENV in env
    _orig_env = env.get(PRODUCTION_BOOT_JAR_ENV)

    def _restore_env() -> None:
        if _had_env:
            env[PRODUCTION_BOOT_JAR_ENV] = _orig_env
        else:
            env.pop(PRODUCTION_BOOT_JAR_ENV, None)

    scratch = None
    try:
        original = resolve_production_boot_jar(env)
        exe = resolve_exe_ghc()
        root = Path(BUILD_ROOT if build_root is None else build_root).resolve()
        root.mkdir(parents=True, exist_ok=True)
        _validate_checked_boot_archive(original, "production boot jar")
        runner = _runner or _run_production_closure_builders
        closure = Path(runner(original, Path(exe), root))
        if not closure.is_file() or closure.stat().st_size <= 0:
            raise CompileRefused(
                f"missing prerequisite for jvm-exe-ghc production closure: "
                f"{closure} missing/empty (closure builders produced no "
                f"archive); refusing to compile against the closure-less "
                f"boot jar {original} (no fallback)")
        scratch = Path(tempfile.mkdtemp(prefix="nofib-production-closure-",
                                        dir=str(root)))
        combined = scratch / COMBINED_BOOT_JAR_NAME
        try:
            combine_boot_closure(original, closure, combined)
        except (ValueError, OSError, zipfile.BadZipFile,
                zipfile.LargeZipFile) as exc:
            raise CompileRefused(
                f"production boot closure combine refused: {exc}; "
                f"refusing exe-ghc lane (no fallback to the "
                f"closure-less boot jar)") from exc
        _validate_checked_boot_archive(combined, "combined boot jar")
    except BaseException:
        if scratch is not None:
            shutil.rmtree(scratch, ignore_errors=True)
        _restore_env()
        raise
    env[PRODUCTION_BOOT_JAR_ENV] = str(combined)
    return combined


# ``PRODUCTION_BOOT_JAR_ENV`` / ``required_production_boot_jar`` are
# imported from ``compile_adapters`` (single fail-closed definition:
# unset/blank/non-file refuses as a missing prerequisite; the exe:ghc
# route never falls back to the legacy warm batch driver or to a
# driver constructed without a production boot jar).


def _compile_jvm_exe_ghc(
    bench_id: str,
    plan: dict,
    build_dir: Path,
    out_jar: Path,
    timeout: float,
    hc_opts: list[str] | None = None,
    extra_flags: Sequence[str] = (),
    frontend_cotune: bool | None = None,
) -> dict:
    """Compile one nofib program through :class:`ExeGhcDriver`.

    Compiler flags propagate exactly as on the frontend path: the
    ``split_hc_opts`` compiler subset of ``hc_opts``, the caller's
    language ``extra_flags``, and the frontend co-tuning set when
    enabled all ride the ``exe:ghc`` invocation (the compiler refuses
    flags it cannot honour, fail-closed). The RTS/heap subset is
    withheld and recorded, never silently dropped.

    The production boot jar is required: ``GHC_JVM_PRODUCTION_BOOT_JAR``
    must name an existing file, passed to the driver as
    ``production_boot_jar`` so the unified compiler packages the
    standalone RTS/boot/manifest into the program jar (executed later
    via plain ``java -jar``). A missing/invalid boot jar is a
    ``missing-prerequisite`` refusal here -- never a fallback to the
    legacy warm batch driver.
    """
    frontend_opt = frontend_opt_for(bench_id)
    opt = frontend_opt.lstrip("-") if frontend_opt else "O1"
    compiler_opts, withheld = split_hc_opts(list(hc_opts or []))
    cotune_flags = (
        list(FRONTEND_COTUNE_FLAGS)
        if frontend_cotune_enabled(frontend_cotune, frontend_opt) else []
    )
    forwarded = [*extra_flags, *compiler_opts, *cotune_flags]
    start_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
    production_boot_jar: Path | None = None
    try:
        production_boot_jar = resolve_production_boot_jar()
        driver = ExeGhcDriver(
            entry="main", production_boot_jar=production_boot_jar)
        driver.start()
        result = driver.compile(
            jvm_sources(plan), out_jar, opt=opt,
            include_dirs=[Path(r) for r in plan["roots"]],
            timeout_s=timeout, cwd=plan["main"].parent,
            extra_flags=forwarded,
        )
    except CompileRefused as exc:
        return {"status": "missing-prerequisite", "note": str(exc),
                "frontend_opt": frontend_opt, "withheld_rts_hc_opts": withheld,
                "production_boot_jar": (
                    str(production_boot_jar)
                    if production_boot_jar is not None else None)}
    except subprocess.TimeoutExpired:
        return {"status": "compile-timeout",
                "note": f"exe:ghc timed out after {timeout}s",
                "frontend_opt": frontend_opt, "withheld_rts_hc_opts": withheld,
                "production_boot_jar": str(production_boot_jar)}
    except CompileFailed as exc:
        return {"status": "compile-failed", "note": str(exc),
                "frontend_opt": frontend_opt, "withheld_rts_hc_opts": withheld,
                "production_boot_jar": str(production_boot_jar)}
    wall_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC) - start_ns
    return {"status": "ok", "wall_ns": wall_ns,
            "jar_bytes": out_jar.stat().st_size,
            "frontend_opt": frontend_opt, "compiler": "jvm-exe-ghc",
            "withheld_rts_hc_opts": withheld,
            "production_boot_jar": result["provenance"].get(
                "production_boot_jar", str(production_boot_jar)),
            "production_boot_jar_sha256": result["provenance"].get(
                "production_boot_sha256"),
            "provenance": result["provenance"]}


def compile_jvm(
    driver: FullBackendDriver | dict | None,
    bench_id: str,
    plan: dict,
    extra_flags: list[str],
    build_dir: Path,
    out_jar: Path,
    timeout: float,
    hc_opts: list[str] | None = None,
    frontend_cotune: bool | None = None,
) -> dict:
    """Compile through the shared warm driver; package a self-contained JAR.

    Runs the pinned ``ghc-jvm-frontend`` (``--jstg-out``) on the staged
    sources, compiles the emitted JSTG with the warm batch driver, and merges
    the raw jar with the RTS into a self-contained ``java -jar`` program.
    Companion C sources ride along as a user FFI dylib when present.
    ``driver`` is a ``FullBackendDriver``, a restartable holder dict
    (``{"java", "driver", "restarts", "max_restarts"}``), or None.
    ``hc_opts`` carries the full ``*_HC_OPTS`` list; the RTS/heap subset
    (``-H``/``-K``/``-M``/``-A``, which has no JVM surface) is withheld
    from the frontend while the compiler subset is forwarded.
    ``.lhs`` targets are replaced by their unliterated ``.hs`` twins.
    The compile lane is resolver-owned (see
    :func:`_compile_jvm_use_exe_ghc`): a campaign-resolved
    ``_USE_EXE_GHC`` wins, otherwise env plus the production
    ``exe:ghc`` default; a malformed lane env refuses
    ``missing-prerequisite`` instead of silently selecting legacy.
    The ``driver`` argument serves only the legacy lane and never
    selects it by itself.
    """
    holder = driver if isinstance(driver, dict) else None
    instance = holder.get("driver") if holder is not None else driver
    if plan["main"] is None:
        return {"status": "missing-prerequisite", "note": "no Haskell sources staged"}
    module = main_module_of(plan["main"])
    if module != "Main":
        return {"status": "compile-failed",
                "note": f"non-Main entry module {module!r}; jar entry is Main.main"}
    try:
        use_exe_ghc = _compile_jvm_use_exe_ghc()
    except ValueError as exc:
        return {"status": "missing-prerequisite", "note": str(exc)}
    if use_exe_ghc:
        return _compile_jvm_exe_ghc(
            bench_id, plan, build_dir, out_jar, timeout, hc_opts,
            extra_flags=list(extra_flags), frontend_cotune=frontend_cotune,
        )
    if instance is None:
        if holder is not None:
            note = holder.get("driver_note") or "full-backend driver unavailable"
        else:
            note = "full-backend driver unavailable"
        return {"status": "missing-prerequisite", "note": note}
    jstg_dir = build_dir / "jstg"
    ghc_dir = build_dir / "ghc-obj"
    jstg_dir.mkdir(parents=True, exist_ok=True)
    ghc_dir.mkdir(parents=True, exist_ok=True)
    for old in jstg_dir.glob("*.jstg.json"):
        try:
            old.unlink()
        except OSError:
            pass
    try:
        frontend = resolve_frontend(instance)
    except CompileRefused as exc:
        return {"status": "missing-prerequisite", "note": str(exc)}
    env = child_env()
    try:
        tools_file = BUILD_ROOT / "boot-archive" / "frontend-tools-path.txt"
        tools_dir = tools_file.read_text(encoding="utf-8").strip().splitlines()[0].strip()
        if tools_dir:
            env["PATH"] = tools_dir + os.pathsep + env.get("PATH", "")
    except (OSError, IndexError):
        pass
    compiler_opts, _withheld = split_hc_opts(hc_opts or [])
    frontend_opt = frontend_opt_for(bench_id)
    cotune_flags = (
        list(FRONTEND_COTUNE_FLAGS)
        if frontend_cotune_enabled(frontend_cotune, frontend_opt) else []
    )
    argv = [
        frontend, "--jstg-out", str(jstg_dir), "-no-link",
        "-outputdir", str(ghc_dir),
        *[f"-i{root}" for root in plan["roots"]], frontend_opt,
        *cotune_flags,
        *extra_flags,
        *compiler_opts,
        *[str(path) for path in jvm_sources(plan)],
    ]
    start_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
    try:
        proc = run_tracked(argv, cwd=plan["main"].parent, env=env, timeout=timeout)
    except subprocess.TimeoutExpired:
        return {"status": "compile-timeout",
                "note": f"ghc-jvm-frontend timed out after {timeout}s"}
    if proc.returncode != 0:
        tail = proc.stderr.decode("utf-8", "replace")[-2000:]
        return {"status": "compile-failed",
                "note": f"ghc-jvm-frontend failed: {tail}",
                "frontend_opt": frontend_opt}
    emitted = sorted(jstg_dir.glob("*.jstg.json"))
    if not emitted:
        return {"status": "compile-failed",
                "note": "ghc-jvm-frontend produced no JSTG",
                "frontend_opt": frontend_opt}
    support_names: list[str] = []
    support_note: str | None = None
    if bench_id in _SUPPORT_EXPORTS or bench_id.split("/")[-1] in {
        key.split("/")[-1] for key in _SUPPORT_EXPORTS
    }:
        support_dir = build_dir / "support-jstg"
        for old in support_dir.glob("*.jstg.json"):
            try:
                old.unlink()
            except OSError:
                pass
        support_docs, support_names, support_note = export_support_jstg(
            bench_id, frontend, support_dir, ghc_dir, timeout)
        emitted = [*emitted, *support_docs]
    raw_jar = build_dir / "raw_program.jar"
    response, compile_note, restarted = _driver_compile(
        holder, instance, f"nofib:{bench_id}", emitted, raw_jar
    )
    if response is None:
        status = ("compile-timeout" if compile_note and "timed out" in compile_note
                  else "compile-failed")
        outcome: dict = {"status": status, "note": compile_note,
                         "driver_restarted": restarted,
                         "frontend_opt": frontend_opt}
        if support_names or support_note:
            outcome["support_jstg"] = support_names
            outcome["support_note"] = support_note
        return outcome
    if response.get("status") != "ok" or not raw_jar.is_file():
        refused: dict = {
            "status": "compile-failed",
            "note": f"batch driver refused: {response.get('status')}: "
                    f"{response.get('message')}",
            "driver_restarted": restarted,
            "frontend_opt": frontend_opt,
        }
        if support_names or support_note:
            refused["support_jstg"] = support_names
            refused["support_note"] = support_note
        return refused
    user_dylib = None
    if plan["c_files"]:
        try:
            user_dylib = _build_user_dylib(plan, ghc_dir, jstg_dir, build_dir)
        except (CompileRefused, CompileFailed) as exc:
            return {"status": "compile-failed", "note": str(exc)}
    try:
        package_self_contained_jar(raw_jar, out_jar, user_dylib=user_dylib)
    except Exception as exc:  # noqa: BLE001
        return {"status": "compile-failed", "note": f"packaging failed: {exc}"}
    wall_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC) - start_ns
    ok: dict = {"status": "ok", "wall_ns": wall_ns,
                "jar_bytes": out_jar.stat().st_size,
                "driver_restarted": restarted,
                "frontend_opt": frontend_opt}
    if support_names or support_note:
        ok["support_jstg"] = support_names
        ok["support_note"] = support_note
    return ok


def _build_user_dylib(
    plan: dict, ghc_dir: Path, jstg_dir: Path, build_dir: Path
) -> Path | None:
    """Compile companion C sources plus the exports stub into a dylib."""
    if not plan["c_files"]:
        return None
    headers: list[str] = []
    for search in (ghc_dir, jstg_dir):
        try:
            names = sorted(search.glob("*_stub.h"))
        except OSError:
            names = []
        for header in names:
            try:
                headers.append(header.read_text(encoding="utf-8"))
            except OSError:
                pass
    stub_text = generate_exports_stub_text(headers)
    stub_c = plan["main"].parent / "ghc_jvm_exports_stub.c"
    stub_c.write_text(stub_text, encoding="utf-8")
    dylib = build_dir / "libffi_helper.dylib"
    argv = [
        "/usr/bin/cc", "-dynamiclib", "-O1", "-Wno-everything",
        f"-I{SOURCE_REPO / 'include'}",
        f"-I{plan['main'].parent}", f"-I{ghc_dir}",
        *[str(path) for path in plan["c_files"]], str(stub_c),
        "-o", str(dylib),
    ]
    try:
        proc = run_tracked(
            argv, cwd=plan["main"].parent, env=child_env(), timeout=300.0
        )
    except subprocess.TimeoutExpired as exc:
        raise CompileFailed(f"user C compile timed out: {exc}") from None
    except OSError as exc:
        raise CompileRefused(f"user C compiler not found: {exc}") from None
    if proc.returncode != 0 or not dylib.is_file():
        tail = proc.stderr.decode("utf-8", "replace")[-2000:]
        raise CompileFailed(f"user C compile failed: {tail}")
    return dylib


# ---------------------------------------------------------------------------
# Sandboxed execution and verdicts
# ---------------------------------------------------------------------------

#: Environment fallback for ``--jvm-extra-flags`` (used only when the
#: flag is not passed): a ``shlex``-splittable extra-flag string.
JVM_EXTRA_FLAGS_ENV = "GHCJVM_BENCH_JVM_EXTRA_FLAGS"

#: Explicit ``-Xmx`` heap cap shape (mirrors ``Reexec`` heap caps).
_JVM_HEAP_FLAG_RE = re.compile(r"-Xmx[0-9]+[kKmMgGtT]?$")

#: Supported JVM variants for ``--jvm``.
JVM_VARIANTS = ("temurin", "graal")


def parse_jvm_extra_flags(
    raws: list[str] | str | None,
) -> list[str]:
    """Flatten ``--jvm-extra-flags`` values into validated extra JVM flags.

    Each repeatable value is ``shlex``-split (so both ``--jvm-extra-flags
    "-XX:+UseParallelGC -XX:NewRatio=1"`` and repeated single-token uses
    work); when ``raws`` is None (flag not passed), the
    ``GHCJVM_BENCH_JVM_EXTRA_FLAGS`` environment string is split instead
    (empty/missing means no extra flags). Every token is validated by
    :py:func:`validate_jvm_extra_flags`; a bad token raises ValueError.
    """
    if raws is None:
        env = os.environ.get(JVM_EXTRA_FLAGS_ENV, "")
        if not env.strip():
            return []
        try:
            tokens = shlex.split(env)
        except ValueError as exc:
            raise ValueError(
                f"{JVM_EXTRA_FLAGS_ENV} does not shlex-split: {exc}"
            )
        return validate_jvm_extra_flags(tokens)
    if isinstance(raws, str):
        raws = [raws]
    tokens: list[str] = []
    for raw in raws:
        if not raw.strip():
            continue
        try:
            tokens.extend(shlex.split(raw))
        except ValueError as exc:
            raise ValueError(f"--jvm-extra-flags does not shlex-split: {exc}")
    return validate_jvm_extra_flags(tokens)


def validate_jvm_extra_flags(flags: list[str]) -> list[str]:
    """Fail-closed validation for extra JVM nofib flags.

    Each token must be a safe single-token JVM flag: it must start with
    ``-X`` or ``-Djdk.graal.`` and contain no whitespace, NUL, or newline characters.
    ``-jar``/``-cp`` (and ``-classpath``) injection is refused outright,
    as is everything else outside the prefix set (``-javaagent:``,
    ``-Xbootclasspath:``, arbitrary ``-D``, ``-XX:OnOutOfMemoryError=``,
    whitespace-split or empty tokens). Returns a copy of the flags.
    """
    clean: list[str] = []
    for flag in flags:
        if not isinstance(flag, str) or not flag:
            raise ValueError("--jvm-extra-flags refuses empty flag tokens")
        if (
            "\0" in flag or "\n" in flag or "\r" in flag
            or any(c.isspace() for c in flag)
        ):
            raise ValueError(
                "--jvm-extra-flags refuses whitespace/NUL/newline flag tokens"
            )
        if (
            flag in ("-jar", "-cp", "-classpath")
            or flag.startswith("-jar")
            or flag.startswith("-cp")
            or flag.startswith("-classpath")
            or flag.startswith("-Xbootclasspath")
            or flag.startswith("-XX:OnOutOfMemoryError")
            or flag.startswith("--")
        ):
            raise ValueError(
                f"--jvm-extra-flags refuses jar/classpath injection: {flag!r}"
            )
        if not (
            flag.startswith("-X")
            or flag.startswith("-Djdk.graal.")
            or flag.startswith(
                (
                    "-Dghcjvm.codegen.",
                    "-Dghcjvm.opt.",
                    "-Dghcjvm.rts.",
                    "-Dghcjvm.tracejit",
                    "-Dghcjvm.loader.",
                    "-Dghcjvm.aot=",
                    "-Dghcjvm.fastRuntime=",
                    "-Dghcjvm.lazySpillWindow=",
                    "-Dghcjvm.innerTimer=",
                )
            )
        ):
            raise ValueError(
                f"--jvm-extra-flags refuses unsafe flag (want -X*, "
                f"-Djdk.graal.*, or safe -Dghcjvm.* tuning flag): {flag!r}"
            )
        clean.append(flag)
    return clean


#: Compiler-relevant ``-Dghcjvm.*`` property prefixes (mirror of
#: ``run_native_vs_jvm_bench.COMPILER_JAVA_OPTS_PREFIXES``; the two
#: scripts duplicate flag helpers by established convention): the
#: ``--jvm-extra-flags`` subset that must ALSO reach the warm
#: :class:`FullBackendDriver` JVM. ``-Dghcjvm.innerTimer=`` is a
#: runtime-only measurement marker: accepted for the timed fork but
#: never forwarded to the batch compiler driver.
COMPILER_JAVA_OPTS_PREFIXES = (
    "-Dghcjvm.codegen.", "-Dghcjvm.loader.", "-Dghcjvm.opt.",
)


def extract_compiler_java_opts(
    jvm_extra_flags: Sequence[str] | None,
) -> list[str]:
    """Compiler-relevant subset of ``--jvm-extra-flags`` (order-preserving).

    Returns every token starting with one of
    :data:`COMPILER_JAVA_OPTS_PREFIXES` (deduplicated in order).
    Runtime-only flags (``-Dghcjvm.lazySpillWindow=``,
    ``-Dghcjvm.innerTimer=``, ``-X*`` ...) are dropped so the batch
    compiler driver never refuses them.
    """
    out: list[str] = []
    for tok in jvm_extra_flags or []:
        if tok.startswith(COMPILER_JAVA_OPTS_PREFIXES) and tok not in out:
            out.append(tok)
    return out


def _jvm_extra_heap_override(extra_flags: list[str]) -> str | None:
    """Explicit ``-Xmx`` heap cap from extra flags, if any (last wins)."""
    heap: str | None = None
    for flag in extra_flags:
        if _JVM_HEAP_FLAG_RE.match(flag):
            heap = flag
    return heap


def _graal_java_candidates(graal_home: Path | None = None) -> list[str]:
    """Ordered ``bin/java`` candidates for a GraalVM 25 JDK.

    Explicit ``--graal-home`` wins, then ``GRAALVM_HOME``, then pinned
    Nix store GraalVM trees, then macOS ``/Library/Java/JavaVirtualMachines``.
    """
    candidates: list[str] = []
    if graal_home is not None:
        candidates.append(str(Path(graal_home) / "bin" / "java"))
    env_home = os.environ.get("GRAALVM_HOME", "").strip()
    if env_home:
        candidates.append(str(Path(env_home) / "bin" / "java"))
    for pattern in (
        "/nix/store/*-graalvm*/bin/java",
        "/nix/store/*graalvm-ce*/bin/java",
    ):
        for hit in sorted(glob.glob(pattern)):
            if hit not in candidates:
                candidates.append(hit)
    jvm_dir = Path("/Library/Java/JavaVirtualMachines")
    try:
        entries = sorted(jvm_dir.iterdir())
    except OSError:
        entries = []
    for entry in entries:
        # Only GraalVM bundles are candidates here: a Temurin (or other
        # non-Graal) entry must never resolve as the "graal" variant.
        if "graal" not in entry.name.lower():
            continue
        java = entry / "Contents" / "Home" / "bin" / "java"
        if entry.is_dir() and str(java) not in candidates:
            candidates.append(str(java))
    return candidates


def _probe_is_graal_java(exe: str) -> bool:
    """Return True iff ``exe -version`` identifies a GraalVM runtime."""
    try:
        proc = subprocess.run(
            [exe, "-version"],
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            timeout=15.0,
            check=False,
        )
    except OSError:
        return False
    except subprocess.SubprocessError:
        return False
    combined = f"{proc.stdout or ''}\n{proc.stderr or ''}".lower()
    return proc.returncode == 0 and "graal" in combined


def resolve_graal_java(
    graal_home: Path | None = None,
) -> tuple[str | None, Path | None]:
    """GraalVM 25 launcher plus its home, or ``(None, None)`` when absent.

    Probes :py:func:`_graal_java_candidates` in order; the first candidate
    that resolves to a real file (or via ``PATH``) and identifies itself as
    GraalVM under ``java -version`` wins.
    """
    for candidate in _graal_java_candidates(graal_home):
        resolved = shutil.which(candidate) or candidate
        if Path(resolved).is_file() or shutil.which(candidate):
            exe = shutil.which(candidate) or candidate
            if not _probe_is_graal_java(exe):
                continue
            home = Path(exe).resolve().parent.parent
            return exe, (home if home.is_dir() else None)
    return None, None


def resolve_java_for_variant(
    variant: str,
    graal_home: Path | None = None,
    explicit_java: str | None = None,
) -> tuple[str, Path | None]:
    """Java launcher plus sandbox home for ``--jvm {temurin,graal}``.

    An explicit ``--java`` wins, subject to runtime identity verification
    when ``variant == 'graal'``. Otherwise ``temurin`` uses
    :py:func:`resolve_java`, while ``graal`` probes the GraalVM candidates
    (:py:func:`resolve_graal_java`) and refuses loudly when no verified
    GraalVM runtime is installed.
    """
    if variant not in ("temurin", "graal"):
        raise ValueError(f"unknown JVM variant: {variant!r}")
    if explicit_java:
        exe, home = resolve_java(explicit_java)
        if variant == "graal" and not _probe_is_graal_java(exe):
            raise RuntimeError(
                f"--java {exe!r} is not a GraalVM runtime (refusing --jvm graal)"
            )
        return exe, home
    if variant == "graal":
        exe, home = resolve_graal_java(graal_home)
        if exe is None:
            raise RuntimeError(
                "verified GraalVM launcher not found for --jvm graal; "
                "pass --graal-home or set GRAALVM_HOME to a real GraalVM tree"
            )
        return exe, home
    return resolve_java(None)


def resolve_java(explicit: str | None = None) -> tuple[str, Path | None]:
    """Java launcher plus its home for the sandbox ``jdk`` allowlist."""
    candidates: list[str] = []
    if explicit:
        candidates.append(explicit)
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        candidates.append(str(Path(java_home) / "bin" / "java"))
    found = shutil.which("java")
    if found:
        candidates.append(found)
    candidates.append("java")
    for candidate in candidates:
        resolved = shutil.which(candidate) or candidate
        if Path(resolved).is_file() or shutil.which(candidate):
            exe = shutil.which(candidate) or candidate
            home = Path(exe).resolve().parent.parent
            return exe, (home if home.is_dir() else None)
    return "java", None


#: Per-benchmark JVM heap overrides (``jvm_argv`` defaults to ``-Xmx1g``).
#: ``real/eff/{CS,CSD,FS}`` each run ten million church-encoded state steps;
#: the JVM RTS closure/graph representation exhausts the default 1g heap
#: (``OutOfMemoryError: Java heap space``) while the native binary is
#: unaffected. ``FS`` retains a larger live set than its siblings (4g still
#: OOMs after ~90s) and needs 8g. Keys are ``"<category>/<name>"`` with a
#: bare-name fallback, mirroring :py:data:`_SUPPORT_EXPORTS`.
_JVM_HEAP_OVERRIDES: dict[str, str] = {
    "real/eff/CS": "-Xmx4g",
    "real/eff/CSD": "-Xmx4g",
    "real/eff/FS": "-Xmx8g",
}


def jvm_heap_for(bench_id: str) -> str:
    """JVM ``-Xmx`` flag for ``bench_id`` (default ``-Xmx1g``).

    Only benchmarks whose measured JVM run exhausts the default heap are
    listed in :py:data:`_JVM_HEAP_OVERRIDES`; everything else keeps the
    campaign default so heap use stays comparable across the baseline.
    """
    return _bench_entry(_JVM_HEAP_OVERRIDES, bench_id, "-Xmx1g")


#: Perf Wave 11-6 (JEP 519, JDK 25 product flag): compact object headers.
#: Mirrors ``Reexec.COMPACT_HEADERS_FLAG`` so nofib JVM forks execute under
#: the exact same VM header configuration as packaged ``java -jar`` runs
#: (which gain the flag via ``Reexec.withJitDefaults``). Explicit opt-out
#: via ``GHCJVM_NO_COMPACT_HEADERS=1`` (also ``true``/``yes``), mirroring
#: an explicit ``-XX:-UseCompactObjectHeaders`` user flag.
JVM_COMPACT_HEADERS_FLAG = "-XX:+UseCompactObjectHeaders"

#: W27 opt-in GC profiles (--gc). ``default`` keeps the campaign baseline
#: byte-identical (no collector flag; the JVM picks its default). ``g1``
#: and ``parallel`` pin the classic collectors. ``zgc`` selects the
#: generational ZGC that is the sole ZGC mode on JDK 25 (exactly one flag,
#: ``-XX:+UseZGC``: the old ``-XX:+ZGenerational`` opt-in was removed, so
#: it is never emitted). The flags ride inside the validated extra-flags
#: list, so the existing explicit-override machinery (heap, CPU, headers,
#: huge-methods) applies unchanged, and provenance records them verbatim.
GC_CHOICES = ("default", "g1", "zgc", "parallel")
GC_FLAGS: dict[str, tuple[str, ...]] = {
    "default": (),
    "g1": ("-XX:+UseG1GC",),
    "zgc": ("-XX:+UseZGC",),
    "parallel": ("-XX:+UseParallelGC",),
}
#: Collector selectors that conflict with --gc (any polarity): an explicit
#: collector in --jvm-extra-flags plus a non-default --gc refuses fail-fast
#: instead of relying on JVM last-wins ordering.
GC_CONFLICT_MARKERS = (
    "UseG1GC",
    "UseParallelGC",
    "UseZGC",
    "UseSerialGC",
    "UseShenandoahGC",
    "UseEpsilonGC",
)


def gc_flags(gc: str) -> list[str]:
    """Collector flags for a ``--gc`` choice (pure; ``default`` is empty)."""
    try:
        return list(GC_FLAGS[gc])
    except KeyError:
        raise ValueError(
            f"--gc refuses unknown collector {gc!r} (want one of {', '.join(GC_CHOICES)})"
        ) from None


def with_gc_flags(gc: str, extra_flags: list[str]) -> list[str]:
    """Prepend ``--gc`` collector flags to validated extra flags.

    Fail-fast when the extras already name a collector: two collector
    selections would leave the fork to JVM last-wins ordering. ``default``
    returns the extras unchanged, so existing baselines stay
    apples-to-apples.
    """
    selected = gc_flags(gc)
    if not selected:
        return list(extra_flags)
    for flag in extra_flags:
        if any(marker in flag for marker in GC_CONFLICT_MARKERS):
            raise ValueError(
                f"--gc {gc} conflicts with explicit collector flag {flag!r}; "
                "pick one source"
            )
    return selected + list(extra_flags)


def jvm_compact_headers_disabled() -> bool:
    """Whether the compact-headers default is explicitly opted out."""
    return os.environ.get("GHCJVM_NO_COMPACT_HEADERS", "").strip().lower() in (
        "1", "true", "yes",
    )


#: Configured JVM worker width (``-XX:ActiveProcessorCount=`` below).
#: The sandbox ``RLIMIT_CPU`` budget counts *consumed* CPU seconds across
#: all threads (GC, C2 compilers, application), so a JVM fork legitimately
#: burns several CPU seconds per wall second. Native nofib binaries are
#: single-capability (no ``-threaded``), but every JVM fork is explicitly
#: multi-threaded; the JVM-side CPU budget must scale with this width or
#: healthy parallel runs (IO-bound workloads such as ``real/maillist``
#: at norm speed, whose native fork spends ~56 wall seconds almost
#: entirely blocked) die with ``SIGXCPU`` long before the wall-clock
#: timeout. The wall-clock ``timeout`` still bounds every launch, so a
#: true hang still ends as ``timeout``, not ``SIGXCPU``.
JVM_ACTIVE_PROCESSORS = 4


def jvm_cpu_seconds(run_timeout: float) -> int:
    """Sandbox CPU budget for one JVM fork (wall timeout scaled by width).

    ``max(1, int(run_timeout)) * JVM_ACTIVE_PROCESSORS``: the wall-clock
    ``run_timeout`` multiplied by the configured processor width. Native
    launches keep the unscaled ``int(run_timeout)`` (single-threaded
    binaries burn ~1 CPU second per wall second).
    """
    return max(1, int(run_timeout)) * JVM_ACTIVE_PROCESSORS


def run_output_cap(staged_stdin: Path | None) -> int:
    """Per-stream output ceiling for one benchmark run.

    ``max(NOFIB_OUTPUT_CAP, 2 * staged_stdin_bytes)``: programs with
    staged stdin echo (or expand) it, so a fixed 64 MB ceiling would
    truncate genuine large workloads (norm ``reverse-complement``
    echoes ~510 MB — the W43 ``output cap`` wall). The factor 2 covers
    the 1:1 echo shape with headroom; ``max()`` leaves every benchmark
    without staged stdin, and every fast workload at or under 32 MB of
    stdin, on the exact previous ceiling.
    """
    if staged_stdin is None:
        return NOFIB_OUTPUT_CAP
    try:
        return max(NOFIB_OUTPUT_CAP, 2 * staged_stdin.stat().st_size)
    except OSError:
        return NOFIB_OUTPUT_CAP


def jvm_ergonomics_flags(
    extra_flags: list[str] | None = None,
) -> list[str]:
    """Reexec-owned JIT/CPU/header defaults preserved for in-process forks.

    Each dimension is independent (mirroring ``Reexec.withJitDefaults`` /
    ``withDefaultCaps``): an explicit ``DontCompileHugeMethods``,
    ``UseCompactObjectHeaders``, or ``ActiveProcessorCount`` polarity in
    ``extra_flags`` suppresses only its own default, so an explicit
    ``-XX:-UseCompactObjectHeaders`` opt-out is honored, never overridden.
    """
    extra = list(extra_flags or [])
    flags = []
    if not any("DontCompileHugeMethods" in flag for flag in extra):
        flags.append("-XX:-DontCompileHugeMethods")
    if not jvm_compact_headers_disabled() and not any(
        "UseCompactObjectHeaders" in flag for flag in extra
    ):
        flags.append(JVM_COMPACT_HEADERS_FLAG)
    if not any(
        flag.startswith("-XX:ActiveProcessorCount=") for flag in extra
    ):
        flags.append(f"-XX:ActiveProcessorCount={JVM_ACTIVE_PROCESSORS}")
    return flags


def jvm_argv(
    java: str, jar: Path, heap: str = "-Xmx1g",
    *, jvm_extra_flags: list[str] | None = None,
) -> list[str]:
    """Launch argv for a self-contained JVM program JAR (native profile).

    ``jvm_extra_flags`` (validated) splice before ``-jar`` with explicit
    overrides respected: an explicit ``-Xmx`` replaces the ``heap``
    argument (per-benchmark override or ``-Xmx1g`` default), and explicit
    ``UseCompactObjectHeaders`` / ``DontCompileHugeMethods`` /
    ``ActiveProcessorCount`` choices suppress their ergonomics counterpart.
    """
    # ``-Xrs`` plus the Reexec in-process marker
    # (``ghcjvm.rts.Reexec.MARKER_PROPERTY == "ghcjvm.reexec.xrs"``) keep
    # Reexec from replacing the image via ``execv``, so nofib JVM forks
    # run in-process without triggering a double-JVM ``execv``. The
    # in-process image gets no exec-time resource-flag defaults
    # (``Reexec.withDefaultCaps``/``withJitDefaults``), so preserve
    # ``-XX:ActiveProcessorCount=4``, ``-XX:-DontCompileHugeMethods``, and
    # ``-XX:+UseCompactObjectHeaders`` explicitly: without the huge-methods
    # flag, generated Haskell module methods above 8000 bytecodes are
    # excluded from C2 compilation, and without the compact-headers flag
    # the fork would run a different (larger) object-header configuration
    # than packaged ``java -jar`` runs. The
    # in-process image also gets no exec-time ``-Djava.io.tmpdir``
    # forwarding (``Reexec.orOwnedTmpDir``; this JDK ignores ``$TMPDIR``
    # when computing ``java.io.tmpdir``), so ``NativeAssets`` would
    # extract outside the sandbox-owned dir and refuse; pin it explicitly
    # to the sandbox ``work/`` dir instead (``{work}`` is substituted per
    # launch by ``jvm_sandbox.launch``, as with
    # ``-XX:ErrorFile={work}/...``).
    extra = validate_jvm_extra_flags(list(jvm_extra_flags or []))
    heap_override = _jvm_extra_heap_override(extra)
    return [
        java, "-Xrs", "-Dghcjvm.reexec.xrs=true",
        "-Djava.io.tmpdir={work}",
        *jvm_profile_defines("native"),
        "--enable-native-access=ALL-UNNAMED",
        *jvm_ergonomics_flags(extra),
        *extra,
        # An explicit -Xmx in the extras already rides along above and
        # replaces the heap slot; otherwise the heap argument stands.
        *([] if heap_override is not None else [heap]),
        "-jar", str(jar),
    ]


def host_loadavg_1m() -> float | None:
    """One-minute host load average, or None when unavailable.

    Tolerant of OSError (and missing os.getloadavg on exotic platforms):
    a failed reading yields None rather than aborting the campaign.
    """
    try:
        return float(os.getloadavg()[0])
    except (OSError, AttributeError, IndexError, TypeError, ValueError):
        return None


def fork_runtime_order(
    sides: list[str] | tuple[str, ...], fork: int
) -> list[str]:
    """ABBA fork execution order across the runnable sides.

    Even forks run in forward order (native then JVM); odd forks run in
    reversed order (JVM then native), so a transient thermal/load spike
    biases no single side systematically.
    """
    ordered = list(sides)
    if fork % 2 == 1:
        ordered.reverse()
    return ordered


def _fork_load_values(runs: list[dict]) -> list[float]:
    """Finite ``loadavg_1m`` readings carried on per-fork run rows."""
    loads: list[float] = []
    for run in runs:
        if not isinstance(run, dict):
            continue
        load = run.get("loadavg_1m")
        if isinstance(load, bool):
            continue
        if isinstance(load, (int, float)) and math.isfinite(load):
            loads.append(float(load))
    return loads


def launch_program(
    argv: list[str],
    *,
    readable: list[Path],
    stdin_path: Path | None,
    run_cwd: Path | None = None,
    timeout: float,
    cpu_seconds: int,
    jdk: Path | None,
    home: Path | None = None,
    cap: int = NOFIB_OUTPUT_CAP,
    sandbox_extra: tuple[str, ...] = (),
    extra_env: dict[str, str] | None = None,
) -> tuple[jvm_sandbox.Record, float]:
    """Run one program inside ``jvm_sandbox.launch``; return ``(record, ms)``.

    ``cap`` is the per-stream sandbox output ceiling
    (:py:data:`NOFIB_OUTPUT_CAP` by default, so the genuine
    ``reverse-complement`` fast workload fits untruncated).

    With ``run_cwd`` the program executes through a ``/bin/bash`` wrapper
    that first ``cd``s into the run directory (a fork-free shell builtin,
    so the sandbox's ``process-fork`` denial is untouched) and then
    ``exec``s the program, with ``stdin_path`` fed through an
    ``exec ... < file`` redirect (``launch`` owns the child stdin as
    ``/dev/null``). Callers pass a private seeded copy of the staged base
    (see :py:func:`seed_run_dir`) as ``run_cwd``: the copy keeps nofib's
    layout, so programs opening data by benchmark-relative paths
    (``expert``'s ``runtime_files/animals``) or echoing relative argv data
    paths into stdout (``mate``) behave exactly as under nofib, while
    program outputs written next to the inputs (``real/maillist``'s
    ``runtime_files/fast.tex``) land in the disposable copy. ``run_cwd``
    stays readable through the ``readable`` set; ``sandbox_extra`` carries
    caller-scoped profile additions (such as the run directory's
    ``file-write*`` allow, which is appended last so it wins over the
    deny-default for exactly that directory — network, fork, and every
    other denial are unchanged). The shell is the profile's allowed
    executable, every staged source joins the allowlisted ``readable``
    set, and an ``extra`` rule allowlists ``process-exec`` of exactly the
    wrapped program (the same privilege a direct launch grants its
    executable). ``/bin/sh`` is avoided: ``sandbox-exec`` fails its
    ``bash``-variant resolution for ``sh``. The child session is tracked in
    ``_ACTIVE_CHILD_PGIDS`` for the whole run.
    """
    env_extra: dict[str, str] | None = None
    if home is not None or extra_env:
        env_extra = {}
        if home is not None:
            env_extra["HOME"] = str(home)
        if extra_env:
            env_extra.update(extra_env)
    with _child_session_scope() as started:
        start_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
        if stdin_path is None and run_cwd is None:
            record = jvm_sandbox.launch(
                argv, readable=readable, timeout=timeout,
                cpu_seconds=cpu_seconds, jdk=jdk, started=started,
                env_extra=env_extra, cap=cap,
            )
        else:
            target = Path(argv[0])
            try:
                target_literal = str(target.resolve())
            except OSError:
                target_literal = str(target)
            steps: list[str] = []
            if run_cwd is not None:
                steps.append("cd " + shlex.quote(str(run_cwd)))
            steps.append('exec "$@"')
            command = " && ".join(steps)
            if stdin_path is not None:
                command += " < " + shlex.quote(str(stdin_path))
            wrapped = ["/bin/bash", "-c", command, "nofib-farm", *argv]
            read_set = list(readable)
            for extra_path in [Path(target_literal),
                               *([run_cwd] if run_cwd else []),
                               *([stdin_path] if stdin_path else [])]:
                try:
                    known = [p.resolve() if p.exists() else p for p in read_set]
                    probe = (extra_path.resolve()
                             if extra_path.exists() else extra_path)
                except OSError:
                    probe = extra_path
                if probe not in known:
                    read_set.append(extra_path)
            record = jvm_sandbox.launch(
                wrapped, readable=read_set, timeout=timeout,
                cpu_seconds=cpu_seconds, jdk=jdk, started=started,
                env_extra=env_extra, cap=cap,
                extra=(*sandbox_extra,
                       f'(allow process-exec (literal "{target_literal}"))',),
            )
        wall_ms = (time.clock_gettime_ns(time.CLOCK_MONOTONIC) - start_ns) / 1e6
    return record, wall_ms


def native_readable(binary: Path) -> list[Path]:
    """Sandbox inputs for a native binary: itself plus linked store dirs."""
    with _child_env_process_scope():
        return jvm_sandbox.native_inputs(binary)


def decide(
    native_status: int,
    native_ended: str | None,
    native_stdout: bytes,
    jvm_status: int,
    jvm_ended: str | None,
    jvm_stdout: bytes,
    golden: bytes | None,
) -> dict:
    """Verdict for one benchmark from its two sandboxed runs.

    ``status == 0 and ended is None`` is enforced for both sides: a nonzero
    exit or a reader-ended run (timeout or output cap) is a failure even when
    the captured stdout happens to match, and ``byte_identical`` is never
    true in that case (INV-TEST-002).
    """
    if native_ended is not None or native_status != 0:
        return {
            "ok": False,
            "status": "blocked: native-run-failed",
            "byte_identical": False,
            "golden_match": "n/a",
            "blocker": f"native-run-failed:status={native_status}:ended={native_ended}",
        }
    if jvm_ended is not None or jvm_status != 0:
        return {
            "ok": False,
            "status": "blocked: jvm-run-failed",
            "byte_identical": False,
            "golden_match": "n/a",
            "blocker": f"jvm-run-failed:status={jvm_status}:ended={jvm_ended}",
        }
    byte_identical = jvm_stdout == native_stdout
    if not byte_identical:
        offset = next(
            (index for index, pair in enumerate(zip(native_stdout, jvm_stdout))
             if pair[0] != pair[1]),
            min(len(native_stdout), len(jvm_stdout)),
        )
        return {
            "ok": False,
            "status": "blocked: stdout-mismatch",
            "byte_identical": False,
            "golden_match": "n/a",
            "blocker": f"stdout-mismatch:native={len(native_stdout)}B:"
                       f"jvm={len(jvm_stdout)}B:first-diff={offset}",
        }
    if golden is None:
        return {
            "ok": True,
            "status": OK_STATUS,
            "byte_identical": True,
            "golden_match": "n/a",
            "blocker": None,
        }
    if native_stdout != golden:
        return {
            "ok": False,
            "status": "blocked: golden-mismatch",
            "byte_identical": True,
            "golden_match": "fail",
            "blocker": f"golden-mismatch:stdout={len(native_stdout)}B:"
                       f"golden={len(golden)}B",
        }
    return {
        "ok": True,
        "status": OK_STATUS,
        "byte_identical": True,
        "golden_match": "pass",
        "blocker": None,
    }


def _median(values: list[float]) -> float | None:
    if not values:
        return None
    ordered = sorted(values)
    mid = len(ordered) // 2
    if len(ordered) % 2:
        return ordered[mid]
    return (ordered[mid - 1] + ordered[mid]) / 2


def _successful_ms(runs: list[dict]) -> list[float]:
    """Wall times of runs that actually succeeded (INV-TEST-002).

    Only ``status == 0 and ended is None`` runs contribute to runtime
    medians; failed or timed-out forks are never averaged in.
    """
    return [
        run["wall_ms"]
        for run in runs
        if "wall_ms" in run
        and run.get("status") == 0
        and run.get("ended") is None
    ]


#: GHC ``+RTS -s`` elapsed-time line, e.g. ``(  0.013s elapsed)``.
#: Parenthesised so unrelated ``elapsed`` words in program stderr never
#: match; the LAST match wins (a program echoing an RTS-looking line
#: cannot shadow the genuine trailer the RTS prints at exit).
_RTS_ELAPSED_RE = re.compile(rb"\(\s*([0-9]+(?:\.[0-9]+)?)s elapsed\)")

#: Inner-timer marker: ``NOFIB_INNER_NS=<ns>`` on stderr, emitted by
#: ``ghcjvm.rts.JarMain`` itself when ``-Dghcjvm.innerTimer=true`` (or the
#: ``GHC_JVM_INNER_TIMER_STDERR=1`` fallback) — never a ``-javaagent:``,
#: so HotSpot ``-XX:AOTCache`` stays fingerprint-clean. Full-line grammar:
#: ``JarMain`` prints the marker via ``println`` on its own line, so a
#: prefixed/suffixed lookalike (program echo, VM warning text) never parses.
_AGENT_INNER_RE = re.compile(rb"^NOFIB_INNER_NS=(\d+)\s*$", re.MULTILINE)


def parse_rts_inner_ms(stderr: bytes | None) -> float | None:
    """Inner native milliseconds from GHC ``+RTS -s`` stderr (None when absent).

    The RTS prints ``Total time ... ( Xs elapsed)`` to stderr at exit,
    measured from RTS startup: sandbox-exec + bash + AMFI/dyld time is
    excluded while every millisecond of Haskell execution is included.
    """
    if not stderr:
        return None
    matches = _RTS_ELAPSED_RE.findall(stderr)
    if not matches:
        return None
    try:
        return float(matches[-1]) * 1000.0
    except (ValueError, OverflowError):
        return None


def parse_agent_inner_ms(stderr: bytes | None) -> float | None:
    """Inner JVM milliseconds from the ``NOFIB_INNER_NS`` marker.

    The marker is printed to stderr by ``ghcjvm.rts.JarMain`` itself when
    ``-Dghcjvm.innerTimer=true`` (no javaagent); absent/malformed markers
    degrade to None so the external wall clock stays authoritative.
    """
    if not stderr:
        return None
    matches = _AGENT_INNER_RE.findall(stderr)
    if not matches:
        return None
    try:
        return int(matches[-1]) / 1e6
    except (ValueError, OverflowError):
        return None


def extract_inner_ms(stderr: bytes | None, kind: str) -> float | None:
    """Parse one sandboxed run's stderr for its inner runtime (pure).

    ``kind`` is ``"rts"`` (native GHC stats) or ``"agent"`` (JVM JarMain
    ``NOFIB_INNER_NS`` marker); unknown kinds refuse loudly so a miswired
    side cannot silently report the other side's clock.
    """
    if kind == "rts":
        return parse_rts_inner_ms(stderr)
    if kind == "agent":
        return parse_agent_inner_ms(stderr)
    raise ValueError(f"unknown inner-timing kind: {kind!r}")


def native_argv_with_inner(argv: list[str]) -> list[str]:
    """Copy of a native launch argv with RTS elapsed-time reporting on.

    Merges ``-s`` into the trailing ``+RTS ... -RTS`` block when the argv
    already carries one, else appends a fresh block. The flag only adds
    an stderr trailer at exit; program stdout (the byte-exact oracle) is
    untouched, and the RTS consumes the block invisibly to ``getArgs``.
    """
    out = list(argv)
    if "-RTS" in out:
        idx = len(out) - 1 - out[::-1].index("-RTS")
        out[idx:idx] = ["-s"]
    else:
        out += ["+RTS", "-s", "-RTS"]
    return out


#: JarMain inner-timer system property: enables the in-JVM
#: ``NOFIB_INNER_NS`` stderr marker without any ``-javaagent:`` flag, so
#: HotSpot ``-XX:AOTCache`` stays 100% active (zero JVMTI/classpath
#: fingerprint change). Spliced behind the java launcher on every JVM fork.
INNER_TIMER_PROPERTY = "-Dghcjvm.innerTimer=true"


def with_inner_timer_argv(argv: list[str]) -> list[str]:
    """Splice ``-Dghcjvm.innerTimer=true`` behind the java launcher (pure).

    A plain system property — never ``-javaagent:`` — so the
    ``-XX:AOTCache`` shared-cache fingerprint is untouched while
    ``ghcjvm.rts.JarMain`` still prints exactly one stderr marker line at
    exit; program stdout stays byte-identical. Refuses loudly on an empty
    argv instead of emitting a malformed launch.
    """
    if not argv:
        raise ValueError("with_inner_timer_argv refuses empty argv")
    out = list(argv)
    if INNER_TIMER_PROPERTY in out:
        return out
    return [out[0], INNER_TIMER_PROPERTY, *out[1:]]


def _successful_inner_ms(runs: list[dict]) -> list[float]:
    """Inner times of runs that succeeded AND reported an inner marker.

    Mirrors :py:func:`_successful_ms` (INV-TEST-002): failed forks are
    never averaged in, and a fork whose stderr marker is missing (killed
    run, truncated stderr) contributes nothing instead of a fabricated zero.
    """
    out: list[float] = []
    for run in runs:
        if run.get("status") != 0 or run.get("ended") is not None:
            continue
        val = run.get("inner_ms")
        if (
            isinstance(val, (int, float))
            and not isinstance(val, bool)
            and math.isfinite(val)
        ):
            out.append(float(val))
    return out


def _percentileordered(values: list[float], frac: float) -> float | None:
    """Nearest-rank percentile over a non-empty sorted sample (pure)."""
    if not values:
        return None
    ordered = sorted(values)
    rank = max(1, min(len(ordered), math.ceil(frac * len(ordered))))
    return ordered[rank - 1]


def summarize_inner(records: list[dict]) -> dict:
    """Campaign inner-ratio summary over ``ok`` records (pure).

    ``inner_geomean_ratio`` is the geometric mean of per-benchmark
    ``inner_ratio_jvm_native`` (canonical; legacy ``inner_ratio`` accepted
    as a fallback for older payloads) — the JIT warmup curve without the
    sandbox/AMFI floor; ``inner_p50``/``inner_p90`` are nearest-rank
    percentiles. Empty when no passing record carries an inner ratio
    (e.g. agent unavailable): callers record the shape regardless so
    JSON/consumer schemas are stable across campaigns.
    """

    def _record_inner_ratio(record: dict) -> object:
        value = record.get("inner_ratio_jvm_native")
        if value is None:
            value = record.get("inner_ratio")
        return value

    ratios = [
        float(_record_inner_ratio(record))
        for record in records
        if record.get("ok") is True
        and isinstance(_record_inner_ratio(record), (int, float))
        and not isinstance(_record_inner_ratio(record), bool)
        and math.isfinite(float(_record_inner_ratio(record)))
        and float(_record_inner_ratio(record)) > 0
    ]
    if not ratios:
        return {
            "benchmarks": 0,
            "inner_geomean_ratio": None,
            "inner_p50": None,
            "inner_p90": None,
        }
    geomean = math.exp(
        sum(math.log(ratio) for ratio in ratios) / len(ratios)
    )
    return {
        "benchmarks": len(ratios),
        "inner_geomean_ratio": geomean,
        "inner_p50": _percentileordered(ratios, 0.50),
        "inner_p90": _percentileordered(ratios, 0.90),
    }


def _startup_ms(wall_ms: object, inner_ms: object) -> float | None:
    """JVM/native startup overhead: ``max(0.0, wall - inner)`` (pure).

    Both inputs must be positive finite medians; anything else (including
    a missing inner marker) degrades to None, never to zero or a
    fabricated negative (INV-TEST-002). ``max`` clamps timer skew so a
    marginally-larger inner marker never reports negative startup.
    """
    for value in (wall_ms, inner_ms):
        if (
            isinstance(value, bool)
            or not isinstance(value, (int, float))
            or not math.isfinite(float(value))
            or float(value) <= 0
        ):
            return None
    return max(0.0, float(wall_ms) - float(inner_ms))


def build_suite_aot_block(
    aot_cache: object,
    train_ms: object,
    wall_start_s: object,
    mode: str,
) -> dict:
    """Top-level ``"aot"`` telemetry block (pure, never raises).

    Strictly OUTSIDE benchmark execution timings: ``aot_train_ms`` is the
    one-time shared-cache training/preparation elapsed, ``aot_cache_bytes``
    the on-disk cache size, ``aot_cache_hit`` whether the cache was reused
    pre-existing (mtime predates ``wall_start_s``) rather than trained this
    campaign, and ``aot_mode`` one of ``"full"`` / ``"core-slim"`` /
    ``"disabled"``. Malformed inputs degrade to honest ``None``/``False``,
    never to fabricated numbers (INV-TEST-002).
    """
    try:
        train_value = float(train_ms)
        if not math.isfinite(train_value) or train_value < 0:
            train_value = None
    except (TypeError, ValueError):
        train_value = None
    cache_bytes: int | None = None
    cache_hit = False
    try:
        if aot_cache is not None:
            probe = Path(str(aot_cache))
            if probe.is_file():
                cache_bytes = probe.stat().st_size
                if isinstance(wall_start_s, (int, float)) and math.isfinite(
                    wall_start_s
                ):
                    cache_hit = (
                        probe.stat().st_mtime < float(wall_start_s)
                    )
    except (OSError, ValueError):
        cache_bytes = None
        cache_hit = False
    return {
        "aot_train_ms": train_value,
        "aot_cache_bytes": cache_bytes,
        "aot_cache_hit": bool(cache_hit),
        "aot_mode": str(mode),
    }


def aot_variant_for_jvm(variant: str) -> str:
    """Map a ``--jvm`` choice to the ``suite_aot_state`` variant.

    ``suite_aot_state`` gates on ``leyden_aot_supported`` (which probes the
    Leyden record CLI, so GraalVM 25+ maps the shared cache exactly like
    Temurin); only the spelling differs. Unknown variants refuse loudly
    instead of silently running uncached.
    """
    if variant == "temurin":
        return "temurin"
    if variant == "graal":
        return "graalvm"
    raise ValueError(f"unknown JVM variant: {variant!r}")


def resolve_suite_aot(
    *,
    java: str,
    variant: str,
    extra_jvm_flags: list[str] | None = None,
    disabled: bool = False,
) -> tuple:
    """Shared Leyden cache triple for a nofib campaign (never raises).

    ``suite_aot_state`` decides via ``leyden_aot_supported`` on both
    Temurin 25 and GraalVM 25+; ``--no-aot-cache``/``GHC_JVM_NO_AOT``/
    ``-Dghcjvm.aot=false``/explicit ``-XX:AOT*`` still force the plain
    ``-jar`` fallback (INV-COMP-003: provenance records the outcome).
    """
    # The legacy boot-archive refresh is a legacy-lane dependency
    # only: the production exe:ghc lane ships its own boot jar and
    # must never touch (or auto-refresh) the legacy archive, so a
    # stale legacy cache can neither block nor masquerade as fresh.
    _boot_state: dict = {}
    if not exe_ghc_enabled(_USE_EXE_GHC):
        _boot_state = ensure_fresh_boot_archive(
            build_root=BUILD_ROOT,
            source_repo=SOURCE_REPO,
            auto_refresh=True,
        )
    if _boot_state.get("status") == "refreshed":
        print(
            "run_nofib: auto-refreshed stale boot-archive "
            f"({_boot_state.get('boot_archive_compiler_rts_sha256')})",
            flush=True,
        )
    return suite_aot_state(
        java=java, variant=aot_variant_for_jvm(variant),
        extra_jvm_flags=extra_jvm_flags, disabled=disabled,
    )


def evaluate_verdict(
    *,
    native_runs: list[dict],
    jvm_runs: list[dict],
    forks: int,
    native_stdout: bytes,
    jvm_stdout: bytes,
    golden: bytes | None,
) -> dict:
    """Fork-complete verdict over every sandboxed run pair.

    Requires ``len(native_runs) == forks`` and ``len(jvm_runs) == forks``
    with ``status == 0 and ended is None`` on EVERY fork, every fork's
    ``(stdout_bytes, stdout_sha256)`` equal to the native fork-0 pair
    (deterministic across forks and byte-identical between native and JVM
    on every fork), and golden agreement on the fork-0 bytes via
    :py:func:`decide`. A failed, missing, or divergent fork is never
    ``ok (byte-identical)``.
    """
    if len(native_runs) != forks or len(jvm_runs) != forks:
        return {
            "ok": False,
            "status": "blocked: incomplete-forks",
            "byte_identical": False,
            "golden_match": "n/a",
            "blocker": (f"incomplete-forks:expected={forks}:"
                        f"native={len(native_runs)}:jvm={len(jvm_runs)}"),
        }
    for side, runs in (("native", native_runs), ("jvm", jvm_runs)):
        for run in runs:
            if run.get("error") is not None or "wall_ms" not in run:
                return {
                    "ok": False,
                    "status": f"blocked: {side}-run-failed",
                    "byte_identical": False,
                    "golden_match": "n/a",
                    "blocker": (f"{side}-run-failed:"
                                f"fork={run.get('fork')}:"
                                f"{run.get('error', 'no result')}"),
                }
            if run.get("status") != 0 or run.get("ended") is not None:
                return {
                    "ok": False,
                    "status": f"blocked: {side}-run-failed",
                    "byte_identical": False,
                    "golden_match": "n/a",
                    "blocker": (f"{side}-run-failed:"
                                f"fork={run.get('fork')}:"
                                f"status={run.get('status')}:"
                                f"ended={run.get('ended')}"),
                }
    expected = (native_runs[0]["stdout_bytes"],
                native_runs[0].get("stdout_sha256"))
    for side, runs in (("native", native_runs), ("jvm", jvm_runs)):
        for run in runs:
            actual = (run["stdout_bytes"], run.get("stdout_sha256"))
            if actual != expected:
                return {
                    "ok": False,
                    "status": "blocked: stdout-mismatch",
                    "byte_identical": False,
                    "golden_match": "n/a",
                    "blocker": (f"stdout-mismatch:{side}:"
                                f"fork={run.get('fork')}:"
                                f"expected={expected[0]}B:"
                                f"actual={actual[0]}B"),
                }
    return decide(
        native_runs[0]["status"], native_runs[0]["ended"], native_stdout,
        jvm_runs[0]["status"], jvm_runs[0]["ended"], jvm_stdout,
        golden,
    )


def run_benchmark(
    bench: NofibBenchmark,
    *,
    speed: str,
    forks: int,
    warmup_forks: int = 0,
    ghc: str,
    java: str,
    jdk: Path | None,
    driver: FullBackendDriver | dict | None,
    work_root: Path,
    home: Path,
    run_timeout: float,
    compile_timeout: float,
    jvm_extra_flags: list[str] | None = None,
    frontend_cotune: bool | None = None,
    aot: tuple | None = None,
    keep_work: bool = False,
    canary_state: dict | None = None,
) -> dict:
    """Compile and run one benchmark natively and on the JVM; verdict included.

    ``driver`` is a ``FullBackendDriver``, a restartable holder dict, or
    None (JVM side recorded as missing-prerequisite). ``aot`` is the
    ``suite_aot_state`` triple ``(helper, shared_jar, aot_path)`` (or None):
    when the shared cache is usable, JVM forks launch with
    ``-XX:AOTCache`` on the appended ``-cp`` prefix instead of ``-jar``.
    Every JVM fork (cached or plain) splices ``-Dghcjvm.innerTimer=true``
    — never ``-javaagent:`` — for the stderr ``NOFIB_INNER_NS`` marker,
    and native forks add ``+RTS -s`` for the RTS elapsed trailer, so every
    timed row carries ``inner_ms``
    measured inside the sandbox (stdout untouched). When ``keep_work``
    is False (default), the heavy per-benchmark ``build`` and ``runs``
    subdirectories are removed before returning; the staged tree, the
    JSON report record, and the shared AOT cache (which lives outside
    the benchmark work dir) are never touched."""
    stem = bench.directory.name
    mode, args = resolve_speed_args(bench.make, speed)
    prog_args, rts_args = split_rts_args(bench.make.get("prog_args", []))
    golden_path = golden_for(bench.directory, stem, speed)
    stdin_path = stdin_for(bench.directory, stem, speed, bench.make)
    golden_bytes = golden_path.read_bytes() if golden_path else None

    bench_work = work_root / bench.category / bench.name.replace("/", "_")
    stage_dir = bench_work / "stage"
    build_dir = bench_work / "build"
    runs_dir = bench_work / "runs"
    for path in (stage_dir, build_dir, runs_dir):
        if path.exists():
            shutil.rmtree(path, ignore_errors=True)
        path.mkdir(parents=True, exist_ok=True)
    plan = stage_benchmark(
        bench, stage_dir, group=is_group_child(bench))
    bench_id = f"{bench.category}/{bench.name}"
    # Vendored Hackage sources for SRC_DEPS benchmarks (secretary /
    # smallpt / ben-raytrace): the same `-i` roots feed both compilers,
    # so native `--make` chasing and the frontend invocation resolve the
    # identical vendored modules. Benchmarks without deps stage nothing
    # and compile exactly as before.
    dep_staged = stage_nofib_deps(
        bench_id, plan, ghc, compile_timeout)
    lang_flags, needs_nplusk, needs_xcpp = language_flags(plan, bench.make.get("text", ""))
    needs_xcpp = needs_xcpp or dep_staged["needs_xcpp"]
    if dep_staged["needs_xcpp"] and "-XCPP" not in lang_flags:
        lang_flags = [*lang_flags, "-XCPP"]
    hc_opts = strip_dep_packages(
        list(bench.make.get("hc_opts", [])), dep_staged["units"])
    hc_compiler_opts, hc_rts_opts = split_hc_opts(hc_opts)
    staged_stdin = None
    if stdin_path is not None:
        staged_stdin = plan["base"] / stdin_path.name
    # Makefile-required stdin (INPUT_FILE / boot targets / redirections):
    # generate it in staging, else the benchmark is missing-input and must
    # never run with empty stdin (a 0-byte false pass).
    stdin_blocker: str | None = None
    required_name = required_stdin_name(stem, bench.make, speed)
    generated_golden_name: str | None = None
    generated_stdin_size: int | None = None
    if stdin_path is None and required_name is not None:
        staged_gen, reference, gen_size = generate_required_stdin(
            bench, required_name, speed, plan["base"], work_root, ghc,
            compile_timeout,
        )
        if staged_gen is not None:
            staged_stdin = staged_gen
            generated_stdin_size = gen_size
            if golden_bytes is None and reference is not None:
                golden_bytes = reference
                generated_golden_name = f"{stem}.stdout (generated from template)"
        else:
            stdin_blocker = (
                f"missing-input:{required_name}:declared by Makefile "
                f"(INPUT_FILE/boot/stdin) but absent and not generatable"
            )

    frontend_opt = frontend_opt_for(bench_id)
    jvm_heap = jvm_heap_for(bench_id)
    # Validated extras + heap slot shared by the plain -jar argv and the
    # shared-cache -cp argv (computed once so every fork launches alike).
    _validated_extra = validate_jvm_extra_flags(list(jvm_extra_flags or []))
    _heap_override = _jvm_extra_heap_override(_validated_extra)
    _cached_jvm_flags = [
        *jvm_ergonomics_flags(_validated_extra),
        *_validated_extra,
        *([] if _heap_override is not None else [jvm_heap]),
    ]
    # Shared-cache triple (unbound-safe: provenance below reads these even
    # when compilation never produced a runnable program JAR).
    aot_helper, aot_shared, aot_path = (
        aot if aot is not None else (None, None, None))
    if exe_ghc_enabled(_USE_EXE_GHC):
        # The unified compiler packages the standalone RTS/boot/manifest
        # into the program jar, so exe:ghc jars execute via plain
        # ``java -jar`` only -- never the shared-cache ``-cp``/JarMain
        # launch (which would need the boot archive back on the
        # classpath). Nulling the triple makes every JVM fork below
        # (warmup, timed, canary) take the plain ``-jar`` argv.
        aot_helper, aot_shared, aot_path = (None, None, None)
    record: dict = {
        "benchmark": bench.name,
        "category": bench.category,
        "mode": mode,
        "speed": speed,
        "args": args,
        "prog_args": prog_args,
        "rts_args": rts_args,
        "frontend_opt": frontend_opt,
        "frontend_cotune": frontend_cotune_enabled(frontend_cotune, frontend_opt),
        "jvm_heap": jvm_heap,
        "golden": golden_path.name if golden_path else generated_golden_name,
        "stdin": stdin_path.name if stdin_path is not None else (
            required_name if staged_stdin is not None else None),
        "required_stdin": required_name,
        "generated_stdin_size": generated_stdin_size,
        "src_files": sorted(path.name for path in plan["hs_files"]),
        "c_files": sorted(path.name for path in plan["c_files"]),
        "data_files": plan["data"],
        "lhs_unlit": sorted(path.name for path in plan["lhs_unlit"].values()),
        "staged_dep_sources": sorted(
            str(root) for root in dep_staged["roots"]),
        "stripped_dep_packages": sorted(set(dep_staged["units"])),
        "dep_staging_note": dep_staged["note"],
        "extra_ghc_flags": lang_flags + hc_opts,
        "native_ghc_flags": lang_flags + hc_opts,
        "jvm_frontend_flags": lang_flags + hc_compiler_opts,
        "withheld_rts_hc_opts": hc_rts_opts,
        "needs_nplusk": needs_nplusk,
        "needs_xcpp": needs_xcpp,
    }
    record["output_cap_bytes"] = None

    # Workload-proportional output ceiling: programs with staged stdin
    # echo (or expand) it, so the per-stream run ceiling scales with the
    # staged input instead of truncating genuine large workloads (norm
    # ``reverse-complement`` echoes ~510 MB against a 64 MB default).
    # ``max()`` keeps the default for tiny inputs, so every benchmark
    # without staged stdin — and every fast workload under 32 MB —
    # launches exactly as before.
    output_cap = run_output_cap(staged_stdin)
    record["output_cap_bytes"] = output_cap

    out_bin = build_dir / "program_native"
    native_compile = compile_native(
        ghc, plan, lang_flags, hc_opts, out_bin, build_dir / "native-obj",
        compile_timeout,
    )
    record["native_compile"] = native_compile

    out_jar = build_dir / "program.jar"
    jvm_compile = compile_jvm(
        driver, f"{bench.category}/{bench.name}", plan, lang_flags,
        build_dir, out_jar, compile_timeout, hc_opts,
        frontend_cotune=frontend_cotune,
    )
    record["jvm_compile"] = jvm_compile

    native_runs: list[dict] = []
    jvm_runs: list[dict] = []
    run_argv = [*args, *prog_args]
    farm = farm_entries(plan)
    record["data_farm"] = [entry.name for entry in farm]
    # Program-named staged inputs (``sorting``'s ``Main.hs``): argv tokens
    # resolving to staged files join the farm condition, so the seeded run
    # directories below carry the byte-identical input both sides open.
    argv_inputs = argv_staged_inputs(run_argv, plan["base"])
    record["argv_inputs"] = argv_inputs
    # Private writable run directories (one per side and fork): seeded
    # copies of the staged base, so relative data paths resolve exactly as
    # under nofib while program outputs written next to the inputs
    # (maillist's ``runtime_files/fast.tex``) succeed inside the sandbox
    # instead of hitting the read-only staged tree. The native run and the
    # JVM run of the same fork use distinct directories
    # (``run-native-<fork>`` vs ``run-jvm-<fork>``), so native execution
    # state can never leak into JVM execution. The staged tree itself is
    # never the run cwd, so forks and sides cannot pollute each other.
    native_run_dirs: list[Path] = []
    jvm_run_dirs: list[Path] = []
    if farm or staged_stdin is not None or argv_inputs:
        for fork_seed in range(forks):
            native_run_dirs.append(
                seed_run_dir(plan, runs_dir / f"run-native-{fork_seed}"))
            jvm_run_dirs.append(
                seed_run_dir(plan, runs_dir / f"run-jvm-{fork_seed}"))
    record["run_cwd"] = (
        "staged" if (native_run_dirs or jvm_run_dirs) else "sandbox-work")
    native_ok = (
        native_compile.get("status") == "ok" and out_bin.is_file()
    )
    jvm_ok = jvm_compile.get("status") == "ok" and out_jar.is_file()
    native_readable_list: list | None = None
    if native_ok and stdin_blocker is None:
        try:
            native_readable_list = native_readable(out_bin)
        except Exception as exc:  # noqa: BLE001
            native_readable_list = []
            native_runs.append({"fork": 0, "error": f"native-inputs failed: {exc}"})
        for extra_input in [*plan["roots"], *([staged_stdin] if staged_stdin else [])]:
            if extra_input not in native_readable_list:
                native_readable_list = [*native_readable_list, extra_input]
    jvm_readable_list: list | None = None
    if jvm_ok and stdin_blocker is None:
        jvm_readable_list = [out_jar, *plan["roots"]]
        if staged_stdin is not None:
            jvm_readable_list.append(staged_stdin)
        # Shared-cache -cp launches read the shared JAR and the .aot file
        # from outside the program JAR: allowlist both for the sandbox.
        for aot_input in (aot_shared, aot_path):
            if aot_input is not None:
                probe = Path(aot_input)
                if probe not in jvm_readable_list:
                    jvm_readable_list.append(probe)
    # ABBA fork interleaving: even forks run native-then-JVM, odd forks run
    # JVM-then-native, so a transient host spike biases no side
    # systematically. Sandbox limits, exit-code checks, the byte-exact
    # oracle (evaluate_verdict pairs by fork slot), and medians (which still
    # require every fork of each side to succeed) are unchanged: only the
    # execution order differs.
    native_failed = bool(native_runs)
    jvm_failed = False
    # W26B untimed warmup forks: when ``warmup_forks > 0``, execute that
    # many extra launches per side BEFORE the timed forks and discard
    # their output (macOS AMFI first-exec Mach-O scan noise lands on a
    # warmup fork instead of timed fork 0). Warmup launches never touch
    # ``native_runs``/``jvm_runs`` (verdict pairs and medians still cover
    # exactly ``forks`` timed forks per side), never touch the fork-0
    # stdout capture, and never fail the benchmark: errors are recorded
    # diagnostically in ``record["warmup_errors"]``. The argv, sandbox,
    # and cwd construction mirrors the timed loop below verbatim, except
    # the inner-timing markers (``+RTS -s``, ``-Dghcjvm.innerTimer=true``)
    # which apply to timed forks only — warmup output is discarded either way.
    # Default 0 keeps every existing gate byte-identical (INV-TEST-001).
    record["warmup_forks"] = warmup_forks
    warmup_errors: list[str] = []
    if warmup_forks > 0 and stdin_blocker is None:
        warmup_native_dirs: list = []
        warmup_jvm_dirs: list = []
        if farm or staged_stdin is not None or argv_inputs:
            for warm_seed in range(warmup_forks):
                warmup_native_dirs.append(
                    seed_run_dir(plan, runs_dir / f"run-warmup-native-{warm_seed}"))
                warmup_jvm_dirs.append(
                    seed_run_dir(plan, runs_dir / f"run-warmup-jvm-{warm_seed}"))
        else:
            warmup_native_dirs = [None] * warmup_forks
            warmup_jvm_dirs = [None] * warmup_forks
        for wfork in range(warmup_forks):
            if native_readable_list is not None and not native_failed:
                try:
                    warm_argv = [str(out_bin),
                                 *rts_args_for_native(run_argv, rts_args)]
                    warm_cwd = warmup_native_dirs[wfork]
                    launch_program(
                        warm_argv, readable=native_readable_list,
                        stdin_path=staged_stdin,
                        run_cwd=warm_cwd, timeout=run_timeout,
                        cpu_seconds=int(run_timeout), jdk=None, home=home,
                        cap=output_cap,
                        sandbox_extra=(
                            (f'(allow file-write* (subpath "{warm_cwd}"))',)
                            if warm_cwd is not None else ()),
                    )
                except Exception as exc:  # noqa: BLE001
                    warmup_errors.append(f"native-warmup-{wfork}:{exc}")
            if jvm_readable_list is not None and not jvm_failed:
                try:
                    warm_cached = aot_program_argv(
                        aot_helper, java=java,
                        shared_jar=aot_shared, program_jar=out_jar,
                        aot_path=aot_path,
                        jvm_flags=_cached_jvm_flags,
                        profile_flags=jvm_profile_defines("native"),
                        program_args=run_argv, tmpdir="{work}",
                    )
                    if warm_cached is not None:
                        warm_argv = warm_cached
                    else:
                        warm_argv = [
                            *jvm_argv(
                                java, out_jar, jvm_heap,
                                jvm_extra_flags=jvm_extra_flags,
                            ),
                            *run_argv,
                        ]
                    warm_cwd = warmup_jvm_dirs[wfork]
                    launch_program(
                        warm_argv, readable=jvm_readable_list,
                        stdin_path=staged_stdin,
                        run_cwd=warm_cwd, timeout=run_timeout,
                        cpu_seconds=jvm_cpu_seconds(run_timeout),
                        jdk=jdk, home=home, cap=output_cap,
                        sandbox_extra=(
                            (f'(allow file-write* (subpath "{warm_cwd}"))',)
                            if warm_cwd is not None else ()),
                    )
                except Exception as exc:  # noqa: BLE001
                    warmup_errors.append(f"jvm-warmup-{wfork}:{exc}")
    record["warmup_errors"] = warmup_errors
    # Adaptive output-ceiling escalation (general: no benchmark names,
    # no sizes read from any Makefile). A genuine workload larger than
    # the per-stream ceiling ends runs with ``ended == 'output cap'``
    # on the side that emits it (norm ``fasta`` emits ~76 MB against
    # the 64 MB default, identically on both sides). When any timed
    # fork ends that way, double the ceiling (bounded by
    # ``ADAPTIVE_OUTPUT_CAP_MAX``) and rerun the timed forks, so the
    # byte-identity and golden verdicts below still compare complete
    # outputs. Benchmarks that fit the ceiling never rerun: their
    # rows, stdout, and recorded ceiling are exactly a single pass.
    cap_escalations = 0
    while True:
        for fork in range(forks):
            for side in fork_runtime_order(("native", "jvm"), fork):
                if side == "native":
                    if native_readable_list is None or native_failed:
                        continue
                    argv = native_argv_with_inner(
                        [str(out_bin), *rts_args_for_native(run_argv, rts_args)])
                    try:
                        fork_cwd = native_run_dirs[fork] if native_run_dirs else None
                        fork_extra = (
                            (f'(allow file-write* (subpath "{fork_cwd}"))',)
                            if fork_cwd is not None else ()
                        )
                        rec, wall_ms = launch_program(
                            argv, readable=native_readable_list,
                            stdin_path=staged_stdin,
                            run_cwd=fork_cwd, timeout=run_timeout,
                            cpu_seconds=int(run_timeout), jdk=None, home=home,
                            cap=output_cap,
                            sandbox_extra=fork_extra,
                        )
                        native_runs.append({
                            "fork": fork, "status": rec.status, "ended": rec.ended,
                            "wall_ms": wall_ms,
                            "inner_ms": extract_inner_ms(rec.stderr, "rts"),
                            "stdout_bytes": len(rec.stdout),
                            "stdout_sha256": hashlib.sha256(rec.stdout).hexdigest(),
                            "stderr_tail": rec.stderr.decode("utf-8", "replace")[-500:],
                        })
                        if fork == 0:
                            record["native_stdout_bytes"] = len(rec.stdout)
                            record["_native_stdout"] = rec.stdout
                    except Exception as exc:  # noqa: BLE001
                        native_runs.append({"fork": fork, "error": str(exc)})
                        native_failed = True
                else:
                    if jvm_readable_list is None or jvm_failed:
                        continue
                    # Default shared Leyden cache (Temurin 25 and GraalVM 25+
                    # via leyden_aot_supported): map the content-hashed
                    # RTS+boot-archive .aot on the appended -cp prefix; fall
                    # back to the plain -jar launch when the suite resolved no
                    # cache (opt-outs, pre-25 GraalVM, missing inputs).
                    cached_argv = aot_program_argv(
                        aot_helper, java=java,
                        shared_jar=aot_shared, program_jar=out_jar,
                        aot_path=aot_path,
                        jvm_flags=_cached_jvm_flags,
                        profile_flags=jvm_profile_defines("native"),
                        program_args=run_argv, tmpdir="{work}",
                    )
                    if cached_argv is not None:
                        argv = cached_argv
                    else:
                        argv = [
                            *jvm_argv(
                                java, out_jar, jvm_heap,
                                jvm_extra_flags=jvm_extra_flags,
                            ),
                            *run_argv,
                        ]
                    # Zero-javaagent inner timer: `-Dghcjvm.innerTimer=true`
                    # enables JarMain's own NOFIB_INNER_NS stderr marker with
                    # zero JVMTI/classpath fingerprint change, so the Leyden
                    # -XX:AOTCache stays 100% active on cached AND plain
                    # launches (a -javaagent would implicitly add module
                    # java.instrument, invalidating JDK 25 AOT caches and
                    # breaking the byte-identical oracle).
                    argv = with_inner_timer_argv(argv)
                    try:
                        fork_cwd = jvm_run_dirs[fork] if jvm_run_dirs else None
                        fork_extra = (
                            (f'(allow file-write* (subpath "{fork_cwd}"))',)
                            if fork_cwd is not None else ()
                        )
                        rec, wall_ms = launch_program(
                            argv, readable=jvm_readable_list,
                            stdin_path=staged_stdin,
                            run_cwd=fork_cwd, timeout=run_timeout,
                            cpu_seconds=jvm_cpu_seconds(run_timeout),
                            jdk=jdk, home=home, cap=output_cap,
                            sandbox_extra=fork_extra,
                            extra_env={"GHC_JVM_INNER_TIMER_STDERR": "1"},
                        )
                        jvm_runs.append({
                            "fork": fork, "status": rec.status, "ended": rec.ended,
                            "wall_ms": wall_ms,
                            "inner_ms": extract_inner_ms(rec.stderr, "agent"),
                            "stdout_bytes": len(rec.stdout),
                            "stdout_sha256": hashlib.sha256(rec.stdout).hexdigest(),
                            "stderr_tail": rec.stderr.decode("utf-8", "replace")[-500:],
                        })
                        if fork == 0:
                            record["jvm_stdout_bytes"] = len(rec.stdout)
                            record["_jvm_stdout"] = rec.stdout
                    except Exception as exc:  # noqa: BLE001
                        jvm_runs.append({"fork": fork, "error": str(exc)})
                        jvm_failed = True
            # One host-load reading per fork, stamped on both sides' rows.
            load = host_loadavg_1m()
            for row in (*native_runs, *jvm_runs):
                if row.get("fork") == fork:
                    row["loadavg_1m"] = load
        cap_hit = any(row.get("ended") == "output cap"
                      for row in (*native_runs, *jvm_runs))
        if not cap_hit or output_cap >= ADAPTIVE_OUTPUT_CAP_MAX:
            break
        output_cap = min(ADAPTIVE_OUTPUT_CAP_MAX, output_cap * 2)
        cap_escalations += 1
        # Preserve launch/input error rows (pre-loop readable failures
        # and mid-loop launch exceptions) so the rerun never drops a
        # recorded failure; successful timed rows are rerun fresh. The
        # flags recompute exactly as before the loop (``bool(rows)``).
        native_runs = [row for row in native_runs if "error" in row]
        jvm_runs = [row for row in jvm_runs if "error" in row]
        native_failed = bool(native_runs)
        jvm_failed = bool(jvm_runs)
        for stale_key in ("native_stdout_bytes", "jvm_stdout_bytes",
                          "_native_stdout", "_jvm_stdout"):
            record.pop(stale_key, None)
    record["output_cap_bytes"] = output_cap
    record["output_cap_escalations"] = cap_escalations
    record["native_runs"] = native_runs
    record["jvm_runs"] = jvm_runs
    record_loads = _fork_load_values(native_runs) + _fork_load_values(jvm_runs)
    record_max_load = max(record_loads) if record_loads else None
    record["max_loadavg_1m"] = record_max_load
    record_ncpu = os.cpu_count()
    record["noisy_host"] = bool(
        record_max_load is not None and isinstance(record_ncpu, int)
        and record_ncpu > 0 and record_max_load > record_ncpu
    )

    def _run_nofib_seed_canary(
        primary_args: Sequence[str], alternate_argv: Sequence[str],
    ) -> bool:
        """Run both sides under primary + alternate argv; canary verdict.

        Re-executes the already-compiled native binary and JVM program
        under the campaign's primary combined ``[*args, *prog_args]``
        CLI argv and the alternate numeric argv (identical program argv
        on both sides; only the launcher prefix differs), then checks
        JVM/native agreement plus seed-sensitivity via
        :func:`verify_two_seed_canary`. Never raises (any failure fails
        closed to False).
        """
        primary = [str(token) for token in primary_args]
        alternate = [str(token) for token in alternate_argv]
        seed_argvs = [primary, alternate]

        def _launch(side: str, suffix: list[str]) -> bytes | None:
            # ``primary_args``/``alternate_argv`` already carry the full
            # combined ``[*args, *prog_args]`` CLI vector, so the launch
            # tail is exactly the seed argv (never ``[*args, *seed_argv]``,
            # which would duplicate ``args``).
            tail = list(suffix)
            try:
                if side == "native":
                    if native_readable_list is None:
                        return None
                    launch_argv = [str(out_bin),
                                   *rts_args_for_native(tail, rts_args)]
                    readable = native_readable_list
                    cwd = (seed_run_dir(plan, runs_dir / "run-canary-native")
                           if farm else None)
                    rec, _wall_ms = launch_program(
                        launch_argv, readable=readable, stdin_path=None,
                        run_cwd=cwd, timeout=run_timeout,
                        cpu_seconds=int(run_timeout), jdk=None, home=home,
                        cap=output_cap,
                        sandbox_extra=(
                            (f'(allow file-write* (subpath "{cwd}"))',)
                            if cwd is not None else ()),
                    )
                else:
                    if jvm_readable_list is None:
                        return None
                    cached = aot_program_argv(
                        aot_helper, java=java,
                        shared_jar=aot_shared, program_jar=out_jar,
                        aot_path=aot_path,
                        jvm_flags=_cached_jvm_flags,
                        profile_flags=jvm_profile_defines("native"),
                        program_args=tail, tmpdir="{work}",
                    )
                    if cached is not None:
                        launch_argv = cached
                    else:
                        launch_argv = [
                            *jvm_argv(
                                java, out_jar, jvm_heap,
                                jvm_extra_flags=jvm_extra_flags),
                            *tail,
                        ]
                    readable = jvm_readable_list
                    cwd = (seed_run_dir(plan, runs_dir / "run-canary-jvm")
                           if farm else None)
                    rec, _wall_ms = launch_program(
                        launch_argv, readable=readable, stdin_path=None,
                        run_cwd=cwd, timeout=run_timeout,
                        cpu_seconds=jvm_cpu_seconds(run_timeout),
                        jdk=jdk, home=home, cap=output_cap,
                        sandbox_extra=(
                            (f'(allow file-write* (subpath "{cwd}"))',)
                            if cwd is not None else ()),
                    )
            except Exception:  # noqa: BLE001 - launch failure: None
                return None
            if rec.status != 0 or rec.ended is not None:
                return None
            return bytes(rec.stdout or b"")

        def run_native(suffix: list[str]) -> bytes | None:
            return _launch("native", suffix)

        def run_jvm(suffix: list[str]) -> bytes | None:
            return _launch("jvm", suffix)

        return verify_two_seed_canary(run_native, run_jvm, seed_argvs)

    if stdin_blocker is not None:
        record.update({
            "ok": False,
            "status": "blocked: missing-input",
            "byte_identical": False,
            "golden_match": "n/a",
            "blocker": stdin_blocker,
            "stdout_bytes": None,
        })
    elif not native_ok:
        detail = native_compile.get("note", native_compile.get("status"))
        record.update({
            "ok": False,
            "status": f"blocked: {native_compile.get('status')}",
            "byte_identical": False,
            "golden_match": "n/a",
            "blocker": f"native-{native_compile.get('status')}:{detail}",
            "stdout_bytes": None,
        }
        )
    elif not jvm_ok:
        detail = jvm_compile.get("note", jvm_compile.get("status"))
        category = jvm_compile.get("status", "compile-failed")
        record.update({
            "ok": False,
            "status": f"blocked: {category}",
            "byte_identical": False,
            "golden_match": "n/a",
            "blocker": f"jvm-{category}:{detail}",
            "stdout_bytes": record.get("native_stdout_bytes"),
        })
    elif not native_runs or "wall_ms" not in native_runs[0]:
        record.update({
            "ok": False, "status": "blocked: native-run-failed",
            "byte_identical": False, "golden_match": "n/a",
            "blocker": f"native-run-failed:{native_runs[0].get('error', 'no runs') if native_runs else 'no runs'}",
            "stdout_bytes": None,
        })
    elif not jvm_runs or "wall_ms" not in jvm_runs[0]:
        record.update({
            "ok": False, "status": "blocked: jvm-run-failed",
            "byte_identical": False, "golden_match": "n/a",
            "blocker": f"jvm-run-failed:{jvm_runs[0].get('error', 'no runs') if jvm_runs else 'no runs'}",
            "stdout_bytes": record.get("native_stdout_bytes"),
        })
    else:
        verdict = evaluate_verdict(
            native_runs=native_runs, jvm_runs=jvm_runs, forks=forks,
            native_stdout=record.pop("_native_stdout", b""),
            jvm_stdout=record.pop("_jvm_stdout", b""),
            golden=golden_bytes,
        )
        record.update(verdict)
        record["stdout_bytes"] = record.get("native_stdout_bytes")
    # INV-TEST-004: genuine 2-seed canary on one compiled NoFib program.
    # The campaign shares one ``canary_state`` holder: the first
    # verdict-ok benchmark with purely numeric CLI args and no stdin
    # runs both sides once more under an alternate argv (decremented
    # last numeric arg, e.g. ``tak`` ``["27", "16", "8"]`` vs ``["27",
    # "16", "7"]``) and must agree with native on BOTH seeds while
    # outputs differ across seeds. The seed argv is the combined
    # ``[*args, *prog_args]`` CLI vector (``args`` from
    # ``FAST_OPTS``/``NORM_OPTS``/``SLOW_OPTS``, which carries the
    # numeric workload for ``tak``/``bernouilli``/``rfib`` while
    # ``PROG_ARGS`` is ``[]`` there). Later benchmarks retry only until
    # one passes; with no eligible benchmark the claim stays False
    # (fail-closed).
    record["seeded_canary"] = {
        "eligible": False, "passed": False,
        "note": "no canary attempted for this benchmark",
    }
    if (canary_state is not None and not canary_state.get("passed")
            and record.get("ok") is True and staged_stdin is None):
        effective_cli_args = [*args, *prog_args]
        alternate = _canary_alternate_args(effective_cli_args)
        if alternate is not None:
            record["seeded_canary"] = {
                "eligible": True, "passed": False,
                "note": "canary attempted",
                "primary_argv": [str(token) for token in effective_cli_args],
                "alternate_argv": list(alternate),
            }
            try:
                passed = _run_nofib_seed_canary(
                    effective_cli_args, alternate)
            except Exception:  # noqa: BLE001 - canary never fails a record
                passed = False
            record["seeded_canary"]["passed"] = bool(passed)
            record["seeded_canary"]["note"] = (
                "canary passed" if passed else "canary failed"
            )
            if passed:
                canary_state["passed"] = True
    record["jvm_aot"] = {
        "enabled": aot_path is not None,
        "shared_jar": str(aot_shared) if aot_shared is not None else None,
        "cache": str(aot_path) if aot_path is not None else None,
    }
    native_successful = _successful_ms(native_runs)
    jvm_successful = _successful_ms(jvm_runs)
    record["native_ms_median"] = (
        _median(native_successful)
        if len(native_successful) == forks
        else None
    )
    record["jvm_ms_median"] = (
        _median(jvm_successful) if len(jvm_successful) == forks else None
    )
    if (
        record.get("ok") is True
        and record["native_ms_median"]
        and record["jvm_ms_median"]
    ):
        record["ratio_jvm_native"] = (
            record["jvm_ms_median"] / record["native_ms_median"]
        )
    else:
        record["ratio_jvm_native"] = None
    # Inner ruler: medians over the in-sandbox markers (RTS elapsed for
    # native, JarMain NOFIB_INNER_NS for JVM). Fork-complete like the wall
    # medians above: a missing marker degrades to None, never to zero,
    # and the external wall fields above are untouched (backwards
    # compatible with perf_dashboard.py and analyze_nofib_scaling.py).
    native_inner_ok = _successful_inner_ms(native_runs)
    jvm_inner_ok = _successful_inner_ms(jvm_runs)
    record["native_inner_ms"] = (
        _median(native_inner_ok)
        if len(native_inner_ok) == forks
        else None
    )
    record["jvm_inner_ms"] = (
        _median(jvm_inner_ok) if len(jvm_inner_ok) == forks else None
    )
    if (
        record.get("ok") is True
        and record["native_inner_ms"]
        and record["jvm_inner_ms"]
    ):
        record["inner_ratio"] = (
            record["jvm_inner_ms"] / record["native_inner_ms"]
        )
    else:
        record["inner_ratio"] = None
    # Canonical compute-ratio name (kept alongside legacy ``inner_ratio``
    # for backward compatibility): pure Haskell compute, excluding
    # JVM/AOT startup. Startup overheads ride alongside wall medians but
    # never alter them (INV-TEST-003).
    record["inner_ratio_jvm_native"] = record["inner_ratio"]
    record["jvm_startup_ms"] = _startup_ms(
        record.get("jvm_ms_median"), record.get("jvm_inner_ms")
    )
    record["native_startup_ms"] = _startup_ms(
        record.get("native_ms_median"), record.get("native_inner_ms")
    )
    record.pop("_native_stdout", None)
    record.pop("_jvm_stdout", None)
    if not keep_work:
        # Per-benchmark staging cleanup: drop the heavy ``build``
        # (program_native, raw_program.jar, program.jar, ghc-obj,
        # native-objects, jstg) and ``runs`` (per-fork seeded run dirs)
        # subdirectories once the record carries everything the JSON
        # report needs. Only these two paths under this benchmark's own
        # work dir are removed; the staged tree, top-level --json-out /
        # summary outputs, and the shared AOT cache under
        # ~/.cache/ghc-jvm/aot (outside work_root entirely) are untouched.
        for _heavy in (build_dir, runs_dir):
            try:
                if _heavy.is_dir():
                    shutil.rmtree(_heavy, ignore_errors=True)
            except OSError:
                pass
    return record


def rts_args_for_native(run_argv: list[str], rts_args: list[str]) -> list[str]:
    """Native argv: RTS segment wrapped in ``+RTS ... -RTS`` after program args."""
    if not rts_args:
        return list(run_argv)
    return [*run_argv, "+RTS", *rts_args, "-RTS"]


# ---------------------------------------------------------------------------
# Provenance, campaign loop, and report
# ---------------------------------------------------------------------------

def _read_initial_profile() -> dict:
    """Pinned toolchain profile (``profiles/initial-profile.json``).

    The live INV-COMP-003 claim lives here: ``source_profile`` (the
    frontend GHC profile), ``jstg_abi``, ``rts_abi``, ``jdk_profile``,
    and ``machine_model``.
    """
    try:
        with (ROOT / "profiles" / "initial-profile.json").open(
            encoding="utf-8"
        ) as handle:
            data = json.load(handle)
    except (OSError, ValueError):
        return {}
    return data if isinstance(data, dict) else {}


def _dir_classes_sha256(path: str | Path) -> str:
    """``sha256:<hex>`` over a loose class directory's ``.class`` files.

    Hashes the sorted ``(rel_posix_path, file_sha256)`` pairs of every
    ``.class`` file under ``path`` (non-class files ignored), so the
    loose compiler/RTS classes that :py:class:`FullBackendDriver` places
    on the JVM classpath ahead of the JARs are pinned exactly. A missing
    or unreadable directory hashes as the empty set (its digest is still
    recorded, prefixed ``sha256:``).
    """
    root = Path(path)
    digest = hashlib.sha256()
    try:
        files = sorted(
            (entry for entry in root.rglob("*.class") if entry.is_file()),
            key=lambda entry: entry.relative_to(root).as_posix(),
        )
    except OSError:
        files = []
    for entry in files:
        file_digest = hashlib.sha256()
        try:
            with open(entry, "rb") as handle:
                for chunk in iter(lambda: handle.read(1 << 20), b""):
                    file_digest.update(chunk)
        except OSError:
            continue
        rel = entry.relative_to(root).as_posix()
        digest.update(f"{rel}:{file_digest.hexdigest()}\n".encode("utf-8"))
    return "sha256:" + digest.hexdigest()


def _sha256_file(path: str | Path) -> str | None:
    """``sha256:<hex>`` digest of a file, or None when unreadable."""
    try:
        digest = hashlib.sha256()
        with open(path, "rb") as handle:
            for chunk in iter(lambda: handle.read(1 << 20), b""):
                digest.update(chunk)
    except OSError:
        return None
    return "sha256:" + digest.hexdigest()


def _git_line(*argv: str) -> str | None:
    """One git plumbing line (None when git is missing/failing)."""
    try:
        proc = subprocess.run(
            ["git", *argv], capture_output=True, timeout=10.0,
            cwd=str(ROOT),
        )
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout.decode("utf-8", "replace").strip() or None


# ---------------------------------------------------------------------------
# INV-TEST-004: genuine cryptographic canonical-`.hs` provenance + 2-seed
# canary. The campaign's top-level ``provenance`` dict must carry
# ``provenance_mode == "canonical-hs-pipeline"`` with per-benchmark
# ``canonical_source_sha256`` (deterministic SHA-256 over the staged
# ``.hs``/``.lhs`` sources actually compiled), identical program argv,
# byte-identical stdout, and a passing seeded canary -- otherwise
# ``run_ab_reeval.py`` refuses the JSON fail-closed. Nothing here is
# hardcoded True: every flag derives from actual campaign outcomes.
# ---------------------------------------------------------------------------

def verify_two_seed_canary(
    run_native: Callable[[list[str]], bytes | None],
    run_jvm: Callable[[list[str]], bytes | None],
    seed_argvs: Sequence[Sequence[str]],
) -> bool:
    """Return True only for genuinely seed-sensitive, agreeing outputs.

    Each ``run_*`` callable executes its side's already-compiled artifact
    with the given extra argv suffix and returns the raw stdout bytes
    (None when the run failed or timed out). ``seed_argvs`` carries at
    least two DISTINCT per-seed argv suffixes (e.g. ``[["10"], ["11"]]``).
    The canary passes only when the JVM side agrees byte-for-byte with
    native on EVERY seed and outputs DIFFER across seeds on both sides
    (constant stdout across seeds means the binary ignores its input --
    the classic prebaked-stdout cheat). Mirrors the semantics of
    ``run_canonical_multibackend.verify_seeded_canary`` and
    ``run_native_vs_jvm_bench.verify_two_seed_canary``; never raises
    (any failure fails closed to False).
    """
    try:
        distinct: list[list[str]] = []
        for argv in seed_argvs:
            item = [str(token) for token in argv]
            if item not in distinct:
                distinct.append(item)
    except TypeError:
        return False
    if len(distinct) < 2:
        return False
    first, second = distinct[0], distinct[1]
    try:
        native_outs = [run_native(list(first)), run_native(list(second))]
        jvm_outs = [run_jvm(list(first)), run_jvm(list(second))]
    except Exception:  # noqa: BLE001 - any launch failure fails closed
        return False
    if any(out is None for out in (*native_outs, *jvm_outs)):
        return False
    native = [bytes(out) for out in native_outs]
    jvm = [bytes(out) for out in jvm_outs]
    for native_out, jvm_out in zip(native, jvm):
        if native_out != jvm_out:
            return False
    if native[0] == native[1]:
        return False
    return jvm[0] != jvm[1]


def _canary_alternate_args(prog_args: Sequence[str]) -> list[str] | None:
    """Alternate numeric argv for the 2-seed canary, else None.

    Only purely numeric CLI programs qualify (e.g. ``tak`` with
    ``["27", "16", "8"]`` -> ``["27", "16", "7"]``, ``bernouilli`` with
    ``["220"]`` -> ``["219"]``): decrementing the last argument keeps the
    workload in the same complexity class while running strictly cheaper
    than the primary seed (so the alternate canary never risks an
    exponential blowup or a ``slow``/``norm`` timeout), and (for genuine
    programs) changes stdout. A trailing ``1`` (or any value ``<= 1``)
    increments instead (``["1"]`` -> ``["2"]``) since ``0`` may be
    degenerate. Non-numeric, empty, or stdin-driven argv yield None
    (ineligible) so the canary never invents meaningless inputs.
    """
    try:
        tokens = [str(token) for token in prog_args]
    except TypeError:
        return None
    if not tokens:
        return None
    values: list[int] = []
    for token in tokens:
        if not re.fullmatch(r"-?\d+", token):
            return None
        try:
            values.append(int(token))
        except ValueError:
            return None
    alternate = [str(value) for value in values]
    if values[-1] > 1:
        alternate[-1] = str(values[-1] - 1)
    else:
        alternate[-1] = str(values[-1] + 1)
    if alternate == tokens:
        return None
    return alternate


def hash_nofib_staged_sources(stage_dir: Path | str) -> str | None:
    """Deterministic SHA-256 over the staged ``.hs``/``.lhs`` sources.

    Hashes ``"<relative-path>:<file-sha256>"`` lines in sorted
    relative-path order (so the digest binds exactly which committed
    sources were compiled), returning None when the stage dir holds no
    Haskell sources or is unreadable (fail-closed: excluded from the
    provenance claim).
    """
    try:
        base = Path(stage_dir)
    except (TypeError, ValueError):
        return None
    try:
        if not base.is_dir():
            return None
        files = sorted(
            (path for path in base.rglob("*")
             if path.is_file() and path.suffix in (".hs", ".lhs")),
            key=lambda path: path.relative_to(base).as_posix(),
        )
    except OSError:
        return None
    if not files:
        return None
    digest = hashlib.sha256()
    for path in files:
        try:
            file_sha = hashlib.sha256(path.read_bytes()).hexdigest()
            rel = path.relative_to(base).as_posix()
        except (OSError, ValueError):
            return None
        digest.update((rel + ":" + file_sha + chr(10)).encode("utf-8"))
    return digest.hexdigest()


def build_nofib_provenance(
    records: Sequence[dict],
    *,
    work_root: Path | str | None = None,
    canary_passed: bool = False,
    same_argv: bool = True,
) -> dict:
    """Build the top-level INV-TEST-004 provenance claim for a campaign.

    ``canonical_source_sha256`` maps each benchmark name to
    :func:`hash_nofib_staged_sources` over the staged sources actually
    compiled for it. ``stdout_byte_identical`` is True only when at
    least one benchmark passed AND no record reports a stdout mismatch
    AND every passing record is byte-identical; ``seeded_canary_passed``
    is passed through honestly from the campaign canary (never
    defaulted True). All existing ``provenance`` keys are preserved by
    the caller via ``dict.update``.
    """
    per_bench: dict[str, str] = {}
    for record in records or []:
        if not isinstance(record, dict):
            continue
        name = record.get("benchmark")
        if not name or work_root is None:
            continue
        stage = (
            Path(work_root) / str(record.get("category", ""))
            / str(name).replace("/", "_") / "stage"
        )
        sha = hash_nofib_staged_sources(stage)
        if sha is not None:
            per_bench[str(name)] = sha
    ok_records = [
        record for record in (records or [])
        if isinstance(record, dict) and record.get("ok") is True
    ]
    stdout_mismatches = sum(
        1 for record in (records or [])
        if isinstance(record, dict)
        and record.get("status") == "blocked: stdout-mismatch"
    )
    stdout_ok = (
        bool(ok_records)
        and stdout_mismatches == 0
        and all(record.get("byte_identical") is not False
                for record in ok_records)
    )
    return {
        "provenance_mode": "canonical-hs-pipeline",
        "canonical_source_sha256": per_bench,
        "same_argv": bool(same_argv),
        "stdout_byte_identical": stdout_ok,
        "seeded_canary_passed": bool(canary_passed),
    }


def git_provenance() -> dict[str, str | None]:
    """Source-commit provenance for the campaign (never raises).

    Records the exact ``git_commit`` (full SHA) and ``git_branch`` the
    campaign ran from, so A/B arms are never silently confounded by
    lineage drift (audit §2.3). Missing git metadata degrades to None.
    """
    return {
        "git_commit": _git_line("rev-parse", "HEAD"),
        "git_branch": _git_line("rev-parse", "--abbrev-ref", "HEAD"),
    }


def ghcjvm_sysprops(
    extra_flags: list[str] | None = None,
) -> list[str]:
    """Sorted unique ``-Dghcjvm.*`` system properties for the campaign.

    Collects every ``-Dghcjvm.*`` token from ``JAVA_TOOL_OPTIONS`` (the
    channel the audit found invisible: raw JSONs recorded empty JVM flag
    lists while ``-Dghcjvm.*`` toggles rode the environment) plus any in
    the validated ``--jvm-extra-flags`` list.
    """
    found: set[str] = set()
    try:
        tool_options = shlex.split(os.environ.get("JAVA_TOOL_OPTIONS", ""))
    except ValueError:
        tool_options = []
    for token in list(tool_options) + list(extra_flags or []):
        if isinstance(token, str) and token.startswith("-Dghcjvm."):
            found.add(token)
    return sorted(found)


def boot_archive_sha256() -> str | None:
    """Boot-archive digest for the campaign (None when unavailable).

    Prefers the recorded bytecode digest from
    ``.build/boot-archive/producer-evidence.txt``; falls back to the
    SHA-256 of ``boot-archive.jar`` when present. Never raises.
    """
    try:
        recorded = boot_archive_provenance()
    except Exception:  # noqa: BLE001 - provenance must never break a run
        recorded = {}
    sha = recorded.get("boot_archive_compiler_rts_sha256")
    if isinstance(sha, str) and sha:
        return sha
    for candidate in (
        BUILD_ROOT / "boot-archive" / "boot-archive.jar",
        BUILD_ROOT / "boot-archive.jar",
    ):
        digest = _sha256_file(candidate)
        if digest is not None:
            return digest
    return None


def _abi_java_jstg() -> str | None:
    """``JSTG_ABI`` declared by ``jvm/rts/src/ghcjvm/rts/Abi.java``."""
    try:
        text = (ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
                / "Abi.java").read_text(encoding="utf-8", errors="replace")
    except OSError:
        return None
    match = re.search(r'JSTG_ABI\s*=\s*"([^"]+)"', text)
    return match.group(1) if match else None


def _host_model() -> str:
    """Host machine model (``darwin-arm64`` style) for provenance."""
    system_map = {"darwin": "darwin", "linux": "linux", "windows": "windows"}
    machine_map = {"arm64": "arm64", "aarch64": "arm64",
                   "x86_64": "x64", "amd64": "x64"}
    system = system_map.get(platform.system().lower(),
                            platform.system().lower())
    machine = machine_map.get(platform.machine().lower(),
                              platform.machine().lower())
    return f"{system}-{machine}"


def collect_provenance(
    ghc: str, java: str, driver: FullBackendDriver | None, nofib_root: Path
) -> dict:
    """INV-COMP-003 toolchain pins: GHC/JSTG/RTS/JVM/machine/profile identity."""
    provenance: dict = {
        "machine": platform.machine(),
        "platform": platform.platform(),
        "nofib_root": str(nofib_root),
        "profile": "native",
    }
    try:
        proc = subprocess.run(
            [ghc, "--version"], capture_output=True, timeout=60.0,
            env=child_env(),
        )
        provenance["native_ghc"] = proc.stdout.decode("utf-8", "replace").strip()
    except Exception as exc:  # noqa: BLE001
        provenance["native_ghc"] = f"unavailable: {exc}"
    version_match = re.search(
        r"version\s+([0-9][0-9A-Za-z.\-]*)", provenance["native_ghc"])
    provenance["native_ghc_version"] = (
        version_match.group(1) if version_match else "unknown")
    try:
        proc = subprocess.run(
            [java, "-version"], capture_output=True, timeout=60.0,
            env=child_env(),
        )
        text = (proc.stderr or proc.stdout).decode("utf-8", "replace").strip()
        provenance["jvm_version"] = text.splitlines()[0] if text else "unknown"
    except Exception as exc:  # noqa: BLE001
        provenance["jvm_version"] = f"unavailable: {exc}"
    try:
        frontend = resolve_frontend(driver) if driver is not None else None
    except CompileRefused:
        frontend = None
    provenance["ghc_jvm_frontend"] = frontend
    if frontend:
        try:
            proc = subprocess.run(
                [frontend, "--version"], capture_output=True, timeout=60.0,
                env=child_env(),
            )
            text = (
                proc.stdout.decode("utf-8", "replace").strip()
                or proc.stderr.decode("utf-8", "replace").strip()
            )
            if proc.returncode == 0 and "usage:" not in text.lower():
                provenance["frontend_version"] = text.splitlines()[0]
            else:
                provenance["frontend_version"] = (
                    f"{frontend} (no --version surface; binary pinned)"
                )
        except Exception as exc:  # noqa: BLE001
            provenance["frontend_version"] = f"unavailable: {exc}"
    provenance["driver_info"] = dict(driver.info) if driver is not None else None
    provenance["backend_provenance"] = full_backend_provenance()
    provenance["backend_driver"] = (
        "exe-ghc" if exe_ghc_enabled(_USE_EXE_GHC) else "java-compiler")
    if exe_ghc_enabled(_USE_EXE_GHC):
        boot_record: dict = {"production_boot_jar": None,
                             "production_boot_jar_sha256": None}
        try:
            boot_jar = resolve_production_boot_jar()
        except CompileRefused as exc:
            boot_record["production_boot_jar_refusal"] = str(exc)
        else:
            boot_prov = exe_ghc_provenance(production_boot_jar=boot_jar)
            boot_record["production_boot_jar"] = boot_prov.get(
                "production_boot_jar", str(boot_jar))
            boot_record["production_boot_jar_sha256"] = boot_prov.get(
                "production_boot_sha256")
        provenance["exe_ghc"] = {**exe_ghc_provenance(), **boot_record}
    pins = _read_initial_profile()
    for key in ("source_profile", "jstg_abi", "rts_abi", "jdk_profile",
                "machine_model", "platform_profile", "ghc_origin",
                "ghc_rev", "bootstrap_ghc"):
        if pins.get(key) is not None:
            provenance[key] = pins[key]
    source_profile = str(provenance.get("source_profile", "unknown"))
    provenance["frontend_ghc_profile"] = source_profile
    if source_profile.startswith("stable-ghc-"):
        # ``stable-ghc-9.14`` names the ``ghc-9.14`` frontend toolchain.
        provenance["frontend_ghc_version"] = source_profile[len("stable-"):]
    else:
        provenance["frontend_ghc_version"] = source_profile
    java_abi = _abi_java_jstg()
    provenance["jstg_abi_java"] = java_abi if java_abi is not None else "unavailable"
    if (java_abi is not None and provenance.get("jstg_abi") is not None
            and java_abi != provenance.get("jstg_abi")):
        provenance["jstg_abi_note"] = (
            f"profile pins {provenance.get('jstg_abi')} but Abi.java "
            f"declares {java_abi}")
    provenance["jstg_abi_source"] = (
        "profiles/initial-profile.json corroborated by "
        "jvm/rts/src/ghcjvm/rts/Abi.java")
    provenance["rts_entry"] = "ghcjvm.rts.JarMain"
    provenance["rts_profile"] = "native"
    provenance["host_model"] = _host_model()
    artifacts: dict[str, str] = {}
    if frontend:
        artifacts["ghc_jvm_frontend"] = (
            _sha256_file(frontend) or f"missing: {frontend}")
        artifacts["ghc_jvm_frontend_path"] = frontend
    for label, rel in (("ghc_jvm_compiler_jar", Path("jvm") / "ghc-jvm-compiler.jar"),
                       ("ghc_jvm_rts_jar", Path("jvm") / "ghc-jvm-rts.jar")):
        artifact = BUILD_ROOT / rel
        artifacts[label] = (
            _sha256_file(artifact) or f"missing: {artifact}")
        artifacts[f"{label}_path"] = str(artifact)
    # Loose class directories the warm FullBackendDriver places ahead of
    # the JARs on its JVM classpath (BUILD_ROOT/jvm/rts and
    # BUILD_ROOT/jvm/compiler); pinned exactly like the JAR digests.
    for label, rel in (("compiler_classes_sha256", Path("jvm") / "compiler"),
                       ("rts_classes_sha256", Path("jvm") / "rts")):
        classes_dir = BUILD_ROOT / rel
        artifacts[label] = _dir_classes_sha256(classes_dir)
        artifacts[f"{label}_path"] = str(classes_dir)
    provenance["artifact_sha256"] = artifacts
    return provenance


def summarize(records: list[dict]) -> dict:
    """Category rollup: discovered/compiled/admitted/passed plus blockers."""
    summary: dict = {}
    for record in records:
        cell = summary.setdefault(record["category"], {
            "discovered": 0, "native_compiled": 0, "jvm_compiled": 0,
            "admitted": 0, "passed": 0, "blockers": {},
        })
        cell["discovered"] += 1
        if record["native_compile"].get("status") == "ok":
            cell["native_compiled"] += 1
        if record["jvm_compile"].get("status") == "ok":
            cell["jvm_compiled"] += 1
        if (record["native_compile"].get("status") == "ok"
                and record["jvm_compile"].get("status") == "ok"):
            cell["admitted"] += 1
        if record.get("ok"):
            cell["passed"] += 1
        else:
            blocker = str(record.get("blocker") or record.get("status"))
            head = blocker.split(":", 1)[0]
            cell["blockers"][head] = cell["blockers"].get(head, 0) + 1
    return summary


def _fmt_seconds(value_ns: int | None) -> str:
    if value_ns is None:
        return "—"
    return f"{value_ns / 1e9:.2f}"


def _fmt_ms(value: float | None) -> str:
    if value is None:
        return "—"
    return f"{value:.1f}"


def _fmt_ratio(value: float | None) -> str:
    if value is None:
        return "—"
    return f"{value:.2f}x"


def _fmt_args(record: dict) -> str:
    args = " ".join(record.get("args", []) + record.get("prog_args", []))
    if record.get("rts_args"):
        args += " [+RTS " + " ".join(record["rts_args"]) + " -RTS (native only)]"
    if record.get("stdin"):
        args += f" <{record['stdin']}"
    return (record.get("mode", "?") + ": " + args).strip() or record.get("mode", "?")


def write_report(
    path: Path, provenance: dict, summary: dict, records: list[dict],
    campaign: dict,
) -> None:
    """Render the ``NOFIB-BASELINE.md`` baseline report from campaign records."""
    lines: list[str] = []
    lines.append("# nofib Baseline: native GHC vs ghc-jvm")
    lines.append("")
    lines.append(f"_Campaign: {campaign.get('started_utc', 'unknown')} UTC; "
                 f"speed={campaign.get('speed')}, forks={campaign.get('forks')}, "
                 f"warmup_forks={campaign.get('warmup_forks', 0)}, "
                 f"run-timeout={campaign.get('run_timeout')}s, "
                 f"compile-timeout={campaign.get('compile_timeout')}s._")
    lines.append("")
    jvm_variant = campaign.get("jvm_variant", "temurin")
    jvm_extra = campaign.get("jvm_extra_flags") or []
    if jvm_variant != "temurin" or jvm_extra:
        matrix = f"_JVM matrix: variant={jvm_variant}"
        if jvm_extra:
            matrix += f"; extra flags: `{' '.join(jvm_extra)}`"
        matrix += "._"
        lines.append(matrix)
        lines.append("")
    lines.append("## Toolchain pins and provenance (INV-COMP-003)")
    lines.append("")
    lines.append("| Property | Value |")
    lines.append("| --- | --- |")
    lines.append(f"| GHC source profile | {provenance.get('native_ghc', '?')} "
                 f"(native_ghc_version={provenance.get('native_ghc_version', '?')}) |")
    lines.append(f"| nofib source | {provenance.get('nofib_root', '?')} |")
    lines.append(f"| ghc-jvm frontend | {provenance.get('frontend_version', provenance.get('ghc_jvm_frontend', '?'))} |")
    lines.append(f"| Frontend GHC profile | {provenance.get('frontend_ghc_profile', '?')} "
                 f"({provenance.get('frontend_ghc_version', '?')}) |")
    lines.append(f"| JSTG ABI | {provenance.get('jstg_abi', '?')} "
                 f"(Abi.java: {provenance.get('jstg_abi_java', '?')}) |")
    lines.append(f"| RTS ABI | {provenance.get('rts_abi', '?')}, entry "
                 f"`{provenance.get('rts_entry', 'ghcjvm.rts.JarMain')}`, "
                 f"{provenance.get('rts_profile', 'native')} profile |")
    jvm_version = str(provenance.get("jvm_version", "?")).splitlines()
    lines.append(f"| JVM version | {(jvm_version[0] if jvm_version else '?')} |")
    lines.append(f"| 64-bit machine model | {provenance.get('machine_model', provenance.get('machine', '?'))} "
                 f"(host {provenance.get('host_model', '?')}; {provenance.get('platform', '?')}) |")
    lines.append(f"| Pure/native platform profile | {provenance.get('profile', 'native')} "
                 f"({provenance.get('platform_profile', '?')}; {provenance.get('jdk_profile', '?')}) |")
    digests = provenance.get("artifact_sha256", {})
    if isinstance(digests, dict) and digests:
        for label in ("ghc_jvm_frontend", "ghc_jvm_compiler_jar",
                      "ghc_jvm_rts_jar", "compiler_classes_sha256",
                      "rts_classes_sha256"):
            if digests.get(label):
                lines.append(f"| SHA-256 `{label}` | `{digests[label]}` |")
    lines.append("")
    lines.append("Method: each benchmark compiles with native GHC `-O1` and with "
                 "the warm `FullBackendDriver` pipeline (`ghc-jvm-frontend` "
                 "`--jstg-out` at `-O1` unless the `_FRONTEND_OPT_OVERRIDES` "
                 "entry recorded per benchmark applies + batch JSTG compile + "
                 "`package_self_contained_jar`); "
                 "both artifacts run inside `jvm_sandbox.launch` with "
                 "`agent_env.sanitize_env()` (`-Xrs -Dghcjvm.reexec.xrs=true "
                 "`-Djava.io.tmpdir={work} "
                 "`--enable-native-access=ALL-UNNAMED`, heap `-Xmx1g` unless "
                 "the `_JVM_HEAP_OVERRIDES` entry recorded per benchmark "
                 "applies), program args from "
                 "`FAST_OPTS`/`NORM_OPTS` (+ non-RTS `PROG_ARGS` to both sides), "
                 "`+RTS ... -RTS` segments to the native binary only (no GHC RTS "
                 "flag surface exists on the JVM; the split is recorded per "
                 "benchmark), and stdin fed from the speed-appropriate stdin file "
                 "when the benchmark ships one. Each run executes with its cwd "
                 "in the staged benchmark directory through a fork-free "
                 "`cd && exec` wrapper, so benchmark-relative data paths "
                 "resolve exactly as under nofib. Forks interleave ABBA "
                 "(even forks native-then-JVM, odd forks JVM-then-native) "
                 "with a per-fork host load reading stamped on each run row "
                 "(`loadavg_1m`, `max_loadavg_1m`/`noisy_host` per benchmark "
                 "and in the campaign `environment`). Verdict `ok (byte-identical)` "
                 "requires `status == 0 and ended is None` on both sides, "
                 "`jvm_stdout == native_stdout`, and golden agreement when a "
                 "speed-appropriate golden ships. Failures are recorded with "
                 "exact blockers and never averaged in (INV-TEST-002). "
                 "Each timed row also carries `inner_ms`, measured inside "
                 "the sandbox after `sandbox-exec` + `bash` + AMFI startup: "
                 "native forks add `+RTS -s` (RTS elapsed trailer on "
                 "stderr) and JVM forks splice `-Dghcjvm.innerTimer=true` "
                 "(`NOFIB_INNER_NS` on stderr, zero-javaagent). Both markers ride "
                 "stderr only, so program stdout stays byte-identical; the "
                 "external wall medians above remain the longitudinal "
                 "history, while the inner columns isolate the true "
                 "JIT-warmup curve (`fast` to `norm` to `slow`).")
    lines.append("")
    lines.append("## Summary by category")
    lines.append("")
    lines.append("| Category | Discovered | Native compiled | JVM compiled "
                 "| Admitted (both) | Passed `ok (byte-identical)` | Refused/failed (root cause) |")
    lines.append("| --- | --- | --- | --- | --- | --- | --- |")
    for category in CATEGORIES:
        cell = summary.get(category)
        if cell is None:
            continue
        refused = cell["discovered"] - cell["passed"]
        blockers = ", ".join(
            f"{name} x{count}" for name, count in sorted(cell["blockers"].items())
        ) or "—"
        lines.append(
            f"| {category} | {cell['discovered']} | {cell['native_compiled']} "
            f"| {cell['jvm_compiled']} | {cell['admitted']} | {cell['passed']} "
            f"| {refused}: {blockers} |"
        )
    total_disc = sum(cell["discovered"] for cell in summary.values())
    total_pass = sum(cell["passed"] for cell in summary.values())
    lines.append("")
    lines.append(f"Total: {total_pass}/{total_disc} benchmarks `ok (byte-identical)`.")
    inner = campaign.get("inner_summary") or {}
    if inner.get("benchmarks"):
        lines.append(
            f"Inner (in-sandbox, {inner['benchmarks']} benchmarks): geomean "
            f"{_fmt_ratio(inner.get('inner_geomean_ratio'))}, "
            f"p50 {_fmt_ratio(inner.get('inner_p50'))}, "
            f"p90 {_fmt_ratio(inner.get('inner_p90'))}."
        )
    lines.append("")
    lines.append("## Per-benchmark results")
    lines.append("")
    lines.append("| Benchmark | Category | Args/mode | Native compile (s) | JVM compile (s) "
                 "| Native runtime (ms) | JVM runtime (ms) | JVM/Native | Native inner (ms) "
                 "| JVM inner (ms) | Inner J/N | Stdout bytes | Status |")
    lines.append("| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |")
    for record in records:
        native_ns = record["native_compile"].get("wall_ns")
        jvm_ns = record["jvm_compile"].get("wall_ns")
        lines.append(
            f"| {record['benchmark']} | {record['category']} "
            f"| {_fmt_args(record)} "
            f"| {_fmt_seconds(native_ns)} | {_fmt_seconds(jvm_ns)} "
            f"| {_fmt_ms(record.get('native_ms_median'))} "
            f"| {_fmt_ms(record.get('jvm_ms_median'))} "
            f"| {_fmt_ratio(record.get('ratio_jvm_native'))} "
            f"| {_fmt_ms(record.get('native_inner_ms'))} "
            f"| {_fmt_ms(record.get('jvm_inner_ms'))} "
            f"| {_fmt_ratio(record.get('inner_ratio'))} "
            f"| {record.get('stdout_bytes', '—')} "
            f"| {record.get('status')} |"
        )
    lines.append("")
    blocked = [record for record in records if not record.get("ok")]
    if blocked:
        lines.append("## Blocker detail (refused/failed benchmarks)")
        lines.append("")
        lines.append("(First line only; full compiler/runtime notes live in "
                     "`nofib-baseline.json` next to this report.)")
        lines.append("")
        for record in blocked:
            first = (record.get("blocker") or "").splitlines()
            head = first[0].strip() if first else ""
            head = re.sub(r"/tmp/[^\s`:]*/", "<stage>/", head)
            if len(head) > 300:
                head = head[:300] + "..."
            lines.append(f"- `{record['benchmark']}` "
                         f"(`{record.get('status')}`): `{head}`")
        lines.append("")
    lines.append("## Reproduce")
    lines.append("")
    lines.append("```")
    repro_cmd = ("nix develop -c python3 scripts/run_nofib.py "
                   f"--speed {campaign.get('speed')} --forks {campaign.get('forks')}")
    if campaign.get("warmup_forks"):
        repro_cmd += f" --warmup-forks {campaign.get('warmup_forks')}"
    lines.append(repro_cmd)
    lines.append("```")
    lines.append("")
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text("\n".join(lines), encoding="utf-8")


def run_campaign(args: argparse.Namespace) -> int:
    """Execute the campaign; write JSON results and the Markdown baseline.

    The original ``GHC_JVM_PRODUCTION_BOOT_JAR`` env value is restored
    on every exit (the exe-ghc preflight points it at the combined
    checked jar for the duration of the campaign only).
    """
    _had_boot_env = PRODUCTION_BOOT_JAR_ENV in os.environ
    _orig_boot_env = os.environ.get(PRODUCTION_BOOT_JAR_ENV)
    try:
        with contextlib.ExitStack() as cleanup:
            return _run_campaign_impl(args, cleanup)
    finally:
        if _had_boot_env:
            os.environ[PRODUCTION_BOOT_JAR_ENV] = _orig_boot_env
        else:
            os.environ.pop(PRODUCTION_BOOT_JAR_ENV, None)


def _run_campaign_impl(args: argparse.Namespace, cleanup: contextlib.ExitStack) -> int:
    """Execute the campaign; write JSON results and the Markdown baseline."""
    if args.warmup_forks < 0:
        print(f"run_nofib: --warmup-forks must be >= 0, got {args.warmup_forks}",
              file=sys.stderr)
        return 2
    try:
        driver_timeout = float(getattr(args, "driver_timeout", 300.0))
    except (TypeError, ValueError):
        print("run_nofib: --driver-timeout must be a number of seconds, "
              f"got {getattr(args, 'driver_timeout', None)!r}",
              file=sys.stderr)
        return 2
    if not math.isfinite(driver_timeout) or driver_timeout <= 0:
        print("run_nofib: --driver-timeout must be > 0, "
              f"got {getattr(args, 'driver_timeout', None)!r}",
              file=sys.stderr)
        return 2
    try:
        set_frontend_opt_override(getattr(args, "frontend_opt", None))
    except ValueError as exc:
        print(f"run_nofib: {exc}", file=sys.stderr)
        return 2
    global _USE_EXE_GHC
    try:
        _USE_EXE_GHC = resolve_use_exe_ghc(args)
    except ValueError as exc:
        print(f"run_nofib: {exc}", file=sys.stderr)
        return 2
    bridge_exe_ghc_env()
    if exe_ghc_enabled(_USE_EXE_GHC):
        # Cheap fail-closed preflight only: the production exe:ghc
        # route (the default) requires both the unified stage1/ghc
        # binary and the production boot jar, resolved exactly as
        # scripts/pixel.sh resolves them, and never falls back to the
        # legacy warm batch driver. The expensive combined-closure
        # capture is delayed until signal handlers, nofib root,
        # categories/benchmarks, and toolchains below have all been
        # validated (just before work_root), so a bad selector never
        # pays for it.
        try:
            resolve_exe_ghc()
            original = resolve_production_boot_jar()
            original_sha256 = _sha256_file(original)
        except CompileRefused as exc:
            print(f"run_nofib: {exc}", file=sys.stderr)
            return 2
    legacy_lane = not exe_ghc_enabled(_USE_EXE_GHC)
    install_signal_handlers()
    try:
        nofib_root = discover_nofib_root(args.nofib_root)
    except FileNotFoundError as exc:
        print(f"run_nofib: {exc}", file=sys.stderr)
        return 2
    categories = tuple(args.categories.split(",")) if args.categories else CATEGORIES
    for category in categories:
        if category not in CATEGORIES:
            print(f"run_nofib: unknown category {category!r}", file=sys.stderr)
            return 2
    only = args.only.split(",") if args.only else None
    benchmarks = select_benchmarks(discover_benchmarks(nofib_root, categories), only)
    if not benchmarks:
        print("run_nofib: no benchmarks selected", file=sys.stderr)
        return 2

    try:
        ghc = resolve_toolchain(args.ghc or "ghc", name="native-ghc")
    except CompileRefused as exc:
        print(f"run_nofib: {exc}", file=sys.stderr)
        return 2
    try:
        jvm_extra_flags = parse_jvm_extra_flags(args.jvm_extra_flags)
        jvm_extra_flags = with_gc_flags(args.gc, jvm_extra_flags)
    except ValueError as exc:
        print(f"run_nofib: {exc}", file=sys.stderr)
        return 2
    try:
        java, jdk = resolve_java_for_variant(
            args.jvm, graal_home=args.graal_home, explicit_java=args.java
        )
    except (ValueError, RuntimeError) as exc:
        print(f"run_nofib: {exc}", file=sys.stderr)
        return 2

    # Default shared Leyden cache: build/reuse the content-hashed
    # RTS+boot-archive -XX:AOTCache ONCE at suite start. Both Temurin 25
    # and GraalVM 25+ map it (the ``leyden_aot_supported`` probe, not a
    # vendor gate); --no-aot-cache / GHC_JVM_NO_AOT=1 / -Dghcjvm.aot=false /
    # explicit -XX:AOT* flags / pre-25 GraalVM / missing inputs fall back
    # to plain -jar launches with zero warnings (INV-COMP-003).
    # AOT cache training/preparation is timed ONCE here, strictly outside
    # benchmark execution timings; per-benchmark ``wall_ms`` medians below
    # never include it (Lane 105: AOT is listed separately, not in perf).
    aot_wall_start_s = time.time()
    aot_train_start = time.monotonic()
    aot_helper, aot_shared, aot_cache = resolve_suite_aot(
        java=java, variant=args.jvm,
        extra_jvm_flags=jvm_extra_flags,
        # exe:ghc jars are standalone (RTS/boot/manifest packaged in),
        # so they launch via plain ``java -jar``; do not train a shared
        # Leyden cache the exe route must never use.
        disabled=args.no_aot_cache or exe_ghc_enabled(_USE_EXE_GHC),
    )
    aot_train_ms = (time.monotonic() - aot_train_start) * 1000.0
    aot_block = build_suite_aot_block(
        aot_cache, aot_train_ms, aot_wall_start_s,
        mode="disabled" if aot_cache is None else "full",
    )
    aot_triple = (aot_helper, aot_shared, aot_cache)
    if aot_cache is not None:
        print(f"run_nofib: shared AOT cache {aot_cache} "
              f"(shared {aot_shared})", flush=True)
    else:
        print("run_nofib: shared AOT cache disabled/unavailable "
              "(plain -jar launches)", flush=True)

    if exe_ghc_enabled(_USE_EXE_GHC):
        # Combined checked boot+closure jar before any compile
        # (Pixel parity); a closure-less plain boot jar never reaches
        # exe:ghc, and there is no legacy/opt fallback. Delayed until
        # every selector/toolchain validation above passed.
        try:
            combined = ensure_combined_production_boot_jar()
            cleanup.callback(shutil.rmtree, combined.parent, ignore_errors=True)
        except CompileRefused as exc:
            print(f"run_nofib: {exc}", file=sys.stderr)
            return 2

    work_root = Path(tempfile.mkdtemp(prefix="nofib-campaign-"))
    keep_work = getattr(args, "keep_work", False)
    if keep_work:
        print(f"run_nofib: retaining campaign workspace {work_root}", flush=True)
    home = work_root / "home"
    home.mkdir(parents=True, exist_ok=True)

    # Zero-javaagent inner timing ruler: every JVM fork carries
    # ``-Dghcjvm.innerTimer=true`` (spliced in run_benchmark), so the
    # in-JVM ``NOFIB_INNER_NS`` stderr marker needs no per-campaign
    # javaagent build and the Leyden ``-XX:AOTCache`` stays fully active.
    print("run_nofib: inner timing via -Dghcjvm.innerTimer=true "
          "(zero-javaagent)", flush=True)
    # Compiler-relevant subset: forwarded to the warm batch driver JVM
    # AND stamped into environment so re-eval can prove the treatment
    # arm really compiled under the claimed gate.
    effective_compiler_java_opts = extract_compiler_java_opts(
        jvm_extra_flags
    )
    holder: dict = {"java": java, "driver": None, "restarts": 0,
                    "max_restarts": 3,
                    "driver_timeout": float(
                        getattr(args, "driver_timeout", 300.0)),
                    "compiler_java_opts": list(
                        effective_compiler_java_opts)}
    # Pre-exported library closure (base/bytestring/containers/text/...):
    # the warm batch driver links request documents against a frozen
    # program of boot-archive docs plus this closure. A tree without it
    # links nothing outside GHC.* + home modules: every request reference
    # to a boot-library unit then refuses as "not in the program" at
    # packaging ("link refused"). Build it once per tree (no-op when
    # complete), mirroring run_stock_ghc_testsuite.py, so a fresh build
    # tree can never silently run the degraded lane.
    # The testsuite-closure documents and the warm FullBackendDriver are
    # legacy-lane dependencies only: the production exe:ghc lane
    # compiles .hs directly with no Java batch startup. Its library
    # closure rides the combined checked boot jar ensured once in the
    # exe-ghc preflight above, never implicitly here.
    if legacy_lane:
        try:
            ensure_testsuite_closure(BUILD_ROOT)
        except Exception as exc:  # noqa: BLE001
            print(f"run_nofib: testsuite-closure build failed: {exc}",
                  file=sys.stderr)
            return 2
    driver_error: str | None = None
    try:
        if legacy_lane:
            candidate = FullBackendDriver(
                java=java,
                compiler_java_opts=list(effective_compiler_java_opts),
            )
            try:
                with _sanitized_process_env():
                    candidate.start(
                        timeout=float(getattr(args, "driver_timeout", 300.0)))
            except (CompileRefused, CompileFailed, subprocess.TimeoutExpired) as exc:
                driver_error = str(exc)
                candidate = None
            except Exception as exc:  # noqa: BLE001
                driver_error = str(exc)
                candidate = None
            holder["driver"] = candidate
            if candidate is None:
                holder["driver_note"] = driver_error or "driver failed to start"

        records: list[dict] = []
        campaign_loads: list[float] = []
        # INV-TEST-004: shared single-program canary state (the first
        # verdict-ok numeric-argv benchmark attempts; later ones retry
        # only until one passes).
        canary_state: dict = {"passed": False}
        for bench in benchmarks:
            try:
                record = run_benchmark(
                    bench, speed=args.speed, forks=args.forks,
                    warmup_forks=args.warmup_forks, ghc=ghc,
                    java=java, jdk=jdk, driver=holder, work_root=work_root,
                    home=home, run_timeout=args.run_timeout,
                    compile_timeout=args.compile_timeout,
                    jvm_extra_flags=jvm_extra_flags,
                    frontend_cotune=args.frontend_cotune,
                    aot=aot_triple,
                    keep_work=keep_work,
                    canary_state=canary_state,
                )
            except Exception as exc:  # noqa: BLE001
                record = {
                    "benchmark": bench.name, "category": bench.category,
                    "ok": False, "status": "blocked: harness-error",
                    "byte_identical": False, "golden_match": "n/a",
                    "blocker": f"harness-error:{exc}",
                    "native_compile": {"status": "harness-error"},
                    "jvm_compile": {"status": "harness-error"},
                    "max_loadavg_1m": None,
                    "noisy_host": False,
                }
            for row in (*record.get("native_runs", []),
                        *record.get("jvm_runs", [])):
                if not isinstance(row, dict):
                    continue
                load = row.get("loadavg_1m")
                if (isinstance(load, (int, float))
                        and not isinstance(load, bool)
                        and math.isfinite(load)):
                    campaign_loads.append(float(load))
            records.append(record)
            console_line = (
                f"[{record['category']}/{record['benchmark']}] "
                f"{record.get('status')} "
                f"(native {record.get('native_ms_median')}ms / "
                f"jvm {record.get('jvm_ms_median')}ms)"
            )
            if record.get("native_inner_ms") and record.get("jvm_inner_ms"):
                inner_bit = (
                    f"inner native {record['native_inner_ms']:.1f}ms / "
                    f"jvm {record['jvm_inner_ms']:.1f}ms"
                )
                if record.get("inner_ratio"):
                    inner_bit += f" = {record['inner_ratio']:.2f}x"
                console_line += f" [{inner_bit}]"
            print(console_line, flush=True)
    finally:
        if holder.get("driver") is not None:
            try:
                holder["driver"].stop()
            except Exception:  # noqa: BLE001
                pass

    provenance = collect_provenance(ghc, java, holder.get("driver"), nofib_root)
    if driver_error is not None and holder.get("driver") is None:
        provenance["driver_start_error"] = driver_error
    summary = summarize(records)
    campaign_ncpu = os.cpu_count()
    campaign_max_load = max(campaign_loads) if campaign_loads else None
    native_flag_union = sorted({
        flag
        for record in records
        if isinstance(record, dict)
        for flag in (record.get("native_ghc_flags") or [])
        if isinstance(flag, str)
    })
    provenance_stamp: dict = git_provenance()
    provenance_stamp["jvm_extra_flags"] = list(jvm_extra_flags)
    provenance_stamp["compiler_java_opts"] = list(
        effective_compiler_java_opts
    )
    provenance_stamp["ghcjvm_sysprops"] = ghcjvm_sysprops(jvm_extra_flags)
    provenance_stamp["native_ghc_flags"] = native_flag_union
    # Legacy archive digest is a legacy-lane post-check only; the
    # production lane records its boot jar identity instead so no
    # stale legacy cache entry can masquerade as campaign provenance.
    if exe_ghc_enabled(_USE_EXE_GHC):
        provenance_stamp["boot_archive_sha256"] = None
        provenance_stamp["backend_driver"] = "exe-ghc"
        provenance_stamp["original_production_boot_jar"] = str(original)
        provenance_stamp["original_production_boot_jar_sha256"] = original_sha256
        provenance_stamp["production_boot_jar"] = str(combined)
        provenance_stamp["production_boot_jar_ephemeral"] = True
        provenance_stamp["production_boot_jar_sha256"] = (
            provenance.get("exe_ghc", {}).get("production_boot_jar_sha256"))
    else:
        provenance_stamp["boot_archive_sha256"] = boot_archive_sha256()
        provenance_stamp["backend_driver"] = "java-compiler"
    provenance.update(provenance_stamp)
    # INV-TEST-004: genuine canonical-`.hs` provenance + 2-seed canary
    # claim merged in (every existing key preserved; ``run_ab_reeval``
    # refuses the JSON fail-closed without it). Native and JVM execute
    # identical program argv by construction (the timed loop splices the
    # same ``run_argv`` tail on both sides; only the launcher prefix
    # differs), hence same_argv=True.
    provenance.update(build_nofib_provenance(
        records, work_root=work_root,
        canary_passed=bool(canary_state.get("passed", False)),
        same_argv=True,
    ))
    campaign = {
        "started_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "speed": args.speed,
        "forks": args.forks,
        "warmup_forks": args.warmup_forks,
        "run_timeout": args.run_timeout,
        "compile_timeout": args.compile_timeout,
        "categories": list(categories),
        "only": only,
        "driver_restarts": holder.get("restarts", 0),
        "provenance": provenance,
        "environment": {
            "host": platform.node(),
            "ncpu": campaign_ncpu,
            "max_loadavg_1m": campaign_max_load,
            "mean_loadavg_1m": (
                sum(campaign_loads) / len(campaign_loads)
                if campaign_loads else None
            ),
            "jvm_flags": jvm_argv(
                java, Path("program.jar"),
                jvm_extra_flags=jvm_extra_flags,
            )[1:],
            **provenance_stamp,
        },
        "jvm_variant": args.jvm,
        "backend_driver": provenance_stamp["backend_driver"],
        "jvm_extra_flags": list(jvm_extra_flags),
        "frontend_cotune": frontend_cotune_enabled(args.frontend_cotune),
        "frontend_opt_override": getattr(args, "frontend_opt", None),
        "jvm_aot": {
            "enabled": aot_cache is not None,
            "shared_jar": str(aot_shared) if aot_shared is not None else None,
            "cache": str(aot_cache) if aot_cache is not None else None,
        },
        "aot": aot_block,
        "summary": summary,
        "inner_summary": summarize_inner(records),
        "results": records,
    }
    out_json = Path(args.out)
    out_json.parent.mkdir(parents=True, exist_ok=True)
    out_json.write_text(json.dumps(campaign, indent=2), encoding="utf-8")
    write_report(Path(args.report), provenance, summary, records, campaign)
    if not keep_work:
        shutil.rmtree(work_root, ignore_errors=True)

    total = len(records)
    passed = sum(1 for record in records if record.get("ok"))
    print(f"run_nofib: {passed}/{total} ok (byte-identical); "
          f"JSON -> {out_json}, report -> {args.report}")
    return 0 if passed == total else 1


def build_parser() -> argparse.ArgumentParser:
    """Command-line surface for the nofib differential campaign."""
    parser = argparse.ArgumentParser(
        description="nofib differential campaign: native GHC vs ghc-jvm")
    parser.add_argument("--nofib-root", default=None,
                        help="nofib tree (default: Nix store GHC sources)")
    parser.add_argument("--categories", default=",".join(CATEGORIES),
                        help="comma list over imaginary,spectral,shootout,real")
    parser.add_argument("--only", default=None,
                        help="comma list of benchmark names (basename or hartel/wang)")
    parser.add_argument("--speed", default="fast", choices=("fast", "norm", "slow"),
                        help="FAST_OPTS (default), NORM_OPTS, or SLOW_OPTS with fallback")
    # W20-6: default 3 forks so the cold fork-0 page-cache outlier cannot
    # skew the native baseline median by ~29% (median of [cold_0, warm_1,
    # warm_2] discards the cold fork). Fork counts stay explicit in every
    # stored record and evaluate_verdict pins fork-completeness, so existing
    # gates are unaffected by the new default.
    parser.add_argument("--forks", type=int, default=3,
                        help="sandboxed runs per side (median reported; "
                        "default 3 so the cold fork-0 page-cache outlier "
                        "cannot skew the native baseline)")
    # W26B: untimed warmup forks executed on both sides before the timed
    # forks (discarding macOS AMFI first-exec Mach-O scan noise on fork 0).
    # Default 0 keeps every existing gate and baseline identical.
    parser.add_argument("--warmup-forks", type=int, default=0,
                        help="untimed warmup launches per side before the "
                        "timed --forks runs (default 0: no warmup)")
    parser.add_argument("--run-timeout", type=float, default=120.0,
                        help="wall/CPU seconds per sandboxed program run")
    parser.add_argument("--compile-timeout", type=float, default=600.0,
                        help="seconds per compiler invocation")
    parser.add_argument("--driver-timeout", type=float, default=300.0,
                        help="seconds to wait for the warm batch-driver JVM "
                        "READY line (raise on loaded hosts instead of "
                        "forking this script; default 300.0)")
    parser.add_argument("--frontend-cotune", dest="frontend_cotune",
                        action="store_const", const=True, default=None,
                        help="append W25 selective frontend passes "
                        "(-fdicts-strict -fspec-constr -flate-dmd-anal "
                        "-funbox-small-strict-fields) after the opt level "
                        "(or GHC_JVM_FRONTEND_COTUNE=1); default is co-tuned "
                        "at -O1/-O2, plain at -O0")
    parser.add_argument("--frontend-opt", default=None,
                        help="campaign-uniform JVM frontend -O level "
                        "(O0/O1/O2, dash optional; default: per-benchmark "
                        "frontend default -O1; the native side always stays "
                        "at -O1, same program, same oracle)")
    parser.add_argument("--no-frontend-cotune", dest="frontend_cotune",
                        action="store_const", const=False, default=None,
                        help="withhold the selective frontend passes "
                        "(or GHC_JVM_FRONTEND_COTUNE=0)")
    parser.add_argument("--use-exe-ghc", action="store_true", default=False,
                        help="compile JVM programs through unified exe:ghc "
                        "(stage1/ghc --target=jvm in-process; zero "
                        "jvm/compiler subprocesses); env mirror "
                        "GHC_JVM_USE_EXE_GHC=1; this is the production "
                        "default and needs no flag: requires the stage1 "
                        "binary ($GHC_JVM_EXE_GHC, pixel spelling "
                        "$GHC_JVM_EXE, else .build/goal0037/stage1/ghc) "
                        "and GHC_JVM_PRODUCTION_BOOT_JAR=<production boot "
                        "jar> (else the staged production-boot.jar "
                        "candidates pixel.sh searches; fail-closed, no "
                        "fallback) and runs the resulting standalone jar "
                        "via java -jar")
    parser.add_argument("--backend-driver", default=None,
                        choices=("exe-ghc", "java-compiler"),
                        help="JVM compile route, mirroring pixel.sh: "
                        "exe-ghc (production default) | java-compiler "
                        "(legacy warm Java batch driver, only when "
                        "explicitly requested); env mirror "
                        "GHC_JVM_BACKEND_DRIVER")
    parser.add_argument("--legacy-java-compiler", "--no-use-exe-ghc",
                        dest="legacy_java_compiler", action="store_true",
                        default=False,
                        help="explicitly request the legacy warm Java "
                        "batch driver (FullBackendDriver + testsuite "
                        "closure + boot-archive refresh); env mirror "
                        "GHC_JVM_USE_EXE_GHC=0")
    parser.add_argument("--ghc", default=None, help="native GHC binary")
    parser.add_argument("--java", default=None, help="java launcher for JVM runs")
    parser.add_argument("--jvm", default="temurin", choices=list(JVM_VARIANTS),
                        help="JVM variant for JVM runs (default: temurin)")
    parser.add_argument("--graal-home", type=Path, default=None,
                        help="GraalVM 25 home (else GRAALVM_HOME, Nix store, "
                        "/Library/Java/JavaVirtualMachines)")
    parser.add_argument("--jvm-extra-flags", action="append", default=None,
                        help="extra JVM flags for every JVM run (repeatable; "
                        "each value shlex-split; use the equals form "
                        "--jvm-extra-flags=\"-XX:+UseZGC\" since values start "
                        "with -; spliced before -jar; explicit "
                        "-Xmx / ActiveProcessorCount / UseCompactObjectHeaders / "
                        "DontCompileHugeMethods override defaults; env fallback "
                        f"{JVM_EXTRA_FLAGS_ENV} when not passed)")
    parser.add_argument("--gc", default="default", choices=list(GC_CHOICES),
                        help="opt-in GC profile for every JVM run (default: "
                        "no collector flag, JVM default collector, baselines "
                        "unchanged; g1: -XX:+UseG1GC, zgc: -XX:+UseZGC "
                        "(generational ZGC is the sole ZGC mode on JDK 25), "
                        "parallel: -XX:+UseParallelGC; refuses when "
                        "--jvm-extra-flags already names a collector)")
    parser.add_argument("--no-aot-cache", action="store_true", default=False,
                        help="disable the default shared Leyden -XX:AOTCache "
                        "(RTS+boot-archive content-hashed cache, mapped via "
                        "-cp <shared>:<program> JarMain launches on Temurin 25 "
                        "and GraalVM 25+; also disabled by GHC_JVM_NO_AOT=1, "
                        "-Dghcjvm.aot=false, explicit -XX:AOT* flags, or a JDK "
                        "without Leyden support)")
    parser.add_argument("--keep-work", action="store_true", default=False,
                        help="preserve per-benchmark build/ and runs/ staging "
                        "dirs in the printed campaign workspace for post-mortem "
                        "inspection (default: removed after each benchmark "
                        "record completes)")
    parser.add_argument("--out", default=str(ROOT / "docs" / "reports"
                                             / "nofib-baseline.json"),
                        help="JSON results path")
    parser.add_argument("--report", default=str(ROOT / "docs" / "reports"
                                                / "NOFIB-BASELINE.md"),
                        help="Markdown baseline report path")
    return parser


def main(argv: list[str] | None = None) -> int:
    """CLI entry point (importing this module has no side effects)."""
    return run_campaign(build_parser().parse_args(argv))


if __name__ == "__main__":
    sys.exit(main())
