#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""nofib differential campaign: native GHC vs ghc-jvm (``jvm-full-backend``).

Discovers the upstream GHC ``nofib`` suite from the Nix store, compiles each
selected benchmark twice (native GHC ``-O1`` and the warm
:py:class:`FullBackendDriver` pipeline packaged with
:py:func:`package_self_contained_jar`), runs both artifacts inside
:py:func:`jvm_sandbox.launch`, and compares stdout byte-for-byte, including
against the speed-appropriate golden file when one ships with the benchmark.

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
import json
import os
import platform
import re
import shlex
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from dataclasses import dataclass, field
from pathlib import Path
from typing import Iterator

ROOT = Path(__file__).resolve().parents[1]
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SCRIPTS_DIR = ROOT / "scripts"
for _entry in (str(HARNESS_DIR), str(SCRIPTS_DIR)):
    if _entry not in sys.path:
        sys.path.insert(0, _entry)

from compile_adapters import (  # noqa: E402
    BUILD_ROOT,
    SOURCE_REPO,
    CompileFailed,
    CompileRefused,
    FullBackendDriver,
    build_command,
    full_backend_provenance,
    generate_exports_stub_text,
    jvm_profile_defines,
    package_self_contained_jar,
    resolve_toolchain,
)
from agent_env import sanitize_env  # noqa: E402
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
    """Pick the argument list for ``--speed fast|norm`` with fallback.

    ``fast`` prefers ``FAST_OPTS``, then ``NORM_OPTS``, then ``SLOW_OPTS``;
    ``norm`` prefers ``NORM_OPTS`` first. An empty list means the benchmark
    takes no arguments.
    """
    order = (
        ("fast_opts", "FAST"),
        ("norm_opts", "NORM"),
        ("slow_opts", "SLOW"),
    )
    if speed == "norm":
        order = (order[1], order[0], order[2])
    for key, _label in order:
        if make.get(key):
            return key, list(make[key])
    return "none", []


def golden_for(directory: Path, stem: str, speed: str) -> Path | None:
    """Speed-appropriate golden stdout: ``<stem>.faststdout`` / ``<stem>.stdout``."""
    candidates = (
        (f"{stem}.faststdout", f"{stem}.stdout")
        if speed == "fast"
        else (f"{stem}.stdout", f"{stem}.faststdout")
    )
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
    fast_names = (f"{stem}.faststdin", f"{stem}.stdin")
    norm_names = (f"{stem}.stdin", f"{stem}.faststdin")
    names = fast_names if speed == "fast" else norm_names
    for name in names:
        path = directory / name
        if path.is_file():
            return path
    slow = directory / f"{stem}.slowstdin"
    return slow if slow.is_file() else None


def detect_source_flags(sources: list[Path]) -> tuple[bool, bool]:
    """Detect legacy ``NPlusKPatterns`` use and ``-XCPP`` need in sources.

    Returns ``(needs_nplusk, needs_xcpp)``. NPlusK detection looks for
    ``(n+k)`` shapes in function-binding pattern position (not arithmetic in
    expression position); CPP detection looks for ``#``-directive lines (the
    shape old nofib programs use for ``#define``/``#ifdef`` shims),
    excluding ``{-# ... #-}`` pragmas, which need no flag.
    """
    needs_xcpp = False
    needs_nplusk = False
    for source in sources:
        try:
            text = source.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        for line in text.splitlines():
            stripped = line.lstrip()
            if stripped.startswith("#") and not stripped.startswith("{-#"):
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
    """Declared module name of a Haskell source (``Main`` when absent)."""
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return "Main"
    match = _MODULE_RE.search(text)
    return match.group(1).split()[0] if match else "Main"


def stage_benchmark(
    bench: NofibBenchmark, dest: Path, group: bool = False
) -> dict:
    """Copy a benchmark into isolated ``dest``; resolve the compile file list.

    Copies every regular file except ``Makefile``/``opts.mk`` (sources, data
    files, stdin files, companion C). The compile list is ``SRCS`` when the
    Makefile sets it, else ``Main.hs``/``Main.lhs``, else every ``.hs``/``.lhs``
    file. Missing modules imported by staged sources are pulled from the
    benchmark's parent (``hartel``-style group sharing) when present there.
    For group children (``hartel/wang``), bench files live in ``dest/src/``
    with the parent's shared sources at ``dest/`` so ``#include "../X.hs"``
    keeps resolving; otherwise everything is flat in ``dest/``.
    Returns a plan dict with ``main``, ``base``, ``roots``, ``hs_files``,
    ``c_files``, ``data``.
    """
    dest.mkdir(parents=True, exist_ok=True)
    base = dest / "src" if group else dest
    base.mkdir(parents=True, exist_ok=True)
    for entry in sorted(bench.directory.iterdir()):
        if not entry.is_file():
            continue
        if entry.name in ("Makefile", "opts.mk"):
            continue
        shutil.copy2(entry, base / entry.name)
    for entry in sorted(bench.directory.iterdir()):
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
        wanted_modules.update(_IMPORT_RE.findall(text))
    have = {path.stem for path in staged_hs}
    parent = bench.directory.parent
    for module in sorted(wanted_modules):
        if "." in module or module in have:
            continue
        for suffix in (".hs", ".lhs"):
            donor = parent / f"{module}{suffix}"
            if donor.is_file() and not (dest / donor.name).exists():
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
    return {"main": main, "base": base, "roots": roots, "hs_files": hs_files,
            "c_files": c_files, "data": data}


def farm_entries(plan: dict) -> list[Path]:
    """Staged data entries (files and directories) for the run-time farm.

    nofib programs open data files by paths relative to the benchmark
    directory (``runtime_files/animals``) or take them as relative argv
    arguments and may echo those arguments into stdout (``mate`` prints
    ``File: runtime_files/heathcote3.prob``). The sandboxed run executes
    with ``cwd`` in a private run directory, so the farm replicates the
    staged data entries there. Sources, goldens, stdin files, and build
    metadata are excluded; only genuine data entries are copied.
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


def language_flags(plan: dict, make_text: str) -> tuple[list[str], bool, bool]:
    """Extra GHC flags from Makefile/source inspection.

    ``-XCPP`` is passed when the Makefile names a preprocessor option or any
    source carries ``#`` directives; ``-XNPlusKPatterns`` when a source uses
    legacy ``(n+k)`` patterns; ``*_HC_OPTS`` tokens (e.g. ``-H110m``) are
    passed through. Returns ``(flags, needs_nplusk, needs_xcpp)``.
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


def _start_fresh_driver(java: str) -> FullBackendDriver:
    """Start a new warm batch driver (raises on refusal or startup failure)."""
    driver = FullBackendDriver(java=java)
    driver.start()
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
    instead of burning a JVM start per benchmark. Returns
    ``(response, note, restarted)``; ``response`` is None on failure.
    """
    if instance is None:
        if holder is not None:
            note = holder.get("driver_note") or "full-backend driver unavailable"
            return None, note, False
        return None, "full-backend driver unavailable", False
    try:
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
        fresh = _start_fresh_driver(holder["java"])
        holder["driver"] = fresh
    except Exception as exc:  # noqa: BLE001
        holder["driver_note"] = f"driver restart failed: {exc}"
        return None, f"{note}; driver restart failed: {exc}", True
    try:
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


def compile_jvm(
    driver: FullBackendDriver | dict | None,
    bench_id: str,
    plan: dict,
    extra_flags: list[str],
    build_dir: Path,
    out_jar: Path,
    timeout: float,
) -> dict:
    """Compile through the shared warm driver; package a self-contained JAR.

    Runs the pinned ``ghc-jvm-frontend`` (``--jstg-out``) on the staged
    sources, compiles the emitted JSTG with the warm batch driver, and merges
    the raw jar with the RTS into a self-contained ``java -jar`` program.
    Companion C sources ride along as a user FFI dylib when present.
    ``driver`` is a ``FullBackendDriver``, a restartable holder dict
    (``{"java", "driver", "restarts", "max_restarts"}``), or None.
    """
    holder = driver if isinstance(driver, dict) else None
    instance = holder.get("driver") if holder is not None else driver
    if plan["main"] is None:
        return {"status": "missing-prerequisite", "note": "no Haskell sources staged"}
    module = main_module_of(plan["main"])
    if module != "Main":
        return {"status": "compile-failed",
                "note": f"non-Main entry module {module!r}; jar entry is Main.main"}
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
    argv = [
        frontend, "--jstg-out", str(jstg_dir), "-no-link",
        "-outputdir", str(ghc_dir),
        *[f"-i{root}" for root in plan["roots"]], "-O1",
        *extra_flags,
        *[str(path) for path in plan["hs_files"]],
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
                "note": f"ghc-jvm-frontend failed: {tail}"}
    emitted = sorted(jstg_dir.glob("*.jstg.json"))
    if not emitted:
        return {"status": "compile-failed",
                "note": "ghc-jvm-frontend produced no JSTG"}
    raw_jar = build_dir / "raw_program.jar"
    response, compile_note, restarted = _driver_compile(
        holder, instance, f"nofib:{bench_id}", emitted, raw_jar
    )
    if response is None:
        status = ("compile-timeout" if compile_note and "timed out" in compile_note
                  else "compile-failed")
        outcome: dict = {"status": status, "note": compile_note,
                         "driver_restarted": restarted}
        return outcome
    if response.get("status") != "ok" or not raw_jar.is_file():
        return {"status": "compile-failed",
                "note": f"batch driver refused: {response.get('status')}: "
                        f"{response.get('message')}",
                "driver_restarted": restarted}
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
    return {"status": "ok", "wall_ns": wall_ns,
            "jar_bytes": out_jar.stat().st_size,
            "driver_restarted": restarted}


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


def jvm_argv(java: str, jar: Path) -> list[str]:
    """Launch argv for a self-contained JVM program JAR (native profile)."""
    return [
        java, "-Xrs", "-Dghcjvm.reexec.granted=1",
        *jvm_profile_defines("native"),
        "--enable-native-access=ALL-UNNAMED",
        "-Xmx1g", "-jar", str(jar),
    ]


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
) -> tuple[jvm_sandbox.Record, float]:
    """Run one program inside ``jvm_sandbox.launch``; return ``(record, ms)``.

    With ``run_cwd`` the program executes through a ``/bin/bash`` wrapper
    that first ``cd``s into the staged benchmark directory (a fork-free
    shell builtin, so the sandbox's ``process-fork`` denial is untouched)
    and then ``exec``s the program, with ``stdin_path`` fed through an
    ``exec ... < file`` redirect (``launch`` owns the child stdin as
    ``/dev/null``). The staged directory keeps nofib's layout, so programs
    opening data by benchmark-relative paths (``expert``'s
    ``runtime_files/animals``) or echoing relative argv data paths into
    stdout (``mate``) behave exactly as under nofib. The shell is the
    profile's allowed executable, every staged source joins the allowlisted
    ``readable`` set, and an ``extra`` rule allowlists ``process-exec`` of
    exactly the wrapped program (the same privilege a direct launch grants
    its executable). ``/bin/sh`` is avoided: ``sandbox-exec`` fails its
    ``bash``-variant resolution for ``sh``. The child session is tracked in
    ``_ACTIVE_CHILD_PGIDS`` for the whole run.
    """
    env_extra: dict[str, str] | None = {"HOME": str(home)} if home is not None else None
    with _child_session_scope() as started:
        start_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
        if stdin_path is None and run_cwd is None:
            record = jvm_sandbox.launch(
                argv, readable=readable, timeout=timeout,
                cpu_seconds=cpu_seconds, jdk=jdk, started=started,
                env_extra=env_extra,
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
                env_extra=env_extra,
                extra=(f'(allow process-exec (literal "{target_literal}"))',),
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


def run_benchmark(
    bench: NofibBenchmark,
    *,
    speed: str,
    forks: int,
    ghc: str,
    java: str,
    jdk: Path | None,
    driver: FullBackendDriver | dict | None,
    work_root: Path,
    home: Path,
    run_timeout: float,
    compile_timeout: float,
) -> dict:
    """Compile and run one benchmark natively and on the JVM; verdict included.

    ``driver`` is a ``FullBackendDriver``, a restartable holder dict, or
    None (JVM side recorded as missing-prerequisite)."""
    stem = bench.directory.name
    mode, args = resolve_speed_args(bench.make, speed)
    prog_args, rts_args = split_rts_args(bench.make.get("prog_args", []))
    golden_path = golden_for(bench.directory, stem, speed)
    stdin_path = stdin_for(bench.directory, stem, speed, bench.make)
    golden_bytes = golden_path.read_bytes() if golden_path else None

    bench_work = work_root / bench.category / bench.name.replace("/", "_")
    stage_dir = bench_work / "stage"
    build_dir = bench_work / "build"
    for path in (stage_dir, build_dir):
        if path.exists():
            shutil.rmtree(path, ignore_errors=True)
        path.mkdir(parents=True, exist_ok=True)
    is_group_child = bool(_read_subdirs(bench.directory.parent / "Makefile"))
    plan = stage_benchmark(bench, stage_dir, group=is_group_child)
    lang_flags, needs_nplusk, needs_xcpp = language_flags(plan, bench.make.get("text", ""))
    hc_opts = list(bench.make.get("hc_opts", []))
    staged_stdin = None
    if stdin_path is not None:
        staged_stdin = plan["base"] / stdin_path.name

    record: dict = {
        "benchmark": bench.name,
        "category": bench.category,
        "mode": mode,
        "speed": speed,
        "args": args,
        "prog_args": prog_args,
        "rts_args": rts_args,
        "golden": golden_path.name if golden_path else None,
        "stdin": stdin_path.name if stdin_path else None,
        "src_files": sorted(path.name for path in plan["hs_files"]),
        "c_files": sorted(path.name for path in plan["c_files"]),
        "data_files": plan["data"],
        "extra_ghc_flags": lang_flags + hc_opts,
        "needs_nplusk": needs_nplusk,
        "needs_xcpp": needs_xcpp,
    }

    out_bin = build_dir / "program_native"
    native_compile = compile_native(
        ghc, plan, lang_flags, hc_opts, out_bin, build_dir / "native-obj",
        compile_timeout,
    )
    record["native_compile"] = native_compile

    out_jar = build_dir / "program.jar"
    jvm_compile = compile_jvm(
        driver, f"{bench.category}/{bench.name}", plan, lang_flags,
        build_dir, out_jar, compile_timeout,
    )
    record["jvm_compile"] = jvm_compile

    native_runs: list[dict] = []
    jvm_runs: list[dict] = []
    run_argv = [*args, *prog_args]
    farm = farm_entries(plan)
    record["data_farm"] = [entry.name for entry in farm]
    run_cwd = plan["base"] if (farm or staged_stdin is not None) else None
    record["run_cwd"] = "staged" if run_cwd is not None else "sandbox-work"
    native_ok = (
        native_compile.get("status") == "ok" and out_bin.is_file()
    )
    jvm_ok = jvm_compile.get("status") == "ok" and out_jar.is_file()
    if native_ok:
        try:
            readable = native_readable(out_bin)
        except Exception as exc:  # noqa: BLE001
            readable = []
            native_runs.append({"fork": 0, "error": f"native-inputs failed: {exc}"})
        for extra_input in [*plan["roots"], *([staged_stdin] if staged_stdin else [])]:
            if extra_input not in readable:
                readable = [*readable, extra_input]
        for fork in range(forks):
            if native_runs and native_runs[-1].get("error"):
                break
            argv = [str(out_bin), *rts_args_for_native(run_argv, rts_args)]
            try:
                rec, wall_ms = launch_program(
                    argv, readable=readable, stdin_path=staged_stdin,
                    run_cwd=run_cwd, timeout=run_timeout,
                    cpu_seconds=int(run_timeout), jdk=None, home=home,
                )
                native_runs.append({
                    "fork": fork, "status": rec.status, "ended": rec.ended,
                    "wall_ms": wall_ms, "stdout_bytes": len(rec.stdout),
                    "stderr_tail": rec.stderr.decode("utf-8", "replace")[-500:],
                })
                if fork == 0:
                    record["native_stdout_bytes"] = len(rec.stdout)
                    record["_native_stdout"] = rec.stdout
            except Exception as exc:  # noqa: BLE001
                native_runs.append({"fork": fork, "error": str(exc)})
                break
    if jvm_ok:
        readable = [out_jar, *plan["roots"]]
        if staged_stdin is not None:
            readable.append(staged_stdin)
        for fork in range(forks):
            argv = [*jvm_argv(java, out_jar), *run_argv]
            try:
                rec, wall_ms = launch_program(
                    argv, readable=readable, stdin_path=staged_stdin,
                    run_cwd=run_cwd, timeout=run_timeout,
                    cpu_seconds=int(run_timeout), jdk=jdk, home=home,
                )
                jvm_runs.append({
                    "fork": fork, "status": rec.status, "ended": rec.ended,
                    "wall_ms": wall_ms, "stdout_bytes": len(rec.stdout),
                    "stderr_tail": rec.stderr.decode("utf-8", "replace")[-500:],
                })
                if fork == 0:
                    record["jvm_stdout_bytes"] = len(rec.stdout)
                    record["_jvm_stdout"] = rec.stdout
            except Exception as exc:  # noqa: BLE001
                jvm_runs.append({"fork": fork, "error": str(exc)})
                break
    record["native_runs"] = native_runs
    record["jvm_runs"] = jvm_runs
    native_ms = [run["wall_ms"] for run in native_runs if "wall_ms" in run]
    jvm_ms = [run["wall_ms"] for run in jvm_runs if "wall_ms" in run]
    record["native_ms_median"] = _median(native_ms)
    record["jvm_ms_median"] = _median(jvm_ms)
    if record["native_ms_median"] and record["jvm_ms_median"]:
        record["ratio_jvm_native"] = (
            record["jvm_ms_median"] / record["native_ms_median"]
        )
    else:
        record["ratio_jvm_native"] = None

    if not native_ok:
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
        verdict = decide(
            native_runs[0]["status"], native_runs[0]["ended"], record.pop("_native_stdout", b""),
            jvm_runs[0]["status"], jvm_runs[0]["ended"], record.pop("_jvm_stdout", b""),
            golden_bytes,
        )
        record.update(verdict)
        record["stdout_bytes"] = record.get("native_stdout_bytes")
    record.pop("_native_stdout", None)
    record.pop("_jvm_stdout", None)
    return record


def rts_args_for_native(run_argv: list[str], rts_args: list[str]) -> list[str]:
    """Native argv: RTS segment wrapped in ``+RTS ... -RTS`` after program args."""
    if not rts_args:
        return list(run_argv)
    return [*run_argv, "+RTS", *rts_args, "-RTS"]


# ---------------------------------------------------------------------------
# Provenance, campaign loop, and report
# ---------------------------------------------------------------------------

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
                 f"run-timeout={campaign.get('run_timeout')}s, "
                 f"compile-timeout={campaign.get('compile_timeout')}s._")
    lines.append("")
    lines.append("## Toolchain pins and provenance (INV-COMP-003)")
    lines.append("")
    lines.append("| Property | Value |")
    lines.append("| --- | --- |")
    lines.append(f"| GHC source profile | {provenance.get('native_ghc', '?')} |")
    lines.append(f"| nofib source | {provenance.get('nofib_root', '?')} |")
    lines.append(f"| ghc-jvm frontend | {provenance.get('frontend_version', provenance.get('ghc_jvm_frontend', '?'))} |")
    lines.append(f"| JSTG ABI | driver-reported (see JSON `driver_info`) |")
    lines.append(f"| RTS ABI | self-contained JAR, `ghcjvm.rts.JarMain`, native profile |")
    jvm_version = str(provenance.get("jvm_version", "?")).splitlines()
    lines.append(f"| JVM version | {(jvm_version[0] if jvm_version else '?')} |")
    lines.append(f"| 64-bit machine model | {provenance.get('machine', '?')} ({provenance.get('platform', '?')}) |")
    lines.append(f"| Pure/native platform profile | {provenance.get('profile', 'native')} |")
    lines.append("")
    lines.append("Method: each benchmark compiles with native GHC `-O1` and with "
                 "the warm `FullBackendDriver` pipeline (`ghc-jvm-frontend` "
                 "`--jstg-out` + batch JSTG compile + `package_self_contained_jar`); "
                 "both artifacts run inside `jvm_sandbox.launch` with "
                 "`agent_env.sanitize_env()` (`-Xrs -Dghcjvm.reexec.granted=1 "
                 "`--enable-native-access=ALL-UNNAMED -Xmx1g`), program args from "
                 "`FAST_OPTS`/`NORM_OPTS` (+ non-RTS `PROG_ARGS` to both sides), "
                 "`+RTS ... -RTS` segments to the native binary only (no GHC RTS "
                 "flag surface exists on the JVM; the split is recorded per "
                 "benchmark), and stdin fed from the speed-appropriate stdin file "
                 "when the benchmark ships one. Each run executes with its cwd "
                 "in the staged benchmark directory through a fork-free "
                 "`cd && exec` wrapper, so benchmark-relative data paths "
                 "resolve exactly as under nofib. Verdict `ok (byte-identical)` "
                 "requires `status == 0 and ended is None` on both sides, "
                 "`jvm_stdout == native_stdout`, and golden agreement when a "
                 "speed-appropriate golden ships. Failures are recorded with "
                 "exact blockers and never averaged in (INV-TEST-002).")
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
    lines.append("")
    lines.append("## Per-benchmark results")
    lines.append("")
    lines.append("| Benchmark | Category | Args/mode | Native compile (s) | JVM compile (s) "
                 "| Native runtime (ms) | JVM runtime (ms) | JVM/Native | Stdout bytes | Status |")
    lines.append("| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |")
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
    lines.append("nix develop -c python3 scripts/run_nofib.py "
                 f"--speed {campaign.get('speed')} --forks {campaign.get('forks')}")
    lines.append("```")
    lines.append("")
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text("\n".join(lines), encoding="utf-8")


def run_campaign(args: argparse.Namespace) -> int:
    """Execute the campaign; write JSON results and the Markdown baseline."""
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
    java, jdk = resolve_java(args.java)

    work_root = Path(tempfile.mkdtemp(prefix="nofib-campaign-"))
    home = work_root / "home"
    home.mkdir(parents=True, exist_ok=True)
    holder: dict = {"java": java, "driver": None, "restarts": 0,
                    "max_restarts": 3}
    driver_error: str | None = None
    try:
        candidate = FullBackendDriver(java=java)
        try:
            candidate.start()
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
        for bench in benchmarks:
            try:
                record = run_benchmark(
                    bench, speed=args.speed, forks=args.forks, ghc=ghc,
                    java=java, jdk=jdk, driver=holder, work_root=work_root,
                    home=home, run_timeout=args.run_timeout,
                    compile_timeout=args.compile_timeout,
                )
            except Exception as exc:  # noqa: BLE001
                record = {
                    "benchmark": bench.name, "category": bench.category,
                    "ok": False, "status": "blocked: harness-error",
                    "byte_identical": False, "golden_match": "n/a",
                    "blocker": f"harness-error:{exc}",
                    "native_compile": {"status": "harness-error"},
                    "jvm_compile": {"status": "harness-error"},
                }
            records.append(record)
            print(
                f"[{record['category']}/{record['benchmark']}] "
                f"{record.get('status')} "
                f"(native {record.get('native_ms_median')}ms / "
                f"jvm {record.get('jvm_ms_median')}ms)",
                flush=True,
            )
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
    campaign = {
        "started_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "speed": args.speed,
        "forks": args.forks,
        "run_timeout": args.run_timeout,
        "compile_timeout": args.compile_timeout,
        "categories": list(categories),
        "only": only,
        "driver_restarts": holder.get("restarts", 0),
        "provenance": provenance,
        "summary": summary,
        "results": records,
    }
    out_json = Path(args.out)
    out_json.parent.mkdir(parents=True, exist_ok=True)
    out_json.write_text(json.dumps(campaign, indent=2), encoding="utf-8")
    write_report(Path(args.report), provenance, summary, records, campaign)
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
    parser.add_argument("--speed", default="fast", choices=("fast", "norm"),
                        help="FAST_OPTS (default) or NORM_OPTS with fallback")
    parser.add_argument("--forks", type=int, default=2,
                        help="sandboxed runs per side (median reported)")
    parser.add_argument("--run-timeout", type=float, default=120.0,
                        help="wall/CPU seconds per sandboxed program run")
    parser.add_argument("--compile-timeout", type=float, default=600.0,
                        help="seconds per compiler invocation")
    parser.add_argument("--ghc", default=None, help="native GHC binary")
    parser.add_argument("--java", default=None, help="java launcher for JVM runs")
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
