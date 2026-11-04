#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Phase 28: stock upstream ``runtests.py`` execution with a warm-JVM ``$HC``.

Runs the UNMODIFIED pinned ``testsuite/driver/runtests.py`` with
``--threads=8`` across 34 upstream suites (1174 ``test(`` declarations)::

    codeGen/should_run codeGen/should_compile codeGen/should_fail
    primops/should_run primops/should_compile
    numeric/should_run numeric/should_compile
    simplCore/should_run concurrent/should_run ffi/should_run
    array/should_run deSugar/should_run deriving/should_run
    typecheck/should_run cpranal/should_run dmdanal/should_run
    arityanal/should_run callarity/should_run simplStg/should_run
    mdo/should_run arrows/should_run patsyn/should_run
    overloadedlists/should_run overloadedrecflds/should_run
    overloadedstrings/should_run qualifieddo/should_run
    type-data/should_run unlifted-datatypes/should_run linear/should_run
    dependent/should_run indexed-types/should_run parser/should_run
    partial-sigs/should_run simd/should_run

``$HC`` is ``scripts/ghc_testsuite_hc_wrapper.py`` (configured by
``tests/ghc-testsuite/jvm-fast-config.py``): each test compiles through
``ghc-jvm-frontend`` plus one warm ``UpstreamTestsuiteBatchDriver`` TCP
daemon (``--port 0``), and each linked program runs under
``ghcjvm.rts.StockTestsuiteLauncher`` inside the product sandbox profile.

Usage:
  python3 -B scripts/run_stock_ghc_testsuite.py --run [--threads 8]
      [--suite <suite>...] [--only <test>...] [--write] [--timeout S]
  python3 -B scripts/run_stock_ghc_testsuite.py --check

``--run`` starts the daemon once, prepares owned scratch under
``.build/tmp/`` (daemon config, ``discovery/`` suite symlinks, upstream
timeout tool), invokes stock ``runtests.py`` via ``procgroup.run``, and
parses ``summary.txt`` / ``junit.xml`` / the 34 live ``all.T`` files.
``--write`` additionally writes ``docs/reports/ghc-stock-runtests.json``
and ``docs/reports/GHC-STOCK-RUNTESTS.md``. ``--check`` validates the
committed reports without re-running anything, verifying
``framework_failures == 0`` alongside exact sum invariants and markdown
sync. Make ``pre_cmd`` setups run with exact GHC ``-c`` semantics (real
frontend, no linkability gate), so scaffolding succeeds wherever real
``ghc -c`` succeeds; graded test compiles keep the full wrapper verdict.

Exit status: 0 only when the run completed with zero framework failures
(unexpected test failures are reported data, not an infra failure); 1 on
driver/infra errors; 2 when framework failures occurred.
"""
from __future__ import annotations

import argparse
import datetime as datetime_mod
import hashlib
import json
import os
import queue
import re
import shutil
import signal
import socket
import stat
import subprocess
import sys
import threading
from pathlib import Path
from xml.etree import ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402 -- whole-process-group timeouts
from build_testsuite_closure import ensure_testsuite_closure  # noqa: E402
from ghc_jvm import build_env  # noqa: E402 -- credential-free build env

PINNED_SOURCE = Path(
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
RUNTESTS = PINNED_SOURCE / "testsuite/driver/runtests.py"
RUNTESTS_SHA256 = (
    "213f99b423da6be1bee168e134ffdddd4e2185aef738d0b7240607ba8c670013")
CONFIG_GHC_SHA256 = (
    "ebcd7e709f6efe0cf149d7fd36fa8a99f4aa3763fd3b28a4015b391c6582ed08")
TIMEOUT_PY_SHA256 = (
    "937339b90141a3d0450ae4b86d49446c316f3a6d667693dee7d32431e5279d17")

SUITES = [
    "codeGen/should_run",
    "codeGen/should_compile",
    "codeGen/should_fail",
    "primops/should_run",
    "primops/should_compile",
    "numeric/should_run",
    "numeric/should_compile",
    "simplCore/should_run",
    "concurrent/should_run",
    "ffi/should_run",
    "array/should_run",
    "deSugar/should_run",
    "deriving/should_run",
    "typecheck/should_run",
    "cpranal/should_run",
    "dmdanal/should_run",
    "arityanal/should_run",
    "callarity/should_run",
    "simplStg/should_run",
    "mdo/should_run",
    "arrows/should_run",
    "patsyn/should_run",
    "overloadedlists/should_run",
    "overloadedrecflds/should_run",
    "overloadedstrings/should_run",
    "qualifieddo/should_run",
    "type-data/should_run",
    "unlifted-datatypes/should_run",
    "linear/should_run",
    "dependent/should_run",
    "indexed-types/should_run",
    "parser/should_run",
    "partial-sigs/should_run",
    "simd/should_run",
]

TOP_LINKS = ["codeGen", "primops", "numeric", "simplCore", "concurrent",
             "ffi", "array", "deSugar", "deriving", "typecheck", "cpranal",
             "dmdanal", "arityanal", "callarity", "simplStg", "mdo",
             "arrows", "patsyn", "overloadedlists", "overloadedrecflds",
             "overloadedstrings", "qualifieddo", "type-data",
             "unlifted-datatypes", "linear", "dependent", "indexed-types",
             "parser", "partial-sigs", "simd"]

FAST_CONFIG = ROOT / "tests/ghc-testsuite/jvm-fast-config.py"
JSON_PATH = ROOT / "docs/reports/ghc-stock-runtests.json"
MD_PATH = ROOT / "docs/reports/GHC-STOCK-RUNTESTS.md"
ABI_JAVA = ROOT / "jvm/rts/src/ghcjvm/rts/Abi.java"
DRIVER_JAVA = ROOT / ("jvm/compiler/test/ghcjvm/compiler/"
                      "UpstreamTestsuiteBatchDriver.java")

SCHEMA = 1
DEFAULT_THREADS = 8
CONFIG_TIMEOUT = 35
CALIBRATE_SECONDS = "300"
RUN_TIMEOUT = 10800
DRIVER_START_TIMEOUT = 600


def sha_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for block in iter(lambda: stream.read(1048576), b""):
            digest.update(block)
    return digest.hexdigest()


def build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT", str(ROOT / ".build"))
    return Path(raw).resolve()


def read_abi_constants(path: Path | None = None) -> dict[str, str]:
    """Live ``JSTG_ABI`` / ``RTS_ABI`` constants from ``Abi.java``."""
    text = (Path(path) if path is not None else ABI_JAVA).read_text(
        encoding="utf-8")
    out: dict[str, str] = {}
    for const in ("JSTG_ABI", "RTS_ABI"):
        m = re.search(r"public\s+static\s+final\s+String\s+" + const
                      + r"\s*=\s*\"([^\"]+)\"", text)
        if m is None:
            raise ValueError(f"{const} not found in {ABI_JAVA}")
        out[const] = m.group(1)
    return out


def count_declarations(text: str) -> int:
    """Naive declaration denominator: every ``test(`` substring occurrence."""
    return len(re.findall(r"test\(", text))


def suite_test_names(text: str) -> list[str]:
    """Declared test names: direct ``test('NAME'`` plus helper calls such as
    ``check_bounds_test('NAME'`` (whose call text contains ``test('``)."""
    return re.findall(r"test\(\s*['\"]([^'\"]+)['\"]", text)


def live_declarations() -> dict[str, int]:
    out: dict[str, int] = {}
    for suite in SUITES:
        text = (PINNED_SOURCE / "testsuite/tests" / suite / "all.T"
                ).read_text(encoding="utf-8")
        out[suite] = count_declarations(text)
    return out


# ---------------------------------------------------------------------------
# Warm-daemon lifecycle
# ---------------------------------------------------------------------------

class WarmDriver:
    """One warm ``UpstreamTestsuiteBatchDriver --port 0`` for a whole run."""

    def __init__(self, root: Path):
        self.root = root
        self.build = build_root()
        self.proc: subprocess.Popen | None = None
        self.info: dict = {}

    def start(self) -> dict:
        ensure_testsuite_closure(self.build)
        cp = (f"{self.build}/jvm/rts:{self.build}/jvm/compiler:"
              f"{self.build}/jvm/compiler-test")
        java_home = os.environ.get("JAVA_HOME", "")
        java_bin = f"{java_home}/bin/java" if java_home else "java"
        port_file = self.build / "tmp" / f"stock-port-{os.getpid()}.txt"
        port_file.parent.mkdir(parents=True, exist_ok=True)
        if port_file.exists():
            port_file.unlink()
        self.proc = subprocess.Popen(
            [java_bin, "-Xmx2g", "-XX:ActiveProcessorCount=4",
             f"-Djava.io.tmpdir={self.build}/tmp",
             "-cp", cp,
             "ghcjvm.compiler.UpstreamTestsuiteBatchDriver",
             "--port", "0", "--port-file", str(port_file)],
            stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL, text=True, bufsize=1,
            cwd=str(self.root), env=build_env(),
            start_new_session=True)
        assert self.proc.stdout is not None
        line = _readline(self.proc, DRIVER_START_TIMEOUT)
        try:
            ready = json.loads(line)
        except json.JSONDecodeError:
            self.stop()
            raise RuntimeError(
                f"driver startup produced no READY line: {line[:200]}")
        if ready.get("event") != "ready":
            self.stop()
            raise RuntimeError(f"driver fatal at startup: {ready}")
        self.info = ready
        return ready

    def stop(self) -> None:
        proc, self.proc = self.proc, None
        if proc is None:
            return
        port = self.info.get("port") if isinstance(self.info, dict) else None
        if port is not None:
            try:
                sock = socket.create_connection(("127.0.0.1", int(port)),
                                                timeout=10)
                with sock:
                    sock.sendall(b'{"cmd":"quit"}\n')
            except OSError:
                pass
        try:
            proc.wait(timeout=120)
            return
        except subprocess.TimeoutExpired:
            pass
        try:
            os.killpg(os.getpgid(proc.pid), signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait(timeout=30)


def _readline(proc: subprocess.Popen, timeout: float) -> str:
    holder: queue.Queue[str] = queue.Queue()

    def _read() -> None:
        try:
            holder.put(proc.stdout.readline())  # type: ignore[union-attr]
        except Exception as exc:  # noqa: BLE001
            holder.put(f"__ERROR__ {exc}")

    t = threading.Thread(target=_read, daemon=True)
    t.start()
    try:
        line = holder.get(timeout=timeout)
    except queue.Empty:
        raise RuntimeError("driver read timed out")
    if line.startswith("__ERROR__"):
        raise RuntimeError(line)
    if line == "":
        raise RuntimeError("driver exited (EOF on stdout)")
    return line


# ---------------------------------------------------------------------------
# Scratch setup
# ---------------------------------------------------------------------------

def prepare_scratch(scratch: Path, driver_info: dict) -> dict:
    """Create the owned scratch tree; return run-path bindings."""
    if scratch.exists():
        raise RuntimeError(f"scratch already exists: {scratch}")
    discovery = scratch / "discovery"
    discovery.mkdir(parents=True)
    # Caller-owned TMPDIR/HOME for the upstream tempfile use
    # (config.local = False): testdirs land here, never in /tmp or the
    # read-only symlinked discovery tree.
    owned_tmp = scratch / "tmp"
    owned_home = scratch / "home"
    owned_tmp.mkdir()
    owned_home.mkdir()
    for link in TOP_LINKS:
        target = PINNED_SOURCE / "testsuite/tests" / link
        if not (target / "should_run" / "all.T").is_file() \
                and not target.is_dir():
            raise RuntimeError(f"upstream suite dir missing: {target}")
        (discovery / link).symlink_to(target, target_is_directory=True)
    timeout_src = PINNED_SOURCE / "testsuite/timeout/timeout.py"
    if sha_file(timeout_src) != TIMEOUT_PY_SHA256:
        raise RuntimeError("pinned testsuite/timeout/timeout.py hash mismatch")
    timeout_prog = scratch / "timeout"
    body = timeout_src.read_bytes().split(b"\n", 1)
    timeout_prog.write_bytes(
        b"#!" + sys.executable.encode("ascii") + b"\n" + body[1])
    timeout_prog.chmod(0o700)
    (scratch / "calibrate.out").write_text(CALIBRATE_SECONDS + "\n",
                                           encoding="utf-8")
    # Single-path TEST_HC shim for make-based pre_cmd setups: upstream
    # boilerplate.mk runs `which` on TEST_HC, so the multi-word
    # "<python> -B <wrapper>" form cannot survive there. The shim calls the
    # wrapper's setup-only entry point, which has exact GHC `-c` semantics
    # (real frontend to .hi/.o, no daemon linkability gate): unresolved
    # foreign imports and out-of-closure boot imports are fine at setup
    # time, exactly as under real `ghc -c`. Graded test compiles never
    # take this path -- they keep the full wrapper verdict.
    test_hc_shim = scratch / "ghc-setup-hc"
    test_hc_shim.write_text(
        f"#!{sys.executable} -B\n"
        "import importlib.util\n"
        "import sys\n"
        f"WRAPPER = {str(ROOT / 'scripts' / 'ghc_testsuite_hc_wrapper.py')!r}\n"
        "_spec = importlib.util.spec_from_file_location(\n"
        "    'phase28_setup_hc', WRAPPER)\n"
        "_mod = importlib.util.module_from_spec(_spec)\n"
        "_spec.loader.exec_module(_mod)\n"
        "raise SystemExit(_mod.setup_only_compile(sys.argv[1:]))\n",
        encoding="utf-8")
    test_hc_shim.chmod(0o755)
    # Parse-time-only scaffolding for make-based pre_cmd setups: upstream
    # boilerplate.mk hard-errors when ghc-pkg/hsc2hs/hp2ps/hpc are not
    # executable, and remakes an (unwritable, read-only TOP) ghc-config.mk
    # when it is missing. The reached setup recipes invoke only TEST_HC,
    # so these stubs are never executed by a passing setup; if anything
    # ever invokes one, it refuses loudly instead of silently succeeding.
    tool_stubs: dict[str, Path] = {}
    for tool in ("ghc-pkg", "hsc2hs", "hp2ps", "hpc"):
        stub = scratch / f"stock-{tool}-stub"
        stub.write_text(
            "#!/bin/sh\n"
            f"echo 'ghc-jvm-stock: {tool} is not supported in this "
            "recipe' >&2\n"
            "exit 1\n",
            encoding="utf-8")
        stub.chmod(0o755)
        tool_stubs[tool] = stub
    ghc_config_mk = scratch / "ghc-config.mk"
    ghc_config_mk.write_text(
        "# Phase 28: pre-seeded so make-based pre_cmd setups skip the\n"
        "# read-only-TOP ghc-config rebuild; the reached setup recipes\n"
        "# invoke only TEST_HC and read no config bindings.\n",
        encoding="utf-8")
    for key in ("frontend", "rts_jar", "bc_jar", "compiler_test_cp",
                "posi_lib", "java_bin"):
        if not driver_info.get(key):
            raise RuntimeError(f"driver ready line is missing {key!r}")
    stock_config = {
        "port": driver_info["port"],
        "frontend": driver_info["frontend"],
        "rts_jar": driver_info["rts_jar"],
        "bc_jar": driver_info["bc_jar"],
        "compiler_test_cp": driver_info["compiler_test_cp"],
        "posi_lib": driver_info["posi_lib"],
        "java_bin": driver_info["java_bin"],
        "ghc_version": "9.14",
    }
    if sha_file(RUNTESTS) != RUNTESTS_SHA256:
        raise RuntimeError("unmodified runtests.py hash mismatch")
    (scratch / "stock-config.json").write_text(
        json.dumps(stock_config, indent=2) + "\n", encoding="utf-8")
    return {"scratch": scratch, "discovery": discovery,
            "timeout_prog": timeout_prog, "stock_config":
            scratch / "stock-config.json",
            "owned_tmp": owned_tmp, "owned_home": owned_home,
            "test_hc_shim": test_hc_shim, "tool_stubs": tool_stubs,
            "ghc_config_mk": ghc_config_mk}


# ---------------------------------------------------------------------------
# Stock driver invocation
# ---------------------------------------------------------------------------

def run_runtests(paths: dict, suites: list[str], only: list[str],
                 threads: int, run_timeout: int) -> int:
    """Invoke unmodified ``runtests.py``; return its exit code."""
    scratch: Path = paths["scratch"]
    argv = [sys.executable, "-B", "-u", str(RUNTESTS),
            "--top", str(PINNED_SOURCE / "testsuite"),
            "--config-file", str(FAST_CONFIG),
            "--threads", str(threads),
            "--way", "normal"]
    for suite in suites:
        argv += ["--rootdir", suite]
    for name in only:
        argv += ["--only", name]
    # runtests.py unconditionally overwrites config.target_wrapper from its
    # own argv, so the config file's "" only survives via this flag.
    argv += ["--target-wrapper", "",
             "--summary-file", str(scratch / "summary.txt"),
             "--junit", str(scratch / "junit.xml"),
             "-e", f"config.timeout={CONFIG_TIMEOUT}",
             "--config", f"timeout_prog={paths['timeout_prog']}"]
    env = dict(os.environ)
    env["GHC_JVM_STOCK_CONFIG"] = str(paths["stock_config"])
    env["TMPDIR"] = str(paths["owned_tmp"])
    env["HOME"] = str(paths["owned_home"])
    # Make-based pre_cmd setups ($MAKE ..._setup) run for real with the
    # setup-only TEST_HC shim (exact GHC `-c` semantics: real frontend,
    # no daemon linkability gate). C steps that follow still fail with the
    # full wrapper's honest refusal (no C toolchain is claimed).
    # TEST_HC_OPTS mirrors compiler_always_flags where the test.mk
    # assignment style lets the environment through. The tool-stub and
    # ghc-config-mk bindings satisfy boilerplate.mk parse-time checks
    # only; the reached setup recipes invoke TEST_HC alone.
    env["MAKE"] = shutil.which("make") or "make"
    env["TEST_HC"] = str(paths["test_hc_shim"])
    env["TEST_HC_OPTS"] = ("-O0 -fno-dump-with-ways -no-user-package-db "
                           "-fno-warn-missed-specialisations "
                           "-fshow-warning-groups -fdiagnostics-color=never "
                           "-fno-diagnostics-show-caret "
                           "-fprint-error-index-links=never -Werror=compat "
                           "-dno-debug-output")
    stubs = paths["tool_stubs"]
    env["GHC_PKG"] = str(stubs["ghc-pkg"])
    env["HSC2HS"] = str(stubs["hsc2hs"])
    env["HP2PS_ABS"] = str(stubs["hp2ps"])
    env["HPC"] = str(stubs["hpc"])
    env["ghc_config_mk"] = str(paths["ghc_config_mk"])
    try:
        proc = procgroup.run(argv, cwd=str(paths["discovery"]),
                             timeout=run_timeout, env=env)
    except subprocess.TimeoutExpired as exc:
        print(f"stock-testsuite: runtests.py timed out after {run_timeout}s",
              file=sys.stderr)
        return 124
    except procgroup.CaptureTruncatedError as exc:
        print(f"stock-testsuite: driver output exceeded capture cap: {exc}",
              file=sys.stderr)
        return 1
    sys.stdout.write(proc.stdout)
    sys.stdout.flush()
    if proc.stderr:
        sys.stderr.write(proc.stderr)
        sys.stderr.flush()
    return proc.returncode


# ---------------------------------------------------------------------------
# Result parsing
# ---------------------------------------------------------------------------

_SUMMARY_RES = {
    "total_tests": r"(?m)^\s*(\d+)\s+total tests, which gave rise to\s*$",
    "total_test_cases": r"(?m)^\s*(\d+)\s+test cases, of which\s*$",
    "skipped": r"(?m)^\s*(\d+)\s+were skipped\s*$",
    "missing_libs": r"(?m)^\s*(\d+)\s+had missing libraries\s*$",
    "expected_passes": r"(?m)^\s*(\d+)\s+expected passes\s*$",
    "expected_failures": r"(?m)^\s*(\d+)\s+expected failures\s*$",
    "framework_failures": r"(?m)^\s*(\d+)\s+caused framework failures\s*$",
    "framework_warnings": r"(?m)^\s*(\d+)\s+caused framework warnings\s*$",
    "unexpected_passes": r"(?m)^\s*(\d+)\s+unexpected passes\s*$",
    "unexpected_failures": r"(?m)^\s*(\d+)\s+unexpected failures\s*$",
    "unexpected_stat_failures":
        r"(?m)^\s*(\d+)\s+unexpected stat failures\s*$",
    "fragile": r"(?m)^\s*(\d+)\s+fragile tests\s*$",
}

_SECTION_RES = {
    "unexpected_passes": r"(?m)^Unexpected passes:\n((?:   .*\n)+)",
    "unexpected_failures": r"(?m)^Unexpected failures:\n((?:   .*\n)+)",
    "unexpected_stat_failures":
        r"(?m)^Unexpected stat failures:\n((?:   .*\n)+)",
    "framework_failures": r"(?m)^Framework failures:\n((?:   .*\n)+)",
    "framework_warnings": r"(?m)^Framework warnings:\n((?:   .*\n)+)",
}

# Directories may contain spaces (upstream "test   spaces"); the test name
# charset is restricted instead (verified across all 34 suites), so the
# greedy directory still ends at the last two-space separator.
_ENTRY_RE = re.compile(r"^   (.*)  ([A-Za-z0-9_'.-]+) \[(.*)\] \((\S+)\)\s*$")


def parse_summary(text: str) -> dict:
    """Totals plus per-entry ``(directory, test, reason, way)`` sections."""
    totals: dict[str, int] = {}
    for key, pattern in _SUMMARY_RES.items():
        m = re.search(pattern, text)
        if m is None:
            raise ValueError(f"summary.txt is missing: {key}")
        totals[key] = int(m.group(1))
    sections: dict[str, list[dict]] = {}
    for key, pattern in _SECTION_RES.items():
        sections[key] = []
        m = re.search(pattern, text)
        if m is None:
            continue
        for line in m.group(1).splitlines():
            em = _ENTRY_RE.match(line)
            if em is None:
                raise ValueError(f"cannot parse summary entry: {line!r}")
            sections[key].append({"directory": em.group(1),
                                  "test": em.group(2),
                                  "reason": em.group(3),
                                  "way": em.group(4)})
    return {"totals": totals, "sections": sections}


def directory_suite(directory: str) -> str:
    """``codeGen/should_run/cgrun001.run`` -> ``codeGen/should_run``."""
    base = directory[:-len(".run")] if directory.endswith(".run") else directory
    if base in SUITES:
        return base
    parent = str(Path(base).parent)
    if parent in SUITES:
        return parent
    raise ValueError(f"summary directory is outside the 34 suites: {directory}")


def parse_junit(path: Path) -> dict:
    """JUnit cases: ``name="test(way)"`` with outcome from child elements."""
    tree = ET.parse(str(path))
    root = tree.getroot()
    suite_el = root.find("testsuite")
    if suite_el is None:
        raise ValueError("junit.xml has no testsuite element")
    attrs = {k: suite_el.get(k) for k in ("tests", "failures", "errors")}
    cases: list[dict] = []
    for case in suite_el.findall("testcase"):
        name = case.get("name", "")
        m = re.fullmatch(r"(.*)\((.*)\)", name)
        test = m.group(1) if m else name
        way = m.group(2) if m else ""
        failure = case.find("failure")
        error = case.find("error")
        if error is not None:
            outcome = "framework_failure"
            reason = error.get("message", "")
        elif failure is not None:
            kind = failure.get("type", "")
            outcome = {"unexpected failure": "unexpected_failure",
                       "unexpected pass": "unexpected_pass",
                       "stat failure": "unexpected_stat_failure",
                       "fragile failure": "fragile_failure"}.get(kind)
            if outcome is None:
                raise ValueError(f"unknown junit failure type: {kind!r}")
            reason = failure.get("message", "")
        else:
            outcome = "expected_pass"
            reason = ""
        cases.append({"test": test, "way": way, "outcome": outcome,
                      "reason": reason})
    return {"attrs": attrs, "cases": cases}


def name_suite_index() -> dict[str, str]:
    """Map every declared test name to its suite.

    Walks every ``*.T`` under each suite directory: some tests live in
    nested files (e.g. ``codeGen/should_run/T20137/all.T``), and the stock
    driver collects those too. Names are unique across suites; repeats
    inside one suite (live plus commented-out, e.g. ``T7319``) map once.
    """
    index: dict[str, str] = {}
    for suite in SUITES:
        suite_dir = PINNED_SOURCE / "testsuite/tests" / suite
        t_files = sorted(suite_dir.rglob("*.T"))
        if not t_files:
            raise ValueError(f"no .T files under {suite_dir}")
        for t_file in t_files:
            text = t_file.read_text(encoding="utf-8")
            for name in suite_test_names(text):
                if name in index and index[name] != suite:
                    raise ValueError(
                        f"test name {name!r} is declared in {index[name]} "
                        f"and {suite}")
                index[name] = suite
    return index


def driver_capabilities() -> list[str]:
    """Capability flags read from the live driver source (never asserted)."""
    text = DRIVER_JAVA.read_text(encoding="utf-8")
    caps = []
    if '"compile_only"' in text or "compileOnly" in text:
        caps.append("compile_only")
    if "--port" in text and "ServerSocket" in text:
        caps.append("tcp-loopback")
    return sorted(caps)


def java_version(java_bin: str) -> str:
    try:
        proc = subprocess.run([java_bin, "-version"], capture_output=True,
                              text=True, timeout=60)
        first = (proc.stderr or proc.stdout).splitlines()
        return first[0].strip() if first else "unknown"
    except (OSError, subprocess.TimeoutExpired):
        return "unknown"


# ---------------------------------------------------------------------------
# Report building
# ---------------------------------------------------------------------------

def build_report(scratch: Path, threads: int, driver_info: dict) -> dict:
    """Parse scratch outputs into the schema-1 report dict (exact or loud)."""
    summary_text = (scratch / "summary.txt").read_text(encoding="utf-8")
    summary = parse_summary(summary_text)
    junit = parse_junit(scratch / "junit.xml")
    totals = summary["totals"]
    declarations = live_declarations()
    index = name_suite_index()
    abi = read_abi_constants()

    # Per-test records from junit, with suites from the declaration index.
    tests: list[dict] = []
    for case in junit["cases"]:
        suite = index.get(case["test"])
        if suite is None:
            raise ValueError(
                f"junit test {case['test']!r} is not declared in any suite")
        tests.append({"suite": suite, "test": case["test"], "way": case["way"],
                      "outcome": case["outcome"], "reason": case["reason"]})
    tests.sort(key=lambda r: (r["suite"], r["test"]))

    # Cross-check junit cases against the summary sections for unexpected and
    # framework outcomes (both derive from the same TestRun).
    section_outcome = {"unexpected_failures": "unexpected_failure",
                       "unexpected_passes": "unexpected_pass",
                       "unexpected_stat_failures": "unexpected_stat_failure",
                       "framework_failures": "framework_failure"}
    for key, outcome in section_outcome.items():
        section_names = {(e["test"], e["way"])
                         for e in summary["sections"][key]}
        junit_names = {(c["test"], c["way"]) for c in junit["cases"]
                       if c["outcome"] == outcome}
        if section_names != junit_names:
            raise ValueError(
                f"junit/summary mismatch for {key}: "
                f"{sorted(section_names ^ junit_names)[:5]}")

    per_suite: dict[str, dict] = {}
    for suite in SUITES:
        rows = [t for t in tests if t["suite"] == suite]
        per_suite[suite] = {
            "declarations": declarations[suite],
            "expected_passes": sum(1 for t in rows
                                   if t["outcome"] == "expected_pass"),
            "unexpected_failures": sorted(
                t["test"] for t in rows
                if t["outcome"] == "unexpected_failure"),
            "unexpected_passes": sorted(
                t["test"] for t in rows
                if t["outcome"] == "unexpected_pass"),
            "unexpected_stat_failures": sorted(
                t["test"] for t in rows
                if t["outcome"] == "unexpected_stat_failure"),
            "fragile_failures": sorted(
                t["test"] for t in rows
                if t["outcome"] == "fragile_failure"),
            "framework_failures": sorted(
                t["test"] for t in rows
                if t["outcome"] == "framework_failure"),
        }

    # Exact sum invariants: every recorded case is classified exactly once.
    # (Fragile passes are counted in the summary but never recorded in
    # junit, so the case cover uses the junit fragile-failure count.)
    junit_fragile_cover = sum(1 for t in tests
                              if t["outcome"] == "fragile_failure")
    counted = (totals["expected_passes"] + totals["unexpected_failures"]
               + totals["unexpected_passes"]
               + totals["unexpected_stat_failures"] + junit_fragile_cover
               + totals["framework_failures"])
    if counted != len(tests):
        raise ValueError(
            f"summary outcomes ({counted}) do not cover junit cases "
            f"({len(tests)})")
    if (sum(s["expected_passes"] for s in per_suite.values())
            != totals["expected_passes"]):
        raise ValueError("per-suite expected passes do not sum to the total")
    per_suite_total = {"unexpected_failures": "unexpected_failures",
                       "unexpected_passes": "unexpected_passes",
                       "unexpected_stat_failures": "unexpected_stat_failures",
                       "framework_failures": "framework_failures"}
    for key, total_key in per_suite_total.items():
        if sum(len(s[key]) for s in per_suite.values()) != totals[total_key]:
            raise ValueError(f"per-suite {key} does not sum to the total")
    junit_attrs = junit["attrs"]
    if int(junit_attrs["tests"]) != totals["total_tests"]:
        raise ValueError("junit tests attr disagrees with summary total_tests")
    if int(junit_attrs["errors"]) != totals["framework_failures"]:
        raise ValueError("junit errors attr disagrees with framework failures")
    # The junit failures attr counts unexpected failures, stat failures,
    # and unexpected passes only (driver/junit.py); fragile cases are
    # recorded as testcases but excluded from the attr, and the summary
    # "fragile tests" line counts fragile passes too.
    junit_fragile = sum(1 for c in junit["cases"]
                        if c["outcome"] == "fragile_failure")
    if junit_fragile > totals["fragile"]:
        raise ValueError("junit fragile failures exceed summary fragile tests")
    if int(junit_attrs["failures"]) != (
            totals["unexpected_failures"] + totals["unexpected_stat_failures"]
            + totals["unexpected_passes"]):
        raise ValueError("junit failures attr disagrees with summary")

    report = {
        "schema": SCHEMA,
        "generated_at_utc": datetime_mod.datetime.now(
            datetime_mod.timezone.utc).isoformat(),
        "compatibility": {
            "ghc_source_profile": "GHC 9.14.1",
            "jstg_abi": abi["JSTG_ABI"],
            "rts_abi": abi["RTS_ABI"],
            "jvm_version": java_version(str(driver_info.get("java_bin",
                                                             "java"))),
            "machine_model": "darwin64-aarch64",
            "platform_profile": "native",
            "driver_capabilities": driver_capabilities(),
        },
        "runtests_driver": {
            "path": str(RUNTESTS),
            "sha256": sha_file(RUNTESTS),
        },
        "upstream_config": {
            "path": str(PINNED_SOURCE / "testsuite/config/ghc"),
            "sha256": CONFIG_GHC_SHA256,
        },
        "fast_config": str(FAST_CONFIG),
        "threads": threads,
        "suites": list(SUITES),
        "declarations": declarations,
        "total_declarations": sum(declarations.values()),
        "summary": {
            "total_tests": totals["total_tests"],
            "total_test_cases": totals["total_test_cases"],
            "expected_passes": totals["expected_passes"],
            "expected_failures": totals["expected_failures"],
            "skipped": totals["skipped"],
            "missing_libs": totals["missing_libs"],
            "unexpected_failures": totals["unexpected_failures"],
            "unexpected_passes": totals["unexpected_passes"],
            "unexpected_stat_failures": totals["unexpected_stat_failures"],
            "fragile": totals["fragile"],
            "framework_failures": totals["framework_failures"],
            "framework_warnings": totals["framework_warnings"],
        },
        "per_suite": per_suite,
        "tests": tests,
        "summary_txt": summary_text,
    }
    return report


def render_markdown(report: dict) -> str:
    """Human-readable report; the summary.txt block is verbatim."""
    c = report["compatibility"]
    lines = [
        "# GHC Stock Testsuite Run (`runtests.py --threads=8`)",
        "",
        "Unmodified pinned stock driver with the warm-JVM `$HC` loopback "
        "(Phase 28). Upstream `.T` / `.stdout` / `.stderr` / exit-code "
        "expectations are never weakened: every number below is parsed from "
        "the driver's own `summary.txt` and `junit.xml`.",
        "",
        "## Compatibility profile (INV-COMP-003)",
        "",
        f"- GHC source profile: `{c['ghc_source_profile']}`",
        f"- JSTG ABI: `{c['jstg_abi']}`",
        f"- RTS ABI: `{c['rts_abi']}`",
        f"- JVM version: `{c['jvm_version']}`",
        f"- 64-bit machine model: `{c['machine_model']}`",
        f"- Platform profile: `{c['platform_profile']}`",
        f"- Driver capabilities: `{', '.join(c['driver_capabilities'])}`",
        f"- Driver: `{report['runtests_driver']['path']}`",
        f"  (`sha256:{report['runtests_driver']['sha256']}`)",
        f"- Upstream config: `{report['upstream_config']['path']}`",
        f"  (`sha256:{report['upstream_config']['sha256']}`)",
        f"- Threads: `{report['threads']}`",
        f"- Declarations: `{report['total_declarations']}` "
        f"across {len(report['suites'])} suites",
        "",
        "## Invocation",
        "",
        "```",
        f"{sys.executable} -B {RUNTESTS} --top {PINNED_SOURCE}/testsuite \\",
    ]
    lines.append(f"  --config-file {FAST_CONFIG} \\")
    lines.append(f"  --threads {report['threads']} --way normal \\")
    for suite in report["suites"]:
        lines.append(f"  --rootdir {suite} \\")
    lines += [
        '  --target-wrapper "" \\',
        "  --summary-file <scratch>/summary.txt --junit <scratch>/junit.xml \\",
        f"  -e config.timeout={CONFIG_TIMEOUT} "
        "--config timeout_prog=<scratch>/timeout",
        "```",
        "",
        "## Verbatim `summary.txt`",
        "",
        "```",
        report["summary_txt"].rstrip("\n"),
        "```",
        "",
        "## Per-suite breakdown",
        "",
        "| suite | declarations | expected passes | unexpected failures | "
        "unexpected passes | framework failures |",
        "| --- | ---: | ---: | ---: | ---: | ---: |",
    ]
    for suite in report["suites"]:
        s = report["per_suite"][suite]
        lines.append(
            f"| `{suite}` | {s['declarations']} | {s['expected_passes']} | "
            f"{len(s['unexpected_failures'])} | {len(s['unexpected_passes'])} "
            f"| {len(s['framework_failures'])} |")
    lines += [
        "",
        "## Failure / skip breakdown",
        "",
        f"- Skipped (harness conditions, ways, foreign builds): "
        f"`{report['summary']['skipped']}`",
        f"- Expected failures: `{report['summary']['expected_failures']}`",
        f"- Missing libraries: `{report['summary']['missing_libs']}`",
        f"- Unexpected stat failures: "
        f"`{report['summary']['unexpected_stat_failures']}`",
        f"- Fragile: `{report['summary']['fragile']}`",
        f"- Framework warnings: `{report['summary']['framework_warnings']}`",
    ]
    for key, title in (("unexpected_failures", "Unexpected failures"),
                       ("unexpected_passes", "Unexpected passes")):
        names: list[str] = []
        for suite in report["suites"]:
            names += [f"{suite}/{t}"
                      for t in report["per_suite"][suite][key]]
        lines += ["", f"### {title} ({len(names)})", ""]
        lines += [f"- `{n}`" for n in sorted(names)] if names else ["- none"]
    fw = sorted(f"{t['suite']}/{t['test']}: {t['reason']}"
                for t in report["tests"]
                if t["outcome"] == "framework_failure")
    lines += ["", f"### Framework failures ({len(fw)})", ""]
    lines += [f"- `{n}`" for n in fw] if fw else ["- none"]
    lines += ["", f"Per-test records: `{len(report['tests'])}` "
                  f"(sorted by suite, test).", ""]
    return "\n".join(lines) + "\n"


# ---------------------------------------------------------------------------
# --check
# ---------------------------------------------------------------------------

def check_reports() -> int:
    """Validate the committed reports against live sources (no re-run)."""
    problems: list[str] = []
    try:
        report = json.loads(JSON_PATH.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        print(f"stock-testsuite --check: cannot read {JSON_PATH}: {exc}",
              file=sys.stderr)
        return 1
    md = MD_PATH.read_text(encoding="utf-8") if MD_PATH.is_file() else None
    if md is None:
        problems.append(f"missing {MD_PATH}")

    if report.get("schema") != SCHEMA:
        problems.append(f"schema is {report.get('schema')!r}, want {SCHEMA}")
    if report.get("suites") != SUITES:
        problems.append("suite list differs from the 10-suite contract")
    if report.get("threads") != DEFAULT_THREADS:
        problems.append(f"threads is {report.get('threads')!r}, want "
                        f"{DEFAULT_THREADS}")

    live = live_declarations()
    if report.get("declarations") != live:
        problems.append(
            f"declarations differ from live all.T: "
            f"{ {k: (report.get('declarations') or {}).get(k) for k in SUITES} }"
            f" vs {live}")
    if report.get("total_declarations") != sum(live.values()):
        problems.append("total_declarations does not match live all.T files")

    try:
        abi = read_abi_constants()
    except ValueError as exc:
        problems.append(str(exc))
        abi = {}
    compat = report.get("compatibility", {})
    for const, key in (("JSTG_ABI", "jstg_abi"), ("RTS_ABI", "rts_abi")):
        if abi and compat.get(key) != abi.get(const):
            problems.append(f"compatibility {key} disagrees with Abi.java")
    if report.get("runtests_driver", {}).get("sha256") != sha_file(RUNTESTS):
        problems.append("runtests_driver sha256 disagrees with live driver")
    if report.get("upstream_config", {}).get("sha256") != CONFIG_GHC_SHA256:
        problems.append("upstream config/ghc sha256 pin mismatch")
    if sorted(driver_capabilities()) != sorted(
            compat.get("driver_capabilities", [])):
        problems.append("driver_capabilities disagree with live driver source")

    summary = report.get("summary", {})
    for key in ("total_tests", "total_test_cases", "expected_passes",
                "expected_failures", "skipped", "missing_libs",
                "unexpected_failures", "unexpected_passes",
                "unexpected_stat_failures", "fragile", "framework_failures",
                "framework_warnings"):
        if key not in summary:
            problems.append(f"summary lacks {key}")
    if summary.get("framework_failures") != 0:
        problems.append(
            f"framework_failures is {summary.get('framework_failures')!r}, "
            "want 0")
    per_suite = report.get("per_suite", {})
    if set(per_suite) != set(SUITES):
        problems.append("per_suite does not cover exactly the 34 suites")
    else:
        for suite in SUITES:
            if per_suite[suite].get("declarations") != live[suite]:
                problems.append(f"{suite}: declarations disagree with live")
            if per_suite[suite].get("framework_failures"):
                problems.append(f"{suite}: lists framework failures")
        per_suite_total = {
            "unexpected_failures": "unexpected_failures",
            "unexpected_passes": "unexpected_passes",
            "unexpected_stat_failures": "unexpected_stat_failures",
            "framework_failures": "framework_failures"}
        for key, total_key in per_suite_total.items():
            got = sum(len(per_suite[s].get(key, [])) for s in SUITES)
            if got != summary.get(total_key):
                problems.append(f"per-suite {key} ({got}) != summary "
                                f"{total_key} ({summary.get(total_key)})")
        if sum(s.get("expected_passes", 0) for s in per_suite.values()) != \
                summary.get("expected_passes"):
            problems.append("per-suite expected passes do not sum up")

    tests = report.get("tests", [])
    if [(t.get("suite"), t.get("test")) for t in tests] != sorted(
            [(t.get("suite"), t.get("test")) for t in tests]):
        problems.append("per-test results are not sorted by (suite, test)")
    for t in tests:
        if t.get("outcome") == "framework_failure" and not t.get("reason"):
            problems.append(
                f"framework record {(t.get('suite'), t.get('test'))} "
                "has no reason")
    counted = (summary.get("expected_passes", -1)
               + summary.get("unexpected_failures", -1)
               + summary.get("unexpected_passes", -1)
               + summary.get("unexpected_stat_failures", -1)
               + summary.get("framework_failures", -1))
    fragile_fail = sum(1 for t in tests
                       if t.get("outcome") == "fragile_failure")
    if fragile_fail > summary.get("fragile", -1):
        problems.append("fragile_failure records exceed summary fragile tests")
    if counted + fragile_fail != len(tests):
        problems.append(
            f"summary outcomes ({counted}+{fragile_fail}) do not cover "
            f"per-test records ({len(tests)})")

    if md is not None:
        if report.get("summary_txt", "").rstrip("\n") not in md:
            problems.append("markdown lacks the verbatim summary.txt block")
        for suite in SUITES:
            row = (f"| `{suite}` | "
                   f"{(per_suite.get(suite) or {}).get('declarations')} | "
                   f"{(per_suite.get(suite) or {}).get('expected_passes')} | "
                   f"{len((per_suite.get(suite) or {}).get('unexpected_failures', []))} | "
                   f"{len((per_suite.get(suite) or {}).get('unexpected_passes', []))} | "
                   f"{len((per_suite.get(suite) or {}).get('framework_failures', []))} |")
            if row not in md:
                problems.append(f"markdown per-suite row is stale: {suite}")

    if problems:
        for problem in problems:
            print(f"stock-testsuite --check: {problem}", file=sys.stderr)
        return 1
    print(f"stock-testsuite --check: ok "
          f"({report.get('total_declarations')} declarations, "
          f"{summary.get('expected_passes')} expected passes, "
          f"{summary.get('unexpected_failures')} unexpected failures, "
          f"{summary.get('unexpected_passes')} unexpected passes, "
          f"0 framework failures)")
    return 0


# ---------------------------------------------------------------------------
# Entry point
# ---------------------------------------------------------------------------

def parser() -> argparse.ArgumentParser:
    result = argparse.ArgumentParser(description=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    result.add_argument("--run", action="store_true",
                        help="execute stock runtests.py (with --write, commit reports)")
    result.add_argument("--check", action="store_true",
                        help="validate the committed reports without re-running")
    result.add_argument("--threads", type=int, default=DEFAULT_THREADS,
                        help="runtests.py --threads (default 8)")
    result.add_argument("--suite", action="append", default=None,
                        help="limit to this suite (repeatable; default all 10)")
    result.add_argument("--only", action="append", default=[],
                        help="limit to this test name (repeatable)")
    result.add_argument("--write", action="store_true",
                        help="write docs/reports on a successful --run")
    result.add_argument("--timeout", type=int, default=RUN_TIMEOUT,
                        help="wall budget in seconds for runtests.py")
    result.add_argument("--scratch", default=None,
                        help="owned scratch dir (default .build/tmp/stock-ghc-testsuite-<utc>)")
    return result


def cmd_run(args: argparse.Namespace) -> int:
    suites = list(dict.fromkeys(args.suite if args.suite else SUITES))
    for suite in suites:
        if suite not in SUITES:
            print(f"stock-testsuite: unknown suite {suite!r}", file=sys.stderr)
            return 1
    if sha_file(RUNTESTS) != RUNTESTS_SHA256:
        print("stock-testsuite: unmodified runtests.py hash mismatch",
              file=sys.stderr)
        return 1
    stamp = datetime_mod.datetime.now(datetime_mod.timezone.utc).strftime(
        "%Y%m%dT%H%M%SZ")
    scratch = Path(args.scratch) if args.scratch else (
        build_root() / "tmp" / f"stock-ghc-testsuite-{stamp}")
    driver = WarmDriver(ROOT)
    try:
        try:
            info = driver.start()
        except (RuntimeError, OSError) as exc:
            print(f"stock-testsuite: warm driver failed: {exc}",
                  file=sys.stderr)
            return 1
        print(f"stock-testsuite: warm driver on 127.0.0.1:{info.get('port')}",
              flush=True)
        try:
            paths = prepare_scratch(scratch, info)
        except (RuntimeError, OSError) as exc:
            print(f"stock-testsuite: scratch setup failed: {exc}",
                  file=sys.stderr)
            return 1
        rc = run_runtests(paths, suites, args.only, args.threads,
                          args.timeout)
        print(f"stock-testsuite: runtests.py exit {rc}", flush=True)
        if not (scratch / "summary.txt").is_file():
            print("stock-testsuite: no summary.txt produced",
                  file=sys.stderr)
            return 1
        try:
            report = build_report(scratch, args.threads, info)
        except (ValueError, OSError) as exc:
            print(f"stock-testsuite: report build failed: {exc}",
                  file=sys.stderr)
            return 1
        summary = report["summary"]
        print(f"stock-testsuite: {report['total_declarations']} declarations, "
              f"{summary['expected_passes']} expected passes, "
              f"{summary['unexpected_failures']} unexpected failures, "
              f"{summary['unexpected_passes']} unexpected passes, "
              f"{summary['framework_failures']} framework failures",
              flush=True)
        if args.write:
            JSON_PATH.parent.mkdir(parents=True, exist_ok=True)
            JSON_PATH.write_text(json.dumps(report, indent=2) + "\n",
                                 encoding="utf-8")
            MD_PATH.write_text(render_markdown(report), encoding="utf-8")
            print(f"stock-testsuite: wrote {JSON_PATH}", flush=True)
            print(f"stock-testsuite: wrote {MD_PATH}", flush=True)
        if summary["framework_failures"] != 0:
            return 2
        return 0
    finally:
        driver.stop()


def main(argv: list[str] | None = None) -> int:
    args = parser().parse_args(argv)
    if args.check and args.run:
        print("stock-testsuite: --check and --run are exclusive",
              file=sys.stderr)
        return 1
    if args.check:
        return check_reports()
    if args.run:
        return cmd_run(args)
    parser().print_help()
    return 1


if __name__ == "__main__":
    raise SystemExit(main())
