#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Phase 27 upstream GHC testsuite campaign across 6 JVM-backend-relevant suites.

Runs a fast, resource-bounded execution and classification campaign across
all 563 test declarations in the 6 ``should_run`` suites of the pinned
upstream GHC 9.14 testsuite::

    codeGen, primops, numeric, concurrent, ffi, simplCore

Architecture: a warm-JVM batch driver
(``jvm/compiler/test/ghcjvm/compiler/UpstreamTestsuiteBatchDriver.java``)
parses the 210 boot documents once and compiles only each test's own
fresh JSTG per case, so per-test compile cost is ~0.5s-1.0s instead of
~45s. This script parses every ``all.T``, applies the pre-execution
``all.T`` skip rules, runs ``ghc-jvm-frontend`` per eligible test
(25s timeout, isolated scratch cwd), feeds the emitted JSTG to the warm
driver, runs the resulting ``program.jar`` under ``ghcjvm.rts.Main``
(25s timeout, ``.stdin`` fed when present), and classifies each test as
PASS / FAIL:* / SKIPPED:*.

Usage:
  python3 scripts/run_upstream_testsuite_campaign.py --run-campaign --write
      # execute the full campaign; write docs/reports/ghc-testsuite-campaign.json
      # and docs/reports/GHC-TESTSUITE-CAMPAIGN.md
  python3 scripts/run_upstream_testsuite_campaign.py --check
      # validate the committed reports without re-running the 563 tests
  python3 scripts/run_upstream_testsuite_campaign.py --rerun-affected --write
      # re-execute classification-affected tests and merge them back

Resource bounds: frontend/JVM processes run on at most 3 workers,
per-test timeouts (25s frontend, 25s runtime), and per-test scratch
directories are removed as each test finishes so /tmp never fills up.
"""
from __future__ import annotations

import argparse
import ast
import concurrent.futures as futures
import datetime as datetime_mod
import json
import os
import queue
import re
import shlex
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- timeouts end the whole process group
import jvm_sandbox  # noqa: E402  -- generated programs run under sandbox-exec
from ghc_jvm import build_env  # noqa: E402  -- credential-free build env

_PINNED_TESTSUITE_ROOT = (
    str(Path(os.environ["GHC_PINNED_SRC"]) / "testsuite" / "tests")
    if os.environ.get("GHC_PINNED_SRC")
    else "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite/tests"
)
DEFAULT_TESTSUITE_ROOT = Path(
    os.environ.get("GHC_TESTSUITE_ROOT", _PINNED_TESTSUITE_ROOT)
)

SUITES = [
    "codeGen/should_run",
    "primops/should_run",
    "numeric/should_run",
    "concurrent/should_run",
    "ffi/should_run",
    "simplCore/should_run",
]

# Exact declaration denominator per suite, counted as lines containing
# ``test(`` in each live all.T (this includes one commented-out
# declaration, ``#test('T7319'...)`` in codeGen/should_run).
EXPECTED_DECLARATIONS = {
    "codeGen/should_run": 175,
    "primops/should_run": 53,
    "numeric/should_run": 69,
    "concurrent/should_run": 102,
    "ffi/should_run": 74,
    "simplCore/should_run": 90,
}
TOTAL_DECLARATIONS = 563

JSON_PATH = ROOT / "docs" / "reports" / "ghc-testsuite-campaign.json"
MD_PATH = ROOT / "docs" / "reports" / "GHC-TESTSUITE-CAMPAIGN.md"

SCHEMA = 1
FRONTEND_TIMEOUT = 25
RUNTIME_TIMEOUT = 25
DRIVER_TIMEOUT = 180
MAX_WORKERS = 3

BOOT_PACKAGES = frozenset({"base", "ghc-prim", "ghc-bignum", "ghc-internal"})

ALLOWED_ACTIONS = ("compile_and_run", "multimod_compile_and_run")

# Compatibility profile per INV-COMP-003: every compatibility claim names the
# GHC source profile, JSTG ABI, RTS ABI, JVM version, 64-bit machine model,
# and pure/native platform profile.
_ABI_JAVA = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Abi.java"


def _read_abi_constants(path: Path | None = None) -> dict[str, str]:
    """Live ``JSTG_ABI``/``RTS_ABI`` constants from ``Abi.java``.

    The ABI source of truth is ``jvm/rts/src/ghcjvm/rts/Abi.java``; the
    campaign environment must name the exact constants the RTS was built
    with, never a stale copy.
    """
    text = (Path(path) if path is not None else _ABI_JAVA).read_text(
        encoding="utf-8")
    out: dict[str, str] = {}
    for const in ("JSTG_ABI", "RTS_ABI"):
        m = re.search(
            r"public\s+static\s+final\s+String\s+" + const
            + r"\s*=\s*\"([^\"]+)\"",
            text,
        )
        if m is None:
            raise ValueError(f"{const} not found in {_ABI_JAVA}")
        out[const] = m.group(1)
    return out


_ABI_CONSTANTS = _read_abi_constants()

ENVIRONMENT = {
    "ghc_source_profile": "GHC 9.14.1",
    "jstg_abi": _ABI_CONSTANTS["JSTG_ABI"],
    "rts_abi": _ABI_CONSTANTS["RTS_ABI"],
    "jvm_version": "25.0.3 (Eclipse Adoptium OpenJDK 64-Bit Server VM)",
    "machine_model": "darwin64-aarch64",
    "platform_profile": "native",
}

VERDICTS = (
    "PASS",
    "FAIL:FRONTEND",
    "FAIL:ADMISSION",
    "FAIL:CODEGEN",
    "FAIL:OUTPUT_MISMATCH",
    "FAIL:RUNTIME",
    "SKIPPED:FOREIGN_C_OR_CMM_BUILD",
    "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE",
    "SKIPPED:NON_BOOT_PACKAGE",
)


# ---------------------------------------------------------------------------
# all.T parsing
# ---------------------------------------------------------------------------

def count_declarations(text: str) -> int:
    """Naive declaration denominator: every line containing ``test(``."""
    return len(re.findall(r"test\(", text))


def _balanced_spans(text: str, start: int) -> str:
    """Return the source span of the call starting at the ``(`` at start."""
    depth, instr, esc, k, n = 0, None, False, start, len(text)
    while k < n:
        c = text[k]
        if instr:
            if esc:
                esc = False
            elif c == "\\":
                esc = True
            elif c == instr:
                instr = None
        else:
            if c in "'\"":
                instr = c
            elif c == "#":
                while k < n and text[k] != "\n":
                    k += 1
                continue
            elif c == "(":
                depth += 1
            elif c == ")":
                depth -= 1
                if depth == 0:
                    return text[start:k + 1]
        k += 1
    raise ValueError("unbalanced test( call")


def _split_top_level(inner: str) -> list[str]:
    parts: list[str] = []
    depth, instr, esc, cur = 0, None, False, []
    k, n = 0, len(inner)
    while k < n:
        c = inner[k]
        if instr:
            cur.append(c)
            if esc:
                esc = False
            elif c == "\\":
                esc = True
            elif c == instr:
                instr = None
        else:
            if c in "'\"":
                instr = c
                cur.append(c)
            elif c == "#":
                while k < n and inner[k] != "\n":
                    k += 1
                continue
            elif c in "([{":
                depth += 1
                cur.append(c)
            elif c in ")]}":
                depth -= 1
                cur.append(c)
            elif c == "," and depth == 0:
                parts.append("".join(cur))
                cur = []
            else:
                cur.append(c)
        k += 1
    parts.append("".join(cur))
    return [p.strip() for p in parts]


class Decl:
    def __init__(self, name: str, setup: str, action: str, args: str):
        self.name = name
        self.setup = setup
        self.action = action
        self.args = args


def parse_all_t(text: str) -> list[Decl]:
    """Parse live (uncommented) ``test(...)`` declarations from all.T."""
    decls: list[Decl] = []
    for m in re.finditer(r"(?m)^\s*test\(", text):
        paren = text.index("(", m.start())
        span = _balanced_spans(text, paren)
        inner = span[1:-1]
        parts = _split_top_level(inner)
        if len(parts) < 4:
            raise ValueError(f"test( with {len(parts)} parts: {span[:120]}")
        try:
            name = ast.literal_eval(parts[0].strip())
        except Exception:
            name = parts[0].strip()
        decls.append(Decl(str(name), parts[1], parts[2].strip(),
                           parts[3] if len(parts) > 3 else ""))
    return decls


def way_assignments(text: str) -> dict[str, str]:
    """Resolve ``name = only_ways(...)`` / ``name = omit_ways(...)`` aliases."""
    return dict(
        re.findall(r"(?m)^\s*(\w+)\s*=\s*((?:only|omit)_ways\([^)]*\))", text)
    )


# ---------------------------------------------------------------------------
# Pre-execution all.T classification
# ---------------------------------------------------------------------------

_FOREIGN_RE = re.compile(
    r"\.cmm\b|\.c\b|\.s\b|c_src|cxx_src|objc_src"
    r"|\breq_c\b|\breq_cmm\b|\breq_cxx\b|pre_cmd|-no-hs-main"
)
_SKIP_RE = re.compile(r"(?<![\w])skip(?![\w])")
_ONLY_WAYS_RE = re.compile(r"only_ways\(([^)]*)\)")
_OMIT_WAYS_RE = re.compile(r"omit_ways\(([^)]*)\)")
# Suite-level option functions assign ways (``opts.only_ways = ['optasm']``)
# instead of calling ``only_ways(...)``; match that form too.
_ONLY_WAYS_ASSIGN_RE = re.compile(r"only_ways\s*=\s*\[([^\]]*)\]")
_OMIT_WAYS_ASSIGN_RE = re.compile(r"omit_ways\s*=\s*\[([^\]]*)\]")
_REQ_SKIP_RE = re.compile(r"req_profiling|req_th\b|req_interp")
_PACKAGE_RE = re.compile(r"-package\s+([^\s'\"]+)")
_EXIT_CODE_RE = re.compile(r"exit_code\((\d+)\)")
_WHEN_RE = re.compile(r"\b(when|unless)\(")


def _eval_cond(cond: str, opsys: str, arch: str, wordsize: int) -> bool | None:
    """Evaluate a simple platform condition; None when undecided."""
    cond = cond.strip()
    for sep, combine in ((" or ", any), (" and ", all)):
        if sep in cond:
            vals = [_eval_cond(p, opsys, arch, wordsize) for p in cond.split(sep)]
            if any(v is None for v in vals):
                return None
            return combine(vals)
    m = re.fullmatch(r"opsys\('([^']+)'\)|opsys\(\"([^\"]+)\"\)", cond)
    if m:
        return (m.group(1) or m.group(2)).lower() == opsys
    m = re.fullmatch(r"arch\('([^']+)'\)|arch\(\"([^\"]+)\"\)", cond)
    if m:
        want = (m.group(1) or m.group(2)).lower()
        if want in ("aarch64", "arm64"):
            want = arch
        return want == arch
    m = re.fullmatch(r"wordsize\((\d+)\)", cond)
    if m:
        return int(m.group(1)) == wordsize
    if cond in ("js_arch()", "doing_ghci()", "unregisterised()"):
        return False
    return None


def _when_spans(setup: str) -> list[tuple[int, int, str, str, str]]:
    """``(start, end, kind, cond, body)`` for each ``when``/``unless`` span."""
    spans: list[tuple[int, int, str, str, str]] = []
    for m in _WHEN_RE.finditer(setup):
        try:
            span = _balanced_spans(setup, m.end() - 1)
        except ValueError:
            continue
        inner = _split_top_level(span[1:-1])
        if len(inner) < 2:
            continue
        spans.append((m.start(), m.end() - 1 + len(span), m.group(1), inner[0], inner[1]))
    return spans


def _applies_skip_setup(setup: str, opsys: str, arch: str, wordsize: int) -> str | None:
    """Return a skip reason if setup gates our target out, else None.

    Evaluates ``when``/``unless`` platform guards against our target
    (normal way, native execution) and reports a standalone ``skip`` only
    when its guard applies (or when it is unguarded).
    """
    spans = _when_spans(setup)
    for _, _, kind, cond, body in spans:
        val = _eval_cond(cond, opsys, arch, wordsize)
        applies = (val is True and kind == "when") or (val is False and kind == "unless")
        if applies and _SKIP_RE.search(body):
            return f"{kind}({cond.strip()}, skip)"
    stripped = setup
    for s, e, _, _, _ in sorted(spans, reverse=True):
        stripped = stripped[:s] + " " + stripped[e:]
    if _SKIP_RE.search(stripped):
        return "explicit skip"
    return None


def _active_setup(setup: str, opsys: str, arch: str, wordsize: int) -> str:
    """``setup`` with platform-inactive ``when``/``unless`` bodies removed.

    A ``when(cond, body)`` span whose condition is False (or an
    ``unless(cond, body)`` span whose condition is True) for our target
    contributes nothing upstream, so tokens inside it (``exit_code(N)``,
    ``ignore_stdout``, ``ignore_stderr``, ``extra_files``,
    ``extra_run_opts``) must not leak into our expectations. Spans with an
    undecided condition are kept.
    """
    out = setup
    for s, e, kind, cond, _ in sorted(_when_spans(setup), reverse=True):
        val = _eval_cond(cond, opsys, arch, wordsize)
        inactive = (val is False and kind == "when") or (val is True and kind == "unless")
        if inactive:
            out = out[:s] + " " + out[e:]
    return out


def _has_unguarded_token(setup: str, token: str, opsys: str, arch: str,
                         wordsize: int) -> bool:
    """True when ``token`` appears outside platform-inactive guard spans."""
    return token in _active_setup(setup, opsys, arch, wordsize)


def suite_default_opts(text: str) -> str:
    """Suite-level default options from ``all.T`` (e.g. simplCore's optasm).

    Extracts the ``setTestOpts(...)`` call plus the source of the named
    option function it references (``def f(name, opts):`` with
    ``opts.only_ways = ['optasm']``), so way checks see the effective
    suite-wide setup. Returns ``""`` when no ``setTestOpts`` is present.
    """
    m = re.search(r"setTestOpts\(\s*(\w+)\s*\)", text)
    if m is None:
        s = re.search(r"setTestOpts\(", text)
        if s is None:
            return ""
        try:
            return _balanced_spans(text, s.end() - 1)
        except ValueError:
            return ""
    parts: list[str] = []
    try:
        parts.append(_balanced_spans(text, m.start() + len("setTestOpts")))
    except ValueError:
        parts.append(m.group(0))
    fm = re.search(r"(?m)^def\s+" + re.escape(m.group(1)) + r"\s*\(", text)
    if fm is not None:
        body: list[str] = []
        for line in text[fm.start():].splitlines(keepends=True):
            if body and line.strip() and not line.startswith((" ", "\t", "#")):
                break
            body.append(line)
        parts.append("".join(body))
    return "\n".join(parts)


def _parse_extra_files(active: str) -> list[str]:
    """Filenames from ``extra_files([...])`` in the active setup."""
    out: list[str] = []
    for m in re.finditer(r"extra_files\(\s*\[([^\]]*)\]", active):
        out.extend(string_literals(m.group(1)))
    return out


def _parse_extra_run_opts(active: str) -> list[str]:
    """Arguments from ``extra_run_opts(...)`` in the active setup."""
    out: list[str] = []
    for m in re.finditer(r"extra_run_opts\(([^)]*)\)", active):
        out.extend(string_literals(m.group(1)))
    return out


def string_literals(text: str) -> list[str]:
    """All single/double-quoted string literals in source order."""
    out: list[str] = []
    for m in re.finditer(r"'((?:[^'\\]|\\.)*)'|\"((?:[^\"\\]|\\.)*)\"", text):
        lit = m.group(1) if m.group(1) is not None else m.group(2)
        try:
            out.append(ast.literal_eval(m.group(0)))
        except Exception:
            out.append(lit)
    return out


def classify_pre(suite: str, suite_dir: Path, decl: Decl,
                 assigns: dict[str, str], all_names: set[str],
                 opsys: str = "darwin", arch: str = "aarch64",
                 wordsize: int = 64,
                 suite_opts: str = "") -> tuple[str, str, dict]:
    """Pre-execution verdict: ('run', '', info) or ('skip', category, info).

    Categories follow the campaign contract:
    SKIPPED:FOREIGN_C_OR_CMM_BUILD, SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE,
    SKIPPED:NON_BOOT_PACKAGE. The ``info`` dict carries the 1-line reason
    plus the parsed expectations (expected exit, ignore_stdout,
    ignore_stderr, flags, extra_files, extra_run_opts).

    Platform-guarded tokens (``exit_code(N)``, ``ignore_stdout``,
    ``ignore_stderr``, ``extra_files``, ``extra_run_opts``) are read from
    the guard-active setup only, and suite-level ``setTestOpts`` defaults
    (``suite_opts``) join the way checks. Both ``normal`` and ``optasm``
    count as runnable ways; an ``optasm``-only requirement adds ``-O``.
    """
    setup, action, args = decl.setup, decl.action, decl.args
    blob = setup + " " + args
    active = _active_setup(setup, opsys, arch, wordsize)
    info: dict = {
        "action": action,
        "expected_exit": 0,
        "ignore_stdout": "ignore_stdout" in active,
        "ignore_stderr": _has_unguarded_token(setup, "ignore_stderr",
                                              opsys, arch, wordsize),
        "flags": [],
        "top_module": None,
        "extra_files": _parse_extra_files(active),
        "extra_run_opts": _parse_extra_run_opts(active),
    }
    m = _EXIT_CODE_RE.search(active)
    if m:
        info["expected_exit"] = int(m.group(1))
    if action not in ALLOWED_ACTIONS:
        return ("skip", "SKIPPED:FOREIGN_C_OR_CMM_BUILD",
                info | {"reason": f"action={action}"})
    fm = _FOREIGN_RE.search(blob)
    if fm:
        return ("skip", "SKIPPED:FOREIGN_C_OR_CMM_BUILD",
                info | {"reason": f"foreign-build:{fm.group(0)}"})
    st = active + " " + (suite_opts or "")
    for key, val in assigns.items():
        st = re.sub(r"\b" + re.escape(key) + r"\b", val, st)
    gate = _applies_skip_setup(st, opsys, arch, wordsize)
    if gate:
        return ("skip", "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE",
                info | {"reason": gate})
    onlys = (_ONLY_WAYS_RE.findall(st)
             + _ONLY_WAYS_ASSIGN_RE.findall(st))
    mentions_normal = any(re.search(r"\bnormal\b", o) for o in onlys)
    mentions_optasm = any(re.search(r"\boptasm\b", o) for o in onlys)
    if onlys and not (mentions_normal or mentions_optasm):
        first = onlys[0].strip()
        return ("skip", "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE",
                info | {"reason": f"only_ways({first}) excludes normal/optasm"})
    need_opt = bool(onlys) and mentions_optasm and not mentions_normal
    omits = (_OMIT_WAYS_RE.findall(st)
             + _OMIT_WAYS_ASSIGN_RE.findall(st))
    for omit in omits:
        # Upstream concurrent_ways is threaded/SMP ways only, so omitting it
        # never omits normal: only a literal normal omission skips.
        if re.search(r"\bnormal\b", omit):
            return ("skip", "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE",
                    info | {"reason": f"omit_ways({omit.strip()}) excludes normal"})
    if _REQ_SKIP_RE.search(st):
        hit = _REQ_SKIP_RE.search(st).group(0)
        return ("skip", "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE",
                info | {"reason": f"requires {hit}"})
    pkgs = _PACKAGE_RE.findall(blob)
    bad = [p for p in pkgs if p not in BOOT_PACKAGES]
    if bad:
        return ("skip", "SKIPPED:NON_BOOT_PACKAGE",
                info | {"reason": f"package={bad[0]}"})
    lits = string_literals(args)
    if action == "multimod_compile_and_run":
        top = lits[0] if lits else decl.name
        info["top_module"] = top
        info["flags"] = lits[1:]
        if not (suite_dir / f"{top}.hs").exists():
            return ("skip", "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE",
                    info | {"reason": f"no {top}.hs source"})
    else:
        info["flags"] = lits
        if not (suite_dir / f"{decl.name}.hs").exists() and not (
                suite_dir / f"{decl.name}.lhs").exists():
            return ("skip", "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE",
                    info | {"reason": "no .hs/.lhs source"})
    if need_opt and not any(f in ("-O", "-O0", "-O1", "-O2")
                            for f in info["flags"]):
        info["flags"] = ["-O", *info["flags"]]
    return ("run", "", info)


# ---------------------------------------------------------------------------
# Oracle helpers
# ---------------------------------------------------------------------------

def normalize_output(data: bytes) -> str:
    return data.decode("utf-8", errors="replace").replace("\r\n", "\n")


def outputs_match(actual: str, expected: str) -> bool:
    if actual == expected:
        return True
    return actual.rstrip("\n") == expected.rstrip("\n")


def snippet(text: str, limit: int = 300) -> str:
    one = text.replace("\n", "\\n")
    return one if len(one) <= limit else one[:limit] + "..."


def expected_output(suite_dir: Path, name: str, stream: str,
                    opsys: str = "darwin", arch: str = "aarch64",
                    wordsize: int = 64) -> tuple[str, str | None]:
    """Select the expected ``stream`` oracle in upstream candidate order.

    Candidates: ``name.stream-arch-opsys``, ``name.stream-opsys``,
    ``name.stream.opsys``, ``name.stream-ws-wordsize``, ``name.stream``,
    and (for stderr) ``name.ghc.stderr``. Returns ``("", None)`` when no
    oracle file exists; callers compare against ``""`` exactly as upstream
    ``compare_outputs`` does when the expected file is absent.
    """
    cands = [
        f"{name}.{stream}-{arch}-{opsys}",
        f"{name}.{stream}-{opsys}",
        f"{name}.{stream}.{opsys}",
        f"{name}.{stream}-ws-{wordsize}",
        f"{name}.{stream}",
    ]
    if stream == "stderr":
        cands.append(f"{name}.ghc.stderr")
    for cand in cands:
        p = suite_dir / cand
        if p.is_file():
            return normalize_output(p.read_bytes()), cand
    return "", None


def expected_stdout(suite_dir: Path, name: str) -> tuple[str, str | None]:
    """Select the expected stdout oracle (platform/64-bit preference)."""
    return expected_output(suite_dir, name, "stdout")


_MISSING_MODULE_RE = re.compile(
    "[Cc]ould not find module [‘’`']?([A-Za-z0-9_.']+)|"
    "cannot find module [‘’`']?([A-Za-z0-9_.']+)|"
    "unknown package [‘’`']?([A-Za-z0-9_.-]+)|"
    "hidden package [‘’`']?([A-Za-z0-9_.-]+)|"
    "not an installed package|no package"
)

_GUTTER_RE = re.compile(r"^\s*\d*\s*\|")


def frontend_failure_verdict(stderr: str) -> tuple[str, str]:
    """Map a nonzero frontend exit to SKIPPED:NON_BOOT_PACKAGE/FAIL:FRONTEND."""
    lines = stderr.splitlines()
    first_err = next((ln for ln in lines if "error:" in ln), None)
    if first_err is not None:
        head = first_err.strip()
    else:
        non_gutter = [ln for ln in lines
                      if ln.strip() and not _GUTTER_RE.match(ln)]
        head = (non_gutter[-1].strip() if non_gutter
                else "frontend failed with no output")
    m = _MISSING_MODULE_RE.search(stderr)
    if m:
        mod = next((g for g in m.groups() if g), "unknown").strip("`'‘’")
        return ("SKIPPED:NON_BOOT_PACKAGE", f"module={mod}")
    return ("FAIL:FRONTEND", snippet(head, 160))


# ---------------------------------------------------------------------------
# Warm-driver client
# ---------------------------------------------------------------------------

class BatchDriver:
    """Persistent warm-JVM batch compiler; one process per campaign."""

    def __init__(self, build_root: Path):
        self.build_root = build_root
        self.proc: subprocess.Popen | None = None
        self.lock = threading.Lock()
        self.info: dict = {}

    def start(self) -> dict:
        cp = (f"{self.build_root}/jvm/rts:{self.build_root}/jvm/compiler:"
              f"{self.build_root}/jvm/compiler-test")
        java = os.environ.get("JAVA_HOME", "")
        java_bin = f"{java}/bin/java" if java else "java"
        driver_env = build_env()
        for k in ("GHC_JVM_HOME", "GHC_JVM_INSTALL_PREFIX"):
            if k in os.environ:
                driver_env[k] = os.environ[k]
        self.proc = subprocess.Popen(
            [java_bin, "-Xmx2g", "-XX:ActiveProcessorCount=4",
             f"-Djava.io.tmpdir={self.build_root}/tmp",
             "-cp", cp, "ghcjvm.compiler.UpstreamTestsuiteBatchDriver"],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL, text=True, bufsize=1,
            cwd=str(ROOT),
            env=driver_env, start_new_session=True,
        )
        assert self.proc.stdout is not None
        line = self._readline(300)
        try:
            ready = json.loads(line)
        except json.JSONDecodeError:
            raise RuntimeError(f"driver startup produced no READY line: {line[:200]}")
        if ready.get("event") != "ready":
            raise RuntimeError(f"driver fatal at startup: {ready}")
        self.info = ready
        return ready

    def _readline(self, timeout: float) -> str:
        assert self.proc is not None and self.proc.stdout is not None
        holder: queue.Queue[str] = queue.Queue()
        def _read() -> None:
            try:
                holder.put(self.proc.stdout.readline())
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

    def compile(self, test_id: str, jstg: list[Path], out_jar: Path) -> dict:
        req = json.dumps({"id": test_id,
                          "jstg": [str(p) for p in jstg],
                          "out": str(out_jar)})
        with self.lock:
            assert self.proc is not None and self.proc.stdin is not None
            self.proc.stdin.write(req + "\n")
            self.proc.stdin.flush()
            try:
                line = self._readline(DRIVER_TIMEOUT)
            except RuntimeError:
                # A timed-out request leaves a stale reader and a
                # desynchronized stream: restart the driver under the same
                # lock before the next test reuses it.
                self.stop()
                self.start()
                raise
        try:
            res = json.loads(line)
        except json.JSONDecodeError:
            raise RuntimeError(f"driver bad response: {line[:200]}")
        if res.get("id") != test_id:
            raise RuntimeError(
                f"driver id mismatch: want {test_id} got {res.get('id')}")
        return res

    def stop(self) -> None:
        if self.proc is None:
            return
        proc, self.proc = self.proc, None
        try:
            if proc.stdin is not None:
                try:
                    proc.stdin.write('{"cmd":"quit"}\n')
                    proc.stdin.flush()
                except Exception:  # noqa: BLE001
                    pass
            proc.wait(timeout=30)
            return
        except Exception:  # noqa: BLE001
            pass
        # Graceful quit failed: terminate/kill the whole process group
        # (the driver runs in its own session) before falling back to
        # killing the direct child.
        try:
            try:
                os.killpg(os.getpgid(proc.pid), signal.SIGTERM)
            except (ProcessLookupError, PermissionError, OSError):
                pass
            proc.wait(timeout=5)
            return
        except Exception:  # noqa: BLE001
            pass
        try:
            try:
                os.killpg(os.getpgid(proc.pid), signal.SIGKILL)
            except (ProcessLookupError, PermissionError, OSError):
                pass
            try:
                proc.kill()
            except Exception:  # noqa: BLE001
                pass
            proc.wait(timeout=5)
        except Exception:  # noqa: BLE001
            pass

    def close(self) -> None:
        """Alias for :meth:`stop` (process-group cleanup included)."""
        self.stop()


# ---------------------------------------------------------------------------
# Per-test execution
# ---------------------------------------------------------------------------

def _is_helper_stem(stem: str, p: str) -> bool:
    """True when ``stem`` is a sibling helper module of test ``p``.

    Matches ``T3972A``/``T5441a``/``T13429a``/``T7600_A``/``T22282A``/
    ``Cgrun067A``-style companions case-insensitively: ``p + "_"``,
    ``p + "a"``, ``p + "b"``, or ``p`` plus one trailing letter.
    """
    if stem == p:
        return True
    sl, pl = stem.lower(), p.lower()
    return (sl.startswith(pl + "_") or sl.startswith(pl + "a")
            or sl.startswith(pl + "b")
            or (sl.startswith(pl) and len(stem) == len(p) + 1
                and stem[-1].isalpha()))


def stage_sources(suite_dir: Path, decl: Decl, info: dict,
                  all_names: set[str], staging: Path) -> list[Path]:
    """Copy the test's Haskell sources into the isolated scratch dir."""
    if decl.action == "multimod_compile_and_run":
        top = info.get("top_module") or decl.name
        prefixes = {decl.name, top}
    else:
        top = None
        prefixes = {decl.name}
    wanted: set[str] = set()
    for src in list(suite_dir.glob("*.hs")) + list(suite_dir.glob("*.lhs")):
        stem = src.stem
        if stem in all_names and stem not in prefixes:
            continue
        if any(_is_helper_stem(stem, p) for p in prefixes if p):
            wanted.add(src.name)
    candidates = [f"{decl.name}.hs", f"{decl.name}.lhs"]
    if top is not None:
        candidates += [f"{top}.hs", f"{top}.lhs"]
    for extra in candidates:
        if (suite_dir / extra).is_file():
            wanted.add(extra)
    for extra in info.get("extra_files", []):
        if isinstance(extra, str) and (suite_dir / extra).is_file():
            wanted.add(extra)
    staged: list[Path] = []
    for name in sorted(wanted):
        dest = staging / name
        shutil.copy2(suite_dir / name, dest)
        staged.append(dest)
    return staged


def run_frontend(frontend: str, staging: Path, sources: list[Path],
                 flags: list[str]) -> tuple[int, str, list[Path]]:
    """Run ghc-jvm-frontend; return (exit, stderr, emitted jstg files)."""
    jstg_dir = staging / "jstg"
    ghc_dir = staging / "ghc"
    jstg_dir.mkdir(parents=True, exist_ok=True)
    ghc_dir.mkdir(parents=True, exist_ok=True)
    argv = [frontend, "--jstg-out", str(jstg_dir), "-no-link",
            "-outputdir", str(ghc_dir), f"-i{staging}"]
    for flag in flags:
        argv.extend(shlex.split(flag))
    argv.extend(str(s) for s in sources)
    try:
        proc = procgroup.run(argv, cwd=str(staging), timeout=FRONTEND_TIMEOUT,
                             env=build_env())
        err = proc.returncode, proc.stderr
    except subprocess.TimeoutExpired as exc:
        err = 124, f"frontend timeout after {FRONTEND_TIMEOUT}s: {exc}"
    except procgroup.CaptureTruncatedError as exc:
        err = 124, f"frontend output exceeded capture cap: {exc}"
    emitted = sorted(jstg_dir.glob("*.jstg.json")) if err[0] == 0 else []
    return err[0], err[1], emitted


def _run_rts_once(argv: list[str], rundir: Path, stdin_data: bytes | None,
                  timeout: int, readable: list[Path],
                  java_bin: str) -> tuple[int, str, str]:
    """Run one RTS invocation under sandbox-exec with process-group cleanup."""
    sb = rundir.parent / f"{rundir.name}.sb"
    try:
        sb.write_text(
            jvm_sandbox.profile(rundir.resolve(), Path(java_bin).resolve(),
                                readable,
                                Path(java_bin).resolve().parents[1]),
            encoding="utf-8")
        sb_argv = [jvm_sandbox.SANDBOX_EXEC, "-f", str(sb), *argv]
        env = {**jvm_sandbox.ENVIRONMENT,
               "TMPDIR": str(rundir), "HOME": str(rundir)}
        try:
            proc = procgroup.run(sb_argv, cwd=str(rundir), input=stdin_data,
                                 text=False, timeout=timeout, env=env)
            return (proc.returncode,
                    normalize_output(proc.stdout),
                    normalize_output(proc.stderr))
        except subprocess.TimeoutExpired:
            return 124, "", f"runtime timeout after {timeout}s"
        except procgroup.CaptureTruncatedError as exc:
            return 124, "", f"runtime output exceeded capture cap: {exc}"
    finally:
        try:
            sb.unlink()
        except OSError:
            pass


def run_rts(java_bin: str, posi_lib: str, rts_jar: str, bc_jar: str,
            program_jar: Path, entry: str, rundir: Path,
            stdin_path: Path | None, link_only: bool,
            timeout: int = RUNTIME_TIMEOUT) -> tuple[int, str, str]:
    """Run one RTS invocation exactly once, inside the sandbox profile.

    With pruned ``program.jar`` files the cold ``Json.parse`` takes
    milliseconds, so a single 25s attempt is the verdict: no retry loop
    on 124 is needed.
    """
    argv = [java_bin, "--enable-native-access=ALL-UNNAMED",
            f"-Dghcjvm.posi.lib={posi_lib}", "-Xmx1g",
            "-XX:ActiveProcessorCount=4",
            "-cp", f"{rts_jar}:{bc_jar}", "ghcjvm.rts.Main",
            "--profile", "native"]
    if link_only:
        argv.append("--link-only")
    argv += ["--io", str(program_jar), entry]
    readable = [Path(rts_jar).resolve(), Path(bc_jar).resolve(),
                program_jar.resolve(), Path(posi_lib).resolve(),
                rundir.resolve()]
    stdin_data = stdin_path.read_bytes() if stdin_path else None
    return _run_rts_once(argv, rundir, stdin_data, timeout, readable, java_bin)


def execute_test(suite: str, suite_dir: Path, decl: Decl, info: dict,
                 all_names: set[str], driver: BatchDriver,
                 scratch_parent: Path) -> dict:
    """Execute one eligible test; return its result record."""
    staging = Path(tempfile.mkdtemp(prefix=f"upstream-{decl.name}-",
                                    dir=str(scratch_parent)))
    try:
        return _execute_in(suite, suite_dir, decl, info, all_names,
                           driver, staging)
    finally:
        shutil.rmtree(staging, ignore_errors=True)


def _execute_in(suite: str, suite_dir: Path, decl: Decl, info: dict,
                all_names: set[str], driver: BatchDriver,
                staging: Path) -> dict:
    started = time.time()

    def done(verdict: str, detail: str, **extra: object) -> dict:
        xopts = [o for o in info.get("extra_run_opts", [])
                 if isinstance(o, str)]
        if xopts and (verdict == "PASS" or verdict.startswith("FAIL")):
            detail = (detail + " " if detail else "") + (
                f"(extra_run_opts {xopts} recorded in the declaration "
                f"entry (extra_run_opts field), not passed to "
                f"ghcjvm.rts.Main in Phase 27's direct Main harness)")
        rec: dict = {
            "test": decl.name,
            "action": decl.action,
            "verdict": verdict,
            "detail": detail,
            "expected_exit": info.get("expected_exit", 0),
            "actual_exit": extra.get("actual_exit"),
            "stdout_match": extra.get("stdout_match"),
            "elapsed_s": round(time.time() - started, 3),
            "extra_run_opts": xopts,
        }
        rec.update(extra)
        return rec

    staged = stage_sources(suite_dir, decl, info, all_names, staging)
    if not staged:
        return done("SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE",
                    "staging found no Haskell source")
    flags = [f for f in info.get("flags", []) if isinstance(f, str)]
    exit_code, fe_stderr, emitted = run_frontend(
        driver.info["frontend"], staging, staged, flags)
    if exit_code != 0:
        # Missing-module retry: the frontend names a helper module that
        # lives in the suite but is not yet staged; copy it and rerun once.
        helper: Path | None = None
        m = _MISSING_MODULE_RE.search(fe_stderr)
        if m:
            mod = next((g for g in m.groups() if g), "").strip("`'‘’")
            if mod:
                cand = suite_dir / f"{mod.split('.')[-1]}.hs"
                if cand.is_file() and not (staging / cand.name).exists():
                    helper = cand
        if helper is not None:
            shutil.copy2(helper, staging / helper.name)
            staged = sorted(staging.glob("*.hs")) + sorted(staging.glob("*.lhs"))
            exit_code, fe_stderr, emitted = run_frontend(
                driver.info["frontend"], staging, staged, flags)
        if exit_code != 0:
            verdict, reason = frontend_failure_verdict(fe_stderr)
            return done(verdict, reason, actual_exit=None)
    if not emitted:
        return done("FAIL:FRONTEND", snippet("no JSTG emitted", 160))
    jar = staging / "program.jar"
    try:
        res = driver.compile(f"{suite}:{decl.name}", emitted, jar)
    except RuntimeError as exc:
        return done("FAIL:CODEGEN", snippet(str(exc), 160))
    status = res.get("status")
    if status in ("parse-refused", "admission-refused"):
        return done("FAIL:ADMISSION", snippet(str(res.get("message", "")), 200))
    if status == "codegen-failed":
        return done("FAIL:CODEGEN", snippet(str(res.get("message", "")), 200))
    if status != "ok":
        return done("FAIL:CODEGEN", snippet(str(res.get("message", "")), 200))
    modules = res.get("modules", []) or []
    refused = res.get("refused", []) or []
    if "Main" in modules:
        entry_mod = "Main"
    elif info.get("top_module") in modules:
        entry_mod = info["top_module"]
    elif len(modules) == 1:
        entry_mod = modules[0]
    else:
        entry_mod = modules[0] if modules else "Main"
    entry = f"{entry_mod}.main"
    expected_exit = info.get("expected_exit", 0)
    stdin_path = suite_dir / f"{decl.name}.stdin"
    java_bin = driver.info["java_bin"]
    common = dict(java_bin=java_bin, posi_lib=driver.info["posi_lib"],
                  rts_jar=driver.info["rts_jar"], bc_jar=driver.info["bc_jar"],
                  program_jar=jar, entry=entry, rundir=staging,
                  stdin_path=stdin_path if stdin_path.is_file() else None)
    # ghcjvm.rts.Main without --link-only runs the same Linker step
    # first and exits 3 before executing anything when a reachable
    # binding is refused, so no separate link-only invocation is needed.
    actual_exit, actual_out, actual_err = run_rts(link_only=False, **common)
    if actual_exit == 124:
        return done("FAIL:RUNTIME",
                    f"runtime timeout after {RUNTIME_TIMEOUT}s"
                    f"{snippet(' ' + actual_err, 60)}", actual_exit=124)
    if actual_exit == 3:
        refusal = next(
            (ln.strip() for ln in actual_err.splitlines()
             if "link refused:" in ln),
            "")
        msg = refusal or (refused[0] if refused else snippet(
            (actual_err.strip().splitlines() or ["link refused"])[-1], 200))
        return done("FAIL:ADMISSION", f"link refused: {msg}", actual_exit=3)
    if actual_exit != expected_exit:
        tail = (actual_err.strip().splitlines() or [""])[-3:]
        return done("FAIL:RUNTIME",
                    f"exit {actual_exit} want {expected_exit}: "
                    f"{snippet(' | '.join(tail), 200)}", actual_exit=actual_exit)
    if not info.get("ignore_stdout"):
        expected_out, oracle = expected_stdout(suite_dir, decl.name)
        if not outputs_match(actual_out, expected_out):
            return done("FAIL:OUTPUT_MISMATCH",
                        f"stdout mismatch vs {oracle or '<empty>'}: want "
                        f"{snippet(expected_out)} got {snippet(actual_out)}",
                        actual_exit=actual_exit, stdout_match=False)
    else:
        oracle = None
    if not info.get("ignore_stderr"):
        expected_err, err_oracle = expected_output(
            suite_dir, decl.name, "stderr")
        if not outputs_match(actual_err, expected_err):
            return done("FAIL:OUTPUT_MISMATCH",
                        f"stderr mismatch vs {err_oracle or '<empty>'}: want "
                        f"{snippet(expected_err)} got {snippet(actual_err)}",
                        actual_exit=actual_exit,
                        stdout_match=(None if info.get("ignore_stdout") else True))
    return done("PASS",
                f"exit {actual_exit}" + ("" if oracle else " (no stdout oracle)"),
                actual_exit=actual_exit,
                stdout_match=(None if info.get("ignore_stdout") else True))


# ---------------------------------------------------------------------------
# Campaign orchestration
# ---------------------------------------------------------------------------

def run_campaign(testsuite_root: Path, build_root: Path,
                 scratch_parent: Path) -> dict:
    campaign_started = time.time()
    driver = BatchDriver(build_root)
    ready = driver.start()
    print(f"driver ready: boot_docs={ready.get('boot_docs')} "
          f"closure_docs={ready.get('closure_docs')} "
          f"shared_entries={ready.get('shared_entries')}", flush=True)
    suites: dict = {}
    counters: dict[str, int] = {"pass": 0}
    fail_by: dict[str, int] = {}
    skip_by: dict[str, int] = {}
    try:
        for suite in SUITES:
            suite_dir = testsuite_root / suite
            text = (suite_dir / "all.T").read_text(encoding="utf-8")
            decls = parse_all_t(text)
            assigns = way_assignments(text)
            suite_opts = suite_default_opts(text)
            all_names = {d.name for d in decls}
            declarations = count_declarations(text)
            jobs: list[tuple[Decl, dict]] = []
            results: list[dict] = []
            for decl in decls:
                kind, category, info = classify_pre(
                    suite, suite_dir, decl, assigns, all_names,
                    suite_opts=suite_opts)
                if kind == "skip":
                    results.append({
                        "test": decl.name,
                        "action": decl.action,
                        "verdict": category,
                        "detail": info.get("reason", ""),
                        "expected_exit": info.get("expected_exit", 0),
                        "actual_exit": None,
                        "stdout_match": None,
                        "elapsed_s": 0.0,
                        "extra_run_opts": [
                            o for o in info.get("extra_run_opts", [])
                            if isinstance(o, str)],
                    })
                    skip_by[category] = skip_by.get(category, 0) + 1
                else:
                    jobs.append((decl, info))
            print(f"suite {suite}: {len(decls)} live, "
                  f"{len(jobs)} to execute, "
                  f"{len(results)} pre-skipped", flush=True)
            with futures.ThreadPoolExecutor(max_workers=MAX_WORKERS) as pool:
                future_map = {
                    pool.submit(execute_test, suite, suite_dir, decl, info,
                                all_names, driver, scratch_parent): decl.name
                    for decl, info in jobs
                }
                pending = len(future_map)
                for fut in futures.as_completed(future_map):
                    name = future_map[fut]
                    try:
                        rec = fut.result()
                    except Exception as exc:  # noqa: BLE001
                        rec = {
                            "test": name, "action": "?",
                            "verdict": "FAIL:RUNTIME",
                            "detail": f"harness error: {snippet(str(exc), 160)}",
                            "expected_exit": 0, "actual_exit": None,
                            "stdout_match": None, "elapsed_s": 0.0,
                        }
                    results.append(rec)
                    v = rec["verdict"]
                    if v == "PASS":
                        counters["pass"] += 1
                    elif v.startswith("FAIL"):
                        fail_by[v] = fail_by.get(v, 0) + 1
                    else:
                        skip_by[v] = skip_by.get(v, 0) + 1
                    pending -= 1
                    print(f"PROGRESS {suite}:{name} {v} "
                          f"({len(results)}/{len(decls)} suite, "
                          f"{pending} pending)", flush=True)
            by_name = {r["test"]: r for r in results}
            ordered = [by_name[d.name] for d in decls]
            suite_pass = sum(1 for r in ordered if r["verdict"] == "PASS")
            suite_fail = sum(1 for r in ordered if r["verdict"].startswith("FAIL"))
            suite_skip = sum(1 for r in ordered if r["verdict"].startswith("SKIPPED"))
            suites[suite] = {
                "declarations": declarations,
                "live_declarations": len(decls),
                "pass": suite_pass,
                "fail": suite_fail,
                "skipped": suite_skip,
                "results": ordered,
            }
            # Per-suite scratch hygiene: nothing under our parent may remain.
            leftovers = [p for p in scratch_parent.glob("upstream-*")
                         if p.exists()]
            if leftovers:
                print(f"warning: {len(leftovers)} scratch dirs remain; "
                      f"removing", flush=True)
                for p in leftovers:
                    shutil.rmtree(p, ignore_errors=True)
    finally:
        driver.stop()
    total_elapsed = round(time.time() - campaign_started, 1)
    live = sum(s["live_declarations"] for s in suites.values())
    report = {
        "schema": SCHEMA,
        "generator": "scripts/run_upstream_testsuite_campaign.py",
        "generated": datetime_mod.date.today().isoformat(),
        "ghc_source": str(testsuite_root),
        "environment": dict(ENVIRONMENT),
        "compatibility_profile": dict(ENVIRONMENT),
        "suites": SUITES,
        "expected_declarations": EXPECTED_DECLARATIONS,
        "total_declarations": TOTAL_DECLARATIONS,
        "per_suite": suites,
        "summary": {
            "total_declarations": TOTAL_DECLARATIONS,
            "live_declarations": live,
            "pass": counters["pass"],
            "fail_total": sum(fail_by.values()),
            "fail_by_verdict": dict(sorted(fail_by.items())),
            "skipped_total": sum(skip_by.values()),
            "skipped_by_verdict": dict(sorted(skip_by.items())),
        },
        "timings": {
            "total_elapsed_s": total_elapsed,
            "frontend_timeout_s": FRONTEND_TIMEOUT,
            "runtime_timeout_s": RUNTIME_TIMEOUT,
            "max_workers": MAX_WORKERS,
        },
    }
    return report


def _is_timeout_record(rec: dict) -> bool:
    """True when a stored result is a timeout under either timeout bound."""
    if rec.get("actual_exit") == 124:
        return True
    return "timeout" in str(rec.get("detail", "")).lower()


def _mentions_stderr(suite_dir: Path, decl: Decl, info: dict) -> bool:
    """True when the test's own sources mention stderr/hPutStr."""
    srcs = [suite_dir / f"{decl.name}.hs", suite_dir / f"{decl.name}.lhs"]
    top = info.get("top_module")
    if top:
        srcs += [suite_dir / f"{top}.hs", suite_dir / f"{top}.lhs"]
    for extra in info.get("extra_files", []):
        if isinstance(extra, str):
            srcs.append(suite_dir / extra)
    for p in srcs:
        try:
            text = p.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        if "stderr" in text or "hPutStr" in text:
            return True
    return False


_RERUN_FAIL_VERDICTS = ("FAIL:FRONTEND", "FAIL:ADMISSION", "FAIL:OUTPUT_MISMATCH")


def _select_timeout(suite: str, suite_dir: Path, decl: Decl, kind: str,
                    category: str, info: dict, stored: dict | None) -> bool:
    """Select stored timeout records (``--rerun-timeouts``)."""
    return _is_timeout_record(stored or {})


def _select_affected(suite: str, suite_dir: Path, decl: Decl, kind: str,
                     category: str, info: dict, stored: dict | None) -> bool:
    """Select tests affected by the remediated classification (``--rerun-affected``).

    All of ``simplCore/should_run`` (now ``-O`` with sibling helpers
    staged), plus every test elsewhere whose pre-execution verdict, skip
    reason, flags, extra files, or expected exit changed, whose stored
    verdict was ``FAIL:FRONTEND``/``FAIL:ADMISSION``/``FAIL:OUTPUT_MISMATCH``,
    or whose sources mention ``stderr``/``hPutStr`` (now always
    stderr-compared).
    """
    if suite == "simplCore/should_run":
        return True
    rec = stored or {}
    verdict = rec.get("verdict", "")
    if verdict in _RERUN_FAIL_VERDICTS:
        return True
    if kind == "skip":
        if verdict != category:
            return True
        return info.get("reason", "") != rec.get("detail", "")
    if verdict in ("SKIPPED:FOREIGN_C_OR_CMM_BUILD",
                   "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE"):
        return True
    if rec.get("expected_exit") != info.get("expected_exit", 0):
        return True
    if info.get("extra_files"):
        return True
    if "-O" in [f for f in info.get("flags", []) if isinstance(f, str)]:
        return True
    return _mentions_stderr(suite_dir, decl, info)


def _rerun_matching(testsuite_root: Path, build_root: Path,
                    scratch_parent: Path, select, label: str) -> dict:
    """Re-execute selected tests and merge them back into the stored report.

    ``select(suite, suite_dir, decl, kind, category, info, stored)``
    decides per live declaration; matches run through ``BatchDriver`` at
    ``MAX_WORKERS`` and replace their records in
    ``per_suite[suite]["results"]`` before per-suite pass/fail/skipped, the
    summary, and timings are recomputed.
    """
    rerun_started = time.time()
    try:
        report = json.loads(JSON_PATH.read_text(encoding="utf-8"))
    except FileNotFoundError:
        raise SystemExit(f"{label}: missing {JSON_PATH}")
    except json.JSONDecodeError as exc:
        raise SystemExit(f"{label}: {JSON_PATH} is not valid JSON: {exc}")
    per_suite = report.get("per_suite") or {}
    targets: dict[str, list[tuple[Decl, dict]]] = {}
    fresh_infos: dict[str, dict[str, dict]] = {}
    total_targets = 0
    for suite in SUITES:
        stored = (per_suite.get(suite) or {}).get("results") or []
        by_stored = {r.get("test"): r for r in stored}
        suite_dir = testsuite_root / suite
        text = (suite_dir / "all.T").read_text(encoding="utf-8")
        decls = parse_all_t(text)
        assigns = way_assignments(text)
        suite_opts = suite_default_opts(text)
        all_names = {d.name for d in decls}
        jobs: list[tuple[Decl, dict]] = []
        for decl in decls:
            kind, category, info = classify_pre(
                suite, suite_dir, decl, assigns, all_names,
                suite_opts=suite_opts)
            fresh_infos.setdefault(suite, {})[decl.name] = info
            if not select(suite, suite_dir, decl, kind, category, info,
                          by_stored.get(decl.name)):
                continue
            if kind == "skip":
                jobs.append((decl, {"__pre_skip__": category,
                                   "__reason__": info.get("reason", ""),
                                   "__expected__": info.get("expected_exit", 0),
                                   "__action__": decl.action,
                                   "__extra_run_opts__": [
                                       o for o in info.get(
                                           "extra_run_opts", [])
                                       if isinstance(o, str)]}))
            else:
                jobs.append((decl, info))
        targets[suite] = jobs
        total_targets += len(jobs)
    print(f"{label}: {total_targets} selected records across "
          f"{len(SUITES)} suites", flush=True)
    driver = BatchDriver(build_root)
    ready = driver.start()
    print(f"driver ready: boot_docs={ready.get('boot_docs')} "
          f"closure_docs={ready.get('closure_docs')} "
          f"shared_entries={ready.get('shared_entries')}", flush=True)
    try:
        for suite in SUITES:
            jobs = targets.get(suite, [])
            if not jobs:
                continue
            suite_dir = testsuite_root / suite
            text = (suite_dir / "all.T").read_text(encoding="utf-8")
            assigns = way_assignments(text)
            decls = parse_all_t(text)
            all_names = {d.name for d in decls}
            stored = (per_suite.get(suite) or {}).get("results") or []
            by_test = {r.get("test"): r for r in stored}
            print(f"suite {suite}: re-executing {len(jobs)} selected",
                  flush=True)

            def _run_one(job: tuple[Decl, dict]) -> dict:
                decl, info = job
                if "__pre_skip__" in info:
                    return {
                        "test": decl.name,
                        "action": info.get("__action__", decl.action),
                        "verdict": info["__pre_skip__"],
                        "detail": info.get("__reason__", ""),
                        "expected_exit": info.get("__expected__", 0),
                        "actual_exit": None,
                        "stdout_match": None,
                        "elapsed_s": 0.0,
                        "extra_run_opts": list(info.get(
                            "__extra_run_opts__", [])),
                    }
                return execute_test(suite, suite_dir, decl, info,
                                    all_names, driver, scratch_parent)

            with futures.ThreadPoolExecutor(max_workers=MAX_WORKERS) as pool:
                future_map = {pool.submit(_run_one, job): job[0].name
                              for job in jobs}
                for fut in futures.as_completed(future_map):
                    name = future_map[fut]
                    try:
                        rec = fut.result()
                    except Exception as exc:  # noqa: BLE001
                        rec = {
                            "test": name, "action": "?",
                            "verdict": "FAIL:RUNTIME",
                            "detail": f"harness error: {snippet(str(exc), 160)}",
                            "expected_exit": 0, "actual_exit": None,
                            "stdout_match": None, "elapsed_s": 0.0,
                        }
                    by_test[name] = rec
                    print(f"PROGRESS {suite}:{name} {rec['verdict']}",
                          flush=True)
            names_in_order = [d.name for d in decls]
            ordered = [by_test[n] for n in names_in_order]
            per = per_suite[suite]
            per["results"] = ordered
            per["pass"] = sum(1 for r in ordered if r["verdict"] == "PASS")
            per["fail"] = sum(1 for r in ordered
                              if str(r["verdict"]).startswith("FAIL"))
            per["skipped"] = sum(1 for r in ordered
                                 if str(r["verdict"]).startswith("SKIPPED"))
            leftovers = [p for p in scratch_parent.glob("upstream-*")
                         if p.exists()]
            if leftovers:
                print(f"warning: {len(leftovers)} scratch dirs remain; "
                      f"removing", flush=True)
                for p in leftovers:
                    shutil.rmtree(p, ignore_errors=True)
    finally:
        driver.stop()
    # Backfill the declaration-entry ``extra_run_opts`` field (and the
    # Phase 27 direct-``Main`` caveat in ``detail`` for ``PASS``/``FAIL``
    # records) for entries this run did not regenerate, so the merged
    # report uniformly records what the harness never passes through.
    for suite in SUITES:
        infos = fresh_infos.get(suite, {})
        for r in (per_suite.get(suite) or {}).get("results") or []:
            xopts = [o for o in (infos.get(r.get("test")) or {}).get(
                "extra_run_opts", []) if isinstance(o, str)]
            if "extra_run_opts" not in r:
                r["extra_run_opts"] = xopts
            v = r.get("verdict", "")
            if xopts and (v == "PASS" or str(v).startswith("FAIL")):
                if "not passed to ghcjvm.rts.Main" not in str(
                        r.get("detail", "")):
                    r["detail"] = ((str(r.get("detail") or "") + " ")
                                   if r.get("detail") else "") + (
                        f"(extra_run_opts {xopts} recorded in the "
                        f"declaration entry (extra_run_opts field), not "
                        f"passed to ghcjvm.rts.Main in Phase 27's direct "
                        f"Main harness)")
    npass = 0
    cat_fail: dict[str, int] = {}
    cat_skip: dict[str, int] = {}
    for suite in SUITES:
        for r in (per_suite.get(suite) or {}).get("results") or []:
            v = r.get("verdict", "")
            if v == "PASS":
                npass += 1
            elif str(v).startswith("FAIL"):
                cat_fail[v] = cat_fail.get(v, 0) + 1
            elif str(v).startswith("SKIPPED"):
                cat_skip[v] = cat_skip.get(v, 0) + 1
    live = sum((per_suite.get(s) or {}).get("live_declarations", 0)
               for s in SUITES)
    report["per_suite"] = per_suite
    report["environment"] = dict(ENVIRONMENT)
    report["compatibility_profile"] = dict(ENVIRONMENT)
    report["summary"] = {
        "total_declarations": TOTAL_DECLARATIONS,
        "live_declarations": live,
        "pass": npass,
        "fail_total": sum(cat_fail.values()),
        "fail_by_verdict": dict(sorted(cat_fail.items())),
        "skipped_total": sum(cat_skip.values()),
        "skipped_by_verdict": dict(sorted(cat_skip.items())),
    }
    report["timings"] = {
        "total_elapsed_s": round(time.time() - rerun_started, 1),
        "frontend_timeout_s": FRONTEND_TIMEOUT,
        "runtime_timeout_s": RUNTIME_TIMEOUT,
        "max_workers": MAX_WORKERS,
    }
    report["generated"] = datetime_mod.date.today().isoformat()
    report["generator"] = "scripts/run_upstream_testsuite_campaign.py"
    return report


def rerun_timeouts(testsuite_root: Path, build_root: Path,
                   scratch_parent: Path) -> dict:
    """Re-execute only stored timeout records and merge them back.

    Loads ``docs/reports/ghc-testsuite-campaign.json``, re-runs every
    test declaration whose stored result has ``actual_exit == 124`` or
    ``"timeout"`` in ``detail`` (through ``BatchDriver`` at
    ``MAX_WORKERS``), replaces those records in
    ``per_suite[suite]["results"]``, and recomputes per-suite
    pass/fail/skipped, the summary, and timings.
    """
    return _rerun_matching(testsuite_root, build_root, scratch_parent,
                           _select_timeout, "rerun-timeouts")


def rerun_affected(testsuite_root: Path, build_root: Path,
                   scratch_parent: Path) -> dict:
    """Re-execute classification-affected tests and merge them back.

    Re-runs all of ``simplCore/should_run`` plus every test elsewhere
    whose verdict, skip reason, flags, extra files, or expected exit
    changed, whose stored verdict was ``FAIL:FRONTEND``/``FAIL:ADMISSION``/
    ``FAIL:OUTPUT_MISMATCH``, or whose sources mention ``stderr``/
    ``hPutStr``; see ``_select_affected``.
    """
    return _rerun_matching(testsuite_root, build_root, scratch_parent,
                           _select_affected, "rerun-affected")


def render_markdown(report: dict) -> str:
    lines = [
        "# GHC Testsuite Campaign (Phase 27)",
        "",
        f"Generated: {report['generated']} by `{report['generator']}`.",
        "",
        f"Upstream source: `{report['ghc_source']}`.",
        "",
        f"Schema: {report['schema']}; declaration denominator "
        f"{report['summary']['total_declarations']} "
        f"({report['summary']['live_declarations']} live declarations across "
        f"{len(report['suites'])} suites; the remaining "
        f"{report['summary']['total_declarations'] - report['summary']['live_declarations']} "
        "is the commented-out codeGen `#test('T7319'...)` line).",
        "",
        "Every suite ran through the warm-JVM batch driver "
        "(`UpstreamTestsuiteBatchDriver`): boot documents parsed and boot "
        "closures compiled once, then per-test frontend + single-module "
        "compile + `ghcjvm.rts.Main --profile native` execution with "
        "per-test timeouts "
        f"({report['timings']['frontend_timeout_s']}s frontend, "
        f"{report['timings']['runtime_timeout_s']}s runtime, "
        f"{report['timings']['max_workers']} workers).",
        "",
        "Command-line `extra_run_opts(...)` entries are recorded in each "
        "declaration entry's `extra_run_opts` field and are not passed to "
        "`ghcjvm.rts.Main` in Phase 27's direct `Main` harness: the harness "
        "runs the compiled `program.jar` entry with no extra RTS/test-runner "
        "arguments, so `PASS`/`FAIL` records with a non-empty `extra_run_opts` "
        "field carry that caveat in their `detail`.",
        "",
        "## Environment",
        "",
        "Compatibility profile per `INV-COMP-003`:",
        "",
        f"- GHC source profile: `{report['environment']['ghc_source_profile']}`",
        f"- JSTG ABI: `{report['environment']['jstg_abi']}`",
        f"- RTS ABI: `{report['environment']['rts_abi']}`",
        f"- JVM version: `{report['environment']['jvm_version']}`",
        f"- machine model: `{report['environment']['machine_model']}`",
        f"- platform profile: `{report['environment']['platform_profile']}`",
        "",
        "## Totals",
        "",
        "| verdict | count |",
        "| --- | --- |",
        f"| PASS | {report['summary']['pass']} |",
    ]
    for verdict in sorted(report["summary"]["fail_by_verdict"]):
        lines.append(f"| {verdict} | {report['summary']['fail_by_verdict'][verdict]} |")
    for verdict in sorted(report["summary"]["skipped_by_verdict"]):
        lines.append(
            f"| {verdict} | {report['summary']['skipped_by_verdict'][verdict]} |")
    lines += ["", "## Per-suite results", "",
              "| suite | declarations | live | pass | fail | skipped |",
              "| --- | --- | --- | --- | --- | --- |"]
    for suite in report["suites"]:
        per = report["per_suite"][suite]
        lines.append(
            f"| {suite} | {per['declarations']} | {per['live_declarations']} "
            f"| {per['pass']} | {per['fail']} | {per['skipped']} |")
    lines += ["", "## Verdict legend", "",
              "- `PASS`: expected exit code and stdout (plus stderr when a "
              "`.stderr` oracle exists) match after trailing-newline / "
              "`\\r\\n` normalization.",
              "- `FAIL:FRONTEND`: `ghc-jvm-frontend` exited nonzero for a "
              "reason other than a missing non-boot package/module.",
              "- `FAIL:ADMISSION`: reachable refused binding/primop (RTS "
              "exit 3) or a test-document parse/admission refusal.",
              "- `FAIL:CODEGEN`: `Main.compileModule` raised "
              "`Codegen.Failure` (or a batch jar write failed).",
              "- `FAIL:OUTPUT_MISMATCH`: exit code matched but stdout (or "
              "`.stderr`) differs from the oracle.",
              "- `FAIL:RUNTIME`: unexpected exit code (1, 4, 5) or timeout "
              "(a single 25s attempt per invocation; no retry).",
              "- `SKIPPED:*`: pre-execution `all.T` rules (foreign C/Cmm "
              "build, harness condition/multi-file, non-boot `-package`) or "
              "a frontend failure naming a missing non-boot module.",
              "",
              "## Reproduce",
              "",
              "```",
              "python3 scripts/run_upstream_testsuite_campaign.py --run-campaign --write",
              "python3 scripts/run_upstream_testsuite_campaign.py --check",
              "```",
              ""]
    return "\n".join(lines)


# ---------------------------------------------------------------------------
# --write / --check
# ---------------------------------------------------------------------------

def write_reports(report: dict) -> None:
    JSON_PATH.parent.mkdir(parents=True, exist_ok=True)
    JSON_PATH.write_text(json.dumps(report, indent=2, sort_keys=True) + "\n",
                         encoding="utf-8")
    MD_PATH.write_text(render_markdown(report), encoding="utf-8")
    print(f"wrote {JSON_PATH} and {MD_PATH}", flush=True)


def check_reports(testsuite_root: Path) -> int:
    """Validate committed reports without re-running the 563 tests."""
    errors: list[str] = []
    if not JSON_PATH.is_file():
        errors.append(f"missing {JSON_PATH}")
    if not MD_PATH.is_file():
        errors.append(f"missing {MD_PATH}")
    if errors:
        for e in errors:
            print(f"check FAILED: {e}", flush=True)
        return 1
    try:
        report = json.loads(JSON_PATH.read_text(encoding="utf-8"))
    except json.JSONDecodeError as exc:
        print(f"check FAILED: {JSON_PATH} is not valid JSON: {exc}", flush=True)
        return 1
    if report.get("schema") != SCHEMA:
        errors.append(f"schema {report.get('schema')} != {SCHEMA}")
    if report.get("generator") != "scripts/run_upstream_testsuite_campaign.py":
        errors.append("generator mismatch")
    if report.get("environment") != ENVIRONMENT:
        errors.append("environment block mismatch (INV-COMP-003)")
    if report.get("compatibility_profile") != ENVIRONMENT:
        errors.append("compatibility_profile block mismatch (INV-COMP-003)")
    # The ABI source of truth is jvm/rts/src/ghcjvm/rts/Abi.java: parse it
    # here independently (not via _read_abi_constants) and require both
    # blocks to name the live constants.
    try:
        abi_text = _ABI_JAVA.read_text(encoding="utf-8")
    except OSError as exc:
        errors.append(f"Abi.java unreadable: {exc}")
        abi_text = ""
    if abi_text:
        for field, const in (("jstg_abi", "JSTG_ABI"),
                             ("rts_abi", "RTS_ABI")):
            m = re.search(
                r"public\s+static\s+final\s+String\s+" + const
                + r"\s*=\s*\"([^\"]+)\"",
                abi_text,
            )
            if m is None:
                errors.append(f"{const} not found in {_ABI_JAVA}")
                continue
            for block in ("environment", "compatibility_profile"):
                got = (report.get(block) or {}).get(field)
                if got != m.group(1):
                    errors.append(
                        f"{block} {field} {got!r} != live {const} "
                        f"{m.group(1)!r} in {_ABI_JAVA}")
    if not testsuite_root.is_dir():
        print(f"check FAILED: testsuite root not found: {testsuite_root}",
              flush=True)
        return 1
    # Exact 563 declaration denominator against live all.T files.
    live_total = 0
    for suite in SUITES:
        all_t = testsuite_root / suite / "all.T"
        if not all_t.is_file():
            errors.append(f"missing live {all_t}")
            continue
        text = all_t.read_text(encoding="utf-8")
        got = count_declarations(text)
        want = EXPECTED_DECLARATIONS[suite]
        if got != want:
            errors.append(f"{suite}: live denominator {got} != expected {want}")
        live = parse_all_t(text)
        live_total += len(live)
        if suite == "codeGen/should_run":
            if got - len(live) != 1:
                errors.append(f"{suite}: comment gap {got - len(live)} != 1 "
                              f"(the #test('T7319'...) line)")
            if not re.search(r"(?m)^\s*#\s*test\(\s*['\"]T7319['\"]", text):
                errors.append(f"{suite}: commented-out T7319 declaration "
                              f"missing from live all.T")
        elif got != len(live):
            errors.append(f"{suite}: live {len(live)} != denominator {got} "
                          f"(no commented-out declarations expected)")
        per = (report.get("per_suite") or {}).get(suite)
        if per is None:
            errors.append(f"{suite}: absent from report per_suite")
            continue
        if per.get("declarations") != got:
            errors.append(f"{suite}: stored declarations {per.get('declarations')} "
                          f"!= live {got}")
        if per.get("live_declarations") != len(live):
            errors.append(f"{suite}: stored live {per.get('live_declarations')} "
                          f"!= parsed {len(live)}")
        names = [d.name for d in live]
        if len(set(names)) != len(names):
            errors.append(f"{suite}: duplicate test names in live all.T")
        stored = per.get("results") or []
        if [r.get("test") for r in stored] != names:
            errors.append(f"{suite}: stored results do not match live "
                          f"declaration order/names")
        # Every stored result must agree with a fresh pre-execution
        # classification of the live declaration.
        assigns = way_assignments(text)
        suite_opts = suite_default_opts(text)
        all_names = set(names)
        by_test = {r.get("test"): r for r in stored}
        for decl in live:
            r = by_test.get(decl.name)
            if r is None:
                continue
            kind, category, _ = classify_pre(
                suite, testsuite_root / suite, decl, assigns, all_names,
                suite_opts=suite_opts)
            if kind == "skip":
                if r.get("verdict") != category:
                    errors.append(
                        f"{suite}:{decl.name}: pre-skip {category} but "
                        f"stored {r.get('verdict')}")
            else:
                if r.get("verdict") in (
                        "SKIPPED:FOREIGN_C_OR_CMM_BUILD",
                        "SKIPPED:HARNESS_CONDITION_OR_MULTI_FILE"):
                    errors.append(
                        f"{suite}:{decl.name}: pre-run but stored "
                        f"{r.get('verdict')}")
                if (r.get("verdict") == "SKIPPED:NON_BOOT_PACKAGE"
                        and not r.get("detail", "").startswith("module=")):
                    errors.append(
                        f"{suite}:{decl.name}: stored NON_BOOT_PACKAGE "
                        f"without module= detail")
        for r in stored:
            if r.get("verdict") not in VERDICTS:
                errors.append(f"{suite}:{r.get('test')}: bad verdict "
                              f"{r.get('verdict')}")
        ps = (per.get("pass", 0), per.get("fail", 0), per.get("skipped", 0))
        if ps[0] + ps[1] + ps[2] != len(live):
            errors.append(f"{suite}: pass+fail+skipped {ps} != live {len(live)}")
        recount = {"pass": 0, "fail": 0, "skipped": 0}
        for r in stored:
            v = r.get("verdict", "")
            if v == "PASS":
                recount["pass"] += 1
                if r.get("actual_exit") != r.get("expected_exit"):
                    errors.append(f"{suite}:{r.get('test')}: PASS with "
                                  f"actual_exit != expected_exit")
                if r.get("stdout_match") is False:
                    errors.append(f"{suite}:{r.get('test')}: PASS with "
                                  f"stdout_match false")
            elif v.startswith("FAIL"):
                recount["fail"] += 1
            elif v.startswith("SKIPPED"):
                recount["skipped"] += 1
        if (recount["pass"], recount["fail"], recount["skipped"]) != ps:
            errors.append(f"{suite}: stored totals {ps} != recount "
                          f"{tuple(recount.values())}")
    summary = report.get("summary") or {}
    if summary.get("total_declarations") != TOTAL_DECLARATIONS:
        errors.append(f"summary total {summary.get('total_declarations')} "
                      f"!= {TOTAL_DECLARATIONS}")
    if summary.get("live_declarations") != live_total:
        errors.append(f"summary live {summary.get('live_declarations')} "
                      f"!= {live_total}")
    cat_fail: dict[str, int] = {}
    cat_skip: dict[str, int] = {}
    npass = 0
    for suite in SUITES:
        per = (report.get("per_suite") or {}).get(suite, {})
        for r in per.get("results") or []:
            v = r.get("verdict", "")
            if v == "PASS":
                npass += 1
            elif v.startswith("FAIL"):
                cat_fail[v] = cat_fail.get(v, 0) + 1
            elif v.startswith("SKIPPED"):
                cat_skip[v] = cat_skip.get(v, 0) + 1
    if summary.get("pass") != npass:
        errors.append(f"summary pass {summary.get('pass')} != recount {npass}")
    if summary.get("fail_by_verdict") != dict(sorted(cat_fail.items())):
        errors.append("summary fail_by_verdict != recount")
    if summary.get("skipped_by_verdict") != dict(sorted(cat_skip.items())):
        errors.append("summary skipped_by_verdict != recount")
    if summary.get("fail_total") != sum(cat_fail.values()):
        errors.append("summary fail_total != recount")
    if summary.get("skipped_total") != sum(cat_skip.values()):
        errors.append("summary skipped_total != recount")
    # Markdown parity: the committed file must equal a fresh render.
    try:
        rendered = render_markdown(report)
    except Exception as exc:  # noqa: BLE001
        errors.append(f"markdown render failed: {exc}")
        rendered = ""
    if rendered and MD_PATH.read_text(encoding="utf-8") != rendered:
        errors.append(f"{MD_PATH} is not byte-identical to a fresh render "
                      f"of {JSON_PATH}")
    if errors:
        for e in errors:
            print(f"check FAILED: {e}", flush=True)
        return 1
    print(f"check ok: {TOTAL_DECLARATIONS} declarations, "
          f"{live_total} live, pass={summary.get('pass')}, "
          f"fail={summary.get('fail_total')}, "
          f"skipped={summary.get('skipped_total')}", flush=True)
    return 0


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--run-campaign", action="store_true",
                    help="execute the full campaign across the 6 suites")
    ap.add_argument("--rerun-timeouts", action="store_true",
                    help="re-execute only stored timeout records "
                    "(actual_exit == 124 or 'timeout' in detail) and merge")
    ap.add_argument("--rerun-affected", action="store_true",
                    help="re-execute classification-affected tests "
                    "(all of simplCore plus changed/failed/stderr tests) "
                    "and merge")
    ap.add_argument("--write", action="store_true",
                    help="write docs/reports JSON + Markdown")
    ap.add_argument("--check", action="store_true",
                    help="validate committed reports without re-running")
    ap.add_argument("--testsuite-root", default=str(DEFAULT_TESTSUITE_ROOT),
                    help="upstream testsuite tests/ directory")
    ap.add_argument("--build-root", default=str(ROOT / ".build"),
                    help="repository BUILD_ROOT with jars and frontend")
    ap.add_argument("--scratch-parent", default=None,
                    help="parent dir for per-test scratch (default: mkdtemp)")
    args = ap.parse_args(argv)
    testsuite_root = Path(args.testsuite_root)
    build_root = Path(args.build_root)
    if args.check:
        return check_reports(testsuite_root)
    if args.rerun_timeouts or args.rerun_affected:
        if not testsuite_root.is_dir():
            print(f"testsuite root not found: {testsuite_root}", flush=True)
            return 2
        scratch_parent = (Path(args.scratch_parent) if args.scratch_parent
                          else Path(tempfile.mkdtemp(prefix="upstream-rerun-")))
        scratch_parent.mkdir(parents=True, exist_ok=True)
        try:
            if args.rerun_affected:
                report = rerun_affected(
                    testsuite_root, build_root, scratch_parent)
            else:
                report = rerun_timeouts(
                    testsuite_root, build_root, scratch_parent)
        finally:
            if args.scratch_parent is None:
                shutil.rmtree(scratch_parent, ignore_errors=True)
        if args.write:
            write_reports(report)
        else:
            print(json.dumps(report["summary"], indent=2, sort_keys=True),
                  flush=True)
        print(f"DONE pass={report['summary']['pass']} "
              f"fail={report['summary']['fail_total']} "
              f"skipped={report['summary']['skipped_total']} "
              f"elapsed={report['timings']['total_elapsed_s']}s", flush=True)
        return 0
    if args.run_campaign:
        if not testsuite_root.is_dir():
            print(f"testsuite root not found: {testsuite_root}", flush=True)
            return 2
        scratch_parent = (Path(args.scratch_parent) if args.scratch_parent
                          else Path(tempfile.mkdtemp(prefix="upstream-campaign-")))
        scratch_parent.mkdir(parents=True, exist_ok=True)
        try:
            report = run_campaign(testsuite_root, build_root, scratch_parent)
        finally:
            if args.scratch_parent is None:
                shutil.rmtree(scratch_parent, ignore_errors=True)
        if args.write:
            write_reports(report)
        else:
            print(json.dumps(report["summary"], indent=2, sort_keys=True),
                  flush=True)
        print(f"DONE pass={report['summary']['pass']} "
              f"fail={report['summary']['fail_total']} "
              f"skipped={report['summary']['skipped_total']} "
              f"elapsed={report['timings']['total_elapsed_s']}s", flush=True)
        return 0
    ap.print_help()
    return 2


if __name__ == "__main__":
    raise SystemExit(main())
