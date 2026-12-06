#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Run each spike's own gate without rewriting tracked artifacts.

Option (b): tracked results/out stay frozen. The gate runs into --scratch
(SPIKE_ARTIFACT_DIR / RESULTS=) and then compares. A failing spike make
still fails this process.
"""
from __future__ import annotations

import argparse
import importlib.util
import os
import shutil
import sys
from pathlib import Path

# Default wall clock per spike gate (make ready must not hang forever).
DEFAULT_SPIKE_TIMEOUT = 1200


# Note [B3 spike-gates single-pass module cache]: ``run_one`` is
# invoked once per spike and each helper (``_compare_mod``,
# ``_procgroup``, ``_agent_env``) re-executed its module from source
# on every call, so N spikes paid 3N module executions. The cache
# executes each helper module exactly once; the returned module
# objects (and their semantics) are unchanged.
_MOD_CACHE: dict[str, object] = {}


def _load(name: str, rel: str):
    cached = _MOD_CACHE.get(name)
    if cached is not None:
        return cached
    spec = importlib.util.spec_from_file_location(
        name, Path(__file__).resolve().parent / rel
    )
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    _MOD_CACHE[name] = mod
    return mod


def _compare_mod():
    return _load("compare_spike_artifacts", "compare_spike_artifacts.py")


def _procgroup():
    return _load("procgroup", "procgroup.py")


def _agent_env():
    return _load("agent_env", "agent_env.py")


# 2026-09-05 review finding 11. This used to DISCOVER the gate by taking the
# first of check/verify/test present in the Makefile. That is fragile in the
# direction that loses coverage silently: adding a `check:` alias to
# spikes/reachability would have dropped `negative crosscheck
# crosscheck-control mutants` with nothing to notice, because the artifact
# those targets guard records nothing about the R7 controls. Naming the target
# per spike makes a coverage change a visible edit here.
GATE_TARGET = {
    "classfile": "check",     # check: test negative
    "deadlock": "check",      # check: test negative
    "ffi": "check",
    "reachability": "verify", # verify: test negative crosscheck crosscheck-control mutants
    "stack": "check",         # check: build forbidden run negative
    "storage": "check",       # check: build forbidden run fault
}


def gate_target(spike_name: str, makefile: Path) -> str:
    want = GATE_TARGET.get(spike_name)
    if want is None:
        raise SystemExit(
            f"NO NAMED GATE TARGET for spike {spike_name!r}. Add it to "
            f"GATE_TARGET in {Path(__file__).name} rather than letting the "
            f"runner guess, so a coverage change is a visible edit.")
    text = makefile.read_text()
    # Note [B3 spike-gates single-pass target probe]: the ``want:``
    # prefix was rebuilt by f-string on every Makefile line; it is
    # hoisted once so the single scan over the split lines performs
    # no per-line allocation, with identical matching.
    prefix = want + ":"
    if not any(line.startswith(prefix) for line in text.splitlines()):
        raise SystemExit(
            f"MISSING GATE TARGET: {makefile.parent}/ declares no {want!r} "
            f"target, which GATE_TARGET names for this spike")
    return want


# Re-applied from the parent after sanitize_env(). Neither name is on the
# deny list. They stay out of agent_env.KEEP: only this gate needs them.
#
# Survey of spikes/*/Makefile (I4-1):
#   CC  — ffi/Makefile `CC ?= clang` and `command -v $(CC)`. GNU make's
#         built-in CC has origin `default`, so `?=` does not assign when CC
#         is unset. The child then records `command -v cc` (`.../bin/cc`).
#         Frozen spikes/ffi/results/toolchain.txt records `.../bin/clang`.
#         compare_spike_artifacts normalises only the store hash, so ready
#         fails at ffi and the later spikes never run.
#   CXX — no spike Makefile reads it. Make's built-in CXX is `c++` with the
#         same default-origin trap, so it is kept beside CC.
# Already kept by sanitize_env, so not listed here:
#   JAVA_HOME (KEEP); NIX_CC, NIX_CFLAGS_COMPILE, NIX_LDFLAGS (KEEP_NIX_EXACT);
#   NIX_*_WRAPPER_TARGET_* (KEEP_NIX_MARKER). ffi and storage read JAVA_HOME;
#   the clang wrapper reads the NIX_* names.
# Not passed: AR, LD, and PKG_CONFIG_PATH. No spike Makefile reads them.
SPIKE_TOOLCHAIN_FROM_PARENT = {
    "CC": (
        "ffi records command -v $(CC); an unset CC leaves make's default cc, "
        "which resolves to bin/cc against the frozen bin/clang"
    ),
    "CXX": (
        "same default-origin trap as CC (built-in c++); no spike Makefile "
        "reads CXX today"
    ),
}


def spike_env(dest: Path) -> dict[str, str]:
    """Sanitized child env plus the spike artifact overrides (IN-2)."""
    env = _agent_env().sanitize_env()
    for name in SPIKE_TOOLCHAIN_FROM_PARENT:
        val = os.environ.get(name)
        if val:
            env[name] = val
    env["SPIKE_ARTIFACT_DIR"] = str(dest.resolve())
    env["RESULTS"] = str(dest.resolve())
    return env


def run_one(repo: Path, spike: Path, scratch: Path, *, timeout: float | None = None) -> int:
    name = spike.name
    makefile = spike / "Makefile"
    if not makefile.is_file():
        # 2026-09-05. This returned 0, so a spike whose Makefile was renamed,
        # dropped in a merge, or never written left `make ready` GREEN while
        # nothing ran. That is the same "gate that cannot fail" class this
        # script was written to repair.
        print(f"NO MAKEFILE: {spike}/ -- cannot gate this spike", file=sys.stderr)
        return 2
    g = gate_target(name, makefile)
    dest = scratch / name
    dest.mkdir(parents=True, exist_ok=True)
    env = spike_env(dest)
    cmd = [os.environ.get("MAKE", "make"), "-C", str(spike), g]
    # ffi/storage Makefiles write through $(RESULTS). Command-line override
    # does not require editing those trees. Do NOT override OUT: classfile
    # JvmMain loads generated classes from spike/out, which is gitignored.
    if name in ("ffi", "storage"):
        cmd.append(f"RESULTS={dest}")
    wall = DEFAULT_SPIKE_TIMEOUT if timeout is None else timeout
    if timeout is None:
        raw = os.environ.get("SPIKE_GATE_TIMEOUT")
        if raw:
            wall = float(raw)
    print(
        f"== {spike.relative_to(repo)}/ ({g}) artifacts->{dest} timeout={wall}s",
        flush=True,
    )
    import time as _time

    t0 = _time.monotonic()
    try:
        proc = _procgroup().run(cmd, timeout=wall, cwd=str(repo), env=env, capture_output=False)
    except Exception as exc:
        # TimeoutExpired and unexpected failures both fail the gate.
        elapsed = _time.monotonic() - t0
        print(
            f"SPIKE GATE FAILED: {spike.relative_to(repo)}/ ({g}) "
            f"elapsed={elapsed:.1f}s {exc!r}",
            file=sys.stderr,
        )
        return 124
    elapsed = _time.monotonic() - t0
    if proc.returncode != 0:
        print(
            f"SPIKE GATE FAILED: {spike.relative_to(repo)}/ ({g}) "
            f"exit={proc.returncode} elapsed={elapsed:.1f}s",
            file=sys.stderr,
        )
        return proc.returncode
    cmp_mod = _compare_mod()
    if name not in cmp_mod.TRACKED:
        print(f"{name}: no tracked artifacts to compare (elapsed={elapsed:.1f}s)")
        return 0
    errs = cmp_mod.compare_spike(repo, name, dest)
    if errs:
        for e in errs:
            print(e, file=sys.stderr)
        print(
            f"SPIKE ARTIFACT MISMATCH: {name} (elapsed={elapsed:.1f}s)",
            file=sys.stderr,
        )
        return 2
    print(
        f"{name}: gate passed; artifacts match under documented normalisation "
        f"(elapsed={elapsed:.1f}s)"
    )
    return 0


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser()
    p.add_argument("--repo", type=Path, default=Path("."))
    p.add_argument("--scratch", type=Path, default=Path(".gate-run"))
    p.add_argument("--only", default="")
    p.add_argument(
        "--timeout",
        type=float,
        default=None,
        help="wall-clock seconds per spike (default SPIKE_GATE_TIMEOUT or 1200)",
    )
    args = p.parse_args(argv)
    repo = args.repo.resolve()
    scratch = args.scratch if args.scratch.is_absolute() else repo / args.scratch
    # 2026-09-05 review finding 10. The scratch tree was never cleared, so a
    # spike that STOPS producing a tracked artifact fails once and then passes
    # forever against the stale copy left behind. Already live for ffi, whose
    # compared c-oracle.txt was older than the rest of its run.
    shutil.rmtree(scratch, ignore_errors=True)
    scratch.mkdir(parents=True, exist_ok=True)
    spikes = sorted(s for s in (repo / "spikes").iterdir() if s.is_dir())
    cmp_mod = _compare_mod()
    required = set(cmp_mod.TRACKED)

    if args.only:
        # An unknown name silently selected NOTHING and exited 0.
        known = {s.name for s in spikes}
        if args.only not in known:
            print(f"UNKNOWN SPIKE: {args.only!r} not in {sorted(known)}",
                  file=sys.stderr)
            return 2
        spikes = [s for s in spikes if s.name == args.only]
        required = {args.only} & required

    ran: set[str] = set()
    for spike in spikes:
        code = run_one(repo, spike, scratch, timeout=args.timeout)
        if code != 0:
            return code
        ran.add(spike.name)

    # THE ASSERTION THIS SCRIPT LACKED. Reporting "all gates passed" is only
    # honest if the spikes with tracked artifacts were among the ones that ran.
    missing = sorted(required - ran)
    if missing:
        print(f"SPIKES NOT RUN: {missing} -- refusing to report a pass",
              file=sys.stderr)
        return 2

    print(f"spikes: all gates passed ({len(ran)} ran: {', '.join(sorted(ran))})")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
