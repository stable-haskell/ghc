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
import subprocess
import sys
from pathlib import Path


def _compare_mod():
    spec = importlib.util.spec_from_file_location(
        "compare_spike_artifacts",
        Path(__file__).resolve().parent / "compare_spike_artifacts.py",
    )
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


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
    if not any(line.startswith(f"{want}:") for line in text.splitlines()):
        raise SystemExit(
            f"MISSING GATE TARGET: {makefile.parent}/ declares no {want!r} "
            f"target, which GATE_TARGET names for this spike")
    return want


def run_one(repo: Path, spike: Path, scratch: Path) -> int:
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
    env = os.environ.copy()
    env["SPIKE_ARTIFACT_DIR"] = str(dest.resolve())
    cmd = [os.environ.get("MAKE", "make"), "-C", str(spike), g]
    # ffi/storage Makefiles write through $(RESULTS). Command-line override
    # does not require editing those trees. Do NOT override OUT: classfile
    # JvmMain loads generated classes from spike/out, which is gitignored.
    if name in ("ffi", "storage"):
        cmd.append(f"RESULTS={dest}")
    print(f"== {spike.relative_to(repo)}/ ({g}) artifacts->{dest}", flush=True)
    proc = subprocess.run(cmd, cwd=str(repo), env=env)
    if proc.returncode != 0:
        print(
            f"SPIKE GATE FAILED: {spike.relative_to(repo)}/ ({g}) exit={proc.returncode}",
            file=sys.stderr,
        )
        return proc.returncode
    cmp_mod = _compare_mod()
    if name not in cmp_mod.TRACKED:
        print(f"{name}: no tracked artifacts to compare")
        return 0
    errs = cmp_mod.compare_spike(repo, name, dest)
    if errs:
        for e in errs:
            print(e, file=sys.stderr)
        print(f"SPIKE ARTIFACT MISMATCH: {name}", file=sys.stderr)
        return 2
    print(f"{name}: gate passed; artifacts match under documented normalisation")
    return 0


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser()
    p.add_argument("--repo", type=Path, default=Path("."))
    p.add_argument("--scratch", type=Path, default=Path(".gate-run"))
    p.add_argument("--only", default="")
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
        code = run_one(repo, spike, scratch)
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
