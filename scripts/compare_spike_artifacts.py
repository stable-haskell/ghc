#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Compare a fresh spike run against frozen tracked artifacts.

The gate must fail on a joint/assertion change and must not fail on a
documented variable field (stack HOST-ENV nested-java-frames / vm string,
ffi /nix/store/ hashes under the same lock, storage timings, ffi
unsupported-path pc/pid).

Tracked files are never written by this script.
"""
from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

NIX_STORE = re.compile(r"/nix/store/[0-9a-z]{32,}-")
NESTED_FRAMES = re.compile(r"nested-java-frames=\d+")
VM_TAIL = re.compile(r" vm=.*")
JDK_LINE = re.compile(r"^jdk:.*")
SIGSEGV_PC = re.compile(r"at pc=0x[0-9a-f]+, pid=\d+, tid=\d+")
HS_ERR = re.compile(r"hs_err_child_\d+")
TIMING = re.compile(
    r"(ns/op|med=|p25=|p75=|p95=|mean=|sd=|min=\s*[0-9]|max=\s*[0-9]"
    r"|jvm_invocation_wall_s|consumed_med_ns|discarded_med_ns|ratio=)"
)
RAW_TSV = re.compile(r"^\d+\t")
SELFTEST = re.compile(r"^SELFTEST\t([^\t]+)\t(PASS|FAIL)\b")
JOINT = re.compile(r"^(joint=|JOINT |# joint=)")


TRACKED: dict[str, list[str]] = {
    "classfile": ["out/jvm-outcomes.txt"],
    "deadlock": ["out/dead-outcomes.txt"],
    "reachability": ["out/hrp-outcomes.txt", "out/r7-mutation-report.txt"],
    "stack": ["results/stack-cases.txt"],
    "ffi": [
        "results/ffi-cases.txt",
        "results/c-oracle.txt",
        "results/toolchain.txt",
        "results/ffi-measurements.txt",
    ],
    "storage": [
        "results/guard-selftest.txt",
        "results/host-config.txt",
        "results/storage-measurements.txt",
        "results/harness-fault.txt",
        "results/footprint.txt",
        "results/scaling-probe.txt",
        "results/dce-control.txt",
        "results/cold.txt",
        "results/raw-warmed.tsv",
        "results/secondary-probes.txt",
        "results/interpreter-crosscheck.txt",
        "results/warmed-jvm1.txt",
        "results/warmed-jvm2.txt",
        "results/warmed-jvm3.txt",
        "results/warmed-jvm4.txt",
        "results/warmed-jvm5.txt",
    ],
}


def nix_norm(text: str) -> str:
    return NIX_STORE.sub("/nix/store/<nar>-", text)


def stack_stable(text: str) -> str:
    out = []
    for line in text.splitlines():
        if line.startswith("HOST-ENV measured"):
            line = NESTED_FRAMES.sub("nested-java-frames=N", line)
        elif line.startswith("HOST-ENV declared-flags"):
            line = VM_TAIL.sub(" vm=VM", line)
        elif JDK_LINE.match(line):
            line = "jdk:"
        out.append(line)
    return "\n".join(out) + "\n"


def unsupported_stable(text: str) -> str:
    keep = []
    for line in text.splitlines():
        if line.startswith("--- mode=") or line.startswith("UAF ") or line.startswith("exit="):
            keep.append(line)
            continue
        if line.startswith("#") or "SIGSEGV" in line or "hs_err" in line or "hsdis" in line:
            continue
        if SIGSEGV_PC.search(line) or HS_ERR.search(line):
            continue
    return "\n".join(keep) + "\n"


def storage_stable(text: str, name: str) -> str:
    if name.endswith(".tsv"):
        cfgs = []
        n = 0
        for line in text.splitlines():
            if not line.strip():
                continue
            n += 1
            parts = line.split("\t")
            if len(parts) >= 3:
                cfgs.append(parts[2] if parts[0].isdigit() else parts[0])
        names = ",".join(sorted(set(cfgs)))
        return f"tsv_rows={n} cfgs={names}\n"
    # Timings are not byte-stable. Keep only joint, SELFTEST names, fault
    # flags, and wall-exceeded yes/no.
    out = []
    for line in text.splitlines():
        if SELFTEST.match(line):
            m = SELFTEST.match(line)
            out.append(f"SELFTEST\t{m.group(1)}\t{m.group(2)}")
            continue
        if line.startswith("joint=") or line.startswith("# joint="):
            out.append(line)
            continue
        if line.startswith("HARNESS-FAULT") or line.startswith("fault_exit="):
            out.append(line)
            continue
        if line.startswith("WALL-BUDGET-EXCEEDED"):
            kind = "yes" if "yes" in line.split("=", 1)[-1] else "no"
            out.append(f"WALL-BUDGET-EXCEEDED={kind}")
            continue
    return "\n".join(out) + "\n"


def stable(spike: str, rel: str, text: str) -> str:
    name = Path(rel).name
    if spike == "stack":
        return stack_stable(text)
    if spike == "ffi":
        if name == "unsupported-paths.txt":
            return unsupported_stable(text)
        if name == "ffi-measurements.txt":
            # Ungraded timings, pids, SIGSEGV pcs. Compare keys, not values.
            keep = []
            for line in text.splitlines():
                if "=" in line and not line.lstrip().startswith("#"):
                    keep.append(line.split("=", 1)[0].rstrip())
                elif line.startswith("#"):
                    keep.append(nix_norm(line))
            return "\n".join(keep) + "\n"
        text = nix_norm(text)
        if name == "ffi-cases.txt":
            # FFI-006 start-order control: samples=zero vs nonzero across runs.
            text = re.sub(r"samples=(zero|nonzero)", "samples=S", text)
            text = re.sub(r"child-died-exit-\d+", "child-died-exit-N", text)
        return text if text.endswith("\n") else text + "\n"
    if spike == "storage":
        return storage_stable(text, name)
    return text if text.endswith("\n") else text + "\n"


def compare_file(spike: str, rel: str, frozen: str, fresh: str) -> list[str]:
    a = stable(spike, rel, frozen)
    b = stable(spike, rel, fresh)
    if a == b:
        return []
    return [f"{spike}/{rel}: semantic mismatch"]


def compare_spike(repo: Path, spike: str, fresh_dir: Path) -> list[str]:
    errors: list[str] = []
    for rel in TRACKED[spike]:
        frozen_path = repo / "spikes" / spike / rel
        fresh_path = fresh_dir / Path(rel).name
        if not frozen_path.is_file():
            errors.append(f"{spike}/{rel}: frozen tracked file missing")
            continue
        if not fresh_path.is_file():
            errors.append(f"{spike}/{rel}: fresh artifact missing at {fresh_path}")
            continue
        errors.extend(
            compare_file(spike, rel, frozen_path.read_text(), fresh_path.read_text())
        )
    return errors


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser()
    p.add_argument("--repo", type=Path, default=Path("."))
    p.add_argument("--spike", required=True, choices=sorted(TRACKED))
    p.add_argument("--fresh", type=Path, required=True)
    args = p.parse_args(argv)
    errs = compare_spike(args.repo.resolve(), args.spike, args.fresh.resolve())
    if errs:
        for e in errs:
            print(e, file=sys.stderr)
        return 1
    print(f"{args.spike}: artifacts match under documented normalisation")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
