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
# Environment declaration keys. These are FACTS ABOUT THE RUN, not timings, and
# they are compared byte-exact: a different JDK, collector or heap size is a
# different experiment.
HOSTKEY = re.compile(
    r"^\s*(java_home|java_version|java_vendor|vm_name|vm_version|vm_info|"
    r"gc|collector|os_name|os_version|os_arch|processors|max_memory_bytes|"
    r"initial_heap_bytes|compressed_oops|jvm_flags?)\s*=")

# Frozen pins recorded in the measurement artifact. These are CONTRACT VALUES,
# not measurements: they must match byte-exact or the run used different inputs.
PINKEY = re.compile(
    r"^\s*(contract_path|contract_sha256|storage_iterations|"
    r"storage_microbench_seed|storage_wall_seconds_max)\s*=")

# A measurement row: "<config>  N=<n>  min= .. med= .. max= ..". The config
# name and N are stable; the values are not. `med` is kept only as a
# NON-DEGENERACY flag so that zeroing or blanking every measurement is caught
# without comparing an unstable number.
MEASROW = re.compile(r"^(\S+)\s+N=(\d+)\s+.*\bmed=\s*([0-9.]+)")

SELFTEST = re.compile(r"^SELFTEST\t([^\t]+)\t(PASS|FAIL)\b")
JOINT = re.compile(r"^(joint=|JOINT |# joint=)")

# Note [B3 Python Tooling Perf]
# Single-pass O(N) normalisation: per-line regexes are module-level
# precompiled constants (including the child-died-exit canonicaliser,
# previously recompiled on every ``stable`` call), each input line is
# matched at most once per pattern, and outputs are built with one
# list-plus-join per artifact. Normalised bytes are unchanged.
# See Note [B3 Python Tooling Perf].
_CHILD_DIED_RE = re.compile(r"child-died-exit-\d+")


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
        # Compared as of 2026-09-06: uaf-demo is now a `check`
        # prerequisite, so the gate regenerates this and
        # unsupported_stable() stops being dead code.
        "results/unsupported-paths.txt",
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


# STACK-002's unboundedAccel control reports HOW the unbounded accelerator ran
# away, and that detail is environment-dependent: on a larger stack or a
# different JIT tier it reports a depth, on a smaller one a host
# StackOverflowError. BOTH are the control firing for the right reason -- the
# accelerator grew without bound -- and the verdict is identical. Only this
# specific detail is canonicalised; the OBSERVED-FAILING marker and the control
# NAME are compared, so a control that stops firing, or fires on a different
# assertion, is still caught.
ACCEL_RUNAWAY = re.compile(
    r"the accelerator gives depth \d+ at n=\d+ and "
    r"(?:a host java\.lang\.StackOverflowError|\d+) at n=\d+")


def stack_stable(text: str) -> str:
    out = []
    for line in text.splitlines():
        if "unboundedAccel" in line and "OBSERVED-FAILING" in line:
            line = ACCEL_RUNAWAY.sub(
                "the accelerator grows without bound (detail environment-dependent)",
                line)
        if line.startswith("HOST-ENV measured"):
            line = NESTED_FRAMES.sub("nested-java-frames=N", line)
        elif line.startswith("HOST-ENV declared-flags"):
            line = VM_TAIL.sub(" vm=VM", line)
        elif JDK_LINE.match(line):
            line = "jdk:"
        out.append(line)
    return "\n".join(out) + "\n"


# Reading freed memory yields whatever happened to be there, so the VALUE is
# meaningless while the FACT that the read returned is the observation. Only the
# hex payload is canonicalised; the key, and whether the line is present at all,
# still compare.
READ_AFTER_FREE = re.compile(r"(read-after-free=)0x[0-9a-fA-F]+")


def unsupported_stable(text: str) -> str:
    keep = []
    for line in text.splitlines():
        line = READ_AFTER_FREE.sub(r"\g<1>0xFREED", line)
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
    # Timings are not byte-stable. Keep joint, SELFTEST names, fault flags and
    # wall-exceeded yes/no -- AND the STRUCTURE of the measurements plus the
    # host declaration, which are not timings and must not vanish.
    #
    # 2026-09-05 review: keeping only the first group made this comparison
    # VACUOUS for 8 of 16 tracked storage files. Demonstrated mutations that
    # PASSED: deleting all 900 RAW rows from warmed-jvm1.txt; zeroing every
    # number in storage-measurements.txt; rewriting host-config.txt to java 11
    # + SerialGC + max_memory_bytes=1. The spike's whole claim is
    # "measurements recorded together with the conditions that produced them",
    # and the conditions were exactly what went uncompared.
    out = []
    raw_rows = 0
    footprint_rows = 0
    dce_control = name == "dce-control.txt"
    for line in text.splitlines():
        # Host/config declarations are NOT timings. Compare them byte-exact.
        # A run under a different JDK, collector or heap is a different
        # experiment and must not silently match.
        if HOSTKEY.match(line) or PINKEY.match(line):
            out.append(line.rstrip())
            continue
        mr = MEASROW.match(line)
        if mr and dce_control:
            # The DCE control's SUBJECT is whether an unconsumed loop survives.
            # Its median is legitimately bimodal -- measured 8 of 10 JVMs
            # eliminating and 2 surviving at identical flags on one host -- so a
            # non-degeneracy flag here would red-gate on the spike's own
            # finding. Keep identity and N; drop the flag, and say why.
            out.append(f"MEAS\t{mr.group(1)}\tN={mr.group(2)}\tdce-bimodal")
            continue
        if mr:
            try:
                degenerate = float(mr.group(3)) <= 0.0
            except ValueError:
                degenerate = True
            out.append(f"MEAS\t{mr.group(1)}\tN={mr.group(2)}\t"
                       f"nondegenerate={not degenerate}")
            continue
        # Count measurement rows so deleting them is visible, without
        # comparing the unstable values they carry.
        if line.startswith("RAW\t") or line.startswith("RAW "):
            raw_rows += 1
            continue
        if line.startswith("FOOTPRINT"):
            footprint_rows += 1
            continue
        m_self = SELFTEST.match(line)
        if m_self:
            out.append(f"SELFTEST\t{m_self.group(1)}\t{m_self.group(2)}")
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
    if raw_rows:
        out.append(f"raw_rows={raw_rows}")
    if footprint_rows:
        out.append(f"footprint_rows={footprint_rows}")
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
            # e16190ae made samples= path-deterministic (nonzero on the
            # primary and release observations; zero on
            # bCompletesBeforeAEntersCall). Measured 2026-09-06: primary
            # N=30 all nonzero, release N=30 all nonzero, full-suite
            # b_first N=15 all zero. N runs bound a flip at about 3/N
            # and never establish zero; these runs showed no flips, so
            # the field is graded rather than erased. child-died-exit
            # still varies by pid.
            text = _CHILD_DIED_RE.sub("child-died-exit-N", text)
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
