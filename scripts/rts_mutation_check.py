#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Apply scripted RTS source mutations in scratch exports and assert RED.

Each mutant under scripts/rts_mutations/<name>.patch is applied into
BUILD_ROOT/mutants/<name>, built with host javac, and run against its
check class from CHECKS (default ghcjvm.rts.OwnershipCheck; the h2a-*
mutants run against ghcjvm.rts.H2aCStringCheck, the xs-* mutants
against ghcjvm.rts.XsFillCheck). The named FAIL substring must appear
and the process must exit non-zero. Production sources are never
modified.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

# name -> substring that must appear in FAIL output
MUTANTS: dict[str, str] = {
    "delete-take-recheck": "D1: deterministic re-check CONTINUE",
    "ready-enqueue-blocked": "mut-foreign-ready: production not on runq",
    "delete-stale-token": "O2R-2: stale A refused",
    "delete-owner-drain": "mut-M1: step drain applies wake",
    "d1-bind-read-then-write": "O2T-D1: every race one bind + one loud fault",
    "d2-drop-unbound-ready-refuse": "O2T-D2: unbound ready not enqueued",
    # OU-5: must go RED via named OT-1 P1 check, not OU-2 IllegalStateException.
    "ou-ot1-unbound-throwto-sync": "OT-1 P1: unbound throwTo blocked ack",
    # MF17-1: MVar order / hand-off — OwnershipCheck only (corpus cannot observe).
    "takers-LIFO": "taker-fifo: older got A (FIFO)",
    "readers-FIFO": "reader-order: newer posted before older (LIFO; red on FIFO)",
    "value-hand-off": "hand-off: taker saw H",
    # H2a: static-literal Addr ops — H2aCStringCheck (RTS behaviour + CString link).
    "h2a-read-off-by-one": "h2a-plus-read-offset",
    "h2a-no-terminator": "h2a-differential-unpack-hello",
    "h2a-plus-ignores-delta-static": "h2a-plus-one-differs",
    "h2a-eq-token-only": "h2a-eq-distinct-owners-differ",
    "h2a-read-past-end-allowed": "h2a-read-past-end-refused",
    # XC-6: linker fill pass — XsFillCheck (cycle publish + own-CAF identity).
    "xs-skip-publish": "xs-fill: every cycle holder is published (XR-6)",
    "xs-wrong-member-publish": "xs-fill: each holder resolves to its own member (q11)",
    "xs-owncaf-second-cell": "xs-fill: own-CAF slot holds the registry resident (XR-7)",
    # XF-2: CAS through holders — XsFillCheck read-back (raw CAS reports
    # success without swapping; the cell keeps the holder).
    "xs-cas-mutvar-raw": "xs-cas: MutVar CAS through a published holder swaps the cell (M-A)",
    "xs-cas-hsarray-raw": "xs-cas: HsArray CAS through a published holder swaps the slot (M-B)",
}

# name -> check main class. Mutants absent here run under OwnershipCheck.
CHECKS: dict[str, str] = {
    "h2a-read-off-by-one": "ghcjvm.rts.H2aCStringCheck",
    "h2a-no-terminator": "ghcjvm.rts.H2aCStringCheck",
    "h2a-plus-ignores-delta-static": "ghcjvm.rts.H2aCStringCheck",
    "h2a-eq-token-only": "ghcjvm.rts.H2aCStringCheck",
    "h2a-read-past-end-allowed": "ghcjvm.rts.H2aCStringCheck",
    "xs-skip-publish": "ghcjvm.rts.XsFillCheck",
    "xs-wrong-member-publish": "ghcjvm.rts.XsFillCheck",
    "xs-owncaf-second-cell": "ghcjvm.rts.XsFillCheck",
    "xs-cas-mutvar-raw": "ghcjvm.rts.XsFillCheck",
    "xs-cas-hsarray-raw": "ghcjvm.rts.XsFillCheck",
}


def build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        p = Path(raw)
        if not p.is_absolute():
            p = ROOT / p
        return p.resolve()
    return (ROOT / ".build").resolve()


def java_tool(name: str) -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / name)
    return name


def copy_tree(src: Path, dst: Path) -> None:
    if dst.exists():
        shutil.rmtree(dst)
    shutil.copytree(src, dst)


def compile_tree(mut_root: Path, out_rts: Path, out_test: Path) -> None:
    javac = java_tool("javac")
    srcs = sorted((mut_root / "jvm/rts/src").rglob("*.java"))
    tests = sorted((mut_root / "jvm/rts/test").rglob("*.java"))
    if not srcs or not tests:
        raise SystemExit(f"missing sources under {mut_root}")
    if out_rts.exists():
        shutil.rmtree(out_rts)
    if out_test.exists():
        shutil.rmtree(out_test)
    out_rts.mkdir(parents=True, exist_ok=True)
    out_test.mkdir(parents=True, exist_ok=True)
    subprocess.run(
        [
            javac,
            "--release",
            "25",
            "-Xlint:all",
            "-Werror",
            "-d",
            str(out_rts),
            *map(str, srcs),
        ],
        check=True,
        cwd=mut_root,
    )
    subprocess.run(
        [
            javac,
            "--release",
            "25",
            "-Xlint:all",
            "-Werror",
            "-cp",
            str(out_rts),
            "-d",
            str(out_test),
            *map(str, tests),
        ],
        check=True,
        cwd=mut_root,
    )


def run_one(name: str, expect_fail: str, evidence: Path | None) -> None:
    patch = ROOT / "scripts/rts_mutations" / f"{name}.patch"
    if not patch.is_file():
        raise SystemExit(f"missing patch {patch}")
    br = build_root()
    mut_root = br / "mutants" / name
    copy_tree(ROOT / "jvm", mut_root / "jvm")
    # Keep only rts sources/tests in the scratch export.
    for extra in list((mut_root / "jvm").iterdir()):
        if extra.name not in ("rts",):
            shutil.rmtree(extra)
    r = subprocess.run(
        ["patch", "-p1", "--forward", "--batch", "-i", str(patch)],
        cwd=mut_root,
        capture_output=True,
        text=True,
    )
    if r.returncode != 0:
        sys.stderr.write(r.stdout + r.stderr)
        raise SystemExit(f"patch failed for {name}")
    out_rts = mut_root / "out-rts"
    out_test = mut_root / "out-test"
    compile_tree(mut_root, out_rts, out_test)
    java = java_tool("java")
    check = CHECKS.get(name, "ghcjvm.rts.OwnershipCheck")
    proc = subprocess.run(
        [java, "-cp", f"{out_rts}:{out_test}", check],
        capture_output=True,
        text=True,
    )
    out = (proc.stdout or "") + (proc.stderr or "")
    if evidence is not None:
        evidence.mkdir(parents=True, exist_ok=True)
        (evidence / f"{name}.log").write_text(out)
        (evidence / f"{name}.rc").write_text(str(proc.returncode) + "\n")
    ok_red = proc.returncode != 0 and f"FAIL {expect_fail}" in out
    status = "RED-ok" if ok_red else "UNEXPECTED"
    print(f"### mutation {name} -> rc={proc.returncode} {status}")
    if not ok_red:
        sys.stderr.write(out)
        raise SystemExit(
            f"mutation {name}: expected non-zero rc and 'FAIL {expect_fail}'"
        )


def main(argv: list[str]) -> int:
    evidence: Path | None = None
    names = list(MUTANTS)
    args = argv[1:]
    while args:
        if args[0] == "--evidence" and len(args) >= 2:
            evidence = Path(args[1])
            if not evidence.is_absolute():
                evidence = ROOT / evidence
            args = args[2:]
        elif args[0] == "--only" and len(args) >= 2:
            names = [args[1]]
            args = args[2:]
        else:
            raise SystemExit(f"usage: rts_mutation_check.py [--evidence DIR] [--only NAME]")
    for name in names:
        if name not in MUTANTS:
            raise SystemExit(f"unknown mutant {name}; known={sorted(MUTANTS)}")
        run_one(name, MUTANTS[name], evidence)
    print(f"rts-mutation-check: {len(names)} mutants RED")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
