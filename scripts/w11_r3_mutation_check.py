#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W1.1-r3-gate: scratch-export production mutants M1..M10; assert RED (HR-3).

Applies scripts/w11_r3_mutations/<name>.patch into BUILD_ROOT/mutants/w11-r3/<name>,
builds with host javac, and runs:
  - M1..M8: HarnessSeamDriver --gate  (expect RED except M5 residual HR-4)
  - M9..M10: Rc4RealThreadLitmus correct 400  (M9 RED; M10 residual ARM64)

Production sources are never modified. Not reachable from `check`.
"""
from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

# name -> (driver, expect, residual_reason or None)
# driver: "gate" | "rc4-correct"
MUTANTS: dict[str, tuple[str, str, str | None]] = {
    "M1-drain-noop": ("gate", "RED", None),
    "M2-wake-keeps-link": ("gate", "RED", None),
    "M3-double-enqueue": ("gate", "RED", None),
    "M4-stale-accepted": ("gate", "RED", None),
    # HR-4: reader LIFO not asserted; FIFO mutant stays green (out of gate scope).
    "M5-readers-fifo": ("gate", "GREEN", "HR-4 reader LIFO not asserted on this tip"),
    "M6-put-taker-full": ("gate", "RED", None),
    "M7-taker-before-readers": ("gate", "RED", None),
    "M8-shutdown-strands": ("gate", "RED", None),
    "M9-publish-swapped": ("rc4-correct", "RED", None),
    # HR-2 residual: release→plain not detected by matched INDIRECTION+null observer on ARM64.
    "M10-publish-plain": (
        "rc4-correct",
        "RESIDUAL",
        "release→plain: matched observer measured 0/400 on ARM64; declared residual (HR-2)",
    ),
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
        [javac, "--release", "25", "-Xlint:all", "-Werror", "-d", str(out_rts), *map(str, srcs)],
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


def run_driver(driver: str, out_rts: Path, out_test: Path) -> tuple[int, str]:
    java = java_tool("java")
    cp = f"{out_rts}:{out_test}"
    if driver == "gate":
        cmd = [java, "-cp", cp, "ghcjvm.rts.HarnessSeamDriver", "--gate"]
    elif driver == "rc4-correct":
        cmd = [java, "-cp", cp, "ghcjvm.rts.Rc4RealThreadLitmus", "correct", "400"]
    else:
        raise SystemExit(f"unknown driver {driver}")
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=300)
    out = (proc.stdout or "") + (proc.stderr or "")
    return proc.returncode, out


def classify(rc: int, expect: str) -> str:
    if expect == "RED":
        return "RED-ok" if rc != 0 else "UNEXPECTED-GREEN"
    if expect == "GREEN":
        return "GREEN-ok" if rc == 0 else "UNEXPECTED-RED"
    if expect == "RESIDUAL":
        # Residual: record observed colour; do not fail the script.
        return "RESIDUAL-GREEN" if rc == 0 else "RESIDUAL-RED"
    raise SystemExit(f"unknown expect {expect}")


def run_one(name: str, evidence: Path | None) -> str:
    driver, expect, residual = MUTANTS[name]
    patch = ROOT / "scripts/w11_r3_mutations" / f"{name}.patch"
    if not patch.is_file():
        raise SystemExit(f"missing patch {patch}")
    br = build_root()
    mut_root = br / "mutants" / "w11-r3" / name
    copy_tree(ROOT / "jvm", mut_root / "jvm")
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
    rc, out = run_driver(driver, out_rts, out_test)
    status = classify(rc, expect)
    line = f"### mutation {name} driver={driver} expect={expect} rc={rc} {status}"
    if residual:
        line += f" residual={residual}"
    print(line)
    if evidence is not None:
        evidence.mkdir(parents=True, exist_ok=True)
        (evidence / f"{name}.log").write_text(out)
        (evidence / f"{name}.rc").write_text(f"{rc}\n")
        (evidence / f"{name}.status").write_text(status + ("\n" + residual if residual else "\n"))
    if status.startswith("UNEXPECTED"):
        sys.stderr.write(out[-4000:])
        raise SystemExit(f"mutation {name}: {status}")
    return status


def write_table(evidence: Path, rows: list[tuple[str, str, str, str]]) -> None:
    lines = [
        "<!-- SPDX-License-Identifier: Apache-2.0 -->",
        "# W1.1-r3-gate production-mutant runs (HR-3)",
        "",
        "Replay: `make w1.1-r3-mutation-check EVIDENCE=oracle/0000/evidence/2026-09-23-w1.1-r3-gate-mutations`",
        "",
        "Green baseline (invariants hold on production tip): `make check-rts-conc` / `w1.1-r3-evidence`.",
        "",
        "| Mutant | Driver | Expect | Status |",
        "|---|---|---|---|",
    ]
    for name, driver, expect, status in rows:
        lines.append(f"| {name} | {driver} | {expect} | {status} |")
    lines.append("")
    lines.append("Residuals: M5 (HR-4), M10 (HR-2 release→plain on ARM64).")
    lines.append("")
    (evidence / "TABLE.md").write_text("\n".join(lines) + "\n")


def main(argv: list[str]) -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--evidence", type=Path, default=None)
    ap.add_argument("--only", type=str, default=None)
    args = ap.parse_args(argv[1:])
    evidence = args.evidence
    if evidence is not None and not evidence.is_absolute():
        evidence = ROOT / evidence
    names = [args.only] if args.only else list(MUTANTS)
    rows: list[tuple[str, str, str, str]] = []
    for name in names:
        if name not in MUTANTS:
            raise SystemExit(f"unknown mutant {name}; known={sorted(MUTANTS)}")
        driver, expect, _ = MUTANTS[name]
        status = run_one(name, evidence)
        rows.append((name, driver, expect, status))
    if evidence is not None and args.only is None:
        write_table(evidence, rows)
    red_ok = sum(1 for _, _, e, s in rows if e == "RED" and s == "RED-ok")
    print(f"w1.1-r3-mutation-check: {red_ok} required RED mutants RED-ok; {len(rows)} total")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
