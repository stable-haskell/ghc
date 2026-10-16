# SPDX-License-Identifier: Apache-2.0
"""Durable 30-slice JVM sweep runner for vecminmax-exact (fp-regress).

Runs the per-shape consumer ghcjvm.compiler.VecMinMaxExactSliceHaskellCheck
over every slice JSTG document and verifies each slice's stdout contract:
local selectors 0..N-1 echoing "n observed" plus the default-arm probe
line "N -1", where N is the slice's slCaseCount. Aggregates the 30 slices
to the full 8064-row verdict (8064 vector rows + 30 default probes).

Heavy-window use (serial, bounded, offline):
  python3 tests/primops/fixtures/vecminmax-exact/run_vecminmaxexact_slices.py \
    --jstg-dir <dir-with-SlNN-jstg> [--shapes 0-29] [--timeout 600]

Dry run (runnable NOW, no JVM/JSTG/GHC): --print-only prints the exact
java commands that would run, deriving per-slice widths from the
committed oracle SHAPES table. Exit 0 on full pass; any slice mismatch,
refusal, timeout, or row-count drift fails LOUD with the exact bytes.

Budgets: one java process per slice, serial, `timeout 600` each,
-Xmx1g -Xverify:all, pinned Temurin java. No network, no heap raise,
per-slice stdout captured to --out-dir for evidence (default: a fresh
mkdtemp, never the source tree).
"""

from __future__ import annotations

import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO_ROOT = HERE.parents[3]
ORACLE_JAVA = (
    REPO_ROOT / "jvm/compiler/test/ghcjvm/compiler/VecMinMaxExactCheck.java"
)

SHAPE_RE = re.compile(
    r'new Shape\("([^"]+)",\s*Elem\.(\w+),\s*(\d+),\s*(\d+),\s*(\d+)\)'
)
ROW_RE = re.compile(r"^(\d+) (-?\d+)$")

DEFAULT_JAVA = shutil.which("java") or "java"
DEFAULT_CP = ":".join(
    [
        ".build/jvm/rts",
        ".build/jvm/compiler",
        ".build/jvm/rts-test",
        ".build/jvm/compiler-test",
    ]
)
CONSUMER = "ghcjvm.compiler.VecMinMaxExactSliceHaskellCheck"


def oracle_widths(oracle: Path = ORACLE_JAVA) -> list[tuple[str, int]]:
    """Return [(suffix, slice_width)] for the 30 oracle shapes in order."""
    shapes = SHAPE_RE.findall(oracle.read_text(encoding="utf-8"))
    if len(shapes) != 30:
        raise AssertionError(
            f"oracle {oracle}: want 30 SHAPES rows, found {len(shapes)}"
        )
    out = []
    for suffix, _elem, _bits, lanes, cases in shapes:
        out.append((suffix, 2 * int(cases) * int(lanes) * 2))
    return out


def parse_shapes(spec: str) -> list[int]:
    """Parse '0-29', '5', or '0,5,7' into a sorted shape list."""
    picked: set[int] = set()
    for part in spec.split(","):
        part = part.strip()
        if not part:
            continue
        if "-" in part:
            lo, hi = part.split("-", 1)
            picked.update(range(int(lo), int(hi) + 1))
        else:
            picked.add(int(part))
    bad = [s for s in picked if s < 0 or s > 29]
    if bad:
        raise AssertionError(f"shape(s) out of range 0-29: {sorted(bad)}")
    return sorted(picked)


def slice_doc_name(shape: int, level: str) -> str:
    return f"VecMinMaxExactSl{shape:02d}-{level}.jstg.json"


def build_command(
    java: str, cp: str, shape: int, doc: Path, xmx: str = "1g"
) -> list[str]:
    return [
        java,
        f"-Xmx{xmx}",
        "-Xverify:all",
        "-cp",
        cp,
        CONSUMER,
        "--jstg",
        str(shape),
        str(doc),
    ]


def verify_stdout(text: str, width: int, shape: int) -> int:
    """Verify selector sequence 0..width with probe 'width -1'.

    Returns the vector-row count (width) on success; raises AssertionError
    with exact observed bytes on any drift.
    """
    lines = text.splitlines()
    if len(lines) != width + 1:
        raise AssertionError(
            f"shape={shape}: want {width + 1} stdout lines"
            f" (0..{width} incl. probe), got {len(lines)}"
        )
    for n, line in enumerate(lines):
        m = ROW_RE.match(line)
        if not m or int(m.group(1)) != n:
            raise AssertionError(
                f"shape={shape}: line {n} malformed: {line!r}"
            )
        if n == width and line != f"{width} -1":
            raise AssertionError(
                f"shape={shape}: default probe want '{width} -1',"
                f" got {line!r}"
            )
    return width


def run_slice(
    java: str,
    cp: str,
    shape: int,
    doc: Path,
    width: int,
    timeout: int,
    out_dir: Path,
    xmx: str,
) -> tuple[bool, str]:
    cmd = build_command(java, cp, shape, doc, xmx)
    try:
        proc = subprocess.run(
            ["timeout", str(timeout), *cmd],
            capture_output=True,
            text=True,
            timeout=timeout + 30,
            cwd=str(REPO_ROOT),
        )
    except subprocess.TimeoutExpired:
        return False, f"shape={shape}: runner timeout after {timeout}s"
    (out_dir / f"slice{shape:02d}.out").write_text(
        proc.stdout, encoding="utf-8"
    )
    (out_dir / f"slice{shape:02d}.err").write_text(
        proc.stderr, encoding="utf-8"
    )
    if proc.returncode != 0:
        tail = (proc.stderr.strip() or proc.stdout.strip()).splitlines()
        tail = tail[-5:] if tail else ["<empty stderr>"]
        return False, (
            f"shape={shape}: rc={proc.returncode}: " + " | ".join(tail)
        )
    try:
        verify_stdout(proc.stdout, width, shape)
    except AssertionError as bad:
        return False, str(bad)
    return True, f"shape={shape}: {width}/{width} rows + probe OK"


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(
        description="Sweep the 30 vecminmax-exact slice JSTGs via the JVM."
    )
    ap.add_argument("--jstg-dir", default=None,
                    help="dir holding VecMinMaxExactSlNN-<level>.jstg.json")
    ap.add_argument("--level", default="O1",
                    help="JSTG doc level tag (default O1)")
    ap.add_argument("--shapes", default="0-29",
                    help="shapes to run, e.g. 0-29, 5, 0,5,7")
    ap.add_argument("--java", default=DEFAULT_JAVA)
    ap.add_argument("--cp", default=DEFAULT_CP)
    ap.add_argument("--xmx", default="1g")
    ap.add_argument("--timeout", type=int, default=600)
    ap.add_argument("--out-dir", default=None)
    ap.add_argument("--print-only", action="store_true",
                    help="print exact java commands; run nothing")
    args = ap.parse_args(argv)

    widths = oracle_widths()
    shapes = parse_shapes(args.shapes)
    total_want = sum(widths[s][1] for s in shapes)

    if args.print_only:
        jstg_dir = args.jstg_dir or "<JSTG_DIR>"
        for s in shapes:
            doc = f"{jstg_dir}/{slice_doc_name(s, args.level)}"
            cmd = build_command(args.java, args.cp, s, Path(doc), args.xmx)
            print(f"# shape {s} ({widths[s][0]}, {widths[s][1]} rows)")
            print("timeout " + str(args.timeout) + " " + " ".join(cmd))
        print(f"# total vector rows in selection: {total_want}")
        return 0

    if not args.jstg_dir:
        print("need --jstg-dir (or --print-only)", file=sys.stderr)
        return 2
    jstg_dir = Path(args.jstg_dir)
    out_dir = (
        Path(args.out_dir)
        if args.out_dir
        else Path(tempfile.mkdtemp(prefix="vecminmaxexact-sweep-"))
    )
    out_dir.mkdir(parents=True, exist_ok=True)

    failures: list[str] = []
    vector_rows = 0
    for s in shapes:
        doc = jstg_dir / slice_doc_name(s, args.level)
        if not doc.is_file():
            failures.append(f"shape={s}: missing doc {doc}")
            continue
        ok, msg = run_slice(
            args.java, args.cp, s, doc, widths[s][1],
            args.timeout, out_dir, args.xmx,
        )
        print(msg, flush=True)
        if ok:
            vector_rows += widths[s][1]
        else:
            failures.append(msg)
    print(f"vector rows verified: {vector_rows}/{total_want}")
    print(f"evidence dir: {out_dir}")
    if failures:
        print(f"SWEEP FAILED: {len(failures)}/{len(shapes)} slices", flush=True)
        for f in failures:
            print("FAIL " + f, flush=True)
        return 1
    print(f"SWEEP PASS: {len(shapes)} slices, {vector_rows} rows + "
          f"{len(shapes)} probes")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
