# SPDX-License-Identifier: Apache-2.0
"""Durable 30-slice partition regression for vecminmax-exact (fp-regress).

Runnable NOW: pure stdlib Python, no GHC/java/nix/network. Proves the 30
per-shape slices (VecMinMaxExactSl00..Sl29) partition the full 8064-row
minmax-exact corpus with no gap and no overlap, cross-checked three ways:

1. Oracle table: SHAPES in jvm/compiler/test/ghcjvm/compiler/
   VecMinMaxExactCheck.java (suffix/lanes/cases per shape, read-only).
2. Full entry: worker case comments + caseCount in
   VecMinMaxSelected.hs (committed, read-only).
3. Slice sources: header claims + slCaseCount + worker local/global
   comments + module/slEntry presence in each VecMinMaxExactSlNN.hs.

What is proven: 30 slices present with contiguous indices; each slice
shape/lanes/cases match the oracle row for that index; slCaseCount equals
the oracle row width (2*cases*lanes*2) and the claimed global interval
length; the 30 global intervals tile [0,8064) contiguously (per-row
coverage proved with an 8064-cell bitmap: every row covered exactly
once); each slice's two worker globals match the full entry's
corresponding worker globals exactly; local min/max halves tile
[0,slCaseCount); the default-arm probe sits at local == slCaseCount.

The two narrow probes (VecMinMaxExactProbe.hs, VecMinMaxExactProbeDW.hs)
are inventoried but explicitly EXCLUDED from the partition sum: they are
partial-slice diagnostics, not corpus rows.

Run from the repository root:
`python3 tests/primops/fixtures/vecminmax-exact/test_vecminmaxexact_slice_partition.py`
or via pytest collection. To verify against a reference tree (e.g. the
fpexec lineage worktree before slice intake lands in this checkout):
`python3 ..._partition.py --fixtures-dir <path-to-vecminmax-exact>`
or `VECMINMAX_FIXTURES_DIR=<path> python3 ...`.
"""

from __future__ import annotations

import os
import re
import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent


def _pop_arg(flag: str) -> str | None:
    """Pop --flag value (both --flag X and --flag=X forms) from sys.argv."""
    for i, tok in enumerate(sys.argv[1:], start=1):
        if tok == flag and i + 1 < len(sys.argv):
            val = sys.argv[i + 1]
            del sys.argv[i : i + 2]
            return val
        if tok.startswith(flag + "="):
            del sys.argv[i]
            return tok[len(flag) + 1 :]
    return None


_FIXTURES_OVERRIDE = _pop_arg("--fixtures-dir") or os.environ.get(
    "VECMINMAX_FIXTURES_DIR"
)
_ORACLE_OVERRIDE = _pop_arg("--oracle") or os.environ.get(
    "VECMINMAX_ORACLE_JAVA"
)
FIXTURES_DIR = (
    Path(_FIXTURES_OVERRIDE) if _FIXTURES_OVERRIDE else HERE
).resolve()
REPO_ROOT = HERE.parents[3]
ORACLE_JAVA = (
    Path(_ORACLE_OVERRIDE)
    if _ORACLE_OVERRIDE
    else REPO_ROOT / "jvm/compiler/test/ghcjvm/compiler/VecMinMaxExactCheck.java"
).resolve()
SELECTED = FIXTURES_DIR / "VecMinMaxSelected.hs"

N_SLICES = 30
TOTAL_ROWS = 8064

SHAPE_RE = re.compile(
    r'new Shape\("([^"]+)",\s*Elem\.(\w+),\s*(\d+),\s*(\d+),\s*(\d+)\)'
)
SELECTED_WORKER_RE = re.compile(
    r"-- w(Min|Max)(\S+): cases (\d+)-(\d+)"
)
SELECTED_COUNT_RE = re.compile(r"^caseCount\s*=\s*(\d+)\s*$", re.M)
SLICE_MODULE_RE = re.compile(
    r"^module (VecMinMaxExactSl\d+) \(slEntry, slCaseCount\) where\s*$", re.M
)
SLICE_COUNT_RE = re.compile(r"^slCaseCount\s*=\s*(\d+)\s*$", re.M)
SLICE_HEADER_RE = re.compile(
    r"-- Minmax-exact acceptance slice (\d+)/30: shape (\S+)"
    r" \(shape index (\d+),"
)
SLICE_GEOM_RE = re.compile(
    r"-- (\d+) lanes, (\d+) cases\)\. Covers full-corpus global rows"
    r" (\d+)-(\d+)"
)
SLICE_LOCAL_RE = re.compile(
    r"-- \((\d+) vector rows: local (\d+)-(\d+) select min then max"
)
SLICE_PROBE_RE = re.compile(r"; local (\d+) is the committed")
SLICE_WORKER_RE = re.compile(
    r"-- w(Min|Max)(\S+): local cases (\d+)-(\d+)"
    r" \(global (\d+)-(\d+)\)"
)
SLENTRY_RE = re.compile(r"^slEntry :: Int# -> Int#\s*$", re.M)

PROBE_FILES = ("VecMinMaxExactProbe.hs", "VecMinMaxExactProbeDW.hs")


def parse_oracle_shapes(path: Path):
    text = path.read_text(encoding="utf-8")
    shapes = SHAPE_RE.findall(text)
    if len(shapes) != N_SLICES:
        raise AssertionError(
            f"oracle {path}: want {N_SLICES} SHAPES rows, found {len(shapes)}"
        )
    rows = []
    for suffix, elem, bits, lanes, cases in shapes:
        rows.append(
            {
                "suffix": suffix,
                "elem": elem,
                "bits": int(bits),
                "lanes": int(lanes),
                "cases": int(cases),
            }
        )
    return rows


def parse_selected(path: Path):
    text = path.read_text(encoding="utf-8")
    m = SELECTED_COUNT_RE.search(text)
    if not m:
        raise AssertionError(f"{path}: caseCount line not found")
    workers = SELECTED_WORKER_RE.findall(text)
    if len(workers) != 2 * N_SLICES:
        raise AssertionError(
            f"{path}: want {2 * N_SLICES} worker comments, found {len(workers)}"
        )
    rows = []
    for op, suffix, lo, hi in workers:
        rows.append(
            {"op": op, "suffix": suffix, "lo": int(lo), "hi": int(hi)}
        )
    return int(m.group(1)), rows


def parse_slice(path: Path):
    text = path.read_text(encoding="utf-8")
    head = "\n".join(text.splitlines()[:30])
    m = SLICE_HEADER_RE.search(head)
    g = SLICE_GEOM_RE.search(head)
    loc = SLICE_LOCAL_RE.search(head)
    probe = SLICE_PROBE_RE.search(head)
    mod = SLICE_MODULE_RE.search(text)
    cnt = SLICE_COUNT_RE.search(text)
    workers = SLICE_WORKER_RE.findall(text)
    missing = []
    if not m:
        missing.append("slice header (shape index)")
    if not g:
        missing.append("geometry/global-rows header")
    if not loc:
        missing.append("vector-rows/local header")
    if not probe:
        missing.append("default-arm probe header")
    if not mod:
        missing.append("module SlNN (slEntry, slCaseCount)")
    if not cnt:
        missing.append("slCaseCount")
    if len(workers) != 2:
        missing.append(f"2 worker comments (found {len(workers)})")
    if not SLENTRY_RE.search(text):
        missing.append("slEntry :: Int# -> Int#")
    if missing:
        raise AssertionError(f"{path.name}: missing: {', '.join(missing)}")
    assert m is not None and g is not None and loc is not None
    assert probe is not None and mod is not None and cnt is not None
    return {
        "slice": int(m.group(1)),
        "suffix": m.group(2),
        "index": int(m.group(3)),
        "lanes": int(g.group(1)),
        "cases": int(g.group(2)),
        "glo": int(g.group(3)),
        "ghi": int(g.group(4)),
        "vec_rows": int(loc.group(1)),
        "lloc": int(loc.group(2)),
        "hloc": int(loc.group(3)),
        "probe": int(probe.group(1)),
        "module": mod.group(1),
        "count": int(cnt.group(1)),
        "workers": [
            {
                "op": op,
                "suffix": sfx,
                "llo": int(llo),
                "lhi": int(lhi),
                "glo": int(glo),
                "ghi": int(ghi),
            }
            for op, sfx, llo, lhi, glo, ghi in workers
        ],
    }


def load_inputs():
    if not ORACLE_JAVA.is_file():
        raise AssertionError(f"oracle missing: {ORACLE_JAVA}")
    if not SELECTED.is_file():
        raise AssertionError(f"full entry missing: {SELECTED}")
    missing = []
    for i in range(N_SLICES):
        if not (FIXTURES_DIR / f"VecMinMaxExactSl{i:02d}.hs").is_file():
            missing.append(f"VecMinMaxExactSl{i:02d}.hs")
    if missing:
        raise AssertionError(
            f"{len(missing)}/30 slices absent under {FIXTURES_DIR}"
            f" (fpexec slice intake pending?): {', '.join(missing[:5])}"
            + ("..." if len(missing) > 5 else "")
        )
    shapes = parse_oracle_shapes(ORACLE_JAVA)
    sel_count, sel_workers = parse_selected(SELECTED)
    slices = [
        parse_slice(FIXTURES_DIR / f"VecMinMaxExactSl{i:02d}.hs")
        for i in range(N_SLICES)
    ]
    return shapes, sel_count, sel_workers, slices


class SlicePartitionTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.shapes, cls.sel_count, cls.sel_workers, cls.slices = load_inputs()

    def test_oracle_widths_sum_to_8064(self):
        widths = [2 * s["cases"] * s["lanes"] * 2 for s in self.shapes]
        self.assertEqual(
            sum(widths),
            TOTAL_ROWS,
            f"oracle SHAPES widths sum to {sum(widths)}, want {TOTAL_ROWS}",
        )

    def test_selected_matches_oracle(self):
        self.assertEqual(
            self.sel_count, TOTAL_ROWS, "Selected caseCount must be 8064"
        )
        base = 0
        for i, shape in enumerate(self.shapes):
            per_worker = shape["cases"] * shape["lanes"] * 2
            for k, op in enumerate(("Min", "Max")):
                w = self.sel_workers[2 * i + k]
                self.assertEqual(w["op"], op)
                self.assertEqual(
                    w["suffix"],
                    shape["suffix"],
                    f"worker {2 * i + k} suffix drift vs oracle shape {i}",
                )
                self.assertEqual(w["lo"], base, f"worker {2 * i + k} gap")
                self.assertEqual(
                    w["hi"],
                    base + per_worker - 1,
                    f"worker {2 * i + k} width drift",
                )
                base += per_worker
        self.assertEqual(base, TOTAL_ROWS)

    def test_slice_identity_and_geometry(self):
        for i, sl in enumerate(self.slices):
            shape = self.shapes[i]
            with self.subTest(slice=i):
                self.assertEqual(sl["slice"], i)
                self.assertEqual(sl["index"], i)
                self.assertEqual(sl["module"], f"VecMinMaxExactSl{i:02d}")
                self.assertEqual(sl["suffix"], shape["suffix"])
                self.assertEqual(sl["lanes"], shape["lanes"])
                self.assertEqual(sl["cases"], shape["cases"])
                want = 2 * shape["cases"] * shape["lanes"] * 2
                self.assertEqual(sl["count"], want)
                self.assertEqual(sl["vec_rows"], want)
                self.assertEqual(sl["ghi"] - sl["glo"] + 1, want)
                self.assertEqual(sl["lloc"], 0)
                self.assertEqual(sl["hloc"], want - 1)
                self.assertEqual(sl["probe"], want)

    def test_global_intervals_tile_0_to_8063(self):
        covered = [0] * TOTAL_ROWS
        base = 0
        for i, sl in enumerate(self.slices):
            with self.subTest(slice=i):
                self.assertEqual(
                    sl["glo"], base, f"Sl{i:02d} global start gap/overlap"
                )
                self.assertEqual(
                    sl["ghi"],
                    base + sl["count"] - 1,
                    f"Sl{i:02d} global end drift",
                )
                for row in range(sl["glo"], sl["ghi"] + 1):
                    covered[row] += 1
                base += sl["count"]
        self.assertEqual(base, TOTAL_ROWS, "slice counts sum drift")
        gaps = [n for n, c in enumerate(covered) if c == 0]
        overlaps = [n for n, c in enumerate(covered) if c > 1]
        self.assertEqual(gaps, [], f"gaps: {gaps[:8]}")
        self.assertEqual(overlaps, [], f"overlaps: {overlaps[:8]}")

    def test_slice_workers_match_selected(self):
        for i, sl in enumerate(self.slices):
            shape = self.shapes[i]
            per_worker = shape["cases"] * shape["lanes"] * 2
            base = sl["glo"]
            with self.subTest(slice=i):
                self.assertEqual(len(sl["workers"]), 2)
                for k, op in enumerate(("Min", "Max")):
                    w = sl["workers"][k]
                    sel = self.sel_workers[2 * i + k]
                    self.assertEqual(w["op"], op)
                    self.assertEqual(w["suffix"], shape["suffix"])
                    self.assertEqual(w["llo"], k * per_worker)
                    self.assertEqual(w["lhi"], (k + 1) * per_worker - 1)
                    self.assertEqual(w["glo"], base + k * per_worker)
                    self.assertEqual(w["ghi"], base + (k + 1) * per_worker - 1)
                    self.assertEqual(
                        (w["glo"], w["ghi"]),
                        (sel["lo"], sel["hi"]),
                        f"Sl{i:02d} {op} globals drift vs Selected",
                    )

    def test_probes_excluded_from_partition(self):
        for name in PROBE_FILES:
            self.assertTrue(
                (FIXTURES_DIR / name).is_file(), f"probe absent: {name}"
            )
        total_with_probes = sum(sl["count"] for sl in self.slices)
        self.assertEqual(total_with_probes, TOTAL_ROWS)


if __name__ == "__main__":
    print(f"fixtures: {FIXTURES_DIR}")
    print(f"oracle:   {ORACLE_JAVA}")
    print(f"selected: {SELECTED}")
    unittest.main(verbosity=2)
