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

Runner-correction probes (`RunnerCorrectionTest`, same file, no fixtures
needed): negative/CLI probes for the sibling sweep runner
`run_vecminmaxexact_slices.py` -- strict shape selection (empty,
descending, and malformed selections refuse LOUD, never `SWEEP PASS: 0
slices`), fixed `--xmx`/`--timeout` caps (lower values only, never above
1g/600s), pinned `$JAVA_HOME` java (never PATH java), the
`--enable-native-access=ALL-UNNAMED` leg flag, and the unexpected-stderr
gate. Run standalone:
`python3 ..._partition.py RunnerCorrectionTest`
"""

from __future__ import annotations

import contextlib
import importlib.util
import io
import os
import re
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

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


RUNNER_PATH = HERE / "run_vecminmaxexact_slices.py"


def load_runner():
    """Load the sibling sweep runner without importing the fixtures dir."""
    spec = importlib.util.spec_from_file_location(
        "vecminmax_slice_runner", RUNNER_PATH
    )
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules["vecminmax_slice_runner"] = module
    spec.loader.exec_module(module)
    return module


class FakeRecord:
    """Minimal stand-in for scripts/jvm_sandbox.Record."""

    def __init__(self, status, stdout, stderr, ended=None, report=None):
        self.status = status
        self.stdout = stdout
        self.stderr = stderr
        self.ended = ended
        self.fatal_error_report = report


class FakeLauncher:
    """Records its call and replays one canned record (no JVM)."""

    def __init__(self, record):
        self.record = record
        self.calls = []

    def __call__(self, argv, *, readable, timeout, cpu_seconds, jdk,
                 sandbox=True):
        self.calls.append(
            {
                "argv": list(argv),
                "readable": list(readable),
                "timeout": timeout,
                "cpu_seconds": cpu_seconds,
                "jdk": jdk,
                "sandbox": sandbox,
            }
        )
        return self.record


def make_fake_jdk(parent: Path) -> Path:
    """A fake $JAVA_HOME with an executable bin/java (never executed)."""
    home = parent / "fake-jdk"
    exe = home / "bin" / "java"
    exe.parent.mkdir(parents=True)
    exe.write_text("#!/bin/sh\nexit 99\n", encoding="utf-8")
    exe.chmod(0o755)
    return home


class RunnerCorrectionTest(unittest.TestCase):
    """Negative/CLI probes for run_vecminmaxexact_slices.py (no fixtures)."""

    @classmethod
    def setUpClass(cls):
        cls.runner = load_runner()

    # -- shape selection ---------------------------------------------

    def test_parse_shapes_rejects_empty(self):
        for spec in ("", "   ", ",", "0,,5", "0-29,"):
            with self.subTest(spec=spec):
                with self.assertRaises(ValueError):
                    self.runner.parse_shapes(spec)

    def test_parse_shapes_rejects_descending(self):
        for spec in ("29-0", "5-3", "0-29,7-2"):
            with self.subTest(spec=spec):
                with self.assertRaises(ValueError):
                    self.runner.parse_shapes(spec)

    def test_parse_shapes_rejects_malformed(self):
        for spec in ("abc", "1-2-3", "5-", "-5", "-", "30", "0-30",
                      "3x", "1.5"):
            with self.subTest(spec=spec):
                with self.assertRaises(ValueError):
                    self.runner.parse_shapes(spec)

    def test_parse_shapes_rejects_giant_range_without_expansion(self):
        import time

        t0 = time.monotonic()
        with self.assertRaises(ValueError):
            self.runner.parse_shapes("0-99999999")
        self.assertLess(
            time.monotonic() - t0, 5.0, "giant range must refuse, not expand"
        )

    def test_parse_shapes_accepts_valid(self):
        self.assertEqual(
            self.runner.parse_shapes("0-29"), list(range(30))
        )
        self.assertEqual(self.runner.parse_shapes("5"), [5])
        self.assertEqual(self.runner.parse_shapes("0,5,7"), [0, 5, 7])
        self.assertEqual(self.runner.parse_shapes("7,7,5"), [5, 7])
        self.assertEqual(self.runner.parse_shapes("5-5"), [5])
        self.assertEqual(self.runner.parse_shapes(" 3 "), [3])

    # -- fixed caps ---------------------------------------------------

    def test_xmx_cap_lower_only(self):
        gib = 1024**3
        self.assertEqual(self.runner.parse_xmx("1g"), gib)
        self.assertEqual(self.runner.parse_xmx("1G"), gib)
        self.assertEqual(self.runner.parse_xmx("1024m"), gib)
        self.assertEqual(self.runner.parse_xmx("1048576k"), gib)
        self.assertEqual(self.runner.parse_xmx("512m"), 512 * 1024**2)
        for spec in ("2g", "1025m", "2048m", "1048577k", "2G"):
            with self.subTest(spec=spec):
                with self.assertRaises(ValueError):
                    self.runner.parse_xmx(spec)

    def test_xmx_rejects_malformed(self):
        for spec in ("", "g", "1.5g", "1t", "-1g", "1 g", "mx1g"):
            with self.subTest(spec=spec):
                with self.assertRaises(ValueError):
                    self.runner.parse_xmx(spec)

    def test_timeout_cap_lower_only(self):
        self.assertEqual(self.runner.validate_timeout(600), 600)
        self.assertEqual(self.runner.validate_timeout(1), 1)
        self.assertEqual(self.runner.validate_timeout(120), 120)
        for secs in (601, 1800, 0, -5):
            with self.subTest(secs=secs):
                with self.assertRaises(ValueError):
                    self.runner.validate_timeout(secs)

    # -- CLI refusals (exit 2, never SWEEP PASS) ----------------------

    def run_main(self, argv):
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf), contextlib.redirect_stderr(
            buf
        ):
            rc = self.runner.main(argv)
        return rc, buf.getvalue()

    def test_main_refuses_empty_selection(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, out = self.run_main(
                ["--shapes", "", "--jstg-dir", tmp]
            )
        self.assertEqual(rc, 2)
        self.assertNotIn("SWEEP PASS", out)

    def test_main_refuses_descending_selection(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, out = self.run_main(
                ["--shapes", "29-0", "--jstg-dir", tmp]
            )
        self.assertEqual(rc, 2)
        self.assertNotIn("SWEEP PASS", out)

    def test_main_refuses_above_cap_flags(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, _ = self.run_main(
                ["--xmx", "2g", "--jstg-dir", tmp]
            )
            self.assertEqual(rc, 2)
            rc, _ = self.run_main(
                ["--timeout", "601", "--jstg-dir", tmp]
            )
            self.assertEqual(rc, 2)

    def test_main_requires_pinned_java(self):
        with mock.patch.dict(os.environ, {}, clear=True):
            rc, out = self.run_main(["--print-only"])
        self.assertEqual(rc, 2)
        self.assertIn("JAVA_HOME", out)
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.dict(os.environ, {"JAVA_HOME": tmp}):
                rc, _ = self.run_main(["--print-only"])
        self.assertEqual(rc, 2)

    def test_print_only_exact_and_complete(self):
        with tempfile.TemporaryDirectory() as tmp:
            home = make_fake_jdk(Path(tmp))
            with mock.patch.dict(os.environ, {"JAVA_HOME": str(home)}):
                rc, out = self.run_main(["--print-only"])
        self.assertEqual(rc, 0)
        self.assertIn("total vector rows in selection: 8064", out)
        self.assertIn("--enable-native-access=ALL-UNNAMED", out)
        self.assertNotIn("SWEEP PASS", out)

    # -- leg command --------------------------------------------------

    def test_build_command_flags(self):
        cmd = self.runner.build_command(
            "/pinned/java", "/a:/b", 3, Path("/d/doc.json"), "1g"
        )
        self.assertEqual(cmd[0], "/pinned/java")
        self.assertIn("--enable-native-access=ALL-UNNAMED", cmd)
        self.assertIn("-Xverify:all", cmd)
        self.assertIn("-Xmx1g", cmd)
        self.assertIn("-Djava.io.tmpdir={work}", cmd)
        self.assertNotIn("timeout", cmd)
        self.assertEqual(cmd[-3:], ["--jstg", "3", "/d/doc.json"])
        self.assertIn(self.runner.CONSUMER, cmd)

    # -- slice outcomes via a fake launcher (no JVM) -----------------

    def run_fake(self, record, width=2):
        launcher = FakeLauncher(record)
        with tempfile.TemporaryDirectory() as tmp:
            out_dir = Path(tmp) / "out"
            out_dir.mkdir()
            cp_entry = Path(tmp) / "classes"
            cp_entry.mkdir()
            doc = Path(tmp) / "doc.json"
            doc.write_text("{}", encoding="utf-8")
            ok, msg = self.runner.run_slice(
                java=Path("/pinned/java"),
                cp_entries=[cp_entry],
                shape=3,
                doc=doc,
                width=width,
                timeout=600,
                out_dir=out_dir,
                xmx="1g",
                jdk=Path("/pinned"),
                launch=launcher,
            )
            self.assertEqual(len(launcher.calls), 1)
            call = launcher.calls[0]
            self.assertEqual(call["argv"][0], "/pinned/java")
            self.assertIn("--enable-native-access=ALL-UNNAMED", call["argv"])
            self.assertIn(doc, call["readable"])
            self.assertEqual(call["timeout"], 600)
            evidence = {
                p.name: p.read_bytes()
                for p in sorted(out_dir.iterdir())
            }
            return ok, msg, evidence

    def test_run_slice_timeout_fails_loud(self):
        rec = FakeRecord(-9, b"", b"", ended="timeout")
        ok, msg, _ = self.run_fake(rec)
        self.assertFalse(ok)
        self.assertIn("runner timeout", msg)

    def test_run_slice_output_cap_fails_loud(self):
        rec = FakeRecord(-9, b"0 0\n", b"", ended="output cap")
        ok, msg, _ = self.run_fake(rec)
        self.assertFalse(ok)
        self.assertIn("output cap", msg)

    def test_run_slice_child_failure_reports_tail(self):
        rec = FakeRecord(1, b"", b"boom\nline2\n")
        ok, msg, evidence = self.run_fake(rec)
        self.assertFalse(ok)
        self.assertIn("rc=1", msg)
        self.assertIn("boom", msg)
        self.assertEqual(evidence["slice03.out"], b"")
        self.assertEqual(evidence["slice03.err"], b"boom\nline2\n")

    def test_run_slice_unexpected_stderr_fails_loud(self):
        good = b"0 0\n1 1\n2 -1\n"
        rec = FakeRecord(
            0, good, b"WARNING: A restricted method in java.lang.foreign\n"
        )
        ok, msg, evidence = self.run_fake(rec)
        self.assertFalse(ok)
        self.assertIn("unexpected stderr", msg)
        self.assertIn(b"restricted method", evidence["slice03.err"])
        self.assertEqual(evidence["slice03.out"], good)

    def test_run_slice_clean_streams_pass(self):
        good = b"0 0\n1 1\n2 -1\n"
        ok, msg, _ = self.run_fake(FakeRecord(0, good, b""))
        self.assertTrue(ok, msg)
        ok, msg, _ = self.run_fake(FakeRecord(0, good, b"  \n"))
        self.assertTrue(ok, msg)

    def test_run_slice_stdout_drift_fails_loud(self):
        rec = FakeRecord(0, b"0 0\n1 999\n2 -1\n", b"")
        ok, msg, _ = self.run_fake(rec)
        # Row selectors echo "n observed": line 1 must start with "1 ".
        self.assertTrue(ok, msg)
        rec = FakeRecord(0, b"0 0\n9 9\n2 -1\n", b"")
        ok, msg, _ = self.run_fake(rec)
        self.assertFalse(ok)
        self.assertIn("malformed", msg)


if __name__ == "__main__":
    print(f"fixtures: {FIXTURES_DIR}")
    print(f"oracle:   {ORACLE_JAVA}")
    print(f"selected: {SELECTED}")
    unittest.main(verbosity=2)
