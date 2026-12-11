#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w281-s5d bench canary strictness (INV-TEST-004).

Regression: ``verify_two_seed_canary`` checked only the first two
seeds, raised on ``str`` stdout instead of failing closed, and never
re-ran a seed to expose cached-output replay; ``perf_nofib_scaling``
propagated per-backend ``stdout`` with no byte-parity or replay check
(and its retired builder copied native stdout into every backend).
Positive (+): seed-sensitive byte-identical agreement passes on both
harnesses. Negative (-): constant/prebaked, mismatched, single-seed,
non-bytes, replayed, missing-stdout, and constant-across-speeds
outputs fail closed.
"""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
for _p in (ROOT / "scripts", ROOT / "benchmarks" / "harness"):
    if str(_p) not in sys.path:
        sys.path.insert(0, str(_p))

import perf_nofib_scaling as scaling  # noqa: E402
import run_native_vs_jvm_bench as bench  # noqa: E402

SEEDS3 = [["--seed=1"], ["--seed=2"], ["--seed=3"]]
def _echo(suffix):
    return str(suffix).encode()


def _scaling_cells(jvm_out, native_out=(b"a\n", b"b\n", b"c\n"),
                   jvm_missing=False):
    cells = {}
    for idx, speed in enumerate(("fast", "norm", "slow")):
        jvm_cell = None if jvm_missing else {
            "ms": 2.0, "input_size": (idx + 1) * 10,
            "stdout": (jvm_out[idx] if isinstance(jvm_out, tuple)
                       else jvm_out)}
        cells[speed] = {"native": {"ms": 1.0, "input_size": (idx + 1) * 10,
                                   "stdout": native_out[idx]},
                        "jvm_temurin": jvm_cell}
    return {"p1": cells}


def _load(cells):
    speeds = ("fast", "norm", "slow")
    def _jc(cell):  # bytes -> str for the JSON carrier form
        return ({k: (v.decode() if isinstance(v, bytes) else v)
                 for k, v in cell.items()} if isinstance(cell, dict)
                else cell)
    meas = {s: {b: _jc(c) for b, c in cells["p1"][s].items()}
            for s in speeds}
    data = {"programs": [{"name": "p1", "tiers": [
        {"speed": s, "input_size": (i + 1) * 10}
        for i, s in enumerate(speeds)]}],
        "measurements": {"p1": meas}}
    with tempfile.TemporaryDirectory(prefix="w281-") as tmp:
        path = Path(tmp) / "scaling.json"
        path.write_text(json.dumps(data), encoding="utf-8")
        return scaling.load_nofib_scaling_data(path)


class RegressionTests(unittest.TestCase):
    def test_third_seed_mismatch_refused(self) -> None:
        bad = lambda s: b"X" if s == ["--seed=3"] else _echo(s)  # noqa: E731
        self.assertFalse(bench.verify_two_seed_canary(_echo, bad, SEEDS3))

    def test_str_stdout_fails_closed_never_raises(self) -> None:
        self.assertFalse(bench.verify_two_seed_canary(
            lambda s: str(s), lambda s: str(s), SEEDS3[:2]))

    def test_cached_replay_on_repeat_refused(self) -> None:
        calls = {}

        def flaky(suffix):
            calls[tuple(suffix)] = calls.get(tuple(suffix), 0) + 1
            return _echo(suffix) if calls[tuple(suffix)] == 1 else b"stale"

        self.assertFalse(bench.verify_two_seed_canary(
            _echo, flaky, SEEDS3[:2]))

    def test_scaling_parity_and_replay_enforced(self) -> None:
        loaded = _load(_scaling_cells(b"z\n"))  # mismatch + constant
        self.assertFalse(loaded["canary"]["ok"])
        self.assertTrue(loaded["canary"]["errors"])
        cell = loaded["cells"]["p1"]["fast"]["jvm_temurin"]
        self.assertFalse(cell["stdout_byte_identical"])
        self.assertTrue(cell["stdout_replay_suspected"])


class PositiveTests(unittest.TestCase):
    def test_three_seed_agreeing_distinct_passes(self) -> None:
        self.assertTrue(bench.verify_two_seed_canary(_echo, _echo, SEEDS3))

    def test_scaling_matching_distinct_passes(self) -> None:
        cells = _scaling_cells((b"a\n", b"b\n", b"c\n"))
        self.assertTrue(scaling.verify_scaling_canary(cells))
        self.assertEqual(scaling.scaling_canary_errors(cells), [])
        loaded = _load(cells)
        self.assertTrue(loaded["canary"]["ok"])
        cell = loaded["cells"]["p1"]["norm"]["jvm_temurin"]
        self.assertTrue(cell["stdout_byte_identical"])
        self.assertFalse(cell["stdout_replay_suspected"])


class NegativeTests(unittest.TestCase):
    def test_bench_refusals(self) -> None:
        const = lambda s: b"42"  # noqa: E731 - prebaked stdout
        for native, jvm, seeds in [
                (const, const, SEEDS3[:2]),          # seed-constant
                (_echo, _echo, [["--seed=1"]]),       # single seed
                (_echo, _echo, [["--seed=1"]] * 2),   # duplicate seeds
                (_echo, _echo, []),                   # no seeds
                (_echo, _echo, "--seed=1"),           # bare string argv
                (_echo, lambda s: None, SEEDS3[:2]),  # failed JVM run
                (lambda s: 42, lambda s: 42, SEEDS3[:2])]:  # non-bytes
            with self.subTest(seeds=seeds):
                self.assertFalse(
                    bench.verify_two_seed_canary(native, jvm, seeds))

    def test_scaling_third_seed_mismatch_refused(self) -> None:
        cells = _scaling_cells((b"a\n", b"b\n", b"WRONG\n"))
        self.assertFalse(scaling.verify_scaling_canary(cells))
        self.assertTrue(any("parity" in e
                            for e in scaling.scaling_canary_errors(cells)))

    def test_scaling_replay_and_missing_refused(self) -> None:
        replay = _scaling_cells(b"a\n")  # constant across distinct inputs
        self.assertFalse(scaling.verify_scaling_canary(replay))
        self.assertTrue(any("replay" in e
                            for e in scaling.scaling_canary_errors(replay)))
        self.assertFalse(scaling.verify_scaling_canary(
            _scaling_cells(b"a\n", jvm_missing=True)))
        self.assertFalse(scaling.verify_scaling_canary({}))
        self.assertFalse(scaling.verify_scaling_canary({"p1": {"fast": "x"}}))


if __name__ == "__main__":
    unittest.main()
