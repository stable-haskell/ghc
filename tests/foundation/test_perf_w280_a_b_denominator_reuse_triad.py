#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""w280-s5d triad: --reuse-native-from denominator binding is exact.
Regression: load_reuse_native dropped recorded canonical .hs/stdout
flags, coerced a bool seed to 1, and last-won conflicting duplicates;
a stdout_byte_identical=False + bogus-hash summary replayed trusted.
Positive (+): exact variant/mode/opt/seed/input-manifest/canonical/
stdout match replays; dashboard accepts reused cells.
Negative (-): every mismatch, unprovenanced reuse, bool seed, and
conflicting duplicate refuses fail-closed.
"""
from __future__ import annotations

import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import perf_dashboard as pd  # noqa: E402
import run_native_vs_jvm_bench as bench  # noqa: E402


def _real_sha() -> str:
    manifest = json.loads((ROOT / "benchmarks/suite/manifest.json")
                          .read_text(encoding="utf-8"))
    fam = next(f for f in manifest["families"] if f["id"] == "collatz")
    spec = json.loads((ROOT / "benchmarks/suite" / fam["path"]
                       / "bench.json").read_text(encoding="utf-8"))
    src = ROOT / "benchmarks/suite" / fam["path"] / spec.get(
        "source", "Main.hs")
    return hashlib.sha256(src.read_bytes()).hexdigest()


REAL = _real_sha()
PARAMS = {"reps": 3}
ISHA = hashlib.sha256(json.dumps(PARAMS, sort_keys=True).encode()).hexdigest()
CELL = {"id": "collatz", "variant": "default", "parameters": PARAMS}
HASHES = {"collatz:default": REAL}


def _entry(**over):
    e = {"benchmark": "collatz", "variant": "default", "mode": "warm-jit",
         "opt_level": "-O2", "native_mean_ns": 1000.0, "native_blocks": 3,
         "native_fork_ns": [900.0, 1000.0, 1100.0],
         "native_geomean_ns": 1000.0, "jvm_blocks": 3,
         "classification": "paired", "ratio": 2.0,
         "input_manifest_sha256": ISHA}
    e.update(over)
    return e


def _prov(**over):
    p = {"provenance_mode": "canonical-hs-pipeline",
         "canonical_source_sha256": {"collatz:default": REAL},
         "same_argv": True, "stdout_byte_identical": True,
         "seeded_canary_passed": True}
    p.update(over)
    return p


def _payload(cells=None, provenance=None, seed=7):
    return {"environment": {"seed": seed},
            "provenance": _prov() if provenance is None else provenance,
            "cells": [_entry()] if cells is None else cells}


def _load(payload):
    with tempfile.TemporaryDirectory() as td:
        path = Path(td) / "summary.json"
        path.write_text(json.dumps(payload), encoding="utf-8")
        return bench.load_reuse_native(path)


def _problems(payload, **kw):
    by, meta = _load(payload)
    args = {"mode": "warm-jit", "opt": "-O2", "seed": 7,
            "canonical_hashes": HASHES}
    args.update(kw)
    return bench.reuse_native_problems(by, meta, [CELL], **args)


class RegressionTests(unittest.TestCase):
    def test_bogus_canonical_and_stdout_false_refused(self) -> None:
        bad = _prov(canonical_source_sha256={"collatz:default": "0" * 64},
                    stdout_byte_identical=False)
        joined = " ".join(_problems(_payload(provenance=bad)))
        self.assertIn("canonical_source_sha256 mismatch", joined)
        self.assertIn("stdout_byte_identical", joined)

    def test_bool_seed_and_conflicting_duplicates_refused(self) -> None:
        with self.assertRaises(ValueError):
            _load(_payload(seed=True))
        dup = [_entry(), _entry(native_mean_ns=2000.0)]
        with self.assertRaises(ValueError):
            _load(_payload(cells=dup))


class PositiveTests(unittest.TestCase):
    def test_exact_match_replays_and_dashboard_accepts(self) -> None:
        by, meta = _load(_payload())
        self.assertEqual(meta["seed"], 7)
        rec = by[("collatz", "default", "warm-jit", "-O2")]
        self.assertEqual(rec["native_fork_ns"], [900.0, 1000.0, 1100.0])
        self.assertEqual(rec["canonical_source_sha256"], REAL)
        self.assertEqual(_problems(_payload()), [])
        # Identical per-runtime repeat of the same key stays loadable.
        by2, _ = _load(_payload(cells=[_entry(), _entry()]))
        self.assertIn(("collatz", "default", "warm-jit", "-O2"), by2)
        dash = _payload(cells=[_entry(native_reused_from="prev.json")])
        self.assertEqual(pd.canonical_source_hashes()["collatz:default"], REAL)
        ok, _ = pd.verify_reused_native_provenance(dash)
        self.assertTrue(ok)


class NegativeTests(unittest.TestCase):
    def test_variant_opt_seed_input_manifest_refused(self) -> None:
        joined = " ".join(_problems(_payload(cells=[_entry(variant="int64")])))
        self.assertIn("no recorded native cell", joined)
        joined = " ".join(_problems(_payload(), opt="-O0"))
        self.assertIn("no recorded native cell", joined)
        joined = " ".join(_problems(_payload(), seed=9))
        self.assertIn("seed mismatch", joined)
        joined = " ".join(_problems(_payload(cells=[_entry(input_manifest_sha256=None)])))
        self.assertIn("input-manifest mismatch", joined)

    def test_dashboard_refuses_unprovenanced_reuse(self) -> None:
        reused = _entry(native_reused_from="prev.json")
        ok, _ = pd.verify_reused_native_provenance({"cells": [reused]})
        self.assertFalse(ok)
        bad = _payload(cells=[reused],
                       provenance=_prov(stdout_byte_identical=False))
        ok, _ = pd.verify_reused_native_provenance(bad)
        self.assertFalse(ok)
        ok, _ = pd.verify_reused_native_provenance({"cells": [_entry()]})
        self.assertTrue(ok)  # legacy no-reuse path untouched


if __name__ == "__main__":
    unittest.main()
