#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w309 audits: ingest, 3-Mac, closure, plan.

Regression: NaN/bool timings and truthy-string ``same_source`` passed
ingest; compile_error cells smuggled timings; short/upper-case revs
and truncated shards passed the 3-Mac checks; malformed plans crashed
with AttributeError; lone surrogates and garbage import identities
passed closure validation; bool schema and NaN fits passed profiler.
Positive (+): valid cells/plans/shards/fits still pass. Negative (-):
each malformed shape above now fails closed deterministically.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
sys.path.insert(0, str(SCRIPTS))


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


ing = _load("ingest_wave_results")
cmb = _load("run_canonical_multibackend")
orch = _load("pixel_3mac_orchestrator")
pbc = _load("production_boot_closure")
filt = _load("filter_cabal_bootstrap_plan")
prof = _load("profile_pixel_timeouts")
H = "a" * 64
IDENT = {"entity": "binding", "unit": "u", "module": "M", "name": "f", "ns": "v"}


class IngestTriad(unittest.TestCase):
    def test_regression_compile_error_timings_refused_clean_passes(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td) / "suite"
            fam = root / "tier1" / "fib"
            fam.mkdir(parents=True)
            src = fam / "Main.hs"
            src.write_text("main=print 1\n", encoding="utf-8")
            (fam / "bench.json").write_text('{"source": "Main.hs"}')
            man = root / "manifest.json"
            man.write_text(json.dumps({"families": [{"id": "tier1/fib", "path": "tier1/fib"}]}))
            digest = hashlib.sha256(src.read_bytes()).hexdigest()
            cell = {"benchmark": "tier1/fib", "variant": "default", "target": "temurin-jar",
                    "status": cmb.STATUS_NATIVE_FAILED, "source": str(src),
                    "native_source_sha256": digest, "native_ms": 12.0}
            receipt = {"schema": ing.RECEIPT_SCHEMA, "cells": [cell], "counts": {"cells": 1}}
            doc, _ = ing.ingest_receipt(receipt, root, man)
            self.assertIsNone(doc)
            del cell["native_ms"]
            doc, _ = ing.ingest_receipt(receipt, root, man)
            self.assertIsNotNone(doc)

    def test_worker_and_paired_timing_guards(self):
        worker = {"target_source_sha256": H, "wasm_invoke_ok": True, "same_source": True, "target_ms": 5.0}
        self.assertIsNone(ing._check_worker_cell(worker, H))
        for bad in ({"same_source": "yes"}, {"target_ms": True},
                    {"target_ms": float("nan")}, {"target_ms": float("inf")}):
            self.assertIsNotNone(ing._check_worker_cell({**worker, **bad}, H))
        paired = {"native_source_sha256": H, "target_source_sha256": H, "same_argv": True,
                  "stdout_byte_identical": True, "seeded_canary_passed": True,
                  "seeded_canary_seeds": [1, 2], "native_ms": 10.0, "target_ms": 10.0,
                  "ratio_target_over_native": 1.0}
        self.assertIsNone(ing._check_paired_cell(paired, H))
        self.assertIsNotNone(ing._check_paired_cell({**paired, "ratio_target_over_native": float("nan")}, H))


class OrchestratorTriad(unittest.TestCase):
    def test_rev_epoch_and_shard_count_matching(self):
        with self.assertRaises(SystemExit):
            orch.resolve_rev("abc1234")
        self.assertEqual(orch.resolve_rev("A" * 40), "a" * 40)
        with tempfile.TemporaryDirectory() as td:
            bad = Path(td) / "bad.xml"
            bad.write_text('<testsuites><testsuite name="s" tests="99"><testcase classname="c" name="t"/></testsuite></testsuites>')
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(bad)
            good = Path(td) / "good.xml"
            good.write_text('<testsuites><testsuite name="s" tests="1"><testcase classname="c" name="t"/></testsuite></testsuites>')
            self.assertEqual(orch.validate_shard_xml(good), 1)


class ClosurePlanProfilerTriad(unittest.TestCase):
    def test_boot_closure_surrogate_and_import_identity(self):
        with self.assertRaises(ValueError):
            pbc._decode_modified_utf8(b"\xed\xa0\x80")
        self.assertEqual(pbc._decode_modified_utf8(b"a\xed\xa0\x81\xed\xb0\x80b"), "a\U00010400b")
        doc = {"format": "ghc-jvm-link", "version": 3, "rts_abi": "ghc-jvm-rts-0.4-draft",
               "unit": "u", "module": "M", "class": "hs/u/M", "bindings": [],
               "imports": [{"id": IDENT}], "statics": [], "constructors": [], "static_defs": []}
        entries = {"hs/u/M.class": b"x", "hs/u/M.link.json": json.dumps(doc).encode()}
        self.assertEqual(pbc.validate_link_manifests(entries, "t"), {"M"})
        doc["imports"] = [{"id": {"bogus": 1}}]
        entries["hs/u/M.link.json"] = json.dumps(doc).encode()
        with self.assertRaises(ValueError):
            pbc.validate_link_manifests(entries, "t")

    def test_plan_filter_fails_closed_on_malformed_shapes(self):
        for bad in ({"builtin": True, "dependencies": "x"}, {"builtin": True, "dependencies": [42]}, "dependencies builtin"):
            with self.assertRaises(SystemExit):
                filt.filter_plan(bad)
        deps = [{"component": "exe:alex"}, {"component": "exe:hsc2hs"}, {"component": "lib:x"}]
        out = filt.filter_plan({"builtin": True, "dependencies": deps})
        self.assertEqual([d["component"] for d in out["dependencies"]], ["lib:x"])
        with tempfile.TemporaryDirectory() as td:
            dst = Path(td) / "out.json"
            self.assertEqual(filt.main(["filter", str(Path(td) / "absent.json"), str(dst)]), 2)
            self.assertFalse(dst.exists())

    def test_profiler_schema_fit_and_probe_bound(self):
        with tempfile.TemporaryDirectory() as td:
            store = Path(td) / "s.json"
            store.write_text(json.dumps({"schema": True, "runs": [{"run_id": "b", "target": "stock", "way": "n", "outcomes": {}}]}))
            with self.assertRaises(prof.ProfileError):
                prof.load_store(store)
        self.assertEqual(prof.fit_linear_quadratic([(1.0, float("nan")), (2, 2), (3, 3), (4, 4)])[2], "insufficient")
        points = [(float(n), 0.5 + 2.0 * n) for n in (1, 2, 3, 4, 5, 6)]
        self.assertEqual(prof.fit_linear_quadratic(points)[2], "linear")
        self.assertEqual(prof.main(["--probe-timeout", "0", "--check"]), 2)
        self.assertEqual(prof.run_probe(["/bin/true"], "/tmp", -1)["status"], "unavailable")


if __name__ == "__main__":
    unittest.main()
