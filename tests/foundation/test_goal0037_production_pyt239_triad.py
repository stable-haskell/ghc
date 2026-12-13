#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 pyt239: ghc-jvm-link valid-input builders migrated v2 -> v3.
Regression: a doc built by the pre-migration (version 2) builder shape was
accepted by the production door; after the migration it must refuse.
Positive (+): every locally authored valid builder in tests/foundation
emits integer version 3, and the genuine builder jar passes
``production_boot_modules`` unchanged.
Negative (-): version 1/4/string/bool, bad ABI/format, and extra keys
still refuse fail-closed through the same production door.
Public APIs only; no Java, no builds.
"""
from __future__ import annotations
import importlib.util
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HERE = Path(__file__).resolve().parent


def load(name, filename):
    spec = importlib.util.spec_from_file_location(name, HERE / filename)
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


jwire = load("pyt239_jwire122", "test_goal0037_production_jwire122_triad.py")
java125 = load("pyt239_java125", "test_goal0037_production_java125_triad.py")
closure44 = load("pyt239_closure44", "test_goal0037_production_closure44_triad.py")
mergecheck46 = load("pyt239_mergecheck46",
                    "test_goal0037_production_mergecheck46_triad.py")
PANIC, BASE = closure44.PANIC, closure44.BASE


def mutated(link, **changes):
    doc = json.loads(link)
    doc.update(changes)
    return json.dumps(doc, sort_keys=True).encode()


def with_base_link(link):
    entries = closure44.good()
    entries[3] = (entries[3][0], link, entries[3][2])
    return entries


class Pyt239TriadTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="pyt239-")
        self.addCleanup(tmp.cleanup)
        self.dir, self.n = Path(tmp.name), 0

    def modules_of(self, entries):
        self.n += 1
        path = closure44.write_jar(self.dir / f"b{self.n}.jar", entries)
        return closure44.jar.production_boot_modules(path)

    def refuses(self, entries):
        with self.assertRaises(ValueError):
            self.modules_of(entries)

    def test_regression_pre_migration_v2_builder_refused(self):
        genuine_base = closure44.manifest("ghc-internal", BASE)
        self.refuses(with_base_link(mutated(genuine_base, version=2)))

    def test_positive_all_valid_builders_emit_version_3(self):
        docs = [json.loads(jwire.manifest("Lib", [])),
                json.loads(java125.manifest([])),
                json.loads(closure44.manifest("ghc-internal", BASE)),
                json.loads(mergecheck46.manifest("ghc-internal", BASE))]
        for doc in docs:
            self.assertEqual(doc["format"], "ghc-jvm-link")
            self.assertEqual(doc["version"], 3)
            self.assertIs(type(doc["version"]), int)
        w290 = (HERE / "test_goal0037_w290_class_jar_writer_triad.py").read_text()
        self.assertIn(r'\"version\":3}', w290)
        self.assertNotIn(r'\"version\":2}', w290)

    def test_positive_genuine_v3_builder_jar_passes_production_door(self):
        self.assertEqual(self.modules_of(closure44.good()), {PANIC, BASE})

    def test_negative_refusals_preserved(self):
        genuine_base = closure44.manifest("ghc-internal", BASE)
        cases = [mutated(genuine_base, version=1),
                 mutated(genuine_base, version=4),
                 mutated(genuine_base, version="3"),
                 mutated(genuine_base, version=True),
                 mutated(genuine_base, rts_abi="ghc-jvm-rts-0.3"),
                 mutated(genuine_base, format="other"),
                 mutated(genuine_base, surprise=True)]
        for link in cases:
            with self.subTest(link=link[:80]):
                self.refuses(with_base_link(link))


if __name__ == "__main__":
    unittest.main()
