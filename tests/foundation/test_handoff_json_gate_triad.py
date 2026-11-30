#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the handoff JSON gate (scripts/handoff_json_gate.py).

Regression anchor: scripts/validate_handoff.py parsed every ``.json`` with
default limits, so the blanket gate errored on 70 files that are correct by
design -- intentionally-invalid refusal fixtures (``neg-syntax-*``,
``control-*-raw``, ``byte-only-invalid-*``, ``depth-malformed-*``,
``malformed-doc.json``, jarasm ``entry.bad.corrupt.json``) and valid-but-deep
corpus (vecfmaminmax slices, canonical-native ``depth-2000.json``).

* positive (``+``): deep-but-valid JSON parses via the relaxed loader, and
  the recursion limit is restored afterwards;
* negative (``-``): corrupt bytes outside a marked fixture are NOT excused
  and still raise -- the excuse is scoped to fixtures dirs + markers;
* regression: the exact files that failed the gate now flow correctly
  (marked-invalid excused, deep-valid parsed).
"""
from __future__ import annotations

import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from handoff_json_gate import (  # noqa: E402
    is_known_invalid_json_fixture,
    loads_json_relaxed,
)


def _deep(n: int) -> str:
    return "[" * n + "]" * n


class RelaxedLoaderPositiveTest(unittest.TestCase):
    """``+``: deep-but-valid JSON parses and the limit is restored."""

    def test_deep_nesting_parses_and_limit_restored(self) -> None:
        before = sys.getrecursionlimit()
        self.assertRaises(RecursionError, json.loads, _deep(2000))
        parsed = loads_json_relaxed(_deep(2000))
        self.assertIsInstance(parsed, list)
        self.assertEqual(sys.getrecursionlimit(), before)

    def test_shallow_documents_unchanged(self) -> None:
        self.assertEqual(loads_json_relaxed('{"a": [1, 2, 3]}'),
                         {"a": [1, 2, 3]})

    def test_real_depth_2000_corpus_parses(self) -> None:
        path = (ROOT / "native-hs/jstg/fixtures/canonical-native"
                / "depth-2000.json")
        self.assertTrue(path.is_file(), f"corpus moved: {path}")
        self.assertRaises(RecursionError, json.loads,
                          path.read_text(encoding="utf-8"))
        self.assertIsInstance(
            loads_json_relaxed(path.read_text(encoding="utf-8")), list)


class FixtureExcuseNegativeTest(unittest.TestCase):
    """``-``: the excuse never covers unmarked or out-of-fixture files."""

    def test_corrupt_outside_fixtures_not_excused(self) -> None:
        self.assertFalse(is_known_invalid_json_fixture(
            ROOT, ROOT / "state" / "neg-broken.json"))
        self.assertFalse(is_known_invalid_json_fixture(
            ROOT, ROOT / "goals" / "malformed-doc.json"))

    def test_marker_without_fixtures_dir_not_excused(self) -> None:
        self.assertFalse(is_known_invalid_json_fixture(
            ROOT, ROOT / "scripts" / "entry.bad.corrupt.json"))

    def test_valid_fixture_keeps_coverage(self) -> None:
        # A marker-matching file that parses is NOT excused-early: the
        # excuse applies only on parse failure, so accidental corruption
        # of a semantically-negative (but byte-valid) fixture still
        # errors. entry.bad.schema.json is byte-valid JSON with one
        # violated rule (its owning JarAsmCheck refuses it semantically).
        bad_but_parseable = (
            ROOT / "jvm/compiler/test/ghcjvm/compiler/fixtures/jarasm"
            / "entry.bad.schema.json")
        self.assertTrue(bad_but_parseable.is_file(),
                        f"fixture moved: {bad_but_parseable}")
        loads_json_relaxed(bad_but_parseable.read_text(encoding="utf-8"))
        self.assertTrue(
            is_known_invalid_json_fixture(ROOT, bad_but_parseable))

    def test_relaxed_loader_still_raises_on_garbage(self) -> None:
        with self.assertRaises(Exception):
            loads_json_relaxed("{not json")
        with self.assertRaises(Exception):
            loads_json_relaxed(_deep(2000) + "{")


class GateRegressionTest(unittest.TestCase):
    """Regression: the exact gate failures now flow correctly."""

    def test_previously_failing_files_excused_or_parsed(self) -> None:
        invalid_marked = [
            ROOT / ("native-hs/jstg/fixtures/canonical-native/"
                    "neg-syntax-37.json"),
            ROOT / ("native-hs/jstg/fixtures/canonical-native/"
                    "control-00-raw.json"),
            ROOT / ("native-hs/jstg/fixtures/canonical-native/"
                    "byte-only-invalid-utf8-0.json"),
            ROOT / ("native-hs/jstg/fixtures/canonical-native/"
                    "depth-malformed-129.json"),
            ROOT / "native-hs/driver/fixtures-boot/malformed-doc.json",
            ROOT / ("jvm/compiler/test/ghcjvm/compiler/fixtures/jarasm/"
                    "entry.bad.corrupt.json"),
        ]
        for path in invalid_marked:
            self.assertTrue(path.is_file(), f"fixture moved: {path}")
            try:
                path.read_text(encoding="utf-8")
                parse_failed = False
                try:
                    loads_json_relaxed(
                        path.read_text(encoding="utf-8"))
                except Exception:
                    parse_failed = True
            except UnicodeDecodeError:
                parse_failed = True
            self.assertTrue(parse_failed, f"fixture now parses: {path}")
            self.assertTrue(
                is_known_invalid_json_fixture(ROOT, path),
                f"gate would still flag: {path}")

        deep_valid = [
            ROOT / ("native-hs/jstg/fixtures/canonical-native/"
                    "depth-2000.json"),
            ROOT / ("tests/primops/fixtures/vecfmaminmax/"
                    "VecFmaMinMaxSlice-O0.jstg.json"),
        ]
        for path in deep_valid:
            self.assertTrue(path.is_file(), f"corpus moved: {path}")
            loads_json_relaxed(path.read_text(encoding="utf-8"))


if __name__ == "__main__":
    unittest.main()
