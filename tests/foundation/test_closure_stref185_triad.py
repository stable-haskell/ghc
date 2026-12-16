#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""tc213 STRef closure triad (boot68).

Regression: upstream ``typecheck/should_compile/tc213`` imports
``Data.STRef`` and calls ``modifySTRef``; compiled references resolve
to the defining binder ``(ghc-internal, GHC.Internal.Data.STRef,
modifySTRef)``, which the precompiled archive refused as an unknown
import because no closure document defined it. The neighbours do
not cover it: ``GHC.Internal.STRef`` defines only the type and
``newSTRef``/``readSTRef``/``writeSTRef``, and
``GHC.Internal.Data.STRef.Strict`` is a pure re-export of
``GHC.Internal.Data.STRef`` (no binder of its own).
Positive (+): the exact defining spec is present once, before its
Strict re-exporter, its pinned source defines the exact
``modifySTRef`` binder, and a quoted-binder canary guards the unit.
Negative (-): a stale-but-present document carrying only the worker
(``$wmodifySTRef``) or a missing document trips the ghc-internal
whole-unit rebuild via ``_stale_batch_units``; duplicate
filenames/modules in the spec table refuse.
Behavioural only: public CLOSURE_SPECS / OOT_REQUIRED_CONTENT /
_stale_batch_units APIs; no builds.
"""
from __future__ import annotations

import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402

SPEC = ("GHC.Internal.Data.STRef.jstg.json", "ghc-internal",
        "libraries/ghc-internal/src", "GHC.Internal.Data.STRef")
STRICT_SPEC = ("GHC.Internal.Data.STRef.Strict.jstg.json", "ghc-internal",
               "libraries/ghc-internal/src",
               "GHC.Internal.Data.STRef.Strict")
MARKER = ("GHC.Internal.Data.STRef.jstg.json", '"name":"modifySTRef"')
UNIT = "ghc-internal"


def spec_source(spec) -> Path:
    rel = spec[2] + "/" + spec[3].replace(".", "/") + ".hs"
    return closure.PINNED_SOURCE / rel


def defines_binder(source: Path, binder: str) -> bool:
    text = source.read_text(encoding="utf-8")
    return (re.search(rf"^{re.escape(binder)}(?![A-Za-z0-9_'])", text, re.M)
            is not None)


def pos(module: str) -> int:
    return next(i for i, s in enumerate(closure.CLOSURE_SPECS)
                if s[3] == module)


def fresh_unit_dir(root: Path) -> Path:
    """Synthetic closure dir whose ghc-internal docs carry all markers."""
    by_file: dict[str, list[str]] = {}
    for filename, substring in closure.OOT_REQUIRED_CONTENT[UNIT]:
        by_file.setdefault(filename, []).append(substring)
    for filename, substrings in by_file.items():
        (root / filename).write_text(
            " ".join(substrings) + "\n", encoding="utf-8")
    return root


class Stref185TriadTest(unittest.TestCase):
    def test_regression_tc213_modifySTRef_key_provided(self):
        # The exact refused key from tc213 must resolve to this spec.
        self.assertEqual(closure.CLOSURE_SPECS.count(SPEC), 1)
        self.assertTrue(defines_binder(spec_source(SPEC), "modifySTRef"))

    def test_positive_pinned_source_defines_exact_binder(self):
        src = spec_source(SPEC)
        self.assertTrue(src.is_file(), src)
        text = src.read_text(encoding="utf-8")
        self.assertIn("module GHC.Internal.Data.STRef (", text)
        self.assertTrue(defines_binder(src, "modifySTRef"))
        self.assertTrue(defines_binder(src, "modifySTRef'"))
        self.assertIn("import GHC.Internal.STRef", text)

    def test_positive_order_and_distinct_neighbours(self):
        # Defining module before the Strict re-exporter that imports it.
        self.assertLess(pos("GHC.Internal.Data.STRef"),
                        pos("GHC.Internal.Data.STRef.Strict"))
        self.assertEqual(closure.CLOSURE_SPECS.count(STRICT_SPEC), 1)
        # Strict is re-export only: it defines no modifySTRef binder.
        self.assertFalse(defines_binder(spec_source(STRICT_SPEC),
                                        "modifySTRef"))
        # The low-level module defines new/read/write, not modify.
        low = closure.PINNED_SOURCE / (
            "libraries/ghc-internal/src/GHC/Internal/STRef.hs")
        self.assertTrue(defines_binder(low, "newSTRef"))
        self.assertNotIn("modifySTRef", low.read_text(encoding="utf-8"))

    def test_positive_canary_exact_binder(self):
        self.assertIn(MARKER, closure.OOT_REQUIRED_CONTENT[UNIT])

    def test_negative_stale_worker_only_document_trips_rebuild(self):
        with tempfile.TemporaryDirectory(prefix="stref185-") as td:
            fresh_unit_dir(Path(td))
            self.assertNotIn(UNIT, closure._stale_batch_units(Path(td)))
            # Stale-but-present: worker reference only, no quoted binder.
            (Path(td) / SPEC[0]).write_text(
                '{"name":"$wmodifySTRef"}\n', encoding="utf-8")
            self.assertIn(UNIT, closure._stale_batch_units(Path(td)))

    def test_negative_missing_document_trips_rebuild(self):
        with tempfile.TemporaryDirectory(prefix="stref185-") as td:
            fresh_unit_dir(Path(td))
            (Path(td) / SPEC[0]).unlink()
            self.assertIn(UNIT, closure._stale_batch_units(Path(td)))

    def test_negative_no_duplicate_filenames_or_modules(self):
        files = [s[0] for s in closure.CLOSURE_SPECS]
        # Module names repeat across units by design (vendored
        # System.FilePath.*); the (unit, module) pair and the
        # emitted filename must each be unique.
        pairs = [(s[1], s[3]) for s in closure.CLOSURE_SPECS]
        self.assertEqual(len(files), len(set(files)))
        self.assertEqual(len(pairs), len(set(pairs)))


if __name__ == "__main__":
    unittest.main()
