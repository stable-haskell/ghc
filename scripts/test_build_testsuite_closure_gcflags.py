#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Behavioral triad for the GHC.RTS.Flags closure rows (T12870g/h, stack004).

Pre-fix: T12870g/h and stack004 refused at link with
``unknown import (base-4.22.0.0, GHC.RTS.Flags, generations/maxStkSize)``
because the defining ``GHC.Internal.RTS.Flags`` module was deferred out
of the closure (``DEFERRED_CLOSURE_MODULES``) and no spec row captured
either module. The symbolic GCFlags lane in production lowering
(backed by getters on ``ghcjvm.rts.RtsFlags``) now materializes only the
``getGCFlags`` peeks; every other RTSFlags getter stays a refused
binding. Regression: the exact defining/facade rows are spec'd, pass
the deferred gate, and carry the ``getGCFlags`` freshness canary.
Positive (+): both rows appear in the unified expected-doc set, in
defining-before-facade order, with the generated-first internal recipe
for the ``.hsc`` defining module and the plain base recipe for the
facade; the Stats-independent rows resolve in the pinned tree.
Negative (-): the GHC.Stats pair stays deferred and offends alone and
paired, and a ghc-9.14-unit RTS.Flags row still offends fail-closed.
Pure spec/gate checks; no compiler is invoked.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import build_testsuite_closure as closure

INTERNAL = ("GHC.Internal.RTS.Flags.jstg.json", "ghc-internal",
            "libraries/ghc-internal/src", "GHC.Internal.RTS.Flags")
FACADE = ("GHC.RTS.Flags.jstg.json", "base-4.22.0.0",
          "libraries/base/src", "GHC.RTS.Flags")
STATS_FACADE = ("base-4.22.0.0", "GHC.Stats")
STATS_INTERNAL = ("ghc-internal", "GHC.Internal.Stats")


class GcFlagsClosureTests(unittest.TestCase):
    def test_regression_t12870_rows_specd_and_gate_clear(self) -> None:
        by_identity = {(s[1], s[3]): s for s in closure.CLOSURE_SPECS}
        self.assertEqual(by_identity[("ghc-internal",
                                      "GHC.Internal.RTS.Flags")], INTERNAL)
        self.assertEqual(by_identity[("base-4.22.0.0",
                                      "GHC.RTS.Flags")], FACADE)
        # Neither identity stays deferred, alone or paired, and the
        # real spec set is clear of the deferred gate.
        self.assertNotIn(("ghc-internal", "GHC.Internal.RTS.Flags"),
                         closure.DEFERRED_CLOSURE_MODULES)
        self.assertNotIn(("base-4.22.0.0", "GHC.RTS.Flags"),
                         closure.DEFERRED_CLOSURE_MODULES)
        self.assertEqual(closure.deferred_closure_offenders([INTERNAL]), [])
        self.assertEqual(closure.deferred_closure_offenders([FACADE]), [])
        self.assertEqual(
            closure.deferred_closure_offenders([INTERNAL, FACADE]), [])
        self.assertEqual(closure.deferred_closure_offenders(), [])
        # Freshness canary: a stale defining document lacking the
        # getGCFlags wrapper binder trips the internal rebuild.
        markers = closure.OOT_REQUIRED_CONTENT["ghc-internal"]
        self.assertIn(("GHC.Internal.RTS.Flags.jstg.json",
                       '"name":"getGCFlags"'), markers)

    def test_positive_unified_docs_and_pinned_sources(self) -> None:
        names = closure.expected_unified_docs(set())
        self.assertIn(INTERNAL[0], names)
        self.assertIn(FACADE[0], names)
        # Defining module precedes its facade in CLOSURE_SPECS.
        files = [s[0] for s in closure.CLOSURE_SPECS]
        self.assertLess(files.index(INTERNAL[0]), files.index(FACADE[0]))
        # No duplicate filenames or module identities (fail closed).
        self.assertEqual(len(files), len(set(files)))
        identities = [(s[1], s[3]) for s in closure.CLOSURE_SPECS]
        self.assertEqual(len(identities), len(set(identities)))
        # Pinned sources resolve: generated-first internal recipe for
        # the .hsc defining module, plain base recipe for the facade.
        internal_root = closure.PINNED_SOURCE / "libraries/ghc-internal/src"
        base_root = closure.PINNED_SOURCE / "libraries/base/src"
        if internal_root.is_dir() and base_root.is_dir():
            self.assertTrue(
                (internal_root / "GHC/Internal/RTS/Flags.hsc").is_file())
            self.assertTrue(
                (base_root / "GHC/RTS/Flags.hs").is_file())
            # The generated-first resolver maps the .hsc defining
            # module to its generated .hs name (materialized by
            # hsc2hs in the oracle build tree at capture time,
            # exactly like System.Environment.Blank).
            src = closure._in_tree_module_source(
                "ghc-internal", internal_root, "GHC.Internal.RTS.Flags")
            self.assertIsNotNone(src)
            self.assertEqual(src.name, "Flags.hs")

    def test_negative_stats_pair_stays_deferred(self) -> None:
        self.assertIn(STATS_FACADE, closure.DEFERRED_CLOSURE_MODULES)
        self.assertIn(STATS_INTERNAL, closure.DEFERRED_CLOSURE_MODULES)
        for identity in (STATS_FACADE, STATS_INTERNAL):
            with self.subTest(identity=identity):
                row = ("x.jstg.json", identity[0], "src", identity[1])
                self.assertEqual(
                    closure.deferred_closure_offenders([row]), [row])
        # Pairing a Stats row with the admitted RTS.Flags rows cannot
        # launder the unsupported Stats ccall lowering.
        stats_row = ("GHC.Stats.jstg.json", "base-4.22.0.0",
                     "libraries/base/src", "GHC.Stats")
        self.assertEqual(
            closure.deferred_closure_offenders(
                [INTERNAL, FACADE, stats_row]), [stats_row])
        # The RTS.Flags modules under the deferred compiler unit
        # still offend fail-closed.
        for module in ("GHC.RTS.Flags", "GHC.Internal.RTS.Flags"):
            with self.subTest(module=module):
                row = (f"ghc-9.14_{module}.jstg.json", "ghc-9.14",
                       "compiler", module)
                self.assertEqual(
                    closure.deferred_closure_offenders([row]), [row])


if __name__ == "__main__":
    main = unittest.main
    main()
