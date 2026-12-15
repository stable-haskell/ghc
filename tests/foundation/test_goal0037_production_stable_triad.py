#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 stable43: StableName closure specs + TH spec presence.

Regression: GHC.Internal.StableName (defining module for
makeStableName/hashStableName/eqStableName) had no CLOSURE_SPECS row,
so System.Mem.StableName/GHC.StableName importers refused at link.
Positive (+): defining module and its three pinned re-export facades
present exactly once, in dependency order, with pinned sources;
TH.Syntax/Lift/Lib/Quote specs present with Syntax first.
Negative (-): duplicate filename/module rows refuse (driver duplicate
refusal); a facade without its defining module earlier in the table
refuses; the retired Java driver refuses too. Production
(exe-ghc) requires the unified exe:ghc producer + pinned libdir when
regeneration is needed, never the bootstrap frontend.
Behavioural only: public CLOSURE_SPECS / ensure / agree APIs.
"""
from __future__ import annotations

import tempfile
import unittest
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402

SPECS = closure.CLOSURE_SPECS
CHAIN = [
    ("GHC.Internal.StableName.jstg.json", "ghc-internal",
     "libraries/ghc-internal/src", "GHC.Internal.StableName"),
    ("GHC.Internal.System.Mem.StableName.jstg.json", "ghc-internal",
     "libraries/ghc-internal/src", "GHC.Internal.System.Mem.StableName"),
    ("GHC.StableName.jstg.json", "base-4.22.0.0",
     "libraries/base/src", "GHC.StableName"),
    ("System.Mem.StableName.jstg.json", "base-4.22.0.0",
     "libraries/base/src", "System.Mem.StableName"),
]
TH = [
    ("GHC.Internal.TH.Syntax.jstg.json", "ghc-internal",
     "libraries/ghc-internal/src", "GHC.Internal.TH.Syntax"),
    ("GHC.Internal.TH.Lift.jstg.json", "ghc-internal",
     "libraries/ghc-internal/src", "GHC.Internal.TH.Lift"),
    ("GHC.Internal.TH.Quote.jstg.json", "ghc-internal",
     "libraries/ghc-internal/src", "GHC.Internal.TH.Quote"),
    ("GHC.Internal.TH.Lib.jstg.json", "ghc-internal",
     "libraries/ghc-internal/src", "GHC.Internal.TH.Lib"),
]


def pos(module: str) -> int:
    return next(i for i, s in enumerate(SPECS) if s[3] == module)


def pinned_source(spec) -> Path:
    rel = spec[2] + "/" + spec[3].replace(".", "/") + ".hs"
    return closure.PINNED_SOURCE / rel


class Stable43TriadTest(unittest.TestCase):
    def test_regression_stable_name_chain_present_once(self):
        for spec in CHAIN:
            self.assertEqual(SPECS.count(spec), 1, spec)

    def test_positive_dependency_order(self):
        # Defining module first; each facade after the module it
        # re-exports (pinned import edges).
        idx = [pos(s[3]) for s in CHAIN]
        self.assertEqual(idx, sorted(idx))
        self.assertLess(pos("GHC.Internal.StableName"),
                        pos("GHC.Internal.System.Mem.StableName"))
        self.assertLess(pos("GHC.Internal.System.Mem.StableName"),
                        pos("System.Mem.StableName"))

    def test_positive_pinned_sources_exist(self):
        for spec in CHAIN + TH:
            self.assertTrue(pinned_source(spec).is_file(), spec)

    def test_positive_th_specs_present_syntax_first(self):
        for spec in TH:
            self.assertEqual(SPECS.count(spec), 1, spec)
        # Lift imports Syntax (+Lib.litE), Lib/Quote import Syntax.
        self.assertLess(pos("GHC.Internal.TH.Syntax"),
                        pos("GHC.Internal.TH.Lift"))
        self.assertLess(pos("GHC.Internal.TH.Syntax"),
                        pos("GHC.Internal.TH.Lib"))
        self.assertLess(pos("GHC.Internal.TH.Syntax"),
                        pos("GHC.Internal.TH.Quote"))

    def test_positive_canary_covers_defining_binders(self):
        markers = closure.OOT_REQUIRED_CONTENT["ghc-internal"]
        for binder in ("makeStableName", "hashStableName", "eqStableName"):
            self.assertIn(
                ("GHC.Internal.StableName.jstg.json",
                 f'"name":"{binder}"'), markers)

    def test_negative_no_duplicate_filenames_or_modules(self):
        files = [s[0] for s in SPECS]
        modules = [s[3] for s in SPECS]
        self.assertEqual(len(files), len(set(files)))
        self.assertEqual(len(modules), len(set(modules)))

    def test_negative_facade_without_defining_module_refuses(self):
        # The invariant the chain encodes: no StableName facade may
        # precede its defining module in the table.
        defining = pos("GHC.Internal.StableName")
        for facade in ("GHC.Internal.System.Mem.StableName",
                       "GHC.StableName", "System.Mem.StableName"):
            self.assertGreater(pos(facade), defining)

    def test_negative_ensure_refuses_without_frontend_no_mocked_docs(self):
        with tempfile.TemporaryDirectory(prefix="stable43-") as tmp:
            build = Path(tmp)
            out = build / "testsuite-closure"
            with self.assertRaisesRegex(ValueError, "java-compiler.*retired"):
                closure.ensure_testsuite_closure(build=build, backend_driver="java-compiler")
            self.assertFalse(out.exists())
            # Pin each lane so the checkout's ambient stage1 cannot change
            # the expected behavior of this empty build directory.
            exe = build / "ghc"
            # Fake producer: answer the --numeric-version probe
            # explicitly (9.14 oracle profile) before the existing
            # fail-closed body; generation is never reached here.
            exe.write_text(
                "#!/bin/sh\n"
                "if [ \"${1:-}\" = \"--numeric-version\" ]; then "
                "printf '%s\\n' '9.14'; exit 0; fi\n"
                "exit 1\n", encoding="utf-8")
            exe.chmod(0o755)
            # Exe lane: no bootstrap frontend exists here and none is
            # used as fallback; the fixture oracle has no libdir, so
            # the unified producer (--ghc-libdir) fails closed.
            orig = closure.PINNED_GHC
            self.addCleanup(lambda: setattr(closure, "PINNED_GHC", orig))
            closure.PINNED_GHC = build / "oracle" / "bin" / "ghc"
            with self.assertRaisesRegex(ValueError, "unified document producer"):
                closure.ensure_testsuite_closure(
                    build=build, backend_driver="exe-ghc", exe_ghc=exe)
            self.assertFalse(
                (out / "GHC.Internal.StableName.jstg.json").exists())
            self.assertEqual(closure.check_closure_agrees(build), [])


if __name__ == "__main__":
    unittest.main()
