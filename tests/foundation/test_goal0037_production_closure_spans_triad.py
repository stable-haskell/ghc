# SPDX-License-Identifier: Apache-2.0
"""Keep ghc-internal source names identical in boot and closure captures."""
import json
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
import build_testsuite_closure as btc


class CaptureSeen(Exception):
    pass


class ClosureSpans(unittest.TestCase):
    def setUp(self):
        self.build = Path(self.enterContext(tempfile.TemporaryDirectory())).resolve()
        self.source = self.build / "source"
        self.gen = self.build / "generated"
        self.relative = Path("libraries/ghc-internal/src")
        self.bound = self.relative / "GHC/Internal/Conc/Bound.hs"
        self.wrapper = self.gen / "GHC/Internal/PrimopWrappers.hs"
        for p in (self.source / self.bound, self.wrapper, self.build / "lib/settings"):
            p.parent.mkdir(parents=True, exist_ok=True)
            p.touch()

    def capture(self):
        specs = [s for s in btc.CLOSURE_SPECS if s[3] in
                 ("GHC.Internal.Conc.Bound", "GHC.Internal.PrimopWrappers")]
        self.assertEqual(len(specs), 2)
        recipe = dict(gen_build=str(self.gen), src_dir=str(self.source / self.relative),
                      gen_include=str(self.gen), src_include=str(self.source),
                      cabal_macros=str(self.gen / "macros.h"), rts_include=str(self.gen))
        for name, value in (("CLOSURE_SPECS", specs), ("OOT_REQUIRED_CONTENT", {}),
                            ("PINNED_SOURCE", self.source)):
            self.enterContext(patch.object(btc, name, value))
        self.enterContext(patch.object(btc, "_ghc_internal_recipe", return_value=recipe))
        self.enterContext(patch.object(btc, "resolve_producer_profile",
                                       return_value=(Path(os.path.relpath(self.build / "lib")), False)))
        with patch.object(btc.subprocess, "run", side_effect=CaptureSeen) as run:
            with self.assertRaises(CaptureSeen):
                btc.ensure_testsuite_closure(build=self.build, backend_driver="exe-ghc",
                                             exe_ghc=Path(sys.executable))
        return run.call_args.args[0], run.call_args.kwargs.get("cwd")

    def test_regression_conc_bound_imports_boot_sync(self):
        args, cwd = self.capture()
        self.assertIn(str(self.bound), args)
        self.assertIn("-i" + str(self.relative), args)
        self.assertEqual(Path(cwd), self.source)

    def test_generated_sources_and_stage_remain_absolute(self):
        args, _ = self.capture()
        self.assertIn(str(self.wrapper), args)
        self.assertLess(args.index("-i" + str(self.gen)), args.index("-i" + str(self.relative)))
        for opt in ("--jstg-out", "--ghc-libdir", "-outputdir"):
            self.assertTrue(Path(args[args.index(opt) + 1]).is_absolute())

    def test_mismatched_conc_sync_interface_is_still_refused(self):
        docs = self.build / "testsuite-closure"
        docs.mkdir()
        dep = "GHC.Internal.Conc.Sync"
        old = "2eb5e7982d7fc9e374e174956995202a"
        new = "ad477b1914a4ef15dc95f64f3d7bbf8e"
        for name, digest, imports in [(dep, new, []),
                                      ("GHC.Internal.Conc.Bound", "f"*32,
                                       [{"module": dep, "hash": old}])]:
            (docs / (name + ".jstg.json")).write_text(json.dumps({
                "module": {"unit": "ghc-internal", "name": name},
                "interface": {"hash": digest, "imports": imports}}))
        self.assertEqual(btc.check_closure_agrees(self.build), [
            f"GHC.Internal.Conc.Bound: compiled against another version of module"
            f" {dep} (records {old}, document has {new})"])
