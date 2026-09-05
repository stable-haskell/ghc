#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Drive shipped identity.extract / index_binders / collision_diagnostics."""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import identity  # noqa: E402

ROOT = HERE.parents[2]
DUMPS = ROOT / "patches/ghc/corpus/observed"
CORPUS = ROOT / "oracle/0002/corpus"


class IdentityTests(unittest.TestCase):
    def test_identity_is_module_dot_occ(self) -> None:
        self.assertEqual(identity.identity("C2Data", "size"), "C2Data.size")

    def test_parse_exports_data_dotdot(self) -> None:
        hs = (
            "module C2Data\n  ( T (..)\n  , size\n  ) where\n\n"
            "data T\n  = Nil\n  | One !Int\n  | Cons Int T\n"
        )
        self.assertEqual(
            identity.parse_exports(hs, "C2Data"),
            ["T", "Nil", "One", "Cons", "size"],
        )

    def test_parse_exports_keeps_duplicate_occs(self) -> None:
        hs = "module C1Prim\n  ( addPrim, addPrim\n  ) where\n"
        self.assertEqual(
            identity.parse_exports(hs, "C1Prim"),
            ["addPrim", "addPrim"],
        )

    def test_empty_dumps_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            d = Path(tmp)
            with self.assertRaises(ValueError) as ctx:
                identity.extract(d, d / "nope")
            self.assertIn("EMPTY_INPUT", str(ctx.exception))

    def test_complete_and_dangle(self) -> None:
        exports = ["C1Prim.addPrim", "C2Data.size", "C2Data.T"]
        refs = [("C6Xmod", "C1Prim.addPrim"), ("C6Xmod", "C2Data.size")]
        self.assertEqual(identity.check_complete(exports, refs), [])
        dangling = identity.check_complete(
            exports, refs + [("C6Xmod", "C1Prim.nope")]
        )
        self.assertEqual(dangling, ["C1Prim.nope"])

    def test_index_two_origins_is_collision(self) -> None:
        binders = [
            identity.Binder("C2Data", "size", "export:C2Data.hs"),
            identity.Binder("C2Data", "size", "injected"),
        ]
        id_map = identity.index_binders(binders)
        self.assertEqual(
            id_map["C2Data.size"],
            ["export:C2Data.hs", "injected"],
        )
        diags = identity.collision_diagnostics(id_map)
        self.assertEqual(len(diags), 1)
        self.assertIn("COLLISION identity=C2Data.size", diags[0])
        self.assertIn("export:C2Data.hs", diags[0])
        self.assertIn("injected", diags[0])
        one = identity.index_binders(binders[:1])
        self.assertEqual(identity.collision_diagnostics(one), [])

    def test_extract_second_origin_collides_on_real_dumps(self) -> None:
        if not (DUMPS / "C2Data-stg.txt").is_file():
            self.fail("corpus dumps missing; make -C patches/ghc/corpus dumps")
        extra = [identity.injected_binder("C2Data.size", origin="injected")]
        with self.assertRaises(ValueError) as ctx:
            identity.extract(CORPUS, DUMPS, extra_binders=extra)
        msg = str(ctx.exception)
        self.assertIn("COLLISION identity=C2Data.size", msg)
        self.assertIn("export:C2Data.hs", msg)
        self.assertIn("injected", msg)
        exports, refs = identity.extract(CORPUS, DUMPS)
        self.assertIn("C2Data.size", exports)
        self.assertIn(("C6Xmod", "C2Data.size"), refs)

    def test_render_has_no_path(self) -> None:
        text = identity.render(["C1Prim.addPrim"], [("C6Xmod", "C1Prim.addPrim")])
        self.assertNotIn("/Users/", text)
        self.assertNotIn("worktree", text)
        self.assertIn("export\tC1Prim.addPrim", text)
        self.assertTrue(text.startswith("scheme=module.occ\n"))


if __name__ == "__main__":
    unittest.main()
