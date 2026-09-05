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


class DumpBinderCollisionTests(unittest.TestCase):
    """2026-09-06 AC10 review, F5. RED until dump binders are examined.

    Identities came from the source EXPORT LIST only. Each export was checked
    to APPEAR in its dump, but the dump's own top-level bindings were never
    enumerated, so two distinct top-level bindings sharing a name were not a
    collision. The shipped `identity-collide` control passes only because it
    INJECTS the duplicate origin it then detects -- a control gated on its own
    injected flag, which proves the detector runs, not that it can see a real
    collision.
    """

    def _dumps_with_duplicate_binder(self, dest: Path) -> None:
        for src in DUMPS.glob("*-stg.txt"):
            text = src.read_text()
            if src.name == "C4Rec-stg.txt":
                text += (
                    "C4Rec.go :: GHC.Internal.Types.Int\n"
                    "[GblId] =\n    \\r [x] x;\n"
                    "C4Rec.go :: GHC.Internal.Types.Int\n"
                    "[GblId] =\n    \\r [y] y;\n"
                )
            (dest / src.name).write_text(text)

    def test_duplicate_top_level_binder_is_a_collision(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            self._dumps_with_duplicate_binder(d)
            with self.assertRaises(ValueError) as ctx:
                identity.extract(CORPUS, d)
        self.assertIn("COLLISION", str(ctx.exception))
        self.assertIn("C4Rec.go", str(ctx.exception))

    def test_pinned_corpus_has_no_collision(self) -> None:
        exports, _ = identity.extract(CORPUS, DUMPS)
        self.assertEqual(len(exports), 15)


class CorpusModNotHardcodedTests(unittest.TestCase):
    """Review 3 R8: CORPUS_MOD encoded C[1-7], so a C8 module was invisible.

    Drive the shipped findall surface. A dump that mentions a module whose
    name is outside C[1-7]… must still yield a (mod, occ) pair; MODULES is
    the membership filter, not the regex.
    """

    def test_findall_sees_module_outside_c1_to_c7(self) -> None:
        dump = "C1Prim.via = {} \\r [x] C8Widths.wordPair [x];\n"
        hits = identity.CORPUS_MOD.findall(dump)
        self.assertIn(
            ("C8Widths", "wordPair"),
            hits,
            f"CORPUS_MOD.findall missed C8Widths (outside C[1-7]): {hits!r}",
        )

    def test_findall_still_sees_c1_c7(self) -> None:
        dump = "C6Xmod.use = {} \\r [x] C1Prim.addPrim [x];\n"
        hits = identity.CORPUS_MOD.findall(dump)
        self.assertIn(("C1Prim", "addPrim"), hits)

    def test_pinned_extract_counts(self) -> None:
        exports, refs = identity.extract(CORPUS, DUMPS)
        self.assertEqual(len(exports), 15)
        self.assertEqual(len(refs), 3)


class PreBannerContentTests(unittest.TestCase):
    """Eighth review finding 5, third consumer.

    refuse and bundle were changed to slice at the banner; identity was not,
    so it kept accepting a dump with content prepended before the banner and
    counted its exports. All three now share observe.stg_body.
    """

    def test_prepended_content_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            for src in DUMPS.glob("*-stg.txt"):
                text = src.read_text()
                if src.name == "C1Prim-stg.txt":
                    text = "C1Prim.leak = {} \\r [x] unpackClosure# [x];\n" + text
                (d / src.name).write_text(text)
            with self.assertRaises(ValueError) as ctx:
                identity.extract(CORPUS, d)
        self.assertIn("before the", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
