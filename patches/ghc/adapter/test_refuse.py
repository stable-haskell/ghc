#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Drive shipped refuse.classify_module / classify_text / classify_all."""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import refuse  # noqa: E402

ROOT = HERE.parents[2]
DUMPS = ROOT / "patches/ghc/corpus/observed"
CORPUS = ROOT / "oracle/0002/corpus"


class RefuseTests(unittest.TestCase):
    def test_c7_refused_with_location_and_form(self) -> None:
        if not (DUMPS / "C7Reject-stg.txt").is_file():
            self.fail("C7Reject dump missing")
        status, msg = refuse.classify_module(CORPUS, DUMPS, "C7Reject")
        self.assertEqual(status, "REFUSE")
        self.assertIn("form=unpackClosure#", msg)
        self.assertIn("C7Reject.hs:15", msg)
        self.assertIn("info-table-pointer-and-raw-closure-payload", msg)
        self.assertNotEqual(msg.strip().lower(), "unsupported")

    def test_six_accepted(self) -> None:
        if not (DUMPS / "C1Prim-stg.txt").is_file():
            self.fail("dumps missing")
        for mod in refuse.ACCEPT_MODULES:
            status, msg = refuse.classify_module(CORPUS, DUMPS, mod)
            self.assertEqual(status, "ACCEPT", msg)
            self.assertEqual(msg, f"ACCEPT module={mod}")

    def test_unknown_form_refused(self) -> None:
        text = (
            "==================== Initial STG: ====================\n"
            "X.f = \\r [x] mysteryPrim# [x];\n"
        )
        hs = Path("fixture/unknown-stg.txt")
        status, msg = refuse.classify_text("UnknownForm", text, hs)
        self.assertEqual(status, "REFUSE")
        self.assertIn("form=mysteryPrim#", msg)
        self.assertIn("unclassified-stg-form", msg)
        self.assertNotIn("unpackClosure", msg)

    def test_empty_dumps_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError) as ctx:
                refuse.classify_all(Path(tmp), Path(tmp) / "nope")
            self.assertIn("EMPTY_INPUT", str(ctx.exception))

    def test_corpus_split(self) -> None:
        if not (DUMPS / "C7Reject-stg.txt").is_file():
            self.fail("dumps missing")
        results = refuse.classify_all(CORPUS, DUMPS)
        by = {m: s for m, s, _ in results}
        for mod in refuse.ACCEPT_MODULES:
            self.assertEqual(by[mod], "ACCEPT")
        self.assertEqual(by["C7Reject"], "REFUSE")


class RefusalEvasionTests(unittest.TestCase):
    """2026-09-06 AC10 review, F1. RED until the predicate stops being a
    same-line alphanumeric regex.

    Each case is a form that reaches raw closure or info-table payload and is
    currently ACCEPTED. The wrapped case needs no adversarial input at all:
    GHC's pretty-printer breaks wide lines by itself.
    """

    HS = Path("oracle/0002/corpus/C1Prim.hs")
    HEAD = "==================== Initial STG: ====================\n"

    def _classify(self, body: str):
        return refuse.classify_text("C1Prim", self.HEAD + body, self.HS)

    def test_line_wrapped_unpackclosure_is_refused(self) -> None:
        status, msg = self._classify("C1Prim.f = \\r [x] unpackClosure#\n    [x];\n")
        self.assertEqual(status, "REFUSE", f"wrapped unpackClosure# accepted: {msg}")

    def test_underscore_primop_is_seen(self) -> None:
        status, msg = self._classify("C1Prim.g = \\r [x] atomicModifyMutVar_# [x];\n")
        self.assertEqual(status, "REFUSE", f"underscore primop invisible: {msg}")

    def test_double_hash_primop_is_seen(self) -> None:
        status, msg = self._classify(
            "C1Prim.h = \\r [x y] reallyUnsafePtrEquality## [x y];\n")
        self.assertEqual(status, "REFUSE", f"double-hash primop invisible: {msg}")


if __name__ == "__main__":
    unittest.main()
