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


class RefusalPropagationTests(unittest.TestCase):
    """2026-09-06 AC10 review, F3. RED until refusal follows references.

    Modules are classified in isolation. A module that CALLS a refused
    module shows an ordinary application -- `C7Reject.inspect [x]`, no `#` --
    so nothing in the per-module scan can see it, and it is ACCEPTED. The
    refused capability is then reachable from an accepted module, which is
    the thing the refusal exists to prevent.
    """

    def _dumps_with_xmod_calling_reject(self, dest: Path) -> None:
        for src in DUMPS.glob("*-stg.txt"):
            text = src.read_text()
            if src.name == "C6Xmod-stg.txt":
                text += "C6Xmod.viaReject = \\r [x] C7Reject.inspect [x];\n"
            (dest / src.name).write_text(text)

    def _dumps_with_c3_calling_reject(self, dest: Path) -> None:
        """The caller is C3Clos, NOT C6Xmod.

        identity.extract derives refs from C6Xmod's dump ALONE, so a fix that
        consumes only those refs is blind to every other module. The first
        version of this test mutated C6Xmod and passed for that reason.
        """
        for src in DUMPS.glob("*-stg.txt"):
            text = src.read_text()
            if src.name == "C3Clos-stg.txt":
                text += "C3Clos.viaReject = \\r [x] C7Reject.inspect [x];\n"
            (dest / src.name).write_text(text)

    def test_non_c6_module_calling_a_refused_module_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            self._dumps_with_c3_calling_reject(d)
            by = {m: (st, msg) for m, st, msg in refuse.classify_all(CORPUS, d)}
        self.assertEqual(
            by["C3Clos"][0], "REFUSE",
            f"C3Clos reaches refused C7Reject yet: {by['C3Clos'][1]}")

    def test_module_calling_a_refused_module_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            self._dumps_with_xmod_calling_reject(d)
            by = {m: (st, msg) for m, st, msg in refuse.classify_all(CORPUS, d)}
        self.assertEqual(by["C7Reject"][0], "REFUSE")
        self.assertEqual(
            by["C6Xmod"][0], "REFUSE",
            f"C6Xmod reaches refused C7Reject yet: {by['C6Xmod'][1]}")
        self.assertIn("C7Reject", by["C6Xmod"][1])


if __name__ == "__main__":
    unittest.main()
