# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Source and independent-reference preparation for v1.11 non-tail calls.

The installed compiler does not yet have the v1.11 SourceToJar replay adapter
or an entry/resume ownership receipt. These checks bind the original matcher
fixture and three fresh edge programs, and independently calculate their
expected machine-Int results. They are not native-GHC, installed-compiler,
JAR, explicit-stack, or compatibility evidence. The end-to-end selector must
not be added until the production ownership proof is defined and wired.
"""
from __future__ import annotations

import hashlib
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURE_ROOT = ROOT / "native-hs/plan-int-nontail-call/fixtures"
WORD_BITS = 64
WORD_MODULUS = 1 << WORD_BITS
WORD_SIGN = 1 << (WORD_BITS - 1)

# Input pairs and expected rows are independent mathematical reference data,
# not observations captured from either compiler.
CASES = {
    "left-negative": {
        "sha256": "1ad431a2b016ba5b22a9f87cc30e3ab03eb6734dc5df4ef0f0b520109c116fa6",
        "inputs": ((-7, 1), (-42, 17), (-1, -1)),
        "rows": (-5, -24, -1),
    },
    "right-negative": {
        "sha256": "196914d8ffad2d127533df115869d5902b5a2f94f10703c98d4728b23e9f4556",
        "inputs": ((7, -9), (42, -17), (1, -1)),
        "rows": (-1, 26, 1),
    },
    "overflow": {
        "sha256": "09afbba87d0369b0eb38b3bcccb6e311e81cdcc3b342524903e36eb6ac0978f2",
        "inputs": (
            ((1 << 63) - 1, 0),
            (-(1 << 63), -1),
            ((1 << 63) - 1, (1 << 63) - 1),
            (-(1 << 63), -(1 << 63)),
        ),
        "rows": (-(1 << 63), -(1 << 63), -1, 1),
    },
    "input-matrix": {
        "sha256": "61acedd2bbabac53522ca722d76014350bace06f500283717b5d611d0b31ecb4",
        "inputs": (
            (20, 21),
            (7, -9),
            (-7, 9),
            ((1 << 63) - 1, 0),
            (0, (1 << 63) - 1),
            (-(1 << 63), 0),
            (-(1 << 63), -(1 << 63)),
        ),
        "rows": (42, -1, 3, -(1 << 63), -(1 << 63), -(1 << 63) + 1, 1),
    },
}
ORIGINAL_SOURCE_SHA256 = "c331f0d5b423b5c4ecf9e288543e50e147cc2f96d8457b9f5760352c73a02aed"
WORKER_SOURCE = (
    "{-# NOINLINE rawCallee #-}\n"
    "rawCallee :: Int# -> Int#\n"
    "rawCallee y = y +# 1#\n\n"
    "{-# NOINLINE rawCaller #-}\n"
    "rawCaller :: Int# -> Int# -> Int#\n"
    "rawCaller x y = case rawCallee y of r -> x +# r\n"
)


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _wrap_int(value: int) -> int:
    unsigned = value % WORD_MODULUS
    return unsigned - WORD_MODULUS if unsigned >= WORD_SIGN else unsigned


def _reference(x: int, y: int) -> int:
    """Evaluate rawCallee y = y +# 1#; rawCaller x y = x +# result."""
    return _wrap_int(x + _wrap_int(y + 1))


class NonTailSourcePreparation(unittest.TestCase):
    maxDiff = None

    def test_original_single_word_fixture_is_unchanged(self) -> None:
        source = (FIXTURE_ROOT / "single-word/Main.hs").read_bytes()
        self.assertEqual(_sha(source), ORIGINAL_SOURCE_SHA256)
        self.assertIn(WORKER_SOURCE.encode("utf-8"), source)

    def test_fresh_fixtures_keep_the_exact_worker_shape(self) -> None:
        for name, case in CASES.items():
            with self.subTest(case=name):
                source = (FIXTURE_ROOT / name / "Main.hs").read_bytes()
                self.assertEqual(_sha(source), case["sha256"])
                text = source.decode("utf-8", errors="strict")
                self.assertEqual(text.count("{-# NOINLINE rawCallee #-}"), 1)
                self.assertEqual(text.count("{-# NOINLINE rawCaller #-}"), 1)
                self.assertEqual(text.count(WORKER_SOURCE), 1)
                if name == "input-matrix":
                    self.assertIn("emit (I# x, I# y) = print (I# (rawCaller x y))", text)
                    self.assertIn("main = mapM_ emit inputs", text)
                else:
                    for x, y in case["inputs"]:
                        self.assertIn(f"rawCaller {_literal(x)} {_literal(y)}", text)
                    self.assertEqual(text.count("print (I# (rawCaller "), len(case["inputs"]))

    def test_independent_signed_word_reference_vectors(self) -> None:
        for name, case in CASES.items():
            with self.subTest(case=name):
                actual_reference = tuple(_reference(x, y) for x, y in case["inputs"])
                self.assertEqual(actual_reference, case["rows"])
                self.assertTrue(all(-(1 << 63) <= row < (1 << 63) for row in actual_reference))
        self.assertEqual(CASES["left-negative"]["rows"], (-5, -24, -1))
        self.assertEqual(CASES["right-negative"]["rows"], (-1, 26, 1))
        self.assertEqual(CASES["overflow"]["rows"], (-(1 << 63), -(1 << 63), -1, 1))

    def test_input_matrix_fixture_preserves_workers_and_vector_order(self) -> None:
        case = CASES["input-matrix"]
        source = (FIXTURE_ROOT / "input-matrix/Main.hs").read_bytes()
        self.assertEqual(_sha(source), case["sha256"])
        text = source.decode("utf-8", errors="strict")
        self.assertEqual(text.count(WORKER_SOURCE), 1)
        self.assertIn("inputs :: [(Int, Int)]", text)
        vector_positions = [text.index(f"({x}, {y})") for x, y in case["inputs"]]
        self.assertEqual(vector_positions, sorted(vector_positions))
        self.assertEqual(text.count("  , ("), len(case["inputs"]) - 1)
        self.assertIn("main = mapM_ emit inputs", text)


def _literal(value: int) -> str:
    return f"({value}#)" if value < 0 else f"{value}#"


if __name__ == "__main__":
    unittest.main()
