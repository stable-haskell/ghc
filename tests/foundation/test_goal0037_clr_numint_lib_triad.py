#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal0037 libclr triad (INV-QUAL-007): canonical Num Int at -O0 -> CIL.

Regression: pinned Lib.hs ``x = x + 1`` lowers at -O0 to the class
selector ``GHC.Internal.Num.+ $fNumInt x 1`` and previously refused
with ``unsupported higher-order global ghc-internal...Num.+``.
Positive: all six total $fNumInt ops dispatch on the boxed-Int ABI
(unbox I#/Int64, 64-bit primop lane, rebox as I# via lowerConShape).
Negative: non-canonical dictionaries and fromInteger never enter the
lane; wrong arity / non-Int operand refuse loudly by name.
Source-level triad (no compiler run); the integrated -O0 whole-module
Lib.hs compile + DLL verify + runtime check is the owner's gate."""
from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = (ROOT / "native-hs/clr/JstgToCil.hs").read_text()


def block(start: str, end: str) -> str:
    i = SRC.index(start)
    j = SRC.index(end, i)
    return SRC[i:j]


class NumIntLibTriad(unittest.TestCase):
    def test_regression_lib_plus_one_dispatches_before_refusal(self) -> None:
        guard = SRC.index("numIntOpOfIdent fun")
        refusal = SRC.index("unsupported higher-order global", guard)
        self.assertLess(guard, refusal)
        self.assertIn('numIntIzhKey = "ghc-internal.GHC.Internal.Types.I#"', SRC)
        self.assertIn('"+", 2', SRC)  # Lib.hs: x + 1, two explicit args
        self.assertIn("lowerNumIntApp numOp numArity fun args", SRC)

    def test_positive_all_six_ops_and_boxed_abi(self) -> None:
        ops = block("numIntOpOfIdent ::", "isCanonicalNumIntDictApp")
        for name, arity in [("+", 2), ("-", 2), ("*", 2),
                            ("negate", 1), ("abs", 1), ("signum", 1)]:
            self.assertIn(f'"{name}" -> Just ("{name}", {arity})', ops)
        body = block("isCanonicalNumIntDictApp ::", "lowerExpr expr")
        for instr in ["IAdd", "ISub", "IMul", "INeg", "IClt", "ICgt", "ICeq"]:
            self.assertIn(instr, body)
        self.assertIn("ILdFld conDataX0", body)       # I# cell unbox
        self.assertIn("IUnboxAny TInt64", body)       # Int64 capture unbox
        self.assertIn("lowerConShape numIntIzhKey shape [(TInt64, result)]", body)
        self.assertIn('Ast.repSpelling rep `elem` ["int", "int64"]', body)

    def test_negative_noncanonical_dict_and_frominteger_excluded(self) -> None:
        self.assertIn('Ast.identName ident == "$fNumInt"', SRC)
        self.assertIn('Ast.identModule ident == Just "GHC.Internal.Num"', SRC)
        ops = block("numIntOpOfIdent ::", "isCanonicalNumIntDictApp")
        self.assertNotIn("fromInteger", ops)
        self.assertIn("unsupported Num Int application arity:", SRC)
        self.assertIn("Num Int operation needs a boxed Int, found", SRC)
        self.assertIn("Num Int operation needs the I# constructor shape", SRC)
        self.assertNotIn('"$fNumInt" ->', ops)  # dict is an argument, not an op


if __name__ == "__main__":
    unittest.main()
