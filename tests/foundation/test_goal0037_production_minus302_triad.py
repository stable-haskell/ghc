#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""minusAddr# keeps a StablePtr carrier and calls Addr.minusCarrier.

T4442 does castStablePtrToPtr `minusPtr` nullPtr. The old arm
checkcast both operands to Addr and invoked Addr.minus(Addr)J, so a
live StablePtr faulted: StableTable$StablePtr cannot be cast to Addr.
The production arm loads both reference operands and calls
Addr.minusCarrier(Ljava/lang/Object;Ljava/lang/Object;)J. Kind, arity
and literal refusals stay. No FFI flag and no synthesized address.
"""
from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LOWER = ROOT / "native-hs/mstg/JvmProductionLower.hs"
CHECK = ROOT / "native-hs/mstg/JvmProductionAddrmathCheck.hs"
STABLE = ROOT / "native-hs/mstg/JvmProductionStableaddrCheck.hs"
DESC = '"(Ljava/lang/Object;Ljava/lang/Object;)J"'
OLD_ARM = (
    'pure (aOps ++ [CCheckCast "ghcjvm/rts/Addr"]\n'
    '            ++ bOps ++ [CCheckCast "ghcjvm/rts/Addr"]\n'
    '            ++ [ CInvokeVirtual "ghcjvm/rts/Addr" "minus"\n'
    '                   "(Lghcjvm/rts/Addr;)J" ])'
)
NEW_ARM = (
    '("minusAddr#", [aArg, bArg]) -> do\n'
    "          aOps <- addrOperand aArg\n"
    "          bOps <- addrOperand bArg\n"
    "          pure (aOps ++ bOps ++\n"
    '            [ CInvokeStatic "ghcjvm/rts/Addr" "minusCarrier"\n'
    f"                {DESC} ])"
)
LOAD = "GenM (\\st -> Right ([CLoadRef slot], st))"


def between(text: str, start: str, end: str) -> str:
    i = text.index(start)
    return text[i:text.index(end, i)]


class Minus302CarrierTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.lower = LOWER.read_text(encoding="utf-8")
        cls.check = CHECK.read_text(encoding="utf-8")
        cls.stable = STABLE.read_text(encoding="utf-8")
        cls.math = between(
            cls.lower, "lowerAddrMath ::",
            "-- Note [Byte-array atomic primops")
        cls.arm = between(cls.math, '("minusAddr#", [aArg, bArg])', '("eqAddr#"')

    def test_regression_stableptr_load_is_not_checkcast(self) -> None:
        # Exact pre-fix arm: two Addr checkcasts then virtual minus(Addr)J.
        self.assertNotIn(OLD_ARM, self.lower)
        self.assertNotIn("CCheckCast", self.arm)
        self.assertNotIn("CInvokeVirtual", self.arm)
        self.assertNotIn('"(Lghcjvm/rts/Addr;)J"', self.arm)
        self.assertNotIn("allowUserFfi", self.arm)
        self.assertNotIn("carrierBits", self.arm)
        self.assertNotIn("CNew", self.arm)
        self.assertNotIn("CGetField", self.arm)
        self.assertNotIn("StablePtr", self.arm)
        self.assertNotIn('"pure"', self.arm)
        # Real reference-param load is aload only, so the object identity
        # reaches minusCarrier. A StablePtr is not rewritten to a word.
        self.assertIn(f"LRParam slot -> {LOAD}", self.lower)
        self.assertIn(f"LRJava slot -> {LOAD}", self.lower)
        self.assertIn("Just _ -> lowerRArg ctx env arg", self.math)
        self.assertNotIn("CCheckCast", between(
            self.lower, "LRParam slot ->", "LRJava slot ->"))

    def test_positive_minus_carrier_invocation(self) -> None:
        self.assertIn(NEW_ARM, self.math)
        self.assertEqual(self.arm.count("addrOperand"), 2)
        self.assertIn("aOps ++ bOps ++", self.arm)
        self.assertIn('CInvokeStatic "ghcjvm/rts/Addr" "minusCarrier"', self.arm)
        self.assertIn(DESC, self.arm)
        # Checked-in lowering verifier expects that same static call.
        call = between(self.check, 'expectCall "minusAddr#" "int"', "expectCall \"remAddr#\"")
        self.assertIn('"minusCarrier"', call)
        self.assertIn(DESC, call)
        self.assertNotIn('"(Lghcjvm/rts/Addr;)J"', call)
        self.assertNotIn('"ghcjvm/rts/Addr", "minus",', self.check)
        # Sibling rows stay on their own entries.
        self.assertIn('CInvokeVirtual "ghcjvm/rts/Addr" "plus"', self.math)
        self.assertIn('CInvokeVirtual "ghcjvm/rts/Addr" "rem"', self.math)

    def test_negative_wrong_kind_and_arity_refuse(self) -> None:
        self.assertIn(
            'checkReps (if name == "plusAddr#" then ["addr"] else ["int"])',
            self.math)
        self.assertIn(
            'refuseGen ("addr-math primop " ++ name ++ " arity: want 2, saw "',
            self.math)
        self.assertIn("must be a variable", self.math)
        self.assertIn("is a closed function value", self.math)
        self.assertIn("is unbound", self.math)
        self.assertIn(
            'LWParam _ -> refuseGen ("reference argument is a word "',
            self.lower)
        self.assertIn(
            'LWExpr _ -> refuseGen ("reference argument is a word "',
            self.lower)
        self.assertIn(
            'expectLeft "minus-word-operand" (run "minusAddr#" "int"',
            self.check)
        self.assertIn('"reference argument is a word"', self.check)
        formal = between(
            self.stable, 'expectLeft "minus-word-formal"', "putStrLn")
        self.assertIn("minusAddr#", formal)
        self.assertIn('"reference argument is a word"', formal)
        self.assertNotIn("allowUserFfi", self.math)
        self.assertNotIn("CNew", self.math)
        self.assertNotIn('"pure"', self.arm)


if __name__ == "__main__":
    unittest.main()
