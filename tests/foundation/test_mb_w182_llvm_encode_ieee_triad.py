# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM IEEE encode lowering (w182).

Subject (owned files ``native-hs/llvm/`` only): the mantissa/exponent
encoding primops ``encodeDouble#`` / ``encodeDouble_Int64#``
(``(Int#/Int64#, Int#) -> Double#``) and ``encodeFloat#``
(``(Int#, Int#) -> Float#``), lowered in ``MstgToLlvmBitcode.hs`` as
``encodeIeee`` (Note [IEEE Encode Lowering]): wrapping abs, one
correctly-rounded ``sitofp``, saturating exponent clamp (like the RTS
``truncExponent``), a single ``@llvm.ldexp.f64`` / ``@llvm.ldexp.f32``
call, and a conditional exact negation. Before this slice the encode
spellings fell to the ``unsupported primop:`` catch-all.

None of these spellings exists in pinned GHC 9.14 ``GHC.Prim`` (the
pinned frontend never emits them; the lanes are compat spellings kept
like the legacy ``plusDouble#`` family), so the ``.hs`` oracle goes
through ``GHC.Float.encodeFloat``. That wrapper agrees with the RTS
helpers ``__int_encodeDouble`` / ``__int_encodeFloat``
(``rts/StgPrimFloat.c``) on every vector below: zero exponents take a
direct-conversion fast path that differs from the helper at exactly
one untested point (``(minBound, 0)``), and the ``Float`` wrapper
double-rounds while the helper rounds once (they agree for every
``|mantissa| <= 2^53``, which covers all ``Float#`` vectors here).

Triad layout (INV-QUAL-007), on self-authored in-memory JSTG fixtures
(never the canonical kernels, INV-TEST-004):

* regression: the encode primops keep their dispatch cases and Note
  anchor, and every scenario still lowers (a lost case would fall to
  the ``unsupported primop:`` catch-all);
* positive (+): scenarios lower deterministically, pass
  ``llvm-bcanalyzer`` / ``opt -passes=verify`` / the ``llvm-as``
  roundtrip, carry ``sitofp`` / ``llvm.ldexp.*``, and run
  differentially against pinned native GHC oracles (zeros, normals,
  denormals, denormal tie-to-even, largest finite, overflow to
  +/-Inf, clamped huge exponents, negative mantissas, ``minBound``
  wrap, float tie-to-even);
* negative (-): wrong arity and wrong result shapes fail closed
  deterministically.

No ``benchmarks/suite`` source is read, no kernel is hand-emitted, and
no test, oracle or gate is weakened (INV-TEST-003, INV-TEST-004).
"""

from __future__ import annotations

import re
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import test_mb_w179_llvm_bytes_triad as bytes_triad  # noqa: E402
import test_mb_w168_llvm_suite35_triad as base  # noqa: E402
from test_mb_w168_llvm_suite35_triad import (  # noqa: E402
    BC_MAGIC, BUILD_TIMEOUT, LOWERER, ROOT, RUN_TIMEOUT,
    assert_pinned_ghc, disassemble, find_ghc, link_and_run_exit,
    llvm_tool, run_capture,
)

# scenario -> (expected exit code, regex its body must match)
SCENARIOS = {
    "encode_double": (255, r"call [^\n]*@llvm\.ldexp\.f64"),
    "encode_float": (255, r"call [^\n]*@llvm\.ldexp\.f32"),
    "encode_double_int64": (255, r"call [^\n]*@llvm\.ldexp\.f64"),
}
DISPATCH = (
    '"encodeDouble#" -> encodeIeee TyDouble "llvm.ldexp.f64"',
    '"encodeDouble_Int64#" -> encodeIeee TyDouble "llvm.ldexp.f64"',
    '"encodeFloat#" -> encodeIeee TyFloat "llvm.ldexp.f32"',
)


def dbits(x: int) -> str:
    return "%016x" % (x & (2 ** 64 - 1))


def fbits(x: int) -> str:
    return "%08x" % (x & (2 ** 32 - 1))


# (mantissa, exponent, IEEE bits) with x = mantissa * 2**exponent.
# Every row below was confirmed against pinned native GHC 9.14
# ``GHC.Float.encodeFloat`` before hardcoding.
DOUBLE_CASES = [
    (0, 0, 0x0000000000000000),                    # +0
    (1, 0, 0x3FF0000000000000),                    # 1.0
    (4503599627370496, -52, 0x3FF0000000000000),   # 1.0, long mantissa
    (1, -1074, 0x0000000000000001),                # min denormal
    (3, -1075, 0x0000000000000002),                # denormal tie-to-even
    (9007199254740991, 971, 0x7FEFFFFFFFFFFFFF),   # max finite
    (9007199254740992, 972, 0x7FF0000000000000),   # overflow -> +Inf
    (-9007199254740993, 0, 0xC340000000000000),    # -2^53, tie-to-even
]
INT64_CASES = [
    (0, 100, 0x0000000000000000),                  # +0, nonzero exponent
    (1, 1024, 0x7FF0000000000000),                 # extreme exponent -> +Inf
    (1, -2147483648, 0x0000000000000000),          # clamped underflow -> +0
    (1, 4294967296, 0x7FF0000000000000),           # beyond-i32 saturates
    (-5, 2147483647, 0xFFF0000000000000),          # clamped overflow, -Inf
    (9223372036854775807, 0, 0x43E0000000000000),  # maxBound -> +2^63
    (-9223372036854775808, 5, 0x4430000000000000), # minBound wraps -> +2^68
    (-1, -1074, 0x8000000000000001),               # -min-denormal
]
FLOAT_CASES = [
    (0, 0, 0x00000000),                            # +0
    (8388608, -23, 0x3F800000),                   # 1.0f
    (1, -149, 0x00000001),                        # min denormal
    (3, -150, 0x00000002),                        # denormal tie-to-even
    (16777215, 104, 0x7F7FFFFF),                  # max finite
    (16777216, 104, 0x7F800000),                  # overflow -> +Inf
    (1, 200, 0x7F800000),                         # extreme exponent -> +Inf
    (-16777217, 0, 0xCB800000),                   # -2^24, tie-to-even
]


_DBL = 'AstLitArg (DoubleBits "%s")'
_FLT = 'AstLitArg (FloatBits "%s")'

_HEADER = bytes_triad._drop_blocks(
    base.PROBE_SRC.split("newArr :: Integer -> AstExpr")[0],
    ("wordRep, word8Rep", "mkSoloIdent, unitZZIdent :: AstIdent",
     "litWord ::", "caseUnboxed ::", "caseState0 ::",
     "caseAddr ::", "voidIdent ::", "voidArg ::"))


def _fixture() -> str:
    # Tables below are (mantissa, exponent, expectedBits).
    def dcase(m: int, e: int, b: int) -> str:
        return '(%s, %d, %d)' % (_DBL % dbits(b), m, e)

    def fcase(m: int, e: int, b: int) -> str:
        return '(%s, %d, %d)' % (_FLT % fbits(b), m, e)

    drows = ",\n  ".join(dcase(*c) for c in DOUBLE_CASES)
    irows = ",\n  ".join(dcase(*c) for c in INT64_CASES)
    frows = ",\n  ".join(fcase(*c) for c in FLOAT_CASES)
    d = lambda b: _DBL % dbits(b)  # noqa: E731
    f = lambda b: _FLT % fbits(b)  # noqa: E731
    return r"""
intRep, doubleRep, floatRep :: AstRep
intRep = AstRep "int"
doubleRep = AstRep "double"
floatRep = AstRep "float"

litInt64 :: Integer -> AstArg
litInt64 n = AstLitArg (NumberLiteral "int64" (show n))

casePure :: AstRep -> AstExpr -> Integer
         -> (AstArg -> AstExpr) -> AstExpr
casePure rep scrut ord k =
  AstCase scrut (AstBinder d [rep] Nothing)
    (PrimAlt rep) [AstAlt DefaultAlt [] (k (AstVar d))]
  where
    d = localIdent ord "p"

op :: String -> [AstArg] -> [AstRep] -> AstExpr
op name as reps = AstOp (PrimOp name) as reps Nothing

-- Each step owns the ordinal block [1000 s, 1000 s + 999].
-- weight * value sum, ordinals from 1000 s upwards.
sumW :: Integer -> [(Integer, AstArg)] -> AstExpr
sumW s = go (1000 * s) (litInt 0)
  where
    go _ acc [] = op "+#" [acc, litInt 0] [intRep]
    go o acc ((w, a) : r) =
      casePure intRep (op "*#" [a, litInt w] [intRep]) o $ \p ->
      casePure intRep (op "+#" [acc, p] [intRep]) (o + 1) $ \t ->
      go (o + 2) t r

-- Encode one (mantissa, exponent) pair and flag 1 iff the result
-- bit-matches the expected literal.
encChkD :: String -> (AstArg, AstArg) -> AstArg -> Integer
        -> (AstArg -> AstExpr) -> AstExpr
encChkD nm (m, e) want s k =
  casePure doubleRep (op nm [m, e] [doubleRep]) o $ \v ->
  casePure intRep (op "==##" [v, want] [intRep]) (o + 1) k
  where o = 1000 * s

encChkF :: String -> (AstArg, AstArg) -> AstArg -> Integer
        -> (AstArg -> AstExpr) -> AstExpr
encChkF nm (m, e) want s k =
  casePure floatRep (op nm [m, e] [floatRep]) o $ \v ->
  casePure intRep (op "eqFloat#" [v, want] [intRep]) (o + 1) k
  where o = 1000 * s

chainD :: String -> (Integer -> AstArg) -> [(AstArg, Integer, Integer)]
       -> Integer -> [(Integer, AstArg)] -> AstExpr
chainD _ _ [] s acc = sumW s (reverse acc)
chainD nm lit ((want, m, e) : cs) s acc =
  encChkD nm (lit m, litInt e) want s $ \flag ->
    chainD nm lit cs (s + 1) ((2 ^ (s - 1), flag) : acc)

chainF :: [(AstArg, Integer, Integer)] -> Integer
       -> [(Integer, AstArg)] -> AstExpr
chainF [] s acc = sumW s (reverse acc)
chainF ((want, m, e) : cs) s acc =
  encChkF "encodeFloat#" (litInt m, litInt e) want s $ \flag ->
    chainF cs (s + 1) ((2 ^ (s - 1), flag) : acc)

encodeDoubleCases :: [(AstArg, Integer, Integer)]
encodeDoubleCases =
  [ %(drows)s
  ]

encodeInt64Cases :: [(AstArg, Integer, Integer)]
encodeInt64Cases =
  [ %(irows)s
  ]

encodeFloatCases :: [(AstArg, Integer, Integer)]
encodeFloatCases =
  [ %(frows)s
  ]

encodeDoubleBody, encodeFloatBody, encodeInt64Body :: AstExpr
encodeDoubleBody = chainD "encodeDouble#" litInt encodeDoubleCases 1 []
encodeFloatBody = chainF encodeFloatCases 1 []
encodeInt64Body = chainD "encodeDouble_Int64#" litInt64 encodeInt64Cases 1 []

badEncodeDoubleArity, badEncodeDoubleRet, badEncodeFloatArity,
  badEncodeInt64Arity, badEncodeFloatRet :: AstExpr
badEncodeDoubleArity = op "encodeDouble#" [%(d1)s] [doubleRep]
badEncodeDoubleRet = op "encodeDouble#" [%(d1)s, litInt 0] []
badEncodeFloatArity =
  op "encodeFloat#" [%(f1)s, litInt 0, litInt 0] [floatRep]
badEncodeInt64Arity =
  op "encodeDouble_Int64#" [%(d1)s, litInt 0, litInt 0] [doubleRep]
badEncodeFloatRet =
  op "encodeFloat#" [%(f1)s, litInt 0] [floatRep, intRep]

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "encode_double" -> Just (mkMainDoc [intRep] encodeDoubleBody)
  "encode_float" -> Just (mkMainDoc [intRep] encodeFloatBody)
  "encode_double_int64" -> Just (mkMainDoc [intRep] encodeInt64Body)
  "bad_encode_double_arity" -> Just (mkMainDoc [intRep] badEncodeDoubleArity)
  "bad_encode_double_ret" -> Just (mkMainDoc [doubleRep] badEncodeDoubleRet)
  "bad_encode_float_arity" -> Just (mkMainDoc [intRep] badEncodeFloatArity)
  "bad_encode_int64_arity" -> Just (mkMainDoc [intRep] badEncodeInt64Arity)
  "bad_encode_float_ret" -> Just (mkMainDoc [intRep] badEncodeFloatRet)
  _ -> Nothing
""" % {
        "d1": d(0x3FF0000000000000), "f1": f(0x3F800000),
        "drows": drows, "irows": irows, "frows": frows,
    }


PROBE_SRC = (_HEADER + _fixture() + "\nlowerAndWrite"
             + base.PROBE_SRC.split("\nlowerAndWrite", 1)[1])

ORACLE_PRELUDE = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Each scenario uses a different subset of the imports.
{-# OPTIONS_GHC -Wno-unused-imports #-}
module Main where
import GHC.Exts
import GHC.Float (encodeFloat, castDoubleToWord64, castFloatToWord32)
import System.Exit (ExitCode (..), exitWith)

b2i :: Bool -> Int
b2i p = if p then 1 else 0

tD :: Integer -> Int -> Integer -> Int -> Int
tD m e want w =
  b2i (toInteger (castDoubleToWord64 (encodeFloat m e :: Double)) == want) * w

tF :: Integer -> Int -> Integer -> Int -> Int
tF m e want w =
  b2i (toInteger (castFloatToWord32 (encodeFloat m e :: Float)) == want) * w

main :: IO ()
main = do
"""


def _oracle_sum(cases, fn: str) -> str:
    terms = " + ".join(
        "%s (%d) (%d) %d (%d)" % (fn, m, e, b, 2 ** i)
        for i, (m, e, b) in enumerate(cases))
    return "\n  exitWith (ExitFailure (%s))\n" % terms


ORACLES = {
    "encode_double": _oracle_sum(DOUBLE_CASES, "tD"),
    "encode_float": _oracle_sum(FLOAT_CASES, "tF"),
    "encode_double_int64": _oracle_sum(INT64_CASES, "tD"),
}

_PROBE: tuple[str, str] | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    global _PROBE
    if _PROBE is None:
        ghc = find_ghc()
        assert_pinned_ghc(test, ghc)
        work = tempfile.mkdtemp(prefix="mb-w182-encode-")
        src = Path(work) / "Probe.hs"
        src.write_text(PROBE_SRC, encoding="utf-8")
        outdir = Path(work) / "build"
        outdir.mkdir()
        binary = Path(work) / "probe"
        proc = run_capture(
            [ghc, "-Wall", "-Werror", "-Wcompat",
             "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
             "-Widentities", "-Wredundant-constraints", "-j2",
             "-inative-hs/llvm", "-inative-hs/jstg", "--make", str(src),
             "-outputdir", str(outdir), "-o", str(binary)],
            BUILD_TIMEOUT, cwd=ROOT)
        test.assertEqual(
            proc.returncode, 0, "probe must build -Wall -Werror clean:\n%s"
            % (proc.stderr or b"").decode("utf-8", "replace")[-3000:])
        _PROBE = (str(binary), work)
    return _PROBE


def run_probe(test: unittest.TestCase, scenario: str):
    binary, work = ensure_probe(test)
    out = Path(work) / scenario
    out.mkdir(exist_ok=True)
    return run_capture([binary, scenario, str(out)], RUN_TIMEOUT), out


def native_exit(test: unittest.TestCase, scenario: str, work: Path) -> int:
    ghc = find_ghc()
    src = work / ("Oracle_%s.hs" % scenario)
    src.write_text(ORACLE_PRELUDE + ORACLES[scenario], encoding="utf-8")
    obj = work / ("oracle_%s_obj" % scenario)
    obj.mkdir(exist_ok=True)
    exe = work / ("oracle_%s" % scenario)
    proc = run_capture([ghc, "-O2", "-Wall", "-Werror", "--make", str(src),
                        "-outputdir", str(obj), "-o", str(exe)],
                       BUILD_TIMEOUT)
    test.assertEqual(proc.returncode, 0, "oracle must build:\n%s"
                     % (proc.stderr or b"").decode()[-2000:])
    return run_capture([str(exe)], RUN_TIMEOUT).returncode


class EncodeRegressionTest(unittest.TestCase):
    """The lowering stays wired: no scenario falls to the catch-all."""

    def test_dispatch_cases_and_note_present(self) -> None:
        text = LOWERER.read_text(encoding="utf-8")
        for case in DISPATCH:
            self.assertIn(case, text)
        self.assertIn("Note [IEEE Encode Lowering]", text)

    def test_probes_lower(self) -> None:
        for scenario in SCENARIOS:
            proc, out = run_probe(self, scenario)
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             "%s:\n%s" % (scenario, err[-2000:]))
            self.assertNotIn("unsupported primop", err)
            self.assertTrue((out / "main.bc").is_file())


class EncodePositiveTest(unittest.TestCase):
    """Valid programs lower, verify, and run like native GHC."""

    def test_deterministic_and_verified(self) -> None:
        bca, opt = llvm_tool("llvm-bcanalyzer"), llvm_tool("opt")
        for scenario in SCENARIOS:
            _, out = run_probe(self, scenario)
            first = (out / "main.bc").read_bytes()
            self.assertTrue(first.startswith(BC_MAGIC), scenario)
            _, out2 = run_probe(self, scenario)
            self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                             "%s emission not deterministic" % scenario)
            if bca is None or opt is None:
                continue
            self.assertEqual(run_capture(
                [bca, str(out / "main.bc")], RUN_TIMEOUT).returncode, 0,
                "%s rejected by llvm-bcanalyzer" % scenario)
            ver = run_capture([opt, "-passes=verify", "-disable-output",
                               str(out / "main.bc")], RUN_TIMEOUT)
            self.assertEqual(ver.returncode, 0, "%s: %s" % (
                scenario, (ver.stderr or b"").decode()[-2000:]))

    def test_llvm_as_roundtrip(self) -> None:
        llvmas = llvm_tool("llvm-as")
        if llvmas is None:
            raise unittest.SkipTest("llvm-as missing")
        for scenario in SCENARIOS:
            _, out = run_probe(self, scenario)
            ll = out / "roundtrip.ll"
            ll.write_text(disassemble(self, out / "main.bc"),
                          encoding="utf-8")
            proc = run_capture([llvmas, str(ll), "-o", str(out / "rt.bc")],
                               RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0, "%s: %s" % (
                scenario, (proc.stderr or b"").decode()[-2000:]))

    def test_disassembly_carries_expected_instructions(self) -> None:
        for scenario, (_, pattern) in SCENARIOS.items():
            _, out = run_probe(self, scenario)
            text = base.main_body(disassemble(self, out / "main.bc"))
            self.assertIsNotNone(text)
            assert text is not None
            self.assertTrue(re.search(pattern, text),
                            "%s must match %s" % (scenario, pattern))
            self.assertIn("sitofp", text,
                          "%s must convert the mantissa" % scenario)

    def test_run_differential_vs_native(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            raise unittest.SkipTest("llc/clang missing")
        for scenario, (want, _) in SCENARIOS.items():
            _, out = run_probe(self, scenario)
            got, _ = link_and_run_exit(self, out / "main.bc", out, scenario)
            oracle = native_exit(self, scenario, out)
            self.assertEqual(oracle, want, "oracle %s" % scenario)
            self.assertEqual(got, oracle, "%s exit %d != native %d"
                             % (scenario, got, oracle))


class EncodeNegativeTest(unittest.TestCase):
    """Malformed programs fail closed, deterministically."""

    def check(self, scenario: str, needle: str) -> None:
        errs = []
        for _ in range(2):
            proc, _ = run_probe(self, scenario)
            self.assertEqual(proc.returncode, 1, scenario)
            errs.append((proc.stderr or b"").decode("utf-8", "replace"))
        self.assertIn(needle, errs[0])
        self.assertEqual(errs[0], errs[1])

    def test_encode_double_arity_refuses(self) -> None:
        self.check("bad_encode_double_arity",
                   "encodeDouble# needs 2 args and 1 result")

    def test_encode_double_without_result_refuses(self) -> None:
        self.check("bad_encode_double_ret",
                   "primop encodeDouble# needs one result rep")

    def test_encode_float_arity_refuses(self) -> None:
        self.check("bad_encode_float_arity",
                   "encodeFloat# needs 2 args and 1 result")

    def test_encode_int64_arity_refuses(self) -> None:
        self.check("bad_encode_int64_arity",
                   "encodeDouble_Int64# needs 2 args and 1 result")

    def test_encode_float_extra_result_refuses(self) -> None:
        self.check("bad_encode_float_ret",
                   "primop encodeFloat# needs one result rep")

    def test_unknown_scenario_refuses(self) -> None:
        proc, _ = run_probe(self, "no_such_scenario")
        self.assertEqual(proc.returncode, 2)


if __name__ == "__main__":
    unittest.main()
