# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM IEEE bitcast + decode lowering (w179).

Subject (owned files ``native-hs/llvm/`` only): the IEEE bit-pattern
re-interpretations ``castDoubleToWord64#`` / ``castWord64ToDouble#`` /
``castFloatToWord32#`` / ``castWord32ToFloat#`` (exact ``bitcast``
lanes) and the new ``decodeDouble_Int64#`` / ``decodeFloat_Int#``
lowering (Note [IEEE Decode Lowering] in ``MstgToLlvmBitcode.hs``).
Before this slice the decode primops fell to the ``unsupported primop:``
catch-all; the bitcasts were lowered but never pinned end to end.

Triad layout (INV-QUAL-007), on self-authored in-memory JSTG fixtures
(never the canonical kernels, INV-TEST-004):

* regression: the decode primops keep their dispatch cases and Note
  anchor, and every scenario still lowers (a lost case would fall to
  the ``unsupported primop:`` catch-all, the pre-fix failure of the
  two decode scenarios);
* positive (+): scenarios lower deterministically, pass
  ``llvm-bcanalyzer`` / ``opt -passes=verify`` / the ``llvm-as``
  roundtrip, carry ``bitcast`` / ``llvm.ctlz``, and run differentially
  against pinned native GHC oracles (normals, both zeros, denormals,
  infinity, largest finite, negative values, NaN bits); one real
  ``.hs`` leg through the pinned frontend lowers and verifies;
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

import test_mb_w168_llvm_suite35_triad as base  # noqa: E402
import test_mb_w179_llvm_bytes_triad as bytes_triad  # noqa: E402
from test_mb_w168_llvm_suite35_triad import (  # noqa: E402
    BC_MAGIC, BUILD_TIMEOUT, LOWERER, ROOT, RUN_TIMEOUT,
    assert_pinned_ghc, disassemble, find_ghc, frontend_bin,
    frontend_jstg, link_and_run_exit, llvm_tool, run_capture,
)

# scenario -> (expected exit code, regex its body must match)
SCENARIOS = {
    "bitcast_double": (63, r"bitcast double [^\n]* to i64"),
    "bitcast_float": (63, r"bitcast float [^\n]* to i32"),
    "decode_double": (255, r"call [^\n]*@llvm\.ctlz\.i64"),
    "decode_float": (255, r"call [^\n]*@llvm\.ctlz\.i32"),
}
DISPATCH = (
    '"decodeDouble_Int64#" -> decodeIeee TyDouble 64 52 1075',
    '"decodeFloat_Int#" -> decodeIeee TyFloat 32 23 150',
    '"castFloatToWord32#" -> floatBitsToWord TyFloat 32',
    '"castWord32ToFloat#" -> wordBitsToFloat TyFloat 32',
    '"castDoubleToWord64#" -> floatBitsToWord TyDouble 64',
    '"castWord64ToDouble#" -> wordBitsToFloat TyDouble 64',
)


def dbits(x: int) -> str:
    return "%016x" % x


def fbits(x: int) -> str:
    return "%08x" % x


# (IEEE bits, mantissa, exponent) per GHC's decodeDouble/decodeFloat.
DOUBLE_CASES = [
    (0x3FF0000000000000, 4503599627370496, -52),          # 1.0
    (0xBFE8000000000000, -6755399441055744, -53),         # -0.75
    (0x0000000000000000, 0, 0),                           # +0
    (0x8000000000000000, 0, 0),                           # -0
    (0x0000000000000001, 4503599627370496, -1126),        # min denormal
    (0x0000000000000003, 6755399441055744, -1125),        # denormal
    (0x7FF0000000000000, 4503599627370496, 972),          # +Inf
    (0x7FEFFFFFFFFFFFFF, 9007199254740991, 971),          # max finite
]
FLOAT_CASES = [
    (0x3F800000, 8388608, -23),                           # 1.0
    (0xBF400000, -12582912, -24),                         # -0.75
    (0x00000000, 0, 0),                                   # +0
    (0x80000000, 0, 0),                                   # -0
    (0x00000001, 8388608, -172),                          # min denormal
    (0x00000003, 12582912, -171),                         # denormal
    (0x7F800000, 8388608, 105),                           # +Inf
    (0x7F7FFFFF, 16777215, 104),                          # max finite
]


_DBL = 'AstLitArg (DoubleBits "%s")'
_FLT = 'AstLitArg (FloatBits "%s")'

_HEADER = bytes_triad._drop_blocks(
    base.PROBE_SRC.split("newArr :: Integer -> AstExpr")[0],
    ("wordRep, word8Rep", "mkSoloIdent, unitZZIdent :: AstIdent",
     "litWord ::", "caseUnboxed ::", "caseState0 ::",
     "caseAddr ::", "voidIdent ::", "voidArg ::"))


def _fixture() -> str:
    def dcase(b: int, m: int, e: int) -> str:
        return '(%s, %d, %d)' % (_DBL % dbits(b), m, e)

    def fcase(b: int, m: int, e: int) -> str:
        return '(%s, %d, %d)' % (_FLT % fbits(b), m, e)

    drows = ",\n  ".join(dcase(*c) for c in DOUBLE_CASES)
    frows = ",\n  ".join(fcase(*c) for c in FLOAT_CASES)
    d = lambda b: _DBL % dbits(b)  # noqa: E731
    f = lambda b: _FLT % fbits(b)  # noqa: E731
    return r"""
intRep, int64Rep, wordRep, word32Rep, word64Rep, doubleRep, floatRep
  :: AstRep
intRep = AstRep "int"
int64Rep = AstRep "int64"
wordRep = AstRep "word"
word32Rep = AstRep "word32"
word64Rep = AstRep "word64"
doubleRep = AstRep "double"
floatRep = AstRep "float"

pairIdent :: AstIdent
pairIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "(#,#)" Nothing Nothing

litWord :: Integer -> AstArg
litWord n = AstLitArg (NumberLiteral "word" (show n))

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

-- Decode one literal and flag 1 iff (mantissa, exponent) match.
decodeChk :: String -> AstRep -> (AstArg, Integer, Integer) -> Integer
          -> (AstArg -> AstExpr) -> AstExpr
decodeChk nm mrep (x, wantM, wantE) s k =
  AstCase (op nm [x] [mrep, intRep]) (AstBinder (localIdent o "ds") [] Nothing)
    (MultiAlt 2)
    [AstAlt (DataAlt pairIdent)
      [ AstBinder (localIdent (o + 1) "m") [mrep] Nothing
      , AstBinder (localIdent (o + 2) "e") [intRep] Nothing ]
      (toInt (AstVar (localIdent (o + 1) "m")))]
  where
    o = 1000 * s
    me = AstVar (localIdent (o + 2) "e")
    toInt m
      | mrep == int64Rep =
          casePure intRep (op "int64ToInt#" [m] [intRep]) (o + 3) rest
      | otherwise = rest m
    rest mi =
      casePure intRep (op "==#" [mi, litInt wantM] [intRep]) (o + 4) $ \a ->
      casePure intRep (op "==#" [me, litInt wantE] [intRep]) (o + 5) $ \b ->
      casePure intRep (op "*#" [a, b] [intRep]) (o + 6) k

chain :: String -> AstRep -> [(AstArg, Integer, Integer)] -> Integer
      -> [(Integer, AstArg)] -> AstExpr
chain _ _ [] s acc = sumW s (reverse acc)
chain nm mrep (c : cs) s acc =
  decodeChk nm mrep c s $ \flag ->
    chain nm mrep cs (s + 1) ((2 ^ (s - 1), flag) : acc)

-- Bit pattern of a literal, shifted right, compared with an Int.
-- bitsOf: cast, narrow to Word#, shift, to Int#, ==# want.
shiftCmp :: String -> AstRep -> String -> AstArg -> Integer -> Integer
         -> Integer -> (AstArg -> AstExpr) -> AstExpr
shiftCmp castNm wrep widenNm x sh want s k =
  casePure wrep (op castNm [x] [wrep]) o $ \w ->
  casePure wordRep (op widenNm [w] [wordRep]) (o + 1) $ \w' ->
  casePure wordRep (op "uncheckedShiftRL#" [w', litInt sh] [wordRep]) (o + 2) $ \r ->
  casePure intRep (op "word2Int#" [r] [intRep]) (o + 3) $ \i ->
  casePure intRep (op "==#" [i, litInt want] [intRep]) (o + 4) k
  where o = 1000 * s

-- 1 iff (castWord64ToDouble# bits) ==## want.
fromBitsD :: Integer -> AstArg -> Integer -> (AstArg -> AstExpr) -> AstExpr
fromBitsD bits want s k =
  casePure word64Rep (op "wordToWord64#" [litWord bits] [word64Rep]) o $ \w ->
  casePure doubleRep (op "castWord64ToDouble#" [w] [doubleRep]) (o + 1) $ \d ->
  casePure intRep (op "==##" [d, want] [intRep]) (o + 2) k
  where o = 1000 * s

fromBitsF :: Integer -> AstArg -> Integer -> (AstArg -> AstExpr) -> AstExpr
fromBitsF bits want s k =
  casePure word32Rep (op "wordToWord32#" [litWord bits] [word32Rep]) o $ \w ->
  casePure floatRep (op "castWord32ToFloat#" [w] [floatRep]) (o + 1) $ \d ->
  casePure intRep (op "eqFloat#" [d, want] [intRep]) (o + 2) k
  where o = 1000 * s

-- castX (castY x) == x, through the bit lane and back.
roundD :: AstArg -> Integer -> (AstArg -> AstExpr) -> AstExpr
roundD x s k =
  casePure word64Rep (op "castDoubleToWord64#" [x] [word64Rep]) o $ \w ->
  casePure doubleRep (op "castWord64ToDouble#" [w] [doubleRep]) (o + 1) $ \d ->
  casePure intRep (op "==##" [d, x] [intRep]) (o + 2) k
  where o = 1000 * s

roundF :: AstArg -> Integer -> (AstArg -> AstExpr) -> AstExpr
roundF x s k =
  casePure word32Rep (op "castFloatToWord32#" [x] [word32Rep]) o $ \w ->
  casePure floatRep (op "castWord32ToFloat#" [w] [floatRep]) (o + 1) $ \d ->
  casePure intRep (op "eqFloat#" [d, x] [intRep]) (o + 2) k
  where o = 1000 * s

-- 1 iff the (NaN-bits) double / float differs from itself.
nanD :: Integer -> Integer -> (AstArg -> AstExpr) -> AstExpr
nanD bits s k =
  casePure word64Rep (op "wordToWord64#" [litWord bits] [word64Rep]) o $ \w ->
  casePure doubleRep (op "castWord64ToDouble#" [w] [doubleRep]) (o + 1) $ \d ->
  casePure intRep (op "/=##" [d, d] [intRep]) (o + 2) k
  where o = 1000 * s

nanF :: Integer -> Integer -> (AstArg -> AstExpr) -> AstExpr
nanF bits s k =
  casePure word32Rep (op "wordToWord32#" [litWord bits] [word32Rep]) o $ \w ->
  casePure floatRep (op "castWord32ToFloat#" [w] [floatRep]) (o + 1) $ \d ->
  casePure intRep (op "neFloat#" [d, d] [intRep]) (o + 2) k
  where o = 1000 * s

-- 1 + 2 + 4 + 8 + 16 + 32 = 63 when every lane is exact.
bitcastDoubleBody :: AstExpr
bitcastDoubleBody =
  shiftCmp "castDoubleToWord64#" word64Rep "word64ToWord#" (%(d1)s) 52 1023 1 $ \a ->
  shiftCmp "castDoubleToWord64#" word64Rep "word64ToWord#" (%(dn0)s) 63 1 2 $ \b ->
  fromBitsD 4611686018427387904 (%(d2)s) 3 $ \c ->
  roundD (%(dm325)s) 4 $ \d ->
  nanD 9221120237041090560 5 $ \e ->
  shiftCmp "castDoubleToWord64#" word64Rep "word64ToWord#" (%(d15)s) 48 16376 6 $ \f ->
  sumW 7 [(1, a), (2, b), (4, c), (8, d), (16, e), (32, f)]

bitcastFloatBody :: AstExpr
bitcastFloatBody =
  shiftCmp "castFloatToWord32#" word32Rep "word32ToWord#" (%(f1)s) 23 127 1 $ \a ->
  shiftCmp "castFloatToWord32#" word32Rep "word32ToWord#" (%(fn0)s) 31 1 2 $ \b ->
  fromBitsF 1073741824 (%(f2)s) 3 $ \c ->
  roundF (%(fm325)s) 4 $ \d ->
  nanF 2143289344 5 $ \e ->
  shiftCmp "castFloatToWord32#" word32Rep "word32ToWord#" (%(f15)s) 16 16320 6 $ \f ->
  sumW 7 [(1, a), (2, b), (4, c), (8, d), (16, e), (32, f)]

decodeDoubleCases :: [(AstArg, Integer, Integer)]
decodeDoubleCases =
  [ %(drows)s
  ]

decodeFloatCases :: [(AstArg, Integer, Integer)]
decodeFloatCases =
  [ %(frows)s
  ]

decodeDoubleBody, decodeFloatBody :: AstExpr
decodeDoubleBody = chain "decodeDouble_Int64#" int64Rep decodeDoubleCases 1 []
decodeFloatBody = chain "decodeFloat_Int#" intRep decodeFloatCases 1 []

badDecodeDoubleArity, badDecodeDoubleRet, badDecodeFloatArity,
  badCastArity, badCastNoRet :: AstExpr
badDecodeDoubleArity = op "decodeDouble_Int64#" [] [int64Rep, intRep]
badDecodeDoubleRet = op "decodeDouble_Int64#" [%(d1)s] [int64Rep]
badDecodeFloatArity =
  op "decodeFloat_Int#" [%(f1)s, %(f1)s] [intRep, intRep]
badCastArity = op "castDoubleToWord64#" [%(d1)s, %(d1)s] [word64Rep]
badCastNoRet = op "castWord32ToFloat#" [litWord 0] []

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "bitcast_double" -> Just (mkMainDoc [intRep] bitcastDoubleBody)
  "bitcast_float" -> Just (mkMainDoc [intRep] bitcastFloatBody)
  "decode_double" -> Just (mkMainDoc [intRep] decodeDoubleBody)
  "decode_float" -> Just (mkMainDoc [intRep] decodeFloatBody)
  "bad_decode_double_arity" -> Just (mkMainDoc [intRep] badDecodeDoubleArity)
  "bad_decode_double_ret" -> Just (mkMainDoc [intRep] badDecodeDoubleRet)
  "bad_decode_float_arity" -> Just (mkMainDoc [intRep] badDecodeFloatArity)
  "bad_cast_arity" -> Just (mkMainDoc [word64Rep] badCastArity)
  "bad_cast_noret" -> Just (mkMainDoc [floatRep] badCastNoRet)
  _ -> Nothing
""" % {
        "d1": d(0x3FF0000000000000), "dn0": d(0x8000000000000000),
        "d2": d(0x4000000000000000), "dm325": d(0xC00A000000000000),
        "d15": d(0x3FF8000000000000),
        "f1": f(0x3F800000), "fn0": f(0x80000000), "f2": f(0x40000000),
        "fm325": f(0xC0500000), "f15": f(0x3FC00000),
        "drows": drows, "frows": frows,
    }


PROBE_SRC = (_HEADER + _fixture() + "\nlowerAndWrite"
             + base.PROBE_SRC.split("\nlowerAndWrite", 1)[1])

ORACLE_PRELUDE = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Each scenario uses a different subset of the imports.
{-# OPTIONS_GHC -Wno-unused-imports #-}
module Main where
import Data.Bits (shiftR)
import GHC.Exts
import GHC.Float (castDoubleToWord64, castFloatToWord32,
                  castWord32ToFloat, castWord64ToDouble)
import System.Exit (ExitCode (..), exitWith)

b2i :: Bool -> Int
b2i p = if p then 1 else 0

{-# NOINLINE rd #-}
rd :: Double -> Double
rd x = x
{-# NOINLINE rf #-}
rf :: Float -> Float
rf x = x

dec :: Word -> Int -> Int -> Int
dec w m e = case rd (castWord64ToDouble (fromIntegral w)) of
  D# d -> case decodeDouble_Int64# d of
    (# m', e' #) -> b2i (I# (int64ToInt# m') == m && I# e' == e)

decf :: Word -> Int -> Int -> Int
decf w m e = case rf (castWord32ToFloat (fromIntegral w)) of
  F# d -> case decodeFloat_Int# d of
    (# m', e' #) -> b2i (I# m' == m && I# e' == e)

main :: IO ()
main = do
"""


def _oracle_decode(fn: str, cases) -> str:
    terms = " + ".join(
        "%d * %s 0x%x (%d) (%d)" % (2 ** i, fn, b, m, e)
        for i, (b, m, e) in enumerate(cases))
    return "\n  exitWith (ExitFailure (%s))\n" % terms


ORACLES = {
    "bitcast_double": r"""
  let a = castDoubleToWord64 (rd 1.0) `shiftR` 52
      b = castDoubleToWord64 (rd (-0.0)) `shiftR` 63
      c = rd (castWord64ToDouble 0x4000000000000000)
      d = castWord64ToDouble (castDoubleToWord64 (rd (-3.25)))
      e = rd (castWord64ToDouble 0x7FF8000000000000)
      f = castDoubleToWord64 (rd 1.5) `shiftR` 48
  exitWith (ExitFailure (b2i (a == 1023) + 2 * b2i (b == 1)
    + 4 * b2i (c == 2) + 8 * b2i (d == -3.25) + 16 * b2i (e /= e)
    + 32 * b2i (f == 16376)))
""",
    "bitcast_float": r"""
  let a = castFloatToWord32 (rf 1.0) `shiftR` 23
      b = castFloatToWord32 (rf (-0.0)) `shiftR` 31
      c = rf (castWord32ToFloat 0x40000000)
      d = castWord32ToFloat (castFloatToWord32 (rf (-3.25)))
      e = rf (castWord32ToFloat 0x7FC00000)
      f = castFloatToWord32 (rf 1.5) `shiftR` 16
  exitWith (ExitFailure (b2i (a == 127) + 2 * b2i (b == 1)
    + 4 * b2i (c == 2) + 8 * b2i (d == -3.25) + 16 * b2i (e /= e)
    + 32 * b2i (f == 16320)))
""",
    "decode_double": _oracle_decode("dec", DOUBLE_CASES),
    "decode_float": _oracle_decode("decf", FLOAT_CASES),
}

REAL_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibDecode (runDecode) where
import GHC.Exts

{-# NOINLINE runDecode #-}
runDecode :: Double -> Float -> Int
runDecode (D# d) (F# f) =
  case decodeDouble_Int64# d of
    (# m, e #) -> case decodeFloat_Int# f of
      (# m2, e2 #) -> I# (int64ToInt# m +# e +# m2 +# e2)
"""

_PROBE: tuple[str, str] | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    global _PROBE
    if _PROBE is None:
        ghc = find_ghc()
        assert_pinned_ghc(test, ghc)
        work = tempfile.mkdtemp(prefix="mb-w179-bitcast-")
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


def run_lowerfile(test: unittest.TestCase, doc: Path, tag: str):
    binary, work = ensure_probe(test)
    out = Path(work) / tag
    out.mkdir(exist_ok=True)
    return run_capture([binary, "lowerfile", str(doc), str(out)],
                       RUN_TIMEOUT), out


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


class BitcastRegressionTest(unittest.TestCase):
    """The lowering stays wired: no scenario falls to the catch-all."""

    def test_dispatch_cases_and_note_present(self) -> None:
        text = LOWERER.read_text(encoding="utf-8")
        for case in DISPATCH:
            self.assertIn(case, text)
        self.assertIn("Note [IEEE Decode Lowering]", text)

    def test_probes_lower(self) -> None:
        for scenario in SCENARIOS:
            proc, out = run_probe(self, scenario)
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             "%s:\n%s" % (scenario, err[-2000:]))
            self.assertNotIn("unsupported primop", err)
            self.assertTrue((out / "main.bc").is_file())


class BitcastPositiveTest(unittest.TestCase):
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

    def test_real_source_lowers_and_verifies(self) -> None:
        if frontend_bin() is None:
            raise unittest.SkipTest("ghc-jvm-frontend missing")
        _, work = ensure_probe(self)
        doc = frontend_jstg(self, REAL_SRC, Path(work), "realdecode")
        text = doc.read_text(encoding="utf-8")
        for prim in ("decodeDouble_Int64#", "decodeFloat_Int#"):
            self.assertIn(prim, text)
        proc, out = run_lowerfile(self, doc, "realdecode")
        self.assertEqual(proc.returncode, 0,
                         (proc.stderr or b"").decode()[-2000:])
        bc = out / "main.bc"
        first = bc.read_bytes()
        _, out2 = run_lowerfile(self, doc, "realdecode")
        self.assertEqual(first, (out2 / "main.bc").read_bytes())
        opt = llvm_tool("opt")
        if opt is not None:
            self.assertEqual(run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT).returncode, 0)


class BitcastNegativeTest(unittest.TestCase):
    """Malformed programs fail closed, deterministically."""

    def check(self, scenario: str, needle: str) -> None:
        errs = []
        for _ in range(2):
            proc, _ = run_probe(self, scenario)
            self.assertEqual(proc.returncode, 1, scenario)
            errs.append((proc.stderr or b"").decode("utf-8", "replace"))
        self.assertIn(needle, errs[0])
        self.assertEqual(errs[0], errs[1])

    def test_decode_double_arity_refuses(self) -> None:
        self.check("bad_decode_double_arity",
                   "decodeDouble_Int64# needs 1 arg and 2 results")

    def test_decode_double_single_result_refuses(self) -> None:
        self.check("bad_decode_double_ret",
                   "decodeDouble_Int64# needs 1 arg and 2 results")

    def test_decode_float_arity_refuses(self) -> None:
        self.check("bad_decode_float_arity",
                   "decodeFloat_Int# needs 1 arg and 2 results")

    def test_cast_arity_refuses(self) -> None:
        self.check("bad_cast_arity", "castDoubleToWord64# needs 1 arg")

    def test_cast_without_result_refuses(self) -> None:
        self.check("bad_cast_noret",
                   "primop castWord32ToFloat# needs one result rep")

    def test_unknown_scenario_refuses(self) -> None:
        proc, _ = run_probe(self, "no_such_scenario")
        self.assertEqual(proc.returncode, 2)


if __name__ == "__main__":
    unittest.main()
