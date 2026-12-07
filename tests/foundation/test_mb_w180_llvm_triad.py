# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM float-math + bit-manipulation (w180).

Subject (owned files ``native-hs/llvm/`` only): floating-point math
intrinsics (``sqrtDouble#`` / ``sqrtFloat#`` / ``expDouble#`` /
``expFloat#`` / ``logDouble#`` / ``logFloat#`` / ``**##`` /
``powerFloat#`` / ``negateDouble#`` / ``negateFloat#``, including NaN
self-inequality through the unordered ``FCmpUne`` lane and signed-zero
sign bits through the bitcast lane) and bit-manipulation primops
(``popCnt#`` / ``popCnt32#`` / ``popCnt64#`` / ``clz#`` / ``clz64#`` /
``ctz#`` / ``ctz64#`` / ``byteSwap16#`` / ``byteSwap32#`` /
``byteSwap64#`` / ``byteSwap#``) through ``MstgToLlvmBitcode.hs``
(Notes [Canonical Float Symbolic Primops] and [Canonical
Bit-Manipulation Lowering]).

Triad layout (INV-QUAL-007), on self-authored in-memory JSTG fixtures
(never the canonical kernels, INV-TEST-004):

* regression: every exercised primop keeps its dispatch case and both
  Note anchors stay present, and every scenario still lowers (a lost
  case would fall to the ``unsupported primop:`` catch-all). The NaN
  self-inequality flags re-pin the unordered ``FCmpUne`` lane: under an
  ordered ``fcmp one`` they would evaluate to 0 and the scenario exit
  would miss its expected code;
* positive (+): scenarios lower deterministically, pass
  ``llvm-bcanalyzer`` / ``opt -passes=verify`` / the ``llvm-as``
  roundtrip, carry the expected ``llvm.sqrt`` / ``llvm.exp`` /
  ``llvm.log`` / ``llvm.pow`` / ``llvm.ctpop`` / ``llvm.ctlz`` /
  ``llvm.cttz`` / ``llvm.bswap`` calls, and run differentially against
  pinned native GHC oracles (exact sqrt/exp/log values, NaN, both
  signed zeros, zero-count full-width results, byte-reversed
  constants); one real ``.hs`` leg through the pinned frontend lowers
  and verifies;
* negative (-): wrong arity and missing result reps fail closed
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
    "sqrt_nan": (63, r"call [^\n]*@llvm\.sqrt\.f64"),
    "exp_log": (63, r"call [^\n]*@llvm\.exp\.f64"),
    "bitcount": (63, r"call [^\n]*@llvm\.ctpop\.i64"),
    "bitcount64": (7, r"call [^\n]*@llvm\.cttz\.i64"),
    "byteswap": (63, r"call [^\n]*@llvm\.bswap\.i64"),
}
DISPATCH = (
    '"sqrtDouble#" -> floatIntrinsic "llvm.sqrt.f64" TyDouble',
    '"sqrtFloat#" -> floatIntrinsic "llvm.sqrt.f32" TyFloat',
    '"expDouble#" -> floatIntrinsic "llvm.exp.f64" TyDouble',
    '"logDouble#" -> floatIntrinsic "llvm.log.f64" TyDouble',
    '"**##" -> floatPowIntrinsic "llvm.pow.f64" TyDouble',
    '"powerFloat#" -> floatPowIntrinsic "llvm.pow.f32" TyFloat',
    '"popCnt#" -> popCount 64',
    '"popCnt64#" -> popCount 64',
    '"clz#" -> leadZero 64',
    '"ctz#" -> trailZero 64',
    '"byteSwap16#" -> byteSwap 16',
    '"byteSwap32#" -> byteSwap 32',
    '"byteSwap64#" -> byteSwap 64',
    '"byteSwap#" -> byteSwap 64',
)

_HEADER = bytes_triad._drop_blocks(
    base.PROBE_SRC.split("newArr :: Integer -> AstExpr")[0],
    ("wordRep, word8Rep", "mkSoloIdent, unitZZIdent :: AstIdent",
     "litWord ::", "caseUnboxed ::", "caseState0 ::",
     "caseAddr ::", "voidIdent ::", "voidArg ::"))


def _fixture() -> str:
    return r"""
intRep, wordRep, word32Rep, word64Rep, doubleRep, floatRep :: AstRep
intRep = AstRep "int"
wordRep = AstRep "word"
word32Rep = AstRep "word32"
word64Rep = AstRep "word64"
doubleRep = AstRep "double"
floatRep = AstRep "float"

litWord :: Integer -> AstArg
litWord n = AstLitArg (NumberLiteral "word" (show n))

litW64 :: Integer -> AstArg
litW64 n = AstLitArg (NumberLiteral "word64" (show n))

casePure :: AstRep -> AstExpr -> Integer
         -> (AstArg -> AstExpr) -> AstExpr
casePure rep scrut ord k =
  AstCase scrut (AstBinder d [rep] Nothing)
    (PrimAlt rep) [AstAlt DefaultAlt [] (k (AstVar d))]
  where
    d = localIdent ord "p"

op :: String -> [AstArg] -> [AstRep] -> AstExpr
op name as reps = AstOp (PrimOp name) as reps Nothing

d4, d2, d10, d1024, d1, d0, dNeg1 :: AstArg
d4 = AstLitArg (DoubleBits "4010000000000000")
d2 = AstLitArg (DoubleBits "4000000000000000")
d10 = AstLitArg (DoubleBits "4024000000000000")
d1024 = AstLitArg (DoubleBits "4090000000000000")
d1 = AstLitArg (DoubleBits "3ff0000000000000")
d0 = AstLitArg (DoubleBits "0000000000000000")
dNeg1 = AstLitArg (DoubleBits "bff0000000000000")

f4, f2, f10, f1024, f1, f0, fNeg1 :: AstArg
f4 = AstLitArg (FloatBits "40800000")
f2 = AstLitArg (FloatBits "40000000")
f10 = AstLitArg (FloatBits "41200000")
f1024 = AstLitArg (FloatBits "44800000")
f1 = AstLitArg (FloatBits "3f800000")
f0 = AstLitArg (FloatBits "00000000")
fNeg1 = AstLitArg (FloatBits "bf800000")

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

-- 1 iff unary-double primop nm maps x to want.
dcmp1 :: String -> AstArg -> AstArg -> Integer
      -> (AstArg -> AstExpr) -> AstExpr
dcmp1 nm x want s k =
  casePure doubleRep (op nm [x] [doubleRep]) o $ \v ->
  casePure intRep (op "==##" [v, want] [intRep]) (o + 1) k
  where o = 1000 * s

-- 1 iff unary-float primop nm maps x to want.
fcmp1 :: String -> AstArg -> AstArg -> Integer
      -> (AstArg -> AstExpr) -> AstExpr
fcmp1 nm x want s k =
  casePure floatRep (op nm [x] [floatRep]) o $ \v ->
  casePure intRep (op "eqFloat#" [v, want] [intRep]) (o + 1) k
  where o = 1000 * s

-- 1 iff sqrt(x) differs from itself (NaN).
nanD :: AstArg -> Integer -> (AstArg -> AstExpr) -> AstExpr
nanD x s k =
  casePure doubleRep (op "sqrtDouble#" [x] [doubleRep]) o $ \v ->
  casePure intRep (op "/=##" [v, v] [intRep]) (o + 1) k
  where o = 1000 * s

-- 1 iff sqrtf(x) differs from itself (NaN).
nanF :: AstArg -> Integer -> (AstArg -> AstExpr) -> AstExpr
nanF x s k =
  casePure floatRep (op "sqrtFloat#" [x] [floatRep]) o $ \v ->
  casePure intRep (op "neFloat#" [v, v] [intRep]) (o + 1) k
  where o = 1000 * s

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

-- 1 iff negate(0.0) carries the sign bit (signed zero).
negZeroD :: Integer -> (AstArg -> AstExpr) -> AstExpr
negZeroD s k =
  casePure doubleRep (op "negateDouble#" [d0] [doubleRep]) o $ \v ->
  shiftCmp "castDoubleToWord64#" word64Rep "word64ToWord#" v 63 1 (s + 50) k
  where o = 1000 * s

-- 1 iff negate(0.0f) carries the sign bit (signed zero).
negZeroF :: Integer -> (AstArg -> AstExpr) -> AstExpr
negZeroF s k =
  casePure floatRep (op "negateFloat#" [f0] [floatRep]) o $ \v ->
  shiftCmp "castFloatToWord32#" word32Rep "word32ToWord#" v 31 1 (s + 50) k
  where o = 1000 * s

-- 1 iff (x ** y) == want on Double#.
dpow :: AstArg -> AstArg -> AstArg -> Integer
     -> (AstArg -> AstExpr) -> AstExpr
dpow x y want s k =
  casePure doubleRep (op "**##" [x, y] [doubleRep]) o $ \v ->
  casePure intRep (op "==##" [v, want] [intRep]) (o + 1) k
  where o = 1000 * s

-- 1 iff powerFloat# x y == want on Float#.
fpow :: AstArg -> AstArg -> AstArg -> Integer
     -> (AstArg -> AstExpr) -> AstExpr
fpow x y want s k =
  casePure floatRep (op "powerFloat#" [x, y] [floatRep]) o $ \v ->
  casePure intRep (op "eqFloat#" [v, want] [intRep]) (o + 1) k
  where o = 1000 * s

-- 1 iff word bitop nm maps x to want (result rides Word#).
wcmp :: String -> AstArg -> Integer -> Integer
     -> (AstArg -> AstExpr) -> AstExpr
wcmp nm x want s k =
  casePure wordRep (op nm [x] [wordRep]) o $ \v ->
  casePure intRep (op "word2Int#" [v] [intRep]) (o + 1) $ \i ->
  casePure intRep (op "==#" [i, litInt want] [intRep]) (o + 2) k
  where o = 1000 * s

-- 1 iff byteswap nm maps x to want (compared with eqWord#).
bcmp :: String -> AstArg -> AstArg -> Integer
     -> (AstArg -> AstExpr) -> AstExpr
bcmp nm x want s k =
  casePure wordRep (op nm [x] [wordRep]) o $ \v ->
  casePure intRep (op "eqWord#" [v, want] [intRep]) (o + 1) k
  where o = 1000 * s

-- 1 + 2 + 4 + 8 + 16 + 32 = 63 when every lane is exact.
sqrtNanBody :: AstExpr
sqrtNanBody =
  dcmp1 "sqrtDouble#" d4 d2 1 $ \a ->
  nanD dNeg1 2 $ \b ->
  fcmp1 "sqrtFloat#" f4 f2 3 $ \c ->
  nanF fNeg1 4 $ \d ->
  negZeroD 5 $ \e ->
  negZeroF 6 $ \f ->
  sumW 7 [(1, a), (2, b), (4, c), (8, d), (16, e), (32, f)]

-- 1 + 2 + 4 + 8 + 16 + 32 = 63 when every lane is exact.
expLogBody :: AstExpr
expLogBody =
  dcmp1 "expDouble#" d0 d1 1 $ \a ->
  dcmp1 "logDouble#" d1 d0 2 $ \b ->
  fcmp1 "expFloat#" f0 f1 3 $ \c ->
  fcmp1 "logFloat#" f1 f0 4 $ \d ->
  dpow d2 d10 d1024 5 $ \e ->
  fpow f2 f10 f1024 6 $ \f ->
  sumW 7 [(1, a), (2, b), (4, c), (8, d), (16, e), (32, f)]

-- 1 + 2 + 4 + 8 + 16 + 32 = 63 when every lane is exact.
bitCountBody :: AstExpr
bitCountBody =
  wcmp "popCnt#" (litWord 17361641481138401520) 32 1 $ \a ->
  wcmp "popCnt32#" (litWord 4294967295) 32 2 $ \b ->
  wcmp "clz#" (litWord 1) 63 3 $ \c ->
  wcmp "ctz#" (litWord 24) 3 4 $ \d ->
  wcmp "clz#" (litWord 0) 64 5 $ \e ->
  wcmp "ctz#" (litWord 0) 64 6 $ \f ->
  sumW 7 [(1, a), (2, b), (4, c), (8, d), (16, e), (32, f)]

-- 1 + 2 + 4 = 7 when every lane is exact.
bitCount64Body :: AstExpr
bitCount64Body =
  wcmp "popCnt64#" (litW64 18446744073709551615) 64 1 $ \a ->
  wcmp "clz64#" (litW64 1) 63 2 $ \b ->
  wcmp "ctz64#" (litW64 0) 64 3 $ \c ->
  sumW 4 [(1, a), (2, b), (4, c)]

-- 1 + 2 + 4 + 8 + 16 + 32 = 63 when every lane is exact.
byteSwapBody :: AstExpr
byteSwapBody =
  bcmp "byteSwap16#" (litWord 0x1234) (litWord 0x3412) 1 $ \a ->
  bcmp "byteSwap32#" (litWord 0x12345678) (litWord 0x78563412) 2 $ \b ->
  bcmp "byteSwap64#" (litW64 0x0102030405060708) (litW64 0x0807060504030201) 3 $ \c ->
  bcmp "byteSwap#" (litWord 0x0102030405060708) (litWord 0x0807060504030201) 4 $ \d ->
  bcmp "byteSwap16#" (litWord 0xFF00) (litWord 0x00FF) 5 $ \e ->
  bcmp "byteSwap32#" (litWord 0) (litWord 0) 6 $ \f ->
  sumW 7 [(1, a), (2, b), (4, c), (8, d), (16, e), (32, f)]

badSqrtArity, badExpNoRet, badPopcntArity, badCtzNoRet,
  badBswapArity :: AstExpr
badSqrtArity = op "sqrtDouble#" [] [doubleRep]
badExpNoRet = op "expDouble#" [d1] []
badPopcntArity = op "popCnt#" [litWord 1, litWord 2] [wordRep]
badCtzNoRet = op "ctz#" [litWord 8] []
badBswapArity = op "byteSwap16#" [] [wordRep]

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "sqrt_nan" -> Just (mkMainDoc [intRep] sqrtNanBody)
  "exp_log" -> Just (mkMainDoc [intRep] expLogBody)
  "bitcount" -> Just (mkMainDoc [intRep] bitCountBody)
  "bitcount64" -> Just (mkMainDoc [intRep] bitCount64Body)
  "byteswap" -> Just (mkMainDoc [intRep] byteSwapBody)
  "bad_sqrt_arity" -> Just (mkMainDoc [doubleRep] badSqrtArity)
  "bad_exp_noret" -> Just (mkMainDoc [doubleRep] badExpNoRet)
  "bad_popcnt_arity" -> Just (mkMainDoc [wordRep] badPopcntArity)
  "bad_ctz_noret" -> Just (mkMainDoc [wordRep] badCtzNoRet)
  "bad_bswap_arity" -> Just (mkMainDoc [wordRep] badBswapArity)
  _ -> Nothing
"""


PROBE_SRC = (_HEADER + _fixture() + "\nlowerAndWrite"
             + base.PROBE_SRC.split("\nlowerAndWrite", 1)[1])

ORACLE_HEADER = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
"""

ORACLE_IMPORTS = {
    "sqrt_nan": r"""
import Data.Bits (shiftR)
import GHC.Exts
import GHC.Float (castDoubleToWord64, castFloatToWord32)
import System.Exit (ExitCode (..), exitWith)
""",
    "exp_log": r"""
import GHC.Exts
import System.Exit (ExitCode (..), exitWith)
""",
    "bitcount": r"""
import GHC.Exts
import System.Exit (ExitCode (..), exitWith)
""",
    "bitcount64": r"""
import Data.Bits (countLeadingZeros, countTrailingZeros, popCount)
import Data.Word (Word64)
import System.Exit (ExitCode (..), exitWith)
""",
    "byteswap": r"""
import Data.Word (Word64, byteSwap64)
import GHC.Exts
import System.Exit (ExitCode (..), exitWith)
""",
}

ORACLE_COMMON = r"""
b2i :: Bool -> Int
b2i p = if p then 1 else 0

main :: IO ()
main = do
"""

ORACLES = {
    "sqrt_nan": r"""
  let a = D# (sqrtDouble# 4.0##) == 2.0
      b = D# (sqrtDouble# (negateDouble# 1.0##))
            /= D# (sqrtDouble# (negateDouble# 1.0##))
      c = F# (sqrtFloat# 4.0#) == 2.0
      d = F# (sqrtFloat# (negateFloat# 1.0#))
            /= F# (sqrtFloat# (negateFloat# 1.0#))
      e = castDoubleToWord64 (D# (negateDouble# 0.0##)) `shiftR` 63 == 1
      f = castFloatToWord32 (F# (negateFloat# 0.0#)) `shiftR` 31 == 1
  exitWith (ExitFailure (b2i a + 2 * b2i b + 4 * b2i c + 8 * b2i d
    + 16 * b2i e + 32 * b2i f))
""",
    "exp_log": r"""
  let a = D# (expDouble# 0.0##) == 1.0
      b = D# (logDouble# 1.0##) == 0.0
      c = F# (expFloat# 0.0#) == 1.0
      d = F# (logFloat# 1.0#) == 0.0
      e = (2.0 :: Double) ** 10.0 == 1024.0
      f = (2.0 :: Float) ** 10.0 == 1024.0
  exitWith (ExitFailure (b2i a + 2 * b2i b + 4 * b2i c + 8 * b2i d
    + 16 * b2i e + 32 * b2i f))
""",
    "bitcount": r"""
  let a = I# (word2Int# (popCnt# 0xF0F0F0F0F0F0F0F0##)) == 32
      b = I# (word2Int# (popCnt32# 0xFFFFFFFF##)) == 32
      c = I# (word2Int# (clz# 1##)) == 63
      d = I# (word2Int# (ctz# 24##)) == 3
      e = I# (word2Int# (clz# 0##)) == 64
      f = I# (word2Int# (ctz# 0##)) == 64
  exitWith (ExitFailure (b2i a + 2 * b2i b + 4 * b2i c + 8 * b2i d
    + 16 * b2i e + 32 * b2i f))
""",
    "bitcount64": r"""
  let a = popCount (0xFFFFFFFFFFFFFFFF :: Word64) == 64
      b = countLeadingZeros (1 :: Word64) == 63
      c = countTrailingZeros (0 :: Word64) == 64
  exitWith (ExitFailure (b2i a + 2 * b2i b + 4 * b2i c))
""",
    "byteswap": r"""
  let a = W# (byteSwap16# 0x1234##) == 0x3412
      b = W# (byteSwap32# 0x12345678##) == 0x78563412
      c = byteSwap64 (0x0102030405060708 :: Word64)
            == 0x0807060504030201
      d = W# (byteSwap# 0x0102030405060708##) == 0x0807060504030201
      e = W# (byteSwap16# 0xFF00##) == 0x00FF
      f = W# (byteSwap32# 0##) == 0
  exitWith (ExitFailure (b2i a + 2 * b2i b + 4 * b2i c + 8 * b2i d
    + 16 * b2i e + 32 * b2i f))
""",
}

REAL_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibMath (runMath) where
import GHC.Exts

{-# NOINLINE runMath #-}
runMath :: Double -> Int -> Int
runMath (D# d) (I# n) =
  I# (word2Int# (popCnt# (int2Word# n))
      +# word2Int# (byteSwap16# (int2Word# n))
      +# word2Int# (byteSwap32# (int2Word# n))
      +# double2Int# (sqrtDouble# d)
      +# double2Int# (expDouble# 0.0##)
      +# double2Int# (logDouble# 1.0##))
"""

_PROBE: tuple[str, str] | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    global _PROBE
    if _PROBE is None:
        ghc = find_ghc()
        assert_pinned_ghc(test, ghc)
        work = tempfile.mkdtemp(prefix="mb-w180-llvm-")
        src = Path(work) / "Probe.hs"
        src.write_text(PROBE_SRC, encoding="utf-8")
        outdir = Path(work) / "build"
        outdir.mkdir()
        binary = Path(work) / "probe"
        proc = run_capture(
            [ghc, "-Wall", "-Werror", "-Wcompat",
             "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
             "-Widentities", "-Wredundant-constraints", "-j4",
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
    src.write_text(ORACLE_HEADER + ORACLE_IMPORTS[scenario]
                   + ORACLE_COMMON + ORACLES[scenario], encoding="utf-8")
    obj = work / ("oracle_%s_obj" % scenario)
    obj.mkdir(exist_ok=True)
    exe = work / ("oracle_%s" % scenario)
    proc = run_capture([ghc, "-O2", "-Wall", "-Werror", "-j4",
                        "--make", str(src),
                        "-outputdir", str(obj), "-o", str(exe)],
                       BUILD_TIMEOUT)
    test.assertEqual(proc.returncode, 0, "oracle must build:\n%s"
                     % (proc.stderr or b"").decode()[-2000:])
    return run_capture([str(exe)], RUN_TIMEOUT).returncode


class MathBitsRegressionTest(unittest.TestCase):
    """The lowering stays wired: no scenario falls to the catch-all."""

    def test_dispatch_cases_and_notes_present(self) -> None:
        text = LOWERER.read_text(encoding="utf-8")
        for case in DISPATCH:
            self.assertIn(case, text)
        self.assertIn("Note [Canonical Float Symbolic Primops]", text)
        self.assertIn("Note [Canonical Bit-Manipulation Lowering]", text)

    def test_probes_lower(self) -> None:
        for scenario in SCENARIOS:
            proc, out = run_probe(self, scenario)
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             "%s:\n%s" % (scenario, err[-2000:]))
            self.assertNotIn("unsupported primop", err)
            self.assertTrue((out / "main.bc").is_file())


class MathBitsPositiveTest(unittest.TestCase):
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
        doc = frontend_jstg(self, REAL_SRC, Path(work), "realmath")
        text = doc.read_text(encoding="utf-8")
        for prim in ("sqrtDouble#", "expDouble#", "logDouble#",
                     "popCnt#", "byteSwap16#", "byteSwap32#"):
            self.assertIn(prim, text)
        proc, out = run_lowerfile(self, doc, "realmath")
        self.assertEqual(proc.returncode, 0,
                         (proc.stderr or b"").decode()[-2000:])
        bc = out / "main.bc"
        first = bc.read_bytes()
        _, out2 = run_lowerfile(self, doc, "realmath")
        self.assertEqual(first, (out2 / "main.bc").read_bytes())
        opt = llvm_tool("opt")
        if opt is not None:
            self.assertEqual(run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT).returncode, 0)


class MathBitsNegativeTest(unittest.TestCase):
    """Malformed programs fail closed, deterministically."""

    def check(self, scenario: str, needle: str) -> None:
        errs = []
        for _ in range(2):
            proc, _ = run_probe(self, scenario)
            self.assertEqual(proc.returncode, 1, scenario)
            errs.append((proc.stderr or b"").decode("utf-8", "replace"))
        self.assertIn(needle, errs[0])
        self.assertEqual(errs[0], errs[1])

    def test_sqrt_arity_refuses(self) -> None:
        self.check("bad_sqrt_arity", "sqrtDouble# needs 1 arg")

    def test_exp_without_result_refuses(self) -> None:
        self.check("bad_exp_noret",
                   "primop expDouble# needs one result rep")

    def test_popcnt_arity_refuses(self) -> None:
        self.check("bad_popcnt_arity", "popCnt# needs 1 arg")

    def test_ctz_without_result_refuses(self) -> None:
        self.check("bad_ctz_noret", "primop ctz# needs one result rep")

    def test_bswap_arity_refuses(self) -> None:
        self.check("bad_bswap_arity", "byteSwap16# needs 1 arg")

    def test_unknown_scenario_refuses(self) -> None:
        proc, _ = run_probe(self, "no_such_scenario")
        self.assertEqual(proc.returncode, 2)


if __name__ == "__main__":
    unittest.main()
