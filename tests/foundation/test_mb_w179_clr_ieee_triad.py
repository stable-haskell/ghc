#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR IEEE-754 bit primops (w179).

Scope (owned file ``native-hs/clr/JstgToCil.hs``): ``decodeDouble_Int64#``,
``decodeFloat_Int#``, ``castDoubleToWord64#`` and ``castWord64ToDouble#``
(see Note [Unboxed Float Transcendentals and Decoding] and Note [IEEE
Bit Casts and Decoders]).

Triad layout (INV-QUAL-007). The kernels are self-authored in-memory
JSTG documents. The probe lowers them, encodes one assembly with a
``Main`` that prints every kernel result, and this test runs it on the
real CoreCLR (``dotnet``), because the CIL simulator has no
``BitConverter`` support:

* regression: every kernel lowers, encodes and passes the PE verifier;
* positive (+): each kernel's ``Int#`` observable (mantissa, exponent,
  raw bits, or a scaled value) equals what the pinned native
  ``ghc -O2`` computes for the same program, run at test time;
* negative (-): infinities, NaN payloads, denormals, signed zeros and
  all-ones bit patterns decode/cast identically to native, and
  wrong-arity applications refuse closed (``primop-arity`` for the decoders,
  ``unknown-primop`` for the casts, which have no dedicated arity check).
"""

from __future__ import annotations

import math
import os
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)
DOTNET_DEFAULT = (
    "/nix/store/4k2a5xkhx8ylrw3gj0lgn5285mkhmz0h-dotnet-sdk-wrapped-10.0.302"
    "/bin/dotnet"
)


def _find(env: str, which: str, default: str) -> str | None:
    for cand in (os.environ.get(env), shutil.which(which), default):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


GHC = _find("PINNED_GHC", "ghc", PINNED_GHC_DEFAULT)
DOTNET = _find("DOTNET", "dotnet", DOTNET_DEFAULT)

# Double inputs by 64-bit pattern so NaN payloads and signed zeros are
# exact on both sides.
def d(v: float) -> int:
    return struct.unpack(">Q", struct.pack(">d", v))[0]


def f(v: float) -> int:
    return struct.unpack(">I", struct.pack(">f", v))[0]


DOUBLES = [
    ("ONE", d(1.0)), ("NEG", d(-1.0)), ("TENTH", d(0.1)),
    ("BIG", d(1.5e300)), ("PI", d(math.pi)), ("NEGSMALL", d(-123456.789)),
    ("MINDEN", 1), ("DEN", d(1e-310)), ("MINNORM", 0x0010000000000000),
    ("MAXDEN", 0x000FFFFFFFFFFFFF), ("ZERO", 0),
    ("NEGZERO", 0x8000000000000000), ("PINF", d(math.inf)),
    ("NINF", d(-math.inf)), ("QNAN", 0x7FF8000000000000),
    ("NANPAYLOAD", 0x7FF8000000001234),
]
FLOATS = [
    ("ONE", f(1.0)), ("NEG", f(-1.0)), ("TENTH", f(0.1)),
    ("BIG", f(3.4e38)), ("PI", f(math.pi)), ("NEGSMALL", f(-123456.789)),
    ("MINDEN", 1), ("DEN", f(1e-40)), ("MINNORM", 0x00800000),
    ("MAXDEN", 0x007FFFFF), ("ZERO", 0), ("NEGZERO", 0x80000000),
    ("PINF", f(math.inf)), ("NINF", f(-math.inf)), ("QNAN", 0x7FC00000),
]
# Word64 patterns for castWord64ToDouble# (observed through the
# round trip and a scaled finite value).
WORDS = [
    ("ONEHALF", 0x3FF8000000000000), ("SNAN", 0x7FF0000000000001),
    ("NEGZERO", 0x8000000000000000), ("PATTERN", 0x123456789ABCDEF0),
    ("ALLONES", 0xFFFFFFFFFFFFFFFF), ("DEN", 0x000000000000ABCD),
]

# kernel = (label, kind, pattern, observable)
KERNELS = []
for nm, bits in DOUBLES:
    KERNELS.append((f"DD-MAN-{nm}", "dman", bits, None))
    KERNELS.append((f"DD-EXP-{nm}", "dexp", bits, None))
    KERNELS.append((f"CAST-D2W-{nm}", "d2w", bits, None))
for nm, bits in FLOATS:
    KERNELS.append((f"DF-MAN-{nm}", "fman", bits, None))
    KERNELS.append((f"DF-EXP-{nm}", "fexp", bits, None))
for nm, bits in WORDS:
    KERNELS.append((f"CAST-W2D-RT-{nm}", "w2d_rt", bits, None))
KERNELS += [
    ("CAST-W2D-VAL-ONEHALF", "w2d_val", 0x3FF8000000000000, None),
    ("CAST-W2D-NAN-FLAG", "w2d_nan", 0x7FF8000000000000, None),
    ("CAST-W2D-NEGZERO-FLAG", "w2d_negzero", 0x8000000000000000, None),
]

SPECIAL = [k[0] for k in KERNELS
           if any(t in k[0] for t in ("PINF", "NINF", "NAN", "NEGZERO",
                                      "SNAN", "ALLONES"))]
DENORMAL = [k[0] for k in KERNELS
            if any(t in k[0] for t in ("MINDEN", "DEN", "MAXDEN"))]


def _i64(w: int) -> str:
    return f"(fromIntegral ({w:#x} :: Word) :: Word64)"


def native_source() -> str:
    """Native reference: every kernel prints ``VAL <label> <int>``."""
    pre = r"""{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Word (Word64 (..), Word32 (..))
import GHC.Float (castWord64ToDouble, castWord32ToFloat)

dbl :: Word64 -> Double
dbl = castWord64ToDouble
{-# NOINLINE dbl #-}

flt :: Word32 -> Float
flt = castWord32ToFloat
{-# NOINLINE flt #-}

dman, dexp, d2w :: Double -> Int
dman (D# x) = case decodeDouble_Int64# x of (# m, _ #) -> I# (int64ToInt# m)
dexp (D# x) = case decodeDouble_Int64# x of (# _, e #) -> I# e
d2w (D# x) = I# (word2Int# (word64ToWord# (castDoubleToWord64# x)))
{-# NOINLINE dman #-}
{-# NOINLINE dexp #-}
{-# NOINLINE d2w #-}

fman, fexp :: Float -> Int
fman (F# x) = case decodeFloat_Int# x of (# m, _ #) -> I# m
fexp (F# x) = case decodeFloat_Int# x of (# _, e #) -> I# e
{-# NOINLINE fman #-}
{-# NOINLINE fexp #-}

w2dRt :: Word64 -> Int
w2dRt (W64# w) =
  I# (word2Int# (word64ToWord# (castDoubleToWord64# (castWord64ToDouble# w))))
{-# NOINLINE w2dRt #-}

w2dVal :: Word64 -> Int
w2dVal (W64# w) = I# (double2Int# (castWord64ToDouble# w *## 1000.0##))
{-# NOINLINE w2dVal #-}

w2dNan :: Word64 -> Int
w2dNan (W64# w) = let r = castWord64ToDouble# w in I# (1# -# (r ==## r))
{-# NOINLINE w2dNan #-}

w2dNegZero :: Word64 -> Int
w2dNegZero (W64# w) =
  let r = castWord64ToDouble# w in I# ((1.0## /## r) <## 0.0##)
{-# NOINLINE w2dNegZero #-}

main :: IO ()
main = do
"""
    lines_ = []
    fn = {"dman": "dman", "dexp": "dexp", "d2w": "d2w", "w2d_rt": "w2dRt",
          "w2d_val": "w2dVal", "w2d_nan": "w2dNan",
          "w2d_negzero": "w2dNegZero"}
    for label, kind, bits, _ in KERNELS:
        if kind in ("fman", "fexp"):
            call = f"{kind} (flt (fromIntegral ({bits:#x} :: Word)))"
        elif kind.startswith("d"):
            call = f"{fn[kind]} (dbl {_i64(bits)})"
        else:
            call = f"{fn[kind]} {_i64(bits)}"
        lines_.append(f'  putStrLn ("VAL {label} " ++ show ({call}))')
    return pre + "\n".join(lines_) + "\n"


def _lit(kind: str, bits: int) -> str:
    if kind in ("fman", "fexp"):
        return f'AstLitArg (FloatBits "{bits:08x}")'
    if kind.startswith("w2d"):
        return f'AstLitArg (NumberLiteral "word64" "{bits}")'
    return f'AstLitArg (DoubleBits "{bits:016x}")'


def probe_kernel(kind: str, bits: int) -> str:
    """Render one kernel as a Haskell ``AstExpr`` builder expression."""
    lit = _lit(kind, bits)
    if kind in ("dman", "dexp"):
        sel = ("[binder 1 \"int64\", binder 2 \"int\"]")
        out = ('(primOp "int64ToInt#" [vr 1])' if kind == "dman"
               else '(primOp "+#" [vr 2, intArg 0])')
        return f'tup2 "decodeDouble_Int64#" [{lit}] {sel} ({out})'
    if kind in ("fman", "fexp"):
        sel = '[binder 1 "int", binder 2 "int"]'
        out = ('(primOp "+#" [vr 1, intArg 0])' if kind == "fman"
               else '(primOp "+#" [vr 2, intArg 0])')
        return f'tup2 "decodeFloat_Int#" [{lit}] {sel} ({out})'
    if kind == "d2w":
        return (f'bindW 1 "castDoubleToWord64#" "word64" [{lit}] '
                f'(primOp "word2Int#" [vr 1])')
    if kind == "w2d_rt":
        return (f'bindD 1 "castWord64ToDouble#" "double" [{lit}] '
                f'(bindW 2 "castDoubleToWord64#" "word64" [vr 1] '
                f'(primOp "word2Int#" [vr 2]))')
    if kind == "w2d_val":
        return (f'bindD 1 "castWord64ToDouble#" "double" [{lit}] '
                f'(bindD 2 "*##" "double" [vr 1, dblArg "{struct.pack(">d", 1000.0).hex()}"] '
                f'(primOp "double2Int#" [vr 2]))')
    if kind == "w2d_nan":
        return (f'bindD 1 "castWord64ToDouble#" "double" [{lit}] '
                f'(bindI 2 "==##" [vr 1, vr 1] (primOp "-#" [intArg 1, vr 2]))')
    # w2d_negzero: -0.0 is the only double equal to 0 with 1/x < 0.
    return (f'bindD 1 "castWord64ToDouble#" "double" [{lit}] '
            f'(bindD 2 "/##" "double" [dblArg "{struct.pack(">d", 1.0).hex()}", vr 1] '
            f'(primOp "<##" [vr 2, dblArg "0000000000000000"]))')


def probe_source() -> str:
    rows = ",\n    ".join(f'("{label}", {probe_kernel(kind, bits)})'
                          for label, kind, bits, _ in KERNELS)
    return PROBE.replace("@@CASES@@", rows)


PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w179 parity probe: CLR IEEE-754 bit primop lowering.
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import CilAst
  ( CallSite (..), CilAssembly (..), CilEntryPoint (..), CilInstr (..)
  , CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..)
  , sysConsole )
import CilDllWriter (writeDll, writeDllAnyCpu, writeRuntimeConfig)
import Jstg.Ast
import JstgToCil (refusalClass)
import qualified JstgToCil as CLR
import PeCliVerifier (verifyDll)

gIdent :: String -> AstIdent
gIdent n = AstIdent BindingEntity (Just "w179") (Just "Parity") "v" n Nothing Nothing

lIdent :: String -> Integer -> AstIdent
lIdent n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)

topBinder :: String -> AstBinder
topBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)

intArg :: Integer -> AstArg
intArg k = AstLitArg (NumberLiteral "int" (show k))

dblArg :: String -> AstArg
dblArg = AstLitArg . DoubleBits

vr :: Integer -> AstArg
vr n = AstVar (lIdent ("x" ++ show n) n)

primOp :: String -> [AstArg] -> AstExpr
primOp name args = AstOp (PrimOp name) args [AstRep "int"] Nothing

binder :: Integer -> String -> AstBinder
binder n rep = AstBinder (lIdent ("x" ++ show n) n) [AstRep rep] Nothing

bindR :: String -> Integer -> String -> String -> [AstArg] -> AstExpr -> AstExpr
bindR rep n op _ args rest =
  AstCase (AstOp (PrimOp op) args [AstRep rep] Nothing) (binder n rep)
    PolyAlt [AstAlt DefaultAlt [] rest]

-- | Bind a pure scalar primop result of the given rep and continue.
bindD :: Integer -> String -> String -> [AstArg] -> AstExpr -> AstExpr
bindD n op rep = bindR rep n op rep

bindW :: Integer -> String -> String -> [AstArg] -> AstExpr -> AstExpr
bindW n op rep = bindR rep n op rep

bindI :: Integer -> String -> [AstArg] -> AstExpr -> AstExpr
bindI n op args rest =
  AstCase (primOp op args) (binder n "int") PolyAlt
    [AstAlt DefaultAlt [] rest]

-- | Two-lane pure primop (@(# a, b #)@) projected into @lanes@.
tup2 :: String -> [AstArg] -> [AstBinder] -> AstExpr -> AstExpr
tup2 op args lanes rest =
  AstCase (AstOp (PrimOp op) args [AstRep "int", AstRep "int"] Nothing)
    (binder 900 "unlifted") (MultiAlt 2) [AstAlt DefaultAlt lanes rest]

kernelDoc :: [(String, AstExpr)] -> AstDoc
kernelDoc ks = AstDoc
  "2.2-draft" "w179" "Parity" []
  [AstBindGroup False
     [AstBind (topBinder n) (rhs e) | (n, e) <- ks]] [] [] []
  where
    rhs e = AstClosure "reentrant" "current" [] [] e (Just [AstRep "int"]) Nothing

cases :: [(String, AstExpr)]
cases =
    [ @@CASES@@
    ]

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

-- | Regression: each kernel lowers, encodes and verifies on its own.
runCase :: (String, AstExpr) -> IO Bool
runCase (label, e) =
  case CLR.lowerDoc (kernelDoc [("w179k", e)]) of
    Left err -> refuse ("lower refused: " ++ err)
    Right asm -> case writeDll asm of
      Left err -> refuse ("encode refused: " ++ err)
      Right dll -> case verifyDll dll of
        Left err -> refuse ("verify refused: " ++ err)
        Right _ -> check ("REGRESSION-LOWERS-" ++ label) True
  where
    refuse msg = hPutStrLn stderr (label ++ " " ++ msg)
      >> check ("REGRESSION-LOWERS-" ++ label) False

-- | Wrong arity must refuse closed under the given class.
refused :: String -> String -> String -> [AstArg] -> IO Bool
refused label cls prim ops =
  case CLR.lowerDoc (kernelDoc [("w179n", AstOp (PrimOp prim) ops [AstRep "int"] Nothing)]) of
    Left err -> do
      let ok = refusalClass err == cls && prim `isInfixOf` err
      if ok then return () else hPutStrLn stderr (label ++ " got: " ++ err)
      check label ok
    Right _ -> check label False

-- | One assembly with every kernel and a @Main@ printing each result.
runnable :: FilePath -> IO Bool
runnable dir =
  case CLR.lowerDoc (kernelDoc [("w179k" ++ show i, e) | (i, (_, e)) <- zip [0 :: Int ..] cases]) of
    Left err -> hPutStrLn stderr ("runnable lower refused: " ++ err) >> return False
    Right asm -> do
      let tys = caTypes asm
          codeDef = last tys
          ref = CilTypeRef Nothing (tdNamespace codeDef) (tdName codeDef)
          wl = CallSite sysConsole "WriteLine" False [] TVoid [TInt64]
          body = concat
            [ [ICall (CallSite ref ("w179k" ++ show i) False [] TInt64 []), ICall wl]
            | (i, _) <- zip [0 :: Int ..] cases ] ++ [IRet]
          mainM = CilMethod "Main" TVoid [("args", TSzArray TString)] True True
            False True [] Nothing body Nothing False
          codeDef' = codeDef { tdMethods = tdMethods codeDef ++ [mainM] }
          asm' = asm { caTypes = init tys ++ [codeDef']
                     , caEntryPoint = Just (CilEntryPoint (tdNamespace codeDef)
                         (tdName codeDef) "Main") }
      case writeDllAnyCpu asm' of
        Left err -> hPutStrLn stderr ("runnable encode refused: " ++ err) >> return False
        Right dll -> case verifyDll dll of
          Left err -> hPutStrLn stderr ("runnable verify refused: " ++ err) >> return False
          Right _ -> do
            BS.writeFile (dir ++ "/w179ieee.dll") dll
            writeFile (dir ++ "/w179ieee.runtimeconfig.json") (writeRuntimeConfig "w179ieee")
            check "RUNNABLE-ASSEMBLY-VERIFIES" True

main :: IO ()
main = do
  args <- getArgs
  rs <- mapM runCase cases
  n1 <- refused "NEGATIVE-DECODED-ARITY-2" "primop-arity" "decodeDouble_Int64#" [intArg 1, intArg 2]
  n2 <- refused "NEGATIVE-DECODEF-ARITY-0" "primop-arity" "decodeFloat_Int#" []
  n3 <- refused "NEGATIVE-CASTD2W-ARITY-2" "unknown-primop" "castDoubleToWord64#" [intArg 1, intArg 2]
  n4 <- refused "NEGATIVE-CASTW2D-ARITY-0" "unknown-primop" "castWord64ToDouble#" []
  r <- case args of
    [dir] -> runnable dir
    _ -> hPutStrLn stderr "usage: probe OUTDIR" >> return False
  if and (rs ++ [n1, n2, n3, n4, r]) then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W179IeeeProbe.hs"
    src.write_text(probe_source())
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w179-ieee-probe"
    build = subprocess.run(
        [GHC, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring", "-package",
         "containers",
         "-inative-hs/clr", "-inative-hs/jstg",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        cwd=ROOT, capture_output=True, text=True, timeout=900,
    )
    return build, binary


def _vals(text: str) -> dict[str, str]:
    """Parse ``VAL <label> <value>`` lines."""
    vals = {}
    for line in text.splitlines():
        parts = line.split()
        if len(parts) == 3 and parts[0] == "VAL":
            vals[parts[1]] = parts[2]
    return vals


def _native_values(tmp: Path) -> dict[str, str]:
    """Run the same kernels through pinned native ``ghc -O2``."""
    assert GHC is not None
    src = tmp / "W179IeeeNative.hs"
    src.write_text(native_source())
    objdir = tmp / "nobj"
    objdir.mkdir()
    binary = tmp / "w179-ieee-native"
    build = subprocess.run(
        [GHC, "-O2", str(src), "-outputdir", str(objdir), "-o",
         str(binary)],
        capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, build.stderr[-4000:]
    out = subprocess.run([str(binary)], capture_output=True, text=True,
                         timeout=60).stdout
    return _vals(out)


class MbW179ClrIeeeTriad(unittest.TestCase):
    """CLR IEEE-754 decode/cast primop triad (native ghc -O2 oracle)."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w179-ieee-"))
        cls.native = _native_values(cls.tmp)
        cls.build, cls.binary = _build_probe(cls.tmp)
        cls.clr: dict[str, str] = {}
        cls.dotnet_run = None
        cls.probe_run = None
        if cls.build.returncode != 0:
            return
        out = cls.tmp / "out"
        out.mkdir()
        cls.probe_run = subprocess.run(
            [str(cls.binary), str(out)], capture_output=True, text=True,
            timeout=300)
        if DOTNET is None or not (out / "w179ieee.dll").is_file():
            return
        env = dict(os.environ,
                   DOTNET_CLI_TELEMETRY_OPTOUT="1", DOTNET_NOLOGO="1",
                   DOTNET_CLI_HOME=str(cls.tmp / "dnhome"),
                   DOTNET_SKIP_FIRST_TIME_EXPERIENCE="1")
        cls.dotnet_run = subprocess.run(
            [DOTNET, str(out / "w179ieee.dll")], capture_output=True,
            text=True, timeout=300, env=env)
        lines = cls.dotnet_run.stdout.split()
        if len(lines) == len(KERNELS):
            cls.clr = {k[0]: v for k, v in zip(KERNELS, lines)}

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def test_probe_builds_strict_clean(self) -> None:
        self.assertEqual(
            self.build.returncode, 0,
            "probe (-Wall -Werror + compat) build failed:\n"
            + self.build.stderr[-4000:])

    def test_probe_runs_green(self) -> None:
        assert self.probe_run is not None
        self.assertEqual(self.probe_run.returncode, 0,
                         "probe failed:\n" + self.probe_run.stdout
                         + self.probe_run.stderr)

    def test_regression_lowers(self) -> None:
        assert self.probe_run is not None
        for label, *_ in KERNELS:
            self.assertIn("PASS REGRESSION-LOWERS-" + label,
                          self.probe_run.stdout)

    def test_runnable_assembly_executes_on_coreclr(self) -> None:
        self.assertIsNotNone(DOTNET, "no dotnet available")
        assert self.dotnet_run is not None
        self.assertEqual(self.dotnet_run.returncode, 0,
                         self.dotnet_run.stdout + self.dotnet_run.stderr)
        self.assertEqual(len(self.clr), len(KERNELS), self.dotnet_run.stdout)

    def test_positive_matches_native_ghc_o2(self) -> None:
        self.assertEqual(len(self.native), len(KERNELS))
        bad = [(label, self.clr.get(label), self.native.get(label))
               for label, *_ in KERNELS
               if self.clr.get(label) != self.native.get(label)]
        self.assertEqual(bad, [], "label, clr, native mismatches")

    def test_negative_special_and_denormal_match_native(self) -> None:
        self.assertGreaterEqual(len(SPECIAL), 20)
        self.assertGreaterEqual(len(DENORMAL), 8)
        for label in SPECIAL + DENORMAL:
            self.assertEqual(self.clr.get(label), self.native.get(label),
                             label)

    def test_native_pins_expected_semantics(self) -> None:
        """Guard the oracle itself (values the lowering must reproduce)."""
        want = {"DD-MAN-ONE": "4503599627370496", "DD-EXP-ONE": "-52",
                "CAST-D2W-ONE": "4607182418800017408",
                "DF-MAN-ONE": "8388608", "DF-EXP-ONE": "-23",
                "CAST-W2D-VAL-ONEHALF": "1500",
                "CAST-W2D-NAN-FLAG": "1", "CAST-W2D-NEGZERO-FLAG": "1"}
        for label, val in want.items():
            self.assertEqual(self.native.get(label), val, label)

    def test_negative_arity_refused(self) -> None:
        assert self.probe_run is not None
        for lab in ("NEGATIVE-DECODED-ARITY-2", "NEGATIVE-DECODEF-ARITY-0",
                    "NEGATIVE-CASTD2W-ARITY-2", "NEGATIVE-CASTW2D-ARITY-0"):
            self.assertIn("PASS " + lab, self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        for pin in ("Note [IEEE Bit Casts and Decoders]",
                    "float2Double (castWord32ToFloat", "0x800000, IOr"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)
        self.assertNotIn("realToFrac (castWord32ToFloat", clr)


if __name__ == "__main__":
    unittest.main()
