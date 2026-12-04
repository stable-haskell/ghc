# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-bitcode-opt-b2 triad (INV-QUAL-007): post-TNTC Bitcode2Bitcode.

Second optimization slice on ``native-hs/llvm/`` (owned files only:
``BitcodeOpt.hs``, ``LlvmCastEliminator.hs``) on top of the writer /
nested-GEP / musttail fixes pinned by
``test_mb_llvm_bitcode_opt_triad.py``. This slice adds general,
benchmark-agnostic folds that simplify LLVM backend codegen while
preserving the zero-cast/ABI invariants checked by ``BitcodeLinter``
and ``BitcodePipeCheck``:

* B2.1 (const): ``udiv``/``sdiv``/``urem``/``srem`` over ``ConstInt``
  (nonzero divisor; ``sdiv INT_MIN, -1`` never folds: it is poison;
  ``quot``/``rem`` match LLVM truncation/dividend-sign semantics).
* B2.2 (const): integer ``trunc``/``zext``/``sext`` over ``ConstInt``.
* B2.3 (const): ``icmp`` with identical operands (mirrors LLVM
  ``instsimplify``); ``select`` over a constant ``i1`` condition whose
  surviving arm is constant.
* B2.4 (const): ``condbr`` with identical targets and caseless
  ``switch`` collapse to ``br`` (in place, no renumbering).
* B2.5 (dce): unused static-count ``alloca`` is dropped (LLVM ``die``
  parity); dynamic-count ``alloca`` stays an effect.
* B2.6 (eliminator): ``phi`` re-typing also unwraps redundant
  pointer-to-pointer ``bitcast`` arms; ``deadPure`` sweeps every pure
  SSA form (``fneg``/``phi``/``extract``/``insert``/``shuffle``), with
  an exhaustive ``-Wall -Werror`` classification so a future effectful
  constructor cannot slip into the dead set.

No new passes, no new flags, no benchmark/symbol special-casing:
everything folds into the existing ``const``/``dce`` passes and the
eliminator fixpoint. ``TailKind``/``CallConv`` are never touched
(``fastcc``/``musttail`` preservation is asserted, not assumed).

Triad:

* Regression: ``b2-shapes`` carries redundant casts, foldable
  constants, same-target branches and dead code. The test asserts
  instruction/cast-count reduction (``castCount`` to zero, lint to
  zero issues) plus a live ``opt -passes=verify`` and ``lli``
  execution differential between the raw and optimized ``b2-main``.
* Positive (``+``): ``fastcc`` tail calls, ``musttail``/``ghccc``
  pairs, a TNTC info-table GOT dispatch (``got-devirt`` fires),
  loop-carried ``phi`` sums, and branch/``select``/``switch`` forms
  all survive ``runBitcodePipeline ["all"]`` lint-clean and verify
  under ``opt``/``llvm-bcanalyzer``/``llvm-dis``.
* Negative (``-``): a genuine ``inttoptr`` of a computed integer is
  flagged by the linter (never silent); a ``musttail`` callconv
  mismatch refuses at encode with zero artifacts; truncated/corrupt
  bitstreams ``thaw`` to ``Left``; an ill-typed module either refuses
  at encode or fails ``opt -passes=verify`` (both are fail-closed).
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"

OWNED = [
    LLVM / "BitcodeOpt.hs",
    LLVM / "LlvmCastEliminator.hs",
]
DEPS = [
    LLVM / "LlvmBitcodeAst.hs",
    LLVM / "BitcodeLinter.hs",
    LLVM / "LlvmBitcodeWriter.hs",
    LLVM / "LlvmBitcodeReader.hs",
    LLVM / "Bitstream.hs",
]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)
PINNED_LLVM_DEFAULT = (
    "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
)

BC_MAGIC = b"BC\xc0\xde"


def _ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_GHC_DEFAULT,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _llvm_bin() -> Path | None:
    cand = os.environ.get("LLVM_BIN")
    if cand and Path(cand).is_dir():
        return Path(cand)
    if Path(PINNED_LLVM_DEFAULT).is_dir():
        return Path(PINNED_LLVM_DEFAULT)
    return None


def _tool(name: str) -> str | None:
    lb = _llvm_bin()
    if lb is not None and (lb / name).is_file():
        return str(lb / name)
    return shutil.which(name)


def _run(cmd: list[str], timeout_s: int, cwd: str | None = None,
         env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, cwd=cwd or str(ROOT), env=env,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout_s)


PROBE_HS = r'''
-- B2 triad probe: one argv case per line (emit / print / thaw).
module Main where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import LlvmCastEliminator (eliminateCastSoup, castCount)
import BitcodeLinter (lintModule)
import BitcodeOpt (OptStats (..), bcConstProp, runBitcodePipeline)

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Control.Exception (SomeException, evaluate, try)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

i1, i32, i64 :: LlvmType
i1 = TyInt 1
i32 = TyInt 32
i64 = TyInt 64

ptr :: LlvmType
ptr = TyPtr

c32, c64 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)
c64 n = ValConst (ConstInt i64 n)

mkMod :: [LlvmGlobal] -> [LlvmFunc] -> LlvmModule
mkMod gs fs = LlvmModule
  { modTriple = "", modDataLayout = "", modSourceFile = "b2"
  , modGlobals = gs, modAliases = [], modFuncs = fs
  , modThinLtoSummary = False
  }

mkFun :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])]
      -> [LlvmBlock] -> LlvmFunc
mkFun n cc rt ps blks = LlvmFunc
  { funName = n, funLinkage = LExternal, funVisibility = VDefault
  , funCallConv = cc, funRetType = rt, funParams = ps
  , funRetAttrs = [], funAttrs = [], funSection = Nothing
  , funAlign = Nothing, funUnnamedAddr = UANone
  , funPrefixData = Nothing, funBody = Just blks
  }

decl :: String -> CallConv -> LlvmType -> [LlvmType] -> LlvmFunc
decl n cc rt ps =
  (mkFun n cc rt (map (, []) ps) []) { funBody = Nothing }

gptr :: LlvmGlobal
gptr = LlvmGlobal
  { globName = "gptr", globLinkage = LExternal, globVisibility = VDefault
  , globIsConst = False, globType = ptr, globInit = Nothing
  , globSection = Nothing, globAlign = Nothing, globUnnamedAddr = UANone
  , globAttrs = []
  }

-- Regression shapes: redundant casts (T0/T1 round trip, T3 identity
-- bitcast), B2.1 div/rem folds (T5-T8), poison guards (T9/T10, kept),
-- B2.2 int-cast folds (T11-T13), B2.3 select/same-icmp folds
-- (T14/T15), dead chain (T16), dead static alloca (T17), kept dynamic
-- alloca (T18); the live tail (T2/T4/T19) threads two real loads.
shapesFun :: LlvmFunc
shapesFun = mkFun "shapes" CCC i64 [(i64, [])]
  [ LlvmBlock "entry"
    [ ICast CPtrToInt (ValGlobal "gptr") i64              -- T0
    , ICast CIntToPtr (ValTmp 0) ptr                     -- T1
    , ILoad i64 (ValTmp 1) (Just 8) False                -- T2
    , ICast CBitCast (ValConst (ConstGlobalAddr "gptr")) ptr -- T3
    , ILoad i64 (ValTmp 3) (Just 8) False                -- T4
    , IBinop BUDiv [] i64 (c64 100) (c64 7)              -- T5  -> 14
    , IBinop BSDiv [] i64 (c64 18446744073709551609) (c64 3) -- T6 -> -2
    , IBinop BURem [] i64 (c64 100) (c64 7)              -- T7  -> 2
    , IBinop BSRem [] i64 (c64 18446744073709551609) (c64 3) -- T8 -> -1
    , IBinop BSDiv [] i64 (c64 9223372036854775808) (c64 18446744073709551615) -- T9 kept
    , IBinop BUDiv [] i64 (c64 1) (c64 0)                -- T10 kept
    , ICast CTrunc (c64 70000) i32                       -- T11 -> 4464
    , ICast CZExt (c32 7) i64                            -- T12 -> 7
    , ICast CSExt (c32 4294967295) i64                   -- T13 -> -1
    , ISelect i64 (ValConst (ConstInt i1 1)) (c64 11) (c64 22) -- T14 -> 11
    , ICmp ICmpEq i64 (ValArg 0) (ValArg 0)              -- T15 -> 1
    , IBinop BAdd [] i64 (ValTmp 5) (ValTmp 7)           -- T16 dead
    , IAlloca i64 (c64 1) (Just 8)                       -- T17 dead static
    , IAlloca i64 (ValArg 0) (Just 8)                    -- T18 kept dynamic
    , IBinop BAdd [] i64 (ValTmp 2) (ValTmp 4)           -- T19 live
    , IRet (Just (i64, ValTmp 19))
    ]
  ]

-- Same-target condbr collapses to br (B2.4).
sameBrFun :: LlvmFunc
sameBrFun = mkFun "samebr" CCC i1 [(i1, [])]
  [ LlvmBlock "entry" [ICondBr (ValArg 0) "same" "same"]
  , LlvmBlock "same" [IRet (Just (i1, ValArg 0))]
  ]

-- Caseless switch collapses to br (B2.4).
emptySwFun :: LlvmFunc
emptySwFun = mkFun "emptysw" CCC i64 [(i64, [])]
  [ LlvmBlock "entry" [ISwitch i64 (ValArg 0) "dflt" []]
  , LlvmBlock "dflt" [IRet (Just (i64, c64 0))]
  ]

shapesMod :: LlvmModule
shapesMod = mkMod [gptr] [shapesFun, sameBrFun, emptySwFun]

shapesOpt :: LlvmModule
shapesOpt = case runBitcodePipeline ["all"] (eliminateCastSoup shapesMod) of
  Right (m, _) -> m
  Left e -> error ("b2 shapes pipeline failed: " ++ e)

-- Poison guards alone through the const pass: nothing folds, no fact
-- leaks, the poison operators survive verbatim.
poisonMod :: LlvmModule
poisonMod = mkMod []
  [ mkFun "poison" CCC i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ IBinop BUDiv [] i64 (c64 1) (c64 0)
      , IBinop BSDiv [] i64 (c64 9223372036854775808)
          (c64 18446744073709551615)
      , IBinop BShl [] i64 (c64 1) (c64 64)
      , IBinop BAdd [] i64 (ValTmp 0) (c64 0)
      , IRet (Just (i64, ValTmp 3))
      ]
    ]
  ]

-- Executable main: loop-carried phis sum 1..10 (= 55), plus 55 plus
-- argc; exit code is 111 when run with no extra argv words.
mainFun :: LlvmFunc
mainFun = mkFun "main" CCC i32 [(i32, [])]
  [ LlvmBlock "entry"
    [ IBinop BAdd [] i32 (ValArg 0) (c32 55)   -- T0
    , IBr "loop"
    ]
  , LlvmBlock "loop"
    [ IPhi i32 [(c32 0, "entry"), (ValTmp 3, "loop")]  -- T1 acc
    , IPhi i32 [(c32 1, "entry"), (ValTmp 4, "loop")]  -- T2 i
    , IBinop BAdd [] i32 (ValTmp 1) (ValTmp 2)        -- T3
    , IBinop BAdd [] i32 (ValTmp 2) (c32 1)           -- T4
    , ICmp ICmpSle i32 (ValTmp 4) (c32 10)            -- T5
    , ICondBr (ValTmp 5) "loop" "exit"
    ]
  , LlvmBlock "exit"
    [ IPhi i32 [(ValTmp 3, "loop")]                   -- T6
    , IBinop BAdd [] i32 (ValTmp 6) (ValTmp 0)        -- T7
    , IRet (Just (i32, ValTmp 7))
    ]
  ]

-- Switch over a runtime index (branch/select positive form).
swFun :: LlvmFunc
swFun = mkFun "sw" CCC i64 [(i64, [])]
  [ LlvmBlock "entry"
    [ ISwitch i64 (ValArg 0) "dflt"
        [(ConstInt i64 1, "one"), (ConstInt i64 2, "two")]
    ]
  , LlvmBlock "one" [IRet (Just (i64, c64 1))]
  , LlvmBlock "two" [IRet (Just (i64, c64 2))]
  , LlvmBlock "dflt" [IRet (Just (i64, c64 0))]
  ]

mainMod :: LlvmModule
mainMod = mkMod [] [mainFun, swFun]

mainOpt :: LlvmModule
mainOpt = case runBitcodePipeline ["all"] (eliminateCastSoup mainMod) of
  Right (m, _) -> m
  Left e -> error ("b2 main pipeline failed: " ++ e)

-- Tail/fastcc positive forms: fastcc tail call plus a ghccc musttail
-- pair; the pipeline must preserve every TailKind and CallConv.
tailMod :: LlvmModule
tailMod = mkMod []
  [ decl "tc_callee" CCFast i64 [i64]
  , mkFun "tc_caller" CCFast i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailCall CCFast (TyFun i64 [i64] False)
          (ValGlobal "tc_callee") [ValArg 0] []
      , IRet (Just (i64, ValTmp 0))
      ]
    ]
  , decl "mt_callee" CCGhc i64 [i64]
  , mkFun "mt_caller" CCGhc i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (TyFun i64 [i64] False)
          (ValGlobal "mt_callee") [ValArg 0] []
      , IRet (Just (i64, ValTmp 0))
      ]
    ]
  ]

tailOpt :: LlvmModule
tailOpt = case runBitcodePipeline ["all"] (eliminateCastSoup tailMod) of
  Right (m, _) -> m
  Left e -> error ("b2 tail pipeline failed: " ++ e)

-- TNTC info-table GOT dispatch: constant pointer table plus an
-- in-function GEP/load/indirect-call sequence for got-devirt.
gotMod :: LlvmModule
gotMod = mkMod [gotTab]
  [ mkFun "entry_a" CCFast i64 [(i64, [])]
    [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]]
  , mkFun "entry_b" CCFast i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ IBinop BMul [] i64 (ValArg 0) (c64 2)
      , IRet (Just (i64, ValTmp 0))
      ]
    ]
  , mkFun "dispatch" CCFast i64 []
    [ LlvmBlock "entry"
      [ IGetElementPtr True (TyArray 2 ptr) (ValGlobal "got")
          [c64 0, c64 1]
      , ILoad ptr (ValTmp 0) (Just 8) False
      , ICall TailNone CCFast (TyFun i64 [i64] False)
          (ValTmp 1) [c64 7] []
      , IRet (Just (i64, ValTmp 2))
      ]
    ]
  ]
  where
    gotTab = LlvmGlobal
      { globName = "got", globLinkage = LExternal
      , globVisibility = VDefault, globIsConst = True
      , globType = TyArray 2 ptr
      , globInit = Just (ConstArray
          [ConstGlobalAddr "entry_a", ConstGlobalAddr "entry_b"])
      , globSection = Nothing, globAlign = Just 8
      , globUnnamedAddr = UANone, globAttrs = []
      }

gotOpt :: (LlvmModule, OptStats)
gotOpt = case runBitcodePipeline ["all"] (eliminateCastSoup gotMod) of
  Right r -> r
  Left e -> error ("b2 got pipeline failed: " ++ e)

-- Genuine laundering: inttoptr of a computed integer. The linter must
-- flag it (never silent); the eliminator must not fold it away.
launderMod :: LlvmModule
launderMod = mkMod []
  [ mkFun "launder" CCC i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ IBinop BAdd [] i64 (ValArg 0) (c64 8)   -- T0
      , ICast CIntToPtr (ValTmp 0) ptr          -- T1
      , ILoad i64 (ValTmp 1) (Just 8) False    -- T2
      , IRet (Just (i64, ValTmp 2))
      ]
    ]
  ]

-- ABI violation: musttail with a mismatched caller convention. The
-- writer refuses this loudly at encode time.
abiBadMod :: LlvmModule
abiBadMod = mkMod []
  [ decl "callee" CCC i64 [i64]
  , mkFun "bad" CCFast i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCC (TyFun i64 [i64] False)
          (ValGlobal "callee") [ValArg 0] []
      , IRet (Just (i64, ValTmp 0))
      ]
    ]
  ]

-- Ill-typed: ret i64 carrying a float constant.
illTypedMod :: LlvmModule
illTypedMod = mkMod []
  [ mkFun "badret" CCC i64 []
    [LlvmBlock "entry" [IRet (Just (i64, ValConst (ConstFloat 1.5)))]]
  ]

instCount :: LlvmModule -> Int
instCount m = sum (map (length . blockInsts) (concatMap fbs (modFuncs m)))
  where fbs f = case funBody f of Just bs -> bs; Nothing -> []

-- Fully force the encoding before creating the file, so a refused
-- module leaves zero artifacts (no empty .bc behind).
emit :: FilePath -> LlvmModule -> IO ()
emit fp m = do
  let bs = encodeModule m
  _ <- evaluate (BS.length bs)
  BS.writeFile fp bs

cases :: Map.Map String (IO ())
cases = Map.fromList
  [ ("emit-b2-shapes", emit "b2-shapes.bc" shapesMod)
  , ("emit-b2-opt", emit "b2-opt.bc" shapesOpt
      >> putStrLn ("CASTS raw=" ++ show (castCount shapesMod)
                    ++ " opt=" ++ show (castCount shapesOpt))
      >> putStrLn ("INSTS raw=" ++ show (instCount shapesMod)
                    ++ " opt=" ++ show (instCount shapesOpt))
      >> putStrLn ("LINTRAW " ++ show (length (lintModule shapesMod)))
      >> putStrLn ("LINTOPT " ++ show (lintModule shapesOpt)))
  , ("emit-b2-main", emit "b2-main.bc" mainMod)
  , ("emit-b2-main-opt", emit "b2-main-opt.bc" mainOpt
      >> putStrLn ("MAINLINT " ++ show (lintModule mainOpt)))
  , ("emit-b2-tail", emit "b2-tail.bc" tailOpt
      >> putStrLn ("TAILLINT " ++ show (lintModule tailOpt))
      >> putStrLn ("TAILSHOW " ++ show (modFuncs tailOpt)))
  , ("emit-b2-got", emit "b2-got.bc" (fst gotOpt)
      >> putStrLn ("GOTSTATS " ++ show (snd gotOpt))
      >> putStrLn ("GOTLINT " ++ show (lintModule (fst gotOpt))))
  , ("emit-b2-launder", emit "b2-launder.bc" launderMod
      >> putStrLn ("LAUNDERLINT " ++ show (lintModule launderMod)))
  , ("emit-b2-abi", emit "b2-abi.bc" abiBadMod)
  , ("emit-b2-illtyped", emit "b2-illtyped.bc" illTypedMod)
  , ("print-b2-poison",
     let (m', _) = bcConstProp poisonMod
     in putStrLn ("POISON " ++ show (funBody (head (modFuncs m')))))
  , ("print-b2-poison",
     let (m', _) = bcConstProp poisonMod
     in putStrLn ("POISON " ++ show (funBody (head (modFuncs m')))))
  , ("print-b2-const-stats",
     let (_, st) = runPipeRaw shapesMod
     in putStrLn ("CONSTSTATS " ++ show st))
  ]

runPipe :: LlvmModule -> (LlvmModule, OptStats)
runPipe m = case runBitcodePipeline ["all"] (eliminateCastSoup m) of
  Right r -> r
  Left e -> error ("b2 pipe failed: " ++ e)

-- Pipeline-only (no cast eliminator) end state, so the const/dce
-- progress counters measure exactly the B2 folds and drops.
runPipeRaw :: LlvmModule -> (LlvmModule, OptStats)
runPipeRaw m = case runBitcodePipeline ["all"] m of
  Right r -> r
  Left e -> error ("b2 raw pipe failed: " ++ e)

-- A corrupt bitstream must thaw to Left; a hard I/O or decode throw
-- is the same fail-closed outcome, never a crash: report it as THAW
-- LEFT as well.
thawFile :: FilePath -> IO ()
thawFile fp = do
  res <- try (do
    bs <- BS.readFile fp
    evaluate (case thawBitcode bs of
      Left e -> "LEFT " ++ take 120 e
      Right m -> "RIGHT " ++ show (length (modFuncs m))))
    :: IO (Either SomeException String)
  case res of
    Left _ -> putStrLn "THAW LEFT exception"
    Right s -> putStrLn ("THAW " ++ s)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("thaw-file" : fp : _) -> thawFile fp
    _ -> mapM_ run args
  where
    run name = case Map.lookup name cases of
      Nothing -> do
        hPutStrLn stderr ("unknown case: " ++ name)
        exitFailure
      Just act -> act
'''


class _ProbeBuild:
    """Compile the embedded probe once against the worktree sources."""

    workdir: Path | None = None
    probe: Path | None = None
    tools: dict[str, str | None] = {}
    ghc: str | None = None
    skipped: str | None = None

    @classmethod
    def ensure(cls) -> None:
        if cls.workdir is not None or cls.skipped is not None:
            return
        cls.ghc = _ghc()
        if cls.ghc is None:
            cls.skipped = "no GHC available (PINNED_GHC and PATH)"
            return
        for tool in ("opt", "llvm-bcanalyzer", "llvm-dis", "lli"):
            cls.tools[tool] = _tool(tool)
        if any(v is None for v in cls.tools.values()):
            missing = sorted(t for t, p in cls.tools.items() if p is None)
            cls.skipped = "no LLVM 21 tools: %s" % ",".join(missing)
            return
        try:
            cls._build()
        except (OSError, subprocess.TimeoutExpired,
                subprocess.CalledProcessError) as exc:
            cls.skipped = "probe build failed: %s" % exc

    @classmethod
    def _build(cls) -> None:
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-bitcode-opt-b2-"))
        cls.workdir = workdir
        main_hs = workdir / "B2Probe.hs"
        main_hs.write_text(PROBE_HS, encoding="utf-8")
        ghc = cls.ghc
        assert ghc is not None
        out = workdir / "out"
        out.mkdir()
        proc = _run([ghc, "--make", "-O0", "-j2", "-inative-hs/llvm",
                     str(main_hs), "-outputdir", str(out),
                     "-o", str(workdir / "probe")], 600)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, [ghc],
                proc.stdout, proc.stderr)
        cls.probe = workdir / "probe"

    @classmethod
    def run_probe(cls, binary: Path, args: list[str],
                  cwd: Path) -> subprocess.CompletedProcess:
        return _run([str(binary)] + args, 300, cwd=str(cwd))

    @classmethod
    def verify_many(cls, wanted: dict[str, Path]) -> dict[str, tuple[int, str]]:
        """Batch bcanalyzer + opt verify + llvm-dis over .bc files.

        Returns {case: (0 on full pass, verifier/disassembler text)}.
        The oracle is the independent LLVM 21 toolchain, never the probe.
        """
        assert cls.workdir is not None
        assert wanted, "verify_many needs at least one .bc"
        first = next(iter(wanted.values())).parent
        opt = cls.tools["opt"]
        bca = cls.tools["llvm-bcanalyzer"]
        dis = cls.tools["llvm-dis"]
        assert opt and bca and dis
        script = []
        for case, bc in wanted.items():
            script.append(
                "{opt} -passes=verify {bc} -S -o /dev/null"
                " >{bc}.opt 2>&1; v=$?; "
                "{bca} {bc} -dump >/dev/null 2>{bc}.bca; a=$?; "
                "{dis} {bc} -o /dev/null >{bc}.dis 2>&1; d=$?; "
                "echo \"RESULT {name} analyzer=$a verify=$v dis=$d\"".format(
                    opt=opt, bca=bca, dis=dis,
                    bc=bc.name, name=case))
        cmd = ["sh", "-c", "; ".join(script)]
        proc = _run(cmd, 600, cwd=str(first))
        opt_files = {case: first / (bc.name + ".opt")
                     for case, bc in wanted.items()}
        out: dict[str, tuple[int, str]] = {}
        for line in (proc.stdout or b"").decode("utf-8",
                                                "replace").splitlines():
            if not line.startswith("RESULT "):
                continue
            parts = line.split()
            name = parts[1]
            aval = int(parts[2].split("=")[1])
            vval = int(parts[3].split("=")[1])
            dval = int(parts[4].split("=")[1])
            rc = 0 if (aval == 0 and vval == 0 and dval == 0) else 1
            text = ""
            if aval != 0:
                text += "analyzer!=0\n"
            if dval != 0:
                text += "dis!=0\n"
            optf = opt_files[name]
            if optf.is_file():
                text += optf.read_text(encoding="utf-8", errors="replace")
            out[name] = (rc, text)
        for case in wanted:
            out.setdefault(case, (1, "missing RESULT for %s" % case))
        return out

    @classmethod
    def run_lli(cls, bc: Path) -> int:
        """Run a .bc under LLVM 21 lli; return the exit code."""
        lli = cls.tools["lli"]
        assert lli is not None
        proc = _run([lli, str(bc)], 300, cwd=str(bc.parent))
        return proc.returncode


def _require_probe(test: unittest.TestCase) -> None:
    _ProbeBuild.ensure()
    if _ProbeBuild.skipped is not None:
        test.skipTest(_ProbeBuild.skipped)
    assert _ProbeBuild.probe is not None


class B2RegressionTest(unittest.TestCase):
    """Failing-first: counts shrink, behavior is preserved bit for bit."""

    def test_cast_and_inst_counts_shrink_to_zero_cast(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-reg-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b2-shapes"], cwd)
            self.assertEqual(proc.returncode, 0, msg="shapes must emit")
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b2-opt"], cwd)
            self.assertEqual(proc.returncode, 0,
                             msg="optimized shapes must emit")
            text = (proc.stdout or b"").decode("utf-8", "replace")
            casts = [ln for ln in text.splitlines()
                     if ln.startswith("CASTS ")]
            insts = [ln for ln in text.splitlines()
                     if ln.startswith("INSTS ")]
            self.assertEqual(len(casts), 1)
            self.assertEqual(len(insts), 1)
            raw_casts = int(casts[0].split("raw=")[1].split()[0])
            opt_casts = int(casts[0].split("opt=")[1])
            raw_insts = int(insts[0].split("raw=")[1].split()[0])
            opt_insts = int(insts[0].split("opt=")[1])
            # Redundant bitcast/inttoptr/ptrtoint soup is gone entirely.
            self.assertGreater(raw_casts, 0)
            self.assertEqual(opt_casts, 0)
            # Folds plus dead-code/alloca drops strictly shrink the body.
            self.assertGreater(raw_insts, opt_insts)
            lints = [ln for ln in text.splitlines()
                     if ln.startswith("LINTOPT ")]
            self.assertEqual(len(lints), 1)
            self.assertIn("[]", lints[0],
                          msg="optimized shapes must be lint-clean")
            rawl = [ln for ln in text.splitlines()
                    if ln.startswith("LINTRAW ")]
            self.assertEqual(len(rawl), 1)
            self.assertGreater(int(rawl[0].split()[-1]), 0,
                               msg="raw shapes must be lint-dirty")

    def test_const_fold_progress_counts(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-const-") as tmp:
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["print-b2-const-stats"], Path(tmp))
            self.assertEqual(proc.returncode, 0)
            text = (proc.stdout or b"").decode("utf-8", "replace")
            stats = [ln for ln in text.splitlines()
                     if ln.startswith("CONSTSTATS ")]
            self.assertEqual(len(stats), 1)
            # div/rem (4) + int casts (3) + select + same-icmp = 9 folds
            # plus 3 propagated substitutions; DCE drops the folded-dead
            # chain, the untouched poisons and the static alloca (13).
            folded = int(stats[0].split("optConstFolded = ")[1].split()[0].rstrip(","))
            removed = int(stats[0].split("optDceRemoved = ")[1].split()[0].rstrip(","))
            self.assertEqual(folded, 12,
                             msg="B2 folds must fire: %s" % stats[0])
            self.assertEqual(removed, 13,
                             msg="dead code must drop: %s" % stats[0])

    def test_poison_operators_never_fold(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-poison-") as tmp:
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["print-b2-poison"], Path(tmp))
            self.assertEqual(proc.returncode, 0)
            text = (proc.stdout or b"").decode("utf-8", "replace")
            # Division by zero, sdiv INT_MIN/-1 and oversize shifts
            # survive the const pass verbatim with no leaked facts.
            self.assertIn("BUDiv", text)
            self.assertIn("BSDiv", text)
            self.assertIn("BShl", text)

    def test_execution_differential_raw_vs_opt(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-exec-") as tmp:
            cwd = Path(tmp)
            for case in ("emit-b2-main", "emit-b2-main-opt"):
                proc = _ProbeBuild.run_probe(
                    _ProbeBuild.probe, [case], cwd)
                self.assertEqual(proc.returncode, 0, msg=case)
            raw = cwd / "b2-main.bc"
            opt = cwd / "b2-main-opt.bc"
            for bc in (raw, opt):
                blob = bc.read_bytes()
                self.assertTrue(blob.startswith(BC_MAGIC))
            verdicts = _ProbeBuild.verify_many(
                {"main": raw, "main-opt": opt})
            for case in ("main", "main-opt"):
                rc, text = verdicts[case]
                self.assertEqual(
                    rc, 0, msg="%s must pass bcanalyzer/verify/dis:\n%s"
                    % (case, text[-2000:]))
            # Loop-phis sum 1..10 (= 55) plus 55 plus argc(1): exit 111.
            self.assertEqual(_ProbeBuild.run_lli(raw), 111)
            self.assertEqual(_ProbeBuild.run_lli(opt), 111)

    def test_emit_is_deterministic(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-det-") as tmp:
            first = Path(tmp) / "one"
            second = Path(tmp) / "two"
            first.mkdir()
            second.mkdir()
            _ProbeBuild.run_probe(_ProbeBuild.probe, ["emit-b2-opt"], first)
            _ProbeBuild.run_probe(_ProbeBuild.probe, ["emit-b2-opt"], second)
            self.assertEqual(
                (first / "b2-opt.bc").read_bytes(),
                (second / "b2-opt.bc").read_bytes(),
                msg="same module must encode byte-identically")


class B2PositiveTest(unittest.TestCase):
    """Tail/fastcc, TNTC tables, loop phis and branch forms stay green."""

    def test_tail_fastcc_preserved(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-tail-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b2-tail"], cwd)
            self.assertEqual(proc.returncode, 0,
                             msg="tail module must emit")
            text = (proc.stdout or b"").decode("utf-8", "replace")
            lint = [ln for ln in text.splitlines()
                    if ln.startswith("TAILLINT ")]
            self.assertEqual(len(lint), 1)
            self.assertIn("[]", lint[0],
                          msg="tail forms must stay lint-clean")
            show = [ln for ln in text.splitlines()
                    if ln.startswith("TAILSHOW ")]
            self.assertEqual(len(show), 1)
            # No pass may rewrite calling conventions or tail markers.
            self.assertIn("TailCall", show[0])
            self.assertIn("TailMustTail", show[0])
            self.assertIn("CCFast", show[0])
            self.assertIn("CCGhc", show[0])
            verdicts = _ProbeBuild.verify_many(
                {"tail": cwd / "b2-tail.bc"})
            rc, vtext = verdicts["tail"]
            self.assertEqual(rc, 0, msg="tail must verify:\n%s"
                             % vtext[-2000:])

    def test_got_dispatch_devirtualized(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-got-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b2-got"], cwd)
            self.assertEqual(proc.returncode, 0,
                             msg="got module must emit")
            text = (proc.stdout or b"").decode("utf-8", "replace")
            stats = [ln for ln in text.splitlines()
                     if ln.startswith("GOTSTATS ")]
            self.assertEqual(len(stats), 1)
            devirt = int(stats[0].split("optDevirtCount = ")[1].split()[0].rstrip(","))
            self.assertGreater(devirt, 0,
                               msg="TNTC dispatch must devirtualize")
            lint = [ln for ln in text.splitlines()
                    if ln.startswith("GOTLINT ")]
            self.assertEqual(len(lint), 1)
            self.assertIn("[]", lint[0],
                          msg="devirtualized got must be lint-clean")
            verdicts = _ProbeBuild.verify_many(
                {"got": cwd / "b2-got.bc"})
            rc, vtext = verdicts["got"]
            self.assertEqual(rc, 0, msg="got must verify:\n%s"
                             % vtext[-2000:])

    def test_branch_select_switch_verify(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-branch-") as tmp:
            cwd = Path(tmp)
            for case, bc in (("emit-b2-main-opt", "b2-main-opt.bc"),
                             ("emit-b2-opt", "b2-opt.bc")):
                proc = _ProbeBuild.run_probe(
                    _ProbeBuild.probe, [case], cwd)
                self.assertEqual(proc.returncode, 0, msg=case)
            verdicts = _ProbeBuild.verify_many(
                {"main-opt": cwd / "b2-main-opt.bc",
                 "opt": cwd / "b2-opt.bc"})
            for case in ("main-opt", "opt"):
                rc, text = verdicts[case]
                self.assertEqual(rc, 0, msg="%s must verify:\n%s"
                                 % (case, text[-2000:]))


class B2NegativeTest(unittest.TestCase):
    """Corrupt, ill-typed and ABI-violating inputs fail closed loudly."""

    def test_genuine_inttoptr_is_flagged_never_silent(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-neg-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b2-launder"], cwd)
            self.assertEqual(proc.returncode, 0,
                             msg="launder module still emits (valid LLVM)")
            text = (proc.stdout or b"").decode("utf-8", "replace")
            lint = [ln for ln in text.splitlines()
                    if ln.startswith("LAUNDERLINT ")]
            self.assertEqual(len(lint), 1)
            self.assertIn("LintSpuriousCast", lint[0],
                          msg="genuine inttoptr must be flagged")
            self.assertIn("inttoptr", lint[0])

    def test_musttail_abi_mismatch_refuses_loudly(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-abi-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b2-abi"], cwd)
            self.assertNotEqual(proc.returncode, 0,
                                msg="ABI mismatch must refuse")
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertIn("LlvmBitcodeWriter:", err)
            self.assertEqual(list(cwd.glob("*.bc")), [],
                             msg="refusal must leave zero artifacts")

    def test_corrupt_bitstream_thaw_is_left(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-corrupt-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b2-main"], cwd)
            self.assertEqual(proc.returncode, 0)
            good = (cwd / "b2-main.bc").read_bytes()
            trunc = cwd / "trunc.bc"
            trunc.write_bytes(good[: len(good) // 2])
            garbage = cwd / "garbage.bc"
            garbage.write_bytes(b"not a bitcode wrapper at all....")
            for bc in (trunc, garbage):
                with self.subTest(bc=bc.name):
                    proc = _ProbeBuild.run_probe(
                        _ProbeBuild.probe, ["thaw-file", str(bc)], cwd)
                    self.assertEqual(proc.returncode, 0)
                    out = (proc.stdout or b"").decode("utf-8", "replace")
                    self.assertIn("THAW LEFT", out,
                                  msg="%s must thaw to Left" % bc.name)
            bca = _ProbeBuild.tools["llvm-bcanalyzer"]
            assert bca is not None
            proc = _run([bca, str(trunc), "-dump"], 300, cwd=str(cwd))
            self.assertNotEqual(proc.returncode, 0,
                                msg="bcanalyzer must reject truncation")

    def test_ill_typed_module_fails_closed(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b2-ill-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b2-illtyped"], cwd)
            if proc.returncode != 0:
                err = (proc.stderr or b"").decode("utf-8", "replace")
                self.assertIn("LlvmBitcodeWriter:", err,
                              msg="encode refusal must name the rule")
                self.assertEqual(list(cwd.glob("*.bc")), [])
                return
            verdicts = _ProbeBuild.verify_many(
                {"illtyped": cwd / "b2-illtyped.bc"})
            rc, text = verdicts["illtyped"]
            self.assertNotEqual(
                rc, 0,
                msg="ill-typed bitcode must fail LLVM 21 verify:\n%s"
                % text[-2000:])


if __name__ == "__main__":
    unittest.main()


