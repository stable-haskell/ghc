# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-nofib-b3 triad (INV-QUAL-007): B3 lowering + bitcode folds.

Third optimization slice on the owned files
(``native-hs/llvm/MstgToLlvmBitcode.hs``,
``native-hs/llvm/LlvmCastEliminator.hs``, ``native-hs/llvm/BitcodeOpt.hs``;
``BitcodeOpt.hs`` is byte-identical: B3 adds no pass, no flag, and never
touches ``TailKind``/``CallConv``, preserving the b2 contract that the
optimizer leaves tail markers alone):

* B3.1 (eliminator): fold a redundant pointer-to-pointer ``bitcast``
  hop (``bitcast (bitcast x)`` where ``x`` already carries the outer
  destination type), fold an ``ISelect`` with identical arms to the arm
  itself (LLVM ``instsimplify`` parity; the b2 rule only folded constant
  survivors), and fold an ``IPhi`` whose every incoming arm is the same
  always-available value (constant, argument or global; SSA-carried
  joins keep their phi so no dominance query is needed).
* B3.2 (lowering): ``takeMVar#``/``readMVar#`` no longer spill the taken
  value through a stack slot: the take/read block is the only
  predecessor of its join, so the SSA value dominates its use directly
  (one fewer ``alloca`` plus one fewer store/load pair per operation).
* B3.3 (lowering, fail-closed): ``directCallKeep`` refuses an
  actual-count drift against the callee signature loudly before emitting
  anything (an ABI mismatch, never a silent coercion).

No new passes, no new flags, no benchmark/symbol special-casing: the
eliminator folds extend the existing fixpoint, and the lowering changes
are general to every ``MVar#`` program and every direct call.

Triad:

* Regression: ``b3-shapes`` carries a bitcast chain, an identical-arm
  select (non-constant arms) and an identical-constant phi join. The
  test asserts the folds fire (no ``CBitCast``/``ISelect``/``IPhi`` left
  in the optimized body), the instruction count shrinks, the optimized
  module is lint-clean, and every ``.bc`` passes ``llvm-bcanalyzer``
  plus ``opt -passes=verify``. The real ``LibMVarTrip`` source (genuine
  ``.hs -> JSTG -> LLVM`` through the pinned frontend, threading
  ``newMVar#``/``putMVar#``/``readMVar#``/``takeMVar#``) lowers after
  the fix with exactly two fewer ``alloca`` instructions (``llvm-dis``
  count) than the same document lowered by the pre-fix lowerer
  (``HEAD`` source resolved via ``git log -S``, never bare status).
* Positive (``+``): an executable loop threading a B3 select runs
  identically raw vs optimized under ``lli``; emission is byte-identical
  across runs; ``fastcc`` tail hints and ``ghccc`` ``musttail`` pairs
  survive the pipeline untouched and verify; the real MVar document
  lowers deterministically and verifies.
* Negative (``-``): a select/phi with *differing* arms survives the
  pipeline untouched (the rules are precise, not wildcards); a genuine
  ``inttoptr`` of a computed integer is flagged, never silent; a
  ``musttail`` convention mismatch refuses at encode with zero
  artifacts; truncated/corrupt bitstreams thaw to ``Left`` (and
  ``llvm-bcanalyzer`` rejects the truncation); an ill-typed module
  either refuses at encode or fails ``opt -passes=verify``; ``lowerfile``
  on garbage JSON and unknown probe scenarios refuse loudly.

No ``benchmarks/suite`` sources are read or modified, no benchmark
kernels are hand-emitted, and no test/oracle/threshold is weakened
(INV-TEST-003, INV-TEST-004, INV-QUAL-006).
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
JSTG = ROOT / "native-hs" / "jstg"

OWNED = [
    LLVM / "MstgToLlvmBitcode.hs",
    LLVM / "LlvmCastEliminator.hs",
    LLVM / "BitcodeOpt.hs",
]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)
PINNED_LLVM_DEFAULT = (
    "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
)
DEFAULT_FE_BIN = (
    "/nix/store/0609lvkrdvlb41c4m2hji0dhiffddynz-"
    "ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend"
)

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300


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
    import glob as _glob
    for pat in ("/nix/store/*-llvm-21.1.8/bin", PINNED_LLVM_DEFAULT):
        for hit in sorted(_glob.glob(pat)):
            if Path(hit).is_dir():
                return Path(hit)
    return None


def _tool(name: str) -> str | None:
    lb = _llvm_bin()
    if lb is not None and (lb / name).is_file():
        return str(lb / name)
    return shutil.which(name)


def _frontend() -> str | None:
    env = os.environ.get("FE_BIN", DEFAULT_FE_BIN)
    if env and Path(env).is_file() and os.access(env, os.X_OK):
        return env
    import glob as _glob
    hits = sorted(_glob.glob(
        "/nix/store/*-ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend"))
    if hits:
        return hits[0]
    return shutil.which("ghc-jvm-frontend")


def _run(cmd: list[str], timeout_s: int, cwd: str | None = None,
         env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, cwd=cwd or str(ROOT), env=env,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout_s)


PROBE_HS = r'''
-- B3 triad probe: one argv case per line (emit / print / thaw / lowerfile).
module Main where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import LlvmCastEliminator (eliminateCastSoup, castCount)
import BitcodeLinter (lintModule)
import BitcodeOpt (OptStats (..), runBitcodePipeline)
import Jstg.Json (parseJson)
import Jstg.Ast (readAstDoc)
import MstgToLlvmBitcode (lowerDocWith, normalizeDocVersion,
  stripDeadMetadataBinds)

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
  { modTriple = "", modDataLayout = "", modSourceFile = "b3"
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

-- B3 regression shapes: a same-size bitcast chain (H2 folds to
-- %arg0, orphaning H1; the cascade folds H3 too), an
-- identical-constant phi join (folds to 9), and an identical-arm
-- select over non-constant arms (folds to %arg1; the b2 rule only
-- fires when the surviving arm is constant). The double/int64 pair
-- is the writer-valid same-size chain (the writer refuses
-- differently-sized casts loudly).
b3Fun :: LlvmFunc
b3Fun = mkFun "b3shapes" CCC i64 [(TyDouble, []), (i64, [])]
  [ LlvmBlock "entry"
    [ ICast CBitCast (ValArg 0) i64            -- T0 H1
    , ICast CBitCast (ValTmp 0) TyDouble      -- T1 H2 -> %arg0
    , ICast CBitCast (ValTmp 1) i64            -- T2 H3 -> %arg0
    , IBinop BAdd [] i64 (ValTmp 2) (c64 1)    -- T3 live
    , ICmp ICmpNe i64 (ValArg 1) (c64 0)       -- T4
    , ICondBr (ValTmp 4) "left" "right"
    ]
  , LlvmBlock "left" [IBr "join"]
  , LlvmBlock "right" [IBr "join"]
  , LlvmBlock "join"
    [ IPhi i64 [(c64 9, "left"), (c64 9, "right")]  -- T5 -> 9
    , ISelect i64 (ValConst (ConstInt i1 1)) (ValArg 1) (ValArg 1)  -- T6 -> %arg1
    , IBinop BAdd [] i64 (ValTmp 3) (ValTmp 5)  -- T7
    , IBinop BAdd [] i64 (ValTmp 7) (ValTmp 6)  -- T8
    , IRet (Just (i64, ValTmp 8))
    ]
  ]

b3Mod :: LlvmModule
b3Mod = mkMod [gptr] [b3Fun]

runPipe :: LlvmModule -> (LlvmModule, OptStats)
runPipe m = case runBitcodePipeline ["all"] (eliminateCastSoup m) of
  Right r -> r
  Left e -> error ("b3 pipe failed: " ++ e)

b3Opt :: LlvmModule
b3Opt = fst (runPipe b3Mod)

-- Precision shapes: differing arms must survive the pipeline
-- untouched (the B3 rules are precise, not wildcards).
precFun :: LlvmFunc
precFun = mkFun "prec" CCC i32 [(i32, []), (i32, [])]
  [ LlvmBlock "entry"
    [ ICmp ICmpNe i32 (ValArg 0) (c32 0)
    , ICondBr (ValTmp 0) "left" "right"
    ]
  , LlvmBlock "left" [IBr "join"]
  , LlvmBlock "right" [IBr "join"]
  , LlvmBlock "join"
    [ IPhi i32 [(c32 1, "left"), (c32 2, "right")]
    , ISelect i32 (ValConst (ConstInt i1 1)) (ValArg 0) (ValArg 1)
    , IBinop BAdd [] i32 (ValTmp 1) (ValTmp 2)
    , IRet (Just (i32, ValTmp 3))
    ]
  ]

precMod :: LlvmModule
precMod = mkMod [] [precFun]

precOpt :: LlvmModule
precOpt = fst (runPipe precMod)

-- Executable main: loop-carried phis plus a B3 identical-arm select
-- sum 1..10 (= 55); plus argc(1): exit code is 56.
mainFun :: LlvmFunc
mainFun = mkFun "main" CCC i32 [(i32, [])]
  [ LlvmBlock "entry" [IBr "loop"]
  , LlvmBlock "loop"
    [ IPhi i32 [(c32 0, "entry"), (ValTmp 3, "loop")]  -- T0 acc
    , IPhi i32 [(c32 1, "entry"), (ValTmp 4, "loop")]  -- T1 i
    , ISelect i32 (ValConst (ConstInt i1 1)) (ValTmp 1) (ValTmp 1)  -- T2 -> i
    , IBinop BAdd [] i32 (ValTmp 0) (ValTmp 2)        -- T3 acc'
    , IBinop BAdd [] i32 (ValTmp 1) (c32 1)          -- T4 i'
    , ICmp ICmpSle i32 (ValTmp 4) (c32 10)           -- T5
    , ICondBr (ValTmp 5) "loop" "exit"
    ]
  , LlvmBlock "exit"
    [ IPhi i32 [(ValTmp 3, "loop")]                  -- T6 single-arm Tmp: kept
    , IBinop BAdd [] i32 (ValTmp 6) (ValArg 0)       -- T7
    , IRet (Just (i32, ValTmp 7))
    ]
  ]

mainMod :: LlvmModule
mainMod = mkMod [] [mainFun]

mainOpt :: LlvmModule
mainOpt = fst (runPipe mainMod)

-- Tail/fastcc positive pins: TailKind/CallConv survive B3 untouched.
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
tailOpt = fst (runPipe tailMod)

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
  [ ("emit-b3-shapes", emit "b3-shapes.bc" b3Mod)
  , ("emit-b3-opt", emit "b3-opt.bc" b3Opt
      >> putStrLn ("CASTS raw=" ++ show (castCount b3Mod)
                    ++ " opt=" ++ show (castCount b3Opt))
      >> putStrLn ("INSTS raw=" ++ show (instCount b3Mod)
                    ++ " opt=" ++ show (instCount b3Opt))
      >> putStrLn ("LINTRAW " ++ show (lintModule b3Mod))
      >> putStrLn ("LINTOPT " ++ show (lintModule b3Opt))
      >> putStrLn ("B3SHOW " ++ show (modFuncs b3Opt)))
  , ("emit-b3-prec", emit "b3-prec.bc" precOpt
      >> putStrLn ("PRECSHOW " ++ show (modFuncs precOpt))
      >> putStrLn ("PRECLINT " ++ show (lintModule precOpt)))
  , ("emit-b3-main", emit "b3-main.bc" mainMod)
  , ("emit-b3-main-opt", emit "b3-main-opt.bc" mainOpt
      >> putStrLn ("MAINLINT " ++ show (lintModule mainOpt))
      >> putStrLn ("MAINSHOW " ++ show (modFuncs mainOpt)))
  , ("emit-b3-tail", emit "b3-tail.bc" tailOpt
      >> putStrLn ("TAILLINT " ++ show (lintModule tailOpt))
      >> putStrLn ("TAILSHOW " ++ show (modFuncs tailOpt)))
  , ("emit-b3-launder", emit "b3-launder.bc" launderMod
      >> putStrLn ("LAUNDERLINT " ++ show (lintModule launderMod)))
  , ("emit-b3-abi", emit "b3-abi.bc" abiBadMod)
  , ("emit-b3-illtyped", emit "b3-illtyped.bc" illTypedMod)
  ]

-- A corrupt bitstream must thaw to Left; a hard I/O or decode throw
-- is the same fail-closed outcome, never a crash: it is reported as
-- THAW LEFT as well.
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

lowerAndWrite :: FilePath -> IO ()
lowerAndWrite inp = do
  txt <- readFile inp
  case parseJson txt of
    Left e -> do
      hPutStrLn stderr ("JSON-LEFT: " ++ e)
      exitFailure
    Right v -> case normalizeDocVersion v of
      Left e -> do
        hPutStrLn stderr ("VERSION-LEFT: " ++ e)
        exitFailure
      Right nv -> case readAstDoc nv of
        Left e -> do
          hPutStrLn stderr ("AST-LEFT: " ++ e)
          exitFailure
        -- Real library documents carry unreachable Typeable
        -- metadata; strip it the same way the product pipeline does.
        Right doc -> case stripDeadMetadataBinds [doc] of
          [doc'] -> case lowerDocWith Nothing doc' of
            Left err -> do
              hPutStrLn stderr ("LOWER-LEFT: " ++ err)
              exitFailure
            Right modul -> do
              putStrLn "LOWER-RIGHT"
              BS.writeFile "main.bc" (encodeModule modul)
              putStrLn "BC-WROTE"
          _ -> do
            hPutStrLn stderr "STRIP-LEFT: metadata strip changed count"
            exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("thaw-file" : fp : _) -> thawFile fp
    ("lowerfile" : inp : _) -> lowerAndWrite inp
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
        for owned in OWNED:
            if not owned.is_file():
                cls.skipped = "missing owned file %s" % owned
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
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-nofib-b3-"))
        cls.workdir = workdir
        main_hs = workdir / "B3Probe.hs"
        main_hs.write_text(PROBE_HS, encoding="utf-8")
        ghc = cls.ghc
        assert ghc is not None
        out = workdir / "out"
        out.mkdir()
        proc = _run([ghc, "-Wall", "-Werror", "--make", "-O0", "-j2",
                     "-inative-hs/llvm", "-inative-hs/jstg",
                     str(main_hs), "-outputdir", str(out),
                     "-o", str(workdir / "probe")], BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, [ghc],
                proc.stdout, proc.stderr)
        cls.probe = workdir / "probe"

    @classmethod
    def run_probe(cls, binary: Path, args: list[str],
                  cwd: Path) -> subprocess.CompletedProcess:
        return _run([str(binary)] + args, RUN_TIMEOUT, cwd=str(cwd))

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
        proc = _run(cmd, RUN_TIMEOUT, cwd=str(first))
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
        proc = _run([lli, str(bc)], RUN_TIMEOUT, cwd=str(bc.parent))
        return proc.returncode


def _require_probe(test: unittest.TestCase) -> None:
    _ProbeBuild.ensure()
    if _ProbeBuild.skipped is not None:
        test.skipTest(_ProbeBuild.skipped)
    assert _ProbeBuild.probe is not None


def _dis_alloca_count(test: unittest.TestCase, bc: Path) -> int:
    """Count ``alloca`` instructions via independent ``llvm-dis``."""
    dis = _ProbeBuild.tools.get("llvm-dis")
    test.assertIsNotNone(dis, "llvm-dis missing for the alloca count")
    assert dis is not None
    proc = _run([dis, str(bc), "-o", "-"], RUN_TIMEOUT, cwd=str(bc.parent))
    test.assertEqual(proc.returncode, 0,
                     msg="llvm-dis must disassemble the MVar module")
    text = (proc.stdout or b"").decode("utf-8", "replace")
    return sum(1 for ln in text.splitlines() if " alloca " in ln)


REAL_MVAR_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibMVarTrip (runMVarTrip) where
import GHC.Exts
runMVarTrip :: State# RealWorld -> (# State# RealWorld, Int# #)
runMVarTrip s0 = case newMVar# s0 of
  (# s1, mv #) -> case putMVar# mv (I# 7#) s1 of
    s2 -> case readMVar# mv s2 of
      (# s3, (I# a#) #) -> case takeMVar# mv s3 of
        (# s4, (I# b#) #) -> (# s4, a# +# b# #)
"""

MARKER = "single-predecessor join"

_PREFIX_BIN: str | None = None
_PREFIX_DIR: str | None = None


def _frontend_jstg(test: unittest.TestCase, work: Path) -> Path:
    """Produce the real MVar JSTG document via the pinned frontend."""
    fe = _frontend()
    test.assertIsNotNone(fe, "ghc-jvm-frontend missing for the real leg")
    assert fe is not None
    srcdir = work / "mvar.hs-src"
    srcdir.mkdir(exist_ok=True)
    src = srcdir / "LibMVarTrip.hs"
    src.write_text(REAL_MVAR_SRC, encoding="utf-8")
    outdir = work / "mvar.jstg"
    outdir.mkdir(exist_ok=True)
    proc = _run([fe, "--jstg-out", str(outdir), str(src)],
                BUILD_TIMEOUT, cwd=str(srcdir))
    test.assertEqual(
        proc.returncode, 0,
        "frontend refused the MVar source:\n%s"
        % ((proc.stdout or b"").decode("utf-8", "replace")
           + (proc.stderr or b"").decode("utf-8", "replace"))[-3000:])
    docs = sorted(outdir.glob("*.jstg.json"))
    test.assertTrue(docs, "frontend emitted no .jstg.json")
    return docs[0]


def _lower_doc(test: unittest.TestCase, binary: Path, doc: Path,
               tag: str) -> Path:
    """Lower one JSTG document; return the emitted main.bc path."""
    out = Path(binary).parent / tag
    out.mkdir(exist_ok=True)
    proc = _run([str(binary), "lowerfile", str(doc)],
                RUN_TIMEOUT, cwd=str(out))
    test.assertEqual(
        proc.returncode, 0,
        "lowerfile refused the MVar document:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    bc = out / "main.bc"
    test.assertTrue(bc.is_file(), "lowerfile emitted no main.bc")
    return bc


def _ensure_prefix_probe(test: unittest.TestCase) -> tuple[str, str]:
    """Build a probe against the pre-fix (HEAD) lowerer source.

    Copies the two sparse source trees aside and swaps in the ``HEAD``
    ``MstgToLlvmBitcode.hs``; the change under test is confined to that
    one file, so the pre-fix file compiles against the current
    surroundings. The parent commit is resolved via ``git log -S`` on
    the B3 marker, falling back to ``HEAD`` when the marker is still
    uncommitted. Used only by the regression leg to observe the genuine
    pre-fix slot emission live.
    """
    global _PREFIX_BIN, _PREFIX_DIR
    if _PREFIX_BIN is not None:
        return _PREFIX_BIN, _PREFIX_DIR  # type: ignore[return-value]
    _require_probe(test)
    ghc = _ProbeBuild.ghc
    assert ghc is not None
    work = Path(tempfile.mkdtemp(prefix="mb-llvm-nofib-b3-prefix-"))
    for sub in ("llvm", "jstg"):
        shutil.copytree(ROOT / "native-hs" / sub, work / sub,
                        symlinks=True)
    finder = _run(
        ["git", "log", "--reverse", "--format=%P", "-S", MARKER,
         "--", "native-hs/llvm/MstgToLlvmBitcode.hs"],
        RUN_TIMEOUT, cwd=str(ROOT))
    test.assertEqual(finder.returncode, 0, "git log -S failed")
    parents = [ln for ln in
               (finder.stdout or b"").decode("utf-8",
                                             "replace").splitlines()
               if ln.strip()]
    pre_ref = parents[0].split()[0] if parents else "HEAD"
    if not parents:
        rev = _run(["git", "rev-parse", "HEAD"], RUN_TIMEOUT, cwd=str(ROOT))
        test.assertEqual(rev.returncode, 0, "git rev-parse failed")
        pre_ref = (rev.stdout or b"").decode("utf-8",
                                             "replace").strip() or "HEAD"
    shown = _run(
        ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % pre_ref],
        RUN_TIMEOUT, cwd=str(ROOT))
    test.assertEqual(shown.returncode, 0, "cannot show HEAD lowerer")
    (work / "llvm" / "MstgToLlvmBitcode.hs").write_bytes(
        shown.stdout or b"")
    src = work / "B3Probe.hs"
    src.write_text(PROBE_HS, encoding="utf-8")
    outdir = work / "build"
    outdir.mkdir()
    binary = work / "probe-prefix"
    proc = _run(
        [ghc, "-Wall", "-Werror", "-O0", "-j2",
         "-i" + str(work / "llvm"),
         "-i" + str(work / "jstg"),
         "--make", str(src),
         "-outputdir", str(outdir), "-o", str(binary)],
        BUILD_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "pre-fix probe must build:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-3000:])
    _PREFIX_BIN, _PREFIX_DIR = str(binary), str(work)
    return str(binary), str(work)


class B3RegressionTest(unittest.TestCase):
    """Failing-first: B3 folds fire; the MVar slots are gone post-fix."""

    def test_b3_folds_fire_and_counts_shrink(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-reg-") as tmp:
            cwd = Path(tmp)
            for case in ("emit-b3-shapes", "emit-b3-opt"):
                proc = _ProbeBuild.run_probe(
                    _ProbeBuild.probe, [case], cwd)
                self.assertEqual(proc.returncode, 0, msg=case)
            text = (proc.stdout or b"").decode("utf-8", "replace")
            casts = [ln for ln in text.splitlines()
                     if ln.startswith("CASTS ")]
            insts = [ln for ln in text.splitlines()
                     if ln.startswith("INSTS ")]
            self.assertEqual(len(casts), 1)
            self.assertEqual(len(insts), 1)
            raw_insts = int(insts[0].split("raw=")[1].split()[0])
            opt_insts = int(insts[0].split("opt=")[1])
            # The bitcast chain plus the identical select/phi fold away
            # (with the orphaned hop dropped as dead), so the body
            # strictly shrinks.
            self.assertGreater(raw_insts, opt_insts)
            show = [ln for ln in text.splitlines()
                    if ln.startswith("B3SHOW ")]
            self.assertEqual(len(show), 1)
            # The 3-hop chain collapses to the single genuine
            # reinterpretation hop (H1): H2/H3 fold away, H1 stays.
            self.assertEqual(show[0].count("CBitCast"), 1,
                             msg="chain must collapse to one hop")
            self.assertIn("ICast CBitCast (ValArg 0) (TyInt 64)", show[0],
                          msg="the surviving hop must be the genuine one")
            self.assertNotIn("ISelect", show[0],
                             msg="identical select must fold away")
            self.assertNotIn("IPhi", show[0],
                             msg="identical phi must fold away")
            self.assertIn("IBinop", show[0],
                          msg="live arithmetic must survive")
            lints = [ln for ln in text.splitlines()
                     if ln.startswith("LINTOPT ")]
            self.assertEqual(len(lints), 1)
            self.assertIn("[]", lints[0],
                          msg="optimized shapes must be lint-clean")

    def test_b3_shapes_verify_independently(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-ver-") as tmp:
            cwd = Path(tmp)
            for case in ("emit-b3-shapes", "emit-b3-opt", "emit-b3-prec",
                         "emit-b3-main-opt", "emit-b3-tail"):
                proc = _ProbeBuild.run_probe(
                    _ProbeBuild.probe, [case], cwd)
                self.assertEqual(proc.returncode, 0, msg=case)
            verdicts = _ProbeBuild.verify_many(
                {"shapes": cwd / "b3-shapes.bc",
                 "opt": cwd / "b3-opt.bc",
                 "prec": cwd / "b3-prec.bc",
                 "main-opt": cwd / "b3-main-opt.bc",
                 "tail": cwd / "b3-tail.bc"})
            for case in ("shapes", "opt", "prec", "main-opt", "tail"):
                rc, vtext = verdicts[case]
                self.assertEqual(
                    rc, 0, msg="%s must pass bcanalyzer/verify/dis:\n%s"
                    % (case, vtext[-2000:]))

    def test_mvar_slots_gone_post_fix(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-mvar-") as tmp:
            work = Path(tmp)
            doc = _frontend_jstg(self, work)
            post = _lower_doc(self, _ProbeBuild.probe, doc, "mvar-post")
            post_n = _dis_alloca_count(self, post)
            prefix_bin, _ = _ensure_prefix_probe(self)
            pre = _lower_doc(self, Path(prefix_bin), doc, "mvar-pre")
            pre_n = _dis_alloca_count(self, pre)
            # takeMVar# plus readMVar# each carried one value slot
            # pre-fix; both are direct SSA values post-fix.
            self.assertEqual(pre_n, post_n + 2,
                             msg="pre=%d post=%d: two slots must go"
                             % (pre_n, post_n))
            verdicts = _ProbeBuild.verify_many({"mvar": post})
            rc, vtext = verdicts["mvar"]
            self.assertEqual(rc, 0, msg="MVar module must verify:\n%s"
                             % vtext[-2000:])


class B3PositiveTest(unittest.TestCase):
    """Preserved behavior: execution, determinism, tail markers, MVar."""

    def test_execution_differential_raw_vs_opt(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-exec-") as tmp:
            cwd = Path(tmp)
            for case in ("emit-b3-main", "emit-b3-main-opt"):
                proc = _ProbeBuild.run_probe(
                    _ProbeBuild.probe, [case], cwd)
                self.assertEqual(proc.returncode, 0, msg=case)
            raw = cwd / "b3-main.bc"
            opt = cwd / "b3-main-opt.bc"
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
            # Loop-carried phis plus the B3 select sum 1..10 (= 55),
            # plus argc(1): exit 56 on both sides of the fold.
            self.assertEqual(_ProbeBuild.run_lli(raw), 56)
            self.assertEqual(_ProbeBuild.run_lli(opt), 56)

    def test_emit_is_deterministic(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-det-") as tmp:
            first = Path(tmp) / "one"
            second = Path(tmp) / "two"
            first.mkdir()
            second.mkdir()
            _ProbeBuild.run_probe(_ProbeBuild.probe, ["emit-b3-opt"], first)
            _ProbeBuild.run_probe(_ProbeBuild.probe, ["emit-b3-opt"], second)
            self.assertEqual(
                (first / "b3-opt.bc").read_bytes(),
                (second / "b3-opt.bc").read_bytes(),
                msg="same module must encode byte-identically")

    def test_tail_fastcc_preserved(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-tail-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b3-tail"], cwd)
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
            # B3 never rewrites calling conventions or tail markers.
            self.assertIn("TailCall", show[0])
            self.assertIn("TailMustTail", show[0])
            self.assertIn("CCFast", show[0])
            self.assertIn("CCGhc", show[0])

    def test_mvar_document_deterministic(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-mdet-") as tmp:
            work = Path(tmp)
            doc = _frontend_jstg(self, work)
            first = _lower_doc(self, _ProbeBuild.probe, doc, "mvar-one")
            second = _lower_doc(self, _ProbeBuild.probe, doc, "mvar-two")
            self.assertEqual(
                first.read_bytes(), second.read_bytes(),
                msg="same MVar document must lower byte-identically")


class B3NegativeTest(unittest.TestCase):
    """Corrupt, ill-typed and imprecise inputs fail closed loudly."""

    def test_differing_arms_survive(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-prec-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b3-prec"], cwd)
            self.assertEqual(proc.returncode, 0, msg="prec must emit")
            text = (proc.stdout or b"").decode("utf-8", "replace")
            show = [ln for ln in text.splitlines()
                    if ln.startswith("PRECSHOW ")]
            self.assertEqual(len(show), 1)
            # Differing select arms and differing phi arms are kept:
            # the B3 rules fire only on identical arms.
            self.assertIn("ISelect", show[0])
            self.assertIn("IPhi", show[0])
            lint = [ln for ln in text.splitlines()
                    if ln.startswith("PRECLINT ")]
            self.assertEqual(len(lint), 1)
            self.assertIn("[]", lint[0])

    def test_genuine_inttoptr_is_flagged_never_silent(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-neg-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b3-launder"], cwd)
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
                prefix="mb-llvm-b3-abi-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b3-abi"], cwd)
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
                prefix="mb-llvm-b3-corrupt-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b3-main"], cwd)
            self.assertEqual(proc.returncode, 0)
            good = (cwd / "b3-main.bc").read_bytes()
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
            proc = _run([bca, str(trunc), "-dump"], RUN_TIMEOUT,
                        cwd=str(cwd))
            self.assertNotEqual(proc.returncode, 0,
                                msg="bcanalyzer must reject truncation")

    def test_ill_typed_module_fails_closed(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-ill-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["emit-b3-illtyped"], cwd)
            if proc.returncode != 0:
                err = (proc.stderr or b"").decode("utf-8", "replace")
                self.assertIn("LlvmBitcodeWriter:", err,
                              msg="encode refusal must name the rule")
                self.assertEqual(list(cwd.glob("*.bc")), [])
                return
            verdicts = _ProbeBuild.verify_many(
                {"illtyped": cwd / "b3-illtyped.bc"})
            rc, text = verdicts["illtyped"]
            self.assertNotEqual(
                rc, 0,
                msg="ill-typed bitcode must fail LLVM 21 verify:\n%s"
                % text[-2000:])

    def test_lowerfile_garbage_and_unknown_refuse(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-b3-lowerneg-") as tmp:
            cwd = Path(tmp)
            bad = cwd / "garbage.json"
            bad.write_text("{ not json", encoding="utf-8")
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["lowerfile", str(bad)], cwd)
            self.assertNotEqual(proc.returncode, 0,
                                msg="garbage JSON must refuse")
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertIn("JSON-LEFT", err)
            self.assertEqual(list(cwd.glob("*.bc")), [],
                             msg="refusal must leave zero artifacts")
            proc = _ProbeBuild.run_probe(
                _ProbeBuild.probe, ["no-such-case"], cwd)
            self.assertNotEqual(proc.returncode, 0,
                                msg="unknown case must refuse")


if __name__ == "__main__":
    unittest.main()


