# SPDX-License-Identifier: Apache-2.0
"""mb-llvm-bitcode-opt triad (INV-QUAL-007): writer/optimizer verifier gaps.

Lane audit of ``native-hs/llvm/`` (owned files only:
``LlvmBitcodeWriter.hs``, ``BitcodeOpt.hs``, ``LlvmCastEliminator.hs``,
``LlvmTypedClosureBuilder.hs``) against LLVM 21.1.8
(``llvm-bcanalyzer`` / ``opt -passes=verify`` / ``llvm-dis``) found
three real defects: the writer silently emitted bitcode LLVM rejects.

* D1 (writer, GEP struct indices): instruction ``getelementptr`` with
  an ``i64`` struct-step index fails verification (``Invalid indices
  for GEP pointer type!``); a non-constant ``i32`` struct-step index
  crashes ``opt`` outright; any index past a scalar step is rejected
  as ``invalid getelementptr indices``. Array, vector and pointer
  steps accept any integer width, and constant-expression ``ConstGep``
  is accepted with any width. Fix: ``validateFunc`` fails closed via
  ``Note [GEP Struct Indices]`` (``LlvmBitcodeWriter.hs``).
* D2 (writer, musttail): ``TailMustTail`` calls not in tail position,
  with a call/caller calling-convention mismatch, or to a vararg
  callee type fail verification (``musttail call must precede a ret
  with an optional bitcast`` / ``mismatched calling conv`` /
  ``mismatched varargs``). Fix: ``validateFunc`` pass 4 fails closed
  via ``Note [MustTail Validity]`` (``LlvmBitcodeWriter.hs``).
* D3 (eliminator, nested aggregates): ``normStructIdxs`` rewrote only
  top-level struct sources, so ``[N x S]``-sourced GEPs passed
  through with invalid ``i64`` struct-step indices. Fix: the precise
  nested walker via ``Note [Nested Struct Index Normalization]``
  (``LlvmCastEliminator.hs``) rewrites every struct-step constant to
  ``i32`` and keeps every other index verbatim.

Ground truth (all confirmed against LLVM 21.1.8 before fixing)::

  valid:   bitcast ptr->ptr, array/i64-pointer GEP steps, ConstGep
           with i64 indices, tailcc calls, direct calls whose record
           type disagrees with the callee declaration, musttail in
           tail position with matching CC to a non-vararg callee
           (including through one bitcast before ret).
  invalid: i64 struct-step index (verify rc=1), non-constant struct
           index (opt segfault), past-scalar index (rejected),
           musttail out of tail position / CC mismatch / vararg
           (verify rc=1 each).

Pre-fix baseline: the parent commit before the ``Note [MustTail
Validity]`` marker, resolved per lane instructions via
``git log --reverse --format=%P -S 'MustTail Validity'`` (no ``-n 1``,
falling back to ``HEAD`` when uncommitted). The regression legs below
compile the identical probe against those pre-change sources and show
the bad shapes emitting (exit 0) while ``opt -passes=verify`` rejects
or crashes on the output; the same probe against the fixed tree
refuses loudly with zero artifacts.

Out of scope (audited, no change): identity ``bitcast ptr to ptr``
is valid LLVM (kept, folded by the eliminator when typed);
``castCount`` metric semantics; ``ConstGep`` (accepted by LLVM as-is);
``bypassFunc`` retargets (prototype agreement already enforced);
``bcDeadSymbolElim`` roots/closure; ``TypedClosureBuilder`` (clean by
construction: ``i32`` field indices, ``TailNone`` calls).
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
    LLVM / "LlvmBitcodeWriter.hs",
    LLVM / "BitcodeOpt.hs",
    LLVM / "LlvmCastEliminator.hs",
    LLVM / "LlvmTypedClosureBuilder.hs",
]
# Transitive probe dependencies (read-only; never edited by this lane).
DEPS = [LLVM / "LlvmBitcodeAst.hs", LLVM / "Bitstream.hs"]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

BC_MAGIC = b"BC\xc0\xde"

# Bad shapes: must be refused post-fix (exit != 0, zero artifacts).
REFUSE_CASES = (
    "refuse-gep-i64",
    "refuse-gep-dyn",
    "refuse-gep-past-scalar",
    "refuse-musttail-pos",
    "refuse-musttail-cc",
    "refuse-musttail-va",
)

# Good shapes: must emit post-fix and pass every LLVM 21 verifier.
EMIT_CASES = (
    "emit-good-gep",
    "emit-good-musttail",
    "emit-good-musttail-bitcast",
    "emit-const-gep",
    "emit-nested",
    "emit-builder",
    "emit-pipeline-all",
)

# Probe argv case -> emitted .bc file name (the probe writes short names).
CASE_FILES = {
    "emit-good-gep": "good-gep.bc",
    "emit-good-musttail": "good-musttail.bc",
    "emit-good-musttail-bitcast": "good-musttail-bitcast.bc",
    "emit-const-gep": "const-gep.bc",
    "emit-nested": "nested.bc",
    "emit-builder": "builder.bc",
    "emit-pipeline-all": "pipeline-all.bc",
}


def _ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_GHC_DEFAULT,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _nix_develop() -> list[str] | None:
    if shutil.which("nix") is None:
        return None
    return ["nix", "--extra-experimental-features", "nix-command flakes",
            "develop", "--command"]


def _llvm_tools() -> dict[str, str | None]:
    """Resolve opt/llvm-bcanalyzer/llvm-dis via PATH or nix develop."""
    tools: dict[str, str | None] = {
        tool: shutil.which(tool)
        for tool in ("opt", "llvm-bcanalyzer", "llvm-dis")
    }
    missing = [t for t, p in tools.items() if p is None]
    if missing and _nix_develop() is not None:
        prefix = " ".join(_nix_develop())
        for tool in missing:
            tools[tool] = "%s %s" % (prefix, tool)
    return tools


def _resolve_parent_rev() -> str:
    """Parent commit before the Note marker (lane instruction form).

    ``git log --reverse --format=%P -S 'MustTail Validity'`` without
    ``-n 1``, falling back to ``HEAD`` when uncommitted (the marker is
    uncommitted, so history has no match and HEAD is returned).
    """
    try:
        proc = subprocess.run(
            ["git", "log", "--reverse", "--format=%P",
             "-S", "MustTail Validity", "--", "native-hs/llvm"],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120,
        )
    except (OSError, subprocess.TimeoutExpired):
        return "HEAD"
    for line in (proc.stdout or "").splitlines():
        toks = line.split()
        if toks:
            return toks[0]
    return "HEAD"


def _run(cmd: list[str], timeout_s: int, cwd: str | None = None,
         env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, cwd=cwd or str(ROOT), env=env,
                          stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=timeout_s)


PROBE_HS = r'''
-- Triad probe: one argv case per line (emit / refuse / print).
module Main where

import LlvmBitcodeAst
import LlvmBitcodeWriter
import LlvmCastEliminator (eliminateCastSoup)
import BitcodeOpt

import qualified Data.Map.Strict as Map
import qualified Data.ByteString as BS
import Control.Exception (evaluate)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

i64, i32 :: LlvmType
i64 = TyInt 64
i32 = TyInt 32

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

c32 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)

sty :: LlvmType
sty = TyStruct False [i64, TyPtr]

mkFun :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])]
      -> [LlvmBlock] -> LlvmFunc
mkFun n cc rt ps blks = LlvmFunc
  { funName = n, funLinkage = LExternal, funVisibility = VDefault
  , funCallConv = cc, funRetType = rt, funParams = ps
  , funRetAttrs = [], funAttrs = [], funSection = Nothing
  , funAlign = Nothing, funUnnamedAddr = UANone
  , funPrefixData = Nothing, funBody = Just blks
  }

mkMod :: [LlvmGlobal] -> [LlvmFunc] -> LlvmModule
mkMod gs fs = LlvmModule
  { modTriple = "", modDataLayout = "", modSourceFile = "triad"
  , modGlobals = gs, modAliases = [], modFuncs = fs
  , modThinLtoSummary = False
  }

decl :: String -> CallConv -> LlvmType -> [LlvmType] -> LlvmFunc
decl n cc rt ps =
  (mkFun n cc rt (map (, []) ps) []) { funBody = Nothing }

gepFun :: String -> [LlvmValue] -> LlvmFunc
gepFun n idxs = mkFun n CCC TyPtr [(TyPtr, [])]
  [ LlvmBlock "entry"
    [ IGetElementPtr True sty (ValArg 0) idxs
    , ILoad TyPtr (ValTmp 0) (Just 8) False
    , IRet (Just (TyPtr, ValTmp 1))
    ]
  ]

goodGep, goodMusttail, goodMusttailBitcast :: LlvmModule
goodGep = mkMod [] [gepFun "good_gep" [c64 0, c32 1]]
goodMusttail = mkMod []
  [ decl "callee" CCGhc i64 [i64]
  , mkFun "good_musttail" CCGhc i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (TyFun i64 [i64] False)
          (ValGlobal "callee") [ValArg 0] []
      , IRet (Just (i64, ValTmp 0))
      ]
    ]
  ]
goodMusttailBitcast = mkMod []
  [ decl "callee" CCGhc i64 [i64]
  , mkFun "good_musttail_cast" CCGhc i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (TyFun i64 [i64] False)
          (ValGlobal "callee") [ValArg 0] []
      , ICast CBitCast (ValTmp 0) i64
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]

constGep :: LlvmModule
constGep =
  let g1 = LlvmGlobal "sglob" LInternal VDefault True sty
             (Just (ConstStruct [ConstInt i64 7, ConstGlobalAddr "sglob"]))
             Nothing (Just 8) UANone []
      g2 = LlvmGlobal "p2" LInternal VDefault True TyPtr
             (Just (ConstGep True sty (ConstGlobalAddr "sglob")
                     [ConstInt i64 0, ConstInt i64 1]))
             Nothing (Just 8) UANone []
  in mkMod [g1, g2]
     [ mkFun "main" CCC i32 []
       [LlvmBlock "entry" [IRet (Just (i32, c32 0))]]
     ]

nestedRaw :: LlvmModule
nestedRaw =
  let fty = TyArray 2 (TyStruct False [i64, TyPtr])
      g = LlvmGlobal "arr" LInternal VDefault True fty
            (Just (ConstArray
              [ ConstStruct [ConstInt i64 1, ConstGlobalAddr "ext"]
              , ConstStruct [ConstInt i64 3, ConstGlobalAddr "ext"]
              ]))
            Nothing (Just 8) UANone []
  in mkMod [ LlvmGlobal "ext" LExternal VDefault True TyPtr
               Nothing Nothing Nothing UANone []
           , g
           ]
     [ mkFun "nested_gep" CCC i64 [(TyPtr, [])]
       [ LlvmBlock "entry"
         [ IGetElementPtr True fty (ValGlobal "arr") [c64 0, c64 1, c64 1]
         , ILoad i64 (ValTmp 0) (Just 8) False
         , IRet (Just (i64, ValTmp 1))
         ]
       ]
     ]

nested :: LlvmModule
nested = eliminateCastSoup nestedRaw

builderMod :: LlvmModule
builderMod =
  let conTy = TyStruct False [i64, TyPtr, i64]
      con = LlvmGlobal "con1" LInternal VDefault True conTy
              (Just (ConstStruct [ ConstInt i64 1
                                , ConstGlobalAddr "ext_fn"
                                , ConstInt i64 7
                                ]))
              Nothing (Just 8) UANone []
  in mkMod [con]
     [ decl "ext_fn" CCFast TyPtr [TyPtr]
     , mkFun "use_con" CCC TyPtr []
       [ LlvmBlock "entry"
         [ IGetElementPtr True conTy (ValGlobal "con1") [c64 0, c32 1]
         , ILoad TyPtr (ValTmp 0) (Just 8) False
         , ICall TailNone CCFast (TyFun TyPtr [TyPtr] False)
             (ValGlobal "ext_fn") [ValTmp 1] []
         , IRet (Just (TyPtr, ValTmp 2))
         ]
       ]
     ]

pipeMod :: LlvmModule
pipeMod = mkMod []
  [ (mkFun "dead_helper" CCC i64 []
      [LlvmBlock "entry" [IRet (Just (i64, c64 0))]])
    { funLinkage = LInternal }
  , mkFun "main" CCC i64 []
    [ LlvmBlock "entry"
      [ IBinop BAdd [] i64 (c64 1) (c64 2)
      , IBinop BMul [] i64 (ValTmp 0) (c64 10)
      , IBinop BXor [] i64 (ValTmp 1) (ValTmp 1)
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]

pipeAll :: (LlvmModule, OptStats)
pipeAll = case runBitcodePipeline ["all"] pipeMod of
  Right r -> r
  Left e -> error ("pipeline failed: " ++ e)

poisonMod :: LlvmModule
poisonMod = mkMod []
  [ mkFun "poi" CCC i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ IBinop BShl [] i64 (c64 1) (c64 64)
      , IBinop BAdd [] i64 (ValTmp 0) (c64 0)
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]

-- Fully force the encoding before creating the file, so a refused
-- module leaves zero artifacts (no empty .bc behind).
emit :: FilePath -> LlvmModule -> IO ()
emit fp m = do
  let bs = encodeModule m
  _ <- evaluate (BS.length bs)
  BS.writeFile fp bs

refuseGepI64, refuseGepDyn, refuseGepPastScalar :: LlvmModule
refuseGepI64 = mkMod [] [gepFun "x" [c64 0, c64 1]]
refuseGepDyn = mkMod []
  [ (gepFun "x" [c32 0, ValArg 0])
    { funParams = [(TyPtr, []), (i32, [])] }
  ]
refuseGepPastScalar = mkMod []
  [ mkFun "x" CCC TyPtr [(TyPtr, [])]
    [ LlvmBlock "entry"
      [ IGetElementPtr True i64 (ValArg 0) [c64 0, c64 1]
      , IRet (Just (TyPtr, ValTmp 0))
      ]
    ]
  ]

refuseMusttailPos, refuseMusttailCc, refuseMusttailVa :: LlvmModule
refuseMusttailPos = mkMod []
  [ decl "callee" CCGhc i64 [i64]
  , mkFun "x" CCGhc i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCGhc (TyFun i64 [i64] False)
          (ValGlobal "callee") [ValArg 0] []
      , IBinop BAdd [] i64 (ValTmp 0) (c64 1)
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]
refuseMusttailCc = mkMod []
  [ decl "callee" CCC i64 [i64]
  , mkFun "x" CCFast i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCC (TyFun i64 [i64] False)
          (ValGlobal "callee") [ValArg 0] []
      , IRet (Just (i64, ValTmp 0))
      ]
    ]
  ]
refuseMusttailVa = mkMod []
  [ decl "vacallee" CCC i64 [i64]
  , mkFun "x" CCC i64 [(i64, [])]
    [ LlvmBlock "entry"
      [ ICall TailMustTail CCC (TyFun i64 [i64] True)
          (ValGlobal "vacallee") [ValArg 0] []
      , IRet (Just (i64, ValTmp 0))
      ]
    ]
  ]

cases :: Map.Map String (IO ())
cases = Map.fromList
  [ ("emit-good-gep", emit "good-gep.bc" goodGep)
  , ("emit-good-musttail", emit "good-musttail.bc" goodMusttail)
  , ("emit-good-musttail-bitcast",
     emit "good-musttail-bitcast.bc" goodMusttailBitcast)
  , ("emit-const-gep", emit "const-gep.bc" constGep)
  , ("emit-nested", emit "nested.bc" nested)
  , ("emit-builder", emit "builder.bc" builderMod)
  , ("emit-pipeline-all",
     emit "pipeline-all.bc" (fst pipeAll)
     >> putStrLn ("STATS " ++ show (snd pipeAll))
     >> putStrLn ("FOLDED " ++ show (funBody (last (modFuncs (fst pipeAll))))))
  , ("refuse-gep-i64", emit "refuse-gep-i64.bc" refuseGepI64)
  , ("refuse-gep-dyn", emit "refuse-gep-dyn.bc" refuseGepDyn)
  , ("refuse-gep-past-scalar",
     emit "refuse-gep-past-scalar.bc" refuseGepPastScalar)
  , ("refuse-musttail-pos",
     emit "refuse-musttail-pos.bc" refuseMusttailPos)
  , ("refuse-musttail-cc", emit "refuse-musttail-cc.bc" refuseMusttailCc)
  , ("refuse-musttail-va", emit "refuse-musttail-va.bc" refuseMusttailVa)
  , ("print-normalized",
     putStrLn ("NORM " ++ show (funBody (last (modFuncs nested)))))
  , ("print-pipeline-unknown",
     putStrLn ("UNKNOWN " ++ show (runBitcodePipeline ["bogus"] pipeMod)))
  , ("print-pipeline-poison",
     let (m', _) = bcConstProp poisonMod
     in putStrLn ("POISON " ++ show (funBody (head (modFuncs m')))))
  ]

main :: IO ()
main = do
  args <- getArgs
  mapM_ run args
  where
    run name = case Map.lookup name cases of
      Nothing -> do
        hPutStrLn stderr ("unknown case: " ++ name)
        exitFailure
      Just act -> act
'''


class _ProbeBuild:
    """Compile the embedded probe once against worktree and HEAD sources."""

    workdir: Path | None = None
    probe: Path | None = None
    head_probe: Path | None = None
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
        cls.tools = _llvm_tools()
        if any(v is None for v in cls.tools.values()):
            cls.skipped = "no LLVM 21 tools (opt/llvm-bcanalyzer/llvm-dis)"
            return
        try:
            cls._build_all()
        except (OSError, subprocess.TimeoutExpired,
                subprocess.CalledProcessError) as exc:
            cls.skipped = "probe build failed: %s" % exc

    @classmethod
    def _build_all(cls) -> None:
        workdir = Path(tempfile.mkdtemp(prefix="mb-llvm-bitcode-opt-"))
        cls.workdir = workdir
        main_hs = workdir / "TriadProbe.hs"
        main_hs.write_text(PROBE_HS, encoding="utf-8")
        ghc = cls.ghc
        assert ghc is not None
        # -O0: the probe is a throwaway test harness (behavior is
        # identical either way); the strict -Wall -Werror gate on the
        # owned modules themselves is verified separately.
        base = [ghc, "--make", "-O0", "-j2"]
        # Worktree probe: the fixed owned modules.
        out = workdir / "out-work"
        out.mkdir()
        proc = _run(base + ["-inative-hs/llvm", str(main_hs),
                            "-outputdir", str(out),
                            "-o", str(workdir / "probe")], 600)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, base,
                proc.stdout, proc.stderr)
        cls.probe = workdir / "probe"
        # HEAD probe: identical probe source against pre-change modules
        # (parent commit before the Note marker, HEAD when uncommitted).
        rev = _resolve_parent_rev()
        headsrc = workdir / "headsrc"
        headsrc.mkdir()
        for mod in OWNED + DEPS:
            rel = mod.relative_to(ROOT).as_posix()
            show = _run(["git", "show", "%s:%s" % (rev, rel)], 120)
            if show.returncode != 0:
                raise subprocess.CalledProcessError(
                    show.returncode, ["git", "show"],
                    show.stdout, show.stderr)
            (headsrc / mod.name).write_bytes(show.stdout)
        headout = workdir / "out-head"
        headout.mkdir()
        head_main = workdir / "TriadProbeHead.hs"
        head_main.write_text(PROBE_HS, encoding="utf-8")
        proc = _run(base + ["-i" + str(headsrc), str(head_main),
                            "-outputdir", str(headout),
                            "-o", str(workdir / "probe-head")], 600)
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, base,
                proc.stdout, proc.stderr)
        cls.head_probe = workdir / "probe-head"

    @classmethod
    def run_probe(cls, binary: Path, case: str,
                  cwd: Path) -> subprocess.CompletedProcess:
        return _run([str(binary), case], 300, cwd=str(cwd))

    @classmethod
    def verify_many(cls, wanted: dict[str, Path]) -> dict[str, tuple[int, str]]:
        """Batch bcanalyzer + opt verify + llvm-dis over .bc (one shell).

        ``wanted`` maps probe case name to its ``.bc`` path. Returns
        {case: (0 on full pass, verifier/disassembler text)}. The
        oracle is the independent LLVM 21 toolchain, never the probe
        that emitted the bytes.
        """
        assert cls.workdir is not None
        assert wanted, "verify_many needs at least one .bc"
        via_nix = (cls.tools.get("opt") or "").startswith("nix ")
        opt = "opt" if via_nix else cls.tools["opt"]
        bca = "llvm-bcanalyzer" if via_nix else cls.tools["llvm-bcanalyzer"]
        dis = "llvm-dis" if via_nix else cls.tools["llvm-dis"]
        first = next(iter(wanted.values())).parent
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
        if via_nix:
            devel = _nix_develop()
            assert devel is not None
            cmd = devel + ["sh", "-c", "cd %s; " % first
                           + "; ".join(script)]
        else:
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


def _require_probe(test: unittest.TestCase) -> None:
    _ProbeBuild.ensure()
    if _ProbeBuild.skipped is not None:
        test.skipTest(_ProbeBuild.skipped)
    assert _ProbeBuild.probe is not None
    assert _ProbeBuild.head_probe is not None


class BitcodeOptRegressionTest(unittest.TestCase):
    """Failing-first: bad shapes emit pre-fix, refused post-fix."""

    def test_refusals_fail_loudly_post_fix(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        assert _ProbeBuild.workdir is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-opt-neg-") as tmp:
            cwd = Path(tmp)
            for case in REFUSE_CASES:
                with self.subTest(case=case):
                    proc = _ProbeBuild.run_probe(
                        _ProbeBuild.probe, case, cwd)
                    self.assertNotEqual(
                        proc.returncode, 0,
                        msg="%s must be refused" % case)
                    err = (proc.stderr or b"").decode("utf-8", "replace")
                    self.assertIn("LlvmBitcodeWriter:", err,
                                  msg="%s must fail via werr" % case)
                    self.assertFalse(
                        (cwd / (case + ".bc")).exists(),
                        msg="%s must leave zero artifacts" % case)

    def test_bad_shapes_emit_pre_fix_but_fail_verify(self) -> None:
        """Pre-change modules emit the bad shapes; opt rejects them.

        The oracle is the independent LLVM 21 verifier, not the
        probe itself: byte-level ``.bc`` is only produced pre-fix.
        """
        _require_probe(self)
        assert _ProbeBuild.head_probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-opt-pre-") as tmp:
            cwd = Path(tmp)
            emitted: dict[str, Path] = {}
            for case in REFUSE_CASES:
                with self.subTest(case=case):
                    proc = _ProbeBuild.run_probe(
                        _ProbeBuild.head_probe, case, cwd)
                    self.assertEqual(
                        proc.returncode, 0,
                        msg="pre-fix probe must emit %s" % case)
                    bc = cwd / (case + ".bc")
                    self.assertTrue(bc.is_file())
                    emitted[case] = bc
            verdicts = _ProbeBuild.verify_many(emitted)
            for case in REFUSE_CASES:
                with self.subTest(case=case):
                    stem = case
                    rc, text = verdicts[stem]
                    self.assertNotEqual(
                        rc, 0,
                        msg="pre-fix %s bitcode must fail LLVM 21 verify"
                        % case)


class BitcodeOptPositiveTest(unittest.TestCase):
    """Valid inputs keep working end to end through LLVM 21."""

    def test_good_shapes_emit_and_verify(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-opt-pos-") as tmp:
            cwd = Path(tmp)
            emitted: dict[str, Path] = {}
            for case in EMIT_CASES:
                with self.subTest(case=case):
                    proc = _ProbeBuild.run_probe(
                        _ProbeBuild.probe, case, cwd)
                    self.assertEqual(
                        proc.returncode, 0,
                        msg="%s must emit: %s" % (
                            case, (proc.stderr or b"").decode(
                                "utf-8", "replace")[-1000:]))
                    bc = cwd / CASE_FILES[case]
                    self.assertTrue(bc.is_file(),
                                    msg="%s must write %s" % (
                                        case, CASE_FILES[case]))
                    blob = bc.read_bytes()
                    self.assertTrue(blob.startswith(BC_MAGIC),
                                    msg="%s must carry wrapper magic" % case)
                    emitted[case] = bc
            verdicts = _ProbeBuild.verify_many(emitted)
            for case in EMIT_CASES:
                with self.subTest(case=case):
                    rc, text = verdicts[case]
                    self.assertEqual(
                        rc, 0,
                        msg="%s must pass bcanalyzer/verify/dis:\n%s"
                        % (case, text[-2000:]))

    def test_emit_is_deterministic(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-opt-det-") as tmp:
            first = Path(tmp) / "one"
            second = Path(tmp) / "two"
            first.mkdir()
            second.mkdir()
            _ProbeBuild.run_probe(_ProbeBuild.probe, "emit-good-gep",
                                  first)
            _ProbeBuild.run_probe(_ProbeBuild.probe, "emit-good-gep",
                                  second)
            self.assertEqual(
                (first / "good-gep.bc").read_bytes(),
                (second / "good-gep.bc").read_bytes(),
                msg="same module must encode byte-identically")

    def test_nested_struct_step_normalized(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-opt-norm-") as tmp:
            proc = _ProbeBuild.run_probe(_ProbeBuild.probe,
                                         "print-normalized", Path(tmp))
            self.assertEqual(proc.returncode, 0)
            text = (proc.stdout or b"").decode("utf-8", "replace")
            # Array step keeps i64, struct step becomes i32.
            self.assertIn(
                "[ValConst (ConstInt (TyInt 64) 0),"
                "ValConst (ConstInt (TyInt 64) 1),"
                "ValConst (ConstInt (TyInt 32) 1)]", text,
                msg="nested struct step must normalize to i32")

    def test_pipeline_all_folds_drops_and_prunes(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-opt-pipe-") as tmp:
            proc = _ProbeBuild.run_probe(_ProbeBuild.probe,
                                         "emit-pipeline-all", Path(tmp))
            self.assertEqual(proc.returncode, 0,
                             msg="pipeline probe must run")
            text = (proc.stdout or b"").decode("utf-8", "replace")
            stats = [ln for ln in text.splitlines()
                     if ln.startswith("STATS ")]
            self.assertEqual(len(stats), 1)
            # add/mul/xor fold (4 facts incl. the ret substitution),
            # the three dead producers drop, the dead helper prunes.
            self.assertIn("optConstFolded = 4", stats[0])
            self.assertIn("optDceRemoved = 3", stats[0])
            self.assertIn("optDevirtCount = 0", stats[0])
            self.assertIn("optPrunedDead = 1", stats[0])
            folded = [ln for ln in text.splitlines()
                      if ln.startswith("FOLDED ")]
            self.assertEqual(len(folded), 1)
            # add 1 2, mul 3 10 all folded through to ret 30.
            self.assertIn("ConstInt (TyInt 64) 30", folded[0])


class BitcodeOptNegativeTest(unittest.TestCase):
    """Corrupt, out-of-contract and unknown inputs fail closed."""

    def test_unknown_pass_name_is_left(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-opt-unk-") as tmp:
            proc = _ProbeBuild.run_probe(_ProbeBuild.probe,
                                         "print-pipeline-unknown",
                                         Path(tmp))
            self.assertEqual(proc.returncode, 0)
            text = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn('UNKNOWN Left "unknown pass: bogus"', text)

    def test_poison_shift_not_folded(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-opt-poi-") as tmp:
            proc = _ProbeBuild.run_probe(_ProbeBuild.probe,
                                         "print-pipeline-poison",
                                         Path(tmp))
            self.assertEqual(proc.returncode, 0)
            text = (proc.stdout or b"").decode("utf-8", "replace")
            # Shift by the width is poison: never folded, and no bogus
            # constant fact may leak into later operands.
            self.assertIn("BShl", text)
            self.assertIn("ValTmp 0", text)

    def test_refusal_names_rule_and_leaves_no_artifact(self) -> None:
        _require_probe(self)
        assert _ProbeBuild.probe is not None
        with tempfile.TemporaryDirectory(
                prefix="mb-llvm-bitcode-opt-msg-") as tmp:
            cwd = Path(tmp)
            proc = _ProbeBuild.run_probe(_ProbeBuild.probe,
                                         "refuse-musttail-cc", cwd)
            self.assertNotEqual(proc.returncode, 0)
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertIn("musttail call with calling convention", err)
            self.assertEqual(list(cwd.glob("*.bc")), [])


if __name__ == "__main__":
    unittest.main()



