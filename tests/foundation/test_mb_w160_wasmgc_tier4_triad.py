#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: mutable byte-array reads and sizes (w160).

Defect (fixed in this slice, owned file
``native-hs/wasmgc/MstgToWasmGc.hs``): the four read/size spellings
genuine ``.hs`` buffer code needs constantly -- ``readWord8Array#``
(the mutable twin of ``indexWord8Array#``), ``sizeofByteArray#``,
``sizeofMutableByteArray#``, and ``getSizeofMutableByteArray#``
(state-paired size query) -- hit the stock ``unsupported primop``
refusal on the WasmGC lane, while the JVM lane already lowers all
four (``MstgToJvmClass`` ``byteRead``/``byteArrLength``) and the
slice's own ``arrayPrimopTable`` (``WasmGcArraySimd``) already pins
the ``readWord8Array#``/``sizeofByteArray#`` lowerings the backend
refused: a pure multibackend parity gap.

Fix (same owned file, see Note [Mutable byte reads and sizes in
WasmGC]):

* ``readWord8Array#`` evaluates its array and index and emits
  ``array.get_u`` plus ``i64.extend_i32_u`` (unsigned: a byte above
  ``127`` reads back unchanged, never sign-extended);
* each size query evaluates its array and emits ``array.len`` plus
  ``i64.extend_i32_u``; the state-paired query erases its ``State#``
  lane exactly like every other state primop row, so the site
  carries the single ``int`` value lane;
* value-only arities after ``stripVoidStateArgs`` (read ``2``, each
  size query ``1``) and the single ``int`` result sort, refusing
  with the stock messages on bad arity, non-heap operands, and
  literals;
* real ``ByteArray#``/``MutableByteArray#`` binders declare
  ``"unlifted"`` (``StgToMstg.repJ`` renders both as ``"unlifted"``),
  so ``checkBinderRep`` admits an ``"unlifted"`` declaration where
  the computed sort is ``RByteArr`` -- the exact ``sameRaw RExtern
  RSyncCell`` precedent for cell binders. The computed sort alone
  gates uses, so a genuine ``Addr#`` still refuses at every
  byte-array gate, and a ``ref:ByteArr`` declaration over a computed
  non-array value still refuses in the other direction.

``WasmGcArraySimd`` gains the two mutable size-query rows (the table
now pins ``14`` lowerings) and ``WasmGcArraySimdCheck`` asserts both
new arities. ``native-hs/clr/`` and ``native-hs/llvm/`` are untouched
in this slice (sparse worktree lacks both trees).

Triad layout (INV-QUAL-007), all on self-authored in-memory MSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: the exact failing-first shapes -- a mutable
  write/read round trip through a byte above ``127``, the mutable
  size, the frozen size, and the state-paired size query -- compile,
  verify and simulate to the expected values (refused before the
  fix);
* positive (+): the index-``0`` boundary, an ``"unlifted"``-declared
  let binder (the real ``StgToMstg`` shape), an ``"unlifted"``
  case binder proving the ``checkBinderRep`` tolerance fires, the
  empty-array size, a frozen write/index/size combination
  exercising new rows alongside old ones, an explicit trailing
  state token, and a size that is stable across writes;
* negative (-): bad arities on every new spelling, unboxed/literal
  operands, a genuine ``Addr#`` operand (soundness pin for the
  tolerance), ``ref:ByteArr``/``"unlifted"`` declarations over
  computed integers (narrowness pins), plus the out-of-bounds read
  trapping fail-closed in the oracle.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Pinned GHC (Makefile ``PINNED_GHC ?= ...``); ``$PINNED_GHC`` and
# ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

# Mandated make binary (realized store path); ``PATH`` make is the
# fallback.
MANDATED_MAKES = (
    "/nix/store/306s97mvw5slpgg7hnb26xy37dhy4xk0-gnumake-4.4.1/bin/make",
    "/nix/store/531m4zdgqpmqnfqi19y3lj4rnkh98yy0-gnumake-4.4.1/bin/make",
)

PROBE = """-- SPDX-License-Identifier: Apache-2.0
-- | w160 probe: mutable byte-array reads and sizes.
module Main (main) where

import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcBinaryWriter (writeWasm)
import WasmGcSimOracle (SimOutcome (..), runWasmBytes, runWasmModule)
import WasmGcVerifier (verifyWasmModule)

intR :: MstgRep
intR = MstgRep "int"

byteArrR :: MstgRep
byteArrR = MstgRep "ref:ByteArr"

unliftedR :: MstgRep
unliftedR = MstgRep "unlifted"

addrR :: MstgRep
addrR = MstgRep "addr"

glob :: String -> MstgIdent
glob name = MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing

bnd :: MstgIdent -> [MstgRep] -> MstgBinder
bnd ident reps = MstgBinder ident reps Nothing

lI :: String -> Integer -> MstgBinder
lI name ord = MstgBinder (localIdent name ord) [intR] Nothing

lB :: String -> Integer -> MstgBinder
lB name ord = MstgBinder (localIdent name ord) [byteArrR] Nothing

lU :: String -> Integer -> MstgBinder
lU name ord = MstgBinder (localIdent name ord) [unliftedR] Nothing

num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

var :: MstgIdent -> MstgArg
var = MVarArg

evar :: MstgIdent -> MstgExpr
evar = MVar

iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intR] Nothing

xop :: String -> [MstgArg] -> [MstgRep] -> MstgExpr
xop op args reps = MOp (MPrimOp op) args reps Nothing

mlet :: MstgBinder -> MstgRhs -> MstgExpr -> MstgExpr
mlet binder rhs body = MLet False [MstgBind binder rhs] body

thunkOf :: MstgExpr -> MstgRhs
thunkOf = MThunk

caseInt :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
caseInt scrut binder alts = MCase scrut binder (MPrimAlt intR) alts

defAlt :: [MstgBinder] -> MstgExpr -> MstgAlt
defAlt binders body = MstgAlt MDefaultAlt binders body

mkModule :: [MstgBinder] -> MstgExpr -> MstgModule
mkModule params body =
  MstgModule
    { mstgUnit = "main"
    , mstgName = "Main"
    , mstgTarget = "wasmgc"
    , mstgJstgVersion = "3.0"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems =
        [ MBindGroup True
            [ MstgBind
                (bnd (glob "main") [])
                (MClosure "updatable" "dont-care" [] params body (Just [intR]) Nothing)
            ]
        ]
    }

-- | Regression: mutable write/read round trip through byte 200
-- (above 127: the unsigned read must yield 200, refused before).
roundMod :: MstgModule
roundMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    caseInt (xop "writeWord8Array#" [var (localIdent "m" 1), num 2, num 200] [intR]) (lI "w" 2) $
      [ defAlt [] $
          mlet (lI "r" 3) (thunkOf (xop "readWord8Array#" [var (localIdent "m" 1), num 2] [intR])) $
            evar (localIdent "r" 3)
      ]

-- | Regression: mutable size of a fresh 8-byte array (refused before).
msizeMod :: MstgModule
msizeMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    mlet (lI "n" 2) (thunkOf (xop "sizeofMutableByteArray#" [var (localIdent "m" 1)] [intR])) $
      evar (localIdent "n" 2)

-- | Regression: frozen size of a frozen 8-byte array (refused before).
fsizeMod :: MstgModule
fsizeMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    mlet (lB "f" 2) (thunkOf (xop "unsafeFreezeByteArray#" [var (localIdent "m" 1)] [byteArrR])) $
      mlet (lI "n" 3) (thunkOf (xop "sizeofByteArray#" [var (localIdent "f" 2)] [intR])) $
        evar (localIdent "n" 3)

-- | Regression: state-paired size query (refused before).
gsizeMod :: MstgModule
gsizeMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    mlet (lI "n" 2) (thunkOf (xop "getSizeofMutableByteArray#" [var (localIdent "m" 1)] [intR])) $
      evar (localIdent "n" 2)

-- | Positive: index-0 boundary round trip.
zeroMod :: MstgModule
zeroMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 4] [byteArrR])) $
    caseInt (xop "writeWord8Array#" [var (localIdent "m" 1), num 0, num 65] [intR]) (lI "w" 2) $
      [ defAlt [] $
          mlet (lI "r" 3) (thunkOf (xop "readWord8Array#" [var (localIdent "m" 1), num 0] [intR])) $
            evar (localIdent "r" 3)
      ]

-- | Positive: the real StgToMstg binder shape -- an "unlifted"
-- declaration over a computed byte array -- compiles and reads back.
unliftedMod :: MstgModule
unliftedMod = mkModule [] $
  mlet (lU "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    caseInt (xop "writeWord8Array#" [var (localIdent "m" 1), num 1, num 66] [intR]) (lI "w" 2) $
      [ defAlt [] $
          mlet (lI "r" 3) (thunkOf (xop "readWord8Array#" [var (localIdent "m" 1), num 1] [intR])) $
            evar (localIdent "r" 3)
      ]

-- | Positive: the empty array has size 0.
emptyMod :: MstgModule
emptyMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 0] [byteArrR])) $
    mlet (lI "n" 2) (thunkOf (xop "sizeofMutableByteArray#" [var (localIdent "m" 1)] [intR])) $
      evar (localIdent "n" 2)

-- | Positive: frozen write/index/size combination -- new rows with old
-- rows: 7 + 9 + 4 = 20.
frozenMod :: MstgModule
frozenMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 4] [byteArrR])) $
    caseInt (xop "writeWord8Array#" [var (localIdent "m" 1), num 0, num 7] [intR]) (lI "w0" 2) $
      [ defAlt [] $
          caseInt (xop "writeWord8Array#" [var (localIdent "m" 1), num 3, num 9] [intR]) (lI "w1" 3) $
            [ defAlt [] $
                mlet (lB "f" 4) (thunkOf (xop "unsafeFreezeByteArray#" [var (localIdent "m" 1)] [byteArrR])) $
                  mlet (lI "a" 5) (thunkOf (xop "indexWord8Array#" [var (localIdent "f" 4), num 0] [intR])) $
                    mlet (lI "b" 6) (thunkOf (xop "indexWord8Array#" [var (localIdent "f" 4), num 3] [intR])) $
                      mlet (lI "n" 7) (thunkOf (xop "sizeofByteArray#" [var (localIdent "f" 4)] [intR])) $
                        mlet (lI "s" 8) (thunkOf (iop "+#" [var (localIdent "a" 5), var (localIdent "b" 6)])) $
                          iop "+#" [var (localIdent "s" 8), var (localIdent "n" 7)]
            ]
      ]

-- | Positive: an explicit trailing state token erases before the
-- arity gate (the stock erased-state convention).
erasedMod :: MstgModule
erasedMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    caseInt (xop "writeWord8Array#" [var (localIdent "m" 1), num 2, num 200] [intR]) (lI "w" 2) $
      [ defAlt [] $
          mlet (lI "r" 3) (thunkOf (xop "readWord8Array#" [var (localIdent "m" 1), num 2, MLitArg NullAddrLit] [intR])) $
            evar (localIdent "r" 3)
      ]

-- | Positive: writes do not change the mutable size.
stableMod :: MstgModule
stableMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 4] [byteArrR])) $
    caseInt (xop "writeWord8Array#" [var (localIdent "m" 1), num 0, num 7] [intR]) (lI "w" 2) $
      [ defAlt [] $
          mlet (lI "n" 3) (thunkOf (xop "sizeofMutableByteArray#" [var (localIdent "m" 1)] [intR])) $
            evar (localIdent "n" 3)
      ]

-- | Positive: an "unlifted" case binder over a byte-array scrutinee
-- exercises the checkBinderRep tolerance, then reads through it.
polyMod :: MstgModule
polyMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    MCase (evar (localIdent "m" 1)) (lU "c" 2) MPolyAlt
      [ MstgAlt MDefaultAlt [] (xop "sizeofByteArray#" [var (localIdent "c" 2)] [intR]) ]

-- | Negative fixtures: each must refuse with the documented fragment.
readArityMod :: MstgModule
readArityMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    xop "readWord8Array#" [var (localIdent "m" 1)] [intR]

readArity3Mod :: MstgModule
readArity3Mod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    xop "readWord8Array#" [var (localIdent "m" 1), num 0, num 1] [intR]

sizeArityMod :: MstgModule
sizeArityMod = mkModule [lB "f" 9] $
  xop "sizeofByteArray#" [var (localIdent "f" 9), num 0] [intR]

gsizeArityMod :: MstgModule
gsizeArityMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    xop "getSizeofMutableByteArray#" [] [intR]

unboxedReadMod :: MstgModule
unboxedReadMod = mkModule [lI "t" 1] $
  xop "readWord8Array#" [var (localIdent "t" 1), num 0] [intR]

litReadMod :: MstgModule
litReadMod = mkModule [] $
  xop "readWord8Array#" [num 0, num 0] [intR]

aParam :: MstgBinder
aParam = MstgBinder (localIdent "a" 12) [addrR] Nothing

addrSizeMod :: MstgModule
addrSizeMod = mkModule [aParam] $
  xop "sizeofByteArray#" [var (localIdent "a" 12)] [intR]

-- | Negative: a ref:ByteArr case binder over a computed integer
-- refuses (tolerance fires only toward byte arrays).
refCaseMod :: MstgModule
refCaseMod = mkModule [] $
  caseInt (iop "+#" [num 1, num 2]) (lB "x" 1)
    [ defAlt [] (MLit (NumberLit "int" "0")) ]

-- | Negative: an "unlifted" case binder over a computed integer
-- refuses (the tolerance is narrow to byte arrays).
unliftedCaseMod :: MstgModule
unliftedCaseMod = mkModule [] $
  caseInt (iop "+#" [num 1, num 2]) (lU "x" 1)
    [ defAlt [] (MLit (NumberLit "int" "0")) ]

-- | Negative: out-of-bounds read traps fail-closed in the oracle.
oobMod :: MstgModule
oobMod = mkModule [] $
  mlet (lB "m" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
    mlet (lI "r" 2) (thunkOf (xop "readWord8Array#" [var (localIdent "m" 1), num 8] [intR])) $
      evar (localIdent "r" 2)

runVals :: MstgModule -> Either String [Integer]
runVals mod_ = case compileModule wasmGcProfile mod_ (glob "main") of
  Left err -> Left err
  Right wm -> case verifyWasmModule wm of
    Left verr -> Left ("verify: " ++ verr)
    Right _ -> case (runWasmModule wm [], runWasmBytes (writeWasm wm) []) of
      (Right o1, Right o2)
        | outValues o1 == outValues o2 -> Right (outValues o1)
        | otherwise -> Left "sim/bytes disagree"
      (Left e, _) -> Left ("sim: " ++ e)
      (_, Left e) -> Left ("bytes: " ++ e)

refusesWith :: MstgModule -> String -> Bool
refusesWith mod_ frag = case compileModule wasmGcProfile mod_ (glob "main") of
  Left err -> frag `isInfixOf` err
  Right _ -> False
  where
    isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys
    tails [] = [[]]
    tails s@(_ : rest) = s : tails rest

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/mutable-roundtrip-200" (runVals roundMod == Right [200])
      , check "regression/mutable-size-8" (runVals msizeMod == Right [8])
      , check "regression/frozen-size-8" (runVals fsizeMod == Right [8])
      , check "regression/state-paired-size-8" (runVals gsizeMod == Right [8])
      , check "positive/boundary-zero-65" (runVals zeroMod == Right [65])
      , check "positive/unlifted-binder-66" (runVals unliftedMod == Right [66])
      , check "positive/empty-size-0" (runVals emptyMod == Right [0])
      , check "positive/frozen-combined-20" (runVals frozenMod == Right [20])
      , check "positive/trailing-state-erased-200" (runVals erasedMod == Right [200])
      , check "positive/size-stable-after-write-4" (runVals stableMod == Right [4])
      , check "positive/unlifted-case-binder-8" (runVals polyMod == Right [8])
      , check "negative/read-arity-1" (refusesWith readArityMod "primop arity disagrees")
      , check "negative/read-arity-3" (refusesWith readArity3Mod "primop arity disagrees")
      , check "negative/size-arity-2" (refusesWith sizeArityMod "primop arity disagrees")
      , check "negative/gsize-arity-0" (refusesWith gsizeArityMod "primop arity disagrees")
      , check "negative/read-unboxed-operand" (refusesWith unboxedReadMod "argument sort disagrees")
      , check "negative/read-literal-operand" (refusesWith litReadMod "argument sort disagrees")
      , check "negative/size-addr-operand" (refusesWith addrSizeMod "argument sort disagrees")
      , check "negative/refbytearr-case-binder" (refusesWith refCaseMod "binder rep disagrees")
      , check "negative/unlifted-case-binder" (refusesWith unliftedCaseMod "binder rep disagrees")
      ]
  -- Out-of-bounds reads trap in the oracle (fail closed, never a value).
  trapOk <- case compileModule wasmGcProfile oobMod (glob "main") of
    Left _ -> pure False
    Right wm -> case runWasmModule wm [] of
      Left _ -> check "negative/oob-read-traps" True
      Right out -> check ("negative/oob-read-traps (yielded " ++ show (outValues out) ++ ")") False
  if and results && trapOk
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w160 mutable byte-array reads and sizes"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/mutable-roundtrip-200",
    "PASS regression/mutable-size-8",
    "PASS regression/frozen-size-8",
    "PASS regression/state-paired-size-8",
)

POSITIVE_LINES = (
    "PASS positive/boundary-zero-65",
    "PASS positive/unlifted-binder-66",
    "PASS positive/empty-size-0",
    "PASS positive/frozen-combined-20",
    "PASS positive/trailing-state-erased-200",
    "PASS positive/size-stable-after-write-4",
    "PASS positive/unlifted-case-binder-8",
)

NEGATIVE_LINES = (
    "PASS negative/read-arity-1",
    "PASS negative/read-arity-3",
    "PASS negative/size-arity-2",
    "PASS negative/gsize-arity-0",
    "PASS negative/read-unboxed-operand",
    "PASS negative/read-literal-operand",
    "PASS negative/size-addr-operand",
    "PASS negative/refbytearr-case-binder",
    "PASS negative/unlifted-case-binder",
    "PASS negative/oob-read-traps",
)

MAKE_TARGETS = (
    "check-wasmgc-canonical-e2e",
    "check-wasmgc-phase2",
    "check-wasmgc-array-simd",
)


def _ghc() -> str | None:
    """Resolve the real pinned GHC, or None (real legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _make() -> str:
    for cand in MANDATED_MAKES:
        if Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    found = shutil.which("make")
    return found if found else "make"


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the mutable-read/size probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW160Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-Wmissing-export-lists",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers",
         "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
    )
    return build, run


def _run_make(target: str, timeout: int) -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    env["PINNED_GHC"] = _ghc() or env.get("PINNED_GHC", PINNED_GHC_DEFAULT)
    return subprocess.run(
        [_make(), "--no-print-directory", target],
        capture_output=True, text=True, timeout=timeout, cwd=str(ROOT),
        env=env,
    )


class MbW160Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        cls.make_runs = {t: _run_make(t, 900) for t in MAKE_TARGETS}

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: the exact failing-first shapes now lower --------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (edited lowering not -Wall -Werror "
            f"clean):\n{self.probe_build.stderr[-4000:]}")

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- positive (+) ------------------------------------------------

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative (-) ------------------------------------------------

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- multibackend coherence guards -------------------------------

    def test_wasmgc_make_targets(self) -> None:
        for target in MAKE_TARGETS:
            with self.subTest(target=target):
                run = self.make_runs[target]
                self.assertEqual(
                    run.returncode, 0,
                    msg=f"make {target} failed:\n"
                    f"{(run.stdout + run.stderr)[-4000:]}")

    def test_w158_wasmgc_parity_still_passes(self) -> None:
        import sys
        w158 = ROOT / "tests" / "foundation" \
            / "test_mb_w158_wasmgc_parity_triad.py"
        self.assertTrue(w158.is_file(), msg="w158 triad file missing")
        run = subprocess.run(
            [sys.executable, str(w158), "-v", "MbW158Triad"],
            capture_output=True, text=True, timeout=3000, cwd=str(ROOT),
        )
        self.assertEqual(
            run.returncode, 0,
            msg="w158 wasmgc parity regressed after w160 edit:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")


if __name__ == "__main__":
    unittest.main(verbosity=2)

