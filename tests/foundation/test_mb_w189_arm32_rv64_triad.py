# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: ARM32/RV64 NCG graph-coloring allocator and
atom lowering hardening (w189-10).

Owned paths under test: ``native-hs/codegen/Arm32GraphColorRegAlloc.hs``,
``native-hs/codegen/MstgToArm32Atoms.hs``,
``native-hs/codegen/MstgToRv64Atoms.hs``.

Hardening under test:

* graph allocator: spill-slot underflow refusal (negative slots address
  memory below the spill base) and degenerate-stride refusal via
  ``graphSpillAddrChecked`` / ``graphSpillLoadChecked`` /
  ``graphSpillStoreChecked``; ABI-reserved spill bases (r12/r13/r15)
  refused; pool ABI lint (``graphPoolAbiErrors``); the ``slotOf``
  fallback allocates a fresh past-the-end slot instead of aliasing
  slot 0;
* ARM32 atoms: ``patchTextGotDeltaChecked`` refuses a GOT delta smaller
  than the patched text (the raw ``Word32`` subtraction would wrap and
  plant a bogus GOT base); ``atomDstErrors`` + the ``lowerExpr`` head
  guard refuse result registers outside r0-r3 (frame/ABI clobbers);
* RV64 atoms: ``checkSelectorIndex`` refuses negative selector indices
  (object-base underflow) and indices whose ``8*(n+1)`` byte offset
  leaves the signed 12-bit immediate (``encLd`` keeps only the low 12
  bits, so out-of-range indices would silently read the wrong word);
  ``buildEntryAtom`` refuses entry arities outside 0..8 eagerly.

Triad layout (INV-QUAL-007), on self-authored in-memory fixtures (never
the canonical kernels, INV-TEST-004):

* regression: every previously-pinned behavior is byte-identical
  (K values, pools avoid ip/STG D-regs, trivial colorability,
  ip lint, allocation determinism, slot-3 words, slot stride 8,
  slot-600 ip mediation, tiny ARM32 lowering, pre-existing refusals
  for unknown entries/arity-5/selector bounds, tiny RV64 compile and
  link reachability, valid ``indexReg`` lanes); the strict
  ``-Wall -Werror`` probe build passes with zero warnings;
* positive (+): valid boundary inputs stay accepted (direct slot 511 /
  ip-mediated slot 512, checked hooks agree with the legacy hooks,
  empty config/slot/pool error lists on clean configs, pressure-lane
  spill bytes == count * stride with distinct non-negative slots,
  checked GOT patch agrees with the legacy patch on a module with GOT
  sites, selector indices 0/254, register-lane widths, dedup helpers);
* negative (-): spill-slot underflow, degenerate strides,
  ABI-reserved bases, invalid result registers, GOT-delta underflow,
  selector underflow/overflow, ``indexReg`` overruns, entry-arity-9
  and huge-selector end-to-end lowerings all fail closed
  deterministically (``Left``, never a crash or silent miscompilation).

No ``benchmarks/suite`` source is read, no kernel is hand-emitted, and
no test, oracle or gate is weakened (INV-TEST-003, INV-TEST-004).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
BUILD_ROOT = ROOT / ".build" / "w189-arm32-rv64-triad"

GATE_FLAGS = ["-O1", "-Wall", "-Werror"]
BASE_PACKAGES = ["base", "containers", "bytestring"]

DEFAULT_PINNED_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)


def find_ghc() -> str:
    """Locate a pinned-oracle-compatible GHC without touching PATH shims."""
    candidates = [
        os.environ.get("PINNED_GHC"),
        DEFAULT_PINNED_GHC,
        os.path.expanduser("~/.ghcup/bin/ghc"),
        shutil.which("ghc"),
    ]
    for cand in candidates:
        # job-1646: is_file() raises PermissionError when a candidate's
        # parent dir is unreadable (e.g. /root/.ghcup for non-root).
        try:
            if cand and Path(cand).is_file():
                return cand
        except OSError:
            continue
    raise unittest.SkipTest("no GHC available for the w189 probe build")


def run_capture(
    argv: list[str], cwd: Path, timeout: int
) -> "subprocess.CompletedProcess[str]":
    """Run a command, capturing output, with a hard wall-clock bound."""
    return subprocess.run(
        argv, cwd=cwd, capture_output=True, text=True, timeout=timeout
    )


_probe_binary: str | None = None


def ensure_probe(test: unittest.TestCase) -> str:
    """Build the strict-``-Wall -Werror`` probe once; fail closed on warnings."""
    global _probe_binary
    if _probe_binary is not None and Path(_probe_binary).is_file():
        return _probe_binary
    ghc = find_ghc()
    work = Path(tempfile.mkdtemp(prefix="w189-arm32-rv64-"))
    src = work / "W189Probe.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    objdir = work / "obj"
    bindir = work / "bin"
    objdir.mkdir(parents=True, exist_ok=True)
    bindir.mkdir(parents=True, exist_ok=True)
    binary = bindir / "w189-probe"
    cmd = [ghc, "--make", *GATE_FLAGS, "-hide-all-packages"]
    for pkg in BASE_PACKAGES:
        cmd += ["-package", pkg]
    cmd += [
        "-inative-hs/codegen",
        "-inative-hs/mstg",
        "-inative-hs/jstg",
        "-main-is",
        "Main",
        str(src),
        "-outputdir",
        str(objdir),
        "-o",
        str(binary),
    ]
    proc = run_capture(cmd, ROOT, 900)
    test.assertEqual(
        proc.returncode,
        0,
        "probe strict -Wall -Werror build failed:\n%s"
        % ((proc.stderr or "") + (proc.stdout or ""))[-4000:],
    )
    _probe_binary = str(binary)
    return _probe_binary


def run_probe(test: unittest.TestCase, leg: str) -> str:
    """Run one probe leg; the leg exits nonzero unless every check passes."""
    binary = ensure_probe(test)
    proc = run_capture([binary, leg], ROOT, 300)
    test.assertEqual(
        proc.returncode,
        0,
        "%s leg failed:\n%s%s"
        % (
            leg,
            (proc.stdout or "")[-4000:],
            (proc.stderr or "")[-2000:],
        ),
    )
    return proc.stdout or ""


def check_markers(test: unittest.TestCase, out: str, markers: list[str]) -> None:
    """Every expected PASS marker must be present, plus the ALL OK seal."""
    for marker in markers:
        test.assertIn("PASS " + marker, out)
    test.assertIn("ALL OK", out)


class W189SourcePinsTest(unittest.TestCase):
    """Regression: the hardening entry points exist with the exact shape."""

    def read(self, name: str) -> str:
        return (CODEGEN / name).read_text(encoding="utf-8")

    def test_graphcolor_qualified_foldl_import(self) -> None:
        text = self.read("Arm32GraphColorRegAlloc.hs")
        self.assertIn("import qualified Data.List (foldl')", text)

    def test_graphcolor_no_bare_foldl(self) -> None:
        text = self.read("Arm32GraphColorRegAlloc.hs")
        for i, line in enumerate(text.splitlines(), 1):
            if line.startswith("import"):
                continue
            stripped = line.replace("Data.List.foldl'", "").replace(
                "Set.foldl'", ""
            )
            self.assertNotIn("foldl'", stripped, "bare foldl' at line %d" % i)

    def test_graphcolor_checked_exports(self) -> None:
        text = self.read("Arm32GraphColorRegAlloc.hs")
        for name in (
            "graphConfigErrors",
            "graphSpillSlotErrors",
            "graphSpillAddrChecked",
            "graphSpillLoadChecked",
            "graphSpillStoreChecked",
            "graphPoolAbiErrors",
        ):
            self.assertIn(name, text)

    def test_graphcolor_no_slot_zero_default(self) -> None:
        text = self.read("Arm32GraphColorRegAlloc.hs")
        self.assertNotIn("Map.findWithDefault 0 t slotMap", text)

    def test_arm32_checked_exports(self) -> None:
        text = self.read("MstgToArm32Atoms.hs")
        self.assertIn("patchTextGotDeltaChecked", text)
        self.assertIn("atomDstErrors", text)
        self.assertIn("lowerExprBody", text)

    def test_rv64_checked_exports(self) -> None:
        text = self.read("MstgToRv64Atoms.hs")
        self.assertIn("checkSelectorIndex", text)


_PROBE_A = r"""{-# OPTIONS_GHC -Wall -Werror #-}
module Main (main) where

import Arm32Cond (Cond (C_AL))
import Arm32Config
import Arm32GraphColorRegAlloc
import Arm32Instr
import Arm32Regs
import Data.Either (isRight)
import Data.List (isInfixOf, isPrefixOf, nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32)
import MstgAst
import MstgToArm32Atoms
import MstgToRv64Atoms
import Rv64BinaryEncode
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | One rendered check line: @PASS <name>@ or @FAIL <name>: <detail>@.
chk :: String -> Bool -> String
chk name True = "PASS " ++ name
chk name False = "FAIL " ++ name

-- | Expect refusal with a message containing the given infix.
chkLeft :: String -> Either String a -> (String -> Bool) -> String
chkLeft name res msgOk = case res of
  Left msg ->
    if msgOk msg
      then "PASS " ++ name
      else "FAIL " ++ name ++ ": wrong refusal: " ++ msg
  Right _ -> "FAIL " ++ name ++ ": unexpectedly succeeded"

-- | Expect success with a value satisfying the predicate.
chkRight :: String -> (a -> Bool) -> Either String a -> String
chkRight name good res = case res of
  Right val ->
    if good val
      then "PASS " ++ name
      else "FAIL " ++ name ++ ": value mismatch"
  Left msg -> "FAIL " ++ name ++ ": unexpectedly refused: " ++ msg

-- ---------------------------------------------------------------------------
-- Graph allocator fixtures (mirroring the pinned NCG check lanes).
-- ---------------------------------------------------------------------------

smallLane :: [Instr]
smallLane =
  [ IMov False C_AL (Gpr 16) (OpReg (Gpr 0))
  , IAdd False C_AL (Gpr 17) (Gpr 16) (OpReg (Gpr 0))
  , IMov False C_AL (Gpr 1) (OpReg (Gpr 17))
  ]

pressureLane :: [Instr]
pressureLane =
  [IMov False C_AL (Gpr (16 + i)) (OpReg (Gpr 0)) | i <- [(0 :: Int) .. 7]]
    ++ [IAdd False C_AL (Gpr 1) (Gpr 1) (OpReg (Gpr (16 + i))) | i <- [(0 :: Int) .. 7]]

ipAcrossLane :: [Instr]
ipAcrossLane =
  [ IMov False C_AL regIp (OpImm 1)
  , IB C_AL "t"
  , ILabel "t"
  , IAdd False C_AL (Gpr 0) regIp (OpReg (Gpr 1))
  ]

-- | Spill-slot indices assigned by an allocation result, all classes.
spillSlotsOf :: GraphAllocResult -> [Int]
spillSlotsOf res =
  [s | (_, Left s) <- garGpr res]
    ++ [s | (_, Left s) <- garFpD res]
    ++ [s | (_, Left s) <- garFpS res]

-- ---------------------------------------------------------------------------
-- MSTG fixtures (self-authored in-memory modules, never corpus sources).
-- ---------------------------------------------------------------------------

armIdent :: String -> MstgIdent
armIdent name = localIdent name 0

armBinder :: String -> MstgBinder
armBinder name = MstgBinder (armIdent name) [] Nothing

armClosure :: [String] -> MstgExpr -> MstgRhs
armClosure args body =
  MClosure
    { rhsUpdate = "u"
    , rhsCcs = "c"
    , rhsFree = []
    , rhsArgs = map armBinder args
    , rhsBody = body
    , rhsTypeReps = Nothing
    , rhsDeadEnd = Nothing
    }

armModule :: [(String, MstgRhs)] -> MstgModule
armModule binds =
  MstgModule
    { mstgUnit = "test"
    , mstgName = "Test"
    , mstgTarget = "test"
    , mstgJstgVersion = "3.0"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems =
        [MBindGroup False [MstgBind (armBinder name) rhs | (name, rhs) <- binds]]
    }

-- | Tiny valid ARM32 module: @main = 42#@.
tinyArmMod :: MstgModule
tinyArmMod = armModule [("main", armClosure [] (MLit (NumberLit "int" "42")))]

-- | ARM32 module calling an unbound target: lowers with a GOT-slot note.
extCallMod :: MstgModule
extCallMod = armModule [("main", armClosure [] (MApp (armIdent "ext") []))]

-- | ARM32 module whose entry takes five arguments (atom bound is four).
arity5ArmMod :: MstgModule
arity5ArmMod =
  armModule
    [ ("main", armClosure ["a", "b", "c", "d", "e"] (MLit (NumberLit "int" "0")))
    ]

-- | ARM32 module selecting a far-out-of-range field.
selHugeArmMod :: MstgModule
selHugeArmMod =
  armModule
    [ ( "main"
      , armClosure ["x"] (MAllocSelector 1000000 (armIdent "MkFoo") (MVarArg (armIdent "x")))
      )
    ]

-- | ARM32 module selecting a negative field (underflow below the base).
selNegArmMod :: MstgModule
selNegArmMod =
  armModule
    [ ( "main"
      , armClosure ["x"] (MAllocSelector (-3) (armIdent "MkFoo") (MVarArg (armIdent "x")))
      )
    ]

-- | Tiny valid RV64 module: @main = 7#@.
tinyRvMod :: MstgModule
tinyRvMod = armModule [("main", armClosure [] (MLit (NumberLit "int" "7")))]

-- | RV64 module whose entry takes nine arguments (lane vector is eight).
arity9RvMod :: MstgModule
arity9RvMod =
  armModule
    [ ( "main"
      , armClosure ["a", "b", "c", "d", "e", "f", "g", "h", "i"] (MLit (NumberLit "int" "0"))
      )
    ]

-- | RV64 module selecting a far-out-of-range field.
selHugeRvMod :: MstgModule
selHugeRvMod =
  armModule
    [ ( "main"
      , armClosure ["x"] (MAllocSelector 1000000 (armIdent "MkFoo") (MVarArg (armIdent "x")))
      )
    ]

-- | RV64 module selecting a negative field (underflow below the base).
selNegRvMod :: MstgModule
selNegRvMod =
  armModule
    [ ( "main"
      , armClosure ["x"] (MAllocSelector (-1) (armIdent "MkFoo") (MVarArg (armIdent "x")))
      )
    ]

-- | RV64 module whose top level is not a function.
nonFnRvMod :: MstgModule
nonFnRvMod = armModule [("main", MThunk (MLit (NumberLit "int" "1")))]

-- | Minimal atom program with one GOT-patch site at word 0.
patchProg :: AtomProg
patchProg =
  AtomProg
    { atomText = [0, 0]
    , atomCold = []
    , atomGot = []
    , atomGotSites = [0]
    , atomEntry = 0
    , atomRefuses = []
    }

-- ---------------------------------------------------------------------------
-- Regression leg: previously-pinned behavior is byte-identical.
-- ---------------------------------------------------------------------------

legRegression :: [String]
legRegression =
  [ chk "reg-k-nolr" (graphKGr cfg == 4)
  , chk "reg-k-lr" (graphKGr cfgLr == 5)
  , chk "reg-kfp-d32" (graphKFp cfg == 28)
  , chk "reg-kfp-d16" (graphKFp (defaultGraphConfig False 16) == 12)
  , chk "reg-kfp-soft" (graphKFp (defaultGraphConfig True 0) == 0)
  , chk "reg-ip-never" (Gpr 12 `notElem` gprPool cfgLr)
  , chk "reg-fp-hides-stg" (all (`notElem` stgDReserved) (map dregNum (fpPool cfgLr)))
  , chk "reg-target-wiring" (graphKGr (graphConfigFromTarget (ArmTarget FPHard 32 True True) True) == 5)
  , chk "reg-trivial-small" (triviallyColorable cfg smallLane)
  , chk "reg-trivial-pressure" (not (triviallyColorable cfg pressureLane))
  , chk "reg-lint-clean" (null (graphLint smallLane))
  , chk "reg-lint-ip" (not (null (graphLint ipAcrossLane)))
  , chk "reg-alloc-deterministic" (allocateGraph cfg smallLane == allocateGraph cfg smallLane)
  , chk "reg-spill-slot3" (graphSpillAddr cfg (Gpr 0) 3 == ([], MemAddr (Gpr 0) 24 MW_Word))
  , chk "reg-spill-stride" (off1 - off0 == 8)
  , chk "reg-spill-600-ip" (not (null pre600) && memBase addr600 == regIp)
  , chk "reg-arm32-tiny-lowers" (isRight tinyArm32)
  , chk "reg-arm32-tiny-text" (case tinyArm32 of Right prog -> not (null (atomText prog)); Left _ -> False)
  , chkLeft "reg-arm32-unknown-entry" (lowerMstg tinyArmMod "nope") (isInfixOf "not found")
  , chkLeft "reg-arm32-arity5" (lowerMstg arity5ArmMod "main") (isInfixOf "exceeds 4-register")
  , chkLeft "reg-arm32-sel-huge" (lowerMstg selHugeArmMod "main") (isInfixOf "selector index")
  , chkLeft "reg-arm32-sel-negative" (lowerMstg selNegArmMod "main") (isInfixOf "selector index")
  , chk "reg-rv64-tiny-compiles" (isRight tinyRv64)
  , chk "reg-rv64-entry" (case tinyRv64 of Right cx -> rvEntry cx == "main" && not (null (rvAtoms cx)); Left _ -> False)
  , chk "reg-rv64-link" (case tinyRv64 of Right cx -> isRight (rv64LinkReachable cx); Left _ -> False)
  , chkLeft "reg-rv64-unknown-entry" (compileRv64ModuleWith (Just "nope") tinyRvMod) (isInfixOf "unknown entry")
  , chkLeft "reg-rv64-nonfn" (compileRv64Module nonFnRvMod) (isInfixOf "non-function")
  , chkRight "reg-rv64-indexreg-arg0" (== A0) (indexReg "t" argRegs 0)
  , chkRight "reg-rv64-indexreg-lane3" (== A3) (indexReg "t" laneRegs 3)
  ]
  where
    cfg = defaultGraphConfig False 32
    cfgLr = defaultGraphConfig True 32
    (_, addr0) = graphSpillAddr cfg (Gpr 1) 0
    (_, addr1) = graphSpillAddr cfg (Gpr 1) 1
    off0 = memOff addr0
    off1 = memOff addr1
    (pre600, addr600) = graphSpillAddr cfg (Gpr 1) 600
    tinyArm32 = lowerMstg tinyArmMod "main"
    tinyRv64 = compileRv64Module tinyRvMod

-- ---------------------------------------------------------------------------
-- Positive leg: valid boundary inputs across the repaired paths.
-- ---------------------------------------------------------------------------

legPositive :: [String]
legPositive =
  [ chk "pos-spill-511-direct" (null pre511 && memOff addr511 == 4088)
  , chk "pos-spill-512-ip" (not (null pre512) && memBase addr512 == regIp)
  , chkRight "pos-checked-addr3" (== ([], MemAddr (Gpr 0) 24 MW_Word)) (graphSpillAddrChecked cfg (Gpr 0) 3)
  , chkRight "pos-checked-slot0" (== ([], MemAddr (Gpr 1) 0 MW_Word)) (graphSpillAddrChecked cfg (Gpr 1) 0)
  , chk "pos-checked-load-agrees" (graphSpillLoadChecked cfg (Gpr 1) (Gpr 0) 2 == Right (graphSpillLoad cfg (Gpr 1) (Gpr 0) 2))
  , chk "pos-checked-store-agrees" (graphSpillStoreChecked cfg (Gpr 1) (Gpr 0) 2 == Right (graphSpillStore cfg (Gpr 1) (Gpr 0) 2))
  , chk "pos-config-errors-empty" (null (graphConfigErrors cfg) && null (graphConfigErrors cfgLr))
  , chk "pos-slot-errors-empty" (null (graphSpillSlotErrors cfg 7))
  , chk "pos-pool-abi-empty" (null (graphPoolAbiErrors cfg) && null (graphPoolAbiErrors cfgLr))
  , chk "pos-extcall-lowers" (isRight extRes)
  , chk "pos-pressure-bytes" (garSpillBytes pres == garSpillCount pres * 8)
  , chk "pos-pressure-slots-distinct" (nub slots == slots && all (>= 0) slots && length slots == garSpillCount pres)
  , chk "pos-pressure-partition" (garSpillCount pres == garGprSpills pres + garFpSpills pres)
  , chk "pos-pressure-spills" (garSpillCount pres > 0)
  , chk "pos-dst-r0r3" (all (null . atomDstErrors) [Gpr 0, Gpr 1, Gpr 2, Gpr 3])
  , chk "pos-patch-agrees" (patchTextGotDeltaChecked delta extProg == Right (patchTextGotDelta delta extProg))
  , chk "pos-patch-sites" (not (null (atomGotSites extProg)))
  , chkRight "pos-sel-zero" (== 0) (checkSelectorIndex 0)
  , chkRight "pos-sel-254" (== 254) (checkSelectorIndex 254)
  , chk "pos-reg-lens" (length argRegs == 8 && length laneRegs == 4 && length applyRegs == 7)
  , chk "pos-sortnub" (sortNubB3 ["b", "a", "b"] == ["a", "b"])
  , chk "pos-nubord" (nubOrdB3 ([2, 1, 2] :: [Int]) == [2, 1])
  , chk "pos-nublast" (nubLastB3 ([1, 2, 1] :: [Int]) == [2, 1])
  , chk "pos-reachset" (reachSetB3 (Map.fromList [("a", ["b"]), ("b", [])]) ["a"] == Set.fromList ["a", "b"])
  ]
  where
    cfg = defaultGraphConfig False 32
    cfgLr = defaultGraphConfig True 32
    (pre511, addr511) = graphSpillAddr cfg (Gpr 1) 511
    (pre512, addr512) = graphSpillAddr cfg (Gpr 1) 512
    pres = allocateGraph cfg pressureLane
    slots = spillSlotsOf pres
    extRes = lowerMstg extCallMod "main"
    extProg = case extRes of
      Right prog -> prog
      Left _ -> patchProg {atomGotSites = []}
    delta = fromIntegral (4 * length (atomText extProg) + 64) :: Word32

-- ---------------------------------------------------------------------------
-- Negative leg: corrupt, out-of-range and ABI-clobbering inputs refuse.
-- ---------------------------------------------------------------------------

legNegative :: [String]
legNegative =
  [ chkLeft "neg-slot-underflow-addr" (graphSpillAddrChecked cfg (Gpr 1) (-1)) (isInfixOf "underflow")
  , chkLeft "neg-slot-underflow-load" (graphSpillLoadChecked cfg (Gpr 1) (Gpr 0) (-2)) (isInfixOf "underflow")
  , chkLeft "neg-slot-underflow-store" (graphSpillStoreChecked cfg (Gpr 1) (Gpr 0) (-100)) (isInfixOf "underflow")
  , chkLeft "neg-stride-zero" (graphSpillAddrChecked (GraphConfig False 32 0) (Gpr 1) 0) (isInfixOf "stride")
  , chkLeft "neg-stride-negative" (graphSpillAddrChecked (GraphConfig True 16 (-8)) (Gpr 1) 0) (isInfixOf "stride")
  , chkLeft "neg-base-ip" (graphSpillAddrChecked cfg (Gpr 12) 3) (isInfixOf "r12")
  , chkLeft "neg-base-spc" (graphSpillLoadChecked cfg (Gpr 13) (Gpr 0) 3) (isInfixOf "r13")
  , chkLeft "neg-base-pc" (graphSpillStoreChecked cfg (Gpr 15) (Gpr 0) 3) (isInfixOf "r15")
  , chk "neg-config-errors-stride" (not (null (graphConfigErrors (GraphConfig False 32 0))))
  , chk "neg-slot-errors-negative" (not (null (graphSpillSlotErrors cfg (-5))))
  , chk "neg-dst-frame" (all (not . null . atomDstErrors) [Gpr n | n <- [(4 :: Int) .. 15]])
  , chkLeft "neg-patch-underflow" (patchTextGotDeltaChecked 0 patchProg) (isInfixOf "underflows")
  , chkLeft "neg-sel-underflow" (checkSelectorIndex (-1)) (isInfixOf "underflow")
  , chkLeft "neg-sel-255" (checkSelectorIndex 255) (isInfixOf "12-bit")
  , chkLeft "neg-sel-huge" (checkSelectorIndex 1000000) (isInfixOf "12-bit")
  , chkLeft "neg-indexreg-arg8" (indexReg "t" argRegs 8) (isInfixOf "out of range")
  , chkLeft "neg-indexreg-argneg" (indexReg "t" argRegs (-1)) (isInfixOf "out of range")
  , chkLeft "neg-rv64-entry-arity9" (compileRv64ModuleWith (Just "main") arity9RvMod) (isInfixOf "entry arity")
  , chkLeft "neg-rv64-sel-huge" (compileRv64Module selHugeRvMod) (isInfixOf "selector index")
  , chkLeft "neg-rv64-sel-negative" (compileRv64Module selNegRvMod) (isInfixOf "underflow")
  ]
  where
    cfg = defaultGraphConfig False 32

main :: IO ()
main = do
  args <- getArgs
  let out = case args of
        ["regression"] -> legRegression
        ["positive"] -> legPositive
        ["negative"] -> legNegative
        _ -> ["FAIL usage: probe expects one of: regression, positive, negative"]
  mapM_ putStrLn out
  if any (isPrefixOf "FAIL ") out
    then do
      hPutStrLn stderr ("probe FAILED: " ++ show (length (filter (isPrefixOf "FAIL ") out)) ++ " checks")
      exitFailure
    else putStrLn "ALL OK"
"""

PROBE_SRC = _PROBE_A


REGRESSION_MARKERS = [
    "reg-k-nolr",
    "reg-k-lr",
    "reg-kfp-d32",
    "reg-kfp-d16",
    "reg-kfp-soft",
    "reg-ip-never",
    "reg-fp-hides-stg",
    "reg-target-wiring",
    "reg-trivial-small",
    "reg-trivial-pressure",
    "reg-lint-clean",
    "reg-lint-ip",
    "reg-alloc-deterministic",
    "reg-spill-slot3",
    "reg-spill-stride",
    "reg-spill-600-ip",
    "reg-arm32-tiny-lowers",
    "reg-arm32-tiny-text",
    "reg-arm32-unknown-entry",
    "reg-arm32-arity5",
    "reg-arm32-sel-huge",
    "reg-arm32-sel-negative",
    "reg-rv64-tiny-compiles",
    "reg-rv64-entry",
    "reg-rv64-link",
    "reg-rv64-unknown-entry",
    "reg-rv64-nonfn",
    "reg-rv64-indexreg-arg0",
    "reg-rv64-indexreg-lane3",
]

POSITIVE_MARKERS = [
    "pos-spill-511-direct",
    "pos-spill-512-ip",
    "pos-checked-addr3",
    "pos-checked-slot0",
    "pos-checked-load-agrees",
    "pos-checked-store-agrees",
    "pos-config-errors-empty",
    "pos-slot-errors-empty",
    "pos-pool-abi-empty",
    "pos-extcall-lowers",
    "pos-pressure-bytes",
    "pos-pressure-slots-distinct",
    "pos-pressure-partition",
    "pos-pressure-spills",
    "pos-dst-r0r3",
    "pos-patch-agrees",
    "pos-patch-sites",
    "pos-sel-zero",
    "pos-sel-254",
    "pos-reg-lens",
    "pos-sortnub",
    "pos-nubord",
    "pos-nublast",
    "pos-reachset",
]

NEGATIVE_MARKERS = [
    "neg-slot-underflow-addr",
    "neg-slot-underflow-load",
    "neg-slot-underflow-store",
    "neg-stride-zero",
    "neg-stride-negative",
    "neg-base-ip",
    "neg-base-spc",
    "neg-base-pc",
    "neg-config-errors-stride",
    "neg-slot-errors-negative",
    "neg-dst-frame",
    "neg-patch-underflow",
    "neg-sel-underflow",
    "neg-sel-255",
    "neg-sel-huge",
    "neg-indexreg-arg8",
    "neg-indexreg-argneg",
    "neg-rv64-entry-arity9",
    "neg-rv64-sel-huge",
    "neg-rv64-sel-negative",
]


class W189RegressionTest(unittest.TestCase):
    """The lowering stays wired: legacy behavior is byte-identical."""

    def test_regression_strict_build_green(self) -> None:
        ensure_probe(self)

    def test_regression_legacy_pins(self) -> None:
        out = run_probe(self, "regression")
        check_markers(self, out, REGRESSION_MARKERS)
        passes = [ln for ln in out.splitlines() if ln.startswith("PASS ")]
        self.assertEqual(len(passes), len(REGRESSION_MARKERS))


class W189PositiveTest(unittest.TestCase):
    """Valid boundary inputs across the repaired paths stay accepted."""

    def test_positive_boundary_legs(self) -> None:
        out = run_probe(self, "positive")
        check_markers(self, out, POSITIVE_MARKERS)
        passes = [ln for ln in out.splitlines() if ln.startswith("PASS ")]
        self.assertEqual(len(passes), len(POSITIVE_MARKERS))


class W189NegativeTest(unittest.TestCase):
    """Underflow, over-range and ABI-clobbering inputs fail closed."""

    def test_negative_refusal_legs(self) -> None:
        out = run_probe(self, "negative")
        check_markers(self, out, NEGATIVE_MARKERS)
        passes = [ln for ln in out.splitlines() if ln.startswith("PASS ")]
        self.assertEqual(len(passes), len(NEGATIVE_MARKERS))

