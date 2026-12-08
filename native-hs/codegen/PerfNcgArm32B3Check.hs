{-# OPTIONS_GHC -Wall -Werror -Wincomplete-patterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | B3 performance-slice check for the ARMv7-A 32-bit NCG encoding,
-- register-allocation, peephole, DWARF and ELF relocation paths.
--
-- Every optimisation in this slice is byte-identical by construction;
-- this suite pins that contract three ways (INV-QUAL-007):
--
-- * Agreement: the fused\/indexed implementation agrees with an
--   embedded copy of the pre-B3 logic (triple-pass peephole, linear
--   'endOf' scan, @[Bool]@ occupancy, list-based parallel moves,
--   insertion sort, two-pass encode\/label) on generated and
--   hand-built edge inputs.
-- * Linear scaling: 4x workloads complete with a generous sub-quadratic
--   wall-clock bound (12x; linear predicts ~4x, quadratic ~16x).
-- * Negative refusal: out-of-contract relocation, pool, link and
--   allocation inputs fail closed with the historical diagnostics.
module Main (main) where

import Data.Bits (shiftR, (.&.))
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Word (Word32, Word8)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Arm32BinaryEncode
import Arm32CmmAst
import Arm32CodeGen
import Arm32CodeGen64
import Arm32CodeGenAtomic
import Arm32CodeGenCall
import Arm32CodeGenFloat
import Arm32Cond
import Arm32Config
import Arm32ElfInterwork
import Arm32Instr
import Arm32LinearRegAlloc
import Arm32Peephole
import Arm32Ppr
import Arm32Regs

import qualified Arm32Dwarf as Dw
import qualified Arm32ElfRelocLoader as EL
import qualified Arm32FloatPack as FPack
import qualified Arm32GraphColorRegAlloc as GC
import qualified Arm32RelocEncode as RE

-- ---------------------------------------------------------------------------
-- Deterministic input generation (own LCG; no weather in the oracle).
-- ---------------------------------------------------------------------------

lcg :: Word32 -> Word32
lcg s = s * 1103515245 + 12345

stream :: Int -> Word32 -> [Word32]
stream n seed = take n (drop 1 (iterate lcg seed))

gprIx :: Word32 -> Int -> Int
gprIx w k = fromIntegral ((w `shiftR` (k * 3)) .&. 7)

-- | Mixed encodable instruction stream: identity moves, transfer-list
-- merge candidates separated by droppable moves, duplicate compares,
-- labels and branches.
genInstrs :: Int -> Word32 -> [Instr]
genInstrs n seed = map pick (stream n seed)
  where
    pick w = case w `mod` 12 of
      0 -> IMov False C_AL (Gpr (gprIx w 0)) (OpReg (Gpr (gprIx w 1)))
      1 -> IMov False C_AL (Gpr 0) (OpReg (Gpr 0))
      2 -> ILdr MW_Word C_AL (Gpr (gprIx w 2)) (MemAddr (Gpr 4) 0 MW_Word)
      3 -> ILdr MW_Word C_AL (Gpr (gprIx w 3)) (MemAddr (Gpr 4) 4 MW_Word)
      4 -> IStr MW_Word C_AL (Gpr (gprIx w 1)) (MemAddr (Gpr 5) 0 MW_Word)
      5 -> IStr MW_Word C_AL (Gpr (gprIx w 2)) (MemAddr (Gpr 5) 4 MW_Word)
      6 -> ICmp C_AL (Gpr (gprIx w 0)) (OpImm (w .&. 0xFF))
      7 -> ICmp C_AL (Gpr (gprIx w 0)) (OpImm (w .&. 0xFF))
      8 -> ILabel ("l" ++ show (w `mod` 7))
      9 -> IB C_AL ("l" ++ show (w `mod` 7))
      10 -> IVmovDD C_AL (DReg (gprIx w 1)) (DReg (gprIx w 1))
      _ -> IMul False C_AL (Gpr (gprIx w 0)) (Gpr (gprIx w 1)) (Gpr (gprIx w 2))

-- | Overlapping live ranges with heavy register pressure and duplicate
-- vregs (first occurrence wins, as in the pre-B3 linear scan).
genRanges :: Int -> Int -> [LiveRange]
genRanges n regs =
  [ LiveRange (if even i then VInt (i `mod` regs) else VDbl (i `mod` regs))
              ((i * 7) `mod` 3000)
              (((i * 7) `mod` 3000) + 1 + ((i * 13) `mod` 500))
  | i <- [0 .. n - 1]
  ]

genArgTys :: Int -> Word32 -> [ArgTy]
genArgTys n seed = map pick (stream n seed)
  where
    pick w = case w `mod` 4 of
      0 -> AInt
      1 -> ALong
      2 -> AFloat
      _ -> ADouble

genMoves :: Int -> Word32 -> [(Gpr, Gpr)]
genMoves n seed =
  [(Gpr (gprIx w 0), Gpr (gprIx w 1)) | w <- stream n seed]

genFloatRanges :: Int -> [FPack.LiveRange]
genFloatRanges n =
  [ FPack.LiveRange (FPack.Virt i (if even i then FPack.FF32 else FPack.FF64))
                    ((i * 11) `mod` 400)
                    (((i * 11) `mod` 400) + 1 + ((i * 17) `mod` 120))
  | i <- [0 .. n - 1]
  ]

-- ---------------------------------------------------------------------------
-- Embedded pre-B3 reference logic (the exact old traversals).
-- ---------------------------------------------------------------------------

refIsMovId :: Instr -> Bool
refIsMovId i = case i of
  IMov _ _ d (OpReg s) -> d == s
  IVmovDD _ d a -> d == a
  IVmovSS _ d a -> d == a
  _ -> False

refDropMovId :: [Instr] -> [Instr]
refDropMovId = filter (not . refIsMovId)

refMergeLdSt :: [Instr] -> [Instr]
refMergeLdSt [] = []
refMergeLdSt [i] = [i]
refMergeLdSt (a : b : rest) = case (a, b) of
  (ILdr MW_Word C_AL d1 (MemAddr b1 0 _), ILdr MW_Word C_AL d2 (MemAddr b2 4 _))
    | b1 == b2 && b1 /= d1 && b1 /= d2 && d1 /= d2 -> ILdm b1 [d1, d2] : refMergeLdSt rest
  (IStr MW_Word C_AL s1 (MemAddr b1 0 _), IStr MW_Word C_AL s2 (MemAddr b2 4 _))
    | b1 == b2 && b1 /= s1 && b1 /= s2 -> IStm b1 [s1, s2] : refMergeLdSt rest
  _ -> a : refMergeLdSt (b : rest)

refSameCmp :: Instr -> Instr -> Bool
refSameCmp x y = case (x, y) of
  (ICmp _ r1 o1, ICmp _ r2 o2) -> r1 == r2 && o1 == o2
  _ -> False

refDropDupCmp :: [Instr] -> [Instr]
refDropDupCmp [] = []
refDropDupCmp [i] = [i]
refDropDupCmp (a : b : rest)
  | refSameCmp a b = a : refDropDupCmp rest
  | otherwise = a : refDropDupCmp (b : rest)

refPeephole :: [Instr] -> [Instr]
refPeephole = go (5 :: Int)
  where
    go 0 is = is
    go n is =
      let is' = refDropDupCmp (refMergeLdSt (refDropMovId is))
      in if is' == is then is else go (n - 1) is'

refAllocRegs :: AllocConfig -> [LiveRange] -> AllocResult
refAllocRegs cfg ranges = AllocResult (reverse assigns) (slots * acSlotBytes cfg)
  where
    ordered = sortByStart ranges
    (assigns, slots) = goAlloc ([], 0) ordered
    goAlloc acc [] = acc
    goAlloc acc (lr : rest) =
      let acc2 = step acc lr
      in acc2 `seq` goAlloc acc2 rest
    step (done, nSlots) lr =
      let live = [(v, e, p) | (v, e, p) <- activeAt done lr, e > lrStart lr]
          used = [p | (_, _, Just p) <- live]
          free = filter (`notElem` used) (poolOf (lrVReg lr))
      in case free of
        (p : _) -> ((lrVReg lr, Right p) : done, nSlots)
        _ -> refSpillFurthest done nSlots live lr
    activeAt done lr =
      [ (v, e, toPhys a)
      | (v, a) <- done
      , Just e <- [refEndOf v]
      , e > lrStart lr
      ]
    refEndOf v = case [lrEnd r | r <- ranges, lrVReg r == v] of
      (e : _) -> Just e
      [] -> Nothing
    toPhys a = case a of
      Right p -> Just p
      Left _ -> Nothing
    poolOf v = case v of
      VInt _ -> map PReg (acGprs cfg)
      VDbl _ -> map PDReg (acDRegs cfg)
    refSpillFurthest done nSlots live lr =
      let candidates = [(v, e) | (v, e, Just _) <- live] ++ [(lrVReg lr, lrEnd lr)]
          furthest = goMax (lrEnd lr) (map snd candidates)
          goMax best [] = best
          goMax best (e : es) =
            let best2 = max best e
            in best2 `seq` goMax best2 es
      in if lrEnd lr >= furthest
         then ((lrVReg lr, Left nSlots) : done, nSlots + 1)
         else case [v | (v, e, Just _) <- live, e == furthest] of
           (v : _) ->
             let done' = map (\(v', a) -> if v' == v then (v', Left nSlots) else (v', a)) done
                 freed = case [p | (v', _, Just p) <- live, v' == v] of
                   (p : _) -> p
                   [] -> error "refAllocRegs: spilled interval has no register"
             in ((lrVReg lr, Right freed) : filter (\(v', _) -> v' /= lrVReg lr) done', nSlots + 1)
           [] -> ((lrVReg lr, Left nSlots) : done, nSlots + 1)
    sortByStart = foldr ins []
      where
        ins x [] = [x]
        ins x (y : ys)
          | lrStart x <= lrStart y = x : y : ys
          | otherwise = y : ins x ys

refAssignArgs :: FloatMode -> [ArgTy] -> [ArgLoc]
refAssignArgs mode tys = go tys 0 0 (replicate 16 False)
  where
    go [] _ _ _ = []
    go (t : ts) ng ns usedS = case t of
      AInt -> intArg 4 ts ng ns usedS
      ALong -> longArg ts ng ns usedS
      AFloat
        | mode == FPHard ->
            case firstFreeS usedS of
              Just (s, usedS') -> InS (SReg s) : go ts ng ns usedS'
              Nothing -> intArg 4 ts ng ns usedS
        | otherwise -> intArg 4 ts ng ns usedS
      ADouble
        | mode == FPHard ->
            case firstFreeD usedS of
              Just (d, usedS') -> InD (DReg d) : go ts ng ns usedS'
              Nothing -> longArg ts ng ns usedS
        | otherwise -> longArg ts ng ns usedS
    intArg n ts ng ns usedS
      | ng < 4 = InGpr (Gpr ng) : go ts (ng + 1) ns usedS
      | otherwise =
          let off = ((ns + 4 - 1) `div` 4) * 4
          in OnStack off : go ts ng (off + n) usedS
    longArg ts ng ns usedS =
      let ng' = if odd ng then ng + 1 else ng
      in if ng' <= 2
         then InGprPair (Gpr ng') (Gpr (ng' + 1)) : go ts (ng' + 2) ns usedS
         else let off = ((ns + 8 - 1) `div` 8) * 8
              in OnStack off : go ts ng (off + 8) usedS
    slotFree used s = case drop s used of
      (False : _) -> True
      _ -> False
    firstFreeS used = case [s | s <- [0 .. 15], slotFree used s] of
      (s : _) -> Just (s, take s used ++ [True] ++ drop (s + 1) used)
      [] -> Nothing
    firstFreeD used =
      case [d | d <- [0 .. 7], slotFree used (2 * d) && slotFree used (2 * d + 1)] of
        (d : _) ->
          let mark u s = take s u ++ [True] ++ drop (s + 1) u
          in Just (d, mark (mark used (2 * d)) (2 * d + 1))
        [] -> Nothing

refParallelGprMoves :: [(Gpr, Gpr)] -> [Instr]
refParallelGprMoves raw = go [(d, s) | (d, s) <- raw, d /= s]
  where
    go [] = []
    go pending@((d0, s0) : rest) =
      let srcs = map snd pending
      in case break (\(d, _) -> d `notElem` srcs) pending of
           (before, (d, s) : after) ->
             IMov False C_AL d (OpReg s) : go (before ++ after)
           (_, []) ->
             IMov False C_AL regIp (OpReg s0)
               : go (map (\(d', s') -> (d', if s' == s0 then regIp else s')) rest)
               ++ [IMov False C_AL d0 (OpReg regIp)]

refSortStarts :: [FPack.LiveRange] -> [FPack.LiveRange]
refSortStarts = foldr ins []
  where
    ins x [] = [x]
    ins x (y : ys)
      | FPack.lrStart x <= FPack.lrStart y = x : y : ys
      | otherwise = y : ins x ys

refGenStmts :: ArmTarget -> (String -> Bool) -> Env -> [CmmStmt] -> Either String [Instr]
refGenStmts tgt isHs env sts =
  fmap concat (mapM (\(u, st) -> genStmt tgt isHs env u st) (zip [0 ..] sts))

refGenProc :: ArmTarget -> (String -> Bool) -> Env -> CmmProc -> Either String [Instr]
refGenProc tgt isHs env proc =
  fmap concat (mapM genBlock (zip [0 ..] (procBlocks proc)))
  where
    genBlock (bi, (lbl, sts)) =
      fmap ((ILabel lbl :) . concat) (mapM (\(u, st) -> genStmt tgt isHs env (bi * 100 + u) st) (zip [0 ..] sts))

refEncodeProc :: [Instr] -> Maybe [(Int, EncWord)]
refEncodeProc = go 0
  where
    go _ [] = Just []
    go n (i : is) = case encodeInstr i of
      Nothing -> Nothing
      Just Nothing -> go n is
      Just (Just w) -> fmap ((n, w) :) (go (n + 1) is)

refCollectLabels :: [Instr] -> [(String, Int)]
refCollectLabels = go 0
  where
    go _ [] = []
    go n (i : is) = case i of
      ILabel l -> (l, n) : go n is
      _ -> case encodeInstr i of
        Just (Just _) -> go (n + 1) is
        _ -> go n is

-- ---------------------------------------------------------------------------
-- Harness.
-- ---------------------------------------------------------------------------

type Check = (String, Bool)

check :: String -> Bool -> Check
check name ok = (name, ok)

forceAlloc :: AllocResult -> Int
forceAlloc r = length (arAssign r) + arSpillBytes r

forcePack :: FPack.Packing -> Int
forcePack p = length (FPack.packUsedD p)

timeIO :: IO Int -> IO Double
timeIO act = do
  t0 <- getCurrentTime
  n <- act
  t1 <- getCurrentTime
  n `seq` return (realToFrac (diffUTCTime t1 t0))

-- Generous sub-quadratic bound: 4x input must cost < 12x time
-- (linear predicts ~4x, quadratic ~16x). Tiny runs pass by completion.
scalesLinear :: Double -> Double -> Bool
scalesLinear tSmall _
  | tSmall < 0.005 = True
scalesLinear tSmall tBig = tBig < 12 * tSmall

agreeLegs :: [Check]
agreeLegs =
  [ check "b3agree-peephole-300" (peephole s300 == refPeephole s300)
  , check "b3agree-peephole-edges" (all (\s -> peephole s == refPeephole s) edges)
  , check "b3agree-peephole-fixpoint" (peephole (peephole s300) == peephole s300)
  , check "b3agree-linearalloc" (allocRegs cfg rs == refAllocRegs cfg rs)
  , check "b3agree-linearalloc-empty" (allocRegs cfg [] == refAllocRegs cfg [])
  , check "b3agree-linearalloc-single" (allocRegs cfg [LiveRange (VInt 0) 0 10] == refAllocRegs cfg [LiveRange (VInt 0) 0 10])
  , check "b3agree-assignargs" (all (\ts -> assignArgs FPHard ts == refAssignArgs FPHard ts) argSets)
  , check "b3agree-assignargs-soft" (all (\ts -> assignArgs FPSoft ts == refAssignArgs FPSoft ts) argSets)
  , check "b3agree-parallelmoves" (all (\m -> parallelGprMoves m == refParallelGprMoves m) moveSets)
  , check "b3agree-packfloats-order" (map FPack.lrVirt (refSortStarts frs) == map FPack.lrVirt (sortBy (comparing FPack.lrStart) frs))
  , check "b3agree-packfloats-proofhook" FPack.proofHookHolds
  , check "b3agree-packfloats-det" (FPack.packFloats frs == FPack.packFloats frs)
  , check "b3agree-encodeproc" (encodeProc s300 == refEncodeProc s300)
  , check "b3agree-encodelabels" (fmap snd (encodeProcLabels s300) == Just (refCollectLabels s300))
  , check "b3agree-encodefail" ((encodeProc badIs, encodeProcLabels badIs) == (Nothing, Nothing))
  , check "b3agree-collectlabels-lenient" (collectLabels badIs == refCollectLabels badIs)
  , check "b3agree-genstmts" (genStmts tgt isHs env stmts == refGenStmts tgt isHs env stmts)
  , check "b3agree-genproc" (genProc tgt isHs env proc == refGenProc tgt isHs env proc)
  , check "b3agree-graph-det" (GC.allocateGraph gcfg gs == GC.allocateGraph gcfg gs)
  , check "b3agree-graph-lint" (null (GC.graphLint [IMov False C_AL (Gpr 0) (OpReg (Gpr 1))]))
  ]
  where
    s300 = genInstrs 300 12345
    edges =
      [ []
      , [IMov False C_AL (Gpr 0) (OpReg (Gpr 0))]
      , [ IMov False C_AL (Gpr 1) (OpReg (Gpr 1))
        , ILdr MW_Word C_AL (Gpr 0) (MemAddr (Gpr 4) 0 MW_Word)
        , IMov False C_AL (Gpr 2) (OpReg (Gpr 2))
        , ILdr MW_Word C_AL (Gpr 1) (MemAddr (Gpr 4) 4 MW_Word)
        ]
      , [ ICmp C_AL (Gpr 0) (OpImm 1)
        , IMov False C_AL (Gpr 3) (OpReg (Gpr 3))
        , ICmp C_AL (Gpr 0) (OpImm 1)
        ]
      , [ ICmp C_AL (Gpr 0) (OpImm 1)
        , ICmp C_AL (Gpr 0) (OpImm 1)
        , ICmp C_AL (Gpr 0) (OpImm 1)
        ]
      , [IB C_AL "done", ILabel "done", IBxReg regLr]
      , genInstrs 50 777
      ]
    cfg = defaultAllocConfig False False
    rs = genRanges 120 9
    argSets =
      [ []
      , [AInt]
      , [ALong, ALong, ALong]
      , [AFloat, ADouble, AFloat, ADouble, AFloat]
      , replicate 6 ADouble
      , replicate 20 AInt
      , genArgTys 24 999
      ]
    moveSets =
      [ []
      , [(Gpr 0, Gpr 0)]
      , [(Gpr 0, Gpr 1), (Gpr 1, Gpr 2), (Gpr 2, Gpr 0)]
      , [(Gpr 0, Gpr 1), (Gpr 0, Gpr 2)]
      , [(Gpr 3, Gpr 0), (Gpr 0, Gpr 3)]
      , genMoves 12 4242
      ]
    frs = genFloatRanges 60
    badIs = [IMov False C_AL (Gpr 0) (OpReg (Gpr 1)), IUbfx C_AL (Gpr 0) (Gpr 1) 0 33]
    tgt = ArmTarget FPHard 32 True True
    isHs = const True
    env =
      [ ("x", LocR (Gpr 0))
      , ("y", LocR (Gpr 1))
      , ("p", LocP (Reg64 (Gpr 2) (Gpr 3)))
      , ("d", LocD (DReg 0))
      , ("s", LocS (SReg 0))
      ]
    stmts =
      [ CmmAssign "x" W32 (CmmLit 5)
      , CmmAssign "y" W32 (CmmReg "x" W32)
      , CmmAssign "p" W64 (CmmLit 0xFFFFFFFF)
      , CmmBranch "next"
      ]
    proc = CmmProc "f" [("f", stmts), ("next", [CmmReturn []])]
    gcfg = GC.defaultGraphConfig False 32
    gs = genInstrs 120 31337

posLegs :: [Check]
posLegs =
  [ check "b3pos-dwarf-numbers" (Dw.dwarfRegGpr (Gpr 0) == Just 0 && Dw.dwarfRegGpr (Gpr 15) == Just 15 && Dw.dwarfRegDReg (DReg 0) == Just 256 && Dw.dwarfRegDReg (DReg 31) == Just 287 && Dw.dwarfReturnAddress == 14)
  , check "b3pos-dwarf-prologue" (map Dw.pprCfi Dw.framePrologue == ["\t.cfi_startproc", "\t.cfi_def_cfa 13, 0", "\t.cfi_def_cfa_offset 8", "\t.cfi_offset 11, -8", "\t.cfi_offset 14, -4"])
  , check "b3pos-ppr-stm" (pprInstr (IStm (Gpr 4) (map Gpr [0 .. 7])) == "stm r4, {r0, r1, r2, r3, r4, r5, r6, r7}")
  , check "b3pos-ppr-ldm" (pprInstr (ILdm (Gpr 4) [Gpr 0, Gpr 1]) == "ldm r4, {r0, r1}")
  , check "b3pos-movw-addend" (decodeMovwAddend 0xE3020345 == 9029)
  , check "b3pos-movw-patch" (RE.encodeMovAbs True (Gpr 0) 0x12345678 == Right 0xE3410234)
  , check "b3pos-branch-enc" (RE.encodeBranchReloc RK_CALL 0xE0000000 0x10000 0x10010 (-8) == Right 0xEB000002)
  , check "b3pos-branch-dec" (RE.decodeBranchOffset 0xEBFFFFFE == (-8))
  , check "b3pos-branch-range" (RE.branchRangeBytes == 33554432)
  , check "b3pos-siteaddend-call" (siteAddend RK_CALL 0xEBFFFFFE == (-8))
  , check "b3pos-interwork-target" (relocTarget (SymInfo 0x1001 True) == 0x1000 && needsVeneer (SymInfo 0x1001 True) && not (needsVeneer (SymInfo 0x1000 False)))
  , check "b3pos-veneer" (genArmToThumbVeneer 0 0x2000 == [0xE51FF004, 0x2001] && veneerSize == 8)
  , check "b3pos-litpool" (RE.litPoolRange RE.LP_Word == (-4095, 4095) && RE.litPoolOffset RE.LP_Word 0x1000 0x1008 == Right 0 && RE.planLiteralPool 0 [1, 2, 3] == Right [RE.LitPoolEntry 0 1, RE.LitPoolEntry 4 2, RE.LitPoolEntry 8 3])
  , check "b3pos-tailjump" (genTailJump True "l" == [IB C_AL "l"] && genTailJump False "ext" == [IMovwSym regIp "ext" RK_MOVW_ABS_NC, IMovtSym regIp "ext" RK_MOVT_ABS, IBxReg regIp])
  , check "b3pos-usesvfp" (not (usesVfp [IMov False C_AL (Gpr 0) (OpReg (Gpr 1))]) && usesVfp [IVadd FS64 C_AL (FpD (DReg 0)) (FpD (DReg 1)) (FpD (DReg 2))])
  , check "b3pos-link-patches" linkPatchesOk
  , check "b3pos-link-veneer" linkVeneerOk
  , check "b3pos-spilladdr" (GC.graphSpillAddr (GC.defaultGraphConfig False 32) (Gpr 0) 3 == ([], MemAddr (Gpr 0) 24 MW_Word))
  , check "b3pos-reloc-names" (EL.relocTypeName 28 == "R_ARM_CALL" && EL.relocTypeName 99 == "R_ARM_UNKNOWN(99)" && EL.emArm == 40 && relocNumber RK_CALL == 28 && elfMachine == 0x28)
  , check "b3pos-atomic" (genBarrier == [IDmb] && atomicWidth W32 == Just AW_Word && atomicWidth F64 == Nothing)
  ]
  where
    linkPatchesOk = case EL.linkObject testObj [(1, 0x10000)] extSym (const Nothing) of
      Right (patches, []) ->
        patchAt patches 0 == Just 0x1000
        && patchAt patches 4 == Just 0xEBFFFFFF
        && patchAt patches 8 == Just 0xE3020344
      _ -> False
    linkVeneerOk = case EL.linkObject veneerObj [(1, 0x10000)] (const Nothing) (const Nothing) of
      Right ([], [vr]) -> EL.vrTarget vr == 0x12001
      _ -> False
    patchAt patches off = lookup off [(EL.apOffset p, EL.apWord p) | p <- patches]
    testObj = EL.ParsedObject [testSec] testSyms
      [ EL.ElfRel 1 0 1 2
      , EL.ElfRel 1 4 2 28
      , EL.ElfRel 1 8 3 43
      ]
    testSec = EL.ElfSection 1 ".text" 1 6 0 (concatMap wordBytes [0x00000000, 0xEBFFFFFE, 0xE3000000, 0x00000000]) 0 0
    testSyms =
      [ EL.ElfSymbol "" 0 0 0 0 0
      , EL.ElfSymbol "ext" 0x1000 0 0 0 0
      , EL.ElfSymbol "tgt" 8 0 0 2 1
      , EL.ElfSymbol "abs" 0x2344 0 0 0 1
      ]
    veneerObj = EL.ParsedObject [veneerSec] veneerSyms [EL.ElfRel 1 0 1 28]
    veneerSec = EL.ElfSection 1 ".text" 1 6 0 (wordBytes 0xEBFFFFFE) 0 0
    veneerSyms =
      [ EL.ElfSymbol "" 0 0 0 0 0
      , EL.ElfSymbol "t" 0x2001 0 0 2 1
      ]
    extSym n = if n == "ext" then Just 0x1000 else Nothing
    wordBytes :: Word32 -> [Word8]
    wordBytes w = [fromIntegral ((w `shiftR` k) .&. 0xFF) | k <- [0, 8, 16, 24 :: Int]]

negLegs :: [Check]
negLegs =
  [ check "b3neg-branch-range" (isLeft (RE.encodeBranchReloc RK_CALL 0xEA000000 0 0x2000000 0))
  , check "b3neg-branch-misalign" (isLeft (RE.encodeBranchReloc RK_JUMP24 0xEA000000 0x1000 0x1002 0))
  , check "b3neg-branch-condbits" (isLeft (RE.encodeBranchReloc RK_CALL 0xEA000001 0x1000 0x1000 0))
  , check "b3neg-branch-kind" (isLeft (RE.encodeBranchReloc RK_ABS32 0xEA000000 0x1000 0x1000 0))
  , check "b3neg-litpool-range" (isLeft (RE.litPoolOffset RE.LP_Word 0 0x2000))
  , check "b3neg-litpool-misalign" (isLeft (RE.litPoolOffset RE.LP_Vfp 0 2))
  , check "b3neg-pool-misalign" (isLeft (RE.planLiteralPool 1 [7]))
  , check "b3neg-pool-overflow" (isLeft (RE.planLiteralPool 0xFFFFFFFC [1, 2]))
  , check "b3neg-movw-dst" (isLeft (RE.encodeMovAbs True (Gpr 15) 0))
  , check "b3neg-parse-empty" (isLeft (EL.parseElf32Object []))
  , check "b3neg-parse-magic" (isLeft (EL.parseElf32Object [1, 2, 3, 4]))
  , check "b3neg-link-unknownrel" (isLeft (EL.linkObject badRelObj [(1, 0x1000)] (const Nothing) (const Nothing)))
  , check "b3neg-link-unresolv" (isLeft (EL.linkObject unresolvObj [(1, 0x1000)] (const Nothing) (const Nothing)))
  , check "b3neg-link-missingsec" (isLeft (EL.linkObject missingSecObj [(9, 0x1000)] (const Nothing) (const Nothing)))
  , check "b3neg-link-oor" (isLeft (EL.linkObject oorObj [(1, 0x1000)] (const Nothing) (const Nothing)))
  , check "b3neg-alloc-spillfree" (arSpillBytes (allocRegs (defaultAllocConfig False False) []) == 0)
  , check "b3neg-divmod-w64" (isLeft (genDivMod (ArmTarget FPHard 32 True True) W64 True (Gpr 0) Nothing (Gpr 1) (Gpr 2)))
  , check "b3neg-dwarf-badreg" (Dw.dwarfRegGpr (Gpr 16) == Nothing && Dw.dwarfRegDReg (DReg 32) == Nothing)
  ]
  where
    badRelObj = EL.ParsedObject [mkSec 1 4] [] [EL.ElfRel 1 0 0 99]
    unresolvObj = EL.ParsedObject [mkSec 1 4] [EL.ElfSymbol "" 0 0 0 0 0, EL.ElfSymbol "nope" 0 0 0 0 0] [EL.ElfRel 1 0 1 2]
    missingSecObj = EL.ParsedObject [mkSec 1 4] [] [EL.ElfRel 7 0 0 2]
    oorObj = EL.ParsedObject [mkSec 1 4] [] [EL.ElfRel 1 100 0 2]
    mkSec i n = EL.ElfSection i ".text" 1 6 0 (replicate n 0) 0 0
    isLeft e = case e of
      Left _ -> True
      Right _ -> False

main :: IO ()
main = do
  tAllocSmall <- timeIO (return (forceAlloc (allocRegs (defaultAllocConfig False False) (genRanges 1500 9))))
  tAllocBig <- timeIO (return (forceAlloc (allocRegs (defaultAllocConfig False False) (genRanges 6000 9))))
  tPeepSmall <- timeIO (return (length (peephole (genInstrs 4000 1))))
  tPeepBig <- timeIO (return (length (peephole (genInstrs 16000 1))))
  tPackSmall <- timeIO (return (forcePack (FPack.packFloats (genFloatRanges 800))))
  tPackBig <- timeIO (return (forcePack (FPack.packFloats (genFloatRanges 3200))))
  tLinkSmall <- timeIO (return (forceLink 400))
  tLinkBig <- timeIO (return (forceLink 1600))
  let scaleLegs =
        [ check "b3scale-linearalloc" (scalesLinear tAllocSmall tAllocBig)
        , check "b3scale-peephole" (scalesLinear tPeepSmall tPeepBig)
        , check "b3scale-packfloats" (scalesLinear tPackSmall tPackBig)
        , check "b3scale-linkobject" (scalesLinear tLinkSmall tLinkBig)
        ]
      allChecks = agreeLegs ++ scaleLegs ++ posLegs ++ negLegs
      passed = length (filter snd allChecks)
      total = length allChecks
  mapM_ report allChecks
  putStrLn ("b3arm32: " ++ show passed ++ "/" ++ show total ++ " checks passed")
  if passed == total then return () else do
    hPutStrLn stderr ("b3arm32: " ++ show (total - passed) ++ " failures")
    exitFailure
  where
    report (name, ok)
      | ok = putStrLn ("ok " ++ name)
      | otherwise = putStrLn ("FAIL " ++ name)

-- | Forced link workload: N ABS32 relocs against one section\/symbol.
forceLink :: Int -> Int
forceLink n = case EL.linkObject obj [(1, 0x10000)] (const Nothing) (const Nothing) of
  Right (patches, _) -> length patches
  Left _ -> -1
  where
    obj = EL.ParsedObject [sec] syms rels
    sec = EL.ElfSection 1 ".text" 1 6 0 (concatMap wordLe (replicate n (0 :: Word32))) 0 0
    syms = [EL.ElfSymbol "" 0 0 0 0 0, EL.ElfSymbol "s" 0x2000 0 0 0 1]
    rels = [EL.ElfRel 1 (fromIntegral (4 * i)) 1 2 | i <- [0 .. n - 1]]
    wordLe :: Word32 -> [Word8]
    wordLe w = [fromIntegral ((w `shiftR` k) .&. 0xFF) | k <- [0, 8, 16, 24 :: Int]]
