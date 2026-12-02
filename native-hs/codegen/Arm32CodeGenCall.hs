-- SPDX-License-Identifier: Apache-2.0
-- | Phase 2: AAPCS foreign-call marshalling and tail jumps.
module Arm32CodeGenCall
  ( ArgTy (..)
  , ArgLoc (..)
  , CallSrc (..)
  , CallArg (..)
  , CallRes (..)
  , assignArgs
  , parallelGprMoves
  , genTailJump
  , genForeignCall
  ) where

import Arm32Config (FloatMode (..))
import Arm32Cond (Cond (..))
import Arm32Instr
import Arm32Regs

-- | Foreign argument classification.
data ArgTy
  = AInt
  | ALong -- ^ 64-bit integer (even\/odd pair or 8-aligned stack)
  | AFloat
  | ADouble
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Where an argument is delivered.
data ArgLoc
  = InGpr !Gpr
  | InGprPair !Gpr !Gpr
  | InS !SReg
  | InD !DReg
  | OnStack !Int -- ^ byte offset from sp
  deriving (Eq, Ord, Show)

-- | Where an argument value comes from.
data CallSrc
  = SrcGpr !Gpr
  | SrcPair !Gpr !Gpr
  | SrcS !SReg
  | SrcD !DReg
  deriving (Eq, Ord, Show)

-- | One marshalled argument.
data CallArg = CallArg
  { caTy :: !ArgTy
  , caSrc :: !CallSrc
  } deriving (Eq, Ord, Show)

-- | Where the result goes.
data CallRes
  = ResVoid
  | ResGpr !Gpr
  | ResPair !Gpr !Gpr
  | ResS !SReg
  | ResD !DReg
  deriving (Eq, Ord, Show)

-- | AAPCS assignment. Core regs r0-r3 then stack (kept 8-aligned at the
-- call); 64-bit values take an even\/odd pair (skipping an odd register)
-- or 8-aligned stack slots. Under HARD, floats back-fill s0-s15\/d0-d7;
-- under SOFTFP\/SOFT they follow the integer rules with vmov marshalling.
assignArgs :: FloatMode -> [ArgTy] -> [ArgLoc]
assignArgs mode tys = go tys 0 0 (replicate 16 False)
  where
    go :: [ArgTy] -> Int -> Int -> [Bool] -> [ArgLoc]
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
          let off = align ns 4
          in OnStack off : go ts ng (off + n) usedS
    longArg ts ng ns usedS =
      let ng' = if odd ng then ng + 1 else ng
      in if ng' <= 2
         then InGprPair (Gpr ng') (Gpr (ng' + 1)) : go ts (ng' + 2) ns usedS
         else let off = align ns 8
              in OnStack off : go ts ng (off + 8) usedS
    align x a = ((x + a - 1) `div` a) * a
    -- Note [Fail-closed VFP occupancy indexing]
    -- @used@ is threaded from @replicate 16 False@ and every update below
    -- preserves its length, so indices 0..15 are always in range on the
    -- reachable path. 'slotFree' still reads through the total
    -- 'drop'-and-match instead of the partial '(!!)', so a
    -- shorter-than-expected list degrades to "slot occupied" -- and
    -- allocation falls back to GPR\/stack -- instead of crashing.
    slotFree :: [Bool] -> Int -> Bool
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

-- | Haskell tail jump vs foreign tail jump. Non-Haskell targets go through
-- @movw\/movt ip@ + @bx ip@ so no JUMP24->Thumb linker veneer is needed.
genTailJump :: Bool -> String -> [Instr]
genTailJump isHaskell label
  | isHaskell = [IB C_AL label]
  | otherwise =
      [ IMovwSym regIp label RK_MOVW_ABS_NC
      , IMovtSym regIp label RK_MOVT_ABS
      , IBxReg regIp
      ]

-- | Emit a parallel GPR assignment @[(dst, src)]@ without clobbering any
-- @src@ still read by a remaining move, breaking cycles through 'regIp' (@r12@).
parallelGprMoves :: [(Gpr, Gpr)] -> [Instr]
parallelGprMoves raw = go [ (d, s) | (d, s) <- raw, d /= s ]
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

-- | Full foreign call: stack spills first (reading caller regs intact),
-- then cycle-safe parallel GPR marshalling, VFP marshalling, @bl@, and result move.
genForeignCall :: FloatMode -> String -> [CallArg] -> CallRes -> [Instr]
genForeignCall mode sym args res =
  let paired = zip args (assignArgs mode (map caTy args))
      gprPairs = concatMap extractGprMoves paired
      otherMoves = concatMap nonGprMove paired
  in otherMoves
       ++ parallelGprMoves gprPairs
       ++ [IBl sym]
       ++ moveRes
  where
    extractGprMoves (CallArg _ (SrcGpr r), InGpr d) = [(d, r)]
    extractGprMoves (CallArg _ (SrcPair lo hi), InGprPair d0 d1) = [(d0, lo), (d1, hi)]
    extractGprMoves _ = []

    nonGprMove (CallArg ty src, loc) = case (ty, src, loc) of
      (_, SrcGpr _, InGpr _) -> []
      (_, SrcPair _ _, InGprPair _ _) -> []
      (_, SrcS s, InS d)
        | s == d -> []
        | otherwise -> [IVmovSS C_AL d s]
      (_, SrcD d, InD e)
        | d == e -> []
        | otherwise -> [IVmovDD C_AL e d]
      -- SOFTFP\/SOFT float marshalling through core registers.
      (AFloat, SrcS s, InGpr d) -> [IVmovSC C_AL d s]
      (ADouble, SrcD d, InGprPair d0 d1) ->
        [IVmovD2C C_AL d0 d1 d]
      -- Stack spill of an argument.
      (_, SrcGpr r, OnStack off) -> [IStr MW_Word C_AL r (MemAddr regSpC off MW_Word)]
      (_, SrcPair lo hi, OnStack off) ->
        [ IStr MW_Word C_AL lo (MemAddr regSpC off MW_Word)
        , IStr MW_Word C_AL hi (MemAddr regSpC (off + 4) MW_Word)
        ]
      (_, SrcS s, OnStack off) -> [IVstrS C_AL s regSpC off]
      (_, SrcD d, OnStack off) -> [IVstr C_AL d regSpC off]
      _ -> [IComment ("unsupported arg move " ++ show ty)]
    moveRes = case res of
      ResVoid -> []
      ResGpr r
        | r == Gpr 0 -> []
        | otherwise -> [IMov False C_AL r (OpReg (Gpr 0))]
      ResPair lo hi ->
        parallelGprMoves [(lo, Gpr 0), (hi, Gpr 1)]
      ResS s
        | s == SReg 0 && mode == FPHard -> []
        | mode == FPHard -> [IVmovSS C_AL s (SReg 0)]
        | otherwise -> [IVmovCS C_AL s (Gpr 0)]
      ResD d
        | d == DReg 0 && mode == FPHard -> []
        | mode == FPHard -> [IVmovDD C_AL d (DReg 0)]
        | otherwise -> [IVmovC2D C_AL d (Gpr 0) (Gpr 1)]
