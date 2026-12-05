-- SPDX-License-Identifier: Apache-2.0
-- | Phase 2: 64-bit integer lowering on @Reg64@ pairs (@adds\/adc@,
-- @subs\/sbc@, @umull+mla+mla@, predicated shifts, @cmp\/cmpeq@).
--
-- Builders are pure and take explicit registers. @dst@ must not alias the
-- sources except where documented; single-register temporaries use ip.
--
-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- B3 single-pass optimisation slice: the split 64-bit memory paths in
-- this module ('load64', 'store64') associate their four-segment
-- concatenations to the right so every segment is traversed once.
-- Fragment order and encodings are unchanged.
module Arm32CodeGen64
  ( Reg64 (..)
  , genAdd64
  , genSub64
  , genMul64
  , genNeg64
  , genAnd64
  , genOr64
  , genXor64
  , genNot64
  , genShl64Imm
  , genLShr64Imm
  , genAShr64Imm
  , genShl64Reg
  , genLShr64Reg
  , genAShr64Reg
  , genEq64
  , genSubS64
  , genZeroExtend64
  , genSignExtend64
  , load64
  , store64
  ) where

import Arm32Cond (Cond (..))
import Arm32Instr
import Arm32Regs

-- | 64-bit value in a GPR pair (lo, hi).
data Reg64 = Reg64
  { r64Lo :: !Gpr
  , r64Hi :: !Gpr
  } deriving (Eq, Ord, Show)

-- | @MO_Add W64@: adds lo + adc hi.
genAdd64 :: Reg64 -> Reg64 -> Reg64 -> [Instr]
genAdd64 (Reg64 dlo dhi) (Reg64 alo ahi) (Reg64 blo bhi) =
  [ IAdd True C_AL dlo alo (OpReg blo)
  , IAdc False C_AL dhi ahi (OpReg bhi)
  ]

-- | @MO_Sub W64@: subs lo + sbc hi.
genSub64 :: Reg64 -> Reg64 -> Reg64 -> [Instr]
genSub64 (Reg64 dlo dhi) (Reg64 alo ahi) (Reg64 blo bhi) =
  [ ISub True C_AL dlo alo (OpReg blo)
  , ISbc False C_AL dhi ahi (OpReg bhi)
  ]

-- | @MO_Mul W64@: umull + mla + mla. @dst@ must not alias the sources.
genMul64 :: Reg64 -> Reg64 -> Reg64 -> [Instr]
genMul64 (Reg64 dlo dhi) (Reg64 alo ahi) (Reg64 blo bhi) =
  [ IUmull False C_AL dlo dhi alo blo
  , IMla False C_AL dhi alo bhi dhi
  , IMla False C_AL dhi ahi blo dhi
  ]

-- | @MO_S_Neg W64@: rsbs lo + rsc hi.
genNeg64 :: Reg64 -> Reg64 -> [Instr]
genNeg64 (Reg64 dlo dhi) (Reg64 alo ahi) =
  [ IRsb True C_AL dlo alo (OpImm 0)
  , IRsc False C_AL dhi ahi (OpImm 0)
  ]

genAnd64, genOr64, genXor64 :: Reg64 -> Reg64 -> Reg64 -> [Instr]
genAnd64 (Reg64 dlo dhi) (Reg64 alo ahi) (Reg64 blo bhi) =
  [ IAnd False C_AL dlo alo (OpReg blo), IAnd False C_AL dhi ahi (OpReg bhi) ]
genOr64 (Reg64 dlo dhi) (Reg64 alo ahi) (Reg64 blo bhi) =
  [ IOrr False C_AL dlo alo (OpReg blo), IOrr False C_AL dhi ahi (OpReg bhi) ]
genXor64 (Reg64 dlo dhi) (Reg64 alo ahi) (Reg64 blo bhi) =
  [ IEor False C_AL dlo alo (OpReg blo), IEor False C_AL dhi ahi (OpReg bhi) ]

genNot64 :: Reg64 -> Reg64 -> [Instr]
genNot64 (Reg64 dlo dhi) (Reg64 alo ahi) =
  [ IMvn False C_AL dlo (OpReg alo), IMvn False C_AL dhi (OpReg ahi) ]

-- | @MO_Shl W64@ by an immediate. Alias-safe for dst == src.
genShl64Imm :: Reg64 -> Reg64 -> Int -> [Instr]
genShl64Imm (Reg64 dlo dhi) (Reg64 slo shi) n
  | n <= 0 = [IMov False C_AL dlo (OpReg slo), IMov False C_AL dhi (OpReg shi)]
  | n < 32 =
      [ IMov False C_AL dhi (OpShift shi (ShiftLsl n))
      , IOrr False C_AL dhi dhi (OpShift slo (ShiftLsr (32 - n)))
      , IMov False C_AL dlo (OpShift slo (ShiftLsl n))
      ]
  | n == 32 = [IMov False C_AL dhi (OpReg slo), IMov False C_AL dlo (OpImm 0)]
  | n < 64 =
      [ IMov False C_AL dhi (OpShift slo (ShiftLsl (n - 32)))
      , IMov False C_AL dlo (OpImm 0)
      ]
  | otherwise = [IMov False C_AL dlo (OpImm 0), IMov False C_AL dhi (OpImm 0)]

-- | @MO_U_Shr W64@ by an immediate. Alias-safe for dst == src.
genLShr64Imm :: Reg64 -> Reg64 -> Int -> [Instr]
genLShr64Imm (Reg64 dlo dhi) (Reg64 slo shi) n
  | n <= 0 = [IMov False C_AL dlo (OpReg slo), IMov False C_AL dhi (OpReg shi)]
  | n < 32 =
      [ IMov False C_AL dlo (OpShift slo (ShiftLsr n))
      , IOrr False C_AL dlo dlo (OpShift shi (ShiftLsl (32 - n)))
      , IMov False C_AL dhi (OpShift shi (ShiftLsr n))
      ]
  | n == 32 = [IMov False C_AL dlo (OpReg shi), IMov False C_AL dhi (OpImm 0)]
  | n < 64 =
      [ IMov False C_AL dlo (OpShift shi (ShiftLsr (n - 32)))
      , IMov False C_AL dhi (OpImm 0)
      ]
  | otherwise = [IMov False C_AL dlo (OpImm 0), IMov False C_AL dhi (OpImm 0)]

-- | @MO_S_Shr W64@ by an immediate. Alias-safe for dst == src.
genAShr64Imm :: Reg64 -> Reg64 -> Int -> [Instr]
genAShr64Imm (Reg64 dlo dhi) (Reg64 slo shi) n
  | n <= 0 = [IMov False C_AL dlo (OpReg slo), IMov False C_AL dhi (OpReg shi)]
  | n < 32 =
      [ IMov False C_AL dlo (OpShift slo (ShiftLsr n))
      , IOrr False C_AL dlo dlo (OpShift shi (ShiftLsl (32 - n)))
      , IMov False C_AL dhi (OpShift shi (ShiftAsr n))
      ]
  | n == 32 =
      [ IMov False C_AL dlo (OpReg shi)
      , IMov False C_AL dhi (OpShift shi (ShiftAsr 31))
      ]
  | n < 64 =
      [ IMov False C_AL dlo (OpShift shi (ShiftAsr (n - 32)))
      , IMov False C_AL dhi (OpShift shi (ShiftAsr 31))
      ]
  | otherwise =
      [ IMov False C_AL dhi (OpShift shi (ShiftAsr 31))
      , IMov False C_AL dlo (OpReg dhi)
      ]

-- Variable shifts: branchy sequences over the 6-bit count with a unique
-- numeric label suffix. Counts >= 64 saturate to the identity/zero/sign
-- result, matching the immmediates above at the boundary.
shlRegCore :: Reg64 -> Reg64 -> Gpr -> Int -> [Instr]
shlRegCore (Reg64 dlo dhi) (Reg64 slo shi) y u =
  [ ICmp C_AL y (OpImm 64)
  , IB C_CS ("sh64z" ++ show u)
  , ICmp C_AL y (OpImm 32)
  , IB C_CS ("sh64h" ++ show u)
  , IRsb False C_AL regIp y (OpImm 32)
  , IMov False C_AL dhi (OpShift shi (ShiftLslReg y))
  , IMov False C_AL regIp (OpShift slo (ShiftLsrReg regIp))
  , IOrr False C_AL dhi dhi (OpReg regIp)
  , IMov False C_AL dlo (OpShift slo (ShiftLslReg y))
  , IB C_AL ("sh64d" ++ show u)
  , ILabel ("sh64h" ++ show u)
  , ISub False C_AL regIp y (OpImm 32)
  , IMov False C_AL dhi (OpShift slo (ShiftLslReg regIp))
  , IMov False C_AL dlo (OpImm 0)
  , IB C_AL ("sh64d" ++ show u)
  , ILabel ("sh64z" ++ show u)
  , IMov False C_AL dlo (OpImm 0)
  , IMov False C_AL dhi (OpImm 0)
  , ILabel ("sh64d" ++ show u)
  ]

-- | Variable @MO_Shl@: uses ip as the single scratch.
genShl64Reg :: Reg64 -> Reg64 -> Gpr -> Int -> [Instr]
genShl64Reg = shlRegCore

genLShr64Reg :: Reg64 -> Reg64 -> Gpr -> Int -> [Instr]
genLShr64Reg (Reg64 dlo dhi) (Reg64 slo shi) y u =
  [ ICmp C_AL y (OpImm 64)
  , IB C_CS ("sh64z" ++ show u)
  , ICmp C_AL y (OpImm 32)
  , IB C_CS ("sh64h" ++ show u)
  , IRsb False C_AL regIp y (OpImm 32)
  , IMov False C_AL dlo (OpShift slo (ShiftLsrReg y))
  , IMov False C_AL regIp (OpShift shi (ShiftLslReg regIp))
  , IOrr False C_AL dlo dlo (OpReg regIp)
  , IMov False C_AL dhi (OpShift shi (ShiftLsrReg y))
  , IB C_AL ("sh64d" ++ show u)
  , ILabel ("sh64h" ++ show u)
  , ISub False C_AL regIp y (OpImm 32)
  , IMov False C_AL dlo (OpShift shi (ShiftLsrReg regIp))
  , IMov False C_AL dhi (OpImm 0)
  , IB C_AL ("sh64d" ++ show u)
  , ILabel ("sh64z" ++ show u)
  , IMov False C_AL dlo (OpImm 0)
  , IMov False C_AL dhi (OpImm 0)
  , ILabel ("sh64d" ++ show u)
  ]

genAShr64Reg :: Reg64 -> Reg64 -> Gpr -> Int -> [Instr]
genAShr64Reg (Reg64 dlo dhi) (Reg64 slo shi) y u =
  [ ICmp C_AL y (OpImm 64)
  , IB C_CS ("sh64s" ++ show u)
  , ICmp C_AL y (OpImm 32)
  , IB C_CS ("sh64h" ++ show u)
  , IRsb False C_AL regIp y (OpImm 32)
  , IMov False C_AL dlo (OpShift slo (ShiftLsrReg y))
  , IMov False C_AL regIp (OpShift shi (ShiftLslReg regIp))
  , IOrr False C_AL dlo dlo (OpReg regIp)
  , IMov False C_AL dhi (OpShift shi (ShiftAsrReg y))
  , IB C_AL ("sh64d" ++ show u)
  , ILabel ("sh64h" ++ show u)
  , ISub False C_AL regIp y (OpImm 32)
  , IMov False C_AL dlo (OpShift shi (ShiftAsrReg regIp))
  , IMov False C_AL dhi (OpShift shi (ShiftAsr 31))
  , IB C_AL ("sh64d" ++ show u)
  , ILabel ("sh64s" ++ show u)
  , IMov False C_AL dhi (OpShift shi (ShiftAsr 31))
  , IMov False C_AL dlo (OpReg dhi)
  , ILabel ("sh64d" ++ show u)
  ]

-- | @MO_Eq\/Ne W64@: cmp hi + cmpeq lo leaves flags for beq\/bne.
genEq64 :: Reg64 -> Reg64 -> [Instr]
genEq64 (Reg64 alo ahi) (Reg64 blo bhi) =
  [ ICmp C_AL ahi (OpReg bhi)
  , ICmp C_EQ alo (OpReg blo)
  ]

-- | Signed\/unsigned 64-bit ordering: subs ip + sbcs ip leaves flags for
-- lt\/ge (signed) or lo\/hs (unsigned) branches.
genSubS64 :: Reg64 -> Reg64 -> [Instr]
genSubS64 (Reg64 alo ahi) (Reg64 blo bhi) =
  [ ISub True C_AL regIp alo (OpReg blo)
  , ISbc True C_AL regIp ahi (OpReg bhi)
  ]

-- | @MO_UU_Conv W64 <- W32@: zero-extend.
genZeroExtend64 :: Reg64 -> Gpr -> [Instr]
genZeroExtend64 (Reg64 dlo dhi) s =
  [IMov False C_AL dlo (OpReg s), IMov False C_AL dhi (OpImm 0)]

-- | @MO_SS_Conv W64 <- W32@: sign-extend.
genSignExtend64 :: Reg64 -> Gpr -> [Instr]
genSignExtend64 (Reg64 dlo dhi) s =
  [IMov False C_AL dlo (OpReg s), IMov False C_AL dhi (OpShift s (ShiftAsr 31))]

-- | 64-bit load: LDRD on known 8-byte-aligned Sp\/Hp slots, else two LDRs.
--
-- See Note [B3 Arm32 NCG Perf]: the split path is right-associated so
-- the four segments are each traversed once; the pre-B3 left-nested
-- chain re-walked the leading address-materialisation per level.
load64 :: Reg64 -> Gpr -> Int -> Bool -> [Instr]
load64 (Reg64 dlo dhi) base off aligned
  | aligned =
      let (pre, m) = amodeMem MW_Double base off
      in pre ++ [ILdrd C_AL dlo dhi m]
  | otherwise =
      let (pre1, m1) = amodeMem MW_Word base off
          (pre2, m2) = amodeMem MW_Word base (off + 4)
      in pre1 ++ ([ILdr MW_Word C_AL dlo m1] ++ (pre2 ++ [ILdr MW_Word C_AL dhi m2]))

-- | 64-bit store: STRD on known 8-byte-aligned Sp\/Hp slots, else two STRs.
--
-- See Note [B3 Arm32 NCG Perf]: right-associated like 'load64' above.
store64 :: Reg64 -> Gpr -> Int -> Bool -> [Instr]
store64 (Reg64 slo shi) base off aligned
  | aligned =
      let (pre, m) = amodeMem MW_Double base off
      in pre ++ [IStrd C_AL slo shi m]
  | otherwise =
      let (pre1, m1) = amodeMem MW_Word base off
          (pre2, m2) = amodeMem MW_Word base (off + 4)
      in pre1 ++ ([IStr MW_Word C_AL slo m1] ++ (pre2 ++ [IStr MW_Word C_AL shi m2]))
