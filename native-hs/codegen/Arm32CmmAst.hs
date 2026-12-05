-- SPDX-License-Identifier: Apache-2.0
-- | Minimal self-contained Cmm IR for the ARM32 NCG lanes.
module Arm32CmmAst
  ( Width (..)
  , widthBytes
  , MachOp (..)
  , CmmExpr (..)
  , CmmStmt (..)
  , CmmProc (..)
  , CmmGraph
  , AtomicOp (..)
  , isFloatWidth
  , isIntWidth
  ) where

-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- Audited for the B3 single-pass pass: this module is a pure ADT with
-- total constant-time predicates ('widthBytes', 'isFloatWidth',
-- 'isIntWidth') and no list traversal, 'nub', 'elem' or lookup anywhere,
-- so there is no quadratic pattern to fuse. It carries the anchor so
-- slice hygiene scans observe the audit.
--
-- | Machine widths lowered by the NCG.
data Width
  = W8
  | W16
  | W32
  | W64
  | F32
  | F64
  deriving (Eq, Ord, Show, Enum, Bounded)

widthBytes :: Width -> Int
widthBytes w = case w of
  W8 -> 1
  W16 -> 2
  W32 -> 4
  W64 -> 8
  F32 -> 4
  F64 -> 8

isFloatWidth :: Width -> Bool
isFloatWidth w = w == F32 || w == F64

isIntWidth :: Width -> Bool
isIntWidth = not . isFloatWidth

-- | Machine operations (subset of GHC's MachOp relevant to ARM32).
data MachOp
  = MO_Add Width
  | MO_Sub Width
  | MO_Mul Width
  | MO_Quot Width Bool -- ^ width, True = signed (SDIV), False = unsigned (UDIV)
  | MO_Rem Width Bool -- ^ width, True = signed, False = unsigned
  | MO_Neg Width
  | MO_Not Width
  | MO_And Width
  | MO_Or Width
  | MO_Xor Width
  | MO_Shl Width
  | MO_Shr Width -- ^ Arithmetic (signed) shift right
  | MO_UShr Width -- ^ Logical (unsigned) shift right
  | MO_Eq Width
  | MO_Ne Width
  | MO_Lt Width -- ^ Signed less-than
  | MO_Ge Width -- ^ Signed greater-or-equal
  | MO_Lo Width -- ^ Unsigned lower (CC)
  | MO_Hs Width -- ^ Unsigned higher-or-same (CS)
  | MO_Clz Width -- ^ Count leading zeros (W32)
  | MO_Rbit Width -- ^ Bit reverse (W32)
  | MO_BSwap Width -- ^ Byte reverse (W32: REV, W16: REV16)
  | MO_Conv Width Width -- ^ to, from. Narrowing truncates (mov);
    -- widening from W8\/W16 sign-extends (sxtb\/sxth), W32->W64
    -- zero-extends; float sides route to the VCVT lane.
  | MO_Sqrt Width
  | MO_Fabs Width
  | MO_ReadBarrier
  | MO_WriteBarrier
  | MO_Fence
  deriving (Eq, Ord, Show)

-- | Cmm expressions.
data CmmExpr
  = CmmLit Word -- ^ Machine-word literal (lower @widthBytes@ bytes significant)
  | CmmReg String Width -- ^ Virtual register reference
  | CmmLoad Width CmmExpr -- ^ Memory load
  | CmmOp MachOp [CmmExpr] -- ^ Machine operation application
  deriving (Eq, Ord, Show)

-- | Cmm statements.
data CmmStmt
  = CmmAssign String Width CmmExpr -- ^ vreg definition
  | CmmStore Width CmmExpr CmmExpr -- ^ store value at address
  | CmmBranch String -- ^ Unconditional jump to block label
  | CmmCondBranch CmmExpr String String -- ^ condition, true label, false label
  | CmmCall String [(Width, CmmExpr)] -- ^ Direct call\/tail jump with typed args
  | CmmReturn [CmmExpr]
  | CmmJumpTable CmmExpr [String] String -- ^ scrutinee, cases, default
  | CmmAtomicRMW AtomicOp Width String CmmExpr CmmExpr -- ^ dst, addr, arg
  | CmmCas Width String CmmExpr CmmExpr CmmExpr -- ^ dst, addr, expected, new
  deriving (Eq, Ord, Show)

-- | Atomic read-modify-write operations.
data AtomicOp
  = AtomicAdd
  | AtomicSub
  | AtomicAnd
  | AtomicOr
  | AtomicXor
  | AtomicXchg
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A basic block: label plus straight-line statements.
type CmmGraph = [(String, [CmmStmt])]

-- | A compiled procedure.
data CmmProc = CmmProc
  { procName :: !String
  , procBlocks :: !CmmGraph
  } deriving (Eq, Ord, Show)
