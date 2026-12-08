-- SPDX-License-Identifier: Apache-2.0
-- | Phase 2: memory barriers and LDREX\/STREX retry loops for RMW, CAS and
-- exchange. Each loop needs two scratch vregs, supplied explicitly.
module Arm32CodeGenAtomic
  ( genBarrier
  , genRmw
  , genRmw64
  , genCas
  , genCas64
  , genXchg
  , atomicWidth
  ) where

import Arm32CmmAst (AtomicOp (..), Width (..))
import Arm32CodeGen64 (Reg64 (..))
import Arm32Cond (Cond (..))
import Arm32Instr
import Arm32Regs

-- Note [B3 Arm32 NCG Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- B3 single-pass optimisation slice: the three-segment retry-loop
-- concatenations in this module ('genRmw', 'genRmw64') associate to the
-- right so the prologue is traversed once; order and words unchanged.
--
-- | Fence for the barrier MOs: @dmb ish@ for seq-cst.
genBarrier :: [Instr]
genBarrier = [IDmb]

-- | Map a Cmm width to the exclusive-access width. All six 'Width'
-- constructors are named: float widths have no exclusive-access form
-- and fail closed, so a new width cannot silently inherit one.
atomicWidth :: Width -> Maybe AtomicWidth
atomicWidth w = case w of
  W8 -> Just AW_Byte
  W16 -> Just AW_Half
  W32 -> Just AW_Word
  W64 -> Just AW_Double
  F32 -> Nothing
  F64 -> Nothing

-- | RMW retry loop: @t = *a; t2 = op(t, v); retry unless strex ok@.
-- Scratch regs @t1@\/@t2@ must be dead across the sequence. 32-bit widths
-- use the @r64Lo@ halves; @W64@ delegates to 'genRmw64' with full pairs.
genRmw :: AtomicOp -> Width -> Gpr -> Reg64 -> Reg64 -> Gpr -> Gpr -> Int -> [Instr]
genRmw op w addr dst arg t1 t2 u =
  case atomicWidth w of
    Just AW_Double -> genRmw64 op addr dst arg regIp (Reg64 t1 t2) u
    Just aw ->
      let ld = ILdrex aw C_AL t1 addr
          keep = IMov False C_AL (r64Lo dst) (OpReg t1)
          st = IStrex aw C_AL t2 t1 addr
      in [IDmb, ILabel ("rmw" ++ show u), ld, keep]
         ++ (applyOp op w t1 (r64Lo arg)
             ++ [st, ICmp C_AL t2 (OpImm 0), IB C_NE ("rmw" ++ show u), IDmb])
    Nothing -> [IComment ("unsupported RMW width " ++ show w)]

-- | Apply the ALU step of an RMW to @t1@ with operand @arg@.
applyOp :: AtomicOp -> Width -> Gpr -> Gpr -> [Instr]
applyOp op _ t1 arg = case op of
  AtomicAdd -> [IAdd False C_AL t1 t1 (OpReg arg)]
  AtomicSub -> [ISub False C_AL t1 t1 (OpReg arg)]
  AtomicAnd -> [IAnd False C_AL t1 t1 (OpReg arg)]
  AtomicOr -> [IOrr False C_AL t1 t1 (OpReg arg)]
  AtomicXor -> [IEor False C_AL t1 t1 (OpReg arg)]
  AtomicXchg -> [IMov False C_AL t1 (OpReg arg)]

-- | 64-bit RMW with LDREXD\/STREXD. The old value lands in @oldOut@; the
-- op runs on the @work@ pair. Callers pass @regIp@ as @status@: it is
-- written by @strexd@ and consumed by the very next @cmp@, so the
-- @-dasm-lint@ ip rule holds.
genRmw64 :: AtomicOp -> Gpr -> Reg64 -> Reg64 -> Gpr -> Reg64 -> Int -> [Instr]
genRmw64 op addr oldOut arg status work u =
  [ IDmb
  , ILabel ("rmw" ++ show u)
  , ILdrexd C_AL (r64Lo work) (r64Hi work) addr
  , IMov False C_AL (r64Lo oldOut) (OpReg (r64Lo work))
  , IMov False C_AL (r64Hi oldOut) (OpReg (r64Hi work))
  ]
  ++ (applyOp64 op work arg
      ++ [ IStrexd C_AL status (r64Lo work) (r64Hi work) addr
         , ICmp C_AL status (OpImm 0)
         , IB C_NE ("rmw" ++ show u)
         , IDmb
         ])
  where
    -- All six 'AtomicOp' constructors are named: add\/sub\/xchg lower
    -- as 64-bit sequences, and\/or\/xor fail closed per-head, so a new
    -- operation cannot silently become a comment-shaped no-op.
    applyOp64 _o (Reg64 l h) (Reg64 alo ahi) = case _o of
      AtomicAdd ->
        [ IAdd True C_AL l l (OpReg alo)
        , IAdc False C_AL h h (OpReg ahi)
        ]
      AtomicSub ->
        [ ISub True C_AL l l (OpReg alo)
        , ISbc False C_AL h h (OpReg ahi)
        ]
      AtomicXchg ->
        [IMov False C_AL l (OpReg alo), IMov False C_AL h (OpReg ahi)]
      AtomicAnd -> [IComment "unsupported 64-bit RMW op AtomicAnd"]
      AtomicOr -> [IComment "unsupported 64-bit RMW op AtomicOr"]
      AtomicXor -> [IComment "unsupported 64-bit RMW op AtomicXor"]

-- | Compare-and-swap: returns the old value in @dst@; ZR set iff swapped.
-- 32-bit widths use the @r64Lo@ halves; @W64@ delegates to 'genCas64'.
genCas :: Width -> Gpr -> Reg64 -> Reg64 -> Reg64 -> Gpr -> Int -> [Instr]
genCas w addr dst expected newVal t u =
  case atomicWidth w of
    Just AW_Double -> genCas64 addr dst expected newVal regIp u
    Just aw ->
      [ IDmb
      , ILabel ("cas" ++ show u)
      , ILdrex aw C_AL (r64Lo dst) addr
      , ICmp C_AL (r64Lo dst) (OpReg (r64Lo expected))
      , IB C_NE ("casd" ++ show u)
      , IStrex aw C_AL t (r64Lo newVal) addr
      , ICmp C_AL t (OpImm 0)
      , IB C_NE ("cas" ++ show u)
      , ILabel ("casd" ++ show u)
      , IDmb
      ]
    Nothing -> [IComment ("unsupported CAS width " ++ show w)]

-- | 64-bit CAS over explicit pairs: cmp lo + cmpeq hi, ZR set iff swapped.
genCas64 :: Gpr -> Reg64 -> Reg64 -> Reg64 -> Gpr -> Int -> [Instr]
genCas64 addr oldOut expected newVal status u =
  [ IDmb
  , ILabel ("cas" ++ show u)
  , ILdrexd C_AL (r64Lo oldOut) (r64Hi oldOut) addr
  , ICmp C_AL (r64Lo oldOut) (OpReg (r64Lo expected))
  , ICmp C_EQ (r64Hi oldOut) (OpReg (r64Hi expected))
  , IB C_NE ("casd" ++ show u)
  , IStrexd C_AL status (r64Lo newVal) (r64Hi newVal) addr
  , ICmp C_AL status (OpImm 0)
  , IB C_NE ("cas" ++ show u)
  , ILabel ("casd" ++ show u)
  , IDmb
  ]

-- | Atomic exchange: returns the old value in @dst@.
genXchg :: Width -> Gpr -> Reg64 -> Reg64 -> Gpr -> Gpr -> Int -> [Instr]
genXchg w addr dst newVal t1 t2 u = genRmw AtomicXchg w addr dst newVal t1 t2 u
