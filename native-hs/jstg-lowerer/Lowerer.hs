-- SPDX-License-Identifier: Apache-2.0
-- | Raw-@Int#@ worker lowerer: gate first, emit only on success.
--
-- Takes a worker @JVal@ binding value, runs the strict structural gate
-- ('Jstg.Gate.requirePlusOneWorker') FIRST, and ONLY on success emits
-- the worker in exactly the IrV0 node vocabulary (@Param 0@,
-- @ConstI64 1@, @PrimAddInt(0,1)@), mirroring the canonical v0 worker
-- (@jvm/compiler/src/ghcjvm/compiler/ir/IrV0.java@ @plusOne@).
-- Any gate failure returns the refusal string and emits NOTHING:
-- name\/primop\/arity matching alone never authorizes emission.
module Lowerer
  ( IrNode (..)
  , lowerPlusOneWorker
  , renderIr
  ) where

import Jstg.Gate (requirePlusOneWorker)
import Jstg.Json (JVal)

-- | Exactly the IrV0 node vocabulary: nothing else exists in v0.
data IrNode
  = Param Int
  | ConstI64 Integer
  | PrimAddInt Int Int
  deriving (Eq, Show)

-- | Gate first, emit only on success. @Left@ carries the refusal
-- reason and emits nothing; @Right@ is always exactly the
-- three-node @x +# 1@ worker.
lowerPlusOneWorker :: JVal -> Either String [IrNode]
lowerPlusOneWorker val =
  case requirePlusOneWorker val of
    Left why -> Left why
    Right () -> Right [Param 0, ConstI64 1, PrimAddInt 0 1]

-- | One printable line per node, in id order.
renderIr :: [IrNode] -> [String]
renderIr = zipWith render ([0 ..] :: [Int])
  where
    render i (Param p) = show i ++ ": Param " ++ show p
    render i (ConstI64 c) = show i ++ ": ConstI64 " ++ show c
    render i (PrimAddInt l r) =
      show i ++ ": PrimAddInt(" ++ show l ++ "," ++ show r ++ ")"
