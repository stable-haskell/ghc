-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE DataKinds, ImplicitParams, MagicHash, PolyKinds #-}

-- | X0b preserved reproducer (with X0bRaiseEntry): representation-polymorphic
-- primop results. GHC tolerates representation polymorphism in a primop's
-- result (positive) position, so these definitions end in @raise#@ at
-- @a :: TYPE r@, exactly like @GHC.Internal.Err.error@,
-- @errorWithoutStackTrace@, @undefined@ and @GHC.Internal.Exception.throw@.
-- The base frontend refused them (rc=3, "representation not known: operation
-- result"); the fixed frontend derives one lifted representative lane per
-- unknowable result lane.
module X0bRaiseLib (myError, myErrorNoTrace, myUndef, myThrow) where

import GHC.Exts (RuntimeRep, TYPE, raise#)

-- | Mirrors @error@: an implicit-argument constraint plus a value argument.
myError :: forall (r :: RuntimeRep) (a :: TYPE r). (?loc :: [Char]) => [Char] -> a
myError s = raise# s

-- | Mirrors @errorWithoutStackTrace@: a value argument, no constraint.
myErrorNoTrace :: forall (r :: RuntimeRep) (a :: TYPE r). [Char] -> a
myErrorNoTrace s = raise# s

-- | Mirrors @undefined@: a constraint, no value argument.
myUndef :: forall (r :: RuntimeRep) (a :: TYPE r). (?loc :: [Char]) => a
myUndef = raise# ?loc

-- | Mirrors @throw@: the @raise#@ sits under a case, as @throw@'s strict
-- @let@ leaves it under one. The branches raise different values so the
-- simplifier cannot merge them away at @-O1@.
myThrow :: forall (r :: RuntimeRep) (a :: TYPE r). [Char] -> a
myThrow s = case s of
  [] -> raise# []
  (_ : _) -> raise# s
