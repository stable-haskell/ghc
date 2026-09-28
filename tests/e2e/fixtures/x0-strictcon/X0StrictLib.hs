-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | X0 preserved reproducer (with X0StrictEntry): a let-bound strict
-- constructor applied to untagged parameters. The binding is used lazily
-- (lazy fields of Big), so the simplifier cannot pre-evaluate the
-- arguments even at -O1, and EnforceEpt rebuilds the application with a
-- bottom reps field. The base frontend forced that field and panicked
-- (mkSeqs); the fixed frontend derives arg_reps from the DataCon.
module X0StrictLib (Wrap (..), Pair (..), Big (..), go, usePair) where

import GHC.Exts

data Wrap = MkWrap Int# | OtherWrap Int#

data Pair = MkPair !Wrap !Wrap

data Big = MkBig Pair Pair

depth :: Wrap -> Int#
depth (MkWrap a) = a
depth (OtherWrap b) = b

usePair :: Pair -> Int#
usePair (MkPair x y) = depth x +# depth y

go :: Wrap -> Wrap -> Big
go x y = let p = MkPair x y in MkBig p p
