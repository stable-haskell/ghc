{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source for later pinned capture/native/JAR differential. UNRUN.
-- Shape BET: twelve closed unary direct Char# predicates with one literal
-- (eqChar#/neChar#/ltChar#/leChar#/gtChar#/geChar#), literals in both
-- operand positions, NUL/non-BMP scalar literal edges. Keep this source
-- unchanged when capture decides whether that shape exists; do not add a
-- spare formal, rewrite JSTG, or guess exported worker names.
--
-- Literals use the standard MagicHash unboxed Char# vocabulary ('A'#),
-- the same family as the Word# ## literals in the sibling
-- predicateliteral fixture. The ordered workers use a NUL literal and a
-- first-non-BMP-scalar literal spelled with Haskell named/hex escapes.
-- Inputs additionally cover surrogate edges, BMP/non-BMP boundary and
-- max scalar as formal-side values.
module Main (main) where

import GHC.Exts (Char (C#), Char#, Int (I#), Int#,
  eqChar#, neChar#, ltChar#, leChar#, gtChar#, geChar#)

{-# NOINLINE rawEqLitC #-}
rawEqLitC :: Char# -> Int#
rawEqLitC c = eqChar# c 'A'#

{-# NOINLINE rawEqLitCLeft #-}
rawEqLitCLeft :: Char# -> Int#
rawEqLitCLeft c = eqChar# 'A'# c

{-# NOINLINE rawNeLitC #-}
rawNeLitC :: Char# -> Int#
rawNeLitC c = neChar# c 'A'#

{-# NOINLINE rawNeLitCLeft #-}
rawNeLitCLeft :: Char# -> Int#
rawNeLitCLeft c = neChar# 'A'# c

{-# NOINLINE rawLtLitC #-}
rawLtLitC :: Char# -> Int#
rawLtLitC c = ltChar# c '\x10000'#

{-# NOINLINE rawLtLitCLeft #-}
rawLtLitCLeft :: Char# -> Int#
rawLtLitCLeft c = ltChar# '\NUL'# c

{-# NOINLINE rawLeLitC #-}
rawLeLitC :: Char# -> Int#
rawLeLitC c = leChar# c '\x10000'#

{-# NOINLINE rawLeLitCLeft #-}
rawLeLitCLeft :: Char# -> Int#
rawLeLitCLeft c = leChar# '\NUL'# c

{-# NOINLINE rawGtLitC #-}
rawGtLitC :: Char# -> Int#
rawGtLitC c = gtChar# c '\NUL'#

{-# NOINLINE rawGtLitCLeft #-}
rawGtLitCLeft :: Char# -> Int#
rawGtLitCLeft c = gtChar# '\x10000'# c

{-# NOINLINE rawGeLitC #-}
rawGeLitC :: Char# -> Int#
rawGeLitC c = geChar# c '\NUL'#

{-# NOINLINE rawGeLitCLeft #-}
rawGeLitCLeft :: Char# -> Int#
rawGeLitCLeft c = geChar# '\x10000'# c

eqLitC, eqLitCLeft, neLitC, neLitCLeft,
  ltLitC, ltLitCLeft, leLitC, leLitCLeft,
  gtLitC, gtLitCLeft, geLitC, geLitCLeft :: Char -> Char -> Int
eqLitC (C# x) _ = I# (rawEqLitC x)
eqLitCLeft (C# x) _ = I# (rawEqLitCLeft x)
neLitC (C# x) _ = I# (rawNeLitC x)
neLitCLeft (C# x) _ = I# (rawNeLitCLeft x)
ltLitC (C# x) _ = I# (rawLtLitC x)
ltLitCLeft _ (C# y) = I# (rawLtLitCLeft y)
leLitC (C# x) _ = I# (rawLeLitC x)
leLitCLeft _ (C# y) = I# (rawLeLitCLeft y)
gtLitC (C# x) _ = I# (rawGtLitC x)
gtLitCLeft _ (C# y) = I# (rawGtLitCLeft y)
geLitC (C# x) _ = I# (rawGeLitC x)
geLitCLeft _ (C# y) = I# (rawGeLitCLeft y)

-- NUL/ASCII/Latin-1/surrogate-edge/BMP/non-BMP/max-scalar formal inputs;
-- later native stdout defines all one-hundred-eight rows.
inputs :: [Char]
inputs = [toEnum 0, toEnum 65, toEnum 0x7F, toEnum 0x80,
  toEnum 0xD7FF, toEnum 0xE000, toEnum 0xFFFF, toEnum 0x10000,
  toEnum 0x10FFFF]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\x -> print (operation x (toEnum 65))) inputs)
  [eqLitC, eqLitCLeft, neLitC, neLitCLeft,
   ltLitC, ltLitCLeft, leLitC, leLitCLeft,
   gtLitC, gtLitCLeft, geLitC, geLitCLeft]
