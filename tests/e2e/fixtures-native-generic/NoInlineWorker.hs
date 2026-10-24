-- SPDX-License-Identifier: Apache-2.0
-- NoInlineWorker: generic native-collection acceptance program. A
-- NOINLINE @Int#@ worker CALLED BY @Main@, with a changed literal and
-- a second eligible worker.
--
-- Standalone Main program (module Main); compile this file alone with
-- the pinned GHC (-O0 -no-link) and capture the JSTG document. The
-- generic module seam must be able to carry its shape:
--
-- * @worker@ is a reentrant closure with two @Int#@ formals whose
--   body is a primop case (@<#@ on the scrutinee, @*#@\/@+#@ or @-#@
--   on the branches): a pure plan body, joined through the pure
--   adapter with VOID-erased nonzero-word bank geometry (formal 2,
--   incoming_w 2);
-- * @bump@ is a second eligible reentrant worker (pure plan body,
--   formal 2, incoming_w 2);
-- * @main@ calls both workers and prints the results: the caller is a
--   tail-transfer wrapper whose @get_own_info@ target resolves
--   against the actual collection placements, joined through the
--   generic tail template with actual target Info context;
-- * the whole-program entry (@:Main.main@) resolves to the placed
--   entry method with full wrapper attribution (binding, owner,
--   module-global label, declared Info), showing actual native
--   selection is reachable.
--
-- No execution performed; predicted stdout below is UNVERIFIED. The
-- changed literal (@4# 7#@) re-observes the worker so a stale cached
-- source cannot pass: rebuild from source and compare.
--
-- Predicted stdout (UNVERIFIED):
--   39
--   5
--   31
--   14
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Int (I#), Int#, isTrue#)
import GHC.Prim ((<#), (*#), (+#), (-#))

{-# NOINLINE worker #-}
worker :: Int# -> Int# -> Int#
worker x y = if isTrue# (x <# y) then x *# y +# 3# else x -# y

{-# NOINLINE bump #-}
bump :: Int# -> Int# -> Int#
bump x y = x +# y +# 1#

main :: IO ()
main = do
  print (I# (worker 4# 9#))
  print (I# (worker 9# 4#))
  print (I# (worker 4# 7#))
  print (I# (bump 4# 9#))
