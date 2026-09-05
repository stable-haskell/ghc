-- SPDX-License-Identifier: Apache-2.0
-- Goal 0002 AC8: Core plugin whose rewrite is visible in exported STG.
-- Replaces the RHS of top-level `ac8Marker` with I# 424242#.
module Ac8Marker (plugin) where

import GHC.Plugins

plugin :: Plugin
plugin =
  defaultPlugin
    { pluginRecompile = purePlugin
    , installCoreToDos = \_ todos ->
        return (todos ++ [CoreDoPluginPass "ac8-marker" rewrite])
    }

rewrite :: ModGuts -> CoreM ModGuts
rewrite guts = do
  putMsgS "AC8-MARKER-PLUGIN"
  return guts { mg_binds = map rewriteBind (mg_binds guts) }

rewriteBind :: CoreBind -> CoreBind
rewriteBind (NonRec b _rhs)
  | occNameString (getOccName b) == "ac8Marker"
  = NonRec b (mkUncheckedIntExpr 424242)
rewriteBind bind = bind
