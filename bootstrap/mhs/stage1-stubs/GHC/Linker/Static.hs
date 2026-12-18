-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows
-- compiler/GHC/Linker/Static.hs.
--
-- `-staticlib` archive products are not supported by the Stage 1
-- compiler, so `linkStaticLib` panics. This keeps GHC.SysTools.Ar
-- (the .a reader/writer) out of the Stage 1 closure: the real
-- GHC.Linker.Static is its only importer in the compiler.
-- GHC.Linker.Static.Utils is NOT stubbed: it is shared with the
-- executable linker.
module GHC.Linker.Static (linkStaticLib) where

import GHC.Prelude

import GHC.Driver.Session (DynFlags)
import GHC.Unit.Env (UnitEnv)
import GHC.Unit.Types (UnitId)
import GHC.Utils.Logger (Logger)
import GHC.Utils.Panic (panic)

-- | See the real GHC.Linker.Static.linkStaticLib. Stage 1 panics:
-- producing static archives would pull GHC.SysTools.Ar into the
-- bootstrap compiler for a feature it does not offer.
linkStaticLib :: Logger -> DynFlags -> UnitEnv -> [String] -> [UnitId] -> IO ()
linkStaticLib _ _ _ _ _
  = panic "GHC.Linker.Static.linkStaticLib: -staticlib not supported in Stage 1"
