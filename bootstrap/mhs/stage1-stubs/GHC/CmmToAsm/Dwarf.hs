-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows
-- compiler/GHC/CmmToAsm/Dwarf.hs.
--
-- Stage 1 emits no DWARF debug info: with the GHC.Cmm.DebugBlock
-- stub, 'cmmDebugGen' always returns no blocks, so 'dwarfGen' here
-- always takes the empty case and the real Dwarf generator (with
-- GHC.CmmToAsm.Dwarf.Types / .Constants) stays out of the Stage 1
-- closure. Compiling with -g therefore produces no .debug_*
-- sections (code generation is unaffected) instead of failing.
module GHC.CmmToAsm.Dwarf (
  dwarfGen
  ) where

import GHC.Prelude

import GHC.Cmm.DebugBlock (DebugBlock)
import GHC.CmmToAsm.Config (NCGConfig)
import GHC.Types.Unique.DSM (DUniqSupply)
import GHC.Unit.Module (ModLocation)
import GHC.Utils.Outputable (IsDoc, empty)
import GHC.Utils.Panic (panic)

-- | Generate DWARF/debug information. Stage 1 stub: empty for the
-- (always empty, see GHC.Cmm.DebugBlock) block list; panics if debug
-- blocks somehow reach it.
dwarfGen :: IsDoc doc => String -> NCGConfig -> ModLocation -> DUniqSupply -> [DebugBlock] -> (doc, DUniqSupply)
dwarfGen _ _ _ us []    = (empty, us)
dwarfGen _ _ _ _  _     = panic "GHC.CmmToAsm.Dwarf.dwarfGen: DWARF generation not supported in Stage 1"
