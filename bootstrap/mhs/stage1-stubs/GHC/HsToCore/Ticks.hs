{-# LANGUAGE CPP #-}
-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/HsToCore/Ticks.hs.
--
-- Stage 2 enables no profiling, HPC, -g or breakpoints, so 'ticks_passes' is
-- always empty. A non-empty list means someone asked for instrumentation this
-- compiler cannot do: fail loudly instead of silently dropping ticks.
module GHC.HsToCore.Ticks
  ( TicksConfig (..)
  , Tick (..)
  , TickishType (..)
  , addTicksToBinds
  , isGoodSrcSpan'
  , stripTicksTopHsExpr
  ) where

import GHC.Prelude

import GHC.Hs
import GHC.Unit

import GHC.Core.TyCon

import GHC.Data.SizedSeq

import GHC.Utils.Panic
import GHC.Utils.Logger
import GHC.Types.SrcLoc
import GHC.Types.Name
import GHC.Types.Name.Set hiding (FreeVars)
import GHC.Types.Tickish
import GHC.Types.ProfAuto

#if defined(HAVE_HPC)
import Trace.Hpc.Mix
#else
-- Same constructors as the real module's fallback; only 'tick_label' mentions it.
data BoxLabel
  = ExpBox Bool
  | TopLevelBox [String]
  | LocalBox [String]
  | BinBox CondBox Bool

data CondBox
  = GuardBinBox
  | CondBinBox
  | QualBinBox
#endif

-- | Configuration for compilation pass to add tick for instrumentation
-- to binding sites.
data TicksConfig = TicksConfig
  { ticks_passes       :: ![TickishType]
  , ticks_profAuto     :: !ProfAuto
  , ticks_countEntries :: !Bool
  }

data Tick = Tick
  { tick_loc   :: SrcSpan   -- ^ Tick source span
  , tick_path  :: [String]  -- ^ Path to the declaration
  , tick_ids   :: [OccName] -- ^ Identifiers being bound
  , tick_label :: BoxLabel  -- ^ Label for the tick counter
  }

data TickishType
  = ProfNotes
  | HpcTicks
  | Breakpoints
  | SourceNotes
  deriving (Eq)

addTicksToBinds
        :: Logger
        -> TicksConfig
        -> Module
        -> ModLocation
        -> NameSet
        -> [TyCon]
        -> LHsBinds GhcTc
        -> IO (LHsBinds GhcTc, Maybe (FilePath, SizedSeq Tick))
addTicksToBinds _logger cfg _mod _mod_loc _exports _tyCons binds
  | null (ticks_passes cfg) = return (binds, Nothing)
  | otherwise = panic "GHC.HsToCore.Ticks: ticky/HPC/profiling/breakpoint instrumentation is not supported by the mhs Stage 1 compiler"

isGoodSrcSpan' :: SrcSpan -> Bool
isGoodSrcSpan' pos@(RealSrcSpan _ _) = srcSpanStart pos /= srcSpanEnd pos
isGoodSrcSpan' (UnhelpfulSpan _) = False

stripTicksTopHsExpr :: HsExpr GhcTc -> ([CoreTickish], HsExpr GhcTc)
stripTicksTopHsExpr (XExpr (HsTick t e)) = let (ts, body) = stripTicksTopHsExpr (unLoc e)
                                            in (t:ts, body)
stripTicksTopHsExpr e = ([], e)
