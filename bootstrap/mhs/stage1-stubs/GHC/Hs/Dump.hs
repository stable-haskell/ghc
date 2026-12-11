-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/Hs/Dump.hs.
--
-- Same export list as the original, but without the 'Data' constraint: the AST
-- Data instances are not compiled in Stage 1 (see GHC.Hs.Instances stub).
module GHC.Hs.Dump
  ( showAstData
  , showAstDataFull
  , BlankSrcSpan(..)
  , BlankEpAnnotations(..)
  ) where

import GHC.Prelude
import GHC.Utils.Outputable

-- | Should source spans be removed from output.
data BlankSrcSpan = BlankSrcSpan | BlankSrcSpanFile | NoBlankSrcSpan
                  deriving (Eq,Show)

-- | Should EpAnnotations be removed from output.
data BlankEpAnnotations = BlankEpAnnotations | NoBlankEpAnnotations
                  deriving (Eq,Show)

showAstDataFull :: a -> SDoc
showAstDataFull = showAstData NoBlankSrcSpan NoBlankEpAnnotations

showAstData :: BlankSrcSpan -> BlankEpAnnotations -> a -> SDoc
showAstData _ _ _ = text "<ast dump disabled in mhs stage1>"
