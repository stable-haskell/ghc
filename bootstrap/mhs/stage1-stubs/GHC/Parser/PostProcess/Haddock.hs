-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows
-- compiler/GHC/Parser/PostProcess/Haddock.hs.
--
-- Stage 2 never passes -haddock, so attaching doc comments to the AST is dead
-- weight; skipping it also saves a full AST rebuild per parsed module.
module GHC.Parser.PostProcess.Haddock (addHaddockToModule) where

import GHC.Prelude
import GHC.Hs
import GHC.Types.SrcLoc
import GHC.Parser.Lexer (P)

addHaddockToModule :: Located (HsModule GhcPs) -> P (Located (HsModule GhcPs))
addHaddockToModule = pure
