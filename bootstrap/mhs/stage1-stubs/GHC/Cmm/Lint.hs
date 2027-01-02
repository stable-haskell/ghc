-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/Cmm/Lint.hs.
-- -dcmm-lint is a no-op here (Nothing = no lint error).
module GHC.Cmm.Lint (
    cmmLint, cmmLintGraph
  ) where

import GHC.Prelude

import GHC.Platform
import GHC.Cmm
import GHC.Utils.Outputable

cmmLint :: (OutputableP Platform d, OutputableP Platform h)
        => Platform -> GenCmmGroup d h CmmGraph -> Maybe SDoc
cmmLint _ _ = Nothing

cmmLintGraph :: Platform -> CmmGraph -> Maybe SDoc
cmmLintGraph _ _ = Nothing
