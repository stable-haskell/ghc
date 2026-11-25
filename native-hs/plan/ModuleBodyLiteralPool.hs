-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Code-owned expression bytes, separate from top-level address identities.
module ModuleBodyLiteralPool
  ( BodyLiteral (..), deriveBodyLiterals, encodeBodyLiteral ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast (AstDoc)
import ModuleLexicalInfo
import ModuleRequest hiding (encodeIdentity)
import PlanModel (PJson (..))

data BodyLiteral = BodyLiteral
  { blIndex :: Int
  , blBytes :: String
  , blUses :: [(LM.Identity,Integer,[Int])]
  } deriving (Eq,Show)

-- Source validation proves the complete occurrence inventory and physical
-- reader labels. Payload bytes are copied exactly: no decoding or NUL suffix.
deriveBodyLiterals :: AstDoc -> ModuleRequest -> Either String [BodyLiteral]
deriveBodyLiterals doc req = do
  validateSourceModuleRequest doc req
  let occurrences = [(rbaIdent alt,use) | alt <- mrBodyAlts req,
        use <- bodyAltLiteralUses alt]
      payloads = if any (not . null . bodyAltLexicalInfos) (mrBodyAlts req)
        then lexicalLiteralPool doc else []
  mapM_ (\(_,use) -> unless (luIndex use >= 0 && luIndex use < length payloads
        && payloads !! luIndex use == luBytes use)
      (Left "body literal occurrence disagrees with the source byte pool")) occurrences
  mapM (one occurrences) (zip [0..] payloads)
  where
    one occurrences (index,bytes) = do
      let uses = [(owner,luEntryLabel use,luPath use) | (owner,use) <- occurrences,
            luIndex use == index]
      unless (not (null uses)) (Left "source body literal has no physical reader")
      pure (BodyLiteral index bytes uses)

encodeBodyLiteral :: (LM.Identity -> PJson) -> BodyLiteral -> PJson
encodeBodyLiteral encodeIdentity row = PObj
  [ ("bytes",PStr (blBytes row))
  , ("index",PInt (toInteger (blIndex row)))
  , ("uses",PArr [PObj
      [("entry_label",PInt label),("owner",encodeIdentity owner),
       ("path",PArr (map (PInt . toInteger) path))]
      | (owner,label,path) <- blUses row]) ]
