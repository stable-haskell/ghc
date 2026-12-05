-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Code-owned expression bytes, separate from top-level address identities.
module ModuleBodyLiteralPool
  ( BodyLiteral (..), deriveBodyLiterals, encodeBodyLiteral
  , groupUsesByIndex ) where

import Control.Monad (unless)
import qualified Data.IntMap.Strict as IntMap
import qualified LinkMetadata as LM
import Jstg.Ast (AstDoc)
import ModuleLexicalInfo
import ModuleRequest hiding (encodeIdentity)
import PlanModel (PJson (..))

-- Note [B3 Literal Pool Grouping]
-- Pool derivation used to re-scan the occurrence list per payload
-- ('payloads !! index' plus a filtering pass per index):
-- @O(P * O)@ over payloads and occurrences. 'groupUsesByIndex'
-- folds all occurrences into one 'IntMap' in a single pass, so
-- derivation is @O((P + O) log P)@ with identical refusal verdicts
-- (See Note [B3 Native Plan Core Perf] in PlanModel).

data BodyLiteral = BodyLiteral
  { blIndex :: Int
  , blBytes :: String
  , blUses :: [(LM.Identity,Integer,[Int])]
  } deriving (Eq,Show)

-- | Occurrence owners grouped by literal index in one strict fold:
-- each occurrence is visited once
-- (See Note [B3 Literal Pool Grouping]).
groupUsesByIndex :: [(LM.Identity, LiteralUse)] -> IntMap.IntMap [(LM.Identity, LiteralUse)]
groupUsesByIndex = foldr insertOne IntMap.empty
  where
    insertOne entry@( _, use) = IntMap.insertWith (++) (luIndex use) [entry]

-- Source validation proves the complete occurrence inventory and physical
-- reader labels. Payload bytes are copied exactly: no decoding or NUL suffix.
deriveBodyLiterals :: AstDoc -> ModuleRequest -> Either String [BodyLiteral]
deriveBodyLiterals doc req = do
  validateSourceModuleRequest doc req
  let occurrences = [(rbaIdent alt,use) | alt <- mrBodyAlts req,
        use <- bodyAltLiteralUses alt]
      payloads = if any (not . null . bodyAltLexicalInfos) (mrBodyAlts req)
        then lexicalLiteralPool doc else []
      payloadMap = IntMap.fromList (zip [0..] payloads)
  mapM_ (\(_,use) -> unless (case IntMap.lookup (luIndex use) payloadMap of
          Just bytes -> luIndex use >= 0 && bytes == luBytes use
          Nothing -> False)
      (Left "body literal occurrence disagrees with the source byte pool")) occurrences
  let grouped = groupUsesByIndex occurrences
  mapM (one grouped) (zip [0..] payloads)
  where
    one grouped (index,bytes) = do
      let uses = [(owner,luEntryLabel use,luPath use) | (owner,use) <- IntMap.findWithDefault [] index grouped]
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
