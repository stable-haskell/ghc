-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Compiler-owned lexical entries. Logical thunk arity is zero; its Info
-- factory's execution extent is the captured word/reference bank geometry.
module ModuleLexicalInfo
 ( LexicalInfo (..), LiteralUse (..), lexicalInfoLabel, lexicalInfoOwner
 , lexicalInfoPath, lexicalInfoFunction, lexicalMethodInfo, deriveLexicalInfos
 , deriveLiteralUses, lexicalRouteIsStandalone
 , lexicalLiteralPool, lexicalGlobalRefs
 , encodeLexicalInfo, decodeLexicalInfo, encodeLiteralUse, decodeLiteralUse
 , validateLexicalInfoRows, validateLiteralUses
 , encodeLocal, decodeLocal, encodeCapture, decodeCaptures ) where
import Control.Monad (unless)
import Data.List (nub,sortOn)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (JVal (..))
import FinishedMethod (MethodInfo (..),InfoKind (Thunk,ReturnPoint))
import ModuleLexicalThunkPlan
import PlanModel (PJson (..),asObj,asArr,asStr,asInt,planField)

data LexicalInfo
 = LexicalThunkInfo LM.Identity Integer AstIdent [Int] [LexicalCapture] (Maybe AstIdent)
 | LexicalResumeInfo LM.Identity Integer Integer [Int] [LexicalCapture] (Maybe AstIdent)
 deriving (Eq,Show)
data LiteralUse=LiteralUse
 { luEntryLabel :: Integer,luIndex :: Int,luPath :: [Int],luBytes :: String }
 deriving (Eq,Show)
lexicalInfoLabel :: LexicalInfo -> Integer
lexicalInfoLabel (LexicalThunkInfo _ label _ _ _ _)=label
lexicalInfoLabel (LexicalResumeInfo _ label _ _ _ _)=label
lexicalInfoOwner :: LexicalInfo -> LM.Identity
lexicalInfoOwner (LexicalThunkInfo owner _ _ _ _ _)=owner
lexicalInfoOwner (LexicalResumeInfo owner _ _ _ _ _)=owner
lexicalInfoPath :: LexicalInfo -> [Int]
lexicalInfoPath (LexicalThunkInfo _ _ _ path _ _)=path
lexicalInfoPath (LexicalResumeInfo _ _ _ path _ _)=path
-- | The local-function body a row is allocated under. Absent rows keep
-- the historical public-body numeric path; present rows anchor the same
-- numeric path relative to the named same-owner function body.
lexicalInfoFunction :: LexicalInfo -> Maybe AstIdent
lexicalInfoFunction (LexicalThunkInfo _ _ _ _ _ anchor)=anchor
lexicalInfoFunction (LexicalResumeInfo _ _ _ _ _ anchor)=anchor
lexicalMethodInfo :: LexicalInfo -> MethodInfo
lexicalMethodInfo row=case row of
 LexicalThunkInfo _ label _ _ captures _->let (w,r)=banks captures in
   MethodInfo (fromInteger label) Thunk (name label) (w+r) w r w r (w/=0)
 LexicalResumeInfo _ label _ _ saved _->let (w,r)=banks saved in
   MethodInfo (fromInteger label) ReturnPoint (name label) 1 0 1 w r False
 where name label="b"++show label

-- Source preorder is lexical path order; a thunk's allocating let precedes
-- its RHS's case nodes, and both precede the let tail. No naming heuristics.
-- Rows anchored to a local function keep the same numeric path relative
-- to that function body; the composite (anchor, path) key stays unique.
deriveLexicalInfos :: AstDoc -> LM.Identity -> Integer -> Either String [LexicalInfo]
deriveLexicalInfos doc owner base=do
 plan<-analyzeLexicalThunkPlan doc owner
 let events=sortOn eventPath (map Left (lexicalThunks plan)++map Right (lexicalCases plan))
 unless (base>=0 && base+toInteger (length events)<=2147483647) (Left "lexical placement exceeds Info index bounds")
 let indexed=zip [base+1..] events
     entry Nothing=Right base
     entry (Just local)=case [label | (label,Left thunk)<-indexed,thunkLocal thunk==local] of
       [label]->Right label
       _->Left "lexical resume owner is missing or ambiguous"
 rows<-mapM (\(label,event)->case event of
   Left thunk->pure (LexicalThunkInfo owner label (thunkLocal thunk) (thunkPath thunk) (thunkCaptures thunk) Nothing)
   Right site->do labelOwner<-entry (caseEntry site)
                  pure (LexicalResumeInfo owner label labelOwner (casePath site) (caseSaved site) Nothing)) indexed
 let firstLocal=base+toInteger (length rows)
     allowed=case docLocalFunctionGroups doc owner of
       Right groups->zip (concatMap (map localFunctionIdentity . localFunctionGroupMembers) groups) [firstLocal..]
       Left _->[]
 validateLexicalInfoRows owner base allowed rows
 pure rows
 where eventPath (Left thunk)=thunkPath thunk
       eventPath (Right site)=casePath site

-- | A lexical owner routes through the lexical family only while no static
-- local-function group is present. Group owners keep the scalar refusal
-- until the local-function emission slice lands their methods. Presence
-- is syntactic, so routing cannot regress on documents the closure
-- analysis does not cover.
lexicalRouteIsStandalone :: AstDoc -> LM.Identity -> Bool
lexicalRouteIsStandalone doc owner=
 case deriveLexicalInfos doc owner 0 of
  Right _->not (ownerHasStaticGroups doc owner)
  Left _->False

-- | Anchor identities render as binding/v/name/ord/parent on both the
-- Haskell and Java sides of the wire contract.
anchorKey :: Maybe AstIdent -> String
anchorKey Nothing=""
anchorKey (Just ident)="binding/v/"++identName ident
 ++"/"++maybe "-1" show (identOrdinal ident)++"/"++maybe "" id (identParent ident)

validateLexicalInfoRows :: LM.Identity -> Integer -> [(AstIdent,Integer)] -> [LexicalInfo] -> Either String ()
validateLexicalInfoRows owner base anchors rows=do
 unless (validOwner owner && validLabel base && not (null rows) && length rows<=512 && map lexicalInfoOwner rows==replicate (length rows) owner
   && map lexicalInfoLabel rows==[base+1..base+toInteger (length rows)]
   && orderedKeys==sortOn id orderedKeys
   && nub orderedKeys==orderedKeys
   && nub [(lexicalInfoFunction row,local) | row@(LexicalThunkInfo _ _ local _ _ _)<-rows]
     ==[(lexicalInfoFunction row,local) | row@(LexicalThunkInfo _ _ local _ _ _)<-rows])
   (Left "lexical Info rows are not the complete dense source preorder")
 mapM_ one rows
 where
 orderedKeys=[(anchorKey (lexicalInfoFunction row),lexicalInfoPath row) | row<-rows]
 one row=do
   let anchor=lexicalInfoFunction row
   unless (maybe True validLocal anchor)
     (Left "lexical Info function anchor is not a local value-binding identity")
   unless (maybe True (`elem` map fst anchors) anchor)
     (Left "lexical Info function anchor is outside the owner's local functions")
   unless (validLabel (lexicalInfoLabel row) && all (`elem` [0,1]) (lexicalInfoPath row))
     (Left "lexical Info path/label is invalid")
   case row of
     LexicalThunkInfo _ _ local _ captures _->unless (validLocal local && validCaptures captures)
       (Left "lexical thunk capture layout is invalid")
     LexicalResumeInfo _ label entry path saved anchor_->do
       unless (validCaptures saved && entry<label) (Left "lexical resume capture/entry layout is invalid")
       let ancestors=sortOn (length . fst) [(p,n) | LexicalThunkInfo _ n _ p _ anchor'<-rows,anchor'==anchor_,(p++[0]) `prefixOf` path]
           expectedEntry=case reverse ancestors of
             (_,n):_->n
             []->case anchor_ of
               Nothing->base
               Just fn->case lookup fn anchors of Just fl->fl; Nothing->base
       unless (entry==expectedEntry) (Left "lexical resume does not belong to its nearest RHS entry")

-- Identical document byte payloads in one module share one static Addr.
-- This pool is private compiler data, separate from foreign-label identities.
lexicalLiteralPool :: AstDoc -> [String]
lexicalLiteralPool doc=nub
 [literalHexBytes literal | AstBindGroup _ bs<-astItems doc,AstBind b _<-bs
 ,Just owner<-[key (binderIdent b)],Right plan<-[analyzeLexicalThunkPlan doc owner]
 ,literal<-lexicalLiterals plan]

deriveLiteralUses :: AstDoc -> LM.Identity -> Integer -> Either String [LiteralUse]
deriveLiteralUses doc owner base=do
 plan<-analyzeLexicalThunkPlan doc owner
 infos<-deriveLexicalInfos doc owner base
 let pool=lexicalLiteralPool doc
 mapM (one infos pool) (lexicalLiterals plan)
 where
 one infos pool literal=do
   entry<-case literalEntry literal of
     Nothing->Right base
     Just local->case [n | LexicalThunkInfo _ n i _ _ _<-infos,i==local] of
       [n]->Right n
       _->Left "literal use lacks its owning lexical entry"
   index<-case [i | (i,bytes)<-zip [0..] pool,bytes==literalHexBytes literal] of
     [i]->Right i
     _->Left "literal use lacks a unique source byte pool slot"
   let candidates=sortOn (length . fst)
         [(path,label) | LexicalResumeInfo _ label ownerEntry path _ _<-infos
         ,ownerEntry==entry,(path++[1]) `prefixOf` literalPath literal]
       physical=case reverse candidates of (_,label):_->label; []->entry
   pure (LiteralUse physical index (literalPath literal) (literalHexBytes literal))

-- A literal executes in its innermost lexical RHS and, within that entry,
-- its innermost resumed case branch. Its owner may therefore be a resume.
validateLiteralUses :: Integer -> [LexicalInfo] -> [LiteralUse] -> Either String ()
validateLiteralUses base infos uses=mapM_ one uses
 where
 one use=do
   let thunks=sortOn (length . fst) [(p,n) | LexicalThunkInfo _ n _ p _ _<-infos,(p++[0]) `prefixOf` luPath use]
       logical=case reverse thunks of (_,n):_->n; []->base
       resumes=sortOn (length . fst) [(p,n) | LexicalResumeInfo _ n entry p _ _<-infos,entry==logical,(p++[1]) `prefixOf` luPath use]
       physical=case reverse resumes of (_,n):_->n; []->logical
   unless (luEntryLabel use==physical && luIndex use>=0 && toInteger (luIndex use)<=2147483647
     && all (`elem` [0,1]) (luPath use) && even (length (luBytes use))
     && all (`elem` "0123456789abcdef") (luBytes use))
     (Left "lexical literal does not belong to its physical source block")

lexicalGlobalRefs :: AstDoc -> LM.Identity -> Either String [LM.Identity]
lexicalGlobalRefs doc owner=do
 _<-analyzeLexicalThunkPlan doc owner
 body<-case [body | AstBindGroup _ bs<-astItems doc,AstBind b AstClosure{closureBody=body}<-bs,key (binderIdent b)==Just owner] of
   [body]->Right body
   _->Left "lexical reference owner is ambiguous"
 pure (nub [full | ident<-globals body,Just full<-[key ident]])
 where
 globals expression=case expression of
   AstApp fun args->fun:vars args
   AstOp _ args _ _->vars args
   AstCon _ args _->vars args
   AstLet _ bs rest->concatMap rhsGlobals bs++globals rest
   AstCase scrut _ _ alts->globals scrut++concat [globals body | AstAlt _ _ body<-alts]
   _->[]
 vars args=[ident | AstVar ident<-args]
 rhsGlobals (AstBind _ AstClosure{closureBody=body})=globals body
 rhsGlobals (AstBind _ (AstConRhs _ _ args _))=vars args

encodeLexicalInfo :: (LM.Identity -> PJson) -> LexicalInfo -> PJson
encodeLexicalInfo identity row=object (common row++case row of
 LexicalThunkInfo _ _ local _ captures _->
   [("role",PStr "thunk"),("local",encodeLocal local),("source_arity",PInt 0),("captures",PArr (map encodeCapture captures))]
 LexicalResumeInfo _ _ entry _ saved _->
   [("role",PStr "resume"),("entry_label",PInt entry),("incoming",PArr [PStr "lifted"]),("saved",PArr (map encodeCapture saved))])
 where common info=[("owner",identity (lexicalInfoOwner info)),("label",PInt (lexicalInfoLabel info))
              ,("info_index",PInt (lexicalInfoLabel info)),("path",encodePath (lexicalInfoPath info))]
              ++[("function_id",encodeLocal fn) | Just fn<-[lexicalInfoFunction info]]

decodeLexicalInfo :: (String -> JVal -> Either String LM.Identity) -> String -> JVal -> Either String LexicalInfo
decodeLexicalInfo identity ctx value=do
 fields<-asObj ctx value
 role<-fieldStr fields "role"
 let common=["owner","label","info_index","path","role"]
 keys ctx (common++case role of "thunk"->["local","source_arity","captures"]; "resume"->["entry_label","incoming","saved"]; _->[]) ["function_id"] fields
 owner<-planField "owner" fields >>= identity (ctx++".owner")
 label<-fieldInt fields "label"
 index<-fieldInt fields "info_index"
 path<-planField "path" fields >>= decodePath
 anchor<-case lookup "function_id" fields of
   Nothing->pure Nothing
   Just raw->Just <$> (decodeLocal raw)
 unless (validOwner owner && validLabel label && index==label) (Left "lexical label/index mismatch")
 case role of
   "thunk"->do
     local<-planField "local" fields >>= decodeLocal
     arity<-fieldInt fields "source_arity"
     captures<-planField "captures" fields >>= decodeCaptures
     unless (arity==0) (Left "captured source thunk must remain nullary")
     pure (LexicalThunkInfo owner label local path captures anchor)
   "resume"->do
     entry<-fieldInt fields "entry_label"
     incoming<-planField "incoming" fields >>= asArr "lexical incoming" >>= mapM (asStr "lexical incoming[]")
     saved<-planField "saved" fields >>= decodeCaptures
     unless (validLabel entry && entry<label && incoming==["lifted"]) (Left "lexical resume incoming/entry contract is invalid")
     pure (LexicalResumeInfo owner label entry path saved anchor)
   _->Left "unknown lexical Info role"

encodeLiteralUse :: LiteralUse -> PJson
encodeLiteralUse use=object [("entry_label",PInt (luEntryLabel use)),("index",PInt (toInteger (luIndex use)))
 ,("path",encodePath (luPath use)),("bytes",PStr (luBytes use))]
decodeLiteralUse :: JVal -> Either String LiteralUse
decodeLiteralUse value=do
 fields<-asObj "lexical literal use" value
 keys "lexical literal use" ["entry_label","index","path","bytes"] [] fields
 entry<-fieldInt fields "entry_label"
 index<-fieldInt fields "index"
 path<-planField "path" fields >>= decodePath
 bytes<-fieldStr fields "bytes"
 unless (validLabel entry && validLabel index && even (length bytes)
   && all (`elem` "0123456789abcdef") bytes) (Left "invalid lexical literal use")
 pure (LiteralUse entry (fromInteger index) path bytes)

encodeCapture :: LexicalCapture -> PJson
encodeCapture capture=object [("id",encodeLocal (captureIdentity capture)),("rep",PStr (case captureReps capture of [AstRep r]->r; _->"invalid"))]
decodeCaptures :: JVal -> Either String [LexicalCapture]
decodeCaptures value=do
 rows<-asArr "lexical captures" value >>= mapM one
 unless (validCaptures rows) (Left "lexical captures are duplicated or exceed physical banks")
 pure rows
 where one val=do fields<-asObj "lexical capture" val
                  keys "lexical capture" ["id","rep"] [] fields
                  ident<-planField "id" fields >>= decodeLocal
                  rep<-fieldStr fields "rep"
                  unless (rep `elem` ["int","lifted"]) (Left "unsupported lexical capture representation")
                  pure (LexicalCapture ident [AstRep rep])
encodeLocal :: AstIdent -> PJson
encodeLocal ident=object ([("entity",PStr "binding"),("name",PStr (identName ident)),("ns",PStr "v")]
 ++[("ord",PInt n) | Just n<-[identOrdinal ident]]++[("parent",PStr p) | Just p<-[identParent ident]])
decodeLocal :: JVal -> Either String AstIdent
decodeLocal value=do
 fields<-asObj "lexical local" value
 keys "lexical local" ["entity","name","ns","ord"] ["parent"] fields
 entity<-fieldStr fields "entity"
 name<-fieldStr fields "name"
 ns<-fieldStr fields "ns"
 ordinal<-fieldInt fields "ord"
 parent<-case lookup "parent" fields of Nothing->pure Nothing; Just val->Just <$> asStr "lexical local.parent" val
 let ident=AstIdent BindingEntity Nothing Nothing ns name parent (Just ordinal)
 unless (entity=="binding" && validLocal ident) (Left "invalid lexical local identity")
 pure ident
validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name parent (Just ordinal))=
 not (null name) && maybe True (not . null) parent && validLabel ordinal
validLocal _=False
validCaptures :: [LexicalCapture] -> Bool
validCaptures captures=all (validLocal . captureIdentity) captures
 && all ((`elem` [[AstRep "int"],[AstRep "lifted"]]) . captureReps) captures
 && nub (map captureIdentity captures)==map captureIdentity captures
 && let (w,r)=banks captures in w<=64 && r<=64
banks :: [LexicalCapture] -> (Int,Int)
banks captures=(length [() | c<-captures,captureReps c==[AstRep "int"]],length [() | c<-captures,captureReps c==[AstRep "lifted"]])
encodePath :: [Int] -> PJson
encodePath=PArr . map (PInt . toInteger)
decodePath :: JVal -> Either String [Int]
decodePath value=do
 values<-asArr "lexical path" value >>= mapM (asInt "lexical path[]")
 unless (all (`elem` [0,1]) values) (Left "lexical path is not a 0/1 traversal")
 pure (map fromInteger values)
validOwner :: LM.Identity -> Bool
validOwner owner=LM.identEntity owner=="binding" && LM.identNs owner=="v"
 && not (null (LM.identUnit owner)) && not (null (LM.identModule owner)) && not (null (LM.identName owner))
 && maybe True (validLabel . toInteger) (LM.identOrd owner)
validLabel :: Integer -> Bool
validLabel value=value>=0 && value<=2147483647
object :: [(String,PJson)] -> PJson
object=PObj . sortOn fst
keys :: String -> [String] -> [String] -> [(String,JVal)] -> Either String ()
keys ctx required optional fields=unless (nub names==names && all (`elem` names) required && all (`elem` (required++optional)) names)
 (Left (ctx++": missing, duplicate or unknown field")) where names=map fst fields
fieldStr :: [(String,JVal)] -> String -> Either String String
fieldStr fields name=planField name fields >>= asStr name
fieldInt :: [(String,JVal)] -> String -> Either String Integer
fieldInt fields name=planField name fields >>= asInt name
prefixOf :: Eq a => [a] -> [a] -> Bool
prefixOf [] _=True
prefixOf (a:as) (b:bs)=a==b && prefixOf as bs
prefixOf _ _=False
key :: AstIdent -> Maybe LM.Identity
key (AstIdent BindingEntity (Just u) (Just m) "v" name parent ordinal)
 | not (null u),not (null m),not (null name),maybe True validLabel ordinal=
 Just (LM.Identity "binding" u m name "v" (fmap fromInteger ordinal) parent)
key _=Nothing
