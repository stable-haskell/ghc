-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Strict additive wire rows for source-derived local function Infos.
module ModuleLocalFunctionInfo
 ( LocalFunctionInfo (..), encodeLocalFunctionInfo, decodeLocalFunctionInfo
 , validateLocalFunctionInfoRows, deriveLocalFunctionInfos, deriveLexicalInfosWithMembers
 , lexicalRouteIsStandalone, localFunctionMethodInfo
 ) where

import Control.Monad (unless)
import Data.List (sortOn)
import qualified Data.Set as Set
import FinishedMethod (InfoKind (Function), MethodInfo (..))
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (JVal (..))
import ModuleLexicalInfo (LexicalInfo, lexicalInfoLabel, encodeLocal, decodeLocal
 , deriveLexicalInfos, deriveMemberLexicalInfos, validateLexicalInfoRowsWithLocals)
import ModuleLexicalThunkPlan hiding (ordNubOn, allUniqueOn, censusBanks)
import PlanModel (PJson (..), asArr, asInt, asObj, asStr, planField)

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. 'AstIdent' carries no 'Ord' instance, so identity and path
-- uniqueness probes ride keyed 'Set.size' checks and keyed
-- order-preserving dedup (@O(N log N)@, same verdicts as the old
-- @nub@\/quadratic scans).

-- | Total 'AstIdent' key: every compared field, so key equality
-- coincides with 'AstIdent' equality
-- (See Note [B3 Plan Fp Mod Perf]).
type AstIdentKey = (Int, Maybe String, Maybe String, String, String, Maybe String, Maybe Integer)

-- | 'AstIdent' carries no 'Ord' instance; probe and dedup on its
-- exact identity key (See Note [B3 Plan Fp Mod Perf]).
astIdentKey :: AstIdent -> AstIdentKey
astIdentKey i =
  ( entityCode (identEntity i), identUnit i, identModule i
  , identNamespace i, identName i, identParent i, identOrdinal i
  )
  where
    entityCode BindingEntity = 0
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

-- | Keyed order-preserving dedup, exact 'nub' output for a key that
-- is injective on the element equality
-- (See Note [B3 Plan Fp Mod Perf]).
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) =
      let k = keyOf x
      in if k `Set.member` seen
        then go seen xs
        else x : go (Set.insert k seen) xs

-- | Order-preserving dedup over source identities: @O(N log N)@,
-- exact 'nub' output (See Note [B3 Plan Fp Mod Perf]).
ordNubIdent :: [AstIdent] -> [AstIdent]
ordNubIdent = ordNubOn astIdentKey

-- | Total key for one lexical path step
-- (See Note [B3 Plan Fp Mod Perf]).
pathStepKey :: LocalFunctionPathStep -> (Int, Maybe AstIdentKey, Int)
pathStepKey (LocalFunctionClosureBody ident_) = (0, Just (astIdentKey ident_), 0)
pathStepKey LocalFunctionLetBody = (1, Nothing, 0)
pathStepKey LocalFunctionCaseScrutinee = (2, Nothing, 0)
pathStepKey (LocalFunctionCaseAlternative index) = (3, Nothing, index)
pathStepKey LocalFunctionTickBody = (4, Nothing, 0)

data LocalFunctionInfo = LocalFunctionInfo
 { lfiOwner :: LM.Identity
 , lfiIdentity :: AstIdent
 , lfiPath :: [LocalFunctionPathStep]
 , lfiLabel :: Integer
 , lfiInfoIndex :: Int
 , lfiFormalArity :: Int
 , lfiFormalReps :: [String]
 , lfiResultReps :: [String]
 , lfiSourceCaptures :: [AstIdent]
 , lfiCaptureMap :: [LocalFunctionCapture]
 , lfiPhysicalCaptures :: [LexicalCapture]
 , lfiIncomingW :: Int
 , lfiIncomingR :: Int
 } deriving (Eq,Show)

encodeLocalFunctionInfo :: (LM.Identity -> PJson) -> LocalFunctionInfo -> PJson
encodeLocalFunctionInfo encodeIdentity row=PObj (sortOn fst
 [ ("capture_map",PArr [PObj [("physical",PArr (map encodeLocal (physicalCaptureIdentities mapping))),
                              ("source",encodeLocal (sourceCaptureIdentity mapping))]
                       | mapping<-lfiCaptureMap row])
 , ("formal_arity",PInt (toInteger (lfiFormalArity row)))
 , ("formal_reps",PArr (map PStr (lfiFormalReps row)))
 , ("id",encodeLocal (lfiIdentity row))
 , ("incoming_r",PInt (toInteger (lfiIncomingR row)))
 , ("incoming_w",PInt (toInteger (lfiIncomingW row)))
 , ("info_index",PInt (toInteger (lfiInfoIndex row)))
 , ("label",PInt (lfiLabel row))
 , ("owner",encodeIdentity (lfiOwner row))
 , ("path",PArr (map encodeStep (lfiPath row)))
 , ("physical_captures",PArr [PObj [("id",encodeLocal (captureIdentity pcap)),
                                     ("rep",PStr (repName pcap))]
                                | pcap<-lfiPhysicalCaptures row])
 , ("result_reps",PArr (map PStr (lfiResultReps row)))
 , ("source_captures",PArr (map encodeLocal (lfiSourceCaptures row)))
 ])
 where
  encodeStep step=case step of
   LocalFunctionClosureBody ident->PObj [("id",encodeLocal ident),("kind",PStr "closure_body")]
   LocalFunctionLetBody->PObj [("kind",PStr "let_body")]
   LocalFunctionCaseScrutinee->PObj [("kind",PStr "case_scrutinee")]
   LocalFunctionCaseAlternative index->PObj [("index",PInt (toInteger index)),("kind",PStr "case_alternative")]
   LocalFunctionTickBody->PObj [("kind",PStr "tick_body")]
  repName cap=case captureReps cap of [AstRep rep]->rep; _->"invalid"

decodeLocalFunctionInfo :: (String -> JVal -> Either String LM.Identity) -> String -> JVal
 -> Either String LocalFunctionInfo
decodeLocalFunctionInfo decodeIdentity ctx value=do
 fields<-asObj ctx value
 keys ctx ["capture_map","formal_arity","formal_reps","id","incoming_r","incoming_w",
           "info_index","label","owner","path","physical_captures","result_reps","source_captures"] [] fields
 owner<-planField "owner" fields >>= decodeIdentity (ctx++".owner")
 ident<-planField "id" fields >>= decodeLocal
 path<-planField "path" fields >>= asArr (ctx++".path") >>= mapM decodeStep
 label<-integerField "label" fields
 infoIndex<-wordField "info_index" fields
 arity<-wordField "formal_arity" fields
 formalReps<-stringArray "formal_reps" fields
 resultReps<-stringArray "result_reps" fields
 source<-planField "source_captures" fields >>= asArr (ctx++".source_captures") >>= mapM decodeLocal
 captureMap<-planField "capture_map" fields >>= asArr (ctx++".capture_map") >>= mapM decodeMapping
 physical<-planField "physical_captures" fields >>= asArr (ctx++".physical_captures") >>= mapM decodeCapture
 incomingW<-wordField "incoming_w" fields
 incomingR<-wordField "incoming_r" fields
 let row=LocalFunctionInfo owner ident path label (fromInteger infoIndex) (fromInteger arity)
       formalReps resultReps source captureMap physical (fromInteger incomingW) (fromInteger incomingR)
 validateOne ctx row
 pure row
 where
  decodeStep raw=do
   fields<-asObj (ctx++".path[]") raw
   kind<-fieldString "kind" fields
   case kind of
    "closure_body"->do
     keys (ctx++".path[]") ["id","kind"] [] fields
     LocalFunctionClosureBody <$> (planField "id" fields >>= decodeLocal)
    "let_body"->keys (ctx++".path[]") ["kind"] [] fields >> pure LocalFunctionLetBody
    "case_scrutinee"->keys (ctx++".path[]") ["kind"] [] fields >> pure LocalFunctionCaseScrutinee
    "case_alternative"->do
     keys (ctx++".path[]") ["index","kind"] [] fields
     index<-wordField "index" fields
     pure (LocalFunctionCaseAlternative (fromInteger index))
    "tick_body"->keys (ctx++".path[]") ["kind"] [] fields >> pure LocalFunctionTickBody
    _->Left (ctx++".path[]: unknown local-function path step")
  decodeMapping raw=do
   fields<-asObj (ctx++".capture_map[]") raw
   keys (ctx++".capture_map[]") ["physical","source"] [] fields
   source<-planField "source" fields >>= decodeLocal
   physical<-planField "physical" fields >>= asArr (ctx++".capture_map[].physical") >>= mapM decodeLocal
   pure (LocalFunctionCapture source physical)
  decodeCapture raw=do
   fields<-asObj (ctx++".physical_captures[]") raw
   keys (ctx++".physical_captures[]") ["id","rep"] [] fields
   ident<-planField "id" fields >>= decodeLocal
   rep<-fieldString "rep" fields
   unless (rep `elem` ["int","lifted"]) (Left (ctx++": unsupported local-function capture representation"))
   pure (LexicalCapture ident [AstRep rep])
  stringArray name fields=planField name fields >>= asArr (ctx++"."++name)
    >>= mapM (asStr (ctx++"."++name++"[]"))
  fieldString name fields=planField name fields >>= asStr (ctx++"."++name)
  wordField name fields=planField name fields >>= asInt (ctx++"."++name) >>= boundedWord (ctx++"."++name)
  integerField name fields=planField name fields >>= asInt (ctx++"."++name)
  boundedWord where_ n=do
   unless (n>=0 && n<=2147483647) (Left (where_++": outside nonnegative INT bounds"))
   pure n

validateLocalFunctionInfoRows :: LM.Identity -> Integer -> [LocalFunctionInfo] -> Either String ()
validateLocalFunctionInfoRows owner firstLabel rows=do
 unless (not (null rows) && length rows<=256 && all ((==owner).lfiOwner) rows
   && map lfiLabel rows==[firstLabel..firstLabel+toInteger (length rows)-1]
   && map (toInteger.lfiInfoIndex) rows==map lfiLabel rows
   && Set.size (Set.fromList (map (astIdentKey . lfiIdentity) rows))==length rows
   && Set.size (Set.fromList (map (map pathStepKey . lfiPath) rows))==length rows)
   (Left "local-function Info rows are not unique dense source-order placements")
 mapM_ (validateOne "local-function Info") rows

validateOne :: String -> LocalFunctionInfo -> Either String ()
validateOne ctx row=do
 let physical=lfiPhysicalCaptures row
     formal=lfiFormalReps row
     reps=[rep | pcap<-physical,AstRep rep<-captureReps pcap]
     expectedW=length (filter (=="int") (formal++reps))
     expectedR=length (filter (=="lifted") (formal++reps))
     physicalSet=Set.fromList (map (astIdentKey . captureIdentity) physical)
 unless (validOwner (lfiOwner row) && localIdentity (lfiIdentity row) && lfiLabel row>=0 && lfiLabel row<=2147483647
   && lfiInfoIndex row>=0 && toInteger (lfiInfoIndex row)==lfiLabel row
   && lfiFormalArity row==length formal && lfiFormalArity row<=64
   && not (null formal) && all (=="lifted") formal
   && lfiResultReps row==["lifted"] && not (null (lfiPath row)) && all validStep (lfiPath row)
   && Set.size (Set.fromList (map astIdentKey (lfiSourceCaptures row)))==length (lfiSourceCaptures row)
   && all validLocal (lfiSourceCaptures row)
   && map sourceCaptureIdentity (lfiCaptureMap row)==lfiSourceCaptures row
   && all (validLocal . sourceCaptureIdentity) (lfiCaptureMap row)
   && Set.size (Set.fromList (map (astIdentKey . captureIdentity) physical))==length physical
   && all (validLocal . captureIdentity) physical
   && all (validPhysical . captureReps) physical
   && expectedW<=64 && expectedR<=64
   && lfiIncomingW row==expectedW && lfiIncomingR row==expectedR)
   (Left (ctx++": invalid source arity, capture layout, path or bank counts"))
 unless (all (\mapping->all (`Set.member` physicalSet) (map astIdentKey (physicalCaptureIdentities mapping))) (lfiCaptureMap row)
   && ordNubIdent (concatMap physicalCaptureIdentities (lfiCaptureMap row))==map captureIdentity physical)
   (Left (ctx++": source-to-physical capture map disagrees with physical environment"))
 where
  localIdentity (AstIdent BindingEntity Nothing Nothing "v" name parent (Just ordinal))=
    not (null name) && maybe True (not.null) parent && ordinal>=0 && ordinal<=2147483647
  localIdentity _=False
  validOwner owner=LM.identEntity owner=="binding" && LM.identNs owner=="v"
    && not (null (LM.identUnit owner)) && not (null (LM.identModule owner))
    && not (null (LM.identName owner))
  validLocal=localIdentity
  validPhysical reps= reps==[AstRep "int"] || reps==[AstRep "lifted"]
  validStep (LocalFunctionClosureBody ident)=validLocal ident
  validStep (LocalFunctionCaseAlternative index)=index>=0 && index<=2147483647
  validStep _=True
localFunctionMethodInfo :: LocalFunctionInfo -> MethodInfo
localFunctionMethodInfo row=MethodInfo (lfiInfoIndex row) Function ("b"++show (lfiLabel row))
  (lfiFormalArity row) (lfiIncomingW row) (lfiIncomingR row) 0 0 False

keys :: String -> [String] -> [String] -> [(String,JVal)] -> Either String ()
keys ctx required optional fields=unless (Set.size (Set.fromList names)==length names && all (`elem` names) required
  && all (`Set.member` allowedSet) names) (Left (ctx++": missing, duplicate or unknown field"))
 where
  names=map fst fields
  allowedSet=Set.fromList (required++optional)

-- | Source derive statically-known local-function Info rows dense after
-- the unanchored entry-body lexical range. The owner remains the public
-- top-level binding; these identities are only code targets.
deriveLocalFunctionInfos :: AstDoc -> LM.Identity -> Integer -> [LexicalInfo]
 -> Either String [LocalFunctionInfo]
deriveLocalFunctionInfos doc owner publicLabel lexicalRows=do
 body<-case
  [body | AstBindGroup _ bindings<-astItems doc
        ,AstBind binder AstClosure{closureBody=body}<-bindings
        ,sameOwner (binderIdent binder) owner] of
   [ownerBody]->Right ownerBody
   _->Left "local-function Info owner body is missing or ambiguous"
 (groups,_)<-deriveLocalClosureEnvironments body
 let members=[(localFunctionGroupPath group,fn) | group<-groups,fn<-localFunctionGroupMembers group]
       -- Closed first-class values follow the recursive members in source
       -- order. They carry no captures, so their rows are pure formals with
       -- an empty physical environment; validation below pins the shape.
       ++ docClosedValueFunctions body
     first=case reverse lexicalRows of row:_->lexicalInfoLabel row+1; []->publicLabel+1
 rows<-mapM (one first) (zip ([0..] :: [Int]) members)
 unless (null rows) (validateLocalFunctionInfoRows owner first rows)
 pure rows
 where
  one first (offset,(path,fn))=do
   let args=localFunctionArgs fn
       formals=concatMap (map repSpelling . binderReps) args
       physical=localFunctionPhysicalCaptureReps fn
       physicalReps=concatMap (map repSpelling . captureReps) physical
       label=first+toInteger offset
       incomingW=length (filter (=="int") (formals++physicalReps))
       incomingR=length (filter (=="lifted") (formals++physicalReps))
       row=LocalFunctionInfo owner (localFunctionIdentity fn) path label (fromInteger label)
         (length args) formals ["lifted"] (localFunctionSourceCaptures fn)
         (localFunctionCaptureMap fn) physical incomingW incomingR
   unless (label<=2147483647) (Left "local-function Info label exceeds signed INT bounds")
   pure row
  sameOwner ident key=identEntity ident==BindingEntity && identNamespace ident==LM.identNs key
   && identUnit ident==Just (LM.identUnit key) && identModule ident==Just (LM.identModule key)
   && identName ident==LM.identName key && fmap fromInteger (identOrdinal ident)==LM.identOrd key
   && identParent ident==LM.identParent key

-- | A lexical owner routes through the lexical family while no static
-- local-function group is present, or while every static group derives
-- anchored member rows for the emission slice. Group owners whose
-- members refuse derivation keep the scalar refusal; presence alone no
-- longer decides once a group is fully covered.
lexicalRouteIsStandalone :: AstDoc -> LM.Identity -> Bool
lexicalRouteIsStandalone doc owner =
 case deriveLexicalInfosWithMembers doc owner 0 of
  Right (_, locals)->not (ownerHasStaticGroups doc owner) || not (null locals)
  Left _->False

-- | Entry-body lexical rows plus local-function rows plus anchored
-- member-body rows, in the module-global label order the collection
-- join and method emission consume: entry, entry rows, locals, member
-- rows. Locals sit dense immediately after the unanchored entry-body
-- range; member rows follow all locals. Member anchors cover every
-- planned local function in exact source order and labels, including
-- event-free members that emit no rows. Callers that only need the
-- entry-body range keep using 'deriveLexicalInfos' directly.
deriveLexicalInfosWithMembers :: AstDoc -> LM.Identity -> Integer
 -> Either String ([LexicalInfo], [LocalFunctionInfo])
deriveLexicalInfosWithMembers doc owner base = do
  entryRows <- deriveLexicalInfos doc owner base
  let afterEntry = base + toInteger (length entryRows)
  locals <- deriveLocalFunctionInfos doc owner base entryRows
  let anchors = [(lfiIdentity row, lfiLabel row) | row <- locals]
      afterLocals = afterEntry + toInteger (length locals)
  memberRows <- deriveMemberLexicalInfos doc owner (afterLocals+1) anchors
  let full = entryRows ++ memberRows
  unless (null full)
    (validateLexicalInfoRowsWithLocals owner base (map snd anchors) anchors full)
  pure (full, locals)
