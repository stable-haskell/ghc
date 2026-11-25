-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual full captured source is produced before any codec/source mutants.
module Main (main) where
import Control.Monad (unless)
import Data.List (sort,isPrefixOf)
import Jstg.Ast
import Jstg.Json
import FinishedMethod
import ModuleLexicalInfo
import ModuleLexicalThunkPlan (LexicalCapture (..))
import ModuleProduce
import ModuleRequest
import ModuleCollection (collectEntryMethods)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

main :: IO ()
main=do
 args<-getArgs
 output<-case args of []->pure Nothing;[directory]->pure (Just directory);_->fail "usage: lexical-info-check [output-directory]"
 raw<-readFile "tests/e2e/fixtures/upstream-T7689/T7689.jstg.json"
 value<-right "actual JSON" (parseJson raw)
 doc<-right "actual AST" (readAstDoc value)
 produced<-right "actual complete producer" (produceModule doc docHash sourceHash [])
 let req=pmRequest produced
 decoded<-right "closed lexical request wire" (parseModuleRequest (encodeModuleRequest req))
 assert "actual request roundtrip" (decoded==req)
 encoded<-right "request JSON" (parseJson (encodeModuleRequest req))
 assert "canonical new row keys" (canonicalKeys encoded)
 right "actual complete source validator" (validateSourceModuleRequest doc req)
 alt@RefLexicalBodyAlt{}<-case [a | a@RefLexicalBodyAlt{}<-mrBodyAlts req] of [a]->pure a;_->fail "one actual lexical owner"
 let rows=bodyAltLexicalInfos alt
 assert "complete 136 private/4 resume table" (length [() | LexicalThunkInfo{}<-rows]==136 && length [() | LexicalResumeInfo{}<-rows]==4)
 assert "source-preorder dense labels" (map lexicalInfoLabel rows==[1..140])
 assert "all four boxed cases remain owned by the public entry" ([entry | LexicalResumeInfo _ _ entry _ _ _<-rows]==[0,0,0,0])
 assert "all literal occurrences mapped to four interned module slots" (length (bodyAltLiteralUses alt)==4 && map luIndex (bodyAltLiteralUses alt)==[0,1,2,3])
 placed<-right "actual source projection" (collectEntryMethods doc req)
 assert "all public and lexical info claims projected" ([(label,length infos) | (_,label,_,infos)<-placed]==[(0,141),(141,1)])
 let complex=[lexicalMethodInfo row | row@(LexicalThunkInfo _ _ _ _ captures _)<-rows,length captures==8]
 assert "execution geometry is not source argument arity" (not (null complex) && all (\i->miKind i==Thunk && miFormalArity i==8 && miIncomingW i==4 && miIncomingR i==4 && miSavedW i==4 && miSavedR i==4 && miCaptureFullWidth i) complex)
 let rebound a=req{mrBodyAlts=[if rbaIdent b==rbaIdent alt then a else b | b<-mrBodyAlts req]}
     sourceRefuses label a=assert label (isLeft (validateSourceModuleRequest doc (rebound a)))
 sourceRefuses "capture representation is source-rederived" alt{rbaLexicalInfos=map changeCapture rows}
 sourceRefuses "literal payload is source-rederived" alt{rbaLiteralUses=[u{luBytes="00"} | u<-bodyAltLiteralUses alt]}
 sourceRefuses "literal slot is source-rederived" alt{rbaLiteralUses=[u{luIndex=luIndex u+1} | u<-bodyAltLiteralUses alt]}
 sourceRefuses "missing complete lexical set refuses" alt{rbaLexicalInfos=drop 1 rows}
 sourceRefuses "lexical table cannot be erased into an old alternative" (RefBodyAlt (rbaIdent alt) (rbaLabel alt) Thunk 0 (rbaInfoIndex alt) (rbaRefs alt) [] [] ["lifted"])
 mapM_ (\(label,from,to)->assert label (isLeft (parseModuleRequest (replace from to (encodeModuleRequest req)))))
   [("unknown role refuses","\"role\":\"thunk\"","\"role\":\"function\"")
   ,("source arity remains zero","\"source_arity\":0","\"source_arity\":1")
   ,("label/index mismatch refuses","\"info_index\":1,","\"info_index\":2,")
   ,("unknown saved rep refuses","\"rep\":\"int\"","\"rep\":\"addr\"")]
 assert "empty new alternative cannot erase its wire discriminant" (isLeft (parseModuleRequest (encodeModuleRequest (rebound alt{rbaLexicalInfos=[]}))))
 let reversed=alt{rbaLexicalInfos=reverse rows}
 assert "preorder cannot be reordered" (isLeft (parseModuleRequest (encodeModuleRequest (rebound reversed))))
 case output of
   Nothing->pure ()
   Just directory->do createDirectoryIfMissing True directory
                      writeFile (directory </> "request.json") (encodeModuleRequest req)
 putStrLn "ModuleLexicalInfoCheck: actual complete T7689 producer/codec/projection and source refusal checks passed; method emission PENDING"
 where
 docHash="947936e97c4be60c90c4cde5bd53b2730753ba39052667ddd962e58f3567bf42"
 sourceHash="cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e"
 right label=either (fail . ((label++": ")++)) pure
 assert label ok=unless ok (fail label)
 isLeft (Left _)=True
 isLeft _=False
 changeCapture (LexicalThunkInfo owner label local path (capture:rest) anchor) | captureReps capture==[AstRep "int"]=
   LexicalThunkInfo owner label local path (capture{captureReps=[AstRep "lifted"]}:rest) anchor
 changeCapture row=row
 canonicalKeys (JObj fields)=map fst fields==sort (map fst fields) && all (canonicalKeys.snd) fields
 canonicalKeys (JArr values)=all canonicalKeys values
 canonicalKeys _=True
 replace from to input | from `isPrefixOf` input=to++drop (length from) input
 replace from to (c:rest)=c:replace from to rest
 replace _ _ []=[]
