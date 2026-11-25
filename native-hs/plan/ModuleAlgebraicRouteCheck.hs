-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual source producer/codec milestone; method/envelope checks follow the
-- completed emitter integration. This is not an executable qualification.
module Main (main) where
import Control.Monad (unless)
import Data.List (sort)
import Jstg.Ast
import Jstg.Json
import ModuleProduce
import ModuleRequest
import ModuleCollection (collectEntryMethods)
import ModuleAlgebraicInfo
import ModuleAlgebraicCaseMethods
import FinishedMethod
import ModuleEnvelope
import ModuleScaffold (assembleCollection,CollectionAssembly (..))
import ModuleCollection (collectionGeometry)
import PlanModel (PJson (PArr),renderJson)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

main :: IO ()
main=do
 args<-getArgs
 output<-case args of []->pure Nothing;[directory]->pure (Just directory);_->fail "usage: algebraic-route-check [output-directory]"
 raw<-readFile "tests/e2e/fixtures/upstream-cgrun007/Main.jstg.json"
 value<-right "actual captured JSON" (parseJson raw)
 doc<-right "actual captured AST" (readAstDoc value)
 produced<-right "actual complete source producer" (produceModule doc docHash sourceHash [])
 let req=pmRequest produced
 alt@RefAlgebraicBodyAlt{}<-case [a | a@RefAlgebraicBodyAlt{}<-mrBodyAlts req] of [a]->pure a;_->fail "one algebraic Function alternative expected"
 right "actual complete source request validator" (validateSourceModuleRequest doc req)
 decoded<-right "actual request closed codec" (parseModuleRequest (encodeModuleRequest req))
 assert "actual request roundtrip" (decoded==req)
 requestValue<-right "actual encoded request" (parseJson (encodeModuleRequest req))
 assert "request and new row keys are canonical" (canonical requestValue)
 placed<-right "all full-export source placements" (collectEntryMethods doc req)
 assert "constructor workers/Function/private code/CAF/wrapper all project" ([(label,length infos) | (_,label,_,infos)<-placed]==[(0,1),(1,1),(2,5),(7,1),(8,1),(9,1)])
 let rows=bodyAltAlgebraicInfos alt
 assert "actual source preorder gives one return point plus three private thunks" (rbaLabel alt==2 && map algebraicInfoLabel rows==[3,4,5,6])
 assert "old profile fields remain empty" (null (bodyAltLexicalInfos alt) && null (bodyAltPrivateInfos alt) && null (bodyAltResumes alt) && null (bodyAltLiteralUses alt))
 methods<-right "actual five algebraic source methods" (lowerAlgebraicCaseMethods doc req alt)
 assert "five singleton source Infos preserve public/private placement"
   (map fmName methods==map (("b"++).show) [2::Int ..6] && concatMap fmInfos methods==algebraicEntryInfo 2:map algebraicMethodInfo rows)
 env<-right "actual complete native envelope" (either (Left . show) Right (produceEnvelopeNative docHash sourceHash value doc))
 assert "complete native method sequence includes every full-export binding"
   (map fmName (envMethods env)==map (("b"++).show) [0::Int ..9] && envAlgebraicInfos env==rows)
 geometry<-right "actual complete geometry" (collectionGeometry req)
 assembled<-right "actual complete source replay" (assembleCollection doc geometry req (envMethods env))
 assert "only three public CAF registrations remain" ([index | (_,_,index)<-cAsmCafRegistrations assembled]==[7,8,9])
 case output of
   Nothing->pure ()
   Just directory->do
     createDirectoryIfMissing True directory
     writeFile (directory </> "envelope.json") (encodeEnvelope env)
     writeFile (directory </> "methods.json") (renderJson (PArr (map encodeFinishedMethodValue methods)))
     writeFile (directory </> "request.json") (encodeModuleRequest req)
     writeFile (directory </> "algebraic-infos.json") (renderJson (PArr (map (encodeAlgebraicInfo encodeIdentity) rows)))
 putStrLn "ModuleAlgebraicRouteCheck: actual complete cgrun007 producer/codec/source methods/native envelope and assembly passed; JVM/program UNRUN"
 where
 docHash="6fdc9b819d573cbbddadf614a1ea2a857d746c3db3a91163dd570412c6986c5e"
 sourceHash="99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6"
 right label=either (fail . ((label++": ")++)) pure
 assert label ok=unless ok (fail label)
 canonical (JObj fields)=map fst fields==sort (map fst fields) && all (canonical.snd) fields
 canonical (JArr values)=all canonical values
 canonical _=True
