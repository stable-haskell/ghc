-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where
import Control.Monad (unless)
import Data.List (sort,isInfixOf)
import Jstg.Ast
import Jstg.Json
import ModuleProduce
import ModuleRequest
import ModuleEnvelope
import ModuleCollection (collectionGeometry)
import ModuleScaffold (assembleCollection,joinCafRegistrationsWithPrivate)
import FinishedMethod
import ModulePrivateInfo

main :: IO ()
main=do
 raw<-readFile "tests/e2e/fixtures/upstream-cgrun005/Main.jstg.json"
 value<-either fail pure (parseJson raw)
 doc<-either fail pure (readAstDoc value)
 produced<-either fail pure (produceModule doc "01dc31e549c4740fd4206167ad89f9e165ea6e0feba4cdc19652180337d7145e" "19c9379d2a97451a1d04023a41365341444bfb9f362ab2361bdd310be271d401" [])
 let req=pmRequest produced
 decoded<-either fail pure (parseModuleRequest (encodeModuleRequest req))
 requestJson<-either fail pure (parseJson (encodeModuleRequest req))
 unless (canonicalKeys requestJson) (fail "request keys are not canonical")
 unless (decoded==req) (fail "private Info request wire roundtrip")
 either fail pure (validateSourceModuleRequest doc req)
 alt<-case [a | a@RefLetBodyAlt{}<-mrBodyAlts req] of [a]->pure a; _->fail "one closed let source alternative"
 unless (map piLabel (bodyAltPrivateInfos alt)==[1,2,3]) (fail "source private placement")
 let rows=bodyAltPrivateInfos alt
     altered a=req{mrBodyAlts=[if rbaIdent b==rbaIdent alt then a else b | b<-mrBodyAlts req]}
     refuse label request=unless (isLeft (validateSourceModuleRequest doc request)) (fail label)
 mapM_ (\(label,rs)->refuse label (altered (withRows alt rs)))
   [("missing private entry",drop 1 rows),("duplicate private entry",rows++take 1 rows)
   ,("foreign lexical path",[row{piPath=[0]} | row<-rows])
   ,("stale local key",[row{piLocal=(piLocal row){identOrdinal=Just 99}} | row<-rows])
   ,("wrong Info index",[row{piInfoIndex=99} | row<-rows])
   ,("empty private declaration",[])]
 refuse "private alternative cannot erase its constructor" (altered (RefBodyAlt (rbaIdent alt) (rbaLabel alt) (rbaKind alt) (rbaArity alt) (rbaInfoIndex alt) (rbaRefs alt) (rbaCaptures alt) (rbaArgSpells alt) (rbaResultReps alt)))
 writeFile "/private/tmp/sol-cgrun005-request.json" (encodeModuleRequest req)
 env<-either (fail.show) pure (produceEnvelopeNative (mrDocHash req) (mrSrcHash req) value doc)
 envelopeJson<-either fail pure (parseJson (encodeEnvelope env))
 unless (canonicalKeys envelopeJson) (fail "envelope private keys are not canonical")
 unless (envPrivateInfos env==rows && map fmName (envMethods env)==map (("b"++).show) [0::Int ..5]) (fail "actual complete source method/private Info set")
 registrations<-either fail pure (joinCafRegistrationsWithPrivate rows (envStatics env) (envMethods env))
 unless ([i | (_,_,i)<-registrations]==[0,4,5]) (fail "only public CAF entries register")
 geo<-either fail pure (collectionGeometry req)
 let methods=envMethods env
     refuseMethods label ms=unless (isLeft (assembleCollection doc geo req ms)) (fail label)
 refuseMethods "missing private method" [m | m<-methods,fmName m/="b2"]
 refuseMethods "duplicate private method" (methods++[m | m<-methods,fmName m=="b2"])
 refuseMethods "wrong private Info role" [if fmName m=="b2" then m{fmInfos=[i{miKind=ReturnPoint} | i<-fmInfos m]} else m | m<-methods]
 refuseMethods "stale private constructor bits" [m{fmCode=[case op of FLdcLong 32767->FLdcLong 32766; _->op | op<-fmCode m]} | m<-methods]
 directCarrierChecks req rows methods
 writeFile "/private/tmp/sol-cgrun005-envelope.json" (encodeEnvelope env)
 putStrLn "ModuleClosedLetRouteCheck: actual producer/envelope/source replay and private-entry refusals passed; JVM program UNRUN"

isLeft :: Either a b -> Bool
isLeft (Left _)=True
isLeft _=False

withRows :: RefBodyAlt -> [PrivateInfo] -> RefBodyAlt
withRows alt@RefLetBodyAlt{} rows=alt{rbaPrivateInfos=rows}
withRows alt _=alt

canonicalKeys :: JVal -> Bool
canonicalKeys (JObj fields)=map fst fields==sort (map fst fields) && all (canonicalKeys.snd) fields
canonicalKeys (JArr values)=all canonicalKeys values
canonicalKeys _=True

-- These checks call the mechanical carrier directly: source-method equality
-- must not be the reason a malformed private allocation is refused.
directCarrierChecks :: ModuleRequest -> [PrivateInfo] -> [FinishedMethod] -> IO ()
directCarrierChecks req rows methods=do
 owner<-case [m | m<-methods,fmName m=="b0"] of [m]->pure m; _->fail "actual owner method missing"
 let declarations=[(piOwner row,piLabel row) | row<-rows]
     provided=map mbId (mrBindings req)
     labels=[(fmBinding m,toInteger (miIndex i)) | m<-methods,i<-fmInfos m]
     carrier scope m=validateFinishedMethodWithPrivateInfos declarations provided labels scope m
     replace m=[if fmName old==fmName m then m else old | old<-methods]
     refusesBecause label reason result=case result of
       Left why | reason `isInfixOf` why -> pure ()
       _ -> fail (label++": expected carrier refusal containing "++reason++", got "++show result)
 either fail pure (carrier methods owner)
 refusesBecause "default context refuses ordinary private allocation" "declared private constructor"
   (validateFinishedMethod provided labels methods owner)
 let extraInfo=[if fmName m=="b1" then m{fmInfos=fmInfos m++[i{miIndex=999,miName="b999"} | i<-fmInfos m]} else m | m<-methods]
 refusesBecause "private target cannot carry an extra Info" "private Info is not one declared closed THUNK0"
   (carrier extraInfo owner)
 let code=fmCode owner
     window=take 14 (dropWhile (/=FNew "ghcjvm.rts.Thunk") code)
 unless (length window==14 && lastIsPushInfo window) (fail "actual complete ordinary thunk allocation window missing")
 let (prefix,suffix)=splitAt (length code-11) code
     extra=owner{fmCode=prefix++window++suffix}
 refusesBecause "third allocation cannot exceed four reserved refs" "straight-line two-REF-frame"
   (carrier (replace extra) extra)
 ready<-case drop 9 code of FLabel label:_->pure label; _->fail "actual reservation success label missing"
 let loop=owner{fmCode=take 10 code++[FGoto ready]++drop 10 code}
 refusesBecause "post-reservation backedge cannot reuse the reservation" "straight-line two-REF-frame"
   (carrier (replace loop) loop)
 putStrLn "ModuleClosedLetRouteCheck: direct carrier positive/default-context/extra-Info/extra-frame/backedge controls passed"
 where
 lastIsPushInfo values=case reverse values of
   FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V":_->True
   _->False
