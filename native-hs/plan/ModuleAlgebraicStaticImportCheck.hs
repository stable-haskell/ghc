-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual Tree Typeable reference, plus synthetic stale-source/request controls.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleProduce
import ModuleRequest
import StaticImportSource

main :: IO ()
main=do
 raw<-readFile "tests/e2e/fixtures/upstream-cgrun007/Main.jstg.json"
 doc<-right "actual source" (parseJson raw >>= readAstDoc)
 produced<-right "actual full producer" (produceModule doc docHash sourceHash [])
 let req=pmRequest produced
 proofs<-right "actual exact source static permissions" (sourceStaticImports doc)
 proof<-case [p | p<-proofs,siLifetime p=="closure"] of [p]->pure p;_->fail "actual unique deferred Typeable value proof missing"
 let target=siTarget proof
 assert "actual unknown metadata remains deferred rather than CAF/static"
   (LM.identName target=="krep$*Arr*" && LM.identModule target=="GHC.Internal.Types" && siArgument proof==5
     && [LM.staticEntryKind row | row<-mrStatics req,LM.staticEntryId row==target]==["closure"])
 right "actual source-aware request" (validateSourceModuleRequest doc req)
 assert "source-free default validator cannot borrow source-only permission" (isLeft (validateModuleRequest req))
 let alterExternal f=doc{astExternals=[if matches target ident then f row else row | row@(AstExternal ident _ _ _ _ _)<-astExternals doc]}
     sourceRefuses label source=assert label (isLeft (validateSourceModuleRequest source req))
     externalMutation arity lf details reps dead (AstExternal ident _ _ _ _ _)=AstExternal ident arity lf details reps dead
 sourceRefuses "missing source external refuses" doc{astExternals=[row | row@(AstExternal ident _ _ _ _ _)<-astExternals doc,not (matches target ident)]}
 let actual=[row | row@(AstExternal ident _ _ _ _ _)<-astExternals doc,matches target ident]
 sourceRefuses "invalid duplicate external is not filtered away" doc{astExternals=astExternals doc++map (externalMutation 0 "absent" "other" (Just [AstRep "addr"]) Nothing) actual}
 sourceRefuses "nonlifted external refuses" (alterExternal (externalMutation 0 "absent" "other" (Just [AstRep "addr"]) Nothing))
 sourceRefuses "dead external refuses" (alterExternal (externalMutation 0 "absent" "other" (Just [AstRep "lifted"]) (Just True)))
 sourceRefuses "positive source arity cannot mint this nullary value permission" (alterExternal (externalMutation 1 "absent" "other" (Just [AstRep "lifted"]) Nothing))
 sourceRefuses "con-worker cannot fall back to an unknown binding alias" (alterExternal (externalMutation 0 "absent" "con-worker" (Just [AstRep "lifted"]) Nothing))
 sourceRefuses "old closure row cannot certify newly declared CAF lifecycle" (alterExternal (externalMutation 0 "thunk" "other" (Just [AstRep "lifted"]) Nothing))
 let requestRefuses label request=assert label (isLeft (validateSourceModuleRequest doc request))
 requestRefuses "missing deferred value row refuses" req{mrStatics=[row | row<-mrStatics req,LM.staticEntryId row/=target]}
 requestRefuses "stale lifetime row refuses" req{mrStatics=[if LM.staticEntryId row==target then row{LM.staticEntryKind="caf"} else row | row<-mrStatics req]}
 requestRefuses "duplicate row refuses" req{mrStatics=mrStatics req++[LM.StaticEntry target "closure"]}
 requestRefuses "request-only destination rep mismatch refuses" req{mrConstructors=[if LM.ctorId row==siConstructor proof then row{LM.ctorFieldReps=replaceAt (siArgument proof) "addr" (LM.ctorFieldReps row)} else row | row<-mrConstructors req]}
 requestRefuses "truncated definition cannot erase the occurrence proof" req{mrStaticDefs=[if LM.staticDefId row==siDefinition proof then row{LM.staticDefArgs=[]} else row | row<-mrStaticDefs req]}
 requestRefuses "legacy argument cannot replace the newly permitted occurrence" req{mrStaticDefs=[if LM.staticDefId row==siDefinition proof then row{LM.staticDefArgs=replaceAt (siArgument proof) (LM.ArgWord "0") (LM.staticDefArgs row)} else row | row<-mrStaticDefs req]}
 let sourceWrongField=doc{astConstructors=[case row of AstConstructor ident tc tag arity (FieldReps reps) | matchesCtor (siConstructor proof) ident->AstConstructor ident tc tag arity (FieldReps (replaceAt (siArgument proof) (AstRep "addr") reps));_->row | row<-astConstructors doc]}
 sourceRefuses "source destination must remain exactly lifted" sourceWrongField
 putStrLn "ModuleAlgebraicStaticImportCheck: actual deferred krep source permission and stale/source/default refusals passed; runtime target role UNRUN"
 where
 docHash="6fdc9b819d573cbbddadf614a1ea2a857d746c3db3a91163dd570412c6986c5e"
 sourceHash="99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6"
 right label=either (fail . ((label++": ")++)) pure
 assert label ok=unless ok (fail label)
 isLeft (Left _)=True
 isLeft _=False
replaceAt :: Int -> a -> [a] -> [a]
replaceAt index value xs=[if n==index then value else old | (n,old)<-zip [0..] xs]
matches,matchesCtor :: LM.Identity -> AstIdent -> Bool
matches=matchesEntity BindingEntity "v"
matchesCtor=matchesEntity ConstructorEntity "d"
matchesEntity :: Entity -> String -> LM.Identity -> AstIdent -> Bool
matchesEntity entity ns wanted (AstIdent actual (Just unit) (Just modul) namespace name parent ordinal)=
 actual==entity && namespace==ns && LM.identUnit wanted==unit && LM.identModule wanted==modul && LM.identName wanted==name
 && LM.identNs wanted==ns && LM.identParent wanted==parent && LM.identOrd wanted==fmap fromInteger ordinal
matchesEntity _ _ _ _=False
