-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- The complete unmodified pinned T7689 source is the positive. Mutations below
-- are negative source/request/finished-method joins, not new captured programs.
module Main (main) where
import Control.Monad (unless)
import Data.List (nub,sort)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json
import FinishedMethod
import ModuleBodyLiteralPool
import ModuleCollection (collectionGeometry)
import ModuleEnvelope
import ModuleLexicalInfo
import ModuleLexicalCarrierContext (validateRequestFinishedMethods)
import ModuleProduce
import ModuleRequest
import ModuleScaffold (assembleCollection,CollectionAssembly (..))
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.FilePath ((</>))

main :: IO ()
main=do
 args<-getArgs
 output<-case args of []->pure Nothing;[directory]->pure (Just directory);_->fail "usage: lexical-thunk-route-check [output-directory]"
 raw<-readFile "tests/e2e/fixtures/upstream-T7689/T7689.jstg.json"
 value<-right "actual captured JSON" (parseJson raw)
 doc<-right "actual captured AST" (readAstDoc value)
 produced<-right "actual full producer" (produceModule doc docHash sourceHash [])
 let req=pmRequest produced
 alt@RefLexicalBodyAlt{}<-case [a | a@RefLexicalBodyAlt{}<-mrBodyAlts req] of [a]->pure a;_->fail "actual lexical alternative missing"
 env<-right "actual full native envelope" (either (Left . show) Right (produceEnvelopeNative docHash sourceHash value doc))
 envelopeJson<-right "actual encoded envelope" (parseJson (encodeEnvelope env))
 assert "complete envelope has canonical JSON keys" (canonicalKeys envelopeJson)
 let methods=envMethods env
     rows=bodyAltLexicalInfos alt
     owner=rbaIdent alt
     uses=bodyAltLiteralUses alt
 assert "complete 142 source methods in global order" (map fmName methods==map (("b"++).show) [0::Int ..141])
 assert "private labels and full identities exactly source-bound" (envLexicalInfos env==rows && all (\m->fmBinding m==owner) (take 141 methods))
 assert "the public wrapper remains a distinct full identity" (map fmBinding (drop 141 methods)==[envEntry env] && envEntry env/=owner)
 assert "all complete methods retain actual source/doc bindings" (all (\m->fmDocHash m==docHash && fmSrcHash m==sourceHash) methods)
 assert "no private binder becomes a manifest global" (map LM.bindingId (envBindings env)==map mbId (mrBindings req))
 -- Owned static definitions retain the established manifest binding handle;
 -- imported rows retain their independently source-proven lifecycle kind.
 let ownedStaticIds=[mbId b | b<-mrBindings req,mbKind b==LM.KindStatic]
     expectedStatics=[if LM.staticEntryId row `elem` ownedStaticIds then row{LM.staticEntryKind="binding"} else row | row<-mrStatics req]
 assert "public static table preserves source inventory and legacy owned handles" (envStaticRows env==expectedStatics && envCtors env==mrConstructors req && envStaticDefs env==mrStaticDefs req)
 assert "old private-info namespace is not reused for captured entries" (null (envPrivateInfos env))
 let pools=envBodyLiterals env
 assert "four source payloads have dense owned literal slots" (map blIndex pools==[0,1,2,3] && length (nub (map blBytes pools))==4)
 assert "physical literal owners/paths/payloads exactly project request uses"
   ([(blIndex row,blBytes row,blUses row) | row<-pools]==[(luIndex u,luBytes u,[(owner,luEntryLabel u,luPath u)]) | u<-uses])
 geo<-right "actual source collection geometry" (collectionGeometry req)
 assembly<-right "actual full source assembly replay" (assembleCollection doc geo req methods)
 assert "assembly retains complete finished method set" (cAsmMethods assembly==methods)
 assert "only the two public CAF cells register" ([info | (_,_,info)<-cAsmCafRegistrations assembly]==[0,141])
 let refuseMethods label ms=assert label (isLeft (assembleCollection doc geo req ms))
     replace m=[if fmName old==fmName m then m else old | old<-methods]
     rebound a=req{mrBodyAlts=[if rbaIdent old==owner then a else old | old<-mrBodyAlts req]}
     refuseRequest label a=assert label (isLeft (assembleCollection doc geo (rebound a) methods))
 private<-case [m | m<-methods,fmName m=="b23"] of [m]->pure m;_->fail "actual captured-eight method missing"
 charged<-case [m | m<-methods,FLdcLong 8 `elem` fmCode m] of m:_->pure m;_->fail "actual charged constructor method missing"
 literal<-case [m | m<-methods,fmName m=="b9"] of [m]->pure m;_->fail "actual literal method missing"
 refuseMethods "a missing captured method refuses full assembly" [m | m<-methods,fmName m/="b23"]
 refuseMethods "an extra captured method refuses full assembly" (methods++[private])
 refuseMethods "a foreign method owner refuses source placement" (replace private{fmBinding=owner{LM.identModule="Foreign"}})
 refuseMethods "captured logical arity cannot replace factory execution extent"
   (replace private{fmInfos=[i{miFormalArity=0} | i<-fmInfos private]})
 let extraPure=private{fmCode=take 10 (fmCode private)++[FLdcLong 0,FPop2]++drop 10 (fmCode private)}
     labels=[(fmBinding m,toInteger (miIndex info)) | m<-methods,info<-fmInfos m]
 right "balanced extra pure operations remain mechanically well formed"
   (validateRequestFinishedMethods req (map mbId (mrBindings req)) labels (replace extraPure))
 -- This harmless extra pair is mechanically valid, but not the source method.
 -- Its refusal therefore exercises exact full-method replay beyond op admission.
 refuseMethods "source replay rejects extra pure accelerator operations"
   (replace extraPure)
 refuseMethods "source replay rejects changed allocation accounting"
   (replace charged{fmCode=[case op of FLdcLong 8->FLdcLong 7;_->op | op<-fmCode charged]})
 refuseMethods "literal loads cannot read a different interned slot"
   (replace literal{fmCode=changeLiteralIndex (fmCode literal)})
 refuseRequest "source rows cannot move the lexical allocation path" alt{rbaLexicalInfos=map movePath rows}
 refuseRequest "source capture order is not a self-certified runtime layout" alt{rbaLexicalInfos=map reorderCapture rows}
 refuseRequest "source literal occurrence cannot move to a resume block"
   alt{rbaLiteralUses=[u{luEntryLabel=1} | u<-uses]}
 let changedSource=mapLocalClosures (\rhs->case rhs of closure@AstClosure{}->closure{closureFree=reverse (closureFree closure)};other->other) doc
 assert "old methods/request cannot be rebound to reordered source captures" (changedSource/=doc && isLeft (assembleCollection changedSource geo req methods))
 let missingExternal=doc{astExternals=[e | e@(AstExternal ident _ _ _ _ _)<-astExternals doc,identName ident/="unpackCString#"]}
 assert "old methods cannot omit their source external declaration" (missingExternal/=doc && isLeft (assembleCollection missingExternal geo req methods))
 case output of
   Nothing->pure ()
   Just directory->do
     createDirectoryIfMissing True directory
     writeFile (directory </> "request.json") (encodeModuleRequest req)
     writeFile (directory </> "envelope.json") (encodeEnvelope env)
 putStrLn "ModuleLexicalThunkRouteCheck: actual complete T7689 producer/envelope/source assembly and refusal controls passed; JVM/program execution UNRUN"
 where
 docHash="947936e97c4be60c90c4cde5bd53b2730753ba39052667ddd962e58f3567bf42"
 sourceHash="cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e"
 right label=either (fail . ((label++": ")++)) pure
 assert label ok=unless ok (fail label)
 isLeft (Left _)=True
 isLeft _=False
 movePath (LexicalThunkInfo o l local path caps anchor)=LexicalThunkInfo o l local (path++[1]) caps anchor
 movePath row=row
 reorderCapture (LexicalThunkInfo o l local path caps anchor)=LexicalThunkInfo o l local path (reverse caps) anchor
 reorderCapture row=row
 changeLiteralIndex (field@(FGetField _ "bodyLiterals" _):FLdcInt index:rest)=field:FLdcInt ((index+1) `mod` 4):rest
 changeLiteralIndex (op:rest)=op:changeLiteralIndex rest
 changeLiteralIndex []=[]
 canonicalKeys (JObj fields)=map fst fields==sort (map fst fields) && all (canonicalKeys.snd) fields
 canonicalKeys (JArr values)=all canonicalKeys values
 canonicalKeys _=True

-- An AST-to-AST source mutation preserves real lexical identities and syntax.
-- It is deliberately compared with the unchanged request/methods.
mapLocalClosures :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
mapLocalClosures f doc=doc{astItems=map item (astItems doc)}
 where
 item (AstBindGroup recursive binds)=AstBindGroup recursive (map top binds)
 item other=other
 top (AstBind binder closure@AstClosure{})=AstBind binder closure{closureBody=walk (closureBody closure)}
 top binding=binding
 localBinding (AstBind binder closure@AstClosure{})=AstBind binder (f closure{closureBody=walk (closureBody closure)})
 localBinding binding=binding
 walk (AstLet recursive binds body)=AstLet recursive (map localBinding binds) (walk body)
 walk (AstCase scrut binder kind alts)=AstCase (walk scrut) binder kind [AstAlt con binders (walk body) | AstAlt con binders body<-alts]
 walk body=body
