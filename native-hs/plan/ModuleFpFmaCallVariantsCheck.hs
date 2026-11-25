-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Synthetic source-boundary mutations plus actual pinned three-variant
-- frontend captures. Synthetic methods are never emitted as capture evidence;
-- installed native/JVM program qualification remains a separate check.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json
import ModuleProduce
import ModuleRequest
import ModuleFpFmaLower (fpFmaShape)
import ModuleFpFmaCallLower
import ModuleRefCaseLower (lowerRefCaseMethods)
import FinishedMethod
import ModuleEnvelope
import ModuleCollection (collectionGeometry)
import ModuleScaffold (assembleCollection)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

main :: IO ()
main = do
 raw <- readFile "native-hs/plan/fixtures/plan-model/fma-main/Main.jstg.json"
 doc <- right "actual fmadd AST" (parseJson raw >>= readAstDoc)
 original <- right "original producer" (produceModule doc fakeDoc fakeSource [])
 caller <- case [rbaIdent a | a<-mrBodyAlts (pmRequest original),fpFmaCallShape doc (rbaIdent a)] of
   [ident] -> pure ident
   _ -> fail "expected one closed Float caller"
 worker <- right "owned worker" (fpFmaCallCallee doc caller)
 baseMethods <- callerMethods doc caller
 mapM_ (\op -> do
   let synthetic=changeWorker worker (changeOp op) doc
   assert "synthetic Float variant has qualified worker shape" (fpFmaShape synthetic worker)
   assert "synthetic Float variant retains exact caller profile" (fpFmaCallShape synthetic caller)
   methods <- callerMethods synthetic caller
   assert "Float variants share byte-identical caller/observer methods" (methods==baseMethods))
   ["fmsubFloat#","fnmaddFloat#","fnmsubFloat#"]
 let arbitrary=changeWorker worker (changeOp "plusFloat#") doc
 assert "arbitrary Float operation is not a scalar FMA worker" (not (fpFmaShape arbitrary worker))
 assert "caller cannot broaden to arbitrary Float operators" (not (fpFmaCallShape arbitrary caller))
 let doubleWorker=changeWorker worker toDouble doc
 assert "Double worker remains valid in its independent family" (fpFmaShape doubleWorker worker)
 assert "Float caller does not widen to Double worker/result profile" (not (fpFmaCallShape doubleWorker caller))
 let permuted=changeWorker worker permuteOperands doc
 assert "source operand permutation cannot reuse the direct-worker proof" (not (fpFmaCallShape permuted caller))
 let duplicate=doc {astItems=astItems doc++[item | item@(AstBindGroup _ bs)<-astItems doc,any (\(AstBind b _)->bindingId (binderIdent b)==Just worker) bs]}
 assert "duplicate source worker remains ambiguous" (not (fpFmaCallShape duplicate caller))
 args <- getArgs
 output <- case args of [] -> pure Nothing; [path] -> createDirectoryIfMissing True path >> pure (Just path); _ -> fail "usage: fma-call-variants-check [envelope-output-directory]"
 mapM_ (actualCase baseMethods output)
   [("fmsub","fmsubFloat#","1cf271655d660e834cb3d3a75505bc6f824f011a48f0cdf57618c7d0e8d1632d","d3d883e86876486792bf1326e2af286b5e47c5c78cf54a791881f9ca90261951")
   ,("fnmadd","fnmaddFloat#","be4a5b0acb84e366c99f1a95e1ca94e89421260e09aa2245193de6442f26bf61","5c238dee77921f8082b979d0dc6aaf9bc9503f6526a6f1b909fe2a418aaa191c")
   ,("fnmsub","fnmsubFloat#","5b44dfd9af8a7825e6e808fbbcfd413779789fd4c88a6826bf9c920072f2ec37","ad4b77f6422abd38764ad8ada7ba124f018243f314c372d37abfef6103083c52")]
 putStrLn "ModuleFpFmaCallVariantsCheck: synthetic boundaries and actual three-variant Main producer/envelope/source refusals passed; installed variant programs UNRUN"
 where
 actualCase baseMethods output (variant,expectedOp,docHash,srcHash)=do
   let folder="tests/e2e/fixtures/native-fma-main-"++variant
   raw <- readFile (folder </> "Main.jstg.json")
   value <- right "actual variant JSON" (parseJson raw)
   doc <- right "actual variant AST" (readAstDoc value)
   produced <- right "actual variant full producer" (produceModule doc docHash srcHash [])
   let req=pmRequest produced
   decoded <- right "actual variant word-result wire" (parseModuleRequest (encodeModuleRequest req))
   assert "actual variant roundtrip retains program entry" (req==decoded && mrProgramEntry req/=Nothing)
   alt@RefCaseBodyAlt{} <- case [a | a<-mrBodyAlts req,fpFmaCallShape doc (rbaIdent a)] of [a]->pure a; _->fail "actual variant caller"
   worker <- right "actual variant worker" (fpFmaCallCallee doc (rbaIdent alt))
   assert "captured worker has the expected exact primitive" ([op | AstBindGroup _ bs<-astItems doc,AstBind b AstClosure{closureBody=AstOp (PrimOp op) _ _ _}<-bs,bindingId (binderIdent b)==Just worker]==[expectedOp])
   env <- right "actual variant terminal native envelope" (either (Left . show) Right (produceEnvelopeNative docHash srcHash value doc))
   let methods=[m | m<-envMethods env,fmBinding m==rbaIdent alt]
   assert "actual complete variant keeps all seven source methods" (length (envMethods env)==7)
   assert "actual variant caller profile is byte-identical to fmadd" (map fmCode methods==map fmCode baseMethods && map fmInfos methods==map fmInfos baseMethods)
   assert "actual variant has exact W1-only continuation" (bodyAltResumes alt==[CaseWordResultResume (rbaLabel alt+1) 0 0 1])
   assert "actual variant keeps exact source hashes on every method" (all (\m -> fmDocHash m==docHash && fmSrcHash m==srcHash) (envMethods env))
   let rp=rbaLabel alt+1
   mapM_ (\claims -> assert "actual variant forged continuation refuses source replay" (isLeft (lowerRefCaseMethods doc req (alt {rbaResumes=claims}))))
     [[],[CaseResume rp 1 0],[CaseWordResultResume rp 1 0 1],[CaseWordResultResume (rp+1) 0 0 1],bodyAltResumes alt++bodyAltResumes alt]
   assert "actual variant cannot borrow a different worker label" (isLeft (lowerRefCaseMethods doc (req {mrBindings=[if mbId b==worker then b {mbLabel=Just (rbaLabel alt)} else b | b<-mrBindings req]}) alt))
   geo <- right "actual variant collection geometry" (collectionGeometry req)
   let bad=[if fmBinding m==rbaIdent alt then m {fmCode=[case op of FLdcLong 4294967295->FLdcLong 0; _->op | op<-fmCode m]} else m | m<-envMethods env]
   assert "actual variant forged observer refuses complete source assembly" (isLeft (assembleCollection doc geo req bad))
   case output of Nothing->pure (); Just path->writeFile (path </> variant++"-envelope.json") (encodeEnvelope env)
   putStrLn ("actual "++variant++" native envelope/source controls passed; doc="++docHash++" source="++srcHash)
 fakeDoc=replicate 64 '0'
 fakeSource=replicate 64 'f'
 callerMethods doc ident=do
   produced <- right "synthetic producer" (produceModule doc fakeDoc fakeSource [])
   let req=pmRequest produced
   alt <- case [a | a<-mrBodyAlts req,rbaIdent a==ident] of [a]->pure a; _->fail "synthetic caller alternative"
   right "synthetic caller source replay" (lowerRefCaseMethods doc req alt)
 changeWorker ident f doc=doc {astItems=[case item of AstBindGroup rec bs -> AstBindGroup rec [AstBind b (if bindingId (binderIdent b)==Just ident then f rhs else rhs) | AstBind b rhs<-bs]; _->item | item<-astItems doc]}
 changeOp op c@AstClosure{closureBody=AstOp (PrimOp _) args reps target}=c {closureBody=AstOp (PrimOp op) args reps target}
 changeOp _ rhs=rhs
 toDouble c@AstClosure{closureArgs=formals,closureBody=AstOp (PrimOp _) args _ target}=c
   {closureArgs=[b {binderReps=[AstRep "double"]} | b<-formals]
   ,closureBody=AstOp (PrimOp "fmaddDouble#") args [AstRep "double"] target,closureTypeReps=Just [AstRep "double"]}
 toDouble rhs=rhs
 permuteOperands c@AstClosure{closureBody=AstOp op (a:b:rest) reps target}=c {closureBody=AstOp op (b:a:rest) reps target}
 permuteOperands rhs=rhs
 bindingId (AstIdent BindingEntity (Just u) (Just m) "v" n p o)=Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
 bindingId _=Nothing
 assert label ok=unless ok (fail label)
 isLeft (Left _)=True
 isLeft _=False
 right label=either (fail . ((label++": ")++)) pure
