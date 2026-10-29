-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Explicit synthetic AST mutations of the actual fmadd Main capture. These
-- are not fresh frontend captures and assert no native/JVM program outcome.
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

main :: IO ()
main = do
 raw <- readFile "native-hs/plan-model/fixtures/fma-main/Main.jstg.json"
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
 putStrLn "ModuleFpFmaCallVariantsCheck: synthetic three-Float-variant caller/source boundaries passed; fresh variant captures/programs UNRUN"
 where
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
 right label=either (fail . ((label++": ")++)) pure
