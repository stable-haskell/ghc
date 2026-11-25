-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import ModulePrivateInfo

main :: IO ()
main=do
 raw<-readFile "tests/e2e/fixtures/upstream-cgrun005/Main.jstg.json"
 doc<-either fail pure (parseJson raw >>= readAstDoc)
 let owner=LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
 plan<-either fail pure (closedLetSource doc owner)
 rows<-either fail pure (closedLetPrivateInfos doc owner 0)
 check "actual method count" (length (closedLetMethods plan)==4)
 check "actual local lexical keys" (map (identOrdinal.piLocal) rows==map Just [1,3,5])
 check "actual source paths" (map piPath rows==[[1],[1,0,1],[1,0,1,0,1]])
 check "private placements" (map piLabel rows==[1,2,3] && map piInfoIndex rows==[1,2,3])
 let sourceOwners=[item | item@(AstBindGroup _ binds)<-astItems doc,any (\(AstBind b _)->identName (binderIdent b)=="main_sat" && identOrdinal (binderIdent b)==Just 0) binds]
 check "duplicate owner refuses" (refuses (closedLetSource (doc{astItems=astItems doc++sourceOwners}) owner))
 let recursive=[AstBindGroup True binds | AstBindGroup _ binds<-sourceOwners]
 check "incompatible duplicate owner refuses" (refuses (closedLetSource (doc{astItems=astItems doc++recursive}) owner))
 check "wrong owner refuses" (refuses (closedLetSource doc owner{LM.identOrd=Just 1}))
 check "placement overflow refuses" (refuses (closedLetPrivateInfos doc owner 2147483646))
 -- The following are synthetic mutations of the captured AST, not new
 -- frontend captures. Each changes one assumption of the bounded family.
 let rewrite f=doc{astItems=[case item of
       AstBindGroup rec binds->AstBindGroup rec [case binding of
         AstBind b closure@AstClosure{} | identName (binderIdent b)=="main_sat" && identOrdinal (binderIdent b)==Just 0 && identModule (binderIdent b)==Just "Main" -> AstBind b closure{closureBody=f (closureBody closure)}
         _->binding | binding<-binds]
       _->item | item<-astItems doc]}
     sourceRefuses label f=check label (refuses (closedLetSource (rewrite f) owner))
 sourceRefuses "scope-valid capture is outside the zero-environment family" (changeFirstThunk (\capture rhs->case rhs of closure@AstClosure{}->closure{closureFree=[capture]}; _->rhs))
 sourceRefuses "non-updatable local cell refuses" (changeFirstThunk (\_ rhs->case rhs of closure@AstClosure{}->closure{closureUpdate="reentrant"}; _->rhs))
 sourceRefuses "allocation order must match reverse surplus arguments" (changeTail (\args->case args of [dict,left,right]->[dict,right,left]; _->args))
 sourceRefuses "each allocation must be used exactly once" (changeTail (\args->case args of [dict,left,_]->[dict,left,left]; _->args))
 sourceRefuses "I# literal operand retains source INT representation" changeFirstLiteralRep
 let badDuplicates=[AstConstructor con tc tag arity (UnboxedLayout "tuple") | AstConstructor con tc tag arity _<-astConstructors doc,identName con=="I#"]
 check "incompatible duplicate I# declaration refuses" (refuses (closedLetSource (doc{astConstructors=astConstructors doc++badDuplicates}) owner))
 putStrLn "ModulePrivateInfoCheck: actual source placement and synthetic capture/update/allocation refusal checks passed"
 where
 check label ok=unless ok (fail label)
 refuses (Left _)=True
 refuses _=False

changeFirstThunk :: (AstIdent -> AstRhs -> AstRhs) -> AstExpr -> AstExpr
changeFirstThunk f (AstLet False [first@(AstBind firstBinder _)] (AstLet False [AstBind local closure@AstClosure{}] rest))=
 AstLet False [first] (AstLet False [AstBind local (f (binderIdent firstBinder) closure)] rest)
changeFirstThunk _ body=body

changeTail :: ([AstArg] -> [AstArg]) -> AstExpr -> AstExpr
changeTail f (AstLet recursive binds rest)=AstLet recursive binds (changeTail f rest)
changeTail f (AstApp callee args)=AstApp callee (f args)
changeTail _ body=body

changeFirstLiteralRep :: AstExpr -> AstExpr
changeFirstLiteralRep (AstLet rec [AstBind binder (AstConRhs ccs con [AstLitArg (NumberLiteral "int" value)] ticks)] rest)=
 AstLet rec [AstBind binder (AstConRhs ccs con [AstLitArg (NumberLiteral "word" value)] ticks)] rest
changeFirstLiteralRep body=body
