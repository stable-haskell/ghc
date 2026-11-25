-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- A component prototype: actual source/constructors, supplied placement claims.
-- The full cgrun007 producer is not yet admitted, so this request is deliberately
-- not encoded or claimed to be a complete validated module envelope.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import FinishedMethod
import ModuleAlgebraicTreePlan
import ModuleAlgebraicTreeMainMethods
import ModuleRequest
import PlanModel (PJson (PArr),renderJson)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

main :: IO ()
main=do
 args<-getArgs
 output<-case args of []->pure Nothing;[directory]->pure (Just directory);_->fail "usage: algebraic-tree-main-methods-check [output-directory]"
 raw<-readFile "tests/e2e/fixtures/upstream-cgrun007/Main.jstg.json"
 doc<-right "actual captured AST" (parseJson raw >>= readAstDoc)
 constructors<-right "actual source constructor descriptors" (algebraicTreeSourceConstructors doc)
 plan<-right "actual constructor-chain plan" (lowerAlgebraicTreePlan doc constructors entry)
 let worker=heightTreeFunction (algebraicTreeFunction plan)
     alt=RefBodyAlt entry 37 Thunk 0 37 [worker] [] [] ["lifted"]
     caf=ModuleBinding entry LM.KindCaf (Just 37) Nothing Nothing Nothing Nothing Nothing [worker] Nothing
       (Just (BodyInfo "b37.info" [] [] Nothing))
     fun=ModuleBinding worker LM.KindFunction (Just 9) (Just 1) (Just ["lifted"]) (Just ["lifted"]) Nothing Nothing
       (algebraicTreeRefs plan) Nothing (Just (BodyInfo "b9.info" ["lifted"] [] (Just worker)))
     inventory=[LM.Identity "binding" u m n "v" (fmap fromInteger ordinal) parent
       | AstBindGroup _ bindings<-astItems doc,AstBind binder _<-bindings
       ,AstIdent BindingEntity (Just u) (Just m) "v" n parent ordinal<-[binderIdent binder]]
     req=ModuleRequest (astUnit doc) (astModule doc) docHash sourceHash [entry,worker] Nothing [] [LM.StaticEntry entry "caf"] []
       constructors [] [caf,fun] inventory [] [] [alt]
 methods<-right "source-bound CAF method component" (lowerAlgebraicTreeMainMethods doc req alt)
 method<-case methods of [m]->pure m;_->fail "one source CAF method expected"
 let code=fmCode method
     news=[cls | FNew cls<-code]
     labels=[(entry,37),(worker,9)]
 assert "one THUNK0 method retains actual full identity and input hash bindings"
   (fmBinding method==entry && fmName method=="b37" && fmOwner method=="hs/main/Main"
     && fmDocHash method==docHash && fmSrcHash method==sourceHash
     && fmInfos method==[MethodInfo 37 Thunk "b37" 0 0 0 0 0 False])
 assert "actual 17 cells allocate independently in source order"
   (length news==17 && news==[case treeCellFields cell of [TreeIntWord _]->"ghcjvm.rts.Con$W1";[TreeCellRef _]->"ghcjvm.rts.Con$R1";[TreeCellRef _,TreeCellRef _]->"ghcjvm.rts.Con$R2";_->"unexpected" | cell<-algebraicTreeCells plan]
     && length (filter (=="ghcjvm.rts.Con$W1") news)==6 && length (filter (=="ghcjvm.rts.Con$R1") news)==6
     && length (filter (=="ghcjvm.rts.Con$R2") news)==5)
 assert "every successful constructor uses its source Info logical charge"
   (length [() | FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I"<-code]==17
     && length [() | FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"<-code]==17)
 assert "no thunk/CAF singleton, Pap or Java call implements source recursion"
   (null [() | FNew cls<-code,cls `elem` ["ghcjvm.rts.Thunk","ghcjvm.rts.Pap"]]
     && null [() | FInvokeStatic _ "cafThunk" _<-code]
     && null [() | FInvokeVirtual owner _ _<-code,owner/="ghcjvm.rts.Fiber"])
 assert "zero-budget reservation precedes all source allocations"
   (take 10 code==[FLabel "b37",FLoadRef 1,FLdcInt 0,FLdcInt 0,FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
     ,FIfNe "tree_cells_ready",FLoadRef 1,FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I",FIReturn,FLabel "tree_cells_ready"])
 assert "final root is published before the exact provided saturated Function Info transfer"
   (reverse (take 13 (reverse code))==[FLoadRef 1,FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",FLdcInt 0,FLoadRef 18,FArrayStore
     ,FLoadRef 1,FLoadRef 0,FGetField "hs/main/Main" "infos" "[Lghcjvm/rts/Info;",FLdcInt 9,FArrayLoad
     ,FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;",FLdcInt 0,FIReturn])
 right "native finished-method carrier" (validateFinishedMethod [entry,worker] labels methods method)
 right "source complete method re-derivation" (checkAlgebraicTreeMainJoin doc req alt methods)
 let refuse label request=assert label (isLeft (lowerAlgebraicTreeMainMethods doc request alt))
     changeTarget f=req{mrBindings=[if mbId row==worker then f row else row | row<-mrBindings req]}
 refuse "wrong own Function arity refuses" (changeTarget (\row->row{mbArity=Just 2}))
 refuse "wrong own Function argument rep refuses" (changeTarget (\row->row{mbArgReps=Just ["addr"]}))
 refuse "wrong own Function result rep refuses" (changeTarget (\row->row{mbResultReps=Just ["int"]}))
 refuse "CAF cannot replace the saturated Function target" (changeTarget (\row->row{mbKind=LM.KindCaf}))
 refuse "missing source Function declaration refuses" req{mrBindings=[caf]}
 refuse "duplicate source Function declaration refuses" req{mrBindings=mrBindings req++[fun]}
 refuse "duplicate consumed body alternative refuses" req{mrBodyAlts=[alt,alt]}
 refuse "a foreign provided row cannot alias the consumed Function Info slot"
   req{mrBindings=mrBindings req++[fun{mbId=worker{LM.identName="unrelated"}}]}
 refuse "the own source CAF needs its validated CAF static cell" req{mrStatics=[LM.StaticEntry entry "static"]}
 refuse "request constructor order cannot be changed independently" req{mrConstructors=reverse constructors}
 refuse "request constructor tag cannot be changed independently" req{mrConstructors=[row{LM.ctorTag=LM.ctorTag row+1} | row<-constructors]}
 let changedCharge=method{fmCode=[case op of FLdcLong 8->FLdcLong 7;_->op | op<-code]}
 assert "source join rejects changed accounting" (isLeft (checkAlgebraicTreeMainJoin doc req alt [changedCharge]))
 assert "source join rejects an extra fresh constructor" (isLeft (checkAlgebraicTreeMainJoin doc req alt [method{fmCode=FNew "ghcjvm.rts.Con$W1":code}]))
 let oldStaticIndex=method{fmCode=[case op of FLdcInt 9->FLdcInt 10;_->op | op<-code]}
 assert "source join rejects a changed callee Info index" (isLeft (checkAlgebraicTreeMainJoin doc req alt [oldStaticIndex]))
 let staleLiteral=changeSourceClosure entry changeFirstLiteral doc
 assert "unchanged methods cannot reuse a changed source literal" (staleLiteral/=doc && isLeft (checkAlgebraicTreeMainJoin staleLiteral req alt methods))
 let forward=changeSourceClosure entry (forwardFirstField (algebraicTreeRoot plan)) doc
 assert "a source constructor field cannot name a later cell" (forward/=doc && isLeft (lowerAlgebraicTreeMainMethods forward req alt))
 let wrongSourceFunction=changeFormalRep worker doc
 assert "provided Function metadata cannot hide a source argument-representation mismatch" (isLeft (lowerAlgebraicTreeMainMethods wrongSourceFunction req alt))
 let duplicateEntry=doc{astItems=astItems doc++[item | item@(AstBindGroup _ bindings)<-astItems doc,any (\(AstBind binder _)->matches entry (binderIdent binder)) bindings]}
 assert "duplicate full source owner refuses" (isLeft (lowerAlgebraicTreeMainMethods duplicateEntry req alt))
 let rebound=changeTarget (\row->row{mbLabel=Just 11,mbInfo=Just (BodyInfo "b11.info" ["lifted"] [] (Just worker))})
 reboundMethods<-right "different explicit provided Function placement" (lowerAlgebraicTreeMainMethods doc rebound alt)
 assert "provided labels are consumed rather than guessed from source names" (reboundMethods/=methods)
 case output of
   Nothing->pure ()
   Just directory->do
     createDirectoryIfMissing True directory
     writeFile (directory </> "methods.json") (renderJson (PArr (map encodeFinishedMethodValue methods)))
 putStrLn "ModuleAlgebraicTreeMainMethodsCheck: actual 17-cell CAF source lowering and provided-context/native-carrier refusals passed; full producer/global placement/JVM UNRUN"
 where
 entry=LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
 docHash="6fdc9b819d573cbbddadf614a1ea2a857d746c3db3a91163dd570412c6986c5e"
 sourceHash="99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6"
 right label=either (fail . ((label++": ")++)) pure
 assert label ok=unless ok (fail label)
 isLeft (Left _)=True
 isLeft _=False

changeSourceClosure :: LM.Identity -> (AstExpr -> AstExpr) -> AstDoc -> AstDoc
changeSourceClosure owner f doc=doc{astItems=map item (astItems doc)}
 where
 item (AstBindGroup recursive bindings)=AstBindGroup recursive (map binding bindings)
 item other=other
 binding (AstBind binder closure@AstClosure{}) | matches owner (binderIdent binder)=AstBind binder closure{closureBody=f (closureBody closure)}
 binding other=other

matches :: LM.Identity -> AstIdent -> Bool
matches owner (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)=
 LM.identUnit owner==unit && LM.identModule owner==modul && LM.identName owner==name
 && LM.identNs owner=="v" && LM.identOrd owner==fmap fromInteger ordinal && LM.identParent owner==parent
matches _ _=False

changeFirstLiteral :: AstExpr -> AstExpr
changeFirstLiteral (AstLet False [AstBind binder (AstConRhs ccs con [AstLitArg NumberLiteral{}] ticks)] body)=
 AstLet False [AstBind binder (AstConRhs ccs con [AstLitArg (NumberLiteral "int" "2")] ticks)] body
changeFirstLiteral other=other
forwardFirstField :: AstIdent -> AstExpr -> AstExpr
forwardFirstField root (AstLet False [AstBind binder (AstConRhs ccs con _ ticks)] body)=
 AstLet False [AstBind binder (AstConRhs ccs con [AstVar root] ticks)] body
forwardFirstField _ other=other

changeFormalRep :: LM.Identity -> AstDoc -> AstDoc
changeFormalRep owner doc=doc{astItems=map item (astItems doc)}
 where
 item (AstBindGroup recursive bindings)=AstBindGroup recursive (map binding bindings)
 item other=other
 binding (AstBind binder closure@AstClosure{closureArgs=[formal]}) | matches owner (binderIdent binder)=
   AstBind binder closure{closureArgs=[formal{binderReps=[AstRep "addr"]}]}
 binding other=other
