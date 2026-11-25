-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual pinned frontend boxed FP captures; mutants are synthetic.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleEnvelope
import ModuleProduce
import ModuleRequest
import ModuleRefTailLower
import ModuleRefTailJoin (refBuildContext)
import ModuleApplyTailLower (applyValueCallee, lowerApplyTailMethod)

main :: IO ()
main = do
 mapM_ check ["Float","Double"]
 putStrLn "ExternalFunctionValueCheck: actual FP producer/terminal closure operands and source refusals passed (JVM UNRUN)"
 where
 check kind = do
  raw <- readFile ("tests/e2e/fixtures-finished-method/native-static-"++lower kind++"/Main.jstg.json")
  val <- right "JSON" (parseJson raw)
  doc <- right "AST" (readAstDoc val)
  let name = "$fShow"++kind++"2"
      exts = [e | e@(AstExternal i _ _ _ _ _) <- astExternals doc,identName i==name]
  ext@(AstExternal ident _ _ _ _ _) <- case exts of [e] -> pure e; _ -> fail "expected unique source function"
  assert "source function proof" (externalFunctionValue doc ident)
  p <- right "actual producer" (produceModule doc hash hash [])
  let target = LM.Identity "binding" "ghc-internal" "GHC.Internal.Float" name "v" Nothing Nothing
      rows = [r | r <- mrStatics (pmRequest p),LM.staticEntryId r==target]
  assert "exact source closure row" (rows==[LM.StaticEntry target "closure"])
  assert "operand alone does not invent callable import" (not (any ((==target) . LM.importId) (mrImports (pmRequest p))))
  e <- right "actual native terminal" (either (Left . show) Right (produceEnvelopeNative hash hash val doc))
  assert "terminal retains closure role" ([r | r<-envStaticRows e,LM.staticEntryId r==target]==rows)
  let cafs = [(b,r) | AstBindGroup False bs <- astItems doc,AstBind b r <- bs,identName (binderIdent b)=="main3"]
  (cafBinder,cafRhs) <- case cafs of [x] -> pure x; _ -> fail "expected actual main3 CAF"
  assert "actual owned CAF is value callee" (applyValueCallee doc (binderIdent cafBinder) 1)
  let cafChange f = doc {astItems=[case item of AstBindGroup rec [AstBind b r] | binderIdent b==binderIdent cafBinder -> AstBindGroup rec [AstBind b (f r)]; _ -> item | item<-astItems doc]}
  mapM_ (\d -> assert "unproven CAF refuses value callee" (not (applyValueCallee d (binderIdent cafBinder) 1)))
    [cafChange (\r -> case r of c@AstClosure{} -> c {closureUpdate="reentrant"}; _ -> r),cafChange (\r -> case r of c@AstClosure{} -> c {closureTypeReps=Just [AstRep "addr"]}; _ -> r)
    ,doc {astItems=AstBindGroup False [AstBind cafBinder cafRhs]:astItems doc}]
  let req=pmRequest p
      alts=mrBodyAlts req
      decls=[RefInfoDecl (rbaIdent a) (rbaKind a) (rbaArity a) (rbaInfoIndex a) ("b"++show (rbaLabel a)) | a<-alts]
      ctx=refBuildContext (mrImports req) (mrStatics req) decls
      callers=[item | item@(AstBindGroup False [AstBind b _])<-astItems doc,identName (binderIdent b)=="main2"]
  let cafItem=AstBindGroup False [AstBind cafBinder cafRhs]
  _ <- right "source function operand lower" (lowerRefTailMethod ctx hash hash doc cafItem)
  assert "callable Info cannot replace closure static kind" (isLeft (lowerRefTailMethod (ctx {rcStaticKinds=[(i,if i==target then RefCafCell else k) | (i,k)<-rcStaticKinds ctx]}) hash hash doc cafItem))
  caller <- case callers of [x] -> pure x; _ -> fail "expected actual main2"
  _ <- right "owned CAF lower" (lowerApplyTailMethod ctx hash hash doc caller)
  assert "wrong CAF slot refuses" (isLeft (lowerApplyTailMethod (ctx {rcStaticKinds=[(i,if LM.identName i=="main3" then RefClosureValue else k) | (i,k)<-rcStaticKinds ctx]}) hash hash doc caller))
  let change f = doc {astExternals=[if i==ident then f x else x | x@(AstExternal i _ _ _ _ _) <- astExternals doc]}
      mutate a lf reps dead = change (\(AstExternal i _ _ details _ _) -> AstExternal i a lf details reps dead)
      mutants = [("duplicate",doc {astExternals=ext:astExternals doc})
        ,("missing",doc {astExternals=[x | x@(AstExternal i _ _ _ _ _) <- astExternals doc,i/=ident]})
        ,("raw",mutate 1 "function" (Just [AstRep "addr"]) Nothing)
        ,("void",mutate 1 "function" (Just [AstRep "void"]) Nothing)
        ,("dead",mutate 1 "function" (Just [AstRep "lifted"]) (Just True))
        ,("nonpositive",mutate 0 "function" (Just [AstRep "lifted"]) Nothing)]
  mapM_ (\(label,d) -> do
    assert (label++" proof") (not (externalFunctionValue d ident))
    assert (label++" terminal") (isLeft (produceEnvelopeNative hash hash val d))) mutants
  mapM_ (\bad -> assert "full identity proof" (not (externalFunctionValue doc bad)))
    [ident {identOrdinal=Just 1},ident {identUnit=Just "foreign"},ident {identModule=Just "Other"},ident {identNamespace="d"}]
 lower "Float" = "float"
 lower _ = "double"
 hash = replicate 64 'a'
 assert label ok = unless ok (fail label)
 right label = either (fail . ((label++": ")++)) pure
 isLeft (Left _) = True
 isLeft _ = False
