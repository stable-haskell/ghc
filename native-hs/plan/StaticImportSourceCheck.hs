-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Actual pinned frontend userError capture plus explicitly synthetic
-- provenance mutants. No installed/JVM execution qualification.
module Main (main) where
import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleEnvelope
import ModuleProduce
import ModuleRequest
import StaticImportSource

main :: IO ()
main = do
 raw <- readFile "tests/e2e/fixtures-finished-method/native-user-error/Main.jstg.json"
 value <- right "actual JSON" (parseJson raw)
 doc <- right "actual source" (readAstDoc value)
 produced <- right "actual producer" (produceModule doc docHash srcHash [])
 let req = pmRequest produced
     empty = sourceId "GHC.Internal.Stack.Types" "EmptyCallStack"
     emptyCon = (wireId "GHC.Internal.Stack.Types" "EmptyCallStack") {LM.identEntity="constructor",LM.identNs="d"}
     caf = wireId "GHC.Internal.IO.Exception" "ioException3"
     static = wireId "GHC.Internal.IO.Exception" "ioError5"
 assert "worker resolves to existing source constructor identity" (sourceConstructorValue doc empty==Just emptyCon)
 proofs <- right "source occurrences" (sourceStaticImports doc)
 assert "only two binding import rows, exact known source lifetimes"
   (staticImportRows proofs==[LM.StaticEntry caf "caf",LM.StaticEntry static "static"])
 assert "default validator retains strict own-binding static rule" (isLeft (validateModuleRequest req))
 _ <- right "source-aware full validation" (validateSourceModuleRequest doc req)
 envelope <- right "actual terminal native envelope" (either (Left . show) Right (produceEnvelopeNative docHash srcHash value doc))
 assert "actual EmptyCallStack field uses real declared constructor" (any
   (\d -> LM.identName (LM.staticDefId d)=="main5" && drop 2 (LM.staticDefArgs d)==[LM.ArgStatic emptyCon "constructor"])
   (envStaticDefs envelope))
 assert "actual external bindings retain full exact identities" (any
   (\d -> LM.identName (LM.staticDefId d)=="main4" && take 2 (LM.staticDefArgs d)==[LM.ArgStatic caf "binding",LM.ArgStatic static "binding"])
   (envStaticDefs envelope))
 let extChange name change d = d {astExternals=[if identName i==name then change e else e | e@(AstExternal i _ _ _ _ _) <- astExternals d]}
     changeCAF a lf reps dead = extChange "ioException3" (\(AstExternal i _ _ details _ _) -> AstExternal i a lf details reps dead) doc
     workerChange a lf details reps = extChange "EmptyCallStack" (\(AstExternal i _ _ _ _ dead) -> AstExternal i a lf details reps dead) doc
     duplicate name d = d {astExternals=astExternals d++[e | e@(AstExternal i _ _ _ _ _) <- astExternals d,identName i==name]}
     missing name d = d {astExternals=[e | e@(AstExternal i _ _ _ _ _) <- astExternals d,identName i/=name]}
     ctorChange name f d = d {astConstructors=[if identName i==name then f c else c | c@(AstConstructor i _ _ _ _) <- astConstructors d]}
     badField rep = ctorChange "PushCallStack" (\(AstConstructor i t g a rs) -> case rs of FieldReps (_:rest) -> AstConstructor i t g a (FieldReps (AstRep rep:rest)); _ -> AstConstructor i t g a rs) doc
     sourceMutants =
       [("missing worker declaration",missing "EmptyCallStack" doc),("duplicate worker declaration",duplicate "EmptyCallStack" doc)
       ,("worker arity",workerChange 1 "constructor" "con-worker" (Just [AstRep "lifted"]))
       ,("worker LF",workerChange 0 "thunk" "con-worker" (Just [AstRep "lifted"]))
       ,("worker representation",workerChange 0 "constructor" "con-worker" (Just [AstRep "addr"]))
       ,("missing descriptor",doc {astConstructors=[c | c@(AstConstructor i _ _ _ _) <- astConstructors doc,identName i/="EmptyCallStack"]})
       ,("duplicate descriptor",doc {astConstructors=astConstructors doc++[c | c@(AstConstructor i _ _ _ _) <- astConstructors doc,identName i=="EmptyCallStack"]})
       ,("nonempty worker descriptor",ctorChange "EmptyCallStack" (\(AstConstructor i t g _ _) -> AstConstructor i t g 1 (FieldReps [AstRep "lifted"])) doc)
       ,("missing CAF declaration",missing "ioException3" doc),("duplicate CAF declaration",duplicate "ioException3" doc)
       ,("arity1 external",changeCAF 1 "thunk" (Just [AstRep "lifted"]) Nothing)
       ,("raw external",changeCAF 0 "thunk" (Just [AstRep "addr"]) Nothing)
       ,("void external",changeCAF 0 "thunk" (Just []) Nothing)
       ,("nonlifted external",changeCAF 0 "thunk" (Just [AstRep "unlifted"]) Nothing)
       ,("addr destination",badField "addr"),("word destination",badField "int")]
 mapM_ (\(label,mutant) -> do
   assert (label++" source validation refuses") (isLeft (validateSourceModuleRequest mutant req))
   assert (label++" producer refuses") (isLeft (produceModule mutant docHash srcHash []))) sourceMutants
 -- A dead-end marker never decides admission: a bottoming external
 -- (such as GHC.Internal.Err.error) still declares its arity,
 -- lifecycle and representations, so both source validation and the
 -- producer admit it through the ordinary lanes.
 let deadEndExt = changeCAF 0 "thunk" (Just [AstRep "lifted"]) (Just True)
 _ <- right "dead-end external source validation admits" (validateSourceModuleRequest deadEndExt req)
 _ <- right "dead-end external producer admits" (produceModule deadEndExt docHash srcHash [])
 let otherRole = workerChange 0 "constructor" "other" (Just [AstRep "lifted"])
 assert "changed worker role cannot reuse old source/request proof" (isLeft (validateSourceModuleRequest otherRole req))
 _ <- right "new source role may produce a separately proven external static alias" (produceModule otherRole docHash srcHash [])
 let changeDef f = req {mrStaticDefs=[if LM.identName (LM.staticDefId d)=="main4" then f d else d | d <- mrStaticDefs req]}
     targetChange f = changeDef (\d -> d {LM.staticDefArgs=LM.ArgStatic (f caf) "binding":drop 1 (LM.staticDefArgs d)})
     rowSwap = req {mrStatics=[if LM.staticEntryId r==caf then r {LM.staticEntryKind="static"} else r | r <- mrStatics req]}
     ctorWire rep = req {mrConstructors=[if LM.identName (LM.ctorId c)=="PushCallStack" then c {LM.ctorFieldReps=rep:drop 1 (LM.ctorFieldReps c)} else c | c <- mrConstructors req]}
     fieldCount = req {mrConstructors=[if LM.identName (LM.ctorId c)=="PushCallStack" then c {LM.ctorFieldReps=LM.ctorFieldReps c++["lifted"]} else c | c <- mrConstructors req]}
     requestMutants =
       [("truncated argument vector",changeDef (\d -> d {LM.staticDefArgs=[]}))
       ,("changed constructor with empty arguments",changeDef (\d -> d {LM.staticDefCon=emptyCon,LM.staticDefArgs=[]}))
       ,("authorized arg replaced by word",changeDef (\d -> d {LM.staticDefArgs=LM.ArgWord "0":drop 1 (LM.staticDefArgs d)}))
       ,("authorized arg replaced by own binding",changeDef (\d -> d {LM.staticDefArgs=LM.ArgStatic (LM.Identity "binding" "main" "Main" "main5" "v" Nothing Nothing) "binding":drop 1 (LM.staticDefArgs d)}))
       ,("argument index",changeDef (\d -> d {LM.staticDefArgs=case LM.staticDefArgs d of a:b:rest -> b:a:rest; xs -> xs}))
       ,("outer definition",changeDef (\d -> d {LM.staticDefId=(LM.staticDefId d) {LM.identName="main5"}}))
       ,("outer constructor",changeDef (\d -> d {LM.staticDefCon=emptyCon}))
       ,("target unit",targetChange (\i -> i {LM.identUnit="other"}))
       ,("target module",targetChange (\i -> i {LM.identModule="Other"}))
       ,("target ordinal",targetChange (\i -> i {LM.identOrd=Just 1}))
       ,("row lifetime",rowSwap),("wire addr field",ctorWire "addr"),("wire integer field",ctorWire "int"),("wire field count",fieldCount)]
 mapM_ (\(label,mutant) -> assert (label++" exact source static gate refuses") (isLeft (validateSourceStaticDefinitions doc mutant))) requestMutants
 let stale = doc {astItems=[case item of AstBindGroup rec [AstBind b (AstConRhs c con (_:rest) ticks)] | identName (binderIdent b)=="main4" -> AstBindGroup rec [AstBind b (AstConRhs c con (AstVar (sourceId "GHC.Internal.IO.Exception" "ioError5"):rest) ticks)]; _ -> item | item <- astItems doc]}
 assert "stale source permission refuses changed actual argument" (isLeft (validateSourceStaticDefinitions stale req))
 let extra = (wireId "Other" "madeUp")
     added = (targetChange (const extra)) {mrStatics=mrStatics req++[LM.StaticEntry extra "caf"],mrInventory=mrInventory req++[extra]}
 assert "request-only extra static id is not a binding permission" (isLeft (validateSourceModuleRequest doc added))
 putStrLn "StaticImportSourceCheck: actual userError producer/terminal and exact source-permission refusals passed (JVM/installed UNRUN)"
 where
  docHash="719e5255fe0bf7fb2cc4f4a86cccdeacdc8fe57096f4bae7520ff6759034b9bf"
  srcHash="25fc3f64bc9a726c33d8f2439723146b9f32ebc9556c6c5e5b49a17f0bbf6ab3"
sourceId :: String -> String -> AstIdent
sourceId modul name = AstIdent BindingEntity (Just "ghc-internal") (Just modul) "v" name Nothing Nothing
wireId :: String -> String -> LM.Identity
wireId modul name = LM.Identity "binding" "ghc-internal" modul name "v" Nothing Nothing
right :: String -> Either String a -> IO a
right label = either (fail . ((label++": ")++)) pure
assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)
isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False
