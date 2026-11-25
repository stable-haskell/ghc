-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Actual pinned Double min-subnormal capture; source/request mutants are synthetic.
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json
import ModuleProduce
import ModuleEnvelope
import ModuleRequest
import ModuleRefCaseLower
import ModuleCollection (collectionGeometry)
import ModuleScaffold (assembleCollection)
import System.Environment (getArgs)

main :: IO ()
main = do
 raw <- readFile "native-hs/plan/fixtures/plan-model/boxed-double-case/Main.jstg.json"
 value <- right "actual JSON" (parseJson raw)
 doc <- right "actual AST" (readAstDoc value)
 produced <- right "actual producer" (produceModule doc docHash srcHash [])
 let req=pmRequest produced
 decoded <- right "request roundtrip" (parseModuleRequest (encodeModuleRequest req))
 assert "ordinary CAF wire preserved" (decoded==req)
 alt <- case [a | a<-mrBodyAlts req,rbaIdent a==entry] of [a] -> pure a; _ -> fail "source Double CAF alternative"
 assert "source CAF owns exactly one REF-only Integer continuation" (case alt of RefCaseBodyAlt{} -> rbaKind alt==Thunk && rbaArity alt==0 && bodyAltResumes alt==[CaseResume 1 1 0]; _ -> False)
 assert "source CAF keeps continuation owner metadata" ([mbInfo b | b<-mrBindings req,mbId b==entry]==[Just (BodyInfo "b0.info" [] [] (Just entry))])
 assert "Apply operands do not invent callable Info imports" (null [i | i<-mrImports req,LM.identName (LM.importId i) `elem` ["integerFromWord64#","$w$cshowsPrec2","[]"]])
 env <- right "actual terminal" (either (Left . show) Right (produceEnvelopeNative docHash srcHash value doc))
 (method,resume) <- case [m | m<-envMethods env,fmBinding m==entry] of [a,b] -> pure (a,b); _ -> fail "source Double CAF method pair"
 assert "complete source methods with boxed Integer resume" (length (envMethods env)==6 && [(miKind i,miFormalArity i,miIncomingW i,miIncomingR i,miSavedW i,miSavedR i) | m<-[method,resume],i<-fmInfos m]==[(Thunk,0,0,0,0,0),(ReturnPoint,1,0,1,0,0)])
 assert "Double static bits retain double source layout" ([LM.ctorFieldReps c | c<-envCtors env,LM.identName (LM.ctorId c)=="D#"]==[["double"]]
   && [LM.staticDefArgs d | d<-envStaticDefs env,LM.identName (LM.staticDefId d)=="edge"]==[[LM.ArgWord "1"]])
 assert "raw Double word is not masked to Float width" (FGetField "ghcjvm.rts.Con$W1" "w0" "J" `elem` fmCode method && FLdcLong 4294967295 `notElem` fmCode method && FLAnd `notElem` fmCode method)
 assert "aastore receives array/index/object in JVM operand order" ([FLoadRef 1,FGetField fiber "r" "[Ljava/lang/Object;",FLdcInt 0,FLoadRef 0,FGetField "hs/main/Main" "statics" "[Ljava/lang/Object;",FLdcInt 0,FArrayLoad,FArrayStore] `isInfixOf` fmCode method)
 assert "Integer pushR preserves receiver below value" ([FLoadRef 1,FLoadRef 1,FGetField fiber "r" "[Ljava/lang/Object;",FLdcInt 0,FArrayLoad,FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"] `isInfixOf` fmCode resume)
 assert "Integer resume reserves stable space before popping its Info" (case fmCode resume of FLabel _:FLoadRef 1:FLdcInt 0:FLdcInt 4:FInvokeVirtual _ "reserveCurrentSegment" "(II)Z":FIfNe ok:FLoadRef 1:FInvokeVirtual _ "reserveFailed" "()I":FIReturn:FLabel ready:FLoadRef 1:FInvokeVirtual _ "popR" "()Ljava/lang/Object;":FPop:_ -> ok==ready; _ -> False)
 assert "both source calls use real generic ApplyWord" (all (elem (FInvokeStatic "ghcjvm.rts.Apply" "applyWord" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I") . fmCode) [method,resume])
 _ <- right "source replay" (lowerRefCaseMethods doc req alt)
 let requestMutants=[req {mrStaticDefs=[if LM.identName (LM.staticDefId d)=="edge" then d {LM.staticDefArgs=[LM.ArgWord "2"]} else d | d<-mrStaticDefs req]}
       ,req {mrStatics=[if LM.identName (LM.staticEntryId r)=="edge" then r {LM.staticEntryKind="caf"} else r | r<-mrStatics req]}]
 mapM_ (\r -> assert "request static payload/lifetime cannot contradict source" (isLeft (lowerRefCaseMethods doc r alt))) requestMutants
 let sourceBits=doc {astItems=[case g of AstBindGroup rec bs -> AstBindGroup rec [case b of AstBind binder (AstConRhs ccs con _ ticks) | identName (binderIdent binder)=="edge" -> AstBind binder (AstConRhs ccs con [AstLitArg (DoubleBits "0000000000000002")] ticks); _ -> b | b<-bs]; _ -> g | g<-astItems doc]}
 assert "changed source bits cannot reuse old request payload" (isLeft (lowerRefCaseMethods sourceBits req alt))
 assert "source allocator rejects coherent-but-stale placement" (isLeft (lowerRefCaseMethods doc req (alt {rbaLabel=rbaLabel alt+1,rbaInfoIndex=rbaInfoIndex alt+1})))
 case alt of
  c@RefCaseBodyAlt{} -> mapM_ (\claims -> assert "missing/extra/word resume claim refuses" (isLeft (lowerRefCaseMethods doc req (c {rbaResumes=claims}))))
    [[],bodyAltResumes c++bodyAltResumes c,[CaseWordResume 1 1 0 0]]
  _ -> fail "Double alternative is not a case"
 assert "CAF cannot claim FUNCTION" (isLeft (lowerRefCaseMethods doc req (alt {rbaKind=Function})))
 geo <- right "actual geometry" (collectionGeometry req)
 let stale=method {fmCode=[case op of FLoadWord 2 -> FLdcLong 0; _ -> op | op<-fmCode method]}
 assert "forged word payload refuses complete source assembly" (isLeft (assembleCollection doc geo req [if fmBinding m==entry then stale else m | m<-envMethods env]))
 -- Explicitly synthetic entryless variant, retaining every library export.
 helperValue <- case value of
  JObj fields -> pure (JObj [(k,case (k,v) of ("bindings",JArr items) -> JArr [item | (item,sourceItem)<-zip items (astItems doc),not (recordedRoot sourceItem)]; _ -> v) | (k,v)<-fields])
  _ -> fail "document root"
 helperDoc <- right "entryless AST" (readAstDoc helperValue)
 helper <- right "entryless native envelope" (either (Left . show) Right (produceHelperEnvelope docHash srcHash helperValue helperDoc))
 assert "library keeps all Double CAF and remaining methods" (length (libMethods helper)==5 && length [m | m<-libMethods helper,fmBinding m==entry]==2)
 argv <- getArgs
 case argv of [] -> pure (); [path] -> writeFile path (encodeEnvelope env); _ -> fail "usage: boxed-double-route-check [envelope.json]"
 putStrLn "ModuleBoxedDoubleCaseRouteCheck: actual Double min-subnormal entry/library envelopes and source/static/placement refusals passed; compiled JVM execution UNRUN"
 where
 docHash="ff4fba22afa96ce753e558c4e4e73178c3360e4f98f9e1be516734ddc8f761fe"
 srcHash="8cb818c1bd39b2dc6ed4cbcfb1bc24b4928e28c5d02d589600927bbb3af5f984"
 fiber="ghcjvm.rts.Fiber"
 entry=LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing
 recordedRoot (AstBindGroup _ bs)=any (\(AstBind b _) -> identModule (binderIdent b)==Just ":Main") bs
 recordedRoot _=False
 assert label ok=unless ok (fail label)
 right label=either (fail . ((label++": ")++)) pure
 isLeft (Left _)=True
 isLeft _=False
