-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure source/producer/emitter checks. No classfile or runtime qualification.
-- cgrun003-normal-O0 is the unmodified atomic capture of the pinned official
-- cgrun003.hs normal -O0 frontend output, SHA256
-- 3c260d0dc1a50513cfedc06547a73762a7d77bff6d29eabfaa6119a49555055a.
-- Original source SHA256: 834eeb271912e92e4c018eb8d6e3467f93b497016878193ad8fec3db6224e02e.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import ModuleApplyTailLower
import ModuleEnvelope (Envelope (..), LibraryEnvelope (..), produceEnvelopeNative, produceHelperEnvelope)
import ModuleScaffold (joinCafRegistration, joinCafRegistrations)
import ModuleProduce
import ModuleRefTailJoin
import ModuleRefTailLower
import ModuleRequest

main :: IO ()
main = do
  raw <- readFile "tests/e2e/fixtures-finished-method/cgrun003-normal-O0.jstg.json"
  rawDoc <- right "actual raw document" (parseJson raw)
  doc <- right "actual producer AST" (readAstDoc rawDoc)
  produced <- right "actual whole-module producer" (produceModule doc docHash srcHash [])
  let req = pmRequest produced
      alts = mrBodyAlts req
      decls = [RefInfoDecl (rbaIdent a) (rbaKind a) (rbaArity a) (rbaInfoIndex a)
        ("b" ++ show (rbaLabel a)) | a <- alts]
      ctx = refBuildContext (mrImports req) (mrStatics req) decls
      entries = [(rbaIdent a, rbaLabel a,
        [MethodInfo (rbaInfoIndex a) (rbaKind a) ("b" ++ show (rbaLabel a)) (rbaArity a) 0 0 0 0 False]) | a <- alts]
  assert "two source-derived body alternatives" (length alts == 2)
  assert "unknown callee emits no invented callable import" (null (mrImports req))
  assert "three generic lifted external values" (length
    [() | e <- mrStatics req, LM.staticEntryKind e == "closure"] == 3)
  _ <- right "static source agreement incl ordinal static" (either (Left . show) Right (agreeStaticKinds doc [] (mrStatics req)))
  methods <- mapM (right "source replay" . either (Left . show) Right . refAdaptEntry doc req entries) entries
  assert "print surplus APPLY frame" (any (hasStatic "ghcjvm.rts.ApplyFrame" "ref") methods)
  assert "every tail returns Apply status" (all (isInfixOf [FIReturn] . fmCode) methods)
  assert "single aggregate reserve on two-argument print" (length
    [() | m <- methods, FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z" <- fmCode m] == 1)
  envelope <- right "actual terminal native envelope" (either (Left . show) Right
    (produceEnvelopeNative docHash srcHash rawDoc doc))
  let closureIds = [LM.staticEntryId row | row <- mrStatics req,LM.staticEntryKind row == "closure"]
      terminalClosures = [LM.staticEntryId row | row <- envStaticRows envelope,LM.staticEntryKind row == "closure"]
  assert "terminal manifest preserves exactly three proven closure rows" (terminalClosures == closureIds && length terminalClosures == 3)
  let unknownZero = [ident | AstExternal ext 0 "absent" _ (Just [AstRep "lifted"]) _ <- astExternals doc,
        Just ident <- [toExternal ext],ident `elem` closureIds]
  assert "unknown LF zero arity is closure, never CAF" (not (null unknownZero) && all
    (\ident -> [LM.staticEntryKind row | row <- envStaticRows envelope,LM.staticEntryId row == ident] == ["closure"])
    unknownZero)
  -- Synthetic entryless variation of the same captured document: remove
  -- only the recorded root, retain every exported library binding.
  helperRaw <- case rawDoc of
    JObj fields -> pure (JObj [(name,case (name,v) of ("bindings",JArr xs) -> JArr [x | (x,item) <- zip xs (astItems doc),not (recordedRoot item)]; _ -> v) | (name,v) <- fields])
    _ -> fail "fixture root is not an object"
  helperDoc <- right "entryless source" (readAstDoc helperRaw)
  helper <- right "entryless terminal envelope" (either (Left . show) Right
    (produceHelperEnvelope docHash srcHash helperRaw helperDoc))
  helperProduced <- right "entryless producer" (produceModule helperDoc docHash srcHash [])
  let helperClosures = [LM.staticEntryId row | row <- libStaticRows helper,LM.staticEntryKind row == "closure"]
  assert "library terminal manifest preserves proven closure rows" (helperClosures ==
    [LM.staticEntryId row | row <- mrStatics (pmRequest helperProduced),LM.staticEntryKind row == "closure"]
    && length helperClosures == 2)
  assert "terminal envelope refuses duplicate external source proofs" (isLeft
    (produceEnvelopeNative docHash srcHash rawDoc
      (doc { astExternals = astExternals doc ++ astExternals doc })))
  registrations <- right "complete two-CAF registration" (joinCafRegistrations (map LM.staticEntryId (mrStatics req)) methods)
  assert "both source CAFs retain registration evidence" (length registrations == 2)
  assert "legacy zero/one CAF gate still refuses two" (isLeft
    (joinCafRegistration (map LM.staticEntryId (mrStatics req)) methods))
  assert "missing CAF static refuses plural join" (isLeft (joinCafRegistrations [] methods))
  assert "duplicate CAF owner refuses plural join" (isLeft
    (joinCafRegistrations (map LM.staticEntryId (mrStatics req)) (methods ++ take 1 methods)))
  assert "duplicate CAF static refuses plural join" (isLeft
    (joinCafRegistrations (map LM.staticEntryId (mrStatics req) ++ map fmBinding (take 1 methods)) methods))
  let sameInfoIndex = [m { fmInfos = [i { miIndex = 0 } | i <- fmInfos m] } | m <- methods]
  assert "duplicate CAF info slot refuses plural join" (isLeft
    (joinCafRegistrations (map LM.staticEntryId (mrStatics req)) sameInfoIndex))
  assert "CAF info must stay THUNK" (isLeft
    (joinCafRegistrations (map LM.staticEntryId (mrStatics req))
      [m { fmInfos = [i { miKind = Function } | i <- fmInfos m] } | m <- methods]))
  mixedFrames doc ctx
  assert "signed word minimum" (staticWordLiteral (NumberLiteral "int" "-9223372036854775808") == Right (-9223372036854775808))
  assert "unsigned word pattern" (staticWordLiteral (NumberLiteral "word" "18446744073709551615") == Right (-1))
  assert "signed overflow refuses" (isLeft (staticWordLiteral (NumberLiteral "int" "9223372036854775808")))
  assert "unlifted address literal refuses" (isLeft (staticWordLiteral NullAddrLiteral))
  mapM_ (checkItem doc ctx) [item | item@(AstBindGroup False [AstBind _ AstClosure{}]) <- astItems doc]
  let badStatics = [if LM.staticEntryKind e == "closure" then e { LM.staticEntryKind = "caf" } else e | e <- mrStatics req]
  assert "unknown lifecycle never agrees as CAF" (isLeft (agreeStaticKinds doc [] badStatics))
  assert "duplicate external value proof refuses" (not (any
    (\(AstExternal ident _ _ _ _ _) -> applyValueCallee
      (doc { astExternals = astExternals doc ++ astExternals doc }) ident 2) (astExternals doc)))
  let operandIds = [ident | AstBindGroup _ binds <- astItems doc,
        AstBind _ AstClosure{closureBody = AstApp _ args} <- binds, AstVar ident <- args]
      operandDecls = [ext | ext@(AstExternal ident _ _ _ _ _) <- astExternals doc,
        ident `elem` operandIds]
  assert "fixture has external generic operand" (not (null operandDecls))
  assert "duplicate external operands refuse whole producer" (isLeft
    (produceModule (doc { astExternals = astExternals doc ++ operandDecls }) docHash srcHash []))
  let numberedExternals = doc { astExternals = map numbered (astExternals doc) }
      numbered (AstExternal (AstIdent entity unit modul ns name parent _) arity lf ccs reps dead) =
        AstExternal (AstIdent entity unit modul ns name parent (Just 17)) arity lf ccs reps dead
      numberedRows = [e { LM.staticEntryId = (LM.staticEntryId e) { LM.identOrd = Just 17 } }
        | e <- mrStatics req, LM.staticEntryKind e == "closure"]
  assert "ordinal external generic callees refuse" (not (any
    (\(AstExternal ident _ _ _ _ _) -> applyValueCallee numberedExternals ident 2)
    (astExternals numberedExternals)))
  assert "ordinal external closure statics refuse source agreement"
    (isLeft (agreeStaticKinds numberedExternals [] numberedRows))
  putStrLn "ModuleApplyTailLowerCheck: actual cgrun003 native envelope/producer/replay and refusal checks passed"
  where
    docHash = "3c260d0dc1a50513cfedc06547a73762a7d77bff6d29eabfaa6119a49555055a"
    srcHash = "834eeb271912e92e4c018eb8d6e3467f93b497016878193ad8fec3db6224e02e"
    recordedRoot (AstBindGroup _ [AstBind b _]) = case binderIdent b of
      AstIdent BindingEntity (Just "main") (Just ":Main") "v" "main" _ Nothing -> True
      _ -> False
    recordedRoot _ = False
    toExternal (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent Nothing) =
      Just (LM.Identity "binding" unit modul name "v" Nothing parent)
    toExternal _ = Nothing
    hasStatic owner name m = any (\op -> case op of
      FInvokeStatic o n _ -> o == owner && n == name
      _ -> False) (fmCode m)
    checkItem doc ctx item = do
      _ <- right "generic method" (lowerApplyTailMethod ctx docHash srcHash doc item)
      assert "old saturated REF still refuses unknown callee" (isLeft
        (lowerRefTailMethod ctx docHash srcHash doc item))
    isLeft (Left _) = True
    isLeft _ = False

-- Synthetic variations of the source AST discriminate stack layout only;
-- they are not official compiler output or Haskell runtime qualification.
mixedFrames :: AstDoc -> RefContext -> IO ()
mixedFrames doc ctx = case
  [(binder, rhs, fun, arg) | AstBindGroup False [AstBind binder rhs@AstClosure{closureBody = AstApp fun (arg : _) }] <- astItems doc] of
  (binder, rhs, fun, refArg) : _ -> do
    let mixed = [AstVar voidPrimIdentity, refArg, AstLitArg (NumberLiteral "int" "7"), AstVar voidPrimIdentity]
        item = AstBindGroup False [AstBind binder (withBody rhs (AstApp fun mixed))]
    method <- right "mixed logical spine" (lowerApplyTailMethod ctx hash hash doc item)
    let code = fmCode method
        frames = [name | FInvokeStatic "ghcjvm.rts.ApplyFrame" name _ <- code]
    assert "surplus is rightmost-first, VOID markers have no payload" (frames == ["voidFrame", "word", "ref"])
    assert "aggregate physical reserve W1/R4" (isInfixOf
      [FLoadRef 1, FLdcInt 1, FLdcInt 4, FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"] code)
    assert "one reference and one word payload only" (length
      [() | FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" _ <- code] == 1 && length
      [() | FInvokeVirtual "ghcjvm.rts.Fiber" "pushW" _ <- code] == 1)
    assert "first VOID logical argument uses applyVoid" (isInfixOf
      [FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I", FIReturn] code)
    assert "reserve failure returns without mutation" (isInfixOf
      [FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FIfNe "apply_reserved",
       FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I", FIReturn] code)
    assert "missing generic value slot refuses" (isLeft
      (lowerApplyTailMethod (ctx { rcStatics = [], rcStaticKinds = [] }) hash hash doc item))
    let rawAddress = ctx { rcStaticKinds = [(key, RefAddressBytes) | (key, _) <- rcStaticKinds ctx] }
    assert "address statics do not become lifted" (isLeft (lowerApplyTailMethod rawAddress hash hash doc item))
  _ -> fail "actual source has no generic application"
  where
    withBody (AstClosure u c f as _ rs d) body = AstClosure u c f as body rs d
    withBody rhs _ = rhs
    hash = replicate 64 'a'
    isLeft (Left _) = True
    isLeft _ = False

right :: String -> Either String a -> IO a
right label = either (fail . ((label ++ ": ") ++)) pure

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)
