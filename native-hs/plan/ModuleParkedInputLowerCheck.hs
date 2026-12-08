-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-derived parked-input facts and refusal controls, mirroring
-- the @ModuleSchedSeqCheck@ idiom: synthetic miniatures prove every
-- shape gate, layout, info row and emission window, and the captured
-- parked program (@jstg\/Main.jstg.json@) proves the per-binding survey
-- below. Role identities are body proofs, never fixture spellings:
-- the renamed-role controls (a renamed @awaitPark@ program, a
-- renamed @emit@ callee, an @emit@-named binding with a non-@emit@
-- body) prove spelling-independence in both directions.
--
-- Per-binding survey (existing path accepts vs declines):
--
-- * @awaitPark@ declines at @ModuleProduce.hs:663@ (@nested case is
--   outside the producer scope@ via @extractSkeleton@:607@): the
--   outer @threadStatus#@ case nests a literal-@Int#@ case nesting a
--   @yield#@ case. @schedSeqValidate@ (@ModuleSchedSeq.hs:292@) refuses
--   first with @scheduling spine formals are outside the
--   VOID\/lifted contract@ (the unlifted @ThreadId#@ formal).
-- * @emit@ declines at @ModuleProduce.hs:656@ (@primcall and foreign
--   operations are outside the producer scope@): the scrutinee is a
--   @capi@ foreign call. @schedSeqValidate@ refuses first (addr\/word
--   formals, void result).
-- * @readerChild@ declines at @ModuleProduce.hs:663@ (three nested
--   single-alternative cases). @schedSeqValidate@ refuses first
--   (unlifted formal, @Int#@ result); @classifyPrimop@
--   (@ModuleSchedSeq.hs:423@) has no @waitRead#@ arm
--   (@scheduling primop is outside the admitted set@), and its
--   @putMVar#@ arm demands the @()@ worker while the source passes
--   the @lvl@ global.
-- * @emitReady@ declines at @ModuleProduce.hs:656@ (@ccall@
--   @errorBelch2@ scrutinee). Its @caseShape@ admission is spurious:
--   @assembleCaseAlt@ re-derives through @caseResumeLayout@, whose
--   @validateSource@ walk has no foreign arm
--   (@REF case contains unsupported effect/control flow@), so
--   assembly fails there.
-- * @$wprog@ declines at @ModuleProduce.hs:663@ (nested cases) and
--   would die at @validateSource@ all the same (@newMVar#@
--   scrutinee). @schedSeqValidate@ refuses (void result);
--   @classifySat@ cannot carry the sat body (a sibling tail call, not
--   a sub-spine) and @classifyScrutinee@
--   (@ModuleSchedSeq.hs:379@) refuses the @awaitPark@ sibling-call
--   scrutinee (@scheduling call target lacks a unique lifted external
--   function declaration@).
-- * @c_write@ declines at @ModuleProduce.hs:656@ (@capi@ write
--   scrutinee); @c_belch@ declines there too (@ccall@ @errorBelch2@).
-- * @prog@ routes to @caseShape@ (@ModuleRefCaseLower.hs:60@) and
--   @assembleCaseAlt@ (@ModuleProduce.hs:1623@): every verified guard
--   (validateSource over the sibling-call scrutinee, points, layout)
--   passes, so the established REF case lane likely carries it;
--   terminal codegen acceptance is UNCONFIRMED (no execution
--   permitted here).
-- * @main@, @main1@ and @:Main.main@ (pure tail applications) route
--   to @refBodyShape@ (@ModuleRefTailJoin.hs:218@) and the REF tail
--   lane; acceptance is UNCONFIRMED for the same reason.
module Main (main) where

import Control.Monad (unless)
import Data.List (elemIndex, isInfixOf, nub, tails)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleRequest
import ModuleParkedInputLower
import ModuleRuntimeMVar (mvarPutOps)
import ModuleLocalFunctionInfo (LocalFunctionInfo (..))
import ModuleLexicalThunkPlan
  (LexicalCapture (..), LocalFunctionCapture (..), LocalFunctionPathStep (..))
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  case argv of
    [] -> pure ()
    [capturePath] -> checkCaptured capturePath
    _ -> fail "usage: ModuleParkedInputLowerCheck [captured-parked-Main.jstg.json]"
  assert "yield installs ContinueResume and returns YIELD"
    (parkedYieldOps ==
      [ FLoadRef 1
      , FInvokeStatic "ghcjvm.rts.ContinueResume" "frame" "()Lghcjvm/rts/Info;"
      , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
      , FLdcInt 4, FIReturn
      ])
  assert "waitRead clears, installs, calls, dup-tests, clears, returns"
    (parkedWaitReadOps 3 "parked_wait_ready" ==
      [ FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "clearResultBank" "()V"
      , FLoadRef 1
      , FInvokeStatic "ghcjvm.rts.ContinueResume" "frame" "()Lghcjvm/rts/Info;"
      , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
      , FLoadRef 1, FLoadWord 3
      , FInvokeStatic "ghcjvm.rts.FdWaitOps" "waitRead" "(Lghcjvm/rts/Fiber;J)I"
      , FDup, FIfEq "parked_wait_ready", FIReturn
      , FLabel "parked_wait_ready", FPop
      , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "clearResultBank" "()V"
      , FLdcInt 2, FIReturn
      ])
  assert "int return publishes w0 and returns RETURN"
    (parkedIntReturnOps 0 ==
      [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
      , FLdcInt 0, FI2L, FArrayStoreLong
      , FLdcInt 2, FIReturn
      ])
  assert "admission proposal names only FArrayLoadInt"
    (proposedParkedAdmission ==
      [("FArrayLoadInt", "iaload", "int-array lane load for the ThreadOps.status snapshot unpack")])
  assert "awaitPark shape admits" (parkedInputShape awaitDoc awaitIdentity)
  awaitLayout <- right "awaitPark layout" (parkedResumeLayout awaitDoc awaitIdentity)
  assert "awaitPark layout is snapshot plus yield" (awaitLayout == [(1, 1, 0), (1, 1, 0)])
  awaitInfos <- right "awaitPark infos" (parkedMethodInfos awaitDoc awaitIdentity 10)
  assert "awaitPark infos cover entry plus two resumes"
    (map miIndex awaitInfos == [10, 11, 12]
      && all (\i -> miName i == "b" ++ show (miIndex i)) awaitInfos)
  assert "awaitPark entry counts the unlifted formal on the ref bank"
    (awaitInfos == [ MethodInfo 10 Function "b10" 2 0 1 0 0 False
                   , MethodInfo 11 ReturnPoint "b11" 1 0 1 0 1 False
                   , MethodInfo 12 ReturnPoint "b12" 1 0 1 0 1 False
                   ])
  awaitMethods <- right "awaitPark lowering" (lowerParkedInputMethods awaitDoc awaitReq awaitAlt)
  -- Resumes route through their source scopes, never the generic
  -- lane: scoped validation below covers entry and resumes together.
  -- Dropping the bank restore leaves the popped payload as the sole
  -- Java-local root: the contract must refuse at the saved-root
  -- window rather than admit an unverifiable stream.
  firstResume <- case [m | m <- awaitMethods, fmName m == "b" ++ show (rbaLabel awaitAlt + 1)] of
    [m] -> pure m
    _ -> fail "awaitPark first resume"
  let forged = firstResume { fmCode = filter (/= FArrayStore) (fmCode firstResume) }
  case validateFinishedMethod [mbId b | b <- mrBindings awaitReq]
        (contractLabels awaitMethods)
        awaitMethods forged of
    Left got -> assert "missing bank restore refuses at the saved-root window"
      ("local-root window" `isInfixOf` got)
    Right _ -> fail "restoreless first resume unexpectedly validated"
  case awaitMethods of
    [entry, first, second] -> do
      assert "awaitPark lowers to entry plus two resumes"
        (map fmName awaitMethods == ["b10", "b11", "b12"])
      assert "awaitPark methods carry the request infos"
        (concatMap fmInfos awaitMethods == awaitInfos)
      assert "entry publishes the status snapshot and returns"
        ([ FLoadRef 2
         , FCheckCast "ghcjvm.rts.ThreadId"
         , FInvokeStatic "ghcjvm.rts.ThreadOps" "status" "(Lghcjvm/rts/ThreadId;)[I"
         , FArrayStore, FLdcInt 2, FIReturn
         ] `isInfixOf` fmCode entry)
      -- The delivered bank value is the snapshot array: the spine
      -- prologue binds it to its slot before the info pop (bind,
      -- discard, pops), then unpacks the lanes from the local. Slot
      -- 17 is 2 + width over tid (unlifted/1) + the triple-int site
      -- binder (6) + the three int lanes (2+2+2) + the int wild
      -- (2): 1+6+6+2 = 15, so the array lands at 2+15. The bank erases the snapshot to
      -- @Object@: the exact @int[]@ cast is restored before the
      -- first indexed load, and the three @iaload@ lanes stay below
      -- it, or the JVM verifier rejects @iaload@ on @Object@. The
      -- cast window demands a Fiber.r bank load feed, while the
      -- spine binds the array before the info pop: the array is
      -- republished to bank slot one after the pops, then loaded
      -- back for the cast.
      assert "first resume binds the snapshot array before the info pop then unpacks from the local"
        ([ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
         , FArrayLoad, FStoreRef 17
         , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FPop
         , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FStoreRef 2
         , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 1
         , FLoadRef 17, FArrayStore
         , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 1
         , FArrayLoad, FCheckCast "[I"
         , FDup, FLdcInt 0, FArrayLoadInt, FI2L, FStoreWord 9
         , FDup, FLdcInt 1, FArrayLoadInt, FI2L, FStoreWord 11
         , FLdcInt 2, FArrayLoadInt, FI2L, FStoreWord 13
         ] `isInfixOf` fmCode first)
      case (elemIndex (FCheckCast "[I") (fmCode first), elemIndex FArrayLoadInt (fmCode first)) of
        (Just cast, Just load) -> assert "snapshot cast precedes the lane loads" (cast < load)
        _ -> fail "awaitPark first resume is missing its snapshot cast or lane loads"
      assert "first resume branches on the status lane"
        ([ FLoadWord 9, FLdcLong 3, FLCmp, FIfEq "parked_await_hit"
         ] `isInfixOf` fmCode first)
      assert "yield resume re-enters the entry"
        ([ FLoadRef 0, FGetField "hs/parksynth/ParkMini" "infos" "[Lghcjvm/rts/Info;"
         , FLdcInt 10, FArrayLoad
         ] `isInfixOf` fmCode second)
    _ -> fail "awaitPark did not lower to exactly three methods"
  -- Source-derived scheduling-spine scopes at miniature base 10: the
  -- first resume binds the entry-delivered snapshot array (slot 17;
  -- its site contributes no live reference, which the guard pins),
  -- the yield resume declares no incoming binds. Saved slots are the
  -- LIFO payload pops in pop order (the parked thread at slot 2);
  -- live sets add the bank payloads still named downstream.
  awaitScopes <- right "awaitPark scopes" (parkedSpineScopes awaitDoc awaitIdentity 10)
  assert "awaitPark scopes pin the placed resumes and slots"
    (awaitScopes ==
      [ SpineMethodScope awaitIdentity (MethodInfo 11 ReturnPoint "b11" 1 0 1 0 1 False)
          1 [2, 17] [2] [SpineRef 17]
      , SpineMethodScope awaitIdentity (MethodInfo 12 ReturnPoint "b12" 1 0 1 0 1 False)
          1 [2] [2] []
      ])
  checkScopedContracts awaitReq awaitMethods awaitScopes
  assertSpineEdges "awaitPark" "hs/parksynth/ParkMini" awaitMethods [11, 12]
  -- Scopes join by opaque (owner, info) equality: scopes derived
  -- at a non-overlapping base agree with no placed resume, so they
  -- stay detached and can neither validate nor smuggle a foreign
  -- frame edge. (An overlapping wrong base would partially join by
  -- the same equality; production never overlaps because both
  -- sides derive from the placed label.) The envelope and Java
  -- scope-join gates refuse wholly detached scopes downstream.
  awaitScopesOff <- right "awaitPark off-base scopes" (parkedSpineScopes awaitDoc awaitIdentity 100)
  assert "non-overlapping scopes join no placed resume"
    (all (\m -> null [s | s <- awaitScopesOff
      , smsOwner s == fmBinding m, smsInfo s `elem` fmInfos m]) awaitMethods)
  -- A foreign leaf proves no skeleton and carries no scopes; an
  -- unknown binding is absent from source.
  case parkedSpineScopes emitForeignDoc emitWIdentity 50 of
    Right scopes -> assert "foreign leaf carries no scopes" (null scopes)
    Left got -> fail ("foreign leaf unexpectedly refused: " ++ got)
  case parkedSpineScopes awaitDoc (mainIdentity "prog") 10 of
    Left got -> assert "unknown binding has no scopes"
      (got == "parked binding is absent from source")
    Right _ -> fail "unknown binding unexpectedly scoped"
  -- Duplicating a scope never falls back to the generic lane: the
  -- shared (owner, info) key is ambiguous even over identical
  -- vectors. Forging the incoming slot to a dead local refuses at
  -- the live-locals window instead of emitting an unsafe bind.
  case awaitScopes of
    firstScope : restScopes -> do
      probe <- case atIndex 1 awaitMethods of
        Just m -> pure m
        Nothing -> fail "awaitPark probe method is absent at index 1"
      case validateFinishedMethodWithSpineScopes (awaitScopes ++ [firstScope]) [] []
          [awaitIdentity] (contractLabels awaitMethods) awaitMethods probe of
        Left got -> assert "duplicated scope refuses"
          ("duplicate scheduling spine scope" `isInfixOf` got)
        Right _ -> fail "duplicated scope unexpectedly admitted"
      let forgedHead = firstScope { smsIncoming = [SpineRef 99] }
      case validateFinishedMethodWithSpineScopes (forgedHead : restScopes) [] []
          [awaitIdentity] (contractLabels awaitMethods) awaitMethods probe of
        Left got -> assert "forged incoming slot refuses"
          ("live locals" `isInfixOf` got)
        Right _ -> fail "forged scope unexpectedly admitted"
    _ -> fail "awaitPark scopes unexpectedly empty"
  case lowerParkedInputMethods awaitDoc awaitReq awaitAltBadLabel of
    Left got -> assert "placement disagreement refuses"
      (got == "parked placement disagrees with source block allocation")
    Right _ -> fail "misplaced alternative unexpectedly admitted"
  case lowerParkedInputMethods awaitDoc awaitReq awaitAltBadResume of
    Left got -> assert "resume label disagreement refuses"
      (got == "parked resume labels disagree with source block allocation")
    Right _ -> fail "misplaced resume unexpectedly admitted"
  case lowerParkedInputMethods awaitDoc awaitReq awaitAltBadMeta of
    Left got -> assert "entry metadata disagreement refuses"
      (got == "parked entry metadata disagrees with source")
    Right _ -> fail "metadata-forged alternative unexpectedly admitted"
  assert "status snapshot transfer spells the verified ThreadOps call"
    (awaitStatusCallOps 2 ==
      [ FLoadRef 2
      , FCheckCast "ghcjvm.rts.ThreadId"
      , FInvokeStatic "ghcjvm.rts.ThreadOps" "status" "(Lghcjvm/rts/ThreadId;)[I"
      ])
  assert "renamed awaitPark admits by body" (parkedInputShape awaitDocR awaitIdentityR)
  assert "old spelling resolves nothing in the renamed doc"
    (not (parkedInputShape awaitDocR awaitIdentity))
  awaitMethodsR <- right "renamed awaitPark lowering" (lowerParkedInputMethods awaitDocR awaitReqR awaitAltR)
  -- Renamed resumes route through their scopes too; see below.
  case awaitMethodsR of
    [entryR, firstR, secondR] -> do
      assert "renamed pipeline lowers the same three methods"
        (map fmName awaitMethodsR == ["b10", "b11", "b12"])
      assert "renamed unpack binds the snapshot array before the info pop"
        ([ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
         , FArrayLoad, FStoreRef 17
         , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FPop
         , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FStoreRef 2
         , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 1
         , FLoadRef 17, FArrayStore
         , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 1
         , FArrayLoad, FCheckCast "[I"
         , FDup, FLdcInt 0, FArrayLoadInt, FI2L, FStoreWord 9
         , FDup, FLdcInt 1, FArrayLoadInt, FI2L, FStoreWord 11
         , FLdcInt 2, FArrayLoadInt, FI2L, FStoreWord 13
         ] `isInfixOf` fmCode firstR)
      assert "renamed entry and back edge match"
        ([ FCheckCast "ghcjvm.rts.ThreadId"
         ] `isInfixOf` fmCode entryR
          && [ FLdcInt 10, FArrayLoad ] `isInfixOf` fmCode secondR)
    _ -> fail "renamed awaitPark did not lower to exactly three methods"
  awaitScopesR <- right "renamed awaitPark scopes" (parkedSpineScopes awaitDocR awaitIdentityR 10)
  assert "renamed scopes mirror the miniature slots under the renamed owner"
    (awaitScopesR ==
      [ SpineMethodScope awaitIdentityR (MethodInfo 11 ReturnPoint "b11" 1 0 1 0 1 False)
          1 [2, 17] [2] [SpineRef 17]
      , SpineMethodScope awaitIdentityR (MethodInfo 12 ReturnPoint "b12" 1 0 1 0 1 False)
          1 [2] [2] []
      ])
  checkScopedContracts awaitReqR awaitMethodsR awaitScopesR
  assertSpineEdges "renamed awaitPark" "hs/parksynth/ParkMini" awaitMethodsR [11, 12]
  assert "non-3 literal refuses" (not (parkedInputShape awaitDocBadLit awaitIdentity))
  assert "non-self back edge refuses" (not (parkedInputShape awaitDocBadSelf awaitIdentity))
  assert "renamed status primop refuses" (not (parkedInputShape awaitDocBadPrim awaitIdentity))
  putStrLn "ModuleParkedInputLowerCheck: awaitPark shape, layout, infos and refusals passed"
  checkWidths
  checkReader
  checkWorkProg
  checkForeign
  where
    awaitAltBadLabel = RefCaseBodyAlt awaitIdentity 11 Function 2 11
      [awaitIdentity] [] ["lifted", "void"] []
      [CaseResume 12 1 1, CaseResume 13 1 1]
    awaitAltBadResume = RefCaseBodyAlt awaitIdentity 10 Function 2 10
      [awaitIdentity] [] ["lifted", "void"] []
      [CaseResume 11 1 1, CaseResume 99 1 1]
    awaitAltBadMeta = RefCaseBodyAlt awaitIdentity 10 Function 2 10
      [awaitIdentity] [] ["lifted", "lifted"] []
      [CaseResume 11 1 1, CaseResume 12 1 1]

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)

right :: String -> Either String a -> IO a
right label = either (fail . ((label ++ ": ") ++)) pure

-- Total list indexing and ends (INV-QUAL-004): @(!!)@, @init@ and
-- @last@ stay banned, so check probes go through complete-pattern
-- recursions. @atIndex@ refuses out-of-range indexes with @Nothing@,
-- @dropLast@ keeps every element but the final one, and @expectLast@
-- fails closed on an empty input list.
atIndex :: Int -> [a] -> Maybe a
atIndex n xs
  | n < 0 = Nothing
  | otherwise = go n xs
  where
    go _ [] = Nothing
    go 0 (x : _) = Just x
    go k (_ : rest) = go (k - 1) rest

dropLast :: [a] -> [a]
dropLast [] = []
dropLast [_] = []
dropLast (x : xs) = x : dropLast xs

expectLast :: String -> [a] -> IO a
expectLast label xs = case reverse xs of
  (final : _) -> pure final
  [] -> fail (label ++ " unexpectedly empty")

-- Total maximum (INV-QUAL-004): @maximum@ stays banned, so the
-- scratch-slot probe reads the peak occupied local through
-- @maxOccupied@, which refuses an empty lane list with @Nothing@.
maxOccupied :: [Int] -> Maybe Int
maxOccupied [] = Nothing
maxOccupied (slot : rest) = Just (go slot rest)
  where
    go peak [] = peak
    go peak (next : slots) = go (if next > peak then next else peak) slots

-- | Placement label map for method validation: the request rows
-- name each placed entry, and every method info index rides along
-- so resume/private names resolve exactly as the envelope's
-- placement label map does (entry plus continuation globals per
-- binding).
contractLabels :: [FinishedMethod] -> [(LM.Identity, Integer)]
contractLabels methods =
  [(fmBinding m, toInteger (miIndex info)) | m <- methods, info <- fmInfos m]

-- | Every lowered parked method under its source-derived scheduling
-- spine scopes, mirroring @checkFinishedContracts@ through
-- @validateFinishedMethodWithSpineScopes@: entries and the private
-- sat action carry no scope and keep the exact generic behaviour,
-- while every resume must match exactly one source scope. The
-- duplicated-scope negative below proves the validator never falls
-- back to the generic lane over an ambiguous scope set.
checkScopedContracts :: ModuleRequest -> [FinishedMethod] -> [SpineMethodScope] -> IO ()
checkScopedContracts req methods scopes = mapM_ checkOne methods
  where
    provided = [mbId b | b <- mrBindings req]
    checkOne m = case validateFinishedMethodWithSpineScopes scopes [] [] provided
        (contractLabels methods) methods m of
      Right () -> pure ()
      Left why -> fail ("scoped finished-method contract rejects " ++ fmName m ++ ": " ++ why)

-- | Scheduling-spine frame edges of emitted methods: the owned
-- @infos@ push windows (@ModuleCodeWriter.ownedResumeReferences@
-- shape @aload_1, aload_0, getfield infos, ldc label, aaload,
-- pushInfo@). Sibling-call @f.next@ installs share the @infos@ load
-- but never the @pushInfo@ call, so only installed resumes land
-- here; the edge set must equal the resume info indices exactly.
pushInfoEdges :: String -> [FinishedOp] -> [Int]
pushInfoEdges owner code =
  [n | (FLoadRef 1 : FLoadRef 0 : FGetField o "infos" "[Lghcjvm/rts/Info;" : FLdcInt n
      : FArrayLoad : FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V" : _)
      <- tails code, o == owner]

assertSpineEdges :: String -> String -> [FinishedMethod] -> [Int] -> IO ()
assertSpineEdges name owner methods expected =
  assert (name ++ " pushInfo edges cover exactly the resume infos")
    (concatMap (pushInfoEdges owner . fmCode) methods == expected)

unit, modul :: String
unit = "parksynth"
modul = "ParkMini"

intR, liftedR, unliftedR :: AstRep
intR = AstRep "int"
liftedR = AstRep "lifted"
unliftedR = AstRep "unlifted"

voidTok :: AstIdent
voidTok = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing

-- | A source-local binder: no unit\/module, so it never classifies as
-- a global.
localB :: String -> Integer -> [AstRep] -> AstBinder
localB name ord reps =
  AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) reps Nothing

-- | A top-level binder of the miniature document.
topB :: String -> [AstRep] -> AstBinder
topB name reps =
  AstBinder (AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing) reps (Just True)

-- | A top-level stub binder for a captured @Main@-module callee.
mainTopB :: String -> [AstRep] -> AstBinder
mainTopB name reps = AstBinder (mainGlobal name) reps (Just True)

tripC, soloC, unitC :: AstIdent
tripC = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(#,,#)" Nothing Nothing
soloC = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
unitC = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(##)" Nothing Nothing

voidCon :: AstExpr
voidCon = AstCon unitC [] []

-- | A global code reference into the captured @Main@ module.
mainGlobal :: String -> AstIdent
mainGlobal name = AstIdent BindingEntity (Just "main") (Just "Main") "v" name Nothing Nothing

mainIdentity :: String -> LM.Identity
mainIdentity name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing

awaitIdent :: AstIdent
awaitIdent = AstIdent BindingEntity (Just unit) (Just modul) "v" "awaitPark" Nothing Nothing

awaitIdentity :: LM.Identity
awaitIdentity = LM.Identity "binding" unit modul "awaitPark" "v" Nothing Nothing

-- | The captured @awaitPark@ skeleton, parameterized by status-primop
-- name, success literal and back-edge target for the refusal rows.
mkAwaitBody :: String -> AstLiteral -> AstIdent -> AstExpr
mkAwaitBody prim lit selfFun = AstCase
  (AstOp (PrimOp prim) [AstVar tidV, AstVar voidTok] [intR, intR, intR] Nothing)
  (localB "ds" 0 [intR, intR, intR])
  (MultiAlt 3)
  [AstAlt (DataAlt tripC) [localB "ipv1" 0 [intR], localB "ipv2" 0 [intR], localB "ipv3" 0 [intR]] inner]
  where
    tidV = binderIdent (localB "tid" 0 [unliftedR])
    inner = AstCase (AstApp (binderIdent (localB "ipv1" 0 [intR])) []) (localB "wild" 0 [intR])
      (PrimAlt intR)
      [AstAlt DefaultAlt [] yieldBody, AstAlt (LitAlt lit) [] voidCon]
    yieldBody = AstCase (AstOp (PrimOp "yield#") [AstVar voidTok] [] Nothing)
      (localB "s2" 0 []) (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] (AstApp selfFun [AstVar tidV, AstVar voidTok])]

mkAwaitDocNamed :: String -> String -> AstLiteral -> AstIdent -> AstDoc
mkAwaitDocNamed name prim lit selfFun = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB name [liftedR]) awaitRhs]] [] [] []
  where
    awaitRhs = AstClosure "reentrant" "dont-care" []
      [localB "tid" 0 [unliftedR], localB "void" 0 []] (mkAwaitBody prim lit selfFun)
      (Just []) Nothing

mkAwaitDoc :: String -> AstLiteral -> AstIdent -> AstDoc
mkAwaitDoc = mkAwaitDocNamed "awaitPark"

awaitDoc, awaitDocBadLit, awaitDocBadSelf, awaitDocBadPrim :: AstDoc
awaitDoc = mkAwaitDoc "threadStatus#" (NumberLiteral "int" "3") awaitIdent
awaitDocBadLit = mkAwaitDoc "threadStatus#" (NumberLiteral "int" "2") awaitIdent
awaitDocBadSelf = mkAwaitDoc "threadStatus#" (NumberLiteral "int" "3") (mainGlobal "prog")
awaitDocBadPrim = mkAwaitDoc "threadStatus2#" (NumberLiteral "int" "3") awaitIdent

awaitReq :: ModuleRequest
awaitReq = ModuleRequest
  { mrUnit = unit
  , mrModule = modul
  , mrDocHash = "parksynth"
  , mrSrcHash = "parksynth"
  , mrBlockEntries = []
  , mrProgramEntry = Nothing
  , mrImports = []
  , mrStatics = []
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = [awaitRow]
  , mrInventory = [awaitIdentity]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }
  where
    awaitRow = ModuleBinding awaitIdentity LM.KindFunction (Just 10) (Just 2)
      (Just ["lifted", "void"]) (Just []) Nothing Nothing [awaitIdentity] Nothing Nothing

awaitAlt :: RefBodyAlt
awaitAlt = RefCaseBodyAlt
  { rbaIdent = awaitIdentity
  , rbaLabel = 10
  , rbaKind = Function
  , rbaArity = 2
  , rbaInfoIndex = 10
  , rbaRefs = [awaitIdentity]
  , rbaCaptures = []
  , rbaArgSpells = ["lifted", "void"]
  , rbaResultReps = []
  , rbaResumes = [CaseResume 11 1 1, CaseResume 12 1 1]
  }

-- | Renamed-role control: the same program spelled @awaitParkR@
-- everywhere (binding, self call, request rows). Admission, layout
-- and the refusal cell must be identical: the product code resolves
-- the role by body proof, never by spelling.
awaitIdentityR :: LM.Identity
awaitIdentityR = LM.Identity "binding" unit modul "awaitParkR" "v" Nothing Nothing

awaitIdentR :: AstIdent
awaitIdentR = AstIdent BindingEntity (Just unit) (Just modul) "v" "awaitParkR" Nothing Nothing

awaitDocR :: AstDoc
awaitDocR = mkAwaitDocNamed "awaitParkR" "threadStatus#" (NumberLiteral "int" "3") awaitIdentR

awaitReqR :: ModuleRequest
awaitReqR = awaitReq
  { mrBindings = [awaitRowR]
  , mrInventory = [awaitIdentityR]
  }
  where
    awaitRowR = ModuleBinding awaitIdentityR LM.KindFunction (Just 10) (Just 2)
      (Just ["lifted", "void"]) (Just []) Nothing Nothing [awaitIdentityR] Nothing Nothing

awaitAltR :: RefBodyAlt
awaitAltR = awaitAlt { rbaIdent = awaitIdentityR, rbaRefs = [awaitIdentityR] }

readerIdentity :: LM.Identity
readerIdentity = LM.Identity "binding" unit modul "readerChild" "v" Nothing Nothing

lvlIdent, lvl1Ident :: AstIdent
lvlIdent = AstIdent BindingEntity (Just unit) (Just modul) "v" "lvl" Nothing Nothing
lvl1Ident = AstIdent BindingEntity (Just unit) (Just modul) "v" "lvl1" Nothing Nothing

lvlIdentity, lvl1Identity :: LM.Identity
lvlIdentity = LM.Identity "binding" unit modul "lvl" "v" Nothing Nothing
lvl1Identity = LM.Identity "binding" unit modul "lvl1" "v" Nothing Nothing

intCon :: AstIdent
intCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "I#" Nothing Nothing

-- | The captured @readerChild@ skeleton, parameterized by
-- emit-callee spelling, fd argument, put value and int result. The
-- callee spelling is a parameter (never matched by the product code,
-- which resolves the callee by body proof) so the renamed-role
-- control can prove resolution is name-independent.
mkReaderBody :: String -> AstArg -> AstIdent -> AstLiteral -> AstExpr
mkReaderBody emitName fdArg valArg resLit = AstCase
  (AstOp (PrimOp "waitRead#") [fdArg, AstVar voidTok] [] Nothing)
  (localB "s1" 0 [])
  (MultiAlt 0)
  [AstAlt (DataAlt unitC) [] afterWait]
  where
    afterWait = AstCase
      (AstApp (mainGlobal emitName) [AstVar lvl1Ident, AstLitArg (NumberLiteral "word" "10"), AstVar voidTok])
      (localB "s2" 0 [])
      (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] afterEmit]
    afterEmit = AstCase
      (AstOp (PrimOp "putMVar#") [AstVar doneV, AstVar valArg, AstVar voidTok] [] Nothing)
      (localB "s3" 0 [])
      (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] altTail]
    doneV = binderIdent (localB "done" 0 [unliftedR])
    altTail = AstCon soloC [AstLitArg resLit] []

mkReaderDoc :: AstExpr -> String -> AstArg -> AstIdent -> AstLiteral -> AstDoc
mkReaderDoc emitBody emitName fdArg valArg resLit = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "readerChild" [liftedR]) readerRhs]
  , AstBindGroup False [AstBind (mainTopB emitName [liftedR]) emitRhs]
  , AstBindGroup False
      [AstBind (topB "lvl" [liftedR]) (AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "6")] Nothing)]
  , AstString (topB "lvl1" [liftedR]) "addr-bytes"
  ] [] [] []
  where
    readerRhs = AstClosure "reentrant" "dont-care" []
      [localB "done" 0 [unliftedR], localB "void" 0 []] (mkReaderBody emitName fdArg valArg resLit)
      (Just [intR]) Nothing
    emitRhs = AstClosure "reentrant" "dont-care" []
      [localB "addr" 0 [AstRep "addr"], localB "n" 0 [AstRep "word"], localB "void" 0 []]
      emitBody (Just []) Nothing

readerDoc :: AstDoc
readerDoc = mkReaderDoc emitStubBody "emit" (AstLitArg (NumberLiteral "int" "0")) lvlIdent (NumberLiteral "int" "0")

readerReq :: ModuleRequest
readerReq = ModuleRequest
  { mrUnit = unit
  , mrModule = modul
  , mrDocHash = "parksynth"
  , mrSrcHash = "parksynth"
  , mrBlockEntries = []
  , mrProgramEntry = Nothing
  , mrImports = []
  , mrStatics =
      [ LM.StaticEntry lvl1Identity "addr"
      , LM.StaticEntry lvlIdentity "static"
      ]
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = [readerRow, emitRow]
  , mrInventory = [readerIdentity, mainIdentity "emit", lvlIdentity, lvl1Identity]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }

readerRow, emitRow :: ModuleBinding
readerRow = ModuleBinding readerIdentity LM.KindFunction (Just 20) (Just 2)
  (Just ["lifted", "void"]) (Just ["int"]) Nothing Nothing
  [mainIdentity "emit", lvl1Identity, lvlIdentity] Nothing Nothing
emitRow = ModuleBinding (mainIdentity "emit") LM.KindFunction (Just 40) (Just 3)
  (Just ["addr", "word", "void"]) (Just []) Nothing Nothing [] Nothing Nothing

readerAlt :: RefBodyAlt
readerAlt = RefCaseBodyAlt
  { rbaIdent = readerIdentity
  , rbaLabel = 20
  , rbaKind = Function
  , rbaArity = 2
  , rbaInfoIndex = 20
  , rbaRefs = [mainIdentity "emit", lvl1Identity, lvlIdentity]
  , rbaCaptures = []
  , rbaArgSpells = ["lifted", "void"]
  , rbaResultReps = ["int"]
  , rbaResumes = [CaseResume 21 0 1, CaseResume 22 0 1, CaseResume 23 0 0]
  }

-- | Renamed-role control: the same skeleton with the @emit@ callee
-- spelled @emitR@ everywhere (call site, binding, request rows).
-- Admission and the placed call target must be identical: the
-- product code resolves the role by body proof, never by spelling.
emitRIdentity :: LM.Identity
emitRIdentity = mainIdentity "emitR"

readerDocR :: AstDoc
readerDocR = mkReaderDoc emitStubBody "emitR" (AstLitArg (NumberLiteral "int" "0")) lvlIdent (NumberLiteral "int" "0")

readerReqR :: ModuleRequest
readerReqR = readerReq
  { mrBindings = [readerRowR, emitRowR]
  , mrInventory = [readerIdentity, emitRIdentity]
  }
  where
    readerRowR = ModuleBinding readerIdentity LM.KindFunction (Just 20) (Just 2)
      (Just ["lifted", "void"]) (Just ["int"]) Nothing Nothing
      [emitRIdentity, lvl1Identity, lvlIdentity] Nothing Nothing
    emitRowR = ModuleBinding emitRIdentity LM.KindFunction (Just 40) (Just 3)
      (Just ["addr", "word", "void"]) (Just []) Nothing Nothing [] Nothing Nothing

readerAltR :: RefBodyAlt
readerAltR = readerAlt { rbaRefs = [emitRIdentity, lvl1Identity, lvlIdentity] }

-- | JVM geometry of mixed lanes: a 2W+1R formal row allocates
-- without overlap, the next free slot clears every occupied local,
-- multi-rep binders span their lanes, and unknown reps fail closed.
-- This is the regression the width review demanded: consecutive
-- allocation silently overlapped every long lane.
checkWidths :: IO ()
checkWidths = do
  let fdB = localB "fd" 0 [intR]
      bufB = localB "buf" 0 [AstRep "addr"]
      countB = localB "n" 0 [AstRep "word"]
  env <- right "mixed 2W+1R env" (widthSlotEnv [fdB, bufB, countB])
  assert "long lanes advance the next free slot"
    (env == [(binderIdent fdB, 2), (binderIdent bufB, 4), (binderIdent countB, 5)])
  width <- right "mixed widths sum" (bindersWidth [fdB, bufB, countB])
  assert "two longs and one ref consume five slots" (width == 5)
  let occupied = [[2, 3], [4], [5, 6]]
  assert "no two lanes share a JVM local"
    (length (concat occupied) == length (nub (concat occupied)))
  peak <- case maxOccupied (concat occupied) of
    Just p -> pure p
    Nothing -> fail "occupied lane list unexpectedly empty"
  assert "scratch after the env clears every occupied local"
    (2 + width > peak)
  triple <- right "multi-rep binder spans its lanes" (bindersWidth [localB "ds" 0 [intR, intR, intR]])
  assert "captured snapshot triple occupies six slots" (triple == 6)
  case repWidths [AstRep "float"] of
    Left _ -> assert "unknown rep fails closed" True
    Right _ -> fail "unknown rep unexpectedly admitted"
  putStrLn "ModuleParkedInputLowerCheck: mixed-lane slot geometry passed"

checkReader :: IO ()
checkReader = do
  assert "readerChild shape admits" (parkedInputShape readerDoc readerIdentity)
  layout <- right "readerChild layout" (parkedResumeLayout readerDoc readerIdentity)
  assert "readerChild layout saves done across wait and emit"
    (layout == [(0, 1, 0), (0, 1, 0), (0, 0, 0)])
  infos <- right "readerChild infos" (parkedMethodInfos readerDoc readerIdentity 20)
  assert "readerChild infos cover entry plus three resumes"
    (map miIndex infos == [20, 21, 22, 23]
      && [miKind i | i <- infos] == [Function, ReturnPoint, ReturnPoint, ReturnPoint])
  methods <- right "readerChild lowering" (lowerParkedInputMethods readerDoc readerReq readerAlt)
  -- Scoped validation below covers entry and resumes together.
  -- All site binders are VOID, so the slot environment holds only
  -- the done MVar# at slot 2: the first two resumes save and restore
  -- it with no incoming binds, and the int-return resume is empty.
  readerScopes <- right "readerChild scopes" (parkedSpineScopes readerDoc readerIdentity 20)
  assert "readerChild scopes pin the placed resumes and slots"
    (readerScopes ==
      [ SpineMethodScope readerIdentity (MethodInfo 21 ReturnPoint "b21" 0 0 0 0 1 False)
          1 [2] [2] []
      , SpineMethodScope readerIdentity (MethodInfo 22 ReturnPoint "b22" 0 0 0 0 1 False)
          1 [2] [2] []
      , SpineMethodScope readerIdentity (MethodInfo 23 ReturnPoint "b23" 0 0 0 0 0 False)
          0 [] [] []
      ])
  checkScopedContracts readerReq methods readerScopes
  assertSpineEdges "readerChild" "hs/parksynth/ParkMini" methods [21, 22, 23]
  assert "readerChild lowers to entry plus three resumes"
    (map fmName methods == ["b20", "b21", "b22", "b23"])
  assert "readerChild methods carry the request hashes and descriptor"
    (all (\m -> fmDocHash m == "parksynth" && fmSrcHash m == "parksynth"
      && fmDescriptor m == "(Lghcjvm/rts/Fiber;)I"
      && fmOwner m == "hs/parksynth/ParkMini" && fmMaxLocals m == 6) methods)
  case methods of
    [entryM, emitM, putM, retM] -> do
      assert "wait transfer window is present"
        (parkedWaitReadOps 3 "parked_wait_ready" `isInfixOf` fmCode entryM)
      assert "emit call points at the placed sibling entry"
        ([ FLoadRef 0, FGetField "hs/parksynth/ParkMini" "infos" "[Lghcjvm/rts/Info;"
         , FLdcInt 40, FArrayLoad
         ] `isInfixOf` fmCode emitM)
      assert "put transfer window is present"
        (mvarPutOps [FLoadRef 2] [FLoadRef 5] `isInfixOf` fmCode putM)
      assert "int return publishes the captured literal"
        (parkedIntReturnOps 0 `isInfixOf` fmCode retM)
    _ -> fail "readerChild did not lower to exactly four methods"
  assert "non-literal fd refuses"
    (not (parkedInputShape (mkReaderDoc emitStubBody "emit" (AstVar (binderIdent (localB "fd" 4 [intR]))) lvlIdent (NumberLiteral "int" "0")) readerIdentity))
  assert "local put value refuses"
    (not (parkedInputShape (mkReaderDoc emitStubBody "emit" (AstLitArg (NumberLiteral "int" "0")) (binderIdent (localB "val" 5 [liftedR])) (NumberLiteral "int" "0")) readerIdentity))
  assert "emit-named binding with a non-emit body refuses"
    (not (parkedInputShape (mkReaderDoc (AstCon unitC [] []) "emit" (AstLitArg (NumberLiteral "int" "0")) lvlIdent (NumberLiteral "int" "0")) readerIdentity))
  assert "renamed emit callee admits by body"
    (parkedInputShape readerDocR readerIdentity)
  methodsR <- right "renamed emit lowering" (lowerParkedInputMethods readerDocR readerReqR readerAltR)
  -- Renamed resumes route through their scopes too; see below.
  readerScopesR <- right "renamed readerChild scopes" (parkedSpineScopes readerDocR readerIdentity 20)
  assert "renamed readerChild scopes match the miniature slots"
    (readerScopesR == readerScopes)
  checkScopedContracts readerReqR methodsR readerScopesR
  assertSpineEdges "renamed readerChild" "hs/parksynth/ParkMini" methodsR [21, 22, 23]
  emitR <- case atIndex 1 methodsR of
    Just m -> pure m
    Nothing -> fail "renamed emit method is absent at index 1"
  assert "renamed emit call targets the placed sibling entry"
    ([ FLoadRef 0, FGetField "hs/parksynth/ParkMini" "infos" "[Lghcjvm/rts/Info;"
     , FLdcInt 40, FArrayLoad
     ] `isInfixOf` fmCode emitR)
  case lowerParkedInputMethods
      (mkReaderDoc emitStubBody "emit" (AstLitArg (NumberLiteral "int" "0")) lvlIdent (NumberLiteral "int" "4294967296"))
      readerReq readerAlt of
    Left got -> assert "wide int result refuses"
      (got == "parked int result is outside the 32-bit return lane")
    Right _ -> fail "wide int result unexpectedly admitted"
  putStrLn "ModuleParkedInputLowerCheck: readerChild lowering and refusals passed"

workIdentity :: LM.Identity
workIdentity = LM.Identity "binding" unit modul "$wprog" "v" Nothing Nothing

workSatB :: AstBinder
workSatB = localB "sat" 0 [liftedR]

-- | The captured @$wprog@ skeleton, parameterized by fork action and
-- extra sat frees for the refusal rows.
mkWorkBody :: AstIdent -> [AstIdent] -> AstExpr
mkWorkBody forkAction extraFrees = AstCase
  (AstOp (PrimOp "newMVar#") [AstVar voidTok] [unliftedR] Nothing)
  (localB "ds" 0 [unliftedR])
  (MultiAlt 1)
  [AstAlt (DataAlt soloC) [localB "ipv1" 0 [unliftedR]] letBody]
  where
    ipv1V = binderIdent (localB "ipv1" 0 [unliftedR])
    letBody = AstLet False [AstBind workSatB satRhs] afterLet
    satRhs = AstClosure "reentrant" "dont-care" (ipv1V : extraFrees)
      [localB "void" 1 []] satApp (Just [intR]) Nothing
    satApp = AstApp (mainGlobal "readerChild") [AstVar ipv1V, AstVar voidTok]
    afterLet = AstCase
      (AstOp (PrimOp "fork#") [AstVar forkAction, AstVar voidTok] [unliftedR] Nothing)
      (localB "ds1" 0 [unliftedR])
      (MultiAlt 1)
      [AstAlt (DataAlt soloC) [localB "ipv3" 0 [unliftedR]] afterFork]
    afterFork = AstCase
      (AstApp (mainGlobal "awaitPark") [AstVar ipv3V, AstVar voidTok])
      (localB "s3" 0 []) (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] afterAwait]
    ipv3V = binderIdent (localB "ipv3" 0 [unliftedR])
    afterAwait = AstCase
      (AstApp (mainGlobal "emitReady") [AstVar voidTok])
      (localB "s4" 0 []) (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] afterReady]
    afterReady = AstCase
      (AstOp (PrimOp "takeMVar#") [AstVar ipv1V, AstVar voidTok] [liftedR] Nothing)
      (localB "ds2" 0 [liftedR]) (MultiAlt 1)
      [AstAlt (DataAlt soloC) [localB "ipv5" 0 [liftedR]] voidCon]

mkWorkDoc :: AstIdent -> [AstIdent] -> AstDoc
mkWorkDoc forkAction extraFrees = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "$wprog" [liftedR]) workRhs]
  , AstBindGroup False [AstBind (mainTopB "emit" [liftedR]) emitStubRhs]
  , AstBindGroup False [AstBind (mainTopB "awaitPark" [liftedR]) awaitStub]
  , AstBindGroup False [AstBind (mainTopB "emitReady" [liftedR]) readyStub]
  , AstBindGroup False [AstBind (mainTopB "readerChild" [liftedR]) readerStub]
  ] [] [] []
  where
    workRhs = AstClosure "reentrant" "dont-care" []
      [localB "void" 0 []] (mkWorkBody forkAction extraFrees) (Just []) Nothing
    -- Miniature callees carry proof-satisfying bodies, never the
    -- fixture spellings: the product code resolves each call target
    -- by running the corresponding shape proof.
    emitStubRhs = AstClosure "reentrant" "dont-care" []
      [localB "addr" 0 [AstRep "addr"], localB "n" 0 [AstRep "word"], localB "void" 0 []]
      emitStubBody (Just []) Nothing
    awaitStub = AstClosure "reentrant" "dont-care" []
      [localB "tid" 0 [unliftedR], localB "void" 0 []]
      (mkAwaitBody "threadStatus#" (NumberLiteral "int" "3") (mainGlobal "awaitPark")) (Just []) Nothing
    readyStub = AstClosure "reentrant" "dont-care" []
      [localB "void" 0 []]
      (foreignCase "ccall" "errorBelch2" [] [] voidCon) (Just []) Nothing
    -- The stub puts a sibling global: the proof demands a global put
    -- value, and the miniature carries no statics.
    readerStub = AstClosure "reentrant" "dont-care" []
      [localB "done" 0 [unliftedR], localB "void" 0 []]
      (mkReaderBody "emit" (AstLitArg (NumberLiteral "int" "0")) (mainGlobal "emitReady") (NumberLiteral "int" "0"))
      (Just [liftedR]) Nothing

workDoc :: AstDoc
workDoc = mkWorkDoc (binderIdent workSatB) []

workReq :: ModuleRequest
workReq = ModuleRequest
  { mrUnit = unit
  , mrModule = modul
  , mrDocHash = "parksynth"
  , mrSrcHash = "parksynth"
  , mrBlockEntries = []
  , mrProgramEntry = Nothing
  , mrImports = []
  , mrStatics = []
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = [workRow, emitRowW, awaitRow, readyRow, readerRowW]
  , mrInventory = [workIdentity, mainIdentity "emit", mainIdentity "awaitPark", mainIdentity "emitReady", mainIdentity "readerChild"]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }
  where
    workRow = ModuleBinding workIdentity LM.KindFunction (Just 30) (Just 1)
      (Just ["void"]) (Just []) Nothing Nothing
      [mainIdentity "readerChild", mainIdentity "awaitPark", mainIdentity "emitReady"] Nothing Nothing
    emitRowW = ModuleBinding (mainIdentity "emit") LM.KindFunction (Just 43) (Just 3)
      (Just ["addr", "word", "void"]) (Just []) Nothing Nothing [] Nothing Nothing
    awaitRow = ModuleBinding (mainIdentity "awaitPark") LM.KindFunction (Just 40) (Just 2)
      (Just ["lifted", "void"]) (Just []) Nothing Nothing [] Nothing Nothing
    readyRow = ModuleBinding (mainIdentity "emitReady") LM.KindFunction (Just 41) (Just 1)
      (Just ["void"]) (Just []) Nothing Nothing [] Nothing Nothing
    readerRowW = ModuleBinding (mainIdentity "readerChild") LM.KindFunction (Just 42) (Just 2)
      (Just ["lifted", "void"]) (Just ["int"]) Nothing Nothing [] Nothing Nothing

workAlt :: RefBodyAlt
workAlt = RefCaseBodyAlt
  { rbaIdent = workIdentity
  , rbaLabel = 30
  , rbaKind = Function
  , rbaArity = 1
  , rbaInfoIndex = 30
  , rbaRefs = [mainIdentity "readerChild", mainIdentity "awaitPark", mainIdentity "emitReady"]
  , rbaCaptures = []
  , rbaArgSpells = ["void"]
  , rbaResultReps = []
  , rbaResumes =
      [ CaseResume 31 1 0
      , CaseResume 32 1 1
      , CaseResume 33 1 1
      , CaseResume 34 0 1
      , CaseResume 35 0 1
      , CaseResume 36 1 0
      ]
  }

checkWorkProg :: IO ()
checkWorkProg = do
  assert "$wprog shape admits" (parkedInputShape workDoc workIdentity)
  layout <- right "$wprog layout" (parkedResumeLayout workDoc workIdentity)
  assert "$wprog layout carries the MVar across the spine"
    (layout == [(1, 0, 0), (1, 1, 0), (1, 1, 0), (0, 1, 0), (0, 1, 0), (1, 0, 0)])
  infos <- right "$wprog infos" (parkedMethodInfos workDoc workIdentity 30)
  finalInfo <- expectLast "$wprog infos" infos
  assert "$wprog infos cover entry, six resumes and the sat action"
    (map miIndex infos == [30, 31, 32, 33, 34, 35, 36, 37]
      && miFormalArity finalInfo == 1 && miIncomingR finalInfo == 1)
  methods <- right "$wprog lowering" (lowerParkedInputMethods workDoc workReq workAlt)
  -- Entry, resumes and the sat action validate together below: the
  -- action and entry keep the generic lane while every resume must
  -- match exactly one source scope.
  -- The entry installs its first resume (pushInfo window for b31)
  -- ahead of the MVar allocation, which banks the fresh MVar and
  -- returns into the pushed resume: the chain and the scheduling
  -- edge set stay complete.
  case methods of
    entryW : _ -> do
      assert "$wprog entry installs its first resume"
        ([ FLoadRef 1, FLoadRef 0, FGetField "hs/parksynth/ParkMini" "infos" "[Lghcjvm/rts/Info;"
         , FLdcInt 31, FArrayLoad
         , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
         ] `isInfixOf` fmCode entryW)
      case (elemIndex (FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V") (fmCode entryW),
          elemIndex (FInvokeSpecial "ghcjvm.rts.MVar" "<init>" "()V") (fmCode entryW)) of
        (Just push, Just alloc) -> assert "resume push precedes the MVar allocation" (push < alloc)
        _ -> fail "$wprog entry is missing its resume push or MVar allocation"
    _ -> fail "$wprog lowering unexpectedly empty"
  -- Slot environment over the six sites (all width 1): the new MVar#
  -- at 3, the sat action at 4, the forked ThreadId# at 6, the taken
  -- value binders at 7 and 8. Each suspension binds exactly the bank
  -- value its continuation still names: the MVar#, the sat Pap, the
  -- ThreadId#, then nothing (the take reads its MVar from the local
  -- and the tail binds nothing). Live sets add the payloads still
  -- named downstream.
  workScopes <- right "$wprog scopes" (parkedSpineScopes workDoc workIdentity 30)
  assert "$wprog scopes pin the placed resumes and slots"
    (workScopes ==
      [ SpineMethodScope workIdentity (MethodInfo 31 ReturnPoint "b31" 1 0 1 0 0 False)
          0 [3, 4, 6] [] [SpineRef 3]
      , SpineMethodScope workIdentity (MethodInfo 32 ReturnPoint "b32" 1 0 1 0 1 False)
          1 [3, 4, 6] [3] [SpineRef 4]
      , SpineMethodScope workIdentity (MethodInfo 33 ReturnPoint "b33" 1 0 1 0 1 False)
          1 [3, 6] [3] [SpineRef 6]
      , SpineMethodScope workIdentity (MethodInfo 34 ReturnPoint "b34" 0 0 0 0 1 False)
          1 [3] [3] []
      , SpineMethodScope workIdentity (MethodInfo 35 ReturnPoint "b35" 0 0 0 0 1 False)
          1 [3] [3] []
      , SpineMethodScope workIdentity (MethodInfo 36 ReturnPoint "b36" 1 0 1 0 0 False)
          0 [] [] []
      ])
  checkScopedContracts workReq methods workScopes
  assertSpineEdges "$wprog" "hs/parksynth/ParkMini" (dropLast methods) [31, 32, 33, 34, 35, 36]
  let mvarIdent = binderIdent (localB "ipv1" 0 [unliftedR])
      satIdent = binderIdent workSatB
  workRow <- right "$wprog private-function row" (parkedPrivateFunctionRow workDoc workIdentity 30)
  assert "$wprog private row pins the source-proven sat contract"
    (workRow == LocalFunctionInfo workIdentity satIdent
      [LocalFunctionCaseAlternative 0, LocalFunctionLetBody]
      37 37 1 [] ["int"] [mvarIdent]
      [LocalFunctionCapture mvarIdent [mvarIdent]]
      [LexicalCapture mvarIdent [AstRep "unlifted"]] 0 1)
  right "$wprog private row validates"
    (checkParkedPrivateFunctionRow workDoc workIdentity 30 workRow)
  -- Every forged aspect refuses: wrong placement, owner, identity,
  -- formal, result, capture and bank geometry.
  let forged label formalReps resultReps captures physical incomingW incomingR =
        LocalFunctionInfo workIdentity satIdent
          [LocalFunctionCaseAlternative 0, LocalFunctionLetBody]
          label (fromInteger label) 1 formalReps resultReps captures
          [LocalFunctionCapture mvarIdent [mvarIdent]] physical incomingW incomingR
      badOwnerRow = workRow { lfiOwner = awaitIdentity }
      badIdentRow = workRow { lfiIdentity = binderIdent (localB "stray" 9 [liftedR]) }
  mapM_ (\(name, bad) -> case checkParkedPrivateFunctionRow workDoc workIdentity 30 bad of
      Left _ -> pure ()
      Right _ -> fail ("forged parked private row unexpectedly admitted: " ++ name))
    [ ("label", forged 38 [] ["int"] [mvarIdent] [LexicalCapture mvarIdent [unliftedR]] 0 1)
    , ("owner", badOwnerRow)
    , ("identity", badIdentRow)
    , ("formal", forged 37 ["lifted"] ["int"] [mvarIdent] [LexicalCapture mvarIdent [unliftedR]] 0 1)
    , ("result", forged 37 [] ["lifted"] [mvarIdent] [LexicalCapture mvarIdent [unliftedR]] 0 1)
    , ("capture", forged 37 [] ["int"] [binderIdent (localB "stray" 9 [liftedR])] [LexicalCapture mvarIdent [unliftedR]] 0 1)
    , ("capture-rep", forged 37 [] ["int"] [mvarIdent] [LexicalCapture mvarIdent [intR]] 0 1)
    , ("banks", forged 37 [] ["int"] [mvarIdent] [LexicalCapture mvarIdent [unliftedR]] 1 2)
    ]
  -- The fifth resume pops the saved MVar# with no live successor
  -- save to re-push (the take reads it from its local; the sat
  -- action runs on the forked child): only the immediate bank
  -- restore re-roots it. Dropping that store must refuse at the
  -- VOID saved-root window, not validate a dangling payload.
  fifthResume <- case [m | m <- methods, fmName m == "b" ++ show (rbaLabel workAlt + 5)] of
    [m] -> pure m
    _ -> fail "$wprog fifth resume"
  let forgedFifth = fifthResume { fmCode = filter (/= FArrayStore) (fmCode fifthResume) }
  case validateFinishedMethod [mbId b | b <- mrBindings workReq]
        (contractLabels methods)
        methods forgedFifth of
    Left got -> assert "restoreless fifth take refuses at the VOID window"
      ("local-root window" `isInfixOf` got)
    Right _ -> fail "restoreless fifth take unexpectedly validated"
  let codes = concatMap fmCode methods
  assert "$wprog lowers to entry, six resumes and the sat action"
    (map fmName methods == ["b30", "b31", "b32", "b33", "b34", "b35", "b36", "b37"])
  assert "newMVar window is present"
    (FInvokeSpecial "ghcjvm.rts.MVar" "<init>" "()V" `elem` codes)
  assert "sat capture window is present"
    (FInvokeStatic "ghcjvm.rts.Pap" "ofN" "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;" `elem` codes)
  assert "fork window is present"
    (FInvokeStatic "ghcjvm.rts.ForkOps" "fork" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;" `elem` codes)
  assert "take window is present"
    (FInvokeVirtual "ghcjvm.rts.MVar" "take" "(Lghcjvm/rts/Fiber;)I" `elem` codes)
  satMethod <- expectLast "$wprog methods" methods
  assert "sat action tail-calls the reader at its placed entry"
    ([FLdcInt 42, FArrayLoad] `isInfixOf` fmCode satMethod)
  assert "fork over a non-sat local refuses"
    (not (parkedInputShape (mkWorkDoc (binderIdent (localB "other" 5 [liftedR])) []) workIdentity))
  assert "sat capture outside the spine scope refuses"
    (not (parkedInputShape (mkWorkDoc (binderIdent workSatB) [binderIdent (localB "stray" 6 [liftedR])]) workIdentity))
  putStrLn "ModuleParkedInputLowerCheck: $wprog lowering and refusals passed"

-- | Proof-satisfying foreign @emit@ body shared by the miniature
-- callees (the real bodies live in the captured program and the
-- foreign miniatures below).
emitStubBody :: AstExpr
emitStubBody = foreignCase "capi" "ghczuwrapperZC0ZCmainZCMainZCwrite"
  [ AstLitArg (NumberLiteral "int" "1")
  , AstVar (binderIdent (localB "addr" 0 [AstRep "addr"]))
  , AstVar (binderIdent (localB "n" 0 [AstRep "word"]))
  ]
  [intR] voidCon

-- | One foreign-write case over the named operation.
foreignCase :: String -> String -> [AstArg] -> [AstRep] -> AstExpr -> AstExpr
foreignCase conv label args reps altTail = AstCase
  (AstOp (ForeignStatic conv "unsafe" label True) (args ++ [AstVar voidTok]) reps Nothing)
  (localB "wild" 9 reps) (MultiAlt (toInteger (length reps)))
  [AstAlt (DataAlt (if null reps then unitC else soloC))
    (if null reps then [] else [localB "ds" 9 reps]) altTail]

unitTupleGlobal :: AstIdent
unitTupleGlobal = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Tuple")
  "v" "()" Nothing Nothing

unitTupleIdentity :: LM.Identity
unitTupleIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Tuple" "()" "v" Nothing Nothing

mkForeignDoc :: String -> [AstBinder] -> [AstArg] -> String -> [AstRep] -> AstExpr -> AstDoc
mkForeignDoc name formals args label reps altTail = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB name [liftedR]) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] formals (foreignCase "capi" label args reps altTail)
      (Just reps) Nothing

-- | The four captured foreign bodies as miniatures. @emit@ and
-- @c_write@ scrutinize the @capi@ write wrapper; @c_belch@ and
-- @emitReady@ scrutinize @ccall errorBelch2@. The miniatures carry
-- the full deep contracts (result box, externals, STATIC strings),
-- so delegation through 'lowerParkedInputMethods' lowers them fully.
emitForeignDoc, cWriteForeignDoc, cBelchForeignDoc, emitReadyForeignDoc :: AstDoc
emitForeignDoc = mkForeignDoc "emit"
  [localB "addr" 0 [AstRep "addr"], localB "n" 0 [AstRep "word"], localB "void" 0 []]
  [ AstLitArg (NumberLiteral "int" "1")
  , AstVar (binderIdent (localB "addr" 0 [AstRep "addr"]))
  , AstVar (binderIdent (localB "n" 0 [AstRep "word"]))
  ]
  "ghczuwrapperZC0ZCmainZCMainZCwrite" [intR] voidCon
cWriteForeignDoc = mkForeignDoc "c_write"
  [localB "ds" 0 [intR], localB "ds1" 0 [AstRep "addr"], localB "ds2" 0 [AstRep "word"], localB "void" 0 []]
  [ AstVar (binderIdent (localB "ds" 0 [intR]))
  , AstVar (binderIdent (localB "ds1" 0 [AstRep "addr"]))
  , AstVar (binderIdent (localB "ds2" 0 [AstRep "word"]))
  ]
  "ghczuwrapperZC0ZCmainZCMainZCwrite" [intR] cWriteBoxTail
cBelchForeignDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_belch" [liftedR]) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "ds" 0 [AstRep "addr"], localB "ds1" 0 [AstRep "addr"], localB "void" 0 []]
      (foreignCase "ccall" "errorBelch2"
        [ AstVar (binderIdent (localB "ds" 0 [AstRep "addr"]))
        , AstVar (binderIdent (localB "ds1" 0 [AstRep "addr"]))
        ] []
        (AstCon soloC [AstVar unitTupleGlobal] []))
      (Just [liftedR]) Nothing

-- | The captured @c_write@ result tail: box the @int#@ lane into
-- @I#@ through a lifted local and return it lifted.
cWriteBoxTail :: AstExpr
cWriteBoxTail =
  AstLet False [AstBind satW (AstConRhs "dont-care" intCon [AstVar resW] Nothing)]
    (AstCon soloC [AstVar (binderIdent satW)] [])
  where
    resW = binderIdent (localB "ds" 9 [intR])
    satW = localB "w" 9 [liftedR]

-- | The source @I#@ declaration the @c_write@ box re-derives.
intTycon :: AstIdent
intTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "t" "Int" Nothing Nothing

intCtorIdentity :: LM.Identity
intCtorIdentity = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

cWriteDocFull :: AstDoc
cWriteDocFull = cWriteForeignDoc
  { astConstructors = [AstConstructor intCon intTycon 1 1 (FieldReps [intR])]
  , astTycons = [AstTycon intTycon [(intCon, 1)]]
  }

cWriteReqFull :: ModuleRequest
cWriteReqFull = (foreignReq cWriteIdentity 51 4 ["int", "addr", "word", "void"] ["int"] [])
  { mrConstructors = [LM.Constructor intCtorIdentity 1 ["int"]] }

cBelchDocFull :: AstDoc
cBelchDocFull = cBelchForeignDoc
  { astExternals = [AstExternal unitTupleGlobal 0 "constructor" "con-worker" (Just [liftedR]) Nothing] }

cBelchReqFull :: ModuleRequest
cBelchReqFull = (foreignReq cBelchIdentity 52 3 ["addr", "addr", "void"] ["lifted"] [unitTupleIdentity])
  { mrStatics = [LM.StaticEntry unitTupleIdentity "static"] }

-- | The captured @emitReady@ strings: two DISTINCT source STATIC
-- string globals (format first, message second).
emitReadyFmt, emitReadyMsg :: AstIdent
emitReadyFmt = binderIdent (topB "fmt" [AstRep "addr"])
emitReadyMsg = binderIdent (topB "msg" [AstRep "addr"])

emitReadyFmtIdentity, emitReadyMsgIdentity :: LM.Identity
emitReadyFmtIdentity = LM.Identity "binding" unit modul "fmt" "v" Nothing Nothing
emitReadyMsgIdentity = LM.Identity "binding" unit modul "msg" "v" Nothing Nothing

emitReadyForeignDoc = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "emitReady" [liftedR]) rhs]
  , AstString (topB "fmt" [AstRep "addr"]) "%s"
  , AstString (topB "msg" [AstRep "addr"]) "RDY"
  ] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
      (foreignCase "ccall" "errorBelch2" [AstVar emitReadyFmt, AstVar emitReadyMsg] [] voidCon)
      (Just []) Nothing

emitWIdentity, cWriteIdentity, cBelchIdentity, emitReadyIdentity :: LM.Identity
emitWIdentity = LM.Identity "binding" unit modul "emit" "v" Nothing Nothing
cWriteIdentity = LM.Identity "binding" unit modul "c_write" "v" Nothing Nothing
cBelchIdentity = LM.Identity "binding" unit modul "c_belch" "v" Nothing Nothing
emitReadyIdentity = LM.Identity "binding" unit modul "emitReady" "v" Nothing Nothing

emitReadyReqFull :: ModuleRequest
emitReadyReqFull = (foreignReq emitReadyIdentity 53 1 ["void"] [] [emitReadyFmtIdentity, emitReadyMsgIdentity])
  { mrStatics =
      [ LM.StaticEntry emitReadyFmtIdentity "addr"
      , LM.StaticEntry emitReadyMsgIdentity "addr"
      ] }

foreignReq :: LM.Identity -> Integer -> Int -> [String] -> [String] -> [LM.Identity] -> ModuleRequest
foreignReq ident label arity spells result refs = ModuleRequest
  { mrUnit = unit
  , mrModule = modul
  , mrDocHash = "parksynth"
  , mrSrcHash = "parksynth"
  , mrBlockEntries = []
  , mrProgramEntry = Nothing
  , mrImports = []
  , mrStatics = []
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = [row]
  , mrInventory = [ident]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }
  where
    row = ModuleBinding ident LM.KindFunction (Just label) (Just (toInteger arity))
      (Just spells) (Just result) Nothing Nothing refs Nothing Nothing

foreignAlt :: LM.Identity -> Integer -> Int -> [String] -> [String] -> [LM.Identity] -> RefBodyAlt
foreignAlt ident label arity spells result refs = RefBodyAlt ident label Function
  arity (fromInteger label) refs [] spells result

checkForeign :: IO ()
checkForeign = do
  assert "emit shape admits" (parkedInputShape emitForeignDoc emitWIdentity)
  assert "c_write shape admits" (parkedInputShape cWriteForeignDoc cWriteIdentity)
  assert "c_belch shape admits" (parkedInputShape cBelchForeignDoc cBelchIdentity)
  assert "emitReady shape admits" (parkedInputShape emitReadyForeignDoc emitReadyIdentity)
  assert "lifted-formal emit refuses"
    (not (parkedInputShape liftEmitForeignDoc emitWIdentity))
  emitMethods <- right "emit delegation lowering"
    (lowerParkedInputMethods emitForeignDoc
      (foreignReq emitWIdentity 50 3 ["addr", "word", "void"] ["int"] [])
      (foreignAlt emitWIdentity 50 3 ["addr", "word", "void"] ["int"] []))
  case emitMethods of
    [m] -> do
      assert "emit leaf carries the request hashes and descriptor"
        (fmOwner m == "hs/parksynth/ParkMini" && fmDocHash m == "parksynth"
          && fmSrcHash m == "parksynth" && fmDescriptor m == "(Lghcjvm/rts/Fiber;)I"
          && fmName m == "b50")
      assert "emit replays the synchronous unsafe FdWrite leg and drops the count"
        ([ FLdcLong 1, FLoadRef 2, FLoadWord 3
         , FInvokeStatic "ghcjvm.rts.FdWrite" "write" "(JLjava/lang/Object;J)J"
         , FPop2, FLdcInt 2, FIReturn
         ] `isInfixOf` fmCode m)
    _ -> fail "emit did not lower to exactly one leaf"
  cWriteMethods <- right "c_write delegation lowering"
    (lowerParkedInputMethods cWriteDocFull cWriteReqFull
      (foreignAlt cWriteIdentity 51 4 ["int", "addr", "word", "void"] ["int"] []))
  case cWriteMethods of
    [m] -> do
      assert "c_write lowers to one boxing leaf" (fmName m == "b51")
      assert "c_write boxes through the established Con$W1 window with charge"
        ([ FNew "ghcjvm.rts.Con$W1", FDup
         , FLoadRef 0, FGetField "hs/parksynth/ParkMini" "cons" "[Lghcjvm/rts/Info;"
         , FLdcInt 0, FArrayLoad
         ] `isInfixOf` fmCode m
          && FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
            `elem` fmCode m)
    _ -> fail "c_write did not lower to exactly one leaf"
  cBelchMethods <- right "c_belch delegation lowering"
    (lowerParkedInputMethods cBelchDocFull cBelchReqFull
      (foreignAlt cBelchIdentity 52 3 ["addr", "addr", "void"] ["lifted"] [unitTupleIdentity]))
  case cBelchMethods of
    [m] -> do
      assert "c_belch lowers to one publishing leaf" (fmName m == "b52")
      assert "c_belch replays the frozen belch leg and publishes the worker"
        ([ FLoadRef 1, FLoadRef 2, FLoadRef 3
         , FInvokeStatic "ghcjvm.rts.ErrorBelchOps" "errorBelch2"
             "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"
         ] `isInfixOf` fmCode m
          && [ FLoadRef 0, FGetField "hs/parksynth/ParkMini" "statics" "[Ljava/lang/Object;"
             , FLdcInt 0, FArrayLoad, FArrayStore
             ] `isInfixOf` fmCode m)
    _ -> fail "c_belch did not lower to exactly one leaf"
  emitReadyMethods <- right "emitReady delegation lowering"
    (lowerParkedInputMethods emitReadyForeignDoc emitReadyReqFull
      (foreignAlt emitReadyIdentity 53 1 ["void"] [] [emitReadyFmtIdentity, emitReadyMsgIdentity]))
  case emitReadyMethods of
    [m] -> do
      assert "emitReady lowers to one void leaf over the two string globals" (fmName m == "b53")
      assert "emitReady replays the belch leg with the running fiber first"
        ([ FLoadRef 1
         , FLoadRef 0, FGetField "hs/parksynth/ParkMini" "statics" "[Ljava/lang/Object;"
         , FLdcInt 0, FArrayLoad
         , FLoadRef 0, FGetField "hs/parksynth/ParkMini" "statics" "[Ljava/lang/Object;"
         , FLdcInt 1, FArrayLoad
         , FInvokeStatic "ghcjvm.rts.ErrorBelchOps" "errorBelch2"
             "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"
         , FLdcInt 2, FIReturn
         ] `isInfixOf` fmCode m)
    _ -> fail "emitReady did not lower to exactly one leaf"
  putStrLn "ModuleParkedInputLowerCheck: foreign bodies delegate to the verified RTS legs"
  where
    -- One address formal replaced by a lifted formal: outside the
    -- captured contract, so the shape refuses.
    liftEmitForeignDoc = mkForeignDoc "emit"
      [localB "addr" 0 [liftedR], localB "n" 0 [AstRep "word"], localB "void" 0 []]
      [ AstLitArg (NumberLiteral "int" "1")
      , AstVar (binderIdent (localB "addr" 0 [liftedR]))
      , AstVar (binderIdent (localB "n" 0 [AstRep "word"]))
      ]
      "ghczuwrapperZC0ZCmainZCMainZCwrite" [intR] voidCon

-- | The captured parked program proves the survey: the seven code
-- bindings engage the parked family with the exact miniature layouts,
-- while the already-carried entry bindings stay outside it. Lowering
-- without a request placement row fails closed on the placement
-- gate, proving the gate engages on real input.
checkCaptured :: FilePath -> IO ()
checkCaptured path = do
  raw <- readFile path
  value <- right "captured parked JSON" (parseJson raw)
  doc <- right "captured parked JSTG" (readAstDoc value)
  let cap name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing
      capMain modName name = LM.Identity "binding" "main" modName name "v" Nothing Nothing
      bareReq = ModuleRequest "main" "Main" "captured" "captured" [] Nothing [] [] [] [] [] [] [] [] [] []
      bareAlt ident = RefBodyAlt ident 0 Function 0 0 [] [] [] []
  assert "awaitPark admits captured" (parkedInputShape doc (cap "awaitPark"))
  assert "readerChild admits captured" (parkedInputShape doc (cap "readerChild"))
  assert "$wprog admits captured" (parkedInputShape doc (cap "$wprog"))
  assert "emit admits captured" (parkedInputShape doc (cap "emit"))
  assert "c_write admits captured" (parkedInputShape doc (cap "c_write"))
  assert "c_belch admits captured" (parkedInputShape doc (cap "c_belch"))
  assert "emitReady admits captured" (parkedInputShape doc (cap "emitReady"))
  assert "prog stays outside the parked family" (not (parkedInputShape doc (cap "prog")))
  assert "main stays outside the parked family" (not (parkedInputShape doc (cap "main")))
  assert "main1 stays outside the parked family" (not (parkedInputShape doc (cap "main1")))
  assert ":Main.main stays outside the parked family"
    (not (parkedInputShape doc (capMain ":Main" "main")))
  awaitLayout <- right "captured awaitPark layout" (parkedResumeLayout doc (cap "awaitPark"))
  assert "captured awaitPark layout matches the miniature" (awaitLayout == [(1, 1, 0), (1, 1, 0)])
  readerLayout <- right "captured readerChild layout" (parkedResumeLayout doc (cap "readerChild"))
  assert "captured readerChild layout matches the miniature"
    (readerLayout == [(0, 1, 0), (0, 1, 0), (0, 0, 0)])
  workLayout <- right "captured $wprog layout" (parkedResumeLayout doc (cap "$wprog"))
  assert "captured $wprog layout matches the miniature"
    (workLayout == [(1, 0, 0), (1, 1, 0), (1, 1, 0), (0, 1, 0), (0, 1, 0), (1, 0, 0)])
  -- Scopes are base-parameterized but slot-geometry is
  -- base-independent: the captured binders carry the same rep
  -- sequences as the miniatures (awaitPark tid/unlifted plus the
  -- triple-int site binders and int lanes; readerChild VOID sites;
  -- $wprog unlifted/lifted sites), so the stated bases below pin
  -- only the info labels while every slot matches the miniature
  -- hand-derivation.
  awaitScopesC <- right "captured awaitPark scopes" (parkedSpineScopes doc (cap "awaitPark") 60)
  assert "captured awaitPark scopes match the miniature slots at base 60"
    (awaitScopesC ==
      [ SpineMethodScope (cap "awaitPark") (MethodInfo 61 ReturnPoint "b61" 1 0 1 0 1 False)
          1 [2, 17] [2] [SpineRef 17]
      , SpineMethodScope (cap "awaitPark") (MethodInfo 62 ReturnPoint "b62" 1 0 1 0 1 False)
          1 [2] [2] []
      ])
  readerScopesC <- right "captured readerChild scopes" (parkedSpineScopes doc (cap "readerChild") 70)
  assert "captured readerChild scopes match the miniature slots at base 70"
    (readerScopesC ==
      [ SpineMethodScope (cap "readerChild") (MethodInfo 71 ReturnPoint "b71" 0 0 0 0 1 False)
          1 [2] [2] []
      , SpineMethodScope (cap "readerChild") (MethodInfo 72 ReturnPoint "b72" 0 0 0 0 1 False)
          1 [2] [2] []
      , SpineMethodScope (cap "readerChild") (MethodInfo 73 ReturnPoint "b73" 0 0 0 0 0 False)
          0 [] [] []
      ])
  workScopesC <- right "captured $wprog scopes" (parkedSpineScopes doc (cap "$wprog") 80)
  assert "captured $wprog scopes match the miniature slots at base 80"
    (workScopesC ==
      [ SpineMethodScope (cap "$wprog") (MethodInfo 81 ReturnPoint "b81" 1 0 1 0 0 False)
          0 [3, 4, 6] [] [SpineRef 3]
      , SpineMethodScope (cap "$wprog") (MethodInfo 82 ReturnPoint "b82" 1 0 1 0 1 False)
          1 [3, 4, 6] [3] [SpineRef 4]
      , SpineMethodScope (cap "$wprog") (MethodInfo 83 ReturnPoint "b83" 1 0 1 0 1 False)
          1 [3, 6] [3] [SpineRef 6]
      , SpineMethodScope (cap "$wprog") (MethodInfo 84 ReturnPoint "b84" 0 0 0 0 1 False)
          1 [3] [3] []
      , SpineMethodScope (cap "$wprog") (MethodInfo 85 ReturnPoint "b85" 0 0 0 0 1 False)
          1 [3] [3] []
      , SpineMethodScope (cap "$wprog") (MethodInfo 86 ReturnPoint "b86" 1 0 1 0 0 False)
          0 [] [] []
      ])
  awaitRowsC <- right "captured awaitPark private rows" (parkedPrivateFunctionRows doc (cap "awaitPark") 60)
  assert "captured awaitPark carries no private rows" (awaitRowsC == [])
  readerRowsC <- right "captured readerChild private rows" (parkedPrivateFunctionRows doc (cap "readerChild") 70)
  assert "captured readerChild carries no private rows" (readerRowsC == [])
  -- The captured $wprog sat is the source-local @$wprog_sat@
  -- closure capturing exactly the new MVar# (@ipv1@); the row pins
  -- the placed action label 87 with the reader's @int#@ contract.
  workRowsC <- right "captured $wprog private rows" (parkedPrivateFunctionRows doc (cap "$wprog") 80)
  assert "captured $wprog carries its single source-proven sat row"
    (workRowsC ==
      [ LocalFunctionInfo (cap "$wprog")
        (AstIdent BindingEntity Nothing Nothing "v" "$wprog_sat" Nothing (Just 0))
        [LocalFunctionCaseAlternative 0, LocalFunctionLetBody]
        87 87 1 [] ["int"]
        [AstIdent BindingEntity Nothing Nothing "v" "ipv1" Nothing (Just 0)]
        [LocalFunctionCapture
          (AstIdent BindingEntity Nothing Nothing "v" "ipv1" Nothing (Just 0))
          [AstIdent BindingEntity Nothing Nothing "v" "ipv1" Nothing (Just 0)]]
        [LexicalCapture
          (AstIdent BindingEntity Nothing Nothing "v" "ipv1" Nothing (Just 0)) [AstRep "unlifted"]]
        0 1
      ])
  case lowerParkedInputMethods doc bareReq (bareAlt (cap "readerChild")) of
    Left got -> assert "unplaced lowering refuses"
      (got == "parked binding placement is not a unique request row")
    Right _ -> fail "unplaced lowering unexpectedly admitted"
  putStrLn "ModuleParkedInputLowerCheck: captured parked AST survey and layout passed"
