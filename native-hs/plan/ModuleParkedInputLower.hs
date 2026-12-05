-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Parked-input lowering slice: bounded source-derived JVM methods for
-- the captured parked program (@jstg\/Main.jstg.json@, sha256
-- @5b6a4e0b27fe9e1ca3a88d889a68a24f9e2ee7e057ef5286088248d9ff27@).
--
-- Seven code bindings are parked: @awaitPark@ (the @threadStatus#@
-- poll loop), @readerChild@ (the @waitRead#@\/sibling-call\/@putMVar#@
-- chain), @$wprog@ (the @newMVar#@\/sat\/@fork#@\/@awaitPark@\/
-- @emitReady@\/@takeMVar#@ spine), and the foreign-write bodies
-- (@emit@, @c_write@, @c_belch@, @emitReady@). The established lanes
-- decline every one of them; see the per-binding survey in
-- @ModuleParkedInputLowerCheck@.
--
-- Canonical seam, mirroring @lowerRefCaseMethods@
-- (@ModuleRefCaseLower.hs:487@):
--
-- > lowerParkedInputMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
--
-- Placement is consumed from the passed alternative
-- (@rbaLabel@\/@rbaInfoIndex@\/@rbaArgSpells@\/@rbaResultReps@\/
-- @rbaRefs@\/@rbaCaptures@) and the document\/source hashes from the
-- request (@mrDocHash@\/@mrSrcHash@); @rbaLabel@\/@rbaInfoIndex@ are
-- verified against the request binding row (the module-global
-- allocation the producer assembles) the way @lowerRefCaseMethods@
-- guards with @sourceLabel@, and resume labels must run consecutively
-- from the entry label. Anything fabricated refuses here, never emits.
-- Note the request carries no @rbaResumes@ field on plain
-- @RefBodyAlt@: suspension claims arrive as @RefCaseBodyAlt@ and are
-- consumed through @bodyAltResumes@, exactly as the REF case lane does.
--
-- Real versus refused, per binding:
--
-- * @readerChild@ and @$wprog@ lower fully: the @waitRead#@ transfer
--   mirrors @FdWaitFamily.emitWaitBlocking@
--   (@jvm\/compiler\/src\/ghcjvm\/compiler\/FdWaitFamily.java:89-150@),
--   the @yield#@ transfer mirrors @ConcurrencyFamily.emitYieldBlocking@
--   (@ConcurrencyFamily.java:73-99@), MVar\/fork transfers reuse the
--   @ModuleRuntimeMVar@ builders read-only, sibling calls reuse the
--   direct owned-function shape of @ModuleRefCaseLower.callCode@
--   (@ModuleRefCaseLower.hs:672-683@: bank actuals, @f.next@ to the
--   callee entry, @CONTINUE@), and the @$wprog@ sat capture reuses
--   @ModuleSchedSat.satCaptureOps@ read-only.
-- * @awaitPark@ lowers end to end: the entry performs the
--   synchronous @ThreadOps.status@ snapshot and hands the array to
--   the first resume through the reference bank; the first resume
--   unpacks the lanes with the approved @FArrayLoadInt@ (@iaload@)
--   carrier and branches to the void hit or the yield resume; the
--   yield resume re-enters through a sibling self call.
-- * Roles are body proofs, never fixture spellings: every caller and
--   the route guard resolve a callee by running its shape proof
--   ('parkedProves'), and the checks prove a renamed program still
--   resolves while a same-named wrong body refuses.
-- * The four foreign bodies delegate to 'lowerParkedForeignMethods'
--   (@ModuleParkedInputForeign.hs@, retained author): straight-line
--   leaves against the verified @FdWrite.write@ and
--   @ErrorBelchOps.errorBelch2@ legs, selected by body proof;
--   anything else refuses parked-prefixed.
--
-- Shared-wiring note (NOT applied here): the owner adds
-- @assembleParkedAlt@ (building @RefBodyAlt@\/@RefCaseBodyAlt@ with
-- the resume contracts in 'parkedResumeLayout'), guards
-- @assemblePlanned@ with @parkedInputShape@ just before the
-- @caseShape@ fallback, and dispatches both envelope lowering sites
-- to 'lowerParkedInputMethods'. See the reply patch text.
module ModuleParkedInputLower
  ( parkedInputShape
  , parkedResumeLayout
  , parkedMethodInfos
  , parkedBlockLayout
  , parkedPrivateCount
  , parkedPrivateFunctionRow
  , parkedPrivateFunctionRows
  , checkParkedPrivateFunctionRow
  , parkedSpineScopes
  , parkedRefBinders
  , parkedLiveAfter
  , parkedSpineArraySlot
  , lowerParkedInputMethods
  , parkedYieldOps
  , parkedWaitReadOps
  , parkedOwnCallOps
  , parkedIntReturnOps
  , parkedFormalSpell
  , repWidths
  , binderWidth
  , bindersWidth
  , widthSlotEnv
  , awaitStatusCallOps
  , proposedParkedAdmission
  ) where

import Control.Monad (unless)
import Data.Either (isRight)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)
import ModuleGlobalRefs (caseGlobalRefs)
import ModuleRefTailLower (voidPrimIdentity)
import ModuleRequest
import ModuleParkedInputForeign
  (lowerParkedForeignMethods, parkedForeignShape, parkedFormalSpell, repWidths, binderWidth, bindersWidth,
   widthSlotEnv)
import ModuleRuntimeMVar (forkOps, mvarAllocOps, mvarPutOps, mvarTakeOps)
import ModuleSchedSat (SatCapture (..), SatCaptureSite (..), satCaptureOps)
import ModuleLocalFunctionInfo (LocalFunctionInfo (..))
import ModuleLexicalThunkPlan
  (LexicalCapture (..), LocalFunctionCapture (..), LocalFunctionPathStep (..))

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. Word-lane membership probes ride a prebuilt key set
-- ('wordSetOf') instead of per-element linear scans; per-site
-- continuation frees are probed through prebuilt key sets;
-- order-preserving dedup rides keyed 'ordNubIdent'; statics-slot
-- resolution rides a prebuilt 'Map' index instead of 'elemIndex'
-- scans. 'AstIdent' carries no 'Ord' instance, so all keys ride the
-- exact 'AstIdentKey' tuple.

-- | Total 'AstIdent' key: every compared field, so key equality
-- coincides with 'AstIdent' equality
-- (See Note [B3 Plan Fp Mod Perf]).
type AstIdentKey = (Int, Maybe String, Maybe String, String, String, Maybe String, Maybe Integer)

-- | Exact identity key for one source identity
-- (See Note [B3 Plan Fp Mod Perf]).
astIdentKey :: AstIdent -> AstIdentKey
astIdentKey i =
  ( entityCode (identEntity i), identUnit i, identModule i
  , identNamespace i, identName i, identParent i, identOrdinal i
  )
  where
    entityCode BindingEntity = 0
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

-- | Keyed order-preserving dedup, exact 'nub' output for a key that
-- is injective on the element equality
-- (See Note [B3 Plan Fp Mod Perf]).
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) =
      let k = keyOf x
      in if k `Set.member` seen
        then go seen xs
        else x : go (Set.insert k seen) xs

-- | Order-preserving dedup over source identities: @O(N log N)@,
-- exact 'nub' output (See Note [B3 Plan Fp Mod Perf]).
ordNubIdent :: [AstIdent] -> [AstIdent]
ordNubIdent = ordNubOn astIdentKey

-- | Order-preserving dedup over ordered slot lists: @O(N log N)@,
-- exact 'nub' output (See Note [B3 Plan Fp Mod Perf]).
ordNub :: Ord a => [a] -> [a]
ordNub = ordNubOn id

-- | Prebuilt word-lane key set for @O(log N)@ membership probes
-- (See Note [B3 Plan Fp Mod Perf]).
wordSetOf :: [AstIdent] -> Set.Set AstIdentKey
wordSetOf = Set.fromList . map astIdentKey

-- | Mechanical owner of emitted methods, mirroring the established
-- @hs\/\<unit\>\/\<module slash\>@ identity.
parkedOwner :: AstDoc -> String
parkedOwner doc = "hs/" ++ astUnit doc ++ "/"
  ++ map (\c -> if c == '.' then '/' else c) (astModule doc)

-- | The single method descriptor every parked method carries.
parkedDescriptor :: String
parkedDescriptor = "(Lghcjvm/rts/Fiber;)I"

fiber :: String
fiber = "ghcjvm.rts.Fiber"

continueResume :: String
continueResume = "ghcjvm.rts.ContinueResume"

fdWaitOps :: String
fdWaitOps = "ghcjvm.rts.FdWaitOps"

threadOps :: String
threadOps = "ghcjvm.rts.ThreadOps"

-- | Source identity of a global binding, mirroring @key@
-- (@ModuleRefCaseLower.hs:42@). Locals (no unit\/module) never
-- classify, so a local can never masquerade as a callee or capture.
parkedKey :: AstIdent -> Maybe LM.Identity
parkedKey (AstIdent BindingEntity (Just u) (Just m) "v" n p o)
  | not (null u), not (null m), not (null n)
  , maybe True (\x -> x >= 0 && x <= 2147483647) o =
      Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
parkedKey _ = Nothing

-- | Constructor\/tycon provenance check, mirroring @canonical@
-- (@ModuleRefCaseLower.hs:130@): name and entity plus the exact
-- @ghc-internal@\/@GHC.Internal.Types@ home.
parkedCanonical :: Entity -> String -> AstIdent -> Bool
parkedCanonical entity name i = identEntity i == entity && identName i == name
  && identUnit i == Just "ghc-internal" && identModule i == Just "GHC.Internal.Types"
  && identNamespace i == (if entity == ConstructorEntity then "d" else "t")
  && identParent i == Nothing && identOrdinal i == Nothing

-- | The zero-width state token, mirroring @schedVoidToken@
-- (@ModuleRefCaseLower.hs:1122@). It is never a local slot and never
-- a reachability edge.
parkedVoid :: AstIdent
parkedVoid = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing

-- | The unique source binding, mirroring @source@
-- (@ModuleRefCaseLower.hs:49@).
parkedSource :: AstDoc -> LM.Identity -> Maybe (AstBinder, AstRhs)
parkedSource doc ident = case
  [(b, r) | AstBindGroup _ binds <- astItems doc, AstBind b r <- binds,
            parkedKey (binderIdent b) == Just ident] of
  [found] -> Just found
  _ -> Nothing

-- | Body-proof role resolution: a callee is whatever source binding
-- proves the role shape, never the spelling of its name. Each call
-- site runs the corresponding shape proof against the applied ident
-- and keeps the ident unchanged on success, so callers, facts and the
-- route guard cannot depend on fixture spelling. Binding names appear
-- in diagnostics only; a consistently renamed program still resolves.
parkedProves :: (AstDoc -> LM.Identity -> Either String a) -> AstDoc -> AstIdent -> Bool
parkedProves prove doc fun = case parkedKey fun of
  Just key -> isRight (prove doc key)
  Nothing -> False

isVoidBinder, isLiftedBinder, isUnliftedBinder, isIntBinder :: AstBinder -> Bool
isVoidBinder b = binderReps b == []
isLiftedBinder b = binderReps b == [AstRep "lifted"]
isUnliftedBinder b = binderReps b == [AstRep "unlifted"]
isIntBinder b = binderReps b == [AstRep "int"]

-- | A void unboxed return: @Con (# #) [] []@ with the proven layout.
checkVoidCon :: AstExpr -> String -> Either String ()
checkVoidCon expr what = case expr of
  AstCon con [] [] | parkedCanonical ConstructorEntity "(##)" con -> Right ()
  _ -> Left what

-- | One suspension site of a parked skeleton: the binders the site
-- binds (case binder first, then alternative fields) plus the
-- continuation expression the resume continues with.
data ParkedSite = ParkedSite
  { psBinders :: [AstBinder]
  , psCont :: AstExpr
  } deriving (Eq, Show)

data AwaitParkFacts = AwaitParkFacts
  { apTid :: AstIdent
  , apLanes :: [AstIdent]
  , apSelf :: AstIdent
  , apSites :: [ParkedSite]
  } deriving (Eq, Show)

-- | The exact captured @awaitPark@ skeleton: @case threadStatus# tid
-- void# of (# s, st, _, _ #) -> case st of 3# -> (# #); _ -> case
-- yield# void# of s2 -> awaitPark tid s2@. Binder names stay free;
-- primop names, arities, constructor provenance, alternative classes
-- and the self-recursion target are pinned.
checkAwaitPark :: AstDoc -> LM.Identity -> Either String AwaitParkFacts
checkAwaitPark doc ident = do
  (_, rhs) <- maybe (Left "parked awaitPark binding is absent from source")
    Right (parkedSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _ -> do
      unless (update == "reentrant")
        (Left "parked awaitPark closure is not reentrant")
      tid <- case args of
        [t, v] | isUnliftedBinder t, isVoidBinder v -> Right (binderIdent t)
        _ -> Left "parked awaitPark formals are not one unlifted ThreadId# plus VOID"
      case body of
        AstCase (AstOp (PrimOp "threadStatus#") [AstVar tidArg, AstVar tok]
          [AstRep "int", AstRep "int", AstRep "int"] _) dsCase (MultiAlt 3)
          [AstAlt (DataAlt con) [l1, l2, l3] inner]
          | tidArg == tid, tok == parkedVoid
          , parkedCanonical ConstructorEntity "(#,,#)" con
          , all isIntBinder [l1, l2, l3] -> do
            (stBinder, onHit, onMiss) <- case inner of
              AstCase (AstApp st []) wild (PrimAlt (AstRep "int"))
                [AstAlt DefaultAlt [] miss, AstAlt (LitAlt (NumberLiteral "int" "3")) [] hit]
                | st == binderIdent l1, isIntBinder wild -> Right (wild, hit, miss)
              _ -> Left "parked awaitPark status case is not a literal Int# case"
            checkVoidCon onHit "parked awaitPark success branch is not a void unboxed return"
            self <- case onMiss of
              AstCase (AstOp (PrimOp "yield#") [AstVar tokY] [] _) _ (MultiAlt 0)
                [AstAlt (DataAlt ycon) [] altTail]
                | tokY == parkedVoid, parkedCanonical ConstructorEntity "(##)" ycon ->
                  case altTail of
                    AstApp fun [AstVar tidArg2, AstVar tok2]
                      | tok2 == parkedVoid, tidArg2 == tid -> Right fun
                    _ -> Left "parked awaitPark back edge is not a self tail call"
              _ -> Left "parked awaitPark miss branch is not a yield# suspension"
            unless (parkedKey self == Just ident)
              (Left "parked awaitPark back edge targets another binding")
            Right (AwaitParkFacts tid [binderIdent l1, binderIdent l2, binderIdent l3]
              self [ParkedSite [dsCase, l1, l2, l3] inner, ParkedSite [stBinder] onMiss])
        _ -> Left "parked awaitPark scrutinee is not threadStatus# over the state token"
    _ -> Left "parked awaitPark binding is not a closure"

data ReaderChildFacts = ReaderChildFacts
  { rcDone :: AstIdent
  , rcFdLit :: AstLiteral
  , rcAddrArg :: AstIdent
  , rcWidthLit :: AstLiteral
  , rcValueArg :: AstIdent
  , rcResultLit :: AstLiteral
  , rcSites :: [ParkedSite]
  , rcEmit :: AstIdent
  } deriving (Eq, Show)

-- | The exact captured @readerChild@ skeleton: @case waitRead# 0#
-- void# of s1 -> case emit lvl1 10# void# of s2 -> case putMVar# done
-- lvl void# of s3 -> MkSolo# 0#@. The @putMVar#@ value is the source
-- @lvl@ global (never the @()@ worker the scheduling spine demands),
-- which is why the sched lane cannot carry this chain
-- (@ModuleSchedSeq.hs: classifyPrimop putMVar# arm@).
checkReaderChild :: AstDoc -> LM.Identity -> Either String ReaderChildFacts
checkReaderChild doc ident = do
  (_, rhs) <- maybe (Left "parked readerChild binding is absent from source")
    Right (parkedSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _ -> do
      unless (update == "reentrant")
        (Left "parked readerChild closure is not reentrant")
      done <- case args of
        [d, v] | isUnliftedBinder d, isVoidBinder v -> Right (binderIdent d)
        _ -> Left "parked readerChild formals are not one unlifted MVar# plus VOID"
      case body of
        AstCase (AstOp (PrimOp "waitRead#") [AstLitArg fdLit, AstVar tokW] [] _)
          s1 (MultiAlt 0) [AstAlt (DataAlt wcon) [] afterWait]
          | tokW == parkedVoid, parkedCanonical ConstructorEntity "(##)" wcon
          , isVoidBinder s1 -> case afterWait of
            AstCase (AstApp emitFun [AstVar addrArg, AstLitArg widthLit, AstVar tokE])
              s2 (MultiAlt 0) [AstAlt (DataAlt econ) [] afterEmit]
              | tokE == parkedVoid, parkedProves checkEmit doc emitFun
              , parkedCanonical ConstructorEntity "(##)" econ, isVoidBinder s2 -> case afterEmit of
                AstCase (AstOp (PrimOp "putMVar#") [AstVar mvarArg, AstVar valArg, AstVar tokP] [] _)
                  s3 (MultiAlt 0) [AstAlt (DataAlt pcon) [] altTail]
                  | tokP == parkedVoid, mvarArg == done
                  , parkedCanonical ConstructorEntity "(##)" pcon, isVoidBinder s3 ->
                    case altTail of
                      AstCon retCon [AstLitArg resLit] _
                        | parkedCanonical ConstructorEntity "MkSolo#" retCon -> do
                          unless (parkedKey addrArg /= Nothing)
                            (Left "parked readerChild emit address is not a source global")
                          unless (parkedKey valArg /= Nothing)
                            (Left "parked readerChild put value is not a source global")
                          Right (ReaderChildFacts done fdLit addrArg widthLit valArg resLit
                            [ ParkedSite [s1] afterWait
                            , ParkedSite [s2] afterEmit
                            , ParkedSite [s3] altTail
                            ]
                            emitFun)
                      _ -> Left "parked readerChild tail is not an Int# MkSolo# return"
                _ -> Left "parked readerChild put site is not putMVar# over the done MVar#"
            _ -> Left "parked readerChild emit site is not a sibling tail call"
        _ -> Left "parked readerChild scrutinee is not waitRead# over a literal fd"
    _ -> Left "parked readerChild binding is not a closure"

data WorkProgFacts = WorkProgFacts
  { wpMVar :: AstIdent
  , wpSatBinder :: AstIdent
  , wpTid :: AstIdent
  , wpSites :: [ParkedSite]
  , wpReader :: AstIdent
  , wpAwait :: AstIdent
  , wpReady :: AstIdent
  } deriving (Eq, Show)

-- | The exact captured @$wprog@ skeleton: @case newMVar# void# of ds
-- -> MkSolo# ipv1 -> let $sat = \\void -> readerChild ipv1 void# in
-- case fork# sat void# of ds1 -> MkSolo# ipv3 -> case awaitPark ipv3
-- void# of s3 -> (##) -> case emitReady void# of s4 -> (##) -> case
-- takeMVar# ipv1 void# of ds2 -> MkSolo# ipv5 -> (##)@. The sat body
-- is a sibling tail call, not a sub-spine, so @classifySat@
-- (@ModuleSchedSeq.hs@) cannot carry it; the @awaitPark@ scrutinee is
-- a sibling call, so @classifyScrutinee@ refuses it as well.
checkWorkProg :: AstDoc -> LM.Identity -> Either String WorkProgFacts
checkWorkProg doc ident = do
  (_, rhs) <- maybe (Left "parked $wprog binding is absent from source")
    Right (parkedSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _ -> do
      unless (update == "reentrant")
        (Left "parked $wprog closure is not reentrant")
      case args of
        [v] | isVoidBinder v -> Right ()
        _ -> Left "parked $wprog formals are not exactly VOID"
      case body of
        AstCase (AstOp (PrimOp "newMVar#") [AstVar tokN] [AstRep "unlifted"] _)
          ds (MultiAlt 1) [AstAlt (DataAlt ncon) [ipv1] letBody]
          | tokN == parkedVoid, isUnliftedBinder ds, isUnliftedBinder ipv1
          , parkedCanonical ConstructorEntity "MkSolo#" ncon -> case letBody of
            AstLet False [AstBind satBinder satRhs] afterLet -> do
              (satMVar, satReader) <- case satRhs of
                AstClosure sUpdate _ sFree sArgs sBody _ _
                  | sUpdate == "reentrant" -> do
                      -- The sat must denote a lifted heap closure to fork;
                      -- its recorded result reps are incidental (the
                      -- captured frontend records ["int"] here), so the
                      -- binder reps carry the invariant, not type_reps.
                      unless (isLiftedBinder satBinder)
                        (Left "parked $wprog sat action is not a lifted closure")
                      unless (all (== binderIdent ipv1) sFree)
                        (Left "parked $wprog sat action captures outside the spine scope")
                      case sArgs of
                        [sv] | isVoidBinder sv -> case sBody of
                          AstApp readerFun [AstVar mvarArg, AstVar tokS]
                            | tokS == parkedVoid
                            , parkedProves checkReaderChild doc readerFun ->
                              Right (mvarArg, readerFun)
                          _ -> Left "parked $wprog sat body is not a readerChild tail call"
                        _ -> Left "parked $wprog sat closure takes exactly one VOID formal"
                _ -> Left "parked $wprog sat binding is not a reentrant closure"
              unless (satMVar == binderIdent ipv1)
                (Left "parked $wprog sat action captures nothing but the new MVar#")
              case afterLet of
                AstCase (AstOp (PrimOp "fork#") [AstVar actionArg, AstVar tokF] [AstRep "unlifted"] _)
                  ds1 (MultiAlt 1) [AstAlt (DataAlt fcon) [ipv3] afterFork]
                  | tokF == parkedVoid, actionArg == binderIdent satBinder
                  , isUnliftedBinder ds1, isUnliftedBinder ipv3
                  , parkedCanonical ConstructorEntity "MkSolo#" fcon -> case afterFork of
                    AstCase (AstApp awaitFun [AstVar tidArg, AstVar tokA])
                      s3 (MultiAlt 0) [AstAlt (DataAlt acon) [] afterAwait]
                      | tokA == parkedVoid, tidArg == binderIdent ipv3
                      , parkedProves checkAwaitPark doc awaitFun
                      , parkedCanonical ConstructorEntity "(##)" acon, isVoidBinder s3 ->
                        case afterAwait of
                          AstCase (AstApp readyFun [AstVar tokR])
                            s4 (MultiAlt 0) [AstAlt (DataAlt rcon) [] afterReady]
                            | tokR == parkedVoid
                            , parkedProves checkEmitReady doc readyFun
                            , parkedCanonical ConstructorEntity "(##)" rcon
                            , isVoidBinder s4 -> case afterReady of
                              AstCase (AstOp (PrimOp "takeMVar#") [AstVar takeArg, AstVar tokT] [AstRep "lifted"] _)
                                ds2 (MultiAlt 1) [AstAlt (DataAlt tcon) [ipv5] altTail]
                                | tokT == parkedVoid, takeArg == binderIdent ipv1
                                , isLiftedBinder ds2, isLiftedBinder ipv5
                                , parkedCanonical ConstructorEntity "MkSolo#" tcon -> do
                                  checkVoidCon altTail "parked $wprog tail is not a void unboxed return"
                                  Right (WorkProgFacts (binderIdent ipv1)
                                    (binderIdent satBinder) (binderIdent ipv3)
                                    [ ParkedSite [ds, ipv1] letBody
                                    , ParkedSite [satBinder] afterLet
                                    , ParkedSite [ds1, ipv3] afterFork
                                    , ParkedSite [s3] afterAwait
                                    , ParkedSite [s4] afterReady
                                    , ParkedSite [ds2, ipv5] altTail
                                    ]
                                    satReader awaitFun readyFun)
                              _ -> Left "parked $wprog take site is not takeMVar# over the new MVar#"
                          _ -> Left "parked $wprog ready site is not an emitReady tail call"
                    _ -> Left "parked $wprog park site is not an awaitPark tail call"
                _ -> Left "parked $wprog fork site is not fork# over the sat action"
            _ -> Left "parked $wprog spine does not open with exactly one sat let"
        _ -> Left "parked $wprog scrutinee is not newMVar# over the state token"
    _ -> Left "parked $wprog binding is not a closure"

-- | One foreign-write skeleton: reentrant closure, exact formals, one
-- single-alternative case over the named foreign operation. The
-- lowering refuses every one of these (foreign calls are outside the
-- closed vocabulary); the shape exists so the route guard claims
-- exactly the captured bodies and nothing else.
matchForeignBody :: [([AstRep] -> Bool)] -> [AstBinder] -> AstExpr -> Either String ()
matchForeignBody formalContracts args body = do
  unless (length args == length formalContracts
    && and (zipWith (\p b -> p (binderReps b)) formalContracts args))
    (Left "parked foreign formals disagree with the captured contract")
  case body of
    AstCase (AstOp (ForeignStatic _ _ _ True) _ _ _) _ _ [_] -> Right ()
    _ -> Left "parked foreign body is not a single-alternative foreign case"

checkEmit, checkCWrite, checkCBelch, checkEmitReady
  :: AstDoc -> LM.Identity -> Either String ()
checkEmit doc ident = do
  (_, rhs) <- maybe (Left "parked emit binding is absent from source")
    Right (parkedSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _
      | update == "reentrant" -> matchForeignBody
          [(== [AstRep "addr"]), (== [AstRep "word"]), (== [])] args body
    _ -> Left "parked emit binding is not a reentrant closure"
checkCWrite doc ident = do
  (_, rhs) <- maybe (Left "parked c_write binding is absent from source")
    Right (parkedSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _
      | update == "reentrant" -> matchForeignBody
          [(== [AstRep "int"]), (== [AstRep "addr"]), (== [AstRep "word"]), (== [])] args body
    _ -> Left "parked c_write binding is not a reentrant closure"
checkCBelch doc ident = do
  (_, rhs) <- maybe (Left "parked c_belch binding is absent from source")
    Right (parkedSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _
      | update == "reentrant" -> matchForeignBody
          [(== [AstRep "addr"]), (== [AstRep "addr"]), (== [])] args body
    _ -> Left "parked c_belch binding is not a reentrant closure"
checkEmitReady doc ident = do
  (_, rhs) <- maybe (Left "parked emitReady binding is absent from source")
    Right (parkedSource doc ident)
  case rhs of
    AstClosure update _ _ args body _ _
      | update == "reentrant" -> matchForeignBody [(== [])] args body
    _ -> Left "parked emitReady binding is not a reentrant closure"

-- | The parked route guard for @assemblePlanned@: exactly the seven
-- captured code bindings. Established families keep priority by guard
-- position (this guard sits after them, before the @caseShape@
-- fallback, which spuriously admits some parked shapes it cannot
-- lower); the shapes themselves are disjoint from every established
-- vocabulary by construction (threadStatus#\/yield#\/waitRead# and
-- foreign scrutinees never validate through the REF\/sched lanes).
parkedInputShape :: AstDoc -> LM.Identity -> Bool
parkedInputShape doc ident = or
  [ either (const False) (const True) (checkAwaitPark doc ident)
  , either (const False) (const True) (checkReaderChild doc ident)
  , either (const False) (const True) (checkWorkProg doc ident)
  , either (const False) (const True) (checkEmit doc ident)
  , either (const False) (const True) (checkCWrite doc ident)
  , either (const False) (const True) (checkCBelch doc ident)
  , either (const False) (const True) (checkEmitReady doc ident)
  ]

-- | Free LOCAL idents of an expression, mirroring @free@
-- (@ModuleRefCaseLower.hs:136@) plus the let\/primop\/tick cases the
-- parked spines need. Globals (full identity) and the state token
-- are never slots.
parkedFree :: AstExpr -> [AstIdent]
parkedFree expr = case expr of
  AstApp fun args -> parkedLocals (fun : [v | AstVar v <- args])
  AstCon _ args _ -> parkedLocals [v | AstVar v <- args]
  AstOp _ args _ _ -> parkedLocals [v | AstVar v <- args]
  AstLit _ -> []
  AstTick _ inner -> parkedFree inner
  AstCase scrut b _ alts -> parkedFree scrut ++ concatMap (altFree b) alts
  AstLet _ binds body -> concatMap (\(AstBind _ r) -> parkedRhsFree r) binds
    ++ filter (`notElem` [binderIdent b | AstBind b _ <- binds]) (parkedFree body)
  AstLetNoEscape _ binds body -> concatMap (\(AstBind _ r) -> parkedRhsFree r) binds
    ++ filter (`notElem` [binderIdent b | AstBind b _ <- binds]) (parkedFree body)
  where
    parkedLocals vs = ordNubIdent [v | v <- vs, parkedKey v == Nothing, v /= parkedVoid]
    altFree b (AstAlt _ bs r) =
      filter (`notElem` (binderIdent b : map binderIdent bs)) (parkedFree r)
    parkedRhsFree (AstClosure _ _ _ _ body _ _) = parkedFree body
    parkedRhsFree _ = []

-- | Every binder in scope: formals plus all case\/let binders,
-- mirroring @wordLocals@\/@locals@ (@ModuleRefCaseLower.hs:118-129@).
parkedAllBinders :: AstExpr -> [AstBinder]
parkedAllBinders expr = case expr of
  AstCase scrut b _ alts -> b : parkedAllBinders scrut
    ++ concatMap (\(AstAlt _ bs r) -> bs ++ parkedAllBinders r) alts
  AstLet _ binds body -> concatMap (\(AstBind b r) -> b : parkedRhsBinders r) binds
    ++ parkedAllBinders body
  AstLetNoEscape _ binds body -> concatMap (\(AstBind b r) -> b : parkedRhsBinders r) binds
    ++ parkedAllBinders body
  AstTick _ inner -> parkedAllBinders inner
  _ -> []
  where
    parkedRhsBinders (AstClosure _ _ _ args body _ _) = args ++ parkedAllBinders body
    parkedRhsBinders _ = []

-- | Word-lane locals: every @[int]@ or @[word]@ binder in scope.
-- Lifted, address and unlifted values ride the reference lane (the
-- @Con$R1@ read window precedent). The lane classification the
-- caller banking (@parkedOwnCallOps@), the entry loads and the
-- save/restore pushes all share, mirroring @parkedLaneOk@.
parkedWordLaneIds :: [AstBinder] -> AstExpr -> [AstIdent]
parkedWordLaneIds formals body =
  [binderIdent b | b <- formals ++ parkedAllBinders body, isWordLaneBinder b]
  where
    isWordLaneBinder b = isIntBinder b || binderReps b == [AstRep "word"]

-- | Width-aware slot environment: every non-VOID formal then every
-- non-VOID site binder in site order, sharing 'widthSlotEnv' with
-- the foreign leaf lane so long lanes never overlap the next slot.
parkedSlotEnv :: [AstBinder] -> [[AstBinder]] -> Either String [(AstIdent, Int)]
parkedSlotEnv formals siteBinders =
  widthSlotEnv [b | b <- formals ++ concat siteBinders, binderReps b /= []]

-- | Incoming lanes of one resume: one reference lane when any site
-- binder is live, else the VOID extent. Every parked transfer
-- publishes at most one bank value (the snapshot array, the @MVar#@,
-- the Pap, the @ThreadId#@, the taken value); multi-lane products
-- are unpacked from that single value inside the resume, so the
-- incoming count stays one. Int-lane binders never arrive directly
-- from a bank (there is no int-array lane until 'proposedParkedAdmission'
-- lands); only reference lanes bind in emitted resumes today.
parkedIncoming :: [AstBinder] -> Int
parkedIncoming binders
  | any (not . null . binderReps) binders = 1
  | otherwise = 0

-- | Saved lanes per site: locals bound strictly before the site that
-- the continuation still names. The entry saves nothing it did not
-- receive; every later resume restores exactly this set before
-- running the next transfer.
parkedSiteSaves :: [AstBinder] -> [ParkedSite] -> [[AstIdent]]
parkedSiteSaves formals sites =
  zipWith (\taken contSet -> ordNubIdent
    [binderIdent b | b <- formals ++ concat taken
                   , binderReps b /= [], Set.member (astIdentKey (binderIdent b)) contSet])
    (map (`take` map psBinders sites) [0..]) contSets
  where
    -- | Continuation-free key sets, one per site: membership probes
    -- are @O(log N)@ instead of per-binder linear scans
    -- (See Note [B3 Plan Fp Mod Perf]).
    contSets = map (Set.fromList . map astIdentKey . parkedFree . psCont) sites

-- | Source facts shared by layout, infos and lowering: formals, body
-- and suspension sites of whichever parked shape engages.
data ParkedSkeleton = ParkedSkeleton
  { skFormals :: [AstBinder]
  , skBody :: AstExpr
  , skSites :: [ParkedSite]
  , skPrivates :: Int
  } deriving (Eq, Show)

parkedSkeleton :: AstDoc -> LM.Identity -> Either String ParkedSkeleton
parkedSkeleton doc ident = do
  (_, rhs) <- maybe (Left "parked binding is absent from source")
    Right (parkedSource doc ident)
  case rhs of
    AstClosure _ _ _ args body _ _ ->
      case () of
        _ | Right facts <- checkAwaitPark doc ident ->
              Right (ParkedSkeleton args body (apSites facts) 0)
          | Right facts <- checkReaderChild doc ident ->
              Right (ParkedSkeleton args body (rcSites facts) 0)
          | Right facts <- checkWorkProg doc ident ->
              Right (ParkedSkeleton args body (wpSites facts) 1)
          | otherwise -> Left "parked binding matches no parked skeleton"
    _ -> Left "parked binding is not a closure"

-- | Re-derived resume liveness, mirroring @caseResumeLayout@
-- (@ModuleRefCaseLower.hs:211@): one @(incoming, savedR, savedW)@
-- triple per suspension site, in site order.
parkedResumeLayout :: AstDoc -> LM.Identity -> Either String [(Int, Int, Int)]
parkedResumeLayout doc ident = do
  skel <- parkedSkeleton doc ident
  let wordIds = parkedWordLaneIds (skFormals skel) (skBody skel)
      wordSet = wordSetOf wordIds
      saves = parkedSiteSaves (skFormals skel) (skSites skel)
  pure (zipWith (\site saved ->
    ( parkedIncoming (psBinders site)
    , length [v | v <- saved, Set.notMember (astIdentKey v) wordSet]
    , length [v | v <- saved, Set.member (astIdentKey v) wordSet]))
    (skSites skel) saves)

-- | Block layout for the producer: the suspension-site triples, or
-- no blocks for the foreign leaves (which never suspend, so the
-- entry owns its single global). Fails closed when neither lane
-- proves the binding; the lowering re-proves every fact from
-- source, so a mispredicted empty layout refuses there.
parkedBlockLayout :: AstDoc -> LM.Identity -> Either String [(Int, Int, Int)]
parkedBlockLayout doc ident = case parkedResumeLayout doc ident of
  Right found -> Right found
  Left why
    | parkedForeignShape doc ident -> Right []
    | otherwise -> Left why

-- | Private-block count for the producer: the $wprog sat-capture
-- action owns one private FUNCTION global after its resumes; every
-- other parked role owns none. Foreign leaves never reach the
-- skeleton query (they prove no suspension sites), so they count
-- zero here; anything neither lane proves fails closed.
parkedPrivateCount :: AstDoc -> LM.Identity -> Either String Int
parkedPrivateCount doc ident = case parkedSkeleton doc ident of
  Right skel -> Right (skPrivates skel)
  Left why
    | parkedForeignShape doc ident -> Right 0
    | otherwise -> Left why

-- | The source-proven private sat-action row for the Java row-ownership
-- gate, reusing the local-function wire shape with a parked-specific
-- contract (never the lexical lifted-function contract): the @$wprog@
-- sat takes its single erased VOID formal, captures exactly the new
-- MVar#, and returns the reader's @Int#@. Identity, path, label,
-- Info, arity and capture facts come from the 'checkWorkProg' proof
-- and the placed private row; anything else refuses. The row travels
-- the @local_function_infos@ seam so the Java side can exclude the
-- private action method from row ownership; the lexical lifted-only
-- validation never sees it.
parkedPrivateFunctionRow :: AstDoc -> LM.Identity -> Integer -> Either String LocalFunctionInfo
parkedPrivateFunctionRow doc ident base = do
  facts <- checkWorkProg doc ident
  infos <- parkedMethodInfos doc ident base
  actionInfo <- case drop 7 infos of
    (info : _) -> Right info
    _ -> Left "parked private action info is missing from source"
  unless (miKind actionInfo == Function
      && miFormalArity actionInfo == 1
      && miIncomingW actionInfo == 0 && miIncomingR actionInfo == 1
      && miSavedW actionInfo == 0 && miSavedR actionInfo == 0
      && toInteger (miIndex actionInfo) == base + 7
      && miName actionInfo == "b" ++ show (base + 7))
    (Left "parked private action info disagrees with the sat capture contract")
  let mvar = wpMVar facts
      sat = wpSatBinder facts
  unless (isLocalIdent sat && isLocalIdent mvar)
    (Left "parked private action identity is not a local value binding")
  let label = base + 7
  Right (LocalFunctionInfo ident sat
    [LocalFunctionCaseAlternative 0, LocalFunctionLetBody]
    label (fromInteger label) 1 [] ["int"] [mvar]
    [LocalFunctionCapture mvar [mvar]] [LexicalCapture mvar [AstRep "unlifted"]] 0 1)
  where
    isLocalIdent (AstIdent BindingEntity Nothing Nothing "v" name _ (Just ordinal)) =
      not (null name) && ordinal >= 0
    isLocalIdent _ = False

-- | The parked private-function agreement: the supplied row must equal
-- the source-derived sat row exactly. Equality pins owner, identity,
-- path, label, Info, arity, result and capture geometry at once; every
-- forged aspect refuses.
checkParkedPrivateFunctionRow :: AstDoc -> LM.Identity -> Integer -> LocalFunctionInfo -> Either String ()
checkParkedPrivateFunctionRow doc ident base row = do
  expected <- parkedPrivateFunctionRow doc ident base
  unless (row == expected)
    (Left "parked private-function row disagrees with the source-proven sat contract")

-- | The envelope-carried private-function rows for one parked
-- binding: the single source-proven sat-action row for @$wprog@,
-- none for every other parked role. Anything beyond the single
-- proven sat refuses; the envelope assembles exactly this vector
-- (never a producer-attached row), so every envelope path and the
-- CAF ownership join the same source-derived record.
parkedPrivateFunctionRows :: AstDoc -> LM.Identity -> Integer -> Either String [LocalFunctionInfo]
parkedPrivateFunctionRows doc ident base = case parkedPrivateCount doc ident of
  Right 0 -> Right []
  Right 1 -> fmap (:[]) (parkedPrivateFunctionRow doc ident base)
  Right _ -> Left "parked private-function rows beyond the single proven sat are not supported"
  Left why -> Left why

-- | Locals live after one suspension site: free locals of every
-- later continuation, in first-use order. Globals, VOID and the
-- state token never take slots (see 'parkedFree').
parkedLiveAfter :: [ParkedSite] -> Int -> [AstIdent]
parkedLiveAfter sites i =
  ordNubIdent (concatMap (parkedFree . psCont) (drop (i + 1) sites))

-- | First free local past the width-aware parked environment: the
-- slot for the entry-delivered snapshot array the first @awaitPark@
-- resume binds before its info pop. Deterministic in the same binder
-- lists the lowering allocates, so emitter and scope derivation
-- agree on the slot by construction.
parkedSpineArraySlot :: [AstBinder] -> [[AstBinder]] -> Either String Int
parkedSpineArraySlot formals siteBinders =
  fmap (2 +) (bindersWidth [b | b <- formals ++ concat siteBinders, binderReps b /= []])

-- | Source-bound scheduling-spine scopes for the parked resumes of
-- one binding, mirroring 'caseSpineScopes' over the parked proof:
-- one scope per suspension site, carrying the exact placed resume
-- info, the LIFO payload pop locals (reverse source-saved order
-- mapped to source slots) and the ordered incoming bindings (the
-- emitted prologue binds, reference lane only). Saved-word lanes
-- stay outside the payload vector exactly as the emitter pops them
-- through the word stack. The first @awaitPark@ resume binds the
-- entry-delivered snapshot array (its site contributes no live
-- reference, which the guard pins); every other resume declares
-- exactly the emitted site binds. Anything the emitter cannot spell
-- refuses here, so the envelope never declares a scope its methods
-- fail. Foreign leaves prove no skeleton and carry no scopes
-- (the fan-out over all bindings needs the empty vector, never a
-- refusal, exactly like 'requestSpineScopes' outside the
-- sequencing family).
parkedSpineScopes :: AstDoc -> LM.Identity -> Integer -> Either String [SpineMethodScope]
parkedSpineScopes doc ident base
  | parkedForeignShape doc ident = Right []
  | otherwise = do
      skel <- parkedSkeleton doc ident
      layout <- parkedResumeLayout doc ident
      infos <- parkedMethodInfos doc ident base
      env <- parkedSlotEnv (skFormals skel) (map psBinders (skSites skel))
      arraySlot <- parkedSpineArraySlot (skFormals skel) (map psBinders (skSites skel))
      let wordIds = parkedWordLaneIds (skFormals skel) (skBody skel)
          wordSet = wordSetOf wordIds
          saves = parkedSiteSaves (skFormals skel) (skSites skel)
          sites = skSites skel
          resumeInfos = take (length layout) (drop 1 infos)
          awaitFirst = isRight (checkAwaitPark doc ident)
      unless (length resumeInfos == length layout && length saves == length sites)
        (Left "parked spine scope count disagrees with source")
      mapM (one env wordSet awaitFirst arraySlot sites)
        (zip3 [0 :: Int ..] (zip3 saves layout resumeInfos) sites)
  where
    one env wordSet awaitFirst arraySlot sites
      (i, (saved, (incomingR, savedR, savedW), info), site) = do
      unless (miKind info == ReturnPoint)
        (Left "parked spine scope info is not a resume")
      unless (toInteger (miIndex info) == base + 1 + toInteger i
          && miName info == "b" ++ show (base + 1 + toInteger i))
        (Left "parked spine scope label disagrees with source block allocation")
      unless (miSavedR info == savedR && miSavedW info == savedW
          && miIncomingR info == incomingR)
        (Left "parked spine scope liveness disagrees with placed info")
      savedSlots <- mapM (parkedSlot env)
        [v | v <- reverse saved, Set.notMember (astIdentKey v) wordSet]
      incoming <- if awaitFirst && i == 0 then do
          unless (null (parkedRefBinders site))
            (Left "parked awaitPark snapshot site would drop a live reference")
          Right [SpineRef arraySlot]
        else map SpineRef <$> mapM (parkedSlot env) (parkedRefBinders site)
      let live = ordNub (savedSlots ++ map incomingSlot incoming
            ++ [slot | v <- parkedLiveAfter sites i, Just slot <- [lookup v env]])
      unless (miSavedR info == length savedSlots)
        (Left "parked spine scope saved lanes disagree with placed info")
      unless (if miIncomingR info == 0 then null incoming else length incoming <= 2)
        (Left "parked spine scope incoming lanes disagree with placed info")
      Right (SpineMethodScope ident info (length savedSlots) live savedSlots incoming)

-- | Re-derived info rows, mirroring @caseMethodInfos@
-- (@ModuleRefCaseLower.hs:252@): the entry row plus one
-- @ReturnPoint@ row per resume, then one private @FUNCTION@ row per
-- sat capture. The entry label rides the request row (unlike the REF
-- case allocator), so the agreed base travels explicitly.
parkedMethodInfos :: AstDoc -> LM.Identity -> Integer -> Either String [MethodInfo]
parkedMethodInfos doc ident base = do
  skel <- parkedSkeleton doc ident
  (_, rhs) <- maybe (Left "parked binding is absent from source")
    Right (parkedSource doc ident)
  (kind, arity) <- case rhs of
    AstClosure update _ _ args _ _ _ -> Right
      ( if update == "updatable" then Thunk else Function
      , length args)
    _ -> Left "parked binding is not a closure"
  layout <- parkedResumeLayout doc ident
  let entryInfo = MethodInfo (fromInteger base) kind ("b" ++ show base) arity
        (length [b | b <- skFormals skel, isWordLaneFormal b])
        (length [b | b <- skFormals skel, isRefLaneFormal b]) 0 0 False
        where
          isWordLaneFormal b = isIntBinder b || binderReps b == [AstRep "word"]
          isRefLaneFormal b = binderReps b == [AstRep "lifted"]
            || binderReps b == [AstRep "addr"]
            || binderReps b == [AstRep "unlifted"]
      resumeInfos =
        [ MethodInfo (fromInteger label) ReturnPoint ("b" ++ show label) incoming
            0 incoming savedW savedR False
        | (n, (incoming, savedR, savedW)) <- zip [1 :: Integer ..] layout
        , let label = base + n
        ]
      privateInfos =
        [ MethodInfo (fromInteger (base + toInteger (length layout) + toInteger n))
            Function ("b" ++ show (base + toInteger (length layout) + toInteger n))
            1 0 1 0 0 False
        | n <- [1 :: Int .. skPrivates skel]
        ]
  pure (entryInfo : resumeInfos ++ privateInfos)

-- | The request placement guard, mirroring the @sourceLabel@ guard of
-- @lowerRefCaseMethods@ (@ModuleRefCaseLower.hs:487-546@): the
-- request binding row is the module-global allocation, so the
-- alternative must agree with it label-for-label and the resume
-- labels must run consecutively from the entry.
parkedPlacement :: ModuleRequest -> RefBodyAlt -> Int -> Either String (Integer, [CaseResume])
parkedPlacement req alt count = do
  row <- case [b | b <- mrBindings req, mbId b == rbaIdent alt] of
    [found] -> Right found
    _ -> Left "parked binding placement is not a unique request row"
  base <- maybe (Left "parked binding placement lacks a source block label")
    Right (mbLabel row)
  unless (rbaLabel alt == base && rbaInfoIndex alt == fromInteger base)
    (Left "parked placement disagrees with source block allocation")
  let resumes = bodyAltResumes alt
  unless (case (null resumes, alt) of
      (True, RefBodyAlt{}) -> True
      (False, RefCaseBodyAlt{}) -> True
      _ -> False)
    (Left "parked alternative disagrees with source suspension count")
  unless (length resumes == count
      && map crLabel resumes == [base + 1 .. base + toInteger count])
    (Left "parked resume labels disagree with source block allocation")
  pure (base, resumes)

-- | The entry-metadata guard, mirroring @lowerRefCaseMethods@
-- (@ModuleRefCaseLower.hs:560-566@): kind, arity, formal spells,
-- result spells, refs and captures are re-derived from the complete
-- source, never trusted from the wire.
checkParkedMetadata :: RefBodyAlt -> [AstBinder] -> AstRhs -> Either String ()
checkParkedMetadata alt formals rhs = do
  body <- case rhs of
    AstClosure _ _ _ _ b _ _ -> Right b
    _ -> Left "parked binding is not a closure"
  let spells = map parkedFormalSpell formals
      resultReps = case rhs of
        AstClosure _ _ _ _ _ reps _ -> map repSpelling (maybe [] id reps)
        AstConRhs {} -> []
      kind = case rhs of
        AstClosure "updatable" _ _ _ _ _ _ -> Thunk
        _ -> Function
  unless (all (\b -> binderReps b `elem`
      [[], [AstRep "lifted"], [AstRep "unlifted"], [AstRep "int"], [AstRep "word"], [AstRep "addr"]])
      formals
      && rbaKind alt == kind && rbaArity alt == length formals
      && rbaArgSpells alt == spells
      && rbaResultReps alt == resultReps
      && rbaRefs alt == caseGlobalRefs body && null (rbaCaptures alt))
    (Left "parked entry metadata disagrees with source")

-- | Frame reservation, mirroring @reserveWR@
-- (@ModuleRefCaseLower.hs:1381@): reserve @w@ word and @r@ reference
-- slots ahead of the transfer; failure returns the reserve status.
parkedReserve :: String -> Int -> Int -> [FinishedOp]
parkedReserve helper w r =
  [ FLoadRef 1, FLdcInt w, FLdcInt r, FInvokeVirtual fiber helper "(II)Z"
  , FIfNe "parked_reserved"
  , FLoadRef 1, FInvokeVirtual fiber "reserveFailed" "()I", FIReturn
  , FLabel "parked_reserved"
  ]

-- | Module @infos@ window load, mirroring @ownInfo@
-- (@ModuleRefCaseLower.hs:746@).
parkedInfo :: String -> Integer -> [FinishedOp]
parkedInfo owner label =
  [FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt (fromInteger label), FArrayLoad]

parkedPushInfo :: [FinishedOp]
parkedPushInfo = [FInvokeVirtual fiber "pushInfo" "(Lghcjvm/rts/Info;)V"]

parkedClearBank :: [FinishedOp]
parkedClearBank = [FLoadRef 1, FInvokeVirtual fiber "clearResultBank" "()V"]

parkedDiscard :: [FinishedOp]
parkedDiscard = [FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop]

parkedPushRef :: [FinishedOp] -> [FinishedOp]
parkedPushRef code =
  [FLoadRef 1] ++ code ++ [FInvokeVirtual fiber "pushR" "(Ljava/lang/Object;)V"]

parkedPopRef :: Int -> [FinishedOp]
parkedPopRef slot =
  [FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FStoreRef slot]

-- | Word-lane spill/restore, mirroring the @popW@ window
-- (@ModuleRefCaseLower.hs:604@): words ride the word stack, never
-- the reference stack.
parkedPushWord :: [FinishedOp] -> [FinishedOp]
parkedPushWord code =
  [FLoadRef 1] ++ code ++ [FInvokeVirtual fiber "pushW" "(J)V"]

parkedPopWord :: Int -> [FinishedOp]
parkedPopWord slot =
  [FLoadRef 1, FInvokeVirtual fiber "popW" "()J", FStoreWord slot]

parkedBankRef :: Int -> [FinishedOp]
parkedBankRef n =
  [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt n, FArrayLoad]

parkedStoreRef :: Int -> [FinishedOp] -> [FinishedOp]
parkedStoreRef n code =
  [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt n] ++ code ++ [FArrayStore]

-- | Cooperative-yield transfer, mirroring
-- @ConcurrencyFamily.emitYieldBlocking@
-- (@jvm\/compiler\/src\/ghcjvm\/compiler\/ConcurrencyFamily.java:73-99@):
-- the caller has pushed its return frame and installed its resume;
-- @State#@ is zero-width, so the transfer installs @ContinueResume@
-- into @f.next@ and returns @YIELD@ (@Abi.java@: @YIELD=4@) with no
-- RTS call.
parkedYieldOps :: [FinishedOp]
parkedYieldOps =
  [ FLoadRef 1
  , FInvokeStatic continueResume "frame" "()Lghcjvm/rts/Info;"
  , FPutField fiber "next" "Lghcjvm/rts/Info;"
  , FLdcInt 4, FIReturn
  ]

-- | Blocking fd-wait transfer, mirroring
-- @FdWaitFamily.emitWaitBlocking@
-- (@jvm\/compiler\/src\/ghcjvm\/compiler\/FdWaitFamily.java:89-150@):
-- clear the result banks, install @ContinueResume@ into @f.next@
-- BEFORE the RTS call (RC-2), call @FdWaitOps.waitRead@, then
-- @dup@-test the status: @BLOCK@ (3), @RAISE@ (5) and @FAULT@ (9)
-- all return immediately with no post-fiber access (the three arms
-- are observationally identical, so one zero-compare suffices);
-- immediate @CONTINUE@ clears the banks again and returns @RETURN@
-- (2). The caller pushes its return frame and installs its own
-- resume info first, and materializes the fd word into the given
-- local (literal words have no local, per the @FdWaitFamily@
-- temporary precedent).
parkedWaitReadOps :: Int -> String -> [FinishedOp]
parkedWaitReadOps fdSlot readyLabel =
  parkedClearBank
  ++ [ FLoadRef 1
     , FInvokeStatic continueResume "frame" "()Lghcjvm/rts/Info;"
     , FPutField fiber "next" "Lghcjvm/rts/Info;"
     , FLoadRef 1, FLoadWord fdSlot
     , FInvokeStatic fdWaitOps "waitRead" "(Lghcjvm/rts/Fiber;J)I"
     , FDup, FIfEq readyLabel, FIReturn
     , FLabel readyLabel, FPop
     ]
  ++ parkedClearBank
  ++ [FLdcInt 2, FIReturn]

-- | One owned-function call transfer, mirroring the direct sibling
-- path of @ModuleRefCaseLower.callCode@ (@ModuleRefCaseLower.hs:672
-- -683@): bank the actuals densely per lane (words to @w@, refs to
-- @r@, VOID erased), point @f.next@ at the callee entry and return
-- @CONTINUE@. The callee must be a placed sibling function whose
-- source formals agree lane-wise (@lifted@\/@unlifted@\/@addr@ ride
-- refs, @int@\/@word@ ride words); literals ride words via
-- @staticWordLiteral@, globals via the module @statics@ window with
-- the lifecycle proof @loadVar@ demands
-- (@ModuleRefCaseLower.hs:1209-1250@).
-- | Prebuilt per-call operand environment: the statics slot\/kind
-- map, the string-binder set for address globals, the word-lane set
-- and the placed-binding map. Built once per call transfer in one
-- linear pass each; operand probes are @O(log N)@
-- (See Note [B3 Plan Fp Mod Perf]).
data ParkedActualEnv = ParkedActualEnv
  { paeStatics :: Map.Map String (Int, String, Int)
  , paeAddrBinders :: Map.Map AstIdentKey Int
  , paeWordSet :: Set.Set AstIdentKey
  , paeBindings :: Map.Map String ModuleBinding
  } deriving (Eq, Show)

-- | Build the operand environment in one linear pass per table. The
-- statics map carries the row multiplicity so duplicate rows refuse
-- exactly as before (See Note [B3 Plan Fp Mod Perf]).
parkedActualEnvOf :: ModuleRequest -> AstDoc -> [AstIdent] -> ParkedActualEnv
parkedActualEnvOf req doc wordIds = ParkedActualEnv
  { paeStatics = Map.fromListWith combine
      [(LM.identityKey (LM.staticEntryId row), (i, LM.staticEntryKind row, 1)) | (i, row) <- zip [0 :: Int ..] (mrStatics req)]
  , paeAddrBinders = Map.fromListWith (+) [(astIdentKey (binderIdent binder), 1) | AstString binder _ <- astItems doc]
  , paeWordSet = wordSetOf wordIds
  , paeBindings = Map.fromList [(LM.identityKey (mbId b), b) | b <- mrBindings req]
  }
  where
    combine (_, _, cNew) (nOld, kOld, cOld) = (nOld, kOld, cNew + cOld)

parkedOwnCallOps :: String -> ModuleRequest -> AstDoc -> [(AstIdent, Int)] -> [AstIdent]
  -> AstIdent -> [AstArg] -> Either String [FinishedOp]
parkedOwnCallOps owner req doc env wordIds callee actuals = do
  let pae = parkedActualEnvOf req doc wordIds
  unless (Map.size (paeBindings pae) == length (mrBindings req))
    (Left "parked call target is not a placed sibling function")
  key <- maybe (Left "parked call target is not a source global") Right (parkedKey callee)
  calleeLabel <- case Map.lookup (LM.identityKey key) (paeBindings pae) of
    Just row | mbKind row == LM.KindFunction -> case mbLabel row of
      Just label -> Right label
      _ -> Left "parked call target placement lacks a source block label"
    _ -> Left "parked call target is not a placed sibling function"
  calleeFormals <- case parkedSource doc key of
    Just (_, AstClosure update _ _ args _ _ _)
      | update == "reentrant" -> Right args
    _ -> Left "parked call target is absent from source"
  unless (length actuals == length calleeFormals)
    (Left "parked call formal contract disagrees with source")
  lanes <- mapM (parkedActual owner pae doc env) actuals
  unless (and (zipWith parkedLaneOk (map fst lanes) (map binderReps calleeFormals)))
    (Left "parked call formal contract disagrees with source")
  pure (concat [parkedStoreWord n code | (n, (_, code)) <- zip [0..] (filter ((== "word") . fst) lanes)]
    ++ concat [parkedStoreRef n code | (n, (_, code)) <- zip [0..] (filter ((== "ref") . fst) lanes)]
    ++ [FLoadRef 1] ++ parkedInfo owner calleeLabel
    ++ [FPutField fiber "next" "Lghcjvm/rts/Info;", FLdcInt 0, FIReturn])
  where
    parkedLaneOk "ref" reps = reps `elem`
      [[AstRep "lifted"], [AstRep "unlifted"], [AstRep "addr"]]
    parkedLaneOk "word" reps = reps `elem` [[AstRep "int"], [AstRep "word"]]
    parkedLaneOk "void" reps = null reps
    parkedLaneOk _ _ = False
    parkedStoreWord n code =
      [FLoadRef 1, FGetField fiber "w" "[J", FLdcInt n] ++ code ++ [FArrayStoreLong]

-- | One call actual: locals load from their slot on the lane their
-- representation proves, literals ride words, globals ride the module
-- @statics@ window with a source-lifecycle proof.
parkedActual :: String -> ParkedActualEnv -> AstDoc -> [(AstIdent, Int)]
  -> AstArg -> Either String (String, [FinishedOp])
parkedActual owner pae doc env arg = case arg of
  AstVar v | v == voidPrimIdentity -> Right ("void", [])
  AstVar v -> case lookup v env of
    Just slot -> Right
      (if Set.member (astIdentKey v) (paeWordSet pae) then ("word", [FLoadWord slot]) else ("ref", [FLoadRef slot]))
    Nothing -> case parkedKey v of
      Just key -> do
        (n, actualKind) <- case Map.lookup (LM.identityKey key) (paeStatics pae) of
          Nothing -> Left "parked static value lacks a unique source slot"
          Just (slot, slotKind, 1) -> Right (slot, slotKind)
          Just _ -> Left "parked static lifecycle disagrees with source"
        kind <- case parkedSource doc key of
          Just (_, AstConRhs{}) -> Right "static"
          _ | Map.findWithDefault 0 (astIdentKey v) (paeAddrBinders pae) == 1 -> Right "addr"
            | otherwise -> Left "parked global value lacks a unique lifted source declaration"
        unless (actualKind == kind)
          (Left "parked static lifecycle disagrees with source")
        Right ("ref",
          [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt n, FArrayLoad])
      Nothing -> Left "parked call actual has no source slot"
  AstLitArg lit -> do
    w <- staticWordLiteral lit
    pure ("word", [FLdcLong w])

-- | One @Int#@ result publication: the value rides @w[0]@ and the
-- method returns @RETURN@, mirroring the value\/status split of the
-- established resume returns.
parkedIntReturnOps :: Integer -> [FinishedOp]
parkedIntReturnOps n =
  [FLoadRef 1, FGetField fiber "w" "[J", FLdcInt 0, FLdcInt (fromInteger n), FI2L, FArrayStoreLong]
  ++ [FLdcInt 2, FIReturn]

-- | Historical record of the minimal admission that unblocked
-- @awaitPark@: @FArrayLoadInt@ (@iaload@) for the @ThreadOps.status@
-- snapshot unpack. Landed in the integration base (checkpoint
-- @8007ad112@) with the @ThreadId@ cast window and the four
-- runtime static rows; kept so the envelope owner can audit what
-- the parked slice required beyond the closed vocabulary.
proposedParkedAdmission :: [(String, String, String)]
proposedParkedAdmission =
  [("FArrayLoadInt", "iaload", "int-array lane load for the ThreadOps.status snapshot unpack")]

-- | Slot lookup against the dense environment, failing closed when the
-- lowering and the environment disagree.
parkedSlot :: [(AstIdent, Int)] -> AstIdent -> Either String Int
parkedSlot env v = maybe
  (Left "parked slot environment disagrees with source") Right (lookup v env)

-- | Entry loads: every non-VOID formal arrives banked per the owned-call
-- convention (words then refs, each lane densely indexed in formal
-- order, mirroring @parkedOwnCallOps@) and lands in its width-aware
-- local: @int@/@word@ formals read the word bank (@w@/@laload@),
-- @lifted@/@addr@/@unlifted@ formals read the reference bank.
-- Anything outside the two lanes fails closed.
parkedEntryLoads :: [(AstIdent, Int)] -> [AstBinder] -> Either String [FinishedOp]
parkedEntryLoads env formals = go 0 0 [b | b <- formals, binderReps b /= []]
  where
    go _ _ [] = Right []
    go wi ri (b : rest) = do
      slot <- parkedSlot env (binderIdent b)
      (lane, n, store) <- case binderReps b of
        [AstRep "int"] -> Right ("word", wi, FStoreWord slot)
        [AstRep "word"] -> Right ("word", wi, FStoreWord slot)
        [AstRep "lifted"] -> Right ("ref", ri, FStoreRef slot)
        [AstRep "addr"] -> Right ("ref", ri, FStoreRef slot)
        [AstRep "unlifted"] -> Right ("ref", ri, FStoreRef slot)
        _ -> Left "parked entry formal is outside the bank lanes"
      restCode <- go (if lane == "word" then wi + 1 else wi)
        (if lane == "word" then ri else ri + 1) rest
      pure (parkedBankLoad lane n ++ [store] ++ restCode)

-- | One bank value load: words ride @w@, refs ride @r@.
parkedBankLoad :: String -> Int -> [FinishedOp]
parkedBankLoad "word" n =
  [FLoadRef 1, FGetField fiber "w" "[J", FLdcInt n, FArrayLoadLong]
parkedBankLoad _ n =
  [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt n, FArrayLoad]

-- | Candidate incoming binders of one resume, in bind order:
-- non-VOID site binders the continuation still names. The emitter
-- stages exactly these from the delivered bank value, and the
-- spine-scope derivation declares exactly these slots, so the two
-- agree by construction.
parkedBindCandidates :: ParkedSite -> [AstBinder]
parkedBindCandidates site =
  [b | b <- psBinders site
     , binderReps b /= [], Set.member (astIdentKey (binderIdent b)) contSet]
  where
    -- | Continuation-free key set: membership probes are @O(log N)@
    -- instead of a per-binder linear scan
    -- (See Note [B3 Plan Fp Mod Perf]).
    contSet = Set.fromList (map astIdentKey (parkedFree (psCont site)))

-- | Reference-lane incoming binders of one resume, in bind order.
-- The delivered bank value is always a reference (the snapshot
-- array, the @MVar#@, the Pap, the @ThreadId#@, the taken value);
-- word-lane binders never arrive from it. Multi-lane products
-- unpack from the single delivered reference inside the resume
-- instead (the @awaitPark@ first-resume precedent).
parkedRefBinders :: ParkedSite -> [AstIdent]
parkedRefBinders site =
  [binderIdent b | b <- parkedBindCandidates site
                 , binderReps b `elem`
                   [[AstRep "lifted"], [AstRep "addr"], [AstRep "unlifted"]]]

-- | Result binds of one resume: the site binders that the
-- continuation still names reload from the delivered @f.r[0]@ before
-- any saved pop can disturb the bank, mirroring @schedBindResult@
-- (@ModuleRefCaseLower.hs:1016-1031@). A word-lane binder named here
-- has no int bank to arrive from and refuses, exactly as before.
parkedResultBinds :: [(AstIdent, Int)] -> ParkedSite -> Either String [FinishedOp]
parkedResultBinds env site = do
  let cands = parkedBindCandidates site
  unless (all (\b -> binderReps b `elem`
      [[AstRep "lifted"], [AstRep "addr"], [AstRep "unlifted"]]) cands)
    (Left "parked resume result binder is outside the reference lane")
  fmap concat (mapM bindRef cands)
  where
    bindRef b = do
      slot <- parkedSlot env (binderIdent b)
      pure (parkedBankRef 0 ++ [FStoreRef slot])

-- | Push one saved set to the explicit stacks, mirroring the resume
-- continuation pushes of @schedResume@
-- (@ModuleRefCaseLower.hs:986-993@) and the lane-dispatched spill of
-- @ModuleRefCaseLower.hs:662@: word saves ride the word stack
-- (@pushW@), reference saves ride the reference stack (@pushR@).
parkedPushSaved :: [(AstIdent, Int)] -> Set.Set AstIdentKey -> [AstIdent] -> Either String [FinishedOp]
parkedPushSaved env wordSet saved = fmap concat (mapM push saved)
  where
    push v = do
      slot <- parkedSlot env v
      pure (if Set.member (astIdentKey v) wordSet then parkedPushWord [FLoadWord slot] else parkedPushRef [FLoadRef slot])

-- | Restore one saved set from the explicit stacks in reverse source
-- order, mirroring @schedResume@ (@ModuleRefCaseLower.hs:975-977@)
-- and the @popW@ window (@ModuleRefCaseLower.hs:604@).
parkedPopSaved :: [(AstIdent, Int)] -> Set.Set AstIdentKey -> [AstIdent] -> Either String [FinishedOp]
parkedPopSaved env wordSet saved = do
  slots <- mapM (parkedSlot env) (reverse saved)
  pure (concat (zipWith pop (reverse saved) slots))
  where
    pop v slot = if Set.member (astIdentKey v) wordSet then parkedPopWord slot else parkedPopRef slot

-- | @readerChild@: wait, call @emit@, @putMVar#@ the source @lvl@
-- value, return the @Int#@ literal. Every transfer mirrors an
-- established window; live Haskell state crosses each suspension on
-- the explicit stack.
lowerReaderChild :: AstDoc -> ModuleRequest -> RefBodyAlt -> ReaderChildFacts
  -> Either String [FinishedMethod]
lowerReaderChild doc req alt facts = do
  (base, resumes) <- parkedPlacement req alt 3
  (_, rhs) <- maybe (Left "parked readerChild binding is absent from source")
    Right (parkedSource doc ident)
  (formals, body) <- case rhs of
    AstClosure _ _ _ args b _ _ -> Right (args, b)
    _ -> Left "parked readerChild binding is not a closure"
  checkParkedMetadata alt formals rhs
  layout <- parkedResumeLayout doc ident
  unless ([(crIncomingR r, crSavedR r, crSavedW r) | r <- resumes] == layout)
    (Left "parked resume liveness disagrees with source")
  let owner = parkedOwner doc
      sites = rcSites facts
  env <- parkedSlotEnv formals (map psBinders sites)
  let wordIds = parkedWordLaneIds formals body
      wordSet = wordSetOf wordIds
      pae = parkedActualEnvOf req doc wordIds
  width <- bindersWidth [b | b <- formals ++ concatMap psBinders sites, binderReps b /= []]
  let nextSlot = 2 + width
      fdSlot = nextSlot
      scratchSlot = nextSlot + 2
      maxLocals = nextSlot + 3
      reserveFor helper saves = parkedReserve helper
        (length (filter (\v -> Set.member (astIdentKey v) wordSet) saves)) (length saves + 1)
  doneSlot <- parkedSlot env (rcDone facts)
  fdVal <- staticWordLiteral (rcFdLit facts)
  resVal <- staticWordLiteral (rcResultLit facts)
  unless (resVal >= negate (2 ^ (31 :: Int)) && resVal < 2 ^ (31 :: Int))
    (Left "parked int result is outside the 32-bit return lane")
  entryLoads <- parkedEntryLoads env formals
  callEmit <- parkedOwnCallOps owner req doc env wordIds (rcEmit facts)
    [AstVar (rcAddrArg facts), AstLitArg (rcWidthLit facts), AstVar parkedVoid]
  lvlCode <- case parkedActual owner pae doc env (AstVar (rcValueArg facts)) of
    Right ("ref", code) -> Right code
    Right _ -> Left "parked put value is not a reference lane"
    Left why -> Left why
  infos <- parkedMethodInfos doc ident base
  let infoAt n = case drop n infos of
        (info : _) -> Right info
        _ -> Left "parked info rows disagree with source"
  entryInfo <- infoAt 0
  resumeInfo1 <- infoAt 1
  resumeInfo2 <- infoAt 2
  resumeInfo3 <- infoAt 3
  case (sites, parkedSiteSaves formals sites) of
    ([st1, st2, st3], [sv1, sv2, sv3]) -> do
      pops1 <- parkedPopSaved env wordSet sv1
      push1 <- parkedPushSaved env wordSet sv2
      pops2 <- parkedPopSaved env wordSet sv2
      push2 <- parkedPushSaved env wordSet sv3
      pops3 <- parkedPopSaved env wordSet sv3
      binds1 <- parkedResultBinds env st1
      binds2 <- parkedResultBinds env st2
      binds3 <- parkedResultBinds env st3
      let entry = FinishedMethod ident owner ("b" ++ show base) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [entryInfo]
            (FLabel ("b" ++ show base) : reserveFor "reserve" sv1
              ++ entryLoads
              ++ [FLdcLong fdVal, FStoreWord fdSlot]
              ++ parkedPushRef [FLoadRef doneSlot]
              ++ parkedClearBank
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 1) ++ parkedPushInfo
              ++ parkedWaitReadOps fdSlot "parked_wait_ready")
          first = FinishedMethod ident owner ("b" ++ show (base + 1)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [resumeInfo1]
            (FLabel ("b" ++ show (base + 1))
              : reserveFor "reserveCurrentSegment" sv2
              ++ binds1
              ++ parkedDiscard
              ++ pops1 ++ push1
              ++ parkedClearBank
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 2) ++ parkedPushInfo
              ++ callEmit)
          second = FinishedMethod ident owner ("b" ++ show (base + 2)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [resumeInfo2]
            (FLabel ("b" ++ show (base + 2))
              : reserveFor "reserveCurrentSegment" sv3
              ++ binds2
              ++ parkedDiscard
              ++ pops2
              -- The popped payload is dead after the pop (the put
              -- below reads it from its local), but the VOID resume
              -- must still re-root it before any later operation:
              -- restore it to the bank slot at once (admitted
              -- restore tail). The clear drops the dead root before
              -- the transfer, so no stale bank value crosses it.
              ++ parkedStoreRef 0 [FLoadRef doneSlot]
              ++ push2
              ++ parkedClearBank
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 3) ++ parkedPushInfo
              ++ lvlCode ++ [FStoreRef scratchSlot]
              ++ mvarPutOps [FLoadRef doneSlot] [FLoadRef scratchSlot])
          third = FinishedMethod ident owner ("b" ++ show (base + 3)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [resumeInfo3]
            (FLabel ("b" ++ show (base + 3))
              : parkedReserve "reserveCurrentSegment" 0 1
              ++ binds3
              ++ parkedDiscard
              ++ pops3
              ++ parkedIntReturnOps resVal)
          methods = [entry, first, second, third]
      unless (concatMap fmInfos methods == infos)
        (Left "parked emitted infos disagree with source")
      pure methods
    _ -> Left "parked site count disagrees with source"
  where ident = rbaIdent alt

-- | @$wprog@: allocate, capture the sat Pap, fork it, park on its
-- @ThreadId#@, run the ready continuation, take the result. The sat
-- capture reuses @ModuleSchedSat.satCaptureOps@ read-only over the
-- source free environment (@ipv1@ rides @refs@ as an unlifted
-- reference lane, per @classifyLane@).
lowerWorkProg :: AstDoc -> ModuleRequest -> RefBodyAlt -> WorkProgFacts
  -> Either String [FinishedMethod]
lowerWorkProg doc req alt facts = do
  (base, resumes) <- parkedPlacement req alt 6
  (_, rhs) <- maybe (Left "parked $wprog binding is absent from source")
    Right (parkedSource doc ident)
  (formals, body) <- case rhs of
    AstClosure _ _ _ args b _ _ -> Right (args, b)
    _ -> Left "parked $wprog binding is not a closure"
  checkParkedMetadata alt formals rhs
  layout <- parkedResumeLayout doc ident
  unless ([(crIncomingR r, crSavedR r, crSavedW r) | r <- resumes] == layout)
    (Left "parked resume liveness disagrees with source")
  let owner = parkedOwner doc
      sites = wpSites facts
  env <- parkedSlotEnv formals (map psBinders sites)
  let wordIds = parkedWordLaneIds formals body
      wordSet = wordSetOf wordIds
  width <- bindersWidth [b | b <- formals ++ concatMap psBinders sites, binderReps b /= []]
  let nextSlot = 2 + width
      wordsSlot = nextSlot
      refsSlot = nextSlot + 1
      tagsSlot = nextSlot + 2
      actSlot = nextSlot + 3
      maxLocals = nextSlot + 4
      actionLabel = base + toInteger (length sites) + 1
      reserveFor helper saves = parkedReserve helper
        (length (filter (\v -> Set.member (astIdentKey v) wordSet) saves)) (length saves + 1)
  mvarSlot <- parkedSlot env (wpMVar facts)
  satSlot <- parkedSlot env (wpSatBinder facts)
  tidSlot <- parkedSlot env (wpTid facts)
  callAwait <- parkedOwnCallOps owner req doc env wordIds (wpAwait facts)
    [AstVar (wpTid facts), AstVar parkedVoid]
  callReady <- parkedOwnCallOps owner req doc env wordIds (wpReady facts)
    [AstVar parkedVoid]
  actionCall <- parkedOwnCallOps owner req doc [(wpMVar facts, 2)] wordIds
    (wpReader facts) [AstVar (wpMVar facts), AstVar parkedVoid]
  let descPrefix = parkedInfo owner actionLabel
        ++ [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
           , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
           ]
      funPrefix = parkedInfo owner actionLabel
      capture = SatCapture (wpSatBinder facts) [] [wpMVar facts] 1
      captureSite = SatCaptureSite descPrefix funPrefix wordsSlot refsSlot tagsSlot
        actSlot maxLocals
  captureOps <- either (Left . ("parked sat capture disagrees with source: " ++)) Right
    (satCaptureOps capture [(wpMVar facts, mvarSlot)] captureSite)
  infos <- parkedMethodInfos doc ident base
  let infoAt n = case drop n infos of
        (info : _) -> Right info
        _ -> Left "parked info rows disagree with source"
  entryInfo <- infoAt 0
  resumeInfos <- mapM infoAt [1 .. 6]
  actionInfo <- infoAt 7
  case (sites, parkedSiteSaves formals sites, resumeInfos) of
    ([st1, st2, st3, st4, st5, st6], [sv1, sv2, sv3, sv4, sv5, sv6], [ri1, ri2, ri3, ri4, ri5, ri6]) -> do
      pops1 <- parkedPopSaved env wordSet sv1
      push1 <- parkedPushSaved env wordSet sv2
      pops2 <- parkedPopSaved env wordSet sv2
      push2 <- parkedPushSaved env wordSet sv3
      pops3 <- parkedPopSaved env wordSet sv3
      push3 <- parkedPushSaved env wordSet sv4
      pops4 <- parkedPopSaved env wordSet sv4
      push4 <- parkedPushSaved env wordSet sv5
      pops5 <- parkedPopSaved env wordSet sv5
      push5 <- parkedPushSaved env wordSet sv6
      pops6 <- parkedPopSaved env wordSet sv6
      binds1 <- parkedResultBinds env st1
      binds2 <- parkedResultBinds env st2
      binds3 <- parkedResultBinds env st3
      binds4 <- parkedResultBinds env st4
      binds5 <- parkedResultBinds env st5
      binds6 <- parkedResultBinds env st6
      let entry = FinishedMethod ident owner ("b" ++ show base) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [entryInfo]
            (FLabel ("b" ++ show base) : reserveFor "reserve" sv1
              -- The entry installs its first resume before
              -- allocating: the allocator banks the fresh @MVar#@
              -- and returns into the pushed resume, and the
              -- scheduling-spine frame edges demand the complete
              -- owned label set.
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 1) ++ parkedPushInfo
              ++ mvarAllocOps mvarSlot)
          first = FinishedMethod ident owner ("b" ++ show (base + 1)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [ri1]
            (FLabel ("b" ++ show (base + 1))
              : reserveFor "reserveCurrentSegment" sv2
              ++ binds1
              ++ parkedDiscard
              ++ pops1 ++ push1
              ++ parkedClearBank
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 2) ++ parkedPushInfo
              ++ captureOps
              ++ parkedStoreRef 0 [FLoadRef actSlot] ++ [FLdcInt 2, FIReturn])
          second = FinishedMethod ident owner ("b" ++ show (base + 2)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [ri2]
            (FLabel ("b" ++ show (base + 2))
              : reserveFor "reserveCurrentSegment" sv3
              ++ binds2
              ++ parkedDiscard
              ++ pops2 ++ push2
              ++ parkedClearBank
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 3) ++ parkedPushInfo
              ++ forkOps [FLoadRef satSlot] tidSlot)
          third = FinishedMethod ident owner ("b" ++ show (base + 3)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [ri3]
            (FLabel ("b" ++ show (base + 3))
              : reserveFor "reserveCurrentSegment" sv4
              ++ binds3
              ++ parkedDiscard
              ++ pops3 ++ push3
              ++ parkedClearBank
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 4) ++ parkedPushInfo
              ++ callAwait)
          fourth = FinishedMethod ident owner ("b" ++ show (base + 4)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [ri4]
            (FLabel ("b" ++ show (base + 4))
              : reserveFor "reserveCurrentSegment" sv5
              ++ binds4
              ++ parkedDiscard
              ++ pops4 ++ push4
              ++ parkedClearBank
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 5) ++ parkedPushInfo
              ++ callReady)
          fifth = FinishedMethod ident owner ("b" ++ show (base + 5)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [ri5]
            (FLabel ("b" ++ show (base + 5))
              : reserveFor "reserveCurrentSegment" sv6
              ++ binds5
              ++ parkedDiscard
              ++ pops5 ++ push5
              -- The popped MVar# is a live argument across the
              -- suspension: re-root it to the bank slot at once
              -- (admitted restore tail) so it stays rooted until
              -- the take below consumes it. The sat action runs on
              -- the forked child, fed by its Pap captures. The take
              -- resume declares one incoming reference, so the
              -- banked payload stays declared across the
              -- suspension; no bank clear may follow.
              ++ parkedStoreRef 0 [FLoadRef mvarSlot]
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 6) ++ parkedPushInfo
              ++ mvarTakeOps [FLoadRef mvarSlot])
          sixth = FinishedMethod ident owner ("b" ++ show (base + 6)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [ri6]
            (FLabel ("b" ++ show (base + 6))
              : parkedReserve "reserveCurrentSegment" 0 1
              ++ binds6
              ++ parkedDiscard
              ++ pops6
              ++ [FLdcInt 2, FIReturn])
          action = FinishedMethod ident owner ("b" ++ show actionLabel) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) 3 [actionInfo]
            (FLabel ("b" ++ show actionLabel)
              : [ FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0
                , FArrayLoad, FStoreRef 2
                ]
              ++ actionCall)
          methods = [entry, first, second, third, fourth, fifth, sixth, action]
      unless (concatMap fmInfos methods == infos)
        (Left "parked emitted infos disagree with source")
      pure methods
    _ -> Left "parked site count disagrees with source"
  where ident = rbaIdent alt

-- | The canonical seam: placement from the alternative, hashes from
-- the request, entry per binding. The four foreign bodies delegate to
-- 'lowerParkedForeignMethods' (same seam, real lowering against the
-- verified RTS legs); anything the closed vocabulary cannot spell
-- fails with a parked-prefixed message naming the missing piece.
lowerParkedInputMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerParkedInputMethods doc req alt
  | Right _ <- checkAwaitPark doc ident = lowerAwaitPark doc req alt
  | Right facts <- checkReaderChild doc ident = lowerReaderChild doc req alt facts
  | Right facts <- checkWorkProg doc ident = lowerWorkProg doc req alt facts
  | Right _ <- checkEmit doc ident = lowerParkedForeignMethods doc req alt
  | Right _ <- checkCWrite doc ident = lowerParkedForeignMethods doc req alt
  | Right _ <- checkCBelch doc ident = lowerParkedForeignMethods doc req alt
  | Right _ <- checkEmitReady doc ident = lowerParkedForeignMethods doc req alt
  | otherwise = Left "parked input shape disagrees with the captured parked program"
  where ident = rbaIdent alt

-- | The synchronous snapshot transfer, mirroring @threadStatus#@
-- (@ThreadFamily.java:77-87@): the slot-held @ThreadId#@ is cast to
-- the verified holder and the atomic snapshot array returns on the
-- stack. The three int lanes leave the array in 'awaitUnpackLanes'.
awaitStatusCallOps :: Int -> [FinishedOp]
awaitStatusCallOps tidSlot =
  [ FLoadRef tidSlot
  , FCheckCast "ghcjvm.rts.ThreadId"
  , FInvokeStatic threadOps "status" "(Lghcjvm/rts/ThreadId;)[I"
  ]

-- | The snapshot unpack, mirroring @ThreadFamily.unpack@
-- (@ThreadFamily.java:149-157@): per @(index, slot)@ lane @dup@
-- (all but the last, which consumes the array), the lane index,
-- @FArrayLoadInt@ (@iaload@, approved carrier), @FI2L@ onto the
-- word lane, and @FStoreWord slot@ into the width-aware local.
-- The array arrives on the operand stack (read from the reference
-- bank by the caller); the lanes leave it empty, so the bank
-- discard that follows stays balanced.
awaitUnpackLanes :: [(Int, Int)] -> Either String [FinishedOp]
awaitUnpackLanes lanes = case lanes of
  [] -> Left "parked awaitPark snapshot unpack needs at least one lane"
  _ -> Right (concat (zipWith unpackLane lanes (replicate (length lanes - 1) True ++ [False])))
  where
    unpackLane (index, slot) dupFirst =
      (if dupFirst then [FDup] else [])
        ++ [FLdcInt index, FArrayLoadInt, FI2L, FStoreWord slot]

-- | @awaitPark@: the entry performs the synchronous snapshot, hands
-- the array to the first resume through the reference bank and
-- returns; the first resume unpacks the lanes (see
-- 'awaitUnpackLanes'), restores the parked thread and either returns
-- the void hit or arms the yield resume; the yield resume discards
-- its incoming, restores the thread and re-enters through a sibling
-- self call.
lowerAwaitPark :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerAwaitPark doc req alt = do
  (base, resumes) <- parkedPlacement req alt 2
  (_, rhs) <- maybe (Left "parked awaitPark binding is absent from source")
    Right (parkedSource doc (rbaIdent alt))
  (formals, body) <- case rhs of
    AstClosure _ _ _ args b _ _ -> Right (args, b)
    _ -> Left "parked awaitPark binding is not a closure"
  checkParkedMetadata alt formals rhs
  layout <- parkedResumeLayout doc (rbaIdent alt)
  unless ([(crIncomingR r, crSavedR r, crSavedW r) | r <- resumes] == layout)
    (Left "parked resume liveness disagrees with source")
  facts <- checkAwaitPark doc (rbaIdent alt)
  let owner = parkedOwner doc
      sites = apSites facts
  env <- parkedSlotEnv formals (map psBinders sites)
  arraySlot <- parkedSpineArraySlot formals (map psBinders sites)
  let wordIds = parkedWordLaneIds formals body
      wordSet = wordSetOf wordIds
      maxLocals = arraySlot + 1
      reserveFor helper saves = parkedReserve helper
        (length (filter (\v -> Set.member (astIdentKey v) wordSet) saves)) (length saves + 1)
  tidSlot <- parkedSlot env (apTid facts)
  laneSlots <- mapM (parkedSlot env) (apLanes facts)
  unpack <- awaitUnpackLanes (zip [0 :: Int ..] laneSlots)
  entryLoads <- parkedEntryLoads env formals
  case (sites, parkedSiteSaves formals sites, laneSlots) of
    ([_, _], [sv1, sv2], [l1s, _, _]) -> do
      push1 <- parkedPushSaved env wordSet sv1
      pops1 <- parkedPopSaved env wordSet sv1
      push2 <- parkedPushSaved env wordSet sv2
      pops2 <- parkedPopSaved env wordSet sv2
      selfCall <- parkedOwnCallOps owner req doc env wordIds (apSelf facts)
        [AstVar (apTid facts), AstVar parkedVoid]
      infos <- parkedMethodInfos doc (rbaIdent alt) base
      let infoAt n = case drop n infos of
            (info : _) -> Right info
            _ -> Left "parked info rows disagree with source"
      entryInfo <- infoAt 0
      resumeInfo1 <- infoAt 1
      resumeInfo2 <- infoAt 2
      let entry = FinishedMethod (rbaIdent alt) owner ("b" ++ show base) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [entryInfo]
            (FLabel ("b" ++ show base) : reserveFor "reserve" sv1
              ++ entryLoads
              ++ push1
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 1) ++ parkedPushInfo
              ++ parkedStoreRef 0 (awaitStatusCallOps tidSlot)
              ++ [FLdcInt 2, FIReturn])
          first = FinishedMethod (rbaIdent alt) owner ("b" ++ show (base + 1)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [resumeInfo1]
            (FLabel ("b" ++ show (base + 1))
              : reserveFor "reserveCurrentSegment" sv2
              -- The delivered bank value is the snapshot array: bind
              -- it to its slot before the info pop (the spine
              -- prologue binds the incoming value first), then
              -- discard, restore the parked thread, and unpack the
              -- lanes from the local. The bank erases the snapshot
              -- to @Object@: restore the exact @int[]@ type before
              -- the first indexed load, or the JVM verifier rejects
              -- @iaload@ on @Object@.
              ++ parkedBankRef 0 ++ [FStoreRef arraySlot]
              ++ parkedDiscard
              ++ pops1
              -- The int-array cast window demands the cast be fed by
              -- a Fiber.r bank load, while the spine prologue binds
              -- the array to its local before the info pop: republish
              -- the array to bank slot one after the pops, then load
              -- it back for the cast. Slot one is method scratch
              -- (written after the last pop, read at once); the
              -- delivered slot zero is already consumed by the pop.
              ++ parkedStoreRef 1 [FLoadRef arraySlot]
              ++ parkedBankRef 1 ++ [FCheckCast "[I"] ++ unpack
              -- The popped payload is dead after the pop (the
              -- snapshot array was fully unpacked above; the thread
              -- lives on in its local), but the VOID resume must
              -- still re-root it before any later operation: restore
              -- it to the bank slot at once (admitted restore tail).
              -- The clear below drops the dead root before the VOID
              -- yield transfer, which declares no incoming bank.
              ++ parkedStoreRef 0 [FLoadRef tidSlot]
              ++ [FLoadWord l1s, FLdcLong 3, FLCmp, FIfEq "parked_await_hit"]
              ++ push2
              ++ parkedClearBank
              ++ [FLoadRef 1] ++ parkedInfo owner (base + 2) ++ parkedPushInfo
              ++ parkedYieldOps
              ++ [FLabel "parked_await_hit"]
              ++ parkedClearBank ++ [FLdcInt 2, FIReturn])
          second = FinishedMethod (rbaIdent alt) owner ("b" ++ show (base + 2)) parkedDescriptor
            (mrDocHash req) (mrSrcHash req) maxLocals [resumeInfo2]
            (FLabel ("b" ++ show (base + 2))
              : parkedReserve "reserveCurrentSegment" 0 1
              ++ parkedDiscard
              ++ pops2
              ++ selfCall)
          methods = [entry, first, second]
      unless (concatMap fmInfos methods == infos)
        (Left "parked emitted infos disagree with source")
      pure methods
    _ -> Left "parked site count disagrees with source"

