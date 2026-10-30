-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source-only checks of the ByteArray lifecycle lowering contract.
-- Source-only and UNRUN: this file has never been compiled or executed here;
-- no toolchain was launched to author it (no ghc, runghc, make, nix, or java).
-- Every vector is synthetic (no file reads, no retained document): small
-- 'AstExpr' chains reuse the 'ByteArrayLifecycleChain' vocabulary, exactly
-- mirroring the 'ByteArrayLifecycleChainCheck' style (small Ast builders,
-- Bool checks list, Main prints PASS/FAIL per check and exits non-zero on
-- failure via System.Exit). Synthetic chains are scope-closed by
-- construction: every operand variable is bound by an earlier level
-- binder or the worker formal, exactly as the retained worker threads
-- its values; the producer refuses anything else.
--
-- Target surface: 'LifecycleMethodInput'/'lowerLifecycleEntry'/
-- 'lifecycleAdmittedTriples'/'lifecycleMethodTriples' from
-- 'ByteArrayLifecycleEmit', and 'lifecycleWorkerShape'/
-- 'lifecycleCandidate'/'lowerLifecycleEntryMethods' from
-- 'ModuleCandidateRequest'. The method-shape obligations (descriptor,
-- b<label> name, FUNCTION info, locals, slots, labels, FLdcInt 2/FIReturn
-- tail) are asserted against the REAL 'lowerLifecycleEntry' output, and
-- the triple set against the REAL 'lifecycleAdmittedTriples'/
-- 'lifecycleMethodTriples'. Refusal checks assert 'Left' (diagnostic
-- spellings are owned by the implementation and are not pinned here).
--
-- Future Root-leased build (do NOT run here; the Makefile seam is Root-owned):
--   make native-bytearray-lifecycle-lower-check-build
-- with the pinned GHC via
--   "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages
--     -package base -package bytestring -package text -inative-hs/plan-bytearray-lifecycle
--     -inative-hs/plan-model -inative-hs/link-metadata
--     -inative-hs/jstg-ast -inative-hs/jstg-input -inative-hs/jstg-validate
--     -main-is Main native-hs/plan-bytearray-lifecycle/ByteArrayLifecycleLowerCheck.hs
-- and then run the resulting binary under the existing bounded sandbox.
module Main (main) where

import ByteArrayLifecycleChain
  ( ChainLevel (..)
  , HeapCall (..)
  , PrimSig (psName)
  , admittedChainPrimops
  , chainHeapCalls
  , classifyLifecycleChain
  , levelBlocked
  , lifecycleEmission
  , realWorldTokenIdent
  , soloConIdent
  , unitConIdent
  , voidTokenIdent
  )
import ByteArrayLifecycleEmit
  ( LifecycleMethodInput (..)
  , lifecycleAdmittedTriples
  , lifecycleMethodTriples
  , lowerLifecycleEntry
  )
import Data.List (nub, sort)
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (miFormalArity, miIncomingW, miKind)
  )
import Jstg.Ast
  ( AstAlt (..)
  , AstAltCon (..)
  , AstAltType (..)
  , AstArg (..)
  , AstBind (..)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (..)
  , AstOperation (..)
  , AstRep (..)
  , AstRhs (..)
  , Entity (..)
  )
import qualified LinkMetadata as LM
import ModuleCandidateRequest
  ( lifecycleCandidate
  , lifecycleWorkerShape
  , lowerLifecycleEntryMethods
  )
import ModuleRequest
  ( LifecycleClaim (..)
  , LifecycleLevel (..)
  , RefBodyAlt (..)
  , bodyAltLifecycleClaim
  )
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

local :: String -> Integer -> AstIdent
local name ordinal =
  AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)

caseBinderAs :: String -> Integer -> [String] -> AstBinder
caseBinderAs name ordinal reps = AstBinder (local name ordinal) (map AstRep reps) Nothing

soloBinderAs :: String -> Integer -> [String] -> AstBinder
soloBinderAs name ordinal reps = AstBinder (local name ordinal) (map AstRep reps) Nothing

intLit :: String -> AstArg
intLit value = AstLitArg (NumberLiteral "int" value)

word8Lit :: String -> AstArg
word8Lit value = AstLitArg (NumberLiteral "word8" value)

stateVar :: AstArg
stateVar = AstVar voidTokenIdent

realWorldVar :: AstArg
realWorldVar = AstVar realWorldTokenIdent

-- Threaded array names: each allocation/freeze/resize level binds a
-- fresh array variable, exactly as the retained worker rebinds its
-- buffers; downstream levels reference the bound name, never a free one.
arrX1, arrX2, arrX3 :: AstArg
arrX1 = AstVar (local "x1" 3)
arrX2 = AstVar (local "x2" 5)
arrX3 = AstVar (local "x3" 7)

-- Well-formed scrutinees replaying the retained worker's operand shapes.
allocScrut, writeScrut, touchScrut, readScrut, word2IntScrut, word8ToWordScrut :: AstExpr
allocScrut = AstOp (PrimOp "newAlignedPinnedByteArray#")
  [intLit "5", intLit "64", realWorldVar] [AstRep "unlifted"] Nothing
writeScrut = AstOp (PrimOp "writeWord8Array#")
  [arrX1, intLit "0", word8Lit "1", stateVar] [] Nothing
touchScrut = AstOp (PrimOp "touch#")
  [arrX3, stateVar] [] Nothing
readScrut = AstOp (PrimOp "readWord8Array#")
  [arrX3, intLit "0", stateVar] [AstRep "word8"] Nothing
-- Threads the L10 index value: the operand names the s2 binder bound
-- by the index level, never a free variable.
word8ToWordScrut = AstOp (PrimOp "word8ToWord#")
  [AstVar (local "s2" 10)] [AstRep "word"] Nothing

copyMutScrut, freezeScrut, copyByteScrut, resizeScrut, sizeofScrut, indexScrut :: AstExpr
copyMutScrut = AstOp (PrimOp "copyMutableByteArray#")
  [arrX1, intLit "0", arrX1, intLit "8", intLit "8", stateVar] [] Nothing
freezeScrut = AstOp (PrimOp "unsafeFreezeByteArray#")
  [arrX1, stateVar] [AstRep "unlifted"] Nothing
copyByteScrut = AstOp (PrimOp "copyByteArray#")
  [arrX1, intLit "0", arrX2, intLit "8", intLit "8", stateVar] [] Nothing
resizeScrut = AstOp (PrimOp "resizeMutableByteArray#")
  [arrX2, intLit "8", stateVar] [AstRep "unlifted"] Nothing
sizeofScrut = AstOp (PrimOp "getSizeofMutableByteArray#")
  [arrX3, stateVar] [AstRep "int"] Nothing
indexScrut = AstOp (PrimOp "indexWord8Array#")
  [arrX3, intLit "0"] [AstRep "word8"] Nothing

soloLevelAs :: String -> Integer -> [String] -> AstExpr -> AstExpr -> AstExpr
soloLevelAs name ordinal reps scrut rhs =
  AstCase scrut (caseBinderAs name ordinal reps) (MultiAlt 1)
    [AstAlt (DataAlt soloConIdent) [soloBinderAs name ordinal reps] rhs]

unitLevel :: AstExpr -> AstExpr -> AstExpr
unitLevel scrut rhs = AstCase scrut (caseBinderAs "s" 0 []) (MultiAlt 0)
  [AstAlt (DataAlt unitConIdent) [] rhs]

defaultLevelAs :: String -> Integer -> AstExpr -> [String] -> AstExpr -> AstExpr
defaultLevelAs name ordinal scrut reps rhs = case reps of
  (rep : _) -> AstCase scrut (caseBinderAs name ordinal reps) (PrimAlt (AstRep rep))
    [AstAlt DefaultAlt [] rhs]
  [] -> AstCase scrut (caseBinderAs name ordinal ["void"]) (PrimAlt (AstRep "void"))
    [AstAlt DefaultAlt [] rhs]

terminal :: AstExpr
terminal = AstLit (NumberLiteral "int" "1")

intFormal :: String -> Integer -> AstBinder
intFormal name ordinal = AstBinder (local name ordinal) [AstRep "int"] Nothing

-- The recognized fingerprint join: one [lifted] join point taking
-- exactly one [int] formal, dispatching default/10 over the last
-- default level's value and replaying a one-level tail.
goodJoin :: AstExpr
goodJoin = AstLetNoEscape False [joinBind] joinBody
  where
    joinBind = AstBind
      (AstBinder (local "$j" 0) [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "" [] [intFormal "arg" 0] joinTail Nothing Nothing)
    joinBody = AstCase (AstVar (local "s" 0)) (caseBinderAs "wild" 2 ["int"]) (PrimAlt (AstRep "int"))
      [ AstAlt DefaultAlt [] (AstApp (local "$j" 0) [intLit "0"])
      , AstAlt (LitAlt (NumberLiteral "int" "10")) [] (AstApp (local "$j" 0) [intLit "1"])
      ]
    joinTail = defaultLevelAs "t" 4
      (AstOp (PrimOp "+#") [AstVar (local "s" 0), intLit "1"] [AstRep "int"] Nothing)
      ["int"]
      (AstOp (PrimOp "+#") [AstVar (local "t" 4), intLit "2"] [AstRep "int"] Nothing)

-- Small synthetic lifecycle chains ending in the join terminal. Every
-- operand variable is bound: arrays by earlier Solo levels, words by
-- earlier default levels, the join scrutinee by the last default
-- level, and the tail by the join formal and its own step.
chain3j :: AstExpr
chain3j = soloLevelAs "x1" 3 ["unlifted"] allocScrut
  (unitLevel writeScrut
    (defaultLevelAs "s" 0 word2IntScrut' ["int"] goodJoin))
  where
    word2IntScrut' = AstOp (PrimOp "word2Int#")
      [AstVar (local "arg" 0)] [AstRep "int"] Nothing

-- Twelve levels exercising every distinct heap triple plus both word
-- fragments. copyMutable/copyByte share the copy triple and
-- read/indexWord8Array share the indexWord8 triple (reuse, not new
-- triples), so ten heap levels carry exactly eight distinct triples.
chain12j :: AstExpr
chain12j = soloLevelAs "x1" 3 ["unlifted"] allocScrut
  (unitLevel writeScrut
    (unitLevel copyMutScrut
      (soloLevelAs "x2" 5 ["unlifted"] freezeScrut
        (unitLevel copyByteScrut
          (soloLevelAs "x3" 7 ["unlifted"] resizeScrut
            (defaultLevelAs "s1" 8 sizeofScrut ["int"]
              (unitLevel touchScrut
                (soloLevelAs "w1" 9 ["word8"] readScrut
                  (defaultLevelAs "s2" 10 indexScrut ["word8"]
                    (defaultLevelAs "s3" 11 word8ToWordScrut ["word"]
                      (defaultLevelAs "s" 0 word2IntScrut' ["int"] goodJoin)))))))))))
  where
    word2IntScrut' = AstOp (PrimOp "word2Int#")
      [AstVar (local "s3" 11)] [AstRep "int"] Nothing

-- A synthetic worker document carrying one closure body, keyed on the
-- main:PinnedLifecycle.entry convention. The closure is reentrant
-- with an int result, matching the row the candidate pins.
entryIdent :: LM.Identity
entryIdent = LM.Identity "binding" "main" "PinnedLifecycle" "entry" "v" Nothing Nothing

topBinder :: AstBinder
topBinder = AstBinder
  (AstIdent BindingEntity (Just "main") (Just "PinnedLifecycle") "v" "entry" Nothing Nothing)
  [AstRep "lifted"] Nothing

workerDoc :: [AstBinder] -> AstExpr -> AstDoc
workerDoc formals body = AstDoc "2.2" "main" "PinnedLifecycle" []
  [AstBindGroup False [AstBind topBinder (AstClosure "reentrant" "" [] formals body (Just [AstRep "int"]) Nothing)]]
  [] [] []

-- Negative worker bodies: foreign primop, wrong arity, non-chain body.
foreignBody, arityBody, nonChainBody :: AstExpr
foreignBody =
  let scrut = AstOp (PrimCall "ccall" "myPrim") [] [AstRep "void"] Nothing
  in AstCase scrut (caseBinderAs "s" 0 []) (MultiAlt 0) [AstAlt (DataAlt unitConIdent) [] terminal]
arityBody =
  let bad = AstOp (PrimOp "touch#") [AstVar (local "a" 1), stateVar, stateVar] [] Nothing
  in unitLevel bad terminal
nonChainBody = terminal

-- The lowering input: label 7 becomes name b7; the single [int] formal
-- replays the join formal; hashes ride into the method for agreement.
goodFormals :: [AstBinder]
goodFormals = [intFormal "arg" 0]

mkInput :: [ChainLevel] -> AstExpr -> [AstBinder] -> LifecycleMethodInput
mkInput levels term formals = LifecycleMethodInput
  entryIdent "hs/main/PinnedLifecycle" 7 (replicate 64 'a') (replicate 64 'b')
  formals levels term

lowerWith :: [ChainLevel] -> AstExpr -> [AstBinder] -> Either String FinishedMethod
lowerWith levels term formals = lowerLifecycleEntry (mkInput levels term formals)

withClassified :: AstExpr -> ([ChainLevel] -> AstExpr -> Bool) -> Bool
withClassified body f = case classifyLifecycleChain body of
  Right (levels, term) -> f levels term
  Left _ -> False

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

mutateHead :: (ChainLevel -> ChainLevel) -> [ChainLevel] -> [ChainLevel]
mutateHead _ [] = []
mutateHead f (level : rest) = f level : rest

heapTriple :: HeapCall -> (String, String, String)
heapTriple (HeapCall owner name desc) = (owner, name, desc)

-- (1) Worker-shape positive: the synthetic worker doc admits, the small
-- chain classifies with proved rows, and the admitted set is exactly the
-- twelve documented names.
checkWorkerPositive :: Bool
checkWorkerPositive =
  lifecycleWorkerShape (workerDoc [intFormal "ds" 1] chain3j) entryIdent
  && withClassified chain3j (\levels term ->
    map clPrim levels == ["newAlignedPinnedByteArray#", "writeWord8Array#", "word2Int#"]
      && map (psName . clSig) levels == map clPrim levels
      && term == goodJoin
      && admittedChainPrimops ==
        [ "newAlignedPinnedByteArray#"
        , "writeWord8Array#"
        , "copyMutableByteArray#"
        , "unsafeFreezeByteArray#"
        , "readWord8Array#"
        , "copyByteArray#"
        , "resizeMutableByteArray#"
        , "getSizeofMutableByteArray#"
        , "touch#"
        , "indexWord8Array#"
        , "word8ToWord#"
        , "word2Int#"
        ])

-- (2) Negative: foreign primop body refused.
checkWorkerForeign :: Bool
checkWorkerForeign = not (lifecycleWorkerShape (workerDoc [intFormal "ds" 1] foreignBody) entryIdent)

-- (3) Negative: wrong-arity body refused.
checkWorkerArity :: Bool
checkWorkerArity = not (lifecycleWorkerShape (workerDoc [intFormal "ds" 1] arityBody) entryIdent)

-- (4) Negative: non-chain body refused.
checkWorkerNonChain :: Bool
checkWorkerNonChain = not (lifecycleWorkerShape (workerDoc [intFormal "ds" 1] nonChainBody) entryIdent)

-- (5) Lowering positive: the method descriptor and b<label> name.
checkMethodIdentity :: Bool
checkMethodIdentity = withClassified chain3j (\levels term ->
  case lowerWith levels term goodFormals of
    Right method ->
      fmDescriptor method == "(Lghcjvm/rts/Fiber;)I"
        && fmName method == "b7"
    Left _ -> False)

-- (6) Lowering positive: FUNCTION info with formal arity 1 and one
-- incoming word, maxLocals >= 2, every load/store slot below maxLocals,
-- and word-store slots even.
checkMethodInfo :: Bool
checkMethodInfo = withClassified chain3j (\levels term ->
  case lowerWith levels term goodFormals of
    Right method -> case fmInfos method of
      [info] ->
        miKind info == Function
          && miFormalArity info == 1
          && miIncomingW info == 1
          && fmMaxLocals method >= 2
          && all (< fmMaxLocals method) (concatMap opSlots (fmCode method))
          && all even (concatMap opWordStoreSlots (fmCode method))
      _ -> False
    Left _ -> False)

opSlots :: FinishedOp -> [Int]
opSlots op = case op of
  FLoadWord slot -> [slot]
  FLoadRef slot -> [slot]
  FLoadInt slot -> [slot]
  FStoreWord slot -> [slot]
  FStoreRef slot -> [slot]
  FStoreInt slot -> [slot]
  _ -> []

opWordStoreSlots :: FinishedOp -> [Int]
opWordStoreSlots (FStoreWord slot) = [slot]
opWordStoreSlots _ = []

opLabels :: FinishedOp -> [String]
opLabels (FLabel name) = [name]
opLabels _ = []

opTargets :: FinishedOp -> [String]
opTargets (FGoto target) = [target]
opTargets (FIfNe target) = [target]
opTargets (FIfEq target) = [target]
opTargets (FIfLt target) = [target]
opTargets _ = []

-- (7) Lowering positive: labels defined and unique with no dangling
-- branch target, ending in FLdcInt 2/FIReturn.
checkMethodTail :: Bool
checkMethodTail = withClassified chain3j (\levels term ->
  case lowerWith levels term goodFormals of
    Right method ->
      let code = fmCode method
          labels = concatMap opLabels code
      in nub labels == labels
        && all (`elem` labels) (concatMap opTargets code)
        && drop (length code - 2) code == [FLdcInt 2, FIReturn]
    Left _ -> False)

-- (8) Lowering triple set: ten heap levels over the 12-level chain emit
-- exactly the admitted eight triples; the copy and indexWord8 triples
-- repeat by reuse, never by a ninth triple.
checkTripleSet :: Bool
checkTripleSet = withClassified chain12j (\levels term ->
  case lowerWith levels term goodFormals of
    Right method ->
      let emitted = lifecycleMethodTriples method
      in length emitted == 10
        && sort (nub emitted) == sort lifecycleAdmittedTriples
        && length lifecycleAdmittedTriples == 8
    Left _ -> False)

-- (9) Triple agreement: the method replays exactly the classified heap
-- calls in emission order, and only heap levels stay blocked.
checkTripleAgreement :: Bool
checkTripleAgreement = withClassified chain3j (\levels term ->
  case lowerWith levels term goodFormals of
    Right method ->
      lifecycleMethodTriples method == map (heapTriple . snd) (chainHeapCalls levels)
        && map (levelBlocked . lifecycleEmission) levels == [True, True, False]
    Left _ -> False)

-- (10) Refusal: unknown value operand (no level binds it, the formal is
-- not named).
checkRefuseOperand :: Bool
checkRefuseOperand = withClassified chain3j (\levels term ->
  let badArgs level = level
        { clArgs = [AstVar (local "zz" 9), intLit "64", realWorldVar] }
  in isLeft (lowerWith (mutateHead badArgs levels) term goodFormals))

-- (11) Refusal: bad literal type at an int position.
checkRefuseLit :: Bool
checkRefuseLit = withClassified chain3j (\levels term ->
  let badArgs level = level
        { clArgs =
          [ arrX1
          , AstLitArg (NumberLiteral "word" "0")
          , word8Lit "1"
          , stateVar
          ] }
      rewrite level
        | clPrim level == "writeWord8Array#" = badArgs level
        | otherwise = level
  in isLeft (lowerWith (map rewrite levels) term goodFormals))

-- (12) Refusal: binder-layout mismatch (Solo level with no value binder).
checkRefuseBinder :: Bool
checkRefuseBinder = withClassified chain3j (\levels term ->
  let noBinder level = level { clBinders = [] }
      rewrite level
        | clPrim level == "newAlignedPinnedByteArray#" = noBinder level
        | otherwise = level
  in isLeft (lowerWith (map rewrite levels) term goodFormals))

-- (13) Refusal: word fragment over a lifted reference (lane mismatch),
-- non-LNE terminal, and wrong join arity (two formals for the
-- single-[int]-formal join).
checkRefuseMismatch :: Bool
checkRefuseMismatch = withClassified chain3j (\levels term ->
  let badLane level = level { clArgs = [arrX1] }
      rewrite level
        | clPrim level == "word2Int#" = badLane level
        | otherwise = level
  in isLeft (lowerWith (map rewrite levels) term goodFormals)
    && isLeft (lowerWith levels terminal goodFormals)
    && isLeft (lowerWith levels term [intFormal "x" 0, intFormal "y" 1]))

-- (14) Candidate agreement: shape admits exactly when lowering succeeds,
-- with the owner and both hashes replayed into the method.
checkCandidate :: Bool
checkCandidate =
  lifecycleWorkerShape (workerDoc [intFormal "ds" 1] chain3j) entryIdent
  && withClassified chain3j (\levels term ->
    case lowerWith levels term goodFormals of
      Right method ->
        fmOwner method == "hs/main/PinnedLifecycle"
          && fmDocHash method == replicate 64 'a'
          && fmSrcHash method == replicate 64 'b'
      Left _ -> False)
  && not (lifecycleWorkerShape (workerDoc [intFormal "ds" 1] foreignBody) entryIdent)

-- (15) Full candidate round trip: the request row pins the FUNCTION1
-- int worker (kind, arity, spells, empty refs/captures, claim rows
-- mirroring the classified levels with solo/unit/default tags and the
-- fingerprint-join-blocked terminal), and the envelope entry point
-- re-derives the same method from the alternative.
checkCandidateRoundTrip :: Bool
checkCandidateRoundTrip =
  case lifecycleCandidate doc entryIdent 7 owner docHash srcHash of
    Right alt ->
      rbaKind alt == Function
        && rbaArity alt == 1
        && rbaInfoIndex alt == 7
        && null (rbaRefs alt)
        && null (rbaCaptures alt)
        && rbaArgSpells alt == ["int"]
        && rbaResultReps alt == ["int"]
        && case bodyAltLifecycleClaim alt of
          Just claim ->
            lcTerminal claim == "fingerprint-join-blocked"
              && map llPrim (lcLevels claim) == ["newAlignedPinnedByteArray#", "writeWord8Array#", "word2Int#"]
              && map llAlt (lcLevels claim) == ["solo", "unit", "default"]
              && case lowerLifecycleEntryMethods doc owner docHash srcHash alt of
                Right [method] ->
                  fmBinding method == entryIdent
                    && fmOwner method == owner
                    && fmName method == "b7"
                    && fmDescriptor method == "(Lghcjvm/rts/Fiber;)I"
                    && lifecycleMethodTriples method == map (heapTriple . snd) (chainHeapCalls levels0)
                _ -> False
          Nothing -> False
    Left _ -> False
  where
    doc = workerDoc [intFormal "ds" 1] chain3j
    owner = "hs/main/PinnedLifecycle"
    docHash = replicate 64 'a'
    srcHash = replicate 64 'b'
    levels0 = case classifyLifecycleChain chain3j of
      Right (found, _) -> found
      Left _ -> []

checks :: [(String, Bool)]
checks =
  [ ("worker-shape positive on synthetic lifecycle chain", checkWorkerPositive)
  , ("worker-shape refuses foreign primop", checkWorkerForeign)
  , ("worker-shape refuses wrong arity", checkWorkerArity)
  , ("worker-shape refuses non-chain body", checkWorkerNonChain)
  , ("lowering method descriptor and b<label> name", checkMethodIdentity)
  , ("lowering FUNCTION info with formal arity 1 and incoming 1", checkMethodInfo)
  , ("lowering labels defined and unique ending FLdcInt 2/FIReturn", checkMethodTail)
  , ("lowering triple set exactly the admitted eight", checkTripleSet)
  , ("lowering triples agree with the classified chain", checkTripleAgreement)
  , ("lowering refuses unknown value operand", checkRefuseOperand)
  , ("lowering refuses bad literal type", checkRefuseLit)
  , ("lowering refuses binder-layout mismatch", checkRefuseBinder)
  , ("lowering refuses lane mismatch, bad terminal and join arity", checkRefuseMismatch)
  , ("candidate shape and lowering agree with hash replay", checkCandidate)
  , ("candidate round trip pins row and re-derives method", checkCandidateRoundTrip)
  ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  outcomes <- mapM (\(name, passed) -> do
    (if passed then putStrLn ("PASS " ++ name)
      else hPutStrLn stderr ("FAIL " ++ name))
    return passed) checks
  putStrLn (show (length (filter id outcomes)) ++ "/" ++ show (length outcomes) ++ " synthetic checks")
  if and outcomes
    then putStrLn ("ByteArrayLifecycleLowerCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
