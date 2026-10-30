-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source-only checks of the ByteArray lifecycle native contract.
-- Source-only and UNRUN: this file has never been compiled or executed here;
-- no toolchain was launched to author it (no ghc, runghc, make, nix, or java).
-- It builds synthetic 'AstExpr' chains only: no fixture files, no JSON parsing.
-- The pinned @PinnedLifecycle.entry@ program stays the later Root-owned
-- native/JAR differential; nothing here executes or lowers a program.
--
-- Future Root-leased build (do NOT run here; the Makefile seam is Root-owned):
--   make native-bytearray-lifecycle-chain-check-build
-- which must mirror the native-int-chain-check-build target, i.e. build with
-- the pinned GHC via
--   "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages
--     -package base -inative-hs/plan-bytearray-lifecycle -inative-hs/jstg-ast
--     -main-is Main native-hs/plan-bytearray-lifecycle/ByteArrayLifecycleChainCheck.hs
-- and then run the resulting binary under the existing bounded sandbox.
module Main (main) where

import ByteArrayLifecycleChain
import Data.List (isInfixOf)
import Jstg.Ast
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

local :: String -> Integer -> AstIdent
local name ordinal =
  AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)

caseBinder :: [String] -> AstBinder
caseBinder reps = AstBinder (local "s" 0) (map AstRep reps) Nothing

intLit :: String -> AstArg
intLit value = AstLitArg (NumberLiteral "int" value)

word8Lit :: String -> AstArg
word8Lit value = AstLitArg (NumberLiteral "word8" value)

stateVar :: AstArg
stateVar = AstVar voidTokenIdent

realWorldVar :: AstArg
realWorldVar = AstVar realWorldTokenIdent

-- Well-formed scrutinees replaying the retained worker's operand shapes.
allocScrut, writeScrut, touchScrut, readScrut, word2IntScrut :: AstExpr
allocScrut = AstOp (PrimOp "newAlignedPinnedByteArray#")
  [intLit "5", intLit "64", realWorldVar] [AstRep "unlifted"] Nothing
writeScrut = AstOp (PrimOp "writeWord8Array#")
  [AstVar (local "a" 1), intLit "0", word8Lit "1", stateVar] [] Nothing
touchScrut = AstOp (PrimOp "touch#")
  [AstVar (local "a" 1), stateVar] [] Nothing
readScrut = AstOp (PrimOp "readWord8Array#")
  [AstVar (local "a" 1), intLit "0", stateVar] [AstRep "word8"] Nothing
word2IntScrut = AstOp (PrimOp "word2Int#")
  [AstVar (local "w" 2)] [AstRep "int"] Nothing

soloBinder :: [String] -> AstBinder
soloBinder reps = AstBinder (local "x" 3) (map AstRep reps) Nothing

soloLevel, unitLevel :: AstExpr -> AstExpr -> AstExpr
defaultLevel :: AstExpr -> [String] -> AstExpr -> AstExpr
soloLevel scrut rhs = AstCase scrut (caseBinder ["unlifted"]) (MultiAlt 1)
  [AstAlt (DataAlt soloConIdent) [soloBinder ["unlifted"]] rhs]
unitLevel scrut rhs = AstCase scrut (caseBinder []) (MultiAlt 0)
  [AstAlt (DataAlt unitConIdent) [] rhs]
defaultLevel scrut reps rhs = AstCase scrut (caseBinder reps) (PrimAlt (AstRep (head reps)))
  [AstAlt DefaultAlt [] rhs]

terminal :: AstExpr
terminal = AstLit (NumberLiteral "int" "1")

caseRepsOf :: ChainLevel -> [String]
caseRepsOf = map repSpelling . binderReps . clCaseBinder

refusedWith :: String -> Either String a -> Bool
refusedWith fragment (Left why) = fragment `isInfixOf` why
refusedWith _ (Right _) = False

-- (1) Positive mixed Solo/Unit/Default chain with proved rows: the levels
-- carry their verified signature rows and consumed alternative kinds.
checkMixed :: Bool
checkMixed = case classifyLifecycleChain chain of
  Right (levels, term) ->
    map clPrim levels == ["newAlignedPinnedByteArray#", "writeWord8Array#", "word2Int#"]
      && map clAlt levels == [AltSolo, AltUnit, AltDefault]
      && map (psName . clSig) levels == map clPrim levels
      && map caseRepsOf levels == [["unlifted"], [], ["int"]]
      && term == terminal
      && lifecycleChainShape chain
  Left _ -> False
  where
    chain = soloLevel allocScrut
      (unitLevel writeScrut
        (defaultLevel word2IntScrut ["int"] terminal))

-- (2) Positive single Solo read level with a value binder.
checkSingle :: Bool
checkSingle = case classifyLifecycleChain body of
  Right (levels, term) -> length levels == 1
    && clAlt (head levels) == AltSolo
    && clPrim (head levels) == "readWord8Array#"
    && map repSpelling (binderReps (head (clBinders (head levels)))) == ["word8"]
    && term == terminal
    && lifecycleChainShape body
  Left _ -> False
  where
    body = AstCase readScrut (caseBinder ["word8"]) (MultiAlt 1)
      [AstAlt (DataAlt soloConIdent) [soloBinder ["word8"]] terminal]

-- (3) Negative: foreign scrutinee refused with the level named.
checkForeign :: Bool
checkForeign = refusedWith "level 1" (classifyLifecycleChain body)
  where
    scrut = AstOp (ForeignStatic "ccall" "unsafe" "myPrim" True) [] [AstRep "void"] Nothing
    body = AstCase scrut (caseBinder []) (MultiAlt 0) [AstAlt (DataAlt unitConIdent) [] terminal]

-- (4) Negative: multi-alternative case refused.
checkMulti :: Bool
checkMulti = refusedWith "single-alternative" (classifyLifecycleChain body)
  where
    alts = [AstAlt (DataAlt unitConIdent) [] terminal, AstAlt (DataAlt unitConIdent) [] terminal]
    body = AstCase touchScrut (caseBinder []) (MultiAlt 0) alts

-- (5) Negative: non-case body refused, with the shape predicate false.
checkNonCase :: Bool
checkNonCase = refusedWith "not a primop case chain" (classifyLifecycleChain terminal)
  && not (lifecycleChainShape terminal)

-- (6) Boundary: exactly 128 levels admitted; 129 levels refused. Both use
-- well-formed touch# levels so only the bound is exercised.
touchLevel :: AstExpr -> AstExpr
touchLevel = unitLevel touchScrut

deepChain :: Int -> AstExpr
deepChain n = foldr ($) terminal (replicate n touchLevel)

checkBound128 :: Bool
checkBound128 = case classifyLifecycleChain (deepChain 128) of
  Right (levels, term) -> length levels == 128 && term == terminal
  Left _ -> False

checkBound129 :: Bool
checkBound129 = refusedWith "exceeds 128" (classifyLifecycleChain (deepChain 129))

-- (7) Negative: foreign same-name constructor refused despite the matching
-- short name; full identity proof replaces the old short-name check.
checkForeignCon :: Bool
checkForeignCon = refusedWith "unadmitted constructor identity"
  (classifyLifecycleChain body)
  where
    evil = AstIdent ConstructorEntity (Just "evil-unit") (Just "Evil.Module") "d" "MkSolo#" Nothing Nothing
    body = AstCase allocScrut (caseBinder ["unlifted"]) (MultiAlt 1)
      [AstAlt (DataAlt evil) [soloBinder ["unlifted"]] terminal]

-- (8) Negative: per-primop signature mismatches refuse with level named.
checkArity :: Bool
checkArity = refusedWith "expects 2 arguments" (classifyLifecycleChain body)
  where
    bad = AstOp (PrimOp "touch#") [AstVar (local "a" 1), stateVar, stateVar] [] Nothing
    body = unitLevel bad terminal

checkResultReps :: Bool
checkResultReps = refusedWith "result disagrees" (classifyLifecycleChain body)
  where
    bad = AstOp (PrimOp "writeWord8Array#")
      [AstVar (local "a" 1), intLit "0", word8Lit "1", stateVar] [AstRep "word8"] Nothing
    body = AstCase bad (caseBinder ["word8"]) (MultiAlt 0)
      [AstAlt (DataAlt unitConIdent) [] terminal]

checkAltType :: Bool
checkAltType = refusedWith "alternative layout disagrees" (classifyLifecycleChain body)
  where
    body = AstCase allocScrut (caseBinder ["unlifted"]) (MultiAlt 0)
      [AstAlt (DataAlt soloConIdent) [soloBinder ["unlifted"]] terminal]

checkBinderLayout :: Bool
checkBinderLayout = refusedWith "binder layout disagrees" (classifyLifecycleChain body)
  where
    body = AstCase allocScrut (caseBinder ["unlifted"]) (MultiAlt 1)
      [AstAlt (DataAlt soloConIdent) [] terminal]

checkCaseBinder :: Bool
checkCaseBinder = refusedWith "case binder disagrees" (classifyLifecycleChain body)
  where
    body = AstCase allocScrut (caseBinder []) (MultiAlt 1)
      [AstAlt (DataAlt soloConIdent) [AstBinder (local "x" 3) [] Nothing] terminal]

checkStateToken :: Bool
checkStateToken = refusedWith "state token is not void#"
    (classifyLifecycleChain badVoid)
  && refusedWith "state token is not realWorld#"
    (classifyLifecycleChain badRealWorld)
  where
    badTouch = AstOp (PrimOp "touch#") [AstVar (local "a" 1), realWorldVar] [] Nothing
    badVoid = unitLevel badTouch terminal
    badAlloc = AstOp (PrimOp "newAlignedPinnedByteArray#")
      [intLit "5", intLit "64", stateVar] [AstRep "unlifted"] Nothing
    badRealWorld = soloLevel badAlloc terminal

checkLitType :: Bool
checkLitType = refusedWith "expects an int literal operand"
  (classifyLifecycleChain body)
  where
    badWrite = AstOp (PrimOp "writeWord8Array#")
      [AstVar (local "a" 1), AstLitArg (NumberLiteral "word" "0"), word8Lit "1", stateVar] [] Nothing
    body = unitLevel badWrite terminal

-- (9) Word-fragment reuse: word8ToWord# carries the SizedWordCast mask
-- contract, word2Int# is identity, heap primops need no Java emitter here.
checkFragments :: Bool
checkFragments =
  lifecycleWordFragment "word8ToWord#"
    == Just (WordFragment "word8ToWord#" "word8" "word" (Just 255))
  && lifecycleWordFragment "word2Int#"
    == Just (WordFragment "word2Int#" "word" "int" Nothing)
  && lifecycleWordFragment "writeWord8Array#" == Nothing
  && lifecycleWordFragment "plusWord#" == Nothing

-- (10) Emission contract: word levels and keep-alive need no extension;
-- heap levels name exact triples and stay blocked.
checkEmission :: Bool
checkEmission = case classifyLifecycleChain chain of
  Right (levels, _) ->
    map (levelBlocked . lifecycleEmission) levels == [True, True, False, False]
      && chainHeapCalls levels ==
        [ (1, HeapCall "ghcjvm.rts.ByteArrayOps" "newAlignedPinnedByteArray" "(JJ)Lghcjvm/rts/ByteArray;")
        , (2, HeapCall "ghcjvm.rts.ByteArrayOps" "writeWord8" "(Ljava/lang/Object;JJ)V")
        ]
  Left _ -> False
  where
    chain = soloLevel allocScrut
      (unitLevel writeScrut
        (unitLevel touchScrut
          (defaultLevel word2IntScrut ["int"] terminal)))

-- (11) Terminal gate: the recognized let-no-escape join stays blocked as
-- the milestone-2 boundary; anything else is an unexpected terminal.
-- Both refuse downstream; the verdict names the follow-up.
joinTerminal :: AstExpr
joinTerminal = AstLetNoEscape False [joinBind] terminal
  where
    joinBind = AstBind
      (AstBinder (local "$j" 0) [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "" [] [AstBinder (local "arg" 0) [AstRep "int"] Nothing]
        terminal Nothing Nothing)

checkTerminal :: Bool
checkTerminal =
  classifyLifecycleTerminal joinTerminal == FingerprintJoinBlocked
  && classifyLifecycleTerminal terminal == UnexpectedTerminal
  && classifyLifecycleTerminal (AstLetNoEscape False [] terminal) == UnexpectedTerminal

-- (12) The admitted set is exactly the twelve documented names.
checkAdmitted :: Bool
checkAdmitted = admittedChainPrimops ==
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
  ]

checks :: [(String, Bool)]
checks =
  [ ("mixed Solo/Unit/Default chain with proved rows", checkMixed)
  , ("single Solo read level with value binder", checkSingle)
  , ("foreign scrutinee refused with level", checkForeign)
  , ("multi-alternative case refused", checkMulti)
  , ("non-case body refused with shape False", checkNonCase)
  , ("exactly 128 levels admitted", checkBound128)
  , ("129 levels refused", checkBound129)
  , ("foreign same-name constructor refused", checkForeignCon)
  , ("arity mismatch refused", checkArity)
  , ("result reps mismatch refused", checkResultReps)
  , ("alt-type mismatch refused", checkAltType)
  , ("alt binder layout mismatch refused", checkBinderLayout)
  , ("case binder mismatch refused", checkCaseBinder)
  , ("wrong state token refused", checkStateToken)
  , ("wrong literal type refused", checkLitType)
  , ("word fragments reuse native contracts", checkFragments)
  , ("emission triples exact and heap-blocked", checkEmission)
  , ("fingerprint join blocked, other terminals unexpected", checkTerminal)
  , ("admitted set is exactly the 12 names", checkAdmitted)
  ]

main :: IO ()
main = do
  mapM_ (\(name, passed) -> if passed then putStrLn ("PASS " ++ name)
    else hPutStrLn stderr ("FAIL " ++ name)) checks
  let failures = [name | (name, passed) <- checks, not passed]
  if null failures
    then putStrLn ("ByteArrayLifecycleChainCheck: " ++ show (length checks) ++ " checks passed")
    else exitFailure
