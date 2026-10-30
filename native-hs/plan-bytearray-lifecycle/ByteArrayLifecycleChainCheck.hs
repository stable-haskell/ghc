-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source-only checks of the ByteArray lifecycle chain contract.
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

con :: String -> AstIdent
con name =
  AstIdent ConstructorEntity (Just "ghc-prim") (Just "GHC.Prim") "d" name Nothing Nothing

caseBinder :: [String] -> AstBinder
caseBinder reps = AstBinder (local "s" 0) (map AstRep reps) Nothing

primScrut :: String -> AstExpr
primScrut name = AstOp (PrimOp name) [] [AstRep "void"] Nothing

solo, unit :: AstAltCon
solo = DataAlt (con "MkSolo#")
unit = DataAlt (con "(##)")

level :: String -> [String] -> AstAltCon -> AstExpr -> AstExpr
level prim caseReps altCon rhs = AstCase (primScrut prim) (caseBinder caseReps)
  (PrimAlt (AstRep "void")) [AstAlt altCon [] rhs]

terminal :: AstExpr
terminal = AstLit (NumberLiteral "int" "1")

caseRepsOf :: ChainLevel -> [String]
caseRepsOf = map repSpelling . binderReps . clCaseBinder

refusedWith :: String -> Either String a -> Bool
refusedWith fragment (Left why) = fragment `isInfixOf` why
refusedWith _ (Right _) = False

-- (1) Positive 3-level mixed Solo/Unit/Default chain: 3 ordered levels plus
-- the terminal, with the shape predicate holding. Case binders: Solo carries
-- the produced value (['unlifted']), Unit binds state only ([] for VOID),
-- Default carries the pure value (['word8']).
checkMixed :: Bool
checkMixed = case classifyLifecycleChain chain of
  Right (levels, term) ->
    map clPrim levels
      == ["newAlignedPinnedByteArray#", "writeWord8Array#", "word2Int#"]
      && map clAlt levels == [AltSolo, AltUnit, AltDefault]
      && map caseRepsOf levels == [["unlifted"], [], ["word8"]]
      && term == terminal
      && lifecycleChainShape chain
  Left _ -> False
  where
    chain = level "newAlignedPinnedByteArray#" ["unlifted"] solo
      (level "writeWord8Array#" [] unit
        (level "word2Int#" ["word8"] DefaultAlt terminal))

-- (2) Positive single default-alt pure level (word2Int#), case binder ['word8'].
checkSingle :: Bool
checkSingle = case classifyLifecycleChain body of
  Right (levels, term) -> length levels == 1
    && clAlt (head levels) == AltDefault
    && clPrim (head levels) == "word2Int#"
    && caseRepsOf (head levels) == ["word8"]
    && term == terminal
    && lifecycleChainShape body
  Left _ -> False
  where body = level "word2Int#" ["word8"] DefaultAlt terminal

-- (3) Negative: foreign scrutinee refused with the level named.
checkForeign :: Bool
checkForeign = refusedWith "level 1" (classifyLifecycleChain body)
  where
    scrut = AstOp (ForeignStatic "ccall" "unsafe" "myPrim" True) [] [AstRep "void"] Nothing
    body = AstCase scrut (caseBinder []) (PrimAlt (AstRep "void")) [AstAlt unit terminal]

-- (4) Negative: multi-alternative case refused.
checkMulti :: Bool
checkMulti = refusedWith "single-alternative" (classifyLifecycleChain body)
  where
    alts = [AstAlt solo [] terminal, AstAlt unit [] terminal]
    body = AstCase (primScrut "touch#") (caseBinder [])
      (PrimAlt (AstRep "void")) alts

-- (5) Negative: non-case body refused, with the shape predicate false.
checkNonCase :: Bool
checkNonCase = refusedWith "not a primop case chain" (classifyLifecycleChain terminal)
  && not (lifecycleChainShape terminal)

-- (6) Boundary: let-no-escape value returned as the terminal, never admitted
-- as a level.
checkLetNoEscape :: Bool
checkLetNoEscape = case classifyLifecycleChain body of
  Right (levels, term) -> length levels == 1
    && clPrim (head levels) == "touch#"
    && term == join
    && lifecycleChainShape body
  Left _ -> False
  where
    join = AstLetNoEscape False [] terminal
    body = level "touch#" [] unit join

-- (7) Boundary: literal-alternative and primcall-scrutinee refusals.
checkLitAlt :: Bool
checkLitAlt = refusedWith "literal"
  (classifyLifecycleChain (level "touch#" [] (LitAlt (NumberLiteral "int" "0")) terminal))

checkPrimCall :: Bool
checkPrimCall = refusedWith "primcall or foreign" (classifyLifecycleChain body)
  where
    scrut = AstOp (PrimCall "f" "u") [] [AstRep "void"] Nothing
    body = AstCase scrut (caseBinder []) (PrimAlt (AstRep "void")) [AstAlt unit terminal]

-- Unadmitted PrimOp name refused with the primop and level named.
checkUnadmitted :: Bool
checkUnadmitted = refusedWith "plusWord#" (classifyLifecycleChain body)
  && refusedWith "level 1" (classifyLifecycleChain body)
  where body = level "plusWord#" ["unlifted"] solo terminal

-- (8) The admitted set is exactly the twelve documented names.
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
  [ ("mixed 3-level Solo/Unit/Default chain", checkMixed)
  , ("single default-alt pure level", checkSingle)
  , ("foreign scrutinee refused with level", checkForeign)
  , ("multi-alternative case refused", checkMulti)
  , ("non-case body refused with shape False", checkNonCase)
  , ("let-no-escape returned as terminal", checkLetNoEscape)
  , ("literal alternative refused", checkLitAlt)
  , ("primcall scrutinee refused", checkPrimCall)
  , ("unadmitted primop name refused", checkUnadmitted)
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
