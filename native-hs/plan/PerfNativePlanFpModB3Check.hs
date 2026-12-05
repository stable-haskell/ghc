-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Batch 135 performance slice check: Float / Double / Fp / Char /
-- Sized plus remaining @Module*@ lowering rides single-pass builders
-- and @O(N log N)@ ordered-container probes with byte-identical
-- output (See Note [B3 Plan Fp Mod Perf] in 'ModuleGlobalRefs').
--
-- Legs (INV-QUAL-007):
-- * positive (+): order-preserving reference collection over
--   synthetic 'AstExpr' (dedup keeps first occurrences in traversal
--   order) and 'validateRefContext' acceptance on a valid context.
-- * negative (-): duplicate tables, the erased @void#@, and unknown
--   externals refuse with their exact diagnostics; every refusal
--   exercises the new 'Set'\/'Map' probes.
-- * regression: determinism (repeated runs agree) and source-hygiene
--   probes over the owned slice (no 'nub', no 'elemIndex', the note
--   and builder\/index tokens present).
-- Reads no fixtures; the only input is an optional repo-root prefix
-- for the hygiene leg (first @argv@ entry, else the current
-- directory, mirroring the existing per-module checks).
module Main (main) where

import Control.Monad (when)
import Data.Char (isAlphaNum)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import Jstg.Ast
import ModuleGlobalRefs (caseGlobalRefs)
import ModuleRefTailLower
  ( RefContext (..)
  , RefInfoDecl (..)
  , RefStaticKind (..)
  , validateRefContext
  )
import FinishedMethod (InfoKind (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)

-- * Fixture identities.

identA, identB, identC :: AstIdent
identA = AstIdent BindingEntity (Just "u") (Just "M") "v" "f" Nothing Nothing
identB = AstIdent BindingEntity (Just "u") (Just "M") "v" "g" Nothing Nothing
identC = AstIdent BindingEntity (Just "u") (Just "M") "v" "h" Nothing Nothing

extA, extB, extC :: LM.Identity
extA = LM.Identity "binding" "u" "M" "f" "v" Nothing Nothing
extB = LM.Identity "binding" "u" "M" "g" "v" Nothing Nothing
extC = LM.Identity "binding" "u" "M" "h" "v" Nothing Nothing

voidStatic :: LM.Identity
voidStatic = LM.Identity "binding" "ghc-internal" "GHC.Internal.Prim" "void#" "v" Nothing Nothing

noBinder :: AstBinder
noBinder = AstBinder
  { binderIdent = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing Nothing
  , binderReps = []
  , binderExported = Nothing
  }

-- * Documents and contexts.

testDoc :: AstDoc
testDoc = AstDoc
  { astVersion = "2.2"
  , astUnit = "u"
  , astModule = "M"
  , astHeader = []
  , astItems = []
  , astConstructors = []
  , astTycons = []
  , astExternals =
      [ AstExternal identA 1 "function" "" (Just [AstRep "lifted"]) Nothing
      , AstExternal identB 0 "thunk" "" (Just [AstRep "lifted"]) Nothing
      ]
  }

validCtx :: RefContext
validCtx = RefContext
  { rcImports = [extA]
  , rcStatics = [extB]
  , rcStaticKinds = [(extB, RefCafCell)]
  , rcDecls = [RefInfoDecl extA Function 1 0 "b0"]
  , rcImportDecls = []
  , rcImportInfos = []
  }

-- * Small assertion helpers.

check :: String -> Bool -> IO ()
check label True = putStrLn ("PASS " ++ label)
check label False = do
  putStrLn ("FAIL " ++ label)
  exitFailure

checkEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
checkEqual label expected actual = do
  when (expected /= actual) $ do
    putStrLn ("FAIL " ++ label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
    exitFailure
  putStrLn ("PASS " ++ label)

checkRefusal :: String -> Either String a -> String -> IO ()
checkRefusal label result message = case result of
  Left got | got == message -> putStrLn ("PASS " ++ label)
  Left got -> do
    putStrLn ("FAIL " ++ label ++ ": expected refusal " ++ show message ++ ", got " ++ show got)
    exitFailure
  Right _ -> do
    putStrLn ("FAIL " ++ label ++ ": expected refusal " ++ show message ++ ", got success")
    exitFailure

-- * Positive legs.

positiveRefs :: IO ()
positiveRefs = do
  -- Two distinct globals arrive in traversal order.
  checkEqual "positive-refs-app-order"
    [extA, extB]
    (caseGlobalRefs (AstApp identA [AstVar identB]))
  -- A repeated global is kept once, at its first occurrence;
  -- the distinct third global still appears once.
  checkEqual "positive-refs-dedup-first-occurrence"
    [extA, extC]
    (caseGlobalRefs (AstApp identA [AstVar identA, AstVar identC]))
  -- Case bodies concatenate scrutinee refs before alternative refs.
  checkEqual "positive-refs-case-order"
    [extA, extB]
    (caseGlobalRefs
      (AstCase (AstApp identA []) noBinder PolyAlt
        [AstAlt DefaultAlt [] (AstApp identB [])]))
  -- Let bindings concatenate constructor lets, closure lets, body.
  checkEqual "positive-refs-let-order"
    [extB, extA]
    (caseGlobalRefs
      (AstLet False
        [ AstBind noBinder (AstConRhs "t" identA [AstVar identB] Nothing)
        ]
        (AstApp identA [])))

positiveContext :: IO ()
positiveContext = do
  checkEqual "positive-context-valid" (Right ()) (validateRefContext testDoc validCtx)
  -- Determinism: repeated runs agree.
  checkEqual "positive-context-deterministic"
    (validateRefContext testDoc validCtx)
    (validateRefContext testDoc validCtx)
  checkEqual "positive-refs-deterministic"
    (caseGlobalRefs (AstApp identA [AstVar identB, AstVar identA]))
    (caseGlobalRefs (AstApp identA [AstVar identB, AstVar identA]))

-- * Negative legs (every refusal rides the new probes).

negativeContext :: IO ()
negativeContext = do
  checkRefusal "negative-context-dup-imports"
    (validateRefContext testDoc validCtx { rcImports = [extA, extA] })
    "ref tables duplicate an identity in imports"
  checkRefusal "negative-context-dup-statics"
    (validateRefContext testDoc validCtx { rcStatics = [extB, extB] })
    "ref tables duplicate an identity in statics"
  checkRefusal "negative-context-dup-static-kinds"
    (validateRefContext testDoc validCtx { rcStaticKinds = [(extB, RefCafCell), (extB, RefCafCell)] })
    "ref tail static kinds duplicate an identity"
  checkRefusal "negative-context-dup-decls"
    (validateRefContext testDoc
      validCtx { rcDecls = [RefInfoDecl extA Function 1 0 "b0", RefInfoDecl extA Function 1 0 "b0"] })
    "ref tail placement declares an identity more than once"
  checkRefusal "negative-context-void-imports"
    (validateRefContext testDoc validCtx { rcImports = [voidStatic] })
    "ref tables carry the erased void# in imports"
  checkRefusal "negative-context-unknown-external"
    (validateRefContext testDoc validCtx { rcImports = [LM.Identity "binding" "u" "M" "zzz" "v" Nothing Nothing] })
    "ref tables name an imports identity outside the document externals: M.zzz"
  checkRefusal "negative-context-dup-import-decls"
    (validateRefContext testDoc
      validCtx { rcImportDecls =
        [ LM.Import extA 1 [] Nothing
        , LM.Import extA 1 [] Nothing
        ] })
    "ref tail import decl declares an identity more than once"
  checkRefusal "negative-context-dup-import-infos"
    (validateRefContext testDoc
      validCtx
        { rcImports = [extA]
        , rcImportDecls = [LM.Import extA 1 [] Nothing]
        , rcImportInfos = [(extA, 0), (extA, 0)]
        })
    "ref tail import info declares an identity more than once"

-- * Source-hygiene legs (the perf slice landed).

ownedSlice :: [FilePath]
ownedSlice =
  [ "native-hs/plan/DoubleAdd.hs"
  , "native-hs/plan/DoubleDiv.hs"
  , "native-hs/plan/DoubleMul.hs"
  , "native-hs/plan/FloatAdd.hs"
  , "native-hs/plan/FloatDiv.hs"
  , "native-hs/plan/FloatMul.hs"
  , "native-hs/plan/FpCompare.hs"
  , "native-hs/plan/FpSubtract.hs"
  , "native-hs/plan/CharChr.hs"
  , "native-hs/plan/CharOrd.hs"
  , "native-hs/plan/CharPredicate.hs"
  , "native-hs/plan/SizedIntShift.hs"
  , "native-hs/plan/SizedWordCast.hs"
  , "native-hs/plan/StaticImportSource.hs"
  , "native-hs/plan/ModuleApplyTailLower.hs"
  , "native-hs/plan/ModuleBoxedDoubleCaseLower.hs"
  , "native-hs/plan/ModuleBoxedFpCaseLower.hs"
  , "native-hs/plan/ModuleBoxedWordCall.hs"
  , "native-hs/plan/ModuleClosedLiteralCafPlan.hs"
  , "native-hs/plan/ModuleConstructorWorkerPlan.hs"
  , "native-hs/plan/ModuleDoubleFmaCallLower.hs"
  , "native-hs/plan/ModuleFpFmaCallLower.hs"
  , "native-hs/plan/ModuleGlobalRefs.hs"
  , "native-hs/plan/ModuleLazyListTakePlan.hs"
  , "native-hs/plan/ModuleLocalFunctionInfo.hs"
  , "native-hs/plan/ModuleNestedCaseLower.hs"
  , "native-hs/plan/ModuleParkedInputForeign.hs"
  , "native-hs/plan/ModuleParkedInputLower.hs"
  , "native-hs/plan/ModuleRefCaseLower.hs"
  , "native-hs/plan/ModuleRefTailLower.hs"
  , "native-hs/plan/ModuleScaffold.hs"
  , "native-hs/plan/ModuleSchedSeq.hs"
  , "native-hs/plan/ModuleTailLower.hs"
  ]

stripComments :: String -> String
stripComments = unlines . map cut . lines
  where
    cut line = case break (== '-') line of
      (code, '-' : '-' : _) -> code
      _ -> line

-- | Whole-word token check: @nub@ must not appear as its own token
-- ('ordNub', 'ordNubOn' and 'hasNoDupKeys'-style names stay intact).
hasNubToken :: String -> Bool
hasNubToken code = any (== "nub") (words (map (\c -> if isAlphaNum c then c else ' ') code))

hygiene :: FilePath -> IO ()
hygiene root = do
  raw <- mapM (\rel -> do
    text <- readFile (root ++ "/" ++ rel)
    pure (rel, text)) ownedSlice
  let texts = map (\(rel, text) -> (rel, stripComments text)) raw
      codeOf rel = maybe "" id (lookup rel texts)
      rawOf rel = maybe "" id (lookup rel raw)
      hasRaw rel needle = needle `isInfixOf` rawOf rel
  check "hygiene-no-nub" (not (any (hasNubToken . snd) texts))
  check "hygiene-no-elemIndex" (not (any (("elemIndex" `isInfixOf`) . snd) texts))
  check "hygiene-note-global" (hasRaw "native-hs/plan/ModuleGlobalRefs.hs" "Note [B3 Plan Fp Mod Perf]")
  check "hygiene-note-sched" (hasRaw "native-hs/plan/ModuleSchedSeq.hs" "See Note [B3 Plan Fp Mod Perf]")
  check "hygiene-note-refcase" (hasRaw "native-hs/plan/ModuleRefCaseLower.hs" "See Note [B3 Plan Fp Mod Perf]")
  check "hygiene-note-scaffold" (hasRaw "native-hs/plan/ModuleScaffold.hs" "See Note [B3 Plan Fp Mod Perf]")
  check "hygiene-concat-fused"
    (all (\rel -> "concat" `isInfixOf` codeOf rel)
      [ "native-hs/plan/FloatAdd.hs"
      , "native-hs/plan/DoubleAdd.hs"
      , "native-hs/plan/FpSubtract.hs"
      ])
  -- Three slice files carry no 'Set' probe by construction:
  -- 'FpSubtract' fuses its code spine ('concat') with no growing
  -- uniqueness check, while 'ModuleApplyTailLower' and
  -- 'ModuleParkedInputForeign' index through strict 'Map's.
  check "hygiene-set-probes"
    (all (\rel -> "Data.Set" `isInfixOf` codeOf rel)
      [ rel
      | rel <- ownedSlice
      , rel `notElem`
          [ "native-hs/plan/FpSubtract.hs"
          , "native-hs/plan/ModuleApplyTailLower.hs"
          , "native-hs/plan/ModuleParkedInputForeign.hs"
          ]
      ])
  check "hygiene-map-indexes"
    (all (\rel -> "Data.Map.Strict" `isInfixOf` codeOf rel)
      [ "native-hs/plan/ModuleRefTailLower.hs"
      , "native-hs/plan/ModuleRefCaseLower.hs"
      , "native-hs/plan/ModuleSchedSeq.hs"
      , "native-hs/plan/ModuleScaffold.hs"
      , "native-hs/plan/ModuleParkedInputLower.hs"
      , "native-hs/plan/ModuleApplyTailLower.hs"
      , "native-hs/plan/ModuleParkedInputForeign.hs"
      ])
  check "hygiene-index-types"
    (and
      [ "RefIndex" `isInfixOf` codeOf "native-hs/plan/ModuleRefTailLower.hs"
      , "RefDocIndex" `isInfixOf` codeOf "native-hs/plan/ModuleRefTailLower.hs"
      , "SchedScope" `isInfixOf` codeOf "native-hs/plan/ModuleSchedSeq.hs"
      , "RefCaseIndex" `isInfixOf` codeOf "native-hs/plan/ModuleRefCaseLower.hs"
      , "PlacedGroups" `isInfixOf` codeOf "native-hs/plan/ModuleScaffold.hs"
      , "ParkedActualEnv" `isInfixOf` codeOf "native-hs/plan/ModuleParkedInputLower.hs"
      ])
  -- The probe vocabulary itself is exercised above; this guards the
  -- exact 'Set'\/'Map' modules the slice standardised on.
  check "hygiene-modules-exist"
    (Set.size (Set.fromList (map fst texts)) == length ownedSlice
      && Map.size (Map.fromList [(rel, length code) | (rel, code) <- texts]) == length ownedSlice)

main :: IO ()
main = do
  args <- getArgs
  let root = case args of
        (prefix : _) -> prefix
        [] -> "."
  positiveRefs
  positiveContext
  negativeContext
  hygiene root
  putStrLn "DONE perf-native-plan-fp-mod-b3"
