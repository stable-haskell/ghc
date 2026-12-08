-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'CaseValidate' slice (base only).
--
-- Usage: @CaseValidateCheck@ runs the embedded vectors; exit non-zero
-- on any unexpected verdict. @CaseValidateCheck --dump DIR@ writes one
-- @.json@ fragment per vector (the owned corpus aid under
-- @fixtures/case/@). @CaseValidateCheck FILE...@ prints one verdict
-- class per fragment file, exiting non-zero on any 'Fail'. The file's
-- selector comes from its basename prefix: @case-@, @alt-@,
-- @altcon-@, or @alttype-@.
--
-- Positive vectors are verbatim fragments of real pinned exported
-- documents (@tests\/primops\/fixtures\/datatag-small-O0.jstg.json@,
-- @eqaddr-O1.jstg.json@, @noduplicate-O0.jstg.json@); negative vectors
-- are wrong-shape mutants of those fragments (each refused);
-- out-of-slice vectors are nested shapes the callback defers (each
-- 'Uncovered', never a pass). The untouched Python\/schema oracle
-- (@jstg2\/validate.py@ against @schemas\/jstg-v2.schema.json@) is the
-- read-only reference every vector is derived from: each vector name
-- cites the oracle fixture or schema definition it mirrors.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base-4.22.0.0 only.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import CaseValidate (Recurse, validateAlt, validateAltCon, validateAltType, validateCase)
import Jstg.Json (JVal (..), parseJson)
import Validate (Verdict (..))

-- | Which slice function a vector exercises.
data Selector = SCase | SAlt | SAltCon | SAltType
  deriving (Eq, Show)

apply :: Selector -> JVal -> Verdict
apply SCase = validateCase stub
apply SAlt = validateAlt stub
apply SAltCon = validateAltCon
apply SAltType = validateAltType

-- | Test-double for the frozen recursion seam: the in-slice @lit@
-- shape passes (its deep check belongs to the expression slice, wired
-- by the parent later); @app@\/@con@\/@op@ pass shallowly for the same
-- reason; the recursive @case@\/@let@\/@let-no-escape@\/@tick@ shapes
-- and any unknown shape stay 'Uncovered'; a non-object or a
-- visibly broken in-slice node is a 'Fail'. This mirrors the
-- expression-slice boundary without depending on its internals.
stub :: Recurse
stub (JObj kvs) =
  case lookup "e" kvs of
    Just (JStr e)
      | e == "lit" -> Pass
      | e `elem` ["app", "con", "op"] ->
          case lookup "zzz" kvs of
            Just _ -> Fail "stub: broken in-slice shape"
            Nothing -> Pass
      | e `elem` ["case", "let", "let-no-escape", "tick"] ->
          Uncovered ("stub: recursive shape: " ++ e)
      | otherwise -> Uncovered ("stub: outside expression slice: " ++ e)
    _ -> Uncovered "stub: expression has no string e"
stub _ = Fail "stub: expression is not an object"

-- | Real pinned @prim@ case: @datatag-small-O0@ @mk@ body (default
-- plus @lit@ alts over a @prim int@ scrutinee).
pinnedPrimCase :: String
pinnedPrimCase =
  "{\"alt_type\":{\"rep\":\"int\",\"t\":\"prim\"},\"alts\":[{\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":{\"arg_reps\":[],\"args\":[],\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"False\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"e\":\"con\"}},{\"binders\":[],\"con\":{\"c\":\"lit\",\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"0\"}},\"rhs\":{\"arg_reps\":[],\"args\":[],\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"True\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"e\":\"con\"}}],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"ds\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int\"]},\"e\":\"case\",\"scrut\":{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}}"

-- | Real pinned @alg@ case: @eqaddr-O1@ single @data@ alt with a
-- bound payload variable.
pinnedAlgCase :: String
pinnedAlgCase =
  "{\"alt_type\":{\"t\":\"alg\",\"tycon\":{\"entity\":\"tycon\",\"module\":\"GHC.Internal.Types\",\"name\":\"Int\",\"ns\":\"t\",\"unit\":\"ghc-internal\"}},\"alts\":[{\"binders\":[{\"id\":{\"entity\":\"binding\",\"name\":\"v1\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int\"]}],\"con\":{\"c\":\"data\",\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"I#\",\"ns\":\"d\",\"unit\":\"ghc-internal\"}},\"rhs\":{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"v1\",\"ns\":\"v\",\"ord\":0}}}],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"v\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"module\":\"EqAddrExec\",\"name\":\"entry4\",\"ns\":\"v\",\"unit\":\"main\"}}}"

-- | Real pinned @multi@ case: @noduplicate-O0@ unboxed-tuple
-- scrutinee with an empty-@reps@ binder.
pinnedMultiCase :: String
pinnedMultiCase =
  "{\"alt_type\":{\"arity\":0,\"t\":\"multi\"},\"alts\":[{\"binders\":[],\"con\":{\"c\":\"data\",\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"(##)\",\"ns\":\"d\",\"unit\":\"ghc-internal\"}},\"rhs\":{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}}],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"ds\",\"ns\":\"v\",\"ord\":0},\"reps\":[]},\"e\":\"case\",\"scrut\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"module\":\"GHC.Internal.Prim\",\"name\":\"void#\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}}],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\"noDuplicate#\"},\"result_reps\":[]}}"

-- | (vector name, selector, expected class, document). Expected class
-- is one of @"pass"@, @"fail"@, @"uncovered"@.
vectors :: [(String, Selector, String, String)]
vectors =
  [ -- Real pinned fragments (datatag-small-O0, eqaddr-O1, noduplicate-O0).
    ("pos-case-prim", SCase, "pass", pinnedPrimCase)
  , ("pos-case-alg", SCase, "pass", pinnedAlgCase)
  , ("pos-case-multi", SCase, "pass", pinnedMultiCase)
  , ("pos-case-empty-alts", SCase, "pass", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("pos-alt-data", SAlt, "pass", "{\"binders\":[{\"id\":{\"entity\":\"binding\",\"name\":\"v1\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int\"]}],\"con\":{\"c\":\"data\",\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"I#\",\"ns\":\"d\",\"unit\":\"ghc-internal\"}},\"rhs\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("pos-alt-default", SAlt, "pass", "{\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("pos-altcon-default", SAltCon, "pass", "{\"c\":\"default\"}")
  , ("pos-altcon-data", SAltCon, "pass", "{\"c\":\"data\",\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"I#\",\"ns\":\"d\",\"unit\":\"ghc-internal\"}}")
  , ("pos-altcon-lit", SAltCon, "pass", "{\"c\":\"lit\",\"lit\":{\"l\":\"number\",\"type\":\"int\",\"value\":\"0\"}}")
  , ("pos-alttype-poly", SAltType, "pass", "{\"t\":\"poly\"}")
  , ("pos-alttype-multi", SAltType, "pass", "{\"arity\":0,\"t\":\"multi\"}")
  , ("pos-alttype-alg", SAltType, "pass", "{\"t\":\"alg\",\"tycon\":{\"entity\":\"tycon\",\"module\":\"GHC.Internal.Types\",\"name\":\"Int\",\"ns\":\"t\",\"unit\":\"ghc-internal\"}}")
  , ("pos-alttype-prim", SAltType, "pass", "{\"rep\":\"int\",\"t\":\"prim\"}")
  , ("pos-alttype-prim-vec", SAltType, "pass", "{\"rep\":\"vec:4:float\",\"t\":\"prim\"}")
  -- Wrong-shape mutants (each refused; mirrors the named oracle fixture).
  , ("neg-case-extra-key", SCase, "fail", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"zzz\":1}")
  , ("neg-case-missing-alts", SCase, "fail", "{\"alt_type\":{\"t\":\"poly\"},\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("neg-case-bad-e", SCase, "fail", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"app\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("neg-case-nonobject", SCase, "fail", "[1]")
  , ("neg-case-scrut-nonobject", SCase, "fail", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":[]}")
  , ("neg-case-binder-global", SCase, "fail", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"x\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("neg-case-binder-bad-rep", SCase, "fail", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"int128\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("neg-case-alttype-unknown", SCase, "fail", "{\"alt_type\":{\"t\":\"boxed\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("neg-case-alts-nonarray", SCase, "fail", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":{},\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("neg-case-alt-nonobject", SCase, "fail", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[1],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("neg-case-scrut-fail", SCase, "fail", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0},\"zzz\":1}}")
  , ("neg-alt-missing-rhs", SAlt, "fail", "{\"binders\":[],\"con\":{\"c\":\"default\"}}")
  , ("neg-alt-binders-nonarray", SAlt, "fail", "{\"binders\":{},\"con\":{\"c\":\"default\"},\"rhs\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("neg-alt-binder-global", SAlt, "fail", "{\"binders\":[{\"id\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"x\",\"ns\":\"v\",\"unit\":\"main\"},\"reps\":[\"lifted\"]}],\"con\":{\"c\":\"default\"},\"rhs\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  , ("neg-alt-rhs-nonobject", SAlt, "fail", "{\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":[]}")
  , ("neg-alt-nonobject", SAlt, "fail", "[1]")
  , ("neg-altcon-unknown-c", SAltCon, "fail", "{\"c\":\"con\"}")
  , ("neg-altcon-missing-c", SAltCon, "fail", "{}")
  , ("neg-altcon-data-missing-con", SAltCon, "fail", "{\"c\":\"data\"}")
  , ("neg-altcon-data-binding-con", SAltCon, "fail", "{\"c\":\"data\",\"con\":{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"x\",\"ns\":\"v\",\"unit\":\"main\"}}")
  , ("neg-altcon-lit-bad-lit", SAltCon, "fail", "{\"c\":\"lit\",\"lit\":{\"l\":\"number\",\"type\":\"int128\",\"value\":\"1\"}}")
  , ("neg-altcon-extra-key", SAltCon, "fail", "{\"c\":\"default\",\"zzz\":1}")
  , ("neg-altcon-nonobject", SAltCon, "fail", "[]")
  , ("neg-alttype-unknown-t", SAltType, "fail", "{\"t\":\"boxed\"}")
  , ("neg-alttype-missing-t", SAltType, "fail", "{}")
  , ("neg-alttype-multi-missing-arity", SAltType, "fail", "{\"t\":\"multi\"}")
  , ("neg-alttype-multi-bad-arity", SAltType, "fail", "{\"arity\":-1,\"t\":\"multi\"}")
  , ("neg-alttype-alg-missing-tycon", SAltType, "fail", "{\"t\":\"alg\"}")
  , ("neg-alttype-alg-bad-ns", SAltType, "fail", "{\"t\":\"alg\",\"tycon\":{\"entity\":\"tycon\",\"module\":\"M\",\"name\":\"T\",\"ns\":\"d\",\"unit\":\"main\"}}")
  , ("neg-alttype-prim-missing-rep", SAltType, "fail", "{\"t\":\"prim\"}")
  , ("neg-alttype-prim-bad-rep", SAltType, "fail", "{\"rep\":\"vec:02:int8\",\"t\":\"prim\"}")
  , ("neg-alttype-extra-key", SAltType, "fail", "{\"t\":\"poly\",\"zzz\":1}")
  , ("neg-alttype-nonobject", SAltType, "fail", "\"poly\"")
  -- Out-of-slice nested shapes (each Uncovered, never a pass).
  , ("unc-case-scrut-tick", SCase, "uncovered", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"tick\",\"tick\":\"prof\"}}")
  , ("unc-case-rhs-let", SAlt, "uncovered", "{\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":{\"binds\":[{\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"rhs\":{\"args\":[],\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"ccs\":\"dont-care\",\"free\":[],\"kind\":\"closure\",\"update\":\"reentrant\"}}],\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"let\",\"rec\":false}}")
  , ("unc-case-nested-case-rhs", SCase, "uncovered", "{\"alt_type\":{\"t\":\"poly\"},\"alts\":[{\"binders\":[],\"con\":{\"c\":\"default\"},\"rhs\":{\"alt_type\":{\"t\":\"poly\"},\"alts\":[],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"y\",\"ns\":\"v\",\"ord\":1},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}}],\"binder\":{\"id\":{\"entity\":\"binding\",\"name\":\"x\",\"ns\":\"v\",\"ord\":0},\"reps\":[\"lifted\"]},\"e\":\"case\",\"scrut\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}}}")
  ]

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Fail _) = "fail"
verdictClass (Uncovered _) = "uncovered"

runChecks :: IO Bool
runChecks = do
  results <- mapM check vectors
  return (or results)
  where
    check (name, sel, want, doc) =
      case parseJson doc of
        Left err -> do
          hPutStrLn stderr ("BADFIXTURE " ++ name ++ ": " ++ err)
          return True
        Right val ->
          case apply sel val of
            v | verdictClass v == want -> do
              putStrLn ("PASS " ++ name ++ " -> " ++ show v)
              return False
            v -> do
              hPutStrLn stderr ("MISMATCH " ++ name ++ ": want " ++ want ++ " got " ++ show v)
              return True

dumpVectors :: FilePath -> IO ()
dumpVectors dir = mapM_ dump vectors
  where
    dump (name, _, _, doc) = writeFile (dir ++ "/" ++ name ++ ".json") doc

printFileVerdict :: FilePath -> IO Bool
printFileVerdict path = do
  content <- readFile path
  let verdict = case parseJson content of
        Left err -> Fail ("json syntax: " ++ err)
        Right val -> apply (selectorFor path) val
  putStrLn (verdictClass verdict ++ ": " ++ path)
  case verdict of
    Fail _ -> return True
    _ -> return False

-- | Selector from a fixture basename prefix (@altcon-foo.json@ uses
-- 'validateAltCon'); anything else uses 'validateCase'. @altcon-@
-- and @alttype-@ are matched before the @alt-@ prefix they extend.
selectorFor :: FilePath -> Selector
selectorFor path
  | take 7 base == "altcon-" = SAltCon
  | take 8 base == "alttype-" = SAltType
  | take 4 base == "alt-" = SAlt
  | otherwise = SCase
  where
    base = reverse (takeWhile (/= '/') (reverse path))

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--dump", dir] -> dumpVectors dir
    [] -> do
      bad <- runChecks
      if bad then exitFailure else return ()
    ("--dump" : _) -> do
      hPutStrLn stderr "usage: CaseValidateCheck [--dump DIR] | [FILE...]"
      exitFailure
    files -> do
      results <- mapM printFileVerdict files
      if or results then exitFailure else return ()
