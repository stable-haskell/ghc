-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for the 'TickValidate' slice (base only).
--
-- Usage: @TickValidateCheck@ runs the embedded vectors; exit non-zero
-- on any unexpected verdict. @TickValidateCheck --dump DIR@ writes one
-- @.json@ fragment per vector (the owned corpus aid under
-- @fixtures/tick/@). @TickValidateCheck FILE...@ prints one verdict
-- class per fragment file, exiting non-zero on any 'Fail'.
--
-- Positive vectors are a verbatim fragment of a real pinned exported
-- document (@tests\/primops\/fixtures\/vec-case\/VcRefusePrimTick.jstg.json@
-- scrutinee) plus schema-derived positives covering the remaining
-- @$defs\/tickKind@ members; negative vectors are wrong-shape mutants
-- of those fragments (each refused); out-of-slice vectors are nested
-- or non-tick shapes the slice explicitly defers (each 'Uncovered',
-- never a pass). The untouched Python\/schema oracle
-- (@jstg2\/validate.py@ against @schemas\/jstg-v2.schema.json@) is the
-- read-only reference every vector is derived from: each vector name
-- cites the oracle fixture or schema definition it mirrors.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall@, base-4.22.0.0 only.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Jstg.Json (JVal (..), parseJson)
import TickValidate (Recurse, validateTick)
import Validate (Verdict (..))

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

-- | Real pinned @prof@ tick: @VcRefusePrimTick@ scrutinee (an
-- @indexInt32X4Array#@ op body under a @prof@ tick).
pinnedProfTick :: String
pinnedProfTick =
  "{\"body\":{\"args\":[{\"var\":{\"entity\":\"binding\",\"name\":\"p0\",\"ns\":\"v\",\"ord\":0}},{\"var\":{\"entity\":\"binding\",\"name\":\"p1\",\"ns\":\"v\",\"ord\":0}}],\"e\":\"op\",\"op\":{\"k\":\"primop\",\"name\":\"indexInt32X4Array#\"},\"result_reps\":[\"vec:4:int32\"]},\"e\":\"tick\",\"tick\":\"prof\"}"

-- | (vector name, expected class, document). Expected class is one of
-- @"pass"@, @"fail"@, @"uncovered"@.
vectors :: [(String, String, String)]
vectors =
  [ -- Real pinned fragment (VcRefusePrimTick scrutinee).
    ("pos-tick-prof-op", "pass", pinnedProfTick)
  -- Schema-derived positives ($defs/tickKind: hpc, breakpoint, source;
  -- $defs/tickExpr body over lit and app shapes).
  , ("pos-tick-hpc-lit", "pass", "{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"tick\",\"tick\":\"hpc\"}")
  , ("pos-tick-breakpoint-lit", "pass", "{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"tick\",\"tick\":\"breakpoint\"}")
  , ("pos-tick-source-lit", "pass", "{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"tick\",\"tick\":\"source\"}")
  , ("pos-tick-prof-app", "pass", "{\"body\":{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}},\"e\":\"tick\",\"tick\":\"prof\"}")
  -- Wrong-shape mutants (each refused; mirrors the named oracle fixture).
  , ("neg-tick-extra-key", "fail", "{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"tick\",\"tick\":\"prof\",\"zzz\":1}")
  , ("neg-tick-missing-body", "fail", "{\"e\":\"tick\",\"tick\":\"prof\"}")
  , ("neg-tick-missing-tick", "fail", "{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"tick\"}")
  , ("neg-tick-unknown-kind", "fail", "{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"tick\",\"tick\":\"profile\"}")
  , ("neg-tick-kind-nonstring", "fail", "{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"tick\",\"tick\":1}")
  , ("neg-tick-body-array", "fail", "{\"body\":[],\"e\":\"tick\",\"tick\":\"prof\"}")
  , ("neg-tick-body-fail", "fail", "{\"body\":{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0},\"zzz\":1},\"e\":\"tick\",\"tick\":\"prof\"}")
  , ("neg-tick-nonobject", "fail", "[1]")
  -- Out-of-slice shapes (each Uncovered, never a pass).
  , ("unc-tick-body-case", "uncovered", "{\"body\":{\"e\":\"case\"},\"e\":\"tick\",\"tick\":\"prof\"}")
  , ("unc-tick-body-tick", "uncovered", "{\"body\":{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"e\":\"tick\",\"tick\":\"hpc\"},\"e\":\"tick\",\"tick\":\"prof\"}")
  , ("unc-tick-body-let", "uncovered", "{\"body\":{\"e\":\"let\"},\"e\":\"tick\",\"tick\":\"prof\"}")
  , ("unc-tick-body-unknown", "uncovered", "{\"body\":{\"e\":\"splice\"},\"e\":\"tick\",\"tick\":\"prof\"}")
  , ("unc-app", "uncovered", "{\"args\":[],\"e\":\"app\",\"fun\":{\"entity\":\"binding\",\"name\":\"n\",\"ns\":\"v\",\"ord\":0}}")
  , ("unc-missing-e", "uncovered", "{\"body\":{\"e\":\"lit\",\"lit\":{\"l\":\"null-addr\"}},\"tick\":\"prof\"}")
  ]

verdictClass :: Verdict -> String
verdictClass Pass = "pass"
verdictClass (Fail _) = "fail"
verdictClass (Uncovered _) = "uncovered"

apply :: JVal -> Verdict
apply = validateTick stub

runChecks :: IO Bool
runChecks = do
  results <- mapM check vectors
  return (or results)
  where
    check (name, want, doc) =
      case parseJson doc of
        Left err -> do
          hPutStrLn stderr ("BADFIXTURE " ++ name ++ ": " ++ err)
          return True
        Right val ->
          case apply val of
            v | verdictClass v == want -> do
              putStrLn ("PASS " ++ name ++ " -> " ++ show v)
              return False
            v -> do
              hPutStrLn stderr ("MISMATCH " ++ name ++ ": want " ++ want ++ " got " ++ show v)
              return True

dumpVectors :: FilePath -> IO ()
dumpVectors dir = mapM_ dump vectors
  where
    dump (name, _, doc) = writeFile (dir ++ "/" ++ name ++ ".json") doc

printFileVerdict :: FilePath -> IO Bool
printFileVerdict path = do
  content <- readFile path
  let verdict = case parseJson content of
        Left err -> Fail ("json syntax: " ++ err)
        Right val -> apply val
  putStrLn (verdictClass verdict ++ ": " ++ path)
  case verdict of
    Fail _ -> return True
    _ -> return False

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--dump", dir] -> dumpVectors dir
    [] -> do
      bad <- runChecks
      if bad then exitFailure else return ()
    ("--dump" : _) -> do
      hPutStrLn stderr "usage: TickValidateCheck [--dump DIR] | [FILE...]"
      exitFailure
    files -> do
      results <- mapM printFileVerdict files
      if or results then exitFailure else return ()
