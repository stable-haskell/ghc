-- SPDX-License-Identifier: Apache-2.0
-- | WasmGC JSFFI placeholder-index bound acceptance check.
--
-- Drives ONLY the pure placeholder parsers ('WasmGcJsFfiAst' on the
-- emitter side and 'MstgJsFfiSites.maxPlaceholder' on the compiler
-- side) over hand-built snippets -- no live Node.js, Wasmtime, CLI,
-- or hand-coded benchmark emitters (INV-TEST-004 scope discipline) --
-- and asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the @$18446744073709551617@
--   (@2^64 + 1@, far past @maxBound :: Int@) placeholder is refused
--   by 'parsePlaceholders', 'snippetArity' and 'maxPlaceholder'.
--   Before the bound fix, @read :: Int@ wrapped those digits to
--   exactly @1@ (two's-complement wraparound, no exception) and the
--   parsers returned @Right 1@ -- silently accepting a garbage
--   index -- instead of failing closed;
-- * positive (@+@): small, two-digit and exactly-@maxBound@ indices
--   still parse on both paths, interpolation siblings still collect,
--   and arity still reports the maximum;
-- * negative (@-@): the huge index fails closed on every consuming
--   path ('parsePlaceholders', 'snippetArity', 'maxPlaceholder',
--   'validateSnippet', interpolation), keeping each module's error
--   prefix (@jsffi snippet:@ \/ @mstg-jsffi:@), while @$0@ and bare
--   @$@ stay refused.
--
-- See Note [Placeholder index bounds] in 'WasmGcJsFfiAst'.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import System.Exit (exitFailure, exitSuccess)

import MstgJsFfiSites (maxPlaceholder)
import WasmGcJsFfiAst
  ( parsePlaceholders
  , snippetArity
  , validateSnippet
  )

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named result; failures print to stdout and fail the run.
-- The @class\/name@ label names the INV-QUAL-007 triad leg explicitly.
report :: IORef Int -> IORef Int -> String -> Bool -> IO ()
report passRef failRef name ok =
  if ok
    then do
      modifyIORef' passRef (1 +)
      putStrLn ("PASS " ++ name)
    else do
      modifyIORef' failRef (1 +)
      putStrLn ("FAIL " ++ name)

-- | Assert a refusal carrying the expected module prefix; any @Right@
-- value or wrongly-prefixed error fails the check.
refusedWith
  :: IORef Int -> IORef Int -> String -> String -> Either String a -> IO ()
refusedWith passRef failRef name prefix result =
  report passRef failRef name (either isRefusal (const False) result)
  where
    isRefusal err = prefix `isPrefixOf` err

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | @2^64 + 1@: all digits, far past @maxBound :: Int@ on any
-- 64-bit host, and the pre-fix @read :: Int@ wrapped it to exactly
-- @1@ -- so the old parsers returned @Right 1@ (silently accepted a
-- garbage index) instead of failing closed.
hugeDigits :: String
hugeDigits = "18446744073709551617"

-- | 26 nines: refused both before and after the fix (the wrap lands
-- negative and trips the @$0@ guard), pinning the wider huge class.
hugeNines :: String
hugeNines = "99999999999999999999999999"

hugeSnippet :: String
hugeSnippet = "f($" ++ hugeDigits ++ ")"

hugeInterpolation :: String
hugeInterpolation = "`${$" ++ hugeDigits ++ "}`"

-- | Exactly @maxBound :: Int@: the largest index that must still parse.
maxBoundSnippet :: String
maxBoundSnippet = "f($" ++ show (maxBound :: Int) ++ ")"

-- ---------------------------------------------------------------------------
-- Triad legs
-- ---------------------------------------------------------------------------

regressionLegs :: IORef Int -> IORef Int -> IO ()
regressionLegs passRef failRef = do
  -- Failing-first goldens: pre-fix these were @Right@ (wrapped index).
  refusedWith passRef failRef
    "regression/huge-index-parse-refused"
    "jsffi snippet:" (parsePlaceholders hugeSnippet)
  refusedWith passRef failRef
    "regression/huge-index-arity-refused"
    "jsffi snippet:" (fmap (const ()) (snippetArity hugeSnippet))
  refusedWith passRef failRef
    "regression/huge-index-site-refused"
    "mstg-jsffi:" (fmap (const ()) (maxPlaceholder hugeSnippet))
  -- Boundary pin: @maxBound :: Int@ parses exactly on both paths.
  report passRef failRef
    "regression/maxbound-index-accepted"
    (parsePlaceholders maxBoundSnippet == Right [maxBound :: Int])
  report passRef failRef
    "regression/maxbound-site-accepted"
    (maxPlaceholder maxBoundSnippet == Right (maxBound :: Int))

positiveLegs :: IORef Int -> IORef Int -> IO ()
positiveLegs passRef failRef = do
  report passRef failRef
    "positive/small-indices"
    (parsePlaceholders "f($1, $2)" == Right [1, 2])
  report passRef failRef
    "positive/two-digit-index"
    (parsePlaceholders "f($10)" == Right [10])
  report passRef failRef
    "positive/repeated-index"
    (parsePlaceholders "f($1, $1)" == Right [1, 1])
  report passRef failRef
    "positive/interpolation-siblings"
    (parsePlaceholders "`${$1}-${$2}`" == Right [1, 2])
  report passRef failRef
    "positive/site-maximum"
    (maxPlaceholder "f($3, $1)" == Right 3)
  report passRef failRef
    "positive/arity-maximum"
    (snippetArity "f($3, $1)" == Right 3)

negativeLegs :: IORef Int -> IORef Int -> IO ()
negativeLegs passRef failRef = do
  refusedWith passRef failRef
    "negative/huge-index-parse"
    "jsffi snippet:" (parsePlaceholders hugeSnippet)
  refusedWith passRef failRef
    "negative/huge-index-arity"
    "jsffi snippet:" (fmap (const ()) (snippetArity hugeSnippet))
  refusedWith passRef failRef
    "negative/huge-index-site"
    "mstg-jsffi:" (fmap (const ()) (maxPlaceholder hugeSnippet))
  refusedWith passRef failRef
    "negative/huge-index-validate"
    "jsffi snippet:" (validateSnippet 2 hugeSnippet)
  refusedWith passRef failRef
    "negative/huge-index-interpolation"
    "jsffi snippet:" (parsePlaceholders hugeInterpolation)
  refusedWith passRef failRef
    "negative/huge-nines-parse"
    "jsffi snippet:" (parsePlaceholders ("f($" ++ hugeNines ++ ")"))
  refusedWith passRef failRef
    "negative/huge-nines-site"
    "mstg-jsffi:" (fmap (const ()) (maxPlaceholder ("f($" ++ hugeNines ++ ")")))
  refusedWith passRef failRef
    "negative/zero-parse-refused"
    "jsffi snippet:" (parsePlaceholders "$0")
  refusedWith passRef failRef
    "negative/zero-site-refused"
    "mstg-jsffi:" (fmap (const ()) (maxPlaceholder "$0"))
  refusedWith passRef failRef
    "negative/bare-dollar-site-refused"
    "mstg-jsffi:" (fmap (const ()) (maxPlaceholder "f($)"))

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  passRef <- newIORef 0
  failRef <- newIORef 0
  regressionLegs passRef failRef
  positiveLegs passRef failRef
  negativeLegs passRef failRef
  totalPass <- readIORef passRef
  totalFail <- readIORef failRef
  putStrLn ("WasmGcJsFfiPlaceholderCheck: " ++ show (totalPass + totalFail)
    ++ " assertions, " ++ show totalFail ++ " failures")
  if totalFail == 0 then exitSuccess else exitFailure
