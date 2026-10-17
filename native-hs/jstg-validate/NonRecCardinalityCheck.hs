-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused V5.1 top-level group cardinality regression, base only.
--
-- Usage: @NonRecCardinalityCheck IO_DOC@. The mandatory real document is
-- the unchanged sched-io-startup/SchedIoMain.jstg.json, SHA256
-- ed44ef1c5f311a50fcfbc360296c5ea31b0f5a7c720456cd28110b81c07b1a44.
-- The caller binds those bytes, supplies bounded strict-UTF8 text transport,
-- and runs this helper in the existing native sandbox. No hash, JSON parser,
-- validator or verdict implementation is forked here.
--
-- Independent requirements: docs/spec/JSTG-V2.md V5.1 and the unchanged
-- jstg2/validate.py _Semantics.run: !rec && len(binds) != 1. The protected
-- Python validator rejects the actual document solely at #/bindings/0/binds;
-- the prior native false admission is retained in the actual parity result
-- cb0895a4663fed9fa96437d89e5743af80f4f5c9c894068f3157a157315d6818.
-- Zero entries retain the existing R-BIND empty-array refusal (the schema's
-- minItems prerequisite already fails); nonempty non-recursive groups of
-- size != 1 must be typed V5.1 Fail, never Pass or Uncovered. Recursive
-- groups, separate singleton groups, strings and other envelope checks keep
-- their existing behavior. This checks Validate, not full native admission.
--
-- Build: pinned GHC 9.14, -Wall -Werror -hide-all-packages -package base,
-- with the existing jstg-reader and jstg-validate import paths and owned
-- output/dump directories. Native execution remains separately leased.
module Main (main) where

import Control.Monad (unless)
import Jstg.Json (JVal (..), parseJson)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Validate (Verdict (..), validateDoc)

document :: [JVal] -> JVal
document items = JObj
  [ ("bindings", JArr items)
  , ("constructors", JArr [])
  , ("externals", JArr [])
  , ("format", JStr "jstg")
  , ("interface", JObj [("hash", JStr (replicate 32 '0')), ("imports", JArr [])])
  , ("module", JObj [("name", JStr "M"), ("unit", JStr "main")])
  , ("opt", JStr "-O1")
  , ("opt_flags", JArr [])
  , ("producer", JObj [("frontend", JStr "ghc"), ("ghc", JStr "9.14")])
  , ("profile", JObj
      [ ("jstg_abi", JStr "jstg-2.2-draft")
      , ("machine_model", JStr "jvm64")
      , ("profile_id", JStr "p")
      , ("source_profile", JStr "s")
      , ("word_bits", JNum "64")
      ])
  , ("requires", JArr [])
  , ("tycons", JArr [])
  , ("version", JStr "2.2-draft")
  ]

topBinder :: String -> String -> JVal
topBinder name rep = JObj
  [ ("exported", JBool True)
  , ("id", JObj
      [ ("entity", JStr "binding"), ("module", JStr "M"), ("name", JStr name)
      , ("ns", JStr "v"), ("unit", JStr "main")
      ])
  , ("reps", JArr [JStr rep])
  ]

entry :: String -> JVal
entry name = JObj
  [ ("binder", topBinder name "lifted")
  , ("rhs", JObj
      [ ("args", JArr [])
      , ("body", JObj
          [ ("e", JStr "lit")
          , ("lit", JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr "0")])
          ])
      , ("ccs", JStr "dont-care")
      , ("free", JArr [])
      , ("kind", JStr "closure")
      , ("update", JStr "reentrant")
      ])
  ]

entries :: Int -> [JVal]
entries count = [entry ("f" ++ show index) | index <- [0 .. count - 1]]

group :: Bool -> [JVal] -> JVal
group recursive binds = JObj
  [("binds", JArr binds), ("kind", JStr "bind"), ("rec", JBool recursive)]

stringItem :: JVal
stringItem = JObj
  [("binder", topBinder "str" "addr"), ("bytes", JStr ""), ("kind", JStr "string")]

replaceKey :: String -> JVal -> JVal -> JVal
replaceKey key value (JObj fields) =
  JObj [(name, if name == key then value else old) | (name, old) <- fields]
replaceKey _ _ value = value

withoutKey :: String -> JVal -> JVal
withoutKey key (JObj fields) = JObj (filter ((/= key) . fst) fields)
withoutKey _ value = value

isPass, isFail, isUncovered, isEmptyRefusal :: Verdict -> Bool
isPass Pass = True
isPass _ = False
isFail (Fail _) = True
isFail _ = False
isUncovered (Uncovered _) = True
isUncovered _ = False
isEmptyRefusal (Fail message) = message == "R-BIND: bind item has empty binds"
isEmptyRefusal _ = False

isCardinality :: Int -> Verdict -> Bool
isCardinality count (Fail message) =
  message == "V5.1: a non-recursive group has exactly one BIND, not " ++ show count
isCardinality _ _ = False

-- Predicate expectations distinguish typed V5.1 Fail from the old generic
-- failure and Uncovered boundaries. Fabricated documents are unit controls,
-- never substitutes for the mandatory real producer document below.
vectors :: [(String, Verdict -> Bool, JVal)]
vectors =
  [ ("empty document", isPass, document [])
  , ("string-only document", isPass, document [stringItem])
  , ("nonrec singleton", isPass, document [group False (entries 1)])
  , ("nonrec empty retains refusal", isEmptyRefusal, document [group False []])
  , ("nonrec two", isCardinality 2, document [group False (entries 2)])
  , ("nonrec three", isCardinality 3, document [group False (entries 3)])
  , ("nonrec seventeen", isCardinality 17, document [group False (entries 17)])
  , ("rec empty retains refusal", isEmptyRefusal, document [group True []])
  , ("rec singleton", isPass, document [group True (entries 1)])
  , ("rec two", isPass, document [group True (entries 2)])
  , ("rec seventeen", isPass, document [group True (entries 17)])
  , ("separate nonrec singletons", isPass,
      document [group False [entry "a"], group False [entry "b"]])
  , ("later nonrec group", isCardinality 2,
      document [group False [entry "before"], group False (entries 2)])
  , ("group among other items", isCardinality 2,
      document [stringItem, group False (entries 2), group True [entry "after"]])
  , ("nonrec entry still checked", isFail,
      document [group False [replaceKey "binder" (topBinder "bad" "bogus") (entry "bad")]])
  , ("rec entries still checked", isFail,
      document [group True [entry "ok", replaceKey "binder" (topBinder "bad" "bogus") (entry "bad")]])
  , ("rec flag has exact boolean type", isFail,
      document [replaceKey "rec" (JStr "false") (group False (entries 1))])
  , ("rec flag is required", isFail,
      document [withoutKey "rec" (group False (entries 1))])
  , ("binds remains an array", isFail,
      document [replaceKey "binds" (JObj []) (group False (entries 1))])
  , ("recursive duplicates retain coverage boundary", isUncovered,
      document [group True [entry "same", entry "same"]])
  , ("nonrec duplicates refuse cardinality first", isCardinality 2,
      document [group False [entry "same", entry "same"]])
  , ("singleton unknown rhs retains coverage boundary", isUncovered,
      document [group False [replaceKey "rhs" (JObj [("kind", JStr "unknown")]) (entry "x")]])
  ]

die :: String -> IO a
die message = hPutStrLn stderr message >> exitFailure

check :: (String, Verdict -> Bool, JVal) -> IO ()
check (label, expected, value) = do
  let verdict = validateDoc value
  unless (expected verdict) (die (label ++ ": unexpected " ++ show verdict))

actualShape :: JVal -> Bool
actualShape (JObj fields) = case lookup "bindings" fields of
  Just (JArr [JObj item]) -> case (lookup "kind" item, lookup "rec" item, lookup "binds" item) of
    (Just (JStr "bind"), Just (JBool False), Just (JArr [_, _])) -> True
    _ -> False
  _ -> False
actualShape _ = False

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path] -> do
      raw <- readFile path
      actual <- case parseJson raw of
        Left why -> die ("actual input parse failed: " ++ why)
        Right value -> return value
      unless (actualShape actual) (die "actual input is not the bound nonrec two-bind reproducer")
      mapM_ check vectors
      check ("actual IO document must be typed V5.1 Fail", isCardinality 2, actual)
      putStrLn ("PASS " ++ show (length vectors) ++ " focused controls + 1 actual V5.1 refusal")
    _ -> die "usage: NonRecCardinalityCheck IO_DOC (exact caller-bound ed44ef1c fixture)"
