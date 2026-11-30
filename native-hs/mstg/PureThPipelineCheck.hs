-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | @pure-th-pipeline-check@: end-to-end acceptance for the @PureTH@-in-
-- pipeline work order (@StgToMstgThHook@ folding @PureTH@ into the
-- @.hs -> StgToMstg@ pipeline with zero @iserv@ spawns).
--
-- The suite writes five multi-module @.hs@ fixtures exercising
-- @TemplateHaskell@ + @QuasiQuotes@ (@makeLenses@, @deriveJSON@,
-- quasiquoters, @reify@, typed\/untyped quotes, nested splices) and
-- lowers them end to end through the @PureTH -> StgToMstg@ hook into
-- 'MstgModule's that must be 'MstgLint'-clean. It then proves:
--
-- * zero @iserv@ hermeticity: @iserv@\/@ghc-iserv@ shims that fail
--   loudly (append to a marker file) sit on @PATH@ during the whole
--   pipeline run, and the marker file never appears. This binary
--   itself never spawns a subprocess (no @System.Process@ import);
-- * second-run @(splice_H_sem, env_H_sem)@ CAS cache hits with zero
--   re-evaluations, key preservation across unrelated edits, and
--   deterministic invalidation on semantic change;
-- * fail-closed rejection of impure @runIO@ splices under the default
--   policy, and closed lowering refusal (never execution) when the
--   policy explicitly waives @CatRunIO@.
--
-- The suite reports @(assertions, failures, skips)@ with zero skips;
-- any failure exits non-zero.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.IORef
import Data.List (isInfixOf)
import System.Directory
  ( Permissions (..)
  , createDirectoryIfMissing
  , doesFileExist
  , getPermissions
  , getTemporaryDirectory
  , setPermissions
  )
import System.Environment (lookupEnv, setEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import MstgAst (MstgModule, mstgName, mstgTarget, mstgUnit)
import MstgLint (lintModule)
import PureThAst (renderDec)
import PureThBcoV2Eval (SpliceError (..))
import PureThCasCache (CasKey (..), renderKey, spliceKey)
import PureThImpurityGate (ImpurityCategory (..), ImpurityDiagnosis (..), diagCategory)
import PureThParser (parseDecs, parseExp)
import PureThReify (envFromDecs)
import StgToMstgThHook

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Mutable counters plus failing labels.
data Counts = Counts
  { cPass :: !Int
  , cFail :: !Int
  , cFails :: [String]
  } deriving (Eq, Show)

-- | Record one assertion.
check :: IORef Counts -> String -> Bool -> IO ()
check ref _ True =
  modifyIORef' ref (\c -> c { cPass = cPass c + 1 })
check ref label False =
  modifyIORef' ref (\c -> c { cFail = cFail c + 1, cFails = label : cFails c })

-- | Record an equality assertion.
checkEq :: (Eq a, Show a) => IORef Counts -> String -> a -> a -> IO ()
checkEq ref label want got =
  check ref (label ++ " (want " ++ show want ++ ", got " ++ show got ++ ")") (want == got)

-- | Entry point: run every section, then report.
main :: IO ()
main = do
  ref <- newIORef (Counts 0 0 [])
  sDetect ref
  fixtures <- writeFixtures
  sPipeline ref fixtures
  sDeterminism ref fixtures
  sPoison ref fixtures
  sCache ref fixtures
  sNegative ref
  Counts pass0 fail0 _ <- readIORef ref
  check ref "suite ran a comprehensive battery" (pass0 + fail0 >= 150)
  Counts passTotal failTotal failLabels <- readIORef ref
  putStrLn ("assertions: " ++ show (passTotal + failTotal))
  putStrLn ("failures: " ++ show failTotal)
  putStrLn "skips: 0"
  mapM_ (hPutStrLn stderr) (reverse failLabels)
  if failTotal == 0 then exitSuccess else exitFailure

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

modelSrc :: String
modelSrc = unlines
  [ "{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}"
  , "module Model where"
  , "-- @pureth-decs data Customer = MkCustomer { custName :: Int, custAge :: Int }; data Shape = Circle Int | Rect Int Int"
  , "-- @pureth-splice $(6 * 7 + 1)"
  , "-- @pureth-splice $$(6 * 7)"
  , "-- @pureth-splice [| $(2 + 3) |]"
  , "-- @pureth-splice [|| 10 - 4 ||]"
  , "-- @pureth-splice [sql|select 1|]"
  , "-- @pureth-derive makeLenses:Customer"
  , "-- @pureth-derive deriveJSON:Shape"
  , "-- @pureth-reify Customer"
  , "-- @pureth-reify MkCustomer"
  , "answer = $(6 * 7 + 1)"
  , "query = [sql|select 1|]"
  ]

lensesSrc :: String
lensesSrc = unlines
  [ "{-# LANGUAGE TemplateHaskell #-}"
  , "module Lenses where"
  , "-- @pureth-decs data Account = MkAccount { acctId :: Int, acctBal :: Int }"
  , "-- @pureth-splice $(100 - 58)"
  , "-- @pureth-derive makeLenses:Account"
  , "-- @pureth-reify Account"
  , "balance = $(100 - 58)"
  ]

jsonSrc :: String
jsonSrc = unlines
  [ "{-# LANGUAGE TemplateHaskell #-}"
  , "module JsonDerive where"
  , "-- @pureth-decs data Item = MkItem { itemSku :: Int }; data Suit = Hearts | Spades"
  , "-- @pureth-splice $((1 + 2) * (3 + 4))"
  , "-- @pureth-derive deriveJSON:Item"
  , "-- @pureth-derive deriveJSON:Suit"
  , "-- @pureth-reify Item"
  , "total = $((1 + 2) * (3 + 4))"
  ]

quasiSrc :: String
quasiSrc = unlines
  [ "{-# LANGUAGE QuasiQuotes #-}"
  , "module QuasiEmbed where"
  , "-- @pureth-splice $(7 *# 6)"
  , "-- @pureth-splice [regex|a+b|]"
  , "-- @pureth-splice [uri|https://x|]"
  , "-- @pureth-splice [fmt|{x}|]"
  , "flag = $(7 *# 6)"
  , "pat = [regex|a+b|]"
  ]

reifySrc :: String
reifySrc = unlines
  [ "{-# LANGUAGE TemplateHaskell #-}"
  , "module StagedReify where"
  , "-- @pureth-decs data Two = A | B; f :: Int -> Int; f x = x"
  , "-- @pureth-splice $(negate 5 + 48)"
  , "-- @pureth-splice $$(10 quot 3)"
  , "-- @pureth-reify Two"
  , "-- @pureth-reify f"
  , "neg = $(negate 5 + 48)"
  , "q = $$(10 quot 3)"
  ]

-- | Write the five fixtures to a fresh directory; return
-- @(module-name, source)@ pairs in pipeline order.
writeFixtures :: IO [(String, String)]
writeFixtures = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "pure-th-pipeline-check"
  createDirectoryIfMissing True dir
  let pairs =
        [ ("Model", modelSrc)
        , ("Lenses", lensesSrc)
        , ("JsonDerive", jsonSrc)
        , ("QuasiEmbed", quasiSrc)
        , ("StagedReify", reifySrc)
        ]
  mapM_ (\(name, src) -> writeFile (dir </> name ++ ".hs") src) pairs
  loaded <- mapM (\(name, _) -> readFile (dir </> name ++ ".hs")) pairs
  return (zip (map fst pairs) loaded)

-- ---------------------------------------------------------------------------
-- Detection: {-# LANGUAGE ... #-} pragma scanning
-- ---------------------------------------------------------------------------

sDetect :: IORef Counts -> IO ()
sDetect ref = do
  checkDetect ref "th-only" "{-# LANGUAGE TemplateHaskell #-}\nmodule A where\n" True True False
  checkDetect ref "qq-only" "{-# LANGUAGE QuasiQuotes #-}\nmodule B where\n" True False True
  checkDetect ref "both" "{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}\nmodule C where\n" True True True
  checkDetect ref "neither" "module D where\n" False False False
  checkDetect ref "th-among-others" "{-# LANGUAGE OverloadedStrings, TemplateHaskell #-}\nmodule E where\n" True True False
  checkDetect ref "lowercase-no-match" "{-# LANGUAGE templatehaskell #-}\nmodule F where\n" False False False
  checkDetect ref "two-pragmas" "{-# LANGUAGE TemplateHaskell #-}\n{-# LANGUAGE QuasiQuotes #-}\nmodule G where\n" True True True
  checkEq ref "module name from header" "Model" (moduleNameFromSource modelSrc "fallback")
  checkEq ref "module name fallback" "fallback" (moduleNameFromSource "x = 1\n" "fallback")
  checkEq ref "stats line cold" "evals=0 hits=0 waivedRunIO=0 modules=0" (thHookStatsLine emptyThHookState)
  where
    checkDetect r label src wantNeeded wantTH wantQQ = do
      checkEq r (label ++ " needed") wantNeeded (thNeededForSource src)
      checkEq r (label ++ " hasTH") wantTH (hasTemplateHaskell src)
      checkEq r (label ++ " hasQQ") wantQQ (hasQuasiQuotes src)

-- ---------------------------------------------------------------------------
-- Pipeline: .hs fixtures -> hook -> lint-clean MstgModules
-- ---------------------------------------------------------------------------

-- | Expand all fixtures through the shared-cache entry point; fail the
-- test on any hook error.
mustExpand :: IORef Counts -> String -> [(String, String)] -> IO ([ThHookModule], ThHookState)
mustExpand ref label fixtures =
  case runThHookOnSources defaultThPolicy emptyThHookState fixtures of
    (Left err, _) -> do
      check ref (label ++ " expands (" ++ renderThHookError err ++ ")") False
      return ([], emptyThHookState)
    (Right ms, st) -> do
      check ref (label ++ " expands") True
      return (ms, st)

sPipeline :: IORef Counts -> [(String, String)] -> IO ()
sPipeline ref fixtures = do
  (ms, st) <- mustExpand ref "pipeline" fixtures
  checkEq ref "five modules" 5 (length ms)
  checkEq ref "seven evaluated splices" 7 (sum (map (length . thmSplices) ms))
  checkEq ref "seven mstg modules" 7 (sum (map (length . thmMstg) ms))
  checkEq ref "first-run evals" 7 (thsEvals st)
  checkEq ref "first-run hits" 0 (thsHits st)
  checkEq ref "first-run modules" 5 (thsModules st)
  checkModule ref (findModule ms "Model") "Model" [43, 42]
    ["viewCustName", "setCustAge", "overCustName", "toJSON", "parseJSON", "select 1", "Database", "Customer", "MkCustomer"]
  checkModule ref (findModule ms "Lenses") "Lenses" [42]
    ["viewAcctId", "setAcctBal", "overAcctBal", "Account"]
  checkModule ref (findModule ms "JsonDerive") "JsonDerive" [21]
    ["toJSON", "parseJSON", "Item"]
  checkModule ref (findModule ms "QuasiEmbed") "QuasiEmbed" [42]
    ["a+b", "https://x", "{x}"]
  checkModule ref (findModule ms "StagedReify") "StagedReify" [43, 3]
    ["Two"]
  where
    findModule ms name = case [m | m <- ms, thmName m == name] of
      [m] -> Just m
      _ -> Nothing

-- | Check one expanded fixture module: hook needed, splice values,
-- expanded-text evidence, surface decls, and per-splice lint-clean
-- MSTG modules stamped for the policy target.
checkModule :: IORef Counts -> Maybe ThHookModule -> String -> [Integer] -> [String] -> IO ()
checkModule ref Nothing name _ _ =
  check ref ("module " ++ name ++ " present") False
checkModule ref (Just m) name wantValues wantSubstrings = do
  check ref ("module " ++ name ++ " present") True
  check ref ("module " ++ name ++ " needed hook") (thmNeededHook m)
  checkEq ref ("module " ++ name ++ " splice values") wantValues (map esValue (thmSplices m))
  check ref ("module " ++ name ++ " cold misses") (all (not . esCacheHit) (thmSplices m))
  mapM_ (checkSpliceKey ref name) (thmSplices m)
  let texts = map snd (thmExpanded m)
  mapM_ (\sub -> check ref ("module " ++ name ++ " expands " ++ show sub)
    (any (sub `isInfixOf`) texts)) wantSubstrings
  let declTexts = map renderDec (thmDecls m)
  check ref ("module " ++ name ++ " has surface decls") (not (null declTexts))
  checkEq ref ("module " ++ name ++ " mstg count") (length wantValues) (length (thmMstg m))
  mapM_ (checkMstg ref name) (zip (thmSplices m) (thmMstg m))

-- | One evaluated splice carries a well-formed @(splice_H_sem,
-- env_H_sem)@ content address: two 64-hex digests joined by a colon.
checkSpliceKey :: IORef Counts -> String -> EvaluatedSplice -> IO ()
checkSpliceKey ref name ev = do
  checkEq ref ("splice key expr length " ++ name) 64 (length (ckExprHash (esKey ev)))
  checkEq ref ("splice key env length " ++ name) 64 (length (ckEnvHash (esKey ev)))
  check ref ("splice key renders " ++ name) (':' `elem` renderKey (esKey ev))

-- | One hook-lowered module is 'MstgLint'-clean and stamped for this
-- fixture module and the policy target.
checkMstg :: IORef Counts -> String -> (EvaluatedSplice, MstgModule) -> IO ()
checkMstg ref name (ev, m) = do
  let tag = name ++ " L" ++ show (esLine ev)
  check ref ("mstg lints clean " ++ tag) (lintModule m == Right ())
  checkEq ref ("mstg target " ++ tag) "jvm-unknown-java25-ghc" (mstgTarget m)
  checkEq ref ("mstg unit " ++ tag) name (mstgUnit m)
  check ref ("mstg name " ++ tag) ((name ++ ".SpliceL") `isInfixOf` mstgName m)

-- ---------------------------------------------------------------------------
-- Determinism: two cold runs agree exactly
-- ---------------------------------------------------------------------------

sDeterminism :: IORef Counts -> [(String, String)] -> IO ()
sDeterminism ref fixtures = do
  let (rA, _) = runThHookOnSources defaultThPolicy emptyThHookState fixtures
      (rB, _) = runThHookOnSources defaultThPolicy emptyThHookState fixtures
  case (rA, rB) of
    (Right msA, Right msB) -> do
      check ref "deterministic rerun succeeds" True
      mapM_ (checkRerun ref msB) msA
    _ -> check ref "deterministic rerun succeeds" False
  where
    checkRerun r msB mA = case [m | m <- msB, thmName m == thmName mA] of
      [mB] -> do
        checkEq r ("rerun values " ++ thmName mA)
          (map esValue (thmSplices mA)) (map esValue (thmSplices mB))
        checkEq r ("rerun keys " ++ thmName mA)
          (map esKey (thmSplices mA)) (map esKey (thmSplices mB))
      _ -> check r ("rerun module present " ++ thmName mA) False

-- ---------------------------------------------------------------------------
-- Poisoned PATH: iserv/gh-iserv shims never fire
-- ---------------------------------------------------------------------------

-- | Write an executable shim that fails loudly by appending to a marker
-- file; the pipeline must never invoke it.
writeShim :: FilePath -> String -> IO ()
writeShim marker path = do
  writeFile path ("#!/bin/sh\necho SPAWNED >> \"" ++ marker ++ "\"\nexit 99\n")
  perms <- getPermissions path
  setPermissions path perms { executable = True }

sPoison :: IORef Counts -> [(String, String)] -> IO ()
sPoison ref fixtures = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "pureth-no-iserv"
      marker = dir </> "SPAWNED.marker"
  createDirectoryIfMissing True dir
  writeFile marker ""
  writeShim marker (dir </> "iserv")
  writeShim marker (dir </> "ghc-iserv")
  iservExec <- getPermissions (dir </> "iserv")
  ghcIservExec <- getPermissions (dir </> "ghc-iserv")
  check ref "iserv shim executable" (executable iservExec)
  check ref "ghc-iserv shim executable" (executable ghcIservExec)
  before <- readFile marker
  checkEq ref "marker starts empty" "" before
  oldPath <- lookupEnv "PATH"
  setEnv "PATH" dir
  duringPath <- lookupEnv "PATH"
  outcome <- try (evaluate (forceExpansion fixtures)) :: IO (Either SomeException (Either String ([ThHookModule], ThHookState)))
  setEnv "PATH" (maybe "/nonexistent-poison" id oldPath)
  checkEq ref "PATH was poisoned during run" (Just dir) duringPath
  case outcome of
    Left ex -> check ref ("poisoned run succeeds (" ++ show ex ++ ")") False
    Right (Left herr) -> check ref ("poisoned run succeeds (" ++ herr ++ ")") False
    Right (Right (ms, _)) -> do
      check ref "poisoned run succeeds" True
      checkEq ref "poisoned values"
        [43, 42, 42, 21, 42, 43, 3]
        [v | m <- ms, v <- map esValue (thmSplices m)]
  after <- readFile marker
  checkEq ref "zero iserv spawns" "" after
  markerGone <- doesFileExist marker
  check ref "marker file still present for inspection" markerGone
  where
    -- Total hook-error channel (INV-QUAL-004): hook failures are
    -- returned as 'Left' instead of raised with partial 'error', so
    -- the poisoned-PATH run reports them as ordinary assertion
    -- failures.
    forceExpansion fs =
      let (r, st) = runThHookOnSources defaultThPolicy emptyThHookState fs
      in case r of
        Left err -> Left (renderThHookError err)
        Right ms ->
          let vals = [esValue ev | m <- ms, ev <- thmSplices m]
          in sum vals `seq` thsEvals st `seq` Right (ms, st)

-- ---------------------------------------------------------------------------
-- Cache: second-run hits, unrelated-edit preservation, semantic-change
-- invalidation
-- ---------------------------------------------------------------------------

sCache :: IORef Counts -> [(String, String)] -> IO ()
sCache ref fixtures = do
  let (r1, st1) = runThHookOnSources defaultThPolicy emptyThHookState fixtures
  case r1 of
    Left err -> check ref ("cache run1 expands (" ++ renderThHookError err ++ ")") False
    Right ms1 -> do
      check ref "cache run1 expands" True
      let total = sum (map (length . thmSplices) ms1)
      checkEq ref "cache run1 total" 7 total
      -- Second run over identical sources: every splice hits, zero
      -- re-evaluations.
      let (r2, st2) = runThHookOnSources defaultThPolicy st1 fixtures
      case r2 of
        Left err -> check ref ("cache run2 expands (" ++ renderThHookError err ++ ")") False
        Right ms2 -> do
          check ref "cache run2 expands" True
          checkEq ref "second-run evals unchanged" (thsEvals st1) (thsEvals st2)
          checkEq ref "second-run hits all" (thsHits st1 + total) (thsHits st2)
          check ref "second-run all hits" (all esCacheHit [ev | m <- ms2, ev <- thmSplices m])
          checkEq ref "second-run values agree"
            [esValue ev | m <- ms1, ev <- thmSplices m]
            [esValue ev | m <- ms2, ev <- thmSplices m]
          -- Unrelated edit (an extra declaration no splice mentions):
          -- every key preserved, every splice still a hit.
          let unrelated = map addHelper fixtures
              (r3, st3) = runThHookOnSources defaultThPolicy st2 unrelated
          case r3 of
            Left err -> check ref ("cache unrelated expands (" ++ renderThHookError err ++ ")") False
            Right ms3 -> do
              check ref "cache unrelated expands" True
              checkEq ref "unrelated evals unchanged" (thsEvals st2) (thsEvals st3)
              check ref "unrelated all hits" (all esCacheHit [ev | m <- ms3, ev <- thmSplices m])
              checkEq ref "unrelated values agree"
                [esValue ev | m <- ms1, ev <- thmSplices m]
                [esValue ev | m <- ms3, ev <- thmSplices m]
          -- Semantic change (one splice expression edited): that splice
          -- misses and re-evaluates, every other splice still hits.
          let edited = map editModel fixtures
              (r4, st4) = runThHookOnSources defaultThPolicy st2 edited
          case r4 of
            Left err -> check ref ("cache edited expands (" ++ renderThHookError err ++ ")") False
            Right ms4 -> do
              check ref "cache edited expands" True
              let hits4 = [ev | m <- ms4, ev <- thmSplices m]
              checkEq ref "edited re-evaluates once" (thsEvals st2 + 1) (thsEvals st4)
              checkEq ref "edited hits rest" (thsHits st2 + total - 1) (thsHits st4)
              let modelVals = [esValue ev | m <- ms4, thmName m == "Model", ev <- thmSplices m]
              check ref "edited value new" (44 `elem` modelVals)
              check ref "edited splice missed" (any (\ev -> not (esCacheHit ev) && esValue ev == 44) hits4)
  -- Unit level: the same expression over a changed reified type changes
  -- the @(splice_H_sem, env_H_sem)@ key exactly when the splice mentions
  -- that type, and integer splices mentioning nothing stay stable.
  case (parseDecs pointDecs, parseDecs changedDecs) of
    (Right ds0, Right ds1) -> do
      let env0 = envFromDecs ds0
          env1 = envFromDecs ds1
      case (parseExp "MkPoint", parseExp "6 * 7") of
        (Right eCon, Right eInt) -> do
          check ref "type change invalidates mention" (spliceKey eCon env0 /= spliceKey eCon env1)
          checkEq ref "unrelated int splice stable" (spliceKey eInt env0) (spliceKey eInt env1)
          checkEq ref "int key expr length" 64 (length (ckExprHash (spliceKey eInt env0)))
          checkEq ref "int key env length" 64 (length (ckEnvHash (spliceKey eInt env0)))
        _ -> check ref "unit exprs parse" False
    _ -> check ref "unit decs parse" False
  where
    addHelper (name, src)
      | name == "Lenses" = (name, src ++ "-- @pureth-decs helper :: Int; helper = 1\n")
      | otherwise = (name, src)
    editModel (name, src)
      | name == "Model" = (name, editLine src)
      | otherwise = (name, src)
    editLine = unlines . map editEach . lines
    editEach line = case line of
      "-- @pureth-splice $(6 * 7 + 1)" -> "-- @pureth-splice $(6 * 7 + 2)"
      _ -> line
    pointDecs = "data Point a = MkPoint { px :: a, py :: Int }; data Two = A | B; f :: Int -> Int; f x = x"
    changedDecs = "data Point a = MkPoint { px :: a, py :: Int, pz :: Int }; data Two = A | B; f :: Int -> Int; f x = x"

-- ---------------------------------------------------------------------------
-- Negatives: fail closed, and the permissive policy never executes IO
-- ---------------------------------------------------------------------------

sNegative :: IORef Counts -> IO ()
sNegative ref = do
  -- Impure runIO splice fails closed under the default policy with a
  -- CatRunIO diagnosis.
  let dirty = "{-# LANGUAGE TemplateHaskell #-}\nmodule Dirty where\n-- @pureth-splice $(runIO x)\n"
  case runThHookOnSource defaultThPolicy emptyThHookState "Dirty" dirty of
    (Left (ThGate ds), _) -> do
      check ref "runIO refused" True
      check ref "runIO names CatRunIO" (any ((== CatRunIO) . diagCategory) ds)
    (Left err, _) -> check ref ("runIO refused as gate (" ++ renderThHookError err ++ ")") False
    (Right _, _) -> check ref "runIO refused" False
  -- Explicitly permitted: the gate waiver changes the failure kind to a
  -- closed lowering refusal; IO is never executed.
  case runThHookOnSource permissiveRunIOPolicy emptyThHookState "Dirty" dirty of
    (Left (ThEval (UnsupportedExp _)), st) -> do
      check ref "permitted runIO still closed" True
      checkEq ref "permitted runIO waived one" 1 (thsWaivedRunIO st)
    (Left err, _) -> check ref ("permitted runIO closed as lowering (" ++ renderThHookError err ++ ")") False
    (Right _, _) -> check ref "permitted runIO still closed" False
  -- Unknown quasi-quoter fails closed.
  let evil = "{-# LANGUAGE QuasiQuotes #-}\nmodule Evil where\n-- @pureth-splice [evil|runIO now|]\n"
  case runThHookOnSource defaultThPolicy emptyThHookState "Evil" evil of
    (Left (ThGate ds), _) -> check ref "unknown quoter refused" (not (null ds))
    (Left err, _) -> check ref ("unknown quoter refused (" ++ renderThHookError err ++ ")") False
    (Right _, _) -> check ref "unknown quoter refused" False
  -- Unknown reified name fails closed.
  let unknown = "{-# LANGUAGE TemplateHaskell #-}\nmodule Unknown where\n-- @pureth-reify Nope\n"
  case runThHookOnSource defaultThPolicy emptyThHookState "Unknown" unknown of
    (Left (ThReify _), _) -> check ref "unknown reify refused" True
    (Left err, _) -> check ref ("unknown reify refused (" ++ renderThHookError err ++ ")") False
    (Right _, _) -> check ref "unknown reify refused" False
  -- Unsupported splice payload fails closed at lowering.
  let bare = "{-# LANGUAGE TemplateHaskell #-}\nmodule Bare where\n-- @pureth-splice $(f)\n"
  case runThHookOnSource defaultThPolicy emptyThHookState "Bare" bare of
    (Left (ThEval (UnsupportedExp _)), _) -> check ref "bare var unsupported" True
    (Left err, _) -> check ref ("bare var unsupported (" ++ renderThHookError err ++ ")") False
    (Right _, _) -> check ref "bare var unsupported" False
  -- Malformed unit fails closed at parse time.
  let broken = "{-# LANGUAGE TemplateHaskell #-}\nmodule Broken where\n-- @pureth-splice $(\n"
  case runThHookOnSource defaultThPolicy emptyThHookState "Broken" broken of
    (Left (ThParse _), _) -> check ref "broken unit parse-fails" True
    (Left err, _) -> check ref ("broken unit parse-fails (" ++ renderThHookError err ++ ")") False
    (Right _, _) -> check ref "broken unit parse-fails" False
  -- A module without TH\/QQ pragmas is detected as not needing the hook
  -- but still expands when asked: detection never refuses work.
  let plain = "module Plain where\n-- @pureth-splice $(6 * 7)\n"
  case runThHookOnSource defaultThPolicy emptyThHookState "Plain" plain of
    (Right m, _) -> do
      check ref "plain detected unneeded" (not (thmNeededHook m))
      checkEq ref "plain still expands" [42] (map esValue (thmSplices m))
      check ref "plain mstg lints" (all (== Right ()) (map lintModule (thmMstg m)))
    (Left err, _) -> check ref ("plain expands (" ++ renderThHookError err ++ ")") False

