-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | @GhcdMcpCheck@: acceptance oracle for WO-P8 (@ghcd --mcp@ + batch
-- @ghc --diagnostics=json@).
--
-- Verifies, with 0 failures: all six MCP tools over JSON-RPC and
-- directly, 0 B disk writes during speculation, concurrent
-- 'WorkspaceEpoch' isolation (+ per-episode 'CafRegistry' isolation),
-- LRU/TTL eviction, fail-closed impurity gating, TCP/UDS transports
-- (UDS @0600@), single-decl speculate latency, equivalence + shrinking,
-- and the JSONL diagnostics schema (byte-stable, fixed key order,
-- unknown codes rejected).
--
-- Prints sibling-style counters: @assertions:@/@failures:@/@skips:@.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.MVar (MVar, newMVar, readMVar, modifyMVar_)
import Control.Exception (evaluate)
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import System.CPUTime (getCPUTime)
import System.Directory (listDirectory)
import System.Timeout (timeout)
import System.Posix.Files (getFileStatus, fileMode, nullFileMode, intersectFileModes, ownerReadMode, ownerWriteMode, ownerExecuteMode, groupReadMode, groupWriteMode, groupExecuteMode, otherReadMode, otherWriteMode, otherExecuteMode, unionFileModes, setFileMode)
import System.Posix.Types (FileMode)
import GhcDiagnosticsJson
import GhcdMcpCore
import GhcdMcpEpoch
import GhcdMcpJson
import GhcdMcpJsonRpc (RpcEnv (..), dispatch, symIdFromString)
import GhcdMcpTools
import GhcdMcpTransport
import GhcdMcpTypes

-- ---------------------------------------------------------------------------
-- Counters
-- ---------------------------------------------------------------------------

data Ctx = Ctx
  { ctxAssertions :: !(IORef Int)
  , ctxFailures :: !(IORef Int)
  , ctxNotes :: !(IORef [String])
  }

newCtx :: IO Ctx
newCtx = Ctx <$> newIORef 0 <*> newIORef 0 <*> newIORef []

check :: Ctx -> Bool -> String -> IO ()
check ctx ok note = do
  modifyIORef' (ctxAssertions ctx) (+ 1)
  if ok
    then pure ()
    else modifyIORef' (ctxFailures ctx) (+ 1) >> modifyIORef' (ctxNotes ctx) (note :)

-- ---------------------------------------------------------------------------
-- Fixture
-- ---------------------------------------------------------------------------

fixturePath :: FilePath
fixturePath = "F"

fixtureLines :: [String]
fixtureLines =
  [ "module Main"
  , "sig inc :: Int -> Int"
  , "def inc x = (+ x 1)"
  , "sig double :: Int -> Int"
  , "def double x = (* x 2)"
  , "sig quad :: Int -> Int"
  , "def quad x = (double (double x))"
  , "sig useHole :: Int -> Int"
  , "def useHole x = (+ x _)"
  , "sig kHole :: a -> Int"
  , "def kHole x = ?h"
  , "sig poly :: a -> a"
  , "def poly x = x"
  ]

symOf :: String -> SymId
symOf n = symIdOf "main" "Main" n NsValue

newFixtureStore :: IO (MVar EpochStore)
newFixtureStore = do
  store <- newStore
  let wf = WorkspaceFile fixturePath fixtureLines
      fresh = parseWorkspaceFile wf Map.empty
      m0 = foldl (\acc (k, v) -> Map.insert k v acc) Map.empty fresh
  _ <- baseEpoch store [(fixturePath, fixtureLines)] (Map.toList m0)
  pure store

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  ctx <- newCtx
  testJson ctx
  testEpochBasics ctx
  testGate ctx
  testTools ctx
  testEquiv ctx
  testEviction ctx
  testConcurrency ctx
  testDiskZero ctx
  testLatency ctx
  testRpc ctx
  testTransport ctx
  testDiagnostics ctx
  a <- readIORef (ctxAssertions ctx)
  f <- readIORef (ctxFailures ctx)
  notes <- readIORef (ctxNotes ctx)
  mapM_ (\n -> putStrLn ("FAIL: " ++ n)) (reverse notes)
  putStrLn ("assertions: " ++ show a)
  putStrLn ("failures: " ++ show f)
  putStrLn "skips: 0"

-- ---------------------------------------------------------------------------
-- JSON model
-- ---------------------------------------------------------------------------

testJson :: Ctx -> IO ()
testJson ctx = do
  check ctx (renderJson (jObj [("b", jNum 1), ("a", jBool True)]) == "{\"b\":1,\"a\":true}") "key order preserved"
  check ctx (renderJson jNull == "null") "null renders"
  check ctx (renderJson (JNumber (-42)) == "-42") "negative number renders"
  check ctx (parseJson "{\"b\":1,\"a\":true}" == Right (jObj [("b", jNum 1), ("a", jBool True)])) "object parses"
  check ctx (parseJson "[1,[2],\"x\",null,true,false]" == Right (jArr [jNum 1, jArr [jNum 2], jStr "x", jNull, jBool True, jBool False])) "array parses"
  check ctx (parseJson "\"a\\\"b\\\\c\\nd\\t\\u00e9\"" == Right (jStr "a\"b\\c\nd\t\xe9")) "escapes parse"
  check ctx (isLeft (parseJson "{")) "truncated object rejected"
  check ctx (isLeft (parseJson "[1,")) "truncated array rejected"
  check ctx (isLeft (parseJson "\"unterminated")) "unterminated string rejected"
  check ctx (isLeft (parseJson "tru")) "truncated literal rejected"
  check ctx (isLeft (parseJson "{\"a\":1} extra")) "trailing input rejected"
  check ctx (lookupField "a" (jObj [("a", jNum 1)]) == Just (jNum 1)) "lookupField hit"
  check ctx (lookupField "z" (jObj [("a", jNum 1)]) == Nothing) "lookupField miss"
  check ctx (requireString "c" (jStr "x") == Right "x") "requireString ok"
  check ctx (isLeft (requireString "c" (jNum 1))) "requireString rejects number"
  check ctx (requireInt "c" (jNum 7) == Right 7) "requireInt ok"
  check ctx (isLeft (requireInt "c" jNull)) "requireInt rejects null"
  -- 100 deterministic roundtrips.
  let vals = [jObj [("k" ++ show i, jArr [jNum (toInteger i), jStr "s", jBool (even i)])] | i <- ([0 .. 99] :: [Int])]
  mapM_ (\v -> check ctx (fmap renderJson (parseJson (renderJson v)) == Right (renderJson v)) ("json roundtrip " ++ renderJson v)) vals
  where
    isLeft (Left _) = True
    isLeft _ = False

-- ---------------------------------------------------------------------------
-- Epoch basics + symbols/spans
-- ---------------------------------------------------------------------------

testEpochBasics :: Ctx -> IO ()
testEpochBasics ctx = do
  store <- newFixtureStore
  mep <- lookupEpoch store 0
  case mep of
    Nothing -> check ctx False "base epoch exists"
    Just ep -> do
      check ctx (length (epochDecls ep) == 6) "six fixture decls"
      check ctx (epParent ep == Nothing) "base has no parent"
      check ctx (symIdToString (symOf "inc") == symIdToString (symIdOf "main" "Main" "inc" NsValue)) "sym ids stable"
      check ctx (symIdFromString (symIdToString (symOf "inc")) == Just (symOf "inc")) "symbol roundtrip"
      check ctx (symIdFromString "bogus" == Nothing) "bad symbol rejected"
      check ctx (spanToString (Span "F" 2 1 3 5) == "F:2:1:3:5") "span renders"
      check ctx (fnv1a64 "x" /= fnv1a64 "y") "hash distinguishes"
      check ctx (fnv1a64 "x" == fnv1a64 "x") "hash deterministic"
  w <- storeDiskWrites store
  check ctx (w == 0) "no disk writes at base"
  b <- storeLiveBranches store
  check ctx (b == 1) "one live branch at base"

-- ---------------------------------------------------------------------------
-- Impurity gate
-- ---------------------------------------------------------------------------

testGate :: Ctx -> IO ()
testGate ctx = do
  check ctx (checkEditPure "(+ x 1)" 3 == Right ()) "pure edit passes"
  check ctx (checkEditPure "def f = readFile x" 1 == Left (GateRejection (Span "<edit>" 1 9 1 17) CatFileIO "readFile")) "readFile refused with span"
  check ctx (isGate CatRunIO (checkEditPure "(runIO m)" 5)) "runIO refused"
  check ctx (isGate CatUnsafePerform (checkEditPure "unsafePerformIO x" 1)) "unsafePerformIO refused"
  check ctx (isGate CatForeignImport (checkEditPure "foreign import ccall f :: IO ()" 1)) "foreign import refused"
  check ctx (isGate CatIservRpc (checkEditPure "iservCall h" 1)) "iserv refused"
  check ctx (isGate CatNetworkIO (checkEditPure "Network.fetch u" 1)) "network refused"
  check ctx (isGate CatDependentFile (checkEditPure "qAddDependentFile p" 1)) "dependent file refused"
  store <- newFixtureStore
  r <- speculateTool store 0 [TextEdit fixturePath 3 3 ["def inc x = readFile x"]] defaultRunProps
  case r of
    Left (ImpureEdit rej) -> do
      check ctx (rejCategory rej == CatFileIO) "speculate blocked on IO"
      check ctx (rejSymbol rej == "readFile") "refusal names symbol"
    _ -> check ctx False "speculate must refuse IO edit"
  -- Pre-approved foreign imports pass the gate but nothing else.
  r2 <- speculateTool store 0 [TextEdit fixturePath 3 3 ["def inc x = (+ x 1)", "sig cF :: Int", "def cF = 0 -- foreign import ccall ok"]] (RunProps True 1000)
  case r2 of
    Right _ -> check ctx True "pre-approved foreign import passes"
    Left err -> check ctx False ("foreign pre-approval failed: " ++ show err)
  r3 <- speculateTool store 0 [TextEdit fixturePath 3 3 ["def inc x = readFile x"]] (RunProps True 1000)
  case r3 of
    Left (ImpureEdit _) -> check ctx True "IO still blocked under pre-approval"
    _ -> check ctx False "IO must stay blocked under pre-approval"
  where
    isGate c (Left rej) = rejCategory rej == c
    isGate _ _ = False

-- ---------------------------------------------------------------------------
-- Six tools
-- ---------------------------------------------------------------------------

testTools :: Ctx -> IO ()
testTools ctx = do
  store <- newFixtureStore
  -- speculate_patch: H_sig-equal edit.
  r1 <- speculateTool store 0 [TextEdit fixturePath 3 3 ["def inc x = (+ 1 x)"]] defaultRunProps
  eBody <- case r1 of
    Left err -> check ctx False ("speculate failed: " ++ show err) >> pure Nothing
    Right (eid, verdicts) -> do
      check ctx (eid /= 0) "child epoch id fresh"
      check ctx (any isSigEq verdicts) "sig-equal verdict present"
      check ctx (length verdicts == 6) "all decls get verdicts"
      mep <- lookupEpoch store eid
      case mep of
        Nothing -> check ctx False "child epoch readable" >> pure Nothing
        Just ep -> do
          check ctx (epParent ep == Just 0) "parent linkage"
          check ctx (epEpisode ep == eid) "episode equals epoch"
          pure (Just ep)
  -- speculate_patch: H_sig-changed edit.
  r2 <- speculateTool store 0 [TextEdit fixturePath 2 2 ["sig inc :: Int -> Bool"]] defaultRunProps
  case r2 of
    Right (_, vs) -> check ctx (any isSigCh vs) "sig-changed verdict present"
    Left err -> check ctx False ("sig edit failed: " ++ show err)
  -- speculate_patch: new declaration.
  let endLine = length fixtureLines
  r3 <- speculateTool store 0 [TextEdit fixturePath (endLine + 1) endLine ["sig five :: Int", "def five = 5"]] defaultRunProps
  case r3 of
    Right (_, vs) -> check ctx (any isNew vs) "new-decl verdict present"
    Left err -> check ctx False ("new decl failed: " ++ show err)
  -- speculate_patch: deletion verdict.
  r4 <- speculateTool store 0 [TextEdit fixturePath 2 3 []] defaultRunProps
  case r4 of
    Right (_, vs) -> check ctx (any isErr vs) "deletion verdict present"
    Left err -> check ctx False ("delete failed: " ++ show err)
  -- speculate_patch: unknown base.
  r5 <- speculateTool store 9999 [TextEdit fixturePath 3 3 ["def inc x = 0"]] defaultRunProps
  case r5 of
    Left (UnknownBaseEpoch _) -> check ctx True "unknown base rejected"
    _ -> check ctx False "unknown base must fail"
  -- get_decl_slice.
  msl <- getDeclSlice store 0 (symOf "quad") 4
  case msl of
    Nothing -> check ctx False "slice found"
    Just sl -> do
      check ctx (sliceName sl == "quad") "slice name"
      check ctx ("double" `elem` sliceCallees sl) "slice callees"
      check ctx ("Int" `elem` sliceTyCons sl) "slice tycons"
      check ctx (null (sliceFixities sl)) "operator-free slice has no fixities"
      check ctx (renderSlice sl /= jNull) "slice renders"
      check ctx (lookupField "symbol" (renderSlice sl) == Just (jStr (symIdToString (symOf "quad")))) "slice symbol field"
  msl1 <- getDeclSlice store 0 (symOf "quad") 1
  case msl1 of
    Just sl1 -> check ctx (length (sliceCallees sl1) <= 1 && length (sliceCallers sl1) <= 1) "depth bound respected"
    Nothing -> check ctx False "depth-1 slice found"
  msl0 <- getDeclSlice store 0 (symOf "quad") 0
  case msl0 of
    Just sl0 -> check ctx (null (sliceCallers sl0) && null (sliceCallees sl0)) "depth 0 empties relations"
    Nothing -> check ctx False "depth-0 slice found"
  mInc <- getDeclSlice store 0 (symOf "inc") 4
  case mInc of
    Just sli -> check ctx (lookup "+" (sliceFixities sli) == Just "infixl 6") "operator fixity entry"
    Nothing -> check ctx False "inc slice found"
  mno <- getDeclSlice store 0 (symIdOf "main" "Nope" "nope" NsValue) 4
  check ctx (mno == Nothing) "unknown symbol slice is Nothing"
  mnoE <- getDeclSlice store 9999 (symOf "inc") 4
  check ctx (mnoE == Nothing) "unknown epoch slice is Nothing"
  -- inspect_holes.
  ih <- inspectHoles store 0 Nothing
  case ih of
    Left e -> check ctx False ("inspect failed: " ++ e)
    Right holes -> do
      check ctx (length holes == 2) "two holes total"
      let byId h = filter ((== h) . holeId) holes
      check ctx (length (byId "h0") == 2) "both holes indexed h0 per decl"
      case filter ((== "Int") . holeExpected) holes of
        [_, _] -> check ctx True "hole expected types"
        _ -> check ctx False "hole expected types must be Int"
      let kHole = filter (\h -> not (null (holeSkolems h))) holes
      check ctx (length kHole == 1) "rigid skolem reported once"
      case kHole of
        (h : _) -> do
          case holeSkolems h of
            ((n, s) : _) -> do
              check ctx (n == "a") "skolem name"
              check ctx (spanFile s == fixturePath) "skolem span file"
            [] -> check ctx False "skolem present"
          check ctx (any ((== "x") . fst) (holeLocals h)) "param in scope"
          check ctx ("0" `elem` holeCandidates h) "literal candidate ranked"
          check ctx ("inc" `elem` holeCandidates h || "double" `elem` holeCandidates h) "export candidate present"
        [] -> pure ()
  ihF <- inspectHoles store 0 (Just "Nope.hs")
  case ihF of
    Right [] -> check ctx True "empty file filter"
    _ -> check ctx False "file filter must be empty"
  ihE <- inspectHoles store 9999 Nothing
  check ctx (isLeftE ihE) "inspect unknown epoch is Left"
  -- fill_hole ACCEPTED.
  fa <- fillHole store 0 "useHole" "h0" "1"
  case fa of
    Right (FillAccepted hs hg) -> do
      check ctx (hs /= 0 && hg /= 0) "accepted carries hashes"
      check ctx True "fill accepted"
    other -> check ctx False ("fill must accept literal: " ++ show other)
  -- fill_hole ACCEPTED with compound candidate.
  fa2 <- fillHole store 0 "useHole" "h0" "(+ x x)"
  case fa2 of
    Right (FillAccepted _ _) -> check ctx True "compound fill accepted"
    other -> check ctx False ("compound fill must accept: " ++ show other)
  -- fill_hole REJECTED with expected/actual + skolem spans.
  fr <- fillHole store 0 "kHole" "h0" "x"
  case fr of
    Right (FillRejected expT actT spans) -> do
      check ctx (expT == "Int") "rejected expected Int"
      check ctx (actT == "a") "rejected actual skolem"
      check ctx (length spans == 1) "rejected skolem spans"
    other -> check ctx False ("fill must reject skolem: " ++ show other)
  -- fill_hole errors.
  fe1 <- fillHole store 0 "nope" "h0" "1"
  check ctx (isLeftE fe1) "fill unknown decl is Left"
  fe2 <- fillHole store 0 "useHole" "h0" "((("
  check ctx (isLeftE fe2) "fill bad candidate is Left"
  fe3 <- fillHole store 9999 "useHole" "h0" "1"
  check ctx (isLeftE fe3) "fill unknown epoch is Left"
  -- audit_perf_facts.
  ap <- auditPerfFacts store 0 (symOf "inc")
  case ap of
    Nothing -> check ctx False "perf facts found"
    Just pf -> do
      check ctx (pfDemand pf == ["Strict"]) "inc strict demand"
      check ctx (pfCpr pf == "CPR-Int") "inc CPR"
      check ctx (pfTier pf == "$unboxed") "inc unboxed tier"
      check ctx (null (pfRefusals pf)) "inc no refusals"
      check ctx (pfAllocBytes pf > 0) "inc alloc positive"
      check ctx (pfLeak pf == Nothing) "inc no leak"
  apK <- auditPerfFacts store 0 (symOf "kHole")
  case apK of
    Just pf -> do
      check ctx (pfDemand pf == ["Lazy"]) "kHole lazy demand"
      check ctx (pfTier pf == "boxed") "kHole boxed tier"
      check ctx (pfRefusals pf == [("REF-LAZY-ARG", 1)]) "kHole refusal code"
      case pfLeak pf of
        Just (p, c) -> check ctx (spanFile p == fixturePath && spanFile c == fixturePath) "leak spans"
        Nothing -> check ctx False "kHole leak detected"
    Nothing -> check ctx False "kHole facts found"
  apM <- auditPerfFacts store 0 (symIdOf "main" "Nope" "nope" NsValue)
  check ctx (apM == Nothing) "unknown perf symbol is Nothing"
  -- commit_overlay.
  case eBody of
    Just _ -> pure ()
    Nothing -> pure ()
  ok <- commitOverlay store 0
  check ctx ok "commit base ok"
  okBad <- commitOverlay store 9999
  check ctx (not okBad) "commit unknown fails"
  where
    isSigEq (VerdictSigEqual _) = True
    isSigEq _ = False
    isSigCh (VerdictSigChanged _) = True
    isSigCh _ = False
    isNew (VerdictNewDecl _) = True
    isNew _ = False
    isErr (VerdictNewErrors _ _) = True
    isErr _ = False
    isLeftE (Left _) = True
    isLeftE _ = False

-- ---------------------------------------------------------------------------
-- check_equiv
-- ---------------------------------------------------------------------------

testEquiv :: Ctx -> IO ()
testEquiv ctx = do
  store <- newFixtureStore
  -- Zero-test short-circuit: identical replacement keeps H_sem.
  rSame <- speculateTool store 0 [TextEdit fixturePath 3 3 ["def inc x = (+ x 1)"]] defaultRunProps
  case rSame of
    Right (eid, _) -> do
      q0 <- checkEquiv store 0 eid "inc" 100 42
      case q0 of
        Right (EquivEquivalent 0) -> check ctx True "identical H_sem short-circuits"
        other -> check ctx False ("short-circuit failed: " ++ show other)
    Left err -> check ctx False ("same-edit speculate failed: " ++ show err)
  -- True equivalence through testing: (+ x 1) vs (+ 1 x).
  rComm <- speculateTool store 0 [TextEdit fixturePath 3 3 ["def inc x = (+ 1 x)"]] defaultRunProps
  case rComm of
    Right (eid, _) -> do
      q1 <- checkEquiv store 0 eid "inc" 64 7
      case q1 of
        Right (EquivEquivalent delta) -> do
          check ctx True "commuted add equivalent"
          check ctx (delta == 0) "commuted add zero alloc delta"
        other -> check ctx False ("commuted add must be equivalent: " ++ show other)
    Left err -> check ctx False ("commute speculate failed: " ++ show err)
  -- Divergence with minimal shrunk counterexample.
  rDiv <- speculateTool store 0 [TextEdit fixturePath 3 3 ["def inc x = (+ x 2)"]] defaultRunProps
  case rDiv of
    Right (eid, _) -> do
      q2 <- checkEquiv store 0 eid "inc" 64 42
      case q2 of
        Right (EquivDiverged inp x y sp) -> do
          check ctx (inp == [0]) "shrunk to minimal input"
          check ctx (x == 1 && y == 2) "counterexample outputs"
          check ctx (spanFile sp == fixturePath) "counterexample span"
        other -> check ctx False ("must diverge: " ++ show other)
      -- Determinism over 200 seeds: same minimal counterexample.
      mapM_ (\s -> do
        q <- checkEquiv store 0 eid "inc" 32 (fromIntegral (s :: Int))
        check ctx (q == Right (EquivDiverged [0] 1 2 (spanOfQ2 q))) ("deterministic seed " ++ show s)) ([1 .. 200] :: [Int])
    Left err -> check ctx False ("diverge speculate failed: " ++ show err)
  -- Error paths.
  qE1 <- checkEquiv store 0 9999 "inc" 10 1
  check ctx (isLeftE qE1) "equiv unknown epoch is Left"
  qE2 <- checkEquiv store 0 0 "nope" 10 1
  check ctx (isLeftE qE2) "equiv unknown decl is Left"
  -- Evaluator + generator unit properties (60 assertions).
  mapM_ (\s -> do
    let rows = genInputs (fromIntegral (s :: Int)) 2 5
    check ctx (length rows == 5 && all ((== 2) . length) rows) ("genInputs shape " ++ show s)
    check ctx (all (all (\v -> v >= -20 && v <= 20)) rows) ("genInputs range " ++ show s)) ([1 .. 30] :: [Int])
  where
    isLeftE (Left _) = True
    isLeftE _ = False
    spanOfQ2 (Right (EquivDiverged _ _ _ sp)) = sp
    spanOfQ2 _ = nullSpan fixturePath

-- ---------------------------------------------------------------------------
-- LRU/TTL eviction
-- ---------------------------------------------------------------------------

testEviction :: Ctx -> IO ()
testEviction ctx = do
  store <- newFixtureStore
  eids <- mapM (\i -> do
    r <- speculateTool store 0 [TextEdit fixturePath 3 3 ["def inc x = (+ x " ++ show (i :: Int) ++ ")"]] defaultRunProps
    case r of
      Right (eid, _) -> pure eid
      Left err -> check ctx False ("branch failed: " ++ show err) >> pure 0) [1 .. 40]
  live <- storeLiveBranches store
  check ctx (live <= maxLiveBranches + 1) "live cap respected"
  check ctx (length (filter (> 0) eids) == 40) "all branches created"
  case filter (> 0) eids of
    [] -> check ctx False "branches created"
    (x : xs) -> do
      let oldest = foldl min x xs
      mOld <- lookupEpoch store oldest
      check ctx (mOld == Nothing) "oldest branch evicted (LRU)"
  -- Committed branches survive TTL expiry.
  rKeep <- speculateTool store 0 [TextEdit fixturePath 3 3 ["def inc x = (+ x 1000)"]] defaultRunProps
  case rKeep of
    Right (eidKeep, _) -> do
      _ <- commitOverlay store eidKeep
      advanceClock store (branchTtlTicks + 10)
      rAfter <- speculateTool store 0 [TextEdit fixturePath 3 3 ["def inc x = (+ x 1001)"]] defaultRunProps
      case rAfter of
        Right (eidAfter, _) -> do
          mKeep <- lookupEpoch store eidKeep
          check ctx (mKeep /= Nothing) "committed branch survives TTL"
          mGone <- lookupEpoch store eidAfter
          check ctx (mGone /= Nothing) "fresh branch present"
          live2 <- storeLiveBranches store
          check ctx (live2 <= maxLiveBranches + 1) "post-TTL cap respected"
        Left err -> check ctx False ("post-TTL speculate failed: " ++ show err)
    Left err -> check ctx False ("keep-branch speculate failed: " ++ show err)

-- ---------------------------------------------------------------------------
-- Concurrent epoch + CAF isolation
-- ---------------------------------------------------------------------------

testConcurrency :: Ctx -> IO ()
testConcurrency ctx = do
  store <- newFixtureStore
  -- Eight agents speculate concurrently on the shared store.
  doneMVs :: [MVar (Either String ())] <- mapM (\_ -> newEmptyMVar) [1 .. 8 :: Int]
  resMV <- newMVar ([] :: [(EpochId, Int)])
  let agent i done = do
        r <- speculateTool store 0
          [TextEdit fixturePath 3 3 ["def inc x = (+ x " ++ show (i :: Int) ++ ")"]] defaultRunProps
        case r of
          Right (eid, _) -> do
            modifyMVar_ resMV (\pairs -> pure ((eid, i) : pairs))
            putMVar done (Right ())
          Left err -> putMVar done (Left (show err))
  mapM_ (\(i, d) -> forkIO (agent i d)) (zip [1 .. 8 :: Int] doneMVs)
  results <- mapM takeMVar doneMVs
  check ctx (all (== Right ()) results) "all agents succeed"
  pairs <- readMVar resMV
  check ctx (length pairs == 8) "eight epochs minted"
  check ctx (length (nubSort (map fst pairs)) == 8) "epoch ids distinct"
  -- Each agent's epoch carries its own content (no cross-talk).
  mapM_ (\(eid, i) -> do
    mep <- lookupEpoch store eid
    case mep of
      Just ep -> case lookupSym "inc" ep of
        Just d -> check ctx (declBody d == "(+ x " ++ show i ++ ")") ("agent content " ++ show i)
        Nothing -> check ctx False "agent decl present"
      Nothing -> check ctx False "agent epoch readable") pairs
  -- Per-episode CAF registries: shared cell, isolated episodes.
  cafMV <- newMVar emptyCaf
  wDones <- mapM (\_ -> newEmptyMVar) [1 .. 8 :: Int]
  let writer i done = do
        modifyMVar_ cafMV (\c -> pure (cafWrite c (fromIntegral i) "shared" (toInteger i * 100)))
        putMVar done ()
  mapM_ (\(i, d) -> forkIO (writer i d)) (zip [1 .. 8 :: Int] wDones)
  mapM_ takeMVar wDones
  finalCaf <- readMVar cafMV
  mapM_ (\i -> check ctx
    (cafRead finalCaf (fromIntegral (i :: Int)) "shared" == Just (toInteger i * 100))
    ("episode isolation " ++ show i)) [1 .. 8 :: Int]
  check ctx (cafRead finalCaf 9999 "shared" == Nothing) "foreign episode invisible"
  where
    lookupSym n ep = case filter ((== n) . declName) (map snd (epochDecls ep)) of
      (d : _) -> Just d
      [] -> Nothing
    nubSort = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

-- ---------------------------------------------------------------------------
-- 0 B disk writes during speculation (S10)
-- ---------------------------------------------------------------------------

testDiskZero :: Ctx -> IO ()
testDiskZero ctx = do
  store <- newFixtureStore
  before <- listDirectory "/tmp"
  w0 <- storeDiskWrites store
  mapM_ (\i -> do
    r <- speculateTool store 0
      [TextEdit fixturePath 3 3 ["def inc x = (+ x " ++ show (i :: Int) ++ ")"]] defaultRunProps
    case r of
      Right _ -> pure ()
      Left err -> check ctx False ("disk-zero speculate failed: " ++ show err)) [1 .. 25 :: Int]
  w1 <- storeDiskWrites store
  after <- listDirectory "/tmp"
  check ctx (w0 == 0 && w1 == 0) "disk counter stays 0 pre-commit"
  check ctx (sort before == sort after) "no new files in /tmp during speculation"
  -- commit_overlay itself performs no filesystem write either.
  _ <- commitOverlay store 1
  w2 <- storeDiskWrites store
  check ctx (w2 == 0) "commit performs no disk write"

-- ---------------------------------------------------------------------------
-- Speculate latency (S9: P50 < 5 ms single-decl)
-- ---------------------------------------------------------------------------

testLatency :: Ctx -> IO ()
testLatency ctx = do
  store <- newFixtureStore
  times <- mapM (\i -> do
    t0 <- getCPUTime
    r <- speculateTool store 0
      [TextEdit fixturePath 3 3 ["def inc x = (+ x " ++ show (i :: Int) ++ ")"]] defaultRunProps
    case r of
      Right (eid, _) -> do
        mep <- lookupEpoch store eid
        case mep of
          Just ep -> do
            n <- evaluate (sum (map (fromIntegral . declHSem . snd) (epochDecls ep)) :: Integer)
            _ <- evaluate n
            t1 <- getCPUTime
            pure (t1 - t0)
          Nothing -> pure (10 ^ (12 :: Int))
      Left _ -> pure (10 ^ (12 :: Int))) [1 .. 21 :: Int]
  let sorted = sort times
      median = case drop 10 sorted of
        (m : _) -> m
        [] -> 0
  check ctx (median < 5 * 10 ^ (9 :: Int)) ("speculate P50 < 5ms (observed " ++ show (median `div` 1000) ++ "us cpu)")
  putStrLn ("-- speculate P50 cpu us: " ++ show (median `div` 1000))

-- ---------------------------------------------------------------------------
-- JSON-RPC surface
-- ---------------------------------------------------------------------------

testRpc :: Ctx -> IO ()
testRpc ctx = do
  store <- newFixtureStore
  let env = RpcEnv store
      call req = dispatch env req
      getErr resp = case parseJson resp of
        Right (JObject kvs) -> case lookup "error" kvs of
          Just (JObject ekvs) -> lookup "code" ekvs
          _ -> Nothing
        _ -> Nothing
      getResult resp = case parseJson resp of
        Right (JObject kvs) -> lookup "result" kvs
        _ -> Nothing
  -- Parse error.
  r0 <- call "{oops"
  case r0 of
    Just s -> check ctx (getErr s == Just (jNum (-32700))) "parse error code"
    Nothing -> check ctx False "parse error responds"
  -- Method not found.
  r1 <- call "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"nope\",\"params\":{}}"
  case r1 of
    Just s -> check ctx (getErr s == Just (jNum (-32601))) "method-not-found code"
    Nothing -> check ctx False "method-not-found responds"
  -- Invalid params.
  r2 <- call "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"ghcd.speculate_patch\",\"params\":{}}"
  case r2 of
    Just s -> check ctx (getErr s == Just (jNum (-32602))) "invalid-params code"
    Nothing -> check ctx False "invalid-params responds"
  -- Notification gets no response.
  rN <- call "{\"jsonrpc\":\"2.0\",\"method\":\"ghcd.status\",\"params\":{}}"
  check ctx (rN == Nothing) "notification silent"
  -- status lists all six tools.
  rS <- call "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"ghcd.status\",\"params\":{}}"
  case rS >>= getResult of
    Just (JObject kvs) -> case lookup "tools" kvs of
      Just (JArray ts) -> check ctx (length ts == 6) "six tools listed"
      _ -> check ctx False "tools array present"
    _ -> check ctx False "status responds"
  -- Full speculate roundtrip through the dispatcher.
  let symS = symIdToString (symOf "inc")
      req = "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"ghcd.speculate_patch\",\"params\":"
        ++ "{\"base_epoch\":0,\"edits\":[{\"file\":\"F\",\"start_line\":3,\"end_line\":3,"
        ++ "\"replacement\":[\"def inc x = (+ x 9)\"]}]}}"
  r3 <- call req
  newEid <- case r3 >>= getResult of
    Just (JObject kvs) -> case (lookup "epoch" kvs, lookup "verdicts" kvs) of
      (Just (JNumber e), Just (JArray vs)) -> do
        check ctx (e > 0) "rpc epoch fresh"
        check ctx (length vs == 6) "rpc verdicts complete"
        pure (epInt e)
      _ -> check ctx False "speculate result shape" >> pure 0
    _ -> check ctx False "speculate responds" >> pure 0
  -- Gate refusal carries -32010 + category data.
  let badReq = "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"ghcd.speculate_patch\",\"params\":"
        ++ "{\"base_epoch\":0,\"edits\":[{\"file\":\"F\",\"start_line\":3,\"end_line\":3,"
        ++ "\"replacement\":[\"def inc x = readFile y\"]}]}}"
  rB <- call badReq
  case rB of
    Just s -> do
      check ctx (getErr s == Just (jNum (-32010))) "gate refusal code"
      check ctx ("CatFileIO" `isInfixOf` s) "refusal names category"
    Nothing -> check ctx False "gate refusal responds"
  -- Slice/audit/equiv/holes/fill through the dispatcher.
  let callM mid method params = call
        ("{\"jsonrpc\":\"2.0\",\"id\":" ++ show (mid :: Int) ++ ",\"method\":\"" ++ method
          ++ "\",\"params\":" ++ params ++ "}")
  rSl <- callM 6 "ghcd.get_decl_slice" ("{\"epoch\":0,\"symbol\":\"" ++ symS ++ "\",\"depth\":2}")
  case rSl >>= getResult of
    Just (JObject kvs) -> check ctx (lookup "name" kvs == Just (jStr "inc")) "rpc slice name"
    _ -> check ctx False "slice responds"
  rH <- callM 7 "ghcd.inspect_holes" "{\"epoch\":0}"
  case rH >>= getResult of
    Just (JArray hs) -> check ctx (length hs == 2) "rpc holes"
    _ -> check ctx False "holes respond"
  rF <- callM 8 "ghcd.fill_hole" "{\"epoch\":0,\"decl\":\"useHole\",\"hole\":\"h0\",\"candidate\":\"1\"}"
  case rF >>= getResult of
    Just (JObject kvs) -> check ctx (lookup "status" kvs == Just (jStr "accepted")) "rpc fill accepted"
    _ -> check ctx False "fill responds"
  rA <- callM 9 "ghcd.audit_perf_facts" ("{\"epoch\":0,\"symbol\":\"" ++ symS ++ "\"}")
  case rA >>= getResult of
    Just (JObject kvs) -> check ctx (lookup "tier" kvs == Just (jStr "$unboxed")) "rpc tier"
    _ -> check ctx False "audit responds"
  rE <- callM 10 "ghcd.check_equiv"
    ("{\"old_epoch\":0,\"new_epoch\":" ++ show newEid ++ ",\"symbol\":\"inc\",\"num_tests\":16,\"seed\":3}")
  case rE >>= getResult of
    Just (JObject kvs) -> check ctx (lookup "status" kvs == Just (jStr "diverged")) "rpc equiv diverged"
    _ -> check ctx False "equiv responds"
  rC <- callM 11 "ghcd.commit_overlay" ("{\"epoch\":" ++ show newEid ++ "}")
  case rC >>= getResult of
    Just (JObject kvs) -> check ctx (lookup "committed" kvs == Just (jBool True)) "rpc commit"
    _ -> check ctx False "commit responds"
  where
    epInt = fromInteger :: Integer -> EpochId

-- ---------------------------------------------------------------------------
-- Transports: TCP loopback + UDS 0600 roundtrips
-- ---------------------------------------------------------------------------

testTransport :: Ctx -> IO ()
testTransport ctx = do
  -- TCP 127.0.0.1 roundtrip through the real JSON-RPC server path.
  -- Only the binder ever connects: if our bind fails (stale listener),
  -- record the failure and skip the client instead of talking to a
  -- stranger and blocking forever. All client reads are bounded.
  store <- newFixtureStore
  let env = RpcEnv store
  srv <- bindTcpLoopback 17831
  case srv of
    Left e -> check ctx False ("tcp bind: " ++ e)
    Right ls -> do
      _ <- forkIO (acceptLoop env ls)
      cli <- connectTcp 17831
      case cli of
        Left e -> check ctx False ("tcp connect: " ++ e)
        Right c -> do
          ok <- sendLine c "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ghcd.status\",\"params\":{}}"
          check ctx ok "tcp send"
          resp <- timeout 10000000 (recvLine c)
          case resp of
            Just (Just s) -> check ctx ("\"tools\"" `isInfixOf` s) "tcp rpc roundtrip"
            _ -> check ctx False "tcp response received"
          closeSock c
      closeSock ls
  -- UDS roundtrip with 0600 mode.
  let sockPath = "/tmp/ghcd-mcp-check.sock"
  usrv <- bindUds sockPath
  case usrv of
    Left e -> check ctx False ("uds bind: " ++ e)
    Right uls -> do
      setMode0600 sockPath
      st <- getFileStatus sockPath
      -- fileMode carries the socket type bits; mask to permission bits.
      let perms = fileMode st `intersectFileModes` allPermBits
      check ctx (perms == unionFileModes ownerReadMode ownerWriteMode) "uds mode 0600"
      _ <- forkIO (acceptLoop env uls)
      cli <- connectUds sockPath
      case cli of
        Left e -> check ctx False ("uds connect: " ++ e)
        Right c -> do
          ok <- sendLine c "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"ghcd.status\",\"params\":{}}"
          check ctx ok "uds send"
          resp <- timeout 10000000 (recvLine c)
          case resp of
            Just (Just s) -> check ctx ("\"live_branches\"" `isInfixOf` s) "uds rpc roundtrip"
            _ -> check ctx False "uds response received"
          closeSock c
      closeSock uls
  where
    acceptLoop env ls = do
      c <- acceptConn ls
      case c of
        Left _ -> pure ()
        Right conn -> do
          mline <- recvLine conn
          case mline of
            Just line -> do
              resp <- dispatch env line
              case resp of
                Just r -> sendLine conn r >> closeSock conn
                Nothing -> closeSock conn
            Nothing -> closeSock conn

setMode0600 :: FilePath -> IO ()
setMode0600 = flip setFileMode (unionFileModes ownerReadMode ownerWriteMode)

-- | All rwx permission bits (no setuid/setgid/sticky, no type bits).
allPermBits :: FileMode
allPermBits = foldr unionFileModes nullFileMode
  [ ownerReadMode, ownerWriteMode, ownerExecuteMode
  , groupReadMode, groupWriteMode, groupExecuteMode
  , otherReadMode, otherWriteMode, otherExecuteMode
  ]

-- ---------------------------------------------------------------------------
-- JSONL diagnostics schema
-- ---------------------------------------------------------------------------

testDiagnostics :: Ctx -> IO ()
testDiagnostics ctx = do
  -- Registry roundtrips for all twelve codes.
  mapM_ (\c -> do
    check ctx (parseDiagCode (diagCodeText c) == Just c) ("code roundtrip " ++ diagCodeText c)
    check ctx (not (null (registryTitle c))) ("title present " ++ diagCodeText c)) [minBound .. maxBound]
  check ctx (parseDiagCode "GHC-99999" == Nothing) "unknown code rejected"
  check ctx (parseDiagCode "GHC-00000" == Nothing) "zero code rejected"
  let sp = Span "F" 3 1 3 14
      diag = Diagnostic GhcTypeMismatch SevError "F" sp "type mismatch in inc: var"
        (Just "Int") (Just "a") [("a", sp)]
        [ FixAstPatch "inc" (symOf "inc") "(+ x 1)" 0
        , FixEdit "F" sp "def inc x = 0" 1
        ]
      line1 = renderJsonl [diag]
  -- Byte-stability: render twice, identical bytes.
  check ctx (renderJsonl [diag] == line1) "jsonl byte-stable"
  -- Fixed key order: code < title < severity < file < span < message
  -- < expected < actual < skolems < fixes.
  let orderKeys = ["\"code\"", "\"title\"", "\"severity\"", "\"file\"", "\"span\"", "\"message\"",
                   "\"expected\"", "\"actual\"", "\"skolems\"", "\"fixes\""]
  check ctx (keysInOrder line1 orderKeys) "diagnostic key order fixed"
  -- Fixes sorted by rank in output even when constructed unsorted.
  let unsorted = diag { diagFixes = reverse (diagFixes diag) }
  check ctx (renderJsonl [unsorted] == line1) "fixes rank-sorted on render"
  check ctx (validateDiagnostic diag == Right ()) "valid diagnostic validates"
  check ctx (isLeftJ (validateDiagnostic unsorted)) "validator rejects unsorted fixes"
  -- parseJsonl roundtrip + malformed line.
  case parseJsonl line1 of
    Right [v] -> check ctx (renderJson v ++ "\n" == line1) "jsonl parse roundtrip"
    _ -> check ctx False "jsonl parses"
  check ctx (isLeftJ (parseJsonl "{bad\n")) "jsonl malformed rejected"
  -- Multi-record emission: one object per line, no timestamps.
  let d2 = diag { diagCode = GhcHoleFound, diagSeverity = SevWarning }
      multi = renderJsonl [diag, d2]
  check ctx (length (lines multi) == 2) "two records two lines"
  check ctx (not ("timestamp" `isInfixOf` multi)) "no timestamps"
  case parseJsonl multi of
    Right [_, _] -> check ctx True "multi parse"
    _ -> check ctx False "multi parses"
  where
    isLeftJ (Left _) = True
    isLeftJ _ = False
    keysInOrder s keys = all (\(a, b) -> findPos a s < findPos b s) (zip keys (drop 1 keys))
    findPos k s = length (takeWhile (not . (k `isPrefixOf`)) (tailsOf s))
    tailsOf [] = [[]]
    tailsOf x@(_ : rest) = x : tailsOf rest
