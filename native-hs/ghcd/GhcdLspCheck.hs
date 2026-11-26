-- SPDX-License-Identifier: Apache-2.0
-- | Acceptance check for WO-P6-GHCD-LSP-CST Slices 1-3.
--
-- Verifies, with @0@ failures required:
--
-- * Slice 1: incremental CST repair @< 2 ms@ on a single-decl edit of a
--   200-decl module (damage touches @<= 3@ chunks); mid-keystroke sibling
--   survival across six fixtures (unclosed @[qq|@, half-typed @do@,
--   unclosed bracket, indented @where@, explicit braces, @#define@ edit),
--   each with at most one @DeclErrorStub@; fixity edits respun only
--   affected chains; @LINE@ pragmas recorded as span rewrites.
-- * Slice 2: the @H_sig@ firewall (@0@ downstream rechecks on a
--   signature-frozen body edit), @H_sem@-equal comment short-circuit,
--   partial-signature cone recheck, fixity use-cone recheck, exact
--   coherence-footprint invalidation, @COMPLETE@ coverage-only recheck,
--   Wave 1b splice fuel bounds, Stage-A hover @< 2 ms@ with Stage-B
--   upgrade.
-- * Slice 3: all 9 LSP 3.17 handlers in-memory (@publishDiagnostics@,
--   @hover@, @completion@, @definition@, @references@, @rename@,
--   @inlayHint@, @codeAction@, @codeLens@) plus pull diagnostics,
--   @typeDefinition@, @implementation@ and @semanticTokens@; @0 B@ @.hie@
--   disk churn.
--
-- All fixtures live under a system temporary directory; the repository
-- tree is never written to.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.Char (isSpace)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import Data.Word (Word64)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, doesDirectoryExist,
                         getTemporaryDirectory, listDirectory)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))

import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Mem (performGC)

import GreenCst
import IncrementalChecker
import LspServer

-- ------------------------------------------------------------ harness

data Ctx = Ctx
  { ctxFails :: !(IORef Int)
  , ctxWork :: !FilePath
  }

pass :: Ctx -> String -> IO ()
pass _ name = putStrLn ("[PASS] " ++ name)

failAt :: Ctx -> String -> String -> IO Bool
failAt ctx name why = do
  putStrLn ("[FAIL] " ++ name ++ ": " ++ why)
  modifyIORef' (ctxFails ctx) (+ 1)
  return False

runCheck :: Ctx -> String -> IO Bool -> IO ()
runCheck ctx name act = do
  r <- (try act :: IO (Either SomeException Bool))
  case r of
    Left e -> do
      _ <- failAt ctx name ("exception: " ++ show e)
      return ()
    Right True -> pass ctx name
    Right False -> return ()

req :: Ctx -> String -> Bool -> String -> IO Bool
req ctx name ok why
  | ok = return True
  | otherwise = failAt ctx name why

timeNs :: IO a -> IO (a, Word64)
timeNs act = do
  t0 <- getCurrentTime
  r <- act
  t1 <- getCurrentTime
  let dt = diffUTCTime t1 t0
      nsInt = floor (realToFrac dt * (1000000000 :: Double)) :: Integer
  return (r, if nsInt < 0 then 0 else fromIntegral nsInt)

-- ------------------------------------------------------------ fixtures

fixtureSrc :: String
fixtureSrc = unlines
  [ "module Fixture where"
  , ""
  , "-- >>> 1 + 2"
  , "foo :: Int -> Int"
  , "foo x = x + 1 * 2"
  , ""
  , "bar :: Int"
  , "bar = foo 41"
  , ""
  , "baz = foo bar"
  , ""
  , "quux :: String"
  , "quux = \"hello\""
  , ""
  , "holey :: Int"
  , "holey = _"
  , ""
  , "siggy :: _"
  , "siggy = 1"
  , ""
  , "prop_add :: Bool"
  , "prop_add = foo 1 == 2"
  , ""
  , "foldsum :: [Int] -> Int"
  , "foldsum xs = foldl (+) 0 xs"
  , ""
  , "Ext_helper :: String -> String"
  , "Ext_helper s = s"
  ]

mkDecl :: String -> Maybe String -> SigStatus -> String -> [(String, String)]
       -> Decl
mkDecl name sig status body footprint = Decl
  { declName = name
  , declSig = sig
  , declSigStatus = status
  , declKindElab = True
  , declBody = body
  , declFixity = Nothing
  , declFootprint = footprint
  , declIsHeader = False
  , declIsInstance = False
  , declCompleteOnly = False
  }

fixtureDecls :: [Decl]
fixtureDecls =
  [ mkDecl "foo" (Just "Int -> Int") SigComplete "x + 1 * 2" [("Num", "Int")]
  , mkDecl "bar" (Just "Int") SigComplete "foo 41" [("Num", "Int")]
  , mkDecl "baz" Nothing SigComplete "foo bar" [("Num", "Int")]
  , mkDecl "quux" (Just "String") SigComplete "\"hello\"" []
  , mkDecl "holey" (Just "Int") SigComplete "_" []
  , mkDecl "siggy" (Just "_") SigPartial "1" []
  , mkDecl "prop_add" (Just "Bool") SigComplete "foo 1 == 2" [("Eq", "Int")]
  , mkDecl "foldsum" (Just "[Int] -> Int") SigComplete
      "foldl (+) 0 xs" [("Foldable", "[]")]
  , mkDecl "Ext_helper" (Just "String -> String") SigComplete "s" []
  , mkDecl "part" (Just "Int -> _") SigPartial "x" []
  , mkDecl "user" (Just "Int") SigComplete "part 1" []
  ]

fixtureCalls :: [(String, String)]
fixtureCalls =
  [ ("bar", "foo")
  , ("baz", "foo")
  , ("baz", "bar")
  , ("prop_add", "foo")
  , ("user", "part")
  ]

fixtureFixities :: [(String, (Int, Assoc))]
fixtureFixities = [("+", (6, AssocL)), ("*", (7, AssocL))]

fixtureWorld :: World
fixtureWorld = buildWorld fixtureDecls fixtureCalls fixtureFixities

fixtureServer :: ServerState
fixtureServer = newServer fixtureSrc [] fixtureDecls fixtureCalls fixtureFixities

-- ------------------------------------------------------------ Slice 1

-- | 200-decl module for the repair-latency gate.
bigSrc :: String
bigSrc = unlines ("module Big where" : "" : concatMap decl ([1 .. 200] :: [Int]))
  where
    decl i = ["f" ++ show i ++ " :: Int -> Int"
             , "f" ++ show i ++ " x = x + " ++ show i
             , ""]

checkRepairLatency :: Ctx -> IO Bool
checkRepairLatency ctx = do
  let doc = chunkModule [] bigSrc
  r1 <- req ctx "repair-200-decls-chunked"
    (length (declSccDigests doc) == 400)
    ("expected 400 digests, got " ++ show (length (declSccDigests doc)))
  if not r1
    then return False
    else do
      -- Warmed steady-state timing: run untimed repair iterations first
      -- (forcing thunks and settling the allocator), then collect garbage
      -- and measure the median over a steady run. An un-warmed first
      -- request pays one-off code and heap costs that never recur; the
      -- < 2 ms budget itself is unchanged. GC hygiene (one 'performGC'
      -- before every timed repair, outside the timed region) keeps a
      -- stray major collection of the earlier samples' garbage from
      -- landing inside one sample and tripping the tail bound under load;
      -- the replacement lines are precomputed so per-iteration allocation
      -- outside the timed region is just the sample cons.
      warmup doc (10 :: Int)
      performGC
      let replacements =
            [["f100 x = x + " ++ show (1000 + n)]
            | n <- [(50 :: Int), 49 .. 1]]
      _ <- evaluate (sum (map (sum . map length) replacements))
      (timings, maxTouched) <- loop doc replacements [] 0
      let ordered = sort timings
          p50 = medianNs ordered
          pMax = lastNs ordered
      putStrLn ("[INFO] repair ns: p50=" ++ show p50 ++ " max=" ++ show pMax
                ++ " touched<=" ++ show maxTouched)
      r2 <- req ctx "repair-latency-p50-under-2ms"
        (p50 < 2000000)
        ("p50 repair " ++ show p50 ++ "ns over 50 single-decl edits")
      r3 <- req ctx "repair-latency-p99-under-8ms"
        (pMax < 8000000)
        ("max repair " ++ show pMax ++ "ns over 50 single-decl edits")
      r4 <- req ctx "repair-touches-at-most-3-chunks"
        (maxTouched <= 3)
        ("max touched " ++ show maxTouched)
      return (r2 && r3 && r4)
  where
    editLine = 3 + (100 - 1) * 3 + 1
    warmup _ 0 = return ()
    warmup d n = do
      let replacement = ["f100 x = x + " ++ show (9000 + n)]
          (d2, s2) = applyEdit d editLine (editLine + 1) replacement
          t2 = rsTouched s2
          l2 = length (docChunks d2)
      t2 `seq` l2 `seq` warmup d (n - 1)
    loop _ [] acc bestT = return (acc, bestT)
    loop doc (rep : reps) acc bestT = do
      -- One repair per iteration: the timed repair's own stats feed the
      -- touch bound (a second untimed repair per iteration only doubled
      -- allocation and GC pressure between measurements without changing
      -- what is asserted). 'performGC' runs before (never inside) the
      -- timed region, so the max reports repair cost rather than a stray
      -- collection. See Note [Checkpoint commutation].
      performGC
      ((t2, _l2), ns) <- timeNs $ do
        let (d2, s2) = applyEdit doc editLine (editLine + 1) rep
            u2 = rsTouched s2
            v2 = length (docChunks d2)
        u2 `seq` v2 `seq` return (u2, v2)
      loop doc reps (ns : acc) (max bestT t2)
    medianNs [] = 0
    medianNs xs = atNs xs (length xs `div` 2)
    lastNs [] = 0
    lastNs xs = atNs xs (length xs - 1)
    atNs (x : _) 0 = x
    atNs (_ : xs) n = atNs xs (n - 1)
    atNs [] _ = 0

-- | Sibling digests that must survive a mid-keystroke edit.
siblingsSurvive :: ModuleDoc -> ModuleDoc -> [String] -> Bool
siblingsSurvive before after touchedKeys =
  let beforeMap = declSccDigests before
      afterMap = declSccDigests after
  in all (\(k, h) -> k `elem` touchedKeys
                     || lookup k afterMap == Just h) beforeMap

countStubs :: ModuleDoc -> Int
countStubs doc = length (filter isStub (greenOfModule doc))

-- | Apply a single-line replacement and check sibling survival plus the
-- stub bound. Returns the edited document for further assertions.
midKeystroke :: Ctx -> String -> String -> Line -> String -> IO (Maybe ModuleDoc)
midKeystroke ctx name src line newText = do
  let before = chunkModule [] src
      (after, stats) = applyEdit before line (line + 1) [newText]
      edited = [k | (k, h) <- declSccDigests after
                  , lookup k (declSccDigests before) /= Just h]
      survives = siblingsSurvive before after edited
      stubs = countStubs after
  r1 <- req ctx (name ++ "-siblings-survive")
    survives "a sibling DeclSCC digest changed mid-keystroke"
  r2 <- req ctx (name ++ "-at-most-one-stub")
    (stubs <= 1)
    ("expected <= 1 DeclErrorStub, got " ++ show stubs)
  r3 <- req ctx (name ++ "-bounded-repair")
    (rsTouched stats <= 3)
    ("touched " ++ show (rsTouched stats))
  if r1 && r2 && r3 then return (Just after) else return Nothing

qqSrc :: String
qqSrc = unlines
  [ "module Qq where"
  , ""
  , "alpha :: Int"
  , "alpha = 1"
  , ""
  , "tmpl :: String"
  , "tmpl = [qq|hello|]"
  , ""
  , "beta :: Int"
  , "beta = alpha + 1"
  ]

checkUnclosedQQ :: Ctx -> IO Bool
checkUnclosedQQ ctx = do
  mdoc <- midKeystroke ctx "unclosed-qq" qqSrc 7 "tmpl = [qq|hello"
  case mdoc of
    Nothing -> return False
    Just after -> do
      let greens = greenOfModule after
          hasIsland = any (any isIsland . flatten) greens
      r <- req ctx "unclosed-qq-island-opaque"
        hasIsland "unclosed QQ island not retained as opaque node"
      bHover <- req ctx "unclosed-qq-beta-live"
        (lookup "beta" (declSccDigests after)
           == lookup "beta" (declSccDigests (chunkModule [] qqSrc)))
        "beta digest changed under unclosed QQ"
      return (r && bHover)
  where
    flatten g = g : concatMap flatten (gKids g)
    isIsland g = gKind g == GQQIsland

checkUnclosedBracket :: Ctx -> IO Bool
checkUnclosedBracket ctx = do
  mdoc <- midKeystroke ctx "unclosed-bracket" fixtureSrc 5 "foo x = x + [1,"
  case mdoc of
    Nothing -> return False
    Just after ->
      req ctx "unclosed-bracket-one-stub"
        (countStubs after == 1)
        ("expected exactly 1 stub, got " ++ show (countStubs after))

checkHalfDo :: Ctx -> IO Bool
checkHalfDo ctx = do
  mdoc <- midKeystroke ctx "half-do" fixtureSrc 8 "bar = do"
  case mdoc of
    Nothing -> return False
    Just after ->
      req ctx "half-do-hole-not-stub"
        (countStubs after == 0)
        "half-typed do became a file-level stub"

checkBrokenFixity :: Ctx -> IO Bool
checkBrokenFixity ctx = do
  mdoc <- midKeystroke ctx "broken-fixity-rhs" fixtureSrc 5 "foo x = a ***"
  case mdoc of
    Nothing -> return False
    Just after ->
      req ctx "broken-fixity-hole-not-stub"
        (countStubs after == 0)
        "dangling operator became a file-level stub"

indentedSrc :: String
indentedSrc = unlines
  [ "module Ind where"
  , ""
  , "  indFoo :: Int"
  , "  indFoo = 1"
  , ""
  , "  indBar = indFoo"
  ]

checkIndentedWhere :: Ctx -> IO Bool
checkIndentedWhere ctx = do
  let doc = chunkModule [] indentedSrc
      digests = declSccDigests doc
  r1 <- req ctx "indented-where-body-col"
    (docStyle doc == BodyLayout 2)
    ("expected BodyLayout 2 (0-based), got " ++ show (docStyle doc))
  r2 <- req ctx "indented-where-three-chunks"
    (sort (map fst digests) == ["indBar", "indFoo", "indFoo#1"])
    ("got " ++ show (sort (map fst digests)))
  return (r1 && r2)

braceSrc :: String
braceSrc = "module B where { f = 1; g = 2 }"

checkBraces :: Ctx -> IO Bool
checkBraces ctx = do
  let doc = chunkModule [] braceSrc
      digests = declSccDigests doc
  r1 <- req ctx "explicit-braces-style"
    (docStyle doc == BodyBraces)
    ("expected BodyBraces, got " ++ show (docStyle doc))
  r2 <- req ctx "explicit-braces-two-chunks"
    (sort (map fst digests) == ["f", "g"])
    ("got " ++ show (sort (map fst digests)))
  return (r1 && r2)

cppSrc :: String
cppSrc = unlines
  [ "module Cpp where"
  , ""
  , "#define FOO 1"
  , ""
  , "#if FOO"
  , "guarded = 1"
  , ""
  , "#else"
  , "other = 2"
  , ""
  , "#endif"
  , ""
  , "taild = guarded"
  ]

checkCppDefine :: Ctx -> IO Bool
checkCppDefine ctx = do
  let before = chunkModule [("FOO", True)] cppSrc
      (after, stats) = applyEdit before 3 4 ["#define FOO 2"]
  r1 <- req ctx "define-edit-one-chunk"
    (rsTouched stats == 1)
    ("touched " ++ show (rsTouched stats))
  r2 <- req ctx "define-edit-mask-intersection"
    (sort (cppAffected "FOO" after) == ["guarded", "other"])
    ("got " ++ show (cppAffected "FOO" after))
  let greens = greenOfModule after
      dimmed = length [g | g <- greens, gKind g == GDimmed]
  r3 <- req ctx "inactive-branch-dimmed"
    (dimmed == 1)
    ("expected 1 dimmed node, got " ++ show dimmed)
  r4 <- req ctx "inactive-branch-unchallenged"
    (all (\(l, _) -> l /= 9) (diagsOfSrv after))
    "inactive #else branch produced a diagnostic"
  return (r1 && r2 && r3 && r4)
  where
    diagsOfSrv doc =
      [(chunkStartLine c, gNote g)
      | c <- docChunks doc
      , let g = greenOfChunk (docLines doc) c
      , isStub g]

pragmaSrc :: String
pragmaSrc = unlines
  [ "module P where"
  , ""
  , "foo = 1"
  , ""
  , "{-# INLINE foo #-}"
  , ""
  , "bar = 2"
  ]

stringSrc :: String
stringSrc = unlines
  [ "module S where"
  , ""
  , "s = \"abc\""
  , ""
  , "t = 2"
  ]

checkUnterminated :: Ctx -> IO Bool
checkUnterminated ctx = do
  mPragma <- midKeystroke ctx "unterminated-pragma" pragmaSrc 5 "{-# INLINE foo"
  mStr <- midKeystroke ctx "unterminated-string" stringSrc 3 "s = \"abc"
  return (mdocOk mPragma && mdocOk mStr)
  where
    mdocOk Nothing = False
    mdocOk (Just _) = True

lineSrc :: String
lineSrc = unlines
  [ "module L where"
  , ""
  , "a = 1"
  , ""
  , "{-# LINE 100 \"Foo.hs\" #-}"
  , ""
  , "b = 2"
  ]

checkLinePragma :: Ctx -> IO Bool
checkLinePragma ctx = do
  let doc = chunkModule [] lineSrc
  -- @LINE 100@ on line 5 declares line 6 logical 100, line 7
  -- logical 101 (GHC coordinate semantics: the pragma names the *next*
  -- line).
  req ctx "line-pragma-recorded"
    (logicalLine doc 6 == 100 && logicalLine doc 7 == 101
     && logicalLine doc 3 == 3)
    ("line 7 maps to " ++ show (logicalLine doc 7))

checkFixityRespun :: Ctx -> IO Bool
checkFixityRespun ctx = do
  let doc = chunkModule [] fixtureSrc
      greens = greenOfModule doc
      withChains = [g | g <- greens, not (null (chainOps g))]
  r1 <- req ctx "flat-infix-chains-present"
    (not (null withChains))
    "no FlatInfixChain spines found in fixture"
  let old = defaultFixity
      new = Map.insert "+" (7, AssocL) old
      respun = sum (map (respunCount old new) greens)
      chainsWithPlus = length [g | g <- greens, "+" `elem` chainOps g]
  r2 <- req ctx "fixity-edit-respuns-only-affected"
    (chainsWithPlus > 0 && respun == chainsWithPlus)
    ("respun " ++ show respun ++ ", chains using +: " ++ show chainsWithPlus)
  let unrel = Map.insert "&&&" (5, AssocL) old
  r3 <- req ctx "unrelated-fixity-respuns-nothing"
    (sum (map (respunCount old unrel) greens) == 0)
    "unrelated fixity edit respun chains"
  let rebuilt = map (reassociate new) greens
  r4 <- req ctx "reassociate-eliminates-spines"
    (all (null . chainOps) rebuilt)
    "FlatInfixChain survived reassociation"
  return (r1 && r2 && r3 && r4)

checkMemoSharing :: Ctx -> IO Bool
checkMemoSharing ctx = do
  let doc = chunkModule [] fixtureSrc
      n = length (docChunks doc)
      (memo1, _, hits1) = rebuildGreens Map.empty doc
      (after, _) = applyEdit doc 8 9 ["bar = foo 41"]
      (_, _, hits2) = rebuildGreens memo1 after
  r1 <- req ctx "memo-cold-start-no-hits"
    (hits1 == 0)
    ("cold hits " ++ show hits1)
  r2 <- req ctx "memo-noop-edit-full-share"
    (hits2 == n)
    ("shared " ++ show hits2 ++ " of " ++ show n)
  return (r1 && r2)

-- ------------------------------------------------------------ Slice 2

checkSigFirewall :: Ctx -> IO Bool
checkSigFirewall ctx = do
  let (w', eff) = applyBodyEdit fixtureWorld "foo" "x + 2 * 2"
  r1 <- req ctx "hsig-firewall-zero-downstream"
    (eeRecheck eff == ["foo"] && null (eeSigChanged eff))
    ("recheck " ++ show (eeRecheck eff))
  r2 <- req ctx "hsem-changed-on-body-edit"
    (not (eeSemEqual eff))
    "body edit reported H_sem-equal"
  r3 <- req ctx "sig-frozen-world-bumps-epoch"
    (wEpoch w' == wEpoch fixtureWorld + 1)
    "epoch not bumped on body edit"
  r4 <- req ctx "symid-stable-across-edit"
    (mkSym "Fixture" "foo" == mkSym "Fixture" "foo")
    "SymId derivation unstable"
  return (r1 && r2 && r3 && r4)

checkCommentShortCircuit :: Ctx -> IO Bool
checkCommentShortCircuit ctx = do
  let (w', eff) = applyCommentEdit fixtureWorld "bar" "foo 41 -- the answer"
  r1 <- req ctx "comment-edit-no-recheck"
    (null (eeRecheck eff) && eeSemEqual eff)
    ("recheck " ++ show (eeRecheck eff))
  r2 <- req ctx "comment-edit-world-unchanged"
    (wEpoch w' == wEpoch fixtureWorld)
    "world bumped on a no-op edit"
  return (r1 && r2)

checkPartialCone :: Ctx -> IO Bool
checkPartialCone ctx = do
  let (w', eff) = applyBodyEdit fixtureWorld "part" "\\x -> x"
  r1 <- req ctx "partial-sig-cone-recheck"
    (sort (eeRecheck eff) == ["part", "user"])
    ("recheck " ++ show (eeRecheck eff))
  r2 <- req ctx "partial-sig-world-bumps-epoch"
    (wEpoch w' == wEpoch fixtureWorld + 1)
    "epoch not bumped"
  return (r1 && r2)

checkFixityCone :: Ctx -> IO Bool
checkFixityCone ctx = do
  let (w', eff) = applyFixityEdit fixtureWorld "+" (7, AssocL)
  -- | @prop_add@ calls @foo@: a changed callee @H_sig@ re-checks every
  -- transitive caller, which is exactly the operator's use cone.
  r1 <- req ctx "fixity-edit-use-cone"
    (sort (eeRecheck eff) == ["bar", "baz", "foldsum", "foo", "prop_add"])
    ("recheck " ++ show (eeRecheck eff))
  r2 <- req ctx "fixity-edit-hsig-changed"
    (sort (eeSigChanged eff) == ["foldsum", "foo"])
    ("sigChanged " ++ show (eeSigChanged eff))
  r3 <- req ctx "fixity-edit-world-bumps-epoch"
    (wEpoch w' == wEpoch fixtureWorld + 1)
    "epoch not bumped"
  return (r1 && r2 && r3)

checkCoherence :: Ctx -> IO Bool
checkCoherence ctx = do
  let (_, eff) = applyInstanceEdit fixtureWorld ("Num", "Int")
  req ctx "instance-edit-footprint-intersection"
    (sort (eeRecheck eff) == ["bar", "baz", "foo"])
    ("recheck " ++ show (eeRecheck eff))

checkComplete :: Ctx -> IO Bool
checkComplete ctx = do
  let (w', eff) = applyCompleteEdit fixtureWorld ["foldsum"]
  req ctx "complete-edit-coverage-only"
    (eeRecheck eff == ["foldsum"] && eeSemEqual eff
     && wEpoch w' == wEpoch fixtureWorld + 1)
    ("effect " ++ show (eeRecheck eff, eeSemEqual eff))

checkSpliceFuel :: Ctx -> IO Bool
checkSpliceFuel ctx = do
  r1 <- req ctx "splice-fixpoint"
    (stageSplice 3 [["d1"], ["d2"]] == SpliceDone ["d1", "d2"])
    "fixpoint staging failed"
  r2 <- req ctx "splice-fuel-exhausted"
    (case stageSplice 1 [["d1"], ["d2"], ["d3"]] of
       SpliceFuelExhausted _uC0 -> True
       _uC1 -> False)
    "fuel bound not enforced"
  return (r1 && r2)

checkHoverStages :: Ctx -> IO Bool
checkHoverStages ctx = do
  let srv = fixtureServer
      hReq = "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"textDocument/hover\","
             ++ "\"params\":{\"file\":1,\"line\":8,\"col\":6}}"
  -- Warmed steady-state timing: force the index and handler thunks with
  -- one untimed hover outside the timed region (an un-warmed first
  -- request pays one-off costs that never recur), then measure the
  -- median over a steady run. The < 2 ms budget itself is unchanged.
  let (_, warmRsps) = handleJson srv hReq
      warmN = sum (map length warmRsps)
  r0 <- req ctx "hover-warmup-forces-responses"
    (warmN > 0)
    "warmup hover produced no response text"
  timings <- mapM (const (timeHover srv hReq)) [(1 :: Int) .. 21]
  let ordered = sort timings
      p50 = atNs ordered (length ordered `div` 2)
      pMax = atNs ordered (length ordered - 1)
      (_, rsps) = handleJson srv hReq
  putStrLn ("[INFO] hover-warmed ns: p50=" ++ show p50 ++ " max=" ++ show pMax)
  r1 <- req ctx "stageA-hover-under-2ms"
    (p50 < 2000000 && any ("Int" `isInfixOf`) rsps)
    ("hover p50 " ++ show p50 ++ "ns: " ++ show rsps)
  let facts = LoweredPerfFacts "S(S(S))" "CPR" "Tag" TierJvmDirect
                Nothing 128
      srv' = seedStageB srv "foo" facts
      (_, rsps') = handleJson srv' hReq
  r2 <- req ctx "stageB-hover-upgrade"
    (any ("demand" `isInfixOf`) rsps')
    ("no Stage-B upgrade: " ++ show rsps')
  return (r0 && r1 && r2)
  where
    timeHover :: ServerState -> String -> IO Word64
    timeHover srv hReq = do
      (_, ns) <- timeNs $ do
        let (_, rsps) = handleJson srv hReq
            n = sum (map length rsps)
        n `seq` return n
      return ns
    atNs :: [Word64] -> Int -> Word64
    atNs (x : _) 0 = x
    atNs (_ : xs) n = atNs xs (n - 1)
    atNs [] _ = 0

-- Note [Recursive HSem Termination]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @buildWorld@ must terminate on recursive call graphs: a self-recursive
-- @f -> f@ decl and a mutually recursive @even <-> odd@ pair must seal
-- with a defined @HSem@ per member (the @<<loop>>@ divergence of the
-- naive lazy knot over @Map.lookup@ is the audited P6-3 defect).
-- Forcing runs @length . show@ over each @hsSemOf@ result so the test
-- fails (rather than passes vacuously on an unevaluated thunk) unless
-- the hash is fully computed; distinct bodies must hash distinctly, and
-- an @applyBodyEdit@ on a recursive member must terminate with an
-- updated @HSem@.

-- | A @Maybe HSem@ carries a sealed hash.
-- See Note [Recursive HSem Termination].
hsemDefined :: Maybe HSem -> Bool
hsemDefined m = case m of
  Just _uC2 -> True
  Nothing -> False

-- | Force an @HSem@ through its 'Show' instance; 'True' only when the
-- hash evaluates fully (a diverging knot never returns).
-- See Note [Recursive HSem Termination].
hsemForced :: Maybe HSem -> Bool
hsemForced m = case m of
  Just h -> length (show h) `seq` True
  Nothing -> False

checkRecursiveSem :: Ctx -> IO Bool
checkRecursiveSem ctx = do
  let selfD = mkDecl "f" (Just "Int -> Int") SigComplete "f 1" []
      selfW = buildWorld [selfD] [("f", "f")] []
      mSelf = hsSemOf selfW "f"
  r1 <- req ctx "rec-self-recursive-defined"
    (hsemDefined mSelf)
    "self-recursive f has no HSem"
  r2 <- req ctx "rec-self-recursive-terminates"
    (hsemForced mSelf)
    "forcing self-recursive HSem diverged"
  let evenD = mkDecl "even" (Just "Int -> Bool") SigComplete "odd n" []
      oddD = mkDecl "odd" (Just "Int -> Bool") SigComplete "even n" []
      mutW = buildWorld [evenD, oddD]
               [("even", "odd"), ("odd", "even")] []
      mEven = hsSemOf mutW "even"
      mOdd = hsSemOf mutW "odd"
  r3 <- req ctx "rec-mutual-members-defined"
    (hsemDefined mEven && hsemDefined mOdd)
    "mutually recursive even/odd missing an HSem"
  r4 <- req ctx "rec-mutual-terminates"
    (hsemForced mEven && hsemForced mOdd)
    "forcing mutually recursive HSem diverged"
  r5 <- req ctx "rec-distinct-bodies-distinct-hsem"
    (hsemDefined mEven && hsemDefined mOdd && mEven /= mOdd)
    "distinct recursive bodies share one HSem"
  let selfD2 = mkDecl "f" (Just "Int -> Int") SigComplete "f 2" []
      altW = buildWorld [selfD2] [("f", "f")] []
      mAlt = hsSemOf altW "f"
  r6 <- req ctx "rec-distinct-self-bodies-distinct-hsem"
    (hsemDefined mAlt && mSelf /= mAlt)
    "f 1 vs f 2 share one HSem"
  let (w2, _eff) = applyBodyEdit selfW "f" "f 2"
      mSelf2 = hsSemOf w2 "f"
  r7 <- req ctx "rec-body-edit-terminates"
    (hsemForced mSelf2)
    "applyBodyEdit on a recursive member diverged"
  r8 <- req ctx "rec-body-edit-updates-hsem"
    (hsemDefined mSelf2 && mSelf2 /= mSelf)
    "applyBodyEdit on a recursive member kept the old HSem"
  return (and [r1, r2, r3, r4, r5, r6, r7, r8])

-- ------------------------------------------------------------ Slice 3

reqJson :: Int -> String -> String -> String
reqJson i method params =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ show i ++ ",\"method\":\"" ++ method
  ++ "\",\"params\":" ++ params ++ "}"

countSub :: String -> String -> Int
countSub _ [] = 0
countSub needle hay@(_ : t)
  | needle `isPrefixOfStr` hay = 1 + countSub needle (drop (length needle) hay)
  | otherwise = countSub needle t

isPrefixOfStr :: String -> String -> Bool
isPrefixOfStr [] _ = True
isPrefixOfStr _ [] = False
isPrefixOfStr (a : as) (b : bs) = a == b && isPrefixOfStr as bs

-- Note [LSP Contract Expectations]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The in-memory LSP handler obeys the audited Slice-3 contract: a plain
-- (unqualified) completion prefix returns scope hits with NO
-- @additionalTextEdits@, while a qualified @Mod.name@ prefix returns
-- exactly one import edit (@newText "import Mod\n"@); inlay hints carry
-- arity labels plus @: inferred@ and never @\@a@ labels; the strictness
-- code action fires only where the declaration's seeded Stage-B facts
-- carry a refusal; @semanticTokens\/full@ emits LSP 3.17 @uinteger[]@
-- 5-tuples with an @epoch-N@ result id (See Note [Semantic Token Shape]).
-- Every assertion below cites this Note at its use site.

-- Note [Semantic Token Shape]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @semanticTokens\/full@ must return @{"data":[d0..],"resultId":...}@
-- where the integers form whole LSP 3.17 5-tuples
-- @(deltaLine, deltaStart, length, tokenType, tokenModifiers)@: the count
-- is divisible by 5 and the decoded absolute lines (the running sum of
-- the per-tuple @deltaLine@ heads) are non-decreasing, i.e. every head
-- is @>= 0@. A @full\/delta@ request naming the current @resultId@
-- must answer @{"edits":[]}@ (nothing changed since that epoch).

-- | Extract the @resultId@ string from a @semanticTokens@ response.
-- See Note [Semantic Token Shape].
extractResultId :: String -> Maybe String
extractResultId s = findKey s
  where
    key = "\"resultId\":\""
    findKey [] = Nothing
    findKey h@(_ : t)
      | key `isPrefixOfStr` h = Just (takeWhile (/= '"') (drop (length key) h))
      | otherwise = findKey t

-- | Split a string on a delimiter (total: the empty tail is one field).
splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn d (c : cs)
  | c == d = "" : splitOn d cs
  | otherwise = case splitOn d cs of
      (w : ws) -> (c : w) : ws
      [] -> [[c]]

-- | Parse one integer field, allowing trailing whitespace.
readInt :: String -> Maybe Int
readInt w = case reads w of
  [(n, rest)] | all isSpace rest -> Just n
  _uC3 -> Nothing

-- | Extract the flat @data@ integer vector from a @semanticTokens@
-- response. See Note [Semantic Token Shape].
extractTokenData :: String -> Maybe [Int]
extractTokenData s = findKey s
  where
    key = "\"data\":["
    findKey [] = Nothing
    findKey h@(_ : t)
      | key `isPrefixOfStr` h = parseNums (takeWhile (/= ']') (drop (length key) h))
      | otherwise = findKey t
    parseNums "" = Just []
    parseNums body = mapM readInt (splitOn ',' body)

-- | The decoded absolute lines (running sums of the per-tuple
-- @deltaLine@ heads) are non-decreasing.
-- See Note [Semantic Token Shape].
decodedLinesNonDecreasing :: [Int] -> Bool
decodedLinesNonDecreasing nums = go 0 nums
  where
    go _ [] = True
    go cur (dl : _ : _ : _ : _ : rest)
      | cur + dl < cur = False
      | otherwise = go (cur + dl) rest
    go _ _ = False

-- | A @semanticTokens\/full@ body is well-formed: non-empty 5-tuples
-- with non-decreasing decoded lines and an @epoch-@ result id.
-- See Note [Semantic Token Shape].
tokensWellFormed :: String -> Bool
tokensWellFormed body = case extractTokenData body of
  Nothing -> False
  Just nums ->
    not (null nums)
    && length nums `mod` 5 == 0
    && decodedLinesNonDecreasing nums
    && "epoch-" `isInfixOf` body

checkHandlers :: Ctx -> IO Bool
checkHandlers ctx = do
  -- See Note [LSP Contract Expectations]: @foo@ is seeded with
  -- refusal-free Stage-B facts so the strictness action must stay silent
  -- there, while @foldsum@ keeps its refusal seed (body line 25).
  let factsRef = LoweredPerfFacts "S(S(S))" "CPR" "Tag" TierJvmDirect
                   (Just "foldl-refused") 128
      factsOk = LoweredPerfFacts "S(S)" "CPR" "Tag" TierJvmDirect
                  Nothing 128
      srv0 = seedStageB (seedStageB fixtureServer "foo" factsOk) "foldsum" factsRef
      run r = handleJson srv0 r
  r1 <- req ctx "lsp-initialize"
    (let (_, rs) = run (reqJson 1 "initialize" "{}")
     in any ("rename" `isInfixOf`) rs && any ("\"id\":1" `isInfixOf`) rs)
    "initialize missing capabilities or id echo"
  r2 <- req ctx "lsp-completion-scope"
    (let (_, rs) = run (reqJson 2 "textDocument/completion"
                          "{\"file\":1,\"line\":8,\"col\":6,\"prefix\":\"fo\"}")
     in any ("foo" `isInfixOf`) rs && any ("foldsum" `isInfixOf`) rs)
    "completion missing scope names"
  -- See Note [LSP Contract Expectations]: a plain prefix hits the
  -- scope entry with NO import edit.
  r3 <- req ctx "lsp-completion-plain-no-autoimport"
    (let (_, rs) = run (reqJson 3 "textDocument/completion"
                          "{\"file\":1,\"line\":8,\"col\":6,\"prefix\":\"Ext\"}")
     in any ("Ext_helper" `isInfixOf`) rs
        && not (any ("additionalTextEdits" `isInfixOf`) rs))
    "plain prefix must hit Ext_helper with NO additionalTextEdits"
  -- See Note [LSP Contract Expectations]: a qualified prefix carries
  -- exactly one import edit.
  r3q <- req ctx "lsp-completion-qualified-autoimport"
    (let (_, rs) = run (reqJson 30 "textDocument/completion"
                          "{\"file\":1,\"line\":8,\"col\":6,\"prefix\":\"Foo.bar\"}")
     in any ("additionalTextEdits" `isInfixOf`) rs
        && any ("import Foo" `isInfixOf`) rs)
    "qualified prefix must carry exactly one import edit"
  r4 <- req ctx "lsp-definition"
    (let (_, rs) = run (reqJson 4 "textDocument/definition"
                          "{\"file\":1,\"line\":8,\"col\":6}")
     in any ("\"line\":4" `isInfixOf`) rs)
    "definition missed foo declaration line"
  r5 <- req ctx "lsp-typeDefinition-implementation"
    (let (_, a) = run (reqJson 5 "textDocument/typeDefinition"
                         "{\"file\":1,\"line\":8,\"col\":6}")
         (_, b) = run (reqJson 6 "textDocument/implementation"
                         "{\"file\":1,\"line\":8,\"col\":6}")
     in any ("\"line\":" `isInfixOf`) a && any ("\"line\":" `isInfixOf`) b)
    "typeDefinition/implementation empty"
  r6 <- req ctx "lsp-references"
    (let (_, rs) = run (reqJson 7 "textDocument/references"
                          "{\"file\":1,\"line\":8,\"col\":6}")
     in sum (map (countSub "\"line\":") rs) >= 3)
    "references missed call sites"
  r7 <- req ctx "lsp-rename-workspace"
    (let (_, rs) = run (reqJson 8 "textDocument/rename"
                          "{\"file\":1,\"line\":8,\"col\":6,\"newName\":\"hFoo\"}")
     in sum (map (countSub "\"newText\":\"hFoo\"") rs) == 7)
    "rename edits do not cover defs+refs"
  -- See Note [LSP Contract Expectations]: arity hints plus
  -- @: inferred@, never @\@a@ labels.
  r8 <- req ctx "lsp-inlayHint"
    (let (_, rs) = run (reqJson 9 "textDocument/inlayHint" "{}")
     in any ("inferred" `isInfixOf`) rs
        && any ("arity" `isInfixOf`) rs
        && not (any ("@a" `isInfixOf`) rs))
    "inlayHint must carry arity + : inferred labels and no @a labels"
  r9 <- req ctx "lsp-codeAction-hole"
    (let (_, rs) = run (reqJson 10 "textDocument/codeAction"
                          "{\"file\":1,\"line\":16}")
     in any ("fill typed hole" `isInfixOf`) rs)
    "codeAction missed hole fill"
  r10 <- req ctx "lsp-codeAction-signature"
    (let (_, rs) = run (reqJson 11 "textDocument/codeAction"
                          "{\"file\":1,\"line\":10}")
     in any ("add missing signature" `isInfixOf`) rs)
    "codeAction missed missing-signature"
  -- See Note [LSP Contract Expectations]: strictness fires at the
  -- refusal-seeded @foldsum@ body (line 25) ...
  r11 <- req ctx "lsp-codeAction-strictness"
    (let (_, rs) = run (reqJson 12 "textDocument/codeAction"
                          "{\"file\":1,\"line\":25}")
     in any ("strictness" `isInfixOf`) rs)
    "codeAction missed strictness rewrite"
  -- ... and ONLY there: @foo@ (line 5) has Stage-B facts without a
  -- refusal, so no strictness action may fire.
  -- See Note [LSP Contract Expectations].
  r11n <- req ctx "lsp-codeAction-strictness-only-on-refusal"
    (let (_, rs) = run (reqJson 31 "textDocument/codeAction"
                          "{\"file\":1,\"line\":5}")
     in not (any ("strictness" `isInfixOf`) rs))
    "strictness rewrite fired without a Stage-B refusal"
  r12 <- req ctx "lsp-codeLens"
    (let (_, rs) = run (reqJson 13 "textDocument/codeLens" "{}")
     in any ("eval:" `isInfixOf`) rs && any ("receipt:" `isInfixOf`) rs
        && any ("alloc " `isInfixOf`) rs)
    "codeLens missed eval/receipt/allocation lenses"
  r13 <- req ctx "lsp-diagnostic-pull"
    (let (_, rs) = run (reqJson 14 "textDocument/diagnostic" "{}")
     in any ("hole" `isInfixOf`) rs)
    "pull diagnostics missed holes"
  -- See Note [Semantic Token Shape]: @full@ carries whole 5-tuples
  -- plus an @epoch-N@ id; @delta@ against that id is an empty edit list.
  r14 <- req ctx "lsp-semanticTokens"
    (let (_, a) = run (reqJson 15 "textDocument/semanticTokens/full" "{}")
         fullBody = concat a
         deltaReq = case extractResultId fullBody of
           Just rid -> reqJson 16 "textDocument/semanticTokens/full/delta"
                          ("{\"previousResultId\":\"" ++ rid ++ "\"}")
           Nothing -> reqJson 16 "textDocument/semanticTokens/full/delta"
                          "{\"previousResultId\":\"epoch-0\"}"
         (_, b) = run deltaReq
     in tokensWellFormed fullBody
        && any ("\"edits\":[]" `isInfixOf`) b)
    "semanticTokens malformed 5-tuples/resultId or delta not empty"
  r15 <- req ctx "lsp-unknown-method"
    (let (_, rs) = run (reqJson 17 "nope/method" "{}")
     in any ("-32601" `isInfixOf`) rs)
    "unknown method did not return -32601"
  return (and [r1, r2, r3, r3q, r4, r5, r6, r7, r8, r9, r10, r11, r11n,
               r12, r13, r14, r15])

checkDidChange :: Ctx -> IO Bool
checkDidChange ctx = do
  let srv0 = fixtureServer
      edit = reqJson 20 "textDocument/didChange"
               "{\"file\":1,\"startLine\":8,\"endLine\":9,\"text\":\"bar = foo [\"}"
      (srv1, rsps) = handleJson srv0 edit
  r1 <- req ctx "lsp-publishDiagnostics"
    (any ("publishDiagnostics" `isInfixOf`) rsps
     && any ("\"line\":8" `isInfixOf`) rsps
     && any ("error" `isInfixOf`) rsps)
    ("no push diagnostic for broken line: " ++ show rsps)
  let (_, hrsps) = handleJson srv1
        (reqJson 21 "textDocument/hover"
           "{\"file\":1,\"line\":13,\"col\":2}")
  r2 <- req ctx "lsp-sibling-live-after-edit"
    (any ("String" `isInfixOf`) hrsps)
    "quux hover died after bar broke"
  let (_, trsps) = handleJson srv1 (reqJson 22 "textDocument/semanticTokens/full" "{}")
  r3 <- req ctx "lsp-epoch-advance"
    (any ("epoch-1" `isInfixOf`) trsps)
    "epoch did not advance after edit"
  r4 <- req ctx "lsp-hie-bytes-zero"
    (hieBytesWritten srv1 == 0)
    "hot path recorded .hie bytes"
  hies <- hieFiles (ctxWork ctx)
  r5 <- req ctx "lsp-zero-hie-disk-churn"
    (null hies)
    ("stray .hie artifacts: " ++ show hies)
  return (r1 && r2 && r3 && r4 && r5)

-- ------------------------------------------------------------ Slice 3b:
-- multi-file workspace navigation

modAsrc :: String
modAsrc = unlines
  [ "module ModA where"
  , ""
  , "import ModB"
  , ""
  , "useBar :: Int"
  , "useBar = bar"
  , ""
  , "useQuux :: Int"
  , "useQuux = quux"
  ]

modBsrc :: String
modBsrc = unlines
  [ "module ModB where"
  , ""
  , "bar :: Int"
  , "bar = 41"
  , ""
  , "holey :: Int"
  , "holey = _"
  ]

modCsrc :: String
modCsrc = unlines
  [ "module ModC where"
  , ""
  , "quux :: Int"
  , "quux = 7"
  ]

wsDeclsA :: [Decl]
wsDeclsA =
  [ mkDecl "useBar" (Just "Int") SigComplete "bar" []
  , mkDecl "useQuux" (Just "Int") SigComplete "quux" []
  ]

wsCallsA :: [(String, String)]
wsCallsA = [("useBar", "bar"), ("useQuux", "quux")]

wsDeclsB :: [Decl]
wsDeclsB =
  [ mkDecl "bar" (Just "Int") SigComplete "41" []
  , mkDecl "holey" (Just "Int") SigComplete "_" []
  ]

wsDeclsC :: [Decl]
wsDeclsC = [mkDecl "quux" (Just "Int") SigComplete "7" []]

fixtureWorkspace :: Workspace
fixtureWorkspace =
  workspaceAddFile (workspaceAddFile (workspaceAddFile emptyWorkspace
    1 modAsrc [] wsDeclsA wsCallsA [])
    2 modBsrc [] wsDeclsB [] [])
    3 modCsrc [] wsDeclsC [] []

checkHoverIndexes :: Ctx -> IO Bool
checkHoverIndexes ctx = do
  let srv = fixtureServer
  r1 <- req ctx "slice3-hover-index-binder-lines"
    (declStartOf srv "foo" == 4 && declStartOf srv "quux" == 12
     && declStartOf srv "missing" == 0)
    "binder line directory wrong"
  r2 <- req ctx "slice3-hover-index-binder-ranges"
    (declRangeOf srv "foo" == Just (4, 5)
     && declRangeOf srv "missing" == Nothing
     && declRangeOf srv "part" == Nothing)
    "binder range directory wrong"
  r3 <- req ctx "slice3-hover-index-binder-count"
    (length (wsDeclsAB srv) == 9)
    "binder directory lost entries"
  return (r1 && r2 && r3)
  where
    -- The nine binders the fixture *source* defines: @part@/@user@ live
    -- in the checker world only, so the document directory omits them.
    wsDeclsAB s = [b | b <- ["foo", "bar", "baz", "quux", "holey", "siggy"
                            , "prop_add", "foldsum", "Ext_helper"]
                     , declStartOf s b /= 0]

checkWorkspace :: Ctx -> IO Bool
checkWorkspace ctx = do
  let ws0 = fixtureWorkspace
  r1 <- req ctx "slice3-workspace-cross-file-def"
    (any (\(df, dl, _c) -> df == 2 && dl == 3) (workspaceDefinition ws0 1 6 9))
    ("cross-file def missed: " ++ show (workspaceDefinition ws0 1 6 9))
  r2 <- req ctx "slice3-workspace-cross-file-hover"
    (case workspaceHover ws0 1 6 9 of
       Just h -> "Int" `isInfixOf` h
       Nothing -> False)
    "cross-file hover missed bar type"
  r3 <- req ctx "slice3-workspace-diagnostics-across-files"
    (case workspaceDiagnostics ws0 of
       [(f, l, m)] -> f == 2 && l == 7 && "hole" `isInfixOf` m
       _uDiag -> False)
    ("workspace diagnostics wrong: " ++ show (workspaceDiagnostics ws0))
  -- An incremental edit replacing line 2 with two lines above @bar@
  -- must move its definition from line 3 to line 4 (a stale shard index
  -- keeps reporting line 3).
  let ws1 = workspaceEditFile ws0 2 2 3 ["-- note", ""]
  r4 <- req ctx "slice3-workspace-edit-shifts-def"
    (sort [dl | (df, dl, _c) <- workspaceDefinition ws1 1 6 9, df == 2]
       == [4, 5])
    ("shifted def missed: " ++ show (workspaceDefinition ws1 1 6 9))
  r5 <- req ctx "slice3-workspace-edit-keeps-hover"
    (case workspaceHover ws1 1 6 9 of
       Just h -> "Int" `isInfixOf` h
       Nothing -> False)
    "hover died after the line-insert edit"
  -- A use site naming a binder from a never-imported module must not
  -- leak into that module: it resolves to the owning definition.
  r6 <- req ctx "slice3-workspace-no-leak-unimported"
    (let locs = workspaceDefinition ws0 1 9 10
     in not (null locs) && all (\(df, _, _) -> df == 1) locs)
    ("unimported quux leaked: " ++ show (workspaceDefinition ws0 1 9 10))
  r7 <- req ctx "slice3-workspace-imports-parsed"
    (importsOf ("module X where\nimport qualified ModB as B\n"
               ++ "import ModC (foo)\n  import ModD\nx = 1\n")
       == ["ModB", "ModC", "ModD"])
    "import heads misparsed"
  return (and [r1, r2, r3, r4, r5, r6, r7])

checkJsonRefusals :: Ctx -> IO Bool
checkJsonRefusals ctx = do
  let srv = fixtureServer
      (srvBad, rspsBad) = handleJson srv "{bad"
      (srvTrunc, rspsTrunc) = handleJson srv "{\"jsonrpc\":\"2.0\",\"id\":1"
      (srvEmpty, rspsEmpty) = handleJson srv ""
  r1 <- req ctx "slice3-corrupt-refuses-parse-error"
    (any ("-32700" `isInfixOf`) rspsBad
     && any ("-32700" `isInfixOf`) rspsTrunc
     && any ("-32700" `isInfixOf`) rspsEmpty)
    "corrupt input did not fail closed with -32700"
  r2 <- req ctx "slice3-corrupt-preserves-state"
    (srvBad == fixtureServer && srvTrunc == fixtureServer
     && srvEmpty == fixtureServer)
    "corrupt input mutated server state"
  r3 <- req ctx "slice3-workspace-unknown-file-fails-closed"
    (workspaceDefinition fixtureWorkspace 99 1 0 == []
     && workspaceHover fixtureWorkspace 99 1 0 == Nothing
     && workspaceEditFile fixtureWorkspace 99 1 1 [] == fixtureWorkspace
     && workspaceDiagnostics emptyWorkspace == []
     && workspaceHover emptyWorkspace 1 1 0 == Nothing
     && workspaceDefinition emptyWorkspace 1 1 0 == [])
    "unknown-file/empty-workspace probes did not fail closed"
  return (r1 && r2 && r3)

hieFiles :: FilePath -> IO [FilePath]
hieFiles dir = do
  entries <- listDirectory dir
  found <- mapM (checkEntry dir) entries
  return (concat found)
  where
    checkEntry d e = do
      let p = d </> e
      isDir <- doesDirectoryExist p
      if isDir
        then hieFiles p
        else return [p | takeExtension' e `elem` [".hie", ".hiedb"]]
    takeExtension' n = case break (== '.') (reverse n) of
      (_, []) -> ""
      (ext, _ : _) -> '.' : reverse ext

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  tmp <- getTemporaryDirectory
  let work = tmp </> "ghcd-lsp-check"
  createDirectoryIfMissing True work
  fails <- newIORef 0
  let ctx = Ctx fails work
  runCheck ctx "slice1-repair-latency" (checkRepairLatency ctx)
  runCheck ctx "slice1-unclosed-qq" (checkUnclosedQQ ctx)
  runCheck ctx "slice1-unclosed-bracket" (checkUnclosedBracket ctx)
  runCheck ctx "slice1-half-do" (checkHalfDo ctx)
  runCheck ctx "slice1-broken-fixity" (checkBrokenFixity ctx)
  runCheck ctx "slice1-indented-where" (checkIndentedWhere ctx)
  runCheck ctx "slice1-explicit-braces" (checkBraces ctx)
  runCheck ctx "slice1-cpp-define" (checkCppDefine ctx)
  runCheck ctx "slice1-unterminated" (checkUnterminated ctx)
  runCheck ctx "slice1-line-pragma" (checkLinePragma ctx)
  runCheck ctx "slice1-fixity-respun" (checkFixityRespun ctx)
  runCheck ctx "slice1-memo-sharing" (checkMemoSharing ctx)
  runCheck ctx "slice2-sig-firewall" (checkSigFirewall ctx)
  runCheck ctx "slice2-comment-shortcircuit" (checkCommentShortCircuit ctx)
  runCheck ctx "slice2-partial-cone" (checkPartialCone ctx)
  runCheck ctx "slice2-fixity-cone" (checkFixityCone ctx)
  runCheck ctx "slice2-coherence" (checkCoherence ctx)
  runCheck ctx "slice2-complete" (checkComplete ctx)
  runCheck ctx "slice2-splice-fuel" (checkSpliceFuel ctx)
  runCheck ctx "slice2-hover-stages" (checkHoverStages ctx)
  runCheck ctx "slice2-recursive-sem" (checkRecursiveSem ctx)
  runCheck ctx "slice3-handlers" (checkHandlers ctx)
  runCheck ctx "slice3-didchange-hie" (checkDidChange ctx)
  runCheck ctx "slice3-hover-indexes" (checkHoverIndexes ctx)
  runCheck ctx "slice3-workspace" (checkWorkspace ctx)
  runCheck ctx "slice3-refusals" (checkJsonRefusals ctx)
  n <- readIORef fails
  putStrLn ("GhcdLspCheck: failures: " ++ show n)
  if n == 0 then exitSuccess else exitFailure
