-- SPDX-License-Identifier: Apache-2.0
-- | Verification suite for reproducible @-jN@ builds over the
-- declaration-SCC frontend.
--
-- Coverage: the @--jobs@ worker count is honored end to end
-- ('DeclSccToMstg.compileDeclUnit' runs the deterministic parallel
-- wave schedule for @N > 1@ instead of silently dropping the flag);
-- @-j1@ versus @-jN@ seal bit-for-bit identical schemes, @H_sem@\/
-- @H_mstg@ digests, lowered modules, and canonical @.pkg-cas@
-- manifests on diamond, wide-wave, and deep-chain corpora; the
-- completion-order merge oracle proves the hazard is real (reversed
-- arrival order drifts) while the canonical merge stays fixed across
-- repeated threaded runs; semantic perturbations move exactly the
-- right digests or fail closed loudly.
--
-- See Note [Reproducible -jN Waves] in 'DeclSccReproWaves'.
-- See Note [Nested Constructor Pattern Desugaring] in 'DeclSccToMstg'.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.List (isInfixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.ByteString.Char8 as BSC
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import SurfaceSyntax
import ParallelUnitParser (parseModuleText)
import UnitSymbolResolver
import DeclSccGraph
import HindleyMilnerTc
import DeclSccReproWaves
import DeclSccToMstg
import DeclSccPkgCasHandoff
import DeclSccGranularCutoff
import qualified MstgCasHasher as Cas
import qualified MstgEval as Ev

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

mustCompileJn :: Counter -> String -> Int -> [(String, String)] -> IO (Maybe DeclUnit)
mustCompileJn ref name jobs files = do
  r <- compileDeclUnit jobs files
  case r of
    Left err -> do
      check ref name False
      hPutStrLn stderr ("  " ++ err)
      return Nothing
    Right du -> do
      check ref name True
      return (Just du)

mustFailJn :: Counter -> String -> IO (Either String a) -> (String -> Bool) -> IO ()
mustFailJn ref name action p = do
  r <- action
  case r of
    Left err ->
      if p err
        then check ref name True
        else do
          check ref name False
          hPutStrLn stderr ("  wrong error: " ++ err)
    Right _ -> check ref name False

-- ------------------------------------------------------------ digests

hashHex :: String -> String
hashHex s = Cas.hashToHex (Cas.hashRaw (BSC.pack s))

-- | Canonical per-SCC work digest: sorted key plus both content
-- hashes. 'lowerUnit' sorts work by SCC key, so this rendering is
-- schedule-blind by construction.
workDigest :: DeclUnit -> String
workDigest du = hashHex (unlines triples)
  where
    triples =
      [swKey w ++ " " ++ swHsem w ++ " " ++ swHmstg w | w <- duSccWork du]

-- | Canonical scheme digest: occurrence-sorted rendering of the
-- sealed schemes.
schemeDigest :: DeclUnit -> String
schemeDigest du = hashHex (unlines entries)
  where
    entries =
      [show q ++ "=" ++ show scheme | (q, scheme) <- Map.toList (duSchemes du)]

-- | Canonical @.pkg-cas@ manifest digest of one compiled unit: every
-- lowered SCC binds its @H_sem@\/@H_mstg@ pair under a fixed module
-- seal, and the manifest renders sorted @label=key@ lines.
manifestOf :: DeclUnit -> Either String String
manifestOf du = do
  descs <- mapM descOne (duSccWork du)
  manifest <- buildManifest (Map.fromList descs)
  manifestDigestOf manifest
  where
    descOne w =
      Right (swKey w, bootSccDesc (swKey w) (swHsem w) (swHmstg w) (sealModuleBoot sealMod))
    sealMod = "repro-jn"

-- ------------------------------------------------------------ fixtures

fixtureDiamondA :: String
fixtureDiamondA = unlines
  [ "module A (a) where"
  , "import B (b)"
  , "a :: Int -> Bool"
  , "a n = b (n - 1)"
  ]

fixtureDiamondB :: String
fixtureDiamondB = unlines
  [ "module B (b) where"
  , "import A (a)"
  , "b :: Int -> Bool"
  , "b n = a (n - 1)"
  ]

fixtureDiamondSingle :: String
fixtureDiamondSingle = unlines
  [ "module AB (a, b) where"
  , "a :: Int -> Bool"
  , "a n = b (n - 1)"
  , "b :: Int -> Bool"
  , "b n = a (n - 1)"
  ]

wideFixture :: Int -> String
wideFixture n = unlines $
  ("module Wide (" ++ commas ["f" ++ show i | i <- [1 .. n]] ++ ") where")
  : ["f" ++ show i ++ " :: Int\nf" ++ show i ++ " = " ++ show i | i <- [1 .. n]]
  where
    commas [] = ""
    commas [x] = x
    commas (x : xs) = x ++ ", " ++ commas xs

chainFixture :: Int -> String
chainFixture n = unlines $
  ("module Chain (" ++ commas ["c" ++ show i | i <- [0 .. n]] ++ ") where")
  : ("c0 = 0")
  : ["c" ++ show i ++ " = c" ++ show (i - 1) ++ " + 1" | i <- [1 .. n]]
  where
    commas [] = ""
    commas [x] = x
    commas (x : xs) = x ++ ", " ++ commas xs

-- ------------------------------------------------------------ regression

-- | The committed failing-first oracle: merging per-SCC frames in
-- worker-completion (arrival) order is schedule-sensitive, while the
-- canonical task-order merge is fixed. The pre-fix @-jN@ path had no
-- parallel schedule at all, so this hazard was unguarded; the fix
-- seals the canonical merge on the real pipeline.
testRegressionOrderOracle :: Counter -> IO ()
testRegressionOrderOracle ref = do
  mods <- case parseModuleText "Wide.hs" (wideFixture 24) of
    Left e -> do
      check ref "regression: wide fixture parses" False
      hPutStrLn stderr ("  " ++ show e)
      return Nothing
    Right m -> do
      check ref "regression: wide fixture parses" True
      return (Just m)
  case mods of
    Nothing -> return ()
    Just m -> case resolveUnit [m] of
      Left _ -> check ref "regression: wide fixture resolves" False
      Right ru -> do
        check ref "regression: wide fixture resolves" True
        case buildTcEnv ru of
          Left _ -> check ref "regression: wide tc env builds" False
          Right env -> do
            check ref "regression: wide tc env builds" True
            let waves = sccLayers (valueGraphCut ru)
            case checkCutWavesSeq env ru waves of
              Left _ -> check ref "regression: wide sequential check succeeds" False
              Right solved -> do
                check ref "regression: wide sequential check succeeds" True
                let frame q = show q ++ "=" ++ show (Map.lookup q solved) ++ "\n"
                    ordered = sort (Map.keys solved)
                    canon = hashHex (concatMap frame ordered)
                    reversed = hashHex (concatMap frame (reverse ordered))
                check ref "regression: reversed merge order drifts the digest"
                  (reversed /= canon)
                -- The live arrival-order merge must carry exactly the
                -- canonical content (never a dropped or doubled SCC),
                -- even though its order is scheduler-chosen.
                arrived <- arrivalFrames env ru solved ordered
                checkEq ref "regression: arrival merge carries canonical content"
                  (sort arrived) (map frame ordered)
                check ref "regression: canonical digest ignores schedule permutation"
                  (hashHex (concat (sort arrived)) == canon)

-- | One threaded arrival-order merge: every singleton SCC checks on
-- its own thread with a scheduling jitter, and a single shared slot
-- collects frames in worker-completion order.
arrivalFrames :: TcEnv -> ResolvedUnit -> Map QName Scheme -> [QName] -> IO [String]
arrivalFrames env ru solved ordered = do
  mv <- newEmptyMVar
  let spawn (idx, q) = forkIO $ do
        threadDelay (idx `mod` 7)
        case tcValueScc env (membersOne q) solved of
          Left _ -> putMVar mv ("ERR" ++ show q ++ "\n")
          Right m -> putMVar mv (show q ++ "=" ++ show (Map.lookup q m) ++ "\n")
      membersOne q = case Map.lookup q (ruValues ru) of
        Nothing -> []
        Just rv -> [(q, rvSig rv, rvBody rv)]
  mapM_ spawn (zip [0 :: Int ..] ordered)
  mapM (const (takeMVar mv)) ordered

-- | @-jN@ engages real parallel lanes (the dropped-flag regression),
-- and @-j1@ versus @-jN@ seal identical schemes on every corpus.
testRegressionJobsHonored :: Counter -> IO ()
testRegressionJobsHonored ref = do
  mods <- case parseModuleText "Wide.hs" (wideFixture 48) of
    Left _ -> do
      check ref "regression: jobs fixture parses" False
      return Nothing
    Right m -> do
      check ref "regression: jobs fixture parses" True
      return (Just m)
  case mods of
    Nothing -> return ()
    Just m -> case resolveUnit [m] of
      Left _ -> check ref "regression: jobs fixture resolves" False
      Right ru -> do
        check ref "regression: jobs fixture resolves" True
        case buildTcEnv ru of
          Left _ -> check ref "regression: jobs tc env builds" False
          Right env -> do
            check ref "regression: jobs tc env builds" True
            let waves = sccLayers (valueGraphCut ru)
            ePar <- checkCutWavesPar 8 env ru waves
            case (checkCutWavesSeq env ru waves, ePar) of
              (Right seqSolved, Right ev) -> do
                check ref "regression: -j8 parallel wave check succeeds" True
                checkEq ref "regression: -j1 vs -j8 seal identical schemes"
                  seqSolved (weSchemes ev)
                check ref "regression: -j8 engages parallel lanes"
                  (weWorkersUsed ev > 1)
                eOne <- checkCutWavesPar 1 env ru waves
                case eOne of
                  Right ev1 -> do
                    checkEq ref "regression: -j1 uses exactly one lane"
                      1 (weWorkersUsed ev1)
                    checkEq ref "regression: -j1 parallel equals sequential"
                      seqSolved (weSchemes ev1)
                  Left _ -> check ref "regression: -j1 parallel check succeeds" False
              (Right _seqSolved, Left _) ->
                check ref "regression: -j8 parallel wave check succeeds" False
              (Left _, _) ->
                check ref "regression: wide sequential reference succeeds" False

-- | Shuffled input-file order keeps every canonical digest.
testRegressionShuffledInputs :: Counter -> IO ()
testRegressionShuffledInputs ref = do
  let parsedA = parseModuleText "A.hs" fixtureDiamondA
      parsedB = parseModuleText "B.hs" fixtureDiamondB
  case (parsedA, parsedB) of
    (Right _a, Right _b) -> do
      check ref "regression: diamond fixtures parse" True
      rAB <- compileDeclUnit 8 [("A.hs", fixtureDiamondA), ("B.hs", fixtureDiamondB)]
      rBA <- compileDeclUnit 8 [("B.hs", fixtureDiamondB), ("A.hs", fixtureDiamondA)]
      case (rAB, rBA) of
        (Right duAB, Right duBA) -> do
          check ref "regression: shuffled inputs compile" True
          checkEq ref "regression: shuffled inputs keep work digest"
            (workDigest duAB) (workDigest duBA)
          checkEq ref "regression: shuffled inputs keep manifest digest"
            (manifestOf duAB) (manifestOf duBA)
        _ -> check ref "regression: shuffled inputs compile" False
    _ -> check ref "regression: diamond fixtures parse" False

-- ------------------------------------------------------------ positive

testPositiveDiamond :: Counter -> IO ()
testPositiveDiamond ref = do
  r1 <- compileDeclUnit 1 [("A.hs", fixtureDiamondA), ("B.hs", fixtureDiamondB)]
  r2 <- compileDeclUnit 2 [("A.hs", fixtureDiamondA), ("B.hs", fixtureDiamondB)]
  r4 <- compileDeclUnit 4 [("A.hs", fixtureDiamondA), ("B.hs", fixtureDiamondB)]
  r8 <- compileDeclUnit 8 [("A.hs", fixtureDiamondA), ("B.hs", fixtureDiamondB)]
  case (r1, r2, r4, r8) of
    (Right u1, Right u2, Right u4, Right u8) -> do
      check ref "positive: diamond compiles on -j1/-j2/-j4/-j8" True
      checkEq ref "positive: diamond is one cross-file SCC" 1 (duValueSccCount u8)
      checkEq ref "positive: -j1 vs -j2 work digest" (workDigest u1) (workDigest u2)
      checkEq ref "positive: -j1 vs -j4 work digest" (workDigest u1) (workDigest u4)
      checkEq ref "positive: -j1 vs -j8 work digest" (workDigest u1) (workDigest u8)
      checkEq ref "positive: -j1 vs -j8 scheme digest" (schemeDigest u1) (schemeDigest u8)
      checkEq ref "positive: -j1 vs -j8 manifest digest"
        (manifestOf u1) (manifestOf u8)
      check ref "positive: diamond H_sem digests are 64 hex digits"
        (all (== 64) (map length [swHsem w | w <- duSccWork u8]))
      -- File-split invariance at the full-pipeline level.
      rSingle <- compileDeclUnit 8 [("AB.hs", fixtureDiamondSingle)]
      case rSingle of
        Right uSingle -> do
          check ref "positive: single-file diamond compiles" True
          let occHsem du = Map.fromList
                [(swKey w, swHsem w) | w <- duSccWork du]
          checkEq ref "positive: file-split keeps H_sem"
            (Map.elems (occHsem u8)) (Map.elems (occHsem uSingle))
        Left _ -> check ref "positive: single-file diamond compiles" False
    _ -> check ref "positive: diamond compiles on -j1/-j2/-j4/-j8" False

testPositiveWide :: Counter -> IO ()
testPositiveWide ref = do
  m1 <- mustCompileJn ref "positive: wide compiles on -j1" 1 [("Wide.hs", wideFixture 48)]
  m8 <- mustCompileJn ref "positive: wide compiles on -j8" 8 [("Wide.hs", wideFixture 48)]
  case (m1, m8) of
    (Just u1, Just u8) -> do
      checkEq ref "positive: wide shards into 48 SCCs" 48 (duValueSccCount u8)
      checkEq ref "positive: wide cut depth is 1" 1 (duCutDepth u8)
      checkEq ref "positive: wide -j1 vs -j8 work digest" (workDigest u1) (workDigest u8)
      checkEq ref "positive: wide -j1 vs -j8 scheme digest" (schemeDigest u1) (schemeDigest u8)
      checkEq ref "positive: wide -j1 vs -j8 manifest digest"
        (manifestOf u1) (manifestOf u8)
      checkEq ref "positive: wide schemes solved" 48 (Map.size (duSchemes u8))
      check ref "positive: wide H_mstg digests are pairwise distinct"
        (let hs = [swHmstg w | w <- duSccWork u8]
         in length hs == length (sortUniq hs))
      -- Repeated -j8 runs agree: thread scheduling is unobservable.
      mAgain <- mustCompileJn ref "positive: wide recompiles on -j8" 8 [("Wide.hs", wideFixture 48)]
      case mAgain of
        Just uAgain ->
          checkEq ref "positive: repeated -j8 seals identical work"
            (workDigest u8) (workDigest uAgain)
        Nothing -> return ()
    _ -> return ()
  where
    sortUniq xs = go (sort xs)
    go [] = []
    go [x] = [x]
    go (x : y : rest)
      | x == y = go (y : rest)
      | otherwise = x : go (y : rest)

testPositiveChain :: Counter -> IO ()
testPositiveChain ref = do
  m1 <- mustCompileJn ref "positive: chain compiles on -j1" 1 [("Chain.hs", chainFixture 11)]
  m8 <- mustCompileJn ref "positive: chain compiles on -j8" 8 [("Chain.hs", chainFixture 11)]
  case (m1, m8) of
    (Just u1, Just u8) -> do
      checkEq ref "positive: chain has 12 value SCCs" 12 (duValueSccCount u8)
      checkEq ref "positive: chain cut depth is 12" 12 (duCutDepth u8)
      checkEq ref "positive: chain -j1 vs -j8 work digest" (workDigest u1) (workDigest u8)
      checkEq ref "positive: chain -j1 vs -j8 scheme digest" (schemeDigest u1) (schemeDigest u8)
      checkEq ref "positive: chain -j1 vs -j8 manifest digest"
        (manifestOf u1) (manifestOf u8)
      checkEq ref "positive: chain schemes solved" 12 (Map.size (duSchemes u8))
    _ -> return ()

testPositiveBoundary :: Counter -> IO ()
testPositiveBoundary ref = do
  case resolveUnit [] of
    Left _ -> check ref "positive: empty unit resolves" False
    Right ru -> case buildTcEnv ru of
      Left _ -> check ref "positive: empty tc env builds" False
      Right env -> do
        check ref "positive: empty tc env builds" True
        let waves = sccLayers (valueGraphCut ru)
        checkEq ref "positive: empty unit has no waves" [] waves
        case checkCutWavesSeq env ru waves of
          Right solved ->
            checkEq ref "positive: empty sequential solves nothing" Map.empty solved
          Left _ -> check ref "positive: empty sequential solves nothing" False
        ePar <- checkCutWavesPar 8 env ru waves
        case ePar of
          Right ev -> do
            checkEq ref "positive: empty parallel solves nothing"
              Map.empty (weSchemes ev)
            checkEq ref "positive: empty parallel uses no lanes" 0 (weWorkersUsed ev)
          Left _ -> check ref "positive: empty parallel solves nothing" False

-- ------------------------------------------------------------ negative

testNegativePerturb :: Counter -> IO ()
testNegativePerturb ref = do
  let baseSrc = wideFixture 24
      bodySrc = unlines $
        ("module Wide (" ++ commas ["f" ++ show i | i <- [1 .. 24 :: Int]] ++ ") where")
        : ["f" ++ show i ++ " :: Int\nf" ++ show i ++ " = " ++ edited i | i <- [1 .. 24 :: Int]]
      edited :: Int -> String
      edited i
        | i == 7 = "8"
        | otherwise = show i
      commas [] = ""
      commas [x] = x
      commas (x : xs) = x ++ ", " ++ commas xs
  mBase <- mustCompileJn ref "negative: base wide compiles" 8 [("Wide.hs", baseSrc)]
  mBody <- mustCompileJn ref "negative: body-perturbed wide compiles" 8 [("Wide.hs", bodySrc)]
  case (mBase, mBody) of
    (Just uBase, Just uBody) -> do
      let baseTriples = [(swKey w, swHsem w, swHmstg w) | w <- duSccWork uBase]
          bodyTriples = [(swKey w, swHsem w, swHmstg w) | w <- duSccWork uBody]
          moved =
            [k | ((k, h1, m1), (_, h2, m2)) <- zip baseTriples bodyTriples
               , h1 /= h2 || m1 /= m2]
      checkEq ref "negative: body edit moves exactly one SCC" 1 (length moved)
      check ref "negative: body edit moves the manifest digest"
        (manifestOf uBase /= manifestOf uBody)
      checkEq ref "negative: body edit keeps the SCC count"
        (duValueSccCount uBase) (duValueSccCount uBody)
      -- The split ABI classifies the untouched-interface edit exactly.
      case (resolveUnit [mustParseMod baseSrc], resolveUnit [mustParseMod bodySrc]) of
        (Right ruBase, Right ruBody) -> do
          let oldAbi = unitDeclAbi ruBase
              newAbi = unitDeclAbi ruBody
              cls = classifyDeclEdit (Map.lookup ("Wide", "f7") oldAbi)
                                     (Map.lookup ("Wide", "f7") newAbi)
          checkEq ref "negative: body edit classifies EditBodyOnly" EditBodyOnly cls
        _ -> check ref "negative: perturbation resolves for classification" False
    _ -> return ()

mustParseMod :: String -> Module
mustParseMod src = case parseModuleText "Wide.hs" src of
  Right m -> m
  Left _ -> error "negative: fixture parse failure"

testNegativeSigPerturb :: Counter -> IO ()
testNegativeSigPerturb ref = do
  let baseSrc = wideFixture 12
      sigSrc = unlines $
        ("module Wide (" ++ commas ["f" ++ show i | i <- [1 .. 12 :: Int]] ++ ") where")
        : [decl i | i <- [1 .. 12 :: Int]]
      decl :: Int -> String
      decl i
        | i == 3 = "f3 :: Bool\nf3 = True"
        | otherwise = "f" ++ show i ++ " :: Int\nf" ++ show i ++ " = " ++ show i
      commas [] = ""
      commas [x] = x
      commas (x : xs) = x ++ ", " ++ commas xs
  mBase <- mustCompileJn ref "negative: sig base compiles" 8 [("Wide.hs", baseSrc)]
  mSig <- mustCompileJn ref "negative: sig-perturbed wide compiles" 8 [("Wide.hs", sigSrc)]
  case (mBase, mSig) of
    (Just uBase, Just uSig) -> do
      let hsemOf du = Map.fromList [(swKey w, swHsem w) | w <- duSccWork du]
          baseMap = hsemOf uBase
          sigMap = hsemOf uSig
          moved = [k | k <- Map.keys baseMap, Map.lookup k baseMap /= Map.lookup k sigMap]
      checkEq ref "negative: signature edit moves exactly one H_sem" 1 (length moved)
      check ref "negative: signature edit moves the manifest digest"
        (manifestOf uBase /= manifestOf uSig)
      case (resolveUnit [mustParseMod baseSrc], resolveUnit [mustParseMod sigSrc]) of
        (Right ruBase, Right ruSig) -> do
          let cls = classifyDeclEdit
                (Map.lookup ("Wide", "f3") (unitDeclAbi ruBase))
                (Map.lookup ("Wide", "f3") (unitDeclAbi ruSig))
          checkEq ref "negative: signature edit classifies EditInterface" EditInterface cls
        _ -> check ref "negative: sig perturbation resolves for classification" False
    _ -> return ()

testNegativeRefusals :: Counter -> IO ()
testNegativeRefusals ref = do
  mustFailJn ref "negative: ill-typed body refused"
    (compileDeclUnit 8 [("Bad.hs", "module Bad (f) where\nf :: Int\nf = True\n")])
    ("typecheck" `isInfixOf`)
  mustFailJn ref "negative: unknown identifier refused"
    (compileDeclUnit 8 [("Ghost.hs", "module Ghost (f) where\nf :: Int\nf = ghost\n")])
    ("resolve" `isInfixOf`)
  mustFailJn ref "negative: duplicate occurrence refused"
    (compileDeclUnit 8
      [ ("A.hs", "module A (f) where\nf :: Int\nf = 1\n")
      , ("B.hs", "module B (f) where\nf :: Int\nf = 2\n")
      ])
    ("duplicate" `isInfixOf`)
  mustFailJn ref "negative: empty source refused"
    (compileDeclUnit 8 [("Empty.hs", "")])
    ("parse" `isInfixOf`)
  mGood <- mustCompileJn ref "negative: tamper base compiles" 8 [("Wide.hs", wideFixture 8)]
  case mGood of
    Just uGood -> case manifestOf uGood of
      Right _digest -> do
        check ref "negative: intact manifest seals" True
        case manifestEntries uGood of
          [] -> check ref "negative: tampered manifest key refused" False
          ((k, v) : rest) ->
            case manifestDigestOf ((k, flipHex v) : rest) of
              Left _ -> check ref "negative: tampered manifest key refused" True
              Right _ -> check ref "negative: tampered manifest key refused" False
      Left _ -> check ref "negative: intact manifest seals" False
    Nothing -> return ()
  where
    -- Flip the first hex digit into non-hex territory so the seal
    -- must fail closed on integrity, not merely drift.
    flipHex s = case s of
      [] -> s
      (_c : rest) -> 'z' : rest

manifestEntries :: DeclUnit -> [(String, String)]
manifestEntries du = case buildManifest descs of
  Right manifest -> manifest
  Left _ -> []
  where
    descs = Map.fromList
      [(swKey w, bootSccDesc (swKey w) (swHsem w) (swHmstg w) (sealModuleBoot "repro-jn"))
      | w <- duSccWork du]

-- ------------------------------------------------------------ nested patterns
-- See Note [Nested Constructor Pattern Desugaring] in 'DeclSccToMstg'.

-- | Evaluate the unit's @main@ to an integer, or the loud refusal.
evalMainInt :: DeclUnit -> Either String Integer
evalMainInt du = case Ev.evalModule (duModule du) (globalIdentFor "main") [] of
  Left err -> Left (show err)
  Right (Ev.VInt n) -> Right n
  Right other -> Left ("non-integer " ++ show other)

-- | Compile one module and require its @main@ integer.
mustEval :: Counter -> String -> String -> Integer -> IO ()
mustEval ref name src want = do
  r <- compileDeclUnit 1 [("M.hs", src)]
  case r of
    Left err -> do
      check ref name False
      hPutStrLn stderr ("  " ++ err)
    Right du -> case evalMainInt du of
      Left err -> do
        check ref name False
        hPutStrLn stderr ("  " ++ err)
      Right n -> checkEq ref name want n

-- | The flat lowerer used to bind a dummy for a literal field and
-- never test it, so @pick (Wrap 1) = 10@ also returned 10 for
-- @Wrap 4@. The desugarer must take the later clause.
testRegressionLiteralField :: Counter -> IO ()
testRegressionLiteralField ref =
  mustEval ref "regression: literal field falls through to the later clause" src 4
  where
    src = unlines
      [ "module M where"
      , "data Wrap = Wrap Int"
      , "pick :: Wrap -> Int"
      , "pick (Wrap 1) = 10"
      , "pick (Wrap n) = n"
      , "main :: Int"
      , "main = pick (Wrap 4)"
      ]

-- | A nested constructor used to be refused, and a desugaring that
-- swallowed the inner miss would not reach the later @NilF@ clause.
testRegressionNestedFallthrough :: Counter -> IO ()
testRegressionNestedFallthrough ref =
  mustEval ref "regression: nested constructor miss takes the later clause" src 1
  where
    src = unlines
      [ "module M where"
      , "data Rose = Node Int Forest"
      , "data Forest = NilF | ConsF Rose Forest"
      , "roseN :: Rose -> Int"
      , "roseN (Node n _) = n"
      , "val :: Rose -> Int"
      , "val (Node n (ConsF r NilF)) = n + roseN r"
      , "val (Node n NilF) = n"
      , "val (Node n _) = n"
      , "main :: Int"
      , "main = val (Node 1 NilF)"
      ]

testPositiveNestedMatch :: Counter -> IO ()
testPositiveNestedMatch ref = do
  mustEval ref "positive: nested constructor match sums the inner node" hit 7
  mustEval ref "positive: explicit case nested match sums both nodes" peekSrc 17
  mustEval ref "positive: boolean field selects its own clause" flagSrc 3
  mustEval ref "positive: deep nested spine sums every node" deepSrc 7
  mustEval ref "positive: wildcard under a nested constructor keeps the outer field" wildSrc 5
  mustEval ref "positive: flat constructor pattern still evaluates" flatSrc 6
  where
    rose =
      [ "module M where"
      , "data Rose = Node Int Forest"
      , "data Forest = NilF | ConsF Rose Forest"
      ]
    hit = unlines $ rose ++
      [ "roseN :: Rose -> Int"
      , "roseN (Node n _) = n"
      , "val :: Rose -> Int"
      , "val (Node n (ConsF r NilF)) = n + roseN r"
      , "val (Node n NilF) = n"
      , "val (Node n _) = n"
      , "main :: Int"
      , "main = val (Node 3 (ConsF (Node 4 NilF) NilF))"
      ]
    peekSrc = unlines $ rose ++
      [ "peek :: Rose -> Int"
      , "peek t = case t of Node n (ConsF (Node m NilF) NilF) -> n + m; Node n _ -> n"
      , "main :: Int"
      , "main = peek (Node 8 (ConsF (Node 9 NilF) NilF))"
      ]
    flagSrc = unlines
      [ "module M where"
      , "data Flag = Flag Bool"
      , "bit :: Flag -> Int"
      , "bit (Flag True) = 1"
      , "bit (Flag False) = 2"
      , "main :: Int"
      , "main = bit (Flag True) + bit (Flag False)"
      ]
    deepSrc = unlines $ rose ++
      [ "sumF :: Forest -> Int"
      , "sumF NilF = 0"
      , "sumF (ConsF (Node n NilF) rest) = n + sumF rest"
      , "main :: Int"
      , "main = sumF (ConsF (Node 3 NilF) (ConsF (Node 4 NilF) NilF))"
      ]
    wildSrc = unlines $ rose ++
      [ "val :: Rose -> Int"
      , "val (Node n (ConsF _ NilF)) = n"
      , "val (Node n _) = 0"
      , "main :: Int"
      , "main = val (Node 5 (ConsF (Node 1 NilF) NilF))"
      ]
    flatSrc = unlines $ rose ++
      [ "size :: Rose -> Int"
      , "size (Node n _) = n"
      , "main :: Int"
      , "main = size (Node 6 NilF)"
      ]

-- | The same nested program seals the same digests on the sequential
-- reference and on a parallel wave schedule, twice.
testPositiveNestedDeterminism :: Counter -> IO ()
testPositiveNestedDeterminism ref = do
  u1 <- mustCompileJn ref "positive: nested program compiles at -j1" 1 files
  u4 <- mustCompileJn ref "positive: nested program compiles at -j4" 4 files
  u1b <- mustCompileJn ref "positive: nested program recompiles at -j1" 1 files
  case (u1, u4, u1b) of
    (Just a, Just b, Just c) -> do
      checkEq ref "positive: nested -j1 and -j4 seal the same work digest"
        (workDigest a) (workDigest b)
      checkEq ref "positive: nested repeat seals the same work digest"
        (workDigest a) (workDigest c)
      checkEq ref "positive: nested -j1 and -j4 evaluate equal"
        (evalMainInt a) (evalMainInt b)
    _missed -> do
      check ref "positive: nested -j1 and -j4 seal the same work digest" False
      check ref "positive: nested repeat seals the same work digest" False
      check ref "positive: nested -j1 and -j4 evaluate equal" False
  where
    files =
      [ ( "M.hs"
        , unlines
            [ "module M where"
            , "data Rose = Node Int Forest"
            , "data Forest = NilF | ConsF Rose Forest"
            , "val :: Rose -> Int"
            , "val (Node n (ConsF r NilF)) = n + roseN r"
            , "val (Node n _) = n"
            , "roseN :: Rose -> Int"
            , "roseN (Node n _) = n"
            , "main :: Int"
            , "main = val (Node 3 (ConsF (Node 4 NilF) NilF))"
            ]
        )
      ]

testNegativeNestedRefusals :: Counter -> IO ()
testNegativeNestedRefusals ref = do
  mustFailJn ref "negative: unknown nested constructor refused"
    (compileDeclUnit 1 [("M.hs", unknown)])
    ("unknown constructor" `isInfixOf`)
  mustFailJn ref "negative: nested constructor arity mismatch refused"
    (compileDeclUnit 1 [("M.hs", arity)])
    ("pattern" `isInfixOf`)
  mustFailJn ref "negative: nested lambda refused"
    (compileDeclUnit 1 [("M.hs", lam)])
    ("lambda" `isInfixOf`)
  mustFailJn ref "negative: ill-typed nested scrutinee refused"
    (compileDeclUnit 1 [("M.hs", ill)])
    ("typecheck" `isInfixOf`)
  mustFailJn ref "negative: qualified nested constructor refused"
    (compileDeclUnit 1 [("M.hs", qual)])
    ("pattern" `isInfixOf`)
  r <- compileDeclUnit 1 [("M.hs", inexhaustive)]
  case r of
    Left err -> do
      check ref "negative: inexhaustive nested match is refused at runtime" False
      hPutStrLn stderr ("  " ++ err)
    Right du -> case evalMainInt du of
      Left err -> check ref "negative: inexhaustive nested match is refused at runtime"
        ("no matching" `isInfixOf` err)
      Right n -> do
        check ref "negative: inexhaustive nested match is refused at runtime" False
        hPutStrLn stderr ("  invented value " ++ show n)
  where
    unknown = unlines
      [ "module M where"
      , "data Rose = Node Int Forest"
      , "data Forest = NilF | ConsF Rose Forest"
      , "val :: Rose -> Int"
      , "val (Node n (NoSuch r)) = n"
      , "main :: Int"
      , "main = 0"
      ]
    arity = unlines
      [ "module M where"
      , "data Rose = Node Int Forest"
      , "data Forest = NilF | ConsF Rose Forest"
      , "val :: Rose -> Int"
      , "val (Node n) = n"
      , "main :: Int"
      , "main = 0"
      ]
    lam = unlines
      [ "module M where"
      , "f x = \\y -> x + y"
      , "main :: Int"
      , "main = 0"
      ]
    ill = unlines
      [ "module M where"
      , "data Wrap = Wrap Int"
      , "pick :: Wrap -> Int"
      , "pick (Wrap 1) = True"
      , "pick (Wrap n) = n"
      , "main :: Int"
      , "main = 0"
      ]
    qual = unlines
      [ "module M where"
      , "data Forest = NilF | ConsF Int Forest"
      , "val :: Forest -> Int"
      , "val (ConsF n M.NilF) = n"
      , "val NilF = 0"
      , "main :: Int"
      , "main = 0"
      ]
    inexhaustive = unlines
      [ "module M where"
      , "data Rose = Node Int Forest"
      , "data Forest = NilF | ConsF Rose Forest"
      , "roseN :: Rose -> Int"
      , "roseN (Node n _) = n"
      , "only :: Rose -> Int"
      , "only (Node n (ConsF r NilF)) = n + roseN r"
      , "main :: Int"
      , "main = only (Node 1 NilF)"
      ]

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  testRegressionOrderOracle ref
  testRegressionJobsHonored ref
  testRegressionShuffledInputs ref
  testRegressionLiteralField ref
  testRegressionNestedFallthrough ref
  testPositiveDiamond ref
  testPositiveWide ref
  testPositiveChain ref
  testPositiveBoundary ref
  testPositiveNestedMatch ref
  testPositiveNestedDeterminism ref
  testNegativePerturb ref
  testNegativeSigPerturb ref
  testNegativeRefusals ref
  testNegativeNestedRefusals ref
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  putStrLn ("DeclSccReproJnCheck: " ++ show p ++ " checks green, "
    ++ show f ++ " failed")
  if f == 0 then exitSuccess else exitFailure
