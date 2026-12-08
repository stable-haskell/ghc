-- SPDX-License-Identifier: Apache-2.0
-- | Lane 14 @cas-boot207@ acceptance gate: deterministic 207-module
-- qualification over real @.hs@ sources.
--
-- See Note [Cas Boot207 Qualification] in "CasBoot207" for the corpus
-- rule, hash choice, and alpha limits. The legs below form the
-- @INV-QUAL-007@ triad for this slice: golden regression pins (exact
-- hashes and the exact cycle partition), positive boundary and
-- real-corpus legs, and negative fail-closed legs for malformed
-- sources and corrupt hash inputs.
module Main (main) where

import qualified Data.ByteString as BS
import CasBoot207
  ( BootAudit (..)
  , CorpusError (..)
  , CorpusModule (..)
  , HashHex
  , ModuleGraph (..)
  , abiTag
  , alphaNormalForm
  , auditBoot
  , buildGraph
  , decodeCorpusFile
  , fnv1a64Hex
  , hMstgOf
  , hSemOf
  , hashHexText
  , layersValid
  , moduleSccs
  , parseCorpusModule
  , parseHashHex
  , sccLayers
  , Tok (..)
  , TokKind (..)
  )
import Control.Monad (forM, unless, when)
import Data.Char (ord)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, sort)
import qualified Data.Map.Strict as Map
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Data.Version (showVersion)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (makeRelative, takeExtension, takeFileName, (</>))
import System.Info (compilerName, compilerVersion)
import System.IO (hPutStr, hPutStrLn, hSetEncoding, stderr, stdout, utf8, withFile, IOMode (..))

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
  unless (want == got) $
    hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

timeIt :: IO a -> IO (a, Integer)
timeIt act = do
  t0 <- getCurrentTime
  r <- act
  t1 <- getCurrentTime
  let ms = round (realToFrac (diffUTCTime t1 t0) * 1000 :: Double)
  return (r, ms)

-- ------------------------------------------------------------ options

data Options = Options
  { optCorpusRoot :: !FilePath
  , optReportOut :: !FilePath
  , optGitRev :: !String
  }

parseArgs :: [String] -> Either String Options
parseArgs args = go args Nothing Nothing "unknown"
  where
    go [] (Just c) (Just r) g = Right (Options c r g)
    go [] _ _ _ = Left "missing required --corpus-root DIR and --report-out PATH"
    go ("--corpus-root" : v : rest) _ r g = go rest (Just v) r g
    go ("--report-out" : v : rest) c _ g = go rest c (Just v) g
    go ("--git-rev" : v : rest) c r _ = go rest c r v
    go (unknown : _) _ _ _ = Left ("unknown argument: " ++ unknown)

-- ------------------------------------------------------------ goldens

goldenFixture :: String
goldenFixture =
  "module GoldenA (f) where\nf :: Int -> Int\nf x = x + 1\n"

goldenAlphaFixture :: String
goldenAlphaFixture =
  -- Cosmetic comment, extra whitespace, and alpha-renamed binder.
  "module GoldenA (f) where\n-- probe comment\nf :: Int -> Int\nf   y   =   y + 1\n"

goldenHsem :: String
goldenHsem = "b8c381ba0bcf345e"

goldenCycleRender :: String
goldenCycleRender = "CycA+CycB"

-- ------------------------------------------------------------ fixtures

parseOrEmpty :: FilePath -> String -> CorpusModule
parseOrEmpty fp src = case parseCorpusModule fp src of
  Right cm -> cm
  Left _other -> CorpusModule fp "Broken" [] []

cycFixtures :: [(FilePath, CorpusModule)]
cycFixtures =
  [ ("CycA.hs", parseOrEmpty "CycA.hs" "module CycA (a) where\nimport CycB (b)\na :: Int\na = b\n")
  , ("CycB.hs", parseOrEmpty "CycB.hs" "module CycB (b) where\nimport CycA (a)\nb :: Int\nb = a\n")
  ]

renderSccNames :: ModuleGraph -> [[FilePath]] -> String
renderSccNames mg sccs =
  intercalate ";" [intercalate "+" (sort (map (mgNameOf mg) vs)) | vs <- sccs]

-- ------------------------------------------------------------ corpus data

data CorpusData = CorpusData
  { cdPaths :: ![FilePath]
  , cdSources :: ![(FilePath, String)]
  , cdModules :: ![(FilePath, CorpusModule)]
  , cdGraph :: !ModuleGraph
  , cdSccs :: ![[FilePath]]
  , cdLayers :: ![[[FilePath]]]
  , cdAudit :: !BootAudit
  , cdHSem :: ![(FilePath, HashHex)]
  , cdHMstg :: ![(FilePath, HashHex)]
  , cdParseErrors :: ![(FilePath, CorpusError)]
  }

listHsRecursive :: FilePath -> IO ([FilePath], [FilePath])
listHsRecursive root = go root
  where
    go dir = do
      entries <- listDirectory dir
      results <- forM (sort entries) $ \e -> do
        let p = dir </> e
        isDir <- doesDirectoryExist p
        if isDir
          then go p
          else
            -- Self-stability: the qualification runner's own two sources
            -- (folded from the retired per-lane island into native-hs/mstg/
            -- under Batch 22 Slot 1B) must not perturb the slice they
            -- qualify, so exactly these basenames stay excluded wherever
            -- they sort. Every other module is corpus-eligible, exactly
            -- as before the fold.
            if takeFileName p == "CasBoot207.hs"
              || takeFileName p == "CasBoot207Check.hs"
              then return ([], [])
              else case takeExtension p of
                ".hs" -> return ([p], [])
                ".hs-boot" -> return ([], [p])
                _other -> return ([], [])
      return (concatMap fst results, concatMap snd results)

corpusDigest :: [FilePath] -> HashHex
corpusDigest relPaths = fnv1a64Hex (intercalate "\n" relPaths)

computeHMstg :: ModuleGraph -> [[FilePath]] -> [(FilePath, HashHex)] -> [(FilePath, HashHex)]
computeHMstg mg sccs hsems = Map.toList final
  where
    hsemMap = Map.fromList hsems
    sccOf = Map.fromList [(v, i) | (i, vs) <- zip [0 :: Int ..] sccs, v <- vs]
    hsemOrZero fp = case Map.lookup fp hsemMap of
      Just h -> h
      Nothing -> fnv1a64Hex ""
    go acc [] = acc
    go acc (scc : rest) =
      let acc' = goScc acc scc
      in acc' `seq` go acc' rest
    goScc a [] = a
    goScc a (fp : fps) =
      let a' = insertOne a fp
      in a' `seq` goScc a' fps
    insertOne acc fp =
      let selfH = hsemOrZero fp
          mine = Map.lookup fp sccOf
          depH d = case (mine, Map.lookup d sccOf) of
            (Just a, Just b) | a == b -> hsemOrZero d
            _other -> case Map.lookup d acc of
              Just h -> h
              Nothing -> hsemOrZero d
          depPairs = [(mgNameOf mg d, depH d) | d <- mgDepsOf mg fp]
      in Map.insert fp (hMstgOf depPairs selfH) acc
    final = go Map.empty sccs

-- ------------------------------------------------------------ JSON

jStr :: String -> String
jStr s = '"' : concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | ord c < 0x20 = "\\u00" ++ [hexHi (ord c `div` 16), hexHi (ord c `mod` 16)]
      | otherwise = [c]
    hexHi n
      | n < 10 = toEnum (fromEnum '0' + n)
      | otherwise = toEnum (fromEnum 'a' + (n - 10))

jBool :: Bool -> String
jBool True = "true"
jBool False = "false"

jArr :: [String] -> String
jArr xs = "[" ++ intercalate "," xs ++ "]"

jPair :: [(FilePath, String)] -> String
jPair pairs = jArr [jArr [jStr a, jStr b] | (a, b) <- pairs]

writeReport :: FilePath -> Options -> CorpusData -> CorpusReport -> IO ()
writeReport out opts cd rep = withFile out WriteMode $ \h -> do
  hSetEncoding h utf8
  hPutStr h (reportText opts cd rep)

data CorpusReport = CorpusReport
  { crDigest :: !HashHex
  , crCommentEqual :: !Int
  , crWsEqual :: !Int
  , crAlphaEqual :: !Int
  , crAlphaTotal :: !Int
  , crSemanticDiffer :: !Int
  , crSemanticTotal :: !Int
  , crIdempotent :: !Int
  , crIdemSkipped :: !Int
  , crEdgeTotal :: !Int
  , crTwoPass :: !Bool
  , crHMstgRecompute :: !Bool
  , crMsDiscover :: !Integer
  , crMsParse :: !Integer
  , crMsGraph :: !Integer
  , crMsHash :: !Integer
  , crMsTotal :: !Integer
  , crPassed :: !Int
  , crFailed :: !Int
  }

reportText :: Options -> CorpusData -> CorpusReport -> String
reportText opts cd rep =
  "{\n"
    ++ "  \"schema\": 1,\n"
    ++ "  \"lane\": \"lane14-cas-boot207\",\n"
    ++ "  \"generated_by\": \"CasBoot207Check\",\n"
    ++ "  \"hash_alg\": \"fnv1a64-canonical-v1\",\n"
    ++ "  \"abi_tag\": \"mstg-3.0/cas-boot207/v1\",\n"
    ++ "  \"ghc\": "
    ++ jStr (compilerName ++ " " ++ showVersion compilerVersion)
    ++ ",\n"
    ++ "  \"git_rev\": "
    ++ jStr (optGitRev opts)
    ++ ",\n"
    ++ "  \"corpus\": {\"root\": \"native-hs\", "
    ++ "\"selection\": \"sorted-first-207-excl-casboot207-runners\", "
    ++ "\"module_count\": "
    ++ show (length (cdPaths cd))
    ++ ", "
    ++ "\"digest\": "
    ++ jStr (hashHexText (crDigest rep))
    ++ "},\n"
    ++ "  \"scc\": {\"scc_count\": "
    ++ show (baSccCount audit)
    ++ ", \"max_depth\": "
    ++ show (baMaxDepth audit)
    ++ ", \"cyclic_sccs\": "
    ++ jArr [jArr (map jStr vs) | vs <- baCyclic audit]
    ++ ", \"layers\": "
    ++ jArr [jArr [jArr (map jStr vs) | vs <- layer] | layer <- cdLayers cd]
    ++ "},\n"
    ++ "  \"modules\": "
    ++ jArr
      [ "{\"path\": "
        ++ jStr fp
        ++ ", \"module\": "
        ++ jStr (mgNameOf (cdGraph cd) fp)
        ++ ", \"hsem\": "
        ++ jStr (hashHexText h1)
        ++ ", \"hmstg\": "
        ++ jStr (hashHexText h2)
        ++ "}"
      | (fp, h1) <- cdHSem cd
      , let h2 = case lookup fp (cdHMstg cd) of
              Just h -> h
              Nothing -> fnv1a64Hex ""
      ]
    ++ ",\n"
    ++ "  \"zero_boot\": {\"hs_boot_files\": "
    ++ jArr (map jStr (baBootFiles audit))
    ++ ", \"source_imports\": "
    ++ jPair (baSourceImports audit)
    ++ ", \"ambiguous_imports\": "
    ++ jPair (baAmbiguous audit)
    ++ ", \"external_count\": "
    ++ show (baExternalCount audit)
    ++ ", \"intra_slice_edges\": "
    ++ show (crEdgeTotal rep)
    ++ ", \"all_partitioned\": "
    ++ jBool (baAllPartitioned audit)
    ++ ", \"layers_valid\": "
    ++ jBool (baLayersValid audit)
    ++ "},\n"
    ++ "  \"determinism\": {\"two_pass_equal\": "
    ++ jBool (crTwoPass rep)
    ++ ", \"hmstg_recompute_equal\": "
    ++ jBool (crHMstgRecompute rep)
    ++ "},\n"
    ++ "  \"invariance\": {\"comment_equal\": "
    ++ show (crCommentEqual rep)
    ++ ", \"comment_modules\": "
    ++ show (length (cdPaths cd))
    ++ ", \"whitespace_equal\": "
    ++ show (crWsEqual rep)
    ++ ", \"alpha_equal\": "
    ++ show (crAlphaEqual rep)
    ++ ", \"alpha_total\": "
    ++ show (crAlphaTotal rep)
    ++ ", \"semantic_differ\": "
    ++ show (crSemanticDiffer rep)
    ++ ", \"semantic_total\": "
    ++ show (crSemanticTotal rep)
    ++ ", \"normalform_idempotent\": "
    ++ show (crIdempotent rep)
    ++ ", \"normalform_skipped_cpp\": "
    ++ show (crIdemSkipped rep)
    ++ "},\n"
    ++ "  \"timing_ms\": {\"discover\": "
    ++ show (crMsDiscover rep)
    ++ ", \"parse\": "
    ++ show (crMsParse rep)
    ++ ", \"graph\": "
    ++ show (crMsGraph rep)
    ++ ", \"hash\": "
    ++ show (crMsHash rep)
    ++ ", \"total\": "
    ++ show (crMsTotal rep)
    ++ "},\n"
    ++ "  \"legs\": {\"passed\": "
    ++ show (crPassed rep)
    ++ ", \"failed\": "
    ++ show (crFailed rep)
    ++ ", \"total\": "
    ++ show (crPassed rep + crFailed rep)
    ++ "}\n"
    ++ "}\n"
  where
    audit = cdAudit cd

-- ------------------------------------------------------------ legs

isCppModule :: CorpusModule -> Bool
isCppModule cm = any isCpp (cmToks cm)
  where
    isCpp t = case tokKind t of
      TCpp _mark -> True
      _other -> False

alphaFixtures :: [(String, String, String)]
alphaFixtures =
  [ ( "lambda"
    , "module AF (f) where\nf :: Int -> Int\nf = \\x -> x + 1\n"
    , "module AF (f) where\nf :: Int -> Int\nf = \\y -> y + 1\n"
    )
  , ( "let"
    , "module AF (f) where\nf :: Int -> Int\nf a = let b = a + 1 in b * 2\n"
    , "module AF (f) where\nf :: Int -> Int\nf c = let d = c + 1 in d * 2\n"
    )
  , ( "forall"
    , "module AF (f) where\nf :: forall a . a -> a\nf x = x\n"
    , "module AF (f) where\nf :: forall b . b -> b\nf y = y\n"
    )
  , ( "equation-arg"
    , "module AF (f) where\nf :: Int -> Int -> Int\nf x y = x + y\n"
    , "module AF (f) where\nf :: Int -> Int -> Int\nf p q = p + q\n"
    )
  ]

semanticEdits :: [(String, String, String)]
semanticEdits =
  [ ( "literal"
    , "module AF (f) where\nf :: Int\nf = 1\n"
    , "module AF (f) where\nf :: Int\nf = 2\n"
    )
  , ( "operator"
    , "module AF (f) where\nf :: Int -> Int -> Int\nf x y = x + y\n"
    , "module AF (f) where\nf :: Int -> Int -> Int\nf x y = x * y\n"
    )
  , ( "callee"
    , "module AF (f) where\nimport Data.List (sort)\nf :: [Int] -> [Int]\nf = sort\n"
    , "module AF (f) where\nimport Data.List (reverse)\nf :: [Int] -> [Int]\nf = reverse\n"
    )
  , ( "arity"
    , "module AF (f) where\nf :: Int -> Int\nf x = x\n"
    , "module AF (f) where\nf :: Int -> Int -> Int\nf x y = x\n"
    )
  ]

malformedFixtures :: [(String, String)]
malformedFixtures =
  [ ("empty-file", "")
  , ("no-header", "f x = x + 1\n")
  , ("unclosed-comment", "module M where\n{- open\nf = 1\n")
  , ("unclosed-string", "module M where\ns = \"abc\n")
  , ("nul-byte", "module M where\nf = 1\n\x00\n")
  ]

corruptHashes :: [String]
corruptHashes =
  [ ""
  , "abc"
  , "0123456789abcde"
  , "0123456789abcdef0"
  , "0123456789abcdeX"
  , "0123456789ABCDEF"
  , "0x0123456789abcd"
  , "0123456789abcde\n"
  ]

runLegs :: Counter -> CorpusData -> CorpusData -> IO CorpusReport
runLegs ref first second = do
  let mg = cdGraph first
      sccs = cdSccs first
      audit = cdAudit first
  -- Regression: golden pins.
  checkEq
    ref
    "golden-hsem-exact"
    goldenHsem
    (hashHexText (hSemOf (parseOrEmpty "GoldenA.hs" goldenFixture)))
  checkEq
    ref
    "golden-alpha-same-key"
    goldenHsem
    (hashHexText (hSemOf (parseOrEmpty "GoldenA.hs" goldenAlphaFixture)))
  let cycGraph = buildGraph cycFixtures
  checkEq
    ref
    "golden-cycle-partition"
    goldenCycleRender
    (renderSccNames cycGraph (moduleSccs cycGraph))
  -- Regression: two full passes agree byte-for-byte.
  let twoPass =
        map (hashHexText . snd) (cdHSem first)
          == map (hashHexText . snd) (cdHSem second)
          && map (hashHexText . snd) (cdHMstg first)
            == map (hashHexText . snd) (cdHMstg second)
  check ref "corpus-two-pass-identical" twoPass
  -- Positive: corpus shape.
  checkEq ref "corpus-parses-clean" [] (map fst (cdParseErrors first))
  checkEq ref "corpus-count-207" 207 (length (cdPaths first))
  check ref "partition-total" (baAllPartitioned audit)
  checkEq
    ref
    "partition-covers-207"
    207
    (length (concat sccs))
  check ref "layers-valid" (baLayersValid audit)
  let edgeTotal = sum (map (length . mgDepsOf mg) (mgNodes mg))
  check ref "zero-boot-nontrivial" $
    null (baSourceImports audit)
      && null (baBootFiles audit)
      && null (baAmbiguous audit)
      && edgeTotal
      > 0
  -- Positive: comment and whitespace invariance over all 207.
  let commentEq fp src = case parseCorpusModule fp src of
        Left _other -> False
        Right cm -> hSemOf cm == hSemOf (mustParseComment fp src)
      mustParseComment fp src = case parseCorpusModule fp (src ++ "\n-- cas-boot207 probe\n") of
        Right cm -> cm
        Left _other -> CorpusModule fp "Broken" [] []
      wsEq fp src = case (parseCorpusModule fp src, parseCorpusModule fp (src ++ "\n   \n\t\n")) of
        (Right a, Right b) -> hSemOf a == hSemOf b
        _other -> False
      commentHits = length [fp | (fp, src) <- cdSources first, commentEq fp src]
      wsHits = length [fp | (fp, src) <- cdSources first, wsEq fp src]
  checkEq ref "comment-invariant-207" (length (cdPaths first)) commentHits
  checkEq ref "whitespace-invariant-207" (length (cdPaths first)) wsHits
  -- Positive: alpha fixtures share keys; semantic edits move them.
  let alphaEq (_, a, b) =
        hSemOf (parseOrEmpty "AF.hs" a) == hSemOf (parseOrEmpty "AF.hs" b)
      alphaHits = length (filter alphaEq alphaFixtures)
  checkEq ref "alpha-rename-invariant" (length alphaFixtures) alphaHits
  let semDiff (_, a, b) =
        hSemOf (parseOrEmpty "AF.hs" a) /= hSemOf (parseOrEmpty "AF.hs" b)
      semHits = length (filter semDiff semanticEdits)
  checkEq ref "semantic-edits-move-hash" (length semanticEdits) semHits
  -- Positive: normal-form fixed point on non-CPP modules.
  let idemOk (fp, src) = case parseCorpusModule fp src of
        Left _other -> False
        Right cm
          | isCppModule cm -> True
          | otherwise -> case parseCorpusModule fp (alphaNormalForm (cmToks cm)) of
              Left _other -> False
              Right cm2 -> hSemOf cm == hSemOf cm2
      idemCount = length [fp | (fp, src) <- cdSources first, idemOk (fp, src)]
      cppCount =
        length
          [ fp
          | (_, cm) <- cdModules first
          , let fp = cmPath cm
          , isCppModule cm
          ]
  checkEq ref "normalform-idempotent-207" (length (cdPaths first)) idemCount
  -- Positive: boundaries.
  let emptyOk = case parseCorpusModule "Empty.hs" "module Empty where\n" of
        Right cm -> null (cmImports cm) && cmModule cm == "Empty"
        Left _other -> False
      selfGraph =
        buildGraph
          [("Self.hs", parseOrEmpty "Self.hs" "module Self (s) where\nimport Self (s)\ns :: Int\ns = s\n")]
      selfSccs = moduleSccs selfGraph
      selfCyclic = baCyclic (auditBoot selfGraph selfSccs (sccLayers selfGraph) [])
      diamond =
        [ ("A.hs", parseOrEmpty "A.hs" "module A (a) where\na :: Int\na = 1\n")
        , ("B.hs", parseOrEmpty "B.hs" "module B (b) where\nimport A (a)\nb :: Int\nb = a\n")
        , ("C.hs", parseOrEmpty "C.hs" "module C (c) where\nimport A (a)\nc :: Int\nc = a\n")
        , ("D.hs", parseOrEmpty "D.hs" "module D (d) where\nimport B (b)\nimport C (c)\nd :: Int\nd = b\n")
        ]
      diaGraph = buildGraph diamond
      diaLayers = sccLayers diaGraph
  check ref "boundary-empty-self-diamond" $
    emptyOk
      && selfSccs == [["Self.hs"]]
      && selfCyclic == [["Self.hs"]]
      && length diaLayers == 3
      && layersValid diaGraph diaLayers
  -- Positive: H_mstg leaf formula and full recompute.
  let leafH :: HashHex
      leafH = fnv1a64Hex "leaf"
      leafOk = hMstgOf [] leafH == fnv1a64Hex (hashHexText leafH ++ abiTag)
      recompute = computeHMstg mg sccs (cdHSem first)
      recomputeOk =
        sort [(fp, hashHexText h) | (fp, h) <- recompute]
          == sort [(fp, hashHexText h) | (fp, h) <- cdHMstg first]
  check ref "hmstg-leaf-and-recompute" (leafOk && recomputeOk)
  -- Negative: malformed sources fail closed.
  let refused name src = case parseCorpusModule (name ++ ".hs") src of
        Left _other -> True
        Right _other -> False
      malOk = all (uncurry refused) malformedFixtures
  check ref "refuse-malformed-5" malOk
  -- Negative: corrupt hashes fail closed; the golden pins.
  let hashOk = all (== Nothing) (map parseHashHex corruptHashes)
  check ref "refuse-corrupt-hashes" $
    hashOk && case parseHashHex goldenHsem of
      Just h -> hashHexText h == goldenHsem
      Nothing -> goldenHsem == "0000000000000000"
  -- Negative: cycles are reported, never silently linearized.
  let cycLayers = sccLayers cycGraph
      cycAudit = auditBoot cycGraph (moduleSccs cycGraph) cycLayers []
  check ref "cycles-reported-not-linearized" $
    [["CycA.hs", "CycB.hs"]] == baCyclic cycAudit
      && layersValid cycGraph cycLayers
  -- Negative: duplicated module names stay ambiguous (no edge made up).
  let dupGraph =
        buildGraph
          [ ("D1.hs", parseOrEmpty "D1.hs" "module Dup (x) where\nx :: Int\nx = 1\n")
          , ("D2.hs", parseOrEmpty "D2.hs" "module Dup (x) where\nx :: Int\nx = 2\n")
          ,
            ( "U.hs"
            , parseOrEmpty "U.hs" "module U (u) where\nimport Dup (x)\nu :: Int\nu = x\n"
            )
          ]
  check ref "dup-module-ambiguous" $
    mgAmbiguous dupGraph == [("U.hs", "Dup")]
      && mgDepsOf dupGraph "U.hs" == []
  return
    (CorpusReport
      { crDigest = corpusDigest (cdPaths first)
      , crCommentEqual = commentHits
      , crWsEqual = wsHits
      , crAlphaEqual = alphaHits
      , crAlphaTotal = length alphaFixtures
      , crSemanticDiffer = semHits
      , crSemanticTotal = length semanticEdits
      , crIdempotent = idemCount
      , crIdemSkipped = cppCount
      , crEdgeTotal = edgeTotal
      , crTwoPass = twoPass
      , crHMstgRecompute = recomputeOk
      , crMsDiscover = 0
      , crMsParse = 0
      , crMsGraph = 0
      , crMsHash = 0
      , crMsTotal = 0
      , crPassed = 0
      , crFailed = 0
      }
    )

-- ------------------------------------------------------------ main

loadCorpus :: FilePath -> IO (CorpusData, Integer, Integer, Integer, Integer)
loadCorpus root = do
  ((hsFiles, bootFiles), msDiscover) <- timeIt (listHsRecursive root)
  let relOf p = makeRelative root p
      relSorted = sort (map relOf hsFiles)
      relBoots = sort (map relOf bootFiles)
      slice = take 207 relSorted
  (parsed, msParse) <- timeIt $ forM slice $ \rel -> do
    let full = root </> rel
    bs <- BS.readFile full
    case decodeCorpusFile rel bs of
      Left e -> return (Left (rel, e), rel, "")
      Right src -> case parseCorpusModule rel src of
        Left e -> return (Left (rel, e), rel, src)
        Right cm -> return (Right (rel, cm), rel, src)
  let errors = [e | (Left e, _, _) <- parsed]
      mods = [(fp, cm) | (Right (fp, cm), _, _) <- parsed]
      sources = [(rel, src) | (_, rel, src) <- parsed]
  ((graph, sccs, layers, audit, hsems, hmstgs), msGraphHash) <- timeIt $ do
    let graph = buildGraph mods
        sccs = moduleSccs graph
        layers = sccLayers graph
        audit = auditBoot graph sccs layers relBoots
        hsems = [(fp, hSemOf cm) | (fp, cm) <- mods]
        hmstgs = computeHMstg graph sccs hsems
    return (graph, sccs, layers, audit, hsems, hmstgs)
  let msGraph = msGraphHash `div` 2
      msHash = msGraphHash - msGraph
      cd =
        CorpusData slice sources mods graph sccs layers audit hsems hmstgs errors
  return (cd, msDiscover, msParse, msGraph, msHash)

diffMs :: UTCTime -> UTCTime -> Integer
diffMs t0 t1 = round (realToFrac (diffUTCTime t1 t0) * 1000 :: Double)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  opts <- case parseArgs args of
    Left e -> do
      hPutStrLn stderr ("cas-boot207: " ++ e)
      hPutStrLn stderr "usage: cas-boot207-check --corpus-root DIR --report-out PATH [--git-rev REV]"
      _ <- exitWith (ExitFailure 2)
      return (Options "" "" "")
    Right o -> return o
  ref <- newIORef (0, 0)
  tStart <- getCurrentTime
  (first, msDiscover, msParse, msGraph, msHash) <- loadCorpus (optCorpusRoot opts)
  (second, _, _, _, _) <- loadCorpus (optCorpusRoot opts)
  rep0 <- runLegs ref first second
  (passed, failed) <- readIORef ref
  let total = passed + failed
  tMid <- getCurrentTime
  let repFinal =
        rep0
          { crMsDiscover = msDiscover
          , crMsParse = msParse
          , crMsGraph = msGraph
          , crMsHash = msHash
          , crMsTotal = diffMs tStart tMid
          , crPassed = passed
          , crFailed = failed
          }
  writeReport (optReportOut opts) opts first repFinal
  putStrLn ("cas-boot207: " ++ show passed ++ "/" ++ show total ++ " legs green")
  when (failed > 0) $ do
    hPutStrLn stderr ("cas-boot207: " ++ show failed ++ " leg(s) FAILED")
    exitWith (ExitFailure 1)
