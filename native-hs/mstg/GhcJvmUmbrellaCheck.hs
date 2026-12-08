-- SPDX-License-Identifier: Apache-2.0
-- | Default-on @ghc-jvm-umbrella@ integration gate for @qual-unified@.
--
-- The gate exercises the cohesive hierarchy through one umbrella import
-- ('GhcJvmUmbrella') side by side with the direct @GHC.*@ surface:
-- deterministic @H_sem@\/@H_mstg@ hashing and Tarjan\/Kahn partitioning
-- must agree on both paths, and the @PureTH@, @PkgCas@, and @GreenCst@
-- probes must pin their constants. It takes no arguments and needs no
-- corpus checkout: every fixture is embedded, so the check is on by
-- default wherever the umbrella builds.
--
-- See Note [Cas Semantic Hashing] in GHC.Core.Cas.SemHash.
-- See Note [DeclScc Partitioning] in GHC.Driver.DeclScc.
module Main (main) where

import GHC.Core.Cas.SemHash
  ( CorpusModule (..)
  , HashHex
  , abiTag
  , fnv1a64Hex
  , hMstgOf
  , hSemOf
  , hSemOfSource
  , hashHexText
  , parseCorpusModule
  , parseHashHex
  )
import GHC.Driver.DeclScc
  ( BootAudit (..)
  , ModuleGraph (..)
  , auditBoot
  , buildGraph
  , layersValid
  , moduleSccs
  , sccLayers
  )
import GhcJvmUmbrella
  ( umbrellaAudit
  , umbrellaBuildGraph
  , umbrellaChunkCount
  , umbrellaDocName
  , umbrellaHeaderSize
  , umbrellaLayers
  , umbrellaLayersValid
  , umbrellaPartition
  , umbrellaPkgMagicLength
  , umbrellaPkgVersion
  , umbrellaPureNameBase
  , umbrellaSccs
  )
import Control.Monad (when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, sort)
import qualified Data.Map.Strict as Map
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

-- ------------------------------------------------------------ goldens

goldenFixture :: String
goldenFixture =
  "module GoldenA (f) where\nf :: Int -> Int\nf x = x + 1\n"

goldenAlphaFixture :: String
goldenAlphaFixture =
  "module GoldenA (f) where\n-- ghc-jvm-umbrella probe\nf :: Int -> Int\nf   y   =   y + 1\n"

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
  , ("CycB.hs", parseOrEmpty "CycB.hs" "module CycB (b) where\nimport CycA (a)\na :: Int\na = b\n")
  ]

renderSccNames :: ModuleGraph -> [[FilePath]] -> String
renderSccNames mg sccs =
  intercalate ";" [intercalate "+" (sort (map (mgNameOf mg) vs)) | vs <- sccs]

diamondFixtures :: [(FilePath, CorpusModule)]
diamondFixtures =
  [ ("A.hs", parseOrEmpty "A.hs" "module A (a) where\na :: Int\na = 1\n")
  , ("B.hs", parseOrEmpty "B.hs" "module B (b) where\nimport A (a)\nb :: Int\nb = a\n")
  , ("C.hs", parseOrEmpty "C.hs" "module C (c) where\nimport A (a)\nc :: Int\nc = a\n")
  , ("D.hs", parseOrEmpty "D.hs" "module D (d) where\nimport B (b)\nimport C (c)\nd :: Int\nd = b\n")
  ]

-- | Bottom-up @H_mstg@ over Kahn layers: every dependency key settles
-- before its users.
hmstgBottomUp :: ModuleGraph -> [[[FilePath]]] -> [(FilePath, HashHex)] -> [(FilePath, HashHex)]
hmstgBottomUp mg layers hsems = Map.toList final
  where
    hsemOf fp = case lookup fp hsems of
      Just h -> h
      Nothing -> fnv1a64Hex ""
    depVal acc d = case Map.lookup d acc of
      Just h -> h
      Nothing -> hsemOf d
    step acc fp =
      let pairs = [(mgNameOf mg d, depVal acc d) | d <- mgDepsOf mg fp]
      in Map.insert fp (hMstgOf pairs (hsemOf fp)) acc
    order = [fp | layer <- layers, scc <- layer, fp <- scc]
    final = go Map.empty order
    go acc [] = acc
    go acc (fp : rest) =
      let acc' = step acc fp
      in acc' `seq` go acc' rest

malformedFixtures :: [(String, String)]
malformedFixtures =
  [ ("empty-file", "")
  , ("no-header", "f x = x + 1\n")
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

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  -- Regression: goldens pinned through the umbrella re-export.
  check ref "golden-hsem-exact" $
    case hSemOfSource "GoldenA.hs" goldenFixture of
      Right h -> hashHexText h == goldenHsem
      Left _other -> False
  check ref "golden-alpha-same-key" $
    case (hSemOfSource "GoldenA.hs" goldenFixture, hSemOfSource "GoldenA.hs" goldenAlphaFixture) of
      (Right a, Right b) -> a == b && hashHexText a == goldenHsem
      _other -> False
  let cycGraph = umbrellaBuildGraph cycFixtures
  check ref "golden-cycle-partition" $
    renderSccNames cycGraph (umbrellaSccs cycGraph) == goldenCycleRender
  putStrLn ("key golden-hsem " ++ goldenHsem)
  putStrLn ("key golden-cycle " ++ goldenCycleRender)
  -- Regression: the umbrella path agrees with the direct GHC.* path.
  let directGraph = buildGraph diamondFixtures
      (partGraph, partSccs, partLayers) = umbrellaPartition diamondFixtures
  check ref "umbrella-agrees-with-direct" $
    renderSccNames partGraph partSccs == renderSccNames directGraph (moduleSccs directGraph)
      && partLayers == sccLayers directGraph
      && umbrellaLayersValid partGraph partLayers
      && layersValid directGraph partLayers
      && umbrellaLayers partGraph == sccLayers directGraph
  putStrLn ("key umbrella-scc " ++ renderSccNames partGraph partSccs)
  -- Positive: hashing is deterministic across repeated runs.
  let hs1 = hSemOfSource "GoldenA.hs" goldenFixture
      hs2 = hSemOfSource "GoldenA.hs" goldenFixture
  check ref "determinism-twice-equal" (hs1 == hs2)
  -- Positive: comment and whitespace edits share the key.
  let base = "module W (f) where\nf :: Int\nf = 1\n"
  check ref "comment-invariant" $
    hSemOfSource "W.hs" base == hSemOfSource "W.hs" (base ++ "\n-- probe\n")
  -- Positive: renamings share keys; semantic edits move them.
  let lamA = "module AF (f) where\nf :: Int -> Int\nf = \\x -> x + 1\n"
      lamB = "module AF (f) where\nf :: Int -> Int\nf = \\y -> y + 1\n"
      litA = "module AF (f) where\nf :: Int\nf = 1\n"
      litB = "module AF (f) where\nf :: Int\nf = 2\n"
  check ref "alpha-renames-share" $
    hSemOfSource "AF.hs" lamA == hSemOfSource "AF.hs" lamB
  check ref "semantic-edit-moves" $
    hSemOfSource "AF.hs" litA /= hSemOfSource "AF.hs" litB
  -- Positive: diamond layers and the leaf formula.
  let (diaGraph, _diaSccs, diaLayers) = umbrellaPartition diamondFixtures
  check ref "layers-valid-diamond" $
    length diaLayers == 3 && umbrellaLayersValid diaGraph diaLayers
  let leafH :: HashHex
      leafH = fnv1a64Hex "leaf"
  check ref "hmstg-leaf-formula" $
    hMstgOf [] leafH == fnv1a64Hex (hashHexText leafH ++ abiTag)
  -- Positive: full H_mstg recompute agrees over the diamond.
  let diaHsem = [(fp, hSemOf cm) | (fp, cm) <- diamondFixtures]
      diaFirst = hmstgBottomUp diaGraph diaLayers diaHsem
      diaSecond = hmstgBottomUp diaGraph diaLayers diaHsem
  check ref "hmstg-recompute-equal" $
    sort [(fp, hashHexText h) | (fp, h) <- diaFirst]
      == sort [(fp, hashHexText h) | (fp, h) <- diaSecond]
  -- Positive: cross-hierarchy probes pin their constants.
  check ref "pureth-name-probe" (umbrellaPureNameBase == "splice")
  check ref "pkgcas-magic-probe" $
    umbrellaPkgMagicLength == 8 && umbrellaPkgVersion == 1 && umbrellaHeaderSize == 128
  putStrLn ("key umbrella-pure " ++ umbrellaPureNameBase)
  putStrLn ("key umbrella-magic-length " ++ show umbrellaPkgMagicLength)
  let probeSrc = "module Probe where\nf :: Int\nf = 1\n"
  check ref "greencst-chunk-probe" $
    umbrellaDocName probeSrc == "Probe" && umbrellaChunkCount probeSrc >= 1
  putStrLn ("key umbrella-doc " ++ umbrellaDocName probeSrc)
  putStrLn ("key umbrella-chunks " ++ show (umbrellaChunkCount probeSrc))
  -- Negative: malformed sources fail closed.
  let refused name src = case parseCorpusModule (name ++ ".hs") src of
        Left _other -> True
        Right _other -> False
  check ref "refuse-malformed-3" (all (uncurry refused) malformedFixtures)
  -- Negative: corrupt hashes refuse while the golden pins.
  check ref "refuse-corrupt-hashes" $
    all (== Nothing) (map parseHashHex corruptHashes)
      && case parseHashHex goldenHsem of
        Just h -> hashHexText h == goldenHsem
        Nothing -> False
  -- Negative: cycles are reported, never silently linearized.
  let cycLayers = umbrellaLayers cycGraph
      cycAudit = umbrellaAudit cycGraph (umbrellaSccs cycGraph) cycLayers []
      directAudit = auditBoot cycGraph (moduleSccs cycGraph) cycLayers []
  check ref "cycles-reported-not-linearized" $
    [["CycA.hs", "CycB.hs"]] == baCyclic cycAudit
      && baCyclic cycAudit == baCyclic directAudit
      && umbrellaLayersValid cycGraph cycLayers
  -- Negative: duplicated module names stay ambiguous.
  let dupGraph =
        umbrellaBuildGraph
          [ ("D1.hs", parseOrEmpty "D1.hs" "module Dup (x) where\nx :: Int\nx = 1\n")
          , ("D2.hs", parseOrEmpty "D2.hs" "module Dup (x) where\nx :: Int\nx = 2\n")
          , ( "U.hs"
            , parseOrEmpty "U.hs" "module U (u) where\nimport Dup (x)\nu :: Int\nu = x\n"
            )
          ]
  check ref "dup-module-ambiguous" $
    mgAmbiguous dupGraph == [("U.hs", "Dup")]
      && mgDepsOf dupGraph "U.hs" == []
  (passed, failed) <- readIORef ref
  let total = passed + failed
  putStrLn ("ghc-jvm-umbrella: " ++ show passed ++ "/" ++ show total ++ " legs green")
  when (failed > 0) $ do
    hPutStrLn stderr ("ghc-jvm-umbrella: " ++ show failed ++ " leg(s) FAILED")
    exitWith (ExitFailure 1)
