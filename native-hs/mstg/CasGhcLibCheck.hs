-- SPDX-License-Identifier: Apache-2.0
-- | Default-on @cas-ghc-lib@ acceptance gate over the unified
-- @GHC.Core.Cas@ \/ @GHC.Driver.DeclScc@ namespace.
--
-- The gate exercises only the upstreamable surface (never the
-- @CasBoot207@ engine directly): deterministic @H_sem@\/@H_mstg@
-- hashing, Tarjan SCC partitioning with Kahn layering, and fail-closed
-- refusal of corrupt or cyclic graphs. It takes no arguments and needs
-- no corpus checkout: every fixture is embedded, so the check is on by
-- default wherever the library builds.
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
  , partitionUnits
  , sccLayers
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
  "module GoldenA (f) where\n-- cas-ghc-lib probe\nf :: Int -> Int\nf   y   =   y + 1\n"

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

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  -- Regression: golden pins through the unified namespace.
  check ref "golden-hsem-exact" $
    case hSemOfSource "GoldenA.hs" goldenFixture of
      Right h -> hashHexText h == goldenHsem
      Left _other -> False
  check ref "golden-alpha-same-key" $
    case (hSemOfSource "GoldenA.hs" goldenFixture, hSemOfSource "GoldenA.hs" goldenAlphaFixture) of
      (Right a, Right b) -> a == b && hashHexText a == goldenHsem
      _other -> False
  let cycGraph = buildGraph cycFixtures
  check ref "golden-cycle-partition" $
    renderSccNames cycGraph (moduleSccs cycGraph) == goldenCycleRender
  putStrLn ("key golden-hsem " ++ goldenHsem)
  putStrLn ("key golden-cycle " ++ goldenCycleRender)
  -- Positive: hashing is deterministic across repeated runs.
  let hs1 = hSemOfSource "GoldenA.hs" goldenFixture
      hs2 = hSemOfSource "GoldenA.hs" goldenFixture
  check ref "determinism-twice-equal" (hs1 == hs2)
  -- Positive: comment and whitespace edits share the key.
  let base = "module W (f) where\nf :: Int\nf = 1\n"
  check ref "comment-invariant" $
    hSemOfSource "W.hs" base == hSemOfSource "W.hs" (base ++ "\n-- probe\n")
  check ref "whitespace-invariant" $
    hSemOfSource "W.hs" base == hSemOfSource "W.hs" (base ++ "\n   \n\t\n")
  -- Positive: renamings share keys; semantic edits move them.
  let lamA = "module AF (f) where\nf :: Int -> Int\nf = \\x -> x + 1\n"
      lamB = "module AF (f) where\nf :: Int -> Int\nf = \\y -> y + 1\n"
      eqA = "module AF (f) where\nf :: Int -> Int -> Int\nf x y = x + y\n"
      eqB = "module AF (f) where\nf :: Int -> Int -> Int\nf p q = p + q\n"
      litA = "module AF (f) where\nf :: Int\nf = 1\n"
      litB = "module AF (f) where\nf :: Int\nf = 2\n"
  check ref "alpha-renames-share" $
    hSemOfSource "AF.hs" lamA == hSemOfSource "AF.hs" lamB
      && hSemOfSource "AF.hs" eqA == hSemOfSource "AF.hs" eqB
  check ref "semantic-edit-moves" $
    hSemOfSource "AF.hs" litA /= hSemOfSource "AF.hs" litB
  -- Positive: diamond layers and the leaf formula.
  let (diaGraph, _diaSccs, diaLayers) = partitionUnits diamondFixtures
  check ref "layers-valid-diamond" $
    length diaLayers == 3 && layersValid diaGraph diaLayers
  let leafH :: HashHex
      leafH = fnv1a64Hex "leaf"
  check ref "hmstg-leaf-formula" $
    hMstgOf [] leafH == fnv1a64Hex (hashHexText leafH ++ abiTag)
  -- Positive: boundaries (empty module, self-loop stays cyclic).
  let emptyOk = case parseCorpusModule "Empty.hs" "module Empty where\n" of
        Right cm -> null (cmImports cm) && cmModule cm == "Empty"
        Left _other -> False
      selfGraph =
        buildGraph
          [("Self.hs", parseOrEmpty "Self.hs" "module Self (s) where\nimport Self (s)\ns :: Int\ns = s\n")]
      selfSccs = moduleSccs selfGraph
      selfCyclic = baCyclic (auditBoot selfGraph selfSccs (sccLayers selfGraph) [])
  check ref "boundary-empty-self" $
    emptyOk && selfSccs == [["Self.hs"]] && selfCyclic == [["Self.hs"]]
  -- Positive: full H_mstg recompute agrees over the diamond.
  let diaHsem = [(fp, hSemOf cm) | (fp, cm) <- diamondFixtures]
      diaFirst = hmstgBottomUp diaGraph diaLayers diaHsem
      diaSecond = hmstgBottomUp diaGraph diaLayers diaHsem
  check ref "hmstg-recompute-equal" $
    sort [(fp, hashHexText h) | (fp, h) <- diaFirst]
      == sort [(fp, hashHexText h) | (fp, h) <- diaSecond]
  -- Negative: malformed sources fail closed.
  let refused name src = case parseCorpusModule (name ++ ".hs") src of
        Left _other -> True
        Right _other -> False
  check ref "refuse-malformed-5" (all (uncurry refused) malformedFixtures)
  -- Negative: corrupt hashes refuse while the golden pins.
  check ref "refuse-corrupt-hashes" $
    all (== Nothing) (map parseHashHex corruptHashes)
      && case parseHashHex goldenHsem of
        Just h -> hashHexText h == goldenHsem
        Nothing -> False
  -- Negative: cycles are reported, never silently linearized.
  let cycLayers = sccLayers cycGraph
      cycAudit = auditBoot cycGraph (moduleSccs cycGraph) cycLayers []
  check ref "cycles-reported-not-linearized" $
    [["CycA.hs", "CycB.hs"]] == baCyclic cycAudit
      && layersValid cycGraph cycLayers
  -- Negative: duplicated module names stay ambiguous.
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
  (passed, failed) <- readIORef ref
  let total = passed + failed
  putStrLn ("cas-ghc-lib: " ++ show passed ++ "/" ++ show total ++ " legs green")
  when (failed > 0) $ do
    hPutStrLn stderr ("cas-ghc-lib: " ++ show failed ++ " leg(s) FAILED")
    exitWith (ExitFailure 1)
