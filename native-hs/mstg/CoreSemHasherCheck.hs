-- SPDX-License-Identifier: Apache-2.0
-- | Slice 4 acceptance check for the Core semantic content-addressed
-- cache ('CoreSemCache' + 'CoreSemHasher' + 'CoreSemDriver').
--
-- Exercises real GHC 9.14 desugared Core
-- (@GHC.parseModule >=> GHC.typecheckModule >=> GHC.desugarModule@,
-- via 'CoreSemDriver') and asserts:
--
-- * alpha-equivalence invariance (renamed lambdas\/lets\/case-binders\/
--   type-vars give identical @H_sem@) plus a sub-millisecond
--   'CoreSemCache' memory hit;
-- * line-shift \/ comment \/ whitespace invariance (@H_sem@ unchanged
--   while the 'SymbolEntry' sidecar rows reflect shifted line numbers);
-- * mutual-recursion declaration-order invariance (identical @(H_sem,
--   projIdx)@ per logical function) plus symmetric WL tie-breaking;
-- * newtype nominal-boundary safety (structurally equal, distinct under
--   the @NominalTag@ lock);
-- * multi-module zero-cascade (mutating an unused sibling recompiles
--   exactly one SCC and zero downstream SCCs, preserving receipts and
--   cross-SCC @OptFacts@\/unfoldings);
-- * selective cone invalidation (mutating a used helper recompiles its
--   transitive callers while unrelated SCCs still hit);
-- * hook verification (the lowering\/receipt hook fires once per miss
--   with the exact @(module, occ, H_sem, projIdx)@, stays silent on
--   hits, and its receipts\/link land in the stored entry);
-- * disk persistence round-trip (@write -> fresh load -> hit@);
-- * JSON round-trip\/refusal triad (entry\/symbol JSON encodes, pins
--   its exact bytes, and every corrupt shape fails closed).
--
-- The last two legs are the @INV-QUAL-007@ triad for the disk\/JSON
-- layer: golden regression literals, valid boundary inputs (@+@) and
-- corrupt-input refusals (@-@) with zero tolerated crashes.
--
-- All fixtures live under a system temporary directory; the repository
-- tree is never written to.
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (when)
import Data.Char (ord)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, isPrefixOf, sort)
import Data.Word (Word64, Word8)
import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Exit (exitFailure)
import System.FilePath ((</>), takeDirectory)
import System.IO (hPutStrLn, stderr)
import qualified Data.Set as Set

import GHC.Clock (getMonotonicTimeNSec)
import GHC.Core.TyCon (TyCon)
import qualified GHC.Core.TyCon as TC
import GHC.Types.Name (getOccName)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Var (Var, varName)

import CoreSemCache
  ( Hash256
  , PropertyReceipt (..)
  , SemOptFacts (..)
  , SemSummaryEntry (..)
  , SymbolEntry (..)
  , decodeEntryJSON
  , decodeSymbolsJSON
  , defaultMaxBytes
  , defaultMaxEntries
  , encodeEntryJSON
  , encodeSymbolsJSON
  , hash256FromBytes
  , hash256Hex
  , insertSemCache
  , lookupSemCache
  , lookupSemSymbols
  , newCoreSemCache
  , readEntryDisk
  , semEntryPath
  , semSymPath
  )
import CoreSemDriver
  ( DriverConfig (..)
  , ModuleHash (..)
  , PackageGraphResult (..)
  , SccOutcome (..)
  , compilePackageGraph
  , defaultDriverConfig
  , hashCoreFiles
  , outcomeFor
  , recompiledSccs
  , verifyReceipt
  )
import CoreSemHasher (SccHash (..), TyConSccHash (..))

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

-- | Run one named check; exceptions become failures, never crashes.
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

-- ------------------------------------------------------------ Core lookup helpers

occOfVar :: Var -> String
occOfVar = occNameString . getOccName . varName

occOfTc :: TyCon -> String
occOfTc = occNameString . getOccName . TC.tyConName

findModule :: [ModuleHash] -> String -> Maybe ModuleHash
findModule mhs want = find (\mh -> mhModule mh == want) mhs

sccOf :: ModuleHash -> String -> Maybe SccHash
sccOf mh want =
  find (\sh -> want `elem` map occOfVar (map fst (shMembers sh))) (mhSccs mh)

slotOf :: SccHash -> String -> Maybe Int
slotOf sh want = lookup want [(occOfVar v, i) | (v, i) <- shMembers sh]

tySccOf :: ModuleHash -> String -> Maybe TyConSccHash
tySccOf mh want =
  find (\th -> want `elem` map occOfTc (map fst (thSlots th))) (mhTyCons mh)

isCached :: PackageGraphResult -> String -> String -> Bool
isCached r m o = maybe False soCached (outcomeFor r m o)

isMiss :: PackageGraphResult -> String -> String -> Bool
isMiss r m o = maybe False (not . soCached) (outcomeFor r m o)

projOf :: PackageGraphResult -> String -> String -> Maybe (Hash256, Int)
projOf r m o = do
  out <- outcomeFor r m o
  i <- lookup o (soSlots out)
  return (soSem out, i)

hashFiles :: FilePath -> [String] -> [FilePath] -> IO (Either String [ModuleHash])
hashFiles src extra files =
  hashCoreFiles defaultDriverConfig { dcExtraFlags = ["-i" ++ src] ++ extra } files

nominalFiles :: FilePath -> [String] -> [FilePath] -> IO (Either String [ModuleHash])
nominalFiles src tags files =
  hashCoreFiles defaultDriverConfig
    { dcExtraFlags = ["-i" ++ src]
    , dcNominalTags = Set.fromList tags
    } files

graphCfg :: FilePath -> FilePath -> DriverConfig
graphCfg src cache =
  defaultDriverConfig
    { dcExtraFlags = ["-i" ++ src]
    , dcCacheDir = Just cache
    , dcHook = Just hook
    }
  where
    hook _ _ _ _ = return (Nothing, [PropertyReceipt "slice4-prop" 42 100 True])

-- ------------------------------------------------------------ fixtures

alphaA :: String
alphaA = unlines
  [ "module AlphaA where"
  , "f :: Int -> Int"
  , "f = \\x -> let y = x + 1 in case y of { z -> z + y }"
  , "g :: forall a. a -> a"
  , "g = \\w -> w"
  ]

alphaB :: String
alphaB = unlines
  [ "module AlphaB where"
  , "f :: Int -> Int"
  , "f = \\xprime -> let w = xprime + 1 in case w of { q -> q + w }"
  , "g :: forall b. b -> b"
  , "g = \\qq -> qq"
  ]

shiftA :: String
shiftA = unlines
  [ "module ShiftA where"
  , "f :: Int -> Int"
  , "f x = let y = x + 1 in case y of { _ -> y }"
  ]

shiftB :: String
shiftB = unlines
  [ "module ShiftB where"
  , "-- shifted fixture comment"
  , ""
  , ""
  , ""
  , "f :: Int -> Int"
  , "f x = let y = x + 1 in case y of { _ -> y }"
  ]

recA :: String
recA = unlines
  [ "module RecA where"
  , "evenN :: Int -> Bool"
  , "evenN n = if n == 0 then True else not (oddN (n - 1))"
  , "oddN :: Int -> Bool"
  , "oddN n = if n == 0 then False else not (evenN (n - 1))"
  ]

recB :: String
recB = unlines
  [ "module RecB where"
  , "oddN :: Int -> Bool"
  , "oddN n = if n == 0 then False else not (evenN (n - 1))"
  , "evenN :: Int -> Bool"
  , "evenN n = if n == 0 then True else not (oddN (n - 1))"
  ]

symA :: String
symA = unlines
  [ "module SymA where"
  , "ping :: Int -> Int"
  , "ping x = pong x"
  , "pong :: Int -> Int"
  , "pong x = ping x"
  ]

symB :: String
symB = unlines
  [ "module SymB where"
  , "pong :: Int -> Int"
  , "pong x = ping x"
  , "ping :: Int -> Int"
  , "ping x = pong x"
  ]

tagA :: String
tagA = unlines
  [ "module TagA where"
  , "newtype Usd = Usd Int"
  , "useUsd :: Usd -> Int"
  , "useUsd (Usd x) = x"
  ]

tagB :: String
tagB = unlines
  [ "module TagB where"
  , "newtype Eur = Eur Int"
  , "useEur :: Eur -> Int"
  , "useEur (Eur x) = x"
  ]

modAv1 :: String
modAv1 = unlines
  [ "module ModA where"
  , "usedHelper :: Int -> Int"
  , "usedHelper x = x + 1"
  , "unusedSibling :: Int -> Int"
  , "unusedSibling x = x * 100"
  ]

modAv2 :: String
modAv2 = unlines
  [ "module ModA where"
  , "usedHelper :: Int -> Int"
  , "usedHelper x = x + 1"
  , "unusedSibling :: Int -> Int"
  , "unusedSibling x = x * 200"
  ]

modAv3 :: String
modAv3 = unlines
  [ "module ModA where"
  , "usedHelper :: Int -> Int"
  , "usedHelper x = x + 2"
  , "unusedSibling :: Int -> Int"
  , "unusedSibling x = x * 200"
  ]

modB :: String
modB = unlines
  [ "module ModB where"
  , "import ModA (usedHelper)"
  , "bUsesHelper :: Int -> Int"
  , "bUsesHelper x = usedHelper x + 10"
  , "bLocal :: Int -> Int"
  , "bLocal x = x * 2"
  ]

modC :: String
modC = unlines
  [ "module ModC where"
  , "import ModB (bUsesHelper, bLocal)"
  , "cTop :: Int -> Int"
  , "cTop x = bUsesHelper x + bLocal x"
  ]

soloMod :: String
soloMod = unlines
  [ "module Solo where"
  , "solo :: Int -> Int"
  , "solo x = x + 1"
  ]

hookMod :: String
hookMod = unlines
  [ "module HookM where"
  , "hookFn :: Int -> Int"
  , "hookFn x = x + 1"
  , "hookOther :: Int -> Int"
  , "hookOther x = x * 2"
  ]

-- ------------------------------------------------------------ test 1: alpha + cache hit latency

testAlpha :: Ctx -> IO Bool
testAlpha ctx = do
  let src = ctxWork ctx </> "alpha"
  createDirectoryIfMissing True src
  writeFile (src </> "AlphaA.hs") alphaA
  writeFile (src </> "AlphaB.hs") alphaB
  r <- hashFiles src [] [src </> "AlphaA.hs", src </> "AlphaB.hs"]
  case r of
    Left e -> failAt ctx "alpha-equivalence" ("desugar failed: " ++ e)
    Right mhs -> case (findModule mhs "AlphaA", findModule mhs "AlphaB") of
      (Just ma, Just mb) -> case (sccOf ma "f", sccOf mb "f", sccOf ma "g", sccOf mb "g") of
        (Just fa, Just fb, Just ga, Just gb) -> do
          ok1 <- req ctx "alpha-equivalence" (shSem fa == shSem fb) "f H_sem differs across renamings"
          ok2 <- req ctx "alpha-equivalence" (slotOf fa "f" == slotOf fb "f") "f projIdx differs across renamings"
          ok3 <- req ctx "alpha-equivalence" (shSem ga == shSem gb) "g H_sem differs across type-var renamings"
          ok4 <- req ctx "alpha-equivalence" (slotOf ga "g" == slotOf gb "g") "g projIdx differs across type-var renamings"
          if ok1 && ok2 && ok3 && ok4
            then do
              putStrLn ("  H_sem(f): " ++ hash256Hex (shSem fa))
              putStrLn ("  H_sem(g): " ++ hash256Hex (shSem ga))
              return True
            else return False
        _ -> failAt ctx "alpha-equivalence" "member SCC not found"
      _ -> failAt ctx "alpha-equivalence" "module not found"

-- | Sub-millisecond memory-level 'CoreSemCache' hit on a real entry.
testLatency :: Ctx -> IO Bool
testLatency ctx = do
  let src = ctxWork ctx </> "latency"
      cache = ctxWork ctx </> "cache-latency"
      cfg = (graphCfg src cache) { dcHook = Nothing }
  createDirectoryIfMissing True src
  writeFile (src </> "LatA.hs") (unlines ("module LatA where" : drop 1 (lines alphaA)))
  r <- compilePackageGraph cfg [src </> "LatA.hs"]
  case r of
    Left e -> failAt ctx "alpha-cache-hit-latency" ("graph failed: " ++ e)
    Right res -> case projOf res "LatA" "f" of
      Nothing -> failAt ctx "alpha-cache-hit-latency" "LatA.f outcome missing"
      Just (h, p) -> do
        disk <- readEntryDisk cache h p
        case disk of
          Nothing -> failAt ctx "alpha-cache-hit-latency" "entry missing on disk"
          Just (e, syms) -> do
            mem <- newCoreSemCache Nothing defaultMaxEntries defaultMaxBytes
            insertSemCache mem e syms
            t0 <- getMonotonicTimeNSec
            hit <- lookupSemCache mem h p
            t1 <- getMonotonicTimeNSec
            let dt = t1 - t0
                budget = 1000000 :: Word64
            ok1 <- req ctx "alpha-cache-hit-latency" (hit == Just e) "memory hit missed"
            ok2 <- req ctx "alpha-cache-hit-latency" (dt < budget)
              ("cache hit took " ++ show dt ++ "ns, budget 1000000ns")
            if ok1 && ok2
              then do
                putStrLn ("  cache hit: " ++ show dt ++ "ns (< 1000000ns)")
                putStrLn ("  H_sem(f): " ++ hash256Hex h)
                return True
              else return False

-- ------------------------------------------------------------ test 2: line shift

testShift :: Ctx -> IO Bool
testShift ctx = do
  let src = ctxWork ctx </> "shift"
      delta = 4
  createDirectoryIfMissing True src
  writeFile (src </> "ShiftA.hs") shiftA
  writeFile (src </> "ShiftB.hs") shiftB
  r <- hashFiles src ["-g"] [src </> "ShiftA.hs", src </> "ShiftB.hs"]
  case r of
    Left e -> failAt ctx "line-shift-invariance" ("desugar failed: " ++ e)
    Right mhs -> case (findModule mhs "ShiftA", findModule mhs "ShiftB") of
      (Just ma, Just mb) -> case (sccOf ma "f", sccOf mb "f") of
        (Just fa, Just fb) -> do
          ok1 <- req ctx "line-shift-invariance" (shSem fa == shSem fb) "H_sem changed across line shift"
          let la = sort (map symLine1 (shSymbols fa))
              lb = sort (map symLine1 (shSymbols fb))
          ok2 <- req ctx "line-shift-invariance" (not (null la)) "no SourceNote symbol rows (need -g session)"
          ok3 <- req ctx "line-shift-invariance" (length la == length lb) "symbol row count changed across shift"
          ok4 <- req ctx "line-shift-invariance"
            (length la == length lb && all (== delta) (zipWith (-) lb la))
            "SrcSpan lines did not shift by expected delta"
          let ca = sort (map symCol1 (shSymbols fa))
              cb = sort (map symCol1 (shSymbols fb))
          ok5 <- req ctx "line-shift-invariance" (ca == cb) "columns changed across pure line shift"
          if ok1 && ok2 && ok3 && ok4 && ok5
            then do
              putStrLn ("  H_sem(f): " ++ hash256Hex (shSem fa))
              putStrLn ("  lines A: " ++ show la ++ " B: " ++ show lb)
              return True
            else return False
        _ -> failAt ctx "line-shift-invariance" "member SCC not found"
      _ -> failAt ctx "line-shift-invariance" "module not found"

-- ------------------------------------------------------------ test 3: mutual recursion order + WL symmetry

testMutual :: Ctx -> IO Bool
testMutual ctx = do
  let src = ctxWork ctx </> "mutual"
  createDirectoryIfMissing True src
  writeFile (src </> "RecA.hs") recA
  writeFile (src </> "RecB.hs") recB
  writeFile (src </> "SymA.hs") symA
  writeFile (src </> "SymB.hs") symB
  r <- hashFiles src []
    [src </> "RecA.hs", src </> "RecB.hs", src </> "SymA.hs", src </> "SymB.hs"]
  case r of
    Left e -> failAt ctx "mutual-recursion-order" ("desugar failed: " ++ e)
    Right mhs -> case (findModule mhs "RecA", findModule mhs "RecB", findModule mhs "SymA", findModule mhs "SymB") of
      (Just ra, Just rb, Just sa, Just sb) ->
        case (sccOf ra "evenN", sccOf rb "evenN", sccOf sa "ping", sccOf sb "ping") of
          (Just ea, Just eb, Just pa, Just pb) -> do
            ok1 <- req ctx "mutual-recursion-order" (shSem ea == shSem eb) "evenN/oddN H_sem differs across declaration order"
            ok2 <- req ctx "mutual-recursion-order"
              (slotOf ea "evenN" == slotOf eb "evenN" && slotOf ea "oddN" == slotOf eb "oddN")
              "evenN/oddN projIdx differs across declaration order"
            ok3 <- req ctx "mutual-recursion-order" (shSem pa == shSem pb) "ping/pong H_sem differs across declaration order (WL tie-break)"
            if ok1 && ok2 && ok3
              then do
                putStrLn ("  H_sem(evenN/oddN): " ++ hash256Hex (shSem ea))
                putStrLn ("  H_sem(ping/pong): " ++ hash256Hex (shSem pa))
                return True
              else return False
          _ -> failAt ctx "mutual-recursion-order" "member SCC not found"
      _ -> failAt ctx "mutual-recursion-order" "module not found"

-- ------------------------------------------------------------ test 4: nominal tags

testNominal :: Ctx -> IO Bool
testNominal ctx = do
  let src = ctxWork ctx </> "nominal"
  createDirectoryIfMissing True src
  writeFile (src </> "TagA.hs") tagA
  writeFile (src </> "TagB.hs") tagB
  let files = [src </> "TagA.hs", src </> "TagB.hs"]
  rPlain <- hashFiles src [] files
  case rPlain of
    Left e -> failAt ctx "nominal-boundary" ("plain desugar failed: " ++ e)
    Right mhs -> case (findModule mhs "TagA", findModule mhs "TagB") of
      (Just ta, Just tb) -> case (tySccOf ta "Usd", tySccOf tb "Eur", sccOf ta "useUsd", sccOf tb "useEur") of
        (Just ua, Just eb, Just va, Just vb) -> do
          ok1 <- req ctx "nominal-boundary" (thAdt ua == thAdt eb) "newtype H_adt differs without NominalTag lock"
          ok2 <- req ctx "nominal-boundary" (shSem va == shSem vb) "user H_sem differs without NominalTag lock"
          if not (ok1 && ok2)
            then return False
            else checkTagged files
        _ -> failAt ctx "nominal-boundary" "plain member not found"
      _ -> failAt ctx "nominal-boundary" "plain module not found"
  where
    checkTagged files = do
      rTag <- nominalFiles (ctxWork ctx </> "nominal") ["TagA.Usd", "TagB.Eur"] files
      case rTag of
        Left e -> failAt ctx "nominal-boundary" ("tagged desugar failed: " ++ e)
        Right mhs -> case (findModule mhs "TagA", findModule mhs "TagB") of
          (Just ta, Just tb) -> case (tySccOf ta "Usd", tySccOf tb "Eur", sccOf ta "useUsd", sccOf tb "useEur") of
            (Just ua, Just eb, Just va, Just vb) -> do
              ok3 <- req ctx "nominal-boundary" (thAdt ua /= thAdt eb) "newtype H_adt equal under NominalTag lock"
              ok4 <- req ctx "nominal-boundary" (shSem va /= shSem vb) "user H_sem equal under NominalTag lock"
              if ok3 && ok4
                then do
                  putStrLn ("  tagged Usd H_adt: " ++ hash256Hex (thAdt ua))
                  putStrLn ("  tagged Eur H_adt: " ++ hash256Hex (thAdt eb))
                  return True
                else return False
            _ -> failAt ctx "nominal-boundary" "tagged member not found"
          _ -> failAt ctx "nominal-boundary" "tagged module not found"

-- ------------------------------------------------------------ tests 5+6: zero-cascade + selective cone

testCascade :: Ctx -> IO Bool
testCascade ctx = do
  let src = ctxWork ctx </> "pkg"
      cache = ctxWork ctx </> "cache-pkg"
      files = [src </> "ModA.hs", src </> "ModB.hs", src </> "ModC.hs"]
      cfg = graphCfg src cache
  createDirectoryIfMissing True src
  writeFile (src </> "ModA.hs") modAv1
  writeFile (src </> "ModB.hs") modB
  writeFile (src </> "ModC.hs") modC
  r1 <- compilePackageGraph cfg files
  case r1 of
    Left e -> failAt ctx "zero-cascade" ("run1 failed: " ++ e)
    Right res1 -> do
      -- Fresh cache: every logical SCC must miss (desugarer aux
      -- bindings such as $trModule/$dNum are not counted exactly).
      okBase <- req ctx "zero-cascade"
        (isMiss res1 "ModA" "usedHelper"
          && isMiss res1 "ModA" "unusedSibling"
          && isMiss res1 "ModB" "bUsesHelper"
          && isMiss res1 "ModB" "bLocal"
          && isMiss res1 "ModC" "cTop")
        "run1 logical SCCs were not all misses on a fresh cache"
      if not okBase
        then return False
        else do
          entry1 <- case projOf res1 "ModC" "cTop" of
            Nothing -> do
              _ <- failAt ctx "zero-cascade" "run1 ModC.cTop outcome missing"
              return Nothing
            Just (h1, p1) -> readEntryDisk cache h1 p1
          case entry1 of
            Nothing -> failAt ctx "zero-cascade" "run1 ModC.cTop entry missing on disk"
            Just (e1, _) -> checkUnrelated ctx res1 e1 files cfg

checkUnrelated
  :: Ctx -> PackageGraphResult -> SemSummaryEntry -> [FilePath] -> DriverConfig -> IO Bool
checkUnrelated ctx res1 e1 files cfg = do
  let src = ctxWork ctx </> "pkg"
      cache = ctxWork ctx </> "cache-pkg"
  -- Mutate ONLY the unused sibling; downstream must not recompile.
  writeFile (src </> "ModA.hs") modAv2
  r2 <- compilePackageGraph cfg files
  case r2 of
    Left e -> failAt ctx "zero-cascade" ("run2 failed: " ++ e)
    Right res2 -> do
      let re2 = recompiledSccs res2
          names = [(soModule o, soMembers o) | o <- re2]
      ok1 <- req ctx "zero-cascade"
        (length re2 == 1 && names == [("ModA", ["unusedSibling"])])
        ("run2 expected exactly [ModA.unusedSibling] recompiled, got " ++ show names)
      ok2 <- req ctx "zero-cascade" (isCached res2 "ModA" "usedHelper") "ModA.usedHelper recompiled without cause"
      ok3 <- req ctx "zero-cascade" (isCached res2 "ModB" "bUsesHelper") "ModB.bUsesHelper cascaded without cause"
      ok4 <- req ctx "zero-cascade" (isCached res2 "ModB" "bLocal") "ModB.bLocal cascaded without cause"
      ok5 <- req ctx "zero-cascade" (isCached res2 "ModC" "cTop") "ModC.cTop cascaded without cause"
      okHash <- case (projOf res1 "ModC" "cTop", projOf res2 "ModC" "cTop") of
        (Just (h1, p1), Just (h2, p2)) ->
          req ctx "zero-cascade" (h1 == h2 && p1 == p2) "ModC.cTop (H_sem, projIdx) changed without cause"
        _ -> failAt ctx "zero-cascade" "ModC.cTop outcome missing in run1/run2"
      okDisk <- case projOf res2 "ModC" "cTop" of
        Nothing -> failAt ctx "zero-cascade" "run2 ModC.cTop outcome missing"
        Just (h2, p2) -> do
          m <- readEntryDisk cache h2 p2
          case m of
            Nothing -> failAt ctx "zero-cascade" "ModC.cTop entry missing on disk after run2"
            Just (e2, _) -> do
              a <- req ctx "zero-cascade" (semReceipts e2 == semReceipts e1) "ModC PropertyReceipt lost across no-op run"
              b <- req ctx "zero-cascade" (semFacts e2 == semFacts e1) "ModC OptFacts changed across no-op run"
              c <- req ctx "zero-cascade" (semUnfolding e2 == semUnfolding e1) "ModC unfolding changed across no-op run"
              d <- req ctx "zero-cascade" (not (null (semReceipts e2))) "ModC has no PropertyReceipt at all"
              return (a && b && c && d)
      vrf <- case projOf res2 "ModC" "cTop" of
        Nothing -> failAt ctx "zero-cascade" "run2 ModC.cTop outcome missing for verify"
        Just (h2, p2) -> do
          v <- verifyReceipt cache (hash256Hex h2) p2
          case v of
            Left e -> failAt ctx "zero-cascade" ("verifyReceipt failed: " ++ e)
            Right e -> req ctx "zero-cascade" (semReceipts e == semReceipts e1) "verifyReceipt receipts differ"
      if ok1 && ok2 && ok3 && ok4 && ok5 && okHash && okDisk && vrf
        then do
          putStrLn ("  run2 recompiled: " ++ show names ++ " (0 downstream)")
          return True
        else return False

-- | Mutate the USED helper: its transitive callers must recompile while
-- unrelated SCCs still hit. Self-contained: rebuilds the v1/v2 states
-- first so the cone assertion never depends on an earlier check.
testCone :: Ctx -> IO Bool
testCone ctx = do
  let src = ctxWork ctx </> "pkg"
      cache = ctxWork ctx </> "cache-pkg"
      files = [src </> "ModA.hs", src </> "ModB.hs", src </> "ModC.hs"]
      cfg = graphCfg src cache
  createDirectoryIfMissing True src
  writeFile (src </> "ModA.hs") modAv1
  writeFile (src </> "ModB.hs") modB
  writeFile (src </> "ModC.hs") modC
  w1 <- compilePackageGraph cfg files
  case w1 of
    Left e -> failAt ctx "selective-cone-invalidation" ("warm run1 failed: " ++ e)
    Right _ -> do
      writeFile (src </> "ModA.hs") modAv2
      w2 <- compilePackageGraph cfg files
      case w2 of
        Left e -> failAt ctx "selective-cone-invalidation" ("warm run2 failed: " ++ e)
        Right _ -> do
          writeFile (src </> "ModA.hs") modAv3
          checkConeRun ctx files cfg

checkConeRun :: Ctx -> [FilePath] -> DriverConfig -> IO Bool
checkConeRun ctx files cfg = do
  r3 <- compilePackageGraph cfg files
  case r3 of
    Left e -> failAt ctx "selective-cone-invalidation" ("run3 failed: " ++ e)
    Right res3 -> do
      ok1 <- req ctx "selective-cone-invalidation" (isMiss res3 "ModA" "usedHelper") "ModA.usedHelper did not recompile after edit"
      ok2 <- req ctx "selective-cone-invalidation" (isMiss res3 "ModB" "bUsesHelper") "ModB.bUsesHelper did not follow its dependency"
      ok3 <- req ctx "selective-cone-invalidation" (isMiss res3 "ModC" "cTop") "ModC.cTop did not follow its transitive dependency"
      ok4 <- req ctx "selective-cone-invalidation" (isCached res3 "ModB" "bLocal") "unrelated ModB.bLocal recompiled"
      ok5 <- req ctx "selective-cone-invalidation" (isCached res3 "ModA" "unusedSibling") "unrelated ModA.unusedSibling recompiled"
      let n = length (recompiledSccs res3)
      ok6 <- req ctx "selective-cone-invalidation" (n == 3)
        ("run3 expected exactly 3 recompiled SCCs, got " ++ show n)
      if ok1 && ok2 && ok3 && ok4 && ok5 && ok6
        then do
          putStrLn "  run3 recompiled the used-helper cone only (3 SCCs)"
          return True
        else return False

-- ------------------------------------------------------------ test 7: disk round-trip

testDiskRoundTrip :: Ctx -> IO Bool
testDiskRoundTrip ctx = do
  let src = ctxWork ctx </> "solo"
      cache = ctxWork ctx </> "cache-solo"
  createDirectoryIfMissing True src
  writeFile (src </> "Solo.hs") soloMod
  r <- compilePackageGraph (graphCfg src cache) [src </> "Solo.hs"]
  case r of
    Left e -> failAt ctx "disk-round-trip" ("graph failed: " ++ e)
    Right res -> case projOf res "Solo" "solo" of
      Nothing -> failAt ctx "disk-round-trip" "Solo.solo outcome missing"
      Just (h, p) -> do
        m1 <- readEntryDisk cache h p
        case m1 of
          Nothing -> failAt ctx "disk-round-trip" "entry missing on disk after write"
          Just (e1, syms1) -> do
            fresh <- newCoreSemCache (Just cache) defaultMaxEntries defaultMaxBytes
            hit <- lookupSemCache fresh h p
            syms <- lookupSemSymbols fresh h p
            ok1 <- req ctx "disk-round-trip" (hit == Just e1) "fresh-load lookup missed"
            ok2 <- req ctx "disk-round-trip" (syms == Just syms1) "symbol sidecar differs after reload"
            if ok1 && ok2
              then do
                putStrLn ("  round-trip H_sem: " ++ hash256Hex h ++ " proj " ++ show p)
                return True
              else return False

-- ------------------------------------------------------------ test 9: hook verification

-- | The lowering\/receipt hook fires exactly once per cache miss with
-- the outcome's own @(module, occ, H_sem, projIdx)@, stays silent on a
-- full-hit rerun, and its receipts\/link are stored in the entry.
testHook :: Ctx -> IO Bool
testHook ctx = do
  let name = "hook-verification"
      src = ctxWork ctx </> "hook"
      cache = ctxWork ctx </> "cache-hook"
  createDirectoryIfMissing True src
  writeFile (src </> "HookM.hs") hookMod
  case hash256FromBytes (BS.replicate 32 0xAB) of
    Left e -> failAt ctx name ("link hash literal rejected: " ++ e)
    Right link -> do
      callsRef <- newIORef ([] :: [(String, String, Hash256, Int)])
      let hook m o h p = do
            modifyIORef' callsRef ((m, o, h, p) :)
            return (Just link, [PropertyReceipt "hook-prop" 11 50 True])
          cfg = (graphCfg src cache) { dcHook = Just hook }
      r1 <- compilePackageGraph cfg [src </> "HookM.hs"]
      case r1 of
        Left e -> failAt ctx name ("run1 failed: " ++ e)
        Right res1 -> do
          calls1 <- readIORef callsRef
          let outs = [o | o <- pgrOutcomes res1, soModule o == "HookM"]
              want = [(soModule o, occ, soSem o, p) | o <- outs, (occ, p) <- soSlots o]
          ok1 <- req ctx name (length calls1 == length want && all (`elem` calls1) want)
            ("run1 hook calls differ: got " ++ show (length calls1) ++ ", want " ++ show (length want))
          ok2 <- req ctx name (not (null outs) && all (not . soCached) outs)
            "run1 outcomes unexpectedly cached"
          mDisk <- case projOf res1 "HookM" "hookFn" of
            Nothing -> return Nothing
            Just (h, p) -> readEntryDisk cache h p
          ok3 <- case mDisk of
            Nothing -> failAt ctx name "hookFn entry missing on disk after run1"
            Just (e1, _) -> do
              a <- req ctx name (semReceipts e1 == [PropertyReceipt "hook-prop" 11 50 True])
                "hook receipts not stored in entry"
              b <- req ctx name (semMstg e1 == Just link)
                "hook H_mstg link not stored in entry"
              return (a && b)
          writeIORef callsRef []
          r2 <- compilePackageGraph cfg [src </> "HookM.hs"]
          case r2 of
            Left e -> failAt ctx name ("run2 failed: " ++ e)
            Right res2 -> do
              calls2 <- readIORef callsRef
              c <- req ctx name (null calls2)
                ("run2 hook fired " ++ show (length calls2) ++ "x on a full hit")
              d <- req ctx name (null (recompiledSccs res2))
                "run2 recompiled on identical input"
              if ok1 && ok2 && ok3 && c && d
                then do
                  putStrLn ("  hook fired " ++ show (length want) ++ "x on miss, 0x on hit")
                  return True
                else return False

-- ------------------------------------------------------------ test 10: JSON triad

-- | Byte-exact golden encoding of 'goldenEntry' (hand-written: every
-- hex digit is fixed by the chosen input bytes, so encoder drift or a
-- field-order change fails loudly here rather than downstream).
goldenJsonString :: String
goldenJsonString =
  "{\"semHash\":\"000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f\""
  ++ ",\"projIdx\":3,\"arity\":2,\"isWhnf\":true,\"oneShotArgs\":[],\"strictArgs\":[0]"
  ++ ",\"cprTag\":null,\"inlineSize\":17,\"unfolding\":\"010203\""
  ++ ",\"mstg\":\"abababababababababababababababababababababababababababababababab\""
  ++ ",\"receipts\":[{\"propertyId\":\"prop-a\",\"seed\":7,\"numTests\":100,\"passed\":true}]}"

-- | ASCII bytes of a JSON literal (the golden is pure ASCII by construction).
strBytes :: String -> BS.ByteString
strBytes = BS.pack . map (fromIntegral . ord)

-- | Replace the first occurrence of a needle (total: no match returns input).
splice :: String -> String -> String -> String
splice needle repl = go
  where
    go [] = []
    go s@(c : cs)
      | needle `isPrefixOf` s = repl ++ drop (length needle) s
      | otherwise = c : go cs

-- | @INV-QUAL-007@ triad for the entry\/symbol JSON layer: golden
-- regression literals, valid boundary inputs (@+@) and corrupt-input
-- refusals (@-@) with zero tolerated crashes or silent accepts.
testJson :: Ctx -> IO Bool
testJson ctx = do
  let name = "json-roundtrip-refusal"
  case (hash256FromBytes (BS.pack ([0 .. 31] :: [Word8])), hash256FromBytes (BS.replicate 32 0xAB)) of
    (Right hSem, Right hMstg) -> do
      let entry = SemSummaryEntry
            { semHash = hSem
            , semProjIdx = 3
            , semFacts = SemOptFacts 2 True [] [0] Nothing 17
            , semUnfolding = BS.pack ([1, 2, 3] :: [Word8])
            , semMstg = Just hMstg
            , semReceipts = [PropertyReceipt "prop-a" 7 100 True]
            }
      testJsonBody ctx name hSem entry
    (Left e, Right _) -> failAt ctx name ("golden sem hash literal rejected: " ++ e)
    (Right _, Left e) -> failAt ctx name ("golden mstg hash literal rejected: " ++ e)
    (Left e1, Left e2) ->
      failAt ctx name ("golden hash literals rejected: " ++ e1 ++ " / " ++ e2)

-- | Body of 'testJson' once the golden hash literals check out.
testJsonBody :: Ctx -> String -> Hash256 -> SemSummaryEntry -> IO Bool
testJsonBody ctx name hSem entry = do
  let golden = strBytes goldenJsonString
  okEncode <- req ctx name (encodeEntryJSON entry == golden)
    "golden entry encoding drifted"
  okDecode <- req ctx name (decodeEntryJSON golden == Right entry)
    "golden literal rejected by the parser"
  okRound <- req ctx name (decodeEntryJSON (encodeEntryJSON entry) == Right entry)
    "encode/decode round-trip broke"
  let emptyEntry = SemSummaryEntry
        { semHash = hSem
        , semProjIdx = 0
        , semFacts = SemOptFacts 0 False [] [] Nothing 0
        , semUnfolding = BS.empty
        , semMstg = Nothing
        , semReceipts = []
        }
  okEmpty <- req ctx name (decodeEntryJSON (encodeEntryJSON emptyEntry) == Right emptyEntry)
    "empty boundary entry rejected"
  let symPlain = SymbolEntry 987 "unit-u" "ModM" "occ" "V" "File.hs" 1 2 3 4 hSem 0
      symWide = SymbolEntry 988 "unit-u" "ModM" "caf\xE9" "V" "File.hs" 1000000 2000000 1000001 2000001 hSem 1
      syms = [symPlain, symWide]
  okSyms <- req ctx name (decodeSymbolsJSON (encodeSymbolsJSON syms) == Right syms)
    "symbol sidecar round-trip broke"
  okSymEmpty <- req ctx name (decodeSymbolsJSON (strBytes "[]") == Right [])
    "empty symbol array rejected"
  let bad =
        [ ("truncated", BS.take (BS.length golden - 10) golden)
        , ("empty", BS.empty)
        , ("proj-string", strBytes (splice "\"projIdx\":3" "\"projIdx\":\"3\"" goldenJsonString))
        , ("short-hash", strBytes (splice "0001020304050607" "000102030405060" goldenJsonString))
        , ("bad-unfold-hex", strBytes (splice "\"unfolding\":\"010203\"" "\"unfolding\":\"01020z\"" goldenJsonString))
        , ("mstg-number", strBytes (splice "\"mstg\":\"ab" "\"mstg\":42" goldenJsonString))
        , ("receipts-object", strBytes (splice "\"receipts\":[" "\"receipts\":{" goldenJsonString))
        , ("trailing-garbage", golden `BS.append` strBytes "}")
        ]
  badOk <- mapM (refusesEntry ctx name) bad
  let symBad =
        strBytes
          ("[{\"costCenterId\":\"x\",\"unit\":\"u\",\"module\":\"M\",\"occ\":\"o\",\"ns\":\"V\""
          ++ ",\"file\":\"F\",\"line1\":1,\"col1\":1,\"line2\":2,\"col2\":2"
          ++ ",\"sem\":\"0000000000000000000000000000000000000000000000000000000000000000\""
          ++ ",\"proj\":0}]")
  okSymBad <- req ctx name (isLeftStr (decodeSymbolsJSON symBad)) "costCenterId string accepted"
  okSymTrunc <- req ctx name (isLeftStr (decodeSymbolsJSON (BS.take 20 (encodeSymbolsJSON syms))))
    "truncated symbol array accepted"
  diskOk <- jsonDiskRefusal ctx name hSem entry
  let good = and (okEncode : okDecode : okRound : okEmpty : okSyms : okSymEmpty : okSymBad : okSymTrunc : diskOk : badOk)
  when good (putStrLn "  golden pinned, 8 corrupt entries + 2 corrupt symbol shapes refused")
  return good

-- | One corrupt entry shape must decode to 'Left' (never crash, never accept).
refusesEntry :: Ctx -> String -> (String, BS.ByteString) -> IO Bool
refusesEntry ctx name (label, bytes) =
  req ctx name (isLeftStr (decodeEntryJSON bytes)) ("corrupt entry accepted: " ++ label)

-- | 'Left' probe for 'Either String' (the linter bans 'fromJust'-style partials,
-- so destructure explicitly).
isLeftStr :: Either String a -> Bool
isLeftStr (Left _) = True
isLeftStr (Right _) = False

-- | Corrupt bytes on disk fail closed: garbage at the entry path reads
-- as 'Nothing', and a corrupt symbol sidecar still loads the entry
-- with @[]@ symbols (documented best-effort sidecar behavior).
jsonDiskRefusal :: Ctx -> String -> Hash256 -> SemSummaryEntry -> IO Bool
jsonDiskRefusal ctx name hSem entry = do
  let dir = ctxWork ctx </> "cache-json"
      epath = semEntryPath dir hSem 3
      spath = semSymPath dir hSem 3
  createDirectoryIfMissing True (takeDirectory epath)
  BS.writeFile epath (strBytes "not json at all {{{")
  mGarbage <- readEntryDisk dir hSem 3
  okGarbage <- req ctx name (mGarbage == Nothing) "garbage entry file loaded"
  BS.writeFile epath (encodeEntryJSON entry)
  BS.writeFile spath (strBytes "[{\"oops\"}]")
  mSidecar <- readEntryDisk dir hSem 3
  okSidecar <- case mSidecar of
    Just (e1, []) -> req ctx name (e1 == entry) "entry differs under corrupt sidecar"
    Just (_, leaked) ->
      failAt ctx name ("corrupt symbol sidecar leaked " ++ show (length leaked) ++ " rows")
    Nothing -> failAt ctx name "corrupt symbol sidecar refused the entry"
  return (okGarbage && okSidecar)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  base <- getTemporaryDirectory
  stamp <- getMonotonicTimeNSec
  let work = base </> ("coresem-hasher-check-" ++ show stamp)
  createDirectoryIfMissing True work
  failsRef <- newIORef (0 :: Int)
  let ctx = Ctx { ctxFails = failsRef, ctxWork = work }
  runCheck ctx "alpha-equivalence" (testAlpha ctx)
  runCheck ctx "alpha-cache-hit-latency" (testLatency ctx)
  runCheck ctx "line-shift-invariance" (testShift ctx)
  runCheck ctx "mutual-recursion-order" (testMutual ctx)
  runCheck ctx "nominal-boundary" (testNominal ctx)
  runCheck ctx "zero-cascade" (testCascade ctx)
  runCheck ctx "selective-cone-invalidation" (testCone ctx)
  runCheck ctx "disk-round-trip" (testDiskRoundTrip ctx)
  runCheck ctx "hook-verification" (testHook ctx)
  runCheck ctx "json-roundtrip-refusal" (testJson ctx)
  n <- readIORef failsRef
  putStrLn ("coresem-hasher-check: " ++ show (10 - n) ++ "/10 checks passed")
  when (n > 0) $ do
    hPutStrLn stderr ("coresem-hasher-check: " ++ show n ++ " check(s) FAILED")
    exitFailure
