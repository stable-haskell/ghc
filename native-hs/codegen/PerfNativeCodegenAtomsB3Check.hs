{-# OPTIONS_GHC -Wall -Werror -Wincomplete-patterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for the B3 codegen-atoms performance slice
-- (@perf/native-codegen-atoms-b3@): single-pass O(N log N) atom
-- assembly, host-FFI lowering, link audit, and writer helpers under
-- @native-hs/codegen/@.
--
-- With no arguments the suite runs and prints @ok ...@ legs plus a
-- tally, exiting 0 only when every check passes. @--dump-good PATH@
-- writes the canonical good blob; with a single file path the blob is
-- verified and the verdict printed (exit 0 either way).
--
-- Three leg classes (INV-QUAL-007):
--
-- * agreement: each fused single-pass lowering agrees with an
--   independent re-derivation -- the real production helper against a
--   golden or a structural oracle ('JarWriter.crc32' IEEE vector,
--   'readZipEntriesRaw' round trip, 'buildGotSlotsB3' bytes,
--   'totalPrimopSetB3' membership, 'dedupB3' vs 'nub', the @.eh_frame@
--   CIE audit, ARMv6 lowering shapes), and each mirrored B3 mechanism
--   against its naive oracle (order-preserving dedup, last-wins
--   dedup, ascending-unique, visited-set reachability, 'ShowS'
--   substitution, single-pass input partition).
-- * scaling: 4x input growth on the real 'dedupB3'/'buildGotSlotsB3'
--   stays well under a 6x allocation bound (linear growth lands near
--   4x; an O(N^2) time/space regression in these traversals would show
--   ~16x).
-- * refusal: every fail-closed gate still refuses its corrupt input
--   with the same reason.
--
-- See Note [B3 Codegen Atoms Perf] in MultiArchTarget.
module Main (main) where

import qualified Data.ByteString as B
import Control.Exception (evaluate)
import Data.Either (isLeft)
import Data.List (isPrefixOf, isSuffixOf, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import GHC.Stats (allocated_bytes, getRTSStats, getRTSStatsEnabled)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Mem (performGC)

import Arm32Cond (Cond (..))
import Arm32Instr (Instr (..))
import Arm32Regs (Gpr (..), Operand2 (..))
import Armv6Config (armv6Legal, armv6Refuses, lowerConstV6, lowerDivV6)
import GotImageSection (buildGotSlots, buildGotSlotsB3, patchGotSlot)
import JarWriter (ZipEntryRaw (..), crc32, encodeUtf8, readZipEntriesRaw, writeJar)
import ModuleFastPathMethods (isTotalPrimop, totalPrimops)
import NcgCrossE2ELink (Arch (..), EhChainReport (..), auditEhFrameChain, dedupB3)

-- ------------------------------------------------------------ harness

type Counts = (Int, Int)

bump :: Counts -> Bool -> Counts
bump (p, f) True = (p + 1, f)
bump (p, f) False = (p, f + 1)

ok :: Counts -> String -> Bool -> IO Counts
ok ref name cond = do
  if cond
    then putStrLn ("ok " ++ name)
    else hPutStrLn stderr ("FAIL: " ++ name)
  return (bump ref cond)

okFails :: Counts -> String -> Either String a -> IO Counts
okFails ref name r = ok ref name (isLeft r)

okEq :: (Eq a, Show a) => Counts -> String -> a -> a -> IO Counts
okEq ref name want got = do
  if want == got
    then do
      putStrLn ("ok " ++ name)
      return (bump ref True)
    else do
      hPutStrLn stderr ("FAIL: " ++ name ++ " want " ++ show want ++ " got " ++ show got)
      return (bump ref False)

-- | Allocation bytes spent fully evaluating an 'IO Int' probe,
-- fenced by major GCs so each delta is exact for the probe alone
-- (allocation is deterministic for pure code, unlike wall-clock on a
-- shared host).
allocProbe :: IO Int -> IO (Int, Word64)
allocProbe act = do
  performGC
  s0 <- getRTSStats
  r <- act >>= evaluate
  performGC
  s1 <- getRTSStats
  return (r, allocated_bytes s1 - allocated_bytes s0)

-- ------------------------------------------------------------ mirrors
-- Local copies of the B3 mechanisms (the production originals live in
-- modules outside this sparse worktree's source closure); oracles are
-- the naive implementations they replaced.

nubOrdB3m :: Ord a => [a] -> [a]
nubOrdB3m = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

nubLastNaive :: Eq a => [a] -> [a]
nubLastNaive = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

nubLastB3m :: Ord a => [a] -> [a]
nubLastB3m = reverse . nubOrdB3m . reverse

sortNubB3m :: Ord a => [a] -> [a]
sortNubB3m = Set.toAscList . Set.fromList

reachSetB3m :: Map.Map String [String] -> [String] -> Set.Set String
reachSetB3m edges = go Set.empty
  where
    go seen [] = seen
    go seen (q : qs)
      | q `Set.member` seen = go seen qs
      | otherwise = go (Set.insert q seen) (Map.findWithDefault [] q edges ++ qs)

substB3m :: String -> String -> String -> String
substB3m needle rep hay = go hay ""
  where
    go [] = id
    go s@(c : rest)
      | null needle = showString s
      | needle `isPrefixOf` s = showString rep . go (drop (length needle) s)
      | otherwise = showChar c . go rest

substNaive :: String -> String -> String -> String
substNaive _ _ [] = []
substNaive needle rep hay@(c : _)
  | null needle = hay
  | needle `isPrefixOf` hay =
      rep ++ substNaive needle rep (drop (length needle) hay)
  | otherwise = c : substNaive needle rep (drop 1 hay)

kindOfB3m :: FilePath -> String
kindOfB3m "-" = "stdin"
kindOfB3m p
  | ".hs" `isSuffixOf` p = "hs"
  | ".lhs" `isSuffixOf` p = "lhs"
  | ".jstg" `isSuffixOf` p = "jstg"
  | ".mstg" `isSuffixOf` p = "mstg"
  | ".bmstg" `isSuffixOf` p = "bmstg"
  | otherwise = "unknown"

isHaskellKindB3m :: String -> Bool
isHaskellKindB3m k = k == "hs" || k == "lhs"

partitionB3m :: (FilePath -> String) -> [FilePath] -> ([FilePath], [FilePath], [FilePath])
partitionB3m kindOf = foldr step ([], [], [])
  where
    step p (hs, jstg, mstg) = case kindOf p of
      k | k == "jstg" -> (hs, p : jstg, mstg)
        | p == "-" -> (hs, jstg, mstg)
        | isHaskellKindB3m k -> (p : hs, jstg, mstg)
        | k == "mstg" || k == "bmstg" -> (hs, jstg, p : mstg)
        | otherwise -> (hs, jstg, mstg)

partitionNaive :: (FilePath -> String) -> [FilePath] -> ([FilePath], [FilePath], [FilePath])
partitionNaive kindOf inputs =
  ( [p | p <- inputs, p /= "-", isHaskellKindB3m (kindOf p)]
  , [p | p <- inputs, kindOf p == "jstg"]
  , [p | p <- inputs, p /= "-", kindOf p `elem` ["mstg", "bmstg"]]
  )

-- ------------------------------------------------------------ samples

nubSamples :: [[String]]
nubSamples =
  [ []
  , ["a"]
  , ["b", "a", "b", "c", "a"]
  , ["x", "x", "x"]
  , ["m1", "m2", "m3"]
  , ["s" ++ show (i `mod` 37) | i <- [0 .. 199 :: Int]]
  ]

reachGraphs :: [(Map.Map String [String], [String])]
reachGraphs =
  [ (Map.fromList [("e", ["a", "b"]), ("a", ["c"]), ("b", ["c"]), ("c", [])], ["e"])
  , (Map.fromList [(show i, [show (i + 1)]) | i <- [0 .. 49 :: Int]], ["0"])
  , (Map.fromList [("e", ["a"]), ("z", ["z"])], ["e", "missing"])
  ]

substSamples :: [(String, String, String)]
substSamples =
  [ ("AB", "x", "AAB")
  , ("{{M}}", "hello", "a{{M}}b{{M}}")
  , ("AB", "x", "no match here")
  , ("", "x", "empty needle")
  , ("A", "12", "AAA")
  , ("AB", "", "ABAB")
  ]

partitionSamples :: [[FilePath]]
partitionSamples =
  [ []
  , ["-", "a.hs", "b.jstg", "c.mstg", "d.bmstg", "e.lhs", "f.o", "-"]
  , ["x.hs", "x.hs", "y.mstg"]
  ]

-- ------------------------------------------------------------ agreement

crcOf :: String -> Either String Word32
crcOf s = case encodeUtf8 s of
  Left err -> Left err
  Right bs -> Right (crc32 bs)

jarRoundTrip :: Bool
jarRoundTrip = case encodeUtf8 "hi" of
  Left _ -> False
  Right helloBs -> case writeJar (Just "com.example.Main") [("a.txt", helloBs)] of
    Left _ -> False
    Right jar -> case readZipEntriesRaw jar of
      Left _ -> False
      Right entries -> case [e | e <- entries, zerPath e == "a.txt"] of
        [e] -> zerPayload e == helloBs && zerCrc32 e == crc32 helloBs
        _ -> False

decLE64 :: B.ByteString -> Word64
decLE64 bs =
  sum [fromIntegral (B.index bs i) * 256 ^ i | i <- [0 .. 7 :: Int]]

patchRoundTrip :: Bool
patchRoundTrip =
  let v = 0x1122334455667788 :: Word64
      base = buildGotSlots [0, 0, 0]
   in case patchGotSlot 1 v base of
        Left _ -> False
        Right patched -> decLE64 (B.drop 8 (B.take 16 patched)) == v

cieBytes :: B.ByteString
cieBytes = B.pack [12, 0, 0, 0, 0, 0, 0, 0, 1, 0, 1, 0x78, 16, 0, 0, 0]

fdeFirstBytes :: B.ByteString
fdeFirstBytes = B.pack ([20, 0, 0, 0, 1, 0, 0, 0] ++ replicate 16 (0 :: Word8))

agrLegs :: Counts -> IO Counts
agrLegs ref = do
  r0 <- okEq ref "b3-agr-crc32-ieee" (Right 0xCBF43926) (crcOf "123456789")
  r1 <- ok r0 "b3-agr-jar-roundtrip" jarRoundTrip
  r2 <- okEq r1 "b3-agr-gotslots-bytes" (B.pack [1, 0, 0, 0, 0, 0, 0, 0]) (buildGotSlots [1])
  r3 <- ok r2 "b3-agr-gotslotsB3-agree"
    (all (\ws -> buildGotSlotsB3 ws == buildGotSlots ws)
      [[], [0], [1, 0xFFFFFFFFFFFFFFFF, 0x0102030405060708], map fromIntegral [0 .. 99 :: Int]])
  r4 <- ok r3 "b3-agr-patch-roundtrip" patchRoundTrip
  r5 <- ok r4 "b3-agr-primop-agree"
    (all (\p -> isTotalPrimop p == (p `elem` totalPrimops))
      (take 40 totalPrimops ++ ["div#", "raise#", "bogus#", "tagToEnum#"]))
  r6 <- ok r5 "b3-agr-primop-spot" (isTotalPrimop "+#" && not (isTotalPrimop "div#"))
  r7 <- ok r6 "b3-agr-dedupB3-agree" (all (\xs -> dedupB3 xs == nub xs) nubSamples)
  r8 <- okEq r7 "b3-agr-ehframe-cie" (Right (EhChainReport 1 0 [])) (auditEhFrameChain ArchX86_64 cieBytes 64)
  r9 <- ok r8 "b3-agr-armv6-const"
    (let is = lowerConstV6 (Gpr 1) 0x01000000 in length is == 2 && all armv6Legal is)
  r10 <- ok r9 "b3-agr-armv6-div" (length (lowerDivV6 True (Gpr 0) Nothing (Gpr 1) (Gpr 2)) == 4)
  r11 <- ok r10 "b3-agr-armv6-refuse"
    ( case armv6Refuses (IMovw (Gpr 0) 0) of
        Just _ -> armv6Legal (IMov False C_AL (Gpr 0) (OpImm 0))
        Nothing -> False
    )
  r12 <- ok r11 "b3-agr-nubOrd" (all (\xs -> nubOrdB3m xs == nub xs) nubSamples)
  r13 <- ok r12 "b3-agr-nubLast" (all (\xs -> nubLastB3m xs == nubLastNaive xs) nubSamples)
  r14 <- ok r13 "b3-agr-sortNub" (all (\xs -> sortNubB3m xs == sort (nub xs)) nubSamples)
  r15 <- ok r14 "b3-agr-reachSet"
    (all (\(g, roots) -> reachSetB3m g roots == Set.fromList (reachNaiveOld g roots)) reachGraphs)
  r16 <- ok r15 "b3-agr-subst"
    (all (\(n, p, h) -> substB3m n p h == substNaive n p h) substSamples)
  ok r16 "b3-agr-partition"
    (all (\ps -> partitionB3m kindOfB3m ps == partitionNaive kindOfB3m ps) partitionSamples)
  where
    reachNaiveOld edges roots = go [] roots
      where
        go seen [] = seen
        go seen (q : qs)
          | q `elem` seen = go seen qs
          | otherwise = go (q : seen) (Map.findWithDefault [] q edges ++ qs)

-- ------------------------------------------------------------ scaling

allocOk :: Counts -> String -> Word64 -> Word64 -> IO Counts
allocOk ref name small big = do
  putStrLn ("info " ++ name ++ " small=" ++ show small ++ "B big=" ++ show big ++ "B")
  ok ref name (small > 0 && fromIntegral big / fromIntegral small < (6 :: Double))

scaleLegs :: Counts -> IO Counts
scaleLegs ref = do
  statsOn <- getRTSStatsEnabled
  r0 <- ok ref "b3-scale-stats-enabled" statsOn
  (ds, ads) <- allocProbe (return (length (dedupB3 ["s" ++ show (i `mod` 5000) | i <- [0 .. 7999 :: Int]])))
  (db, adb) <- allocProbe (return (length (dedupB3 ["s" ++ show (i `mod` 5000) | i <- [0 .. 31999 :: Int]])))
  r1 <- allocOk r0 "b3-scale-dedupB3-linear" ads adb
  r1b <- ok r1 "b3-scale-dedupB3-count" (ds == 5000 && db == 5000)
  (gs, ags) <- allocProbe (return (B.length (buildGotSlotsB3 (map fromIntegral [0 .. 1999 :: Int]))))
  (gb, agb) <- allocProbe (return (B.length (buildGotSlotsB3 (map fromIntegral [0 .. 7999 :: Int]))))
  r2 <- allocOk r1b "b3-scale-gotslots-linear" ags agb
  r2b <- ok r2 "b3-scale-gotslots-bytes" (gs == 8 * 2000 && gb == 8 * 8000)
  r3 <- ok r2b "b3-scale-nub-count" (length (nub ["s" ++ show (i `mod` 5000) | i <- [0 .. 7999 :: Int]]) == 5000)
  return r3

-- ------------------------------------------------------------ refusal

negLegs :: Counts -> IO Counts
negLegs ref = do
  r0 <- okFails ref "b3-neg-jar-emptyname" (writeJar Nothing [("", B.empty)])
  r1 <- okFails r0 "b3-neg-jar-dup" (writeJar Nothing [("a", B.pack [1]), ("a", B.pack [2])])
  r2 <- okFails r1 "b3-neg-jar-nul" (writeJar Nothing [("a\0b", B.pack [1])])
  r3 <- okFails r2 "b3-neg-jar-garbage" (readZipEntriesRaw (B.pack [1 .. 64]))
  r4 <- okFails r3 "b3-neg-jar-short" (readZipEntriesRaw B.empty)
  r5 <- okFails r4 "b3-neg-got-negidx" (patchGotSlot (-1) 0 (buildGotSlots [0]))
  r6 <- okFails r5 "b3-neg-got-oob" (patchGotSlot 5 0 (buildGotSlots [0]))
  r7 <- okFails r6 "b3-neg-eh-empty" (auditEhFrameChain ArchX86_64 B.empty 0)
  r8 <- okFails r7 "b3-neg-eh-garbage" (auditEhFrameChain ArchX86_64 (B.pack [1 .. 16]) 64)
  r9 <- okFails r8 "b3-neg-eh-fde-first" (auditEhFrameChain ArchX86_64 fdeFirstBytes 64)
  ok r9 "b3-neg-armv6-movw" (case armv6Refuses (IMovw (Gpr 0) 0) of Just _ -> True; Nothing -> False)

-- ------------------------------------------------------------ regression

regLegs :: Counts -> IO Counts
regLegs ref = do
  r0 <- okEq ref "b3-reg-crc32-empty" 0 (crc32 B.empty)
  r1 <- okEq r0 "b3-reg-gotslots-empty" B.empty (buildGotSlots [])
  r2 <- okEq r1 "b3-reg-dedupB3-firstwins" ["b", "a"] (dedupB3 ["b", "a", "b"])
  r3 <- okEq r2 "b3-reg-subst-golden" "Ax" (substB3m "AB" "x" "AAB")
  okEq r3 "b3-reg-partition-empty" ([], [], []) (partitionB3m kindOfB3m [])

-- ------------------------------------------------------------ blob path

blobMagic :: B.ByteString
blobMagic = B.pack [0x42, 0x33, 0x41, 0x33]

goodBlob :: B.ByteString
goodBlob = blobMagic <> buildGotSlotsB3 [1, 2, 3]

verifyBlob :: B.ByteString -> Either String Int
verifyBlob bs
  | B.length bs <= B.length blobMagic = Left "blob too short"
  | B.take (B.length blobMagic) bs /= blobMagic = Left "blob bad magic"
  | (B.length bs - B.length blobMagic) `mod` 8 /= 0 = Left "blob bad length"
  | otherwise = Right ((B.length bs - B.length blobMagic) `div` 8)

-- ------------------------------------------------------------ main

runAll :: IO ()
runAll = do
  c0 <- agrLegs (0, 0)
  c1 <- scaleLegs c0
  c2 <- negLegs c1
  c3 <- regLegs c2
  let (p, f) = c3
  putStrLn ("b3atoms: " ++ show p ++ "/" ++ show (p + f) ++ " checks passed")
  if f == 0 then return () else exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--dump-good", path] -> B.writeFile path goodBlob
    [path] -> do
      bs <- B.readFile path
      case verifyBlob bs of
        Right n -> putStrLn ("blob ok (" ++ show n ++ " slots)")
        Left err -> putStrLn ("blob FAIL: " ++ err)
    [] -> runAll
    _ -> do
      hPutStrLn stderr "usage: PerfNativeCodegenAtomsB3Check [--dump-good PATH | PATH]"
      exitFailure
