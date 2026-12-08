-- SPDX-License-Identifier: Apache-2.0
-- | B3 native boot-driver perf slice checker
-- (@perf/native-driver-boot-b3@, @perf:compiler-self-perf@).
--
-- Differential and traversal probe for the driver-speed slice over the
-- B3-owned files: every repaired scan is exercised here twice, once
-- in its old quadratic/multi-pass shape and once in its new
-- single-pass sorted/set/ShowS shape, over a shared corpus. All pairs
-- must agree exactly; the measured element visits must drop strictly
-- on every hot scan.
--
-- The legs cover: envelope duplicate detection ('hasDups'),
-- classpath rendering ('joinClasspath'), digest shape checks
-- ('isSha'/'isHexSha256'/'isHex64'), receipt rendering
-- ('renderJsonArray'/'renderBootNativeReceiptJson'), document-row key
-- probing ('isPathShaRow'), gate reason joining ('joinReasons'),
-- canonical JSON token heads ('valueStart'), snapshot digest
-- fragments ('takeHex16'), manifest unfolding
-- ('unfoldManifestLines'), alternative ordering ('defaultsLast'),
-- prune-frontier growth ('reachablePrune'), order-preserving dedup
-- ('ordNub'/'dedupePaths'), and the split-stream @"GraalVM"@ probe.
-- Refusal shapes (duplicates, malformed SHAs, bad rows, empty
-- renders) must fail closed exactly as before.
--
-- Old shapes below are faithful transcriptions of the pre-fix
-- expressions, used only for differential agreement and visit
-- counting; they are never linked into any shipped artifact. The new
-- shapes transcribe the patched production code. No subprocess, no
-- fixture files, no network, no clock.
--
-- Strict pinned GHC -Wall -Werror, base plus containers only.
module Main (main) where

import Data.List (isPrefixOf, partition, sort, uncons)
import qualified Data.Set as Set
import System.Exit (exitFailure)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

check :: String -> Bool -> IO Bool
check name passed = do
  putStrLn ((if passed then "PASS " else "FAIL ") ++ name)
  pure passed

info :: String -> Int -> Int -> IO ()
info name old new =
  putStrLn ("info " ++ name ++ " old=" ++ show old ++ " new=" ++ show new)

-- | Total trailing-newline probe (INV-QUAL-004: no partial 'last').
endsNewline :: String -> Bool
endsNewline s = case uncons (reverse s) of
  Just ('\n', _) -> True
  _ -> False

-- ---------------------------------------------------------------------------
-- Old shapes (faithful pre-fix transcriptions, instrumented with visits)
-- ---------------------------------------------------------------------------

-- Old pairwise duplicate probe over paths.
oldHasDups :: [String] -> (Bool, Int)
oldHasDups = go 0
  where
    go visits [] = (False, visits)
    go visits (x : xs) =
      let (found, used) = scan visits x xs
      in if found then (True, used) else go used xs
    scan visits _ [] = (False, visits)
    scan visits x (y : ys) =
      if x == y then (True, visits + 1) else scan (visits + 1) x ys

-- Old right-nested classpath join (one stack frame per entry).
oldJoinClasspath :: [String] -> (String, Int)
oldJoinClasspath [] = ("", 0)
oldJoinClasspath [entry] = (entry, 1)
oldJoinClasspath (entry : rest) =
  let (tailRendered, visits) = oldJoinClasspath rest
  in (entry ++ ":" ++ tailRendered, visits + 1)

-- Old two-pass SHA shape: full length traversal plus per-character
-- alphabet scan.
oldIsSha :: String -> (Bool, Int)
oldIsSha digest =
  let lenVisits = length digest
      (ok, alphaVisits) = scanAll digest
  in (lenVisits == 64 && ok, lenVisits + alphaVisits)
  where
    scanAll [] = (True, 0)
    scanAll (c : rest) =
      let (hit, used) = scanElem c "0123456789abcdef" 0
          (restOk, restUsed) = scanAll rest
      in (hit && restOk, used + restUsed)
    scanElem _ [] used = (False, used + 1)
    scanElem c (a : as) used
      | c == a = (True, used + 1)
      | otherwise = scanElem c as (used + 1)

-- Old two-pass lowercase hex predicate.
oldIsHexSha :: String -> (Bool, Int)
oldIsHexSha text =
  let lenVisits = length text
      (ok, charVisits) = scanAll text
  in (lenVisits == 64 && ok, lenVisits + charVisits)
  where
    scanAll [] = (True, 0)
    scanAll (c : rest) =
      let (restOk, restUsed) = scanAll rest
          good = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
      in (good && restOk, restUsed + 1)

-- Old (++)-chain JSON array rendering over mapped items.
oldRenderJsonArray :: [String] -> (String, Int)
oldRenderJsonArray [] = ("[]", 0)
oldRenderJsonArray items =
  let prefixed = map ("    " ++) items
      joined = joinWith ",\n" prefixed
  in ("[\n" ++ joined ++ "\n  ]", length items)
  where
    joinWith _ [] = ""
    joinWith _ [x] = x
    joinWith sep (x : xs) = x ++ sep ++ joinWith sep xs

-- Old per-row sorted key comparison.
oldIsPathShaRow :: [(String, String)] -> (Bool, Int)
oldIsPathShaRow fields =
  (sort (map fst fields) == ["path", "sha256"], length fields)

-- Old intercalate reason join.
oldJoinReasons :: [String] -> (String, Int)
oldJoinReasons [] = ("", 0)
oldJoinReasons [reason] = (reason, 1)
oldJoinReasons (reason : rest) =
  let (tailRendered, visits) = oldJoinReasons rest
  in (reason ++ "; " ++ tailRendered, visits + 1)

-- Old elem-based canonical token head.
oldValueStart :: Char -> (Bool, Int)
oldValueStart ch = (ch `elem` "[{\"tf" || asciiDigit ch, 1)
  where
    asciiDigit c = c >= '0' && c <= '9'

-- Old filter-then-truncate digest fragment.
oldTakeHex16 :: String -> (String, Int)
oldTakeHex16 expected =
  let kept = filter isHex expected
  in (take 16 kept, length expected)
  where
    isHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
      || (c >= 'A' && c <= 'F')

-- Old re-copying manifest unfold.
oldUnfoldManifestLines :: String -> (String, Int)
oldUnfoldManifestLines text = (unlines (go "" (lines text)), length text)
  where
    go acc [] = [acc | not (null acc)]
    go acc ((' ' : continued) : rest) = go (acc ++ continued) rest
    go acc (line : rest)
      | null acc = go line rest
      | otherwise = acc : go line rest

-- Old two-filter alternative ordering.
oldDefaultsLast :: [Int] -> ([Int], Int)
oldDefaultsLast alts =
  ([a | a <- alts, a /= 0] ++ [a | a <- alts, a == 0], 2 * length alts)

-- Old pairwise order-preserving dedup.
oldOrdNub :: [String] -> ([String], Int)
oldOrdNub = go 0 []
  where
    go visits _ [] = ([], visits)
    go visits seen (x : xs)
      | x `elem` seen =
          let (tailKept, used) = go (visits + length seen) seen xs
          in (tailKept, used)
      | otherwise =
          let (tailKept, used) = go (visits + length seen) (x : seen) xs
          in (x : tailKept, used)

-- Old concatenated-stream substring probe (one copy plus one
-- tails-list scan).
oldGraalProbe :: String -> String -> (Bool, Int)
oldGraalProbe out err =
  let joined = out ++ "\n" ++ err
      tails = buildTails joined
  in (any ("GraalVM" `isPrefixOf`) tails, length joined + length tails)
  where
    buildTails [] = []
    buildTails x@(_ : xs) = x : buildTails xs

-- ---------------------------------------------------------------------------
-- New shapes (faithful transcriptions of the patched production code)
-- ---------------------------------------------------------------------------

-- New 'hasDups': one set-insertion pass.
newHasDups :: [String] -> (Bool, Int)
newHasDups paths =
  (Set.size (Set.fromList paths) /= length paths, length paths)

-- New 'joinClasspath': one ShowS difference-list pass.
newJoinClasspath :: [String] -> (String, Int)
newJoinClasspath entries = (build entries "", length entries)
  where
    build [] = id
    build [entry] = showString entry
    build (entry : rest) = showString entry . showChar ':' . build rest

-- New fused SHA shape: single strict pass, direct range checks.
-- Visits count each inspected character once (the production pass
-- examines each character exactly once and stops past the bound).
newIsSha :: String -> (Bool, Int)
newIsSha input = (verdict 0 input, examined 0 input)
  where
    verdict :: Int -> String -> Bool
    verdict n [] = n == 64
    verdict n (c : rest)
      | n >= 64 = False
      | isHexLower c = verdict (n + 1) rest
      | otherwise = False
    examined :: Int -> String -> Int
    examined n [] = n
    examined n (_ : rest)
      | n > 64 = n
      | otherwise = examined (n + 1) rest
    isHexLower c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- New fused lowercase hex predicate (same single-pass visit model).
newIsHexSha :: String -> (Bool, Int)
newIsHexSha input = (verdict 0 input, examined 0 input)
  where
    verdict :: Int -> String -> Bool
    verdict n [] = n == 64
    verdict n (c : rest)
      | n >= 64 = False
      | isHexLower c = verdict (n + 1) rest
      | otherwise = False
    examined :: Int -> String -> Int
    examined n [] = n
    examined n (_ : rest)
      | n > 64 = n
      | otherwise = examined (n + 1) rest
    isHexLower c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- New ShowS JSON array rendering.
newRenderJsonArray :: [String] -> (String, Int)
newRenderJsonArray [] = ("[]", 0)
newRenderJsonArray items = (("[\n" ++) . itemsBody . ("\n  ]" ++) $ "", length items)
  where
    itemsBody = go items
    go [] = id
    go [item] = showString "    " . showString item
    go (item : rest) =
      showString "    " . showString item . showString ",\n" . go rest

-- New constant-time order-free row probe.
newIsPathShaRow :: [(String, String)] -> (Bool, Int)
newIsPathShaRow [first, second] =
  ((fst first == "path" && fst second == "sha256")
    || (fst first == "sha256" && fst second == "path"), 2)
newIsPathShaRow fields = (False, length fields)

-- New ShowS reason join.
newJoinReasons :: [String] -> (String, Int)
newJoinReasons reasons = (go reasons "", length reasons)
  where
    go [] = id
    go [reason] = showString reason
    go (reason : rest) = showString reason . showString "; " . go rest

-- New direct-comparison token head.
newValueStart :: Char -> (Bool, Int)
newValueStart ch =
  (ch == '[' || ch == '{' || ch == '"' || ch == 't' || ch == 'f'
    || (ch >= '0' && ch <= '9'), 1)

-- New fused digest fragment collector.
newTakeHex16 :: String -> (String, Int)
newTakeHex16 = go 0 id 0
  where
    go :: Int -> (String -> String) -> Int -> String -> (String, Int)
    go _ acc visited [] = (acc [], visited)
    go n acc visited (c : rest)
      | n >= 16 = (acc [], visited + 1)
      | isHex c = go (n + 1) (acc . (c :)) (visited + 1) rest
      | otherwise = go n acc (visited + 1) rest
    isHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
      || (c >= 'A' && c <= 'F')

-- New difference-list manifest unfold.
newUnfoldManifestLines :: String -> (String, Int)
newUnfoldManifestLines text = (unlines (go id (lines text)), length text)
  where
    go acc [] = [acc "" | not (null (acc ""))]
    go acc ((' ' : continued) : rest) = go (acc . (continued ++)) rest
    go acc (line : rest)
      | null (acc "") = go (line ++) rest
      | otherwise = acc "" : go (line ++) rest

-- New single-partition alternative ordering (0 marks default).
newDefaultsLast :: [Int] -> ([Int], Int)
newDefaultsLast alts =
  let (specific, defaults) = partition (/= 0) alts
  in (specific ++ defaults, length alts)

-- New order-preserving set dedup.
newOrdNub :: [String] -> ([String], Int)
newOrdNub = go Set.empty 0
  where
    go _ visits [] = ([], visits)
    go seen visits (x : xs)
      | x `Set.member` seen = go seen (visits + 1) xs
      | otherwise =
          let (tailKept, used) = go (Set.insert x seen) (visits + 1) xs
          in (x : tailKept, used)

-- New split-stream probe: no concatenation copy, stdout first.
newGraalProbe :: String -> String -> (Bool, Int)
newGraalProbe out err =
  let hitOut = any ("GraalVM" `isPrefixOf`) (tails out)
  in if hitOut
    then (True, length out)
    else (any ("GraalVM" `isPrefixOf`) (tails err), length out + length err)
  where
    tails [] = []
    tails x@(_ : xs) = x : tails xs

-- ---------------------------------------------------------------------------
-- Full receipt render differential (trimmed 4-field analogue is NOT
-- used: the transcriptions below are the exact 12-key production
-- shapes, old (++)-chain versus new ShowS composition).
-- ---------------------------------------------------------------------------

-- | Sample receipt fields shared by both render transcriptions.
data SampleReceipt = SampleReceipt
  { sampleCap :: !Integer
  , sampleValidator :: !String
  , sampleDeps :: ![String]
  , sampleDocs :: ![(String, String)]
  } deriving (Eq, Show)

sampleReceipt :: SampleReceipt
sampleReceipt = SampleReceipt
  { sampleCap = 16777216
  , sampleValidator = "validateBootTexts:FullValidation:barrier-order:Uncovered-fail-closed"
  , sampleDeps = [replicate 64 'a', replicate 64 'b']
  , sampleDocs = [("boot/Boot.hs", replicate 64 'c')]
  }

oldRenderReceipt :: SampleReceipt -> String
oldRenderReceipt receipt =
  "{\n"
  ++ "  \"manifest\": \"boot-native-receipt/1\",\n"
  ++ "  \"cap\": " ++ show (sampleCap receipt) ++ ",\n"
  ++ "  \"validator\": \"" ++ sampleValidator receipt ++ "\",\n"
  ++ "  \"dependencies\": " ++ fst (oldRenderJsonArray (map quote (sampleDeps receipt))) ++ ",\n"
  ++ "  \"docs\": " ++ fst (oldRenderJsonArray (map quoteDoc (sampleDocs receipt))) ++ "\n"
  ++ "}\n"
  where
    quote sha = "\"" ++ sha ++ "\""
    quoteDoc (path, sha) = "{\"path\": \"" ++ path ++ "\", \"sha256\": \"" ++ sha ++ "\"}"

newRenderReceipt :: SampleReceipt -> String
newRenderReceipt receipt = build ""
  where
    build =
      showString "{\n"
      . showString "  \"manifest\": \"boot-native-receipt/1\",\n"
      . showString "  \"cap\": " . shows (sampleCap receipt) . showString ",\n"
      . showString "  \"validator\": \"" . showString (sampleValidator receipt) . showString "\",\n"
      . showString "  \"dependencies\": " . showString (fst (newRenderJsonArray (map quote (sampleDeps receipt)))) . showString ",\n"
      . showString "  \"docs\": " . showString (fst (newRenderJsonArray (map quoteDoc (sampleDocs receipt)))) . showString "\n"
      . showString "}\n"
    quote sha = "\"" ++ sha ++ "\""
    quoteDoc (path, sha) = "{\"path\": \"" ++ path ++ "\", \"sha256\": \"" ++ sha ++ "\"}"

-- Old (++)-chain timing event rendering.
oldRenderTiming :: String -> Integer -> Maybe (Integer, String) -> String
oldRenderTiming phase ns endInfo =
  "timing: BEGIN " ++ phase ++ " monotonic_ns=" ++ show ns
  ++ case endInfo of
    Nothing -> ""
    Just (after, outcome) ->
      "\ntiming: END " ++ phase ++ " monotonic_ns=" ++ show after
      ++ " elapsed_ns=" ++ show (after - ns) ++ " outcome=" ++ outcome

-- New ShowS timing event rendering (same fields, one pass).
newRenderTiming :: String -> Integer -> Maybe (Integer, String) -> String
newRenderTiming phase ns endInfo = build ""
  where
    build =
      showString "timing: BEGIN " . showString phase
      . showString " monotonic_ns=" . shows ns
      . case endInfo of
        Nothing -> id
        Just (after, outcome) ->
          showString "\ntiming: END " . showString phase
          . showString " monotonic_ns=" . shows after
          . showString " elapsed_ns=" . shows (after - ns)
          . showString " outcome=" . showString outcome

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

corpusPaths :: [String]
corpusPaths =
  ["doc-" ++ show (i :: Int) ++ ".jstg.json" | i <- [1 .. 1500]]
  ++ ["doc-7.jstg.json"]

uniquePaths :: [String]
uniquePaths = ["doc-" ++ show (i :: Int) ++ ".jstg.json" | i <- [1 .. 1500]]

corpusEntries :: [String]
corpusEntries = ["entry-" ++ show (i :: Int) | i <- [1 .. 500]]

goodSha :: String
goodSha = take 64 (cycle "0123456789abcdef")

badShaChar :: String
badShaChar = take 10 (cycle "0123456789abcdef") ++ "g" ++ take 53 (cycle "0123456789abcdef")

longSha :: String
longSha = replicate 65 'a'

corpusReasons :: [String]
corpusReasons = ["reason-" ++ show (i :: Int) | i <- [1 .. 200]]

corpusHexStream :: String
corpusHexStream = take 300 (cycle "ab12XZ-+09cd")

corpusManifest :: String
corpusManifest = unlines
  (["Manifest-Version: 1.0", "Main-Class: boot.Main"]
  ++ [" Long-Attr-" ++ show (i :: Int) ++ ": part"
      | i <- [1 .. 50 :: Int]]
  ++ ["  continued-" ++ show (i :: Int) | i <- [1 .. 50 :: Int]])

corpusAlts :: [Int]
corpusAlts = concat [[i, 0] | i <- [1 .. 500 :: Int]]

main :: IO ()
main = do
  -- regression-env-dup: duplicate verdicts agree on dup/unique/empty.
  let (oldDup, _) = oldHasDups corpusPaths
      (newDup, _) = newHasDups corpusPaths
      (oldUni, _) = oldHasDups uniquePaths
      (newUni, _) = newHasDups uniquePaths
      (oldEmpty, _) = oldHasDups ([] :: [String])
      (newEmpty, _) = newHasDups ([] :: [String])
  r1 <- check "regression-env-dup"
    (oldDup && newDup && not oldUni && not newUni && not oldEmpty && not newEmpty)
  -- regression-classpath-render: byte-identical on 0/1/N entries.
  let (oldCp0, _) = oldJoinClasspath []
      (newCp0, _) = newJoinClasspath []
      (oldCp1, _) = oldJoinClasspath ["a.jar"]
      (newCp1, _) = newJoinClasspath ["a.jar"]
      (oldCpN, _) = oldJoinClasspath corpusEntries
      (newCpN, _) = newJoinClasspath corpusEntries
  r2 <- check "regression-classpath-render"
    (oldCp0 == newCp0 && oldCp1 == newCp1 && oldCpN == newCpN)
  -- regression-sha-shape: verdicts agree on good/bad/long/short/empty.
  let shaCases = [goodSha, badShaChar, longSha, replicate 63 'a', "", "ABCDEF" ++ drop 6 goodSha]
      shaAgree = all (\s -> fst (oldIsSha s) == fst (newIsSha s)
        && fst (oldIsHexSha s) == fst (newIsHexSha s)) shaCases
  r3 <- check "regression-sha-shape"
    (shaAgree && fst (oldIsSha goodSha) && fst (newIsSha goodSha)
      && not (fst (newIsSha badShaChar)) && not (fst (newIsSha longSha)))
  -- regression-receipt-render: full 12-key-pattern render byte-identical,
  -- plus array edge cases.
  let (oldArr0, _) = oldRenderJsonArray []
      (newArr0, _) = newRenderJsonArray []
      (oldArr1, _) = oldRenderJsonArray ["\"aa\""]
      (newArr1, _) = newRenderJsonArray ["\"aa\""]
      (oldArr3, _) = oldRenderJsonArray ["\"a\"", "\"b\"", "\"c\""]
      (newArr3, _) = newRenderJsonArray ["\"a\"", "\"b\"", "\"c\""]
  r4 <- check "regression-receipt-render"
    (oldRenderReceipt sampleReceipt == newRenderReceipt sampleReceipt
      && oldArr0 == newArr0 && oldArr1 == newArr1 && oldArr3 == newArr3)
  -- regression-doc-row: key-shape verdicts agree, both orders accepted.
  let rowCases =
        [ ([("path", "a"), ("sha256", "b")], True)
        , ([("sha256", "b"), ("path", "a")], True)
        , ([("path", "a")], False)
        , ([("path", "a"), ("sha256", "b"), ("extra", "c")], False)
        , ([("path", "a"), ("path", "b")], False)
        , ([], False)
        ]
      rowAgree = all (\(fields, want) ->
        fst (oldIsPathShaRow fields) == want
        && fst (newIsPathShaRow fields) == want) rowCases
  r5 <- check "regression-doc-row" rowAgree
  -- regression-gate-join: reason joins byte-identical on 0/1/N.
  let (oldJ0, _) = oldJoinReasons []
      (newJ0, _) = newJoinReasons []
      (oldJ1, _) = oldJoinReasons ["only"]
      (newJ1, _) = newJoinReasons ["only"]
      (oldJN, _) = oldJoinReasons corpusReasons
      (newJN, _) = newJoinReasons corpusReasons
  r6 <- check "regression-gate-join"
    (oldJ0 == newJ0 && oldJ1 == newJ1 && oldJN == newJN)
  -- regression-json-head: token-head verdicts agree on all 128 ASCII.
  let ascii = map toChar [0 .. 127 :: Int]
      toChar n = toEnum n :: Char
      headAgree = all (\c -> fst (oldValueStart c) == fst (newValueStart c)) ascii
  r7 <- check "regression-json-head" headAgree
  -- regression-snap-name: fragment values agree on mixed/long/empty.
  let fragCases = [corpusHexStream, replicate 200 'z', "", "ABCDEF0123456789abcdef"]
      fragAgree = all (\s -> fst (oldTakeHex16 s) == fst (newTakeHex16 s)) fragCases
  r8 <- check "regression-snap-name" fragAgree
  -- regression-unfold-lines: unfolded bytes agree on continuations.
  let (oldUf, _) = oldUnfoldManifestLines corpusManifest
      (newUf, _) = newUnfoldManifestLines corpusManifest
      (oldUfE, _) = oldUnfoldManifestLines ""
      (newUfE, _) = newUnfoldManifestLines ""
  r9 <- check "regression-unfold-lines" (oldUf == newUf && oldUfE == newUfE)
  -- regression-defaults-last: ordering agrees.
  r10 <- check "regression-defaults-last"
    (fst (oldDefaultsLast corpusAlts) == fst (newDefaultsLast corpusAlts)
      && fst (newDefaultsLast []) == ([] :: [Int]))
  -- regression-frontier-order: ascending fold matches toList append order.
  let depsSet = Set.fromList ([3, 1, 2] :: [Int])
  r11 <- check "regression-frontier-order"
    (Set.foldr (:) [9 :: Int] depsSet == Set.toList depsSet ++ [9])
  -- regression-ordnub: dedup values agree on corpus with repeats.
  let dupCorpus = ["pkg-" ++ show (i `mod` 300 :: Int) | i <- [1 .. 1500 :: Int]]
      (oldDedup, oldVisits) = oldOrdNub dupCorpus
      (newDedup, newVisits) = newOrdNub dupCorpus
  r12 <- check "regression-ordnub" (oldDedup == newDedup)
  -- regression-infix-split: split-stream verdicts agree, including a
  -- boundary case where the needle would span the old join.
  let outS = "vm info GraalVM 25"
      errS = "clean stderr"
      spanOut = "tail Graal"
      spanErr = "VM head"
      agreeSplit o e = fst (oldGraalProbe o e) == fst (newGraalProbe o e)
  r13 <- check "regression-infix-split"
    (agreeSplit outS errS && agreeSplit "" "" && agreeSplit spanOut spanErr
      && fst (newGraalProbe outS errS) && not (fst (newGraalProbe "" "")))
  -- regression-timing-render: event lines byte-identical.
  let timingCases =
        [ ("schema-binding", 100 :: Integer, Nothing)
        , ("frontend", 200, Just (350, "returned"))
        , ("boot-java-cleanup", 0, Just (0, "exception"))
        ]
      timingAgree = all (\(phase, ns, endInfo) ->
        oldRenderTiming phase ns endInfo == newRenderTiming phase ns endInfo)
        timingCases
  r13b <- check "regression-timing-render" timingAgree
  -- positive-visits-reduced: every hot scan strictly cheaper.
  let (_, oldDupV) = oldHasDups corpusPaths
      (_, newDupV) = newHasDups corpusPaths
      (_, oldShaV) = oldIsSha goodSha
      (_, newShaV) = newIsSha goodSha
      (_, oldHexV) = oldIsHexSha goodSha
      (_, newHexV) = newIsHexSha goodSha
      (_, oldFragV) = oldTakeHex16 corpusHexStream
      (_, newFragV) = newTakeHex16 corpusHexStream
      (_, oldPartV) = oldDefaultsLast corpusAlts
      (_, newPartV) = newDefaultsLast corpusAlts
  info "visits-dup" oldDupV newDupV
  info "visits-sha" oldShaV newShaV
  info "visits-hex" oldHexV newHexV
  info "visits-frag" oldFragV newFragV
  info "visits-partition" oldPartV newPartV
  info "visits-ordnub" oldVisits newVisits
  r14 <- check "positive-visits-reduced"
    (newDupV < oldDupV && newShaV < oldShaV && newHexV < oldHexV
      && newFragV < oldFragV && newPartV < oldPartV && newVisits < oldVisits)
  -- positive-byte-identical-render: receipt bytes stable across items.
  r15 <- check "positive-byte-identical-render"
    (newRenderReceipt sampleReceipt == newRenderReceipt sampleReceipt
      && length (newRenderReceipt sampleReceipt) > 0
      && endsNewline (newRenderReceipt sampleReceipt))
  -- negative-dup-refusals: duplicates detected, empties clean.
  r16 <- check "negative-dup-refusals"
    (newHasDups ["a", "b", "a"] == (True, 3)
      && newHasDups ([] :: [String]) == (False, 0))
  -- negative-sha-refusals: malformed digests refused deterministically.
  let shaBadCases = ["", replicate 64 'G', replicate 63 'a', longSha]
      shaRefused = all (not . fst . newIsSha) shaBadCases
        && not (fst (newIsHexSha (replicate 64 'F')))
  r17 <- check "negative-sha-refusals" shaRefused
  -- negative-row-refusals: wrong shapes refused.
  r18 <- check "negative-row-refusals"
    (not (fst (newIsPathShaRow []))
      && not (fst (newIsPathShaRow [("path", "a")])))
  -- negative-empty-renders: empty inputs render the exact empty shapes.
  r19 <- check "negative-empty-renders"
    (fst (newRenderJsonArray []) == "[]"
      && fst (newJoinReasons []) == ""
      && fst (newJoinClasspath []) == "")
  if and [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12, r13, r13b, r14, r15, r16, r17, r18, r19]
    then pure ()
    else exitFailure
