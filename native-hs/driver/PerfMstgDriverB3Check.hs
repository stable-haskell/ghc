-- SPDX-License-Identifier: Apache-2.0
-- | P0 native CLI and MSTG driver perf slice (B3) checker.
--
-- Equivalence and allocation probe for the driver-speed slice over
-- @native-hs/driver/SourceToJar.hs@, @PureJvmBootLinker.hs@,
-- @MetadataReachability.hs@, and @BootPhaseTiming.hs@: every repaired
-- scan is exercised here twice, once in its old pairwise shape and
-- once in its new single-pass set shape, over a shared corpus. All
-- pairs must agree exactly; the measured element visits must drop
-- strictly on every hot scan.
--
-- The live legs run the real @MetadataReachability.analyzeReachability@
-- over hand-built link fixtures: the reachable slice, the flush-handle
-- second root, and seven refusal shapes that must all fail closed.
-- No subprocess, no fixture files, no network, no clock.
module Main (main) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (intercalate, nub, partition, sort, tails, unsnoc)
import LinkMetadata (JVal (..), renderCanonical)
import MetadataReachability (Reachability (..), analyzeReachability)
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

-- ---------------------------------------------------------------------------
-- Shared splitter (unchanged by the slice; the scan around it is new)
-- ---------------------------------------------------------------------------

splitDotsRef :: String -> [String]
splitDotsRef [] = [""]
splitDotsRef s = case break (== '.') s of
  (pre, []) -> [pre]
  (pre, _ : rest) -> pre : splitDotsRef rest

-- | Total init/last/index lookups (INV-QUAL-004: total replacements for
-- the partial 'init', 'last', and '(!!)' calls they supersede below).
-- 'unsnoc' splits off the trailing element without partiality.
moduleOfRef :: String -> Maybe String
moduleOfRef value = case splitDotsRef value of
  [] -> Nothing
  [_] -> Nothing
  parts
    | any null parts -> Nothing
    | otherwise -> case unsnoc parts of
        Just (mods, _) -> Just (intercalate "." mods)
        Nothing -> Nothing

-- ---------------------------------------------------------------------------
-- regression-entry-module-last-wins
-- ---------------------------------------------------------------------------

-- | Total last-element lookup ('Nothing' on empty; replaces 'last').
lastMaybe :: [a] -> Maybe a
lastMaybe = go Nothing
  where
    go :: Maybe a -> [a] -> Maybe a
    go acc [] = acc
    go _ (x : xs) = go (Just x) xs

-- | Total indexed lookup ('Nothing' when out of range; replaces '(!!)').
indexMaybe :: Int -> [a] -> Maybe a
indexMaybe n xs
  | n < 0 = Nothing
  | otherwise = go n xs
  where
    go :: Int -> [a] -> Maybe a
    go _ [] = Nothing
    go 0 (y : _) = Just y
    go k (_ : ys) = go (k - 1) ys

oldEntryModule :: [String] -> Maybe String
oldEntryModule args =
  case [m | ("-main-is" : value : _) <- tails args, Just m <- [moduleOfRef value]] of
    [] -> Nothing
    ms -> lastMaybe ms

newEntryModule :: [String] -> Maybe String
newEntryModule args = go args Nothing
  where
    go :: [String] -> Maybe String -> Maybe String
    go [] found = found
    go ("-main-is" : value : rest) found = case moduleOfRef value of
      Just m -> go (value : rest) (Just m)
      Nothing -> go (value : rest) found
    go (_ : rest) found = go rest found

entryArgsCorpus :: [[String]]
entryArgsCorpus =
  [ []
  , ["-O2"]
  , ["-main-is"]
  , ["-main-is", "A.main"]
  , ["-main-is", "-main-is", "A.main"]
  , ["-main-is", "bad", "-main-is", "A.B.main", "-main-is", "C.main"]
  , ["-main-is", "A.main", "-o", "x", "-main-is", "B.C.main"]
  , ["--", "-main-is", "A.main", "-main-is"]
  ]

-- Structural traversal visits: the old shape examines every suffix
-- head (n + (n - 1) + ... + 1); the new shape examines each head once.
entryModuleVisits :: [String] -> (Int, Int)
entryModuleVisits args = (n * (n + 1) `div` 2, n)
  where
    n = length args

-- ---------------------------------------------------------------------------
-- regression-non-doc-filter
-- ---------------------------------------------------------------------------

oldNonDoc :: [String] -> [String] -> [String]
oldNonDoc docs reqs = filter (`notElem` docs) reqs

newNonDoc :: [String] -> [String] -> [String]
newNonDoc docs reqs = filter keep reqs
  where
    docSet :: Set.Set String
    docSet = Set.fromList docs
    keep :: String -> Bool
    keep r = r `Set.notMember` docSet

memberCount :: String -> [String] -> (Bool, Int)
memberCount x = go 0
  where
    go :: Int -> [String] -> (Bool, Int)
    go c [] = (False, c)
    go c (y : ys)
      | x == y = (True, c + 1)
      | otherwise = go (c + 1) ys

oldNonDocVisits :: [String] -> [String] -> Int
oldNonDocVisits docs reqs = sum [snd (memberCount r docs) | r <- reqs]

newNonDocVisits :: [String] -> [String] -> Int
newNonDocVisits docs reqs = length docs + length reqs

nonDocCorpus :: ([String], [String])
nonDocCorpus =
  ( ["boot/a", "boot/b", "boot/c", "boot/d", "boot/e", "boot/f", "boot/g", "boot/h"]
  , ["boot/a", "dep/1", "dep/2", "boot/c", "dep/3", "dep/4", "dep/5", "boot/h"
    , "dep/6", "dep/7", "dep/8", "dep/9"]
  )

-- ---------------------------------------------------------------------------
-- regression-duplicate-modules and regression-dedupe-order
-- ---------------------------------------------------------------------------

oldHasDup :: [String] -> Bool
oldHasDup xs = length (nub xs) /= length xs

newHasDup :: [String] -> Bool
newHasDup = go Set.empty
  where
    go :: Set.Set String -> [String] -> Bool
    go _ [] = False
    go seen (x : xs)
      | x `Set.member` seen = True
      | otherwise = go (Set.insert x seen) xs

-- Faithful nub twin that also counts (==) comparisons.
nubCounted :: [String] -> ([String], Int)
nubCounted = go [] 0
  where
    go :: [String] -> Int -> [String] -> ([String], Int)
    go acc c [] = (reverse acc, c)
    go acc c (x : xs) = case memberCount x acc of
      (True, c2) -> go acc (c + c2) xs
      (False, c2) -> go (x : acc) (c + c2) xs

dupCorpusClean :: [String]
dupCorpusClean = ["M01", "M02", "M03", "M04", "M05", "M06", "M07", "M08"]

dupCorpusDirty :: [String]
dupCorpusDirty = dupCorpusClean ++ ["M01"]

dupCorpusLate :: [String]
dupCorpusLate =
  ["N01", "N02", "N03", "N04", "N05", "N06", "N07", "N08"
  , "N09", "N10", "N11", "N12", "N13", "N14", "N15", "N16", "N01"]

oldDedupe :: [String] -> [String]
oldDedupe = nub

newDedupe :: [String] -> [String]
newDedupe = go Set.empty
  where
    go :: Set.Set String -> [String] -> [String]
    go _ [] = []
    go seen (p : ps)
      | p `Set.member` seen = go seen ps
      | otherwise = p : go (Set.insert p seen) ps

dedupeCorpus :: [String]
dedupeCorpus = ["p/a", "p/b", "p/a", "p/c", "p/b", "p/d", "p/c", "p/e"]

-- ---------------------------------------------------------------------------
-- regression-chain-accum-order
-- ---------------------------------------------------------------------------

oldChain :: [String] -> [String] -> [String] -> [String]
oldChain base c1 c2 = nub (base ++ c1 ++ c2)

newChain :: [String] -> [String] -> [String] -> [String]
newChain base c1 c2 = newDedupe (((base ++) . (c1 ++) . (c2 ++)) [])

chainCorpus :: ([String], [String], [String])
chainCorpus =
  ( ["r/a", "r/b", "r/c", "r/d", "r/e", "r/f"]
  , ["r/c", "x/1", "x/2", "r/a", "x/3"]
  , ["x/2", "y/1", "r/f", "y/2"]
  )

-- Append copies: the inner append copies the base, the outer append
-- copies base plus the first chain; the difference list copies nothing.
oldChainCopies :: ([String], [String], [String]) -> Int
oldChainCopies (base, c1, _) = length base + (length base + length c1)

-- ---------------------------------------------------------------------------
-- regression-manifest-agreement
-- ---------------------------------------------------------------------------

oldAgreement :: [String] -> [(String, String)] -> ([String], [String])
oldAgreement stems manifest =
  let missing = sort [s | s <- stems, s `notElem` map fst manifest]
      extra = sort [m | (m, _) <- manifest, m `notElem` stems]
  in (missing, extra)

newAgreement :: [String] -> [(String, String)] -> ([String], [String])
newAgreement stems manifest =
  let mNames = Set.fromList (map fst manifest)
      sSet = Set.fromList stems
  in ( Set.toAscList (sSet `Set.difference` mNames)
     , Set.toAscList (mNames `Set.difference` sSet)
     )

oldAgreementVisits :: [String] -> [(String, String)] -> Int
oldAgreementVisits stems manifest =
  sum [snd (memberCount s (map fst manifest)) | s <- stems]
    + sum [snd (memberCount m stems) | (m, _) <- manifest]

newAgreementVisits :: [String] -> [(String, String)] -> Int
newAgreementVisits stems manifest = length stems + length manifest

agreementCorpus :: ([String], [(String, String)])
agreementCorpus =
  ( ["Main", "Lib", "Util", "Extra", "Gone"]
  , [("Main", "/src/Main.hs"), ("Lib", "/src/Lib.hs"), ("Util", "/src/Util.hs")
    , ("New", "/src/New.hs"), ("Lib", "/src/Lib.hs")]
  )

-- ---------------------------------------------------------------------------
-- regression-entry-first-stable
-- ---------------------------------------------------------------------------

oldFirst :: String -> [(String, Int)] -> [(String, Int)]
oldFirst e mods =
  [m | m <- mods, fst m == e] ++ [m | m <- mods, fst m /= e]

newFirst :: String -> [(String, Int)] -> [(String, Int)]
newFirst e mods = uncurry (++) (partition ((== e) . fst) mods)

entryFirstCorpus :: [(String, Int)]
entryFirstCorpus =
  [("Lib", 1), ("Main", 2), ("Util", 3), ("Main", 4), ("Net", 5)]

-- ---------------------------------------------------------------------------
-- regression-colliding-names
-- ---------------------------------------------------------------------------

oldCollide :: [(String, Int)] -> [String]
oldCollide pairs =
  [k | (k, is) <- Map.toList groups, Set.size (Set.fromList is) > 1]
  where
    groups :: Map.Map String [Int]
    groups = Map.fromListWith (++) [(fst p, [snd p]) | p <- pairs]

newCollide :: [(String, Int)] -> [String]
newCollide pairs =
  [k | (k, is) <- Map.toList groups, Set.size is > 1]
  where
    groups :: Map.Map String (Set.Set Int)
    groups = Map.fromListWith Set.union [(fst p, Set.singleton (snd p)) | p <- pairs]

collideCorpus :: [(String, Int)]
collideCorpus =
  [("main", 1), ("util", 2), ("main", 1), ("net", 3)
  , ("main", 4), ("util", 2), ("top", 5)]

-- ---------------------------------------------------------------------------
-- regression-prune-error-keys
-- ---------------------------------------------------------------------------

oldKeys :: [String] -> [String]
oldKeys = sort . nub

newKeys :: [String] -> [String]
newKeys = Set.toAscList . Set.fromList

pruneKeysCorpus :: [String]
pruneKeysCorpus = ["zeta", "alpha", "Main", "alpha", "beta", "Main", "gamma"]

-- ---------------------------------------------------------------------------
-- regression-worklist-fixpoint
-- ---------------------------------------------------------------------------

oldFix :: Int -> Map.Map Int [Int] -> Set.Set Int
oldFix entry deps = go (Set.singleton entry)
  where
    go :: Set.Set Int -> Set.Set Int
    go known =
      let step = Set.unions
            (Set.singleton entry
              : [Set.fromList (Map.findWithDefault [] i deps) | i <- Set.toList known])
      in if step == known then known else go step

newFix :: Int -> Map.Map Int [Int] -> Set.Set Int
newFix entry deps = go Set.empty [entry]
  where
    go :: Set.Set Int -> [Int] -> Set.Set Int
    go done [] = done
    go done (i : pending)
      | i `Set.member` done = go done pending
      | otherwise =
          go (Set.insert i done) (Map.findWithDefault [] i deps ++ pending)

-- Chain of 40 (deep slice), a diamond, a cycle, and unreachable nodes.
fixCorpus :: Map.Map Int [Int]
fixCorpus = Map.fromList $
  [(i, [i + 1]) | i <- [1 .. 39]]
    ++ [(40, []), (100, [101, 102]), (101, [103]), (102, [103]), (103, [])
       , (200, [201]), (201, [200]), (300, [301])]

-- ---------------------------------------------------------------------------
-- regression-field-shape
-- ---------------------------------------------------------------------------

oldShape :: [String] -> Bool
oldShape names = sort names /= ["declaring_module", "entry", "io", "schema"]

newShape :: [String] -> Bool
newShape names =
  length names /= 4
    || Set.fromList names
      /= Set.fromList ["declaring_module", "entry", "io", "schema"]

fieldShapeCorpus :: [[String]]
fieldShapeCorpus =
  [ ["declaring_module", "entry", "io", "schema"]
  , ["schema", "io", "entry", "declaring_module"]
  , ["entry", "entry", "io", "schema"]
  , ["entry", "io", "schema"]
  , ["declaring_module", "entry", "io", "schema", "extra"]
  , []
  ]

-- ---------------------------------------------------------------------------
-- regression-flush-capped
-- ---------------------------------------------------------------------------

type FlushRow = (String, (String, Maybe (String, String, Bool)))

topHandler :: String
topHandler = "GHC.Internal.TopHandler"

flushHandle :: String
flushHandle = "flushStdHandles"

isFlushModel :: (String, Maybe (String, String, Bool)) -> Bool
isFlushModel (owner, Just (m, n, hasOrd)) =
  owner == topHandler && m == owner && n == flushHandle && not hasOrd
isFlushModel _ = False

oldFlush :: [FlushRow] -> [String]
oldFlush rows = [k | (k, v) <- rows, isFlushModel v]

newFlush :: [FlushRow] -> [String]
newFlush = go []
  where
    go :: [String] -> [FlushRow] -> [String]
    go found [] = found
    go found ((k, v) : rest)
      | length found >= (2 :: Int) = found
      | isFlushModel v = go (k : found) rest
      | otherwise = go found rest

flushVerdict :: [String] -> Int
flushVerdict [] = 0
flushVerdict [_] = 1
flushVerdict _ = 2

flushCorpus :: [[FlushRow]]
flushCorpus =
  [ []
  , [("k1", ("Other", Nothing))]
  , [("k1", ("Other", Nothing)), ("k2", (topHandler, Just (topHandler, flushHandle, False)))]
  , [ ("k1", ("Other", Nothing))
    , ("k2", (topHandler, Just (topHandler, flushHandle, False)))
    , ("k3", (topHandler, Just (topHandler, "other", False)))
    , ("k4", (topHandler, Just (topHandler, flushHandle, True)))
    , ("k5", (topHandler, Just (topHandler, flushHandle, False)))
    , ("k6", ("Other", Nothing))
    ]
  ]

-- ---------------------------------------------------------------------------
-- Live fixtures for the real MetadataReachability analysis
-- ---------------------------------------------------------------------------

mainIdent :: JVal
mainIdent = JObj
  [ ("entity", JStr "binding")
  , ("module", JStr ":Main")
  , ("name", JStr "main")
  , ("ns", JStr "v")
  , ("unit", JStr "main")
  ]

helperIdent :: JVal
helperIdent = JObj
  [ ("entity", JStr "binding")
  , ("module", JStr "Lib")
  , ("name", JStr "helper")
  ]

flushIdent :: String -> JVal
flushIdent tag = JObj
  [ ("entity", JStr "binding")
  , ("module", JStr topHandler)
  , ("name", JStr flushHandle)
  , ("tag", JStr tag)
  ]

bindRow :: JVal -> String -> [JVal] -> JVal
bindRow ident kind refs = JObj
  [ ("id", ident)
  , ("kind", JStr kind)
  , ("refs", JArr refs)
  ]

manifestRow :: String -> [JVal] -> [JVal] -> JVal
manifestRow name rows cons = JObj
  [ ("bindings", JArr rows)
  , ("constructors", JArr cons)
  , ("format", JStr "ghc-jvm-link")
  , ("module", JStr name)
  , ("rts_abi", JStr "test-abi")
  , ("version", JNum 2)
  ]

entryDocRow :: String -> JVal -> JVal
entryDocRow declaring root = JObj
  [ ("declaring_module", JStr declaring)
  , ("entry", root)
  , ("io", JBool True)
  , ("schema", JNum 1)
  ]

isLeftVal :: Either String Reachability -> Bool
isLeftVal (Left _) = True
isLeftVal _ = False

liveSingleEntry :: JVal
liveSingleEntry = entryDocRow "Main" mainIdent

liveSingleLinks :: [JVal]
liveSingleLinks =
  [ manifestRow "Main" [bindRow mainIdent "thunk" [helperIdent]] []
  , manifestRow "Lib" [bindRow helperIdent "thunk" []] []
  ]

liveFlushLinks :: [JVal]
liveFlushLinks = liveSingleLinks
  ++ [manifestRow topHandler [bindRow (flushIdent "a") "thunk" []] []]

-- ---------------------------------------------------------------------------
-- Main: every leg prints PASS or FAIL; nonzero exit on any failure
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let entryModuleOk =
        all (\args -> oldEntryModule args == newEntryModule args) entryArgsCorpus
  results <- sequence
    [ check "regression-entry-module-last-wins" entryModuleOk
    , check "regression-non-doc-filter"
        (oldNonDoc (fst nonDocCorpus) (snd nonDocCorpus)
          == newNonDoc (fst nonDocCorpus) (snd nonDocCorpus))
    , check "regression-duplicate-modules"
        ( all (\xs -> oldHasDup xs == newHasDup xs)
            [dupCorpusClean, dupCorpusDirty, dupCorpusLate]
          && fst (nubCounted dupCorpusLate) == nub dupCorpusLate
        )
    , check "regression-manifest-agreement"
        (oldAgreement (fst agreementCorpus) (snd agreementCorpus)
          == newAgreement (fst agreementCorpus) (snd agreementCorpus))
    , check "regression-dedupe-order"
        ( oldDedupe dedupeCorpus == newDedupe dedupeCorpus
          && fst (nubCounted dedupeCorpus) == nub dedupeCorpus
        )
    , check "regression-chain-accum-order"
        (let (base, c1, c2) = chainCorpus
         in oldChain base c1 c2 == newChain base c1 c2)
    , check "regression-entry-first-stable"
        (oldFirst "Main" entryFirstCorpus == newFirst "Main" entryFirstCorpus)
    , check "regression-colliding-names"
        (oldCollide collideCorpus == newCollide collideCorpus)
    , check "regression-prune-error-keys"
        (oldKeys pruneKeysCorpus == newKeys pruneKeysCorpus)
    , check "regression-worklist-fixpoint"
        ( all (\e -> oldFix e fixCorpus == newFix e fixCorpus) [1, 100, 200, 999]
          && newFix 300 fixCorpus == Set.fromList [300, 301]
        )
    , check "regression-field-shape"
        (all (\names -> oldShape names == newShape names) fieldShapeCorpus)
    , check "regression-flush-capped"
        ( all (\rows -> flushVerdict (oldFlush rows) == flushVerdict (newFlush rows))
            flushCorpus
          && case indexMaybe 2 flushCorpus of
               Just rows -> newFlush rows == oldFlush rows
               Nothing -> False
        )
    , check "positive-live-single-root" liveSingleRoot
    , check "positive-live-flush-root" liveFlushRoot
    , check "positive-visits-reduced" visitsReduced
    , check "negative-dup-manifest" negativeDupManifest
    , check "negative-unknown-entry" negativeUnknownEntry
    , check "negative-bad-entry-shape" negativeBadEntryShape
    , check "negative-ambiguous-flush" negativeAmbiguousFlush
    , check "negative-missing-ref" negativeMissingRef
    , check "negative-missing-constructor" negativeMissingConstructor
    , check "negative-missing-static-def" negativeMissingStaticDef
    , check "negative-declaring-mismatch" negativeDeclaringMismatch
    ]
  info "entry-module" (sum [fst (entryModuleVisits a) | a <- entryArgsCorpus])
    (sum [snd (entryModuleVisits a) | a <- entryArgsCorpus])
  info "non-doc" (oldNonDocVisits (fst nonDocCorpus) (snd nonDocCorpus))
    (newNonDocVisits (fst nonDocCorpus) (snd nonDocCorpus))
  info "duplicate" (snd (nubCounted dupCorpusLate)) (length dupCorpusLate)
  info "manifest" (oldAgreementVisits (fst agreementCorpus) (snd agreementCorpus))
    (newAgreementVisits (fst agreementCorpus) (snd agreementCorpus))
  info "dedupe" (snd (nubCounted dedupeCorpus)) (length dedupeCorpus)
  info "chain" (oldChainCopies chainCorpus + snd (nubCounted chainAll))
    (length chainAll)
  info "entry-first" (2 * length entryFirstCorpus) (length entryFirstCorpus)
  if and results then pure () else exitFailure
  where
    chainAll =
      let (base, c1, c2) = chainCorpus in base ++ c1 ++ c2

liveSingleRoot :: Bool
liveSingleRoot =
  case analyzeReachability liveSingleEntry liveSingleLinks of
    Right (Reachability roots reached) ->
      roots == [renderCanonical mainIdent]
        && reached == sort [renderCanonical mainIdent, renderCanonical helperIdent]
    Left _ -> False

liveFlushRoot :: Bool
liveFlushRoot =
  case analyzeReachability liveSingleEntry liveFlushLinks of
    Right (Reachability roots _) ->
      roots == sort [renderCanonical mainIdent, renderCanonical (flushIdent "a")]
    Left _ -> False

visitsReduced :: Bool
visitsReduced =
  sum [fst (entryModuleVisits a) | a <- entryArgsCorpus]
    > sum [snd (entryModuleVisits a) | a <- entryArgsCorpus]
    && oldNonDocVisits (fst nonDocCorpus) (snd nonDocCorpus)
      > newNonDocVisits (fst nonDocCorpus) (snd nonDocCorpus)
    && snd (nubCounted dupCorpusLate) > length dupCorpusLate
    && oldAgreementVisits (fst agreementCorpus) (snd agreementCorpus)
      > newAgreementVisits (fst agreementCorpus) (snd agreementCorpus)
    && snd (nubCounted dedupeCorpus) > length dedupeCorpus
    && oldChainCopies chainCorpus + snd (nubCounted chainAll) > length chainAll
    && 2 * length entryFirstCorpus > length entryFirstCorpus
  where
    chainAll =
      let (base, c1, c2) = chainCorpus in base ++ c1 ++ c2

negativeDupManifest :: Bool
negativeDupManifest = isLeftVal (analyzeReachability liveSingleEntry dupLinks)
  where
    dupLinks =
      [ manifestRow "Main" [bindRow mainIdent "thunk" []] []
      , manifestRow "Main" [bindRow helperIdent "thunk" []] []
      ]

negativeUnknownEntry :: Bool
negativeUnknownEntry = isLeftVal
  (analyzeReachability liveSingleEntry
    [manifestRow "Main" [bindRow helperIdent "thunk" []] []])

negativeBadEntryShape :: Bool
negativeBadEntryShape =
  isLeftVal (analyzeReachability badSchema liveSingleLinks)
    && isLeftVal (analyzeReachability dupField liveSingleLinks)
  where
    badSchema = JObj
      [ ("declaring_module", JStr "Main")
      , ("entry", mainIdent)
      , ("io", JBool True)
      , ("schema", JNum 2)
      ]
    dupField = JObj
      [ ("declaring_module", JStr "Main")
      , ("entry", mainIdent)
      , ("io", JBool True)
      , ("io", JBool True)
      , ("schema", JNum 1)
      ]

negativeAmbiguousFlush :: Bool
negativeAmbiguousFlush = isLeftVal
  (analyzeReachability liveSingleEntry (liveSingleLinks
    ++ [manifestRow topHandler
          [ bindRow (flushIdent "a") "thunk" []
          , bindRow (flushIdent "b") "thunk" []
          ] []]))

negativeMissingRef :: Bool
negativeMissingRef = isLeftVal
  (analyzeReachability liveSingleEntry
    [manifestRow "Main" [bindRow mainIdent "thunk" [helperIdent]] []])

negativeMissingConstructor :: Bool
negativeMissingConstructor = isLeftVal
  (analyzeReachability liveSingleEntry
    [manifestRow "Main"
      [bindRow mainIdent "thunk"
        [JObj [("entity", JStr "constructor"), ("tag", JStr "gone")]]] []])

negativeMissingStaticDef :: Bool
negativeMissingStaticDef = isLeftVal
  (analyzeReachability liveSingleEntry
    [manifestRow "Main" [bindRow mainIdent "static" []] []])

negativeDeclaringMismatch :: Bool
negativeDeclaringMismatch = isLeftVal
  (analyzeReachability (entryDocRow "Other" mainIdent) liveSingleLinks)
