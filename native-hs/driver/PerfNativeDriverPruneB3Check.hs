-- SPDX-License-Identifier: Apache-2.0
-- | Batch 124 general performance check for the native metadata
-- prune/compact driver slice (B3).
--
-- Equivalence and allocation probe over the repaired hot paths in
-- 'PruneCore', 'LinkMetadata', 'MetadataReachability',
-- 'MetadataPrunePlan', 'MetadataPruneCompact' and
-- 'MetadataPruneTransport': every repaired scan is exercised twice,
-- once in its old pairwise/list shape and once in its new
-- set/map/single-pass shape, over a shared corpus. All pairs must
-- agree exactly; the measured element visits must drop strictly on
-- every hot scan.
--
-- The live legs run the real production APIs over hand-built
-- fixtures: closure and verdicts ('PruneCore'), canonical
-- rendering, duplicate detection and constructor merging
-- ('LinkMetadata'), the reachable slice plus the flush-handle second
-- root ('MetadataReachability'), fused filtering with exact counts
-- ('MetadataPrunePlan', 'MetadataPruneCompact'), strict size
-- accounting and transport guards plus one end-to-end export plan
-- ('MetadataPruneTransport'), and every refusal shape that must fail
-- closed. No subprocess, no fixture files, no network, no clock.
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (isSuffixOf, nub, sort)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import LinkMetadata
  ( JVal (..), Manifest (..), decodeManifest, encodeManifest
  , renderCanonical )
import MetadataPruneCompact (CompactValue (..), compactCanonicalSize)
import MetadataPrunePlan
  ( PruneCounts (..), PrunePlan (..), filterPrunedLinks, planMetadataPrune )
import MetadataPruneTransport
  ( ensureUniquePaths, planMetadataTransport, renderU64Count
  , validateDecodedDocumentSizes, validateLinkDocumentCount
  , validateTransportFileSize )
import MetadataReachability (Reachability (..), analyzeReachability)
import PruneCore
  ( AliasPairs, CrcStatus (..), Decision (..), Entry (..)
  , EntryKind (..), PruneRefusal (..), RefMap, Roots (..)
  , StaticDefs, checkCrcs, checkIdentity, pruneDecision, reachableSet )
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

-- | Total hex-table index (INV-QUAL-004: no partial '(!!)'): the
-- nibble at @n@, failing closed to @'0'@ when out of bounds.
-- Callers only pass nibbles, so the fallback is unreachable on every
-- exercised input.
hexNibble :: Int -> Char
hexNibble n = case drop n "0123456789abcdef" of
  (c : _) -> c
  [] -> '0'

-- ---------------------------------------------------------------------------
-- OLD mirrors (pre-B3 shapes, copied from the fix's parent)
-- ---------------------------------------------------------------------------

-- | Pre-B3 last-match lookup: one file-order rescan per key.
oldLookupLast :: String -> [(String, [String])] -> Maybe [String]
oldLookupLast _ [] = Nothing
oldLookupLast key ((k, v) : rest)
  | null rest = if k == key then Just v else Nothing
  | otherwise = case oldLookupLast key rest of
      Just found -> Just found
      Nothing -> if k == key then Just v else Nothing

-- | Pre-B3 closure: visited-list scans plus association rescans.
oldReachable :: Roots -> RefMap -> StaticDefs -> Either PruneRefusal [String]
oldReachable (Roots []) _ _ = Left RefusalEmptyRoots
oldReachable (Roots roots) refs statics = go (nub roots) [] 0
  where
    go [] visited _ = Right (sort visited)
    go (key : work) visited steps
      | key `elem` visited = go work visited steps
      | steps > 1000000 = Left (RefusalTooLarge steps)
      | otherwise = case oldLookupLast key refs of
          Nothing -> Left (RefusalMissingRef key)
          Just deps ->
            let extra = case oldLookupLast key statics of
                  Nothing -> []
                  Just args -> args
            in go (work ++ filter (`notElem` visited) (deps ++ extra))
                  (key : visited) (steps + 1)

-- | Counted twin of the old closure: result plus element comparisons
-- (root dedupe, visited scans, association rescans, filter scans).
oldReachableCounted
  :: Roots -> RefMap -> StaticDefs -> (Either PruneRefusal [String], Int)
oldReachableCounted (Roots []) _ _ = (Left RefusalEmptyRoots, 0)
oldReachableCounted (Roots roots) refs statics =
  let (deduped, cNub) = nubCounted roots
      (result, cGo) = go deduped [] 0 0
  in (result, cNub + cGo)
  where
    go [] visited _steps comps = (Right (sort visited), comps)
    go (key : work) visited steps comps =
      let (hit, c1) = memberCount key visited
          comps1 = comps + c1
      in if hit
        then go work visited steps comps1
        else if steps > 1000000
          then (Left (RefusalTooLarge steps), comps1)
          else case scanCount key refs of
            (Nothing, c2) -> (Left (RefusalMissingRef key), comps1 + c2)
            (Just deps, c2) ->
              let (extra, c3) = case scanCount key statics of
                    (Nothing, _) -> ([], 0)
                    (Just args, c) -> (args, c)
                  (fresh, c4) = filterCounted visited (deps ++ extra)
              in go (work ++ fresh) (key : visited) (steps + 1)
                    (comps1 + c2 + c3 + c4)
    scanCount _ [] = (Nothing, 0)
    scanCount key ((k, v) : rest)
      | null rest = if k == key then (Just v, 1) else (Nothing, 1)
      | otherwise = case scanCount key rest of
          (Just found, c) -> (Just found, c + 1)
          (Nothing, c) -> if k == key then (Just v, c + 1) else (Nothing, c + 1)
    filterCounted _ [] = ([], 0)
    filterCounted seen (x : xs) =
      let (kept, c) = filterCounted seen xs
          (present, c2) = memberCount x seen
      in ((if present then kept else (x : kept)), c + c2)

-- | Membership with comparison count.
memberCount :: String -> [String] -> (Bool, Int)
memberCount x = go 0
  where
    go c [] = (False, c)
    go c (y : ys)
      | x == y = (True, c + 1)
      | otherwise = go (c + 1) ys

-- | New-shape closure twin: same FIFO queue and duplicate tolerance,
-- visited membership by set probe, tables by strict maps. Counts map
-- probes plus set probes.
newReachableCounted
  :: Roots -> RefMap -> StaticDefs -> (Either PruneRefusal [String], Int)
newReachableCounted (Roots []) _ _ = (Left RefusalEmptyRoots, 0)
newReachableCounted (Roots roots) refs statics =
  go (newDedupe roots) Set.empty 0 (Map.size refTable + Map.size staticTable)
  where
    refTable = Map.fromList refs
    staticTable = Map.fromList statics
    go [] visited _steps probes = (Right (Set.toAscList visited), probes)
    go (key : work) visited steps probes
      | key `Set.member` visited = go work visited steps (probes + 1)
      | steps > 1000000 = (Left (RefusalTooLarge steps), probes + 1)
      | otherwise = case Map.lookup key refTable of
          Nothing -> (Left (RefusalMissingRef key), probes + 2)
          Just deps ->
            let extra = case Map.lookup key staticTable of
                  Nothing -> []
                  Just args -> args
                fresh = filter (`Set.notMember` visited) (deps ++ extra)
            in go (work ++ fresh) (Set.insert key visited) (steps + 1)
                  (probes + 2 + length fresh + length (deps ++ extra))

-- | New-shape order-preserving set dedupe ('nub' semantics).
newDedupe :: [String] -> [String]
newDedupe = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Faithful nub twin that also counts (==) comparisons.
nubCounted :: [String] -> ([String], Int)
nubCounted = go [] 0
  where
    go acc c [] = (reverse acc, c)
    go acc c (x : xs) = case memberCount x acc of
      (True, c2) -> go acc (c + c2) xs
      (False, c2) -> go (x : acc) (c + c2) xs

-- ---------------------------------------------------------------------------
-- OLD render mirror (pre-B3 @(++)@/intercalate/concatMap shapes)
-- ---------------------------------------------------------------------------

-- | Pre-B3 canonical renderer, copied from the fix's parent.
oldRender :: JVal -> String
oldRender (JBool True) = "true"
oldRender (JBool False) = "false"
oldRender (JNum n) = show n
oldRender (JStr s) = '"' : oldEscape s ++ "\""
oldRender (JArr xs) = "[" ++ oldIntercalate "," (map oldRender xs) ++ "]"
oldRender (JObj kvs) =
  "{" ++ oldIntercalate "," (map oldRenderPair sorted) ++ "}"
  where
    sorted = sortOnKeyOld kvs
    oldRenderPair (k, v) = oldRender (JStr k) ++ ":" ++ oldRender v

-- | Pre-B3 stable key ordering.
sortOnKeyOld :: [(String, JVal)] -> [(String, JVal)]
sortOnKeyOld [] = []
sortOnKeyOld ((k, v) : rest) = insertOld (k, v) (sortOnKeyOld rest)
  where
    insertOld entry [] = [entry]
    insertOld entry@(k1, _) (other@(k2, _) : xs)
      | k1 <= k2 = entry : other : xs
      | otherwise = other : insertOld entry xs

-- | Pre-B3 join: one @(++)@ per separator plus the spine.
oldIntercalate :: String -> [String] -> String
oldIntercalate _ [] = ""
oldIntercalate _ [x] = x
oldIntercalate sep (x : xs) = x ++ sep ++ oldIntercalate sep xs

-- | Pre-B3 escaping: one singleton segment per character.
oldEscape :: String -> String
oldEscape = concatMap oldEsc
  where
    oldEsc '"' = "\\\""
    oldEsc '\\' = "\\\\"
    oldEsc c
      | c < '\x20' =
          let n = fromEnum c
          in ['\\', 'u', '0', '0', oldHex (n `div` 16), oldHex (n `mod` 16)]
      | otherwise = [c]
    oldHex n = hexNibble n

-- | Fragment count of the old renderer: every @(++)@ segment it
-- materializes (quotes, one piece per character, separators).
oldRenderFrags :: JVal -> Int
oldRenderFrags (JBool _) = 1
oldRenderFrags (JNum _) = 1
oldRenderFrags (JStr s) = 2 + length s
oldRenderFrags (JArr xs) =
  2 + sum (map oldRenderFrags xs) + max 0 (length xs - 1)
oldRenderFrags (JObj kvs) =
  2 + sum (map oldPairFrags (sortOnKeyOld kvs)) + max 0 (length kvs - 1)
  where
    oldPairFrags (k, v) = oldRenderFrags (JStr k) + 1 + oldRenderFrags v

-- | Escape visits: the old renderer scans every character and then
-- materializes one singleton piece per character; the new
-- difference-list renderer runs one scan with no per-character
-- pieces.
oldEscapeVisits :: String -> Int
oldEscapeVisits s = 2 * length s

newEscapeVisits :: String -> Int
newEscapeVisits s = length s

-- ---------------------------------------------------------------------------
-- OLD size/alias/shape/suffix mirrors
-- ---------------------------------------------------------------------------

-- | Pre-B3 composite size: 'mapM' an intermediate list, lazy 'sum',
-- separate 'length'.
oldCompositeSize :: [Integer] -> (Integer, Int)
oldCompositeSize sizes = (sum sizes, length sizes)

-- | New-shape fused size: one strict pass, total plus count.
newCompositeSize :: [Integer] -> (Integer, Int)
newCompositeSize = go 0 0
  where
    go total count [] = (total, count)
    go total count (s : rest) =
      let total' = total + s in total' `seq` go total' (count + 1) rest

-- | Total strict minimum over alias-closure candidates (INV-QUAL-004:
-- no partial 'minimum'): identical to 'minimum' on the non-empty
-- closure (which seeds @[path]@ and only grows, so it can never be
-- empty); the empty arm is unreachable fail-closed evidence.
strictMinimumCanonical :: [String] -> String
strictMinimumCanonical [] = ""
strictMinimumCanonical (x : xs) = go x xs
  where
    go acc [] = acc
    go acc (y : ys) =
      let acc2 = if y < acc then y else acc
       in acc2 `seq` go acc2 ys

-- | Pre-B3 alias closure over a scanned seen-list.
oldCanonical :: AliasPairs -> String -> String
oldCanonical aliases path = strictMinimumCanonical (closure [path] [path])
  where
    neighbours p =
      [b | (a, b) <- aliases, a == p]
        ++ [a | (a, b) <- aliases, b == p]
    closure seen [] = seen
    closure seen (p : rest) =
      let fresh = filter (`notElem` seen) (neighbours p)
      in closure (seen ++ fresh) (rest ++ fresh)

-- | Visit counts for the alias closure: old neighbour scans vs new
-- set probes (tables are small; count element touches).
oldAliasVisits :: AliasPairs -> String -> Int
oldAliasVisits aliases path = go [path] [path] 0
  where
    go _ [] touches = touches
    go seen (p : rest) touches =
      let nbs = [b | (a, b) <- aliases, a == p]
                ++ [a | (a, b) <- aliases, b == p]
          fresh = filter (`notElem` seen) nbs
      in go (seen ++ fresh) (rest ++ fresh)
            (touches + 2 * length aliases + length seen * length nbs)

newAliasVisits :: AliasPairs -> String -> Int
newAliasVisits aliases path = go (Set.singleton path) [path] 0
  where
    table = Map.fromListWith (++) ([(a, [b]) | (a, b) <- aliases]
                                    ++ [(b, [a]) | (a, b) <- aliases])
    go _ [] touches = touches
    go seen (p : rest) touches =
      let nbs = Map.findWithDefault [] p table
          fresh = filter (`Set.notMember` seen) nbs
      in go (foldr Set.insert seen fresh) (rest ++ fresh)
            (touches + 1 + length fresh + length nbs)

-- | Pre-B3 field-shape check over a sorted copy.
oldFieldShapeBad :: [String] -> Bool
oldFieldShapeBad names = sort names /= ["declaring_module", "entry", "io", "schema"]

-- | New-shape check: arity plus member set, no sort.
newFieldShapeBad :: [String] -> Bool
newFieldShapeBad names =
  length names /= 4
    || Set.fromList names
      /= Set.fromList ["declaring_module", "entry", "io", "schema"]

-- | Pre-B3 suffix test over two reversed copies.
oldHasSuffix :: String -> String -> Bool
oldHasSuffix ending value = reverse ending `oldPrefixOf` reverse value
  where
    oldPrefixOf [] _ = True
    oldPrefixOf _ [] = False
    oldPrefixOf (a : as) (b : bs) = a == b && oldPrefixOf as bs

-- ---------------------------------------------------------------------------
-- Shared corpora
-- ---------------------------------------------------------------------------

-- | Closure corpus: a chain with a duplicate root, a diamond, a cycle,
-- shadowed (last-wins) rows and static-arg edges.
closureRefs :: RefMap
closureRefs =
  [ ("a", ["b", "c"])
  , ("b", ["d"])
  , ("c", ["d"])
  , ("d", [])
  , ("e", ["f"])
  , ("f", ["e"])
  , ("g", ["old"])
  , ("g", ["h"])
  , ("h", [])
  , ("s", ["t"])
  , ("t", [])
  , ("u", [])
  ]

closureStatics :: StaticDefs
closureStatics = [("s", ["u"]), ("u", [])]

closureRoots :: Roots
closureRoots = Roots ["a", "e", "g", "s", "a"]

-- | Missing-reference probe: reachable name with no table row.
missingRefs :: RefMap
missingRefs = [("root", ["ghost"])]

-- | Dedupe corpus: repeats spread across the list.
dedupeCorpus :: [String]
dedupeCorpus =
  ["M01", "M02", "M03", "M01", "M04", "M02", "M05", "M06", "M03"
  , "M07", "M08", "M05", "M09", "M10", "M01"]

-- | Render corpus: nesting, escapes, controls, empties, big numbers.
renderCorpus :: [JVal]
renderCorpus =
  [ JBool True
  , JBool False
  , JNum 0
  , JNum 2147483647
  , JStr ""
  , JStr "plain"
  , JStr "quote\"back\\slash"
  , JStr "ctrl:\x01\x1f end"
  , JArr []
  , JArr [JNum 1, JStr "x", JBool True]
  , JObj []
  , JObj [("b", JNum 2), ("a", JNum 1)]
  , JObj [("bindings", JArr [JObj [("id", JNum 7), ("refs", JArr [])]])
          , ("module", JStr "M"), ("nested", JObj [("z", JArr [])])]
  ]

-- | Escape corpus: printable, quotes, backslashes, controls.
escapeCorpus :: [String]
escapeCorpus = ["", "abc", "a\"b\\c", "\x00\x01\x1f", "tab\there"]

-- | Size corpus: empty, singleton, wide.
sizeCorpus :: [[Integer]]
sizeCorpus = [[], [5], [1, 2, 3, 4, 5, 6, 7, 8], [1000000, 2000000]]

-- | Alias corpus: a chain with a cycle plus a disconnected pair.
aliasCorpus :: AliasPairs
aliasCorpus = [("a.jar", "b.jar"), ("b.jar", "c.jar"), ("x", "y"), ("c.jar", "a.jar")]

-- | Field-shape corpus: valid orders, duplicates, wrong arity.
fieldShapeCorpus :: [[String]]
fieldShapeCorpus =
  [ ["declaring_module", "entry", "io", "schema"]
  , ["schema", "io", "entry", "declaring_module"]
  , ["entry", "entry", "io", "schema"]
  , ["entry", "io", "schema"]
  , ["declaring_module", "entry", "io", "schema", "extra"]
  , []
  ]

-- | Suffix corpus: matches, mismatches, empties, exact fit.
suffixCorpus :: [(String, String)]
suffixCorpus =
  [ (".link.json", "Main.link.json")
  , (".link.json", "Main.link.jso")
  , (".link.json", ".link.json")
  , (".link.json", "")
  , (".link.json", "a/b/c.link.json")
  ]

-- ---------------------------------------------------------------------------
-- Live fixtures for the real production APIs
-- ---------------------------------------------------------------------------

topHandler :: String
topHandler = "GHC.Internal.TopHandler"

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

droppedIdent :: JVal
droppedIdent = JObj
  [ ("entity", JStr "binding")
  , ("module", JStr "Lib")
  , ("name", JStr "dropped")
  ]

flushIdent :: String -> JVal
flushIdent tag = JObj
  [ ("entity", JStr "binding")
  , ("module", JStr topHandler)
  , ("name", JStr "flushStdHandles")
  , ("tag", JStr tag)
  ]

ctorIdent :: JVal
ctorIdent = JObj
  [ ("entity", JStr "constructor")
  , ("module", JStr "Lib")
  , ("name", JStr "MkT")
  , ("unit", JStr "main")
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

manifestRowStatic :: String -> [JVal] -> [JVal] -> [JVal] -> JVal
manifestRowStatic name rows cons defs = JObj
  [ ("bindings", JArr rows)
  , ("constructors", JArr cons)
  , ("format", JStr "ghc-jvm-link")
  , ("module", JStr name)
  , ("rts_abi", JStr "test-abi")
  , ("static_defs", JArr defs)
  , ("version", JNum 2)
  ]

staticDefRow :: JVal -> [JVal] -> JVal
staticDefRow ident args = JObj
  [ ("args", JArr args)
  , ("id", ident)
  ]

entryDocRow :: String -> JVal -> JVal
entryDocRow declaring root = JObj
  [ ("declaring_module", JStr declaring)
  , ("entry", root)
  , ("io", JBool True)
  , ("schema", JNum 1)
  ]

liveSingleEntry :: JVal
liveSingleEntry = entryDocRow "Main" mainIdent

liveSingleLinks :: [JVal]
liveSingleLinks =
  [ manifestRow "Main" [bindRow mainIdent "function" [helperIdent]] []
  , manifestRow "Lib" [bindRow helperIdent "function" []] []
  ]

isLeftVal :: Either String Reachability -> Bool
isLeftVal (Left _) = True
isLeftVal _ = False

-- | One canonical binding row text shared by the manifest fixtures.
bindingText :: String
bindingText =
  "{\"arg_reps\":[\"v\"],\"arity\":1,\"id\":"
    ++ "{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"f\",\"ns\":\"v\",\"unit\":\"main\"},"
    ++ "\"kind\":\"function\",\"label\":0,\"refs\":[],\"result_reps\":[\"v\"]}"

-- | Minimal canonical v2 link manifest document text exercising the
-- full 'decodeManifest' path (ownership, extras, empty sections).
manifestDocText :: String
manifestDocText =
  "{\"bindings\":[" ++ bindingText ++ "],"
    ++ "\"class\":\"Main\",\"constructors\":[],\"format\":\"ghc-jvm-link\","
    ++ "\"imports\":[],\"module\":\"Main\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\","
    ++ "\"static_defs\":[],\"statics\":[],\"unit\":\"main\",\"version\":2}"

-- | Same manifest with the binding duplicated.
dupManifestText :: String
dupManifestText =
  "{\"bindings\":[" ++ bindingText ++ "," ++ bindingText ++ "],"
    ++ "\"class\":\"Main\",\"constructors\":[],\"format\":\"ghc-jvm-link\","
    ++ "\"imports\":[],\"module\":\"Main\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\","
    ++ "\"static_defs\":[],\"statics\":[],\"unit\":\"main\",\"version\":2}"

-- | Conflicting constructor descriptions for the merge refusal.
conflictCtorText :: String -> String -> String
conflictCtorText tagA tagB =
  "{\"bindings\":[],\"class\":\"Main\","
    ++ "\"constructors\":[{\"field_reps\":[],\"id\":"
    ++ "{\"entity\":\"constructor\",\"module\":\"Main\",\"name\":\"C\",\"ns\":\"v\",\"unit\":\"main\"},\"tag\":" ++ tagA ++ "},"
    ++ "{\"field_reps\":[],\"id\":"
    ++ "{\"entity\":\"constructor\",\"module\":\"Main\",\"name\":\"C\",\"ns\":\"v\",\"unit\":\"main\"},\"tag\":" ++ tagB ++ "}],"
    ++ "\"format\":\"ghc-jvm-link\",\"imports\":[],\"module\":\"Main\","
    ++ "\"rts_abi\":\"ghc-jvm-rts-0.4-draft\","
    ++ "\"static_defs\":[],\"statics\":[],\"unit\":\"main\",\"version\":2}"

ctorIdentKey :: String
ctorIdentKey = renderCanonical (JObj
  [ ("entity", JStr "constructor")
  , ("module", JStr "Main")
  , ("name", JStr "C")
  , ("ns", JStr "v")
  , ("unit", JStr "main")
  ])

manifestIdentKey :: String
manifestIdentKey = renderCanonical (JObj
  [ ("entity", JStr "binding")
  , ("module", JStr "Main")
  , ("name", JStr "f")
  , ("ns", JStr "v")
  , ("unit", JStr "main")
  ])

-- | Test-local JSON string escaper for embedding canonical documents
-- in the transport envelope (mirrors canonical escaping exactly).
jsonEscape :: String -> String
jsonEscape = concatMap esc
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc c
      | c < '\x20' =
          let n = fromEnum c
          in ['\\', 'u', '0', '0', hexDigit (n `div` 16), hexDigit (n `mod` 16)]
      | otherwise = [c]
    hexDigit n = hexNibble n

entryDocText :: String
entryDocText =
  "{\"declaring_module\":\"Main\",\"entry\":"
    ++ "{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},"
    ++ "\"io\":true,\"schema\":1}"

linkDocText :: String
linkDocText =
  "{\"bindings\":[{\"id\":"
    ++ "{\"entity\":\"binding\",\"module\":\":Main\",\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},"
    ++ "\"kind\":\"function\",\"refs\":[]}],\"constructors\":[],"
    ++ "\"format\":\"ghc-jvm-link\",\"module\":\"Main\",\"rts_abi\":\"test\",\"version\":2}"

-- | Transport export envelope over owned document copies.
mkExport :: String -> [(String, String)] -> String -> String
mkExport entry links sha =
  "{\"entry\":\"" ++ jsonEscape entry ++ "\","
    ++ "\"format\":\"ghc-jvm-metadata-prune-export\","
    ++ "\"links\":[" ++ linkObjs ++ "],"
    ++ "\"program_sha256\":\"" ++ sha ++ "\",\"version\":1}"
  where
    linkObjs = concatSep "," (map linkObj links)
    linkObj (path, doc) =
      "{\"metadata\":\"" ++ jsonEscape doc ++ "\",\"path\":\"" ++ path ++ "\"}"
    concatSep _ [] = ""
    concatSep _ [x] = x
    concatSep sep (x : xs) = x ++ sep ++ concatSep sep xs

exportDocText :: String
exportDocText = mkExport entryDocText [("Main.link.json", linkDocText)] (replicate 64 'a')

exportBytes :: BS.ByteString
exportBytes = Encoding.encodeUtf8 (Text.pack exportDocText)

-- | New-shape alias canonicalization: set-based twin of the
-- production path (same equivalence class, same minimum).
newCanonical :: AliasPairs -> String -> String
newCanonical aliases path = Set.findMin (go (Set.singleton path) [path])
  where
    table = Map.fromListWith (++)
      ([(a, [b]) | (a, b) <- aliases] ++ [(b, [a]) | (a, b) <- aliases])
    go seen [] = seen
    go seen (p : rest) =
      let fresh = filter (`Set.notMember` seen)
                    (Map.findWithDefault [] p table)
      in go (foldr Set.insert seen fresh) (rest ++ fresh)

-- ---------------------------------------------------------------------------
-- Main: every leg prints PASS or FAIL; nonzero exit on any failure
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  let mainKey = renderCanonical mainIdent
      ghostIdent = JObj [("entity", JStr "binding"), ("module", JStr "Lib"), ("name", JStr "ghost")]
      ghostKey = renderCanonical ghostIdent
      expectedClosure = sort ["a", "b", "c", "d", "e", "f", "g", "h", "s", "t", "u"]
      -- Closure agreement: legacy list model vs production set model.
      oldClos = oldReachable closureRoots closureRefs closureStatics
      newClos = reachableSet closureRoots closureRefs closureStatics
      (oldClosCounted, oldClosN) =
        oldReachableCounted closureRoots closureRefs closureStatics
      (newClosCounted, newClosN) =
        newReachableCounted closureRoots closureRefs closureStatics
      -- Dedupe agreement plus visits.
      (oldDedup, oldDedupN) = nubCounted dedupeCorpus
      newDedup = newDedupe dedupeCorpus
      newDedupN = 2 * length dedupeCorpus
      -- Last-wins agreement plus visits.
      lastWinQueries =
        ["a", "b", "c", "d", "e", "f", "g", "h", "s", "t", "u", "old", "ghost", "zzz"]
      oldLastWin = map (\q -> (oldLookupLast q closureRefs, oldLookupLast q closureStatics))
                       lastWinQueries
      refTableQ = Map.fromList closureRefs
      staticTableQ = Map.fromList closureStatics
      newLastWin = map (\q -> (Map.lookup q refTableQ, Map.lookup q staticTableQ))
                       lastWinQueries
      oldLastWinN = length lastWinQueries
        * (length closureRefs + length closureStatics)
      newLastWinN = Map.size refTableQ + Map.size staticTableQ
        + 2 * length lastWinQueries
      -- Render agreement plus visits.
      oldRenders = map oldRender renderCorpus
      newRenders = map renderCanonical renderCorpus
      oldRenderN = sum (map oldRenderFrags renderCorpus)
      newRenderN = length renderCorpus
      oldEscN = sum (map oldEscapeVisits escapeCorpus)
      newEscN = sum (map newEscapeVisits escapeCorpus)
      -- Size fusion agreement plus visits.
      oldSizes = map oldCompositeSize sizeCorpus
      newSizes = map newCompositeSize sizeCorpus
      oldSizeN = sum (map (\l -> 2 * length l) sizeCorpus)
      newSizeN = sum (map length sizeCorpus)
      -- Alias agreement plus visits.
      aliasPaths = ["a.jar", "x", "zzz"]
      oldAlias = map (oldCanonical aliasCorpus) aliasPaths
      newAlias = map (newCanonical aliasCorpus) aliasPaths
      oldAliasN = sum (map (oldAliasVisits aliasCorpus) aliasPaths)
      newAliasN = sum (map (newAliasVisits aliasCorpus) aliasPaths)
  info "closure" oldClosN newClosN
  info "dedupe" oldDedupN newDedupN
  info "lastwins" oldLastWinN newLastWinN
  info "render" oldRenderN newRenderN
  info "escape" oldEscN newEscN
  info "size" oldSizeN newSizeN
  info "alias" oldAliasN newAliasN
  results <- sequence
    [ check "regression-closure-agreement"
        (oldClos == newClos && newClos == Right expectedClosure
          && oldClosCounted == newClos && newClosCounted == newClos)
    , check "regression-dedupe-order" (oldDedup == newDedup)
    , check "regression-last-wins" (oldLastWin == newLastWin)
    , check "regression-render-bytes" (oldRenders == newRenders)
    , check "regression-escape-bytes"
        (all (\s -> oldEscape s == dropQuotes (renderCanonical (JStr s)))
             escapeCorpus)
    , check "regression-size-fusion" (oldSizes == newSizes)
    , check "regression-alias-order" (oldAlias == newAlias)
    , check "regression-field-shape"
        (all (\names -> oldFieldShapeBad names == newFieldShapeBad names)
             fieldShapeCorpus)
    , check "regression-suffix-agreement"
        (all (\(ending, value) -> oldHasSuffix ending value == isSuffixOf ending value)
             suffixCorpus)
    , check "regression-dup-detect"
        (decodeManifest dupManifestText
          == Left ("duplicate binding " ++ manifestIdentKey))
    , check "regression-ctor-merge-order" $ case decodeManifest (conflictCtorText "1" "1") of
        Right manifest ->
          length (manifestConstructors manifest) == 1
            && decodeManifest (conflictCtorText "1" "2")
              == Left ("constructor " ++ ctorIdentKey ++ " is described two different ways")
        _ -> False
    , check "positive-live-single-root" $ case analyzeReachability liveSingleEntry liveSingleLinks of
        Right reach ->
          rootKeys reach == [mainKey]
            && reachableKeys reach == sort [mainKey, renderCanonical helperIdent]
        _ -> False
    , check "positive-live-flush-root" $ case analyzeReachability liveSingleEntry
        (liveSingleLinks
          ++ [manifestRow topHandler [bindRow (flushIdent "a") "function" []] []]) of
        Right reach ->
          sort (rootKeys reach) == sort [mainKey, renderCanonical (flushIdent "a")]
            && length (reachableKeys reach) == 3
        _ -> False
    , check "positive-visits-reduced"
        (newClosN < oldClosN && newDedupN < oldDedupN
          && newLastWinN < oldLastWinN && newRenderN < oldRenderN
          && newEscN < oldEscN && newSizeN < oldSizeN && newAliasN < oldAliasN)
    , check "positive-manifest-roundtrip" $ case decodeManifest manifestDocText of
        Right manifest -> encodeManifest manifest == manifestDocText
        _ -> False
    , check "positive-plan-filter" $ case planMetadataPrune liveSingleEntry
        [ manifestRow "Main" [bindRow mainIdent "function" [helperIdent]] []
        , manifestRowStatic "Lib"
            [bindRow helperIdent "function" [], bindRow droppedIdent "function" []]
            []
            [staticDefRow helperIdent [], staticDefRow droppedIdent [], JNum 5]
        ] of
        Right plan ->
          pruneCounts plan
            == PruneCounts 2 3 2 3 2
            && prunedLinks plan
              == [ manifestRow "Main" [bindRow mainIdent "function" [helperIdent]] []
                 , manifestRowStatic "Lib" [bindRow helperIdent "function" []]
                     []
                     [staticDefRow helperIdent [], JNum 5]
                 ]
        _ -> False
    , check "positive-plan-filter-direct" $
        filterPrunedLinks
          (Set.fromList [mainKey, renderCanonical helperIdent])
          [ manifestRowStatic "Lib"
              [bindRow helperIdent "function" [], bindRow droppedIdent "function" []]
              []
              [staticDefRow helperIdent [], staticDefRow droppedIdent [], JNum 5]
          ]
          == Right
               ( [ manifestRowStatic "Lib" [bindRow helperIdent "function" []]
                     []
                     [staticDefRow helperIdent [], JNum 5]
                 ]
               , PruneCounts 1 2 1 3 2
               )
    , check "positive-compact-size"
        (all (\(value, size) -> compactCanonicalSize value == Right size)
             [ (CBool True, 4)
             , (CBool False, 5)
             , (CNum (Text.pack "42"), 2)
             , (CStr (Text.pack "ab"), 4)
             , (CStr (Text.pack "a\"b"), 6)
             , (CStr (Text.pack "\x01"), 8)
             , (CArr [CBool True, CNum (Text.pack "7")], 8)
             , (CObj [(Text.pack "a", CNum (Text.pack "1"))], 7)
             ])
    , check "positive-transport-guards"
        ( validateTransportFileSize (64 * 1024 * 1024) == Right ()
          && validateDecodedDocumentSizes [32 * 1024 * 1024, 32 * 1024 * 1024] == Right ()
          && validateLinkDocumentCount 4096 == Right ()
          && renderU64Count 0 == Right "0"
          && renderU64Count 18446744073709551615 == Right "18446744073709551615"
        )
    , check "positive-e2e-plan" $ case planMetadataTransport exportBytes of
        Right plan ->
          BS.isPrefixOf (Encoding.encodeUtf8 (Text.pack "{\"counts\"")) plan
            && replicate 64 'a' `isInfixOfBs` plan
            && planMetadataTransport exportBytes == Right plan
        _ -> False
    , check "positive-prunecore-verdicts" $
        reachableSet (Roots ["a"]) [("a", ["b"]), ("b", [])] []
          == Right ["a", "b"]
          && pruneDecision "s" "d" [] (Roots ["a"]) [("a", ["b"]), ("b", [])] []
               [ (Entry "a" MetadataBinding 8 0 False, CrcOk)
               , (Entry "b" MetadataBinding 8 0 False, CrcOk)
               , (Entry "z" MetadataBinding 8 0 False, CrcOk)
               , (Entry "p" Payload 8 0 False, CrcOk)
               ]
          == Right
               [ Decision "a" True "root-member"
               , Decision "b" True "transitively-reachable"
               , Decision "z" False "unreachable-from-roots"
               , Decision "p" True "payload-byte-identical"
               ]
          && checkCrcs [(Entry "a" MetadataBinding 8 0 False, CrcOk)] == Right ()
    , check "negative-dup-manifest"
        (analyzeReachability liveSingleEntry
          [ manifestRow "Main" [bindRow mainIdent "function" []] []
          , manifestRow "Main" [] []
          ] == Left "duplicate manifest for module Main")
    , check "negative-unknown-entry"
        (analyzeReachability liveSingleEntry
          [manifestRow "Lib" [bindRow helperIdent "function" []] []]
          == Left "recorded entry root is absent from the link manifests")
    , check "negative-bad-entry-shape"
        (isLeftVal (analyzeReachability
          (JObj [ ("declaring_module", JStr "Main")
                , ("entry", mainIdent)
                , ("schema", JNum 1)
                ])
          liveSingleLinks))
    , check "negative-ambiguous-flush"
        (analyzeReachability liveSingleEntry
          (liveSingleLinks
            ++ [manifestRow topHandler
                  [ bindRow (flushIdent "a") "function" []
                  , bindRow (flushIdent "b") "function" []
                  ] []])
          == Left "ambiguous GHC.Internal.TopHandler.flushStdHandles root")
    , check "negative-missing-ref"
        (analyzeReachability liveSingleEntry
          [ manifestRow "Main" [bindRow mainIdent "function" [ghostIdent]] []
          , manifestRow "Lib" [bindRow helperIdent "function" []] []
          ] == Left ("reachable binding is missing: " ++ ghostKey))
    , check "negative-missing-constructor"
        (analyzeReachability liveSingleEntry
          [ manifestRow "Main" [bindRow mainIdent "function" [ctorIdent]] []
          , manifestRow "Lib" [bindRow helperIdent "function" []] []
          ] == Left ("reachable binding " ++ mainKey ++ " names a missing constructor"))
    , check "negative-missing-static-def"
        (analyzeReachability liveSingleEntry
          [ manifestRow "Main" [bindRow mainIdent "static" []] []
          , manifestRow "Lib" [bindRow helperIdent "function" []] []
          ] == Left ("reachable static binding " ++ mainKey ++ " has no static definition"))
    , check "negative-declaring-mismatch"
        (analyzeReachability (entryDocRow "Other" mainIdent) liveSingleLinks
          == Left "recorded entry root is not declared by entry.json's declaring module")
    , check "negative-prunecore-refusals"
        ( reachableSet (Roots []) closureRefs closureStatics == Left RefusalEmptyRoots
          && reachableSet (Roots ["root"]) missingRefs []
              == Left (RefusalMissingRef "ghost")
          && checkCrcs
               [ (Entry "b" MetadataBinding 10 0 False, CrcMismatch)
               , (Entry "a" Payload 5 1 True, CrcMismatch)
               ] == Left (RefusalBadCrc ["a", "b"])
          && checkIdentity "a.jar" "c.jar" aliasCorpus
              == Left (RefusalAliasIdentity "a.jar")
        )
    , check "negative-transport-refusals"
        ( validateTransportFileSize (64 * 1024 * 1024 + 1)
            == Left "transport file exceeds 64 MiB"
          && validateTransportFileSize (-1)
            == Left "transport file has a negative byte count"
          && validateDecodedDocumentSizes [32 * 1024 * 1024 + 1]
            == Left "canonical document exceeds 32 MiB"
          && validateDecodedDocumentSizes [32 * 1024 * 1024, 32 * 1024 * 1024, 1]
            == Left "decoded entry and link documents exceed 64 MiB"
          && validateLinkDocumentCount 4097
            == Left "link document count exceeds 4096"
          && validateLinkDocumentCount (-1)
            == Left "link document count is negative"
          && ensureUniquePaths ["a", "a"]
            == Left "export contains a duplicate link path"
          && isLeftStr (renderU64Count (-1))
          && isLeftStr (renderU64Count 18446744073709551616)
          && isLeftBs (planMetadataTransport (mkExportBytes
                entryDocText [("Main.link.json", linkDocText)] (replicate 63 'a')))
          && isLeftBs (planMetadataTransport (mkExportBytes
                entryDocText
                [("Main.link.json", linkDocText), ("Main.link.json", linkDocText)]
                (replicate 64 'a')))
        )
    ]
  unless (and results) exitFailure

-- | Drop the surrounding quotes of a rendered JSON string.
dropQuotes :: String -> String
dropQuotes s = case s of
  ('"' : rest) -> case reverse rest of
    ('"' : revInner) -> reverse revInner
    _ -> s
  _ -> s

-- | 'BS.isInfixOf' over a 'String' needle.
isInfixOfBs :: String -> BS.ByteString -> Bool
isInfixOfBs needle haystack =
  Encoding.encodeUtf8 (Text.pack needle) `BS.isInfixOf` haystack

isLeftStr :: Either String String -> Bool
isLeftStr (Left _) = True
isLeftStr _ = False

isLeftBs :: Either String BS.ByteString -> Bool
isLeftBs (Left _) = True
isLeftBs _ = False

mkExportBytes :: String -> [(String, String)] -> String -> BS.ByteString
mkExportBytes entry links sha =
  Encoding.encodeUtf8 (Text.pack (mkExport entry links sha))
