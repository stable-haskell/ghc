-- SPDX-License-Identifier: Apache-2.0
-- | Stackage 9.14 snapshot data model: target profile, package entries,
-- canonical JSON emission and parsing.
--
-- Hash provenance is labeled per entry ('INV-TEST-002'): Stackage
-- @snapshot.yaml@ pantry-tree hashes are content-tree hashes, NOT sdist
-- hashes; sdist SHA-256 values come only from pinned nix files or the
-- prefetch manifest and are recorded as SRI @sha256-...@ or nix base32.
module StackageSnapshotModel
  ( TargetProfile (..)
  , defaultTargetProfile
  , HashKind (..)
  , PackageSource (..)
  , PackageEntry (..)
  , Snapshot (..)
  , emptySnapshot
  , jsonEscape
  , jsonEscapeShowS
  , qShowS
  , emitEntry
  , emitEntryShowS
  , emitSnapshotJson
  , parseSnapshotJson
  , entryKey
  , nubOrd
  , hexDigits
  , hexDigitAt
  ) where

import Data.Char (isDigit)
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Ord (comparing)

-- Note [B3 Stackage Driver Perf]
--   JSON escaping and canonical snapshot rendering were left-nested
--   '(++)' folds (O(N^2) on large catalogs); both now use
--   difference-list ('ShowS') builders with a single pass per entry
--   (O(N log N) with the sorted-package order). Snapshot parsing
--   shares one field 'Map' per object instead of repeated linear
--   'lookup' probes. All bytes on the wire are identical. Zero new
--   flags.

-- | Order-preserving deduplication in O(N log N) via a 'Set' probe
-- (see Note [B3 Stackage Driver Perf]).
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Evaluation target for @if os()\/arch()\/impl()\/flag()@ conditionals.
data TargetProfile = TargetProfile
  { tpOS :: String
  , tpArch :: String
  , tpGhcVersion :: String
  } deriving (Eq, Show)

defaultTargetProfile :: TargetProfile
defaultTargetProfile = TargetProfile
  { tpOS = "darwin"
  , tpArch = "aarch64"
  , tpGhcVersion = "9.14"
  }

-- | Provenance of the recorded content hash. Never conflate kinds.
data HashKind
  = HashPantryTree
  | HashSdistSri
  | HashNixBase32
  | HashNone
  deriving (Eq, Show)

-- | Where a catalog entry came from.
data PackageSource
  = SourceSnapshotNightly
  | SourcePinnedNix
  | SourceTierPrefetch
  | SourceTestInfra
  deriving (Eq, Show)

data PackageEntry = PackageEntry
  { peName :: String
  , peVersion :: String
  , peHashKind :: HashKind
  , peHash :: String
  , peHashSize :: Maybe Integer
  , peSource :: PackageSource
  , peUrl :: Maybe String
  } deriving (Eq, Show)

entryKey :: PackageEntry -> String
entryKey e = peName e ++ "-" ++ peVersion e

data Snapshot = Snapshot
  { snapName :: String
  , snapUpstream :: String
  , snapCompiler :: String
  , snapPackages :: [PackageEntry]
  } deriving (Eq, Show)

emptySnapshot :: Snapshot
emptySnapshot = Snapshot
  { snapName = "stackage-914"
  , snapUpstream = ""
  , snapCompiler = "ghc-9.14"
  , snapPackages = []
  }

-- | Hex alphabet shared by 'jsonEscapeShowS'.
hexDigits :: String
hexDigits = "0123456789abcdef"

-- | Total hex-alphabet indexing via 'drop' plus a single 'uncons' step
-- (INV-QUAL-004): the @(i `mod` 16)@ residue is always a valid position
-- in the 16-character alphabet, so the @[]@ fallback (fail-closed
-- @'0'@) is unreachable; output is byte-identical.
hexDigitAt :: Int -> Char
hexDigitAt i = case drop (i `mod` 16) hexDigits of
  (c : _) -> c
  [] -> '0'

-- | JSON string escaping (RFC 8259) as a difference list (see Note
-- [B3 Stackage Driver Perf]): O(1) append per character.
jsonEscapeShowS :: String -> ShowS
jsonEscapeShowS = foldr (.) id . map esc
  where
    esc '"' = ("\\\"" ++)
    esc '\\' = ("\\\\" ++)
    esc '\n' = ("\\n" ++)
    esc '\r' = ("\\r" ++)
    esc '\t' = ("\\t" ++)
    esc c
      | c < ' ' = ("\\u" ++) . hex4 (fromEnum c)
      | otherwise = (c :)
    hex4 n =
      let d i = (hexDigitAt ((n `div` (16 ^ i)) `mod` 16) :)
       in foldr (.) id (map d ([3, 2, 1, 0] :: [Int]))

-- | JSON string escaping (RFC 8259).
jsonEscape :: String -> String
jsonEscape s = jsonEscapeShowS s ""

hashKindLabel :: HashKind -> String
hashKindLabel HashPantryTree = "pantry-tree"
hashKindLabel HashSdistSri = "sdist-sha256-sri"
hashKindLabel HashNixBase32 = "sdist-nix-base32"
hashKindLabel HashNone = "none"

sourceLabel :: PackageSource -> String
sourceLabel SourceSnapshotNightly = "snapshot-nightly"
sourceLabel SourcePinnedNix = "pinned-nix"
sourceLabel SourceTierPrefetch = "tier-prefetch"
sourceLabel SourceTestInfra = "test-infra"

-- | Quoted JSON string as a difference list (see Note [B3 Stackage
-- Driver Perf]).
qShowS :: String -> ShowS
qShowS s = ('"' :) . jsonEscapeShowS s . ('"' :)

emitEntryShowS :: PackageEntry -> ShowS
emitEntryShowS e =
  ("{" ++)
    . ("\"name\":" ++)
    . qShowS (peName e)
    . (",\"version\":" ++)
    . qShowS (peVersion e)
    . (",\"hashKind\":" ++)
    . qShowS (hashKindLabel (peHashKind e))
    . (",\"hash\":" ++)
    . qShowS (peHash e)
    . (",\"size\":" ++)
    . ((maybe "null" show (peHashSize e)) ++)
    . (",\"source\":" ++)
    . qShowS (sourceLabel (peSource e))
    . (",\"url\":" ++)
    . ((maybe "null" (\u -> qShowS u "") (peUrl e)) ++)
    . ("}" ++)

emitEntry :: PackageEntry -> String
emitEntry e = emitEntryShowS e ""

-- | Deterministic canonical JSON: packages sorted by (name, version).
-- Single-pass 'ShowS' rendering (see Note [B3 Stackage Driver Perf]).
emitSnapshotJson :: Snapshot -> String
emitSnapshotJson s = build ""
  where
    build =
      ("{" ++)
        . ("\"name\":" ++)
        . qShowS (snapName s)
        . (",\"upstream\":" ++)
        . qShowS (snapUpstream s)
        . (",\"compiler\":" ++)
        . qShowS (snapCompiler s)
        . (",\"packageCount\":" ++)
        . (show (length (snapPackages s)) ++)
        . (",\"packages\":[" ++)
        . renderEntries sorted
        . ("]}" ++)
    sorted = sortBy (comparing entryKey) (snapPackages s)
    renderEntries [] = id
    renderEntries (x : xs) = emitEntryShowS x . renderRest xs
    renderRest [] = id
    renderRest (y : ys) = ("," ++) . emitEntryShowS y . renderRest ys

-- ---------------------------------------------------------- minimal parser

data JsonVal
  = JStr String
  | JNum String
  | JNull
  | JArr [JsonVal]
  | JObj [(String, JsonVal)]
  deriving (Eq, Show)

parseJson :: String -> Either String JsonVal
parseJson s = case parseVal (skipWs s) of
  Just (v, rest)
    | all isWs rest -> Right v
    | otherwise -> Left ("trailing input: " ++ take 40 rest)
  Nothing -> Left "invalid JSON"
  where
    isWs c = c == ' ' || c == '\n' || c == '\r' || c == '\t'
    skipWs = dropWhile isWs

parseVal :: String -> Maybe (JsonVal, String)
parseVal ('"':cs) = fmap (\(x, r) -> (JStr x, r)) (parseStr cs)
parseVal ('{':cs) = fmap (\(x, r) -> (JObj x, r)) (parseObj (skip cs))
parseVal ('[':cs) = fmap (\(x, r) -> (JArr x, r)) (parseArr (skip cs))
parseVal s@(c:_)
  | c == '-' || isDigit c = Just (JNum (takeWhile numCh s), dropWhile numCh s)
  | take 4 s == "null" = Just (JNull, drop 4 s)
  | take 4 s == "true" = Just (JNum "1", drop 4 s)
  | take 5 s == "false" = Just (JNum "0", drop 5 s)
  | otherwise = Nothing
  where
    numCh x = isDigit x || x `elem` ("-+eE." :: String)
parseVal [] = Nothing

skip :: String -> String
skip = dropWhile (\c -> c == ' ' || c == '\n' || c == '\r' || c == '\t')

parseStr :: String -> Maybe (String, String)
parseStr = go []
  where
    go acc ('"':cs) = Just (reverse acc, cs)
    go acc ('\\':c:cs) = case c of
      '"' -> go ('"':acc) cs
      '\\' -> go ('\\':acc) cs
      '/' -> go ('/':acc) cs
      'n' -> go ('\n':acc) cs
      'r' -> go ('\r':acc) cs
      't' -> go ('\t':acc) cs
      _ -> go (c:acc) cs
    go acc (c:cs) = go (c:acc) cs
    go _ [] = Nothing

parseObj :: String -> Maybe ([(String, JsonVal)], String)
parseObj ('}':cs) = Just ([], cs)
parseObj s = do
  ('"':cs) <- Just s
  (k, r1) <- parseStr cs
  (':':r2) <- Just (skip r1)
  (v, r3) <- parseVal (skip r2)
  case skip r3 of
    (',':r4) -> fmap (\(xs, r) -> ((k, v):xs, r)) (parseObj (skip r4))
    ('}':r4) -> Just ([(k, v)], r4)
    _ -> Nothing

parseArr :: String -> Maybe ([JsonVal], String)
parseArr (']':cs) = Just ([], cs)
parseArr s = do
  (v, r1) <- parseVal s
  case skip r1 of
    (',':r2) -> fmap (\(xs, r) -> (v:xs, r)) (parseArr (skip r2))
    (']':r2) -> Just ([v], r2)
    _ -> Nothing

-- | Field probe over a strict object 'Map' (see Note [B3 Stackage
-- Driver Perf]): one 'Map.fromList' per object, O(log N) per field
-- instead of repeated linear 'lookup' scans.
lookupF :: String -> Map.Map String JsonVal -> Maybe JsonVal
lookupF = Map.lookup

objMap :: [(String, JsonVal)] -> Map.Map String JsonVal
objMap = Map.fromList

asStr :: JsonVal -> Maybe String
asStr (JStr s) = Just s
asStr _ = Nothing

parseHashKind :: String -> HashKind
parseHashKind "pantry-tree" = HashPantryTree
parseHashKind "sdist-sha256-sri" = HashSdistSri
parseHashKind "sdist-nix-base32" = HashNixBase32
parseHashKind _ = HashNone

parseSource :: String -> PackageSource
parseSource "pinned-nix" = SourcePinnedNix
parseSource "tier-prefetch" = SourceTierPrefetch
parseSource "test-infra" = SourceTestInfra
parseSource _ = SourceSnapshotNightly

-- Note [Total snapshot size parse]
-- The minimal lexer admits @-+eE.@ into 'JNum' lexemes, so a corrupt
-- snapshot record (@\"size\": -@, @\"size\": 1.5@) reaches 'parseEntry'
-- as a lexeme partial 'read' cannot parse. 'readEntrySize' parses the
-- lexeme totally and refuses with 'Left' instead of throwing.
readEntrySize :: String -> Either String Integer
readEntrySize x = case reads x of
  [(n, "")] -> Right n
  _ -> Left "entry.size"

parseEntry :: JsonVal -> Either String PackageEntry
parseEntry (JObj fs0) = do
  let fs = objMap fs0
  n <- maybe (Left "entry.name") Right (lookupF "name" fs >>= asStr)
  v <- maybe (Left "entry.version") Right (lookupF "version" fs >>= asStr)
  hk <- maybe (Left "entry.hashKind") Right (lookupF "hashKind" fs >>= asStr)
  h <- maybe (Left "entry.hash") Right (lookupF "hash" fs >>= asStr)
  -- See Note [Total snapshot size parse].
  sz <- case lookupF "size" fs of
    Just (JNum x) -> fmap Just (readEntrySize x)
    _ -> pure Nothing
  src <- maybe (Left "entry.source") Right (lookupF "source" fs >>= asStr)
  let url = lookupF "url" fs >>= asStr
  Right
    PackageEntry
      { peName = n
      , peVersion = v
      , peHashKind = parseHashKind hk
      , peHash = h
      , peHashSize = sz
      , peSource = parseSource src
      , peUrl = url
      }
parseEntry _ = Left "entry not an object"

-- | Parse canonical snapshot JSON back (round-trip for --resume/report).
parseSnapshotJson :: String -> Either String Snapshot
parseSnapshotJson s = do
  v <- parseJson s
  case v of
    JObj fs0 -> do
      let fs = objMap fs0
      n <- maybe (Left "snapshot.name") Right (lookupF "name" fs >>= asStr)
      u <- maybe (Left "snapshot.upstream") Right (lookupF "upstream" fs >>= asStr)
      c <- maybe (Left "snapshot.compiler") Right (lookupF "compiler" fs >>= asStr)
      arr <- maybe (Left "snapshot.packages") Right (lookupF "packages" fs)
      pkgs <- case arr of
        JArr xs -> mapM parseEntry xs
        _ -> Left "packages not an array"
      Right
        Snapshot
          { snapName = n
          , snapUpstream = u
          , snapCompiler = c
          , snapPackages = pkgs
          }
    _ -> Left "snapshot not an object"
