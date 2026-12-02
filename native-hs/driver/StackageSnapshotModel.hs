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
  , emitSnapshotJson
  , parseSnapshotJson
  , entryKey
  ) where

import Data.Char (isDigit)
import Data.List (intercalate, sortBy)
import Data.Ord (comparing)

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

-- | JSON string escaping (RFC 8259).
jsonEscape :: String -> String
jsonEscape = concatMap esc
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | c < ' ' = "\\u" ++ hex4 (fromEnum c)
      | otherwise = [c]
    hex4 n =
      let h = "0123456789abcdef"
          d i = [h !! ((n `div` (16 ^ i)) `mod` 16)]
       in concatMap d ([3, 2, 1, 0] :: [Int])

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

emitEntry :: PackageEntry -> String
emitEntry e =
  "{"
    ++ "\"name\":" ++ showQ (peName e)
    ++ ",\"version\":" ++ showQ (peVersion e)
    ++ ",\"hashKind\":" ++ showQ (hashKindLabel (peHashKind e))
    ++ ",\"hash\":" ++ showQ (peHash e)
    ++ ",\"size\":" ++ maybe "null" show (peHashSize e)
    ++ ",\"source\":" ++ showQ (sourceLabel (peSource e))
    ++ ",\"url\":" ++ maybe "null" showQ (peUrl e)
    ++ "}"
  where
    showQ s = "\"" ++ jsonEscape s ++ "\""

-- | Deterministic canonical JSON: packages sorted by (name, version).
emitSnapshotJson :: Snapshot -> String
emitSnapshotJson s =
  "{"
    ++ "\"name\":" ++ q (snapName s)
    ++ ",\"upstream\":" ++ q (snapUpstream s)
    ++ ",\"compiler\":" ++ q (snapCompiler s)
    ++ ",\"packageCount\":" ++ show (length (snapPackages s))
    ++ ",\"packages\":["
    ++ intercalate "," (map emitEntry sorted)
    ++ "]}"
  where
    q x = "\"" ++ jsonEscape x ++ "\""
    sorted = sortBy (comparing entryKey) (snapPackages s)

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

lookupF :: String -> [(String, JsonVal)] -> Maybe JsonVal
lookupF k = lookup k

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
parseEntry (JObj fs) = do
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
    JObj fs -> do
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
