-- SPDX-License-Identifier: Apache-2.0
-- | Immutable summary cache keyed by pre-inlining Core @H_sem@.
--
-- 'SemSummaryEntry' is the invalidation-free summary attached to one
-- @(H_sem, projIdx)@ slot: synthesized 'SemOptFacts', the canonical
-- unfolding bytes, an optional lowered @H_mstg@ link, and verification
-- 'PropertyReceipt' certificates. Entries are immutable: a changed
-- definition hashes differently and never mutates a cached entry, so
-- downstream SCCs reuse summaries with zero @.hi@ cascade
-- invalidation.
--
-- 'CoreSemCache' is a bounded in-memory LRU ('MVar'-guarded) with an
-- atomic write-temp-and-rename JSON disk level under
-- @\<cacheDir\>/sem/\<2-hex-shard\>/\<64-hex\>_\<projIdx\>.json@
-- (plus a @.sym.json@ 'SymbolEntry' sidecar). The disk layout
-- convention is shared with the @ghcd@ hook in
-- @native-hs/classfile-writer/PureCompilerDaemon.hs@
-- ('semDiskPath' there mirrors 'semEntryPath' here).
--
-- Pinned toolchain: GHC 9.14 with provisioned boot packages
-- @base@, @bytestring@, @containers@, @directory@ and @filepath@
-- only. No @aeson@, no handwritten crypto, no @ghc@ package
-- dependency (this module is importable from the daemon).
module CoreSemCache
  ( -- * Content hashes
    Hash256
  , hash256Bytes
  , hash256Hex
  , hash256FromHex
  , hash256FromBytes
  , zeroHash256
    -- * Summaries
  , SemOptFacts (..)
  , PropertyReceipt (..)
  , SemSummaryEntry (..)
  , SymbolEntry (..)
  , costCenterIdFor
    -- * Cache
  , CoreSemCache
  , newCoreSemCache
  , defaultMaxEntries
  , defaultMaxBytes
  , lookupSemCache
  , lookupSemSymbols
  , insertSemCache
  , cacheStats
    -- * Disk layout
  , semEntryPath
  , semSymPath
  , writeEntryDisk
  , readEntryDisk
    -- * JSON
  , encodeEntryJSON
  , decodeEntryJSON
  , encodeSymbolsJSON
  , decodeSymbolsJSON
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import qualified Data.ByteString as BS
import Data.Bits (shiftL, shiftR, xor, (.&.))
import Data.Char (ord)
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Word (Word64, Word8)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath ((</>))
import System.IO (hClose, hFlush)
import qualified System.IO as IO
import Control.Exception (SomeException, try)

-- ------------------------------------------------------------ hashes

-- | Raw 256-bit content hash. Exactly 32 bytes; use 'sha256' in
-- 'CoreSemHasher' to construct one (standard OS crypto only).
newtype Hash256 = Hash256 { hash256Bytes :: BS.ByteString }
  deriving (Eq, Ord)

instance Show Hash256 where
  show = hash256Hex

-- | 64 lowercase hex digits.
hash256Hex :: Hash256 -> String
hash256Hex (Hash256 bs) = concatMap hexByte (BS.unpack bs)
  where
    hexByte :: Word8 -> String
    hexByte w = [hexDig (w `shiftR` 4), hexDig (w .&. 0xf)]
    hexDig :: Word8 -> Char
    hexDig n
      | n < 10 = toEnum (ord '0' + fromIntegral n)
      | otherwise = toEnum (ord 'a' + fromIntegral n - 10)

-- | Parse 64 lowercase (or uppercase) hex digits.
hash256FromHex :: String -> Either String Hash256
hash256FromHex s
  | length s /= 64 = Left "Hash256: need exactly 64 hex digits"
  | otherwise = fmap (Hash256 . BS.pack) (go s)
  where
    go [] = Right []
    go (a : b : rest) = do
      hi <- hexVal a
      lo <- hexVal b
      more <- go rest
      return (fromIntegral (hi * 16 + lo) : more)
    go [_] = Left "Hash256: odd-length hex input"
    hexVal c
      | c >= '0' && c <= '9' = Right (ord c - ord '0')
      | c >= 'a' && c <= 'f' = Right (ord c - ord 'a' + 10)
      | c >= 'A' && c <= 'F' = Right (ord c - ord 'A' + 10)
      | otherwise = Left ("Hash256: bad hex digit: " ++ [c])

hash256FromBytes :: BS.ByteString -> Either String Hash256
hash256FromBytes bs
  | BS.length bs == 32 = Right (Hash256 bs)
  | otherwise = Left "Hash256: need exactly 32 bytes"

zeroHash256 :: Hash256
zeroHash256 = Hash256 (BS.replicate 32 0)

-- ------------------------------------------------------------ summaries

-- | Synthesized (manifest, pre-simplifier-honest) optimization facts.
-- Fields that only a simplifier run could know are left empty; they
-- are documented as such rather than fabricated.
data SemOptFacts = SemOptFacts
  { factArity :: !Int
    -- ^ Manifest value-lambda arity (leading @\\x ->@ count).
  , factIsWhnf :: !Bool
    -- ^ Syntactic value form (@Lam@, @Lit@, @Type@).
  , factOneShotArgs :: ![Int]
    -- ^ Empty pre-simplifier (one-shot info needs demand analysis).
  , factStrictArgs :: ![Int]
    -- ^ Empty pre-simplifier (strictness needs demand analysis).
  , factCprTag :: !(Maybe Int)
    -- ^ Nothing pre-simplifier (CPR needs worker/wrapper).
  , factInlineSize :: !Int
    -- ^ Canonical unfolding byte size (inlining budget input).
  } deriving (Show, Eq)

-- | Immutable verification certificate attached to @H_sem@.
data PropertyReceipt = PropertyReceipt
  { receiptProperty :: !String
  , receiptSeed :: !Word64
  , receiptNumTests :: !Int
  , receiptPassed :: !Bool
  } deriving (Show, Eq)

-- | Immutable per-slot summary entry.
data SemSummaryEntry = SemSummaryEntry
  { semHash :: !Hash256
  , semProjIdx :: !Int
  , semFacts :: !SemOptFacts
  , semUnfolding :: !BS.ByteString
  , semMstg :: !(Maybe Hash256)
  , semReceipts :: ![PropertyReceipt]
  } deriving (Show, Eq)

-- | One source-span row of the symbol sidecar.
data SymbolEntry = SymbolEntry
  { symCostCenterId :: !Word64
  , symUnit :: !String
  , symModule :: !String
  , symOcc :: !String
  , symNs :: !String
  , symFile :: !String
  , symLine1 :: !Int
  , symCol1 :: !Int
  , symLine2 :: !Int
  , symCol2 :: !Int
  , symSem :: !Hash256
  , symProj :: !Int
  } deriving (Show, Eq)

-- | Deterministic non-zero 64-bit @costCenterId@: big-endian
-- truncation of @H_sem@ XOR @projIdx@ (matching the Slice 3
-- convention), forced non-zero.
costCenterIdFor :: Hash256 -> Int -> Word64
costCenterIdFor (Hash256 bs) proj =
  let w = foldl (\acc b -> acc `shiftL` 8 + fromIntegral b) 0 (BS.unpack (BS.take 8 bs))
      mixed = w `xor` fromIntegral proj
  in if mixed == 0 then 1 else mixed

-- ------------------------------------------------------------ JSON

-- Minimal total JSON writer/parser pair (no @aeson@ dependency).
-- Objects use fixed field order; the parser accepts that order.

jsonStr :: String -> String
jsonStr s = '"' : concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | c < ' ' = "\\u" ++ hex4 (ord c)
      | otherwise = [c]
    hex4 n = map (hexDig . fromIntegral) [(n `div` 4096) `mod` 16, (n `div` 256) `mod` 16, (n `div` 16) `mod` 16, n `mod` 16 :: Int]
    hexDig :: Int -> Char
    hexDig d
      | d < 10 = toEnum (ord '0' + d)
      | otherwise = toEnum (ord 'a' + d - 10)

hexOfBytes :: BS.ByteString -> String
hexOfBytes bs = concatMap hb (BS.unpack bs)
  where
    hb w = [hd (w `shiftR` 4), hd (w .&. 0xf)]
    hd n
      | n < 10 = toEnum (ord '0' + fromIntegral n)
      | otherwise = toEnum (ord 'a' + fromIntegral n - 10)

bytesOfHex :: String -> Either String BS.ByteString
bytesOfHex s
  | odd (length s) = Left "odd-length hex"
  | otherwise = fmap BS.pack (go s)
  where
    go [] = Right []
    go (a : b : rest) = do
      hi <- hv a
      lo <- hv b
      more <- go rest
      return (fromIntegral (hi * 16 + lo) : more)
    go [_] = Left "odd-length hex tail"
    hv c
      | c >= '0' && c <= '9' = Right (ord c - ord '0')
      | c >= 'a' && c <= 'f' = Right (ord c - ord 'a' + 10)
      | c >= 'A' && c <= 'F' = Right (ord c - ord 'A' + 10)
      | otherwise = Left ("bad hex digit: " ++ [c])

encodeEntryJSON :: SemSummaryEntry -> BS.ByteString
encodeEntryJSON e =
  let f = semFacts e
      mstg = maybe "null" (jsonStr . hash256Hex) (semMstg e)
      cpr = maybe "null" show (factCprTag f)
      rec r =
        "{\"propertyId\":" ++ jsonStr (receiptProperty r)
        ++ ",\"seed\":" ++ show (receiptSeed r)
        ++ ",\"numTests\":" ++ show (receiptNumTests r)
        ++ ",\"passed\":" ++ (if receiptPassed r then "true" else "false") ++ "}"
      json =
        "{\"semHash\":" ++ jsonStr (hash256Hex (semHash e))
        ++ ",\"projIdx\":" ++ show (semProjIdx e)
        ++ ",\"arity\":" ++ show (factArity f)
        ++ ",\"isWhnf\":" ++ (if factIsWhnf f then "true" else "false")
        ++ ",\"oneShotArgs\":" ++ show (factOneShotArgs f)
        ++ ",\"strictArgs\":" ++ show (factStrictArgs f)
        ++ ",\"cprTag\":" ++ cpr
        ++ ",\"inlineSize\":" ++ show (factInlineSize f)
        ++ ",\"unfolding\":\"" ++ hexOfBytes (semUnfolding e) ++ "\""
        ++ ",\"mstg\":" ++ mstg
        ++ ",\"receipts\":[" ++ intercalate "," (map rec (semReceipts e)) ++ "]}"
  in strToBytes json

encodeSymbolsJSON :: [SymbolEntry] -> BS.ByteString
encodeSymbolsJSON ss =
  strToBytes ("[" ++ intercalate "," (map one ss) ++ "]")
  where
    one s =
      "{\"costCenterId\":" ++ show (symCostCenterId s)
      ++ ",\"unit\":" ++ jsonStr (symUnit s)
      ++ ",\"module\":" ++ jsonStr (symModule s)
      ++ ",\"occ\":" ++ jsonStr (symOcc s)
      ++ ",\"ns\":" ++ jsonStr (symNs s)
      ++ ",\"file\":" ++ jsonStr (symFile s)
      ++ ",\"line1\":" ++ show (symLine1 s)
      ++ ",\"col1\":" ++ show (symCol1 s)
      ++ ",\"line2\":" ++ show (symLine2 s)
      ++ ",\"col2\":" ++ show (symCol2 s)
      ++ ",\"sem\":" ++ jsonStr (hash256Hex (symSem s))
      ++ ",\"proj\":" ++ show (symProj s) ++ "}"

intercalate :: String -> [String] -> String
intercalate _ [] = ""
intercalate _ [x] = x
intercalate sep (x : xs) = x ++ sep ++ intercalate sep xs

strToBytes :: String -> BS.ByteString
strToBytes = BS.pack . map (fromIntegral . ord)

bytesToStr :: BS.ByteString -> String
bytesToStr = map (toEnum . fromIntegral) . BS.unpack

-- | Tiny recursive-descent JSON value parser (objects with string
-- keys, arrays, strings with escapes, numbers, true/false/null).
data JVal = JStr String | JNum String | JBool Bool | JNull | JArr [JVal] | JObj [(String, JVal)]
  deriving (Show)

decodeEntryJSON :: BS.ByteString -> Either String SemSummaryEntry
decodeEntryJSON bs = do
  v <- parseJson (bytesToStr bs)
  case v of
    JObj fs -> do
      h <- reqStr fs "semHash" >>= hash256FromHex
      proj <- reqInt fs "projIdx"
      arity <- reqInt fs "arity"
      whnf <- reqBool fs "isWhnf"
      osa <- reqInts fs "oneShotArgs"
      sta <- reqInts fs "strictArgs"
      cpr <- reqMaybeInt fs "cprTag"
      isize <- reqInt fs "inlineSize"
      unfHex <- reqStr fs "unfolding"
      unf <- bytesOfHex unfHex
      mstg <- case lookup "mstg" fs of
        Just JNull -> Right Nothing
        Just (JStr s) -> fmap Just (hash256FromHex s)
        Just _ -> Left "mstg: need string or null"
        Nothing -> Left "missing field: mstg"
      recs <- case lookup "receipts" fs of
        Just (JArr rs) -> mapM parseReceipt rs
        _ -> Left "receipts: need array"
      return SemSummaryEntry
        { semHash = h
        , semProjIdx = proj
        , semFacts = SemOptFacts arity whnf osa sta cpr isize
        , semUnfolding = unf
        , semMstg = mstg
        , semReceipts = recs
        }
    _ -> Left "entry: need object"
  where
    parseReceipt (JObj rfs) = do
      p <- reqStr rfs "propertyId"
      s <- reqWord64 rfs "seed"
      n <- reqInt rfs "numTests"
      b <- reqBool rfs "passed"
      return (PropertyReceipt p s n b)
    parseReceipt _ = Left "receipt: need object"

decodeSymbolsJSON :: BS.ByteString -> Either String [SymbolEntry]
decodeSymbolsJSON bs = do
  v <- parseJson (bytesToStr bs)
  case v of
    JArr xs -> mapM one xs
    _ -> Left "symbols: need array"
  where
    one (JObj fs) = do
      cc <- reqWord64 fs "costCenterId"
      u <- reqStr fs "unit"
      m <- reqStr fs "module"
      o <- reqStr fs "occ"
      ns <- reqStr fs "ns"
      f <- reqStr fs "file"
      l1 <- reqInt fs "line1"
      c1 <- reqInt fs "col1"
      l2 <- reqInt fs "line2"
      c2 <- reqInt fs "col2"
      h <- reqStr fs "sem" >>= hash256FromHex
      p <- reqInt fs "proj"
      return (SymbolEntry cc u m o ns f l1 c1 l2 c2 h p)
    one _ = Left "symbol: need object"

reqStr :: [(String, JVal)] -> String -> Either String String
reqStr fs k = case lookup k fs of
  Just (JStr s) -> Right s
  Just _ -> Left (k ++ ": need string")
  Nothing -> Left ("missing field: " ++ k)

reqInt :: [(String, JVal)] -> String -> Either String Int
reqInt fs k = case lookup k fs of
  Just (JNum s) -> case reads s of
    [(n, "")] -> Right n
    _ -> Left (k ++ ": bad number")
  Just _ -> Left (k ++ ": need number")
  Nothing -> Left ("missing field: " ++ k)

reqWord64 :: [(String, JVal)] -> String -> Either String Word64
reqWord64 fs k = case lookup k fs of
  Just (JNum s) -> case reads s of
    [(n, "")] -> Right n
    _ -> Left (k ++ ": bad number")
  Just _ -> Left (k ++ ": need number")
  Nothing -> Left ("missing field: " ++ k)

reqBool :: [(String, JVal)] -> String -> Either String Bool
reqBool fs k = case lookup k fs of
  Just (JBool b) -> Right b
  Just _ -> Left (k ++ ": need bool")
  Nothing -> Left ("missing field: " ++ k)

reqInts :: [(String, JVal)] -> String -> Either String [Int]
reqInts fs k = case lookup k fs of
  Just (JArr xs) -> mapM num xs
  Just _ -> Left (k ++ ": need array")
  Nothing -> Left ("missing field: " ++ k)
  where
    num (JNum s) = case reads s of
      [(n, "")] -> Right n
      _ -> Left (k ++ ": bad number")
    num _ = Left (k ++ ": need numbers")

reqMaybeInt :: [(String, JVal)] -> String -> Either String (Maybe Int)
reqMaybeInt fs k = case lookup k fs of
  Just JNull -> Right Nothing
  Just (JNum s) -> case reads s of
    [(n, "")] -> Right (Just n)
    _ -> Left (k ++ ": bad number")
  Just _ -> Left (k ++ ": need number or null")
  Nothing -> Left ("missing field: " ++ k)

parseJson :: String -> Either String JVal
parseJson s = case pValue (skipWs s) of
  Right (v, rest)
    | all isWs rest -> Right v
    | otherwise -> Left "trailing bytes in JSON"
  Left e -> Left e
  where
    isWs c = c == ' ' || c == '\n' || c == '\r' || c == '\t'
    skipWs = dropWhile isWs
    pValue ('"' : cs) = pString cs
    pValue ('{' : cs) = pObj (skipWs cs) []
    pValue ('[' : cs) = pArr (skipWs cs) []
    pValue s'@(c : _)
      | c == '-' || (c >= '0' && c <= '9') = pNum s'
      | take 4 s' == "true" = Right (JBool True, drop 4 s')
      | take 5 s' == "false" = Right (JBool False, drop 5 s')
      | take 4 s' == "null" = Right (JNull, drop 4 s')
      | otherwise = Left ("bad JSON value: " ++ take 12 s')
    pValue [] = Left "unexpected end of JSON"
    pString cs = go cs []
      where
        go ('"' : rest) acc = Right (JStr (reverse acc), rest)
        go ('\\' : e : rest) acc = case e of
          '"' -> go rest ('"' : acc)
          '\\' -> go rest ('\\' : acc)
          'n' -> go rest ('\n' : acc)
          'r' -> go rest ('\r' : acc)
          't' -> go rest ('\t' : acc)
          'u' -> case rest of
            a : b : c : d : more -> case reads ("0x" ++ [a, b, c, d]) of
              [(n, "")] -> go more (toEnum (n :: Int) : acc)
              _ -> Left "bad \\u escape"
            _ -> Left "truncated \\u escape"
          _ -> Left ("bad escape: \\" ++ [e])
        go (c : rest) acc = go rest (c : acc)
        go [] _ = Left "unterminated string"
    pNum s' =
      let (num, rest) = span (`elem` "-+0123456789.eE") s'
      in if null num then Left "bad number" else Right (JNum num, rest)
    pObj ('}' : rest) acc = Right (JObj (reverse acc), rest)
    pObj s' acc = do
      (k, r1) <- case pValue (skipWs s') of
        Right (JStr key, r) -> Right (key, r)
        Right _ -> Left "object key must be a string"
        Left e -> Left e
      r2 <- case skipWs r1 of
        (':' : r) -> Right r
        _ -> Left "object: need ':'"
      (v, r3) <- pValue (skipWs r2)
      case skipWs r3 of
        (',' : r) -> pObj (skipWs r) ((k, v) : acc)
        ('}' : r) -> Right (JObj (reverse ((k, v) : acc)), r)
        _ -> Left "object: need ',' or '}'"
    pArr (']' : rest) acc = Right (JArr (reverse acc), rest)
    pArr s' acc = do
      (v, r1) <- pValue s'
      case skipWs r1 of
        (',' : r) -> pArr (skipWs r) (v : acc)
        (']' : r) -> Right (JArr (reverse (v : acc)), r)
        _ -> Left "array: need ',' or ']'"

-- ------------------------------------------------------------ cache

defaultMaxEntries :: Int
defaultMaxEntries = 4096

defaultMaxBytes :: Int
defaultMaxBytes = 64 * 1024 * 1024

data CacheEntry = CacheEntry
  { ceEntry :: !SemSummaryEntry
  , ceSymbols :: ![SymbolEntry]
  , ceBytes :: !Int
  , ceUsedNs :: !Word64
  }

-- | Bounded in-memory LRU plus optional disk level.
data CacheState = CacheState
  { cscEntries :: !(Map (Hash256, Int) CacheEntry)
  , cscBytes :: !Int
  , cscHits :: !Int
  , cscMisses :: !Int
  , cscMaxEntries :: !Int
  , cscMaxBytes :: !Int
  , cscDir :: !(Maybe FilePath)
  }

-- | Thread-safe bounded cache handle.
newtype CoreSemCache = CoreSemCache (MVar CacheState)

newCoreSemCache :: Maybe FilePath -> Int -> Int -> IO CoreSemCache
newCoreSemCache dir maxE maxB = fmap CoreSemCache $ newMVar CacheState
  { cscEntries = Map.empty
  , cscBytes = 0
  , cscHits = 0
  , cscMisses = 0
  , cscMaxEntries = max 1 maxE
  , cscMaxBytes = max 1024 maxB
  , cscDir = dir
  }

cacheStats :: CoreSemCache -> IO (Int, Int, Int, Int)
cacheStats (CoreSemCache v) = do
  c <- readMVar v
  return (Map.size (cscEntries c), cscBytes c, cscHits c, cscMisses c)

entryBytes :: SemSummaryEntry -> Int
entryBytes e = BS.length (semUnfolding e) + 256

lookupSemCache :: CoreSemCache -> Hash256 -> Int -> IO (Maybe SemSummaryEntry)
lookupSemCache (CoreSemCache v) h proj = modifyMVar v $ \c ->
  case Map.lookup (h, proj) (cscEntries c) of
    Just ce -> do
      now <- getMonotonicTimeNSec
      let ce' = ce { ceUsedNs = now }
          c' = c { cscEntries = Map.insert (h, proj) ce' (cscEntries c)
                 , cscHits = cscHits c + 1 }
      return (c', Just (ceEntry ce))
    Nothing -> case cscDir c of
      Nothing -> return (c { cscMisses = cscMisses c + 1 }, Nothing)
      Just dir -> do
        mbs <- readEntryDisk dir h proj
        case mbs of
          Nothing -> return (c { cscMisses = cscMisses c + 1 }, Nothing)
          Just (e, syms) -> do
            now <- getMonotonicTimeNSec
            let (entries', bytes') = insertBounded (h, proj)
                  (CacheEntry e syms (entryBytes e) now)
                  (cscEntries c) (cscBytes c) (cscMaxEntries c) (cscMaxBytes c)
                c' = c { cscEntries = entries'
                       , cscBytes = bytes'
                       , cscHits = cscHits c + 1 }
            return (c', Just e)

-- | Symbol rows cached alongside an entry (memory level only; disk
-- has the @.sym.json@ sidecar, read by 'readEntryDisk').
lookupSemSymbols :: CoreSemCache -> Hash256 -> Int -> IO (Maybe [SymbolEntry])
lookupSemSymbols (CoreSemCache v) h proj = do
  c <- readMVar v
  return (ceSymbols <$> Map.lookup (h, proj) (cscEntries c))

insertSemCache :: CoreSemCache -> SemSummaryEntry -> [SymbolEntry] -> IO ()
insertSemCache (CoreSemCache v) e syms = modifyMVar_ v $ \c -> do
  now <- getMonotonicTimeNSec
  let eb = entryBytes e
  if eb > cscMaxBytes c
    then return c
    else do
      let (entries', bytes', _evicted) = insertEvict (semHash e, semProjIdx e)
            (CacheEntry e syms eb now)
            (cscEntries c) (cscBytes c) (cscMaxEntries c) (cscMaxBytes c)
      case cscDir c of
        Nothing -> return ()
        Just dir -> writeEntryDisk dir e syms
      return c { cscEntries = entries', cscBytes = bytes' }

insertBounded
  :: (Hash256, Int) -> CacheEntry
  -> Map (Hash256, Int) CacheEntry -> Int -> Int -> Int
  -> (Map (Hash256, Int) CacheEntry, Int)
insertBounded k ce m bytes _maxE _maxB =
  let (entries', bytes', _) = insertEvict k ce m bytes _maxE _maxB
  in (entries', bytes')

insertEvict
  :: (Hash256, Int) -> CacheEntry
  -> Map (Hash256, Int) CacheEntry -> Int -> Int -> Int
  -> (Map (Hash256, Int) CacheEntry, Int, [(Hash256, Int)])
insertEvict k ce m bytes maxE maxB =
  let oldBytes = maybe 0 ceBytes (Map.lookup k m)
      m1 = Map.insert k ce m
      b1 = bytes - oldBytes + ceBytes ce
      evict mm bb
        | Map.size mm <= maxE && bb <= maxB = (mm, bb, [])
        | otherwise = case oldestKey mm of
            Nothing -> (mm, bb, [])
            Just ok -> case Map.lookup ok mm of
              Nothing -> (mm, bb, [])
              Just oe ->
                let (mm', bb', evs) = evict (Map.delete ok mm) (bb - ceBytes oe)
                in (mm', bb', ok : evs)
  in evict m1 b1

oldestKey :: Map (Hash256, Int) CacheEntry -> Maybe (Hash256, Int)
oldestKey m
  | Map.null m = Nothing
  | otherwise =
      let ordered = sortBy (comparing (ceUsedNs . snd)) (Map.toList m)
      in case ordered of
        (oldest, _) : _ -> Just oldest
        [] -> Nothing

-- ------------------------------------------------------------ disk layout

-- | @\<dir\>/sem/\<2-hex-shard\>/\<64-hex\>_\<proj\>.json@
semEntryPath :: FilePath -> Hash256 -> Int -> FilePath
semEntryPath dir h proj =
  let hex = hash256Hex h
  in dir </> "sem" </> take 2 hex </> (hex ++ "_" ++ show proj ++ ".json")

-- | Symbol sidecar next to the entry.
semSymPath :: FilePath -> Hash256 -> Int -> FilePath
semSymPath dir h proj =
  let hex = hash256Hex h
  in dir </> "sem" </> take 2 hex </> (hex ++ "_" ++ show proj ++ ".sym.json")

writeEntryDisk :: FilePath -> SemSummaryEntry -> [SymbolEntry] -> IO ()
writeEntryDisk dir e syms = do
  res <- try go :: IO (Either SomeException ())
  case res of
    Left _ -> return ()
    Right () -> return ()
  where
    go = do
      let path = semEntryPath dir (semHash e) (semProjIdx e)
          spath = semSymPath dir (semHash e) (semProjIdx e)
      createDirectoryIfMissing True (takeDir path)
      atomicWrite path (encodeEntryJSON e)
      atomicWrite spath (encodeSymbolsJSON syms)
    takeDir = reverse . dropWhile (/= '/') . reverse
    atomicWrite path bs = do
      let tmp = path ++ ".tmp"
      h <- IO.openBinaryFile tmp IO.WriteMode
      BS.hPut h bs
      hFlush h
      hClose h
      renameFilePath tmp path

-- | Best-effort read; 'Nothing' on missing/corrupt files.
readEntryDisk :: FilePath -> Hash256 -> Int -> IO (Maybe (SemSummaryEntry, [SymbolEntry]))
readEntryDisk dir h proj = do
  res <- try go :: IO (Either SomeException (Maybe (SemSummaryEntry, [SymbolEntry])))
  case res of
    Left _ -> return Nothing
    Right v -> return v
  where
    go = do
      let path = semEntryPath dir h proj
      exists <- doesFileExist path
      if not exists
        then return Nothing
        else do
          raw <- BS.readFile path
          case decodeEntryJSON raw of
            Left _ -> return Nothing
            Right e -> do
              syms <- readSyms dir h proj
              return (Just (e, syms))
    readSyms d hh pp = do
      let spath = semSymPath d hh pp
      exists <- doesFileExist spath
      if not exists
        then return []
        else do
          raw <- BS.readFile spath
          case decodeSymbolsJSON raw of
            Left _ -> return []
            Right ss -> return ss

-- | Atomic publish via 'System.Directory.renameFile' (POSIX rename
-- overwrites atomically; failures are swallowed: disk is best-effort).
renameFilePath :: FilePath -> FilePath -> IO ()
renameFilePath tmp final = do
  res <- try (renameFile tmp final) :: IO (Either SomeException ())
  case res of
    Left _ -> return ()
    Right () -> return ()
