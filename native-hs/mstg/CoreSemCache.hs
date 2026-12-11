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
-- (plus a @.sym.json@ 'SymbolEntry' sidecar). Disk entries (and
-- their sidecars) are stamped with the owning cache instance's
-- epoch (@cscEpoch@, 'defaultSemEpoch' for 'newCoreSemCache');
-- unstamped or mismatched-stamp files fail closed (see Note
-- [W290g10 Instance-Epoch Sem Disk Stamps], refining Note
-- [W287g07 Epoch-Stamped Sem Disk Entries]). The disk layout
-- convention is shared with the @ghcd@ hook in
-- @native-hs/codegen/PureCompilerDaemon.hs@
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
    -- * Epochs
  , defaultSemEpoch
  , semEpochFor
  , utf8Bytes
    -- * Cache
  , CoreSemCache
  , newCoreSemCache
  , newCoreSemCacheEpoch
  , cacheEpoch
  , defaultMaxEntries
  , defaultMaxBytes
  , entryCostBytes
  , symbolEntryBytes
  , lookupSemCache
  , lookupSemCacheEpoch
  , lookupSemSymbols
  , lookupSemSymbolsEpoch
  , insertSemCache
  , insertSemCacheEpoch
  , cacheStats
    -- * Disk layout
  , semEntryPath
  , semSymPath
  , writeEntryDisk
  , writeEntryDiskEpoch
  , readEntryDisk
  , readEntryDiskEpoch
    -- * JSON
  , encodeEntryJSON
  , encodeEntryJSONEpoch
  , decodeEntryJSON
  , decodeEntryJSONEpoch
  , encodeSymbolsJSON
  , decodeSymbolsJSON
  , encodeSymbolsJSONEpoch
  , decodeSymbolsJSONEpoch
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import qualified Data.ByteString as BS
import Data.Bits (shiftL, shiftR, xor, (.&.))
import Data.Char (ord)
import Data.List (minimumBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Word (Word64, Word8)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath ((</>), takeDirectory)
import System.IO (hClose, hFlush)
import qualified System.IO as IO
import Control.Exception (IOException, try)

-- ------------------------------------------------------------ hashes

-- | Raw 256-bit content hash. Exactly 32 bytes; use 'sha256' in
-- 'CoreSemHasher' to construct one (standard OS crypto only).
newtype Hash256 = Hash256 { hash256Bytes :: BS.ByteString }
  deriving (Eq, Ord)

instance Show Hash256 where
  show = hash256Hex

-- | Lowercase hex rendering as a difference list: one strict pass
-- over the bytes with no intermediate 'Word8' list (the old
-- 'concatMap ... (BS.unpack ...)' materialized one) and no
-- left-nested '(++)'. Shared by 'hash256Hex' and 'hexOfBytes'.
--
-- Totality (INV-QUAL-004): explicit strict tail recursion over the
-- byte indices (identical digits to the retired strict library fold
-- on every input).
hexChars :: BS.ByteString -> ShowS
hexChars bs = goB3 id 0
  where
    len = BS.length bs
    goB3 acc i
      | i >= len = acc
      | otherwise =
          let acc' = acc . hexByte (BS.index bs i)
           in acc' `seq` goB3 acc' (i + 1)
    hexByte w = showChar (hexDig (w `shiftR` 4)) . showChar (hexDig (w .&. 0xf))
    hexDig :: Word8 -> Char
    hexDig n
      | n < 10 = toEnum (ord '0' + fromIntegral n)
      | otherwise = toEnum (ord 'a' + fromIntegral n - 10)

-- | 64 lowercase hex digits.
hash256Hex :: Hash256 -> String
hash256Hex (Hash256 bs) = hexChars bs ""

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

-- ------------------------------------------------------------ epochs

-- | Strict UTF-8 encoding (the old @fromIntegral . ord@ byte map
-- truncated every @Char@ above 255 modulo 256, colliding distinct
-- texts). Surrogates cannot occur in a Haskell 'String' read from
-- valid input; they encode as their (invalid) 3-byte form here and
-- 'bytesToStr' refuses them on the way back, failing closed.
utf8Bytes :: String -> BS.ByteString
utf8Bytes s = BS.pack (concatMap encChar s)
  where
    encChar c
      | n < 128 = [fromIntegral n]
      | n < 2048 =
          [ fromIntegral (192 + n `div` 64)
          , fromIntegral (128 + n `mod` 64) ]
      | n < 65536 =
          [ fromIntegral (224 + n `div` 4096)
          , fromIntegral (128 + (n `div` 64) `mod` 64)
          , fromIntegral (128 + n `mod` 64) ]
      | otherwise =
          [ fromIntegral (240 + n `div` 262144)
          , fromIntegral (128 + (n `div` 16384) `mod` 64)
          , fromIntegral (128 + (n `div` 64) `mod` 64)
          , fromIntegral (128 + n `mod` 64) ]
      where n = ord c

-- | FNV-1a 64 fingerprint over length-prefixed UTF-8 strings,
-- seeded with the component count and finished with the
-- MurmurHash3 @fmix64@ avalanche (W287g07): the bare FNV state
-- left near-identical component sets (one flag or tag changed)
-- in nearby epochs, weakening the INV-COMP-008 partition. This
-- is still a namespace partition key, not a digest: colliding
-- epochs only share a cache namespace, and every hit still
-- requires an exact salted @H_sem@ match (see 'CoreSemHasher')
-- plus, on disk, an exact 'defaultSemEpoch' stamp match.
semEpochFor :: [String] -> Word64
semEpochFor xs = avalanche (go seed (concatMap frame xs))
  where
    seed = 14695981039346656037 + fromIntegral (length xs) * 1099511628211
    frame s = let bs = utf8Bytes s
                  n = BS.length bs
              in [ fromIntegral ((n `div` 16777216) `mod` 256)
                 , fromIntegral ((n `div` 65536) `mod` 256)
                 , fromIntegral ((n `div` 256) `mod` 256)
                 , fromIntegral (n `mod` 256) ]
                 ++ BS.unpack bs
    go h [] = h
    go h (b : rest) =
      let h' = (h `xor` fromIntegral b) * 1099511628211
      in h' `seq` go h' rest
    avalanche h =
      let h1 = h `xor` (h `shiftR` 33)
          h2 = h1 * 0xff51afd7ed558ccd
          h3 = h2 `xor` (h2 `shiftR` 33)
          h4 = h3 * 0xc4ceb9fe1a85ec53
          h5 = h4 `xor` (h4 `shiftR` 33)
      in h5

-- | Cache-format / RTS-ABI epoch of this build. Bumping the format
-- or the RTS ABI must bump this value so stale disk entries miss
-- safely instead of being served to a newer runtime. Format 3
-- (W287g07) stamps every disk entry with this epoch; pre-stamp
-- (format 2) files carry no stamp and are refused fail-closed.
defaultSemEpoch :: Word64
defaultSemEpoch = semEpochFor ["core-sem-cache-format-3", "rts-abi-1"]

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
--
-- The walk is explicit strict tail recursion (the old lazy 'foldl'
-- over an unpacked list built a thunk chain per byte and materialized
-- the prefix as a list).
--
-- Totality (INV-QUAL-004): the index walk reads at most the first
-- eight bytes, so short inputs behave exactly like the retired
-- @take 8@ prefix fold (missing octets contribute nothing).
costCenterIdFor :: Hash256 -> Int -> Word64
costCenterIdFor (Hash256 bs) proj =
  let w = goB3 0 0
      mixed = w `xor` fromIntegral proj
  in if mixed == 0 then 1 else mixed
  where
    len = BS.length bs
    goB3 :: Word64 -> Int -> Word64
    goB3 acc i
      | i >= 8 || i >= len = acc
      | otherwise =
          let acc' = acc `shiftL` 8 + fromIntegral (BS.index bs i)
           in acc' `seq` goB3 acc' (i + 1)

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
    hex4 n = map hexDig [(n `div` 4096) `mod` 16, (n `div` 256) `mod` 16, (n `div` 16) `mod` 16, n `mod` 16 :: Int]
    hexDig :: Int -> Char
    hexDig d
      | d < 10 = toEnum (ord '0' + d)
      | otherwise = toEnum (ord 'a' + d - 10)

hexOfBytes :: BS.ByteString -> String
hexOfBytes bs = hexChars bs ""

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
    go [_] = Left "odd-length hex input"
    hv c
      | c >= '0' && c <= '9' = Right (ord c - ord '0')
      | c >= 'a' && c <= 'f' = Right (ord c - ord 'a' + 10)
      | c >= 'A' && c <= 'F' = Right (ord c - ord 'A' + 10)
      | otherwise = Left ("bad hex digit: " ++ [c])

encodeEntryJSON :: SemSummaryEntry -> BS.ByteString
encodeEntryJSON e = encodeEntryJSONWith Nothing e

-- | Epoch-stamped encoding: identical bytes to 'encodeEntryJSON'
-- plus a leading @\"epoch\":\<n\>@ field (see Note [W287g07
-- Epoch-Stamped Sem Disk Entries]).
encodeEntryJSONEpoch :: Word64 -> SemSummaryEntry -> BS.ByteString
encodeEntryJSONEpoch epoch e = encodeEntryJSONWith (Just epoch) e

encodeEntryJSONWith :: Maybe Word64 -> SemSummaryEntry -> BS.ByteString
encodeEntryJSONWith mEpoch e = strToBytes (render "")
  where
    epochPart = case mEpoch of
      Nothing -> id
      Just ep -> showString "\"epoch\":" . shows ep . showString ","
    f = semFacts e
    mstg = maybe "null" (jsonStr . hash256Hex) (semMstg e)
    cpr = maybe "null" show (factCprTag f)
    -- Right-nested 'ShowS' composition: the old left-nested '(++)'
    -- chain re-copied the growing prefix per field (quadratic in the
    -- field count); this allocates the object once with identical
    -- bytes and key order.
    rec r =
      showString "{\"propertyId\":" . showString (jsonStr (receiptProperty r))
      . showString ",\"seed\":" . shows (receiptSeed r)
      . showString ",\"numTests\":" . shows (receiptNumTests r)
      . showString ",\"passed\":" . showString (if receiptPassed r then "true" else "false")
      . showString "}"
    render =
      showString "{" . epochPart . showString "\"semHash\":" . showString (jsonStr (hash256Hex (semHash e)))
      . showString ",\"projIdx\":" . shows (semProjIdx e)
      . showString ",\"arity\":" . shows (factArity f)
      . showString ",\"isWhnf\":" . showString (if factIsWhnf f then "true" else "false")
      . showString ",\"oneShotArgs\":" . shows (factOneShotArgs f)
      . showString ",\"strictArgs\":" . shows (factStrictArgs f)
      . showString ",\"cprTag\":" . showString cpr
      . showString ",\"inlineSize\":" . shows (factInlineSize f)
      . showString ",\"unfolding\":\"" . showString (hexOfBytes (semUnfolding e)) . showString "\""
      . showString ",\"mstg\":" . showString mstg
      . showString ",\"receipts\":[" . intercalateS "," (map rec (semReceipts e))
      . showString "]}"

encodeSymbolsJSON :: [SymbolEntry] -> BS.ByteString
encodeSymbolsJSON ss =
  strToBytes ((showString "[" . intercalateS "," (map one ss) . showString "]") "")
  where
    one s =
      showString "{\"costCenterId\":" . shows (symCostCenterId s)
      . showString ",\"unit\":" . showString (jsonStr (symUnit s))
      . showString ",\"module\":" . showString (jsonStr (symModule s))
      . showString ",\"occ\":" . showString (jsonStr (symOcc s))
      . showString ",\"ns\":" . showString (jsonStr (symNs s))
      . showString ",\"file\":" . showString (jsonStr (symFile s))
      . showString ",\"line1\":" . shows (symLine1 s)
      . showString ",\"col1\":" . shows (symCol1 s)
      . showString ",\"line2\":" . shows (symLine2 s)
      . showString ",\"col2\":" . shows (symCol2 s)
      . showString ",\"sem\":" . showString (jsonStr (hash256Hex (symSem s)))
      . showString ",\"proj\":" . shows (symProj s)
      . showString "}"

-- | Linear separator join over 'ShowS' parts, identical to
-- 'Data.List.intercalate'. The old local @intercalate@
-- (@x ++ sep ++ intercalate sep xs@) re-copied the prefix per element
-- (quadratic in the element count).
intercalateS :: String -> [ShowS] -> ShowS
intercalateS _ [] = id
intercalateS _ [x] = x
intercalateS sep (x : xs) = x . showString sep . intercalateS sep xs

strToBytes :: String -> BS.ByteString
strToBytes = utf8Bytes

-- | Strict UTF-8 decoding: overlong forms, surrogates, truncated
-- sequences and values above U+10FFFF are refused (fail closed),
-- never silently replaced.
bytesToStr :: BS.ByteString -> Either String String
bytesToStr bs = go (BS.unpack bs)
  where
    cont b
      | b >= 128 && b < 192 = Right (fromIntegral (b - 128) :: Int)
      | otherwise = Left "invalid UTF-8 continuation byte"
    go [] = Right []
    go (b0 : rest)
      | b0 < 128 = (toEnum (fromIntegral b0) :) <$> go rest
      | b0 >= 192 && b0 < 224 = case rest of
          (b1 : more) -> do
            x1 <- cont b1
            let n = (fromIntegral (b0 - 192) :: Int) * 64 + x1
            if n < 128 then Left "overlong UTF-8" else (toEnum n :) <$> go more
          [] -> Left "truncated UTF-8 sequence"
      | b0 >= 224 && b0 < 240 = case rest of
          (b1 : b2 : more) -> do
            x1 <- cont b1
            x2 <- cont b2
            let n = (fromIntegral (b0 - 224) :: Int) * 4096 + x1 * 64 + x2
            if n < 2048 || (n >= 55296 && n < 57344)
              then Left "overlong or surrogate UTF-8"
              else (toEnum n :) <$> go more
          _ -> Left "truncated UTF-8 sequence"
      | b0 >= 240 && b0 < 245 = case rest of
          (b1 : b2 : b3 : more) -> do
            x1 <- cont b1
            x2 <- cont b2
            x3 <- cont b3
            let n = (fromIntegral (b0 - 240) :: Int) * 262144 + x1 * 4096 + x2 * 64 + x3
            if n < 65536 || n > 1114111
              then Left "overlong or out-of-range UTF-8"
              else (toEnum n :) <$> go more
          _ -> Left "truncated UTF-8 sequence"
      | otherwise = Left "invalid UTF-8 leading byte"

-- | Tiny recursive-descent JSON value parser (objects with string
-- keys, arrays, strings with escapes, numbers, true/false/null).
data JVal = JStr String | JNum String | JBool Bool | JNull | JArr [JVal] | JObj [(String, JVal)]
  deriving (Show)

decodeEntryJSON :: BS.ByteString -> Either String SemSummaryEntry
decodeEntryJSON = decodeEntryJSONWith Nothing

-- | Epoch-checked decoding: the @\"epoch\"@ field must be present
-- and equal @epoch@, otherwise the entry is refused fail-closed
-- (missing stamp = pre-stamp format-2 file, stale stamp = old
-- format). See Note [W287g07 Epoch-Stamped Sem Disk Entries].
decodeEntryJSONEpoch :: Word64 -> BS.ByteString -> Either String SemSummaryEntry
decodeEntryJSONEpoch epoch = decodeEntryJSONWith (Just epoch)

decodeEntryJSONWith :: Maybe Word64 -> BS.ByteString -> Either String SemSummaryEntry
decodeEntryJSONWith mEpoch bs = do
  txt <- bytesToStr bs
  v <- parseJson txt
  case v of
    JObj fs -> do
      case mEpoch of
        -- Legacy unstamped reads accept any epoch value, but a
        -- present stamp must still be exactly one well-formed
        -- unsigned literal (W291g02): duplicate or overflowing
        -- stamps are malformed at every mode.
        Nothing -> case filter (\fkey -> fkey == "epoch") (map fst fs) of
          [] -> return ()
          ["epoch"] -> reqWord64 fs "epoch" >> return ()
          _ -> Left "duplicate field: epoch"
        Just want -> do
          -- Exactly one stamp: 'lookup' would otherwise honour the
          -- first of two crafted @epoch@ fields and ignore the
          -- second, letting a poisoned duplicate ride along
          -- (W290g10, fail closed).
          case filter (\fkey -> fkey == "epoch") (map fst fs) of
            ["epoch"] -> return ()
            _ -> Left "epoch mismatch: stale cache format"
          got <- reqWord64 fs "epoch"
          if got == want then return () else Left "epoch mismatch: stale cache format"
      h <- reqStr fs "semHash" >>= hash256FromHex
      proj <- reqInt fs "projIdx"
      -- Negative slots never decode (W291g02): writers refuse them
      -- at memory and disk layers, so a negative @projIdx@ in a
      -- file is corrupt, not a slow-path miss.
      if proj < 0 then Left "projIdx: need non-negative" else Right ()
      arity <- reqInt fs "arity"
      whnf <- reqBool fs "isWhnf"
      osa <- reqInts fs "oneShotArgs"
      sta <- reqInts fs "strictArgs"
      cpr <- reqMaybeInt fs "cprTag"
      isize <- reqInt fs "inlineSize"
      unfHex <- reqStr fs "unfolding"
      unf <- bytesOfHex unfHex
      mstgV <- reqField fs "mstg"
      mstg <- case mstgV of
        JNull -> Right Nothing
        JStr s -> fmap Just (hash256FromHex s)
        JNum _ -> Left "mstg: need string or null"
        JBool _ -> Left "mstg: need string or null"
        JArr _ -> Left "mstg: need string or null"
        JObj _ -> Left "mstg: need string or null"
      recsV <- reqField fs "receipts"
      recs <- case recsV of
        JArr rs -> mapM parseReceipt rs
        JStr _ -> Left "receipts: need array"
        JNum _ -> Left "receipts: need array"
        JBool _ -> Left "receipts: need array"
        JNull -> Left "receipts: need array"
        JObj _ -> Left "receipts: need array"
      return SemSummaryEntry
        { semHash = h
        , semProjIdx = proj
        , semFacts = SemOptFacts arity whnf osa sta cpr isize
        , semUnfolding = unf
        , semMstg = mstg
        , semReceipts = recs
        }
    JStr _ -> Left "entry: need object"
    JNum _ -> Left "entry: need object"
    JBool _ -> Left "entry: need object"
    JNull -> Left "entry: need object"
    JArr _ -> Left "entry: need object"
  where
    parseReceipt (JObj rfs) = do
      p <- reqStr rfs "propertyId"
      s <- reqWord64 rfs "seed"
      n <- reqInt rfs "numTests"
      if n < 0 then Left "numTests: need non-negative" else Right ()
      b <- reqBool rfs "passed"
      return (PropertyReceipt p s n b)
    parseReceipt (JStr _) = Left "receipt: need object"
    parseReceipt (JNum _) = Left "receipt: need object"
    parseReceipt (JBool _) = Left "receipt: need object"
    parseReceipt JNull = Left "receipt: need object"
    parseReceipt (JArr _) = Left "receipt: need object"

decodeSymbolsJSON :: BS.ByteString -> Either String [SymbolEntry]
decodeSymbolsJSON bs = do
  txt <- bytesToStr bs
  v <- parseJson txt
  case v of
    JArr xs -> mapM parseSymbolRow xs
    JStr _ -> Left "symbols: need array"
    JNum _ -> Left "symbols: need array"
    JBool _ -> Left "symbols: need array"
    JNull -> Left "symbols: need array"
    JObj _ -> Left "symbols: need array"

-- | One symbol row object (shared by the legacy bare-array and the
-- epoch-stamped sidecar codecs; total: every 'JVal' shape handled).
parseSymbolRow :: JVal -> Either String SymbolEntry
parseSymbolRow (JObj fs) = do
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
  if p < 0 then Left "proj: need non-negative" else Right ()
  return (SymbolEntry cc u m o ns f l1 c1 l2 c2 h p)
parseSymbolRow (JStr _) = Left "symbol: need object"
parseSymbolRow (JNum _) = Left "symbol: need object"
parseSymbolRow (JBool _) = Left "symbol: need object"
parseSymbolRow JNull = Left "symbol: need object"
parseSymbolRow (JArr _) = Left "symbol: need object"

-- | Epoch-stamped symbol sidecar: @{"epoch":\<n\>,"symbols":[...]}@
-- with the rows in the legacy 'encodeSymbolsJSON' array shape.
-- Sidecars written by the cache carry the instance epoch beside
-- the entry stamp, so a sidecar left behind by an older format
-- (same @(H_sem, projIdx)@ slot, older epoch) fails closed on
-- epoch-checked reads instead of poisoning the fresh entry's
-- rows (W290g10; see Note [W290g10 Instance-Epoch Sem Disk
-- Stamps]).
encodeSymbolsJSONEpoch :: Word64 -> [SymbolEntry] -> BS.ByteString
encodeSymbolsJSONEpoch epoch ss =
  strToBytes ("{\"epoch\":" ++ show epoch ++ ",\"symbols\":")
  `BS.append` encodeSymbolsJSON ss
  `BS.append` strToBytes "}"

-- | Epoch-checked sidecar decoding: the object form must carry
-- exactly one @epoch@ stamp equal to @epoch@; the legacy bare
-- array (pre-stamp sidecar) is refused. Use 'decodeSymbolsJSON'
-- for the legacy unstamped shape.
decodeSymbolsJSONEpoch :: Word64 -> BS.ByteString -> Either String [SymbolEntry]
decodeSymbolsJSONEpoch epoch = decodeSymbolsJSONMode (Just epoch)

-- | Sidecar decoding for disk reads: 'Just' epoch requires the
-- stamped object form with a matching single stamp; 'Nothing'
-- (legacy unstamped reads) accepts the stamped object (any
-- epoch) or the bare array, refusing every other shape.
decodeSymbolsJSONMode :: Maybe Word64 -> BS.ByteString -> Either String [SymbolEntry]
decodeSymbolsJSONMode mEpoch bs = do
  txt <- bytesToStr bs
  v <- parseJson txt
  case v of
    JArr xs -> case mEpoch of
      Nothing -> mapM parseSymbolRow xs
      Just _ -> Left "symbols: unstamped sidecar refused for epoch"
    JObj fs -> do
      case filter (\fkey -> fkey == "epoch") (map fst fs) of
        ["epoch"] -> return ()
        _ -> Left "symbols: need exactly one epoch stamp"
      got <- reqWord64 fs "epoch"
      case mEpoch of
        Nothing -> return ()
        Just want ->
          if got == want then return () else Left "symbols: epoch mismatch"
      symsV <- reqField fs "symbols"
      case symsV of
        JArr xs -> mapM parseSymbolRow xs
        _ -> Left "symbols: need array"
    JStr _ -> Left "symbols: need array or stamped object"
    JNum _ -> Left "symbols: need array or stamped object"
    JBool _ -> Left "symbols: need array or stamped object"
    JNull -> Left "symbols: need array or stamped object"

-- | 'reads' yields a list of parses: exactly one parse consuming the
-- whole input succeeds; anything else (no parse, a partial parse, or
-- ambiguity) fails closed. The three list shapes are exhaustive, so
-- no whole-pattern wildcard is needed.
--
-- The parse runs through 'Integer' with an explicit @Int@ range
-- check (W291g02): @reads@ at type 'Int' wraps out-of-range
-- literals modulo 2^64, so a crafted @projIdx@ of @2^64@ aliased
-- slot @0@ and passed the disk identity check. Out-of-range values
-- are now refused fail-closed, mirroring 'parseWord64Strict'.
readsInt :: String -> Either String Int
readsInt s
  | not (isDecimal s) = Left "bad number"
  | otherwise = case reads s :: [(Integer, String)] of
      [(n, rest)]
        | null rest && n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int) ->
            Right (fromIntegral n)
        | otherwise -> Left "bad number"
      [] -> Left "bad number"
      (_ : _ : _) -> Left "bad number"
  where
    -- JSON numbers only: optional '-' then ASCII digits (no hex,
    -- no leading '+', no spaces -- all of which 'reads' accepts).
    isDecimal ('-' : ds) = not (null ds) && all isDigit ds
    isDecimal ds = not (null ds) && all isDigit ds
    isDigit c = c >= '0' && c <= '9'

-- | Exactly-one field lookup (W291g02): 'lookup' is first-wins, so a
-- crafted duplicate @projIdx@\/@semHash@\/receipt field rode along
-- behind the honest first occurrence. Every required field (entry,
-- receipt and symbol rows alike) must now occur exactly once;
-- missing and duplicate fields both fail closed. Unknown fields are
-- tolerated (forward-compatible); duplicates of any name are not.
reqField :: [(String, JVal)] -> String -> Either String JVal
reqField fs k = case [v | (k', v) <- fs, k' == k] of
  [v] -> Right v
  [] -> Left ("missing field: " ++ k)
  (_ : _ : _) -> Left ("duplicate field: " ++ k)

reqStr :: [(String, JVal)] -> String -> Either String String
reqStr fs k = do
  v <- reqField fs k
  case v of
    JStr s -> Right s
    JNum _ -> Left (k ++ ": need string")
    JBool _ -> Left (k ++ ": need string")
    JNull -> Left (k ++ ": need string")
    JArr _ -> Left (k ++ ": need string")
    JObj _ -> Left (k ++ ": need string")

reqInt :: [(String, JVal)] -> String -> Either String Int
reqInt fs k = do
  v <- reqField fs k
  case v of
    JNum s -> case readsInt s of
      Right n -> Right n
      Left _ -> Left (k ++ ": bad number")
    JStr _ -> Left (k ++ ": need number")
    JBool _ -> Left (k ++ ": need number")
    JNull -> Left (k ++ ": need number")
    JArr _ -> Left (k ++ ": need number")
    JObj _ -> Left (k ++ ": need number")

-- | Unsigned JSON decimal: non-empty ASCII digits only (rejects
-- signs, hex and spaces that 'reads' would otherwise accept).
isUnsignedDecimal :: String -> Bool
isUnsignedDecimal ds = not (null ds) && all isDigit ds
  where isDigit c = c >= '0' && c <= '9'

-- | Strict unsigned parse: ASCII digits only (see
-- 'isUnsignedDecimal') and the value must fit in 'Word64'.
-- The former bare @reads@ wrapped overflow modulo 2^64, so a
-- crafted stamp @epoch + 2^64@ aliased the wanted epoch and
-- passed the stamp check; comparing through 'Integer' refuses
-- every out-of-range literal fail-closed (W290g10).
parseWord64Strict :: String -> Either String Word64
parseWord64Strict s
  | not (isUnsignedDecimal s) = Left "bad number"
  | otherwise = case reads s :: [(Integer, String)] of
      [(n, rest)]
        | null rest && n >= 0 && n <= 18446744073709551615 -> Right (fromIntegral n)
        | otherwise -> Left "bad number"
      [] -> Left "bad number"
      (_ : _ : _) -> Left "bad number"

reqWord64 :: [(String, JVal)] -> String -> Either String Word64
reqWord64 fs k = do
  v <- reqField fs k
  case v of
    JNum s -> case parseWord64Strict s of
      Right n -> Right n
      Left _ -> Left (k ++ ": bad number")
    JStr _ -> Left (k ++ ": need number")
    JBool _ -> Left (k ++ ": need number")
    JNull -> Left (k ++ ": need number")
    JArr _ -> Left (k ++ ": need number")
    JObj _ -> Left (k ++ ": need number")

reqBool :: [(String, JVal)] -> String -> Either String Bool
reqBool fs k = do
  v <- reqField fs k
  case v of
    JBool b -> Right b
    JStr _ -> Left (k ++ ": need bool")
    JNum _ -> Left (k ++ ": need bool")
    JNull -> Left (k ++ ": need bool")
    JArr _ -> Left (k ++ ": need bool")
    JObj _ -> Left (k ++ ": need bool")

reqInts :: [(String, JVal)] -> String -> Either String [Int]
reqInts fs k = do
  v <- reqField fs k
  case v of
    JArr xs -> mapM num xs
    JStr _ -> Left (k ++ ": need array")
    JNum _ -> Left (k ++ ": need array")
    JBool _ -> Left (k ++ ": need array")
    JNull -> Left (k ++ ": need array")
    JObj _ -> Left (k ++ ": need array")
  where
    num (JNum s) = case readsInt s of
      Right n -> Right n
      Left _ -> Left (k ++ ": bad number")
    num (JStr _) = Left (k ++ ": need numbers")
    num (JBool _) = Left (k ++ ": need numbers")
    num JNull = Left (k ++ ": need numbers")
    num (JArr _) = Left (k ++ ": need numbers")
    num (JObj _) = Left (k ++ ": need numbers")

reqMaybeInt :: [(String, JVal)] -> String -> Either String (Maybe Int)
reqMaybeInt fs k = do
  v <- reqField fs k
  case v of
    JNull -> Right Nothing
    JNum s -> case readsInt s of
      Right n -> Right (Just n)
      Left _ -> Left (k ++ ": bad number")
    JStr _ -> Left (k ++ ": need number or null")
    JBool _ -> Left (k ++ ": need number or null")
    JArr _ -> Left (k ++ ": need number or null")
    JObj _ -> Left (k ++ ": need number or null")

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
    -- Literal keywords match in one pass. The old guards ran
    -- 'take' then '(==)' then 'drop' (three traversals per keyword);
    -- the disjoint shapes (digits\/'-' vs letters) keep the outcomes
    -- identical.
    pValue ('t' : 'r' : 'u' : 'e' : rest) = Right (JBool True, rest)
    pValue ('f' : 'a' : 'l' : 's' : 'e' : rest) = Right (JBool False, rest)
    pValue ('n' : 'u' : 'l' : 'l' : rest) = Right (JNull, rest)
    pValue s'@(c : _)
      | c == '-' || (c >= '0' && c <= '9') = pNum s'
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
              -- Surrogate escapes are refused (W291g02): 'bytesToStr'
              -- rejects surrogate code points in UTF-8 input, so a
              -- lone-surrogate escape here decoded to a 'Char' the
              -- encoder could never write back losslessly.
              [(n, okRest)]
                | not (null okRest) -> Left "bad \\u escape"
                | n >= 55296 && n < 57344 -> Left "surrogate \\u escape"
                | otherwise -> go more (toEnum (n :: Int) : acc)
              [] -> Left "bad \\u escape"
              (_ : _ : _) -> Left "bad \\u escape"
            [] -> Left "truncated \\u escape"
            [_] -> Left "truncated \\u escape"
            [_, _] -> Left "truncated \\u escape"
            [_, _, _] -> Left "truncated \\u escape"
          other -> Left ("bad escape: \\" ++ [other])
        go (c : rest) acc = go rest (c : acc)
        go [] _ = Left "unterminated string"
    pNum s' =
      let (num, rest) = span isNumChar s'
      in if null num then Left "bad number" else Right (JNum num, rest)
    -- Single-pass character test: the old @`elem` "-+0123456789.eE"@
    -- scanned the 14-character class string per input character.
    isNumChar c =
      c == '-' || c == '+' || c == '.' || c == 'e' || c == 'E'
        || (c >= '0' && c <= '9')
    pObj ('}' : rest) acc = Right (JObj (reverse acc), rest)
    pObj s' acc = do
      (k, r1) <- case pValue (skipWs s') of
        Right (JStr key, r) -> Right (key, r)
        Right _ -> Left "object key must be a string"
        Left e -> Left e
      r2 <- case skipWs r1 of
        (':' : r) -> Right r
        [] -> Left "object: need ':'"
        (_ : _) -> Left "object: need ':'"
      (v, r3) <- pValue (skipWs r2)
      case skipWs r3 of
        (',' : r) -> pObj (skipWs r) ((k, v) : acc)
        ('}' : r) -> Right (JObj (reverse ((k, v) : acc)), r)
        [] -> Left "object: need ',' or '}'"
        (_ : _) -> Left "object: need ',' or '}'"
    pArr (']' : rest) acc = Right (JArr (reverse acc), rest)
    pArr s' acc = do
      (v, r1) <- pValue s'
      case skipWs r1 of
        (',' : r) -> pArr (skipWs r) (v : acc)
        (']' : r) -> Right (JArr (reverse (v : acc)), r)
        [] -> Left "array: need ',' or ']'"
        (_ : _) -> Left "array: need ',' or ']'"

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
  , cscEpoch :: !Word64
    -- ^ Epoch this instance is bound to. Epoch-checked lookups and
    -- inserts from another epoch fail closed (miss / no-op), so
    -- flag, unfolding or RTS-ABI drift can never produce a hit.
  }

-- | Thread-safe bounded cache handle.
newtype CoreSemCache = CoreSemCache (MVar CacheState)

newCoreSemCache :: Maybe FilePath -> Int -> Int -> IO CoreSemCache
newCoreSemCache dir maxE maxB = newCoreSemCacheEpoch defaultSemEpoch dir maxE maxB

-- | Create a cache bound to one epoch (see 'cscEpoch').
newCoreSemCacheEpoch :: Word64 -> Maybe FilePath -> Int -> Int -> IO CoreSemCache
newCoreSemCacheEpoch epoch dir maxE maxB = fmap CoreSemCache $ newMVar CacheState
  { cscEntries = Map.empty
  , cscBytes = 0
  , cscHits = 0
  , cscMisses = 0
  , cscMaxEntries = max 1 maxE
  , cscMaxBytes = max 1024 maxB
  , cscDir = dir
  , cscEpoch = epoch
  }

-- | The epoch this cache instance is bound to.
cacheEpoch :: CoreSemCache -> IO Word64
cacheEpoch (CoreSemCache v) = cscEpoch <$> readMVar v

cacheStats :: CoreSemCache -> IO (Int, Int, Int, Int)
cacheStats (CoreSemCache v) = do
  c <- readMVar v
  return (Map.size (cscEntries c), cscBytes c, cscHits c, cscMisses c)

entryBytes :: SemSummaryEntry -> Int
entryBytes e = BS.length (semUnfolding e) + 256

-- | Deterministic byte cost of one symbol sidecar row: strict
-- UTF-8 lengths of its five text fields, the 64-digit @symSem@
-- hex, and a fixed 96-byte allowance for the numeric fields, JSON
-- keys and punctuation of the encoded row. An upper-bound estimate
-- of the row's encoded size, identical on every run for equal
-- input (no clock, no hash ordering).
symbolEntryBytes :: SymbolEntry -> Int
symbolEntryBytes s =
  BS.length (utf8Bytes (symUnit s))
  + BS.length (utf8Bytes (symModule s))
  + BS.length (utf8Bytes (symOcc s))
  + BS.length (utf8Bytes (symNs s))
  + BS.length (utf8Bytes (symFile s))
  + 64 + 96

-- | Total byte cost charged against the cache byte bound for one
-- entry PLUS its symbol rows (W295g01). The bound previously
-- charged only 'entryBytes' (unfolding + 256), so an entry with
-- arbitrarily large symbol rows was admitted under a tiny
-- @cscMaxBytes@ and the in-memory bound silently leaked: the
-- charged total stayed small while retained rows grew without
-- limit. Cost is a pure strict fold, so identical
-- @(entry, rows)@ pairs charge identically on every run and
-- oversized pairs refuse deterministically at insert. With no
-- rows the cost is exactly the historical 'entryBytes'.
entryCostBytes :: SemSummaryEntry -> [SymbolEntry] -> Int
entryCostBytes e syms =
  entryBytes e + foldl' (\acc s -> acc + symbolEntryBytes s) 0 syms

lookupSemCache :: CoreSemCache -> Hash256 -> Int -> IO (Maybe SemSummaryEntry)
lookupSemCache cache@(CoreSemCache v) h proj = do
  epoch <- cscEpoch <$> readMVar v
  lookupSemCacheEpoch cache epoch h proj

-- | Epoch-checked lookup: an epoch other than the instance epoch,
-- or a negative projection index, is a safe miss (never a hit).
lookupSemCacheEpoch :: CoreSemCache -> Word64 -> Hash256 -> Int -> IO (Maybe SemSummaryEntry)
lookupSemCacheEpoch (CoreSemCache v) epoch h proj = modifyMVar v $ \c ->
  if proj < 0 || epoch /= cscEpoch c
    then return (c { cscMisses = cscMisses c + 1 }, Nothing)
    else lookupIn c
  where
    lookupIn c = case Map.lookup (h, proj) (cscEntries c) of
      Just ce -> do
        now <- getMonotonicTimeNSec
        let ce' = ce { ceUsedNs = now }
            c' = c { cscEntries = Map.insert (h, proj) ce' (cscEntries c)
                   , cscHits = cscHits c + 1 }
        return (c', Just (ceEntry ce))
      Nothing -> case cscDir c of
        Nothing -> return (c { cscMisses = cscMisses c + 1 }, Nothing)
        Just dir -> do
          -- Disk fallback is checked against this instance's
          -- epoch, never the default: a second cache bound to a
          -- different epoch must miss on a foreign epoch's files
          -- even for an identical (H_sem, projIdx) slot (W290g10).
          mbs <- readEntryDiskEpoch dir (cscEpoch c) h proj
          case mbs of
            Nothing -> return (c { cscMisses = cscMisses c + 1 }, Nothing)
            Just (e, syms) -> do
              now <- getMonotonicTimeNSec
              -- Oversized disk entries are served but never stored
              -- (W291g02): 'insertSemCacheEpoch' refuses entries over
              -- @cscMaxBytes@, and inserting one here evicted innocent
              -- older entries (then itself) to chase an impossible fit.
              let (entries', bytes')
                    | entryCostBytes e syms > cscMaxBytes c = (cscEntries c, cscBytes c)
                    | otherwise = insertBounded (h, proj)
                        (CacheEntry e syms (entryCostBytes e syms) now)
                        (cscEntries c) (cscBytes c) (cscMaxEntries c) (cscMaxBytes c)
                  c' = c { cscEntries = entries'
                         , cscBytes = bytes'
                         , cscHits = cscHits c + 1 }
              return (c', Just e)

-- | Symbol rows cached alongside an entry (memory level only; disk
-- has the @.sym.json@ sidecar, read by 'readEntryDisk'). Delegates
-- to 'lookupSemSymbolsEpoch' with the instance epoch.
lookupSemSymbols :: CoreSemCache -> Hash256 -> Int -> IO (Maybe [SymbolEntry])
lookupSemSymbols cache@(CoreSemCache v) h proj = do
  epoch <- cscEpoch <$> readMVar v
  lookupSemSymbolsEpoch cache epoch h proj

-- | Epoch-checked symbol lookup: another epoch, or a negative
-- projection index, is a safe miss (never rows from a stale epoch).
lookupSemSymbolsEpoch :: CoreSemCache -> Word64 -> Hash256 -> Int -> IO (Maybe [SymbolEntry])
lookupSemSymbolsEpoch (CoreSemCache v) epoch h proj = do
  c <- readMVar v
  return $ if proj < 0 || epoch /= cscEpoch c
    then Nothing
    else ceSymbols <$> Map.lookup (h, proj) (cscEntries c)

insertSemCache :: CoreSemCache -> SemSummaryEntry -> [SymbolEntry] -> IO ()
insertSemCache cache@(CoreSemCache v) e syms = do
  epoch <- cscEpoch <$> readMVar v
  insertSemCacheEpoch cache epoch e syms

-- | Epoch-checked insert: another epoch, or a negative projection
-- index, refuses the entry (no memory or disk store).
insertSemCacheEpoch :: CoreSemCache -> Word64 -> SemSummaryEntry -> [SymbolEntry] -> IO ()
insertSemCacheEpoch (CoreSemCache v) epoch e syms = modifyMVar_ v $ \c -> do
  now <- getMonotonicTimeNSec
  let eb = entryCostBytes e syms
  if semProjIdx e < 0 || epoch /= cscEpoch c || eb > cscMaxBytes c
    then return c
    else do
      let (entries', bytes', _evicted) = insertEvict (semHash e, semProjIdx e)
            (CacheEntry e syms eb now)
            (cscEntries c) (cscBytes c) (cscMaxEntries c) (cscMaxBytes c)
      case cscDir c of
        Nothing -> return ()
        -- Stamp the instance epoch (not the default) so the
        -- entry + sidecar pair is readable only by caches bound
        -- to the same epoch (W290g10).
        Just dir -> writeEntryDiskEpoch dir (cscEpoch c) e syms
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
  -- One linear scan for the minimum timestamp. The old version fully
  -- sorted the entry list per eviction (@O(n log n)@ per evicted
  -- entry); 'minimumBy' over the same list returns the same oldest
  -- entry (first minimum in key order) in @O(n)@.
  | otherwise = Just (fst (minimumBy (comparing (ceUsedNs . snd)) (Map.toList m)))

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

-- Note [W287g07 Epoch-Stamped Sem Disk Entries]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every disk entry written through the cache carries an
-- @\"epoch\"@ stamp equal to 'defaultSemEpoch' (the cache-format /
-- RTS-ABI epoch). The stamp guards the on-disk FORMAT: a pre-stamp
-- format-2 file, or a file stamped by an older/newer format,
-- fails closed on the epoch-checked read paths (cache disk
-- fallback, 'readEntryDiskEpoch', 'CoreSemDriver.verifyReceiptEpoch')
-- instead of being served to a runtime that cannot interpret it.
-- Configuration drift (flags, libdir, nominal tags) is guarded by
-- the epoch salt inside @H_sem@ itself: drift changes the digest,
-- hence the slot path, so a stale entry is unreachable without a
-- SHA-256 collision. The legacy unstamped 'writeEntryDisk' /
-- 'readEntryDisk' pair remains for source-compatible readers; the
-- cache itself always writes stamped and reads stamp-checked.
-- Symbol sidecars carry no stamp of their own: every row must name
-- the requested @(H_sem, projIdx)@ slot, otherwise the sidecar is
-- treated as corrupt and yields @[]@ rows (entry still loads).
--
-- Note [W290g10 Instance-Epoch Sem Disk Stamps]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- W287g07 stamped with 'defaultSemEpoch' unconditionally, but a
-- cache instance may be bound to a non-default epoch
-- ('newCoreSemCacheEpoch', e.g. the driver's config-derived
-- epoch): the disk fallback then read files stamped with the
-- default epoch regardless of the instance epoch, so a foreign
-- epoch cache scored a disk HIT on another epoch's entry under
-- the same @(H_sem, projIdx)@ slot. The cache now stamps and
-- checks @cscEpoch@ (its own bound epoch) for entry and sidecar
-- alike; 'newCoreSemCache' instances are unaffected (@cscEpoch@
-- is 'defaultSemEpoch'). Direct 'writeEntryDiskEpoch' /
-- 'readEntryDiskEpoch' callers pass the format epoch explicitly.
-- Epoch-checked sidecar reads ('decodeSymbolsJSONEpoch', used
-- whenever the entry read is epoch-checked) refuse unstamped
-- bare-array sidecars and mismatched/duplicate stamps (rows
-- degrade to @[]@, the entry still loads); legacy unstamped
-- reads accept stamped or bare sidecars. Stamp literals are
-- range-checked ('parseWord64Strict') and must occur exactly
-- once, and negative projection indices never reach the disk
-- layer (safe miss / no-op write).
--
-- Note [W291g02 Exactly-Once Fields and Range-Checked Integers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- W290g10 enforced exactly-once only for the @epoch@ stamp; every
-- other field went through first-wins 'lookup', so a crafted
-- duplicate @projIdx@, @semHash@ or receipt @seed@ rode along
-- behind the honest first occurrence. All required fields now go
-- through 'reqField' (exactly once, entry\/receipt\/symbol rows),
-- including the legacy-mode @epoch@ when present. 'readsInt'
-- parses through 'Integer' with an 'Int' range check because
-- @reads@ at type 'Int' wraps overflow modulo 2^64 (@2^64@
-- aliased slot @0@). Negative @projIdx@\/@proj@\/@numTests@
-- never decode, surrogate @\\u@ escapes are refused (matching
-- 'bytesToStr'), oversized disk hits are served without an
-- eviction cascade, and atomic-write temps are qualified by
-- epoch + length + content prefix (see 'writeEntryDiskWith').

writeEntryDisk :: FilePath -> SemSummaryEntry -> [SymbolEntry] -> IO ()
writeEntryDisk dir e syms = writeEntryDiskWith dir Nothing e syms

-- | Epoch-stamped disk write (see Note [W287g07 Epoch-Stamped Sem
-- Disk Entries]). The cache stamps its instance epoch
-- (see Note [W290g10 Instance-Epoch Sem Disk Stamps]); direct
-- callers pass the format epoch they are writing for.
writeEntryDiskEpoch :: FilePath -> Word64 -> SemSummaryEntry -> [SymbolEntry] -> IO ()
writeEntryDiskEpoch dir epoch e syms = writeEntryDiskWith dir (Just epoch) e syms

writeEntryDiskWith :: FilePath -> Maybe Word64 -> SemSummaryEntry -> [SymbolEntry] -> IO ()
writeEntryDiskWith dir mEpoch e syms
  -- Negative slot indices never reach disk (W290g10): the memory
  -- layer already refuses them, and a planted @_-1.json@ file
  -- must not become readable through the direct disk API.
  | semProjIdx e < 0 = return ()
  | otherwise = do
  -- Totality (INV-QUAL-004): narrowed 'IOException' (every step below
  -- is plain file I\/O); disk stays best-effort.
  res <- try go :: IO (Either IOException ())
  case res of
    Left _ -> return ()
    Right () -> return ()
  where
    go = do
      let path = semEntryPath dir (semHash e) (semProjIdx e)
          spath = semSymPath dir (semHash e) (semProjIdx e)
      -- 'takeDirectory' computes the parent in one pass; the old
      -- local @takeDir@ ran @reverse@, @dropWhile@, @reverse@ (three
      -- traversals) for an identical directory.
      createDirectoryIfMissing True (takeDirectory path)
      atomicWrite path (encodeEntryJSONWith mEpoch e)
      -- Stamped writes stamp the sidecar with the same epoch
      -- (W290g10); unstamped legacy writes keep the bare array.
      case mEpoch of
        Nothing -> atomicWrite spath (encodeSymbolsJSON syms)
        Just ep -> atomicWrite spath (encodeSymbolsJSONEpoch ep syms)
    -- Temp names carry the epoch tag, byte length and a content
    -- prefix (W291g02): two writers racing on one slot under
    -- different epochs (ghcd + driver) previously shared the single
    -- @\<path\>.tmp@ scratch file and could publish torn bytes;
    -- identical content still maps to one deterministic temp name.
    tmpFor path bs =
      path ++ ".tmp-" ++ epochTag ++ "-" ++ show (BS.length bs)
      ++ "-" ++ hexOfBytes (BS.take 8 bs)
      where
        epochTag = case mEpoch of
          Nothing -> "legacy"
          Just ep -> "e" ++ show ep
    atomicWrite path bs = do
      let tmp = tmpFor path bs
      h <- IO.openBinaryFile tmp IO.WriteMode
      BS.hPut h bs
      hFlush h
      hClose h
      renameFilePath tmp path

-- | Best-effort read; 'Nothing' on missing/corrupt files.
readEntryDisk :: FilePath -> Hash256 -> Int -> IO (Maybe (SemSummaryEntry, [SymbolEntry]))
readEntryDisk dir h proj = readEntryDiskWith dir Nothing h proj

-- | Epoch-checked disk read: the entry stamp must equal @epoch@
-- (see Note [W287g07 Epoch-Stamped Sem Disk Entries]); missing or
-- mismatched stamps are a safe miss, never a hit.
readEntryDiskEpoch :: FilePath -> Word64 -> Hash256 -> Int -> IO (Maybe (SemSummaryEntry, [SymbolEntry]))
readEntryDiskEpoch dir epoch h proj = readEntryDiskWith dir (Just epoch) h proj

readEntryDiskWith :: FilePath -> Maybe Word64 -> Hash256 -> Int -> IO (Maybe (SemSummaryEntry, [SymbolEntry]))
readEntryDiskWith dir mEpoch h proj
  -- Negative slots are a safe miss at every layer (W290g10).
  | proj < 0 = return Nothing
  | otherwise = do
  -- Totality (INV-QUAL-004): narrowed 'IOException' (existence probe
  -- plus 'ByteString' reads); corrupt bytes stay a pure 'Left'.
  res <- try go :: IO (Either IOException (Maybe (SemSummaryEntry, [SymbolEntry])))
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
          case decodeEntryJSONWith mEpoch raw of
            Left _ -> return Nothing
            -- Identity check: a file whose embedded hash/index do
            -- not match the requested slot is a safe miss, never a
            -- hit (guards path/content confusion and stale layout).
            Right e
              | semHash e /= h || semProjIdx e /= proj -> return Nothing
              | otherwise -> do
                  syms <- readSyms dir h proj
                  return (Just (e, syms))
    readSyms d hh pp = do
      let spath = semSymPath d hh pp
      exists <- doesFileExist spath
      if not exists
        then return []
        else do
          raw <- BS.readFile spath
          -- Epoch-checked entry reads require an epoch-checked
          -- sidecar (W290g10); legacy reads accept either shape.
          case decodeSymbolsJSONMode mEpoch raw of
            Left _ -> return []
            Right ss
              | all (\s -> symSem s == hh && symProj s == pp) ss -> return ss
              | otherwise -> return []

-- | Atomic publish via 'System.Directory.renameFile' (POSIX rename
-- overwrites atomically; failures are swallowed: disk is best-effort).
renameFilePath :: FilePath -> FilePath -> IO ()
renameFilePath tmp final = do
  res <- try (renameFile tmp final) :: IO (Either IOException ())
  case res of
    Left _ -> return ()
    Right () -> return ()
