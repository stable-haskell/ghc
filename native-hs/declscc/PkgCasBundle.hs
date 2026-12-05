-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic @.pkg-cas@ bundle/archive writer for reproducible
-- @-jN@ builds.
--
-- 'renderBundle' seals every entry set into one canonical archive byte
-- string: entries sort by label, every archive metadata field is zeroed
-- (@mode:0@, @uid:0@, @gid:0@, @mtime:0@), payloads are length-prefixed
-- so framing never depends on content, and no absolute path, @..@
-- segment, timestamp, or worker identity ever feeds a byte. Any input
-- order — sequential @-j1@ emission or any parallel @-jN@
-- completion order — seals the identical bytes and the identical
-- SHA-256 digest ('bundleDigestOf', OS crypto only, never hand-written
-- cryptography). 'verifyBundle' re-parses strictly: unsorted entries,
-- duplicate labels, non-zero metadata, absolute-path labels,
-- truncated frames, and size mismatches all fail closed loudly, so a
-- suspect archive is never linked.
--
-- Only @base@ and @bytestring@ are used (INV-COMP-006): hashing goes
-- only through 'MstgCasHasher' (OS crypto).
--
-- See Note [Deterministic PkgCas -jN Bundle].
--
-- Note [Deterministic PkgCas -jN Bundle]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Bundle reproducibility rests on three sealing facts. First, entry
-- order is canonical: 'renderBundle' sorts by label, so the parallel
-- completion order is unobservable and every schedule seals the same
-- bytes; 'verifyBundle' refuses an unsorted archive loudly, so order
-- can never silently drift. Second, archive metadata is constant:
-- mode, UID, GID, and mtime render as zero on every entry and parse
-- back only as zero, so filesystem stamps and builder identity can
-- never leak into the digest. Third, framing is content-blind:
-- payloads are length-prefixed (@size:@ + exact bytes), so payload
-- bytes that mimic frame delimiters parse back identically and a
-- truncated archive fails closed instead of addressing a prefix.
module PkgCasBundle
  ( BundleEntry (..)
  , checkLabel
  , checkKey
  , mkBundleEntry
  , sortBundleEntries
  , renderEntryFrame
  , renderBundle
  , bundleDigestOf
  , verifyBundle
  , renderManifest
  , manifestDigestOf
  ) where

import Data.Char (isAlphaNum, isDigit, ord)
import Data.List (sortBy)
import Data.Ord (comparing)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BSC

import qualified MstgCasHasher as Cas

-- | One canonical bundle entry: the SCC label, its 64-hex lowercase
-- content key, and the opaque payload bytes. Labels name occurrences
-- only (never files, directories, or worker identities).
-- See Note [Deterministic PkgCas -jN Bundle].
data BundleEntry = BundleEntry
  { beLabel :: String
  , beKey :: String
  , bePayload :: B.ByteString
  } deriving (Eq, Show)

-- | Bundle archive header tag. See Note [Deterministic PkgCas -jN Bundle].
bundleHeaderTag :: String
bundleHeaderTag = "pkgcas-bundle:v1"

-- | Manifest rendering header tag. See Note [Deterministic PkgCas -jN Bundle].
manifestHeaderTag :: String
manifestHeaderTag = "pkgcas-manifest:v1"

-- | Entry frame tags. See Note [Deterministic PkgCas -jN Bundle].
entryTag :: String
entryTag = "entry:"

-- | Trailing frame tag. See Note [Deterministic PkgCas -jN Bundle].
endEntryTag :: String
endEntryTag = "end-entry"

-- | Report whether one label character is archive-safe: alphanumerics
-- plus @. _ + - :@ (the @scc:@ key prefix included). Slashes,
-- backslashes, spaces, and newlines are refused, so absolute paths
-- and temp-dir leaks fail closed.
-- See Note [Deterministic PkgCas -jN Bundle].
isLabelChar :: Char -> Bool
isLabelChar c =
  isAlphaNum c
    || c == '.'
    || c == '_'
    || c == '+'
    || c == '-'
    || c == ':'

-- | Report whether one string contains a @..@ segment anywhere.
-- See Note [Deterministic PkgCas -jN Bundle].
hasDotDot :: String -> Bool
hasDotDot text = case text of
  [] -> False
  [_single] -> False
  (first : second : rest) -> case first == '.' && second == '.' of
    True -> True
    False -> hasDotDot (second : rest)

-- | Require one SCC label to be archive-safe: non-empty, every
-- character in 'isLabelChar', and no @..@ segment. Absolute paths,
-- temp-dir leaks, and parent escapes fail closed loudly.
-- See Note [Deterministic PkgCas -jN Bundle].
checkLabel :: String -> Either String ()
checkLabel label = case label of
  [] -> Left "pkgcas bundle: entry label is empty"
  _nonEmpty : _rest -> case all isLabelChar label of
    False ->
      Left ("pkgcas bundle: entry label carries unsafe characters: "
        ++ show label)
    True -> case hasDotDot label of
      True ->
        Left ("pkgcas bundle: entry label carries a .. segment: "
          ++ show label)
      False -> Right ()

-- | Report whether one character is a lowercase hex digit.
-- See Note [Deterministic PkgCas -jN Bundle].
isLowerHex :: Char -> Bool
isLowerHex c =
  isDigit c || (c >= 'a' && c <= 'f')

-- | Require one content key to be a lowercase 64-hex SHA-256 digest.
-- Truncated, padded, or uppercase digests fail closed loudly.
-- See Note [Deterministic PkgCas -jN Bundle].
checkKey :: String -> Either String ()
checkKey key = case length key == 64 of
  False ->
    Left ("pkgcas bundle: content key has wrong length: " ++ show key)
  True -> case all isLowerHex key of
    False ->
      Left ("pkgcas bundle: content key is not lowercase hex: " ++ show key)
    True -> Right ()

-- | Build one bundle entry, validating the label and key first.
-- Tamper fails closed before any byte is addressed.
-- See Note [Deterministic PkgCas -jN Bundle].
mkBundleEntry :: String -> String -> B.ByteString -> Either String BundleEntry
mkBundleEntry label key payload = do
  checkLabel label
  checkKey key
  Right (BundleEntry label key payload)

-- | Canonical entry order: strictly ascending by label.
-- See Note [Deterministic PkgCas -jN Bundle].
sortBundleEntries :: [BundleEntry] -> [BundleEntry]
sortBundleEntries = sortBy (comparing beLabel)

-- | Render one entry frame: fixed metadata lines (@mode:0@, @uid:0@,
-- @gid:0@, @mtime:0@) plus a @size:@-prefixed payload, so framing is
-- content-blind and builder identity never feeds a byte.
-- See Note [Deterministic PkgCas -jN Bundle].
renderEntryFrame :: BundleEntry -> B.ByteString
renderEntryFrame entry =
  BSC.pack
    ( entryTag ++ beLabel entry ++ "\n"
      ++ "key:" ++ beKey entry ++ "\n"
      ++ "mode:0\nuid:0\ngid:0\nmtime:0\n"
      ++ "size:" ++ show (B.length (bePayload entry)) ++ "\n"
    )
    `B.append` bePayload entry
    `B.append` BSC.pack ("\n" ++ endEntryTag ++ "\n")

-- | Render the canonical bundle archive: the header plus every entry
-- frame in canonical label order. Any input order seals identical
-- bytes on every worker count.
-- See Note [Deterministic PkgCas -jN Bundle].
renderBundle :: [BundleEntry] -> B.ByteString
renderBundle entries =
  BSC.pack (bundleHeaderTag ++ "\ncount:" ++ show (length ordered) ++ "\n")
    `B.append` B.concat (map renderEntryFrame ordered)
  where
    ordered = sortBundleEntries entries

-- | Canonical archive digest: one OS-crypto SHA-256 over the exact
-- rendered bytes. @-j1@ and @-jN@ agree bit-for-bit.
-- See Note [Deterministic PkgCas -jN Bundle].
bundleDigestOf :: B.ByteString -> String
bundleDigestOf bytes = Cas.hashToHex (Cas.hashRaw bytes)

-- ------------------------------------------------------------ parsing

-- | Split off the first @n@ lines, returning the uncopied remainder
-- that still shares the input tail: each call scans only its own
-- lines, so a whole archive parses in one linear pass. A final line
-- without a trailing newline still counts as a line, exactly like the
-- old whole-input split. Fewer than @n@ lines fail closed with
-- 'Nothing'.
-- See Note [Deterministic PkgCas -jN Bundle].
-- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
takeLines :: Int -> String -> Maybe ([String], String)
takeLines n input
  | n <= 0 = Just ([], input)
  | otherwise = case break (== '\n') input of
      (line, []) -> case n == 1 of
        True -> Just ([line], [])
        False -> Nothing
      (line, _nl : rest) -> case takeLines (n - 1) rest of
        Just (ls, remainder) -> Just (line : ls, remainder)
        Nothing -> Nothing

-- | Parse one decimal counter (@count:@\/@size:@ value): non-empty
-- ASCII digits only; anything else fails closed loudly (never 'read').
-- See Note [Deterministic PkgCas -jN Bundle].
parseDecimal :: String -> Either String Int
parseDecimal text = case text of
  [] -> Left "pkgcas bundle: decimal field is empty"
  _present : _rest -> case all isDigit text of
    False -> Left ("pkgcas bundle: decimal field is not digits: " ++ show text)
    True -> Right (foldDecimal text 0)
  where
    foldDecimal remaining acc = case remaining of
      [] -> acc
      (digit : digits) -> foldDecimal digits (acc * 10 + ord digit - ord '0')

-- | Drop one expected line prefix, failing closed otherwise.
-- See Note [Deterministic PkgCas -jN Bundle].
stripTag :: String -> String -> Either String String
stripTag tag line = case splitAt (length tag) line of
  (got, value) -> case got == tag of
    True -> Right value
    False ->
      Left ("pkgcas bundle: expected tag "
        ++ show tag ++ " but found line: " ++ show line)

-- | Parse the two-line archive header, returning the declared entry
-- count and the uncopied remainder. A bad tag or count fails closed
-- loudly.
-- See Note [Deterministic PkgCas -jN Bundle].
parseHeader :: String -> Either String (Int, String)
parseHeader input = case takeLines 2 input of
  Just ([tag, countLine], body) -> do
    case tag == bundleHeaderTag of
      False ->
        Left ("pkgcas bundle: archive has a bad header tag: " ++ show tag)
      True -> Right ()
    countText <- stripTag "count:" countLine
    count <- parseDecimal countText
    Right (count, body)
  _other ->
    Left "pkgcas bundle: truncated archive header: two lines required"

-- | Require exact zeroed archive metadata lines. Any non-zero stamp
-- (mtime, mode, UID, GID) fails closed loudly: builder identity can
-- never slip into a linked archive.
-- See Note [Deterministic PkgCas -jN Bundle].
checkZeroMeta :: String -> String -> String -> String -> Either String ()
checkZeroMeta modeLine uidLine gidLine mtimeLine = do
  case modeLine == "mode:0" of
    False ->
      Left ("pkgcas bundle: non-zero mode metadata refused: "
        ++ show modeLine)
    True -> Right ()
  case uidLine == "uid:0" of
    False ->
      Left ("pkgcas bundle: non-zero uid metadata refused: " ++ show uidLine)
    True -> Right ()
  case gidLine == "gid:0" of
    False ->
      Left ("pkgcas bundle: non-zero gid metadata refused: " ++ show gidLine)
    True -> Right ()
  case mtimeLine == "mtime:0" of
    False ->
      Left ("pkgcas bundle: non-zero mtime metadata refused: "
        ++ show mtimeLine)
    True -> Right ()

-- | Parse entry frames until the input is exhausted: seven header
-- lines, exactly @size@ payload bytes, then the end tag. Returns the
-- entries in file order plus any trailing bytes (callers refuse
-- trailing bytes loudly).
-- See Note [Deterministic PkgCas -jN Bundle].
parseFrames :: String -> Either String ([BundleEntry], String)
parseFrames input = case input of
  [] -> Right ([], [])
  _bytes -> case startsEntry input of
    False -> Right ([], input)
    True -> do
      (entry, after) <- parseOneFrame input
      (entries, trailing) <- parseFrames after
      Right (entry : entries, trailing)
  where
    startsEntry text =
      let (prefix, _after) = splitAt (length entryTag) text
      in prefix == entryTag

-- | Parse one entry frame. Truncated frames, bad tags, tampered keys,
-- and size mismatches fail closed loudly. The payload is taken as
-- exactly @size@ bytes off the shared remainder (no whole-input
-- re-split and rejoin per frame), and packed into a strict
-- 'B.ByteString', so the stored entry never retains the archive tail:
-- a whole archive verifies in linear time and space.
-- See Note [Deterministic PkgCas -jN Bundle].
-- See Note [B3 DeclSCC Perf] in 'DeclSccGraph'.
parseOneFrame :: String -> Either String (BundleEntry, String)
parseOneFrame input = case takeLines 7 input of
  Just ([entryLine, keyLine, modeLine, uidLine, gidLine, mtimeLine, sizeLine], afterHeaders) -> do
    label <- stripTag entryTag entryLine
    key <- stripTag "key:" keyLine
    checkZeroMeta modeLine uidLine gidLine mtimeLine
    sizeText <- stripTag "size:" sizeLine
    size <- parseDecimal sizeText
    let (payloadChars, afterPayload) = splitAt size afterHeaders
    case length payloadChars == size of
      False -> Left "pkgcas bundle: truncated entry payload"
      True -> do
        endTag <- takeEndTag afterPayload
        checkLabel label
        checkKey key
        let payload = BSC.pack payloadChars
        Right (payload `seq` BundleEntry label key payload, endTag)
  _short ->
    Left "pkgcas bundle: truncated entry frame: seven header lines required"

-- | Drop one @\\nend-entry\\n@ separator, failing closed otherwise.
-- See Note [Deterministic PkgCas -jN Bundle].
takeEndTag :: String -> Either String String
takeEndTag input =
  let want = "\n" ++ endEntryTag ++ "\n"
      (got, after) = splitAt (length want) input
  in case got == want of
    True -> Right after
    False -> Left "pkgcas bundle: entry frame misses its end-entry tag"

-- | Require file-order entries to be strictly ascending by label: an
-- unsorted archive or a duplicate label fails closed loudly, so order
-- can never silently drift between @-j1@ and @-jN@.
-- See Note [Deterministic PkgCas -jN Bundle].
checkSortedLabels :: [BundleEntry] -> Either String ()
checkSortedLabels entries = case entries of
  [] -> Right ()
  [_single] -> Right ()
  (first : second : rest) -> case beLabel first < beLabel second of
    False ->
      Left ("pkgcas bundle: entries out of canonical order: "
        ++ show (beLabel first) ++ " before " ++ show (beLabel second))
    True -> checkSortedLabels (second : rest)

-- | Strictly verify one canonical bundle archive, returning its
-- entries in canonical order. Every tamper class fails closed loudly.
-- See Note [Deterministic PkgCas -jN Bundle].
verifyBundle :: B.ByteString -> Either String [BundleEntry]
verifyBundle bytes = do
  (count, body) <- parseHeader (BSC.unpack bytes)
  (entries, trailing) <- parseFrames body
  case trailing of
    [] -> Right ()
    _extra ->
      Left ("pkgcas bundle: archive carries trailing bytes: "
        ++ show (length trailing))
  case length entries == count of
    False ->
      Left ("pkgcas bundle: header count "
        ++ show count ++ " disagrees with " ++ show (length entries)
        ++ " entries")
    True -> Right ()
  checkSortedLabels entries
  Right entries

-- ------------------------------------------------------------ manifest

-- | Canonical manifest rendering: a version header plus sorted
-- @label=key@ lines. Sorting here seals the same manifest whatever
-- order the entries arrived in.
-- See Note [Deterministic PkgCas -jN Bundle].
renderManifest :: [(String, String)] -> String
renderManifest pairs =
  manifestHeaderTag ++ "\n" ++ concatMap renderOne ordered
  where
    ordered = sortBy (comparing fst) pairs
    renderOne (label, key) = label ++ "=" ++ key ++ "\n"

-- | Canonical manifest digest: every pair is integrity-checked first,
-- then the rendering is hashed once through 'MstgCasHasher' (OS
-- crypto). Tampered labels or keys fail closed loudly.
-- See Note [Deterministic PkgCas -jN Bundle].
manifestDigestOf :: [(String, String)] -> Either String String
manifestDigestOf pairs = do
  mapM_ checkPair pairs
  Right (Cas.hashToHex (Cas.hashRaw (BSC.pack (renderManifest pairs))))
  where
    checkPair (label, key) = do
      checkLabel label
      checkKey key
