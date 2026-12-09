-- SPDX-License-Identifier: Apache-2.0
-- | In-process @--daemon@ and @--lsp@ service leg for the unified @ghc@ binary.
--
-- Goal 0037 Phase B3a folds the resident daemon surfaces into @ghc@
-- itself (INV-COMP-007): this module serves LSP 3.17 JSON-RPC sessions
-- and daemon epoch checks strictly in-process. It never spawns a
-- @ghcd@ subprocess (there is no @System.Process@ import anywhere in
-- this module) and the built artifact carries no scripting-language
-- runtime dependency (INV-COMP-006).
--
-- Two independent contracts live here:
--
-- * LSP framing and dispatch (See Note [Unified LSP framing]):
--   @Content-Length@-framed JSON-RPC over stdio with @initialize@,
--   @textDocument\/didOpen@, @shutdown@, @exit@, @textDocument\/hover@,
--   and pull @textDocument\/diagnostic@, plus a push
--   @textDocument\/publishDiagnostics@ builder.
-- * Daemon epoch binding (See Note [Daemon epoch binding]): every
--   session first validates the presenting SHA-256 fingerprint against
--   the bound epoch and fails closed on stale epochs (INV-COMP-008).
--
-- See Note [Unified LSP framing].
-- See Note [Daemon epoch binding].
module GHC.Driver.UnifiedLsp
  ( -- * LSP Content-Length framing
    LspFrameError (..)
  , renderLspFrameError
  , maxLspFrameBytes
  , frameLspBody
  , parseLspFrame
  , utf8ByteLength
    -- * Minimal JSON values
  , JVal (..)
  , parseJson
  , renderJson
  , jsonEscape
  , jMethod
  , jIdRaw
  , jPath
    -- * In-process LSP service
  , LspService (..)
  , DiagItem (..)
  , newLspService
  , diagnosticsFor
  , hoverAt
  , definitionAt
  , isValidLspUri
  , didOpenDocument
  , didChangeDocument
  , upsertDoc
  , renderPublishDiagnostics
  , handleLspBody
  , isExitRequest
  , runLspSession
  , serveLspInProcess
    -- * Daemon epoch binding (INV-COMP-008)
  , DaemonEpoch (..)
  , EpochError (..)
  , renderEpochError
  , isHexFingerprint
  , sha256Hex
  , bindDaemonEpoch
  , validateDaemonEpoch
  ) where

import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (chr, isDigit, isSpace, ord, toLower)
import Data.Word (Word32, Word64, Word8)
import Numeric (showHex)

-- Note [Unified LSP framing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Sessions are @Content-Length@-framed JSON-RPC over stdio, mirroring
-- the frozen @GHC.Driver.Daemon@ line discipline: 'frameLspBody'
-- renders one frame (@Content-Length: N\r\n\r\nBODY@, where @N@ is the
-- UTF-8 byte length of @BODY@) and 'parseLspFrame' splits exactly one
-- frame, failing closed ('LspFrameError') on a missing separator, a
-- missing or malformed length, an over-large body, or a truncated body.
-- Byte counting uses 'utf8ByteLength' (never 'length'), so multibyte
-- bodies frame byte-identically with LSP clients. A truncated frame
-- never yields a partial body: the session ends nonzero with zero
-- further stdout bytes. Requests naming an unknown method answer
-- @-32601@ when they carry an @id@ and stay silent otherwise (they are
-- notifications); malformed JSON answers @-32700@ without dropping the
-- session; @exit@ before @shutdown@ exits nonzero; anything after
-- @shutdown@ except @exit@ answers @-32600@. Phase E2 deepens the
-- document leg: @textDocument\/didOpen@ upserts @(uri, text)@ into the
-- session via 'upsertDoc' (extracted by 'didOpenDocument'), stays
-- silent like @initialized@ even when it carries an @id@, and later
-- @hover@ and pull diagnostics read the opened text. Phase w261 adds
-- @textDocument\/didChange@: a full-sync change (the advertised
-- @textDocumentSync: 1@) replaces the stored text and answers with a
-- @textDocument\/publishDiagnostics@ push for the rescanned text;
-- ranged (incremental) changes refuse whole rather than applying
-- partially. @textDocument\/definition@ locates the first
-- whole-word occurrence of the symbol at the cursor other than the
-- cursor occurrence itself. Document methods validate the
-- @textDocument.uri@ with 'isValidLspUri': a request carrying an
-- @id@ and a missing, mistyped, or malformed URI answers @-32602@
-- (Invalid params) deterministically, while malformed JSON keeps
-- @-32700@ and out-of-range positions keep the null result.
--
-- Note [Daemon epoch binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 forbids serving from stale daemons or caches: the bound
-- 'DaemonEpoch' carries the SHA-256 fingerprint of the active
-- compiler\/RTS\/codegen material, computed by the base-only
-- 'sha256Hex' (FIPS 180-4 over UTF-8 bytes; no OpenSSL, no extra
-- dependency), and 'validateDaemonEpoch' fails closed on an empty
-- bound fingerprint, an empty presenter, a malformed (non-canonical
-- hex) presenter, or any mismatch. A malformed bound fingerprint can
-- never validate, because a presenter must itself be canonical hex to
-- compare at all. 'serveLspInProcess' validates before reading any
-- frame: a stale epoch exits nonzero with zero stdout bytes and the
-- refusal on stderr.

-- | How one frame can fail: every case ends the session nonzero with
-- zero further stdout bytes.
-- See Note [Unified LSP framing].
data LspFrameError
  = FrameNoSeparator
  | FrameNoContentLength
  | FrameBadContentLength String
  | FrameBodyTooLarge Int
  | FrameTruncated Int Int
  deriving (Eq, Show)

-- | Human-readable frame refusal for stderr.
-- See Note [Unified LSP framing].
renderLspFrameError :: LspFrameError -> String
renderLspFrameError FrameNoSeparator =
  "missing header/body separator"
renderLspFrameError FrameNoContentLength =
  "missing Content-Length header"
renderLspFrameError (FrameBadContentLength raw) =
  "malformed Content-Length: " ++ raw
renderLspFrameError (FrameBodyTooLarge n) =
  "body too large: " ++ show n ++ " bytes"
renderLspFrameError (FrameTruncated want have) =
  "truncated body: want " ++ show want ++ " bytes, have " ++ show have

-- | Refuse bodies past 64 MiB before allocating anything.
-- See Note [Unified LSP framing].
maxLspFrameBytes :: Int
maxLspFrameBytes = 67108864

-- | Render one @Content-Length@-framed body (@N@ counts UTF-8 bytes).
-- See Note [Unified LSP framing].
frameLspBody :: String -> String
frameLspBody body =
  "Content-Length: " ++ show (utf8ByteLength body) ++ "\r\n\r\n" ++ body

-- | Split exactly one frame, returning the body and the remainder.
-- See Note [Unified LSP framing].
parseLspFrame :: String -> Either LspFrameError (String, String)
parseLspFrame input =
  case splitHeaderBody input of
    Nothing -> Left FrameNoSeparator
    Just (header, rest) ->
      case findContentLength (splitOnNewline header) of
        Nothing -> Left FrameNoContentLength
        Just raw ->
          case parseDecimal (trim raw) of
            Nothing -> Left (FrameBadContentLength raw)
            Just n ->
              if n > maxLspFrameBytes
                then Left (FrameBodyTooLarge n)
                else case takeUtf8Bytes n rest of
                  Nothing -> Left (FrameTruncated n (utf8ByteLength rest))
                  Just (body, remaining) -> Right (body, remaining)

-- | Split headers from body on the first @\r\n\r\n@.
-- See Note [Unified LSP framing].
splitHeaderBody :: String -> Maybe (String, String)
splitHeaderBody input = go [] input
  where
    go _ [] = Nothing
    go acc ('\r' : '\n' : '\r' : '\n' : rest) = Just (reverse acc, rest)
    go acc (c : cs) = go (c : acc) cs

-- | Split on newlines (headers use @\r\n@; the trailing @\r@ is
-- removed by 'trim' at the use site).
-- See Note [Unified LSP framing].
splitOnNewline :: String -> [String]
splitOnNewline [] = [""]
splitOnNewline ('\n' : cs) = "" : splitOnNewline cs
splitOnNewline (c : cs) =
  case splitOnNewline cs of
    [] -> [[c]]
    (line : rest) -> (c : line) : rest

-- | Drop surrounding whitespace (including the header @\r@).
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | First @Content-Length@ header value, matched case-insensitively.
-- See Note [Unified LSP framing].
findContentLength :: [String] -> Maybe String
findContentLength [] = Nothing
findContentLength (line : rest) =
  case break (== ':') line of
    (name, ':' : value) ->
      if lowerTrimmed name == "content-length"
        then Just (trim value)
        else findContentLength rest
    (_, _) -> findContentLength rest
  where
    lowerTrimmed = map toLower . trim

-- | Total decimal parse: nonempty all-digit input only.
parseDecimal :: String -> Maybe Int
parseDecimal [] = Nothing
parseDecimal chars =
  if all isDigit chars then Just (foldDigits chars 0) else Nothing
  where
    foldDigits [] acc = acc
    foldDigits (c : cs) acc = foldDigits cs (acc * 10 + decValue c)
    decValue '0' = 0
    decValue '1' = 1
    decValue '2' = 2
    decValue '3' = 3
    decValue '4' = 4
    decValue '5' = 5
    decValue '6' = 6
    decValue '7' = 7
    decValue '8' = 8
    decValue '9' = 9
    decValue _ = 0

-- | Take exactly @n@ UTF-8 bytes without splitting a character;
-- 'Nothing' when the input ends early or a character straddles the
-- boundary (both spell a truncated body).
-- See Note [Unified LSP framing].
takeUtf8Bytes :: Int -> String -> Maybe (String, String)
takeUtf8Bytes n chars = go n chars []
  where
    go 0 rest acc = Just (reverse acc, rest)
    go _ [] _ = Nothing
    go m (c : rest) acc =
      let enc = utf8EncodeChar c
          k = length enc
      in if k > m then Nothing else go (m - k) rest (c : acc)

-- | UTF-8 byte length of a 'String' (what @Content-Length@ counts).
-- See Note [Unified LSP framing].
utf8ByteLength :: String -> Int
utf8ByteLength chars = sum (map (length . utf8EncodeChar) chars)

-- | UTF-8 encoding of one character.
utf8EncodeChar :: Char -> [Word8]
utf8EncodeChar c =
  let n = ord c
  in if n < 0x80
    then [fromIntegral n]
    else if n < 0x800
      then
        [ fromIntegral (0xC0 .|. (n `shiftR` 6))
        , fromIntegral (0x80 .|. (n .&. 0x3F))
        ]
      else if n < 0x10000
        then
          [ fromIntegral (0xE0 .|. (n `shiftR` 12))
          , fromIntegral (0x80 .|. ((n `shiftR` 6) .&. 0x3F))
          , fromIntegral (0x80 .|. (n .&. 0x3F))
          ]
        else
          [ fromIntegral (0xF0 .|. (n `shiftR` 18))
          , fromIntegral (0x80 .|. ((n `shiftR` 12) .&. 0x3F))
          , fromIntegral (0x80 .|. ((n `shiftR` 6) .&. 0x3F))
          , fromIntegral (0x80 .|. (n .&. 0x3F))
          ]

-- | SHA-256 hex digest of the UTF-8 bytes of a 'String' (FIPS 180-4).
-- Base-only on purpose: the epoch binding must not grow the trusted
-- dependency set (INV-COMP-006).
-- See Note [Daemon epoch binding].
sha256Hex :: String -> String
sha256Hex message =
  let bytes = concatMap utf8EncodeChar message
      bitLen = fromIntegral (length bytes) * 8 :: Word64
      padded = padMessage bytes bitLen
      blocks = chunksOf 64 padded
      final = foldBlocks blocks initialHash
  in concatMap (padHex 8 . wordToHex) final
  where
    wordToHex w = showHex w ""
    foldBlocks [] hs = hs
    foldBlocks (block : rest) hs = foldBlocks rest (compressBlock hs block)

-- | Left-pad a hex rendering with @0@ to a fixed width.
padHex :: Int -> String -> String
padHex width digits = replicate (width - length digits) '0' ++ digits

-- | SHA-256 initial hash state.
initialHash :: [Word32]
initialHash =
  [ 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
  ]

-- | SHA-256 round constants.
k256 :: [Word32]
k256 =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5
  , 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3
  , 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc
  , 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7
  , 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13
  , 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3
  , 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5
  , 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208
  , 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]

-- | Append @0x80@, zero pad to 56 mod 64, then the 64-bit big-endian
-- bit length.
padMessage :: [Word8] -> Word64 -> [Word8]
padMessage bytes bitLen =
  let withOne = bytes ++ [0x80]
      zeroCount = (56 - (length withOne `mod` 64)) `mod` 64
  in withOne ++ replicate zeroCount 0x00 ++ word64ToBytes bitLen

-- | Big-endian 8-byte rendering of a 'Word64'.
word64ToBytes :: Word64 -> [Word8]
word64ToBytes w =
  [ fromIntegral ((w `shiftR` 56) .&. 0xff)
  , fromIntegral ((w `shiftR` 48) .&. 0xff)
  , fromIntegral ((w `shiftR` 40) .&. 0xff)
  , fromIntegral ((w `shiftR` 32) .&. 0xff)
  , fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

-- | Split into fixed-size chunks; the padding above guarantees every
-- chunk is full, and a short tail is refused by 'compressBlock'.
chunksOf :: Int -> [a] -> [[a]]
chunksOf n xs
  | n <= 0 = []
  | otherwise =
    case splitAt n xs of
      ([], _) -> []
      (chunk, rest) -> chunk : chunksOf n rest

-- | Total index into the message schedule (out of range reads zero;
-- reachable indices are always in range).
scheduleAt :: [Word32] -> Int -> Word32
scheduleAt [] _ = 0
scheduleAt (w : _) 0 = w
scheduleAt (_ : ws) n = scheduleAt ws (n - 1)

-- | Expand 16 input words into the 64-word schedule.
expandSchedule :: [Word32] -> [Word32]
expandSchedule seed = go seed 16
  where
    go ws i
      | i >= 64 = ws
      | otherwise =
        let w = scheduleAt ws (i - 16)
              + smallSigma0 (scheduleAt ws (i - 15))
              + scheduleAt ws (i - 7)
              + smallSigma1 (scheduleAt ws (i - 2))
        in go (ws ++ [w]) (i + 1)

-- | Compress one 64-byte block into the running state; a short block
-- (unreachable after 'padMessage') leaves the state unchanged rather
-- than crashing.
compressBlock :: [Word32] -> [Word8] -> [Word32]
compressBlock hs block =
  case hs of
    [a0, b0, c0, d0, e0, f0, g0, h0] ->
      if length block == 64
        then
          let ws = expandSchedule (bytesToWords block)
              (a, b, c, d, e, f, g, h) =
                runRounds k256 ws (a0, b0, c0, d0, e0, f0, g0, h0)
          in [a0 + a, b0 + b, c0 + c, d0 + d, e0 + e, f0 + f, g0 + g, h0 + h]
        else hs
    _ -> hs

-- | Sixteen big-endian words of a 64-byte block.
bytesToWords :: [Word8] -> [Word32]
bytesToWords [] = []
bytesToWords (b1 : b2 : b3 : b4 : rest) =
  (fromIntegral b1 `shiftL` 24
    .|. fromIntegral b2 `shiftL` 16
    .|. fromIntegral b3 `shiftL` 8
    .|. fromIntegral b4) : bytesToWords rest
bytesToWords (_ : _) = []

-- | Sixty-four rounds over the schedule and constants.
runRounds
  :: [Word32]
  -> [Word32]
  -> (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
  -> (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
runRounds [] _ st = st
runRounds _ [] st = st
runRounds (k : ks) (w : ws) (a, b, c, d, e, f, g, h) =
  let s1 = bigSigma1 e
      ch = (e .&. f) `xor` (complement e .&. g)
      t1 = h + s1 + ch + k + w
      s0 = bigSigma0 a
      maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
      t2 = s0 + maj
  in runRounds ks ws (t1 + t2, a, b, c, d + t1, e, f, g)

-- | SHA-256 logical functions.
bigSigma0 :: Word32 -> Word32
bigSigma0 x = rotateR x 2 `xor` rotateR x 13 `xor` rotateR x 22

-- | SHA-256 logical functions.
bigSigma1 :: Word32 -> Word32
bigSigma1 x = rotateR x 6 `xor` rotateR x 11 `xor` rotateR x 25

-- | SHA-256 logical functions.
smallSigma0 :: Word32 -> Word32
smallSigma0 x = rotateR x 7 `xor` rotateR x 18 `xor` shiftR x 3

-- | SHA-256 logical functions.
smallSigma1 :: Word32 -> Word32
smallSigma1 x = rotateR x 17 `xor` rotateR x 19 `xor` shiftR x 10

-- | Minimal JSON values: just enough to route LSP requests without a
-- parsing dependency.
data JVal
  = JNull
  | JBool Bool
  | JStr String
  | JNum String
  | JArr [JVal]
  | JObj [(String, JVal)]
  deriving (Eq, Show)

-- | Total recursive-descent parse; 'Left' names the refusal, never a
-- crash. Trailing non-space bytes refuse as well.
parseJson :: String -> Either String JVal
parseJson input =
  case parseValue (dropWhile isSpace input) of
    Nothing -> Left "json: no value"
    Just (val, rest) ->
      if all isSpace rest
        then Right val
        else Left "json: trailing characters"

-- | Parse one value from space-skipped input.
parseValue :: String -> Maybe (JVal, String)
parseValue input =
  case dropWhile isSpace input of
    ('{' : rest) -> parseObjectFields rest
    ('[' : rest) -> parseArrayElems rest
    ('"' : rest) ->
      case parseQuoted rest of
        Nothing -> Nothing
        Just (str, rest2) -> Just (JStr str, rest2)
    ('t' : 'r' : 'u' : 'e' : rest) -> Just (JBool True, rest)
    ('f' : 'a' : 'l' : 's' : 'e' : rest) -> Just (JBool False, rest)
    ('n' : 'u' : 'l' : 'l' : rest) -> Just (JNull, rest)
    chars@(c : _) ->
      if c == '-' || isDigit c then parseNumber chars else Nothing
    [] -> Nothing

-- | Parse object fields after the opening brace (empty objects allowed,
-- trailing commas refused).
parseObjectFields :: String -> Maybe (JVal, String)
parseObjectFields input =
  case dropWhile isSpace input of
    ('}' : rest) -> Just (JObj [], rest)
    ('"' : rest) ->
      case parseQuoted rest of
        Nothing -> Nothing
        Just (key, rest1) ->
          case dropWhile isSpace rest1 of
            (':' : rest2) ->
              case parseValue rest2 of
                Nothing -> Nothing
                Just (val, rest3) ->
                  case dropWhile isSpace rest3 of
                    (',' : rest4) ->
                      case parseObjectFields rest4 of
                        Nothing -> Nothing
                        Just (JObj more, rest5) ->
                          Just (JObj ((key, val) : more), rest5)
                        Just (_, _) -> Nothing
                    ('}' : rest4) -> Just (JObj [(key, val)], rest4)
                    _ -> Nothing
            _ -> Nothing
    _ -> Nothing

-- | Parse array elements after the opening bracket (empty arrays
-- allowed, trailing commas refused).
parseArrayElems :: String -> Maybe (JVal, String)
parseArrayElems input =
  case dropWhile isSpace input of
    (']' : rest) -> Just (JArr [], rest)
    _ ->
      case parseValue input of
        Nothing -> Nothing
        Just (val, rest1) ->
          case dropWhile isSpace rest1 of
            (',' : rest2) ->
              case parseArrayElems rest2 of
                Nothing -> Nothing
                Just (JArr more, rest3) -> Just (JArr (val : more), rest3)
                Just (_, _) -> Nothing
            (']' : rest2) -> Just (JArr [val], rest2)
            _ -> Nothing

-- | Parse a string body after the opening quote, with escapes
-- (including @\uXXXX@); literal control characters refuse.
parseQuoted :: String -> Maybe (String, String)
parseQuoted input = go input []
  where
    go [] _ = Nothing
    go ('"' : rest) acc = Just (reverse acc, rest)
    go ('\\' : c : rest) acc =
      case c of
        '"' -> go rest ('"' : acc)
        '\\' -> go rest ('\\' : acc)
        '/' -> go rest ('/' : acc)
        'b' -> go rest ('\b' : acc)
        'f' -> go rest ('\f' : acc)
        'n' -> go rest ('\n' : acc)
        'r' -> go rest ('\r' : acc)
        't' -> go rest ('\t' : acc)
        'u' ->
          case rest of
            (h1 : h2 : h3 : h4 : rest2) ->
              case hex4 h1 h2 h3 h4 of
                Nothing -> Nothing
                Just n -> go rest2 (chr n : acc)
            _ -> Nothing
        _ -> Nothing
    go (c : rest) acc =
      if ord c < 0x20 then Nothing else go rest (c : acc)

-- | Four hex digits to an integer.
hex4 :: Char -> Char -> Char -> Char -> Maybe Int
hex4 h1 h2 h3 h4 =
  case (hexValue h1, hexValue h2, hexValue h3, hexValue h4) of
    (Just a, Just b, Just c, Just d) ->
      Just (a * 4096 + b * 256 + c * 16 + d)
    _ -> Nothing

-- | One hex digit to an integer.
hexValue :: Char -> Maybe Int
hexValue c
  | c >= '0' && c <= '9' = Just (ord c - ord '0')
  | c >= 'a' && c <= 'f' = Just (ord c - ord 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (ord c - ord 'A' + 10)
  | otherwise = Nothing

-- | Parse a number lexeme (kept as text; never converted with @read@).
parseNumber :: String -> Maybe (JVal, String)
parseNumber input =
  let (neg, s1) =
        case input of
          ('-' : rest) -> (True, rest)
          _ -> (False, input)
  in case span isDigit s1 of
    ([], _) -> Nothing
    (intPart, s2) ->
      let (fracPart, s3) =
            case s2 of
              ('.' : r) ->
                case span isDigit r of
                  ([], _) -> ("", s2)
                  (frac, r2) -> ('.' : frac, r2)
              _ -> ("", s2)
          (expPart, s4) =
            case s3 of
              (e : r) | e == 'e' || e == 'E' ->
                let (sign, r1) =
                      case r of
                        ('+' : r2) -> ("+", r2)
                        ('-' : r2) -> ("-", r2)
                        _ -> ("", r)
                in case span isDigit r1 of
                  ([], _) -> ("", s3)
                  (digits, r2) -> (e : sign ++ digits, r2)
              _ -> ("", s3)
          prefix = if neg then "-" else ""
      in Just (JNum (prefix ++ intPart ++ fracPart ++ expPart), s4)

-- | Escape a string for JSON rendering.
jsonEscape :: String -> String
jsonEscape [] = []
jsonEscape (c : cs) =
  case c of
    '"' -> '\\' : '"' : jsonEscape cs
    '\\' -> '\\' : '\\' : jsonEscape cs
    '\b' -> '\\' : 'b' : jsonEscape cs
    '\f' -> '\\' : 'f' : jsonEscape cs
    '\n' -> '\\' : 'n' : jsonEscape cs
    '\r' -> '\\' : 'r' : jsonEscape cs
    '\t' -> '\\' : 't' : jsonEscape cs
    _ ->
      if ord c < 0x20
        then '\\' : 'u' : padHex 4 (showHex (ord c) "") ++ jsonEscape cs
        else c : jsonEscape cs

-- | Render a value back to JSON.
renderJson :: JVal -> String
renderJson JNull = "null"
renderJson (JBool True) = "true"
renderJson (JBool False) = "false"
renderJson (JNum lexeme) = lexeme
renderJson (JStr str) = "\"" ++ jsonEscape str ++ "\""
renderJson (JArr vals) = "[" ++ joinWith "," (map renderJson vals) ++ "]"
renderJson (JObj pairs) =
  "{" ++ joinWith "," (map renderPair pairs) ++ "}"
  where
    renderPair (key, val) = "\"" ++ jsonEscape key ++ "\":" ++ renderJson val

-- | Total comma join.
joinWith :: String -> [String] -> String
joinWith _ [] = ""
joinWith _ [one] = one
joinWith sep (first : rest) = first ++ sep ++ joinWith sep rest

-- | The @method@ of an object request, if present and a string.
jMethod :: JVal -> Maybe String
jMethod val =
  case jLookup "method" val of
    Just (JStr method) -> Just method
    Just _ -> Nothing
    Nothing -> Nothing

-- | The @id@ of a request rendered for echoing: numbers verbatim,
-- strings quoted; anything else (or a missing @id@) marks a
-- notification with no reply.
jIdRaw :: JVal -> Maybe String
jIdRaw val =
  case jLookup "id" val of
    Just (JNum lexeme) -> Just lexeme
    Just (JStr str) -> Just ("\"" ++ jsonEscape str ++ "\"")
    Just _ -> Nothing
    Nothing -> Nothing

-- | One object field by name.
jLookup :: String -> JVal -> Maybe JVal
jLookup key (JObj pairs) = assocLookupJ key pairs
jLookup _ _ = Nothing

-- | Association lookup over object fields.
assocLookupJ :: String -> [(String, JVal)] -> Maybe JVal
assocLookupJ _ [] = Nothing
assocLookupJ key ((name, val) : rest) =
  if key == name then Just val else assocLookupJ key rest

-- | Nested lookup down a key path.
jPath :: [String] -> JVal -> Maybe JVal
jPath [] val = Just val
jPath (key : keys) (JObj pairs) =
  case assocLookupJ key pairs of
    Nothing -> Nothing
    Just val -> jPath keys val
jPath (_ : _) _ = Nothing

-- | In-process LSP session state: initialization and shutdown arms,
-- open documents as @(uri, text)@, and hover facts as
-- @(symbol, markdown)@. Everything lives in memory; no @.hie@ files,
-- no subprocess, no sockets.
-- See Note [Unified LSP framing].
data LspService = LspService
  { svcInitialized :: Bool
  , svcShutdown :: Bool
  , svcDocs :: [(String, String)]
  , svcFacts :: [(String, String)]
  } deriving (Eq, Show)

-- | One pull/push diagnostic item.
data DiagItem = DiagItem
  { diagLine :: Int
  , diagChar :: Int
  , diagMessage :: String
  , diagSeverity :: Int
  } deriving (Eq, Show)

-- | Fresh session over documents and hover facts.
newLspService :: [(String, String)] -> [(String, String)] -> LspService
newLspService docs facts = LspService False False docs facts

-- | Deterministic document checks: lines past 200 characters warn,
-- and tab characters warn. Unknown documents are the caller's concern
-- (pull answers an empty list for them); this function only scans text.
diagnosticsFor :: String -> String -> [DiagItem]
diagnosticsFor _ text = concat (zipWith lineDiags [0 ..] (splitOnNewline text))
  where
    lineDiags n line = longDiag n line ++ tabDiag n line
    longDiag n line =
      if length line > 200
        then [DiagItem n 200 "line exceeds 200 characters" 2]
        else []
    tabDiag n line =
      case findTab line 0 of
        Nothing -> []
        Just k -> [DiagItem n k "tab character" 2]
    findTab [] _ = Nothing
    findTab (c : cs) k = if c == '\t' then Just k else findTab cs (k + 1)

-- | Look up the symbol under @(line, character)@ in the hover facts.
-- Out-of-range positions, non-word cursors, and unknown symbols all
-- answer 'Nothing' (rendered as a JSON null hover).
hoverAt :: [(String, String)] -> String -> Int -> Int -> Maybe String
hoverAt facts text line char =
  case indexLine (splitOnNewline text) line of
    Nothing -> Nothing
    Just docLine ->
      let (left, right) = splitAt char docLine
          word = reverse (takeWhile isWordChar (reverse left))
            ++ takeWhile isWordChar right
      in if null word then Nothing else assocLookup word facts
  where
    indexLine [] _ = Nothing
    indexLine (l : _) 0 = Just l
    indexLine (_ : ls) n = indexLine ls (n - 1)

-- | The word under @(line, character)@ in a document, paired with
-- the column where the word starts; 'Nothing' for out-of-range
-- lines and non-word cursors.
-- See Note [Unified LSP framing].
wordAtPosition :: String -> Int -> Int -> Maybe (String, Int)
wordAtPosition text line char =
  case indexLineL (splitOnNewline text) line of
    Nothing -> Nothing
    Just docLine ->
      let (left, right) = splitAt char docLine
          leftWord = reverse (takeWhile isWordChar (reverse left))
          rightWord = takeWhile isWordChar right
          word = leftWord ++ rightWord
      in if null word
        then Nothing
        else Just (word, length left - length leftWord)
  where
    indexLineL [] _ = Nothing
    indexLineL (l : _) 0 = Just l
    indexLineL (_ : ls) n = indexLineL ls (n - 1)

-- | Whole-word occurrences of a symbol in one line, as
-- @(startColumn, endColumn)@ pairs in reading order.
-- See Note [Unified LSP framing].
wordOccurrencesInLine :: String -> String -> [(Int, Int)]
wordOccurrencesInLine target = go 0
  where
    go _ [] = []
    go pos (c : cs)
      | isWordChar c =
        let (word, rest) = span isWordChar (c : cs)
            end = pos + length word
            here = if word == target then [(pos, end)] else []
        in here ++ go end rest
      | otherwise = go (pos + 1) cs

-- | Locate the definition of the symbol under @(line, character)@:
-- the first whole-word occurrence of that symbol in the document
-- other than the occurrence under the cursor (falling back to the
-- cursor occurrence when it is the only one). Returns
-- @(line, startCharacter, endCharacter)@; 'Nothing' when there is
-- no word under the cursor.
-- See Note [Unified LSP framing].
definitionAt :: String -> Int -> Int -> Maybe (Int, Int, Int)
definitionAt text line char =
  case wordAtPosition text line char of
    Nothing -> Nothing
    Just (word, wordStart) ->
      let occurrences =
            concatMap
              ( \indexed ->
                  let (n, docLine) = indexed
                  in
                    [ (n, s, e)
                    | (s, e) <- wordOccurrencesInLine word docLine
                    ]
              )
              (zip [0 ..] (splitOnNewline text))
          cursorOccurrence (n, s, _) = n == line && s == wordStart
      in case filter (not . cursorOccurrence) occurrences of
        (first : _) -> Just first
        [] ->
          case occurrences of
            (first : _) -> Just first
            [] -> Nothing

-- | Whether a character belongs to a hoverable symbol.
isWordChar :: Char -> Bool
isWordChar c =
  (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c == '_'
    || c == '\''

-- | Association lookup over @(key, value)@ pairs.
assocLookup :: String -> [(String, String)] -> Maybe String
assocLookup _ [] = Nothing
assocLookup key ((name, val) : rest) =
  if key == name then Just val else assocLookup key rest

-- | Extract @(uri, text)@ from a @textDocument\/didOpen@ body:
-- @params.textDocument.uri@ and @params.textDocument.text@, both
-- strings. Anything else is 'Nothing' and the notification is dropped
-- without touching the session.
-- See Note [Unified LSP framing].
didOpenDocument :: JVal -> Maybe (String, String)
didOpenDocument val =
  case
    ( jPath ["params", "textDocument", "uri"] val
    , jPath ["params", "textDocument", "text"] val
    )
  of
    (Just (JStr uri), Just (JStr text)) -> Just (uri, text)
    _ -> Nothing

-- | Whether a string is a well-formed document URI for this
-- service: a lowercase scheme (@[a-z][a-z0-9+.-]*@, e.g. @file@ or
-- @untitled@), a @://@ separator (or @:@ for opaque schemes such as
-- @untitled:Untitled-1@), a non-empty remainder, and no spaces or
-- control characters anywhere. Anything else refuses fail-closed
-- with @-32602@ at the dispatch layer.
-- See Note [Unified LSP framing].
isValidLspUri :: String -> Bool
isValidLspUri uri =
  case break (== ':') uri of
    (scheme, ':' : rest) ->
      isValidScheme scheme
        && validRemainder rest
        && all uriCharOk uri
    _ -> False
  where
    isValidScheme [] = False
    isValidScheme (c : cs) =
      (c >= 'a' && c <= 'z') && all schemeChar cs
    schemeChar c =
      (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')
        || c == '+' || c == '.' || c == '-'
    validRemainder ('/' : '/' : more) = not (null more)
    validRemainder more = not (null more)
    uriCharOk c = ord c > 0x20 && ord c /= 0x7F && c /= '"'

-- | Extract @(uri, text)@ from a @textDocument\/didChange@ body: the
-- @params.textDocument.uri@ plus the final full-sync entry of
-- @params.contentChanges@ (each entry must carry a string @text@
-- and no @range@; ranged incremental changes refuse whole).
-- Anything else is 'Nothing' and the change is dropped untouched.
-- See Note [Unified LSP framing].
didChangeDocument :: JVal -> Maybe (String, String)
didChangeDocument val =
  case
    ( jPath ["params", "textDocument", "uri"] val
    , jPath ["params", "contentChanges"] val
    )
  of
    (Just (JStr uri), Just (JArr changes)) ->
      case fullSyncTexts changes of
        Nothing -> Nothing
        Just [] -> Nothing
        Just texts -> Just (uri, lastText texts)
    _ -> Nothing
  where
    lastText [] = ""
    lastText [one] = one
    lastText (_ : rest) = lastText rest
    fullSyncTexts [] = Just []
    fullSyncTexts (change : rest) =
      case changeText change of
        Nothing -> Nothing
        Just text ->
          case fullSyncTexts rest of
            Nothing -> Nothing
            Just more -> Just (text : more)
    changeText (JObj pairs) =
      case (assocLookupJ "text" pairs, assocLookupJ "range" pairs) of
        (Just (JStr text), Nothing) -> Just text
        _ -> Nothing
    changeText _ = Nothing

-- | Upsert @(uri, text)@ into the open-document list: a matching @uri@
-- is replaced in place, otherwise the pair is appended. Total.
-- See Note [Unified LSP framing].
upsertDoc :: [(String, String)] -> String -> String -> [(String, String)]
upsertDoc [] uri text = [(uri, text)]
upsertDoc ((name, old) : rest) uri text =
  if name == uri
    then (uri, text) : rest
    else (name, old) : upsertDoc rest uri text

-- | Render one diagnostic item (LSP 3.17 shape).
renderDiagItem :: DiagItem -> String
renderDiagItem (DiagItem line char message severity) =
  "{\"range\":{\"start\":{\"line\":" ++ show line
    ++ ",\"character\":" ++ show char
    ++ "},\"end\":{\"line\":" ++ show line
    ++ ",\"character\":" ++ show char
    ++ "}},\"severity\":" ++ show severity
    ++ ",\"source\":\"unified-ghc\",\"message\":\""
    ++ jsonEscape message ++ "\"}"

-- | Push @textDocument\/publishDiagnostics@ notification body.
renderPublishDiagnostics :: String -> [DiagItem] -> String
renderPublishDiagnostics uri items =
  "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/publishDiagnostics\""
    ++ ",\"params\":{\"uri\":\"" ++ jsonEscape uri
    ++ "\",\"diagnostics\":[" ++ joinWith "," (map renderDiagItem items)
    ++ "]}}"

-- | Pull @textDocument\/diagnostic@ response body for a rendered @id@.
renderDiagnosticPull :: String -> [DiagItem] -> String
renderDiagnosticPull idRaw items =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ idRaw
    ++ ",\"result\":{\"kind\":\"full\",\"items\":["
    ++ joinWith "," (map renderDiagItem items) ++ "]}}"

-- | @initialize@ result for a rendered @id@.
initializeResult :: String -> String
initializeResult idRaw =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ idRaw
    ++ ",\"result\":{\"capabilities\":{\"hoverProvider\":true"
    ++ ",\"definitionProvider\":true"
    ++ ",\"diagnosticProvider\":{},\"textDocumentSync\":1}"
    ++ ",\"serverInfo\":{\"name\":\"unified-ghc\",\"version\":\"Phase-B3a\"}}}"

-- | @shutdown@ result for a rendered @id@.
shutdownResult :: String -> String
shutdownResult idRaw =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ idRaw ++ ",\"result\":null}"

-- | JSON-RPC error object; a missing @id@ renders null.
rpcError :: Maybe String -> Int -> String -> String
rpcError mid code message =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ idOrNull
    ++ ",\"error\":{\"code\":" ++ show code
    ++ ",\"message\":\"" ++ jsonEscape message ++ "\"}}"
  where
    idOrNull =
      case mid of
        Just i -> i
        Nothing -> "null"

-- | Reply helper: notifications (no @id@) stay silent.
replyOpt :: Maybe String -> (String -> String) -> [String]
replyOpt mid build =
  case mid of
    Nothing -> []
    Just i -> [build i]

-- | Handle one request body: the new state plus zero or one reply
-- bodies (notifications never reply). Malformed JSON answers
-- @-32700@; unknown methods answer @-32601@; requests before
-- @initialize@ answer @-32002@; anything but @exit@ after @shutdown@
-- answers @-32600@. @textDocument\/didOpen@ upserts the document and
-- stays silent.
-- See Note [Unified LSP framing].
handleLspBody :: LspService -> String -> (LspService, [String])
handleLspBody svc body =
  case parseJson body of
    Left _ -> (svc, [rpcError Nothing (-32700) "Parse error"])
    Right val ->
      case jMethod val of
        Nothing ->
          case jIdRaw val of
            Nothing -> (svc, [])
            Just i -> (svc, [rpcError (Just i) (-32600) "Invalid request"])
        Just method -> dispatch method (jIdRaw val) val
  where
    initialized = svcInitialized svc
    shutdown = svcShutdown svc
    docs = svcDocs svc
    facts = svcFacts svc
    dispatch "initialize" mid _ =
      (LspService True shutdown docs facts, replyOpt mid initializeResult)
    dispatch "initialized" _ _ = (svc, [])
    dispatch "shutdown" mid _ =
      (LspService initialized True docs facts, replyOpt mid shutdownResult)
    dispatch "exit" _ _ = (svc, [])
    dispatch "textDocument/hover" mid val = gated mid (hoverReply mid val)
    dispatch "textDocument/definition" mid val =
      gated mid (definitionReply mid val)
    dispatch "textDocument/diagnostic" mid val = gated mid (diagReply mid val)
    dispatch "textDocument/didOpen" mid val = gated mid (didOpenReply mid val)
    dispatch "textDocument/didChange" mid val =
      gated mid (didChangeReply mid val)
    dispatch _ mid _ =
      case mid of
        Nothing -> (svc, [])
        Just i -> (svc, [rpcError (Just i) (-32601) "Method not found"])
    gated mid action =
      if shutdown
        then
          ( LspService initialized shutdown docs facts
          , replyOpt mid
            (\i -> rpcError (Just i) (-32600) "Invalid request after shutdown")
          )
        else
          if initialized
            then action
            else
              ( svc
              , replyOpt mid
                (\i -> rpcError (Just i) (-32002) "Server not initialized")
              )
    uriOf val =
      case jPath ["params", "textDocument", "uri"] val of
        Just (JStr uri) -> Just uri
        _ -> Nothing
    invalidParamsReply mid message =
      case mid of
        Nothing -> (svc, [])
        Just i -> (svc, [rpcError (Just i) (-32602) message])
    hoverReply mid val =
      case mid of
        Nothing -> (svc, [])
        Just i ->
          case uriOf val of
            Nothing ->
              invalidParamsReply mid
                "Invalid params: missing textDocument.uri"
            Just uri
              | not (isValidLspUri uri) ->
                invalidParamsReply mid "Invalid params: invalid URI"
              | otherwise ->
                case hoverResult val of
                  Nothing ->
                    ( svc
                    , [ "{\"jsonrpc\":\"2.0\",\"id\":" ++ i
                          ++ ",\"result\":null}"
                      ]
                    )
                  Just markdown ->
                    ( svc
                    , [ "{\"jsonrpc\":\"2.0\",\"id\":" ++ i
                          ++ ",\"result\":{\"contents\":{\"kind\":\"markdown\",\"value\":\""
                          ++ jsonEscape markdown ++ "\"}}}"
                      ]
                    )
    definitionReply mid val =
      case mid of
        Nothing -> (svc, [])
        Just i ->
          case uriOf val of
            Nothing ->
              invalidParamsReply mid
                "Invalid params: missing textDocument.uri"
            Just uri
              | not (isValidLspUri uri) ->
                invalidParamsReply mid "Invalid params: invalid URI"
              | otherwise ->
                case definitionResult val of
                  Nothing ->
                    ( svc
                    , [ "{\"jsonrpc\":\"2.0\",\"id\":" ++ i
                          ++ ",\"result\":null}"
                      ]
                    )
                  Just (defLine, defStart, defEnd) ->
                    ( svc
                    , [ "{\"jsonrpc\":\"2.0\",\"id\":" ++ i
                          ++ ",\"result\":{\"uri\":\"" ++ jsonEscape uri
                          ++ "\",\"range\":{\"start\":{\"line\":"
                          ++ show defLine
                          ++ ",\"character\":" ++ show defStart
                          ++ "},\"end\":{\"line\":" ++ show defLine
                          ++ ",\"character\":" ++ show defEnd ++ "}}}"
                      ]
                    )
    definitionResult val =
      case
        ( jPath ["params", "textDocument", "uri"] val
        , jPath ["params", "position", "line"] val
        , jPath ["params", "position", "character"] val
        )
      of
        (Just (JStr uri), Just (JNum lineRaw), Just (JNum charRaw)) ->
          case (parseDecimal lineRaw, parseDecimal charRaw) of
            (Just line, Just char) ->
              case assocLookup uri docs of
                Just text -> definitionAt text line char
                Nothing -> Nothing
            _ -> Nothing
        _ -> Nothing
    diagReply mid val =
      case mid of
        Nothing -> (svc, [])
        Just i ->
          case uriOf val of
            Nothing ->
              invalidParamsReply mid
                "Invalid params: missing textDocument.uri"
            Just uri
              | isValidLspUri uri ->
                (svc, [renderDiagnosticPull i (diagItems val)])
              | otherwise ->
                invalidParamsReply mid "Invalid params: invalid URI"
    didOpenReply mid val =
      case didOpenDocument val of
        Just (uri, text)
          | isValidLspUri uri ->
            (LspService initialized shutdown (upsertDoc docs uri text) facts, [])
        Just _ ->
          invalidParamsReply mid "Invalid params: invalid URI"
        Nothing ->
          case mid of
            Nothing -> (svc, [])
            Just _ ->
              invalidParamsReply mid
                "Invalid params: malformed textDocument/didOpen"
    didChangeReply mid val =
      case didChangeDocument val of
        Just (uri, text)
          | isValidLspUri uri ->
            ( LspService initialized shutdown (upsertDoc docs uri text) facts
            , [renderPublishDiagnostics uri (diagnosticsFor uri text)]
            )
        Just _ ->
          invalidParamsReply mid "Invalid params: invalid URI"
        Nothing ->
          case mid of
            Nothing -> (svc, [])
            Just _ ->
              ( svc
              , [ rpcError
                    mid
                    (-32602)
                    "Invalid params: malformed textDocument/didChange"
                ]
              )
    hoverResult val =
      case
        ( jPath ["params", "textDocument", "uri"] val
        , jPath ["params", "position", "line"] val
        , jPath ["params", "position", "character"] val
        )
      of
        (Just (JStr uri), Just (JNum lineRaw), Just (JNum charRaw)) ->
          case (parseDecimal lineRaw, parseDecimal charRaw) of
            (Just line, Just char) ->
              case assocLookup uri docs of
                Just text -> hoverAt facts text line char
                Nothing -> Nothing
            _ -> Nothing
        _ -> Nothing
    diagItems val =
      case jPath ["params", "textDocument", "uri"] val of
        Just (JStr uri) ->
          case assocLookup uri docs of
            Just text -> diagnosticsFor uri text
            Nothing -> []
        Just _ -> []
        Nothing -> []

-- | Whether a body is the @exit@ notification (drives session end).
isExitRequest :: String -> Bool
isExitRequest body =
  case parseJson body of
    Right val -> jMethod val == Just "exit"
    Left _ -> False

-- | Drive a framed session to completion: the final state, the process
-- exit code, all framed stdout bytes, and any stderr diagnostic. A
-- malformed frame ends the session nonzero with zero further stdout
-- bytes; @exit@ ends it 0 after @shutdown@ and 1 before.
-- See Note [Unified LSP framing].
runLspSession :: LspService -> String -> (LspService, Int, String, String)
runLspSession svc input = go svc input []
  where
    go st rest out =
      if null rest
        then (st, 0, concat (reverse out), "")
        else
          case parseLspFrame rest of
            Left err ->
              ( st
              , 1
              , concat (reverse out)
              , "unified-ghc --lsp: malformed frame: "
                  ++ renderLspFrameError err ++ "\n"
              )
            Right (body, remaining) ->
              let (stNext, replies) = handleLspBody st body
                  outNext = reverse (map frameLspBody replies) ++ out
              in if isExitRequest body
                then
                  if svcShutdown stNext
                    then (stNext, 0, concat (reverse outNext), "")
                    else
                      ( stNext
                      , 1
                      , concat (reverse outNext)
                      , "unified-ghc --lsp: exit before shutdown\n"
                      )
                else go stNext remaining outNext

-- | The bound daemon epoch: a name plus the canonical lowercase
-- SHA-256 hex of the active compiler\/RTS\/codegen material.
-- See Note [Daemon epoch binding].
data DaemonEpoch = DaemonEpoch
  { epochName :: String
  , epochFingerprint :: String
  } deriving (Eq, Show)

-- | How epoch validation can fail; every case fails closed.
-- See Note [Daemon epoch binding].
data EpochError
  = EpochEmptyExpected
  | EpochEmptyActual
  | EpochBadHex String
  | EpochMismatch String String
  deriving (Eq, Show)

-- | Human-readable epoch refusal for stderr.
-- See Note [Daemon epoch binding].
renderEpochError :: EpochError -> String
renderEpochError EpochEmptyExpected = "empty bound epoch fingerprint"
renderEpochError EpochEmptyActual = "empty presenting fingerprint"
renderEpochError (EpochBadHex raw) = "malformed presenting fingerprint: " ++ raw
renderEpochError (EpochMismatch expected actual) =
  "stale epoch: bound " ++ expected ++ " but presented " ++ actual

-- | Canonical fingerprint shape: exactly 64 lowercase hex digits.
-- See Note [Daemon epoch binding].
isHexFingerprint :: String -> Bool
isHexFingerprint fp = length fp == 64 && all isLowerHex fp
  where
    isLowerHex c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Bind an epoch name to the fingerprint of its material.
-- See Note [Daemon epoch binding].
bindDaemonEpoch :: String -> String -> DaemonEpoch
bindDaemonEpoch name material = DaemonEpoch name (sha256Hex material)

-- | Validate a presenting fingerprint against the bound epoch.
-- Fails closed: empty bindings, empty presenters, malformed
-- presenters, and any mismatch all refuse. A malformed binding can
-- never validate, because a presenter must be canonical hex first.
-- See Note [Daemon epoch binding].
validateDaemonEpoch :: DaemonEpoch -> String -> Either EpochError ()
validateDaemonEpoch expected actual
  | null (epochFingerprint expected) = Left EpochEmptyExpected
  | null actual = Left EpochEmptyActual
  | not (isHexFingerprint actual) = Left (EpochBadHex actual)
  | actual /= epochFingerprint expected =
    Left (EpochMismatch (epochFingerprint expected) actual)
  | otherwise = Right ()

-- | Serve one session in-process: validate the epoch first, then run
-- the framed loop. A stale epoch exits nonzero with zero stdout bytes
-- and the refusal on stderr; no frame is ever read first.
-- See Note [Daemon epoch binding].
serveLspInProcess
  :: DaemonEpoch -> String -> LspService -> String -> (Int, String, String)
serveLspInProcess epoch actualFp svc input =
  case validateDaemonEpoch epoch actualFp of
    Left err ->
      ( 1
      , ""
      , "unified-ghc: stale daemon epoch '"
          ++ epochName epoch ++ "': " ++ renderEpochError err ++ "\n"
      )
    Right () ->
      let (_, code, out, err) = runLspSession svc input
      in (code, out, err)
