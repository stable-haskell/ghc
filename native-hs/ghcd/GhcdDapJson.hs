{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Minimal deterministic JSON value, renderer, and parser for the
-- @ghcd --dap@ protocol engine (Slice 5-6).
--
-- Dependency-closed on @base@, @bytestring@, and @containers@-free helpers
-- only (INV-COMP-006: zero Python, no JSON sidecar): objects render keys in
-- the given order so DAP transcripts are byte-stable for golden tests.
--
-- See Note [DAP JSON codec] for the totality contract, and See Note [DAP
-- framing] (in GhcdDapEngine) for how values meet the wire.
module GhcdDapJson
  ( Json (..)
  , maxJsonBytes
  , maxJsonDepth
  , renderJson
  , renderJsonChecked
  , validateJson
  , parseJson
  ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, ord)
import Data.List (intersperse)

import Data.Word (Word8)

-- Note [DAP JSON codec]
-- ~~~~~~~~~~~~~~~~~~~~~
-- The DAP wire speaks UTF-8 JSON. This codec is total: every entry point
-- terminates with a finite result on every input. There are no partial
-- list indexers, no 'read', and no 'error' anywhere in this module.
--
-- Numbers follow the JSON grammar (int, frac, exp). A bare integer becomes
-- 'JNum'; anything with a fraction or exponent becomes 'JDouble'
-- (integer mantissa scaled by a decimal exponent, so @1e3@, @2.5E-2@,
-- and @-0.25@ all parse). A leading-zero integer (@01@)
-- is rejected per the grammar; machine-generated DAP never emits one.
--
-- Strings accept the full escape set ('\"', '\\', '\/', '\b', '\f',
-- '\n', '\r', '\t', '\uXXXX' with surrogate-pair combining) plus raw
-- UTF-8 multibyte runs decoded strictly (overlongs, surrogates, and
-- out-of-range code points are rejected, matching the strict bounds in
-- UnifiedGhcdDaemon). Lone surrogates and unescaped controls are
-- rejected. Rendering goes through Builder (linear, no O(N^2) '(++)'
-- spine), escapes '\"', '\\', and the short forms, and renders residual
-- controls as \u00XX via a total 16-way nibble map. Non-finite doubles
-- (only reachable via exponent overflow such as @1e999@) render as null,
-- since JSON has no Infinity/NaN literal.
--
-- Parsing is fail-closed on hostile input before any work is done:
-- documents larger than 'maxJsonBytes' refuse as @document too large@
-- and bracket nesting deeper than 'maxJsonDepth' refuses as
-- @exceeded max depth@, so a hostile @[[[...]]]@ payload can neither
-- exhaust the host nor overflow the parser's (bounded) recursion.
-- The depth pre-check ('jsonTooDeep') counts only brackets outside
-- string literals, so wide-but-shallow documents are never
-- misflagged. See Note [DAP wire limits] (in GhcdDapEngine) for the
-- matching frame cap.
--
-- See Note [DAP framing] for header/body splitting, and Note [DAP variable
-- references] for how parsed values surface in DAP responses.
--
-- Note [Unified strict JSON wire schema]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GhcdDapJson', 'GhcdMcpJson' and 'GhcDiagnosticsJson' share one
-- strict wire contract (Goal 0037 w288): the same acceptance grammar
-- for strings, numbers and literals, the same refusal bounds
-- ('maxJsonBytes'/'maxJsonDepth' here, their 'GhcdMcpJson' mirrors
-- on the 'String' surface), duplicate object keys refused on parse
-- (a strict schema payload never repeats a field; previously the
-- later value silently shadowed through 'lookup'), and checked
-- encoders ('renderJsonChecked') beside the legacy unchecked
-- 'renderJson'. 'validateJson' refuses constructed values that
-- cannot appear in strict wire JSON: nesting over 'maxJsonDepth',
-- duplicate keys at any level, lone-surrogate characters in strings
-- or keys, and non-finite doubles (which the unchecked renderer
-- degrades to @null@ for legacy compatibility). See Note [Unified
-- strict JSON wire schema] in 'GhcdMcpJson' and 'GhcDiagnosticsJson'.

-- | Largest accepted JSON document in bytes (1 MiB). Larger inputs
-- refuse fail-closed before parsing. See Note [DAP JSON codec].
maxJsonBytes :: Int
maxJsonBytes = 1048576

-- | Deepest accepted JSON bracket nesting (64 levels). Deeper inputs
-- refuse fail-closed before parsing, bounding parser recursion.
-- See Note [DAP JSON codec].
maxJsonDepth :: Int
maxJsonDepth = 64

data Json
  = JNull
  | JBool Bool
  | JNum Integer
  | JDouble Double
  | JStr String
  | JArr [Json]
  | JObj [(String, Json)]
  deriving (Eq, Show)

-- | Render a value to strict UTF-8 bytes (linear via Builder).
renderJson :: Json -> B.ByteString
renderJson = BL.toStrict . BB.toLazyByteString . buildJson

-- | Fail-closed schema validation of a constructed 'Json' before it
-- is rendered as wire JSON: nesting within 'maxJsonDepth', no
-- duplicate object keys at any level, no lone-surrogate characters
-- in strings or keys, and no non-finite doubles.
-- See Note [Unified strict JSON wire schema].
validateJson :: Json -> Either String ()
validateJson = go 0
  where
    go :: Int -> Json -> Either String ()
    go depth v = case v of
      JObj kvs
        | depth >= maxJsonDepth -> Left "GhcdDapJson: exceeded max depth"
        | otherwise -> do
            checkKeys (map fst kvs)
            mapM_ checkString (map fst kvs)
            mapM_ (go (depth + 1) . snd) kvs
      JArr xs
        | depth >= maxJsonDepth -> Left "GhcdDapJson: exceeded max depth"
        | otherwise -> mapM_ (go (depth + 1)) xs
      JStr s -> checkString s
      JDouble x
        | isInfinite x || isNaN x -> Left "GhcdDapJson: non-finite number"
        | otherwise -> Right ()
      JNum _n -> Right ()
      JBool _b -> Right ()
      JNull -> Right ()
    checkKeys [] = Right ()
    checkKeys (k : ks)
      | k `elem` ks = Left ("GhcdDapJson: duplicate object key " ++ show k)
      | otherwise = checkKeys ks
    checkString s
      | any isSurrogate (map ord s) = Left "GhcdDapJson: lone surrogate in string"
      | otherwise = Right ()
    isSurrogate n = n >= 0xD800 && n <= 0xDFFF

-- | 'renderJson' gated on 'validateJson': a malformed constructed
-- value refuses instead of reaching the wire.
-- See Note [Unified strict JSON wire schema].
renderJsonChecked :: Json -> Either String B.ByteString
renderJsonChecked v = case validateJson v of
  Left err -> Left err
  Right () -> Right (renderJson v)

buildJson :: Json -> BB.Builder
buildJson JNull = BB.stringUtf8 "null"
buildJson (JBool True) = BB.stringUtf8 "true"
buildJson (JBool False) = BB.stringUtf8 "false"
buildJson (JNum n) = BB.integerDec n
buildJson (JDouble x)
  | isInfinite x || isNaN x = BB.stringUtf8 "null"
  | otherwise = BB.doubleDec x
buildJson (JStr s) =
  BB.char8 '"' <> buildEscaped s <> BB.char8 '"'
buildJson (JArr xs) =
  BB.char8 '['
    <> mconcat (intersperse (BB.char8 ',') (map buildJson xs))
    <> BB.char8 ']'
buildJson (JObj kvs) =
  BB.char8 '{'
    <> mconcat (intersperse (BB.char8 ',') (map buildKV kvs))
    <> BB.char8 '}'
  where
    buildKV (k, v) = buildJson (JStr k) <> BB.char8 ':' <> buildJson v

buildEscaped :: String -> BB.Builder
buildEscaped s = case s of
  [] -> mempty
  (c : cs) -> buildChar c <> buildEscaped cs
  where
    buildChar c = case c of
      '"' -> BB.stringUtf8 "\\\""
      '\\' -> BB.stringUtf8 "\\\\"
      '\b' -> BB.stringUtf8 "\\b"
      '\f' -> BB.stringUtf8 "\\f"
      '\n' -> BB.stringUtf8 "\\n"
      '\r' -> BB.stringUtf8 "\\r"
      '\t' -> BB.stringUtf8 "\\t"
      _
        | ord c < 0x20 ->
            BB.stringUtf8 "\\u00"
              <> BB.word8 (hexNibble (fromIntegral (ord c `shiftR` 4)))
              <> BB.word8 (hexNibble (fromIntegral (ord c .&. 0xF)))
        | otherwise -> BB.charUtf8 c

-- | Total 4-bit to lowercase-hex map (no partial indexing).
hexNibble :: Word8 -> Word8
hexNibble w = case w .&. 0xF of
  0 -> 0x30
  1 -> 0x31
  2 -> 0x32
  3 -> 0x33
  4 -> 0x34
  5 -> 0x35
  6 -> 0x36
  7 -> 0x37
  8 -> 0x38
  9 -> 0x39
  10 -> 0x61
  11 -> 0x62
  12 -> 0x63
  13 -> 0x64
  14 -> 0x65
  _ -> 0x66

-- | Total parse: 'Left' names the failure; never throws. Oversize
-- and over-nested inputs refuse before any parsing work.
-- See Note [DAP JSON codec].
parseJson :: B.ByteString -> Either String Json
parseJson bs
  | B.length bs > maxJsonBytes =
      Left "GhcdDapJson.parseJson: document too large"
  | jsonTooDeep bs =
      Left "GhcdDapJson.parseJson: exceeded max depth"
  | otherwise = case parseValue bs (skipSpaces bs 0) of
      Nothing -> Left "GhcdDapJson.parseJson: no value at offset 0"
      Just (v, o) ->
        let o' = skipSpaces bs o
        in if o' == B.length bs
           then Right v
           else Left ("GhcdDapJson.parseJson: trailing input at offset " ++ show o')

-- | Fail-closed nesting pre-check: 'True' when bracket nesting exceeds
-- 'maxJsonDepth', counting only brackets outside string literals
-- (brackets inside strings never nest, and escapes are honored, so
-- wide-but-shallow documents with bracket-heavy strings are never
-- misflagged). The real parser still reports every syntax error;
-- this scan only selects the depth refusal, so under-counting is
-- impossible by construction: every container the parser would open
-- is counted here. See Note [DAP JSON codec].
jsonTooDeep :: B.ByteString -> Bool
jsonTooDeep bs = go 0 0
  where
    go :: Int -> Int -> Bool
    go o depth
      | depth > maxJsonDepth = True
      | otherwise = case at bs o of
          Nothing -> False
          Just 0x22 -> case skipJsonString (o + 1) of
            Nothing -> False
            Just o' -> go o' depth
          Just w
            | w == 0x5B || w == 0x7B -> go (o + 1) (depth + 1)
            | w == 0x5D || w == 0x7D -> go (o + 1) (depth - 1)
            | otherwise -> go (o + 1) depth
    -- | Offset past the closing quote of the string opened before @o@,
    -- or 'Nothing' when the string never terminates (the real parser
    -- then reports the syntax error). Total: every byte either
    -- advances or ends the scan.
    skipJsonString :: Int -> Maybe Int
    skipJsonString o = case at bs o of
      Nothing -> Nothing
      Just 0x22 -> Just (o + 1)
      Just 0x5C -> skipJsonString (o + 2)
      Just _w -> skipJsonString (o + 1)

-- | Total byte read: bounds-checked ('B.index' alone is partial).
at :: B.ByteString -> Int -> Maybe Word8
at bs i
  | i >= 0 && i < B.length bs = Just (B.index bs i)
  | otherwise = Nothing

isSpaceW :: Word8 -> Bool
isSpaceW w = w == 0x20 || w == 0x09 || w == 0x0A || w == 0x0D

isDigitW :: Word8 -> Bool
isDigitW w = w >= 0x30 && w <= 0x39

skipSpaces :: B.ByteString -> Int -> Int
skipSpaces bs o = case at bs o of
  Just w | isSpaceW w -> skipSpaces bs (o + 1)
  _ -> o

parseValue :: B.ByteString -> Int -> Maybe (Json, Int)
parseValue bs o = case at bs o of
  Just 0x7B -> parseObj bs (o + 1)
  Just 0x5B -> parseArr bs (o + 1)
  Just 0x22 -> case parseString bs o of
    Just (s, o') -> Just (JStr s, o')
    Nothing -> Nothing
  Just 0x74 -> matchLit bs o "true" (JBool True)
  Just 0x66 -> matchLit bs o "false" (JBool False)
  Just 0x6E -> matchLit bs o "null" JNull
  Just w | w == 0x2D || isDigitW w -> parseNum bs o
  _ -> Nothing

matchLit :: B.ByteString -> Int -> B.ByteString -> Json -> Maybe (Json, Int)
matchLit bs o lit v
  | B.isPrefixOf lit (B.drop o bs) = Just (v, o + B.length lit)
  | otherwise = Nothing

-- | One digit run: value, count, and offset past the run (strict
-- accumulation over the taken digit prefix; total).
spanDigits :: B.ByteString -> Int -> (Integer, Int, Int)
spanDigits bs o =
  let digs = B.unpack (B.takeWhile isDigitW (B.drop o bs))
      val = goDigits 0 digs
  in (val, length digs, o + length digs)
  where
    goDigits :: Integer -> [Word8] -> Integer
    goDigits acc [] = acc
    goDigits acc (w : ws) =
      let acc' = acc * 10 + fromIntegral (w - 0x30)
      in acc' `seq` goDigits acc' ws

parseNum :: B.ByteString -> Int -> Maybe (Json, Int)
parseNum bs o =
  let (neg, o1) = case at bs o of
        Just 0x2D -> (True, o + 1)
        _ -> (False, o)
      (intVal, intCount, o2) = spanDigits bs o1
  in if intCount == 0
     then Nothing
     else if intCount > 1 && at bs o1 == Just 0x30
          then Nothing
          else parseFracExp bs o2 neg intVal

parseFracExp :: B.ByteString -> Int -> Bool -> Integer -> Maybe (Json, Int)
parseFracExp bs o neg intVal = case at bs o of
  Just 0x2E -> case spanDigits bs (o + 1) of
    (_, 0, _) -> Nothing
    (fracVal, fracCount, o3) ->
      let mant = intVal * (10 ^ fracCount) + fracVal
      in parseExp bs o3 neg mant fracCount True
  _ -> parseExp bs o neg intVal 0 False

parseExp :: B.ByteString -> Int -> Bool -> Integer -> Int -> Bool
         -> Maybe (Json, Int)
parseExp bs o neg mant fracCount hasFrac = case at bs o of
  Just w | w == 0x65 || w == 0x45 ->
    let (eNeg, o1) = case at bs (o + 1) of
          Just 0x2B -> (False, o + 2)
          Just 0x2D -> (True, o + 2)
          _ -> (False, o + 1)
        (eVal, eCount, o2) = spanDigits bs o1
    in if eCount == 0
       then Nothing
       else Just (toDouble neg mant fracCount (if eNeg then negate eVal else eVal), o2)
  _ ->
    if hasFrac
    then Just (toDouble neg mant fracCount 0, o)
    else Just (JNum (if neg then negate intPart else intPart), o)
    where
      intPart = mant

toDouble :: Bool -> Integer -> Int -> Integer -> Json
toDouble neg mant fracCount expVal =
  let x = fromIntegral mant * (10 ^^ (fromIntegral expVal - fracCount))
  in JDouble (if neg then negate x else x)

parseString :: B.ByteString -> Int -> Maybe (String, Int)
parseString bs o = case at bs o of
  Just 0x22 -> goFromStr bs (o + 1) []
  _ -> Nothing

goEscape :: B.ByteString -> Int -> [Char] -> Maybe (String, Int)
goEscape bs j acc = case at bs j of
  Just 0x22 -> goFromStr bs (j + 1) ('"' : acc)
  Just 0x5C -> goFromStr bs (j + 1) ('\\' : acc)
  Just 0x2F -> goFromStr bs (j + 1) ('/' : acc)
  Just 0x62 -> goFromStr bs (j + 1) ('\b' : acc)
  Just 0x66 -> goFromStr bs (j + 1) ('\f' : acc)
  Just 0x6E -> goFromStr bs (j + 1) ('\n' : acc)
  Just 0x72 -> goFromStr bs (j + 1) ('\r' : acc)
  Just 0x74 -> goFromStr bs (j + 1) ('\t' : acc)
  Just 0x75 -> goUnicode bs (j + 1) acc
  _ -> Nothing

-- | '\uXXXX' with surrogate-pair combining; See Note [DAP JSON codec].
goUnicode :: B.ByteString -> Int -> [Char] -> Maybe (String, Int)
goUnicode bs j acc = case parseHex4 bs j of
  Nothing -> Nothing
  Just (u, j') ->
    if u >= 0xD800 && u <= 0xDBFF
    then case at bs j' of
      Just 0x5C -> case at bs (j' + 1) of
        Just 0x75 -> case parseHex4 bs (j' + 2) of
          Just (lo, j'')
            | lo >= 0xDC00 && lo <= 0xDFFF ->
                let cp = 0x10000 + ((u - 0xD800) `shiftL` 10) + (lo - 0xDC00)
                in goFromStr bs j'' (chr cp : acc)
          _ -> Nothing
        _ -> Nothing
      _ -> Nothing
    else if u >= 0xDC00 && u <= 0xDFFF
         then Nothing
         else goFromStr bs j' (chr u : acc)

-- | String-body loop shared by the post-escape continuation. Total: every
-- byte class either advances, ends, or rejects.
goFromStr :: B.ByteString -> Int -> [Char] -> Maybe (String, Int)
goFromStr bs i acc = case at bs i of
  Nothing -> Nothing
  Just 0x22 -> Just (reverse acc, i + 1)
  Just 0x5C -> goEscape bs (i + 1) acc
  Just w
    | w < 0x20 -> Nothing
    | w < 0x80 -> goFromStr bs (i + 1) (chr (fromIntegral w) : acc)
    | otherwise -> case decodeUtf8 bs i of
        Nothing -> Nothing
        Just (c, i') -> goFromStr bs i' (c : acc)

parseHex4 :: B.ByteString -> Int -> Maybe (Int, Int)
parseHex4 bs o =
  let d i = case at bs (o + i) of
        Just w
          | w >= 0x30 && w <= 0x39 -> Just (fromIntegral (w - 0x30))
          | w >= 0x61 && w <= 0x66 -> Just (fromIntegral (w - 0x61) + 10)
          | w >= 0x41 && w <= 0x46 -> Just (fromIntegral (w - 0x41) + 10)
          | otherwise -> Nothing
        Nothing -> Nothing
  in case (d 0, d 1, d 2, d 3) of
    (Just a, Just b, Just c, Just e) ->
      Just (a `shiftL` 12 .|. b `shiftL` 8 .|. c `shiftL` 4 .|. e, o + 4)
    _ -> Nothing

-- | Strict UTF-8 decode of one scalar value: rejects overlongs (C0/C1 and
-- short E0/F0 heads), surrogates (ED A0..BF heads), and out-of-range
-- (F5..FF, F4 90..BF tails). Mirrors the strict bounds in
-- UnifiedGhcdDaemon; See Note [DAP JSON codec].
decodeUtf8 :: B.ByteString -> Int -> Maybe (Char, Int)
decodeUtf8 bs i = case at bs i of
  Just b0
    | b0 >= 0xC2 && b0 <= 0xDF -> case cont (i + 1) of
        Just c1 ->
          Just (chr (fromIntegral (b0 .&. 0x1F) `shiftL` 6 .|. c1), i + 2)
        Nothing -> Nothing
    | b0 >= 0xE0 && b0 <= 0xEF -> case (cont (i + 1), cont (i + 2)) of
        (Just c1, Just c2) ->
          let ok = (b0 /= 0xE0 || c1 >= 0x20)
                && (b0 /= 0xED || c1 <= 0x1F)
          in if ok
             then Just (chr (fromIntegral (b0 .&. 0x0F) `shiftL` 12 .|. c1 `shiftL` 6 .|. c2), i + 3)
             else Nothing
        _ -> Nothing
    | b0 >= 0xF0 && b0 <= 0xF4 -> case (cont (i + 1), cont (i + 2), cont (i + 3)) of
        (Just c1, Just c2, Just c3) ->
          let ok = (b0 /= 0xF0 || c1 >= 0x10)
                && (b0 /= 0xF4 || c1 <= 0x0F)
          in if ok
             then Just (chr (fromIntegral (b0 .&. 0x07) `shiftL` 18 .|. c1 `shiftL` 12 .|. c2 `shiftL` 6 .|. c3), i + 4)
             else Nothing
        _ -> Nothing
    | otherwise -> Nothing
  Nothing -> Nothing
  where
    cont j = case at bs j of
      Just w | w >= 0x80 && w <= 0xBF -> Just (fromIntegral (w .&. 0x3F))
      _ -> Nothing

parseObj :: B.ByteString -> Int -> Maybe (Json, Int)
parseObj bs o =
  let o1 = skipSpaces bs o
  in case at bs o1 of
    Just 0x7D -> Just (JObj [], o1 + 1)
    Just 0x22 -> case parseString bs o1 of
      Nothing -> Nothing
      Just (k, o2) ->
        let o3 = skipSpaces bs o2
        in case at bs o3 of
          Just 0x3A -> case parseValue bs (skipSpaces bs (o3 + 1)) of
            Nothing -> Nothing
            Just (v, o4) -> case parseObjRest bs (skipSpaces bs o4) of
              Nothing -> Nothing
              Just (kvs, o5)
                | any ((== k) . fst) kvs -> Nothing
                | otherwise -> Just (JObj ((k, v) : kvs), o5)
          _ -> Nothing
    _ -> Nothing

parseObjRest :: B.ByteString -> Int -> Maybe ([(String, Json)], Int)
parseObjRest bs o = case at bs o of
  Just 0x7D -> Just ([], o + 1)
  Just 0x2C ->
    let o1 = skipSpaces bs (o + 1)
    in case parseString bs o1 of
      Nothing -> Nothing
      Just (k, o2) ->
        let o3 = skipSpaces bs o2
        in case at bs o3 of
          Just 0x3A -> case parseValue bs (skipSpaces bs (o3 + 1)) of
            Nothing -> Nothing
            Just (v, o4) -> case parseObjRest bs (skipSpaces bs o4) of
              Nothing -> Nothing
              Just (kvs, o5)
                | any ((== k) . fst) kvs -> Nothing
                | otherwise -> Just ((k, v) : kvs, o5)
          _ -> Nothing
  _ -> Nothing

parseArr :: B.ByteString -> Int -> Maybe (Json, Int)
parseArr bs o =
  let o1 = skipSpaces bs o
  in case at bs o1 of
    Just 0x5D -> Just (JArr [], o1 + 1)
    _ -> case parseValue bs o1 of
      Nothing -> Nothing
      Just (v, o2) -> case parseArrRest bs (skipSpaces bs o2) of
        Nothing -> Nothing
        Just (vs, o3) -> Just (JArr (v : vs), o3)

parseArrRest :: B.ByteString -> Int -> Maybe ([Json], Int)
parseArrRest bs o = case at bs o of
  Just 0x5D -> Just ([], o + 1)
  Just 0x2C -> case parseValue bs (skipSpaces bs (o + 1)) of
    Nothing -> Nothing
    Just (v, o1) -> case parseArrRest bs (skipSpaces bs o1) of
      Nothing -> Nothing
      Just (vs, o2) -> Just (v : vs, o2)
  _ -> Nothing
