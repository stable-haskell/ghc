-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Lossless dual wire projections for every resumable IR.
--
-- One canonical AST ('PhaseIrs') with two encodings of the exact same
-- schema: a compact binary framing (@.bcore@/@.bstg@/@.bustg@/@.bcmm@,
-- magic header + version + bounds-checked reader) for sub-millisecond
-- @stdin | stdout@ piping, and a deterministic canonical S-expression
-- text projection (@.core@/@.stg@/@.ustg@/@.cmm-ir@) for golden tests,
-- @git diff@, and syntax-aware delta-debugging (@creduce@).
--
-- Both encodings funnel through 'STree', so round-trip identity only
-- has one place to be right: @fromTree . toTree == Right@ plus
-- byte-level @decode . encode@ inverses.
module DualWireCodec
  ( STree (..)
  , IsResumableIr (..)
  , freezeBin, thawBin, freezeTxt, thawTxt
  , renderSTree, parseSTree
  , encodeBinary, decodeBinary
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Char (chr, ord)
import Data.List (intercalate)
import Data.Word (Word8, Word32)
import PhaseIrs

-- ------------------------------------------------------------ STree

-- | The single structural tree every IR maps to. Atoms are raw
-- strings; the text renderer quotes atoms that need it.
data STree = SAtom String | SList [STree]
  deriving (Eq, Show)

s :: String -> STree
s = SAtom

-- ------------------------------------------------------------ binary

-- Note [Builder-only binary emission]
-- The binary emitter used to thread @[Word8]@ lists with @(++)@ at
-- every node (@putU32 ... ++ bs@, @... ++ concatMap putTree xs@,
-- @... ++ putU32 1 ++ putTree t@): each node re-copied its prefix,
-- and the whole tree was materialized as cons cells before a single
-- 'BS.pack'. Every emitter below is now a 'BB.Builder' (@O(1)@
-- '(<>)', chunked output); 'encodeBinary' runs one builder pass with
-- byte-identical output.
putU32 :: Word32 -> BB.Builder
putU32 w =
  BB.word8 (fromIntegral ((w `shiftR` 24) .&. 0xFF))
  <> BB.word8 (fromIntegral ((w `shiftR` 16) .&. 0xFF))
  <> BB.word8 (fromIntegral ((w `shiftR` 8) .&. 0xFF))
  <> BB.word8 (fromIntegral (w .&. 0xFF))

putAtom :: String -> BB.Builder
putAtom str =
  putU32 (fromIntegral (utf8Length str)) <> utf8Bytes str

-- | UTF-8 byte length of a 'String' in one strict pass (no
-- intermediate byte list).
utf8Length :: String -> Int
utf8Length = go 0
  where
    -- Total: explicit strict recursion replacing the former
    -- 'Data.List.foldl'' site (identical length).
    go :: Int -> String -> Int
    go n [] = n
    go n (c : cs) = let n' = n + utf8Width c in n' `seq` go n' cs
    utf8Width c
      | o < 0x80 = 1
      | o < 0x800 = 2
      | o < 0x10000 = 3
      | otherwise = 4
      where o = ord c

utf8Bytes :: String -> BB.Builder
utf8Bytes = foldMap utf8Encode
  where
    utf8Encode c
      | o < 0x80 = BB.word8 (fromIntegral o)
      | o < 0x800 =
          BB.word8 (fromIntegral (0xC0 .|. (o `shiftR` 6)))
          <> BB.word8 (fromIntegral (0x80 .|. (o .&. 0x3F)))
      | o < 0x10000 =
          BB.word8 (fromIntegral (0xE0 .|. (o `shiftR` 12)))
          <> BB.word8 (fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)))
          <> BB.word8 (fromIntegral (0x80 .|. (o .&. 0x3F)))
      | otherwise =
          BB.word8 (fromIntegral (0xF0 .|. (o `shiftR` 18)))
          <> BB.word8 (fromIntegral (0x80 .|. ((o `shiftR` 12) .&. 0x3F)))
          <> BB.word8 (fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)))
          <> BB.word8 (fromIntegral (0x80 .|. (o .&. 0x3F)))
      where o = ord c

putTree :: STree -> BB.Builder
putTree (SAtom a) = BB.word8 0x41 <> putAtom a
putTree (SList xs) =
  BB.word8 0x4C <> putU32 (fromIntegral (length xs)) <> foldMap putTree xs

newtype Get a = Get { runGet :: BS.ByteString -> Either String (a, BS.ByteString) }

instance Functor Get where
  fmap f (Get g) = Get $ \bs -> case g bs of
    Left e -> Left e
    Right (a, rest) -> Right (f a, rest)

instance Applicative Get where
  pure a = Get $ \bs -> Right (a, bs)
  (Get gf) <*> (Get ga) = Get $ \bs -> case gf bs of
    Left e -> Left e
    Right (f, rest) -> case ga rest of
      Left e -> Left e
      Right (a, rest2) -> Right (f a, rest2)

instance Monad Get where
  (Get ga) >>= f = Get $ \bs -> case ga bs of
    Left e -> Left e
    Right (a, rest) -> runGet (f a) rest

getByte :: Get Word8
getByte = Get $ \bs -> case BS.uncons bs of
  Nothing -> Left "decodeBinary: unexpected end of input"
  Just (b, rest) -> Right (b, rest)

getU32 :: Get Word32
getU32 = do
  b0 <- getByte
  b1 <- getByte
  b2 <- getByte
  b3 <- getByte
  return (shiftL (fromIntegral b0) 24 .|. shiftL (fromIntegral b1) 16
    .|. shiftL (fromIntegral b2) 8 .|. fromIntegral b3)

getBytes :: Int -> Get BS.ByteString
getBytes n
  | n < 0 = Get $ \_ -> Left "decodeBinary: negative length"
  | otherwise = Get $ \bs ->
      if BS.length bs < n
        then Left "decodeBinary: bounds exceeded"
        else Right (BS.take n bs, BS.drop n bs)

getUtf8 :: Int -> Get String
getUtf8 n = do
  raw <- getBytes n
  case utf8Decode (BS.unpack raw) of
    Nothing -> Get $ \_ -> Left "decodeBinary: invalid UTF-8"
    Just str -> return str

-- | Strict UTF-8 decoding: the code point is range-checked before
-- 'chr' ever sees it, so overlong spellings, UTF-16 surrogates, and
-- values past U+10FFFF refuse as 'Nothing' instead of decoding
-- silently or crashing through 'chr' (see Note [W292 Fail-Closed
-- DualWire Reader]).
utf8Decode :: [Word8] -> Maybe String
utf8Decode input = fmap reverse (go input [])
  where
    -- Tail-recursive accumulator walk (constant stack), mirroring
    -- 'MstgCodec.utf8Decode': a hostile multi-megabyte atom must not
    -- grow one reader frame per character (w309). Verdicts unchanged.
    go :: [Word8] -> [Char] -> Maybe [Char]
    go [] acc = Just acc
    go (b : rest) acc
      | b < 0x80 = go rest (chr (fromIntegral b) : acc)
      | b .&. 0xE0 == 0xC0 = case rest of
          (b2 : r2) | b2 .&. 0xC0 == 0x80 ->
            let cp = ((fromIntegral b .&. 0x1F) `shiftL` 6)
                  .|. (fromIntegral b2 .&. 0x3F)
            in if cp >= 0x80 then go r2 (chr cp : acc) else Nothing
          _ -> Nothing
      | b .&. 0xF0 == 0xE0 = case rest of
          (b2 : b3 : r3) | b2 .&. 0xC0 == 0x80 && b3 .&. 0xC0 == 0x80 ->
            let cp = ((fromIntegral b .&. 0x0F) `shiftL` 12)
                  .|. ((fromIntegral b2 .&. 0x3F) `shiftL` 6)
                  .|. (fromIntegral b3 .&. 0x3F)
            in if cp >= 0x800 && not (cp >= 0xD800 && cp <= 0xDFFF)
                 then go r3 (chr cp : acc)
                 else Nothing
          _ -> Nothing
      | b .&. 0xF8 == 0xF0 = case rest of
          (b2 : b3 : b4 : r4)
            | b2 .&. 0xC0 == 0x80 && b3 .&. 0xC0 == 0x80 && b4 .&. 0xC0 == 0x80 ->
              let cp = ((fromIntegral b .&. 0x07) `shiftL` 18)
                    .|. ((fromIntegral b2 .&. 0x3F) `shiftL` 12)
                    .|. ((fromIntegral b3 .&. 0x3F) `shiftL` 6)
                    .|. (fromIntegral b4 .&. 0x3F)
              in if cp >= 0x10000 && cp <= 0x10FFFF
                   then go r4 (chr cp : acc)
                   else Nothing
          _ -> Nothing
      | otherwise = Nothing

-- | Maximum accepted 'STree' nesting depth in both readers. Real
-- resumable IRs nest a few hundred levels at most; the bound turns
-- adversarial deep-nesting payloads into a clean refusal instead of
-- unbounded reader recursion (see Note [W292 Fail-Closed DualWire
-- Reader]). Flat sibling lists are not depth and stay unbounded
-- (bounded only by the input length itself).
maxTreeDepth :: Int
maxTreeDepth = 1024

getTree :: Get STree
getTree = getTreeAt 0

getTreeAt :: Int -> Get STree
getTreeAt depth
  | depth > maxTreeDepth = Get $ \_ -> Left "decodeBinary: nesting too deep"
  | otherwise = do
      tg <- getByte
      case tg of
        0x41 -> do
          n <- getU32
          a <- getUtf8 (fromIntegral n)
          return (SAtom a)
        0x4C -> do
          n <- getU32
          xs <- getN (fromIntegral n) (getTreeAt (depth + 1))
          return (SList xs)
        _ -> Get $ \_ -> Left "decodeBinary: bad node tag"

-- | Read exactly @count@ items with a strict tail accumulator over
-- the raw 'runGet' loop (no nested binds), so a wide flat list costs
-- constant stack regardless of its length.
getN :: Int -> Get a -> Get [a]
getN count g = Get $ \bs -> go count [] bs
  where
    go 0 acc rest = Right (reverse acc, rest)
    go k acc bs
      | k < 0 = Left "decodeBinary: negative list length"
      | otherwise = case runGet g bs of
          Left e -> Left e
          Right (x, rest) ->
            let acc' = x : acc in acc' `seq` go (k - 1) acc' rest

-- | Magic header bytes + version + payload. The reader checks the
-- magic and version before decoding a single payload byte, and every
-- length prefix is bounds-checked.
encodeBinary :: String -> STree -> BS.ByteString
encodeBinary magic t =
  BL.toStrict
    (BB.toLazyByteString
      (foldMap (BB.word8 . fromIntegral . ord) magic <> putU32 1 <> putTree t))

decodeBinary :: String -> BS.ByteString -> Either String STree
decodeBinary magic bs = do
  let want = BS.pack (map (fromIntegral . ord) magic)
      mlen = BS.length want
  if BS.length bs < mlen + 4
    then Left "decodeBinary: truncated header"
    else if BS.take mlen bs /= want
      then Left "decodeBinary: bad magic"
      else case runGet getU32 (BS.drop mlen bs) of
        Left e -> Left e
        Right (v, rest)
          | v /= 1 -> Left "decodeBinary: unsupported version"
          | otherwise -> case runGet getTree rest of
              Left e -> Left e
              Right (t, leftover)
                | BS.null leftover -> Right t
                | otherwise -> Left "decodeBinary: trailing bytes"

-- ------------------------------------------------------------ S-expr text

needsQuote :: String -> Bool
needsQuote [] = True
needsQuote str = any (\c -> c `elem` ("()\"\\ \t\n\r;" :: String)) str

quoteAtom :: String -> String
quoteAtom str = '"' : concatMap esc str ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\t' = "\\t"
    esc '\r' = "\\r"
    esc c = [c]

renderSTree :: STree -> String
renderSTree (SAtom a)
  | needsQuote a = quoteAtom a
  | otherwise = a
renderSTree (SList xs) = "(" ++ intercalate " " (map renderSTree xs) ++ ")"

parseSTree :: String -> Either String STree
parseSTree input = case dropSpaces input of
  [] -> Left "parseSTree: expected exactly one tree"
  str -> case parseOne 0 str of
    Left e -> Left e
    Right (t, rest)
      | null (dropSpaces rest) -> Right t
      | otherwise -> Left "parseSTree: trailing input"

-- | Parse one tree at the given nesting depth. List tails loop over
-- a strict accumulator (see 'parseListTail'), so neither wide flat
-- lists nor deep nesting grow the reader stack without bound; depth
-- past 'maxTreeDepth' refuses fail-closed.
parseOne :: Int -> String -> Either String (STree, String)
parseOne _ [] = Left "parseSTree: unexpected end of input"
parseOne depth ('(' : cs)
  | depth > maxTreeDepth = Left "parseSTree: nesting too deep"
  | otherwise = parseListTail depth [] cs
parseOne _ ('"' : cs) = case parseQuoted cs of
  Left e -> Left e
  Right (a, rest) -> Right (SAtom a, rest)
parseOne _ str@(c : _)
  | c == ')' = Left "parseSTree: unexpected character"
  | otherwise =
      let (tok, rest) = span (\x -> not (x `elem` ("()\"\\ \t\n\r;" :: String))) str
      in if null tok
        then Left "parseSTree: unexpected character"
        else Right (SAtom tok, rest)

parseListTail :: Int -> [STree] -> String -> Either String (STree, String)
parseListTail depth acc cs = case dropSpaces cs of
  [] -> Left "parseSTree: missing close paren"
  (')' : rest) -> Right (SList (reverse acc), rest)
  s' -> case parseOne (depth + 1) s' of
    Left e -> Left e
    Right (t, rest) -> parseListTail depth (t : acc) rest

dropSpaces :: String -> String
dropSpaces [] = []
dropSpaces (';' : cs) = dropSpaces (drop 1 (dropWhile (/= '\n') cs))
dropSpaces (c : cs)
  | c `elem` (" \t\n\r" :: String) = dropSpaces cs
  | otherwise = c : cs

parseQuoted :: String -> Either String (String, String)
parseQuoted cs = go cs []
  where
    -- Tail-recursive accumulator (w309): one stack frame per character
    -- previously let a hostile long quoted atom exhaust the reader.
    go :: String -> [Char] -> Either String (String, String)
    go [] _ = Left "parseSTree: unterminated string"
    go ('"' : rest) acc = Right (reverse acc, rest)
    go ('\\' : []) _ = Left "parseSTree: trailing backslash"
    go ('\\' : c : rest) acc = case c of
      '"' -> go rest ('"' : acc)
      '\\' -> go rest ('\\' : acc)
      'n' -> go rest ('\n' : acc)
      't' -> go rest ('\t' : acc)
      'r' -> go rest ('\r' : acc)
      _ -> Left "parseSTree: bad escape"
    go (c : rest) acc = go rest (c : acc)

-- ------------------------------------------------------------ class

-- | Every resumable IR maps losslessly to/from 'STree' and names its
-- binary magic header.
class IsResumableIr ir where
  irMagic :: ir -> String
  irPhase :: ir -> String
  toTree :: ir -> STree
  fromTree :: STree -> Either String ir

freezeBin :: IsResumableIr ir => ir -> BS.ByteString
freezeBin ir = encodeBinary (irMagic ir) (toTree ir)

thawBin :: IsResumableIr ir => ir -> BS.ByteString -> Either String ir
thawBin witness bs = decodeBinary (irMagic witness) bs >>= fromTree

freezeTxt :: IsResumableIr ir => ir -> String
freezeTxt = renderSTree . toTree

thawTxt :: IsResumableIr ir => ir -> String -> Either String ir
thawTxt _ input = parseSTree input >>= fromTree

-- ------------------------------------------------------------ tree helpers

tag :: String -> [STree] -> STree
tag t xs = SList (s t : xs)

unTag :: String -> STree -> Either String [STree]
unTag t (SList (SAtom u : xs))
  | u == t = Right xs
unTag t _ = Left ("DualWireCodec: expected (" ++ t ++ " ...)")

intA :: Int -> STree
intA = s . show

-- | Canonical numeric atoms only: the atom must be exactly the
-- 'show' spelling the encoder emits, so hex/octal/leading-zero/
-- plus-signed spellings that 'reads' would otherwise accept refuse
-- fail-closed (see Note [W292 Fail-Closed DualWire Reader]).
getInt :: STree -> Either String Int
getInt (SAtom a) = case reads a of
  [(n, "")] | show n == a -> Right n
  _ -> Left ("DualWireCodec: bad int: " ++ a)
getInt _ = Left "DualWireCodec: expected int atom"

integerA :: Integer -> STree
integerA = s . show

getInteger :: STree -> Either String Integer
getInteger (SAtom a) = case reads a of
  [(n, "")] | show n == a -> Right n
  _ -> Left ("DualWireCodec: bad integer: " ++ a)
getInteger _ = Left "DualWireCodec: expected integer atom"

dblA :: Double -> STree
dblA = s . show

getDouble :: STree -> Either String Double
getDouble (SAtom a) = case reads a of
  [(d, "")] | show d == a -> Right d
  _ -> Left ("DualWireCodec: bad double: " ++ a)
getDouble _ = Left "DualWireCodec: expected double atom"

boolA :: Bool -> STree
boolA True = s "true"
boolA False = s "false"

getBool :: STree -> Either String Bool
getBool (SAtom "true") = Right True
getBool (SAtom "false") = Right False
getBool _ = Left "DualWireCodec: expected bool atom"

strA :: String -> STree
strA = s

getStr :: STree -> Either String String
getStr (SAtom a) = Right a
getStr _ = Left "DualWireCodec: expected string atom"

-- | A 'Char' atom by code point, range-checked before 'chr': negative,
-- surrogate, and past-U+10FFFF code points refuse as a plain 'Left'
-- instead of crashing the thaw through 'chr'.
charFromAtom :: STree -> Either String Char
charFromAtom t = do
  n <- getInt t
  if n >= 0 && n <= 0x10FFFF && not (n >= 0xD800 && n <= 0xDFFF)
    then Right (chr n)
    else Left "DualWireCodec: bad mach-char codepoint"

listA :: (a -> STree) -> [a] -> STree
listA f xs = SList (map f xs)

getList :: (STree -> Either String a) -> STree -> Either String [a]
getList f (SList xs) = mapM f xs
getList _ _ = Left "DualWireCodec: expected list"

-- ------------------------------------------------------------ shared fragments

uniqueT :: Unique -> STree
uniqueT (Unique ns i) = tag "unique" [strA ns, intA i]

unUnique :: STree -> Either String Unique
unUnique t = do
  xs <- unTag "unique" t
  case xs of
    [ns, i] -> Unique <$> getStr ns <*> getInt i
    _ -> Left "DualWireCodec: bad unique"

demandT :: DemandSig -> STree
demandT (DemandSig st d) = tag "demand" [strA st, strA d]
demandT NoDemandSig = tag "no-demand" []

unDemand :: STree -> Either String DemandSig
unDemand (SList [SAtom "no-demand"]) = Right NoDemandSig
unDemand t = do
  xs <- unTag "demand" t
  case xs of
    [st, d] -> DemandSig <$> getStr st <*> getStr d
    _ -> Left "DualWireCodec: bad demand"

cprT :: CprSig -> STree
cprT CprBot = tag "cpr-bot" []
cprT CprTop = tag "cpr-top" []
cprT (CprCon c xs) = tag "cpr-con" (strA c : [listA cprT xs])
cprT NoCprSig = tag "no-cpr" []

unCpr :: STree -> Either String CprSig
unCpr (SList [SAtom "cpr-bot"]) = Right CprBot
unCpr (SList [SAtom "cpr-top"]) = Right CprTop
unCpr (SList [SAtom "no-cpr"]) = Right NoCprSig
unCpr t = do
  xs <- unTag "cpr-con" t
  case xs of
    [c, rs] -> CprCon <$> getStr c <*> getList unCpr rs
    _ -> Left "DualWireCodec: bad cpr-con"

oneshotT :: OneShotInfo -> STree
oneshotT OneShot = s "one-shot"
oneshotT NotOneShot = s "not-one-shot"
oneshotT NoOneShotInfo = s "no-one-shot"

unOneshot :: STree -> Either String OneShotInfo
unOneshot (SAtom "one-shot") = Right OneShot
unOneshot (SAtom "not-one-shot") = Right NotOneShot
unOneshot (SAtom "no-one-shot") = Right NoOneShotInfo
unOneshot _ = Left "DualWireCodec: bad one-shot"

tagSigT :: TagSig -> STree
tagSigT (TagSig Nothing) = tag "tag" []
tagSigT (TagSig (Just n)) = tag "tag" [intA n]
tagSigT NoTagSig = tag "no-tag" []

unTagSig :: STree -> Either String TagSig
unTagSig (SList [SAtom "no-tag"]) = Right NoTagSig
unTagSig t = do
  xs <- unTag "tag" t
  case xs of
    [] -> Right (TagSig Nothing)
    [n] -> TagSig . Just <$> getInt n
    _ -> Left "DualWireCodec: bad tag"

cafT :: CafInfo -> STree
cafT IsCaf = s "is-caf"
cafT NoCaf = s "no-caf"
cafT MayBeCaf = s "maybe-caf"

unCaf :: STree -> Either String CafInfo
unCaf (SAtom "is-caf") = Right IsCaf
unCaf (SAtom "no-caf") = Right NoCaf
unCaf (SAtom "maybe-caf") = Right MayBeCaf
unCaf _ = Left "DualWireCodec: bad caf"

inlineSpecT :: InlineSpec -> STree
inlineSpecT Inline = s "inline"
inlineSpecT Inlinable = s "inlinable"
inlineSpecT NoInline = s "no-inline"
inlineSpecT OpaquePragma = s "opaque"

unInlineSpec :: STree -> Either String InlineSpec
unInlineSpec (SAtom "inline") = Right Inline
unInlineSpec (SAtom "inlinable") = Right Inlinable
unInlineSpec (SAtom "no-inline") = Right NoInline
unInlineSpec (SAtom "opaque") = Right OpaquePragma
unInlineSpec _ = Left "DualWireCodec: bad inline-spec"

inlineT :: InlinePragma -> STree
inlineT (InlinePragma act spec rm) =
  tag "inline-pragma" [intA act, inlineSpecT spec, strA rm]
inlineT NoInlinePragma = tag "no-inline-pragma" []

unInline :: STree -> Either String InlinePragma
unInline (SList [SAtom "no-inline-pragma"]) = Right NoInlinePragma
unInline t = do
  xs <- unTag "inline-pragma" t
  case xs of
    [act, spec, rm] ->
      InlinePragma <$> getInt act <*> unInlineSpec spec <*> getStr rm
    _ -> Left "DualWireCodec: bad inline-pragma"

unfoldT :: UnfoldingSummary -> STree
unfoldT NoUnfold = tag "no-unfold" []
unfoldT (BootUnfold x) = tag "boot-unfold" [strA x]
unfoldT (DFunUnfold x) = tag "dfun-unfold" [strA x]
unfoldT (CoreUnfold x b) = tag "core-unfold" [strA x, boolA b]

unUnfold :: STree -> Either String UnfoldingSummary
unUnfold (SList [SAtom "no-unfold"]) = Right NoUnfold
unUnfold t@(SList (SAtom hd : _))
  | hd == "boot-unfold" = do
      xs <- unTag hd t
      case xs of
        [x] -> BootUnfold <$> getStr x
        _ -> Left "DualWireCodec: bad boot-unfold"
  | hd == "dfun-unfold" = do
      xs <- unTag hd t
      case xs of
        [x] -> DFunUnfold <$> getStr x
        _ -> Left "DualWireCodec: bad dfun-unfold"
  | hd == "core-unfold" = do
      xs <- unTag hd t
      case xs of
        [x, b] -> CoreUnfold <$> getStr x <*> getBool b
        _ -> Left "DualWireCodec: bad core-unfold"
unUnfold _ = Left "DualWireCodec: bad unfolding"

idInfoT :: IdInfo -> STree
idInfoT ii = tag "idinfo"
  [ demandT (iiDemand ii), cprT (iiCpr ii), intA (iiArity ii)
  , oneshotT (iiOneShot ii), tagSigT (iiTag ii), cafT (iiCaf ii)
  , inlineT (iiInline ii), unfoldT (iiUnfold ii) ]

unIdInfo :: STree -> Either String IdInfo
unIdInfo t = do
  xs <- unTag "idinfo" t
  case xs of
    [d, c, a, o, g, k, i, u] -> IdInfo <$> unDemand d <*> unCpr c
      <*> getInt a <*> unOneshot o <*> unTagSig g <*> unCaf k
      <*> unInline i <*> unUnfold u
    _ -> Left "DualWireCodec: bad idinfo"

primRepT :: PrimRep -> STree
primRepT LiftedRep = s "lifted"
primRepT UnliftedRep = s "unlifted"
primRepT IntRep = s "int"
primRepT Int64Rep = s "int64"
primRepT Word64Rep = s "word64"
primRepT WordRep = s "word"
primRepT DoubleRep = s "double"
primRepT FloatRep = s "float"
primRepT AddrRep = s "addr"
primRepT VoidRep = s "void"
primRepT (TupleRep rs) = tag "tuple" [listA primRepT rs]

unPrimRep :: STree -> Either String PrimRep
unPrimRep (SAtom "lifted") = Right LiftedRep
unPrimRep (SAtom "unlifted") = Right UnliftedRep
unPrimRep (SAtom "int") = Right IntRep
unPrimRep (SAtom "int64") = Right Int64Rep
unPrimRep (SAtom "word64") = Right Word64Rep
unPrimRep (SAtom "word") = Right WordRep
unPrimRep (SAtom "double") = Right DoubleRep
unPrimRep (SAtom "float") = Right FloatRep
unPrimRep (SAtom "addr") = Right AddrRep
unPrimRep (SAtom "void") = Right VoidRep
unPrimRep t = do
  xs <- unTag "tuple" t
  case xs of
    [rs] -> TupleRep <$> getList unPrimRep rs
    _ -> Left "DualWireCodec: bad tuple rep"

updateT :: UpdateFlag -> STree
updateT ReEntrant = s "reentrant"
updateT Updatable = s "updatable"
updateT SingleEntry = s "single-entry"

unUpdate :: STree -> Either String UpdateFlag
unUpdate (SAtom "reentrant") = Right ReEntrant
unUpdate (SAtom "updatable") = Right Updatable
unUpdate (SAtom "single-entry") = Right SingleEntry
unUpdate _ = Left "DualWireCodec: bad update flag"

tyconRepT :: TyConRep -> STree
tyconRepT AlgTyCon = s "alg"
tyconRepT (TupleTyCon n) = tag "tuple-tc" [intA n]
tyconRepT SumTyCon = s "sum"
tyconRepT (PrimTyCon r) = tag "prim-tc" [primRepT r]

unTyconRep :: STree -> Either String TyConRep
unTyconRep (SAtom "alg") = Right AlgTyCon
unTyconRep (SAtom "sum") = Right SumTyCon
unTyconRep t@(SList (SAtom "tuple-tc" : _)) = do
  xs <- unTag "tuple-tc" t
  case xs of
    [n] -> TupleTyCon <$> getInt n
    _ -> Left "DualWireCodec: bad tuple-tc"
unTyconRep t@(SList (SAtom "prim-tc" : _)) = do
  xs <- unTag "prim-tc" t
  case xs of
    [r] -> PrimTyCon <$> unPrimRep r
    _ -> Left "DualWireCodec: bad prim-tc"
unTyconRep _ = Left "DualWireCodec: bad tycon rep"

coreTypeT :: CoreType -> STree
coreTypeT (TyVarTy v) = tag "tyvar" [strA v]
coreTypeT (TyConApp tc args) =
  tag "tycon-app" [tyconT tc, listA coreTypeT args]
coreTypeT (FunTy a b) = tag "fun" [coreTypeT a, coreTypeT b]
coreTypeT (ForAllTy v t) = tag "forall" [strA v, coreTypeT t]
coreTypeT (LitTy x) = tag "lit-ty" [strA x]

unCoreType :: STree -> Either String CoreType
unCoreType t@(SList (SAtom hd : _)) = case hd of
  "tyvar" -> do
    xs <- unTag hd t
    case xs of
      [v] -> TyVarTy <$> getStr v
      _ -> Left "DualWireCodec: bad tyvar"
  "tycon-app" -> do
    xs <- unTag hd t
    case xs of
      [tc, args] -> TyConApp <$> unTycon tc <*> getList unCoreType args
      _ -> Left "DualWireCodec: bad tycon-app"
  "fun" -> do
    xs <- unTag hd t
    case xs of
      [a, b] -> FunTy <$> unCoreType a <*> unCoreType b
      _ -> Left "DualWireCodec: bad fun"
  "forall" -> do
    xs <- unTag hd t
    case xs of
      [v, x] -> ForAllTy <$> getStr v <*> unCoreType x
      _ -> Left "DualWireCodec: bad forall"
  "lit-ty" -> do
    xs <- unTag hd t
    case xs of
      [x] -> LitTy <$> getStr x
      _ -> Left "DualWireCodec: bad lit-ty"
  _ -> Left "DualWireCodec: bad core type"
unCoreType _ = Left "DualWireCodec: bad core type"

tyconT :: TyCon -> STree
tyconT tc = tag "tycon"
  [ strA (tcName tc), uniqueT (tcUnique tc), intA (tcArity tc)
  , listA dataconT (tcCons tc), tyconRepT (tcRep tc) ]

unTycon :: STree -> Either String TyCon
unTycon t = do
  xs <- unTag "tycon" t
  case xs of
    [nm, u, a, cs, r] -> TyCon <$> getStr nm <*> unUnique u <*> getInt a
      <*> getList unDatacon cs <*> unTyconRep r
    _ -> Left "DualWireCodec: bad tycon"

dataconT :: DataCon -> STree
dataconT dc = tag "datacon"
  [ strA (dcName dc), uniqueT (dcUnique dc), intA (dcTag dc)
  , listA coreTypeT (dcArgTys dc), listA primRepT (dcArgReps dc)
  , strA (dcTyCon dc) ]

unDatacon :: STree -> Either String DataCon
unDatacon t = do
  xs <- unTag "datacon" t
  case xs of
    [nm, u, tg, tys, reps, tc] -> DataCon <$> getStr nm <*> unUnique u
      <*> getInt tg <*> getList unCoreType tys <*> getList unPrimRep reps
      <*> getStr tc
    _ -> Left "DualWireCodec: bad datacon"

coercionT :: Coercion -> STree
coercionT (ReflCo t) = tag "refl" [coreTypeT t]
coercionT (SymCo c) = tag "sym" [coercionT c]
coercionT (TransCo a b) = tag "trans" [coercionT a, coercionT b]
coercionT (NewtypeCo nt args c) =
  tag "newtype-co" [strA nt, listA coreTypeT args, coercionT c]
coercionT (InstCo ax cs) = tag "inst-co" [strA ax, listA coercionT cs]
coercionT (UnsafeCo s0 t0) =
  tag "unsafe-co" [coreTypeT s0, coreTypeT t0]

unCoercion :: STree -> Either String Coercion
unCoercion t@(SList (SAtom hd : _)) = case hd of
  "refl" -> do
    xs <- unTag hd t
    case xs of
      [x] -> ReflCo <$> unCoreType x
      _ -> Left "DualWireCodec: bad refl"
  "sym" -> do
    xs <- unTag hd t
    case xs of
      [x] -> SymCo <$> unCoercion x
      _ -> Left "DualWireCodec: bad sym"
  "trans" -> do
    xs <- unTag hd t
    case xs of
      [a, b] -> TransCo <$> unCoercion a <*> unCoercion b
      _ -> Left "DualWireCodec: bad trans"
  "newtype-co" -> do
    xs <- unTag hd t
    case xs of
      [nt, args, c] -> NewtypeCo <$> getStr nt
        <*> getList unCoreType args <*> unCoercion c
      _ -> Left "DualWireCodec: bad newtype-co"
  "inst-co" -> do
    xs <- unTag hd t
    case xs of
      [ax, cs] -> InstCo <$> getStr ax <*> getList unCoercion cs
      _ -> Left "DualWireCodec: bad inst-co"
  "unsafe-co" -> do
    xs <- unTag hd t
    case xs of
      [x, y] -> UnsafeCo <$> unCoreType x <*> unCoreType y
      _ -> Left "DualWireCodec: bad unsafe-co"
  _ -> Left "DualWireCodec: bad coercion"
unCoercion _ = Left "DualWireCodec: bad coercion"

literalT :: Literal -> STree
literalT (MachInt n r) = tag "mach-int" [integerA n, primRepT r]
literalT (MachWord n r) = tag "mach-word" [integerA n, primRepT r]
literalT (MachDouble d) = tag "mach-double" [dblA d]
literalT (MachFloat f) = tag "mach-float" [dblA (realToFrac f)]
literalT (MachChar c) = tag "mach-char" [intA (ord c)]
literalT (MachStr x) = tag "mach-str" [strA x]
literalT NullAddr = tag "null-addr" []

unLiteral :: STree -> Either String Literal
unLiteral t@(SList (SAtom hd : _)) = case hd of
  "mach-int" -> do
    xs <- unTag hd t
    case xs of
      [n, r] -> MachInt <$> getInteger n <*> unPrimRep r
      _ -> Left "DualWireCodec: bad mach-int"
  "mach-word" -> do
    xs <- unTag hd t
    case xs of
      [n, r] -> MachWord <$> getInteger n <*> unPrimRep r
      _ -> Left "DualWireCodec: bad mach-word"
  "mach-double" -> do
    xs <- unTag hd t
    case xs of
      [d] -> MachDouble <$> getDouble d
      _ -> Left "DualWireCodec: bad mach-double"
  "mach-float" -> do
    xs <- unTag hd t
    case xs of
      [d] -> MachFloat . realToFrac <$> getDouble d
      _ -> Left "DualWireCodec: bad mach-float"
  "mach-char" -> do
    xs <- unTag hd t
    case xs of
      [n] -> MachChar <$> charFromAtom n
      _ -> Left "DualWireCodec: bad mach-char"
  "mach-str" -> do
    xs <- unTag hd t
    case xs of
      [x] -> MachStr <$> getStr x
      _ -> Left "DualWireCodec: bad mach-str"
  "null-addr" -> Right NullAddr
  _ -> Left "DualWireCodec: bad literal"
unLiteral _ = Left "DualWireCodec: bad literal"

coreIdT :: CoreId -> STree
coreIdT i = tag "id"
  [ strA (cidName i), uniqueT (cidUnique i), coreTypeT (cidType i)
  , idInfoT (cidInfo i), boolA (cidExported i) ]

unCoreId :: STree -> Either String CoreId
unCoreId t = do
  xs <- unTag "id" t
  case xs of
    [nm, u, ty, info, e] -> CoreId <$> getStr nm <*> unUnique u
      <*> unCoreType ty <*> unIdInfo info <*> getBool e
    _ -> Left "DualWireCodec: bad id"

altConT :: AltCon -> STree
altConT (DataAltCon dc) = tag "data-alt" [dataconT dc]
altConT (LitAltCon l) = tag "lit-alt" [literalT l]
altConT DefaultAltCon = tag "default-alt" []

unAltCon :: STree -> Either String AltCon
unAltCon t@(SList (SAtom hd : _)) = case hd of
  "data-alt" -> do
    xs <- unTag hd t
    case xs of
      [dc] -> DataAltCon <$> unDatacon dc
      _ -> Left "DualWireCodec: bad data-alt"
  "lit-alt" -> do
    xs <- unTag hd t
    case xs of
      [l] -> LitAltCon <$> unLiteral l
      _ -> Left "DualWireCodec: bad lit-alt"
  "default-alt" -> Right DefaultAltCon
  _ -> Left "DualWireCodec: bad altcon"
unAltCon _ = Left "DualWireCodec: bad altcon"

coreExprT :: CoreExpr -> STree
coreExprT (CVar v) = tag "var" [coreIdT v]
coreExprT (CLit l) = tag "lit" [literalT l]
coreExprT (CApp f a) = tag "app" [coreExprT f, coreExprT a]
coreExprT (CLam b e) = tag "lam" [coreIdT b, coreExprT e]
coreExprT (CLet b e) = tag "let" [coreBindT b, coreExprT e]
coreExprT (CCase sc b t alts) =
  tag "case" [coreExprT sc, coreIdT b, coreTypeT t, listA coreAltT alts]
coreExprT (CCast e c) = tag "cast" [coreExprT e, coercionT c]
coreExprT (CTick x e) = tag "tick" [strA x, coreExprT e]
coreExprT (CType ty) = tag "type" [coreTypeT ty]

unCoreExpr :: STree -> Either String CoreExpr
unCoreExpr t@(SList (SAtom hd : _)) = case hd of
  "var" -> single unCoreExprVar
  "lit" -> single unCoreExprLit
  "app" -> do
    xs <- unTag hd t
    case xs of
      [f, a] -> CApp <$> unCoreExpr f <*> unCoreExpr a
      _ -> Left "DualWireCodec: bad app"
  "lam" -> do
    xs <- unTag hd t
    case xs of
      [b, e] -> CLam <$> unCoreId b <*> unCoreExpr e
      _ -> Left "DualWireCodec: bad lam"
  "let" -> do
    xs <- unTag hd t
    case xs of
      [b, e] -> CLet <$> unCoreBind b <*> unCoreExpr e
      _ -> Left "DualWireCodec: bad let"
  "case" -> do
    xs <- unTag hd t
    case xs of
      [sc, b, ty, alts] -> CCase <$> unCoreExpr sc <*> unCoreId b
        <*> unCoreType ty <*> getList unCoreAlt alts
      _ -> Left "DualWireCodec: bad case"
  "cast" -> do
    xs <- unTag hd t
    case xs of
      [e, c] -> CCast <$> unCoreExpr e <*> unCoercion c
      _ -> Left "DualWireCodec: bad cast"
  "tick" -> do
    xs <- unTag hd t
    case xs of
      [x, e] -> CTick <$> getStr x <*> unCoreExpr e
      _ -> Left "DualWireCodec: bad tick"
  "type" -> do
    xs <- unTag hd t
    case xs of
      [ty] -> CType <$> unCoreType ty
      _ -> Left "DualWireCodec: bad type"
  _ -> Left "DualWireCodec: bad core expr"
  where
    single :: (STree -> Either String CoreExpr) -> Either String CoreExpr
    single f = do
      xs <- unTag hd t
      case xs of
        [x] -> f x
        _ -> Left ("DualWireCodec: bad " ++ hd)
    unCoreExprVar x = CVar <$> unCoreId x
    unCoreExprLit x = CLit <$> unLiteral x
unCoreExpr _ = Left "DualWireCodec: bad core expr"

coreBindT :: CoreBind -> STree
coreBindT (CNonRec b e) = tag "nonrec" [coreIdT b, coreExprT e]
coreBindT (CRec pairs) =
  tag "rec" [listA (\(b, e) -> tag "pair" [coreIdT b, coreExprT e]) pairs]

unCoreBind :: STree -> Either String CoreBind
unCoreBind t@(SList (SAtom hd : _)) = case hd of
  "nonrec" -> do
    xs <- unTag hd t
    case xs of
      [b, e] -> CNonRec <$> unCoreId b <*> unCoreExpr e
      _ -> Left "DualWireCodec: bad nonrec"
  "rec" -> do
    xs <- unTag hd t
    case xs of
      [ps] -> CRec <$> getList unPair ps
      _ -> Left "DualWireCodec: bad rec"
  _ -> Left "DualWireCodec: bad core bind"
  where
    unPair :: STree -> Either String (CoreId, CoreExpr)
    unPair p = do
      xs <- unTag "pair" p
      case xs of
        [b, e] -> (,) <$> unCoreId b <*> unCoreExpr e
        _ -> Left "DualWireCodec: bad pair"
unCoreBind _ = Left "DualWireCodec: bad core bind"

coreAltT :: CoreAlt -> STree
coreAltT (CoreAlt c bs e) =
  tag "alt" [altConT c, listA coreIdT bs, coreExprT e]

unCoreAlt :: STree -> Either String CoreAlt
unCoreAlt t = do
  xs <- unTag "alt" t
  case xs of
    [c, bs, e] -> CoreAlt <$> unAltCon c <*> getList unCoreId bs
      <*> unCoreExpr e
    _ -> Left "DualWireCodec: bad alt"

foreignT :: ForeignStub -> STree
foreignT fs = tag "foreign"
  [strA (fsName fs), strA (fsConv fs), coreTypeT (fsType fs)]

unForeign :: STree -> Either String ForeignStub
unForeign t = do
  xs <- unTag "foreign" t
  case xs of
    [nm, c, ty] -> ForeignStub <$> getStr nm <*> getStr c <*> unCoreType ty
    _ -> Left "DualWireCodec: bad foreign"

coreModuleT :: CoreModule -> STree
coreModuleT m = tag "core-module"
  [ strA (cmodName m), listA tyconT (cmodTyCons m)
  , listA coreBindT (cmodBinds m), listA coreIdT (cmodExtIds m)
  , listA foreignT (cmodForeign m) ]

unCoreModule :: STree -> Either String CoreModule
unCoreModule t = do
  xs <- unTag "core-module" t
  case xs of
    [nm, tcs, bs, exts, fs] -> CoreModule <$> getStr nm
      <*> getList unTycon tcs <*> getList unCoreBind bs
      <*> getList unCoreId exts <*> getList unForeign fs
    _ -> Left "DualWireCodec: bad core-module"

-- ------------------------------------------------------------ STG trees

stgIdT :: StgId -> STree
stgIdT i = tag "sid"
  [ strA (sidName i), uniqueT (sidUnique i), coreTypeT (sidType i)
  , listA primRepT (sidReps i), idInfoT (sidInfo i) ]

unStgId :: STree -> Either String StgId
unStgId t = do
  xs <- unTag "sid" t
  case xs of
    [nm, u, ty, reps, info] -> StgId <$> getStr nm <*> unUnique u
      <*> unCoreType ty <*> getList unPrimRep reps <*> unIdInfo info
    _ -> Left "DualWireCodec: bad sid"

stgArgT :: StgArg -> STree
stgArgT (StgVarArg v) = tag "svar" [stgIdT v]
stgArgT (StgLitArg l) = tag "slit" [literalT l]

unStgArg :: STree -> Either String StgArg
unStgArg t@(SList (SAtom hd : _)) = case hd of
  "svar" -> do
    xs <- unTag hd t
    case xs of
      [v] -> StgVarArg <$> unStgId v
      _ -> Left "DualWireCodec: bad svar"
  "slit" -> do
    xs <- unTag hd t
    case xs of
      [l] -> StgLitArg <$> unLiteral l
      _ -> Left "DualWireCodec: bad slit"
  _ -> Left "DualWireCodec: bad stg arg"
unStgArg _ = Left "DualWireCodec: bad stg arg"

closureT :: ClosureInfo -> STree
closureT ci = tag "closure"
  [ updateT (ciUpdate ci), listA stgIdT (ciCaptures ci)
  , listA primRepT (ciReps ci) ]

unClosure :: STree -> Either String ClosureInfo
unClosure t = do
  xs <- unTag "closure" t
  case xs of
    [u, caps, reps] -> ClosureInfo <$> unUpdate u
      <*> getList unStgId caps <*> getList unPrimRep reps
    _ -> Left "DualWireCodec: bad closure"

stgRhsT :: StgRhs -> STree
stgRhsT (StgCon dc args) = tag "scon" [dataconT dc, listA stgArgT args]
stgRhsT (StgThunk ci e) = tag "sthunk" [closureT ci, stgExprT e]
stgRhsT (StgFun ci args e) =
  tag "sfun" [closureT ci, listA stgIdT args, stgExprT e]

unStgRhs :: STree -> Either String StgRhs
unStgRhs t@(SList (SAtom hd : _)) = case hd of
  "scon" -> do
    xs <- unTag hd t
    case xs of
      [dc, args] -> StgCon <$> unDatacon dc <*> getList unStgArg args
      _ -> Left "DualWireCodec: bad scon"
  "sthunk" -> do
    xs <- unTag hd t
    case xs of
      [ci, e] -> StgThunk <$> unClosure ci <*> unStgExpr e
      _ -> Left "DualWireCodec: bad sthunk"
  "sfun" -> do
    xs <- unTag hd t
    case xs of
      [ci, args, e] -> StgFun <$> unClosure ci
        <*> getList unStgId args <*> unStgExpr e
      _ -> Left "DualWireCodec: bad sfun"
  _ -> Left "DualWireCodec: bad stg rhs"
unStgRhs _ = Left "DualWireCodec: bad stg rhs"

stgExprT :: StgExpr -> STree
stgExprT (SVar v) = tag "s-var" [stgIdT v]
stgExprT (SLit l) = tag "s-lit" [literalT l]
stgExprT (SApp f args) = tag "s-app" [stgIdT f, listA stgArgT args]
stgExprT (SCon dc args) = tag "s-con" [dataconT dc, listA stgArgT args]
stgExprT (SOp op args) = tag "s-op" [strA op, listA stgArgT args]
stgExprT (SLet b e) = tag "s-let" [stgBindT b, stgExprT e]
stgExprT (SCase sc b alts) =
  tag "s-case" [stgExprT sc, stgIdT b, listA stgAltT alts]
stgExprT (STick x e) = tag "s-tick" [strA x, stgExprT e]

unStgExpr :: STree -> Either String StgExpr
unStgExpr t@(SList (SAtom hd : _)) = case hd of
  "s-var" -> do
    xs <- unTag hd t
    case xs of
      [v] -> SVar <$> unStgId v
      _ -> Left "DualWireCodec: bad s-var"
  "s-lit" -> single SLit unLiteral
  "s-app" -> do
    xs <- unTag hd t
    case xs of
      [f, args] -> SApp <$> unStgId f <*> getList unStgArg args
      _ -> Left "DualWireCodec: bad s-app"
  "s-con" -> do
    xs <- unTag hd t
    case xs of
      [dc, args] -> SCon <$> unDatacon dc <*> getList unStgArg args
      _ -> Left "DualWireCodec: bad s-con"
  "s-op" -> do
    xs <- unTag hd t
    case xs of
      [op, args] -> SOp <$> getStr op <*> getList unStgArg args
      _ -> Left "DualWireCodec: bad s-op"
  "s-let" -> do
    xs <- unTag hd t
    case xs of
      [b, e] -> SLet <$> unStgBind b <*> unStgExpr e
      _ -> Left "DualWireCodec: bad s-let"
  "s-case" -> do
    xs <- unTag hd t
    case xs of
      [sc, b, alts] -> SCase <$> unStgExpr sc <*> unStgId b
        <*> getList unStgAlt alts
      _ -> Left "DualWireCodec: bad s-case"
  "s-tick" -> do
    xs <- unTag hd t
    case xs of
      [x, e] -> STick <$> getStr x <*> unStgExpr e
      _ -> Left "DualWireCodec: bad s-tick"
  _ -> Left "DualWireCodec: bad stg expr"
  where
    single :: (a -> StgExpr) -> (STree -> Either String a)
      -> Either String StgExpr
    single con f = do
      xs <- unTag hd t
      case xs of
        [x] -> con <$> f x
        _ -> Left ("DualWireCodec: bad " ++ hd)
unStgExpr _ = Left "DualWireCodec: bad stg expr"

stgAltT :: StgAlt -> STree
stgAltT (StgAlt c bs e) =
  tag "s-alt" [altConT c, listA stgIdT bs, stgExprT e]

unStgAlt :: STree -> Either String StgAlt
unStgAlt t = do
  xs <- unTag "s-alt" t
  case xs of
    [c, bs, e] -> StgAlt <$> unAltCon c <*> getList unStgId bs
      <*> unStgExpr e
    _ -> Left "DualWireCodec: bad s-alt"

stgBindT :: StgBind -> STree
stgBindT (StgNonRec b r) = tag "s-nonrec" [stgIdT b, stgRhsT r]
stgBindT (StgRec pairs) =
  tag "s-rec" [listA (\(b, r) -> tag "pair" [stgIdT b, stgRhsT r]) pairs]

unStgBind :: STree -> Either String StgBind
unStgBind t@(SList (SAtom hd : _)) = case hd of
  "s-nonrec" -> do
    xs <- unTag hd t
    case xs of
      [b, r] -> StgNonRec <$> unStgId b <*> unStgRhs r
      _ -> Left "DualWireCodec: bad s-nonrec"
  "s-rec" -> do
    xs <- unTag hd t
    case xs of
      [ps] -> StgRec <$> getList unPair ps
      _ -> Left "DualWireCodec: bad s-rec"
  _ -> Left "DualWireCodec: bad stg bind"
  where
    unPair :: STree -> Either String (StgId, StgRhs)
    unPair p = do
      xs <- unTag "pair" p
      case xs of
        [b, r] -> (,) <$> unStgId b <*> unStgRhs r
        _ -> Left "DualWireCodec: bad pair"
unStgBind _ = Left "DualWireCodec: bad stg bind"

stgModuleT :: StgModule -> STree
stgModuleT m = tag "stg-module"
  [ strA (smodName m), listA tyconT (smodTyCons m)
  , listA stgBindT (smodBinds m) ]

unStgModule :: STree -> Either String StgModule
unStgModule t = do
  xs <- unTag "stg-module" t
  case xs of
    [nm, tcs, bs] -> StgModule <$> getStr nm <*> getList unTycon tcs
      <*> getList unStgBind bs
    _ -> Left "DualWireCodec: bad stg-module"

-- ------------------------------------------------------------ USTG trees

ustgIdT :: UstgId -> STree
ustgIdT i = tag "uid"
  [ strA (uidName i), uniqueT (uidUnique i), coreTypeT (uidType i)
  , primRepT (uidRep i), idInfoT (uidInfo i) ]

unUstgId :: STree -> Either String UstgId
unUstgId t = do
  xs <- unTag "uid" t
  case xs of
    [nm, u, ty, rep, info] -> UstgId <$> getStr nm <*> unUnique u
      <*> unCoreType ty <*> unPrimRep rep <*> unIdInfo info
    _ -> Left "DualWireCodec: bad uid"

ustgArgT :: UstgArg -> STree
ustgArgT (UstgVarArg v) = tag "uvar" [ustgIdT v]
ustgArgT (UstgLitArg l) = tag "ulit" [literalT l]

unUstgArg :: STree -> Either String UstgArg
unUstgArg t@(SList (SAtom hd : _)) = case hd of
  "uvar" -> do
    xs <- unTag hd t
    case xs of
      [v] -> UstgVarArg <$> unUstgId v
      _ -> Left "DualWireCodec: bad uvar"
  "ulit" -> do
    xs <- unTag hd t
    case xs of
      [l] -> UstgLitArg <$> unLiteral l
      _ -> Left "DualWireCodec: bad ulit"
  _ -> Left "DualWireCodec: bad ustg arg"
unUstgArg _ = Left "DualWireCodec: bad ustg arg"

ustgClosureT :: UstgClosure -> STree
ustgClosureT uc = tag "uclosure"
  [updateT (ucUpdate uc), listA ustgIdT (ucCaptures uc)]

unUstgClosure :: STree -> Either String UstgClosure
unUstgClosure t = do
  xs <- unTag "uclosure" t
  case xs of
    [u, caps] -> UstgClosure <$> unUpdate u <*> getList unUstgId caps
    _ -> Left "DualWireCodec: bad uclosure"

ustgRhsT :: UstgRhs -> STree
ustgRhsT (UstgCon dc args) = tag "ucon" [dataconT dc, listA ustgArgT args]
ustgRhsT (UstgThunk uc e) = tag "uthunk" [ustgClosureT uc, ustgExprT e]
ustgRhsT (UstgFun uc args e) =
  tag "ufun" [ustgClosureT uc, listA ustgIdT args, ustgExprT e]

unUstgRhs :: STree -> Either String UstgRhs
unUstgRhs t@(SList (SAtom hd : _)) = case hd of
  "ucon" -> do
    xs <- unTag hd t
    case xs of
      [dc, args] -> UstgCon <$> unDatacon dc <*> getList unUstgArg args
      _ -> Left "DualWireCodec: bad ucon"
  "uthunk" -> do
    xs <- unTag hd t
    case xs of
      [uc, e] -> UstgThunk <$> unUstgClosure uc <*> unUstgExpr e
      _ -> Left "DualWireCodec: bad uthunk"
  "ufun" -> do
    xs <- unTag hd t
    case xs of
      [uc, args, e] -> UstgFun <$> unUstgClosure uc
        <*> getList unUstgId args <*> unUstgExpr e
      _ -> Left "DualWireCodec: bad ufun"
  _ -> Left "DualWireCodec: bad ustg rhs"
unUstgRhs _ = Left "DualWireCodec: bad ustg rhs"

ustgExprT :: UstgExpr -> STree
ustgExprT (UVar v) = tag "u-var" [ustgIdT v]
ustgExprT (ULit l) = tag "u-lit" [literalT l]
ustgExprT (UApp f args) = tag "u-app" [ustgIdT f, listA ustgArgT args]
ustgExprT (UCon dc args) = tag "u-con" [dataconT dc, listA ustgArgT args]
ustgExprT (UOp op args) = tag "u-op" [strA op, listA ustgArgT args]
ustgExprT (ULet b e) = tag "u-let" [ustgBindT b, ustgExprT e]
ustgExprT (UCase sc b alts) =
  tag "u-case" [ustgExprT sc, ustgIdT b, listA ustgAltT alts]
ustgExprT (UTick x e) = tag "u-tick" [strA x, ustgExprT e]

unUstgExpr :: STree -> Either String UstgExpr
unUstgExpr t@(SList (SAtom hd : _)) = case hd of
  "u-var" -> single UVar unUstgId
  "u-lit" -> single ULit unLiteral
  "u-app" -> do
    xs <- unTag hd t
    case xs of
      [f, args] -> UApp <$> unUstgId f <*> getList unUstgArg args
      _ -> Left "DualWireCodec: bad u-app"
  "u-con" -> do
    xs <- unTag hd t
    case xs of
      [dc, args] -> UCon <$> unDatacon dc <*> getList unUstgArg args
      _ -> Left "DualWireCodec: bad u-con"
  "u-op" -> do
    xs <- unTag hd t
    case xs of
      [op, args] -> UOp <$> getStr op <*> getList unUstgArg args
      _ -> Left "DualWireCodec: bad u-op"
  "u-let" -> do
    xs <- unTag hd t
    case xs of
      [b, e] -> ULet <$> unUstgBind b <*> unUstgExpr e
      _ -> Left "DualWireCodec: bad u-let"
  "u-case" -> do
    xs <- unTag hd t
    case xs of
      [sc, b, alts] -> UCase <$> unUstgExpr sc <*> unUstgId b
        <*> getList unUstgAlt alts
      _ -> Left "DualWireCodec: bad u-case"
  "u-tick" -> do
    xs <- unTag hd t
    case xs of
      [x, e] -> UTick <$> getStr x <*> unUstgExpr e
      _ -> Left "DualWireCodec: bad u-tick"
  _ -> Left "DualWireCodec: bad ustg expr"
  where
    single :: (a -> UstgExpr) -> (STree -> Either String a)
      -> Either String UstgExpr
    single con f = do
      xs <- unTag hd t
      case xs of
        [x] -> con <$> f x
        _ -> Left ("DualWireCodec: bad " ++ hd)
unUstgExpr _ = Left "DualWireCodec: bad ustg expr"

ustgAltT :: UstgAlt -> STree
ustgAltT (UstgAlt c bs e) =
  tag "u-alt" [altConT c, listA ustgIdT bs, ustgExprT e]

unUstgAlt :: STree -> Either String UstgAlt
unUstgAlt t = do
  xs <- unTag "u-alt" t
  case xs of
    [c, bs, e] -> UstgAlt <$> unAltCon c <*> getList unUstgId bs
      <*> unUstgExpr e
    _ -> Left "DualWireCodec: bad u-alt"

ustgBindT :: UstgBind -> STree
ustgBindT (UstgNonRec b r) = tag "u-nonrec" [ustgIdT b, ustgRhsT r]
ustgBindT (UstgRec pairs) =
  tag "u-rec" [listA (\(b, r) -> tag "pair" [ustgIdT b, ustgRhsT r]) pairs]

unUstgBind :: STree -> Either String UstgBind
unUstgBind t@(SList (SAtom hd : _)) = case hd of
  "u-nonrec" -> do
    xs <- unTag hd t
    case xs of
      [b, r] -> UstgNonRec <$> unUstgId b <*> unUstgRhs r
      _ -> Left "DualWireCodec: bad u-nonrec"
  "u-rec" -> do
    xs <- unTag hd t
    case xs of
      [ps] -> UstgRec <$> getList unPair ps
      _ -> Left "DualWireCodec: bad u-rec"
  _ -> Left "DualWireCodec: bad ustg bind"
  where
    unPair :: STree -> Either String (UstgId, UstgRhs)
    unPair p = do
      xs <- unTag "pair" p
      case xs of
        [b, r] -> (,) <$> unUstgId b <*> unUstgRhs r
        _ -> Left "DualWireCodec: bad pair"
unUstgBind _ = Left "DualWireCodec: bad ustg bind"

ustgModuleT :: UstgModule -> STree
ustgModuleT m = tag "ustg-module"
  [ strA (umodName m), listA tyconT (umodTyCons m)
  , listA ustgBindT (umodBinds m) ]

unUstgModule :: STree -> Either String UstgModule
unUstgModule t = do
  xs <- unTag "ustg-module" t
  case xs of
    [nm, tcs, bs] -> UstgModule <$> getStr nm <*> getList unTycon tcs
      <*> getList unUstgBind bs
    _ -> Left "DualWireCodec: bad ustg-module"

-- ------------------------------------------------------------ Cmm trees

widthT :: MachWidth -> STree
widthT W8 = s "w8"
widthT W16 = s "w16"
widthT W32 = s "w32"
widthT W64 = s "w64"
widthT F32 = s "f32"
widthT F64 = s "f64"

unWidth :: STree -> Either String MachWidth
unWidth (SAtom "w8") = Right W8
unWidth (SAtom "w16") = Right W16
unWidth (SAtom "w32") = Right W32
unWidth (SAtom "w64") = Right W64
unWidth (SAtom "f32") = Right F32
unWidth (SAtom "f64") = Right F64
unWidth _ = Left "DualWireCodec: bad width"

machOpT :: MachOp -> STree
machOpT op = case op of
  MoAdd w -> tag "add" [widthT w]
  MoSub w -> tag "sub" [widthT w]
  MoMul w -> tag "mul" [widthT w]
  MoAnd w -> tag "and" [widthT w]
  MoOr w -> tag "or" [widthT w]
  MoXor w -> tag "xor" [widthT w]
  MoShl w -> tag "shl" [widthT w]
  MoShrU w -> tag "shru" [widthT w]
  MoShrS w -> tag "shrs" [widthT w]
  MoEq w -> tag "eq" [widthT w]
  MoNe w -> tag "ne" [widthT w]
  MoLtU w -> tag "ltu" [widthT w]
  MoLtS w -> tag "lts" [widthT w]
  MoLeU w -> tag "leu" [widthT w]
  MoLeS w -> tag "les" [widthT w]
  MoNeg w -> tag "neg" [widthT w]
  MoNot w -> tag "not" [widthT w]

unMachOp :: STree -> Either String MachOp
unMachOp t@(SList (SAtom hd : _)) = case hd of
  "add" -> single MoAdd
  "sub" -> single MoSub
  "mul" -> single MoMul
  "and" -> single MoAnd
  "or" -> single MoOr
  "xor" -> single MoXor
  "shl" -> single MoShl
  "shru" -> single MoShrU
  "shrs" -> single MoShrS
  "eq" -> single MoEq
  "ne" -> single MoNe
  "ltu" -> single MoLtU
  "lts" -> single MoLtS
  "leu" -> single MoLeU
  "les" -> single MoLeS
  "neg" -> single MoNeg
  "not" -> single MoNot
  _ -> Left "DualWireCodec: bad machop"
  where
    single :: (MachWidth -> MachOp) -> Either String MachOp
    single con = do
      xs <- unTag hd t
      case xs of
        [w] -> con <$> unWidth w
        _ -> Left ("DualWireCodec: bad " ++ hd)
unMachOp _ = Left "DualWireCodec: bad machop"

regT :: CmmReg -> STree
regT (CmmReg n w) = tag "reg" [strA n, widthT w]

unReg :: STree -> Either String CmmReg
unReg t = do
  xs <- unTag "reg" t
  case xs of
    [n, w] -> CmmReg <$> getStr n <*> unWidth w
    _ -> Left "DualWireCodec: bad reg"

cmmExprT :: CmmExpr -> STree
cmmExprT (CReg r) = tag "creg" [regT r]
cmmExprT (CLitI n w) = tag "clit-i" [integerA n, widthT w]
cmmExprT (CLitF d w) = tag "clit-f" [dblA d, widthT w]
cmmExprT (CMachOp op args) = tag "cop" [machOpT op, listA cmmExprT args]
cmmExprT CSp = tag "sp" []
cmmExprT CHp = tag "hp" []
cmmExprT (CLoad w e) = tag "cload" [widthT w, cmmExprT e]

unCmmExpr :: STree -> Either String CmmExpr
unCmmExpr t@(SList (SAtom hd : _)) = case hd of
  "creg" -> single CReg unReg
  "clit-i" -> do
    xs <- unTag hd t
    case xs of
      [n, w] -> CLitI <$> getInteger n <*> unWidth w
      _ -> Left "DualWireCodec: bad clit-i"
  "clit-f" -> do
    xs <- unTag hd t
    case xs of
      [d, w] -> CLitF <$> getDouble d <*> unWidth w
      _ -> Left "DualWireCodec: bad clit-f"
  "cop" -> do
    xs <- unTag hd t
    case xs of
      [op, args] -> CMachOp <$> unMachOp op <*> getList unCmmExpr args
      _ -> Left "DualWireCodec: bad cop"
  "sp" -> Right CSp
  "hp" -> Right CHp
  "cload" -> do
    xs <- unTag hd t
    case xs of
      [w, e] -> CLoad <$> unWidth w <*> unCmmExpr e
      _ -> Left "DualWireCodec: bad cload"
  _ -> Left "DualWireCodec: bad cmm expr"
  where
    single :: (a -> CmmExpr) -> (STree -> Either String a)
      -> Either String CmmExpr
    single con f = do
      xs <- unTag hd t
      case xs of
        [x] -> con <$> f x
        _ -> Left ("DualWireCodec: bad " ++ hd)
unCmmExpr _ = Left "DualWireCodec: bad cmm expr"

cmmStmtT :: CmmStmt -> STree
cmmStmtT (CAssign r e) = tag "assign" [regT r, cmmExprT e]
cmmStmtT (CStore w a e) = tag "store" [widthT w, cmmExprT a, cmmExprT e]

unCmmStmt :: STree -> Either String CmmStmt
unCmmStmt t@(SList (SAtom hd : _)) = case hd of
  "assign" -> do
    xs <- unTag hd t
    case xs of
      [r, e] -> CAssign <$> unReg r <*> unCmmExpr e
      _ -> Left "DualWireCodec: bad assign"
  "store" -> do
    xs <- unTag hd t
    case xs of
      [w, a, e] -> CStore <$> unWidth w <*> unCmmExpr a <*> unCmmExpr e
      _ -> Left "DualWireCodec: bad store"
  _ -> Left "DualWireCodec: bad cmm stmt"
unCmmStmt _ = Left "DualWireCodec: bad cmm stmt"

blockIdT :: BlockId -> STree
blockIdT (BlockId n) = tag "bid" [intA n]

unBlockId :: STree -> Either String BlockId
unBlockId t = do
  xs <- unTag "bid" t
  case xs of
    [n] -> BlockId <$> getInt n
    _ -> Left "DualWireCodec: bad bid"

cmmExitT :: CmmExit -> STree
cmmExitT (CJump b) = tag "jump" [blockIdT b]
cmmExitT (CCondJump c t e) =
  tag "cond-jump" [cmmExprT c, blockIdT t, blockIdT e]
cmmExitT (CReturn es) = tag "return" [listA cmmExprT es]
cmmExitT CUnreachable = tag "unreachable" []

unCmmExit :: STree -> Either String CmmExit
unCmmExit t@(SList (SAtom hd : _)) = case hd of
  "jump" -> do
    xs <- unTag hd t
    case xs of
      [b] -> CJump <$> unBlockId b
      _ -> Left "DualWireCodec: bad jump"
  "cond-jump" -> do
    xs <- unTag hd t
    case xs of
      [c, x, y] -> CCondJump <$> unCmmExpr c <*> unBlockId x <*> unBlockId y
      _ -> Left "DualWireCodec: bad cond-jump"
  "return" -> do
    xs <- unTag hd t
    case xs of
      [es] -> CReturn <$> getList unCmmExpr es
      _ -> Left "DualWireCodec: bad return"
  "unreachable" -> Right CUnreachable
  _ -> Left "DualWireCodec: bad cmm exit"
unCmmExit _ = Left "DualWireCodec: bad cmm exit"

cmmBlockT :: CmmBlock -> STree
cmmBlockT b = tag "block"
  [blockIdT (cbId b), listA cmmStmtT (cbStmts b), cmmExitT (cbExit b)]

unCmmBlock :: STree -> Either String CmmBlock
unCmmBlock t = do
  xs <- unTag "block" t
  case xs of
    [i, ss, x] -> CmmBlock <$> unBlockId i <*> getList unCmmStmt ss
      <*> unCmmExit x
    _ -> Left "DualWireCodec: bad block"

cmmProcT :: CmmProc -> STree
cmmProcT p = tag "proc"
  [strA (cpName p), blockIdT (cpEntry p), listA cmmBlockT (cpBlocks p)]

unCmmProc :: STree -> Either String CmmProc
unCmmProc t = do
  xs <- unTag "proc" t
  case xs of
    [nm, e, bs] -> CmmProc <$> getStr nm <*> unBlockId e
      <*> getList unCmmBlock bs
    _ -> Left "DualWireCodec: bad proc"

cmmModuleT :: CmmModule -> STree
cmmModuleT m = tag "cmm-module"
  [strA (cmmodName m), listA cmmProcT (cmmodProcs m)]

unCmmModule :: STree -> Either String CmmModule
unCmmModule t = do
  xs <- unTag "cmm-module" t
  case xs of
    [nm, ps] -> CmmModule <$> getStr nm <*> getList unCmmProc ps
    _ -> Left "DualWireCodec: bad cmm-module"

-- ------------------------------------------------------------ instances

instance IsResumableIr CoreModule where
  irMagic _ = "BCOR"
  irPhase _ = "core"
  toTree = coreModuleT
  fromTree = unCoreModule

instance IsResumableIr StgModule where
  irMagic _ = "BSTG"
  irPhase _ = "stg"
  toTree = stgModuleT
  fromTree = unStgModule

instance IsResumableIr UstgModule where
  irMagic _ = "BUST"
  irPhase _ = "ustg"
  toTree = ustgModuleT
  fromTree = unUstgModule

instance IsResumableIr CmmModule where
  irMagic _ = "BCMM"
  irPhase _ = "cmm"
  toTree = cmmModuleT
  fromTree = unCmmModule

{-
Note [W292 Fail-Closed DualWire Reader]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Both readers used to trust crafted input past the point where the
encoders could have produced it:

* 'utf8Decode' accepted overlong UTF-8 and UTF-16 surrogates, and
  crashed through 'chr' on code points past U+10FFFF instead of
  refusing. The decoder now range-checks every code point before
  'chr' (2-byte >= U+0080, 3-byte >= U+0800 and non-surrogate,
  4-byte in [U+10000, U+10FFFF]).
* 'MachChar' thawed through a bare @chr <$> getInt@, crashing on
  negative, surrogate, and oversized code points. 'charFromAtom'
  range-checks first and refuses as a plain 'Left'.
* Neither reader bounded nesting depth, and both readers recursed
  per sibling. 'maxTreeDepth' now refuses nesting past 1024 in both
  readers, and sibling loops ('getN', 'parseListTail') run on strict
  tail accumulators, so wide flat lists stay stack-constant.
* Numeric atoms accepted any 'reads' spelling (hex, octal, leading
  zeros). 'getInt'/'getInteger'/'getDouble' now require the exact
  canonical 'show' spelling the encoders emit.
* 'quoteAtom' emitted a raw carriage return inside quoted atoms,
  which text pipelines can mangle; '\\r' is now escaped and parsed
  back symmetrically.
* 'decodeBinary' hard-coded a 4-byte magic while 'encodeBinary'
  accepts any length. The reader now derives the header length from
  the expected magic; the four phase magics stay 4 bytes, so every
  existing frozen byte stream is unchanged.

See Note [W292 Fail-Closed DualWire Reader].
-}
