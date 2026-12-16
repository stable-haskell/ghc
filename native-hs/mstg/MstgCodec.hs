-- SPDX-License-Identifier: Apache-2.0
-- | Lossless dual wire projections for 'MstgModule':
--
-- * @.bmstg@: compact deterministic tagged binary framing
--   (@BMSTG\x03\x00\x00@ magic, version check, bounds-checked decoding).
-- * @.mstg@: canonical deterministic S-expression text (UTF-8,
--   human-readable and @creduce@-friendly).
--
-- CI invariant (a): @thawBinary (freezeBinary m) == Right m@,
-- @thawText (freezeText m) == Right m@, and @freezeBinary@ is deterministic.
module MstgCodec
  ( freezeBinary
  , thawBinary
  , roundTripBinaryBytes
  , freezeText
  , thawText
  , roundTripTextBytes
  , thawAny
  , thawAnyLossless
  , maxThawBytes
  , binaryMagic
  , stringToUtf8
  , utf8ToString
  ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Char (chr, ord)
import Data.Word (Word8, Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Jstg.Json (JVal (..))
import MstgAst
import MstgTotal (hexDigitChar)

-- | Strict left fold over finite lists (total): the INV-QUAL-004
-- replacement for lazy left folds and the banned bare-qualified
-- spelling. Identical values on every input; the accumulator is
-- forced at each step so no thunks accumulate.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : xs) = let acc2 = f acc x in acc2 `seq` go acc2 xs

-- | Binary framing magic: @BMSTG@ + major @3@ + two zero bytes.
binaryMagic :: BS.ByteString
binaryMagic = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00]

-- Binary encoding (single-pass 'BB.Builder'; decoded via explicit cursor).
--
-- Every @put@ fragment renders once into the shared builder: the old
-- @[Word8]@ version re-copied the left prefix at every @(++)@, which is
-- quadratic in the module size.

putU64 :: Word64 -> BB.Builder
putU64 n
  | n < 128 = BB.word8 (fromIntegral n)
  | otherwise = BB.word8 (fromIntegral ((n .&. 0x7F) .|. 0x80)) <> putU64 (n `shiftR` 7)

putLen :: Int -> BB.Builder
putLen = putU64 . fromIntegral

-- | Unbounded integers: sign byte followed by big-endian magnitude bytes
-- with a ULEB length prefix.
putInteger :: Integer -> BB.Builder
putInteger n =
  let (sign, mag) = if n < 0 then (1 :: Word8, 0 - n) else (0, n)
   in BB.word8 sign <> putU64 (fromIntegral (magLen mag)) <> magBytes mag
  where
    magLen :: Integer -> Int
    magLen 0 = 0
    magLen m = 1 + magLen (m `shiftR` 8)
    magBytes 0 = mempty
    magBytes m = magBytes (m `shiftR` 8) <> BB.word8 (fromIntegral (m .&. 0xFF))

putInt :: Int -> BB.Builder
putInt = putInteger . toInteger

putString :: String -> BB.Builder
putString text =
  let bs = stringToUtf8 text
   in putLen (BS.length bs) <> BB.byteString bs

utf8Char :: Char -> BB.Builder
utf8Char c =
  let n = ord c
   in if n < 0x80
        then BB.word8 (fromIntegral n)
        else
          if n < 0x800
            then BB.word8 (fromIntegral (0xC0 .|. (n `shiftR` 6))) <> contB n
            else
              if n < 0x10000
                then BB.word8 (fromIntegral (0xE0 .|. (n `shiftR` 12))) <> contB (n `shiftR` 6) <> contB n
                else BB.word8 (fromIntegral (0xF0 .|. (n `shiftR` 18))) <> contB (n `shiftR` 12) <> contB (n `shiftR` 6) <> contB n
  where
    contB n = BB.word8 (fromIntegral (0x80 .|. (n .&. 0x3F)))

putBool :: Bool -> BB.Builder
putBool True = BB.word8 1
putBool False = BB.word8 0

putMaybe :: (a -> BB.Builder) -> Maybe a -> BB.Builder
putMaybe _ Nothing = BB.word8 0
putMaybe put (Just x) = BB.word8 1 <> put x

putList :: (a -> BB.Builder) -> [a] -> BB.Builder
putList put xs = putLen (length xs) <> foldMap put xs

putPair :: (a -> BB.Builder) -> (b -> BB.Builder) -> (a, b) -> BB.Builder
putPair putA putB (a, b) = putA a <> putB b

putTag :: Word8 -> BB.Builder
putTag = BB.word8

putIdent :: MstgIdent -> BB.Builder
putIdent ident =
  putMaybe putString (miUnit ident)
    <> putMaybe putString (miModule ident)
    <> putString (miNamespace ident)
    <> putString (miName ident)
    <> putMaybe putString (miParent ident)
    <> putMaybe putInteger (miOrdinal ident)

putRep :: MstgRep -> BB.Builder
putRep = putString . repSpelling

putBinder :: MstgBinder -> BB.Builder
putBinder binder =
  putIdent (binderIdent binder)
    <> putList putRep (binderReps binder)
    <> putMaybe putBool (binderExported binder)

putLit :: MstgLit -> BB.Builder
putLit lit = case lit of
  NumberLit typ text -> putTag 0 <> putString typ <> putString text
  CharLit text -> putTag 1 <> putString text
  StringLit bytes -> putTag 2 <> putString bytes
  NullAddrLit -> putTag 3
  FloatBits bits -> putTag 4 <> putString bits
  DoubleBits bits -> putTag 5 <> putString bits
  RubbishLit reps -> putTag 6 <> putList putRep reps
  LabelLit name what -> putTag 7 <> putString name <> putString what

putOp :: MstgOp -> BB.Builder
putOp op = case op of
  MPrimOp name -> putTag 0 <> putString name
  MPrimCall label unit -> putTag 1 <> putString label <> putString unit
  MForeignDynamic conv safety -> putTag 2 <> putString conv <> putString safety
  MForeignStatic conv safety label isFunc -> putTag 3 <> putString conv <> putString safety <> putString label <> putBool isFunc

putArg :: MstgArg -> BB.Builder
putArg arg = case arg of
  MVarArg ident -> putTag 0 <> putIdent ident
  MLitArg lit -> putTag 1 <> putLit lit

putAltType :: MstgAltType -> BB.Builder
putAltType altType = case altType of
  MPolyAlt -> putTag 0
  MMultiAlt arity -> putTag 1 <> putInteger arity
  MAlgAlt tycon -> putTag 2 <> putIdent tycon
  MPrimAlt rep -> putTag 3 <> putRep rep

putAltCon :: MstgAltCon -> BB.Builder
putAltCon altCon = case altCon of
  MDefaultAlt -> putTag 0
  MDataAlt con -> putTag 1 <> putIdent con
  MLitAlt lit -> putTag 2 <> putLit lit

putAlt :: MstgAlt -> BB.Builder
putAlt (MstgAlt con binders rhs) = putAltCon con <> putList putBinder binders <> putExpr rhs

putPubMode :: PubMode -> BB.Builder
putPubMode mode = putTag (case mode of
  InitPlain -> 0
  PublishConRef -> 1
  PublishSharedRelease -> 2)

putExpr :: MstgExpr -> BB.Builder
putExpr expr = case expr of
  MApp fun args -> putTag 0 <> putIdent fun <> putList putArg args
  MVar ident -> putTag 1 <> putIdent ident
  MLit lit -> putTag 2 <> putLit lit
  MCon con args -> putTag 3 <> putIdent con <> putList putArg args
  MOp op args reps tycon ->
    putTag 4 <> putOp op <> putList putArg args <> putList putRep reps <> putMaybe putIdent tycon
  MCase scrut binder altType alts ->
    putTag 5 <> putExpr scrut <> putBinder binder <> putAltType altType <> putList putAlt alts
  MLet rec binds body -> putTag 6 <> putBool rec <> putList putBind binds <> putExpr body
  MLetNoEscape rec binds body ->
    putTag 7 <> putBool rec <> putList putBind binds <> putExpr body
  MTick tick body -> putTag 8 <> putString tick <> putExpr body
  MDirectCall fun args reps -> putTag 9 <> putIdent fun <> putList putArg args <> putList putRep reps
  MPureRecCall fun args depth reps ->
    putTag 10 <> putIdent fun <> putList putArg args <> putInt depth <> putList putRep reps
  MUnboxedReturn con args -> putTag 11 <> putIdent con <> putList putArg args
  MAllocCon mode con args -> putTag 12 <> putPubMode mode <> putIdent con <> putList putArg args
  MAllocSelector field con scrut ->
    putTag 13 <> putInt field <> putIdent con <> putArg scrut
  MSpeculativeEval budget fast fallback ->
    putTag 14 <> putInt budget <> putExpr fast <> putExpr fallback
  MRegionVirtualCon con args -> putTag 15 <> putIdent con <> putList putArg args
  MTmcLoop hole input nil cons elemFn tailFn ->
    putTag 16 <> putBinder hole <> putArg input <> putExpr nil
      <> putIdent cons <> putIdent elemFn <> putIdent tailFn
  MManagedSlice owner off len ->
    putTag 17 <> putArg owner <> putArg off <> putArg len
  MSimdCountedLoop width idx bound body ->
    putTag 18 <> putInt width <> putBinder idx <> putArg bound <> putExpr body
  MMakeHaskellWeak key val fin ->
    putTag 19 <> putArg key <> putArg val <> putMaybe putArg fin
  MChargeBytes n body -> putTag 20 <> putInteger n <> putExpr body

putRhs :: MstgRhs -> BB.Builder
putRhs rhs = case rhs of
  MClosure update ccs free args body typeReps deadEnd ->
    putTag 0 <> putString update <> putString ccs <> putList putIdent free
      <> putList putBinder args <> putExpr body <> putMaybe (putList putRep) typeReps <> putMaybe putBool deadEnd
  MConRhs ccs con args ticks ->
    putTag 1 <> putString ccs <> putIdent con <> putList putArg args <> putMaybe (putList putString) ticks
  MThunk body -> putTag 2 <> putExpr body
  MSingleEntry body -> putTag 3 <> putExpr body
  MSelector field con scrut -> putTag 4 <> putInt field <> putIdent con <> putArg scrut

putBind :: MstgBind -> BB.Builder
putBind (MstgBind binder rhs) = putBinder binder <> putRhs rhs

putItem :: MstgItem -> BB.Builder
putItem item = case item of
  MBindGroup rec binds -> putTag 0 <> putBool rec <> putList putBind binds
  MStringItem binder bytes -> putTag 1 <> putBinder binder <> putString bytes

putLayout :: MstgConLayout -> BB.Builder
putLayout layout = case layout of
  FieldReps reps -> putTag 0 <> putList putRep reps
  UnboxedLayout kind -> putTag 1 <> putString kind

putDataCon :: MstgDataCon -> BB.Builder
putDataCon (MstgDataCon con tycon tag arity layout) =
  putIdent con <> putIdent tycon <> putInteger tag <> putInteger arity <> putLayout layout

putTyCon :: MstgTyCon -> BB.Builder
putTyCon (MstgTyCon tycon ctors) =
  putIdent tycon <> putList (putPair putIdent putInteger) ctors

putExternal :: MstgExternal -> BB.Builder
putExternal (MstgExternal ident arity lf details reps deadEnd) =
  putIdent ident <> putInteger arity <> putString lf <> putString details
    <> putMaybe (putList putRep) reps <> putMaybe putBool deadEnd

putJVal :: JVal -> BB.Builder
putJVal val = case val of
  JNull -> putTag 0
  JBool False -> putTag 1
  JBool True -> putTag 2
  JNum text -> putTag 3 <> putString text
  JStr text -> putTag 4 <> putString text
  JArr vals -> putTag 5 <> putList putJVal vals
  JObj fields -> putTag 6 <> putList (putPair putString putJVal) fields

putModule :: MstgModule -> BB.Builder
putModule mm =
  putString (mstgUnit mm)
    <> putString (mstgName mm)
    <> putString (mstgTarget mm)
    <> putString (mstgJstgVersion mm)
    <> putList (putPair putString putJVal) (mstgHeader mm)
    <> putList (putPair putString putString) (mstgAdvisory mm)
    <> putList putDataCon (mstgDataCons mm)
    <> putList putTyCon (mstgTyCons mm)
    <> putList putExternal (mstgExternals mm)
    <> putList putItem (mstgItems mm)

-- | Deterministic binary freeze: magic and module render once into
-- a single builder (no unpack\/repack of the magic prefix).
freezeBinary :: MstgModule -> BS.ByteString
freezeBinary mm =
  BL.toStrict (BB.toLazyByteString (BB.byteString binaryMagic <> putModule mm))

-- | Strict UTF-8 packing shared by the text codecs and pipe tools.
-- Single-pass builder fold: no intermediate @[Word8]@ list.
stringToUtf8 :: String -> BS.ByteString
stringToUtf8 = BL.toStrict . BB.toLazyByteString . foldMap utf8Char

-- | Strict UTF-8 unpacking shared by the text codecs and pipe tools.
utf8ToString :: BS.ByteString -> Either String String
utf8ToString = utf8Decode . BS.unpack

-- Binary decoding (explicit cursor, bounds-checked).
--
-- Note [W180 bounded BMSTG decode]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The thaw path must decide every input fail-closed: corrupt frames are
-- 'Left', never a crash, a hang, or a silent wrap. Three bounds close
-- the gaps a bounds-checked cursor alone leaves open:
--
-- * canonical ULEB128 ('getU64'): the old decoder recursed once per
--   continuation byte with no length cap, so an 11-byte (or longer)
--   length prefix decoded to a silently wrapped 'Word64' and was
--   accepted. 'BMSTG' lengths are frozen by 'putU64', which always
--   emits the minimal encoding, so the thaw side now enforces it:
--   at most 10 bytes (all a 'Word64' ever needs), minimal encoding
--   (a multi-byte form must carry a value that needs it), and
--   'Word64' range. Overlong or out-of-range prefixes are corrupt
--   frames and refuse with a ULEB128 needle. 'getLen' and
--   'getInteger' ride on 'getU64', so every length in the frame is
--   canonical.
-- * nesting budget ('withDepth', 'maxFrameDepth'): expression, RHS,
--   alternative and JSON-header nesting ('getExpr', 'getRhs',
--   'getAlt', 'getJVal') is the only decoder recursion that is not
--   a tail-called list loop, so crafted self-nested frames (the
--   binary analogue of a cycle: 'BMSTG' has no back-references, so a
--   cycle cannot be expressed, only deep nesting) grew the stack
--   without bound. Each of the four node-group getters runs under
--   'withDepth', which refuses past 'maxFrameDepth' (4096, mirroring
--   'Jstg.Json.maxDepth' on the JSON front door; corpus census peaks
--   at depth 52 over the 130 committed corpus documents, leaving ~79x
--   headroom, and the w180 triad pins admission at depth 100 and
--   refusal at depth 5000)
--   and restores the entry depth on exit, so sequential siblings
--   share no budget. List iterations ('getList', 'takeBytes') stay
--   tail-recursive loops and need no budget.
-- * tail-recursive UTF-8 ('utf8Decode'): the old decoder built each
--   string with one stack frame per character, so a single hostile
--   multi-megabyte string exhausted the stack. The rewrite carries
--   an accumulator and restores order with one 'reverse', deciding
--   the same verdicts byte-for-byte (pinned by corpus round-trips
--   and the w180 triad's astral/overlong/truncated vectors).
--
-- Reachable behaviour is unchanged: 'freezeBinary' emits minimal
-- ULEB128 and corpus nesting stays orders of magnitude below the
-- cap, so 'thawBinary (freezeBinary m) == Right m' still holds for
-- every module the bridge produces (pinned by the round-trip
-- suites). See Note [W180 unified JSTG/MSTG binary contract gate]
-- in 'JstgTypecheck' for the front-door gate built on this decoder.
data Cursor = Cursor BS.ByteString Int Int

-- | Maximum node-group nesting admitted by the binary thaw path
-- (see Note [W180 bounded BMSTG decode]).
maxFrameDepth :: Int
maxFrameDepth = 4096

-- | Run one node-group decode under the nesting budget. The budget
-- counts depth along a single root-to-leaf path: the entry depth is
-- restored on exit, so sequential siblings never accumulate it.
withDepth :: (Cursor -> Either String (a, Cursor)) -> Cursor -> Either String (a, Cursor)
withDepth decode (Cursor bytes pos depth)
  | depth >= maxFrameDepth = Left "BMSTG frame nesting too deep"
  | otherwise = case decode (Cursor bytes pos (depth + 1)) of
      Left err -> Left err
      Right (val, Cursor bytes2 pos2 _) -> Right (val, Cursor bytes2 pos2 depth)

takeByte :: Cursor -> Either String (Word8, Cursor)
takeByte (Cursor bytes pos depth)
  | pos < BS.length bytes = Right (BS.index bytes pos, Cursor bytes (pos + 1) depth)
  | otherwise = Left "truncated .bmstg input"

takeBytes :: Int -> Cursor -> Either String ([Word8], Cursor)
takeBytes n cursor
  | n < 0 = Left "negative .bmstg length"
  | otherwise = go n cursor []
  where
    go 0 cur acc = Right (reverse acc, cur)
    go k cur acc = do
      (byte, cur2) <- takeByte cur
      go (k - 1) cur2 (byte : acc)

getU64 :: Cursor -> Either String (Word64, Cursor)
getU64 cursor = go 0 0 cursor
  where
    -- Little-endian 7-bit groups accumulated in 'Integer' (no silent
    -- 'Word64' wrap); 'count' is the number of groups read so far.
    -- See Note [W180 bounded BMSTG decode].
    go :: Integer -> Int -> Cursor -> Either String (Word64, Cursor)
    go acc count cur = do
      (byte, cur2) <- takeByte cur
      if byte < 128
        then finish acc count byte cur2
        else
          if count + 1 >= 10
            then Left "non-canonical ULEB128 length in .bmstg"
            else go (acc .|. (toInteger (byte .&. 0x7F) `shiftL` (7 * count))) (count + 1) cur2
    finish :: Integer -> Int -> Word8 -> Cursor -> Either String (Word64, Cursor)
    finish acc count byte cur2
      | width > 1 && value < 2 ^ (7 * (width - 1)) = Left "non-canonical ULEB128 length in .bmstg"
      | value > toInteger (maxBound :: Word64) = Left ".bmstg ULEB128 length exceeds Word64"
      | otherwise = Right (fromIntegral value, cur2)
      where
        value = acc .|. (toInteger byte `shiftL` (7 * count))
        width = count + 1

getLen :: Cursor -> Either String (Int, Cursor)
getLen cursor = do
  (n, cursor2) <- getU64 cursor
  if n > fromIntegral (maxBound :: Int)
    then Left ".bmstg length exceeds host Int"
    else Right (fromIntegral n, cursor2)

getInteger :: Cursor -> Either String (Integer, Cursor)
getInteger cursor = do
  (sign, cursor2) <- takeByte cursor
  if sign > 1
    then Left "invalid .bmstg integer sign"
    else do
      (len, cursor3) <- getU64 cursor2
      -- Bound the Word64 length before the Int cast (w294-g01): a
      -- hostile length past 'maxBound :: Int' previously wrapped
      -- through 'fromIntegral' into a misleading negative-length
      -- refusal (or, on a narrower host Int, a truncated take). The
      -- frame is refused on the claimed length alone, mirroring
      -- 'getLen', before any byte is consumed.
      if len > fromIntegral (maxBound :: Int)
        then Left ".bmstg integer length exceeds host Int"
        else do
          (bytes, cursor4) <- takeBytes (fromIntegral len) cursor3
          -- Canonical magnitude (w309): 'putInteger' emits the minimal
          -- big-endian magnitude (zero is the empty magnitude, sign 0),
          -- so a leading zero byte or a negative zero is a non-canonical
          -- frame, mirroring the text door's 'scanNumber' refusal of
          -- @-0@ and leading zeros. Previously both spellings thawed
          -- successfully and only the lossless re-freeze door noticed.
          case bytes of
            [] | sign == 1 -> Left "non-canonical .bmstg integer (negative zero)"
            (0 : _) -> Left "non-canonical .bmstg integer magnitude (leading zero)"
            _ -> do
              let mag = strictLeft (\acc byte -> (acc `shiftL` 8) .|. fromIntegral byte) 0 bytes
              Right (if sign == 1 then 0 - mag else mag, cursor4)

getInt :: Cursor -> Either String (Int, Cursor)
getInt cursor = do
  (n, cursor2) <- getInteger cursor
  if n < toInteger (minBound :: Int) || n > toInteger (maxBound :: Int)
    then Left ".bmstg Int out of host range"
    else Right (fromInteger n, cursor2)

getStr :: Cursor -> Either String (String, Cursor)
getStr cursor = do
  (len, cursor2) <- getLen cursor
  (bytes, cursor3) <- takeBytes len cursor2
  case utf8Decode bytes of
    Left err -> Left err
    Right text -> Right (text, cursor3)

utf8Decode :: [Word8] -> Either String String
utf8Decode input = fmap reverse (go input [])
  where
    -- Tail-recursive accumulator walk (constant stack): the decoded
    -- prefix grows in reverse and is restored once at the end, so a
    -- hostile multi-megabyte string cannot exhaust the stack.
    -- Verdicts and needles are byte-for-byte the old ones.
    -- See Note [W180 bounded BMSTG decode].
    go :: [Word8] -> [Char] -> Either String [Char]
    go [] acc = Right acc
    go (byte : rest) acc
      | byte < 0x80 = go rest (chr (fromIntegral byte) : acc)
      | byte .&. 0xE0 == 0xC0 = two byte rest acc
      | byte .&. 0xF0 == 0xE0 = three byte rest acc
      | byte .&. 0xF8 == 0xF0 = four byte rest acc
      | otherwise = Left "invalid UTF-8 lead byte in .bmstg"
    cont :: String -> [Word8] -> Either String (Int, [Word8])
    cont want contInput = case contInput of
      (c : more) | c .&. 0xC0 == 0x80 -> Right (fromIntegral (c .&. 0x3F), more)
      _ -> Left ("invalid UTF-8 continuation in .bmstg, want: " ++ want)
    two byte0 twoInput acc = do
      (c1, more) <- cont "2-byte" twoInput
      let n = (fromIntegral (byte0 .&. 0x1F) `shiftL` 6) .|. c1 :: Int
      if n < 0x80
        then Left "overlong UTF-8 sequence in .bmstg"
        else go more (chr n : acc)
    three byte0 threeInput acc = do
      (c1, more1) <- cont "3-byte-1" threeInput
      (c2, more2) <- cont "3-byte-2" more1
      let n = (fromIntegral (byte0 .&. 0x0F) `shiftL` 12) .|. (c1 `shiftL` 6) .|. c2 :: Int
      if n < 0x800 || (n >= 0xD800 && n <= 0xDFFF)
        then Left "invalid UTF-8 3-byte sequence in .bmstg"
        else go more2 (chr n : acc)
    four byte0 fourInput acc = do
      (c1, more1) <- cont "4-byte-1" fourInput
      (c2, more2) <- cont "4-byte-2" more1
      (c3, more3) <- cont "4-byte-3" more2
      let n = (fromIntegral (byte0 .&. 0x07) `shiftL` 18) .|. (c1 `shiftL` 12) .|. (c2 `shiftL` 6) .|. c3 :: Int
      if n < 0x10000 || n > 0x10FFFF
        then Left "invalid UTF-8 4-byte sequence in .bmstg"
        else go more3 (chr n : acc)

getBool :: Cursor -> Either String (Bool, Cursor)
getBool cursor = do
  (byte, cursor2) <- takeByte cursor
  case byte of
    0 -> Right (False, cursor2)
    1 -> Right (True, cursor2)
    _ -> Left "invalid .bmstg boolean"

getMaybe :: (Cursor -> Either String (a, Cursor)) -> Cursor -> Either String (Maybe a, Cursor)
getMaybe get cursor = do
  (byte, cursor2) <- takeByte cursor
  case byte of
    0 -> Right (Nothing, cursor2)
    1 -> do
      (x, cursor3) <- get cursor2
      Right (Just x, cursor3)
    _ -> Left "invalid .bmstg Maybe tag"

getList :: (Cursor -> Either String (a, Cursor)) -> Cursor -> Either String ([a], Cursor)
getList get cursor = do
  (len, cursor2) <- getLen cursor
  go len cursor2 []
  where
    go 0 cur acc = Right (reverse acc, cur)
    go k cur acc = do
      (x, cur2) <- get cur
      go (k - 1) cur2 (x : acc)

getPair :: (Cursor -> Either String (a, Cursor)) -> (Cursor -> Either String (b, Cursor)) -> Cursor -> Either String ((a, b), Cursor)
getPair getA getB cursor = do
  (a, cursor2) <- getA cursor
  (b, cursor3) <- getB cursor2
  Right ((a, b), cursor3)



getIdent :: Cursor -> Either String (MstgIdent, Cursor)
getIdent cursor = do
  (unit, c1) <- getMaybe getStr cursor
  (modName, c2) <- getMaybe getStr c1
  (ns, c3) <- getStr c2
  (name, c4) <- getStr c3
  (parent, c5) <- getMaybe getStr c4
  (ordNum, c6) <- getMaybe getInteger c5
  Right (MstgIdent unit modName ns name parent ordNum, c6)

getRep :: Cursor -> Either String (MstgRep, Cursor)
getRep cursor = do
  (text, cursor2) <- getStr cursor
  Right (MstgRep text, cursor2)

getBinder :: Cursor -> Either String (MstgBinder, Cursor)
getBinder cursor = do
  (ident, c1) <- getIdent cursor
  (reps, c2) <- getList getRep c1
  (exported, c3) <- getMaybe getBool c2
  Right (MstgBinder ident reps exported, c3)

getLit :: Cursor -> Either String (MstgLit, Cursor)
getLit cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> do
      (typ, c2) <- getStr c1
      (text, c3) <- getStr c2
      Right (NumberLit typ text, c3)
    1 -> do
      (text, c2) <- getStr c1
      Right (CharLit text, c2)
    2 -> do
      (bytes, c2) <- getStr c1
      Right (StringLit bytes, c2)
    3 -> Right (NullAddrLit, c1)
    4 -> do
      (bits, c2) <- getStr c1
      Right (FloatBits bits, c2)
    5 -> do
      (bits, c2) <- getStr c1
      Right (DoubleBits bits, c2)
    6 -> do
      (reps, c2) <- getList getRep c1
      Right (RubbishLit reps, c2)
    7 -> do
      (name, c2) <- getStr c1
      (what, c3) <- getStr c2
      Right (LabelLit name what, c3)
    _ -> Left ("unknown .bmstg literal tag: " ++ show tag)

getOp :: Cursor -> Either String (MstgOp, Cursor)
getOp cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> do
      (name, c2) <- getStr c1
      Right (MPrimOp name, c2)
    1 -> do
      (label, c2) <- getStr c1
      (unit, c3) <- getStr c2
      Right (MPrimCall label unit, c3)
    2 -> do
      (conv, c2) <- getStr c1
      (safety, c3) <- getStr c2
      Right (MForeignDynamic conv safety, c3)
    3 -> do
      (conv, c2) <- getStr c1
      (safety, c3) <- getStr c2
      (label, c4) <- getStr c3
      (isFunc, c5) <- getBool c4
      Right (MForeignStatic conv safety label isFunc, c5)
    _ -> Left ("unknown .bmstg operation tag: " ++ show tag)

getArg :: Cursor -> Either String (MstgArg, Cursor)
getArg cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> do
      (ident, c2) <- getIdent c1
      Right (MVarArg ident, c2)
    1 -> do
      (lit, c2) <- getLit c1
      Right (MLitArg lit, c2)
    _ -> Left ("unknown .bmstg argument tag: " ++ show tag)

getAltType :: Cursor -> Either String (MstgAltType, Cursor)
getAltType cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> Right (MPolyAlt, c1)
    1 -> do
      (arity, c2) <- getInteger c1
      Right (MMultiAlt arity, c2)
    2 -> do
      (tycon, c2) <- getIdent c1
      Right (MAlgAlt tycon, c2)
    3 -> do
      (rep, c2) <- getRep c1
      Right (MPrimAlt rep, c2)
    _ -> Left ("unknown .bmstg alt-type tag: " ++ show tag)

getAltCon :: Cursor -> Either String (MstgAltCon, Cursor)
getAltCon cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> Right (MDefaultAlt, c1)
    1 -> do
      (con, c2) <- getIdent c1
      Right (MDataAlt con, c2)
    2 -> do
      (lit, c2) <- getLit c1
      Right (MLitAlt lit, c2)
    _ -> Left ("unknown .bmstg alt-con tag: " ++ show tag)

getAlt :: Cursor -> Either String (MstgAlt, Cursor)
getAlt cursor = withDepth getAltBody cursor

getAltBody :: Cursor -> Either String (MstgAlt, Cursor)
getAltBody cursor = do
  (con, c1) <- getAltCon cursor
  (binders, c2) <- getList getBinder c1
  (rhs, c3) <- getExpr c2
  Right (MstgAlt con binders rhs, c3)

getPubMode :: Cursor -> Either String (PubMode, Cursor)
getPubMode cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> Right (InitPlain, c1)
    1 -> Right (PublishConRef, c1)
    2 -> Right (PublishSharedRelease, c1)
    _ -> Left ("unknown .bmstg publication tag: " ++ show tag)

getExpr :: Cursor -> Either String (MstgExpr, Cursor)
getExpr cursor = withDepth getExprBody cursor

getExprBody :: Cursor -> Either String (MstgExpr, Cursor)
getExprBody cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> do
      (fun, c2) <- getIdent c1
      (args, c3) <- getList getArg c2
      Right (MApp fun args, c3)
    1 -> do
      (ident, c2) <- getIdent c1
      Right (MVar ident, c2)
    2 -> do
      (lit, c2) <- getLit c1
      Right (MLit lit, c2)
    3 -> do
      (con, c2) <- getIdent c1
      (args, c3) <- getList getArg c2
      Right (MCon con args, c3)
    4 -> do
      (op, c2) <- getOp c1
      (args, c3) <- getList getArg c2
      (reps, c4) <- getList getRep c3
      (tycon, c5) <- getMaybe getIdent c4
      Right (MOp op args reps tycon, c5)
    5 -> do
      (scrut, c2) <- getExpr c1
      (binder, c3) <- getBinder c2
      (altType, c4) <- getAltType c3
      (alts, c5) <- getList getAlt c4
      Right (MCase scrut binder altType alts, c5)
    6 -> do
      (rec, c2) <- getBool c1
      (binds, c3) <- getList getBind c2
      (body, c4) <- getExpr c3
      Right (MLet rec binds body, c4)
    7 -> do
      (rec, c2) <- getBool c1
      (binds, c3) <- getList getBind c2
      (body, c4) <- getExpr c3
      Right (MLetNoEscape rec binds body, c4)
    8 -> do
      (tick, c2) <- getStr c1
      (body, c3) <- getExpr c2
      Right (MTick tick body, c3)
    9 -> do
      (fun, c2) <- getIdent c1
      (args, c3) <- getList getArg c2
      (reps, c4) <- getList getRep c3
      Right (MDirectCall fun args reps, c4)
    10 -> do
      (fun, c2) <- getIdent c1
      (args, c3) <- getList getArg c2
      (depth, c4) <- getInt c3
      (reps, c5) <- getList getRep c4
      Right (MPureRecCall fun args depth reps, c5)
    11 -> do
      (con, c2) <- getIdent c1
      (args, c3) <- getList getArg c2
      Right (MUnboxedReturn con args, c3)
    12 -> do
      (mode, c2) <- getPubMode c1
      (con, c3) <- getIdent c2
      (args, c4) <- getList getArg c3
      Right (MAllocCon mode con args, c4)
    13 -> do
      (field, c2) <- getInt c1
      (con, c3) <- getIdent c2
      (scrut, c4) <- getArg c3
      Right (MAllocSelector field con scrut, c4)
    14 -> do
      (budget, c2) <- getInt c1
      (fast, c3) <- getExpr c2
      (fallback, c4) <- getExpr c3
      Right (MSpeculativeEval budget fast fallback, c4)
    15 -> do
      (con, c2) <- getIdent c1
      (args, c3) <- getList getArg c2
      Right (MRegionVirtualCon con args, c3)
    16 -> do
      (hole, c2) <- getBinder c1
      (input, c3) <- getArg c2
      (nil, c4) <- getExpr c3
      (cons, c5) <- getIdent c4
      (elemFn, c6) <- getIdent c5
      (tailFn, c7) <- getIdent c6
      Right (MTmcLoop hole input nil cons elemFn tailFn, c7)
    17 -> do
      (owner, c2) <- getArg c1
      (off, c3) <- getArg c2
      (len, c4) <- getArg c3
      Right (MManagedSlice owner off len, c4)
    18 -> do
      (width, c2) <- getInt c1
      (idx, c3) <- getBinder c2
      (bound, c4) <- getArg c3
      (body, c5) <- getExpr c4
      Right (MSimdCountedLoop width idx bound body, c5)
    19 -> do
      (key, c2) <- getArg c1
      (val, c3) <- getArg c2
      (fin, c4) <- getMaybe getArg c3
      Right (MMakeHaskellWeak key val fin, c4)
    20 -> do
      (n, c2) <- getInteger c1
      (body, c3) <- getExpr c2
      Right (MChargeBytes n body, c3)
    _ -> Left ("unknown .bmstg expression tag: " ++ show tag)

getRhs :: Cursor -> Either String (MstgRhs, Cursor)
getRhs cursor = withDepth getRhsBody cursor

getRhsBody :: Cursor -> Either String (MstgRhs, Cursor)
getRhsBody cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> do
      (update, c2) <- getStr c1
      (ccs, c3) <- getStr c2
      (free, c4) <- getList getIdent c3
      (args, c5) <- getList getBinder c4
      (body, c6) <- getExpr c5
      (typeReps, c7) <- getMaybe (getList getRep) c6
      (deadEnd, c8) <- getMaybe getBool c7
      Right (MClosure update ccs free args body typeReps deadEnd, c8)
    1 -> do
      (ccs, c2) <- getStr c1
      (con, c3) <- getIdent c2
      (args, c4) <- getList getArg c3
      (ticks, c5) <- getMaybe (getList getStr) c4
      Right (MConRhs ccs con args ticks, c5)
    2 -> do
      (body, c2) <- getExpr c1
      Right (MThunk body, c2)
    3 -> do
      (body, c2) <- getExpr c1
      Right (MSingleEntry body, c2)
    4 -> do
      (field, c2) <- getInt c1
      (con, c3) <- getIdent c2
      (scrut, c4) <- getArg c3
      Right (MSelector field con scrut, c4)
    _ -> Left ("unknown .bmstg rhs tag: " ++ show tag)

getBind :: Cursor -> Either String (MstgBind, Cursor)
getBind cursor = do
  (binder, c1) <- getBinder cursor
  (rhs, c2) <- getRhs c1
  Right (MstgBind binder rhs, c2)

getItem :: Cursor -> Either String (MstgItem, Cursor)
getItem cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> do
      (rec, c2) <- getBool c1
      (binds, c3) <- getList getBind c2
      Right (MBindGroup rec binds, c3)
    1 -> do
      (binder, c2) <- getBinder c1
      (bytes, c3) <- getStr c2
      Right (MStringItem binder bytes, c3)
    _ -> Left ("unknown .bmstg item tag: " ++ show tag)

getLayout :: Cursor -> Either String (MstgConLayout, Cursor)
getLayout cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> do
      (reps, c2) <- getList getRep c1
      Right (FieldReps reps, c2)
    1 -> do
      (kind, c2) <- getStr c1
      Right (UnboxedLayout kind, c2)
    _ -> Left ("unknown .bmstg layout tag: " ++ show tag)

getDataCon :: Cursor -> Either String (MstgDataCon, Cursor)
getDataCon cursor = do
  (con, c1) <- getIdent cursor
  (tycon, c2) <- getIdent c1
  (tag, c3) <- getInteger c2
  (arity, c4) <- getInteger c3
  (layout, c5) <- getLayout c4
  Right (MstgDataCon con tycon tag arity layout, c5)

getTyCon :: Cursor -> Either String (MstgTyCon, Cursor)
getTyCon cursor = do
  (tycon, c1) <- getIdent cursor
  (ctors, c2) <- getList (getPair getIdent getInteger) c1
  Right (MstgTyCon tycon ctors, c2)

getExternal :: Cursor -> Either String (MstgExternal, Cursor)
getExternal cursor = do
  (ident, c1) <- getIdent cursor
  (arity, c2) <- getInteger c1
  (lf, c3) <- getStr c2
  (details, c4) <- getStr c3
  (reps, c5) <- getMaybe (getList getRep) c4
  (deadEnd, c6) <- getMaybe getBool c5
  Right (MstgExternal ident arity lf details reps deadEnd, c6)

getJVal :: Cursor -> Either String (JVal, Cursor)
getJVal cursor = withDepth getJValBody cursor

getJValBody :: Cursor -> Either String (JVal, Cursor)
getJValBody cursor = do
  (tag, c1) <- takeByte cursor
  case tag of
    0 -> Right (JNull, c1)
    1 -> Right (JBool False, c1)
    2 -> Right (JBool True, c1)
    3 -> do
      (text, c2) <- getStr c1
      Right (JNum text, c2)
    4 -> do
      (text, c2) <- getStr c1
      Right (JStr text, c2)
    5 -> do
      (vals, c2) <- getList getJVal c1
      Right (JArr vals, c2)
    6 -> do
      (fields, c2) <- getList (getPair getStr getJVal) c1
      Right (JObj fields, c2)
    _ -> Left ("unknown .bmstg JSON tag: " ++ show tag)

getModule :: Cursor -> Either String (MstgModule, Cursor)
getModule cursor = do
  (unit, c1) <- getStr cursor
  (name, c2) <- getStr c1
  (target, c3) <- getStr c2
  (jstgVersion, c4) <- getStr c3
  (header, c5) <- getList (getPair getStr getJVal) c4
  (advisory, c6) <- getList (getPair getStr getStr) c5
  (datacons, c7) <- getList getDataCon c6
  (tycons, c8) <- getList getTyCon c7
  (externals, c9) <- getList getExternal c8
  (items, c10) <- getList getItem c9
  Right
    ( MstgModule unit name target jstgVersion header advisory datacons
        tycons externals items
    , c10
    )

-- | Hard input-size bound for one codec thaw (w294-g01; the same
-- 256 MiB the pipe front doors enforce, see
-- @UnifiedMstgPhasePipe.maxBmstgInputBytes@ and
-- @ResumableIrPipeMain.maxPipeInputBytes@). The bound lives in the
-- codec itself so every door built on 'thawBinary' \/ 'thawText'
-- refuses an oversized stream on its length alone, before the
-- cursor or the text tokenizer allocates in proportion to it --
-- previously only the pipe doors checked, and a direct codec
-- caller thawing an unbounded producer stream materialized the
-- whole input (a 256 MiB+ text frame unpacked to a multi-gigabyte
-- token list) before any refusal.
maxThawBytes :: Int
maxThawBytes = 268435456

-- | Refuse a stream past 'maxThawBytes' (pure in the length, so the
-- refusal itself allocates nothing).
thawLengthChecked :: BS.ByteString -> Either String ()
thawLengthChecked bytes
  | BS.length bytes > maxThawBytes =
      Left ("stream length " ++ show (BS.length bytes)
        ++ " exceeds bound " ++ show maxThawBytes)
  | otherwise = Right ()

-- | Bounds-checked binary thaw: magic + version check, then exactly one
-- module with no trailing bytes.
thawBinary :: BS.ByteString -> Either String MstgModule
thawBinary bytes
  | BS.length bytes > maxThawBytes =
      Left ("stream length " ++ show (BS.length bytes)
        ++ " exceeds bound " ++ show maxThawBytes)
  | BS.take (BS.length binaryMagic) bytes /= binaryMagic =
      Left (if BS.take 5 bytes == BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47]
              then "bad .bmstg magic/version (want BMSTG\\x03\\x00\\x00)"
              else "bad .bmstg magic")
  | otherwise = do
      (mm, Cursor _ pos _) <- getModule (Cursor bytes (BS.length binaryMagic) 0)
      if pos == BS.length bytes
        then Right mm
        else Left "trailing bytes after .bmstg module"

-- | Canonical binary round trip: thaw the bytes and re-freeze, demanding
-- byte identity with the input. A canonical @.bmstg@ frame satisfies this
-- exactly (minimal ULEB128 and no trailing bytes are enforced by
-- 'thawBinary'); anything else is refused with its thaw error or a
-- mismatch diagnostic. This is the idempotence leg of the resumable-IR
-- pipe contract: @freezeBinary (thawBinary b) == b@ for every accepted
-- stream, so @pipe1 | pipe2@ re-emits the single-shot bytes.
roundTripBinaryBytes :: BS.ByteString -> Either String MstgModule
roundTripBinaryBytes bytes = do
  mm <- thawBinary bytes
  if freezeBinary mm == bytes
    then Right mm
    else Left "round-trip: re-frozen .bmstg bytes differ from the input (not canonical)"

-- | Auto-detecting thaw for resumable-IR streams: a leading @BMSTG@
-- selects the binary codec (magic\/version, truncation, trailing bytes
-- and non-canonical lengths all fail closed in 'thawBinary'); anything
-- else is decoded as canonical @.mstg@ text ('thawText'). This is the
-- single re-entry door for @--from-mstg@ \/ @-@ pipe stages, so a stage
-- never needs to know which projection the previous stage emitted.
--
-- Dispatch is shared with the lossless door ('losslessBinaryLeg',
-- w291-g04): a truncated magic prefix (or the empty stream) also
-- selects the binary leg here, so the lenient and lossless doors
-- refuse such streams with the same binary magic diagnostic instead
-- of a misleading text-node error. Acceptance is unchanged: a magic
-- prefix was never a valid text stream (canonical text opens with
-- @(@), so no previously accepted stream changes leg.
thawAny :: BS.ByteString -> Either String MstgModule
thawAny bytes
  | losslessBinaryLeg bytes = thawBinary bytes
  | otherwise = thawText bytes

-- | Lossless auto-detecting thaw (w286-g09): both projections must
-- re-freeze byte-identically ('roundTripBinaryBytes' \/ 'roundTripTextBytes'),
-- so an accepted stream is exactly the canonical freeze of its module.
-- 'thawAny' stays the lenient door for transform stages that
-- explicitly normalize their input.
thawAnyLossless :: BS.ByteString -> Either String MstgModule
thawAnyLossless bytes
  | losslessBinaryLeg bytes = roundTripBinaryBytes bytes
  | otherwise = roundTripTextBytes bytes

-- | Does the lossless door take the binary leg for this stream?
-- A leading @BMSTG@ selects binary, and so does every nonempty or
-- empty proper prefix of 'binaryMagic' (w289-g10): a truncated pipe
-- header such as @BMST@ or an empty stream must refuse on the
-- binary door with the magic diagnostic, never fall through to the
-- text parser and misreport as a malformed @.mstg@ node. Canonical
-- text streams start with @(@, never with a magic prefix, so the
-- prefix clause cannot steal a text input. Total on all inputs.
losslessBinaryLeg :: BS.ByteString -> Bool
losslessBinaryLeg bytes =
  BS.take 5 bytes == BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47]
    || BS.take (BS.length bytes) binaryMagic == bytes

{-
Note [W289 lossless pipe re-entry]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The resumable pipe (@ghc | ghc | ghc@) re-enters through one
auto-detecting lossless door: whichever projection the previous
stage emitted, the next stage thaws it only when the stream is
exactly the canonical freeze of the thawed module
('freezeBinary' \/ 'freezeText' byte identity). Before w289-g10
the door dispatched solely on the five-byte @BMSTG@ prefix, so a
truncated header prefix (or an empty stream) fell into the lenient
text leg and was refused with a misleading text diagnostic, and
'UnifiedMstgPhasePipe.roundTripMstgBytes' accepted only the text
projection at all, breaking binary re-entry through the unified
phase pipe. Both doors now share 'thawAnyLossless': binary when
the stream opens with @BMSTG@ or is a (possibly empty) prefix of
the full magic, text otherwise, with canonical byte identity
demanded on either leg. Malformed framing still fails closed
with empty stdout at every pipe stage that consumes the stream.
Pinned by
@test_goal0037_w289_resumable_codec_pipe_triad.py@.
-}

-- Canonical S-expression text codec.

data SExp
  = SSym String
  | SStr String
  | SInt Integer
  | SLst [SExp]
  deriving (Eq, Show)

renderText :: MstgModule -> String
renderText mm = renderD 0 (encodeModule mm) "\n"

-- | Difference-list rendering: O(1) append per fragment instead of
-- re-copying the left prefix at every @(++)@ (quadratic in the module
-- size). Output bytes are unchanged.
renderD :: Int -> SExp -> ShowS
renderD depth node = case node of
  SSym name -> (name ++)
  SStr text -> quoteStrD text
  SInt n -> shows n
  SLst [] -> ("()" ++)
  SLst members@(first : rest)
    | all isAtom members -> ('(' :) . renderSeqD members . (')' :)
    | otherwise -> ('(' :) . renderD 0 first . renderRestD rest . (')' :)
  where
    isAtom (SLst _) = False
    isAtom _ = True
    indent n = replicate (2 * n) ' '
    renderSeqD [] = id
    renderSeqD [m] = renderD 0 m
    renderSeqD (m : ms) = renderD 0 m . (' ' :) . renderSeqD ms
    renderRestD = foldr (.) id . map (\m -> ('\n' :) . (indent (depth + 1) ++) . renderD (depth + 1) m)

quoteStrD :: String -> ShowS
quoteStrD text = ('"' :) . foldr (.) id (map escapeD text) . ('"' :)
  where
    escapeD '"' = ("\\\"" ++)
    escapeD '\\' = ("\\\\" ++)
    escapeD '\n' = ("\\n" ++)
    escapeD '\t' = ("\\t" ++)
    escapeD '\r' = ("\\r" ++)
    escapeD '\b' = ("\\b" ++)
    escapeD '\f' = ("\\f" ++)
    escapeD c
      | ord c >= 0x20 && ord c <= 0x7E = (c :)
      | ord c <= 0xFFFF = ("\\u" ++) . hex4D (ord c)
      | otherwise =
          let n = ord c - 0x10000
              hi = 0xD800 + (n `shiftR` 10)
              lo = 0xDC00 + (n .&. 0x3FF)
           in ("\\u" ++) . hex4D hi . ("\\u" ++) . hex4D lo
    hex4D n = ([hexDigit ((n `shiftR` k) .&. 0xF) | k <- [12, 8, 4, 0]] ++)
    -- See Note [Total indexing over guarded lists] in MstgTotal: the
    -- masked nibbles are provably 0..15; the fallback is unreachable.
    hexDigit d = case hexDigitChar d of
      Just c -> c
      Nothing -> '?'

encodeMaybe :: (a -> SExp) -> Maybe a -> SExp
encodeMaybe _ Nothing = SSym "-"
encodeMaybe encode (Just x) = encode x

encodeMaybeStr :: Maybe String -> SExp
encodeMaybeStr = encodeMaybe SStr

encodeBool :: Bool -> SExp
encodeBool True = SSym "t"
encodeBool False = SSym "f"

encodeTri :: Maybe Bool -> SExp
encodeTri Nothing = SSym "-"
encodeTri (Just True) = SSym "t"
encodeTri (Just False) = SSym "f"

encodeIdent :: MstgIdent -> SExp
encodeIdent ident =
  SLst
    [ SSym "ident"
    , encodeMaybeStr (miUnit ident)
    , encodeMaybeStr (miModule ident)
    , SStr (miNamespace ident)
    , SStr (miName ident)
    , encodeMaybeStr (miParent ident)
    , encodeMaybe SInt (miOrdinal ident)
    ]

encodeRep :: MstgRep -> SExp
encodeRep = SStr . repSpelling

encodeBinder :: MstgBinder -> SExp
encodeBinder binder =
  SLst
    [ SSym "binder"
    , encodeIdent (binderIdent binder)
    , SLst (SSym "reps" : map encodeRep (binderReps binder))
    , encodeTri (binderExported binder)
    ]

encodeLit :: MstgLit -> SExp
encodeLit lit = case lit of
  NumberLit typ text -> SLst [SSym "number", SStr typ, SStr text]
  CharLit text -> SLst [SSym "char", SStr text]
  StringLit bytes -> SLst [SSym "string", SStr bytes]
  NullAddrLit -> SLst [SSym "null-addr"]
  FloatBits bits -> SLst [SSym "float", SStr bits]
  DoubleBits bits -> SLst [SSym "double", SStr bits]
  RubbishLit reps -> SLst [SSym "rubbish", SLst (SSym "reps" : map encodeRep reps)]
  LabelLit name what -> SLst [SSym "label", SStr name, SStr what]

encodeOp :: MstgOp -> SExp
encodeOp op = case op of
  MPrimOp name -> SLst [SSym "primop", SStr name]
  MPrimCall label unit -> SLst [SSym "primcall", SStr label, SStr unit]
  MForeignDynamic conv safety -> SLst [SSym "foreign-dynamic", SStr conv, SStr safety]
  MForeignStatic conv safety label isFunc ->
    SLst [SSym "foreign-static", SStr conv, SStr safety, SStr label, encodeBool isFunc]

encodeArg :: MstgArg -> SExp
encodeArg arg = case arg of
  MVarArg ident -> SLst [SSym "var", encodeIdent ident]
  MLitArg lit -> SLst [SSym "lit", encodeLit lit]

encodeAltType :: MstgAltType -> SExp
encodeAltType altType = case altType of
  MPolyAlt -> SLst [SSym "poly"]
  MMultiAlt arity -> SLst [SSym "multi", SInt arity]
  MAlgAlt tycon -> SLst [SSym "alg", encodeIdent tycon]
  MPrimAlt rep -> SLst [SSym "prim", encodeRep rep]

encodeAltCon :: MstgAltCon -> SExp
encodeAltCon altCon = case altCon of
  MDefaultAlt -> SLst [SSym "default"]
  MDataAlt con -> SLst [SSym "data", encodeIdent con]
  MLitAlt lit -> SLst [SSym "lit", encodeLit lit]

encodeAlt :: MstgAlt -> SExp
encodeAlt (MstgAlt con binders rhs) =
  SLst [SSym "alt", encodeAltCon con, SLst (SSym "binders" : map encodeBinder binders), encodeExpr rhs]

encodePubMode :: PubMode -> SExp
encodePubMode mode = SSym (case mode of
  InitPlain -> "init-plain"
  PublishConRef -> "publish-con-ref"
  PublishSharedRelease -> "publish-shared-release")

encodeExpr :: MstgExpr -> SExp
encodeExpr expr = case expr of
  MApp fun args -> SLst [SSym "app", encodeIdent fun, encodeArgs args]
  MVar ident -> SLst [SSym "var", encodeIdent ident]
  MLit lit -> SLst [SSym "lit", encodeLit lit]
  MCon con args -> SLst [SSym "con", encodeIdent con, encodeArgs args]
  MOp op args reps tycon ->
    SLst [SSym "op", encodeOp op, encodeArgs args, encodeReps reps, encodeMaybe encodeIdent tycon]
  MCase scrut binder altType alts ->
    SLst [SSym "case", encodeExpr scrut, encodeBinder binder, encodeAltType altType, encodeAlts alts]
  MLet rec binds body -> SLst [SSym "let", encodeBool rec, encodeBinds binds, encodeExpr body]
  MLetNoEscape rec binds body ->
    SLst [SSym "let-no-escape", encodeBool rec, encodeBinds binds, encodeExpr body]
  MTick tick body -> SLst [SSym "tick", SStr tick, encodeExpr body]
  MDirectCall fun args reps -> SLst [SSym "direct-call", encodeIdent fun, encodeArgs args, encodeReps reps]
  MPureRecCall fun args depth reps ->
    SLst [SSym "pure-rec-call", encodeIdent fun, encodeArgs args, SInt (toInteger depth), encodeReps reps]
  MUnboxedReturn con args -> SLst [SSym "unboxed-return", encodeIdent con, encodeArgs args]
  MAllocCon mode con args -> SLst [SSym "alloc-con", encodePubMode mode, encodeIdent con, encodeArgs args]
  MAllocSelector field con scrut ->
    SLst [SSym "alloc-selector", SInt (toInteger field), encodeIdent con, encodeArg scrut]
  MSpeculativeEval budget fast fallback ->
    SLst [SSym "speculative-eval", SInt (toInteger budget), encodeExpr fast, encodeExpr fallback]
  MRegionVirtualCon con args -> SLst [SSym "region-virtual-con", encodeIdent con, encodeArgs args]
  MTmcLoop hole input nil cons elemFn tailFn ->
    SLst [SSym "tmc-loop", encodeBinder hole, encodeArg input, encodeExpr nil, encodeIdent cons, encodeIdent elemFn, encodeIdent tailFn]
  MManagedSlice owner off len ->
    SLst [SSym "managed-slice", encodeArg owner, encodeArg off, encodeArg len]
  MSimdCountedLoop width idx bound body ->
    SLst [SSym "simd-counted-loop", SInt (toInteger width), encodeBinder idx, encodeArg bound, encodeExpr body]
  MMakeHaskellWeak key val fin ->
    SLst [SSym "make-haskell-weak", encodeArg key, encodeArg val, encodeMaybe encodeArg fin]
  MChargeBytes n body -> SLst [SSym "charge-bytes", SInt n, encodeExpr body]

encodeArgs :: [MstgArg] -> SExp
encodeArgs args = SLst (SSym "args" : map encodeArg args)

encodeReps :: [MstgRep] -> SExp
encodeReps reps = SLst (SSym "reps" : map encodeRep reps)

encodeAlts :: [MstgAlt] -> SExp
encodeAlts alts = SLst (SSym "alts" : map encodeAlt alts)

encodeBinds :: [MstgBind] -> SExp
encodeBinds binds = SLst (SSym "binds" : map encodeBind binds)

encodeRhs :: MstgRhs -> SExp
encodeRhs rhs = case rhs of
  MClosure update ccs free args body typeReps deadEnd ->
    SLst
      [ SSym "closure"
      , SStr update
      , SStr ccs
      , SLst (SSym "free" : map encodeIdent free)
      , SLst (SSym "args" : map encodeBinder args)
      , encodeExpr body
      , encodeMaybe (SLst . (SSym "reps" :) . map encodeRep) typeReps
      , encodeTri deadEnd
      ]
  MConRhs ccs con args ticks ->
    SLst
      [ SSym "con-rhs"
      , SStr ccs
      , encodeIdent con
      , encodeArgs args
      , encodeMaybe (SLst . (SSym "ticks" :) . map SStr) ticks
      ]
  MThunk body -> SLst [SSym "thunk", encodeExpr body]
  MSingleEntry body -> SLst [SSym "single-entry", encodeExpr body]
  MSelector field con scrut ->
    SLst [SSym "selector", SInt (toInteger field), encodeIdent con, encodeArg scrut]

encodeBind :: MstgBind -> SExp
encodeBind (MstgBind binder rhs) = SLst [SSym "bind", encodeBinder binder, encodeRhs rhs]

encodeItem :: MstgItem -> SExp
encodeItem item = case item of
  MBindGroup rec binds -> SLst [SSym "bind-group", encodeBool rec, encodeBinds binds]
  MStringItem binder bytes -> SLst [SSym "string-item", encodeBinder binder, SStr bytes]

encodeLayout :: MstgConLayout -> SExp
encodeLayout layout = case layout of
  FieldReps reps -> SLst (SSym "fields" : map encodeRep reps)
  UnboxedLayout kind -> SLst [SSym "unboxed-layout", SStr kind]

encodeDataCon :: MstgDataCon -> SExp
encodeDataCon (MstgDataCon con tycon tag arity layout) =
  SLst [SSym "datacon", encodeIdent con, encodeIdent tycon, SInt tag, SInt arity, encodeLayout layout]

encodeTyCon :: MstgTyCon -> SExp
encodeTyCon (MstgTyCon tycon ctors) =
  SLst (SSym "tycon" : encodeIdent tycon : [SLst [SSym "ctor", encodeIdent con, SInt tag] | (con, tag) <- ctors])

encodeExternal :: MstgExternal -> SExp
encodeExternal (MstgExternal ident arity lf details reps deadEnd) =
  SLst
    [ SSym "external"
    , encodeIdent ident
    , SInt arity
    , SStr lf
    , SStr details
    , encodeMaybe (SLst . (SSym "reps" :) . map encodeRep) reps
    , encodeTri deadEnd
    ]

encodeJVal :: JVal -> SExp
encodeJVal val = case val of
  JNull -> SLst [SSym "null"]
  JBool False -> SLst [SSym "false"]
  JBool True -> SLst [SSym "true"]
  JNum text -> SLst [SSym "number", SStr text]
  JStr text -> SLst [SSym "string", SStr text]
  JArr vals -> SLst (SSym "array" : map encodeJVal vals)
  JObj fields -> SLst (SSym "object" : [SLst [SSym "field", SStr key, encodeJVal fieldVal] | (key, fieldVal) <- fields])

encodeModule :: MstgModule -> SExp
encodeModule mm =
  SLst
    [ SSym "mstg"
    , SInt 3
    , SLst [SSym "module", SStr (mstgUnit mm), SStr (mstgName mm), SStr (mstgTarget mm), SStr (mstgJstgVersion mm)]
    , SLst (SSym "header" : [SLst [SSym "field", SStr key, encodeJVal val] | (key, val) <- mstgHeader mm])
    , SLst (SSym "advisory" : [SLst [SSym "fact", SStr key, SStr text] | (key, text) <- mstgAdvisory mm])
    , SLst (SSym "datacons" : map encodeDataCon (mstgDataCons mm))
    , SLst (SSym "tycons" : map encodeTyCon (mstgTyCons mm))
    , SLst (SSym "externals" : map encodeExternal (mstgExternals mm))
    , SLst (SSym "items" : map encodeItem (mstgItems mm))
    ]

-- | Canonical UTF-8 S-expression freeze (single shared UTF-8 pass).
freezeText :: MstgModule -> BS.ByteString
freezeText mm = stringToUtf8 (renderText mm)

-- Text parsing (tokenize then decode the single SExp tree).

data Token
  = TLParen
  | TRParen
  | TSym String
  | TStr String
  | TInt Integer
  deriving (Eq, Show)

isDelim :: Char -> Bool
isDelim c = c `elem` " \t\n\r()\""

isDigit :: Char -> Bool
isDigit c = c >= '0' && c <= '9'

tokenize :: String -> Either String [Token]
-- Tail-recursive accumulator loop: constant stack over large inputs
-- (the old version held one frame per token) with a single 'reverse'.
tokenize input = go input []
  where
    go [] acc = Right (reverse acc)
    go (c : rest) acc
      | c `elem` " \t\n\r" = go rest acc
      | c == '(' = go rest (TLParen : acc)
      | c == ')' = go rest (TRParen : acc)
      | c == '"' = do
          (text, more) <- scanStr rest []
          go more (TStr text : acc)
      | isDigit c = do
          (tok, more) <- scanNumber (c : rest)
          go more (tok : acc)
      | c == '-' = case rest of
          (d : _) | isDigit d -> do
            (tok, more) <- scanNumber (c : rest)
            go more (tok : acc)
          _ -> do
            (sym, more) <- scanSym (c : rest)
            go more (TSym sym : acc)
      | otherwise = do
          (sym, more) <- scanSym (c : rest)
          go more (TSym sym : acc)

scanSym :: String -> Either String (String, String)
scanSym input =
  let (sym, more) = span (not . isDelim) input
   in if null sym then Left "bad symbol" else Right (sym, more)

scanNumber :: String -> Either String (Token, String)
scanNumber input = do
  (neg, digits0) <- case input of
    ('-' : r) -> Right (True, r)
    _ -> Right (False, input)
  let (digits, more) = span isDigit digits0
  case digits of
    [] -> Left "bad .mstg number"
    ['0'] | neg -> Left "noncanonical .mstg integer"
    ('0' : _ : _) -> Left "noncanonical .mstg integer"
    _ -> case more of
      (c : _) | not (isDelim c) -> Left "bad .mstg number suffix"
      _ ->
        let n = digitsValue digits
         in Right (TInt (if neg then 0 - n else n), more)
  where
    -- Total decimal parse over 'span isDigit'-checked input: each
    -- character is provably '0'..'9', and 'digitVal' is a total
    -- range-free case split (w294-g01) instead of 'fromEnum'
    -- arithmetic on the unchecked character, so no input can make
    -- the fold produce a nonsense digit. 'read' is banned
    -- (INV-QUAL-004 partial Prelude).
    digitsValue :: String -> Integer
    digitsValue = go 0
    go acc [] = acc
    go acc (d : ds) = go (acc * 10 + toInteger (digitVal d)) ds
    digitVal '0' = 0 :: Int
    digitVal '1' = 1
    digitVal '2' = 2
    digitVal '3' = 3
    digitVal '4' = 4
    digitVal '5' = 5
    digitVal '6' = 6
    digitVal '7' = 7
    digitVal '8' = 8
    digitVal '9' = 9
    digitVal _other = 0

scanStr :: String -> [Char] -> Either String (String, String)
scanStr [] _ = Left "unterminated .mstg string"
scanStr ('"' : rest) acc = Right (reverse acc, rest)
scanStr ('\\' : c : rest) acc = do
  (ch, more) <- scanEscape c rest
  scanStr more (ch : acc)
scanStr (c : rest) acc
  | ord c < 0x20 || ord c > 0x7E = Left "noncanonical raw character in .mstg string"
  | otherwise = scanStr rest (c : acc)

scanEscape :: Char -> String -> Either String (Char, String)
scanEscape '"' rest = Right ('"', rest)
scanEscape '\\' rest = Right ('\\', rest)
scanEscape '/' rest = Right ('/', rest)
scanEscape 'n' rest = Right ('\n', rest)
scanEscape 't' rest = Right ('\t', rest)
scanEscape 'r' rest = Right ('\r', rest)
scanEscape 'b' rest = Right ('\b', rest)
scanEscape 'f' rest = Right ('\f', rest)
scanEscape 'u' rest = case splitAt 4 rest of
  (hex, more)
    | length hex == 4 && all isHex hex -> combineSurrogate (hexVal hex) more
    | otherwise -> Left "bad .mstg \\u escape"
scanEscape _ _ = Left "bad .mstg escape"

combineSurrogate :: Int -> String -> Either String (Char, String)
combineSurrogate hi more
  | hi >= 0xD800 && hi <= 0xDBFF = case more of
      ('\\' : 'u' : rest) -> case splitAt 4 rest of
        (hex, more2)
          | length hex == 4 && all isHex hex ->
              let lo = hexVal hex
               in if lo >= 0xDC00 && lo <= 0xDFFF
                    then Right (chr (0x10000 + ((hi - 0xD800) `shiftL` 10) + (lo - 0xDC00)), more2)
                    else Left "bad .mstg low surrogate"
          | otherwise -> Left "bad .mstg low surrogate escape"
      _ -> Left "lone .mstg high surrogate"
  | hi >= 0xDC00 && hi <= 0xDFFF = Left "lone .mstg low surrogate"
  | otherwise = Right (chr hi, more)

isHex :: Char -> Bool
isHex c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

hexVal :: String -> Int
hexVal = strictLeft (\acc c -> acc * 16 + hexDigit c) 0
  where
    -- Total range-free case split (w294-g01): callers guard with
    -- 'isHex', so the wildcard fallback is unreachable, and no
    -- unchecked character arithmetic remains.
    hexDigit '0' = 0 :: Int
    hexDigit '1' = 1
    hexDigit '2' = 2
    hexDigit '3' = 3
    hexDigit '4' = 4
    hexDigit '5' = 5
    hexDigit '6' = 6
    hexDigit '7' = 7
    hexDigit '8' = 8
    hexDigit '9' = 9
    hexDigit 'a' = 10
    hexDigit 'b' = 11
    hexDigit 'c' = 12
    hexDigit 'd' = 13
    hexDigit 'e' = 14
    hexDigit 'f' = 15
    hexDigit 'A' = 10
    hexDigit 'B' = 11
    hexDigit 'C' = 12
    hexDigit 'D' = 13
    hexDigit 'E' = 14
    hexDigit 'F' = 15
    hexDigit _other = 0

-- | Maximum S-expression nesting admitted by the text thaw path
-- (w286-g09; mirrors the binary 'maxFrameDepth' budget). The binary
-- decoder already refused crafted deep nesting fail-closed, but the
-- text parser recursed one stack frame per '(' with no bound, so a
-- hostile .mstg stream could force unbounded growth instead of a
-- clean 'Left'. Sibling subtrees share no budget: depth is the
-- current root-to-node path length only.
maxTextDepth :: Int
maxTextDepth = 4096

parseSExp :: [Token] -> Either String (SExp, [Token])
parseSExp = parseSExpD 0

parseSExpD :: Int -> [Token] -> Either String (SExp, [Token])
parseSExpD _ [] = Left "unexpected end of .mstg input"
parseSExpD depth (TLParen : rest)
  | depth >= maxTextDepth = Left ".mstg nesting too deep (max 4096)"
  | otherwise = parseListD (depth + 1) rest []
parseSExpD _ (TRParen : _) = Left "unexpected ) in .mstg input"
parseSExpD _ (TSym name : rest) = Right (SSym name, rest)
parseSExpD _ (TStr text : rest) = Right (SStr text, rest)
parseSExpD _ (TInt n : rest) = Right (SInt n, rest)

parseListD :: Int -> [Token] -> [SExp] -> Either String (SExp, [Token])
parseListD _ [] _ = Left "unterminated ( in .mstg input"
parseListD _ (TRParen : rest) acc = Right (SLst (reverse acc), rest)
parseListD depth toks acc = do
  (node, more) <- parseSExpD depth toks
  parseListD depth more (node : acc)

-- | Canonical S-expression thaw (strict UTF-8, single module, no trailing).
-- The 'maxThawBytes' bound runs first (w294-g01): an oversized text
-- stream refuses on its length alone and never reaches the
-- 'BS.unpack' \/ tokenizer allocation.
thawText :: BS.ByteString -> Either String MstgModule
thawText bytes = do
  thawLengthChecked bytes
  text <- utf8Decode (BS.unpack bytes)
  toks <- tokenize text
  (node, rest) <- parseSExp toks
  case rest of
    [] -> decodeModule node
    _ -> Left "trailing tokens after .mstg module"

-- | Canonical text round trip (w286-g09): the text analogue of
-- 'roundTripBinaryBytes'. Thaws the bytes and re-freezes, demanding
-- byte identity with the input; non-canonical spellings the lenient
-- 'thawText' accepts (compact or excess whitespace, @\\/@ or @\\f@
-- escapes, @-0@) are refused here instead of being silently
-- normalized, so the identity pipe leg is bit-exact in both
-- projections. Transform stages keep using 'thawText' \/ 'thawAny'.
roundTripTextBytes :: BS.ByteString -> Either String MstgModule
roundTripTextBytes bytes = do
  mm <- thawText bytes
  if freezeText mm == bytes
    then Right mm
    else Left "round-trip: re-frozen .mstg bytes differ from the input (not canonical)"

-- SExp decoders (fail closed with a positioned message).

nodeTag :: String -> SExp -> Either String [SExp]
nodeTag want node = case node of
  SLst (SSym got : members)
    | got == want -> Right members
    | otherwise -> Left ("expected ." ++ want ++ " node, found ." ++ got)
  _ -> Left ("expected ." ++ want ++ " node")

getOptStr :: SExp -> Either String (Maybe String)
getOptStr (SSym "-") = Right Nothing
getOptStr (SStr text) = Right (Just text)
getOptStr _ = Left "expected .mstg string or -"

getTri :: SExp -> Either String (Maybe Bool)
getTri (SSym "-") = Right Nothing
getTri (SSym "t") = Right (Just True)
getTri (SSym "f") = Right (Just False)
getTri _ = Left "expected .mstg t/f/-"

getBoolSym :: SExp -> Either String Bool
getBoolSym (SSym "t") = Right True
getBoolSym (SSym "f") = Right False
getBoolSym _ = Left "expected .mstg t/f"

decodeModule :: SExp -> Either String MstgModule
decodeModule node = do
  members <- nodeTag "mstg" node
  case members of
    [SInt 3, modSec, headerSec, advisorySec, dataconsSec, tyconsSec, externalsSec, itemsSec] -> do
      (unit, name, target, jstgVersion) <- decodeModuleSec modSec
      header <- decodeHeader headerSec
      advisory <- decodeAdvisory advisorySec
      datacons <- decodeDatacons dataconsSec
      tycons <- decodeTycons tyconsSec
      externals <- decodeExternals externalsSec
      items <- decodeItems itemsSec
      Right (MstgModule unit name target jstgVersion header advisory datacons tycons externals items)
    _ -> Left "bad .mstg module envelope (want mstg 3 + 7 sections)"

decodeModuleSec :: SExp -> Either String (String, String, String, String)
decodeModuleSec node = do
  members <- nodeTag "module" node
  case members of
    [SStr unit, SStr name, SStr target, SStr jstgVersion] -> Right (unit, name, target, jstgVersion)
    _ -> Left "bad .mstg module section"

decodeHeader :: SExp -> Either String [(String, JVal)]
decodeHeader node = do
  members <- nodeTag "header" node
  mapM decodeField members
  where
    decodeField field = do
      members <- nodeTag "field" field
      case members of
        [SStr key, val] -> fmap ((,) key) (decodeJVal val)
        _ -> Left "bad .mstg header field"

decodeAdvisory :: SExp -> Either String [(String, String)]
decodeAdvisory node = do
  members <- nodeTag "advisory" node
  mapM decodeFact members
  where
    decodeFact fact = do
      members <- nodeTag "fact" fact
      case members of
        [SStr key, SStr text] -> Right (key, text)
        _ -> Left "bad .mstg advisory fact"

decodeDatacons :: SExp -> Either String [MstgDataCon]
decodeDatacons node = do
  members <- nodeTag "datacons" node
  mapM decodeDataCon members

decodeDataCon :: SExp -> Either String MstgDataCon
decodeDataCon node = do
  members <- nodeTag "datacon" node
  case members of
    [con, tycon, SInt tag, SInt arity, layout] -> do
      conIdent <- decodeIdent con
      tyconIdent <- decodeIdent tycon
      layoutVal <- decodeLayout layout
      Right (MstgDataCon conIdent tyconIdent tag arity layoutVal)
    _ -> Left "bad .mstg datacon"

decodeLayout :: SExp -> Either String MstgConLayout
decodeLayout node = case node of
  SLst (SSym "fields" : reps) -> fmap FieldReps (mapM decodeRep reps)
  SLst [SSym "unboxed-layout", SStr kind] -> Right (UnboxedLayout kind)
  _ -> Left "bad .mstg constructor layout"

decodeRep :: SExp -> Either String MstgRep
decodeRep node = fmap MstgRep (sexpStr node)

sexpStr :: SExp -> Either String String
sexpStr (SStr text) = Right text
sexpStr _ = Left "expected .mstg string"

decodeTycons :: SExp -> Either String [MstgTyCon]
decodeTycons node = do
  members <- nodeTag "tycons" node
  mapM decodeTyCon members

decodeTyCon :: SExp -> Either String MstgTyCon
decodeTyCon node = do
  members <- nodeTag "tycon" node
  case members of
    [] -> Left "bad .mstg tycon (missing identity)"
    (tycon : ctors) -> do
      tyconIdent <- decodeIdent tycon
      pairs <- mapM decodeCtor ctors
      Right (MstgTyCon tyconIdent pairs)

decodeCtor :: SExp -> Either String (MstgIdent, Integer)
decodeCtor node = do
  members <- nodeTag "ctor" node
  case members of
    [con, SInt tag] -> do
      conIdent <- decodeIdent con
      Right (conIdent, tag)
    _ -> Left "bad .mstg tycon ctor"

decodeExternals :: SExp -> Either String [MstgExternal]
decodeExternals node = do
  members <- nodeTag "externals" node
  mapM decodeExternal members

decodeExternal :: SExp -> Either String MstgExternal
decodeExternal node = do
  members <- nodeTag "external" node
  case members of
    [ident, SInt arity, SStr lf, SStr details, reps, tri] -> do
      identVal <- decodeIdent ident
      repsVal <- decodeOptReps reps
      deadEnd <- getTri tri
      Right (MstgExternal identVal arity lf details repsVal deadEnd)
    _ -> Left "bad .mstg external"

decodeOptReps :: SExp -> Either String (Maybe [MstgRep])
decodeOptReps (SSym "-") = Right Nothing
decodeOptReps node = do
  members <- nodeTag "reps" node
  fmap Just (mapM decodeRep members)

decodeIdent :: SExp -> Either String MstgIdent
decodeIdent node = do
  members <- nodeTag "ident" node
  case members of
    [unit, modName, SStr ns, SStr name, parent, ordNum] -> do
      unitVal <- getOptStr unit
      modVal <- getOptStr modName
      parentVal <- getOptStr parent
      ordVal <- getOptInt ordNum
      Right (MstgIdent unitVal modVal ns name parentVal ordVal)
    _ -> Left "bad .mstg ident"

getOptInt :: SExp -> Either String (Maybe Integer)
getOptInt (SSym "-") = Right Nothing
getOptInt (SInt n) = Right (Just n)
getOptInt _ = Left "expected .mstg integer or -"

decodeBinder :: SExp -> Either String MstgBinder
decodeBinder node = do
  members <- nodeTag "binder" node
  case members of
    [ident, repsNode, tri] -> do
      identVal <- decodeIdent ident
      repsVal <- decodeRepsNode repsNode
      exported <- getTri tri
      Right (MstgBinder identVal repsVal exported)
    _ -> Left "bad .mstg binder"

decodeRepsNode :: SExp -> Either String [MstgRep]
decodeRepsNode node = do
  members <- nodeTag "reps" node
  mapM decodeRep members

decodeLit :: SExp -> Either String MstgLit
decodeLit node = do
  members <- nodeTag (tagOf node) node
  case members of
    _ -> decodeLitMembers (tagOf node) members
  where
    tagOf (SLst (SSym tag : _)) = tag
    tagOf _ = ""

decodeLitMembers :: String -> [SExp] -> Either String MstgLit
decodeLitMembers tag members = case (tag, members) of
  ("number", [SStr typ, SStr text]) -> Right (NumberLit typ text)
  ("char", [SStr text]) -> Right (CharLit text)
  ("string", [SStr bytes]) -> Right (StringLit bytes)
  ("null-addr", []) -> Right NullAddrLit
  ("float", [SStr bits]) -> Right (FloatBits bits)
  ("double", [SStr bits]) -> Right (DoubleBits bits)
  ("rubbish", [repsNode]) -> fmap RubbishLit (decodeRepsNode repsNode)
  ("label", [SStr name, SStr what]) -> Right (LabelLit name what)
  _ -> Left ("bad .mstg literal: " ++ tag)

decodeOp :: SExp -> Either String MstgOp
decodeOp node = do
  members <- nodeTag (tagOf node) node
  decodeOpMembers (tagOf node) members
  where
    tagOf (SLst (SSym tag : _)) = tag
    tagOf _ = ""

decodeOpMembers :: String -> [SExp] -> Either String MstgOp
decodeOpMembers tag members = case (tag, members) of
  ("primop", [SStr name]) -> Right (MPrimOp name)
  ("primcall", [SStr label, SStr unit]) -> Right (MPrimCall label unit)
  ("foreign-dynamic", [SStr conv, SStr safety]) -> Right (MForeignDynamic conv safety)
  ("foreign-static", [SStr conv, SStr safety, SStr label, safety2]) -> do
    isFunc <- getBoolSym safety2
    Right (MForeignStatic conv safety label isFunc)
  _ -> Left ("bad .mstg operation: " ++ tag)

decodeArg :: SExp -> Either String MstgArg
decodeArg node = do
  members <- nodeTag (tagOf node) node
  case (tagOf node, members) of
    ("var", [ident]) -> fmap MVarArg (decodeIdent ident)
    ("lit", [lit]) -> fmap MLitArg (decodeLit lit)
    (tag, _) -> Left ("bad .mstg arg: " ++ tag)
  where
    tagOf (SLst (SSym tag : _)) = tag
    tagOf _ = ""

decodeArgs :: SExp -> Either String [MstgArg]
decodeArgs node = do
  members <- nodeTag "args" node
  mapM decodeArg members

decodeAltType :: SExp -> Either String MstgAltType
decodeAltType node = do
  members <- nodeTag (tagOf node) node
  case (tagOf node, members) of
    ("poly", []) -> Right MPolyAlt
    ("multi", [SInt arity]) -> Right (MMultiAlt arity)
    ("alg", [tycon]) -> fmap MAlgAlt (decodeIdent tycon)
    ("prim", [rep]) -> fmap MPrimAlt (decodeRep rep)
    (tag, _) -> Left ("bad .mstg alt-type: " ++ tag)
  where
    tagOf (SLst (SSym tag : _)) = tag
    tagOf _ = ""

decodeAltCon :: SExp -> Either String MstgAltCon
decodeAltCon node = do
  members <- nodeTag (tagOf node) node
  case (tagOf node, members) of
    ("default", []) -> Right MDefaultAlt
    ("data", [con]) -> fmap MDataAlt (decodeIdent con)
    ("lit", [lit]) -> fmap MLitAlt (decodeLit lit)
    (tag, _) -> Left ("bad .mstg alt-con: " ++ tag)
  where
    tagOf (SLst (SSym tag : _)) = tag
    tagOf _ = ""

decodeAlt :: SExp -> Either String MstgAlt
decodeAlt node = do
  members <- nodeTag "alt" node
  case members of
    [con, bindersNode, rhs] -> do
      conVal <- decodeAltCon con
      bindersVal <- decodeBindersNode bindersNode
      rhsVal <- decodeExpr rhs
      Right (MstgAlt conVal bindersVal rhsVal)
    _ -> Left "bad .mstg alt"

decodeBindersNode :: SExp -> Either String [MstgBinder]
decodeBindersNode node = do
  members <- nodeTag "binders" node
  mapM decodeBinder members

decodeAlts :: SExp -> Either String [MstgAlt]
decodeAlts node = do
  members <- nodeTag "alts" node
  mapM decodeAlt members

decodePubMode :: SExp -> Either String PubMode
decodePubMode (SSym "init-plain") = Right InitPlain
decodePubMode (SSym "publish-con-ref") = Right PublishConRef
decodePubMode (SSym "publish-shared-release") = Right PublishSharedRelease
decodePubMode _ = Left "bad .mstg publication mode"

decodeExpr :: SExp -> Either String MstgExpr
decodeExpr node = do
  members <- nodeTag (tagOf node) node
  decodeExprMembers (tagOf node) members
  where
    tagOf (SLst (SSym tag : _)) = tag
    tagOf _ = ""

decodeExprMembers :: String -> [SExp] -> Either String MstgExpr
decodeExprMembers tag members = case (tag, members) of
  ("app", [fun, args]) -> do
    funVal <- decodeIdent fun
    argsVal <- decodeArgs args
    Right (MApp funVal argsVal)
  ("var", [ident]) -> fmap MVar (decodeIdent ident)
  ("lit", [lit]) -> fmap MLit (decodeLit lit)
  ("con", [con, args]) -> do
    conVal <- decodeIdent con
    argsVal <- decodeArgs args
    Right (MCon conVal argsVal)
  ("op", [op, args, reps, tycon]) -> do
    opVal <- decodeOp op
    argsVal <- decodeArgs args
    repsVal <- decodeRepsNode reps
    tyconVal <- decodeOptIdent tycon
    Right (MOp opVal argsVal repsVal tyconVal)
  ("case", [scrut, binder, altType, alts]) -> do
    scrutVal <- decodeExpr scrut
    binderVal <- decodeBinder binder
    altTypeVal <- decodeAltType altType
    altsVal <- decodeAlts alts
    Right (MCase scrutVal binderVal altTypeVal altsVal)
  ("let", [rec, binds, body]) -> do
    recVal <- getBoolSym rec
    bindsVal <- decodeBinds binds
    bodyVal <- decodeExpr body
    Right (MLet recVal bindsVal bodyVal)
  ("let-no-escape", [rec, binds, body]) -> do
    recVal <- getBoolSym rec
    bindsVal <- decodeBinds binds
    bodyVal <- decodeExpr body
    Right (MLetNoEscape recVal bindsVal bodyVal)
  ("tick", [SStr tick, body]) -> fmap (MTick tick) (decodeExpr body)
  ("direct-call", [fun, args, reps]) -> do
    funVal <- decodeIdent fun
    argsVal <- decodeArgs args
    repsVal <- decodeRepsNode reps
    Right (MDirectCall funVal argsVal repsVal)
  ("pure-rec-call", [fun, args, SInt depth, reps]) -> do
    funVal <- decodeIdent fun
    argsVal <- decodeArgs args
    repsVal <- decodeRepsNode reps
    depthVal <- checkInt depth
    Right (MPureRecCall funVal argsVal depthVal repsVal)
  ("unboxed-return", [con, args]) -> do
    conVal <- decodeIdent con
    argsVal <- decodeArgs args
    Right (MUnboxedReturn conVal argsVal)
  ("alloc-con", [mode, con, args]) -> do
    modeVal <- decodePubMode mode
    conVal <- decodeIdent con
    argsVal <- decodeArgs args
    Right (MAllocCon modeVal conVal argsVal)
  ("alloc-selector", [SInt field, con, scrut]) -> do
    fieldVal <- checkInt field
    conVal <- decodeIdent con
    scrutVal <- decodeArg scrut
    Right (MAllocSelector fieldVal conVal scrutVal)
  ("speculative-eval", [SInt budget, fast, fallback]) -> do
    budgetVal <- checkInt budget
    fastVal <- decodeExpr fast
    fallbackVal <- decodeExpr fallback
    Right (MSpeculativeEval budgetVal fastVal fallbackVal)
  ("region-virtual-con", [con, args]) -> do
    conVal <- decodeIdent con
    argsVal <- decodeArgs args
    Right (MRegionVirtualCon conVal argsVal)
  ("tmc-loop", [hole, input, nil, cons, elemFn, tailFn]) -> do
    holeVal <- decodeBinder hole
    inputVal <- decodeArg input
    nilVal <- decodeExpr nil
    consVal <- decodeIdent cons
    elemVal <- decodeIdent elemFn
    tailVal <- decodeIdent tailFn
    Right (MTmcLoop holeVal inputVal nilVal consVal elemVal tailVal)
  ("managed-slice", [owner, off, len]) -> do
    ownerVal <- decodeArg owner
    offVal <- decodeArg off
    lenVal <- decodeArg len
    Right (MManagedSlice ownerVal offVal lenVal)
  ("simd-counted-loop", [SInt width, idx, bound, body]) -> do
    widthVal <- checkInt width
    idxVal <- decodeBinder idx
    boundVal <- decodeArg bound
    bodyVal <- decodeExpr body
    Right (MSimdCountedLoop widthVal idxVal boundVal bodyVal)
  ("make-haskell-weak", [key, val, fin]) -> do
    keyVal <- decodeArg key
    valVal <- decodeArg val
    finVal <- decodeOptArg fin
    Right (MMakeHaskellWeak keyVal valVal finVal)
  ("charge-bytes", [SInt n, body]) -> fmap (MChargeBytes n) (decodeExpr body)
  _ -> Left ("bad .mstg expression: " ++ tag)

decodeOptIdent :: SExp -> Either String (Maybe MstgIdent)
decodeOptIdent (SSym "-") = Right Nothing
decodeOptIdent node = fmap Just (decodeIdent node)

decodeOptArg :: SExp -> Either String (Maybe MstgArg)
decodeOptArg (SSym "-") = Right Nothing
decodeOptArg node = fmap Just (decodeArg node)

checkInt :: Integer -> Either String Int
checkInt n
  | n < toInteger (minBound :: Int) || n > toInteger (maxBound :: Int) =
      Left ".mstg Int out of host range"
  | otherwise = Right (fromInteger n)

decodeRhs :: SExp -> Either String MstgRhs
decodeRhs node = do
  members <- nodeTag (tagOf node) node
  case (tagOf node, members) of
    ("closure", [SStr update, SStr ccs, freeNode, argsNode, body, typeReps, tri]) -> do
      freeVal <- decodeFreeNode freeNode
      argsVal <- decodeArgsNode argsNode
      bodyVal <- decodeExpr body
      typeRepsVal <- decodeOptReps typeReps
      deadEnd <- getTri tri
      Right (MClosure update ccs freeVal argsVal bodyVal typeRepsVal deadEnd)
    ("con-rhs", [SStr ccs, con, args, ticks]) -> do
      conVal <- decodeIdent con
      argsVal <- decodeArgs args
      ticksVal <- decodeOptTicks ticks
      Right (MConRhs ccs conVal argsVal ticksVal)
    ("thunk", [body]) -> fmap MThunk (decodeExpr body)
    ("single-entry", [body]) -> fmap MSingleEntry (decodeExpr body)
    ("selector", [SInt field, con, scrut]) -> do
      fieldVal <- checkInt field
      conVal <- decodeIdent con
      scrutVal <- decodeArg scrut
      Right (MSelector fieldVal conVal scrutVal)
    (tag, _) -> Left ("bad .mstg rhs: " ++ tag)
  where
    tagOf (SLst (SSym tag : _)) = tag
    tagOf _ = ""

decodeFreeNode :: SExp -> Either String [MstgIdent]
decodeFreeNode node = do
  members <- nodeTag "free" node
  mapM decodeIdent members

decodeArgsNode :: SExp -> Either String [MstgBinder]
decodeArgsNode node = do
  members <- nodeTag "args" node
  mapM decodeBinder members

decodeOptTicks :: SExp -> Either String (Maybe [String])
decodeOptTicks (SSym "-") = Right Nothing
decodeOptTicks node = do
  members <- nodeTag "ticks" node
  fmap Just (mapM sexpStr members)

decodeBind :: SExp -> Either String MstgBind
decodeBind node = do
  members <- nodeTag "bind" node
  case members of
    [binder, rhs] -> do
      binderVal <- decodeBinder binder
      rhsVal <- decodeRhs rhs
      Right (MstgBind binderVal rhsVal)
    _ -> Left "bad .mstg bind"

decodeBinds :: SExp -> Either String [MstgBind]
decodeBinds node = do
  members <- nodeTag "binds" node
  mapM decodeBind members

decodeItem :: SExp -> Either String MstgItem
decodeItem node = do
  members <- nodeTag (tagOf node) node
  case (tagOf node, members) of
    ("bind-group", [rec, binds]) -> do
      recVal <- getBoolSym rec
      bindsVal <- decodeBinds binds
      Right (MBindGroup recVal bindsVal)
    ("string-item", [binder, SStr bytes]) -> do
      binderVal <- decodeBinder binder
      Right (MStringItem binderVal bytes)
    (tag, _) -> Left ("bad .mstg item: " ++ tag)
  where
    tagOf (SLst (SSym tag : _)) = tag
    tagOf _ = ""

decodeItems :: SExp -> Either String [MstgItem]
decodeItems node = do
  members <- nodeTag "items" node
  mapM decodeItem members

decodeJVal :: SExp -> Either String JVal
decodeJVal node = do
  members <- nodeTag (tagOf node) node
  case (tagOf node, members) of
    ("null", []) -> Right JNull
    ("false", []) -> Right (JBool False)
    ("true", []) -> Right (JBool True)
    ("number", [SStr text]) -> Right (JNum text)
    ("string", [SStr text]) -> Right (JStr text)
    ("array", vals) -> fmap JArr (mapM decodeJVal vals)
    ("object", fields) -> fmap JObj (mapM decodeField fields)
    (tag, _) -> Left ("bad .mstg JSON value: " ++ tag)
  where
    tagOf (SLst (SSym tag : _)) = tag
    tagOf _ = ""
    decodeField field = do
      members <- nodeTag "field" field
      case members of
        [SStr key, val] -> fmap ((,) key) (decodeJVal val)
        _ -> Left "bad .mstg JSON field"
