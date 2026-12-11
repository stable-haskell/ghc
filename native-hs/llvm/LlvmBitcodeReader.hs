{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Total inverse of @LlvmBitcodeWriter.encodeModule@ (zero FFI).
--
-- @thawBitcode@ parses wrapperless LLVM bitcode (@\'B\',\'C\',0xC0,0xDE@)
-- back to 'LlvmModule'. It inverts exactly what the writer emits, so
-- the round-trip bar holds byte-for-byte:
--
-- @
-- encodeModule (thawBitcode (encodeModule m)) == encodeModule m
-- @
--
-- for every writer-emittable module, including @--info-layout=got@
-- modules (sections, constant 'ConstGlobalAddr' arrays, @fastcc@
-- prototypes, GEP\/load\/call chains, switches).
--
-- Format recap (see @llvm\/Bitcode\/LLVMBitCodes.h@ and the writer):
--
-- * the abbrev id width starts at 2 with ids 0-3 reserved
--   (@END_BLOCK = 0@, @ENTER_SUBBLOCK = 1@, @DEFINE_ABBREV = 2@,
--   @UNABBREV_RECORD = 3@); ids from 4 are per-block abbreviations.
-- * entering a block resets the abbreviation table; exiting restores
--   the parent's table. Block lengths count 32-bit words of content
--   including the @END_BLOCK@ code and its padding.
-- * handled blocks: @IDENTIFICATION_BLOCK@ (13, skipped),
--   @MODULE_BLOCK@ (8) with @VERSION = [2]@, @PARAMATTR_GROUP_BLOCK@
--   (10), @PARAMATTR_BLOCK@ (9), @TYPE_BLOCK_NEW@ (17),
--   @CONSTANTS_BLOCK@ (11), @FUNCTION_BLOCK@ (12), an optional
--   @GLOBALVAL_SUMMARY_BLOCK@ (20, sets 'modThinLtoSummary'), and the
--   top-level @STRTAB_BLOCK@ (23). A nested @BLOCKINFO@ (0) or
--   identification (13) husk is structurally parsed and skipped; a
--   @VALUE_SYMTAB_BLOCK@ (14) is record-validated and refused by name
--   (see Note [W280 VALUE_SYMTAB bounds]); any other unknown nested
--   block id is corrupt input and refused loudly
--   (see Note [W187 nested block ids]).
-- * value ids are relative (@InstID - ValID@, unsigned wrap); @PHI@
--   operands and forward references use the sign-rotated form.
-- * forward references carry an explicit type word; the reader maps
--   them to the defining 'ValTmp' index.
--
-- Error policy: unknown record codes in known blocks are 'Left'
-- errors naming the block and the code; truncated input, dangling
-- forward references, and out-of-range ids are 'Left' errors too.
-- Unknown nested block ids are 'Left' errors naming the id. There
-- are no partial functions.
--
-- Remote build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -outputdir \/tmp\/wt-llvm-phase-b-build \\
--   -inative-hs\/llvm -inative-hs\/llvm --make \\
--   native-hs\/llvm\/LlvmBitcodeReader.hs
-- @
module LlvmBitcodeReader
  ( thawBitcode
  ) where

import qualified BitstreamReader as BR
import BitstreamReader (Cursor)
import LlvmBitcodeAst
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Bits ((.&.), complement, shiftL, shiftR, xor)
import Data.Char (chr)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)

-- ---------------------------------------------------------------------------
-- * Generic bitstream layer
-- ---------------------------------------------------------------------------

-- | Abbreviation operands (mirror of @Bitstream.AbbrevOp@).
data AOp
  = AOLit !Word64
  | AOFixed !Int
  | AOVBR !Int
  | AOArray !AOp
  | AOChar6
  | AOBlob

-- | A defined abbreviation: the record code is the leading literal.
data Abbrev = Abbrev
  { abCode :: !Word64
  , abOps  :: ![AOp]
  }

-- | A decoded record: code, scalar operands, optional blob.
data Record = Record
  { recCode :: !Word64
  , recNums :: ![Word64]
  , recBlob :: !(Maybe ByteString)
  }

-- | A decoded block with its items in order.
data Block = Block
  { blkId    :: !Word32
  , blkItems :: ![Item]
  }

-- | Records and nested sub-blocks in source order.
data Item
  = ItRec !Record
  | ItBlk !Block

-- | Corruption bound for counts (operand\/array\/abbrev lengths). Every
-- legitimate writer-emittable count is far below it; it only stops
-- adversarial inputs from looping or exhausting memory.
countCap :: Word64
countCap = 16777216

-- | Note [W278 string and paramattr bounds]: string-record operands
-- (triple\/layout\/section\/source) and string-table slices (symbol
-- names) had no length bound, so a hostile record could force a
-- multi-megabyte 'String' the writer can never emit; 'decGroups'\
-- 'decLists' likewise accepted non-sequential\/empty\/unknown paramattr
-- ids and wrapping valued-attribute words that then vanished or died
-- on re-encode. 65536 bytes is generous headroom over every legitimate
-- triple\/layout\/section\/source\/symbol spelling and still refuses
-- hostile lengths at the bound. @METADATA_BLOCK@ (14) carries no named
-- refusal in 'walkMod'\/'partitionConsts' either: it is refused by name
-- there and at top level instead of as a bare unknown id.
maxStringBytes :: Int
maxStringBytes = 65536

-- | Refuse a string length past 'maxStringBytes'.
checkStringLen :: String -> Int -> Either String ()
checkStringLen ctx n
  | n > maxStringBytes =
      Left ("bitcode: string length exceeds bound: " ++ show n ++ " (" ++ ctx ++ ")")
  | otherwise = Right ()

-- | A count that must fit an 'Int' and stay below 'countCap'.
checkCount :: String -> Word64 -> Either String Int
checkCount ctx v
  | v > countCap =
      Left ("bitcode " ++ ctx ++ ": count too large: " ++ show v)
  | otherwise = Right (fromIntegral v)

-- -- | Note [W277 block depth bound]: 'parseBlock' recursed on every
-- nested @ENTER_SUBBLOCK@ with no bound, so a self-similar chain of
-- 2M nested blocks (24 MB input) grew the parse stack/memory without
-- limit instead of failing closed; the constant-stack notes above
-- cover item\/operand walks but not this recursion. The writer nests
-- at most 3 deep (module -> constants\/function -> items) and real
-- LLVM bitcode comparably shallow, so 128 is generous headroom that
-- still refuses cyclic\/hostile nesting at the bound.
maxBlockDepth :: Int
maxBlockDepth = 128

-- | Refuse a block nesting depth past 'maxBlockDepth'.
checkDepth :: Int -> Either String ()
checkDepth d
  | d > maxBlockDepth =
      Left ("bitcode: block nesting depth exceeds bound: " ++ show d)
  | otherwise = Right ()

-- | An index that must fit an 'Int'.
checkIx :: String -> Word64 -> Either String Int
checkIx ctx v
  | v > fromIntegral (maxBound :: Int) =
      Left ("bitcode " ++ ctx ++ ": index out of range: " ++ show v)
  | otherwise = Right (fromIntegral v)

-- | Total list indexing.
atIx :: [a] -> Int -> String -> Either String a
atIx xs i ctx
  | i < 0 = Left ("bitcode " ++ ctx ++ ": negative index")
  | otherwise = go xs i
  where
    go [] _ = Left ("bitcode " ++ ctx ++ ": index out of range")
    go (y : _) 0 = Right y
    go (_ : ys) n = go ys (n - 1)

-- | Index a dense id list by position (ids from 0).
--
-- Note [B7 indexed environments]: every per-decode value environment
-- ('CEnv', 'GEnv', 'FEnv') stores its id-indexed lists as strict
-- 'Map Int' tables built once per region instead of rescanning and
-- re-measuring lists per operand. The old code recomputed
-- @length@ and walked @atIx@ from the head for every constant,
-- global and instruction operand (quadratic in the value count, and
-- 'resolveAbsF' measured four lists per switch case); indexed
-- lookups are logarithmic and lengths are 'Map.size'. Tables are
-- built with 'indexMap', so ids and order agree exactly with the
-- list indexing they replace.
indexMap :: [a] -> Map Int a
indexMap = Map.fromList . zip [0 ..]

-- | Total indexed lookup.
idxAt :: Map Int a -> String -> Int -> Either String a
idxAt m ctx i = case Map.lookup i m of
  Just x -> Right x
  Nothing -> Left ("bitcode " ++ ctx ++ ": index out of range")

-- | A block id that must fit a 'Word32'.
toWord32 :: String -> Word64 -> Either String Word32
toWord32 ctx w
  | w <= fromIntegral (maxBound :: Word32) = Right (fromIntegral w)
  | otherwise = Left ("bitcode " ++ ctx ++ ": block id out of range")

-- | An @ENTER_SUBBLOCK@ abbreviation width (@1 <= w <= 64@).
checkWidth :: Word64 -> Either String Int
checkWidth w
  | w >= 1 && w <= 64 = Right (fromIntegral w)
  | otherwise = Left "bitcode: bad abbrev width"

-- | A fixed\/VBR abbrev field width (@0 <= w <= 64@).
checkFieldWidth :: Word64 -> Either String Int
checkFieldWidth w
  | w <= 64 = Right (fromIntegral w)
  | otherwise = Left "bitcode: bad abbrev field width"

-- | Parse one abbreviation operand. Array elements are parsed inline;
-- nested arrays are rejected like the writer rejects them.
parseOneOp :: Cursor -> Either String (AOp, Cursor)
parseOneOp c = do
  (isLit, c1) <- BR.readBits 1 c
  if isLit == 1
    then do
      (v, c2) <- BR.readVBR 8 c1
      Right (AOLit v, c2)
    else do
      (enc, c2) <- BR.readBits 3 c1
      case enc of
        1 -> do
          (w, c3) <- BR.readVBR 5 c2
          fw <- checkFieldWidth w
          Right (AOFixed fw, c3)
        2 -> do
          (w, c3) <- BR.readVBR 5 c2
          fw <- checkFieldWidth w
          Right (AOVBR fw, c3)
        3 -> Left "bitcode: nested arrays are not supported"
        4 -> Right (AOChar6, c2)
        5 -> Right (AOBlob, c2)
        _ -> Left ("bitcode: bad abbrev operand encoding: " ++ show enc)

-- | Parse @n@ abbreviation operands. An @Array@ marker consumes one
-- slot; its element type follows inline.
--
-- Note [B3 bounded stack]: every loop over an untrusted count runs in
-- constant stack (tail-recursive accumulator, single 'reverse' at the
-- end). The pre-B3 code consed after the recursive call, so a hostile
-- @DEFINE_ABBREV@ (or record) with hundreds of thousands of operands
-- exhausted the stack instead of failing closed.
parseOps :: Int -> Cursor -> Either String ([AOp], Cursor)
parseOps n c = do
  (revOps, c1) <- go [] n c
  Right (reverse revOps, c1)
  where
    go :: [AOp] -> Int -> Cursor -> Either String ([AOp], Cursor)
    go acc m cur
      | m <= 0 = Right (acc, cur)
      | otherwise = do
          (isLit, c1) <- BR.readBits 1 cur
          if isLit == 1
            then do
              (v, c2) <- BR.readVBR 8 c1
              go (AOLit v : acc) (m - 1) c2
            else do
              (enc, c2) <- BR.readBits 3 c1
              case enc of
                1 -> do
                  (w, c3) <- BR.readVBR 5 c2
                  fw <- checkFieldWidth w
                  go (AOFixed fw : acc) (m - 1) c3
                2 -> do
                  (w, c3) <- BR.readVBR 5 c2
                  fw <- checkFieldWidth w
                  go (AOVBR fw : acc) (m - 1) c3
                3 -> do
                  (elt, c3) <- parseOneOp c2
                  go (AOArray elt : acc) (m - 1) c3
                4 -> go (AOChar6 : acc) (m - 1) c2
                5 -> go (AOBlob : acc) (m - 1) c2
                _ -> Left ("bitcode: bad abbrev operand encoding: " ++ show enc)

-- | Parse a @DEFINE_ABBREV@ body. The first operand must be a literal:
-- it is the abbreviated record code (every writer abbreviation starts
-- with one).
parseAbbrevDef :: Cursor -> Either String (Abbrev, Cursor)
parseAbbrevDef c = do
  (n64, c1) <- BR.readVBR 5 c
  n <- checkCount "abbrev" n64
  (ops, c2) <- parseOps n c1
  case ops of
    (AOLit code : _) -> Right (Abbrev code ops, c2)
    _ -> Left "bitcode: abbrev without leading literal code"

-- | Read @n@ array elements encoded per operand (see Note [B3
-- bounded stack]: constant stack in the element count).
runElems :: AOp -> Int -> Cursor -> Either String ([Word64], Cursor)
runElems _ n c
  | n <= 0 = Right ([], c)
runElems (AOLit lit) n c = Right (replicate n lit, c)
runElems e n c = do
  (revVals, c1) <- go [] n c
  Right (reverse revVals, c1)
  where
    go :: [Word64] -> Int -> Cursor -> Either String ([Word64], Cursor)
    go acc m cur
      | m <= 0 = Right (acc, cur)
      | otherwise = case e of
          AOFixed w -> do
            (v, c1) <- BR.readBits w cur
            go (v : acc) (m - 1) c1
          AOVBR w -> do
            (v, c1) <- BR.readVBR w cur
            go (v : acc) (m - 1) c1
          AOChar6 -> do
            (v, c1) <- BR.readBits 6 cur
            go (v : acc) (m - 1) c1
          AOArray _ ->
            Left "bitcode: nested arrays are not supported"
          AOBlob ->
            Left "bitcode: blob inside array is not supported"

-- | Note [W275 zero-bit operand bound]: array elements of a literal
-- or @Fixed 0@ type (and scalar @Fixed 0@ fields) consume no input
-- bits, so a 3-byte count field could expand a 40-byte input into a
-- multi-gigabyte operand list once a consumer forces the record
-- (w275-s10d probe: 40-byte TRIPLE-record bomb, 1.3 GB RSS). No
-- writer-emittable record carries more than a handful of such
-- placeholder operands (this writer emits none); refuse records
-- whose zero-bit operand count exceeds 'zeroBitCap' before any
-- element list is built.
zeroBitCap :: Int
zeroBitCap = 64

-- | True for abbreviation element types that consume zero bits.
zeroBitElem :: AOp -> Bool
zeroBitElem (AOLit _) = True
zeroBitElem (AOFixed 0) = True
zeroBitElem _ = False

-- | Accumulate a zero-bit operand count, refusing past the cap.
addZeroBit :: Int -> Int -> Either String Int
addZeroBit acc n
  | acc + n > zeroBitCap =
      Left "bitcode: zero-bit operand count exceeds remaining bound"
  | otherwise = Right (acc + n)

-- | Apply an abbreviation: walk its operands, collecting values.
--
-- Note [B7 constant-stack abbreviations]: the walk runs in constant
-- stack (tail-recursive accumulator, single 'reverse' at the end).
-- The pre-B7 code consed after the recursive call, so a hostile
-- @DEFINE_ABBREV@ with thousands of operands exhausted the stack
-- instead of failing closed; the accepted @(values, blob)@ pair is
-- unchanged.
runOps :: [AOp] -> Cursor -> Either String ([Word64], Maybe ByteString, Cursor)
runOps ops0 c0 = go [] 0 ops0 c0
  where
    go :: [Word64] -> Int -> [AOp] -> Cursor
       -> Either String ([Word64], Maybe ByteString, Cursor)
    go acc _ [] c = Right (reverse acc, Nothing, c)
    go acc zb (AOLit _ : ops) c = go acc zb ops c
    go acc zb (AOFixed w : ops) c = do
      (v, c1) <- BR.readBits w c
      zb1 <- addZeroBit zb (if w == 0 then 1 else 0)
      go (v : acc) zb1 ops c1
    go acc zb (AOVBR w : ops) c = do
      (v, c1) <- BR.readVBR w c
      go (v : acc) zb ops c1
    go acc zb (AOChar6 : ops) c = do
      (v, c1) <- BR.readBits 6 c
      go (v : acc) zb ops c1
    go acc zb (AOArray e : ops) c = do
      (n64, c1) <- BR.readVBR 6 c
      n <- checkCount "array" n64
      zb1 <- addZeroBit zb (if zeroBitElem e then n else 0)
      (elems, c2) <- runElems e n c1
      -- Total: explicit strict recursion replaces the former left
      -- fold with identical left-to-right order. It prepends the
      -- forward-ordered elements directly onto the reversed
      -- accumulator (identical to @reverse elems ++ acc@) instead of
      -- allocating a reversed intermediate copy per array operand.
      let prependElems :: [Word64] -> [Word64] -> [Word64]
          prependElems !a [] = a
          prependElems !a (w : ws) = prependElems (w : a) ws
      go (prependElems acc elems) zb1 ops c2
    go acc _ (AOBlob : ops) c = do
      (bs, c1) <- BR.readBlob c
      case ops of
        [] -> Right (reverse acc, Just bs, c1)
        _ -> Left "bitcode: blob must end the abbreviation"

-- | Apply a defined abbreviation to the cursor.
applyAbbrev :: Abbrev -> Cursor -> Either String (Record, Cursor)
applyAbbrev ab c = do
  (nums, blob, c1) <- runOps (abOps ab) c
  Right (Record (abCode ab) nums blob, c1)

-- | Parse an unabbreviated record (see Note [B3 bounded stack]:
-- constant stack in the operand count).
parseUnabbrev :: Cursor -> Either String (Record, Cursor)
parseUnabbrev c = do
  (code, c1) <- BR.readVBR 6 c
  (n64, c2) <- BR.readVBR 6 c1
  n <- checkCount "record" n64
  (revOps, c3) <- readNVBR [] n c2
  Right (Record code (reverse revOps) Nothing, c3)
  where
    readNVBR :: [Word64] -> Int -> Cursor
             -> Either String ([Word64], Cursor)
    readNVBR acc m cur
      | m <= 0 = Right (acc, cur)
      | otherwise = do
          (v, cur1) <- BR.readVBR 6 cur
          readNVBR (v : acc) (m - 1) cur1

-- | Look up an abbreviation id (ids start at 4; see Note [B3
-- abbreviation tables] in @Bitstream@: ids are dense from 4, so the
-- map holds exactly the defined table and a miss is a bad id).
lookupAid :: Map Word64 Abbrev -> Word64 -> Either String Abbrev
lookupAid abMap aid = case Map.lookup aid abMap of
  Just ab -> Right ab
  -- Same refusal text the list scan produced for a missing id (codes
  -- 0-3 never reach this lookup, so the missing case is always an
  -- out-of-range id, never a negative index).
  Nothing -> Left ("bitcode: unknown abbreviation id " ++ show aid
                   ++ ": index out of range")

-- | Parse block items until @END_BLOCK@. Positions are checked against
-- the block end so no record can extend past it.
--
-- Note [B3 abbreviation tables]: the abbreviation table is a 'Map'
-- keyed by id (mirroring the writer side) instead of a snoc-grown
-- list with a linear scan per record. 'nextAid' is the next id to
-- assign; both sides agree ids are dense from 4, so a miss is a bad
-- id and every refusal the list version produced is preserved.
--
-- Note [B7 constant-stack items]: the item walk runs in constant
-- stack (tail-recursive accumulator, single 'reverse' at the
-- @END_BLOCK@). The pre-B7 code consed after the recursive call, so
-- a hostile block with hundreds of thousands of records exhausted
-- the stack instead of failing closed; item order is unchanged.
parseItems
  :: Int -> Word32 -> Int -> Int -> Word64 -> Map Word64 Abbrev -> Cursor
  -> Either String ([Item], Cursor)
parseItems depth bid w end nextAid abMap c = go [] nextAid abMap c
  where
    go :: [Item] -> Word64 -> Map Word64 Abbrev -> Cursor
       -> Either String ([Item], Cursor)
    go acc na am cur
      | BR.cursorPos cur > end =
          Left ("bitcode block " ++ show bid ++ ": record extends past block end")
      | BR.cursorPos cur == end =
          Left ("bitcode block " ++ show bid ++ ": missing END_BLOCK")
      | otherwise = do
          (code, c1) <- BR.readBits w cur
          case code of
            0 -> do
              let c2 = BR.alignTo32 c1
              if BR.cursorPos c2 == end
                then Right (reverse acc, c2)
                else Left ("bitcode block " ++ show bid
                           ++ ": END_BLOCK misaligned")
            1 -> do
              checkDepth (depth + 1)
              (blk, c2) <- parseBlock (depth + 1) c1
              go (ItBlk blk : acc) na am c2
            2 -> do
              (ab, c2) <- parseAbbrevDef c1
              go acc (na + 1) (Map.insert na ab am) c2
            3 -> do
              (rc, c2) <- parseUnabbrev c1
              go (ItRec rc : acc) na am c2
            _ -> do
              ab <- lookupAid am code
              (rc, c2) <- applyAbbrev ab c1
              go (ItRec rc : acc) na am c2

-- | Parse one sub-block. The caller has already consumed the
-- @ENTER_SUBBLOCK@ code with the parent width; the cursor sits at the
-- block-id VBR. Content follows with the block's own width and a fresh
-- abbreviation table.
parseBlock :: Int -> Cursor -> Either String (Block, Cursor)
parseBlock depth c = do
  (bid64, c2) <- BR.readVBR 8 c
  (w64, c3) <- BR.readVBR 4 c2
  bid <- toWord32 "block" bid64
  w <- checkWidth w64
  let c4 = BR.alignTo32 c3
  (nw, c5) <- BR.readBits 32 c4
  let endPos = BR.cursorPos c5 + fromIntegral nw * 32
  if endPos > BR.cursorLimit c5
    then Left ("bitcode block " ++ show bid ++ ": block overruns input")
    else do
      (items, c6) <- parseItems depth bid w endPos 4 Map.empty c5
      Right (Block bid items, c6)

-- | Parse top-level blocks (abbrev width 2) until the input ends.
--
-- Note [B7 constant-stack items]: see 'parseItems'; the top-level
-- walk accumulates blocks in reverse and reverses once at the end.
parseTop :: Cursor -> Either String ([Item], Cursor)
parseTop c0 = go [] c0
  where
    go :: [Item] -> Cursor -> Either String ([Item], Cursor)
    go acc c
      | BR.cursorAtEnd c = Right (reverse acc, c)
      | otherwise = do
          (code, c1) <- BR.readBits 2 c
          case code of
            1 -> do
              (blk, c2) <- parseBlock 1 c1
              go (ItBlk blk : acc) c2
            _ -> Left ("bitcode: unexpected top-level code: " ++ show code)

-- ---------------------------------------------------------------------------
-- * Entry point
-- ---------------------------------------------------------------------------

-- | Raw wrapperless bitcode magic (@\'B\',\'C\',0xC0,0xDE@).
bcMagic :: ByteString
bcMagic = BS.pack [0x42, 0x43, 0xC0, 0xDE]

-- | Name a rejected leading magic: known wrappers\/containers get an
-- explicit message so Darwin\/Mach-O inputs fail strictly instead of
-- being misparsed as a bitstream. Takes up to the first 8 raw bytes.
describeMagic :: [Word8] -> String
describeMagic b
  | take 4 b == [0xDE, 0xC0, 0x17, 0x0B] =
      "LLVM bitcode wrapper (0B17C0DE) is not accepted"
  | take 4 b == [0xCE, 0xFA, 0xED, 0xFE]
      || take 4 b == [0xFE, 0xED, 0xFA, 0xCE] =
      "32-bit Mach-O object is not accepted"
  | take 4 b == [0xCF, 0xFA, 0xED, 0xFE]
      || take 4 b == [0xFE, 0xED, 0xFA, 0xCF] =
      "64-bit Mach-O object is not accepted"
  | take 4 b == [0xCA, 0xFE, 0xBA, 0xBE] =
      "Mach-O fat binary is not accepted"
  | b == [0x21, 0x3C, 0x61, 0x72, 0x63, 0x68, 0x3E, 0x0A] =
      "archive container is not accepted"
  | take 4 b == [0x7F, 0x45, 0x4C, 0x46] =
      "ELF object is not accepted"
  | otherwise = "expected 42 43 C0 DE"

-- | Decode LLVM bitcode bytes to an 'LlvmModule'. The leading magic is
-- checked against the raw bytes (strictly wrapperless bitcode only:
-- LLVM wrappers and Darwin\/Mach-O containers are rejected).
thawBitcode :: ByteString -> Either String LlvmModule
thawBitcode bs
  | BS.length bs < 4 || BS.take 4 bs /= bcMagic =
      Left ("bitcode: bad magic ("
            ++ describeMagic (BS.unpack (BS.take 8 bs)) ++ ")")
  | otherwise = do
      (_, c0) <- BR.readBits 32 (BR.cursorFromByteString bs)
      (items, c1) <- parseTop c0
      if not (BR.cursorAtEnd c1)
        then Left "bitcode: trailing data after top-level blocks"
        else interpretTop items

-- | Interpret top-level items: identification, module, string table.
interpretTop :: [Item] -> Either String LlvmModule
interpretTop items = do
  blks <- mapM asBlock items
  let withId i = [ b | b <- blks, blkId b == i ]
      others = [ blkId b | b <- blks
               , blkId b /= 0 && blkId b /= 13
               , blkId b /= 8 && blkId b /= 23 ]
  case others of
    (x : _) | x == blkMetadata -> do
      -- See Note [W280 VALUE_SYMTAB bounds]: validate the records,
      -- then refuse by name (the W278 METADATA_BLOCK text is kept in
      -- the message for the established oracle).
      case [ b | b <- blks, blkId b == blkValueSymtab ] of
        (b : _) -> decValueSymtab b
        [] -> Left "bitcode: VALUE_SYMTAB_BLOCK is not supported (top level)"
      Left "bitcode: VALUE_SYMTAB_BLOCK is not supported (top level; METADATA_BLOCK id 14)"
    (x : _) -> Left ("bitcode: unknown top-level block: " ++ show x)
    [] -> do
      modul <- exactlyOne "MODULE_BLOCK" (withId blkModule)
      stabBlk <- exactlyOne "STRTAB_BLOCK" (withId blkStrtab)
      stab <- decStrtab stabBlk
      decodeModule modul stab
  where
    asBlock :: Item -> Either String Block
    asBlock (ItBlk b) = Right b
    asBlock (ItRec _) = Left "bitcode: record at top level"
    exactlyOne :: String -> [Block] -> Either String Block
    exactlyOne ctx [] = Left ("bitcode: missing " ++ ctx)
    exactlyOne _ [b] = Right b
    exactlyOne ctx _ = Left ("bitcode: duplicate " ++ ctx)

-- | Note [W280 VALUE_SYMTAB bounds]: block 14 is the
-- @VALUE_SYMTAB_BLOCK@ in LLVM 16-21 (module-level @FNENTRY@ records
-- carry a value id and a name offset; function-level @ENTRY@ records
-- carry a value id and inline name bytes), previously refused here
-- only under the W278 @METADATA_BLOCK@ name with no record validation
-- at all. The writer never emits a value symtab (names ride the
-- @STRTAB_BLOCK@ slices on the global\/function records), so this
-- reader validates the records strictly and then refuses the block
-- by name instead of silently skipping it: truncated entries and
-- @FNENTRY@ records missing their name offset, value ids past
-- 'countCap', offsets past 'maxBound' Int, name bytes past 255,
-- blob records, nested sub-blocks and unknown record codes all fail
-- closed with a named error, so a future accept-path cannot inherit
-- unchecked ids from this walk.
decValueSymtab :: Block -> Either String ()
decValueSymtab blk = go (blkItems blk)
  where
    go :: [Item] -> Either String ()
    go [] = Right ()
    go (ItBlk b : _) =
      Left ("bitcode: VALUE_SYMTAB_BLOCK: unexpected subblock "
            ++ show (blkId b))
    go (ItRec r : rest)
      | Just _ <- recBlob r =
          Left "bitcode: VALUE_SYMTAB_BLOCK: blob record is not a VST entry"
      | otherwise = case recCode r of
          1 -> case recNums r of
                 (vidW : nameWs)
                   | not (null nameWs) -> do
                       _ <- checkCount "VST value id" vidW
                       _ <- opBytes nameWs
                       go rest
                 _ -> Left "bitcode: VALUE_SYMTAB_BLOCK: truncated ENTRY record"
          2 -> case recNums r of
                 [vidW, offW] -> do
                   _ <- checkCount "VST value id" vidW
                   _ <- checkIx "VST offset" offW
                   go rest
                 [_] -> Left "bitcode: VALUE_SYMTAB_BLOCK: truncated VST offset"
                 _ -> Left "bitcode: VALUE_SYMTAB_BLOCK: bad FNENTRY record"
          c -> Left ("bitcode: VALUE_SYMTAB_BLOCK: unknown record code "
                     ++ show c)

-- | The string table holds exactly one blob record.
decStrtab :: Block -> Either String ByteString
decStrtab blk = case blkItems blk of
  [ItRec r] -> case (recCode r, recNums r, recBlob r) of
    (1, [], Just bs) -> Right bs
    _ -> Left "bitcode: STRTAB_BLOCK must hold one blob record"
  _ -> Left "bitcode: STRTAB_BLOCK must hold one blob record"

-- ---------------------------------------------------------------------------
-- * Small decoders
-- ---------------------------------------------------------------------------

-- | A string-table slice bound: offset and length name a subrange
-- of a table of the given size. The subtraction form cannot overflow:
-- the pre-B3 @o + l@ sum wrapped past 'maxBound', so an out-of-range
-- slice was misread (a truncated name, or a bogus empty name) instead
-- of refused.
sliceOK :: Int -> Int -> Int -> Bool
sliceOK size o l = l >= 0 && o >= 0 && l <= size - o

-- | Slice a string-table entry and decode it to a 'String'.
strSlice :: ByteString -> Word64 -> Word64 -> Either String String
strSlice stab off len = do
  o <- checkIx "string offset" off
  l <- checkIx "string length" len
  checkStringLen "string table slice" l
  if sliceOK (BS.length stab) o l
    then Right (map (chr . fromIntegral) (BS.unpack (BS.take l (BS.drop o stab))))
    else Left "bitcode: string table slice out of range"

-- | Operand bytes to a 'String' (triple, layout, section, filename).
opBytes :: [Word64] -> Either String String
opBytes ws = do
  checkStringLen "string record" (length ws)  -- See Note [W278 string and paramattr bounds]
  mapM byteChar ws
  where
    byteChar :: Word64 -> Either String Char
    byteChar w
      -- Note [W277 string byte bound]: string-record operands are
      -- bytes (the writer emits one @Word64@ per byte, and LLVM
      -- reads them back as @char@). Accepting full Unicode scalars
      -- let a flipped TRIPLE\/DATALAYOUT operand smuggle codepoints
      -- past 255 into a decoded module that no byte-oriented
      -- consumer (including this writer's own triple check) can
      -- re-encode; refuse them here instead.
      | w <= 0xFF = Right (chr (fromIntegral w))
      | otherwise = Left "bitcode: string byte out of range"

-- | Look up a type id in a 'GEnv' table.
geTypeAt :: GEnv -> Word64 -> Either String LlvmType
geTypeAt ge w = do
  i <- checkIx "type id" w
  idxAt (geTypes ge) "type id" i

-- | Look up a type id in a 'CEnv' table.
ceTypeAt :: CEnv -> Word64 -> Either String LlvmType
ceTypeAt ce w = do
  i <- checkIx "type id" w
  idxAt (ceTypes ce) "type id" i

-- | Decode an alignment exponent (@0@ is none, else @2^(w-1)@).
decAlign :: String -> Word64 -> Either String (Maybe Int)
decAlign ctx w
  | w == 0 = Right Nothing
  | w >= 1 && w <= 63 = Right (Just (1 `shiftL` (fromIntegral w - 1)))
  | otherwise = Left ("bitcode " ++ ctx ++ ": bad alignment")

-- | Bit-1 is the @is-constant@ flag of a @GLOBALVAR@ properties word.
decIsConst :: Word64 -> Bool
decIsConst w = (w .&. 1) == 1

-- | Linkage codes (matches @getEncodedLinkage@).
decLinkage :: Word64 -> Either String Linkage
decLinkage w = case w of
  0 -> Right LExternal
  16 -> Right LWeakAny
  2 -> Right LAppending
  3 -> Right LInternal
  18 -> Right LLinkOnceAny
  7 -> Right LExternalWeak
  8 -> Right LCommon
  9 -> Right LPrivate
  17 -> Right LWeakOdr
  19 -> Right LLinkOnceOdr
  12 -> Right LAvailableExternally
  _ -> Left ("bitcode: unknown linkage: " ++ show w)

-- | Visibility codes.
decVisibility :: Word64 -> Either String Visibility
decVisibility w = case w of
  0 -> Right VDefault
  1 -> Right VHidden
  2 -> Right VProtected
  _ -> Left ("bitcode: unknown visibility: " ++ show w)

-- | @unnamed_addr@ codes.
decUnnamedAddr :: Word64 -> Either String UnnamedAddr
decUnnamedAddr w = case w of
  0 -> Right UANone
  1 -> Right UAGlobal
  2 -> Right UALocal
  _ -> Left ("bitcode: unknown unnamed_addr: " ++ show w)

-- | Calling-convention ids.
--
-- Note [W287 CC and type-record bounds]: 'decCallConv' narrowed any
-- word through 'fromIntegral' into a (possibly negative) 'Int', so a
-- hostile @FUNCTION@\/@CALL@ word past @maxBound Int@ decoded to a
-- nonsense convention a downstream consumer could not refuse; it is
-- now range-checked like every other id. The same hole existed in
-- 'decType': @ARRAY@\/@VECTOR@ lengths, opaque-pointer address
-- spaces, struct packed flags and function vararg flags were taken
-- unchecked (a huge-element array or address space thawed happily
-- and died, or wrapped, in later passes). Lengths and address
-- spaces now cap at 'countCap' (the writer refuses the same bound,
-- so writer-emitted modules are unaffected) and the flags refuse
-- past @1@, exactly the writer's spelling.
-- | Largest accepted unnamed calling-convention id (See Note [W290
-- CCInfo packing bound] in @LlvmBitcodeWriter@).
maxCallConv :: Word64
maxCallConv = 8191

-- Note [W290 CCInfo packing bound]: 'decCallConv' range-checked only
-- against @maxBound Int@, so a hostile convention word such as
-- @2^40@ thawed into a 'CCOther' the writer happily re-encoded even
-- though no LLVM reader accepts it and @(cc << 1)@ in CALL @CCInfo@
-- overlaps flag bits 14-16. Unnamed conventions now cap at
-- 'maxCallConv' (8191), mirroring the writer's refusal; every real
-- LLVM convention id is far below it.
decCallConv :: Word64 -> Either String CallConv
decCallConv w = case w of
  0 -> Right CCC
  8 -> Right CCFast
  10 -> Right CCGhc
  18 -> Right CCTail
  _ | w > maxCallConv ->
        Left ("bitcode: calling convention exceeds bound: " ++ show w)
    | otherwise -> CCOther <$> checkIx "calling convention" w

-- | Atomic ordering codes.
decOrdering :: Word64 -> Either String AtomicOrdering
decOrdering w = case w of
  2 -> Right AOMonotonic
  3 -> Right AOAcquire
  4 -> Right AORelease
  5 -> Right AOAcqRel
  6 -> Right AOSeqCst
  _ -> Left ("bitcode: unknown atomic ordering: " ++ show w)

-- | Sync scope ids.
decSyncScope :: Word64 -> Either String SyncScope
decSyncScope w = case w of
  0 -> Right SyncSingleThread
  1 -> Right SyncSystem
  _ -> Left ("bitcode: unknown sync scope: " ++ show w)

-- | RMW operation codes.
decRMWOp :: Word64 -> Either String RMWOp
decRMWOp w = case w of
  0 -> Right RMWXchg
  1 -> Right RMWAdd
  2 -> Right RMWSub
  3 -> Right RMWAnd
  4 -> Right RMWNand
  5 -> Right RMWOr
  6 -> Right RMWXor
  7 -> Right RMWMax
  8 -> Right RMWMin
  9 -> Right RMWUMax
  10 -> Right RMWUMin
  _ -> Left ("bitcode: unknown RMW op: " ++ show w)

-- | Cast opcode numbers (matches @CastOpcodes@).
decCastOp :: Word64 -> Either String CastOp
decCastOp w = case w of
  0 -> Right CTrunc
  1 -> Right CZExt
  2 -> Right CSExt
  3 -> Right CFPToUI
  4 -> Right CFPToSI
  5 -> Right CUIToFP
  6 -> Right CSIToFP
  7 -> Right CFPTrunc
  8 -> Right CFPExt
  9 -> Right CPtrToInt
  10 -> Right CIntToPtr
  11 -> Right CBitCast
  _ -> Left ("bitcode: unknown cast op: " ++ show w)

-- ---------------------------------------------------------------------------
-- * Module structure
-- ---------------------------------------------------------------------------

-- Block ids.
blkModule, blkParamAttr, blkParamAttrGroup :: Word32
blkModule = 8
blkParamAttr = 9
blkParamAttrGroup = 10

blkConstants, blkFunction, blkIdent, blkTypeNew, blkStrtab :: Word32
blkConstants = 11
blkFunction = 12
blkIdent = 13
blkTypeNew = 17
blkStrtab = 23

blkSummary :: Word32
blkSummary = 20

-- | @VALUE_SYMTAB_BLOCK@ (See Note [W280 VALUE_SYMTAB bounds]):
-- validated by 'decValueSymtab' and refused by name at every level.
-- The historical @blkMetadata@ name for id 14 is retained as an
-- alias because the W278 oracle names its refusal text.
blkValueSymtab, blkMetadata :: Word32
blkValueSymtab = 14
blkMetadata = 14

-- | Raw module records: names resolved, operand words kept.
data RawGlobal = RawGlobal
  { rgName :: !String
  , rgOps  :: ![Word64]
  }

data RawFunc = RawFunc
  { rfName   :: !String
  , rfOps    :: ![Word64]
  , rfProto  :: !Bool
  }

data RawAlias = RawAlias
  { raName :: !String
  , raOps  :: ![Word64]
  }

-- | Accumulated module-level content.
data RawMod = RawMod
  { rmVersion  :: !(Maybe [Word64])
  , rmTriple   :: !(Maybe String)
  , rmLayout   :: !(Maybe String)
  , rmSource   :: !(Maybe String)
  , rmSections :: ![String]
  , rmGlobals  :: ![RawGlobal]
  , rmFuncs    :: ![RawFunc]
  , rmAliases  :: ![RawAlias]
  , rmConstItems :: ![Item]
  , rmFuncBlks :: ![Block]
  , rmSummary  :: !Bool
  , rmTypeBlk  :: !(Maybe Block)
  , rmGrpBlk   :: !(Maybe Block)
  , rmAttrBlk  :: !(Maybe Block)
  }

emptyRaw :: RawMod
emptyRaw = RawMod
  { rmVersion = Nothing
  , rmTriple = Nothing
  , rmLayout = Nothing
  , rmSource = Nothing
  , rmSections = []
  , rmGlobals = []
  , rmFuncs = []
  , rmAliases = []
  , rmConstItems = []
  , rmFuncBlks = []
  , rmSummary = False
  , rmTypeBlk = Nothing
  , rmGrpBlk = Nothing
  , rmAttrBlk = Nothing
  }

-- | Walk the module block: collect raw records, remember sub-blocks.
--
-- Note [B3 linear walk]: every collected list is consed in reverse
-- arrival order (no snoc appends: the old @xs ++ [x]@ made the walk
-- quadratic in the global\/function count) and 'orientRaw' reverses
-- each list back exactly once in 'decodeModule'.
--
-- Note [W187 nested block ids]: the writer emits exactly the block
-- ids handled below (plus @BLOCKINFO@\/identification husks, which
-- carry no module content and skip). Any other nested id -- a
-- bit-flipped constants\/function id, a foreign metadata block, or
-- trailing garbage -- refuses loudly instead of silently dropping a
-- constants block or a function body: the pre-W187 walker skipped
-- every unknown sub-block, so corrupt input decoded to a wrong
-- module instead of failing closed. 'partitionConsts' below
-- applies the same closed set inside function bodies.
walkMod :: ByteString -> RawMod -> [Item] -> Either String RawMod
walkMod _ rm [] = Right rm
walkMod stab rm (ItRec r : rest) = case recCode r of
  1 -> dupCheck "VERSION" (rmVersion rm) (recNums r) $ \v ->
         walkMod stab (rm { rmVersion = Just v }) rest
  2 -> do
    s <- opBytes (recNums r)
    dupStr "TRIPLE" (rmTriple rm) s $ \s1 ->
      walkMod stab (rm { rmTriple = Just s1 }) rest
  3 -> do
    s <- opBytes (recNums r)
    dupStr "DATALAYOUT" (rmLayout rm) s $ \s1 ->
      walkMod stab (rm { rmLayout = Just s1 }) rest
  5 -> do
    s <- opBytes (recNums r)
    walkMod stab (rm { rmSections = s : rmSections rm }) rest
  7 -> case recNums r of
    ops | length ops == 20 -> do
      name <- globalName stab ops
      walkMod stab (rm { rmGlobals = RawGlobal name ops : rmGlobals rm }) rest
    _ -> Left "bitcode module block: GLOBALVAR record must have 20 operands"
  8 -> case recNums r of
    ops | length ops == 21 -> do
      name <- globalName stab ops
      let proto = case drop 4 ops of
            (p : _) -> p /= 0
            [] -> False
      walkMod stab (rm { rmFuncs = RawFunc name ops proto : rmFuncs rm }) rest
    _ -> Left "bitcode module block: FUNCTION record must have 21 operands"
  14 -> case recNums r of
    ops | length ops == 13 -> do
      name <- globalName stab ops
      walkMod stab (rm { rmAliases = RawAlias name ops : rmAliases rm }) rest
    _ -> Left "bitcode module block: ALIAS record must have 13 operands"
  16 -> do
    s <- opBytes (recNums r)
    dupStr "SOURCE_FILENAME" (rmSource rm) s $ \s1 ->
      walkMod stab (rm { rmSource = Just s1 }) rest
  c -> Left ("bitcode module block: unknown record code " ++ show c)
  where
    dupCheck :: String -> Maybe [Word64] -> [Word64]
             -> ([Word64] -> Either String RawMod) -> Either String RawMod
    dupCheck ctx prev v k = case prev of
      Just _ -> Left ("bitcode module block: duplicate " ++ ctx)
      Nothing -> k v
    dupStr :: String -> Maybe String -> String
           -> (String -> Either String RawMod) -> Either String RawMod
    dupStr ctx prev v k = case prev of
      Just _ -> Left ("bitcode module block: duplicate " ++ ctx)
      Nothing -> k v
walkMod stab rm (ItBlk b : rest)
  | blkId b == blkTypeNew = case rmTypeBlk rm of
      Just _ -> Left "bitcode: duplicate TYPE_BLOCK"
      Nothing -> walkMod stab (rm { rmTypeBlk = Just b }) rest
  | blkId b == blkParamAttrGroup = case rmGrpBlk rm of
      Just _ -> Left "bitcode: duplicate PARAMATTR_GROUP_BLOCK"
      Nothing -> walkMod stab (rm { rmGrpBlk = Just b }) rest
  | blkId b == blkParamAttr = case rmAttrBlk rm of
      Just _ -> Left "bitcode: duplicate PARAMATTR_BLOCK"
      Nothing -> walkMod stab (rm { rmAttrBlk = Just b }) rest
  | blkId b == blkConstants =
      walkMod stab (rm { rmConstItems = reverse (blkItems b)
                                          ++ rmConstItems rm }) rest
  | blkId b == blkFunction =
      walkMod stab (rm { rmFuncBlks = b : rmFuncBlks rm }) rest
  | blkId b == blkSummary =
      walkMod stab (rm { rmSummary = True }) rest
  | blkId b == blkValueSymtab = do
      -- See Note [W280 VALUE_SYMTAB bounds]: validate, then refuse.
      decValueSymtab b
      Left "bitcode: VALUE_SYMTAB_BLOCK is not supported (module block; METADATA_BLOCK id 14)"
  | blkId b == 0 || blkId b == blkIdent =
      -- A nested @BLOCKINFO@\/identification husk carries no module
      -- content; it is structurally parsed already and skipped.
      walkMod stab rm rest
  | otherwise =
      -- See Note [W187 nested block ids]: fail closed on corrupt ids.
      Left ("bitcode module block: unknown nested block "
            ++ show (blkId b))

-- | The name of a global\/function\/alias record (strtab offset+length).
globalName :: ByteString -> [Word64] -> Either String String
globalName stab ops = case ops of
  (off : len : _) -> do
    name <- strSlice stab off len
    if null name
      then Left "bitcode: empty global name"
      else Right name
  _ -> Left "bitcode: record too short for a name"

-- ---------------------------------------------------------------------------
-- * Types
-- ---------------------------------------------------------------------------

-- | Note [W279 type cycles and expansion]: a non-opaque struct
-- (or array\/vector\/function) entry may only reference earlier
-- entries, so a self\/forward reference is a cyclic type and is
-- refused by name instead of looping a later structural walk.
-- Backward references still form a DAG: {@code t(n+1) = {t(n),t(n)}}
-- expands exponentially and a 5000-deep vector chain recurses
-- without bound in 'Eq'\/'Show' and the writer's type collection,
-- so each entry carries depth\/expanded-size metrics computed once
-- from its immediate components and capped at decode time.
--
-- | Decode @TYPE_BLOCK_NEW@: @NUMENTRY@ followed by type records.
--
-- Note [B7 indexed type table]: types accumulate in an id-keyed
-- 'Map' (constant-time snoc, logarithmic reference) instead of a
-- snoc-grown list. The old @acc ++ [t]@ snoc copied the whole table
-- per entry and every forward reference walked it from the head
-- (quadratic in the type count); table order and the @NUMENTRY@
-- check are unchanged.
decTypes :: Block -> Either String (Map Int LlvmType)
decTypes blk = case blkItems blk of
  (ItRec n : rest) | recCode n == 1 -> case recNums n of
    [countW] -> do
      count <- checkCount "type entries" countW
      m <- go Map.empty Map.empty 0 rest
      if Map.size m == count
        then Right (Map.map (\(t, _, _) -> t) m)
        else Left "bitcode type block: NUMENTRY mismatch"
    _ -> Left "bitcode type block: bad NUMENTRY record"
  _ -> Left "bitcode type block: missing NUMENTRY"
  where
    -- See Note [W279 type cycles and expansion]: the metrics map
    -- rides beside the type map so each entry's depth/expanded size
    -- is computed once from its immediate components (never by
    -- re-walking the shared component trees).
    go :: Map Int (LlvmType, Int, Int) -> Map Int (Int, Int) -> Int -> [Item]
       -> Either String (Map Int (LlvmType, Int, Int))
    go m _ _ [] = Right m
    go _ _ _ (ItBlk b : _) =
      Left ("bitcode type block: unexpected subblock " ++ show (blkId b))
    go m met next (ItRec r : rest) = do
      t <- decType (lookAt countRef m met next) r
      let (_, d, s) = t
      go (Map.insert next t m) (Map.insert next (d, s) met) (next + 1) rest
    countRef = case blkItems blk of
      (ItRec n : _) | recCode n == 1 -> case recNums n of
        [countW] -> either (const 0) id (checkCount "type entries" countW)
        _ -> 0
      _ -> 0
    lookAt :: Int -> Map Int (LlvmType, Int, Int) -> Map Int (Int, Int)
           -> Int -> Word64 -> Either String (LlvmType, Int, Int)
    lookAt count m met next w = do
      i <- checkIx "type id" w
      if i >= count
        then Left ("bitcode type block: type id out of range: " ++ show i)
        else if i >= next
          then Left ("bitcode type block: cyclic type reference: entry "
                     ++ show next ++ " references type " ++ show i
                     ++ " (self or forward reference)")
          else case (Map.lookup i m, Map.lookup i met) of
            (Just (t, d, s), Just _) -> Right (t, d, s)
            _ -> Left "bitcode type block: type id out of range"

-- | Bounds on a decoded type's nesting depth and expanded node
-- count (see Note [W279 type cycles and expansion]). Writer-emitted
-- types are shallow (well under 32 deep, hundreds of nodes); the
-- caps refuse hostile DAGs long before any structural traversal
-- ('Eq'/'Show'/writer type collection) can expand them.
maxTypeDepth, maxTypeSize :: Int
maxTypeDepth = 128
maxTypeSize = 65536

-- | Leaf/composite metrics: @(depth, expanded size)@ with the size
-- saturated just past the cap so adversarial sums stay exact enough
-- to refuse without overflow.
typeLeaf :: a -> (a, Int, Int)
typeLeaf t = (t, 1, 1)

typeComp :: (Int, Int) -> [(Int, Int)] -> Either String (Int, Int)
typeComp (d0, s0) kids
  | depth > maxTypeDepth =
      Left ("bitcode type block: type nesting depth exceeds bound: "
            ++ show depth)
  | size > maxTypeSize =
      Left ("bitcode type block: expanded type size exceeds bound: "
            ++ show size)
  | otherwise = Right (depth, size)
  where
    depth = foldl max (d0 + 1) (map (+ 1) (map fst kids))
    sat x = if x > maxTypeSize then maxTypeSize + 1 else x
    size = foldl (\acc (_, s) -> sat (acc + s)) (sat (s0 + 1)) kids

-- | Decode one type record; earlier entries are referenced by id.
-- Returns the type with its @(depth, expanded size)@ metrics.
decType :: (Word64 -> Either String (LlvmType, Int, Int)) -> Record
        -> Either String (LlvmType, Int, Int)
decType look r = case recCode r of
  2 -> needNone r >> Right (typeLeaf TyVoid)
  3 -> needNone r >> Right (typeLeaf TyFloat)
  4 -> needNone r >> Right (typeLeaf TyDouble)
  5 -> needNone r >> Right (typeLeaf TyLabel)
  16 -> needNone r >> Right (typeLeaf TyMetadata)
  7 -> case recNums r of
    [w] | w >= 1 && w <= 16777216 -> Right (typeLeaf (TyInt (fromIntegral w)))
    _ -> Left "bitcode type block: bad INTEGER record"
  11 -> case recNums r of
    -- See Note [W287 CC and type-record bounds].
    [n, _] | n > countCap ->
      Left ("bitcode type block: array length exceeds bound: " ++ show n)
    [n, e] -> do
      (et, d, s) <- look e
      (d1, s1) <- typeComp (0, 0) [(d, s)]
      Right (TyArray n et, d1, s1)
    _ -> Left "bitcode type block: bad ARRAY record"
  12 -> case recNums r of
    [n, _] | n > countCap ->
      Left ("bitcode type block: vector length exceeds bound: " ++ show n)
    [n, e] -> do
      (et, d, s) <- look e
      (d1, s1) <- typeComp (0, 0) [(d, s)]
      Right (TyVector n et, d1, s1)
    _ -> Left "bitcode type block: bad VECTOR record"
  25 -> case recNums r of
    [a] -> do
      i <- checkIx "address space" a
      if fromIntegral i > countCap
        then Left ("bitcode type block: address space exceeds bound: " ++ show i)
        else Right (typeLeaf (if i == 0 then TyPtr else TyPtrAddr i))
    _ -> Left "bitcode type block: bad OPAQUEPOINTER record"
  18 -> case recNums r of
    (p : _) | p > 1 ->
      Left ("bitcode type block: bad packed flag: " ++ show p)
    (p : es) -> do
      ks <- mapM look es
      (d1, s1) <- typeComp (0, 0) [(d, s) | (_, d, s) <- ks]
      Right (TyStruct (p /= 0) [t | (t, _, _) <- ks], d1, s1)
    [] -> Left "bitcode type block: bad STRUCT record"
  21 -> case recNums r of
    (va : _ : _) | va > 1 ->
      Left ("bitcode type block: bad vararg flag: " ++ show va)
    (va : rt : ps) -> do
      kret <- look rt
      kps <- mapM look ps
      (d1, s1) <- typeComp (0, 0) [(d, s) | (_, d, s) <- kret : kps]
      Right (TyFun (tOf kret) [t | (t, _, _) <- kps] (va /= 0), d1, s1)
    _ -> Left "bitcode type block: bad FUNCTION record"
  c -> Left ("bitcode type block: unknown record code " ++ show c)
  where
    tOf :: (LlvmType, Int, Int) -> LlvmType
    tOf (t, _, _) = t
    needNone :: Record -> Either String ()
    needNone rec
      | null (recNums rec) = Right ()
      | otherwise =
          Left ("bitcode type block: unexpected operands for code "
                ++ show (recCode rec))

-- ---------------------------------------------------------------------------
-- * Attributes
-- ---------------------------------------------------------------------------

-- | Decode one enum attribute kind.
decEnumAttr :: Word64 -> Either String LlvmAttr
decEnumAttr k = case k of
  18 -> Right ANounwind
  17 -> Right ANoreturn
  14 -> Right ANoInline
  2 -> Right AAlwaysInline
  9 -> Right ANoAlias
  39 -> Right ANonNull
  21 -> Right AReadOnly
  20 -> Right AReadNone
  52 -> Right AWriteOnly
  60 -> Right AImmarg
  11 -> Right ACapturesNone
  62 -> Right ANoFree
  61 -> Right AWillReturn
  53 -> Right ASpeculatable
  63 -> Right ANosync
  71 -> Right ANoCallback
  34 -> Right AZeroExt
  24 -> Right ASignExt
  33 -> Left "bitcode: uwtable attribute needs a value"
  1 -> Left "bitcode: align attribute needs a value"
  _ -> Left ("bitcode: unknown attribute kind: " ++ show k)

-- | Decode one attribute from an item list: @[0, kind]@ or @[1, kind, val]@.
decAttr :: [Word64] -> Either String (LlvmAttr, [Word64])
decAttr (0 : k : rest) = do
  a <- decEnumAttr k
  Right (a, rest)
decAttr (1 : k : v : rest) = case k of
  -- See Note [W278 string and paramattr bounds]: valued words are
  -- range-checked before any narrowing conversion, so a wrapping
  -- @Word64@ cannot smuggle a negative\/huge 'Int' into the AST.
  33 | v <= 2 -> Right (AUwtable (fromIntegral v), rest)
  33 -> Left ("bitcode: bad uwtable value: " ++ show v)
  1 -> do
    a <- attrAlignVal v
    Right (AAlign a, rest)
  _ -> Left ("bitcode: unknown valued attribute kind: " ++ show k)
decAttr _ = Left "bitcode: malformed attribute encoding"

-- | An @align@ attribute value: a positive power of two fitting an
-- 'Int' (the writer's own emission rule; see Note [W278 string and
-- paramattr bounds]).
attrAlignVal :: Word64 -> Either String Int
attrAlignVal v
  | v == 0 || v .&. (v - 1) /= 0 =
      Left ("bitcode: bad attribute align value: " ++ show v)
  | otherwise = checkIx "attribute align" v
    >>= \a -> if a > 0 && a .&. (a - 1) == 0
              then Right a
              else Left ("bitcode: bad attribute align value: " ++ show v)

-- | Decode a whole encoded attribute list.
--
-- Note [B7 constant-stack attributes]: the walk runs in constant
-- stack (tail-recursive accumulator, single 'reverse' at the end).
-- The pre-B7 code consed after the recursive call, so a hostile
-- attribute group with thousands of entries exhausted the stack
-- instead of failing closed; the decoded list is unchanged.
decAttrs :: [Word64] -> Either String [LlvmAttr]
decAttrs ws0 = reverse <$> go [] ws0
  where
    go :: [LlvmAttr] -> [Word64] -> Either String [LlvmAttr]
    go acc [] = Right acc
    go acc ws = do
      (a, rest) <- decAttr ws
      go (a : acc) rest

-- | A paramattr group index: @0@ (return), @4294967295@ (function,
-- mirroring 'attrFunIndex'), or a 1-based parameter index below
-- 'countCap' (see Note [W278 string and paramattr bounds]).
checkAttrIndex :: Word64 -> Either String Int
checkAttrIndex w
  | w == 0 || w == 4294967295 = Right (fromIntegral w)
  | w >= 1 && w <= countCap = Right (fromIntegral w)
  | otherwise = Left ("bitcode: bad attribute index: " ++ show w)

-- | Decode @PARAMATTR_GROUP_BLOCK@: @ENTRY@ records @[gid, index, ...]@.
--
-- See Note [W278 string and paramattr bounds]: group ids must be the
-- dense 1-based sequence the writer emits, the index must be a legal
-- attribute position, and an entry must carry at least one attribute;
-- anything else is refused instead of being silently dropped later.
decGroups :: Block -> Either String (Map Int (Int, [LlvmAttr]))
decGroups blk = go Map.empty 1 (blkItems blk)
  where
    go :: Map Int (Int, [LlvmAttr]) -> Int -> [Item]
       -> Either String (Map Int (Int, [LlvmAttr]))
    go m _ [] = Right m
    go _ _ (ItBlk b : _) =
      Left ("bitcode paramattr-group block: unexpected subblock "
            ++ show (blkId b))
    go m expected (ItRec r : rest)
      | recCode r == 3 = case recNums r of
          (gidW : idxW : items) -> do
            gid <- checkIx "attribute group id" gidW
            if gid /= expected
              then Left ("bitcode paramattr-group block: non-sequential group id "
                         ++ show gid ++ " (expected " ++ show expected ++ ")")
              else Right ()
            idx <- checkAttrIndex idxW
            if null items
              then Left "bitcode paramattr-group block: empty attribute group"
              else Right ()
            attrs <- decAttrs items
            go (Map.insert gid (idx, attrs) m) (expected + 1) rest
          _ -> Left "bitcode paramattr-group block: bad ENTRY record"
      | otherwise = Left ("bitcode paramattr-group block: unknown record code "
                          ++ show (recCode r))

-- | Decode @PARAMATTR_BLOCK@: @ENTRY@ records list group ids.
--
-- See Note [W278 string and paramattr bounds]: lists must be non-empty
-- and reference existing groups exactly once (the writer never emits
-- an empty list, a dangling id, or a repeated group).
decLists :: Map Int (Int, [LlvmAttr]) -> Block -> Either String (Map Int [Int])
decLists groups blk = go Map.empty 1 (blkItems blk)
  where
    go :: Map Int [Int] -> Int -> [Item] -> Either String (Map Int [Int])
    go m _ [] = Right m
    go _ _ (ItBlk b : _) =
      Left ("bitcode paramattr block: unexpected subblock "
            ++ show (blkId b))
    go m lid (ItRec r : rest)
      | recCode r == 2 = do
          if null (recNums r)
            then Left "bitcode paramattr block: empty attribute list"
            else Right ()
          gids <- mapM (checkIx "attribute group id") (recNums r)
          checkGids Map.empty gids
          go (Map.insert lid gids m) (lid + 1) rest
      | otherwise = Left ("bitcode paramattr block: unknown record code "
                          ++ show (recCode r))
    checkGids :: Map Int () -> [Int] -> Either String ()
    checkGids _ [] = Right ()
    checkGids seen (g : gs)
      | g < 1 || not (Map.member g groups) =
          Left ("bitcode paramattr block: unknown attribute group: " ++ show g)
      | Map.member g seen =
          Left ("bitcode paramattr block: duplicate attribute group in list: " ++ show g)
      | otherwise = checkGids (Map.insert g () seen) gs

-- ---------------------------------------------------------------------------
-- * Constants
-- ---------------------------------------------------------------------------

-- | The sign-rotation inverse: even words halve, odd words negate.
unrot :: Word64 -> Integer
unrot w
  | even w = toInteger (w `div` 2)
  | otherwise = -(toInteger (w `div` 2))

-- | Inverse of @signRotWord@: undo the 64-bit wrap rotation.
unrotWord :: Word64 -> Integer
unrotWord w
  | w < 0x8000000000000000 = toInteger w `div` 2
  | otherwise = (toInteger (maxBound :: Word64) + 2 - toInteger w) `div` 2

-- | Constant decoding environment. @ceLower@ is the fixed lower id
-- region (module constants while decoding function constants, empty
-- for module constants); @ceGap@ counts the value ids between @ceLower@
-- and @ceDone@ that name no constant (function arguments while decoding
-- function constants, zero for module constants); @ceDone@ is the
-- growing region.
--
-- Id-indexed tables are 'Map Int' (see Note [B7 indexed
-- environments]); @ceGap@ stays a plain count.
data CEnv = CEnv
  { ceTypes :: !(Map Int LlvmType)
  , ceNames :: !(Map Int String)
  , ceLower :: !(Map Int (LlvmType, LlvmConst))
  , ceGap   :: !Int
  , ceDone  :: !(Map Int (LlvmType, LlvmConst))
  , ceNext  :: !Int
  }

-- | Resolve an absolute id to its @(type, constant)@ pair. Ids below
-- the name count are globals ('ConstGlobalAddr' of pointer type).
resolveAbsC :: CEnv -> Int -> Either String (LlvmType, LlvmConst)
resolveAbsC ce absId
  | absId < 0 = Left "bitcode: negative value id"
  | absId < nN = do
      name <- idxAt (ceNames ce) "global id" absId
      Right (TyPtr, ConstGlobalAddr name)
  | absId < nN + nL =
      idxAt (ceLower ce) "module constant id" (absId - nN)
  | absId < nN + nL + ceGap ce =
      Left ("bitcode: constant id names a function argument: "
            ++ show absId)
  | otherwise =
      case Map.lookup (absId - nN - nL - ceGap ce)
                      (ceDone ce) of
        Just tc -> Right tc
        Nothing -> Left ("bitcode: constant id out of range: " ++ show absId)
  where
    nN = Map.size (ceNames ce)
    nL = Map.size (ceLower ce)

-- | Append a decoded constant to the growing region.
appendConst :: CEnv -> (LlvmType, LlvmConst) -> CEnv
appendConst ce tc =
  ce { ceDone = Map.insert (ceNext ce) tc (ceDone ce)
     , ceNext = ceNext ce + 1
     }

-- | Decode one constants block. @SETTYPE@ selects the current site
-- type; every other record decodes one @(type, constant)@ pair.
decConstItems
  :: CEnv -> Maybe LlvmType -> [Item] -> Either String [(LlvmType, LlvmConst)]
decConstItems ce cur items = do
  ce1 <- go ce cur items
  mapM (lookupDone ce1) [0 .. ceNext ce1 - 1]
  where
    lookupDone :: CEnv -> Int -> Either String (LlvmType, LlvmConst)
    lookupDone ce1 i = case Map.lookup i (ceDone ce1) of
      Just tc -> Right tc
      Nothing -> Left "bitcode: internal constant numbering gap"
    go :: CEnv -> Maybe LlvmType -> [Item] -> Either String CEnv
    go c _ [] = Right c
    go _ _ (ItBlk b : _) =
      Left ("bitcode constants block: unexpected subblock "
            ++ show (blkId b))
    go c curTy (ItRec r : rest)
      | recCode r == 1 = case recNums r of
          [tidW] -> do
            t <- ceTypeAt c tidW
            go c (Just t) rest
          _ -> Left "bitcode constants block: bad SETTYPE record"
      | otherwise = do
          t <- maybe (Left "bitcode: constant without SETTYPE") Right curTy
          constant <- decConstRec c t r
          go (appendConst c (t, constant)) (Just t) rest

-- | Check that a record carries no blob (writer constants never do).
needNoBlob :: String -> Record -> Either String ()
needNoBlob ctx r = case recBlob r of
  Nothing -> Right ()
  Just _ -> Left ("bitcode " ++ ctx ++ ": unexpected blob")

-- | Decode one constant record under its site type.
decConstRec :: CEnv -> LlvmType -> Record -> Either String LlvmConst
decConstRec ce site r = do
  needNoBlob "constants block" r
  case recCode r of
    2 -> needNone >> Right ConstNull
    3 -> needNone >> Right ConstUndef
    26 -> needNone >> Right ConstPoison
    4 -> case recNums r of
      [v] -> case site of
        TyInt w | w <= 64 -> Right (ConstInt site (unrot v))
        _ -> Left "bitcode: INTEGER constant with non-small-int type"
      _ -> Left "bitcode: bad INTEGER record"
    5 -> case site of
      TyInt w | w > 64 -> do
        let nwords = (w + 63) `div` 64
        if length (recNums r) /= nwords
          then Left "bitcode: bad WIDE_INTEGER record"
          else Right (ConstInt site (wideVal (recNums r)))
      _ -> Left "bitcode: WIDE_INTEGER constant with small-int type"
    6 -> case (site, recNums r) of
      (TyFloat, [b]) | b <= 0xFFFFFFFF ->
        Right (ConstFloat (castWord32ToFloat (fromIntegral b)))
      (TyDouble, [b]) ->
        Right (ConstDouble (castWord64ToDouble b))
      _ -> Left "bitcode: bad FLOAT record"
    7 -> decAggregate ce site (recNums r)
    8 -> case site of
      TyArray _ (TyInt 8) ->
        Right (ConstDataArray site (map toInteger (recNums r)))
      TyVector _ (TyInt 8) ->
        Right (ConstDataArray site (map toInteger (recNums r)))
      _ -> Left "bitcode: STRING constant with non-i8 type"
    9 -> do
      bytes <- mapM checkByte (recNums r)
      let actual = TyArray (fromIntegral (length bytes) + 1) (TyInt 8)
      if site == actual
        then Right (ConstCString (BS.pack bytes))
        else Left "bitcode: CSTRING constant type mismatch"
    10 -> case recNums r of
      [opc, a, b] -> do
        (_, ca) <- resolveAbsC ce =<< checkIx "constant id" a
        (_, cb) <- resolveAbsC ce =<< checkIx "constant id" b
        case opc of
          0 -> Right (ConstAdd ca cb)
          1 -> Right (ConstSub ca cb)
          _ -> Left ("bitcode: unsupported constexpr binop: " ++ show opc)
      _ -> Left "bitcode: bad CE_BINOP record"
    11 -> case recNums r of
      [opc, styW, opW] -> do
        sty <- ceTypeAt ce styW
        op <- checkIx "constant id" opW
        (rt, c) <- resolveAbsC ce op
        if rt /= sty
          then Left "bitcode: constexpr cast source type mismatch"
          else case opc of
            -- The writer records the operand type explicitly; the
            -- destination type is the constant's own site type
            -- (@CST_CODE_CAST@ carries no destination operand).
            11 -> Right (ConstBitCast site c)
            9 -> Right (ConstPtrToInt site c)
            10 -> Right (ConstIntToPtr site c)
            0 -> Right (ConstTrunc site c)
            _ -> Left ("bitcode: unsupported constexpr cast: " ++ show opc)
      _ -> Left "bitcode: bad CE_CAST record"
    22 -> decData site (recNums r)
    32 -> decConstGep ce site (recNums r)
    c -> Left ("bitcode constants block: unknown record code " ++ show c)
  where
    needNone :: Either String ()
    needNone = case recNums r of
      [] -> Right ()
      _ -> Left ("bitcode: unexpected operands for code "
                 ++ show (recCode r))
    -- Note [B7 strict wide words]: the pre-B7 recursion rebuilt
    -- its power with @(^)@ per word and stacked pending additions;
    -- a strict left fold with a running power is linear in the word
    -- count with the identical sum.
    wideVal :: [Word64] -> Integer
    wideVal ws0 = go 0 1 ws0
      where
        go :: Integer -> Integer -> [Word64] -> Integer
        go acc _ [] = acc
        go acc pw (w : ws) =
          let acc' = acc + unrotWord w * pw
              pw' = pw * 18446744073709551616
          in acc' `seq` pw' `seq` go acc' pw' ws

-- | A record operand byte.
checkByte :: Word64 -> Either String Word8
checkByte w
  | w <= 0xFF = Right (fromIntegral w)
  | otherwise = Left "bitcode: byte operand out of range"

-- | Decode an aggregate constant: element ids resolved under the site
-- type's element types.
decAggregate :: CEnv -> LlvmType -> [Word64] -> Either String LlvmConst
decAggregate ce site ids = case site of
  TyArray _ et -> ConstArray <$> mapM (decChild et) ids
  TyVector _ et -> ConstVector <$> mapM (decChild et) ids
  TyStruct _ ets
    | length ets == length ids -> ConstStruct <$> mapM decPairTy (zip ets ids)
    | otherwise -> Left "bitcode: struct constant shape mismatch"
  _ -> Left "bitcode: AGGREGATE constant with non-aggregate type"
  where
    decChild :: LlvmType -> Word64 -> Either String LlvmConst
    decChild et w = do
      i <- checkIx "constant id" w
      (rt, c) <- resolveAbsC ce i
      if rt == et
        then Right c
        else Left "bitcode: aggregate element type mismatch"
    decPairTy :: (LlvmType, Word64) -> Either String LlvmConst
    decPairTy (et, w) = decChild et w

-- | Decode a @DATA@ constant: raw sequential words.
decData :: LlvmType -> [Word64] -> Either String LlvmConst
decData site ws = case site of
  TyArray _ (TyInt 8) -> Right (ConstDataArray site (map toInteger ws))
  TyVector _ (TyInt 8) -> Right (ConstDataArray site (map toInteger ws))
  TyArray _ (TyInt w) | w `elem` [16, 32, 64] ->
    Right (ConstDataArray site (map toInteger ws))
  TyVector _ (TyInt w) | w `elem` [16, 32, 64] ->
    Right (ConstDataArray site (map toInteger ws))
  TyArray _ TyFloat -> mapM wordToFloat ws >>= floatData
  TyVector _ TyFloat -> mapM wordToFloat ws >>= floatData
  TyArray _ TyDouble -> mapM wordToDouble ws >>= doubleData
  TyVector _ TyDouble -> mapM wordToDouble ws >>= doubleData
  _ -> Left "bitcode: DATA constant with unsupported element type"
  where
    wordToFloat :: Word64 -> Either String Integer
    wordToFloat w
      | w <= 0xFFFFFFFF =
          -- The writer emits @floatBits (fromInteger v)@, so
          -- writer-produced words always decode to integral floats and
          -- 'truncate' inverts the encoding exactly on those inputs.
          Right (truncate (castWord32ToFloat (fromIntegral w)) :: Integer)
      | otherwise = Left "bitcode: float data word out of range"
    wordToDouble :: Word64 -> Either String Integer
    wordToDouble w =
      Right (truncate (castWord64ToDouble w) :: Integer)
    floatData :: [Integer] -> Either String LlvmConst
    floatData vs = Right (ConstDataArray site vs)
    doubleData :: [Integer] -> Either String LlvmConst
    doubleData vs = Right (ConstDataArray site vs)

-- | Decode a @CE_GEP@ constant: @[srcty, inbounds, (ty, id)...]@. The
-- writer records the source element type as the first operand (see
-- @LlvmBitcodeWriter@ @CST_CODE_CE_GEP@ emission), which is independent
-- of the constant's own (pointer) site type.
decConstGep :: CEnv -> LlvmType -> [Word64] -> Either String LlvmConst
decConstGep ce site ws = case ws of
  (sW : inbW : rest) -> do
    s <- ceTypeAt ce sW
    case site of
      TyPtr -> Right ()
      TyPtrAddr _ -> Right ()
      _ -> Left "bitcode: constexpr GEP with non-pointer site type"
    revIdxs <- decPairs [] rest
    case reverse revIdxs of
      [] -> Left "bitcode: constexpr GEP without base"
      [_] -> Left "bitcode: constexpr GEP without indices"
      ((bt, b) : is) -> do
        case bt of
          TyPtr -> Right ()
          TyPtrAddr _ -> Right ()
          _ -> Left "bitcode: constexpr GEP base with non-pointer type"
        -- See Note [W279 GEP index bounds]: constexpr indices may
        -- use any integer width, but descent bounds still apply.
        checkConstGepIdxs s is
        Right (ConstGep (inbW /= 0) s b (map snd is))
  _ -> Left "bitcode: bad CE_GEP record"
  where
    decPairs :: [(LlvmType, LlvmConst)] -> [Word64]
             -> Either String [(LlvmType, LlvmConst)]
    decPairs acc [] = Right acc
    decPairs _ [_] = Left "bitcode: bad CE_GEP record"
    decPairs acc (tW : iW : more) = do
      t <- ceTypeAt ce tW
      i <- checkIx "constant id" iW
      (rt, c) <- resolveAbsC ce i
      if rt /= t
        then Left "bitcode: constexpr GEP operand type mismatch"
        else decPairs ((t, c) : acc) more
    checkConstGepIdxs :: LlvmType -> [(LlvmType, LlvmConst)] -> Either String ()
    checkConstGepIdxs st idxs0 = case idxs0 of
      [] -> Left "bitcode: constexpr GEP without indices"
      ((t0, _c0) : rest) -> requireIntTy t0 >> go st rest
      where
        requireIntTy (TyInt _) = Right ()
        requireIntTy _ = Left "bitcode: constexpr GEP index with non-integer type"
        go _ [] = Right ()
        go (TyStruct _ ets) ((t, c) : rest) = do
          requireIntTy t
          e <- structFieldC ets c
          go e rest
        go (TyArray _ e) ((t, _c) : rest) = requireIntTy t >> go e rest
        go (TyVector _ e) ((t, _c) : rest) = requireIntTy t >> go e rest
        go _ _ = Left "bitcode: constexpr GEP index past scalar type"
        structFieldC ets (ConstInt (TyInt _) k)
          | k >= 0 && k < toInteger (length ets) =
              atIx ets (fromIntegral k) "constexpr GEP struct index"
          | otherwise =
              Left ("bitcode: constexpr GEP struct index out of range: "
                    ++ show k)
        structFieldC ets ConstNull = atIx ets 0 "constexpr GEP struct index"
        structFieldC ets ConstZeroInit =
          atIx ets 0 "constexpr GEP struct index"
        structFieldC _ _ =
          Left "bitcode: constexpr GEP struct index is not a constant integer"

-- ---------------------------------------------------------------------------
-- * Globals, functions, aliases
-- ---------------------------------------------------------------------------

-- | Module decoding environment (everything but bodies).
--
-- Id-indexed tables are 'Map Int' (see Note [B7 indexed
-- environments]).
data GEnv = GEnv
  { geTypes    :: !(Map Int LlvmType)
  , geGroups   :: !(Map Int (Int, [LlvmAttr]))
  , geLists    :: !(Map Int [Int])
  , geSections :: !(Map Int String)
  , geNames    :: !(Map Int String)
  , geConsts   :: !(Map Int (LlvmType, LlvmConst))
  }

-- | Resolve an absolute module value id to a @(type, constant)@ pair.
resolveAbsM :: GEnv -> Int -> Either String (LlvmType, LlvmConst)
resolveAbsM ge absId
  | absId < 0 = Left "bitcode: negative value id"
  | absId < nN = do
      name <- idxAt (geNames ge) "global id" absId
      Right (TyPtr, ConstGlobalAddr name)
  | absId < nN + nC =
      idxAt (geConsts ge) "module constant id" (absId - nN)
  | otherwise = Left ("bitcode: value id out of range: " ++ show absId)
  where
    nN = Map.size (geNames ge)
    nC = Map.size (geConsts ge)

-- | Resolve an attribute-list id to its groups (0 is empty).
attrGroups :: GEnv -> Word64 -> Either String [Int]
attrGroups ge lidW
  | lidW == 0 = Right []
  | otherwise = do
      lid <- checkIx "attribute list id" lidW
      case Map.lookup lid (geLists ge) of
        Just gids -> Right gids
        Nothing -> Left ("bitcode: unknown attribute list: " ++ show lid)

-- | Look up the attributes of one group.
groupAttrs :: GEnv -> Int -> Either String (Int, [LlvmAttr])
groupAttrs ge gid = case Map.lookup gid (geGroups ge) of
  Just pair -> Right pair
  Nothing -> Left ("bitcode: unknown attribute group: " ++ show gid)

-- | Section id to name (0 is none).
decSection :: GEnv -> Word64 -> Either String (Maybe String)
decSection ge secW
  | secW == 0 = Right Nothing
  | otherwise = do
      i <- checkIx "section id" secW
      Just <$> idxAt (geSections ge) "section id" (i - 1)

-- | Decode a @GLOBALVAR@ record (20 operands).
decGlobal :: GEnv -> RawGlobal -> Either String LlvmGlobal
decGlobal ge rg = case rgOps rg of
  [_, _, tyW, vf, initW, lnkW, alW, secW, visW, _, unW,
   _, _, _, attrW, _, _, _, _, _] -> do
    ty <- geTypeAt ge tyW
    initC <- case initW of
      0 -> Right Nothing
      _ -> do
        i <- checkIx "constant id" (initW - 1)
        (it, c) <- resolveAbsM ge i
        if it == ty
          then Right (Just c)
          else Left "bitcode: global initializer type mismatch"
    lnk <- decLinkage lnkW
    mal <- decAlign "global" alW
    sec <- decSection ge secW
    vis <- decVisibility visW
    un <- decUnnamedAddr unW
    gids <- attrGroups ge attrW
    attrs <- concat <$> mapM (groupFnAttrs ge) gids
    Right LlvmGlobal
      { globName = rgName rg
      , globLinkage = lnk
      , globVisibility = vis
      , globIsConst = decIsConst vf
      , globType = ty
      , globInit = initC
      , globSection = sec
      , globAlign = mal
      , globUnnamedAddr = un
      , globAttrs = attrs
      }
  _ -> Left "bitcode: GLOBALVAR record must have 20 operands"

-- | Function-index attribute groups of a global.
groupFnAttrs :: GEnv -> Int -> Either String [LlvmAttr]
groupFnAttrs ge gid = do
  (idx, attrs) <- groupAttrs ge gid
  if idx == attrFunIndex
    then Right attrs
    else Right []

-- | The function index used inside attribute groups.
attrFunIndex :: Int
attrFunIndex = 4294967295

-- | Split attribute groups into return, parameter, and function sets.
--
-- Note [B7 single-pass attribute sets]: groups file into an
-- index-keyed map in one left-to-right pass instead of rescanning
-- the pair list per queried index (quadratic in the parameter
-- count). Chunks file reversed and flip back at lookup, so each
-- index spells the same concatenation order as the old
-- per-index filter.
splitAttrSets :: GEnv -> [Int] -> Int -> Either String ([LlvmAttr], [[LlvmAttr]], [LlvmAttr])
splitAttrSets ge gids nParams = do
  pairs <- mapM (groupAttrs ge) gids
  -- Total: explicit strict recursion replaces the former left fold
  -- with identical left-to-right order.
  let filed :: Map Int [LlvmAttr]
      filed = fileAll Map.empty pairs
      file m (j, as) = Map.insertWith (++) j (reverse as) m
      fileAll :: Map Int [LlvmAttr] -> [(Int, [LlvmAttr])] -> Map Int [LlvmAttr]
      fileAll !m [] = m
      fileAll !m (p : ps) = fileAll (file m p) ps
      atIdx i = reverse (Map.findWithDefault [] i filed)
      params = [ atIdx i | i <- [1 .. nParams] ]
  Right (atIdx 0, params, atIdx attrFunIndex)

-- | Decode a @FUNCTION@ record (21 operands) to its declaration part.
decFuncDecl
  :: GEnv -> RawFunc
  -> Either String ([(LlvmType, [LlvmAttr])], [LlvmAttr], [LlvmAttr],
                   LlvmType, LlvmType, CallConv, Maybe (LlvmType, LlvmConst),
                   Linkage, Visibility, Maybe String, Maybe Int, UnnamedAddr)
decFuncDecl ge rf = case rfOps rf of
  [_, _, ftyW, ccW, _, lnkW, attrW, alW, secW, visW, _,
   unW, _, _, _, prefixW, _, _, _, _, _] -> do
    fty <- geTypeAt ge ftyW
    (ret, ps) <- case fty of
      TyFun r args _ -> Right (r, args)
      _ -> Left "bitcode: FUNCTION record with non-function type"
    gids <- attrGroups ge attrW
    (retA, paramAs, fnA) <- splitAttrSets ge gids (length ps)
    prefixC <- case prefixW of
      0 -> Right Nothing
      _ -> do
        i <- checkIx "constant id" (prefixW - 1)
        Just <$> resolveAbsM ge i
    lnk <- decLinkage lnkW
    mal <- decAlign "function" alW
    sec <- decSection ge secW
    vis <- decVisibility visW
    un <- decUnnamedAddr unW
    cc <- decCallConv ccW
    let params = zip ps paramAs
    Right (params, retA, fnA, ret, fty, cc, prefixC,
           lnk, vis, sec, mal, un)
  _ -> Left "bitcode: FUNCTION record must have 21 operands"

-- | Decode an @ALIAS@ record (13 operands).
decAlias :: GEnv -> RawAlias -> Either String LlvmAlias
decAlias ge ra = case raOps ra of
  [_, _, tyW, _, targetW, lnkW, visW, _, _, unW, _, _, _] -> do
    ty <- geTypeAt ge tyW
    targetI <- checkIx "alias target" targetW
    target <- idxAt (geNames ge) "alias target" targetI
    lnk <- decLinkage lnkW
    vis <- decVisibility visW
    un <- decUnnamedAddr unW
    Right LlvmAlias
      { aliasName = raName ra
      , aliasLinkage = lnk
      , aliasVisibility = vis
      , aliasType = ty
      , aliasTarget = target
      , aliasUnnamedAddr = un
      }
  _ -> Left "bitcode: ALIAS record must have 13 operands"

-- | Restore arrival order after 'walkMod': the walker conses every
-- list (see Note [B3 linear walk]), so each collected list is
-- reversed back exactly once here. Value-id order (globals,
-- functions, constants, sections, blocks) is unchanged.
orientRaw :: RawMod -> RawMod
orientRaw rm = rm
  { rmSections = reverse (rmSections rm)
  , rmGlobals = reverse (rmGlobals rm)
  , rmFuncs = reverse (rmFuncs rm)
  , rmAliases = reverse (rmAliases rm)
  , rmConstItems = reverse (rmConstItems rm)
  , rmFuncBlks = reverse (rmFuncBlks rm)
  }

-- | Total duplicate-symbol check over globals, functions and
-- aliases (strict explicit recursion, no partial Prelude calls).
checkDupNames :: [String] -> Either String ()
checkDupNames = go Map.empty
  where
    go _ [] = Right ()
    go seen (n : rest)
      | Map.member n seen =
          Left ("bitcode: duplicate symbol name: " ++ show n)
      | otherwise = go (Map.insert n () seen) rest

-- | Assemble the module from its raw parts.
decodeModule :: Block -> ByteString -> Either String LlvmModule
decodeModule blk stab = do
  rm <- orientRaw <$> walkMod stab emptyRaw (blkItems blk)
  case rmVersion rm of
    Just [2] -> Right ()
    _ -> Left "bitcode: MODULE_BLOCK must declare VERSION = [2]"
  types <- maybe (Left "bitcode: missing TYPE_BLOCK") decTypes (rmTypeBlk rm)
  groups <- maybe (Right Map.empty) decGroups (rmGrpBlk rm)
  lists <- maybe (Right Map.empty) (decLists groups) (rmAttrBlk rm)
  let names = indexMap
        (map rgName (rmGlobals rm)
         ++ map rfName (rmFuncs rm)
         ++ map raName (rmAliases rm))
      ce0 = CEnv types names Map.empty 0 Map.empty 0
  consts <- decConstItems ce0 Nothing (rmConstItems rm)
  let ge = GEnv types groups lists
            (indexMap (rmSections rm)) names (indexMap consts)
  globals <- mapM (decGlobal ge) (rmGlobals rm)
  aliases <- mapM (decAlias ge) (rmAliases rm)
  funcs <- decFuncList ge (rmFuncs rm) (rmFuncBlks rm)
  -- Refuse duplicate symbol names: the writer rejects them
  -- ('checkDuplicateSymbols'), so accepting them here would hand
  -- back a module the round-trip bar cannot re-encode.
  checkDupNames (map globName globals ++ map funName funcs
                 ++ map aliasName aliases)
  Right LlvmModule
    { modTriple = maybe "" id (rmTriple rm)
    , modDataLayout = maybe "" id (rmLayout rm)
    , modSourceFile = maybe "" id (rmSource rm)
    , modGlobals = globals
    , modAliases = aliases
    , modFuncs = funcs
    , modThinLtoSummary = rmSummary rm
    }

-- ---------------------------------------------------------------------------
-- * Function bodies
-- ---------------------------------------------------------------------------

-- | Function decoding environment.
--
-- Id-indexed tables are 'Map Int' (see Note [B7 indexed
-- environments]).
data FEnv = FEnv
  { feMod      :: !GEnv
  , feFConsts  :: !(Map Int (LlvmType, LlvmConst))
  , feArgTys   :: !(Map Int LlvmType)
  , feBase     :: !Int
  , feBlocks   :: !Int
  , feInstTys  :: !(Map Int LlvmType)
  , feInstNext :: !Int
  }

-- | Absolute id of the first function-local value (first result).
funcBase :: FEnv -> Int
funcBase fe = feBase fe + Map.size (feArgTys fe) + Map.size (feFConsts fe)

-- | Inverse of @relId@: unsigned wrap subtraction. The flag reports a
-- forward reference (@rel > nextId@), which carries an explicit type
-- word in pair positions.
--
-- Note [W280 forward operand id bound]: a forward reference names an
-- instruction defined later in the same function, so its distance
-- past @nextId@ is bounded by the function's remaining instructions
-- -- far below 'countCap' for every legitimate input. The pre-W280
-- decoder accepted forward ids up to @maxBound Int@ at this point
-- (a wrapped word naming a result ~10^18 instructions ahead) and
-- only refused them much later as a generic dangling reference;
-- refuse the absurd distance here, at the operand.
relAbs :: Int -> Word64 -> Either String (Int, Bool)
relAbs nextId r = do
  let n = toInteger nextId
      rr = toInteger r
      big = 18446744073709551616 :: Integer
      a = if rr <= n then n - rr else n + (big - rr)
  if a > toInteger (maxBound :: Int)
    then Left "bitcode: value id out of range"
    else if rr > n && big - rr > toInteger countCap
      then Left "bitcode: forward value id out of range"
      else Right (fromIntegral a, rr > n)

-- | True for the null-like constants, whose type comes from context.
isNullLike :: LlvmConst -> Bool
isNullLike ConstNull = True
isNullLike ConstUndef = True
isNullLike ConstPoison = True
isNullLike ConstZeroInit = True
isNullLike _ = False

-- | A global used at pointer type decodes to 'TyPtr'.
checkPtr :: LlvmType -> Either String ()
checkPtr TyPtr = Right ()
checkPtr (TyPtrAddr _) = Right ()
checkPtr _ = Left "bitcode: global used at non-pointer type"

-- | Make a value from a decoded constant in a typed operand position.
-- Null-like constants decode to plain 'ValConst' (the expected type is
-- the ascription, exactly as the writer's operand canonicalization
-- strips 'ValConstTy'); untyped positions keep their ascription via
-- 'toValAbsUnknown'. Both spellings re-encode identically.
mkConstVal :: LlvmType -> (LlvmType, LlvmConst) -> Either String (LlvmValue, LlvmType)
mkConstVal expected (t, c)
  | t == expected = Right (ValConst c, expected)
  | otherwise = Left "bitcode: constant type mismatch"

-- | Resolve an absolute id to a value of the expected type. Forward
-- ids (at or past the next result id) become 'ValTmp'.
toValAbs :: FEnv -> LlvmType -> Int -> Either String (LlvmValue, LlvmType)
toValAbs fe expected absId
  | absId < nN = do
      name <- idxAt (geNames (feMod fe)) "global id" absId
      checkPtr expected
      Right (ValGlobal name, TyPtr)
  | absId < nN + nC = do
      tc <- idxAt (geConsts (feMod fe)) "module constant id" (absId - nN)
      mkConstVal expected tc
  | absId < feBase fe =
      Left ("bitcode: value id in module gap: " ++ show absId)
  | absId < feBase fe + nA = do
      t <- idxAt (feArgTys fe) "argument id" (absId - feBase fe)
      if t == expected
        then Right (ValArg (absId - feBase fe), t)
        else Left "bitcode: argument type mismatch"
  | absId < funcBase fe = do
      tc <- idxAt (feFConsts fe)
              "function constant id" (absId - feBase fe - nA)
      mkConstVal expected tc
  | otherwise = do
      let k = absId - funcBase fe
      t <- case Map.lookup k (feInstTys fe) of
        Just tk ->
          if tk == expected
            then Right tk
            else Left "bitcode: instruction result type mismatch"
        Nothing -> Right expected
      Right (ValTmp k, t)
  where
    nN = Map.size (geNames (feMod fe))
    nC = Map.size (geConsts (feMod fe))
    nA = Map.size (feArgTys fe)

-- | Resolve an absolute id where the type is inferred from the target.
-- Null-like constants keep their recorded type ascription: the writer
-- only numbers them for untyped positions when ascribed ('ValConstTy'),
-- so the ascription is exactly what the original carried.
toValAbsUnknown :: FEnv -> Int -> Either String (LlvmValue, LlvmType)
toValAbsUnknown fe absId
  | absId < nN = do
      name <- idxAt (geNames (feMod fe)) "global id" absId
      Right (ValGlobal name, TyPtr)
  | absId < nN + nC = do
      (t, c) <- idxAt (geConsts (feMod fe)) "module constant id" (absId - nN)
      if isNullLike c
        then Right (ValConstTy t c, t)
        else Right (ValConst c, t)
  | absId < feBase fe =
      Left ("bitcode: value id in module gap: " ++ show absId)
  | absId < feBase fe + nA = do
      t <- idxAt (feArgTys fe) "argument id" (absId - feBase fe)
      Right (ValArg (absId - feBase fe), t)
  | absId < funcBase fe = do
      (t, c) <- idxAt (feFConsts fe)
                  "function constant id" (absId - feBase fe - nA)
      if isNullLike c
        then Right (ValConstTy t c, t)
        else Right (ValConst c, t)
  | otherwise = do
      let k = absId - funcBase fe
      case Map.lookup k (feInstTys fe) of
        Just t -> Right (ValTmp k, t)
        Nothing -> Left "bitcode: forward reference without type"
  where
    nN = Map.size (geNames (feMod fe))
    nC = Map.size (geConsts (feMod fe))
    nA = Map.size (feArgTys fe)

-- | Decode one pair operand (@[rel]@, plus @[type]@ when forward).
-- A known expected type is checked; 'Nothing' accepts the type word
-- (or the inferred type) unchecked for callers that verify later.
decPairMaybe
  :: FEnv -> Int -> Maybe LlvmType -> [Word64]
  -> Either String ((LlvmValue, LlvmType), [Word64])
decPairMaybe _ _ _ [] = Left "bitcode: truncated record"
decPairMaybe fe nextId mt (r : rest) = do
  (absId, fwd) <- relAbs nextId r
  if fwd
    then case rest of
      (tw : rest1) -> do
        ty <- geTypeAt (feMod fe) tw
        case mt of
          Just expected
            | ty /= expected ->
                Left "bitcode: forward reference type mismatch"
          _ -> Right ((ValTmp (absId - funcBase fe), ty), rest1)
      [] -> Left "bitcode: truncated forward reference"
    else case mt of
      Just expected -> do
        vt <- toValAbs fe expected absId
        Right (vt, rest)
      Nothing -> do
        vt <- toValAbsUnknown fe absId
        Right (vt, rest)

-- | Decode one pair operand with a known expected type.
decPair
  :: FEnv -> Int -> LlvmType -> [Word64]
  -> Either String ((LlvmValue, LlvmType), [Word64])
decPair fe nextId expected ws = decPairMaybe fe nextId (Just expected) ws

-- | Decode one single operand (@[rel]@, never a type word).
decSingle
  :: FEnv -> Int -> LlvmType -> [Word64]
  -> Either String ((LlvmValue, LlvmType), [Word64])
decSingle _ _ _ [] = Left "bitcode: truncated record"
decSingle fe nextId expected (r : rest) = do
  (absId, _) <- relAbs nextId r
  vt <- toValAbs fe expected absId
  Right (vt, rest)

-- | Decode a run of inferred-type pair operands. Forward references
-- carry an explicit type word (the writer emits one); it is accepted
-- and checked by 'decPairMaybe' (see Note [B3 bounded stack]).
decOperandList :: FEnv -> Int -> [Word64] -> Either String [LlvmValue]
decOperandList fe nextId ws = map fst <$> decTypedOperandList fe nextId ws

-- | Like 'decOperandList' but keeps each operand's type (needed to
-- validate GEP index descent; see Note [W279 GEP index bounds]).
decTypedOperandList
  :: FEnv -> Int -> [Word64] -> Either String [(LlvmValue, LlvmType)]
decTypedOperandList fe nextId ws = do
  (revVals, _) <- go [] ws
  Right (reverse revVals)
  where
    go :: [(LlvmValue, LlvmType)] -> [Word64]
       -> Either String ([(LlvmValue, LlvmType)], [Word64])
    go acc [] = Right (acc, [])
    go acc cur = do
      (vt, rest) <- decPairMaybe fe nextId Nothing cur
      go (vt : acc) rest

-- | Block index to generated name. The writer never emits names, so
-- the reader generates them: the entry block is @entry@ (as
-- @llvm-dis@ prints it) and later blocks are @bb1@, @bb2@, ... Every
-- writer-emitted single-block function uses @entry@, so those thaw
-- back to the exact original.
blkName :: FEnv -> Word64 -> Either String String
blkName fe w = do
  i <- checkIx "block id" w
  if i >= 0 && i < feBlocks fe
    then Right (blockLabel i)
    else Left "bitcode: unknown block"

-- | Generated block label by block index.
blockLabel :: Int -> String
blockLabel 0 = "entry"
blockLabel i = "bb" ++ show i

-- | Alignment that must be present.
decAlignNZ :: String -> Word64 -> Either String (Maybe Int)
decAlignNZ ctx w
  | w == 0 = Left ("bitcode " ++ ctx ++ ": missing alignment")
  | otherwise = decAlign ctx w

-- | Alignment that must be present (atomic loads and stores require one).
decAlignReq :: String -> Word64 -> Either String Int
decAlignReq ctx w = do
  mal <- decAlignNZ ctx w
  case mal of
    Just al -> Right al
    Nothing -> Left ("bitcode " ++ ctx ++ ": missing alignment")

-- | Vector element type.
vecElem :: LlvmType -> Either String LlvmType
vecElem (TyVector _ et) = Right et
vecElem _ = Left "bitcode: expected vector type"

-- | Descend an aggregate type along indices.
descendTypeE :: LlvmType -> [Int] -> Either String LlvmType
descendTypeE t [] = Right t
descendTypeE (TyStruct _ elts) (i : is) = do
  e <- atIx elts i "aggregate index"
  descendTypeE e is
descendTypeE (TyArray _ et) (_ : is) = descendTypeE et is
descendTypeE _ (_ : _) = Left "bitcode: cannot index into type"

-- | True for float types (scalars and vectors of them).
isFloatTy :: LlvmType -> Bool
isFloatTy TyFloat = True
isFloatTy TyDouble = True
isFloatTy (TyVector _ et) = isFloatTy et
isFloatTy _ = False

-- | True for integer types (scalars and vectors of them).
isIntTy :: LlvmType -> Bool
isIntTy (TyInt _) = True
isIntTy (TyVector _ et) = isIntTy et
isIntTy _ = False

-- | Binary opcode by operand type (int and float overloads share codes).
decBinopOp :: LlvmType -> Word64 -> Either String Binop
decBinopOp ty opc
  | isFloatTy ty = case opc of
      0 -> Right BFAdd
      1 -> Right BFSub
      2 -> Right BFMul
      4 -> Right BFDiv
      6 -> Right BFRem
      _ -> Left ("bitcode: bad float binop: " ++ show opc)
  | isIntTy ty = case opc of
      0 -> Right BAdd
      1 -> Right BSub
      2 -> Right BMul
      3 -> Right BUDiv
      4 -> Right BSDiv
      5 -> Right BURem
      6 -> Right BSRem
      7 -> Right BShl
      8 -> Right BLShr
      9 -> Right BAShr
      10 -> Right BAnd
      11 -> Right BOr
      12 -> Right BXor
      _ -> Left ("bitcode: bad integer binop: " ++ show opc)
  | otherwise = Left "bitcode: BINOP with non-arithmetic type"

-- | Overflow\/exact flag word. Bit 0 is @exact@ on the exact-capable
-- operators ('BUDiv', 'BSDiv', 'BLShr', 'BAShr') and @nuw@ elsewhere:
-- the writer (like LLVM's own reader) shares the bit because no
-- operator is both overflowing and exact.
decOvFlags :: Binop -> Word64 -> Either String [OverflowFlag]
decOvFlags op w
  | w .&. complement 3 /= 0 = Left "bitcode: bad overflow flags"
  | otherwise =
      Right ([Exact | w .&. 1 /= 0, isExactOp]
             ++ [NoUnsignedWrap | w .&. 1 /= 0, not isExactOp]
             ++ [NoSignedWrap | w .&. 2 /= 0])
  where
    isExactOp = op `elem` [BUDiv, BSDiv, BLShr, BAShr]

-- | @CALL@ @CCInfo@ word to tail kind and calling convention. The
-- encoding (@(cc << 1) | tail-bits | explicit-type@) is ambiguous when
-- the convention number overlaps the flag bits, so every candidate
-- whose flag bits are present in the word is tried: each one
-- re-encodes to the identical word, which is all the round-trip bar
-- needs. Candidates are tried most-specific first so ordinary modules
-- decode to the exact original spelling.
decCCInfo :: Word64 -> Either String (TailKind, CallConv)
decCCInfo w = case
  [ (tk, cc)
  | (tk, f) <- cands
  , (w .&. f) == f
  , (w .&. 1) == (f .&. 1)
  , Right cc <- [decCallConv ((w `xor` f) `shiftR` 1)]
  ] of
  ((tk, cc) : _) -> Right (tk, cc)
  [] -> Left ("bitcode: bad CALL CCInfo: " ++ ccErr)
  where
    -- See Note [W287 CC and type-record bounds]: no candidate
    -- survived the range check, so name that refusal (the plain
    -- @TailNone@ candidate) instead of a bare code.
    ccErr = either id (const "no candidate flags matched")
              (decCallConv ((w `xor` 0x8000) `shiftR` 1))
    cands :: [(TailKind, Word64)]
    cands =
      [ (TailNoTail, 0x18000)
      , (TailMustTail, 0xC001)
      , (TailCall, 0x8001)
      , (TailNone, 0x8000)
      ]

-- ---------------------------------------------------------------------------
-- * Instructions
-- ---------------------------------------------------------------------------

-- | Decode one instruction record with @nextId@ the reader's
-- @NextValueNo@. Returns the instruction and its result type, if any.
decInst :: FEnv -> Int -> Record -> Either String (LlvmInst, Maybe LlvmType)
decInst fe nextId r = do
  needNoBlob "function block" r
  case recCode r of
    2 -> decBinop fe nextId (recNums r)
    56 -> decUnop fe nextId (recNums r)
    3 -> decCast fe nextId (recNums r)
    28 -> decCmp fe nextId (recNums r)
    29 -> decVSelect fe nextId (recNums r)
    19 -> decAlloca fe (recNums r)
    43 -> decGep fe nextId (recNums r)
    20 -> decLoad fe nextId (recNums r)
    44 -> decStore fe nextId (recNums r)
    41 -> decLoadAtomic fe nextId (recNums r)
    45 -> decStoreAtomic fe nextId (recNums r)
    36 -> decFence (recNums r)
    46 -> decCmpXchg fe nextId (recNums r)
    59 -> decAtomicRMW fe nextId (recNums r)
    16 -> decPhi fe nextId (recNums r)
    26 -> decExtractVal fe nextId (recNums r)
    27 -> decInsertVal fe nextId (recNums r)
    6 -> decExtractElt fe nextId (recNums r)
    7 -> decInsertElt fe nextId (recNums r)
    8 -> decShuffleVec fe nextId (recNums r)
    34 -> decCall fe nextId (recNums r)
    10 -> decRet fe nextId (recNums r)
    11 -> decBr fe nextId (recNums r)
    12 -> decSwitch fe nextId (recNums r)
    15 -> case recNums r of
      [] -> Right (IUnreachable, Nothing)
      _ -> Left "bitcode function block: bad UNREACHABLE record"
    c -> Left ("bitcode function block: unknown record code " ++ show c)

-- | @[lhs..., rhs, opc, flags?]@: the type comes from the record head.
decBinop :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decBinop fe nextId ws = do
  ((a, aty), r1) <- decPairMaybe fe nextId Nothing ws
  ((b, _), r2) <- decSingle fe nextId aty r1
  (opc, flagW) <- case r2 of
    [o] -> Right (o, 0)
    [o, f] -> Right (o, f)
    _ -> Left "bitcode: bad BINOP record"
  op <- decBinopOp aty opc
  flags <- decOvFlags op flagW
  Right (IBinop op flags aty a b, Just aty)

-- | @[val..., 0]@.
decUnop :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decUnop fe nextId ws = do
  ((a, aty), r1) <- decPairMaybe fe nextId Nothing ws
  case r1 of
    [0] -> Right (IFNeg aty a, Just aty)
    _ -> Left "bitcode: bad UNOP record"

-- | @[val..., destty, opc]@.
decCast :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decCast fe nextId ws = do
  ((a, _), r1) <- decPairMaybe fe nextId Nothing ws
  case r1 of
    [dtW, opcW] -> do
      dt <- geTypeAt (feMod fe) dtW
      opc <- decCastOp opcW
      Right (ICast opc a dt, Just dt)
    _ -> Left "bitcode: bad CAST record"

-- | @[lhs..., rhs, pred]@: @pred >= 32@ is an integer comparison.
decCmp :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decCmp fe nextId ws = do
  ((a, aty), r1) <- decPairMaybe fe nextId Nothing ws
  ((b, _), r2) <- decSingle fe nextId aty r1
  case r2 of
    [p] | p >= 32 -> do
      i <- checkIx "icmp predicate" (p - 32)
      if i <= 9
        then Right (ICmp (toEnum i) aty a b, Just (TyInt 1))
        else Left "bitcode: bad ICMP predicate"
    [p] -> do
      i <- checkIx "fcmp predicate" p
      if i <= 15
        then Right (FCmp (toEnum i) aty a b, Just (TyInt 1))
        else Left "bitcode: bad FCMP predicate"
    _ -> Left "bitcode: bad CMP2 record"

-- | @[true..., false, cond...]@.
decVSelect :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decVSelect fe nextId ws = do
  ((t, tty), r1) <- decPairMaybe fe nextId Nothing ws
  ((e, _), r2) <- decSingle fe nextId tty r1
  ((c, _), r3) <- decPair fe nextId (TyInt 1) r2
  case r3 of
    [] -> Right (ISelect tty c t e, Just tty)
    _ -> Left "bitcode: bad VSELECT record"

-- | @[elty, countty, count-absId, align]@: the count is absolute.
decAlloca :: FEnv -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decAlloca fe ws = case ws of
  [etW, ctW, cntW, alW] -> do
    et <- geTypeAt (feMod fe) etW
    ct <- geTypeAt (feMod fe) ctW
    case ct of
      TyInt _ -> Right ()
      _ -> Left "bitcode: ALLOCA count with non-integer type"
    cnt <- checkIx "alloca count" cntW
    (n, _) <- toValAbs fe ct cnt
    al <- decAllocaAlign alW
    Right (IAlloca et n al, Just TyPtr)
  _ -> Left "bitcode: bad ALLOCA record"

-- | The @ALLOCA@ alignment word carries bit 6 set.
decAllocaAlign :: Word64 -> Either String (Maybe Int)
decAllocaAlign w
  | w .&. complement 63 /= 64 = Left "bitcode: bad ALLOCA align word"
  | otherwise = decAlign "alloca" (w .&. 63)

-- | Note [W279 GEP index bounds]: GEP indices were decoded with
-- inferred types and never checked against the source element
-- type, so a struct index past the last field (or negative, or
-- past a scalar) thawed and re-encoded into bitcode LLVM's
-- verifier refuses ('opt -passes=verify' rejects it, and a
-- negative struct index crashes it). Instruction GEPs follow the
-- writer's @checkGepIdxs@ rules (every index integer; a struct
-- step needs a constant @i32@) plus the field bound the writer
-- leaves unchecked; constexpr GEPs follow LLVM's wider rule (any
-- integer width) plus the same bound. The first index steps over
-- the source type itself and descends nowhere.
--
-- | Validate instruction GEP index descent.
checkGepIdxsE :: LlvmType -> [(LlvmValue, LlvmType)] -> Either String ()
checkGepIdxsE st idxs0 = case idxs0 of
  [] -> Left "bitcode: GEP without indices"
  ((_vt, t0) : rest) -> requireIntTy t0 >> go st rest
  where
    requireIntTy (TyInt _) = Right ()
    requireIntTy _ = Left "bitcode: GEP index with non-integer type"
    go _ [] = Right ()
    go (TyStruct _ ets) ((v, t) : rest) = do
      requireIntTy t
      e <- structFieldE ets v
      go e rest
    go (TyArray _ e) ((_v, t) : rest) = requireIntTy t >> go e rest
    go (TyVector _ e) ((_v, t) : rest) = requireIntTy t >> go e rest
    go _ _ = Left "bitcode: GEP index past scalar type"
    structFieldE ets (ValConst (ConstInt (TyInt 32) k))
      | k >= 0 && k < toInteger (length ets) =
          atIx ets (fromIntegral k) "GEP struct index"
      | otherwise =
          Left ("bitcode: GEP struct index out of range: " ++ show k)
    structFieldE ets (ValConstTy (TyInt 32) ConstNull) =
      atIx ets 0 "GEP struct index"
    structFieldE ets (ValConstTy (TyInt 32) ConstZeroInit) =
      atIx ets 0 "GEP struct index"
    structFieldE ets (ValConst ConstNull) = atIx ets 0 "GEP struct index"
    structFieldE ets (ValConst ConstZeroInit) =
      atIx ets 0 "GEP struct index"
    structFieldE _ _ =
      Left "bitcode: GEP struct index is not a constant i32"

-- | @[inbounds, srcty, base..., idx...]@.
decGep :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decGep fe nextId ws = case ws of
  (inbW : stW : rest) -> do
    st <- geTypeAt (feMod fe) stW
    ((b, _), r1) <- decPair fe nextId TyPtr rest
    tidxs <- decTypedOperandList fe nextId r1
    checkGepIdxsE st tidxs
    Right (IGetElementPtr (inbW /= 0) st b (map fst tidxs), Just TyPtr)
  _ -> Left "bitcode: bad GEP record"

-- | @[ptr..., resty, align, volatile]@.
decLoad :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decLoad fe nextId ws = do
  ((p, _), r1) <- decPair fe nextId TyPtr ws
  case r1 of
    [tyW, alW, volW] -> do
      ty <- geTypeAt (feMod fe) tyW
      al <- decAlign "load" alW
      Right (ILoad ty p al (volW /= 0), Just ty)
    _ -> Left "bitcode: bad LOAD record"

-- | @[ptr..., val..., align, volatile]@: the pointer comes first.
decStore :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decStore fe nextId ws = do
  ((p, _), r1) <- decPair fe nextId TyPtr ws
  ((v, _), r2) <- decPairMaybe fe nextId Nothing r1
  case r2 of
    [alW, volW] -> do
      al <- decAlign "store" alW
      Right (IStore v p al (volW /= 0), Nothing)
    _ -> Left "bitcode: bad STORE record"

-- | @[ptr..., resty, align, 0, ordering, scope]@.
decLoadAtomic :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decLoadAtomic fe nextId ws = do
  ((p, _), r1) <- decPair fe nextId TyPtr ws
  case r1 of
    [tyW, alW, zW, ordW, ssW] -> do
      ty <- geTypeAt (feMod fe) tyW
      al <- decAlignReq "load-atomic" alW
      if zW /= 0
        then Left "bitcode: bad LOADATOMIC record"
        else do
          ord <- decOrdering ordW
          ss <- decSyncScope ssW
          Right (ILoadAtomic ty p al ord ss, Just ty)
    _ -> Left "bitcode: bad LOADATOMIC record"

-- | @[ptr..., val..., align, 0, ordering, scope]@.
decStoreAtomic
  :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decStoreAtomic fe nextId ws = do
  ((p, _), r1) <- decPair fe nextId TyPtr ws
  ((v, _), r2) <- decPairMaybe fe nextId Nothing r1
  case r2 of
    [alW, zW, ordW, ssW] -> do
      al <- decAlignReq "store-atomic" alW
      if zW /= 0
        then Left "bitcode: bad STOREATOMIC record"
        else do
          ord <- decOrdering ordW
          ss <- decSyncScope ssW
          Right (IStoreAtomic v p al ord ss, Nothing)
    _ -> Left "bitcode: bad STOREATOMIC record"

-- | @[ordering, scope]@.
decFence :: [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decFence ws = case ws of
  [ordW, ssW] -> do
    ord <- decOrdering ordW
    ss <- decSyncScope ssW
    Right (IFence ord ss, Nothing)
  _ -> Left "bitcode: bad FENCE record"

-- | @[ptr..., cmp..., new, 0, succ, scope, fail, weak, align?]@.
decCmpXchg :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decCmpXchg fe nextId ws = do
  ((p, _), r1) <- decPair fe nextId TyPtr ws
  ((c, cty), r2) <- decPairMaybe fe nextId Nothing r1
  ((n, _), r3) <- decSingle fe nextId cty r2
  case r3 of
    [zW, succW, ssW, failW, weakW] ->
      finish p c cty n zW succW ssW failW weakW Nothing
    [zW, succW, ssW, failW, weakW, alW] -> do
      al <- decAlignNZ "cmpxchg" alW
      finish p c cty n zW succW ssW failW weakW al
    _ -> Left "bitcode: bad CMPXCHG record"
  where
    finish p c cty n zW succW ssW failW weakW mal = do
      if zW /= 0
        then Left "bitcode: bad CMPXCHG record"
        else do
          succO <- decOrdering succW
          ss <- decSyncScope ssW
          failO <- decOrdering failW
          Right (ICmpXchg (weakW /= 0) p c n succO failO ss mal,
                 Just (TyStruct False [cty, TyInt 1]))

-- | @[ptr..., val..., op, volatile, ordering, scope, align?]@.
decAtomicRMW :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decAtomicRMW fe nextId ws = do
  ((p, _), r1) <- decPair fe nextId TyPtr ws
  ((v, vty), r2) <- decPairMaybe fe nextId Nothing r1
  case r2 of
    [opW, volW, ordW, ssW] ->
      finish p v vty opW volW ordW ssW Nothing
    [opW, volW, ordW, ssW, alW] -> do
      al <- decAlignNZ "atomicrmw" alW
      finish p v vty opW volW ordW ssW al
    _ -> Left "bitcode: bad ATOMICRMW record"
  where
    finish p v vty opW volW ordW ssW mal = do
      op <- decRMWOp opW
      ord <- decOrdering ordW
      ss <- decSyncScope ssW
      Right (IAtomicRMW op p v ord ss (volW /= 0) mal, Just vty)

-- | @[ty, (delta, bb)...]@: deltas are sign-rotated @nextId - valId@.
decPhi :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decPhi fe nextId ws = case ws of
  (tyW : rest) -> if null rest
    -- See Note [W281 PHI dominance bounds]: a PHI with no incoming
    -- pairs decodes (in the entry block, whose predecessor list is
    -- empty, even the whole-body predecessor check passes it) to a
    -- node every LLVM verifier refuses; refuse it at the record.
    then Left "bitcode: PHI with no incoming values"
    else do
      ty <- geTypeAt (feMod fe) tyW
      pairs <- decPhiPairs fe nextId ty rest
      Right (IPhi ty pairs, Just ty)
  _ -> Left "bitcode: bad PHI record"
  where
    decPhiPairs
      :: FEnv -> Int -> LlvmType -> [Word64]
      -> Either String [(LlvmValue, String)]
    decPhiPairs f n ty wsIn = reverse <$> go [] wsIn
      where
        go :: [(LlvmValue, String)] -> [Word64]
           -> Either String [(LlvmValue, String)]
        go acc [] = Right acc
        go _ [_] = Left "bitcode: bad PHI record"
        go acc (dW : bbW : more) = do
          -- See Note [W280 forward operand id bound]: a PHI forward
          -- distance past @n@ is likewise capped at 'countCap'.
          let a = toInteger n - unrot dW
          absId <- if a >= 0 && a <= toInteger (maxBound :: Int)
                      && a <= toInteger n + toInteger countCap
                 then Right (fromIntegral a)
                 else Left "bitcode: PHI value id out of range"
          (v, _) <- toValAbs f ty absId
          name <- blkName f bbW
          go ((v, name) : acc) more

-- | @[agg..., idx...]@.
decExtractVal :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decExtractVal fe nextId ws = do
  ((a, aty), r1) <- decPairMaybe fe nextId Nothing ws
  idxs <- mapM (checkIx "extractvalue index") r1
  t <- descendTypeE aty idxs
  Right (IExtractValue a idxs, Just t)

-- | @[agg..., val..., idx...]@: the value type must match the descent.
-- The value is a typed pair (forward references carry a type word);
-- its type is verified against the descent once the indices parse.
decInsertVal :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decInsertVal fe nextId ws = do
  ((a, aty), r1) <- decPairMaybe fe nextId Nothing ws
  ((v, vty), r2) <- decPairMaybe fe nextId Nothing r1
  idxs <- mapM (checkIx "insertvalue index") r2
  ety <- descendTypeE aty idxs
  if ety /= vty
    then Left "bitcode: INSERTVAL value type mismatch"
    else Right (IInsertValue a v idxs, Just aty)

-- | @[vec..., idx...]@.
decExtractElt :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decExtractElt fe nextId ws = do
  ((v, vty), r1) <- decPairMaybe fe nextId Nothing ws
  ((i, _), r2) <- decPairMaybe fe nextId Nothing r1
  case r2 of
    [] -> do
      et <- vecElem vty
      Right (IExtractElement v i, Just et)
    _ -> Left "bitcode: bad EXTRACTELT record"

-- | @[vec..., elt, idx...]@.
decInsertElt :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decInsertElt fe nextId ws = do
  ((v, vty), r1) <- decPairMaybe fe nextId Nothing ws
  et <- vecElem vty
  ((e, _), r2) <- decSingle fe nextId et r1
  ((i, _), r3) <- decPairMaybe fe nextId Nothing r2
  case r3 of
    [] -> Right (IInsertElement v e i, Just vty)
    _ -> Left "bitcode: bad INSERTELT record"

-- | @[vec1..., vec2, mask...]@: the mask is a constant @i32@ vector.
decShuffleVec :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decShuffleVec fe nextId ws = do
  ((a, aty), r1) <- decPairMaybe fe nextId Nothing ws
  ((b, _), r2) <- decSingle fe nextId aty r1
  ((m, mty), r3) <- decPairMaybe fe nextId Nothing r2
  case r3 of
    [] -> case m of
      ValConst (ConstVector cs) -> do
        et <- vecElem aty
        let n = length cs
        if mty == TyVector (fromIntegral n) (TyInt 32)
          then Right (IShuffleVector a b m,
                      Just (TyVector (fromIntegral n) et))
          else Left "bitcode: bad shuffle mask type"
      _ -> Left "bitcode: shuffle mask must be a constant vector"
    _ -> Left "bitcode: bad SHUFFLEVEC record"

-- | @[attrlist, ccinfo, fnty, callee..., args...]@.
decCall :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decCall fe nextId ws = case ws of
  (lidW : ccW : ftW : rest) -> do
    ft <- geTypeAt (feMod fe) ftW
    (ret, ps, va) <- case ft of
      TyFun r args varg -> Right (r, args, varg)
      _ -> Left "bitcode: CALL with non-function type"
    ((callee, _), r1) <- decPair fe nextId TyPtr rest
    args <- decCallArgs fe nextId ps va r1
    gids <- attrGroups (feMod fe) lidW
    pairs <- mapM (groupAttrs (feMod fe)) gids
    let retA = concat [ as | (j, as) <- pairs, j == 0 ]
        fnA = concat [ as | (j, as) <- pairs, j == attrFunIndex ]
    (tk, cc) <- decCCInfo ccW
    let rt = if ret == TyVoid then Nothing else Just ret
    Right (ICall tk cc ft callee args (retA ++ fnA), rt)
  _ -> Left "bitcode: bad CALL record"

-- | Fixed arguments are singles; varargs are inferred pairs (see
-- Note [B3 bounded stack]: constant stack in the argument count).
decCallArgs
  :: FEnv -> Int -> [LlvmType] -> Bool -> [Word64]
  -> Either String [LlvmValue]
decCallArgs fe nextId [] va ws
  | va = decOperandList fe nextId ws
  | otherwise = case ws of
      [] -> Right []
      _ -> Left "bitcode: too many arguments for non-vararg call"
decCallArgs fe nextId ts0 va ws0 = do
  (revFixed, rest) <- go [] ts0 ws0
  -- The fixed arity is decoded in constant stack; the remainder keeps
  -- the exact excess\/vararg handling of the [] equation above.
  restVals <- decCallArgs fe nextId [] va rest
  Right (reverse revFixed ++ restVals)
  where
    go :: [LlvmValue] -> [LlvmType] -> [Word64]
       -> Either String ([LlvmValue], [Word64])
    go acc [] ws = Right (acc, ws)
    go acc (t : ts) ws = case ws of
      [] -> Left "bitcode: truncated CALL record"
      (w : ws1) -> do
        (absId, _) <- relAbs nextId w
        (v, _) <- toValAbs fe t absId
        go (v : acc) ts ws1

-- | @[]@ is @ret void@, otherwise @[val...]@: the return type is the
-- operand's own type (forward references carry a type word).
decRet :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decRet fe nextId ws = case ws of
  [] -> Right (IRet Nothing, Nothing)
  _ -> do
    ((v, vty), rest) <- decPairMaybe fe nextId Nothing ws
    case rest of
      [] -> Right (IRet (Just (vty, v)), Nothing)
      _ -> Left "bitcode: bad RET record"

-- | @[bb]@ or @[true, false, cond]@ (the condition is one word).
decBr :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decBr fe nextId ws = case ws of
  [bbW] -> do
    name <- blkName fe bbW
    Right (IBr name, Nothing)
  [tW, eW, cW] -> do
    t <- blkName fe tW
    e <- blkName fe eW
    (absId, _) <- relAbs nextId cW
    (c, _) <- toValAbs fe (TyInt 1) absId
    Right (ICondBr c t e, Nothing)
  _ -> Left "bitcode: bad BR record"

-- | @[ty, cond, def, (const-absId, bb)...]@: cases are absolute ids.
decSwitch :: FEnv -> Int -> [Word64] -> Either String (LlvmInst, Maybe LlvmType)
decSwitch fe nextId ws = case ws of
  (tyW : cW : defW : rest) -> do
    ty <- geTypeAt (feMod fe) tyW
    (cabs, _) <- relAbs nextId cW
    (c, _) <- toValAbs fe ty cabs
    def <- blkName fe defW
    cases <- decCases fe ty rest
    Right (ISwitch ty c def cases, Nothing)
  _ -> Left "bitcode: bad SWITCH record"

-- | Switch cases resolve to module or function constants (see
-- Note [B3 bounded stack]: constant stack in the case count).
decCases :: FEnv -> LlvmType -> [Word64] -> Either String [(LlvmConst, String)]
decCases fe ty ws = reverse <$> go [] ws
  where
    go :: [(LlvmConst, String)] -> [Word64]
       -> Either String [(LlvmConst, String)]
    go acc [] = Right acc
    go _ [_] = Left "bitcode: bad SWITCH record"
    go acc (cW : bW : more) = do
      ci <- checkIx "switch case" cW
      (rt, c) <- resolveAbsF fe ci
      if rt /= ty
        then Left "bitcode: switch case type mismatch"
        else do
          name <- blkName fe bW
          go ((c, name) : acc) more

-- | An absolute constant id (module or function constant, never a global
-- or an argument). Function constants start past the argument ids,
-- mirroring the writer's rebased function-constant table.
resolveAbsF :: FEnv -> Int -> Either String (LlvmType, LlvmConst)
resolveAbsF fe absId
  | absId < nN = Left "bitcode: switch case is not a constant"
  | absId < nN + nC =
      idxAt (geConsts (feMod fe)) "module constant id" (absId - nN)
  | absId < nN + nC + nA =
      Left ("bitcode: switch case names a function argument: "
            ++ show absId)
  | absId < nN + nC + nA + nF =
      idxAt (feFConsts fe)
        "function constant id" (absId - nN - nC - nA)
  | otherwise = Left ("bitcode: switch case id out of range: " ++ show absId)
  where
    nN = Map.size (geNames (feMod fe))
    nC = Map.size (geConsts (feMod fe))
    nA = Map.size (feArgTys fe)
    nF = Map.size (feFConsts fe)

-- ---------------------------------------------------------------------------
-- * Body assembly
-- ---------------------------------------------------------------------------

-- | Match declarations and definitions with function blocks in
-- order (see Note [B3 bounded stack]: constant stack in the function
-- count).
decFuncList :: GEnv -> [RawFunc] -> [Block] -> Either String [LlvmFunc]
decFuncList ge rfs0 blks0 = reverse <$> go [] rfs0 blks0
  where
    go :: [LlvmFunc] -> [RawFunc] -> [Block] -> Either String [LlvmFunc]
    go acc [] [] = Right acc
    go _ [] (_ : _) = Left "bitcode: extra function block"
    go acc (rf : rfs) blks = do
      (params, retA, fnA, ret, _, cc, prefixC, lnk, vis, sec, mal, un)
        <- decFuncDecl ge rf
      bod <- if rfProto rf
        then Right Nothing
        else case blks of
          [] -> Left ("bitcode: missing function body for " ++ rfName rf)
          (b : _) -> Just <$> decFunction ge rf params b
      let rest = if rfProto rf then blks else drop 1 blks
      go (LlvmFunc (rfName rf) lnk vis cc ret params retA fnA
            sec mal un prefixC bod : acc) rfs rest

-- | Decode one function body: @DECLAREBLOCKS@, optional constants,
-- then instructions split into blocks at terminators.
decFunction
  :: GEnv -> RawFunc -> [(LlvmType, [LlvmAttr])] -> Block
  -> Either String [LlvmBlock]
decFunction ge rf params blk = case blkItems blk of
  (ItRec d : rest) | recCode d == 1 -> do
    n <- declareCount d
    (citems, others) <- partitionConsts rest
    fconsts <- decFuncConsts ge (length params) citems
    let nMod = Map.size (geNames ge) + Map.size (geConsts ge)
        fe = FEnv ge fconsts (indexMap (map fst params)) nMod n Map.empty 0
        recs = [ r | ItRec r <- others ]
    (insts, fe1) <- decInstSeq fe (funcBase fe) recs
    blks <- splitBlocks n (map fst insts)
    checkDangling (feInstNext fe1) (map fst insts)
    checkPhiStructure blks
    Right blks
  _ -> Left ("bitcode function block: missing DECLAREBLOCKS in "
            ++ rfName rf)
  where
    declareCount :: Record -> Either String Int
    declareCount d = case recNums d of
      [nW] -> checkCount "block count" nW
      _ -> Left "bitcode: bad DECLAREBLOCKS record"
    -- Note [B7 constant-stack partition]: the pre-B7 code
    -- partitioned after the recursive call (and re-prepended each
    -- constants block), stacking a frame per function-block item on
    -- hostile inputs; the tail-recursive walk keeps both outputs in
    -- reverse and flips them once, in the same order.
    -- See Note [W187 nested block ids]: a nested constants block
    -- files here; @BLOCKINFO@\/identification husks skip; any other
    -- nested id fails closed (a corrupt id must not silently drop a
    -- constants block the way the pre-W187 filter did).
    partitionConsts :: [Item] -> Either String ([Item], [Item])
    partitionConsts items0 = do
      (cRev, oRev) <- go [] [] items0
      Right (reverse cRev, reverse oRev)
      where
        go :: [Item] -> [Item] -> [Item]
           -> Either String ([Item], [Item])
        go cRev oRev [] = Right (cRev, oRev)
        go cRev oRev (ItBlk b : rest)
          | blkId b == blkConstants =
              go (reverse (blkItems b) ++ cRev) oRev rest
          | blkId b == blkValueSymtab = do
              -- See Note [W280 VALUE_SYMTAB bounds]: validate, refuse.
              decValueSymtab b
              Left "bitcode function block: VALUE_SYMTAB_BLOCK is not supported (METADATA_BLOCK id 14)"
          | blkId b == 0 || blkId b == blkIdent = go cRev oRev rest
          | otherwise =
              Left ("bitcode function block: unknown nested block "
                    ++ show (blkId b))
        go cRev oRev (ItRec r : rest) = go cRev (ItRec r : oRev) rest

-- | Decode function-local constants over the module constants. The
-- argument count positions the local region past the argument ids
-- (mirroring the writer's rebased function-constant table).
decFuncConsts :: GEnv -> Int -> [Item]
              -> Either String (Map Int (LlvmType, LlvmConst))
decFuncConsts ge nArgs citems = do
  let ce = CEnv (geTypes ge) (geNames ge) (geConsts ge) nArgs Map.empty 0
  indexMap <$> decConstItems ce Nothing citems

-- | Decode an instruction sequence, threading result ids (see
-- Note [B3 bounded stack]: constant stack in the record count; the
-- threaded environment is the same left-to-right accumulation the
-- old post-recursion cons produced).
decInstSeq
  :: FEnv -> Int -> [Record]
  -> Either String ([(LlvmInst, Maybe LlvmType)], FEnv)
decInstSeq fe0 next0 rs0 = do
  (revInsts, fe1) <- go [] fe0 next0 rs0
  Right (reverse revInsts, fe1)
  where
    go :: [(LlvmInst, Maybe LlvmType)] -> FEnv -> Int -> [Record]
       -> Either String ([(LlvmInst, Maybe LlvmType)], FEnv)
    go acc fe _ [] = Right (acc, fe)
    go acc fe next (r : rs) = do
      (inst, mt) <- decInst fe next r
      let fe1 = case mt of
            Nothing -> fe
            Just t -> fe { feInstTys =
                             Map.insert (feInstNext fe) t (feInstTys fe)
                         , feInstNext = feInstNext fe + 1 }
          next1 = case mt of
            Nothing -> next
            Just _ -> next + 1
      go ((inst, mt) : acc) fe1 next1 rs

-- | Split instructions into blocks at terminators. Block names are
-- generated (@entry@, @bb1@, ...): the writer never emits them.
--
-- Note [B7 block index counter]: the block index rides along as a
-- counter instead of re-measuring @length done@ per terminator
-- (quadratic in the block count); generated names are unchanged.
splitBlocks :: Int -> [LlvmInst] -> Either String [LlvmBlock]
splitBlocks n insts = do
  blks <- go [] [] 0 insts
  if length blks == n
    then Right blks
    else Left "bitcode: DECLAREBLOCKS count mismatch"
  where
    go :: [LlvmBlock] -> [LlvmInst] -> Int -> [LlvmInst]
       -> Either String [LlvmBlock]
    go done cur _ []
      | not (null cur) =
          Left "bitcode: function body does not end with a terminator"
      | null done = Left "bitcode: function body without instructions"
      | otherwise = Right (reverse done)
    go done cur k (i : is)
      | isTerminator i =
          let name = blockLabel k
          in go (LlvmBlock name (reverse (i : cur)) : done) [] (k + 1) is
      | otherwise = go done (i : cur) k is

-- | A terminator instruction.
isTerminator :: LlvmInst -> Bool
isTerminator (IRet _) = True
isTerminator (IBr _) = True
isTerminator (ICondBr _ _ _) = True
isTerminator (ISwitch _ _ _ _) = True
isTerminator IUnreachable = True
isTerminator _ = False

-- | Note [W281 PHI dominance bounds]: 'decPhi' validates each PHI
-- operand's type and incoming block index against the
-- DECLAREBLOCKS count, but never against the assembled body, so a
-- crafted FUNCTION_BLOCK thawed to a module the writer itself
-- refuses to re-encode (its @validateFunc@ pass 2 crashes with a
-- bare @error@ instead of a 'Left'): PHIs below the first
-- non-PHI instruction, incoming entries that are duplicated, name
-- a non-predecessor, or miss a predecessor, and branch targets
-- naming no assembled block. Worse, a PHI operand could be a
-- result defined in a block that does not dominate the incoming
-- predecessor -- on that edge the value does not exist yet, which
-- LLVM's verifier rejects ("PHI operand does not dominate").
-- Mirror the writer's pass 2 here as total 'Left' refusals, and
-- add the dominance half: a 'ValTmp' PHI operand's defining block
-- must dominate the incoming predecessor block (a back-edge PHI
-- operand defined in the header or latch passes, because the
-- header dominates the latch). Unreachable blocks keep the
-- universal dominator set, so their PHIs stay permissive exactly
-- as the verifier tolerates unreachable code.
checkPhiStructure :: [LlvmBlock] -> Either String ()
checkPhiStructure blks = do
  mapM_ checkTarget (concatMap succNames blks)
  mapM_ checkGrouped blks
  mapM_ checkEntries indexed
  mapM_ checkOperands indexed
  where
    indexed = zip [0 ..] blks
    nb = length blks
    idxOf = Map.fromList [ (blockName b, i) | (i, b) <- indexed ]
    nameOf = Map.fromList [ (i, blockName b) | (i, b) <- indexed ]
    succNames b = case lastMay (blockInsts b) of
      Just (IBr t)             -> [t]
      Just (ICondBr _ t e)     -> [t, e]
      Just (ISwitch _ _ d cs)  -> d : map snd cs
      _                        -> []
    nameIdx ctx n = case Map.lookup n idxOf of
      Just i -> Right i
      Nothing -> Left ("bitcode: dangling block reference in " ++ ctx ++ ": " ++ show n)
    checkTarget n = nameIdx "terminator" n >> Right ()
    -- Predecessors with edge multiplicity (a conditional branch to
    -- the same block twice files it twice), exactly as the
    -- writer's @predMap@ in @validateFunc@ files them.
    predMult = foldr filePred Map.empty indexed
      where
        filePred (bi, b) m = foldr
          (\sn acc -> case Map.lookup sn idxOf of
             Just si -> Map.insertWith (++) si [bi] acc
             Nothing -> acc) m (succNames b)
    predSetOf bi = Set.fromList (Map.findWithDefault [] bi predMult)
    isPhiI (IPhi _ _) = True
    isPhiI _ = False
    checkGrouped b
      | any isPhiI (snd (span isPhiI (blockInsts b))) =
          Left ("bitcode: phi not grouped at top of block " ++ blockName b)
      | otherwise = Right ()
    checkEntries (bi, b) = mapM_ checkOne [ p | IPhi _ p <- blockInsts b ]
      where
        checkOne pairs = do
          got <- mapM (nameIdx "PHI incoming block" . snd) pairs
          let preds = Map.findWithDefault [] bi predMult
              predNames = [ Map.findWithDefault "?" p nameOf | p <- preds ]
              dup = length got /= Set.size (Set.fromList got)
              bad = dup || length got /= length preds
                    || any (`Set.notMember` predSetOf bi) got
          if null pairs
            then Left "bitcode: PHI with no incoming values"
            else if bad
              then Left ("bitcode: PHI entries do not match predecessors of block "
                         ++ blockName b ++ ": got " ++ show (map snd pairs)
                         ++ " but predecessors are " ++ show predNames)
              else Right ()
    -- Defining block of every result, mirroring the @mt@ accounting
    -- of 'decInstSeq' (calls produce a result iff non-void).
    produces (ICall _ _ ft _ _ _) = case ft of
      TyFun r _ _ -> r /= TyVoid
      _           -> False
    produces (IStore _ _ _ _) = False
    produces (IStoreAtomic _ _ _ _ _) = False
    produces (IFence _ _) = False
    produces (IRet _) = False
    produces (IBr _) = False
    produces (ICondBr _ _ _) = False
    produces (ISwitch _ _ _ _) = False
    produces IUnreachable = False
    produces _ = True
    defMap = goBlocks Map.empty 0 indexed
      where
        goBlocks !m _ [] = m
        goBlocks !m !k ((bi, b) : rest) = goBlocks m1 k1 rest
          where
            (m1, k1) = goInsts m k bi (blockInsts b)
        goInsts !m !k _ [] = (m, k)
        goInsts !m !k bi (i : is)
          | produces i = goInsts (Map.insert k bi m) (k + 1) bi is
          | otherwise = goInsts m k bi is
    doms = goFix dom0
      where
        univ = Set.fromList [0 .. nb - 1]
        dom0 = Map.fromList [ (i, if i == 0 then Set.singleton 0 else univ) | i <- [0 .. nb - 1] ]
        goFix cur = let nxt = step cur in if nxt == cur then cur else goFix nxt
        step cur = Map.mapWithKey (upd cur) cur
        upd _ 0 _ = Set.singleton 0
        upd cur b old
          | Set.null ps = old
          | otherwise = Set.insert b
              (Set.foldr (\pr acc -> Set.intersection (Map.findWithDefault Set.empty pr cur) acc) univ ps)
          where ps = predSetOf b
    checkOperands (_bi, b) = mapM_ checkPhi [ p | IPhi _ p <- blockInsts b ]
      where
        checkPhi pairs = mapM_ checkPair pairs
        checkPair (ValTmp k, predName) = do
          pj <- nameIdx "PHI incoming block" predName
          db <- case Map.lookup k defMap of
            Just d -> Right d
            Nothing -> Left "bitcode: PHI operand is a dangling forward reference"
          if Set.member db (Map.findWithDefault Set.empty pj doms)
            then Right ()
            else Left ("bitcode: PHI operand does not dominate predecessor "
                       ++ show predName ++ " of block " ++ blockName b)
        checkPair (_, _) = Right ()

-- | Every used 'ValTmp' must name a decoded result.
checkDangling :: Int -> [LlvmInst] -> Either String ()
checkDangling n insts = mapM_ check (concatMap instTmps insts)
  where
    check :: Int -> Either String ()
    check k
      | k >= 0 && k < n = Right ()
      | otherwise = Left "bitcode: dangling forward reference"

-- | All 'ValTmp' indices used by an instruction.
instTmps :: LlvmInst -> [Int]
instTmps inst = [ k | ValTmp k <- operandsOf inst ]

-- | Every value operand of an instruction (constants carry no 'ValTmp').
operandsOf :: LlvmInst -> [LlvmValue]
operandsOf inst = case inst of
  IBinop _ _ _ a b -> [a, b]
  IFNeg _ a -> [a]
  ICast _ a _ -> [a]
  ICmp _ _ a b -> [a, b]
  FCmp _ _ a b -> [a, b]
  ISelect _ c t e -> [c, t, e]
  IAlloca _ n _ -> [n]
  IGetElementPtr _ _ b is -> b : is
  ILoad _ p _ _ -> [p]
  IStore v p _ _ -> [v, p]
  ILoadAtomic _ p _ _ _ -> [p]
  IStoreAtomic v p _ _ _ -> [v, p]
  IFence _ _ -> []
  ICmpXchg _ p c n _ _ _ _ -> [p, c, n]
  IAtomicRMW _ p v _ _ _ _ -> [p, v]
  IPhi _ pairs -> map fst pairs
  IExtractValue a _ -> [a]
  IInsertValue a v _ -> [a, v]
  IExtractElement v i -> [v, i]
  IInsertElement v e i -> [v, e, i]
  IShuffleVector a b m -> [a, b, m]
  ICall _ _ _ c args _ -> c : args
  IRet Nothing -> []
  IRet (Just (_, v)) -> [v]
  IBr _ -> []
  ICondBr c _ _ -> [c]
  ISwitch _ c _ _ -> [c]
  IUnreachable -> []
