{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell LLVM bitstream container writer (zero FFI).
--
-- Implements the LLVM bitstream format (llvm/docs/BitCodeFormat.rst):
-- LSB-first bit packing, fixed-width integers, VBR integers, Char6,
-- 'ENTER_SUBBLOCK' \/ 'END_BLOCK' with word-aligned 32-bit block lengths,
-- 'DEFINE_ABBREV' and abbreviated \/ unabbreviated records.
--
-- Blocks are built independently and concatenated on exit: every sub-block
-- is word-aligned at its edges, so block lengths need no backpatching.
--
-- Abbreviations are scoped to the block they are defined in (LLVM
-- bitstream rule): entering a block resets the abbreviation table and
-- exiting restores the parent's table.
module Bitstream
  ( BW
  , runBW
  , emitMagic
  , emitBits
  , emitVBR
  , emitChar6
  , emitBlob
  , align32
  , enterBlock
  , exitBlock
  , enterBlockInfo
  , setBid
  , AbbrevOp (..)
  , AbbrevVal (..)
  , defineAbbrev
  , emitAbbrev
  , emitUnabbrev
  , curAbbrevWidth
  , appendBytes
  , emitRawBytes
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word32, Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

-- ---------------------------------------------------------------------------
-- * Bit accumulator
-- ---------------------------------------------------------------------------

-- | Pending bits plus finished output.
data Bits = Bits
  { bAcc :: !Word64      -- ^ pending bits, LSB-aligned
  , bN   :: !Int         -- ^ number of pending bits (0..63)
  , bOut :: !BB.Builder  -- ^ finished bytes
  }

emptyBits :: Bits
emptyBits = Bits 0 0 mempty

-- | Append the low @w@ bits of @v@ (LSB first). @0 <= w <= 64@.
--
-- Note [B3 bit packing]: the common case fits the pending 64-bit
-- window in one step (no loop trip); a full window is spilled with a
-- single builder append. This keeps emission allocation-flat in the
-- length of the stream.
putBits :: Word64 -> Int -> Bits -> Bits
putBits v0 w0 = go v0 w0
  where
    go !v !w b@(Bits acc n out)
      | w <= 0  = b
      | n == 64 =
          go v w (Bits 0 0 (out <> BB.word64LE acc))
      | w <= 64 - n =
          Bits (acc .|. ((v .&. maskFor w) `shiftL` n)) (n + w) out
      | otherwise =
          let room = 64 - n
          in go (v `shiftR` room) (w - room)
                 (Bits (acc .|. ((v .&. maskFor room) `shiftL` n)) 64 out)
    maskFor :: Int -> Word64
    maskFor k
      | k >= 64 = maxBound
      | otherwise = (1 `shiftL` k) - 1

-- | Flush pending bits to whole bytes (zero-padded).
--
-- Note [B6 direct flush]: the pending window is chopped into bytes
-- straight into the output builder, with no intermediate list and no
-- intermediate strict 'ByteString' ('map' over @[0 .. n-1]@ plus
-- 'BS.pack'): the flush allocates only the emitted bytes themselves,
-- and emission stays linear in the length of the stream.
flushBits :: Bits -> Bits
flushBits b
  | bN b == 0 = b
  | otherwise =
      let nbytes = (bN b + 7) `div` 8
      in Bits 0 0 (bOut b <> bytesLE (bAcc b) nbytes)

-- | The low @n@ bytes of a word (@0 <= n <= 8@), little-endian,
-- emitted straight into the output builder (see Note [B6 direct
-- flush]). The recursion depth is bounded by 8.
bytesLE :: Word64 -> Int -> BB.Builder
bytesLE _ 0 = mempty
bytesLE w n = BB.word8 (fromIntegral w) <> bytesLE (w `shiftR` 8) (n - 1)

-- | Pad with zero bits to the next 32-bit boundary.
alignBits32 :: Bits -> Bits
alignBits32 b
  | bN b `mod` 32 == 0 = b
  | otherwise           = putBits 0 (32 - (bN b `mod` 32)) b

-- | Append whole bytes. The bit position must be byte-aligned; an
-- unaligned position is refused loudly instead of being silently
-- zero-padded (which would corrupt the stream).
--
-- Note [B3-W184 alignment]: the pre-W184 'appendBytes' flushed
-- pending bits with zero padding, so @emitBits 1 1 >>
-- emitRawBytes ..@ silently shifted the appended bytes.
appendBytes :: BS.ByteString -> Bits -> Bits
appendBytes bs b
  | bN b `mod` 8 /= 0 =
      error "Bitstream.appendBytes: position is not byte-aligned"
  | otherwise =
      let b' = flushBits b
      in b' { bOut = bOut b' <> BB.byteString bs }

-- | Append raw bytes inside the writer monad. The caller must ensure
-- byte alignment (see 'align32'). Intended for hostile-input tests
-- crafting lengths no honest emitter would produce; honest emitters
-- use 'emitBlob'.
emitRawBytes :: BS.ByteString -> BW ()
emitRawBytes bs = BW $ \s -> ((), s { bwBits = appendBytes bs (bwBits s) })

-- ---------------------------------------------------------------------------
-- * Writer state
-- ---------------------------------------------------------------------------

-- | An open block frame.
--
-- Note [B3 abbreviation tables]: abbreviation tables are 'Map's keyed
-- by abbreviation id (ids are assigned sequentially from 4, exactly
-- as before). Definition and lookup are logarithmic instead of
-- linear scans and snoc appends, while the emitted bytes are
-- unchanged: ids still come from the sequential counter.
data Frame = Frame
  { fBlockId    :: !Word32  -- ^ id of the open block
  , fChildWidth :: !Int     -- ^ abbrev width inside the open block
  , fParent     :: !Bits    -- ^ parent bitstream
  , fParentWidth :: !Int    -- ^ abbrev width of the parent
  , fParentNext :: !Int     -- ^ parent's next abbreviation id
  , fParentAbbrevs :: !(Map Int [AbbrevOp]) -- ^ parent's abbreviation table
  }

data BWState = BWState
  { bwBits  :: !Bits
  , bwStack :: ![Frame]
  , bwWidth :: !Int  -- ^ current block's abbreviation id width
  , bwNext  :: !Int  -- ^ next abbreviation id in the current block
  , bwAbbrevs :: !(Map Int [AbbrevOp]) -- ^ current block's abbreviations by id
  }

newtype BW a = BW { unBW :: BWState -> (a, BWState) }

instance Functor BW where
  fmap f (BW m) = BW $ \s -> let (a, s') = m s in (f a, s')
  {-# INLINE fmap #-}

instance Applicative BW where
  pure a = BW $ \s -> (a, s)
  {-# INLINE pure #-}
  (BW f) <*> (BW m) = BW $ \s ->
    let (g, s1) = f s
        (a, s2) = m s1
    in (g a, s2)
  {-# INLINE (<*>) #-}

instance Monad BW where
  (BW m) >>= k = BW $ \s ->
    let (a, s1) = m s
    in unBW (k a) s1
  {-# INLINE (>>=) #-}

-- | Run a writer, returning the emitted bytes. An unclosed block is a
-- programming error and is refused loudly: silently dropping the
-- parent bits kept in the open frame would return truncated content.
--
-- Note [B3-W184 unclosed blocks]: the pre-W184 'runBW' ignored
-- 'bwStack', so @emitMagic >> enterBlock 8 2@ returned the empty
-- inner content instead of failing.
runBW :: BW () -> BS.ByteString
runBW (BW m) =
  let (_, s1) = m (BWState emptyBits [] 2 4 Map.empty)
  in case bwStack s1 of
       (_ : _) -> error "Bitstream.runBW: unclosed block"
       [] ->
         let Bits _ _ out = flushBits (bwBits s1)
         in BS.toStrict (BB.toLazyByteString out)

-- ---------------------------------------------------------------------------
-- * Primitives
-- ---------------------------------------------------------------------------

-- | Emit the LLVM wrapperless bitcode magic: @\'B\',\'C\',0xC0,0xDE@.
-- Must be the first thing emitted at the top level.
emitMagic :: BW ()
emitMagic = BW $ \s ->
  ((), s { bwBits = appendBytes (BS.pack [0x42, 0x43, 0xC0, 0xDE]) (bwBits s) })

-- | Emit the low @w@ bits of a value (@0 <= w <= 64@). Widths
-- outside that range are refused loudly: the reader rejects them, so
-- emitting them would produce a stream no reader accepts.
--
-- Note [B3-W184 widths]: the pre-W184 emitters accepted any width.
-- @emitVBR v 1@ looped forever (@payload = 0@ never shrinks @v@),
-- @emitBits v 70@ silently emitted 70 bits, and @enterBlock bid 0@
-- emitted a block the reader's 'checkWidth' rejects.
emitBits :: Word64 -> Int -> BW ()
emitBits v w
  | w < 0 || w > 64 = error "Bitstream.emitBits: bad bit width"
  | otherwise = BW $ \s -> ((), s { bwBits = putBits v w (bwBits s) })
{-# INLINE emitBits #-}

-- | Emit a variable-bit-rate integer with @w@-bit groups (@2 <= w <=
-- 64@, matching what the reader accepts). Smaller widths would loop
-- forever and larger widths emit bits the reader rejects.
emitVBR :: Word64 -> Int -> BW ()
emitVBR v0 w
  | w < 2 || w > 64 = error "Bitstream.emitVBR: bad VBR group width"
  | otherwise = go v0
  where
    payload = w - 1
    mask = (1 `shiftL` payload) - 1 :: Word64
    go !v = do
      let g = v .&. mask
          v' = v `shiftR` payload
      if v' == 0
        then emitBits g w
        else do emitBits (g .|. (1 `shiftL` payload)) w
                go v'
{-# INLINE emitVBR #-}

-- | Current block's abbreviation id width.
curAbbrevWidth :: BW Int
curAbbrevWidth = BW $ \s -> (bwWidth s, s)
{-# INLINE curAbbrevWidth #-}

-- | Emit a Char6 character (@a-zA-Z0-9._@). Fails loudly on other input.
emitChar6 :: Char -> BW ()
emitChar6 c = emitBits (fromIntegral (char6Code c)) 6
  where
    char6Code ch
      | 'a' <= ch && ch <= 'z' = fromEnum ch - fromEnum 'a'
      | 'A' <= ch && ch <= 'Z' = 26 + fromEnum ch - fromEnum 'A'
      | '0' <= ch && ch <= '9' = 52 + fromEnum ch - fromEnum '0'
      | ch == '.' = 62
      | ch == '_' = 63
      | otherwise = error ("Bitstream.emitChar6: not encodable: " ++ show ch)
{-# INLINE emitChar6 #-}

-- | Emit a blob: @vbr6@ length, 32-bit alignment, raw bytes, tail padding
-- to a multiple of 4 bytes.
emitBlob :: BS.ByteString -> BW ()
emitBlob bs = do
  emitVBR (fromIntegral (BS.length bs)) 6
  align32
  BW $ \s ->
    let b = flushBits (bwBits s)
        pad = (4 - BS.length bs `mod` 4) `mod` 4
        b' = b { bOut = bOut b <> BB.byteString bs
                             <> BB.byteString (BS.replicate pad 0) }
    in ((), s { bwBits = b' })

-- | Pad to the next 32-bit boundary.
align32 :: BW ()
align32 = BW $ \s -> ((), s { bwBits = alignBits32 (bwBits s) })
{-# INLINE align32 #-}

-- ---------------------------------------------------------------------------
-- * Blocks
-- ---------------------------------------------------------------------------

-- | Enter a sub-block with the given id and abbreviation width
-- (@1 <= newWidth <= 64@, matching what the reader accepts).
-- Standard code: @ENTER_SUBBLOCK = 1@. Headers are deferred to
-- 'exitBlock', so no alignment is needed here: the parent stream is
-- frozen in the frame and the block content is built independently.
enterBlock :: Word32 -> Int -> BW ()
enterBlock bid newWidth
  | newWidth < 1 || newWidth > 64 =
      error "Bitstream.enterBlock: bad abbrev width"
  | otherwise = BW $ \s ->
      let fr = Frame bid newWidth (bwBits s) (bwWidth s) (bwNext s) (bwAbbrevs s)
      in ((), BWState emptyBits (fr : bwStack s) newWidth 4 Map.empty)

-- | Exit the current sub-block (@END_BLOCK = 0@, 32-bit aligned).
-- The block length counts 32-bit words of content, excluding END.
exitBlock :: BW ()
exitBlock = BW $ \s -> case bwStack s of
  [] -> error "Bitstream.exitBlock: no open block"
  (fr : rest) ->
    -- The END_BLOCK code is read with the inner block's width; it and
    -- its padding are part of the block, so they count towards the
    -- 32-bit length (matches LLVM's own writer and @llvm-bcanalyzer@).
    let ended = alignBits32 (putBits 0 (bwWidth s) (bwBits s))
        Bits _ _ cout = flushBits ended
        cbs = BS.toStrict (BB.toLazyByteString cout)
        nwords = fromIntegral (BS.length cbs `div` 4) :: Word32
        -- Rebuild the parent stream: ENTER header, length, content+END.
        b1 = putBits 1 (fParentWidth fr) (fParent fr)
        b2 = putVBR (fromIntegral (fBlockId fr)) 8 b1
        b3 = putVBR (fromIntegral (fChildWidth fr)) 4 b2
        b4 = alignBits32 b3
        b5 = putBits (fromIntegral nwords) 32 b4
        b6 = appendBytes cbs b5
    in ((), BWState b6 rest (fParentWidth fr) (fParentNext fr) (fParentAbbrevs fr))
  where
    putVBR :: Word64 -> Int -> Bits -> Bits
    putVBR v0 w = go v0
      where
        payload = w - 1
        mask = (1 `shiftL` payload) - 1 :: Word64
        go !v !b =
          let g = v .&. mask
              v' = v `shiftR` payload
          in if v' == 0
             then putBits g w b
             else go v' (putBits (g .|. (1 `shiftL` payload)) w b)

-- | Enter the @BLOCKINFO_BLOCK@ (block id 0). Abbreviation width 2
-- matches what LLVM's own writer uses for the blockinfo block.
enterBlockInfo :: BW ()
enterBlockInfo = enterBlock 0 2

-- | Refuse abbreviation/record emission with no open block. Abbreviations
-- and records are only meaningful inside a block: the top level holds
-- the magic and block headers alone, so a top-level record would produce
-- a stream no reader accepts.
requireBlock :: String -> BW ()
requireBlock who = BW $ \s -> case bwStack s of
  [] -> error ("Bitstream." ++ who ++ ": no open block")
  _  -> ((), s)

-- | Emit a @SETBID@ record (code 1) inside a @BLOCKINFO_BLOCK@,
-- selecting the block id that following @DEFINE_ABBREV@s apply to.
setBid :: Word32 -> BW ()
setBid = emitUnabbrev 1 . (: []) . fromIntegral

-- ---------------------------------------------------------------------------
-- * Abbreviations and records
-- ---------------------------------------------------------------------------

-- | Abbreviation operands.
data AbbrevOp
  = OpLit Word64        -- ^ literal value
  | OpFixed Int         -- ^ fixed-width field
  | OpVBR Int           -- ^ VBR field
  | OpArray AbbrevOp    -- ^ array (final, or directly before a final
                        -- blob; element type follows inline)
  | OpChar6             -- ^ Char6 field
  | OpBlob              -- ^ blob field (final)
  deriving (Eq, Show)

-- | Define an abbreviation in the current block; returns its id.
-- Standard code: @DEFINE_ABBREV = 2@, ids assigned from 4. The first
-- operand must be a literal (the abbreviated record code, as the
-- reader requires); fixed\/VBR widths must fit @0..64@; 'OpArray'
-- must be the final operand or directly before a final 'OpBlob', with
-- a fixed, VBR, Char6 or literal element type; 'OpBlob' must be
-- final. Anything else is rejected loudly.
defineAbbrev :: [AbbrevOp] -> BW Int
defineAbbrev ops = do
  requireBlock "defineAbbrev"
  checkOps ops
  checkAidFits
  aid <- BW $ \s -> (bwNext s, s { bwNext = bwNext s + 1
                                 , bwAbbrevs =
                                     Map.insert (bwNext s) ops (bwAbbrevs s) })
  w <- curAbbrevWidth
  emitBits 2 w
  emitVBR (fromIntegral (length ops)) 5
  mapM_ emitOp ops
  pure aid
  where
    checkOps [] = error "Bitstream.defineAbbrev: empty abbreviation"
    checkOps (OpLit _ : rest) = go rest
    checkOps _ =
      error "Bitstream.defineAbbrev: abbrev without leading literal code"
    go [] = pure ()
    go [OpBlob] = pure ()
    go [OpArray e] = checkElem e
    go [OpArray e, OpBlob] = checkElem e
    go (OpBlob : _) =
      error "Bitstream.defineAbbrev: OpBlob must be the final operand"
    go (OpArray _ : _) =
      error "Bitstream.defineAbbrev: OpArray must be final or before the final blob"
    go (OpFixed x : rest)
      | x < 0 || x > 64 =
          error "Bitstream.defineAbbrev: bad abbrev field width"
      | otherwise = go rest
    -- VBR widths below 2 loop forever in 'emitVBR' and are rejected by
    -- the reader, so they are refused at definition time with the
    -- offending shape instead of failing later at first use.
    go (OpVBR x : rest)
      | x < 2 || x > 64 =
          error "Bitstream.defineAbbrev: bad VBR abbrev field width"
      | otherwise = go rest
    go (OpLit _ : rest) = go rest
    go (OpChar6 : rest) = go rest
    -- Note [W288 array element widths]: 'checkElem' used to accept
    -- any element shape, so @OpArray (OpFixed 65)@ or
    -- @OpArray (OpVBR 1)@ was defined happily and only failed (or
    -- silently truncated) at first emission. Element widths now get
    -- the same bounds as top-level operands, at definition time.
    checkElem (OpFixed x)
      | x < 0 || x > 64 =
          error "Bitstream.defineAbbrev: bad array element fixed width"
      | otherwise = pure ()
    checkElem (OpVBR x)
      | x < 2 || x > 64 =
          error "Bitstream.defineAbbrev: bad array element VBR width"
      | otherwise = pure ()
    checkElem OpChar6 = pure ()
    checkElem (OpLit _) = pure ()
    checkElem (OpArray _) =
      error "Bitstream.defineAbbrev: nested arrays are not supported"
    checkElem OpBlob =
      error "Bitstream.defineAbbrev: blob inside array is not supported"
    -- Note [W288 abbrev id width]: ids are assigned from 4, so a
    -- width-2 block cannot name even the first abbreviation and a
    -- width-3 block only four. The pre-W288 writer emitted the id
    -- with 'emitBits', which silently truncated it modulo
    -- @2^width@ (id 4 in 2 bits reads back as @END_BLOCK@). Refuse
    -- definitions whose id does not fit the block width.
    checkAidFits = BW $ \s ->
      let w = bwWidth s
          fits = w >= 64 || bwNext s < (1 `shiftL` w)
      in if fits
         then ((), s)
         else error ("Bitstream.defineAbbrev: abbreviation id "
                     ++ show (bwNext s) ++ " exceeds block abbrev width "
                     ++ show w)
    emitOp (OpLit v)   = emitBits 1 1 >> emitVBR v 8
    emitOp (OpFixed x) = emitBits 0 1 >> emitBits 1 3 >> emitVBR (fromIntegral x) 5
    emitOp (OpVBR x)   = emitBits 0 1 >> emitBits 2 3 >> emitVBR (fromIntegral x) 5
    -- Note [B3-W184 array elements]: the element encoding follows the
    -- array marker inline, taking no extra count slot (exactly as the
    -- reader's 'parseOps' and the LLVM format expect). The pre-W184
    -- writer dropped it and instead demanded a separate trailing
    -- operand, so the reader consumed whatever followed the marker
    -- (normally @END_BLOCK@ bits) as the element type.
    emitOp (OpArray e) = emitBits 0 1 >> emitBits 3 3 >> emitOp e
    emitOp OpChar6      = emitBits 0 1 >> emitBits 4 3
    emitOp OpBlob       = emitBits 0 1 >> emitBits 5 3

-- | Emit an abbreviated record. Values correspond to the non-literal
-- operands of the abbreviation (literals are filled in automatically).
-- Array operands take a list of element values; blob operands take the
-- blob bytes. The operand\/value Counts must match exactly, otherwise
-- this fails loudly.
emitAbbrev :: Int -> [AbbrevVal] -> BW ()
emitAbbrev aid vals = do
  requireBlock "emitAbbrev"
  abbrevs <- BW $ \s -> (bwAbbrevs s, s)
  ops <- case Map.lookup aid abbrevs of
    Just o | aid >= 4 -> pure o
    _ -> error ("Bitstream.emitAbbrev: unknown abbreviation id: " ++ show aid)
  w <- curAbbrevWidth
  emitBits (fromIntegral aid) w
  emitOperands ops vals
  where
    -- Fixed-width and Char6 values that do not fit their declared
    -- width are refused loudly: 'putBits' would silently truncate
    -- them, emitting a record the reader decodes differently.
    checkFits :: Int -> Word64 -> BW ()
    checkFits n v
      | n >= 64 = pure ()
      | v < ((1 :: Word64) `shiftL` n) = pure ()
      | otherwise =
          error ("Bitstream.emitAbbrev: fixed value does not fit "
                 ++ show n ++ " bits: " ++ show v)
    checkChar6 :: Word64 -> BW ()
    checkChar6 v
      | v < 64 = pure ()
      | otherwise =
          error ("Bitstream.emitAbbrev: char6 value does not fit "
                 ++ "6 bits: " ++ show v)
    emitOperands [] [] = pure ()
    emitOperands (OpLit _ : ops) vs = emitOperands ops vs
    emitOperands (OpFixed n : ops) (AVWord v : vs) =
      checkFits n v >> emitBits v n >> emitOperands ops vs
    emitOperands (OpVBR n : ops) (AVWord v : vs) =
      emitVBR v n >> emitOperands ops vs
    emitOperands (OpChar6 : ops) (AVWord v : vs) =
      checkChar6 v >> emitBits v 6 >> emitOperands ops vs
    emitOperands (OpArray e : ops) (AVArray vs : rest) =
      emitVBR (fromIntegral (length vs)) 6
        >> mapM_ (emitElem e) vs
        >> emitOperands ops rest
    emitOperands (OpBlob : ops) (AVBlob bs : rest) =
      emitBlob bs >> emitOperands ops rest
    emitOperands _ _ =
      error ("Bitstream.emitAbbrev: operand/value mismatch for aid "
             ++ show aid)
    emitElem (OpFixed n) v = checkFits n v >> emitBits v n
    emitElem (OpVBR n) v   = emitVBR v n
    emitElem OpChar6 v     = checkChar6 v >> emitBits v 6
    emitElem (OpLit lit) v
      | v == lit  = pure ()
      | otherwise = error "Bitstream.emitAbbrev: array element literal mismatch"
    emitElem OpArray{} _ =
      error "Bitstream.emitAbbrev: nested arrays are not supported"
    emitElem OpBlob{} _ =
      error "Bitstream.emitAbbrev: blob inside array is not supported"

-- | A value for an abbreviated record field.
data AbbrevVal
  = AVWord !Word64    -- ^ fixed \/ VBR \/ Char6 field
  | AVArray ![Word64] -- ^ array elements (length emitted as vbr6)
  | AVBlob !BS.ByteString -- ^ blob bytes
  deriving (Eq, Show)

-- | Emit an unabbreviated record:
-- @[UNABBREV_RECORD = 3, code:vbr6, numops:vbr6, ops:vbr6...]@.
emitUnabbrev :: Word64 -> [Word64] -> BW ()
emitUnabbrev code ops = do
  requireBlock "emitUnabbrev"
  w <- curAbbrevWidth
  emitBits 3 w
  emitVBR code 6
  emitVBR (fromIntegral (length ops)) 6
  mapM_ (`emitVBR` 6) ops
