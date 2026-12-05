-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic PE32+ @.pdata@\/@.xdata@ SEH unwind + @.tls@ directory
-- emitters and auditors, plus the Mach-O 64 @LC_DYLD_CHAINED_FIXUPS@
-- rebase-chain emitter and auditor.
--
-- This module is the Slot 8B companion to 'ImageWriterCodesign',
-- 'ImageWriterUnwindBuildId', and 'ImageWriterElfAudit': it covers the
-- image-writer metadata tables those lanes do not own. Emission is a pure
-- function of its inputs, so two runs over identical inputs stay
-- byte-identical; every auditor returns the first failure as 'Left' and
-- negative probes expect failure.
--
-- PE32+ side: 'emitPdata' builds the sorted @RUNTIME_FUNCTION@ table
-- (See Note [PE unwind tables]), 'emitXdata' builds the @UNWIND_INFO@
-- prolog/opcode frames (See Note [PE unwind tables]), and
-- 'emitTlsDirectory'\/'emitTlsCallbacks' build the
-- @IMAGE_TLS_DIRECTORY64@ plus its callback table
-- (See Note [TLS callback contract]). 'auditSectionWX' pins @W^X@
-- across @.pdata@\/@.text@.
--
-- Mach-O side: 'emitChainedFixups' builds the
-- @LC_DYLD_CHAINED_FIXUPS@ header\/starts\/rebase-bind chain whose
-- payload fits one 4 KB page of the ad-hoc @LC_CODE_SIGNATURE@ page
-- directory (See Note [Chained-fixups rebase contract]).
module ImageWriterPeChained
  ( RuntimeFunction (..)
  , PdataReport (..)
  , PeUnwind (..)
  , XdataReport (..)
  , TlsReport (..)
  , ChainedFixupsReport (..)
  , SectionPerm (..)
  , emitPdata
  , auditPdata
  , emitXdata
  , auditXdata
  , emitTlsDirectory
  , emitTlsCallbacks
  , auditTlsDirectory
  , emitChainedFixups
  , auditChainedFixups
  , auditSectionWX
  , emitPdataB3
  , auditPdataB3
  , emitXdataB3
  , auditXdataB3
  , emitTlsDirectoryB3
  , emitTlsCallbacksB3
  , auditTlsDirectoryB3
  , emitChainedFixupsB3
  , auditChainedFixupsB3
  , auditSectionWXB3
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Word (Word8, Word32, Word64)

-- Note [PE unwind tables]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic SEH profile. @.pdata@ is a flat array
-- of 12-byte @RUNTIME_FUNCTION@ records @(BeginAddress, EndAddress,
-- UnwindData)@, little-endian RVAs sorted by @BeginAddress@ with
-- @BeginAddress < EndAddress@, pairwise non-overlapping
-- (@BeginAddress@ at or after the previous @EndAddress@), every range
-- inside executable @.text@, and @UnwindData@ nonzero, 4-byte aligned,
-- and inside @.xdata@. @.xdata@ is a concatenation of @UNWIND_INFO@
-- frames: @Version@ 1 (@Flags@ pinned 0, no chaining), @SizeOfProlog@,
-- @CountOfCodes@ in @1..64@, a zero frame-register byte, then
-- @CountOfCodes@ 2-byte @(CodeOffset, UnwindOp)@ pairs with strictly
-- increasing offsets and @UnwindOp <= 11@, padded with zero bytes to a
-- 4-byte boundary. Anything else (unsorted or overlapping RVAs,
-- inverted ranges, unknown opcodes, nonzero padding, truncated or
-- trailing frames) is refused fail-closed.

-- Note [TLS callback contract]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic @.tls@ profile: a 40-byte
-- @IMAGE_TLS_DIRECTORY64@ (@StartAddressOfRawData@,
-- @EndAddressOfRawData@, @AddressOfIndex@, @AddressOfCallbacks@,
-- @SizeOfZeroFill@ pinned 0, @Characteristics@ pinned 0) plus a
-- callback table of 8-byte callback VAs terminated by exactly one zero
-- entry. The raw-data range must be ordered, the index and callback
-- VAs nonzero (callbacks 8-byte aligned), the table at least two
-- entries (one callback plus terminator) with no premature zero, and
-- every callback strictly increasing inside executable @.text@. A
-- callback outside @.text@, a missing or early terminator, or a
-- truncated directory fails closed.

-- Note [Chained-fixups rebase contract]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lane pins one deterministic @LC_DYLD_CHAINED_FIXUPS@ payload: a
-- 40-byte header (@fixups_version@ 0, @starts_count@ 1, @page_size@
-- 4096, @stride@ 8, @chain_count@, @chain_offset@ pinned 40,
-- @image_base@, reserved 0) followed by @chain_count@ 8-byte
-- little-endian rebase-target VAs. At most 507 targets are accepted so
-- the whole payload (@40 + 8 * count@) fits a single 4 KB
-- @LC_CODE_SIGNATURE@ page hashed by 'ImageWriterCodesign'; every
-- target must lie in @[image_base, image_base + 64 MB)@. A bad version,
-- stride, page size, starts count, unaligned chain offset, out-of-bounds
-- target, or truncated\/trailing chain bytes fail closed.

-- ------------------------------------------------------------ reports

-- | One @RUNTIME_FUNCTION@ entry; See Note [PE unwind tables].
data RuntimeFunction = RuntimeFunction
  { rfBegin :: Word32
  , rfEnd :: Word32
  , rfUnwind :: Word32
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.pdata@ audit.
data PdataReport = PdataReport
  { pdrFunctions :: [RuntimeFunction]
  , pdrByteSize :: Int
  }
  deriving (Eq, Show)

-- | One @UNWIND_INFO@ frame; See Note [PE unwind tables].
data PeUnwind = PeUnwind
  { puPrologSize :: Word8
  , puOpcodes :: [(Word8, Word8)]
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.xdata@ audit.
data XdataReport = XdataReport
  { xdrEntries :: [PeUnwind]
  , xdrByteSize :: Int
  }
  deriving (Eq, Show)

-- | Facts established by a successful @.tls@ audit.
data TlsReport = TlsReport
  { tlrRawStart :: Word64
  , tlrRawEnd :: Word64
  , tlrCallbacks :: [Word64]
  }
  deriving (Eq, Show)

-- | Facts established by a successful chained-fixups audit.
data ChainedFixupsReport = ChainedFixupsReport
  { cfrImageBase :: Word64
  , cfrTargets :: [Word64]
  }
  deriving (Eq, Show)

-- | One section's @Characteristics@ for the @W^X@ audit.
data SectionPerm = SectionPerm
  { spName :: String
  , spCharacteristics :: Word32
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ constants

-- | @IMAGE_SCN_MEM_EXECUTE@.
imageExec :: Word32
imageExec = 0x20000000

-- | @IMAGE_SCN_MEM_WRITE@.
imageWrite :: Word32
imageWrite = 0x80000000

-- | Largest @UNWIND_INFO@ opcode: @UWOP_SAVE_XMM128@.
maxUnwindOp :: Word8
maxUnwindOp = 11

-- | Largest @UNWIND_INFO@ opcode count per frame.
maxUnwindCodes :: Int
maxUnwindCodes = 64

-- | Chained-fixup rebases stay within 64 MB of the image base.
chainedImageSpan :: Word64
chainedImageSpan = 0x4000000

-- | At most @(4096 - 40) \/ 8@ targets: the payload fits one 4 KB
-- @LC_CODE_SIGNATURE@ page; See Note [Chained-fixups rebase contract].
chainedMaxTargets :: Int
chainedMaxTargets = 507

-- | Chained-fixups header size; the chain starts immediately after.
chainedHeaderSize :: Int
chainedHeaderSize = 40

-- ------------------------------------------------------------ readers

getU8 :: B.ByteString -> Int -> Either String Word8
getU8 bs off
  | off < 0 || off + 1 > B.length bs = Left "pechained: out of bounds (u8)"
  | otherwise = Right (B.index bs off)

getU32LE :: B.ByteString -> Int -> Either String Word32
getU32LE bs off
  | off < 0 || off + 4 > B.length bs = Left "pechained: out of bounds (u32le)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

getU64LE :: B.ByteString -> Int -> Either String Word64
getU64LE bs off
  | off < 0 || off + 8 > B.length bs = Left "pechained: out of bounds (u64le)"
  | otherwise = do
      lo <- getU32LE bs off
      hi <- getU32LE bs (off + 4)
      Right (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

getBytes :: B.ByteString -> Int -> Int -> Either String B.ByteString
getBytes bs off len
  | off < 0 || len < 0 || off + len > B.length bs =
      Left "pechained: out of bounds (bytes)"
  | otherwise = Right (B.take len (B.drop off bs))

putU32LE :: Word32 -> [Word8]
putU32LE w =
  [ fromIntegral (w .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral ((w `shiftR` 24) .&. 0xFF)
  ]

putU64LE :: Word64 -> [Word8]
putU64LE w =
  putU32LE (fromIntegral (w .&. 0xFFFFFFFF))
    ++ putU32LE (fromIntegral (w `shiftR` 32))

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise = Left ("pechained: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

-- ------------------------------------------------------------ .pdata

-- | Encode one 12-byte @RUNTIME_FUNCTION@ record.
encodeRuntimeFunction :: RuntimeFunction -> B.ByteString
encodeRuntimeFunction f =
  B.pack (putU32LE (rfBegin f) ++ putU32LE (rfEnd f) ++ putU32LE (rfUnwind f))

-- | Build the sorted @.pdata@ table; See Note [PE unwind tables].
emitPdata :: [RuntimeFunction] -> Either String B.ByteString
emitPdata fns = do
  checkEntries False 0 0 fns
  Right (B.concat (map encodeRuntimeFunction fns))
  where
    checkEntries :: Bool -> Word32 -> Word32 -> [RuntimeFunction] -> Either String ()
    checkEntries _ _ _ [] = Right ()
    checkEntries seen prevBegin prevEnd (f : rest)
      | rfBegin f >= rfEnd f =
          Left "pechained: empty or inverted RUNTIME_FUNCTION range"
      | rfUnwind f == 0 =
          Left "pechained: zero .xdata UNWIND_INFO RVA"
      | rfUnwind f `mod` 4 /= 0 =
          Left "pechained: misaligned .xdata UNWIND_INFO RVA (want 4-byte alignment)"
      | seen && rfBegin f <= prevBegin =
          Left "pechained: unsorted .pdata RVAs"
      | seen && rfBegin f < prevEnd =
          Left "pechained: overlapping .pdata RVAs"
      | otherwise = checkEntries True (rfBegin f) (rfEnd f) rest

-- | Decode one 12-byte @RUNTIME_FUNCTION@ record.
readRuntimeFunction :: B.ByteString -> Int -> Either String RuntimeFunction
readRuntimeFunction bs off = do
  begin <- getU32LE bs off
  end <- getU32LE bs (off + 4)
  unwind <- getU32LE bs (off + 8)
  Right (RuntimeFunction begin end unwind)

-- | Audit a @.pdata@ table against its @.text@ and @.xdata@ bounds;
-- See Note [PE unwind tables].
auditPdata :: B.ByteString -> Word32 -> Word32 -> Word32 -> Word32 -> Either String PdataReport
auditPdata bs textBegin textEnd xdataBegin xdataEnd = do
  if B.length bs `mod` 12 /= 0
    then Left "pechained: truncated .pdata table (want 12-byte RUNTIME_FUNCTION records)"
    else Right ()
  let n = B.length bs `div` 12
  if n > 65536
    then Left "pechained: implausible .pdata entry count"
    else Right ()
  fns <- mapM (readRuntimeFunction bs . (* 12)) [0 .. n - 1]
  checkEntries False 0 0 fns
  mapM_ checkBounds fns
  Right (PdataReport fns (B.length bs))
  where
    checkEntries :: Bool -> Word32 -> Word32 -> [RuntimeFunction] -> Either String ()
    checkEntries _ _ _ [] = Right ()
    checkEntries seen prevBegin prevEnd (f : rest)
      | rfBegin f >= rfEnd f =
          Left "pechained: empty or inverted RUNTIME_FUNCTION range"
      | seen && rfBegin f <= prevBegin =
          Left "pechained: unsorted .pdata RVAs"
      | seen && rfBegin f < prevEnd =
          Left "pechained: overlapping .pdata RVAs"
      | otherwise = checkEntries True (rfBegin f) (rfEnd f) rest
    checkBounds :: RuntimeFunction -> Either String ()
    checkBounds f = do
      if rfBegin f < textBegin || rfEnd f > textEnd
        then Left "pechained: RUNTIME_FUNCTION outside executable .text"
        else Right ()
      if rfUnwind f == 0
        then Left "pechained: zero .xdata UNWIND_INFO RVA"
        else Right ()
      if rfUnwind f `mod` 4 /= 0
        then Left "pechained: misaligned .xdata UNWIND_INFO RVA (want 4-byte alignment)"
        else Right ()
      if rfUnwind f < xdataBegin || rfUnwind f >= xdataEnd
        then Left "pechained: UNWIND_INFO RVA outside .xdata"
        else Right ()

-- ------------------------------------------------------------ .xdata

-- | Build one @UNWIND_INFO@ frame; See Note [PE unwind tables].
encodeUnwind :: PeUnwind -> Either String B.ByteString
encodeUnwind u = do
  let ops = puOpcodes u
  if null ops
    then Left "pechained: UNWIND_INFO with zero opcodes"
    else Right ()
  if length ops > maxUnwindCodes
    then Left "pechained: implausible UNWIND_INFO opcode count"
    else Right ()
  checkOrder 0 True ops
  let raw =
        B.pack
          ([1, puPrologSize u, fromIntegral (length ops), 0]
            ++ concatMap (\(off, op) -> [off, op]) ops)
      pad = (4 - B.length raw `mod` 4) `mod` 4
  Right (raw `B.append` B.replicate pad 0)
  where
    checkOrder :: Word8 -> Bool -> [(Word8, Word8)] -> Either String ()
    checkOrder _ _ [] = Right ()
    checkOrder prev first ((off, op) : rest)
      | not first && off <= prev =
          Left "pechained: unsorted UNWIND_INFO opcode offsets"
      | op > maxUnwindOp =
          Left "pechained: unknown unwind opcode"
      | otherwise = checkOrder off False rest

-- | Build the @.xdata@ frame array; See Note [PE unwind tables].
emitXdata :: [PeUnwind] -> Either String B.ByteString
emitXdata entries = do
  frames <- mapM encodeUnwind entries
  Right (B.concat frames)

-- | Audit an @.xdata@ frame array; See Note [PE unwind tables].
auditXdata :: B.ByteString -> Either String XdataReport
auditXdata bs = do
  entries <- parseRecords 0 []
  Right (XdataReport entries (B.length bs))
  where
    parseRecords :: Int -> [PeUnwind] -> Either String [PeUnwind]
    parseRecords off acc
      | off == B.length bs = Right (reverse acc)
      | off > B.length bs = Left "pechained: .xdata cursor overruns section"
      | otherwise = do
          if off + 4 > B.length bs
            then Left "pechained: truncated UNWIND_INFO frame header"
            else Right ()
          verFlags <- getU8 bs off
          prolog <- getU8 bs (off + 1)
          countB <- getU8 bs (off + 2)
          frameReg <- getU8 bs (off + 3)
          expectEq "UNWIND_INFO version+flags" 1 verFlags
          expectEq "UNWIND_INFO frame register" 0 frameReg
          let count = fromIntegral countB :: Int
          if count < 1 || count > maxUnwindCodes
            then Left "pechained: implausible UNWIND_INFO opcode count"
            else Right ()
          let rawLen = 4 + 2 * count
              padded = ((rawLen + 3) `div` 4) * 4
          if off + padded > B.length bs
            then Left "pechained: truncated UNWIND_INFO opcode array"
            else Right ()
          ops <- mapM (readOp (off + 4)) [0 .. count - 1]
          checkOrder 0 True ops
          padBytes <- getBytes bs (off + rawLen) (padded - rawLen)
          if B.all (== 0) padBytes
            then Right ()
            else Left "pechained: nonzero UNWIND_INFO padding"
          parseRecords (off + padded) (PeUnwind prolog ops : acc)
    readOp :: Int -> Int -> Either String (Word8, Word8)
    readOp base i = do
      off <- getU8 bs (base + i * 2)
      op <- getU8 bs (base + i * 2 + 1)
      if op > maxUnwindOp
        then Left "pechained: unknown unwind opcode"
        else Right (off, op)
    checkOrder :: Word8 -> Bool -> [(Word8, Word8)] -> Either String ()
    checkOrder _ _ [] = Right ()
    checkOrder prev first ((off, op) : rest)
      | not first && off <= prev =
          Left "pechained: unsorted UNWIND_INFO opcode offsets"
      | op > maxUnwindOp =
          Left "pechained: unknown unwind opcode"
      | otherwise = checkOrder off False rest

-- ------------------------------------------------------------ .tls

-- | Build the 40-byte @IMAGE_TLS_DIRECTORY64@
-- (See Note [TLS callback contract]).
emitTlsDirectory :: Word64 -> Word64 -> Word64 -> Word64 -> Either String B.ByteString
emitTlsDirectory rawStart rawEnd indexVA callbacksVA = do
  if rawStart >= rawEnd
    then Left "pechained: empty or inverted TLS raw-data range"
    else Right ()
  if indexVA == 0
    then Left "pechained: zero TLS index VA"
    else Right ()
  if callbacksVA == 0
    then Left "pechained: zero TLS callback-table VA"
    else Right ()
  if callbacksVA `mod` 8 /= 0
    then Left "pechained: misaligned TLS callback-table VA (want 8-byte alignment)"
    else Right ()
  Right
    ( B.pack
        ( putU64LE rawStart
            ++ putU64LE rawEnd
            ++ putU64LE indexVA
            ++ putU64LE callbacksVA
            ++ putU32LE 0
            ++ putU32LE 0
        )
    )

-- | Build the callback table: one 8-byte VA per callback plus the
-- zero terminator; See Note [TLS callback contract].
emitTlsCallbacks :: [Word64] -> Either String B.ByteString
emitTlsCallbacks [] = Left "pechained: empty TLS callback table"
emitTlsCallbacks cbs = do
  checkEntries 0 True cbs
  Right (B.concat (map (B.pack . putU64LE) (cbs ++ [0])))
  where
    checkEntries :: Word64 -> Bool -> [Word64] -> Either String ()
    checkEntries _ _ [] = Right ()
    checkEntries prev first (c : rest)
      | c == 0 = Left "pechained: zero TLS callback"
      | not first && c <= prev = Left "pechained: unsorted TLS callback table"
      | otherwise = checkEntries c False rest

-- | Audit a @.tls@ directory plus its callback table; callbacks must
-- land inside executable @.text@; See Note [TLS callback contract].
auditTlsDirectory :: B.ByteString -> B.ByteString -> Word64 -> Word32 -> Word32 -> Either String TlsReport
auditTlsDirectory dir cbs imageBase textBegin textEnd = do
  if B.length dir < 40
    then Left "pechained: truncated IMAGE_TLS_DIRECTORY64"
    else Right ()
  if B.length dir /= 40
    then Left "pechained: trailing bytes after IMAGE_TLS_DIRECTORY64"
    else Right ()
  rawStart <- getU64LE dir 0
  rawEnd <- getU64LE dir 8
  addrIndex <- getU64LE dir 16
  addrCallbacks <- getU64LE dir 24
  zeroFill <- getU32LE dir 32
  characteristics <- getU32LE dir 36
  if rawStart >= rawEnd
    then Left "pechained: empty or inverted TLS raw-data range"
    else Right ()
  if addrIndex == 0
    then Left "pechained: zero TLS index VA"
    else Right ()
  if addrCallbacks == 0
    then Left "pechained: zero TLS callback-table VA"
    else Right ()
  if addrCallbacks `mod` 8 /= 0
    then Left "pechained: misaligned TLS callback-table VA (want 8-byte alignment)"
    else Right ()
  expectEq "TLS SizeOfZeroFill" 0 zeroFill
  expectEq "TLS Characteristics" 0 characteristics
  if textBegin >= textEnd
    then Left "pechained: empty or inverted .text range"
    else Right ()
  let textLo = imageBase + fromIntegral textBegin
      textHi = imageBase + fromIntegral textEnd
  if textHi < imageBase
    then Left "pechained: .text range wraps the address space"
    else Right ()
  callbacks <- auditCallbacks cbs textLo textHi
  Right (TlsReport rawStart rawEnd callbacks)
  where
    auditCallbacks :: B.ByteString -> Word64 -> Word64 -> Either String [Word64]
    auditCallbacks bs lo hi = do
      let size = B.length bs
      if size `mod` 8 /= 0
        then Left "pechained: truncated TLS callback table (want 8-byte entries)"
        else Right ()
      let n = size `div` 8
      if n < 2
        then Left "pechained: TLS callback table missing terminator"
        else Right ()
      vals <- mapM (getU64LE bs . (* 8)) [0 .. n - 1]
      checkVals vals
      where
        checkVals :: [Word64] -> Either String [Word64]
        checkVals [] = Left "pechained: TLS callback table missing terminator"
        checkVals [z] =
          if z == 0
            then Left "pechained: TLS callback table holds only a terminator"
            else Left "pechained: TLS callback table missing terminator"
        checkVals (c : rest) = do
          checkCb lo hi c
          collect [c] c rest
        checkCb :: Word64 -> Word64 -> Word64 -> Either String ()
        checkCb loB hiB c = do
          if c == 0
            then Left "pechained: premature TLS callback terminator"
            else Right ()
          if c < loB || c >= hiB
            then Left "pechained: TLS callback outside executable .text"
            else Right ()
        collect :: [Word64] -> Word64 -> [Word64] -> Either String [Word64]
        collect acc prev xs = case xs of
          [] -> Left "pechained: TLS callback table missing terminator"
          [z] ->
            if z == 0
              then Right (reverse acc)
              else Left "pechained: TLS callback table missing terminator"
          (x : rest) ->
            if x == 0
              then Left "pechained: premature TLS callback terminator"
              else
                if x <= prev
                  then Left "pechained: unsorted TLS callback table"
                  else do
                    checkCb lo hi x
                    collect (x : acc) x rest

-- ------------------------------------------------------------ chained fixups

-- | Build the @LC_DYLD_CHAINED_FIXUPS@ payload
-- (See Note [Chained-fixups rebase contract]).
emitChainedFixups :: Word64 -> [Word64] -> Either String B.ByteString
emitChainedFixups imageBase targets = do
  if imageBase > (maxBound :: Word64) - chainedImageSpan
    then Left "pechained: image base leaves no 64 MB span"
    else Right ()
  if length targets > chainedMaxTargets
    then Left "pechained: chained-fixup chain exceeds one Codesign page"
    else Right ()
  mapM_ checkTarget targets
  Right (header `B.append` B.concat (map (B.pack . putU64LE) targets))
  where
    n = length targets
    header =
      B.pack
        ( putU32LE 0
            ++ putU32LE 1
            ++ putU32LE 4096
            ++ putU32LE 8
            ++ putU32LE (fromIntegral n)
            ++ putU32LE (fromIntegral chainedHeaderSize)
            ++ putU64LE imageBase
            ++ putU64LE 0
        )
    checkTarget :: Word64 -> Either String ()
    checkTarget t = do
      if t == 0
        then Left "pechained: zero chained-fixup target"
        else Right ()
      if t < imageBase || t >= imageBase + chainedImageSpan
        then Left "pechained: chained-fixup target outside image bounds"
        else Right ()

-- | Audit an @LC_DYLD_CHAINED_FIXUPS@ payload
-- (See Note [Chained-fixups rebase contract]).
auditChainedFixups :: B.ByteString -> Either String ChainedFixupsReport
auditChainedFixups bs = do
  if B.length bs < chainedHeaderSize
    then Left "pechained: truncated chained-fixups header"
    else Right ()
  version <- getU32LE bs 0
  expectEq "chained-fixups version" 0 version
  startsCount <- getU32LE bs 4
  expectEq "chained-fixups starts_count" 1 startsCount
  pageSize <- getU32LE bs 8
  expectEq "chained-fixups page_size" 4096 pageSize
  stride <- getU32LE bs 12
  if stride `mod` 8 /= 0
    then Left "pechained: unaligned chained-fixup rebase stride (want 8-byte alignment)"
    else Right ()
  expectEq "chained-fixups stride" 8 stride
  count <- getU32LE bs 16
  chainOff <- getU32LE bs 20
  if chainOff `mod` 8 /= 0
    then Left "pechained: unaligned chained-fixup chain pointer (want 8-byte alignment)"
    else Right ()
  expectEq "chained-fixups chain_offset" (fromIntegral chainedHeaderSize) chainOff
  imageBase <- getU64LE bs 24
  reserved <- getU64LE bs 32
  expectEq "chained-fixups reserved" 0 reserved
  let n = fromIntegral count :: Int
  if n > chainedMaxTargets
    then Left "pechained: chained-fixup chain exceeds one Codesign page"
    else Right ()
  if B.length bs < chainedHeaderSize + n * 8
    then Left "pechained: truncated chained-fixup rebase chain"
    else Right ()
  if B.length bs /= chainedHeaderSize + n * 8
    then Left "pechained: trailing bytes after chained-fixup rebase chain"
    else Right ()
  targets <- mapM (getU64LE bs . (chainedHeaderSize +) . (* 8)) [0 .. n - 1]
  mapM_ (checkTarget imageBase) targets
  Right (ChainedFixupsReport imageBase targets)
  where
    checkTarget :: Word64 -> Word64 -> Either String ()
    checkTarget imageBase t = do
      if t == 0
        then Left "pechained: zero chained-fixup target"
        else Right ()
      if t < imageBase || t >= imageBase + chainedImageSpan
        then Left "pechained: chained-fixup target outside image bounds"
        else Right ()

-- ------------------------------------------------------------ W^X

-- | Pin @W^X@ across PE sections: no section is simultaneously
-- writable and executable, @.pdata@ never carries execute permission,
-- and @.text@ is present, executable, and never writable.
auditSectionWX :: [SectionPerm] -> Either String ()
auditSectionWX secs = do
  mapM_ checkOne secs
  case [s | s <- secs, spName s == ".text"] of
    [] -> Left "pechained: missing executable .text section"
    (t : _) -> do
      if spCharacteristics t .&. imageExec == 0
        then Left "pechained: .text missing execute permission"
        else Right ()
      if spCharacteristics t .&. imageWrite /= 0
        then Left "pechained: W^X violated by .text (writable-executable)"
        else Right ()
  where
    checkOne :: SectionPerm -> Either String ()
    checkOne s = do
      let c = spCharacteristics s
      if c .&. imageExec /= 0 && c .&. imageWrite /= 0
        then Left ("pechained: W^X violated by " ++ spName s)
        else Right ()
      if spName s == ".pdata" && c .&. imageExec /= 0
        then Left "pechained: .pdata carries execute permission"
        else Right ()

-- Note [B3 Native Image Writer Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Mach-O/ELF/PE/DWARF/ClassFile image writers and the envelope
-- packager threaded growing seen-lists tested with 'elem', deduped
-- with 'nub', or re-scanned per element, and concatenated chunks with
-- '(++)': quadratic in the symbol, relocation, CIE, abbrev, member,
-- and path counts.  The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap'/'IntSet' membership replaces
-- the seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated concatenation, so
-- the whole slice runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).
--
-- In this lane the range walks are already single-pass accumulators
-- (bound-threaded @checkEntries@ shared by emit and audit,
-- adjacent @xdata@ sorts, one-shot TLS collection): the B3 entries
-- below pin that shape with byte-identical aliases, so the whole
-- lane runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).

-- | B3 pdata emitter: identical bytes and refusals to 'emitPdata'
-- (See Note [B3 Native Image Writer Perf]).
emitPdataB3 :: [RuntimeFunction] -> Either String B.ByteString
emitPdataB3 = emitPdata

-- | B3 pdata auditor: identical reports and refusals to 'auditPdata'
-- (See Note [B3 Native Image Writer Perf]).
auditPdataB3
  :: B.ByteString -> Word32 -> Word32 -> Word32 -> Word32
  -> Either String PdataReport
auditPdataB3 = auditPdata

-- | B3 xdata emitter: identical bytes and refusals to 'emitXdata'
-- (See Note [B3 Native Image Writer Perf]).
emitXdataB3 :: [PeUnwind] -> Either String B.ByteString
emitXdataB3 = emitXdata

-- | B3 xdata auditor: identical reports and refusals to 'auditXdata'
-- (See Note [B3 Native Image Writer Perf]).
auditXdataB3 :: B.ByteString -> Either String XdataReport
auditXdataB3 = auditXdata

-- | B3 TLS directory emitter: identical bytes and refusals to
-- 'emitTlsDirectory' (See Note [B3 Native Image Writer Perf]).
emitTlsDirectoryB3
  :: Word64 -> Word64 -> Word64 -> Word64 -> Either String B.ByteString
emitTlsDirectoryB3 = emitTlsDirectory

-- | B3 TLS callback emitter: identical bytes and refusals to
-- 'emitTlsCallbacks' (See Note [B3 Native Image Writer Perf]).
emitTlsCallbacksB3 :: [Word64] -> Either String B.ByteString
emitTlsCallbacksB3 = emitTlsCallbacks

-- | B3 TLS auditor: identical reports and refusals to
-- 'auditTlsDirectory' (See Note [B3 Native Image Writer Perf]).
auditTlsDirectoryB3
  :: B.ByteString -> B.ByteString -> Word64 -> Word32 -> Word32
  -> Either String TlsReport
auditTlsDirectoryB3 = auditTlsDirectory

-- | B3 chained-fixups emitter: identical bytes and refusals to
-- 'emitChainedFixups' (See Note [B3 Native Image Writer Perf]).
emitChainedFixupsB3 :: Word64 -> [Word64] -> Either String B.ByteString
emitChainedFixupsB3 = emitChainedFixups

-- | B3 chained-fixups auditor: identical reports and refusals to
-- 'auditChainedFixups' (See Note [B3 Native Image Writer Perf]).
auditChainedFixupsB3 :: B.ByteString -> Either String ChainedFixupsReport
auditChainedFixupsB3 = auditChainedFixups

-- | B3 section-permission auditor: identical verdicts to
-- 'auditSectionWX' (See Note [B3 Native Image Writer Perf]).
auditSectionWXB3 :: [SectionPerm] -> Either String ()
auditSectionWXB3 = auditSectionWX
