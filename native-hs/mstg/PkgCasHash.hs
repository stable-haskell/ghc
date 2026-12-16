{-# LANGUAGE CPP, ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Hash primitives for @.pkg-cas@ v1.
--
-- * SHA-256 goes to the standard OS library through FFI (CommonCrypto
--   @CC_SHA256@ on Darwin, OpenSSL @SHA256@ elsewhere), the same rule as
--   @MstgCasHasher.sha256@. No hand-written cryptography.
-- * @xxh3_64@ is a faithful scalar port of @XXH3_64bits@ (seed 0) from the
--   xxhash 0.8.3 reference (@xxhash.h@; @kSecret@ bytes quoted verbatim in
--   'kSecretBytes'). It is a non-cryptographic accelerator only: symbol
--   identity is always @(byteOff, byteLen, memcmp)@, so a divergent
--   accelerator could cost a probe step but never correctness. The port is
--   differentially validated against the reference shared library (see the
--   @PkgCasCheck@ evidence note) plus the published empty-input vector.
module PkgCasHash
  ( sha256
  , sha256Checked
  , sha256DigestSize
  , isSha256Digest
  , isBoundSha256Digest
  , sameSha256Digest
  , sha256Matches
  , xxh3_64
  , toHexLower
  , kSecretBytes
  , symDigest
  , casEpochHash
  , sameCasEpoch
  , posHash
  , h2Of
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Unsafe as BSU
import Data.Bits ((.&.), (.|.), shiftL, shiftR, xor)
import Data.Word (Word8, Word64)
import PkgCasFormat
  ( NsTag
  , nsTagCode
  , pkgCasOptLevelTag
  , pkgCasLinkFormatTag
  , pkgCasLinkSchemaVersion
  , maxCasDepKeys
  , pkgCasSchemaTag
  , pkgCasSchemaVersion
  , putU32le
  , putU64le
  , utf8Encode
  )
#ifdef darwin_HOST_OS
import Foreign.C.Types (CUInt (..))
#else
import Foreign.C.Types (CSize (..))
#endif
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import System.IO.Unsafe (unsafePerformIO)

-- ------------------------------------------------------------ SHA-256 (OS crypto)

#ifdef darwin_HOST_OS
foreign import ccall unsafe "CC_SHA256"
  c_sha256 :: Ptr Word8 -> CUInt -> Ptr Word8 -> IO (Ptr Word8)
#else
foreign import ccall unsafe "SHA256"
  c_sha256 :: Ptr Word8 -> CSize -> Ptr Word8 -> IO (Ptr Word8)
#endif

-- Note [PkgCas SHA-256 Length Domain]
-- SHA-256 pads with a 64-bit bit-length, so the digest natively spans
-- the full 'Word64' length domain. The wrapper therefore passes the
-- byte count through as a 'Word64' (one narrowing conversion at the C
-- boundary, exact on 64-bit @size_t@ targets) instead of refusing wide
-- inputs with a partial operator. Pack inputs sit far below any C-width
-- boundary, and the assembled-size check pins the exact byte count.
--
-- | Plain SHA-256 of a byte string via the OS library.
-- See Note [PkgCas SHA-256 Length Domain].
sha256 :: B.ByteString -> B.ByteString
sha256 bs = unsafePerformIO $
  BSU.unsafeUseAsCStringLen bs $ \(ptr, _len) ->
    allocaBytes 32 $ \out -> do
      _ <- c_sha256 (castPtr ptr) (fromIntegral len64) (castPtr out)
      B.packCStringLen (castPtr out, 32)
  where
    len64 = fromIntegral (B.length bs) :: Word64
{-# NOINLINE sha256 #-}

-- Note [PkgCas SHA-256 Digest Shape]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A digest that is not exactly 32 bytes (truncated, flipped-length, or
-- empty) or that is the all-zero unbound sentinel can never be honest
-- SHA-256 output for keying purposes: equality alone would let two
-- equally truncated fields verify each other. 'sameSha256Digest'
-- therefore pins both lengths before a constant-shape fold, and
-- 'isBoundSha256Digest' additionally refuses the zero sentinel.
-- 'sha256Checked' refuses inputs past the C length domain (Darwin
-- @CC_SHA256@ takes a 32-bit length) instead of silently wrapping to
-- the digest of a shorter prefix. Verified readers fail closed on
-- 'Nothing' \/ 'False' rather than comparing raw bytes.

-- | Exact byte length of a SHA-256 digest.
sha256DigestSize :: Int
sha256DigestSize = 32

-- | Longest input the C one-shot length domain accepts exactly.
sha256MaxInput :: Int
#ifdef darwin_HOST_OS
sha256MaxInput = 4294967295
#else
sha256MaxInput = maxBound
#endif

-- | Checked SHA-256: 'Nothing' past the C length domain (wrapping
-- would hash a prefix and alias a different input). See Note above.
sha256Checked :: B.ByteString -> Maybe B.ByteString
sha256Checked bs
  | B.length bs > sha256MaxInput = Nothing
  | otherwise = Just (sha256 bs)

-- | @True@ iff exactly one SHA-256 digest. See Note above.
isSha256Digest :: B.ByteString -> Bool
isSha256Digest bs = B.length bs == sha256DigestSize

-- | @True@ iff a 32-byte digest that is not the all-zero sentinel.
-- See Note above.
isBoundSha256Digest :: B.ByteString -> Bool
isBoundSha256Digest bs = isSha256Digest bs && B.any (/= 0) bs

-- | Strict digest equality: both operands must be full digests and
-- byte-identical (folded without early exit). See Note above.
sameSha256Digest :: B.ByteString -> B.ByteString -> Bool
sameSha256Digest a b =
  isSha256Digest a && isSha256Digest b && foldXor a b 0 sha256DigestSize == 0
  where
    foldXor _ _ acc i
      | i <= 0 = acc
      | otherwise =
          let acc' = acc .|. (B.index a (i - 1) `xor` B.index b (i - 1))
           in acc' `seq` foldXor a b acc' (i - 1)

-- | @True@ iff @digest@ is the full SHA-256 of @payload@ within the
-- checked length domain. See Note above.
sha256Matches :: B.ByteString -> B.ByteString -> Bool
sha256Matches payload digest = case sha256Checked payload of
  Nothing -> False
  Just actual -> sameSha256Digest actual digest

-- | Lowercase hex rendering (64 digits for a digest).
--
-- Strict single pass: one linear walk, no intermediate @[Word8]@
-- from 'B.unpack' and no per-byte 'String' appends.
--
-- Totality (INV-QUAL-004): explicit strict tail recursion over the
-- byte indices (identical digits to the retired strict library fold
-- on every input).
toHexLower :: B.ByteString -> String
toHexLower bs = goB3 id 0
  where
    len = B.length bs
    goB3 acc i
      | i >= len = acc ""
      | otherwise =
          let acc' = acc . hexByte (B.index bs i)
           in acc' `seq` goB3 acc' (i + 1)
    hexByte w =
      let hi = fromIntegral (w `shiftR` 4) :: Int
          lo = fromIntegral (w .&. 0xF) :: Int
       in (hexDig hi :) . (hexDig lo :)
    hexDig d = case d of
      0 -> '0'
      1 -> '1'
      2 -> '2'
      3 -> '3'
      4 -> '4'
      5 -> '5'
      6 -> '6'
      7 -> '7'
      8 -> '8'
      9 -> '9'
      10 -> 'a'
      11 -> 'b'
      12 -> 'c'
      13 -> 'd'
      14 -> 'e'
      15 -> 'f'
      _ -> '0'

-- ------------------------------------------------------------ XXH3 (seed 0)

-- | The 192-byte @XXH3_kSecret@ from xxhash 0.8.3 (@xxhash.h@).
kSecretBytes :: B.ByteString
kSecretBytes = B.pack
  [ 0xb8, 0xfe, 0x6c, 0x39, 0x23, 0xa4, 0x4b, 0xbe, 0x7c, 0x01, 0x81, 0x2c, 0xf7, 0x21, 0xad, 0x1c
  , 0xde, 0xd4, 0x6d, 0xe9, 0x83, 0x90, 0x97, 0xdb, 0x72, 0x40, 0xa4, 0xa4, 0xb7, 0xb3, 0x67, 0x1f
  , 0xcb, 0x79, 0xe6, 0x4e, 0xcc, 0xc0, 0xe5, 0x78, 0x82, 0x5a, 0xd0, 0x7d, 0xcc, 0xff, 0x72, 0x21
  , 0xb8, 0x08, 0x46, 0x74, 0xf7, 0x43, 0x24, 0x8e, 0xe0, 0x35, 0x90, 0xe6, 0x81, 0x3a, 0x26, 0x4c
  , 0x3c, 0x28, 0x52, 0xbb, 0x91, 0xc3, 0x00, 0xcb, 0x88, 0xd0, 0x65, 0x8b, 0x1b, 0x53, 0x2e, 0xa3
  , 0x71, 0x64, 0x48, 0x97, 0xa2, 0x0d, 0xf9, 0x4e, 0x38, 0x19, 0xef, 0x46, 0xa9, 0xde, 0xac, 0xd8
  , 0xa8, 0xfa, 0x76, 0x3f, 0xe3, 0x9c, 0x34, 0x3f, 0xf9, 0xdc, 0xbb, 0xc7, 0xc7, 0x0b, 0x4f, 0x1d
  , 0x8a, 0x51, 0xe0, 0x4b, 0xcd, 0xb4, 0x59, 0x31, 0xc8, 0x9f, 0x7e, 0xc9, 0xd9, 0x78, 0x73, 0x64
  , 0xea, 0xc5, 0xac, 0x83, 0x34, 0xd3, 0xeb, 0xc3, 0xc5, 0x81, 0xa0, 0xff, 0xfa, 0x13, 0x63, 0xeb
  , 0x17, 0x0d, 0xdd, 0x51, 0xb7, 0xf0, 0xda, 0x49, 0xd3, 0x16, 0x55, 0x26, 0x29, 0xd4, 0x68, 0x9e
  , 0x2b, 0x16, 0xbe, 0x58, 0x7d, 0x47, 0xa1, 0xfc, 0x8f, 0xf8, 0xb8, 0xd1, 0x7a, 0xd0, 0x31, 0xce
  , 0x45, 0xcb, 0x3a, 0x8f, 0x95, 0x16, 0x04, 0x28, 0xaf, 0xd7, 0xfb, 0xca, 0xbb, 0x4b, 0x40, 0x7e
  ]

prime64_1, prime64_2, prime64_3, prime64_4, prime64_5 :: Word64
prime64_1 = 0x9E3779B185EBCA87
prime64_2 = 0xC2B2AE3D27D4EB4F
prime64_3 = 0x165667B19E3779F9
prime64_4 = 0x85EBCA77C2B2AE63
prime64_5 = 0x27D4EB2F165667C5

primeMX1, primeMX2 :: Word64
primeMX1 = 0x165667919E3779F9
primeMX2 = 0x9FB21C651E98DF25

prime32_1, prime32_2, prime32_3 :: Word64
prime32_1 = 0x9E3779B1
prime32_2 = 0x85EBCA77
prime32_3 = 0xC2B2AE3D

-- | Little-endian loads. Callers pass in-bounds offsets derived from the
-- input length (dispatch guards the length first).
rdLE32 :: B.ByteString -> Int -> Word64
rdLE32 bs o =
  let b i = fromIntegral (B.index bs (o + i)) :: Word64
   in b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24)

rdLE64 :: B.ByteString -> Int -> Word64
rdLE64 bs o =
  let b i = fromIntegral (B.index bs (o + i)) :: Word64
   in b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24)
        .|. (b 4 `shiftL` 32) .|. (b 5 `shiftL` 40) .|. (b 6 `shiftL` 48)
        .|. (b 7 `shiftL` 56)

xorshift64 :: Word64 -> Int -> Word64
xorshift64 v s = v `xor` (v `shiftR` s)

rotl64 :: Word64 -> Int -> Word64
rotl64 v r = (v `shiftL` r) .|. (v `shiftR` (64 - r))

swap32 :: Word64 -> Word64
swap32 w =
  ((w .&. 0xFF) `shiftL` 24) .|. (((w `shiftR` 8) .&. 0xFF) `shiftL` 16)
    .|. (((w `shiftR` 16) .&. 0xFF) `shiftL` 8) .|. ((w `shiftR` 24) .&. 0xFF)

swap64 :: Word64 -> Word64
swap64 w =
  (swap32 (w .&. 0xFFFFFFFF) `shiftL` 32) .|. swap32 (w `shiftR` 32)

-- | 64x64 -> 128 multiply via 32-bit parts (port of @XXH_mult64to128@).
mult64to128 :: Word64 -> Word64 -> (Word64, Word64)
mult64to128 lhs rhs =
  let loAge = (lhs .&. 0xFFFFFFFF) * (rhs .&. 0xFFFFFFFF)
      hiAge = (lhs `shiftR` 32) * (rhs .&. 0xFFFFFFFF)
      loBge = (lhs .&. 0xFFFFFFFF) * (rhs `shiftR` 32)
      hiBge = (lhs `shiftR` 32) * (rhs `shiftR` 32)
      cross = (loAge `shiftR` 32) + (hiAge .&. 0xFFFFFFFF) + loBge
      upper = (hiAge `shiftR` 32) + (cross `shiftR` 32) + hiBge
      lower = (cross `shiftL` 32) .|. (loAge .&. 0xFFFFFFFF)
   in (lower, upper)

-- | @XXH3_mul128_fold64@: low64 XOR high64.
mul128fold64 :: Word64 -> Word64 -> Word64
mul128fold64 lhs rhs =
  let (lo, hi) = mult64to128 lhs rhs in lo `xor` hi

-- | Fast avalanche for pre-mixed input (@XXH3_avalanche@).
avalanche :: Word64 -> Word64
avalanche h0 =
  let h1 = xorshift64 h0 37
      h2 = h1 * primeMX1
   in xorshift64 h2 32

-- | 64-bit finalizer (@XXH64_avalanche@): used by the @len <= 3@ and
-- @len == 0@ short paths, which must NOT use @XXH3_avalanche@.
avalanche64 :: Word64 -> Word64
avalanche64 h0 =
  let h1 = xorshift64 h0 33
      h2 = h1 * prime64_2
      h3 = xorshift64 h2 29
      h4 = h3 * prime64_3
   in xorshift64 h4 32

-- | Strong avalanche (@rrmxmx@).
rrmxmx :: Word64 -> Word64 -> Word64
rrmxmx h0 len =
  let h1 = h0 `xor` rotl64 h0 49 `xor` rotl64 h0 24
      h2 = h1 * primeMX2
      h3 = (h2 `xor` ((h2 `shiftR` 35) + len)) * primeMX2
   in xorshift64 h3 28

-- | @XXH3_mix16B@ with seed 0 (seed terms vanish).
mix16B :: B.ByteString -> Int -> B.ByteString -> Int -> Word64
mix16B input io secret so =
  let inputLo = rdLE64 input io
      inputHi = rdLE64 input (io + 8)
   in mul128fold64
        (inputLo `xor` rdLE64 secret so)
        (inputHi `xor` rdLE64 secret (so + 8))

-- Note [XXH3-64 Short-Key Avalanche]
-- Short inputs never pass through the long-input avalanche: lengths
-- 1..3 close with the 64-bit finalizer (the XXH64 avalanche), lengths
-- 4..8 with @rrmxmx@, and lengths 9..16 with the 64-bit avalanche over
-- a mixed accumulator. The empty input folds the fixed secret words
-- directly, pinned by the published empty-input vector. The gate covers
-- every length class plus short-key determinism and separation.
len1to3 :: B.ByteString -> Int -> Word64
len1to3 input len =
  let c1 = fromIntegral (B.index input 0) :: Word64
      c2 = fromIntegral (B.index input (len `div` 2)) :: Word64
      c3 = fromIntegral (B.index input (len - 1)) :: Word64
      combined =
        (c1 `shiftL` 16) .|. (c2 `shiftL` 24) .|. c3
          .|. (fromIntegral len `shiftL` 8)
      bitflip = rdLE32 kSecretBytes 0 `xor` rdLE32 kSecretBytes 4
      keyed = combined `xor` bitflip
   in avalanche64 keyed

len4to8 :: B.ByteString -> Int -> Word64
len4to8 input len =
  let input1 = rdLE32 input 0
      input2 = rdLE32 input (len - 4)
      bitflip = rdLE64 kSecretBytes 8 `xor` rdLE64 kSecretBytes 16
      input64 = input2 + (input1 `shiftL` 32)
      keyed = input64 `xor` bitflip
   in rrmxmx keyed (fromIntegral len)

len9to16 :: B.ByteString -> Int -> Word64
len9to16 input len =
  let bitflip1 = rdLE64 kSecretBytes 24 `xor` rdLE64 kSecretBytes 32
      bitflip2 = rdLE64 kSecretBytes 40 `xor` rdLE64 kSecretBytes 48
      inputLo = rdLE64 input 0 `xor` bitflip1
      inputHi = rdLE64 input (len - 8) `xor` bitflip2
      acc =
        fromIntegral len + swap64 inputLo + inputHi
          + mul128fold64 inputLo inputHi
   in avalanche acc

len17to128 :: B.ByteString -> Int -> Word64
len17to128 input len =
  let secret = kSecretBytes
      base = fromIntegral len * prime64_1
      mix o s = mix16B input o secret s
      with32 = base + (if len > 32 then mix 16 32 + mix (len - 32) 48 else 0)
      with64 =
        with32
          + ( if len > 64
                then mix 32 64 + mix (len - 48) 80
                else 0
            )
      with96 =
        with64
          + ( if len > 96
                then mix 48 96 + mix (len - 64) 112
                else 0
            )
      acc = with96 + mix 0 0 + mix (len - 16) 16
   in avalanche acc

len129to240 :: B.ByteString -> Int -> Word64
len129to240 input len =
  let secret = kSecretBytes
      acc0 = fromIntegral len * prime64_1
      nbRounds = len `div` 16
      first8 = mixLoop 0 0 8 (\i -> mix16B input (16 * i) secret (16 * i))
      accEnd0 = mix16B input (len - 16) secret (136 - 17)
      acc1 = avalanche (acc0 + first8)
      rest
        | nbRounds <= 8 = 0
        | otherwise =
            mixLoop 0 8 nbRounds (\i -> mix16B input (16 * i) secret (16 * (i - 8) + 3))
   in avalanche (acc1 + accEnd0 + rest)
  where
    -- Strict left fold over a half-open index range: no intermediate
    -- list, matching @sum@ element order (addition is associative
    -- mod 2^64, so the digest is unchanged).
    mixLoop acc i end f
      | i >= end = acc
      | otherwise = mixLoop (acc + f i) (i + 1) end f

-- | Strict 8-lane working accumulator for the long-key path. The old
-- @[Word64]@ version paid @splitAt@\/@(++)@ per lane update per stripe;
-- the tuple keeps every lane update O(1) with strict lanes.
data Acc8 = Acc8 !Word64 !Word64 !Word64 !Word64 !Word64 !Word64 !Word64 !Word64

-- | Total lane update (lanes are @0..7@ by construction; the fallback
-- keeps the function total without crashing on out-of-range input).
updAcc :: Int -> (Word64 -> Word64) -> Acc8 -> Acc8
updAcc i f (Acc8 a0 a1 a2 a3 a4 a5 a6 a7) = case i of
  0 -> Acc8 (f a0) a1 a2 a3 a4 a5 a6 a7
  1 -> Acc8 a0 (f a1) a2 a3 a4 a5 a6 a7
  2 -> Acc8 a0 a1 (f a2) a3 a4 a5 a6 a7
  3 -> Acc8 a0 a1 a2 (f a3) a4 a5 a6 a7
  4 -> Acc8 a0 a1 a2 a3 (f a4) a5 a6 a7
  5 -> Acc8 a0 a1 a2 a3 a4 (f a5) a6 a7
  6 -> Acc8 a0 a1 a2 a3 a4 a5 (f a6) a7
  7 -> Acc8 a0 a1 a2 a3 a4 a5 a6 (f a7)
  _ -> Acc8 a0 a1 a2 a3 a4 a5 a6 a7

-- | One scalar accumulate round (port of @XXH3_scalarRound@).
scalarRound :: Acc8 -> B.ByteString -> Int -> B.ByteString -> Int -> Int -> Acc8
scalarRound accL input io secret so lane =
  let dataVal = rdLE64 input (io + lane * 8)
      dataKey = dataVal `xor` rdLE64 secret (so + lane * 8)
      step1 = updAcc (lane `xor` 1) (+ dataVal) accL
      addend = (dataKey .&. 0xFFFFFFFF) * (dataKey `shiftR` 32)
   in updAcc lane (+ addend) step1

accumulate512 :: Acc8 -> B.ByteString -> Int -> B.ByteString -> Int -> Acc8
accumulate512 accL input io secret so = goB3 accL 0
  where
    -- Totality (INV-QUAL-004): explicit strict tail recursion over the
    -- eight lanes (identical accumulator to the retired strict
    -- library fold on every input).
    goB3 a lane
      | lane > 7 = a
      | otherwise =
          let a' = scalarRound a input io secret so lane
           in a' `seq` goB3 a' (lane + 1)

-- | One scalar scramble round (port of @XXH3_scalarScrambleRound@).
scrambleRound :: Acc8 -> B.ByteString -> Int -> Int -> Acc8
scrambleRound accL secret so lane =
  let key64 = rdLE64 secret (so + lane * 8)
   in updAcc lane (\a -> (xorshift64 a 47 `xor` key64) * prime32_1) accL

scrambleAcc :: Acc8 -> B.ByteString -> Int -> Acc8
scrambleAcc accL secret so = goB3 accL 0
  where
    -- Totality (INV-QUAL-004): explicit strict tail recursion over the
    -- eight lanes (identical accumulator to the retired strict
    -- library fold on every input).
    goB3 a lane
      | lane > 7 = a
      | otherwise =
          let a' = scrambleRound a secret so lane
           in a' `seq` goB3 a' (lane + 1)

initAcc :: Acc8
initAcc =
  Acc8
    prime32_3
    prime64_1
    prime64_2
    prime64_3
    prime64_4
    prime32_2
    prime64_5
    prime32_1

-- | Mix one lane pair @(2*i, 2*i+1)@ (pair index @0..3@ by
-- construction; the fallback pins pair 3 and keeps totality).
mixPair :: Acc8 -> Int -> B.ByteString -> Int -> Word64
mixPair (Acc8 a0 a1 a2 a3 a4 a5 a6 a7) i secret so =
  let (x, y) = case i of
        0 -> (a0, a1)
        1 -> (a2, a3)
        2 -> (a4, a5)
        _ -> (a6, a7)
   in mul128fold64
        (x `xor` rdLE64 secret so)
        (y `xor` rdLE64 secret (so + 8))

-- | Long-key path (input longer than 240 bytes), seed 0.
--
-- Strict tail-recursive stripe\/block loops: no intermediate index
-- lists and no lazy @foldl@ thunk chains over blocks.
longHash :: B.ByteString -> Int -> Word64
longHash input len =
  let secret = kSecretBytes
      nbStripesPerBlock = (192 - 64) `div` 8 -- 16
      blockLen = 64 * nbStripesPerBlock -- 1024
      nbBlocks = (len - 1) `div` blockLen
      runBlock accL n =
        scrambleAcc (stripeLoop accL 0) secret (192 - 64)
        where
          stripeLoop a j
            | j >= nbStripesPerBlock = a
            | otherwise =
                stripeLoop
                  (accumulate512 a input (n * blockLen + j * 64) secret (j * 8))
                  (j + 1)
      blocked = blockLoop initAcc 0
        where
          blockLoop a n
            | n >= nbBlocks = a
            | otherwise = blockLoop (runBlock a n) (n + 1)
      nbStripes = ((len - 1) - blockLen * nbBlocks) `div` 64
      tailed = tailLoop blocked 0
        where
          tailLoop a j
            | j >= nbStripes = a
            | otherwise =
                tailLoop
                  (accumulate512 a input (nbBlocks * blockLen + j * 64) secret (j * 8))
                  (j + 1)
      final =
        accumulate512 tailed input (len - 64) secret (192 - 64 - 7)
      start = fromIntegral len * prime64_1
      merged =
        start
          + mixPair final 0 secret 11
          + mixPair final 1 secret 27
          + mixPair final 2 secret 43
          + mixPair final 3 secret 59
   in avalanche merged

-- | U64le length prefix: no concatenation ambiguity between fields.
lenPrefixed32 :: B.ByteString -> B.ByteString
lenPrefixed32 bs =
  BL.toStrict (BB.toLazyByteString (putU64le (fromIntegral (B.length bs)) <> BB.byteString bs))

-- | Domain-separated symbol digest:
-- @SHA-256("pkg-cas-sym/2" lp(unitId) lp(mod) lp(occ) lp(nsByte))@.
-- Length-prefixing (not NUL separators) keeps distinct triples
-- distinct even when a field itself contains a zero byte.
symDigest :: B.ByteString -> B.ByteString -> B.ByteString -> NsTag -> B.ByteString
symDigest unitId modName occ ns =
  sha256
    ( B.concat
        [ utf8Encode "pkg-cas-sym/2"
        , lenPrefixed32 unitId
        , lenPrefixed32 modName
        , lenPrefixed32 occ
        , lenPrefixed32 (B.singleton (nsTagCode ns))
        ]
    )

-- Note [PkgCas Epoch Hashing (INV-COMP-008)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'casEpochHash' binds every epoch component a cache key must never
-- alias across: the caller components (wire\/call\/RTS digests, in
-- order), the canonical CAS-schema tag and schema version, the
-- explicit @ghc-jvm-link@ v3 format tag and schema version
-- ('pkgCasLinkFormatTag' \/ 'pkgCasLinkSchemaVersion'), and the
-- optimization-level tag. Each component is length-prefixed under a
-- fixed domain string, so distinct component lists can never collide
-- by concatenation ambiguity. An empty list, an unbounded component
-- (short\/empty\/all-zero), an out-of-range level, or an over-bound
-- list is 'Nothing' (fail closed): an epoch with a missing or
-- truncated leg must never hash to a key at all.
--
-- | Domain-separated epoch digest over @components@ at optimization
-- @level@, or 'Nothing' when the component list (or any leg) is empty,
-- when @level@ is outside the supported @0..3@ range, when the list
-- exceeds 'maxCasDepKeys', or when any component is not a bound
-- 32-byte SHA-256 digest (short, empty, or all-zero sentinel legs
-- would derive keys no honest epoch can reach, aliasing distinct
-- compiler\/RTS\/codegen identities onto truncated key material).
-- See Note [PkgCas Epoch Hashing (INV-COMP-008)] and
-- Note [PkgCas Strict SHA-256 Key Components] in "PkgCasFormat".
casEpochHash :: Word8 -> [B.ByteString] -> Maybe B.ByteString
casEpochHash lvl components
  | lvl > 3 = Nothing
  | null components = Nothing
  | length components > maxCasDepKeys = Nothing
  | any (not . isBoundSha256Digest) components = Nothing
  | otherwise =
      Just
        ( sha256
            ( B.concat
                [ utf8Encode "pkg-cas-epoch/2"
                , lenPrefixed32 pkgCasSchemaTag
                , BL.toStrict (BB.toLazyByteString (putU32le pkgCasSchemaVersion))
                , lenPrefixed32 pkgCasLinkFormatTag
                , BL.toStrict (BB.toLazyByteString (putU32le pkgCasLinkSchemaVersion))
                , lenPrefixed32 (pkgCasOptLevelTag lvl)
                , B.concat (map lenPrefixed32 components)
                ]
            )
        )

-- | Epoch equality: both digests must be bound 32-byte SHA-256
-- outputs (full length and not the all-zero unbound sentinel) and
-- byte-identical. A truncated, empty, or zero digest never compares
-- equal -- not even to itself -- so a corrupt epoch cannot pass as
-- the live one. See Note [PkgCas SHA-256 Digest Shape].
sameCasEpoch :: B.ByteString -> B.ByteString -> Bool
sameCasEpoch a b =
  isBoundSha256Digest a && isBoundSha256Digest b && sameSha256Digest a b

-- | Position hash: @LE64(digest[0..8])@ selects candidates. Total:
-- a short digest (never produced by 'symDigest') hashes as zero
-- instead of crashing the host on corrupt input.
posHash :: B.ByteString -> Word64
posHash digest
  | B.length digest < 8 = 0
  | otherwise =
      let b i = fromIntegral (B.index digest i) :: Word64
       in b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24)
            .|. (b 4 `shiftL` 32) .|. (b 5 `shiftL` 40) .|. (b 6 `shiftL` 48)
            .|. (b 7 `shiftL` 56)

-- | Control byte: top 7 bits of the digest (@0x00..0x7F@, never EMPTY).
h2Of :: B.ByteString -> Word8
h2Of digest
  | B.null digest = 0
  | otherwise = B.index digest 0 `shiftR` 1

-- | @XXH3_64bits@ with seed 0 over a strict byte string.
-- See Note [XXH3-64 Short-Key Avalanche].
xxh3_64 :: B.ByteString -> Word64
xxh3_64 input =
  let len = B.length input
   in if len <= 16
        then
          if len > 8
            then len9to16 input len
            else
              if len >= 4
                then len4to8 input len
                else
                  if len > 0
                    then len1to3 input len
                    else avalanche64 (rdLE64 kSecretBytes 56 `xor` rdLE64 kSecretBytes 64)
        else
          if len <= 128
            then len17to128 input len
            else
              if len <= 240
                then len129to240 input len
                else longHash input len
