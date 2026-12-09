{-# LANGUAGE Haskell2010 #-}
-- |
-- Module      : GHC.Driver.UnifiedCasLinker
-- Description : In-process @.pkg-cas@ artifact linker (Goal 0037 Phase D3)
--
-- Deterministic epoch-keyed CAS artifact linker for the unified @ghc@
-- executable (see @INV-COMP-007@): it derives @.pkg-cas@ keys from the
-- strict compiler+RTS+codegen+CAS-schema epoch fingerprint required by
-- @INV-COMP-008@, stores objects in an atomic in-process CAS, and
-- verifies closed-world link order plus per-artifact digest closure,
-- failing closed on stale epochs, missing home units, absent CAS
-- objects, corrupt or truncated binary entries, magic mismatches, or
-- digest drift.
--
-- The implementation is Hadrian-free and links only against @base@
-- (see @INV-COMP-006@): the SHA-256 digest used for epoch
-- fingerprints and CAS keys is implemented purely in this module.
--
-- See Note [Cas epoch binding].
module GHC.Driver.UnifiedCasLinker
  ( CasError (..)
  , renderCasError
  , CasObject (..)
  , CasStore
  , emptyCasStore
  , casSize
  , casMember
  , casPut
  , casGet
  , CasEpoch (..)
  , mkCasEpoch
  , EpochError (..)
  , renderEpochError
  , isHexFingerprint
  , isToken
  , sha256Hex
  , epochMaterial
  , epochFingerprint
  , validateEpoch
  , CasKey (..)
  , renderCasKey
  , parseCasKey
  , casKeyMaterial
  , deriveCasKey
  , pkgCasMagic
  , maxCasUidBytes
  , maxCasContentBytes
  , encodeCasEntry
  , decodeCasEntry
  , verifyClosureDigests
  , HomeUnit (..)
  , parseHomeUnit
  , renderHomeUnit
  , orderHomeUnits
  , verifyLinkOrder
  , linkAndVerify
  , UnitModule (..)
  , mkUnitModule
  , checkUnitModuleGraph
  , unitModuleDeps
  , verifyUnitClosure
  ) where

import Data.Bits (complement, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (chr, ord)
import Data.List (intercalate, sort)
import Data.Word (Word32, Word8)

-- Note [Cas epoch binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 requires that the linker never serve stale artifacts:
-- every link plan is bound to the SHA-256 fingerprint of the exact
-- compiler, RTS, codegen backend, and CAS-schema quadruple it was
-- derived against.  'CasEpoch' carries the expected quadruple,
-- 'epochMaterial' renders it canonically, and 'epochFingerprint'
-- digests it.  A caller presents a fingerprint alongside each link
-- query; 'validateEpoch' fails closed (no link order is returned)
-- unless the presenter is well-formed lowercase hex and matches the
-- expected digest exactly.  See 'linkAndVerify' for the combined
-- gate, which additionally rejects unknown home units, dependency
-- cycles, and absent CAS objects before any link order is emitted.
-- See Note [Closed-world link order].

-- ---------------------------------------------------------------------------
-- Errors
-- ---------------------------------------------------------------------------

-- | Fail-closed CAS linker errors.  Every constructor renders through
-- 'renderCasError'; no partial input ever yields a link order.
data CasError
  = CasParseError String
  | CasBadUnitId String
  | CasEmptyContent String
  | CasBadKey String
  | CasDuplicateUnitId String
  | CasBadMagic String
  | CasTruncated String
  | CasDigestMismatch String
  | CasMissingHomeUnit String String
  | CasMissingObject String String
  | CasUnknownKey String
  | CasCycle [String]
  | CasEpochError EpochError
  | CasBadModule String
  | CasDuplicateModule String
  | CasMissingModule String String
  | CasMissingUnitHome String String
  | CasSpuriousHomeUnit String
  | CasUnitDepMismatch String
  deriving (Eq, Show)

-- | Render a 'CasError' for diagnostics (never on stdout).
renderCasError :: CasError -> String
renderCasError err = case err of
  CasParseError msg -> "malformed cas entry: " ++ msg
  CasBadUnitId uid -> "bad home-unit id: " ++ uid
  CasEmptyContent uid -> "empty cas content for unit: " ++ uid
  CasBadKey key -> "bad cas key: " ++ key
  CasDuplicateUnitId uid -> "duplicate home-unit id: " ++ uid
  CasBadMagic seen -> "bad pkg-cas magic: " ++ seen
  CasTruncated what -> "truncated pkg-cas entry: " ++ what
  CasDigestMismatch uid -> "cas digest mismatch for unit: " ++ uid
  CasMissingHomeUnit uid dep ->
    "missing home unit: " ++ uid ++ " depends on " ++ dep
  CasMissingObject uid art ->
    "missing cas object: " ++ uid ++ " needs " ++ art
  CasUnknownKey key -> "unknown cas key: " ++ key
  CasCycle uids ->
    "cyclic home-unit dependencies: " ++ intercalate " " uids
  CasEpochError e -> renderEpochError e
  CasBadModule modName -> "bad module name: " ++ modName
  CasDuplicateModule modName -> "duplicate module: " ++ modName
  CasMissingModule modName imp ->
    "module " ++ modName ++ " imports unknown module: " ++ imp
  CasMissingUnitHome uid modName ->
    "missing home unit: " ++ uid ++ " needed by module " ++ modName
  CasSpuriousHomeUnit uid -> "home unit with no modules: " ++ uid
  CasUnitDepMismatch uid ->
    "declared unit dependencies do not match module imports for unit: "
      ++ uid

-- | Epoch validation failures.  See Note [Cas epoch binding].
data EpochError
  = EpochMalformedPresenter String
  | EpochStale
  | EpochBadExpected String
  deriving (Eq, Show)

-- | Render an 'EpochError' for diagnostics (never on stdout).
renderEpochError :: EpochError -> String
renderEpochError err = case err of
  EpochMalformedPresenter _ -> "malformed presenting fingerprint"
  EpochStale -> "stale cas epoch"
  EpochBadExpected msg -> "bad expected epoch: " ++ msg

-- ---------------------------------------------------------------------------
-- Hex fingerprints and pure SHA-256 (base only)
-- ---------------------------------------------------------------------------

-- | True for exactly 64 lowercase hex characters (a SHA-256 digest in
-- canonical form).  Uppercase, truncated, or empty presenters are
-- rejected so epoch comparison cannot be confused by formatting.
isHexFingerprint :: String -> Bool
isHexFingerprint fp = length fp == 64 && all isHexLower fp
  where
    isHexLower :: Char -> Bool
    isHexLower c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | SHA-256 of a 'String' (UTF-8 encoded), rendered as 64 lowercase
-- hex characters.  Pure @base@-only implementation; see the oracle
-- check in the triad test against @hashlib.sha256@.
sha256Hex :: String -> String
sha256Hex input = concatMap word32Hex (sha256 (padBytes (utf8Encode input)))

-- | UTF-8 encode a 'String' into bytes.
utf8Encode :: String -> [Word8]
utf8Encode chars = case chars of
  [] -> []
  (c : rest) -> utf8EncodeChar c ++ utf8Encode rest

-- | UTF-8 encode a single 'Char' into bytes.
utf8EncodeChar :: Char -> [Word8]
utf8EncodeChar c
  | n < 0x80 = [fromIntegral n]
  | n < 0x800 =
      [ fromIntegral (0xC0 + n `div` 64)
      , fromIntegral (0x80 + n `mod` 64)
      ]
  | n < 0x10000 =
      [ fromIntegral (0xE0 + n `div` 4096)
      , fromIntegral (0x80 + (n `div` 64) `mod` 64)
      , fromIntegral (0x80 + n `mod` 64)
      ]
  | otherwise =
      [ fromIntegral (0xF0 + n `div` 262144)
      , fromIntegral (0x80 + (n `div` 4096) `mod` 64)
      , fromIntegral (0x80 + (n `div` 64) `mod` 64)
      , fromIntegral (0x80 + n `mod` 64)
      ]
  where
    n :: Int
    n = ord c

-- | Strict left fold.  Defined locally (rather than importing
-- 'Data.List.foldl'' or relying on a 'Prelude.foldl'' that only
-- newer @base@ versions provide) so the module builds identically —
-- and warning-free under '-Werror' — on every pinned toolchain.
strictFoldl :: (b -> a -> b) -> b -> [a] -> b
strictFoldl f z xs = case xs of
  [] -> z
  (y : ys) -> let z' = f z y in z' `seq` strictFoldl f z' ys

-- | SHA-256 padding: 0x80, zeroes to length 56 mod 64, then the
-- 64-bit big-endian bit length.
padBytes :: [Word8] -> [Word8]
padBytes bytes = bytes ++ [0x80] ++ zeroes ++ lengthBytes
  where
    bitLen :: Int
    bitLen = length bytes * 8
    zeroesNeeded :: Int
    zeroesNeeded = (56 - ((length bytes + 1) `mod` 64)) `mod` 64
    zeroes :: [Word8]
    zeroes = replicate zeroesNeeded 0
    lengthBytes :: [Word8]
    lengthBytes =
      [ fromIntegral ((bitLen `div` 0x100000000000000) `mod` 0x100)
      , fromIntegral ((bitLen `div` 0x1000000000000) `mod` 0x100)
      , fromIntegral ((bitLen `div` 0x10000000000) `mod` 0x100)
      , fromIntegral ((bitLen `div` 0x100000000) `mod` 0x100)
      , fromIntegral ((bitLen `div` 0x1000000) `mod` 0x100)
      , fromIntegral ((bitLen `div` 0x10000) `mod` 0x100)
      , fromIntegral ((bitLen `div` 0x100) `mod` 0x100)
      , fromIntegral (bitLen `mod` 0x100)
      ]

-- | Compress padded bytes into the eight SHA-256 state words.
sha256 :: [Word8] -> [Word32]
sha256 padded = strictFoldl compress initialState (blocksOf64 padded)

-- | Split bytes into 64-byte blocks (input is a multiple of 64 after
-- 'padBytes'; a short tail can only arise from misuse and is dropped
-- rather than hashed ambiguously).
blocksOf64 :: [Word8] -> [[Word8]]
blocksOf64 bytes
  | length bytes < 64 = []
  | otherwise = take 64 bytes : blocksOf64 (drop 64 bytes)

-- | One SHA-256 compression round over a 64-byte block.
compress :: [Word32] -> [Word8] -> [Word32]
compress st block = zipWith (+) st [a', b', c', d', e', f', g', h']
  where
    sched :: [Word32]
    sched = buildSchedule (blockWords block)
    (a', b', c', d', e', f', g', h') =
      strictFoldl roundStep (listToState st) (zip shaConstants sched)

-- | Convert a state list back to its eight working variables; a
-- malformed state list degrades to the initial constants so the
-- digest never depends on partial list access.
listToState :: [Word32] -> (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
listToState st = case st ++ repeat 0 of
  (a : b : c : d : e : f : g : h : _) -> (a, b, c, d, e, f, g, h)
  _ -> tuple8 initialState

-- | Project a state list to an 8-tuple (total: short lists yield zeroes).
tuple8 :: [Word32] -> (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
tuple8 ws = case ws ++ repeat 0 of
  (a : b : c : d : e : f : g : h : _) -> (a, b, c, d, e, f, g, h)
  _ -> (0, 0, 0, 0, 0, 0, 0, 0)

-- | One SHA-256 round.
roundStep
  :: (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
  -> (Word32, Word32)
  -> (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
roundStep (a, b, c, d, e, f, g, h) (k, w) = (t1 + t2, a, b, c, d + t1, e, f, g)
  where
    s1 :: Word32
    s1 = rotR e 6 `xor` rotR e 11 `xor` rotR e 25
    ch :: Word32
    ch = (e .&. f) `xor` (complement e .&. g)
    t1 :: Word32
    t1 = h + s1 + ch + k + w
    s0 :: Word32
    s0 = rotR a 2 `xor` rotR a 13 `xor` rotR a 22
    mj :: Word32
    mj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
    t2 :: Word32
    t2 = s0 + mj

-- | Rotate right over 32 bits.
rotR :: Word32 -> Int -> Word32
rotR x n = (x `shiftR` n) .|. (x `shiftL` (32 - n))

-- | SHA-256 initial state.
initialState :: [Word32]
initialState =
  [ 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
  ]

-- | SHA-256 round constants.
shaConstants :: [Word32]
shaConstants =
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

-- | Sixteen big-endian words from a 64-byte block (short tails read
-- as zero; only full blocks are hashed by 'sha256').
blockWords :: [Word8] -> [Word32]
blockWords block = map wordAt [0 .. 15]
  where
    wordAt :: Int -> Word32
    wordAt i = strictFoldl step 0 (take 4 (drop (i * 4) block ++ repeat 0))
    step :: Word32 -> Word8 -> Word32
    step acc b = acc * 256 + fromIntegral b

-- | Extend sixteen words to the full 64-word message schedule.
buildSchedule :: [Word32] -> [Word32]
buildSchedule w16 = padded16 ++ go padded16 48
  where
    padded16 :: [Word32]
    padded16 = take 16 (w16 ++ repeat 0)
    go :: [Word32] -> Int -> [Word32]
    go _ 0 = []
    go window n =
      let w = schedWord window
      in w : go (drop 1 window ++ [w]) (n - 1)

-- | One schedule word from the trailing 16-word window:
-- s1(w[i-2]) + w[i-7] + s0(w[i-15]) + w[i-16].
schedWord :: [Word32] -> Word32
schedWord window = case window ++ repeat 0 of
  (x0 : x1 : _ : _ : _ : _ : _ : _ : _ : x9 : _ : _ : _ : _ : x14 : _) ->
    smallSig1 x14 + x9 + smallSig0 x1 + x0
  _ -> 0

-- | Lowercase sigma function.
smallSig0 :: Word32 -> Word32
smallSig0 x = rotR x 7 `xor` rotR x 18 `xor` (x `shiftR` 3)

-- | Uppercase sigma function.
smallSig1 :: Word32 -> Word32
smallSig1 x = rotR x 17 `xor` rotR x 19 `xor` (x `shiftR` 10)

-- | Render one state word as eight lowercase hex characters.
word32Hex :: Word32 -> String
word32Hex w = map hexOf [28, 24, 20, 16, 12, 8, 4, 0]
  where
    hexOf :: Int -> Char
    hexOf s = hexChar (fromIntegral ((w `shiftR` s) .&. 0xF))

-- | Render a nibble as lowercase hex (total: out-of-range reads yield
-- \'?\' so rendering never throws).
hexChar :: Int -> Char
hexChar n = case n of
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
  _ -> '?'

-- ---------------------------------------------------------------------------
-- Small text helpers
-- ---------------------------------------------------------------------------

-- | True for non-empty strings without whitespace.
isToken :: String -> Bool
isToken s = not (null s) && all (not . isSpace) s
  where
    isSpace :: Char -> Bool
    isSpace c = c == ' ' || c == '\t' || c == '\r'

-- | Trim spaces, tabs, and carriage returns from both ends.
trim :: String -> String
trim = reverse . dropWhile isTrim . reverse . dropWhile isTrim
  where
    isTrim :: Char -> Bool
    isTrim c = c == ' ' || c == '\t' || c == '\r'

-- | Collect @key: value@ fields, rejecting malformed lines and
-- duplicate keys.
collectFields :: [String] -> Either CasError [(String, String)]
collectFields rawLines = go (filter (not . null . trim) rawLines) []
  where
    go :: [String] -> [(String, String)] -> Either CasError [(String, String)]
    go [] acc = Right (reverse acc)
    go (ln : rest) acc = case splitField ln of
      Nothing -> Left (CasParseError ("bad cas line: " ++ ln))
      Just (k, v)
        | null k -> Left (CasParseError ("empty cas key: " ++ ln))
        | k `elem` map fst acc ->
            Left (CasParseError ("duplicate cas key: " ++ k))
        | otherwise -> go rest ((k, v) : acc)

-- | Split a @key: value@ line on the first colon; the value is
-- trimmed, and may be empty.
splitField :: String -> Maybe (String, String)
splitField line = case break (== ':') line of
  (_, []) -> Nothing
  (k, _ : v) -> Just (trim k, trim v)

-- | Require a non-empty single-token field.
requireToken :: String -> [(String, String)] -> Either CasError String
requireToken key fields = case lookup key fields of
  Nothing -> Left (CasParseError ("missing cas key: " ++ key))
  Just v
    | isToken v -> Right v
    | otherwise -> Left (CasParseError ("bad cas value for " ++ key ++ ": " ++ v))

-- | Optional space-separated token list (missing key means @[]@).
optionalWords :: String -> [(String, String)] -> Either CasError [String]
optionalWords key fields = case lookup key fields of
  Nothing -> Right []
  Just v
    | all isToken (words v) -> Right (words v)
    | otherwise -> Left (CasParseError ("bad cas value for " ++ key ++ ": " ++ v))

-- | Require a well-formed hex fingerprint field.
requireHex :: String -> [(String, String)] -> Either CasError String
requireHex key fields = case lookup key fields of
  Nothing -> Left (CasParseError ("missing cas key: " ++ key))
  Just v
    | isHexFingerprint v -> Right v
    | otherwise -> Left (CasParseError ("bad cas digest for " ++ key))

-- ---------------------------------------------------------------------------
-- Epoch binding (INV-COMP-008)
-- ---------------------------------------------------------------------------

-- | The expected compiler+RTS+codegen+CAS-schema quadruple a link is
-- bound to.  See Note [Cas epoch binding].
data CasEpoch = CasEpoch
  { epochCompiler :: String
  , epochRts :: String
  , epochCodegen :: String
  , epochCasSchema :: String
  } deriving (Eq, Show)

-- | Bind an epoch quadruple, rejecting malformed expected
-- fingerprints and empty schema labels fail-closed.
-- See Note [Cas epoch binding].
mkCasEpoch :: String -> String -> String -> String -> Either EpochError CasEpoch
mkCasEpoch compiler rts codegen schema
  | not (isHexFingerprint compiler) =
      Left (EpochBadExpected "compiler fingerprint is not a digest")
  | not (isHexFingerprint rts) =
      Left (EpochBadExpected "rts fingerprint is not a digest")
  | not (isHexFingerprint codegen) =
      Left (EpochBadExpected "codegen fingerprint is not a digest")
  | not (isToken schema) =
      Left (EpochBadExpected "cas schema label is empty")
  | otherwise = Right (CasEpoch compiler rts codegen schema)

-- | Canonical epoch material: the exact bytes fingerprinted.
epochMaterial :: CasEpoch -> String
epochMaterial epoch =
  "compiler=" ++ epochCompiler epoch ++ "\n"
    ++ "rts=" ++ epochRts epoch ++ "\n"
    ++ "codegen=" ++ epochCodegen epoch ++ "\n"
    ++ "cas-schema=" ++ epochCasSchema epoch ++ "\n"

-- | Epoch fingerprint: SHA-256 of 'epochMaterial'.
epochFingerprint :: CasEpoch -> String
epochFingerprint = sha256Hex . epochMaterial

-- | Validate a presenting fingerprint against the expected epoch.
-- Malformed presenters and mismatches both fail closed with no
-- link information.  See Note [Cas epoch binding].
validateEpoch :: CasEpoch -> String -> Either EpochError ()
validateEpoch epoch presenter
  | not (isHexFingerprint presenter) =
      Left (EpochMalformedPresenter presenter)
  | presenter /= epochFingerprint epoch = Left EpochStale
  | otherwise = Right ()

-- ---------------------------------------------------------------------------
-- CAS keys (INV-COMP-008 key derivation)
-- ---------------------------------------------------------------------------

-- Note [CAS key derivation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- A CAS key binds the epoch fingerprint, the home-unit identity, and
-- the exact object bytes: 'casKeyMaterial' renders those three inputs
-- canonically and 'deriveCasKey' digests the rendering.  Rotating any
-- of compiler, RTS, codegen, or CAS schema therefore misses every
-- stale entry deterministically instead of reusing an incompatible
-- artifact.  See 'casPut' for insertion and 'linkAndVerify' for the
-- gate that refuses to link objects the store does not hold.

-- | A derived @.pkg-cas@ object key (a SHA-256 digest in canonical
-- lowercase hex.  See Note [CAS key derivation].
newtype CasKey = CasKey String
  deriving (Eq, Show)

-- | Render a 'CasKey' to its canonical hex form.
renderCasKey :: CasKey -> String
renderCasKey (CasKey h) = h

-- | Parse a 'CasKey', rejecting anything that is not a well-formed
-- digest fail-closed.
parseCasKey :: String -> Either CasError CasKey
parseCasKey s
  | isHexFingerprint s = Right (CasKey s)
  | otherwise = Left (CasBadKey s)

-- | Canonical key material: the exact bytes digested by
-- 'deriveCasKey'.  See Note [CAS key derivation].
casKeyMaterial :: CasEpoch -> String -> String -> String
casKeyMaterial epoch uid content =
  "cas-key/1\n"
    ++ "epoch=" ++ epochFingerprint epoch ++ "\n"
    ++ "unit-id: " ++ uid ++ "\n"
    ++ "content:\n"
    ++ content

-- | Derive the CAS key for a unit identity and its exact object
-- bytes under an epoch.  See Note [CAS key derivation].  The
-- function is total and deterministic: equal inputs always yield
-- equal keys.  Callers must pass single-token unit ids (as enforced
-- by 'parseHomeUnit' and 'casPut'); embedding whitespace would only
-- ever produce keys no well-formed unit can reference.
deriveCasKey :: CasEpoch -> String -> String -> CasKey
deriveCasKey epoch uid content =
  CasKey (sha256Hex (casKeyMaterial epoch uid content))

-- ---------------------------------------------------------------------------
-- Binary .pkg-cas entries (INV-COMP-008 / INV-QUAL-002)
-- ---------------------------------------------------------------------------

-- Note [Binary pkg-cas entries]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 epoch isolation and INV-QUAL-002 binary hygiene meet in
-- the binary entry codec.  'encodeCasEntry' serialises one CAS object
-- under an epoch as
--
--   magic(8) epoch-fp(64) uid-len(4BE) uid content-len(8BE) content key(64)
--
-- where @magic@ is 'pkgCasMagic', @epoch-fp@ is the expected
-- 'epochFingerprint', and @key@ is 'deriveCasKey' of the same triple.
-- 'decodeCasEntry' fails closed on short headers ('CasTruncated'),
-- magic mismatches ('CasBadMagic'), corrupt lengths, non-token unit
-- ids, epoch drift ('EpochStale': a rotated compiler, RTS, codegen, or
-- CAS-schema fingerprint never reuses a stale entry), and key drift
-- ('CasDigestMismatch': flipping any unit-id or content byte changes
-- the recomputed key).  Length caps ('maxCasUidBytes',
-- 'maxCasContentBytes') bound allocation before any buffer is taken.
-- Bytes travel as 'Char' codes @0..255@; anything wider is refused.
-- See Note [CAS key derivation] for the digest and
-- Note [Closed-world link order] for closure use.

-- | Binary entry magic: @pkg-cas@ format generation 1.
-- See Note [Binary pkg-cas entries].
pkgCasMagic :: String
pkgCasMagic = "PCAS0001"

-- | Maximum unit-id bytes accepted by the binary entry codec.
-- See Note [Binary pkg-cas entries].
maxCasUidBytes :: Int
maxCasUidBytes = 1024

-- | Maximum content bytes accepted by the binary entry codec.
-- See Note [Binary pkg-cas entries].
maxCasContentBytes :: Int
maxCasContentBytes = 16777216

-- | One byte as a 'Char' code (total: masked into @0..255@).
byteChar :: Int -> Char
byteChar n = chr (n `mod` 256)

-- | A 'Char' as a byte value; 'Nothing' outside @0..255@.
charByte :: Char -> Maybe Int
charByte c = case ord c <= 255 of
  True -> Just (ord c)
  False -> Nothing

-- | True for byte-range 'Char's only (the entry codec never hashes or
-- stores wider codes).
allBytes :: String -> Bool
allBytes chars = case chars of
  [] -> True
  (c : rest) -> case charByte c of
    Nothing -> False
    Just _ -> allBytes rest

-- | Take @n@ bytes ('Nothing' when the input is short).
takeBytes :: Int -> String -> Maybe (String, String)
takeBytes n input = case length input >= n of
  True -> Just (take n input, drop n input)
  False -> Nothing

-- | Big-endian 4-byte length prefix.
putWord32BE :: Int -> String
putWord32BE n =
  [ byteChar (n `div` 16777216)
  , byteChar (n `div` 65536)
  , byteChar (n `div` 256)
  , byteChar n
  ]

-- | Big-endian 8-byte length prefix.
putWord64BE :: Int -> String
putWord64BE n =
  [ byteChar (n `div` 72057594037927936)
  , byteChar (n `div` 281474976710656)
  , byteChar (n `div` 1099511627776)
  , byteChar (n `div` 4294967296)
  , byteChar (n `div` 16777216)
  , byteChar (n `div` 65536)
  , byteChar (n `div` 256)
  , byteChar n
  ]

-- | Read a big-endian 4-byte length ('Nothing' on short or non-byte
-- input; callers check the range).
bytesWord32 :: String -> Maybe Int
bytesWord32 bytes = case mapM charByte bytes of
  Just [b0, b1, b2, b3] ->
    Just (b0 * 16777216 + b1 * 65536 + b2 * 256 + b3)
  _ -> Nothing

-- | Read a big-endian 8-byte length ('Nothing' on short or non-byte
-- input; callers check the range).
bytesWord64 :: String -> Maybe Int
bytesWord64 bytes = case mapM charByte bytes of
  Just [b0, b1, b2, b3, b4, b5, b6, b7] ->
    Just
      ( b0 * 72057594037927936 + b1 * 281474976710656
          + b2 * 1099511627776 + b3 * 4294967296
          + b4 * 16777216 + b5 * 65536 + b6 * 256 + b7
      )
  _ -> Nothing

-- | Serialise one CAS object under an epoch (total on valid objects;
-- invalid unit ids, empty contents, non-byte codes, and over-cap
-- inputs fail closed with no bytes emitted).
-- See Note [Binary pkg-cas entries].
encodeCasEntry :: CasEpoch -> CasObject -> Either CasError String
encodeCasEntry epoch object
  | not (isToken uid) = Left (CasBadUnitId uid)
  | null content = Left (CasEmptyContent uid)
  | not (allBytes uid) = Left (CasParseError "non-byte in pkg-cas unit id")
  | length uid > maxCasUidBytes = Left (CasBadUnitId uid)
  | not (allBytes content) = Left (CasParseError "non-byte in pkg-cas content")
  | length content > maxCasContentBytes =
      Left (CasParseError "pkg-cas content too long")
  | otherwise =
      Right
        ( pkgCasMagic
            ++ epochFingerprint epoch
            ++ putWord32BE (length uid)
            ++ uid
            ++ putWord64BE (length content)
            ++ content
            ++ renderCasKey (deriveCasKey epoch uid content)
        )
  where
    uid :: String
    uid = objectUnit object
    content :: String
    content = objectBytes object

-- | Deserialise one binary entry under an epoch, failing closed on
-- corrupt, truncated, magic-mismatched, stale, or digest-drifted
-- input with no partial object.
-- See Note [Binary pkg-cas entries].
decodeCasEntry :: CasEpoch -> String -> Either CasError CasObject
decodeCasEntry epoch input =
  case takeBytes 8 input of
    Nothing -> Left (CasTruncated "short pkg-cas header")
    Just (magic, rest0) ->
      case magic == pkgCasMagic of
        False -> Left (CasBadMagic magic)
        True -> decodeEpochField epoch rest0

-- | Check the entry epoch binding: malformed epoch fields are corrupt
-- input, and a rotated epoch fingerprint is stale input.
-- See Note [Binary pkg-cas entries].
decodeEpochField :: CasEpoch -> String -> Either CasError CasObject
decodeEpochField epoch rest0 =
  case takeBytes 64 rest0 of
    Nothing -> Left (CasTruncated "short pkg-cas epoch")
    Just (epochField, rest1)
      | not (isHexFingerprint epochField) ->
          Left (CasParseError "bad pkg-cas epoch field")
      | epochField /= epochFingerprint epoch ->
          Left (CasEpochError EpochStale)
      | otherwise -> decodeUidField epoch rest1

-- | Check the unit-id framing: corrupt lengths, over-cap lengths,
-- short buffers, non-byte codes, and non-token ids fail closed.
-- See Note [Binary pkg-cas entries].
decodeUidField :: CasEpoch -> String -> Either CasError CasObject
decodeUidField epoch rest1 =
  case takeBytes 4 rest1 of
    Nothing -> Left (CasTruncated "short pkg-cas unit length")
    Just (lenBytes, rest2) ->
      case bytesWord32 lenBytes of
        Nothing -> Left (CasParseError "non-byte in pkg-cas unit length")
        Just uidLen
          | uidLen < 1 || uidLen > maxCasUidBytes ->
              Left (CasParseError "bad pkg-cas unit length")
          | otherwise ->
              case takeBytes uidLen rest2 of
                Nothing -> Left (CasTruncated "short pkg-cas unit id")
                Just (uid, rest3)
                  | not (allBytes uid) ->
                      Left (CasParseError "non-byte in pkg-cas unit id")
                  | not (isToken uid) -> Left (CasBadUnitId uid)
                  | otherwise -> decodeContentField epoch uid rest3

-- | Check the content framing: empty contents, over-cap lengths,
-- short buffers, and non-byte codes fail closed.
-- See Note [Binary pkg-cas entries].
decodeContentField :: CasEpoch -> String -> String -> Either CasError CasObject
decodeContentField epoch uid rest3 =
  case takeBytes 8 rest3 of
    Nothing -> Left (CasTruncated "short pkg-cas content length")
    Just (lenBytes, rest4) ->
      case bytesWord64 lenBytes of
        Nothing ->
          Left (CasParseError "non-byte in pkg-cas content length")
        Just contentLen
          | contentLen == 0 -> Left (CasEmptyContent uid)
          | contentLen > maxCasContentBytes ->
              Left (CasParseError "pkg-cas content too long")
          | otherwise ->
              case takeBytes contentLen rest4 of
                Nothing -> Left (CasTruncated "short pkg-cas content")
                Just (content, rest5)
                  | not (allBytes content) ->
                      Left (CasParseError "non-byte in pkg-cas content")
                  | otherwise -> decodeKeyField epoch uid content rest5

-- | Check the trailing key digest: malformed keys, key drift (any
-- flipped unit-id or content byte), and trailing garbage fail closed.
-- See Note [Binary pkg-cas entries].
decodeKeyField :: CasEpoch -> String -> String -> String -> Either CasError CasObject
decodeKeyField epoch uid content rest5 =
  case takeBytes 64 rest5 of
    Nothing -> Left (CasTruncated "short pkg-cas key")
    Just (keyField, rest6)
      | not (isHexFingerprint keyField) -> Left (CasBadKey keyField)
      | renderCasKey (deriveCasKey epoch uid content) /= keyField ->
          Left (CasDigestMismatch uid)
      | not (null rest6) ->
          Left (CasParseError "trailing bytes after pkg-cas entry")
      | otherwise -> Right (CasObject uid content)

-- ---------------------------------------------------------------------------
-- Atomic in-process CAS objects
-- ---------------------------------------------------------------------------

-- Note [Atomic in-process CAS]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The store is an abstract in-process map from key hex to object
-- bytes.  'casPut' is atomic by construction: it is a pure function
-- that either returns the unchanged store on invalid input (bad unit
-- id, empty content) or the fully installed store alongside the
-- derived key.  There is no partial insertion state to observe, and
-- re-putting an identical object is idempotent: the derived key is a
-- pure function of unit identity and bytes, so the store converges
-- instead of duplicating.  See 'casGet' for reads and
-- 'verifyLinkOrder' for the link-time membership check.

-- | One CAS object: the home-unit identity it was built for and its
-- exact bytes.
data CasObject = CasObject
  { objectUnit :: String
  , objectBytes :: String
  } deriving (Eq, Show)

-- | The abstract in-process CAS: key hex to object bytes.  The
-- constructor is not exported; stores are built only through
-- 'emptyCasStore' and 'casPut', which preserves the invariant that
-- every stored key is the 'deriveCasKey' of its unit and bytes
-- See Note [Atomic in-process CAS].
newtype CasStore = CasStore [(String, String)]
  deriving (Eq, Show)

-- | The empty CAS.
emptyCasStore :: CasStore
emptyCasStore = CasStore []

-- | Number of objects held by the store.
casSize :: CasStore -> Int
casSize (CasStore pairs) = length pairs

-- | True when the store holds an object under the given key hex.
casMember :: CasStore -> String -> Bool
casMember (CasStore pairs) art = art `elem` map fst pairs

-- | Atomically insert an object, deriving its key under the epoch
-- See Note [Atomic in-process CAS].  Bad unit ids and empty
-- contents fail closed with the store unchanged.
casPut :: CasStore -> CasEpoch -> CasObject -> Either CasError (CasStore, CasKey)
casPut (CasStore pairs) epoch object
  | not (isToken uid) = Left (CasBadUnitId uid)
  | null content = Left (CasEmptyContent uid)
  | otherwise = Right (CasStore (insertAbsent keyHex content pairs), key)
  where
    uid :: String
    uid = objectUnit object
    content :: String
    content = objectBytes object
    key :: CasKey
    key = deriveCasKey epoch uid content
    keyHex :: String
    keyHex = renderCasKey key
    insertAbsent :: String -> String -> [(String, String)] -> [(String, String)]
    insertAbsent k v existing = case lookup k existing of
      Just _ -> existing
      Nothing -> (k, v) : existing

-- | Read an object by key.  Unknown keys fail closed with no bytes
-- See Note [Atomic in-process CAS].
casGet :: CasStore -> CasKey -> Either CasError String
casGet (CasStore pairs) key = case lookup (renderCasKey key) pairs of
  Just content -> Right content
  Nothing -> Left (CasUnknownKey (renderCasKey key))

-- ---------------------------------------------------------------------------
-- Home units and closed-world link order
-- ---------------------------------------------------------------------------

-- Note [Closed-world link order]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A link plan is closed over the home units given: every dependency
-- must name another home unit in the same plan, every home unit must
-- have its artifact present in the CAS, and the dependency graph must
-- be acyclic.  'orderHomeUnits' checks identity uniqueness,
-- dependency closure, and acyclicity, emitting dependencies before
-- dependents with the smallest ready unit id winning each step so
-- concurrent resolutions agree byte-for-byte.  'verifyLinkOrder'
-- additionally requires CAS membership for every artifact, and
-- 'linkAndVerify' runs the epoch gate first, so a stale epoch,
-- a missing home unit, or an absent object closes the whole link
-- with no partial order.  See Note [Cas epoch binding].

-- | One home unit: the identity to link, the home-unit identities it
-- depends on, and the CAS key hex of its already-built artifact.
data HomeUnit = HomeUnit
  { homeId :: String
  , homeDepends :: [String]
  , homeArtifact :: String
  } deriving (Eq, Show)

-- | Canonical rendering of a 'HomeUnit' (fixed field order; see the
-- determinism round-trip check in the triad test).
renderHomeUnit :: HomeUnit -> String
renderHomeUnit unit = unlines
  [ "home-unit: " ++ homeId unit
  , "depends: " ++ unwords (homeDepends unit)
  , "artifact: " ++ homeArtifact unit
  ]

-- | Parse one home-unit entry.  Blank lines are ignored; every
-- non-blank line must be @key: value@; duplicate keys, missing
-- required fields (@home-unit@, @artifact@), whitespace-bearing
-- identifiers, and malformed artifact digests fail closed.  Unknown
-- keys are ignored so newer writers do not break the linker.
parseHomeUnit :: String -> Either CasError HomeUnit
parseHomeUnit input = do
  fields <- collectFields (lines input)
  uid <- requireToken "home-unit" fields
  depends <- optionalWords "depends" fields
  artifact <- requireHex "artifact" fields
  return
    (HomeUnit
      { homeId = uid
      , homeDepends = depends
      , homeArtifact = artifact
      })

-- | Topologically sort home units by 'homeDepends' (deterministic:
-- the smallest ready unit id wins each step).  Duplicate unit ids,
-- dependencies on absent home units, and cycles all fail closed
-- See Note [Closed-world link order].
orderHomeUnits :: [HomeUnit] -> Either CasError [HomeUnit]
orderHomeUnits units = do
  checkDuplicates (sort (map homeId units))
  mapM_ checkDeps units
  kahn [] units
  where
    checkDuplicates :: [String] -> Either CasError ()
    checkDuplicates ids = case ids of
      (a : b : rest)
        | a == b -> Left (CasDuplicateUnitId a)
        | otherwise -> checkDuplicates (b : rest)
      _ -> Right ()
    checkDeps :: HomeUnit -> Either CasError ()
    checkDeps unit = case filter (not . knownId) (homeDepends unit) of
      [] -> Right ()
      (dep : _) -> Left (CasMissingHomeUnit (homeId unit) dep)
    knownId :: String -> Bool
    knownId dep = dep `elem` map homeId units
    kahn :: [HomeUnit] -> [HomeUnit] -> Either CasError [HomeUnit]
    kahn emitted remaining = case remaining of
      [] -> Right (reverse emitted)
      _ -> case filter (ready emitted) (sortOnHomeId remaining) of
        [] -> Left (CasCycle (sort (map homeId remaining)))
        (next : _) ->
          kahn (next : emitted) (filter (not . sameId next) remaining)
    ready :: [HomeUnit] -> HomeUnit -> Bool
    ready emitted unit =
      all (`elem` map homeId emitted) (homeDepends unit)
    sameId :: HomeUnit -> HomeUnit -> Bool
    sameId a b = homeId a == homeId b

-- | Sort home units by unit id for deterministic output.
sortOnHomeId :: [HomeUnit] -> [HomeUnit]
sortOnHomeId = foldr insert []
  where
    insert :: HomeUnit -> [HomeUnit] -> [HomeUnit]
    insert u sorted = case sorted of
      [] -> [u]
      (v : rest)
        | homeId u <= homeId v -> u : v : rest
        | otherwise -> v : insert u rest

-- | Verify closed-world link order against the CAS: order the units,
-- then require every artifact to be present in the store.  Missing
-- objects fail closed with no partial order.
-- See Note [Closed-world link order].
verifyLinkOrder :: CasStore -> [HomeUnit] -> Either CasError [HomeUnit]
verifyLinkOrder store units = do
  ordered <- orderHomeUnits units
  mapM_ checkArtifact ordered
  return ordered
  where
    checkArtifact :: HomeUnit -> Either CasError ()
    checkArtifact unit
      | casMember store (homeArtifact unit) = Right ()
      | otherwise =
          Left (CasMissingObject (homeId unit) (homeArtifact unit))

-- Note [Dependency-closure digest verification]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Membership ('verifyLinkOrder') proves an artifact is present; it
-- does not prove the bytes still hash to the recorded key under the
-- presenting epoch.  'verifyClosureDigests' re-derives every artifact
-- key in topological order (see Note [Closed-world link order]) and
-- requires the recomputed digest to equal the recorded artifact.  A
-- rotated epoch therefore misses every stale entry deterministically
-- instead of reusing an incompatible artifact (INV-COMP-008), and
-- out-of-band corruption fails closed with 'CasDigestMismatch'.
-- Absent or malformed artifacts keep the 'CasMissingObject' refusal
-- that 'verifyLinkOrder' reports, so the combined gate never leaks a
-- partial order.  See Note [Binary pkg-cas entries] for the entry
-- codec that carries these digests.

-- | Verify closed-world link order against the CAS and re-derive
-- every artifact digest in order: ordering, membership, and digest
-- failures all close the whole link with no partial order.
-- See Note [Dependency-closure digest verification].
verifyClosureDigests :: CasEpoch -> CasStore -> [HomeUnit] -> Either CasError [HomeUnit]
verifyClosureDigests epoch store units =
  case orderHomeUnits units of
    Left err -> Left err
    Right ordered ->
      case checkAll ordered of
        Left err -> Left err
        Right () -> Right ordered
  where
    checkAll :: [HomeUnit] -> Either CasError ()
    checkAll [] = Right ()
    checkAll (unit : rest) =
      case checkOne unit of
        Left err -> Left err
        Right () -> checkAll rest
    checkOne :: HomeUnit -> Either CasError ()
    checkOne unit =
      case parseCasKey (homeArtifact unit) of
        Left _ ->
          Left (CasMissingObject (homeId unit) (homeArtifact unit))
        Right key ->
          case casGet store key of
            Left _ ->
              Left (CasMissingObject (homeId unit) (homeArtifact unit))
            Right content
              | renderCasKey (deriveCasKey epoch (homeId unit) content)
                  == homeArtifact unit ->
                  Right ()
              | otherwise -> Left (CasDigestMismatch (homeId unit))

-- | The combined INV-COMP-008 gate: validate the presenting epoch
-- fingerprint, then verify closed-world link order and re-derive
-- every artifact digest against the CAS.  Any failure closes the
-- whole link with no partial unit list.
-- See Note [Cas epoch binding].
-- See Note [Closed-world link order].
-- See Note [Dependency-closure digest verification].
linkAndVerify
  :: CasEpoch -> String -> CasStore -> [HomeUnit] -> Either CasError [HomeUnit]
linkAndVerify epoch presenter store units =
  case validateEpoch epoch presenter of
    Left e -> Left (CasEpochError e)
    Right () -> verifyClosureDigests epoch store units

-- ---------------------------------------------------------------------------
-- Module graph and .pkg-cas unit closure (Phase G2)
-- ---------------------------------------------------------------------------

-- Note [Unit-closure linking]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'linkAndVerify' proves a set of home units links, but it cannot
-- prove the units are the units the modules actually need.
-- 'verifyUnitClosure' closes that gap: it first checks the module
-- graph ('checkUnitModuleGraph': acyclic, every import known, no
-- duplicate modules), then derives the cross-unit dependencies
-- from the module imports ('unitModuleDeps') and requires them to
-- match the declared 'HomeUnit' dependencies exactly.  The closure
-- is closed in both directions: every unit a module belongs to
-- must have a home unit, every home unit must own at least one
-- module, and an undeclared cross-unit import or a spurious
-- declared dependency both fail closed.  Only then does the
-- existing epoch gate and digest-closure verification run, so a
-- module import cycle can never yield a link order even when the
-- declared unit graph happens to be acyclic.  See Note [Cas epoch
-- binding], Note [Closed-world link order], and
-- Note [Dependency-closure digest verification].

-- Note [CAS module records]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'UnitModule' is the linker-side mirror of the frontend module
-- node: module name, home unit, and imported module names as plain
-- strings.  The records are deliberately string-based rather than
-- imported from the frontend package, keeping each package
-- base-only with no dependency cycle between them; equality of the
-- two views is established by the callers that build both from the
-- same graph and by the derived-edge comparison in
-- 'verifyUnitClosure'.  See Note [Unit-closure linking].

-- | One module from the linker-side view: its name, the home unit
-- it belongs to, and the modules it imports (canonically sorted
-- when built through 'mkUnitModule').
-- See Note [CAS module records].
data UnitModule = UnitModule
  { umModule :: String
  , umUnit :: String
  , umImports :: [String]
  } deriving (Eq, Show)

-- | True for hierarchical module names (@Uppercase@ start, then
-- alphanumerics, underscores, dots, or primes), mirroring
-- the frontend rule.
isCasModuleName :: String -> Bool
isCasModuleName name =
  case name of
    (c : rest) -> isUpperChar c && all isModuleTail rest
    [] -> False
  where
    isUpperChar :: Char -> Bool
    isUpperChar c = c >= 'A' && c <= 'Z'
    isModuleTail :: Char -> Bool
    isModuleTail c =
      (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || c == '_'
        || c == '.'
        || c == '\''

-- | First repeated name, or 'Nothing' when all names are distinct.
findDuplicateName :: [String] -> Maybe String
findDuplicateName names = go [] names
  where
    go :: [String] -> [String] -> Maybe String
    go _ [] = Nothing
    go seen (name : rest)
      | elem name seen = Just name
      | otherwise = go (name : seen) rest

-- | First ill-formed module name in a list, if any.
firstBadModule :: [String] -> Maybe String
firstBadModule [] = Nothing
firstBadModule (name : rest)
  | isCasModuleName name = firstBadModule rest
  | otherwise = Just name

-- | Validate one module record shape.  A self-import is a
-- one-module import cycle and fails closed here.
checkUnitModule :: UnitModule -> Either CasError ()
checkUnitModule modu
  | not (isCasModuleName (umModule modu)) =
      Left (CasBadModule (umModule modu))
  | not (isToken (umUnit modu)) =
      Left (CasBadUnitId (umUnit modu))
  | elem (umModule modu) (umImports modu) =
      Left (CasCycle [umModule modu])
  | otherwise =
      case firstBadModule (umImports modu) of
        Just bad -> Left (CasBadModule bad)
        Nothing ->
          case findDuplicateName (umImports modu) of
            Just _dup ->
              Left
                (CasParseError
                   ("duplicate import in module: " ++ umModule modu))
            Nothing -> Right ()

-- | Build one module record, failing closed on bad module or unit
-- shapes, duplicate imports, and self-imports (cycles).  Imports
-- are stored sorted so ordering and rendering are canonical.
-- See Note [CAS module records].
mkUnitModule :: String -> String -> [String] -> Either CasError UnitModule
mkUnitModule modName uid imports =
  case checkUnitModule (UnitModule modName uid imports) of
    Left err -> Left err
    Right _ -> Right (UnitModule modName uid (sort imports))

-- | Sort module records by module name (insertion sort).
sortUnitModules :: [UnitModule] -> [UnitModule]
sortUnitModules [] = []
sortUnitModules (modu : rest) =
  insertModule modu (sortUnitModules rest)
  where
    insertModule :: UnitModule -> [UnitModule] -> [UnitModule]
    insertModule cand [] = [cand]
    insertModule cand (headModu : restModus)
      | umModule cand <= umModule headModu =
          cand : headModu : restModus
      | otherwise = headModu : insertModule cand restModus

-- | Check a module graph and order it deterministically (smallest
-- ready module name wins each Kahn step).  Empty graphs, duplicate
-- modules, unknown imports, and import cycles all fail closed with
-- no partial order; a cycle reports the sorted remaining modules.
-- See Note [Unit-closure linking].
checkUnitModuleGraph :: [UnitModule] -> Either CasError [UnitModule]
checkUnitModuleGraph mods = do
  checkNonEmpty
  mapM_ checkUnitModule mods
  checkDuplicates
  checkImportsKnown
  orderModules (sortUnitModules mods)
  where
    checkNonEmpty :: Either CasError ()
    checkNonEmpty
      | null mods = Left (CasParseError "empty unit module graph")
      | otherwise = Right ()
    checkDuplicates :: Either CasError ()
    checkDuplicates =
      case findDuplicateName (map umModule mods) of
        Just dup -> Left (CasDuplicateModule dup)
        Nothing -> Right ()
    checkImportsKnown :: Either CasError ()
    checkImportsKnown = mapM_ checkOne mods
      where
        checkOne :: UnitModule -> Either CasError ()
        checkOne modu = checkEach (umImports modu)
          where
            checkEach :: [String] -> Either CasError ()
            checkEach [] = Right ()
            checkEach (imp : rest) =
              case any matches mods of
                True -> checkEach rest
                False ->
                  Left (CasMissingModule (umModule modu) imp)
              where
                matches :: UnitModule -> Bool
                matches cand = umModule cand == imp
    orderModules :: [UnitModule] -> Either CasError [UnitModule]
    orderModules sorted = go [] sorted
      where
        go :: [UnitModule] -> [UnitModule] -> Either CasError [UnitModule]
        go emitted [] = Right (reverse emitted)
        go emitted remaining =
          case filter (ready emitted) remaining of
            [] ->
              Left (CasCycle (sort (map umModule remaining)))
            (next : _) ->
              go (next : emitted)
                 (filter (not . sameModule next) remaining)
        ready :: [UnitModule] -> UnitModule -> Bool
        ready emitted modu =
          all (`elem` map umModule emitted) (umImports modu)
        sameModule :: UnitModule -> UnitModule -> Bool
        sameModule a b = umModule a == umModule b

-- | Sorted-unique a string list (insertion sort plus dedup).
sortedUniqueNames :: [String] -> [String]
sortedUniqueNames [] = []
sortedUniqueNames (name : rest) =
  insertSortedName name (filter (/= name) (sortedUniqueNames rest))
  where
    insertSortedName :: String -> [String] -> [String]
    insertSortedName cand [] = [cand]
    insertSortedName cand (headName : restNames)
      | cand <= headName = cand : headName : restNames
      | otherwise = headName : insertSortedName cand restNames

-- | Cross-unit edges of a module graph: for each home unit
-- (sorted), the sorted home units of modules it imports from other
-- units.  Unknown imports contribute nothing; pass a graph
-- 'checkUnitModuleGraph' accepted.  See Note [Unit-closure linking].
unitModuleDeps :: [UnitModule] -> [(String, [String])]
unitModuleDeps mods = map depsOf (sortedUniqueNames (map umUnit mods))
  where
    depsOf :: String -> (String, [String])
    depsOf uid =
      ( uid
      , sortedUniqueNames
          [ unitOf imp
          | modu <- mods
          , umUnit modu == uid
          , imp <- umImports modu
          , not (null (unitOf imp))
          , unitOf imp /= uid
          ]
      )
    unitOf :: String -> String
    unitOf name = case filter matches mods of
      (found : _) -> umUnit found
      [] -> ""
      where
        matches :: UnitModule -> Bool
        matches cand = umModule cand == name

-- | Link a module graph against its home-unit closure: validate
-- the presenting epoch, check the module graph acyclic and closed,
-- require the derived cross-unit dependencies to match the
-- declared home-unit dependencies exactly (every module unit has a
-- home unit; every home unit owns a module), then verify CAS
-- membership and re-derived digests.  Any failure closes the whole
-- link with no partial order.  See Note [Unit-closure linking].
verifyUnitClosure
  :: CasEpoch -> String -> CasStore -> [HomeUnit] -> [UnitModule]
  -> Either CasError [HomeUnit]
verifyUnitClosure epoch presenter store units mods = do
  case validateEpoch epoch presenter of
    Left e -> Left (CasEpochError e)
    Right () -> Right ()
  orderedMods <- checkUnitModuleGraph mods
  mapM_ checkModuleHasHome orderedMods
  mapM_ checkHomeHasModules units
  mapM_ checkDeclaredMatches (unitModuleDeps orderedMods)
  verifyClosureDigests epoch store units
  where
    homeIds :: [String]
    homeIds = map homeId units
    checkModuleHasHome :: UnitModule -> Either CasError ()
    checkModuleHasHome modu =
      case elem (umUnit modu) homeIds of
        True -> Right ()
        False ->
          Left (CasMissingUnitHome (umUnit modu) (umModule modu))
    checkHomeHasModules :: HomeUnit -> Either CasError ()
    checkHomeHasModules unit =
      case elem (homeId unit) (map umUnit mods) of
        True -> Right ()
        False -> Left (CasSpuriousHomeUnit (homeId unit))
    checkDeclaredMatches :: (String, [String]) -> Either CasError ()
    checkDeclaredMatches (uid, derived) =
      case filter matches units of
        [] -> Left (CasMissingUnitHome uid uid)
        (found : _) ->
          case sort (homeDepends found) == derived of
            True -> Right ()
            False -> Left (CasUnitDepMismatch uid)
      where
        matches :: HomeUnit -> Bool
        matches cand = homeId cand == uid
