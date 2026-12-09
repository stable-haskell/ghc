{-# LANGUAGE Haskell2010 #-}
-- |
-- Module      : GHC.Driver.UnifiedPkgDb
-- Description : Native @.conf@ \/ @.pkg-cas@ package-db resolver (Goal 0037 Phase C3)
--
-- Deterministic GHC package-database resolver for the unified @ghc@
-- executable (see @INV-COMP-007@): it parses installed-package @.conf@
-- files and @.pkg-cas@ CAS receipts by unit id, resolves @-package@ \/
-- @-package-id@ \/ @-hide-all-packages@ visibility, and enforces the
-- strict compiler+RTS+CAS-schema epoch binding required by
-- @INV-COMP-008@, failing closed on epoch mismatch or cyclic unit
-- dependencies.
--
-- The implementation is Hadrian-free and links only against @base@
-- (see @INV-COMP-006@): the SHA-256 digest used for epoch
-- fingerprints is implemented purely in this module.
--
-- See Note [PkgDb epoch binding].
module GHC.Driver.UnifiedPkgDb
  ( PkgDbError (..)
  , renderPkgDbError
  , PkgUnit (..)
  , parseConf
  , renderConf
  , CasReceipt (..)
  , parseCasReceipt
  , renderCasReceipt
  , PkgFlag (..)
  , parsePkgArgs
  , resolveVisibility
  , PkgEpoch (..)
  , mkPkgEpoch
  , EpochError (..)
  , renderEpochError
  , isHexFingerprint
  , sha256Hex
  , epochMaterial
  , epochFingerprint
  , validateEpoch
  , topoSortUnits
  , resolveAndValidate
  , parsePackageDb
  , resolveUnitClosure
  , resolveClosureAndValidate
  , topoOrderedModules
  , LinkPlan (..)
  , emptyLinkPlan
  , parseLinkArgs
  , renderLinkPlan
  , linkPlanForUnits
  , expandPkgRoot
  ) where

import Data.Bits (complement, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (intercalate, isPrefixOf, sort)
import qualified Data.List as List (foldl')
import Data.Word (Word32, Word8)

-- Note [PkgDb epoch binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008 requires that running tools never serve stale package
-- metadata: every package-db query is bound to the SHA-256 fingerprint
-- of the exact compiler, RTS, and CAS-schema triple it was resolved
-- against.  'PkgEpoch' carries the expected triple, 'epochMaterial'
-- renders it canonically, and 'epochFingerprint' digests it.  A caller
-- presents a fingerprint alongside each query; 'validateEpoch' fails
-- closed (no units are returned) unless the presenter is well-formed
-- lowercase hex and matches the expected digest exactly.  See
-- 'resolveAndValidate' for the combined gate, which additionally
-- rejects cyclic unit dependencies before any visibility is computed.

-- ---------------------------------------------------------------------------
-- Errors
-- ---------------------------------------------------------------------------

-- | Fail-closed package-db errors.  Every constructor renders through
-- 'renderPkgDbError'; no partial input ever yields a unit list.
data PkgDbError
  = DbParseError String
  | DbUnknownPackage String
  | DbUnknownUnitId String
  | DbBadFlag String
  | DbDanglingDep String String
  | DbCycle [String]
  | DbDuplicateUnitId String
  | DbEpoch EpochError
  | DbBadLinkArg String
  deriving (Eq, Show)

-- | Render a 'PkgDbError' for diagnostics (never on stdout).
renderPkgDbError :: PkgDbError -> String
renderPkgDbError err = case err of
  DbParseError msg -> "malformed package-db entry: " ++ msg
  DbUnknownPackage name -> "unknown package: " ++ name
  DbUnknownUnitId uid -> "unknown unit id: " ++ uid
  DbBadFlag tok -> "bad package flag: " ++ tok
  DbDanglingDep uid dep ->
    "dangling unit dependency: " ++ uid ++ " depends on " ++ dep
  DbCycle uids -> "cyclic unit dependencies: " ++ intercalate " " uids
  DbDuplicateUnitId uid -> "duplicate unit id: " ++ uid
  DbEpoch e -> renderEpochError e
  DbBadLinkArg tok -> "bad link argument: " ++ tok

-- | Epoch validation failures (see Note [PkgDb epoch binding]).
data EpochError
  = EpochMalformedPresenter String
  | EpochStale
  | EpochBadExpected String
  deriving (Eq, Show)

-- | Render an 'EpochError' for diagnostics (never on stdout).
renderEpochError :: EpochError -> String
renderEpochError err = case err of
  EpochMalformedPresenter _ -> "malformed presenting fingerprint"
  EpochStale -> "stale package-db epoch"
  EpochBadExpected msg -> "bad expected epoch triple: " ++ msg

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
      [ fromIntegral (0xC0 + (n `div` 64))
      , fromIntegral (0x80 + (n `mod` 64))
      ]
  | n < 0x10000 =
      [ fromIntegral (0xE0 + (n `div` 4096))
      , fromIntegral (0x80 + ((n `div` 64) `mod` 64))
      , fromIntegral (0x80 + (n `mod` 64))
      ]
  | otherwise =
      [ fromIntegral (0xF0 + (n `div` 262144))
      , fromIntegral (0x80 + ((n `div` 4096) `mod` 64))
      , fromIntegral (0x80 + ((n `div` 64) `mod` 64))
      , fromIntegral (0x80 + (n `mod` 64))
      ]
  where
    n :: Int
    n = ord c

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
sha256 padded = List.foldl' compress initialState (blocksOf64 padded)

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
      List.foldl' roundStep (listToState st) (zip shaConstants sched)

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
    s1 = rotR e 6 `xor` rotR e 11 `xor` rotR e 25
    ch = (e .&. f) `xor` (complement e .&. g)
    t1 = h + s1 + ch + k + w
    s0 = rotR a 2 `xor` rotR a 13 `xor` rotR a 22
    mj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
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
    wordAt i = List.foldl' step 0 (take 4 (drop (i * 4) block ++ repeat 0))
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

-- | Lowercase sigma functions.
smallSig0 :: Word32 -> Word32
smallSig0 x = rotR x 7 `xor` rotR x 18 `xor` (x `shiftR` 3)

-- | Uppercase sigma functions.
smallSig1 :: Word32 -> Word32
smallSig1 x = rotR x 17 `xor` rotR x 19 `xor` (x `shiftR` 10)

-- | Render one state word as eight lowercase hex characters.
word32Hex :: Word32 -> String
word32Hex w = map hexDigit [28, 24, 20, 16, 12, 8, 4, 0]
  where
    hexDigit :: Int -> Char
    hexDigit s =
      let nibble = fromIntegral ((w `shiftR` s) .&. 0xF) :: Int
      in "0123456789abcdef" !!% nibble

-- | Total indexing into a string: out-of-range reads yield ' '?'' so
-- rendering never throws.
(!!%) :: String -> Int -> Char
(!!%) chars i
  | i < 0 = '?'
  | otherwise = go chars i
  where
    go [] _ = '?'
    go (c : _) 0 = c
    go (_ : rest) n = go rest (n - 1)

-- ---------------------------------------------------------------------------
-- Installed package units (.conf)
-- ---------------------------------------------------------------------------

-- | One installed package unit: the deterministic subset of a GHC
-- @.conf@ file the resolver needs.  'unitId' is the unit identity
-- (the @id@ field); 'unitDepends' holds depended-upon unit ids;
-- 'unitExposed' mirrors the @exposed@ field (hidden units need an
-- explicit flag to become visible).
data PkgUnit = PkgUnit
  { unitName :: String
  , unitVersion :: String
  , unitId :: String
  , unitDepends :: [String]
  , unitExposed :: Bool
  , unitModules :: [String]
  , unitLibraryDirs :: [String]
  , unitHsLibraries :: [String]
  , unitExtraLibraries :: [String]
  , unitFrameworks :: [String]
  } deriving (Eq, Show)

-- | Canonical rendering of a 'PkgUnit' (fixed field order; see the
-- determinism round-trip check in the triad test).
renderConf :: PkgUnit -> String
renderConf unit = unlines
  [ "name: " ++ unitName unit
  , "version: " ++ unitVersion unit
  , "id: " ++ unitId unit
  , "depends: " ++ unwords (unitDepends unit)
  , "exposed: " ++ (if unitExposed unit then "True" else "False")
  , "exposed-modules: " ++ unwords (unitModules unit)
  , "library-dirs: " ++ unwords (unitLibraryDirs unit)
  , "hs-libraries: " ++ unwords (unitHsLibraries unit)
  , "extra-libraries: " ++ unwords (unitExtraLibraries unit)
  , "frameworks: " ++ unwords (unitFrameworks unit)
  ]

-- | Parse one @.conf@ unit entry.  Blank lines are ignored; every
-- non-blank line must be @key: value@; duplicate keys, missing
-- required fields (@name@, @version@, @id@), and whitespace-bearing
-- identifiers fail closed.  Unknown keys are ignored so newer
-- @ghc-pkg@ fields do not break the resolver.
parseConf :: String -> Either PkgDbError PkgUnit
parseConf input = do
  fields <- collectFields (lines input)
  name <- requireToken "name" fields
  version <- requireToken "version" fields
  uid <- requireToken "id" fields
  depends <- optionalWords "depends" fields
  exposed <- parseExposed fields
  modules_ <- optionalModules fields
  libDirs <- optionalWords "library-dirs" fields
  hsLibs <- optionalWords "hs-libraries" fields
  extraLibs <- optionalWords "extra-libraries" fields
  frameworks_ <- optionalWords "frameworks" fields
  return
    (PkgUnit
      { unitName = name
      , unitVersion = version
      , unitId = uid
      , unitDepends = depends
      , unitExposed = exposed
      , unitModules = modules_
      , unitLibraryDirs = libDirs
      , unitHsLibraries = hsLibs
      , unitExtraLibraries = extraLibs
      , unitFrameworks = frameworks_
      })

-- | Collect @key: value@ fields, rejecting malformed lines and
-- duplicate keys.  Real boot @.conf@ files wrap long values onto
-- indented continuation lines: a line beginning with a space or tab
-- extends the previous field (joined with one space), and a
-- continuation before any field fails closed.  Blank lines are
-- ignored, so continuations after a blank line still extend the
-- last field, matching the wrapped descriptions in boot files.
collectFields :: [String] -> Either PkgDbError [(String, String)]
collectFields rawLines = go (filter (not . null . trim) rawLines) []
  where
    go :: [String] -> [(String, String)] -> Either PkgDbError [(String, String)]
    go [] acc = Right (reverse acc)
    go (ln : rest) acc
      | isIndented ln = case acc of
          [] -> Left
            (DbParseError ("continuation without field: " ++ trim ln))
          ((k, v) : acc') ->
            go rest ((k, appendValue v (trim ln)) : acc')
      | otherwise = case splitField ln of
          Nothing -> Left (DbParseError ("bad conf line: " ++ ln))
          Just (k, v)
            | null k -> Left (DbParseError ("empty conf key: " ++ ln))
            | k `elem` map fst acc ->
                Left (DbParseError ("duplicate conf key: " ++ k))
            | otherwise -> go rest ((k, v) : acc)
    isIndented :: String -> Bool
    isIndented ln = case ln of
      (c : _) -> c == ' ' || c == '\t'
      [] -> False
    appendValue :: String -> String -> String
    appendValue [] cont = cont
    appendValue value cont = value ++ " " ++ cont

-- | Split a @key: value@ line on the first colon; the value is
-- trimmed, and may be empty.
splitField :: String -> Maybe (String, String)
splitField line = case break (== ':') line of
  (_, []) -> Nothing
  (k, _ : v) -> Just (trim k, trim v)

-- | Require a non-empty single-token field.  A value wrapped in
-- double quotes (as boot files emit for paths) is unquoted first.
requireToken :: String -> [(String, String)] -> Either PkgDbError String
requireToken key fields = case lookup key fields of
  Nothing -> Left (DbParseError ("missing conf key: " ++ key))
  Just raw ->
    let v = unquote raw
    in if isToken v
         then Right v
         else Left (DbParseError ("bad conf value for " ++ key ++ ": " ++ raw))

-- | Strip one layer of surrounding double quotes, if present.
unquote :: String -> String
unquote value = case value of
  ('"' : rest)
    | not (null rest) && last rest == '"' -> init rest
  _other -> value

-- | Optional whitespace-separated token list (missing key means
-- @[]@).  Tokens may be double-quoted; every token must be a single
-- whitespace-free token or parsing fails closed.
optionalWords :: String -> [(String, String)] -> Either PkgDbError [String]
optionalWords key fields = case lookup key fields of
  Nothing -> Right []
  Just v ->
    let toks = splitConfWords False v
    in if all isToken toks
         then Right toks
         else Left (DbParseError ("bad conf value for " ++ key ++ ": " ++ v))

-- | Optional @exposed-modules@ list: comma- and whitespace-separated
-- module names as boot files emit them, including re-export entries
-- of the form @Module from unit-id:Module@, which contribute the
-- re-exported name.  A dangling @from@ fails closed.
optionalModules :: [(String, String)] -> Either PkgDbError [String]
optionalModules fields = case lookup "exposed-modules" fields of
  Nothing -> Right []
  Just v -> resolveFrom v (splitConfWords True v)
  where
    resolveFrom :: String -> [String] -> Either PkgDbError [String]
    resolveFrom value toks = case toks of
      [] -> Right []
      ("from" : _rest) ->
        Left (DbParseError ("bad exposed-modules value: " ++ value))
      (tok : "from" : _reexport : rest)
        | isToken tok -> (tok :) <$> resolveFrom value rest
      (_tok : "from" : []) ->
        Left (DbParseError ("bad exposed-modules value: " ++ value))
      (tok : rest)
        | isToken tok -> (tok :) <$> resolveFrom value rest
        | otherwise ->
            Left (DbParseError ("bad exposed-modules value: " ++ value))

-- | Split a conf value into tokens on whitespace (and, when the
-- flag is set, commas), honouring double quotes: quoted text forms
-- one token with the quotes removed.  Empty tokens are dropped.
splitConfWords :: Bool -> String -> [String]
splitConfWords splitCommas = go False [] []
  where
    go :: Bool -> String -> [String] -> String -> [String]
    go _inQuote cur acc [] = reverse (pushConfToken cur acc)
    go inQuote cur acc (c : rest)
      | c == '"' = go (not inQuote) cur acc rest
      | not inQuote && isConfSeparator splitCommas c =
          go inQuote [] (pushConfToken cur acc) rest
      | otherwise = go inQuote (c : cur) acc rest

-- | Separator predicate for 'splitConfWords'.
isConfSeparator :: Bool -> Char -> Bool
isConfSeparator splitCommas sep =
  sep == ' ' || sep == '\t' || sep == '\r'
    || (splitCommas && sep == ',')

-- | Push the reversed current token onto the accumulator, dropping
-- empty tokens.
pushConfToken :: String -> [String] -> [String]
pushConfToken curRev acc = case reverse curRev of
  [] -> acc
  tok -> tok : acc

-- | Parse the @exposed@ field (missing means exposed).
parseExposed :: [(String, String)] -> Either PkgDbError Bool
parseExposed fields = case lookup "exposed" fields of
  Nothing -> Right True
  Just "True" -> Right True
  Just "False" -> Right False
  Just v -> Left (DbParseError ("bad exposed value: " ++ v))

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

-- ---------------------------------------------------------------------------
-- CAS receipts (.pkg-cas)
-- ---------------------------------------------------------------------------

-- | A @.pkg-cas@ receipt binding one unit id to its CAS artifact and
-- the compiler+RTS fingerprints it was built against.
data CasReceipt = CasReceipt
  { receiptUnitId :: String
  , receiptArtifact :: String
  , receiptCasSchema :: String
  , receiptCompiler :: String
  , receiptRts :: String
  } deriving (Eq, Show)

-- | Canonical rendering of a 'CasReceipt' (fixed field order).
renderCasReceipt :: CasReceipt -> String
renderCasReceipt receipt = unlines
  [ "unit-id: " ++ receiptUnitId receipt
  , "artifact-sha256: " ++ receiptArtifact receipt
  , "cas-schema: " ++ receiptCasSchema receipt
  , "compiler-fingerprint: " ++ receiptCompiler receipt
  , "rts-fingerprint: " ++ receiptRts receipt
  ]

-- | Parse one @.pkg-cas@ receipt; every fingerprint field must be a
-- well-formed digest and identifiers must be single tokens, otherwise
-- parsing fails closed.
parseCasReceipt :: String -> Either PkgDbError CasReceipt
parseCasReceipt input = do
  fields <- collectFields (lines input)
  uid <- requireToken "unit-id" fields
  artifact <- requireHex "artifact-sha256" fields
  schema <- requireToken "cas-schema" fields
  compiler <- requireHex "compiler-fingerprint" fields
  rts <- requireHex "rts-fingerprint" fields
  return
    (CasReceipt
      { receiptUnitId = uid
      , receiptArtifact = artifact
      , receiptCasSchema = schema
      , receiptCompiler = compiler
      , receiptRts = rts
      })

-- | Require a well-formed hex fingerprint field.
requireHex :: String -> [(String, String)] -> Either PkgDbError String
requireHex key fields = case lookup key fields of
  Nothing -> Left (DbParseError ("missing receipt key: " ++ key))
  Just v
    | isHexFingerprint v -> Right v
    | otherwise -> Left (DbParseError ("bad receipt digest for " ++ key))

-- ---------------------------------------------------------------------------
-- Visibility flags (-package / -package-id / -hide-all-packages)
-- ---------------------------------------------------------------------------

-- | Package visibility flags mirroring the @ghc@ command line.
data PkgFlag
  = FlagHideAllPackages
  | FlagPackage String
  | FlagPackageId String
  deriving (Eq, Show)

-- | Parse command-line style package flags.  @-hide-all-packages@
-- stands alone; @-package@ and @-package-id@ each consume the next
-- argument.  Anything else fails closed.
parsePkgArgs :: [String] -> Either PkgDbError [PkgFlag]
parsePkgArgs args = case args of
  [] -> Right []
  ("-hide-all-packages" : rest) ->
    (FlagHideAllPackages :) <$> parsePkgArgs rest
  ("-package" : name : rest)
    | "-" `isPrefixOf` name ->
        Left (DbBadFlag "-package needs a package name")
    | not (isToken name) ->
        Left (DbBadFlag ("-package needs a package name, got: " ++ name))
    | otherwise -> (FlagPackage name :) <$> parsePkgArgs rest
  ("-package" : []) -> Left (DbBadFlag "-package needs a package name")
  ("-package-id" : uid : rest)
    | isToken uid -> (FlagPackageId uid :) <$> parsePkgArgs rest
    | otherwise -> Left (DbBadFlag ("-package-id needs a unit id, got: " ++ uid))
  ("-package-id" : []) -> Left (DbBadFlag "-package-id needs a unit id")
  (tok : _) -> Left (DbBadFlag tok)

-- | Resolve visibility over a unit list.  Units with 'unitExposed'
-- set start visible; 'FlagHideAllPackages' hides everything named so
-- far; 'FlagPackage' exposes every unit with that package name;
-- 'FlagPackageId' exposes one unit id.  Unknown names and unknown
-- ids fail closed.  The result is deduplicated and sorted by unit id
-- so concurrent resolutions agree byte-for-byte.
resolveVisibility :: [PkgFlag] -> [PkgUnit] -> Either PkgDbError [PkgUnit]
resolveVisibility flags units =
  sortOnUnitId <$> go initialVisible flags
  where
    initialVisible :: [PkgUnit]
    initialVisible = filter unitExposed units
    go :: [PkgUnit] -> [PkgFlag] -> Either PkgDbError [PkgUnit]
    go visible rest = case rest of
      [] -> Right visible
      (FlagHideAllPackages : fs) -> go [] fs
      (FlagPackage name : fs) -> case filter (matchesName name) units of
        [] -> Left (DbUnknownPackage name)
        found -> go (unionUnits visible found) fs
      (FlagPackageId uid : fs) -> case filter (matchesId uid) units of
        [] -> Left (DbUnknownUnitId uid)
        (found : _) -> go (unionUnits visible [found]) fs
    matchesName :: String -> PkgUnit -> Bool
    matchesName name unit = unitName unit == name
    matchesId :: String -> PkgUnit -> Bool
    matchesId uid unit = unitId unit == uid

-- | Union two unit lists, deduplicated by unit id.
unionUnits :: [PkgUnit] -> [PkgUnit] -> [PkgUnit]
unionUnits acc found =
  acc ++ filter (\u -> not (unitId u `elem` map unitId acc)) found

-- | Sort units by unit id for deterministic output.
sortOnUnitId :: [PkgUnit] -> [PkgUnit]
sortOnUnitId = foldr insert []
  where
    insert :: PkgUnit -> [PkgUnit] -> [PkgUnit]
    insert u sorted = case sorted of
      [] -> [u]
      (v : rest)
        | unitId u <= unitId v -> u : v : rest
        | otherwise -> v : insert u rest

-- ---------------------------------------------------------------------------
-- Epoch binding (INV-COMP-008)
-- ---------------------------------------------------------------------------

-- | The expected compiler+RTS+CAS-schema triple a resolution is
-- bound to (see Note [PkgDb epoch binding]).
data PkgEpoch = PkgEpoch
  { epochCompiler :: String
  , epochRts :: String
  , epochCasSchema :: String
  } deriving (Eq, Show)

-- | Bind an epoch triple, rejecting malformed expected fingerprints
-- and empty schema labels fail-closed.
mkPkgEpoch :: String -> String -> String -> Either EpochError PkgEpoch
mkPkgEpoch compiler rts schema
  | not (isHexFingerprint compiler) =
      Left (EpochBadExpected "compiler fingerprint is not a digest")
  | not (isHexFingerprint rts) =
      Left (EpochBadExpected "rts fingerprint is not a digest")
  | not (isToken schema) =
      Left (EpochBadExpected "cas schema label is empty")
  | otherwise = Right (PkgEpoch compiler rts schema)

-- | Canonical epoch material: the exact bytes fingerprinted.
epochMaterial :: PkgEpoch -> String
epochMaterial epoch =
  "compiler=" ++ epochCompiler epoch ++ "\n"
    ++ "rts=" ++ epochRts epoch ++ "\n"
    ++ "cas-schema=" ++ epochCasSchema epoch ++ "\n"

-- | Epoch fingerprint: SHA-256 of 'epochMaterial'.
epochFingerprint :: PkgEpoch -> String
epochFingerprint = sha256Hex . epochMaterial

-- | Validate a presenting fingerprint against the expected epoch.
-- Malformed presenters and mismatches both fail closed with no
-- unit information.
validateEpoch :: PkgEpoch -> String -> Either EpochError ()
validateEpoch epoch presenter
  | not (isHexFingerprint presenter) =
      Left (EpochMalformedPresenter presenter)
  | presenter /= epochFingerprint epoch = Left EpochStale
  | otherwise = Right ()

-- ---------------------------------------------------------------------------
-- Dependency order and the combined gate
-- ---------------------------------------------------------------------------

-- | Topologically sort units by 'unitDepends' (deterministic: the
-- smallest ready unit id wins each step).  Duplicate unit ids,
-- dependencies on absent units, and cycles all fail closed.
topoSortUnits :: [PkgUnit] -> Either PkgDbError [PkgUnit]
topoSortUnits units = do
  checkDuplicates (sort (map unitId units))
  mapM_ checkDeps units
  kahn [] units
  where
    checkDuplicates :: [String] -> Either PkgDbError ()
    checkDuplicates ids = case ids of
      (a : b : rest)
        | a == b -> Left (DbDuplicateUnitId a)
        | otherwise -> checkDuplicates (b : rest)
      _ -> Right ()
    checkDeps :: PkgUnit -> Either PkgDbError ()
    checkDeps unit = case filter (not . knownId) (unitDepends unit) of
      [] -> Right ()
      (dep : _) -> Left (DbDanglingDep (unitId unit) dep)
    knownId :: String -> Bool
    knownId dep = dep `elem` map unitId units
    kahn :: [PkgUnit] -> [PkgUnit] -> Either PkgDbError [PkgUnit]
    kahn emitted remaining = case remaining of
      [] -> Right (reverse emitted)
      _ -> case filter (ready emitted) (sortOnUnitId remaining) of
        [] -> Left (DbCycle (sort (map unitId remaining)))
        (next : _) ->
          kahn (next : emitted) (filter (not . sameId next) remaining)
    ready :: [PkgUnit] -> PkgUnit -> Bool
    ready emitted unit =
      all (`elem` map unitId emitted) (unitDepends unit)
    sameId :: PkgUnit -> PkgUnit -> Bool
    sameId a b = unitId a == unitId b

-- | The combined INV-COMP-008 gate: validate the presenting epoch
-- fingerprint, reject cyclic or dangling unit dependencies, then
-- resolve flag visibility.  Any failure closes the whole query with
-- no partial unit list.
resolveAndValidate
  :: PkgEpoch -> String -> [String] -> [PkgUnit] -> Either PkgDbError [PkgUnit]
resolveAndValidate epoch presenter args units = do
  case validateEpoch epoch presenter of
    Left e -> Left (DbEpoch e)
    Right () -> Right ()
  ordered <- topoSortUnits units
  flags <- parsePkgArgs args
  resolveVisibility flags ordered

-- ---------------------------------------------------------------------------
-- Boot package-db sets, unit closure, and module order
-- ---------------------------------------------------------------------------

-- Note [PkgDb boot sets and closure]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A boot @package.conf.d@ directory is a set of single-unit @.conf@
-- files.  'parsePackageDb' parses the concatenated form used by
-- loaders that read a whole directory at once: entries separated by
-- a line containing only @---@, each entry parsed by 'parseConf',
-- duplicate unit ids refused.  Input order is preserved (directory
-- readers sort file names before concatenating, so results are
-- deterministic).
--
-- 'resolveUnitClosure' is the linking view of visibility: the units
-- named by the flags (or every exposed unit by default) plus their
-- full transitive @depends@ closure, including hidden dependencies
-- such as the RTS unit, ordered dependencies-first by
-- 'topoSortUnits'.  A dependency on a unit absent from the db is
-- 'DbDanglingDep' and closes the whole query: no partial closure is
-- ever returned.  'resolveAndValidate' keeps its visibility-only
-- meaning; 'resolveClosureAndValidate' adds the closure under the
-- same INV-COMP-008 epoch gate.  See Note [PkgDb epoch binding].
-- See Note [PkgDb link plan].

-- | Parse a concatenated boot package-db text (entries separated by
-- @---@ lines) into units in input order, refusing malformed entries
-- and duplicate unit ids.  An empty text parses to an empty db.
parsePackageDb :: String -> Either PkgDbError [PkgUnit]
parsePackageDb input = do
  units <- mapM parseConf (splitConfChunks (lines input))
  checkDuplicateUnitIds units
  return units

-- | Split concatenated conf text on @---@ separator lines, dropping
-- chunks with no non-blank lines.
splitConfChunks :: [String] -> [String]
splitConfChunks rawLines = map unlines (filter (any (not . null . trim)) chunks)
  where
    chunks = go rawLines
    go :: [String] -> [[String]]
    go [] = [[]]
    go (ln : rest)
      | trim ln == "---" = [] : go rest
      | otherwise = case go rest of
          (chunk : more) -> (ln : chunk) : more
          [] -> [[ln]]

-- | Refuse a unit list carrying the same unit id twice.
checkDuplicateUnitIds :: [PkgUnit] -> Either PkgDbError ()
checkDuplicateUnitIds units = go (sort (map unitId units))
  where
    go :: [String] -> Either PkgDbError ()
    go ids = case ids of
      (a : b : rest)
        | a == b -> Left (DbDuplicateUnitId a)
        | otherwise -> go (b : rest)
      _ -> Right ()

-- | Resolve the transitive unit closure named by the flags (see
-- Note [PkgDb boot sets and closure]): named or exposed units plus
-- every transitive dependency, dependencies first.  Unknown
-- packages\/ids, dangling dependencies, duplicates, and cycles all
-- fail closed with no partial unit list.
-- See Note [PkgDb boot sets and closure].
resolveUnitClosure :: [PkgFlag] -> [PkgUnit] -> Either PkgDbError [PkgUnit]
resolveUnitClosure flags units = do
  visible <- resolveVisibility flags units
  closure <- collectClosure units visible
  topoSortUnits closure

-- | Collect roots plus their transitive dependencies from the db.
collectClosure :: [PkgUnit] -> [PkgUnit] -> Either PkgDbError [PkgUnit]
collectClosure units roots = go [] (map unitId roots)
  where
    go :: [PkgUnit] -> [String] -> Either PkgDbError [PkgUnit]
    go acc todo = case todo of
      [] -> Right acc
      (uid : rest)
        | uid `elem` map unitId acc -> go acc rest
        | otherwise -> case filter (matchesId uid) units of
            [] -> Left (DbUnknownUnitId uid)
            (unit : _) -> case filter (not . knownId) (unitDepends unit) of
              (dep : _) -> Left (DbDanglingDep uid dep)
              [] -> go (unit : acc) (unitDepends unit ++ rest)
    matchesId :: String -> PkgUnit -> Bool
    matchesId uid unit = unitId unit == uid
    knownId :: String -> Bool
    knownId dep = dep `elem` map unitId units

-- | Flatten exposed modules in topological unit order: dependencies
-- before dependents, each unit's modules in declared order.  This
-- is the multi-module order a frontend walks when it loads units
-- stub-first.  Dangling dependencies, duplicates, and cycles fail
-- closed via 'topoSortUnits'.
-- See Note [PkgDb boot sets and closure].
topoOrderedModules :: [PkgUnit] -> Either PkgDbError [(String, String)]
topoOrderedModules units = do
  ordered <- topoSortUnits units
  return [(unitId unit, modu) | unit <- ordered, modu <- unitModules unit]

-- | The INV-COMP-008 closure gate: validate the presenting epoch,
-- then resolve the transitive unit closure dependencies-first.  Any
-- failure closes the whole query with no partial unit list.
-- See Note [PkgDb boot sets and closure].
-- See Note [PkgDb epoch binding].
resolveClosureAndValidate
  :: PkgEpoch -> String -> [String] -> [PkgUnit] -> Either PkgDbError [PkgUnit]
resolveClosureAndValidate epoch presenter args units = do
  case validateEpoch epoch presenter of
    Left e -> Left (DbEpoch e)
    Right () -> Right ()
  flags <- parsePkgArgs args
  resolveUnitClosure flags units

-- ---------------------------------------------------------------------------
-- C FFI link plans
-- ---------------------------------------------------------------------------

-- Note [PkgDb link plan]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- 'parseLinkArgs' extracts the link-relevant slice of a C FFI command
-- line into a 'LinkPlan': object and archive operands, @-L@ library
-- search dirs (joined or separate), @-l@ libraries (joined, separate,
-- and the @-l:name@ exact-archive form), @-framework@ names, and
-- verbatim @-Wl,@ operands.  Anything else -- a dangling @-L@\/@-l@\/
-- @-framework@, an operand beginning with @-@, an unknown flag, or a
-- bare operand that is not an object\/archive file -- fails closed
-- with 'DbBadLinkArg' so a malformed link line can never silently
-- drop a library.  Object operands are recognised by extension
-- (@.o@, @.a@, @.so@, @.dylib@, @.obj@, @.lo@).
--
-- 'linkPlanForUnits' merges a resolved unit closure into a plan for
-- static linking: unit @library-dirs@ (with @${pkgroot}@ expanded
-- against the caller's root) join the search path, then libraries
-- render dependents-first (reverse topological order, the order a
-- static linker must see archives) as @hs-libraries@, the explicit
-- plan libraries in their given order, and @extra-libraries@.
-- 'renderLinkPlan' emits the canonical argv: objects, @-L@ dirs,
-- @-l@ libs, frameworks, then other operands.  See
-- Note [PkgDb boot sets and closure].

-- | A C FFI link plan extracted from command-line operands and\/or
-- package units (see Note [PkgDb link plan]).
data LinkPlan = LinkPlan
  { planObjects :: [String]
  , planLibDirs :: [String]
  , planLibs :: [String]
  , planFrameworks :: [String]
  , planOther :: [String]
  } deriving (Eq, Show)

-- | The empty link plan.
emptyLinkPlan :: LinkPlan
emptyLinkPlan = LinkPlan [] [] [] [] []

-- | Extract a 'LinkPlan' from C FFI link operands, fail-closed on
-- any malformed or unrecognised operand.
-- See Note [PkgDb link plan].
parseLinkArgs :: [String] -> Either PkgDbError LinkPlan
parseLinkArgs = go emptyLinkPlan
  where
    go :: LinkPlan -> [String] -> Either PkgDbError LinkPlan
    go plan toks = case toks of
      [] -> Right plan
      ("-L" : rest) -> case rest of
        (dir : rest')
          | validOperand dir -> go (addLibDir plan dir) rest'
        _other -> Left (DbBadLinkArg "-L")
      ("-l" : rest) -> case rest of
        (lib : rest')
          | validLibName lib -> go (addLib plan lib) rest'
        _other -> Left (DbBadLinkArg "-l")
      ("-framework" : rest) -> case rest of
        (name : rest')
          | validOperand name -> go (addFramework plan name) rest'
        _other -> Left (DbBadLinkArg "-framework")
      (tok : rest)
        | "-framework" `isPrefixOf` tok ->
            let name = drop 10 tok
            in if validOperand name
                 then go (addFramework plan name) rest
                 else Left (DbBadLinkArg tok)
        | "-L" `isPrefixOf` tok ->
            let dir = drop 2 tok
            in if validOperand dir
                 then go (addLibDir plan dir) rest
                 else Left (DbBadLinkArg tok)
        | "-l" `isPrefixOf` tok ->
            let lib = drop 2 tok
            in if validLibName lib
                 then go (addLib plan lib) rest
                 else Left (DbBadLinkArg tok)
        | "-Wl," `isPrefixOf` tok && isToken tok ->
            go (addOther plan tok) rest
        | isObjectToken tok -> go (addObject plan tok) rest
        | otherwise -> Left (DbBadLinkArg tok)
    addObject :: LinkPlan -> String -> LinkPlan
    addObject plan tok =
      plan { planObjects = planObjects plan ++ [tok] }
    addLibDir :: LinkPlan -> String -> LinkPlan
    addLibDir plan dir =
      plan { planLibDirs = planLibDirs plan ++ [dir] }
    addLib :: LinkPlan -> String -> LinkPlan
    addLib plan lib = plan { planLibs = planLibs plan ++ [lib] }
    addFramework :: LinkPlan -> String -> LinkPlan
    addFramework plan name =
      plan { planFrameworks = planFrameworks plan ++ [name] }
    addOther :: LinkPlan -> String -> LinkPlan
    addOther plan tok = plan { planOther = planOther plan ++ [tok] }

-- | A usable link operand: a non-empty single token not beginning
-- with @-@ (a following flag can never be swallowed as an operand).
validOperand :: String -> Bool
validOperand tok = isToken tok && not ("-" `isPrefixOf` tok)

-- | A usable library name: a valid operand, or the exact-archive
-- form @:name@ with a non-empty name.
validLibName :: String -> Bool
validLibName lib = case lib of
  (':' : rest) -> isToken rest
  _other -> validOperand lib

-- | True for object\/archive operands recognised by extension.
isObjectToken :: String -> Bool
isObjectToken tok =
  isToken tok && not ("-" `isPrefixOf` tok) && any (`isSuffixOf` tok) extensions
  where
    extensions = [".o", ".a", ".so", ".dylib", ".obj", ".lo"]
    isSuffixOf :: String -> String -> Bool
    isSuffixOf suffix word =
      drop (length word - length suffix) word == suffix
      && length suffix <= length word

-- | Deduplicate a token list preserving first occurrence order.
dedupPreserve :: [String] -> [String]
dedupPreserve = go []
  where
    go :: [String] -> [String] -> [String]
    go _seen [] = []
    go seen (tok : rest)
      | tok `elem` seen = go seen rest
      | otherwise = tok : go (tok : seen) rest

-- | Expand every @${pkgroot}@ placeholder in a path template
-- against the given package root (boot files spell install-relative
-- dirs this way).
expandPkgRoot :: String -> String -> String
expandPkgRoot root template = go template
  where
    placeholder = "${pkgroot}"
    go :: String -> String
    go [] = []
    go rest@(c : cs)
      | placeholder `isPrefixOf` rest =
          root ++ go (drop (length placeholder) rest)
      | otherwise = c : go cs

-- | Merge a resolved unit closure into a link plan (see
-- Note [PkgDb link plan]): expanded unit library dirs join the
-- search path, and unit Haskell\/extra libraries render
-- dependents-first around the plan's explicit libraries.
-- See Note [PkgDb link plan].
linkPlanForUnits :: String -> [PkgUnit] -> LinkPlan -> LinkPlan
linkPlanForUnits pkgroot closure plan = LinkPlan
  { planObjects = planObjects plan
  , planLibDirs =
      dedupPreserve
        (planLibDirs plan
          ++ map (expandPkgRoot pkgroot)
               (concatMap unitLibraryDirs closure))
  , planLibs =
      concatMap unitHsLibraries (reverse closure)
        ++ planLibs plan
        ++ concatMap unitExtraLibraries (reverse closure)
  , planFrameworks =
      dedupPreserve
        (planFrameworks plan
          ++ concatMap unitFrameworks (reverse closure))
  , planOther = planOther plan
  }

-- | Render a link plan as canonical argv: objects, @-L@ dirs,
-- @-l@ libs, @-framework@ pairs, then other operands verbatim.
-- See Note [PkgDb link plan].
renderLinkPlan :: LinkPlan -> [String]
renderLinkPlan plan =
  planObjects plan
    ++ map ("-L" ++) (planLibDirs plan)
    ++ map ("-l" ++) (planLibs plan)
    ++ concatMap (\name -> ["-framework", name]) (planFrameworks plan)
    ++ planOther plan
