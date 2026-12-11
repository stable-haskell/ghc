{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic 207-boot-module qualification core for Lane 14
-- (@cas-boot207@): declaration-SCC partitioning plus canonical
-- @H_sem@\/@H_mstg@ content hashing over real @.hs@ sources.
--
-- The runner complements the production sharp tools -- 'CoreSemHasher'
-- over desugared GHC Core and 'DeclSccGraph' over the unit surface --
-- by proving the corpus-level invariants over 207 real in-repo @.hs@
-- modules: total deterministic partitioning with zero missed @.hs-boot@
-- cycles, byte-stable content hashes across repeated runs, and
-- invariance under cosmetic comment, whitespace, and local alpha
-- edits. The Note titled Cas Boot207 Qualification below records the
-- corpus rule, the hash choice, and the documented limits of the
-- alpha normal form.
--
-- Note [Cas Boot207 Qualification]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  Corpus rule: every @.hs@ file under @native-hs/@, sorted by
--  @/@-separated relative path, excluding exactly the runner's own
--  two sources (@CasBoot207.hs@ and @CasBoot207Check.hs@, folded from
--  the retired per-lane island into @native-hs\/mstg\/@ under
--  Batch 22 Slot 1B) wherever they sort (self-stability: the
--  qualifying sources must not perturb the slice they qualify),
--  taking the first 207 entries. The 770 micro-island
--  probes under @native-hs\/plan\/@ sort after @native-hs\/mstg\/@
--  and therefore never enter the slice; no other directory is
--  excluded. The selection rule and the corpus digest are recorded in
--  the emitted report so drift is detectable.
--
--  Hash choice: 64-bit FNV-1a over UTF-8 bytes, rendered as 16
--  lowercase hex characters. This is the qualification runner's
--  canonical content hash only; production @H_sem@ addressing uses
--  SHA-256 through OS crypto (see 'CoreSemHasher'). FNV-1a keeps the
--  check dependency-free (@base@ + @containers@ + @bytestring@) so it
--  compiles with bare @ghc --make -Wall -Werror@ on @PATH@.
--
--  Epoch choice: the corpus-level boot epoch (see
--  Note [CasBoot207 Epoch SHA-256] below) is the one place this
--  module needs a cryptographic digest, so it alone goes to the
--  standard OS library (CommonCrypto @CC_SHA256@ on Darwin, OpenSSL
--  @SHA256@ elsewhere; Linux links need @-lcrypto@), the same rule
--  as 'PkgCasHash.sha256'. No hand-written cryptography, and the
--  FNV layer above is unchanged.
--
--  Lexer limits: a total, comment- and string-aware lexer. @--@ line
--  comments and nested @{- -}@ block comments are dropped; @{-# #-}@
--  pragmas are kept verbatim; @#@ at column 0 starts an opaque CPP
--  line kept verbatim; string and character literals are opaque but
--  preserved (literal edits move the hash). NUL bytes, invalid UTF-8,
--  unterminated block comments, and unterminated literals fail closed
--  with 'CorpusError'. A @#@ immediately followed by digits lexes as
--  one mark word (for example @#0@); such marks never occur in valid
--  source, so binder indices render and re-lex identically and the
--  normal form is a fixed point.
--
--  Alpha normal form limits: binding positions are discovered
--  lexically -- @\\@ binders before @->@, @forall@ binders before
--  @.@, single binders after @let@\/@where@, and equation arguments on
--  column-0 definition lines (stopping at guards and @=@; signatures
--  with @::@ are never binders). Binder occurrences rewrite to
--  positional @#k@ indices in first-binding order across the module.
--  Declaration permutation therefore moves the hash (conservative,
--  fail-safe direction); pure renamings preserving order share one
--  hash. Uppercase names and reserved words are never binders.
--
--  Note [B3 MSTG Eval Abi Perf]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  B3 (Batch 137) replaces quadratic traversals and repeated
--  per-element scans with single-pass builders, strict maps, and
--  difference lists, with byte-identical outputs and zero new flags
--  (INV-QUAL-006). Per-module deltas:
--
--  * 'CasBoot207': 'takeDotted' accumulates newest-first segments
--    with one trailing 'reverse'\/'intercalate' (was @acc ++ "." ++ w@
--    per segment); 'fnv1a64Hex' folds UTF-8 bytes directly (was an
--    intermediate @concatMap utf8EncodeChar@ list); 'canonicalRender'
--    and 'alphaNormalForm' join through one 'ShowS' pass (was
--    'intercalate'); 'hMstgOf' renders through 'ShowS' (was a
--    left-associated @(++)@ chain); 'discoverBinders' threads a
--    difference list (was @(++)@ per binder group); 'sccLayers'
--    indexes SCCs once in an 'IntMap' (was @drop i@ per lookup) and
--    drives Kahn with 'Set' membership (was @notElem@ scans).
--  * 'JvmPureRtsGen': 'hasSMT' is one 'ByteString.isInfixOf' scan
--    (was a per-position @take\/@==@ needle walk); 'layoutMethod'
--    tests jump targets against one shared 'Set' (was @elem@ over a
--    rebuilt list per label).
--  * 'JvmRtsAbi': one shared single-pass 'hasPrefix' (was two local
--    @take (length prefix)@ copies); 'productionOwnerFor' reads a
--    hoisted strict 'Map' (was a per-call 'lookup'); 'isDirectWorkerName'
--    tests one shared 'Set' (was 'any' over @(==)@); 'assertNoBridgeRt'
--    short-circuits on the first offender (was a full-list
--    comprehension); 'stripBLabel' uses a direct digit range (was
--    @elem ['0'..'9']@ per character).
--  * 'MstgEval': 'EvalStore' counters are strict (no @stNext@\/
--    @stForces@ thunk buildup across millions of allocations); the
--    unboxed-tuple constructor test matches two characters directly
--    (was 'Data.List.isPrefixOf').
--  * 'MstgTotal': audited (helpers are already total and single-pass;
--    no rewrite needed).
--  * 'PhaseIrs': audited (helpers are single already-total
--    traversals over small metadata; no rewrite needed).
--  * 'PureThBcoV2Eval': 'arithOps' reads a hoisted strict 'Map' (was
--    a per-node 'lookup' over 25 pairs); 'varOccs' and 'usedPrimops'
--    thread difference lists (were left-nested @(++)@ compositions).
--  * 'PureThLiveProbe': the GOT-slot fold is strict 'foldl'' (was
--    lazy 'foldl' over thousands of slots); 'printLeg' renders through
--    one 'ShowS' pass (was a left-associated @(++)@ chain).
--  * 'PureThMain': audited (argument parsing is already a single
--    linear walk with newest-first accumulation; no rewrite needed).
--  * 'WayDynShim': 'countMaterializedArtifacts' folds directly over
--    shims (was an intermediate @concatMap pairPaths@ list).
--  * 'WayErasure': audited ('acceptDynamicToo' is already
--    newest-first with one reversal; no rewrite needed).
module CasBoot207
  ( HashHex
  , hashHexText
  , parseHashHex
  , validHashHex
  , fnv1a64Hex
  , abiTag
  , Tok (..)
  , TokKind (..)
  , CorpusError (..)
  , ImportRef (..)
  , CorpusModule (..)
  , decodeCorpusFile
  , parseCorpusModule
  , ModuleGraph (..)
  , buildGraph
  , moduleSccs
  , sccLayers
  , layersValid
  , BootAudit (..)
  , auditBoot
  , canonicalRender
  , alphaNormalForm
  , hSemOf
  , hMstgOf
  , EpochHex (..)
  , epochHexText
  , parseEpochHex
  , validEpochHex
  , bootEpochDigest
  , verifyBootEpoch
  , epochField
  , utf8ByteLen
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Bits ((.&.), (.|.), shiftR, xor)
#ifdef darwin_HOST_OS
import Foreign.C.Types (CUInt (..))
#else
import Foreign.C.Types (CSize (..))
#endif
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import System.IO.Unsafe (unsafePerformIO)
import Data.Char (chr, isAlpha, isAlphaNum, isDigit, isLower, isSpace, ord)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.IntMap.Strict as IntMap
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Word (Word64, Word8)

-- ------------------------------------------------------------ hashes

-- | Canonical content hash: 16 lowercase hex characters.
newtype HashHex = HashHex String deriving (Eq, Ord, Show)

-- | Render a hash to its 16-character hex text.
hashHexText :: HashHex -> String
hashHexText (HashHex s) = s

-- | Parse a canonical hash; every malformed shape fails closed.
parseHashHex :: String -> Maybe HashHex
parseHashHex s
  | length s == 16 && all isHexLower s = Just (HashHex s)
  | otherwise = Nothing

isHexLower :: Char -> Bool
isHexLower c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

-- | Re-validate a 'HashHex' value by its canonical text: exactly 16
-- lowercase hex characters. Values minted by 'parseHashHex' and
-- 'fnv1a64Hex' always pass; the re-check keeps epoch derivation
-- fail-closed even if a future constructor admits other shapes
-- (INV-COMP-008).
validHashHex :: HashHex -> Bool
validHashHex h = parseHashHex (hashHexText h) == Just h

fnvOffset :: Word64
fnvOffset = 14695981039346656037

fnvPrime :: Word64
fnvPrime = 1099511628211

utf8EncodeChar :: Char -> [Word8]
utf8EncodeChar c
  | n < 0x80 = [fromIntegral n]
  | n < 0x800 =
      [ fromIntegral (0xC0 .|. (n `shiftR` 6))
      , fromIntegral (0x80 .|. (n .&. 0x3F))
      ]
  | n < 0x10000 =
      [ fromIntegral (0xE0 .|. (n `shiftR` 12))
      , fromIntegral (0x80 .|. ((n `shiftR` 6) .&. 0x3F))
      , fromIntegral (0x80 .|. (n .&. 0x3F))
      ]
  | otherwise =
      [ fromIntegral (0xF0 .|. (n `shiftR` 18))
      , fromIntegral (0x80 .|. ((n `shiftR` 12) .&. 0x3F))
      , fromIntegral (0x80 .|. ((n `shiftR` 6) .&. 0x3F))
      , fromIntegral (0x80 .|. (n .&. 0x3F))
      ]
  where
    n = ord c

-- | Fold one UTF-8 byte into an FNV-1a accumulator.
fnvStep :: Word64 -> Word8 -> Word64
fnvStep h b = (h `xor` fromIntegral b) * fnvPrime

hexDigit :: Word64 -> Char
hexDigit w = case w .&. 0xF of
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
  _other -> 'f'

hexOfWord64 :: Word64 -> String
hexOfWord64 w = [hexDigit (w `shiftR` s) | s <- [60, 56 .. 0]]

-- | FNV-1a over the UTF-8 bytes of a string.
--
-- See Note [B3 MSTG Eval Abi Perf]: the UTF-8 bytes fold directly
-- into the accumulator (one pass, no intermediate byte list).
fnv1a64Hex :: String -> HashHex
fnv1a64Hex s = HashHex (hexOfWord64 (go fnvOffset s))
  where
    go :: Word64 -> String -> Word64
    go acc [] = acc
    go acc (c : cs) = go (foldBytes acc (utf8EncodeChar c)) cs
    foldBytes :: Word64 -> [Word8] -> Word64
    foldBytes a [] = a
    foldBytes a (b : bs) = foldBytes (fnvStep a b) bs

-- | ABI tag bound into every @H_mstg@.
abiTag :: String
abiTag = "mstg-3.0/cas-boot207/v1"

-- ------------------------------------------------------------ lexer

-- | Lexical token with 1-based source position.
data Tok = Tok
  { tokLine :: !Int
  , tokCol :: !Int
  , tokKind :: !TokKind
  } deriving (Eq, Show)

-- | Words, single symbols, preserved literals, opaque CPP lines.
data TokKind
  = TW String
  | TS Char
  | TStr String
  | TCpp String
  deriving (Eq, Show)

-- | Total failure modes of corpus ingestion; all fail closed.
data CorpusError
  = CorruptNul FilePath Int
  | InvalidUtf8 FilePath Int
  | UnterminatedComment FilePath Int
  | UnterminatedString FilePath Int
  | MissingModuleHeader FilePath
  deriving (Eq, Show)

-- | Strict UTF-8 decode with NUL refusal and line tracking.
decodeCorpusFile :: FilePath -> BS.ByteString -> Either CorpusError String
decodeCorpusFile fp bs = go 1 (BS.unpack bs)
  where
    go :: Int -> [Word8] -> Either CorpusError String
    go _ [] = Right []
    go ln (b : rest)
      | b == 0x00 = Left (CorruptNul fp ln)
      | b == 0x0A = (chr 0x0A :) <$> go (ln + 1) rest
      | b < 0x80 = (chr (fromIntegral b) :) <$> go ln rest
      | b >= 0xC2 && b <= 0xDF =
          decodeCont ln go2 (fromIntegral b .&. 0x1F) 1 rest
      | b >= 0xE0 && b <= 0xEF =
          decodeCont ln go3 (fromIntegral b .&. 0x0F) 2 rest
      | b >= 0xF0 && b <= 0xF4 =
          decodeCont ln go4 (fromIntegral b .&. 0x07) 3 rest
      | otherwise = Left (InvalidUtf8 fp ln)
    go2 ln acc
      | acc < 0x80 = Left (InvalidUtf8 fp ln)
      | otherwise = Right (chr acc)
    go3 ln acc
      | acc < 0x800 = Left (InvalidUtf8 fp ln)
      | acc >= 0xD800 && acc <= 0xDFFF = Left (InvalidUtf8 fp ln)
      | otherwise = Right (chr acc)
    go4 ln acc
      | acc < 0x10000 = Left (InvalidUtf8 fp ln)
      | acc > 0x10FFFF = Left (InvalidUtf8 fp ln)
      | otherwise = Right (chr acc)
    decodeCont
      :: Int
      -> (Int -> Int -> Either CorpusError Char)
      -> Int
      -> Int
      -> [Word8]
      -> Either CorpusError String
    decodeCont ln_ finish acc0 need bytes_ = case collect need acc0 bytes_ of
      Nothing -> Left (InvalidUtf8 fp ln_)
      Just (acc2, rest2) -> case finish ln_ acc2 of
        Left e -> Left e
        Right ch -> (ch :) <$> go ln_ rest2
    collect :: Int -> Int -> [Word8] -> Maybe (Int, [Word8])
    collect 0 accRest bsRest = Just (accRest, bsRest)
    collect _ _ [] = Nothing
    collect n accRest (x : xs)
      | x >= 0x80 && x <= 0xBF =
          collect (n - 1) (accRest * 64 + fromIntegral (x .&. 0x3F)) xs
      | otherwise = Nothing

-- | Total comment- and string-aware lexing over decoded text.
lexChars :: FilePath -> String -> Either CorpusError [Tok]
lexChars fp = go 1 1
  where
    go :: Int -> Int -> String -> Either CorpusError [Tok]
    go _ _ [] = Right []
    go ln col (c : cs)
      | c == '\x00' = Left (CorruptNul fp ln)
      | c == '\n' = go (ln + 1) 1 cs
      | isSpace c = go ln (col + 1) cs
      | c == '#' && col == 1 =
          let (line, rest) = span (/= '\n') (c : cs)
          in (Tok ln col (TCpp (trimCR line)) :) <$> go ln (col + length line) rest
      | c == '-' = case cs of
          ('-' : _) -> go ln (col + 2) (dropLine cs)
          ('{' : rest) -> case blockComment ln (col + 2) 1 rest of
            Left e -> Left e
            Right (rest2, ln2, col2) -> go ln2 col2 rest2
          _other -> (Tok ln col (TS '-') :) <$> go ln (col + 1) cs
      | c == '{' = case cs of
          ('-' : rest) -> case blockComment ln (col + 2) 1 rest of
            Left e -> Left e
            Right (rest2, ln2, col2) -> go ln2 col2 rest2
          _other -> (Tok ln col (TS '{') :) <$> go ln (col + 1) cs
      | c == '"' || c == '\'' =
          case litLexeme c cs of
            Nothing -> Left (UnterminatedString fp ln)
            Just (lexeme, rest) ->
              let endCol = col + length lexeme
              in (Tok ln col (TStr lexeme) :) <$> go ln endCol rest
      | isWordStart c =
          let (word, rest) = span isWordChar (c : cs)
          in (Tok ln col (TW word) :) <$> go ln (col + length word) rest
      | c == '#' =
          let (digits, rest) = span isDigit cs
          in if null digits
            then (Tok ln col (TS '#') :) <$> go ln (col + 1) cs
            else
              let mark = '#' : digits
              in (Tok ln col (TW mark) :) <$> go ln (col + 1 + length digits) rest
      | otherwise = (Tok ln col (TS c) :) <$> go ln (col + 1) cs
    dropLine :: String -> String
    dropLine s = case dropWhile (/= '\n') s of
      [] -> []
      (_ : rest) -> rest
    blockComment
      :: Int -> Int -> Int -> String
      -> Either CorpusError (String, Int, Int)
    blockComment _ _ _ [] = Left (UnterminatedComment fp 0)
    blockComment lnB colB depth (d : ds)
      | d == '\n' = blockComment (lnB + 1) 1 depth ds
      | d == '\x00' = Left (CorruptNul fp lnB)
      | d == '{' = case ds of
          ('-' : rest) -> blockComment lnB (colB + 2) (depth + 1) rest
          _other -> blockComment lnB (colB + 1) depth ds
      | d == '-' = case ds of
          ('}' : rest)
            | depth <= 1 -> Right (rest, lnB, colB + 2)
            | otherwise -> blockComment lnB (colB + 2) (depth - 1) rest
          _other -> blockComment lnB (colB + 1) depth ds
      | otherwise = blockComment lnB (colB + 1) depth ds

-- | Consume a string\/character literal body; the returned lexeme
-- includes both quotes.
litLexeme :: Char -> String -> Maybe (String, String)
litLexeme q = loop [q]
  where
    loop _ [] = Nothing
    loop acc (x : xs)
      | x == '\n' = Nothing
      | x == '\x00' = Nothing
      | x == '\\' = case xs of
          [] -> Nothing
          (e : es) -> loop (e : '\\' : acc) es
      | x == q = Just (reverse (q : acc), xs)
      | otherwise = loop (x : acc) xs

trimCR :: String -> String
trimCR s = case reverse s of
  ('\r' : rest) -> reverse rest
  _other -> s

isWordStart :: Char -> Bool
isWordStart c = c == '_' || isAlpha c

isWordChar :: Char -> Bool
isWordChar c = isAlphaNum c || c == '_' || c == '\''

-- ------------------------------------------------------------ module parse

-- | One import declaration reference.
data ImportRef = ImportRef
  { impSource :: !Bool
  , impModule :: !String
  } deriving (Eq, Show)

-- | One parsed corpus module.
data CorpusModule = CorpusModule
  { cmPath :: !FilePath
  , cmModule :: !String
  , cmImports :: ![ImportRef]
  , cmToks :: ![Tok]
  } deriving (Eq, Show)

-- | Parse one decoded source file; missing headers fail closed.
parseCorpusModule :: FilePath -> String -> Either CorpusError CorpusModule
parseCorpusModule fp src = do
  toks <- lexChars fp src
  name <- case findModule toks of
    Nothing -> Left (MissingModuleHeader fp)
    Just n -> Right n
  return (CorpusModule fp name (findImports toks) toks)

findModule :: [Tok] -> Maybe String
findModule [] = Nothing
findModule (t : ts) = case tokKind t of
  TW w | w == "module" -> case ts of
    (u : _) -> case tokKind u of
      TW n -> Just n
      _other -> findModule ts
    [] -> Nothing
  _other -> findModule ts

findImports :: [Tok] -> [ImportRef]
findImports [] = []
findImports (t : ts) = case tokKind t of
  TW w | w == "import" -> case parseImport ts of
    Nothing -> findImports ts
    Just (ref, rest) -> ref : findImports rest
  _other -> findImports ts

parseImport :: [Tok] -> Maybe (ImportRef, [Tok])
parseImport toks = do
  let toks1 = skipQualified toks
  (isSrc, toks2) <- takeSource toks1
  (name, rest) <- takeDotted toks2
  return (ImportRef isSrc name, rest)

skipQualified :: [Tok] -> [Tok]
skipQualified (t : ts) = case tokKind t of
  TW w | w == "qualified" -> ts
  _other -> t : ts
skipQualified [] = []

takeSource :: [Tok] -> Maybe (Bool, [Tok])
takeSource toks = case toks of
  (a : b : c : d : e : f : g : rest)
    | tokKind a == TS '{'
    , tokKind b == TS '-'
    , tokKind c == TS '#'
    , tokKind d == TW "SOURCE"
    , tokKind e == TS '#'
    , tokKind f == TS '-'
    , tokKind g == TS '}' -> Just (True, rest)
  _other -> Just (False, toks)

takeDotted :: [Tok] -> Maybe (String, [Tok])
takeDotted (t : ts) = case tokKind t of
  TW w -> Just (finish [w] ts)
    where
      -- See Note [B3 MSTG Eval Abi Perf]: newest-first segments
      -- with one trailing reversal (was @acc ++ "." ++ w@ per
      -- segment); the joined name is byte-identical.
      finish segs (d : n : rest)
        | tokKind d == TS '.' = case tokKind n of
            TW w2 -> finish (w2 : segs) rest
            _other -> (joinSegs segs, d : n : rest)
      finish segs rest = (joinSegs segs, rest)
      joinSegs :: [String] -> String
      joinSegs segs = dotJoin (reverse segs) ""
      dotJoin :: [String] -> ShowS
      dotJoin [] = id
      dotJoin [x] = showString x
      dotJoin (x : xs) = showString x . showChar '.' . dotJoin xs
  _other -> Nothing
takeDotted [] = Nothing

-- ------------------------------------------------------------ graph

-- | Intra-slice dependency graph over file paths.
data ModuleGraph = ModuleGraph
  { mgNodes :: ![FilePath]
  , mgDepsOf :: FilePath -> [FilePath]
  , mgNameOf :: FilePath -> String
  , mgExternal :: ![(FilePath, String)]
  , mgAmbiguous :: ![(FilePath, String)]
  , mgSourceImports :: ![(FilePath, String)]
  }

-- | Build the graph; unknown names stay external, duplicated names
-- ambiguous (no edge is fabricated either way).
buildGraph :: [(FilePath, CorpusModule)] -> ModuleGraph
buildGraph pairs = ModuleGraph sorted memorize nameOf external ambiguous sources
  where
    sorted = sort (map fst pairs)
    byPath = Map.fromList pairs
    nameOf fp = case Map.lookup fp byPath of
      Just cm -> cmModule cm
      Nothing -> ""
    multi :: Map String [FilePath]
    multi = Map.fromListWith (++) [(cmModule cm, [fp]) | (fp, cm) <- pairs]
    resolve :: ImportRef -> Maybe FilePath
    resolve ref = case Map.lookup (impModule ref) multi of
      Just [q] -> Just q
      _other -> Nothing
    edgeList :: [(FilePath, FilePath)]
    edgeList =
      [ (fp, q)
      | (fp, cm) <- pairs
      , ref <- cmImports cm
      , Just q <- [resolve ref]
      ]
    depMap :: Map FilePath [FilePath]
    depMap = Map.fromListWith (++) [(a, [b]) | (a, b) <- edgeList]
    memorize fp = case Map.lookup fp depMap of
      Nothing -> []
      Just ds -> nubOrd (sort ds)
    external =
      [ (fp, impModule ref)
      | (fp, cm) <- pairs
      , ref <- cmImports cm
      , Map.notMember (impModule ref) multi
      ]
    ambiguous =
      [ (fp, impModule ref)
      | (fp, cm) <- pairs
      , ref <- cmImports cm
      , case Map.lookup (impModule ref) multi of
          Just (_ : _ : _) -> True
          _other -> False
      ]
    sources =
      [ (fp, impModule ref)
      | (fp, cm) <- pairs
      , ref <- cmImports cm
      , impSource ref
      ]

nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Deterministic SCC partition: members sorted, SCCs ordered by
-- least member.
moduleSccs :: ModuleGraph -> [[FilePath]]
moduleSccs mg = sortOn sccKey partitioned
  where
    triples = [(fp, fp, mgDepsOf mg fp) | fp <- mgNodes mg]
    partitioned =
      [ sort members
      | scc <- stronglyConnComp triples
      , let members = case scc of
              AcyclicSCC v -> [v]
              CyclicSCC vs -> vs
      ]
    sccKey [] = ""
    sccKey (x : _) = x

-- | Deterministic Kahn layering of the condensation DAG: layer @0@
-- holds SCCs with no intra-slice dependencies.
sccLayers :: ModuleGraph -> [[[FilePath]]]
sccLayers mg = kahn allIdx
  where
    sccs = moduleSccs mg
    allIdx = [0 .. length sccs - 1]
    posOf :: Map FilePath Int
    posOf = Map.fromList [(v, i) | (i, vs) <- zip [0 :: Int ..] sccs, v <- vs]
    -- See Note [B3 MSTG Eval Abi Perf]: SCCs are indexed once (was
    -- @drop i@ per lookup) and Kahn tests one shared 'Set' (was
    -- @notElem@ scans); layer order is unchanged.
    sccByIdx :: IntMap.IntMap [FilePath]
    sccByIdx = IntMap.fromList (zip [0 ..] sccs)
    atScc :: Int -> [FilePath]
    atScc i = IntMap.findWithDefault [] i sccByIdx
    depsOf :: Int -> [Int]
    depsOf i =
      nubOrd (sort (filter (/= i) (mapMaybe (`Map.lookup` posOf) depPaths)))
      where
        depPaths = concatMap (mgDepsOf mg) (atScc i)
    kahn :: [Int] -> [[[FilePath]]]
    kahn remaining = go (Set.fromList remaining)
      where
        go todo
          | Set.null todo = []
          | otherwise =
              let ready = sort [i | i <- Set.toList todo, allReadySet todo i]
              in case ready of
                [] -> []
                _other -> map atScc ready : go (foldr Set.delete todo ready)
    allReadySet :: Set.Set Int -> Int -> Bool
    allReadySet todo i = all (`Set.notMember` todo) (depsOf i)

-- | Every intra-slice edge must descend across layers (or stay inside
-- one SCC).
layersValid :: ModuleGraph -> [[[FilePath]]] -> Bool
layersValid mg layers = all okEdge allEdges && coversAll
  where
    posOf :: Map FilePath (Int, Int)
    posOf = Map.fromList
      [ (v, (li, si))
      | (li, layer) <- zip [0 :: Int ..] layers
      , (si, vs) <- zip [0 :: Int ..] layer
      , v <- vs
      ]
    allEdges = [(fp, d) | fp <- mgNodes mg, d <- mgDepsOf mg fp]
    okEdge (fp, d) = case (Map.lookup fp posOf, Map.lookup d posOf) of
      (Just (lf, sf), Just (ld, sd)) -> lf > ld || (lf == ld && sf == sd)
      _other -> False
    coversAll = sort (concatMap concat layers) == mgNodes mg

-- ------------------------------------------------------------ audit

-- | Zero-missed-@.hs-boot@ audit over one partition.
data BootAudit = BootAudit
  { baTotal :: !Int
  , baSccCount :: !Int
  , baMaxDepth :: !Int
  , baCyclic :: ![[FilePath]]
  , baSourceImports :: ![(FilePath, String)]
  , baBootFiles :: ![FilePath]
  , baExternalCount :: !Int
  , baAmbiguous :: ![(FilePath, String)]
  , baLayersValid :: !Bool
  , baAllPartitioned :: !Bool
  } deriving (Eq, Show)

-- | Audit one partition; @True@ in 'baZeroMissed' below means every
-- declaration component is captured with no legacy boot file needed.
auditBoot :: ModuleGraph -> [[FilePath]] -> [[[FilePath]]] -> [FilePath] -> BootAudit
auditBoot mg sccs layers boots = BootAudit
  { baTotal = length (mgNodes mg)
  , baSccCount = length sccs
  , baMaxDepth = length layers
  , baCyclic = [vs | vs <- sccs, isCyclic vs]
  , baSourceImports = mgSourceImports mg
  , baBootFiles = sort boots
  , baExternalCount = length (mgExternal mg)
  , baAmbiguous = mgAmbiguous mg
  , baLayersValid = layersValid mg layers
  , baAllPartitioned = sort (concat sccs) == mgNodes mg
  }
  where
    isCyclic [] = False
    isCyclic [v] = v `elem` mgDepsOf mg v
    isCyclic (_ : _ : _) = True

-- ------------------------------------------------------------ canonical forms

reservedWords :: [String]
reservedWords =
  [ "as", "case", "class", "data", "default", "deriving", "do", "else"
  , "foreign", "hiding", "if", "import", "in", "infix", "infixl", "infixr"
  , "instance", "let", "mdo", "module", "newtype", "of", "proc"
  , "qualified", "rec", "type", "where", "forall", "family", "role"
  , "pattern", "static", "stock", "anyclass", "via", "group", "by"
  , "using"
  ]

isBinderName :: String -> Bool
isBinderName w = case w of
  [] -> False
  (c : _) -> (isLower c || c == '_') && w `notElem` reservedWords

renderTok :: TokKind -> String
renderTok (TW s) = s
renderTok (TS c) = [c]
renderTok (TStr s) = s
renderTok (TCpp s) = s

-- | Space-joined words through one 'ShowS' pass.
--
-- See Note [B3 MSTG Eval Abi Perf]: right-nested composition (was
-- 'intercalate'); the joined text is byte-identical.
renderWords :: [String] -> String
renderWords words_ = spaceJoin words_ ""
  where
    spaceJoin :: [String] -> ShowS
    spaceJoin [] = id
    spaceJoin [x] = showString x
    spaceJoin (x : xs) = showString x . showChar ' ' . spaceJoin xs

-- | Comment-free, whitespace-collapsed rendering (no alpha rewrite).
canonicalRender :: [Tok] -> String
canonicalRender toks = renderWords (map (renderTok . tokKind) toks)

-- | Lexical binding-position discovery in first-occurrence order.
--
-- See Note [B3 MSTG Eval Abi Perf]: binder groups thread a
-- difference list (was @(++)@ per group); discovery order is
-- unchanged.
discoverBinders :: [Tok] -> [String]
discoverBinders toks = go toks id
  where
    go :: [Tok] -> ([String] -> [String]) -> [String]
    go [] acc = acc []
    go (t : ts) acc = case tokKind t of
      TS '\\' -> case takeLambda ts of
        (bs, rest) -> go rest (acc . (bs ++))
      TW w
        | w == "forall" -> case takeLambdaDot ts of
            (bs, rest) -> go rest (acc . (bs ++))
        | w == "let" || w == "where" -> case ts of
            (u : _) -> case tokKind u of
              TW b | isBinderName b -> go ts (acc . (b :))
              _other -> go ts acc
            [] -> acc []
        | tokCol t == 1 && isBinderName w ->
            go ts (acc . (equationBinders t ts ++))
      _other -> go ts acc

-- | Words before the matching @->@ (lambda) -- consecutive @-@\/@>@.
takeLambda :: [Tok] -> ([String], [Tok])
takeLambda = go []
  where
    go acc [] = (reverse acc, [])
    go acc (a : b : rest)
      | tokKind a == TS '-' && tokKind b == TS '>' = (reverse acc, rest)
    go acc (x : xs) = case tokKind x of
      TW w | isBinderName w -> go (w : acc) xs
      _other -> go acc xs

-- | Words before the matching @.@ (@forall@).
takeLambdaDot :: [Tok] -> ([String], [Tok])
takeLambdaDot = go []
  where
    go acc [] = (reverse acc, [])
    go acc (x : xs)
      | tokKind x == TS '.' = (reverse acc, xs)
      | otherwise = case tokKind x of
          TW w | isBinderName w -> go (w : acc) xs
          _other -> go acc xs

-- | Equation arguments on a column-0 definition line: lowercase words
-- between the head name and @=@/@|@; signatures (@::@) never bind.
equationBinders :: Tok -> [Tok] -> [String]
equationBinders t ts
  | hasSignature = []
  | otherwise = [w | TW w <- map tokKind argToks, isBinderName w]
  where
    sameLine = takeWhile (\x -> tokLine x == tokLine t) ts
    kinds = map tokKind sameLine
    hasSignature = hasDoubleColon kinds
    argToks = takeWhile (not . isArgEnd) sameLine
    isArgEnd x = tokKind x == TS '=' || tokKind x == TS '|'
    hasDoubleColon [] = False
    hasDoubleColon [_] = False
    hasDoubleColon (TS ':' : TS ':' : _) = True
    hasDoubleColon (_ : rest) = hasDoubleColon rest

-- | Alpha normal form: binder occurrences rewrite to positional @#k@.
alphaNormalForm :: [Tok] -> String
alphaNormalForm toks = renderWords (map render toks)
  where
    idxOf :: Map String Int
    idxOf = Map.fromList (zip (nubOrd (discoverBinders toks)) [0 :: Int ..])
    render t = case tokKind t of
      TW w | isBinderName w -> case Map.lookup w idxOf of
        Just k -> '#' : show k
        Nothing -> w
      other -> renderTok other

-- | @H_sem@: content hash of the alpha normal form.
hSemOf :: CorpusModule -> HashHex
hSemOf cm = fnv1a64Hex (alphaNormalForm (cmToks cm))

-- | @H_mstg@: the module hash bound to sorted direct-dependency
-- hashes and the ABI tag; computed bottom-up over layers.
--
-- See Note [B3 MSTG Eval Abi Perf]: one 'ShowS' pass (was a
-- left-associated @(++)@ chain); the hashed text is byte-identical.
hMstgOf :: [(String, HashHex)] -> HashHex -> HashHex
hMstgOf deps selfH = fnv1a64Hex (renderAll "")
  where
    sortedDeps = sortOn fst deps
    renderAll :: ShowS
    renderAll =
      showString (hashHexText selfH)
        . foldr (.) id [showString n . showChar '=' . showString (hashHexText h) | (n, h) <- sortedDeps]
        . showString abiTag

-- ------------------------------------------------------------ boot epoch

-- | Canonical boot-epoch digest: 64 lowercase hex characters
-- (a full SHA-256). See Note [CasBoot207 Epoch SHA-256].
newtype EpochHex = EpochHex String deriving (Eq, Ord, Show)

-- | Render an epoch digest to its 64-character hex text.
epochHexText :: EpochHex -> String
epochHexText (EpochHex s) = s

-- | Parse a canonical epoch digest; every malformed shape (wrong
-- length, uppercase, non-hex) fails closed to 'Nothing'. A 16-char
-- FNV 'HashHex' is never a valid epoch.
parseEpochHex :: String -> Maybe EpochHex
parseEpochHex s
  | length s == 64 && all isHexLower s = Just (EpochHex s)
  | otherwise = Nothing

-- | Re-validate an 'EpochHex' value by its canonical text: exactly
-- 64 lowercase hex characters. The 'EpochHex' constructor is
-- exported, so a hand-built value can carry any string; epoch
-- verification must re-check instead of trusting the wrapper
-- (INV-COMP-008).
validEpochHex :: EpochHex -> Bool
validEpochHex e = parseEpochHex (epochHexText e) == Just e

-- ------------------------------------------------------------ SHA-256 (OS crypto)

#ifdef darwin_HOST_OS
foreign import ccall unsafe "CC_SHA256"
  c_epochSha256 :: Ptr Word8 -> CUInt -> Ptr Word8 -> IO (Ptr Word8)
#else
foreign import ccall unsafe "SHA256"
  c_epochSha256 :: Ptr Word8 -> CSize -> Ptr Word8 -> IO (Ptr Word8)
#endif

-- | Plain SHA-256 of a byte string via the OS library (32-byte
-- digest). See Note [CasBoot207 Epoch SHA-256].
sha256Bytes :: BS.ByteString -> BS.ByteString
sha256Bytes bs = unsafePerformIO $
  BSU.unsafeUseAsCStringLen bs $ \(ptr, _len) ->
    allocaBytes 32 $ \out -> do
      _ <- c_epochSha256 (castPtr ptr) (fromIntegral len64) (castPtr out)
      BS.packCStringLen (castPtr out, 32)
  where
    len64 = fromIntegral (BS.length bs) :: Word64
{-# NOINLINE sha256Bytes #-}

-- | Lowercase hex rendering, strict single pass over byte indices.
hexLowerOf :: BS.ByteString -> String
hexLowerOf bs = go id 0
  where
    len = BS.length bs
    go acc i
      | i >= len = acc ""
      | otherwise =
          let acc' = acc . hexByte (BS.index bs i)
           in acc' `seq` go acc' (i + 1)
    hexByte w =
      let hi = fromIntegral (w `shiftR` 4) :: Int
          lo = fromIntegral (w .&. 0xF) :: Int
       in (hexDigitW hi :) . (hexDigitW lo :)
    hexDigitW d = case d of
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

-- | Number of bytes in the strict UTF-8 encoding of a string
-- (the same encoding 'bootEpochDigest' hashes). Strict tail
-- recursion; every 'Char' contributes its encoded length.
utf8ByteLen :: String -> Int
utf8ByteLen = go 0
  where
    go acc [] = acc
    go acc (c : cs) =
      let acc' = acc + length (utf8EncodeChar c)
      in acc' `seq` go acc' cs

-- | Length-prefixed field: distinct field lists can never collide
-- by concatenation ambiguity, even when a field contains ':'.
-- The prefix counts UTF-8 /bytes/ (W295g01), not 'Char's: the
-- hashed material is the UTF-8 byte stream, so an external
-- verifier splitting that stream by the printed prefix must land
-- exactly on field boundaries. The old character-count prefix
-- understated every field containing a multi-byte character, so
-- a byte-level verifier split mid-field and recomputed a
-- different epoch than the Haskell one. ASCII fields are
-- unchanged (byte length = character length), so ASCII-corpus
-- epochs keep their previous values.
epochField :: String -> String
epochField s = show (utf8ByteLen s) ++ ":" ++ s

-- | Corpus entries are epoch-worthy only when every path is
-- non-empty, every path occurs exactly once, and both hashes are
-- canonical 16-character lowercase hex ('validHashHex'). An empty
-- path, a duplicated path (one module silently counted twice), or a
-- malformed hash makes the slice ambiguous, so no epoch may be
-- minted from it (INV-COMP-008 fail-closed).
bootEpochEntriesWellFormed :: [(FilePath, HashHex, HashHex)] -> Bool
bootEpochEntriesWellFormed [] = False
bootEpochEntriesWellFormed entries =
  all entryOk entries && pathsUnique (sortOn (\(p, _, _) -> p) entries)
  where
    entryOk (path, hSem, hMstg) =
      not (null path) && validHashHex hSem && validHashHex hMstg
    pathsUnique sortedEntries = go (map (\(p, _, _) -> p) sortedEntries)
    -- Adjacent comparison over the sorted paths: a duplicated path
    -- sorts next to itself, so one equal adjacent pair exists
    -- exactly when some path occurs twice.
    go [] = True
    go [_] = True
    go (a : b : rest) = a /= b && go (b : rest)

-- | Domain-separated epoch digest over @(path, H_sem, H_mstg)@
-- triples sorted by path, or 'Nothing' for an empty or malformed
-- corpus (fail closed: an empty slice, an empty or duplicated path,
-- or a non-canonical hash must never mint a usable epoch).
-- See Note [CasBoot207 Epoch SHA-256].
bootEpochDigest :: [(FilePath, HashHex, HashHex)] -> Maybe EpochHex
bootEpochDigest entries
  | not (bootEpochEntriesWellFormed entries) = Nothing
  | otherwise = Just (EpochHex (hexLowerOf (sha256Bytes material)))
  where
    -- Total canonical order (W295g01): path first, then both
    -- hashes, so the ordering key is unique even before the
    -- well-formedness re-check above has its say -- the digest
    -- never depends on input permutation or sort stability.
    sorted = sortOn (\(p, hs, hm) -> (p, hashHexText hs, hashHexText hm)) entries
    text = "cas-boot207-epoch/1"
      ++ concat [epochField p ++ epochField (hashHexText hs) ++ epochField (hashHexText hm)
                | (p, hs, hm) <- sorted]
    material = BS.pack (concatMap utf8EncodeChar text)

-- | Verify a corpus against an expected epoch: the recomputed
-- digest must be well-formed and byte-identical, else a refusal
-- naming both digests (no epoch escapes on mismatch).
-- See Note [CasBoot207 Epoch SHA-256].
verifyBootEpoch :: EpochHex -> [(FilePath, HashHex, HashHex)] -> Either String EpochHex
verifyBootEpoch expected entries
  | not (validEpochHex expected) =
      Left "boot-epoch: malformed expected epoch digest (expected exactly 64 lowercase hex characters)"
  | otherwise = case bootEpochDigest entries of
  Nothing
    | null entries -> Left "boot-epoch: empty corpus carries no epoch"
    | otherwise ->
        Left "boot-epoch: malformed corpus entries (empty path, malformed H_sem/H_mstg, or duplicate path)"
  Just actual
    | actual == expected -> Right actual
    | otherwise -> Left ("boot-epoch: epoch mismatch (expected "
        ++ epochHexText expected ++ ", computed " ++ epochHexText actual ++ ")")

{-
Note [CasBoot207 Epoch SHA-256]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'bootEpochDigest' binds the whole qualified slice @(path, H_sem,
H_mstg)@ into one domain-separated SHA-256 ('cas-boot207-epoch/1',
length-prefixed fields, entries sorted by path), so the epoch is
invariant under input permutation and changes under any content,
dependency, or selection drift. The FNV-1a 'HashHex' layer is
unchanged: FNV is an accelerator-grade content hash, while the
epoch is the value a boot-archive link is verified against
(INV-COMP-008), so it must be collision-resistant. W295g01: the
length prefixes count UTF-8 bytes ('epochField' via
'utf8ByteLen'), matching the hashed byte stream an external
verifier parses; ASCII-corpus epochs are unchanged. Strictness is
fail-closed at every boundary: 'parseEpochHex' accepts exactly 64
lowercase hex characters, the empty corpus has no epoch
('Nothing', never a hash of nothing), and 'verifyBootEpoch'
returns 'Left' naming expected and computed digests on mismatch.
Corpus well-formedness is re-checked at derivation:
'bootEpochEntriesWellFormed' refuses empty or duplicated paths and
non-canonical hashes, and 'verifyBootEpoch' re-validates the
expected digest with 'validEpochHex' (its constructor is exported,
so the wrapper alone is not evidence of a well-formed digest).
The digest itself comes from the OS crypto library through FFI
(CommonCrypto on Darwin, OpenSSL elsewhere), never hand-written.
-}
