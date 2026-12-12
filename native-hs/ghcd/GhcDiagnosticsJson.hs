-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Batch @ghc --diagnostics=json@ JSONL emitter (PRD §5.6).
--
-- Deterministic schema: one object per line, keys in fixed order, no
-- timestamps. Machine codes @GHC-xxxxx@ come from a versioned registry;
-- unknown codes are a schema error, never silently renumbered. Each
-- diagnostic carries canonical expected/actual renders, rigid-skolem
-- origin spans, and ranked machine-applicable quick fixes.
module GhcDiagnosticsJson
  ( DiagCode (..)
  , diagCodeText
  , parseDiagCode
  , registryTitle
  , registrySeverity
  , Diagnostic (..)
  , QuickFix (..)
  , severityText
  , parseSeverity
  , renderJsonl
  , renderJsonlChecked
  , parseJsonl
  , parseJsonlDiagnostics
  , diagnosticFromJson
  , validateDiagnostic
  , diagnosticToJson
  ) where

import Data.Char (isSpace)
import Data.List (sort, sortBy, tails)
import Data.Word (Word32, Word64)
import GhcdMcpJson
import GhcdMcpTypes

-- Note [B3 GHCD LSP MCP Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'renderJsonl' threads a 'ShowS' difference list instead of
-- @concatMap (... ++ "\n")@, which copied the whole prefix per
-- record (@O(n^2)@ on large diagnostic streams). Rank validation uses
-- 'Data.List.sort' (@O(n log n)@) instead of the old quadratic
-- insertion sort. Outputs are byte-identical. See Note [B3 GHCD LSP
-- MCP Perf] in 'GhcdDapEngine'.

-- | Versioned machine-code registry (v1). Unknown codes are rejected by
-- 'parseDiagCode' / 'validateDiagnostic' — never renumbered.
--
-- Note [Diagnostic code GHC-00013]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @GHC-00013@ ('GhcParseError') carries failures of the real GHC 9.14
-- parser on @.hs@ workspace files (See Note [Real-Haskell workspace
-- loading]): the message is GHC's own diagnostic text rendered from
-- @GHC.Types.Error@ envelopes, never a synthesized string.
data DiagCode
  = GhcTypeMismatch
  | GhcSkolemEscape
  | GhcHoleFound
  | GhcMissingSig
  | GhcArityMismatch
  | GhcUnboundVar
  | GhcImpurityBlocked
  | GhcOrphanInstance
  | GhcCoherenceBreak
  | GhcSpaceLeak
  | GhcPartialSig
  | GhcFixityClash
  | GhcParseError
  deriving (Eq, Ord, Show, Enum, Bounded)

diagCodeText :: DiagCode -> String
diagCodeText c = case c of
  GhcTypeMismatch -> "GHC-00001"
  GhcSkolemEscape -> "GHC-00002"
  GhcHoleFound -> "GHC-00003"
  GhcMissingSig -> "GHC-00004"
  GhcArityMismatch -> "GHC-00005"
  GhcUnboundVar -> "GHC-00006"
  GhcImpurityBlocked -> "GHC-00007"
  GhcOrphanInstance -> "GHC-00008"
  GhcCoherenceBreak -> "GHC-00009"
  GhcSpaceLeak -> "GHC-00010"
  GhcPartialSig -> "GHC-00011"
  GhcFixityClash -> "GHC-00012"
  GhcParseError -> "GHC-00013"

parseDiagCode :: String -> Maybe DiagCode
parseDiagCode s = case s of
  "GHC-00001" -> Just GhcTypeMismatch
  "GHC-00002" -> Just GhcSkolemEscape
  "GHC-00003" -> Just GhcHoleFound
  "GHC-00004" -> Just GhcMissingSig
  "GHC-00005" -> Just GhcArityMismatch
  "GHC-00006" -> Just GhcUnboundVar
  "GHC-00007" -> Just GhcImpurityBlocked
  "GHC-00008" -> Just GhcOrphanInstance
  "GHC-00009" -> Just GhcCoherenceBreak
  "GHC-00010" -> Just GhcSpaceLeak
  "GHC-00011" -> Just GhcPartialSig
  "GHC-00012" -> Just GhcFixityClash
  "GHC-00013" -> Just GhcParseError
  _code -> Nothing

registryTitle :: DiagCode -> String
registryTitle c = case c of
  GhcTypeMismatch -> "type mismatch"
  GhcSkolemEscape -> "rigid skolem escape"
  GhcHoleFound -> "typed hole"
  GhcMissingSig -> "missing top-level signature"
  GhcArityMismatch -> "arity mismatch"
  GhcUnboundVar -> "unbound variable"
  GhcImpurityBlocked -> "impurity gate refusal"
  GhcOrphanInstance -> "orphan instance"
  GhcCoherenceBreak -> "coherence footprint break"
  GhcSpaceLeak -> "space leak detected"
  GhcPartialSig -> "partial type signature"
  GhcFixityClash -> "fixity re-association required"
  GhcParseError -> "parse error"

registrySeverity :: DiagCode -> Severity
registrySeverity c = case c of
  GhcHoleFound -> SevWarning
  GhcMissingSig -> SevWarning
  GhcSpaceLeak -> SevWarning
  GhcTypeMismatch -> SevError
  GhcSkolemEscape -> SevError
  GhcArityMismatch -> SevError
  GhcUnboundVar -> SevError
  GhcImpurityBlocked -> SevError
  GhcOrphanInstance -> SevError
  GhcCoherenceBreak -> SevError
  GhcPartialSig -> SevError
  GhcFixityClash -> SevError
  GhcParseError -> SevError

-- | A machine-applicable quick fix: text edit or AST patch, independently
-- applicable and ranked (lower rank = apply first).
data QuickFix
  = FixEdit { fixFile :: !String, fixSpan :: !Span, fixReplacement :: !String, fixRank :: !Int }
  | FixAstPatch { fixDecl :: !String, fixSym :: !SymId, fixCore :: !String, fixRank :: !Int }
  deriving (Eq, Show)

-- | One JSONL diagnostic record.
data Diagnostic = Diagnostic
  { diagCode :: !DiagCode
  , diagSeverity :: !Severity
  , diagFile :: !String
  , diagSpan :: !Span
  , diagMessage :: !String
  , diagExpected :: !(Maybe String)
  , diagActual :: !(Maybe String)
  , diagSkolems :: ![(String, Span)]
  , diagFixes :: ![QuickFix]
  } deriving (Eq, Show)

severityText :: Severity -> String
severityText SevError = "error"
severityText SevWarning = "warning"
severityText SevInfo = "info"
severityText SevHint = "hint"

-- | Parse a rendered severity; unknown spellings are 'Nothing'
-- (fail-closed), never a defaulted severity. See Note [Fail-closed
-- diagnostic spans].
parseSeverity :: String -> Maybe Severity
parseSeverity s = case s of
  "error" -> Just SevError
  "warning" -> Just SevWarning
  "info" -> Just SevInfo
  "hint" -> Just SevHint
  _other -> Nothing

spanToJson :: Span -> JVal
spanToJson s = jObj
  [ ("file", jStr (spanFile s))
  , ("start_line", jNum (toInteger (spanStartLine s)))
  , ("start_col", jNum (toInteger (spanStartCol s)))
  , ("end_line", jNum (toInteger (spanEndLine s)))
  , ("end_col", jNum (toInteger (spanEndCol s)))
  ]

fixToJson :: QuickFix -> JVal
fixToJson f = case f of
  FixEdit fp sp rep rank -> jObj
    [ ("kind", jStr "text_edit")
    , ("file", jStr fp)
    , ("span", spanToJson sp)
    , ("replacement", jStr rep)
    , ("rank", jNum (toInteger rank))
    ]
  FixAstPatch decl sym core rank -> jObj
    [ ("kind", jStr "ast_patch")
    , ("decl", jStr decl)
    , ("symbol", jStr (symIdToString sym))
    , ("core", jStr core)
    , ("rank", jNum (toInteger rank))
    ]

-- | Canonical JSON object: keys in fixed schema order.
diagnosticToJson :: Diagnostic -> JVal
diagnosticToJson d = jObj
  [ ("code", jStr (diagCodeText (diagCode d)))
  , ("title", jStr (registryTitle (diagCode d)))
  , ("severity", jStr (severityText (diagSeverity d)))
  , ("file", jStr (diagFile d))
  , ("span", spanToJson (diagSpan d))
  , ("message", jStr (diagMessage d))
  , ("expected", maybe jNull jStr (diagExpected d))
  , ("actual", maybe jNull jStr (diagActual d))
  , ("skolems", jArr [jObj [("name", jStr n), ("origin", spanToJson s)] | (n, s) <- diagSkolems d])
  , ("fixes", jArr (map fixToJson (sortBy rankOrd (diagFixes d))))
  ]
  where
    rankOrd a b = compare (fixRank a) (fixRank b)

-- | One object per line; trailing newline after every record.
-- See Note [B3 GHCD LSP MCP Perf]: linear difference-list build.
renderJsonl :: [Diagnostic] -> String
renderJsonl ds = go ds ""
  where
    go [] = id
    go (d : rest) = (renderJson (diagnosticToJson d) ++) . ('\n' :) . go rest

-- Note [Blank JSONL separator lines]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'parseJsonlDiagnostics' (and 'parseJsonl') skip blank separator
-- lines: empty or whitespace-only lines are log-pipeline padding,
-- never records, so a stream framed by blank lines decodes exactly
-- like its unframed core. Line numbers in refusal messages stay
-- physical (blank lines count), and any other malformed line still
-- refuses the whole stream at its line -- blank-line tolerance
-- never admits garbage.
--
-- See Note [Blank JSONL separator lines] at 'parseJsonl' and
-- 'parseJsonlDiagnostics'.

-- | A line carrying no record: empty or whitespace-only.
-- See Note [Blank JSONL separator lines].
isBlankLine :: String -> Bool
isBlankLine = all isSpace

-- | Parse JSONL back (one object per non-blank line).
-- See Note [Blank JSONL separator lines].
parseJsonl :: String -> Either String [JVal]
parseJsonl = mapM parseJson . filter (not . isBlankLine) . lines

-- Note [Fail-closed diagnostic spans]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'validateDiagnostic' refuses ill-formed spans and overlapping text
-- edits in addition to the schema checks: a span with a non-positive
-- line, a negative column, or a start position past its end is a corrupt
-- producer, and two same-file 'FixEdit's whose half-open spans overlap
-- without being equal admit no deterministic application order, so both
-- fail closed ('Left') instead of rendering. Identical spans are ranked
-- alternatives for one site (the hole-fix pattern) and stay valid;
-- 'FixAstPatch' carries no span and never overlaps. The registry
-- severity for the code is likewise load-bearing: a record whose
-- 'diagSeverity' disagrees with 'registrySeverity', whose span file
-- disagrees with 'diagFile', or whose 'FixEdit' file disagrees with
-- its span file fails closed, as does 'renderJsonlChecked' on any
-- invalid record (no partial stream).

-- | A span is well-formed when it names a file, its lines are
-- 1-based, its columns are non-negative (columns may be 0-based LSP
-- columns), and its start precedes or equals its end. The non-empty
-- file condition closes the skolem-origin hole: the main span's file
-- already agrees with the non-empty 'diagFile', but a skolem origin
-- span (and any fix span not cross-checked against 'diagFile') could
-- otherwise carry an empty file name past validation and render a
-- JSONL record no consumer can route. See Note [Fail-closed
-- diagnostic spans].
spanWellFormed :: Span -> Bool
spanWellFormed s =
  not (null (spanFile s))
  && spanStartLine s >= 1 && spanEndLine s >= 1
  && spanStartCol s >= 0 && spanEndCol s >= 0
  && (spanStartLine s, spanStartCol s) <= (spanEndLine s, spanEndCol s)

-- | Half-open span overlap on (@line, @col@) positions.
spansOverlap :: Span -> Span -> Bool
spansOverlap a b =
  (spanStartLine a, spanStartCol a) < (spanEndLine b, spanEndCol b)
  && (spanStartLine b, spanStartCol b) < (spanEndLine a, spanEndCol a)

-- | Same-file text edits with distinct spans must be pairwise disjoint:
-- equal spans are ranked alternatives for one site.
-- See Note [Fail-closed diagnostic spans].
editsDisjoint :: [QuickFix] -> Bool
editsDisjoint fixes = all ok pairs
  where
    edits = [(fp, sp) | FixEdit fp sp _ _ <- fixes]
    pairs = [(x, y) | (x : ys) <- tails edits, y <- ys]
    ok ((f1, s1), (f2, s2)) = f1 /= f2 || s1 == s2 || not (spansOverlap s1 s2)

-- | Fail-closed JSONL render: every record is validated before any
-- line is emitted, so an invalid diagnostic can never appear as a
-- partial stream. Valid input renders byte-identically to
-- 'renderJsonl'. See Note [Fail-closed diagnostic spans].
renderJsonlChecked :: [Diagnostic] -> Either String String
renderJsonlChecked ds = case firstInvalid ds of
  Left err -> Left err
  Right () -> Right (renderJsonl ds)
  where
    firstInvalid [] = Right ()
    firstInvalid (d : rest) = case validateDiagnostic d of
      Left err -> Left err
      Right () -> firstInvalid rest

-- | Schema validation: known code, severity equal to the registry
-- severity for the code, non-empty file/message, span file agreeing
-- with 'diagFile', fixes sorted by non-negative rank with each
-- 'FixEdit' file agreeing with its span file, non-empty skolem names,
-- well-formed spans and disjoint same-file text edits (See Note
-- [Fail-closed diagnostic spans]), no timestamps. Unknown codes,
-- severity/file disagreements, ill-formed spans and overlapping
-- edits are 'Left' (schema error).
validateDiagnostic :: Diagnostic -> Either String ()
validateDiagnostic d = do
  case parseDiagCode (diagCodeText (diagCode d)) of
    Nothing -> Left "unknown diagnostic code"
    Just c | c /= diagCode d -> Left "code round-trip mismatch"
    Just _code -> Right ()
  if diagSeverity d == registrySeverity (diagCode d)
    then Right ()
    else Left ("severity mismatch for " ++ diagCodeText (diagCode d))
  if null (diagFile d) then Left "empty diagnostic file" else Right ()
  if spanFile (diagSpan d) == diagFile d
    then Right () else Left "span file mismatch"
  if null (diagMessage d) then Left "empty diagnostic message" else Right ()
  let ranks = map fixRank (diagFixes d)
  if any (< 0) ranks then Left "negative fix rank" else Right ()
  if ranks == sort ranks then Right () else Left "fixes not rank-sorted"
  case [() | FixEdit fp sp _ _ <- diagFixes d, null fp || fp /= spanFile sp] of
    [] -> Right ()
    _bad -> Left "fix file mismatch"
  -- An AST patch naming no declaration, or carrying no replacement
  -- core text, is a no-op quick fix: ranked application would either
  -- patch nothing silently or patch an unnamed declaration. Both
  -- refuse here, on the encode side and (via 'validateDiagnostic')
  -- on the strict decode side alike. Text edits keep the empty
  -- replacement spelling: deleting spanned text is a real edit.
  case [() | FixAstPatch decl _sym core _ <- diagFixes d, null decl || null core] of
    [] -> Right ()
    _bad -> Left "empty ast patch decl/core"
  case [() | (name, _sp) <- diagSkolems d, null name] of
    [] -> Right ()
    _bad -> Left "empty skolem name"
  let spans = diagSpan d
            : [sp | FixEdit _ sp _ _ <- diagFixes d]
            ++ [sp | (_, sp) <- diagSkolems d]
  if all spanWellFormed spans then Right () else Left "ill-formed span"
  if editsDisjoint (diagFixes d) then Right () else Left "overlapping text edits"

-- Note [Unified strict JSON wire schema]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Diagnostics decode is the strict-schema mirror of
-- 'diagnosticToJson' (Goal 0037 w288): a wire object must carry
-- exactly the encoded schema fields -- no missing, no extra, no
-- duplicates -- with the registered title for its code, a known code
-- and severity, 'Int'-ranged span/rank numbers, and a well-formed
-- 'SymId' on @ast_patch@ fixes; the assembled record must then pass
-- 'validateDiagnostic' unchanged. Anything else is a malformed
-- payload and refuses @Left@ before any record surfaces, and
-- 'parseJsonlDiagnostics' refuses a whole stream on its first bad
-- line (no partial prefix), mirroring 'renderJsonlChecked' on the
-- encode side. Field order on the wire is not load-bearing for
-- decode (JSON objects are unordered); the encoder's fixed order is
-- a rendering property, not an acceptance requirement. See Note
-- [Unified strict JSON wire schema] in 'GhcdMcpJson' and
-- 'GhcdDapJson'.

-- | Exact field-set gate: keys must be precisely the expected set,
-- each at most once. See Note [Unified strict JSON wire schema].
exactFields :: String -> [String] -> [(String, JVal)] -> Either String ()
exactFields ctx expected kvs
  | sort (map fst kvs) == sort expected && unique (map fst kvs) = Right ()
  | otherwise = Left (ctx ++ ": field set mismatch")
  where
    unique [] = True
    unique (k : ks) = k `notElem` ks && unique ks

-- | Fetch a required field already gated by 'exactFields'.
fieldOf :: String -> [(String, JVal)] -> JVal
fieldOf ctx kvs = case lookupField ctx (JObject kvs) of
  Just v -> v
  Nothing -> JNull

-- | Integer field narrowed to 'Int' range; out-of-range refuses
-- instead of wrapping. See Note [Unified strict JSON wire schema].
intField :: String -> [(String, JVal)] -> Either String Int
intField ctx kvs = case requireInt ctx (fieldOf ctx kvs) of
  Left err -> Left err
  Right n
    | n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int) ->
        Right (fromInteger n)
    | otherwise -> Left (ctx ++ ": integer out of range")

stringField :: String -> [(String, JVal)] -> Either String String
stringField ctx kvs = requireString ctx (fieldOf ctx kvs)

-- | Strict span decode: exactly the five encoded fields.
-- See Note [Unified strict JSON wire schema].
spanFromJson :: JVal -> Either String Span
spanFromJson v = do
  kvs <- requireObject "span" v
  exactFields "span" ["file", "start_line", "start_col", "end_line", "end_col"] kvs
  file <- stringField "file" kvs
  sl <- intField "start_line" kvs
  sc <- intField "start_col" kvs
  el <- intField "end_line" kvs
  ec <- intField "end_col" kvs
  Right (Span file sl sc el ec)

-- | Strict unsigned decimal for one 'SymId' component: non-empty,
-- digits only, canonical (no leading zero unless the component is
-- exactly @0@, so two wire spellings never alias one symbol), and
-- within the target word range.
wordField :: Integer -> String -> Maybe Integer
wordField maxV s
  | null s || any (\c -> c < '0' || c > '9') s = Nothing
  | ('0' : _more) <- s, length s > 1 = Nothing
  | otherwise =
      let n = goDigits 0 s
          goDigits acc [] = acc
          goDigits acc (c : cs) =
            let acc' = acc * 10 + toInteger (fromEnum c - fromEnum '0')
            in acc' `seq` goDigits acc' cs
      in if n <= maxV then Just n else Nothing

-- | Parse the canonical @unit.mod.ns.occ@ 'SymId' rendering; any
-- other shape (signs, truncation, namespace outside @0..2@) refuses.
-- See Note [Unified strict JSON wire schema].
symIdFromString :: String -> Either String SymId
symIdFromString s = case splitDots s of
  [a, b, c, d] -> case (wordField (toInteger (maxBound :: Word64)) a
                   , wordField (toInteger (maxBound :: Word32)) b
                   , wordField 2 c
                   , wordField (toInteger (maxBound :: Word32)) d) of
    (Just u, Just m, Just ns, Just occ) -> Right (SymId
      { symUnit = fromInteger u
      , symModIdx = fromInteger m
      , symNs = case ns of
          0 -> NsValue
          1 -> NsType
          _other -> NsDataCon
      , symOccIdx = fromInteger occ
      })
    _bad -> Left "symbol: malformed SymId"
  _parts -> Left "symbol: malformed SymId"
  where
    splitDots str = case break (== '.') str of
      (chunk, []) -> [chunk]
      (chunk, _dot : rest) -> chunk : splitDots rest

-- | Strict quick-fix decode, discriminated by the @kind@ field with
-- the exact field set for that kind. See Note [Unified strict JSON
-- wire schema].
quickFixFromJson :: JVal -> Either String QuickFix
quickFixFromJson v = do
  kvs <- requireObject "fix" v
  kind <- stringField "kind" kvs
  case kind of
    "text_edit" -> do
      exactFields "fix" ["kind", "file", "span", "replacement", "rank"] kvs
      file <- stringField "file" kvs
      sp <- spanFromJson (fieldOf "span" kvs)
      rep <- stringField "replacement" kvs
      rank <- intField "rank" kvs
      Right (FixEdit file sp rep rank)
    "ast_patch" -> do
      exactFields "fix" ["kind", "decl", "symbol", "core", "rank"] kvs
      decl <- stringField "decl" kvs
      symStr <- stringField "symbol" kvs
      sym <- symIdFromString symStr
      core <- stringField "core" kvs
      rank <- intField "rank" kvs
      Right (FixAstPatch decl sym core rank)
    _other -> Left ("fix: unknown kind " ++ show kind)

-- | Strict skolem-list decode: @[{name, origin}]@ with exact fields.
-- See Note [Unified strict JSON wire schema].
skolemsFromJson :: JVal -> Either String [(String, Span)]
skolemsFromJson v = do
  xs <- requireArray "skolems" v
  mapM skolem xs
  where
    skolem item = do
      kvs <- requireObject "skolem" item
      exactFields "skolem" ["name", "origin"] kvs
      name <- stringField "name" kvs
      origin <- spanFromJson (fieldOf "origin" kvs)
      Right (name, origin)

nullOrString :: String -> JVal -> Either String (Maybe String)
nullOrString _ctx JNull = Right Nothing
nullOrString _ctx (JString s) = Right (Just s)
nullOrString ctx _other = Left ("expected string or null: " ++ ctx)

-- | Strict diagnostic decode: exact top-level field set, registered
-- title for the code, known code/severity, then the full
-- 'validateDiagnostic' gate. See Note [Unified strict JSON wire schema].
diagnosticFromJson :: JVal -> Either String Diagnostic
diagnosticFromJson v = do
  kvs <- requireObject "diagnostic" v
  exactFields "diagnostic"
    [ "code", "title", "severity", "file", "span"
    , "message", "expected", "actual", "skolems", "fixes" ] kvs
  codeStr <- stringField "code" kvs
  code <- case parseDiagCode codeStr of
    Just c -> Right c
    Nothing -> Left ("unknown diagnostic code " ++ show codeStr)
  title <- stringField "title" kvs
  if title == registryTitle code
    then Right ()
    else Left ("title mismatch for " ++ diagCodeText code)
  sevStr <- stringField "severity" kvs
  sev <- case parseSeverity sevStr of
    Just s -> Right s
    Nothing -> Left ("unknown severity " ++ show sevStr)
  file <- stringField "file" kvs
  sp <- spanFromJson (fieldOf "span" kvs)
  msg <- stringField "message" kvs
  expected <- nullOrString "expected" (fieldOf "expected" kvs)
  actual <- nullOrString "actual" (fieldOf "actual" kvs)
  skolems <- skolemsFromJson (fieldOf "skolems" kvs)
  fixesRaw <- requireArray "fixes" (fieldOf "fixes" kvs)
  fixes <- mapM quickFixFromJson fixesRaw
  let diag = Diagnostic
        { diagCode = code
        , diagSeverity = sev
        , diagFile = file
        , diagSpan = sp
        , diagMessage = msg
        , diagExpected = expected
        , diagActual = actual
        , diagSkolems = skolems
        , diagFixes = fixes
        }
  validateDiagnostic diag
  Right diag

-- | Strict JSONL decode: every non-blank line must parse and decode
-- to a validated 'Diagnostic'; the first bad line refuses the whole
-- stream with its 1-based line number (no partial prefix).
-- See Note [Blank JSONL separator lines] for blank separators.
-- See Note [Unified strict JSON wire schema].
parseJsonlDiagnostics :: String -> Either String [Diagnostic]
parseJsonlDiagnostics input = go 1 (lines input)
  where
    go :: Int -> [String] -> Either String [Diagnostic]
    go _ln [] = Right []
    go ln (line : rest)
      | isBlankLine line = go (ln + 1) rest
      | otherwise = case parseJson line of
          Left err -> Left ("line " ++ show ln ++ ": " ++ err)
          Right v -> case diagnosticFromJson v of
            Left err -> Left ("line " ++ show ln ++ ": " ++ err)
            Right d -> (d :) <$> go (ln + 1) rest
