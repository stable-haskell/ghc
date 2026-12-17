{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Text-based compact canonical-JSON core for the metadata prune transport.
--
-- Same accepted language, refusal diagnostics, key order, escapes, numbers
-- and byte-exact canonical bytes as 'LinkMetadata' 'parseCanonical' and
-- 'renderCanonical', and same reachability and filtering decisions,
-- diagnostics and counts as 'MetadataReachability' and 'MetadataPrunePlan'.
-- The hot path never materializes a 'String' from document text: parsing
-- consumes 'Text' with slice-sharing leaves and rendering encodes straight
-- to 'ByteString'. Diagnostic text and the small resolved key set stay
-- 'String', matching the legacy API surface. Only @base@, @bytestring@,
-- @text@ and @containers@ imports.
module MetadataPruneCompact
  ( CompactValue (..)
  , CompactReach (..)
  , ProjectedLink (..)
  , ProjUnit (..)
  , ProjBinding (..)
  , ProjRef (..)
  , ProjKind (..)
  , ProjStaticArg (..)
  , parseCompactDocument
  , compactCanonicalSize
  , renderCompactCanonical
  , renderCompactLazy
  , analyzeCompactLinks
  , compactReachableKeys
  , filterCompactLinks
  , renderCompactLink
  , validateCDocument
  , projectCompactDocument
  , extractProjectedLink
  , analyzeProjectedLinks
  , analyzeProjectedDeferred
  , forceProjectedLink
  , projectedLinkBytes
  , renderSplicedLink
  ) where

import Control.Monad (foldM, unless)
import Data.Char (chr, intToDigit, isDigit, ord)
import Data.List (intersperse, sortBy)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder
import LinkMetadata (linkFormat, linkVersion)
import MetadataPrunePlan (PruneCounts (..), addCounts)

-- ------------------------------------------------------------ JSON values

-- | Canonical JSON values with 'Text' leaves. 'CNum' keeps the accepted
-- digit lexeme verbatim so rendering stays byte-exact. 'CNull' never
-- arises from 'parseCompactDocument' ('null' is refused exactly as the
-- legacy parser refuses it) and exists only so the type is closed.
data CompactValue
  = CNull
  | CBool Bool
  | CNum Text.Text
  | CStr Text.Text
  | CArr [CompactValue]
  | CObj [(Text.Text, CompactValue)]
  deriving (Eq, Show)

-- | Deepest nesting admitted, mirroring @Json.Parser.enter@ (depths 1..128).
compactMaxDepth :: Int
compactMaxDepth = 128

-- | Parse one canonical document. Error text is the legacy @V1.1@
-- diagnostic prefixed with @what ++ ": "@, exactly as the transport
-- document stage prefixes 'LinkMetadata' errors.
parseCompactDocument :: String -> Text.Text -> Either String CompactValue
parseCompactDocument what input =
  either (Left . ((what ++ ": ") ++)) Right (parseTop input)

parseTop :: Text.Text -> Either String CompactValue
parseTop input = case Text.uncons input of
  Just ('\xFEFF', _) -> Left "V1.1: byte-order mark"
  _ -> do
    (value, rest, offset) <- parseCValue input 0 0
    if Text.null rest
      then Right value
      else Left ("V1.1: trailing input at offset " ++ show offset)

-- | Current nesting depth: composites increment before checking the bound,
-- mirroring @Json.Parser.enter@ (depths @1..128@ admitted).
parseCValue :: Text.Text -> Int -> Int -> Either String (CompactValue, Text.Text, Int)
parseCValue input depth offset = case Text.uncons input of
  Nothing -> Left "V1.1: unexpected end of input"
  Just (c, _) -> case c of
    '{' -> parseCObject (Text.drop 1 input) depth (offset + 1)
    '[' -> parseCArray (Text.drop 1 input) depth (offset + 1)
    '"' -> do
      (text, rest, off) <- parseCText (Text.drop 1 input) (offset + 1)
      pure (CStr text, rest, off)
    't' | "true" `Text.isPrefixOf` input ->
      pure (CBool True, Text.drop 4 input, offset + 4)
    'f' | "false" `Text.isPrefixOf` input ->
      pure (CBool False, Text.drop 5 input, offset + 5)
    _ | isDigit c -> parseCNumber input offset
      | otherwise -> Left ("V1.1: unexpected character '" ++ [c] ++ "'")

-- | Strict canonical numbers: no sign, no leading zeros, no fraction
-- or exponent, at most @2^31-1@ (mirrors @Json.Parser.number@).
parseCNumber :: Text.Text -> Int -> Either String (CompactValue, Text.Text, Int)
parseCNumber input offset =
  let digits = Text.takeWhile isDigit input
      width = Text.length digits
      rest = Text.drop width input
  in if width == 0
       then Left "V1.1: invalid number"
       else if width > 1 && "0" `Text.isPrefixOf` digits
         then Left "V1.1: leading zero"
         else case Text.uncons rest of
           Just ('.', _) -> Left "V1.1: fraction or exponent"
           Just ('e', _) -> Left "V1.1: fraction or exponent"
           Just ('E', _) -> Left "V1.1: fraction or exponent"
           _ | width > 10 -> Left "V1.1: number out of range"
             | otherwise ->
                 let value = accumulate 0 digits
                 in if value >= 2 ^ (31 :: Integer)
                      then Left "V1.1: number out of range"
                      else Right (CNum digits, rest, offset + width)
  where
    step total digit = total * 10 + toInteger (ord digit - ord '0')
    -- Total: explicit strict tail recursion over digits (no bare 'foldl'').
    accumulate !total rest = case Text.uncons rest of
      Nothing -> total
      Just (digit, after) -> accumulate (step total digit) after

-- | Canonical strings: raw control characters refused; only @\"@,
-- @\\\\@ and @\\u00xx@ (lowercase hex, control characters only) escapes.
-- Escape-free leaves stay slices of the input (no builder, no copy). Leaves
-- bearing escapes share the bounded-flush discipline of
-- 'decodeEnvelopeString': the live builder tree spans at most 1024 escapes,
-- and frozen segments are concatenated once at the closing quote. Scan,
-- escape resolution, offsets and diagnostics are unchanged.
parseCText :: Text.Text -> Int -> Either String (Text.Text, Text.Text, Int)
parseCText input offset = scan input offset input offset mempty 0 []
  where
    -- Flush bound shared with 'decodeEnvelopeString': the live builder tree
    -- never spans more than this many escapes, so one escape-dense leaf
    -- cannot accumulate a leaf-scale builder tree on top of the retained
    -- per-link copies. Flushes happen only immediately after a complete
    -- escape, so no escape is ever split across segments.
    parseFlushEvery :: Int
    parseFlushEvery = 1024
    scan rest off runStart runOff acc count segs = case Text.uncons rest of
      Nothing -> Left "V1.1: unterminated string"
      Just (c, after)
        | c == '"' ->
            let chunk = Text.take (off - runOff) runStart
            in case segs of
                 -- No escape seen: stay a slice of the input.
                 [] | count == 0 -> Right (chunk, after, off + 1)
                 _ ->
                   let finalPiece = LazyText.toStrict (Builder.toLazyText (acc <> Builder.fromText chunk))
                   in Right (Text.concat (reverse (finalPiece : segs)), after, off + 1)
        | c < '\x20' -> Left "V1.1: raw control character in string"
        | c == '\\' -> do
            (ech, afterEsc, consumed) <- parseCEscape after
            let chunk = Text.take (off - runOff) runStart
                off' = off + 1 + consumed
                acc' = acc <> Builder.fromText chunk <> Builder.singleton ech
                count' = count + 1
            if count' >= parseFlushEvery
              then let !frozen = LazyText.toStrict (Builder.toLazyText acc')
                   in scan afterEsc off' afterEsc off' mempty 0 (frozen : segs)
              else scan afterEsc off' afterEsc off' acc' count' segs
        | otherwise -> scan after (off + 1) runStart runOff acc count segs

parseCEscape :: Text.Text -> Either String (Char, Text.Text, Int)
parseCEscape input = case Text.uncons input of
  Nothing -> Left "V1.1: unterminated escape"
  Just ('"', rest) -> Right ('"', rest, 1)
  Just ('\\', rest) -> Right ('\\', rest, 1)
  Just ('u', rest) -> do
    (ch, remaining) <- parseCUnicode rest
    Right (ch, remaining, 5)
  Just (c, _) -> Left ("V1.1: non-canonical escape \\" ++ [c])

-- | Exactly @\\u00xx@: @00@ prefix, lowercase hex, value below @0x20@.
parseCUnicode :: Text.Text -> Either String (Char, Text.Text)
parseCUnicode input = case Text.uncons input of
  Just (h1, r1) -> case Text.uncons r1 of
    Just (h2, r2) -> case Text.uncons r2 of
      Just (h3, r3) -> case Text.uncons r3 of
        Just (h4, rest)
          | h1 == '0' && h2 == '0' && isLowerHex h3 && isLowerHex h4 ->
              let code = hexVal h3 * 16 + hexVal h4
              in if code < 0x20
                   then Right (chr code, rest)
                   else Left "V1.1: escaped a character that is not a control character"
          | otherwise ->
              Left "V1.1: only \\u00xx escapes of control characters are canonical"
        Nothing -> unicodeError
      Nothing -> unicodeError
    Nothing -> unicodeError
  Nothing -> unicodeError
  where
    unicodeError = Left "V1.1: only \\u00xx escapes of control characters are canonical"

isLowerHex :: Char -> Bool
isLowerHex c = isDigit c || (c >= 'a' && c <= 'f')

hexVal :: Char -> Int
hexVal c
  | isDigit c = ord c - ord '0'
  | otherwise = ord c - ord 'a' + 10

parseCKey :: Text.Text -> Int -> Either String (Text.Text, Text.Text, Int)
parseCKey input offset = case Text.uncons input of
  Just ('"', after) -> parseCText after (offset + 1)
  _ -> Left "V1.1: expected a key"

expectCColon :: Text.Text -> Int -> Either String (Text.Text, Int)
expectCColon input offset = case Text.uncons input of
  Just (':', after) -> Right (after, offset + 1)
  Nothing -> Left "V1.1: unexpected end of input (expected ':')"
  _ -> Left "V1.1: expected ':'"

-- | Objects: keys strictly sorted by code point, duplicates refused
-- ('Text' order is code-point order, matching @Json.compareCodePoints@).
parseCObject :: Text.Text -> Int -> Int -> Either String (CompactValue, Text.Text, Int)
parseCObject input depth offset
  | depth + 1 > compactMaxDepth =
      Left "V1.1: nesting deeper than 128"
  | otherwise =
      case Text.uncons input of
        Just ('}', after) -> Right (CObj [], after, offset + 1)
        _ -> parseMembers input offset Nothing []
  where
    d = depth + 1
    parseMembers rest off prev acc = do
      (key, afterKey, off1) <- parseCKey rest off
      case prev of
        Just p | p >= key ->
          if p == key
            then Left ("V1.1: duplicate key \"" ++ Text.unpack key ++ "\"")
            else Left ("V1.1: keys not sorted at \"" ++ Text.unpack key ++ "\"")
        _ -> pure ()
      (afterColon, off2) <- expectCColon afterKey off1
      (value, afterValue, off3) <- parseCValue afterColon d off2
      let entry = (key, value)
      case Text.uncons afterValue of
        Just (',', afterComma) -> parseMembers afterComma (off3 + 1) (Just key) (entry : acc)
        Just ('}', afterClose) -> Right (CObj (reverse (entry : acc)), afterClose, off3 + 1)
        _ -> Left "V1.1: expected ',' or '}'"

parseCArray :: Text.Text -> Int -> Int -> Either String (CompactValue, Text.Text, Int)
parseCArray input depth offset
  | depth + 1 > compactMaxDepth =
      Left "V1.1: nesting deeper than 128"
  | otherwise =
      case Text.uncons input of
        Just (']', after) -> Right (CArr [], after, offset + 1)
        _ -> parseItems input offset []
  where
    d = depth + 1
    parseItems rest off acc = do
      (value, afterValue, off1) <- parseCValue rest d off
      case Text.uncons afterValue of
        Just (',', afterComma) -> parseItems afterComma (off1 + 1) (value : acc)
        Just (']', afterClose) -> Right (CArr (reverse (value : acc)), afterClose, off1 + 1)
        _ -> Left "V1.1: expected ',' or ']'"

-- ------------------------------------------------------------ rendering

-- | Canonical rendering: sorted keys, minimal escapes, no whitespace.
-- Round-trips every canonical document byte-exactly. Encodes straight
-- to 'ByteString'; no intermediate 'String' is built.
renderCompactCanonical :: CompactValue -> BS.ByteString
renderCompactCanonical value =
  Encoding.encodeUtf8 (LazyText.toStrict (Builder.toLazyText (renderCValue value)))

-- | Canonical rendering as lazy chunks for streaming comparisons:
-- byte-identical to 'renderCompactCanonical' once forced, but chunks are
-- released as the consumer proceeds instead of materializing one strict
-- copy of big documents.
renderCompactLazy :: CompactValue -> LazyText.Text
renderCompactLazy = Builder.toLazyText . renderCValue

renderCValue :: CompactValue -> Builder.Builder
renderCValue CNull = Builder.fromText "null"
renderCValue (CBool True) = Builder.fromText "true"
renderCValue (CBool False) = Builder.fromText "false"
renderCValue (CNum lexeme) = Builder.fromText lexeme
renderCValue (CStr text) = renderCText text
renderCValue (CArr values) =
  Builder.fromText "["
    <> mconcat (intersperse (Builder.fromText ",") (map renderCValue values))
    <> Builder.fromText "]"
renderCValue (CObj fields) =
  Builder.fromText "{"
    <> mconcat (intersperse (Builder.fromText ",") (map renderPair sorted))
    <> Builder.fromText "}"
  where
    sorted = sortBy (\(a, _) (b, _) -> compare a b) fields
    renderPair (key, value) =
      renderCText key <> Builder.fromText ":" <> renderCValue value

renderCText :: Text.Text -> Builder.Builder
renderCText text = Builder.fromText "\"" <> escapeRuns text <> Builder.fromText "\""
  where
    escapeRuns rest =
      let (safe, unsafe) = Text.span isSafeChar rest
      in Builder.fromText safe <> case Text.uncons unsafe of
           Nothing -> mempty
           Just (c, after) -> escapeCChar c <> escapeRuns after
    isSafeChar c = c /= '"' && c /= '\\' && c >= '\x20'
    escapeCChar '"' = Builder.fromText "\\\""
    escapeCChar '\\' = Builder.fromText "\\\\"
    escapeCChar c
      | c < '\x20' =
          Builder.fromText (Text.pack ['\\', 'u', '0', '0', hexDigit (ord c `div` 16), hexDigit (ord c `mod` 16)])
      | otherwise = Builder.singleton c
    -- Total: digits 0..15 only (callers pass div/mod 16 of a control char).
    -- See Note [B20 Partial Function Elimination].
    hexDigit k = intToDigit (k `mod` 16)

-- | Canonical bytes of one value as 'Text', used for identity keys.
compactIdentityText :: CompactValue -> Text.Text
compactIdentityText value = LazyText.toStrict (Builder.toLazyText (renderCValue value))

-- ------------------------------------------------------------ reachability

-- | Sorted, duplicate-free full canonical identity keys, never short names.
data CompactReach = CompactReach
  { compactRootKeys :: [String]
  , compactReachedKeys :: [String]
  } deriving (Eq, Show)

type CFields = [(Text.Text, CompactValue)]
type CBindings = Map.Map Text.Text (Text.Text, CFields)
type CLinkTable = Map.Map Text.Text CFields
type CDefinitions = Map.Map Text.Text (Map.Map Text.Text CFields)

-- | Entry record plus link values in archive order. Duplicate module/binding
-- identities refuse globally, including unreachable bindings. Constructor
-- tables are retained by the eventual caller; their full keys are checked,
-- not reached. Error text is diagnostic; which error wins for
-- multiply-invalid input is not an API guarantee. No pruning/filtering may
-- occur after a 'Left' result.
analyzeCompactLinks :: CompactValue -> [CompactValue] -> Either String CompactReach
analyzeCompactLinks entry links = do
  (declaring, entryKey, entryUnit) <- compactEntryRoot entry
  (manifests, bindings, constructors) <- indexCompactLinks links
  roots <- rootsForCompact declaring entryUnit entryKey manifests bindings
  let forwarded = forwardedModulesCompact bindings
      byModule = moduleBindingsCompact bindings
      -- Note [Class-bound forwarding evidence]: see
      -- 'MetadataReachability'. Every forwarded module is seeded once
      -- (reachable or not, never re-expanded per row) and every
      -- static_defs row key of every forwarded module is kept, so the
      -- retained class keeps its exact original manifest bytes; no
      -- digest is recomputed and nothing is re-signed. Presence of
      -- the "forwarded" key with any value triggers preservation.
      seeds = [k | m <- Set.toList forwarded
                 , k <- Map.findWithDefault [] m byModule]
  reached0 <- reachCompact (Set.toList roots ++ seeds) bindings constructors
                (staticDefinitionsCompact manifests)
  let reached = Set.union reached0
        (Set.fromList [k | m <- Set.toList forwarded
                         , k <- Map.findWithDefault [] m (staticKeysCompact manifests)])
      !forcedRoots = forceKeyList (Set.toAscList roots)
      !forcedReached = forceKeyList (Set.toAscList reached)
  pure (CompactReach forcedRoots forcedReached)

forwardedModulesCompact :: CBindings -> Set.Set Text.Text
forwardedModulesCompact bindings =
  Set.fromList [owner | (_, (owner, fields)) <- Map.toList bindings
                      , lookup "forwarded" fields /= Nothing]

moduleBindingsCompact :: CBindings -> Map.Map Text.Text [Text.Text]
moduleBindingsCompact bindings =
  Map.fromListWith (++) [(owner, [key]) | (key, (owner, _)) <- Map.toList bindings]

staticKeysCompact :: CLinkTable -> Map.Map Text.Text [Text.Text]
staticKeysCompact = Map.map rowKeys
  where
    rowKeys fields = case lookup "static_defs" fields of
      Just (CArr values) -> [key | Just key <- map compactRowKey values]
      _ -> []

-- | Fully evaluate resolved identity keys before they escape the index.
-- The returned 'String's are evaluated deeply (list spine and every
-- character), so they never retain the decoded document text or its
-- parse thunks through unevaluated tails.
forceKeyList :: [Text.Text] -> [String]
forceKeyList keys = forceAll (map unpackForced keys)
  where
    unpackForced key = key `seq` forceChars str `seq` str
      where str = Text.unpack key
    forceChars [] = ()
    forceChars (c : cs) = c `seq` forceChars cs
    forceAll [] = []
    forceAll (s : rest) = s `seq` forceAll rest `seq` (s : rest)

-- | The resolved reachable key set, as 'String's for the filter stage.
compactReachableKeys :: CompactReach -> Set.Set String
compactReachableKeys = Set.fromList . compactReachedKeys

cObject :: String -> CompactValue -> Either String CFields
cObject _ (CObj fields) = Right fields
cObject what _ = Left (what ++ " must be an object")

cNonempty :: String -> Maybe CompactValue -> Either String Text.Text
cNonempty _ (Just (CStr text)) | not (Text.null text) = Right text
cNonempty what _ = Left what

cArray :: String -> Maybe CompactValue -> Either String [CompactValue]
cArray _ (Just (CArr values)) = Right values
cArray what _ = Left what

compactIdentityKey :: String -> Maybe CompactValue -> Either String Text.Text
compactIdentityKey _ (Just value@(CObj (_ : _))) = Right (compactIdentityText value)
compactIdentityKey what _ = Left (what ++ ": identity must be a non-empty object")

-- | Strict ASCII home-unit grammar, exactly @GhcdMain.validThisUnitId@:
-- @[A-Za-z0-9_][A-Za-z0-9_+.-]*@. Deliberately not Unicode-aware.
validEntryUnit :: Text.Text -> Bool
validEntryUnit unit = case Text.uncons unit of
  Nothing -> False
  Just (first, rest) ->
    (isAsciiAlphaNum first || first == '_') && Text.all restOk rest
  where
    restOk c = isAsciiAlphaNum c || c == '-' || c == '.' || c == '_' || c == '+'
    isAsciiAlphaNum c =
      ('0' <= c && c <= '9') || ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')

-- | The recorded root is the unnumbered @:Main.main@ (@v@) binding. Its
-- unit may be the legacy default @main@ or an explicit named home unit
-- (e.g. stamped by @-this-unit-id@); the exact identity unit is returned
-- so 'rootsForCompact' can require it to agree with the declaring
-- manifest. No implicit default is invented here: a missing, empty or
-- bad-grammar unit refuses with the recorded-root diagnostic.
compactEntryRoot :: CompactValue -> Either String (Text.Text, Text.Text, Text.Text)
compactEntryRoot entry = do
  fields <- cObject "entry.json" entry
  -- B3: field-shape check over one member set plus an arity check
  -- (linear, no sort), exactly as 'MetadataReachability.entryRoot'.
  let names = map fst fields
  if length names /= 4
    || Set.fromList names
      /= Set.fromList ["declaring_module", "entry", "io", "schema"]
    then Left "entry.json: unsupported executable-entry record"
    else pure ()
  -- Python's numeric equality treats True as 1. Preserve that graph-helper
  -- behavior; the mandatory original Linker prepass owns actual entry schema.
  if lookup "schema" fields `notElem` [Just (CNum "1"), Just (CBool True)]
      || lookup "io" fields /= Just (CBool True)
    then Left "entry.json: expected schema 1 IO executable entry"
    else pure ()
  declaring <- cNonempty "entry.json: missing declaring module or root identity"
                         (lookup "declaring_module" fields)
  key <- compactIdentityKey "entry root" (lookup "entry" fields)
  let identFields = case lookup "entry" fields of
        Just (CObj ident) -> ident
        _ -> []
      identNames = map fst identFields
  entryUnit <- case lookup "unit" identFields of
    Just (CStr unit) | validEntryUnit unit -> Right unit
    _ -> Left "entry.json: only the recorded unnumbered :Main.main root is supported"
  if length identNames /= 5
    || Set.fromList identNames
      /= Set.fromList ["entity", "module", "name", "ns", "unit"]
    || lookup "entity" identFields /= Just (CStr "binding")
    || lookup "module" identFields /= Just (CStr ":Main")
    || lookup "name" identFields /= Just (CStr "main")
    || lookup "ns" identFields /= Just (CStr "v")
    then Left "entry.json: only the recorded unnumbered :Main.main root is supported"
    else pure (declaring, key, entryUnit)

indexCompactLinks :: [CompactValue] -> Either String (CLinkTable, CBindings, Set.Set Text.Text)
indexCompactLinks [] = Left "program contains no link manifests"
indexCompactLinks links = foldM add (Map.empty, Map.empty, Set.empty) links
  where
    add (!manifests, !bindings, !constructors) value = do
      fields <- cObject "link manifest" value
      name <- cNonempty "link manifest: missing module name" (lookup "module" fields)
      if Map.member name manifests
        then Left ("duplicate manifest for module " ++ Text.unpack name)
        else pure ()
      if lookup "format" fields /= Just (CStr (Text.pack linkFormat))
          || lookup "version" fields /= Just (CNum (Text.pack (show linkVersion)))
        then Left (Text.unpack name ++ ": expected " ++ linkFormat ++ " version " ++ show linkVersion)
        else pure ()
      _ <- cNonempty (Text.unpack name ++ ": missing RTS ABI") (lookup "rts_abi" fields)
      rows <- cArray (Text.unpack name ++ ": bindings must be an array") (lookup "bindings" fields)
      cons <- cArray (Text.unpack name ++ ": constructors must be an array") (lookup "constructors" fields)
      constructors' <- foldM (addConstructorCompact name) constructors (zip [0 :: Int ..] cons)
      bindings' <- foldM (addBindingCompact name) bindings (zip [0 :: Int ..] rows)
      pure (Map.insert name fields manifests, bindings', constructors')

    addConstructorCompact name keys (index, value) = do
      fields <- cObject (label name index) value
      key <- compactIdentityKey (label name index) (lookup "id" fields)
      pure (Set.insert key keys)
      where
        label modName i = Text.unpack modName ++ ": constructor " ++ show i

    addBindingCompact name bindings (index, value) = do
      fields <- cObject (label name index) value
      key <- compactIdentityKey (label name index) (lookup "id" fields)
      if Map.member key bindings
        then Left (Text.unpack name ++ ": duplicate binding identity " ++ Text.unpack key)
        else pure (Map.insert key (name, fields) bindings)
      where
        label modName i = Text.unpack modName ++ ": binding " ++ show i

rootsForCompact :: Text.Text -> Text.Text -> Text.Text -> CLinkTable -> CBindings
                -> Either String (Set.Set Text.Text)
rootsForCompact declaring entryUnit entryKey manifests bindings = do
  case Map.lookup entryKey bindings of
    Nothing -> Left "recorded entry root is absent from the link manifests"
    Just (owner, _)
      | owner /= declaring ->
          Left "recorded entry root is not declared by entry.json's declaring module"
      | otherwise -> Right ()
  -- Exact recorded identity unit vs declaring manifest, mirroring
  -- 'MetadataReachability.rootsFor': explicit manifest unit must
  -- equal it; a missing manifest unit is the legacy synthetic shape
  -- whose effective unit is "main" only, so named roots never gain
  -- an implicit default and cross-unit substitution refuses.
  let unitMismatch =
        "entry.json: recorded entry unit does not agree with declaring manifest unit"
  case Map.lookup declaring manifests of
    Nothing -> Left unitMismatch
    Just declaringFields -> case lookup "unit" declaringFields of
      Nothing
        | entryUnit == "main" -> pure ()
        | otherwise -> Left unitMismatch
      Just (CStr manifestUnit)
        | not (Text.null manifestUnit) && manifestUnit == entryUnit -> pure ()
        | otherwise -> Left unitMismatch
      Just _ -> Left unitMismatch
  let flushes = namedRoots "GHC.Internal.TopHandler" "flushStdHandles"
      displays = namedRoots "GHC.Internal.Exception.Type" "displayExceptionWithInfo"
  case flushes of
    _ : _ : _ -> Left "ambiguous GHC.Internal.TopHandler.flushStdHandles root"
    _ -> case displays of
           _ : _ : _ ->
             Left "ambiguous GHC.Internal.Exception.Type.displayExceptionWithInfo root"
           _ -> Right (Set.fromList (entryKey : flushes ++ displays))
  where
    -- Exact module, exact unnumbered name, absent acceptable; flush
    -- ambiguity above keeps precedence over display ambiguity.
    namedRoots wantedModule wantedName =
      [key | (key, (owner, fields)) <- Map.toList bindings
           , owner == wantedModule
           , Just (CObj ident) <- [lookup "id" fields]
           , lookup "module" ident == Just (CStr owner)
           , lookup "name" ident == Just (CStr wantedName)
           , lookup "ord" ident == Nothing]

-- | Defining-module, last valid matching definition wins. Invalid/unkeyable
-- rows and non-array static_defs remain opaque, as in the Python oracle.
staticDefinitionsCompact :: CLinkTable -> CDefinitions
staticDefinitionsCompact = Map.map definitions
  where
    definitions fields = case lookup "static_defs" fields of
      Just (CArr rows) -> addAll Map.empty rows
      _ -> Map.empty
    -- Total: explicit strict recursion over rows (no bare 'foldl'').
    addAll !defs [] = defs
    addAll !defs (row : rest) = addAll (add defs row) rest
    add defs (CObj rowFields) =
      case compactIdentityKey "static definition" (lookup "id" rowFields) of
        Right key -> Map.insert key rowFields defs
        Left _ -> defs
    add defs _ = defs

-- | The initial pending list carries roots plus the one-time forwarded
-- seeds; the traversal itself never expands a module per visited row.
reachCompact :: [Text.Text] -> CBindings -> Set.Set Text.Text -> CDefinitions
             -> Either String (Set.Set Text.Text)
reachCompact pending0 bindings constructors definitions =
  go Set.empty pending0
  where
    go !reached [] = Right reached
    go !reached (key : pending)
      | Set.member key reached = go reached pending
      | otherwise = case Map.lookup key bindings of
          Nothing -> Left ("reachable binding is missing: " ++ Text.unpack key)
          Just (owner, fields) -> do
            refs <- case lookup "refs" fields of
              Just (CArr values) -> Right values
              _ | lookup "kind" fields == Just (CStr "addr") -> Right []
                | otherwise -> Left ("reachable binding " ++ Text.unpack key ++ " has no refs array")
            work <- foldM (referenceCompact key) pending refs
            work' <- if lookup "kind" fields == Just (CStr "static")
              then staticEdgesCompact key owner work
              else Right work
            go (Set.insert key reached) work'

    referenceCompact key work (CObj fields) = case lookup "entity" fields of
      Just (CStr "binding") -> do
        dep <- compactIdentityKey ("reference from " ++ Text.unpack key) (Just (CObj fields))
        pure (dep : work)
      Just (CStr "constructor") -> do
        con <- compactIdentityKey ("constructor reference from " ++ Text.unpack key) (Just (CObj fields))
        if Set.member con constructors
          then Right work
          else Left ("reachable binding " ++ Text.unpack key ++ " names a missing constructor")
      _ -> Left ("reachable binding " ++ Text.unpack key ++ " has an unsupported reference identity")
    referenceCompact key _ CNull = Left ("binding " ++ Text.unpack key ++ " has a non-object reference")
    referenceCompact key _ (CBool _) = Left ("binding " ++ Text.unpack key ++ " has a non-object reference")
    referenceCompact key _ (CNum _) = Left ("binding " ++ Text.unpack key ++ " has a non-object reference")
    referenceCompact key _ (CStr _) = Left ("binding " ++ Text.unpack key ++ " has a non-object reference")
    referenceCompact key _ (CArr _) = Left ("binding " ++ Text.unpack key ++ " has a non-object reference")

    staticEdgesCompact key owner work = do
      fields <- case Map.lookup owner definitions >>= Map.lookup key of
        Nothing -> Left ("reachable static binding " ++ Text.unpack key ++ " has no static definition")
        Just value -> Right value
      args <- cArray ("static definition " ++ Text.unpack key ++ " has no args array")
                    (lookup "args" fields)
      foldM (staticArgCompact key) work args

    staticArgCompact key work (CObj fields) = case lookup "static" fields of
      Just value@(CObj ident)
        | lookup "entity" ident == Just (CStr "binding")
          && lookup "kind" fields /= Just (CStr "constructor") -> do
            dep <- compactIdentityKey ("static dependency from " ++ Text.unpack key) (Just value)
            pure (dep : work)
      _ -> Right work
    staticArgCompact _ work CNull = Right work
    staticArgCompact _ work (CBool _) = Right work
    staticArgCompact _ work (CNum _) = Right work
    staticArgCompact _ work (CStr _) = Right work
    staticArgCompact _ work (CArr _) = Right work

-- ------------------------------------------------------------ filtering

-- | Filter links against an already-resolved reachable-key set. Links,
-- bindings and static rows keep their original order. Every other field
-- remains exactly its original value, including constructors, imports,
-- static slots, labels, class names and opaque unreachable metadata.
filterCompactLinks :: Set.Set String -> [CompactValue] -> Either String ([CompactValue], PruneCounts)
filterCompactLinks keys links = do
  let ckeys = Set.map Text.pack keys
  (reversed, counts) <- foldM (oneCompactLink ckeys) ([], PruneCounts 0 0 0 0 0) links
  pure (reverse reversed, counts)

oneCompactLink :: Set.Set Text.Text -> ([CompactValue], PruneCounts) -> CompactValue
               -> Either String ([CompactValue], PruneCounts)
oneCompactLink keys (done, totals) (CObj fields) = do
  rows <- case lookup "bindings" fields of
    Just (CArr values) -> Right values
    _ -> Left "indexed link has no bindings array"
  -- B3: filter and count bindings in one strict left pass instead of
  -- 'filterM' plus two recounts; kept order and counts are unchanged.
  (kept, nRows, nKept) <- filterCountCompact keys rows
  let (beforeStatic, afterStatic, staticValue) = case lookup "static_defs" fields of
        Just (CArr values) ->
          -- B3: likewise one strict pass over static rows instead of
          -- 'filter' plus two recounts.
          let (filtered, nBefore, nAfter) = partitionCompactStatic keys values
          in (nBefore, nAfter, Just (CArr filtered))
        -- Non-arrays, including a completely absent field, stay untouched.
        value -> (0, 0, value)
      replace ("bindings", _) = ("bindings", CArr kept)
      replace ("static_defs", old) =
        ("static_defs", maybe old id staticValue)
      replace other = other
      counts = PruneCounts 1 nRows nKept beforeStatic afterStatic
      !totals' = addCounts totals counts
  pure (CObj (map replace fields) : done, totals')
oneCompactLink _ _ CNull = Left "indexed link is not an object"
oneCompactLink _ _ (CBool _) = Left "indexed link is not an object"
oneCompactLink _ _ (CNum _) = Left "indexed link is not an object"
oneCompactLink _ _ (CStr _) = Left "indexed link is not an object"
oneCompactLink _ _ (CArr _) = Left "indexed link is not an object"

-- | B3: fused strict filter-plus-counts over binding rows. The kept
-- list keeps 'filterM' order; both counts are forced per row so no
-- recount pass is needed.
filterCountCompact :: Set.Set Text.Text -> [CompactValue]
                   -> Either String ([CompactValue], Integer, Integer)
filterCountCompact keys = go [] 0 0
  where
    go !acc !total !kept [] = Right (reverse acc, total, kept)
    go !acc !total !kept (row : rest) = do
      keep <- keepCompactBinding keys row
      let !total' = total + 1
      if keep
        then go (row : acc) total' (kept + 1) rest
        else go acc total' kept rest

-- | B3: fused strict filter-plus-counts over static rows. Unkeyable
-- rows stay kept, exactly as 'keepCompactStaticRow' decides.
partitionCompactStatic :: Set.Set Text.Text -> [CompactValue]
                       -> ([CompactValue], Integer, Integer)
partitionCompactStatic keys = go [] 0 0
  where
    go !acc !total !kept [] = (reverse acc, total, kept)
    go !acc !total !kept (row : rest) =
      let !total' = total + 1
      in if keepCompactStaticRow keys row
           then go (row : acc) total' (kept + 1) rest
           else go acc total' kept rest

keepCompactBinding :: Set.Set Text.Text -> CompactValue -> Either String Bool
keepCompactBinding keys value = case compactRowKey value of
  Just key -> Right (Set.member key keys)
  Nothing -> Left "indexed binding has no non-empty identity object"

-- Preserve ALL reached-key rows, including earlier shadowed definitions.
-- An unkeyable/non-object row is kept unchanged, never reinterpreted.
keepCompactStaticRow :: Set.Set Text.Text -> CompactValue -> Bool
keepCompactStaticRow keys value = case compactRowKey value of
  Nothing -> True
  Just key -> Set.member key keys

compactRowKey :: CompactValue -> Maybe Text.Text
compactRowKey (CObj fields) = case lookup "id" fields of
  Just value@(CObj (_ : _)) -> Just (compactIdentityText value)
  _ -> Nothing
compactRowKey CNull = Nothing
compactRowKey (CBool _) = Nothing
compactRowKey (CNum _) = Nothing
compactRowKey (CStr _) = Nothing
compactRowKey (CArr _) = Nothing

-- ------------------------------------------------------------ link rendering

-- | Filtered canonical link document cap, matching the transport stage.
compactLinkCap :: Integer
compactLinkCap = 32 * 1024 * 1024

-- | Canonical UTF-8 byte size of one value, mirroring the legacy size
-- accounting (controls and quotes escaped, astral scalars raw UTF-8).
compactCanonicalSize :: CompactValue -> Either String Integer
compactCanonicalSize CNull = Right 4
compactCanonicalSize (CBool True) = Right 4
compactCanonicalSize (CBool False) = Right 5
compactCanonicalSize (CNum lexeme) = Right (toInteger (Text.length lexeme))
compactCanonicalSize (CStr text) = (+ 2) <$> go (Right 0) text
  where
    -- Total: explicit strict tail recursion over characters (no bare 'foldl'').
    go !acc rest = case Text.uncons rest of
      Nothing -> acc
      Just (c, after) -> go (addChar acc c) after
    addChar (Left problem) _ = Left problem
    addChar (Right total) c = total `seq` case c of
      '"' -> Right (total + 2)
      '\\' -> Right (total + 2)
      _ | ord c < 0x20 -> Right (total + 6)
        | otherwise -> (+ total) <$> utf8Width c
-- B3: one strict left pass per composite instead of 'mapM' plus a
-- separate sum and a separate 'length' retraversal; byte counts are
-- unchanged. Sizes are computed as the fold runs, so no intermediate
-- size list is ever materialized.
compactCanonicalSize (CArr values) = do
  (total, count) <- sumValues values
  pure (2 + total + max 0 (count - 1))
  where
    sumValues = go 0 0
    go !total !count [] = Right (total, count)
    go !total !count (value : rest) = do
      size <- compactCanonicalSize value
      let !total' = total + size
      go total' (count + 1) rest
compactCanonicalSize (CObj fields) = do
  (total, count) <- sumFields fields
  pure (2 + total + max 0 (count - 1))
  where
    sumFields = go 0 0
    go !total !count [] = Right (total, count)
    go !total !count ((key, value) : rest) = do
      keySize <- compactCanonicalSize (CStr key)
      valueSize <- compactCanonicalSize value
      let !total' = total + keySize + 1 + valueSize
      go total' (count + 1) rest

utf8Width :: Char -> Either String Integer
utf8Width c
  | code >= 0xD800 && code <= 0xDFFF =
      Left "invalid Unicode surrogate in canonical JSON string"
  | code <= 0x7F = Right 1
  | code <= 0x7FF = Right 2
  | code <= 0xFFFF = Right 3
  | code <= 0x10FFFF = Right 4
  | otherwise = Left "invalid Unicode scalar in canonical JSON string"
  where
    code = ord c

-- | Render one filtered link manifest to its exact canonical plan bytes,
-- returning the filtered inner-document size alongside, exactly as the
-- legacy staged renderer reports the inner canonical size.
renderCompactLink :: String -> CompactValue -> Either String (BS.ByteString, Integer)
renderCompactLink path metadata = do
  size <- compactCanonicalSize metadata
  unless (size <= compactLinkCap) (Left "filtered canonical link exceeds 32 MiB")
  let inner = LazyText.toStrict (Builder.toLazyText (renderCValue metadata))
      -- Forced eagerly (as the legacy staged renderer forces its payload)
      -- so the builder runs now and the filtered value is freed link by
      -- link instead of surviving as a thunk until plan assembly.
      !payload = wrapLinkPayload inner path
  pure (payload, size)

-- | Assemble one filtered link manifest around an already-rendered inner
-- document. Shared by the DOM renderer and the streaming splicer so both
-- emit byte-identical wrappers: the same canonical separators and the same
-- path escaping.
wrapLinkPayload :: Text.Text -> String -> BS.ByteString
wrapLinkPayload inner path =
  Encoding.encodeUtf8 (LazyText.toStrict (Builder.toLazyText
    (Builder.fromText "{\"metadata\":"
      <> renderCText inner
      <> Builder.fromText ",\"path\":"
      <> renderCText (Text.pack path)
      <> Builder.fromText "}")))

-- ------------------------------------------------------------ streaming validation
--
-- Canonicality validation without building any DOM: the same accepted
-- language, offsets and diagnostics as 'parseCompactDocument', but values
-- are validated and discarded instead of retained. The per-link pipeline
-- validates each owned copy with this walk before projecting it, so the
-- projection and splice walks below only ever run on canonical input and
-- their structural fallthroughs are unreachable. Accepting here means the
-- input re-renders byte-exactly, which is what the former per-link
-- round-trip check established; the round-trip stage now owns the
-- projection forcing and accounting instead of a second strict copy.

-- | Validate one canonical document with 'parseCompactDocument' decisions
-- and diagnostics, retaining nothing. Every refusal carries the
-- @what ++ ": "@ document-stage prefix, exactly as 'parseCompactDocument'
-- prefixes every 'parseTop' refusal: the inner walk reports bare @V1.1@
-- diagnostics and the prefix is applied once here.
validateCDocument :: String -> Text.Text -> Either String ()
validateCDocument what input = case Text.uncons input of
  Just ('\xFEFF', _) -> Left (what ++ ": V1.1: byte-order mark")
  _ -> case validateCValue input 0 0 of
    Left why -> Left (what ++ ": " ++ why)
    Right (rest, off) ->
      if Text.null rest
        then Right ()
        else Left (what ++ ": V1.1: trailing input at offset " ++ show off)

-- | Validate any value, mirroring 'parseCValue' decision-for-decision.
validateCValue :: Text.Text -> Int -> Int -> Either String (Text.Text, Int)
validateCValue input depth offset = case Text.uncons input of
  Nothing -> Left "V1.1: unexpected end of input"
  Just (c, _) -> case c of
    '{' -> validateCObject (Text.drop 1 input) depth (offset + 1)
    '[' -> validateCArray (Text.drop 1 input) depth (offset + 1)
    '"' -> do
      (rest, off) <- validateCString (Text.drop 1 input) (offset + 1)
      pure (rest, off)
    't' | "true" `Text.isPrefixOf` input ->
      pure (Text.drop 4 input, offset + 4)
    'f' | "false" `Text.isPrefixOf` input ->
      pure (Text.drop 5 input, offset + 5)
    _ | isDigit c -> validateCNumber input offset
      | otherwise -> Left ("V1.1: unexpected character '" ++ [c] ++ "'")

-- | Reuse the number grammar (lexeme included) so range and error behavior
-- match the DOM parser exactly; only the value wrapper is discarded. The
-- fallback arm is unreachable: the number parser only ever returns 'CNum'.
validateCNumber :: Text.Text -> Int -> Either String (Text.Text, Int)
validateCNumber input offset = case parseCNumber input offset of
  Right (CNum _, rest, off) -> Right (rest, off)
  Right (CNull, _, _) -> Left "V1.1: invalid number"
  Right (CBool _, _, _) -> Left "V1.1: invalid number"
  Right (CStr _, _, _) -> Left "V1.1: invalid number"
  Right (CArr _, _, _) -> Left "V1.1: invalid number"
  Right (CObj _, _, _) -> Left "V1.1: invalid number"
  Left why -> Left why

-- | String scan without building: same escapes, offsets and diagnostics as
-- the string half of 'parseCText', which owns the escape grammar.
validateCString :: Text.Text -> Int -> Either String (Text.Text, Int)
validateCString input offset = scan input offset
  where
    scan rest off = case Text.uncons rest of
      Nothing -> Left "V1.1: unterminated string"
      Just (c, after)
        | c == '"' -> Right (after, off + 1)
        | c < '\x20' -> Left "V1.1: raw control character in string"
        | c == '\\' -> do
            (_, remaining, consumed) <- parseCEscape after
            scan remaining (off + 1 + consumed)
        | otherwise -> scan after (off + 1)

-- | Object validation with sortedness and duplicates enforced exactly as
-- 'parseCObject' enforces them. Keys are decoded (needed for the order
-- check) and released; values are validated and discarded.
validateCObject :: Text.Text -> Int -> Int -> Either String (Text.Text, Int)
validateCObject input depth offset
  | depth + 1 > compactMaxDepth =
      Left "V1.1: nesting deeper than 128"
  | otherwise =
      case Text.uncons input of
        Just ('}', after) -> Right (after, offset + 1)
        _ -> validateMembers input offset Nothing
  where
    d = depth + 1
    validateMembers rest off prev = do
      (key, afterKey, off1) <- parseCKey rest off
      case prev of
        Just p | p >= key ->
          if p == key
            then Left ("V1.1: duplicate key \"" ++ Text.unpack key ++ "\"")
            else Left ("V1.1: keys not sorted at \"" ++ Text.unpack key ++ "\"")
        _ -> pure ()
      (afterColon, off2) <- expectCColon afterKey off1
      (afterValue, off3) <- validateCValue afterColon d off2
      case Text.uncons afterValue of
        Just (',', afterComma) -> validateMembers afterComma (off3 + 1) (Just key)
        Just ('}', afterClose) -> Right (afterClose, off3 + 1)
        _ -> Left "V1.1: expected ',' or '}'"

-- | Array validation mirroring 'parseCArray'.
validateCArray :: Text.Text -> Int -> Int -> Either String (Text.Text, Int)
validateCArray input depth offset
  | depth + 1 > compactMaxDepth =
      Left "V1.1: nesting deeper than 128"
  | otherwise =
      case Text.uncons input of
        Just (']', after) -> Right (after, offset + 1)
        _ -> validateItems input offset
  where
    d = depth + 1
    validateItems rest off = do
      (afterValue, off1) <- validateCValue rest d off
      case Text.uncons afterValue of
        Just (',', afterComma) -> validateItems afterComma (off1 + 1)
        Just (']', afterClose) -> Right (afterClose, off1 + 1)
        _ -> Left "V1.1: expected ',' or ']'"

-- ------------------------------------------------------------ streaming projection
--
-- Per-link reachability projection without any per-link DOM. The validation
-- walk above runs first (same staged order as the DOM pipeline: size, then
-- parse, then schema), so the extraction walks below only ever run on
-- canonical input and their structural fallthroughs are unreachable. For
-- canonical input, identity bytes are verbatim document slices: canonical
-- rendering re-emits sorted keys, minimal escapes and raw scalars, so the
-- slice of an identity object IS its canonical identity text, exactly as
-- 'compactIdentityText' would render the equivalent DOM. The projector
-- captures only what reachability reads (manifest envelope, binding
-- identity/reference/kind fields, constructor identities, static-definition
-- identity/argument references); every other field is opaque payload that
-- the render splice re-reads from the retained owned copy. All fields are
-- strict and every projection is deeply forced before accumulation, so no
-- projection pins parse thunks: slices share only the retained owned copy,
-- which the pipeline drops after rendering.

-- | Byte-exact range of one validated canonical sub-value: the slice of the
-- retained owned copy spanning it. Slicing is one 'Text.take' per captured
-- range, so capture costs O(document) time with O(1) transient per range.
data ValRange = ValRange !Text.Text !Int deriving (Eq, Show)

-- | Slice the retained copy over a captured range.
rangeText :: ValRange -> Text.Text
rangeText (ValRange start len) = Text.take len start

-- | Binding reference captured at index time: the referenced identity bytes
-- plus the entity decision reachability needs. Non-object and
-- non-entity shapes are captured, never refused here: reachability reports
-- them in traversal order exactly as the DOM reach does.
data ProjRef
  = ProjRefBinding !Text.Text
  | ProjRefConstructor !Text.Text
  | ProjRefBadObject
  | ProjRefBadEntity
  deriving (Eq, Show)

-- | Binding kind reduced to the reachability decision at capture time.
data ProjKind
  = ProjStaticKind
  | ProjAddrKind
  | ProjOtherKind
  deriving (Eq, Show)

-- | One binding row: optional refs array plus kind. A missing or non-array
-- refs array is captured, never refused here: reachability accepts it for
-- 'addr' bindings and refuses it for all others, as the DOM reach does.
data ProjBinding = ProjBinding
  { pbRefs :: !(Maybe [ProjRef])
  , pbKind :: !ProjKind
  , pbFlush :: !Bool
  , pbDisplay :: !Bool
  , pbForwarded :: !Bool
  } deriving (Eq, Show)

-- | One static-definition argument: either a depended-upon static identity
-- or an ignored shape (non-object rows, missing/non-binding statics,
-- constructor-kind rows), matching 'staticArgCompact' case-for-case.
data ProjStaticArg
  = ProjStaticDep !Text.Text
  | ProjStaticIgnore
  deriving (Eq, Show)

-- | Top-level manifest @unit@ captured at projection time: absent
-- (the legacy synthetic shape), a string value (possibly empty or
-- bad-grammar), or a present non-string value. Reachability refuses
-- every shape except an exact agreement with the recorded entry unit
-- ('ProjUnitMissing' agrees only with the legacy default @main@),
-- exactly as 'rootsForCompact' reads the DOM field; capturing the
-- malformed shape here keeps it from looking like a missing field.
data ProjUnit
  = ProjUnitMissing
  | ProjUnitValue !Text.Text
  | ProjUnitMalformed
  deriving (Eq, Show)

-- | One link manifest projected for the reachability index: declaring
-- module, top-level manifest unit, per-binding identity plus
-- reachability shape in archive order, constructor identities, and
-- per-module static-definition tables folded last-wins exactly as
-- 'staticDefinitionsCompact' folds them.
data ProjectedLink = ProjectedLink
  { plModule :: !Text.Text
  , plUnit :: !ProjUnit
  , plBindings :: ![(Text.Text, ProjBinding)]
  , plConstructors :: ![Text.Text]
  , plStatics :: !(Map.Map Text.Text (Maybe [ProjStaticArg]))
  } deriving (Eq, Show)

-- | Project one owned link copy: validate canonicality first (same staged
-- order as the DOM pipeline), then extract the reachability projection.
projectCompactDocument :: String -> Text.Text -> Either String ProjectedLink
projectCompactDocument what input = do
  validateCDocument what input
  extractProjectedLink input

-- | Schema/index extraction over an already-validated owned copy, in
-- 'indexCompactLinks' row order (constructors before bindings). The
-- outcome is deferred by pipeline construction, never failed-fast here:
-- callers run 'validateCDocument' first (canonical-validation refusals
-- fail fast in archive order during the per-link pass) and sequence the
-- deferred outcome only after the global decoded-size and duplicate-path
-- stages, matching the legacy refusal phase and order. Schema row walks
-- and diagnostics are unchanged; only their reporting stage moves.
extractProjectedLink :: Text.Text -> Either String ProjectedLink
extractProjectedLink input = do
  (link, rest, off) <- extractManifest input 0
  unless (Text.null rest)
    (Left ("V1.1: trailing input at offset " ++ show off))
  pure link

-- | Advance past one validated value, capturing its exact range.
skipRange :: Text.Text -> Int -> Int -> Either String (ValRange, Text.Text, Int)
skipRange input offset depth = do
  (rest, off) <- validateCValue input depth offset
  pure (ValRange input (off - offset), rest, off)

-- | Capture a string scalar when the value is one, else advance past it.
stringOrAdvance :: Text.Text -> Int -> Int -> Either String (Maybe Text.Text, Text.Text, Int)
stringOrAdvance valueText valueOff depth = case Text.uncons valueText of
  Just ('"', after) -> do
    (decoded, rest, off) <- parseCText after (valueOff + 1)
    pure (Just decoded, rest, off)
  _ -> do
    (rest, off) <- validateCValue valueText depth valueOff
    pure (Nothing, rest, off)

-- | Capture a number lexeme when the value is one, else advance past it.
-- The fallback arm is unreachable: the number parser only returns 'CNum'.
numberOrAdvance :: Text.Text -> Int -> Int -> Either String (Maybe Text.Text, Text.Text, Int)
numberOrAdvance valueText valueOff depth
  | maybe False isDigit (fst <$> Text.uncons valueText) =
      case parseCNumber valueText valueOff of
        Right (CNum digits, rest, off) -> Right (Just digits, rest, off)
        Right (CNull, _, _) -> Left "V1.1: invalid number"
        Right (CBool _, _, _) -> Left "V1.1: invalid number"
        Right (CStr _, _, _) -> Left "V1.1: invalid number"
        Right (CArr _, _, _) -> Left "V1.1: invalid number"
        Right (CObj _, _, _) -> Left "V1.1: invalid number"
        Left why -> Left why
  | otherwise = do
      (rest, off) <- validateCValue valueText depth valueOff
      pure (Nothing, rest, off)

-- | Capture an array range when the value is one, else advance past it.
arrayRangeOrAdvance :: Text.Text -> Int -> Int -> Either String (Maybe ValRange, Text.Text, Int)
arrayRangeOrAdvance valueText valueOff depth = case Text.uncons valueText of
  Just ('[', _) -> do
    (captured, rest, off) <- skipRange valueText valueOff depth
    pure (Just captured, rest, off)
  _ -> do
    (rest, off) <- validateCValue valueText depth valueOff
    pure (Nothing, rest, off)

-- | Manifest field collection: validated values are navigated, never
-- re-validated for canonicality; schema checks run after the walk in the
-- same order 'indexCompactLinks' runs them.
data LinkCollect = LinkCollect
  { lcModule :: !(Maybe Text.Text)
  , lcUnit :: !ProjUnit
  , lcFormat :: !(Maybe Text.Text)
  , lcVersion :: !(Maybe Text.Text)
  , lcRtsAbi :: !(Maybe Text.Text)
  , lcBindings :: !(Maybe ValRange)
  , lcConstructors :: !(Maybe ValRange)
  , lcStatics :: !(Maybe ValRange)
  }

emptyCollect :: LinkCollect
emptyCollect =
  LinkCollect Nothing ProjUnitMissing Nothing Nothing Nothing Nothing Nothing Nothing

extractManifest :: Text.Text -> Int -> Either String (ProjectedLink, Text.Text, Int)
extractManifest input offset = case Text.uncons input of
  Just ('{', after) -> do
    (collect, rest, off) <-
      case Text.uncons after of
        Just ('}', closeRest) -> pure (emptyCollect, closeRest, offset + 2)
        _ -> manifestFields after (offset + 1) 0 emptyCollect
    link <- finishManifest collect
    pure (link, rest, off)
  _ -> Left "link manifest must be an object"

manifestFields :: Text.Text -> Int -> Int -> LinkCollect -> Either String (LinkCollect, Text.Text, Int)
manifestFields input offset depth collect = do
  (key, afterKey, off1) <- parseCKey input offset
  (afterColon, off2) <- expectCColon afterKey off1
  (collectNext, afterValue, off3) <- manifestField key collect afterColon off2 depth
  case Text.uncons afterValue of
    Just (',', afterComma) -> manifestFields afterComma (off3 + 1) depth collectNext
    Just ('}', afterClose) -> Right (collectNext, afterClose, off3 + 1)
    _ -> Left "V1.1: expected ',' or '}'"

manifestField :: Text.Text -> LinkCollect -> Text.Text -> Int -> Int
             -> Either String (LinkCollect, Text.Text, Int)
manifestField key collect valueText valueOff depth = case key of
  "module" -> do
    (found, rest, off) <- stringOrAdvance valueText valueOff depth
    pure (collect { lcModule = found }, rest, off)
  "unit" -> do
    (found, rest, off) <- stringOrAdvance valueText valueOff depth
    let captured = case found of
          Just text -> ProjUnitValue text
          Nothing -> ProjUnitMalformed
    pure (collect { lcUnit = captured }, rest, off)
  "format" -> do
    (found, rest, off) <- stringOrAdvance valueText valueOff depth
    pure (collect { lcFormat = found }, rest, off)
  "version" -> do
    (found, rest, off) <- numberOrAdvance valueText valueOff depth
    pure (collect { lcVersion = found }, rest, off)
  "rts_abi" -> do
    (found, rest, off) <- stringOrAdvance valueText valueOff depth
    pure (collect { lcRtsAbi = found }, rest, off)
  "bindings" -> do
    (found, rest, off) <- arrayRangeOrAdvance valueText valueOff depth
    pure (collect { lcBindings = found }, rest, off)
  "constructors" -> do
    (found, rest, off) <- arrayRangeOrAdvance valueText valueOff depth
    pure (collect { lcConstructors = found }, rest, off)
  "static_defs" -> do
    (found, rest, off) <- arrayRangeOrAdvance valueText valueOff depth
    pure (collect { lcStatics = found }, rest, off)
  _ -> do
    (rest, off) <- validateCValue valueText depth valueOff
    pure (collect, rest, off)

-- | Schema checks in 'indexCompactLinks' order, then row walks in
-- 'indexCompactLinks' order (constructors before bindings).
finishManifest :: LinkCollect -> Either String ProjectedLink
finishManifest collect = do
  name <- case lcModule collect of
    Just text | not (Text.null text) -> Right text
    _ -> Left "link manifest: missing module name"
  unless (lcFormat collect == Just (Text.pack linkFormat) && lcVersion collect == Just (Text.pack (show linkVersion)))
    (Left (Text.unpack name ++ ": expected " ++ linkFormat ++ " version " ++ show linkVersion))
  case lcRtsAbi collect of
    Just text | not (Text.null text) -> pure ()
    _ -> Left (Text.unpack name ++ ": missing RTS ABI")
  bindingsRange <- case lcBindings collect of
    Just range -> Right range
    Nothing -> Left (Text.unpack name ++ ": bindings must be an array")
  constructorsRange <- case lcConstructors collect of
    Just range -> Right range
    Nothing -> Left (Text.unpack name ++ ": constructors must be an array")
  constructors <- extractCtorRows name constructorsRange
  bindings <- extractBindingRows name bindingsRange
  statics <- case lcStatics collect of
    Just range -> extractStaticRows range
    Nothing -> Right Map.empty
  pure (ProjectedLink name (lcUnit collect) bindings constructors statics)

-- | Walk array elements in order with an index label, mirroring the
-- separator and bracket decisions of 'parseCArray'. The fallthrough is
-- unreachable: every call site walks a range already known to open with
-- '[', either recorded from a '[' start or checked by the caller.
arrayElements :: Text.Text -> Int -> Int
              -> (Int -> Text.Text -> Int -> Either String (a, Text.Text, Int))
              -> Either String ([a], Text.Text, Int)
arrayElements input offset startIndex walkRow = case Text.uncons input of
  Just ('[', after) -> case Text.uncons after of
    Just (']', closeRest) -> Right ([], closeRest, offset + 2)
    _ -> elements after (offset + 1) startIndex []
  _ -> Left "V1.1: expected an array"
  where
    elements rest off idx acc = do
      (item, afterItem, off1) <- walkRow idx rest off
      case Text.uncons afterItem of
        Just (',', afterComma) -> elements afterComma (off1 + 1) (idx + 1) (item : acc)
        Just (']', afterClose) -> Right (reverse (item : acc), afterClose, off1 + 1)
        _ -> Left "V1.1: expected ',' or ']'"

extractCtorRows :: Text.Text -> ValRange -> Either String [Text.Text]
extractCtorRows name range = do
  (rows, _, _) <- arrayElements (rangeText range) 0 0 (extractCtorRow name)
  pure rows

extractCtorRow :: Text.Text -> Int -> Text.Text -> Int -> Either String (Text.Text, Text.Text, Int)
extractCtorRow name idx rowText rowOff =
  let label = Text.unpack name ++ ": constructor " ++ show idx
  in case Text.uncons rowText of
    Just ('{', _) -> do
      (range, rest, off) <- skipRange rowText rowOff 2
      identity <- rowIdentity (rangeText range) 3
      case identity of
        Just key -> pure (key, rest, off)
        Nothing -> Left (label ++ ": identity must be a non-empty object")
    _ -> Left (label ++ ": constructor must be an object")

extractBindingRows :: Text.Text -> ValRange -> Either String [(Text.Text, ProjBinding)]
extractBindingRows name range = do
  let topOwner = name == "GHC.Internal.TopHandler"
      displayOwner = name == "GHC.Internal.Exception.Type"
  (rows, _, _) <- arrayElements (rangeText range) 0 0 (extractBindingRow topOwner displayOwner name)
  pure rows

extractBindingRow :: Bool -> Bool -> Text.Text -> Int -> Text.Text -> Int
                 -> Either String ((Text.Text, ProjBinding), Text.Text, Int)
extractBindingRow topOwner displayOwner name idx rowText rowOff =
  let label = Text.unpack name ++ ": binding " ++ show idx
  in case Text.uncons rowText of
    Just ('{', _) -> do
      (range, rest, off) <- skipRange rowText rowOff 2
      let slice = rangeText range
      identity <- rowIdentity slice 3
      case identity of
        Nothing -> Left (label ++ ": identity must be a non-empty object")
        Just key -> do
          refs <- extractRefs slice 3
          kindText <- lookupStringField slice 3 "kind"
          flush <- rowFlush topOwner name key
          display <- rowDisplay displayOwner name key
          forwarded <- hasField slice 3 "forwarded"
          pure ((key, ProjBinding refs (kindOf kindText) flush display forwarded), rest, off)
    _ -> Left (label ++ ": binding must be an object")

-- | Named-root candidate shape for one binding: the declaring module is
-- the owning module and the identity object names the unnumbered root.
rowNamedRoot :: Bool -> Text.Text -> Text.Text -> Text.Text -> Either String Bool
rowNamedRoot ownerFlag name wantedName idSlice
  | not ownerFlag = pure False
  | otherwise = do
      idModule <- lookupStringField idSlice 4 "module"
      idName <- lookupStringField idSlice 4 "name"
      ordPresent <- hasField idSlice 4 "ord"
      pure (idModule == Just name && idName == Just wantedName && not ordPresent)

-- | Flush-candidate shape: the TopHandler module's unnumbered flushStdHandles.
rowFlush :: Bool -> Text.Text -> Text.Text -> Either String Bool
rowFlush flag name idSlice = rowNamedRoot flag name "flushStdHandles" idSlice

-- | Display-candidate shape: the Exception.Type module's unnumbered
-- displayExceptionWithInfo root, mirroring 'rowFlush'.
rowDisplay :: Bool -> Text.Text -> Text.Text -> Either String Bool
rowDisplay flag name idSlice = rowNamedRoot flag name "displayExceptionWithInfo" idSlice

-- | Reduce a decoded kind scalar to the reachability decision.
kindOf :: Maybe Text.Text -> ProjKind
kindOf (Just text)
  | text == "static" = ProjStaticKind
  | text == "addr" = ProjAddrKind
  | otherwise = ProjOtherKind
kindOf Nothing = ProjOtherKind

extractRefs :: Text.Text -> Int -> Either String (Maybe [ProjRef])
extractRefs slice depth = do
  found <- lookupFieldRange slice depth "refs"
  case found of
    Just range | isArrayRange (rangeText range) -> do
      (refs, _, _) <- arrayElements (rangeText range) 0 (depth + 1) walkRef
      pure (Just refs)
    _ -> pure Nothing
  where
    isArrayRange text = case Text.uncons text of
      Just ('[', _) -> True
      _ -> False

walkRef :: Int -> Text.Text -> Int -> Either String (ProjRef, Text.Text, Int)
walkRef _ elemText elemOff = case Text.uncons elemText of
  Just ('{', _) -> do
    (range, rest, off) <- skipRange elemText elemOff 5
    entity <- lookupStringField (rangeText range) 6 "entity"
    pure (case entity of
      Just name | name == "binding" -> ProjRefBinding (rangeText range)
      Just name | name == "constructor" -> ProjRefConstructor (rangeText range)
      _ -> ProjRefBadEntity, rest, off)
  _ -> do
    (rest, off) <- validateCValue elemText 5 elemOff
    pure (ProjRefBadObject, rest, off)

extractStaticRows :: ValRange -> Either String (Map.Map Text.Text (Maybe [ProjStaticArg]))
extractStaticRows range = do
  (rows, _, _) <- arrayElements (rangeText range) 0 0 extractStaticRow
  pure (insertAll Map.empty rows)
  where
    -- Total: explicit strict recursion over rows (no bare 'foldl'').
    insertAll !acc [] = acc
    insertAll !acc (row : rest) = insertAll (insertRow acc row) rest
    insertRow acc (Just key, args) = Map.insert key args acc
    insertRow acc (Nothing, _) = acc

extractStaticRow :: Int -> Text.Text -> Int
                 -> Either String ((Maybe Text.Text, Maybe [ProjStaticArg]), Text.Text, Int)
extractStaticRow _ rowText rowOff = case Text.uncons rowText of
  Just ('{', _) -> do
    (range, rest, off) <- skipRange rowText rowOff 2
    let slice = rangeText range
    identity <- rowIdentity slice 3
    args <- extractStaticArgs slice 3
    pure ((identity, args), rest, off)
  _ -> do
    (rest, off) <- validateCValue rowText 2 rowOff
    pure ((Nothing, Nothing), rest, off)

extractStaticArgs :: Text.Text -> Int -> Either String (Maybe [ProjStaticArg])
extractStaticArgs slice depth = do
  found <- lookupFieldRange slice depth "args"
  case found of
    Just range | isArrayRange (rangeText range) -> do
      (args, _, _) <- arrayElements (rangeText range) 0 (depth + 1) walkStaticArg
      pure (Just args)
    _ -> pure Nothing
  where
    isArrayRange text = case Text.uncons text of
      Just ('[', _) -> True
      _ -> False

walkStaticArg :: Int -> Text.Text -> Int -> Either String (ProjStaticArg, Text.Text, Int)
walkStaticArg _ argText argOff = case Text.uncons argText of
  Just ('{', _) -> do
    (range, rest, off) <- skipRange argText argOff 4
    let slice = rangeText range
    staticFound <- lookupFieldRange slice 5 "static"
    kindText <- lookupStringField slice 5 "kind"
    let isCtorKind = kindText == Just "constructor"
    case staticFound of
      Just staticRange | objectNonEmpty (rangeText staticRange) && not isCtorKind -> do
        entity <- lookupStringField (rangeText staticRange) 6 "entity"
        pure (if entity == Just "binding"
          then ProjStaticDep (rangeText staticRange)
          else ProjStaticIgnore, rest, off)
      _ -> pure (ProjStaticIgnore, rest, off)
  _ -> do
    (rest, off) <- validateCValue argText 4 argOff
    pure (ProjStaticIgnore, rest, off)

-- | Identity slice of one validated object range, or Nothing for non-object
-- rows and missing/non-object/empty ids. Callers map Nothing to their own
-- outcome: refusal for binding and constructor rows, silent keep for
-- static-definition rows.
rowIdentity :: Text.Text -> Int -> Either String (Maybe Text.Text)
rowIdentity rowText depth = do
  found <- lookupFieldRange rowText depth "id"
  case found of
    Just range | objectNonEmpty (rangeText range) -> pure (Just (rangeText range))
    _ -> pure Nothing

-- | A validated object holds at least one member exactly when the character
-- after '{' is not '}'.
objectNonEmpty :: Text.Text -> Bool
objectNonEmpty slice = case Text.uncons slice of
  Just ('{', after) -> case Text.uncons after of
    Just ('}', _) -> False
    _ -> True
  _ -> False

-- | Decoded string value of one named field of a validated object slice, or
-- Nothing when the field is missing or not a string.
lookupStringField :: Text.Text -> Int -> Text.Text -> Either String (Maybe Text.Text)
lookupStringField rowText depth wanted = do
  found <- lookupFieldRange rowText depth wanted
  case found of
    Just range -> case Text.uncons (rangeText range) of
      Just ('"', after) -> do
        (decoded, _, _) <- parseCText after 1
        pure (Just decoded)
      _ -> pure Nothing
    Nothing -> pure Nothing

-- | Whether one named field is present on a validated object slice.
hasField :: Text.Text -> Int -> Text.Text -> Either String Bool
hasField rowText depth wanted = do
  found <- lookupFieldRange rowText depth wanted
  pure (maybe False (const True) found)

-- | Range of one named field of a validated object slice, or Nothing when
-- absent. Runs only on canonical input; structural fallthroughs are
-- unreachable because the validation walk runs first.
lookupFieldRange :: Text.Text -> Int -> Text.Text -> Either String (Maybe ValRange)
lookupFieldRange rowText depth wanted = case Text.uncons rowText of
  Just ('{', after) -> fields after 1
  _ -> pure Nothing
  where
    fields rest off = case Text.uncons rest of
      Just ('}', _) -> pure Nothing
      _ -> do
        (key, afterKey, off1) <- parseCKey rest off
        (afterColon, off2) <- expectCColon afterKey off1
        if key == wanted
          then do
            (range, _, _) <- skipRange afterColon off2 (depth + 1)
            pure (Just range)
          else do
            (_, restNext, off3) <- skipRange afterColon off2 (depth + 1)
            case Text.uncons restNext of
              Just (',', afterComma) -> fields afterComma (off3 + 1)
              Just ('}', _) -> pure Nothing
              _ -> Left "V1.1: expected ',' or '}'"

-- ------------------------------------------------------------ projected reachability
--
-- The same graph decisions, traversal order and diagnostics as
-- 'analyzeCompactLinks' over the same index data, narrowed to the projected
-- shapes. Manifest, binding, constructor and static tables carry only what
-- reachability reads; identity keys stay canonical slices of the retained
-- owned copies (which outlive the index by pipeline construction) and are
-- unpacked to detached Strings exactly once, on escape.

-- | Projected index tables: binding identity to declaring module plus
-- reachability shape, constructor identities, and per-module
-- static-definition tables folded last-wins.
type ProjBindings = Map.Map Text.Text (Text.Text, ProjBinding)
type ProjStatDefs = Map.Map Text.Text (Map.Map Text.Text (Maybe [ProjStaticArg]))

-- | Best-effort declaring-module peek over an already-validated owned
-- copy. Consulted only on the deferred-refusal arm (never on the hot
-- path): 'Just' a non-empty module name when the copy carries a string
-- one, 'Nothing' otherwise (missing, empty, or non-string module, or a
-- non-object document). Every 'Nothing' case already carries the legacy
-- stage diagnostic in the stored schema outcome, so callers fall back to
-- it unchanged.
projectedLinkModule :: Text.Text -> Maybe Text.Text
projectedLinkModule copy = case lookupStringField copy 0 "module" of
  Right (Just name) | not (Text.null name) -> Just name
  _ -> Nothing

-- | Fold deferred per-link outcomes in archive order, refusing exactly as
-- 'indexLinks' does: per link, the stored schema outcome is sequenced
-- first and only a schema-clean link is indexed, so an earlier link's
-- duplicate manifest or duplicate binding refusal wins over a later
-- link's schema refusal. One legacy precedence subtlety is preserved:
-- 'indexLinks' reports a duplicate manifest before the same link's own
-- schema checks, so on the deferred-refusal arm the owned copy is peeked
-- for its declaring module and a duplicate module reports the manifest
-- refusal instead of the stored schema diagnostic.
indexDeferredLinks :: [(Text.Text, Either String ProjectedLink)]
                   -> Either String (ProjBindings, Set.Set Text.Text, ProjStatDefs,
                                     Map.Map Text.Text ProjUnit)
indexDeferredLinks [] = Left "program contains no link manifests"
indexDeferredLinks items =
  foldM add (Map.empty, Set.empty, Map.empty, Map.empty) items
  where
    add (!bindings, !constructors, !statics, !units) (copy, outcome) = case outcome of
      Left schemaErr -> case projectedLinkModule copy of
        Just name | Map.member name statics ->
          Left ("duplicate manifest for module " ++ Text.unpack name)
        _ -> Left schemaErr
      Right link -> do
        let name = plModule link
        if Map.member name statics
          then Left ("duplicate manifest for module " ++ Text.unpack name)
          else pure ()
        bindingsNext <- foldM (addBinding name) bindings (plBindings link)
        let constructorsNext = insertAll constructors (plConstructors link)
        pure ( bindingsNext, constructorsNext
             , Map.insert name (plStatics link) statics
             , Map.insert name (plUnit link) units )

    addBinding name acc (key, binding) =
      if Map.member key acc
        then Left (Text.unpack name ++ ": duplicate binding identity " ++ Text.unpack key)
        else Right (Map.insert key (name, binding) acc)
    -- Total: explicit strict recursion over keys (no bare 'foldl'').
    insertAll !acc [] = acc
    insertAll !acc (key : rest) = insertAll (Set.insert key acc) rest

-- | Entry record plus deferred per-link outcomes in archive order. Roots,
-- traversal and diagnostics mirror 'rootsForCompact' and 'reachCompact'
-- line-for-line; only the schema/index interleaving above differs from a
-- pre-sequenced list, matching the legacy refusal phase and order.
analyzeProjectedDeferred :: CompactValue -> [(Text.Text, Either String ProjectedLink)]
                         -> Either String CompactReach
analyzeProjectedDeferred entry items = do
  (declaring, entryKey, entryUnit) <- compactEntryRoot entry
  (bindings, constructors, statics, units) <- indexDeferredLinks items
  roots <- rootsForProjected declaring entryUnit entryKey units bindings
  let forwarded = Set.fromList [owner | (_, (owner, binding)) <- Map.toList bindings
                                      , pbForwarded binding]
      byModule = Map.fromListWith (++)
                   [(owner, [key]) | (key, (owner, _)) <- Map.toList bindings]
      staticByModule = Map.map Map.keys statics
      -- Note [Class-bound forwarding evidence]: see
      -- 'MetadataReachability'. Every forwarded module is seeded once
      -- (reachable or not, never re-expanded per row) and every static
      -- row key of every forwarded module is kept.
      seeds = [k | m <- Set.toList forwarded
                 , k <- Map.findWithDefault [] m byModule]
  reached0 <- reachProjected (Set.toList roots ++ seeds) bindings constructors statics
  let reached = Set.union reached0
        (Set.fromList [k | m <- Set.toList forwarded
                         , k <- Map.findWithDefault [] m staticByModule])
      !forcedRoots = forceKeyList (Set.toAscList roots)
      !forcedReached = forceKeyList (Set.toAscList reached)
  pure (CompactReach forcedRoots forcedReached)

-- | Entry record plus projected links in archive order, via the same
-- archive-order schema/index interleaving: every supplied link is
-- schema-clean, so the owned copies paired here are never consulted.
analyzeProjectedLinks :: CompactValue -> [ProjectedLink] -> Either String CompactReach
analyzeProjectedLinks entry links =
  analyzeProjectedDeferred entry [(Text.empty, Right link) | link <- links]

rootsForProjected :: Text.Text -> Text.Text -> Text.Text
                  -> Map.Map Text.Text ProjUnit -> ProjBindings
                  -> Either String (Set.Set Text.Text)
rootsForProjected declaring entryUnit entryKey units bindings = do
  case Map.lookup entryKey bindings of
    Nothing -> Left "recorded entry root is absent from the link manifests"
    Just (owner, _)
      | owner /= declaring ->
          Left "recorded entry root is not declared by entry.json's declaring module"
      | otherwise -> Right ()
  -- Exact recorded identity unit vs declaring manifest projection,
  -- mirroring 'rootsForCompact' in the same canonical order (after
  -- the entry-root lookup, before flush/display ambiguity): a
  -- present string must equal the (strict-grammar) entry unit, a
  -- malformed present unit never agrees, a missing manifest unit is
  -- the legacy shape agreeing only with "main", and an absent
  -- declaring projection never silently passes.
  let unitMismatch =
        "entry.json: recorded entry unit does not agree with declaring manifest unit"
  case Map.lookup declaring units of
    Nothing -> Left unitMismatch
    Just ProjUnitMissing
      | entryUnit == "main" -> pure ()
      | otherwise -> Left unitMismatch
    Just (ProjUnitValue manifestUnit)
      | not (Text.null manifestUnit) && manifestUnit == entryUnit -> pure ()
      | otherwise -> Left unitMismatch
    Just ProjUnitMalformed -> Left unitMismatch
  let flushes = [key | (key, (owner, binding)) <- Map.toList bindings
                    , owner == "GHC.Internal.TopHandler"
                    , pbFlush binding]
      displays = [key | (key, (owner, binding)) <- Map.toList bindings
                     , owner == "GHC.Internal.Exception.Type"
                     , pbDisplay binding]
  case flushes of
    _ : _ : _ -> Left "ambiguous GHC.Internal.TopHandler.flushStdHandles root"
    _ -> case displays of
           _ : _ : _ ->
             Left "ambiguous GHC.Internal.Exception.Type.displayExceptionWithInfo root"
           _ -> Right (Set.fromList (entryKey : flushes ++ displays))

-- | The initial pending list carries roots plus the one-time forwarded
-- seeds; the traversal itself never expands a module per visited row.
reachProjected :: [Text.Text] -> ProjBindings -> Set.Set Text.Text -> ProjStatDefs
               -> Either String (Set.Set Text.Text)
reachProjected pending0 bindings constructors definitions =
  go Set.empty pending0
  where
    go !reached [] = Right reached
    go !reached (key : pending)
      | Set.member key reached = go reached pending
      | otherwise = case Map.lookup key bindings of
          Nothing -> Left ("reachable binding is missing: " ++ Text.unpack key)
          Just (owner, binding) -> do
            refs <- case pbRefs binding of
              Just values -> Right values
              Nothing | pbKind binding == ProjAddrKind -> Right []
                      | otherwise -> Left ("reachable binding " ++ Text.unpack key ++ " has no refs array")
            work <- foldM (referenceCompact key) pending refs
            workNext <- if pbKind binding == ProjStaticKind
              then staticEdgesCompact key owner work
              else Right work
            go (Set.insert key reached) workNext

    referenceCompact key work ref = case ref of
      ProjRefBinding dep -> Right (dep : work)
      ProjRefConstructor con ->
        if Set.member con constructors
          then Right work
          else Left ("reachable binding " ++ Text.unpack key ++ " names a missing constructor")
      ProjRefBadEntity ->
        Left ("reachable binding " ++ Text.unpack key ++ " has an unsupported reference identity")
      ProjRefBadObject ->
        Left ("binding " ++ Text.unpack key ++ " has a non-object reference")

    staticEdgesCompact key owner work = do
      argsOpt <- case Map.lookup owner definitions >>= Map.lookup key of
        Nothing -> Left ("reachable static binding " ++ Text.unpack key ++ " has no static definition")
        Just value -> Right value
      args <- case argsOpt of
        Just values -> Right values
        Nothing -> Left ("static definition " ++ Text.unpack key ++ " has no args array")
      foldM (staticArgCompact key) work args

    staticArgCompact _key work arg = case arg of
      ProjStaticDep dep -> Right (dep : work)
      ProjStaticIgnore -> Right work

-- | Deeply evaluate a projected link, including every captured slice head,
-- so stage boundaries never retain projection thunks that close over larger
-- texts. Identity slices themselves share the retained owned copy by
-- design; everything else is strict data.
forceProjectedLink :: ProjectedLink -> ()
forceProjectedLink (ProjectedLink name unit bindings constructors statics) =
  forceText name `seq` forceUnit unit `seq` forceBindings bindings `seq`
    forceTexts constructors `seq` forceStatics statics
  where
    forceUnit ProjUnitMissing = ()
    forceUnit (ProjUnitValue text) = forceText text
    forceUnit ProjUnitMalformed = ()
    forceBindings [] = ()
    forceBindings ((key, binding) : rest) =
      forceText key `seq` forceBinding binding `seq` forceBindings rest
    forceBinding (ProjBinding refs kind flush display forwarded) =
      forceRefs refs `seq` kind `seq` flush `seq` display `seq` forwarded `seq` ()
    forceRefs Nothing = ()
    forceRefs (Just values) = forceRefList values
    forceRefList [] = ()
    forceRefList (ref : rest) = forceRef ref `seq` forceRefList rest
    forceRef (ProjRefBinding key) = forceText key
    forceRef (ProjRefConstructor key) = forceText key
    forceRef ProjRefBadObject = ()
    forceRef ProjRefBadEntity = ()
    forceTexts [] = ()
    forceTexts (text : rest) = forceText text `seq` forceTexts rest
    forceStatics table = Map.foldlWithKey' forceDef () table
    forceDef () key args = forceText key `seq` forceArgs args
    forceArgs Nothing = ()
    forceArgs (Just values) = forceArgList values
    forceArgList [] = ()
    forceArgList (arg : rest) = forceArg arg `seq` forceArgList rest
    forceArg (ProjStaticDep key) = forceText key
    forceArg ProjStaticIgnore = ()

-- | Touch every character so a retained slice never pins a larger decoded
-- buffer through an unevaluated thunk.
forceText :: Text.Text -> ()
forceText input = go input
  where
    -- Total: explicit strict tail recursion over characters (no bare 'foldl'').
    go rest = case Text.uncons rest of
      Nothing -> ()
      Just (c, after) -> c `seq` go after

-- | Logical size of one projection: captured identity and module bytes.
-- A byte-size account for the per-link diagnostic line, never a residency
-- or peak measurement: parsing and the projection itself allocate beyond
-- it, and only the RTS decides what is live.
projectedLinkBytes :: ProjectedLink -> Integer
projectedLinkBytes (ProjectedLink name unit bindings constructors statics) =
  toInteger (Text.length name)
    + unitBytes unit
    + sum (map bindingBytes bindings)
    + sum (map (toInteger . Text.length) constructors)
    + Map.foldlWithKey' defBytes 0 statics
  where
    unitBytes ProjUnitMissing = 0
    unitBytes (ProjUnitValue text) = toInteger (Text.length text)
    unitBytes ProjUnitMalformed = 0
    bindingBytes (key, binding) =
      toInteger (Text.length key) + refsBytes binding
    refsBytes binding = case pbRefs binding of
      Nothing -> 0
      Just refs -> sum (map refBytes refs)
    refBytes (ProjRefBinding key) = toInteger (Text.length key)
    refBytes (ProjRefConstructor key) = toInteger (Text.length key)
    refBytes _ = 0
    defBytes total key args =
      total + toInteger (Text.length key) + argsBytes args
    argsBytes Nothing = 0
    argsBytes (Just values) = sum (map argBytes values)
    argBytes (ProjStaticDep key) = toInteger (Text.length key)
    argBytes ProjStaticIgnore = 0

-- ------------------------------------------------------------ streaming splice render
--
-- Filter-and-render without any per-link DOM. The owned copy was validated
-- during index projection, so this walk only ever runs on canonical input
-- and its structural fallthroughs are unreachable. Splicing copies the kept
-- rows' verbatim bytes and drops removed array elements: removing elements
-- from a canonical document preserves canonical form, so the spliced bytes
-- are byte-identical to rendering the filtered DOM, and the accumulated
-- width equals 'compactCanonicalSize' of that filtered document. Per-link
-- counts follow 'oneCompactLink' exactly (modules, original/kept bindings,
-- original/kept static rows; non-array static_defs stay untouched with zero
-- counts). The validation recursion is bounded by the nesting depth, but
-- the pass is not O(nesting depth) transient: each row array holds one
-- entry per row (kept or dropped) for the walk's duration, kept rows each
-- hold a builder, and the output builder grows with the kept output. The
-- legacy renderer builds the same output builder; the row-entry lists are
-- the streaming pass's own shape, stated here, not a proven bound.

-- | Render one filtered link manifest to its exact canonical plan bytes,
-- returning the filtered inner-document size alongside, exactly as the
-- legacy staged renderer reports the inner canonical size.
renderSplicedLink :: Set.Set String -> String -> Text.Text
                  -> Either String (BS.ByteString, Integer, PruneCounts)
renderSplicedLink keys path text = do
  (inner, innerLen, counts) <- spliceLinkDocument keys text
  unless (innerLen <= compactLinkCap) (Left "filtered canonical link exceeds 32 MiB")
  let innerStrict = LazyText.toStrict (Builder.toLazyText inner)
  pure (wrapLinkPayload innerStrict path, innerLen, counts)

-- | Byte width of verbatim canonical bytes: every encoded character
-- contributes its UTF-8 width. Canonical slices contain no raw controls
-- and no lone surrogates, so the only failure arm is unreachable.
sliceWidth :: Text.Text -> Either String Integer
sliceWidth input = go (Right 0) input
  where
    -- Total: explicit strict tail recursion over characters (no bare 'foldl'').
    go !acc rest = case Text.uncons rest of
      Nothing -> acc
      Just (c, after) -> go (step acc c) after
    step (Left problem) _ = Left problem
    step (Right total) char = (+ total) <$> utf8Width char

-- | Splice one validated link document: top-level dispatch with per-row
-- keep/drop inside the bindings and static_defs arrays.
spliceLinkDocument :: Set.Set String -> Text.Text
                   -> Either String (Builder.Builder, Integer, PruneCounts)
spliceLinkDocument keys input = case Text.uncons input of
  Just ('{', after) -> do
    (pieces, sawBindings, counts, rest, off) <-
      spliceTopFields keys after 1 [] False (0, 0, 0, 0)
    unless sawBindings (Left "indexed link has no bindings array")
    unless (Text.null rest)
      (Left ("V1.1: trailing input at offset " ++ show off))
    let (origB, keptB, origS, keptS) = counts
        emitted = [piece | (piece, _) <- pieces]
        widths = [width | (_, width) <- pieces]
        inner = Builder.fromText "{"
          <> mconcat (intersperse (Builder.fromText ",") emitted)
          <> Builder.fromText "}"
        innerLen = 2 + sum widths + max 0 (toInteger (length pieces) - 1)
    pure (inner, innerLen, PruneCounts 1 origB keptB origS keptS)
  _ -> Left "indexed link is not an object"

-- | Walk top-level fields, emitting key plus spliced value for each and
-- remembering whether the bindings array was present.
spliceTopFields :: Set.Set String -> Text.Text -> Int
                -> [(Builder.Builder, Integer)] -> Bool
                -> (Integer, Integer, Integer, Integer)
                -> Either String ([(Builder.Builder, Integer)], Bool,
                                  (Integer, Integer, Integer, Integer), Text.Text, Int)
spliceTopFields keys input offset pieces sawBindings (origB, keptB, origS, keptS) =
  case Text.uncons input of
    Just ('}', after) ->
      pure (reverse pieces, sawBindings, (origB, keptB, origS, keptS), after, offset + 1)
    _ -> do
      (key, afterKey, off1) <- parseCKey input offset
      let keySlice = Text.take (off1 - offset) input
      keyWidth <- sliceWidth keySlice
      (afterColon, off2) <- expectCColon afterKey off1
      (valueBuilder, valueWidth, fieldCounts, sawThis, afterValue, off3) <-
        spliceFieldValue keys key afterColon off2
      let (fieldOrigB, fieldKeptB, fieldOrigS, fieldKeptS) = fieldCounts
          piece = (Builder.fromText keySlice <> Builder.fromText ":" <> valueBuilder,
                   1 + keyWidth + valueWidth)
          countsNext = (origB + fieldOrigB, keptB + fieldKeptB, origS + fieldOrigS, keptS + fieldKeptS)
      case Text.uncons afterValue of
        Just (',', afterComma) ->
          spliceTopFields keys afterComma (off3 + 1) (piece : pieces)
            (sawBindings || sawThis) countsNext
        Just ('}', afterClose) ->
          pure (reverse (piece : pieces), sawBindings || sawThis, countsNext, afterClose, off3 + 1)
        _ -> Left "V1.1: expected ',' or '}'"

-- | Splice one field value: row filtering inside the two row arrays,
-- verbatim emission everywhere else. The Bool reports the bindings array.
spliceFieldValue :: Set.Set String -> Text.Text -> Text.Text -> Int
                 -> Either String (Builder.Builder, Integer,
                                   (Integer, Integer, Integer, Integer), Bool, Text.Text, Int)
spliceFieldValue keys key valueText valueOff
  | key == "bindings" = case Text.uncons valueText of
      Just ('[', _) -> do
        (builder, width, orig, kept, rest, off) <-
          spliceRowArray (decideBindingRow keys) valueText valueOff
        pure (builder, width, (orig, kept, 0, 0), True, rest, off)
      _ -> Left "indexed link has no bindings array"
  | key == "static_defs" = case Text.uncons valueText of
      Just ('[', _) -> do
        (builder, width, orig, kept, rest, off) <-
          spliceRowArray (decideStaticRow keys) valueText valueOff
        pure (builder, width, (0, 0, orig, kept), False, rest, off)
      _ -> do
        (range, rest, off) <- skipRange valueText valueOff 1
        let slice = rangeText range
        width <- sliceWidth slice
        pure (Builder.fromText slice, width, (0, 0, 0, 0), False, rest, off)
  | otherwise = do
      (range, rest, off) <- skipRange valueText valueOff 1
      let slice = rangeText range
      width <- sliceWidth slice
      pure (Builder.fromText slice, width, (0, 0, 0, 0), False, rest, off)

-- | Splice one row array: walk every row for exact original/kept counts,
-- emit only the kept rows' verbatim bytes with canonical separators.
spliceRowArray :: (Text.Text -> Either String Bool) -> Text.Text -> Int
               -> Either String (Builder.Builder, Integer, Integer, Integer, Text.Text, Int)
spliceRowArray decide arrText arrOff = do
  (rows, rest, off) <- arrayElements arrText arrOff 0 (spliceOneRow decide)
  let keptPieces = [(rowBuilder, rowWidth) | Just (rowBuilder, rowWidth) <- rows]
      orig = toInteger (length rows)
      kept = toInteger (length keptPieces)
      builder = Builder.fromText "["
        <> mconcat (intersperse (Builder.fromText ",") (map fst keptPieces))
        <> Builder.fromText "]"
      width = 2 + sum (map snd keptPieces) + max 0 (kept - 1)
  pure (builder, width, orig, kept, rest, off)

spliceOneRow :: (Text.Text -> Either String Bool) -> Int -> Text.Text -> Int
             -> Either String (Maybe (Builder.Builder, Integer), Text.Text, Int)
spliceOneRow decide _ rowText rowOff = do
  (range, rest, off) <- skipRange rowText rowOff 2
  let slice = rangeText range
  keep <- decide slice
  if keep
    then do
      width <- sliceWidth slice
      pure (Just (Builder.fromText slice, width), rest, off)
    else pure (Nothing, rest, off)

-- | Binding rows keep exactly the reachable identities; unkeyable rows
-- refuse exactly as the DOM filter does.
decideBindingRow :: Set.Set String -> Text.Text -> Either String Bool
decideBindingRow keys slice = do
  identity <- rowIdentity slice 3
  case identity of
    Nothing -> Left "indexed binding has no non-empty identity object"
    Just keyText -> pure (Set.member (Text.unpack keyText) keys)

-- | Static rows keep reachable identities and all unkeyable shapes,
-- matching 'keepCompactStaticRow' case-for-case.
decideStaticRow :: Set.Set String -> Text.Text -> Either String Bool
decideStaticRow keys slice = do
  identity <- rowIdentity slice 3
  case identity of
    Nothing -> pure True
    Just keyText -> pure (Set.member (Text.unpack keyText) keys)
