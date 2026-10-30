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
  , parseCompactDocument
  , compactCanonicalSize
  , renderCompactCanonical
  , renderCompactLazy
  , analyzeCompactLinks
  , compactReachableKeys
  , filterCompactLinks
  , renderCompactLink
  ) where

import Control.Monad (filterM, foldM, unless)
import Data.Char (chr, isDigit, ord)
import Data.List (intersperse, sort, sortBy)
import qualified Data.List (foldl')
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder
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
       else if width > 1 && Text.head digits == '0'
         then Left "V1.1: leading zero"
         else case Text.uncons rest of
           Just ('.', _) -> Left "V1.1: fraction or exponent"
           Just ('e', _) -> Left "V1.1: fraction or exponent"
           Just ('E', _) -> Left "V1.1: fraction or exponent"
           _ | width > 10 -> Left "V1.1: number out of range"
             | otherwise ->
                 let value = Text.foldl' step 0 digits
                 in if value >= 2 ^ (31 :: Integer)
                      then Left "V1.1: number out of range"
                      else Right (CNum digits, rest, offset + width)
  where
    step total digit = total * 10 + toInteger (ord digit - ord '0')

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
    hexDigit n = "0123456789abcdef" !! n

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
  (declaring, entryKey) <- compactEntryRoot entry
  (manifests, bindings, constructors) <- indexCompactLinks links
  roots <- rootsForCompact declaring entryKey bindings
  reached <- reachCompact roots bindings constructors (staticDefinitionsCompact manifests)
  let !forcedRoots = forceKeyList (Set.toAscList roots)
      !forcedReached = forceKeyList (Set.toAscList reached)
  pure (CompactReach forcedRoots forcedReached)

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

compactEntryRoot :: CompactValue -> Either String (Text.Text, Text.Text)
compactEntryRoot entry = do
  fields <- cObject "entry.json" entry
  if sort (map fst fields) /= ["declaring_module", "entry", "io", "schema"]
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
  let wanted = CObj [("entity", CStr "binding"), ("module", CStr ":Main")
                   , ("name", CStr "main"), ("ns", CStr "v"), ("unit", CStr "main")]
  key <- compactIdentityKey "entry root" (lookup "entry" fields)
  if key /= compactIdentityText wanted
    then Left "entry.json: only the recorded unnumbered :Main.main root is supported"
    else pure (declaring, key)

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
      if lookup "format" fields /= Just (CStr "ghc-jvm-link")
          || lookup "version" fields /= Just (CNum "2")
        then Left (Text.unpack name ++ ": expected ghc-jvm-link version 2")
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

rootsForCompact :: Text.Text -> Text.Text -> CBindings -> Either String (Set.Set Text.Text)
rootsForCompact declaring entryKey bindings = do
  case Map.lookup entryKey bindings of
    Nothing -> Left "recorded entry root is absent from the link manifests"
    Just (owner, _)
      | owner /= declaring ->
          Left "recorded entry root is not declared by entry.json's declaring module"
      | otherwise -> Right ()
  let flushes = [key | (key, (owner, fields)) <- Map.toList bindings
                    , owner == "GHC.Internal.TopHandler"
                    , Just (CObj ident) <- [lookup "id" fields]
                    , lookup "module" ident == Just (CStr owner)
                    , lookup "name" ident == Just (CStr "flushStdHandles")
                    , lookup "ord" ident == Nothing]
  case flushes of
    [] -> Right (Set.singleton entryKey)
    [key] -> Right (Set.fromList [entryKey, key])
    _ -> Left "ambiguous GHC.Internal.TopHandler.flushStdHandles root"

-- | Defining-module, last valid matching definition wins. Invalid/unkeyable
-- rows and non-array static_defs remain opaque, as in the Python oracle.
staticDefinitionsCompact :: CLinkTable -> CDefinitions
staticDefinitionsCompact = Map.map definitions
  where
    definitions fields = case lookup "static_defs" fields of
      Just (CArr rows) -> Data.List.foldl' add Map.empty rows
      _ -> Map.empty
    add defs (CObj rowFields) =
      case compactIdentityKey "static definition" (lookup "id" rowFields) of
        Right key -> Map.insert key rowFields defs
        Left _ -> defs
    add defs _ = defs

reachCompact :: Set.Set Text.Text -> CBindings -> Set.Set Text.Text -> CDefinitions
           -> Either String (Set.Set Text.Text)
reachCompact roots bindings constructors definitions = go Set.empty (Set.toList roots)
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
    referenceCompact key _ _ = Left ("binding " ++ Text.unpack key ++ " has a non-object reference")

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
    staticArgCompact _ work _ = Right work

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

countCompact :: [a] -> Integer
countCompact = Data.List.foldl' (\ !n _ -> n + 1) 0

oneCompactLink :: Set.Set Text.Text -> ([CompactValue], PruneCounts) -> CompactValue
               -> Either String ([CompactValue], PruneCounts)
oneCompactLink keys (done, totals) (CObj fields) = do
  rows <- case lookup "bindings" fields of
    Just (CArr values) -> Right values
    _ -> Left "indexed link has no bindings array"
  kept <- filterM (keepCompactBinding keys) rows
  let (beforeStatic, afterStatic, staticValue) = case lookup "static_defs" fields of
        Just (CArr values) ->
          let filtered = filter (keepCompactStaticRow keys) values
          in (countCompact values, countCompact filtered, Just (CArr filtered))
        -- Non-arrays, including a completely absent field, stay untouched.
        value -> (0, 0, value)
      replace ("bindings", _) = ("bindings", CArr kept)
      replace ("static_defs", old) =
        ("static_defs", maybe old id staticValue)
      replace other = other
      counts = PruneCounts 1 (countCompact rows) (countCompact kept) beforeStatic afterStatic
      !totals' = addCounts totals counts
  pure (CObj (map replace fields) : done, totals')
oneCompactLink _ _ _ = Left "indexed link is not an object"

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
compactRowKey _ = Nothing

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
compactCanonicalSize (CStr text) = (+ 2) <$> Text.foldl' addChar (Right 0) text
  where
    addChar (Left problem) _ = Left problem
    addChar (Right total) c = total `seq` case c of
      '"' -> Right (total + 2)
      '\\' -> Right (total + 2)
      _ | ord c < 0x20 -> Right (total + 6)
        | otherwise -> (+ total) <$> utf8Width c
compactCanonicalSize (CArr values) = do
  sizes <- mapM compactCanonicalSize values
  pure (2 + strictSizeSum sizes + max 0 (toInteger (length values) - 1))
compactCanonicalSize (CObj fields) = do
  sizes <- mapM pairSize fields
  pure (2 + strictSizeSum sizes + max 0 (toInteger (length fields) - 1))
  where
    pairSize (key, value) = do
      keySize <- compactCanonicalSize (CStr key)
      valueSize <- compactCanonicalSize value
      pure (keySize + 1 + valueSize)

-- | Strict left sum over per-element sizes: the running total is forced
-- every step so large arrays and objects never retain a chain of
-- suspended additions.
strictSizeSum :: [Integer] -> Integer
strictSizeSum = Data.List.foldl' step 0
  where
    step !total size = let next = total + size in next `seq` next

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
      !payload = Encoding.encodeUtf8 (LazyText.toStrict (Builder.toLazyText
        (Builder.fromText "{\"metadata\":"
          <> renderCText inner
          <> Builder.fromText ",\"path\":"
          <> renderCText (Text.pack path)
          <> Builder.fromText "}")))
  pure (payload, size)
