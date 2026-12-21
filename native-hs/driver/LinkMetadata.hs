-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- | Versioned MetadataIO: canonical-JSON decoder/encoder for @.link.json@
-- link manifests (@ghc-jvm-link@ version 3).
--
-- Read-only reference behavior (never edited by this slice):
-- 'ghcjvm.rts.Json' (canonical JSON: sorted keys, no whitespace, numbers
-- @0..2^31-1@, only @\\\"@ @\\\\@ @\\u00xx@ escapes, no @null@, depth bound
-- 128 for manifests), 'ghcjvm.rts.Linker' (manifest constructor validation:
-- format\/version gate, RTS ABI match, required @bindings@\/@constructors@
-- arrays, missing binding @id@, N1 module ownership with the H0 root-main
-- exception, FE-08 duplicate bindings, conflicting constructor
-- descriptions merged-or-refused), 'ghcjvm.compiler.Codegen.manifest'
-- (writer field shapes), and the canonical reference bytes in
-- 'ghcjvm.compiler.prune.PruneRegressionCheck' (@MAIN_LINK_JSON@,
-- consumed by the real @Pruner@) plus @scripts/prune_executable_metadata.py@.
--
-- Fail-closed divergences from the @Linker@ constructor, documented here
-- once: unknown keys are refused at every level (the @Linker@ ignores
-- keys it does not read; this follows the @EntryRecord@ allowlist
-- precedent instead), @kind@ must be one of the five writer kinds
-- (@Linker@ only rejects unknown kinds downstream), and identity
-- @entity@ must be @binding@ or @constructor@. Identity @unit@\/@module@
-- stay required (never the @ident()@ paired-optional form): the N1 module
-- ownership check below needs @module@ on every identity. Required-field validation
-- otherwise mirrors the @Linker@: @bindings@ and @constructors@ arrays,
-- binding @id@\/@refs@, constructor @id@\/@tag@\/@field_reps@, import
-- @id@\/@arity@\/@arg_reps@, static @id@\/@kind@, static-def
-- @id@\/@con@\/@args@. Per-kind binding extras (@label@, @arity@,
-- @arg_reps@, @result_reps@, @bytes@, @refusal@) are optional but
-- type-checked when present, because the real @Pruner@ reference manifest
-- carries kind-only bindings with no extras. The first exception is
-- @dead_end@: on a @caf@ binding it must be @true@ with a @label@ present
-- (decoding as 'KindBottomCaf'), and it is refused on every other kind.
-- @forwarded@: on a @function@ binding it must be @true@ with a numeric
-- @label@, a positive logical @arity@ covering every physical argument,
-- an @arg_reps@ array, and no @result_reps@ key at all (decoding as
-- 'KindForwardFunction', still @kind:function@ on the wire); it is
-- refused on every other kind and on imports.
--
-- Hashes are supplied data, never computed here: no ZIP parsing, no CRC,
-- no SHA, no filesystem, no FFI. Only @base@ imports.
--
-- Pinned toolchain identity: GHC 9.14 with provisioned boot package
-- base only. No cabal, no extra packages.
module LinkMetadata
  ( -- * Pinned wire identity
    linkFormat
  , linkVersion
  , rtsAbi
  , maxManifestDepth
  , physicalReps
    -- * Canonical JSON
  , JVal (..)
  , parseCanonical
  , renderCanonical
    -- * Model
  , Identity (..)
  , BindingKind (..)
  , Binding (..)
  , Import (..)
  , StaticEntry (..)
  , Constructor (..)
  , StaticArg (..)
  , StaticDef (..)
  , Manifest (..)
    -- * Codec
  , decodeManifest
  , decodeManifestChecked
  , encodeManifest
  , forwardingEvidence
  , identityKey
  , hasDuplicateBindings
  , prettyIdentity
  , manifestSummary
  ) where

import Data.Char (chr, intToDigit, isDigit, isHexDigit, ord)
import Data.List (sortOn, stripPrefix)

-- ------------------------------------------------------------ constants

-- | Manifest @format@ discriminator, pinned by @Codegen.manifest@.
linkFormat :: String
linkFormat = "ghc-jvm-link"

-- | Manifest @version@, pinned by @Codegen.manifest@ and @Linker@.
linkVersion :: Int
linkVersion = 3

-- | RTS ABI this reader accepts, mirroring @Abi.RTS_ABI@ (read-only).
rtsAbi :: String
rtsAbi = "ghc-jvm-rts-0.4-draft"

-- | Deepest manifest nesting accepted, mirroring @Json.MAX_MANIFEST_DEPTH@.
maxManifestDepth :: Int
maxManifestDepth = 128

-- ------------------------------------------------------------ JSON values

-- | Canonical JSON values. @JNum@ is always @0..2^31-1@; @null@,
-- fractions, exponents, negatives and leading zeros are refused at parse.
data JVal
  = JObj [(String, JVal)]
  | JArr [JVal]
  | JStr String
  | JNum Int
  | JBool Bool
  deriving (Eq, Show)

-- | Parse canonical JSON exactly as @ghcjvm.rts.Json@: no whitespace
-- outside strings, sorted unique keys (code-point order), strict numbers,
-- canonical escapes only, no trailing bytes, BOM refused.
parseCanonical :: String -> Either String JVal
parseCanonical input =
  case input of
    ('\xFEFF' : _) -> Left "V1.1: byte-order mark"
    _ ->
      case parseValue input 0 of
        Left err -> Left err
        Right (val, rest) ->
          if null rest
            then Right val
            else Left ("V1.1: trailing input at offset " ++ show (length input - length rest))

-- | Current nesting depth: composites increment before checking the bound,
-- mirroring @Json.Parser.enter@ (depths @1..128@ admitted).
parseValue :: String -> Int -> Either String (JVal, String)
parseValue [] _ = Left "V1.1: unexpected end of input"
parseValue ('{' : rest) depth = parseObject rest depth
parseValue ('[' : rest) depth = parseArray rest depth
parseValue ('"' : rest) _ = fmap (\(t, r) -> (JStr t, r)) (parseString rest)
parseValue ('t' : 'r' : 'u' : 'e' : rest) _ = Right (JBool True, rest)
parseValue ('f' : 'a' : 'l' : 's' : 'e' : rest) _ = Right (JBool False, rest)
parseValue s@(c : _) _
  | isDigit c = fmap (\(n, r) -> (JNum n, r)) (parseNumber s)
  | otherwise = Left ("V1.1: unexpected character '" ++ [c] ++ "'")

-- | Strict canonical numbers: no sign, no leading zeros, no fraction
-- or exponent, at most @2^31-1@ (mirrors @Json.Parser.number@).
parseNumber :: String -> Either String (Int, String)
parseNumber s =
  let (digits, rest) = span isDigit s
  in case digits of
       [] -> Left "V1.1: invalid number"
       ('0' : _ : _) -> Left "V1.1: leading zero"
       _ ->
         case rest of
           ('.' : _) -> Left "V1.1: fraction or exponent"
           ('e' : _) -> Left "V1.1: fraction or exponent"
           ('E' : _) -> Left "V1.1: fraction or exponent"
           _ ->
             if length digits > 10
               then Left "V1.1: number out of range"
               else
                 -- B3: strict accumulation so a long digit run cannot
                 -- retain a chain of suspended additions (total explicit
                 -- recursion; no bare 'foldl'').
                 let n = accumulate 0 digits
                     accumulate !total [] = total
                     accumulate !total (digit : remaining) =
                       accumulate (total * 10 + toInteger (ord digit - ord '0')) remaining
                 in if n >= 2 ^ (31 :: Integer)
                      then Left "V1.1: number out of range"
                      else Right (fromInteger n, rest)

-- | Canonical strings: raw control characters refused; only @\\\"@,
-- @\\\\@ and @\\u00xx@ (lowercase hex, control characters only) escapes.
parseString :: String -> Either String (String, String)
parseString = go []
  where
    go _ [] = Left "V1.1: unterminated string"
    go acc ('"' : rest) = Right (reverse acc, rest)
    go acc (c : rest)
      | c < '\x20' = Left "V1.1: raw control character in string"
      | c == '\\' =
          case rest of
            [] -> Left "V1.1: unterminated escape"
            (e : rest2) ->
              case e of
                '"' -> go ('"' : acc) rest2
                '\\' -> go ('\\' : acc) rest2
                'u' ->
                  case parseUnicode rest2 of
                    Left err -> Left err
                    Right (ch, rest3) -> go (ch : acc) rest3
                _ -> Left ("V1.1: non-canonical escape \\" ++ [e])
      | otherwise = go (c : acc) rest

-- | Exactly @\\u00xx@: @00@ prefix, lowercase hex, value below @0x20@.
parseUnicode :: String -> Either String (Char, String)
parseUnicode (h1 : h2 : h3 : h4 : rest)
  | h1 == '0' && h2 == '0' && isLowerHex h3 && isLowerHex h4 =
      let code = hexVal h3 * 16 + hexVal h4
      in if code < 0x20
           then Right (chr code, rest)
           else Left "V1.1: escaped a character that is not a control character"
  | otherwise = Left "V1.1: only \\u00xx escapes of control characters are canonical"
parseUnicode _ = Left "V1.1: only \\u00xx escapes of control characters are canonical"

isLowerHex :: Char -> Bool
isLowerHex c = isDigit c || (c >= 'a' && c <= 'f')

hexVal :: Char -> Int
hexVal c
  | isDigit c = ord c - ord '0'
  | otherwise = ord c - ord 'a' + 10

-- Note [Shared manifest keys]
-- A boot index contains hundreds of thousands of short object keys.
-- Reuse literals for plain schema keys, avoiding the reversed and
-- forward character lists the generic parser builds. Match the closing
-- quote too: a prefix, escape or unknown key takes the original parser
-- with its original input. The schema and canonical order checks below
-- apply to both paths.
parseKey :: String -> Either String (String, String)
parseKey ('"' : text@(initial : _)) = match candidates
  where
    -- See Note [Shared manifest keys].
    candidates = case initial of
      'a' -> ["arg_reps", "args", "arity"]
      'b' -> ["bindings", "bytes"]
      'c' -> ["class", "con", "constructors"]
      'd' -> ["dead_end"]
      'e' -> ["entity"]
      'f' -> ["field_reps", "format", "forwarded"]
      'i' -> ["id", "imports"]
      'k' -> ["kind"]
      'l' -> ["label"]
      'm' -> ["module"]
      'n' -> ["name", "ns", "null_addr"]
      'o' -> ["ord"]
      'p' -> ["parent"]
      'r' -> ["refs", "refusal", "result_reps", "rts_abi"]
      's' -> ["static", "static_defs", "statics"]
      't' -> ["tag"]
      'u' -> ["unit"]
      'v' -> ["version"]
      'w' -> ["word"]
      _ -> []
    match [] = parseString text
    match (key : keys) = case stripPrefix key text of
      Just ('"' : rest) -> Right (key, rest)
      _ -> match keys
parseKey ('"' : []) = parseString []
parseKey _ = Left "V1.1: expected a key"

expectColon :: String -> Either String String
expectColon (':' : rest) = Right rest
expectColon [] = Left "V1.1: unexpected end of input (expected ':')"
expectColon _ = Left "V1.1: expected ':'"

-- | Objects: keys strictly sorted by code point, duplicates refused
-- (Haskell @String@ order is code-point order, matching
-- @Json.compareCodePoints@).
parseObject :: String -> Int -> Either String (JVal, String)
parseObject s depth
  | depth + 1 > maxManifestDepth =
      Left ("V1.1: nesting deeper than " ++ show maxManifestDepth)
  | otherwise =
      case s of
        ('}' : rest) -> Right (JObj [], rest)
        _ -> parseMembers s Nothing []
  where
    d = depth + 1
    parseMembers input prev acc = do
      (key, r1) <- parseKey input
      case prev of
        Just p | p >= key ->
          if p == key
            then Left ("V1.1: duplicate key \"" ++ key ++ "\"")
            else Left ("V1.1: keys not sorted at \"" ++ key ++ "\"")
        _ -> do
          r2 <- expectColon r1
          (val, r3) <- parseValue r2 d
          let entry = (key, val)
          case r3 of
            (',' : r4) -> parseMembers r4 (Just key) (entry : acc)
            ('}' : r4) -> Right (JObj (reverse (entry : acc)), r4)
            _ -> Left "V1.1: expected ',' or '}'"

parseArray :: String -> Int -> Either String (JVal, String)
parseArray s depth
  | depth + 1 > maxManifestDepth =
      Left ("V1.1: nesting deeper than " ++ show maxManifestDepth)
  | otherwise =
      case s of
        (']' : rest) -> Right (JArr [], rest)
        _ -> parseItems s []
  where
    d = depth + 1
    parseItems input acc = do
      (val, r1) <- parseValue input d
      case r1 of
        (',' : r2) -> parseItems r2 (val : acc)
        (']' : r2) -> Right (JArr (reverse (val : acc)), r2)
        _ -> Left "V1.1: expected ',' or ']'"

-- | Canonical rendering: sorted keys, minimal escapes, no whitespace.
-- Round-trips every canonical document byte-exactly.
--
-- B3: single-pass difference-list ('ShowS') rendering instead of one
-- @(++)@ segment per value and one 'intercalate' join per level, so
-- rendering a document costs one allocation pass with no quadratic
-- left-nested appends. Separators, key order, escapes and digits are
-- unchanged: the output is byte-identical to the legacy renderer.
renderCanonical :: JVal -> String
renderCanonical val = renderJValS val ""

-- | Difference-list renderer; @renderJValS v rest@ is exactly the
-- legacy @renderCanonical v ++ rest@.
renderJValS :: JVal -> ShowS
renderJValS (JBool True) = showString "true"
renderJValS (JBool False) = showString "false"
renderJValS (JNum n) = shows n
renderJValS (JStr s) = showChar '"' . escapeStrS s . showChar '"'
renderJValS (JArr xs) = showChar '[' . renderSeqS renderJValS xs . showChar ']'
renderJValS (JObj kvs) =
  showChar '{' . renderSeqS renderPairS sorted . showChar '}'
  where
    sorted = sortOnKey kvs
    renderPairS (k, v) = renderJValS (JStr k) . showChar ':' . renderJValS v

-- | Ordered by key with one stable sort, exactly as the legacy
-- 'sortBy' ordering ('sortOn' is stable, so equal keys keep archive
-- order exactly as before).
sortOnKey :: [(String, JVal)] -> [(String, JVal)]
sortOnKey = sortOn fst

-- | Comma-separated sequence with no intermediate list of fragments.
renderSeqS :: (a -> ShowS) -> [a] -> ShowS
renderSeqS _ [] = id
renderSeqS render (x : xs) = render x . renderRest xs
  where
    renderRest [] = id
    renderRest (y : ys) = showChar ',' . render y . renderRest ys

-- | Difference-list escaping: one output pass, no per-character
-- @(++)@ segments. Control characters take the outlined cold path
-- below; printable output is byte-identical to the legacy renderer.
escapeStrS :: String -> ShowS
escapeStrS [] = id
escapeStrS ('"' : rest) = showString "\\\"" . escapeStrS rest
escapeStrS ('\\' : rest) = showString "\\\\" . escapeStrS rest
escapeStrS (c : rest)
  | c < '\x20' = showString (hexEscape c) . escapeStrS rest
  | otherwise = showChar c . escapeStrS rest

-- | Outlined cold path: @\\u00xx@ rendering for control characters.
hexEscape :: Char -> String
hexEscape c =
  ['\\', 'u', '0', '0', hexDigit (n `div` 16), hexDigit (n `mod` 16)]
  where
    n = ord c
    -- Total: digits 0..15 only (callers pass div/mod 16 of a control char).
    -- See Note [B20 Partial Function Elimination].
    hexDigit k = intToDigit (k `mod` 16)

-- ------------------------------------------------------------ model

-- | A binding\/constructor identity: the five required string fields plus
-- the optional number @ord@ (absent for exported roots, which is the
-- exact meaning of the Java @-1@ sentinel) and the optional string
-- @parent@ (the enclosing type\/class for method accessors, e.g.
-- @getConst@ in @Const@). Both are preserved exactly: the identity key
-- is the canonical rendering of the full map, as in @Ident.key@.
data Identity = Identity
  { identEntity :: String
  , identUnit :: String
  , identModule :: String
  , identName :: String
  , identNs :: String
  , identOrd :: Maybe Int
  , identParent :: Maybe String
  } deriving (Eq, Show)

-- | The binding kinds @Codegen.manifest@ emits, plus 'KindBottomCaf',
-- which shares the ordinary @caf@ wire kind and is distinguished only
-- by the optional @dead_end@:true binding key (immediately after
-- @label@ in the encoder field order, canonical-sorted on the wire),
-- and 'KindForwardFunction', which shares the ordinary @function@
-- wire kind and is distinguished only by the optional
-- @forwarded@:true binding key. A plain @caf@ with no @dead_end@
-- decodes to 'KindCaf' exactly as before, and a plain @function@
-- with no @forwarded@ decodes to 'KindFunction' exactly as before.
data BindingKind
  = KindRefused
  | KindFunction
  | KindForwardFunction
  | KindCaf
  | KindBottomCaf
  | KindAddr
  | KindStatic
  deriving (Eq, Show)

-- | One manifest binding. Per-kind extras are optional but type-checked
-- when present, matching what the @Linker@\/@Pruner@ actually read.
data Binding = Binding
  { bindingId :: Identity
  , bindingRefs :: [Identity]
  , bindingKind :: BindingKind
  , bindingLabel :: Maybe Int
  , bindingArity :: Maybe Int
  , bindingArgReps :: Maybe [String]
  , bindingResultReps :: Maybe [String]
  , bindingBytes :: Maybe String
  , bindingRefusal :: Maybe String
  } deriving (Eq, Show)

-- | One import row: @id@, @arity@, @arg_reps@ required (the @Linker@
-- refuses a missing @arity@\/@arg_reps@ at link time); @result_reps@
-- optional, mirroring the writer.
data Import = Import
  { importId :: Identity
  , importArity :: Int
  , importArgReps :: [String]
  , importResultReps :: Maybe [String]
  } deriving (Eq, Show)

-- | One statics-plan row. @kind@ values are unpinned (the @Linker@
-- constructor never validates them); only presence and shape are checked.
data StaticEntry = StaticEntry
  { staticEntryId :: Identity
  , staticEntryKind :: String
  } deriving (Eq, Show)

-- | One constructor descriptor.
data Constructor = Constructor
  { ctorId :: Identity
  , ctorTag :: Int
  , ctorFieldReps :: [String]
  } deriving (Eq, Show)

-- | One static-definition argument: @{"word":...}@, @{"null_addr":true}@,
-- @{"label":...}@, or @{"kind":...,"static":...}@.
data StaticArg
  = ArgWord String
  | ArgNullAddr
  | ArgLabel String
  | ArgStatic Identity String
  deriving (Eq, Show)

-- | One static definition: @id@, @con@, @args@.
data StaticDef = StaticDef
  { staticDefId :: Identity
  , staticDefCon :: Identity
  , staticDefArgs :: [StaticArg]
  } deriving (Eq, Show)

-- | A validated version-3 link manifest. @format@\/@version@\/@rts_abi@
-- are checked at decode and re-emitted as the pinned constants.
data Manifest = Manifest
  { manifestUnit :: String
  , manifestModule :: String
  , manifestClass :: String
  , manifestBindings :: [Binding]
  , manifestImports :: [Import]
  , manifestStatics :: [StaticEntry]
  , manifestConstructors :: [Constructor]
  , manifestStaticDefs :: [StaticDef]
  } deriving (Eq, Show)

-- ------------------------------------------------------------ decode helpers

asObj :: String -> JVal -> Either String [(String, JVal)]
asObj _ (JObj kvs) = Right kvs
asObj what _ = Left (what ++ ": expected an object")

asArr :: String -> JVal -> Either String [JVal]
asArr _ (JArr xs) = Right xs
asArr what _ = Left (what ++ ": expected an array")

asStr :: String -> JVal -> Either String String
asStr _ (JStr s) = Right s
asStr what _ = Left (what ++ ": expected a string")

asNum :: String -> JVal -> Either String Int
asNum _ (JNum n) = Right n
asNum what _ = Left (what ++ ": expected a number")

asBool :: String -> JVal -> Either String Bool
asBool _ (JBool b) = Right b
asBool what _ = Left (what ++ ": expected a boolean")

required :: String -> [(String, JVal)] -> String -> Either String JVal
required what kvs key =
  case lookup key kvs of
    Just v -> Right v
    Nothing -> Left (what ++ ": missing required key \"" ++ key ++ "\"")

forbidUnknown :: String -> [String] -> [(String, JVal)] -> Either String ()
forbidUnknown what allowed kvs =
  case filter (\(k, _) -> not (elem k allowed)) kvs of
    ((k, _) : _) -> Left (what ++ ": unknown key \"" ++ k ++ "\"")
    [] -> Right ()

-- | Required non-empty string field.
reqText :: String -> [(String, JVal)] -> String -> Either String String
reqText what kvs key = do
  v <- required what kvs key
  s <- asStr (what ++ " \"" ++ key ++ "\"") v
  if null s
    then Left (what ++ ": \"" ++ key ++ "\" must be a non-empty string")
    else Right s

reqNum :: String -> [(String, JVal)] -> String -> Either String Int
reqNum what kvs key = do
  v <- required what kvs key
  asNum (what ++ " \"" ++ key ++ "\"") v

optNum :: String -> [(String, JVal)] -> String -> Either String (Maybe Int)
optNum what kvs key =
  case lookup key kvs of
    Nothing -> Right Nothing
    Just v -> fmap Just (asNum (what ++ " \"" ++ key ++ "\"") v)

optText :: String -> [(String, JVal)] -> String -> Either String (Maybe String)
optText what kvs key =
  case lookup key kvs of
    Nothing -> Right Nothing
    Just v -> fmap Just (asStr (what ++ " \"" ++ key ++ "\"") v)

reqStrings :: String -> [(String, JVal)] -> String -> Either String [String]
reqStrings what kvs key = do
  v <- required what kvs key
  xs <- asArr (what ++ " \"" ++ key ++ "\"") v
  mapM (asStr (what ++ " \"" ++ key ++ " element\"")) xs

optStrings :: String -> [(String, JVal)] -> String -> Either String (Maybe [String])
optStrings what kvs key =
  case lookup key kvs of
    Nothing -> Right Nothing
    Just v -> do
      xs <- asArr (what ++ " \"" ++ key ++ "\"") v
      fmap Just (mapM (asStr (what ++ " \"" ++ key ++ " element\"")) xs)

-- ------------------------------------------------------------ identities

decodeIdentity :: JVal -> Either String Identity
decodeIdentity val = do
  kvs <- asObj "identity" val
  forbidUnknown "identity" ["entity", "module", "name", "ns", "unit", "ord", "parent"] kvs
  entity <- reqText "identity" kvs "entity"
  case entity of
    "binding" -> Right ()
    "constructor" -> Right ()
    _ -> Left ("identity: unknown entity \"" ++ entity ++ "\"")
  unitName <- reqText "identity" kvs "unit"
  modName <- reqText "identity" kvs "module"
  name <- reqText "identity" kvs "name"
  ns <- reqText "identity" kvs "ns"
  ordVal <- optNum "identity" kvs "ord"
  -- @parent@ is any string when present (empty admitted), exactly as
  -- @Reader.ident@ reads it with @Json.str@ (no non-empty check there).
  parentVal <- optText "identity" kvs "parent"
  Right (Identity entity unitName modName name ns ordVal parentVal)

identityToJVal :: Identity -> JVal
identityToJVal ident =
  JObj
    ( [ ("entity", JStr (identEntity ident))
      , ("module", JStr (identModule ident))
      , ("name", JStr (identName ident))
      , ("ns", JStr (identNs ident))
      ]
        ++ maybeField "ord" (fmap JNum (identOrd ident))
        ++ maybeField "parent" (fmap JStr (identParent ident))
        ++ [("unit", JStr (identUnit ident))]
    )

-- | Canonical identity key, mirroring @Linker.key@ (@Json.render(id)@):
-- duplicate detection compares these strings.
identityKey :: Identity -> String
identityKey = renderCanonical . identityToJVal

-- | @module.name[@#ord@]@, mirroring @Linker.pretty@.
prettyIdentity :: Identity -> String
prettyIdentity ident =
  identModule ident ++ "." ++ identName ident ++ ordSuffix
  where
    ordSuffix =
      case identOrd ident of
        Nothing -> ""
        Just n -> "#" ++ show n

-- | The H0 root-main exception: a home-unit manifest may carry its
-- own unit's @:Main.main@ (@v@, unnumbered) binder. The identity
-- unit must equal the declaring document unit (never a fixed
-- @main@): a build under @-this-unit-id p1-0@ legitimately carries
-- @p1-0\/:Main.main@, and requiring the literal @main@ refused it,
-- while still refusing another unit's qualified @:Main.main@ so
-- distinct qualified main identities never collapse. The exception
-- is exact: a @binding@ entity with no @ord@ and no @parent@, so it
-- can never wave a constructor, numbered, namespaced or parented
-- identity through the module check.
isRootMain :: String -> Identity -> Bool
isRootMain docUnit ident =
  not (null docUnit)
    && docUnit == identUnit ident
    && identEntity ident == "binding"
    && identModule ident == ":Main"
    && identName ident == "main"
    && identNs ident == "v"
    && identOrd ident == Nothing
    && identParent ident == Nothing

-- ------------------------------------------------------------ records

decodeBindingKind :: String -> Either String BindingKind
decodeBindingKind kindStr =
  case kindStr of
    "refused" -> Right KindRefused
    "function" -> Right KindFunction
    "caf" -> Right KindCaf
    "addr" -> Right KindAddr
    "static" -> Right KindStatic
    _ -> Left ("binding: unknown kind \"" ++ kindStr ++ "\"")

bindingKeys :: BindingKind -> [String]
bindingKeys kind =
  ["id", "refs", "kind"] ++ extra
  where
    extra =
      case kind of
        KindFunction -> ["label", "arity", "arg_reps", "result_reps", "forwarded"]
        KindForwardFunction -> ["label", "arity", "arg_reps", "result_reps", "forwarded"]
        KindCaf -> ["label", "dead_end"]
        KindBottomCaf -> ["label", "dead_end"]
        KindAddr -> ["bytes"]
        KindStatic -> []
        KindRefused -> ["refusal"]

-- | Even-length hexadecimal, mirroring @HexFormat@ writer output. Empty
-- is admitted (an empty @Addr#@ renders as @""@).
checkHexBytes :: String -> Either String String
checkHexBytes bytesStr =
  if all isHexDigit bytesStr && even (length bytesStr)
    then Right bytesStr
    else Left "binding: \"bytes\" must be even-length hexadecimal"

-- | Strict metadata for a @forwarded@:true @function@ binding: numeric
-- nonnegative @label@ present, positive logical @arity@ covering every
-- physical argument, @arg_reps@ present (void formals vanish), and the
-- @result_reps@ key absent (including as @null@, already parser-refused).
-- Conflicting extras (@dead_end@, @bytes@, @refusal@) never reach here:
-- they are not admitted @function@ keys and fail as unknown keys.
checkForwarded :: Maybe Int -> Maybe Int -> Maybe [String]
               -> [(String, JVal)] -> Either String BindingKind
checkForwarded labelVal arityVal argRepsVal kvs =
  case (labelVal, arityVal, argRepsVal) of
    (Just label, Just arity, Just reps)
      | label < 0 -> invalid "requires a nonnegative label"
      | arity <= 0 -> invalid "requires a positive logical arity"
      | arity < length reps -> invalid "arity below the physical argument count"
      | Just _ <- lookup "result_reps" kvs -> invalid "forbids result_reps"
      | not (all (`elem` physicalReps) reps) -> invalid "unknown physical argument representation"
      | otherwise -> Right KindForwardFunction
    _ -> invalid "requires label, arity and arg_reps"
  where
    invalid why = Left ("binding: forwarded " ++ why)

-- The physical register vocabulary shared with the production planner
-- and Linker.repCode. Erased state tokens count only towards logical arity.
physicalReps :: [String]
physicalReps =
  ["lifted", "unlifted", "boxed", "addr", "int", "int64"
  , "word", "word64", "int8", "int16", "int32"
  , "word8", "word16", "word32", "double", "float"]

-- Repeated local references can share the owning manifest header.
-- Force the two equality tests here so no thunk retains an extra copy.
bindingIdentity :: String -> String -> JVal -> Either String Identity
bindingIdentity modName unitName val = do
  ident <- decodeIdentity val
  let share header field = if header == field then header else field
      !u = share unitName (identUnit ident)
      !m = share modName (identModule ident)
  pure $! ident { identUnit = u, identModule = m }

decodeBinding :: String -> String -> JVal -> Either String Binding
decodeBinding modName docUnit val = do
  kvs <- asObj "binding" val
  identVal <- required "binding" kvs "id"
  ident <- bindingIdentity modName docUnit identVal
  refsVal <- required "binding" kvs "refs"
  refsList <- asArr "binding \"refs\"" refsVal
  refs <- mapM (bindingIdentity modName docUnit) refsList
  kindStr <- reqText "binding" kvs "kind"
  kind <- decodeBindingKind kindStr
  if identModule ident == modName || isRootMain docUnit ident
    then Right ()
    else Left ("binding " ++ prettyIdentity ident
      ++ " is declared in module " ++ modName
      ++ " but names module " ++ identModule ident)
  forbidUnknown "binding" (bindingKeys kind) kvs
  labelVal <- optNum "binding" kvs "label"
  arityVal <- optNum "binding" kvs "arity"
  argRepsVal <- optStrings "binding" kvs "arg_reps"
  resultRepsVal <- optStrings "binding" kvs "result_reps"
  bytesVal <- optText "binding" kvs "bytes"
  refusalVal <- optText "binding" kvs "refusal"
  bytesChecked <-
    case (kind, bytesVal) of
      (KindAddr, Just raw) -> fmap Just (checkHexBytes raw)
      _ -> Right Nothing
  -- @dead_end@ is admitted only on @caf@ above (every other kind
  -- refuses it as an unknown key). When present it must be the JSON
  -- boolean @true@ and the binding must carry a @label@; it then
  -- promotes the kind to 'KindBottomCaf'. Absent, the kind is the
  -- legacy @caf@ ('KindCaf') unchanged. Duplicate keys never reach
  -- here: the canonical parser refuses them.
  deadKind <-
    case lookup "dead_end" kvs of
      Nothing -> Right kind
      Just rawDead -> do
        flag <- asBool "binding \"dead_end\"" rawDead
        if not flag
          then Left "binding: \"dead_end\" must be true when present"
          else case (kind, labelVal) of
                 (KindCaf, Just _) -> Right KindBottomCaf
                 (KindCaf, Nothing) ->
                   Left "binding: \"dead_end\" requires \"label\""
                 _ -> Left "binding: \"dead_end\" is only permitted on \"caf\""
  -- Only function definitions admit a forwarding marker. A chain
  -- may have only void formals, leaving no physical arguments.
  fwdKind <-
    case lookup "forwarded" kvs of
      Nothing -> Right deadKind
      Just rawFwd -> do
        flag <- asBool "binding \"forwarded\"" rawFwd
        if not flag
          then Left "binding: \"forwarded\" must be true when present"
          else case deadKind of
                 KindFunction -> checkForwarded labelVal arityVal argRepsVal kvs
                 _ -> Left "binding: \"forwarded\" is only permitted on \"function\""
  Right
    Binding
      { bindingId = ident
      , bindingRefs = refs
      , bindingKind = fwdKind
      , bindingLabel = labelVal
      , bindingArity = arityVal
      , bindingArgReps = argRepsVal
      , bindingResultReps = resultRepsVal
      , bindingBytes = bytesChecked
      , bindingRefusal = refusalVal
      }

decodeImport :: JVal -> Either String Import
decodeImport val = do
  kvs <- asObj "import" val
  forbidUnknown "import" ["id", "arity", "arg_reps", "result_reps"] kvs
  identVal <- required "import" kvs "id"
  ident <- decodeIdentity identVal
  arityVal <- reqNum "import" kvs "arity"
  argRepsVal <- reqStrings "import" kvs "arg_reps"
  resultRepsVal <- optStrings "import" kvs "result_reps"
  Right (Import ident arityVal argRepsVal resultRepsVal)

decodeStaticEntry :: JVal -> Either String StaticEntry
decodeStaticEntry val = do
  kvs <- asObj "statics entry" val
  forbidUnknown "statics entry" ["id", "kind"] kvs
  identVal <- required "statics entry" kvs "id"
  ident <- decodeIdentity identVal
  kindStr <- reqText "statics entry" kvs "kind"
  Right (StaticEntry ident kindStr)

decodeConstructor :: JVal -> Either String Constructor
decodeConstructor val = do
  kvs <- asObj "constructor" val
  forbidUnknown "constructor" ["id", "tag", "field_reps"] kvs
  identVal <- required "constructor" kvs "id"
  ident <- decodeIdentity identVal
  tagVal <- reqNum "constructor" kvs "tag"
  repsVal <- reqStrings "constructor" kvs "field_reps"
  Right (Constructor ident tagVal repsVal)

-- | Identical duplicate constructors merge (first wins); a conflicting
-- tag or rep list is refused, mirroring the @Linker@.
--
-- B3: each identity key is rendered once and carried alongside its
-- row, instead of re-rendering every accumulated key per incoming
-- row. Decisions, first-wins order and refusal text are unchanged.
mergeConstructors :: [Constructor] -> Either String [Constructor]
mergeConstructors ctors = go [] (map (\c -> (identityKey (ctorId c), c)) ctors)
  where
    go acc [] = Right (reverse (map snd acc))
    go acc ((key, c) : cs) =
      case lookup key acc of
        Nothing -> go ((key, c) : acc) cs
        Just prior
          | ctorTag prior == ctorTag c && ctorFieldReps prior == ctorFieldReps c ->
              go acc cs
          | otherwise ->
              Left ("constructor " ++ key
                ++ " is described two different ways")

decodeStaticArg :: JVal -> Either String StaticArg
decodeStaticArg val = do
  kvs <- asObj "static arg" val
  forbidUnknown "static arg" ["word", "null_addr", "label", "static", "kind"] kvs
  let wordVal = lookup "word" kvs
      nullVal = lookup "null_addr" kvs
      labelVal = lookup "label" kvs
      staticVal = lookup "static" kvs
      kindVal = lookup "kind" kvs
  case (wordVal, nullVal, labelVal, staticVal, kindVal) of
    (Just w, Nothing, Nothing, Nothing, Nothing) ->
      fmap ArgWord (asStr "static arg \"word\"" w)
    (Nothing, Just b, Nothing, Nothing, Nothing) -> do
      flag <- asBool "static arg \"null_addr\"" b
      if flag
        then Right ArgNullAddr
        else Left "static arg: \"null_addr\" must be true"
    (Nothing, Nothing, Just l, Nothing, Nothing) -> do
      name <- asStr "static arg \"label\"" l
      if null name
        then Left "static arg: \"label\" must be a non-empty string"
        else Right (ArgLabel name)
    (Nothing, Nothing, Nothing, Just s, Just k) -> do
      ident <- decodeIdentity s
      kindStr <- asStr "static arg \"kind\"" k
      case kindStr of
        "binding" -> Right (ArgStatic ident kindStr)
        "constructor" -> Right (ArgStatic ident kindStr)
        "addr" -> Right (ArgStatic ident kindStr)
        _ -> Left ("static arg: unknown static kind \"" ++ kindStr ++ "\"")
    _ -> Left ("static arg: expected exactly one of "
      ++ "{\"word\"}, {\"null_addr\":true}, {\"label\"}, {\"static\",\"kind\"}")

decodeStaticDef :: JVal -> Either String StaticDef
decodeStaticDef val = do
  kvs <- asObj "static def" val
  forbidUnknown "static def" ["id", "con", "args"] kvs
  identVal <- required "static def" kvs "id"
  ident <- decodeIdentity identVal
  conVal <- required "static def" kvs "con"
  con <- decodeIdentity conVal
  argsVal <- required "static def" kvs "args"
  argsList <- asArr "static def \"args\"" argsVal
  args <- mapM decodeStaticArg argsList
  Right (StaticDef ident con args)

-- | Check binding identities without building a JSON key per row.
-- See Note [Duplicate binding diagnostics].
hasDuplicateBindings :: [Binding] -> Bool
hasDuplicateBindings = adjacent . sortOn key . map bindingId
  where
    -- Name first keeps long shared module prefixes off the usual path.
    key (Identity entity unitName modName name ns ordinal parent) =
      (name, modName, ns, ordinal, parent, unitName, entity)
    adjacent (x : xs@(y : _)) = x == y || adjacent xs
    adjacent _ = False

-- Note [Duplicate binding diagnostics]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The sort key covers every field of 'Identity'. Two keys are equal
-- precisely when the complete canonical identity objects are equal.
-- Ordering is private to the existence test. On failure, replay the
-- original diagnostic using 'identityKey'. A single manifest reports
-- the first repeated key in input order. The boot index reports the
-- first repeated key in canonical key order across manifests.
checkDuplicates :: [Binding] -> Either String ()
checkDuplicates bs
  | hasDuplicateBindings bs = coldDuplicate (map (identityKey . bindingId) bs)
  | otherwise = Right ()

-- | Outlined cold path: duplicate manifests are refused, never
-- planned, so this scan runs only on inputs that already failed.
coldDuplicate :: [String] -> Either String ()
coldDuplicate [] = Right ()
coldDuplicate (k : ks)
  | k `elem` ks = Left ("duplicate binding " ++ k)
  | otherwise = coldDuplicate ks

-- ------------------------------------------------------------ manifest codec

topKeys :: [String]
topKeys =
  [ "format", "version", "rts_abi", "unit", "module", "class"
  , "bindings", "imports", "statics", "constructors", "static_defs"
  ]

-- | Decode and fully validate one canonical @.link.json@ document.
decodeManifest :: String -> Either String Manifest
decodeManifest text = parseCanonical text >>= decodeManifestValue

-- | Preserve the decoder result and also report whether re-encoding
-- reproduces the entire input. See Note [Checking canonical manifest encoding].
decodeManifestChecked :: String -> Either String (Manifest, Bool)
decodeManifestChecked text = do
  top <- parseCanonical text
  m <- decodeManifestValue top
  pure (m, matchesEncoding top (manifestToJVal m))

-- Note [Checking canonical manifest encoding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'parseCanonical' accepts a single spelling of each scalar, no
-- whitespace and exactly one strictly increasing key order. Its
-- input is already strict UTF-8 at the boot boundary. Compare the
-- parsed tree to the encoder's output before rendering either to
-- characters. Keep the encoder's stable key sort at every object.
-- The typed decoder can normalize duplicated constructor evidence
-- or elide a field. Comparing the trees still rejects these changes.
matchesEncoding :: JVal -> JVal -> Bool
matchesEncoding (JObj xs) (JObj ys) = fields xs (sortOnKey ys)
  where
    fields [] [] = True
    fields ((k, v) : vs) ((l, w) : ws) =
      k == l && matchesEncoding v w && fields vs ws
    fields _ _ = False
matchesEncoding (JArr xs) (JArr ys) = elements xs ys
  where
    elements [] [] = True
    elements (v : vs) (w : ws) = matchesEncoding v w && elements vs ws
    elements _ _ = False
matchesEncoding x y = x == y

decodeManifestValue :: JVal -> Either String Manifest
decodeManifestValue top = do
  kvs <- asObj "link manifest" top
  forbidUnknown "link manifest" topKeys kvs
  formatVal <- required "link manifest" kvs "format"
  formatStr <- asStr "link manifest \"format\"" formatVal
  versionVal <- required "link manifest" kvs "version"
  versionNum <- asNum "link manifest \"version\"" versionVal
  if formatStr /= linkFormat || versionNum /= linkVersion
    then Left ("link manifest: not a version " ++ show linkVersion ++ " link manifest")
    else Right ()
  abiVal <- required "link manifest" kvs "rts_abi"
  abiStr <- asStr "link manifest \"rts_abi\"" abiVal
  if abiStr /= rtsAbi
    then Left ("link manifest: built for RTS ABI " ++ abiStr
      ++ ", this reader is " ++ rtsAbi)
    else Right ()
  unitName <- reqText "link manifest" kvs "unit"
  modName <- reqText "link manifest" kvs "module"
  className <- reqText "link manifest" kvs "class"
  bindingsVal <- required "link manifest" kvs "bindings"
  bindingsList <- asArr "link manifest \"bindings\"" bindingsVal
  bindings <- mapM (decodeBinding modName unitName) bindingsList
  checkDuplicates bindings
  importsVal <- required "link manifest" kvs "imports"
  importsList <- asArr "link manifest \"imports\"" importsVal
  imports <- mapM decodeImport importsList
  staticsVal <- required "link manifest" kvs "statics"
  staticsList <- asArr "link manifest \"statics\"" staticsVal
  statics <- mapM decodeStaticEntry staticsList
  ctorsVal <- required "link manifest" kvs "constructors"
  ctorsList <- asArr "link manifest \"constructors\"" ctorsVal
  ctors <- mapM decodeConstructor ctorsList
  ctorsMerged <- mergeConstructors ctors
  defsVal <- required "link manifest" kvs "static_defs"
  defsList <- asArr "link manifest \"static_defs\"" defsVal
  defs <- mapM decodeStaticDef defsList
  Right
    Manifest
      { manifestUnit = unitName
      , manifestModule = modName
      , manifestClass = className
      , manifestBindings = bindings
      , manifestImports = imports
      , manifestStatics = statics
      , manifestConstructors = ctorsMerged
      , manifestStaticDefs = defs
      }

-- ------------------------------------------------------------ encoder

bindingKindText :: BindingKind -> String
bindingKindText kind =
  case kind of
    KindRefused -> "refused"
    KindFunction -> "function"
    KindForwardFunction -> "function"
    KindCaf -> "caf"
    KindBottomCaf -> "caf"
    KindAddr -> "addr"
    KindStatic -> "static"

maybeField :: String -> Maybe JVal -> [(String, JVal)]
maybeField _ Nothing = []
maybeField key (Just v) = [(key, v)]

-- | The @dead_end@ marker: present (as @true@) only for
-- 'KindBottomCaf'; every other kind, 'KindCaf' included, encodes
-- exactly as before with no such key.
deadEndField :: Binding -> Maybe JVal
deadEndField b =
  case bindingKind b of
    KindBottomCaf -> Just (JBool True)
    _ -> Nothing

-- | The @forwarded@ marker: present (as @true@) only for
-- 'KindForwardFunction'; every other kind, 'KindFunction' included,
-- encodes exactly as before with no such key.
forwardedField :: Binding -> Maybe JVal
forwardedField b =
  case bindingKind b of
    KindForwardFunction -> Just (JBool True)
    _ -> Nothing

bindingToJVal :: Binding -> JVal
bindingToJVal b =
  JObj
    ( [ ("id", identityToJVal (bindingId b))
      , ("kind", JStr (bindingKindText (bindingKind b)))
      , ("refs", JArr (map identityToJVal (bindingRefs b)))
      ]
        ++ maybeField "label" (fmap JNum (bindingLabel b))
        ++ maybeField "dead_end" (deadEndField b)
        ++ maybeField "forwarded" (forwardedField b)
        ++ maybeField "arity" (fmap JNum (bindingArity b))
        ++ maybeField "arg_reps" (fmap (JArr . map JStr) (bindingArgReps b))
        ++ maybeField "result_reps" (fmap (JArr . map JStr) (bindingResultReps b))
        ++ maybeField "bytes" (fmap JStr (bindingBytes b))
        ++ maybeField "refusal" (fmap JStr (bindingRefusal b))
    )

importToJVal :: Import -> JVal
importToJVal i =
  JObj
    ( [ ("id", identityToJVal (importId i))
      , ("arity", JNum (importArity i))
      , ("arg_reps", JArr (map JStr (importArgReps i)))
      ]
        ++ maybeField "result_reps" (fmap (JArr . map JStr) (importResultReps i))
    )

staticEntryToJVal :: StaticEntry -> JVal
staticEntryToJVal s =
  JObj
    [ ("id", identityToJVal (staticEntryId s))
    , ("kind", JStr (staticEntryKind s))
    ]

constructorToJVal :: Constructor -> JVal
constructorToJVal c =
  JObj
    [ ("id", identityToJVal (ctorId c))
    , ("tag", JNum (ctorTag c))
    , ("field_reps", JArr (map JStr (ctorFieldReps c)))
    ]

staticArgToJVal :: StaticArg -> JVal
staticArgToJVal arg =
  case arg of
    ArgWord w -> JObj [("word", JStr w)]
    ArgNullAddr -> JObj [("null_addr", JBool True)]
    ArgLabel name -> JObj [("label", JStr name)]
    ArgStatic ident kind -> JObj [("kind", JStr kind), ("static", identityToJVal ident)]

staticDefToJVal :: StaticDef -> JVal
staticDefToJVal d =
  JObj
    [ ("id", identityToJVal (staticDefId d))
    , ("con", identityToJVal (staticDefCon d))
    , ("args", JArr (map staticArgToJVal (staticDefArgs d)))
    ]

manifestToJVal :: Manifest -> JVal
manifestToJVal m =
  JObj
    [ ("format", JStr linkFormat)
    , ("version", JNum linkVersion)
    , ("rts_abi", JStr rtsAbi)
    , ("unit", JStr (manifestUnit m))
    , ("module", JStr (manifestModule m))
    , ("class", JStr (manifestClass m))
    , ("bindings", JArr (map bindingToJVal (manifestBindings m)))
    , ("imports", JArr (map importToJVal (manifestImports m)))
    , ("statics", JArr (map staticEntryToJVal (manifestStatics m)))
    , ("constructors", JArr (map constructorToJVal (manifestConstructors m)))
    , ("static_defs", JArr (map staticDefToJVal (manifestStaticDefs m)))
    ]

-- | Encode a validated manifest as canonical bytes. @decodeManifest@
-- followed by @encodeManifest@ is byte-exact on canonical input.
encodeManifest :: Manifest -> String
encodeManifest = renderCanonical . manifestToJVal

-- | Only marked manifests need class-bound evidence. Bind the whole
-- canonical document: the bytecode indexes the ordered import table,
-- so even a correct forwarding row is unsound after import substitution.
-- See Note [Class-Bound Forwarding Evidence] in JvmEmitVerify.
forwardingEvidence :: Manifest -> Either String (Maybe String)
forwardingEvidence mf = case filter ((== KindForwardFunction) . bindingKind) (manifestBindings mf) of
  [] -> Right Nothing
  marked -> do
    checkDuplicates marked
    mapM_ validate marked
    Right (Just (encodeManifest mf))
  where
    validate b
      | bindingResultReps b /= Nothing || bindingBytes b /= Nothing || bindingRefusal b /= Nothing =
          Left "forwardingEvidence: conflicting fields on marked binding"
      | any (maybe False (> 2147483647)) [bindingLabel b, bindingArity b] =
          Left "forwardingEvidence: label or arity out of range"
      | otherwise = do
          _ <- checkForwarded (bindingLabel b) (bindingArity b) (bindingArgReps b) []
          Right ()

-- | One printable line per summary fact, for the CLI.
manifestSummary :: Manifest -> [String]
manifestSummary m =
  [ "format: " ++ linkFormat ++ " version " ++ show linkVersion
  , "unit: " ++ manifestUnit m
  , "module: " ++ manifestModule m
  , "class: " ++ manifestClass m
  , "rts_abi: " ++ rtsAbi
  , "bindings: " ++ show (length (manifestBindings m))
  , "imports: " ++ show (length (manifestImports m))
  , "statics: " ++ show (length (manifestStatics m))
  , "constructors: " ++ show (length (manifestConstructors m))
  , "static_defs: " ++ show (length (manifestStaticDefs m))
  ]
