-- SPDX-License-Identifier: Apache-2.0
-- | Live repository and @.jstg.json@ ABI extractor.
--
-- 'ArtifactABI' layers must be computed from the actual ABI-defining
-- sources, never invented: this module parses the real execution-ABI
-- constants from @jvm/rts/src/ghcjvm/rts/Abi.java@ (given a repository
-- root) and extracts exported-interface descriptors plus @H_mstg@
-- content digests directly from real 'Jstg.Ast.AstDoc' documents (parsed
-- from @boot-archive@ @.jstg.json@ modules).
module RepoAbiExtractor
  ( AbiJavaConstants (..)
  , parseAbiJava
  , readAbiJavaAt
  , abiJavaPath
  , callingClosureDescriptors
  , rtsPrimopDescriptors
  , extractCallingAndClosure
  , extractRtsAndPrimop
  , targetDescriptorTable
  , interfaceEntriesOf
  , exportedInterfaceHashOf
  , sccDigestsOf
  , stampDocAbi
  , readAstDocFile
  ) where

import qualified ArtifactAbi as ABI
import qualified Data.ByteString as B
import Data.Char (isDigit, isSpace)
import Data.List (isInfixOf, isPrefixOf, sort, stripPrefix)
import qualified Data.Set as S
import qualified Jstg.Ast as Ast
import qualified Jstg.Json as Json
import qualified MstgCasHasher as Cas

-- ------------------------------------------------------------ Abi.java parsing

-- | Execution-ABI constants parsed from @Abi.java@. Every field mirrors a
-- real declaration in that file; parsing refuses files that do not carry
-- the expected markers.
data AbiJavaConstants = AbiJavaConstants
  { ajcStatuses :: [(String, Int)]
  , ajcInfoKinds :: [(String, Int)]
  , ajcRepTags :: [(String, Int)]
  , ajcMasking :: [(String, Int)]
  , ajcExitCodes :: [(String, Int)]
  , ajcRegisterCapacity :: Maybe Int
  , ajcDefaultFuel :: Maybe Int
  , ajcStackLimit :: Maybe Int
  , ajcStackQuantum :: Maybe Int
  , ajcJstgAbi :: Maybe String
  , ajcRtsAbi :: Maybe String
  } deriving (Eq, Show)

-- | Relative path of the ABI contract from a repository root.
abiJavaPath :: FilePath
abiJavaPath = "jvm/rts/src/ghcjvm/rts/Abi.java"

-- | Read and parse @Abi.java@ under a repository root.
readAbiJavaAt :: FilePath -> IO (Either String AbiJavaConstants)
readAbiJavaAt repoRoot = do
  content <- readFile (repoRoot ++ "/" ++ abiJavaPath)
  length content `seq` return (parseAbiJava content)

-- | Parse @Abi.java@ source. Handles @public static final@
-- @String@\/@int@\/@long@\/@byte@ declarations with decimal literals,
-- quoted strings, and the single @1L << 16@ shift form used for
-- @DEFAULT_FUEL@. Lines that are not recognized ABI constants are
-- skipped (comments, methods, imports).
-- Note [B3 RepoAbiExtractor Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 133 linearizes this module to O(N log N) with single-pass
-- traversals:
--
-- * Constant insertion ('insertInt') conses onto the front of each
--   bucket (O(1)) instead of @(buckets acc ++ [(name, number)])@
--   snocs (O(K) per constant, O(K^2) per file). Order is irrelevant:
--   every bucket is 'sort'ed at descriptor build.
-- * Fixed kind\/name tables ('statusNames', 'infoNames',
--   'maskingNames') are precomputed top-level 'Set's (one CAF
--   build, O(log N) probes) instead of per-line 'elem' scans; the
--   exported descriptor output is unchanged.
-- * The @class Abi@\/@JSTG_ABI@ marker pre-check is one
--   short-circuiting traversal ('hasMarkers') instead of two full
--   'any' passes over the source lines.
-- * Canonical key rendering ('showsIdent', 'showsExpr', 'showsAlt',
--   'showsRhs', 'showsBind', 'showsItem', 'showsCommaList') threads
--   'ShowS' difference lists (O(1) append per fragment) instead of
--   left-nested @(++)@ re-copying on deep JSTG trees. Output bytes
--   (and therefore 'H_mstg' digests) are identical.
--
-- No new flags, no benchmark-specific behavior: descriptors,
-- interface entries, and checkpoint digests are byte-identical to
-- the pre-B3 implementation.

parseAbiJava :: String -> Either String AbiJavaConstants
parseAbiJava content = do
  let sourceLines = lines content
      (hasClass, hasMarker) = hasMarkers sourceLines
  if not hasClass
    then Left "RepoAbiExtractor: not an Abi.java file (missing class Abi)"
    else
      if not hasMarker
        then Left "RepoAbiExtractor: missing JSTG_ABI marker"
        else Right (foldLines emptyConsts sourceLines)
  where
    emptyConsts =
      AbiJavaConstants
        { ajcStatuses = []
        , ajcInfoKinds = []
        , ajcRepTags = []
        , ajcMasking = []
        , ajcExitCodes = []
        , ajcRegisterCapacity = Nothing
        , ajcDefaultFuel = Nothing
        , ajcStackLimit = Nothing
        , ajcStackQuantum = Nothing
        , ajcJstgAbi = Nothing
        , ajcRtsAbi = Nothing
        }
    foldLines acc [] = acc
    foldLines acc (line : rest) = case parseConstantLine line of
      Nothing -> foldLines acc rest
      Just (kind, name, intValue, strValue) ->
        foldLines (insertConst acc kind name intValue strValue) rest
    insertConst acc kind name intValue strValue
      | kind == "String" && name == "JSTG_ABI" =
          acc { ajcJstgAbi = strValue }
      | kind == "String" && name == "RTS_ABI" =
          acc { ajcRtsAbi = strValue }
      | kind `elem` ["int", "byte", "long"] =
          insertInt acc name intValue
      | otherwise = acc
    insertInt acc name value = case value of
      Nothing -> acc
      Just number
        | S.member name statusNameSet ->
            acc { ajcStatuses = (name, number) : ajcStatuses acc }
        | S.member name infoNameSet ->
            acc { ajcInfoKinds = (name, number) : ajcInfoKinds acc }
        | "REP_" `isPrefixOf` name ->
            acc { ajcRepTags = (name, number) : ajcRepTags acc }
        | S.member name maskingNameSet ->
            acc { ajcMasking = (name, number) : ajcMasking acc }
        | "EXIT_" `isPrefixOf` name ->
            acc { ajcExitCodes = (name, number) : ajcExitCodes acc }
        | name == "REGISTER_CAPACITY" ->
            acc { ajcRegisterCapacity = Just number }
        | name == "DEFAULT_FUEL" ->
            acc { ajcDefaultFuel = Just number }
        | name == "DEFAULT_STACK_LIMIT" ->
            acc { ajcStackLimit = Just number }
        | name == "INITIAL_STACK" ->
            acc { ajcStackQuantum = Just number }
        | otherwise -> acc

-- | One short-circuiting traversal reporting whether the source
-- lines contain the @class Abi@ marker and the @JSTG_ABI@ marker
-- (the old code ran two full 'any' passes).
hasMarkers :: [String] -> (Bool, Bool)
hasMarkers = go False False
  where
    go classFound markerFound [] = (classFound, markerFound)
    go classFound markerFound (line : rest) =
      let classFound' = classFound || "class Abi" `isInfixOf` line
          markerFound' = markerFound || "JSTG_ABI" `isInfixOf` line
      in if classFound' && markerFound'
           then (True, True)
           else go classFound' markerFound' rest

-- | Fixed status names as a precomputed 'Set': one CAF build,
-- O(log N) probes per constant line.
statusNameSet :: S.Set String
statusNameSet =
  S.fromList
    [ "CONTINUE", "ENTER", "RETURN", "BLOCK", "YIELD"
    , "RAISE", "FOREIGN", "TRACE", "DONE", "FAULT", "EXIT_REQUEST"
    ]

-- | Fixed info-kind names as a precomputed 'Set' (same contract as
-- 'statusNameSet').
infoNameSet :: S.Set String
infoNameSet =
  S.fromList
    [ "FUNCTION", "RETURN_POINT", "JOIN", "CONSTRUCTOR", "STOP"
    , "THUNK", "PAP", "BLACKHOLE", "INDIRECTION"
    ]

-- | Fixed masking names as a precomputed 'Set' (same contract as
-- 'statusNameSet').
maskingNameSet :: S.Set String
maskingNameSet =
  S.fromList ["UNMASKED", "MASKED_UNINTERRUPTIBLE", "MASKED_INTERRUPTIBLE"]

-- | Parse one @public static final <type> NAME = VALUE;@ line.
-- Returns @(type, name, intValue, stringValue)@.
parseConstantLine ::
  String -> Maybe (String, String, Maybe Int, Maybe String)
parseConstantLine line = do
  rest0 <- stripPrefix "public static final " (trimLeft line)
  (typeName, rest1) <- Just (break isSpace rest0)
  if null typeName
    then Nothing
    else do
      let rest2 = trimLeft rest1
      (name, rest3) <- Just (break (\c -> c == '=' || isSpace c) rest2)
      if null name
        then Nothing
        else do
          let afterEq = trimLeft (dropWhile (/= '=') rest3)
          afterEqTail <- stripPrefix "=" afterEq
          let rawValue = trimRight (trimLeft (takeWhile (/= ';') afterEqTail))
          if typeName == "String"
            then do
              text <- unquoteJava rawValue
              Just (typeName, name, Nothing, Just text)
            else do
              number <- parseJavaInt rawValue
              Just (typeName, name, Just number, Nothing)

-- | Parse a Java integer literal: decimal (underscores permitted, as in
-- @64_000_000@), or the @1L << 16@ shift form used for @DEFAULT_FUEL@.
parseJavaInt :: String -> Maybe Int
parseJavaInt raw = case break (== '<') raw of
  (base, '<' : '<' : shiftRest) -> do
    baseValue <- parseDecimal (trimRight (filter (/= 'L') base))
    shiftAmount <- parseDecimal (trimLeft shiftRest)
    Just (baseValue * (2 ^ shiftAmount))
  _ -> parseDecimal (filter (/= 'L') raw)

-- | Parse an optionally signed decimal literal (Java '_' separators ok).
parseDecimal :: String -> Maybe Int
parseDecimal text = case filter (/= '_') text of
  ('-' : digits) -> fmap negate (parseUnsigned digits)
  digits -> parseUnsigned digits
  where
    parseUnsigned digits
      | not (null digits) && all isDigit digits =
          Just (parseDigits 0 digits)
      | otherwise = Nothing
    -- Explicit strict tail recursion over the decimal digits
    -- (was a lazy left fold): seq-forced accumulator, identical value.
    parseDigits acc [] = acc
    parseDigits acc (digit : rest) =
      let acc' = acc * 10 + (fromEnum digit - fromEnum '0')
       in acc' `seq` parseDigits acc' rest

-- | Unquote a Java string literal (no escapes needed for ABI identifiers).
unquoteJava :: String -> Maybe String
unquoteJava ('"' : rest) = case reverse rest of
  ('"' : middleRev) -> Just (reverse middleRev)
  _ -> Nothing
unquoteJava _ = Nothing

-- | Drop leading whitespace.
trimLeft :: String -> String
trimLeft = dropWhile isSpace

-- | Drop trailing whitespace.
trimRight :: String -> String
trimRight = reverse . dropWhile isSpace . reverse

-- ------------------------------------------------------------ descriptors

-- | Canonical descriptor lines for the calling-convention and
-- closure-layout ABI layer, derived from parsed @Abi.java@ constants.
callingClosureDescriptors :: AbiJavaConstants -> [String]
callingClosureDescriptors consts =
  ["abi-layer=calling-and-closure"]
    ++ ["jstg=" ++ showMaybe (ajcJstgAbi consts)]
    ++ map pairLine (sort (ajcStatuses consts))
    ++ map pairLine (sort (ajcInfoKinds consts))
    ++ map pairLine (sort (ajcRepTags consts))
    ++ [ "register-capacity=" ++ showMaybe (ajcRegisterCapacity consts)
       , "default-fuel=" ++ showMaybe (ajcDefaultFuel consts)
       , "default-stack-limit=" ++ showMaybe (ajcStackLimit consts)
       , "stack-quantum=" ++ showMaybe (ajcStackQuantum consts)
       ]
  where
    pairLine (name, value) = name ++ "=" ++ show value
    showMaybe value = case value of
      Just rendered -> show rendered
      Nothing -> "absent"

-- | Canonical descriptor lines for the RTS-entry and primop-signature
-- ABI layer, derived from parsed @Abi.java@ constants.
rtsPrimopDescriptors :: AbiJavaConstants -> [String]
rtsPrimopDescriptors consts =
  ["abi-layer=rts-and-primop"]
    ++ ["rts=" ++ showMaybe (ajcRtsAbi consts)]
    ++ map pairLine (sort (ajcMasking consts))
    ++ map pairLine (sort (ajcExitCodes consts))
  where
    pairLine (name, value) = name ++ "=" ++ show value
    showMaybe value = case value of
      Just rendered -> show rendered
      Nothing -> "absent"

-- | Extract the calling\/closure ABI layer hash from live constants.
extractCallingAndClosure :: AbiJavaConstants -> B.ByteString
extractCallingAndClosure = ABI.callingClosureHash . callingClosureDescriptors

-- | Extract the RTS\/primop ABI layer hash from live constants.
extractRtsAndPrimop :: AbiJavaConstants -> B.ByteString
extractRtsAndPrimop = ABI.rtsPrimopHash . rtsPrimopDescriptors

-- | Structured per-target descriptor table: the target lane plus its
-- word width, purity, register capacity and stack quantum. These rows
-- feed the calling\/closure and RTS\/primop layers for non-JVM lanes
-- where no @Abi.java@ twin exists.
targetDescriptorTable :: ABI.TargetProfileId -> AbiJavaConstants -> [String]
targetDescriptorTable target consts =
  [ "target=" ++ ABI.backendName (ABI.tpBackend target)
  , "bits=" ++ bitsName (ABI.tpBits target)
  , "purity=" ++ purityName (ABI.tpPurity target)
  , "register-capacity=" ++ showMaybe (ajcRegisterCapacity consts)
  , "stack-quantum=" ++ showMaybe (ajcStackQuantum consts)
  ]
  where
    bitsName ABI.Bits64 = "64"
    bitsName ABI.Bits32 = "32"
    purityName ABI.ProfilePure = "pure"
    purityName ABI.ProfileNativeFFI = "native-ffi"
    showMaybe value = case value of
      Just rendered -> show rendered
      Nothing -> "absent"

-- ------------------------------------------------------------ JSTG extraction

-- | Canonical key for an identifier: unit, module, namespace, name,
-- parent and ordinal participate; missing scope stays missing.
identKey :: Ast.AstIdent -> String
identKey ident = showsIdent ident ""

-- | 'identKey' as a 'ShowS' difference list (O(1) append per
-- fragment; byte-identical output).
showsIdent :: Ast.AstIdent -> ShowS
showsIdent ident =
  showString "unit=" . showString (showMaybe (Ast.identUnit ident))
    . showString "|module=" . showString (showMaybe (Ast.identModule ident))
    . showString "|ns=" . showString (Ast.identNamespace ident)
    . showString "|name=" . showString (Ast.identName ident)
    . showString "|parent=" . showString (showMaybe (Ast.identParent ident))
    . showString "|ord=" . showsOrd (Ast.identOrdinal ident)
  where
    showMaybe value = case value of
      Just text -> text
      Nothing -> "-"
    showsOrd = maybe (showString "local") shows

-- | Canonical rendering of a representation spelling.
repKey :: Ast.AstRep -> String
repKey = Ast.repSpelling

-- | 'repKey' as a 'ShowS' difference list.
showsRep :: Ast.AstRep -> ShowS
showsRep = showString . Ast.repSpelling

-- | Canonical rendering of a binder: identity, reps and export flag.
binderKey :: Ast.AstBinder -> String
binderKey binder = showsBinder binder ""

-- | 'binderKey' as a 'ShowS' difference list.
showsBinder :: Ast.AstBinder -> ShowS
showsBinder binder =
  showString "binder(" . showsIdent (Ast.binderIdent binder)
    . showString ";reps=" . showsCommaWith showsRep (Ast.binderReps binder)
    . showString ";exported=" . showsExported (Ast.binderExported binder)
    . showChar ')'
  where
    showsExported = maybe (showChar '-') shows

-- | Join with commas: one 'ShowS' pass (O(1) append per element).
-- The old @foldr@ with @(++)@ re-copied the joined tail per element.
commaList :: [String] -> String
commaList xs = showsCommaList xs ""

-- | 'commaList' as a 'ShowS' difference list.
showsCommaList :: [String] -> ShowS
showsCommaList = showsCommaWith showString

-- | Join rendered fragments with commas in one left-to-right pass.
showsCommaWith :: (a -> ShowS) -> [a] -> ShowS
showsCommaWith _ [] = id
showsCommaWith f (x : xs) = f x . foldr (\y rest -> showChar ',' . f y . rest) id xs

-- | 'argKey' as a 'ShowS' difference list.
showsArg :: Ast.AstArg -> ShowS
showsArg (Ast.AstVar ident) = showString "var(" . showsIdent ident . showChar ')'
showsArg (Ast.AstLitArg lit) = showString "lit(" . showsLit lit . showChar ')'

-- | 'litKey' as a 'ShowS' difference list.
showsLit :: Ast.AstLiteral -> ShowS
showsLit (Ast.NumberLiteral typeName value) =
  showString "num:" . showString typeName . showChar ':' . showString value
showsLit (Ast.CharLiteral value) = showString "char:" . showString value
showsLit (Ast.StringLiteral bytes) = showString "str:" . showString bytes
showsLit Ast.NullAddrLiteral = showString "null-addr"
showsLit (Ast.FloatBits bits) = showString "float:" . showString bits
showsLit (Ast.DoubleBits bits) = showString "double:" . showString bits
showsLit (Ast.RubbishLiteral reps) =
  showString "rubbish:" . showsCommaWith showsRep reps
showsLit (Ast.LabelLiteral name what) =
  showString "label:" . showString name . showChar ':' . showString what

-- | 'opKey' as a 'ShowS' difference list.
showsOp :: Ast.AstOperation -> ShowS
showsOp (Ast.PrimOp name) = showString "primop:" . showString name
showsOp (Ast.PrimCall label unit) =
  showString "primcall:" . showString label . showChar '@' . showString unit
showsOp (Ast.ForeignDynamic conv safety) =
  showString "foreign-dyn:" . showString conv . showChar ':' . showString safety
showsOp (Ast.ForeignStatic conv safety label isFunction) =
  showString "foreign-static:" . showString conv . showChar ':' . showString safety
    . showChar ':' . showString label . showChar ':' . shows isFunction

-- | 'altTypeKey' as a 'ShowS' difference list.
showsAltType :: Ast.AstAltType -> ShowS
showsAltType Ast.PolyAlt = showString "poly"
showsAltType (Ast.MultiAlt arity) = showString "multi:" . shows arity
showsAltType (Ast.AlgAlt tycon) = showString "alg:" . showsIdent tycon
showsAltType (Ast.PrimAlt rep) = showString "prim:" . showsRep rep

-- | 'altKey' as a 'ShowS' difference list.
showsAlt :: Ast.AstAlt -> ShowS
showsAlt (Ast.AstAlt con binders body) =
  showString "alt(" . showsAltCon con . showString ";binders=["
    . showsCommaWith showsBinder binders
    . showString "];"
    . showsExpr body
    . showChar ')'
  where
    showsAltCon Ast.DefaultAlt = showString "default"
    showsAltCon (Ast.DataAlt dataCon) = showString "data:" . showsIdent dataCon
    showsAltCon (Ast.LitAlt lit) = showString "lit:" . showsLit lit

-- | 'exprKey' as a 'ShowS' difference list.
showsExpr :: Ast.AstExpr -> ShowS
showsExpr (Ast.AstApp fun args) =
  showString "app(" . showsIdent fun . showString ";["
    . showsCommaWith showsArg args . showString "])"
showsExpr (Ast.AstLit lit) = showString "lit(" . showsLit lit . showChar ')'
showsExpr (Ast.AstCon con args reps) =
  showString "con(" . showsIdent con . showString ";["
    . showsCommaWith showsArg args . showString "];reps=["
    . showsCommaWith showsRepGroup reps
    . showString "])"
  where
    showsRepGroup rs = showsCommaWith showsRep rs
showsExpr (Ast.AstOp op args reps tycon) =
  showString "op(" . showsOp op . showString ";["
    . showsCommaWith showsArg args . showString "];reps=["
    . showsCommaWith showsRep reps
    . showString "];tycon=" . maybe (showChar '-') showsIdent tycon
    . showChar ')'
showsExpr (Ast.AstCase scrut binder altType alts) =
  showString "case(" . showsExpr scrut . showChar ';' . showsBinder binder
    . showChar ';' . showsAltType altType
    . showString ";[" . showsCommaWith showsAlt alts . showString "])"
showsExpr (Ast.AstLet isRec binds body) =
  showString "let(rec=" . shows isRec . showString ";["
    . showsCommaWith showsBind binds . showString "];"
    . showsExpr body
    . showChar ')'
showsExpr (Ast.AstLetNoEscape isRec binds body) =
  showString "let-no-escape(rec=" . shows isRec . showString ";["
    . showsCommaWith showsBind binds
    . showString "];"
    . showsExpr body
    . showChar ')'
showsExpr (Ast.AstTick tick body) =
  showString "tick(" . showString tick . showChar ';' . showsExpr body . showChar ')'

-- | 'rhsKey' as a 'ShowS' difference list.
showsRhs :: Ast.AstRhs -> ShowS
showsRhs (Ast.AstClosure update ccs free args body typeReps deadEnd) =
  showString "closure(update=" . showString update . showString ";ccs=" . showString ccs
    . showString ";free=["
    . showsCommaWith showsIdent free
    . showString "];args=[" . showsCommaWith showsBinder args . showString "];"
    . showsExpr body
    . showString ";type_reps=" . maybe (showChar '-') (showsCommaWith showsRep) typeReps
    . showString ";dead_end=" . maybe (showChar '-') shows deadEnd
    . showChar ')'
showsRhs (Ast.AstConRhs ccs con args ticks) =
  showString "con-rhs(ccs=" . showString ccs . showString ";con=" . showsIdent con
    . showString ";args=["
    . showsCommaWith showsArg args
    . showString "];ticks=" . maybe (showChar '-') showsCommaList ticks
    . showChar ')'

-- | 'bindKey' as a 'ShowS' difference list.
showsBind :: Ast.AstBind -> ShowS
showsBind (Ast.AstBind binder rhs) =
  showString "bind(" . showsBinder binder . showChar ';' . showsRhs rhs . showChar ')'

-- | Canonical rendering of one binding item (a codegen checkpoint unit).
itemKey :: Ast.AstItem -> String
itemKey item = showsItem item ""

-- | 'itemKey' as a 'ShowS' difference list.
showsItem :: Ast.AstItem -> ShowS
showsItem (Ast.AstBindGroup isRec binds) =
  showString "bindgroup(rec=" . shows isRec . showString ";["
    . showsCommaWith showsBind binds
    . showString "])"
showsItem (Ast.AstString binder bytes) =
  showString "string(" . showsBinder binder . showChar ';' . showString bytes . showChar ')'

-- | Exported-interface descriptor lines for a document: exported top-level
-- binders (name, namespace, reps), externals, constructors and tycons,
-- sorted for determinism.
interfaceEntriesOf :: Ast.AstDoc -> [String]
interfaceEntriesOf doc =
  sort
    ( concatMap itemEntries (Ast.astItems doc)
        ++ map externalEntry (Ast.astExternals doc)
        ++ map constructorEntry (Ast.astConstructors doc)
        ++ map tyconEntry (Ast.astTycons doc)
    )
  where
    itemEntries (Ast.AstBindGroup _ binds) = concatMap bindEntry binds
    itemEntries (Ast.AstString binder _) = ["string-symbol:" ++ binderKey binder]
    bindEntry (Ast.AstBind binder _)
      | Ast.binderExported binder == Just True =
          ["export:" ++ binderKey binder]
      | otherwise = []
    externalEntry (Ast.AstExternal ident arity lf details reps _) =
      "external:" ++ identKey ident
        ++ ";arity=" ++ show arity
        ++ ";lf=" ++ lf
        ++ ";details=" ++ details
        ++ ";reps=" ++ maybe "-" (commaList . map repKey) reps
    constructorEntry (Ast.AstConstructor ident tycon tag arity layout) =
      "constructor:" ++ identKey ident ++ ";tycon=" ++ identKey tycon
        ++ ";tag=" ++ show tag
        ++ ";arity=" ++ show arity
        ++ ";layout=" ++ layoutKey layout
    layoutKey (Ast.FieldReps reps) =
      "fields=[" ++ commaList (map repKey reps) ++ "]"
    layoutKey (Ast.UnboxedLayout kind) = "unboxed:" ++ kind
    tyconEntry (Ast.AstTycon ident constructors) =
      "tycon:" ++ identKey ident ++ ";ctors=["
        ++ commaList
          [ identKey conIdent ++ "#" ++ show tag
          | (conIdent, tag) <- constructors
          ]
        ++ "]"

-- | The exported-interface layer hash for a document.
exportedInterfaceHashOf :: Ast.AstDoc -> B.ByteString
exportedInterfaceHashOf = ABI.exportedInterfaceHash . interfaceEntriesOf

-- | Per-checkpoint @H_mstg@ digests: one SHA-256 per top-level binding
-- item over its canonical rendering. The item label is the first binder
-- name (or @string:@-prefixed name for string items).
sccDigestsOf :: Ast.AstDoc -> [(String, B.ByteString)]
sccDigestsOf doc = map digestItem (Ast.astItems doc)
  where
    digestItem item = (itemLabel item, Cas.sha256 (ABI.utf8Bytes (itemKey item)))
    itemLabel (Ast.AstBindGroup _ (Ast.AstBind binder _ : _)) =
      Ast.identName (Ast.binderIdent binder)
    itemLabel (Ast.AstBindGroup _ []) = "empty-group"
    itemLabel (Ast.AstString binder _) =
      "string:" ++ Ast.identName (Ast.binderIdent binder)

-- | Stamp a parsed document with a fully layered 'ABI.ArtifactABI'
-- assembled from live layer hashes plus the document interface hash.
stampDocAbi ::
  ABI.TargetProfileId
  -> B.ByteString
  -> B.ByteString
  -> B.ByteString
  -> Ast.AstDoc
  -> ABI.BackendPassEpoch
  -> ABI.ArtifactABI
stampDocAbi target wire calling rts doc epoch =
  ABI.ArtifactABI
    { ABI.abiTarget = target
    , ABI.abiWireSchemaHash = wire
    , ABI.abiCallingAndClosureHash = calling
    , ABI.abiRtsAndPrimopHash = rts
    , ABI.abiExportedInterfaceHash = exportedInterfaceHashOf doc
    , ABI.abiBackendEpoch = epoch
    }

-- | Read one @.jstg.json@ file into an 'Ast.AstDoc'. Returns 'Left' with
-- the file path attached on JSON or AST decode failure.
readAstDocFile :: FilePath -> IO (Either String Ast.AstDoc)
readAstDocFile path = do
  content <- readFile path
  length content `seq` case Json.parseJson content of
    Left err -> return (Left (path ++ ": JSON parse error: " ++ err))
    Right value -> case Ast.readAstDoc value of
      Left err -> return (Left (path ++ ": AST decode error: " ++ err))
      Right doc -> return (Right doc)
