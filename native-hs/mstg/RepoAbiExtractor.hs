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
parseAbiJava :: String -> Either String AbiJavaConstants
parseAbiJava content = do
  let sourceLines = lines content
  if not (any ("class Abi" `isInfixOf`) sourceLines)
    then Left "RepoAbiExtractor: not an Abi.java file (missing class Abi)"
    else
      if not (any ("JSTG_ABI" `isInfixOf`) sourceLines)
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
        | name `elem` statusNames ->
            acc { ajcStatuses = ajcStatuses acc ++ [(name, number)] }
        | name `elem` infoNames ->
            acc { ajcInfoKinds = ajcInfoKinds acc ++ [(name, number)] }
        | "REP_" `isPrefixOf` name ->
            acc { ajcRepTags = ajcRepTags acc ++ [(name, number)] }
        | name `elem` maskingNames ->
            acc { ajcMasking = ajcMasking acc ++ [(name, number)] }
        | "EXIT_" `isPrefixOf` name ->
            acc { ajcExitCodes = ajcExitCodes acc ++ [(name, number)] }
        | name == "REGISTER_CAPACITY" ->
            acc { ajcRegisterCapacity = Just number }
        | name == "DEFAULT_FUEL" ->
            acc { ajcDefaultFuel = Just number }
        | name == "DEFAULT_STACK_LIMIT" ->
            acc { ajcStackLimit = Just number }
        | name == "INITIAL_STACK" ->
            acc { ajcStackQuantum = Just number }
        | otherwise -> acc
    statusNames =
      [ "CONTINUE", "ENTER", "RETURN", "BLOCK", "YIELD"
      , "RAISE", "FOREIGN", "TRACE", "DONE", "FAULT", "EXIT_REQUEST"
      ]
    infoNames =
      [ "FUNCTION", "RETURN_POINT", "JOIN", "CONSTRUCTOR", "STOP"
      , "THUNK", "PAP", "BLACKHOLE", "INDIRECTION"
      ]
    maskingNames =
      ["UNMASKED", "MASKED_UNINTERRUPTIBLE", "MASKED_INTERRUPTIBLE"]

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
parseJavaInt raw = case break (`elem` "<") raw of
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
          Just (foldl (\acc digit -> acc * 10 + (fromEnum digit - fromEnum '0')) 0 digits)
      | otherwise = Nothing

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
identKey ident =
  "unit=" ++ showMaybe (Ast.identUnit ident)
    ++ "|module=" ++ showMaybe (Ast.identModule ident)
    ++ "|ns=" ++ Ast.identNamespace ident
    ++ "|name=" ++ Ast.identName ident
    ++ "|parent=" ++ showMaybe (Ast.identParent ident)
    ++ "|ord=" ++ maybe "local" show (Ast.identOrdinal ident)
  where
    showMaybe value = case value of
      Just text -> text
      Nothing -> "-"

-- | Canonical rendering of a representation spelling.
repKey :: Ast.AstRep -> String
repKey = Ast.repSpelling

-- | Canonical rendering of a binder: identity, reps and export flag.
binderKey :: Ast.AstBinder -> String
binderKey binder =
  "binder(" ++ identKey (Ast.binderIdent binder)
    ++ ";reps=" ++ commaList (map repKey (Ast.binderReps binder))
    ++ ";exported=" ++ maybe "-" show (Ast.binderExported binder)
    ++ ")"

-- | Join with commas.
commaList :: [String] -> String
commaList = foldr (\item acc -> if null acc then item else item ++ "," ++ acc) ""

-- | Canonical rendering of an argument.
argKey :: Ast.AstArg -> String
argKey (Ast.AstVar ident) = "var(" ++ identKey ident ++ ")"
argKey (Ast.AstLitArg lit) = "lit(" ++ litKey lit ++ ")"

-- | Canonical rendering of a literal.
litKey :: Ast.AstLiteral -> String
litKey (Ast.NumberLiteral typeName value) = "num:" ++ typeName ++ ":" ++ value
litKey (Ast.CharLiteral value) = "char:" ++ value
litKey (Ast.StringLiteral bytes) = "str:" ++ bytes
litKey Ast.NullAddrLiteral = "null-addr"
litKey (Ast.FloatBits bits) = "float:" ++ bits
litKey (Ast.DoubleBits bits) = "double:" ++ bits
litKey (Ast.RubbishLiteral reps) = "rubbish:" ++ commaList (map repKey reps)
litKey (Ast.LabelLiteral name what) = "label:" ++ name ++ ":" ++ what

-- | Canonical rendering of an operation.
opKey :: Ast.AstOperation -> String
opKey (Ast.PrimOp name) = "primop:" ++ name
opKey (Ast.PrimCall label unit) = "primcall:" ++ label ++ "@" ++ unit
opKey (Ast.ForeignDynamic conv safety) = "foreign-dyn:" ++ conv ++ ":" ++ safety
opKey (Ast.ForeignStatic conv safety label isFunction) =
  "foreign-static:" ++ conv ++ ":" ++ safety ++ ":" ++ label ++ ":" ++ show isFunction

-- | Canonical rendering of an alternative type.
altTypeKey :: Ast.AstAltType -> String
altTypeKey Ast.PolyAlt = "poly"
altTypeKey (Ast.MultiAlt arity) = "multi:" ++ show arity
altTypeKey (Ast.AlgAlt tycon) = "alg:" ++ identKey tycon
altTypeKey (Ast.PrimAlt rep) = "prim:" ++ repKey rep

-- | Canonical rendering of an alternative.
altKey :: Ast.AstAlt -> String
altKey (Ast.AstAlt con binders body) =
  "alt(" ++ altConKey con ++ ";binders=["
    ++ commaList (map binderKey binders)
    ++ "];"
    ++ exprKey body
    ++ ")"
  where
    altConKey Ast.DefaultAlt = "default"
    altConKey (Ast.DataAlt dataCon) = "data:" ++ identKey dataCon
    altConKey (Ast.LitAlt lit) = "lit:" ++ litKey lit

-- | Canonical rendering of an expression (structural; notes and ticks
-- stay in the stream exactly as modeled).
exprKey :: Ast.AstExpr -> String
exprKey (Ast.AstApp fun args) =
  "app(" ++ identKey fun ++ ";[" ++ commaList (map argKey args) ++ "])"
exprKey (Ast.AstLit lit) = "lit(" ++ litKey lit ++ ")"
exprKey (Ast.AstCon con args reps) =
  "con(" ++ identKey con ++ ";[" ++ commaList (map argKey args) ++ "];reps=["
    ++ commaList (map (commaList . map repKey) reps)
    ++ "])"
exprKey (Ast.AstOp op args reps tycon) =
  "op(" ++ opKey op ++ ";[" ++ commaList (map argKey args) ++ "];reps=["
    ++ commaList (map repKey reps)
    ++ "];tycon=" ++ maybe "-" identKey tycon
    ++ ")"
exprKey (Ast.AstCase scrut binder altType alts) =
  "case(" ++ exprKey scrut ++ ";" ++ binderKey binder ++ ";" ++ altTypeKey altType
    ++ ";[" ++ commaList (map altKey alts) ++ "])"
exprKey (Ast.AstLet isRec binds body) =
  "let(rec=" ++ show isRec ++ ";[" ++ commaList (map bindKey binds) ++ "];"
    ++ exprKey body
    ++ ")"
exprKey (Ast.AstLetNoEscape isRec binds body) =
  "let-no-escape(rec=" ++ show isRec ++ ";[" ++ commaList (map bindKey binds)
    ++ "];"
    ++ exprKey body
    ++ ")"
exprKey (Ast.AstTick tick body) = "tick(" ++ tick ++ ";" ++ exprKey body ++ ")"

-- | Canonical rendering of a right-hand side.
rhsKey :: Ast.AstRhs -> String
rhsKey (Ast.AstClosure update ccs free args body typeReps deadEnd) =
  "closure(update=" ++ update ++ ";ccs=" ++ ccs ++ ";free=["
    ++ commaList (map identKey free)
    ++ "];args=[" ++ commaList (map binderKey args) ++ "];"
    ++ exprKey body
    ++ ";type_reps=" ++ maybe "-" (commaList . map repKey) typeReps
    ++ ";dead_end=" ++ maybe "-" show deadEnd
    ++ ")"
rhsKey (Ast.AstConRhs ccs con args ticks) =
  "con-rhs(ccs=" ++ ccs ++ ";con=" ++ identKey con ++ ";args=["
    ++ commaList (map argKey args)
    ++ "];ticks=" ++ maybe "-" (commaList) ticks
    ++ ")"

-- | Canonical rendering of one top-level binding.
bindKey :: Ast.AstBind -> String
bindKey (Ast.AstBind binder rhs) = "bind(" ++ binderKey binder ++ ";" ++ rhsKey rhs ++ ")"

-- | Canonical rendering of one binding item (a codegen checkpoint unit).
itemKey :: Ast.AstItem -> String
itemKey (Ast.AstBindGroup isRec binds) =
  "bindgroup(rec=" ++ show isRec ++ ";["
    ++ commaList (map bindKey binds)
    ++ "])"
itemKey (Ast.AstString binder bytes) =
  "string(" ++ binderKey binder ++ ";" ++ bytes ++ ")"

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
