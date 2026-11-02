-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure-Haskell finished-envelope packager: the Goal 0030 Step 6
-- native route from validated 'FinishedMethod' carriers plus link
-- manifest tables to deterministic class bytes, link manifests and
-- executable JARs, with no Python, JDK, JVM or Class-File API call.
--
-- The packager consumes the same typed carriers the reference writer
-- owns ('FinishedMethod', 'LinkMetadata'): one 'PackagedEnvelope'
-- per module joins its worker methods with the module tables the
-- reference join owns (public runtime names, body literals, CAF
-- registrations). 'packageEnvelope' validates the envelope
-- fail-closed and emits @\<owner\>.class@,
-- @\<owner\>.link.json@ and (for executable envelopes)
-- @META-INF/ghcjvm/entry.json@; 'packageEnvelopesToJar' sorts the
-- entries and packages them with 'JarWriter'. 'helloPackagedEnvelope'
-- builds the Hello envelope in pure Haskell from its real bound JSTG
-- document through 'ModuleTailLower'.
--
-- Only pinned boot packages (@base@, @bytestring@, @containers@)
-- plus 'ClassFileWriter', 'JarWriter', 'FinishedMethod',
-- 'PlanModel', 'Jstg.Ast', 'LinkMetadata' and 'ModuleTailLower' are
-- used: the 142-module @PLAN_ROUTE_LANE_INCLUDES@ closure is never
-- imported, so @native-classfile-writer-check-build@ stays fast and
-- self-contained. Hashes are carried, never computed, exactly like
-- every other native lane.
module EnvelopePackager
  ( PackagedEnvelope (..)
  , packageEnvelope
  , packageEnvelopesToJar
  , helloPackagedEnvelope
  ) where

import qualified Data.ByteString as BS
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Word (Word8)
import ClassFileWriter (ModuleCodeSpec (..), writeModuleCodeClass)
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (..)
  )
import JarWriter (encodeUtf8, writeJar)
import qualified LinkMetadata as LM
import Jstg.Ast
  ( AstArg (..)
  , AstBind (..)
  , AstBinder (..)
  , AstConstructor (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstExternal (..)
  , AstIdent (..)
  , AstItem (..)
  , AstRep (..)
  , AstRhs (..)
  , AstTycon (..)
  , ConstructorLayout (..)
  , Entity (..)
  )
import ModuleTailLower
  ( helloCallableIdentities
  , lowerHelloTailCalls
  , resolveTailTables
  , tailOwner
  )
import PlanModel (PJson (..), renderJson)

-- ------------------------------------------------------------ envelope

-- | One finished module ready to package: the owning binding hashes,
-- the worker methods plus the manifest tables the reference join
-- owns. 'peEntry' carries @(declaringModule, entryIdentity,
-- entryLabel)@ for executable envelopes and 'Nothing' for library
-- envelopes.
data PackagedEnvelope = PackagedEnvelope
  { peUnit :: String
  , peModule :: String
  , peOwner :: String
  , peDocHash :: String
  , peSrcHash :: String
  , peMethods :: [FinishedMethod]
  , peImports :: [LM.Identity]
  , peStatics :: [LM.Identity]
  , peDataBindings :: [LM.Identity]
  , peBindings :: [LM.Binding]
  , peImportRows :: [LM.Import]
  , peStaticRows :: [LM.StaticEntry]
  , peCtors :: [LM.Constructor]
  , peStaticDefs :: [LM.StaticDef]
  , peBodyLiterals :: [(Int, [Word8])]
  , peNonPublicLabels :: [Int]
  , peEntry :: Maybe (String, LM.Identity, Int)
  } deriving (Eq, Show)

refuse :: String -> Either String a
refuse why = Left ("envelope packager: " ++ why)

check :: Bool -> String -> Either String ()
check True _ = Right ()
check False why = refuse why

-- | A 64-character lowercase hex digest assertion.
checkHex :: String -> String -> Either String ()
checkHex ctx text =
  check (length text == 64 && all isLowerHex text) (ctx ++ " is not 64 lowercase hex")
  where
    isLowerHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

validClassChar :: Char -> Bool
validClassChar c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c == '_' || c == '$' || c == '/'

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn sep (c : rest)
  | c == sep = "" : splitOn sep rest
  | otherwise = case splitOn sep rest of
      (piece : pieces) -> (c : piece) : pieces
      [] -> [[c]]

-- | Internal binary-name shape (@seg/seg@, no dots): the writer gates
-- class names the same way, and the envelope refuses earlier.
checkOwner :: String -> Either String ()
checkOwner cls = case cls of
  [] -> refuse "empty owner"
  _ -> do
    check ('.' `notElem` cls) ("owner carries a dot: " ++ cls)
    check (all validClassChar cls) ("malformed owner: " ++ cls)
    -- A leading, trailing or doubled slash leaves an empty segment.
    check (all (not . null) (splitOn '/' cls)) ("malformed owner: " ++ cls)

-- | The erased @void#@ value: no physical representation, so it is
-- admitted in neither table.
voidIdentity :: LM.Identity
voidIdentity =
  LM.Identity "binding" "ghc-internal" "GHC.Internal.Prim" "void#" "v" Nothing Nothing

-- ------------------------------------------------------------ validation

checkEnvelopeHead :: PackagedEnvelope -> Either String [Int]
checkEnvelopeHead env = do
  check (not (null (peUnit env))) "empty unit"
  check (not (null (peModule env))) "empty module"
  checkOwner (peOwner env)
  checkHex "doc_sha256" (peDocHash env)
  checkHex "source_sha256" (peSrcHash env)
  check (not (null (peMethods env))) "empty method list"
  mapM_ (checkMethod env) (peMethods env)
  let indices = [miIndex info | m <- peMethods env, info <- fmInfos m]
  check (length (nub indices) == length indices) "duplicate info index"
  check (voidIdentity `notElem` peImports env) "void# in peImports"
  check (voidIdentity `notElem` peStatics env) "void# in peStatics"
  check (nub (map LM.identityKey (peImports env)) == map LM.identityKey (peImports env))
    "duplicate identity in peImports"
  check (nub (map LM.identityKey (peStatics env)) == map LM.identityKey (peStatics env))
    "duplicate identity in peStatics"
  check (nub (map LM.identityKey (peDataBindings env)) == map LM.identityKey (peDataBindings env))
    "duplicate identity in peDataBindings"
  check (map LM.importId (peImportRows env) == peImports env)
    "peImportRows disagree with peImports"
  check (map LM.staticEntryId (peStaticRows env) == peStatics env)
    "peStaticRows disagree with peStatics"
  mapM_ (checkEntry env indices) (maybeToList (peEntry env))
  mapM_ (checkTableWindows env indices) (peMethods env)
  Right indices

maybeToList :: Maybe a -> [a]
maybeToList Nothing = []
maybeToList (Just x) = [x]

checkMethod :: PackagedEnvelope -> FinishedMethod -> Either String ()
checkMethod env m = do
  let ctx = "envelope method(" ++ fmName m ++ ")"
  check (fmOwner m == peOwner env) (ctx ++ ": foreign method owner: " ++ fmOwner m)
  check (fmDocHash m == peDocHash env) (ctx ++ ": doc hash disagrees")
  check (fmSrcHash m == peSrcHash env) (ctx ++ ": source hash disagrees")
  case fmInfos m of
    [info] ->
      check (fmName m == "b" ++ show (miIndex info))
        (ctx ++ ": name is not b<label> for its info index")
    _ -> refuse (ctx ++ ": method does not declare exactly one info")

-- | The whole-program entry names this module and a placed label.
checkEntry :: PackagedEnvelope -> [Int] -> (String, LM.Identity, Int) -> Either String ()
checkEntry env placed (declMod, _, entryLabel) = do
  check (declMod == peModule env) "entry declaring module disagrees"
  check (entryLabel `elem` placed) "entry label is not a placed info index"

-- | Every table read window in one method's code: a @getfield@
-- triple rooted at this module's tables names a slot inside the
-- carried tables, and an @infos@ read names a placed index (a hole
-- refuses even when it fits the slot count).
checkTableWindows :: PackagedEnvelope -> [Int] -> FinishedMethod -> Either String ()
checkTableWindows env placed m = go (fmCode m)
  where
    owner = peOwner env
    infoSlots = length placed
    go [] = Right ()
    go (FGetField o name desc : FLdcInt idx : FArrayLoad : rest)
      | o == owner = do
          case (name, desc) of
            ("infos", "[Lghcjvm/rts/Info;") -> do
              check (0 <= idx && idx < infoSlots) (windowMsg "infos" idx)
              check (idx `elem` placed) ("unplaced infos read: " ++ show idx)
            ("imports", "[Lghcjvm/rts/Info;") ->
              check (0 <= idx && idx < length (peImports env)) (windowMsg "imports" idx)
            ("statics", "[Ljava/lang/Object;") ->
              check (0 <= idx && idx < length (peStatics env)) (windowMsg "statics" idx)
            ("cons", "[Lghcjvm/rts/Info;") ->
              check (0 <= idx && idx < length (peCtors env)) (windowMsg "cons" idx)
            _ -> Right ()
          go rest
    go (_ : rest) = go rest
    windowMsg table idx =
      "out-of-bounds " ++ table ++ " read: " ++ show idx

-- ------------------------------------------------------------ module tables

-- | Public runtime names keyed by placed info index: every public
-- non-@ReturnPoint@ method is named @Module.name[@#ord@]@ from its
-- owning binding, exactly as the reference join names entries.
publicInfoNames :: PackagedEnvelope -> [(Int, String)]
publicInfoNames env =
  [ (miIndex info, publicName (fmBinding m))
  | m <- peMethods env
  , info <- fmInfos m
  , miIndex info `notElem` peNonPublicLabels env
  , miKind info /= ReturnPoint
  ]
  where
    publicName b =
      LM.identModule b ++ "." ++ LM.identName b ++ ordSuffix b
    ordSuffix b = case LM.identOrd b of
      Nothing -> ""
      Just n -> "#" ++ show n

-- | CAF registrations @(<staticsIdx>, <key>, <infoIdx>)@: every
-- public @Thunk@ method names its statics cell, which must carry the
-- method's own binding exactly once.
cafRegistrations :: PackagedEnvelope -> Either String [(Int, String, Int)]
cafRegistrations env = go [] (peMethods env)
  where
    go _ [] = Right []
    go seen (m : rest) = case fmInfos m of
      [info]
        | miIndex info `notElem` peNonPublicLabels env
        , miKind info == Thunk -> do
            staticsIdx <- case
              [i | (i, ident) <- zip [0 :: Int ..] (peStatics env), ident == fmBinding m] of
              [i] -> Right i
              _ -> refuse ("thunk binding missing from peStatics: "
                ++ LM.prettyIdentity (fmBinding m))
            check (fmBinding m `notElem` seen)
              ("duplicate thunk binding in peStatics: " ++ LM.prettyIdentity (fmBinding m))
            more <- go (fmBinding m : seen) rest
            Right ((staticsIdx
              , peModule env ++ "." ++ renderJson (encodeIdentity (fmBinding m))
              , miIndex info) : more)
      _ -> go seen rest

-- ------------------------------------------------------------ canonical JSON

-- | Full identity with canonical sorted keys: @entity@, @module@,
-- @name@, @ns@, optional @ord@, optional @parent@, @unit@.
encodeIdentity :: LM.Identity -> PJson
encodeIdentity ident = PObj
  ( [ ("entity", PStr (LM.identEntity ident))
    , ("module", PStr (LM.identModule ident))
    , ("name", PStr (LM.identName ident))
    , ("ns", PStr (LM.identNs ident))
    ]
    ++ maybeField "ord" (fmap (PInt . toInteger) (LM.identOrd ident))
    ++ maybeField "parent" (fmap PStr (LM.identParent ident))
    ++ [("unit", PStr (LM.identUnit ident))]
  )

maybeField :: String -> Maybe PJson -> [(String, PJson)]
maybeField _ Nothing = []
maybeField key (Just value) = [(key, value)]

encodeBinding :: LM.Binding -> PJson
encodeBinding binding = PObj $ case LM.bindingKind binding of
  LM.KindFunction ->
    [ ("arg_reps", PArr (map PStr (needList "arg_reps" (LM.bindingArgReps binding))))
    , ("arity", PInt (toInteger (needNum "arity" (LM.bindingArity binding))))
    , ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "function")
    , ("label", PInt (toInteger (needNum "label" (LM.bindingLabel binding))))
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]
    ++ maybeField "result_reps"
      (fmap (PArr . map PStr) (LM.bindingResultReps binding))
  LM.KindCaf ->
    [ ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "caf")
    , ("label", PInt (toInteger (needNum "label" (LM.bindingLabel binding))))
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]
  LM.KindStatic ->
    [ ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "static")
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]
  LM.KindAddr ->
    [ ("bytes", PStr (needStr "bytes" (LM.bindingBytes binding)))
    , ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "addr")
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]
  LM.KindRefused ->
    [ ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "refused")
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]

needList :: String -> Maybe [String] -> [String]
needList _ (Just items) = items
needList ctx Nothing = error ("EnvelopePackager." ++ ctx ++ ": missing field on produced binding")

needNum :: String -> Maybe Int -> Int
needNum _ (Just n) = n
needNum ctx Nothing = error ("EnvelopePackager." ++ ctx ++ ": missing field on produced binding")

needStr :: String -> Maybe String -> String
needStr _ (Just text) = text
needStr ctx Nothing = error ("EnvelopePackager." ++ ctx ++ ": missing field on produced binding")

encodeImport :: LM.Import -> PJson
encodeImport imp = PObj
  ( [ ("arg_reps", PArr (map PStr (LM.importArgReps imp)))
    , ("arity", PInt (toInteger (LM.importArity imp)))
    , ("id", encodeIdentity (LM.importId imp))
    ]
    ++ maybeField "result_reps" (fmap (PArr . map PStr) (LM.importResultReps imp))
  )

encodeStatic :: LM.StaticEntry -> PJson
encodeStatic entry = PObj
  [ ("id", encodeIdentity (LM.staticEntryId entry))
  , ("kind", PStr (LM.staticEntryKind entry))
  ]

encodeConstructor :: LM.Constructor -> PJson
encodeConstructor ctor = PObj
  [ ("field_reps", PArr (map PStr (LM.ctorFieldReps ctor)))
  , ("id", encodeIdentity (LM.ctorId ctor))
  , ("tag", PInt (toInteger (LM.ctorTag ctor)))
  ]

encodeStaticArg :: LM.StaticArg -> PJson
encodeStaticArg arg = case arg of
  LM.ArgWord word -> PObj [("word", PStr word)]
  LM.ArgNullAddr -> PObj [("null_addr", PBool True)]
  LM.ArgLabel name -> PObj [("label", PStr name)]
  LM.ArgStatic ident kind ->
    PObj [("kind", PStr kind), ("static", encodeIdentity ident)]

encodeStaticDef :: LM.StaticDef -> PJson
encodeStaticDef def = PObj
  [ ("args", PArr (map encodeStaticArg (LM.staticDefArgs def)))
  , ("con", encodeIdentity (LM.staticDefCon def))
  , ("id", encodeIdentity (LM.staticDefId def))
  ]

-- | The version-2 link manifest with canonical sorted keys at every
-- level. The RTS ABI is the pinned 'LM.rtsAbi' the real 'Linker'
-- accepts: emitting any other ABI refuses at link time.
encodeLinkManifest :: PackagedEnvelope -> PJson
encodeLinkManifest env = PObj
  [ ("bindings", PArr (map encodeBinding (peBindings env)))
  , ("class", PStr (peOwner env))
  , ("constructors", PArr (map encodeConstructor (peCtors env)))
  , ("format", PStr LM.linkFormat)
  , ("imports", PArr (map encodeImport (peImportRows env)))
  , ("module", PStr (peModule env))
  , ("rts_abi", PStr LM.rtsAbi)
  , ("static_defs", PArr (map encodeStaticDef (peStaticDefs env)))
  , ("statics", PArr (map encodeStatic (peStaticRows env)))
  , ("unit", PStr (peUnit env))
  , ("version", PInt (toInteger LM.linkVersion))
  ]

encodeEntryRecord :: (String, LM.Identity, Int) -> PJson
encodeEntryRecord (declMod, entryId, _) = PObj
  [ ("declaring_module", PStr declMod)
  , ("entry", encodeIdentity entryId)
  , ("io", PBool True)
  , ("schema", PInt 1)
  ]

-- ------------------------------------------------------------ emission

utf8Bytes :: String -> Either String BS.ByteString
utf8Bytes text = case encodeUtf8 text of
  Left why -> refuse ("UTF-8 encoding refused: " ++ why)
  Right bytes -> Right bytes

-- | Validate one envelope and emit its class, link manifest and
-- optional entry record as @(path, bytes)@ rows.
packageEnvelope :: PackagedEnvelope -> Either String [(String, BS.ByteString)]
packageEnvelope env = do
  _ <- checkEnvelopeHead env
  cafs <- cafRegistrations env
  let spec = ModuleCodeSpec
        { mcsClassName = peOwner env
        , mcsMethods = peMethods env
        , mcsPublicInfoNames = Map.fromList (publicInfoNames env)
        , mcsBodyLiterals = peBodyLiterals env
        , mcsCafs = cafs
        }
  classBytes <- case writeModuleCodeClass spec of
    Left why -> refuse ("class emission refused: " ++ why)
    Right bytes -> Right bytes
  linkBytes <- utf8Bytes (renderJson (encodeLinkManifest env))
  entryRows <- case peEntry env of
    Nothing -> Right []
    Just entry -> do
      entryBytes <- utf8Bytes (renderJson (encodeEntryRecord entry))
      Right [("META-INF/ghcjvm/entry.json", entryBytes)]
  Right
    ( [ (peOwner env ++ ".class", classBytes)
      , (peOwner env ++ ".link.json", linkBytes)
      ]
      ++ entryRows
    )

-- | Package envelopes into one deterministic executable JAR: the
-- manifest (when @mMain@ is given) opens the archive, entries travel
-- sorted by path, and any duplicate path refuses.
packageEnvelopesToJar :: Maybe String -> [PackagedEnvelope] -> Either String BS.ByteString
packageEnvelopesToJar mMain envs = do
  check (not (null envs)) "empty envelope list"
  let carriers = [entry | env <- envs, Just entry <- [peEntry env]]
  check (length carriers <= 1) "more than one entry-carrying envelope"
  rows <- concat <$> mapM packageEnvelope envs
  let paths = map fst rows
  check (length (nub paths) == length paths) "duplicate generated path across envelopes"
  case writeJar mMain (sortOn fst rows) of
    Left why -> refuse ("jar packaging refused: " ++ why)
    Right bytes -> Right bytes

-- ------------------------------------------------------------ hello envelope

-- | The pinned callable-import triple in document order: the
-- executable runtime import contract 'ModuleTailLower' lowers
-- against, mirrored here so the tables need no heavy closure.
helloImportWants :: [LM.Identity]
helloImportWants =
  [ LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackCString#" "v" Nothing Nothing
  , LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing
  , LM.Identity "binding" "ghc-internal" "GHC.Internal.TopHandler" "runMainIO1" "v" Nothing Nothing
  ]

-- | The four scaffold statics in first-use order across @b0@..@b4@.
helloStaticWants :: [LM.Identity]
helloStaticWants =
  [ LM.Identity "binding" "main" "Main" "main3" "v" Nothing Nothing
  , LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing
  , LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing
  , LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing
  ]

-- | Build the Hello envelope in pure Haskell from its real bound
-- JSTG document: lower the five tail closures through
-- 'ModuleTailLower' and extract the manifest tables (bindings,
-- import rows, static rows, constructors, static definitions, data
-- bindings and the @:Main.main@ entry) from the same document, so
-- the class, link manifest and entry record all describe the
-- identical lowering.
helloPackagedEnvelope :: String -> String -> AstDoc -> Either String PackagedEnvelope
helloPackagedEnvelope docHash srcHash doc = do
  checkHex "doc_sha256" docHash
  checkHex "source_sha256" srcHash
  importsTable <- case helloCallableIdentities doc of
    Left why -> refuse ("callable imports refused: " ++ why)
    Right ids -> Right ids
  check (importsTable == helloImportWants) "imports table is not the pinned callable triple"
  _ <- case resolveTailTables doc importsTable helloStaticWants of
    Left why -> refuse ("tail tables refused: " ++ why)
    Right tables -> Right tables
  methods <- case lowerHelloTailCalls docHash srcHash doc importsTable helloStaticWants of
    Left why -> refuse ("tail lowering refused: " ++ why)
    Right lowered -> Right lowered
  classified <- classifyHelloDoc doc
  ctors <- helloCtors doc
  bindings <- helloBindings ctors classified
  importRows <- helloImportRows doc classified importsTable
  staticDefs <- helloStaticDefs doc classified ctors
  let staticRows =
        [LM.StaticEntry ident (helloStaticKind doc classified ident) | ident <- helloStaticWants]
      dataBindings =
        [ident | HelloString ident _ <- classified]
          ++ [ident | HelloStatic ident _ _ <- classified]
  entryId <- helloEntry methods
  entryLabel <- helloEntryLabel methods entryId
  Right PackagedEnvelope
    { peUnit = astUnit doc
    , peModule = astModule doc
    , peOwner = tailOwner
    , peDocHash = docHash
    , peSrcHash = srcHash
    , peMethods = methods
    , peImports = importsTable
    , peStatics = helloStaticWants
    , peDataBindings = dataBindings
    , peBindings = bindings
    , peImportRows = importRows
    , peStaticRows = staticRows
    , peCtors = ctors
    , peStaticDefs = staticDefs
    , peBodyLiterals = []
    , peNonPublicLabels = []
    , peEntry = Just (astModule doc, entryId, entryLabel)
    }

-- | One classified top-level item: a string with its bytes, a
-- closure with its update flag, formals, declared result spellings
-- and body, or a constructor right-hand side.
data HelloBinding
  = HelloString LM.Identity String
  | HelloCode LM.Identity String [AstBinder] [String] AstExpr
  | HelloStatic LM.Identity LM.Identity [AstArg]
  deriving (Eq, Show)

helloIdent :: HelloBinding -> LM.Identity
helloIdent binding = case binding of
  HelloString ident _ -> ident
  HelloCode ident _ _ _ _ -> ident
  HelloStatic ident _ _ -> ident

-- | Full identity plus carried ordinal/parent for one top-level
-- binder. Only named global value binders can be named in any table.
topIdent :: AstBinder -> Either String LM.Identity
topIdent binder = case binderIdent binder of
  AstIdent BindingEntity (Just unit) (Just modul) ns name parent ordNum
    | not (null unit)
    , not (null modul)
    , not (null name)
    , not (null ns) ->
        Right (LM.Identity "binding" unit modul name ns (fmap fromInteger ordNum) parent)
  _ -> refuse "top-level binder is not a named global value"

classifyHelloDoc :: AstDoc -> Either String [HelloBinding]
classifyHelloDoc doc = mapM classify (astItems doc)
  where
    classify item = case item of
      AstString binder bytes -> do
        ident <- topIdent binder
        Right (HelloString ident bytes)
      AstBindGroup False [AstBind binder rhs] -> do
        ident <- topIdent binder
        case rhs of
          AstClosure update _ _ args body reps _ -> case reps of
            Just spells ->
              Right (HelloCode ident update args (map repSpelling spells) body)
            Nothing ->
              refuse "closure without declared result representations"
          AstConRhs _ con args _ -> do
            conIdent <- ctorRef con
            Right (HelloStatic ident conIdent args)
      AstBindGroup True _ -> refuse "recursive group has no envelope row"
      _ -> refuse "envelope expects singleton bind groups and string items only"

-- | Identity of a reference that must name a table entry: locals
-- carry no unit or module and refuse; constructor references keep
-- the constructor entity; tycon references refuse.
globalRef :: String -> AstIdent -> Either String LM.Identity
globalRef ctx ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) ns name parent ordNum
    | not (null unit)
    , not (null modul) ->
        Right (LM.Identity "binding" unit modul name ns (fmap fromInteger ordNum) parent)
  AstIdent ConstructorEntity (Just unit) (Just modul) ns name parent ordNum
    | not (null unit)
    , not (null modul) ->
        Right (LM.Identity "constructor" unit modul name ns (fmap fromInteger ordNum) parent)
  _ -> refuse (ctx ++ " is not a named global binding or constructor")

-- | Constructor identity from a constructor-entity reference.
ctorRef :: AstIdent -> Either String LM.Identity
ctorRef ident = case ident of
  AstIdent ConstructorEntity (Just unit) (Just modul) ns name parent ordNum
    | not (null unit)
    , not (null modul) ->
        Right (LM.Identity "constructor" unit modul name ns (fmap fromInteger ordNum) parent)
  _ -> refuse "constructor reference is not a named global constructor"

-- | Scope key of one identifier: local name, namespace and ordinal.
scopeKey :: AstIdent -> (String, String, Maybe Integer)
scopeKey ident = (identName ident, identNamespace ident, identOrdinal ident)

-- | Per-formal physical representation spellings: a formal with no
-- declared representations is VOID and contributes no word; more
-- than one representation refuses.
formalReps :: LM.Identity -> [AstBinder] -> Either String [String]
formalReps ident args = concat <$> mapM one args
  where
    one binder = case binderReps binder of
      [] -> Right []
      [rep] -> Right [repSpelling rep]
      _ -> refuse ("formal without exactly one representation: " ++ LM.prettyIdentity ident)

-- | Manifest binding rows for all document bindings in document
-- order: code rows take kind, label, arity and representation lists
-- from the binder and closure records; string items are address rows
-- with the validated bytes; constructor right-hand sides are static
-- rows resolving through the static definition table.
helloBindings :: [LM.Constructor] -> [HelloBinding] -> Either String [LM.Binding]
helloBindings ctors classified = go (0 :: Integer) classified
  where
    go _ [] = Right []
    go label (binding : rest) = case binding of
      HelloString ident bytes ->
        (addrRow ident bytes :) <$> go label rest
      HelloStatic ident con args -> do
        sargs <- mapM (helloStaticArg addrIds ctorIds bindingIds) args
        let refs = nub (con : [arg | LM.ArgStatic arg _ <- sargs])
        mapM_ requireTop refs
        (staticRow ident refs :) <$> go label rest
      HelloCode ident update formals resultReps body -> do
        refs <- helloRefs formals body
        row <- codeRow label ident update formals resultReps refs
        (row :) <$> go (label + 1) rest
    addrIds = [ident | HelloString ident _ <- classified]
    ctorIds = map LM.ctorId ctors
    bindingIds = map helloIdent classified
    addrRow ident bytes = LM.Binding
      { LM.bindingId = ident
      , LM.bindingRefs = []
      , LM.bindingKind = LM.KindAddr
      , LM.bindingLabel = Nothing
      , LM.bindingArity = Nothing
      , LM.bindingArgReps = Nothing
      , LM.bindingResultReps = Nothing
      , LM.bindingBytes = Just bytes
      , LM.bindingRefusal = Nothing
      }
    staticRow ident refs = LM.Binding
      { LM.bindingId = ident
      , LM.bindingRefs = refs
      , LM.bindingKind = LM.KindStatic
      , LM.bindingLabel = Nothing
      , LM.bindingArity = Nothing
      , LM.bindingArgReps = Nothing
      , LM.bindingResultReps = Nothing
      , LM.bindingBytes = Nothing
      , LM.bindingRefusal = Nothing
      }
    codeRow codeLabel ident update formals resultReps refs =
      case (update, formals) of
        ("updatable", []) -> Right (LM.Binding
          { LM.bindingId = ident
          , LM.bindingRefs = refs
          , LM.bindingKind = LM.KindCaf
          , LM.bindingLabel = Just (fromInteger codeLabel)
          , LM.bindingArity = Nothing
          , LM.bindingArgReps = Nothing
          , LM.bindingResultReps = Nothing
          , LM.bindingBytes = Nothing
          , LM.bindingRefusal = Nothing
          })
        ("reentrant", _ : _) -> do
          spells <- formalReps ident formals
          Right (LM.Binding
            { LM.bindingId = ident
            , LM.bindingRefs = refs
            , LM.bindingKind = LM.KindFunction
            , LM.bindingLabel = Just (fromInteger codeLabel)
            , LM.bindingArity = Just (length formals)
            , LM.bindingArgReps = Just spells
            , LM.bindingResultReps = Just resultReps
            , LM.bindingBytes = Nothing
            , LM.bindingRefusal = Nothing
            })
        _ -> refuse ("closure kind is outside the envelope scope: " ++ LM.identityKey ident)
    requireTop ref =
      check (not (null (LM.identUnit ref)) && not (null (LM.identModule ref)))
        ("reference without enclosing module: " ++ LM.prettyIdentity ref)

-- | All variable identities mentioned by value positions in one
-- tail body: the callee plus the variable spine, minus the erased
-- @void#@ value. Binders bind, never reference.
helloRefs :: [AstBinder] -> AstExpr -> Either String [LM.Identity]
helloRefs formals body = case body of
  AstApp fun args -> do
    let bound = map (scopeKey . binderIdent) formals
        vars = fun : [var | AstVar var <- args]
        fresh = [var | var <- vars, scopeKey var `notElem` bound]
    nub . filter (/= voidIdentity) <$> mapM (globalRef "closure reference") fresh
  _ -> refuse "closure body is not a saturated application"

-- | Physical value representations of one argument: scoped formals
-- first, then sibling declared results, then external declared
-- spells. A VOID spelling contributes no word and is dropped.
helloValueRep
  :: [((String, String, Maybe Integer), [String])]
  -> [(String, [String])]
  -> [(String, [String])]
  -> AstArg
  -> Either String [String]
helloValueRep scope tops exts arg = case arg of
  AstLitArg _ -> refuse "tail argument is not a variable"
  AstVar var -> case lookup (scopeKey var) scope of
    Just [rep] -> Right [rep]
    Just [] -> Right []
    Just _ -> refuse "scoped binder without exactly one representation"
    Nothing -> do
      ident <- globalRef "call argument" var
      let key = LM.identityKey ident
      case lookup key tops of
        Just [rep] -> Right [rep]
        Just [] -> Right []
        Just _ -> refuse ("referenced binding without exactly one value representation: " ++ key)
        Nothing -> case lookup key exts of
          Just [rep] -> Right [rep]
          Just [] -> Right []
          Just _ -> refuse ("referenced external without exactly one representation: " ++ key)
          Nothing -> refuse ("call argument names nothing in scope: " ++ key)

-- | Import rows for the assembly imports in table order: each
-- callable import contributes the agreed call arity and argument
-- spellings plus the agreed result spellings, which must match the
-- external declaration.
helloImportRows
  :: AstDoc
  -> [HelloBinding]
  -> [LM.Identity]
  -> Either String [LM.Import]
helloImportRows doc classified importIds = do
  exts <- extReps doc
  let tops = [(LM.identityKey ident, reps) | (ident, reps) <- topReps classified]
      extRows = [(LM.identityKey ident, reps) | (ident, reps) <- exts]
  mapM (importRow extRows tops) importIds
  where
    importRow extRows tops ident = do
      let key = LM.identityKey ident
      declared <- case lookup key extRows of
        Just reps -> Right reps
        Nothing -> refuse ("import without a declared external: " ++ key)
      sites <- concat <$> mapM (callSites extRows tops key) classified
      case sites of
        [] -> refuse ("callable import without a call site: " ++ key)
        (first : rest) -> do
          mapM_ (agree key first) rest
          let (arity, argReps, expected) = first
          check (expected == declared)
            ("call result disagrees with the external declaration: " ++ key)
          Right (LM.Import ident (fromInteger arity) argReps (Just expected))
    agree key (arity, argReps, expected) (arity', argReps', expected')
      | arity == arity' && argReps == argReps' && expected == expected' = Right ()
      | otherwise = refuse ("call sites of one import disagree: " ++ key)
    callSites extRows tops key binding = case binding of
      HelloCode _ _ formals resultReps body -> case body of
        AstApp fun args -> do
          funIdent <- globalRef "call target" fun
          if LM.identityKey funIdent == key
            then do
              let scope =
                    [ (scopeKey (binderIdent formal), map repSpelling (binderReps formal))
                    | formal <- formals
                    ]
              argReps <- concat <$> mapM (helloValueRep scope tops extRows) args
              Right [(toInteger (length args), argReps, resultReps)]
            else Right []
        _ -> Right []
      _ -> Right []

-- | Declared result spellings per top-level identity key: a string
-- is an address value, a closure replays its declared results, a
-- constructor cell is a lifted reference.
topReps :: [HelloBinding] -> [(LM.Identity, [String])]
topReps classified = concatMap one classified
  where
    one binding = case binding of
      HelloString ident _ -> [(ident, ["addr"])]
      HelloCode ident _ _ resultReps _ -> [(ident, resultReps)]
      HelloStatic ident _ _ -> [(ident, ["lifted"])]

-- | Declared externals with their representation spells. A
-- missing declaration or a dead end refuses: the envelope never
-- defaults either.
extReps :: AstDoc -> Either String [(LM.Identity, [String])]
extReps doc = mapM convert (astExternals doc)
  where
    convert ext = do
      key <- globalRef "external declaration" (extIdent ext)
      check (extDead ext /= Just True)
        ("dead-end external is outside the envelope scope: " ++ LM.identityKey key)
      case extRepsOf ext of
        Just fields -> Right (key, map repSpelling fields)
        Nothing ->
          refuse ("external without declared representations: " ++ LM.identityKey key)
    extIdent (AstExternal ident _ _ _ _ _) = ident
    extDead (AstExternal _ _ _ _ _ deadEnd) = deadEnd
    extRepsOf (AstExternal _ _ _ _ reps _) = reps

-- | Static definition argument from a constructor argument: only
-- top-level references resolve (address, constructor, binding
-- pools). Literals have no static-argument shape here and refuse.
helloStaticArg :: [LM.Identity] -> [LM.Identity] -> [LM.Identity] -> AstArg -> Either String LM.StaticArg
helloStaticArg addrIds ctorIds bindingIds arg = case arg of
  AstVar var -> do
    ident <- globalRef "static argument" var
    let key = LM.identityKey ident
        member pool = key `elem` map LM.identityKey pool
    if member addrIds
      then Right (LM.ArgStatic ident "addr")
      else if member ctorIds
        then Right (LM.ArgStatic ident "constructor")
        else if member bindingIds
          then Right (LM.ArgStatic ident "binding")
          else refuse ("static argument names no pool: " ++ key)
  AstLitArg _ -> refuse "constructor argument literal has no static-argument shape"

-- | Tycon identity from a tycon-entity reference.
tyconRef :: AstIdent -> Either String LM.Identity
tyconRef ident = case ident of
  AstIdent TyconEntity (Just unit) (Just modul) ns name parent ordNum
    | not (null unit)
    , not (null modul) ->
        Right (LM.Identity "tycon" unit modul name ns (fmap fromInteger ordNum) parent)
  _ -> refuse "tycon reference is not a named global tycon"

-- | Declared constructors with their tags and field
-- representations. Unboxed layouts are well-formed but outside the
-- envelope scope and refuse; every boxed constructor's tycon is
-- declared with a matching tag.
helloCtors :: AstDoc -> Either String [LM.Constructor]
helloCtors doc = do
  tyconTable <- mapM convertTycon (astTycons doc)
  ctors <- mapM convert (astConstructors doc)
  mapM_ (checkTycon tyconTable) ctors
  Right ctors
  where
    convert (AstConstructor ident _ tag _ layout) = do
      con <- ctorRef ident
      reps <- case layout of
        FieldReps fields -> Right (map repSpelling fields)
        UnboxedLayout kind ->
          refuse ("unboxed constructor layout is outside the envelope scope: " ++ kind)
      Right (LM.Constructor con (fromInteger tag) reps)
    convertTycon (AstTycon ident entries) = do
      con <- tyconRef ident
      tags <- mapM convertEntry entries
      Right (LM.identityKey con, tags)
    convertEntry (ident, tag) = do
      con <- ctorRef ident
      Right (LM.identityKey con, tag)
    checkTycon table ctor = do
      tycon <- tyconOf ctor
      case lookup tycon table of
        Nothing -> refuse "constructor tycon is not declared"
        Just tags -> case lookup (LM.identityKey (LM.ctorId ctor)) tags of
          Just tag | tag == toInteger (LM.ctorTag ctor) -> Right ()
          _ -> refuse "constructor tag disagrees with its tycon table entry"
    tyconOf ctor = do
      let keyOf cid = fmap LM.identityKey (ctorRef cid)
          matches =
            [ LM.identityKey ident
            | AstConstructor cid tycon _ _ _ <- astConstructors doc
            , keyOf cid == Right (LM.identityKey (LM.ctorId ctor))
            , Right ident <- [tyconRef tycon]
            ]
      case matches of
        (key : _) -> Right key
        [] -> refuse "constructor lacks a declaration"

-- | Static definitions for the constructor right-hand sides carried
-- by the document. The constructor must be declared.
helloStaticDefs :: AstDoc -> [HelloBinding] -> [LM.Constructor] -> Either String [LM.StaticDef]
helloStaticDefs _ classified ctors = mapM staticDef statics
  where
    statics = [(ident, con, args) | HelloStatic ident con args <- classified]
    addrIds = [ident | HelloString ident _ <- classified]
    ctorIds = map LM.ctorId ctors
    bindingIds = map helloIdent classified
    staticDef (ident, con, args) = do
      check (LM.identityKey con `elem` map LM.identityKey ctorIds)
        ("static definition names an undeclared constructor: " ++ LM.identityKey con)
      staticArgs <- mapM (helloStaticArg addrIds ctorIds bindingIds) args
      Right (LM.StaticDef ident con staticArgs)

-- | Manifest statics-plan kind of one assembly static: address bytes
-- ride @addr@, an own @THUNK@ cell or an imported nullary thunk
-- rides @caf@, constructor-entity values retain @constructor@
-- precedence.
helloStaticKind :: AstDoc -> [HelloBinding] -> LM.Identity -> String
helloStaticKind doc rows target =
  case [binding | binding <- rows, helloIdent binding == target] of
    [HelloString _ _] -> "addr"
    [HelloCode _ "updatable" [] _ _] -> "caf"
    [_] -> "binding"
    [] | LM.identEntity target == "constructor" -> "constructor"
      | isNullaryThunk -> "caf"
      | otherwise -> "binding"
    _ -> "binding"
  where
    isNullaryThunk = case
      [ ()
      | AstExternal ident arity _ lf _ _ <- astExternals doc
      , arity == 0
      , lf == "thunk"
      , globalRef "static kind external" ident == Right target
      ] of
        [_] -> True
        _ -> False

-- | The whole-program entry is the single @:Main.main@ method
-- binding; libraries (no such binding) and ambiguity refuse.
helloEntry :: [FinishedMethod] -> Either String LM.Identity
helloEntry methods =
  case [binding | binding <- map fmBinding methods
                , LM.identModule binding == ":Main"
                , LM.identName binding == "main"] of
    [one] -> Right one
    _ -> refuse "entry is not exactly one :Main.main method binding"

-- | The entry label is the entry's method position in @b0@..@b4@
-- order, read off the methods, never hardcoded.
helloEntryLabel :: [FinishedMethod] -> LM.Identity -> Either String Int
helloEntryLabel methods entryId =
  case [label | (label, binding) <- zip [0 :: Int ..] (map fmBinding methods)
              , binding == entryId] of
    [label] -> Right label
    _ -> refuse "entry does not resolve to exactly one method label"
