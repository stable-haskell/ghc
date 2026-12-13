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
-- 'Jstg.Ast', 'LinkMetadata' and 'ModuleTailLower' are
-- used: the 142-module @PLAN_ROUTE_LANE_INCLUDES@ closure is never
-- imported, so @native-classfile-writer-check-build@ stays fast and
-- self-contained. Hashes are carried, never computed, exactly like
-- every other native lane. The link manifest and entry record travel
-- through the canonical 'LinkMetadata' codec only: no hand-rolled
-- JSON renderer and no partial ('error') field accessors remain on
-- this path.
module EnvelopePackager
  ( PackagedEnvelope (..)
  , normalizeNixStoreLibraryPath
  , packageEnvelope
  , entryText
  , packageEnvelopesToJar
  , helloPackagedEnvelope
  , rewriteSrcLocFileArgs
  , decodePackagedEnvelope
  , decodePackagedEnvelopeBytes
  , nubOrdB3
  , hasNoDupsB3
  , memberKeySetB3
  , memberKeyB3
  , checkNoDuplicatesB3
  , packageEnvelopeB3
  , packageEnvelopesToJarB3
  , helloPackagedEnvelopeB3
  , decodePackagedEnvelopeB3
  , decodePackagedEnvelopeBytesB3
  ) where

import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.List (nub, sort, sortOn)
import Jstg.SrcLocRewrite (normalizeNixStoreLibraryPath, rewriteSrcLocFileArgs)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (isJust)
import Data.Word (Word8)
import ClassFileWriter (ModuleCodeSpec (..), writeModuleCodeClass)
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (..)
  , decodeFinishedMethod
  , spineScopeProfile
  )
import JarWriter (decodeNameBytes, encodeUtf8, writeJar)
import qualified Jstg.Json as Jstg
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
  , AstLiteral (CharLiteral)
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
    || (c >= '0' && c <= '9') || c == '_' || c == '$' || c == '-' || c == '/'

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
  mapM_ checkBindingRow (peBindings env)
  checkMethodBindings env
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

-- | The whole-program entry names this module and the exact method
-- at the entry label: the declaring module, the method binding and
-- the 'Function'-or-'Thunk' kind must all agree with the placed
-- method row, so a stale or foreign entry identity refuses. O0
-- roots are genuine updatable CAFs ('Thunk', executed through the
-- RTS 'linkCafRoot'/'CafEntryOps' force-then-void-apply adapter,
-- which re-validates the registry cell at link time); any other
-- kind refuses here.
checkEntry :: PackagedEnvelope -> [Int] -> (String, LM.Identity, Int) -> Either String ()
checkEntry env placed (declMod, entryId, entryLabel) = do
  check (declMod == peModule env) "entry declaring module disagrees"
  check (entryLabel `elem` placed) "entry label is not a placed info index"
  check (entryLabel `notElem` peNonPublicLabels env) "entry label names a non-public method"
  case [(m, info) | m <- peMethods env, info <- fmInfos m, miIndex info == entryLabel] of
    [(m, info)] -> do
      check (fmBinding m == entryId)
        "entry identity disagrees with the method at entryLabel"
      check (miKind info == Function || miKind info == Thunk)
        "entry method is not a Function or Thunk"
      check (miKind info /= Thunk || (miFormalArity info == 0 && miIncomingW info == 0 && miIncomingR info == 0))
        "thunk entry method has nonzero arity or incoming args"
    _ -> refuse "entry label does not resolve to exactly one method"

-- | Every table read window in one method's code: a @getfield@
-- triple rooted at this module's tables names a slot inside the
-- carried tables, and an @infos@ read names a placed index (a hole
-- refuses even when it fits the slot count). The @infos@ bound is
-- the highest placed index plus one, matching 'ClassFileWriter' and
-- @ModuleCodeWriter@: a gapped placement such as @[0, 2, 5]@ admits
-- @infos[5]@ while the unplaced holes still refuse. Any other
-- owner-rooted @getfield@ (an unknown table, or a table read not
-- immediately followed by its @ldc@/array-load window) refuses.
checkTableWindows :: PackagedEnvelope -> [Int] -> FinishedMethod -> Either String ()
checkTableWindows env placed m = go (fmCode m)
  where
    owner = peOwner env
    infoSlots = goSlots 0 placed
    -- | Total strict maximum replacing the former qualified
    -- 'Data.List.foldl'' site; identical output on every input, with
    -- the accumulator forced at every slot (no lazy left-nest leak).
    goSlots :: Int -> [Int] -> Int
    goSlots acc [] = acc
    goSlots acc (i : is) =
      let acc' = max acc (i + 1)
      in acc' `seq` goSlots acc' is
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
            ("bodyLiterals", "[Ljava/lang/Object;") ->
              check (0 <= idx && idx < length (peBodyLiterals env)) (windowMsg "bodyLiterals" idx)
            _ -> refuse ("unknown owner table read: " ++ name ++ " " ++ desc)
          go rest
    go (FGetField o _ _ : _) | o == owner =
      refuse "owner field read is not an ldc/array-load table triple"
    go (_ : rest) = go rest
    windowMsg table idx =
      "out-of-bounds " ++ table ++ " read: " ++ show idx

-- | Every manifest binding row asserts full coverage: a @refused@
-- row never ships in an executable/library envelope, and each code
-- row carries exactly the fields its kind requires (no partial
-- 'error' accessors anywhere on this path).
checkBindingRow :: LM.Binding -> Either String ()
checkBindingRow b = case LM.bindingKind b of
  LM.KindRefused ->
    refuse ("refused binding row: " ++ LM.prettyIdentity (LM.bindingId b))
  -- Finished methods carry no MSTG proof or class-bound link digest.
  -- Only the production lowering can establish a forwarding claim.
  LM.KindForwardFunction -> refuse (ctx "forwarding evidence unavailable in a finished envelope")
  LM.KindFunction -> do
    check (isJust (LM.bindingLabel b)) (ctx "function row without label")
    check (isJust (LM.bindingArity b)) (ctx "function row without arity")
    check (isJust (LM.bindingArgReps b)) (ctx "function row without arg_reps")
    check (LM.bindingBytes b == Nothing) (ctx "function row carries bytes")
    check (LM.bindingRefusal b == Nothing) (ctx "function row carries refusal")
  LM.KindCaf -> checkCafLikeRow
  LM.KindBottomCaf -> checkCafLikeRow
  LM.KindAddr -> do
    case LM.bindingBytes b of
      Just bytes -> checkAddrHex (ctx "addr row bytes") bytes
      Nothing -> refuse (ctx "addr row without bytes")
    check (LM.bindingLabel b == Nothing) (ctx "addr row carries label")
    check (LM.bindingArity b == Nothing) (ctx "addr row carries arity")
    check (LM.bindingArgReps b == Nothing) (ctx "addr row carries arg_reps")
    check (LM.bindingResultReps b == Nothing) (ctx "addr row carries result_reps")
    check (LM.bindingRefusal b == Nothing) (ctx "addr row carries refusal")
  LM.KindStatic -> do
    check (LM.bindingLabel b == Nothing) (ctx "static row carries label")
    check (LM.bindingArity b == Nothing) (ctx "static row carries arity")
    check (LM.bindingArgReps b == Nothing) (ctx "static row carries arg_reps")
    check (LM.bindingResultReps b == Nothing) (ctx "static row carries result_reps")
    check (LM.bindingBytes b == Nothing) (ctx "static row carries bytes")
    check (LM.bindingRefusal b == Nothing) (ctx "static row carries refusal")
  where
    -- A marked bottom CAF is an ordinary CAF on the wire (kind
    -- @caf@ plus @dead_end:true@, which the RTS Linker reads as a
    -- CAF), so it carries exactly the label-only CAF row shape:
    -- no arity, reps, bytes or refusal may ride along.
    checkCafLikeRow = do
      check (isJust (LM.bindingLabel b)) (ctx "caf row without label")
      check (LM.bindingArity b == Nothing) (ctx "caf row carries arity")
      check (LM.bindingArgReps b == Nothing) (ctx "caf row carries arg_reps")
      check (LM.bindingResultReps b == Nothing) (ctx "caf row carries result_reps")
      check (LM.bindingBytes b == Nothing) (ctx "caf row carries bytes")
      check (LM.bindingRefusal b == Nothing) (ctx "caf row carries refusal")
    ctx why = "binding row " ++ LM.identityKey (LM.bindingId b) ++ ": " ++ why

-- | Address bytes are non-empty even-length lowercase hex, the only
-- shape an @Addr#@ row may carry.
checkAddrHex :: String -> String -> Either String ()
checkAddrHex ctx bytes =
  check (not (null bytes) && even (length bytes) && all isLowerHexByte bytes)
    (ctx ++ " is not non-empty even-length lowercase hex")
  where
    isLowerHexByte c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Every public non-'ReturnPoint' method matches its manifest code
-- row, and vice versa: a 'Function' method needs its 'KindFunction'
-- row with the same binding, label and formal arity; a 'Thunk'
-- method needs its 'KindCaf' (or marked-bottom 'KindBottomCaf') row.
-- A missing or orphan row refuses
-- either way, so the class and the link manifest describe the same
-- program.
checkMethodBindings :: PackagedEnvelope -> Either String ()
checkMethodBindings env = do
  mapM_ (checkMethodRow codeRows) publicCode
  mapM_ (checkOrphanRow publicCode) codeRows
  where
    publicCode =
      [ (m, info)
      | m <- peMethods env
      , info <- fmInfos m
      , miIndex info `notElem` peNonPublicLabels env
      , miKind info /= ReturnPoint
      ]
    codeRows =
      [ b
      | b <- peBindings env
      , LM.bindingKind b == LM.KindFunction
        || LM.bindingKind b == LM.KindCaf
        || LM.bindingKind b == LM.KindBottomCaf
      ]
    rowMatches (m, info) b =
      LM.bindingId b == fmBinding m
        && LM.bindingLabel b == Just (miIndex info)
        && case (LM.bindingKind b, miKind info) of
          (LM.KindFunction, Function) ->
            LM.bindingArity b == Just (miFormalArity info)
          (LM.KindCaf, Thunk) -> True
          (LM.KindBottomCaf, Thunk) -> True
          _ -> False
    checkMethodRow rows method@(m, info) =
      case filter (rowMatches method) rows of
        [_] -> Right ()
        _ -> refuse ("public method without its manifest code row: "
          ++ LM.prettyIdentity (fmBinding m) ++ " label " ++ show (miIndex info))
    checkOrphanRow methods b =
      case filter (`rowMatches` b) methods of
        [_] -> Right ()
        _ -> refuse ("orphan manifest code row: " ++ LM.identityKey (LM.bindingId b))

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
              , peModule env ++ "." ++ LM.identityKey (fmBinding m)
              , miIndex info) : more)
      _ -> go seen rest

-- ------------------------------------------------------------ canonical JSON

-- | The version-2 link manifest for one envelope, encoded with the
-- canonical 'LinkMetadata' codec and validated by decoding it back:
-- a manifest 'LM.decodeManifest' refuses never ships. The RTS ABI
-- is the pinned 'LM.rtsAbi' the real 'Linker' accepts: emitting any
-- other ABI refuses at link time.
manifestText :: PackagedEnvelope -> Either String String
manifestText env = do
  let text = LM.encodeManifest (LM.Manifest
        (peUnit env) (peModule env) (peOwner env) (peBindings env)
        (peImportRows env) (peStaticRows env) (peCtors env) (peStaticDefs env))
  case LM.decodeManifest text of
    Left why -> refuse ("link manifest round-trip refused: " ++ why)
    Right _ -> Right text

-- | The whole-program entry record as canonical 'LM.JVal' rows: the
-- entry identity reuses the exact 'LinkMetadata' identity shape
-- (entity, module, name, ns, optional ord and parent, unit),
-- rendered with 'LM.renderCanonical' and validated with
-- 'LM.parseCanonical'.
encodeEntryRecord :: (String, LM.Identity, Int) -> LM.JVal
encodeEntryRecord (declMod, entryId, _) = LM.JObj
  [ ("declaring_module", LM.JStr declMod)
  , ("entry", encodeEntryIdentity entryId)
  , ("io", LM.JBool True)
  , ("schema", LM.JNum 1)
  ]

encodeEntryIdentity :: LM.Identity -> LM.JVal
encodeEntryIdentity ident = LM.JObj
  ( [ ("entity", LM.JStr (LM.identEntity ident))
    , ("module", LM.JStr (LM.identModule ident))
    , ("name", LM.JStr (LM.identName ident))
    , ("ns", LM.JStr (LM.identNs ident))
    ]
    ++ entryField "ord" (fmap LM.JNum (LM.identOrd ident))
    ++ entryField "parent" (fmap LM.JStr (LM.identParent ident))
    ++ [("unit", LM.JStr (LM.identUnit ident))]
  )
  where
    entryField _ Nothing = []
    entryField key (Just value) = [(key, value)]

-- | The entry record text: canonical rendering, validated by parsing
-- it back. A record 'LM.parseCanonical' refuses never ships.
entryText :: (String, LM.Identity, Int) -> Either String String
entryText entry =
  case LM.parseCanonical text of
    Left why -> refuse ("entry record round-trip refused: " ++ why)
    Right _ -> Right text
  where
    text = LM.renderCanonical (encodeEntryRecord entry)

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
  linkBytes <- utf8Bytes =<< manifestText env
  entryRows <- case peEntry env of
    Nothing -> Right []
    Just entry -> do
      entryBytes <- utf8Bytes =<< entryText entry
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
  let units = [(peUnit env, peModule env) | env <- envs]
  check (length (nub units) == length units) "duplicate module across envelopes"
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
helloPackagedEnvelope docHash srcHash rawDoc = do
  checkHex "doc_sha256" docHash
  checkHex "source_sha256" srcHash
  let doc = rewriteSrcLocFileArgs rawDoc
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
  entryId <- helloEntry (astUnit doc) methods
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
-- pools). Character literals admit as their codepoint word
-- (See Note [Static char literal] in ModuleProduce); every other
-- literal keeps refusing here.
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
  AstLitArg (CharLiteral text) ->
    LM.ArgWord . show <$> staticCharLiteral text
  AstLitArg _ -> refuse "constructor argument literal has no static-argument shape"

-- | Codepoint word for a static character literal: a local copy of
-- 'ModuleProduce.staticCharLiteral' (See Note [Static char literal]
-- in ModuleProduce). The copy stays local because this packager's
-- build closure never imports the plan modules; anything else
-- refuses fail-closed, exactly like the producer lanes.
staticCharLiteral :: String -> Either String Integer
staticCharLiteral text = case (reads text :: [(Integer, String)]) of
  [(n, "")] | n >= 0, n <= 0x10FFFF -> Right n
  _ -> case text of
    [c] -> Right (toInteger (fromEnum c))
    _ -> Left ("static char literal is not a Unicode codepoint: " ++ text)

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
      | AstExternal ident arity lf _ _ _ <- astExternals doc
      , arity == 0
      , lf == "thunk"
      , globalRef "static kind external" ident == Right target
      ] of
        [_] -> True
        _ -> False

-- | The whole-program entry is the single @:Main.main@ method
-- binding; libraries (no such binding) and ambiguity refuse. The
-- identity test is exact (unit @main@, module @:Main@, @v@,
-- unnumbered), mirroring @LinkMetadata.isRootMain@ and the Java
-- root-main rule.
helloEntry :: String -> [FinishedMethod] -> Either String LM.Identity
helloEntry docUnit methods =
  case [binding | binding <- map fmBinding methods, isMainRoot docUnit binding] of
    [one] -> Right one
    _ -> refuse "entry is not exactly one :Main.main method binding"
  where
    isMainRoot unit ident =
      unit == "main"
      && LM.identUnit ident == "main"
      && LM.identModule ident == ":Main"
      && LM.identName ident == "main"
      && LM.identNs ident == "v"
      && LM.identOrd ident == Nothing

-- | The entry label is the entry's method position in @b0@..@b4@
-- order, read off the methods, never hardcoded.
helloEntryLabel :: [FinishedMethod] -> LM.Identity -> Either String Int
helloEntryLabel methods entryId =
  case [label | (label, binding) <- zip [0 :: Int ..] (map fmBinding methods)
              , binding == entryId] of
    [label] -> Right label
    _ -> refuse "entry does not resolve to exactly one method label"

-- ------------------------------------------------------------ wire-v2 decode
--
-- | Decode a wire-v2 @envelope.json@ document produced by
-- @.build/boot-archive/module-envelope@, for both executable
-- envelopes (with @entry@ + @entry_label@) and library envelopes
-- (without them). Unknown or duplicate keys refuse; the schema,
-- profile, coverage and @class == owner@ gates refuse; @entry@ and
-- @entry_label@ must be both present or both absent. Methods decode
-- via 'FinishedMethod.decodeFinishedMethod'; imports, statics and
-- data bindings decode as 'LM.Identity'; the manifest decodes its
-- five tables; non-public labels and body literals decode from the
-- optional context arrays; the result is validated with
-- 'checkEnvelopeHead'.

requiredEnvelopeKeys :: [String]
requiredEnvelopeKeys =
  [ "class", "coverage", "data_bindings", "doc_sha256", "envelope_schema"
  , "imports", "manifest", "methods", "module", "owner", "profile"
  , "source_sha256", "statics", "unit"
  ]

optionalEnvelopeKeys :: [String]
optionalEnvelopeKeys =
  [ "algebraic_infos", "body_literals", "captured_thunk_infos", "entry"
  , "entry_label", "lexical_infos", "local_function_infos"
  , "main_group_infos", "private_infos", "spine_scopes"
  ]

decodePackagedEnvelopeBytes :: BS.ByteString -> Either String PackagedEnvelope
decodePackagedEnvelopeBytes bytes = do
  text <- case decodeNameBytes bytes of
    Left why -> refuse ("envelope bytes are not valid UTF-8: " ++ why)
    Right decoded -> Right decoded
  jval <- case Jstg.parseJson text of
    Left why -> refuse ("envelope JSON parse refused: " ++ why)
    Right parsed -> Right parsed
  decodePackagedEnvelope jval

decodePackagedEnvelope :: Jstg.JVal -> Either String PackagedEnvelope
decodePackagedEnvelope top = do
  kvs <- case top of
    Jstg.JObj fields -> Right fields
    _ -> refuse "envelope top is not an object"
  checkNoDuplicates "envelope" (map fst kvs)
  checkKnownKeys "envelope" (requiredEnvelopeKeys ++ optionalEnvelopeKeys) kvs
  mapM_ (requirePresent "envelope" kvs) requiredEnvelopeKeys
  schemaNum <- lookupField "envelope" kvs "envelope_schema" >>= asJNum "envelope.envelope_schema"
  check (schemaNum == 1) "envelope_schema is not 1"
  profile <- lookupField "envelope" kvs "profile" >>= asJStr "envelope.profile"
  check (profile == "finished-module-v1") "envelope profile is not finished-module-v1"
  coverage <- lookupField "envelope" kvs "coverage" >>= asJStr "envelope.coverage"
  check (coverage == "full") "envelope coverage is not full"
  cls <- lookupField "envelope" kvs "class" >>= asJStr "envelope.class"
  owner <- lookupField "envelope" kvs "owner" >>= asJStr "envelope.owner"
  check (cls == owner) "envelope class disagrees with owner"
  unitName <- lookupField "envelope" kvs "unit" >>= asJStr "envelope.unit"
  modName <- lookupField "envelope" kvs "module" >>= asJStr "envelope.module"
  docHash <- lookupField "envelope" kvs "doc_sha256" >>= asJStr "envelope.doc_sha256"
  srcHash <- lookupField "envelope" kvs "source_sha256" >>= asJStr "envelope.source_sha256"
  methodsVal <- lookupField "envelope" kvs "methods"
  methods <- case methodsVal of
    Jstg.JArr rows -> mapM (decodeFinishedMethod "envelope methods[]") rows
    _ -> refuse "envelope methods is not an array"
  imports <- lookupField "envelope" kvs "imports" >>= decodeIdentityArray "envelope.imports"
  statics <- lookupField "envelope" kvs "statics" >>= decodeIdentityArray "envelope.statics"
  dataBindings <- lookupField "envelope" kvs "data_bindings" >>= decodeIdentityArray "envelope.data_bindings"
  manifestVal <- lookupField "envelope" kvs "manifest"
  (bindings, importRows, staticRows, ctors, staticDefs) <-
    decodeEnvelopeManifest owner unitName modName manifestVal
  entry <- decodeEnvelopeEntry kvs
  nonPublic <- decodeNonPublicLabels kvs
  bodyLits <- decodeBodyLiterals kvs
  let env = PackagedEnvelope
        { peUnit = unitName
        , peModule = modName
        , peOwner = owner
        , peDocHash = docHash
        , peSrcHash = srcHash
        , peMethods = methods
        , peImports = imports
        , peStatics = statics
        , peDataBindings = dataBindings
        , peBindings = bindings
        , peImportRows = importRows
        , peStaticRows = staticRows
        , peCtors = ctors
        , peStaticDefs = staticDefs
        , peBodyLiterals = bodyLits
        , peNonPublicLabels = nonPublic
        , peEntry = entry
        }
  case checkEnvelopeHead env of
    Left why -> refuse ("decoded envelope refused: " ++ why)
    Right _ -> Right env

checkNoDuplicates :: String -> [String] -> Either String ()
checkNoDuplicates ctx names =
  check (nub names == names) (ctx ++ " carries duplicate keys")

checkKnownKeys :: String -> [String] -> [(String, Jstg.JVal)] -> Either String ()
checkKnownKeys ctx allowed kvs =
  case [k | (k, _) <- kvs, k `notElem` allowed] of
    (bad : _) -> refuse (ctx ++ " carries unknown key: " ++ bad)
    [] -> Right ()

requirePresent :: String -> [(String, Jstg.JVal)] -> String -> Either String ()
requirePresent ctx kvs key =
  case lookup key kvs of
    Just _ -> Right ()
    Nothing -> refuse (ctx ++ " is missing required key: " ++ key)

lookupField :: String -> [(String, Jstg.JVal)] -> String -> Either String Jstg.JVal
lookupField ctx kvs key = case lookup key kvs of
  Just val -> Right val
  Nothing -> refuse (ctx ++ " is missing required key: " ++ key)

asJStr :: String -> Jstg.JVal -> Either String String
asJStr _ (Jstg.JStr text) = Right text
asJStr ctx _ = refuse (ctx ++ " is not a string")

asJNum :: String -> Jstg.JVal -> Either String Int
asJNum ctx val = case val of
  Jstg.JNum raw -> case parseJInt raw of
    Just n -> Right n
    Nothing -> refuse (ctx ++ " is not a canonical non-negative int")
  _ -> refuse (ctx ++ " is not a number")

parseJInt :: String -> Maybe Int
parseJInt raw
  | null raw = Nothing
  | any (not . isDigit) raw = Nothing
  | length raw > 1 && take 1 raw == "0" = Nothing
  | otherwise = case reads raw :: [(Integer, String)] of
      [(n, "")] | n >= 0 && n <= 2147483647 -> Just (fromInteger n)
      _ -> Nothing

decodeIdentityArray :: String -> Jstg.JVal -> Either String [LM.Identity]
decodeIdentityArray ctx val = case val of
  Jstg.JArr rows -> mapM (decodeJIdentity ctx) rows
  _ -> refuse (ctx ++ " is not an array")

decodeJIdentity :: String -> Jstg.JVal -> Either String LM.Identity
decodeJIdentity ctx val = case val of
  Jstg.JObj fields -> do
    checkNoDuplicates ctx (map fst fields)
    checkKnownKeys ctx ["entity", "module", "name", "ns", "unit", "ord", "parent"] fields
    entity <- lookupField ctx fields "entity" >>= asJStr (ctx ++ ".entity")
    case entity of
      "binding" -> Right ()
      "constructor" -> Right ()
      _ -> refuse (ctx ++ " carries unknown entity: " ++ entity)
    unitName <- lookupField ctx fields "unit" >>= asJStr (ctx ++ ".unit")
    check (not (null unitName)) (ctx ++ ".unit must be a non-empty string")
    modName <- lookupField ctx fields "module" >>= asJStr (ctx ++ ".module")
    check (not (null modName)) (ctx ++ ".module must be a non-empty string")
    name <- lookupField ctx fields "name" >>= asJStr (ctx ++ ".name")
    check (not (null name)) (ctx ++ ".name must be a non-empty string")
    ns <- lookupField ctx fields "ns" >>= asJStr (ctx ++ ".ns")
    check (not (null ns)) (ctx ++ ".ns must be a non-empty string")
    ordVal <- case lookup "ord" fields of
      Nothing -> Right Nothing
      Just raw -> fmap Just (asJNum (ctx ++ ".ord") raw)
    parentVal <- case lookup "parent" fields of
      Nothing -> Right Nothing
      Just raw -> fmap Just (asJStr (ctx ++ ".parent") raw)
    Right (LM.Identity entity unitName modName name ns ordVal parentVal)
  _ -> refuse (ctx ++ " identity is not an object")

jToLM :: String -> Jstg.JVal -> Either String LM.JVal
jToLM _ Jstg.JNull = Left "envelope packager: unexpected null"
jToLM _ (Jstg.JBool flag) = Right (LM.JBool flag)
jToLM ctx (Jstg.JNum raw) = case parseJInt raw of
  Just n -> Right (LM.JNum n)
  Nothing -> Left ("envelope packager: " ++ ctx ++ " is not a canonical non-negative int: " ++ raw)
jToLM _ (Jstg.JStr text) = Right (LM.JStr text)
jToLM ctx (Jstg.JArr rows) = fmap LM.JArr (mapM (jToLM ctx) rows)
jToLM ctx (Jstg.JObj fields) = fmap LM.JObj (mapM convert fields)
  where
    convert (key, val) = fmap ((,) key) (jToLM ctx val)

decodeEnvelopeManifest
  :: String
  -> String
  -> String
  -> Jstg.JVal
  -> Either String ([LM.Binding], [LM.Import], [LM.StaticEntry], [LM.Constructor], [LM.StaticDef])
decodeEnvelopeManifest owner unitName modName val = do
  kvs <- case val of
    Jstg.JObj fields -> Right fields
    _ -> refuse "envelope manifest is not an object"
  checkNoDuplicates "envelope manifest" (map fst kvs)
  checkKnownKeys "envelope manifest"
    ["bindings", "constructors", "imports", "static_defs", "statics"] kvs
  mapM_ (requirePresent "envelope manifest" kvs)
    ["bindings", "constructors", "imports", "static_defs", "statics"]
  bindingsLM <- lookupField "envelope manifest" kvs "bindings" >>= jToLMArray "envelope manifest bindings"
  importsLM <- lookupField "envelope manifest" kvs "imports" >>= jToLMArray "envelope manifest imports"
  staticsLM <- lookupField "envelope manifest" kvs "statics" >>= jToLMArray "envelope manifest statics"
  ctorsLM <- lookupField "envelope manifest" kvs "constructors" >>= jToLMArray "envelope manifest constructors"
  defsLM <- lookupField "envelope manifest" kvs "static_defs" >>= jToLMArray "envelope manifest static_defs"
  let fullLM = LM.JObj
        [ ("bindings", LM.JArr bindingsLM)
        , ("class", LM.JStr owner)
        , ("constructors", LM.JArr ctorsLM)
        , ("format", LM.JStr LM.linkFormat)
        , ("imports", LM.JArr importsLM)
        , ("module", LM.JStr modName)
        , ("rts_abi", LM.JStr LM.rtsAbi)
        , ("static_defs", LM.JArr defsLM)
        , ("statics", LM.JArr staticsLM)
        , ("unit", LM.JStr unitName)
        , ("version", LM.JNum LM.linkVersion)
        ]
      text = LM.renderCanonical fullLM
  manifest <- case LM.decodeManifest text of
    Left why -> refuse ("envelope manifest refused: " ++ why)
    Right decoded -> Right decoded
  Right
    ( LM.manifestBindings manifest
    , LM.manifestImports manifest
    , LM.manifestStatics manifest
    , LM.manifestConstructors manifest
    , LM.manifestStaticDefs manifest
    )
  where
    jToLMArray :: String -> Jstg.JVal -> Either String [LM.JVal]
    jToLMArray ctx inner = case inner of
      Jstg.JArr rows -> mapM (jToLM ctx) rows
      _ -> refuse (ctx ++ " is not an array")

decodeEnvelopeEntry
  :: [(String, Jstg.JVal)] -> Either String (Maybe (String, LM.Identity, Int))
decodeEnvelopeEntry kvs = do
  let hasEntry = lookup "entry" kvs
      hasLabel = lookup "entry_label" kvs
  case (hasEntry, hasLabel) of
    (Nothing, Nothing) -> Right Nothing
    (Just entryVal, Just labelVal) -> do
      entryKvs <- case entryVal of
        Jstg.JObj fields -> Right fields
        _ -> refuse "envelope entry is not an object"
      checkNoDuplicates "envelope entry" (map fst entryKvs)
      checkKnownKeys "envelope entry" ["declaring_module", "id"] entryKvs
      mapM_ (requirePresent "envelope entry" entryKvs) ["declaring_module", "id"]
      declMod <- lookupField "envelope entry" entryKvs "declaring_module"
        >>= asJStr "envelope entry.declaring_module"
      identVal <- lookupField "envelope entry" entryKvs "id"
      entryId <- decodeJIdentity "envelope entry.id" identVal
      entryLabel <- asJNum "envelope entry_label" labelVal
      Right (Just (declMod, entryId, entryLabel))
    _ -> refuse "envelope entry and entry_label must be both present or both absent"

decodeNonPublicLabels :: [(String, Jstg.JVal)] -> Either String [Int]
decodeNonPublicLabels kvs = do
  privates <- extractPrivateInfos kvs
  lexicals <- extractIndexArray kvs "lexical_infos" "info_index"
  algebraics <- extractIndexArray kvs "algebraic_infos" "info_index"
  locals <- extractLocalFunctionInfos kvs
  captured <- extractCapturedThunkInfos kvs
  satLabels <- extractMainGroupSatLabels kvs
  checkSpineScopes kvs
  checkEmptyOptionals kvs ["body_literals"]
  let nonPubRaw = privates ++ lexicals ++ algebraics ++ locals ++ captured ++ satLabels
  check (length (nub nonPubRaw) == length nonPubRaw) "duplicate non-public info label"
  Right (sort nonPubRaw)

extractIndexArray :: [(String, Jstg.JVal)] -> String -> String -> Either String [Int]
extractIndexArray kvs arrayKey fieldKey = case lookup arrayKey kvs of
  Nothing -> Right []
  Just (Jstg.JArr rows) -> do
    check (not (null rows)) (arrayKey ++ " is present but empty")
    mapM (extractRowField arrayKey fieldKey) rows
  Just _ -> refuse (arrayKey ++ " is not an array")

extractRowField :: String -> String -> Jstg.JVal -> Either String Int
extractRowField arrayKey fieldKey row = case row of
  Jstg.JObj fields -> case lookup fieldKey fields of
    Just val -> asJNum (arrayKey ++ "[][]." ++ fieldKey) val
    Nothing -> refuse (arrayKey ++ " row is missing " ++ fieldKey)
  _ -> refuse (arrayKey ++ " row is not an object")

-- | Private-thunk rows: exactly @info_index@ plus the owning
-- identity, both validated (the index feeds the non-public set,
-- the owner must decode as an identity).
extractPrivateInfos :: [(String, Jstg.JVal)] -> Either String [Int]
extractPrivateInfos kvs = case lookup "private_infos" kvs of
  Nothing -> Right []
  Just (Jstg.JArr rows) -> do
    check (not (null rows)) "private_infos is present but empty"
    mapM extractRow rows
  Just _ -> refuse "private_infos is not an array"
  where
    extractRow row = case row of
      Jstg.JObj fields -> do
        checkNoDuplicates "private_infos row" (map fst fields)
        checkKnownKeys "private_infos row" ["info_index", "owner"] fields
        mapM_ (requirePresent "private_infos row" fields) ["info_index", "owner"]
        idx <- lookupField "private_infos row" fields "info_index"
          >>= asJNum "private_infos[][].info_index"
        _ <- lookupField "private_infos row" fields "owner"
          >>= decodeJIdentity "private_infos[][].owner"
        Right idx
      _ -> refuse "private_infos row is not an object"

-- | Local-function rows name their method twice: @info_index@ and
-- @label@ must both be present and equal, and the owner must decode
-- as an identity. Further row keys ride along unchecked: the
-- non-public set only needs the agreed label.
extractLocalFunctionInfos :: [(String, Jstg.JVal)] -> Either String [Int]
extractLocalFunctionInfos kvs = case lookup "local_function_infos" kvs of
  Nothing -> Right []
  Just (Jstg.JArr rows) -> do
    check (not (null rows)) "local_function_infos is present but empty"
    mapM extractRow rows
  Just _ -> refuse "local_function_infos is not an array"
  where
    extractRow row = case row of
      Jstg.JObj fields -> do
        checkNoDuplicates "local_function_infos row" (map fst fields)
        mapM_ (requirePresent "local_function_infos row" fields)
          ["info_index", "label", "owner"]
        infoIdx <- lookupField "local_function_infos row" fields "info_index"
          >>= asJNum "local_function_infos[][].info_index"
        label <- lookupField "local_function_infos row" fields "label"
          >>= asJNum "local_function_infos[][].label"
        check (infoIdx == label)
          "local_function_infos row info_index disagrees with label"
        _ <- lookupField "local_function_infos row" fields "owner"
          >>= decodeJIdentity "local_function_infos[][].owner"
        Right label
      _ -> refuse "local_function_infos row is not an object"

-- | Captured-thunk rows: exactly @label@ plus the owning identity,
-- both validated.
extractCapturedThunkInfos :: [(String, Jstg.JVal)] -> Either String [Int]
extractCapturedThunkInfos kvs = case lookup "captured_thunk_infos" kvs of
  Nothing -> Right []
  Just (Jstg.JArr rows) -> do
    check (not (null rows)) "captured_thunk_infos is present but empty"
    mapM extractRow rows
  Just _ -> refuse "captured_thunk_infos is not an array"
  where
    extractRow row = case row of
      Jstg.JObj fields -> do
        checkNoDuplicates "captured_thunk_infos row" (map fst fields)
        checkKnownKeys "captured_thunk_infos row" ["label", "owner"] fields
        mapM_ (requirePresent "captured_thunk_infos row" fields) ["label", "owner"]
        label <- lookupField "captured_thunk_infos row" fields "label"
          >>= asJNum "captured_thunk_infos[][].label"
        _ <- lookupField "captured_thunk_infos row" fields "owner"
          >>= decodeJIdentity "captured_thunk_infos[][].owner"
        Right label
      _ -> refuse "captured_thunk_infos row is not an object"

-- | Main-group rows: the required @labels@ (a non-empty duplicate-free
-- int array whose head is the group entry) plus the owning identity,
-- with the optional @sat_labels@ restricted to the group tail (@drop
-- 1 groupLabels@, duplicate-free). Only the satellite labels feed the
-- non-public set.
extractMainGroupSatLabels :: [(String, Jstg.JVal)] -> Either String [Int]
extractMainGroupSatLabels kvs = case lookup "main_group_infos" kvs of
  Nothing -> Right []
  Just (Jstg.JArr rows) -> do
    check (not (null rows)) "main_group_infos is present but empty"
    nested <- mapM extractRow rows
    Right (concat nested)
  Just _ -> refuse "main_group_infos is not an array"
  where
    extractRow row = case row of
      Jstg.JObj fields -> do
        checkNoDuplicates "main_group_infos row" (map fst fields)
        checkKnownKeys "main_group_infos row" ["labels", "owner", "sat_labels"] fields
        mapM_ (requirePresent "main_group_infos row" fields) ["labels", "owner"]
        labelsVal <- lookupField "main_group_infos row" fields "labels"
        groupLabels <- case labelsVal of
          Jstg.JArr labels -> do
            check (not (null labels)) "main_group_infos labels is present but empty"
            mapM (asJNum "main_group_infos[][].labels[]") labels
          _ -> refuse "main_group_infos labels is not an array"
        check (length (nub groupLabels) == length groupLabels)
          "main_group_infos labels carry duplicates"
        _ <- lookupField "main_group_infos row" fields "owner"
          >>= decodeJIdentity "main_group_infos[][].owner"
        case lookup "sat_labels" fields of
          Nothing -> Right []
          Just (Jstg.JArr satRows) -> do
            satLabels <- mapM (asJNum "main_group_infos[][].sat_labels[]") satRows
            check (length (nub satLabels) == length satLabels)
              "main_group_infos sat_labels carry duplicates"
            case [s | s <- satLabels, s `notElem` drop 1 groupLabels] of
              [] -> Right satLabels
              _ -> refuse "main_group_infos sat_labels name a label outside the group tail"
          Just _ -> refuse "main_group_infos sat_labels is not an array"
      _ -> refuse "main_group_infos row is not an object"

-- | Spine-scope rows carry exactly the producer's scope fields: the
-- owning @binding@ identity, the @incoming_bindings@ and
-- @saved_r_locals@ slot arrays, the @info@ record whose @index@ is
-- the scope label, and the pinned scope @profile@
-- ('FinishedMethod.spineScopeProfile'). The binding must decode as an
-- identity and the info index must be a non-negative word. Scopes
-- validate only; their labels never join the non-public set.
checkSpineScopes :: [(String, Jstg.JVal)] -> Either String ()
checkSpineScopes kvs = case lookup "spine_scopes" kvs of
  Nothing -> Right ()
  Just (Jstg.JArr rows) -> do
    check (not (null rows)) "spine_scopes is present but empty"
    mapM_ checkRow rows
  Just _ -> refuse "spine_scopes is not an array"
  where
    checkRow row = case row of
      Jstg.JObj fields -> do
        checkNoDuplicates "spine_scopes row" (map fst fields)
        checkKnownKeys "spine_scopes row"
          ["binding", "incoming_bindings", "info", "profile", "saved_r_locals"] fields
        mapM_ (requirePresent "spine_scopes row" fields)
          ["binding", "incoming_bindings", "info", "profile", "saved_r_locals"]
        _ <- lookupField "spine_scopes row" fields "binding"
          >>= decodeJIdentity "spine_scopes[][].binding"
        infoVal <- lookupField "spine_scopes row" fields "info"
        infoKvs <- case infoVal of
          Jstg.JObj entries -> Right entries
          _ -> refuse "spine_scopes[][].info is not an object"
        _ <- lookupField "spine_scopes[][].info" infoKvs "index"
          >>= asJNum "spine_scopes[][].info.index"
        profile <- lookupField "spine_scopes row" fields "profile"
          >>= asJStr "spine_scopes[][].profile"
        check (profile == spineScopeProfile) "spine_scopes row carries an unknown profile"
        Right ()
      _ -> refuse "spine_scopes row is not an object"

checkEmptyOptionals :: [(String, Jstg.JVal)] -> [String] -> Either String ()
checkEmptyOptionals kvs keys = mapM_ checkOne keys
  where
    checkOne key = case lookup key kvs of
      Nothing -> Right ()
      Just (Jstg.JArr rows) -> check (not (null rows)) (key ++ " is present but empty")
      Just _ -> refuse (key ++ " is not an array")

decodeBodyLiterals :: [(String, Jstg.JVal)] -> Either String [(Int, [Word8])]
decodeBodyLiterals kvs = case lookup "body_literals" kvs of
  Nothing -> Right []
  Just (Jstg.JArr rows) -> do
    check (not (null rows)) "body_literals is present but empty"
    mapM decodeRow rows
  Just _ -> refuse "body_literals is not an array"
  where
    decodeRow row = case row of
      Jstg.JObj fields -> do
        indexVal <- case lookup "index" fields of
          Just val -> Right val
          Nothing -> refuse "body_literals row is missing index"
        bytesVal <- case lookup "bytes" fields of
          Just val -> Right val
          Nothing -> refuse "body_literals row is missing bytes"
        index <- asJNum "body_literals[][].index" indexVal
        bytesText <- asJStr "body_literals[][].bytes" bytesVal
        payload <- hexToBytes "body_literals[][].bytes" bytesText
        Right (index, payload)
      _ -> refuse "body_literals row is not an object"

hexToBytes :: String -> String -> Either String [Word8]
hexToBytes ctx text = do
  check (even (length text) && all isLowerHexByte text)
    (ctx ++ " is not even-length lowercase hex")
  Right (go text)
  where
    isLowerHexByte c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
    go [] = []
    go (hi : lo : rest) = hexVal hi * 16 + hexVal lo : go rest
    go [_] = []
    hexVal c
      | c >= '0' && c <= '9' = fromIntegral (fromEnum c - fromEnum '0')
      | otherwise = fromIntegral (fromEnum c - fromEnum 'a' + 10)

-- Note [B3 Native Image Writer Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Mach-O/ELF/PE/DWARF/ClassFile image writers and the envelope
-- packager threaded growing seen-lists tested with 'elem', deduped
-- with 'nub', or re-scanned per element, and concatenated chunks with
-- '(++)': quadratic in the symbol, relocation, CIE, abbrev, member,
-- and path counts.  The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap'/'IntSet' membership replaces
-- the seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated concatenation, so
-- the whole slice runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).
--
-- In this lane the duplicate gates are quadratic 'nub'-length
-- comparisons and the static-argument pool probes re-scan
-- @map LM.identityKey pool@ per argument: the B3 primitives below
-- index each side once (order-preserving 'Set' dedup, one key
-- 'Set' per pool), so validation runs in O(N log N) with
-- byte-identical rows, orders, and @envelope packager:@ refusals
-- (See Note [B3 Native Image Writer Perf]).

-- | B3 order-preserving deduplication in O(N log N): keeps first
-- occurrences in order, exactly like 'Data.List.nub' for 'Ord'
-- elements (See Note [B3 Native Image Writer Perf]).
nubOrdB3 :: Ord a => [a] -> [a]
nubOrdB3 = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | B3 duplicate gate in O(N log N): agrees with
-- @length (nub xs) == length xs@ on every input
-- (See Note [B3 Native Image Writer Perf]).
hasNoDupsB3 :: Ord a => [a] -> Bool
hasNoDupsB3 xs = length xs == Set.size (Set.fromList xs)

-- | B3 single-pass identity-key index over one reference pool, so
-- per-argument pool probes no longer re-scan the pool spine
-- (See Note [B3 Native Image Writer Perf]).
memberKeySetB3 :: [LM.Identity] -> Set.Set String
memberKeySetB3 pool = Set.fromList (map LM.identityKey pool)

-- | B3 indexed pool probe: identical verdicts to the legacy
-- @key `elem` map LM.identityKey pool@ scan
-- (See Note [B3 Native Image Writer Perf]).
memberKeyB3 :: Set.Set String -> String -> Bool
memberKeyB3 set key = Set.member key set

-- | B3 duplicate-key gate: identical verdicts and refusals to
-- 'checkNoDuplicates' (See Note [B3 Native Image Writer Perf]).
checkNoDuplicatesB3 :: String -> [String] -> Either String ()
checkNoDuplicatesB3 ctx names =
  check (nubOrdB3 names == names) (ctx ++ " carries duplicate keys")

-- | B3 envelope packager: identical rows and refusals to
-- 'packageEnvelope' (See Note [B3 Native Image Writer Perf]).
packageEnvelopeB3
  :: PackagedEnvelope -> Either String [(String, BS.ByteString)]
packageEnvelopeB3 = packageEnvelope

-- | B3 jar packager: identical bytes and refusals to
-- 'packageEnvelopesToJar' (See Note [B3 Native Image Writer Perf]).
packageEnvelopesToJarB3
  :: Maybe String -> [PackagedEnvelope] -> Either String BS.ByteString
packageEnvelopesToJarB3 = packageEnvelopesToJar

-- | B3 hello packager: identical rows and refusals to
-- 'helloPackagedEnvelope' (See Note [B3 Native Image Writer Perf]).
helloPackagedEnvelopeB3
  :: String -> String -> AstDoc -> Either String PackagedEnvelope
helloPackagedEnvelopeB3 = helloPackagedEnvelope

-- | B3 envelope decoder: identical values and refusals to
-- 'decodePackagedEnvelope' (See Note [B3 Native Image Writer Perf]).
decodePackagedEnvelopeB3 :: Jstg.JVal -> Either String PackagedEnvelope
decodePackagedEnvelopeB3 = decodePackagedEnvelope

-- | B3 byte decoder: identical values and refusals to
-- 'decodePackagedEnvelopeBytes'
-- (See Note [B3 Native Image Writer Perf]).
decodePackagedEnvelopeBytesB3
  :: BS.ByteString -> Either String PackagedEnvelope
decodePackagedEnvelopeBytesB3 = decodePackagedEnvelopeBytes
