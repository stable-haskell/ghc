-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained pure-Haskell JVM classfile writer for the
-- 'FinishedMethod' carrier: the Goal 0030 Step 2 decision. Magic
-- @0xCAFEBABE@, Java 25 (@major_version = 69@) bytes for one @ghcjvm.rts.Code@
-- subclass, with no @java@, @javac@ or @java.lang.classfile@ call.
--
-- The writer consumes finished methods ('FinishedMethod',
-- 'FinishedOp', 'MethodInfo', 'InfoKind' from @FinishedMethod@) and
-- replays them into the exact @Code@-subclass shapes the runnable
-- Class-File API reference writer owns (@ModuleCodeWriter.java@):
-- class flags @PUBLIC|FINAL|SUPER@, the four private final tables
-- (plus the conditional @bodyLiterals@ pool and @CafRegistry@
-- registration for full module specs),
-- the @(Info[],Object[],Info[])V@ constructor with per-entry
-- @Info.block@/@blockWithFormal@/@thunkBlock@ population, the
-- direct @info(int)@ read, the @run(int,Fiber)@ @tableswitch@
-- dispatcher with its @Fiber.fault@ default arm, and one private
-- @b\<label\>(Fiber)I@ worker per method replaying the @FinishedOp@
-- stream with resolved branch offsets, computed @max_stack@ and
-- @max_locals@, and a valid @StackMapTable@ in every method that
-- branches. Emission is deterministic: constant pool entries are
-- interned in traversal order and every byte is fixed by the input.
--
-- Anything malformed refuses with @Left@: empty/malformed internal
-- class names, descriptors other than @(Lghcjvm/rts/Fiber;)I@,
-- owners disagreeing with the class, out-of-range local slots
-- (loads outside @0..maxLocals-1@, stores below the receiver/fiber
-- pair or at/above @maxLocals@), unresolved branch targets,
-- duplicate labels, empty method lists, and unterminated code.
module ClassFileWriter
  ( writeCodeClass
  , writeModuleCodeClass
  , ModuleCodeSpec (..)
  , wave22bLinkingContract
  , admittedIndySetB3
  , isAdmittedIndyB3
  , writeCodeClassB3
  , writeModuleCodeClassB3
  ) where

import qualified Data.ByteString as BS
import Data.Bits (shiftR, (.&.))
import Data.Char (ord)
import Data.List (sortOn)
import ModuleFastPathMethods
  ( admittedIndySites
  , applyBootstrapOwner
  , bootstrapBsmDescriptor
  , cafBootstrapDescriptor
  , cafBootstrapMethod
  , cafBootstrapOwner
  , importBootstrapDescriptor
  , importBootstrapMethod
  , importBootstrapOwner
  , importSiteName
  , importSiteOk
  , isDirectDescriptor
  , isDirectWorkerDescriptor
  , isDirectWorkerName
  , isPureDescriptor
  , linkerCondyBootstrapDescriptor
  , linkerCondyBootstrapMethod
  , linkerCondyBootstrapOwner
  , linkerCondySiteOk
  , cafSiteOk
  , isUnboxedDescriptor
  , refInvokeStaticKind
  , workerSuffix
  )
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8)
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (..)
  )

-- ------------------------------------------------------------ public API

-- | Encode one @ghcjvm.rts.Code@ subclass: the internal class name
-- (such as @hs/main/ArithSample@) plus its finished worker
-- methods. Every method must be owned by the class and carry the
-- @(Lghcjvm/rts/Fiber;)I@ descriptor. The single threaded pass
-- interns pool entries in traversal order, so repeated emission of
-- the same inputs is byte-identical. This is the no-module-tables
-- form of 'writeModuleCodeClass': no public renames, no
-- @bodyLiterals@ field, no CAF registration.
writeCodeClass :: String -> [FinishedMethod] -> Either String BS.ByteString
writeCodeClass cls methods =
  writeModuleCodeClass (ModuleCodeSpec cls methods Map.empty [] [])

-- | Full module inputs: the worker methods plus the module-level
-- tables the reference writer joins from the module context
-- (@ModuleCodeWriter.java@): the public runtime names keyed by
-- placed info index, the dense uniquely-interned body-literal pool,
-- and the CAF registry slots @(staticsIndex, key, infoIndex)@.
data ModuleCodeSpec = ModuleCodeSpec
  { mcsClassName :: String
  , mcsMethods :: [FinishedMethod]
  , mcsPublicInfoNames :: Map.Map Int String
  , mcsBodyLiterals :: [(Int, [Word8])]
  , mcsCafs :: [(Int, String, Int)]
  } deriving (Show)

-- | Wave 22B linking contract (INV-RTS-003, -XX:AOTCache-clean).
-- The native writer keeps emitting legacy table loads plus
-- @ImportBootstrap@ sites by default, byte-identically; 'Loader' accepts
-- both those and the Java-only @LinkerCondyBootstrap@ condy /
-- @CafBootstrap@ indy plus direct @invokestatic@ workers. This predicate
-- pins the shared owner/method/descriptor contract so drift refuses.
wave22bLinkingContract :: Bool
wave22bLinkingContract =
  cafBootstrapOwner == "ghcjvm/rts/CafBootstrap"
    && cafBootstrapMethod == "bootstrap"
    && cafBootstrapDescriptor
      == "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/invoke/CallSite;"
    && linkerCondyBootstrapOwner == "ghcjvm/rts/LinkerCondyBootstrap"
    && linkerCondyBootstrapMethod == "bootstrap"
    && linkerCondyBootstrapDescriptor
      == "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/Object;"
    && cafSiteOk "u" "m" "s" "()Ljava/lang/Object;"
    && linkerCondySiteOk "u" "m" "s" "Lghcjvm/rts/Info;"
    && isDirectWorkerName "b0$direct"
    && isDirectWorkerDescriptor "(Lghcjvm/rts/Fiber;)I"

-- | Encode one @ghcjvm.rts.Code@ subclass with full module tables:
-- public info names rename the recorded entry names (non-public
-- positions and @ReturnPoint@ continuations keep theirs), a
-- non-empty body-literal pool gains the private final
-- @bodyLiterals@ field populated in @\<init\>@ exactly as
-- @BodyLiteralPoolEmitter.emit@, and CAF slots register through
-- @CafRegistry.RUNTIME.putIfAbsent@ after the @infos@ store. With
-- empty tables this emits exactly what 'writeCodeClass' emits.
writeModuleCodeClass :: ModuleCodeSpec -> Either String BS.ByteString
writeModuleCodeClass spec = do
  let cls = mcsClassName spec
      methods = mcsMethods spec
      pubNames = mcsPublicInfoNames spec
      lits = mcsBodyLiterals spec
      cafs = mcsCafs spec
      fields = fieldSpecs
        ++ [("bodyLiterals", "[Ljava/lang/Object;") | not (null lits)]
      allInfos = concatMap fmInfos methods
  validateClassName cls
  check (not (null methods)) "empty method list"
  -- Class-level u2 counts (methods_count, fields_count) must refuse
  -- overflow here, before any per-method work: masking them into
  -- two bytes would emit a classfile HotSpot rejects at load.
  check (length methods <= 65535) "method count exceeds 65535"
  check (length fields <= 65535) "field count exceeds 65535"
  mapM_ (validateMethod cls) methods
  let names = map fmName methods
  check (hasNoDups names) "duplicate method name"
  -- Fast-path siblings share their base entry's dispatch identity:
  -- @run@ dispatches base @b\<N\>@ workers only, while @b\<N\>$direct@
  -- and @b\<N\>$pure@ ride the same info index as extra methods.
  -- A sibling without its base worker refuses: an orphan entrypoint
  -- would never be reachable through @Info.directEntry@. The suffix
  -- check comes first because 'isWorkerName' also admits '$'
  -- (historical label charset), so siblings would otherwise
  -- partition as base workers and collide on dispatch labels.
  let isBaseMethod m = case workerSuffix (fmName m) of
        Just (_, "") -> True
        _ -> False
      baseMethods = [m | m <- methods, isBaseMethod m]
      fastMethods = [m | m <- methods, not (isBaseMethod m)]
      baseIdxs = [miIndex i | m <- baseMethods, i <- fmInfos m]
  mapM_ (checkSibling baseIdxs) fastMethods
  vals <- mapM dispatchValue baseMethods
  check (hasNoDupsInt vals) "duplicate dispatch label"
  validatePublicNames allInfos pubNames
  validateBodyLiterals lits
  validateCafs allInfos cafs
  let bsmNames = collectIndyBootstraps methods
      importBsms = collectImportBootstraps methods
      bsmTables = BsmTables
        { applySlots = Map.fromList (zip bsmNames [0 ..])
        , importSlots = Map.fromList (zip importBsms [length bsmNames ..])
        }
  (cp1, ctor) <- emitConstructor cls pubNames lits cafs emptyCP methods
  (cp2, infoM) <- emitInfoLookup cls cp1
  (cp3, runM) <- emitRun cls cp2 baseMethods vals
  (cp4, workers) <- threadWorkers bsmTables cls cp3 methods
  (cp5, fieldBytes) <- buildFields fields cp4
  (cp6, methodBytes) <- buildMethods cp5 (ctor : infoM : runM : workers)
  (cp7, bsmAttrBytes, bsmAttrCount) <- buildBootstrapMethods bsmNames importBsms cp6
  let (cp8, thisIdx) = cpClass cls cp7
      (cp9, superIdx) = cpClass superClass cp8
  check (cpNext cp9 <= 65535) "constant pool overflow"
  mapM_ checkUtf8Length (utf8Texts cp9)
  let header =
        [0xca, 0xfe, 0xba, 0xbe] ++ u2 0 ++ u2 69
          ++ u2 (cpCount cp9) ++ serializeCP cp9
          ++ u2 0x0031 ++ u2 thisIdx ++ u2 superIdx
          ++ u2 0
          ++ u2 (length fields) ++ fieldBytes
          ++ u2 (1 + 2 + length workers) ++ methodBytes
          ++ u2 bsmAttrCount ++ bsmAttrBytes
  Right (BS.pack header)
  where
    check :: Bool -> String -> Either String ()
    check cond msg = if cond then Right () else Left ("classfile writer: " ++ msg)
    checkSibling :: [Int] -> FinishedMethod -> Either String ()
    checkSibling baseIdxs m = case fmInfos m of
      (info : _) ->
        check (miIndex info `elem` baseIdxs)
          ("orphan fast-path sibling without a base worker: " ++ fmName m)
      [] -> Left ("classfile writer: method without infos: " ++ fmName m)
    threadWorkers :: BsmTables -> String -> CP -> [FinishedMethod] -> Either String (CP, [BuiltMethod])
    threadWorkers _ _ cp [] = Right (cp, [])
    threadWorkers tables c cp (m : rest) = do
      (cp1, built) <- emitMethodCode tables c cp m
      (cp2, others) <- threadWorkers tables c cp1 rest
      Right (cp2, built : others)
    buildFields :: [(String, String)] -> CP -> Either String (CP, [Word8])
    buildFields specs cp =
      let (cp', revChunks) = foldLeftStrict buildOne (cp, []) specs
      in Right (cp', concat (reverse revChunks))
      where
        -- Field bytes accumulate in reverse and concatenate once, so
        -- serializing @f@ fields is @O(total bytes)@ instead of
        -- @O(f * total bytes)@ with no suspended left-nest thunk
        -- chain; the flattened order is unchanged.
        buildOne :: (CP, [[Word8]]) -> (String, String) -> (CP, [[Word8]])
        buildOne (c, revChunks) fieldSpec =
          let (c1, bytes) = buildField c fieldSpec
          in (c1, bytes : revChunks)
    buildMethods :: CP -> [BuiltMethod] -> Either String (CP, [Word8])
    buildMethods cp bms = do
      -- Per-method byte chunks accumulate in reverse and concatenate
      -- once, so serializing @m@ methods is @O(total bytes)@ instead
      -- of @O(m * total bytes)@; the flattened order is unchanged.
      (c, revChunks) <- foldLeftStrict buildOne (Right (cp, [])) bms
      Right (c, concat (reverse revChunks))
      where
        buildOne :: Either String (CP, [[Word8]]) -> BuiltMethod -> Either String (CP, [[Word8]])
        buildOne acc bm = do
          (c, revChunks) <- acc
          checkBuilt bm
          let (c1, bytes1) = buildMethod c bm
          Right (c1, bytes1 : revChunks)
        -- | Every @u2@-sized method field refuses overflow instead of
        -- silently truncating: @max_stack@, @max_locals@ and
        -- @code_length@ all travel as two bytes on the wire.
        checkBuilt :: BuiltMethod -> Either String ()
        checkBuilt bm = do
          let ctx = "classfile writer method(" ++ bmName bm ++ ")"
              unless :: Bool -> Either String () -> Either String ()
              unless cond act = if cond then Right () else act
          unless (0 <= bmMaxStack bm && bmMaxStack bm <= 65535)
            (Left (ctx ++ ": max_stack exceeds 65535"))
          unless (0 <= bmMaxLocals bm && bmMaxLocals bm <= 65535)
            (Left (ctx ++ ": max_locals exceeds 65535"))
          unless (length (bmCodeBytes bm) <= 65535)
            (Left (ctx ++ ": code_length exceeds 65535"))
    utf8Texts :: CP -> [String]
    utf8Texts cp = [text | KUtf8 text <- Map.keys (cpEntries cp)]
    checkUtf8Length :: String -> Either String ()
    checkUtf8Length text =
      check (length (utf8Bytes text) <= 65535)
        ("utf8 constant exceeds 65535 bytes: " ++ take 32 text)

-- | The four module tables, in reference order.
fieldSpecs :: [(String, String)]
fieldSpecs =
  [ ("infos", "[Lghcjvm/rts/Info;")
  , ("imports", "[Lghcjvm/rts/Info;")
  , ("statics", "[Ljava/lang/Object;")
  , ("cons", "[Lghcjvm/rts/Info;")
  ]

superClass :: String
superClass = "ghcjvm/rts/Code"

fiberClass :: String
fiberClass = "ghcjvm/rts/Fiber"

infoClass :: String
infoClass = "ghcjvm/rts/Info"

-- | Order-preserving duplicate removal: the exact output of
-- 'Data.List.nub' (first occurrences in order) in @O(n log n)@
-- via 'Data.Set' instead of @O(n^2)@. Only 'Set' operations in
-- the Stage 2 shim ('empty', 'member', 'insert') are used, so
-- Stage 1 and Stage 2 emit identical bytes.
ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Pairwise-distinctness checks in @O(n log n)@: the exact
-- predicates the @length (nub xs) == length xs@ forms below used
-- to express, without the @O(n^2)@ spine.
hasNoDups :: Ord a => [a] -> Bool
hasNoDups xs = Set.size (Set.fromList xs) == length xs

-- | 'hasNoDups' for 'Int' keys via 'Data.IntSet'.
hasNoDupsInt :: [Int] -> Bool
hasNoDupsInt xs = IntSet.size (IntSet.fromList xs) == length xs

-- | Order-preserving duplicate removal keeping the LAST occurrence
-- with each offset (the exact output of the local @dedupeFrames@ /
-- @dedupeOffsets@ helpers below) in @O(n log n)@ via 'Data.IntSet'
-- instead of @O(n^2)@: sweep right-to-left keeping first-seen,
-- then restore order.
dedupeKeepLastOffset :: [(Int, FlowState)] -> [(Int, FlowState)]
dedupeKeepLastOffset xs = reverse (go IntSet.empty (reverse xs))
  where
    go _ [] = []
    go seen ((off, st) : rest)
      | off `IntSet.member` seen = go seen rest
      | otherwise = (off, st) : go (IntSet.insert off seen) rest

-- | One finished method ready to serialize.
data BuiltMethod = BuiltMethod
  { bmFlags :: Int
  , bmName :: String
  , bmDesc :: String
  , bmMaxStack :: Int
  , bmMaxLocals :: Int
  , bmCodeBytes :: [Word8]
  , bmFrameBytes :: Maybe [Word8]
  }

-- | A field: flags @PRIVATE|FINAL@, no attributes.
buildField :: CP -> (String, String) -> (CP, [Word8])
buildField cp (name, desc) =
  let (cp1, nameIdx) = cpUtf8 name cp
      (cp2, descIdx) = cpUtf8 desc cp1
  in (cp2, u2 0x0012 ++ u2 nameIdx ++ u2 descIdx ++ u2 0)

-- | Zero-based @BootstrapMethods@ slots: @ApplyBootstrap@ entries
-- keep the existing order (modules without imports stay
-- bit-identical), followed by @ImportBootstrap@ entries in
-- first-use order.
data BsmTables = BsmTables
  { applySlots :: Map.Map String Int
  , importSlots :: Map.Map (String, String, String, Int) Int
  }

-- | The class-level @BootstrapMethods@ attribute (JVMS §4.7.23)
-- for the used @ApplyBootstrap@ entrypoints (one entry per used
-- bootstrap, each a @REF_invokeStatic@ handle with zero static
-- arguments -- the @(Lookup,String,MethodType)@ linkage is implicit)
-- followed by the used @ImportBootstrap@ entries (one per callee
-- coordinates, each a @REF_invokeStatic@ handle with four static
-- arguments: three @CONSTANT_String@ coordinates plus one
-- @CONSTANT_Integer@ arity, exactly the shape 'Loader' validates).
-- Empty (zero class attributes) when no worker carries either site
-- kind, so existing modules are bit-identical.
buildBootstrapMethods :: [String] -> [(String, String, String, Int)] -> CP -> Either String (CP, [Word8], Int)
buildBootstrapMethods [] [] cp = Right (cp, [], 0)
buildBootstrapMethods applyBsms importBsms cp = do
  checkBsm (length applyBsms + length importBsms <= 65535)
  let (cp1, nameIdx) = cpUtf8 "BootstrapMethods" cp
      (cp2, revApply) = foldLeftStrict internApply (cp1, []) applyBsms
      (cp3, revImport) = foldLeftStrict internImport (cp2, []) importBsms
      entries = concatMap entryBytesApply (reverse revApply)
        ++ concatMap entryBytesImport (reverse revImport)
      body = u2 (length applyBsms + length importBsms) ++ entries
      attr = u2 nameIdx ++ u4 (toInteger (length body)) ++ body
  Right (cp3, attr, 1)
  where
    -- num_bootstrap_methods travels as u2: refuse instead of truncating.
    checkBsm :: Bool -> Either String ()
    checkBsm True = Right ()
    checkBsm False =
      Left "classfile writer: BootstrapMethods count exceeds 65535"
    internApply :: (CP, [Int]) -> String -> (CP, [Int])
    internApply (c, rev) bsm =
      let (c1, h) = cpMethodHandle refInvokeStaticKind applyBootstrapOwner bsm bootstrapBsmDescriptor c
      in (c1, h : rev)
    entryBytesApply :: Int -> [Word8]
    entryBytesApply h = u2 h ++ u2 0
    internImport :: (CP, [(Int, [Int])]) -> (String, String, String, Int) -> (CP, [(Int, [Int])])
    internImport (c, rev) (unit, module_, symbol, arity) =
      let (c1, h) = cpMethodHandle refInvokeStaticKind importBootstrapOwner importBootstrapMethod importBootstrapDescriptor c
          (c2, s1) = cpString unit c1
          (c3, s2) = cpString module_ c2
          (c4, s3) = cpString symbol c3
          (c5, ai) = cpInt arity c4
      in (c5, (h, [s1, s2, s3, ai]) : rev)
    entryBytesImport :: (Int, [Int]) -> [Word8]
    entryBytesImport (h, args) = u2 h ++ u2 (length args) ++ concatMap u2 args

-- | A method with its @Code@ attribute (plus @StackMapTable@ when
-- the body branches).
buildMethod :: CP -> BuiltMethod -> (CP, [Word8])
buildMethod cp bm =
  let (cp1, nameIdx) = cpUtf8 (bmName bm) cp
      (cp2, descIdx) = cpUtf8 (bmDesc bm) cp1
      (cp3, codeIdx) = cpUtf8 "Code" cp2
      (cp4, attrBytes, attrCount) = case bmFrameBytes bm of
        Nothing -> (cp3, [], 0)
        Just frames ->
          let (cp5, smtIdx) = cpUtf8 "StackMapTable" cp3
          in (cp5, u2 smtIdx ++ u4 (toInteger (length frames)) ++ frames, 1)
      codeBody =
        u2 (bmMaxStack bm) ++ u2 (bmMaxLocals bm)
          ++ u4 (toInteger (length (bmCodeBytes bm))) ++ bmCodeBytes bm
          ++ u2 0 ++ u2 attrCount ++ attrBytes
      methodBytes =
        u2 (bmFlags bm) ++ u2 nameIdx ++ u2 descIdx ++ u2 1
          ++ u2 codeIdx ++ u4 (toInteger (length codeBody)) ++ codeBody
  in (cp4, methodBytes)

-- ------------------------------------------------------------ validation

-- | Internal binary-name shape (JVMS §4.2.1): @seg/seg@, no dots,
-- every segment a nonempty ASCII unqualified name
-- (@[A-Za-z_$][0-9A-Za-z_$]*@: a digit may follow the head slot
-- but never lead it, and @-@ is not an identifier character at
-- all). The charset gate below and this segment-head gate are
-- the two halves of that shape: 'validClassChar' pins the
-- per-character alphabet (letters, digits past any slot, @_$@,
-- and the @/@ separator), while the head gate refuses a segment
-- such as @9bad@ that the alphabet alone would admit. Frame
-- class names reach the same shape through 'validFrameClass',
-- so a malformed @Object@ verification type refuses at the
-- frame encoder instead of interning a @CONSTANT_Class@ the
-- verifier rejects at load.
validateClassName :: String -> Either String ()
validateClassName cls = do
  unless (not (null cls))
    (Left "classfile writer: empty class name")
  unless (all validClassChar cls)
    (Left ("classfile writer: malformed class name: " ++ cls))
  unless (not (edgeSlash cls))
    (Left ("classfile writer: malformed class name: " ++ cls))
  unless (all (not . null) (splitOn '/' cls))
    (Left ("classfile writer: malformed class name: " ++ cls))
  unless (all validSegmentHead (splitOn '/' cls))
    (Left ("classfile writer: malformed class name: " ++ cls))
  where
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act

-- | One internal-name segment head: never a digit (and never the
-- empty segment, which the emptiness gate above already refused;
-- the empty arm keeps the predicate total on its own).
validSegmentHead :: String -> Bool
validSegmentHead [] = False
validSegmentHead (c : _) = not (c >= '0' && c <= '9')

edgeSlash :: String -> Bool
edgeSlash [] = True
edgeSlash s = startsSlash s || endsSlash s
  where
    startsSlash :: String -> Bool
    startsSlash ('/' : _) = True
    startsSlash _ = False
    endsSlash :: String -> Bool
    endsSlash [] = True
    endsSlash [x] = x == '/'
    endsSlash (_ : rest) = endsSlash rest

validClassChar :: Char -> Bool
validClassChar c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c == '_' || c == '$' || c == '/'

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn sep (c : rest)
  | c == sep = "" : splitOn sep rest
  | otherwise = case splitOn sep rest of
      piece : pieces -> (c : piece) : pieces
      [] -> [[c]]

-- | Per-method gate: identity, slot bounds, label discipline and a
-- terminating return. Stores refuse slots below the receiver/fiber
-- pair (0/1 stay loadable: the word-bank and table reads root
-- there), matching the RTS bank windows.
validateMethod :: String -> FinishedMethod -> Either String ()
validateMethod cls m = do
  let ctx = "classfile writer method(" ++ fmName m ++ ")"
  unless (fmOwner m == cls)
    (Left (ctx ++ ": owner disagrees with the class: " ++ fmOwner m))
  case workerSuffix (fmName m) of
    Just (_, "") ->
      unless (fmDescriptor m == "(Lghcjvm/rts/Fiber;)I")
        (Left (ctx ++ ": descriptor is not (Lghcjvm/rts/Fiber;)I"))
    Just (_, "$direct") ->
      unless (isDirectDescriptor (fmDescriptor m))
        (Left (ctx ++ ": $direct descriptor is not an admitted scalar shape: " ++ fmDescriptor m))
    Just (_, "$pure") ->
      unless (isPureDescriptor (fmDescriptor m))
        (Left (ctx ++ ": $pure descriptor is not an admitted unboxed shape: " ++ fmDescriptor m))
    -- Wave 23: multi-result $unboxed siblings carry one admitted
    -- carrier return with at most six raw-worker formals (checked by
    -- isUnboxedDescriptor, mirroring Codegen.unboxedMt).
    Just (_, "$unboxed") ->
      unless (isUnboxedDescriptor (fmDescriptor m))
        (Left
          (ctx
            ++ ": $unboxed descriptor is not an admitted carrier shape: "
            ++ fmDescriptor m))
    _ ->
      Left (ctx ++ ": name is not b<label>, b<label>$direct or b<label>$pure")
  unless (fmMaxLocals m >= 2)
    (Left (ctx ++ ": max_locals below receiver+fiber"))
  unless (fmMaxLocals m <= 65535)
    (Left (ctx ++ ": max_locals exceeds 65535"))
  unless (length (fmInfos m) == 1)
    (Left (ctx ++ ": FinishedMethod must have exactly 1 MethodInfo"))
  -- See Note [Total last-wins resolution]
  case reverse (fmCode m) of
    [] -> Left (ctx ++ ": method without code")
    (final : _) ->
      unless (isTerminal final)
        (Left (ctx ++ ": code without a terminal return or goto"))
  case parseMethodDesc (fmDescriptor m) of
    Left why -> Left (ctx ++ ": " ++ why)
    Right (args, _) ->
      unless (fmMaxLocals m >= 1 + sum (map ftWords args))
        (Left (ctx ++ ": max_locals below descriptor lanes: " ++ fmDescriptor m))
  let labels = [name | FLabel name <- fmCode m]
  unless (all validLabel labels)
    (Left (ctx ++ ": bad label"))
  unless (hasNoDups labels)
    (Left (ctx ++ ": duplicate label"))
  let targets =
        [t | FGoto t <- fmCode m] ++ [t | FIfNe t <- fmCode m]
          ++ [t | FIfEq t <- fmCode m] ++ [t | FIfLt t <- fmCode m]
  mapM_ (checkTarget ctx labels) targets
  checkReachable ctx (fmCode m)
  mapM_ (checkOp ctx (fmMaxLocals m)) (fmCode m)
  mapM_ (checkInfo ctx) (fmInfos m)
  let indices = map miIndex (fmInfos m)
  unless (hasNoDupsInt indices)
    (Left (ctx ++ ": duplicate info index"))
  where
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act

-- Wave 18 fast paths live in 'ModuleFastPathMethods' (the single
-- source of truth shared with the carrier); the writer only adds the
-- call-site collection used to lay out the class attribute.

validLabel :: String -> Bool
validLabel name = not (null name) && all validLabelChar name

validLabelChar :: Char -> Bool
validLabelChar c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c == '_' || c == '$'

-- | A worker stream must end by returning or by jumping away: falling
-- off the end of the code array is a verification failure.
isTerminal :: FinishedOp -> Bool
isTerminal FIReturn = True
isTerminal FAReturn = True
isTerminal FLReturn = True
isTerminal FReturn = True
isTerminal (FGoto _) = True
isTerminal _ = False

checkTarget :: String -> [String] -> String -> Either String ()
checkTarget ctx labels target =
  if target `elem` labels
    then Right ()
    else Left (ctx ++ ": branch to undefined label: " ++ target)

-- | Every op must be reachable from the entry by fallthrough or a
-- branch: an instruction after a return or goto with no intervening
-- label, or a label no edge reaches, refuses instead of silently
-- emitting dead code the verifier never assigns.
checkReachable :: String -> [FinishedOp] -> Either String ()
checkReachable ctx code = do
  let labelPos = Map.fromList
        [(name, idx) | (idx, FLabel name) <- zip [0 ..] code]
      byIndex = IntMap.fromDistinctAscList (zip [0 ..] code)
      reached = bfs IntSet.empty (IntSet.singleton 0)
      bfs visited queue
        | IntSet.null queue = visited
        | otherwise =
            let (p, rest) = IntSet.deleteFindMin queue
            in if p `IntSet.member` visited
              then bfs visited rest
              else bfs (IntSet.insert p visited)
                (rest `IntSet.union` IntSet.fromList
                  [q | q <- successors labelPos byIndex p, q >= 0, q < n])
      n = length code
  unless (IntSet.size reached == n)
    (Left (ctx ++ ": unreachable instruction"))
  where
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act

checkOp :: String -> Int -> FinishedOp -> Either String ()
checkOp ctx maxLocals op = case op of
  FLabel _ -> Right ()
  FGoto _ -> Right ()
  FIfNe _ -> Right ()
  FIfEq _ -> Right ()
  FIfLt _ -> Right ()
  FLoadWord slot -> loadSlot ctx maxLocals True slot
  FLoadRef slot -> loadSlot ctx maxLocals False slot
  FLoadInt slot -> loadSlot ctx maxLocals False slot
  FStoreWord slot -> storeSlot ctx maxLocals True slot
  FStoreRef slot -> storeSlot ctx maxLocals False slot
  FStoreInt slot -> storeSlot ctx maxLocals False slot
  FLdcInt n ->
    if -2147483648 <= toInteger n && toInteger n <= 2147483647
      then Right ()
      else Left (ctx ++ ": ldc_int outside signed 32-bit range: " ++ show n)
  FLdcLong n ->
    if -9223372036854775808 <= n && n <= 9223372036854775807
      then Right ()
      else Left (ctx ++ ": ldc_long outside signed 64-bit range: " ++ show n)
  FGetField o n d -> refTripleField ctx o n d
  FPutField o n d -> refTripleField ctx o n d
  FCheckCast cls ->
    if validClassToken cls then Right () else Left (ctx ++ ": malformed checkcast class: " ++ cls)
  FArrayLoad -> Right ()
  FArrayLoadLong -> Right ()
  FArrayLoadInt -> Right ()
  FArrayStore -> Right ()
  FArrayStoreLong -> Right ()
  FArrayStoreByte -> Right ()
  FNew cls ->
    if validClassToken cls then Right () else Left (ctx ++ ": malformed new class: " ++ cls)
  FNewWordArray count -> arrayCount ctx count
  FNewRefArray count -> arrayCount ctx count
  FNewByteArray count -> arrayCount ctx count
  FDup -> Right ()
  FPop -> Right ()
  FPop2 -> Right ()
  FInvokeSpecial o n d -> refTripleMethod ctx o n d
  FInvokeStatic o n d -> refTripleMethod ctx o n d
  FInvokeVirtual o n d -> refTripleMethod ctx o n d
  FInvokeDynamic bsm name desc ->
    if (bsm, name, desc) `elem` admittedIndySites
      then Right ()
      else Left (ctx ++ ": invokedynamic site is not an admitted ApplyBootstrap shape: " ++ bsm ++ "." ++ name ++ " " ++ desc)
  FImportDynamic unit module_ symbol arity desc ->
    if importSiteOk unit module_ symbol arity desc
      then Right ()
      else Left (ctx ++ ": importdynamic site is not an admitted ImportBootstrap shape: " ++ unit ++ "." ++ module_ ++ "." ++ symbol ++ " " ++ show arity ++ " " ++ desc)
  FIAdd -> Right ()
  FI2L -> Right ()
  FLMul -> Right ()
  FLAdd -> Right ()
  FLSub -> Right ()
  FLCmp -> Right ()
  FLAnd -> Right ()
  FLOr -> Right ()
  FLXor -> Right ()
  FLShl -> Right ()
  FLShr -> Right ()
  FLUShr -> Right ()
  FL2I -> Right ()
  FFAdd -> Right ()
  FDAdd -> Right ()
  FFMul -> Right ()
  FDMul -> Right ()
  FFDiv -> Right ()
  FDDiv -> Right ()
  FF2D -> Right ()
  FD2F -> Right ()
  FFCmpG -> Right ()
  FFCmpL -> Right ()
  FDCmpG -> Right ()
  FDCmpL -> Right ()
  FIReturn -> Right ()
  FAReturn -> Right ()
  FLReturn -> Right ()
  FReturn -> Right ()

loadSlot :: String -> Int -> Bool -> Int -> Either String ()
loadSlot ctx maxLocals wide slot = do
  unless (0 <= slot && slot < maxLocals)
    (Left (ctx ++ ": load slot outside max_locals: " ++ show slot))
  when wide $
    unless (slot + 1 < maxLocals)
      (Left (ctx ++ ": wide load slot outside max_locals: " ++ show slot))
  where
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act
    when :: Bool -> Either String () -> Either String ()
    when cond act = if cond then act else Right ()

storeSlot :: String -> Int -> Bool -> Int -> Either String ()
storeSlot ctx maxLocals wide slot = do
  unless (2 <= slot && slot < maxLocals)
    (Left (ctx ++ ": store slot outside 2..max_locals-1: " ++ show slot))
  when wide $
    unless (slot + 1 < maxLocals)
      (Left (ctx ++ ": wide store slot outside max_locals: " ++ show slot))
  where
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act
    when :: Bool -> Either String () -> Either String ()
    when cond act = if cond then act else Right ()

arrayCount :: String -> Int -> Either String ()
arrayCount ctx count =
  if 0 <= count && count <= 64
    then Right ()
    else Left (ctx ++ ": array count outside 0..64: " ++ show count)

-- | One field type at the head of a descriptor (JVMS §4.3.2): the
-- verification type plus the unconsumed remainder. Array descriptors
-- keep their full spelling so frames preserve the exact element type;
-- @V@ never appears in field position and refuses.
parseFieldType :: String -> Maybe (FT, String)
parseFieldType s = case s of
  ('B' : rest) -> Just (FInt, rest)
  ('C' : rest) -> Just (FInt, rest)
  ('D' : rest) -> Just (FDouble, rest)
  ('F' : rest) -> Just (FFloat, rest)
  ('I' : rest) -> Just (FInt, rest)
  ('J' : rest) -> Just (FLong, rest)
  ('S' : rest) -> Just (FInt, rest)
  ('Z' : rest) -> Just (FInt, rest)
  ('L' : rest) -> case break (== ';') rest of
    (name, ';' : rest1)
      | validDescriptorClass name -> Just (FObj name, rest1)
    _ -> Nothing
  ('[' : rest) -> case parseFieldType rest of
    Just (_, rest1) ->
      let consumed = length s - length rest1
      in Just (FObj (take consumed s), rest1)
    Nothing -> Nothing
  _ -> Nothing

-- | Object-type class names inside descriptors use the internal
-- binary-name shape the writer gates class names with.
validDescriptorClass :: String -> Bool
validDescriptorClass name =
  not (null name) && all validClassChar name && not (edgeSlash name)
    && all (not . null) (splitOn '/' name)

-- | Parse a field descriptor (JVMS §4.3.2) into its verification type.
parseFieldDesc :: String -> Either String FT
parseFieldDesc desc = case parseFieldType desc of
  Just (typ, "") -> Right typ
  _ -> Left ("malformed field descriptor: " ++ desc)

-- | Parse a method descriptor (JVMS §4.3.3) into its argument
-- verification types plus the return type (@Nothing@ for @V@).
parseMethodDesc :: String -> Either String ([FT], Maybe FT)
parseMethodDesc desc0 = case desc0 of
  ('(' : rest) -> do
    (args, after) <- parseParams rest
    case after of
      ('V' : end)
        | null end -> Right (args, Nothing)
        | otherwise -> Left (bad after)
      _ -> case parseFieldType after of
        Just (typ, "") -> Right (args, Just typ)
        _ -> Left (bad after)
  _ -> Left (bad desc0)
  where
    bad :: String -> String
    bad rest = "malformed method descriptor: " ++ desc0 ++ " at: " ++ rest
    parseParams :: String -> Either String ([FT], String)
    parseParams (')' : rest1) = Right ([], rest1)
    parseParams s = case parseFieldType s of
      Just (typ, rest1) -> do
        (typs, rest2) <- parseParams rest1
        Right (typ : typs, rest2)
      Nothing -> Left (bad s)

-- | A class token in @new@\/@checkcast@ or reference-owner position:
-- either a complete field descriptor (@[J@, @[Lghcjvm/rts/Info;@,
-- @Lghcjvm/rts/Info;@) or an internal binary name in slash or
-- dotted spelling with nonempty identifier segments. Anything
-- else (whitespace, empty segments, stray punctuation) refuses
-- here instead of emitting an unloadable constant-pool entry.
validClassToken :: String -> Bool
validClassToken tok =
  case parseFieldType tok of
    Just (_, "") -> True
    _ -> validInternalName tok || validDottedName tok
  where
    validInternalName name = validDescriptorClass name
    validDottedName name =
      not (null name)
        && not (edgeSlash name)
        && all validSegment (splitOn '.' name)
        && '.' `elem` name
    validSegment seg = not (null seg) && all validLabelChar seg

-- | A field reference carries a well-formed field descriptor.
refTripleField :: String -> String -> String -> String -> Either String ()
refTripleField ctx owner name desc
  | null owner || null name || null desc =
      Left (ctx ++ ": empty owner/name/descriptor")
  | not (validClassToken owner) =
      Left (ctx ++ ": malformed owner class: " ++ owner)
  | otherwise = case parseFieldDesc desc of
      Left why -> Left (ctx ++ ": " ++ why)
      Right _ -> Right ()

-- | A method reference carries a well-formed method descriptor.
refTripleMethod :: String -> String -> String -> String -> Either String ()
refTripleMethod ctx owner name desc
  | null owner || null name || null desc =
      Left (ctx ++ ": empty owner/name/descriptor")
  | not (validClassToken owner) =
      Left (ctx ++ ": malformed owner class: " ++ owner)
  | otherwise = case parseMethodDesc desc of
      Left why -> Left (ctx ++ ": " ++ why)
      Right _ -> Right ()

checkInfo :: String -> MethodInfo -> Either String ()
checkInfo ctx info = do
  let ictx = ctx ++ ".info(" ++ show (miIndex info) ++ ")"
  unless (miIndex info >= 0) (Left (ictx ++ ": negative index"))
  unless (not (null (miName info))) (Left (ictx ++ ": empty name"))
  unless (all (>= 0) counts) (Left (ictx ++ ": negative count"))
  case miKind info of
    Thunk
      | miIncomingW info == 0 && miIncomingR info == 0 -> do
          unless (miFormalArity info == 0)
            (Left (ictx ++ ": thunk with nonzero formal arity"))
          unless (miSavedW info == 0 && miSavedR info == 0 && not (miCaptureFullWidth info))
            (Left (ictx ++ ": zero-incoming thunk with non-zero saved/capture geometry"))
    Thunk -> do
      let wantFullWidth = miIncomingW info > 0
      unless (miFormalArity info == miIncomingW info + miIncomingR info
        && miSavedW info == miIncomingW info
        && miSavedR info == miIncomingR info
        && miCaptureFullWidth info == wantFullWidth)
        (Left (ictx ++ ": captured thunk geometry disagrees"))
    _ -> Right ()
  where
    counts =
      [ miFormalArity info, miIncomingW info, miIncomingR info
      , miSavedW info, miSavedR info
      ]
    unless :: Bool -> Either String () -> Either String ()
    unless cond act = if cond then Right () else act

-- | The @run@ dispatch value: the placed info index. A method with no
-- infos carries no dispatch identity and refuses: inferring one from
-- the worker-name digits would silently misplace the method.
dispatchValue :: FinishedMethod -> Either String Int
dispatchValue m = case fmInfos m of
  (info : _) -> Right (miIndex info)
  [] -> Left ("classfile writer: method without infos: " ++ fmName m)

refuseUnless :: Bool -> String -> Either String ()
refuseUnless True _ = Right ()
refuseUnless False msg = Left ("classfile writer: " ++ msg)

-- | Public runtime names key exactly the declared non-@ReturnPoint@
-- info indices (matching @ModuleCodeWriter.publicInfoNames@, which
-- skips non-public positions and @ReturnPoint@ continuations); every
-- mapped name is non-empty. Unmapped positions keep their recorded
-- names at emission.
validatePublicNames :: [MethodInfo] -> Map.Map Int String -> Either String ()
validatePublicNames infos pubNames = do
  let publicIdxs = [miIndex i | i <- infos, miKind i /= ReturnPoint]
  mapM_ (checkKey publicIdxs) (Map.toList pubNames)
  where
    checkKey :: [Int] -> (Int, String) -> Either String ()
    checkKey idxs (idx, name) = do
      refuseUnless (idx `elem` idxs)
        ("public info name without a declared non-ReturnPoint info: " ++ show idx)
      refuseUnless (not (null name))
        ("public info name is empty at index: " ++ show idx)

-- | Body literals are dense @0 .. n - 1@ in order with pairwise
-- distinct payloads (matching @BodyLiteralPoolEmitter.validate@).
-- An empty pool is valid and emits no field.
validateBodyLiterals :: [(Int, [Word8])] -> Either String ()
validateBodyLiterals lits = do
  let idxs = map fst lits
      payloads = map snd lits
  refuseUnless (idxs == [0 .. length lits - 1])
    "body literal indices are not dense 0..n-1 in order"
  refuseUnless (hasNoDups payloads)
    "body literal payloads are not pairwise distinct"

-- | CAF slots carry a non-negative statics index, a non-empty key,
-- and an info index declared as a @Thunk@ in the module methods
-- (matching @ModuleCodeWriter@ lines 3307-3319); statics indices and
-- keys are unique.
validateCafs :: [MethodInfo] -> [(Int, String, Int)] -> Either String ()
validateCafs infos cafs = do
  let thunkIdxs = [miIndex i | i <- infos, miKind i == Thunk, miFormalArity i == 0]
      staticsIdxs = [s | (s, _, _) <- cafs]
      keys = [k | (_, k, _) <- cafs]
      infoIdxs = [i | (_, _, i) <- cafs]
  refuseUnless (hasNoDupsInt staticsIdxs)
    "duplicate CAF statics index"
  refuseUnless (hasNoDups keys)
    "duplicate CAF key"
  refuseUnless (IntSet.size (IntSet.fromList infoIdxs) == length infoIdxs)
    "duplicate CAF info index"
  mapM_ (checkCaf thunkIdxs) cafs
  where
    checkCaf :: [Int] -> (Int, String, Int) -> Either String ()
    checkCaf thunkIdxs (staticsIdx, key, infoIdx) = do
      refuseUnless (staticsIdx >= 0)
        ("CAF statics index is negative: " ++ show staticsIdx)
      refuseUnless (not (null key)) "CAF key is empty"
      refuseUnless (infoIdx `elem` thunkIdxs)
        ("CAF info index is not a declared Thunk: " ++ show infoIdx)

-- ------------------------------------------------------------ constant pool

-- | Constant pool keys. @Ord@ order never reaches the wire: entries
-- serialize in first-interned index order, so emission is
-- deterministic for a fixed traversal.
data CPKey
  = KUtf8 String
  | KInt Int
  | KLong Integer
  | KClass Int
  | KStr Int
  | KNT Int Int
  | KField Int Int
  | KMethod Int Int
  -- | Wave 18 fast path: @CONSTANT_MethodHandle@ (tag 15) with the
  -- @REF_invokeStatic@ kind, @CONSTANT_MethodType@ (tag 16), and
  -- @CONSTANT_InvokeDynamic@ (tag 18) carrying the zero-based
  -- @BootstrapMethods@ table slot plus the @NameAndType@ index.
  | KMethodHandle Int Int
  | KMethodType Int
  | KInvokeDynamic Int Int
  deriving (Eq, Ord, Show)

-- | The pool under construction: assigned indices plus the next free
-- index (@Long@ consumes two slots, matching the JVM rule).
data CP = CP
  { cpEntries :: Map.Map CPKey Int
  , cpNext :: Int
  } deriving (Show)

emptyCP :: CP
emptyCP = CP Map.empty 1

cpCount :: CP -> Int
cpCount = cpNext

-- Note [B3 Total CP Width]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Only @CONSTANT_Long@ consumes two constant-pool slots (JVMS
-- §4.4.5); every other 'CPKey' constructor consumes exactly one.
-- The width function enumerates all constructors explicitly
-- (See Note [B3 Total CP Width]) so a future 'CPKey' constructor
-- fails the build via -Wincomplete-uni-patterns instead of silently
-- inheriting width 1.
addKey :: CPKey -> CP -> (CP, Int)
addKey key cp = case Map.lookup key (cpEntries cp) of
  Just idx -> (cp, idx)
  Nothing ->
    let idx = cpNext cp
        width = case key of
          KLong _ -> 2 -- See Note [B3 Total CP Width].
          KUtf8 _ -> 1 -- See Note [B3 Total CP Width].
          KInt _ -> 1 -- See Note [B3 Total CP Width].
          KClass _ -> 1 -- See Note [B3 Total CP Width].
          KStr _ -> 1 -- See Note [B3 Total CP Width].
          KNT _ _ -> 1 -- See Note [B3 Total CP Width].
          KField _ _ -> 1 -- See Note [B3 Total CP Width].
          KMethod _ _ -> 1 -- See Note [B3 Total CP Width].
          KMethodHandle _ _ -> 1 -- See Note [B3 Total CP Width].
          KMethodType _ -> 1 -- See Note [B3 Total CP Width].
          KInvokeDynamic _ _ -> 1 -- See Note [B3 Total CP Width].
    in (CP (Map.insert key idx (cpEntries cp)) (idx + width), idx)

cpUtf8 :: String -> CP -> (CP, Int)
cpUtf8 text = addKey (KUtf8 text)

cpInt :: Int -> CP -> (CP, Int)
cpInt n = addKey (KInt n)

cpLong :: Integer -> CP -> (CP, Int)
cpLong n = addKey (KLong n)

-- | Dotted binary names (@ghcjvm.rts.Fiber@) become internal form;
-- array descriptors (leading @[@) travel verbatim.
normClass :: String -> String
normClass [] = []
normClass s@('[' : _) = s
normClass s = map dotToSlash s
  where
    dotToSlash :: Char -> Char
    dotToSlash '.' = '/'
    dotToSlash c = c

cpClass :: String -> CP -> (CP, Int)
cpClass cls cp =
  let (cp1, nameIdx) = cpUtf8 (normClass cls) cp
  in addKey (KClass nameIdx) cp1

cpString :: String -> CP -> (CP, Int)
cpString text cp =
  let (cp1, textIdx) = cpUtf8 text cp
  in addKey (KStr textIdx) cp1

cpField :: String -> String -> String -> CP -> (CP, Int)
cpField owner name desc cp =
  let (cp1, clsIdx) = cpClass owner cp
      (cp2, nameIdx) = cpUtf8 name cp1
      (cp3, descIdx) = cpUtf8 desc cp2
      (cp4, ntIdx) = addKey (KNT nameIdx descIdx) cp3
  in addKey (KField clsIdx ntIdx) cp4

cpMethod :: String -> String -> String -> CP -> (CP, Int)
cpMethod owner name desc cp =
  let (cp1, clsIdx) = cpClass owner cp
      (cp2, nameIdx) = cpUtf8 name cp1
      (cp3, descIdx) = cpUtf8 desc cp2
      (cp4, ntIdx) = addKey (KNT nameIdx descIdx) cp3
  in addKey (KMethod clsIdx ntIdx) cp4

-- | Intern a @REF_invokeStatic@ method handle for the ADR 0012 §1a
-- bootstrap linkage.
cpMethodHandle :: Int -> String -> String -> String -> CP -> (CP, Int)
cpMethodHandle kind owner name desc cp =
  let (cp1, ref) = cpMethod owner name desc cp
  in addKey (KMethodHandle kind ref) cp1

-- | Intern an @invokedynamic@ call site: the zero-based
-- @BootstrapMethods@ table slot plus the call-site name/descriptor.
cpInvokeDynamic :: Int -> String -> String -> CP -> (CP, Int)
cpInvokeDynamic bsmSlot name desc cp =
  let (cp1, nameIdx) = cpUtf8 name cp
      (cp2, descIdx) = cpUtf8 desc cp1
      (cp3, ntIdx) = addKey (KNT nameIdx descIdx) cp2
  in addKey (KInvokeDynamic bsmSlot ntIdx) cp3

-- | Pool entries in index order (skipping the padding slot after a
-- @Long@): the inverse map sorted by assigned index.
cpOrdered :: CP -> [(Int, CPKey)]
cpOrdered cp =
  Map.toList (Map.fromList [(idx, key) | (key, idx) <- Map.toList (cpEntries cp)])

-- | Modified UTF-8 (JVMS §4.4.7): @U+0000@ travels as @0xC0 0x80@
-- (never a bare @0x00@ byte), @U+0001..U+007F@ as one byte,
-- @U+0080..U+07FF@ as two bytes, @U+0800..U+FFFF@ as three bytes, and
-- supplementary code points as two three-byte surrogate halves (six
-- bytes total). Four-byte standard UTF-8 is rejected by the JVM with
-- @ClassFormatError@ and is never emitted.
utf8Bytes :: String -> [Word8]
utf8Bytes = concatMap encodeChar
  where
    encodeChar :: Char -> [Word8]
    encodeChar c
      | v == 0 = [0xc0, 0x80]
      | v <= 0x7f = [fromIntegral v]
      | v <= 0x7ff =
          [ fromIntegral (0xc0 + (v `shiftR` 6))
          , fromIntegral (0x80 + (v .&. 0x3f))
          ]
      | v <= 0xffff = encode3 v
      | otherwise =
          let plane = v - 0x10000
              hi = 0xd800 + (plane `shiftR` 10)
              lo = 0xdc00 + (plane .&. 0x3ff)
          in encode3 hi ++ encode3 lo
      where
        v :: Int
        v = ord c
    encode3 :: Int -> [Word8]
    encode3 w =
      [ fromIntegral (0xe0 + (w `shiftR` 12))
      , fromIntegral (0x80 + ((w `shiftR` 6) .&. 0x3f))
      , fromIntegral (0x80 + (w .&. 0x3f))
      ]

u2 :: Int -> [Word8]
u2 n =
  [ fromIntegral ((n `shiftR` 8) .&. 0xff)
  , fromIntegral (n .&. 0xff)
  ]

u4 :: Integer -> [Word8]
u4 n =
  [ fromIntegral ((n `shiftR` 24) .&. 0xff)
  , fromIntegral ((n `shiftR` 16) .&. 0xff)
  , fromIntegral ((n `shiftR` 8) .&. 0xff)
  , fromIntegral (n .&. 0xff)
  ]

serializeEntry :: CPKey -> [Word8]
serializeEntry key = case key of
  KUtf8 text ->
    let bytes = utf8Bytes text
    in 0x01 : u2 (length bytes) ++ bytes
  KInt n -> 0x03 : u4 (toWord32 n)
    where
      toWord32 :: Int -> Integer
      toWord32 v = toInteger v .&. 0xffffffff
  KLong n -> 0x05 : u4 (n `shiftR` 32) ++ u4 n
  KClass nameIdx -> 0x07 : u2 nameIdx
  KStr textIdx -> 0x08 : u2 textIdx
  KField clsIdx ntIdx -> 0x09 : u2 clsIdx ++ u2 ntIdx
  KMethod clsIdx ntIdx -> 0x0a : u2 clsIdx ++ u2 ntIdx
  KNT nameIdx descIdx -> 0x0c : u2 nameIdx ++ u2 descIdx
  KMethodHandle kind ref -> 0x0f : [fromIntegral kind] ++ u2 ref
  KMethodType descIdx -> 0x10 : u2 descIdx
  KInvokeDynamic bsmSlot ntIdx -> 0x12 : u2 bsmSlot ++ u2 ntIdx

serializeCP :: CP -> [Word8]
serializeCP cp = concatMap serializeEntry (map snd (cpOrdered cp))

-- ------------------------------------------------------------ instructions

-- | Assembly items: labels, fixed bytes, short branches, the wide
-- @goto_w@ upgrade, the conditional-over-@goto_w@ trampoline, and
-- the @run@ @tableswitch@.
data Item
  = ILab String
  | IRaw [Word8]
  | IBr Word8 String
  | IGotoW String
  | ICondTramp Word8 String
  | ISwitch Int [(Int, String)] String
  deriving (Show)

-- | Push a small int constant with the canonical short form.
pushInt :: Int -> CP -> (CP, [Word8])
pushInt v cp
  | -1 <= v && v <= 5 = (cp, [fromIntegral (0x03 + v)])
  | -128 <= v && v <= 127 = (cp, [0x10, fromIntegral (v .&. 0xff)])
  | -32768 <= v && v <= 32767 =
      (cp, [0x11, fromIntegral ((v `shiftR` 8) .&. 0xff), fromIntegral (v .&. 0xff)])
  | otherwise =
      let (cp1, idx) = cpInt v cp
      in if idx <= 255
        then (cp1, [0x12, fromIntegral idx])
        else (cp1, [0x13, fromIntegral ((idx `shiftR` 8) .&. 0xff), fromIntegral (idx .&. 0xff)])

-- | Push a long constant: @lconst_0/1@ or @ldc2_w@.
pushLong :: Integer -> CP -> (CP, [Word8])
pushLong v cp
  | v == 0 = (cp, [0x09])
  | v == 1 = (cp, [0x0a])
  | otherwise =
      let (cp1, idx) = cpLong v cp
      in (cp1, [0x14, fromIntegral ((idx `shiftR` 8) .&. 0xff), fromIntegral (idx .&. 0xff)])

-- | A local load with the canonical short form (@*_0..3@, plain, wide).
loadOp :: Word8 -> Word8 -> Int -> [Word8]
loadOp shortBase plain slot
  | slot <= 3 = [shortBase + fromIntegral slot]
  | slot <= 255 = [plain, fromIntegral slot]
  | otherwise =
      [0xc4, plain, fromIntegral ((slot `shiftR` 8) .&. 0xff), fromIntegral (slot .&. 0xff)]

-- | A local store with the canonical short form.
storeOp :: Word8 -> Word8 -> Int -> [Word8]
storeOp = loadOp

-- | Replay one operand-level op into bytes, interning every pool
-- reference. Mirrors the mechanical Java replay op for op. The first
-- argument carries the zero-based @BootstrapMethods@ table slots:
-- each used @ApplyBootstrap@ method ('collectIndyBootstraps') and
-- each used @ImportBootstrap@ coordinate entry
-- ('collectImportBootstraps').
emitOp :: BsmTables -> CP -> FinishedOp -> Either String (CP, [Word8])
emitOp tables cp op = case op of
  -- See Note [Total BootstrapMethods slot resolution]
  FInvokeDynamic bsm name desc -> do
    slot <- maybe (Left ("classfile writer: missing BootstrapMethods slot for apply bootstrap " ++ bsm)) Right
      (Map.lookup bsm (applySlots tables))
    let (cp1, ref) = cpInvokeDynamic slot name desc cp
    Right (cp1, [0xba, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff), 0x00, 0x00])
  FImportDynamic unit module_ symbol arity desc -> do
    slot <- maybe (Left ("classfile writer: missing BootstrapMethods slot for import " ++ unit ++ ":" ++ module_ ++ "." ++ symbol)) Right
      (Map.lookup (unit, module_, symbol, arity) (importSlots tables))
    let (cp1, ref) = cpInvokeDynamic slot importSiteName desc cp
    Right (cp1, [0xba, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff), 0x00, 0x00])
  _ -> Right (emitPlainOp cp op)

-- | Every op that needs no 'BsmTables' slot. The two dynamic-call
-- constructors are listed explicitly and resolved in 'emitOp'.
emitPlainOp :: CP -> FinishedOp -> (CP, [Word8])
emitPlainOp cp op = case op of
  FLoadWord slot -> (cp, loadOp 0x1e 0x16 slot)
  FLoadRef slot -> (cp, loadOp 0x2a 0x19 slot)
  FLoadInt slot -> (cp, loadOp 0x1a 0x15 slot)
  FStoreWord slot -> (cp, storeOp 0x3f 0x37 slot)
  FStoreRef slot -> (cp, storeOp 0x4b 0x3a slot)
  FStoreInt slot -> (cp, storeOp 0x3b 0x36 slot)
  FLdcInt v -> pushInt v cp
  FLdcLong v -> pushLong v cp
  FGetField owner name desc ->
    let (cp1, ref) = cpField owner name desc cp
    in (cp1, [0xb4, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FPutField owner name desc ->
    let (cp1, ref) = cpField owner name desc cp
    in (cp1, [0xb5, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FCheckCast cls ->
    let (cp1, ref) = cpClass cls cp
    in (cp1, [0xc0, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FArrayLoad -> (cp, [0x32])
  FArrayLoadLong -> (cp, [0x2f])
  FArrayLoadInt -> (cp, [0x2e])
  FArrayStore -> (cp, [0x53])
  FArrayStoreLong -> (cp, [0x50])
  FArrayStoreByte -> (cp, [0x54])
  FNew cls ->
    let (cp1, ref) = cpClass cls cp
    in (cp1, [0xbb, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FNewWordArray count ->
    let (cp1, cnt) = pushInt count cp
        (cp2, _) = cpClass "java/lang/Object" cp1
    in (cp2, cnt ++ [0xbc, 11])
  FNewRefArray count ->
    let (cp1, cnt) = pushInt count cp
        (cp2, ref) = cpClass "java/lang/Object" cp1
    in (cp2, cnt ++ [0xbd, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FNewByteArray count ->
    let (cp1, cnt) = pushInt count cp
        (cp2, _) = cpClass "java/lang/Object" cp1
    in (cp2, cnt ++ [0xbc, 8])
  FDup -> (cp, [0x59])
  FPop -> (cp, [0x57])
  FPop2 -> (cp, [0x58])
  FInvokeSpecial owner name desc ->
    let (cp1, ref) = cpMethod owner name desc cp
    in (cp1, [0xb7, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FInvokeStatic owner name desc ->
    let (cp1, ref) = cpMethod owner name desc cp
    in (cp1, [0xb8, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FInvokeVirtual owner name desc ->
    let (cp1, ref) = cpMethod owner name desc cp
    in (cp1, [0xb6, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
  FInvokeDynamic{} -> (cp, [])
  FImportDynamic{} -> (cp, [])
  FIAdd -> (cp, [0x60])
  FI2L -> (cp, [0x85])
  FLMul -> (cp, [0x69])
  FLAdd -> (cp, [0x61])
  FLSub -> (cp, [0x65])
  FLCmp -> (cp, [0x94])
  FLAnd -> (cp, [0x7f])
  FLOr -> (cp, [0x80])
  FLXor -> (cp, [0x82])
  FLShl -> (cp, [0x79])
  FLShr -> (cp, [0x7b])
  FLUShr -> (cp, [0x7d])
  FL2I -> (cp, [0x88])
  FFAdd -> (cp, [0x62])
  FDAdd -> (cp, [0x63])
  FFMul -> (cp, [0x6a])
  FDMul -> (cp, [0x6b])
  FFDiv -> (cp, [0x6e])
  FDDiv -> (cp, [0x6f])
  FF2D -> (cp, [0x8d])
  FD2F -> (cp, [0x8e])
  FFCmpG -> (cp, [0x96])
  FFCmpL -> (cp, [0x95])
  FDCmpG -> (cp, [0x98])
  FDCmpL -> (cp, [0x97])
  FLabel _ -> (cp, [])
  FGoto _ -> (cp, [])
  FIfNe _ -> (cp, [])
  FIfEq _ -> (cp, [])
  FIfLt _ -> (cp, [])
  FIReturn -> (cp, [0xac])
  FAReturn -> (cp, [0xb0])
  FLReturn -> (cp, [0xad])
  FReturn -> (cp, [0xb1])

-- | One worker op into items: labels and branches stay symbolic,
-- everything else becomes fixed bytes.
opToItem :: BsmTables -> CP -> FinishedOp -> Either String (CP, [Item])
opToItem tables cp op = case op of
  FLabel name -> Right (cp, [ILab name])
  FGoto target -> Right (cp, [IBr 0xa7 target])
  FIfNe target -> Right (cp, [IBr 0x9a target])
  FIfEq target -> Right (cp, [IBr 0x99 target])
  FIfLt target -> Right (cp, [IBr 0x9b target])
  _ -> do
    (cp1, bytes) <- emitOp tables cp op
    Right (cp1, [IRaw bytes])

-- | Used @ApplyBootstrap@ methods in first-use order across the
-- module: the zero-based @BootstrapMethods@ table. Empty when no
-- worker carries an unknown-apply site, so existing modules keep
-- zero class attributes bit for bit.
collectIndyBootstraps :: [FinishedMethod] -> [String]
collectIndyBootstraps methods =
  ordNub [bsm | m <- methods, FInvokeDynamic bsm _ _ <- fmCode m]

-- | Used @ImportBootstrap@ callee coordinates in first-use order
-- across the module: the zero-based @BootstrapMethods@ table tail
-- after the @ApplyBootstrap@ entries. Empty when no worker carries
-- a cross-module @$direct@ site.
collectImportBootstraps :: [FinishedMethod] -> [(String, String, String, Int)]
collectImportBootstraps methods =
  ordNub [(unit, module_, symbol, arity) | m <- methods, FImportDynamic unit module_ symbol arity _ <- fmCode m]

-- | Inverse conditions for the over-@goto_w@ trampoline.
invertCond :: Word8 -> Word8
invertCond 0x99 = 0x9a
invertCond 0x9a = 0x99
invertCond 0x9b = 0x9c
invertCond opc = opc

itemWidth :: Int -> Item -> Int
itemWidth _ (ILab _) = 0
itemWidth _ (IRaw bytes) = length bytes
itemWidth _ (IBr _ _) = 3
itemWidth _ (IGotoW _) = 5
itemWidth _ (ICondTramp _ _) = 8
-- | The switch case list is dense: one @(value, target)@ pair per
-- value from @low@ to @high@, gaps already mapped at the default arm.
itemWidth pos (ISwitch _ dense _) =
  let count = length dense
      pad = (4 - ((pos + 1) `mod` 4)) `mod` 4
  in 1 + pad + 12 + 4 * count

-- | Assign code offsets to items and collect the label map.
assignOffsets :: [Item] -> ([Int], Map.Map String Int)
assignOffsets items = go 0 items [] Map.empty
  where
    go :: Int -> [Item] -> [Int] -> Map.Map String Int -> ([Int], Map.Map String Int)
    go _ [] acc labels = (reverse acc, labels)
    go pos (item : rest) acc labels =
      let width = itemWidth pos item
          labels1 = case item of
            ILab name -> Map.insert name pos labels
            _ -> labels
      in go (pos + width) rest (pos : acc) labels1

s16fits :: Int -> Bool
s16fits off = -32768 <= off && off <= 32767

-- | Widen branches that cannot reach: @goto@ becomes @goto_w@ and a
-- conditional becomes its inverse over a @goto_w@ trampoline. Widths
-- only grow, so the fixpoint terminates.
widenItems :: [Int] -> Map.Map String Int -> [Item] -> ([Item], Bool)
widenItems offsets labels items = go offsets items [] False
  where
    go :: [Int] -> [Item] -> [Item] -> Bool -> ([Item], Bool)
    go _ [] acc changed = (reverse acc, changed)
    go (pos : poss) (item : rest) acc changed = case item of
      IBr 0xa7 target ->
        let off = Map.findWithDefault 0 target labels - pos
        in if s16fits off
          then go poss rest (item : acc) changed
          else go poss rest (IGotoW target : acc) True
      IBr opc target ->
        let off = Map.findWithDefault 0 target labels - pos
        in if s16fits off
          then go poss rest (item : acc) changed
          else go poss rest (ICondTramp opc target : acc) True
      _ -> go poss rest (item : acc) changed
    go [] _ acc changed = (reverse acc, changed)

-- | Lay out items into final bytes: iterate widening to a fixpoint
-- (bounded: widths only grow), then serialize every branch. Returns
-- the bytes, the label map, and the per-item code offsets (item
-- @i@ sits at offset @offs[i]@; widening preserves item count).
layoutItems :: [Item] -> Either String ([Word8], Map.Map String Int, [Int])
layoutItems items = loop items (0 :: Int)
  where
    loop :: [Item] -> Int -> Either String ([Word8], Map.Map String Int, [Int])
    loop current fuel
      | fuel > 50 = Left "classfile writer: branch layout did not converge"
      | otherwise =
          let (offsets, labels) = assignOffsets current
              (widened, changed) = widenItems offsets labels current
          in if changed
            then loop widened (fuel + 1)
            else do
              bytes <- serialize offsets labels current
              Right (bytes, labels, offsets)

    serialize :: [Int] -> Map.Map String Int -> [Item] -> Either String [Word8]
    serialize offsets labels current = do
      chunks <- mapM (serializeItem labels) (zip offsets current)
      Right (concat chunks)

    serializeItem :: Map.Map String Int -> (Int, Item) -> Either String [Word8]
    serializeItem labels (pos, item) = case item of
      ILab _ -> Right []
      IRaw bytes -> Right bytes
      IBr opc target -> case Map.lookup target labels of
        Nothing -> Left ("classfile writer: unresolved label: " ++ target)
        Just dest ->
          let off = dest - pos
          in if s16fits off
            then Right [opc, fromIntegral ((off `shiftR` 8) .&. 0xff), fromIntegral (off .&. 0xff)]
            else Left ("classfile writer: branch out of range: " ++ target)
      IGotoW target -> case Map.lookup target labels of
        Nothing -> Left ("classfile writer: unresolved label: " ++ target)
        Just dest ->
          let off = dest - pos
          in Right (0xc8 : s4bytes off)
      ICondTramp opc target -> case Map.lookup target labels of
        Nothing -> Left ("classfile writer: unresolved label: " ++ target)
        Just dest ->
          let off = dest - (pos + 3)
          in Right ([invertCond opc, 0x00, 0x08, 0xc8] ++ s4bytes off)
      ISwitch low dense defLabel -> do
        dests <- mapM (resolve labels) (map snd dense)
        defDest <- resolve labels defLabel
        let pad = (4 - ((pos + 1) `mod` 4)) `mod` 4
            offs = map (\d -> d - pos) dests
            hi = low + length dense - 1
        Right ([0xaa] ++ replicate pad 0x00 ++ s4bytes (defDest - pos)
          ++ s4bytes low ++ s4bytes hi ++ concatMap s4bytes offs)

    resolve :: Map.Map String Int -> String -> Either String Int
    resolve labels target = case Map.lookup target labels of
      Nothing -> Left ("classfile writer: unresolved label: " ++ target)
      Just dest -> Right dest

s4bytes :: Int -> [Word8]
s4bytes off =
  [ fromIntegral ((off `shiftR` 24) .&. 0xff)
  , fromIntegral ((off `shiftR` 16) .&. 0xff)
  , fromIntegral ((off `shiftR` 8) .&. 0xff)
  , fromIntegral (off .&. 0xff)
  ]

-- ------------------------------------------------------------ dataflow

-- | Verification types tracked through a worker body: enough to emit
-- honest @full_frame@ entries and an exact @max_stack@.
data FT
  = FTop
  | FInt
  | FFloat
  | FLong
  | FDouble
  | FNull
  | FObj String
  | FUninitThis
  | FUninitNew Int
  deriving (Eq, Show)

-- | One abstract state: locals (exactly @maxLocals@ entries, wide
-- values occupying their start slot plus a @Top@ pad) and the
-- operand stack (category-2 values are single entries here).
data FlowState = FlowState
  { flowLocals :: [FT]
  , flowStack :: [FT]
  } deriving (Show)

ftWords :: FT -> Int
ftWords FLong = 2
ftWords FDouble = 2
ftWords _ = 1

stackWords :: [FT] -> Int
stackWords = sum . map ftWords

-- | Join two verification types at a control-flow merge: equal types
-- stay, @Null@ widens to the other reference side, two distinct
-- object types widen to their least upper bound, and everything else
-- degrades to @Top@ (the writer refuses a later reference load from
-- a @Top@ slot, so a bad join fails loudly instead of emitting an
-- unverifiable frame).
joinFT :: FT -> FT -> FT
joinFT a b
  | a == b = a
  | otherwise = case (a, b) of
      (FNull, FObj c) -> FObj c
      (FObj c, FNull) -> FObj c
      (FObj c1, FObj c2) -> FObj (commonSuperClass c1 c2)
      _ -> FTop

-- | Least upper bound for object types (JVMS §4.10.1.8): every RTS
-- runtime carrier (@Thunk@, @Con@, @Pap@, @MVar@, @TVar@, @Weak@,
-- @Fiber@, @Info@) and every array type has @java/lang/Object@ as
-- its direct superclass, so any two distinct object types join at
-- @java/lang/Object@.
commonSuperClass :: String -> String -> String
commonSuperClass c1 c2
  | c1 == c2 = c1
  | otherwise = "java/lang/Object"

-- | Write one local slot, preserving every higher local. A narrow
-- write into slot @s@ clobbers a wide value starting at @s - 1@
-- (JVMS §4.10.1.4: the second half of the wide value is gone, so the
-- start slot degrades to @Top@); a wide write into @s@ pads @s + 1@
-- and leaves every slot past @s + 1@ untouched.
setLocal :: Int -> FT -> Bool -> [FT] -> [FT]
setLocal slot typ wide locals =
  let wideStart = slot > 0 && isWide (get (slot - 1))
      put i v ls = take i ls ++ [v] ++ drop (i + 1) ls
      step1 = put slot typ locals
      step2 = if wide then put (slot + 1) FTop step1 else step1
      step3 = if wideStart then put (slot - 1) FTop step2 else step2
  in step3
  where
    get :: Int -> FT
    get i
      | i < 0 = FTop
      | otherwise = case drop i locals of
          (t : _) -> t
          [] -> FTop
    isWide :: FT -> Bool
    isWide FLong = True
    isWide FDouble = True
    isWide _ = False

-- | Pop @n@ words from the stack, refusing underflow.
popWords :: Int -> [FT] -> Either String [FT]
popWords n stack = go n stack
  where
    go :: Int -> [FT] -> Either String [FT]
    go 0 rest = Right rest
    go _ [] = Left "classfile writer: stack underflow"
    go k (top : rest)
      | ftWords top <= k = go (k - ftWords top) rest
      | otherwise = Left "classfile writer: misaligned stack pop"

-- | One op through the abstract state. Word and int loads push
-- their declared shape (the writer validates bounds, never types);
-- a reference load additionally requires the recorded slot to hold a
-- reference type; merges join conflicts to their least upper bound.
transferOp :: Int -> FinishedOp -> FlowState -> Either String FlowState
transferOp pos op st = case op of
  FLabel _ -> Right st
  FGoto _ -> Right st
  FIfNe _ -> pop1 st
  FIfEq _ -> pop1 st
  FIfLt _ -> pop1 st
  FLoadWord _ -> push FLong st
  FLoadRef slot -> do
    checkRefSlot slot (flowLocals st)
    push (localRefType slot (flowLocals st)) st
  FLoadInt _ -> push FInt st
  FStoreWord slot -> do
    rest <- popWords 2 (flowStack st)
    Right st { flowLocals = setLocal slot FLong True (flowLocals st), flowStack = rest }
  FStoreRef slot -> do
    (typ, rest) <- popOne (flowStack st)
    Right st { flowLocals = setLocal slot (storedRefType typ) False (flowLocals st), flowStack = rest }
  FStoreInt slot -> do
    rest <- popWords 1 (flowStack st)
    Right st { flowLocals = setLocal slot FInt False (flowLocals st), flowStack = rest }
  FLdcInt _ -> push FInt st
  FLdcLong _ -> push FLong st
  FGetField _ _ desc -> do
    typ <- parseFieldDesc desc
    rest <- popWords 1 (flowStack st)
    Right st { flowStack = typ : rest }
  FPutField _ _ desc -> do
    typ <- parseFieldDesc desc
    rest <- popWords (ftWords typ + 1) (flowStack st)
    Right st { flowStack = rest }
  FCheckCast cls -> do
    rest <- popWords 1 (flowStack st)
    Right st { flowStack = castOf cls : rest }
  FArrayLoad -> popPush 2 (FObj "java/lang/Object") st
  FArrayLoadLong -> popPush 2 FLong st
  FArrayLoadInt -> popPush 2 FInt st
  FArrayStore -> popOnly 3 st
  FArrayStoreLong -> popOnly 4 st
  FArrayStoreByte -> popOnly 3 st
  FNew _ -> push (FUninitNew pos) st
  -- | The bounded guest-array allocations replay as @ldc count@
  -- followed by @newarray@/@anewarray@: they pop nothing and push
  -- exactly one fresh array reference, matching the reference replay.
  FNewWordArray _ -> push (FObj "[J") st
  FNewRefArray _ -> push (FObj "[Ljava/lang/Object;") st
  FNewByteArray _ -> push (FObj "[B") st
  FDup -> case flowStack st of
    (top : _)
      | ftWords top == 1 -> Right st { flowStack = top : flowStack st }
      | otherwise -> Left "classfile writer: dup of a category-2 value"
    [] -> Left "classfile writer: stack underflow"
  FPop -> popOnly 1 st
  FPop2 -> popOnly 2 st
  FInvokeSpecial owner name desc -> invoke False owner name desc st
  FInvokeStatic owner name desc -> invoke True owner name desc st
  FInvokeVirtual owner name desc -> invoke False owner name desc st
  -- | An unknown-apply site pops its call-site lanes and pushes the
  -- target label exactly like the static @Apply.apply*@ entrypoint
  -- with the same descriptor: no receiver, no bootstrap linkage on
  -- the operand stack (the linkage is a class attribute).
  FInvokeDynamic _ _ desc -> indyEffect desc st
  -- | A cross-module @$direct@ site pops the same call-site lanes and
  -- pushes the target label exactly like the matching static
  -- @Info.invokeDirect*@ trampoline: the bootstrap linkage (callee
  -- coordinates plus arity) is a class attribute, never
  -- operand-stack traffic.
  FImportDynamic _ _ _ _ desc -> indyEffect desc st
  FIAdd -> popPush 2 FInt st
  FI2L -> popPush 1 FLong st
  FLMul -> popPush 4 FLong st
  FLAdd -> popPush 4 FLong st
  FLSub -> popPush 4 FLong st
  FLCmp -> popPush 4 FInt st
  FLAnd -> popPush 4 FLong st
  FLOr -> popPush 4 FLong st
  FLXor -> popPush 4 FLong st
  FLShl -> popPush 3 FLong st
  FLShr -> popPush 3 FLong st
  FLUShr -> popPush 3 FLong st
  FL2I -> popPush 2 FInt st
  FFAdd -> popPush 2 FFloat st
  FDAdd -> popPush 4 FDouble st
  FFMul -> popPush 2 FFloat st
  FDMul -> popPush 4 FDouble st
  FFDiv -> popPush 2 FFloat st
  FDDiv -> popPush 4 FDouble st
  FF2D -> popPush 1 FDouble st
  FD2F -> popPush 2 FFloat st
  FFCmpG -> popPush 2 FInt st
  FFCmpL -> popPush 2 FInt st
  FDCmpG -> popPush 4 FInt st
  FDCmpL -> popPush 4 FInt st
  FIReturn -> popOnly 1 st
  FAReturn -> popOnly 1 st
  FLReturn -> popOnly 2 st
  FReturn -> Right st
  where
    push :: FT -> FlowState -> Either String FlowState
    push typ s = Right s { flowStack = typ : flowStack s }
    pop1 :: FlowState -> Either String FlowState
    pop1 s = do
      rest <- popWords 1 (flowStack s)
      Right s { flowStack = rest }
    popPush :: Int -> FT -> FlowState -> Either String FlowState
    popPush n typ s = do
      rest <- popWords n (flowStack s)
      Right s { flowStack = typ : rest }
    popOnly :: Int -> FlowState -> Either String FlowState
    popOnly n s = do
      rest <- popWords n (flowStack s)
      Right s { flowStack = rest }
    -- | Either @invokedynamic@ site kind pops its call-site lanes and
    -- pushes the target label: the bootstrap linkage is a class
    -- attribute, never operand-stack traffic.
    indyEffect :: String -> FlowState -> Either String FlowState
    indyEffect desc s = do
      (args, ret) <- parseMethodDesc desc
      rest <- popWords (sum (map ftWords args)) (flowStack s)
      case ret of
        Nothing -> Right s { flowStack = rest }
        Just typ -> Right s { flowStack = typ : rest }
    -- | Popping one single-word value keeps its type: a reference
    -- store records the exact object type for later loads.
    popOne :: [FT] -> Either String (FT, [FT])
    popOne (top : rest)
      | ftWords top == 1 = Right (top, rest)
      | otherwise = Left "classfile writer: misaligned stack pop"
    popOne [] = Left "classfile writer: stack underflow"
    -- | A reference load is only legal from a slot holding a
    -- reference type: @Top@ (uninitialized locals, degraded joins),
    -- integers, longs and other non-reference content refuse loudly
    -- instead of emitting an @aload@ the verifier rejects.
    checkRefSlot :: Int -> [FT] -> Either String ()
    checkRefSlot slot locals = case drop slot locals of
      (FObj _ : _) -> Right ()
      (FNull : _) -> Right ()
      (FUninitNew _ : _) -> Right ()
      (FUninitThis : _) -> Right ()
      _ -> Left "classfile writer: aload from non-reference local slot"
    -- | A reference load replays the object type recorded in the slot;
    -- the slot check above already refused non-reference content, so
    -- the fallback below is unreachable for well-formed states.
    localRefType :: Int -> [FT] -> FT
    localRefType slot locals = case drop slot locals of
      (FObj cls : _) -> FObj cls
      (FNull : _) -> FNull
      (FUninitNew p : _) -> FUninitNew p
      (FUninitThis : _) -> FUninitThis
      _ -> FObj "java/lang/Object"
    -- | A reference store records the stored object type; non-object
    -- single-word values degrade to @java/lang/Object@.
    storedRefType :: FT -> FT
    storedRefType (FObj cls) = FObj cls
    storedRefType FNull = FNull
    storedRefType (FUninitNew p) = FUninitNew p
    storedRefType FUninitThis = FUninitThis
    storedRefType _ = FObj "java/lang/Object"
    invoke :: Bool -> String -> String -> String -> FlowState -> Either String FlowState
    invoke isStatic owner name desc s = do
      when (isStatic && name == "<init>")
        (Left "classfile writer: static <init>")
      (args, ret) <- parseMethodDesc desc
      rest <- popWords (sum (map ftWords args)) (flowStack s)
      (recv, operands) <- case (isStatic, rest) of
        (True, ops) -> Right (Nothing, ops)
        (False, top : ops) -> Right (Just top, ops)
        (False, []) -> Left "classfile writer: stack underflow"
      base <- case (name, recv) of
        ("<init>", Just from@(FUninitNew _)) -> Right (substitute from operands)
        ("<init>", Just FUninitThis) -> Right (substitute FUninitThis operands)
        ("<init>", _) -> Left "classfile writer: <init> on an initialized receiver"
        _ -> Right s { flowStack = operands }
      case ret of
        Nothing -> Right base
        Just typ -> Right base { flowStack = typ : flowStack base }
      where
        substitute :: FT -> [FT] -> FlowState
        substitute from operands =
          let to = FObj (normClass owner)
          in s { flowLocals = map (substFT from to) (flowLocals s)
               , flowStack = map (substFT from to) operands }
        substFT :: FT -> FT -> FT -> FT
        substFT from to cur = if cur == from then to else cur
    when :: Bool -> Either String () -> Either String ()
    when cond act = if cond then act else Right ()
    castOf :: String -> FT
    castOf s = FObj (normClass s)

-- | Control-flow successors of op position @i@ (positions run
-- @0..n@, where @n@ is past the last op). The ops travel in an
-- @IntMap@ keyed by position so successor and transfer lookups stay
-- logarithmic instead of scanning the op list per step.
successors :: Map.Map String Int -> IntMap.IntMap FinishedOp -> Int -> [Int]
successors labelPos byIndex i = case IntMap.lookup i byIndex of
  Nothing -> []
  Just op -> case op of
      FGoto t -> known t
      FIfNe t -> known t ++ [i + 1]
      FIfEq t -> known t ++ [i + 1]
      FIfLt t -> known t ++ [i + 1]
      FIReturn -> []
      FAReturn -> []
      FReturn -> []
      _ -> [i + 1]
  where
    known :: String -> [Int]
    known t = case Map.lookup t labelPos of
      Just p -> [p]
      Nothing -> []

-- | Run the worklist to a fixpoint: the state before every op plus
-- the peak stack depth in words. Stack-depth conflicts refuse: valid
-- code joins equal depths.
analyzeFlow :: [FinishedOp] -> FlowState -> Either String (Map.Map Int FlowState, Int)
analyzeFlow code entry = do
  let n = length code
      byIndex = IntMap.fromDistinctAscList (zip [0 ..] code)
      labelPos = Map.fromList [(name, idx) | (idx, FLabel name) <- zip [0 ..] code]
  loop labelPos byIndex n (Map.singleton 0 entry) (IntSet.singleton 0) 0
  where
    loop :: Map.Map String Int -> IntMap.IntMap FinishedOp -> Int
      -> Map.Map Int FlowState -> IntSet.IntSet -> Int
      -> Either String (Map.Map Int FlowState, Int)
    loop _ _ _ states queue peak
      | IntSet.null queue = Right (states, peak)
    loop labelPos byIndex n states queue peak =
      let (pos, rest) = IntSet.deleteFindMin queue
      in if pos < 0 || pos > n
        then loop labelPos byIndex n states rest peak
        else case Map.lookup pos states of
          Nothing -> loop labelPos byIndex n states rest peak
          Just st -> do
            let peak1 = max peak (stackWords (flowStack st))
            if pos == n
              then loop labelPos byIndex n states rest peak1
              else do
                op <- case IntMap.lookup pos byIndex of
                  Nothing -> Left "classfile writer: flow position outside the op stream"
                  Just found -> Right found
                st1 <- transferOp pos op st
                let peak2 = max peak1 (stackWords (flowStack st1))
                    nexts = successors labelPos byIndex pos
                (states1, queue1) <- mergeNexts states rest nexts st1
                loop labelPos byIndex n states1 queue1 peak2

    mergeNexts :: Map.Map Int FlowState -> IntSet.IntSet -> [Int] -> FlowState
      -> Either String (Map.Map Int FlowState, IntSet.IntSet)
    mergeNexts states queue [] _ = Right (states, queue)
    mergeNexts states queue (next : rest) st1 = case Map.lookup next states of
      Nothing -> mergeNexts (Map.insert next st1 states) (IntSet.insert next queue) rest st1
      Just old ->
        -- Depth conflicts compare WORD depth ('stackWords') as
        -- well as entry count: a category-2 value is one entry
        -- here but two JVM stack slots, so joining @[Long]@
        -- (one entry, two words) against @[Int]@ (one entry, one
        -- word) must refuse instead of widening to a one-entry
        -- @Top@ frame whose serialized height matches neither
        -- predecessor. The entry-count arm stays: word-equal but
        -- entry-misaligned stacks (@[Long]@ vs @[Int,Int]@)
        -- cannot join entrywise either. The locals-length arm
        -- is the same fail-closed shape: 'zipWith' below would
        -- silently truncate a mismatched tail, and every
        -- well-formed state carries exactly @maxLocals@ locals.
        if stackWords (flowStack old) /= stackWords (flowStack st1)
          || length (flowStack old) /= length (flowStack st1)
          || length (flowLocals old) /= length (flowLocals st1)
          then Left "classfile writer: stack depth conflict at a control-flow join"
          else
            let joined = FlowState
                  { flowLocals = zipWith joinFT (flowLocals old) (flowLocals st1)
                  , flowStack = zipWith joinFT (flowStack old) (flowStack st1)
                  }
            in if flowLocals joined == flowLocals old && flowStack joined == flowStack old
              then mergeNexts states queue rest st1
              else mergeNexts (Map.insert next joined states) (IntSet.insert next queue) rest st1

-- ------------------------------------------------------------ stack map frames

-- | Is this the internal name an @Object@ verification type may
-- carry into a frame? The frame encoder is the last gate before
-- bytes: every @FObj@ source upstream (descriptor parsing, cast
-- and @new@ validation, array literals, least-upper-bound joins)
-- already constrains its class, but a malformed name that reached
-- encoding would intern a @CONSTANT_Class@ HotSpot rejects at
-- verify time, so the frame layer re-checks the JVMS internal-name
-- shape itself instead of trusting every producer. Array class
-- names travel as their descriptor form (@[J@, @[[I@,
-- @[Ljava/lang/Object;@): one or more leading @[@ (at most 255
-- dimensions), then a primitive letter or an @L<internal>;@ body.
validFrameClass :: String -> Bool
validFrameClass cls = case cls of
  ('[' : _) -> validFrameArray cls
  _ -> validFrameInternal cls
  where
    validFrameInternal :: String -> Bool
    validFrameInternal name = case validateClassName name of
      Right () -> True
      Left _ -> False
    validFrameArray :: String -> Bool
    validFrameArray name =
      let (dims, rest) = span (== '[') name
      in length dims <= 255 && validFrameArrayBody rest
    validFrameArrayBody :: String -> Bool
    validFrameArrayBody [c] = c `elem` ("BCDFIJSZ" :: String)
    validFrameArrayBody ('L' : rest) = case reverse rest of
      (';' : revName) -> validFrameInternal (reverse revName)
      _ -> False
    validFrameArrayBody _ = False

-- | Encode one verification type, interning @Object@ classes. Wide
-- locals are single frame entries; the caller skips the pad slot. An
-- @Object@ class that is not a well-formed internal or array class
-- name refuses here (see 'validFrameClass'), and an uninitialized
-- object without a resolved code offset — or with an offset that
-- does not fit the @u2@ verification-type index — refuses instead
-- of silently degrading to @Top@ or masking into two bytes.
encodeFT :: CP -> Map.Map Int Int -> FT -> Either String (CP, [Word8])
encodeFT cp newOffsets typ = case typ of
  FTop -> Right (cp, [0x00])
  FInt -> Right (cp, [0x01])
  FFloat -> Right (cp, [0x02])
  FLong -> Right (cp, [0x04])
  FDouble -> Right (cp, [0x03])
  FNull -> Right (cp, [0x05])
  FObj cls ->
    if validFrameClass cls
      then
        let (cp1, ref) = cpClass cls cp
        in Right (cp1, [0x07, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])
      else Left ("classfile writer: frame class name is malformed: " ++ cls)
  FUninitThis -> Right (cp, [0x06])
  FUninitNew pos -> case Map.lookup pos newOffsets of
    Just off -> do
      checkU2 "uninitialized-object offset" off
      Right (cp, [0x08, fromIntegral ((off `shiftR` 8) .&. 0xff), fromIntegral (off .&. 0xff)])
    Nothing -> Left "classfile writer: uninitialized object without a code offset"

-- | Frame locals in slot order: wide values emit one entry and skip
-- the pad slot, matching JVMS 4.7.4.
encodeLocals :: CP -> Map.Map Int Int -> [FT] -> Either String (CP, [Word8])
encodeLocals cp _ [] = Right (cp, [])
encodeLocals cp newOffsets (typ : rest) = do
  (cp1, here) <- encodeFT cp newOffsets typ
  let skip = ftWords typ - 1
  (cp2, later) <- encodeLocals cp1 newOffsets (drop skip rest)
  Right (cp2, here ++ later)

-- | Fail closed when a StackMapTable @u2@ count overflows 65535.
checkU2 :: String -> Int -> Either String ()
checkU2 ctx n
  | n >= 0 && n <= 65535 = Right ()
  | otherwise =
      Left ("classfile writer: " ++ ctx ++ " exceeds 65535: " ++ show n)

-- | One @full_frame@ entry: @u1 255, u2 delta, locals, stack@.
encodeFrame :: CP -> Map.Map Int Int -> Int -> FlowState -> Either String (CP, [Word8])
encodeFrame cp newOffsets delta st = do
  -- offset_delta, number_of_locals and number_of_stack_items all
  -- travel as u2 in a full_frame: refuse overflow rather than
  -- masking it into a frame HotSpot rejects at verify time.
  checkU2 "frame offset_delta" delta
  checkU2 "frame locals" (countEntries (flowLocals st))
  checkU2 "frame stack" (length (flowStack st))
  (cp1, locBytes) <- encodeLocals cp newOffsets (flowLocals st)
  let nLoc = countEntries (flowLocals st)
  (cp2, stackBytes) <- encodeStack cp1 newOffsets (flowStack st)
  let nStack = length (flowStack st)
  Right (cp2, [0xff] ++ u2 delta ++ u2 nLoc ++ locBytes ++ u2 nStack ++ stackBytes)
  where
    countEntries :: [FT] -> Int
    countEntries [] = 0
    countEntries (t : ts) = 1 + countEntries (drop (ftWords t - 1) ts)
    encodeStack :: CP -> Map.Map Int Int -> [FT] -> Either String (CP, [Word8])
    encodeStack c _ [] = Right (c, [])
    encodeStack c no (t : ts) = do
      (c1, here) <- encodeFT c no t
      (c2, later) <- encodeStack c1 no ts
      Right (c2, here ++ later)

-- | Frame local entries in slot order: wide values contribute one
-- entry while the pad slot is skipped, exactly the entry sequence
-- 'encodeLocals' serializes. Used to recognize a @same_frame@
-- (identical locals, empty stack) without interning anything.
frameEntries :: [FT] -> [FT]
frameEntries [] = []
frameEntries (typ : rest) = typ : frameEntries (drop (ftWords typ - 1) rest)

-- Note [Deterministic StackMapTable Emission]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Frames travel in strictly ascending code-offset order: the stable
-- @sortOn@ fixes the order, and a duplicate or decreasing offset
-- refuses here instead of emitting a negative @offset_delta@ that
-- only HotSpot would reject at load. Each delta is relative to the
-- previous frame (@-1@ before the first). A frame whose locals repeat
-- the previous frame's entries with an empty stack and a @0..63@
-- delta travels as one @same_frame@ byte instead of a @full_frame@;
-- anything else keeps the exact historical @full_frame@ encoding.
-- The choice is a pure function of the sorted frame list, so emission
-- stays deterministic and byte-identical across runs. Frame bodies
-- accumulate in reverse and flatten once (@O(f)@, never @acc ++ [x]@).
-- See Note [Deterministic StackMapTable Emission] at 'encodeFrames'
-- and at the 'emitMethodCode' frame gate.

-- | The @StackMapTable@ body (See Note [Deterministic StackMapTable
-- Emission]). Every frame offset must name an instruction inside
-- the code array it annotates (@0 <= off < codeLength@): a frame
-- at or past the end of the code (or before its start) cannot be
-- the target of any branch and HotSpot rejects the whole table at
-- load, so the encoder refuses it here while the offending offset
-- is still attributable to its method.
encodeFrames :: CP -> Map.Map Int Int -> Int -> [(Int, FlowState)] -> Either String (CP, [Word8])
encodeFrames cp newOffsets codeLength frames = do
  checkU2 "StackMapTable frame count" (length frames)
  checkAscending (map fst sorted)
  mapM_ checkInCode (map fst sorted)
  go cp (-1) [] sorted []
  where
    checkInCode :: Int -> Either String ()
    checkInCode off
      | 0 <= off && off < codeLength = Right ()
      | otherwise =
          Left ("classfile writer: StackMapTable frame offset outside"
            ++ " the code array: " ++ show off
            ++ " (code length " ++ show codeLength ++ ")")
    -- Both callers dedupe offsets first, so the stable ascending
    -- @sortOn@ order matches the old insertion sort exactly, in
    -- @O(f log f)@ instead of @O(f^2)@.
    sorted :: [(Int, FlowState)]
    sorted = sortOn fst frames
    -- Total strictly-ascending gate over the sorted list: equal or
    -- decreasing neighbours refuse with the offending offset pair.
    checkAscending :: [Int] -> Either String ()
    checkAscending [] = Right ()
    checkAscending [_] = Right ()
    checkAscending (a : (b : rest))
      | a < b = checkAscending (b : rest)
      | otherwise =
          Left ("classfile writer: StackMapTable frame offsets not strictly"
            ++ " ascending: " ++ show a ++ " then " ++ show b)
    go :: CP -> Int -> [FT] -> [(Int, FlowState)] -> [[Word8]] -> Either String (CP, [Word8])
    go c _ _ [] revAcc = Right (c, u2 (length frames) ++ concat (reverse revAcc))
    go c prev prevEntries ((off, st) : rest) revAcc = do
      let delta = off - prev - 1
          entries = frameEntries (flowLocals st)
      (c1, entry) <-
        if prev /= -1 && null (flowStack st) && entries == prevEntries
          && 0 <= delta && delta <= 63
          then Right (c, [fromIntegral delta])
          else encodeFrame c newOffsets delta st
      go c1 off entries rest (entry : revAcc)

-- ------------------------------------------------------------ emitters

-- | Stack depth tracked through straight-line scaffolding:
-- @(current, peak)@ in words.
type Depth = (Int, Int)

bump :: Int -> Depth -> Depth
bump d (cur, peak) = let cur1 = cur + d in (cur1, max peak cur1)

-- | @ldc@ of a string constant.
ldcString :: String -> CP -> (CP, [Word8])
ldcString text cp =
  let (cp1, idx) = cpString text cp
  in if idx <= 255
    then (cp1, [0x12, fromIntegral idx])
    else (cp1, [0x13, fromIntegral ((idx `shiftR` 8) .&. 0xff), fromIntegral (idx .&. 0xff)])

refBytes :: (String -> String -> String -> CP -> (CP, Int)) -> Word8 -> String -> String -> String -> CP -> (CP, [Word8])
refBytes intern opc owner name desc cp =
  let (cp1, ref) = intern owner name desc cp
  in (cp1, [opc, fromIntegral ((ref `shiftR` 8) .&. 0xff), fromIntegral (ref .&. 0xff)])

fieldRefBytes :: Word8 -> String -> String -> String -> CP -> (CP, [Word8])
fieldRefBytes = refBytes cpField

methodRefBytes :: Word8 -> String -> String -> String -> CP -> (CP, [Word8])
methodRefBytes = refBytes cpMethod

ctorDesc :: String
ctorDesc = "([Lghcjvm/rts/Info;[Ljava/lang/Object;[Lghcjvm/rts/Info;)V"

kindCode :: InfoKind -> Int
kindCode Function = 1
kindCode ReturnPoint = 2
kindCode Thunk = 6

-- | One @infos@ array entry: @dup@, slot, @aload_0@, label, the
-- runtime name (the public name for a mapped entry, the recorded
-- name otherwise), then the factory operands from the recorded
-- info, then @aastore@. Thunks take @thunkBlock@ with the capture
-- proof bit; @Function@ and @ReturnPoint@ entries take
-- @blockWithFormal@ with the recorded kind and formal arity; every
-- other kind takes @block@, matching the reference writer's
-- operand order and factory selection.
emitInfoEntry :: Map.Map Int String -> CP -> Depth -> MethodInfo -> (CP, Depth, [Item])
emitInfoEntry pubNames cp dep info =
  let idx = miIndex info
      runtimeName = Map.findWithDefault (miName info) idx pubNames
      (cp1, slotB) = pushInt idx cp
      (cp2, labelB) = pushInt idx cp1
      (cp3, nameB) = ldcString runtimeName cp2
      (cp4, iwB) = pushInt (miIncomingW info) cp3
      (cp5, irB) = pushInt (miIncomingR info) cp4
      (cp6, swB) = pushInt (miSavedW info) cp5
      (cp7, srB) = pushInt (miSavedR info) cp6
  in case miKind info of
    Thunk ->
      let (cp8, proofB) = pushInt (if miCaptureFullWidth info then 1 else 0) cp7
          (cp9, callB) = methodRefBytes 0xb8 infoClass "thunkBlock"
            "(Lghcjvm/rts/Code;ILjava/lang/String;IIIIZ)Lghcjvm/rts/Info;" cp8
          dep1 = bump 10 dep
          dep2 = bump (-7) dep1
          dep3 = bump (-3) dep2
      in (cp9, dep3,
          [ IRaw [0x59], IRaw slotB, IRaw [0x2a], IRaw labelB
          , IRaw nameB, IRaw iwB, IRaw irB, IRaw swB, IRaw srB
          , IRaw proofB, IRaw callB, IRaw [0x53]
          ])
    Function -> formalEntry cp7 dep slotB labelB nameB iwB irB swB srB
    ReturnPoint -> formalEntry cp7 dep slotB labelB nameB iwB irB swB srB
    where
      formalEntry cpA depA slotB labelB nameB iwB irB swB srB =
        let (cp8, kindB) = pushInt (kindCode (miKind info)) cpA
            (cp9, formalB) = pushInt (miFormalArity info) cp8
            (cp10, callB) = methodRefBytes 0xb8 infoClass "blockWithFormal"
              "(Lghcjvm/rts/Code;IILjava/lang/String;IIIII)Lghcjvm/rts/Info;" cp9
            dep1 = bump 11 depA
            dep2 = bump (-8) dep1
            dep3 = bump (-3) dep2
        in (cp10, dep3,
            [ IRaw [0x59], IRaw slotB, IRaw [0x2a], IRaw labelB
            , IRaw kindB, IRaw nameB, IRaw iwB, IRaw irB, IRaw formalB
            , IRaw swB, IRaw srB, IRaw callB, IRaw [0x53]
            ])

-- | Total strict left fold replacing every former qualified
-- Data.List strict-fold site in this module (INV-QUAL-004): explicit
-- @[]@ \/ @(:)@ recursion with the accumulator forced at every step,
-- so the result is identical to the strict library fold on every
-- input with no partial indexing and no lazy left-nest space leak.
foldLeftStrict :: (b -> a -> b) -> b -> [a] -> b
foldLeftStrict _ acc [] = acc
foldLeftStrict f acc (x : xs) =
  let acc' = f acc x
  in acc' `seq` foldLeftStrict f acc' xs

-- | Stack-depth bumps folded left to right.
bumps :: [Int] -> Depth -> Depth
bumps ds dep = foldLeftStrict (flip bump) dep ds

-- | The body-literal pool population (exactly
-- @BodyLiteralPoolEmitter.emit@): @aload_0@, the pool size, a fresh
-- @Object[]@, then per literal @dup@, index, byte count, a fresh
-- @byte[]@ filled byte by byte, @Addr.staticBytes@ and @aastore@,
-- closed by the @bodyLiterals@ store. Net stack depth is zero; the
-- byte fill peaks at depth 8.
emitBodyLiterals :: String -> CP -> Depth -> [(Int, [Word8])] -> (CP, Depth, [Item])
emitBodyLiterals _ cp dep [] = (cp, dep, [])
emitBodyLiterals cls cp dep lits =
  let (cp1, nB) = pushInt (length lits) cp
      (cp2, objIdx) = cpClass "java/lang/Object" cp1
      anew =
        [0xbd, fromIntegral ((objIdx `shiftR` 8) .&. 0xff), fromIntegral (objIdx .&. 0xff)]
      dep0 = bumps [1, 1, 0] dep
      -- Per-literal item lists accumulate in reverse and flatten once,
      -- so pooling @l@ literals of @b@ total payload bytes is @O(b)@
      -- instead of @O(b^2)@; the flattened order is unchanged.
      (cp3, dep1, litRev) = foldLeftStrict stepLit (cp2, dep0, []) lits
      (cp4, putB) = fieldRefBytes 0xb5 cls "bodyLiterals" "[Ljava/lang/Object;" cp3
      dep2 = bump (-2) dep1
  in (cp4, dep2, [IRaw [0x2a], IRaw nB, IRaw anew] ++ reverse litRev ++ [IRaw putB])
  where
    stepLit :: (CP, Depth, [Item]) -> (Int, [Word8]) -> (CP, Depth, [Item])
    stepLit (c, d, rev) (idx, payload) =
      let (c1, idxB) = pushInt idx c
          (c2, lenB) = pushInt (length payload) c1
          (c3, addrB) = methodRefBytes 0xb8 "ghcjvm/rts/Addr" "staticBytes"
            "([B)Lghcjvm/rts/Addr;" c2
          d0 = bumps [1, 1, 1, 0] d
          (c4, d1, byteRev) = foldLeftStrict stepByte (c3, d0, []) (zip [0 ..] payload)
          d2 = bumps [0, -3] d1
          chunk = [IRaw [0x59], IRaw idxB, IRaw lenB, IRaw [0xbc, 8]]
            ++ reverse byteRev ++ [IRaw addrB, IRaw [0x53]]
      in (c4, d2, reverse chunk ++ rev)
    stepByte :: (CP, Depth, [Item]) -> (Int, Word8) -> (CP, Depth, [Item])
    stepByte (c, d, rev) (bidx, bval) =
      let (c1, iB) = pushInt bidx c
          (c2, vB) = pushInt (fromIntegral bval) c1
      in (c2, bumps [1, 1, 1, -3] d,
          IRaw [0x54] : IRaw vB : IRaw iB : IRaw [0x59] : rev)

-- | CAF registration after the @infos@ store (exactly
-- @ModuleCodeWriter@ lines 3307-3319): per slot @aload_2@, the
-- statics index, @CafRegistry.RUNTIME@, the key, the resolved
-- @infos[infoIndex]@ through @Thunk.cafThunk@ into
-- @putIfAbsent@, and @aastore@. Net stack depth is zero; each slot
-- peaks at depth 6.
emitCafs :: String -> CP -> Depth -> [(Int, String, Int)] -> (CP, Depth, [Item])
emitCafs _ cp dep [] = (cp, dep, [])
emitCafs cls cp dep cafs =
  -- Per-slot items accumulate in reverse and flatten once, so
  -- registering @k@ slots is @O(k)@ instead of @O(k^2)@.
  let (c, d, rev) = foldLeftStrict step (cp, dep, []) cafs
  in (c, d, reverse rev)
  where
    step :: (CP, Depth, [Item]) -> (Int, String, Int) -> (CP, Depth, [Item])
    step (c, d, rev) (staticsIdx, key, infoIdx) =
      let (c1, sB) = pushInt staticsIdx c
          (c2, regB) = refBytes cpField 0xb2 "ghcjvm/rts/CafRegistry" "RUNTIME"
            "Lghcjvm/rts/CafRegistry;" c1
          (c3, kB) = ldcString key c2
          (c4, fB) = fieldRefBytes 0xb4 cls "infos" "[Lghcjvm/rts/Info;" c3
          (c5, iB) = pushInt infoIdx c4
          (c6, cafB) = methodRefBytes 0xb8 "ghcjvm/rts/Thunk" "cafThunk"
            "(Lghcjvm/rts/Info;)Lghcjvm/rts/Thunk;" c5
          (c7, putB) = methodRefBytes 0xb6 "ghcjvm/rts/CafRegistry" "putIfAbsent"
            "(Ljava/lang/String;Ljava/lang/Object;)Ljava/lang/Object;" c6
          d1 = bumps [1, 1, 1, 1, 1, 0, 1, -1, 0, -2, -3] d
      in (c7, d1,
          IRaw [0x53] : IRaw putB : IRaw cafB : IRaw [0x32] : IRaw iB
            : IRaw fB : IRaw [0x2a] : IRaw kB : IRaw regB : IRaw sB
            : IRaw [0x2c] : rev)

-- | The public constructor: super call, table stores, the body-literal
-- pool, the @infos@ array fill, CAF registration, and @return@.
-- Straight-line, so no frames.
emitConstructor :: String -> Map.Map Int String -> [(Int, [Word8])] -> [(Int, String, Int)] -> CP -> [FinishedMethod] -> Either String (CP, BuiltMethod)
emitConstructor cls pubNames lits cafs cp methods = do
  let (cp1, superInit) = methodRefBytes 0xb7 superClass "<init>" "()V" cp
      (cp2, putImports) = fieldRefBytes 0xb5 cls "imports" "[Lghcjvm/rts/Info;" cp1
      (cp3, putStatics) = fieldRefBytes 0xb5 cls "statics" "[Ljava/lang/Object;" cp2
      (cp4, putCons) = fieldRefBytes 0xb5 cls "cons" "[Lghcjvm/rts/Info;" cp3
      base =
        [ IRaw [0x2a], IRaw superInit
        , IRaw [0x2a, 0x2b], IRaw putImports
        , IRaw [0x2a, 0x2c], IRaw putStatics
        , IRaw [0x2a, 0x2d], IRaw putCons
        ]
      depBase = bumps [1, -1, 2, -2, 2, -2, 2, -2] (0, 0)
      (cp5, depLits, litItems) = emitBodyLiterals cls cp4 depBase lits
      (cp6, infoArrIdx) = cpClass infoClass cp5
      slots = case [miIndex i | m <- methods, i <- fmInfos m] of
        [] -> 0
        (i : is) -> foldLeftStrict max i is + 1
      (cp7, slotBytes) = pushInt slots cp6
      anewBytes =
        [0xbd, fromIntegral ((infoArrIdx `shiftR` 8) .&. 0xff), fromIntegral (infoArrIdx .&. 0xff)]
      depInfos = bumps [1, 1, 0] depLits
      -- Per-entry items accumulate in reverse and flatten once, so
      -- filling @e@ info slots is @O(e)@ instead of @O(e^2)@.
      (cp8, depMid, entriesRev) = foldLeftStrict stepEntry (cp7, depInfos, []) allInfos
      (cp9, putInfos) = fieldRefBytes 0xb5 cls "infos" "[Lghcjvm/rts/Info;" cp8
      depAfterInfos = bump (-2) depMid
      (cp10, depEnd, cafItems) = emitCafs cls cp9 depAfterInfos cafs
      items = base ++ litItems
        ++ [IRaw [0x2a], IRaw slotBytes, IRaw anewBytes]
        ++ reverse entriesRev ++ [IRaw putInfos] ++ cafItems ++ [IRaw [0xb1]]
  (bytes, _, _) <- layoutItems items
  let (_, peak) = depEnd
  Right (cp10, BuiltMethod 0x0001 "<init>" ctorDesc peak 4 bytes Nothing)
  where
    allInfos :: [MethodInfo]
    allInfos = concatMap fmInfos methods
    stepEntry :: (CP, Depth, [Item]) -> MethodInfo -> (CP, Depth, [Item])
    stepEntry (c, d, rev) info =
      let (c1, d1, eItems) = emitInfoEntry pubNames c d info
      in (c1, d1, reverse eItems ++ rev)

-- | The public @info(int)@ lookup: the direct indexed @infos@ read.
emitInfoLookup :: String -> CP -> Either String (CP, BuiltMethod)
emitInfoLookup cls cp = do
  let (cp1, getInfos) = fieldRefBytes 0xb4 cls "infos" "[Lghcjvm/rts/Info;" cp
      items =
        [ IRaw [0x2a], IRaw getInfos, IRaw [0x1b], IRaw [0x32], IRaw [0xb0] ]
  (bytes, _, _) <- layoutItems items
  Right (cp1, BuiltMethod 0x0011 "info" "(I)Lghcjvm/rts/Info;" 2 2 bytes Nothing)

-- | The public @run(int,Fiber)@ dispatcher: @iload_1@ over a
-- @tableswitch@ spanning the lowest to highest placed label, one arm
-- per method (@aload_0; aload_2; invokespecial bN; ireturn@), and the
-- @Fiber.fault("no block with this label")@ default arm. Every arm
-- carries a @full_frame@ over @[this, int, Fiber]@.
emitRun :: String -> CP -> [FinishedMethod] -> [Int] -> Either String (CP, BuiltMethod)
emitRun cls cp methods vals = do
  -- Dispatch labels arrive validated pairwise-distinct, so the stable
  -- ascending @sortOn@ order matches the old quicksort exactly, in
  -- @O(m log m)@ instead of @O(m^2)@.
  -- See Note [Bounded dispatch span]
  (lo, hi) <- case vals of
    [] -> Left "classfile writer: run dispatch without a base method"
    (v : vs) -> Right (foldLeftStrict min v vs, foldLeftStrict max v vs)
  if toInteger hi - toInteger lo < 65536
    then Right ()
    else Left ("classfile writer: dispatch label span exceeds tableswitch capacity: " ++ show lo ++ ".." ++ show hi)
  let pairs = sortOn fst (zip vals methods)
      -- One @IntMap@ lookup per dense switch slot instead of a linear
      -- scan of the method pairs: @O(r log m)@ for @r@ slots.
      byVal = IntMap.fromList pairs
      armOf v = "run_arm_" ++ show v
      defName = "run_bad"
      armFor v = case IntMap.lookup v byVal of
        Just _ -> armOf v
        Nothing -> defName
      dense = [(v, armFor v) | v <- [lo .. hi]]
      entryLocals = FlowState [FObj cls, FInt, FObj fiberClass] []
      -- Arm call bytes accumulate in reverse and flatten once, so
      -- building @m@ arms is @O(m)@ instead of @O(m^2)@.
      (cp1, armCallsRev) = foldLeftStrict buildCall (cp, []) pairs
      armCalls = reverse armCallsRev
      (cp2, strB) = ldcString "no block with this label" cp1
      (cp3, faultB) = methodRefBytes 0xb6 fiberClass "fault" "(Ljava/lang/String;)I" cp2
      items =
        [IRaw [0x1b], ISwitch lo dense defName]
          ++ concatMap (armItems armOf) armCalls
          ++ [ ILab defName, IRaw [0x2c], IRaw strB, IRaw faultB, IRaw [0xac] ]
  (bytes, labelMap, _) <- layoutItems items
  rawFrames <- mapM (armFrame labelMap entryLocals) (map snd dense ++ [defName])
  (cp4, frameBytes) <- encodeFrames cp3 Map.empty (length bytes) (dedupeFrames rawFrames)
  Right (cp4, BuiltMethod 0x0011 "run" "(ILghcjvm/rts/Fiber;)I" 2 3 bytes (Just frameBytes))
  where
    buildCall :: (CP, [(Int, [Word8])]) -> (Int, FinishedMethod) -> (CP, [(Int, [Word8])])
    buildCall (c, rev) (v, m) =
      let (c1, callB) = methodRefBytes 0xb7 cls (fmName m) (fmDescriptor m) c
      in (c1, (v, callB) : rev)
    armItems :: (Int -> String) -> (Int, [Word8]) -> [Item]
    armItems nameOf (v, callB) =
      [ILab (nameOf v), IRaw [0x2a, 0x2c], IRaw callB, IRaw [0xac]]
    armFrame :: Map.Map String Int -> FlowState -> String -> Either String (Int, FlowState)
    armFrame labelMap st name = case Map.lookup name labelMap of
      Nothing -> Left ("classfile writer: run arm without an offset: " ++ name)
      Just off -> Right (off, st)
    dedupeFrames :: [(Int, FlowState)] -> [(Int, FlowState)]
    dedupeFrames = dedupeKeepLastOffset

-- | Drop @goto@ jumps whose target is the immediately following
-- label: branching to the next instruction is exactly fallthrough, so
-- the 3-byte @goto@ is dead weight. The rewrite is semantics- and
-- dataflow-preserving (a @goto@-to-next has the single successor @i+1@,
-- exactly the fallthrough edge), deterministic (a pure function of the
-- op stream), and keeps every label, frame and pool entry. Validation
-- still runs on the unelided 'FinishedMethod' above; only byte replay
-- observes the shorter stream, so all worker byte counts shrink by 3
-- per elided site with no verifier-meaning change.
elideFallthroughGotos :: [FinishedOp] -> [FinishedOp]
elideFallthroughGotos [] = []
elideFallthroughGotos (FGoto t : rest@(FLabel u : _))
  | t == u = elideFallthroughGotos rest
elideFallthroughGotos (op : rest) = op : elideFallthroughGotos rest

-- | One private worker: replay the op stream, resolve branches,
-- compute @max_stack@ by dataflow, and frame every label past the
-- entry. Fallthrough @goto@s are elided before analysis and replay
-- (see 'elideFallthroughGotos'); every offset, frame and pool map
-- below already observes the elided stream. Base @b\<N\>@ workers
-- stay @PRIVATE|FINAL@; @b\<N\>$direct@ and @b\<N\>$pure@ siblings
-- are @PUBLIC|FINAL@ so @Info.directEntry@ resolves them with an
-- unqualified @findVirtual@, matching @Codegen@.
emitMethodCode :: BsmTables -> String -> CP -> FinishedMethod -> Either String (CP, BuiltMethod)
emitMethodCode tables cls cp m = do
  let maxL = fmMaxLocals m
      code = elideFallthroughGotos (fmCode m)
  entryArgs <- case parseMethodDesc (fmDescriptor m) of
    Left why -> Left ("classfile writer: malformed worker descriptor: " ++ why)
    Right (args, _) -> Right args
  let entry = FlowState (entryLocals maxL entryArgs) []
  (states, peak) <- analyzeFlow code entry
  -- Instruction items accumulate in reverse and flatten once, so
  -- replaying @n@ ops is @O(n)@ instead of @O(n^2)@.
  (cp1, itemsRev) <- buildItems (cp, []) code
  let items = reverse itemsRev
  (bytes, _, itemOffs) <- layoutItems items
  let newOffsets = Map.fromList
        [(i, off) | (i, op, off) <- zip3 [0 ..] code itemOffs, isNewOp op]
      labelIndex = Map.fromList
        [(name, i) | (i, FLabel name) <- zip [0 ..] code]
      -- Positional offset map: @O(log n)@ lookup per branch/label
      -- instead of the @O(n)@ linear @(!!)@ scan.
      offMap = IntMap.fromDistinctAscList (zip [0 ..] itemOffs)
      branchTargets = ordNub [t | op <- code, t <- opTargets op]
      targetOffs =
        [off | t <- branchTargets, Just li <- [Map.lookup t labelIndex]
             , Just off <- [IntMap.lookup li offMap]]
      -- Every label carrying a frame must have a dataflow state:
      -- validation already refuses unreachable ops, so a missing
      -- state is an internal inconsistency and refuses here rather
      -- than silently dropping the frame and deferring an opaque
      -- verifier failure to class-load time (See Note
      -- [Deterministic StackMapTable Emission]).
      requiredFrames =
        [ (i, off)
        | (i, op, off) <- zip3 [0 ..] code itemOffs
        , FLabel _ <- [op]
        , off > 0 || off `elem` targetOffs
        ]
      frameAt :: (Int, Int) -> Either String (Int, FlowState)
      frameAt (i, off) = case Map.lookup i states of
        Just st -> Right (off, st)
        Nothing ->
          Left ("classfile writer method(" ++ fmName m
            ++ "): frame label without flow state at offset " ++ show off)
  rawFrames <- mapM frameAt requiredFrames
  let frameStates = dedupeOffsets rawFrames
  (cp2, frameBytes) <- encodeFrames cp1 newOffsets (length bytes) frameStates
  let frames = if null frameStates then Nothing else Just frameBytes
      flags = case workerSuffix (fmName m) of
        Just (_, "") -> 0x0012
        _ -> 0x0011
  Right (cp2, BuiltMethod flags (fmName m) (fmDescriptor m) peak maxL bytes frames)
  where
    -- | Entry locals for the worker descriptor: the receiver plus the
    -- declared lanes (wide @long@ lanes occupy their start slot plus
    -- a @Top@ pad), padded with @Top@ to @maxLocals@. For base
    -- @(Fiber)I@ workers this is exactly the historical
    -- @[this, fiber, Top..]@ state.
    entryLocals :: Int -> [FT] -> [FT]
    entryLocals maxL args =
      take maxL (expand (FObj cls : args) ++ repeat FTop)
      where
        expand :: [FT] -> [FT]
        expand [] = []
        expand (FLong : rest) = FLong : FTop : expand rest
        expand (FDouble : rest) = FDouble : FTop : expand rest
        expand (t : rest) = t : expand rest
    buildItems :: (CP, [Item]) -> [FinishedOp] -> Either String (CP, [Item])
    buildItems acc [] = Right acc
    buildItems acc (op : rest) = buildItem acc op >>= \acc' -> buildItems acc' rest
    buildItem :: (CP, [Item]) -> FinishedOp -> Either String (CP, [Item])
    buildItem (c, rev) op = do
      (c1, eItems) <- opToItem tables c op
      Right (c1, reverse eItems ++ rev)
    opTargets :: FinishedOp -> [String]
    opTargets (FGoto t) = [t]
    opTargets (FIfNe t) = [t]
    opTargets (FIfEq t) = [t]
    opTargets (FIfLt t) = [t]
    opTargets _ = []
    isNewOp :: FinishedOp -> Bool
    isNewOp (FNew _) = True
    isNewOp _ = False
    dedupeOffsets :: [(Int, FlowState)] -> [(Int, FlowState)]
    dedupeOffsets = dedupeKeepLastOffset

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
-- In this lane the duplicate gates are already 'Set'/'IntSet'
-- single-pass ('hasNoDups', 'hasNoDupsInt', 'dedupeKeepLastOffset'):
-- the B3 entries below index the remaining linear scan (the
-- @invokedynamic@ admission list) and pin the emitters with
-- byte-identical aliases, so the whole lane runs in O(N log N)
-- (See Note [B3 Native Image Writer Perf]).

-- | B3 indexed admission set: one strict 'Set' built from
-- 'admittedIndySites', so each @invokedynamic@ admission test is
-- O(log N).  Membership agrees with the legacy @`elem`@ scan on
-- every triple (See Note [B3 Native Image Writer Perf]).
admittedIndySetB3 :: Set.Set (String, String, String)
admittedIndySetB3 = Set.fromList admittedIndySites

-- | B3 admission predicate: identical verdicts to the legacy
-- @invokedynamic@ admission scan
-- (See Note [B3 Native Image Writer Perf]).
isAdmittedIndyB3 :: String -> String -> String -> Bool
isAdmittedIndyB3 bsm name desc =
  Set.member (bsm, name, desc) admittedIndySetB3

-- | B3 class writer: identical bytes and refusals to
-- 'writeCodeClass' (See Note [B3 Native Image Writer Perf]).
writeCodeClassB3 :: String -> [FinishedMethod] -> Either String BS.ByteString
writeCodeClassB3 = writeCodeClass

-- | B3 module writer: identical bytes and refusals to
-- 'writeModuleCodeClass' (See Note [B3 Native Image Writer Perf]).
writeModuleCodeClassB3 :: ModuleCodeSpec -> Either String BS.ByteString
writeModuleCodeClassB3 = writeModuleCodeClass

-- Note [Total last-wins resolution]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Applies to the final-instruction terminal check in the method validator
-- and the StackMapTable local-slot lookup: empty code is refused with
-- "method without code" and an out-of-range slot reads as @FTop@.
-- Partial @last@ and @(!!)@ are banned (INV-QUAL-004) because their
-- emptiness/bounds preconditions live in a distant guard that a later
-- edit can silently detach. Every site is resolved by pattern matching
-- on @reverse xs@ (last-wins: the final element decides) or @drop i xs@
-- with an explicit empty/out-of-range arm, so the failure mode is the
-- documented diagnostic or default, never a Prelude @errorEmptyList@.
-- Behaviour is unchanged on every previously reachable input.

-- Note [Total BootstrapMethods slot resolution]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'emitOp' resolves an @invokedynamic@ site against the slot tables
-- built from 'collectIndyBootstraps' / 'collectImportBootstraps'. Both
-- are derived from the same method list, so a miss cannot arise from
-- 'writeModuleCodeClass'; but 'emitOp' is reachable with caller-supplied
-- tables, and a Prelude @error@ there aborts the whole process instead
-- of refusing one module. A miss is now a @Left@ diagnostic naming the
-- bootstrap. 'emitPlainOp' keeps the two dynamic constructors as
-- explicit inert arms so a new 'FinishedOp' constructor still trips
-- -Wincomplete-patterns.

-- Note [Bounded dispatch span]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'emitRun' lowers the dispatch labels to one dense @tableswitch@.
-- Labels are validated pairwise distinct, not close together, so two
-- methods at labels 0 and 2^31-1 would materialise a two-billion-row
-- table before the 65535-byte code limit could refuse it. The span is
-- bounded up front (in 'Integer', so @maxBound - minBound@ cannot
-- wrap); an empty label list is a refusal, not @minimum []@.
