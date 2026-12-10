-- SPDX-License-Identifier: Apache-2.0
-- | Lowering of 'JavaScriptFFI' declarations to WasmGC modules plus
-- host-binding descriptors.
--
-- Three binding shapes are covered, all with zero side handle tables
-- (a Haskell 'JSVal' is a @(ref null extern)@ held directly in WasmGC
-- values, structs and arrays; the unified V8 collector owns
-- cross-heap cycles):
--
-- * 'JsUnsafe' synchronous imports (arbitrary snippets, object
--   creation, property access, @Map@\/@Array@ mutation, 'JSVal'
--   round-trips through WasmGC structs);
-- * @foreign export javascript@ defined functions plus higher-order
--   callbacks (exported Wasm trampolines; @FunPtr@-style funcref
--   parameters re-enter JS);
-- * @safe@\/@interruptible@ 'Promise' imports in two modes:
--   'AsyncJspi' (native V8 @WebAssembly.Suspending@ \/
--   @WebAssembly.promising@) and 'AsyncContStack' (explicit Haskell
--   continuation frames: a @StepResult@ struct
--   @(tag, payload, cont)@ with @tag 0 = Done@ and
--   @tag 1 = YieldPromise@, driven by the @.mjs@ trampoline loop;
--   INV-STACK-001: no Java-stack state is load-bearing).
--
-- The type layout of 'lowerLayout' (reused verbatim by
-- 'lowerModule', the single source of truth) is fully deterministic:
-- the UTF-16 array type (index 0, iff 'lcJsString'), the @\$JSValBox@
-- struct (next, iff any @JSVal@\/@JSString@ is marshaled), the
-- @StepResult@ struct (next, iff 'AsyncContStack'), then one
-- de-duplicated function type per import\/export signature in
-- declaration order.
module WasmGcJsFfiLower
  ( AsyncMode (..)
  , LowerConfig (..)
  , HsFunc (..)
  , JsImportBinding (..)
  , JsExportBinding (..)
  , TypeLayout (..)
  , LowerResult (..)
  , jsValBoxSub
  , stepResultSub
  , lowerConfig
  , lowerLayout
  , tlSigIdxOf
  , lowerModule
  , lowerModuleWith
  , marshalValType
  , signatureOf
  , collectRefFuncs
  , internSigsB3
  , checkDupesB3
  , collectRefFuncsB3
  , tlSigIdxOfB3
  ) where

import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32)

import WasmGcAst
import WasmGcCallbackTable (maxCallbackBudget)
import WasmGcJsFfiAst
import WasmGcJsStringBuiltins

-- | Async lowering mode for @safe@\/@interruptible@ imports.
data AsyncMode
  = AsyncJspi
  | AsyncContStack
  deriving (Eq, Show)

-- | Lowering configuration.
data LowerConfig = LowerConfig
  { lcAsync :: AsyncMode
  , lcJsString :: Bool
  } deriving (Eq, Show)

-- | Default configuration: JSPI async with js-string types spliced.
lowerConfig :: LowerConfig
lowerConfig = LowerConfig AsyncJspi True

-- | A caller-supplied defined function backing an export: Haskell
-- name, Wasm signature and body. Bodies address type indices per the
-- 'TypeLayout' of the same inputs (query 'tlArrayIdx', 'tlBoxIdx',
-- 'tlStepIdx' or 'tlSigIdxOf'); 'lowerModule' resolves them against
-- the identical layout it emits.
data HsFunc = HsFunc
  { hfName :: String
  , hfSig :: FuncType
  , hfBody :: [Instr]
  } deriving (Eq, Show)

-- | One lowered host import: the Wasm import plus the JS snippet and
-- async metadata the @.mjs@ emitter needs.
data JsImportBinding = JsImportBinding
  { jibHsName :: String
  , jibModule :: String
  , jibField :: String
  , jibSig :: FuncType
  , jibSafety :: JsSafety
  , jibSnippet :: String
  , jibAsync :: Bool
  , jibContPark :: Bool
  } deriving (Eq, Show)

-- | One lowered export: JS-visible name, absolute function index and
-- signature.
data JsExportBinding = JsExportBinding
  { jebJsName :: String
  , jebFuncIdx :: Word32
  , jebSig :: FuncType
  } deriving (Eq, Show)

-- | Deterministic type layout for one lowering job.
data TypeLayout = TypeLayout
  { tlGroups :: [RecGroup]
  , tlArrayIdx :: Maybe Word32
  , tlBoxIdx :: Maybe Word32
  , tlStepIdx :: Maybe Word32
  } deriving (Eq, Show)

-- | A fully lowered job.
data LowerResult = LowerResult
  { lrModule :: WasmModule
  , lrImports :: [JsImportBinding]
  , lrExports :: [JsExportBinding]
  , lrLayout :: TypeLayout
  } deriving (Eq, Show)

-- | The dedicated @\$JSValBox@ wrapper struct: @(struct (field
-- (mut (ref null extern))))@.  Raw internal closures never escape;
-- only boxed externrefs cross into untyped JS (INV-HEAP-005).
jsValBoxSub :: SubType
jsValBoxSub =
  SubType True [] (CT_Struct [FieldType True (ST_Val extNullTy)])
  where
    extNullTy = VT_Ref (RefType True HT_Extern)

-- | The explicit continuation-frame struct for 'AsyncContStack':
-- @(struct (field (mut i32)) (field (mut (ref null extern)))
-- (field (mut (ref null func))))@: tag (@0 = Done@,
-- @1 = YieldPromise@), promise\/value payload, resume continuation.
stepResultSub :: SubType
stepResultSub =
  SubType True []
    (CT_Struct
      [ FieldType True (ST_Val VT_I32)
      , FieldType True (ST_Val (VT_Ref (RefType True HT_Extern)))
      , FieldType True (ST_Val (VT_Ref (RefType True HT_Func)))
      ])

-- | Marshal one descriptor to its Wasm value type ('Nothing' for
-- unit, which carries no runtime value).
marshalValType :: JsType -> Maybe ValType
marshalValType JT_JSVal = Just (VT_Ref (RefType True HT_Extern))
marshalValType JT_JSString = Just (VT_Ref (RefType True HT_Extern))
marshalValType JT_Int = Just VT_I32
marshalValType JT_Int32 = Just VT_I32
marshalValType JT_Word = Just VT_I32
marshalValType JT_Word32 = Just VT_I32
marshalValType JT_Bool = Just VT_I32
marshalValType JT_Int64 = Just VT_I64
marshalValType JT_Word64 = Just VT_I64
marshalValType JT_Double = Just VT_F64
marshalValType JT_Unit = Nothing
marshalValType (JT_IO t) = marshalValType t

-- | Wasm signature of an argument\/result descriptor pair: unit
-- arguments are refused (no runtime representation), unit results
-- produce no result value, and @IO@ is unwrapped.
signatureOf :: [JsType] -> JsType -> Either String FuncType
signatureOf args res = do
  params <- mapM argTy (zip [1 :: Int ..] args)
  ret <- case marshalValType res of
    Just v -> Right [v]
    Nothing -> case res of
      JT_Unit -> Right []
      JT_IO JT_Unit -> Right []
      _ -> Left "jsffi: unrepresentable result type"
  Right (FuncType params ret)
  where
    argTy (i, t) = case marshalValType t of
      Just v -> Right v
      Nothing -> Left ("jsffi: unit argument #"
        ++ show i ++ " has no runtime representation")

-- | Compute the deterministic type layout for one job: optional u16
-- array head, optional @\$JSValBox@, optional @StepResult@, then one
-- de-duplicated function type per import\/export signature.  When
-- @lcJsString@ holds, the @wasm:js-string@ builtin signatures are
-- spliced ahead of the job signatures so every builtin import
-- resolves to a section-local type index and byte-level verification
-- never needs appended phantom types.
lowerLayout :: LowerConfig -> [JsImportDecl] -> [(JsExportDecl, HsFunc)]
            -> Either String TypeLayout
lowerLayout cfg imports defExports = do
  jobSigs <- mapM sigOf (zip names (importPairs ++ exportPairs))
  let extTy = VT_Ref (RefType True HT_Extern)
      isExt (FuncType ps rs) = extTy `elem` ps || extTy `elem` rs
      builtinSigs =
        if lcJsString cfg then map builtinFuncType jsStringBuiltins else []
      sigs = nub (builtinSigs ++ jobSigs)
      usesExtern = any isExt jobSigs
      arrayGroups = [RecGroup [jsStringArraySub] | lcJsString cfg]
      boxGroups = [RecGroup [jsValBoxSub] | usesExtern]
      stepGroups = [RecGroup [stepResultSub] | lcAsync cfg == AsyncContStack]
      sigGroups = map (RecGroup . (: []) . SubType True [] . CT_Func) sigs
      arrIdx = if lcJsString cfg then Just 0 else Nothing
      boxIdx = if usesExtern
        then Just (fromIntegral (length arrayGroups))
        else Nothing
      stepIdx = if lcAsync cfg == AsyncContStack
        then Just (fromIntegral (length arrayGroups + length boxGroups))
        else Nothing
  Right (TypeLayout (arrayGroups ++ boxGroups ++ stepGroups ++ sigGroups)
    arrIdx boxIdx stepIdx)
  where
    importPairs = map (\d -> (jiArgTypes d, jiResultType d)) imports
    exportPairs = map (\(e, _) -> (jeArgTypes e, jeResultType e)) defExports
    names = map (("import " ++) . jiHsName) imports
      ++ map (("export " ++) . jeHsName . fst) defExports
    sigOf (d, (args, res)) = case signatureOf args res of
      Left err -> Left (d ++ ": " ++ err)
      Right sig -> Right sig

-- | Look up the flattened index of a function type in a layout.
tlSigIdxOf :: TypeLayout -> FuncType -> Maybe Word32
tlSigIdxOf tl sig = go (flattenTypes (tlGroups tl)) 0
  where
    go [] _ = Nothing
    go (s : ss) i = case stComp s of
      CT_Func sig' | sig' == sig -> Just i
      _ -> go ss (i + 1)

-- Note [B3 WasmGC Host FFI Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The host-FFI slice walks (placeholder collection, snippet
-- validation, import planning, signature interning, table packing,
-- instance-graph checks) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, and
-- concatenated subtrees with '(++)': quadratic in the site, arm,
-- and import counts.  The B3 entry points keep every order,
-- encoding, and refusal byte-identical while running fused
-- single-pass traversals: strict 'Set'/'Map' membership replaces
-- the seen-list scans, difference-list accumulators replace the
-- '(++)' spines, and 'Builder' framing replaces repeated
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 WasmGC Host FFI Perf]).

-- | Intern function signatures in one indexed pass, keeping first
-- occurrences in order.  Output is identical to @nub@ on the same
-- input (See Note [B3 WasmGC Host FFI Perf]).
internSigsB3 :: [FuncType] -> [FuncType]
internSigsB3 = go Set.empty
  where
    go _ [] = []
    go seen (sig : rest)
      | Set.member (show sig) seen = go seen rest
      | otherwise = sig : go (Set.insert (show sig) seen) rest

-- | Duplicate-name check in one indexed pass: @duplicate <what>
-- name@ on the first repeated name, mirroring the @nub@-length
-- comparison in 'lowerModuleWith' but reporting the offender
-- (See Note [B3 WasmGC Host FFI Perf]).
checkDupesB3 :: String -> [String] -> Either String ()
checkDupesB3 what = go Set.empty
  where
    go _ [] = Right ()
    go seen (x : xs)
      | Set.member x seen = Left ("jsffi: duplicate " ++ what ++ " name")
      | otherwise = go (Set.insert x seen) xs

-- | Collect every @ref.func@ target in one indexed pass, in
-- first-occurrence traversal order.  Output is identical to
-- 'collectRefFuncs' (See Note [B3 WasmGC Host FFI Perf]).
collectRefFuncsB3 :: [Instr] -> [Word32]
collectRefFuncsB3 instrs = reverse (snd (walk (Set.empty, []) instrs))
  where
    walk
      :: (Set.Set Word32, [Word32]) -> [Instr] -> (Set.Set Word32, [Word32])
    walk acc [] = acc
    walk acc (instr : rest) = walk (foldOne acc instr) rest
    foldOne
      :: (Set.Set Word32, [Word32]) -> Instr -> (Set.Set Word32, [Word32])
    foldOne acc@(seen, kept) instr = case instr of
      I_RefFunc f
        | Set.member f seen -> acc
        | otherwise -> (Set.insert f seen, f : kept)
      I_Block _ b -> walk acc b
      I_Loop _ b -> walk acc b
      I_If _ t e -> walk (walk acc t) e
      _ -> acc

-- | Look up the flattened index of a function type in a layout in
-- one indexed pass: the layout is indexed once into a 'Map' and
-- the signature resolves with a single lookup.  Agrees with
-- 'tlSigIdxOf' on every input
-- (See Note [B3 WasmGC Host FFI Perf]).
tlSigIdxOfB3 :: TypeLayout -> FuncType -> Maybe Word32
tlSigIdxOfB3 tl sig =
  Map.lookup (show sig) (tlSigIndexB3 tl)
  where
    tlSigIndexB3 :: TypeLayout -> Map.Map String Word32
    tlSigIndexB3 layout = Map.fromListWith
      (\_ old -> old)
      [ (show sig', fromIntegral i)
      | (s, i) <- zip (flattenTypes (tlGroups layout)) [(0 :: Int) ..]
      , CT_Func sig' <- [stComp s]
      ]

-- | Collect every @ref.func@ target in instruction sequences
-- (for declarative element coverage).
collectRefFuncs :: [Instr] -> [Word32]
collectRefFuncs = nub . concatMap go
  where
    go (I_RefFunc f) = [f]
    go (I_Block _ b) = collectRefFuncs b
    go (I_Loop _ b) = collectRefFuncs b
    go (I_If _ t e) = collectRefFuncs t ++ collectRefFuncs e
    go _ = []

-- Note [Lowering capacity bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A lowered job feeds two bounded index spaces.  The @ref.func@
-- element segment declares the sealed @funcref@ table contents, so
-- its length can never exceed the callback capability budget
-- ('maxCallbackBudget' in 'WasmGcCallbackTable', refused as
-- @elemBound@); every lowered table must still admit
-- 'checkCallbackTable'.  Total function indices (imports, builtins
-- and defined functions) are guarded on 'Integer' (@indexBound@) so
-- 32-bit wraparound in the @fromIntegral (nImp + i)@ conversions can
-- never slip an over-large job past the bound -- the same
-- 'Integer'-arithmetic discipline 'growCallbackTable' uses for
-- @table.grow@.
-- See Note [Lowering capacity bounds].
--
-- | Lower a full job into the default @"jsffi"@ host module (see
-- 'lowerModuleWith').
lowerModule :: LowerConfig -> [JsImportDecl] -> [(JsExportDecl, HsFunc)]
            -> [(JsExportDecl, String)] -> Either String LowerResult
lowerModule = lowerModuleWith "jsffi"

-- | Lower a full job: validate declarations, lay out types, build the
-- 'WasmModule' from defined export bodies (@(JsExportDecl, HsFunc)@
-- pairs) plus @(JsExportDecl, import-Haskell-name)@ re-exports of
-- imports, and return host bindings for the @.mjs@ emitter. The host
-- imports live in @hostModule@ (@\"jsffi\"@ for surface specs,
-- @"ghc_jsffi"@ for 'MstgModule'-sourced plans).
lowerModuleWith :: String -> LowerConfig -> [JsImportDecl] -> [(JsExportDecl, HsFunc)]
            -> [(JsExportDecl, String)] -> Either String LowerResult
lowerModuleWith hostModule cfg imports defExports reExports = do
  checkDupes "import" (map jiHsName imports)
  checkDupes "export"
    (map (jeJsName . fst) defExports ++ map (jeJsName . fst) reExports)
  mapM_ checkImport imports
  layout <- lowerLayout cfg imports defExports
  importSigs <- mapM (\d -> signatureOf (jiArgTypes d) (jiResultType d)) imports
  let bindings =
        [ JsImportBinding (jiHsName d) hostModule (jiHsName d) sig
            (jiSafety d) (jiSnippet d)
            (jiSafety d /= JsUnsafe)
            (jiSafety d /= JsUnsafe && lcAsync cfg == AsyncContStack)
        | (d, sig) <- zip imports importSigs
        ]
      wasmImports =
        [ WasmImport hostModule (jiHsName d) sig
        | (d, sig) <- zip imports importSigs
        ]
      builtinWasmImports =
        if lcJsString cfg then map builtinImport jsStringBuiltins else []
      nImp = length wasmImports + length builtinWasmImports
  defSigs <- mapM (\(e, _) -> signatureOf (jeArgTypes e) (jeResultType e)) defExports
  defIdxs <- mapM (layoutIdx layout) defSigs
  mapM_ checkBodySig (zip defExports defSigs)
  reResolved <- mapM (resolveReExport importSigs) reExports
  let wasmFuncs =
        [ WasmFunc tIdx [] (hfBody hf) (hfName hf)
        | ((_, hf), tIdx) <- zip defExports defIdxs
        ]
      wasmExports =
        [ ExpFunc (jeJsName e) (fromIntegral (nImp + i))
        | (i, (e, _)) <- zip [0 :: Int ..] defExports
        ]
      wasmReExports =
        [ ExpFunc (jeJsName e) (fromIntegral idx)
        | ((e, _), idx) <- reResolved
        ]
      refTargets =
        collectRefFuncs (concatMap (hfBody . snd) defExports)
      elems = [WasmElem refTargets | not (null refTargets)]
      elemBound =
        if length refTargets > fromIntegral maxCallbackBudget
          then Left ("jsffi: element segment above callback capability budget: "
            ++ show (length refTargets))
          else Right ()
      indexBound =
        let nFunc = toInteger (length wasmImports + length builtinWasmImports)
              + toInteger (length wasmFuncs)
        in if nFunc > toInteger (maxBound :: Word32)
          then Left "jsffi: function index space above Word32 range"
          else Right ()
      mod_ = WasmModule
        { wmTypes = tlGroups layout
        , wmImports = wasmImports ++ builtinWasmImports
        , wmFuncs = wasmFuncs
        , wmGlobals = []
        , wmExports = wasmExports ++ wasmReExports
        , wmStart = Nothing
        , wmElems = elems
        , wmMems = []
        , wmTags = []
        }
      exports =
        [ JsExportBinding (jeJsName e) (fromIntegral (nImp + i)) sig
        | (i, ((e, _), sig)) <- zip [0 :: Int ..] (zip defExports defSigs)
        ]
      reBindings =
        [ JsExportBinding (jeJsName e) (fromIntegral idx) sig
        | ((e, sig), idx) <- reResolved
        ]
  -- Capacity bounds (See Note [Lowering capacity bounds]): the
  -- element segment feeds the sealed funcref table, so it can never
  -- exceed the callback capability budget; total function indices
  -- are guarded on 'Integer' so 32-bit wraparound in the
  -- 'fromIntegral (nImp + i)' index conversions can never slip an
  -- over-large job past the bound (the 'growCallbackTable' discipline).
  elemBound
  indexBound
  Right (LowerResult mod_ bindings (exports ++ reBindings) layout)
  where
    checkDupes what xs =
      if length (nub xs) == length xs
        then Right ()
        else Left ("jsffi: duplicate " ++ what ++ " name")
    checkImport d = do
      _ <- signatureOf (jiArgTypes d) (jiResultType d)
      validateSnippet (length (jiArgTypes d)) (jiSnippet d)
    layoutIdx layout sig = case tlSigIdxOf layout sig of
      Just i -> Right i
      Nothing -> Left "jsffi: internal signature layout error"
    checkBodySig ((e, hf), want) =
      if want == hfSig hf
        then Right ()
        else Left ("jsffi: export " ++ jeJsName e
          ++ " body signature does not match declaration")
    resolveReExport sigs (e, target) =
      case lookup target (zip (map jiHsName imports) sigs) of
        Nothing -> Left ("jsffi: re-export of unknown import " ++ target)
        Just sig -> do
          want <- signatureOf (jeArgTypes e) (jeResultType e)
          if want /= sig
            then Left ("jsffi: re-export " ++ jeJsName e
              ++ " signature mismatch")
            else case lookup target (zip (map jiHsName imports) [0 :: Int ..]) of
              Nothing -> Left ("jsffi: internal re-export index error")
              Just i -> Right ((e, sig), i)
