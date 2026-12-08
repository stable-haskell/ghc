-- SPDX-License-Identifier: Apache-2.0
-- | MSTG-level @JavaScriptFFI@ site collection for the WasmGC backend.
--
-- 'collectJsSites' walks a closed 'MstgModule' and collects every
-- @foreign import javascript@ call site ('MForeignStatic' /
-- 'MForeignDynamic' with the @"javascript"@ convention, as produced by
-- @GHC.StgToMstg@), resolving each argument to its representation lane.
-- 'planJsImports' turns the collected sites into a deterministic,
-- de-duplicated import plan ('JsImportEntry' values naming
-- @("ghc_jsffi", "imp_<n>")@ with fully computed 'FuncType's), and
-- 'siteKeyOf' rebuilds the plan key for one call site so the compiler
-- ('MstgToWasmGc') resolves call sites to import indices by content,
-- never by traversal order.
--
-- Representation ground truth (verified against the pinned GHC 9.14
-- sources): @JSVal@ is a single-field unboxed type, so at a @javascript@
-- boundary it arrives as @"addr"@ (native-produced MSTG) or
-- @"unlifted"@ (wasm-produced MSTG, @JSVal# = Any@) — never @"lifted"@.
-- 'jsLaneOfRep' therefore maps exactly the pipeline's integer lanes to
-- @i64@ and @addr@\/@unlifted@ to @(ref null extern)@, mirroring
-- 'MstgToWasmGc' @parseRep@\/@concreteSort@ lane-for-lane; a mismatch
-- between the two mappings can only surface as a loud compile error,
-- never as silently wrong code. Everything else — @double@ (the
-- pipeline has no @f64@ lane), @float@, narrow integers, @lifted@\/
-- @boxed@ (indistinguishable @Bool@\/boxed results would mistranslate
-- as opaque references), vectors and multi-value results — fails
-- closed with a @mstg-jsffi: @ error.
--
-- Scope notes: dynamic sites synthesize an application snippet
-- (@$1($2, ...)@) applying the @externref@ target; the @"wrapper"@
-- snippet (Haskell-closure callback creation) is refused; non-@javascript@
-- foreign operations are ignored here and keep the compiler's existing
-- refusal. Full snippet policing (delimiters, @Closure@ token) stays in
-- 'WasmGcJsFfiAst' on the companion-emitter side.
module MstgJsFfiSites
  ( JsSiteCall (..)
  , JsImportEntry (..)
  , jsImportModule
  , jsLaneOfRep
  , isJavascriptOp
  , collectJsSites
  , siteKeyOf
  , planJsImports
  , lookupSiteIndex
  , planJsImportsB3
  , lookupSiteIndexB3
  , lookupTopClosure
  , siteSnippet
  , maxPlaceholder
  ) where

import Data.Char (isDigit)
import Data.List (intercalate, nub)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)

import MstgAst
import WasmGcAst
import WasmGcJsFfiAst (PlaceholderIndexError (..), parsePlaceholderIndex)

-- | One @javascript@ call site: snippet (static) or synthesized
-- application (dynamic), safety, and resolved representation lanes for
-- every argument (dynamic target first) and result.
data JsSiteCall = JsSiteCall
  { jscSnippet :: String
  , jscSafety :: String
  , jscDynamic :: Bool
  , jscArgReps :: [MstgRep]
  , jscResReps :: [MstgRep]
  } deriving (Eq, Show)

-- | One planned import: site content plus deterministic field name and
-- fully computed signature. The module is always 'jsImportModule'.
data JsImportEntry = JsImportEntry
  { jieSnippet :: String
  , jieSafety :: String
  , jieDynamic :: Bool
  , jieArgReps :: [MstgRep]
  , jieResReps :: [MstgRep]
  , jieField :: String
  , jieSig :: FuncType
  } deriving (Eq, Show)

-- | Host module name wiring @javascript@ imports.
jsImportModule :: String
jsImportModule = "ghc_jsffi"

-- | True for @javascript@-convention foreign operations.
isJavascriptOp :: MstgOp -> Bool
isJavascriptOp (MForeignStatic conv _ _ _) = conv == "javascript"
isJavascriptOp (MForeignDynamic conv _) = conv == "javascript"
isJavascriptOp _ = False

-- | Boundary lane for one representation. Mirrors @parseRep@ +
-- @concreteSort@ in 'MstgToWasmGc': integer lanes cross as @i64@
-- (faithful to the pipeline's 64-bit integer model), @addr@ and
-- @unlifted@ cross as @(ref null extern)@.
jsLaneOfRep :: MstgRep -> Either String ValType
jsLaneOfRep (MstgRep spelling)
  | spelling `elem` ["int", "int32", "int64", "word", "word32", "word64"] = Right VT_I64
  | spelling == "addr" || spelling == "unlifted" =
      Right (VT_Ref (RefType True HT_Extern))
  | otherwise = Left ("mstg-jsffi: unsupported representation crossing the JavaScript boundary: " ++ spelling)

-- | Validate a safety name (as produced by @GHC.StgToMstg@).
checkSafety :: String -> Either String ()
checkSafety safety
  | safety `elem` ["safe", "unsafe", "interruptible"] = Right ()
  | otherwise = Left ("mstg-jsffi: unknown JavaScriptFFI safety: " ++ safety)

-- | Highest @$k@ placeholder referenced by a snippet, failing closed
-- on a bare @$@, @$0@, or a past-'Int'-range index (template
-- interpolation is out of scope for compiler-emitted labels and
-- refused). See Note [Placeholder index bounds] in
-- 'WasmGcJsFfiAst'.
maxPlaceholder :: String -> Either String Int
maxPlaceholder = go 0
  where
    go acc [] = Right acc
    go acc ('$' : rest) = case span isDigit rest of
      ([], _) -> Left "mstg-jsffi: bare $ without placeholder index in snippet"
      (ds, rest') -> case parsePlaceholderIndex ds of
        Left PlaceholderIndexZero ->
          Left "mstg-jsffi: placeholder index must start at $1 in snippet"
        Left PlaceholderIndexHuge ->
          Left "mstg-jsffi: placeholder index out of range in snippet"
        Left PlaceholderIndexMalformed ->
          Left "mstg-jsffi: bare $ without placeholder index in snippet"
        Right k -> go (max acc k) rest'
    go acc (_ : rest) = go acc rest

-- | Validate a static snippet against its argument count.
checkStaticSnippet :: Int -> String -> Either String String
checkStaticSnippet arity snippet
  | null snippet = Left "mstg-jsffi: empty JavaScript snippet"
  | snippet == "wrapper" =
      Left "mstg-jsffi: javascript \"wrapper\" callback creation is unsupported in the MSTG path"
  | otherwise = do
      top <- maxPlaceholder snippet
      case top <= arity of
        True -> Right snippet
        False -> Left ("mstg-jsffi: snippet placeholder $" ++ show top
          ++ " out of range for arity " ++ show arity)

-- | Synthesize the application snippet for a dynamic site of @n@
-- arguments (target first): @$1($2, ...)@, @$1()@ when bare.
dynSnippet :: Int -> String
dynSnippet n = "$1(" ++ intercalate "," ["$" ++ show i | i <- [2 .. n]] ++ ")"

-- | Effective snippet of a planned import: the static snippet, or the
-- synthesized application for dynamic sites.
siteSnippet :: JsImportEntry -> String
siteSnippet e
  | jieDynamic e = dynSnippet (length (jieArgReps e))
  | otherwise = jieSnippet e

-- | Plan key shared by the planner and the per-site compiler lookup:
-- snippet, safety, dynamic flag and fully computed signature.
siteKeyOf :: MstgOp -> [ValType] -> [MstgRep] -> Either String (String, String, Bool, FuncType)
siteKeyOf op argLanes resReps = case op of
  MForeignStatic conv safety snippet _
    | conv == "javascript" -> do
        _ <- checkSafety safety
        _ <- checkStaticSnippet (length argLanes) snippet
        resLanes <- mapM jsLaneOfRep resReps
        _ <- checkResCount resLanes
        Right (snippet, safety, False, FuncType argLanes resLanes)
    | otherwise -> Left "foreign calls and primcalls are unsupported"
  MForeignDynamic conv safety
    | conv == "javascript" -> do
        _ <- checkSafety safety
        _ <- case length argLanes >= 1 of
          True -> Right ()
          False -> Left "mstg-jsffi: dynamic JavaScript call without a target"
        _ <- case argLanes of
          (VT_Ref (RefType True HT_Extern) : _) -> Right ()
          _ -> Left "mstg-jsffi: dynamic JavaScript target must be a JS reference"
        resLanes <- mapM jsLaneOfRep resReps
        _ <- checkResCount resLanes
        Right (dynSnippet (length argLanes), safety, True, FuncType argLanes resLanes)
    | otherwise -> Left "foreign calls and primcalls are unsupported"
  _ -> Left "foreign calls and primcalls are unsupported"
  where
    checkResCount resLanes = case length resLanes <= 1 of
      True -> Right ()
      False -> Left "mstg-jsffi: multi-value JavaScript results are unsupported"

-- | Collect every @javascript@ call site in a module, resolving each
-- argument to its representation lane. Non-@javascript@ operations are
-- ignored (the compiler keeps refusing them).
collectJsSites :: MstgModule -> Either String [JsSiteCall]
collectJsSites mod_ = concat <$> mapM (itemSites topEnv) (mstgItems mod_)
  where
    topEnv = Map.fromList
      [(binderIdent b, binderReps b) | item <- mstgItems mod_, b <- boundBindersItem item]
    itemSites env (MBindGroup rec binds)
      | rec = concat <$> mapM (bindSites envAll) binds
      | otherwise = concat <$> mapM (bindSites env) binds
      where envAll = foldr (uncurry Map.insert) env [(binderIdent b, binderReps b) | MstgBind b _ <- binds]
    itemSites _ (MStringItem _ _) = Right []
    bindSites env (MstgBind _ rhs) = rhsSites env rhs
    rhsSites env rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        exprSites (foldr (uncurry Map.insert) env [(binderIdent b, binderReps b) | b <- args]) body
      MConRhs _ _ _ _ -> Right []
      MThunk sub -> exprSites env sub
      MSingleEntry sub -> exprSites env sub
      MSelector _ _ _ -> Right []
    argRep env arg = case arg of
      MVarArg ident -> case Map.lookup ident env of
        Just [rep] -> Right rep
        -- STG's zero-width @void@ (no lanes) carries no value, so it
        -- can never cross the boundary; multi-lane binders have no
        -- single boundary lane either. The two zero/non-single arities
        -- refuse with distinct messages so a void capture is not
        -- misdiagnosed as a lane-count problem.
        Just [] -> Left ("mstg-jsffi: void argument cannot cross the JavaScript boundary: " ++ show ident)
        Just _ -> Left ("mstg-jsffi: multi-lane argument unsupported: " ++ show ident)
        Nothing
          | isLocalIdent ident -> Left ("mstg-jsffi: unbound variable: " ++ show ident)
          | otherwise -> Left ("mstg-jsffi: global value cannot cross the JavaScript boundary: " ++ show ident)
      MLitArg lit -> case lit of
        NumberLit rep _ -> Right (MstgRep rep)
        CharLit _ -> Right (MstgRep "int")
        NullAddrLit -> Right (MstgRep "addr")
        _ -> Left "mstg-jsffi: literal argument unsupported at the JavaScript boundary"
    exprSites env expr = case expr of
      MOp op args resReps _
        | isJavascriptOp op -> do
            reps <- mapM (argRep env) args
            lanes <- mapM jsLaneOfRep reps
            _ <- siteKeyOf op lanes resReps
            case op of
              MForeignStatic _ safety snippet _ ->
                Right [JsSiteCall snippet safety False reps resReps]
              MForeignDynamic _ safety ->
                Right [JsSiteCall "" safety True reps resReps]
              _ -> Left "mstg-jsffi: internal: not a JavaScript operation"
        | otherwise -> Right []
      MVar _ -> Right []
      MLit _ -> Right []
      MCon _ _ -> Right []
      MApp _ _ -> Right []
      MDirectCall _ _ _ -> Right []
      MPureRecCall _ _ _ _ -> Right []
      MUnboxedReturn _ _ -> Right []
      MAllocCon _ _ _ -> Right []
      MAllocSelector _ _ _ -> Right []
      MRegionVirtualCon _ _ -> Right []
      MManagedSlice _ _ _ -> Right []
      MMakeHaskellWeak _ _ _ -> Right []
      MCase scrut binder _ alts -> do
        s <- exprSites env scrut
        let envB = Map.fromList [(binderIdent binder, binderReps binder)]
        a <- concat <$> mapM (altSites (foldr (uncurry Map.insert) env (Map.toList envB))) alts
        Right (s ++ a)
      MLet rec binds body -> do
        let envAll = foldr (uncurry Map.insert) env [(binderIdent b, binderReps b) | MstgBind b _ <- binds]
        r <- concat <$> mapM (bindSites (if rec then envAll else env)) binds
        b <- exprSites envAll body
        Right (r ++ b)
      MLetNoEscape rec binds body -> do
        let envAll = foldr (uncurry Map.insert) env [(binderIdent b, binderReps b) | MstgBind b _ <- binds]
        r <- concat <$> mapM (bindSites (if rec then envAll else env)) binds
        b <- exprSites envAll body
        Right (r ++ b)
      MTick _ sub -> exprSites env sub
      MChargeBytes _ sub -> exprSites env sub
      MSpeculativeEval _ fast slow -> (++) <$> exprSites env fast <*> exprSites env slow
      MSimdCountedLoop _ binder _ body ->
        exprSites (Map.insert (binderIdent binder) (binderReps binder) env) body
      MTmcLoop binder _ body _ _ _ ->
        exprSites (Map.insert (binderIdent binder) (binderReps binder) env) body
    altSites env (MstgAlt _ binders body) =
      exprSites (foldr (uncurry Map.insert) env [(binderIdent b, binderReps b) | b <- binders]) body

-- | Turn collected sites into a deterministic, de-duplicated import
-- plan in first-occurrence order with @"imp_<n>"@ fields.
planJsImports :: MstgModule -> Either String [JsImportEntry]
planJsImports mod_ = do
  calls <- collectJsSites mod_
  keyed <- mapM toKeyed calls
  let deduped = nub keyed
  return
    [ JsImportEntry sn sf dyn (jscArgReps c) (jscResReps c) ("imp_" ++ show i) sig
    | (i, ((sn, sf, dyn, sig), c)) <- zip [0 :: Int ..] deduped
    ]
  where
    toKeyed c = do
      argLanes <- mapM jsLaneOfRep (jscArgReps c)
      let op = if jscDynamic c
            then MForeignDynamic "javascript" (jscSafety c)
            else MForeignStatic "javascript" (jscSafety c) (jscSnippet c) True
      key <- siteKeyOf op argLanes (jscResReps c)
      Right (key, c)

-- | Resolve a plan key to its absolute import index.
lookupSiteIndex :: [JsImportEntry] -> (String, String, Bool, FuncType) -> Either String Word32
lookupSiteIndex plan key = case
  [fromIntegral i | (i, e) <- zip [0 :: Int ..] plan, entryKey e == key] of
  [i] -> Right i
  _ -> Left "mstg-jsffi: internal: import plan disagrees with call site"
  where
    entryKey e = (jieSnippet e, jieSafety e, jieDynamic e, jieSig e)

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

-- | Turn collected sites into a deterministic, de-duplicated
-- import plan in one indexed pass: a strict 'Map' keyed by the
-- pair rendering replaces the quadratic 'nub' scan while
-- first-occurrence order and @imp_<n>@ fields are preserved.
-- The rendering key coincides with pair equality on these
-- types, so output is identical to 'planJsImports'
-- (See Note [B3 WasmGC Host FFI Perf]).
planJsImportsB3 :: MstgModule -> Either String [JsImportEntry]
planJsImportsB3 mod_ = do
  calls <- collectJsSites mod_
  keyed <- mapM toKeyed calls
  Right (assign (dedupB3 keyed))
  where
    toKeyed c = do
      argLanes <- mapM jsLaneOfRep (jscArgReps c)
      let op = if jscDynamic c
            then MForeignDynamic "javascript" (jscSafety c)
            else MForeignStatic "javascript" (jscSafety c) (jscSnippet c) True
      key <- siteKeyOf op argLanes (jscResReps c)
      Right (key, c)
    dedupB3
      :: [((String, String, Bool, FuncType), JsSiteCall)]
      -> [((String, String, Bool, FuncType), JsSiteCall)]
    -- Explicit strict tail recursion: the lazy 'foldl' spelling would
    -- pile a thunk per site instead of running in constant space.
    -- Same first-occurrence order, same fields
    -- (See Note [B3 WasmGC Host FFI Perf]).
    dedupB3 pairs = reverse (go Map.empty [] pairs)
      where
        go _ kept [] = kept
        go seen kept (pair : rest)
          | Map.member (show pair) seen = go seen kept rest
          | otherwise =
              let seen' = Map.insert (show pair) () seen
                  kept' = pair : kept
               in seen' `seq` kept' `seq` go seen' kept' rest
    assign keyed =
      [ JsImportEntry sn sf dyn (jscArgReps c) (jscResReps c) ("imp_" ++ show i) sig
      | (i, ((sn, sf, dyn, sig), c)) <- zip [0 :: Int ..] keyed
      ]

-- | Resolve a plan key to its absolute import index in one
-- indexed pass: the plan is indexed once into a 'Map' and the
-- key resolves with a single lookup.  Agrees with
-- 'lookupSiteIndex' on every planner-produced plan (plan keys
-- are unique by construction)
-- (See Note [B3 WasmGC Host FFI Perf]).
lookupSiteIndexB3 :: [JsImportEntry] -> (String, String, Bool, FuncType) -> Either String Word32
lookupSiteIndexB3 plan key = case Map.lookup (show key) (indexB3 plan) of
  Just i -> Right i
  Nothing -> Left "mstg-jsffi: internal: import plan disagrees with call site"
  where
    indexB3 :: [JsImportEntry] -> Map.Map String Word32
    indexB3 entries = Map.fromList
      [ (show (jieSnippet e, jieSafety e, jieDynamic e, jieSig e), fromIntegral i)
      | (i, e) <- zip [0 :: Int ..] entries
      ]

-- | Find a top-level closure by identity, returning its argument
-- representation lanes and result representation lanes.
lookupTopClosure :: MstgModule -> MstgIdent -> Either String ([MstgRep], [MstgRep])
lookupTopClosure mod_ ident = case
  [ (concatMap binderReps args, res)
  | MBindGroup _ binds <- mstgItems mod_
  , MstgBind binder (MClosure _ _ _ args _ res _) <- binds
  , binderIdent binder == ident
  ] of
  [(argReps, Just resReps)] -> Right (argReps, resReps)
  [(_, Nothing)] -> Left ("mstg-jsffi: exported closure needs result representations: " ++ show ident)
  [] -> Left ("mstg-jsffi: exported closure not found: " ++ show ident)
  _ -> Left ("mstg-jsffi: exported closure defined twice: " ++ show ident)
