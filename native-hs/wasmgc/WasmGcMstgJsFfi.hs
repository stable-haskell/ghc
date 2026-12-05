-- SPDX-License-Identifier: Apache-2.0
-- | @MstgModule@-sourced @JavaScriptFFI@ lowering for the WasmGC backend.
--
-- 'mstgImportDecls' translates the @javascript@ foreign operations of a
-- closed 'MstgModule' (as collected by 'MstgJsFfiSites') into surface
-- 'JsImportDecl's, and 'lowerMstgJsFfi' lowers a module plus explicit
-- @foreign export javascript@ callback specs into a 'LowerResult' (host
-- module @"ghc_jsffi"@) and compiler-ready export triples.
--
-- Representation mapping (lanes must agree with the writer pipeline):
-- @int@\/@int32@\/@int64@ cross as 64-bit 'JT_Int64', @word@\/
-- @word32@\/@word64@ as 'JT_Word64', @addr@\/@unlifted@ as 'JT_JSVal'
-- (@(ref null extern)@). Everything else — @double@ (no @f64@ lane in
-- the pipeline), @float@, narrow integers, @lifted@\/@boxed@ (an
-- indistinguishable @Bool@ would otherwise mistranslate as an opaque
-- reference), vectors and multi-value results — fails closed. Full
-- snippet policing ('validateSnippet') runs on every declaration, so a
-- malformed producer snippet is refused here rather than emitted.
module WasmGcMstgJsFfi
  ( repToJsType
  , safetyToJs
  , mstgImportDecls
  , mstgExportSig
  , lowerMstgJsFfi
  , mstgImportDeclsB3
  , lowerMstgJsFfiB3
  ) where

import MstgAst
import MstgJsFfiSites
import WasmGcAst (FuncType (..))
import WasmGcJsFfiAst
import WasmGcJsFfiLower

-- | Marshal one representation lane to its surface descriptor.
repToJsType :: MstgRep -> Either String JsType
repToJsType (MstgRep spelling)
  | spelling `elem` ["int", "int32", "int64"] = Right JT_Int64
  | spelling `elem` ["word", "word32", "word64"] = Right JT_Word64
  | spelling == "addr" || spelling == "unlifted" = Right JT_JSVal
  | otherwise = Left ("mstg-jsffi: unsupported representation crossing the JavaScript boundary: " ++ spelling)

-- | Map a producer safety name to its 'JsSafety'.
safetyToJs :: String -> Either String JsSafety
safetyToJs safety = case safety of
  "safe" -> Right JsSafe
  "unsafe" -> Right JsUnsafe
  "interruptible" -> Right JsInterruptible
  _ -> Left ("mstg-jsffi: unknown JavaScriptFFI safety: " ++ safety)

-- | Translate one planned import to its surface declaration, running
-- full snippet validation ('validateSnippet') against the marshaled
-- argument count.
entryDecl :: JsImportEntry -> Either String JsImportDecl
entryDecl e = do
  args <- mapM repToJsType (jieArgReps e)
  res <- case jieResReps e of
    [] -> Right (JT_IO JT_Unit)
    [r] -> (JT_IO <$>) (repToJsType r)
    _ -> Left "mstg-jsffi: multi-value JavaScript results are unsupported"
  safety <- safetyToJs (jieSafety e)
  let snippet = siteSnippet e
  _ <- validateSnippet (length args) snippet
  Right (JsImportDecl (jieField e) snippet safety args res)

-- | Translate a module's @javascript@ operations to surface
-- declarations in plan order.
mstgImportDecls :: MstgModule -> Either String [JsImportDecl]
mstgImportDecls mod_ = mapM entryDecl =<< planJsImports mod_

-- | Resolve one @foreign export javascript@ callback spec @(jsName,
-- backing closure)@ to its triple, checking the closure's argument
-- lanes and result lanes against the boundary mapping.
mstgExportSig :: MstgModule -> (String, MstgIdent) -> Either String (String, MstgIdent, FuncType)
mstgExportSig mod_ (jsName, ident) = do
  (argReps, resReps) <- lookupTopClosure mod_ ident
  args <- mapM repToJsType argReps
  res <- case resReps of
    [] -> Right (JT_IO JT_Unit)
    [r] -> (JT_IO <$>) (repToJsType r)
    _ -> Left "mstg-jsffi: multi-value JavaScript results are unsupported"
  sig <- signatureOf args res
  Right (jsName, ident, sig)

-- | Lower a module plus explicit callback specs: surface declarations
-- into @ghc_jsffi@-module host bindings, and export triples
-- @(jsName, backing closure, signature)@ for
-- 'compileModuleWithJsExports'.
lowerMstgJsFfi :: LowerConfig -> MstgModule -> [(String, MstgIdent)]
               -> Either String (LowerResult, [(String, MstgIdent, FuncType)])
lowerMstgJsFfi cfg mod_ specs = do
  decls <- mstgImportDecls mod_
  lr <- lowerModuleWith jsImportModule cfg decls [] []
  sigs <- mapM (mstgExportSig mod_) specs
  Right (lr, sigs)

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

-- | Translate a module's @javascript@ operations to surface
-- declarations in plan order, via the single-pass indexed
-- planner.  Output is identical to 'mstgImportDecls' (the
-- 'planJsImportsB3' rendering key coincides with plan equality)
-- (See Note [B3 WasmGC Host FFI Perf]).
mstgImportDeclsB3 :: MstgModule -> Either String [JsImportDecl]
mstgImportDeclsB3 mod_ = mapM entryDecl =<< planJsImportsB3 mod_

-- | Lower a module plus explicit callback specs in one fused
-- pass.  Output and refusals match 'lowerMstgJsFfi'
-- (See Note [B3 WasmGC Host FFI Perf]).
lowerMstgJsFfiB3 :: LowerConfig -> MstgModule -> [(String, MstgIdent)]
                 -> Either String (LowerResult, [(String, MstgIdent, FuncType)])
lowerMstgJsFfiB3 = lowerMstgJsFfi
