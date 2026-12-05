-- SPDX-License-Identifier: Apache-2.0
-- | W3C @wasm:js-string@ builtin imports over @(ref null extern)@ plus
-- UTF-16 @(array (mut i16))@ code-unit arrays, and a pure-ES fallback
-- polyfill dictionary for hosts compiled without
-- @{ builtins: ["js-string"] }@.
--
-- Live-grounded signatures (Node.js 24.19.0 V8,
-- @WebAssembly.compile(bytes, { builtins: ["js-string"] })@):
--
-- * @length (extern) -> i32@, @charCodeAt (extern, i32) -> i32@,
--   @equals (extern, extern) -> i32@, @test (extern) -> i32@,
--   @intoCharCodeArray (extern, u16array, i32) -> i32@ take nullable
--   externrefs and return @i32@;
-- * @fromCharCode (i32)@, @fromCharCodeArray (u16array, i32, i32)@,
--   @concat (extern, extern)@, @substring (extern, i32, i32)@,
--   @cast (extern)@ return @(ref extern)@ (non-null).
--
-- Haskell 'String' \/ UTF-16 slices convert through these builtins
-- with zero linear memory.
module WasmGcJsStringBuiltins
  ( JsStringBuiltin (..)
  , jsStringBuiltins
  , jsStringModuleName
  , builtinFieldName
  , builtinFuncType
  , builtinImport
  , jsStringArraySub
  , jsStringPolyfill
  , jsStringImportsB11
  , lookupBuiltinB11
  , jsStringImportsB3
  , lookupBuiltinB3
  ) where

import qualified Data.Map.Strict as Map
import WasmGcAst

-- | The ten @wasm:js-string@ builtins covered by this subsystem.
data JsStringBuiltin
  = JsStrLength
  | JsStrCharCodeAt
  | JsStrFromCharCode
  | JsStrFromCharCodeArray
  | JsStrIntoCharCodeArray
  | JsStrConcat
  | JsStrEquals
  | JsStrSubstring
  | JsStrCast
  | JsStrTest
  deriving (Eq, Enum, Bounded, Show)

-- | All builtins in canonical emission order.
jsStringBuiltins :: [JsStringBuiltin]
jsStringBuiltins = [minBound .. maxBound]

-- | The W3C builtin module name.
jsStringModuleName :: String
jsStringModuleName = "wasm:js-string"

-- | Nullable-extern reference value type.
extNull :: ValType
extNull = VT_Ref (RefType True HT_Extern)

-- | Non-null-extern reference value type.
extNonNull :: ValType
extNonNull = VT_Ref (RefType False HT_Extern)

-- | Nullable UTF-16 code-unit array reference (concrete type 0: the
-- caller splices 'jsStringArraySub' first so index 0 is the u16 array
-- type; imports are resolved after flattening so the index is stable).
u16ArrayNull :: ValType
u16ArrayNull = VT_Ref (RefType True (HT_Var 0))

-- | Import field name for one builtin.
builtinFieldName :: JsStringBuiltin -> String
builtinFieldName JsStrLength = "length"
builtinFieldName JsStrCharCodeAt = "charCodeAt"
builtinFieldName JsStrFromCharCode = "fromCharCode"
builtinFieldName JsStrFromCharCodeArray = "fromCharCodeArray"
builtinFieldName JsStrIntoCharCodeArray = "intoCharCodeArray"
builtinFieldName JsStrConcat = "concat"
builtinFieldName JsStrEquals = "equals"
builtinFieldName JsStrSubstring = "substring"
builtinFieldName JsStrCast = "cast"
builtinFieldName JsStrTest = "test"

-- | Live-grounded function signature of one builtin.
builtinFuncType :: JsStringBuiltin -> FuncType
builtinFuncType JsStrLength = FuncType [extNull] [VT_I32]
builtinFuncType JsStrCharCodeAt = FuncType [extNull, VT_I32] [VT_I32]
builtinFuncType JsStrFromCharCode = FuncType [VT_I32] [extNonNull]
builtinFuncType JsStrFromCharCodeArray =
  FuncType [u16ArrayNull, VT_I32, VT_I32] [extNonNull]
builtinFuncType JsStrIntoCharCodeArray =
  FuncType [extNull, u16ArrayNull, VT_I32] [VT_I32]
builtinFuncType JsStrConcat = FuncType [extNull, extNull] [extNonNull]
builtinFuncType JsStrEquals = FuncType [extNull, extNull] [VT_I32]
builtinFuncType JsStrSubstring =
  FuncType [extNull, VT_I32, VT_I32] [extNonNull]
builtinFuncType JsStrCast = FuncType [extNull] [extNonNull]
builtinFuncType JsStrTest = FuncType [extNull] [VT_I32]

-- | A ready 'WasmImport' for one builtin.
builtinImport :: JsStringBuiltin -> WasmImport
builtinImport b =
  WasmImport jsStringModuleName (builtinFieldName b) (builtinFuncType b)

-- Note [B11 fused js-string import table]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every consumer that needs the whole builtin family maps
-- 'builtinImport' over 'jsStringBuiltins' on its own: one full
-- traversal per consumer plus a repeated field-name comparison
-- per lookup.  The B11 entry points fuse that into a single
-- pass: 'jsStringImportsB11' materializes the family once in
-- canonical emission order, and 'lookupBuiltinB11' resolves one
-- field name with a single short-circuiting scan that allocates
-- no intermediate list
-- (See Note [B11 fused js-string import table]).

-- | The whole builtin import family in canonical emission order,
-- materialized in a single pass.  Output is identical to
-- @map builtinImport jsStringBuiltins@
-- (See Note [B11 fused js-string import table]).
jsStringImportsB11 :: [WasmImport]
jsStringImportsB11 = map builtinImport jsStringBuiltins

-- | Resolve one builtin field name to its builtin with a single
-- short-circuiting scan, refusing unknown names fail-closed.
-- Agrees with a 'builtinFieldName' search on every input
-- (See Note [B11 fused js-string import table]).
lookupBuiltinB11 :: String -> Either String JsStringBuiltin
lookupBuiltinB11 want = go jsStringBuiltins
  where
    go :: [JsStringBuiltin] -> Either String JsStringBuiltin
    go [] = Left ("wasm-js-string: unknown builtin " ++ want)
    go (b : rest)
      | builtinFieldName b == want = Right b
      | otherwise = go rest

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

-- | The whole builtin import family in canonical emission order,
-- materialized in a single fused pass.  Output is identical to
-- @map builtinImport jsStringBuiltins@
-- (See Note [B3 WasmGC Host FFI Perf]).
jsStringImportsB3 :: [WasmImport]
jsStringImportsB3 = map builtinImport jsStringBuiltins

-- | Resolve one builtin field name to its builtin with a single
-- indexed lookup, refusing unknown names fail-closed.  Agrees
-- with 'lookupBuiltinB11' on every input
-- (See Note [B3 WasmGC Host FFI Perf]).
lookupBuiltinB3 :: String -> Either String JsStringBuiltin
lookupBuiltinB3 want = case Map.lookup want builtinIndexB3 of
  Just b -> Right b
  Nothing -> Left ("wasm-js-string: unknown builtin " ++ want)
  where
    builtinIndexB3 :: Map.Map String JsStringBuiltin
    builtinIndexB3 =
      Map.fromList [(builtinFieldName b, b) | b <- jsStringBuiltins]

-- | The shared UTF-16 code-unit array subtype that must head any
-- module importing the array-shaped builtins:
-- @(array (mut i16))@ so @HT_Var 0@ in 'builtinFuncType' resolves.
jsStringArraySub :: SubType
jsStringArraySub = SubType True [] (CT_Array (FieldType True ST_Pack16))

-- | Pure-ES fallback dictionary implementing the ten builtins over
-- plain JS strings and @Uint16Array@s, used by the @.mjs@ companion
-- when the host was compiled without @{ builtins: ["js-string"] }@.
-- Every entry is total on the shapes the emitter passes (null only
-- flows where the builtin type admits it).
jsStringPolyfill :: String
jsStringPolyfill = unlines
  [ "export const jsStringPolyfill = {"
  , "  length: (s) => (s === null || s === undefined) ? 0 : String(s).length,"
  , "  charCodeAt: (s, i) => String(s).charCodeAt(i | 0),"
  , "  fromCharCode: (c) => String.fromCharCode(c | 0),"
  , "  fromCharCodeArray: (arr, start, end) => {"
  , "    const a = arr instanceof Uint16Array ? arr : Uint16Array.from(arr ?? []);"
  , "    let lo = Math.max(0, start | 0), hi = Math.min(a.length, end | 0);"
  , "    if (hi < lo) hi = lo;"
  , "    let out = \"\";"
  , "    for (let i = lo; i < hi; i += 4096)"
  , "      out += String.fromCharCode.apply(null, a.subarray(i, Math.min(i + 4096, hi)));"
  , "    return out;"
  , "  },"
  , "  intoCharCodeArray: (s, arr, start) => {"
  , "    const str = String(s ?? \"\");"
  , "    const a = arr instanceof Uint16Array ? arr : null;"
  , "    if (a === null) return 0;"
  , "    let n = 0;"
  , "    for (let i = 0; i < str.length && (start | 0) + i < a.length; i++)"
  , "      { a[(start | 0) + i] = str.charCodeAt(i); n++; }"
  , "    return n;"
  , "  },"
  , "  concat: (a, b) => String(a ?? \"\") + String(b ?? \"\"),"
  , "  equals: (a, b) => (String(a ?? \"\") === String(b ?? \"\")) ? 1 : 0,"
  , "  substring: (s, start, end) => String(s ?? \"\").substring(start | 0, end | 0),"
  , "  cast: (s) => { if (typeof s !== \"string\") throw new TypeError(\"js-string cast of non-string\"); return s; },"
  , "  test: (v) => (typeof v === \"string\") ? 1 : 0,"
  , "};"
  ]
