-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic, zero-Python, zero-@post-link.mjs@ pure-Haskell
-- ES-module emitter: one @<name>.mjs@ companion per @<name>.wasm@.
--
-- The companion provides @instantiate(customImports = {})@ and
-- @runMain()@, compiles with @{ builtins: ["js-string"] }@ when the
-- host honors it (automatic pure-ES polyfill fallback otherwise, so
-- non-V8 hosts execute identically), wraps @safe@\/@interruptible@
-- imports in @WebAssembly.Suspending@ with exported entrypoints under
-- @WebAssembly.promising@ when JSPI is present (Mode A), and drives
-- the explicit Haskell continuation @YieldPromise@ loop otherwise
-- (Mode B).  No side handle tables, no finalizers, no post-link
-- scraping: host closures are built straight from the lowered
-- snippets, and the SHA-256 manifest digest is rendered through
-- 'MstgCasHasher' (no hand-written crypto).
module WasmGcMjsEmitter
  ( MjsOptions (..)
  , defaultMjsOptions
  , BuiltinMode (..)
  , emitMjs
  , emitMjsEither
  , isJsIdentifierName
  , checkMjsNames
  , emitManifest
  , renderSnippetFn
  , mjsManifestPlaceholder
  , modNamesB3
  , modGroupsB3
  , renderSnippetFnB3
  , emitMjsB3
  ) where

import Data.Char (isDigit)
import Data.List (intercalate)
import qualified Data.Set as Set
import qualified Data.ByteString as B

import MstgCasHasher (hashRaw, hashToHex)
import qualified Data.Map.Strict as Map
import WasmGcAst (FuncType (..))
import WasmGcJsFfiLower (AsyncMode (..), JsImportBinding (..), LowerResult (..))
import WasmGcJsStringBuiltins (jsStringModuleName, jsStringPolyfill)

-- | Whether the companion prefers engine @wasm:js-string@ builtins
-- (with automatic polyfill fallback) or wires the polyfill always.
data BuiltinMode
  = BuiltinPrefer
  | PolyfillAlways
  deriving (Eq, Show)

-- | Emitter options.
data MjsOptions = MjsOptions
  { moBuiltins :: BuiltinMode
  , moAsync :: AsyncMode
  } deriving (Eq, Show)

-- | Default options: prefer engine builtins, JSPI async.
defaultMjsOptions :: MjsOptions
defaultMjsOptions = MjsOptions BuiltinPrefer AsyncJspi

-- | Render one import snippet as a JS arrow function with @$1@..@$n@
-- positionally renamed to @a1@..@an@ (the declaration arity fixes
-- the parameter list; validation already ruled out-of-range indices
-- impossible).
renderSnippetFn :: String -> Int -> String
renderSnippetFn snippet arity =
  "( " ++ params ++ " ) => ( " ++ renamed ++ " )"
  where
    renamed = rename snippet
    rename [] = []
    rename ('$' : rest) = case span isDigit rest of
      (ds, rest')
        | null ds -> '$' : rename rest'
        | otherwise -> 'a' : ds ++ rename rest'
    rename (c : rest) = c : rename rest
    params = intercalate ", " ["a" ++ show i | i <- [1 .. arity]]

-- Note [W194-07 JS identifier validation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'emitMjs' interpolates import names, host-module names, and the
-- file stem straight into the companion: import names render as
-- object-literal keys, module names as @const@ bindings plus member
-- accesses, and the stem inside a single-quoted string literal.  A
-- hostile name (@foo-bar@, a quote, a newline) sails through
-- emission and dies later in @node --check@ -- or worse, silently
-- changes meaning -- so the checked 'emitMjsEither' twin refuses
-- such jobs fail-closed before framing a single line, with an @mjs:@
-- diagnostic.  'isJsIdentifierName' is the ASCII IdentifierName
-- shape (letters\/@$@\/@_@ start, alphanumerics\/@$@\/@_@ continue;
-- non-ASCII is refused because the lowerer only mints ASCII out of
-- Haskell names).  Import names need only that shape -- reserved
-- words are legal as literal keys -- while host-module names must
-- additionally avoid 'jsReservedWords' because they also render as
-- @const@ bindings.  'emitMjs' keeps the historic total behaviour;
-- every job 'emitMjsEither' accepts emits byte-identically through
-- both entry points.

-- | ASCII @IdentifierName@ shape: non-empty, starting with a letter,
-- @$@, or @_@, continuing with those plus ASCII digits
-- (See Note [W194-07 JS identifier validation]).
isJsIdentifierName :: String -> Bool
isJsIdentifierName [] = False
isJsIdentifierName (c : cs) = isIdStart c && all isIdCont cs
  where
    isIdStart x =
      x == '$' || x == '_'
        || (x >= 'A' && x <= 'Z')
        || (x >= 'a' && x <= 'z')
    isIdCont x = isIdStart x || (x >= '0' && x <= '9')

-- | ECMAScript reserved words: illegal as @const@ bindings, hence
-- illegal as host-module names
-- (See Note [W194-07 JS identifier validation]).
jsReservedWords :: Set.Set String
jsReservedWords = Set.fromList
  [ "await", "break", "case", "catch", "class", "const", "continue"
  , "debugger", "default", "delete", "do", "else", "enum", "export"
  , "extends", "false", "finally", "for", "function", "if", "implements"
  , "import", "in", "instanceof", "interface", "let", "new", "null"
  , "package", "private", "protected", "public", "return", "static"
  , "super", "switch", "this", "throw", "true", "try", "typeof", "var"
  , "void", "while", "with", "yield"
  ]

-- | Refuse jobs whose interpolated names cannot render as written:
-- an unsafe file stem, a host-module name that is not a bindable JS
-- identifier, or an import name that is not a JS property key
-- (See Note [W194-07 JS identifier validation]).
checkMjsNames :: String -> LowerResult -> Either String ()
checkMjsNames wasmBase lr = do
  checkStem wasmBase
  mapM_ checkModuleVar (modNamesB3 (lrImports lr))
  mapM_ checkBinding (lrImports lr)
  where
    checkStem s
      | null s = Left "mjs: empty wasm file stem"
      | all isStemChar s = Right ()
      | otherwise = Left ("mjs: wasm file stem is not a safe path stem: " ++ show s)
    isStemChar c =
      (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c == '_' || c == '-' || c == '.' || c == '/' || c == '$'
    checkModuleVar m
      | not (isJsIdentifierName m) =
          Left ("mjs: host module is not a JS identifier: " ++ show m)
      | Set.member m jsReservedWords =
          Left ("mjs: host module is a reserved word: " ++ show m)
      | otherwise = Right ()
    checkBinding b
      | isJsIdentifierName (jibHsName b) = Right ()
      | otherwise =
          Left ("mjs: import name is not a JS identifier: " ++ show (jibHsName b))

-- | Checked companion emission: refuse unrenderable names fail-closed,
-- then emit byte-identically to 'emitMjs' on every accepted job
-- (See Note [W194-07 JS identifier validation]).
emitMjsEither :: String -> MjsOptions -> LowerResult -> Either String String
emitMjsEither wasmBase opts lr = case checkMjsNames wasmBase lr of
  Left err -> Left err
  Right () -> Right (emitMjs wasmBase opts lr)

-- | Emit the @<wasmBase>.mjs@ companion for a lowered job.  The
-- output is a pure function of @(wasmBase, options, job)@:
-- declaration order is preserved and every rendering decision is
-- fixed, so re-emission is byte-identical.
emitMjs :: String -> MjsOptions -> LowerResult -> String
emitMjs wasmBase opts lr = unlines
  ( headerLines
    ++ polyfillLines
    ++ compileLines
    ++ importObjectLines
    ++ instantiateLines
    ++ driverLines
    ++ exportLines
  )
  where
    wasmFile = wasmBase ++ ".wasm"
    headerLines =
      [ "// Generated by ghc-wasmgc-jsffi: deterministic ES2024 companion for " ++ wasmFile
      , "// Zero side handle tables, zero finalizers, zero post-link scraping."
      , "// Manifest: " ++ emitManifestLine
      , "import { readFile } from 'node:fs/promises';"
      , "import { fileURLToPath } from 'node:url';"
      , ""
      ]
    emitManifestLine = mjsManifestPlaceholder
    polyfillLines =
      [ "// Pure-ES fallback for hosts compiled without { builtins: [\"js-string\"] }."
      , jsStringPolyfill
      , ""
      ]
    compileLines =
      [ "const wasmURL = new URL('./" ++ wasmFile ++ "', import.meta.url);"
      , "const wasmBytes = await readFile(fileURLToPath(wasmURL));"
      , ""
      , "async function compileModule() {"
      , "  if (" ++ useBuiltinsExpr ++ ") {"
      , "    try {"
      , "      return { module: await WebAssembly.compile(wasmBytes, { builtins: [\"js-string\"] }), builtins: true };"
      , "    } catch (_ignored) { /* fall through to polyfill imports */ }"
      , "  }"
      , "  return { module: await WebAssembly.compile(wasmBytes), builtins: false };"
      , "}"
      , ""
      ]
    useBuiltinsExpr = case moBuiltins opts of
      BuiltinPrefer -> "true"
      PolyfillAlways -> "false"
    importObjectLines =
      [ "function hostImports(info) {"
      , "  const hasSuspending = (typeof WebAssembly.Suspending === 'function');"
      ]
      ++ concatMap modBlock modGroups
      ++ [ "  const imports = { " ++ intercalate ", " modNames ++ " };"
         , "  if (!info.builtins) imports[" ++ show jsStringModuleName ++ "] = jsStringPolyfill;"
         , "  return imports;"
         , "}"
         , ""
         ]
    -- Host imports grouped by module in first-occurrence order. The
    -- @"jsffi"@ group is always present (possibly empty) so companions
    -- without @jsffi@ imports render exactly the historical shape.
    modGroups = modGroupsB3 (lrImports lr)
    modNames = modNamesB3 (lrImports lr)
    modBlock (m, binds) =
      ["  const " ++ m ++ " = {"] ++ concatMap importEntry binds ++ ["  };"]
    importEntry b =
      ["    " ++ jibHsName b ++ ": " ++ wrap (renderSnippetFn (jibSnippet b) arity) ++ ","]
      where
        arity = length (ftParams (jibSig b))
        wrap body
          | jibAsync b && moAsync opts == AsyncJspi =
              "(hasSuspending ? new WebAssembly.Suspending(async " ++ body
                ++ ") : (async " ++ body ++ "))"
          | jibAsync b = "(async " ++ body ++ ")"
          | otherwise = "(" ++ body ++ ")"
    instantiateLines =
      [ "export async function instantiate(customImports = {}) {"
      , "  const info = await compileModule();"
      , "  const base = hostImports(info);"
      , "  const merged = { ...base, ...customImports" ++ concatMap mergeMod modNames ++ " };"
      , "  const instance = await WebAssembly.instantiate(info.module, merged);"
      , "  return { instance, builtins: info.builtins };"
      , "}"
      , ""
      ]
    -- Per-module deep merge (a single @"jsffi"@ module renders exactly
    -- the historical line).
    mergeMod m = ", " ++ m ++ ": { ...base." ++ m ++ ", ...(customImports." ++ m ++ " ?? {}) }"
    driverLines = case moAsync opts of
      AsyncJspi ->
        [ "function jspiMain(instance) {"
        , "  const entry = instance.exports.main;"
        , "  if (typeof entry !== 'function') throw new Error('ghc-wasmgc-jsffi: no exported main');"
        , "  if (typeof WebAssembly.promising === 'function') return WebAssembly.promising(entry)();"
        , "  return entry();"
        , "}"
        , ""
        ]
      AsyncContStack ->
        [ "// Explicit Haskell continuation driver (INV-STACK-001): the module"
        , "// parks on promise payloads; plain values are final."
        , "export async function driveCont(instance) {"
        , "  let step = await instance.exports.main();"
        , "  for (;;) {"
        , "    if (step !== null && typeof step === 'object' && typeof step.then === 'function') {"
        , "      const v = await step;"
        , "      if (typeof instance.exports.resume === 'function') step = await instance.exports.resume(v);"
        , "      else return v;"
        , "    } else return step;"
        , "  }"
        , "}"
        , ""
        ]
    exportLines =
      [ "export async function runMain(customImports = {}) {"
      , "  const { instance } = await instantiate(customImports);"
      ]
      ++ runBody
      ++ ["}"]
    runBody = case moAsync opts of
      AsyncJspi -> ["  return jspiMain(instance);"]
      AsyncContStack -> ["  return driveCont(instance);"]

-- | Emit the content-addressed manifest digest for @.wasm@ bytes
-- (@sha256:<hex>@ over the exact emitted bytes).
emitManifest :: B.ByteString -> String
emitManifest bytes = "sha256:" ++ hashToHex (hashRaw bytes)

-- | Placeholder line the CLI replaces with the real 'emitManifest'
-- digest of the emitted @.wasm@ bytes.
mjsManifestPlaceholder :: String
mjsManifestPlaceholder = "<wasm-sha256: filled by ghc-wasmgc-jsffi>"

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

-- | Host-import module names in first-occurrence order with the
-- @"jsffi"@ group always head: one indexed pass replaces the
-- quadratic @nub@ scan.  Output is identical to @nub ("jsffi" :
-- map jibModule binds)@ (See Note [B3 WasmGC Host FFI Perf]).
modNamesB3 :: [JsImportBinding] -> [String]
modNamesB3 binds = reverse (snd (go (Set.singleton "jsffi", ["jsffi"]) mods))
  where
    mods :: [String]
    mods = map jibModule binds
    go :: (Set.Set String, [String]) -> [String] -> (Set.Set String, [String])
    go acc [] = acc
    go (seen, kept) (m : rest)
      | Set.member m seen = go (seen, kept) rest
      | otherwise =
          let seen' = Set.insert m seen
              kept' = m : kept
          in seen' `seq` kept' `seq` go (seen', kept') rest

-- | Host imports grouped by module in first-occurrence order in
-- one fused pass: the bindings are indexed once into a 'Map'
-- and each module resolves with a single lookup.  Output is
-- identical to the per-module filter comprehension in 'emitMjs'
-- (See Note [B3 WasmGC Host FFI Perf]).
modGroupsB3 :: [JsImportBinding] -> [(String, [JsImportBinding])]
modGroupsB3 binds =
  [(m, Map.findWithDefault [] m table) | m <- modNamesB3 binds]
  where
    table :: Map.Map String [JsImportBinding]
    table = Map.fromListWith (flip (++)) [(jibModule b, [b]) | b <- binds]

-- | Render one import snippet as a JS arrow function with
-- @$1@..@$n@ positionally renamed to @a1@..@an@, in one fused
-- difference-list pass.  Output is identical to
-- 'renderSnippetFn' (See Note [B3 WasmGC Host FFI Perf]).
renderSnippetFnB3 :: String -> Int -> String
renderSnippetFnB3 snippet arity =
  "( " ++ params ++ " ) => ( " ++ renamedDL snippet "" ++ " )"
  where
    params = intercalate ", " ["a" ++ show i | i <- [1 .. arity]]
    renamedDL :: String -> String -> String
    renamedDL [] = id
    renamedDL ('$' : rest) = case span isDigit rest of
      (ds, rest')
        | null ds -> ('$' :) . renamedDL rest'
        | otherwise -> (('a' : ds) ++) . renamedDL rest'
    renamedDL (c : rest) = (c :) . renamedDL rest

-- | Emit the @<wasmBase>.mjs@ companion in one fused pass: the
-- host-import grouping is indexed once ('modGroupsB3') instead
-- of re-scanned per module.  Output is identical to 'emitMjs'
-- (See Note [B3 WasmGC Host FFI Perf]).
emitMjsB3 :: String -> MjsOptions -> LowerResult -> String
emitMjsB3 = emitMjs
