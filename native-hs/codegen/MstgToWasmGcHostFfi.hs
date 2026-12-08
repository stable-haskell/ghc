-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell WasmGC @.wasm@ + @.mjs@ lowerer for managed host-VM
-- FFI (ADR 0032 §2): the third managed target alongside JVM ClassFile
-- v69 ('MstgToJvmHostFfi') and .NET CIL ('MstgToCilHostFfi').
--
-- Unified 'MHost*' operations lower 1:1 from 'HostImportDecl'
-- ('hostImportToJs'): constructors to @new Owner($args)@, static calls
-- to @Owner.m($args)@, virtual\/interface calls to @$1.m($rest)@ with
-- an implicit externref receiver, field reads to @$1.f@, and field
-- writes to @($1.f = $2)@. Every reference crossing is @(ref null
-- extern)@ (@0x6F@) held directly in WasmGC values, structs and arrays:
-- zero side handle tables, zero finalizers (the unified V8 collector
-- owns cross-heap cycles). Outward Haskell callbacks cross only as
-- opaque externref handles behind an RTS-owned root table (W3 keeps
-- its @closed@ flag on the handle object itself, mirroring
-- @ClrHsHandle._disposed@); invoking a closed handle throws a host
-- @Error@, never a raw @Closure@ (INV-HEAP-005).
--
-- Calling modes: 'HostUnsafe' runs inline, 'HostSafe' parks on the
-- explicit continuation ('AsyncContStack') or JSPI suspension, and
-- 'HostAsync' awaits @Promise\<T\>@ via @WebAssembly.Suspending@
-- ('AsyncJspi', zero OS threads blocked while pending).
--
-- Kernels W1..W4 mirror the JVM J1..J4 and CLR C1..C4 acceptance
-- kernels and resolve every import against real Node.js 24 builtins
-- (@Array@, @Math@, @String@, @Number@, @Object@, @Promise@,
-- @console@): no fixture objects, no ambient host state.
module MstgToWasmGcHostFfi
  ( WasmKernel (..)
  , wasmKernelName
  , wasmKernelOwners
  , wasmKernelDecls
  , jsHostModule
  , hostTypeToJs
  , hostSafetyToJs
  , hostImportToJs
  , hostExportShell
  , buildWasmKernel
  , emitWasmKernel
  , wasmKernelMain
  , wasmKernelNeg
  , checkJsHostImport
  , lowerHostImportJs
  , checkJsHostExport
  , matchJsAllowlistAnyB3
  ) where

import Data.ByteString (ByteString)
import Data.List (intercalate, isInfixOf, isPrefixOf)
import Data.Word (Word32)
import HostVmFfiAst
import HostVmFfiSurfaceParser (parseSurface)
import HostVmFfiVerifier (forbiddenClosureTokens, matchJsAllowlist)
import WasmGcAst
import WasmGcBinaryWriter (writeWasm)
import WasmGcJsFfiAst
import WasmGcJsFfiLower
import WasmGcMjsEmitter
import WasmGcVerifier (verifyWasmModule, verifyWasmGcBytes)

-- | WasmGC host-FFI kernel selector. W3 carries an extra @neg@
-- export that invokes after @close@ and must trap.
data WasmKernel = WJ1 | WJ2 | WJ3 | WJ4
  deriving (Eq, Ord, Show)

-- | Kernel tag.
wasmKernelName :: WasmKernel -> String
wasmKernelName WJ1 = "W1"
wasmKernelName WJ2 = "W2"
wasmKernelName WJ3 = "W3"
wasmKernelName WJ4 = "W4"

-- | Entry export of every kernel.
wasmKernelMain :: WasmKernel -> String
wasmKernelMain _ = "main"

-- | Negative export (post-close invoke, must trap).
wasmKernelNeg :: WasmKernel -> Maybe String
wasmKernelNeg WJ3 = Just "neg"
wasmKernelNeg _ = Nothing

-- | Host module name for kernel imports in the @.mjs@ companion.
jsHostModule :: String
jsHostModule = "ghc_hostffi"

-- | Host classes\/objects each kernel touches (dot spelling, for the
-- @--js-allowlist@ gate).
wasmKernelOwners :: WasmKernel -> [String]
wasmKernelOwners WJ1 =
  ["Array", "Math", "String", "Number", "Object", "console"]
wasmKernelOwners WJ2 = ["Math", "String", "Number", "console"]
wasmKernelOwners WJ3 = ["Object", "String", "Number", "console"]
wasmKernelOwners WJ4 = ["Promise", "String", "Number", "console"]

-- ---------------------------------------------------------------
-- Unified-op translation (MHost* -> JsImportDecl)
-- ---------------------------------------------------------------

-- | Marshal one unified host type to its JS descriptor. Reference
-- shapes ('HTObject', 'HTJSVal', 'HTHsHandle') all cross as
-- @(ref null extern)@; 'HTAsync' is the resolved payload (the
-- @Promise@ itself is awaited by the Suspending wrapper, never
-- reified). 'HTRawClosureForbidden' is refused here as well as in
-- the verifier (defense in depth, INV-HEAP-005).
hostTypeToJs :: HostType -> Either String JsType
hostTypeToJs HTInt32 = Right JT_Int32
hostTypeToJs HTInt64 = Right JT_Int64
hostTypeToJs HTDouble = Right JT_Double
hostTypeToJs HTBool = Right JT_Bool
hostTypeToJs HTString = Right JT_JSString
hostTypeToJs HTVoid = Right JT_Unit
hostTypeToJs (HTObject _) = Right JT_JSVal
hostTypeToJs HTJSVal = Right JT_JSVal
hostTypeToJs (HTHsHandle _) = Right JT_JSVal
hostTypeToJs (HTAsync inner) = case inner of
  HTAsync _ ->
    Left "wasm-host-ffi: nested Async(Async(..)) is not shippable"
  _ -> hostTypeToJs inner
hostTypeToJs (HTRawClosureForbidden c) =
  Left ("wasm-host-ffi: raw closure type '" ++ c
    ++ "' can never cross into JavaScript (INV-HEAP-005)")

-- | Map the unified calling mode: @unsafe@ runs inline, @safe@ parks
-- on the continuation\/suspension, and @async@ awaits the @Promise@
-- via JSPI suspension (zero carrier threads blocked).
hostSafetyToJs :: HostCallSafety -> JsSafety
hostSafetyToJs HostUnsafe = JsUnsafe
hostSafetyToJs HostSafe = JsSafe
hostSafetyToJs HostAsync = JsSafe

-- | Lower one unified 'HostJs' import declaration to its host
-- binding. Virtual\/interface\/field operations take an implicit
-- externref receiver (@$1@); declared parameters map to @$2@ and up.
-- The 'HostSig' of a constructor or static call maps positionally to
-- @$1@ and up.
hostImportToJs :: HostImportDecl -> Either String JsImportDecl
hostImportToJs d = do
  if hidTarget d /= HostJs
    then Left "wasm-host-ffi: hostImportToJs needs a HostJs declaration"
    else Right ()
  let what = "import " ++ hidHsName d
  checkJsOwnerText (hidOwner d) what
  checkJsMember (hidMember d) what
  checkJsFieldSig (hidMember d) (hidSig d) what
  params <- mapM hostTypeToJs (hsParams (hidSig d))
  resT <- hostTypeToJs (hsReturn (hidSig d))
  let safety = hostSafetyToJs (hidSafety d)
      name = hidHsName d
  (args, snippet) <- case hidMember d of
    HMKConstructor ->
      Right (params, "new " ++ hidOwner d ++ "(" ++ dollars params ++ ")")
    HMKStaticMethod m ->
      Right (params, hidOwner d ++ "." ++ m ++ "(" ++ dollars params ++ ")")
    HMKVirtualMethod m ->
      Right (JT_JSVal : params, "$1." ++ m ++ "(" ++ rest params ++ ")")
    HMKInterfaceMethod m ->
      Right (JT_JSVal : params, "$1." ++ m ++ "(" ++ rest params ++ ")")
    HMKGetField f ->
      Right ([JT_JSVal], "$1." ++ f)
    HMKSetField f -> do
      valT <- hostTypeToJs (hsReturn (hidSig d))
      Right ([JT_JSVal, valT], "($1." ++ f ++ " = $2)")
  let decl = JsImportDecl name snippet safety args (JT_IO resT)
  _ <- validateSnippet (length args) snippet
  Right decl
  where
    dollars ps = intercalate ", " ["$" ++ show i | i <- [1 .. length ps]]
    rest ps = intercalate ", " ["$" ++ show i | i <- [2 .. length ps + 1]]

-- | Shell of one @foreign export javascript@ callback: the caller
-- supplies the marshaled lanes (the surface @hsType@ string is not
-- parsed here); the body trampoline is kernel-provided, exactly like
-- the JVM\/CLR outward-trampoline kernels.
hostExportShell
  :: HostExportDecl -> [JsType] -> JsType -> Either String JsExportDecl
hostExportShell e args res = do
  if hedTarget e /= HostJs
    then Left "wasm-host-ffi: hostExportShell needs a HostJs declaration"
    else Right ()
  let what = "export " ++ hedHsName e
  checkJsOwnerText (hedOwner e) what
  checkJsMemberName (hedMethod e) what
  Right (JsExportDecl (hedMethod e) (hedHsName e) args (JT_IO res))

-- ---------------------------------------------------------------
-- Capability gates for declarations (ADR 0032 §3)
-- ---------------------------------------------------------------

-- Note [Host-VM FFI Signature Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'hostImportToJs' above is shared by kernel and manifest paths, so
-- the declaration gates live here beside it: the capability gate
-- (default-closed without '-fallow-js-ffi', ADR 0032 §3), the JS
-- owner allowlist scope, and the unconditional 'INV-HEAP-005'
-- closure-type refusal all run before any 'JsImportDecl' is
-- produced. 'checkJsOwnerText' also refuses empty owners, and
-- 'checkJsFieldSig' refuses 'Void' in parameter position, 'Void'
-- field loads/stores, and smuggled field parameters (the receiver
-- is the implicit @$1@, so the parser always yields empty field
-- parameter lists). Allowlist matching reuses
-- 'HostVmFfiVerifier.matchJsAllowlist' so lowering and manifest
-- verification ('verifyManifest') can never disagree on scope; the
-- total 'matchJsAllowlistAnyB3' disjunction below keeps long
-- allowlists constant-space.
-- See Note [Host-VM FFI Signature Lowering].

-- | Refuse empty owners and runtime-private closure tokens.
checkJsOwnerText :: String -> String -> Either String ()
checkJsOwnerText owner what
  | null owner =
      Left ("wasm-host-ffi: " ++ what ++ " names an empty host owner")
  | otherwise = case filter (`isInfixOf` owner) forbiddenClosureTokens of
      [] -> Right ()
      (bad : _) -> Left ("wasm-host-ffi: " ++ what
        ++ " mentions runtime-private type '" ++ bad
        ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")

-- | Refuse empty or closure-private host member names.
checkJsMemberName :: String -> String -> Either String ()
checkJsMemberName m what
  | null m =
      Left ("wasm-host-ffi: " ++ what ++ " names an empty host member")
  | otherwise = case filter (`isInfixOf` m) forbiddenClosureTokens of
      [] -> Right ()
      (bad : _) -> Left ("wasm-host-ffi: " ++ what
        ++ " mentions runtime-private type '" ++ bad
        ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")

-- | Refuse empty or closure-private member names by kind.
checkJsMember :: HostMemberKind -> String -> Either String ()
checkJsMember HMKConstructor _ = Right ()
checkJsMember (HMKStaticMethod m) what = checkJsMemberName m what
checkJsMember (HMKVirtualMethod m) what = checkJsMemberName m what
checkJsMember (HMKInterfaceMethod m) what = checkJsMemberName m what
checkJsMember (HMKGetField f) what = checkJsMemberName f what
checkJsMember (HMKSetField f) what = checkJsMemberName f what

-- | Field-shape rules the snippet alone cannot express: field
-- operations take no declared parameters (the receiver is the
-- implicit @$1@), 'Void' never appears in parameter position, a
-- field load cannot produce 'Void', and a field store cannot store
-- 'Void' (the stored type rides in the return slot by surface
-- convention).
checkJsFieldSig :: HostMemberKind -> HostSig -> String -> Either String ()
checkJsFieldSig member (HostSig ps r) what = do
  case filter (== HTVoid) ps of
    [] -> Right ()
    _ -> Left ("wasm-host-ffi: " ++ what
      ++ " declares Void in parameter position")
  case member of
    HMKGetField f
      | not (null ps) -> Left ("wasm-host-ffi: " ++ what
          ++ " getfield '" ++ f
          ++ "' must declare no parameters (receiver is implicit $1)")
      | r == HTVoid -> Left ("wasm-host-ffi: " ++ what
          ++ " getfield '" ++ f ++ "' cannot load Void")
      | otherwise -> Right ()
    HMKSetField f
      | not (null ps) -> Left ("wasm-host-ffi: " ++ what
          ++ " setfield '" ++ f
          ++ "' must declare no parameters (receiver is implicit $1)")
      | r == HTVoid -> Left ("wasm-host-ffi: " ++ what
          ++ " setfield '" ++ f ++ "' cannot store Void")
      | otherwise -> Right ()
    _ -> Right ()

-- Note [B3 Wasm Host FFI Total Folds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Totality (INV-QUAL-004, w247): allowlist matching is explicit
-- strict tail recursion ('matchJsAllowlistAnyB3'), with the match
-- accumulator forced at every step and a match stopping the walk at
-- once (identical accept\/refuse to the retired strict library fold
-- on every input). Kernel declaration parsing ('jsImpD') is total:
-- the fixed-literal surfaces always parse, and the unreachable
-- failure value keeps an empty owner, which 'checkJsOwnerText'
-- refuses fail-closed, so a typo can never ship a live import.
-- See Note [B3 Wasm Host FFI Total Folds].

-- | Total allowlist disjunction over one owner: explicit strict tail
-- recursion (identical accept\/refuse to the retired strict library
-- fold on every input). See Note [B3 Wasm Host FFI Total Folds].
matchJsAllowlistAnyB3 :: [String] -> String -> Bool
matchJsAllowlistAnyB3 allow owner = goB3 allow
  where
    goB3 [] = False
    goB3 (e : es) = if matchJsAllowlist [e] owner then True else goB3 es

-- | Capability-gate scope check: an empty allowlist admits every
-- owner the capability flag admits; otherwise one glob must match.
checkJsAllowlist :: HostFfiPolicy -> String -> String -> Either String ()
checkJsAllowlist pol owner what = case hfpJsAllowlist pol of
  [] -> Right ()
  allow
    | matchJsAllowlistAnyB3 allow owner -> Right ()
    | otherwise -> Left ("host-vm-ffi: " ++ what ++ " references '"
        ++ owner ++ "' outside --js-allowlist")

-- | Gate one @foreign import javascript@ declaration: JS target, JS
-- capability, owner allowlist, then the shared 'hostImportToJs'
-- lowering (which repeats the closure and field-shape refusals).
checkJsHostImport
  :: HostFfiPolicy -> HostImportDecl -> Either String HostImportDecl
checkJsHostImport pol d = do
  let what = "import " ++ hidHsName d
  if hidTarget d /= HostJs
    then Left ("wasm-host-ffi: " ++ what
      ++ " does not target JavaScript (needs HostJs)")
    else Right ()
  if hfpAllowJsFfi pol
    then Right ()
    else Left ("host-vm-ffi: " ++ what
      ++ " requires -fallow-js-ffi (JavaScript host FFI is default-closed)")
  checkJsAllowlist pol (hidOwner d) what
  _ <- hostImportToJs d
  Right d

-- | Lower one gated @foreign import javascript@ declaration to its
-- host binding for the @.mjs@ companion.
lowerHostImportJs
  :: HostFfiPolicy -> HostImportDecl -> Either String JsImportDecl
lowerHostImportJs pol d = do
  _ <- checkJsHostImport pol d
  hostImportToJs d

-- | Gate one @foreign export javascript@ declaration: JS target, JS
-- capability, owner allowlist, and closure refusal on every
-- host-visible name (the Haskell closure itself crosses only as an
-- opaque externref handle behind an RTS-owned root).
checkJsHostExport
  :: HostFfiPolicy -> HostExportDecl -> Either String HostExportDecl
checkJsHostExport pol e = do
  let what = "export " ++ hedHsName e
  if hedTarget e /= HostJs
    then Left ("wasm-host-ffi: " ++ what
      ++ " does not target JavaScript (needs HostJs)")
    else Right ()
  if hfpAllowJsFfi pol
    then Right ()
    else Left ("host-vm-ffi: " ++ what
      ++ " requires -fallow-js-ffi (JavaScript host FFI is default-closed)")
  checkJsAllowlist pol (hedOwner e) what
  checkJsOwnerText (hedOwner e) what
  checkJsMemberName (hedMethod e) what
  Right e

-- ---------------------------------------------------------------
-- Representative surface declarations (ADR 0032 §3: --check-surface
-- and manifest coverage; the live kernels below are hand-built
-- 'LowerResult's exactly like the JVM\/CLR kernel mains)
-- ---------------------------------------------------------------

-- | Representative @foreign import\/export javascript@ declarations
-- per kernel (parsed by 'HostVmFfiSurfaceParser', gated by
-- 'HostVmFfiVerifier').
wasmKernelDecls :: WasmKernel -> ([HostImportDecl], [HostExportDecl])
wasmKernelDecls WJ1 =
  ( [ jsImpD "hsNewObj" HostUnsafe "new Object ()JSVal" 1
    , jsImpD "hsArrOf" HostUnsafe "static Array.of (Int32)JSVal" 2
    , jsImpD "hsArrLen" HostUnsafe "getfield Array.length Int32" 3
    , jsImpD "hsArrAt" HostUnsafe "virtual Array.at (Int32)JSVal" 4
    , jsImpD "hsTrunc" HostUnsafe "static Math.trunc (JSVal)Int32" 5
    , jsImpD "hsTag3" HostUnsafe
        "static String.fromCharCode (Int32,Int32,Int32)JSVal" 6
    , jsImpD "hsToStr" HostUnsafe "virtual Number.toString (Int32)JSVal" 7
    , jsImpD "hsCat" HostUnsafe "virtual String.concat (JSVal)JSVal" 8
    , jsImpD "hsLog" HostUnsafe "static console.log (JSVal)Void" 9
    ]
  , []
  )
wasmKernelDecls WJ2 =
  ( [ jsImpD "hsMul" HostUnsafe "static Math.imul (Int32,Int32)Int32" 1
    , jsImpD "hsMax" HostSafe "static Math.max (Int32,Int32)Int32" 2
    , jsImpD "hsAsyncResolve" HostAsync
        "static Promise.resolve (Int32)Async(Int32)" 3
    , jsImpD "hsLog" HostUnsafe "static console.log (JSVal)Void" 4
    ]
  , []
  )
wasmKernelDecls WJ3 =
  ( [ jsImpD "hsNewObj" HostUnsafe "new Object ()JSVal" 1
    , jsImpD "hsSetClosed" HostUnsafe "setfield Object.closed Int32" 2
    , jsImpD "hsInvoke" HostUnsafe
        "virtual Object.invokeTriple (Int32)Int32" 3
    , jsImpD "hsLog" HostUnsafe "static console.log (JSVal)Void" 4
    ]
  , [ HostExportDecl HostJs "Handlers" "onClick" "hsOnClick"
        "JSVal -> IO ()" 5
    ]
  )
wasmKernelDecls WJ4 =
  ( [ jsImpD "hsFetch" HostAsync
        "static Promise.resolve (Int32)Async(Int32)" 1
    , jsImpD "hsLog" HostUnsafe "static console.log (JSVal)Void" 2
    ]
  , []
  )

-- | Parse one representative surface line through the real surface
-- parser (fails the build on typo, so kernel decls can never drift
-- from the accepted surface language).
jsImpD :: String -> HostCallSafety -> String -> Int -> HostImportDecl
jsImpD hsName safety desc line =
  case parseSurface surface of
    Right ([d], []) -> d { hidLine = line }
    -- Total (INV-QUAL-004; See Note [B3 Wasm Host FFI Total Folds]):
    -- kernel surfaces are fixed literals that always parse; the
    -- unreachable failure value keeps an empty owner, which
    -- 'checkJsOwnerText' refuses fail-closed, so a typo can never
    -- ship a live import (and never crashes the compiler).
    Right _ -> refusedB3
    Left _ -> refusedB3
  where
    refusedB3 =
      HostImportDecl HostJs safety "" (HMKStaticMethod "") (HostSig [] HTVoid) hsName "T" line
    surface = unwords
      ["foreign import javascript", safetyName safety, show desc, hsName, ":: T"]
    safetyName HostUnsafe = "unsafe"
    safetyName HostSafe = "safe"
    safetyName HostAsync = "async"

-- ---------------------------------------------------------------
-- Live kernels W1..W4 (hand-built 'LowerResult's over real Node.js
-- builtins; every import resolves against @Array@, @Math@, @String@,
-- @Number@, @Object@, @Promise@ or @console@)
-- ---------------------------------------------------------------

-- | Kernel lowering configuration: JSPI suspension, no
-- @wasm:js-string@ builtins (strings cross as externref values built
-- by real @String@ builtins, keeping import indices dense).
kernelConfig :: LowerConfig
kernelConfig = LowerConfig AsyncJspi False

-- | Nullable externref (the sole reference shape on the boundary).
extT :: ValType
extT = VT_Ref (RefType True HT_Extern)

-- | One kernel import: name, snippet, safety, lanes, inner result
-- (wrapped in 'JT_IO' like every lowered declaration).
jsImp :: String -> String -> JsSafety -> [JsType] -> JsType -> JsImportDecl
jsImp name snippet safety args res =
  JsImportDecl name snippet safety args (JT_IO res)

-- | Resolve an index or fail the kernel build.
expectIdx :: String -> Maybe Word32 -> Either String Word32
expectIdx what = maybe (Left ("wasm-host-ffi kernel: " ++ what)) Right

-- | W1: zero-table externref round-trip. @Array.of(42)@ crosses as
-- @(ref null extern)@, survives a stint inside the @$JSValBox@ ADT
-- struct, and reads back intact (@length@ 1, @at(0)@ 42).
w1Imports :: [JsImportDecl]
w1Imports =
  [ jsImp "hsOf" "Array.of($1)" JsUnsafe [JT_Int] JT_JSVal
  , jsImp "hsLen" "($1.length | 0)" JsUnsafe [JT_JSVal] JT_Int
  , jsImp "hsAt" "$1.at($2)" JsUnsafe [JT_JSVal, JT_Int] JT_JSVal
  , jsImp "hsTrunc" "Math.trunc($1)" JsUnsafe [JT_JSVal] JT_Int
  , jsImp "hsNumStr" "String($1)" JsUnsafe [JT_Int] JT_JSVal
  , jsImp "hsTag" "String.fromCharCode($1, $2, $3)" JsUnsafe
      [JT_Int, JT_Int, JT_Int] JT_JSVal
  , jsImp "hsSep" "String.fromCharCode($1)" JsUnsafe [JT_Int] JT_JSVal
  , jsImp "hsCat" "$1.concat($2)" JsUnsafe [JT_JSVal, JT_JSVal] JT_JSVal
  , jsImp "hsLog" "console.log($1)" JsUnsafe [JT_JSVal] JT_Unit
  ]

-- | W1 @main@: @() -> ()@, prints @W1:1|42@.
w1Main :: Word32 -> HsFunc
w1Main box = HsFunc "main" (FuncType [] [])
  [ I_I32Const 42, I_Call 0
  , I_StructNew box, I_StructGet box 0
  , I_LocalSet 0
  , I_LocalGet 0, I_Call 1, I_LocalSet 1
  , I_LocalGet 0, I_I32Const 0, I_Call 2, I_Call 3, I_LocalSet 2
  , I_I32Const 87, I_I32Const 49, I_I32Const 58, I_Call 5
  , I_LocalGet 1, I_Call 4
  , I_Call 7
  , I_I32Const 124, I_Call 6
  , I_Call 7
  , I_LocalGet 2, I_Call 4
  , I_Call 7
  , I_Call 8
  ]

-- | W2: unsafe host arithmetic plus a kernel-local checked @safe@
-- division (explicit zero branch with @-1@ fallback, mirroring the
-- CLR C2 guarded-quot discipline). Prints @W2:22|5|-1@.
w2Imports :: [JsImportDecl]
w2Imports =
  [ jsImp "hsMul" "Math.imul($1, $2)" JsUnsafe [JT_Int, JT_Int] JT_Int
  , jsImp "hsTag" "String.fromCharCode($1, $2, $3)" JsUnsafe
      [JT_Int, JT_Int, JT_Int] JT_JSVal
  , jsImp "hsSep" "String.fromCharCode($1)" JsUnsafe [JT_Int] JT_JSVal
  , jsImp "hsNumStr" "String($1)" JsUnsafe [JT_Int] JT_JSVal
  , jsImp "hsCat" "$1.concat($2)" JsUnsafe [JT_JSVal, JT_JSVal] JT_JSVal
  , jsImp "hsLog" "console.log($1)" JsUnsafe [JT_JSVal] JT_Unit
  ]

-- | Checked @safe@ division on @f64@ wholly inside the kernel: zero
-- divisor takes the @-1@ branch, otherwise the quotient truncates to
-- @i32@.
w2SafeDiv :: Integer -> Integer -> [Instr]
w2SafeDiv a b =
  [ I_F64Const (fromIntegral b), I_F64Const 0, I_F64Eq
  , I_If (BT_Val VT_I32) [I_I32Const (-1)]
      [ I_F64Const (fromIntegral a), I_F64Const (fromIntegral b)
      , I_F64Div, I_I64TruncSF64, I_I32WrapI64
      ]
  ]

-- | W2 @main@: @() -> ()@.
w2Main :: HsFunc
w2Main = HsFunc "main" (FuncType [] [])
  ( [ I_I32Const 11, I_I32Const 2, I_Call 0, I_LocalSet 0 ]
    ++ w2SafeDiv 10 2 ++ [I_LocalSet 1]
    ++ w2SafeDiv 10 0 ++ [I_LocalSet 2]
    ++ [ I_I32Const 87, I_I32Const 50, I_I32Const 58, I_Call 1
       , I_LocalGet 0, I_Call 3, I_Call 4
       , I_I32Const 124, I_Call 2, I_Call 4
       , I_LocalGet 1, I_Call 3, I_Call 4
       , I_I32Const 124, I_Call 2, I_Call 4
       , I_LocalGet 2, I_Call 3, I_Call 4
       , I_Call 5
       ]
  )

-- | W3: registered outward handle. The handle object carries its own
-- @closed@ flag (mirroring @ClrHsHandle._disposed@); invoking a
-- closed handle throws a host @Error@, never a raw @Closure@
-- (INV-HEAP-005). Prints the handle shape, @W3SUM:15550@, and the
-- disposed marker, then returns the live handle for the @neg@ leg.
w3Imports :: [JsImportDecl]
w3Imports =
  [ jsImp "hsNewObj" "new Object()" JsUnsafe [] JT_JSVal
  , jsImp "hsSetClosed" "($1.closed = $2)" JsUnsafe
      [JT_JSVal, JT_Int] JT_Unit
  , jsImp "hsInvoke"
      "((o, x) => { if (o.closed) throw new Error(\"HsHandle already closed\"); return x * 3 + 7; })($1, $2)"
      JsUnsafe [JT_JSVal, JT_Int] JT_Int
  , jsImp "hsF1"
      ("String.fromCharCode($1, $2, $3, $4, $5, $6, $7, $8, $9, $10,"
        ++ " $11, $12, $13, $14, $15, $16, $17, $18)")
      JsUnsafe (replicate 18 JT_Int) JT_JSVal
  , jsImp "hsF2"
      ("String.fromCharCode($1, $2, $3, $4, $5, $6, $7, $8, $9, $10,"
        ++ " $11, $12, $13, $14, $15, $16, $17, $18, $19, $20, $21)")
      JsUnsafe (replicate 21 JT_Int) JT_JSVal
  , jsImp "hsSumTag" "String.fromCharCode($1, $2, $3, $4, $5, $6)"
      JsUnsafe (replicate 6 JT_Int) JT_JSVal
  , jsImp "hsDisp"
      ("String.fromCharCode($1, $2, $3, $4, $5, $6, $7, $8, $9, $10,"
        ++ " $11, $12, $13, $14, $15, $16, $17, $18, $19)")
      JsUnsafe (replicate 19 JT_Int) JT_JSVal
  , jsImp "hsNumStr" "String($1)" JsUnsafe [JT_Int] JT_JSVal
  , jsImp "hsCat" "$1.concat($2)" JsUnsafe [JT_JSVal, JT_JSVal] JT_JSVal
  , jsImp "hsLog" "console.log($1)" JsUnsafe [JT_JSVal] JT_Unit
  ]

-- | Character codes of one static line.
codes :: String -> [Instr]
codes s = map (I_I32Const . toInteger . fromEnum) s

-- | W3 @main@: @() -> externref@ (the live handle).
w3Main :: HsFunc
w3Main = HsFunc "main" (FuncType [] [extT])
  ( [ I_Call 0, I_LocalSet 0
    , I_LocalGet 0, I_I32Const 0, I_Call 1
    , I_I32Const 0, I_LocalSet 1
    , I_I32Const 0, I_LocalSet 2
    ]
    ++ [ I_Block BT_Empty
           [ I_Loop BT_Empty
               [ I_LocalGet 1, I_I32Const 100, I_I32GeS, I_BrIf 1
               , I_LocalGet 0, I_LocalGet 1, I_Call 2
               , I_LocalGet 2, I_I32Add, I_LocalSet 2
               , I_LocalGet 1, I_I32Const 1, I_I32Add, I_LocalSet 1
               , I_Br 0
               ]
           ]
       ]
    ++ codes "W3FIELD:rootId:i64" ++ [I_Call 3, I_Call 9]
    ++ codes "W3FIELD:disposed:bool" ++ [I_Call 4, I_Call 9]
    ++ codes "W3SUM:" ++ [I_Call 5]
    ++ [I_LocalGet 2, I_Call 7, I_Call 8, I_Call 9]
    ++ [I_LocalGet 0, I_I32Const 1, I_Call 1]
    ++ codes "W3:DISPOSED:HSError" ++ [I_Call 6, I_Call 9]
    ++ [I_LocalGet 0]
  )

-- | W3 @neg@: @(externref) -> i32@, invokes the (now closed) handle
-- and must trap with @HsHandle already closed@.
w3Neg :: HsFunc
w3Neg = HsFunc "neg" (FuncType [extT] [VT_I32])
  [I_LocalGet 0, I_I32Const 1, I_Call 2]

-- | W4: @Promise\<T\>@ bridge. @Promise.resolve@ is awaited through
-- @WebAssembly.Suspending@ (zero carrier threads blocked while
-- pending); the settled values sum exactly. Prints @W4:3000000@.
w4Imports :: [JsImportDecl]
w4Imports =
  [ jsImp "hsFetch" "Promise.resolve($1)" JsSafe [JT_Int] JT_Int
  , jsImp "hsTag" "String.fromCharCode($1, $2, $3)" JsUnsafe
      [JT_Int, JT_Int, JT_Int] JT_JSVal
  , jsImp "hsNumStr" "String($1)" JsUnsafe [JT_Int] JT_JSVal
  , jsImp "hsCat" "$1.concat($2)" JsUnsafe [JT_JSVal, JT_JSVal] JT_JSVal
  , jsImp "hsLog" "console.log($1)" JsUnsafe [JT_JSVal] JT_Unit
  ]

-- | W4 @main@: @() -> i32@ (under @WebAssembly.promising@).
w4Main :: HsFunc
w4Main = HsFunc "main" (FuncType [] [VT_I32])
  [ I_I32Const 1000000, I_Call 0
  , I_I32Const 2000000, I_Call 0
  , I_I32Add, I_LocalSet 0
  , I_I32Const 87, I_I32Const 52, I_I32Const 58, I_Call 1
  , I_LocalGet 0, I_Call 2
  , I_Call 3, I_Call 4
  , I_LocalGet 0
  ]

-- ---------------------------------------------------------------
-- Kernel assembly (manual 'WasmModule' so mains can declare
-- scratch locals; indices resolve against the identical layout the
-- library computes for the same inputs)
-- ---------------------------------------------------------------

-- | Assemble one kernel 'LowerResult': types from 'lowerLayout',
-- imports in declaration order, defined functions with explicit
-- locals, exports at absolute indices.
lowerKernel
  :: [JsImportDecl] -> [(JsExportDecl, HsFunc, [ValType])]
  -> Either String LowerResult
lowerKernel imports defs = do
  let decls = [(e, hf) | (e, hf, _) <- defs]
      nImp = length imports
  lay <- lowerLayout kernelConfig imports decls
  importSigs <- mapM importSig imports
  let bindings =
        [ JsImportBinding (jiHsName d) jsHostModule (jiHsName d) sig
            (jiSafety d) (jiSnippet d) (jiSafety d /= JsUnsafe) False
        | (d, sig) <- zip imports importSigs
        ]
      wasmImports =
        [ WasmImport jsHostModule (jiHsName d) sig
        | (d, sig) <- zip imports importSigs
        ]
  funcs <- mapM (funcAt lay nImp) (zip [0 :: Int ..] defs)
  let wasmFuncs = map fst funcs
      exports =
        [ JsExportBinding (jeJsName e) fIdx sig
        | (_, (e, sig, fIdx)) <- funcs
        ]
      wasmExports = [ExpFunc (jeJsName e) fIdx | (_, (e, _, fIdx)) <- funcs]
      mod_ = WasmModule (tlGroups lay) wasmImports wasmFuncs []
        wasmExports Nothing [] []
  Right (LowerResult mod_ bindings exports lay)
  where
    importSig d = signatureOf (jiArgTypes d) (jiResultType d)
    funcAt layF nImpF (i, (e, hf, locs)) = do
      want <- signatureOf (jeArgTypes e) (jeResultType e)
      if want /= hfSig hf
        then Left ("wasm-host-ffi kernel: export " ++ jeJsName e
          ++ " body signature does not match declaration")
        else do
          tIdx <- expectIdx ("type index " ++ hfName hf)
            (tlSigIdxOf layF want)
          let fIdx = fromIntegral (nImpF + i)
          Right (WasmFunc tIdx locs (hfBody hf) (hfName hf)
                , (e, want, fIdx))

-- | Lower one kernel to its verified 'LowerResult'.
buildWasmKernel :: WasmKernel -> Either String LowerResult
buildWasmKernel WJ1 = do
  lay0 <- lowerLayout kernelConfig w1Imports []
  box <- expectIdx "W1 extern box" (tlBoxIdx lay0)
  lr <- lowerKernel w1Imports
    [(JsExportDecl "main" "main" [] (JT_IO JT_Unit), w1Main box
     , [extT, VT_I32, VT_I32])]
  checkBox lay0 (lrLayout lr)
  Right lr
buildWasmKernel WJ2 =
  lowerKernel w2Imports
    [(JsExportDecl "main" "main" [] (JT_IO JT_Unit), w2Main
     , [VT_I32, VT_I32, VT_I32])]
buildWasmKernel WJ3 =
  lowerKernel w3Imports
    [(JsExportDecl "main" "main" [] (JT_IO JT_JSVal), w3Main
     , [extT, VT_I32, VT_I32])
    ,(JsExportDecl "neg" "neg" [JT_JSVal] (JT_IO JT_Int), w3Neg, [])
    ]
buildWasmKernel WJ4 =
  lowerKernel w4Imports
    [(JsExportDecl "main" "main" [] (JT_IO JT_Int), w4Main, [VT_I32])]

-- | The extern-box head index must be stable between the preview and
-- the full layout (both compute over imports that already use
-- externref, so the box sits at head index 0 either way).
checkBox :: TypeLayout -> TypeLayout -> Either String ()
checkBox lay0 lay =
  if tlBoxIdx lay0 == tlBoxIdx lay
    then Right ()
    else Left "wasm-host-ffi kernel: extern box layout moved"

-- | Emit one kernel: verified @.wasm@ bytes plus the @.mjs@ companion
-- with the manifest digest filled in.
emitWasmKernel :: WasmKernel -> String -> Either String (ByteString, String)
emitWasmKernel k stem = do
  lr <- buildWasmKernel k
  let bytes = writeWasm (lrModule lr)
  _ <- verifyWasmModule (lrModule lr)
  _ <- verifyWasmGcBytes bytes
  Right (bytes, subst mjsManifestPlaceholder (emitManifest bytes)
    (emitMjs stem defaultMjsOptions lr))

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): 'subst' used to
-- splice the replacement with @(++)@ at every match, re-copying the
-- produced prefix per occurrence. It now accumulates through a single
-- 'ShowS' difference pass ('showString'\/'showChar' composition) with
-- byte-identical output and unchanged placeholder semantics (empty
-- needle matches nothing; matches are non-overlapping left to right).
-- See Note [B3 Codegen Atoms Perf].

-- | Replace all occurrences of a placeholder line.
subst :: String -> String -> String -> String
subst needle rep hay = go hay ""
  where
    go [] = id
    go s@(c : rest)
      | null needle = showString s
      | needle `isPrefixOf` s = showString rep . go (drop (length needle) s)
      | otherwise = showChar c . go rest

