{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | WASI paired-CLI driver synthesis for the WasmGC backend.
--
-- Canonical benchmark drivers (@main = runBenchmark name prepare@)
-- reach this backend as ordinary linked MSTG: the pure kernel
-- closures lower through the genuine 'MstgToWasmGc.compileModule'
-- pipeline, while the 'BenchmarkHarness'
-- IO surface (@getArgs@, @hPutStr@, clocks, sidecar files) has no
-- GC-pure lowering. This module closes that gap without hand-coded
-- benchmark kernels (INV-TEST-004):
--
-- * 'analyzePairedDriver' reads the linked 'MstgModule' and proves it
--   is a harness driver: @main@ reaches a
--   @BenchmarkHarness.runBenchmark*@ application (through
--   void-threading wrappers and @runMainIO1@, See Note [WASI
--   paired-CLI entry shapes]) over a benchmark name and a @prepare@
--   closure. @prepare@ takes the harness parameters and returns the
--   per-seed region, which is outlined to a top-level kernel closure
--   over unboxed integers (parameters plus seed). Parameter
--   extraction matches the harness contract only
--   ('BenchmarkHarness.parseParam' direct or worker, the
--   @maybe-read-lookup-pExtra@ shape with literal defaults, the
--   identity-readback shape for string parameters, and the
--   fused boolean variant test); the region must be a pure integer
--   computation ending in a @Solo#@ return, with variant selectors
--   statically resolved to their defaults. Anything else -- real
--   setup effects, dynamic selectors, harness @IO@ leaking into the
--   region -- refuses with @refuse-wasmgc:@ and the caller falls
--   back to the worker-entry leg or an honest gap. No benchmark
--   name, worker spelling, or kernel constant is matched anywhere:
--   the analysis is over MSTG shapes, so any future program with the
--   same shape pairs too.
-- * 'synthesizeWasiCli' links the really-compiled kernel 'WasmModule'
--   with the seven @wasi_snapshot_preview1@ imports it names
--   (@args_sizes_get@, @args_get@, @environ_sizes_get@,
--   @environ_get@, @fd_write@, @clock_time_get@, @proc_exit@), one
--   fixed 2-page linear memory (See Note [WASI
--   linear-memory operators] in 'WasmGcAst'), and a synthesized
--   @_start@ that replicates the harness driver exactly: the same
--   @--warmup@\/@--iterations@\/@--seed@\/@--key=value@ argv grammar
--   (including pairwise @--flag value@ splitting and the same
--   defaults; a single leading @--@ separator passed through by
--   @wasmtime run@ is dropped, since native @getArgs@ never
--   contains it), the same @seedFor@ schedule, per-iteration
--   @clock_time_get@ timing around the kernel call only, the same
--   @mix@\/@maskResult@ checksum, byte-identical stdout
--   (@s r@ lines plus @checksum c@), and the same sidecar @sample@
--   lines on stderr (the runner parses target metrics from stderr so
--   @--metrics-out@ argv stays identical on both sides).
--
-- Integer parameters are parsed at runtime; known string
-- parameters (identity readback, See Note [WASI paired-CLI entry
-- shapes]) are accepted as @--key value@ flags only when the value
-- byte-equals the static default the kernel was specialized to.
-- Unknown @--key value@ extras keep the old discipline (a decimal
-- value is ignored, anything else exits nonzero with no stdout),
-- and a known string flag naming any other choice exits nonzero
-- with no stdout too: the kernel cannot silently diverge from
-- native, which runs the named variant. Every WASI
-- call checks its @errno@ and every write checks its byte count;
-- any failure exits nonzero with no stdout. Startup, rendering, and
-- sidecar IO stay outside the timed region exactly like the
-- harness.
module WasmGcWasiDriver
  ( PairedSpec (..)
  , IntExpr (..)
  , DivModKind (..)
  , analyzePairedDriver
  , synthesizeWasiCli
  , wasiCliMemoryPages
  , wasiImportModule
  , wasiImportNames
  , orderedNubB3
  , addSigsB3
  , maxBmstgDoorBytes
  , checkBmstgDoorBytes
  , lowerBmstgBytes
  , lowerMstgModuleBytes
  ) where

import Data.Char (ord)
import Data.List (findIndex, isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32, Word8)

import qualified Data.ByteString as BS

import MstgAst
import MstgCodec (binaryMagic, roundTripBinaryBytes)
import MstgToWasmGc (compileModule)
import WasmGcAst
import WasmGcBinaryWriter (assignImportTypes, sectionSpansB278, writeWasmEither)
import WasmGcTailAndWasiAst (shiftFuncIndices)
import WasmGcVerifier (verifyWasmGcBytes)

-- ---------------------------------------------------------------------------
-- Note [WASI paired-CLI entry shapes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Post-MstgOpt harness drivers reach this analysis in one dissolved
-- shape, never the pre-opt source shape. The entry is a chain of
-- zero-width void closures (@:Main.main@ through @runMainIO1@ to the
-- @runBenchmark1@ worker application); @prepare@ takes @[params]@
-- or @[params, void]@; parameters hide behind @Params@-record cases
-- feeding @$wparseParam@ (unboxed worker), direct @parseParam@, or
-- @maybe-lookup-pExtra@; the per-seed computation is an unboxed
-- primop tree ending in a @Solo#@ return, with the worker call (if
-- any) inlined or dissolved into local loops. The analysis follows
-- exactly this shape:
--
-- * Entry: follow void-threading wrappers and @runMainIO1@ to the
--   @runBenchmark*@ application (prefix match: MstgOpt specializes
--   the entry). The name and @prepare@ arguments resolve as before.
-- * Parameters: one thunk per parameter. @parseParam@ (direct or
--   worker over the last @Params@ field, the @pExtra@ list) is the
--   harness API itself, hence exact. @maybe def read (lookup key
--   pExtra)@ is accepted as @parseParam@-equivalent: @lookup@ is the
--   same linear search, the missing-key arm is the same literal
--   default, and @read@ agrees with @parseDec@ on every decimal the
--   runner emits (optional @-@, ASCII digits, wrapping arithmetic);
--   only the @ReadP@ machinery modules may head the @Just@-arm.
--   Non-decimal overrides fail closed at runtime: the synthesized
--   parser exits 1 while native dies, so the pairing check (exact
--   stdout equality on both sides) can never pair them. The same
--   argument covers the fused @maybe-eqString@ boolean test, which
--   is decided for the missing-key arm. The identity (@id@)
--   readback for string parameters resolves the missing-key default
--   statically (the region case takes that arm) and additionally
--   records the @(key, default)@ choice in the spec: the
--   synthesized walk accepts that @--key@ flag only when the
--   runtime value byte-equals the recorded default, exiting 1
--   otherwise, so a non-default variant selection fails closed
--   instead of running the default-specialized kernel. A @Just@-arm
--   mentioning a key that is also an integer parameter refuses: the
--   static choice would be wrong even for default argv. Post-opt arithmetic over
--   unboxed integers reaches the temporaries case-dissolved
--   (@case op# args of cb -> body@ over the 'IntExpr' language,
--   including reboxing through the 'isIntBoxCon' family); the case
--   binder carries the computed value. Anything outside that
--   language -- dynamic comparisons, optimizer-lifted defaults that
--   no longer reduce to a literal -- refuses exactly as before.
-- * Region: the seed lambda body is outlined to a fresh top-level
--   kernel (@wasiOutlinedKernel@) over the unboxed integers the
--   unboxing cases bind (parameters, then seed). Unboxing cases
--   over known values become binders, over the boxed-integer
--   family ('isIntBoxCon': @I#@ and @I64#@ share the @i64@ lane);
--   variant selectors over known strings\/booleans take their arm;
--   every other case branches transparently with binders unioned.
--   The terminal @Solo#@ return unwraps to the unboxed core, and
--   saturated calls, primops, literals, and saturated constructors
--   end regions whose value the kernel computes directly. Outlining
--   is pure float-out of a closed region: evaluation count and
--   strictness are unchanged (arguments are strict @i64@ values;
--   thunks are replicated exactly by the harness-equivalent
--   parser), and every free name must be an outlined binder, a
--   top-level value, or pure metadata -- harness code and void
--   tokens refuse. Freeness is scope-correct
--   ('freeVarsExprStrict', See Note [Scope-correct free variables]
--   in 'MstgAst'): nested closure parameters are bound, not free.
--   Any analysis imprecision can only miss a pair, never forge one:
--   the runner pairs byte-identical stdout on both seeds, and the
--   kernel still lowers through the genuine 'MstgToWasmGc' pipeline,
--   which refuses what it cannot compile.
-- ---------------------------------------------------------------------------

-- ---------------------------------------------------------------------------
-- Note [WASI paired-CLI driver]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The driver replicates 'BenchmarkHarness' observably: argv grammar
-- and defaults, 'seedFor', 'mix'\/'maskResult', decimal rendering,
-- stdout layout and sidecar sample layout. The kernel VALUES always
-- come from the really-compiled kernel function (linked from the
-- same canonical '.hs' through StgToMstg\/MstgOpt\/MstgToWasmGc);
-- only the harness glue (parse\/loop\/render\/time) is synthesized,
-- exactly like the CLR @Main(string[])@ entry synthesis. See Note
-- [WASI linear-memory operators] in 'WasmGcAst' for the memory
-- surface and See Note [WASI paired-CLI memory map] below for layout.
-- ---------------------------------------------------------------------------

-- | The WASI Preview 1 host module name.
wasiImportModule :: String
wasiImportModule = "wasi_snapshot_preview1"

-- | The seven WASI imports the synthesized @_start@ needs, in fixed
-- link order (indices 0..6). The @environ_*@ pair mirrors the
-- @args_*@ discipline: sizes first (bounded, fail closed past the
-- cap), then the bulk fill into fixed slots (See Note [WASI
-- paired-CLI memory map]).
wasiImportNames :: [String]
wasiImportNames =
  [ "args_sizes_get"
  , "args_get"
  , "environ_sizes_get"
  , "environ_get"
  , "fd_write"
  , "clock_time_get"
  , "proc_exit"
  ]

-- | Fixed linear-memory size of a synthesized CLI module, in pages.
wasiCliMemoryPages :: Word32
wasiCliMemoryPages = 2

-- ---------------------------------------------------------------------------
-- Note [WASI paired-CLI memory map]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One fixed 2-page (128 KiB) memory. All addresses are link-time
-- constants baked into the synthesized @_start@:
--
-- * @0x0000@ argc (i32), @0x0004@ argv buffer size (i32);
-- * @0x0008@ environ count (i32), @0x000C@ environ buffer size (i32);
-- * @0x0010@ argv pointer array (64 slots, 256 B);
-- * @0x0200@ argv string buffer (8 KiB);
-- * @0x3000@ split-token array (128 @(ptr,len)@ entries, 1 KiB);
-- * @0x3400@ environ pointer array (64 slots, 256 B);
-- * @0x3500@ environ string buffer (@2816@ B, bounded);
-- * @0x4000@ line buffer (256 B, one line at a time);
-- * @0x4100@ fd_write iov (8 B) plus nwritten cell (4 B);
-- * @0x4110@ clock_time_get result cell (8 B).
-- ---------------------------------------------------------------------------

memArgc, memBufSize, memEnvCount, memEnvBufSize :: Word32
memArgc = 0x0000
memBufSize = 0x0004
memEnvCount = 0x0008
memEnvBufSize = 0x000C

memArgv, memArgBuf, memTok, memEnvPtrs, memEnvBuf :: Word32
memArgv = 0x0010
memArgBuf = 0x0200
memTok = 0x3000
memEnvPtrs = 0x3400
memEnvBuf = 0x3500

memLine, memIov, memClock :: Word32
memLine = 0x4000
memIov = 0x4100
memClock = 0x4110

maxRawArgs, maxRawEnv, maxEnvBufBytes :: Word32
maxRawArgs = 64
maxRawEnv = 64
maxEnvBufBytes = memLine - memEnvBuf

maxTokens :: Word32
maxTokens = 128

fdStdout, fdStderr :: Word32
fdStdout = 1
fdStderr = 2

clockMonotonic :: Word32
clockMonotonic = 1

-- ---------------------------------------------------------------------------
-- Paired-driver specification (pure MSTG analysis output)
-- ---------------------------------------------------------------------------

-- | Integer division/modulo flavours. 'DMMod'/'DMDiv' are Haskell
-- @mod@/@div@ (Euclidean-adjusted for a positive divisor);
-- 'DMRem'/'DMQuot' are truncating @rem@/@quot@ (direct @i64@
-- operators, trapping on zero or @minBound \`quot\` (-1)@ like the
-- native primops).
data DivModKind
  = DMMod
  | DMDiv
  | DMRem
  | DMQuot
  deriving (Eq, Show)

-- | Pure integer argument expressions over harness parameters and
-- the per-iteration seed. The analysis ('analyzePairedDriver')
-- admits exactly this language; anything else refuses.
data IntExpr
  = IELit Integer
  | IEParam String
  | IESeed
  | IEAdd IntExpr IntExpr
  | IESub IntExpr IntExpr
  | IEMul IntExpr IntExpr
  | IEDivMod DivModKind IntExpr IntExpr
  | IENeg IntExpr
  deriving (Eq, Show)

-- | One paired-CLI driver: the benchmark name (sidecar header only),
-- the outlined per-seed kernel ('psKernelBind', appended to the
-- linked module before lowering) to call per seed, the harness
-- integer parameters (name plus literal default), the harness
-- string parameters (name plus the static default the kernel was
-- specialized to, validated byte-for-byte at runtime), and one
-- argument expression per kernel parameter. 'psKernel' names the
-- outlined closure; 'psKernelBind' carries it. See Note [WASI paired-CLI
-- entry shapes] for why the kernel is outlined from the seed region
-- instead of reusing a surviving top-level worker.
data PairedSpec = PairedSpec
  { psBench :: String
  , psKernel :: MstgIdent
  , psParams :: [(String, Integer)]
  , psStrParams :: [(String, String)]
  , psArgs :: [IntExpr]
  , psKernelBind :: MstgBind
  } deriving (Eq, Show)

-- | Fail closed with the mandated WasmGC refusal prefix.
refuseWasi :: String -> Either String a
refuseWasi reason = Left ("refuse-wasmgc: wasi-driver: " ++ reason)

-- ---------------------------------------------------------------------------
-- MSTG driver analysis
-- ---------------------------------------------------------------------------

-- | Analysis values: harness integer parameters, the per-iteration
-- seed, integer literals, resolved integer expressions, known
-- string literals (for statically-known selectors such as a
-- defaulted variant), statically-known booleans (for fused
-- variant tests), and opaque region-local values (kept verbatim in
-- the outlined kernel; never floated to an argument).
data Aval
  = AParam String
  | AParams
  | ASeed
  | ALit Integer
  | AExpr IntExpr
  | AStr String
  | ABool Bool
  | AOpaque
  deriving (Eq, Show)

-- Note [Floated region lets in WASI paired-CLI drivers]
--
-- MstgOpt floats seed-independent kernel code into @prepare@'s
-- @let@-block (integer arithmetic over parameters, list-range
-- construction, and extraction arms that continue into region
-- code instead of ending in a transparent rebox). Such binds are
-- not driver temporaries, but they are not driver-shape
-- violations either: their values flow into the per-seed region.
-- The analysis admits them as region lets -- kept verbatim and
-- carried into the outlined kernel (transitively, in dependency
-- order), with binder collection re-run over their definitions
-- so parameters they unbox become kernel lanes. Driver
-- temporaries keep their precise avals; anything the backend
-- cannot compile (external calls, harness or IO references)
-- still refuses, naming the exact missing piece (quarantine or
-- the lowering, fail closed). Admission is structural -- pure
-- non-driver shapes at validated extraction sites -- never
-- workload- or symbol-coupled.
data PrepBind = PrepBind
  (Maybe (String, Integer))
  (Maybe (String, String))
  Aval
  (Maybe (MstgBinder, MstgRhs))
  [(MstgBinder, IntExpr)]

-- | The outlined kernel identity: a driver-local ident that cannot
-- collide with producer binds (the producer never emits this
-- module\/name pair).
outlinedKernelIdent :: MstgIdent
outlinedKernelIdent =
  MstgIdent (Just "wasi") (Just "WasiDriver") "v" "wasiOutlinedKernel" Nothing Nothing

-- | Decode the producer's hex-encoded string bytes ('StgToMstg'
-- stores @MStringItem@ and @StringLit@ payloads as lowercase hex,
-- two characters per byte). Benchmark names, keys, and defaults
-- are ASCII, so byte-wise decoding is exact.
decodeHexBytes :: String -> Either String String
decodeHexBytes [] = Right []
decodeHexBytes (h1 : h2 : rest) = do
  b <- hexPair h1 h2
  (toEnum b :) <$> decodeHexBytes rest
decodeHexBytes [_] = refuseWasi "odd-length hex string"

-- | One hex byte (two characters) to its value.
hexPair :: Char -> Char -> Either String Int
hexPair a b = case (hexVal a, hexVal b) of
  (Just hi, Just lo) -> Right (hi * 16 + lo)
  _ -> refuseWasi "non-hex string payload"

-- | One hex digit to its value.
hexVal :: Char -> Maybe Int
hexVal c
  | c >= '0' && c <= '9' = Just (fromEnum c - fromEnum '0')
  | c >= 'a' && c <= 'f' = Just (fromEnum c - fromEnum 'a' + 10)
  | c >= 'A' && c <= 'F' = Just (fromEnum c - fromEnum 'A' + 10)
  | otherwise = Nothing

-- | Resolve a static string argument: a literal, a top-level
-- string item, or an @unpackCString#@ constant closure (with fuel
-- against alias cycles).
resolveString :: MstgModule -> MstgArg -> Either String String
resolveString _linked (MLitArg (StringLit s)) = decodeHexBytes s
resolveString linked (MVarArg v) = staticStringVar linked 64 v
resolveString _ arg = refuseWasi ("not a static string argument: " ++ show arg)

-- | Resolve a static string variable through string items and
-- constant closures.
staticStringVar :: MstgModule -> Int -> MstgIdent -> Either String String
staticStringVar _ 0 v = refuseWasi ("not a static string: " ++ miName v)
staticStringVar linked fuel v =
  case [ s | MStringItem b s <- mstgItems linked, binderIdent b == v ] of
    [s] -> decodeHexBytes s
    _ -> case findBind linked v of
      Right (_, MClosure _ _ _ [] body _ _) ->
        staticStringExpr linked (fuel - 1) (stripCharge body)
      Right (_, MThunk body) ->
        staticStringExpr linked (fuel - 1) (stripCharge body)
      Right (_, MSingleEntry body) ->
        staticStringExpr linked (fuel - 1) (stripCharge body)
      _ -> refuseWasi ("not a static string: " ++ miName v)

-- | Resolve a static string expression.
staticStringExpr :: MstgModule -> Int -> MstgExpr -> Either String String
staticStringExpr _ _ (MLit (StringLit s)) = decodeHexBytes s
staticStringExpr linked fuel (MVar v) = staticStringVar linked fuel v
staticStringExpr linked fuel (MApp unpack [arg])
  | isUnpackCString unpack = case arg of
      MVarArg v -> staticStringVar linked (fuel - 1) v
      MLitArg (StringLit s) -> Right s
      _ -> refuseWasi "not a static string constant"
staticStringExpr _ _ _ = refuseWasi "not a static string expression"

-- | Resolve a static string on expression position (parameter
-- defaults).
resolveStaticExpr :: MstgModule -> MstgExpr -> Either String String
resolveStaticExpr linked e = case stripCharge e of
  MLit (StringLit s) -> decodeHexBytes s
  MVar v -> staticStringVar linked 64 v
  _ -> refuseWasi "not a static string default"

-- | Resolve a static integer argument: a literal or an @I#@
-- constant (through constant closures and thunks, with fuel).
resolveIntArg :: MstgModule -> MstgArg -> Either String Integer
resolveIntArg _linked (MLitArg (NumberLit _ text)) = parseDriverInt text
resolveIntArg linked (MVarArg v) = resolveBoxedVar linked 64 v
resolveIntArg _ _ = refuseWasi "not a static integer argument"

-- | Resolve a boxed integer variable to its literal value.
resolveBoxedVar :: MstgModule -> Int -> MstgIdent -> Either String Integer
resolveBoxedVar _ 0 v = refuseWasi ("not a static integer: " ++ miName v)
resolveBoxedVar linked fuel v = case findBind linked v of
  Right (_, MConRhs _ con [MLitArg (NumberLit _ text)] _)
    | isIHashCon con -> parseDriverInt text
  Right (_, MClosure _ _ _ [] body _ _) ->
    resolveBoxedExprFuel linked (fuel - 1) (stripCharge body)
  Right (_, MThunk body) ->
    resolveBoxedExprFuel linked (fuel - 1) (stripCharge body)
  Right (_, MSingleEntry body) ->
    resolveBoxedExprFuel linked (fuel - 1) (stripCharge body)
  _ -> refuseWasi ("not a static integer: " ++ miName v)

-- | Resolve a boxed integer expression to its literal value.
resolveBoxedExpr :: MstgModule -> MstgExpr -> Either String Integer
resolveBoxedExpr linked e = resolveBoxedExprFuel linked 64 (stripCharge e)

-- | Fuelled worker behind 'resolveBoxedExpr'.
resolveBoxedExprFuel :: MstgModule -> Int -> MstgExpr -> Either String Integer
resolveBoxedExprFuel _ 0 _ = refuseWasi "not a static integer expression"
resolveBoxedExprFuel linked fuel e = case e of
  MLit (NumberLit _ text) -> parseDriverInt text
  MVar v -> resolveBoxedVar linked (fuel - 1) v
  MCon con [MLitArg (NumberLit _ text)]
    | isIHashCon con -> parseDriverInt text
  MCon con [MVarArg w]
    | isIHashCon con -> resolveBoxedVar linked (fuel - 1) w
  MAllocCon _ con [MLitArg (NumberLit _ text)]
    | isIHashCon con -> parseDriverInt text
  MAllocCon _ con [MVarArg w]
    | isIHashCon con -> resolveBoxedVar linked (fuel - 1) w
  _ -> refuseWasi "not a static integer expression"

-- | Pure base integer operation identity (module half exact, unit
-- half build-dependent): the small closed family the driver
-- understands. Anything else is not a driver kernel argument.
isBaseIntOp :: String -> MstgIdent -> Bool
isBaseIntOp name ident =
  miName ident == name
    && miModule ident `elem` map Just ["GHC.Classes", "GHC.Num", "GHC.Real", "Prelude"]

-- | Find a top-level bind by exact identifier.
findBind :: MstgModule -> MstgIdent -> Either String (MstgBinder, MstgRhs)
findBind linked want =
  case [ (b, rhs) | MBindGroup _ binds <- mstgItems linked
                  , MstgBind b rhs <- binds
                  , binderIdent b == want
         ] of
    [(b, rhs)] -> Right (b, rhs)
    [] -> refuseWasi ("no such bind: " ++ miName want)
    _ -> refuseWasi ("ambiguous bind: " ++ miName want)

-- | The driver entry family: @runBenchmark@ and its worker and
-- specialization derivatives (@runBenchmark1@, @$wrunBenchmark@,
-- ...). The harness ships with the suite, so the module half is
-- exact; the name is infix-matched because MstgOpt specializes
-- the entry (the observed post-opt forms are @runBenchmark1@ and
-- @$wparseParam@).
isHarnessDriver :: MstgIdent -> Bool
isHarnessDriver ident =
  miModule ident == Just "BenchmarkHarness"
    && "runBenchmark" `isInfixOf` miName ident

-- | The harness parameter reader family: @parseParam@ and its
-- worker (@$wparseParam@, unboxed over the @pExtra@ list).
isHarnessParse :: MstgIdent -> Bool
isHarnessParse ident =
  miModule ident == Just "BenchmarkHarness"
    && "parseParam" `isInfixOf` miName ident

-- | The top-level @IO@ runner wrapping every harness driver
-- (@GHC.Internal.TopHandler.runMainIO1@, legacy @GHC.TopHandler@).
isRunMainIO :: MstgIdent -> Bool
isRunMainIO ident =
  miName ident == "runMainIO1"
    && miModule ident `elem` map Just ["GHC.Internal.TopHandler", "GHC.TopHandler"]

-- | A void-passing argument: the @void#@ token or a void binder.
-- Void formals carry no live value (See Note [Zero-width void
-- binders in WasmGC] in 'MstgToWasmGc'); the names are the
-- producer's own void vocabulary, never benchmark content.
isVoidArg :: MstgArg -> Bool
isVoidArg (MVarArg v) = miName v == "void#" || miName v == "void"
isVoidArg _ = False

-- | Drop trailing zero-width void formals from an entry closure
-- binder list. Void formals in any other position refuse.
dropVoidFormals :: [MstgBinder] -> Either String [MstgBinder]
dropVoidFormals binders =
  case span (not . null . binderReps) binders of
    (live, trail)
      | null live -> refuseWasi "entry closure takes no live argument"
      | all (null . binderReps) trail -> Right live
      | otherwise -> refuseWasi "non-trailing void formal"

-- | Follow void-threading entry wrappers to the driver
-- application. Post-opt entries are void closures delegating
-- through @runMainIO1@ to the @runBenchmark1@ application; each
-- hop must pass only void, and the loop is fuel-bounded.
-- (See Note [WASI paired-CLI entry shapes]).
resolveDriverApp :: MstgModule -> MstgIdent -> Either String (MstgIdent, [MstgArg])
resolveDriverApp linked entry = go [] entry
  where
    go seen ident
      | ident `elem` seen = refuseWasi "cyclic entry wrapper"
      | otherwise = do
          (_, rhs) <- findBind linked ident
          case rhs of
            MClosure _ _ _ [] body _ _ -> appBody (ident : seen) body
            MClosure _ _ _ binders body _ _
              | all (null . binderReps) binders -> appBody (ident : seen) body
              | otherwise -> refuseWasi "entry is not a void closure"
            _ -> refuseWasi "entry is not a nullary closure"
    appBody seen body = case body of
      MApp f args
        | isHarnessDriver f -> Right (f, args)
        | isRunMainIO f -> case args of
            [MVarArg inner, voidArg] | isVoidArg voidArg -> go seen inner
            _ -> refuseWasi "runMainIO wrapper is not a void application"
        | all isVoidArg args -> go seen f
      _ -> refuseWasi "entry is not a runBenchmark application"

-- | Analyze a linked module's entry closure into a driver spec. The
-- entry must reach a @BenchmarkHarness.runBenchmark*@ application
-- (through void-threading wrappers and @runMainIO1@) over a
-- benchmark name and a @prepare@ closure; @prepare@ takes the
-- harness parameters and returns the per-seed region, which is
-- outlined to a top-level kernel (See Note [WASI paired-CLI entry
-- shapes]). Every other shape refuses with @refuse-wasmgc:@.
analyzePairedDriver :: MstgModule -> String -> Either String PairedSpec
analyzePairedDriver linked entryName = do
  entryIdent <- case [ binderIdent b
                     | MBindGroup _ binds <- mstgItems linked
                     , MstgBind b _ <- binds
                     , miName (binderIdent b) == entryName
                     ] of
    [ident] -> Right ident
    [] -> refuseWasi ("no entry bind: " ++ entryName)
    _ -> refuseWasi ("ambiguous entry bind: " ++ entryName)
  (_, args) <- resolveDriverApp linked entryIdent
  (bench, prepIdent) <- case args of
    nameArg : prepArg : rest
      | all isVoidArg rest -> do
          s <- resolveString linked nameArg
          p <- case prepArg of
            MVarArg v -> Right v
            _ -> refuseWasi "runBenchmark prepare is not a variable"
          Right (s, p)
    _ -> refuseWasi "runBenchmark application has an unsupported shape"
  (_, prepRhs) <- findBind linked prepIdent
  prepBinders <- case prepRhs of
    MClosure _ _ _ binders body _ _ -> do
      live <- dropVoidFormals binders
      case live of
        [p] -> Right (p, body)
        _ -> refuseWasi "prepare is not a single-argument closure"
    _ -> refuseWasi "prepare is not a closure"
  let (paramsBinder, prepBody) = prepBinders
  (spec, _) <- analyzePrepare linked bench prepIdent [(binderIdent paramsBinder, AParams)] prepBody
  Right spec

-- | Analysis environment: identifier assignments.
type AEnv = [(MstgIdent, Aval)]

-- | Skip cost-center accounting (and source ticks): 'MChargeBytes'
-- nodes carry no value and never affect the driver semantics.
stripCharge :: MstgExpr -> MstgExpr
stripCharge (MChargeBytes _ body) = stripCharge body
stripCharge (MTick _ body) = stripCharge body
stripCharge e = e

-- | The @Solo#@ return constructor wrapping one @IO@ result value.
isSoloCon :: MstgIdent -> Bool
isSoloCon ident =
  miName ident == "MkSolo#"
    && miModule ident `elem` map Just ["GHC.Internal.Types", "GHC.Types"]

-- | Prepare-body walk: collect harness parameters from @let@
-- bindings, then outline the per-seed region to a top-level
-- kernel. Returns the spec plus the collected parameters.
analyzePrepare :: MstgModule -> String -> MstgIdent -> AEnv -> MstgExpr -> Either String (PairedSpec, [(String, Integer)])
analyzePrepare linked bench _prepIdent env expr = do
  (params, strParams, eSeed, lamBody, regionLets, extras) <- walk env [] expr
  (binders, argExprs, core) <- analyzeSeedRegion linked eSeed lamBody regionLets extras
  -- The kernel closure captures exactly the quarantine-passing free
  -- names (see 'analyzeSeedRegion'): the scope-correct set, so
  -- nested closure parameters never leak into the capture list.
  let freeTop =
        [ ident
        | ident <- Set.toList (freeVarsExprStrict core)
        , ident `notElem` map binderIdent binders
        ]
      kbind =
        MstgBind
          (MstgBinder outlinedKernelIdent (concatMap binderReps binders) Nothing)
          (MClosure "reentrant" "dont-care" freeTop binders core Nothing Nothing)
  Right (PairedSpec bench outlinedKernelIdent params strParams argExprs kbind, params)
  where
    -- MSTG is A-normal: the seed lambda is let-bound (or floated to
    -- top level), so the terminal expression is a variable or a
    -- @pure@\/@return@\/@Solo#@-wrapping of one. Resolve the
    -- variable to its single-live-argument closure -- first in the
    -- accumulated @let@ binds, then at top level.
    walk e0 seen e = case stripCharge e of
      MLet _ binds body -> do
        (params, strParams, e1, lets1, extras1) <- processBinds e0 binds
        (params', strParams', e2, lam, lets2, extras2) <- walk e1 (binds ++ seen) body
        Right (params ++ params', strParams ++ strParams', e2, lam, lets1 ++ lets2, extras1 ++ extras2)
      MLetNoEscape _ binds body -> do
        (params, strParams, e1, lets1, extras1) <- processBinds e0 binds
        (params', strParams', e2, lam, lets2, extras2) <- walk e1 (binds ++ seen) body
        Right (params ++ params', strParams ++ strParams', e2, lam, lets1 ++ lets2, extras1 ++ extras2)
      MVar v -> finishSeed e0 seen v
      MApp f [MVarArg v]
        | miName f `elem` ["pure", "return", "returnIO"] ->
            finishSeed e0 seen v
      MCon _ [MVarArg v] -> finishSeed e0 seen v
      MUnboxedReturn con [MVarArg v]
        | isSoloCon con -> finishSeed e0 seen v
      _ -> refuseWasi "prepare body is not a supported driver shape"
    processBinds e0 [] = Right ([], [], e0, [], [])
    processBinds e0 (MstgBind b rhs : rest) = do
      PrepBind param strParam aval mLet extra <- analyzeBind linked e0 b rhs
      (params, strParams, e1, restLets, restExtras) <- processBinds ((binderIdent b, aval) : e0) rest
      let hereLets = maybe restLets (: restLets) mLet
      Right (maybe params (: params) param, maybe strParams (: strParams) strParam, e1, hereLets, extra ++ restExtras)
    finishSeed e0 seen v =
      case [ (s, lamBody)
           | MstgBind b (MClosure _ _ _ binders lamBody _ _) <- seen
           , binderIdent b == v
           , [s] <- [seedLive binders]
           ] of
        [(s, lamBody)] -> Right ([], [], (binderIdent s, ASeed) : e0, lamBody, [], [])
        _ -> case findBind linked v of
          Right (_, MClosure _ _ _ binders lamBody _ _) ->
            case seedLive binders of
              [s] -> Right ([], [], (binderIdent s, ASeed) : e0, lamBody, [], [])
              _ -> refuseWasi ("seed lambda is not a single-live-argument closure: " ++ miName v)
          _ -> refuseWasi ("seed lambda is not a bound single-argument closure: " ++ miName v)
    -- Exactly one live binder with void trailing it; anything else
    -- is not the per-seed function.
    seedLive binders = case span (not . null . binderReps) binders of
      ([s], trail) | all (null . binderReps) trail -> [s]
      _ -> []

-- | One prepare-level @let@ binding: a harness integer parameter,
-- a harness string parameter (identity readback, recorded with its
-- static default for runtime flag validation), a pure integer
-- temporary, a floated seed lambda (recorded for
-- the terminal variable resolution), or floated region code
-- (a region let, carried into the outlined kernel; see Note
-- [Floated region lets in WASI paired-CLI drivers]).
analyzeBind :: MstgModule -> AEnv -> MstgBinder -> MstgRhs -> Either String PrepBind
analyzeBind linked env binder rhs = case rhs of
  -- A saturated application binding is a thunk in STG: the
  -- @parseParam@ parameter shape lives under @MThunk@ (and, after
  -- MSTG optimization, under a nullary closure or single-entry
  -- RHS). Anything else pure is a driver temporary ('analyzePure')
  -- or floated region code (a region let).
  MThunk body -> bindBody rhs (stripCharge body)
  MClosure _ _ _ [] body _ _ -> bindBody rhs (stripCharge body)
  MSingleEntry body -> bindBody rhs (stripCharge body)
  MClosure _ _ _ (_ : _) _ _ _ ->
    -- A floated function (such as the seed lambda itself): the
    -- terminal resolution looks it up by name.
    Right (PrepBind Nothing Nothing (AStr "\0function\0") Nothing [])
  _ -> refuseWasi ("unsupported prepare binding: " ++ miName (binderIdent binder))
  where
    bindBody rhs0 body = case body of
      -- Post-opt @Params@-record case holding every extraction.
      MCase (MVar pv) _ (MAlgAlt _) [MstgAlt (MDataAlt con) fields inner]
        | isParamsCon con
        , lookup pv env == Just AParams ->
            analyzeParamCase linked env binder fields inner
      -- Pre-opt direct @parseParam@ application over the record.
      MApp f [pArg, keyArg, defArg]
        | isHarnessParse f
        , isParamsVar pArg -> do
            key <- resolveString linked keyArg
            def <- resolveIntArg linked defArg
            Right (PrepBind (Just (key, def)) Nothing (AParam key) Nothing [])
      _ -> case analyzePure linked env body of
        Right aval -> Right (PrepBind Nothing Nothing aval Nothing [])
        -- Not a driver temporary: seed-independent region code
        -- floated to prepare level. Keep it verbatim as a region
        -- let; the kernel carries its definition, and quarantine
        -- plus the lowering still refuse what cannot compile.
        Left _ -> Right (PrepBind Nothing Nothing AOpaque (Just (binder, rhs0)) [])
    isParamsVar (MVarArg v) = lookup v env == Just AParams
    isParamsVar _ = False

-- | The @BenchmarkHarness.Params@ record constructor.
isParamsCon :: MstgIdent -> Bool
isParamsCon con =
  miName con == "Params" && miModule con == Just "BenchmarkHarness"

-- | The unboxed @Int#@ constructor.
isIHashCon :: MstgIdent -> Bool
isIHashCon con =
  miName con == "I#" && miModule con `elem` map Just ["GHC.Internal.Types", "GHC.Types"]

-- | The boxed-integer constructors the driver's @i64@ lane models
-- exactly: @I#@ and @I64#@ unbox to the same two's-complement value
-- the kernel receives as an argument. The parse worker, the static
-- literal defaults, and the @Solo#@ result keep their @I#@-only
-- shapes (that is the harness @Int@ contract); unboxing, reboxing,
-- and let-tracking through the region admit the @Int64@ spelling
-- too, since the lane never distinguishes them. 'Word#' spellings
-- stay out: unsigned division and comparison are not the 'IntExpr'
-- language. See Note [WASI paired-CLI entry shapes].
isIntBoxCon :: MstgIdent -> Bool
isIntBoxCon con =
  isIHashCon con
    || ( miName con == "I64#"
          && miModule con `elem` map Just ["GHC.Internal.Int", "GHC.Int"]
       )

-- | Boolean constructors.
isTrueCon, isFalseCon :: MstgIdent -> Bool
isTrueCon con =
  miName con == "True" && miModule con `elem` map Just ["GHC.Internal.Types", "GHC.Types"]
isFalseCon con =
  miName con == "False" && miModule con `elem` map Just ["GHC.Internal.Types", "GHC.Types"]

-- | The boolean type discriminant.
isBoolTy :: MstgIdent -> Bool
isBoolTy ty = miName ty == "Bool"

-- | String equality used by fused variant tests.
isEqString :: MstgIdent -> Bool
isEqString ident =
  miName ident == "eqString"
    && miModule ident `elem` map Just ["GHC.Internal.Base", "GHC.Base", "Prelude"]

-- | The list @lookup@ used by @maybe-lookup-pExtra@ parameters.
isLookupFun :: MstgIdent -> Bool
isLookupFun ident =
  miName ident == "lookup"
    && miModule ident `elem` map Just ["GHC.Internal.List", "GHC.List", "Data.List", "Prelude"]

-- | The @unpackCString#@ string constant loader.
isUnpackCString :: MstgIdent -> Bool
isUnpackCString ident =
  miName ident == "unpackCString#"
    && miModule ident `elem` map Just ["GHC.Internal.CString", "GHC.CString"]

-- | Modules implementing @read :: String -> Int@ (the @ReadP@
-- pipeline @read@ specializes to). Only these modules may head a
-- @Just@-arm for the @maybe-read-lookup-pExtra@ substitution
-- (See Note [WASI paired-CLI entry shapes]).
isReadMachinery :: MstgIdent -> Bool
isReadMachinery ident =
  miModule ident `elem` map Just
    [ "GHC.Internal.Text.Read"
    , "GHC.Internal.Text.ParserCombinators.ReadP"
    , "GHC.Internal.Read"
    , "GHC.Read"
    , "Text.Read"
    ]

-- Note [Total List Access in the WASI Driver]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This module never uses partial Prelude list operations ('head',
-- 'tail', 'init', 'last', 'fromJust', '(!!)', 'read') on driver
-- shapes. The @pExtra@ carrier is the last field of the @Params@
-- record case, reached by pattern matching on 'reverse fields' with
-- both arms total (the empty arm re-refuses). Single-pass order is
-- preserved everywhere by 'orderedNubB3'/'addSigsB3'.
--
-- | Analyze one @Params@-record case: the last field is the
-- @pExtra@ association list, and the body extracts one parameter
-- from it. Integer parameters come from @parseParam@ (direct or
-- worker) or @maybe-read-lookup-pExtra@; string parameters come
-- from @maybe-lookup-pExtra@ with the identity readback; boolean
-- parameters come from the fused @maybe-eqString@ test. An
-- extraction arm that continues into region code instead of
-- ending in a transparent rebox becomes a region let over a
-- kernel lane (see Note [Floated region lets in WASI
-- paired-CLI drivers]). See Note [WASI paired-CLI entry shapes].
analyzeParamCase :: MstgModule -> AEnv -> MstgBinder -> [MstgBinder] -> MstgExpr -> Either String PrepBind
analyzeParamCase linked env binder fields inner = case fields of
  [] -> refuseWasi "parameter record case binds no fields"
  _ -> do
    -- Total last-field access: the outer match already refused '[]',
    -- so 'reverse fields' is non-empty here; the '[]' arm below is
    -- unreachable but keeps the match total
    -- (See Note [Total List Access in the WASI Driver]).
    extra <- case reverse fields of
      (lf : _) -> Right (binderIdent lf)
      [] -> refuseWasi "parameter record case binds no fields"
    case stripCharge inner of
      -- Unboxed worker result, reboxed: the transparent rebox of
      -- the case binder is required, so the thunk's value is
      -- exactly the extraction.
      MCase ext caseBinder (MPrimAlt _) [MstgAlt MDefaultAlt [] (MAllocCon _ con [MVarArg w])]
        | isIHashCon con
        , binderIdent caseBinder == w -> do
            (key, def) <- parseOverExtra extra ext
            Right (PrepBind (Just (key, def)) Nothing (AParam key) Nothing [])
      -- Unboxed worker result continuing into region code: the
      -- arm uses the unboxed extraction result instead of
      -- reboxing it. The parameter is still recorded (the kernel
      -- lane carries the extraction result, and the CLI parses
      -- the flag with its default), and the arm is carried as a
      -- region let over that lane.
      MCase ext caseBinder (MPrimAlt _) [MstgAlt MDefaultAlt [] armBody]
        | not (isTransparentRebox caseBinder armBody)
        , binderIdent caseBinder `elem` freeVarsExpr armBody -> do
            (key, def) <- parseOverExtra extra ext
            Right (PrepBind (Just (key, def)) Nothing AOpaque
                     (Just (binder, MThunk armBody))
                     [(caseBinder, IEParam key)])
      -- Boxed @Maybe@ case: @maybe-lookup-pExtra@.
      MCase (MApp lk lkArgs) _ _ alts
        | Just keyArg <- matchLookup extra lk lkArgs -> maybeParam keyArg alts
      -- Boxed direct extraction through a transparent rebox.
      MCase ext caseBinder _ [MstgAlt MDefaultAlt [] body]
        | isTransparentRebox caseBinder body -> do
            (key, def) <- parseOverExtra extra ext
            Right (PrepBind (Just (key, def)) Nothing (AParam key) Nothing [])
      _ -> refuseWasi "unsupported parameter extraction: params-case"
  where
    isTransparentRebox cb (MAllocCon _ con [MVarArg w]) =
      isIHashCon con && w == binderIdent cb
    isTransparentRebox cb (MCon con [MVarArg w]) =
      isIHashCon con && w == binderIdent cb
    isTransparentRebox cb (MVar w) = w == binderIdent cb
    isTransparentRebox _ _ = False
    -- @parseParam@ (direct or worker) over the @pExtra@ field.
    parseOverExtra extra ext = case ext of
      MApp f [MVarArg ev, keyArg, defArg]
        | isHarnessParse f, ev == extra -> do
            key <- resolveString linked keyArg
            def <- resolveIntArg linked defArg
            Right (key, def)
      MApp f [MVarArg pv, keyArg, defArg]
        | isHarnessParse f, lookup pv env == Just AParams -> do
            key <- resolveString linked keyArg
            def <- resolveIntArg linked defArg
            Right (key, def)
      _ -> refuseWasi "unsupported parameter extraction: parse-over-extra"
    -- @maybe def read (lookup key pExtra)@ (integer) or
    -- @maybe def id (lookup key pExtra)@ (string) or the fused
    -- boolean form @maybe b (== lit) (lookup key pExtra)@.
    maybeParam keyArg alts = do
      key <- resolveString linked keyArg
      (nothingBody, justBinder, justBody) <- case findArms alts of
        Just arms -> Right arms
        Nothing -> refuseWasi "maybe case is not Nothing/Just"
      case justBody of
        -- Identity readback: a string parameter. The missing-key
        -- default is recorded alongside the key: the region case
        -- takes that arm statically, and the synthesized walk
        -- accepts the @--key@ flag only for the byte-identical
        -- default (anything else exits 1, fail closed).
        MVar s | s == justBinder -> do
          defStr <- resolveStaticExpr linked nothingBody
          Right (PrepBind Nothing (Just (key, defStr)) (AStr defStr) Nothing [])
        -- @read@ readback: an integer parameter. The missing-key
        -- default is resolved here only: the string arm above and
        -- the fused boolean arm below never needed an integer
        -- default, and resolving it eagerly refused their
        -- (non-integer) missing-key arms.
        _ | mentions justBinder justBody && anyRead justBody -> do
          intDef <- resolveBoxedExpr linked nothingBody
          Right (PrepBind (Just (key, intDef)) Nothing (AParam key) Nothing [])
        -- Fused boolean test: statically the missing-key arm. The
        -- runtime argv guard (unknown string extras exit 1, integer
        -- parameters are never string-tested here) keeps this
        -- sound; See Note [WASI paired-CLI entry shapes].
        _ | key `notElem` intParamNames -> do
          b <- maybeBool nothingBody
          Right (PrepBind Nothing Nothing (ABool b) Nothing [])
        _ -> refuseWasi "unsupported maybe readback"
    maybeBool body = case boolConstOf body of
      Just b -> Right b
      Nothing -> refuseWasi "maybe boolean arm is not a boolean constant"
    intParamNames = [s | (_, AParam s) <- env]
    findArms alts = do
      (nBinders, nBody) <- findDataArm "Nothing" alts
      (jBinders, jBody) <- findDataArm "Just" alts
      case (nBinders, jBinders) of
        ([], [sb]) -> Just (nBody, binderIdent sb, jBody)
        _ -> Nothing
    mentions s e = s `elem` freeVarsExpr e
    anyRead e = any isReadMachinery (appsOf e)

-- | Find a @MDataAlt@ arm by constructor name.
findDataArm :: String -> [MstgAlt] -> Maybe ([MstgBinder], MstgExpr)
findDataArm name alts =
  case [ (bs, body) | MstgAlt (MDataAlt con) bs body <- alts, miName con == name ] of
    [(bs, body)] -> Just (bs, body)
    _ -> Nothing

-- | Match @lookup eq key pExtra@ over the @pExtra@ field carrier.
matchLookup :: MstgIdent -> MstgIdent -> [MstgArg] -> Maybe MstgArg
matchLookup extra f args
  | isLookupFun f
  , [_, keyArg, MVarArg ev] <- args
  , ev == extra = Just keyArg
  | otherwise = Nothing

-- | Every application head in an expression (for read-machinery
-- recognition).
appsOf :: MstgExpr -> [MstgIdent]
appsOf e = case e of
  MApp f _ -> [f]
  MVar _ -> []
  MLit _ -> []
  MCon c _ -> [c]
  MOp _ _ _ _ -> []
  MCase s _ _ alts -> appsOf s ++ concatMap altApps alts
  MLet _ bs b -> concatMap bindApps bs ++ appsOf b
  MLetNoEscape _ bs b -> concatMap bindApps bs ++ appsOf b
  MTick _ x -> appsOf x
  MDirectCall f _ _ -> [f]
  MPureRecCall f _ _ _ -> [f]
  MUnboxedReturn c _ -> [c]
  MAllocCon _ c _ -> [c]
  MAllocSelector _ c _ -> [c]
  MSpeculativeEval _ x y -> appsOf x ++ appsOf y
  MRegionVirtualCon c _ -> [c]
  MTmcLoop _ _ _ c _ _ -> [c]
  MManagedSlice _ _ _ -> []
  MSimdCountedLoop _ _ _ b -> appsOf b
  MMakeHaskellWeak _ _ _ -> []
  MChargeBytes _ x -> appsOf x
  where
    altApps (MstgAlt _ _ b) = appsOf b
    bindApps (MstgBind _ r) = rhsAppsOf r
    rhsAppsOf (MClosure _ _ _ _ b _ _) = appsOf b
    rhsAppsOf (MConRhs _ c _ _) = [c]
    rhsAppsOf (MThunk x) = appsOf x
    rhsAppsOf (MSingleEntry x) = appsOf x
    rhsAppsOf (MSelector _ f _) = [f]

-- | Evaluate a boolean constant expression.
boolConstOf :: MstgExpr -> Maybe Bool
boolConstOf e = case stripCharge e of
  MAllocCon _ con [] | isTrueCon con -> Just True
  MAllocCon _ con [] | isFalseCon con -> Just False
  MCon con [] | isTrueCon con -> Just True
  MCon con [] | isFalseCon con -> Just False
  _ -> Nothing

-- | Outline the per-seed region to a kernel body. The descent
-- strips unboxing cases over known integers (parameters and seed)
-- into kernel binders, statically resolves variant selectors over
-- known strings and booleans, and keeps every other computation
-- verbatim in the region. Returns the kernel binders (with their
-- argument expressions, outside-in) and the outlined body. String
-- selectors over statically-known literals (a defaulted variant)
-- and fused boolean tests resolve to the matching arm; anything
-- else refuses. See Note [WASI paired-CLI entry shapes].
analyzeSeedRegion :: MstgModule -> AEnv -> MstgExpr -> [(MstgBinder, MstgRhs)] -> [(MstgBinder, IntExpr)] -> Either String ([MstgBinder], [IntExpr], MstgExpr)
analyzeSeedRegion linked env regionBody outerLets extraBinders = do
  let domain = Set.fromList (map (binderIdent . fst) outerLets)
      seedRefs = Set.intersection domain (freeVarsExprStrict regionBody)
      needed = closeNeeded (Set.toList seedRefs)
      closeNeeded work =
        let more =
              [ binderIdent b
              | (b, rhs) <- outerLets
              , binderIdent b `notElem` work
              , any (`elem` work) (Set.toList (freeVarsExprStrict (regionRhsBody (b, rhs))))
              ]
        in if null more then work else closeNeeded (more ++ work)
      neededLets = [(b, rhs) | (b, rhs) <- outerLets, binderIdent b `elem` needed]
      extraEnv = [(binderIdent b, AParam key) | (b, IEParam key) <- extraBinders]
  (prePairs, rewrittenLets, envPre) <- prepass (extraEnv ++ env) neededLets
  (pairs, core) <- go envPre [(binderIdent b, rhs) | (b, rhs) <- rewrittenLets] regionBody
  allPairs <- unionBinders (extraBinders ++ prePairs ++ pairs)
  let binders = map fst allPairs
      bound = map binderIdent binders
      core' = case rewrittenLets of
        [] -> core
        _ -> MLet False [MstgBind b rhs | (b, rhs) <- rewrittenLets] core
  -- Boxed integer parameters (See Note [Boxed kernel parameters in
  -- WASI drivers]): a parameter or seed the region uses boxed was
  -- never unboxed, so no kernel binder exists. Materialize one per
  -- such variable and rebox its uses; literals inline directly.
  (boxPairs, coreBoxed) <- materializeBoxed linked (extraEnv ++ env) bound core'
  let (binders', argExprs') = unzip (allPairs ++ boxPairs)
      bound' = map binderIdent binders'
  -- Scope-correct freeness: the region keeps nested closures (join
  -- points, loop workers) verbatim, and their parameters are bound,
  -- not free. The shared 'freeVarsExprSet' reports those parameters
  -- as free, which misrefused every region with a local closure;
  -- 'freeVarsExprStrict' deletes closure parameters. See Note
  -- [Scope-correct free variables] in 'MstgAst'.
  mapM_ (quarantine bound') (Set.toList (freeVarsExprStrict coreBoxed))
  Right (binders', argExprs', coreBoxed)
  where
    topBound =
      [ binderIdent b | MBindGroup _ bs <- mstgItems linked, MstgBind b _ <- bs ]
    topStrings =
      [ binderIdent b | MStringItem b _ <- mstgItems linked ]
    -- Every free name in the outlined body must be an outlined
    -- binder, a top-level value, or pure metadata. Harness glue
    -- (@BenchmarkHarness@) and void tokens never leak into the
    -- kernel: the former would smuggle @IO@ into the pure region,
    -- the latter has no @i64@ value.
    quarantine bound ident
      | ident `elem` bound = Right ()
      | miModule ident == Just "BenchmarkHarness" =
          refuseWasi ("harness code leaks into outlined kernel: " ++ miName ident)
      | miName ident == "void#" || miName ident == "void" =
          refuseWasi "void value leaks into outlined kernel"
      | ident `elem` topBound = Right ()
      | ident `elem` topStrings = Right ()
      | miNamespace ident /= "v" = Right ()
      | otherwise = refuseWasi ("unresolved kernel reference: " ++ show ident)
    go :: AEnv -> [(MstgIdent, MstgRhs)] -> MstgExpr -> Either String ([(MstgBinder, IntExpr)], MstgExpr)
    go e rhsMap expr = case stripCharge expr of
      -- Strip unboxing cases over known integers into binders. The
      -- boxed-integer family ('isIntBoxCon') unboxes to the same
      -- @i64@ lane; the case binder carries the same value reboxed.
      MCase (MVar v) cb (MAlgAlt _) [MstgAlt (MDataAlt con) [xb] armBody]
        | isIntBoxCon con
        , Just ix <- lookup v e >>= avalIntExpr -> do
            (rest, core) <- go ((binderIdent xb, intExprAval ix) : (binderIdent cb, intExprAval ix) : e)
                                rhsMap armBody
            Right ((xb, ix) : rest, core)
      -- Static string selector (an un-fused variant).
      MCase scrut cb _ alts
        | Just choice <- staticStringOf e scrut ->
            case pickAlt choice alts of
              Just (bs, armBody) -> do
                let e' = [(binderIdent b, AStr choice) | b <- bs]
                      ++ [(binderIdent cb, AStr choice)] ++ e
                go e' rhsMap armBody
              Nothing -> refuseWasi "no matching string arm in driver case"
      -- Static boolean selector (a fused variant test).
      MCase scrut cb (MAlgAlt bt) alts
        | isBoolTy bt
        , Just boolVal <- evalStaticBool e scrut ->
            case pickBoolArm boolVal alts of
              Just (bs, armBody) -> do
                let e' = [(binderIdent ab, ABool boolVal) | ab <- bs]
                      ++ [(binderIdent cb, ABool boolVal)] ++ e
                go e' rhsMap armBody
              Nothing -> refuseWasi "no matching boolean arm in driver case"
      -- Transparent case: outline every arm, union the binders.
      MCase scrut cb ty alts -> do
        arms <- mapM (goArm e rhsMap cb) alts
        let (bss, bodies) = unzip arms
        out <- unionBinders (concat bss)
        Right (out, MCase scrut cb ty (zipWith setArm alts bodies))
      MLet f binds coreBody -> do
        e' <- extendSeedBinds e binds
        let rhsMap' = [(binderIdent b, rhs) | MstgBind b rhs <- binds] ++ rhsMap
        (rhsPairs, binds') <- traverseRhs e' rhsMap' binds
        let e'' = [(binderIdent b, intExprAval ix) | (b, ix) <- rhsPairs] ++ e'
        (rest, core) <- go e'' rhsMap' coreBody
        out <- unionBinders (rhsPairs ++ rest)
        Right (out, MLet f binds' core)
      MLetNoEscape f binds coreBody -> do
        e' <- extendSeedBinds e binds
        let rhsMap' = [(binderIdent b, rhs) | MstgBind b rhs <- binds] ++ rhsMap
        (rhsPairs, binds') <- traverseRhs e' rhsMap' binds
        let e'' = [(binderIdent b, intExprAval ix) | (b, ix) <- rhsPairs] ++ e'
        (rest, core) <- go e'' rhsMap' coreBody
        out <- unionBinders (rhsPairs ++ rest)
        Right (out, MLetNoEscape f binds' core)
      MUnboxedReturn con [MVarArg r]
        | isSoloCon con -> do
            core <- stripSolo rhsMap e r
            Right ([], core)
      MVar v -> Right ([], MVar v)
      -- Calls, primops, literals, and saturated constructors end
      -- regions whose value the kernel computes directly: they are
      -- kept verbatim. Quarantine still confines every free name to
      -- outlined binders, top-level values, or pure metadata, and
      -- the lowering still refuses what it cannot compile, so a
      -- terminal admitted here can only miss a pair, never forge
      -- one.
      term@(MApp _ _) -> Right ([], term)
      term@(MDirectCall _ _ _) -> Right ([], term)
      term@(MPureRecCall _ _ _ _) -> Right ([], term)
      term@(MOp (MPrimOp _) _ _ _) -> Right ([], term)
      term@(MLit _) -> Right ([], term)
      term@(MCon _ _) -> Right ([], term)
      term@(MAllocCon _ _ _) -> Right ([], term)
      _ -> refuseWasi "seed region does not end in a supported terminal"
    goArm e rhsMap cb (MstgAlt _con bs armBody) = do
      let e' = [(binderIdent b, AOpaque) | b <- bs] ++ [(binderIdent cb, AOpaque)] ++ e
      (bsOut, core) <- go e' rhsMap armBody
      Right (bsOut, core)
    -- Collect kernel binders from nested right-hand sides. Unboxings
    -- (and static resolutions) inside floated or carried lets must
    -- become kernel lanes too; previously only the let bodies were
    -- traversed, so a parameter unboxed inside a nested definition
    -- stayed free and misrefused the region at quarantine. Thunk
    -- shapes are descended; anything else stays verbatim.
    traverseRhs _ _ [] = Right ([], [])
    traverseRhs e rhsMap (MstgBind b rhs : rest) = do
      (bs, rhs') <- case rhs of
        MThunk body -> do
          (bs0, core) <- go e rhsMap body
          Right (bs0, setRhsBody rhs core)
        MClosure _ _ _ [] body _ _ -> do
          (bs0, core) <- go e rhsMap body
          Right (bs0, setRhsBody rhs core)
        MSingleEntry body -> do
          (bs0, core) <- go e rhsMap body
          Right (bs0, setRhsBody rhs core)
        _ -> Right ([], rhs)
      let e' = [(binderIdent bb, intExprAval ix) | (bb, ix) <- bs] ++ e
      (bss, rest') <- traverseRhs e' rhsMap rest
      Right (bs ++ bss, MstgBind b rhs' : rest')
    setArm (MstgAlt con bs _) core = MstgAlt con bs core
    -- Union binder sets across transparent arms. Duplicate binders
    -- must agree; anything else is a divergent region.
    unionBinders pairs = unionDedup [] pairs
      where
        unionDedup _ [] = Right []
        unionDedup seen ((b, ix) : rest) = case lookup (binderIdent b) seen of
          Just ix'
            | ix' == ix -> unionDedup seen rest
            | otherwise -> refuseWasi ("divergent region binder: " ++ miName (binderIdent b))
          Nothing -> do
            tailOut <- unionDedup ((binderIdent b, ix) : seen) rest
            Right ((b, ix) : tailOut)
    staticStringOf e (MVar v) = case lookup v e of
      Just (AStr s) -> Just s
      _ -> Nothing
    staticStringOf _ _ = Nothing
    pickAlt _ [] = Nothing
    pickAlt choice (MstgAlt (MLitAlt (StringLit s)) bs body : _)
      | s == choice = Just (bs, body)
    pickAlt _ (MstgAlt MDefaultAlt bs body : _) = Just (bs, body)
    pickAlt choice (_ : rest) = pickAlt choice rest
    pickBoolArm True alts = pickBool True alts
    pickBoolArm False alts = pickBool False alts
    pickBool want alts =
      case [ (bs, body) | MstgAlt (MDataAlt con) bs body <- alts, isWanted con ] of
        [(bs, body)] -> Just (bs, body)
        _ -> case [ (bs, body) | MstgAlt MDefaultAlt bs body <- alts ] of
          [(bs, body)] -> Just (bs, body)
          _ -> Nothing
      where
        isWanted con
          | want = isTrueCon con
          | otherwise = isFalseCon con
    -- Statically evaluate a fused variant test: @eqString@ over
    -- known strings, a known boolean, or a boolean constant.
    evalStaticBool e scrut = case stripCharge scrut of
      MVar v -> case lookup v e of
        Just (ABool b) -> Just b
        _ -> Nothing
      MApp eq [a, b] | isEqString eq -> do
        sa <- staticArgOf e a
        sb <- staticArgOf e b
        Just (sa == sb)
      MAllocCon _ con [] | isTrueCon con -> Just True
      MAllocCon _ con [] | isFalseCon con -> Just False
      MCon con [] | isTrueCon con -> Just True
      MCon con [] | isFalseCon con -> Just False
      _ -> Nothing
    staticArgOf e (MVarArg v) = case lookup v e of
      Just (AStr s) -> Just s
      _ -> Nothing
    staticArgOf _ (MLitArg (StringLit s)) = Just s
    staticArgOf _ _ = Nothing
    -- Carried body of a region let. Region lets only arise from
    -- thunk-like right-hand sides ('analyzeBind'), so the first
    -- three cases are the total carried shapes; the fallback is
    -- unreachable by construction (the prepass below refuses it
    -- loudly if it ever appears).
    regionRhsBody (b, rhs) = case rhs of
      MThunk body -> body
      MClosure _ _ _ [] body _ _ -> body
      MSingleEntry body -> body
      _ -> MVar (binderIdent b)
    -- Rewrite a carried right-hand side with its outlined body,
    -- preserving the thunk wrapper (update flags and strictness
    -- are semantic and stay exactly as the producer built them).
    setRhsBody rhs newBody = case rhs of
      MThunk _ -> MThunk newBody
      MClosure upd ccs free args _ reps dead ->
        MClosure upd ccs free args newBody reps dead
      MSingleEntry _ -> MSingleEntry newBody
      _ -> rhs
    -- Prepass over carried region lets, in dependency order: run
    -- the region descent over each definition to collect the
    -- kernel binders its unboxings need and to rewrite it (static
    -- resolution, transparent cases). Later lets see earlier ones
    -- as opaque region values, exactly as the region body will.
    prepass e0 [] = Right ([], [], e0)
    prepass e0 ((b, rhs) : rest) = do
      (bs, coreRhs) <- go e0 [] (regionRhsBody (b, rhs))
      (bss, rewritten, e1) <- prepass ((binderIdent b, AOpaque) : e0) rest
      Right (bs ++ bss, (b, setRhsBody rhs coreRhs) : rewritten, e1)
    -- Resolve the @Solo#@-wrapped result to the unboxed core:
    -- through a transparent rebox let, a stripped variable, or a
    -- top-level constant.
    stripSolo rhsMap e r = case lookup r rhsMap of
      Just (MConRhs _ con [arg] _) | isIHashCon con -> argCore arg
      Just _ -> refuseWasi "seed region does not return an unboxed integer"
      Nothing -> case lookup r e of
        Just aval | Just _ <- avalIntExpr aval -> Right (MVar r)
        _ -> case findBind linked r of
          Right _ -> Right (MVar r)
          _ -> refuseWasi ("seed region returns an unresolvable value: " ++ miName r)
      where
        argCore (MVarArg w) = Right (MVar w)
        argCore (MLitArg lit) = Right (MLit lit)
    -- Region lets: pass known values through, keep everything else
    -- verbatim (the lowering pass, not the analysis, decides what
    -- compiles).
    extendSeedBinds e0 [] = Right e0
    extendSeedBinds e0 (MstgBind b rhs : rest) = do
      aval <- seedBindAval e0 b rhs
      extendSeedBinds ((binderIdent b, aval) : e0) rest
    seedBindAval e _b rhs = case rhs of
      MThunk body -> exprAval (stripCharge body)
      MClosure _ _ _ [] body _ _ -> exprAval (stripCharge body)
      MSingleEntry body -> exprAval (stripCharge body)
      MClosure _ _ _ (_ : _) _ _ _ -> Right AOpaque
      MConRhs _ con [arg] _ | isIntBoxCon con -> argAval arg
      MConRhs _ con [] _ | isTrueCon con -> Right (ABool True)
      MConRhs _ con [] _ | isFalseCon con -> Right (ABool False)
      MSelector _ _ _ -> Right AOpaque
      _ -> Right AOpaque
      where
        argAval (MVarArg v) = Right (case lookup v e of
          Just aval -> aval
          Nothing -> AOpaque)
        argAval (MLitArg (NumberLit _ text)) = Right (case parseDriverInt text of
          Right n -> ALit n
          Left _ -> AOpaque)
        argAval _ = Right AOpaque
        exprAval ex = case ex of
          MVar v -> Right (case lookup v e of
            Just aval -> aval
            Nothing -> AOpaque)
          MLit (NumberLit _ text) -> Right (case parseDriverInt text of
            Right n -> ALit n
            Left _ -> AOpaque)
          MLit (StringLit s) -> Right (AStr s)
          MCon con [arg] | isIntBoxCon con -> argAval arg
          MAllocCon _ con [arg] | isIntBoxCon con -> argAval arg
          _ -> Right AOpaque
    avalIntExpr (AParam name) = Just (IEParam name)
    avalIntExpr ASeed = Just IESeed
    avalIntExpr (ALit n) = Just (IELit n)
    avalIntExpr (AExpr x) = Just x
    avalIntExpr _ = Nothing
    intExprAval (IELit n) = ALit n
    intExprAval (IEParam name) = AParam name
    intExprAval IESeed = ASeed
    intExprAval x = AExpr x

-- | Pure integer expression analysis: literals, variables,
-- machine primops, and the small closed family of base integer
-- operations. Constructor wrapping (the 'isIntBoxCon' family) is
-- transparent, and post-opt case-dissolved primop temporaries
-- (@case op# args of cb -> body@ over the 'IntExpr' language) bind
-- the computed value. Anything else refuses.
analyzePure :: MstgModule -> AEnv -> MstgExpr -> Either String Aval
analyzePure linked env expr = case stripCharge expr of
  MVar v -> case lookup v env of
    Just aval -> Right aval
    Nothing -> resolveTopConst linked v
  MLit (NumberLit text _) -> ALit <$> parseDriverInt text
  MLit _ -> refuseWasi "non-numeric literal in driver expression"
  MOp (MPrimOp op) args _ _ -> AExpr <$> primopExpr op args
  MApp f args
    | Just kind <- baseDivMod (miName f)
    , isBaseIntOp (miName f) f
    , [x, y] <- args -> do
        ex <- argExpr x
        ey <- argExpr y
        Right (AExpr (IEDivMod kind ex ey))
  MCon con [x]
    | isIntBoxCon con -> analyzePure linked env (argToExpr x)
  MAllocCon _ con [x]
    | isIntBoxCon con -> analyzePure linked env (argToExpr x)
  MCase scrut caseBinder _ [MstgAlt (MDataAlt con) [xb] body]
    | isIntBoxCon con -> do
        scrutAval <- analyzePure linked env scrut
        analyzePure linked ((binderIdent xb, scrutAval) : (binderIdent caseBinder, scrutAval) : env) body
  MTick _ e -> analyzePure linked env e
  MCase (MOp (MPrimOp op) args _ _) cb (MPrimAlt _) [MstgAlt MDefaultAlt [] body]
    -- Post-opt arithmetic over unboxed integers reaches prepare
    -- temporaries case-dissolved: @case op# args of cb -> body@
    -- computes the primop and continues in the arm, with the case
    -- binder carrying the computed value. 'primopExpr' is exactly
    -- the 'IntExpr' language the driver models, so the binder
    -- extends the environment with the computed expression; a
    -- refused primop falls through to the refusal below. Anything
    -- outside that language -- dynamic comparisons, boolean
    -- reboxings -- refuses exactly as before. See Note
    -- [WASI paired-CLI entry shapes].
    | Right ix <- primopExpr op args ->
        analyzePure linked ((binderIdent cb, intExprAval ix) : env) body
  _ -> refuseWasi "unsupported driver expression"
  where
    intExprAval (IELit n) = ALit n
    intExprAval (IEParam name) = AParam name
    intExprAval IESeed = ASeed
    intExprAval ix = AExpr ix
    argToExpr (MVarArg v) = MVar v
    argToExpr (MLitArg lit) = MLit lit
    argExpr (MVarArg v) = avalIntExpr v
    argExpr (MLitArg (NumberLit text _)) = IELit <$> parseDriverInt text
    argExpr _ = refuseWasi "non-integer kernel argument"
    avalIntExpr v = case lookup v env of
      Just (AParam name) -> Right (IEParam name)
      Just ASeed -> Right IESeed
      Just (ALit n) -> Right (IELit n)
      Just (AExpr e) -> Right e
      _ -> refuseWasi ("unresolved integer variable: " ++ miName v)
    primopExpr op args = case (op, args) of
      ("+#", [x, y]) -> bin IEAdd x y
      ("-#", [x, y]) -> bin IESub x y
      ("*#", [x, y]) -> bin IEMul x y
      ("plusInt64#", [x, y]) -> bin IEAdd x y
      ("subInt64#", [x, y]) -> bin IESub x y
      ("timesInt64#", [x, y]) -> bin IEMul x y
      ("negateInt#", [x]) -> IENeg <$> argExpr x
      ("negateInt64#", [x]) -> IENeg <$> argExpr x
      ("quotInt#", [x, y]) -> divmod DMQuot x y
      ("remInt#", [x, y]) -> divmod DMRem x y
      ("quotInt64#", [x, y]) -> divmod DMQuot x y
      ("remInt64#", [x, y]) -> divmod DMRem x y
      ("intToInt64#", [x]) -> argExpr x
      ("int64ToInt#", [x]) -> argExpr x
      _ -> refuseWasi ("unsupported primop in driver expression: " ++ op)
    bin con x y = con <$> argExpr x <*> argExpr y
    divmod kind x y = IEDivMod kind <$> argExpr x <*> argExpr y
    baseDivMod name
      | name == "modInt" = Just DMMod
      | name == "divInt" = Just DMDiv
      | otherwise = Nothing

-- | Integer literals in the driver language are decimal @Int@
-- values; refuse anything outside the i64 lane.
parseDriverInt :: String -> Either String Integer
parseDriverInt text = case reads text of
  [(n, "")] | n >= -(2 ^ (63 :: Int)) && n <= 2 ^ (63 :: Int) - 1 -> Right n
  _ -> refuseWasi ("bad integer literal: " ++ text)

-- | Resolve a top-level constant thunk to a literal, if it is one.
resolveTopConst :: MstgModule -> MstgIdent -> Either String Aval
resolveTopConst linked v = case findBind linked v of
  Right (_, MThunk (MLit (NumberLit text _))) -> ALit <$> parseDriverInt text
  _ -> refuseWasi ("unresolved driver variable: " ++ miName v)

-- Note [Boxed kernel parameters in WASI drivers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The seed-region descent ('analyzeSeedRegion') turns unboxed uses
-- of integer parameters into kernel binders by erasing the
-- unboxing case and substituting the binder. A parameter (or the
-- seed) the region uses only boxed -- passed to a worker such as
-- @solve board seed@ or @take board xs@ -- is never unboxed, so no
-- binder exists and quarantine misrefuses the module with
-- @unresolved kernel reference@. 'materializeBoxed' closes exactly
-- this gap: every free variable with a known integer expression
-- ('IEParam', 'IESeed', 'IELit', or a computed 'IntExpr') that no
-- binder covers gains a kernel binder, and every value use is
-- reboxed through the module's own @I#@ constructor. Static
-- literals inline directly instead of taking a parameter.
--
-- Reboxing is semantics-preserving: kernel integer binders denote
-- evaluated 'i64' values, and rebuilding the box is pure and total
-- (the worker/wrapper split does exactly this). Freshness is by
-- construction: only variables free in the outlined body qualify,
-- and uses under a shadowing binder stay verbatim (they still fail
-- quarantine, so nothing silently changes meaning). Function,
-- constructor, and tycon positions are never rewritten: a boxed
-- integer in any of those is ill-typed, so the pass refuses
-- instead of inventing a call. Modules with no such variables are
-- returned byte-identical.

-- | Materialize kernel binders for boxed integer parameters (See
-- Note [Boxed kernel parameters in WASI drivers]).
materializeBoxed
  :: MstgModule
  -> AEnv
  -> [MstgIdent]
  -> MstgExpr
  -> Either String ([(MstgBinder, IntExpr)], MstgExpr)
materializeBoxed linked env bound core = do
  iHash <- case [ con | MstgDataCon con _ _ _ _ <- mstgDataCons linked, isIHashCon con ] of
    [con] -> Right con
    _ -> refuseWasi "no boxed-integer constructor for kernel reboxing"
  let frees = Set.toList (freeVarsExprStrict core)
      needed =
        [ (v, ix)
        | v <- frees
        , v `notElem` bound
        , Just ix <- [lookup v env >>= avalIntExprOf]
        ]
  case needed of
    [] -> Right ([], core)
    _ -> do
      let used = collectIdents core `Set.union` Set.fromList bound
      (pairs, boxBinds, core1) <- boxAll iHash used needed core
      Right (pairs, MLet False boxBinds core1)
  where
    avalIntExprOf aval = case aval of
      AParam name -> Just (IEParam name)
      ASeed -> Just IESeed
      ALit n -> Just (IELit n)
      AExpr ix -> Just ix
      _ -> Nothing
    intBinder v = MstgBinder v [MstgRep "int"] Nothing
    boxAll _ _ [] body = Right ([], [], body)
    boxAll iHash used ((v, IELit n) : rest) body = do
      let (boxBinder, used1) = freshBox used v
          boxRhs = MConRhs "current" iHash [MLitArg (NumberLit "int" (show n))] Nothing
      body1 <- reboxUses boxBinder v body
      (pairs, binds, body2) <- boxAll iHash used1 rest body1
      Right (pairs, MstgBind boxBinder boxRhs : binds, body2)
    boxAll iHash used ((v, ix) : rest) body = do
      let (boxBinder, used1) = freshBox used v
          boxRhs = MConRhs "current" iHash [MVarArg v] Nothing
      body1 <- reboxUses boxBinder v body
      (pairs, binds, body2) <- boxAll iHash used1 rest body1
      Right ((intBinder v, ix) : pairs, MstgBind boxBinder boxRhs : binds, body2)
    -- Fresh box binder avoiding every ident in scope. Kernel
    -- parameters reuse the source ident (as the unboxing descent
    -- does); only the box needs freshness.
    freshBox used v = go (0 :: Integer)
      where
        go k =
          let name = miName v ++ "_box" ++ case k == 0 of
                True -> ""
                False -> "$" ++ show k
              cand = MstgBinder (v { miName = name, miOrdinal = Just k }) [MstgRep "lifted"] Nothing
          in case Set.member (binderIdent cand) used of
            True -> go (k + 1)
            False -> (cand, Set.insert (binderIdent cand) used)
    -- Rebox one variable's value uses to the box binder. Uses under
    -- a shadowing binder stay verbatim (they still fail
    -- quarantine); anything in function, constructor, or tycon
    -- position refuses instead of inventing a call.
    reboxUses boxBinder v body = goRebox Set.empty body
      where
        boxIdent = binderIdent boxBinder
        goArg shadow arg = case arg of
          MVarArg w
            | w == v && Set.notMember w shadow -> Right (MVarArg boxIdent)
            | otherwise -> Right arg
          MLitArg _ -> Right arg
        goArgs shadow args = mapM (goArg shadow) args
        goRebox shadow expr = case expr of
          MVar w
            | w == v && Set.notMember w shadow -> Right (MVar boxIdent)
            | otherwise -> Right expr
          MLit _ -> Right expr
          MApp fun args -> do
            _ <- checkFun shadow fun
            MApp fun <$> goArgs shadow args
          MDirectCall fun args repsCall -> do
            _ <- checkFun shadow fun
            MDirectCall fun <$> goArgs shadow args <*> pure repsCall
          MPureRecCall fun args depth repsCall -> do
            _ <- checkFun shadow fun
            MPureRecCall fun <$> goArgs shadow args <*> pure depth <*> pure repsCall
          MCon con args -> do
            _ <- checkCon shadow con
            MCon con <$> goArgs shadow args
          MOp op args repsCall tycon -> do
            _ <- case tycon of
              Just con | con == v && Set.notMember con shadow ->
                refuseWasi ("boxed kernel parameter in tycon position: " ++ miName v)
              _ -> Right ()
            MOp op <$> goArgs shadow args <*> pure repsCall <*> pure tycon
          MUnboxedReturn con args -> do
            _ <- checkCon shadow con
            MUnboxedReturn con <$> goArgs shadow args
          MAllocCon tag con args -> do
            _ <- checkCon shadow con
            MAllocCon tag con <$> goArgs shadow args
          MRegionVirtualCon con args -> do
            _ <- checkCon shadow con
            MRegionVirtualCon con <$> goArgs shadow args
          MAllocSelector field con scrut -> do
            _ <- checkCon shadow con
            MAllocSelector field con <$> goArg shadow scrut
          MManagedSlice first second third ->
            MManagedSlice <$> goArg shadow first <*> goArg shadow second <*> goArg shadow third
          MMakeHaskellWeak key val fin ->
            MMakeHaskellWeak <$> goArg shadow key <*> goArg shadow val <*> goFin shadow fin
          MTick tag sub -> MTick tag <$> goRebox shadow sub
          MChargeBytes count sub -> MChargeBytes count <$> goRebox shadow sub
          MSpeculativeEval arity fast slow ->
            MSpeculativeEval arity <$> goRebox shadow fast <*> goRebox shadow slow
          MSimdCountedLoop width binder arg body_ ->
            MSimdCountedLoop width binder
              <$> goArg shadow arg
              <*> goRebox (Set.insert (binderIdent binder) shadow) body_
          MTmcLoop hole input nil cons elemFn tailFn -> do
            _ <- mapM_ (checkFun (Set.insert (binderIdent hole) shadow)) [cons, elemFn, tailFn]
            MTmcLoop hole <$> goArg shadow input
              <*> goRebox (Set.insert (binderIdent hole) shadow) nil
              <*> pure cons <*> pure elemFn <*> pure tailFn
          MCase scrut binder altType alts -> do
            scrut1 <- goRebox shadow scrut
            _ <- case altType of
              MAlgAlt ty
                | ty == v && Set.notMember ty shadow ->
                    refuseWasi ("boxed kernel parameter in tycon position: " ++ miName v)
              _ -> Right ()
            alts1 <- traverse (goReboxAlt (Set.insert (binderIdent binder) shadow)) alts
            Right (MCase scrut1 binder altType alts1)
          MLet rec binds body_ -> do
            binds1 <- traverse (goReboxBind shadow rec) binds
            let shadowBody = foldr (Set.insert . binderIdent) shadow [ binder | MstgBind binder _ <- binds ]
            MLet rec binds1 <$> goRebox shadowBody body_
          MLetNoEscape rec binds body_ -> do
            binds1 <- traverse (goReboxBind shadow rec) binds
            let shadowBody = foldr (Set.insert . binderIdent) shadow [ binder | MstgBind binder _ <- binds ]
            MLetNoEscape rec binds1 <$> goRebox shadowBody body_
        goFin shadow fin = case fin of
          Just arg -> Just <$> goArg shadow arg
          Nothing -> Right Nothing
        goReboxAlt shadow (MstgAlt con binders body_) = do
          _ <- case con of
            MDataAlt ident -> checkCon shadow ident
            _ -> Right ()
          MstgAlt con binders <$> goRebox (foldr (Set.insert . binderIdent) shadow binders) body_
        goReboxBind shadow rec (MstgBind binder rhs) = do
          let shadowRhs = case rec of
                True -> Set.insert (binderIdent binder) shadow
                False -> shadow
          MstgBind binder <$> goReboxRhs shadowRhs rhs
        goReboxRhs shadow rhs = case rhs of
          MClosure upd ccs free args body_ treps dead ->
            MClosure upd ccs free args
              <$> goRebox (foldr Set.insert shadow (map binderIdent args)) body_
              <*> pure treps <*> pure dead
          MThunk sub -> MThunk <$> goRebox shadow sub
          MSingleEntry sub -> MSingleEntry <$> goRebox shadow sub
          MConRhs tag con args repsCall -> do
            _ <- checkCon shadow con
            MConRhs tag con <$> goArgs shadow args <*> pure repsCall
          MSelector n con scrut -> do
            _ <- checkCon shadow con
            MSelector n con <$> goArg shadow scrut
        checkFun shadow fun
          | fun == v && Set.notMember fun shadow =
              refuseWasi ("boxed kernel parameter in function position: " ++ miName v)
          | otherwise = Right ()
        checkCon shadow con
          | con == v && Set.notMember con shadow =
              refuseWasi ("boxed kernel parameter in constructor position: " ++ miName v)
          | otherwise = Right ()
    -- Every identifier in an expression, for box freshness.
    collectIdents expr = goCollect expr
      where
        goCollect node = case node of
          MVar w -> Set.singleton w
          MLit _ -> Set.empty
          MApp fun args -> Set.insert fun (collectArgs args)
          MDirectCall fun args _ -> Set.insert fun (collectArgs args)
          MPureRecCall fun args _ _ -> Set.insert fun (collectArgs args)
          MCon con args -> Set.insert con (collectArgs args)
          MOp _ args _ tycon ->
            collectArgs args `Set.union` Set.fromList [ con | Just con <- [tycon] ]
          MUnboxedReturn con args -> Set.insert con (collectArgs args)
          MAllocCon _ con args -> Set.insert con (collectArgs args)
          MRegionVirtualCon con args -> Set.insert con (collectArgs args)
          MAllocSelector _ con scrut ->
            Set.insert con (collectArg scrut)
          MManagedSlice first second third ->
            collectArg first `Set.union` collectArg second `Set.union` collectArg third
          MMakeHaskellWeak key val fin ->
            collectArg key `Set.union` collectArg val `Set.union`
              Set.fromList [ w | Just (MVarArg w) <- [fin] ]
          MTick _ sub -> goCollect sub
          MChargeBytes _ sub -> goCollect sub
          MSpeculativeEval _ fast slow -> goCollect fast `Set.union` goCollect slow
          MSimdCountedLoop _ binder arg body_ ->
            Set.insert (binderIdent binder) (collectArg arg `Set.union` goCollect body_)
          MTmcLoop hole input nil cons elemFn tailFn ->
            Set.insert (binderIdent hole)
              (collectArg input `Set.union` goCollect nil `Set.union`
                Set.fromList [cons, elemFn, tailFn])
          MCase scrut binder altType alts ->
            goCollect scrut `Set.union` Set.insert (binderIdent binder)
              (collectAltType altType `Set.union` Set.unions (map collectAlt alts))
          MLet _ binds body_ ->
            Set.unions (map collectBind binds) `Set.union` goCollect body_
          MLetNoEscape _ binds body_ ->
            Set.unions (map collectBind binds) `Set.union` goCollect body_
        collectArgs args = Set.unions (map collectArg args)
        collectArg arg = case arg of
          MVarArg w -> Set.singleton w
          MLitArg _ -> Set.empty
        collectAltType altType = case altType of
          MAlgAlt con -> Set.singleton con
          _ -> Set.empty
        collectAlt (MstgAlt con binders body_) =
          (case con of
            MDataAlt ident -> Set.singleton ident
            _ -> Set.empty)
          `Set.union`
            (Set.fromList (map binderIdent binders) `Set.union` goCollect body_)
        collectBind (MstgBind binder rhs) =
          Set.insert (binderIdent binder) (collectRhs rhs)
        collectRhs rhs = case rhs of
          MClosure _ _ _ args body_ _ _ ->
            Set.fromList (map binderIdent args) `Set.union` goCollect body_
          MThunk sub -> goCollect sub
          MSingleEntry sub -> goCollect sub
          MConRhs _ con args _ -> Set.insert con (collectArgs args)
          MSelector _ con _ -> Set.singleton con

-- ---------------------------------------------------------------------------
-- WASI import signatures
-- ---------------------------------------------------------------------------

-- | @args_sizes_get(argc_ptr, buf_len_ptr) -> errno@.
sigArgsSizesGet :: FuncType
sigArgsSizesGet = FuncType [VT_I32, VT_I32] [VT_I32]

-- | @args_get(argv_ptrs, argv_buf) -> errno@.
sigArgsGet :: FuncType
sigArgsGet = FuncType [VT_I32, VT_I32] [VT_I32]

-- | @environ_sizes_get(count_ptr, buf_len_ptr) -> errno@.
sigEnvironSizesGet :: FuncType
sigEnvironSizesGet = FuncType [VT_I32, VT_I32] [VT_I32]

-- | @environ_get(env_ptrs, env_buf) -> errno@.
sigEnvironGet :: FuncType
sigEnvironGet = FuncType [VT_I32, VT_I32] [VT_I32]

-- | @fd_write(fd, iovs, iovs_len, nwritten_ptr) -> errno@.
sigFdWrite :: FuncType
sigFdWrite = FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]

-- | @clock_time_get(clockid, precision, time_ptr) -> errno@.
sigClockGet :: FuncType
sigClockGet = FuncType [VT_I32, VT_I64, VT_I32] [VT_I32]

-- | @proc_exit(code) -> ()@.
sigProcExit :: FuncType
sigProcExit = FuncType [VT_I32] []

-- | The seven WASI imports in fixed link order.
wasiImports :: [WasmImport]
wasiImports =
  [ WasmImport wasiImportModule "args_sizes_get" sigArgsSizesGet
  , WasmImport wasiImportModule "args_get" sigArgsGet
  , WasmImport wasiImportModule "environ_sizes_get" sigEnvironSizesGet
  , WasmImport wasiImportModule "environ_get" sigEnvironGet
  , WasmImport wasiImportModule "fd_write" sigFdWrite
  , WasmImport wasiImportModule "clock_time_get" sigClockGet
  , WasmImport wasiImportModule "proc_exit" sigProcExit
  ]

-- ---------------------------------------------------------------------------
-- Synthesized-function local layout
-- ---------------------------------------------------------------------------

-- | i32 scratch locals shared by the synthesized functions. The
-- @_start@ driver uses 0..6 and 8; helpers use their own small frames.
lArgc, lIx, lPtr, lLen, lTmp, lNtok, lJ, lCur :: Word32
lArgc = 0
lIx = 1
lPtr = 2
lLen = 3
lTmp = 4
lNtok = 5
lJ = 6
lCur = 8

nStartI32 :: Word32
nStartI32 = 9

-- | i64 driver locals follow the nine i32 locals: @W@, @N@, @S@,
-- then one per harness parameter, then
-- result\/checksum\/seed\/clocks\/loop\/scratch.
bW, bN, bS :: Word32
bW = 9
bN = 10
bS = 11

bP :: Int -> Word32
bP j = 12 + fromIntegral j

bRes, bSum, bSeed, bT0, bT1, bK, bTmp, bAux :: Int -> Word32
bRes np = 12 + fromIntegral np
bSum np = 13 + fromIntegral np
bSeed np = 14 + fromIntegral np
bT0 np = 15 + fromIntegral np
bT1 np = 16 + fromIntegral np
bK np = 17 + fromIntegral np
bTmp np = 18 + fromIntegral np
bAux np = 19 + fromIntegral np

-- | Total local count of @_start@ for a spec with @np@ parameters.
nStartLocals :: Int -> Word32
nStartLocals np = 20 + fromIntegral np

-- ---------------------------------------------------------------------------
-- Tiny assembly combinators
-- ---------------------------------------------------------------------------

i32c :: Integer -> Instr
i32c v = I_I32Const v

i64c :: Integer -> Instr
i64c v = I_I64Const v

-- | Resolved function indices in the final linked module: the seven
-- WASI imports occupy 0..6, kernel functions follow, then the four
-- helpers, then @_start@.
data Link = Link
  { fiSizes :: Word32
  , fiGet :: Word32
  , fiEnvSizes :: Word32
  , fiEnvGet :: Word32
  , fiWrite :: Word32
  , fiClock :: Word32
  , fiExit :: Word32
  , fiKernel :: Word32
  , fiStrlen :: Word32
  , fiParse :: Word32
  , fiRender :: Word32
  , fiWriteLine :: Word32
  , fiStart :: Word32
  } deriving (Eq, Show)

-- | Exit the process with the given code (never returns).
exitWith :: Link -> Word32 -> [Instr]
exitWith lk code =
  [i32c (fromIntegral code), I_Call (fiExit lk), I_Unreachable]

-- | Check a WASI @errno@ on the stack: nonzero exits 1.
checkErrno :: Link -> [Instr]
checkErrno lk = [I_If BT_Empty (exitWith lk 1) []]

-- | Load an i32 from a static absolute address.
ld32at :: Word32 -> [Instr]
ld32at addr = [i32c (fromIntegral addr), I_I32Load 2 0]

-- | Store to a static absolute address: address first, then the
-- given value instructions.
st32at :: Word32 -> [Instr] -> [Instr]
st32at addr val = [i32c (fromIntegral addr)] ++ val ++ [I_I32Store 2 0]

-- ---------------------------------------------------------------------------
-- Synthesized helper functions
-- ---------------------------------------------------------------------------

-- | @(i32) -> (i32)@: NUL-terminated length.
sigStrlen :: FuncType
sigStrlen = FuncType [VT_I32] [VT_I32]

-- | @(i32, i32) -> (i64)@: decimal parse of @(ptr, len)@ with the
-- 'BenchmarkHarness.parseDec' grammar (optional leading @-@, then
-- ASCII digits; anything else exits 1).
sigParseDec :: FuncType
sigParseDec = FuncType [VT_I32, VT_I32] [VT_I64]

-- | @(i32, i64) -> (i32)@: signed decimal render of the value at the
-- buffer, returning the length (exact 'BenchmarkHarness.showIntDec'
-- bytes, including @minBound@).
sigRenderI64 :: FuncType
sigRenderI64 = FuncType [VT_I32, VT_I64] [VT_I32]

-- | @(i32, i32, i32) -> ()@: @fd_write@ one iov with errno and
-- short-write checks (either failure exits 1).
sigWriteLine :: FuncType
sigWriteLine = FuncType [VT_I32, VT_I32, VT_I32] []

-- | @() -> ()@: the command entry type.
sigStart :: FuncType
sigStart = FuncType [] []

-- | @strlen@: NUL-terminated byte length of the pointer.
mkStrlen :: (FuncType, [ValType], [Instr], String)
mkStrlen = (sigStrlen, [VT_I32], body, "wasi_strlen")
  where
    body =
      [i32c 0, I_LocalSet 1]
      ++ [ I_Block BT_Empty
             [ I_Loop BT_Empty
                 [ I_LocalGet 0, I_LocalGet 1, I_I32Add
                 , I_I32Load8U 0 0, I_I32Eqz, I_BrIf 1
                 , I_LocalGet 1, i32c 1, I_I32Add, I_LocalSet 1
                 , I_Br 0
                 ]
             ]
         ]
      ++ [I_LocalGet 1]

-- | @parseDec@: strict decimal parse, exiting 1 on any bad input.
mkParseDec :: Link -> (FuncType, [ValType], [Instr], String)
mkParseDec lk = (sigParseDec, [VT_I64, VT_I32, VT_I32, VT_I32], body, "wasi_parse_dec")
  where
    -- Locals: 2 acc(i64), 3 i(i32), 4 neg(i32), 5 b(i32).
    body =
      -- Empty input refuses.
      [I_LocalGet 1, I_I32Eqz, I_If BT_Empty (exitWith lk 1) []]
      ++ [I_LocalGet 0, I_I32Load8U 0 0, I_LocalSet 5]
      ++ [ I_LocalGet 5, i32c 0x2D, I_I32Eq
         , I_If BT_Empty
             ([I_LocalGet 1, i32c 1, I_I32Eq, I_If BT_Empty (exitWith lk 1) []]
              ++ [i32c 1, I_LocalSet 4, i32c 1, I_LocalSet 3])
             []
         ]
      ++ [i64c 0, I_LocalSet 2]
      ++ [ I_Block BT_Empty
             [ I_Loop BT_Empty
                 [ I_LocalGet 3, I_LocalGet 1, I_I32GeU, I_BrIf 1
                 , I_LocalGet 0, I_LocalGet 3, I_I32Add
                 , I_I32Load8U 0 0, i32c 0x30, I_I32Sub, I_LocalSet 5
                 , I_LocalGet 5, i32c 9, I_I32GtU
                 , I_If BT_Empty (exitWith lk 1) []
                 , I_LocalGet 2, i64c 10, I_I64Mul
                 , I_LocalGet 5, I_I64ExtendI32U, I_I64Add
                 , I_LocalSet 2
                 , I_LocalGet 3, i32c 1, I_I32Add, I_LocalSet 3
                 , I_Br 0
                 ]
             ]
         ]
      ++ [ I_LocalGet 4
         , I_If (BT_Val VT_I64) [i64c 0, I_LocalGet 2, I_I64Sub] [I_LocalGet 2]
         ]

-- | @renderI64@: signed decimal render, returning the length.
-- Exact 'BenchmarkHarness.showIntDec' bytes: @-@ plus negated-side
-- digits for negatives (truncating remainder, so @minBound@ renders
-- without overflow), plain digits otherwise.
mkRenderI64 :: (FuncType, [ValType], [Instr], String)
mkRenderI64 = (sigRenderI64, [VT_I32, VT_I32, VT_I32, VT_I32, VT_I32, VT_I64, VT_I64], body, "wasi_render_i64")
  where
    -- Locals: 2 neg(i32), 3 n(i32), 4 t(i32), 5 a(i32), 6 b(i32),
    -- 7 v(i64), 8 r(i64, reused for the digit).
    neg = 2 :: Word32
    n = 3 :: Word32
    t = 4 :: Word32
    a = 5 :: Word32
    b = 6 :: Word32
    v = 7 :: Word32
    r = 8 :: Word32
    store8buf :: [Instr] -> [Instr] -> [Instr]
    store8buf addr val = addr ++ val ++ [I_I32Store8 0 0]
    body =
      -- Zero is one digit.
      [ I_LocalGet 1, I_I64Eqz
      , I_If BT_Empty
          (store8buf [I_LocalGet 0] [i32c 0x30] ++ [i32c 1, I_Return])
          []
      ]
      -- Sign flag, then the digit loop over the original side.
      ++ [ I_LocalGet 1, i64c 0, I_I64LtS, I_LocalSet neg
         , I_LocalGet neg
         , I_If BT_Empty (store8buf [I_LocalGet 0] [i32c 0x2D]) []
         , I_LocalGet 1, I_LocalSet v
         , i32c 0, I_LocalSet n
         , I_Block BT_Empty
             [ I_Loop BT_Empty
                 [ I_LocalGet v, i64c 10, I_I64RemS, I_LocalSet r
                 , I_LocalGet neg
                 , I_If (BT_Val VT_I64) [i64c 0, I_LocalGet r, I_I64Sub] [I_LocalGet r]
                 , I_LocalSet r
                 , I_LocalGet 0, I_LocalGet neg, I_LocalGet n
                 , I_I32Add, I_I32Add
                 , I_LocalGet r, i64c 48, I_I64Add, I_I32WrapI64
                 , I_I32Store8 0 0
                 , I_LocalGet n, i32c 1, I_I32Add, I_LocalSet n
                 , I_LocalGet v, i64c 10, I_I64DivS, I_LocalSet v
                 , I_LocalGet v, I_I64Eqz, I_BrIf 1
                 , I_Br 0
                 ]
             ]
         ]
      -- Reverse the digit run in place.
      ++ [ I_LocalGet neg, I_LocalSet a
         , I_LocalGet neg, I_LocalGet n, I_I32Add, i32c 1, I_I32Sub
         , I_LocalSet b
         , I_Block BT_Empty
             [ I_Loop BT_Empty
                 [ I_LocalGet a, I_LocalGet b, I_I32GeU, I_BrIf 1
                 , I_LocalGet 0, I_LocalGet a, I_I32Add
                 , I_I32Load8U 0 0, I_LocalSet t
                 , I_LocalGet 0, I_LocalGet a, I_I32Add
                 , I_LocalGet 0, I_LocalGet b, I_I32Add
                 , I_I32Load8U 0 0, I_I32Store8 0 0
                 , I_LocalGet 0, I_LocalGet b, I_I32Add
                 , I_LocalGet t, I_I32Store8 0 0
                 , I_LocalGet a, i32c 1, I_I32Add, I_LocalSet a
                 , I_LocalGet b, i32c 1, I_I32Sub, I_LocalSet b
                 , I_Br 0
                 ]
             ]
         ]
      ++ [I_LocalGet n, I_LocalGet neg, I_I32Add]

-- | @writeLine@: one @fd_write@ iov with errno and short-write
-- checks (either failure exits 1, never a truncated line).
mkWriteLine :: Link -> (FuncType, [ValType], [Instr], String)
mkWriteLine lk = (sigWriteLine, [VT_I32], body, "wasi_write_line")
  where
    -- Params: 0 fd, 1 buf, 2 len. Local 3 errno.
    body =
      st32at memIov [I_LocalGet 1]
      ++ st32at (memIov + 4) [I_LocalGet 2]
      ++ [ I_LocalGet 0
         , i32c (fromIntegral memIov), i32c 1, i32c (fromIntegral memIov + 8)
         , I_Call (fiWrite lk), I_LocalSet 3
         , I_LocalGet 3, I_If BT_Empty (exitWith lk 1) []
         ]
      ++ ld32at (memIov + 8)
      ++ [ I_LocalGet 2, I_I32Ne, I_If BT_Empty (exitWith lk 1) []
         ]

-- ---------------------------------------------------------------------------
-- Exact-match flag recognition
-- ---------------------------------------------------------------------------

-- | Match the @(lPtr, lLen)@ token against static bytes, pushing @1@
-- for equality. Chunked into 4-byte loads with byte tails so no
-- literal table is needed in memory.
matchLit :: [Word8] -> [Instr]
matchLit bytes =
  [I_LocalGet lLen, i32c (fromIntegral (length bytes)), I_I32Eq]
  ++ concatMap wordEq (chunks (0 :: Word32) bytes)
  ++ concatMap byteEq (tailBytes bytes)
  where
    chunks _ [] = []
    chunks off bs
      | length bs >= 4 =
          let (w, rest) = splitAt 4 bs
           in (off, wordLE w) : chunks (off + 4) rest
      | otherwise = []
    tailBytes bs = drop (length bs - (length bs `mod` 4)) bs `zip` [length bs - length bs `mod` 4 ..]
    wordEq (off, w) =
      [ I_LocalGet lPtr]
      ++ (if off == 0 then [] else [i32c (fromIntegral off), I_I32Add])
      ++ [I_I32Load 0 0, i32c (fromIntegral w), I_I32Eq, I_I32And]
    byteEq (byte, off) =
      [ I_LocalGet lPtr]
      ++ (if off == 0 then [] else [i32c (fromIntegral off), I_I32Add])
      ++ [I_I32Load8U 0 0, i32c (fromIntegral byte), I_I32Eq, I_I32And]
    wordLE [b0, b1, b2, b3] =
      fromIntegral b0
        + fromIntegral b1 * 0x100
        + fromIntegral b2 * 0x10000
        + fromIntegral b3 * 0x1000000 :: Integer
    wordLE _ = 0

-- | Copy static bytes at the line cursor, advancing it.
copyLitCur :: [Word8] -> [Instr]
copyLitCur bytes =
  concatMap wordSt (chunks (0 :: Word32) bytes)
  ++ concatMap byteSt (tailIdx bytes)
  ++ [I_LocalGet lCur, i32c (fromIntegral (length bytes)), I_I32Add, I_LocalSet lCur]
  where
    chunks _ [] = []
    chunks off bs
      | length bs >= 4 =
          let (w, rest) = splitAt 4 bs
           in (off, w) : chunks (off + 4) rest
      | otherwise = []
    tailIdx bs = zip (drop (length bs - (length bs `mod` 4)) bs) [length bs - length bs `mod` 4 ..]
    addr off =
      [i32c (fromIntegral memLine), I_LocalGet lCur, I_I32Add]
      ++ (if off == 0 then [] else [i32c (fromIntegral off), I_I32Add])
    wordSt (off, [b0, b1, b2, b3]) =
      addr off ++ [i32c (fromIntegral b0 + fromIntegral b1 * 0x100 + fromIntegral b2 * 0x10000 + fromIntegral b3 * 0x1000000), I_I32Store 2 0]
    wordSt _ = []
    byteSt (byte, off) = addr off ++ [i32c (fromIntegral byte), I_I32Store8 0 0]

-- | Render an i64 driver local at the line cursor, advancing it.
renderCur :: Link -> Word32 -> [Instr]
renderCur lk local =
  [ i32c (fromIntegral memLine), I_LocalGet lCur, I_I32Add
  , I_LocalGet local, I_Call (fiRender lk), I_LocalSet lTmp
  , I_LocalGet lCur, I_LocalGet lTmp, I_I32Add, I_LocalSet lCur
  ]

-- | Flush the line buffer as one @fd_write@.
flushLine :: Link -> Word32 -> [Instr]
flushLine lk fd =
  [i32c (fromIntegral fd), i32c (fromIntegral memLine), I_LocalGet lCur, I_Call (fiWriteLine lk)]

-- | Start a fresh line.
beginLine :: [Instr]
beginLine = [i32c 0, I_LocalSet lCur]

-- ---------------------------------------------------------------------------
-- Integer argument expression codegen (i64)
-- ---------------------------------------------------------------------------

-- | Compile one 'IntExpr' to i64 stack code. 'DMMod' uses the
-- Euclidean adjustment for any divisor (the divisor is re-evaluated,
-- which is sound because argument expressions are pure);
-- 'DMDiv' is supported for positive literal divisors only, the only
-- shape the analysis admits.
genArg :: Int -> [(String, Word32)] -> IntExpr -> [Instr]
genArg np env expr = case expr of
  IELit n -> [i64c n]
  IEParam name -> case lookup name env of
    Just i -> [I_LocalGet i]
    -- Unreachable by construction: the environment is built from the
    -- same 'psParams' the analysis resolved.
    Nothing -> [I_Unreachable]
  IESeed -> [I_LocalGet (bSeed np)]
  IEAdd x y -> go x ++ go y ++ [I_I64Add]
  IESub x y -> go x ++ go y ++ [I_I64Sub]
  IEMul x y -> go x ++ go y ++ [I_I64Mul]
  IENeg x -> [i64c 0] ++ go x ++ [I_I64Sub]
  IEDivMod DMRem x y -> go x ++ go y ++ [I_I64RemS]
  IEDivMod DMQuot x y -> go x ++ go y ++ [I_I64DivS]
  IEDivMod DMMod x y ->
    go x ++ go y ++ [I_I64RemS, I_LocalTee (bTmp np)]
    ++ [i64c 0, I_I64LtS]
    ++ [I_If (BT_Val VT_I64) ([I_LocalGet (bTmp np)] ++ go y ++ [I_I64Add]) [I_LocalGet (bTmp np)]]
  IEDivMod DMDiv x (IELit m)
    | m > 0 ->
        go x ++ [i64c m, I_I64RemS, I_LocalTee (bTmp np)]
        ++ [i64c 0, I_I64LtS]
        ++ [ I_If (BT_Val VT_I64) [i64c 1] [i64c 0]
           , I_LocalSet (bTmp np)
           ]
        ++ go x ++ [i64c m, I_I64DivS]
        ++ [I_LocalGet (bTmp np), I_I64Sub]
  IEDivMod DMDiv _ _ -> [I_Unreachable]
  where
    go = genArg np env

-- ---------------------------------------------------------------------------
-- The synthesized @_start@ driver
-- ---------------------------------------------------------------------------

-- | Load split-token @j@ into @(lPtr, lLen)@.
loadTok :: [Instr]
loadTok =
  [ i32c (fromIntegral memTok), I_LocalGet lJ, i32c 3, I_I32Shl, I_I32Add
  , I_I32Load 2 0, I_LocalSet lPtr
  , i32c (fromIntegral memTok), I_LocalGet lJ, i32c 3, I_I32Shl, I_I32Add
  , i32c 4, I_I32Add, I_I32Load 2 0, I_LocalSet lLen
  ]

-- | Consume the token after @lJ@ when present (@lJ+1 < lNtok@), loading
-- it into @(lPtr, lLen)@ and running @action@, then advancing by two;
-- a trailing flag is ignored. Used for every @--flag value@ form.
withNext :: [Instr] -> [Instr]
withNext action =
  [ I_LocalGet lJ, i32c 1, I_I32Add, I_LocalGet lNtok, I_I32GeU
  , I_If BT_Empty
      [I_LocalGet lJ, i32c 1, I_I32Add, I_LocalSet lJ]
      ( [ I_LocalGet lJ, i32c 1, I_I32Add, I_LocalSet lJ ]
        ++ loadTok ++ action
        ++ [I_LocalGet lJ, i32c 1, I_I32Add, I_LocalSet lJ]
      )
  ]

-- | Store a parsed integer to an i64 driver local.
storeParsed :: Link -> Word32 -> [Instr]
storeParsed lk local =
  [I_LocalGet lPtr, I_LocalGet lLen, I_Call (fiParse lk), I_LocalSet local]

-- | ASCII bytes of a flag literal.
ascii :: String -> [Word8]
ascii = map (fromIntegral . ord)

-- | Prologue: @args_sizes_get@\/@args_get@ plus harness defaults
-- (@W=5@, @N=15@, @S=0@, parameter defaults).
mkPrologue :: Link -> PairedSpec -> [Instr]
mkPrologue lk spec =
  [ i32c 0, i32c (fromIntegral memBufSize), I_Call (fiSizes lk) ]
  ++ checkErrno lk
  ++ ld32at memArgc ++ [I_LocalSet lArgc]
  ++ [ I_LocalGet lArgc, i32c (fromIntegral (maxRawArgs + 1)), I_I32GtU
     , I_If BT_Empty (exitWith lk 1) []
     ]
  ++ [ i32c (fromIntegral memArgv), i32c (fromIntegral memArgBuf)
     , I_Call (fiGet lk)
     ]
  ++ checkErrno lk
  ++ environPrologue lk
  ++ [i64c 5, I_LocalSet bW, i64c 15, I_LocalSet bN, i64c 0, I_LocalSet bS]
  ++ concat
       [ [i64c def, I_LocalSet (bP j)]
       | (j, (_, def)) <- zip [0 ..] (psParams spec)
       ]

-- | Environ prologue: @environ_sizes_get@\/@environ_get@ into the
-- fixed slots, bounded exactly like the argv lane (past the cap
-- exits 1 before the host can overrun the buffer). The harness
-- itself reads no environment, but the boundary is populated
-- deterministically and fail closed rather than left unwired.
environPrologue :: Link -> [Instr]
environPrologue lk =
  [ i32c (fromIntegral memEnvCount), i32c (fromIntegral memEnvBufSize)
  , I_Call (fiEnvSizes lk)
  ]
  ++ checkErrno lk
  ++ ld32at memEnvCount
  ++ [i32c (fromIntegral (maxRawEnv + 1)), I_I32GtU, I_If BT_Empty (exitWith lk 1) []]
  ++ ld32at memEnvBufSize
  ++ [i32c (fromIntegral maxEnvBufBytes), I_I32GtU, I_If BT_Empty (exitWith lk 1) []]
  ++ [ i32c (fromIntegral memEnvPtrs), i32c (fromIntegral memEnvBuf)
     , I_Call (fiEnvGet lk)
     ]
  ++ checkErrno lk

-- | Split raw argv (skipping index 0) on the first @=@ into the
-- token array, exactly like 'BenchmarkHarness.splitEqArg'.
mkSplit :: Link -> [Instr]
mkSplit lk =
  [i32c 1, I_LocalSet lIx, i32c 0, I_LocalSet lNtok]
  ++ [ I_Block BT_Empty
         [ I_Loop BT_Empty
             ( [ I_LocalGet lIx, I_LocalGet lArgc, I_I32GeU, I_BrIf 1 ]
               ++ [ i32c (fromIntegral memArgv), I_LocalGet lIx
                  , i32c 2, I_I32Shl, I_I32Add, I_I32Load 2 0
                  , I_LocalSet lPtr
                  ]
               ++ [ I_LocalGet lPtr, I_Call (fiStrlen lk), I_LocalSet lLen ]
               ++ [ i32c (-1), I_LocalSet lTmp
                  , i32c 0, I_LocalSet lCur
                  , I_Block BT_Empty
                      [ I_Loop BT_Empty
                          [ I_LocalGet lCur, I_LocalGet lLen, I_I32GeU
                          , I_BrIf 1
                          , I_LocalGet lPtr, I_LocalGet lCur, I_I32Add
                          , I_I32Load8U 0 0, i32c 0x3D, I_I32Eq
                          , I_If BT_Empty
                              [ I_LocalGet lCur, I_LocalSet lTmp, I_Br 2 ]
                              []
                          , I_LocalGet lCur, i32c 1, I_I32Add
                          , I_LocalSet lCur, I_Br 0
                          ]
                      ]
                  ]
               -- Emit one or two tokens.
               ++ [ I_LocalGet lTmp, i32c (-1), I_I32Eq
                  , I_If BT_Empty
                      (emitTokCode lk [I_LocalGet lPtr] [I_LocalGet lLen])
                      ( emitTokCode lk [I_LocalGet lPtr] [I_LocalGet lTmp]
                        ++ emitTokCode lk
                             [ I_LocalGet lPtr, I_LocalGet lTmp, I_I32Add
                             , i32c 1, I_I32Add
                             ]
                             [ I_LocalGet lLen, I_LocalGet lTmp, I_I32Sub
                             , i32c 1, I_I32Sub
                             ]
                      )
                  ]
               ++ [ I_LocalGet lIx, i32c 1, I_I32Add, I_LocalSet lIx
                  , I_Br 0
                  ]
             )
         ]
       ]

-- | Append one @(ptr, len)@ token (given as value code) to the token
-- array, exiting 1 past the cap.
emitTokCode :: Link -> [Instr] -> [Instr] -> [Instr]
emitTokCode lk ptrCode lenCode =
  [ I_LocalGet lNtok, i32c (fromIntegral maxTokens), I_I32GeU
  , I_If BT_Empty (exitWith lk 1) []
  ]
  ++ [ i32c (fromIntegral memTok), I_LocalGet lNtok, i32c 3, I_I32Shl
     , I_I32Add
     ]
  ++ ptrCode ++ [I_I32Store 2 0]
  ++ [ i32c (fromIntegral memTok), I_LocalGet lNtok, i32c 3, I_I32Shl
     , I_I32Add, i32c 4, I_I32Add
     ]
  ++ lenCode ++ [I_I32Store 2 0]
  ++ [I_LocalGet lNtok, i32c 1, I_I32Add, I_LocalSet lNtok]

-- | Pairwise argv walk with the 'BenchmarkHarness.parseArgs'
-- discipline: @--warmup@\/@--iterations@\/@--seed@, @--metrics-out@
-- (accepted and skipped: metrics travel on stderr), known harness
-- integer parameters, known harness string parameters (accepted
-- only for the byte-identical static default the kernel was
-- specialized to, anything else exits 1), then unknown @--key
-- value@ pairs (a decimal value is ignored, anything else exits 1:
-- unknown string extras can never silently diverge from native).
-- Bare tokens are ignored like the harness warning path. A single
-- leading @--@ (the @wasmtime run@ separator passthrough) is
-- dropped without consuming a pair, so the walk parses the same
-- logical argv the native side saw.
mkWalk :: Link -> PairedSpec -> [Instr]
mkWalk lk spec =
  [i32c 0, I_LocalSet lJ]
  ++ [ I_Block BT_Empty
         [ I_Loop BT_Empty
             ( [ I_LocalGet lJ, I_LocalGet lNtok, I_I32GeU, I_BrIf 1 ]
               ++ loadTok
               -- isDash: len >= 2 and "--" prefix.
               ++ [ I_LocalGet lLen, i32c 2, I_I32LtU
                  , I_If BT_Empty
                      [i32c 0, I_LocalSet lTmp]
                      [ I_LocalGet lPtr, I_I32Load8U 0 0, i32c 0x2D, I_I32Eq
                      , I_LocalGet lPtr, i32c 1, I_I32Add, I_I32Load8U 0 0
                      , i32c 0x2D, I_I32Eq, I_I32And
                      , I_LocalSet lTmp
                      ]
                  , I_LocalGet lTmp
                  , I_If BT_Empty (dispatch spec) [I_LocalGet lJ, i32c 1, I_I32Add, I_LocalSet lJ]
                  , I_Br 0
                  ]
             )
         ]
       ]
  where
    dispatch s =
      -- A lone @--@ in first-token position is the @wasmtime run@
      -- separator passed through into guest argv: drop exactly that
      -- token so the walk parses the same logical argv the native
      -- side saw (whose @getArgs@ never contains it). Pair-consuming
      -- it like a harness unknown flag would swallow the following
      -- real flag (observed live: @--warmup@ lost, @W@ stuck at the
      -- default 5, seed schedule shifted, stdout mismatch at equal
      -- length). A lone @--@ anywhere else keeps the harness
      -- unknown-flag pair discipline, exactly like
      -- 'BenchmarkHarness.parseArgs'.
      matchLit (ascii "--")
      ++ [ I_If BT_Empty sepArm
             ( flagArm "--warmup" (withNext (storeParsed lk bW))
             ( flagArm "--iterations" (withNext (storeParsed lk bN))
               ( flagArm "--seed" (withNext (storeParsed lk bS))
                 ( flagArm "--metrics-out" (withNext [])
                   (paramsArm (psParams s) (strParamsArm (psStrParams s) unknownArm))
                 )
               )
             )
           )
           ]
    -- Leading-separator drop: token index 0 alone is skipped; any
    -- other lone @--@ consumes its pair into the void.
    sepArm =
      [ I_LocalGet lJ, I_I32Eqz
      , I_If BT_Empty
          [I_LocalGet lJ, i32c 1, I_I32Add, I_LocalSet lJ]
          (withNext [])
      ]
    flagArm name action next =
      matchLit (ascii name)
      ++ [I_If BT_Empty action next]
    paramsArm [] next = next
    paramsArm ((name, _) : rest) next =
      flagArm ("--" ++ name) (withNext (storeParsed lk (bP (paramIndex name)))) (paramsArm rest next)
      where
        paramIndex want = case lookup want (zip (map fst (psParams spec)) [0 ..]) of
          Just j -> j
          Nothing -> 0
    -- Known string @--key value@: the kernel is specialized to
    -- the recorded default, so only a byte-identical value
    -- continues; anything else exits 1 (fail closed: native runs
    -- the named variant, which the kernel does not implement).
    strParamsArm [] next = next
    strParamsArm ((name, def) : rest) next =
      flagArm ("--" ++ name) (withNext (matchStatic def)) (strParamsArm rest next)
      where
        matchStatic expected =
          matchLit (ascii expected)
          ++ [I_If BT_Empty [] (exitWith lk 1)]
    -- Unknown @--key value@: decimal values are ignored, anything
    -- else exits 1 (fail closed on string extras).
    unknownArm = withNext [I_LocalGet lPtr, I_LocalGet lLen, I_Call (fiParse lk), I_Drop]

-- | Seed schedule @seedFor@: @1 + ((base + 104729*k) mod 2147483646)@
-- with the harness Euclidean adjustment.
seedFor :: Int -> [Instr]
seedFor np =
  [ I_LocalGet bS, I_LocalGet (bK np), i64c 104729, I_I64Mul, I_I64Add
  , i64c 2147483646, I_I64RemS, I_LocalTee (bTmp np)
  , i64c 0, I_I64LtS
  , I_If (BT_Val VT_I64)
      [I_LocalGet (bTmp np), i64c 2147483646, I_I64Add]
      [I_LocalGet (bTmp np)]
  , i64c 1, I_I64Add, I_LocalSet (bSeed np)
  ]

-- | Validation, sidecar headers, timed loop, and checksum. The timed
-- region is exactly the kernel call between two @clock_time_get@
-- reads per measured iteration; startup, rendering, and sidecar IO
-- stay outside it like the harness.
mkMain :: Link -> PairedSpec -> [Instr]
mkMain lk spec =
  validate
  ++ headers
  ++ [i64c 0, I_LocalSet (bSum np), i64c 0, I_LocalSet (bK np)]
  ++ [ I_Block BT_Empty
         [ I_Loop BT_Empty
             ( [ I_LocalGet (bK np)
               , I_LocalGet bW, I_LocalGet bN, I_I64Add, I_I64GeS
               , I_BrIf 1
               ]
               ++ seedFor np
               ++ [ I_LocalGet (bK np), I_LocalGet bW, I_I64LtS
                  , I_If BT_Empty
                      (evalKernel ++ [I_Call (fiKernel lk), I_Drop])
                      measured
                  ]
               ++ [ I_LocalGet (bK np), i64c 1, I_I64Add
                  , I_LocalSet (bK np), I_Br 0
                  ]
             )
         ]
       ]
  ++ checksumLine
  ++ exitWith lk 0
  where
    np = length (psParams spec)
    env = zip (map fst (psParams spec)) (map bP [0 ..])
    evalKernel = concatMap (genArg np env) (psArgs spec)
    validate =
      [ I_LocalGet bW, i64c 0, I_I64LtS, I_If BT_Empty (exitWith lk 1) []
      , I_LocalGet bN, i64c 0, I_I64LeS, I_If BT_Empty (exitWith lk 1) []
      ]
    headers =
      outLine fdStderr [SLit (ascii "benchmark "), SLit (ascii (psBench spec)), SLit (ascii "\n")]
      ++ outLine fdStderr [SLit (ascii "warmup "), SNum bW, SLit (ascii "\n")]
      ++ outLine fdStderr [SLit (ascii "iterations "), SNum bN, SLit (ascii "\n")]
      ++ outLine fdStderr [SLit (ascii "seed_base "), SNum bS, SLit (ascii "\n")]
    measured =
      clockTo (bT0 np)
      ++ evalKernel ++ [I_Call (fiKernel lk), I_LocalSet (bRes np)]
      ++ clockTo (bT1 np)
      ++ [ I_LocalGet (bT1 np), I_LocalGet (bT0 np), I_I64Sub
         , I_LocalSet (bTmp np)
         ]
      ++ outLine fdStdout [SNum (bSeed np), SLit (ascii " "), SNum (bRes np), SLit (ascii "\n")]
      ++ [ I_LocalGet (bK np), I_LocalGet bW, I_I64Sub, I_LocalSet (bAux np) ]
      ++ outLine fdStderr
           [ SLit (ascii "sample "), SNum (bAux np)
           , SLit (ascii " seed="), SNum (bSeed np)
           , SLit (ascii " result="), SNum (bRes np)
           , SLit (ascii " wall_ns="), SNum (bTmp np)
           , SLit (ascii "\n")
           ]
      ++ [ I_LocalGet (bSum np), i64c 1664525, I_I64Mul
         , I_LocalGet (bRes np), I_I64Add, i64c 1013904223, I_I64Add
         , I_LocalSet (bSum np)
         ]
    checksumLine =
      [ I_LocalGet (bSum np), i64c 0x7fffffff, I_I64And, I_LocalSet (bTmp np) ]
      ++ outLine fdStdout [SLit (ascii "checksum "), SNum (bTmp np), SLit (ascii "\n")]
    clockTo local =
      [ i32c (fromIntegral clockMonotonic), i64c 0, i32c (fromIntegral memClock)
      , I_Call (fiClock lk)
      ]
      ++ checkErrno lk
      ++ [i32c (fromIntegral memClock), I_I64Load 3 0, I_LocalSet local]
    outLine fd segs = beginLine ++ concatMap seg segs ++ flushLine lk fd
    seg (SLit bytes) = copyLitCur bytes
    seg (SNum local) = renderCur lk local

-- | One line segment: static bytes or a rendered i64 driver local.
data Seg = SLit [Word8] | SNum Word32 deriving (Eq, Show)

-- | The complete @_start@ body: prologue, split, walk, and main.
mkStart :: Link -> PairedSpec -> [Instr]
mkStart lk spec =
  mkPrologue lk spec ++ mkSplit lk ++ mkWalk lk spec ++ mkMain lk spec

-- | Link one really-compiled kernel module into a runnable WASI CLI
-- module: prepend the seven host imports (shifting existing function
-- indices), append four helpers plus @_start@, export @_start@ and
-- set it as the start function, and declare the fixed 2-page linear
-- memory. The kernel export (@main@) is preserved. Deterministic:
-- import order, type indices, and function order are fixed.
synthesizeWasiCli :: WasmModule -> PairedSpec -> Either String WasmModule
synthesizeWasiCli kmod spec = do
  kIdx <- case [i | ExpFunc name i <- wmExports kmod, name == "main"] of
    [i] -> Right i
    _ -> refuseWasi "kernel module has no single main export"
  sig <- case funcTypeOf kmod kIdx of
    Just s -> Right s
    Nothing -> refuseWasi "kernel main export has no signature"
  let np = length (psParams spec)
  case (ftParams sig, ftResults sig) of
    (ps, [VT_I64])
      | length ps == length (psArgs spec)
      , all (== VT_I64) ps -> Right ()
    _ -> refuseWasi
           ("kernel signature is not (i64 x "
            ++ show (length (psArgs spec)) ++ ") -> i64")
  let newImports = wasiImports ++ wmImports kmod
      flat0 = flattenTypes (wmTypes kmod)
      (extraImp, _) = assignImportTypes flat0 newImports
      shifted = shiftFuncIndices (fromIntegral (length wasiImports))
                  (kmod {wmImports = newImports})
      nk = length (wmFuncs kmod)
      lk =
        Link
          { fiSizes = 0
          , fiGet = 1
          , fiEnvSizes = 2
          , fiEnvGet = 3
          , fiWrite = 4
          , fiClock = 5
          , fiExit = 6
          , fiKernel = fromIntegral (length wasiImports) + kIdx
          , fiStrlen = fromIntegral (length wasiImports + nk)
          , fiParse = fromIntegral (length wasiImports + nk + 1)
          , fiRender = fromIntegral (length wasiImports + nk + 2)
          , fiWriteLine = fromIntegral (length wasiImports + nk + 3)
          , fiStart = fromIntegral (length wasiImports + nk + 4)
          }
      helpers =
        [ mkStrlen
        , mkParseDec lk
        , mkRenderI64
        , mkWriteLine lk
        ]
      baseGroups = wmTypes kmod ++ map (RecGroup . (: [])) extraImp
      (withHelpers, helperIdxs) = assignSigs baseGroups (map projSig helpers)
      (allGroups, startIdx) = addSig withHelpers sigStart
      startFunc =
        WasmFunc
          startIdx
          (replicate (fromIntegral nStartI32) VT_I32
            ++ replicate (fromIntegral (nStartLocals np - nStartI32)) VT_I64)
          (mkStart lk spec)
          "wasi_start"
      helperFuncs =
        [ WasmFunc idx locs body name
        | ((_, locs, body, name), idx) <- zip helpers helperIdxs
        ]
  Right
    shifted
      { wmTypes = allGroups
      , wmFuncs = wmFuncs shifted ++ helperFuncs ++ [startFunc]
      -- WASI Preview 1 hosts require the guest memory exported as
      -- @"memory"@, alongside the @_start@ command entry.
      -- See Note [WASI stdout/stderr/exitCode and _start in
      -- WasmGC] in 'MstgToWasmGc': a kernel using the print\\/exit
      -- lane already exports a synthetic @_start@ (and @"memory"@);
      -- drop those so the driver's own command entry is unique.
      , wmExports = [e | e <- wmExports shifted, exportNameOf e `notElem` ["_start", "memory"]]
          ++ [ExpMem "memory" 0, ExpFunc "_start" (fiStart lk)]
      , wmStart = Just (fiStart lk)
      , wmMems = [WasmMem wasiCliMemoryPages wasiCliMemoryPages]
      }
  where
    projSig (sig, _, _, _) = sig
    exportNameOf (ExpFunc n _) = n
    exportNameOf (ExpGlobal n _) = n
    exportNameOf (ExpMem n _) = n

-- | Append signatures with first-use deduplication, returning the
-- extended groups and one index per signature.
assignSigs :: [RecGroup] -> [FuncType] -> ([RecGroup], [Word32])
assignSigs groups sigs = go groups sigs
  where
    go gs [] = (gs, [])
    go gs (s : rest) =
      let (gs', i) = addSig gs s
          (gs'', is) = go gs' rest
       in (gs'', i : is)

-- | Resolve one signature to a flattened type index, appending a new
-- singleton group on first use.
addSig :: [RecGroup] -> FuncType -> ([RecGroup], Word32)
addSig groups sig = case findIndex isSig (flattenTypes groups) of
  Just i -> (groups, fromIntegral i)
  Nothing ->
    ( groups ++ [RecGroup [SubType True [] (CT_Func sig)]]
    , fromIntegral (length (flattenTypes groups))
    )
  where
    isSig sub = stComp sub == CT_Func sig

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

-- | Order-preserving de-duplication in one indexed pass:
-- first occurrences kept in order.  Output is identical to
-- @nub@ on the same input (See Note [B3 WasmGC Host FFI Perf]).
orderedNubB3 :: Ord a => [a] -> [a]
orderedNubB3 xs = reverse (snd (goNub (Set.empty, []) xs))
  where
    -- | Total strict dedup replacing the former 'Data.List.foldl''
    -- site; identical order-preserving output on every input.
    goNub :: Ord a => (Set.Set a, [a]) -> [a] -> (Set.Set a, [a])
    goNub !acc [] = acc
    goNub !acc (x : rest) = goNub (step acc x) rest
    step (seen, kept) x
      | Set.member x seen = (seen, kept)
      | otherwise = (Set.insert x seen, x : kept)

-- | Resolve a signature batch to flattened type indices in one
-- fused pass: the group table is indexed once into a 'Map',
-- new singleton groups accumulate via a difference list, and
-- each signature resolves with a single lookup.  Output is
-- identical to threading 'addSig' over the batch
-- (See Note [B3 WasmGC Host FFI Perf]).
addSigsB3 :: [RecGroup] -> [FuncType] -> ([RecGroup], [Word32])
addSigsB3 groups sigs = (groups ++ appended, reverse idxRev)
  where
    flatLen :: Int
    flatLen = length (flattenTypes groups)
    seed :: Map.Map String Word32
    seed = Map.fromListWith
      (\_ old -> old)
      [ (show sig', fromIntegral i)
      | (sub, i) <- zip (flattenTypes groups) [(0 :: Int) ..]
      , CT_Func sig' <- [stComp sub]
      ]
    (_, _, appDL, idxRev) = goSig (seed, flatLen, id, []) sigs
    -- | Total strict signature interning replacing the former
    -- 'Data.List.foldl'' site; identical groups and indices.
    goSig
      :: (Map.Map String Word32, Int, [RecGroup] -> [RecGroup], [Word32])
      -> [FuncType]
      -> (Map.Map String Word32, Int, [RecGroup] -> [RecGroup], [Word32])
    goSig !acc [] = acc
    goSig !acc (sig : rest) = goSig (step acc sig) rest
    appended :: [RecGroup]
    appended = appDL []
    step
      :: (Map.Map String Word32, Int, [RecGroup] -> [RecGroup], [Word32])
      -> FuncType
      -> (Map.Map String Word32, Int, [RecGroup] -> [RecGroup], [Word32])
    step (indexAcc, nextAcc, appAcc, iAcc) sig =
      case Map.lookup (show sig) indexAcc of
        Just i -> (indexAcc, nextAcc, appAcc, i : iAcc)
        Nothing ->
          ( Map.insert (show sig) (fromIntegral nextAcc) indexAcc
          , nextAcc + 1
          , appAcc . (RecGroup [SubType True [] (CT_Func sig)] :)
          , fromIntegral nextAcc : iAcc
          )

-- ---------------------------------------------------------------------------
-- Note [W275 direct .bmstg door in the WasmGC WASI driver]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The composable pipe door: raw @.bmstg@ bytes go straight to WasmGC
-- ('lowerBmstgBytes') with no text round-trip. Cheap fail-closed
-- pre-checks run BEFORE the thaw, so hostile sizes and unterminated
-- varint runs never reach the decoder: total length is capped at
-- 'maxBmstgDoorBytes' (the pipe-wide bound), the 8-byte magic must
-- match exactly, and any run of more than 'maxBmstgVarintRunB275'
-- consecutive continuation bytes is refused as an unterminated
-- varint bomb (canonical .bmstg varints are at most 10 bytes and
-- string payloads are hex/ASCII text, so real modules never approach
-- the cap). The thaw itself is the canonical door
-- ('roundTripBinaryBytes': thaw then demand re-freeze equality, which
-- refuses bad versions, truncation, trailing bytes and non-canonical
-- lengths). Lowering then compiles through the genuine
-- 'MstgToWasmGc.compileModule' pipeline, emits through the checked
-- 'WasmGcBinaryWriter.writeWasmEither' gate (See Note [Const varint
-- bounds in the WasmGC writer] in 'WasmGcBinaryWriter'), re-verifies
-- the bytes with 'WasmGcVerifier.verifyWasmGcBytes', and encodes a
-- second time demanding byte identity -- deterministic binary output
-- is checked, never assumed. Every refusal carries the
-- @refuse-wasmgc: wasi-driver: @ prefix and produces no bytes.
-- ---------------------------------------------------------------------------

-- | Pipe-wide @.bmstg@ input bound, in bytes.
maxBmstgDoorBytes :: Int
maxBmstgDoorBytes = 268435456

-- | Longest tolerated run of consecutive LEB128 continuation bytes.
maxBmstgVarintRunB275 :: Int
maxBmstgVarintRunB275 = 1024

-- | Pre-thaw door checks: size bound, exact magic, varint-run bound
-- (See Note [W275 direct .bmstg door in the WasmGC WASI driver]).
checkBmstgDoorBytes :: BS.ByteString -> Either String BS.ByteString
checkBmstgDoorBytes bs
  | BS.length bs > maxBmstgDoorBytes =
      refuseWasi ("bmstg door: input exceeds bound: " ++ show (BS.length bs))
  | not (binaryMagic `BS.isPrefixOf` bs) =
      refuseWasi "bmstg door: bad magic/version"
  | varintRunTooLong (BS.unpack bs) =
      refuseWasi "bmstg door: unterminated varint run exceeds bound"
  | otherwise = Right bs
  where
    varintRunTooLong = go 0
    go _ [] = False
    go run (b : rest)
      | b >= 0x80 = run + 1 > maxBmstgVarintRunB275 || go (run + 1) rest
      | otherwise = go 0 rest

-- | Find the entry bind by name (first match, producer order).
findDoorEntry :: MstgModule -> String -> Either String MstgIdent
findDoorEntry mm name =
  case [ binderIdent b | item <- mstgItems mm
                       , b <- boundBindersItem item
                       , miName (binderIdent b) == name ] of
    (ident : _) -> Right ident
    [] -> refuseWasi ("bmstg door: unknown entry: " ++ name)

-- | Lower one decoded module to verified, deterministic @.wasm@
-- bytes (See Note [W275 direct .bmstg door in the WasmGC WASI
-- driver]).
lowerMstgModuleBytes :: String -> MstgModule -> Either String BS.ByteString
lowerMstgModuleBytes entryName mm = do
  entry <- findDoorEntry mm entryName
  wmod <- compileModule wasmGcProfile mm entry
  bytes <- writeWasmEither wmod
  _ <- verifyWasmGcBytes bytes
  -- See Note [W278 canonical section spans at large scale] in
  -- 'WasmGcBinaryWriter': the emitted framing itself must walk
  -- canonically (ascending numbered sections, custom last, minimal
  -- LEB128 lengths) at any module scale, not only verify.
  _ <- either (refuseWasi . ("non-canonical sections: " ++)) Right
        (sectionSpansB278 bytes)
  bytes2 <- writeWasmEither wmod
  if bytes2 == bytes
    then Right bytes
    else refuseWasi "bmstg door: nondeterministic emission"

-- | Direct @.bmstg@ bytes to verified, deterministic @.wasm@ bytes
-- for the named entry (See Note [W275 direct .bmstg door in the
-- WasmGC WASI driver]).
lowerBmstgBytes :: String -> BS.ByteString -> Either String BS.ByteString
lowerBmstgBytes entryName bs = do
  checked <- checkBmstgDoorBytes bs
  mm <- either (Left . refuseMsg) Right (roundTripBinaryBytes checked)
  lowerMstgModuleBytes entryName mm
  where
    refuseMsg e = "refuse-wasmgc: wasi-driver: bmstg door: " ++ e



