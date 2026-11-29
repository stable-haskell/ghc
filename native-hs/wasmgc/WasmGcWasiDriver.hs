-- SPDX-License-Identifier: Apache-2.0
-- | WASI paired-CLI driver synthesis for the WasmGC backend.
--
-- Canonical benchmark drivers (@main = runBenchmark name prepare@)
-- reach this backend as ordinary linked MSTG: the pure kernel
-- closures (@fib@, @tak@, ...) lower through the genuine
-- 'MstgToWasmGc.compileModule' pipeline, while the 'BenchmarkHarness'
-- IO surface (@getArgs@, @hPutStr@, clocks, sidecar files) has no
-- GC-pure lowering. This module closes that gap without hand-coded
-- benchmark kernels (INV-TEST-004):
--
-- * 'analyzePairedDriver' reads the linked 'MstgModule' and proves it
--   is a harness driver: @main@ applies @BenchmarkHarness.runBenchmark@
--   to a benchmark name and a @prepare@ closure whose per-seed lambda
--   applies one module-local first-order @Int@ kernel to pure @Int@
--   argument expressions over harness integer parameters and the
--   seed. Parameter extraction matches the harness contract only
--   ('BenchmarkHarness.parseParam' with literal defaults, the
--   @maybe-read-lookup-pExtra@ shape with literal defaults); the
--   seed rule and every argument expression must be pure integer
--   arithmetic ('+,-,*,div,mod,quot,rem', literals, parameters,
--   seed). Anything else -- string parameters, real setup effects,
--   higher-order kernels, unlisted base calls -- refuses with
--   @refuse-wasmgc:@ and the caller falls back to the worker-entry
--   leg or an honest gap. No benchmark name, worker spelling, or
--   kernel constant is matched anywhere: the analysis is over MSTG
--   shapes, so any future program with the same shape pairs too.
-- * 'synthesizeWasiCli' links the really-compiled kernel 'WasmModule'
--   with the five @wasi_snapshot_preview1@ imports it names
--   (@args_sizes_get@, @args_get@, @fd_write@, @clock_time_get@,
--   @proc_exit@), one fixed 2-page linear memory (see Note [WASI
--   linear-memory operators] in 'WasmGcAst'), and a synthesized
--   @_start@ that replicates the harness driver exactly: the same
--   @--warmup@\/@--iterations@\/@--seed@\/@--key=value@ argv grammar
--   (including pairwise @--flag value@ splitting and the same
--   defaults), the same @seedFor@ schedule, per-iteration
--   @clock_time_get@ timing around the kernel call only, the same
--   @mix@\/@maskResult@ checksum, byte-identical stdout
--   (@s r@ lines plus @checksum c@), and the same sidecar @sample@
--   lines on stderr (the runner parses target metrics from stderr so
--   @--metrics-out@ argv stays identical on both sides).
--
-- Non-decimal @--key=value@ extras are refused at runtime (nonzero
-- exit, no stdout): the driver only models integer parameters, so a
-- string extra can never silently diverge from native. Every WASI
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
  ) where

import Data.Char (ord)
import Data.List (findIndex)
import Data.Word (Word32, Word8)

import MstgAst
import WasmGcAst
import WasmGcBinaryWriter (assignImportTypes)
import WasmGcTailAndWasiAst (shiftFuncIndices)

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
-- surface and Note [WASI paired-CLI memory map] below for layout.
-- ---------------------------------------------------------------------------

-- | The WASI Preview 1 host module name.
wasiImportModule :: String
wasiImportModule = "wasi_snapshot_preview1"

-- | The five WASI imports the synthesized @_start@ needs, in fixed
-- link order (indices 0..4).
wasiImportNames :: [String]
wasiImportNames =
  [ "args_sizes_get"
  , "args_get"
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
-- * @0x0010@ argv pointer array (64 slots, 256 B);
-- * @0x0200@ argv string buffer (8 KiB);
-- * @0x3000@ split-token array (128 @(ptr,len)@ entries, 1 KiB);
-- * @0x4000@ line buffer (256 B, one line at a time);
-- * @0x4100@ fd_write iov (8 B) plus nwritten cell (4 B);
-- * @0x4110@ clock_time_get result cell (8 B).
-- ---------------------------------------------------------------------------

memArgc, memBufSize, memArgv, memArgBuf, memTok, memLine, memIov, memClock :: Word32
memArgc = 0x0000
memBufSize = 0x0004
memArgv = 0x0010
memArgBuf = 0x0200
memTok = 0x3000
memLine = 0x4000
memIov = 0x4100
memClock = 0x4110

maxRawArgs :: Word32
maxRawArgs = 64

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
-- the module-local first-order @Int@ kernel to call per seed, the
-- harness integer parameters (name plus literal default), and one
-- argument expression per kernel parameter.
data PairedSpec = PairedSpec
  { psBench :: String
  , psKernel :: MstgIdent
  , psParams :: [(String, Integer)]
  , psArgs :: [IntExpr]
  } deriving (Eq, Show)

-- | Fail closed with the mandated WasmGC refusal prefix.
refuseWasi :: String -> Either String a
refuseWasi reason = Left ("refuse-wasmgc: wasi-driver: " ++ reason)

-- ---------------------------------------------------------------------------
-- MSTG driver analysis
-- ---------------------------------------------------------------------------

-- | Analysis values: harness integer parameters, the per-iteration
-- seed, integer literals, resolved integer expressions, and known
-- string literals (for statically-known selectors such as a
-- defaulted variant).
data Aval
  = AParam String
  | ASeed
  | ALit Integer
  | AExpr IntExpr
  | AStr String
  deriving (Eq, Show)

-- | The @BenchmarkHarness@ entry identity: module @BenchmarkHarness@,
-- the driver entry name. The harness ships with the suite (home
-- code, see the runner @--harness-dir@ wiring), so the module half
-- is exact; the unit half varies with the build and is ignored.
isHarnessIdent :: String -> MstgIdent -> Bool
isHarnessIdent name ident =
  miName ident == name && miModule ident == Just "BenchmarkHarness"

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

-- | Look up the string literal behind an argument: either a literal
-- argument or a variable bound by a top-level string item.
resolveString :: MstgModule -> MstgArg -> Either String String
resolveString _ (MLitArg (StringLit s)) = Right s
resolveString linked (MVarArg v) =
  case [ s | MStringItem b s <- mstgItems linked, binderIdent b == v ] of
    [s] -> Right s
    _ -> refuseWasi ("not a static string: " ++ miName v)
resolveString _ arg = refuseWasi ("not a static string argument: " ++ show arg)

-- | Analyze a linked module's entry closure into a driver spec. The
-- entry must apply @BenchmarkHarness.runBenchmark@ to a benchmark
-- name and a @prepare@ closure; @prepare@ must take the harness
-- parameters and return a per-seed lambda applying one module-local
-- first-order integer kernel to pure integer argument expressions.
-- Every other shape refuses with @refuse-wasmgc:@.
analyzePairedDriver :: MstgModule -> String -> Either String PairedSpec
analyzePairedDriver linked entryName = do
  mainBind <- case [ rhs | MBindGroup _ binds <- mstgItems linked
                        , MstgBind b rhs <- binds
                        , miName (binderIdent b) == entryName
                   ] of
    [rhs] -> Right rhs
    [] -> refuseWasi ("no entry bind: " ++ entryName)
    _ -> refuseWasi ("ambiguous entry bind: " ++ entryName)
  mainBody <- case mainBind of
    MClosure _ _ _ [] body _ _ -> Right body
    _ -> refuseWasi "entry is not a nullary closure"
  (bench, prepIdent) <- case mainBody of
    MApp f [nameArg, prepArg] | isHarnessIdent "runBenchmark" f -> do
      s <- resolveString linked nameArg
      p <- case prepArg of
        MVarArg v -> Right v
        _ -> refuseWasi "runBenchmark prepare is not a variable"
      Right (s, p)
    _ -> refuseWasi "entry is not a runBenchmark application"
  (_, prepRhs) <- findBind linked prepIdent
  (paramsBinder, prepBody) <- case prepRhs of
    MClosure _ _ _ [p] body _ _ -> Right (p, body)
    _ -> refuseWasi "prepare is not a single-argument closure"
  (spec, _) <- analyzePrepare linked bench prepIdent [(binderIdent paramsBinder, aParams)] prepBody
  Right spec
  where
    -- Marker value for the parameters record itself (never an
    -- integer; only its projections resolve).
    aParams = AStr "\0params\0"

-- | Analysis environment: identifier assignments.
type AEnv = [(MstgIdent, Aval)]

-- | Prepare-body walk: collect harness integer parameters from
-- @let@ bindings, then find the per-seed lambda. Returns the spec
-- plus the collected parameters.
analyzePrepare :: MstgModule -> String -> MstgIdent -> AEnv -> MstgExpr -> Either String (PairedSpec, [(String, Integer)])
analyzePrepare linked bench prepIdent env expr = walk env [] expr
  where
    -- MSTG is A-normal: the seed lambda is let-bound (or floated to
    -- top level), so the terminal expression is a variable or a
    -- @pure@\/@return@-wrapping of one. Resolve the variable to its
    -- single-argument closure -- first in the accumulated @let@
    -- binds, then at top level -- and analyze the closure body.
    walk e0 seen e = case e of
      MLet False binds body -> do
        (params, e1) <- processBinds e0 binds
        (spec, params') <- walk e1 (binds ++ seen) body
        Right (spec, params ++ params')
      MLetNoEscape False binds body -> do
        (params, e1) <- processBinds e0 binds
        (spec, params') <- walk e1 (binds ++ seen) body
        Right (spec, params ++ params')
      MTick _ ticked -> walk e0 seen ticked
      MVar v -> finishSeed e0 seen v
      MApp f [MVarArg v]
        | miName f `elem` ["pure", "return", "returnIO"] ->
            finishSeed e0 seen v
      MCon _ [MVarArg v] -> finishSeed e0 seen v
      _ -> refuseWasi "prepare body is not a supported driver shape"
    processBinds e0 [] = Right ([], e0)
    processBinds e0 (MstgBind b rhs : rest) = do
      (param, aval) <- analyzeBind linked e0 b rhs
      (params, e1) <- processBinds ((binderIdent b, aval) : e0) rest
      Right (maybe params (: params) param, e1)
    finishSeed e0 seen v =
      case [ (s, lamBody)
           | MstgBind b (MClosure _ _ _ [s] lamBody _ _) <- seen
           , binderIdent b == v
           ] of
        [(s, lamBody)] ->
          analyzeSeedLam linked bench prepIdent ((binderIdent s, ASeed) : e0) [] lamBody
        _ -> case findBind linked v of
          Right (_, MClosure _ _ _ [s] lamBody _ _) ->
            analyzeSeedLam linked bench prepIdent ((binderIdent s, ASeed) : e0) [] lamBody
          _ -> refuseWasi ("seed lambda is not a bound single-argument closure: " ++ miName v)

-- | One prepare-level @let@ binding: a harness integer parameter,
-- a pure integer temporary, or a floated seed lambda (recorded for
-- the terminal variable resolution).
analyzeBind :: MstgModule -> AEnv -> MstgBinder -> MstgRhs -> Either String (Maybe (String, Integer), Aval)
analyzeBind linked env binder rhs = case rhs of
  -- A saturated application binding is a thunk in STG: the
  -- @parseParam@ parameter shape lives under @MThunk@ (and, after
  -- MSTG optimization, under a nullary closure or single-entry
  -- RHS). Anything else pure falls through to 'analyzePure'.
  MThunk body -> bindBody body
  MClosure _ _ _ [] body _ _ -> bindBody body
  MSingleEntry body -> bindBody body
  MClosure _ _ _ [_] _ _ _ ->
    -- A floated function (such as the seed lambda itself): the
    -- terminal resolution looks it up by name.
    Right (Nothing, AStr "\0function\0")
  _ -> refuseWasi ("unsupported prepare binding: " ++ miName (binderIdent binder))
  where
    bindBody body = case body of
      MApp f [keyArg, MLitArg (NumberLit defText _)]
        | isHarnessIdent "parseParam" f -> do
            key <- resolveString linked keyArg
            def <- parseDriverInt defText
            Right (Just (key, def), AParam key)
      _ -> do
        aval <- analyzePure linked env body
        Right (Nothing, aval)

-- | Per-seed lambda analysis: @let@ temporaries, then one
-- application of a module-local first-order integer kernel. String
-- selectors over statically-known literals (a defaulted variant)
-- resolve to the matching arm; anything else refuses.
analyzeSeedLam :: MstgModule -> String -> MstgIdent -> AEnv -> [(String, Integer)] -> MstgExpr -> Either String (PairedSpec, [(String, Integer)])
analyzeSeedLam linked bench prepIdent env params expr = case expr of
  MLet False binds body -> do
    env' <- extendBinds env binds
    analyzeSeedLam linked bench prepIdent env' params body
  MLetNoEscape False binds body -> do
    env' <- extendBinds env binds
    analyzeSeedLam linked bench prepIdent env' params body
  MTick _ e -> analyzeSeedLam linked bench prepIdent env params e
  MApp kernel args -> finishKernel kernel args
  MCase scrut caseBinder _ alts -> case staticString scrut of
    Just choice -> case pickAlt choice alts of
      Just (altBinders, altBody) -> do
        scrutAval <- analyzePure linked env scrut
        let env' = [(binderIdent b, scrutAval) | b <- altBinders]
              ++ [(binderIdent caseBinder, scrutAval)] ++ env
        analyzeSeedLam linked bench prepIdent env' params altBody
      Nothing -> refuseWasi "no matching string arm in driver case"
    Nothing -> refuseWasi "non-static case in driver lambda"
  _ -> refuseWasi "seed lambda is not a kernel application"
  where
    extendBinds e0 [] = Right e0
    extendBinds e0 (MstgBind b rhs : rest) = do
      (_, aval) <- analyzeBind linked e0 b rhs
      extendBinds ((binderIdent b, aval) : e0) rest
    staticString (MVar v) = case lookup v env of
      Just (AStr s) -> Just s
      _ -> Nothing
    staticString _ = Nothing
    pickAlt _ [] = Nothing
    pickAlt choice (MstgAlt (MLitAlt (StringLit s)) binders body : _)
      | s == choice = Just (binders, body)
    pickAlt _ (MstgAlt MDefaultAlt binders body : _) = Just (binders, body)
    pickAlt choice (_ : rest) = pickAlt choice rest
    finishKernel kernel args = do
      (_, kernelRhs) <- findBind linked kernel
      kernelBinders <- case kernelRhs of
        MClosure _ _ _ binders _ _ _ -> Right binders
        _ -> refuseWasi ("kernel is not a closure: " ++ miName kernel)
      if kernel == prepIdent
        then refuseWasi "kernel is the prepare closure itself"
        else Right ()
      mapM_ requireIntRep kernelBinders
      if length args /= length kernelBinders
        then refuseWasi "kernel arity mismatch"
        else Right ()
      argExprs <- mapM (analyzeKernelArg env) args
      Right (PairedSpec bench kernel params argExprs, params)
    requireIntRep b = case binderReps b of
      [MstgRep "int"] -> Right ()
      reps -> refuseWasi ("kernel binder is not Int: " ++ show reps)
    analyzeKernelArg e (MVarArg v) = case lookup v e of
      Just (AParam name) -> Right (IEParam name)
      Just ASeed -> Right IESeed
      Just (ALit n) -> Right (IELit n)
      Just (AExpr x) -> Right x
      _ -> refuseWasi ("unresolved kernel argument: " ++ miName v)
    analyzeKernelArg _ (MLitArg (NumberLit text _)) = IELit <$> parseDriverInt text
    analyzeKernelArg _ _ = refuseWasi "non-integer kernel argument"

-- | Pure integer expression analysis: literals, variables,
-- machine primops, and the small closed family of base integer
-- operations. Constructor wrapping (@I#@) is transparent.
analyzePure :: MstgModule -> AEnv -> MstgExpr -> Either String Aval
analyzePure linked env expr = case expr of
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
    | miName con == "I#" -> analyzePure linked env (argToExpr x)
  MCase scrut caseBinder _ [MstgAlt (MDataAlt con) [xb] body]
    | miName con == "I#" -> do
        scrutAval <- analyzePure linked env scrut
        analyzePure linked ((binderIdent xb, scrutAval) : (binderIdent caseBinder, scrutAval) : env) body
  MTick _ e -> analyzePure linked env e
  _ -> refuseWasi "unsupported driver expression"
  where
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

-- ---------------------------------------------------------------------------
-- WASI import signatures
-- ---------------------------------------------------------------------------

-- | @args_sizes_get(argc_ptr, buf_len_ptr) -> errno@.
sigArgsSizesGet :: FuncType
sigArgsSizesGet = FuncType [VT_I32, VT_I32] [VT_I32]

-- | @args_get(argv_ptrs, argv_buf) -> errno@.
sigArgsGet :: FuncType
sigArgsGet = FuncType [VT_I32, VT_I32] [VT_I32]

-- | @fd_write(fd, iovs, iovs_len, nwritten_ptr) -> errno@.
sigFdWrite :: FuncType
sigFdWrite = FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]

-- | @clock_time_get(clockid, precision, time_ptr) -> errno@.
sigClockGet :: FuncType
sigClockGet = FuncType [VT_I32, VT_I64, VT_I32] [VT_I32]

-- | @proc_exit(code) -> ()@.
sigProcExit :: FuncType
sigProcExit = FuncType [VT_I32] []

-- | The five WASI imports in fixed link order.
wasiImports :: [WasmImport]
wasiImports =
  [ WasmImport wasiImportModule "args_sizes_get" sigArgsSizesGet
  , WasmImport wasiImportModule "args_get" sigArgsGet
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

-- | Resolved function indices in the final linked module: the five
-- WASI imports occupy 0..4, kernel functions follow, then the four
-- helpers, then @_start@.
data Link = Link
  { fiSizes :: Word32
  , fiGet :: Word32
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
  ++ [i64c 5, I_LocalSet bW, i64c 15, I_LocalSet bN, i64c 0, I_LocalSet bS]
  ++ concat
       [ [i64c def, I_LocalSet (bP j)]
       | (j, (_, def)) <- zip [0 ..] (psParams spec)
       ]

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
-- parameters, then unknown @--key value@ pairs (a decimal value is
-- ignored, anything else exits 1: string extras can never silently
-- diverge from native). Bare tokens are ignored like the harness
-- warning path.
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
      flagArm "--warmup" (withNext (storeParsed lk bW))
      ( flagArm "--iterations" (withNext (storeParsed lk bN))
        ( flagArm "--seed" (withNext (storeParsed lk bS))
          ( flagArm "--metrics-out" (withNext [])
            (paramsArm (psParams s) (unknownArm))
          )
        )
      )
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
-- module: prepend the five host imports (shifting existing function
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
          , fiWrite = 2
          , fiClock = 3
          , fiExit = 4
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
      , wmExports = wmExports shifted ++ [ExpMem "memory" 0, ExpFunc "_start" (fiStart lk)]
      , wmStart = Just (fiStart lk)
      , wmMems = [WasmMem wasiCliMemoryPages wasiCliMemoryPages]
      }
  where
    projSig (sig, _, _, _) = sig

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



