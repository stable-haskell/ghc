-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ScopedTypeVariables #-}
-- | Freeze/thaw/opt-pipe oracle suite for the LLVM bitcode backend.
--
-- Covers the Phase B thaw-and-opt-pipe slice: 'LlvmBitcodeWriter'
-- emission, 'LlvmBitcodeReader' thawing, 'BitcodeSexpr' text round
-- trips, 'BitcodeLinter' diagnostics, 'BitcodeOpt' pipeline passes
-- (@got-devirt@, @global-dce@), the @ghc-bc-pipe@ binary, and
-- real @MstgToLlvmBitcode --info-layout=got@ programs: each @.hs@
-- fragment is compiled by the configured producer to MSTG, bridged
-- back to JSTG in-process ('MstgBridge.toJstgDoc'), and lowered with
-- the driver's own @InfoGot@ lowering ('lowerDocWithLayoutTarget').
--
-- Build (remote; run from the worktree root):
--
-- @
-- GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- $GHC -O1 -Wall -Werror -threaded -rtsopts -outputdir /tmp/bitcode-pipe-build/obj \\
--   -inative-hs/llvm -inative-hs/codegen -inative-hs/mstg -inative-hs/jstg \\
--   -main-is Main native-hs/llvm/BitcodePipeCheck.hs \\
--   -o /tmp/bitcode-pipe-build/bin/bitcode-pipe-check
-- @
--
-- Runtime environment contract (tools are mandatory: the suite fails
-- loudly when any is absent):
--
-- * @LLVM_BIN@ (default
--   @/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin@)
--   provides @llvm-bcanalyzer@, @llvm-dis@ and @opt@. The @clang@
--   used to link @.bc@ is resolved by 'resolveClang': explicit
--   @LLVM_CLANG@, @CLANG@ or @CLANG_BIN@ (sibling @CLANG_BIN@
--   convention from @MstgToLlvmBitcodeCheck@) wins verbatim, else
--   @LLVM_BIN </> "clang"@ when that file exists, else the @CC@
--   program word when it names @clang@, else @findExecutable@
--   @"clang"@ on @PATH@. The pinned @llvm-21.1.8@ package ships no
--   @bin\/clang@ (@clang@ arrives via @clang-wrapper-21.1.8@ on
--   @PATH@), so the @PATH@ fallback is load-bearing inside
--   @nix develop@; when nothing resolves, the @LLVM_BIN@-derived
--   default is required as a tool and fails closed loudly.
-- * @BC_PIPE_BIN@: the @ghc-bc-pipe@ binary (no default).
-- * @MSTG_HS_PRODUCER@: space-separated producer template whose head
--   is the @stg-to-mstg@ binary; tail tokens are passed through with
--   @{hs}@ replaced by the fragment path. Flags the template omits
--   are supplied: @--target llvm-phaseB@, @--mstg-out DIR@,
--   explicit @-no-link@, @--ghc-libdir@, and a GHC @-O@ level
--   (default @-O2@; explicit template values always win). The @-O@
--   default is load-bearing, not cosmetic: without optimisation GHC
--   leaves class methods (@GHC.Internal.Num.-@, @<=@, ...) applied to
--   dictionaries, and single-module @InfoGot@ lowering supports no
--   external calls; @-O2@ specializes them to the covered instance
--   workers\/primops, matching the sibling @-O2@ oracles. The produced
--   @.mstg@ is bridged and lowered in-process (see
--   'buildRealProgram'); the @mstg-llvm-driver@ binary's
--   @--hs-producer@ round trip is deliberately not used (its
--   bare-template contract cannot satisfy the producer's required
--   output flags, and the driver only reads JSTG JSON).
-- * @MSTG_GHC_LIBDIR@: GHC libdir for the producer's GHC API session
--   (default: the pinned oracle libdir below; must exist).
-- * @MSTG_DRIVER_ARGS@ is accepted but unused (no driver subprocess).
-- * @TMPDIR@ overrides the scratch base; otherwise a fresh
--   @/tmp/bitcode-pipe-check-<n>@ directory is created.
-- * @timeout(1)@ must be on @PATH@; every external tool runs under it.
--
-- Pinned sibling APIs assumed (exact signatures):
--
-- * @thawBitcode :: ByteString -> Either String LlvmModule@
--   (@LlvmBitcodeReader@, sibling provider).
-- * @freezeBcSexpr :: LlvmModule -> ByteString@,
--   @thawBcSexpr :: ByteString -> Either String LlvmModule@
--   (@BitcodeSexpr@).
-- * @lintModule :: LlvmModule -> [LintIssue]@, @[]@ means clean
--   (@BitcodeLinter@; it flags pointer\/integer laundering casts and
--   structural defects such as prototype mismatches, dangling
--   'ValTmp' references, unterminated blocks and unknown labels).
-- * @runBitcodePipeline :: [String] -> LlvmModule
--     -> Either String (LlvmModule, OptStats)@ with
--   @optDevirtCount :: Int@ in @OptStats@ (@BitcodeOpt@).
-- * @thawText :: ByteString -> Either String MstgModule@
--   (@MstgCodec@: the producer's S-expression MSTG spelling).
-- * @toJstgDoc :: MstgModule -> Either String AstDoc@ (@MstgBridge@).
-- * @lowerDocWithLayoutTarget :: InfoLayout -> Maybe String
--   -> (String, String) -> InterfaceProtoMap -> Map String Sig
--   -> AstDoc -> Either String LlvmModule@ and
--   @resolveTargetLayout :: Maybe String
--   -> Either String (String, String)@ (@MstgToLlvmBitcode@: the exact
--   lowering entry the @mstg-llvm-driver@ single-module route uses).
-- * Pipeline pass names: @const@, @dce@, @got-devirt@, @global-dce@,
--   @all@.
-- * @ghc-bc-pipe@ CLI: @ghc-bc-pipe [--opt=SPEC]... [--lint]
--   [--in IN.bc] [-o OUT.bc]@ (stdin\/stdout by default), exit 0 on
--   success, never consulting @PATH@ for @clang@\/@opt@\/@python@.
--
-- Coverage plan (target: at least 450 assertions; every assertion is
-- one @PASS@\/@FAIL@ line through 'check', final line prints
-- @ASSERTIONS total=F failures=F@, exit 0 iff failures are 0):
--
-- * (a) ~34 synthetic 'LlvmModule's covering every emittable type and
--   instruction form: AST equality plus re-encode byte identity,
--   lint expectation, @llvm-bcanalyzer@ and @opt -passes=verify@
--   per module, plus function-count and symbol-presence spots.
-- * (b) S-expression freeze\/thaw round trip plus canonical
--   re-freeze identity on every (a) module and 'gotDemoModule'.
-- * (c) 'gotDemoModule' plus six real @--info-layout=got@ programs
--   (@fib@, @tak@, @collatz@, @adtTreeSum@, @listMapFold@,
--   @diamondLazy@, reusing the @MstgToLlvmBitcodeCheck@ source
--   fragments): each is compiled by the configured producer, bridged
--   via 'MstgBridge.toJstgDoc', and lowered with
--   'lowerDocWithLayoutTarget' under @InfoGot@ (see
--   'buildRealProgram'), then byte-identity thaw\/re-encode,
--   @llvm-bcanalyzer@, @opt -passes=verify@.
-- * (d) @runBitcodePipeline ["got-devirt"]@ on the GOT-indirect demo:
--   @devirtCount>0@, indirect call gone from @llvm-dis@ text with
--   direct \@entry_* calls present, lint clean, zero
--   @ptrtoint@\/@inttoptr@\/@ptr@-@bitcast@, @opt@ verify+O2 exit 0,
--   pre\/post @clang@ binaries agree on stdout and exit code.
-- * (e) @global-dce@ on the dead-atom module: @.bc@ strictly
--   shrinks, linked behaviour (exit code, stdout) unchanged.
-- * (f) live @ghc-bc-pipe --opt=all --lint@ pipeline into @clang@.
-- * (g) poisoned-@PATH@ run with logging @clang@\/@opt@\/@python3@\/
--   @python@ stubs: zero stub hits across three pipe modes.
-- * (h) negatives (corrupt magic, truncated input, two bad-abbrev
--   inputs, three garbage S-expressions all @Left@), five linter
--   plants all detected, and both opt passes preserving
--   lint-cleanliness over the GOT family.
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Control.Exception (ErrorCall, IOException, evaluate, try)
import Control.Monad (unless, when)
import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Directory
  ( Permissions (executable)
  , createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getPermissions
  , listDirectory
  , setPermissions
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>), takeExtension)
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (env), proc, readCreateProcessWithExitCode)
import MstgBridge (toJstgDoc)
import MstgCodec (thawText)
import MstgToLlvmBitcode
  ( InfoLayout (..)
  , lowerDocWithLayoutTarget
  , resolveTargetLayout
  )

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule, writeBitcodeFile)
import LlvmBitcodeReader (thawBitcode)
import BitcodeSexpr (freezeBcSexpr, thawBcSexpr)
import BitcodeLinter (LintIssue (..), lintModule)
import BitcodeOpt (OptStats (..), runBitcodePipeline)
import GotInfoLlvmEmitter
  ( gotDeadAtom
  , gotDemoModule
  , gotEntryNames
  , gotExpectedExit
  , gotProgramValues
  )

-- ---------------------------------------------------------------------------
-- * Harness
-- ---------------------------------------------------------------------------

-- | Shared suite context.
data Ctx = Ctx
  { ctxPass :: !(IORef Int)
  , ctxFail :: !(IORef Int)
  , ctxTmp :: !FilePath
  , ctxLlvmBin :: !FilePath
  , ctxTimeout :: !FilePath
  , ctxPipeBin :: !FilePath
  , ctxProducer :: ![String]
  , ctxClang :: !FilePath
  }

-- | Counted assertion: one @PASS@\/@FAIL@ line, failures also logged
-- to stderr.
check :: Ctx -> String -> Bool -> IO ()
check ctx label ok = do
  if ok
    then modifyIORef' (ctxPass ctx) (+ 1)
    else modifyIORef' (ctxFail ctx) (+ 1)
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  unless ok (hPutStrLn stderr ("FAILED: " ++ label))

-- Note [Narrowed exception gates]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- These gates used to catch 'SomeException', which also swallows
-- asynchronous exceptions. They now catch exactly the two synchronous
-- failure modes they guard: 'IOException' for external IO (files,
-- directories, spawned tools) and 'ErrorCall' for forced pure code
-- ('error' refusals in the writer, incomplete patterns under
-- 'evaluate'). Async exceptions propagate instead of becoming a
-- silent @False@. 'trySync' reports either mode as @Left@ with the
-- rendered exception; 'tryBool' and 'isLeftIO' fold both modes to
-- @False@.
trySync :: forall a. IO a -> IO (Either String a)
trySync act = do
  r <- try (try act :: IO (Either ErrorCall a))
    :: IO (Either IOException (Either ErrorCall a))
  case r of
    Right (Right a) -> return (Right a)
    Right (Left e) -> return (Left (show e))
    Left e -> return (Left (show e))

-- | Total assertion: exceptions become @False@ (still loud).
tryBool :: IO Bool -> IO Bool
tryBool act = do
  r <- trySync act
  case r of
    Right b -> return b
    Left _ -> return False

-- | True iff running the action yields @Left@ (exceptions count as
-- @False@, never as vacuous success).
isLeftIO :: IO (Either e a) -> IO Bool
isLeftIO act = do
  r <- trySync (fmap isLeft act)
  case r of
    Right True -> return True
    _ -> return False

-- | Environment lookup with a pinned default.
envDefault :: String -> String -> IO String
envDefault var def = do
  found <- lookupEnv var
  case found of
    Just value -> return value
    Nothing -> return def

-- | Mandatory environment variable (fails loudly when absent).
envRequired :: String -> IO String
envRequired var = do
  found <- lookupEnv var
  case found of
    Just value | not (null value) -> return value
    _ -> do
      hPutStrLn stderr ("missing required environment variable: " ++ var)
      putStrLn ("FAIL env present: " ++ var)
      exitFailure

-- | Run an external tool under @timeout(1)@ with an optional
-- environment override (used for the poisoned-@PATH@ proof).
runLine :: Ctx -> Maybe [(String, String)] -> Int -> FilePath -> [String]
        -> IO (ExitCode, String, String)
runLine ctx menv secs cmd args =
  readCreateProcessWithExitCode
    (proc (ctxTimeout ctx) (show secs : cmd : args)) { env = menv } ""

-- | Mandatory tool gate: counts a @PASS@ line, exits 1 on absence.
requireTool :: Ctx -> String -> FilePath -> IO ()
requireTool ctx label path = do
  ok <- doesFileExist path
  check ctx ("tool present: " ++ label) ok
  unless ok $ do
    hPutStrLn stderr ("missing tool for " ++ label ++ ": " ++ path)
    exitFailure

-- | Resolve the @clang@ binary used to link @.bc@ files.
--
-- Precedence: @LLVM_CLANG@, @CLANG@, @CLANG_BIN@ (explicit; honored
-- verbatim so a bogus value still fails closed at 'requireTool'),
-- then @LLVM_BIN \/<\/> "clang"@ when that file exists, then the
-- @CC@ program word when it names @clang@, then @findExecutable@
-- @"clang"@ on @PATH@. When nothing resolves, the @LLVM_BIN@-derived
-- default is returned so 'requireTool' fails closed loudly naming
-- the configured prefix path.
--
-- The @PATH@ fallback is load-bearing: the pinned @llvm-21.1.8@
-- package ships only LLVM tools (@opt@, @llvm-dis@,
-- @llvm-bcanalyzer@) while @clang@ arrives via
-- @clang-wrapper-21.1.8@ on @PATH@ (or @CC@\/@CLANG@), so requiring
-- @LLVM_BIN \/<\/> "clang"@ unconditionally breaks @nix develop@
-- shells.
resolveClang :: FilePath -> IO FilePath
resolveClang llvmBin = do
  mExplicit <- firstPresent ["LLVM_CLANG", "CLANG", "CLANG_BIN"]
  case mExplicit of
    Just explicit -> return explicit
    Nothing -> do
      let prefixed = llvmBin </> "clang"
      hasPrefixed <- doesFileExist prefixed
      if hasPrefixed
        then return prefixed
        else do
          mCc <- clangFromCc
          case mCc of
            Just ccPath -> return ccPath
            Nothing -> do
              mPath <- findExecutable "clang"
              case mPath of
                Just path -> return path
                Nothing -> return prefixed

-- | First non-empty value among the named environment variables.
firstPresent :: [String] -> IO (Maybe String)
firstPresent [] = return Nothing
firstPresent (var : vars) = do
  found <- lookupEnv var
  case found of
    Just value | not (null value) -> return (Just value)
    _ -> firstPresent vars

-- | The @CC@ program word, used only when it names @clang@
-- resolvable to an existing file or on @PATH@. Any other driver
-- (for example @gcc@) is ignored so a missing @clang@ still fails
-- closed loudly at 'requireTool'.
clangFromCc :: IO (Maybe FilePath)
clangFromCc = do
  found <- lookupEnv "CC"
  case found of
    Just cc -> case words cc of
      (prog : _) | "clang" `isInfixOf` prog -> do
        isFile <- doesFileExist prog
        if isFile
          then return (Just prog)
          else findExecutable prog
      _ -> return Nothing
    _ -> return Nothing

-- | Fresh scratch directory @base/stem-<n>@ for the first free @n@.
freshDir :: FilePath -> String -> IO FilePath
freshDir base stem = do
  createDirectoryIfMissing True base
  go (0 :: Int)
  where
    go n = do
      let dir = base </> (stem ++ "-" ++ show n)
      r <- try (createDirectory dir) :: IO (Either IOException ())
      case r of
        Right () -> return dir
        Left _ ->
          if n >= 999
            then fail "bitcode-pipe-check: no fresh scratch directory"
            else go (n + 1)

-- ---------------------------------------------------------------------------
-- * Synthetic modules, part 1: headers, globals, aliases
-- ---------------------------------------------------------------------------

i1, i8, i16, i32, i64 :: LlvmType
i1 = TyInt 1
i8 = TyInt 8
i16 = TyInt 16
i32 = TyInt 32
i64 = TyInt 64

dbl, flt, ptr :: LlvmType
dbl = TyDouble
flt = TyFloat
ptr = TyPtr

c64, c32 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)
c32 n = ValConst (ConstInt i32 n)

-- | External-linkage @ccc@ leaf with a single @entry@ block.
leaf :: String -> LlvmType -> [(LlvmType, [LlvmAttr])] -> [LlvmInst]
     -> LlvmFunc
leaf name ret params insts = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = ret
  , funParams = params
  , funRetAttrs = []
  , funAttrs = [ANounwind]
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just [LlvmBlock "entry" insts]
  }

mkMod :: String -> [LlvmGlobal] -> [LlvmAlias] -> [LlvmFunc] -> Bool
      -> LlvmModule
mkMod src gs as fs thin = LlvmModule
  { modTriple = "x86_64-unknown-linux-gnu"
  , modDataLayout = ""
  , modSourceFile = src
  , modGlobals = gs
  , modAliases = as
  , modFuncs = fs
  , modThinLtoSummary = thin
  }

glob :: String -> Linkage -> LlvmType -> Maybe LlvmConst -> LlvmGlobal
glob name linkage ty init_ = LlvmGlobal
  { globName = name
  , globLinkage = linkage
  , globVisibility = VDefault
  , globIsConst = False
  , globType = ty
  , globInit = init_
  , globSection = Nothing
  , globAlign = Nothing
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

cglob :: String -> Linkage -> LlvmType -> LlvmConst -> LlvmGlobal
cglob name linkage ty init_ = (glob name linkage ty (Just init_))
  { globIsConst = True }

modEmpty :: (String, LlvmModule)
modEmpty = ("empty", mkMod "empty" [] [] [] False)

modHeaders :: [(String, LlvmModule)]
modHeaders =
  [ ("header-triple", (mkMod "triple" [] [] [] False)
      { modTriple = "aarch64-apple-darwin" })
  , ("header-datalayout", (mkMod "datalayout" [] [] [] False)
      { modDataLayout = "e-m:e-i64:64-i128:128-n32:64-S128" })
  , ("header-source", mkMod "some-source-name" [] [] [] False)
  , ("header-thinlto", mkMod "thinlto" [] [] [] True)
  ]

strBytes :: String -> BS.ByteString
strBytes s = BS.pack (map (fromIntegral . fromEnum) s)

-- | Global/alias sweep: every linkage, visibility and @unnamed_addr@
-- spelling plus every constant form (cast-bearing: not lint-clean).
synGlobals :: (String, LlvmModule)
synGlobals = ("globals", mkMod "globals" globals aliases [castInstr] False)
  where
    globals =
      [ glob "g_i32ext" LExternal i32 Nothing
      , (glob "g_ptr" LExternal ptr Nothing)
          { globVisibility = VProtected }
      , (glob "g_avail" LAvailableExternally i32
          (Just (ConstInt i32 5)))
          { globVisibility = VHidden }
      , glob "g_linkonce_any" LLinkOnceAny i64
          (Just (ConstInt i64 1))
      , glob "g_linkonce_odr" LLinkOnceOdr i64
          (Just (ConstInt i64 2))
      , glob "g_weak_any" LWeakAny i64
          (Just (ConstInt i64 3))
      , glob "g_weak_odr" LWeakOdr i64
          (Just (ConstInt i64 4))
      , LlvmGlobal "g_append" LAppending VDefault False
          (TyArray 2 ptr)
          (Just (ConstArray
            [ConstGlobalAddr "g_ptr", ConstGlobalAddr "g_ptr"]))
          Nothing Nothing UANone []
      , (glob "g_common" LCommon i64 (Just (ConstInt i64 0))) { globAlign = Just 8 }
      , (glob "g_int" LInternal i64 (Just (ConstInt i64 0)))
          { globAlign = Just 8 }
      , LlvmGlobal "g_priv" LPrivate VDefault True (TyArray 5 i8)
          (Just (ConstCString (strBytes "abcd")))
          (Just "__DATA,__data") (Just 4) UANone []
      , glob "g_hidden" LInternal i32 (Just (ConstInt i32 6))
      , glob "g_protected" LInternal i32 (Just (ConstInt i32 7))
      , (glob "g_localaddr" LInternal i32 (Just (ConstInt i32 8)))
          { globUnnamedAddr = UALocal }
      , (glob "g_globaladdr" LInternal i32 (Just (ConstInt i32 9)))
          { globUnnamedAddr = UAGlobal }
      , cglob "g_cbig" LInternal (TyInt 128)
          (ConstInt (TyInt 128) (2 ^ (100 :: Int)))
      , cglob "g_cfloat" LInternal flt (ConstFloat 1.5)
      , cglob "g_cdouble" LInternal dbl (ConstDouble (-2.25))
      , cglob "g_cnull" LInternal i32 ConstNull
      , cglob "g_czero" LInternal i64 ConstNull
      , cglob "g_carr" LInternal (TyArray 4 i32)
          (ConstArray (map (ConstInt i32) [1, 2, 3, 4]))
      , cglob "g_cdata" LInternal (TyArray 4 i16)
          (ConstDataArray (TyArray 4 i16) [1, 2, 3, 4])
      , cglob "g_cvec" LInternal (TyVector 4 i32)
          (ConstVector (map (ConstInt i32) [4, 3, 2, 1]))
      , cglob "g_cstruct" LInternal (TyStruct False [i64, dbl])
          (ConstStruct [ConstInt i64 1, ConstDouble 2.0])
      , cglob "g_cstr" LInternal (TyArray 7 i8)
          (ConstCString (strBytes "hello!"))
      , cglob "g_cgep" LInternal ptr
          (ConstGep True TyPtr (ConstGlobalAddr "g_carr")
            [ConstInt i64 0])
      , cglob "g_cadd" LInternal i64
          (ConstAdd (ConstInt i64 40) (ConstInt i64 2))
      , cglob "g_csub" LInternal i64
          (ConstSub (ConstInt i64 44) (ConstInt i64 2))
      , cglob "g_cbitcast" LInternal ptr
          (ConstBitCast ptr (ConstGlobalAddr "g_carr"))
      ]
    aliases =
      [ LlvmAlias "a_int" LInternal VDefault i64 "g_int" UANone
      , LlvmAlias "a_priv" LPrivate VDefault i64 "g_int" UANone
      ]
    castInstr = leaf "uses_ptrtoint" i64 []
      [ ICast CPtrToInt (ValGlobal "g_ptr") i64
      , IRet (Just (i64, ValTmp 0))
      ]

-- ---------------------------------------------------------------------------
-- * Synthetic modules, part 2: binop, cast and compare sweeps
-- ---------------------------------------------------------------------------

-- | One binary-operator leaf per 'Binop' form (cast-free).
binopCases :: [(String, Binop, [OverflowFlag], LlvmType)]
binopCases =
  [ ("binop_add", BAdd, [], i64)
  , ("binop_sub", BSub, [NoSignedWrap], i64)
  , ("binop_mul", BMul, [NoUnsignedWrap], i64)
  , ("binop_udiv", BUDiv, [], i64)
  , ("binop_sdiv", BSDiv, [], i64)
  , ("binop_urem", BURem, [], i64)
  , ("binop_srem", BSRem, [], i64)
  , ("binop_shl", BShl, [NoUnsignedWrap, NoSignedWrap], i64)
  , ("binop_lshr", BLShr, [Exact], i64)
  , ("binop_ashr", BAShr, [Exact], i64)
  , ("binop_and", BAnd, [], i64)
  , ("binop_or", BOr, [], i64)
  , ("binop_xor", BXor, [], i64)
  , ("binop_fadd", BFAdd, [], dbl)
  , ("binop_fsub", BFSub, [], dbl)
  , ("binop_fmul", BFMul, [], dbl)
  , ("binop_fdiv", BFDiv, [], dbl)
  , ("binop_frem", BFRem, [], dbl)
  ]

modBinop :: (String, LlvmModule)
modBinop = ("binop", mkMod "binop" [] [] funcs False)
  where
    funcs = map mkBinop binopCases
    mkBinop (name, op, flags, ty) =
      leaf name ty [(ty, []), (ty, [])]
        [ IBinop op flags ty (ValArg 0) (ValArg 1)
        , IRet (Just (ty, ValTmp 0))
        ]

-- | One cast leaf per 'CastOp' form (cast-bearing: not lint-clean).
castCases :: [(String, CastOp, LlvmValue, LlvmType)]
castCases =
  [ ("cast_trunc", CTrunc, c64 70000, i32)
  , ("cast_zext", CZExt, c32 7, i64)
  , ("cast_sext", CSExt, c32 7, i64)
  , ("cast_fptrunc", CFPTrunc, ValConst (ConstDouble 2.0), flt)
  , ("cast_fpext", CFPExt, ValConst (ConstFloat 1.5), dbl)
  , ("cast_fptoui", CFPToUI, ValConst (ConstDouble 2.0), i32)
  , ("cast_fptosi", CFPToSI, ValConst (ConstDouble 2.0), i64)
  , ("cast_uitofp", CUIToFP, c32 7, flt)
  , ("cast_sitofp", CSIToFP, c64 7, dbl)
  , ("cast_ptrtoint", CPtrToInt, ValGlobal "cast_ptr", i64)
  , ("cast_inttoptr", CIntToPtr, c64 0, ptr)
  , ("cast_bitcast", CBitCast, c64 7, dbl)
  ]

modCast :: (String, LlvmModule)
modCast = ("cast", mkMod "cast" [glob "cast_ptr" LExternal ptr Nothing] []
  (map mkCast castCases) False)
  where
    mkCast (name, op, operand, dest) =
      leaf name dest [] [ICast op operand dest, IRet (Just (dest, ValTmp 0))]

-- | Integer and floating-point comparison sweeps (cast-free).
icmpCases :: [(String, ICmpPred)]
icmpCases =
  [ ("icmp_eq", ICmpEq), ("icmp_ne", ICmpNe)
  , ("icmp_ugt", ICmpUgt), ("icmp_uge", ICmpUge)
  , ("icmp_ult", ICmpUlt), ("icmp_ule", ICmpUle)
  , ("icmp_sgt", ICmpSgt), ("icmp_sge", ICmpSge)
  , ("icmp_slt", ICmpSlt), ("icmp_sle", ICmpSle)
  ]

fcmpCases :: [(String, FCmpPred)]
fcmpCases =
  [ ("fcmp_false", FCmpFalse), ("fcmp_oeq", FCmpOeq)
  , ("fcmp_ogt", FCmpOgt), ("fcmp_oge", FCmpOge)
  , ("fcmp_olt", FCmpOlt), ("fcmp_ole", FCmpOle)
  , ("fcmp_one", FCmpOne), ("fcmp_ord", FCmpOrd)
  , ("fcmp_ueq", FCmpUeq), ("fcmp_ugt", FCmpUgt)
  , ("fcmp_uge", FCmpUge), ("fcmp_ult", FCmpUlt)
  , ("fcmp_ule", FCmpUle), ("fcmp_une", FCmpUne)
  , ("fcmp_uno", FCmpUno), ("fcmp_true", FCmpTrue)
  ]

modCmp :: (String, LlvmModule)
modCmp = ("cmp", mkMod "cmp" [] [] (iclos ++ fclos) False)
  where
    iclos = map mkI icmpCases
    fclos = map mkF fcmpCases
    mkI (name, pred_) = leaf name i1 [(i64, []), (i64, [])]
      [ ICmp pred_ i64 (ValArg 0) (ValArg 1)
      , IRet (Just (i1, ValTmp 0))
      ]
    mkF (name, pred_) = leaf name i1 [(dbl, []), (dbl, [])]
      [ FCmp pred_ dbl (ValArg 0) (ValArg 1)
      , IRet (Just (i1, ValTmp 0))
      ]

-- ---------------------------------------------------------------------------
-- * Synthetic modules, part 3: memory, aggregate and control sweeps
-- ---------------------------------------------------------------------------

-- | Atomic RMW operation sweep: one leaf per 'RMWOp' form.
rmwCases :: [(String, RMWOp)]
rmwCases =
  [ ("rmw_xchg", RMWXchg), ("rmw_add", RMWAdd), ("rmw_sub", RMWSub)
  , ("rmw_and", RMWAnd), ("rmw_nand", RMWNand), ("rmw_or", RMWOr)
  , ("rmw_xor", RMWXor), ("rmw_max", RMWMax), ("rmw_min", RMWMin)
  , ("rmw_umax", RMWUMax), ("rmw_umin", RMWUMin)
  ]

modMem :: (String, LlvmModule)
modMem = ("mem", mkMod "mem" [] [] funcs False)
  where
    funcs =
      [ leaf "mem_gep_load" i64 [(ptr, [ANonNull]), (i64, [])]
        [ IGetElementPtr True (TyArray 100 i64) (ValArg 0)
            [c64 0, ValArg 1]
        , ILoad i64 (ValTmp 0) (Just 8) False
        , IRet (Just (i64, ValTmp 1))
        ]
      , leaf "mem_volatile" i64 []
        [ IAlloca i64 (c64 1) (Just 8)
        , IStore (c64 7) (ValTmp 0) (Just 8) False
        , ILoad i64 (ValTmp 0) (Just 8) True
        , IRet (Just (i64, ValTmp 1))
        ]
      , leaf "mem_atomic_ldst" i64 [(ptr, [])]
        [ ILoadAtomic i64 (ValArg 0) 8 AOSeqCst SyncSystem
        , IStoreAtomic (ValTmp 0) (ValArg 0) 8 AOSeqCst SyncSystem
        , IRet (Just (i64, ValTmp 0))
        ]
      , leaf "mem_fences" i64 []
        [ IFence AOSeqCst SyncSystem
        , IFence AOAcquire SyncSingleThread
        , IRet (Just (i64, c64 0))
        ]
      , leaf "mem_release" i64 [(ptr, [])]
        [ IStoreAtomic (c64 1) (ValArg 0) 8 AORelease SyncSystem
        , IRet (Just (i64, c64 0))
        ]
      , leaf "mem_acqrel_fence" i64 []
        [ IFence AOAcqRel SyncSingleThread
        , IFence AORelease SyncSystem
        , IRet (Just (i64, c64 0))
        ]
      , leaf "mem_cmpxchg" i64 [(ptr, [])]
        [ ICmpXchg True (ValArg 0) (c64 1) (c64 2)
            AOSeqCst AOMonotonic SyncSingleThread (Just 8)
        , IExtractValue (ValTmp 0) [0]
        , IRet (Just (i64, ValTmp 1))
        ]
      , leaf "mem_rmw_add" i64 [(ptr, [])]
        [ IAtomicRMW RMWAdd (ValArg 0) (c64 1)
            AOSeqCst SyncSystem True (Just 8)
        , IRet (Just (i64, ValTmp 0))
        ]
      ] ++ map mkRmw rmwCases
    mkRmw (name, op) = leaf name i64 [(ptr, [])]
      [ IAtomicRMW op (ValArg 0) (c64 1) AOMonotonic SyncSystem False
          (Just 8)
      , IRet (Just (i64, ValTmp 0))
      ]

vec4 :: LlvmType
vec4 = TyVector 4 i32

struct3 :: LlvmType
struct3 = TyStruct False [i64, i64, dbl]

modAgg :: (String, LlvmModule)
modAgg = ("agg", mkMod "agg" [] [] (callee : funcs) False)
  where
    callee = LlvmFunc
      { funName = "agg_callee"
      , funLinkage = LExternal
      , funVisibility = VDefault
      , funCallConv = CCC
      , funRetType = i64
      , funParams = [(i64, [])]
      , funRetAttrs = []
      , funAttrs = []
      , funSection = Nothing
      , funAlign = Nothing
      , funUnnamedAddr = UANone
      , funPrefixData = Nothing
      , funBody = Nothing
      }
    funcs =
      [ leaf "agg_select" i64 [(i1, []), (i64, []), (i64, [])]
        [ ISelect i64 (ValArg 0) (ValArg 1) (ValArg 2)
        , IRet (Just (i64, ValTmp 0))
        ]
      , leaf "agg_fneg" dbl [(dbl, [])]
        [ IFNeg dbl (ValArg 0)
        , IRet (Just (dbl, ValTmp 0))
        ]
      , leaf "agg_extractvalue" i64 [(struct3, [])]
        [ IExtractValue (ValArg 0) [1]
        , IRet (Just (i64, ValTmp 0))
        ]
      , leaf "agg_insertvalue" struct3 [(struct3, []), (i64, [])]
        [ IInsertValue (ValArg 0) (ValArg 1) [0]
        , IRet (Just (struct3, ValTmp 0))
        ]
      , leaf "agg_extractelement" i32 [(vec4, []), (i32, [])]
        [ IExtractElement (ValArg 0) (ValArg 1)
        , IRet (Just (i32, ValTmp 0))
        ]
      , leaf "agg_insertelement" vec4 [(vec4, []), (i32, []), (i32, [])]
        [ IInsertElement (ValArg 0) (ValArg 1) (ValArg 2)
        , IRet (Just (vec4, ValTmp 0))
        ]
      , leaf "agg_shuffle" vec4 [(vec4, []), (vec4, [])]
        [ IShuffleVector (ValArg 0) (ValArg 1) mask
        , IRet (Just (vec4, ValTmp 0))
        ]
      , leaf "agg_undefarg" i64 []
        [ ICall TailNone CCC (TyFun i64 [i64] False)
            (ValGlobal "agg_callee") [ValConst ConstUndef] []
        , IRet (Just (i64, ValTmp 0))
        ]
      ]
    mask = ValConst (ConstVector
      [ConstInt i32 3, ConstInt i32 2, ConstInt i32 1, ConstInt i32 0])

-- | Control flow: branches, switch, calls with every tail marker and
-- calling convention, void return and unreachable blocks.
modCtrl :: (String, LlvmModule)
modCtrl = ("ctrl", mkMod "ctrl" [] [] (decls ++ funcs) False)
  where
    decls =
      [ LlvmFunc
        { funName = "llvm.ctlz.i64"
        , funLinkage = LExternal
        , funVisibility = VDefault
        , funCallConv = CCC
        , funRetType = i64
        , funParams = [(i64, []), (i1, [AImmarg])]
        , funRetAttrs = []
        , funAttrs = []
        , funSection = Nothing
        , funAlign = Nothing
        , funUnnamedAddr = UANone
        , funPrefixData = Nothing
        , funBody = Nothing
        }
      ]
    six = replicate 6 i64
    funcs =
      [ LlvmFunc
        { funName = "ctrl_loop"
        , funLinkage = LExternal
        , funVisibility = VDefault
        , funCallConv = CCC
        , funRetType = i64
        , funParams = [(i64, [])]
        , funRetAttrs = []
        , funAttrs = [ANounwind]
        , funSection = Nothing
        , funAlign = Nothing
        , funUnnamedAddr = UANone
        , funPrefixData = Nothing
        , funBody = Just
            [ LlvmBlock "entry" [IBr "bb1"]
            , LlvmBlock "bb1"
              [ IPhi i64 [(c64 0, "entry"), (ValTmp 2, "bb1")]
              , IPhi i64 [(c64 0, "entry"), (ValTmp 3, "bb1")]
              , IBinop BAdd [] i64 (ValTmp 0) (ValTmp 1)
              , IBinop BAdd [] i64 (ValTmp 1) (c64 1)
              , ICmp ICmpUlt i64 (ValTmp 3) (ValArg 0)
              , ICondBr (ValTmp 4) "bb1" "bb2"
              ]
            , LlvmBlock "bb2" [IRet (Just (i64, ValTmp 2))]
            ]
        }
      , LlvmFunc
        { funName = "ctrl_switch"
        , funLinkage = LExternal
        , funVisibility = VDefault
        , funCallConv = CCC
        , funRetType = i32
        , funParams = [(i32, [])]
        , funRetAttrs = []
        , funAttrs = [ANounwind]
        , funSection = Nothing
        , funAlign = Nothing
        , funUnnamedAddr = UANone
        , funPrefixData = Nothing
        , funBody = Just
            [ LlvmBlock "entry"
              [ ISwitch i32 (ValArg 0) "bb3"
                [(ConstInt i32 1, "bb1"), (ConstInt i32 2, "bb2")]
              ]
            , LlvmBlock "bb1" [IRet (Just (i32, c32 10))]
            , LlvmBlock "bb2" [IRet (Just (i32, c32 20))]
            , LlvmBlock "bb3" [IRet (Just (i32, c32 0))]
            ]
        }
      , (leaf "ctrl_ghc" i64 (map (, []) six)
        [ ICmp ICmpEq i64 (ValArg 0) (c64 3)
        , ICondBr (ValTmp 0) "bb1" "bb2"
        ])
        { funCallConv = CCGhc
        , funBody = Just
            [ LlvmBlock "entry"
              [ ICmp ICmpEq i64 (ValArg 0) (c64 3)
              , ICondBr (ValTmp 0) "bb1" "bb2"
              ]
            , LlvmBlock "bb1" [IRet (Just (i64, ValArg 1))]
            , LlvmBlock "bb2"
              [ ICall TailMustTail CCGhc (TyFun i64 six False)
                  (ValGlobal "ctrl_ghc")
                  [ValArg 0, ValArg 1, ValArg 2, ValArg 3, ValArg 4, ValArg 5]
                  []
              , IRet (Just (i64, ValTmp 1))
              ]
            ]
        }
      , (leaf "ctrl_tail" i32 [(i32, [])]
        [IRet (Just (i32, ValArg 0))]) { funCallConv = CCTail }
      , (leaf "ctrl_fast" i64 [(i64, [])]
        [ IBinop BAdd [] i64 (ValArg 0) (c64 1)
        , IRet (Just (i64, ValTmp 0))
        ])
        { funCallConv = CCFast, funLinkage = LInternal }
      , (leaf "ctrl_othercc" i64 [(i64, [])]
        [IRet (Just (i64, ValArg 0))])
        { funCallConv = CCOther 9 }
      , (leaf "ctrl_caller" i64 [(i64, [])]
        [ ICall TailCall CCFast (TyFun i64 [i64] False)
            (ValGlobal "ctrl_fast") [ValArg 0] []
        , ICall TailNoTail CCC (TyFun i64 [i64, i1] False)
            (ValGlobal "llvm.ctlz.i64") [ValTmp 0, ValConst (ConstInt i1 0)]
            []
        , IRet (Just (i64, ValTmp 1))
        ])
        { funPrefixData = Just (i64, ConstInt i64 57005) }
      , leaf "ctrl_void" TyVoid [] [IRet Nothing]
      , LlvmFunc
        { funName = "ctrl_unreachable"
        , funLinkage = LExternal
        , funVisibility = VDefault
        , funCallConv = CCC
        , funRetType = TyVoid
        , funParams = []
        , funRetAttrs = []
        , funAttrs = [ANounwind]
        , funSection = Nothing
        , funAlign = Nothing
        , funUnnamedAddr = UANone
        , funPrefixData = Nothing
        , funBody = Just
            [ LlvmBlock "entry" [IRet Nothing]
            , LlvmBlock "bb1" [IUnreachable]
            ]
        }
      ]

-- ---------------------------------------------------------------------------
-- * Synthetic modules, part 4: attributes, types, linkage
-- ---------------------------------------------------------------------------

-- | Single-function module carrying one function-position attribute.
funcAttrMod :: String -> LlvmAttr -> (String, LlvmModule)
funcAttrMod name attr =
  ( "attr-" ++ name
  , mkMod ("attr-" ++ name) [] []
      [(leaf ("attr_" ++ name) i64 [(i64, [])]
        [ IBinop BAdd [] i64 (ValArg 0) (c64 1)
        , IRet (Just (i64, ValTmp 0))
        ]) { funAttrs = [attr] }] False)

-- | Single-function module carrying one parameter-position attribute.
paramAttrMod :: String -> LlvmAttr -> (String, LlvmModule)
paramAttrMod name attr =
  ( "attr-" ++ name
  , mkMod ("attr-" ++ name) [] []
      [leaf ("attr_" ++ name) i32 [(ptr, [attr])]
        [IRet (Just (i32, c32 0))]] False)

-- | Single-function module carrying one return-position attribute.
retAttrMod :: String -> LlvmAttr -> (String, LlvmModule)
retAttrMod name attr =
  ( "attr-" ++ name
  , mkMod ("attr-" ++ name) [] []
      [(leaf ("attr_" ++ name) i32 [(i32, [])]
        [IRet (Just (i32, ValArg 0))]) { funRetAttrs = [attr] }] False)

modAttrs :: [(String, LlvmModule)]
modAttrs =
  [ funcAttrMod "nounwind" ANounwind
  , ("attr-noreturn", mkMod "attr-noreturn" [] []
      [(leaf "attr_noreturn" TyVoid []
        [IUnreachable]) { funAttrs = [ANoreturn] }] False)
  , funcAttrMod "noinline" ANoInline
  , funcAttrMod "alwaysinline" AAlwaysInline
  , funcAttrMod "uwtable" (AUwtable 2)
  , funcAttrMod "readonly" AReadOnly
  , funcAttrMod "readnone" AReadNone
  , funcAttrMod "writeonly" AWriteOnly
  , funcAttrMod "nofree" ANoFree
  , funcAttrMod "willreturn" AWillReturn
  , funcAttrMod "speculatable" ASpeculatable
  , funcAttrMod "nosync" ANosync
  , funcAttrMod "nocallback" ANoCallback
  , paramAttrMod "noalias" ANoAlias
  , paramAttrMod "nonnull" ANonNull
  , paramAttrMod "capturesnone" ACapturesNone
  , paramAttrMod "align8" (AAlign 8)
  , retAttrMod "zeroext" AZeroExt
  , retAttrMod "signext" ASignExt
  ]

-- | Type-form coverage: address spaces, struct return, vararg, odd
-- widths, packed/nested aggregates, void and float returns.
modTypes :: (String, LlvmModule)
modTypes = ("types", mkMod "types" globals [] (decls ++ funcs) False)
  where
    globals =
      [ glob "ty_ptraddr" LExternal (TyPtrAddr 1) Nothing
      , cglob "ty_packed" LInternal (TyStruct True [i8, i32])
          (ConstStruct [ConstInt (TyInt 8) 1, ConstInt i32 2])
      , cglob "ty_nested" LInternal
          (TyStruct False [i64, TyStruct False [i32, i32]])
          (ConstStruct [ConstInt i64 9
            , ConstStruct [ConstInt i32 1, ConstInt i32 2]])
      ]
    decls =
      [ LlvmFunc
        { funName = "ty_vararg"
        , funLinkage = LExternal
        , funVisibility = VDefault
        , funCallConv = CCC
        , funRetType = i32
        , funParams = [(ptr, [])]
        , funRetAttrs = []
        , funAttrs = []
        , funSection = Nothing
        , funAlign = Nothing
        , funUnnamedAddr = UANone
        , funPrefixData = Nothing
        , funBody = Nothing
        }
      ]
    smallStruct = TyStruct False [i64, i64]
    funcs =
      [ leaf "ty_ptraddr_id" (TyPtrAddr 1) [(TyPtrAddr 1, [])]
        [IRet (Just (TyPtrAddr 1, ValArg 0))]
      , leaf "ty_structret" smallStruct [(i64, [])]
        [ IInsertValue (ValConstTy smallStruct ConstUndef) (ValArg 0) [0]
        , IRet (Just (smallStruct, ValTmp 0))
        ]
      , leaf "ty_vararg_caller" i32 []
        [ ICall TailNone CCC (TyFun i32 [ptr] True)
            (ValGlobal "ty_vararg") [ValConst ConstNull] []
        , IRet (Just (i32, ValTmp 0))
        ]
      , leaf "ty_void" TyVoid [] [IRet Nothing]
      , leaf "ty_oddwidth" (TyInt 17) [((TyInt 17), [])]
        [IRet (Just (TyInt 17, ValArg 0))]
      , leaf "ty_floatret" flt []
        [IRet (Just (flt, ValConst (ConstFloat 0.5)))]
      ]

-- | Function-linkage sweep: every legal function linkage spelling,
-- plus section, alignment, @unnamed_addr@ and prefix-data forms.
modLinkage :: (String, LlvmModule)
modLinkage = ("linkage", mkMod "linkage" [] [] (decls ++ funcs) False)
  where
    decl f name linkage = f
      { funName = name, funLinkage = linkage, funBody = Nothing }
    base = leaf "base" i64 [(i64, [])]
      [IRet (Just (i64, ValArg 0))]
    decls =
      [ (base
        { funName = "decl_avail"
        , funParams = [(i64, [])]
        , funLinkage = LAvailableExternally
        })
      , decl (base
        { funName = "decl_extweak"
        , funParams = [(i64, [])]
        }) "decl_extweak" LExternalWeak
      ]
    funcs =
      [ base { funName = "l_external" }
      , (base { funName = "l_internal" }) { funLinkage = LInternal }
      , (base { funName = "l_private" }) { funLinkage = LPrivate }
      , (base { funName = "l_linkonce" }) { funLinkage = LLinkOnceOdr }
      , (base { funName = "l_weak" }) { funLinkage = LWeakOdr }
      , (base { funName = "l_section" })
        { funSection = Just "__TEXT,__text"
        , funAlign = Just 16
        , funUnnamedAddr = UAGlobal
        }
      , (base { funName = "l_prefix" })
        { funPrefixData = Just (i64, ConstInt i64 57005) }
      , leaf "l_main" i64 []
        [ ICall TailNone CCC (TyFun i64 [i64] False)
            (ValGlobal "l_internal") [c64 41] []
        , IRet (Just (i64, ValTmp 0))
        ]
      ]

-- ---------------------------------------------------------------------------
-- * Batteries: round trip, S-expression, lint, external tools
-- ---------------------------------------------------------------------------

-- | Encode, thaw and re-encode: AST equality plus byte identity.
-- Always emits exactly two assertions; returns the thawed module.
roundtripModule :: Ctx -> String -> LlvmModule -> IO (Maybe LlvmModule)
roundtripModule ctx name m = do
  ebs <- try (do
      let bs = encodeModule m
      _ <- evaluate (BS.length bs)
      return bs) :: IO (Either ErrorCall BS.ByteString)
  case ebs of
    Left err -> do
      hPutStrLn stderr ("encode failed for " ++ name ++ ": " ++ show err)
      failBoth
      return Nothing
    Right bs -> do
      em <- try (evaluate (thawBitcode bs))
        :: IO (Either ErrorCall (Either String LlvmModule))
      case em of
        Left err -> do
          hPutStrLn stderr ("thaw crashed on " ++ name ++ ": " ++ show err)
          failBoth
          return Nothing
        Right (Left err) -> do
          hPutStrLn stderr ("thaw refused " ++ name ++ ": " ++ err)
          failBoth
          return Nothing
        Right (Right m') -> do
          eqOk <- tryBool (evaluate (m' == m))
          check ctx (name ++ ": AST equality after thaw") eqOk
          reOk <- tryBool (do
            let bs2 = encodeModule m'
            _ <- evaluate (BS.length bs2)
            return (bs2 == bs))
          check ctx (name ++ ": re-encode byte identity") reOk
          return (Just m')
  where
    failBoth = do
      check ctx (name ++ ": AST equality after thaw") False
      check ctx (name ++ ": re-encode byte identity") False

-- | S-expression freeze\/thaw round trip plus canonical re-freeze.
sexprModule :: Ctx -> String -> LlvmModule -> IO ()
sexprModule ctx name m = do
  es <- try (do
      let s = freezeBcSexpr m
      _ <- evaluate (BS.length s)
      return s) :: IO (Either ErrorCall BS.ByteString)
  case es of
    Left err -> do
      hPutStrLn stderr ("freeze failed for " ++ name ++ ": " ++ show err)
      check ctx (name ++ ": sexpr freeze/thaw roundtrip") False
      check ctx (name ++ ": sexpr canonical re-freeze") False
    Right s -> do
      rt <- tryBool (evaluate (thawBcSexpr s == Right m))
      check ctx (name ++ ": sexpr freeze/thaw roundtrip") rt
      cf <- tryBool
        (evaluate (fmap freezeBcSexpr (thawBcSexpr s) == Right s))
      check ctx (name ++ ": sexpr canonical re-freeze") cf

-- | Lint expectation: clean modules must report @[]@, cast-bearing
-- modules must be flagged.
lintBattery :: Ctx -> String -> LlvmModule -> Bool -> IO ()
lintBattery ctx name m expectClean = do
  r <- try (evaluate (lintModule m)) :: IO (Either ErrorCall [LintIssue])
  case r of
    Left err -> do
      hPutStrLn stderr ("lint crashed on " ++ name ++ ": " ++ show err)
      check ctx (name ++ ": lint expectation") False
    Right diags ->
      if expectClean
        then do
          unless (null diags)
            (hPutStrLn stderr (unlines (("lint " ++ name) : map show diags)))
          check ctx (name ++ ": lint clean") (null diags)
        else check ctx (name ++ ": lint flags casts") (not (null diags))

-- | External oracles per module: @llvm-bcanalyzer@ and
-- @opt -passes=verify,default<O2>@ (exit status only).
extBattery :: Ctx -> String -> LlvmModule -> IO ()
extBattery ctx name m = do
  let bc = ctxTmp ctx </> ("syn-" ++ name ++ ".bc")
  w <- trySync (writeBitcodeFile bc m)
  case w of
    Left err -> do
      hPutStrLn stderr ("write failed for " ++ name ++ ": " ++ err)
      check ctx (name ++ ": llvm-bcanalyzer") False
      check ctx (name ++ ": opt verify+O2") False
    Right () -> do
      (c1, _, e1) <- runLine ctx Nothing 120
        (ctxLlvmBin ctx </> "llvm-bcanalyzer") [bc]
      check ctx (name ++ ": llvm-bcanalyzer") (c1 == ExitSuccess)
      when (c1 /= ExitSuccess) (hPutStrLn stderr (take 500 e1))
      (c2, _, e2) <- runLine ctx Nothing 180
        (ctxLlvmBin ctx </> "opt")
        ["-passes=verify,default<O2>", "-disable-output", bc]
      check ctx (name ++ ": opt verify+O2") (c2 == ExitSuccess)
      when (c2 /= ExitSuccess) (hPutStrLn stderr (take 500 e2))

-- | @llvm-dis@ must accept the emitted bitcode.
disBattery :: Ctx -> String -> IO ()
disBattery ctx name = do
  let bc = ctxTmp ctx </> ("syn-" ++ name ++ ".bc")
      ll = ctxTmp ctx </> ("syn-" ++ name ++ ".ll")
  (code, _, err) <- runLine ctx Nothing 120
    (ctxLlvmBin ctx </> "llvm-dis") ["-o", ll, bc]
  check ctx (name ++ ": llvm-dis") (code == ExitSuccess)
  when (code /= ExitSuccess) (hPutStrLn stderr (take 500 err))

-- | Function-count and symbol-presence spots on the thawed module.
spotFuncs :: Ctx -> String -> Maybe LlvmModule -> [String] -> IO ()
spotFuncs ctx name mm expected = case mm of
  Nothing -> do
    check ctx (name ++ ": function count") False
    mapM_ (\f -> check ctx (name ++ ": keeps " ++ f) False) expected
  Just m' -> do
    let got = map funName (modFuncs m')
    check ctx (name ++ ": function count") (length got == length expected)
    mapM_ (\f -> check ctx (name ++ ": keeps " ++ f) (f `elem` got))
      expected

data SynMod = SynMod
  { synName :: String
  , synMod :: LlvmModule
  , synClean :: Bool
  , synFuncs :: [String]
  , synDis :: Bool
  }

fst3 :: (a, b, c, d) -> a
fst3 (a, _, _, _) = a

allSynthetic :: [SynMod]
allSynthetic =
  [ SynMod "empty" (snd modEmpty) True [] False
  ]
  ++ map (\(n, m) -> SynMod n m True [] False) modHeaders
  ++ [ SynMod "globals" (snd synGlobals) False ["uses_ptrtoint"] True
     , SynMod "binop" (snd modBinop) True (map fst3 binopCases) True
     , SynMod "cast" (snd modCast) False (map fst3 castCases) True
     , SynMod "cmp" (snd modCmp) True
         (map fst icmpCases ++ map fst fcmpCases) True
     , SynMod "mem" (snd modMem) True
         (memNames ++ map fst rmwCases) True
     , SynMod "agg" (snd modAgg) True
         ("agg_callee" : aggNames) True
     , SynMod "ctrl" (snd modCtrl) True
         ("llvm.ctlz.i64" : ctrlNames) True
     , SynMod "types" (snd modTypes) True
         ("ty_vararg" : typeNames) True
     , SynMod "linkage" (snd modLinkage) True
         (declNames ++ linkNames) True
     ]
  ++ map (\(n, m) -> SynMod n m True [funcNameOf m] False) modAttrs
  where
    memNames =
      [ "mem_gep_load", "mem_volatile", "mem_atomic_ldst", "mem_fences"
      , "mem_release", "mem_acqrel_fence", "mem_cmpxchg", "mem_rmw_add"
      ]
    aggNames =
      [ "agg_select", "agg_fneg", "agg_extractvalue", "agg_insertvalue"
      , "agg_extractelement", "agg_insertelement", "agg_shuffle"
      , "agg_undefarg"
      ]
    ctrlNames =
      [ "ctrl_loop", "ctrl_switch", "ctrl_ghc", "ctrl_tail", "ctrl_fast"
      , "ctrl_othercc", "ctrl_caller", "ctrl_void", "ctrl_unreachable"
      ]
    typeNames =
      [ "ty_ptraddr_id", "ty_structret", "ty_vararg_caller", "ty_void"
      , "ty_oddwidth", "ty_floatret"
      ]
    declNames = ["decl_avail", "decl_extweak"]
    linkNames =
      [ "l_external", "l_internal", "l_private", "l_linkonce", "l_weak"
      , "l_section", "l_prefix", "l_main"
      ]
    funcNameOf m = case modFuncs m of
      (f : _) -> funName f
      [] -> ""

-- | Section (a): every synthetic module through the full battery.
sectionA :: Ctx -> IO ()
sectionA ctx = mapM_ runOne allSynthetic
  where
    runOne sm = do
      mm <- roundtripModule ctx (synName sm) (synMod sm)
      lintBattery ctx (synName sm) (synMod sm) (synClean sm)
      extBattery ctx (synName sm) (synMod sm)
      when (synDis sm) (disBattery ctx (synName sm))
      spotFuncs ctx (synName sm) mm (synFuncs sm)

-- ---------------------------------------------------------------------------
-- * Section (b): S-expression batteries
-- ---------------------------------------------------------------------------

-- | Freeze\/thaw round trip plus canonical re-freeze identity over
-- every (a) module and 'gotDemoModule'.
sectionB :: Ctx -> IO ()
sectionB ctx = do
  mapM_ (\sm -> sexprModule ctx (synName sm) (synMod sm)) allSynthetic
  sexprModule ctx "got-demo" gotDemoModule

-- ---------------------------------------------------------------------------
-- * Section (c): real --info-layout=got programs
-- ---------------------------------------------------------------------------

-- | Haskell sources reusing the @MstgToLlvmBitcodeCheck@ fragments
-- (scalar, ADT and sharing fixtures), one standalone @Main@ per
-- program so the driver lowers each with @--info-layout=got@.
fibProg :: (String, String)
fibProg = ("fib", unlines
  [ "module Main (main) where"
  , ""
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , ""
  , "main :: IO ()"
  , "main = print (fib 25)"
  ])

takProg :: (String, String)
takProg = ("tak", unlines
  [ "module Main (main) where"
  , ""
  , "tak :: Int -> Int -> Int -> Int"
  , "tak x y z"
  , "  | x <= y    = z"
  , "  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , ""
  , "main :: IO ()"
  , "main = print (tak 21 14 7)"
  ])

collatzProg :: (String, String)
collatzProg = ("collatz", unlines
  [ "module Main (main) where"
  , ""
  , "collatz :: Int -> Int"
  , "collatz = go 0"
  , "  where"
  , "    go acc 1 = acc"
  , "    go acc n"
  , "      | even n    = go (acc + 1) (n `div` 2)"
  , "      | otherwise = go (acc + 1) (3 * n + 1)"
  , ""
  , "main :: IO ()"
  , "main = print (collatz 27)"
  ])

adtTreeSumProg :: (String, String)
adtTreeSumProg = ("adtTreeSum", unlines
  [ "module Main (main) where"
  , ""
  , "data Tree = Leaf Int | Node Tree Tree"
  , ""
  , "treeSum :: Tree -> Int"
  , "treeSum (Leaf n) = n"
  , "treeSum (Node l r) = treeSum l + treeSum r"
  , ""
  , "sampleTree :: Tree"
  , "sampleTree = Node (Leaf 10) (Node (Leaf 20) (Node (Leaf 30) (Leaf 40)))"
  , ""
  , "main :: IO ()"
  , "main = print (treeSum sampleTree)"
  ])

listMapFoldProg :: (String, String)
listMapFoldProg = ("listMapFold", unlines
  [ "module Main (main) where"
  , ""
  , "listTest :: Int"
  , "listTest = foldr (+) 0 (filter even (map (* 3) [1 .. 10000]))"
  , ""
  , "main :: IO ()"
  , "main = print listTest"
  ])

diamondLazyProg :: (String, String)
diamondLazyProg = ("diamondLazy", unlines
  [ "module Main (main) where"
  , ""
  , "import Data.IORef"
  , "import System.IO.Unsafe (unsafePerformIO)"
  , ""
  , "counter :: IORef Int"
  , "counter = unsafePerformIO (newIORef 0)"
  , "{-# NOINLINE counter #-}"
  , ""
  , "expensive :: Int"
  , "expensive = unsafePerformIO (modifyIORef' counter (+ 1) >> return (sum [1 .. 1000000]))"
  , "{-# NOINLINE expensive #-}"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  let d = expensive + expensive"
  , "  print (d + d)"
  , "  print =<< readIORef counter"
  ])

realPrograms :: [(String, String)]
realPrograms =
  [ fibProg, takProg, collatzProg
  , adtTreeSumProg, listMapFoldProg, diamondLazyProg
  ]

-- | Producer argv for one fragment: the template tail (with @{hs}@
-- replaced by the fragment path) plus every required flag the
-- template omits. Explicit template values always win, mirroring
-- 'resolveClang': @--target@ (default @llvm-phaseB@, the backend
-- under test), @--mstg-out DIR@, explicit @-no-link@,
-- @--ghc-libdir@, and a GHC optimisation level (default @-O2@; see
-- the @MSTG_HS_PRODUCER@ contract above). All are existing producer
-- flags; nothing new.
producerArgv :: [String] -> FilePath -> FilePath -> FilePath -> [String]
producerArgv tmpl hs mstgDir lib =
  [hs] ++ map substitute tmpl
    ++ (if hasTarget then [] else ["--target", "llvm-phaseB"])
    ++ (if hasOut then [] else ["--mstg-out", mstgDir])
    ++ (if hasLink then [] else ["-no-link"])
    ++ (if hasLibdir then [] else ["--ghc-libdir", lib])
    ++ (if hasOpt then [] else ["-O2"])
  where
    substitute "{hs}" = hs
    substitute tok = tok
    hasTarget = "--target" `elem` tmpl
    hasOut =
      any (`elem` tmpl) ["--mstg-out", "--bmstg-out", "-ddump-mstg-core"]
    hasLink = any (`elem` tmpl) ["-link", "-no-link"]
    hasLibdir = "--ghc-libdir" `elem` tmpl
    hasOpt = any isOptLevel tmpl
    -- | Mirrors @StgToMstgDriver.isOptArg@: the argv spellings that
    -- select a GHC optimisation level. Anything else (notably
    -- @-optc-O2@, a C-compiler flag) selects no level.
    isOptLevel a = a == "-O"
      || (take 2 a == "-O" && all (`elem` ['0' .. '9']) (drop 2 a)
        && length a > 2)

-- | Pinned GHC libdir for the producer's GHC API session, honoring
-- explicit @MSTG_GHC_LIBDIR@. The pinned @ghc-jvm-native-oracle-9.14@
-- package keeps @lib@ directly under its store prefix.
producerLibdir :: IO FilePath
producerLibdir = do
  found <- lookupEnv "MSTG_GHC_LIBDIR"
  case found of
    Just dir | not (null dir) -> return dir
    _ -> return
      "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"

-- | Lower the producer's @.mstg@ output to @.bc@ with the exact
-- single-module @InfoGot@ lowering the @mstg-llvm-driver@ uses
-- ('lowerDocWithLayoutTarget' under 'resolveTargetLayout' with no
-- overrides). Every failure is loud on stderr and @Left@; success
-- writes @bc@ (a torn write would fail the byte-identity check that
-- follows, never a silent pass).
lowerMstg :: FilePath -> FilePath -> IO (Either String ())
lowerMstg mstgDir bc = do
  entries <- try (listDirectory mstgDir) :: IO (Either IOException [FilePath])
  case entries of
    Left ioErr ->
      shout ("cannot list producer output dir: " ++ show ioErr)
    Right files -> case [f | f <- files, takeExtension f == ".mstg"] of
      [single] -> do
        ebs <- try (BS.readFile (mstgDir </> single))
          :: IO (Either IOException BS.ByteString)
        case ebs of
          Left ioErr -> shout ("cannot read " ++ single ++ ": " ++ show ioErr)
          Right blob -> case thawText blob of
            Left err -> shout ("MSTG thaw failed for " ++ single ++ ": " ++ err)
            Right mm -> case toJstgDoc mm of
              Left err ->
                shout ("MSTG->JSTG bridge failed for " ++ single ++ ": " ++ err)
              Right doc -> case resolveTargetLayout Nothing of
                Left err -> shout ("target resolution failed: " ++ err)
                Right target ->
                  case lowerDocWithLayoutTarget
                      InfoGot Nothing target Map.empty Map.empty doc of
                    Left err ->
                      shout ("InfoGot lowering failed for " ++ single
                        ++ ": " ++ err)
                    Right modul -> do
                      let out = encodeModule modul
                      _ <- evaluate (BS.length out)
                      eWrite <- try (BS.writeFile bc out)
                        :: IO (Either IOException ())
                      case eWrite of
                        Left ioErr ->
                          shout ("cannot write .bc: " ++ show ioErr)
                        Right () -> return (Right ())
      schemas ->
        shout ("expected exactly one .mstg in producer output dir, found: "
          ++ show schemas)
  where
    shout msg = do
      hPutStrLn stderr ("real program build: " ++ take 1000 msg)
      return (Left msg)

-- | Build one real program to @.bc@: run the configured producer
-- binary with working flags ('producerArgv'), then bridge and lower
-- in-process ('lowerMstg'). The @mstg-llvm-driver@ binary's
-- @--hs-producer@ round trip is deliberately not used: with a bare
-- template the driver passes the producer no output flags (the
-- producer requires @--mstg-out@\/@--bmstg-out@\/@-ddump-mstg-core@)
-- and the driver only reads JSTG JSON, which the producer never
-- writes. The compilation itself stays genuine: real @.hs@, real
-- producer binary, real 'MstgCodec' thaw, real 'MstgBridge', and the
-- driver's own @InfoGot@ lowering entry. Returns the thawed module
-- on success.
buildRealProgram :: Ctx -> (String, String)
                -> IO (Maybe (String, LlvmModule))
buildRealProgram ctx (name, src) = do
  let dir = ctxTmp ctx </> ("prog-" ++ name)
      hs = dir </> "Main.hs"
      mstgDir = dir </> "mstg-out"
      bc = ctxTmp ctx </> (name ++ ".bc")
  createDirectoryIfMissing True dir
  createDirectoryIfMissing True mstgDir
  writeFile hs src
  eBuilt <- case ctxProducer ctx of
    [] -> do
      hPutStrLn stderr "real program build: empty hs producer template"
      return (Left "empty hs producer template" :: Either String ())
    (producerBin : tmpl) -> do
      lib <- producerLibdir
      libOk <- doesDirectoryExist lib
      if not libOk
        then do
          hPutStrLn stderr
            ("real program build: missing GHC libdir for the producer: "
              ++ lib)
          return (Left ("missing GHC libdir: " ++ lib))
        else do
          (code, _, err) <- runLine ctx Nothing 600 producerBin
            (producerArgv tmpl hs mstgDir lib)
          case code of
            ExitFailure n -> do
              hPutStrLn stderr
                ("real program build: producer failed (exit " ++ show n
                  ++ "):\n" ++ take 1000 err)
              return (Left ("producer exit " ++ show n))
            ExitSuccess -> lowerMstg mstgDir bc
  case eBuilt of
    Left _ -> do
      check ctx ("real " ++ name ++ ": info-layout=got .bc builds") False
      return Nothing
    Right () -> do
      check ctx ("real " ++ name ++ ": info-layout=got .bc builds") True
      ebs <- try (BS.readFile bc) :: IO (Either IOException BS.ByteString)
      case ebs of
        Left ioErr -> do
          hPutStrLn stderr ("read failed for " ++ bc ++ ": " ++ show ioErr)
          check ctx ("real " ++ name ++ ": thaw/encode byte identity") False
          check ctx ("real " ++ name ++ ": llvm-bcanalyzer") False
          check ctx ("real " ++ name ++ ": opt verify+O2") False
          return Nothing
        Right fileBs -> do
          identOk <- tryBool (do
            m <- case thawBitcode fileBs of
              Left thawErr -> fail thawErr
              Right m -> return m
            _ <- evaluate (BS.length (encodeModule m))
            return (encodeModule m == fileBs))
          check ctx ("real " ++ name ++ ": thaw/encode byte identity")
            identOk
          (c1, _, e1) <- runLine ctx Nothing 120
            (ctxLlvmBin ctx </> "llvm-bcanalyzer") [bc]
          check ctx ("real " ++ name ++ ": llvm-bcanalyzer")
            (c1 == ExitSuccess)
          when (c1 /= ExitSuccess) (hPutStrLn stderr (take 500 e1))
          (c2, _, e2) <- runLine ctx Nothing 180
            (ctxLlvmBin ctx </> "opt")
            ["-passes=verify,default<O2>", "-disable-output", bc]
          check ctx ("real " ++ name ++ ": opt verify+O2")
            (c2 == ExitSuccess)
          when (c2 /= ExitSuccess) (hPutStrLn stderr (take 500 e2))
          case thawBitcode fileBs of
            Left _ -> return Nothing
            Right m -> return (Just (name, m))

-- | Section (c): 'gotDemoModule' contract plus the six real
-- @--info-layout=got@ programs. Returns thawed real modules for the
-- preservation loop in section (h).
sectionC :: Ctx -> IO [(String, LlvmModule)]
sectionC ctx = do
  check ctx "got-demo: three live entries"
    (gotEntryNames == ["entry_thunkDiamond", "entry_mapSum", "entry_treeEval"])
  check ctx "got-demo: dead atom name" (gotDeadAtom == "dead_closure_atom")
  check ctx "got-demo: program values" (gotProgramValues == [84, 24, 7])
  check ctx "got-demo: expected exit" (gotExpectedExit == 4)
  lintBattery ctx "got-demo" gotDemoModule True
  extBattery ctx "got-demo" gotDemoModule
  disBattery ctx "got-demo"
  mms <- mapM (buildRealProgram ctx) realPrograms
  return [pair | Just pair <- mms]

-- ---------------------------------------------------------------------------
-- * Pipeline helpers (sections d/e)
-- ---------------------------------------------------------------------------

-- | Run a named bitcode pipeline in-process; exceptions and @Left@
-- both surface as @Nothing@ (loudly).
runPipe :: Ctx -> String -> [String] -> LlvmModule -> IO (Maybe (LlvmModule, OptStats))
runPipe _ctx label passes m = do
  r <- try (evaluate (runBitcodePipeline passes m))
    :: IO (Either ErrorCall (Either String (LlvmModule, OptStats)))
  case r of
    Left err -> do
      hPutStrLn stderr ("pipeline " ++ label ++ " crashed: " ++ show err)
      return Nothing
    Right (Left err) -> do
      hPutStrLn stderr ("pipeline " ++ label ++ " refused: " ++ err)
      return Nothing
    Right (Right pair) -> return (Just pair)

-- | Write a module and return its byte size (0 on failure, loudly).
writeSized :: Ctx -> FilePath -> LlvmModule -> IO Int
writeSized _ctx path m = do
  w <- trySync (do
      let bs = encodeModule m
      _ <- evaluate (BS.length bs)
      BS.writeFile path bs
      return (BS.length bs))
  case w of
    Left err -> do
      hPutStrLn stderr ("write failed for " ++ path ++ ": " ++ err)
      return 0
    Right n -> return n

-- | @llvm-dis@ a @.bc@ file to text (empty on failure, loudly).
disText :: Ctx -> FilePath -> FilePath -> IO String
disText ctx bc ll = do
  (code, _, err) <- runLine ctx Nothing 120
    (ctxLlvmBin ctx </> "llvm-dis") ["-o", ll, bc]
  when (code /= ExitSuccess) (hPutStrLn stderr (take 500 err))
  exists <- doesFileExist ll
  if code == ExitSuccess && exists
    then readFile ll
    else return ""

-- | Link a @.bc@ file with @clang -O2@ and run it: exit code plus
-- stdout. Exit code @-1@ marks a link failure (loudly).
clangRun :: Ctx -> FilePath -> FilePath -> IO (Int, String)
clangRun ctx bc exe = do
  (lc, _, lerr) <- runLine ctx Nothing 300
    (ctxClang ctx) ["-O2", bc, "-o", exe]
  if lc /= ExitSuccess
    then do
      hPutStrLn stderr ("clang link failed for " ++ bc ++ ": " ++ take 500 lerr)
      return (-1, "")
    else do
      (rc, out, _) <- runLine ctx Nothing 60 exe []
      case rc of
        ExitSuccess -> return (0, out)
        ExitFailure n -> return (n, out)

-- | Zero pointer\/integer laundering in disassembled text.
castAudit :: Ctx -> String -> String -> IO ()
castAudit ctx name ll = do
  let lns = lines ll
      has needle l = needle `isInfixOf` l
      ptrtoints = length (filter (has "ptrtoint") lns)
      inttoptrs = length (filter (has "inttoptr") lns)
      ptrBitcasts =
        length (filter (\l -> has "bitcast" l && has "ptr" l) lns)
  check ctx (name ++ ": zero ptrtoint") (ptrtoints == 0)
  check ctx (name ++ ": zero inttoptr") (inttoptrs == 0)
  check ctx (name ++ ": zero pointer bitcasts") (ptrBitcasts == 0)

-- ---------------------------------------------------------------------------
-- * Section (d): got-devirt
-- ---------------------------------------------------------------------------

-- | @runBitcodePipeline ["got-devirt"]@ on the GOT-indirect demo:
-- devirtualization count, textual evidence, lint cleanliness, zero
-- casts, @opt@ verification and preserved execution behaviour.
sectionD :: Ctx -> IO ()
sectionD ctx = do
  let preBc = ctxTmp ctx </> "devirt-pre.bc"
      postBc = ctxTmp ctx </> "devirt-post.bc"
      postLl = ctxTmp ctx </> "devirt-post.ll"
      preExe = ctxTmp ctx </> "devirt-pre"
      postExe = ctxTmp ctx </> "devirt-post"
      label = "devirt"
  _ <- writeSized ctx preBc gotDemoModule
  mPair <- runPipe ctx label ["got-devirt"] gotDemoModule
  case mPair of
    Nothing -> do
      check ctx (label ++ ": pipeline succeeds") False
      check ctx (label ++ ": devirtCount>0") False
      check ctx (label ++ ": lint clean") False
    Just (optM, stats) -> do
      check ctx (label ++ ": pipeline succeeds") True
      nDevirt <- tryBool (evaluate (optDevirtCount stats > 0))
      check ctx (label ++ ": devirtCount>0") nDevirt
      lintBattery ctx label optM True
      _ <- writeSized ctx postBc optM
      postText <- disText ctx postBc postLl
      check ctx (label ++ ": indirect fastcc-i64 call gone")
        (not ("= call fastcc i64 %" `isInfixOf` postText))
      check ctx (label ++ ": direct @entry_ call present")
        ("call fastcc i64 @entry_" `isInfixOf` postText)
      castAudit ctx label postText
      (vc, _, verr) <- runLine ctx Nothing 180
        (ctxLlvmBin ctx </> "opt")
        ["-passes=verify,default<O2>", "-disable-output", postBc]
      check ctx (label ++ ": opt verify+O2") (vc == ExitSuccess)
      when (vc /= ExitSuccess) (hPutStrLn stderr (take 500 verr))
      (preCode, preOut) <- clangRun ctx preBc preExe
      (postCode, postOut) <- clangRun ctx postBc postExe
      check ctx (label ++ ": pre binary links") (preCode >= 0)
      check ctx (label ++ ": post binary links") (postCode >= 0)
      check ctx (label ++ ": pre exit code") (preCode == gotExpectedExit)
      check ctx (label ++ ": post exit code") (postCode == gotExpectedExit)
      check ctx (label ++ ": stdout identical") (preOut == postOut)

-- ---------------------------------------------------------------------------
-- * Section (e): dead-symbol elimination
-- ---------------------------------------------------------------------------

-- | @runBitcodePipeline ["global-dce"]@ on the demo module:
-- the dead atom must go (@.bc@ strictly shrinks) while linked
-- behaviour is unchanged.
sectionE :: Ctx -> IO ()
sectionE ctx = do
  let preBc = ctxTmp ctx </> "dse-pre.bc"
      postBc = ctxTmp ctx </> "dse-post.bc"
      preExe = ctxTmp ctx </> "dse-pre"
      postExe = ctxTmp ctx </> "dse-post"
      label = "dse"
  preSize <- writeSized ctx preBc gotDemoModule
  let baseDemo = case thawBitcode (encodeModule gotDemoModule) of
        Right dm -> dm
        Left _ -> gotDemoModule
  check ctx (label ++ ": pre-thaw gotDemoModule ok")
    (case thawBitcode (encodeModule gotDemoModule) of Right _ -> True; Left _ -> False)
  mPair <- runPipe ctx label ["global-dce"] baseDemo
  case mPair of
    Nothing -> do
      check ctx (label ++ ": pipeline succeeds") False
      check ctx (label ++ ": .bc strictly shrinks") False
      check ctx (label ++ ": dead fn removed") False
      check ctx (label ++ ": lint clean") False
    Just (optM, _) -> do
      check ctx (label ++ ": pipeline succeeds") True
      postSize <- writeSized ctx postBc optM
      check ctx (label ++ ": .bc strictly shrinks")
        (preSize > 0 && postSize > 0 && postSize < preSize)
      check ctx (label ++ ": dead fn removed")
        (length (modFuncs optM) + 1 == length (modFuncs baseDemo))
      lintBattery ctx label optM True
      _ <- roundtripModule ctx label optM
      (preCode, preOut) <- clangRun ctx preBc preExe
      (postCode, postOut) <- clangRun ctx postBc postExe
      check ctx (label ++ ": pre binary links") (preCode >= 0)
      check ctx (label ++ ": post binary links") (postCode >= 0)
      check ctx (label ++ ": pre exit code") (preCode == gotExpectedExit)
      check ctx (label ++ ": post exit code") (postCode == gotExpectedExit)
      check ctx (label ++ ": stdout unchanged") (preOut == postOut)

-- ---------------------------------------------------------------------------
-- * Section (f): live ghc-bc-pipe binary
-- ---------------------------------------------------------------------------

-- | Drive the demo @.bc@ through @ghc-bc-pipe --opt=all --lint@ and
-- into @clang@: the pipe must exit 0, its output must remain valid
-- bitcode, and the linked behaviour must match a direct @clang@
-- link of the pipe input.
sectionF :: Ctx -> IO ()
sectionF ctx = do
  let inBc = ctxTmp ctx </> "pipe-in.bc"
      outBc = ctxTmp ctx </> "pipe-out.bc"
      pipeExe = ctxTmp ctx </> "pipe-app"
      directExe = ctxTmp ctx </> "pipe-direct-app"
      label = "pipe"
  _ <- writeSized ctx inBc gotDemoModule
  (code, _, err) <- runLine ctx Nothing 300 (ctxPipeBin ctx)
    ["--opt=all", "--lint", "--in", inBc, "-o", outBc]
  check ctx (label ++ ": exit 0") (code == ExitSuccess)
  when (code /= ExitSuccess) (hPutStrLn stderr (take 1000 err))
  outOk <- doesFileExist outBc
  check ctx (label ++ ": output written") outOk
  when outOk $ do
    (c1, _, e1) <- runLine ctx Nothing 120
      (ctxLlvmBin ctx </> "llvm-bcanalyzer") [outBc]
    check ctx (label ++ ": output bcanalyzer") (c1 == ExitSuccess)
    when (c1 /= ExitSuccess) (hPutStrLn stderr (take 500 e1))
    ebs <- try (BS.readFile outBc) :: IO (Either IOException BS.ByteString)
    case ebs of
      Left ioErr -> do
        hPutStrLn stderr ("read failed for " ++ outBc ++ ": " ++ show ioErr)
        check ctx (label ++ ": output thaw/encode identity") False
      Right fileBs ->
        case thawBitcode fileBs of
          Left thawErr -> do
            hPutStrLn stderr ("thaw refused pipe output: " ++ thawErr)
            check ctx (label ++ ": output thaw/encode identity") False
          Right m -> do
            identOk <- tryBool (do
              _ <- evaluate (BS.length (encodeModule m))
              return (encodeModule m == fileBs))
            check ctx (label ++ ": output thaw/encode identity") identOk
  (pipeCode, pipeOut) <- clangRun ctx outBc pipeExe
  (directCode, directOut) <- clangRun ctx inBc directExe
  check ctx (label ++ ": piped binary links") (pipeCode >= 0)
  check ctx (label ++ ": direct binary links") (directCode >= 0)
  check ctx (label ++ ": piped exit code") (pipeCode == gotExpectedExit)
  check ctx (label ++ ": stdout matches direct link")
    (pipeCode == gotExpectedExit && pipeOut == directOut)

-- ---------------------------------------------------------------------------
-- * Section (g): poisoned PATH (no external tool dependence)
-- ---------------------------------------------------------------------------

stubNames :: [String]
stubNames = ["clang", "opt", "python3", "python"]

-- | Install logging stubs that record any invocation.
installStubs :: FilePath -> FilePath -> IO ()
installStubs stubDir logDir = mapM_ installOne stubNames
  where
    installOne tool = do
      let stub = stubDir </> tool
          logPath = logDir </> (tool ++ ".log")
      writeFile stub (unlines
        [ "#!/bin/sh"
        , "echo \"HIT $0 $@\" >> \"" ++ logPath ++ "\""
        , "exit 0"
        ])
      perms <- getPermissions stub
      setPermissions stub (perms { executable = True })

-- | Count stub hits (0 when the log is absent).
stubHits :: FilePath -> IO Int
stubHits logPath = do
  exists <- doesFileExist logPath
  if not exists
    then return 0
    else do
      content <- readFile logPath
      return (length (lines content))

-- | Run the pipe modes under a @PATH@ containing only logging stubs:
-- every stub log must stay empty while the pipe still succeeds.
sectionG :: Ctx -> IO ()
sectionG ctx = do
  let stubDir = ctxTmp ctx </> "stubs"
      logDir = ctxTmp ctx </> "stub-logs"
      inBc = ctxTmp ctx </> "poison-in.bc"
      modes =
        [ (["--opt=all"], "opt-all")
        , (["--lint"], "lint-only")
        , (["--opt=all", "--lint"], "opt-all-lint")
        ]
  createDirectoryIfMissing True stubDir
  createDirectoryIfMissing True logDir
  installStubs stubDir logDir
  _ <- writeSized ctx inBc gotDemoModule
  (chmodCode, _, chmodErr) <- runLine ctx Nothing 30 "/bin/chmod"
    ["-R", "a+x", stubDir]
  check ctx (label ++ ": stubs executable") (chmodCode == ExitSuccess)
  when (chmodCode /= ExitSuccess)
    (hPutStrLn stderr (take 500 chmodErr))
  mapM_ (runMode stubDir logDir inBc) modes
  where
    label = "poison"
    runMode sDir lDir bc (args, tag) = do
      mapM_ (\tool -> writeFile (lDir </> (tool ++ ".log")) "") stubNames
      let outBc = ctxTmp ctx </> ("poison-" ++ tag ++ ".bc")
          poisonEnv = [("PATH", sDir)]
      (code, _, err) <- runLine ctx (Just poisonEnv) 300
        (ctxPipeBin ctx) (args ++ ["--in", bc, "-o", outBc])
      check ctx (label ++ " " ++ tag ++ ": exit 0") (code == ExitSuccess)
      when (code /= ExitSuccess) (hPutStrLn stderr (take 500 err))
      outOk <- doesFileExist outBc
      check ctx (label ++ " " ++ tag ++ ": output written") outOk
      mapM_ checkZero stubNames
      where
        checkZero tool = do
          hits <- stubHits (lDir </> (tool ++ ".log"))
          check ctx (label ++ " " ++ tag ++ ": zero " ++ tool ++ " hits")
            (hits == 0)

-- ---------------------------------------------------------------------------
-- * Section (h): negatives, linter plants, pass preservation
-- ---------------------------------------------------------------------------

-- | External declaration helper for linter plants.
declFunc :: String -> LlvmType -> [LlvmType] -> LlvmFunc
declFunc name ret params = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = ret
  , funParams = map (, []) params
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Nothing
  }

plantProto :: LlvmModule
plantProto = mkMod "plant-proto" [] []
  [ declFunc "plant_callee" i64 [i64]
  , leaf "plant_caller" i64 []
      [ ICall TailNone CCC (TyFun i64 [i32] False)
          (ValGlobal "plant_callee") [c32 1] []
      , IRet (Just (i64, ValTmp 0))
      ]
  ] False

plantPtrToInt :: LlvmModule
plantPtrToInt = mkMod "plant-ptrtoint"
  [glob "plant_ptr" LExternal ptr Nothing] []
  [ leaf "plant_user" i64 []
      [ ICast CPtrToInt (ValGlobal "plant_ptr") i64
      , IRet (Just (i64, ValTmp 0))
      ]
  ] False

plantDangling :: LlvmModule
plantDangling = mkMod "plant-dangling" [] []
  [leaf "plant_dangling" i64 [] [IRet (Just (i64, ValTmp 7))]] False

plantUnterminated :: LlvmModule
plantUnterminated = mkMod "plant-unterminated" [] []
  [ (leaf "plant_unterminated" i64 [(i64, [])]
      [ IBinop BAdd [] i64 (ValArg 0) (c64 1) ])
      { funBody = Just [LlvmBlock "entry"
          [IBinop BAdd [] i64 (ValArg 0) (c64 1)]]
      }
  ] False

plantUnknownLabel :: LlvmModule
plantUnknownLabel = mkMod "plant-unknown-label" [] []
  [ (leaf "plant_unknown" i64 []
      [IRet (Just (i64, c64 0))])
      { funBody = Just [LlvmBlock "entry" [IBr "nowhere"]] }
  ] False

-- | A linter plant must be detected (non-empty diagnostics).
lintDetects :: Ctx -> String -> LlvmModule -> IO ()
lintDetects ctx name m = do
  r <- try (evaluate (lintModule m)) :: IO (Either ErrorCall [LintIssue])
  case r of
    Left err -> do
      hPutStrLn stderr ("lint crashed on plant " ++ name ++ ": " ++ show err)
      check ctx ("lint detects: " ++ name) False
    Right diags -> do
      when (null diags)
        (hPutStrLn stderr ("lint missed plant " ++ name))
      check ctx ("lint detects: " ++ name) (not (null diags))

-- | Malformed bitcode must thaw to @Left@.
negBytes :: Ctx -> String -> BS.ByteString -> IO ()
negBytes ctx name bs = do
  bad <- isLeftIO (return (thawBitcode bs))
  check ctx ("negative bytes: " ++ name) bad

-- | Malformed S-expressions must thaw to @Left@.
negSexpr :: Ctx -> String -> String -> IO ()
negSexpr ctx name s = do
  bad <- isLeftIO (return (thawBcSexpr (strBytes s)))
  check ctx ("negative sexpr: " ++ name) bad

knownPasses :: [String]
knownPasses = ["got-devirt", "global-dce"]

-- | Section (h): byte-level and S-expression negatives, the five
-- linter plants, and lint-cleanliness preservation of every known
-- pass over the GOT family.
sectionH :: Ctx -> [(String, LlvmModule)] -> IO ()
sectionH ctx realMods = do
  egood <- try (do
      let bs = encodeModule gotDemoModule
      _ <- evaluate (BS.length bs)
      return bs) :: IO (Either ErrorCall BS.ByteString)
  case egood of
    Left err -> do
      hPutStrLn stderr ("encode failed for negatives: " ++ show err)
      mapM_ (\n -> check ctx ("negative bytes: " ++ n) False)
        ["corrupt magic", "truncated", "bad-abbrev-1", "bad-abbrev-2"]
    Right good -> do
      negBytes ctx "corrupt magic" (BS.cons 0x00 (BS.drop 1 good))
      negBytes ctx "truncated" (BS.take (BS.length good `div` 2) good)
      negBytes ctx "bad-abbrev-1"
        (BS.take 4 good <> BS.replicate 32 0)
      negBytes ctx "bad-abbrev-2"
        (BS.take 4 good <> BS.replicate 4 0xFF)
  negSexpr ctx "truncated form" "(module"
  negSexpr ctx "empty input" ""
  negSexpr ctx "unbalanced form" "(llvm-module 1 2 3"
  lintDetects ctx "proto mismatch" plantProto
  lintDetects ctx "spurious CPtrToInt" plantPtrToInt
  lintDetects ctx "dangling ValTmp" plantDangling
  lintDetects ctx "unterminated block" plantUnterminated
  lintDetects ctx "unknown label" plantUnknownLabel
  mapM_ runPass knownPasses
  where
    runPass pass =
      mapM_ (runOne pass) (("got-demo", gotDemoModule) : realMods)
    runOne pass (name, m) = do
      mPair <- runPipe ctx ("preserve-" ++ pass ++ "-" ++ name) [pass] m
      case mPair of
        Nothing -> do
          check ctx ("preserve " ++ pass ++ " on " ++ name ++ ": pipeline ok")
            False
          check ctx ("preserve " ++ pass ++ " on " ++ name ++ ": lint clean")
            False
        Just (m2, _) -> do
          check ctx ("preserve " ++ pass ++ " on " ++ name ++ ": pipeline ok")
            True
          lintBattery ctx
            ("preserve " ++ pass ++ " on " ++ name) m2 True

-- ---------------------------------------------------------------------------
-- * Entry point
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  rp <- newIORef (0 :: Int)
  rf <- newIORef (0 :: Int)
  tmpBase <- envDefault "TMPDIR" "/tmp"
  tmp <- freshDir tmpBase "bitcode-pipe-check"
  llvmBin <- envDefault "LLVM_BIN"
    "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
  pipeBin <- envRequired "BC_PIPE_BIN"
  producerStr <- envRequired "MSTG_HS_PRODUCER"
  clangBin <- resolveClang llvmBin
  timeoutBin <- findExecutable "timeout"
  case timeoutBin of
    Nothing -> do
      hPutStrLn stderr "timeout(1) not found on PATH"
      putStrLn "FAIL tool present: timeout"
      exitFailure
    Just timeoutPath -> do
      let ctx = Ctx rp rf tmp llvmBin timeoutPath pipeBin
            (words producerStr) clangBin
      requireTool ctx "llvm-bcanalyzer" (llvmBin </> "llvm-bcanalyzer")
      requireTool ctx "llvm-dis" (llvmBin </> "llvm-dis")
      requireTool ctx "opt" (llvmBin </> "opt")
      requireTool ctx "clang" clangBin
      requireTool ctx "ghc-bc-pipe" pipeBin
      case ctxProducer ctx of
        [] -> do
          putStrLn "FAIL tool present: hs producer"
          exitFailure
        (producerHead : _) ->
          requireTool ctx "hs producer" producerHead
      sectionA ctx
      sectionB ctx
      realMods <- sectionC ctx
      sectionD ctx
      sectionE ctx
      sectionF ctx
      sectionG ctx
      sectionH ctx realMods
      p <- readIORef rp
      f <- readIORef rf
      putStrLn ("ASSERTIONS total=" ++ show (p + f)
        ++ " failures=" ++ show f)
      when (f > 0) exitFailure
