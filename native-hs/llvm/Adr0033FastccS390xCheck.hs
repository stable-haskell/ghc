-- SPDX-License-Identifier: Apache-2.0
-- | ADR 0033 stock @fastcc@ tail/GC/arity guarantees and @s390x@
-- big-endian (@ELFDATA2MSB@) bitcode readiness.
--
-- Pure-Haskell assertions (no tools) verify the static codegen
-- contract over hand-crafted JSTG documents lowered with
-- 'MstgToLlvmBitcode.lowerDocWithLayoutTarget':
--
-- * 'targetFastccGprLimit' (@s390x=5@, @x86_64=6@, @aarch64=8@),
--   fail-closed 'resolveTargetLayout' refusal of unknown triples,
--   and explicit @s390x@ @E-m:e-...@ datalayout emission;
-- * leading @ptr noalias nonnull %cap@ on runtime-aware workers
--   (and its absence on pure arithmetic workers);
-- * uniform-signature @musttail@ on mutual tail calls, a @tail@
--   hint (no fuel tick) on register-only cross-signature tail calls,
--   and the bounded @cap->directDepth@ tick on the residual fallback
--   (unknown/dynamic callees and result-mismatched direct calls,
--   See Note [ADR-0033 Shape-Table Fuel Contract]);
-- * target-aware high-arity overflow packing (register file capped
--   at the GPR budget, overflow in a packed caller-allocated
--   struct, deterministic declaration-order lanes);
-- * basic-block heap-check coalescing (adjacent slab requests
--   merged, allocation order preserved);
-- * explicit @Fiber@ root spill across forcing safe points;
-- * big-endian soundness: word-array traffic is pure @i64@
--   (target-endian by LLVM semantics, no byte-lane surgery) and
--   @byteSwap16#\/32#\/64#@ lower to @llvm.bswap.iN@.
--
-- Tool-backed assertions (pinned LLVM 21 @llvm-bcanalyzer@/@opt@,
-- a @clang@ with the @s390x@ backend, pinned @llvm-readobj@)
-- verify the emitted @s390x@ bitcode assembles to a valid
-- big-endian @ELF64@ (@ELFDATA2MSB@, @EM_S390 = 22@) object file.
--
-- Usage:
--
-- > Adr0033FastccS390xCheck
--
-- Tool paths default to the pinned @\/nix\/store@ binaries
-- (@LLVM21_BIN@, @CLANG_S390X_BIN@ override them) and the driver
-- path (@MSTG_LLVM_DRIVER_BIN@, used only for the @--target@
-- fail-closed refusal probe). All scratch stays under
-- @\/private\/tmp\/jvm-ghc-wo-adr0033\/adr0033@, never in the
-- worktree. Exit @0@ iff every assertion holds.
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (env), proc, readCreateProcessWithExitCode,
                       readProcessWithExitCode)
import qualified Data.ByteString as BS

import Jstg.Ast
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvmBitcode

-- ---------------------------------------------------------------------------
-- * Configuration
-- ---------------------------------------------------------------------------

tmpRoot :: FilePath
tmpRoot = "/private/tmp/jvm-ghc-wo-adr0033/adr0033"

-- Note [LLVM tool discovery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Tool binaries resolve in priority order: the @*_BIN@ env entry wins, then
-- the pinned @/nix/store@ toolchain (exact versioned pin, checked with
-- 'doesFileExist'), then @PATH@ via 'findExecutable', then a non-store
-- system fallback (also existence-checked), else @Nothing@ (clean
-- @SKIP ... (tool absent)@). Store pins resolve BEFORE @PATH@ so a stray
-- LLVM 21 on @PATH@ can never hijack the pinned oracle (task-87514), and
-- Linux runners without the macOS store hash fall through to @PATH@
-- cleanly. A missing tool is never invoked (no @posix_spawnp: does not
-- exist@ crash).
pinnedLLVM21Dir :: FilePath
pinnedLLVM21Dir = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"

pinnedClangS390xFile :: FilePath
pinnedClangS390xFile =
  "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang"

-- | Tools the s390x tool legs need from an LLVM 21 bin dir.
llvm21Tools :: [String]
llvm21Tools = ["llvm-bcanalyzer", "opt", "llvm-dis", "llvm-readobj"]

-- | 'resolveToolDir envVar tools pinned': env dir first (when it carries
-- every tool), then the pinned store dir (only when it exists with every
-- tool), then the @PATH@ dir of the first tool (when it carries every
-- tool). Never resolves to a missing dir. Pinned-before-@PATH@ keeps a
-- stray LLVM 21 on @PATH@ from hijacking the pinned oracle (task-87514).
resolveToolDir :: String -> [String] -> FilePath -> IO (Maybe FilePath)
resolveToolDir envVar tools pinned = do
  mEnv <- lookupEnv envVar
  case mEnv of
    Just dir | not (null dir) -> do
      ok <- dirHasTools dir
      if ok then return (Just dir) else checkPinned
    _ -> checkPinned
  where
    checkPinned = do
      ok <- dirHasTools pinned
      if ok then return (Just pinned) else checkPath
    checkPath = case tools of
      [] -> return Nothing
      (firstTool : _) -> do
        mFound <- findExecutable firstTool
        case mFound of
          Just p -> do
            let dir = takeDirectory p
            ok <- dirHasTools dir
            return (if ok then Just dir else Nothing)
          Nothing -> return Nothing
    dirHasTools dir =
      fmap and (mapM (doesFileExist . (dir </>)) tools)

-- | 'resolveToolFile envVar pinned': env file first, then the pinned file
-- when it is a @/nix/store@ pin and exists, then @PATH@ by basename, then
-- a non-store system fallback (only when it exists). Never a missing path.
-- Store pins resolve BEFORE @PATH@ (task-87514); system defaults resolve
-- AFTER @PATH@.
resolveToolFile :: String -> FilePath -> IO (Maybe FilePath)
resolveToolFile envVar pinned = do
  mEnv <- lookupEnv envVar
  case mEnv of
    Just p | not (null p) -> do
      ok <- doesFileExist p
      if ok then return (Just p) else checkPinned
    _ -> checkPinned
  where
    isStore = "/nix/store/" `isPrefixOf` pinned
    checkPinned
      | isStore = do
          ok <- doesFileExist pinned
          if ok then return (Just pinned) else checkPath
      | otherwise = checkPath
    checkPath = do
      mFound <- findExecutable (takeFileName pinned)
      case mFound of
        Just p -> return (Just p)
        Nothing
          | isStore -> return Nothing
          | otherwise -> do
              ok <- doesFileExist pinned
              return (if ok then Just pinned else Nothing)

llvm21Bin :: IO (Maybe FilePath)
llvm21Bin = resolveToolDir "LLVM21_BIN" llvm21Tools pinnedLLVM21Dir

clangS390xBin :: IO (Maybe FilePath)
clangS390xBin = resolveToolFile "CLANG_S390X_BIN" pinnedClangS390xFile

-- Note [ADR-0033 Shape-Table Fuel Contract]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The tail-call shape table (See Note [Tail-Call Fastcc Continuation
-- Jumps] in MstgToLlvmBitcode) refines the original ADR 0033
-- mitigation-1 rule ("every non-uniform tail call ticks the bounded
-- direct-depth fuel"). Register-only callees with differing
-- parameters now cross by a @tail@ hint -- only registers cross, so
-- no caller-stack address can dangle wherever the backend honors
-- it -- and carry no fuel tick; the bounded 'capDirectDepthInit'
-- fuel keeps ticking only on the residual fallback (unknown or
-- result-mismatched direct calls, which lower to a direct call plus
-- return). The @fuel:@ assertions below pin this refined contract:
-- @docTick@ covers the @tail@-hint shape, @docTickFallback@ covers
-- the ticking fallback, so the fuel mechanism itself stays covered
-- on the path where it still exists.
--
-- Note [ADR-0033 s390x Hardening Scrub]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The nix clang wrapper injects @-fzero-call-used-regs=used-gpr@
-- whenever @zerocallusedregs@ is in @NIX_HARDENING_ENABLE@ (the
-- default dev-shell environment), but the @s390x@ backend rejects
-- that option outright -- for any value, including an explicit
-- opt-out spelling -- so cross-assembling through the wrapper fails
-- inside @nix develop@ while succeeding outside it. The @tool:@
-- leg therefore scrubs only the @zerocallusedregs@ token from the
-- @clang@ child's @NIX_HARDENING_ENABLE@ ('scrubS390xHardening'):
-- every other hardening flag is preserved byte-for-byte, the scrub
-- applies to the cross-assembling child only, and the object still
-- has to pin @EM_S390@/@ELFDATA2MSB@ below, so the scrub cannot
-- mask a codegen regression.

-- | Drop only the @zerocallusedregs@ token (rejected by the
-- @s390x@ backend, See Note [ADR-0033 s390x Hardening Scrub]).
scrubS390xHardening :: [(String, String)] -> [(String, String)]
scrubS390xHardening = map scrubOne
  where
    scrubOne (k, v)
      | k == "NIX_HARDENING_ENABLE" =
          (k, unwords (filter (/= "zerocallusedregs") (words v)))
      | otherwise = (k, v)

-- | Run the cross-assembling @clang@ with the hardened-environment
-- scrub applied (fail-closed: the child still assembles with every
-- other hardening flag intact).
runClangS390x :: FilePath -> [String] -> IO (ExitCode, String, String)
runClangS390x clang args = do
  current <- getEnvironment
  readCreateProcessWithExitCode
    ((proc clang args) { env = Just (scrubS390xHardening current) }) ""

-- ---------------------------------------------------------------------------
-- * Harness (every 'check' is one assertion)
-- ---------------------------------------------------------------------------

report :: IORef Int -> IORef Int -> String -> Bool -> IO Bool
report totalRef failedRef label ok = do
  modifyIORef' totalRef (+ 1)
  if ok
    then putStrLn ("PASS " ++ label)
    else do
      modifyIORef' failedRef (+ 1)
      putStrLn ("FAIL " ++ label)
  return ok

check :: IORef Int -> IORef Int -> String -> IO Bool -> IO Bool
check totalRef failedRef label action = do
  ok <- action
  _ <- report totalRef failedRef label ok
  return ok

-- ---------------------------------------------------------------------------
-- * Hand-crafted JSTG documents
-- ---------------------------------------------------------------------------

intRep, wordRep, liftedRep, unliftedRep :: AstRep
intRep = AstRep "int"
wordRep = AstRep "word"
liftedRep = AstRep "lifted"
unliftedRep = AstRep "unlifted"

topIdent :: String -> String -> AstIdent
topIdent modul name =
  AstIdent BindingEntity (Just "Test") (Just modul) "" name Nothing Nothing

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name = AstBinder (topIdent modul name) [] Nothing

mkFunRhs :: [AstIdent] -> [AstBinder] -> AstExpr -> [AstRep] -> AstRhs
mkFunRhs free args body reps =
  AstClosure "static" "" free args body (Just reps) Nothing

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

litWord :: Integer -> AstArg
litWord n = AstLitArg (NumberLiteral "word" (show n))

mkDoc :: String -> [AstBind] -> AstDoc
mkDoc modul binds = AstDoc
  { astVersion = "2.2-draft"
  , astUnit = "Test"
  , astModule = modul
  , astHeader = []
  , astItems = [AstBindGroup False [bind] | bind <- binds]
  , astConstructors = []
  , astTycons = []
  , astExternals = []
  }

-- | Pure arithmetic worker plus an integer @main@:
-- @add2 x y = x +# y@, @main s = add2 40 2@. Neither mentions heap
-- state, so both stay capability-free.
docAdd2 :: AstDoc
docAdd2 = mkDoc "Main"
  [ AstBind (topBinder "Main" "add2") add2Rhs
  , AstBind mainBinder mainRhs
  ]
  where
    x = localIdent 1 "x"
    y = localIdent 2 "y"
    s = AstBinder (localIdent 3 "s") [] Nothing
    add2Rhs = mkFunRhs [] [AstBinder x [intRep] Nothing, AstBinder y [intRep] Nothing]
      (AstOp (PrimOp "+#") [AstVar x, AstVar y] [intRep] Nothing)
      [intRep]
    mainBinder = topBinder "Main" "main"
    mainRhs = AstClosure "static" "" [] [s]
      (AstApp (topIdent "Main" "add2") [litInt 40, litInt 2])
      (Just [intRep]) Nothing

-- | Mutually tail-recursive pair with identical signatures plus an
-- integer @main@: @ping x = pong x@, @pong x = ping x@,
-- @main s = ping 0@. Uniform signatures admit @musttail@.
docPingPong :: AstDoc
docPingPong = mkDoc "Main"
  [ AstBind (topBinder "Main" "ping") (fwd "pong")
  , AstBind (topBinder "Main" "pong") (fwd "ping")
  , AstBind mainBinder mainRhs
  ]
  where
    x = localIdent 1 "x"
    s = AstBinder (localIdent 2 "s") [] Nothing
    fwd callee = mkFunRhs [] [AstBinder x [intRep] Nothing]
      (AstApp (topIdent "Main" callee) [AstVar x])
      [intRep]
    mainBinder = topBinder "Main" "main"
    mainRhs = AstClosure "static" "" [] [s]
      (AstApp (topIdent "Main" "ping") [litInt 0])
      (Just [intRep]) Nothing

-- | Cross-signature tail call: @add2x x y = x +# y@ called from a
-- one-parameter @main@. The signatures differ but both sides are
-- register-only, so the tail call carries a @tail@ hint and no fuel
-- tick (See Note [ADR-0033 Shape-Table Fuel Contract]).
docTick :: AstDoc
docTick = mkDoc "Main"
  [ AstBind (topBinder "Main" "add2x") add2xRhs
  , AstBind mainBinder mainRhs
  ]
  where
    x = localIdent 1 "x"
    y = localIdent 2 "y"
    s = AstBinder (localIdent 3 "s") [] Nothing
    add2xRhs = mkFunRhs [] [AstBinder x [intRep] Nothing, AstBinder y [intRep] Nothing]
      (AstOp (PrimOp "+#") [AstVar x, AstVar y] [intRep] Nothing)
      [intRep]
    mainBinder = topBinder "Main" "main"
    mainRhs = AstClosure "static" "" [] [s]
      (AstApp (topIdent "Main" "add2x") [litInt 1, litInt 2])
      (Just [intRep]) Nothing

-- | Fallback-fuel tail call: @main f = f 1@ applies an unknown
-- function value in tail position. No shape-table branch covers a
-- dynamic callee, so the residual fallback decrements the bounded
-- direct-depth fuel and lowers to a direct call plus return
-- (See Note [ADR-0033 Shape-Table Fuel Contract]).
docTickFallback :: AstDoc
docTickFallback = mkDoc "Main"
  [ AstBind mainBinder mainRhs
  ]
  where
    -- A same-shaped static candidate (@inc :: int -> int@): a
    -- let-outlined function registers as a generic-apply candidate,
    -- so the fallback dispatch below has a surviving arm and the
    -- fragment lowers instead of refusing loudly. @g@ aliases @inc@
    -- as a heap thunk, so the tail call @g 1@ goes through an
    -- unknown function value (the residual fallback) while @main@
    -- itself keeps void formals.
    x = localIdent 5 "x"
    incIdent = localIdent 6 "inc"
    incBinder = AstBinder incIdent [] Nothing
    incRhs = mkFunRhs [] [AstBinder x [intRep] Nothing]
      (AstOp (PrimOp "+#") [AstVar x, litInt 1] [intRep] Nothing)
      [intRep]
    gIdent = localIdent 7 "g"
    gBinder = AstBinder gIdent [] Nothing
    gRhs = mkFunRhs [incIdent] [] (AstApp incIdent []) [liftedRep]
    s = AstBinder (localIdent 3 "s") [] Nothing
    mainBinder = topBinder "Main" "main"
    mainRhs = AstClosure "static" "" [] [s]
      (AstLet True [AstBind incBinder incRhs, AstBind gBinder gRhs]
        (AstApp gIdent [litInt 1]))
      (Just [intRep]) Nothing

-- | Nine-parameter worker plus an integer @main@: on @s390x@
-- (budget 5) four lanes stay in registers and five spill into the
-- packed overflow struct; on the host (budget 8) seven stay and two
-- spill. @w9 a b c d e f g h i = a@, @main s = w9 1 .. 9@.
docOverflow9 :: AstDoc
docOverflow9 = mkDoc "Main"
  [ AstBind (topBinder "Main" "w9") w9Rhs
  , AstBind (topBinder "Main" "main") mainRhs
  ]
  where
    arg n = AstBinder (localIdent n ("a" ++ show n)) [intRep] Nothing
    w9Rhs = mkFunRhs [] (map arg [1 .. 9])
      (AstOp (PrimOp "+#")
        [AstVar (localIdent 1 "a1"), litInt 0] [intRep] Nothing)
      [intRep]
    mainRhs = AstClosure "static" "" [] [AstBinder (localIdent 20 "s") [] Nothing]
      (AstApp (topIdent "Main" "w9")
        [litInt 1, litInt 2, litInt 3, litInt 4, litInt 5
        , litInt 6, litInt 7, litInt 8, litInt 9])
      (Just [intRep]) Nothing

-- | Capability-carrying nine-parameter worker: the body allocates
-- (@MkW@ constructor), so the worker takes a leading '%cap' on top
-- of the packed overflow struct.
docOverflowCap9 :: AstDoc
docOverflowCap9 = (mkDoc "Main"
  [ AstBind (topBinder "Main" "w9c") w9cRhs
  , AstBind (topBinder "Main" "main") mainRhs
  ]) { astConstructors = [mkWCon], astTycons = [wTycon] }
  where
    mkW = AstIdent ConstructorEntity (Just "Test") (Just "Main") "" "MkW" Nothing Nothing
    wTy = AstIdent TyconEntity (Just "Test") (Just "Main") "" "W" Nothing Nothing
    mkWCon = AstConstructor mkW wTy 1 1 (FieldReps [intRep])
    wTycon = AstTycon wTy [(mkW, 1)]
    arg n = AstBinder (localIdent n ("a" ++ show n)) [intRep] Nothing
    w9cRhs = mkFunRhs [] (map arg [1 .. 9])
      (AstCon mkW [AstVar (localIdent 1 "a1")] [[intRep]])
      [liftedRep]
    mainRhs = AstClosure "static" "" [] [AstBinder (localIdent 20 "s") [] Nothing]
      (AstApp (topIdent "Main" "w9c")
        [litInt 1, litInt 2, litInt 3, litInt 4, litInt 5
        , litInt 6, litInt 7, litInt 8, litInt 9])
      (Just [liftedRep]) Nothing

-- | Explicit-endian byte swaps without a @main@ (a library
-- document keeps every binding): @sw16@\/@sw32@\/@sw64@ wrap
-- @byteSwap16#\/32#\/64#@. Every swap must lower to its
-- @llvm.bswap.iN@ intrinsic declaration and call.
docByteSwap :: AstDoc
docByteSwap = mkDoc "Main"
  [ AstBind (topBinder "Main" "sw16") (swapRhs 1 "byteSwap16#" "word16" "word")
  , AstBind (topBinder "Main" "sw32") (swapRhs 2 "byteSwap32#" "word32" "word")
  , AstBind (topBinder "Main" "sw64") (swapRhs 3 "byteSwap64#" "word64" "word")
  ]
  where
    swapRhs ord prim argRep retRep =
      mkFunRhs [] [AstBinder (localIdent ord "v") [AstRep argRep] Nothing]
        (AstOp (PrimOp prim) [AstVar (localIdent ord "v")] [AstRep retRep] Nothing)
        [AstRep retRep]

-- | Pinned-buffer word-array traffic without a @main@ (a library
-- document keeps every binding): allocation, word store, and word
-- load. Every buffer address is an @i64@ word offset and every
-- buffer word an @i64@: target-endian by LLVM load\/store
-- semantics on any target, with no byte-lane surgery.
docBuf :: AstDoc
docBuf = (mkDoc "Buf"
  [ AstBind (topBinder "Buf" "bufAlloc") allocRhs
  , AstBind (topBinder "Buf" "bufWr") wrRhs
  , AstBind (topBinder "Buf" "bufRd") rdRhs
  ]) { astModule = "Buf" }
  where
    s = AstBinder (localIdent 1 "s") [] Nothing
    allocRhs = mkFunRhs [] [s]
      (AstOp (PrimOp "newByteArray#")
        [litInt 16, AstVar (localIdent 1 "s")] [unliftedRep] Nothing)
      [unliftedRep]
    bWr = AstBinder (localIdent 2 "b") [unliftedRep] Nothing
    sWr = AstBinder (localIdent 3 "s") [] Nothing
    wrRhs = mkFunRhs [] [bWr, sWr]
      (AstOp (PrimOp "writeWordArray#")
        [ AstVar (localIdent 2 "b"), litInt 0
        , litWord 0x1122334455667788, AstVar (localIdent 3 "s")] [] Nothing)
      []
    bRd = AstBinder (localIdent 4 "b") [unliftedRep] Nothing
    rdRhs = mkFunRhs [] [bRd]
      (AstOp (PrimOp "indexWordArray#")
        [AstVar (localIdent 4 "b"), litInt 0] [wordRep] Nothing)
      [wordRep]

-- ---------------------------------------------------------------------------
-- * Module inspection
-- ---------------------------------------------------------------------------

findFunc :: LlvmModule -> String -> Maybe LlvmFunc
findFunc modul name =
  case [f | f <- modFuncs modul, funName f == name] of
    (f : _) -> Just f
    [] -> Nothing

funcCalls :: LlvmFunc -> [LlvmInst]
funcCalls func = case funBody func of
  Nothing -> []
  Just blocks -> [inst | block <- blocks, inst <- blockInsts block, isCall inst]
  where
    isCall (ICall {}) = True
    isCall _ = False

allInsts :: LlvmFunc -> [LlvmInst]
allInsts func = case funBody func of
  Nothing -> []
  Just blocks -> concatMap blockInsts blocks

isMustTail :: LlvmInst -> Bool
isMustTail (ICall TailMustTail _ _ _ _ _) = True
isMustTail _ = False

isTailHint :: LlvmInst -> Bool
isTailHint (ICall TailCall _ _ _ _ _) = True
isTailHint _ = False

isAllocCall :: LlvmInst -> Bool
isAllocCall (ICall _ _ _ (ValGlobal "mstg.alloc") _ _) = True
isAllocCall _ = False

isBswapCall :: LlvmInst -> Bool
isBswapCall (ICall _ _ _ (ValGlobal name) _ _) = "llvm.bswap.i" `isInfixOf` name
isBswapCall _ = False

isCapRef :: LlvmInst -> Bool
isCapRef inst = "mstg.cap" `isInfixOf` show inst

isFiberRef :: LlvmInst -> Bool
isFiberRef inst = "mstg.fiber.root" `isInfixOf` show inst

isTrunc :: LlvmInst -> Bool
isTrunc (ICast CTrunc _ _) = True
isTrunc _ = False

isLoadInst :: LlvmInst -> Bool
isLoadInst (ILoad {}) = True
isLoadInst _ = False

isLoad64Inst :: LlvmInst -> Bool
isLoad64Inst (ILoad (TyInt 64) _ _ _) = True
isLoad64Inst _ = False

isStoreInst :: LlvmInst -> Bool
isStoreInst (IStore {}) = True
isStoreInst _ = False

isW9CallInst :: LlvmInst -> Bool
isW9CallInst (ICall _ _ _ (ValGlobal name) _ _) =
  name == "mstg.Test.Main.w9"
isW9CallInst _ = False

isMkCallInst :: LlvmInst -> Bool
isMkCallInst (ICall _ _ _ (ValGlobal name) _ _) =
  name == "mstg.Test.Main.mk"
isMkCallInst _ = False

isRebaseInst :: LlvmInst -> Bool
isRebaseInst (IGetElementPtr True (TyInt 8) (ValTmp 0)
  [ValConst (ConstInt _ 24)]) = True
isRebaseInst _ = False

hasBswapWorker :: LlvmModule -> String -> Bool
hasBswapWorker modul name = case findFunc modul (codeName "Main" name) of
  Just func -> any isBswapCall (funcCalls func)
  Nothing -> False

hasBswapDecl :: LlvmModule -> String -> Bool
hasBswapDecl modul name = case findFunc modul name of
  Just func -> funBody func == Nothing
  Nothing -> False

codeName :: String -> String -> String
codeName modul name = "mstg.Test." ++ modul ++ "." ++ name

lowerHost :: AstDoc -> Either String LlvmModule
lowerHost doc = lowerDocWithLayoutTarget InfoFatSlot Nothing
  ("arm64-apple-macosx", hostLayout) Map.empty Map.empty doc
  where
    hostLayout = case resolveTargetLayout Nothing of
      Right (_, layout) -> layout
      Left err -> error err

lowerS390x :: AstDoc -> Either String LlvmModule
lowerS390x doc = case resolveTargetLayout (Just "s390x-ibm-linux-gnu") of
  Left err -> Left err
  Right target -> lowerDocWithLayoutTarget InfoFatSlot Nothing target
    Map.empty Map.empty doc

-- | Forcing case: @mk x = MkBox x@ allocates (capability-carrying
-- worker); @main s = case mk 41 of MkBox x -> x +# 0@ forces the
-- box, spilling the entered object to the explicit Fiber root slot
-- across the safe point, and forwards '%cap' to @mk@.
docForce :: AstDoc
docForce = (mkDoc "Main"
  [ AstBind (topBinder "Main" "mk") mkRhs
  , AstBind (topBinder "Main" "main") mainRhs
  ]) { astConstructors = [mkBoxCon], astTycons = [boxTycon] }
  where
    mkBox = AstIdent ConstructorEntity (Just "Test") (Just "Main") "" "MkBox" Nothing Nothing
    boxTy = AstIdent TyconEntity (Just "Test") (Just "Main") "" "Box" Nothing Nothing
    mkBoxCon = AstConstructor mkBox boxTy 1 1 (FieldReps [intRep])
    boxTycon = AstTycon boxTy [(mkBox, 1)]
    x = localIdent 1 "x"
    mkRhs = mkFunRhs [] [AstBinder x [intRep] Nothing]
      (AstCon mkBox [AstVar x] [[intRep]])
      [liftedRep]
    s = AstBinder (localIdent 2 "s") [] Nothing
    scr = AstBinder (localIdent 3 "scr") [liftedRep] Nothing
    xAlt = AstBinder (localIdent 4 "x") [intRep] Nothing
    mainRhs = AstClosure "static" "" [] [s]
      (AstCase (AstApp (topIdent "Main" "mk") [litInt 41]) scr
        (AlgAlt boxTy)
        [AstAlt (DataAlt mkBox) [xAlt]
          (AstOp (PrimOp "+#") [AstVar (localIdent 4 "x"), litInt 0] [intRep] Nothing)])
      (Just [intRep]) Nothing

-- ---------------------------------------------------------------------------
-- * Hand-built coalescing probes (no documents needed)
-- ---------------------------------------------------------------------------

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt (TyInt 64) n)

c32 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt (TyInt 32) n)

obj3 :: LlvmType
obj3 = TyStruct False [TyInt 64, TyInt 64, TyPtr]

allocCall :: Integer -> LlvmInst
allocCall n = ICall TailNone CCFast (TyFun TyPtr [TyInt 64] False)
  (ValGlobal "mstg.alloc") [c64 n] [ANoAlias]

-- | Two adjacent slab requests with only initializing stores
-- between them: must merge into one @64@-byte slab with an @i8@
-- rebase for the second object.
coalesceMergeProbe :: LlvmFunc
coalesceMergeProbe = LlvmFunc
  { funName = "coalesce.probe"
  , funLinkage = LInternal
  , funVisibility = VDefault
  , funCallConv = CCFast
  , funRetType = TyPtr
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just [LlvmBlock "entry" insts]
  }
  where
    insts =
      [ allocCall 24
      , IGetElementPtr True obj3 (ValTmp 0) [c64 0, c32 0]
      , IStore (c64 1) (ValTmp 1) Nothing False
      , IGetElementPtr True obj3 (ValTmp 0) [c64 0, c32 1]
      , IStore (c64 7) (ValTmp 3) Nothing False
      , allocCall 40
      , IGetElementPtr True obj3 (ValTmp 5) [c64 0, c32 0]
      , IStore (c64 2) (ValTmp 6) Nothing False
      , IRet (Just (TyPtr, ValTmp 5))
      ]

-- | A load between two slab requests breaks the run: both
-- allocations must survive.
coalesceSplitProbe :: LlvmFunc
coalesceSplitProbe = coalesceMergeProbe
  { funName = "coalesce.split"
  , funBody = Just [LlvmBlock "entry" insts]
  }
  where
    LlvmBlock _ entryInsts = case funBody coalesceMergeProbe of
      Just [block] -> block
      _ -> error "probe shape"
    insts = take 5 entryInsts
      ++ [ILoad (TyInt 64) (ValGlobal "mstg.hp") Nothing False]
      ++ drop 5 entryInsts

-- ---------------------------------------------------------------------------
-- * Pure-Haskell assertions
-- ---------------------------------------------------------------------------

pureChecks :: IORef Int -> IORef Int -> IO Bool
pureChecks totalRef failedRef = do
  let ck = check totalRef failedRef
  okLimitS390x <- ck "gpr-limit: s390x=5" $
    return (targetFastccGprLimit "s390x-ibm-linux-gnu" == 5)
  okLimitX86 <- ck "gpr-limit: x86_64=6" $
    return (targetFastccGprLimit "x86_64-unknown-linux-gnu" == 6)
  okLimitAarch64 <- ck "gpr-limit: aarch64=8" $
    return (targetFastccGprLimit "aarch64-unknown-linux-gnu" == 8)
  okLimitArm64 <- ck "gpr-limit: arm64=8" $
    return (targetFastccGprLimit "arm64-apple-macosx" == 8)
  okLimitUnknown <- ck "gpr-limit: unknown triple falls back to 5" $
    return (targetFastccGprLimit "riscv64-unknown-linux-gnu" == 5
      && targetFastccGprLimit "mips-unknown-linux" == 5)
  okHostLayout <- ck "registry: host default resolves (triple, layout)" $
    return (case resolveTargetLayout Nothing of
      Right (triple, layout) ->
        triple == "arm64-apple-macosx"
        && layout == "e-m:o-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-n32:64-S128-Fn32"
      Left _ -> False)
  okS390xLayout <- ck "registry: s390x triple resolves exactly" $
    return (resolveTargetLayout (Just "s390x-ibm-linux-gnu")
      == Right ("s390x-ibm-linux-gnu",
        "E-m:e-i1:8:16-i8:8:16-i64:64-f128:64-v128:64-a:8:16-n32:64"))
  okFailClosed <- ck "registry: unknown triple fails closed" $
    return (case resolveTargetLayout (Just "mips-unknown-linux") of
      Left _ -> True
      Right _ -> False)
  okAarch64Layout <- ck "registry: aarch64-linux resolves little-endian" $
    return (case targetDataLayout "aarch64-unknown-linux-gnu" of
      Right (_, layout) -> "e-m:e-" `isInfixOf` layout
      Left _ -> False)
  okX86Layout <- ck "registry: x86_64-linux resolves little-endian" $
    return (case targetDataLayout "x86_64-unknown-linux-gnu" of
      Right (_, layout) -> "e-m:e-" `isInfixOf` layout
      Left _ -> False)
  hostAdd2 <- case lowerHost docAdd2 of
    Left err -> do
      hPutStrLn stderr ("lowerHost docAdd2 failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okHostAdd2 <- ck "host: add2 lowers" $ return (hostAdd2 /= Nothing)
  okPureCapless <- ck "cap: pure arithmetic worker takes no %cap" $
    return (case hostAdd2 >>= findFunc `flip` codeName "Main" "add2" of
      Just func -> funParams func == [(TyInt 64, []), (TyInt 64, [])]
      Nothing -> False)
  s390xAdd2 <- case lowerS390x docAdd2 of
    Left err -> do
      hPutStrLn stderr ("lowerS390x docAdd2 failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okS390xAdd2 <- ck "s390x: add2 lowers" $ return (s390xAdd2 /= Nothing)
  okS390xTriple <- ck "s390x: module triple is s390x-ibm-linux-gnu" $
    return (maybe False ((== "s390x-ibm-linux-gnu") . modTriple) s390xAdd2)
  okS390xLayoutEmit <- ck "s390x: module datalayout is E-m:e-..." $
    return (maybe False
      ((== "E-m:e-i1:8:16-i8:8:16-i64:64-f128:64-v128:64-a:8:16-n32:64")
        . modDataLayout) s390xAdd2)
  okS390xDiffers <- ck "s390x: triple/layout differ from host" $
    return (case (hostAdd2, s390xAdd2) of
      (Just host, Just s390x) ->
        modTriple host /= modTriple s390x
        && modDataLayout host /= modDataLayout s390x
      _ -> False)
  okS390xPureCapless <- ck "cap: pure worker cap-less on s390x too" $
    return (case s390xAdd2 >>= findFunc `flip` codeName "Main" "add2" of
      Just func -> funParams func == [(TyInt 64, []), (TyInt 64, [])]
      Nothing -> False)
  okCapGlobal <- ck "cap: root capability global carries depth 64" $
    return (case s390xAdd2 of
      Just modul -> any (\glob -> globType glob == TyStruct False [TyInt 64]
        && globInit glob == Just (ConstStruct [ConstInt (TyInt 64) 64]))
        [glob | glob <- modGlobals modul, globName glob == "mstg.cap"]
      Nothing -> False)
  okFiberGlobal <- ck "fiber: explicit root-spill slot global exists" $
    return (case s390xAdd2 of
      Just modul -> any (\glob -> globType glob == TyPtr)
        [glob | glob <- modGlobals modul, globName glob == "mstg.fiber.root"]
      Nothing -> False)
  hostPing <- case lowerHost docPingPong of
    Left err -> do
      hPutStrLn stderr ("lowerHost docPingPong failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okPingLowers <- ck "musttail: ping/pong lower" $ return (hostPing /= Nothing)
  okPingMusttail <- ck "musttail: ping tail-calls pong with musttail" $
    return (case hostPing >>= findFunc `flip` codeName "Main" "ping" of
      Just func -> any isMustTail (funcCalls func)
      Nothing -> False)
  okPongMusttail <- ck "musttail: pong tail-calls ping with musttail" $
    return (case hostPing >>= findFunc `flip` codeName "Main" "pong" of
      Just func -> any isMustTail (funcCalls func)
      Nothing -> False)
  okMainMusttail <- ck "musttail: uniform-signature main tail-calls with musttail" $
    return (case hostPing >>= findFunc `flip` codeName "Main" "main" of
      Just func -> any isMustTail (funcCalls func)
      Nothing -> False)
  okNoTickOnMusttail <- ck "fuel: musttail path skips the depth tick" $
    return (case hostPing >>= findFunc `flip` codeName "Main" "ping" of
      Just func -> not (any isCapRef (allInsts func))
      Nothing -> False)
  hostTick <- case lowerHost docTick of
    Left err -> do
      hPutStrLn stderr ("lowerHost docTick failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okTickLowers <- ck "fuel: cross-signature tail call lowers" $
    return (hostTick /= Nothing)
  okTickNoMusttail <- ck "fuel: cross-signature tail call is not musttail" $
    return (case hostTick >>= findFunc `flip` codeName "Main" "main" of
      Just func -> not (any isMustTail (funcCalls func))
      Nothing -> False)
  okTickHint <- ck "tail: register-only cross-signature call carries tail hint" $
    return (case hostTick >>= findFunc `flip` codeName "Main" "main" of
      Just func -> any isTailHint (funcCalls func)
      Nothing -> False)
  okTickNoFuel <- ck "fuel: tail-hint shape skips the depth tick" $
    return (case hostTick >>= findFunc `flip` codeName "Main" "main" of
      Just func -> not (any isCapRef (allInsts func))
      Nothing -> False)
  hostTickFb <- case lowerHost docTickFallback of
    Left err -> do
      hPutStrLn stderr ("lowerHost docTickFallback failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okTickFbLowers <- ck "fuel: dynamic-callee tail call lowers" $
    return (hostTickFb /= Nothing)
  okTickFbNoMusttail <- ck "fuel: dynamic-callee tail call is not musttail" $
    return (case hostTickFb >>= findFunc `flip` codeName "Main" "main" of
      Just func -> not (any isMustTail (funcCalls func))
      Nothing -> False)
  okTickFbCounts <- ck "fuel: dynamic-callee tail call ticks directDepth" $
    return (case hostTickFb >>= findFunc `flip` codeName "Main" "main" of
      Just func -> any isCapRef (allInsts func)
      Nothing -> False)
  hostOv9 <- case lowerHost docOverflow9 of
    Left err -> do
      hPutStrLn stderr ("lowerHost docOverflow9 failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okOv9HostLowers <- ck "overflow: 9-ary worker lowers on host" $
    return (hostOv9 /= Nothing)
  okOv9HostShape <- ck "overflow: host keeps 7 lanes, spills 2 behind ptr" $
    return (case hostOv9 >>= findFunc `flip` codeName "Main" "w9" of
      Just func ->
        length (funParams func) == 8
        && indexList (funParams func) 7 == Just (TyPtr, [])
      Nothing -> False)
  okOv9HostLoads <- ck "overflow: host entry materializes 2 lanes" $
    return (case hostOv9 >>= findFunc `flip` codeName "Main" "w9" of
      Just func -> case funBody func of
        Just (entryBlock : _) ->
          length (filter isLoadInst (blockInsts entryBlock)) == 2
        _ -> False
      Nothing -> False)
  s390xOv9 <- case lowerS390x docOverflow9 of
    Left err -> do
      hPutStrLn stderr ("lowerS390x docOverflow9 failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okOv9S390xLowers <- ck "overflow: 9-ary worker lowers on s390x" $
    return (s390xOv9 /= Nothing)
  okOv9S390xShape <- ck "overflow: s390x keeps 4 lanes, spills 5 behind ptr" $
    return (case s390xOv9 >>= findFunc `flip` codeName "Main" "w9" of
      Just func ->
        length (funParams func) == 5
        && indexList (funParams func) 4 == Just (TyPtr, [])
      Nothing -> False)
  okOv9S390xLoads <- ck "overflow: s390x entry materializes 5 lanes" $
    return (case s390xOv9 >>= findFunc `flip` codeName "Main" "w9" of
      Just func -> case funBody func of
        Just (entryBlock : _) ->
          length (filter isLoadInst (blockInsts entryBlock)) == 5
        _ -> False
      Nothing -> False)
  okOv9CallerFrame <- ck "overflow: caller passes a private 5-lane frame" $
    return (case s390xOv9 >>= findFunc `flip` codeName "Main" "main" of
      Just func -> case filter isW9CallInst (funcCalls func) of
        [ICall _ _ _ _ args _] -> length args == 5
        _ -> False
      Nothing -> False)
  s390xOv9c <- case lowerS390x docOverflowCap9 of
    Left err -> do
      hPutStrLn stderr ("lowerS390x docOverflowCap9 failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okOv9cLowers <- ck "overflow: cap-carrying 9-ary worker lowers on s390x" $
    return (s390xOv9c /= Nothing)
  okOv9cCap <- ck "cap: allocating worker leads with noalias nonnull %cap" $
    return (case s390xOv9c >>= findFunc `flip` codeName "Main" "w9c" of
      Just func -> case funParams func of
        ((TyPtr, [ANoAlias, ANonNull]) : _) -> length (funParams func) == 5
        _ -> False
      Nothing -> False)
  okOv9cLoads <- ck "overflow: cap-carrying worker materializes 6 lanes" $
    return (case s390xOv9c >>= findFunc `flip` codeName "Main" "w9c" of
      Just func -> case funBody func of
        Just (entryBlock : _) ->
          length (filter isLoadInst (blockInsts entryBlock)) == 6
        _ -> False
      Nothing -> False)
  let merged = coalesceAllocSlabsFunc coalesceMergeProbe
      mergedAllocs = filter isAllocCall (allInsts merged)
  okMergeCount <- ck "coalesce: adjacent slabs merge into one alloc" $
    return (length mergedAllocs == 1)
  okMergeSize <- ck "coalesce: merged slab sums both sizes (24+40=64)" $
    return (case mergedAllocs of
      [ICall _ _ _ _ [ValConst (ConstInt (TyInt 64) 64)] _] -> True
      _ -> False)
  okMergeRebase <- ck "coalesce: second object rebases off the merged base" $
    return (any isRebaseInst (allInsts merged))
  let split = coalesceAllocSlabsFunc coalesceSplitProbe
  okSplitKept <- ck "coalesce: a load between allocs blocks merging" $
    return (length (filter isAllocCall (allInsts split)) == 2)
  hostForce <- case lowerHost docForce of
    Left err -> do
      hPutStrLn stderr ("lowerHost docForce failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okForceLowers <- ck "fiber: forcing case lowers" $ return (hostForce /= Nothing)
  okForceSpill <- ck "fiber: entered object spills to the root slot" $
    return (case hostForce >>= findFunc `flip` codeName "Main" "main" of
      Just func -> any isFiberRef (allInsts func)
      Nothing -> False)
  okMkCap <- ck "cap: allocating worker takes %cap (mk)" $
    return (case hostForce >>= findFunc `flip` codeName "Main" "mk" of
      Just func -> case funParams func of
        ((TyPtr, [ANoAlias, ANonNull]) : _) -> True
        _ -> False
      Nothing -> False)
  okMkCapForward <- ck "cap: caller forwards %cap to the allocating worker" $
    return (case hostForce >>= findFunc `flip` codeName "Main" "main" of
      Just func -> case filter isMkCallInst (funcCalls func) of
        [ICall _ _ _ _ args _] -> length args == 2
        _ -> False
      Nothing -> False)
  hostBuf <- case lowerHost docBuf of
    Left err -> do
      hPutStrLn stderr ("lowerHost docBuf failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okBufLowers <- ck "be: buffer workers lower on host" $
    return (hostBuf /= Nothing)
  okBufWrShape <- ck "be: word store is pure i64 traffic (no trunc)" $
    return (case hostBuf >>= findFunc `flip` codeName "Buf" "bufWr" of
      Just func ->
        not (any isTrunc (allInsts func))
        && any isStoreInst (allInsts func)
      Nothing -> False)
  okBufRdShape <- ck "be: word load is pure i64 traffic (no trunc)" $
    return (case hostBuf >>= findFunc `flip` codeName "Buf" "bufRd" of
      Just func ->
        not (any isTrunc (allInsts func))
        && any isLoad64Inst (allInsts func)
      Nothing -> False)
  s390xBuf <- case lowerS390x docBuf of
    Left err -> do
      hPutStrLn stderr ("lowerS390x docBuf failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okBufS390xLowers <- ck "be: buffer workers lower on s390x" $
    return (s390xBuf /= Nothing)
  okBufS390xLayout <- ck "be: s390x buffer module carries E-m:e-..." $
    return (maybe False ("E-m:e-" `isInfixOf`) (modDataLayout <$> s390xBuf))
  okBufS390xNoTrunc <- ck "be: s390x buffer traffic has no byte-lane surgery" $
    return (case s390xBuf of
      Just modul ->
        all (\name -> case findFunc modul (codeName "Buf" name) of
          Just func -> not (any isTrunc (allInsts func))
          Nothing -> False)
          ["bufAlloc", "bufWr", "bufRd"]
      Nothing -> False)
  hostSwap <- case lowerHost docByteSwap of
    Left err -> do
      hPutStrLn stderr ("lowerHost docByteSwap failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okSwapLowers <- ck "be: byte swaps lower on host" $
    return (hostSwap /= Nothing)
  okSwapCalls <- ck "be: all three swaps call llvm.bswap.iN" $
    return (case hostSwap of
      Just modul -> all (hasBswapWorker modul) ["sw16", "sw32", "sw64"]
      Nothing -> False)
  okSwapDecls <- ck "be: all three llvm.bswap.iN declarations emitted" $
    return (case hostSwap of
      Just modul ->
        all (hasBswapDecl modul)
          ["llvm.bswap.i16", "llvm.bswap.i32", "llvm.bswap.i64"]
      Nothing -> False)
  s390xSwap <- case lowerS390x docByteSwap of
    Left err -> do
      hPutStrLn stderr ("lowerS390x docByteSwap failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  okSwapS390x <- ck "be: byte swaps lower on s390x with bswap calls" $
    return (case s390xSwap of
      Just modul -> case findFunc modul (codeName "Main" "sw64") of
        Just func -> any isBswapCall (funcCalls func)
        Nothing -> False
      Nothing -> False)
  return (and
    [ okLimitS390x, okLimitX86, okLimitAarch64, okLimitArm64
    , okLimitUnknown, okHostLayout, okS390xLayout, okFailClosed
    , okAarch64Layout, okX86Layout, okHostAdd2, okPureCapless
    , okS390xAdd2, okS390xTriple, okS390xLayoutEmit, okS390xDiffers
    , okS390xPureCapless, okCapGlobal, okFiberGlobal, okPingLowers
    , okPingMusttail, okPongMusttail, okMainMusttail, okNoTickOnMusttail
    , okTickLowers, okTickNoMusttail, okTickHint, okTickNoFuel
    , okTickFbLowers, okTickFbNoMusttail, okTickFbCounts, okOv9HostLowers
    , okOv9HostShape, okOv9HostLoads, okOv9S390xLowers, okOv9S390xShape
    , okOv9S390xLoads, okOv9CallerFrame, okOv9cLowers, okOv9cCap
    , okOv9cLoads, okMergeCount, okMergeSize, okMergeRebase, okSplitKept
    , okForceLowers, okForceSpill, okMkCap, okMkCapForward, okBufLowers
    , okBufWrShape, okBufRdShape, okBufS390xLowers, okBufS390xLayout
    , okBufS390xNoTrunc, okSwapLowers, okSwapCalls, okSwapDecls
    , okSwapS390x
    ])

-- ---------------------------------------------------------------------------
-- * Tool-backed assertions (s390x cross-compile + object audit)
-- ---------------------------------------------------------------------------

-- | Exception-safe: a vanished binary reports failure instead of
-- crashing the harness with @posix_spawnp: does not exist@.
runTool :: FilePath -> [String] -> IO Bool
runTool cmd args = do
  r <- try (readProcessWithExitCode cmd args "")
    :: IO (Either SomeException (ExitCode, String, String))
  case r of
    Right (ExitSuccess, _, _) -> return True
    Right (ExitFailure n, _, err) -> do
      hPutStrLn stderr
        ("command failed (" ++ show n ++ "): " ++ unwords (cmd : args))
      hPutStrLn stderr (take 2000 err)
      return False
    Left e -> do
      hPutStrLn stderr
        ("command failed (spawn): " ++ unwords (cmd : args) ++ "\n" ++ show e)
      return False

toolChecks :: IORef Int -> IORef Int -> IO Bool
toolChecks totalRef failedRef = do
  let ck = check totalRef failedRef
  mL21 <- llvm21Bin
  mClang <- clangS390xBin
  let bcPath = tmpRoot </> "add2.s390x.bc"
      objPath = tmpRoot </> "add2.s390x.o"
  s390xMod <- case lowerS390x docAdd2 of
    Left err -> do
      hPutStrLn stderr ("lowerS390x docAdd2 failed: " ++ err)
      return Nothing
    Right modul -> return (Just modul)
  case s390xMod of
    Just modul -> BS.writeFile bcPath (encodeModule modul)
    Nothing -> return ()
  okBc <- ck "tool: s390x .bc written" $ do
    exists <- doesFileExist bcPath
    if not exists
      then return False
      else do
        content <- BS.readFile bcPath
        return (BS.length content > 0)
  okScrubDrops <- ck "tool: hardening scrub drops zerocallusedregs" $
    return (scrubS390xHardening [("NIX_HARDENING_ENABLE", "pic relro zerocallusedregs fortify")]
      == [("NIX_HARDENING_ENABLE", "pic relro fortify")])
  okScrubKeeps <- ck "tool: hardening scrub keeps other vars byte-for-byte" $
    return (scrubS390xHardening [("PATH", "/bin"), ("NIX_HARDENING_ENABLE", "pic relro")]
      == [("PATH", "/bin"), ("NIX_HARDENING_ENABLE", "pic relro")]
      && scrubS390xHardening [("OTHER", "zerocallusedregs")]
        == [("OTHER", "zerocallusedregs")])
  okTools <- case (mL21, mClang) of
    (Just l21, Just clang) -> do
      okBcanalyzer <- ck "tool: llvm-bcanalyzer accepts s390x .bc" $
        runTool (l21 </> "llvm-bcanalyzer") [bcPath]
      okVerify <- ck "tool: opt verifies s390x .bc" $
        runTool (l21 </> "opt") ["-passes=verify", "-disable-output", bcPath]
      okDisLayout <- ck "tool: s390x disassembly carries E-m:e- datalayout" $ do
        (code, out, _) <-
          readProcessWithExitCode (l21 </> "llvm-dis") ["-o", "-", bcPath] ""
        return (code == ExitSuccess && "E-m:e-i1:8:16" `isInfixOf` out)
      okDisTriple <- ck "tool: s390x disassembly carries s390x triple" $ do
        (code, out, _) <-
          readProcessWithExitCode (l21 </> "llvm-dis") ["-o", "-", bcPath] ""
        return (code == ExitSuccess
          && "target triple = \"s390x-ibm-linux-gnu\"" `isInfixOf` out)
      okClang <- ck "tool: clang assembles s390x .bc (--target=s390x)" $ do
        (code, _out, err) <- runClangS390x clang
          ["--target=s390x-ibm-linux-gnu", "-c", bcPath, "-o", objPath]
        when (code /= ExitSuccess) (hPutStrLn stderr (take 2000 err))
        return (code == ExitSuccess)
      okMachine <- ck "tool: object machine is EM_S390 (22)" $ do
        (code, out, _) <- readProcessWithExitCode (l21 </> "llvm-readobj")
          ["--file-headers", objPath] ""
        return (code == ExitSuccess && "EM_S390" `isInfixOf` out)
      okEndian <- ck "tool: object is big-endian ELF64 (ELFDATA2MSB)" $ do
        (code, out, _) <- readProcessWithExitCode (l21 </> "llvm-readobj")
          ["--file-headers", objPath] ""
        return (code == ExitSuccess
          && ("BigEndian (0x2)" `isInfixOf` out || "MSB" `isInfixOf` out || "elf64-big" `isInfixOf` out)
          && ("Class: 64-bit" `isInfixOf` out || "ELF64" `isInfixOf` out || "elf64-" `isInfixOf` out))
      okHostVerify <- ck "tool: opt verifies host .bc" $ do
        case lowerHost docAdd2 of
          Left err -> do
            hPutStrLn stderr ("lowerHost docAdd2 failed: " ++ err)
            return False
          Right modul -> do
            let hostBc = tmpRoot </> "add2.host.bc"
            BS.writeFile hostBc (encodeModule modul)
            runTool (l21 </> "opt")
              ["-passes=verify", "-disable-output", hostBc]
      return (and
        [ okBcanalyzer, okVerify, okDisLayout, okDisTriple
        , okClang, okMachine, okEndian, okHostVerify
        ])
    _ -> do
      putStrLn "SKIP tool: s390x oracle legs (tool absent)"
      return True
  return (and [okBc, okScrubDrops, okScrubKeeps, okTools])

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  totalRef <- newIORef 0
  failedRef <- newIORef 0
  createDirectoryIfMissing True tmpRoot
  okPure <- pureChecks totalRef failedRef
  okTools <- toolChecks totalRef failedRef
  total <- readIORef totalRef
  failed <- readIORef failedRef
  putStrLn ("assertions: " ++ show total ++ ", failures: " ++ show failed)
  if okPure && okTools && failed == 0
    then do
      putStrLn "OVERALL check: PASS"
      exitSuccess
    else do
      hPutStrLn stderr "OVERALL check: FAIL"
      exitFailure
