-- SPDX-License-Identifier: Apache-2.0
-- | Batch 29 Slot 5A (Class M) retained-author acceptance check for the
-- canonical WasmGC @rec@ type-group closure layout slice.
--
-- Drives ONLY real MSTG 3.0 modules ('WasmGcPrograms.canonicalPrograms')
-- through 'WasmGcClosureLayout.layoutClosureModule' (genuine
-- @MSTG -> StgToMstg -> MstgOpt -> wasmgc@ lowering; zero hand-coded
-- benchmark emitters per INV-TEST-004) and asserts the INV-QUAL-007
-- @+@ \/ @-@ \/ regression triad in one @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first reproducer): a recursive closure
--   (@fib20@) must lower to a leading @rec@ group whose flattened
--   indices 0\/1 are the @FUN@ (@$Closure@) and @THUNK@ (@$Thunk@)
--   descriptors, with tail recursion lowered to @return_call@;
-- * positive (@+@): valid mutual-recursion (@mutualEvenOdd@),
--   higher-order polymorphism (@listMapFold@ global function passed by
--   @ref.func@ with element-segment coverage), and thunk-sharing PAP
--   shapes (@diamondLazy@) compile and verify at both AST and
--   LEB128\/section-bytes level, all 12 canonical programs verify, and
--   LEB128 section-size codecs round-trip;
-- * negative (@-@): malformed inputs fail closed deterministically with
--   the @verify-wasmgc:@ prefix and zero crashes: an invalid rec-group
--   supertype index, cyclic subtyping, truncated Wasm magic, truncated
--   LEB128\/section bytes, and an out-of-range local index;
-- * external validators (@wasmtime compile@, @wasm-tools validate@) run
--   when present on @PATH@ and report @SKIP@ otherwise (informational).
module Main (main) where

import Control.Monad (forM_, unless)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word32)
import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing, findExecutable, getTemporaryDirectory)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import MstgAst (wasmGcProfile)
import WasmGcAst
  ( Instr (..)
  , RecGroup (..)
  , SubType (..)
  , WasmFunc (..)
  , WasmModule (..)
  , flattenTypes
  )
import WasmGcClosureLayout
  ( ClosureDesc (..)
  , ClosureKind (..)
  , ClosureLayout (..)
  , emitAndVerify
  , layoutClosureModule
  , probeExternalValidatorNames
  )
import WasmGcBinaryWriter (writeWasm)
import qualified WasmGcLeb128 as L
import WasmGcPrograms (WasmProgram (..), canonicalPrograms)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named result; failures print to stdout and fail the run.
-- The @class\/name@ label names the INV-QUAL-007 triad leg explicitly.
report :: IORef Int -> IORef Int -> String -> Bool -> IO ()
report passRef failRef name ok = do
  if ok
    then do
      modifyIORef' passRef (1 +)
      putStrLn ("PASS " ++ name)
    else do
      modifyIORef' failRef (1 +)
      putStrLn ("FAIL " ++ name)

-- | Look up a canonical program by name.
findProg :: String -> Maybe WasmProgram
findProg want = go canonicalPrograms
  where
    go [] = Nothing
    go (prog : rest)
      | wpName prog == want = Just prog
      | otherwise = go rest

-- | Lower one canonical program through the real MSTG pipeline.
layoutOf :: WasmProgram -> Either String (WasmModule, ClosureLayout)
layoutOf prog = layoutClosureModule wasmGcProfile (wpModule prog) (wpEntry prog)

-- | Lower one canonical program by name; unknown names refuse closed.
layoutProg :: String -> Either String (WasmModule, ClosureLayout)
layoutProg want = case findProg want of
  Nothing -> Left ("unknown canonical program: " ++ want)
  Just prog -> layoutOf prog

-- | Rebuild the type groups with one flattened subtype's supertype edge
-- replaced (negative-mutation helper for invalid-index\/cycle plants).
mutateSupers :: WasmModule -> Word32 -> [Word32] -> WasmModule
mutateSupers wmod idx supers =
  wmod {wmTypes = rebuild 0 (wmTypes wmod)}
  where
    target = fromIntegral idx :: Int
    rebuild :: Int -> [RecGroup] -> [RecGroup]
    rebuild _ [] = []
    rebuild base (RecGroup subs : rest) =
      let tagged = zip [base ..] subs
          subs' =
            [ if tag == target then sub {stSupers = supers} else sub
            | (tag, sub) <- tagged
            ]
       in RecGroup subs' : rebuild (base + length subs) rest

-- | Append an out-of-range local read to the first defined function body.
appendBadLocal :: WasmModule -> WasmModule
appendBadLocal wmod = wmod {wmFuncs = go (wmFuncs wmod)}
  where
    go [] = []
    go (func : rest) =
      func {wfBody = wfBody func ++ [I_LocalGet 9999]} : rest

-- | A @Left@ carrying the uniform verifier prefix counts as fail-closed.
isFailClosed :: Either String a -> Bool
isFailClosed result = case result of
  Left msg -> "verify-wasmgc:" `isPrefixOf` msg
  Right _ -> False

-- ---------------------------------------------------------------------------
-- Triad legs
-- ---------------------------------------------------------------------------

-- | Regression leg: the exact failing-first reproducer. Before this slice
-- there was no canonical @FUN@\/@CON@\/@THUNK@ descriptor API, so a
-- recursive closure could lower without any pinned @rec@-group shape.
-- A recursive closure (@fib20@) must lower to a leading @rec@ group whose
-- flattened indices 0\/1 are the @FUN@ (@$Closure@) and @THUNK@ (@$Thunk@)
-- descriptors, with tail recursion lowered to @return_call@ (O(1) frames,
-- INV-STACK-001).
regressionLeg :: IORef Int -> IORef Int -> IO (Maybe (WasmModule, ClosureLayout))
regressionLeg passRef failRef = do
  let lowered = layoutProg "fib20"
  case lowered of
    Left err -> do
      report passRef failRef "regression/rec-group-closure-descriptors" False
      putStrLn ("  refuse: " ++ err)
      report passRef failRef "regression/tail-recursion-return-call" False
      return Nothing
    Right (wmod, lay) -> do
      let kinds = map cdKind (clDescs lay)
      report passRef failRef "regression/rec-group-closure-descriptors"
        ( clRecGroups lay >= 1
            && clFlatTypes lay >= 2
            && take 2 kinds == [CK_Fun, CK_Thunk]
        )
      putStrLn
        ( "  recGroups="
            ++ show (clRecGroups lay)
            ++ " flatTypes="
            ++ show (clFlatTypes lay)
            ++ " tailCalls="
            ++ show (clTailCalls lay)
        )
      report passRef failRef "regression/tail-recursion-return-call"
        (clTailCalls lay >= 1)
      return (Just (wmod, lay))

-- | Positive (@+@) leg: valid general, boundary and real-corpus shapes
-- across the repaired path. Mutual recursion, higher-order
-- polymorphism (a global function passed by @ref.func@ with declarative
-- element-segment coverage), and thunk-sharing PAP shapes must compile
-- and verify at both AST and byte level; every canonical program must
-- verify; LEB128 section-size codecs must round-trip exactly.
positiveLeg :: IORef Int -> IORef Int -> IO ()
positiveLeg passRef failRef = do
  case layoutProg "mutualEvenOdd" of
    Left err -> do
      report passRef failRef "positive/recursion-mutual-even-odd" False
      putStrLn ("  refuse: " ++ err)
    Right (wmod, lay) -> do
      report passRef failRef "positive/recursion-mutual-even-odd"
        (clTailCalls lay >= 1 && isRight (emitAndVerify wmod))
  case layoutProg "listMapFold" of
    Left err -> do
      report passRef failRef "positive/higher-order-element-segment" False
      putStrLn ("  refuse: " ++ err)
    Right (wmod, lay) -> do
      report passRef failRef "positive/higher-order-element-segment"
        (not (null (clElemFuncs lay)) && isRight (emitAndVerify wmod))
      putStrLn ("  elemFuncs=" ++ show (clElemFuncs lay))
  case layoutProg "diamondLazy" of
    Left err -> do
      report passRef failRef "positive/thunk-sharing-shape" False
      putStrLn ("  refuse: " ++ err)
    Right (wmod, lay) -> do
      report passRef failRef "positive/thunk-sharing-shape"
        (CK_Thunk `elem` map cdKind (clDescs lay) && isRight (emitAndVerify wmod))
  let results = map (\prog -> (wpName prog, emitAndVerifyOf prog)) canonicalPrograms
      bad = [name | (name, Left _) <- results]
  report passRef failRef "positive/all-canonical-verify" (null bad)
  unless (null bad) (putStrLn ("  failing: " ++ show bad))
  putStrLn ("  canonicalCount=" ++ show (length canonicalPrograms))
  let lebVals = [0, 1, 63, 64, 127, 128, 300, 16384, 624485, maxBound :: Word32]
      lebOk n =
        let enc = L.encodeU32 n
         in case L.decodeU32 (BS.pack enc) 0 of
              Right (v, off) -> v == n && off == length enc
              Left _ -> False
  report passRef failRef "positive/leb128-section-sizes" (all lebOk lebVals)
  where
    emitAndVerifyOf prog = layoutOf prog >>= emitAndVerify . fst
    isRight result = case result of
      Right _ -> True
      Left _ -> False

-- | Negative (@-@) leg: corrupt, out-of-range and ill-typed inputs fail
-- closed deterministically with the @verify-wasmgc:@ prefix: an invalid
-- rec-group supertype index, cyclic subtyping, truncated Wasm magic,
-- truncated LEB128\/section bytes, and an out-of-range local index.
-- Zero crashes or hangs are tolerated; every plant must be @Left@.
negativeLeg :: IORef Int -> IORef Int -> WasmModule -> BS.ByteString -> IO ()
negativeLeg passRef failRef wmod bytes = do
  let flatCount = length (flattenTypes (wmTypes wmod))
      lastIdx = fromIntegral (flatCount - 1) :: Word32
      badSuper = mutateSupers wmod lastIdx [9999]
  report passRef failRef "negative/invalid-rec-super-index"
    (isFailClosed (verifyWasmModule badSuper))
  let cyclic = mutateSupers (mutateSupers wmod 0 [1]) 1 [0]
  report passRef failRef "negative/cyclic-subtyping"
    (isFailClosed (verifyWasmModule cyclic))
  report passRef failRef "negative/truncated-magic"
    ( isFailClosed (verifyWasmGcBytes (BS.take 4 bytes))
        && isFailClosed (verifyWasmGcBytes (BS.take 7 bytes))
    )
  report passRef failRef "negative/truncated-leb128-section"
    ( isFailClosed (verifyWasmGcBytes (BS.take 9 bytes))
        && isFailClosed (verifyWasmGcBytes (BS.take (BS.length bytes - 1) bytes))
    )
  let badLocal = appendBadLocal wmod
  report passRef failRef "negative/out-of-range-local"
    ( isFailClosed (verifyWasmModule badLocal)
        && isFailClosed (verifyWasmGcBytes (writeWasm badLocal))
    )

-- | Informational external-validator probe: for each known validator,
-- report @SKIP (not on PATH)@ when absent, otherwise run it over the
-- emitted sample and report its verdict. Never fails the suite: absence
-- is the expected state on machines without a Wasm toolchain.
externalProbe :: BS.ByteString -> IO ()
externalProbe bytes = do
  tmpDir <- getTemporaryDirectory
  let probeDir = tmpDir </> "wasmgc-closure-slice"
  createDirectoryIfMissing True probeDir
  let samplePath = probeDir </> "closure-sample.wasm"
  BS.writeFile samplePath bytes
  forM_ probeExternalValidatorNames (runOne samplePath)
  where
    runOne samplePath (tool, args) = do
      found <- findExecutable tool
      case found of
        Nothing ->
          putStrLn ("INFO external/" ++ tool ++ ": SKIP (not on PATH)")
        Just _ -> do
          (code, _out, err) <- readProcessWithExitCode tool (args ++ [samplePath]) ""
          putStrLn ("INFO external/" ++ tool ++ ": " ++ show code ++ " " ++ take 120 err)

-- | Run the full triad and exit nonzero on any failure.
main :: IO ()
main = do
  passRef <- newIORef (0 :: Int)
  failRef <- newIORef (0 :: Int)
  putStrLn "closure-slice: WasmGC rec type-group closure layout triad"
  lowered <- regressionLeg passRef failRef
  positiveLeg passRef failRef
  case lowered of
    Nothing -> report passRef failRef "negative/plants-require-lowering" False
    Just (wmod, _lay) -> do
      case emitAndVerify wmod of
        Left err -> do
          report passRef failRef "negative/plants-require-lowering" False
          putStrLn ("  refuse: " ++ err)
        Right (bytes, _) -> do
          negativeLeg passRef failRef wmod bytes
          externalProbe bytes
  passCount <- readIORef passRef
  failCount <- readIORef failRef
  putStrLn
    ("closure-slice: " ++ show passCount ++ "/" ++ show (passCount + failCount) ++ " passed")
  if failCount > 0 then exitFailure else exitSuccess
