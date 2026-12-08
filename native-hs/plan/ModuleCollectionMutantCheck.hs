-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Collection-level bound-module acceptance for the Hello tail-call
-- collection: the mutants no single-method row can cover. The clean five
-- lower through the real 'lowerHelloTailCalls' producer and join through
-- 'assembleModule' (which resolves and re-lowers internally, never a
-- reimplementation); every mutant below reuses that same bound path and
-- must refuse at its named gate:
--
-- * a six-method collection (five plus a forged @b1@ duplicate) refuses
--   the five-method count (the duplicate-declaration gate is covered by
--   the shared-index mutant below);
-- * two methods sharing one info index refuse duplicate declaration;
-- * the five with the @b1@/@b3@ info records swapped refuse per-method
--   kind/arity/index agreement;
-- * a Pap call into @b1@'s info index validated against the singleton
--   @[b3]@ context refuses a missing-@b1@-declaration;
-- * the five assembled under swapped doc/src hashes refuse hash
--   agreement;
-- * a collection whose @b3@ Pap operand index is retargeted to the thunk
--   (index 0) refuses operand binding.
--
-- Reads the Hello fixture (first @argv@ entry, else the repo-root-relative
-- default below); no JVM execution.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , MethodInfo (..)
  , validateFinishedMethod
  )
import Jstg.Ast
  ( AstDoc
  , astUnit
  , readAstDoc
  )
import Jstg.Json (parseJson)
import ModuleScaffold (asmMethods, assembleModule)
import ModuleTailLower
  ( lowerHelloTailCalls
  , tailTargets
  )
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  let fixturePath = case argv of
        (path : _) -> path
        _ -> "tests/e2e/fixtures-finished-method/hello-main.jstg.json"
  text <- readFile fixturePath
  doc <- case parseJson text >>= readAstDoc of
    Left why -> ioError (userError ("hello fixture refused: " ++ why))
    Right parsed -> pure parsed
  methods <- case lowerHelloTailCalls realDocHash syntheticSrcMarker doc testImports testStatics of
    Left why -> ioError (userError ("hello tail lowering refused: " ++ why))
    Right lowered -> pure lowered
  assert "five tail methods" (length methods == 5)
  assert "methods are b0..b4 in document order"
    (map fmName methods == ["b0", "b1", "b2", "b3", "b4"])
  positiveAssembly doc methods
  negativeSixthDuplicate doc methods
  negativeSharedInfoIndex doc methods
  negativeSwappedInfos doc methods
  negativeForgedPapOutside doc methods
  negativeSwappedHashes doc methods
  negativePapRetargetToThunk doc methods
  putStrLn "ModuleCollectionMutantCheck: collection acceptance passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- | The retained Hello fixture's real document hash, also carried by
-- every committed @b0@..@b4@ vector's @doc_sha256@.
realDocHash :: String
realDocHash = "59f0943124b6b91b889c9f42f55036503ce8ff2c9175e27658183824c7f504c5"

-- | Synthetic source marker carried by every committed vector's
-- @source_sha256@: the sha256 of the ASCII string
-- @hello-main-acceptance-test-v1@. Vector provenance, never production:
-- the real capture's source hash is recorded in the fixtures
-- PROVENANCE file and must never be substituted here.
syntheticSrcMarker :: String
syntheticSrcMarker = "7b7f9d2aa18bdea145fe5b31589d5715f5b7f165ebb755d19b422c4bcf65ce03"

-- | The admitted callable import table: exactly the three called
-- externals in document order.
testImports :: [LM.Identity]
testImports = [testUnpack, testHPutStr2, testRunMainIO1]

testUnpack :: LM.Identity
testUnpack = LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackCString#" "v" Nothing Nothing

testHPutStr2 :: LM.Identity
testHPutStr2 = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing

testRunMainIO1 :: LM.Identity
testRunMainIO1 = LM.Identity "binding" "ghc-internal" "GHC.Internal.TopHandler" "runMainIO1" "v" Nothing Nothing

testStdout :: LM.Identity
testStdout = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing

testTrue :: LM.Identity
testTrue = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing

-- | The scaffold statics table in first-use order across @b0@..@b4@.
testStatics :: [LM.Identity]
testStatics =
  [ LM.Identity "binding" "main" "Main" "main3" "v" Nothing Nothing
  , testStdout
  , LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing
  , testTrue
  ]

-- | The fixture identities the producer mints methods for.
provided :: AstDoc -> [LM.Identity]
provided doc =
  [ LM.Identity "binding" (astUnit doc) modul name "v" Nothing Nothing
  | (modul, name, _) <- tailTargets
  ]

labelMap :: AstDoc -> [(LM.Identity, Integer)]
labelMap doc = zip (provided doc) ([0, 1, 2, 3, 4] :: [Integer])

-- | Apply a one-method mutation at the given @bN@ position.
withMethod :: Int -> (FinishedMethod -> FinishedMethod) -> [FinishedMethod] -> [FinishedMethod]
withMethod _ _ [] = []
withMethod 0 f (m : ms) = f m : ms
withMethod n f (m : ms) = m : withMethod (n - 1) f ms

-- | Rewrite the single info index of one method.
setInfoIndex :: Int -> FinishedMethod -> FinishedMethod
setInfoIndex n m = case fmInfos m of
  (info : rest) -> m { fmInfos = info { miIndex = n } : rest }
  _ -> m

-- | Total strict index into a method list: pattern-matched walk
-- with total cases. Out-of-range indices refuse with 'Nothing'.
indexTotal :: Int -> [a] -> Maybe a
indexTotal n xs
  | n < 0 = Nothing
  | otherwise = go n xs
 where
  go _ [] = Nothing
  go 0 (y : _) = Just y
  go k (_ : ys) = let k' = k - 1 in k' `seq` go k' ys

-- | Swap only the info records of two methods, keeping each method's
-- own binding, name and code. Unknown indices leave the collection
-- unchanged instead of crashing on a partial index.
swapMethodInfos :: Int -> Int -> [FinishedMethod] -> [FinishedMethod]
swapMethodInfos i j methods =
  case (indexTotal j methods, indexTotal i methods) of
    (Just mj, Just mi) ->
      withMethod i (\m -> m { fmInfos = fmInfos mj })
        (withMethod j (\m -> m { fmInfos = fmInfos mi }) methods)
    _ -> methods

-- | Retarget the @Pap.ofFunction@ operand index of one method: the @ldc@
-- closing the owned @infos@ read window immediately before the call.
retargetPapOperand :: Int -> FinishedMethod -> FinishedMethod
retargetPapOperand target m = m { fmCode = go (fmCode m) }
  where
    go (FGetField o n d : FLdcInt _ : FArrayLoad : FInvokeStatic po pn pd : rest)
      | n == "infos" && (po, pn, pd) == papTriple =
          FGetField o n d : FLdcInt target : FArrayLoad : FInvokeStatic po pn pd : rest
    go (op : rest) = op : go rest
    go [] = []
    papTriple = ("ghcjvm.rts.Pap", "ofFunction", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;")

-- | The clean five join the bound assembly and every member validates
-- against the five as their own module context.
positiveAssembly :: AstDoc -> [FinishedMethod] -> IO ()
positiveAssembly doc methods = do
  asm <- case assembleModule realDocHash syntheticSrcMarker doc testImports testStatics methods of
    Left why -> ioError (userError ("clean collection refused assembly: " ++ why))
    Right assembled -> pure assembled
  assert "assembly keeps five methods" (length (asmMethods asm) == 5)
  assert "assembly keeps b0..b4 in order"
    (map fmName (asmMethods asm) == ["b0", "b1", "b2", "b3", "b4"])
  mapM_ (validateClean doc methods) methods

validateClean :: AstDoc -> [FinishedMethod] -> FinishedMethod -> IO ()
validateClean doc context method =
  case validateFinishedMethod (provided doc) (labelMap doc) context method of
    Left why -> ioError (userError ("clean method refused validation "
      ++ fmName method ++ ": " ++ why))
    Right () -> pure ()

-- | Six methods (the five plus a forged @b1@ duplicate) refuse the
-- five-method count gate; the duplicate-declaration gate itself is
-- covered by 'negativeSharedInfoIndex' on a five-method collection.
negativeSixthDuplicate :: AstDoc -> [FinishedMethod] -> IO ()
negativeSixthDuplicate doc methods = do
  let sixth = case indexTotal 1 methods of
        Just dup -> methods ++ [dup]
        Nothing -> methods
  assert "six-method collection is really six" (length sixth == 6)
  assert "six-method collection refuses the count gate"
    (isLeft (assembleModule realDocHash syntheticSrcMarker doc testImports testStatics sixth))

-- | Two methods declaring the same info index refuse at the duplicate
-- @(owner,index)@ declaration gate.
negativeSharedInfoIndex :: AstDoc -> [FinishedMethod] -> IO ()
negativeSharedInfoIndex doc methods =
  assert "two methods sharing info index 1 refuse"
    (isLeft (assembleModule realDocHash syntheticSrcMarker doc testImports testStatics
      (withMethod 3 (setInfoIndex 1) methods)))

-- | The five with the @b1@/@b3@ info records swapped refuse per-method
-- agreement: @b1@ no longer declares index 1 as a formal-1 FUNCTION.
negativeSwappedInfos :: AstDoc -> [FinishedMethod] -> IO ()
negativeSwappedInfos doc methods =
  assert "b1/b3 info records swapped refuse per-method agreement"
    (isLeft (assembleModule realDocHash syntheticSrcMarker doc testImports testStatics
      (swapMethodInfos 1 3 methods)))

-- | A Pap call into @b1@'s info index validated against the singleton
-- context @[b3]@ refuses a missing-@b1@-declaration: @b3@ is admitted
-- inside the five, but the singleton context lacks @b1@'s declaration,
-- so the operand cannot bind. A missing declaration never admits.
negativeForgedPapOutside :: AstDoc -> [FinishedMethod] -> IO ()
negativeForgedPapOutside doc methods = case drop 3 methods of
  (b3 : _) -> do
    case validateFinishedMethod (provided doc) (labelMap doc) methods b3 of
      Left why -> ioError (userError ("b3 refused inside the five: " ++ why))
      Right () -> pure ()
    assert "Pap into b1's info without b1's declaration refuses"
      (isLeft (validateFinishedMethod (provided doc) (labelMap doc) [b3] b3))
  _ -> ioError (userError "forged Pap negative needs the five methods")

-- | Assembling the five under swapped doc/src hashes refuses agreement:
-- carried provenance must equal the bound hashes.
negativeSwappedHashes :: AstDoc -> [FinishedMethod] -> IO ()
negativeSwappedHashes doc methods =
  assert "methods assembled under swapped doc/src hashes refuse agreement"
    (isLeft (assembleModule syntheticSrcMarker realDocHash doc testImports testStatics methods))

-- | Retargeting @b3@'s Pap operand index to the thunk (index 0) refuses
-- operand binding: the thunk is not a declared formal function.
negativePapRetargetToThunk :: AstDoc -> [FinishedMethod] -> IO ()
negativePapRetargetToThunk doc methods = case drop 3 methods of
  (b3 : _) -> do
    let mutated = retargetPapOperand 0 b3
    assert "retarget actually changes b3" (fmCode mutated /= fmCode b3)
    let context = withMethod 3 (retargetPapOperand 0) methods
    indexed <- case indexTotal 3 context of
      Just method -> pure method
      Nothing -> ioError (userError "Pap retarget negative needs method b3 at index 3")
    assert "b3 Pap retargeted to the thunk refuses operand binding"
      (isLeft (validateFinishedMethod (provided doc) (labelMap doc) context indexed))
    assert "retargeted collection refuses assembly"
      (isLeft (assembleModule realDocHash syntheticSrcMarker doc testImports testStatics context))
  _ -> ioError (userError "Pap retarget negative needs the five methods")
