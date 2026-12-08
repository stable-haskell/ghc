-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Producer-vs-vector acceptance for the Hello tail-call methods: runs
-- the real 'lowerHelloTailCalls' producer over the retained Hello
-- fixture, encodes each of the five methods and compares field-by-field
-- against the committed @b0@..@b4@ vector documents: canonical key
-- order, binding, owner, name, descriptor, maxLocals, the full op
-- sequence, the single info index/kind/formal-arity, the pinned real
-- doc hash and the pinned synthetic source marker. Any mismatch is a
-- loud 'IO' failure naming method and field. All five then validate
-- with 'validateFinishedMethod' against the five as module context.
-- Negatives (in memory only; the committed vectors are never altered):
-- a retargeted imports ldc fails re-validation against the collection,
-- a dropped op fails decode-or-validate, and a permuted imports table
-- fails at the producer. Reads the Hello fixture (first @argv@ entry,
-- else the repo-root-relative default below) and the vector directory
-- (optional second @argv@ entry, else the default below); no JVM
-- execution.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , encodeFinishedMethod
  , fmBinding
  , fmCode
  , fmDescriptor
  , fmDocHash
  , fmInfos
  , fmMaxLocals
  , fmName
  , fmOwner
  , fmSrcHash
  , miFormalArity
  , miIndex
  , miKind
  , miName
  , parseFinishedMethod
  , validateFinishedMethod
  )
import Jstg.Ast
  ( AstDoc
  , astUnit
  , readAstDoc
  )
import Jstg.Json (JVal (..), parseJson)
import ModuleScaffold (assembleModule)
import ModuleTailLower
  ( infoColonMain
  , infoMain1
  , infoMain2
  , infoMain4
  , infoMainMain
  , lowerHelloTailCalls
  , tailDescriptor
  , tailEntryLabel
  , tailMaxLocals
  , tailOwner
  , tailTargets
  )
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  let fixturePath = case argv of
        (path : _) -> path
        _ -> "tests/e2e/fixtures-finished-method/hello-main.jstg.json"
  let vectorDir = case argv of
        (_ : dir : _) -> dir
        _ -> "tests/e2e/fixtures-finished-method/hello-tail-methods"
  text <- readFile fixturePath
  doc <- case parseJson text >>= readAstDoc of
    Left why -> ioError (userError ("hello fixture refused: " ++ why))
    Right parsed -> pure parsed
  methods <- case lowerHelloTailCalls realDocHash syntheticSrcMarker doc testImports testStatics of
    Left why -> ioError (userError ("hello tail lowering refused: " ++ why))
    Right lowered -> pure lowered
  assert "five tail methods" (length methods == 5)
  assert "methods are b0..b4 in document order"
    (map fmName methods == map laneTag expectedLanes)
  assert "bindings follow the fixture identities"
    (map fmBinding methods == provided doc)
  decodedFive <- mapM (uncurry (checkLane vectorDir)) (zip expectedLanes methods)
  mapM_ (validateAgainst doc methods) methods
  mapM_ (validateAgainst doc decodedFive) decodedFive
  boundAssembly doc methods
  negativeRetarget doc methods decodedFive
  negativeDroppedOp doc decodedFive
  negativePermutedImports doc
  putStrLn "ModuleTailVsVectorCheck: producer-vs-vector acceptance passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

checkEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
checkEq label got want =
  unless (got == want)
    (Left (label ++ ": mismatch: got " ++ show got ++ ", want " ++ show want))

-- | The retained Hello fixture's real document hash, also carried by
-- every committed vector's @doc_sha256@.
realDocHash :: String
realDocHash = "59f0943124b6b91b889c9f42f55036503ce8ff2c9175e27658183824c7f504c5"

-- | Synthetic source marker carried by every committed vector's
-- @source_sha256@: the sha256 of the ASCII string
-- @hello-main-acceptance-test-v1@. Vector provenance, never production:
-- the real capture's source hash is recorded in the fixtures
-- PROVENANCE file and must never be substituted here.
syntheticSrcMarker :: String
syntheticSrcMarker = "7b7f9d2aa18bdea145fe5b31589d5715f5b7f165ebb755d19b422c4bcf65ce03"

-- | One acceptance lane: vector tag, expected op count, expected
-- imports-window indices in order, and the expected single info
-- index/kind/formal-arity.
data Lane = Lane
  { laneTag :: String
  , laneOpCount :: Int
  , laneImports :: [Int]
  , laneInfoIndex :: Int
  , laneInfoKind :: InfoKind
  , laneInfoArity :: Int
  }

-- | The five lanes in document order: @b0@ is the updatable CAF thunk
-- (17 ops, dispatches @imports[0]@), @b1@ banks three reference values
-- (33 ops, dispatches @imports[1]@), @b2@ and @b4@ are pure info
-- hand-offs (9 ops each, no table reads), and @b3@ banks the @Pap@
-- function value (18 ops, dispatches @imports[2]@).
expectedLanes :: [Lane]
expectedLanes =
  [ Lane "b0" 17 [0] infoMain2 Thunk 0
  , Lane "b1" 33 [1] infoMain1 Function 1
  , Lane "b2" 9 [] infoMainMain Function 1
  , Lane "b3" 18 [2] infoMain4 Function 1
  , Lane "b4" 9 [] infoColonMain Function 1
  ]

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

-- | Every imports-table load of a method body, in order.
importsLoads :: FinishedMethod -> [Int]
importsLoads method = go (fmCode method)
  where
    go (FGetField _ field _ : FLdcInt n : FArrayLoad : rest)
      | field == "imports" = n : go rest
    go (_ : rest) = go rest
    go [] = []

checkLane :: FilePath -> Lane -> FinishedMethod -> IO FinishedMethod
checkLane vectorDir lane produced = do
  let tag = laneTag lane
  assert (tag ++ ": producer method carries the lane tag") (fmName produced == tag)
  raw <- readFile (vectorDir ++ "/" ++ tag ++ ".json")
  decoded <- case parseFinishedMethod raw of
    Left why -> ioError (userError (tag ++ ": vector refused: " ++ why))
    Right parsed -> pure parsed
  assert (tag ++ ": canonical bytes pin canonical key order")
    (encodeFinishedMethod decoded == raw)
  case keyOrder tag raw decoded of
    Left why -> ioError (userError why)
    Right () -> pure ()
  case compareMethod tag produced decoded of
    Left why -> ioError (userError why)
    Right () -> pure ()
  assert (tag ++ ": owner") (fmOwner produced == tailOwner)
  assert (tag ++ ": descriptor") (fmDescriptor produced == tailDescriptor)
  assert (tag ++ ": maxLocals") (fmMaxLocals produced == tailMaxLocals)
  assert (tag ++ ": doc_sha256 pins the real doc hash")
    (fmDocHash produced == realDocHash)
  assert (tag ++ ": source_sha256 pins the synthetic marker")
    (fmSrcHash produced == syntheticSrcMarker)
  assert (tag ++ ": op count") (length (fmCode produced) == laneOpCount lane)
  assert (tag ++ ": imports windows") (importsLoads produced == laneImports lane)
  checkInfo lane produced
  pure decoded

checkInfo :: Lane -> FinishedMethod -> IO ()
checkInfo lane method = case fmInfos method of
  [info] -> do
    let tag = laneTag lane
    assert (tag ++ ": single info index") (miIndex info == laneInfoIndex lane)
    assert (tag ++ ": single info kind") (miKind info == laneInfoKind lane)
    assert (tag ++ ": single info formal arity")
      (miFormalArity info == laneInfoArity lane)
    assert (tag ++ ": single info entry name") (miName info == tailEntryLabel)
  _ -> ioError (userError (laneTag lane ++ ": infos is not exactly one record"))

-- | Field-by-field producer-vs-vector comparison. Op sequences compare
-- by first mismatch index so a failure names the method, the field
-- and the exact op position.
compareMethod :: String -> FinishedMethod -> FinishedMethod -> Either String ()
compareMethod tag produced expected = do
  checkEq (tag ++ ".binding") (fmBinding produced) (fmBinding expected)
  checkEq (tag ++ ".owner") (fmOwner produced) (fmOwner expected)
  checkEq (tag ++ ".name") (fmName produced) (fmName expected)
  checkEq (tag ++ ".descriptor") (fmDescriptor produced) (fmDescriptor expected)
  checkEq (tag ++ ".max_locals") (fmMaxLocals produced) (fmMaxLocals expected)
  checkEq (tag ++ ".doc_sha256") (fmDocHash produced) (fmDocHash expected)
  checkEq (tag ++ ".source_sha256") (fmSrcHash produced) (fmSrcHash expected)
  checkEq (tag ++ ".infos") (fmInfos produced) (fmInfos expected)
  checkEq (tag ++ ".code length")
    (length (fmCode produced)) (length (fmCode expected))
  case firstMismatch (fmCode produced) (fmCode expected) of
    Nothing -> Right ()
    Just i -> Left (tag ++ ".code: op mismatch at index " ++ show i)

firstMismatch :: Eq a => [a] -> [a] -> Maybe Int
firstMismatch xs ys = go 0 xs ys
  where
    go _ [] [] = Nothing
    go i [] (_ : _) = Just i
    go i (_ : _) [] = Just i
    go i (x : xs') (y : ys')
      | x == y = go (i + 1) xs' ys'
      | otherwise = Just i

validateAgainst :: AstDoc -> [FinishedMethod] -> FinishedMethod -> IO ()
validateAgainst doc context method =
  case validateFinishedMethod (provided doc) (labelMap doc) context method of
    Left why -> ioError (userError ("collection validation refused "
      ++ fmName method ++ ": " ++ why))
    Right () -> pure ()

-- | The real bound module entry is exercised, not bypassed: the
-- produced methods join the scaffold assembly, which resolves the
-- tables internally and re-lowers the same document, hashes and tables.
boundAssembly :: AstDoc -> [FinishedMethod] -> IO ()
boundAssembly doc methods =
  case assembleModule realDocHash syntheticSrcMarker doc testImports testStatics methods of
    Left why -> ioError (userError ("bound assembly refused: " ++ why))
    Right _ -> pure ()

-- | Canonical top-level, binding, info and per-op key order, read off
-- the parsed vector document (the parser preserves key order) and
-- keyed against the decoded method's op sequence. Byte identity with
-- the re-encoded method (checked by the caller) additionally pins
-- separators and scalar spellings.
keyOrder :: String -> String -> FinishedMethod -> Either String ()
keyOrder tag raw method = do
  val <- parseJson raw
  kvs <- expectObj (tag ++ ": vector") val
  checkEq (tag ++ ": top-level key order") (map fst kvs) topLevelKeys
  binding <- lookupKey (tag ++ ": vector") "binding" kvs
  checkKeySequence (tag ++ ": binding key order") bindingKeys binding
  infosVal <- lookupKey (tag ++ ": vector") "infos" kvs
  infosItems <- expectArr (tag ++ ": infos") infosVal
  unless (length infosItems == length (fmInfos method))
    (Left (tag ++ ": infos length disagrees with the decoded method"))
  mapM_ (checkKeySequence (tag ++ ": info key order") infoKeys) infosItems
  codeVal <- lookupKey (tag ++ ": vector") "code" kvs
  codeItems <- expectArr (tag ++ ": code") codeVal
  unless (length codeItems == length (fmCode method))
    (Left (tag ++ ": code length disagrees with the decoded method"))
  mapM_ checkOpKeys (zip (fmCode method) codeItems)
  where
    checkOpKeys (op, item) =
      checkKeySequence (tag ++ ": op key order") (expectedOpKeys op) item

expectObj :: String -> JVal -> Either String [(String, JVal)]
expectObj _ctx (JObj kvs) = Right kvs
expectObj ctx _ = Left ("expected object at " ++ ctx)

expectArr :: String -> JVal -> Either String [JVal]
expectArr _ctx (JArr vs) = Right vs
expectArr ctx _ = Left ("expected array at " ++ ctx)

lookupKey :: String -> String -> [(String, JVal)] -> Either String JVal
lookupKey ctx key kvs = case lookup key kvs of
  Just val -> Right val
  Nothing -> Left ("missing key \"" ++ key ++ "\" at " ++ ctx)

checkKeySequence :: String -> [String] -> JVal -> Either String ()
checkKeySequence ctx want item = do
  kvs <- expectObj ctx item
  checkEq ctx (map fst kvs) want

topLevelKeys :: [String]
topLevelKeys =
  ["binding", "code", "descriptor", "doc_sha256", "infos", "max_locals"
  , "method_schema", "name", "owner", "profile", "source_sha256"]

bindingKeys :: [String]
bindingKeys = ["entity", "module", "name", "ns", "unit"]

infoKeys :: [String]
infoKeys =
  ["capture_words_full_width", "formal_arity", "incoming_r"
  , "incoming_w", "index", "kind", "name", "saved_r", "saved_w"]

expectedOpKeys :: FinishedOp -> [String]
expectedOpKeys op = case op of
  FLabel _ -> ["name", "op"]
  FGoto _ -> ["op", "target"]
  FIfNe _ -> ["op", "target"]
  FLoadWord _ -> ["op", "slot"]
  FLoadRef _ -> ["op", "slot"]
  FLoadInt _ -> ["op", "slot"]
  FStoreWord _ -> ["op", "slot"]
  FStoreRef _ -> ["op", "slot"]
  FStoreInt _ -> ["op", "slot"]
  FLdcInt _ -> ["op", "value"]
  FLdcLong _ -> ["op", "value"]
  FGetField _ _ _ -> ["descriptor", "name", "op", "owner"]
  FPutField _ _ _ -> ["descriptor", "name", "op", "owner"]
  FCheckCast _ -> ["class", "op"]
  FArrayLoad -> ["op"]
  FArrayLoadLong -> ["op"]
  FArrayLoadInt -> ["op"]
  FArrayStore -> ["op"]
  FArrayStoreLong -> ["op"]
  FArrayStoreByte -> ["op"]
  FNew _ -> ["class", "op"]
  FNewWordArray _ -> ["count", "op"]
  FNewRefArray _ -> ["count", "op"]
  FNewByteArray _ -> ["count", "op"]
  FDup -> ["op"]
  FPop -> ["op"]
  FPop2 -> ["op"]
  FInvokeSpecial _ _ _ -> ["descriptor", "name", "op", "owner"]
  FInvokeStatic _ _ _ -> ["descriptor", "name", "op", "owner"]
  FInvokeVirtual _ _ _ -> ["descriptor", "name", "op", "owner"]
  FInvokeDynamic _ _ _ -> ["bootstrap", "descriptor", "name", "op"]
  FImportDynamic _ _ _ _ _ -> ["arity", "descriptor", "module", "op", "symbol", "unit"]
  FIAdd -> ["op"]
  FI2L -> ["op"]
  FLMul -> ["op"]
  FLAdd -> ["op"]
  FLSub -> ["op"]
  FLCmp -> ["op"]
  FLAnd -> ["op"]
  FLOr -> ["op"]
  FLXor -> ["op"]
  FLShl -> ["op"]
  FLShr -> ["op"]
  FLUShr -> ["op"]
  FL2I -> ["op"]
  FFAdd -> ["op"]
  FDAdd -> ["op"]
  FFMul -> ["op"]
  FDMul -> ["op"]
  FFDiv -> ["op"]
  FDDiv -> ["op"]
  FF2D -> ["op"]
  FD2F -> ["op"]
  FFCmpG -> ["op"]
  FFCmpL -> ["op"]
  FDCmpG -> ["op"]
  FDCmpL -> ["op"]
  FIfEq _ -> ["op", "target"]
  FIfLt _ -> ["op", "target"]
  FIReturn -> ["op"]
  FAReturn -> ["op"]
  FLReturn -> ["op"]
  FReturn -> ["op"]

-- | Retarget the first imports-window @ldc@ of a method to index 0.
retargetImports :: [FinishedOp] -> [FinishedOp]
retargetImports (FGetField owner field desc : FLdcInt _ : FArrayLoad : rest)
  | field == "imports" =
      FGetField owner field desc : FLdcInt 0 : FArrayLoad : rest
retargetImports (op : rest) = op : retargetImports rest
retargetImports [] = []

-- | Drop the @aaload@ closing the first imports window, leaving a
-- table array live past its read window.
dropImportsClose :: [FinishedOp] -> [FinishedOp]
dropImportsClose (FGetField owner field desc : FLdcInt i : FArrayLoad : rest)
  | field == "imports" = FGetField owner field desc : FLdcInt i : rest
dropImportsClose (op : rest) = op : dropImportsClose rest
dropImportsClose [] = []

-- | A vector with a retargeted imports ldc refuses re-validation
-- against the collection. Re-validation is decode, carrier validation
-- against the five-method collection, then op equality against the
-- real producer. The carrier validator is deliberately value-blind on
-- table indices (index bounds live in the scaffold contract the
-- producer owns), so the retarget (@b1@ imports 1 -> 0) decodes and
-- carrier-validates yet must fail the producer equality gate.
negativeRetarget :: AstDoc -> [FinishedMethod] -> [FinishedMethod] -> IO ()
negativeRetarget doc produced decodedFive = case (produced, decodedFive) of
  (_ : p1 : _, _ : d1 : _) -> do
    let mutated = d1 { fmCode = retargetImports (fmCode d1) }
    assert "retarget actually changes b1" (fmCode mutated /= fmCode d1)
    back <- case parseFinishedMethod (encodeFinishedMethod mutated) of
      Left why -> ioError (userError ("retargeted vector refused decode: " ++ why))
      Right parsed -> pure parsed
    case validateFinishedMethod (provided doc) (labelMap doc) decodedFive back of
      Left why -> ioError (userError ("retargeted vector refused carrier validation: " ++ why))
      Right () -> pure ()
    assert "retargeted imports ldc refuses re-validation against the collection"
      (isLeft (compareMethod "b1" p1 back))
  _ -> ioError (userError "retarget negative needs the five methods")

-- | A vector with a dropped op refuses at decode-or-validate: the
-- remaining ops still decode, but the orphaned table load escapes its
-- read window and carrier validation refuses.
negativeDroppedOp :: AstDoc -> [FinishedMethod] -> IO ()
negativeDroppedOp doc decodedFive = case decodedFive of
  (d0 : _) -> do
    let mutated = d0 { fmCode = dropImportsClose (fmCode d0) }
    assert "drop actually removes the imports close"
      (length (fmCode mutated) + 1 == length (fmCode d0))
    back <- case parseFinishedMethod (encodeFinishedMethod mutated) of
      Left _ -> ioError (userError "dropped-op vector refused decode, want validation refusal")
      Right parsed -> pure parsed
    assert "dropped op refuses validation"
      (isLeft (validateFinishedMethod (provided doc) (labelMap doc) decodedFive back))
  _ -> ioError (userError "dropped-op negative needs the five methods")

-- | Swap the first two imports: the table is no longer the callable
-- externals in document order, so the producer refuses.
permuteImports :: [LM.Identity] -> [LM.Identity]
permuteImports (first : second : rest) = second : first : rest
permuteImports others = others

-- | A run with a permuted imports table refuses at the producer.
negativePermutedImports :: AstDoc -> IO ()
negativePermutedImports doc =
  assert "permuted imports table refuses at the producer"
    (isLeft (lowerHelloTailCalls realDocHash syntheticSrcMarker doc
      (permuteImports testImports) testStatics))
