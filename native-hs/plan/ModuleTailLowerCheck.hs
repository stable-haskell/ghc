-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the Hello tail-call producer: the five fixture
-- closures lower to methods that validate against the fixture identities
-- and labels with canonical round-trips and byte-identity re-encoding,
-- while a non-tail body, an unknown callee, an arity mismatch and the
-- non-closure bindings refuse. Reads the retained Hello fixture (first
-- @argv@ entry, else the repo-root-relative default below); no JVM
-- execution.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod
  , FinishedOp (..)
  , encodeFinishedMethod
  , fmBinding
  , fmCode
  , fmName
  , parseFinishedMethod
  , validateFinishedMethod
  )
import Jstg.Ast
  ( AstBind (AstBind)
  , AstDoc
  , AstExpr (AstApp, AstLit)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup, AstString)
  , AstLiteral (NumberLiteral)
  , AstRhs (AstClosure, AstConRhs)
  , Entity (BindingEntity)
  , astItems
  , astUnit
  , binderIdent
  , identModule
  , identName
  , readAstDoc
  )
import Jstg.Json (parseJson)
import ModuleTailLower
  ( helloCallableIdentities
  , lowerHelloTailCalls
  , lowerTailItem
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
  positiveFive doc
  refusalRows doc
  putStrLn "ModuleTailLowerCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

-- | The method names the producer assigns in document order.
expectedNames :: [String]
expectedNames = [method | (_, _, method) <- tailTargets]

-- | The fixture identities the producer mints methods for.
expectedBindings :: AstDoc -> [LM.Identity]
expectedBindings doc =
  [ LM.Identity "binding" (astUnit doc) modul name "v" Nothing Nothing
  | (modul, name, _) <- tailTargets
  ]

-- | The admitted callable identities: the three called externals.
testUnpack :: LM.Identity
testUnpack = LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackCString#" "v" Nothing Nothing

testStdout :: LM.Identity
testStdout = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing

testHPutStr2 :: LM.Identity
testHPutStr2 = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing

testRunMainIO1 :: LM.Identity
testRunMainIO1 = LM.Identity "binding" "ghc-internal" "GHC.Internal.TopHandler" "runMainIO1" "v" Nothing Nothing

testTrue :: LM.Identity
testTrue = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing

-- | The erased external: @void#@ has no physical representation.
testVoid :: LM.Identity
testVoid = LM.Identity "binding" "ghc-internal" "GHC.Internal.Prim" "void#" "v" Nothing Nothing

-- | The callable import table for this check: exactly the three called
-- externals in document order. Positions resolve unpackCString#->0,
-- hPutStr2->1, runMainIO1->2. Value externals ride statics; @void#@
-- is erased and appears in neither table.
testImports :: [LM.Identity]
testImports = [testUnpack, testHPutStr2, testRunMainIO1]

-- | The scaffold statics table for this check, in first-use order across
-- @b0@..@b4@: the @main3@ string bytes, @stdout@, the own @main2@ CAF
-- cell and the @True@ value. Positions resolve main3->0, stdout->1,
-- main2->2, True->3.
testStatics :: [LM.Identity]
testStatics =
  [ LM.Identity "binding" "main" "Main" "main3" "v" Nothing Nothing
  , testStdout
  , LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing
  , testTrue
  ]

-- | Every table load of one module field in a method body, in order:
-- only the read window @getfield,ldc,aaload@ admits the array.
tableLoads :: String -> FinishedMethod -> [Int]
tableLoads field method = go (fmCode method)
  where
    go (FGetField _ f _ : FLdcInt n : FArrayLoad : rest)
      | f == field = n : go rest
    go (_ : rest) = go rest
    go [] = []

-- | The fiber bank stores a method body performs, in order: each store
-- is the bank header @aload 1, getfield bank, ldc slot@ closed by the
-- value sequence's @aastore@/@aastore-long@. Loads alone never prove a
-- bank write, so the stores discriminate the actual banks; the field
-- discriminates word (@w@) from reference (@r@) banks.
bankStores :: FinishedMethod -> [(Int, String)]
bankStores method = go (fmCode method)
  where
    go (FLoadRef 1 : FGetField _ f _ : FLdcInt r : rest)
      | f == "r" || f == "w" = case closeStore rest of
          Just after -> (r, f) : go after
          Nothing -> go rest
    go (_ : rest) = go rest
    go [] = []
    closeStore (FArrayStore : after) = Just after
    closeStore (FArrayStoreLong : after) = Just after
    closeStore (_ : rest) = closeStore rest
    closeStore [] = Nothing

positiveFive :: AstDoc -> IO ()
positiveFive doc = do
  case helloCallableIdentities doc of
    Left why -> ioError (userError ("callable projection refused: " ++ why))
    Right projected ->
      assert "imports table is the callable triple" (projected == testImports)
  methods <- case lowerHelloTailCalls docHash srcHash doc testImports testStatics of
    Left why -> ioError (userError ("hello tail lowering refused: " ++ why))
    Right lowered -> pure lowered
  assert "five tail methods" (length methods == 5)
  assert "methods are b0..b4 in document order" (map fmName methods == expectedNames)
  let provided = expectedBindings doc
  assert "bindings follow the fixture identities" (map fmBinding methods == provided)
  (m2, m1, mm, m4, mc) <- case methods of
    [a0, a1, a2, a3, a4] -> pure (a0, a1, a2, a3, a4)
    _ -> ioError (userError "expected exactly five tail methods")
  assert "main2 reads its Addr at statics 0" (tableLoads "statics" m2 == [0])
  assert "main2 dispatches unpackCString# at imports 0" (tableLoads "imports" m2 == [0])
  assert "main2 writes ref bank slot 0" (bankStores m2 == [(0, "r")])
  assert "main1 reads stdout, main2, True at statics 1,2,3"
    (tableLoads "statics" m1 == [1, 2, 3])
  assert "main1 dispatches hPutStr2 at imports 1" (tableLoads "imports" m1 == [1])
  assert "main1 writes ref bank slots 0,1,2" (bankStores m1 == [(0, "r"), (1, "r"), (2, "r")])
  assert "Main.main dispatches main1 with no bank writes"
    (tableLoads "statics" mm == [] && tableLoads "imports" mm == [] && bankStores mm == [])
  assert "main4 reads main1 info at infos 1" (tableLoads "infos" m4 == [1])
  assert "main4 writes ref bank slot 0" (bankStores m4 == [(0, "r")])
  assert "main4 dispatches runMainIO1 at imports 2" (tableLoads "imports" m4 == [2])
  assert ":Main.main dispatches main4 with no bank writes"
    (tableLoads "statics" mc == [] && tableLoads "imports" mc == [] && bankStores mc == [])
  assert "word bank store discriminated"
    (bankStores m2 { fmCode = wordBankCode } == [(0, "w")])
  permutedStatics doc
  let labelMap = zip provided ([0, 1, 2, 3, 4] :: [Integer])
  mapM_ (checkMethod provided labelMap methods) methods

-- | A permuted statics table resolves by identity, not position: the
-- same document lowered against the reversed table loads the reversed
-- positions while banks and imports stay put.
permutedStatics :: AstDoc -> IO ()
permutedStatics doc = do
  let permuted = reverse testStatics
  methods <- case lowerHelloTailCalls docHash srcHash doc testImports permuted of
    Left why -> ioError (userError ("permuted statics refused: " ++ why))
    Right lowered -> pure lowered
  (m2, m1, m4) <- case methods of
    [a0, a1, _, a3, _] -> pure (a0, a1, a3)
    _ -> ioError (userError "expected exactly five tail methods")
  assert "permuted statics resolve main3 at 3" (tableLoads "statics" m2 == [3])
  assert "permuted statics resolve stdout, main2, True at 2,1,0"
    (tableLoads "statics" m1 == [2, 1, 0])
  assert "permuted statics keep imports positions" (tableLoads "imports" m1 == [1])
  assert "permuted statics keep bank slots" (bankStores m1 == [(0, "r"), (1, "r"), (2, "r")])
  assert "permuted statics keep Pap bank slot" (bankStores m4 == [(0, "r")])

-- | A synthetic word-bank write shape: the inspector control for the
-- word bank, which no Hello tail body exercises. This tests the
-- inspector, not the producer.
wordBankCode :: [FinishedOp]
wordBankCode =
  [ FLabel "e"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
  , FLdcLong 9
  , FArrayStoreLong
  ]

checkMethod :: [LM.Identity] -> [(LM.Identity, Integer)] -> [FinishedMethod] -> FinishedMethod -> IO ()
checkMethod provided labelMap methods method = do
  let text = encodeFinishedMethod method
  back <- case parseFinishedMethod text of
    Left why -> ioError (userError ("tail method refused: " ++ why))
    Right decoded -> pure decoded
  assert ("tail method round-trips: " ++ fmName method) (back == method)
  assert ("tail method re-encodes byte-identically: " ++ fmName method)
    (encodeFinishedMethod back == text)
  case validateFinishedMethod provided labelMap methods method of
    Left why -> ioError (userError ("tail method invalid: " ++ why))
    Right () -> pure ()

-- | A non-application body for the mutation rows below.
litBody :: AstExpr
litBody = AstLit (NumberLiteral "int" "3")

-- | A callee no admitted spine knows.
unknownCallee :: AstIdent
unknownCallee =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.TopHandler") "v" "noSuchHandler" Nothing Nothing

-- | Rewrite the body of one named closure, leaving every other item alone.
mapNamedRhs :: AstDoc -> String -> String -> (AstExpr -> AstExpr) -> AstDoc
mapNamedRhs doc modul name change = doc { astItems = map fix (astItems doc) }
  where
    fix item = case item of
      AstBindGroup False [AstBind binder (AstClosure u c f as body r d)]
        | named binder ->
            AstBindGroup False [AstBind binder (AstClosure u c f as (change body) r d)]
      _ -> item
    named binder = case binderIdent binder of
      AstIdent BindingEntity (Just unit) (Just modul_) "v" name_ Nothing Nothing ->
        unit == astUnit doc && modul_ == modul && name_ == name
      _ -> False

findItem :: (AstItem -> Bool) -> AstDoc -> Maybe AstItem
findItem wanted doc = case filter wanted (astItems doc) of
  (found : _) -> Just found
  _ -> Nothing

isStringItem :: AstItem -> Bool
isStringItem (AstString _ _) = True
isStringItem _ = False

isConItem :: AstItem -> Bool
isConItem (AstBindGroup False [AstBind _ (AstConRhs _ _ _ _)]) = True
isConItem _ = False

-- | Swap the two reordered closure groups (positions 3 and 4).
swapClosures :: AstDoc -> AstDoc
swapClosures doc = case astItems doc of
  (a : b : c : d : e : rest) -> doc { astItems = a : b : c : e : d : rest }
  _ -> doc

-- | Mark the group at a document position recursive.
markRecursiveAt :: Int -> AstDoc -> AstDoc
markRecursiveAt i doc =
  doc { astItems = [if k == i then rec x else x | (k, x) <- zip [0 :: Int ..] (astItems doc)] }
  where
    rec (AstBindGroup _ bs) = AstBindGroup True bs
    rec x = x

-- | Total document-item projection: @itemAt i@ is @Just@ the @i@-th
-- item (zero-based) and @Nothing@ past the end. Replaces the former
-- partial @(!!)@ sites with @drop@-based selection, which is total.
itemAt :: Int -> AstDoc -> Maybe AstItem
itemAt i doc = case drop i (astItems doc) of
  (item : _) -> Just item
  [] -> Nothing

-- | Append a duplicate of one group. The index resolves totally: an
-- out-of-range index leaves the document unchanged, so the inventory
-- gate still refuses for a real reason instead of crashing.
appendGroupAt :: Int -> AstDoc -> AstDoc
appendGroupAt i doc = case itemAt i doc of
  Just item -> doc { astItems = astItems doc ++ [item] }
  Nothing -> doc

-- | Append a renamed duplicate of one indexed group. A missing index
-- leaves the document unchanged, so the refusal leg fails loudly
-- instead of crashing.
appendRenamedGroup :: String -> String -> Bool -> Int -> AstDoc -> AstDoc
appendRenamedGroup modul name rec i doc = case itemAt i doc of
  Just item -> appendItem (renameGroup modul name rec item) doc
  Nothing -> doc

-- | Duplicate the first static, totally: the empty table stays empty
-- and the producer then refuses on the missing static instead.
duplicateFirstStatic :: [LM.Identity] -> [LM.Identity]
duplicateFirstStatic table = case table of
  (first : _) -> table ++ [first]
  [] -> table

-- | Append one more item to the document: the inventory count gate
-- refuses anything beyond the eleven admitted items, while all five
-- required closures stay present so the refusal cannot be blamed on a
-- missing target.
appendItem :: AstItem -> AstDoc -> AstDoc
appendItem item doc = doc { astItems = astItems doc ++ [item] }

-- | Rename the binder of a singleton group, keeping its body, and
-- optionally mark the group recursive: an otherwise valid closure
-- under an unknown name, or a hidden recursive group.
renameGroup :: String -> String -> Bool -> AstItem -> AstItem
renameGroup modul name rec item = case item of
  AstBindGroup _ [AstBind binder rhs] ->
    AstBindGroup rec [AstBind (binder { binderIdent = (binderIdent binder) { identModule = Just modul, identName = name } }) rhs]
  _ -> item

refusalRows :: AstDoc -> IO ()
refusalRows doc = do
  assert "non-tail body refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (mapNamedRhs doc "Main" "main1" (const litBody)) testImports testStatics))
  assert "unknown callee refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (mapNamedRhs doc "Main" "main4" swapCallee) testImports testStatics))
  assert "arity mismatch refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (mapNamedRhs doc "Main" "main1" shorten) testImports testStatics))
  assert "reordered closures refuse"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (swapClosures doc) testImports testStatics))
  assert "duplicated closure refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (appendGroupAt 4 doc) testImports testStatics))
  assert "extra trailing closure refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (appendGroupAt 6 doc) testImports testStatics))
  assert "recursive group refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (markRecursiveAt 4 doc) testImports testStatics))
  assert "distinct unknown closure refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (appendRenamedGroup "Main" "main1X" False 4 doc)
      testImports testStatics))
  assert "hidden recursive group refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash
      (appendRenamedGroup "Main" "mainHidden" True 6 doc)
      testImports testStatics))
  assert "foreign imports table refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash doc
      (drop 1 testImports) testStatics))
  assert "value external in imports refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash doc
      [testUnpack, testStdout, testHPutStr2] testStatics))
  assert "void# in imports refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash doc
      (testImports ++ [testVoid]) testStatics))
  assert "void# in statics refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash doc
      testImports (testStatics ++ [testVoid])))
  assert "missing static refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash doc
      testImports (drop 1 testStatics)))
  assert "duplicated static refuses"
    (isLeft (lowerHelloTailCalls docHash srcHash doc
      testImports (duplicateFirstStatic testStatics)))
  case findItem isStringItem doc of
    Just str -> assert "string binding has no method"
      (isLeft (lowerTailItem docHash srcHash "b0" doc str testImports testStatics))
    Nothing -> ioError (userError "fixture is missing its string items")
  case findItem isConItem doc of
    Just con -> assert "static binding has no method"
      (isLeft (lowerTailItem docHash srcHash "b0" doc con testImports testStatics))
    Nothing -> ioError (userError "fixture is missing its con-static items")
  where
    swapCallee body = case body of
      AstApp _ args -> AstApp unknownCallee args
      _ -> body
    shorten body = case body of
      AstApp fun args -> AstApp fun (take 3 args)
      _ -> body
