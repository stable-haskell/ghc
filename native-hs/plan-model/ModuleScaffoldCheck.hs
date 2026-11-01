-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the whole-module scaffold assembly: the five
-- fixture tail closures assemble against the pinned callable triple and
-- the four resolved statics with @void#@ erasure, every method
-- round-trips through encode/parse/validate with byte-identity
-- re-encoding, and each 'assembleModule' gate refuses on its own mutated
-- axis. Reads the retained Hello fixture (first @argv@ entry, else the
-- repo-root-relative default below); no JVM execution.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod
  , FinishedOp (FLabel)
  , InfoKind (Thunk)
  , MethodInfo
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
  , miCaptureFullWidth
  , miFormalArity
  , miIncomingR
  , miIncomingW
  , miIndex
  , miKind
  , miName
  , miSavedR
  , miSavedW
  , parseFinishedMethod
  , validateFinishedMethod
  )
import Jstg.Ast
  ( AstDoc
  , astUnit
  , readAstDoc
  )
import Jstg.Json (parseJson)
import ModuleLexicalCarrierContext
  ( validateRequestFinishedMethodsWithScopes
  , validateRequestFinishedMethodsWithScopesAndCapturedInfos
  )
import ModuleRequest (ModuleRequest (..))
import ModuleScaffold
  ( ModuleAssembly
  , asmFacts
  , asmImports
  , asmMethods
  , asmOwner
  , asmStatics
  , asmTables
  , assembleModule
  , checkPos
  , expectedBindings
  , expectedDataBindings
  , expectedImports
  , expectedStatics
  , main2Identity
  , main3Identity
  , joinCafRegistration
  , moduleIdentity
  , sfDataOrder
  , sfMain2Caf
  , sfMain3Addr
  , sfModuleCon
  , sfStdout
  , sfTrNameS
  , sfTrueVal
  , staticFacts
  , stdoutIdentity
  , trNameSIdentity
  , trueIdentity
  , voidIdentity
  )
import ModuleTailLower
  ( TailTables (TailTables)
  , lowerHelloTailCalls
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
  text <- readFile fixturePath
  doc <- case parseJson text >>= readAstDoc of
    Left why -> ioError (userError ("hello fixture refused: " ++ why))
    Right parsed -> pure parsed
  asm <- positiveAssembly doc
  cafRegistrationControls asm
  consistentPermuted doc
  mixedContext doc
  refusalRows doc asm
  capturedCarrierRegressions doc asm
  negativeCheckPos
  putStrLn "ModuleScaffoldCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- | Zero-own-CAF collections are valid, but removing a real CAF's
-- table slot must not manufacture that case. Exercise the shared gate
-- with methods already derived and validated by the unchanged Hello join.
cafRegistrationControls :: ModuleAssembly -> IO ()
cafRegistrationControls asm = do
  let methods = asmMethods asm
      functions = [m | m <- methods, all ((/= Thunk) . miKind) (fmInfos m)]
      cafs = [m | m <- methods, fmBinding m == main2Identity]
  assert "zero CAF registration carries no invented cell"
    (joinCafRegistration [] functions == Right Nothing)
  assert "missing CAF static cell refuses instead of becoming zero CAF"
    (joinCafRegistration (filter (/= main2Identity) testStatics) methods
      == Left "collection THUNK method is missing its static CAF cell")
  case cafs of
    [caf] -> case fmInfos caf of
      [info] -> do
        assert "one CAF retains exact binding, statics slot and info slot"
          (joinCafRegistration testStatics methods
            == Right (Just (main2Identity, 2, miIndex info)))
        assert "multiple static-bound CAF methods still refuse"
          (isLeft (joinCafRegistration testStatics [caf, caf]))
      _ -> ioError (userError "CAF control lacks exactly one info")
    _ -> ioError (userError "CAF control lacks exactly one method")
  case functions of
    first : _ -> assert "a static-bound FUNCTION still fails the THUNK gate"
      (isLeft (joinCafRegistration [fmBinding first] [first]))
    _ -> ioError (userError "CAF control lacks a function")

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

-- | The callable import table for this check: exactly the three called
-- externals in document order. Value externals ride statics; @void#@
-- is erased and appears in neither table.
testImports :: [LM.Identity]
testImports =
  [ LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackCString#" "v" Nothing Nothing
  , LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing
  , LM.Identity "binding" "ghc-internal" "GHC.Internal.TopHandler" "runMainIO1" "v" Nothing Nothing
  ]

-- | The scaffold statics table for this check, in first-use order across
-- @b0@..@b4@: the @main3@ string bytes, @stdout@, the own @main2@ CAF
-- cell and the @True@ value.
testStatics :: [LM.Identity]
testStatics = [main3Identity, stdoutIdentity, main2Identity, trueIdentity]

-- | The fixture identities the assembly joins, in @b0@..@b4@ order.
wantedBindings :: AstDoc -> [LM.Identity]
wantedBindings doc =
  [ LM.Identity "binding" (astUnit doc) modul name "v" Nothing Nothing
  | (modul, name, _) <- tailTargets
  ]

positiveAssembly :: AstDoc -> IO ModuleAssembly
positiveAssembly doc = do
  assert "pinned imports match the check triple" (testImports == expectedImports)
  assert "pinned statics match the check quadruple" (testStatics == expectedStatics)
  methods <- case lowerHelloTailCalls docHash srcHash doc testImports testStatics of
    Left why -> ioError (userError ("hello tail lowering refused: " ++ why))
    Right lowered -> pure lowered
  assert "lowering yields five methods" (length methods == 5)
  asm <- case assembleModule docHash srcHash doc testImports testStatics methods of
    Left why -> ioError (userError ("scaffold assembly refused: " ++ why))
    Right assembled -> pure assembled
  assert "assembly owns hs/main/Main" (asmOwner asm == tailOwner)
  assert "assembly keeps five methods b0..b4 in order"
    (map fmName (asmMethods asm) == [method | (_, _, method) <- tailTargets])
  assert "assembly bindings follow the five tail targets"
    (map fmBinding (asmMethods asm) == wantedBindings doc)
  assert "assembly bindings match the pinned expectation"
    (map fmBinding (asmMethods asm) == expectedBindings)
  assert "assembly carries the callable triple" (asmImports asm == expectedImports)
  assert "assembly carries the statics quadruple" (asmStatics asm == expectedStatics)
  assert "assembly tables resolve triple/quadruple positions"
    (asmTables asm == TailTables 0 1 2 0 1 2 3)
  assert "void# is erased from both tables"
    (voidIdentity `notElem` asmImports asm && voidIdentity `notElem` asmStatics asm)
  assert "assembly carries the pinned static facts" (asmFacts asm == staticFacts)
  let facts = asmFacts asm
  assert "facts pin the main2 CAF cell" (sfMain2Caf facts == main2Identity)
  assert "facts pin stdout" (sfStdout facts == stdoutIdentity)
  assert "facts pin True" (sfTrueVal facts == trueIdentity)
  assert "facts pin the main3 address bytes" (sfMain3Addr facts == main3Identity)
  assert "facts pin TrNameS" (sfTrNameS facts == trNameSIdentity)
  assert "facts pin Module" (sfModuleCon facts == moduleIdentity)
  assert "facts keep the six data bindings in document order"
    (sfDataOrder facts == expectedDataBindings)
  assert "data bindings keep identities and order"
    (map LM.identName expectedDataBindings
      == ["$trModule2", "$trModule4", "main3", "$trModule3", "$trModule1", "$trModule"])
  let provided = wantedBindings doc
      labelMap = zip provided ([0, 1, 2, 3, 4] :: [Integer])
  mapM_ (checkMethod provided labelMap (asmMethods asm)) (asmMethods asm)
  pure asm

-- | A consistently permuted lowering joined with its own layout
-- succeeds: the same document lowered against the reversed statics
-- table carries the reversed loads, and the assembly bound to the
-- reversed layout admits them and carries the reversed positions.
consistentPermuted :: AstDoc -> IO ()
consistentPermuted doc = do
  let permuted = reverse testStatics
  methods <- case lowerHelloTailCalls docHash srcHash doc testImports permuted of
    Left why -> ioError (userError ("permuted lowering refused: " ++ why))
    Right lowered -> pure lowered
  case assembleModule docHash srcHash doc testImports permuted methods of
    Left why -> ioError (userError ("consistent permuted assembly refused: " ++ why))
    Right asm ->
      assert "consistent permuted tables resolve triple plus reversed quadruple"
        (asmTables asm == TailTables 0 1 2 3 2 1 0)

-- | A mixed-context assembly refuses at the binding gate: the SAME methods
-- lowered against the original statics are not the lowering of the
-- reversed statics, even though the reversed layout alone resolves and
-- lowers consistently.
mixedContext :: AstDoc -> IO ()
mixedContext doc = do
  methods <- case lowerHelloTailCalls docHash srcHash doc testImports testStatics of
    Left why -> ioError (userError ("mixed-context lowering refused: " ++ why))
    Right lowered -> pure lowered
  assert "mixed table context refuses at the binding gate"
    (isLeft (assembleModule docHash srcHash doc testImports (reverse testStatics) methods))

-- | Unit control on the resolved-table position pin: a negative index
-- refuses with 'Left' instead of throwing on '(!!)'.
negativeCheckPos :: IO ()
negativeCheckPos =
  assert "checkPos refuses a negative index"
    (isLeft (checkPos "probe" testStatics (-1) main3Identity))

checkMethod :: [LM.Identity] -> [(LM.Identity, Integer)] -> [FinishedMethod] -> FinishedMethod -> IO ()
checkMethod provided labelMap methods method = do
  let text = encodeFinishedMethod method
  back <- case parseFinishedMethod text of
    Left why -> ioError (userError ("scaffold method refused: " ++ why))
    Right decoded -> pure decoded
  assert ("scaffold method round-trips: " ++ fmName method) (back == method)
  assert ("scaffold method re-encodes byte-identically: " ++ fmName method)
    (encodeFinishedMethod back == text)
  case validateFinishedMethod provided labelMap methods method of
    Left why -> ioError (userError ("scaffold method invalid: " ++ why))
    Right () -> pure ()

-- | Apply a one-method mutation at the given @bN@ position.
withMethod :: Int -> (FinishedMethod -> FinishedMethod) -> [FinishedMethod] -> [FinishedMethod]
withMethod _ _ [] = []
withMethod 0 f (m : ms) = f m : ms
withMethod n f (m : ms) = m : withMethod (n - 1) f ms

-- | Swap the first two methods: the order gate without touching count.
swapFirstTwo :: [a] -> [a]
swapFirstTwo (a : b : rest) = b : a : rest
swapFirstTwo xs = xs

-- | Rewrite the single info index of one method.
setInfoIndex :: Int -> FinishedMethod -> FinishedMethod
setInfoIndex n m = case fmInfos m of
  (info : rest) -> m { fmInfos = info { miIndex = n } : rest }
  _ -> m

-- | Rewrite the single info kind of one method.
setInfoKind :: InfoKind -> FinishedMethod -> FinishedMethod
setInfoKind kind m = case fmInfos m of
  (info : rest) -> m { fmInfos = info { miKind = kind } : rest }
  _ -> m

-- | Rewrite the single info formal arity of one method.
setInfoArity :: Int -> FinishedMethod -> FinishedMethod
setInfoArity arity m = case fmInfos m of
  (info : rest) -> m { fmInfos = info { miFormalArity = arity } : rest }
  _ -> m

-- | Drop the entry label of one method body.
dropEntry :: FinishedMethod -> FinishedMethod
dropEntry m = case fmCode m of
  (_ : rest) -> m { fmCode = rest }
  _ -> m

-- | Duplicate the entry label of one method body: every scaffold gate
-- still holds, but method validation refuses the duplicate label.
duplicateEntry :: FinishedMethod -> FinishedMethod
duplicateEntry m = m { fmCode = fmCode m ++ [FLabel "e"] }

-- | Rewrite the head info of one method: the single-axis physical
-- field mutants below share this shape.
mapHeadInfo :: (MethodInfo -> MethodInfo) -> FinishedMethod -> FinishedMethod
mapHeadInfo f m = case fmInfos m of
  (info : rest) -> m { fmInfos = f info : rest }
  _ -> m

refusalRows :: AstDoc -> ModuleAssembly -> IO ()
refusalRows doc asm = do
  let methods = asmMethods asm
      assemble = assembleModule docHash srcHash doc testImports testStatics
  assert "bad doc hash refuses"
    (isLeft (assembleModule (replicate 64 'G') srcHash doc testImports testStatics methods))
  assert "bad source hash refuses"
    (isLeft (assembleModule docHash (replicate 63 'a') doc testImports testStatics methods))
  assert "valid-but-mismatched doc hash refuses"
    (isLeft (assembleModule docHash srcHash doc testImports testStatics
      (withMethod 0 (\m -> m { fmDocHash = replicate 64 'c' }) methods)))
  assert "valid-but-mismatched source hash refuses"
    (isLeft (assembleModule docHash srcHash doc testImports testStatics
      (withMethod 0 (\m -> m { fmSrcHash = replicate 64 'd' }) methods)))
  assert "wrong method count refuses"
    (isLeft (assemble (drop 1 methods)))
  assert "reordered methods refuse"
    (isLeft (assemble (swapFirstTwo methods)))
  assert "foreign owner refuses"
    (isLeft (assemble (withMethod 2 (\m -> m { fmOwner = "hs/main/Other" }) methods)))
  assert "duplicate info declaration refuses"
    (isLeft (assemble (withMethod 1 (setInfoIndex 0) methods)))
  assert "info index disagreement refuses"
    (isLeft (assemble (withMethod 1 (setInfoIndex 7) methods)))
  assert "info kind disagreement refuses"
    (isLeft (assemble (withMethod 1 (setInfoKind Thunk) methods)))
  assert "info arity disagreement refuses"
    (isLeft (assemble (withMethod 1 (setInfoArity 0) methods)))
  assert "nonzero incoming_w refuses"
    (isLeft (assemble (withMethod 1 (mapHeadInfo (\i -> i { miIncomingW = 1 })) methods)))
  assert "nonzero incoming_r refuses"
    (isLeft (assemble (withMethod 1 (mapHeadInfo (\i -> i { miIncomingR = 1 })) methods)))
  assert "nonzero saved_w refuses"
    (isLeft (assemble (withMethod 1 (mapHeadInfo (\i -> i { miSavedW = 1 })) methods)))
  assert "nonzero saved_r refuses"
    (isLeft (assemble (withMethod 1 (mapHeadInfo (\i -> i { miSavedR = 1 })) methods)))
  assert "captured full word refuses"
    (isLeft (assemble (withMethod 1 (mapHeadInfo (\i -> i { miCaptureFullWidth = True })) methods)))
  assert "binding disagreement refuses"
    (isLeft (assemble (withMethod 0 (\m -> m { fmBinding = stdoutIdentity }) methods)))
  assert "descriptor disagreement refuses"
    (isLeft (assemble (withMethod 0 (\m -> m { fmDescriptor = "(Lghcjvm/rts/Fiber;)J" }) methods)))
  assert "maxLocals disagreement refuses"
    (isLeft (assemble (withMethod 0 (\m -> m { fmMaxLocals = 3 }) methods)))
  assert "missing entry label refuses"
    (isLeft (assemble (withMethod 0 dropEntry methods)))
  assert "non-triple imports refuse"
    (isLeft (assembleModule docHash srcHash doc (drop 1 testImports) testStatics methods))
  assert "missing static refuses"
    (isLeft (assembleModule docHash srcHash doc testImports (drop 1 testStatics) methods))
  assert "foreign static refuses"
    (isLeft (assembleModule docHash srcHash doc testImports (trNameSIdentity : drop 1 testStatics) methods))
  assert "void# in statics refuses"
    (isLeft (assembleModule docHash srcHash doc testImports (testStatics ++ [voidIdentity]) methods))
  assert "duplicated static refuses"
    (isLeft (assembleModule docHash srcHash doc testImports (testStatics ++ [main3Identity]) methods))
  assert "duplicate method label refuses validation"
    (isLeft (assemble (withMethod 0 duplicateEntry methods)))

-- | Captured-provenance carrier regressions over the retained Hello
-- assembly: the b0 CAF method rewritten to the capture geometry (fresh
-- recorded label @5@ under its own binding) is refused without its
-- recorded pair exactly as the legacy scopes entrypoint refuses it, is
-- admitted with the exact recorded pair, and every malformed pair
-- shape refuses at the structural gate. The mutant reuses only the
-- single-info helpers above; the request is the empty closed profile
-- so branch selection stays on the null-scope lane.
capturedCarrierRegressions :: AstDoc -> ModuleAssembly -> IO ()
capturedCarrierRegressions doc asm = do
  let methods = asmMethods asm
      provided = wantedBindings doc
      baseLabels = zip provided ([0, 1, 2, 3, 4] :: [Integer])
      req = ModuleRequest
        { mrUnit = "main", mrModule = "Main", mrDocHash = docHash, mrSrcHash = srcHash
        , mrBlockEntries = [], mrProgramEntry = Nothing, mrImports = []
        , mrStatics = [], mrStaticDefs = [], mrConstructors = []
        , mrLiterals = [], mrBindings = [], mrInventory = []
        , mrRefusedBindings = [], mrRefusedRefs = [], mrBodyAlts = []
        }
  first <- case methods of
    (m : _) -> pure m
    _ -> ioError (userError "captured regressions lack methods")
  second <- case drop 1 methods of
    (m : _) -> pure m
    _ -> ioError (userError "captured regressions lack a second method")
  case fmInfos first of
    [_] -> pure ()
    _ -> ioError (userError "captured regressions lack a single-info first method")
  secondInfo <- case fmInfos second of
    [info] -> pure info
    _ -> ioError (userError "captured regressions lack a single-info second method")
  let entry = fmBinding first
      goodPair = (entry, 5)
      labels = baseLabels ++ [goodPair]
      run pairs ms =
        validateRequestFinishedMethodsWithScopesAndCapturedInfos req provided labels [] pairs ms
      legacy ms = validateRequestFinishedMethodsWithScopes req provided labels [] ms
      captureGeometry info = info
        { miIndex = 5
        , miKind = Thunk
        , miName = "b5"
        , miFormalArity = 1
        , miIncomingW = 1
        , miSavedW = 1
        , miCaptureFullWidth = True
        }
      toCaptured m = (mapHeadInfo captureGeometry m) { fmName = "b5" }
      capturedMethods = withMethod 0 toCaptured methods
      wrongOwner = (stdoutIdentity, 5)
      unrecorded = (entry, 6)
      wrongKind = (fmBinding second, toInteger (miIndex secondInfo))
  assert "legacy scopes entrypoint still admits the retained assembly"
    (legacy methods == Right ())
  assert "captured-thunk method without its pair refuses exactly as before"
    (isLeft (run [] capturedMethods) && run [] capturedMethods == legacy capturedMethods)
  assert "correct captured pair admitted"
    (run [goodPair] capturedMethods == Right ())
  assert "wrong captured owner refused"
    (isLeft (run [wrongOwner] capturedMethods))
  assert "unrecorded captured label refused"
    (isLeft (run [unrecorded] capturedMethods))
  assert "non-capture-kind method refused"
    (isLeft (run [wrongKind] methods))
  assert "duplicate captured pairs refused"
    (isLeft (run [goodPair, goodPair] capturedMethods)))
