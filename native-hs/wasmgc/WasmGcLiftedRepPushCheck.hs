-- SPDX-License-Identifier: Apache-2.0
-- | @WasmGcLiftedRepPushCheck@: Batch 78 Slot 10 @+@\/@-@\/regression
-- triad for the @lifted@ representation push in 'MstgToWasmGc'.
--
-- 'StgToMstg' spells every boxed heap value @"lifted"@ and records
-- only used constructors on 'mstgDataCons' while tycons list every
-- constructor, so real canonical modules were refused with
-- @unsupported representation spelling: lifted@ and
-- @tycon names undeclared constructor: ...@. The fixture below is
-- producer-faithful (no @ref:@ spellings anywhere; the @Nothing@,
-- @False@ and @True@ descriptors omitted exactly as 'conRef' omits
-- unused constructors) and covers the repaired paths: generic heap
-- fields, precise-into-generic argument subtyping, and the generic
-- scrutinee downcast of an algebraic case. Real canonical modules
-- compiled via an @IO@ entry additionally bind STG's zero-width
-- @void@ with no representation lanes, refused pre-fix with @binder
-- must carry exactly one rep lane@; the 'voidModule' fixture is
-- producer-faithful (@binderReps = []@, void formal called with a
-- void actual) and covers the dummy-word repair (See Note [Zero-width
-- void binders in WasmGC] in MstgToWasmGc). The polymorphic @seq@
-- shape ('MPolyAlt' with exactly one 'MDefaultAlt', as
-- 'StgToMstg.altType' preserves GHC's untagged 'PolyAlt') now lowers
-- through 'cmpPolyCase' (See Note [Polymorphic default cases in
-- WasmGC] in MstgToWasmGc); every other 'MPolyAlt' shape stays
-- refused with the same vocabulary.
module Main (main) where

import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (..), hSetBuffering, stderr, stdout)

import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcBinaryWriter (writeWasm)
import WasmGcRepNorm (declareMissingConstructors, isHeapRep, normalizeModuleForWasmGc)
import WasmGcVerifier (verifyWasmGcBytes)

-- ---------------------------------------------------------------------------
-- Counting harness (mirrors the in-repo *Check suites)
-- ---------------------------------------------------------------------------

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally t f) -> (Tally (t + 1) (if ok then f else f + 1), ()))
  unless ok (putStrLn ("FAIL " ++ name))

checkEq :: (Eq a, Show a) => IORef Tally -> String -> a -> a -> IO ()
checkEq ref name want got =
  check ref (name ++ " (want " ++ show want ++ ", got " ++ show got ++ ")") (want == got)

expectRight :: IORef Tally -> String -> Either String a -> IO (Maybe a)
expectRight ref name result = case result of
  Right x -> return (Just x)
  Left err -> do
    check ref (name ++ ": " ++ err) False
    return Nothing

expectRefusal :: IORef Tally -> String -> String -> Either String a -> IO ()
expectRefusal ref name needle result = case result of
  Left err -> check ref (name ++ " (refusal: " ++ err ++ ")") (needle `isInfixOf` err)
  Right _ -> check ref (name ++ " (unexpectedly accepted)") False

-- ---------------------------------------------------------------------------
-- Fixture vocabulary (producer-faithful: StgToMstg spellings only)
-- ---------------------------------------------------------------------------

gCon, gTy :: String -> MstgIdent
gCon name = MstgIdent (Just "test") (Just "T") "d" name Nothing Nothing
gTy name = MstgIdent (Just "test") (Just "T") "t" name Nothing Nothing

liftedR, intR, int64R, addrR :: MstgRep
liftedR = MstgRep "lifted"
intR = MstgRep "int"
int64R = MstgRep "int64"
addrR = MstgRep "addr"

liftedB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (localIdent name ord) [liftedR] Nothing

ihC, nothingC, justC, falseC, trueC :: MstgIdent
ihC = gCon "I#"
nothingC = gCon "Nothing"
justC = gCon "Just"
falseC = gCon "False"
trueC = gCon "True"

intT, maybeT, boolT :: MstgIdent
intT = gTy "IntBox"
maybeT = gTy "Maybe"
boolT = gTy "Bool"

mainIdent :: MstgIdent
mainIdent = MstgIdent (Just "test") (Just "T") "v" "main" Nothing Nothing

-- | Producer-faithful tables: tycons list every constructor while only
-- used constructors carry descriptors ('nothingC', 'falseC', 'trueC'
-- omitted exactly as 'StgToMstg.conRef' omits unused constructors).
fixtureDataCons :: [MstgDataCon]
fixtureDataCons =
  [ MstgDataCon ihC intT 1 1 (FieldReps [int64R])
  , MstgDataCon justC maybeT 1 1 (FieldReps [liftedR])
  ]

fixtureTyCons :: [MstgTyCon]
fixtureTyCons =
  [ MstgTyCon intT [(ihC, 1)]
  , MstgTyCon maybeT [(nothingC, 0), (justC, 1)]
  , MstgTyCon boolT [(falseC, 0), (trueC, 1)]
  ]

fixtureModule :: MstgModule
fixtureModule =
  MstgModule "test" "LiftedPush" "wasmgc" "3.0" [] [] fixtureDataCons fixtureTyCons [] items
  where
    tB = liftedB "t" 0
    jB = liftedB "j" 1
    sB = liftedB "s" 2
    wildB = liftedB "wild" 3
    xB = MstgBinder (localIdent "x" 4) [intR] Nothing
    body =
      MLet False [MstgBind tB (MConRhs "caf" ihC [MLitArg (NumberLit "int64" "42")] Nothing)]
      (MLet False [MstgBind jB (MConRhs "caf" justC [MVarArg (binderIdent tB)] Nothing)]
      (MLet False [MstgBind sB (MSelector 0 justC (MVarArg (binderIdent jB)))]
      (MCase (MVar (binderIdent sB)) wildB (MAlgAlt intT)
        [ MstgAlt (MDataAlt ihC) [xB] (MVar (binderIdent xB))
        , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
        ])))
    entry = MstgBind
      (MstgBinder mainIdent [liftedR] (Just False))
      (MClosure "reentrant" "current" [] [] body (Just [intR]) Nothing)
    items = [MBindGroup False [entry]]

-- | A zero-width @void@ binder: no representation lanes, exactly as
-- 'StgToMstg.idReps' records STG's zero-width void
-- (See Note [Zero-width void binders in WasmGC] in MstgToWasmGc).
voidB :: Integer -> MstgBinder
voidB ord = MstgBinder (localIdent "void" ord) [] Nothing

wIdent :: MstgIdent
wIdent = MstgIdent (Just "test") (Just "T") "v" "w" Nothing Nothing

-- | Producer-shape void module: a worker with a void formal called
-- with a void actual. The entry is itself void-formal, so the first
-- void value arrives as the dummy word (mirroring
-- 'MstgToLlvmBitcode.mainActuals'); every binding and the call pass
-- through uniform @i64@ lanes.
voidWorker :: MstgBind
voidWorker = MstgBind
  (MstgBinder wIdent [liftedR] (Just False))
  (MClosure "reentrant" "current" [] [voidB 11]
    (MLit (NumberLit "int" "7")) (Just [intR]) Nothing)

voidEntry :: MstgBind
voidEntry = MstgBind
  (MstgBinder mainIdent [liftedR] (Just False))
  (MClosure "reentrant" "current" [] [voidB 12]
    (MApp wIdent [MVarArg (binderIdent (voidB 12))]) (Just [intR]) Nothing)

voidModule :: MstgModule
voidModule = MstgModule "test" "VoidPush" "wasmgc" "3.0" [] []
  fixtureDataCons fixtureTyCons [] [MBindGroup False [voidWorker], MBindGroup False [voidEntry]]

-- | A 64-bit-word binder for the Tier-3 bitwise legs.
primB :: String -> Integer -> MstgBinder
primB name ord = MstgBinder (localIdent name ord) [int64R] Nothing

-- | Producer-shape 64-bit masking: @xor64# (and64# a b) a@ through a
-- strict thunk let, exercising the pinned-GHC @64#@ spellings
-- end to end (see the @primSpec@ @64#@ rows in MstgToWasmGc).
primEntry :: MstgBind
primEntry = MstgBind
  (MstgBinder mainIdent [liftedR] (Just False))
  (MClosure "reentrant" "current" [] [primB "a" 30, primB "b" 31]
    (MLet False
      [MstgBind (primB "t" 32)
        (MThunk (MOp (MPrimOp "and64#")
          [MVarArg (binderIdent (primB "a" 30)), MVarArg (binderIdent (primB "b" 31))]
          [int64R] Nothing))]
      (MOp (MPrimOp "xor64#")
        [MVarArg (binderIdent (primB "t" 32)), MVarArg (binderIdent (primB "a" 30))]
        [int64R] Nothing))
    (Just [int64R]) Nothing)

primModule :: MstgModule
primModule = MstgModule "test" "Prim64" "wasmgc" "3.0" [] []
  [] [] [] [MBindGroup False [primEntry]]

-- | Producer-shape polymorphic @seq@: @case x of _ { __DEFAULT__ -> e }@
-- is exactly what 'StgToMstg.altType' preserves from GHC's untagged
-- 'PolyAlt' (See Note [Polymorphic default cases in WasmGC] in
-- MstgToWasmGc): a lifted formal forced for effect, default returning
-- a literal.
polyEntry :: MstgBind
polyEntry = MstgBind
  (MstgBinder mainIdent [liftedR] (Just False))
  (MClosure "reentrant" "current" [] [liftedB "x" 41]
    (MCase (MVar (binderIdent (liftedB "x" 41))) (liftedB "wild" 42) MPolyAlt
      [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1"))])
    (Just [intR]) Nothing)

polyModule :: MstgModule
polyModule = MstgModule "test" "PolySeq" "wasmgc" "3.0" [] []
  fixtureDataCons fixtureTyCons [] [MBindGroup False [polyEntry]]

-- | Scalar whole-binding under 'MPolyAlt': an @int@ scrutinee bound
-- by name in the default and returned, exercising the default-binds
-- -whole path with no downcast.
polyIntEntry :: MstgBind
polyIntEntry = MstgBind
  (MstgBinder mainIdent [liftedR] (Just False))
  (MClosure "reentrant" "current" [] [MstgBinder (localIdent "n" 44) [intR] Nothing]
    (MCase (MVar (localIdent "n" 44)) (MstgBinder (localIdent "wild" 45) [intR] Nothing) MPolyAlt
      [MstgAlt MDefaultAlt [MstgBinder (localIdent "y" 46) [intR] Nothing]
        (MVar (localIdent "y" 46))])
    (Just [intR]) Nothing)

polyIntModule :: MstgModule
polyIntModule = MstgModule "test" "PolyInt" "wasmgc" "3.0" [] []
  fixtureDataCons fixtureTyCons [] [MBindGroup False [polyIntEntry]]

-- | Every representation spelling occurring in binders and constructor
-- field layouts of a module.
moduleSpellings :: MstgModule -> [String]
moduleSpellings mm =
  [ repSpelling rep
  | item <- mstgItems mm
  , MBindGroup _ binds <- [item]
  , MstgBind binder _ <- binds
  , rep <- binderReps binder
  ]
  ++
  [ repSpelling rep
  | MstgDataCon _ _ _ _ (FieldReps reps) <- mstgDataCons mm
  , rep <- reps
  ]

-- ---------------------------------------------------------------------------
-- Triad
-- ---------------------------------------------------------------------------

positive :: IORef Tally -> IO ()
positive ref = do
  -- The fixture uses only producer spellings: no @ref:@ spelling
  -- anywhere, exactly as 'StgToMstg' emits.
  check ref "fixture carries no ref: spellings"
    (all (/= "ref:") (map (take 4) (moduleSpellings fixtureModule)))
  -- Declaration completion adds exactly the three omitted descriptors
  -- with empty placeholder layouts, preserving parents and tags.
  let completed = declareMissingConstructors fixtureModule
      have con = [dc | dc@(MstgDataCon c _ _ _ _) <- mstgDataCons completed, c == con]
  checkEq ref "completion adds three placeholders"
    3 (length (mstgDataCons completed) - length (mstgDataCons fixtureModule))
  case (have nothingC, have falseC, have trueC) of
    ([MstgDataCon _ pt ptTag 0 (FieldReps [])]
     , [MstgDataCon _ ft ftTag 0 (FieldReps [])]
     , [MstgDataCon _ tt ttTag 0 (FieldReps [])]) -> do
      checkEq ref "placeholder keeps Nothing parent" maybeT pt
      checkEq ref "placeholder keeps Nothing tag" 0 ptTag
      checkEq ref "placeholder keeps False parent" boolT ft
      checkEq ref "placeholder keeps False tag" 0 ftTag
      checkEq ref "placeholder keeps True parent" boolT tt
      checkEq ref "placeholder keeps True tag" 1 ttTag
    _ -> check ref "placeholders have empty layouts" False
  -- The heap vocabulary maps exactly the producer's boxed spellings.
  check ref "isHeapRep maps the boxed vocabulary"
    (all isHeapRep [MstgRep "lifted", MstgRep "boxed", MstgRep "unboxed"]
     && not (any isHeapRep [intR, int64R, addrR, MstgRep "fun", MstgRep "ref:X"]))
  -- End to end: lowering succeeds on the producer-shape module (the
  -- entry point normalizes internally, so the raw fixture compiles).
  compiled <- expectRight ref "lifted fixture compiles"
    (compileModule wasmGcProfile fixtureModule mainIdent)
  case compiled of
    Nothing -> return ()
    Just wmod -> do
      let bytes = writeWasm wmod
      check ref "emission carries the wasm magic"
        (BS.unpack (BS.take 4 bytes) == [0x00, 0x61, 0x73, 0x6D :: Word8])
      _ <- expectRight ref "verifier accepts the lifted image" (verifyWasmGcBytes bytes)
      -- Deterministic emission: the same module lowers byte-identically.
      case compileModule wasmGcProfile fixtureModule mainIdent of
        Right wmod2 ->
          check ref "lowering is deterministic" (writeWasm wmod2 == bytes)
        Left err -> check ref ("deterministic relower: " ++ err) False
  -- The module-level entry point agrees with the helper: compiling
  -- the pre-normalized module matches compiling the raw fixture.
  case (compileModule wasmGcProfile fixtureModule mainIdent
        , compileModule wasmGcProfile (normalizeModuleForWasmGc fixtureModule) mainIdent) of
    (Right a, Right b) -> check ref "normalization is lowering-transparent" (writeWasm a == writeWasm b)
    (Left err, _) -> check ref ("raw fixture refused: " ++ err) False
    (_, Left err) -> check ref ("normalized fixture refused: " ++ err) False
  -- Zero-width void: a void formal binds, passes through a call, and
  -- verifies, all through uniform dummy-word lanes
  -- (See Note [Zero-width void binders in WasmGC] in MstgToWasmGc).
  -- The two compilations are bound separately so the determinism
  -- leg is a genuine relowering, not a reused value.
  let voidFirst = compileModule wasmGcProfile voidModule mainIdent
      voidSecond = compileModule wasmGcProfile voidModule mainIdent
  case voidFirst of
    Left err -> check ref ("void-binder module refused: " ++ err) False
    Right wmod -> do
      check ref "void-binder module compiles" True
      let bytes = writeWasm wmod
      check ref "void emission carries the wasm magic"
        (BS.unpack (BS.take 4 bytes) == [0x00, 0x61, 0x73, 0x6D :: Word8])
      _ <- expectRight ref "verifier accepts the void image" (verifyWasmGcBytes bytes)
      case voidSecond of
        Right wmod2 ->
          check ref "void lowering is deterministic" (writeWasm wmod2 == bytes)
        Left err2 -> check ref ("void deterministic relower: " ++ err2) False
  -- Tier-3 64-bit bitwise spellings: the pinned-GHC @64#@ family
  -- lowers through the uniform @i64@ lanes (see the @primSpec@ @64#@
  -- rows in MstgToWasmGc).
  let primFirst = compileModule wasmGcProfile primModule mainIdent
      primSecond = compileModule wasmGcProfile primModule mainIdent
  case primFirst of
    Left err -> check ref ("64-bit primop module refused: " ++ err) False
    Right wmod -> do
      check ref "64-bit primop module compiles" True
      let bytes = writeWasm wmod
      check ref "64-bit emission carries the wasm magic"
        (BS.unpack (BS.take 4 bytes) == [0x00, 0x61, 0x73, 0x6D :: Word8])
      _ <- expectRight ref "verifier accepts the 64-bit image" (verifyWasmGcBytes bytes)
      case primSecond of
        Right wmod2 ->
          check ref "64-bit lowering is deterministic" (writeWasm wmod2 == bytes)
        Left err2 -> check ref ("64-bit deterministic relower: " ++ err2) False
  -- Polymorphic default cases (the @seq@ shape): the lifted scrutinee
  -- is evaluated, bound, and the default runs with no downcast
  -- (See Note [Polymorphic default cases in WasmGC] in MstgToWasmGc).
  -- The two compilations are bound separately so the determinism
  -- leg is a genuine relowering, not a reused value.
  let polyFirst = compileModule wasmGcProfile polyModule mainIdent
      polySecond = compileModule wasmGcProfile polyModule mainIdent
  case polyFirst of
    Left err -> check ref ("poly seq module refused: " ++ err) False
    Right wmod -> do
      check ref "poly seq module compiles" True
      let bytes = writeWasm wmod
      check ref "poly emission carries the wasm magic"
        (BS.unpack (BS.take 4 bytes) == [0x00, 0x61, 0x73, 0x6D :: Word8])
      _ <- expectRight ref "verifier accepts the poly image" (verifyWasmGcBytes bytes)
      case polySecond of
        Right wmod2 ->
          check ref "poly lowering is deterministic" (writeWasm wmod2 == bytes)
        Left err2 -> check ref ("poly deterministic relower: " ++ err2) False
  -- Scalar whole-binding under 'MPolyAlt': the @int@ scrutinee binds
  -- by name in the default and is returned.
  case compileModule wasmGcProfile polyIntModule mainIdent of
    Left err -> check ref ("poly int module refused: " ++ err) False
    Right wmod -> do
      check ref "poly int module compiles" True
      _ <- expectRight ref "verifier accepts the poly int image"
        (verifyWasmGcBytes (writeWasm wmod))
      return ()

negative :: IORef Tally -> IO ()
negative ref = do
  -- Genuinely unknown spellings still fail closed with the
  -- long-standing refusal (fail-closed vocabulary preserved).
  let badParam = MstgBinder (localIdent "bad" 0) [MstgRep "vec:4:int32"] Nothing
      badRepModule = fixtureModule
        { mstgItems =
            [ MBindGroup False
                [ MstgBind
                    (MstgBinder mainIdent [liftedR] (Just False))
                    (MClosure "reentrant" "current" [] [badParam]
                      (MLit (NumberLit "int" "0")) (Just [intR]) Nothing)
                ]
            ]
        }
  expectRefusal ref "unknown rep spelling refused"
    "unsupported representation spelling: vec:4:int32"
    (compileModule wasmGcProfile badRepModule mainIdent)
  -- A constructor recorded under the wrong parent still fails closed.
  let wrongParent =
        [ MstgDataCon ihC intT 1 1 (FieldReps [int64R])
        , MstgDataCon justC boolT 1 1 (FieldReps [liftedR])
        ]
      wrongTyconModule = fixtureModule {mstgDataCons = wrongParent}
  expectRefusal ref "wrong-tycon constructor refused"
    "constructor listed under wrong tycon"
    (compileModule wasmGcProfile wrongTyconModule mainIdent)
  -- Externref lanes never widen into heap positions.
  let addrParam = MstgBinder (localIdent "p" 0) [addrR] Nothing
      addrEntry = MstgBind
        (MstgBinder mainIdent [liftedR] (Just False))
        (MClosure "reentrant" "current" [] [addrParam]
          (MCon justC [MVarArg (binderIdent addrParam)]) (Just [liftedR]) Nothing)
      addrModule = MstgModule "test" "AddrWiden" "wasmgc" "3.0" [] []
        fixtureDataCons fixtureTyCons [] [MBindGroup False [addrEntry]]
  expectRefusal ref "externref argument refused at heap field"
    "argument sort disagrees"
    (compileModule wasmGcProfile addrModule mainIdent)
  -- Non-default alternatives under 'MPolyAlt' stay refused: GHC's
  -- 'PolyAlt' invariant admits no data or literal heads, so a data
  -- head is malformed producer output, not a gap.
  let polyDataModule = fixtureModule
        { mstgItems =
            [ MBindGroup False
                [ MstgBind
                    (MstgBinder mainIdent [liftedR] (Just False))
                    (MClosure "reentrant" "current" [] [liftedB "x" 47]
                      (MCase (MVar (binderIdent (liftedB "x" 47))) (liftedB "wild" 48) MPolyAlt
                        [ MstgAlt (MDataAlt justC) [liftedB "f" 49] (MLit (NumberLit "int" "0"))
                        , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
                        ])
                      (Just [intR]) Nothing)
                ]
            ]
        }
  expectRefusal ref "poly data alternative refused"
    "MPolyAlt is unsupported without exactly one default alternative"
    (compileModule wasmGcProfile polyDataModule mainIdent)
  -- The true empty-case marker (zero alternatives, as 'emptyCaseAltType'
  -- emits it) stays honestly refused: result inference reaches the
  -- empty arm list before the 'MPolyAlt' gate and reports the marker
  -- with the long-standing empty-case refusal.
  let polyEmptyModule = fixtureModule
        { mstgItems =
            [ MBindGroup False
                [ MstgBind
                    (MstgBinder mainIdent [liftedR] (Just False))
                    (MClosure "reentrant" "current" [] []
                      (MCase (MLit (NumberLit "int" "0")) (liftedB "wild" 9) MPolyAlt [])
                      (Just [liftedR]) Nothing)
                ]
            ]
        }
  expectRefusal ref "poly empty marker refused"
    "case needs at least one alternative"
    (compileModule wasmGcProfile polyEmptyModule mainIdent)
  -- More than one default is ambiguous: still refused.
  let polyTwoDefModule = fixtureModule
        { mstgItems =
            [ MBindGroup False
                [ MstgBind
                    (MstgBinder mainIdent [liftedR] (Just False))
                    (MClosure "reentrant" "current" [] [liftedB "x" 50]
                      (MCase (MVar (binderIdent (liftedB "x" 50))) (liftedB "wild" 51) MPolyAlt
                        [ MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
                        , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1"))
                        ])
                      (Just [intR]) Nothing)
                ]
            ]
        }
  expectRefusal ref "poly multiple defaults refused"
    "MPolyAlt is unsupported without exactly one default alternative"
    (compileModule wasmGcProfile polyTwoDefModule mainIdent)
  -- A @void@ scrutinee carries no bindable value (See Note [Zero-width
  -- void binders in WasmGC] in MstgToWasmGc).
  let polyVoidModule =
        MstgModule "test" "PolyVoid" "wasmgc" "3.0" [] []
          fixtureDataCons fixtureTyCons []
          [ MBindGroup False
              [ MstgBind
                  (MstgBinder mainIdent [liftedR] (Just False))
                  (MClosure "reentrant" "current" [] [voidB 52]
                    (MCase (MVar (binderIdent (voidB 52))) (liftedB "wild" 53) MPolyAlt
                      [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))])
                    (Just [intR]) Nothing)
              ]
          ]
  expectRefusal ref "poly void scrutinee refused"
    "MPolyAlt is unsupported over void"
    (compileModule wasmGcProfile polyVoidModule mainIdent)
  -- A genuine multi-lane binder is still refused (the pre-fix needle
  -- survives for real violations).
  let twoLaneParam = MstgBinder (localIdent "x" 20) [intR, intR] Nothing
      twoLaneEntry = MstgBind
        (MstgBinder mainIdent [liftedR] (Just False))
        (MClosure "reentrant" "current" [] [twoLaneParam]
          (MLit (NumberLit "int" "0")) (Just [intR]) Nothing)
      twoLaneModule = MstgModule "test" "TwoLane" "wasmgc" "3.0" [] []
        fixtureDataCons fixtureTyCons [] [MBindGroup False [twoLaneEntry]]
  expectRefusal ref "multi-lane binder refused"
    "binder must carry exactly one rep lane"
    (compileModule wasmGcProfile twoLaneModule mainIdent)
  -- A void scrutinee carries no primitive value (See Note [Zero-width
  -- void binders in WasmGC] in MstgToWasmGc).
  let voidPrimEntry = MstgBind
        (MstgBinder mainIdent [liftedR] (Just False))
        (MClosure "reentrant" "current" [] [voidB 21]
          (MCase (MVar (binderIdent (voidB 21))) (liftedB "w" 22) (MPrimAlt intR)
            [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))])
          (Just [intR]) Nothing)
      voidPrimModule = MstgModule "test" "VoidPrim" "wasmgc" "3.0" [] []
        fixtureDataCons fixtureTyCons [] [MBindGroup False [voidPrimEntry]]
  expectRefusal ref "void primitive scrutinee refused"
    "primitive case scrutinee must produce one int or double"
    (compileModule wasmGcProfile voidPrimModule mainIdent)
  -- A void binder agrees with no heap sort: the case-binder gate
  -- refuses it where the scrutinized tycon is expected.
  let voidAlgEntry = MstgBind
        (MstgBinder mainIdent [liftedR] (Just False))
        (MClosure "reentrant" "current" [] [liftedB "p" 23]
          (MCase (MVar (binderIdent (liftedB "p" 23))) (voidB 24) (MAlgAlt intT)
            [ MstgAlt (MDataAlt ihC) [MstgBinder (localIdent "x" 25) [int64R] Nothing]
                (MLit (NumberLit "int" "0"))
            , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
            ])
          (Just [intR]) Nothing)
      voidAlgModule = MstgModule "test" "VoidAlg" "wasmgc" "3.0" [] []
        fixtureDataCons fixtureTyCons [] [MBindGroup False [voidAlgEntry]]
  expectRefusal ref "void binder over tycon refused"
    "binder rep disagrees with expected sort"
    (compileModule wasmGcProfile voidAlgModule mainIdent)
  -- A 64-bit primop with the wrong operand count is refused even
  -- though the spelling is known.
  let badArityEntry = MstgBind
        (MstgBinder mainIdent [liftedR] (Just False))
        (MClosure "reentrant" "current" [] [primB "a" 33]
          (MOp (MPrimOp "and64#") [MVarArg (binderIdent (primB "a" 33))] [int64R] Nothing)
          (Just [int64R]) Nothing)
      badArityModule = MstgModule "test" "BadArity" "wasmgc" "3.0" [] []
        [] [] [] [MBindGroup False [badArityEntry]]
  expectRefusal ref "64-bit primop arity refused"
    "primop arity disagrees with operand count"
    (compileModule wasmGcProfile badArityModule mainIdent)

regression :: IORef Tally -> IO ()
regression ref = do
  -- The exact pre-fix refusals are now unreachable for producer
  -- output: the fixture compiles, and completion (not refusal) owns
  -- the undeclared-constructor path.
  compiled <- expectRight ref "regression: producer-shape module compiles"
    (compileModule wasmGcProfile fixtureModule mainIdent)
  case compiled of
    Nothing -> return ()
    Just wmod -> do
      _ <- expectRight ref "regression: image verifies"
        (verifyWasmGcBytes (writeWasm wmod))
      return ()
  -- The exact pre-fix void refusal is gone as well: the void-formal
  -- module compiled nowhere before the 'parseBinderRep' push
  -- ('binder must carry exactly one rep lane' for @binderReps = []@)
  -- and compiles now.
  case compileModule wasmGcProfile voidModule mainIdent of
    Left err -> check ref ("regression: void-binder module refused: " ++ err) False
    Right wmod -> do
      check ref "regression: void-binder module compiles" True
      _ <- expectRight ref "regression: void image verifies"
        (verifyWasmGcBytes (writeWasm wmod))
      return ()
  -- The pre-fix @unsupported primop: and64#@ refusal is gone as well:
  -- the 64-bit masking module compiled nowhere before the @primSpec@
  -- @64#@ rows and compiles now.
  case compileModule wasmGcProfile primModule mainIdent of
    Left err -> check ref ("regression: 64-bit module refused: " ++ err) False
    Right wmod -> do
      check ref "regression: 64-bit module compiles" True
      _ <- expectRight ref "regression: 64-bit image verifies"
        (verifyWasmGcBytes (writeWasm wmod))
      return ()
  -- The pre-fix @MPolyAlt is unsupported@ refusal is gone for the
  -- single-default @seq@ shape: the polymorphic module compiled
  -- nowhere before the 'cmpPolyCase' lowering and compiles now.
  case compileModule wasmGcProfile polyModule mainIdent of
    Left err -> check ref ("regression: poly seq module refused: " ++ err) False
    Right wmod -> do
      check ref "regression: poly seq module compiles" True
      _ <- expectRight ref "regression: poly seq image verifies"
        (verifyWasmGcBytes (writeWasm wmod))
      return ()
  case compileModule wasmGcProfile polyIntModule mainIdent of
    Left err -> check ref ("regression: poly int module refused: " ++ err) False
    Right wmod -> do
      check ref "regression: poly int module compiles" True
      _ <- expectRight ref "regression: poly int image verifies"
        (verifyWasmGcBytes (writeWasm wmod))
      return ()
  -- Completion is total over tycon pairs: every listed constructor
  -- has a descriptor after normalization.
  let normed = normalizeModuleForWasmGc fixtureModule
      declared = [con | MstgDataCon con _ _ _ _ <- mstgDataCons normed]
      listed = [con | MstgTyCon _ pairs <- mstgTyCons normed, (con, _) <- pairs]
  check ref "regression: no tycon names an undeclared constructor"
    (all (`elem` declared) listed)

main :: IO ()
main = do
  hSetBuffering stdout (BlockBuffering Nothing)
  hSetBuffering stderr (BlockBuffering Nothing)
  ref <- newTally
  positive ref
  negative ref
  regression ref
  Tally total failed <- readIORef ref
  putStrLn ("PASS " ++ show (total - failed) ++ "/" ++ show total)
  when (failed > 0) exitFailure
  exitSuccess
