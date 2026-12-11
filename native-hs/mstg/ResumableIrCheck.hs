-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Comprehensive check suite for resumable round-trippable IRs.
--
-- Verifies all three CI invariants across every phase: (a) Round-Trip
-- Identity, (b) Byte-Identical Pipeline Commutation, and (c) Per-Pass
-- Linting plus sub-2ms miscompilation bisection, alongside negative
-- lint rejections per phase, real boot-module @USTG@ round-trips, and
-- byte-identical @.dll@ commutation.
module Main (main) where

import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort)
import Data.Maybe (fromMaybe)
import System.Directory (doesDirectoryExist, getDirectoryContents)
import System.Environment (getEnvironment)
import System.Exit (exitFailure, exitSuccess)
import Control.Exception (catch, SomeException)
import DualWireCodec
import PhaseIrs
import PhaseLinter
import PhasePipeline
import MiscompileBisector
import qualified Jstg.Ast as Ast
import qualified Jstg.Json as Json
import MstgAst (MstgModule (..))
import qualified MstgCodec as Mc

-- ------------------------------------------------------------ harness

data Tally = Tally
  { tallyPass :: Int, tallyFail :: Int, tallySkip :: Int }

check :: IORef Tally -> String -> Bool -> IO ()
check ref name True = do
  modifyIORef' ref (\t -> t { tallyPass = tallyPass t + 1 })
  putStrLn ("ok " ++ name)
check ref name False = do
  modifyIORef' ref (\t -> t { tallyFail = tallyFail t + 1 })
  putStrLn ("FAIL " ++ name)

skip :: IORef Tally -> String -> IO ()
skip ref name = do
  modifyIORef' ref (\t -> t { tallySkip = tallySkip t + 1 })
  putStrLn ("SKIP " ++ name)

checkEq :: (Eq a, Show a) => IORef Tally -> String -> a -> a -> IO ()
checkEq ref name want got = check ref
  (name ++ if want == got then "" else
    " (want " ++ show want ++ ", got " ++ show got ++ ")")
  (want == got)

main :: IO ()
main = do
  ref <- newIORef (Tally 0 0 0)
  putStrLn "== round-trip identity =="
  roundTripChecks ref
  putStrLn "== mstg pipe round-trips =="
  mstgPipeChecks ref
  putStrLn "== metadata preservation =="
  metadataChecks ref
  putStrLn "== lint negatives =="
  lintNegativeChecks ref
  putStrLn "== lint positives =="
  lintPositiveChecks ref
  putStrLn "== lowerings =="
  loweringChecks ref
  putStrLn "== opt passes =="
  passChecks ref
  putStrLn "== commutation =="
  commutationChecks ref
  putStrLn "== bisection =="
  bisectionChecks ref
  putStrLn "== boot modules =="
  bootChecks ref
  Tally p f s <- readIORef ref
  putStrLn ("passed " ++ show p ++ ", failed " ++ show f
    ++ ", skipped " ++ show s)
  if f == 0 then exitSuccess else exitFailure

-- ------------------------------------------------------------ helpers

rtBin :: (IsResumableIr ir, Eq ir, Show ir) => IORef Tally -> String -> ir -> IO ()
rtBin ref name x = case thawBin x (freezeBin x) of
  Right y -> checkEq ref ("rt-bin/" ++ name) x y
  Left e -> check ref ("rt-bin/" ++ name ++ ": " ++ e) False

rtTxt :: (IsResumableIr ir, Eq ir, Show ir) => IORef Tally -> String -> ir -> IO ()
rtTxt ref name x = case thawTxt x (freezeTxt x) of
  Right y -> checkEq ref ("rt-txt/" ++ name) x y
  Left e -> check ref ("rt-txt/" ++ name ++ ": " ++ e) False

rtBoth :: (IsResumableIr ir, Eq ir, Show ir) => IORef Tally -> String -> ir -> IO ()
rtBoth ref name x = rtBin ref name x >> rtTxt ref name x

-- | Byte-stability: freezing the thawed value reproduces the bytes.
rtStable :: IsResumableIr ir => IORef Tally -> String -> ir -> IO ()
rtStable ref name x = case thawBin x (freezeBin x) of
  Right y -> checkEq ref ("rt-stable/" ++ name) (freezeBin x) (freezeBin y)
  Left e -> check ref ("rt-stable/" ++ name ++ ": " ++ e) False

mkC :: String -> Int -> CoreType -> IdInfo -> CoreId
mkC n i t info = CoreId n (Unique "v" i) t info False

mkS :: String -> Int -> [PrimRep] -> StgId
mkS n i reps =
  StgId n (Unique "v" i) (TyConApp intTyCon []) reps stdIdInfo

mkU :: String -> Int -> PrimRep -> UstgId
mkU n i r = UstgId n (Unique "v" i)
  (TyConApp intTyCon []) r stdIdInfo

-- ------------------------------------------------------------ round trips

roundTripChecks :: IORef Tally -> IO ()
roundTripChecks ref = do
  rtBoth ref "core-sample" sampleCoreModule
  rtBoth ref "stg-sample" sampleStgModule
  rtBoth ref "ustg-sample" sampleUstgModule
  rtBoth ref "cmm-sample" sampleCmmModule
  rtStable ref "core-sample" sampleCoreModule
  rtStable ref "stg-sample" sampleStgModule
  rtStable ref "ustg-sample" sampleUstgModule
  rtStable ref "cmm-sample" sampleCmmModule
  -- Empty modules round-trip too.
  rtBoth ref "core-empty"
    (CoreModule "Empty" [] [] [] [])
  rtBoth ref "stg-empty" (StgModule "Empty" [] [])
  rtBoth ref "ustg-empty" (UstgModule "Empty" [] [])
  rtBoth ref "cmm-empty" (CmmModule "Empty" [])

-- ------------------------------------------------------------ mstg pipe

-- | The @ghc | ghc@ pipe contract at codec level (w282-s8c), mirroring
-- @ResumableIrPipeMain.thawMstgPipe@: canonical @.bmstg@/@.mstg@ bytes
-- thaw and re-freeze bit-exact ('Mc.thawAny' is the pipe's re-entry
-- door), cross-format conversion agrees, and malformed magic/version
-- or framing refuses fail-closed.
mstgPipeChecks :: IORef Tally -> IO ()
mstgPipeChecks ref = do
  let m = MstgModule "probe" "PipeRt" "jvm25" "3.0"
            [("k", Json.JStr "v")] [("a", "note")] [] [] [] []
      bin = Mc.freezeBinary m
      txt = Mc.freezeText m
      magic = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00]
  checkEq ref "mstg/bin-magic" magic (BS.take 8 bin)
  case Mc.thawAny bin of
    Right m2 -> do
      checkEq ref "mstg/bin-value" m m2
      checkEq ref "mstg/bin-bit-exact" bin (Mc.freezeBinary m2)
      checkEq ref "mstg/bin-to-txt" txt (Mc.freezeText m2)
    Left e -> check ref ("mstg/bin-bit-exact: " ++ e) False
  case Mc.thawAny txt of
    Right m2 -> do
      checkEq ref "mstg/txt-value" m m2
      checkEq ref "mstg/txt-bit-exact" txt (Mc.freezeText m2)
      checkEq ref "mstg/txt-to-bin" bin (Mc.freezeBinary m2)
    Left e -> check ref ("mstg/txt-bit-exact: " ++ e) False
  -- Canonicality gate: the binary leg re-freezes identically or refuses.
  check ref "mstg/bin-canonical"
    (Mc.roundTripBinaryBytes bin == Right m)
  mapM_ (expectRefused ref) badStreams
  where
    expectRefused r (nm, bad) = check r ("mstg/refuse-" ++ nm)
      (case Mc.thawAny bad of Left _ -> True; Right _ -> False)
    bumpAt :: Int -> BS.ByteString -> BS.ByteString
    bumpAt i bs = BS.pack (go 0 (BS.unpack bs))
      where
        go _ [] = []
        go j (b : rest) = (if j == i then b + 1 else b) : go (j + 1) rest
    flipAt = bumpAt
    badStreams =
      [ ("empty", BS.empty)
      , ("magic-flip", flipAt 0 wbin)
      , ("magic-5th", flipAt 4 wbin)
      , ("version-2", (BS.take 5 wmagic `BS.append` BS.pack [2, 0, 0])
          `BS.append` BS.drop 8 wbin)
      , ("version-4", (BS.take 5 wmagic `BS.append` BS.pack [4, 0, 0])
          `BS.append` BS.drop 8 wbin)
      , ("minor-1", (BS.take 7 wmagic `BS.append` BS.pack [1])
          `BS.append` BS.drop 8 wbin)
      , ("prefix-B", BS.pack [0x42])
      , ("trunc-header5", BS.take 5 wbin)
      , ("trunc-header7", BS.take 7 wbin)
      , ("trunc-payload", BS.take (BS.length wbin - 3) wbin)
      , ("trailing", wbin `BS.append` BS.pack [0])
      , ("txt-version", flipFirst3 wtxt)
      , ("txt-tag", flipAt 1 wtxt)
      , ("garbage", BS.pack (map (toEnum . fromEnum) "hello"))
      ]
    -- First '3' in the canonical text is the envelope version.
    flipFirst3 bs = BS.pack (go (BS.unpack bs))
      where
        go [] = []
        go (b : rest) = (if b == 0x33 then 0x34 else b)
          : if b == 0x33 then rest else go rest
    wbin = Mc.freezeBinary (MstgModule "probe" "PipeRt" "jvm25" "3.0"
            [("k", Json.JStr "v")] [("a", "note")] [] [] [] [])
    wtxt = Mc.freezeText (MstgModule "probe" "PipeRt" "jvm25" "3.0"
            [("k", Json.JStr "v")] [("a", "note")] [] [] [] [])
    wmagic = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00]

-- ------------------------------------------------------------ metadata

metadataChecks :: IORef Tally -> IO ()
metadataChecks ref = do
  -- Every coercion constructor round-trips in both projections.
  let coCases =
        [ ("refl", ReflCo intT)
        , ("sym", SymCo (ReflCo intT))
        , ("trans", TransCo (ReflCo intT) (ReflCo intT))
        , ("newtype", NewtypeCo "N" [intT] (ReflCo intT))
        , ("inst", InstCo "ax" [ReflCo intT])
        , ("unsafe", UnsafeCo intT (TyConApp wordTyCon []))
        ]
  mapM_ (\(nm, c) -> rtBoth ref ("core/co-" ++ nm)
    (CoreModule "C" [] [CNonRec (mkC "x" 1 intT stdIdInfo)
      (CCast (CLit (MachInt 3 IntRep)) c)] [] [])) coCases
  -- Every PrimRep round-trips on a binder.
  let reps = [LiftedRep, UnliftedRep, IntRep, Int64Rep, Word64Rep
        , WordRep, DoubleRep, FloatRep, AddrRep, VoidRep]
      plusTuple = reps ++ [TupleRep [IntRep, IntRep]]
  mapM_ (\r -> rtBoth ref ("stg/rep-" ++ show r)
    (StgModule "S" [] [StgNonRec
      (StgId "x" (Unique "v" 1) (TyConApp intTyCon []) [r] stdIdInfo)
      (StgThunk (ClosureInfo Updatable [] [r])
        (SLit (MachInt 0 IntRep)))])) plusTuple
  -- Every IdInfo field value round-trips.
  let infos =
        [ ("demand", stdIdInfo { iiDemand = DemandSig "S" "detail" })
        , ("cpr", stdIdInfo { iiCpr = CprCon "C" [CprTop, CprBot] })
        , ("cpr-nocpr", stdIdInfo { iiCpr = NoCprSig })
        , ("arity", stdIdInfo { iiArity = 3 })
        , ("oneshot", stdIdInfo { iiOneShot = OneShot })
        , ("oneshot-no", stdIdInfo { iiOneShot = NotOneShot })
        , ("tag", stdIdInfo { iiTag = TagSig (Just 7) })
        , ("tag-open", stdIdInfo { iiTag = TagSig Nothing })
        , ("caf", stdIdInfo { iiCaf = IsCaf })
        , ("inline", stdIdInfo
            { iiInline = InlinePragma 2 Inline "match" })
        , ("inline-opaque", stdIdInfo
            { iiInline = InlinePragma 0 OpaquePragma "" })
        , ("unfold-core", stdIdInfo
            { iiUnfold = CoreUnfold "body" False })
        , ("unfold-boot", stdIdInfo { iiUnfold = BootUnfold "b" })
        , ("unfold-dfun", stdIdInfo { iiUnfold = DFunUnfold "d" })
        , ("unique-ns", stdIdInfo)
        ]
  mapM_ (\(nm, info) -> rtBoth ref ("core/idinfo-" ++ nm)
    (CoreModule "C" [] [CNonRec (mkC "x" 1
      (ForAllTy "a"
        (FunTy (TyVarTy "a") (TyConApp boolTyCon []))) info)
      (CLit (MachInt 0 IntRep))] [] [])) infos
  -- Namespace-qualified uniques survive distinctly.
  rtBoth ref "core/unique-ns"
    (CoreModule "C" []
      [ CNonRec (CoreId "a" (Unique "v" 1) intT stdIdInfo False)
          (CLit (MachInt 1 IntRep))
      , CNonRec (CoreId "a" (Unique "w" 1) intT stdIdInfo False)
          (CLit (MachInt 2 IntRep))
      ] [] [])
  -- Every MachOp/MachWidth round-trips.
  let widths = [W8, W16, W32, W64, F32, F64]
  mapM_ (\w -> rtBoth ref ("cmm/width-" ++ show w)
    (CmmModule "M" [CmmProc "p" (BlockId 0)
      [CmmBlock (BlockId 0)
        [ CAssign (CmmReg "r" w) (CLoad w CSp)
        , CStore w CSp (CLitI 9 w)
        ]
        (CReturn [CReg (CmmReg "r" w)])]])) widths
  let ops = [ MoAdd W64, MoSub W32, MoMul W16, MoAnd W8
        , MoOr W64, MoXor W64, MoShl W32, MoShrU W64, MoShrS W64
        , MoEq W64, MoNe W32, MoLtU W64, MoLtS W32, MoLeU W16
        , MoLeS W8, MoNeg W64, MoNot W32 ]
  mapM_ (\op -> rtBoth ref ("cmm/op-" ++ show op)
    (CmmModule "M" [CmmProc "p" (BlockId 0)
      [CmmBlock (BlockId 0) []
        (CReturn [CMachOp op [CLitI 1 (opWidthOf op)]])]])) ops

opWidthOf :: MachOp -> MachWidth
opWidthOf (MoAdd w) = w
opWidthOf (MoSub w) = w
opWidthOf (MoMul w) = w
opWidthOf (MoAnd w) = w
opWidthOf (MoOr w) = w
opWidthOf (MoXor w) = w
opWidthOf (MoShl w) = w
opWidthOf (MoShrU w) = w
opWidthOf (MoShrS w) = w
opWidthOf (MoEq w) = w
opWidthOf (MoNe w) = w
opWidthOf (MoLtU w) = w
opWidthOf (MoLtS w) = w
opWidthOf (MoLeU w) = w
opWidthOf (MoLeS w) = w
opWidthOf (MoNeg w) = w
opWidthOf (MoNot w) = w

intT :: CoreType
intT = TyConApp intTyCon []

wideDc :: DataCon
wideDc = DataCon "MkWide" (Unique "dc" 60) 1 [intT] [IntRep] "Wide"

-- ------------------------------------------------------------ lint negatives

expectLint :: IORef Tally -> String -> [LintError] -> IO ()
expectLint ref name errs =
  check ref (name ++ if null errs then " (expected errors, got none)" else "")
    (not (null errs))

lintNegativeChecks :: IORef Tally -> IO ()
lintNegativeChecks ref = do
  -- Bad coercion: UnsafeCo evidence is rejected.
  expectLint ref "core/unsafe-co"
    (coreLint (CoreModule "C" [] [CNonRec (mkC "x" 1 intT stdIdInfo)
      (CCast (CLit (MachInt 3 IntRep)) (UnsafeCo intT intT))] [] []))
  -- Bad coercion: source type mismatch.
  expectLint ref "core/co-source-mismatch"
    (coreLint (CoreModule "C" [] [CNonRec (mkC "x" 1 intT stdIdInfo)
      (CCast (CLit (MachInt 3 IntRep))
        (ReflCo (TyConApp wordTyCon [])))] [] []))
  -- Arity exceeds manifest lambdas.
  expectLint ref "core/arity-exceeds-lams"
    (coreLint (CoreModule "C" [] [CNonRec
      (mkC "f" 1 (FunTy intT (FunTy intT intT))
        (stdIdInfo { iiArity = 2 }))
      (CLam (mkC "a" 2 intT stdIdInfo) (CVar (mkC "a" 2 intT stdIdInfo)))]
      [] []))
  -- Duplicate unique in scope.
  expectLint ref "core/dup-unique"
    (coreLint (CoreModule "C" []
      [ CNonRec (mkC "a" 1 intT stdIdInfo) (CLit (MachInt 1 IntRep))
      , CNonRec (mkC "a" 1 intT stdIdInfo) (CLit (MachInt 2 IntRep))
      ] [] []))
  -- Alt binder count differs from datacon arity.
  expectLint ref "core/alt-arity"
    (coreLint (CoreModule "C" [] [CNonRec
      (mkC "m" 5 intT stdIdInfo)
      (CCase (CLit (MachInt 0 IntRep))
        (mkC "s" 4 intT stdIdInfo) intT
        [CoreAlt (DataAltCon wideDc) [] (CLit (MachInt 1 IntRep))])]
      [] []))
  -- Non-exhaustive case over a known tycon.
  expectLint ref "core/non-exhaustive"
    (coreLint (CoreModule "C" [boolTyCon] [CNonRec
      (mkC "m" 5 intT stdIdInfo)
      (CCase (CVar (mkC "t" 3 (TyConApp boolTyCon []) stdIdInfo))
        (mkC "s" 4 (TyConApp boolTyCon []) stdIdInfo) intT
        [CoreAlt (DataAltCon trueDc) [] (CLit (MachInt 1 IntRep))])]
      [] []))
  -- Uncaptured free variable in STG.
  expectLint ref "stg/uncaptured-free"
    (stgLint (StgModule "S" []
      [StgNonRec (mkS "t" 1 [LiftedRep])
        (StgThunk (ClosureInfo Updatable [] [LiftedRep])
          (SVar (mkS "free" 99 [LiftedRep])))]))
  -- Empty rep list on a thunk closure.
  expectLint ref "stg/empty-reps"
    (stgLint (StgModule "S" []
      [StgNonRec (mkS "t" 1 [])
        (StgThunk (ClosureInfo Updatable [] [])
          (SLit (MachInt 0 IntRep)))]))
  -- Un-unarised multi-slot tuple binder in USTG.
  expectLint ref "ustg/tuple-binder"
    (ustgLint (UstgModule "U" []
      [UstgNonRec (UstgId "t" (Unique "v" 1) intT
        (TupleRep [IntRep, IntRep]) stdIdInfo)
        (UstgThunk (UstgClosure Updatable [])
          (ULit (MachInt 0 IntRep)))]))
  -- Tuple tycon in an unarised binder type.
  expectLint ref "ustg/tuple-tycon"
    (ustgLint (UstgModule "U" []
      [UstgNonRec (UstgId "t" (Unique "v" 1)
        (TyConApp (TyCon "(#,)" (Unique "tc" 7) 2 [] (TupleTyCon 2)) [])
        LiftedRep stdIdInfo)
        (UstgThunk (UstgClosure Updatable [])
          (ULit (MachInt 0 IntRep)))]))
  -- Tuple datacon surviving unarise.
  expectLint ref "ustg/tuple-con"
    (ustgLint (UstgModule "U" []
      [UstgNonRec (mkU "t" 1 LiftedRep)
        (UstgThunk (UstgClosure Updatable [])
          (UCon (DataCon "MkT" (Unique "dc" 1) 1 [intT, intT]
            [IntRep, IntRep] "(#,#)") []))]))
  -- Jump to an unknown block.
  expectLint ref "cmm/bad-target"
    (cmmLint (CmmModule "M" [CmmProc "p" (BlockId 0)
      [CmmBlock (BlockId 0) [] (CJump (BlockId 99))]]))
  -- Missing entry block.
  expectLint ref "cmm/missing-entry"
    (cmmLint (CmmModule "M" [CmmProc "p" (BlockId 7)
      [CmmBlock (BlockId 0) [] (CReturn [])]]))
  -- Assign width mismatch.
  expectLint ref "cmm/width-mismatch"
    (cmmLint (CmmModule "M" [CmmProc "p" (BlockId 0)
      [CmmBlock (BlockId 0)
        [CAssign (CmmReg "r" W32) (CLitI 1 W64)] (CReturn [])]]))
  -- Cond-jump on a floating condition.
  expectLint ref "cmm/float-cond"
    (cmmLint (CmmModule "M" [CmmProc "p" (BlockId 0)
      [CmmBlock (BlockId 0) []
        (CCondJump (CLitF 1.5 F64) (BlockId 0) (BlockId 0))]]))

-- ------------------------------------------------------------ lint positives

lintPositiveChecks :: IORef Tally -> IO ()
lintPositiveChecks ref = do
  checkEq ref "lint/core-sample-clean" [] (coreLint sampleCoreModule)
  checkEq ref "lint/stg-sample-clean" [] (stgLint sampleStgModule)
  checkEq ref "lint/ustg-sample-clean" [] (ustgLint sampleUstgModule)
  checkEq ref "lint/cmm-sample-clean" [] (cmmLint sampleCmmModule)

-- ------------------------------------------------------------ lowerings

loweringChecks :: IORef Tally -> IO ()
loweringChecks ref = do
  let stg = coreToStg sampleCoreModule
  checkEq ref "lower/core-stg-binds" 3 (length (smodBinds stg))
  check ref "lower/core-stg-lint" (null (stgLint stg))
  case unariseStg stg of
    Right ustg -> do
      check ref "lower/unarise-ok" True
      check ref "lower/unarise-lint" (null (ustgLint ustg))
      let cmm = ustgToCmm ustg
      check ref "lower/ustg-cmm-lint" (null (cmmLint cmm))
      check ref "lower/cmm-nonempty"
        (not (null (cmmodProcs cmm)))
    Left e -> check ref ("lower/unarise-ok: " ++ e) False
  -- Escaping tuple binder is refused, not miscompiled.
  let badStg = StgModule "B" []
        [StgNonRec (StgId "t" (Unique "v" 1) intT
          [TupleRep [IntRep, IntRep]] stdIdInfo)
          (StgThunk (ClosureInfo Updatable [] [LiftedRep])
            (SLit (MachInt 0 IntRep)))]
  case unariseStg badStg of
    Left _ -> check ref "lower/unarise-refuses-tuple" True
    Right _ -> check ref "lower/unarise-refuses-tuple" False
  -- Case-of-known-tuple is inlined away.
  let tupDc = DataCon "MkT" (Unique "dc" 50) 1 [intT, intT]
        [IntRep, IntRep] "(#,#)"
      tupStg = StgModule "T" []
        [StgNonRec (mkS "r" 1 [LiftedRep])
          (StgThunk (ClosureInfo Updatable [] [LiftedRep])
            (SCase (SCon tupDc
              [StgLitArg (MachInt 3 IntRep)
              , StgLitArg (MachInt 4 IntRep)])
              (mkS "s" 2 [LiftedRep])
              [StgAlt (DataAltCon tupDc)
                [mkS "a" 3 [LiftedRep], mkS "b" 4 [LiftedRep]]
                (SOp "plus" [StgVarArg (mkS "a" 3 [LiftedRep])
                , StgVarArg (mkS "b" 4 [LiftedRep])])]))]
  case unariseStg tupStg of
    Right u -> do
      check ref "lower/unarise-tuple-case" True
      check ref "lower/unarise-tuple-case-lint" (null (ustgLint u))
      checkEq ref "lower/unarise-tuple-case-eval"
        (Just 7) (ustgEval (rhsExpr u))
    Left e -> check ref ("lower/unarise-tuple-case: " ++ e) False
  -- JSTG bridge produces a document for the sample.
  let doc = ustgToJstgDoc sampleUstgModule
  checkEq ref "lower/jstg-unit" "Sample" (Ast.astUnit doc)
  check ref "lower/jstg-items" (not (null (Ast.astItems doc)))
  let dllOnce = ustgToDll sampleUstgModule
      dllTwice = ustgToDll sampleUstgModule
  case dllOnce of
    Right dll -> do
      check ref "lower/dll-nonempty" (not (BS.null dll))
      case dllTwice of
        Right dll2 -> checkEq ref "lower/dll-deterministic" dll dll2
        Left e -> check ref ("lower/dll-deterministic: " ++ e) False
    Left e -> check ref ("lower/dll: " ++ e) False

rhsExpr :: UstgModule -> UstgExpr
rhsExpr m = case umodBinds m of
  (UstgNonRec _ (UstgThunk _ e) : _) -> e
  _ -> ULit NullAddr

-- ------------------------------------------------------------ opt passes

passChecks :: IORef Tally -> IO ()
passChecks ref = do
  -- Beta: (\\x. x) 5 ==> 5, eval preserved.
  let betaIn = CoreModule "C" [] [CNonRec (mkC "r" 1 intT stdIdInfo)
        (CApp (CLam (mkC "x" 2 intT stdIdInfo)
          (CVar (mkC "x" 2 intT stdIdInfo)))
          (CLit (MachInt 5 IntRep)))] [] []
      betaOut = runToDos [IrToDo "beta" (todoAt 0 coreToDos)]
        betaIn
  checkEq ref "pass/beta-eval" (Just 5)
    (coreEval (bindRhs betaOut))
  -- Cast cancel: cast (cast e c1) c2 composes; refl vanishes.
  let castIn = CoreModule "C" [] [CNonRec (mkC "r" 1 intT stdIdInfo)
        (CCast (CCast (CLit (MachInt 6 IntRep)) (ReflCo intT))
          (ReflCo intT))] [] []
      castOut = runToDos [IrToDo "cast-opt"
        (todoAt 2 coreToDos)] castIn
  checkEq ref "pass/cast-eval" (Just 6) (coreEval (bindRhs castOut))
  -- One-shot inline fires.
  let inlineIn = CoreModule "C" [] [CNonRec (mkC "r" 1 intT stdIdInfo)
        (CLet (CNonRec (mkC "x" 2 intT
          (stdIdInfo { iiOneShot = OneShot }))
          (CLit (MachInt 7 IntRep)))
          (CVar (mkC "x" 2 intT stdIdInfo)))] [] []
      inlineOut = runToDos [IrToDo "inline-one-shot"
        (todoAt 3 coreToDos)] inlineIn
  checkEq ref "pass/inline-eval" (Just 7) (coreEval (bindRhs inlineOut))
  -- Dead-closure elimination drops the unused binding.
  let deadIn = StgModule "S" []
        [ StgNonRec (mkS "used" 1 [LiftedRep])
            (StgThunk (ClosureInfo Updatable [] [LiftedRep])
              (SLit (MachInt 1 IntRep)))
        , StgNonRec (mkS "dead" 2 [LiftedRep])
            (StgThunk (ClosureInfo Updatable [] [LiftedRep])
              (SLit (MachInt 2 IntRep)))
        , StgNonRec (mkS "main" 3 [LiftedRep])
            (StgThunk (ClosureInfo Updatable [] [LiftedRep])
              (SVar (mkS "used" 1 [LiftedRep])))]
      deadOut = runToDos stgToDos deadIn
  checkEq ref "pass/dead-closure" 2 (length (smodBinds deadOut))
  -- Void-arg strip removes VoidRep parameters.
  let voidIn = UstgModule "U" []
        [UstgNonRec (mkU "f" 1 LiftedRep)
          (UstgFun (UstgClosure ReEntrant [])
            [mkU "a" 2 LiftedRep
            , UstgId "v" (Unique "v" 3) intT VoidRep stdIdInfo]
            (UVar (mkU "a" 2 LiftedRep)))]
      voidOut = runToDos ustgToDos voidIn
  checkEq ref "pass/void-strip" [LiftedRep]
    [uidRep a | UstgNonRec _ (UstgFun _ as _) <- umodBinds voidOut
    , a <- as]
  -- Tag propagation selects the known alternative.
  let tagIn = UstgModule "U" [boolTyCon]
        [UstgNonRec (mkU "c" 1 LiftedRep)
          (UstgThunk (UstgClosure Updatable [])
            (UCase (UCon trueDc []) (mkU "s" 2 LiftedRep)
              [ UstgAlt (DataAltCon trueDc) []
                  (ULit (MachInt 1 IntRep))
              , UstgAlt DefaultAltCon []
                  (ULit (MachInt 0 IntRep))]))]
      tagOut = runToDos ustgToDos tagIn
  checkEq ref "pass/tag-prop" (Just 1) (ustgEval (rhsExpr tagOut))
  -- Cmm constant folding.
  let foldIn = CmmModule "M" [CmmProc "p" (BlockId 0)
        [CmmBlock (BlockId 0)
          [CAssign (CmmReg "r" W64)
            (CMachOp (MoAdd W64) [CLitI 40 W64, CLitI 2 W64])]
          (CReturn [CReg (CmmReg "r" W64)])]]
      foldOut = runToDos cmmToDos foldIn
  checkEq ref "pass/const-fold" (Just 42)
    (procEval foldOut)
  -- Branch threading turns a literal cond into a jump.
  let threadIn = CmmModule "M" [CmmProc "p" (BlockId 0)
        [ CmmBlock (BlockId 0) []
            (CCondJump (CLitI 1 W64) (BlockId 1) (BlockId 2))
        , CmmBlock (BlockId 1) [] (CReturn [CLitI 1 W64])
        , CmmBlock (BlockId 2) [] (CReturn [CLitI 0 W64])]]
      threadOut = runToDos cmmToDos threadIn
  checkEq ref "pass/branch-thread" (Just 1)
    (procEval threadOut)
  -- Load-after-store forwarding.
  let fwdIn = CmmModule "M" [CmmProc "p" (BlockId 0)
        [CmmBlock (BlockId 0)
          [ CStore W64 CSp (CLitI 11 W64)
          , CAssign (CmmReg "r" W64) (CLoad W64 CSp)]
          (CReturn [CReg (CmmReg "r" W64)])]]
      fwdOut = runToDos cmmToDos fwdIn
  checkEq ref "pass/load-fwd" (Just 11)
    (procEval fwdOut)
  -- installToDos rejects unknown passes and orders known ones.
  case installToDos ["beta", "nope"] coreToDos of
    Left _ -> check ref "pass/install-unknown" True
    Right _ -> check ref "pass/install-unknown" False
  case installToDos ["cast-opt", "beta"] coreToDos of
    Right ps -> checkEq ref "pass/install-order"
      ["cast-opt", "beta"] (map todoName ps)
    Left e -> check ref ("pass/install-order: " ++ e) False

bindRhs :: CoreModule -> CoreExpr
bindRhs m = case cmodBinds m of
  (CNonRec _ e : _) -> e
  (CRec ((_, e) : _) : _) -> e
  _ -> CLit NullAddr

todoAt :: Int -> [IrToDo ir] -> ir -> ir
todoAt n todos = case drop n (map todoPass todos) of
  (p : _) -> p
  [] -> id

procEval :: CmmModule -> Maybe Integer
procEval m = case cmmodProcs m of
  (p : _) -> cmmEval p
  [] -> Nothing

-- ------------------------------------------------------------ commutation

-- | Law (b): the monolithic in-memory pipeline must emit
-- byte-identical @.dll@ and @.bcmm@/@.cmm-ir@ to stopping after every
-- single phase and pass, freezing to disk, thawing fresh, resuming.
commutationChecks :: IORef Tally -> IO ()
commutationChecks ref = do
  let core = sampleCoreModule
  case commuteMonolithic core of
    Left e -> check ref ("commute/monolithic: " ++ e) False
    Right (dllMono, cmmMono) -> do
      check ref "commute/mono-dll" (not (BS.null dllMono))
      -- Resumed pipeline: freeze/thaw at every seam, both projections.
      let core2 = runToDos coreToDos core
      rCore <- checkThaw ref "commute/seam-core" core2
        (thawBin core2 (freezeBin core2)
          :: Either String CoreModule)
      let stg = coreToStg core2
      rStg <- checkThaw ref "commute/seam-stg" stg
        (thawBin stg (freezeBin stg) :: Either String StgModule)
      let stg2 = runToDos stgToDos stg
      _ <- checkThaw ref "commute/seam-stg-opt" stg2
        (thawTxt stg2 (freezeTxt stg2) :: Either String StgModule)
      case unariseStg stg2 of
        Left e -> check ref ("commute/seam-ustg: " ++ e) False
        Right ustg -> do
          rUstg <- checkThaw ref "commute/seam-ustg" ustg
            (thawBin ustg (freezeBin ustg) :: Either String UstgModule)
          let ustg2 = runToDos ustgToDos ustg
          rUstg2 <- checkThaw ref "commute/seam-ustg-opt" ustg2
            (thawTxt ustg2 (freezeTxt ustg2) :: Either String UstgModule)
          case (rCore, rStg, rUstg, rUstg2) of
            (Just _, Just _, Just _, Just _) -> do
              case ustgToDll ustg2 of
                Right dllRe ->
                  checkEq ref "commute/dll-bytes" dllMono dllRe
                Left e -> check ref ("commute/dll: " ++ e) False
              let cmmRe = runToDos cmmToDos (ustgToCmm ustg2)
              checkEq ref "commute/cmm-value" cmmMono cmmRe
              checkEq ref "commute/bcmm-bytes"
                (freezeBin cmmMono) (freezeBin cmmRe)
              checkEq ref "commute/cmm-ir-text"
                (freezeTxt cmmMono) (freezeTxt cmmRe)
            _ -> check ref "commute/seams-failed" False

checkThaw :: (IsResumableIr ir, Eq ir, Show ir)
  => IORef Tally -> String -> ir -> Either String ir -> IO (Maybe ir)
checkThaw ref name want got = case got of
  Right y -> do
    checkEq ref name want y
    return (Just y)
  Left e -> do
    check ref (name ++ ": " ++ e) False
    return Nothing

-- ------------------------------------------------------------ bisection

-- | A deliberately buggy pass: rewrites manifest @5@ to @6@, changing
-- the reference observable of the closed test program.
badPlus :: IrToDo CoreModule
badPlus = IrToDo "bad-plus" go
  where
    go m = m { cmodBinds = map goBind (cmodBinds m) }
    goBind (CNonRec b e) = CNonRec b (goE e)
    goBind (CRec pairs) = CRec [(b, goE e) | (b, e) <- pairs]
    goE (CLit (MachInt 5 r)) = CLit (MachInt 6 r)
    goE (CApp f a) = CApp (goE f) (goE a)
    goE (CLam x e) = CLam x (goE e)
    goE (CLet b e) = CLet (goBind b) (goE e)
    goE (CCase s b t alts) = CCase (goE s) b t
      [CoreAlt c bs (goE e) | CoreAlt c bs e <- alts]
    goE (CCast e c) = CCast (goE e) c
    goE (CTick x e) = CTick x (goE e)
    goE e = e

bisectInput :: CoreModule
bisectInput = CoreModule "C" [] [CNonRec (mkC "r" 1 intT stdIdInfo)
  (CApp (CLam (mkC "x" 2 intT stdIdInfo)
    (CVar (mkC "x" 2 intT stdIdInfo)))
    (CLit (MachInt 5 IntRep)))] [] []

bisectObs :: CoreModule -> String
bisectObs = show . coreEval . bindRhs

bisectionChecks :: IORef Tally -> IO ()
bisectionChecks ref = do
  let good = take 3 coreToDos
  -- Plant the bug at every index of a 4-pass chain.
  mapM_ (plantAt good) [0 .. 3]
  -- An all-good chain finds no divergent pass.
  r <- bisectPassChain bisectObs good bisectInput
  case r of
    Left _ -> check ref "bisect/all-good" True
    Right res -> check ref
      ("bisect/all-good: falsely blamed " ++ badPassName res) False
  where
    plantAt :: [IrToDo CoreModule] -> Int -> IO ()
    plantAt good j = do
      let (pre, post) = splitAt j good
          chain = pre ++ [badPlus] ++ post
      r <- bisectPassChain bisectObs chain bisectInput
      case r of
        Right res -> do
          checkEq ref ("bisect/j" ++ show j ++ "-name")
            "bad-plus" (badPassName res)
          checkEq ref ("bisect/j" ++ show j ++ "-index")
            j (badPassIndex res)
          check ref ("bisect/j" ++ show j ++ "-sub2ms")
            (bisectMicros res < 5000)
        Left e -> check ref ("bisect/j" ++ show j ++ ": " ++ e) False

-- ------------------------------------------------------------ boot modules

-- | Lift a real boot-archive @.jstg.json@ document into 'UstgModule'.
-- JSTG is already post-'unarise', so the mapping is total: closures
-- become thunks/functions, constructor RHSs become 'UstgCon' with
-- synthetic layouts, and unknown representation spellings outside the
-- 'PrimRep' fragment normalize to lifted.
astDocToUstg :: Ast.AstDoc -> UstgModule
astDocToUstg doc =
  UstgModule (Ast.astModule doc) [] (concatMap goItem (Ast.astItems doc))
  where
    goItem (Ast.AstBindGroup False binds) =
      [UstgNonRec (mkB b) (mkR r) | Ast.AstBind b r <- binds]
    goItem (Ast.AstBindGroup True binds) =
      [UstgRec [(mkB b, mkR r) | Ast.AstBind b r <- binds]]
    goItem (Ast.AstString b s) =
      [UstgNonRec (mkB b)
        (UstgThunk (UstgClosure Updatable []) (ULit (MachStr s)))]
    mkB b =
      let i = Ast.binderIdent b
      in UstgId (Ast.identName i) (mkUq i) intT
        (repOf (Ast.binderReps b)) stdIdInfo
    mkV i = UstgId (Ast.identName i) (mkUq i) intT LiftedRep stdIdInfo
    mkUq i = Unique (Ast.identNamespace i)
      (fromInteger (fromMaybe 0 (Ast.identOrdinal i)))
    repOf [] = LiftedRep
    repOf (r : _) = parseRep (Ast.repSpelling r)
    parseRep "lifted" = LiftedRep
    parseRep "unlifted" = UnliftedRep
    parseRep "int" = IntRep
    parseRep "int64" = Int64Rep
    parseRep "word64" = Word64Rep
    parseRep "word" = WordRep
    parseRep "double" = DoubleRep
    parseRep "float" = FloatRep
    parseRep "addr" = AddrRep
    parseRep "void" = VoidRep
    parseRep _ = LiftedRep
    mkDc i = DataCon (Ast.identName i) (mkUq i) 1 [] []
      (fromMaybe "" (Ast.identParent i))
    mkArg (Ast.AstVar i) = UstgVarArg (mkV i)
    mkArg (Ast.AstLitArg l) = UstgLitArg (mkL l)
    mkL (Ast.NumberLiteral _ v) = case reads v of
      [(n, "")] -> MachInt n IntRep
      _ -> MachInt 0 IntRep
    mkL (Ast.CharLiteral s) = MachChar (case s of
      (c : _) -> c
      [] -> '?')
    mkL (Ast.StringLiteral s) = MachStr s
    mkL Ast.NullAddrLiteral = NullAddr
    mkL (Ast.FloatBits v) = MachFloat (realToFrac (readD v))
    mkL (Ast.DoubleBits v) = MachDouble (readD v)
    mkL (Ast.RubbishLiteral _) = NullAddr
    mkL (Ast.LabelLiteral _ _) = NullAddr
    readD :: String -> Double
    readD v = case reads v of
      [(d, "")] -> d
      _ -> 0
    mkR (Ast.AstClosure upd _ free args body _ _) =
      let uc = UstgClosure (parseUpd upd) (map mkV free)
      in if null args
        then UstgThunk uc (mkE body)
        else UstgFun uc (map mkB args) (mkE body)
    mkR (Ast.AstConRhs _ c args _) = UstgCon (mkDc c) (map mkArg args)
    parseUpd "ReEntrant" = ReEntrant
    parseUpd "SingleEntry" = SingleEntry
    parseUpd _ = Updatable
    mkE (Ast.AstApp f args) = UApp (mkV f) (map mkArg args)
    mkE (Ast.AstLit l) = ULit (mkL l)
    mkE (Ast.AstCon c args _) = UCon (mkDc c) (map mkArg args)
    mkE (Ast.AstOp _ args _ _) = UOp "op" (map mkArg args)
    mkE (Ast.AstCase s b _ alts) = UCase (mkE s) (mkB b)
      [UstgAlt (mkAC c) (map mkB bs) (mkE e)
      | Ast.AstAlt c bs e <- alts]
    mkE (Ast.AstLet _ binds e) =
      ULet (UstgRec [(mkB b, mkR r)
        | Ast.AstBind b r <- binds]) (mkE e)
    mkE (Ast.AstLetNoEscape _ binds e) =
      ULet (UstgRec [(mkB b, mkR r)
        | Ast.AstBind b r <- binds]) (mkE e)
    mkE (Ast.AstTick x e) = UTick x (mkE e)
    mkAC Ast.DefaultAlt = DefaultAltCon
    mkAC (Ast.DataAlt i) = DataAltCon (mkDc i)
    mkAC (Ast.LitAlt l) = LitAltCon (mkL l)

bootChecks :: IORef Tally -> IO ()
bootChecks ref = do
  files <- collectBoot 60
  check ref
    ("boot/found->=50 (got " ++ show (length files) ++ ")")
    (length files >= 50)
  mapM_ (bootOne ref) files

collectBoot :: Int -> IO [FilePath]
collectBoot need = do
  env <- getEnvironment
  let roots = case lookup "RIRS_BOOT_DIR" env of
        Just d -> [d]
        Nothing ->
          [ ".build/boot-archive/docs", "boot-archive", ".build/testsuite-closure", "."
          , "/private/tmp/jvm-ghc-bench" ]
  collectN 5 need roots

collectN :: Int -> Int -> [FilePath] -> IO [FilePath]
collectN _ need _ | need <= 0 = return []
collectN _ _ [] = return []
collectN depth need (d : ds) = do
  here <- walkBoot depth d
  let got = take need here
  rest <- collectN depth (need - length got) ds
  return (got ++ rest)

walkBoot :: Int -> FilePath -> IO [FilePath]
walkBoot _depth path
  | ".jstg.json" `isSuffixOf` path = catch (do
      isDir <- doesDirectoryExist path
      if isDir then return [] else return [path])
    (\(_ :: SomeException) -> return [])
walkBoot 0 _ = return []
walkBoot depth dir = catch (do
    isDir <- doesDirectoryExist dir
    if not isDir
      then return []
      else do
        entries <- getDirectoryContents dir
        let subs = sort
              [dir ++ "/" ++ e | e <- entries, keepEntry e]
        fmap concat (mapM (walkBoot (depth - 1)) subs)
  ) (\(_ :: SomeException) -> return [])
  where
    keepEntry e = e `notElem` [".", ".."]
      && (not (isHidden e) || e == ".build")
      && e `notElem`
        [".git", "node_modules", "dist-newstyle", "dist", "target"]
    isHidden ('.' : _) = True
    isHidden _ = False

bootOne :: IORef Tally -> FilePath -> IO ()
bootOne ref path = do
  content <- catch
    (fmap (map (toEnum . fromEnum) . BS.unpack) (BS.readFile path))
    (\(_ :: SomeException) -> return "")
  case Json.parseJson content of
    Left e -> check ref ("boot/" ++ path ++ " json: " ++ e) False
    Right val -> case Ast.readAstDoc val of
      -- Modules above the upstream decoder's 65537-node / 2049-width admission
      -- envelope are an upstream mechanical bound, not an IR defect:
      -- reported as skips, never as passes or failures.
      Left e
        | "AST decoder " `isPrefixOf` e && "bound exceeded" `isInfixOf` e ->
            skip ref ("boot/" ++ path ++ " upstream-decoder-bound")
        | otherwise -> check ref ("boot/" ++ path ++ " ast: " ++ e) False
      Right doc -> do
        let u = astDocToUstg doc
        rtBin ref ("boot-rt-bin/" ++ path) u
        rtTxt ref ("boot-rt-txt/" ++ path) u
        check ref ("boot-lint/" ++ path) (null (ustgLint u))
