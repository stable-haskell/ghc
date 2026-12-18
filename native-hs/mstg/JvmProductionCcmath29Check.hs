-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the @ccall@ @sin@\/ @sqrt@\/ @cos@\/ @pow@
-- double lowering (slot ccmath29, Goal 0037; @cos@\/ @pow@
-- added from the exact captured signatures @cgrun035@ and
-- @ReducingFfiSignature@; the num009 @math.h@ forms added:
-- safe @cos@\\/ @sqrt@\\/ @tan@ double and safe
-- @sinf@\\/ @cosf@\\/ @tanf@\\/ @sqrtf@ float), through the
-- public emitter only ('lowerProductionArchive'). Exact
-- observed shapes
-- (baseline + live pixel logs): @ccall unsafe "sin"@ double,
-- @ccall safe "sin"@ double, @ccall unsafe "sqrt"@ double and
-- @ccall unsafe "cos"@ double, each @[double] -> [double]@
-- behind the state token, plus @ccall safe "pow"@ as
-- @[double, double] -> [double]@ behind the token, the num009
-- safe double forms as @[double] -> [double]@, and the num009
-- safe float forms as @[float] -> [float]@.
--
-- * Regression: imported C @sin@ relies on libm bit-exactly, but
--   the previous slice emitted @java/lang/Math.sin@ (not
--   bit-exact against libm) on the pure lane. @sin@ must now take
--   exactly the @sinDouble#@ primop lowering: raw bits to
--   @ghcjvm/rts/NativeMath.sinDouble@ @(J)J@, never @Math.sin@.
-- * Positive: @sin@ (unsafe and safe, variable and literal,
--   recorded-double formal -- the lane a captured double keeps --
--   and recorded-double heap field)
--   emits @NativeMath.sinDouble@ @(J)J@ with no
--   @java/lang/Math@ leg, so the facade's pure-profile refusal
--   is preserved with no fallback. @sqrt@ keeps exactly the
--   @sqrtDouble#@ shape: decode, @Math.sqrt@ @(D)D@ (correctly
--   rounded), re-encode, no @NativeMath@. @cos@ takes exactly
--   the @cosDouble#@ shape (@NativeMath.cosDouble@ @(J)J@, no
--   @Math@ leg) and @pow@ exactly the @**##@ shape
--   (@NativeMath.powerDouble@ @(JJ)J@), in logical
--   @(base, exponent)@ order: byte-for-byte the primop on
--   @(x, y)@ and not the primop on @(y, x)@. Primop lanes
--   unchanged.
-- * Negative: unsafe @tan@, unsafe float forms and
--   unsafe @pow@ (all unobserved), @capi@, non-function,
--   aliased or mangled labels, wrong result reps, arity, state
--   token, wrong-lane operands, unrecorded operands (a multi-rep
--   field binder or an unbound variable: no exact recorded rep, so
--   the operand must refuse as unrecorded, never reinterpreted as
--   double bits) and malformed bit literals all
--   refuse, as do the precedence shapes: a checked-C binding
--   naming @sin@ (checked path wins and refuses the double
--   shape) and the @ghcjvm-local-ccall@ convention
--   (local-export dispatch ahead of this family).
--
-- Run standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg -inative-hs/codegen JvmProductionCcmath29Check.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( CheckedCBinding (..), ProductionProgram (..),
    lowerProductionArchive, lowerProductionArchiveWithCheckedC )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "Ccmath29Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing
xId, yId, sId :: MstgIdent
xId = loc "x" 0; yId = loc "y" 1; sId = loc "s" 3
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
rwArg, sArg, xArg, yArg :: MstgArg
rwArg = MVarArg rwId; sArg = MVarArg sId; xArg = MVarArg xId; yArg = MVarArg yId
mkMod :: MstgOp -> [MstgArg] -> [String] -> [String] -> [MstgBinder] -> MstgModule
mkMod op args resReps binderReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    altBs = [b "value" [rep] ix | (ix, rep) <- zip [10..] binderReps]
    body = MCase scrut (b "ds" binderReps 9)
      (MMultiAlt (fromIntegral (length binderReps)))
      [MstgAlt (MDataAlt voidCon) altBs (MLit (NumberLit "int" "41"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
-- Primop module in the proven Fptrans shape (entry x -> primop).
primMod :: String -> [MstgArg] -> MstgModule
primMod prim args = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "double"] Nothing)
      (MClosure "reentrant" "dont-care" []
        [MstgBinder xId [MstgRep "double"] Nothing]
        (MOp (MPrimOp prim) args [MstgRep "double"] Nothing)
        (Just [MstgRep "double"]) Nothing)
fs :: String -> String -> String -> MstgOp
fs conv safety label = MForeignStatic conv safety label True
sinU, sinS, sqrtU, sqrtS, cosU, cosS, powS, tanS :: MstgOp
sinU = fs "ccall" "unsafe" "sin"
sinS = fs "ccall" "safe" "sin"
sqrtU = fs "ccall" "unsafe" "sqrt"
sqrtS = fs "ccall" "safe" "sqrt"
cosU = fs "ccall" "unsafe" "cos"
cosS = fs "ccall" "safe" "cos"
powS = fs "ccall" "safe" "pow"
tanS = fs "ccall" "safe" "tan"
tgammaU, tgammaS :: MstgOp
tgammaU = fs "ccall" "unsafe" "tgamma"
tgammaS = fs "ccall" "safe" "tgamma"
sinfS, cosfS, tanfS, sqrtfS :: MstgOp
sinfS = fs "ccall" "safe" "sinf"
cosfS = fs "ccall" "safe" "cosf"
tanfS = fs "ccall" "safe" "tanf"
sqrtfS = fs "ccall" "safe" "sqrtf"
goodArgs :: [MstgArg]
goodArgs = [xArg, rwArg]
powGoodArgs :: [MstgArg]
powGoodArgs = [xArg, yArg, rwArg]
dblEntry :: [MstgBinder]
dblEntry = [b "x" ["double"] 0]
dbl2Entry :: [MstgBinder]
dbl2Entry = [b "x" ["double"] 0, b "y" ["double"] 1]
fltDblEntry, dblFltEntry :: [MstgBinder]
fltDblEntry = [b "x" ["float"] 0, b "y" ["double"] 1]
dblFltEntry = [b "x" ["double"] 0, b "y" ["float"] 1]
fltEntry :: [MstgBinder]
fltEntry = [b "x" ["float"] 0]
wordEntry :: [MstgBinder]
wordEntry = [b "x" ["word"] 0]
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
runChecked :: CheckedCBinding -> MstgModule -> Either String ProductionProgram
runChecked binding m = case lowerProductionArchiveWithCheckedC (Just binding) [] [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO a
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> [String] -> IO ()
expectCall label moduled required forbidden = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) required
                          && not (any (`hasUtf8` prog) forbidden))
    (failCheck (label ++ " emitted no exact call shape"))
expectPrim :: String -> MstgModule -> [String] -> IO ()
expectPrim label moduled needles = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " primop lane changed"))
emitBytes :: String -> MstgModule -> IO [BS.ByteString]
emitBytes name moduled = case run moduled of
  Left why -> failCheck (name ++ " refused: " ++ why)
  Right prog -> pure (map snd (prodClasses prog))
expectSameEmission :: String -> MstgModule -> MstgModule -> IO ()
expectSameEmission name lhs rhs = do
  lhsBytes <- emitBytes name lhs
  rhsBytes <- emitBytes (name ++ "-primop") rhs
  unless (lhsBytes == rhsBytes)
    (failCheck (name ++ " emission differs from **## primop"))
expectDiffEmission :: String -> MstgModule -> MstgModule -> IO ()
expectDiffEmission name lhs rhs = do
  lhsBytes <- emitBytes name lhs
  rhsBytes <- emitBytes (name ++ "-primop") rhs
  unless (lhsBytes /= rhsBytes)
    (failCheck (name ++ " emission matches **## primop, swapped"))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label moduled needle = expectResult label (run moduled) needle
expectCheckedLeft :: String -> CheckedCBinding -> MstgModule -> String -> IO ()
expectCheckedLeft label binding moduled needle =
  expectResult label (runChecked binding moduled) needle
expectResult :: String -> Either String ProductionProgram -> String -> IO ()
expectResult label result needle = case result of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
mkCall :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkCall op args res entry = mkMod op args res ["double"] entry
pId, fId, dCon, dTy :: MstgIdent
pId = loc "p" 1; fId = loc "f" 5
dCon = MstgIdent (Just unitName) (Just moduleName) "d" "MkD" Nothing Nothing
dTy = MstgIdent (Just unitName) (Just moduleName) "t" "D" Nothing Nothing
-- | Heap-constructor field operand: @entry p -> case p of MkD f ->
-- case ccall f realWorld# of (# value #) -> 41@. The row reps are
-- the constructor's declared field reps; the field binder reps are
-- stated separately so a multi-rep binder (no single recorded rep)
-- can be constructed against a single-rep row.
mkFieldCall :: MstgOp -> [String] -> [String] -> MstgModule
mkFieldCall op rowReps fieldReps = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons =
      [ MstgDataCon dCon dTy 1 1 (FieldReps (map MstgRep rowReps))
      , MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple") ]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    inner = MCase (MOp op [MVarArg fId, rwArg] [MstgRep "double"] Nothing)
      (b "ds2" ["double"] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt voidCon) [b "value" ["double"] 10]
        (MLit (NumberLit "int" "41"))]
    outer = MCase (MVar pId) (b "ds" ["lifted"] 9) MPolyAlt
      [MstgAlt (MDataAlt dCon) [b "f" fieldReps 5] inner]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [b "p" ["lifted"] 1] outer
        (Just [MstgRep "int"]) Nothing)
-- | Float-lane heap-field operand (cf. 'mkFieldCall', whose
-- result lane is fixed @double@).
mkFieldCallF :: MstgOp -> [String] -> [String] -> MstgModule
mkFieldCallF op rowReps fieldReps = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons =
      [ MstgDataCon dCon dTy 1 1 (FieldReps (map MstgRep rowReps))
      , MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple") ]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    inner = MCase (MOp op [MVarArg fId, rwArg] [MstgRep "float"] Nothing)
      (b "ds2" ["float"] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt voidCon) [b "value" ["float"] 10]
        (MLit (NumberLit "int" "41"))]
    outer = MCase (MVar pId) (b "ds" ["lifted"] 9) MPolyAlt
      [MstgAlt (MDataAlt dCon) [b "f" fieldReps 5] inner]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [b "p" ["lifted"] 1] outer
        (Just [MstgRep "int"]) Nothing)
sinChecked, cosChecked, tanChecked, tgammaChecked :: CheckedCBinding
sinChecked = CheckedCBinding (replicate 64 '0') "sin" "int64->void" ["int64"]
cosChecked = CheckedCBinding (replicate 64 '0') "cos" "int64->void" ["int64"]
tanChecked = CheckedCBinding (replicate 64 '0') "tan" "int64->void" ["int64"]
tgammaChecked = CheckedCBinding (replicate 64 '0') "tgamma" "int64->void" ["int64"]
main :: IO ()
main = do
  -- (+) regression/positive: sin rides the NativeMath facade on
  -- the raw-bits lane (exactly the sinDouble# primop shape), with
  -- no Math leg -- so pure mode stays blocked in the facade.
  expectCall "sin-unsafe" (mkCall sinU goodArgs ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "sinDouble", "(J)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  expectCall "sin-safe" (mkCall sinS goodArgs ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "sinDouble", "(J)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  expectCall "sin-literal" (mkCall sinU
      [MLitArg (DoubleBits "3ff0000000000000"), rwArg] ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "sinDouble", "(J)J"]
    ["java/lang/Math"]
  -- (+) sqrt keeps the Math.sqrt double lane (sqrtDouble# shape).
  expectCall "sqrt-unsafe" (mkCall sqrtU goodArgs ["double"] dblEntry)
    ["java/lang/Math", "sqrt", "(D)D", "longBitsToDouble",
     "doubleToRawLongBits", "(D)J"]
    ["NativeMath"]
  expectCall "sqrt-literal" (mkCall sqrtU
      [MLitArg (DoubleBits "4000000000000000"), rwArg] ["double"] dblEntry)
    ["java/lang/Math", "sqrt", "(D)D"]
    ["NativeMath"]
  -- (+) recorded-double heap field operands ride the same lanes
  -- (the field binder's single rep is recorded at its case site).
  expectCall "sin-field-double" (mkFieldCall sinU ["double"] ["double"])
    ["ghcjvm/rts/NativeMath", "sinDouble", "(J)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  expectCall "sqrt-field-double" (mkFieldCall sqrtU ["double"] ["double"])
    ["java/lang/Math", "sqrt", "(D)D", "longBitsToDouble",
     "doubleToRawLongBits", "(D)J"]
    ["NativeMath"]
  -- (+) regression/positive: cos (cgrun035, unsafe) rides exactly
  -- the cosDouble# primop shape, with no Math leg.
  expectCall "cos-unsafe" (mkCall cosU goodArgs ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "cosDouble", "(J)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  expectCall "cos-literal" (mkCall cosU
      [MLitArg (DoubleBits "0000000000000000"), rwArg] ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "cosDouble", "(J)J"]
    ["java/lang/Math"]
  expectCall "cos-field-double" (mkFieldCall cosU ["double"] ["double"])
    ["ghcjvm/rts/NativeMath", "cosDouble", "(J)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  -- (+) regression/positive: num009 safe double forms ride
  -- exactly their primop shapes (cos-safe / sqrt-safe were
  -- the unobserved-safety negatives before num009; they are
  -- now valid user-requested forms, so the negatives below
  -- moved to the unobserved unsafe tan/float forms).
  expectCall "cos-safe" (mkCall cosS goodArgs ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "cosDouble", "(J)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  expectCall "sqrt-safe" (mkCall sqrtS goodArgs ["double"] dblEntry)
    ["java/lang/Math", "sqrt", "(D)D", "longBitsToDouble",
     "doubleToRawLongBits", "(D)J"]
    ["NativeMath"]
  expectCall "tan-safe" (mkCall tanS goodArgs ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "tanDouble", "(J)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  expectCall "tan-literal" (mkCall tanS
      [MLitArg (DoubleBits "3ff0000000000000"), rwArg] ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "tanDouble", "(J)J"]
    ["java/lang/Math"]
  expectCall "tan-field-double" (mkFieldCall tanS ["double"] ["double"])
    ["ghcjvm/rts/NativeMath", "tanDouble", "(J)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  -- (+) regression/positive: tgamma (cg007, unsafe "math.h
  -- tgamma") rides the raw-bits lane to NativeMath.tgammaDouble
  -- (the real bound-provider libm leg), for variables, signed-zero
  -- literals and recorded-double heap fields; no Math leg.
  expectCall "tgamma-regression-cg007"
    (mkCall tgammaU goodArgs ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "tgammaDouble", "(J)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  expectCall "tgamma-literal-poszero" (mkCall tgammaU
      [MLitArg (DoubleBits "0000000000000000"), rwArg] ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "tgammaDouble", "(J)J"]
    ["java/lang/Math"]
  expectCall "tgamma-literal-negzero" (mkCall tgammaU
      [MLitArg (DoubleBits "8000000000000000"), rwArg] ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "tgammaDouble", "(J)J"]
    ["java/lang/Math"]
  expectCall "tgamma-field-double" (mkFieldCall tgammaU ["double"] ["double"])
    ["ghcjvm/rts/NativeMath", "tgammaDouble", "(J)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  -- (+) regression/positive: num009 safe float forms ride
  -- exactly their primop shapes on the float lane (sinf was
  -- refused as an unsupported signature before this slice).
  expectCall "sinf-safe" (mkMod sinfS goodArgs ["float"] ["float"] fltEntry)
    ["ghcjvm/rts/NativeMath", "sinFloat", "(J)J"]
    ["java/lang/Math"]
  expectCall "sinf-literal" (mkMod sinfS
      [MLitArg (FloatBits "3f800000"), rwArg] ["float"] ["float"] fltEntry)
    ["ghcjvm/rts/NativeMath", "sinFloat", "(J)J"]
    ["java/lang/Math"]
  expectCall "cosf-safe" (mkMod cosfS goodArgs ["float"] ["float"] fltEntry)
    ["ghcjvm/rts/NativeMath", "cosFloat", "(J)J"]
    ["java/lang/Math"]
  expectCall "tanf-safe" (mkMod tanfS goodArgs ["float"] ["float"] fltEntry)
    ["ghcjvm/rts/NativeMath", "tanFloat", "(J)J"]
    ["java/lang/Math"]
  expectCall "tanf-literal" (mkMod tanfS
      [MLitArg (FloatBits "00000000"), rwArg] ["float"] ["float"] fltEntry)
    ["ghcjvm/rts/NativeMath", "tanFloat", "(J)J"]
    ["java/lang/Math"]
  expectCall "sqrtf-safe" (mkMod sqrtfS goodArgs ["float"] ["float"] fltEntry)
    ["java/lang/Math", "sqrt", "(D)D", "intBitsToFloat",
     "floatToRawIntBits"]
    ["NativeMath"]
  expectCall "sqrtf-literal" (mkMod sqrtfS
      [MLitArg (FloatBits "40000000"), rwArg] ["float"] ["float"] fltEntry)
    ["java/lang/Math", "sqrt", "(D)D"]
    ["NativeMath"]
  expectCall "sinf-field-float" (mkFieldCallF sinfS ["float"] ["float"])
    ["ghcjvm/rts/NativeMath", "sinFloat", "(J)J"]
    ["java/lang/Math"]
  expectPrim "primop-tan" (primMod "tanDouble#" [xArg])
    ["NativeMath", "tanDouble", "(J)J"]
  -- (+) regression/positive: pow (ReducingFfiSignature, safe)
  -- rides exactly the **## primop shape on both operands.
  expectCall "pow-safe" (mkCall powS powGoodArgs ["double"] dbl2Entry)
    ["ghcjvm/rts/NativeMath", "powerDouble", "(JJ)J"]
    ["java/lang/Math", "longBitsToDouble", "doubleToRawLongBits"]
  expectCall "pow-literals" (mkCall powS
      [MLitArg (DoubleBits "4000000000000000")
      , MLitArg (DoubleBits "3ff0000000000000"), rwArg]
      ["double"] dbl2Entry)
    ["ghcjvm/rts/NativeMath", "powerDouble", "(JJ)J"]
    ["java/lang/Math"]
  expectCall "pow-mixed" (mkCall powS
      [xArg, MLitArg (DoubleBits "4000000000000000"), rwArg]
      ["double"] dblEntry)
    ["ghcjvm/rts/NativeMath", "powerDouble", "(JJ)J"]
    ["java/lang/Math"]
  -- (+) regression/positive and (-) negative logical order: with
  -- distinct operands x (base) and y (exponent), pow(x, y) must
  -- emit exactly the **## primop on (x, y), and must not emit the
  -- primop on the swapped (y, x). Both legs fail on the reversed
  -- delegation and pass only in logical order.
  expectSameEmission "pow-order-positive"
    (mkCall powS powGoodArgs ["double"] dbl2Entry)
    (mkMod (MPrimOp "**##") [xArg, yArg] ["double"] ["double"] dbl2Entry)
  expectDiffEmission "pow-order-negative"
    (mkCall powS powGoodArgs ["double"] dbl2Entry)
    (mkMod (MPrimOp "**##") [yArg, xArg] ["double"] ["double"] dbl2Entry)
  -- (+) primop policies unchanged (pure-profile native facade
  -- for sinDouble#, direct Math for sqrtDouble#).
  expectPrim "primop-sin" (primMod "sinDouble#" [xArg])
    ["NativeMath", "sinDouble", "(J)J"]
  expectPrim "primop-sqrt" (primMod "sqrtDouble#" [xArg])
    ["java/lang/Math", "sqrt", "(D)D"]
  expectPrim "primop-cos" (primMod "cosDouble#" [xArg])
    ["NativeMath", "cosDouble", "(J)J"]
  -- (-) unobserved / aliased / malformed shapes refuse.
  expectLeft "sin-capi" (mkCall (fs "capi" "unsafe" "sin")
      goodArgs ["double"] dblEntry) ""
  expectLeft "sin-nonfunction" (mkCall
      (MForeignStatic "ccall" "unsafe" "sin" False)
      goodArgs ["double"] dblEntry) ""
  expectLeft "sine-alias" (mkCall (fs "ccall" "safe" "sine")
      goodArgs ["double"] dblEntry) ""
  expectLeft "sin-mangled" (mkCall
      (fs "ccall" "unsafe" "ghczuwrapperZC0ZCmainZCsin")
      goodArgs ["double"] dblEntry) ""
  expectLeft "sin-reps-empty" (mkCall sinU goodArgs [] dblEntry)
    "primop result reps [] do not disambiguate multi physical reps [\"double\"]"
  expectLeft "sin-reps-float"
    (mkMod sinU goodArgs ["float"] ["float"] dblEntry) "ccmath"
  expectLeft "sin-arity0" (mkCall sinU [rwArg] ["double"] dblEntry) "ccmath"
  expectLeft "sin-arity2" (mkCall sinU [xArg, xArg, rwArg]
      ["double"] dblEntry) "ccmath"
  expectLeft "sin-state" (mkCall sinU [xArg, sArg] ["double"] dblEntry)
    "missing state token"
  expectLeft "sin-swapped" (mkCall sinU [rwArg, xArg] ["double"] dblEntry)
    ""
  expectLeft "sin-floatvar" (mkCall sinU goodArgs ["double"] fltEntry)
    "operand variable rep float: want double"
  expectLeft "sin-wordvar" (mkCall sinU goodArgs ["double"] wordEntry)
    "operand variable rep word: want double"
  -- (-) regression: a multi-rep field binder against a single-rep
  -- float row has no recorded rep; it previously passed the operand
  -- check and its float bits were reinterpreted as the double
  -- argument. Unbound and NumberLit-double operands refuse too.
  expectLeft "sin-multirep-field"
    (mkFieldCall sinU ["float"] ["float", "int"])
    "operand variable rep unrecorded: want double"
  expectLeft "sqrt-multirep-field"
    (mkFieldCall sqrtU ["float"] ["float", "int"])
    "operand variable rep unrecorded: want double"
  expectLeft "sin-unrecorded-var" (mkCall sinU goodArgs ["double"] [b "other" ["double"] 1])
    "operand variable rep unrecorded: want double"
  expectLeft "sin-numberlit-double" (mkCall sinU
      [MLitArg (NumberLit "double" "1.0"), rwArg] ["double"] dblEntry)
    "not a double carrier"
  expectLeft "sin-floatlit" (mkCall sinU
      [MLitArg (FloatBits "3f800000"), rwArg] ["double"] dblEntry) "ccmath"
  expectLeft "sin-intlit" (mkCall sinU
      [MLitArg (NumberLit "int" "1"), rwArg] ["double"] dblEntry) "ccmath"
  expectLeft "sin-badhex" (mkCall sinU
      [MLitArg (DoubleBits "zz"), rwArg] ["double"] dblEntry) ""
  expectLeft "sqrt-floatvar" (mkCall sqrtU goodArgs ["double"] fltEntry)
    "ccmath"
  -- (-) cos/pow unobserved safeties and malformed shapes refuse
  -- in the shape check or, for empty reps, in the earlier case check.
  expectLeft "cos-capi" (mkCall (fs "capi" "unsafe" "cos")
      goodArgs ["double"] dblEntry) "ccmath"
  expectLeft "cos-arity0" (mkCall cosU [rwArg] ["double"] dblEntry) "ccmath"
  expectLeft "cos-arity2" (mkCall cosU [xArg, xArg, rwArg]
      ["double"] dblEntry) "ccmath"
  expectLeft "cos-state" (mkCall cosU [xArg, sArg] ["double"] dblEntry)
    "missing state token"
  expectLeft "cos-reps-empty" (mkCall cosU goodArgs [] dblEntry)
    "primop result reps [] do not disambiguate multi physical reps [\"double\"]"
  expectLeft "cos-reps-float"
    (mkMod cosU goodArgs ["float"] ["float"] dblEntry) "ccmath"
  expectLeft "cos-floatvar" (mkCall cosU goodArgs ["double"] fltEntry)
    "operand variable rep float: want double"
  expectLeft "cos-multirep-field"
    (mkFieldCall cosU ["float"] ["float", "int"])
    "operand variable rep unrecorded: want double"
  expectLeft "cos-numberlit-double" (mkCall cosU
      [MLitArg (NumberLit "double" "1.0"), rwArg] ["double"] dblEntry)
    "not a double carrier"
  -- (-) num009-family unobserved safeties (moved here from the
  -- former safe-cos/sqrt negatives) and malformed shapes refuse
  -- with the same carrier/arity/token strength as the double lane.
  expectLeft "tan-unsafe" (mkCall (fs "ccall" "unsafe" "tan")
      goodArgs ["double"] dblEntry) "ccmath"
  expectLeft "sinf-unsafe" (mkMod (fs "ccall" "unsafe" "sinf")
      goodArgs ["float"] ["float"] fltEntry) "ccmath"
  expectLeft "cosf-unsafe" (mkMod (fs "ccall" "unsafe" "cosf")
      goodArgs ["float"] ["float"] fltEntry) "ccmath"
  expectLeft "tanf-unsafe" (mkMod (fs "ccall" "unsafe" "tanf")
      goodArgs ["float"] ["float"] fltEntry) "ccmath"
  expectLeft "sqrtf-unsafe" (mkMod (fs "ccall" "unsafe" "sqrtf")
      goodArgs ["float"] ["float"] fltEntry) "ccmath"
  expectLeft "tan-capi" (mkCall (fs "capi" "safe" "tan")
      goodArgs ["double"] dblEntry) "ccmath"
  expectLeft "sinf-capi" (mkMod (fs "capi" "safe" "sinf")
      goodArgs ["float"] ["float"] fltEntry) "ccmath"
  expectLeft "tan-arity0" (mkCall tanS [rwArg] ["double"] dblEntry) "ccmath"
  expectLeft "tan-arity2" (mkCall tanS [xArg, xArg, rwArg]
      ["double"] dblEntry) "ccmath"
  expectLeft "tan-state" (mkCall tanS [xArg, sArg] ["double"] dblEntry)
    "missing state token"
  expectLeft "tan-reps-float"
    (mkMod tanS goodArgs ["float"] ["float"] fltEntry) "ccmath"
  expectLeft "tan-floatvar" (mkCall tanS goodArgs ["double"] fltEntry)
    "operand variable rep float: want double"
  expectLeft "tan-numberlit-double" (mkCall tanS
      [MLitArg (NumberLit "double" "1.0"), rwArg] ["double"] dblEntry)
    "not a double carrier"
  expectLeft "sinf-reps-double"
    (mkMod sinfS goodArgs ["double"] ["double"] fltEntry) "ccmath"
  expectLeft "sinf-arity0" (mkMod sinfS [rwArg] ["float"] ["float"] fltEntry)
    "ccmath"
  expectLeft "sinf-arity2" (mkMod sinfS [xArg, xArg, rwArg]
      ["float"] ["float"] fltEntry) "ccmath"
  expectLeft "sinf-state" (mkMod sinfS [xArg, sArg]
      ["float"] ["float"] fltEntry) "missing state token"
  expectLeft "sinf-doublevar" (mkMod sinfS goodArgs ["float"] ["float"] dblEntry)
    "operand variable rep double: want float"
  expectLeft "sinf-doublelit" (mkMod sinfS
      [MLitArg (DoubleBits "3ff0000000000000"), rwArg]
      ["float"] ["float"] fltEntry) "not a float carrier"
  expectLeft "sinf-multirep-field"
    (mkFieldCallF sinfS ["double"] ["double", "int"])
    "operand variable rep unrecorded: want float"
  expectLeft "cosf-doublevar" (mkMod cosfS goodArgs ["float"] ["float"] dblEntry)
    "operand variable rep double: want float"
  expectLeft "tanf-doublelit" (mkMod tanfS
      [MLitArg (DoubleBits "4000000000000000"), rwArg]
      ["float"] ["float"] fltEntry) "not a float carrier"
  expectLeft "sqrtf-doublevar" (mkMod sqrtfS goodArgs ["float"] ["float"] dblEntry)
    "operand variable rep double: want float"
  expectLeft "sqrtf-doublelit" (mkMod sqrtfS
      [MLitArg (DoubleBits "4000000000000000"), rwArg]
      ["float"] ["float"] fltEntry) "not a float carrier"
  expectLeft "pow-unsafe" (mkCall (fs "ccall" "unsafe" "pow")
      powGoodArgs ["double"] dbl2Entry) "ccmath"
  expectLeft "pow-capi" (mkCall (fs "capi" "safe" "pow")
      powGoodArgs ["double"] dbl2Entry) "ccmath"
  expectLeft "pow-arity1" (mkCall powS [xArg, rwArg]
      ["double"] dblEntry) "ccmath"
  expectLeft "pow-arity3" (mkCall powS [xArg, yArg, xArg, rwArg]
      ["double"] dbl2Entry) "ccmath"
  expectLeft "pow-state" (mkCall powS [xArg, yArg, sArg]
      ["double"] dbl2Entry) "missing state token"
  expectLeft "pow-swapped" (mkCall powS [xArg, rwArg, yArg]
      ["double"] dbl2Entry) ""
  expectLeft "pow-reps-empty" (mkCall powS powGoodArgs [] dbl2Entry)
    "primop result reps [] do not disambiguate multi physical reps [\"double\"]"
  expectLeft "pow-reps-float"
    (mkMod powS powGoodArgs ["float"] ["float"] dbl2Entry) "ccmath"
  expectLeft "pow-floatvar-first" (mkCall powS powGoodArgs ["double"] fltDblEntry)
    "operand variable rep float: want double"
  expectLeft "pow-floatvar-second" (mkCall powS powGoodArgs ["double"] dblFltEntry)
    "operand variable rep float: want double"
  expectLeft "pow-unrecorded-second" (mkCall powS powGoodArgs ["double"] dblEntry)
    "operand variable rep unrecorded: want double"
  expectLeft "pow-numberlit-second" (mkCall powS
      [xArg, MLitArg (NumberLit "double" "2.0"), rwArg]
      ["double"] dblEntry) "not a double carrier"
  expectLeft "pow-floatlit-second" (mkCall powS
      [xArg, MLitArg (FloatBits "40000000"), rwArg]
      ["double"] dblEntry) "ccmath"
  expectLeft "pow-badhex-first" (mkCall powS
      [MLitArg (DoubleBits "zz"), yArg, rwArg]
      ["double"] dblEntry) ""
  -- (-) tgamma: the safe twin and every malformed shape refuse
  -- with the same carrier/arity/token strength as the lane.
  expectLeft "tgamma-safe" (mkCall tgammaS goodArgs ["double"] dblEntry)
    "ccmath"
  expectLeft "tgamma-capi" (mkCall (fs "capi" "unsafe" "tgamma")
      goodArgs ["double"] dblEntry) "ccmath"
  expectLeft "tgamma-nonfunction" (mkCall
      (MForeignStatic "ccall" "unsafe" "tgamma" False)
      goodArgs ["double"] dblEntry) ""
  expectLeft "tgamma-arity0" (mkCall tgammaU [rwArg] ["double"] dblEntry)
    "ccmath"
  expectLeft "tgamma-arity2" (mkCall tgammaU [xArg, xArg, rwArg]
      ["double"] dblEntry) "ccmath"
  expectLeft "tgamma-state" (mkCall tgammaU [xArg, sArg] ["double"] dblEntry)
    "missing state token"
  expectLeft "tgamma-reps-float"
    (mkMod tgammaU goodArgs ["float"] ["float"] dblEntry) "ccmath"
  expectLeft "tgamma-reps-empty" (mkCall tgammaU goodArgs [] dblEntry)
    "primop result reps [] do not disambiguate multi physical reps [\"double\"]"
  expectLeft "tgamma-floatvar" (mkCall tgammaU goodArgs ["double"] fltEntry)
    "operand variable rep float: want double"
  expectLeft "tgamma-wordvar" (mkCall tgammaU goodArgs ["double"] wordEntry)
    "operand variable rep word: want double"
  expectLeft "tgamma-multirep-field"
    (mkFieldCall tgammaU ["float"] ["float", "int"])
    "operand variable rep unrecorded: want double"
  expectLeft "tgamma-unrecorded-var"
    (mkCall tgammaU goodArgs ["double"] [b "other" ["double"] 1])
    "operand variable rep unrecorded: want double"
  expectLeft "tgamma-numberlit-double" (mkCall tgammaU
      [MLitArg (NumberLit "double" "1.0"), rwArg] ["double"] dblEntry)
    "not a double carrier"
  expectLeft "tgamma-floatlit" (mkCall tgammaU
      [MLitArg (FloatBits "3f800000"), rwArg] ["double"] dblEntry) "ccmath"
  expectLeft "tgamma-badhex" (mkCall tgammaU
      [MLitArg (DoubleBits "zz"), rwArg] ["double"] dblEntry) ""
  -- (-) precedence: a checked-C binding naming sin keeps the
  -- checked path (which refuses the non-void double shape), and
  -- the local-export convention never reaches this family.
  expectCheckedLeft "sin-checked-C" sinChecked
    (mkCall sinU goodArgs ["double"] dblEntry) "checked C call sin"
  expectCheckedLeft "cos-checked-C" cosChecked
    (mkCall cosU goodArgs ["double"] dblEntry) "checked C call cos"
  expectCheckedLeft "tan-checked-C" tanChecked
    (mkCall tanS goodArgs ["double"] dblEntry)
    "checked C call tan is not a ccall unsafe static function"
  expectCheckedLeft "tan-checked-C-capi" tanChecked
    (mkCall (fs "capi" "unsafe" "tan") goodArgs ["double"] dblEntry)
    "checked C call tan is not a ccall unsafe static function"
  expectCheckedLeft "tgamma-checked-C" tgammaChecked
    (mkCall tgammaU goodArgs ["double"] dblEntry) "checked C call tgamma"
  expectLeft "sin-local-export" (mkCall
      (fs "ghcjvm-local-ccall" "safe" "sin")
      goodArgs ["double"] dblEntry) ""
  putStrLn "JvmProductionCcmath29Check: ok"
