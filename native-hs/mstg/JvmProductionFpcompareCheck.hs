-- | Focused triad for JVM raw FP comparisons in 'JvmProductionLower'
-- (slot fpcompare, Goal 0037), through the public emitter only:
-- 'lowerProductionArchive' over a one-bind closure whose body is a
-- single @MPrimOp@. No helper exports are used.
-- Regression: @eqFloat#@\/@ltFloat#@\/@==##@\/@<##@ (and kin) refused as
-- unsupported: this tier had no @fcmp*@\/@dcmp*@ opcode.
-- Positive: twelve spellings emit with the exact @fcmpg@\/@fcmpl@\/
-- @dcmpg@\/@dcmpl@ byte (@*g@ exactly for @<@\/@<=@, @*l@ otherwise,
-- mirroring @EmitterSupport.floatCompare@\/@doubleCompare@) and the
-- bit-cast helper name; literal operands (signed zeros, NaN) emit.
-- Negative: invented spellings, malformed arity\/reps, wrong-width
-- literals and non-canonical hex stay refused.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionFpcompareCheck.hs
module Main (main) where
import Control.Monad (unless)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, modName :: String
unitName = "main"; modName = "FpcompareCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just modName) "v" n Nothing Nothing
xIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)
binder :: MstgIdent -> String -> MstgBinder
binder i r = MstgBinder i [MstgRep r] Nothing
mkMod :: String -> String -> String -> [MstgArg] -> MstgModule
mkMod prim rep resultRep args = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (binder (top "entry") resultRep)
      (MClosure "reentrant" "dont-care" [] [binder xIdent rep]
        (MOp (MPrimOp prim) args [MstgRep resultRep] Nothing)
        (Just [MstgRep resultRep]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = do
  (classes, _) <- lowerProductionArchive [m]
  pure (ProductionProgram modName classes)
classBytes :: ProductionProgram -> [Int]
classBytes p = concatMap (map fromIntegral . BS.unpack . snd) (prodClasses p)
hasBytes :: [Int] -> [Int] -> Bool
hasBytes needle hay = any (needle `isPrefixOf`) (tails hay)
  where
    isPrefixOf [] _ = True
    isPrefixOf (n : ns) (h : hs) = n == h && isPrefixOf ns hs
    isPrefixOf _ [] = False
    tails [] = [[]]; tails xs@(_ : r) = xs : tails r
textBytes :: String -> [Int]
textBytes = map fromEnum
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
var2 :: [MstgArg]
var2 = replicate 2 (MVarArg xIdent)
expectOp :: String -> String -> Int -> String -> IO ()
expectOp prim rep opcode helper = case run (mkMod prim rep "int" var2) of
  Right prog -> do
    unless (hasBytes [opcode] (classBytes prog))
      (failCheck (prim ++ " emitted without opcode " ++ show opcode))
    unless (hasBytes (textBytes helper) (classBytes prog))
      (failCheck (prim ++ " emitted without helper " ++ helper))
  Left why -> failCheck (prim ++ " refused: " ++ why)
expectRight :: String -> MstgModule -> IO ()
expectRight label m = case run m of
  Right _ -> pure (); Left why -> failCheck (label ++ " refused: " ++ why)
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted"); Left _ -> pure ()
main :: IO ()
main = do
  mapM_ (\(p, r, o, h) -> expectOp p r o h)
    [ ("eqFloat#", "float", 0x95, "intBitsToFloat")
    , ("neFloat#", "float", 0x95, "intBitsToFloat")
    , ("ltFloat#", "float", 0x96, "intBitsToFloat")
    , ("leFloat#", "float", 0x96, "intBitsToFloat")
    , ("gtFloat#", "float", 0x95, "intBitsToFloat")
    , ("geFloat#", "float", 0x95, "intBitsToFloat")
    , ("==##", "double", 0x97, "longBitsToDouble")
    , ("/=##", "double", 0x97, "longBitsToDouble")
    , ("<##", "double", 0x98, "longBitsToDouble")
    , ("<=##", "double", 0x98, "longBitsToDouble")
    , (">##", "double", 0x97, "longBitsToDouble")
    , (">=##", "double", 0x97, "longBitsToDouble") ]
  -- Regression for the extracted shared operand lane (@fadd@).
  expectRight "plusFloat# still emits"
    (mkMod "plusFloat#" "float" "float" var2)
  expectRight "eqFloat# -0.0 literal"
    (mkMod "eqFloat#" "float" "int"
      [MVarArg xIdent, MLitArg (FloatBits "80000000")])
  expectRight "ltFloat# NaN literal"
    (mkMod "ltFloat#" "float" "int"
      [MVarArg xIdent, MLitArg (FloatBits "7fc00000")])
  expectRight "==## 1.0d literal"
    (mkMod "==##" "double" "int"
      [MVarArg xIdent, MLitArg (DoubleBits "3ff0000000000000")])
  expectRight "/=## NaN literal"
    (mkMod "/=##" "double" "int"
      [MVarArg xIdent, MLitArg (DoubleBits "7ff8000000000000")])
  mapM_ (\(p, r) -> expectLeft p (mkMod p r "int" var2))
    [ ("eqDouble#", "double"), ("ltDouble#", "double")
    , ("eqFloat64#", "float"), ("<Float#", "float") ]
  expectLeft "ltFloat# arity 1"
    (mkMod "ltFloat#" "float" "int" [MVarArg xIdent])
  expectLeft "<## arity 3"
    (mkMod "<##" "double" "int" (replicate 3 (MVarArg xIdent)))
  expectLeft "eqFloat# float result"
    (mkMod "eqFloat#" "float" "float" var2)
  expectLeft "==## word result"
    (mkMod "==##" "double" "word" var2)
  expectLeft "eqFloat# DoubleBits"
    (mkMod "eqFloat#" "float" "int"
      [MVarArg xIdent, MLitArg (DoubleBits "3ff0000000000000")])
  expectLeft "==## FloatBits"
    (mkMod "==##" "double" "int"
      [MVarArg xIdent, MLitArg (FloatBits "3f800000")])
  expectLeft "ltFloat# uppercase bits"
    (mkMod "ltFloat#" "float" "int"
      [MVarArg xIdent, MLitArg (FloatBits "7FC00000")])
  expectLeft "<## short bits"
    (mkMod "<##" "double" "int"
      [MVarArg xIdent, MLitArg (DoubleBits "3ff000000000000")])
  putStrLn "JvmProductionFpcompareCheck: ok"
