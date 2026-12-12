-- | Focused triad for FP math primops in 'JvmProductionLower'
-- (slot fptrans, Goal 0037), through the public emitter only:
-- 'lowerProductionArchive' over a one-bind closure module whose
-- body is a single @MPrimOp@. No helper exports are used.
--
-- * Regression: @logFloat#@\\/@logDouble#@, @exp*@, trig,
--   hyperbolics, @power*@, @sqrt*@ and @word2*@ refused as
--   "unsupported primop" in the pinned corpus (probe16).
-- * Positive: admitted spellings emit (Right) carrying the
--   allowlisted @NativeMath@ wrapper (preferred), @Math.sqrt@,
--   and the bit-cast helpers for word2*.
-- * Negative: invented spellings, malformed arity, mismatched
--   reps, and wrong-width/non-canonical literals stay refused.
-- Standalone (after the integrator wires 'lowerFpMath'):
-- ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionFptransCheck.hs
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"
modName = "FptransCheck"

top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just modName) "v" name Nothing Nothing

xIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)

binder :: MstgIdent -> String -> MstgBinder
binder ident rep = MstgBinder ident [MstgRep rep] Nothing

-- | Entry closure @x -> primop args@, result rep overridable.
mkMod :: String -> String -> String -> [MstgArg] -> MstgModule
mkMod prim rep resultRep args = MstgModule
  { mstgUnit = unitName
  , mstgName = modName
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]]
  }
  where
    entryBind = MstgBind (binder (top "entry") resultRep)
      (MClosure "reentrant" "dont-care" []
        [binder xIdent rep]
        (MOp (MPrimOp prim) args [MstgRep resultRep] Nothing)
        (Just [MstgRep resultRep]) Nothing)

run :: MstgModule -> Either String ProductionProgram
run m = do
  (classes, _) <- lowerProductionArchive [m]
  pure (ProductionProgram modName classes)

classBytes :: ProductionProgram -> [Int]
classBytes prog =
  concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)

hasBytes :: [Int] -> [Int] -> Bool
hasBytes needle haystack = any (needle `isPrefixOf`) (tails haystack)
  where
    isPrefixOf [] _ = True
    isPrefixOf (n : ns) (h : hs) = n == h && isPrefixOf ns hs
    isPrefixOf _ [] = False
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

textBytes :: String -> [Int]
textBytes = map fromEnum

failCheck :: String -> IO ()
failCheck msg = do
  hPutStrLn stderr ("FAIL: " ++ msg)
  exitFailure

var1 :: [MstgArg]
var1 = [MVarArg xIdent]
-- | Positive: emits, carries every needle text in the class bytes.
expectWords :: String -> MstgModule -> [String] -> IO ()
expectWords label m needles = case run m of
  Right prog -> mapM_ check needles
    where
      check needle = unless (hasBytes (textBytes needle) (classBytes prog))
        (failCheck (label ++ " emitted without " ++ needle))
  Left why -> failCheck (label ++ " refused: " ++ why)

expectRight :: String -> MstgModule -> IO ()
expectRight label m = expectWords label m []
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) NativeMath-wrapped unary lanes (Rts wrapper preferred).
  mapM_ (\(p, r, w) -> expectWords p (mkMod p r r var1) ["NativeMath", w])
    [ ("logFloat#", "float", "logFloat"), ("logDouble#", "double", "logDouble")
    , ("expFloat#", "float", "expFloat"), ("expDouble#", "double", "expDouble")
    , ("sinFloat#", "float", "sinFloat"), ("cosDouble#", "double", "cosDouble")
    , ("tanDouble#", "double", "tanDouble"), ("asinFloat#", "float", "asinFloat")
    , ("acoshDouble#", "double", "acoshDouble"), ("atanhFloat#", "float", "atanhFloat")
    , ("expm1Double#", "double", "expm1Double"), ("log1pFloat#", "float", "log1pFloat") ]
  -- (+) Powers: two operands to the (JJ)J NativeMath wrapper.
  mapM_ (\(p, r, w) -> expectWords p (mkMod p r r (var1 ++ var1))
              ["NativeMath", w])
    [ ("powerFloat#", "float", "powerFloat")
    , ("**##", "double", "powerDouble") ]
  -- (+) Sqrt: no NativeMath wrapper, direct Math.sqrt lane.
  mapM_ (\(p, r, h) -> expectWords p (mkMod p r r var1) ["sqrt", h])
    [ ("sqrtFloat#", "float", "intBitsToFloat")
    , ("sqrtDouble#", "double", "longBitsToDouble") ]
  -- (+) Unsigned word conversions (exact canonical leg).
  mapM_ (\(p, rr, h) -> expectWords p (mkMod p "word" rr var1) [h])
    [ ("word2Float#", "float", "floatToRawIntBits")
    , ("word2Double#", "double", "doubleToRawLongBits") ]
  -- (+) Literal FP operand through the shared bits helper.
  expectRight "logFloat# literal"
    (mkMod "logFloat#" "float" "float"
      [MLitArg (FloatBits "3f800000")])
  -- (-) Invented / outside-family spellings stay refused.
  mapM_ (\(p, r) -> expectLeft p (mkMod p r r var1))
    [ ("atan2Double#", "double"), ("logeFloat#", "float")
    , ("logFloat64#", "float") ]
  -- (-) Malformed arity / result reps fail closed.
  expectLeft "logFloat# arity 0"
    (mkMod "logFloat#" "float" "float" [])
  expectLeft "logFloat# arity 2"
    (mkMod "logFloat#" "float" "float" (var1 ++ var1))
  expectLeft "powerFloat# arity 1"
    (mkMod "powerFloat#" "float" "float" var1)
  expectLeft "logDouble# float result"
    (mkMod "logDouble#" "double" "float" var1)
  expectLeft "word2Double# arity 2"
    (mkMod "word2Double#" "word" "double" (var1 ++ var1))
  -- (-) Wrong-width / non-canonical literal operands fail closed.
  expectLeft "logFloat# DoubleBits"
    (mkMod "logFloat#" "float" "float" [MLitArg (DoubleBits "3ff0000000000000")])
  expectLeft "logDouble# uppercase bits"
    (mkMod "logDouble#" "double" "double" [MLitArg (DoubleBits "3FF0000000000000")])
  expectLeft "sqrtFloat# short bits"
    (mkMod "sqrtFloat#" "float" "float" [MLitArg (FloatBits "3f80000")])
  putStrLn "JvmProductionFptransCheck: ok"
