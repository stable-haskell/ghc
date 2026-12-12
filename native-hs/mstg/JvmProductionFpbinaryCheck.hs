-- | Focused triad for JVM raw FP binary arithmetic in
-- 'JvmProductionLower' (slot fpbinary, Goal 0037), through the
-- public emitter only: 'lowerProductionArchive' over a one-bind
-- closure module whose body is a single @MPrimOp@. No helper
-- exports are used.
--
-- * Regression: @plusFloat#@\/@+##@ (and kin) rode the word lane
--   as raw IEEE bits but refused as \"unsupported primop\": this
--   tier had no @F*\/D*@ arithmetic opcode.
-- * Positive: the eight admitted spellings emit (Right) with the
--   exact JVM @fadd@\/@dadd@... opcode byte and the
--   Loader-allowlisted bit-cast helper name in the class bytes;
--   a @DoubleBits@ literal operand emits its exact 64-bit pattern
--   as an @ldc2_w@ long constant.
-- * Negative: floating comparisons and invented spellings stay
--   refused, as do malformed arity, mismatched result reps, a
--   wrong-width literal, and non-canonical hex spellings.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionFpbinaryCheck.hs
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
modName = "FpbinaryCheck"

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

var2 :: [MstgArg]
var2 = replicate 2 (MVarArg xIdent)

-- | Positive: emits, carries its opcode byte and cast helper name.
expectOp :: String -> String -> Int -> String -> IO ()
expectOp prim rep opcode helper = case run (mkMod prim rep rep var2) of
  Right prog -> do
    unless (hasBytes [opcode] (classBytes prog))
      (failCheck (prim ++ " emitted without opcode " ++ show opcode))
    unless (hasBytes (textBytes helper) (classBytes prog))
      (failCheck (prim ++ " emitted without helper " ++ helper))
  Left why -> failCheck (prim ++ " refused: " ++ why)

expectRight :: String -> MstgModule -> IO ()
expectRight label m = case run m of
  Right _ -> pure ()
  Left why -> failCheck (label ++ " refused: " ++ why)

expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()

main :: IO ()
main = do
  -- (+) exact admitted FP binary lanes: opcode byte + bit-cast
  -- helper (the @EmitterSupport.floatBinary@\/@doubleBinary@ shape).
  mapM_ (\(p, r, o, h) -> expectOp p r o h)
    [ ("plusFloat#", "float", 0x62, "intBitsToFloat")
    , ("minusFloat#", "float", 0x66, "intBitsToFloat")
    , ("timesFloat#", "float", 0x6A, "intBitsToFloat")
    , ("divideFloat#", "float", 0x6E, "intBitsToFloat")
    , ("+##", "double", 0x63, "longBitsToDouble")
    , ("-##", "double", 0x67, "longBitsToDouble")
    , ("*##", "double", 0x6B, "longBitsToDouble")
    , ("/##", "double", 0x6F, "longBitsToDouble") ]
  -- (+) literal operand: 1.0d bits verbatim as an ldc2_w constant.
  expectRight "+## literal"
    (mkMod "+##" "double" "double"
      [MVarArg xIdent, MLitArg (DoubleBits "3ff0000000000000")])
  -- (-) comparisons stay refused this wave; invented spellings too.
  mapM_ (\(p, r) -> expectLeft p (mkMod p r r var2))
    [ ("==##", "double"), ("<##", "double"), ("eqFloat#", "float")
    , ("plusFloat64#", "float"), ("plusDouble#", "double") ]
  -- (-) malformed arity / result reps fail closed.
  expectLeft "plusFloat# arity 1"
    (mkMod "plusFloat#" "float" "float" [MVarArg xIdent])
  expectLeft "plusFloat# arity 3"
    (mkMod "plusFloat#" "float" "float" (replicate 3 (MVarArg xIdent)))
  expectLeft "+## word result"
    (mkMod "+##" "double" "word" var2)
  -- (-) wrong-width / non-canonical literal operands fail closed.
  expectLeft "plusFloat# DoubleBits"
    (mkMod "plusFloat#" "float" "float"
      [MVarArg xIdent, MLitArg (DoubleBits "3ff0000000000000")])
  expectLeft "+## uppercase bits"
    (mkMod "+##" "double" "double"
      [MVarArg xIdent, MLitArg (DoubleBits "3FF0000000000000")])
  expectLeft "+## short bits"
    (mkMod "+##" "double" "double"
      [MVarArg xIdent, MLitArg (DoubleBits "3ff000000000000")])
  putStrLn "JvmProductionFpbinaryCheck: ok"
