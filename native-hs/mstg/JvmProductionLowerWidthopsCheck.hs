-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for narrow-width primops in 'JvmProductionLower'
-- (slot widthops, Goal 0037), through the public emitter only:
-- 'lowerProductionProgram' over a one-bind closure module whose body
-- is a single @MPrimOp@. No widened helper exports are used.
--
-- * Regression: @narrowParse@ stripped @Word@\/@Int@ with the width,
--   so @plusWord8#@ parsed to stem @plus@, matched no caller table,
--   and refused. Real spellings (@SizedFamily@) keep the kind word.
-- * Positive: inventory primops emit (Right), signed sign-extended,
--   unsigned masked, width-64 spellings included.
-- * Negative: invented cross-kind / over-width forms refuse (Left).
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLowerWidthopsCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionLink (..), ProductionProgram (..), lowerProductionProgram )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, modName :: String
unitName = "main"
modName = "WidthopsCheck"
top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just modName) "v" name Nothing Nothing
xIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)
binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing
lit1 :: MstgArg
lit1 = MLitArg (NumberLit "int" "1")
-- | Entry closure @x -> primop x 1@ (or @primop x@ for unary arity).
mkMod :: String -> Int -> MstgModule
mkMod prim arity = MstgModule
  { mstgUnit = unitName
  , mstgName = modName
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]]
  }
  where
    args = if arity == 2 then [MVarArg xIdent, lit1]
           else if arity == 1 then [MVarArg xIdent]
           else [MVarArg xIdent, lit1, lit1]
    entryBind = MstgBind (binder (top "entry") ["int"])
      (MClosure "reentrant" "dont-care" []
        [binder xIdent ["int"]]
        (MOp (MPrimOp prim) args [MstgRep "int"] Nothing)
        (Just [MstgRep "int"]) Nothing)
entryName :: String
entryName = modName ++ ".entry"
run :: String -> Int -> Either String ProductionProgram
run prim arity = case lowerProductionProgram [mkMod prim arity] entryName of
  Left why -> Left why
  Right link -> Right (plProgram link)
-- | Count @bipush 56@ (= sign-extend-by-56 for width 8) in class bytes.
countBipush56 :: ProductionProgram -> Int
countBipush56 prog = go (concatMap (BS.unpack . snd) (prodClasses prog))
  where
    go (0x10 : 56 : rest) = 1 + go rest
    go (_ : rest) = go rest
    go [] = 0
failCheck :: String -> IO ()
failCheck msg = do
  hPutStrLn stderr ("FAIL: " ++ msg)
  exitFailure
expectRight :: String -> Int -> IO ()
expectRight prim arity = case run prim arity of
  Right _ -> pure ()
  Left why -> failCheck (prim ++ " refused: " ++ why)
expectLeft :: String -> Int -> String -> IO ()
expectLeft prim arity needle = case run prim arity of
  Right _ -> failCheck (prim ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (prim ++ " refusal lacks '" ++ needle ++ "': " ++ why))
-- | Signed width-8 canonicalisation sign-extends (bipush-56 shifts);
-- unsigned masks and must not.
expectSignedExtends :: String -> String -> Int -> IO ()
expectSignedExtends signed unsigned arity =
  case (run signed arity, run unsigned arity) of
    (Right s, Right u) -> unless (countBipush56 u < countBipush56 s)
      (failCheck (signed ++ " must sign-extend where " ++ unsigned ++ " masks"))
    (Left why, _) -> failCheck (signed ++ " refused: " ++ why)
    (_, Left why) -> failCheck (unsigned ++ " refused: " ++ why)
main :: IO ()
main = do
  -- (R/+) exact narrow inventory spellings emit: word lanes masked,
  -- signed lanes sign-extended, at every width.
  mapM_ (\p -> expectRight p 2)
    [ "plusWord8#", "plusWord16#", "plusWord32#", "subWord8#", "timesWord32#"
    , "quotWord8#", "remWord16#", "andWord8#", "orWord32#", "xorWord16#"
    , "plusInt8#", "subInt16#", "timesInt32#", "quotInt8#", "remInt32#"
    , "andInt8#", "orInt16#", "xorInt32#"
    , "ltWord8#", "geWord16#", "eqInt32#"
    , "uncheckedShiftLWord8#", "uncheckedShiftRLWord32#"
    , "uncheckedShiftLInt16#", "uncheckedShiftRLInt8#"
    , "uncheckedShiftRAInt32#" ]
  mapM_ (\p -> expectRight p 1)
    [ "notWord8#", "notInt16#", "negateInt8#", "negateInt32#"
    , "wordToWord8#", "intToInt16#", "narrow8Word#", "narrow32Int#"
    , "word8ToInt#", "int32ToWord32#", "word16ToInt16#", "int8ToWord8#"
    , "word8ToWord16#", "word64ToInt#", "int8ToInt#"
    , "popCnt8#", "clz32#", "ctz16#", "byteSwap16#", "bitReverse8#" ]
  -- (+) width-64 boundary spellings live outside the narrow tier but
  -- must not be stolen or refused by it.
  expectRight "plusWord64#" 2
  expectRight "popCnt64#" 1
  expectRight "byteSwap64#" 1
  -- (R) signed lanes sign-extend, unsigned lanes mask, in emitted bytes.
  expectSignedExtends "plusInt8#" "plusWord8#" 2
  expectSignedExtends "notInt8#" "notWord8#" 1
  expectSignedExtends "uncheckedShiftLInt8#" "uncheckedShiftLWord8#" 2
  -- (R) RLInt8 masks its operand before the logical shift while
  -- RAInt8 sign-extends operand and result (SizedFamily shapes).
  case (run "uncheckedShiftRLInt8#" 2, run "uncheckedShiftRAInt8#" 2) of
    (Right rl, Right ra) -> unless (countBipush56 rl < countBipush56 ra)
      (failCheck "RLInt8 must mask operand, not sign-extend (bipush56 count)")
    (Left why, _) -> failCheck ("RLInt8 refused: " ++ why)
    (_, Left why) -> failCheck ("RAInt8 refused: " ++ why)
  -- (-) spellings with no GHC primop fail closed, never approximated.
  mapM_ (\p -> expectLeft p 2 "unsupported primop")
    [ "negateWord8#", "uncheckedShiftRAWord8#", "uncheckedShiftRAWord32#"
    , "plusIntWord8#", "ltWordInt8#", "plusWord128#", "plusWord8" ]
  expectLeft "negateWord8#" 1 "unsupported primop"
  expectLeft "byteSwap8#" 1 "unsupported primop"
  expectLeft "popCnt128#" 1 "unsupported primop"
  expectLeft "quotWord8x#" 2 "unsupported primop"
  -- (-) wrong physical arity refuses instead of emitting corrupt stack.
  expectLeft "plusWord8#" 1 "primop arity"
  expectLeft "plusInt32#" 3 "primop arity"
  expectLeft "notWord8#" 2 "primop arity"
  expectLeft "wordToWord8#" 2 "primop arity"
  expectLeft "uncheckedShiftLWord8#" 1 "primop arity"
  putStrLn "JvmProductionLowerWidthopsCheck: ok"
