-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for closure-tier primops in 'JvmProductionLower'
-- (slot primreview, Goal 0037), through the public emitter only:
-- 'lowerProductionProgram' over a one-bind closure module whose body
-- is a single @MPrimOp@. No widened helper exports are used.
--
-- * Regression: @uncheckedShiftRLInt8#@ sign-extended its value
--   operand (Java @SizedFamily@ masks first: the logical shift sees
--   the low-width pattern), @byteSwap8#@ and cross-kind spellings
--   (@plusIntWord8#@, @ltWordInt8#@) were admitted, and non-comparison
--   primops had no arity guard (corrupt stack instead of refusal).
-- * Positive: exact inventory primops emit (Right).
-- * Negative: the invented / over-arity forms above refuse (Left).
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLowerPrimreviewCheck.hs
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
modName = "PrimreviewCheck"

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

main :: IO ()
main = do
  -- (+) exact inventory primops through the public emitter.
  mapM_ (\p -> expectRight p 2)
    [ "plusWord8#", "quotWord8#", "remInt32#", "minusWord#"
    , "ltWord32#", "leWord8#", "uncheckedShiftRLWord16#"
    , "uncheckedShiftRAInt32#" ]
  mapM_ (\p -> expectRight p 1)
    [ "notWord8#", "negateInt8#", "word32ToWord#", "intToInt8#"
    , "clz16#", "ctz8#", "byteSwap32#", "popCnt8#" ]
  -- (R) RLInt8 masks its operand (0 bipush-56) while RAInt8
  -- sign-extends both operands (2 extra bipush-56), result included.
  case (run "uncheckedShiftRLInt8#" 2, run "uncheckedShiftRAInt8#" 2) of
    (Right rl, Right ra) -> unless (countBipush56 rl < countBipush56 ra)
      (failCheck "RLInt8 must mask operand, not sign-extend (bipush56 count)")
    (Left why, _) -> failCheck ("RLInt8 refused: " ++ why)
    (_, Left why) -> failCheck ("RAInt8 refused: " ++ why)
  expectRight "uncheckedShiftRLInt8#" 2
  -- (-) invented spellings fail closed through the public emitter.
  expectLeft "byteSwap8#" 1 "unsupported primop"
  expectLeft "plusIntWord8#" 2 "unsupported primop"
  expectLeft "ltWordInt8#" 2 "unsupported primop"
  expectLeft "uncheckedShiftRAIntWord8#" 2 "unsupported primop"
  expectLeft "negateWord8#" 1 "unsupported primop"
  expectLeft "quotWord8x#" 2 "unsupported primop"
  -- (-) wrong physical arity refuses instead of emitting corrupt stack.
  expectLeft "plusWord8#" 1 "primop arity"
  expectLeft "plusWord8#" 3 "primop arity"
  expectLeft "notWord8#" 2 "primop arity"
  expectLeft "ltWord32#" 1 "primop arity"
  expectLeft "word32ToWord#" 2 "primop arity"
  putStrLn "JvmProductionLowerPrimreviewCheck: ok"
