-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for 64-bit Int primops in 'JvmProductionLower'
-- (slot integer64, Goal 0037), through the public emitter only:
-- 'lowerProductionArchive' over a one-bind closure module whose body
-- is a single @MPrimOp@. No widened helper exports are used.
--
-- * Regression: @plusInt64#@\/@subInt64#@\/@timesInt64#@,
--   @quotInt64#@\/@remInt64#@ and the @uncheckedIShift*64#@ spellings
--   matched no kernel\/narrow table ('primopArity' is 'Nothing' for
--   them) and refused as unsupported primops.
-- * Positive: all eight inventory spellings emit (Right) with their
--   exact long-lane opcode (@ladd@\/@lsub@\/@lmul@\/@ldiv@\/@lrem@;
--   shifts as @l2i@ + @lshl@\/@lshr@\/@lushr@), mirroring
--   @Primops.sizedSpecs@ (64-bit signed) and @SizedFamily@; the
--   unary @negateInt64#@ (separate extra-word family) emits its
--   raw @lneg@ at width 64, mirroring @SizedFamily@'s
--   @narrowed(lneg, 64, signed)@ identity at 64 bits.
-- * Negative: wrong arity, a non-@int64@ declared result, a
--   reference-lane operand, and the out-of-family spelling
--   (@quotRemInt64#@ exists below 64 bits only) all refuse (Left),
--   never a zero fallback; malformed @negateInt64#@ twins refuse
--   with the extra-word diagnostic.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLowerInteger64Check.hs
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import Data.Word (Word8)
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, modName :: String
unitName = "main"
modName = "Integer64Check"
top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just modName) "v" name Nothing Nothing
xIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)
binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing
-- | Entry closure @x -> primop x 1@ over @int64@ reps; the shift count
-- is an @Int#@ literal, the arithmetic second operand an @int64@ one.
mkMod :: String -> Int -> [String] -> String -> MstgModule
mkMod prim arity decl xRep = MstgModule
  { mstgUnit = unitName
  , mstgName = modName
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]]
  }
  where
    lit
      | "Shift" `isInfixOf` prim = MLitArg (NumberLit "int" "1")
      | otherwise = MLitArg (NumberLit "int64" "1")
    args = case arity of
      1 -> [MVarArg xIdent]
      2 -> [MVarArg xIdent, lit]
      _ -> [MVarArg xIdent, lit, lit]
    entryBind = MstgBind (binder (top "entry") ["int64"])
      (MClosure "reentrant" "dont-care" []
        [binder xIdent [xRep]]
        (MOp (MPrimOp prim) args (map MstgRep decl) Nothing)
        (Just [MstgRep "int64"]) Nothing)
run :: String -> Int -> [String] -> String -> Either String ProductionProgram
run prim arity decl xRep = case lowerProductionArchive
    [mkMod prim arity decl xRep] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram modName classes)
runI64 :: String -> Int -> Either String ProductionProgram
runI64 prim arity = run prim arity ["int64"] "int64"
classBytes :: ProductionProgram -> [Word8]
classBytes prog = concatMap (BS.unpack . snd) (prodClasses prog)
hasSeq :: [Word8] -> [Word8] -> Bool
hasSeq seq = isInfixOf seq
failCheck :: String -> IO ()
failCheck msg = do
  hPutStrLn stderr ("FAIL: " ++ msg)
  exitFailure
expectOp :: String -> [Word8] -> IO ()
expectOp prim opBytes = case runI64 prim 2 of
  Right prog -> unless (hasSeq opBytes (classBytes prog))
    (failCheck (prim ++ " emitted without opcode sequence "
      ++ show opBytes))
  Left why -> failCheck (prim ++ " refused: " ++ why)
expectOp1 :: String -> [Word8] -> IO ()
expectOp1 prim opBytes = case runI64 prim 1 of
  Right prog -> unless (hasSeq opBytes (classBytes prog))
    (failCheck (prim ++ " emitted without opcode sequence "
      ++ show opBytes))
  Left why -> failCheck (prim ++ " refused: " ++ why)
expectLeft :: String -> Int -> [String] -> String -> String -> IO ()
expectLeft prim arity decl xRep needle = case run prim arity decl xRep of
  Right _ -> failCheck (prim ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (prim ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (R/+) the eight corroborated spellings emit their exact opcodes:
  -- ladd 61, lsub 65, lmul 69, ldiv 6d, lrem 71;
  -- shifts are l2i(88) then lshl(79)\/lshr(7b)\/lushr(7d).
  expectOp "plusInt64#" [0x61]
  expectOp "subInt64#" [0x65]
  expectOp "timesInt64#" [0x69]
  expectOp "quotInt64#" [0x6d]
  expectOp "remInt64#" [0x71]
  expectOp "uncheckedIShiftL64#" [0x88, 0x79]
  expectOp "uncheckedIShiftRA64#" [0x88, 0x7b]
  expectOp "uncheckedIShiftRL64#" [0x88, 0x7d]
  -- (R/+) unary negateInt64# emits its raw lneg (75): regression
  -- for its former unsupported-primop refusal, positive here.
  expectOp1 "negateInt64#" [0x75]
  -- (-) malformed in-family shapes refuse with the int64 diagnostic.
  expectLeft "plusInt64#" 1 ["int64"] "int64" "int64 primop arity"
  expectLeft "quotInt64#" 3 ["int64"] "int64" "int64 primop arity"
  expectLeft "uncheckedIShiftL64#" 1 ["int64"] "int64" "int64 primop arity"
  expectLeft "plusInt64#" 2 ["int"] "int64" "non-int64 result"
  expectLeft "timesInt64#" 2 ["word64"] "int64" "non-int64 result"
  expectLeft "plusInt64#" 2 ["int64"] "lifted"
    "word argument is a reference"
  -- (-) malformed negateInt64# twins refuse with the extra-word
  -- diagnostic: binary arity, a non-int64 result, a word64 result,
  -- and a reference-lane operand.
  expectLeft "negateInt64#" 2 ["int64"] "int64" "extra word primop arity"
  expectLeft "negateInt64#" 1 ["int"] "int64" "non-int64 result"
  expectLeft "negateInt64#" 1 ["word64"] "int64" "non-int64 result"
  expectLeft "negateInt64#" 1 ["int64"] "lifted"
    "word argument is a reference"
  -- (-) out-of-family spellings stay fail-closed, never approximated.
  expectLeft "quotRemInt64#" 2 ["int64"] "int64" "unsupported primop"
  putStrLn "JvmProductionLowerInteger64Check: ok"
