-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for @decodeDouble_2Int#@ (slot decode54, Goal
--   0037), through the public emitter only
--   ('lowerProductionArchive'):
--
-- * Regression: the pinned @GHC.Internal.PrimopWrappers@ row
--   (@Double# -> (# Int#, Word#, Word#, Int# #)@, sign\/man_high\/
--   man_low\/exp) refused as an unsupported primop.
-- * Positive: tail and multi-scrutinee wrapper shapes emit the
--   exact production RTS decode calls
--   (@RealFastOps.decodeDoubleMantissa@ \/
--   @decodeDoubleExponent@, @(J)J@), including over a
--   @DoubleBits@ literal operand.
-- * Negative: wrong result reps (the @decodeDouble_Int64#@
--   sibling shape, reordered lanes), wrong arity, a
--   float\/int-lane operand, a @FloatBits@ operand and malformed
--   @DoubleBits@ literals refuse fail-closed.
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "Decode54Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
a1Id :: MstgIdent
a1Id = loc "a1" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
mkMod :: MstgExpr -> [String] -> [MstgBinder] -> MstgModule
mkMod body res entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep res)) Nothing)
tailMod :: [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
tailMod args reps entryArgs =
  mkMod (MOp (MPrimOp "decodeDouble_2Int#") args (map MstgRep reps) Nothing)
    reps entryArgs
seqMod :: [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
seqMod args reps entryArgs = mkMod body ["int"] entryArgs
  where
    scrut = MOp (MPrimOp "decodeDouble_2Int#") args (map MstgRep reps) Nothing
    unit = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
    fields = [b "item" [r] ix | (ix, r) <- zip [10..] reps]
    body = MCase scrut (b "s2" ["void"] 9) (MMultiAlt (fromIntegral (length reps)))
      [MstgAlt (MDataAlt unit) fields (MLit (NumberLit "int" "7"))]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> [String] -> Either String ProductionProgram -> IO ()
expectCall label needles res = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
doubleArgs, floatArgs, intArgs :: [MstgBinder]
doubleArgs = [b "a1" ["double"] 1]
floatArgs = [b "a1" ["float"] 1]
intArgs = [b "a1" ["int"] 1]
goodReps :: [String]
goodReps = ["int", "word", "word", "int"]
decodeCall :: [String]
decodeCall = ["ghcjvm/rts/RealFastOps", "decodeDoubleMantissa"
  , "decodeDoubleExponent", "(J)J"]
main :: IO ()
main = do
  -- (R)+(+) regression shapes: PrimopWrappers tail and multi rows.
  expectCall "decode-tail" decodeCall
    (runMod (tailMod [MVarArg a1Id] goodReps doubleArgs))
  expectCall "decode-multi" decodeCall
    (runMod (seqMod [MVarArg a1Id] goodReps doubleArgs))
  -- (+) DoubleBits literal operand (raw binary64 bits of 1.0).
  expectCall "decode-lit" decodeCall
    (runMod (tailMod [MLitArg (DoubleBits "3ff0000000000000")]
      goodReps doubleArgs))
  -- (-) wrong result reps fail closed (sibling and reordered).
  expectLeft "decode-int64reps" (runMod (tailMod [MVarArg a1Id]
    ["int64", "int"] doubleArgs)) "declares result reps"
  expectLeft "decode-reordered" (runMod (seqMod [MVarArg a1Id]
    ["word", "word", "int", "int"] doubleArgs)) "declares result reps"
  expectLeft "decode-threelanes" (runMod (tailMod [MVarArg a1Id]
    ["int", "word", "int"] doubleArgs)) "declares result reps"
  -- (-) wrong arity fails closed.
  expectLeft "decode-arity0" (runMod (tailMod [] goodReps doubleArgs))
    "arity: want 1"
  expectLeft "decode-arity2" (runMod (seqMod [MVarArg a1Id, MVarArg a1Id]
    goodReps doubleArgs)) "arity: want 1"
  -- (-) wrong operand lane fails closed.
  expectLeft "decode-floatoperand" (runMod (tailMod [MVarArg a1Id]
    goodReps floatArgs)) "incompatible operand"
  expectLeft "decode-intoperand" (runMod (seqMod [MVarArg a1Id]
    goodReps intArgs)) "incompatible operand"
  -- (-) wrong or malformed literal operands fail closed.
  expectLeft "decode-floatbits" (runMod (tailMod
    [MLitArg (FloatBits "3f800000")] goodReps doubleArgs))
    "FloatBits operand in double family"
  expectLeft "decode-upperbits" (runMod (tailMod
    [MLitArg (DoubleBits "3FF0000000000000")] goodReps doubleArgs))
    "bad DoubleBits literal"
  expectLeft "decode-shortbits" (runMod (seqMod
    [MLitArg (DoubleBits "3ff0")] goodReps doubleArgs))
    "bad DoubleBits literal"
  putStrLn "JvmProductionDecode54Check: ok"
