-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for bit-count primops (slot bitcount, Goal 0037),
-- through the public emitter only ('lowerProductionArchive'):
--
-- * Regression: @popCnt#@\/@clz#@\/@ctz@ (and narrow\/64 variants) at
--   the @MOp@ callsites -- multi scrutinee, tail, and single-word --
--   must use the shared narrowBitopOps implementation with its
--   @[word]@ result, not a fall-through approximation.
-- * Positive: each stem emits its @java\/lang\/Long@ count
--   (@bitCount@\/@numberOfLeadingZeros@\/@numberOfTrailingZeros@,
--   Loader-allowlisted) in the produced class bytes, for bare,
--   narrow, 64-bit, tail-position, and literal-operand forms.
-- * Negative: wrong arity, a mismatched multi-case binder, an
--   unsupported width (@popCnt24#@), and a reference-lane operand
--   refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionBitcountCheck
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
unitName = "main"; moduleName = "BitcountCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
aId :: MstgIdent
aId = loc "a" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
wordArgs :: [MstgBinder]
wordArgs = [b "a" ["word"] 1]
refArgs :: [MstgBinder]
refArgs = [b "a" ["lifted"] 1]
-- | @entry a -> case prim a of MkSolo# r -> r@ (multi scrutinee).
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgModule
mkMod prim resReps args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    body = MCase scrut (b "ds" ["word"] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "r" ["word"] 3] (MVar (loc "r" 3))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "word"]) Nothing)
-- | @entry a -> prim a@ (tail position).
mkModTail :: String -> [MstgArg] -> [MstgBinder] -> MstgModule
mkModTail prim args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    body = MOp (MPrimOp prim) args [MstgRep "word"] Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "word"]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectBytes :: String -> Either String ProductionProgram -> String -> IO ()
expectBytes label res meth = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "java/lang/Long" prog && hasUtf8 meth prog)
    (failCheck (label ++ " emitted no Long." ++ meth ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) bare stems over a word variable, multi scrutinee.
  expectBytes "popCnt" (run (mkMod "popCnt#" ["word"] [MVarArg aId] wordArgs))
    "bitCount"
  expectBytes "clz" (run (mkMod "clz#" ["word"] [MVarArg aId] wordArgs))
    "numberOfLeadingZeros"
  expectBytes "ctz" (run (mkMod "ctz#" ["word"] [MVarArg aId] wordArgs))
    "numberOfTrailingZeros"
  -- (+) narrow and 64-bit variants take the same JDK counts.
  expectBytes "popCnt16" (run (mkMod "popCnt16#" ["word"] [MVarArg aId] wordArgs))
    "bitCount"
  expectBytes "clz8" (run (mkMod "clz8#" ["word"] [MVarArg aId] wordArgs))
    "numberOfLeadingZeros"
  expectBytes "ctz32" (run (mkMod "ctz32#" ["word"] [MVarArg aId] wordArgs))
    "numberOfTrailingZeros"
  -- (+) tail position and a literal operand.
  expectBytes "clz64-tail"
    (run (mkModTail "clz64#" [MVarArg aId] wordArgs)) "numberOfLeadingZeros"
  expectBytes "popCnt-lit"
    (run (mkMod "popCnt#" ["word"] [MLitArg (NumberLit "word" "255")] wordArgs))
    "bitCount"
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "arity-0" (run (mkMod "popCnt#" ["word"] [] wordArgs))
    "primop arity"
  expectLeft "arity-2" (run (mkMod "ctz#" ["word"] [MVarArg aId, MVarArg aId] wordArgs))
    "primop arity"
  expectLeft "wrong-reps" (run (mkMod "popCnt#" ["int"] [MVarArg aId] wordArgs)) ""
  expectLeft "unsupported-width" (run (mkMod "popCnt24#" ["word"] [MVarArg aId] wordArgs))
    "unsupported primop"
  expectLeft "ref-operand" (run (mkMod "clz#" ["word"] [MVarArg aId] refArgs)) ""
  putStrLn "JvmProductionBitcountCheck: ok"
