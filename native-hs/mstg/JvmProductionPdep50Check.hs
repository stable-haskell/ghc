-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for parallel bit deposit\\/extract and
-- @mulIntMayOflo#@ (slot pdep50, Goal 0037), through the public
-- emitter only ('lowerProductionArchive'):
--
-- * Regression: @pdep#@\\/@pext#@, the 8\\/16\\/32 narrow spellings,
--   @pdep64#@\\/@pext64#@ and @mulIntMayOflo#@ at the @MOp@
--   callsites -- multi scrutinee, tail, and single-word -- must
--   lower through 'lowerBitDeposit' with their exact declared
--   result reps, not fall through as @unsupported primop@ (the
--   final47 failures in @GHC.Internal.PrimopWrappers@).
-- * Positive: deposit emits @Long.expand@, extract emits
--   @Long.compress@ (Loader-allowlisted @java\\/lang\\/Long@), and
--   @mulIntMayOflo#@ emits @Math.multiplyHigh@, in the produced
--   class bytes, for bare, narrow, 64-bit, tail-position, and
--   literal-operand forms.
-- * Negative: wrong arity, wrong declared reps (including a
--   @word64@ row declared @word@), an unsupported width
--   (@pdep24#@), and a reference-lane operand refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionPdep50Check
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
unitName = "main"; moduleName = "Pdep50Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
aId, bId :: MstgIdent
aId = loc "a" 1; bId = loc "b" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
wordArgs, word64Args, intArgs, refArgs :: [MstgBinder]
wordArgs = [b "a" ["word"] 1, b "b" ["word"] 2]
word64Args = [b "a" ["word64"] 1, b "b" ["word64"] 2]
intArgs = [b "a" ["int"] 1, b "b" ["int"] 2]
refArgs = [b "a" ["lifted"] 1, b "b" ["word"] 2]
bothArgs :: [MstgArg]
bothArgs = [MVarArg aId, MVarArg bId]
-- | @entry a b -> case prim a b of MkSolo# r -> r@ (multi scrutinee).
mkMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
mkMod prim resRep args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args [MstgRep resRep] Nothing
    body = MCase scrut (b "ds" [resRep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "r" [resRep] 3] (MVar (loc "r" 3))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep resRep]) Nothing)
-- | @entry a b -> prim a b@ (tail position).
mkModTail :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
mkModTail prim resRep args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    body = MOp (MPrimOp prim) args [MstgRep resRep] Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep resRep]) Nothing)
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
  Right prog -> unless (hasUtf8 meth prog)
    (failCheck (label ++ " emitted no " ++ meth ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) bare deposit\\/extract over word variables, multi scrutinee.
  expectBytes "pdep" (run (mkMod "pdep#" "word" bothArgs wordArgs)) "expand"
  expectBytes "pext" (run (mkMod "pext#" "word" bothArgs wordArgs)) "compress"
  -- (+) narrow spellings take the same masked JDK calls.
  expectBytes "pdep8" (run (mkMod "pdep8#" "word" bothArgs wordArgs)) "expand"
  expectBytes "pext16" (run (mkMod "pext16#" "word" bothArgs wordArgs)) "compress"
  expectBytes "pdep32" (run (mkMod "pdep32#" "word" bothArgs wordArgs)) "expand"
  expectBytes "pext8" (run (mkMod "pext8#" "word" bothArgs wordArgs)) "compress"
  -- (+) 64-bit spellings over word64 operands.
  expectBytes "pdep64" (run (mkMod "pdep64#" "word64" bothArgs word64Args)) "expand"
  expectBytes "pext64" (run (mkMod "pext64#" "word64" bothArgs word64Args)) "compress"
  -- (+) tail position and a literal mask operand.
  expectBytes "pdep-tail" (run (mkModTail "pdep#" "word" bothArgs wordArgs)) "expand"
  expectBytes "pext-lit"
    (run (mkMod "pext#" "word" [MVarArg aId, MLitArg (NumberLit "word" "3")] wordArgs))
    "compress"
  -- (+) mulIntMayOflo# over int operands, multi and tail.
  expectBytes "mulOflo" (run (mkMod "mulIntMayOflo#" "int" bothArgs intArgs)) "multiplyHigh"
  expectBytes "mulOflo-tail" (run (mkModTail "mulIntMayOflo#" "int" bothArgs intArgs)) "multiplyHigh"
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "arity-1" (run (mkMod "pdep#" "word" [MVarArg aId] wordArgs)) "bit-deposit"
  expectLeft "arity-3" (run (mkMod "pext#" "word" [MVarArg aId, MVarArg bId, MVarArg aId] wordArgs)) "bit-deposit"
  expectLeft "wrong-reps" (run (mkMod "pdep#" "int" bothArgs wordArgs)) "bit-deposit"
  expectLeft "word64-as-word" (run (mkMod "pdep64#" "word" bothArgs word64Args)) "bit-deposit"
  expectLeft "mulOflo-reps" (run (mkMod "mulIntMayOflo#" "word" bothArgs intArgs)) "bit-deposit"
  expectLeft "mulOflo-arity" (run (mkMod "mulIntMayOflo#" "int" [MVarArg aId] intArgs)) "bit-deposit"
  expectLeft "unsupported-width" (run (mkMod "pdep24#" "word" bothArgs wordArgs)) "unsupported primop"
  expectLeft "ref-operand" (run (mkMod "pdep#" "word" bothArgs refArgs)) ""
  putStrLn "JvmProductionPdep50Check: ok"
