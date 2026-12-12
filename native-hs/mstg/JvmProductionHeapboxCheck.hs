-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the heap-box primcall (slot heapbox, Goal
-- 0037), through the public emitter only ('lowerProductionArchive'):
-- the exact pinned @GHC.Internal.Heap.Closures.areBoxesEqual@ shape
-- -- an @MPrimCall reallyUnsafePtrEqualityUpToTag@ (no @#@) over two
-- boxed operands with @result_reps [int]@.
--
-- * Regression: that primcall scrutinee was refused as an
--   unsupported primop shape, so @areBoxesEqual@ could not lower.
-- * Positive: lifted and unlifted operands, in multi-scrutinee and
--   tail position, emit the approved status wrapper
--   @HeapClosureOps.areBoxesEqual(Fiber,Object,Object)I@ in the
--   produced class bytes (success leaves the verdict long from
--   @f.w[0]@; the FAULT status returns through the Java dispatch).
-- * Negative: wrong unit, arity, result reps, literal / word-lane /
--   addr-lane operands, and neighbouring spellings (other primcall
--   labels, the @#@ primcall label, the no-@#@ @MPrimOp@) refuse
--   fail-closed; no @MPrimOp@ is invented for this primcall.
--
-- Run: make -f mk/goal0037-stage12.mk library-checks \
--   CHECKS=JvmProductionHeapboxCheck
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
unitName = "main"; moduleName = "HeapboxCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
aId, bId :: MstgIdent
aId = loc "a" 1; bId = loc "b" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pc :: String -> String -> MstgOp
pc label unit = MPrimCall label unit
label0 :: String
label0 = "reallyUnsafePtrEqualityUpToTag"
-- | @entry a b -> case primcall a b of MkSolo# r -> r@ (multi scrutinee).
mkMod :: MstgOp -> [MstgArg] -> [MstgRep] -> [MstgBinder] -> MstgModule
mkMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args resReps Nothing
    body = MCase scrut (b "ds" ["int"] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "r" ["int"] 3] (MVar (loc "r" 3))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
-- | @entry a b -> primcall a b@ (tail position).
mkModTail :: MstgOp -> [MstgArg] -> [MstgRep] -> [MstgBinder] -> MstgModule
mkModTail op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    body = MOp op args resReps Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectBytes :: String -> Either String ProductionProgram -> [String] -> IO ()
expectBytes label res needles = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
good :: MstgOp
good = pc label0 "ghc-internal"
both :: [MstgArg]
both = [MVarArg aId, MVarArg bId]
liftedArgs, unliftedArgs :: [MstgBinder]
liftedArgs = [b "a" ["lifted"] 1, b "b" ["lifted"] 2]
unliftedArgs = [b "a" ["unlifted"] 1, b "b" ["unlifted"] 2]
wrapCall :: [String]
wrapCall = ["ghcjvm/rts/HeapClosureOps", "areBoxesEqual"]
intRes :: [MstgRep]
intRes = [MstgRep "int"]
main :: IO ()
main = do
  -- (+) regression/positive: multi scrutinee, both boxed lanes,
  -- and tail position, all through the approved status wrapper.
  expectBytes "heapbox-lifted"
    (run (mkMod good both intRes liftedArgs)) wrapCall
  expectBytes "heapbox-unlifted"
    (run (mkMod good both intRes unliftedArgs)) wrapCall
  expectBytes "heapbox-tail"
    (run (mkModTail good both intRes liftedArgs)) wrapCall
  -- (-) malformed in-family shapes refuse before any call.
  expectLeft "wrong-unit" (run (mkMod (pc label0 "other-unit")
    both intRes liftedArgs)) "reallyUnsafePtrEqualityUpToTag unit"
  expectLeft "arity-1" (run (mkMod good [MVarArg aId]
    intRes liftedArgs)) "reallyUnsafePtrEqualityUpToTag arity"
  expectLeft "arity-3" (run (mkMod good (both ++ both)
    intRes liftedArgs)) "reallyUnsafePtrEqualityUpToTag arity"
  expectLeft "empty-reps" (run (mkModTail good both []
    liftedArgs)) "declares result reps"
  expectLeft "word-reps" (run (mkModTail good both [MstgRep "word"]
    liftedArgs)) "declares result reps"
  expectLeft "lifted-reps" (run (mkModTail good both [MstgRep "lifted"]
    liftedArgs)) "declares result reps"
  expectLeft "multi-word-declaration" (run (mkMod good both [MstgRep "word"]
    liftedArgs)) "primop result reps"
  expectLeft "literal-operand" (run (mkMod good
    [MLitArg (NumberLit "int" "1"), MVarArg bId] intRes liftedArgs))
    "operand is not a boxed"
  expectLeft "word-operand" (run (mkMod good both intRes
    [b "a" ["int"] 1, b "b" ["lifted"] 2])) "want lifted/unlifted"
  expectLeft "addr-operand" (run (mkMod good both intRes
    [b "a" ["addr"] 1, b "b" ["lifted"] 2])) "want lifted/unlifted"
  -- (-) neighbouring spellings stay outside the family.
  expectLeft "hash-primcall" (run (mkMod (pc (label0 ++ "#") "ghc-internal")
    both intRes liftedArgs)) ""
  expectLeft "primop-no-hash" (run (mkMod (MPrimOp label0)
    both intRes liftedArgs)) ""
  expectLeft "other-primcall" (run (mkMod (pc "aToWordzh" "ghc-internal")
    both intRes liftedArgs)) ""
  putStrLn "JvmProductionHeapboxCheck: ok"
