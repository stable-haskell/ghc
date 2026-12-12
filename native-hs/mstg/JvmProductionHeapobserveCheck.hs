-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the heap-observation primops (slot heapobserve,
-- Goal 0037), through the public emitter only ('lowerProductionArchive'):
-- @closureSize#@, @whereFrom#@ and @numSparks#@, each @-> [int]@.
--
-- * Regression: result25\/probe22 FAIL "unsupported primop
--   closureSize#" (@Heap.Closures.closureSize@), "unsupported primop
--   whereFrom#" (@InfoProv.Types.getIPE1@), "unsupported primop
--   numSparks#" (@Conc.Sync.numSparks1@).
-- * Positive: the exact pinned shapes emit the production RTS legs
--   @HeapClosureOps.closureSize@, @WhereFromOps.whereFrom@ and
--   @SparkPrimopOps.numSparks@, in multi-scrutinee and tail position.
-- * Negative: result reps, arity, state token, literal\/word closure
--   operands and a non-addr out buffer refuse fail-closed.
--
-- Integration note: positives require the integrator wiring of
-- 'lowerHeapObservation' at the @MOp@ callsites (tail, multi and
-- single-word), with its strict result check there.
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
unitName = "main"; moduleName = "HeapobserveCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
voidG :: MstgIdent
voidG = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
va :: String -> Integer -> MstgArg
va n o = MVarArg (loc n o)
voidArg :: MstgArg
voidArg = MVarArg voidG
intRes :: [MstgRep]
intRes = [MstgRep "int"]
-- | @entry ... -> case primop args of MkSolo# r -> r@ (multi scrutinee).
mkMod :: String -> [MstgRep] -> [MstgArg] -> [MstgBinder] -> MstgModule
mkMod prim resReps args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args resReps Nothing
    body = MCase scrut (b "ds" ["int"] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "r" ["int"] 3] (MVar (loc "r" 3))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
-- | @entry ... -> primop args@ (tail position).
mkModTail :: String -> [MstgRep] -> [MstgArg] -> [MstgBinder] -> MstgModule
mkModTail prim resReps args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    body = MOp (MPrimOp prim) args resReps Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just resReps) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
closureArgs, whereArgs :: [MstgArg]
closureArgs = [va "x" 1]
whereArgs = [va "obj" 1, va "p" 2, voidArg]
closureBinders, whereBinders :: [MstgBinder]
closureBinders = [b "x" ["lifted"] 1]
whereBinders = [b "obj" ["lifted"] 1, b "p" ["addr"] 2]
main :: IO ()
main = do
  -- (+) regression/positive: exact RTS legs, multi and tail.
  expectCall "closureSize-multi" (mkMod "closureSize#" intRes
    closureArgs closureBinders)
    ["ghcjvm/rts/HeapClosureOps", "closureSize"]
  expectCall "closureSize-tail" (mkModTail "closureSize#" intRes
    closureArgs closureBinders) ["closureSize"]
  expectCall "whereFrom-multi" (mkMod "whereFrom#" intRes
    whereArgs whereBinders)
    ["ghcjvm/rts/WhereFromOps", "whereFrom", "ghcjvm/rts/Addr"]
  expectCall "whereFrom-tail" (mkModTail "whereFrom#" intRes
    whereArgs whereBinders) ["whereFrom"]
  expectCall "whereFrom-voidrep" (mkMod "whereFrom#"
    [MstgRep "void", MstgRep "int"] whereArgs whereBinders) ["whereFrom"]
  expectCall "numSparks-multi" (mkMod "numSparks#" intRes
    [voidArg] [b "s" ["void"] 5])
    ["ghcjvm/rts/SparkPrimopOps", "numSparks"]
  expectCall "numSparks-tail" (mkModTail "numSparks#" intRes
    [voidArg] [b "s" ["void"] 5]) ["numSparks"]
  expectCall "par" (mkModTail "par#" intRes closureArgs closureBinders)
    ["ghcjvm/rts/SparkPrimopOps", "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)J"]
  expectCall "spark" (mkModTail "spark#" [MstgRep "lifted"]
    (closureArgs ++ [voidArg]) closureBinders) ["spark", "(Lghcjvm/rts/SparkPool;ILjava/lang/Object;)Ljava/lang/Object;"]
  expectLeft "par-lane" (runMod (mkModTail "par#" intRes
    closureArgs [b "x" ["unlifted"] 1])) "non-lifted spark"
  expectLeft "spark-state" (runMod (mkModTail "spark#" [MstgRep "lifted"]
    (closureArgs ++ closureArgs) closureBinders)) "State# token"
  -- (-) malformed in-family shapes refuse with the family named.
  expectLeft "closureSize-reps" (runMod (mkMod "closureSize#"
    [MstgRep "word"] closureArgs closureBinders)) "result reps"
  expectLeft "closureSize-arity" (runMod (mkMod "closureSize#" intRes
    [] closureBinders)) "heap-observe closureSize# arity"
  expectLeft "closureSize-literal" (runMod (mkMod "closureSize#" intRes
    [MLitArg (NumberLit "int" "1")] [b "s" ["void"] 5]))
    "closure argument must be a variable"
  expectLeft "closureSize-word" (runMod (mkMod "closureSize#" intRes
    closureArgs [b "x" ["int"] 1])) "reference argument is a word"
  expectLeft "whereFrom-state" (runMod (mkMod "whereFrom#" intRes
    [va "obj" 1, va "p" 2, va "p" 2] whereBinders)) "State# token"
  expectLeft "whereFrom-outlane" (runMod (mkMod "whereFrom#" intRes
    whereArgs [b "obj" ["lifted"] 1, b "p" ["lifted"] 2])) "want addr"
  expectLeft "whereFrom-arity" (runMod (mkMod "whereFrom#" intRes
    [va "obj" 1, voidArg] whereBinders)) "heap-observe whereFrom# arity"
  expectLeft "numSparks-state" (runMod (mkMod "numSparks#" intRes
    [va "x" 1] closureBinders)) "State# token"
  expectLeft "numSparks-arity" (runMod (mkMod "numSparks#" intRes
    [] [b "s" ["void"] 5])) "heap-observe numSparks# arity"
  putStrLn "JvmProductionHeapobserveCheck: ok"
