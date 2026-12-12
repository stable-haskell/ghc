-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the compact-graph primops (compactgraph51,
-- Goal 0037) through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @compactAddWithSharing#@, @compactGetFirstBlock#@,
--   @compactGetNextBlock#@ and @compactFixupPointers#@ refused as
--   unsupported multi scrutinees and @compactAdd#@ as an unsupported
--   primop in @(ghc-compact) GHC.Compact@,
--   @(ghc-compact) GHC.Compact.Serialized@ and
--   @(ghc-internal) GHC.Internal.PrimopWrappers@.
-- * Positive: the five rows emit the exact
--   @CompactBlockOps.add\\ /addWithSharing\\ /firstBlock\\ /nextBlock\\
--   \\/fixupPointers@ fiber calls with status dispatch to bank
--   delivery.
-- * Negative: wrong reps, arity, state token and non-variable
--   operands refuse fail-closed.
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
unitName = "main"; moduleName = "Compactgraph51Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidG :: MstgIdent
voidG = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
va :: String -> Integer -> MstgArg
va n o = MVarArg (loc n o)
voidArg :: MstgArg
voidArg = MVarArg voidG
regB, valB, addB, firstB, nextB, fixupB :: [MstgBinder]
regB = [b "reg" ["unlifted"] 1]
valB = [b "val" ["lifted"] 1]
addB = [b "reg" ["unlifted"] 1, b "val" ["lifted"] 2]
firstB = regB
nextB = [b "reg" ["unlifted"] 1, b "block" ["addr"] 2]
fixupB = [b "first" ["addr"] 1, b "root" ["addr"] 2]
wordLit :: String -> MstgArg
wordLit r = MLitArg (NumberLit "word" r)
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgModule
mkMod prim resReps args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon tupleId tupleType 1 arity (UnboxedLayout "tuple")], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    arity = fromIntegral (length resReps)
    tupleId = (top "Tuple#") {miNamespace = "d"}
    tupleType = (top "Tuple#") {miNamespace = "t"}
    fields = [b "field" [r] ix | (ix, r) <- zip [10..] resReps]
    body = MCase scrut (b "ds" ["void"] 9) (MMultiAlt arity)
      [MstgAlt (MDataAlt tupleId) fields (MLit (NumberLit "int" "7"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
mkModTail :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgModule
mkModTail prim resReps args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    body = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep resReps)) Nothing)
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
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: multi-result scrutinees and tail.
  expectCall "compactAdd" (mkMod "compactAdd#" ["lifted"]
    [va "reg" 1, va "val" 2, voidArg] addB)
    ["ghcjvm/rts/CompactBlockOps", "add"
    , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"]
  expectCall "compactAddWithSharing" (mkModTail "compactAddWithSharing#" ["lifted"]
    [va "reg" 1, va "val" 2, voidArg] addB)
    ["ghcjvm/rts/CompactBlockOps", "addWithSharing"]
  expectCall "compactGetFirstBlock" (mkMod "compactGetFirstBlock#" ["addr", "word"]
    [va "reg" 1, voidArg] firstB)
    ["ghcjvm/rts/CompactBlockOps", "firstBlock"
    , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"]
  expectCall "compactGetNextBlock" (mkMod "compactGetNextBlock#" ["addr", "word"]
    [va "reg" 1, va "block" 2, voidArg] nextB)
    ["ghcjvm/rts/CompactBlockOps", "nextBlock"
    , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"]
  expectCall "compactFixupPointers" (mkMod "compactFixupPointers#" ["unlifted", "addr"]
    [va "first" 1, va "root" 2, voidArg] fixupB)
    ["ghcjvm/rts/CompactBlockOps", "fixupPointers"]
  -- (-) wrong reps refuse with the family named.
  expectLeft "compactAdd-reps" (runMod (mkMod "compactAdd#" ["unlifted"]
    [va "reg" 1, va "val" 2, voidArg] addB)) "compact compactAdd# result reps"
  expectLeft "compactGetFirstBlock-reps" (runMod (mkMod "compactGetFirstBlock#" ["addr"]
    [va "reg" 1, voidArg] firstB)) "compact compactGetFirstBlock# result reps"
  expectLeft "compactFixupPointers-reps" (runMod (mkMod "compactFixupPointers#" ["addr", "unlifted"]
    [va "first" 1, va "root" 2, voidArg] fixupB)) "compact compactFixupPointers# result reps"
  -- (-) arity and state token refuse.
  expectLeft "compactGetNextBlock-arity" (runMod (mkMod "compactGetNextBlock#" ["addr", "word"]
    [va "reg" 1, voidArg] firstB)) "compact compactGetNextBlock# arity"
  expectLeft "compactAdd-state" (runMod (mkMod "compactAdd#" ["lifted"]
    [va "reg" 1, va "val" 2, va "reg" 1] addB)) "State# token"
  -- (-) non-variable operands refuse.
  expectLeft "compactAdd-litval" (runMod (mkMod "compactAdd#" ["lifted"]
    [va "reg" 1, wordLit "1", voidArg] regB)) "value argument must be a variable"
  expectLeft "compactGetNextBlock-nullblock" (runMod (mkMod "compactGetNextBlock#" ["addr", "word"]
    [va "reg" 1, MLitArg NullAddrLit, voidArg] regB)) "block argument must be a variable"
  -- (-) rows outside the family stay unsupported.
  expectLeft "compactBogus-outside" (runMod (mkMod "compactBogus#" ["lifted"]
    [va "val" 1, voidArg] valB)) "compactBogus#"
  putStrLn "JvmProductionCompactgraph51Check: ok"
