-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the compact-region primops (compact50,
-- Goal 0037) through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @compactNew#@, @compactResize#@ and
--   @compactAllocateBlock#@ refused as unsupported multi
--   scrutinees and @compactSize#@ \\/ @compactContains#@ \\/
--   @compactContainsAny#@ as unsupported primops in
--   @(ghc-compact) GHC.Compact@ and
--   @(ghc-internal) GHC.Internal.PrimopWrappers@.
-- * Positive: the plain rows emit the exact
--   @CompactRegionOps.newRegion\\ /resize\\ /size@ calls and the
--   block rows emit the exact @CompactBlockOps.contains\\ /
--   containsAny\\ /allocateBlock@ fiber calls.
-- * Negative: wrong reps, arity, state token, non-variable
--   carriers and a numeric previous block refuse fail-closed.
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
unitName = "main"; moduleName = "Compact50Check"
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
sizeB, regB, valB, containsB, resizeB, allocB :: [MstgBinder]
sizeB = [b "size" ["word"] 1]
regB = [b "reg" ["unlifted"] 1]
resizeB = [b "reg" ["unlifted"] 1, b "size" ["word"] 2]
containsB = [b "reg" ["unlifted"] 1, b "val" ["lifted"] 2]
valB = [b "val" ["lifted"] 1]
allocB = [b "size" ["word"] 1, b "prev" ["addr"] 2]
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
      (MClosure "reentrant" "dont-care" [] (b "input" ["int"] 101 : entryArgs) body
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
      (MClosure "reentrant" "dont-care" [] (b "input" ["int"] 101 : entryArgs) body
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
  -- (+) regression/positive: plain rows, scrutinee and tail.
  expectCall "compactNew-scrut" (mkMod "compactNew#" ["unlifted"]
    [va "size" 1, voidArg] sizeB)
    ["ghcjvm/rts/CompactRegionOps", "newRegion", "(J)Ljava/lang/Object;"]
  expectCall "compactNew-lit" (mkModTail "compactNew#" ["unlifted"]
    [wordLit "0", voidArg] [])
    ["ghcjvm/rts/CompactRegionOps", "newRegion"]
  expectCall "compactResize" (mkMod "compactResize#" []
    [va "reg" 1, va "size" 2, voidArg] resizeB)
    ["ghcjvm/rts/CompactRegionOps", "resize", "(Ljava/lang/Object;J)V"]
  expectCall "compactSize" (mkModTail "compactSize#" ["word"]
    [va "reg" 1, voidArg] regB)
    ["ghcjvm/rts/CompactRegionOps", "size", "(Ljava/lang/Object;)J"]
  -- (+) block rows: fiber legs, status dispatch to bank delivery.
  expectCall "compactContains" (mkMod "compactContains#" ["int"]
    [va "reg" 1, va "val" 2, voidArg] containsB)
    ["ghcjvm/rts/CompactBlockOps", "contains"
    , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"]
  expectCall "compactContainsAny" (mkMod "compactContainsAny#" ["int"]
    [va "val" 1, voidArg] valB)
    ["ghcjvm/rts/CompactBlockOps", "containsAny"
    , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"]
  expectCall "compactAllocateBlock" (mkMod "compactAllocateBlock#" ["addr"]
    [va "size" 1, va "prev" 2, voidArg] allocB)
    ["ghcjvm/rts/CompactBlockOps", "allocateBlock"
    , "(Lghcjvm/rts/Fiber;JLjava/lang/Object;)I"]
  expectCall "compactAllocateBlock-null" (mkModTail "compactAllocateBlock#" ["addr"]
    [wordLit "100", MLitArg NullAddrLit, voidArg] [])
    ["ghcjvm/rts/Addr", "nullAddr", "allocateBlock"]
  -- (-) wrong reps refuse with the family named.
  expectLeft "compactNew-reps" (runMod (mkMod "compactNew#" ["word"]
    [va "size" 1, voidArg] sizeB)) "compact compactNew# result reps"
  expectLeft "compactContainsAny-reps" (runMod (mkMod "compactContainsAny#" ["lifted"]
    [va "val" 1, voidArg] valB)) "compact compactContainsAny# result reps"
  -- (-) arity and state token refuse.
  expectLeft "compactSize-arity" (runMod (mkMod "compactSize#" ["word"]
    [va "reg" 1] regB)) "compact compactSize# arity"
  expectLeft "compactContains-arity" (runMod (mkMod "compactContains#" ["int"]
    [va "reg" 1, va "val" 2] containsB)) "compact compactContains# arity"
  expectLeft "compactResize-state" (runMod (mkMod "compactResize#" []
    [va "reg" 1, va "size" 2, va "reg" 1] resizeB)) "State# token"
  -- (-) non-variable carriers and numeric previous refuse.
  expectLeft "compactSize-lit" (runMod (mkMod "compactSize#" ["word"]
    [wordLit "1", voidArg] [])) "region argument must be a variable"
  expectLeft "compactAllocateBlock-numprev" (runMod (mkMod "compactAllocateBlock#" ["addr"]
    [va "size" 1, wordLit "1", voidArg] sizeB))
    "previous argument must be an addr variable or nullAddr#"
  expectCall "compactAdd" (mkMod "compactAdd#" ["lifted"]
    [va "reg" 1, va "val" 2, voidArg] containsB)
    ["ghcjvm/rts/CompactBlockOps", "add"]
  expectLeft "compact-unknown" (runMod (mkMod "compactAddUnknown#" ["lifted"]
    [va "reg" 1, va "val" 2, voidArg] containsB)) "compactAddUnknown#"
  putStrLn "JvmProductionCompact50Check: ok"
