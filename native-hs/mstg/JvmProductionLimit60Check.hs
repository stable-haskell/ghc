-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the two unix resource-limit capi wrappers (slot
-- limit60): @getrlimit@/@setrlimit@ lowered to the
-- @PosixLimitOps@ @(ILghcjvm/rts/Addr;)I@ legs through production
-- lowering.
--
-- Regression: the pinned @capi unsafe static@ int32/addr wrappers
-- were refused. Positive: both emit their exact RTS leg, variable
-- and literal resource lanes. Negative: @safe@/@ccall@ twins, wrong
-- result rep, short arity, non-token state, word64 resource lane,
-- and a lifted address lane all refuse.
--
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
unitName = "main"; moduleName = "Limit60Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, resId, pId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
resId = loc "res" 0
pId = loc "p" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) args
           (map MstgRep resReps) Nothing
    entryRes = case resReps of
      [] -> "lifted"
      (r:_) -> r
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just [MstgRep entryRes]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
wrap :: String -> String -> String
wrap n m = "ghczuwrapperZC" ++ n ++ "ZCunixzm2zi8zi8zi0ZCSystemziPosixziResourceZC" ++ m
rows :: [(String, String, String)]
rows =
  [ ("0", "setrlimit", "setrlimit"), ("1", "getrlimit", "getrlimit") ]
args :: [MstgArg]
args = [v resId, v pId, rwA]
formals :: [MstgBinder]
formals = [b "res" ["int32"] 0, b "p" ["addr"] 1]
main :: IO ()
main = do
  -- (+) regression/positive: each pinned wrapper emits its leg.
  mapM_ (\(n, mac, meth) -> expectCall mac
    (mkMod "capi" "unsafe" (wrap n mac) args ["int32"] formals)
    ["ghcjvm/rts/PosixLimitOps", meth, "(ILghcjvm/rts/Addr;)I"]) rows
  -- (+) literal resource lane.
  expectCall "literal-resource"
    (mkMod "capi" "unsafe" (wrap "1" "getrlimit") [lit "int32" "7", v pId, rwA]
      ["int32"] formals)
    ["PosixLimitOps", "getrlimit"]
  -- (-) safe twin, ccall twin, wrong result rep.
  expectLeft "safe-twin"
    (mkMod "capi" "safe" (wrap "1" "getrlimit") args ["int32"] formals)
  expectLeft "ccall-twin"
    (mkMod "ccall" "unsafe" (wrap "1" "getrlimit") args ["int32"] formals)
  expectLeft "wrong-result-rep"
    (mkMod "capi" "unsafe" (wrap "1" "getrlimit") args ["word64"] formals)
  -- (-) short arity (missing address) and non-token state.
  expectLeft "short-arity"
    (mkMod "capi" "unsafe" (wrap "0" "setrlimit") [v resId, rwA] ["int32"] formals)
  expectLeft "nontoken-state"
    (mkMod "capi" "unsafe" (wrap "0" "setrlimit") [v resId, v pId, v resId]
      ["int32"] formals)
  -- (-) word64 resource lane and lifted address lane (only int32/addr admit).
  expectLeft "word64-resource"
    (mkMod "capi" "unsafe" (wrap "1" "getrlimit") args ["int32"]
      [b "res" ["word64"] 0, b "p" ["addr"] 1])
  expectLeft "lifted-address"
    (mkMod "capi" "unsafe" (wrap "1" "getrlimit") args ["int32"]
      [b "res" ["int32"] 0, b "p" ["lifted"] 1])
  putStrLn "JvmProductionLimit60Check: ok"
