-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the three unix @c_mknod@ capi wrappers (slot
-- mknod63): @System.Posix.Files@, @...PosixString@ and
-- @...ByteString@ @capi unsafe static@ legs lowered to the
-- @PosixNodeOps.mknod@ @(Addr;J;J)I@ leg through production
-- lowering.
--
-- Regression: the pinned wrappers were refused as unsupported
-- foreign calls. Positive: all three labels emit their exact RTS
-- leg on the @[addr,word16,int32]@ lanes, variable and literal
-- mode/dev. Negative: @safe@\/@ccall@ twins, wrong result rep,
-- short arity, non-token state, word32 mode lane, word64 dev lane
-- and a null-address literal all refuse.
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
unitName = "main"; moduleName = "Mknod63Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
addrId, modeId, devId :: MstgIdent
addrId = loc "path" 1; modeId = loc "mode" 2; devId = loc "dev" 3
addrB, modeB, devB :: MstgBinder
addrB = b "path" ["addr"] 1; modeB = b "mode" ["word16"] 2; devB = b "dev" ["int32"] 3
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
wrap :: String -> String
wrap suffix = "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziFiles" ++ suffix ++ "ZCmknod"
labels :: [String]
labels = [wrap "", wrap "ziPosixString", wrap "ziByteString"]
args :: [MstgArg]
args = [v addrId, v modeId, v devId, rwA]
formals :: [MstgBinder]
formals = [addrB, modeB, devB]
main :: IO ()
main = do
  -- (+) regression/positive: each pinned wrapper emits its leg.
  mapM_ (\label -> expectCall label
    (mkMod "capi" "unsafe" label args ["int32"] formals)
    ["ghcjvm/rts/PosixNodeOps", "mknod", "(Lghcjvm/rts/Addr;JJ)I"]) labels
  -- (+) literal mode/dev lanes (FIFO 0600, dev 0).
  expectCall "literal-mode-dev"
    (mkMod "capi" "unsafe" (wrap "") [v addrId, lit "word16" "448", lit "int32" "0", rwA]
      ["int32"] formals)
    ["PosixNodeOps", "mknod"]
  -- (-) safe twin, ccall twin, wrong result rep.
  expectLeft "safe-twin"
    (mkMod "capi" "safe" (wrap "") args ["int32"] formals)
  expectLeft "ccall-twin"
    (mkMod "ccall" "unsafe" (wrap "") args ["int32"] formals)
  expectLeft "wrong-result-rep"
    (mkMod "capi" "unsafe" (wrap "") args ["int64"] formals)
  -- (-) short arity (missing state token) and non-token state.
  expectLeft "short-arity"
    (mkMod "capi" "unsafe" (wrap "") [v addrId, v modeId, v devId] ["int32"] formals)
  expectLeft "nontoken-state"
    (mkMod "capi" "unsafe" (wrap "") [v addrId, v modeId, v devId, v devId]
      ["int32"] formals)
  -- (-) word32 mode lane and word64 dev lane (only word16/int32 admit).
  expectLeft "word32-mode"
    (mkMod "capi" "unsafe" (wrap "") args ["int32"]
      [addrB, b "mode" ["word32"] 2, devB])
  expectLeft "word64-dev"
    (mkMod "capi" "unsafe" (wrap "") args ["int32"]
      [addrB, modeB, b "dev" ["word64"] 3])
  -- (-) null-address literal on the address-variable lane.
  expectLeft "null-addr-literal"
    (mkMod "capi" "unsafe" (wrap "") [MLitArg NullAddrLit, v modeId, v devId, rwA]
      ["int32"] formals)
  putStrLn "JvmProductionMknod63Check: ok"
