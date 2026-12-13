-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the nine unix temp capi wrappers (slot temp59):
-- @mkdtemp@\\/ @mkstemps@\\/ @mkstemp@ in @System.Posix.Temp@,
-- @.ByteString@ and @.PosixString@ lowered to the @PosixTempOps@
-- legs through production lowering.
--
-- Regression: the pinned @capi unsafe static@ wrappers were
-- refused. Positive: all nine emit their exact RTS leg.
-- Negative: @safe@\\/@ccall@ twins, wrong result reps, literal
-- (non-variable) templates, short arity, non-token state, a
-- word64 suffix lane, and a missing suffix argument all refuse.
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
unitName = "main"; moduleName = "Temp59Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, tplId, sufId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
tplId = loc "tpl" 1
sufId = loc "suf" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
stB, tplB :: MstgBinder
stB = b "st" ["int32"] 0
tplB = b "tpl" ["addr"] 1
sufB :: MstgBinder
sufB = b "suf" ["int32"] 2
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) args
           (map MstgRep resReps) Nothing
    entryRes = case resReps of { [] -> "lifted"; (r:_) -> r }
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
wrap :: String -> String -> String -> String
wrap n tail_ fun = "ghczuwrapperZC" ++ n
  ++ "ZCunixzm2zi8zi8zi0ZCSystemziPosixziTemp" ++ tail_ ++ "ZC" ++ fun
tails :: [String]
tails = ["", "ziByteString", "ziPosixString"]
tempArgs, stempsArgs :: [MstgArg]
tempArgs = [v tplId, rwA]
stempsArgs = [v tplId, v sufId, rwA]
main :: IO ()
main = do
  -- (+) regression/positive: each pinned wrapper emits its leg.
  mapM_ (\t -> expectCall ("mkdtemp" ++ t)
    (mkMod "capi" "unsafe" (wrap "0" t "mkdtemp") tempArgs ["addr"] [stB, tplB])
    ["PosixTempOps", "mkdtemp"]) tails
  mapM_ (\t -> expectCall ("mkstemp" ++ t)
    (mkMod "capi" "unsafe" (wrap "2" t "mkstemp") tempArgs ["int32"] [stB, tplB])
    ["PosixTempOps", "mkstemp", "(Lghcjvm/rts/Addr;)I"]) tails
  mapM_ (\t -> expectCall ("mkstemps" ++ t)
    (mkMod "capi" "unsafe" (wrap "1" t "mkstemps") stempsArgs ["int32"]
      [stB, tplB, sufB])
    ["PosixTempOps", "mkstemps", "(Lghcjvm/rts/Addr;J)I"]) tails
  -- (-) safe/ccall twins and wrong result reps.
  expectLeft "safe-mkstemp"
    (mkMod "capi" "safe" (wrap "2" "" "mkstemp") tempArgs ["int32"] [stB, tplB])
  expectLeft "ccall-mkdtemp"
    (mkMod "ccall" "unsafe" (wrap "0" "ziByteString" "mkdtemp") tempArgs ["addr"] [stB, tplB])
  expectLeft "mkstemp-addr-result"
    (mkMod "capi" "unsafe" (wrap "2" "" "mkstemp") tempArgs ["addr"] [stB, tplB])
  expectLeft "mkdtemp-int-result"
    (mkMod "capi" "unsafe" (wrap "0" "" "mkdtemp") tempArgs ["int32"] [stB, tplB])
  -- (-) literal template (RtsAddrVar lane needs a variable).
  expectLeft "literal-template"
    (mkMod "capi" "unsafe" (wrap "2" "" "mkstemp")
      [MLitArg NullAddrLit, rwA] ["int32"] [stB])
  -- (-) short arity, non-token state, word64 suffix, missing suffix.
  expectLeft "short-arity"
    (mkMod "capi" "unsafe" (wrap "2" "" "mkstemp") [v tplId] ["int32"] [stB, tplB])
  expectLeft "nontoken-state"
    (mkMod "capi" "unsafe" (wrap "2" "" "mkstemp") [v tplId, v tplId] ["int32"] [stB, tplB])
  expectLeft "word64-suffix"
    (mkMod "capi" "unsafe" (wrap "1" "" "mkstemps") stempsArgs ["int32"]
      [stB, tplB, b "suf" ["word64"] 2])
  expectLeft "missing-suffix"
    (mkMod "capi" "unsafe" (wrap "1" "ziPosixString" "mkstemps") tempArgs ["int32"] [stB, tplB])
  putStrLn "JvmProductionTemp59Check: ok"
