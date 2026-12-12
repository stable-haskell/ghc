-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the seven unix wait-status capi wrappers (slot
-- waitstat53): @WIFEXITED@\/@WEXITSTATUS@\/@WIFSIGNALED@\/
-- @WTERMSIG@\/@WIFSTOPPED@\/@WSTOPSIG@\/@WCOREDUMP@ lowered to the
-- @WaitStatusOps@ @(I)I@ legs through production lowering.
--
-- Regression: the pinned @capi unsafe static@ int32 wrappers were
-- refused. Positive: all seven emit their exact RTS leg, variable
-- and literal status lanes. Negative: @safe@\/@ccall@ twins, wrong
-- result rep, short arity, non-token state, and a word64 status
-- lane all refuse.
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
unitName = "main"; moduleName = "Waitstatus53Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, stId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
stId = loc "st" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
stB :: MstgBinder
stB = b "st" ["int32"] 0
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
wrap n m = "ghczuwrapperZC" ++ n ++ "ZCunixzm2zi8zi8zi0ZCSystemziPosixziProcessziInternalsZC" ++ m
rows :: [(String, String, String)]
rows =
  [ ("0", "WCOREDUMP", "wCoreDump"), ("1", "WSTOPSIG", "wStopSig")
  , ("2", "WIFSTOPPED", "wifStopped"), ("3", "WTERMSIG", "wTermSig")
  , ("4", "WIFSIGNALED", "wifSignaled"), ("5", "WEXITSTATUS", "wExitStatus")
  , ("6", "WIFEXITED", "wifExited") ]
args :: [MstgArg]
args = [v stId, rwA]
main :: IO ()
main = do
  -- (+) regression/positive: each pinned wrapper emits its leg.
  mapM_ (\(n, mac, meth) -> expectCall mac
    (mkMod "capi" "unsafe" (wrap n mac) args ["int32"] [stB])
    ["ghcjvm/rts/WaitStatusOps", meth, "(I)I"]) rows
  -- (+) literal status lane (exited 3).
  expectCall "literal-status"
    (mkMod "capi" "unsafe" (wrap "6" "WIFEXITED") [lit "int32" "768", rwA]
      ["int32"] [stB])
    ["WaitStatusOps", "wifExited"]
  -- (-) safe twin, ccall twin, wrong result rep.
  expectLeft "safe-twin"
    (mkMod "capi" "safe" (wrap "6" "WIFEXITED") args ["int32"] [stB])
  expectLeft "ccall-twin"
    (mkMod "ccall" "unsafe" (wrap "6" "WIFEXITED") args ["int32"] [stB])
  expectLeft "wrong-result-rep"
    (mkMod "capi" "unsafe" (wrap "6" "WIFEXITED") args ["int64"] [stB])
  -- (-) short arity (missing state token) and non-token state.
  expectLeft "short-arity"
    (mkMod "capi" "unsafe" (wrap "0" "WCOREDUMP") [v stId] ["int32"] [stB])
  expectLeft "nontoken-state"
    (mkMod "capi" "unsafe" (wrap "0" "WCOREDUMP") [v stId, v stId]
      ["int32"] [stB])
  -- (-) word64 status lane (only int32 admits).
  expectLeft "word64-status"
    (mkMod "capi" "unsafe" (wrap "5" "WEXITSTATUS") args ["int32"]
      [b "st" ["word64"] 0])
  putStrLn "JvmProductionWaitstatus53Check: ok"
