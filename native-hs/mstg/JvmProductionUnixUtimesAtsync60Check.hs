-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the unix hi-res timestamp capi wrappers (slot
-- atsync60): @c_utimensat@ over @PosixFdOps.utimensat@ and
-- @c_futimens@ over @PosixFileChangeOps.futimens@ through
-- production lowering.
--
-- Regression: the pinned @capi unsafe static@ int32 wrappers were
-- refused. Positive: both emit their exact RTS leg and descriptor.
-- Negative: @safe@/@ccall@ twins, the safe directory spelling,
-- wrong result rep, short arity, and a word64 dirfd lane all refuse.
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
unitName = "main"; moduleName = "UnixUtimesAtsync60Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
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
wrapU, wrapF, dirLabel :: String
wrapU = "ghczuwrapperZC4ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziCommonZCutimensat"
wrapF = "ghczuwrapperZC3ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziCommonZCfutimens"
dirLabel = "ghczuwrapperZC0ZCdirectoryzm1zi3zi10zi0ZCSystemziDirectoryziInternalziCzuutimensatZCutimensat"
uFormals, fFormals :: [MstgBinder]
uFormals = [b "dirfd" ["int32"] 0, b "path" ["addr"] 1
          , b "times" ["addr"] 2, b "flag" ["int32"] 3]
fFormals = [b "fd" ["int32"] 0, b "times" ["addr"] 1]
uArgs, fArgs :: [MstgArg]
uArgs = [v (loc "dirfd" 0), v (loc "path" 1), v (loc "times" 2)
       , v (loc "flag" 3), rwA]
fArgs = [v (loc "fd" 0), v (loc "times" 1), rwA]
uMod, fMod :: String -> String -> [String] -> MstgModule
uMod conv safety reps = mkMod conv safety wrapU uArgs reps uFormals
fMod conv safety reps = mkMod conv safety wrapF fArgs reps fFormals
main :: IO ()
main = do
  -- (+) regression/positive: exact RTS legs and descriptors.
  expectCall "utimensat" (uMod "capi" "unsafe" ["int32"])
    ["ghcjvm/rts/PosixFdOps", "utimensat"
    , "(JLghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)I"]
  expectCall "futimens" (fMod "capi" "unsafe" ["int32"])
    ["ghcjvm/rts/PosixFileChangeOps", "futimens", "(JLghcjvm/rts/Addr;)I"]
  -- (-) safe/ccall twins and unsafe use of the directory spelling.
  expectLeft "utimensat-safe" (uMod "capi" "safe" ["int32"])
  expectLeft "futimens-safe" (fMod "capi" "safe" ["int32"])
  expectLeft "utimensat-ccall" (uMod "ccall" "unsafe" ["int32"])
  expectLeft "futimens-ccall" (fMod "ccall" "unsafe" ["int32"])
  expectLeft "directory-unsafe"
    (mkMod "capi" "unsafe" dirLabel uArgs ["int32"] uFormals)
  -- (-) wrong result reps.
  expectLeft "utimensat-result64" (uMod "capi" "unsafe" ["int64"])
  expectLeft "futimens-result-empty" (fMod "capi" "unsafe" [])
  -- (-) short arity: utimensat missing flag lane (state follows times).
  expectLeft "utimensat-short"
    (mkMod "capi" "unsafe" wrapU
       [v (loc "dirfd" 0), v (loc "path" 1), v (loc "times" 2), rwA]
       ["int32"] (take 3 uFormals))
  -- (-) word64 dirfd/fd lanes (only int32 admits).
  expectLeft "utimensat-word64-dirfd"
    (mkMod "capi" "unsafe" wrapU uArgs ["int32"]
       (b "dirfd" ["word64"] 0 : drop 1 uFormals))
  expectLeft "futimens-word64-fd"
    (mkMod "capi" "unsafe" wrapF fArgs ["int32"]
       (b "fd" ["word64"] 0 : drop 1 fFormals))
  putStrLn "JvmProductionUnixUtimesAtsync60Check: ok"
