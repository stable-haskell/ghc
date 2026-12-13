-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the pinned unix @capi safe@ @fsync@\\/ @tcdrain@
-- wrappers (slot drainhs60, Goal 0037) through public production
-- lowering only ('lowerProductionArchive'): @lowerForeignWait@
-- into @SafeIoOps.fsyncSafe@\\/ @tcdrainSafe@ @(Fiber,J)I@.
--
-- Regression: @c_fsync@ (@System.Posix.Unistd@) and @c_tcdrain@
-- (@System.Posix.Terminal.Common@) refused as unsupported foreign
-- statics (final54\\/final57 BIND rows). Positive: exact
-- owner/method\\/descriptor in class bytes, variable and literal fd
-- lanes. Negative: @unsafe@\\/ @ccall@ twins, non-function flag,
-- wrong result reps, short\\/extra arity, non-token state, and a
-- word64 fd lane all refuse fail-closed.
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
unitName = "main"; moduleName = "Drainhs60Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, fdId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
fdId = loc "fd" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fdB :: MstgBinder
fdB = b "fd" ["int32"] 0
v :: MstgIdent -> MstgArg
v = MVarArg
rwA, fdA :: MstgArg
rwA = v rwId; fdA = v fdId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
fsyncLabel, tcdrainLabel :: String
fsyncLabel = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziUnistdZCfsync"
tcdrainLabel = "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCtcdrain"
rows :: [(String, String, String)]
rows = [ ("fsync", fsyncLabel, "fsyncSafe")
       , ("tcdrain", tcdrainLabel, "tcdrainSafe") ]
mkMod :: String -> String -> String -> Bool -> [MstgArg] -> [String]
      -> [MstgBinder] -> MstgModule
mkMod conv safety label isFun args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label isFun) args
           (map MstgRep resReps) Nothing
    entryRes = case resReps of
      [] -> "lifted"
      (r:_) -> r
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just [MstgRep entryRes]) Nothing)
good :: String -> [MstgArg] -> [MstgBinder] -> MstgModule
good label args formals = mkMod "capi" "safe" label True args ["int32"] formals
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> IO ()
expectCall label moduled meth = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog)
      ["ghcjvm/rts/SafeIoOps", meth, "(Lghcjvm/rts/Fiber;J)I"])
    (failCheck (label ++ " emitted no SafeIoOps." ++ meth))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) regression/positive: exact pinned safe capi rows, var fd.
  mapM_ (\(nm, lab, meth) -> expectCall nm
    (good lab [fdA, rwA] [fdB]) meth) rows
  -- (+) literal int32 fd lane.
  expectCall "fsync-literal-fd"
    (good fsyncLabel [lit "int32" "7", rwA] [b "state" [] 7]) "fsyncSafe"
  -- (-) unsafe / ccall twins and non-function flag refuse.
  mapM_ (\(nm, lab, _) -> do
    expectLeft (nm ++ "-unsafe")
      (mkMod "capi" "unsafe" lab True [fdA, rwA] ["int32"] [fdB])
    expectLeft (nm ++ "-ccall")
      (mkMod "ccall" "safe" lab True [fdA, rwA] ["int32"] [fdB])
    expectLeft (nm ++ "-nonfunction")
      (mkMod "capi" "safe" lab False [fdA, rwA] ["int32"] [fdB])) rows
  -- (-) wrong result reps refuse.
  mapM_ (\(nm, lab, _) -> expectLeft (nm ++ "-wrong-reps")
    (mkMod "capi" "safe" lab True [fdA, rwA] ["int64"] [fdB])) rows
  -- (-) arity and state-token malformations refuse.
  expectLeft "fsync-missing-token" (good fsyncLabel [fdA] [fdB])
  expectLeft "tcdrain-extra-arg" (good tcdrainLabel [fdA, fdA, rwA] [fdB])
  expectLeft "tcdrain-nontoken-state" (good tcdrainLabel [fdA, fdA] [fdB])
  -- (-) wrong fd lane: word64 formal and int64 literal refuse.
  expectLeft "fsync-word64-fd"
    (good fsyncLabel [fdA, rwA] [b "fd" ["word64"] 0])
  expectLeft "tcdrain-int64-literal-fd"
    (good tcdrainLabel [lit "int64" "7", rwA] [b "state" [] 7])
  putStrLn "JvmProductionDrainhs60Check: ok"
