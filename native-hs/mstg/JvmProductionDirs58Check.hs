-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the unix directory-stream legs (slot dirlower58):
-- the three capi @opendir@ wrappers, capi @fdopendir@, and ccall
-- @closedir@/@rewinddir@/@seekdir@/@telldir@/@__hscore_readdir@/
-- @__hscore_d_name@/@__hscore_d_type@/@__hscore_free_dirent@ lowered
-- to the @PosixDirOps@ legs through production lowering.
--
-- Regression: pinned @unsafe@ rows were refused. Positive: each emits
-- its exact RTS leg. Negative: @safe@ twins, @ccall@ @opendir@, wrong
-- reps, short arity, non-token state, wrong-lane operands refuse.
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
unitName = "main"; moduleName = "Dirs58Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, dirId, fdId, locId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
dirId = loc "dir" 1
fdId = loc "fd" 2
locId = loc "loc" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
stB, dirB, fdB, locB :: MstgBinder
stB = b "st" ["int32"] 0
dirB = b "dir" ["addr"] 1
fdB = b "fd" ["int32"] 2
locB = b "loc" ["int64"] 3
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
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
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just (map MstgRep resReps)) Nothing)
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
wrap m = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziDirectory" ++ m
zWrap :: String -> String
zWrap m = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziDirectoryziCommonZC" ++ m
addrDesc, owner :: String
addrDesc = "(Lghcjvm/rts/Addr;)"
owner = "ghcjvm/rts/PosixDirOps"
dirArgs, fdArgs, seekArgs :: [MstgArg]
dirArgs = [v dirId, rwA]
fdArgs = [v fdId, rwA]
seekArgs = [v dirId, v locId, rwA]
main :: IO ()
main = do
  -- (+) regression/positive: opendir x3 (capi) and fdopendir.
  mapM_ (\l -> expectCall l
    (mkMod "capi" "unsafe" l [v dirId, rwA] ["addr"] [stB, dirB])
    [owner, "opendir", addrDesc ++ "Lghcjvm/rts/Addr;"])
    [wrap "ZCopendir", wrap "ziByteStringZCopendir", wrap "ziPosixPathZCopendir"]
  expectCall "fdopendir"
    (mkMod "capi" "unsafe" (zWrap "fdopendir") fdArgs ["addr"] [stB, fdB])
    [owner, "fdopendir", "(J)Lghcjvm/rts/Addr;"]
  -- (+) closedir/rewinddir/seekdir/telldir (ccall).
  expectCall "closedir"
    (mkMod "ccall" "unsafe" "closedir" dirArgs ["int32"] [stB, dirB])
    [owner, "closedir", addrDesc ++ "I"]
  expectCall "rewinddir"
    (mkMod "ccall" "unsafe" "rewinddir" dirArgs [] [stB, dirB])
    [owner, "rewinddir", addrDesc ++ "V"]
  expectCall "seekdir"
    (mkMod "ccall" "unsafe" "seekdir" seekArgs [] [stB, dirB, locB])
    [owner, "seekdir", "(Lghcjvm/rts/Addr;J)V"]
  expectCall "telldir"
    (mkMod "ccall" "unsafe" "telldir" dirArgs ["int64"] [stB, dirB])
    [owner, "telldir", addrDesc ++ "J"]
  -- (+) __hscore_readdir/d_name/d_type/free_dirent (ccall).
  expectCall "readdir"
    (mkMod "ccall" "unsafe" "__hscore_readdir"
      [v dirId, v dirId, rwA] ["int32"] [stB, dirB])
    [owner, "readdir", "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"]
  expectCall "d_name"
    (mkMod "ccall" "unsafe" "__hscore_d_name" dirArgs ["addr"] [stB, dirB])
    [owner, "dName", addrDesc ++ "Lghcjvm/rts/Addr;"]
  expectCall "d_type"
    (mkMod "ccall" "unsafe" "__hscore_d_type" dirArgs ["int8"] [stB, dirB])
    [owner, "dType", addrDesc ++ "I"]
  expectCall "free_dirent"
    (mkMod "ccall" "unsafe" "__hscore_free_dirent" dirArgs [] [stB, dirB])
    [owner, "freeDirent", addrDesc ++ "V"]
  -- (-) safe twins, bare ccall opendir, wrong result reps.
  expectLeft "opendir-safe"
    (mkMod "capi" "safe" (wrap "ZCopendir") [v dirId, rwA] ["addr"] [stB, dirB])
  expectLeft "opendir-ccall"
    (mkMod "ccall" "unsafe" "opendir" [v dirId, rwA] ["addr"] [stB, dirB])
  expectLeft "closedir-safe"
    (mkMod "ccall" "safe" "closedir" dirArgs ["int32"] [stB, dirB])
  expectLeft "telldir-wrong-rep"
    (mkMod "ccall" "unsafe" "telldir" dirArgs ["int32"] [stB, dirB])
  expectLeft "d_type-wrong-rep"
    (mkMod "ccall" "unsafe" "__hscore_d_type" dirArgs ["int32"] [stB, dirB])
  -- (-) short arity (missing state token) and non-token state.
  expectLeft "short-arity"
    (mkMod "ccall" "unsafe" "closedir" [v dirId] ["int32"] [stB, dirB])
  expectLeft "nontoken-state"
    (mkMod "ccall" "unsafe" "closedir" [v dirId, v dirId] ["int32"] [stB, dirB])
  -- (-) wrong-lane fd (int16) and seek position (word64).
  expectLeft "fdopendir-int16"
    (mkMod "capi" "unsafe" (zWrap "fdopendir") fdArgs ["addr"]
      [stB, b "fd" ["int16"] 2])
  expectLeft "seekdir-word64"
    (mkMod "ccall" "unsafe" "seekdir" seekArgs [] [stB, dirB, b "loc" ["word64"] 3])
  putStrLn "JvmProductionDirs58Check: ok"
