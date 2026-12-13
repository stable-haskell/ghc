-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the three directory @capi safe@ wrappers (slot
-- aths59): @fstatat@ (@wrapper1@) \/ @fchmodat@ (@wrapper0@) \/
-- @utimensat@ (@wrapper0@, @C_utimensat@) lowered to the
-- @SafeIoOps.*Safe@ legs through production lowering.
--
-- Regression: the pinned @capi safe static@ wrappers were refused
-- (@final54@\/@final57@). Positive: each emits its exact leg on the
-- real pinned shapes (var lanes; and the @utimensat@ literal site
-- fd @-2@ \/ flags @0@). Negative: unsafe\/ccall twins (no unsafe
-- rewrite, incl. the unix unsafe @utimensat@ label), wrong result
-- rep, short arity, non-token state, wrong fd\/mode\/flags lanes,
-- literal mode, literal path, non-addr stat lane all refuse.
-- No @Safepath58@ fixture exists in either tree examined, so no
-- stale-fixture conflict was found (none edited either way).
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
unitName = "main"; moduleName = "At59Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: String -> Integer -> MstgArg
v n o = MVarArg (loc n o)
rwA :: MstgArg
rwA = MVarArg rwId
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
fstatatL, fchmodatL, utimensatL, unixUtimensatL :: String
fstatatL = "ghczuwrapperZC1ZCdirectoryzm1zi3zi10zi0ZCSystemziDirectoryziInternalziPosixZCfstatat"
fchmodatL = "ghczuwrapperZC0ZCdirectoryzm1zi3zi10zi0ZCSystemziDirectoryziInternalziPosixZCfchmodat"
utimensatL = "ghczuwrapperZC0ZCdirectoryzm1zi3zi10zi0ZCSystemziDirectoryziInternalziCzuutimensatZCutimensat"
unixUtimensatL = "ghczuwrapperZC4ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziCommonZCutimensat"
statDesc, chmodDesc :: String
statDesc = "(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)I"
chmodDesc = "(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;JJ)I"
-- Real var-lane shapes: fd int32, path addr, stat/times addr, flags int32.
statArgs, timesArgs, chmodArgs :: [MstgArg]
statArgs = [v "fd" 0, v "path" 0, v "stat" 0, v "flags" 0, rwA]
timesArgs = [v "fd" 0, v "path" 0, v "times" 0, v "flags" 0, rwA]
chmodArgs = [v "fd" 0, v "path" 0, v "mode" 0, v "flags" 0, rwA]
statFormals, timesFormals, chmodFormals :: [MstgBinder]
statFormals = [b "fd" ["int32"] 0, b "path" ["addr"] 0, b "stat" ["addr"] 0, b "flags" ["int32"] 0]
timesFormals = [b "fd" ["int32"] 0, b "path" ["addr"] 0, b "times" ["addr"] 0, b "flags" ["int32"] 0]
chmodFormals = [b "fd" ["int32"] 0, b "path" ["addr"] 0, b "mode" ["word16"] 0, b "flags" ["int32"] 0]
main :: IO ()
main = do
  -- (+) regression/positive: each pinned capi safe wrapper emits its leg.
  expectCall "fstatatSafe"
    (mkMod "capi" "safe" fstatatL statArgs ["int32"] statFormals)
    ["ghcjvm/rts/SafeIoOps", "fstatatSafe", statDesc]
  expectCall "fchmodatSafe"
    (mkMod "capi" "safe" fchmodatL chmodArgs ["int32"] chmodFormals)
    ["ghcjvm/rts/SafeIoOps", "fchmodatSafe", chmodDesc]
  expectCall "utimensatSafe-var"
    (mkMod "capi" "safe" utimensatL timesArgs ["int32"] timesFormals)
    ["ghcjvm/rts/SafeIoOps", "utimensatSafe", statDesc]
  -- (+) real literal site: fd lit int32 -2, flags lit int32 0.
  expectCall "utimensatSafe-lit"
    (mkMod "capi" "safe" utimensatL
      [lit "int32" "-2", v "path" 0, v "times" 0, lit "int32" "0", rwA]
      ["int32"] [b "path" ["addr"] 0, b "times" ["addr"] 0])
    ["SafeIoOps", "utimensatSafe"]
  -- (-) no unsafe rewrite: unsafe/ccall twins of the pinned labels,
  -- and the distinct unix unsafe utimensat label, all refuse.
  expectLeft "fstatat-unsafe-twin"
    (mkMod "capi" "unsafe" fstatatL statArgs ["int32"] statFormals)
  expectLeft "fchmodat-ccall-twin"
    (mkMod "ccall" "safe" fchmodatL chmodArgs ["int32"] chmodFormals)
  expectCall "unix-unsafe-utimensat"
    (mkMod "capi" "unsafe" unixUtimensatL timesArgs ["int32"] timesFormals)
    ["ghcjvm/rts/PosixFdOps", "utimensat", "(JLghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)I"]
  expectLeft "unix-safe-utimensat"
    (mkMod "capi" "safe" unixUtimensatL timesArgs ["int32"] timesFormals)
  -- (-) wrong result rep, short arity, non-token state.
  expectLeft "wrong-result-rep"
    (mkMod "capi" "safe" fstatatL statArgs ["int64"] statFormals)
  expectLeft "short-arity"
    (mkMod "capi" "safe" utimensatL (take 4 timesArgs) ["int32"] timesFormals)
  expectLeft "nontoken-state"
    (mkMod "capi" "safe" fchmodatL (take 4 chmodArgs ++ [v "fd" 0]) ["int32"] chmodFormals)
  -- (-) wrong lanes: fd word64 var, mode int32 var + lit, flags word16 lit.
  expectLeft "fd-word64-lane"
    (mkMod "capi" "safe" fstatatL statArgs ["int32"]
      (b "fd" ["word64"] 0 : drop 1 statFormals))
  expectLeft "mode-int32-lane"
    (mkMod "capi" "safe" fchmodatL chmodArgs ["int32"]
      [b "fd" ["int32"] 0, b "path" ["addr"] 0, b "mode" ["int32"] 0, b "flags" ["int32"] 0])
  expectLeft "mode-int32-lit"
    (mkMod "capi" "safe" fchmodatL
      [v "fd" 0, v "path" 0, lit "int32" "420", v "flags" 0, rwA]
      ["int32"] [b "fd" ["int32"] 0, b "path" ["addr"] 0, b "flags" ["int32"] 0])
  expectLeft "flags-word16-lit"
    (mkMod "capi" "safe" utimensatL
      [v "fd" 0, v "path" 0, v "times" 0, lit "word16" "0", rwA]
      ["int32"] timesFormals)
  -- (-) literal path (must be var) and non-addr stat lane.
  expectLeft "path-literal"
    (mkMod "capi" "safe" fstatatL
      [v "fd" 0, lit "int64" "0", v "stat" 0, v "flags" 0, rwA]
      ["int32"] statFormals)
  expectLeft "stat-int32-lane"
    (mkMod "capi" "safe" fstatatL statArgs ["int32"]
      [b "fd" ["int32"] 0, b "path" ["addr"] 0, b "stat" ["int32"] 0, b "flags" ["int32"] 0])
  putStrLn "JvmProductionAt59Check: ok"
