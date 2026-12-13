-- SPDX-License-Identifier: Apache-2.0
-- | Triad for @ccall safe unlinkat@ (slot safepath58): directory
-- @System.Directory.Internal.Posix.c_unlinkat@ lowered to
-- @SafeIoOps.unlinkatSafe(Fiber,J,Addr,J)I@ through production
-- lowering, with the int32 result staged in @f.w[0]@.
--
-- Regression: the pinned @ccall safe static unlinkat(int32, addr,
-- int32, void#) -> int32@ was refused. Positive: variable lanes and
-- literal dirfd\/flags emit the exact RTS leg. Negative: unsafe and
-- capi twins, the capi directory @*at@ wrappers (reported only, not
-- this family), wrong result rep, short arity, non-token state, and
-- wrong lanes all refuse.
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
unitName = "main"; moduleName = "Safepath58Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v"
  "realWorld#" Nothing Nothing
dirfdId, pathId, flagsId :: MstgIdent
dirfdId = loc "dirfd" 0; pathId = loc "path" 0; flagsId = loc "flags" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
dirfdB, pathB, flagsB :: MstgBinder
dirfdB = b "dirfd" ["int32"] 0
pathB = b "path" ["addr"] 0
flagsB = b "flags" ["int32"] 0
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
mkMod :: String -> String -> String -> [MstgArg] -> [String]
      -> [MstgBinder] -> MstgModule
mkMod conv safety label args_ resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) args_
           (map MstgRep resReps) Nothing
    entryRes = case resReps of { [] -> "lifted"; (r:_) -> r }
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"]
      (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just [MstgRep entryRes]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd)
    (prodClasses prog)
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
args :: [MstgArg]
args = [v dirfdId, v pathId, v flagsId, rwA]
formals :: [MstgBinder]
formals = [dirfdB, pathB, flagsB]
good :: MstgModule
good = mkMod "ccall" "safe" "unlinkat" args ["int32"] formals
main :: IO ()
main = do
  -- (+) regression/positive: pinned shape emits the safe leg.
  expectCall "unlinkat-vars" good
    [ "ghcjvm/rts/SafeIoOps", "unlinkatSafe"
    , "(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;J)I"
    , "clearResultBank", "ghcjvm/rts/ContinueResume" ]
  -- (+) literal dirfd (-100 AT_FDCWD) and flags lanes.
  expectCall "unlinkat-lits"
    (mkMod "ccall" "safe" "unlinkat"
      [lit "int32" "-100", v pathId, lit "int32" "0", rwA]
      ["int32"] formals)
    ["unlinkatSafe"]
  -- (-) unsafe twin and capi twin never cross conventions.
  expectLeft "unsafe-twin"
    (mkMod "ccall" "unsafe" "unlinkat" args ["int32"] formals)
  expectLeft "capi-twin"
    (mkMod "capi" "safe" "unlinkat" args ["int32"] formals)
  -- (-) capi safe directory *at wrappers: reported only, not here.
  expectLeft "capi-fstatat"
    (mkMod "capi" "safe"
      "ghczuwrapperZC1ZCdirectoryzm1zi3zi10zi0ZCSystemziDirectoryziInternalziPosixZCfstatat"
      [v dirfdId, v pathId, v pathId, v flagsId, rwA] ["int32"] formals)
  expectLeft "capi-fchmodat"
    (mkMod "capi" "safe"
      "ghczuwrapperZC0ZCdirectoryzm1zi3zi10zi0ZCSystemziDirectoryziInternalziPosixZCfchmodat"
      [v dirfdId, v pathId, v flagsId, v flagsId, rwA] ["int32"] formals)
  expectLeft "capi-utimensat"
    (mkMod "capi" "safe"
      "ghczuwrapperZC0ZCdirectoryzm1zi3zi10zi0ZCSystemziDirectoryziInternalziCzuutimensatZCutimensat"
      [v dirfdId, v pathId, v pathId, v flagsId, rwA] ["int32"] formals)
  -- (-) wrong result rep, short arity, non-token state.
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "safe" "unlinkat" args ["int64"] formals)
  expectLeft "short-arity"
    (mkMod "ccall" "safe" "unlinkat" [v dirfdId, v pathId, v flagsId]
      ["int32"] formals)
  expectLeft "nontoken-state"
    (mkMod "ccall" "safe" "unlinkat"
      [v dirfdId, v pathId, v flagsId, v dirfdId] ["int32"] formals)
  -- (-) wrong lanes: word64 dirfd, lifted path, word64 flags,
  -- non-variable path.
  expectLeft "word64-dirfd"
    (mkMod "ccall" "safe" "unlinkat" args ["int32"]
      [b "dirfd" ["word64"] 0, pathB, flagsB])
  expectLeft "lifted-path"
    (mkMod "ccall" "safe" "unlinkat" args ["int32"]
      [dirfdB, b "path" ["lifted"] 0, flagsB])
  expectLeft "word64-flags"
    (mkMod "ccall" "safe" "unlinkat" args ["int32"]
      [dirfdB, pathB, b "flags" ["word64"] 0])
  expectLeft "literal-path"
    (mkMod "ccall" "safe" "unlinkat"
      [v dirfdId, lit "int32" "0", v flagsId, rwA] ["int32"] formals)
  putStrLn "JvmProductionSafepath58Check: ok"
