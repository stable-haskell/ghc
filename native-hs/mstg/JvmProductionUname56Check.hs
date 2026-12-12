-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the pinned unix @uname@ foreign call (slot uname56):
-- @ccall unsafe static uname(addr, void#) -> int32@ lowered to the
-- @PosixUnameOps.uname(Addr)I@ leg through production lowering.
--
-- Regression: the pinned @System.Posix.Unistd.getSystemID1_sat@
-- node was refused as an unsupported foreign call. Positive: the
-- exact pinned shape emits the RTS leg. Negative: @safe@\/
-- @capi@\/non-function twins, wrong result rep, short arity,
-- non-token state, a non-@addr@ buffer lane, and a literal buffer
-- all refuse. Not run by the worker (integrator wires
-- 'lowerPosixUname' in @statePrimop@ and runs this check).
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
unitName = "main"; moduleName = "Uname56Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, bufId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
bufId = loc "buf" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
bufB :: MstgBinder
bufB = b "buf" ["addr"] 0
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label isFn args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label isFn) args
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
args :: [MstgArg]
args = [v bufId, rwA]
main :: IO ()
main = do
  -- (+) regression/positive: the exact pinned shape emits its leg.
  expectCall "pinned-uname"
    (mkMod "ccall" "unsafe" "uname" True args ["int32"] [bufB])
    ["ghcjvm/rts/PosixUnameOps", "uname", "(Lghcjvm/rts/Addr;)I"]
  -- (-) safe twin, capi twin, non-function twin, wrong result rep.
  expectLeft "safe-twin"
    (mkMod "ccall" "safe" "uname" True args ["int32"] [bufB])
  expectLeft "capi-twin"
    (mkMod "capi" "unsafe" "uname" True args ["int32"] [bufB])
  expectLeft "nonfunction-twin"
    (mkMod "ccall" "unsafe" "uname" False args ["int32"] [bufB])
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "unsafe" "uname" True args ["int64"] [bufB])
  -- (-) short arity (missing state token) and non-token state.
  expectLeft "short-arity"
    (mkMod "ccall" "unsafe" "uname" True [v bufId] ["int32"] [bufB])
  expectLeft "nontoken-state"
    (mkMod "ccall" "unsafe" "uname" True [v bufId, v bufId] ["int32"] [bufB])
  -- (-) non-addr buffer lane and literal buffer (no C-NULL punning).
  expectLeft "wrong-buf-lane"
    (mkMod "ccall" "unsafe" "uname" True args ["int32"]
      [b "buf" ["int64"] 0])
  expectLeft "literal-buf"
    (mkMod "ccall" "unsafe" "uname" True [MLitArg NullAddrLit, rwA]
      ["int32"] [bufB])
  putStrLn "JvmProductionUname56Check: ok"
