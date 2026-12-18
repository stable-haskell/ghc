-- SPDX-License-Identifier: Apache-2.0
-- | Triad for bare @ccall safe static lseek@ (ffi017 shape:
--   @CInt -> COff -> CInt -> IO COff@) through production lowering.
--   Regression: the pixel run refused
--   @("ccall","safe","lseek",[int64])@ as an unsupported foreign
--   call in @main:Main.foo@.
--   Positive: emits the suspending @SafeIoOps.lseekSafe@ leg as a
--   terminal transfer, in tail position and as a case scrutinee;
--   literal fd\/offset\/whence lanes admitted.
--   Negative: wrong result rep, short and oversize arity, non-token
--   state, wrong variable and literal fd\/offset\/whence lanes,
--   capi bare label, ccall unsafe bare twin and the non-function
--   flag all refuse fail-closed with the expected refusal diagnostic
--   (mirroring the bare read\/write discipline: only the exact
--   @ccall safe@ bare shape rides the safe lane).
--
-- Run with ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg -inative-hs/codegen native-hs/mstg/JvmProductionLseekSafeCheck.hs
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
unitName = "main"; moduleName = "LseekSafeCheck"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
fdId, offId, whId :: MstgIdent
fdId = loc "fd" 0; offId = loc "off" 1; whId = loc "wh" 2
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fdB, offB, whB :: MstgBinder
fdB = b "fd" ["int32"] 0
offB = b "off" ["int64"] 1
whB = b "wh" ["int32"] 2
stdFormals :: [MstgBinder]
stdFormals = [fdB, offB, whB]
v :: MstgIdent -> MstgArg
v = MVarArg
stdArgs :: [MstgArg]
stdArgs = [v fdId, v offId, v whId, v rwId]
baseMod :: MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseMod body resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgTyCons = [], mstgExternals = []
  , mstgDataCons = [], mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind
      (MstgBinder (MstgIdent (Just unitName) (Just moduleName) "v" "entry" Nothing Nothing) [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (b "input" ["int"] 101 : entryArgs) body (Just resReps) Nothing)
mkTail :: String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail conv safety isFun args resReps formals =
  baseMod (MOp (MForeignStatic conv safety "lseek" isFun) args (map MstgRep resReps) Nothing)
    (map MstgRep resReps) formals
mkCase :: MstgModule
mkCase = baseMod body [MstgRep "int"] stdFormals
  where
    scrut = MOp (MForeignStatic "ccall" "safe" "lseek" True) stdArgs [MstgRep "int64"] Nothing
    body = MCase scrut (b "ds" ["int64"] 9) (MPrimAlt (MstgRep "int64"))
      [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "41"))]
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
desc :: String
desc = "(Lghcjvm/rts/Fiber;JJJ)I"
expectCall :: String -> MstgModule -> IO ()
expectCall label moduled = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog)
      ["ghcjvm/rts/SafeIoOps", "lseekSafe", desc, "clearResultBank", "ContinueResume"])
    (failCheck (label ++ " emitted no terminal-transfer SafeIoOps.lseekSafe"))
expectLeft :: String -> String -> MstgModule -> IO ()
expectLeft label reason moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (reason `isInfixOf` why)
    (failCheck (label ++ " refused for the wrong reason: " ++ why
      ++ " want-substring: " ++ reason))
main :: IO ()
main = do
  -- (+) regression/positive: ffi017 tail shape and case scrutinee.
  expectCall "ccall-safe-lseek-tail"
    (mkTail "ccall" "safe" True stdArgs ["int64"] stdFormals)
  expectCall "ccall-safe-lseek-case" mkCase
  -- (+) literal int64 offset lane, and literal int32 fd/whence lanes.
  expectCall "ccall-safe-lseek-litoff"
    (mkTail "ccall" "safe" True
      [v fdId, MLitArg (NumberLit "int64" "4096"), v whId, v rwId]
      ["int64"] [fdB, whB])
  expectCall "ccall-safe-lseek-litfdwh"
    (mkTail "ccall" "safe" True
      [ MLitArg (NumberLit "int32" "7"), v offId
      , MLitArg (NumberLit "int32" "2"), v rwId ]
      ["int64"] [offB])
  -- (-) wrong physical result rep.
  expectLeft "lseek-int32-result"
    "foreign-wait result reps [\"int32\"]: want [\"int64\"]"
    (mkTail "ccall" "safe" True stdArgs ["int32"] stdFormals)
  -- (-) short arity (missing state token), oversize arity, non-token state.
  expectLeft "lseek-missing-token"
    "foreign-wait lseek arity: want 4, saw 3"
    (mkTail "ccall" "safe" True [v fdId, v offId, v whId] ["int64"] stdFormals)
  expectLeft "lseek-oversize-arity"
    "foreign-wait lseek arity: want 4, saw 5"
    (mkTail "ccall" "safe" True (stdArgs ++ [v fdId]) ["int64"] stdFormals)
  expectLeft "lseek-nontoken-state"
    "foreign-wait state argument is not the erased State# token"
    (mkTail "ccall" "safe" True [v fdId, v offId, v whId, v fdId] ["int64"] stdFormals)
  -- (-) wrong variable operand lanes: fd word64, offset int32, whence int64.
  expectLeft "lseek-fd-word64"
    "foreign-wait fd lane word64: want int32"
    (mkTail "ccall" "safe" True stdArgs ["int64"] [b "fd" ["word64"] 0, offB, whB])
  expectLeft "lseek-off-int32"
    "foreign-wait offset lane int32: want int64"
    (mkTail "ccall" "safe" True stdArgs ["int64"] [fdB, b "off" ["int32"] 1, whB])
  expectLeft "lseek-whence-int64"
    "foreign-wait whence lane int64: want int32"
    (mkTail "ccall" "safe" True stdArgs ["int64"] [fdB, offB, b "wh" ["int64"] 2])
  -- (-) wrong literal operand lanes: fd int64, offset int32, whence int64.
  expectLeft "lseek-fd-lit-int64"
    "foreign-wait fd literal lane int64: want int32"
    (mkTail "ccall" "safe" True
      [MLitArg (NumberLit "int64" "7"), v offId, v whId, v rwId]
      ["int64"] [offB, whB])
  expectLeft "lseek-off-lit-int32"
    "foreign-wait offset literal lane int32: want int64"
    (mkTail "ccall" "safe" True
      [v fdId, MLitArg (NumberLit "int32" "4096"), v whId, v rwId]
      ["int64"] [fdB, whB])
  expectLeft "lseek-whence-lit-int64"
    "foreign-wait whence literal lane int64: want int32"
    (mkTail "ccall" "safe" True
      [v fdId, v offId, MLitArg (NumberLit "int64" "2"), v rwId]
      ["int64"] [fdB, offB])
  -- (-) cross-convention bare label, unsafe twin, non-function flag.
  expectLeft "lseek-capi-bare-safe"
    "unsupported foreign call or signature (\"capi\",\"safe\",\"lseek\","
    (mkTail "capi" "safe" True stdArgs ["int64"] stdFormals)
  expectLeft "lseek-ccall-unsafe-bare"
    "unsupported foreign call or signature (\"ccall\",\"unsafe\",\"lseek\","
    (mkTail "ccall" "unsafe" True stdArgs ["int64"] stdFormals)
  expectLeft "lseek-nonfunction"
    "primop shape MForeignStatic \"ccall\" \"safe\" \"lseek\" False"
    (mkTail "ccall" "safe" False stdArgs ["int64"] stdFormals)
  putStrLn "JvmProductionLseekSafeCheck: ok"
