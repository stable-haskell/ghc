-- SPDX-License-Identifier: Apache-2.0
-- | Triad for bare @ccall safe static read\/write@ (unix
--   @c_safe_read@\/@c_safe_write@ beneath @$wfdReadBuf@ etc.) through
--   production lowering (slot read56, Goal 0037).
--   Regression: final54 refused @("ccall","safe","read",[int64])@ and
--   the @write@ twin as unsupported foreign calls.
--   Positive: both emit the suspending @SafeIoOps@ leg as a terminal
--   transfer, in tail position and as a case scrutinee; literal count
--   lane admitted.
--   Negative: wrong result rep, short arity, non-token state, wrong
--   fd\/buf\/count lanes, cross-convention bare labels and the
--   non-function flag all refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionRead56Check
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
unitName = "main"; moduleName = "Read56Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
fdId, bufId, cntId :: MstgIdent
fdId = loc "fd" 0; bufId = loc "buf" 1; cntId = loc "cnt" 2
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fdB, bufB, cntB :: MstgBinder
fdB = b "fd" ["int32"] 0
bufB = b "buf" ["addr"] 1
cntB = b "cnt" ["word64"] 2
stdFormals :: [MstgBinder]
stdFormals = [fdB, bufB, cntB]
v :: MstgIdent -> MstgArg
v = MVarArg
stdArgs :: [MstgArg]
stdArgs = [v fdId, v bufId, v cntId, v rwId]
baseMod :: MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseMod body resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind
      (MstgBinder (MstgIdent (Just unitName) (Just moduleName) "v" "entry" Nothing Nothing) [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (b "input" ["int"] 101 : entryArgs) body (Just resReps) Nothing)
mkTail :: String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail conv safety isFun args resReps formals =
  baseMod (MOp (MForeignStatic conv safety "read" isFun) args (map MstgRep resReps) Nothing)
    (map MstgRep resReps) formals
mkTailLabel :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTailLabel conv safety label args resReps formals =
  baseMod (MOp (MForeignStatic conv safety label True) args (map MstgRep resReps) Nothing)
    (map MstgRep resReps) formals
mkCaseRead :: MstgModule
mkCaseRead = baseMod body [MstgRep "int"] stdFormals
  where
    scrut = MOp (MForeignStatic "ccall" "safe" "read" True) stdArgs [MstgRep "int64"] Nothing
    body = MCase scrut (b "ds" ["int64"] 9) (MPrimAlt (MstgRep "int64"))
      [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "41"))]
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
desc :: String
desc = "(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;J)I"
expectCall :: String -> MstgModule -> String -> IO ()
expectCall label moduled meth = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog)
      ["ghcjvm/rts/SafeIoOps", meth, desc, "clearResultBank", "ContinueResume"])
    (failCheck (label ++ " emitted no terminal-transfer SafeIoOps." ++ meth))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) regression/positive: tail position, both bare labels.
  expectCall "ccall-safe-read-tail"
    (mkTailLabel "ccall" "safe" "read" stdArgs ["int64"] stdFormals) "readSafe"
  expectCall "ccall-safe-write-tail"
    (mkTailLabel "ccall" "safe" "write" stdArgs ["int64"] stdFormals) "writeSafe"
  -- (+) terminal transfer as a case scrutinee.
  expectCall "ccall-safe-read-case" mkCaseRead "readSafe"
  -- (+) literal word64 count lane.
  expectCall "ccall-safe-write-litcount"
    (mkTailLabel "ccall" "safe" "write"
      [v fdId, v bufId, MLitArg (NumberLit "word64" "4096"), v rwId]
      ["int64"] [fdB, bufB]) "writeSafe"
  -- (-) wrong physical result rep.
  expectLeft "read-int32-result"
    (mkTailLabel "ccall" "safe" "read" stdArgs ["int32"] stdFormals)
  -- (-) short arity (missing state token) and non-token state.
  expectLeft "read-missing-token"
    (mkTailLabel "ccall" "safe" "read" [v fdId, v bufId, v cntId] ["int64"] stdFormals)
  expectLeft "read-nontoken-state"
    (mkTailLabel "ccall" "safe" "read" [v fdId, v bufId, v cntId, v fdId] ["int64"] stdFormals)
  -- (-) wrong operand lanes: fd word64, buffer lifted, count int64.
  expectLeft "read-fd-word64"
    (mkTailLabel "ccall" "safe" "read" stdArgs ["int64"] [b "fd" ["word64"] 0, bufB, cntB])
  expectLeft "read-buf-lifted"
    (mkTailLabel "ccall" "safe" "read" stdArgs ["int64"] [fdB, b "buf" ["lifted"] 1, cntB])
  expectLeft "write-count-int64"
    (mkTailLabel "ccall" "safe" "write" stdArgs ["int64"] [fdB, bufB, b "cnt" ["int64"] 2])
  -- (-) cross-convention bare labels and non-function flag refuse.
  expectLeft "read-capi-bare"
    (mkTailLabel "capi" "safe" "read" stdArgs ["int64"] stdFormals)
  expectLeft "write-capi-bare"
    (mkTailLabel "capi" "safe" "write" stdArgs ["int64"] stdFormals)
  expectLeft "read-nonfunction"
    (mkTail "ccall" "safe" False stdArgs ["int64"] stdFormals)
  putStrLn "JvmProductionRead56Check: ok"
