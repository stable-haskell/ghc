-- SPDX-License-Identifier: Apache-2.0
-- | Triad for pinned unix-2.8.8.0
-- @System.Posix.Process.Common.exitImmediately@'s
-- @foreign import ccall unsafe "exit"@ (slot exit61) lowered to
-- @RuntimeExitOps.shutdownAndExit@ through production lowering:
-- exact @int32@ status lane, fast flag, terminal return.
--
-- Regression: the pinned @ccall unsafe static "exit"@ row was
-- refused as unsupported. Positive: @ExitSuccess@ literal @0@
-- and @ExitFailure@ @int32@ variable lanes emit the exact RTS
-- leg. Negative: @safe@\/@capi@ twins, wrong result rep, short
-- arity, non-token state, and a @word64@ status lane all refuse.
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
unitName = "main"; moduleName = "Exit61Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
codeId :: MstgIdent
codeId = loc "code" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
codeB :: MstgBinder
codeB = b "code" ["int32"] 0
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
-- | Entryless module whose sole bind body is the exit foreign op.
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
        (Just [MstgRep "lifted"]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectExit :: String -> MstgModule -> IO ()
expectExit label m = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> do
    unless (all (`hasUtf8` prog)
      ["ghcjvm/rts/RuntimeExitOps", "shutdownAndExit"
      , "(Lghcjvm/rts/Fiber;JJ)I"])
      (failCheck (label ++ " emitted no exact shutdownAndExit leg"))
    unless (not ("shutdownAndSignal" `hasUtf8` prog))
      (failCheck (label ++ " emitted the signal leg"))
    unless (not ("java/lang/System" `hasUtf8` prog))
      (failCheck (label ++ " emitted a System.exit leg"))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
exitMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
exitMod = mkMod
args :: [MstgArg]
args = [v codeId, rwA]
main :: IO ()
main = do
  -- (+) regression/positive: ExitFailure int32 variable lane.
  expectExit "var-status" (exitMod "ccall" "unsafe" "exit" args [] [codeB])
  -- (+) ExitSuccess literal 0 lane (pinned JSTG row).
  expectExit "literal-status"
    (exitMod "ccall" "unsafe" "exit" [lit "int32" "0", rwA] [] [codeB])
  -- (-) safe twin, capi twin, wrong result rep.
  expectLeft "safe-twin" (exitMod "ccall" "safe" "exit" args [] [codeB])
  expectLeft "capi-twin" (exitMod "capi" "unsafe" "exit" args [] [codeB])
  expectLeft "wrong-result-rep"
    (exitMod "ccall" "unsafe" "exit" args ["int32"] [codeB])
  -- (-) short arity (missing state token) and non-token state.
  expectLeft "short-arity" (exitMod "ccall" "unsafe" "exit" [v codeId] [] [codeB])
  expectLeft "nontoken-state"
    (exitMod "ccall" "unsafe" "exit" [v codeId, v codeId] [] [codeB])
  -- (-) word64 status lane (only int32 admits).
  expectLeft "word64-status"
    (exitMod "ccall" "unsafe" "exit" args [] [b "code" ["word64"] 0])
  putStrLn "JvmProductionExit61Check: ok"
