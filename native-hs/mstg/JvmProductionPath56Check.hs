-- SPDX-License-Identifier: Apache-2.0
-- | Triad for @realpath@ (slot pathhs56): the pinned
-- @ccall safe static realpath(addr,addr,void#) -> addr@ row of
-- @System.Directory.Internal.Posix@ lowered through production
-- lowering to @SafeIoOps.realpathSafe@ as a suspending terminal
-- transfer, with the @unsafe@ row unchanged.
--
-- Regression: the safe row was refused ("want ccall unsafe").
-- Positive: safe emits clear + installed resume frame +
-- @realpathSafe(Fiber,Addr,Addr)I@ with no synchronous decode leg
-- and exactly one bank clear (a second clear on the CONTINUE arm
-- would scrub the @r[0]@ Addr the completion staged); unsafe
-- still emits the decode/write-buffer legs. Negative:
-- interruptible, capi, non-static, wrong reps, short arity,
-- non-token state, wrong path lane, and a null-address literal
-- path (the pinned corpus carries variables only) all refuse.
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
unitName = "main"; moduleName = "Path56Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
pathId, bufId :: MstgIdent
pathId = loc "path" 0; bufId = loc "buf" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
formals :: [MstgBinder]
formals = [b "path" ["addr"] 0, b "buf" ["addr"] 1]
args :: [MstgArg]
args = [v pathId, v bufId, rwA]
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety isFn fargs resReps ff = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety "realpath" isFn) fargs
           (map MstgRep resReps) Nothing
    entryRes = case resReps of { [] -> "lifted"; (r:_) -> r }
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] ff op
        (Just [MstgRep entryRes]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
bytesOf :: ProductionProgram -> [Word8]
bytesOf prog = concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
needle :: String -> [Word8]
needle = map (fromIntegral . ord :: Char -> Word8)
hasBytes :: String -> ProductionProgram -> Bool
hasBytes n prog = needle n `isInfixOf` bytesOf prog
countBytes :: String -> ProductionProgram -> Int
countBytes n prog = go (bytesOf prog)
  where
    nd = needle n
    go [] = 0
    go xs@(_:rest)
      | take (length nd) xs == nd = 1 + go rest
      | otherwise = go rest
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasBytes` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectAbsent :: String -> MstgModule -> [String] -> IO ()
expectAbsent label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (\x -> not (hasBytes x prog)) needles)
    (failCheck (label ++ " unexpectedly emitted " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Left _ -> pure ()
  Right _ -> failCheck (label ++ " unexpectedly accepted")
safeMod :: MstgModule
safeMod = mkMod "ccall" "safe" True args ["addr"] formals
unsafeMod :: MstgModule
unsafeMod = mkMod "ccall" "unsafe" True args ["addr"] formals
main :: IO ()
main = do
  -- (+) regression/positive: pinned safe row rider to realpathSafe.
  expectCall "safe-realpath" safeMod
    ["ghcjvm/rts/SafeIoOps", "realpathSafe"
    , "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
    , "clearResultBank", "ghcjvm/rts/ContinueResume", "frame"]
  expectAbsent "safe-no-sync-leg" safeMod
    ["writeRealpathBuffer", "decodeCString"]
  -- Exactly one bank clear: a CONTINUE-arm clear would erase r[0].
  case run safeMod of
    Left why -> failCheck ("safe-realpath refused: " ++ why)
    Right prog -> unless (countBytes "clearResultBank" prog == 1)
      (failCheck "safe-realpath bank-clear count /= 1")
  -- (+) unsafe behavior unchanged.
  expectCall "unsafe-realpath" unsafeMod
    ["ghcjvm/rts/DirectoryAndProcessOps", "realpath"
    , "writeRealpathBuffer", "decodeCString"]
  expectAbsent "unsafe-no-safe-leg" unsafeMod ["realpathSafe"]
  -- (-) interruptible, capi, and non-static shapes refuse.
  expectLeft "interruptible"
    (mkMod "ccall" "interruptible" True args ["addr"] formals)
  expectLeft "capi-safe"
    (mkMod "capi" "safe" True args ["addr"] formals)
  expectLeft "non-static"
    (mkMod "ccall" "safe" False args ["addr"] formals)
  -- (-) wrong result reps, short arity, non-token state.
  expectLeft "wrong-result-reps"
    (mkMod "ccall" "safe" True args ["addr", "addr"] formals)
  expectLeft "short-arity"
    (mkMod "ccall" "safe" True [v pathId, v bufId] ["addr"] formals)
  expectLeft "nontoken-state"
    (mkMod "ccall" "safe" True [v pathId, v bufId, v pathId] ["addr"] formals)
  -- (-) wrong path lane and a null-address literal path operand.
  expectLeft "wrong-path-lane"
    (mkMod "ccall" "safe" True args ["addr"]
      [b "path" ["lifted"] 0, b "buf" ["addr"] 1])
  expectLeft "null-path"
    (mkMod "ccall" "safe" True [MLitArg NullAddrLit, v bufId, rwA]
      ["addr"] formals)
  putStrLn "JvmProductionPath56Check: ok"
