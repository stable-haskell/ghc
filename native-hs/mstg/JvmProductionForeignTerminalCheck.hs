-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for terminal/signal foreign statics (slot
-- foreignTerminal, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @__hscore_sizeof_termios(void#) -> int@ was refused
--   as an unsupported foreign static before this family.
-- * Positive: @sizeof_termios@, the @tcgetattr@ capi wrapper and
--   the signal-handler store emit their exact owner, method name
--   and descriptor in the class bytes.
-- * Negative: a non-token state argument, a wrong result rep and
--   a wrong convention refuse fail-closed (@Left@).
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionForeignTerminalCheck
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
unitName = "main"; moduleName = "ForeignTerminalCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
fdId, addrId :: MstgIdent
fdId = loc "fd" 0; addrId = loc "p" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fdArg, addrArg, rwArg :: MstgArg
fdArg = MVarArg fdId; addrArg = MVarArg addrId; rwArg = MVarArg rwId
fdBinder, addrBinder :: MstgBinder
fdBinder = b "fd" ["int32"] 0; addrBinder = b "p" ["addr"] 1
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv label args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv "unsafe" label True) args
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
tcgetLabel, sigStoreLabel :: String
tcgetLabel = "ghczuwrapperZC10ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCtcgetattr"
sigStoreLabel = "getOrSetGHCConcSignalSignalHandlerStore"
main :: IO ()
main = do
  -- (+) regression/positive: sizeof_termios emits PosixTermOps.sizeofTermios ()J.
  expectCall "sizeof_termios"
    (mkMod "ccall" "__hscore_sizeof_termios" [rwArg] ["int"] [fdBinder])
    ["ghcjvm/rts/PosixTermOps", "sizeofTermios", "()J"]
  -- (+) tcgetattr capi wrapper: (int32, addr, void#) -> int32.
  expectCall "tcgetattr"
    (mkMod "capi" tcgetLabel [fdArg, addrArg, rwArg] ["int32"] [fdBinder, addrBinder])
    ["ghcjvm/rts/PosixTermOps", "tcgetattr", "(JLghcjvm/rts/Addr;)I"]
  -- (+) signal-handler store: (addr, void#) -> addr over Object.
  expectCall "signal-handler-store"
    (mkMod "ccall" sigStoreLabel [addrArg, rwArg] ["addr"] [addrBinder])
    ["ghcjvm/rts/EventManagerStore", "getOrSetGHCConcSignalSignalHandlerStore"
    , "(Ljava/lang/Object;)Ljava/lang/Object;"]
  -- (-) malformed state: addr lane where the void token belongs.
  expectLeft "nontoken-state"
    (mkMod "ccall" "__hscore_sizeof_termios" [addrArg] ["int"] [addrBinder])
  -- (-) wrong result rep for the pinned int size shape.
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "__hscore_sizeof_termios" [rwArg] ["int32"] [fdBinder])
  -- (-) wrong convention: tcgetattr pinned capi, not ccall.
  expectLeft "wrong-conv"
    (mkMod "ccall" tcgetLabel [fdArg, addrArg, rwArg] ["int32"] [fdBinder, addrBinder])
  -- (-) outside the family fails closed, no fallback.
  expectLeft "outside-family"
    (mkMod "ccall" "__hscore_sizeof_stat_unknown" [rwArg] ["int"] [fdBinder])
  putStrLn "JvmProductionForeignTerminalCheck: ok"
