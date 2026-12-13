-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the unix terminal-name rows (slot termname59):
-- @ccall ttyname@, the capi @ptsname@ ZC0 wrappers and the capi
-- @ctermid@ ZC1 wrappers of @System.Posix.Terminal[.ByteString|
-- .PosixString]@ lowered to the @PosixTerminalNameOps@ legs
-- through production lowering.
--
-- Regression: the pinned rows were refused as unsupported foreign
-- calls. Positive: all seven emit their exact RTS leg, variable
-- fd/buffer lanes. Negative: @safe@/@ccall@ twins, plain capi
-- spellings, wrong result rep, wrong lane types, and short arity
-- all refuse.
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
unitName = "main"; moduleName = "Termname59Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId, fdId, pId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
fdId = loc "fd" 0
pId = loc "p" 0
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fdB, pB :: MstgBinder
fdB = b "fd" ["int32"] 0
pB = b "p" ["addr"] 0
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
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
wrap :: String -> String -> String -> String
wrap n mname fn = "ghczuwrapperZC" ++ n ++ "ZCunixzm2zi8zi8zi0ZCSystemziPosixzi" ++ mname ++ "ZC" ++ fn
term, pstr, bstr :: String
term = "Terminal"; pstr = "TerminalziPosixString"; bstr = "TerminalziByteString"
fdArgs, pArgs :: [MstgArg]
fdArgs = [v fdId, rwA]
pArgs = [v pId, rwA]
opsCls :: String
opsCls = "ghcjvm/rts/PosixTerminalNameOps"
main :: IO ()
main = do
  -- (+) regression/positive: ttyname and all six capi wrappers emit.
  expectCall "ttyname"
    (mkMod "ccall" "unsafe" "ttyname" fdArgs ["addr"] [fdB])
    [opsCls, "ttyname", "(I)Lghcjvm/rts/Addr;"]
  mapM_ (\mn -> expectCall ("ptsname-" ++ mn)
    (mkMod "capi" "unsafe" (wrap "0" mn "ptsname") fdArgs ["addr"] [fdB])
    [opsCls, "ptsname", "(I)Lghcjvm/rts/Addr;"]) [term, pstr, bstr]
  mapM_ (\mn -> expectCall ("ctermid-" ++ mn)
    (mkMod "capi" "unsafe" (wrap "1" mn "ctermid") pArgs ["addr"] [pB])
    [opsCls, "ctermid", "(Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;"]) [term, pstr, bstr]
  -- (-) safe/ccall twins and plain capi spellings refuse.
  expectLeft "ttyname-safe"
    (mkMod "ccall" "safe" "ttyname" fdArgs ["addr"] [fdB])
  expectLeft "ptsname-ccall-twin"
    (mkMod "ccall" "unsafe" (wrap "0" term "ptsname") fdArgs ["addr"] [fdB])
  expectLeft "ctermid-plain-capi"
    (mkMod "capi" "unsafe" "ghczuwrapperZCctermid" pArgs ["addr"] [pB])
  -- (-) wrong result rep, wrong lane types, short arity refuse.
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "unsafe" "ttyname" fdArgs ["int32"] [fdB])
  expectLeft "word64-fd"
    (mkMod "ccall" "unsafe" "ttyname" fdArgs ["addr"] [b "fd" ["word64"] 0])
  expectLeft "int32-ctermid-buf"
    (mkMod "capi" "unsafe" (wrap "1" term "ctermid") pArgs ["addr"] [b "p" ["int32"] 0])
  expectLeft "short-arity"
    (mkMod "ccall" "unsafe" "ttyname" [v fdId] ["addr"] [fdB])
  putStrLn "JvmProductionTermname59Check: ok"
