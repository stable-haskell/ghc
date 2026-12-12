-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the stat foreign family ('foreignStat' rows in
-- 'JvmProductionLower') through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @__hscore_fstat@\/@__hscore_st_mode@ refused
--   fail-closed before the family was wired.
-- * Positive: admitted rows emit the exact RTS owner, method, and
--   JVM descriptor. (-) missing token, wrong rep, wrong safety,
--   and an excluded label all refuse with 'Left'.
-- Integration note: positives require integrator 'RtsCall' dispatch.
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
unitName = "main"; moduleName = "FfistatCheck"

top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing

loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)

glob :: String -> String -> String -> String -> MstgIdent
glob u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
voidGlobal, soloCon :: MstgIdent
voidGlobal = glob "ghc-internal" "GHC.Internal.Prim" "v" "void#"
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing

aId, iId, jId, fId :: MstgIdent
aId = loc "a" 1; iId = loc "i" 3; jId = loc "j" 5; fId = loc "f" 7

b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing

mkMod :: MstgOp -> [MstgArg] -> String -> [MstgBinder] -> MstgModule
mkMod op args res entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep [res])) Nothing)
    body = MCase (MOp op args [MstgRep res] Nothing) (b "ds" [res] 9)
      (MMultiAlt 1) [MstgAlt (MDataAlt soloCon) [b "f" [res] 7] (MVar fId)]

runMod :: MstgModule -> Either String ProductionProgram
runMod moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)

hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd)
    (prodClasses prog)

failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure

expectCall :: String -> Either String ProductionProgram
           -> String -> String -> String -> IO ()
expectCall label res owner meth desc = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 owner prog && hasUtf8 meth prog
                        && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth ++ " " ++ desc))

expectLeft :: String -> Either String ProductionProgram -> IO ()
expectLeft label res = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()

foreignOp :: String -> String -> String -> MstgOp
foreignOp conv safety label = MForeignStatic conv safety label True

voidArg :: MstgArg
voidArg = MVarArg voidGlobal

main :: IO ()
main = do
  -- (+) fstat: (int32, addr, void#) -> int32.
  expectCall "fstat"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_fstat")
      [MVarArg iId, MVarArg aId, voidArg] "int32"
      [b "i" ["int32"] 3, b "a" ["addr"] 1]))
    "ghcjvm/rts/PosixTermOps" "fstat" "(JLghcjvm/rts/Addr;)I"
  -- (+) ftruncate: (int32, int64, void#) -> int32.
  expectCall "ftruncate"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_ftruncate")
      [MVarArg iId, MVarArg jId, voidArg] "int32"
      [b "i" ["int32"] 3, b "j" ["int64"] 5]))
    "ghcjvm/rts/PosixFdOps" "ftruncate" "(JJ)I"
  -- (+) st_mode: (addr, void#) -> word16, I result.
  expectCall "st_mode"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_st_mode")
      [MVarArg aId, voidArg] "word16" [b "a" ["addr"] 1]))
    "ghcjvm/rts/PosixTermOps" "statMode" "(Lghcjvm/rts/Addr;)I"
  -- (+) st_size: (addr, void#) -> int64, J result.
  expectCall "st_size"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_st_size")
      [MVarArg aId, voidArg] "int64" [b "a" ["addr"] 1]))
    "ghcjvm/rts/PosixTermOps" "statSize" "(Lghcjvm/rts/Addr;)J"
  -- (+) st_dev: (addr, void#) -> int32 on the J lane.
  expectCall "st_dev"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_st_dev")
      [MVarArg aId, voidArg] "int32" [b "a" ["addr"] 1]))
    "ghcjvm/rts/PosixStatFieldsOps" "statDevice" "(Lghcjvm/rts/Addr;)J"
  -- (+) sizeof_stat: (void#) -> int on the J lane.
  expectCall "sizeof_stat"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_sizeof_stat")
      [voidArg] "int" [b "s" ["void"] 2]))
    "ghcjvm/rts/PosixTermOps" "sizeofStat" "()J"
  -- (+) o_rdonly constant: (void#) -> int32.
  expectCall "o_rdonly"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_o_rdonly")
      [voidArg] "int32" [b "s" ["void"] 2]))
    "ghcjvm/rts/PosixFdOps" "oRdonly" "()I"
  -- (+) S_ISDIR CAPI wrapper: (word16, void#) -> int32.
  expectCall "S_ISDIR"
    (runMod (mkMod (foreignOp "capi" "unsafe"
      "ghczuwrapperZC5ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSzuISDIR")
      [MVarArg iId, voidArg] "int32" [b "i" ["word16"] 3]))
    "ghcjvm/rts/PosixStatFieldsOps" "sIsDir" "(J)I"
  -- (-) missing trailing state token.
  expectLeft "fstat-no-token"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_fstat")
      [MVarArg iId, MVarArg aId] "int32"
      [b "i" ["int32"] 3, b "a" ["addr"] 1]))
  -- (-) wrong result rep for st_mode (int32, not word16).
  expectLeft "st_mode-rep"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_st_mode")
      [MVarArg aId, voidArg] "int32" [b "a" ["addr"] 1]))
  -- (-) wrong safety for fstat.
  expectLeft "fstat-safe"
    (runMod (mkMod (foreignOp "ccall" "safe" "__hscore_fstat")
      [MVarArg iId, MVarArg aId, voidArg] "int32"
      [b "i" ["int32"] 3, b "a" ["addr"] 1]))
  -- (-) excluded label: __hscore_stat is refused by Admission.
  expectLeft "stat-excluded"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_stat")
      [MVarArg aId, MVarArg aId, voidArg] "int32"
      [b "a" ["addr"] 1]))
