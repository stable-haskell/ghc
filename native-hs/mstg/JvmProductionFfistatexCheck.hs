-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for 'foreignStatExtras' rows through the public
-- emitter only ('lowerProductionArchive'):
--
-- * Regression: @__hscore_stat@, @__hscore_lstat@,
--   @__hscore_st_mtime@, @__hscore_environ@, @putenv@, and
--   @_NSGetExecutablePath@ refused fail-closed in the pinned 207
--   probe (probe16) before this family existed.
-- * Positive: admitted rows emit the exact RTS owner, method, and
--   JVM descriptor.
-- * Negative: missing token, wrong rep, wrong safety, and
--   @base_strerror_r@ (a safe parking call, never a direct
--   synchronous leg) all refuse with 'Left'.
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
unitName = "main"; moduleName = "FfistatexCheck"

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

aId, iId :: MstgIdent
aId = loc "a" 1; iId = loc "i" 3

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
      (MMultiAlt 1) [MstgAlt (MDataAlt soloCon) [b "f" [res] 7] (MVar (loc "f" 7))]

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
twoAddr :: [MstgBinder]
twoAddr = [b "a" ["addr"] 1]
main :: IO ()
main = do
  -- (+) __hscore_stat: (addr, addr, void#) -> int32.
  expectCall "stat"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_stat")
      [MVarArg aId, MVarArg aId, voidArg] "int32" twoAddr))
    "ghcjvm/rts/PosixFdOps" "stat" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  -- (+) __hscore_lstat: (addr, addr, void#) -> int32.
  expectCall "lstat"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_lstat")
      [MVarArg aId, MVarArg aId, voidArg] "int32" twoAddr))
    "ghcjvm/rts/PosixFdOps" "lstat" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  -- (+) __hscore_st_mtime: (addr, void#) -> int64, J lane.
  expectCall "st_mtime"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_st_mtime")
      [MVarArg aId, voidArg] "int64" twoAddr))
    "ghcjvm/rts/PosixTermOps" "statMtime" "(Lghcjvm/rts/Addr;)J"
  -- (+) __hscore_environ: (void#) -> addr.
  expectCall "environ"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_environ")
      [voidArg] "addr" [b "s" ["void"] 2]))
    "ghcjvm/rts/EnvOps" "environ" "()Lghcjvm/rts/Addr;"
  -- (+) putenv: (addr, void#) -> int32.
  expectCall "putenv"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "putenv")
      [MVarArg aId, voidArg] "int32" twoAddr))
    "ghcjvm/rts/EnvOps" "putenv" "(Lghcjvm/rts/Addr;)I"
  -- (+) _NSGetExecutablePath: (addr, addr, void#) -> int32.
  expectCall "executablePath"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "_NSGetExecutablePath")
      [MVarArg aId, MVarArg aId, voidArg] "int32" twoAddr))
    "ghcjvm/rts/PosixFdOps" "executablePath"
    "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  -- (-) missing trailing state token.
  expectLeft "stat-no-token"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_stat")
      [MVarArg aId, MVarArg aId] "int32" twoAddr))
  -- (-) wrong result rep for st_mtime (int32, not int64).
  expectLeft "st_mtime-rep"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_st_mtime")
      [MVarArg aId, voidArg] "int32" twoAddr))
  -- (-) wrong safety for putenv.
  expectLeft "putenv-safe"
    (runMod (mkMod (foreignOp "ccall" "safe" "putenv")
      [MVarArg aId, voidArg] "int32" twoAddr))
  -- (-) base_strerror_r: safe parking leg, never a direct row.
  expectLeft "strerror_r-wrong-safety"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "base_strerror_r")
      [MVarArg iId, MVarArg aId, MLitArg (NumberLit "word64" "512"), voidArg]
      "int32" [b "i" ["int32"] 3, b "a" ["addr"] 1]))
