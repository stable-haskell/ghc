-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the nullary host-constant foreign family
-- ('foreignConstants' in 'JvmProductionLower') via the public
-- emitter ('lowerProductionArchive'): regression (bufsiz\/f_setfd\
-- \/fd_cloexec\/sizeof_siginfo_t\/SEEK_* refused before), positive
-- exact owner\/method\/descriptor, negative wrong rep\/safety\
-- \/conv\/token and invalid calling convention for o_excl. Positives need integrator
-- 'RtsCall' dispatch.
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
unitName = "main"; moduleName = "FficonstffisimpleCheck"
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
fId :: MstgIdent
fId = loc "f" 7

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

seekLabel :: String -> String
seekLabel suf = "ghczuwrapperZ" ++ suf

main :: IO ()
main = do
  -- (+) bufsiz: (void#) -> int on the J lane.
  expectCall "bufsiz"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_bufsiz")
      [voidArg] "int" [b "s" ["void"] 2]))
    "ghcjvm/rts/PosixTermOps" "bufsiz" "()J"
  -- (+) f_setfd: (void#) -> int32.
  expectCall "f_setfd"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_f_setfd")
      [voidArg] "int32" [b "s" ["void"] 2]))
    "ghcjvm/rts/PosixFdOps" "fcntlSetfd" "()I"
  -- (+) fd_cloexec: (void#) -> int64 on the J lane.
  expectCall "fd_cloexec"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_fd_cloexec")
      [voidArg] "int64" [b "s" ["void"] 2]))
    "ghcjvm/rts/PosixFdOps" "fdCloexec" "()J"
  -- (+) sizeof_siginfo_t: (void#) -> word64, guest safe.
  expectCall "sizeof_siginfo_t"
    (runMod (mkMod (foreignOp "ccall" "safe" "__hscore_sizeof_siginfo_t")
      [voidArg] "word64" [b "s" ["void"] 2]))
    "ghcjvm/rts/SignalInstallOps" "sizeofSiginfoT" "()J"
  -- (+) SEEK_SET/CUR/END CAPI wrappers: (void#) -> int32.
  expectCall "seek_set"
    (runMod (mkMod (foreignOp "capi" "unsafe" (seekLabel "C1ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuSET"))
      [voidArg] "int32" [b "s" ["void"] 2]))
    "ghcjvm/rts/PosixFdOps" "seekSet" "()I"
  expectCall "seek_cur"
    (runMod (mkMod (foreignOp "capi" "unsafe" (seekLabel "C2ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuCUR"))
      [voidArg] "int32" [b "s" ["void"] 2]))
    "ghcjvm/rts/PosixFdOps" "seekCur" "()I"
  expectCall "seek_end"
    (runMod (mkMod (foreignOp "capi" "unsafe" (seekLabel "C0ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuEND"))
      [voidArg] "int32" [b "s" ["void"] 2]))
    "ghcjvm/rts/PosixFdOps" "seekEnd" "()I"
  -- (-) bufsiz at the wrong result rep (int32, not int).
  expectLeft "bufsiz-rep"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_bufsiz")
      [voidArg] "int32" [b "s" ["int32"] 2]))
  -- (-) bufsiz at the wrong safety (safe, not unsafe).
  expectLeft "bufsiz-safe"
    (runMod (mkMod (foreignOp "ccall" "safe" "__hscore_bufsiz")
      [voidArg] "int" [b "s" ["void"] 2]))
  -- (-) sizeof_siginfo_t at the wrong safety (unsafe, not safe).
  expectLeft "siginfo-unsafe"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_sizeof_siginfo_t")
      [voidArg] "word64" [b "s" ["void"] 2]))
  -- (-) fd_cloexec at the wrong result rep (int32, not int64).
  expectLeft "fd_cloexec-rep"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_fd_cloexec")
      [voidArg] "int32" [b "s" ["int32"] 2]))
  -- (-) f_setfd with no trailing state token.
  expectLeft "f_setfd-no-token"
    (runMod (mkMod (foreignOp "ccall" "unsafe" "__hscore_f_setfd")
      [] "int32" [b "s" ["int32"] 2]))
  -- (-) SEEK_SET under ccall instead of capi.
  expectLeft "seek_set-ccall"
    (runMod (mkMod (foreignOp "ccall" "unsafe" (seekLabel "C1ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuSET"))
      [voidArg] "int32" [b "s" ["void"] 2]))
  -- (-) The open flag is a ccall constant. A capi call is malformed.
  expectLeft "o_excl-capi"
    (runMod (mkMod (foreignOp "capi" "unsafe" "__hscore_o_excl")
      [voidArg] "int32" [b "s" ["void"] 2]))
