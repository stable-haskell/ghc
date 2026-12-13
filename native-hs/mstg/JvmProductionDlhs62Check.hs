-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 dynamic-linker calls
--   (slot dlhs62, Goal 0037) through 'lowerProductionArchive' only:
--   unsafe @dlerror@ \/ @dlsym@ \/ @__hsunix_rtldNext@ \/
--   @__hsunix_rtldDefault@ (@foreignUnixDL@ over @PosixDlOps@), and
--   safe @dlopen@ \/ @dlclose@ (terminal transfers in
--   @lowerForeignWait@ over @PosixDlOps.dlopenSafe@ \/
--   @dlcloseSafe@). Regression: these exact shapes were refused as
--   unsupported foreign statics. Positive: exact owner\/method\/
--   descriptor in class bytes. Negative: wrong convention, safety,
--   arity, reps, lanes, function flag or state token refuses.
--   Unsafe positives require @foreignUnixDL@ wired into @lowerRtsCall@.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionDlhs62Check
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
unitName = "main"; moduleName = "Dlhs62Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
glob :: String -> String -> String -> String -> MstgIdent
glob u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
voidCon :: MstgIdent
voidCon = glob "ghc-internal" "GHC.Internal.Types" "d" "(##)"
pId, qId, wId :: MstgIdent
pId = loc "p" 0; qId = loc "q" 4; wId = loc "w" 2
rwId, voidId :: MstgIdent
rwId = glob "ghc-internal" "GHC.Internal.Prim" "v" "realWorld#"
voidId = glob "ghc-internal" "GHC.Internal.Prim" "v" "void#"
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, qArg, wArg, rwArg, voidArg :: MstgArg
pArg = MVarArg pId; qArg = MVarArg qId; wArg = MVarArg wId
rwArg = MVarArg rwId; voidArg = MVarArg voidId
pBind, qBind, wBind :: MstgBinder
pBind = b "p" ["addr"] 0
qBind = b "q" ["addr"] 4
wBind = b "w" ["int32"] 2
dlopenLabel, dlcloseLabel :: String
dlopenLabel = "ghczuwrapperZC3ZCunixzm2zi8zi8zi0ZCSystemziPosixziDynamicLinkerziPrimZCdlopen"
dlcloseLabel = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziDynamicLinkerziPrimZCdlclose"
dlerrorLabel, dlsymLabel :: String
dlerrorLabel = "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziDynamicLinkerziPrimZCdlerror"
dlsymLabel = "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziDynamicLinkerziPrimZCdlsym"
baseMod :: MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseMod body resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon (MstgIdent (Just "ghc-internal")
      (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing) 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind
      (MstgBinder (MstgIdent (Just unitName) (Just moduleName) "v" "entry" Nothing Nothing) [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (b "input" ["int"] 101 : entryArgs) body (Just resReps) Nothing)
mkTail :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail op args resReps entry =
  baseMod (MOp op args (map MstgRep resReps) Nothing) (map MstgRep resReps) entry
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFun = MForeignStatic conv safety label isFun
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> IO ()
expectCall label moduled meth desc = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/PosixDlOps" prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no PosixDlOps." ++ meth ++ " " ++ desc))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) regression/positive: unsafe rows (need foreignUnixDL wired).
  expectCall "dlerror" (mkTail (fs "capi" "unsafe" dlerrorLabel True)
      [voidArg] ["addr"] [])
    "dlerror" "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/Addr;"
  expectCall "dlsym" (mkTail (fs "capi" "unsafe" dlsymLabel True)
      [pArg, qArg, voidArg] ["addr"] [pBind, qBind])
    "dlsym" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;"
  expectCall "rtldNext" (mkTail (fs "ccall" "unsafe" "__hsunix_rtldNext" True)
      [rwArg] ["addr"] [])
    "rtldNext" "()Lghcjvm/rts/Addr;"
  expectCall "rtldDefault" (mkTail (fs "ccall" "unsafe" "__hsunix_rtldDefault" True)
      [rwArg] ["addr"] [])
    "rtldDefault" "()Lghcjvm/rts/Addr;"
  -- (+) positive: safe rows through lowerForeignWait.
  expectCall "dlopen" (mkTail (fs "capi" "safe" dlopenLabel True)
      [pArg, wArg, voidArg] ["addr"] [pBind, wBind])
    "dlopenSafe" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;J)I"
  expectCall "dlclose" (mkTail (fs "capi" "safe" dlcloseLabel True)
      [pArg, voidArg] ["int32"] [pBind])
    "dlcloseSafe" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "dlerror-ccall" (mkTail (fs "ccall" "unsafe" dlerrorLabel True)
    [voidArg] ["addr"] [])
  expectLeft "dlerror-safe" (mkTail (fs "capi" "safe" dlerrorLabel True) [voidArg] ["addr"] [])
  expectLeft "dlsym-safe" (mkTail (fs "capi" "safe" dlsymLabel True)
    [pArg, qArg, voidArg] ["addr"] [pBind, qBind])
  expectLeft "rtldNext-capi" (mkTail (fs "capi" "unsafe" "__hsunix_rtldNext" True)
    [rwArg] ["addr"] [])
  expectLeft "rtldDefault-nonfunction" (mkTail (fs "ccall" "unsafe" "__hsunix_rtldDefault" False)
    [rwArg] ["addr"] [])
  expectLeft "dlopen-unsafe" (mkTail (fs "capi" "unsafe" dlopenLabel True)
    [pArg, wArg, voidArg] ["addr"] [pBind, wBind])
  expectLeft "dlclose-ccall-safe" (mkTail (fs "ccall" "safe" dlcloseLabel True)
    [pArg, voidArg] ["int32"] [pBind])
  -- (-) malformed result reps refuse.
  expectLeft "dlerror-int32-result" (mkTail (fs "capi" "unsafe" dlerrorLabel True)
    [voidArg] ["int32"] [])
  expectLeft "dlsym-int32-result" (mkTail (fs "capi" "unsafe" dlsymLabel True)
    [pArg, qArg, voidArg] ["int32"] [pBind, qBind])
  expectLeft "dlopen-int32-result" (mkTail (fs "capi" "safe" dlopenLabel True)
    [pArg, wArg, voidArg] ["int32"] [pBind, wBind])
  expectLeft "dlclose-addr-result" (mkTail (fs "capi" "safe" dlcloseLabel True)
    [pArg, voidArg] ["addr"] [pBind])
  -- (-) malformed lanes / arity / state token refuse.
  expectLeft "dlsym-one-addr" (mkTail (fs "capi" "unsafe" dlsymLabel True)
    [pArg, voidArg] ["addr"] [pBind])
  expectLeft "dlsym-word-symbol" (mkTail (fs "capi" "unsafe" dlsymLabel True)
    [pArg, wArg, voidArg] ["addr"] [pBind, wBind])
  expectLeft "dlopen-int64-flags" (mkTail (fs "capi" "safe" dlopenLabel True)
    [pArg, wArg, voidArg] ["addr"] [pBind, b "w" ["int64"] 2])
  expectLeft "dlopen-word-path" (mkTail (fs "capi" "safe" dlopenLabel True)
    [wArg, wArg, voidArg] ["addr"] [wBind])
  expectLeft "dlopen-arity" (mkTail (fs "capi" "safe" dlopenLabel True)
    [pArg, voidArg] ["addr"] [pBind])
  expectLeft "dlopen-missing-token" (mkTail (fs "capi" "safe" dlopenLabel True)
    [pArg, wArg] ["addr"] [pBind, wBind])
  expectLeft "dlclose-arity" (mkTail (fs "capi" "safe" dlcloseLabel True)
    [pArg, wArg, voidArg] ["int32"] [pBind, wBind])
  expectLeft "rtldNext-no-token" (mkTail (fs "ccall" "unsafe" "__hsunix_rtldNext" True) [] ["addr"] [])
  putStrLn "JvmProductionDlhs62Check: ok"
