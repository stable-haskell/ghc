-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 path calls
--   (@mkdir@, @rmdir@, @rename@, @symlink@: @ccall unsafe static@,
--   @CString@ operands, @CMode@ word16 for @mkdir@, @int32@ result)
--   through 'lowerProductionArchive' only (slot fs56, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner\/method\/descriptor in
--   class bytes. Negative: wrong convention, safety, arity, lanes,
--   function flag, state token or non-variable path refuses.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionFs56Check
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
unitName = "main"; moduleName = "Fs56Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, qId, wId :: MstgIdent
pId = loc "p" 0; qId = loc "q" 4; wId = loc "w" 2
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, qArg, wArg, rwArg :: MstgArg
pArg = MVarArg pId; qArg = MVarArg qId; wArg = MVarArg wId; rwArg = MVarArg rwId
pBind, qBind, wBind :: MstgBinder
pBind = b "p" ["addr"] 0
qBind = b "q" ["addr"] 4
wBind = b "w" ["word16"] 2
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
ok :: String -> MstgModule -> String -> String -> IO ()
ok label moduled meth desc = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/PosixPathOps" prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no PosixPathOps." ++ meth ++ " " ++ desc))
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) regression/positive: the four pinned unix path calls.
  ok "mkdir" (mkTail (fs "ccall" "unsafe" "mkdir" True)
      [pArg, wArg, rwArg] ["int32"] [pBind, wBind])
    "mkdir" "(Lghcjvm/rts/Addr;J)I"
  ok "rmdir" (mkTail (fs "ccall" "unsafe" "rmdir" True)
      [pArg, rwArg] ["int32"] [pBind])
    "rmdir" "(Lghcjvm/rts/Addr;)I"
  ok "rename" (mkTail (fs "ccall" "unsafe" "rename" True)
      [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
    "rename" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  ok "symlink" (mkTail (fs "ccall" "unsafe" "symlink" True)
      [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
    "symlink" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "mkdir-capi" (mkTail (fs "capi" "unsafe" "mkdir" True)
    [pArg, wArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "mkdir-safe" (mkTail (fs "ccall" "safe" "mkdir" True)
    [pArg, wArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "rename-nonfunction" (mkTail (fs "ccall" "unsafe" "rename" False)
    [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
  expectLeft "symlink-safe" (mkTail (fs "ccall" "safe" "symlink" True)
    [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
  -- (-) malformed result reps refuse.
  expectLeft "mkdir-word32-result" (mkTail (fs "ccall" "unsafe" "mkdir" True)
    [pArg, wArg, rwArg] ["word32"] [pBind, wBind])
  expectLeft "rmdir-int64-result" (mkTail (fs "ccall" "unsafe" "rmdir" True)
    [pArg, rwArg] ["int64"] [pBind])
  expectLeft "rename-no-result" (mkTail (fs "ccall" "unsafe" "rename" True)
    [pArg, qArg, rwArg] [] [pBind, qBind])
  -- (-) malformed lanes / arity / tokens refuse.
  expectLeft "mkdir-int32-mode" (mkTail (fs "ccall" "unsafe" "mkdir" True)
    [pArg, wArg, rwArg] ["int32"] [pBind, b "w" ["int32"] 2])
  expectLeft "mkdir-missing-mode" (mkTail (fs "ccall" "unsafe" "mkdir" True)
    [pArg, rwArg] ["int32"] [pBind])
  expectLeft "mkdir-mode-first" (mkTail (fs "ccall" "unsafe" "mkdir" True)
    [wArg, pArg, rwArg] ["int32"] [wBind, pBind])
  expectLeft "rename-word-first" (mkTail (fs "ccall" "unsafe" "rename" True)
    [wArg, pArg, rwArg] ["int32"] [wBind, pBind])
  expectLeft "rename-one-addr" (mkTail (fs "ccall" "unsafe" "rename" True)
    [pArg, rwArg] ["int32"] [pBind])
  expectLeft "rmdir-extra-arg" (mkTail (fs "ccall" "unsafe" "rmdir" True)
    [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
  expectLeft "symlink-missing-token" (mkTail (fs "ccall" "unsafe" "symlink" True)
    [pArg, qArg] ["int32"] [pBind, qBind])
  expectLeft "mkdir-null-path" (mkTail (fs "ccall" "unsafe" "mkdir" True)
    [MLitArg NullAddrLit, wArg, rwArg] ["int32"] [wBind])
  putStrLn "JvmProductionFs56Check: ok"
