-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 ownership calls
--   (@foreignUnixOwnership@: ccall unsafe @chown@, @lchown@,
--   @fchown@, @fchmod@ over @PosixOwnershipOps@) through
--   'lowerProductionArchive' only (slot pathmut59, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner\/method\/descriptor in
--   class bytes. Negative: wrong convention, safety, arity, reps,
--   value-vs-function flag or state token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionOwnership59Check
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
unitName = "main"; moduleName = "Ownership59Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, uId, gId, fId, mId :: MstgIdent
pId = loc "p" 0; uId = loc "u" 4; gId = loc "g" 8; fId = loc "f" 6; mId = loc "m" 2
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, uArg, gArg, fArg, mArg, rwArg :: MstgArg
pArg = MVarArg pId; uArg = MVarArg uId; gArg = MVarArg gId
fArg = MVarArg fId; mArg = MVarArg mId; rwArg = MVarArg rwId
pBind, uBind, gBind, fBind, mBind :: MstgBinder
pBind = b "p" ["addr"] 0
uBind = b "u" ["word32"] 4
gBind = b "g" ["word32"] 8
fBind = b "f" ["int32"] 6
mBind = b "m" ["word16"] 2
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
ccall :: String -> MstgOp
ccall label = fs "ccall" "unsafe" label True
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
  Right prog -> unless (hasUtf8 "ghcjvm/rts/PosixOwnershipOps" prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no PosixOwnershipOps." ++ meth ++ " " ++ desc))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) regression/positive: the four pinned unix-2.8.8.0 calls.
  expectCall "chown" (mkTail (ccall "chown")
      [pArg, uArg, gArg, rwArg] ["int32"] [pBind, uBind, gBind])
    "chown" "(Lghcjvm/rts/Addr;JJ)I"
  expectCall "lchown" (mkTail (ccall "lchown")
      [pArg, uArg, gArg, rwArg] ["int32"] [pBind, uBind, gBind])
    "lchown" "(Lghcjvm/rts/Addr;JJ)I"
  expectCall "fchown" (mkTail (ccall "fchown")
      [fArg, uArg, gArg, rwArg] ["int32"] [fBind, uBind, gBind])
    "fchown" "(JJJ)I"
  expectCall "fchmod" (mkTail (ccall "fchmod")
      [fArg, mArg, rwArg] ["int32"] [fBind, mBind])
    "fchmod" "(JJ)I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "chown-capi" (mkTail (fs "capi" "unsafe" "chown" True)
    [pArg, uArg, gArg, rwArg] ["int32"] [pBind, uBind, gBind])
  expectLeft "fchmod-safe" (mkTail (fs "ccall" "safe" "fchmod" True)
    [fArg, mArg, rwArg] ["int32"] [fBind, mBind])
  expectLeft "fchown-nonfunction" (mkTail (fs "ccall" "unsafe" "fchown" False)
    [fArg, uArg, gArg, rwArg] ["int32"] [fBind, uBind, gBind])
  -- (-) malformed result reps / argument reps refuse.
  expectLeft "chown-word32-result" (mkTail (ccall "chown")
    [pArg, uArg, gArg, rwArg] ["word32"] [pBind, uBind, gBind])
  expectLeft "fchmod-int32-result" (mkTail (ccall "fchmod")
    [fArg, mArg, rwArg] ["int64"] [fBind, mBind])
  expectLeft "chown-int32-uid" (mkTail (ccall "chown")
    [pArg, uArg, gArg, rwArg] ["int32"] [pBind, b "u" ["int32"] 4, gBind])
  expectLeft "fchmod-int32-mode" (mkTail (ccall "fchmod")
    [fArg, mArg, rwArg] ["int32"] [fBind, b "m" ["int32"] 2])
  expectLeft "fchown-word32-fd" (mkTail (ccall "fchown")
    [fArg, uArg, gArg, rwArg] ["int32"] [b "f" ["word32"] 6, uBind, gBind])
  -- (-) malformed arity / order / state token refuse.
  expectLeft "chown-missing-gid" (mkTail (ccall "chown")
    [pArg, uArg, rwArg] ["int32"] [pBind, uBind])
  expectLeft "fchown-missing-token" (mkTail (ccall "fchown")
    [fArg, uArg, gArg] ["int32"] [fBind, uBind, gBind])
  expectLeft "fchmod-swapped" (mkTail (ccall "fchmod")
    [mArg, fArg, rwArg] ["int32"] [fBind, mBind])
  expectLeft "unknown-label" (mkTail (ccall "setuid")
    [uArg, rwArg] ["int32"] [uBind])
  putStrLn "JvmProductionOwnership59Check: ok"
