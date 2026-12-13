-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 getgroups call
--   (@foreignUnixGroups@: ccall unsafe @getgroups@ over
--   @PosixGroupsOps.getgroups@) through 'lowerProductionArchive'
--   only (slot groups58, Goal 0037). Regression: this exact shape was
--   refused as an unsupported foreign static. Positive: exact
--   owner\/method\/descriptor in class bytes. Negative: wrong
--   convention, safety, arity, reps, value-vs-function flag, state
--   token and the @setgroups@ setter label refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionGroups58Check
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
unitName = "main"; moduleName = "Groups58Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(##)" Nothing Nothing
nId, aId :: MstgIdent
nId = loc "n" 0; aId = loc "a" 2
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
nArg, aArg, rwArg :: MstgArg
nArg = MVarArg nId; aArg = MVarArg aId; rwArg = MVarArg rwId
nBind, aBind :: MstgBinder
nBind = b "n" ["int32"] 0
aBind = b "a" ["addr"] 2
groupsLabel :: String
groupsLabel = "getgroups"
baseMod :: MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseMod body resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon (MstgIdent (Just "ghc-internal")
      (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing) 1 0
      (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind
      (MstgBinder (MstgIdent (Just unitName) (Just moduleName) "v" "entry"
        Nothing Nothing) [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (b "input" ["int"] 101 : entryArgs)
        body (Just resReps) Nothing)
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
expectCall :: String -> MstgModule -> IO ()
expectCall label moduled = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless
      (hasUtf8 "ghcjvm/rts/PosixGroupsOps" prog
        && hasUtf8 "getgroups" prog
        && hasUtf8 "(ILghcjvm/rts/Addr;)I" prog)
    (failCheck (label ++ " emitted no PosixGroupsOps.getgroups (ILghcjvm/rts/Addr;)I"))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) regression/positive: pinned getGroups shape (CInt size,
  -- Ptr CGid behind the state token; CInt result), both the sizing
  -- literal and the buffered variable form.
  expectCall "getgroups-literal-size" (mkTail (ccall groupsLabel)
    [MLitArg (NumberLit "int32" "0"), MLitArg NullAddrLit, rwArg]
    ["int32"] [])
  expectCall "getgroups-buffered" (mkTail (ccall groupsLabel)
    [nArg, aArg, rwArg] ["int32"] [nBind, aBind])
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "getgroups-capi" (mkTail (fs "capi" "unsafe" groupsLabel True)
    [nArg, aArg, rwArg] ["int32"] [nBind, aBind])
  expectLeft "getgroups-safe" (mkTail (fs "ccall" "safe" groupsLabel True)
    [nArg, aArg, rwArg] ["int32"] [nBind, aBind])
  expectLeft "getgroups-nonfunction" (mkTail
    (fs "ccall" "unsafe" groupsLabel False)
    [nArg, aArg, rwArg] ["int32"] [nBind, aBind])
  -- (-) malformed result reps refuse (pinned result is int32 only).
  expectLeft "getgroups-word32-result" (mkTail (ccall groupsLabel)
    [nArg, aArg, rwArg] ["word32"] [nBind, aBind])
  expectLeft "getgroups-int64-result" (mkTail (ccall groupsLabel)
    [nArg, aArg, rwArg] ["int64"] [nBind, aBind])
  expectLeft "getgroups-void-result" (mkTail (ccall groupsLabel)
    [nArg, aArg, rwArg] [] [nBind, aBind])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "getgroups-swapped-args" (mkTail (ccall groupsLabel)
    [aArg, nArg, rwArg] ["int32"] [nBind, aBind])
  expectLeft "getgroups-missing-list" (mkTail (ccall groupsLabel)
    [nArg, rwArg] ["int32"] [nBind, aBind])
  expectLeft "getgroups-extra-arg" (mkTail (ccall groupsLabel)
    [nArg, aArg, nArg, rwArg] ["int32"] [nBind, aBind])
  expectLeft "getgroups-missing-token" (mkTail (ccall groupsLabel)
    [nArg, aArg] ["int32"] [nBind, aBind])
  -- (-) the setgroups setter is deliberately not implemented here.
  expectLeft "setgroups-setter" (mkTail (ccall "setgroups")
    [nArg, aArg, rwArg] ["int32"] [nBind, aBind])
  putStrLn "JvmProductionGroups58Check: ok"
