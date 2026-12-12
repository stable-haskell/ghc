-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the identity static foreign calls
-- (slot pid53, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @getuid@/@geteuid@/@getgid@/@getegid@/@getpgrp@/
--   @getpgid@/@getppid@/@sysconf@ were refused as unsupported
--   foreign ops in the production kernel.
-- * Positive: exact @MForeignStatic "ccall" "unsafe" label True@
--   shapes emit the approved @PosixIdentityOps@ legs (owner and
--   descriptor in the produced class bytes).
-- * Negative: malformed state token, wrong result signature,
--   missing pid/name argument, safe twin, and the setter label
--   @setuid@ refuse fail-closed.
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
unitName = "main"; moduleName = "Identity53Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, pId, aId :: MstgIdent
sId = loc "s" 3; pId = loc "p" 5; aId = loc "a" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> MstgOp
fs safety label = MForeignStatic "ccall" safety label True
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> String
      -> String -> MstgModule
mkMod op args resReps entryArgs entryRes altRet = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    altBody = MVar (if altRet == "x" then loc "x" 4 else aId)
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt (if null resReps then soloCon { miName = "(##)" } else soloCon)) (map (\r -> b "x" [r] 4) resReps) altBody]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case runMod m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
stBind, pBind, aBind :: MstgBinder
stBind = b "s" ["void"] 3
pBind = b "p" ["int32"] 5
aBind = b "a" ["lifted"] 1
zero32 :: MstgArg
zero32 = MLitArg (NumberLit "int32" "0")
owner :: String
owner = "ghcjvm/rts/PosixIdentityOps"
noArg :: String -> MstgModule
noArg label = mkMod (fs "unsafe" label) [MVarArg sId]
  [resOf label] [aBind, stBind] (resOf label) "x"
  where resOf l | l `elem` ["getuid", "geteuid", "getgid", "getegid"] = "word32"
                | otherwise = "int32"
getPgid, sysconfCall :: MstgModule
getPgid = mkMod (fs "unsafe" "getpgid") [MVarArg pId, MVarArg sId]
  ["int32"] [pBind, stBind] "int32" "x"
sysconfCall = mkMod (fs "unsafe" "sysconf") [zero32, MVarArg sId]
  ["int64"] [aBind, stBind] "int64" "x"
main :: IO ()
main = do
  -- (+) regression/positive: owner and descriptor of each leg.
  expectCall "getuid" (noArg "getuid") [owner, "getuid", "()J"]
  expectCall "geteuid" (noArg "geteuid") [owner, "geteuid", "()J"]
  expectCall "getgid" (noArg "getgid") [owner, "getgid", "()J"]
  expectCall "getegid" (noArg "getegid") [owner, "getegid", "()J"]
  expectCall "getpgrp" (noArg "getpgrp") [owner, "getpgrp", "()I"]
  expectCall "getppid" (noArg "getppid") [owner, "getppid", "()I"]
  expectCall "getpgid" getPgid [owner, "getpgid", "(I)I"]
  expectCall "sysconf" sysconfCall [owner, "sysconf", "(I)J"]
  -- (-) malformed state: a word formal where the void token belongs.
  expectLeft "state-not-token" (mkMod (fs "unsafe" "getuid")
    [MLitArg (NumberLit "word32" "0")] ["word32"] [aBind, stBind] "word32" "x")
  -- (-) wrong result: int32 where word32 is declared for getuid.
  expectLeft "wrong-result" (mkMod (fs "unsafe" "getuid")
    [MVarArg sId] ["int32"] [aBind, stBind] "int32" "x")
  -- (-) missing pid argument on getpgid (token only).
  expectLeft "missing-pid" (mkMod (fs "unsafe" "getpgid")
    [MVarArg sId] ["int32"] [aBind, stBind] "int32" "x")
  -- (-) missing trailing state token on sysconf.
  expectLeft "missing-token" (mkMod (fs "unsafe" "sysconf")
    [zero32] ["int64"] [aBind, stBind] "int64" "x")
  -- (-) safe twin and setter label stay refused (narrow family).
  expectLeft "safe-twin" (mkMod (fs "safe" "getuid")
    [MVarArg sId] ["word32"] [aBind, stBind] "word32" "x")
  expectLeft "setter-label" (mkMod (fs "unsafe" "setuid")
    [zero32, MVarArg sId] [] [aBind, stBind] "lifted" "a")
  putStrLn "JvmProductionIdentity53Check: ok"
