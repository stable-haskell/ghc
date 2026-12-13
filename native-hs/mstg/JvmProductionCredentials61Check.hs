-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the unix credential-setter static foreign calls
-- (slot credentials61, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @setuid@/@seteuid@/@setgid@/@setegid@/@setgroups@
--   were refused as unsupported foreign ops in the production
--   kernel (final54 BIND rows).
-- * Positive: exact @MForeignStatic "ccall" "unsafe" label True@
--   shapes emit the approved @PosixCredentialOps@ legs (owner and
--   descriptor in the produced class bytes). No generated program
--   is run; no credential is changed by this check.
-- * Negative: safe twin, wrong result rep, int32 id formal where
--   word32 belongs, missing id argument, and missing trailing
--   state token refuse fail-closed.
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
unitName = "main"; moduleName = "Credentials61Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, pId, aId, uId :: MstgIdent
sId = loc "s" 3; pId = loc "n" 5; aId = loc "a" 1; uId = loc "u" 6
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
stBind, pBind, aBind, uBind :: MstgBinder
stBind = b "s" ["void"] 3
pBind = b "n" ["int32"] 5
aBind = b "a" ["addr"] 1
uBind = b "u" ["word32"] 6
owner :: String
owner = "ghcjvm/rts/PosixCredentialOps"
idSetter :: String -> MstgModule
idSetter label = mkMod (fs "unsafe" label) [MVarArg uId, MVarArg sId]
  ["int32"] [uBind, stBind] "int32" "x"
groupsSetter :: MstgModule
groupsSetter = mkMod (fs "unsafe" "setgroups")
  [MVarArg pId, MVarArg aId, MVarArg sId]
  ["int32"] [pBind, aBind, stBind] "int32" "x"
main :: IO ()
main = do
  -- (+) regression/positive: owner and descriptor of each leg.
  expectCall "setuid" (idSetter "setuid") [owner, "setuid", "(J)I"]
  expectCall "seteuid" (idSetter "seteuid") [owner, "seteuid", "(J)I"]
  expectCall "setgid" (idSetter "setgid") [owner, "setgid", "(J)I"]
  expectCall "setegid" (idSetter "setegid") [owner, "setegid", "(J)I"]
  expectCall "setgroups" groupsSetter [owner, "setgroups", "(ILghcjvm/rts/Addr;)I"]
  -- (-) safe twin stays refused (ccall unsafe only).
  expectLeft "safe-twin" (mkMod (fs "safe" "setuid")
    [MVarArg uId, MVarArg sId] ["int32"] [uBind, stBind] "int32" "x")
  -- (-) wrong result rep: word32 where int32 is declared.
  expectLeft "wrong-result" (mkMod (fs "unsafe" "setuid")
    [MVarArg uId, MVarArg sId] ["word32"] [uBind, stBind] "word32" "x")
  -- (-) int32 id formal where the word32 lane belongs.
  expectLeft "int32-id" (mkMod (fs "unsafe" "seteuid")
    [MVarArg pId, MVarArg sId] ["int32"] [pBind, stBind] "int32" "x")
  -- (-) missing id argument (state token only).
  expectLeft "missing-id" (mkMod (fs "unsafe" "setgid")
    [MVarArg sId] ["int32"] [stBind] "int32" "x")
  -- (-) missing trailing state token on setgroups.
  expectLeft "missing-token" (mkMod (fs "unsafe" "setgroups")
    [MVarArg pId, MVarArg aId] ["int32"] [pBind, aBind] "int32" "x")
  putStrLn "JvmProductionCredentials61Check: ok"
