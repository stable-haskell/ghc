-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix Env foreign family (slot
-- env57, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @_NSGetEnviron@, @setenv@ and the three mangled
--   @capi@ @unsetenv@ wrappers were refused as unsupported foreign
--   ops in the production kernel (final54 Env failures); the
--   @GHC.Internal.System.Environment.Blank@ @capi@ @unsetenv@
--   wrapper was likewise refused by the installed production
--   compiler (probe52: @capi unsafe@ mangled label, @[addr]@
--   plus state token, @int32@ result, in @c_unsetenv@).
-- * Positive: exact @MForeignStatic@ shapes emit the approved
--   @EnvOps@ legs — @nsGetEnviron@ @()Lghcjvm/rts/Addr;@ (the
--   @char***@ indirection slot), @setenv@
--   @(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)I@ (long overwrite lane),
--   each @unsetenv@ wrapper @(Lghcjvm/rts/Addr;)I@.
-- * Negative: wrong result signature, missing state token, missing
--   overwrite/name argument, @safe@ twin, @ccall@ twin of a @capi@
--   wrapper, and the plain @unsetenv@ label refuse fail-closed.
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
unitName = "main"; moduleName = "Env57Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId :: MstgIdent
sId = loc "s" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder]
      -> String -> MstgModule
mkMod conv safety label args resReps entryArgs entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MForeignStatic conv safety label True) args
      (map MstgRep resReps) Nothing
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt (if null resReps then soloCon { miName = "(##)" } else soloCon)) (map (\r -> b "x" [r] 4) resReps) (MVar (loc "x" 4))]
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
stBind, aBind, nBind, vBind, oBind :: MstgBinder
stBind = b "s" ["void"] 3
aBind = b "a" ["lifted"] 1
nBind = b "nm" ["addr"] 11
vBind = b "val" ["addr"] 12
oBind = b "ov" ["int32"] 13
lit1 :: MstgArg
lit1 = MLitArg (NumberLit "int32" "1")
owner :: String
owner = "ghcjvm/rts/EnvOps"
firstUnsetWrapper :: String
firstUnsetWrapper =
  "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziEnvZCunsetenv"
blankUnsetWrapper :: String
blankUnsetWrapper =
  "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziSystemziEnvironmentziBlankZCunsetenv"
unsetWrappers :: [String]
unsetWrappers =
  [ firstUnsetWrapper
  , "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziEnvziByteStringZCunsetenv"
  , "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziEnvziPosixStringZCunsetenv"
  , blankUnsetWrapper ]
nsGetEnvironCall, setenvCall :: MstgModule
nsGetEnvironCall = mkMod "ccall" "unsafe" "_NSGetEnviron"
  [MVarArg sId] ["addr"] [aBind, stBind] "addr"
setenvCall = mkMod "ccall" "unsafe" "setenv"
  [MVarArg (loc "nm" 11), MVarArg (loc "val" 12), lit1, MVarArg sId]
  ["int32"] [nBind, vBind, oBind, stBind] "int32"
unsetCall :: String -> MstgModule
unsetCall label = mkMod "capi" "unsafe" label
  [MVarArg (loc "nm" 11), MVarArg sId] ["int32"] [nBind, stBind] "int32"
main :: IO ()
main = do
  -- (+) regression/positive: owner and descriptor of each leg.
  expectCall "nsGetEnviron" nsGetEnvironCall
    [owner, "nsGetEnviron", "()Lghcjvm/rts/Addr;"]
  expectCall "setenv" setenvCall
    [owner, "setenv", "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)I"]
  mapM_ (\l -> expectCall ("unsetenv:" ++ l) (unsetCall l)
    [owner, "unsetenv", "(Lghcjvm/rts/Addr;)I"]) unsetWrappers
  -- (-) wrong result: int32 where addr is declared for _NSGetEnviron.
  expectLeft "wrong-result" (mkMod "ccall" "unsafe" "_NSGetEnviron"
    [MVarArg sId] ["int32"] [aBind, stBind] "int32")
  -- (-) missing trailing state token on setenv.
  expectLeft "missing-token" (mkMod "ccall" "unsafe" "setenv"
    [MVarArg (loc "nm" 11), MVarArg (loc "val" 12), lit1]
    ["int32"] [nBind, vBind, oBind, stBind] "int32")
  -- (-) missing overwrite argument on setenv (token only after name/val).
  expectLeft "missing-overwrite" (mkMod "ccall" "unsafe" "setenv"
    [MVarArg (loc "nm" 11), MVarArg (loc "val" 12), MVarArg sId]
    ["int32"] [nBind, vBind, oBind, stBind] "int32")
  -- (-) missing name argument on unsetenv (token only).
  expectLeft "missing-name" (mkMod "capi" "unsafe" firstUnsetWrapper
    [MVarArg sId] ["int32"] [nBind, stBind] "int32")
  -- (-) safe twin and ccall twin of a capi wrapper stay refused.
  expectLeft "safe-twin" (mkMod "ccall" "safe" "setenv"
    [MVarArg (loc "nm" 11), MVarArg (loc "val" 12), lit1, MVarArg sId]
    ["int32"] [nBind, vBind, oBind, stBind] "int32")
  expectLeft "ccall-twin" (mkMod "ccall" "unsafe" firstUnsetWrapper
    [MVarArg (loc "nm" 11), MVarArg sId] ["int32"] [nBind, stBind] "int32")
  -- (-) plain unsetenv label (pre-POSIX void spelling) stays refused.
  expectLeft "plain-unsetenv" (mkMod "ccall" "unsafe" "unsetenv"
    [MVarArg (loc "nm" 11), MVarArg sId] ["int32"] [nBind, stBind] "int32")
  -- (-) Blank twins stay refused: ccall/safe spellings and a
  -- missing name argument on the exact Blank capi wrapper.
  expectLeft "blank-ccall-twin" (mkMod "ccall" "unsafe" blankUnsetWrapper
    [MVarArg (loc "nm" 11), MVarArg sId] ["int32"] [nBind, stBind] "int32")
  expectLeft "blank-safe-twin" (mkMod "capi" "safe" blankUnsetWrapper
    [MVarArg (loc "nm" 11), MVarArg sId] ["int32"] [nBind, stBind] "int32")
  expectLeft "blank-missing-name" (mkMod "capi" "unsafe" blankUnsetWrapper
    [MVarArg sId] ["int32"] [nBind, stBind] "int32")
  putStrLn "JvmProductionEnv57Check: ok"
