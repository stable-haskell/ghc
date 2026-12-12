-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the 'foreignFiles' static foreign calls
-- (slot ffifile, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @close@, @dup@, @dup2@, @__hscore_open@,
--   @isatty@, @pipe@, @lockFile@, @unlockFile@ and @access@ were
--   refused as unsupported foreign ops in the production kernel.
-- * Positive: exact @MForeignStatic "ccall" "unsafe" label True@
--   (and the CAPI read/write wrappers) shapes emit the approved
--   RTS legs (owner and descriptor in the produced class bytes).
-- * Negative: malformed state token, wrong result signature,
--   missing trailing token and the safe twins (incl. @access@)
--   refuse fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'foreignFiles' dispatch in 'JvmProductionLower' (not run
-- this wave). Standalone once wired:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionFfifileCheck.hs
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
unitName = "main"; moduleName = "FfifileCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, aId, fId, mId :: MstgIdent
sId = loc "s" 3; aId = loc "a" 1; fId = loc "f" 6; mId = loc "m" 7
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> String -> MstgOp
fs conv safety label = MForeignStatic conv safety label True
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
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) (map (\r -> b "x" [r] 4) resReps) altBody]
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
stBind, fBind, aBind, mBind :: MstgBinder
stBind = b "s" ["void"] 3
fBind = b "f" ["int32"] 6
aBind = b "a" ["addr"] 1
mBind = b "m" ["word16"] 7
zero32, zero64 :: MstgArg
zero32 = MLitArg (NumberLit "int32" "0")
zero64 = MLitArg (NumberLit "word64" "0")
closeM, openM, lockM, pipeM, readM :: MstgModule
closeM = mkMod (fs "ccall" "unsafe" "close") [MVarArg fId, MVarArg sId]
  ["int32"] [fBind, stBind] "int32" "x"
openM = mkMod (fs "ccall" "unsafe" "__hscore_open")
  [MVarArg aId, MVarArg fId, MVarArg mId, MVarArg sId]
  ["int32"] [aBind, fBind, mBind, stBind] "int32" "x"
lockM = mkMod (fs "ccall" "unsafe" "lockFile")
  [zero64, zero64, zero64, zero32, MVarArg sId]
  ["int32"] [aBind, stBind] "int32" "x"
pipeM = mkMod (fs "ccall" "unsafe" "pipe") [MVarArg aId, MVarArg sId]
  ["int32"] [aBind, stBind] "int32" "x"
readM = mkMod (fs "capi" "unsafe"
    "ghczuwrapperZC23ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCread")
  [MVarArg fId, MVarArg aId, zero64, MVarArg sId]
  ["int64"] [fBind, aBind, stBind] "int64" "x"
main :: IO ()
main = do
  -- (+) regression/positive: owner and descriptor of each leg.
  expectCall "close" closeM ["ghcjvm/rts/PosixFdOps", "close", "(J)I"]
  expectCall "open" openM
    ["ghcjvm/rts/PosixFdOps", "open", "(Lghcjvm/rts/Addr;JJ)I"]
  expectCall "lockFile" lockM
    ["ghcjvm/rts/PosixFdTable", "lockFile", "(IJJI)I"]
  expectCall "pipe" pipeM
    ["ghcjvm/rts/PosixFdOps", "pipe", "(Lghcjvm/rts/Addr;)I"]
  expectCall "read" readM
    ["ghcjvm/rts/PosixFdOps", "read", "(JLghcjvm/rts/Addr;J)J"]
  expectCall "access" (mkMod (fs "ccall" "unsafe" "access")
    [MVarArg aId, zero32, MVarArg sId]
    ["int32"] [aBind, fBind, stBind] "int32" "x")
    ["ghcjvm/rts/PosixFdOps", "access", "(Lghcjvm/rts/Addr;J)I"]
  -- (-) malformed state: a word formal where the void token belongs.
  expectLeft "state-not-token" (mkMod (fs "ccall" "unsafe" "close")
    [zero32, zero32] ["int32"] [fBind, stBind] "int32" "x")
  -- (-) wrong signature: word64 result where int32 is declared.
  expectLeft "wrong-result" (mkMod (fs "ccall" "unsafe" "close")
    [MVarArg fId, MVarArg sId] ["word64"] [fBind, stBind] "word64" "x")
  -- (-) missing trailing state token.
  expectLeft "missing-token" (mkMod (fs "ccall" "unsafe" "close")
    [MVarArg fId] ["int32"] [fBind, stBind] "int32" "x")
  -- Safe open uses a suspendable request. Access remains unsafe-only.
  expectCall "safe-open" (mkMod (fs "ccall" "safe" "__hscore_open")
    [MVarArg aId, MVarArg fId, MVarArg mId, MVarArg sId]
    ["int32"] [aBind, fBind, mBind, stBind] "int32" "x")
    ["ghcjvm/rts/OpenRequestOps", "openSafe", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;JJ)I"]
  expectLeft "access-safe" (mkMod (fs "ccall" "safe" "access")
    [MVarArg aId, zero32, MVarArg sId]
    ["int32"] [aBind, fBind, stBind] "int32" "x")
  putStrLn "JvmProductionFfifileCheck: ok"
