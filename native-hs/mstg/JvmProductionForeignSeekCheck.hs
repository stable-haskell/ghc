-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the seek/path foreign family (slot ffiseek, Goal
-- 0037), through the public emitter only ('lowerProductionArchive'):
--
-- * Regression: @lseek@, @access@, @chmod@, @creat@, @umask@,
--   @mkfifo@, @utime@ and @link@ were refused as unsupported
--   foreign ops in the production kernel.
-- * Positive: exact @MForeignStatic@ shapes emit the approved
--   RTS legs (owner and descriptor in the produced class bytes);
--   @link@ emits the decoded-path leg.
-- * Negative: safe twin, wrong conv, wrong result rep, non-token
--   state, SEEK-constant wrapper and short @link@ arity refuse.
--
-- Integration note: positives require the integrator hookup of
-- 'foreignSeek' \/ 'lowerForeignSeek' dispatch in
-- 'JvmProductionLower' (not run this wave). Standalone once wired:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionForeignSeekCheck.hs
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
unitName = "main"; moduleName = "ForeignSeekCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, aId, a2Id, fId, mId, oId, wId :: MstgIdent
sId = loc "s" 3; aId = loc "a" 1; a2Id = loc "b" 2; fId = loc "f" 6
mId = loc "m" 7; oId = loc "o" 8; wId = loc "w" 10
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> String -> MstgOp
fs conv safety label = MForeignStatic conv safety label True
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> String
      -> MstgModule
mkMod op args resReps entryArgs altRet = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgTyCons = [], mstgExternals = [], mstgDataCons = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    altBody = MVar (loc "x" 4)
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) (map (\r -> b "x" [r] 4) resReps) altBody]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep altRet]) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd)
    (prodClasses prog)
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
stB, aB, a2B, fB, mB, oB, wB :: MstgBinder
stB = b "s" ["void"] 3; aB = b "a" ["addr"] 1; a2B = b "b" ["addr"] 2
fB = b "f" ["int32"] 6; mB = b "m" ["word16"] 7; oB = b "o" ["int64"] 8
wB = b "w" ["int32"] 10
sArg, aArg, a2Arg, fArg, mArg, oArg, wArg :: MstgArg
sArg = MVarArg sId; aArg = MVarArg aId; a2Arg = MVarArg a2Id
fArg = MVarArg fId; mArg = MVarArg mId; oArg = MVarArg oId
wArg = MVarArg wId
lseekLbl, mkfifoLbl, utimeLbl, seekSetLbl :: String
lseekLbl = "ghczuwrapperZC19ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZClseek"
mkfifoLbl = "ghczuwrapperZC14ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCmkfifo"
utimeLbl = "ghczuwrapperZC18ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCutime"
seekSetLbl = "ghczuwrapperZC1ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCSEEKzuSET"
main :: IO ()
main = do
  -- (+) regression/positive: owner and descriptor of each leg.
  expectCall "lseek" (mkMod (fs "capi" "unsafe" lseekLbl)
    [fArg, oArg, wArg, sArg] ["int64"] [fB, oB, wB, stB] "int64")
    ["ghcjvm/rts/PosixFdOps", "lseek", "(JJJ)J"]
  expectCall "access" (mkMod (fs "ccall" "unsafe" "access")
    [aArg, fArg, sArg] ["int32"] [aB, fB, stB] "int32")
    ["ghcjvm/rts/PosixFdOps", "access", "(Lghcjvm/rts/Addr;J)I"]
  expectCall "chmod" (mkMod (fs "ccall" "unsafe" "chmod")
    [aArg, mArg, sArg] ["int32"] [aB, mB, stB] "int32")
    ["ghcjvm/rts/PosixFdOps", "chmod", "(Lghcjvm/rts/Addr;J)I"]
  expectCall "creat" (mkMod (fs "ccall" "unsafe" "creat")
    [aArg, mArg, sArg] ["int32"] [aB, mB, stB] "int32")
    ["ghcjvm/rts/PosixFdOps", "creat", "(Lghcjvm/rts/Addr;J)I"]
  expectCall "umask" (mkMod (fs "ccall" "unsafe" "umask")
    [mArg, sArg] ["word16"] [mB, stB] "word16")
    ["ghcjvm/rts/PosixFdOps", "umask", "(J)I"]
  expectCall "mkfifo" (mkMod (fs "capi" "unsafe" mkfifoLbl)
    [aArg, mArg, sArg] ["int32"] [aB, mB, stB] "int32")
    ["ghcjvm/rts/PosixFdOps", "mkfifo", "(Lghcjvm/rts/Addr;J)I"]
  expectCall "utime" (mkMod (fs "capi" "unsafe" utimeLbl)
    [aArg, a2Arg, sArg] ["int32"] [aB, a2B, stB] "int32")
    ["ghcjvm/rts/PosixFdOps", "utime", "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"]
  expectCall "link" (mkMod (fs "ccall" "unsafe" "link")
    [aArg, a2Arg, sArg] ["int32"] [aB, a2B, stB] "int32")
    [ "ghcjvm/rts/CStringOps", "decodeCString"
    , "(Lghcjvm/rts/Addr;)Ljava/lang/String;"
    , "ghcjvm/rts/DirectoryAndProcessOps", "linkPath"
    , "(Ljava/lang/String;Ljava/lang/String;)I" ]
  -- (-) safe twin, wrong conv, wrong result, bad token refuse.
  expectLeft "safe-access" (mkMod (fs "ccall" "safe" "access")
    [aArg, fArg, sArg] ["int32"] [aB, fB, stB] "int32")
  expectLeft "ccall-lseek" (mkMod (fs "ccall" "unsafe" lseekLbl)
    [fArg, oArg, wArg, sArg] ["int64"] [fB, oB, wB, stB] "int64")
  expectLeft "lseek-result" (mkMod (fs "capi" "unsafe" lseekLbl)
    [fArg, oArg, wArg, sArg] ["int32"] [fB, oB, wB, stB] "int32")
  expectLeft "bad-state" (mkMod (fs "ccall" "unsafe" "access")
    [aArg, fArg, aArg] ["int32"] [aB, fB, stB] "int32")
  -- (-) SEEK-constant wrappers and short link arity refuse.
  expectLeft "seek-set-wrong-convention" (mkMod (fs "ccall" "unsafe" seekSetLbl)
    [sArg] ["int32"] [stB] "int32")
  expectLeft "short-link" (mkMod (fs "ccall" "unsafe" "link")
    [aArg, sArg] ["int32"] [aB, stB] "int32")
  putStrLn "JvmProductionForeignSeekCheck: ok"
