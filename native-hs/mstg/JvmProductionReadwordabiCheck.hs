-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for literal @Addr#@ carriers of addr loads
-- (slot readwordabi, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @readWord32OffAddr#@ over the pinned
--   @enabled_capabilities@ data label at @0@ (probe22's
--   @getNumCapabilities1@ \/ @ioManagerCapabilitiesChanged2@
--   shape) refused with "addr load carrier ... must be a
--   variable".
-- * Positive: that carrier emits the calling fiber's scheduler
--   cell (@Scheduler.enabledCapabilitiesOf@) into the same
--   @Addr.readWideCharOff@ load, in multi-scrutinee and tail
--   position; variable and @nullAddr#@ carriers keep working.
-- * Negative: numeric carriers, unpinned labels, a mislabelled
--   @enabled_capabilities@, an unplanned @$lit@ string carrier,
--   and wrong result reps refuse fail-closed. The @RtsFlags@
--   label is not widened to this family.
--
-- Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionReadwordabiCheck.hs (not run this wave).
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
unitName = "main"; moduleName = "ReadwordabiCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidGlobal :: MstgIdent
voidGlobal = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
aId, iId, fId :: MstgIdent
aId = loc "a" 1; iId = loc "i" 3; fId = loc "f" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
enabledCaps :: MstgArg
enabledCaps = MLitArg (LabelLit "enabled_capabilities" "data")
stdArgs :: [MstgBinder]
stdArgs = [b "a" ["addr"] 1, b "i" ["int"] 3]
mkMod :: MstgExpr -> [String] -> MstgModule
mkMod body res = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] stdArgs body
        (Just (map MstgRep res)) Nothing)
-- | @entry a i -> case prim args of MkSolo# f -> f@ (multi scrutinee).
readMod :: String -> String -> [MstgArg] -> MstgModule
readMod prim rep args = mkMod body [rep]
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 5] (MVar fId)]
-- | @entry a i -> prim args@ (tail position).
tailMod :: String -> String -> [MstgArg] -> MstgModule
tailMod prim rep args = mkMod (MOp (MPrimOp prim) args [MstgRep rep] Nothing)
  [rep]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> [String] -> Either String ProductionProgram -> IO ()
expectCall label needles res = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
schedLoad :: [String]
schedLoad = [ "ghcjvm/rts/Scheduler", "enabledCapabilitiesOf"
  , "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/Addr;"
  , "ghcjvm/rts/Addr", "readWideCharOff", "(J)J" ]
stateArgs :: MstgArg -> [MstgArg]
stateArgs carrier = [carrier, intL "0", MVarArg voidGlobal]
main :: IO ()
main = do
  -- Regression (+): the exact probe22 corpus shape, multi and tail.
  expectCall "enabled-multi" schedLoad
    (runMod (readMod "readWord32OffAddr#" "word32" (stateArgs enabledCaps)))
  expectCall "enabled-tail" schedLoad
    (runMod (tailMod "readWord32OffAddr#" "word32" (stateArgs enabledCaps)))
  -- Positive: pure twin, variable carrier, and nullAddr carrier.
  expectCall "enabled-index" schedLoad
    (runMod (readMod "indexWord32OffAddr#" "word32"
      [enabledCaps, intL "0"]))
  expectCall "variable-carrier" ["readWideCharOff", "(J)J"]
    (runMod (readMod "readWord32OffAddr#" "word32"
      [MVarArg aId, MVarArg iId, MVarArg voidGlobal]))
  expectCall "null-carrier" ["nullAddr", "readWideCharOff"]
    (runMod (readMod "readWord32OffAddr#" "word32"
      (stateArgs (MLitArg NullAddrLit))))
  -- Negative: no dummy carrier is ever fabricated.
  expectLeft "numeric-carrier"
    (runMod (readMod "readWord32OffAddr#" "word32" (stateArgs (intL "1"))))
    "addr load carrier"
  expectLeft "other-data-label"
    (runMod (readMod "readWord32OffAddr#" "word32"
      (stateArgs (MLitArg (LabelLit "hs_bytestring_lower_hex_table" "data")))))
    "addr load carrier"
  expectLeft "rtsflags-not-widened"
    (runMod (readMod "readWord32OffAddr#" "word32"
      (stateArgs (MLitArg (LabelLit "RtsFlags" "data")))))
    "addr load carrier"
  expectLeft "enabled-as-function"
    (runMod (readMod "readWord32OffAddr#" "word32"
      (stateArgs (MLitArg (LabelLit "enabled_capabilities" "function")))))
    "addr load carrier"
  expectLeft "unplanned-string-carrier"
    (runMod (readMod "readWord32OffAddr#" "word32"
      (stateArgs (MLitArg (StringLit "caps")))))
    "string literal has no planned"
  expectLeft "enabled-wrong-reps"
    (runMod (readMod "readWord32OffAddr#" "word" (stateArgs enabledCaps)))
    "addr load result reps"
  putStrLn "JvmProductionReadwordabiCheck: ok"
