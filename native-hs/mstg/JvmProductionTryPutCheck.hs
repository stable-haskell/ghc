-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned @hs_try_putmvar@ foreign call
-- (T15427), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: exact @ccall unsafe static hs_try_putmvar@ was
--   refused (\"unsupported foreign call or signature
--   @(\\\"ccall\\\",\\\"unsafe\\\",\\\"hs_try_putmvar\\\",[])@\") in the
--   production kernel (delta3122 T15427 compile failure).
-- * Positive: exact @[int32, addr, State#] -> []@ (variable or
--   literal capability) emits the RTS leg
--   @StablePtrOps.hsTryPutMVar(Fiber,int,Object)V@ (owner, method
--   and descriptor in the produced class bytes).
-- * Negative: safe twins, wrong conv, non-function, wrong result
--   reps, missing\/word state token, non-addr carrier, wrong-width
--   capability, literal carrier, wrong arity and the
--   @hs_try_putmvar_with_value@ sibling label all refuse
--   fail-closed.
--
-- Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionTryPutCheck.hs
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
unitName = "main"; moduleName = "TryPutCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
capId, spId, sId :: MstgIdent
capId = loc "cap" 1; spId = loc "sp" 2; sId = loc "s" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> String -> MstgOp
fs conv safety label = MForeignStatic conv safety label True
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    caseBody = MCase scrut (b "ds" resReps 9)
      (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt soloCon) (map (\r -> b "x" [r] 4) resReps)
         (MLit (NumberLit "int" "17"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep "int"]) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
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
stBind, spBind, capBind :: MstgBinder
stBind = b "s" ["void"] 3
spBind = b "sp" ["addr"] 2
capBind = b "cap" ["int32"] 1
liftedSpBind, wideCapBind :: MstgBinder
liftedSpBind = b "sp" ["lifted"] 2
wideCapBind = b "cap" ["int64"] 1
goodArgs :: [MstgArg]
goodArgs = [MVarArg capId, MVarArg spId, MVarArg sId]
goodBinds :: [MstgBinder]
goodBinds = [capBind, spBind, stBind]
mod1 :: String -> String -> [MstgArg] -> [String] -> [MstgBinder]
     -> MstgModule
mod1 safety label args resReps binds =
  mkMod (fs "ccall" safety label) args resReps binds
main :: IO ()
main = do
  -- (+) regression/positive: the T15427 leg, variable capability.
  expectCall "hs_try_putmvar"
    (mod1 "unsafe" "hs_try_putmvar" goodArgs [] goodBinds)
    [ "ghcjvm/rts/StablePtrOps", "hsTryPutMVar"
    , "(Lghcjvm/rts/Fiber;ILjava/lang/Object;)V" ]
  -- (+) literal capability on the exact int32 lane.
  expectCall "hs_try_putmvar-lit-cap"
    (mod1 "unsafe" "hs_try_putmvar"
      [MLitArg (NumberLit "int32" "3"), MVarArg spId, MVarArg sId]
      [] goodBinds)
    [ "ghcjvm/rts/StablePtrOps", "hsTryPutMVar" ]
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "hs_try_putmvar-safe-twin"
    (mod1 "safe" "hs_try_putmvar" goodArgs [] goodBinds)
  expectLeft "hs_try_putmvar-capi" (mkMod (fs "capi" "unsafe" "hs_try_putmvar")
    goodArgs [] goodBinds)
  expectLeft "hs_try_putmvar-nonfunction"
    (mkMod (MForeignStatic "ccall" "unsafe" "hs_try_putmvar" False)
      goodArgs [] goodBinds)
  expectLeft "hs_try_putmvar-wrong-result"
    (mod1 "unsafe" "hs_try_putmvar" goodArgs ["int"] goodBinds)
  expectLeft "hs_try_putmvar-missing-token"
    (mod1 "unsafe" "hs_try_putmvar" [MVarArg capId, MVarArg spId] [] goodBinds)
  expectLeft "hs_try_putmvar-word-token"
    (mod1 "unsafe" "hs_try_putmvar"
      [MVarArg capId, MVarArg spId, MLitArg (NumberLit "word64" "0")]
      [] goodBinds)
  expectLeft "hs_try_putmvar-lifted-carrier"
    (mod1 "unsafe" "hs_try_putmvar" goodArgs [] [capBind, liftedSpBind, stBind])
  expectLeft "hs_try_putmvar-wide-cap"
    (mod1 "unsafe" "hs_try_putmvar" goodArgs [] [wideCapBind, spBind, stBind])
  expectLeft "hs_try_putmvar-literal-carrier"
    (mod1 "unsafe" "hs_try_putmvar"
      [MVarArg capId, MLitArg (NumberLit "int32" "0"), MVarArg sId]
      [] goodBinds)
  expectLeft "hs_try_putmvar-extra-arg"
    (mod1 "unsafe" "hs_try_putmvar" (goodArgs ++ [MVarArg spId]) [] goodBinds)
  expectLeft "hs_try_putmvar-with-value-not-family"
    (mod1 "unsafe" "hs_try_putmvar_with_value" goodArgs [] goodBinds)
  putStrLn "JvmProductionTryPutCheck: ok"
