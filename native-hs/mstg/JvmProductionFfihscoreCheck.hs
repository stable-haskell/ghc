-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the hscore open-flag family ('lowerHscoreFlags'
-- in 'JvmProductionLower') through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @__hscore_o_excl@\/@__hscore_o_trunc@\/
--   @__hscore_o_binary@ refused fail-closed before the family
--   existed (probe22 FAILs 61\/97\/100\/101).
-- * Positive: the three pinned @ccall unsafe static (void#) ->
--   int32@ consts emit the exact @PosixOpenFlags@ method leg, in
--   tail position and as a single-word case scrutinee.
-- * Negative: wrong conv\/safety\/function-flag, wrong result
--   reps, wrong arity, and a non-token state argument all refuse;
--   out-of-family labels and the primop spelling stay refused.
-- Integration note: positives need the integrator hookup of
-- 'lowerHscoreFlags' at the @MOp@ callsites (not run this wave).
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "FfihscoreCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
fId, sId :: MstgIdent
fId = loc "f" 7; sId = loc "s" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
mkMod :: MstgExpr -> [String] -> MstgModule
mkMod body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
          (MClosure "reentrant" "dont-care" [] [b "s" ["void"] 3] body
            (Just (map MstgRep entryRes)) Nothing)
mkTail :: MstgOp -> [MstgArg] -> [String] -> MstgModule
mkTail op args resReps =
  mkMod (MOp op args (map MstgRep resReps) Nothing) resReps
mkSingle :: MstgOp -> [MstgArg] -> [String] -> MstgModule
mkSingle op args resReps =
  mkMod (MCase (MOp op args (map MstgRep resReps) Nothing)
    (b "ds" resReps 9) (MMultiAlt 1)
    [MstgAlt (MDataAlt soloCon) [b "f" resReps 7] (MVar fId)]) resReps
run :: MstgModule -> Either String ProductionProgram
run moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd)
    (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectBytes :: String -> Either String ProductionProgram -> [String] -> IO ()
expectBytes label res needles = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
foreignOp :: String -> String -> String -> Bool -> MstgOp
foreignOp conv safety label isFn = MForeignStatic conv safety label isFn
unsafeStatic :: String -> MstgOp
unsafeStatic label = foreignOp "ccall" "unsafe" label True
voidArg :: MstgArg
voidArg = MVarArg sId
flagLeg :: String -> [String]
flagLeg meth = ["ghcjvm/rts/PosixOpenFlags", meth, "()I"]
main :: IO ()
main = do
  -- (+) regression/positive: tail and single-word scrutinee forms.
  expectBytes "excl-tail"
    (run (mkTail (unsafeStatic "__hscore_o_excl") [voidArg] ["int32"]))
    (flagLeg "oExcl")
  expectBytes "trunc-tail"
    (run (mkTail (unsafeStatic "__hscore_o_trunc") [voidArg] ["int32"]))
    (flagLeg "oTrunc")
  expectBytes "binary-tail"
    (run (mkTail (unsafeStatic "__hscore_o_binary") [voidArg] ["int32"]))
    (flagLeg "oBinary")
  expectBytes "excl-single"
    (run (mkSingle (unsafeStatic "__hscore_o_excl") [voidArg] ["int32"]))
    (flagLeg "oExcl")
  expectBytes "trunc-single"
    (run (mkSingle (unsafeStatic "__hscore_o_trunc") [voidArg] ["int32"]))
    (flagLeg "oTrunc")
  -- (-) wrong safety, convention, and function flag.
  expectLeft "excl-safe"
    (run (mkTail (foreignOp "ccall" "safe" "__hscore_o_excl" True)
      [voidArg] ["int32"])) "ccall unsafe static"
  expectLeft "trunc-capi"
    (run (mkTail (foreignOp "capi" "unsafe" "__hscore_o_trunc" True)
      [voidArg] ["int32"])) "ccall unsafe static"
  expectLeft "binary-notfn"
    (run (mkTail (foreignOp "ccall" "unsafe" "__hscore_o_binary" False)
      [voidArg] ["int32"])) "ccall unsafe static"
  -- (-) wrong result reps, arity, and state argument.
  expectLeft "excl-int-reps"
    (run (mkTail (unsafeStatic "__hscore_o_excl") [voidArg] ["int"]))
    "result reps"
  expectLeft "trunc-word-reps"
    (run (mkSingle (unsafeStatic "__hscore_o_trunc") [voidArg] ["word32"]))
    "result reps"
  expectLeft "binary-noargs"
    (run (mkTail (unsafeStatic "__hscore_o_binary") [] ["int32"])) "arity"
  expectLeft "excl-twoargs"
    (run (mkTail (unsafeStatic "__hscore_o_excl") [voidArg, voidArg]
      ["int32"])) "arity"
  expectLeft "excl-litstate"
    (run (mkTail (unsafeStatic "__hscore_o_excl")
      [MLitArg (NumberLit "int32" "0")] ["int32"])) "State#"
  -- (-) out-of-family label and primop spelling stay refused.
  expectLeft "sync-outside"
    (run (mkTail (unsafeStatic "__hscore_o_sync") [voidArg] ["int32"])) ""
  expectLeft "excl-primop"
    (run (mkTail (MPrimOp "__hscore_o_excl") [voidArg] ["int32"])) ""
  putStrLn "JvmProductionFfihscoreCheck: ok"
