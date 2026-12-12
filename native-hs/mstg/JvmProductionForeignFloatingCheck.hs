-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for foreign-floating intrinsics in
-- 'JvmProductionLower' (slot @foreignFloating@, Goal 0037), through
-- the public emitter only: 'lowerProductionArchive' over an
-- entryless one-bind closure module whose body is a single
-- @MForeignStatic "ccall" "unsafe" label True@. No helper exports
-- are used.
--
-- * Regression (exact pre-fix case): @isFloatNaN float void -> int@
--   (and kin) refused as an unsupported foreign call, since the
--   classifier renders had no production leg.
-- * Positive: all fourteen admitted labels emit (Right) carrying
--   the exact RTS owner, method name and descriptor in the class
--   bytes: classifiers @(J)J@ on the raw-bits lane, encode-double
--   @(JJ)D@, @rintDouble@ @(D)D@, @rintFloat@ @(F)F@.
-- * Negative: malformed state token, wrong operand or result
--   signature, surplus operands, wrong safety and invented labels
--   refuse fail-closed (Left).
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionForeignFloatingCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, modName :: String
unitName = "main"; modName = "ForeignFloatingCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just modName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> String -> MstgBinder
binder i rep = MstgBinder i [MstgRep rep] Nothing
xId, yId, sId :: MstgIdent
xId = loc "x" 0; yId = loc "y" 1; sId = loc "s" 2
xA, yA, sA :: MstgArg
xA = MVarArg xId; yA = MVarArg yId; sA = MVarArg sId
-- | Entryless closure: value binders @reps@, trailing @void@ state
-- binder, body one foreign-static call with the given result rep.
mkMod :: String -> String -> [MstgBinder] -> [MstgArg] -> String -> MstgModule
mkMod safety label argsBinders args resultRep = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (binder (top "entry") resultRep)
      (MClosure "reentrant" "dont-care" [] argsBinders
        (MOp (MForeignStatic "ccall" safety label True) args
          [MstgRep resultRep] Nothing)
        (Just [MstgRep resultRep]) Nothing)
run :: MstgModule -> Either String [Word8]
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (concatMap (BS.unpack . snd) classes)
hasUtf8 :: String -> [Word8] -> Bool
hasUtf8 needle bytes =
  map ((fromIntegral . ord) :: Char -> Word8) needle `isInfixOf` bytes
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectOk :: String -> MstgModule -> [String] -> IO ()
expectOk label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right bytes -> mapM_ (\n -> unless (hasUtf8 n bytes)
    (failCheck (label ++ " emitted no '" ++ n ++ "'"))) needles
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
binders :: [String] -> [MstgBinder]
binders reps = zipWith binder [xId, yId, xId] reps ++ [binder sId "void"]
varArgs :: Int -> [MstgArg]
varArgs n = take n [xA, yA, xA] ++ [sA]
-- | (label, operand reps, result rep, owner, method, descriptor)
positives :: [(String, [String], String, String, String, String)]
positives =
  [ ("isFloatDenormalized", ["float"], "int", "FloatClassifyOps", "isFloatDenormalized", "(J)J")
  , ("isFloatFinite", ["float"], "int", "FloatClassifyOps", "isFloatFinite", "(J)J")
  , ("isFloatInfinite", ["float"], "int", "FloatClassifyOps", "isFloatInfinite", "(J)J")
  , ("isFloatNaN", ["float"], "int", "FloatClassifyOps", "isFloatNaN", "(J)J")
  , ("isFloatNegativeZero", ["float"], "int", "FloatClassifyOps", "isFloatNegativeZero", "(J)J")
  , ("isDoubleDenormalized", ["double"], "int", "DoubleClassifyOps", "isDoubleDenormalized", "(J)J")
  , ("isDoubleFinite", ["double"], "int", "DoubleClassifyOps", "isDoubleFinite", "(J)J")
  , ("isDoubleInfinite", ["double"], "int", "DoubleClassifyOps", "isDoubleInfinite", "(J)J")
  , ("isDoubleNaN", ["double"], "int", "DoubleClassifyOps", "isDoubleNaN", "(J)J")
  , ("isDoubleNegativeZero", ["double"], "int", "DoubleClassifyOps", "isDoubleNegativeZero", "(J)J")
  , ("__int_encodeDouble", ["int", "int"], "double", "PrimFloatEncodeOps", "intEncodeDouble", "(JJ)D")
  , ("__word_encodeDouble", ["word", "int"], "double", "PrimFloatEncodeOps", "wordEncodeDouble", "(JJ)D")
  , ("rintDouble", ["double"], "double", "PrimFloatEncodeOps", "rintDouble", "(D)D")
  , ("rintFloat", ["float"], "float", "PrimFloatEncodeOps", "rintFloat", "(F)F")
  ]
main :: IO ()
main = do
  -- (+) exact pre-fix case and kin: every admitted label emits its
  -- exact RTS owner, method name and descriptor.
  mapM_ (\(label, reps, resRep, owner, method, desc) ->
    expectOk label
      (mkMod "unsafe" label (binders reps) (varArgs (length reps)) resRep)
      [owner, method, desc])
    positives
  -- (-) malformed state token: trailing operand is not the void
  -- state arg, and the state arg is missing entirely.
  expectLeft "isFloatNaN nonvoid-state"
    (mkMod "unsafe" "isFloatNaN" [binder xId "float"] [xA, xA] "int")
  expectLeft "isFloatNaN missing-state"
    (mkMod "unsafe" "isFloatNaN" [binder xId "float"] [xA] "int")
  -- (-) wrong signature: operand rep, result rep, surplus operand.
  expectLeft "isFloatNaN int-operand"
    (mkMod "unsafe" "isFloatNaN" (binders ["int"]) (varArgs 1) "int")
  expectLeft "isFloatNaN double-result"
    (mkMod "unsafe" "isFloatNaN" (binders ["float"]) (varArgs 1) "double")
  expectLeft "rintDouble float-operand"
    (mkMod "unsafe" "rintDouble" (binders ["float"]) (varArgs 1) "double")
  expectLeft "__word_encodeDouble swapped"
    (mkMod "unsafe" "__word_encodeDouble" (binders ["int", "word"]) (varArgs 2) "double")
  expectLeft "isDoubleNaN surplus-operand"
    (mkMod "unsafe" "isDoubleNaN" (binders ["double", "double"]) (varArgs 2) "int")
  -- (-) wrong safety and invented label fail closed.
  expectLeft "isFloatNaN safe"
    (mkMod "safe" "isFloatNaN" (binders ["float"]) (varArgs 1) "int")
  expectLeft "invented label"
    (mkMod "unsafe" "isFloatFinite2" (binders ["float"]) (varArgs 1) "int")
  putStrLn "JvmProductionForeignFloatingCheck: ok"
