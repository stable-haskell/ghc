-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the @foreignPackageBytes@ static foreign calls
-- (slot textffi49, Goal 0037) through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: pinned bytestring @fps_*@/@sbs_elem_index@, text
--   @_hs_text_*@ and @bytestring_is_valid_utf8@ statics were refused.
-- * Positive: each exact shape emits its RTS leg in the class bytes;
--   object lanes take both @Ptr@ (@addr@) and @ByteArray#@ shapes.
-- * Negative: wrong results/safety/convention/flag, missing token or
--   byte, @addr@ for @ByteArray@, @lifted@ object lanes, unknown
--   labels refuse fail-closed.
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
unitName = "main"; moduleName = "Textffi49Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent; voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
pId, qId, baId, nId, wId, tId :: MstgIdent
pId = loc "p" 0; qId = loc "q" 1; baId = loc "ba" 2; nId = loc "n" 3
wId = loc "w" 4; tId = loc "t" 6
rwId :: MstgIdent; rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pB, qB, baB, nB, wB, tB :: MstgBinder
pB = b "p" ["addr"] 0; qB = b "q" ["addr"] 1; baB = b "ba" ["unlifted"] 2
nB = b "n" ["word64"] 3; wB = b "w" ["word8"] 4; tB = b "t" ["lifted"] 6
pA, qA, baA, nA, wA, tA, rwA :: MstgArg
pA = MVarArg pId; qA = MVarArg qId; baA = MVarArg baId; nA = MVarArg nId
wA = MVarArg wId; tA = MVarArg tId; rwA = MVarArg rwId
baseMod :: MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseMod body resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon (MstgIdent (Just "ghc-internal")
      (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing) 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body (Just resReps) Nothing)
mkTail :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail op args resReps entry =
  baseMod (MOp op args (map MstgRep resReps) Nothing) (map MstgRep resReps) entry
mkVoid :: MstgOp -> [MstgArg] -> [MstgBinder] -> MstgModule
mkVoid op args entry = baseMod body [MstgRep "int"] entry
  where
    scrut = MOp op args [] Nothing
    body = MCase scrut (b "ds" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt voidCon) [] (MLit (NumberLit "int" "41"))]
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFun = MForeignStatic conv safety label isFun
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> String -> IO ()
expectCall label moduled owner meth desc = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 ("ghcjvm/rts/" ++ owner) prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth ++ " " ++ desc))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  let bs = "ByteStringPrimitives"; tx = "TextPrimitives"; u8 = "Utf8Primitives"
      ad = "Lghcjvm/rts/Addr;"; ba = "Lghcjvm/rts/ByteArray;"; ob = "Ljava/lang/Object;"
  -- (+) regression/positive: exact pinned shapes per label.
  expectCall "fps_reverse" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [pA, qA, nA, rwA] [pB, qB, nB]) bs "reverse" ("(" ++ ad ++ ad ++ "J)V")
  expectCall "fps_intersperse" (mkVoid (fs "ccall" "unsafe" "fps_intersperse" True)
    [pA, qA, nA, wA, rwA] [pB, qB, nB, wB]) bs "intersperse" ("(" ++ ad ++ ad ++ "JJ)V")
  expectCall "fps_maximum" (mkTail (fs "ccall" "unsafe" "fps_maximum" True)
    [pA, nA, rwA] ["word8"] [pB, nB]) bs "maximum" ("(" ++ ad ++ "J)J")
  expectCall "fps_minimum" (mkTail (fs "ccall" "unsafe" "fps_minimum" True)
    [pA, nA, rwA] ["word8"] [pB, nB]) bs "minimum" ("(" ++ ad ++ "J)J")
  expectCall "fps_count-addr" (mkTail (fs "ccall" "unsafe" "fps_count" True)
    [pA, nA, wA, rwA] ["word64"] [pB, nB, wB]) bs "count" ("(" ++ ob ++ "JJ)J")
  expectCall "fps_count-ba" (mkTail (fs "ccall" "unsafe" "fps_count" True)
    [baA, nA, wA, rwA] ["word64"] [baB, nB, wB]) bs "count" ("(" ++ ob ++ "JJ)J")
  expectCall "fps_sort" (mkVoid (fs "ccall" "unsafe" "fps_sort" True)
    [pA, nA, rwA] [pB, nB]) bs "sort" ("(" ++ ad ++ "J)V")
  expectCall "sbs_elem_index" (mkTail (fs "ccall" "unsafe" "sbs_elem_index" True)
    [baA, wA, nA, rwA] ["int64"] [baB, wB, nB]) bs "elemIndex" ("(" ++ ba ++ "JJ)J")
  expectCall "measure_off" (mkTail (fs "ccall" "unsafe" "_hs_text_measure_off" True)
    [baA, nA, nA, nA, rwA] ["int64"] [baB, nB]) tx "measureOff" ("(" ++ ba ++ "JJJ)J")
  expectCall "text_memchr" (mkTail (fs "ccall" "unsafe" "_hs_text_memchr" True)
    [baA, nA, nA, wA, rwA] ["int64"] [baB, nB, wB]) tx "memchr" ("(" ++ ba ++ "JJJ)J")
  expectCall "is_ascii_offset" (mkTail (fs "ccall" "unsafe" "_hs_text_is_ascii_offset" True)
    [baA, nA, nA, rwA] ["word64"] [baB, nB]) tx "isAsciiOffset" ("(" ++ ba ++ "JJ)J")
  expectCall "is_ascii" (mkTail (fs "ccall" "unsafe" "_hs_text_is_ascii" True)
    [pA, qA, rwA] ["word64"] [pB, qB]) tx "isAscii" ("(" ++ ad ++ ad ++ ")J")
  expectCall "text_reverse" (mkVoid (fs "ccall" "unsafe" "_hs_text_reverse" True)
    [baA, baA, nA, nA, rwA] [baB, nB]) tx "reverse" ("(" ++ ba ++ ba ++ "JJ)V")
  expectCall "valid_utf8-unsafe-addr" (mkTail (fs "ccall" "unsafe" "bytestring_is_valid_utf8" True)
    [pA, nA, rwA] ["int32"] [pB, nB]) u8 "isValidUtf8" ("(" ++ ob ++ "J)I")
  expectCall "valid_utf8-unsafe-ba" (mkTail (fs "ccall" "unsafe" "bytestring_is_valid_utf8" True)
    [baA, nA, rwA] ["int32"] [baB, nB]) u8 "isValidUtf8" ("(" ++ ob ++ "J)I")
  expectCall "valid_utf8-safe-ba" (mkTail (fs "ccall" "safe" "bytestring_is_valid_utf8" True)
    [baA, nA, rwA] ["int32"] [baB, nB]) u8 "isValidUtf8" ("(" ++ ob ++ "J)I")
  expectCall "valid_utf8-safe-addr" (mkTail (fs "ccall" "safe" "bytestring_is_valid_utf8" True)
    [pA, nA, rwA] ["int32"] [pB, nB]) u8 "isValidUtf8" ("(" ++ ob ++ "J)I")
  -- (-) wrong result, safety, convention and function flag refuse.
  expectLeft "maximum-wrong-result" (mkTail (fs "ccall" "unsafe" "fps_maximum" True)
    [pA, nA, rwA] ["word64"] [pB, nB])
  expectLeft "reverse-safe" (mkVoid (fs "ccall" "safe" "fps_reverse" True)
    [pA, qA, nA, rwA] [pB, qB, nB])
  expectLeft "reverse-capi" (mkVoid (fs "capi" "unsafe" "fps_reverse" True)
    [pA, qA, nA, rwA] [pB, qB, nB])
  expectLeft "reverse-nonfunction" (mkVoid (fs "ccall" "unsafe" "fps_reverse" False)
    [pA, qA, nA, rwA] [pB, qB, nB])
  -- (-) missing token/argument, wrong lanes and unknown labels refuse.
  expectLeft "utf8-missing-token" (mkTail (fs "ccall" "unsafe" "bytestring_is_valid_utf8" True)
    [pA, nA] ["int32"] [pB, nB])
  expectLeft "utf8-wrong-result" (mkTail (fs "ccall" "unsafe" "bytestring_is_valid_utf8" True)
    [pA, nA, rwA] ["word64"] [pB, nB])
  expectLeft "count-missing-byte" (mkTail (fs "ccall" "unsafe" "fps_count" True)
    [pA, nA, rwA] ["word64"] [pB, nB])
  expectLeft "count-lifted" (mkTail (fs "ccall" "unsafe" "fps_count" True)
    [tA, nA, wA, rwA] ["word64"] [tB, nB, wB])
  expectLeft "elem_index-addr" (mkTail (fs "ccall" "unsafe" "sbs_elem_index" True)
    [pA, wA, nA, rwA] ["int64"] [pB, wB, nB])
  expectLeft "measure_off-word8-len" (mkTail (fs "ccall" "unsafe" "_hs_text_measure_off" True)
    [baA, wA, nA, nA, rwA] ["int64"] [baB, wB, nB])
  expectLeft "unknown-fps" (mkTail (fs "ccall" "unsafe" "fps_frobnicate" True)
    [pA, rwA] ["word64"] [pB])
  putStrLn "JvmProductionTextffi49Check: ok"
