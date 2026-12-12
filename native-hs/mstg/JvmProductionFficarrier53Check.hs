-- SPDX-License-Identifier: Apache-2.0
-- | Triad for malformed-literal and wrong-reference-lane acceptance in
-- the @foreignPackageBytes@ static foreign calls (slot carrier53,
-- Goal 0037) through the public emitter only ('lowerProductionArchive'):
--
-- * Regression: @RubbishLit [\"lifted\"]@/@[\"boxed\"]@ on @addr@ and
--   @byte-buffer@ lanes, and lifted @SlotCaf@/@SlotStatic@ carriers on
--   an @unlifted@ @ByteArray@ lane, previously compiled (lane cast /
--   runtime carrier check); now refused at lowering.
-- * Positive: exact typed lanes still emit: formal @addr@/@unlifted@,
--   @SlotAddr@ string ref, @NullAddrLit@, pinned @free@ label, and
--   single-rep reference rubbish naming the lane.
-- * Negative: char/string literals, unpinned labels, word rubbish,
--   and @NullAddrLit@ on an @unlifted@ lane refuse fail-closed.
--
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
unitName = "main"; moduleName = "Fficarrier53Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, mkTCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
mkTCon = MstgIdent (Just unitName) (Just moduleName) "d" "MkT" Nothing Nothing
pId, qId, baId, nId, wId :: MstgIdent
pId = loc "p" 0; qId = loc "q" 1; baId = loc "ba" 2; nId = loc "n" 3; wId = loc "w" 4
strA, cafA, tblA :: MstgIdent
strA = top "str1"; cafA = top "caf1"; tblA = top "tbl1"
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
tb :: String -> [String] -> MstgBinder
tb n rs = MstgBinder (top n) (map MstgRep rs) Nothing
pB, qB, baB, nB, wB :: MstgBinder
pB = b "p" ["addr"] 0; qB = b "q" ["addr"] 1; baB = b "ba" ["unlifted"] 2
nB = b "n" ["word64"] 3; wB = b "w" ["word8"] 4
pA, qA, baA, nA, wA, rwA :: MstgArg
pA = MVarArg pId; qA = MVarArg qId; baA = MVarArg baId; nA = MVarArg nId
wA = MVarArg wId; rwA = MVarArg rwId
baseMod :: MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseMod body resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons =
      [ MstgDataCon voidCon (MstgIdent (Just "ghc-internal")
          (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing) 1 0 (UnboxedLayout "tuple")
      , MstgDataCon mkTCon (MstgIdent (Just unitName) (Just moduleName) "t" "T" Nothing Nothing) 1 1 (FieldReps [MstgRep "word"]) ]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems =
      [ MStringItem (tb "str1" ["addr"]) "6869"
      , MBindGroup False
          [ MstgBind (tb "tbl1" ["lifted"])
              (MConRhs "singleton" mkTCon [MLitArg (NumberLit "word" "7")] Nothing)
          , MstgBind (tb "caf1" ["lifted"])
              (MClosure "updatable" "caf" [] []
                (MCon mkTCon [MLitArg (NumberLit "word" "7")])
                (Just [MstgRep "lifted"]) Nothing) ]
      , MBindGroup False [bind] ] }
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
expectCall :: String -> MstgModule -> String -> String -> IO ()
expectCall label moduled owner meth = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 ("ghcjvm/rts/" ++ owner) prog && hasUtf8 meth prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  let bs = "ByteStringPrimitives"; litA l = MLitArg l
      rub r = litA (RubbishLit [MstgRep r])
  -- (+) exact typed lanes and address literals still emit.
  expectCall "reverse-formal" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [pA, qA, nA, rwA] [pB, qB, nB]) bs "reverse"
  expectCall "reverse-slotaddr" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [MVarArg strA, qA, nA, rwA] [qB, nB]) bs "reverse"
  expectCall "reverse-nulladdr" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [litA NullAddrLit, qA, nA, rwA] [qB, nB]) bs "reverse"
  expectCall "reverse-pinned-label" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [litA (LabelLit "free" "function"), qA, nA, rwA] [qB, nB]) bs "reverse"
  expectCall "reverse-addr-rubbish" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [rub "addr", qA, nA, rwA] [qB, nB]) bs "reverse"
  expectCall "count-nulladdr" (mkTail (fs "ccall" "unsafe" "fps_count" True)
    [litA NullAddrLit, nA, wA, rwA] ["word64"] [nB, wB]) bs "count"
  expectCall "count-unlifted-rubbish" (mkTail (fs "ccall" "unsafe" "fps_count" True)
    [rub "unlifted", nA, wA, rwA] ["word64"] [nB, wB]) bs "count"
  expectCall "elem-index-formal" (mkTail (fs "ccall" "unsafe" "sbs_elem_index" True)
    [baA, wA, nA, rwA] ["int64"] [baB, wB, nB]) bs "elemIndex"
  -- (-) regression: wrong-lane rubbish previously reached the lane cast.
  expectLeft "reverse-lifted-rubbish" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [rub "lifted", qA, nA, rwA] [qB, nB])
  expectLeft "count-lifted-rubbish" (mkTail (fs "ccall" "unsafe" "fps_count" True)
    [rub "lifted", nA, wA, rwA] ["word64"] [nB, wB])
  expectLeft "count-boxed-rubbish" (mkTail (fs "ccall" "unsafe" "fps_count" True)
    [rub "boxed", nA, wA, rwA] ["word64"] [nB, wB])
  -- (-) regression: lifted slot carriers on an unlifted ByteArray lane.
  expectLeft "elem-index-caf-slot" (mkTail (fs "ccall" "unsafe" "sbs_elem_index" True)
    [MVarArg cafA, wA, nA, rwA] ["int64"] [wB, nB])
  expectLeft "elem-index-static-slot" (mkTail (fs "ccall" "unsafe" "sbs_elem_index" True)
    [MVarArg tblA, wA, nA, rwA] ["int64"] [wB, nB])
  expectLeft "reverse-caf-is-not-address" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [MVarArg cafA, qA, nA, rwA] [qB, nB])
  expectLeft "reverse-static-is-not-address" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [MVarArg tblA, qA, nA, rwA] [qB, nB])
  -- (-) malformed literals and wrong lanes fail closed.
  expectLeft "reverse-charlit" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [litA (CharLit "a"), qA, nA, rwA] [qB, nB])
  expectLeft "reverse-stringlit" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [litA (StringLit "6869"), qA, nA, rwA] [qB, nB])
  expectLeft "reverse-word-rubbish" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [rub "word64", qA, nA, rwA] [qB, nB])
  expectLeft "reverse-unpinned-label" (mkVoid (fs "ccall" "unsafe" "fps_reverse" True)
    [litA (LabelLit "nosuch" "function"), qA, nA, rwA] [qB, nB])
  expectLeft "elem-index-nulladdr" (mkTail (fs "ccall" "unsafe" "sbs_elem_index" True)
    [litA NullAddrLit, wA, nA, rwA] ["int64"] [wB, nB])
  putStrLn "JvmProductionFficarrier53Check: ok"
