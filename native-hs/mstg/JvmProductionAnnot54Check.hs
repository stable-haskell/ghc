-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the annotate-stack frame transfer
-- (@annotateStack#@) via 'lowerProductionArchive', Goal 0037
-- (slot annot54): regression (pinned @PrimopWrappers@ wrapper shape
-- refused "primop in reference position ..." before the fix),
-- positive (exact RTS @AnnotateStackFrame.push@ checked leg plus
-- @Apply.applyVoid@ trampoline entry, tail and multi; word-lane and
-- multi-lane site geometry), negative (arity\/reps\/state\/literal\/
-- unknown representation).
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
unitName = "main"; moduleName = "Annot54Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
annId, actId, sId :: MstgIdent
annId = loc "ann" 1; actId = loc "act" 2; sId = loc "s" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
annB, actB, stB :: MstgBinder
annB = b "ann" ["lifted"] 1; actB = b "act" ["lifted"] 2
stB = b "s" ["void"] 3
annArgs :: [MstgArg]
annArgs = [MVarArg annId, MVarArg actId, MVarArg sId]
opE :: String -> [MstgArg] -> [String] -> MstgExpr
opE prim args rs = MOp (MPrimOp prim) args (map MstgRep rs) Nothing
mkMod :: [MstgBinder] -> MstgExpr -> [String] -> MstgModule
mkMod entryArgs body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
          (MClosure "reentrant" "dont-care" [] entryArgs body
            (Just (map MstgRep entryRes)) Nothing)
tailMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> [String] -> MstgModule
tailMod prim args rs entryArgs entryRes =
  mkMod entryArgs (opE prim args rs) entryRes
multiMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgBinder -> MstgExpr -> MstgModule
multiMod prim args rs entryArgs altB body = mkMod entryArgs caseBody ["lifted"]
  where
    dsRep = if null rs then ["void"] else rs
    caseBody = MCase (opE prim args rs) (b "ds" dsRep 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [altB] body]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCalls :: String -> MstgModule -> [String] -> IO ()
expectCalls label m needles = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label m needle = case runMod m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
lit1 :: MstgArg
lit1 = MLitArg (NumberLit "int" "1")
pushCall, voidCall, applyCall :: [String]
pushCall = ["ghcjvm/rts/AnnotateStackFrame", "push"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;II)Z"]
voidCall = ["ghcjvm/rts/Fiber", "reserveFailed", "()I"]
applyCall = ["ghcjvm/rts/Apply", "applyVoid"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"]
main :: IO ()
main = do
  -- (+) regression/positive: pinned PrimopWrappers shapes, tail+multi.
  expectCalls "annotateStack#-tail"
    (tailMod "annotateStack#" annArgs ["void", "lifted"] [annB, actB, stB] ["lifted"])
    (pushCall ++ voidCall ++ applyCall)
  expectCalls "annotateStack#-multi"
    (multiMod "annotateStack#" annArgs ["lifted"] [annB, actB, stB]
      (b "x" ["lifted"] 6) (MVar (loc "x" 6)))
    (pushCall ++ voidCall ++ applyCall)
  -- (+) word-lane and multi-lane site geometry (a_reppoly bundles).
  expectCalls "annotateStack#-int-tail"
    (tailMod "annotateStack#" annArgs ["void", "int"] [annB, actB, stB] ["int"])
    (pushCall ++ applyCall)
  expectCalls "annotateStack#-bundle-tail"
    (tailMod "annotateStack#" annArgs ["int", "double", "lifted"]
      [annB, actB, stB] ["int", "double", "lifted"]) (pushCall ++ applyCall)
  expectCalls "annotateStack#-stateonly-multi"
    (multiMod "annotateStack#" annArgs ["void"] [annB, actB, stB]
      (b "x" ["void"] 6) (MVar annId)) (pushCall ++ applyCall)
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "annotateStack#-arity-2"
    (tailMod "annotateStack#" [MVarArg annId, MVarArg actId] ["lifted"]
      [annB, actB, stB] ["lifted"]) "annotateStack# arity"
  expectLeft "annotateStack#-nontoken-state"
    (tailMod "annotateStack#" [MVarArg annId, MVarArg actId, MVarArg actId]
      ["lifted"] [annB, actB, stB] ["lifted"]) "State# token"
  expectLeft "annotateStack#-literal-annotation"
    (tailMod "annotateStack#" [lit1, MVarArg actId, MVarArg sId] ["lifted"]
      [annB, actB, stB] ["lifted"]) "annotation argument must be a variable"
  expectLeft "annotateStack#-literal-action"
    (tailMod "annotateStack#" [MVarArg annId, lit1, MVarArg sId] ["lifted"]
      [annB, actB, stB] ["lifted"]) "action argument must be a variable"
  expectLeft "annotateStack#-word-annotation"
    (tailMod "annotateStack#" annArgs ["lifted"] [b "ann" ["word"] 1, actB, stB]
      ["lifted"]) "reference argument is a word"
  expectLeft "annotateStack#-unknown-reps"
    (tailMod "annotateStack#" annArgs ["not-a-rep"] [annB, actB, stB] ["lifted"])
    "annotateStack# result reps"
  expectLeft "outside-family"
    (tailMod "annotateStackPeek#" annArgs ["lifted"] [annB, actB, stB] ["lifted"])
    "unsupported"
  putStrLn "JvmProductionAnnot54Check: ok"
