-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for cross-thread stack clone
-- (@stg_sendCloneStackMessagezh@; slot stackcross, Goal 0037)
-- through the public emitter ('lowerProductionArchive').
--
-- * Regression: pinned shape @stg_sendCloneStackMessagezh []@ in
--   @CloneStack.cloneThreadStack1@ (probe22) refused as
--   unsupported / "no production RTS leg" before this slice.
-- * Positive: the send emits the terminal
--   @StackClone.sendCloneStackMessageOrFault(Fiber,...)int@
--   (refusals convert to sender @f.fault@/@Abi.FAULT@ in the RTS
--   helper; no handler emitted) in tail and multi shapes.
-- * Negative: wrong unit\\/reps\\/arity\\/token\\/lane refuse
--   fail-closed before any call is emitted.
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
unitName = "ghc-internal"; moduleName = "GHC.Internal.Stack.CloneStack"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
voidId, tidId, ptrId :: MstgIdent
voidId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
tidId = loc "tid" 1; ptrId = loc "ptr" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
stB, tidB, ptrB, wordPtrB :: MstgBinder
stB = b "s" ["void"] 3; tidB = b "tid" ["unlifted"] 1
ptrB = b "ptr" ["addr"] 2; wordPtrB = b "ptr" ["word"] 2
voidArg, tidArg, ptrArg :: MstgArg
voidArg = MVarArg voidId; tidArg = MVarArg tidId; ptrArg = MVarArg ptrId
sendArgs :: [MstgArg]
sendArgs = [tidArg, ptrArg, voidArg]
sendOp :: MstgOp
sendOp = MPrimCall "stg_sendCloneStackMessagezh" "ghc-internal"
opE :: MstgOp -> [MstgArg] -> [String] -> MstgExpr
opE op args rs = MOp op args (map MstgRep rs) Nothing
mkMod :: [MstgBinder] -> MstgExpr -> [String] -> MstgModule
mkMod entryArgs body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (snapshot "d") (snapshot "t") 1 1
        (FieldReps [MstgRep "unlifted"])], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where snapshot ns = MstgIdent (Just unitName) (Just moduleName) ns "StackSnapshot" Nothing Nothing
        bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
          (MClosure "reentrant" "dont-care" [] entryArgs body
            (Just (map MstgRep entryRes)) Nothing)
tailMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> [String] -> MstgModule
tailMod op args rs entryArgs entryRes = mkMod entryArgs (opE op args rs) entryRes
multiMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgBinder
         -> MstgExpr -> [String] -> MstgModule
multiMod op args rs entryArgs altB body entryRes =
  mkMod entryArgs caseBody entryRes
  where
    dsRep = if null rs then ["void"] else rs
    caseBody = MCase (opE op args rs) (b "ds" dsRep 9)
      (MMultiAlt 1) [MstgAlt (MDataAlt soloCon) [altB] body]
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
lit41 :: MstgExpr
lit41 = MLit (NumberLit "int" "41")
callNeedles :: [String]
callNeedles = ["ghcjvm/rts/StackClone", "sendCloneStackMessageOrFault"
              , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Lghcjvm/rts/Info;)I"]
main :: IO ()
main = do
  expectCalls "send-multi"
    (multiMod sendOp sendArgs [] [tidB, ptrB, stB] (b "x" ["void"] 4) lit41 ["int"])
    callNeedles
  expectCalls "send-tail"
    (tailMod sendOp sendArgs [] [tidB, ptrB, stB] []) callNeedles
  expectLeft "send-unit"
    (tailMod (MPrimCall "stg_sendCloneStackMessagezh" "other") sendArgs []
      [tidB, ptrB, stB] []) "is not ghc-internal"
  expectLeft "send-reps"
    (tailMod sendOp sendArgs ["unlifted"] [tidB, ptrB, stB] ["unlifted"]) "result reps"
  expectLeft "send-arity"
    (tailMod sendOp [tidArg, voidArg] [] [tidB, stB] []) "arity"
  expectLeft "send-token"
    (tailMod sendOp [tidArg, ptrArg, tidArg] [] [tidB, ptrB] []) "State# token"
  expectLeft "send-literal-tid"
    (tailMod sendOp [MLitArg (NumberLit "int" "1"), ptrArg, voidArg] []
      [tidB, ptrB, stB] []) "thread id argument must be a variable"
  expectLeft "send-word-ptr"
    (tailMod sendOp sendArgs [] [tidB, wordPtrB, stB] [])
    "stable pointer lane word"
  putStrLn "JvmProductionSlotStackcrossCheck: ok"
