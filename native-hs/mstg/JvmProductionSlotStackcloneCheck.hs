-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for stack-clone primcalls + @clearCCS#@ terminal
-- transfers (@lowerStackClone@; slot stackclone, Goal 0037) through
-- the public emitter ('lowerProductionArchive').
--
-- * Regression: pinned shapes refused as unsupported primops
--   (probe22: @stg_cloneMyStackzh ["unlifted"]@ in
--   @CloneStack.cloneMyStack1@ \\/ @Backtrace.$llLift7@,
--   @stg_sendCloneStackMessagezh []@ in @cloneThreadStack1@,
--   @clearCCS# ["lifted"]@ in @CCS.clearCCS1@).
-- * Positive: clone emits the terminal
--   @StackClone.cloneMyStackOrFault(Fiber)int@ (failure converts
--   to @f.fault@/@Abi.FAULT@ in the RTS helper; no handler emitted),
--   clearCCS emits @Apply.applyVoid@, in tail/multi/single-word.
-- * Negative: wrong unit/reps/arity/token/lane refuse fail-closed.
--
-- Integration note: positives/negatives require the integrator
-- hookup of 'lowerStackClone' at the MOp callsites (not run here).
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
unitName = "main"; moduleName = "StackcloneCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
voidId, tidId, actId, xId :: MstgIdent
voidId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
tidId = loc "tid" 1; actId = loc "act" 5; xId = loc "x" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
stB, tidB, actB :: MstgBinder
stB = b "s" ["void"] 3; tidB = b "tid" ["unlifted"] 1; actB = b "act" ["lifted"] 5
voidArg, tidArg :: MstgArg
voidArg = MVarArg voidId; tidArg = MVarArg tidId
cloneArgs, sendArgs, clearArgs :: [MstgArg]
cloneArgs = [voidArg]
sendArgs = [tidArg, MVarArg (loc "ptr" 2), voidArg]
clearArgs = [MVarArg actId, voidArg]
opE :: MstgOp -> [MstgArg] -> [String] -> MstgExpr
opE op args rs = MOp op args (map MstgRep rs) Nothing
cloneOp, sendOp, clearOp :: MstgOp
cloneOp = MPrimCall "stg_cloneMyStackzh" "ghc-internal"
sendOp = MPrimCall "stg_sendCloneStackMessagezh" "ghc-internal"
clearOp = MPrimOp "clearCCS#"
mkMod :: [MstgBinder] -> MstgExpr -> [String] -> MstgModule
mkMod entryArgs body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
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
main :: IO ()
main = do
  expectCalls "clone-multi"
    (multiMod cloneOp cloneArgs ["unlifted"] [stB] (b "x" ["unlifted"] 4) (MVar xId) ["unlifted"])
    ["ghcjvm/rts/StackClone", "cloneMyStackOrFault", "(Lghcjvm/rts/Fiber;)I"]
  expectCalls "clone-tail"
    (tailMod cloneOp cloneArgs ["void", "unlifted"] [stB] ["unlifted"])
    ["ghcjvm/rts/StackClone", "cloneMyStackOrFault", "(Lghcjvm/rts/Fiber;)I"]
  expectCalls "clear-multi"
    (multiMod clearOp clearArgs ["lifted"] [actB, stB] (b "y" ["lifted"] 6) lit41 ["int"])
    ["ghcjvm/rts/Apply", "applyVoid", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"]
  expectCalls "clear-tail"
    (tailMod clearOp clearArgs ["void", "lifted"] [actB, stB] ["lifted"])
    ["ghcjvm/rts/Apply", "applyVoid"]
  expectCalls "clear-word"
    (tailMod clearOp clearArgs ["void", "int"] [actB, stB] ["int"])
    ["ghcjvm/rts/Apply", "applyVoid"]
  expectLeft "send-without-result-constructor"
    (tailMod sendOp sendArgs [] [tidB, b "ptr" ["addr"] 2, stB] [])
    "unknown constructor StackSnapshot"
  expectLeft "clone-unit"
    (tailMod (MPrimCall "stg_cloneMyStackzh" "other") cloneArgs ["void", "unlifted"] [stB] ["unlifted"])
    "is not ghc-internal"
  expectLeft "clone-reps"
    (tailMod cloneOp cloneArgs ["void", "lifted"] [stB] ["lifted"]) "result reps"
  expectLeft "clone-arity"
    (tailMod cloneOp [] ["unlifted"] [stB] ["unlifted"]) "arity"
  expectLeft "clone-token"
    (tailMod cloneOp [tidArg] ["unlifted"] [tidB, stB] ["unlifted"]) "State# token"
  expectLeft "send-unit"
    (tailMod (MPrimCall "stg_sendCloneStackMessagezh" "other") sendArgs [] [tidB, b "ptr" ["addr"] 2, stB] [])
    "is not ghc-internal"
  expectLeft "send-reps"
    (tailMod sendOp sendArgs ["unlifted"] [tidB, b "ptr" ["addr"] 2, stB] ["unlifted"]) "result reps"
  expectLeft "send-arity"
    (tailMod sendOp [tidArg, voidArg] [] [tidB, stB] []) "arity"
  expectLeft "clear-arity"
    (tailMod clearOp [voidArg] ["lifted"] [actB, stB] ["lifted"]) "arity"
  expectLeft "clear-reps"
    (tailMod clearOp clearArgs ["void"] [actB, stB] []) "result reps"
  expectLeft "clear-literal-act"
    (tailMod clearOp [MLitArg (NumberLit "int" "1"), voidArg] ["lifted"] [actB, stB] ["lifted"])
    "must be a variable"
  expectLeft "clear-word-act"
    (tailMod clearOp clearArgs ["lifted"] [b "act" ["word"] 5, stB] ["lifted"])
    "reference argument is a word"
  expectLeft "clear-token"
    (tailMod clearOp [MVarArg actId, tidArg] ["lifted"] [actB, tidB] ["lifted"]) "State# token"
  putStrLn "JvmProductionSlotStackcloneCheck: ok"
