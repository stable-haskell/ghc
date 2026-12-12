-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for prompt-tag allocation and control delimiters
-- (@newPromptTag#@, @prompt#@, @control0#@) via 'lowerProductionArchive',
-- Goal 0037 (slot prompt51): regression (@PrimopWrappers@ wrapper
-- closures refused "primop in reference position ..."), positive
-- (exact RTS @PromptTag.fresh@ \/ @PromptTagOps.prompt@ \/
-- @PromptTagOps.control0@ legs, tail and multi; @control0#@ concrete
-- multi-lane bundle), negative (arity\/reps\/state\/literal\/unknown representation).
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
unitName = "main"; moduleName = "Prompt51Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
tagId, actId, sId :: MstgIdent
tagId = loc "tag" 1; actId = loc "act" 2; sId = loc "s" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
tagB, actB, stB :: MstgBinder
tagB = b "tag" ["unlifted"] 1; actB = b "act" ["lifted"] 2
stB = b "s" ["void"] 3
ctlArgs, tagArgs :: [MstgArg]
ctlArgs = [MVarArg tagId, MVarArg actId, MVarArg sId]
tagArgs = [MVarArg sId]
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
freshCall, promptCall, controlCall :: [String]
freshCall = ["ghcjvm/rts/PromptTag", "fresh", "()Lghcjvm/rts/PromptTag;"]
promptCall = ["ghcjvm/rts/PromptTagOps", "prompt"
  , "(Lghcjvm/rts/Fiber;Lghcjvm/rts/PromptTag;Ljava/lang/Object;)I"]
controlCall = ["ghcjvm/rts/PromptTagOps", "control0"
  , "(Lghcjvm/rts/Fiber;Lghcjvm/rts/PromptTag;Ljava/lang/Object;)I"]
main :: IO ()
main = do
  -- (+) regression/positive: pinned PrimopWrappers shapes, tail+multi.
  expectCalls "newPromptTag#-tail"
    (tailMod "newPromptTag#" tagArgs ["void", "unlifted"] [stB] ["unlifted"]) freshCall
  expectCalls "newPromptTag#-multi"
    (multiMod "newPromptTag#" tagArgs ["unlifted"] [stB] (b "x" ["unlifted"] 6) (MVar (loc "x" 6))) freshCall
  expectCalls "prompt#-tail"
    (tailMod "prompt#" ctlArgs ["void", "lifted"] [tagB, actB, stB] ["lifted"])
    promptCall
  expectCalls "prompt#-multi"
    (multiMod "prompt#" ctlArgs ["lifted"] [tagB, actB, stB]
      (b "x" ["lifted"] 6) (MVar (loc "x" 6))) promptCall
  expectCalls "control0#-tail"
    (tailMod "control0#" ctlArgs ["void", "lifted"] [tagB, actB, stB] ["lifted"])
    controlCall
  expectCalls "control0#-multi"
    (multiMod "control0#" ctlArgs ["lifted"] [tagB, actB, stB]
      (b "x" ["lifted"] 6) (MVar (loc "x" 6))) controlCall
  -- (+) control0# concrete multi-lane bundle (Java observed shape).
  expectCalls "control0#-bundle-tail"
    (tailMod "control0#" ctlArgs ["int", "double", "lifted"] [tagB, actB, stB]
      ["int", "double", "lifted"]) controlCall
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "newPromptTag#-arity-0"
    (tailMod "newPromptTag#" [] ["unlifted"] [stB] ["unlifted"])
    "prompt newPromptTag# arity/state"
  expectLeft "newPromptTag#-result-lifted"
    (tailMod "newPromptTag#" tagArgs ["lifted"] [stB] ["lifted"])
    "prompt newPromptTag# result reps"
  expectLeft "newPromptTag#-nontoken"
    (tailMod "newPromptTag#" [MVarArg actId] ["unlifted"] [actB, stB] ["unlifted"])
    "prompt newPromptTag# arity/state"
  expectLeft "prompt#-arity-2"
    (tailMod "prompt#" [MVarArg tagId, MVarArg actId] ["lifted"]
      [tagB, actB, stB] ["lifted"]) "prompt prompt# arity"
  expectLeft "prompt#-result-unlifted"
    (tailMod "prompt#" ctlArgs ["unlifted"] [tagB, actB, stB] ["unlifted"])
    "prompt prompt# result reps"
  expectLeft "prompt#-nontoken-state"
    (tailMod "prompt#" [MVarArg tagId, MVarArg actId, MVarArg actId]
      ["lifted"] [tagB, actB, stB] ["lifted"]) "State# token"
  expectLeft "prompt#-literal-tag"
    (tailMod "prompt#" [lit1, MVarArg actId, MVarArg sId] ["lifted"]
      [tagB, actB, stB] ["lifted"]) "tag argument must be a variable"
  expectLeft "prompt#-literal-action"
    (tailMod "prompt#" [MVarArg tagId, lit1, MVarArg sId] ["lifted"]
      [tagB, actB, stB] ["lifted"]) "action argument must be a variable"
  expectLeft "prompt#-word-tag"
    (tailMod "prompt#" ctlArgs ["lifted"] [b "tag" ["word"] 1, actB, stB]
      ["lifted"]) "reference argument is a word"
  expectLeft "control0#-arity-2"
    (tailMod "control0#" [MVarArg tagId, MVarArg actId] ["lifted"]
      [tagB, actB, stB] ["lifted"]) "prompt control0# arity"
  expectCalls "control0#-boxed-bundle"
    (tailMod "control0#" ctlArgs ["boxed"] [tagB, actB, stB] ["lifted"]) controlCall
  expectLeft "control0#-unknown-bundle"
    (tailMod "control0#" ctlArgs ["not-a-rep"] [tagB, actB, stB] ["lifted"])
    "prompt control0# result reps"
  expectLeft "control0#-literal-handler"
    (tailMod "control0#" [MVarArg tagId, lit1, MVarArg sId] ["lifted"]
      [tagB, actB, stB] ["lifted"]) "handler argument must be a variable"
  expectLeft "outside-family"
    (tailMod "promptPeek#" ctlArgs ["lifted"] [tagB, actB, stB] ["lifted"])
    "unsupported"
  putStrLn "JvmProductionPrompt51Check: ok"
