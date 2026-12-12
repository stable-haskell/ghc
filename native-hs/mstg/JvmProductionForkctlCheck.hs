-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for fork/kill/yield terminal transfers
-- ('lowerProductionArchive'): @fork#@, @forkOn#@, @killThread#@
-- and @yield#@.
--
-- * Regression: these MOp scrutinees were refused as unsupported
--   multi primops throughout the pinned corpus (e.g.
--   @GHC.Internal.Conc.Sync.forkIO1@, @killThread1@, @yield1@).
-- * Positive: each emits its exact production RTS transfer in
--   the class bytes (@ForkOps.fork@\/@forkOn@ staging the holder,
--   @KillThreadOps.killThread@ under @ContinueResume@ after
--   @clearResultBank@, bare @ContinueResume@ for @yield#@), in
--   both tail and multi-scrutinee (pushed continuation) shapes.
-- * Negative: wrong arity, reps, state token, lane or literal shapes refuse.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionForkctlCheck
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
unitName = "main"; moduleName = "ForkctlCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
actId, cpuId, tidId, excId, sId :: MstgIdent
actId = loc "act" 1; cpuId = loc "cpu" 2; tidId = loc "tid" 3
excId = loc "exc" 4; sId = loc "s" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
actB, cpuB, tidB, excB, stB :: MstgBinder
actB = b "act" ["lifted"] 1; cpuB = b "cpu" ["int"] 2
tidB = b "tid" ["unlifted"] 3; excB = b "exc" ["lifted"] 4
stB = b "s" ["void"] 5
forkArgs, forkOnArgs, killArgs, yieldArgs :: [MstgArg]
forkArgs = [MVarArg actId, MVarArg sId]
forkOnArgs = [MVarArg cpuId, MVarArg actId, MVarArg sId]
killArgs = [MVarArg tidId, MVarArg excId, MVarArg sId]
yieldArgs = [MVarArg sId]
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
main :: IO ()
main = do
  -- (+) regression/positive: all four primops, tail and multi.
  expectCalls "fork#-tail"
    (tailMod "fork#" forkArgs ["void", "unlifted"] [actB, stB] ["unlifted"])
    ["ghcjvm/rts/ForkOps", "fork", "ghcjvm/rts/ThreadId"]
  expectCalls "fork#-multi"
    (multiMod "fork#" forkArgs ["unlifted"] [actB, stB] (b "x" ["unlifted"] 6) (MVar (loc "x" 6)))
    ["ghcjvm/rts/ForkOps", "fork"]
  expectCalls "forkOn#-tail"
    (tailMod "forkOn#" forkOnArgs ["void", "unlifted"]
      [cpuB, actB, stB] ["unlifted"])
    ["ghcjvm/rts/ForkOps", "forkOn"]
  expectCalls "forkOn#-multi"
    (multiMod "forkOn#" forkOnArgs ["unlifted"] [cpuB, actB, stB] (b "x" ["unlifted"] 6) (MVar (loc "x" 6)))
    ["ghcjvm/rts/ForkOps", "forkOn"]
  expectCalls "killThread#-tail"
    (tailMod "killThread#" killArgs ["void"] [tidB, excB, stB] [])
    ["ghcjvm/rts/KillThreadOps", "killThread", "clearResultBank",
     "ghcjvm/rts/ContinueResume"]
  expectCalls "killThread#-multi"
    (multiMod "killThread#" killArgs [] [tidB, excB, stB] (b "st" ["void"] 6) (MVar excId))
    ["ghcjvm/rts/KillThreadOps", "killThread"]
  expectCalls "yield#-tail"
    (tailMod "yield#" yieldArgs ["void"] [stB] [])
    ["ghcjvm/rts/ContinueResume", "frame"]
  expectCalls "yield#-multi"
    (multiMod "yield#" yieldArgs [] [actB, stB] (b "st" ["void"] 6) (MVar actId))
    ["ghcjvm/rts/ContinueResume", "frame"]
  -- (-) malformed in-family shapes refuse with the family named.
  expectLeft "fork-arity-1"
    (tailMod "fork#" [MVarArg actId] ["unlifted"] [actB, stB] ["unlifted"]) "fork fork# arity"
  expectLeft "forkOn-arity-2"
    (tailMod "forkOn#" [MVarArg cpuId, MVarArg actId] ["unlifted"]
      [cpuB, actB, stB] ["unlifted"]) "fork forkOn# arity"
  expectLeft "fork-result-lifted"
    (tailMod "fork#" forkArgs ["lifted"] [actB, stB] ["lifted"]) "result reps"
  expectLeft "yield-result-rep"
    (tailMod "yield#" yieldArgs ["lifted"] [stB] ["lifted"]) "result reps"
  expectLeft "kill-arity-2"
    (tailMod "killThread#" [MVarArg tidId, MVarArg excId] []
      [tidB, excB, stB] []) "killThread# expects"
  expectLeft "nontoken-state"
    (tailMod "fork#" [MVarArg actId, MVarArg actId] ["unlifted"]
      [actB, stB] ["unlifted"]) "State# token"
  expectLeft "literal-action"
    (tailMod "fork#" [MLitArg (NumberLit "int" "1"), MVarArg sId]
      ["unlifted"] [actB, stB] ["unlifted"]) "action argument must be a variable"
  expectLeft "word-action"
    (tailMod "fork#" forkArgs ["unlifted"] [b "act" ["word"] 1, stB]
      ["unlifted"]) "reference argument is a word"
  expectLeft "ref-cpu"
    (tailMod "forkOn#" forkOnArgs ["unlifted"] [b "cpu" ["lifted"] 2, actB, stB]
      ["unlifted"]) "forkOn# CPU requires Int#"
  expectLeft "float-cpu" (tailMod "forkOn#" [MLitArg (FloatBits "3f800000"), MVarArg actId, MVarArg sId]
    ["unlifted"] [actB, stB] ["unlifted"]) "forkOn# CPU requires Int#"
  expectLeft "literal-exc"
    (tailMod "killThread#" [MVarArg tidId, MLitArg (NumberLit "int" "1"),
      MVarArg sId] [] [tidB, excB, stB] []) "exception argument must be a variable"
  expectLeft "yield-nontoken"
    (tailMod "yield#" [MVarArg actId] [] [actB] []) "yield# expects a State#"
  putStrLn "JvmProductionForkctlCheck: ok"
