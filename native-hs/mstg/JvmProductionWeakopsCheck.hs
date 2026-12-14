-- SPDX-License-Identifier: Apache-2.0
-- Weak and stable pointer transfers in case expressions and tail calls.
-- Check the runtime methods, token and lane constraints and invalid tails.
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
unitName = "main"; moduleName = "WeakopsCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
voidG :: MstgIdent
voidG = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
va :: String -> Integer -> MstgArg
va n o = MVarArg (loc n o)
voidArg :: MstgArg
voidArg = MVarArg voidG
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> String -> MstgModule
mkMod prim resReps args entryArgs entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    body | length resReps == 2 =
             MCase scrut (b "ds" ["lifted"] 9) (MMultiAlt 2)
               [MstgAlt (MDataAlt (soloCon { miName = "(#,#)" }))
                [b "flag" ["int"] 7, b "x" (drop 1 resReps) 8] (MVar (loc "x" 8))]
         | otherwise = MCase scrut (b "ds" resReps 9) (MMultiAlt 1)
             [MstgAlt (MDataAlt soloCon) [b "x" resReps 8] (MVar (loc "x" 8))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep entryRes]) Nothing)
mkModTail :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgModule
mkModTail prim resReps args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    body = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "lifted"]) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
refs3 :: [MstgBinder]
refs3 = [b "k" ["lifted"] 1, b "v" ["lifted"] 2, b "f" ["lifted"] 3]
addCArgs :: [MstgBinder]
addCArgs = [b "fp" ["addr"] 1, b "p" ["addr"] 2, b "fl" ["int"] 3
  , b "ep" ["addr"] 4, b "w" ["unlifted"] 5]
addCArgl :: [MstgArg]
addCArgl = [va "fp" 1, va "p" 2, va "fl" 3, va "ep" 4, va "w" 5, voidArg]
main :: IO ()
main = do
  -- (+) regression/positive: exact RTS legs, multi and tail.
  expectCall "mkWeak" (mkMod "mkWeak#" ["unlifted"]
    [va "k" 1, va "v" 2, va "f" 3, voidArg] refs3 "unlifted")
    ["ghcjvm/rts/WeakResume", "createFrame", "ghcjvm/rts/Weak"]
  expectCall "mkWeakTail" (mkModTail "mkWeak#" ["unlifted"]
    [va "k" 1, va "v" 2, va "f" 3, voidArg] refs3)
    ["ghcjvm/rts/WeakResume", "createFrame"]
  expectCall "mkWeakNoFinalizer" (mkMod "mkWeakNoFinalizer#" ["unlifted"]
    [va "k" 1, va "v" 2, voidArg] (take 2 refs3) "unlifted")
    ["mkNoFinalizer", "createFrame", "pushContinuation"]
  expectCall "addCFinalizer" (mkMod "addCFinalizerToWeak#" ["int"]
    addCArgl addCArgs "int")
    ["ghcjvm/rts/Weak", "addC", "attachFrame"]
  expectCall "makeStablePtr" (mkMod "makeStablePtr#" ["addr"]
    [va "v" 2, voidArg] [b "v" ["lifted"] 2] "addr")
    ["ghcjvm/rts/StablePtrOps", "make"]
  expectCall "deRefStablePtr" (mkMod "deRefStablePtr#" ["lifted"]
    [va "sp" 1, voidArg] [b "sp" ["addr"] 1] "lifted")
    ["ghcjvm/rts/StablePtrOps", "deRef"]
  expectCall "deRefStablePtrUnlifted" (mkMod "deRefStablePtr#" ["unlifted"] [va "sp" 1, voidArg] [b "sp" ["addr"] 1] "unlifted") ["ghcjvm/rts/StablePtrOps", "deRef"]
  expectCall "deRefWeakUnlifted" (mkMod "deRefWeak#" ["int", "unlifted"] [va "w" 1, voidArg] [b "w" ["unlifted"] 1] "unlifted") ["ghcjvm/rts/Weak", "deRef"]
  expectCall "deRefWeakLifted" (mkMod "deRefWeak#" ["int", "lifted"] [va "w" 1, voidArg] [b "w" ["unlifted"] 1] "lifted") ["ghcjvm/rts/Weak", "deRef"]
  expectCall "finalizeWeak" (mkMod "finalizeWeak#" ["int", "lifted"] [va "w" 1, voidArg] [b "w" ["unlifted"] 1] "lifted") ["ghcjvm/rts/Weak", "finalizeExplicit"]
  expectCall "eqStablePtr" (mkMod "eqStablePtr#" ["int"]
    [va "a" 1, va "c" 2] [b "a" ["addr"] 1, b "c" ["addr"] 2] "int")
    ["ghcjvm/rts/StablePtrOps", "equal"]
  expectCall "makeStableName" (mkMod "makeStableName#" ["unlifted"]
    [va "v" 2, voidArg] [b "v" ["lifted"] 2] "unlifted")
    ["ghcjvm/rts/StableTable", "makeStableName"]
  expectCall "stableNameToInt" (mkMod "stableNameToInt#" ["int"]
    [va "n" 1] [b "n" ["unlifted"] 1] "int")
    ["ghcjvm/rts/StableTable", "stableNameToInt"]
  -- (-) malformed in-family shapes refuse with the family named.
  expectLeft "mkWeak-reps" (runMod (mkMod "mkWeak#" ["lifted"]
    [va "k" 1, va "v" 2, va "f" 3, voidArg] refs3 "lifted"))
    "weak mkWeak# result reps"
  expectLeft "mkWeak-arity" (runMod (mkMod "mkWeak#" ["unlifted"]
    [va "k" 1, va "v" 2, voidArg] refs3 "unlifted")) "weak mkWeak# arity"
  expectLeft "mkWeakNoFin-state" (runMod (mkMod "mkWeakNoFinalizer#" ["unlifted"]
    [va "k" 1, va "v" 2, va "v" 2] (take 2 refs3) "unlifted"))
    "State# token"
  expectLeft "makeStablePtr-literal" (runMod (mkMod "makeStablePtr#" ["addr"]
    [MLitArg (NumberLit "int" "1"), voidArg] [b "s" ["void"] 5] "addr"))
    "payload argument must be a variable"
  expectLeft "makeStablePtr-word" (runMod (mkMod "makeStablePtr#" ["addr"]
    [va "v" 2, voidArg] [b "v" ["int"] 2] "addr"))
    "reference argument is a word"
  expectLeft "deRefStablePtr-addr-reps" (runMod (mkMod "deRefStablePtr#" ["addr"] [va "sp" 1, voidArg] [b "sp" ["addr"] 1] "addr")) "weak deRefStablePtr# result reps"
  expectLeft "deRefWeak-addr-reps" (runMod (mkMod "deRefWeak#" ["int", "addr"]
    [va "w" 1, voidArg] [b "w" ["unlifted"] 1] "addr")) "weak deRefWeak# result reps"
  expectLeft "finalizeWeak-unlifted-reps" (runMod (mkMod "finalizeWeak#" ["int", "unlifted"]
    [va "w" 1, voidArg] [b "w" ["unlifted"] 1] "unlifted")) "weak finalizeWeak# result reps"
  expectLeft "eqStablePtr-arity" (runMod (mkMod "eqStablePtr#" ["int"]
    [va "a" 1] [b "a" ["addr"] 1] "int")) "weak eqStablePtr# arity"
  expectLeft "addC-flag-ref" (runMod (mkMod "addCFinalizerToWeak#" ["int"]
    addCArgl [b "fp" ["addr"] 1, b "p" ["addr"] 2, b "fl" ["lifted"] 3
      , b "ep" ["addr"] 4, b "w" ["unlifted"] 5] "int")) "word argument is a reference"
  expectLeft "deRefWeak-mismatched-tail" (runMod (mkModTail "deRefWeak#" ["int", "lifted"]
    [va "w" 1, voidArg] [b "w" ["unlifted"] 1])) "transfer result reps"
  expectLeft "finalizeWeak-mismatched-tail" (runMod (mkModTail "finalizeWeak#" ["int", "lifted"]
    [va "w" 1, voidArg] [b "w" ["unlifted"] 1])) "transfer result reps"
  expectLeft "outside-family" (runMod (mkMod "noSuchWeakPrimop#" ["int"]
    [va "w" 1] [b "w" ["unlifted"] 1] "int")) "unsupported"
  putStrLn "JvmProductionWeakopsCheck: ok"
