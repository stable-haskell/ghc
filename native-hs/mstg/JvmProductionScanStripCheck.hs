-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the finite guarded counted byte-sum scan strip
-- (Note [Finite guarded counted byte-sum scan strip] in the
-- production emitter): a recursive pure join over @(acc, idx)@
-- using its own join label, an immutable byte array, an exit join
-- and a bound, whose counted loop bound-cases @idx >= bound@,
-- applies the exit join to @acc@ on the literal-1 arm, and on the
-- default arm loads one unsigned byte at @idx@, widens it to
-- @int@, adds it to @acc@, steps @idx@ by the literal @1@ and
-- tail-applies itself, must link the
-- @ByteArray.sumWord8Strip@ strip (packed sum/count commit over
-- the formal slots, decline @0@ a no-op) through the public
-- emitter ('lowerProductionArchive'), leaving the original worker
-- as the exact eager fallback.
--
-- * Regression: no
--   @sumWord8Strip@ linkage exists in the tree, so every "+"
--   leg below fails on the base emitter while the "-" legs
--   already lower on the guest fallback (or refuse).
-- * Positive: the exact production shape, the same shape with
--   the accumulator add operands commuted, and the same shape
--   under unrelated binder names, all link the markers.
-- * Negative (declines never link the markers): a @+2@ index
--   step, a signed-array read, a store op in the widening chain,
--   a non-application exit arm, swapped tail arguments, a
--   swapped guard, a read at the bound instead of the index, a
--   peel binder shadowing the index, a tick-wrapped step, a tagged
--   read primop, a reordered peel sequence, a word-spelled step
--   literal, and the three-formal @Addr@ IO shape (deliberately
--   excluded: mutable span).  The worker sits in an authentic
--   recursive jumped-to let-no-escape inside the exit join's
--   non-recursive let, as in the captured production shape.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionScanStripCheck.hs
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
unitName = "main"; moduleName = "ScanStripCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
arg :: MstgIdent -> MstgArg
arg = MVarArg
defAlt :: MstgExpr -> MstgAlt
defAlt body = MstgAlt MDefaultAlt [] body
litAlt :: String -> MstgExpr -> MstgAlt
litAlt n body = MstgAlt (MLitAlt (NumberLit "int" n)) [] body
litA :: String -> MstgArg
litA n = MLitArg (NumberLit "int" n)
pcase :: String -> [MstgArg] -> [String] -> MstgBinder -> String -> MstgExpr -> MstgExpr
pcase op args reps bd altRep body = MCase
  (MOp (MPrimOp op) args (map MstgRep reps) Nothing)
  bd (MPrimAlt (MstgRep altRep)) [defAlt body]
voidId :: MstgIdent
voidId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
soloConId :: MstgIdent
soloConId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
word8RepC, intRepC :: MstgRep
word8RepC = MstgRep "word8"
intRepC = MstgRep "int"
zeroLitArg :: MstgArg
zeroLitArg = MLitArg (NumberLit "int" "0")

data Cfg = Cfg
  { cfgStep :: String, cfgReadOp :: String, cfgWidenOp :: String
  , cfgExitIndex :: Bool, cfgExitApp :: Bool, cfgTailSwap :: Bool, cfgGuardSwap :: Bool
  , cfgReadAtLen :: Bool, cfgAccSwap :: Bool, cfgShadow :: Bool
  , cfgRename :: Bool, cfgTick :: Bool, cfgTag :: Bool
  , cfgReorder :: Bool, cfgWordLitStep :: Bool }
baseCfg :: Cfg
baseCfg = Cfg { cfgStep = "1", cfgReadOp = "indexWord8Array#"
              , cfgWidenOp = "word8ToWord#", cfgExitIndex = False, cfgExitApp = True
              , cfgTailSwap = False, cfgGuardSwap = False
              , cfgReadAtLen = False, cfgAccSwap = False
              , cfgShadow = False, cfgRename = False
              , cfgTick = False, cfgTag = False
              , cfgReorder = False, cfgWordLitStep = False }

-- Carrier identities, either the plain or the renamed spelling.
accI, idxI, baI, lenI, exitI, selfI :: Cfg -> MstgIdent
accI c = if cfgRename c then loc "s" 71 else loc "acc" 11
idxI c = if cfgRename c then loc "k" 72 else loc "i" 12
baI c = if cfgRename c then loc "arr#" 73 else loc "ba#" 13
lenI c = if cfgRename c then loc "bound#" 74 else loc "n#" 14
exitI c = if cfgRename c then loc "done" 75 else loc "$exit" 15
selfI c = if cfgRename c then loc "$loop" 76 else loc "$go" 10
byteI, idxNextI, wordI, intI, accNextI :: Cfg -> MstgIdent
byteI c = if cfgRename c then loc "bb" 77 else loc "byte" 16
idxNextI c = if cfgShadow c then idxI c
             else if cfgRename c then loc "k1" 78 else loc "i1" 17
wordI c = if cfgRename c then loc "ww" 79 else loc "w" 18
intI c = if cfgRename c then loc "wi" 80 else loc "wi" 19
accNextI c = if cfgRename c then loc "s1" 81 else loc "acc1" 20

workerBody :: Cfg -> MstgExpr
workerBody cfg = MCase
  (MOp (MPrimOp ">=#") gArgs [intRepC] Nothing)
  (b "g" ["int"] 21) (MPrimAlt intRepC)
  [defAlt stepE, litAlt "1" exitE]
  where
    gArgs = if cfgGuardSwap cfg
            then [arg (lenI cfg), arg (idxI cfg)]
            else [arg (idxI cfg), arg (lenI cfg)]
    exitE = if cfgExitApp cfg
            then MApp (exitI cfg) [arg (if cfgExitIndex cfg then idxI cfg else accI cfg)]
            else MVar (accI cfg)
    readIx = if cfgReadAtLen cfg then arg (lenI cfg) else arg (idxI cfg)
    readRep = if cfgReadOp cfg == "indexInt8Array#" then "int8" else "word8"
    accArgs = if cfgAccSwap cfg
              then [arg (intI cfg), arg (accI cfg)]
              else [arg (accI cfg), arg (intI cfg)]
    tailArgs = if cfgTailSwap cfg
               then [arg (idxNextI cfg), arg (accNextI cfg)]
               else [arg (accNextI cfg), arg (idxNextI cfg)]
    stepLit = if cfgWordLitStep cfg
              then MLitArg (NumberLit "word" (cfgStep cfg))
              else litA (cfgStep cfg)
    tagOf = if cfgTag cfg then Just (loc "tag" 95) else Nothing
    pcaseT op args reps bd' altRep body = MCase
      (MOp (MPrimOp op) args (map MstgRep reps) tagOf)
      bd' (MPrimAlt (MstgRep altRep)) [defAlt body]
    accTail = pcase "+#" accArgs ["int"] (bd accNextI "int") "int"
                (MApp (selfI cfg) tailArgs)
    widenTail = pcase (cfgWidenOp cfg) [arg (byteI cfg)] ["word"]
                  (bd wordI "word") "word"
                  (pcase "word2Int#" [arg (wordI cfg)] ["int"]
                    (bd intI "int") "int" accTail)
    stepTail = pcase "+#" [arg (idxI cfg), stepLit] ["int"]
                 (bd idxNextI "int") "int" widenTail
    innerE = if cfgReorder cfg
             then pcaseT (cfgReadOp cfg) [arg (baI cfg), readIx] [readRep]
                    (bd byteI readRep) readRep
                    (pcase (cfgWidenOp cfg) [arg (byteI cfg)] ["word"]
                       (bd wordI "word") "word"
                       (pcase "word2Int#" [arg (wordI cfg)] ["int"]
                          (bd intI "int") "int"
                          (pcase "+#" [arg (idxI cfg), stepLit] ["int"]
                             (bd idxNextI "int") "int" accTail)))
             else pcaseT (cfgReadOp cfg) [arg (baI cfg), readIx] [readRep]
                    (bd byteI readRep) readRep stepTail
    stepE = if cfgTick cfg then MTick "scan" innerE else innerE
    bd f rep = MstgBinder (f cfg) [MstgRep rep] Nothing

-- | The three-formal Addr IO shape (must decline: mutable span).
addrBody :: MstgExpr
addrBody = MCase
  (MOp (MPrimOp ">=#") [arg aIdx, arg aLen] [intRepC] Nothing)
  (b "g" ["int"] 54) (MPrimAlt intRepC)
  [defAlt stepE, litAlt "1" (MApp aExit [MVarArg voidId, arg aAcc])]
  where
    aAcc = loc "acc" 41; aIdx = loc "i" 42; aLen = loc "n" 45
    aExit = loc "$exit" 46; aPtr = loc "ptr" 44; aSelf = loc "$go" 40
    stepE = pcase "plusAddr#" [arg aPtr, arg aIdx] ["addr"]
              (b "p1" ["addr"] 47) "addr"
              (MCase (MOp (MPrimOp "readWord8OffAddr#")
                        [arg (loc "p1" 47), zeroLitArg, MVarArg voidId]
                        [word8RepC] Nothing)
                (b "s1" ["word8"] 49) (MAlgAlt soloConId)
                [MstgAlt (MDataAlt soloConId) [b "byte" ["word8"] 48]
                  (pcase "+#" [arg aIdx, litA "1"] ["int"]
                    (b "i1" ["int"] 50) "int"
                    (pcase "word8ToWord#" [arg (loc "byte" 48)] ["word"]
                      (b "w" ["word"] 51) "word"
                      (pcase "word2Int#" [arg (loc "w" 51)] ["int"]
                        (b "wi" ["int"] 52) "int"
                        (pcase "+#" [arg aAcc, arg (loc "wi" 52)] ["int"]
                          (b "acc1" ["int"] 53) "int"
                          (MApp aSelf [arg (loc "acc1" 53), arg (loc "i1" 50)
                                      , MVarArg voidId])))))] )

modOf :: Cfg -> MstgModule
modOf cfg = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = []
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    exitBind = MstgBind (MstgBinder (exitI cfg) [MstgRep "lifted"] Nothing)
      -- A nonempty capture makes the exit an LJoin. An ordinary
      -- closed function is carried as a reference in the worker.
      (MClosure "jumped-to" "current" [lenI cfg] [b "r" ["int"] 90]
        (MOp (MPrimOp "+#") [arg (loc "r" 90), arg (lenI cfg)] [intRepC] Nothing)
        (Just [intRepC]) Nothing)
    workerBind = MstgBind (MstgBinder (selfI cfg) [MstgRep "lifted"] (Just False))
      (MClosure "jumped-to" "current"
        [selfI cfg, baI cfg, exitI cfg, lenI cfg]
        [MstgBinder (accI cfg) [intRepC] Nothing
        , MstgBinder (idxI cfg) [intRepC] Nothing]
        (workerBody cfg) (Just [intRepC]) Nothing)
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] outerArgs
        (MLetNoEscape False [exitBind]
          (MLetNoEscape True [workerBind]
            (MApp (selfI cfg) [litA "0", litA "0"])))
        (Just [intRepC]) Nothing)
    outerArgs = [MstgBinder (baI cfg) [MstgRep "unlifted"] Nothing
                , MstgBinder (lenI cfg) [intRepC] Nothing]

addrModOf :: MstgModule
addrModOf = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon soloConId (loc "solo" 60) 1 1 (FieldReps [word8RepC])]
  , mstgTyCons = [MstgTyCon (loc "solo" 60) [(soloConId, 1)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    exitBind = MstgBind (MstgBinder (loc "$exit" 46) [MstgRep "lifted"] Nothing)
      (MClosure "jumped-to" "current" [] [b "u" [] 93, b "r" ["int"] 94]
        (MVar (loc "r" 94)) (Just [intRepC]) Nothing)
    workerBind = MstgBind (MstgBinder (loc "$go" 40) [MstgRep "lifted"] (Just False))
      (MClosure "jumped-to" "current"
        [loc "$go" 40, loc "ptr" 44, loc "$exit" 46, loc "n" 45]
        [b "acc" ["int"] 41, b "i" ["int"] 42, b "s" [] 43]
        addrBody (Just [intRepC]) Nothing)
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" []
        [b "ptr" ["addr"] 95, b "n" ["int"] 96]
        (MLetNoEscape False [exitBind]
          (MLetNoEscape True [workerBind]
            (MApp (loc "$go" 40) [litA "0", litA "0", MVarArg voidId])))
        (Just [intRepC]) Nothing)

hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = any (isInfixOf entry . BS.unpack . snd) (prodClasses prog)
  where
    bytes = map (fromIntegral . ord :: Char -> Word8) needle
    entry = [1, fromIntegral (length bytes `div` 256),
             fromIntegral (length bytes `mod` 256)] ++ bytes
hasMarker :: ProductionProgram -> Bool
hasMarker prog = hasUtf8 "sumWord8Strip" prog
  && hasUtf8 "(Lghcjvm/rts/Fiber;Ljava/lang/Object;JJ)J" prog
  && not (hasUtf8 "sumUnsignedBytes" prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectFast :: String -> MstgModule -> IO ()
expectFast label md = case lowerProductionArchive [md] of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right (classes, _) -> unless (hasMarker (ProductionProgram moduleName classes))
    (failCheck (label ++ " emitted no sumWord8Strip linkage"))
expectGuest :: String -> MstgModule -> IO ()
expectGuest label md = case lowerProductionArchive [md] of
  Left why -> failCheck (label ++ " refused instead of guest fallback: " ++ why)
  Right (classes, _) -> unless (not (hasUtf8 "sumWord8Strip"
      (ProductionProgram moduleName classes)))
    (failCheck (label ++ " unexpectedly emitted sumWord8Strip linkage"))
-- | Refusal is also a correct outcome here (the deviation may make
-- the eager primop spine itself ill-laned); the marker must not link.
expectNoMarker :: String -> MstgModule -> IO ()
expectNoMarker label md = case lowerProductionArchive [md] of
  Left _ -> pure ()
  Right (classes, _) -> unless (not (hasUtf8 "sumWord8Strip"
      (ProductionProgram moduleName classes)))
    (failCheck (label ++ " unexpectedly emitted sumWord8Strip linkage"))

main :: IO ()
main = do
  -- (R)/(+): exact production shape links the strip (absent pre-fix).
  expectFast "+exact" (modOf baseCfg)
  -- (+): accumulator add commuted; unrelated binder names.
  expectFast "+acc-commuted" (modOf baseCfg { cfgAccSwap = True })
  expectFast "+renamed" (modOf baseCfg { cfgRename = True })
  -- (-): single-clause deviations lower on the guest fallback.
  expectGuest "-step-2" (modOf baseCfg { cfgStep = "2" })
  expectGuest "-exit-not-app" (modOf baseCfg { cfgExitApp = False })
  expectGuest "-exit-index" (modOf baseCfg { cfgExitIndex = True })
  expectGuest "-tail-swapped" (modOf baseCfg { cfgTailSwap = True })
  expectGuest "-guard-swapped" (modOf baseCfg { cfgGuardSwap = True })
  expectGuest "-read-at-len" (modOf baseCfg { cfgReadAtLen = True })
  expectGuest "-peel-reordered" (modOf baseCfg { cfgReorder = True })
  -- (-): deviations that may also refuse the eager spine.
  expectNoMarker "-signed-read"
    (modOf baseCfg { cfgReadOp = "indexInt8Array#" })
  expectNoMarker "-widen-store"
    (modOf baseCfg { cfgWidenOp = "writeWord8Array#" })
  expectNoMarker "-shadow-idx" (modOf baseCfg { cfgShadow = True })
  expectNoMarker "-tick-step" (modOf baseCfg { cfgTick = True })
  expectNoMarker "-tagged-read" (modOf baseCfg { cfgTag = True })
  expectNoMarker "-word-lit-step" (modOf baseCfg { cfgWordLitStep = True })
  expectNoMarker "-addr-shape" addrModOf
  putStrLn "JvmProductionScanStripCheck ok=17"
