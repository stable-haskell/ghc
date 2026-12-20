-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the finite guarded counted byte-store strip
-- (Note [Finite guarded counted byte-store strip] in the
-- production emitter): a recursive worker over @(i, void)@
-- capturing its self lane, an array carrier, a boxed seed and a
-- bound, whose counted loop bound-cases @i >= bound@, cases the
-- seed on @I#@, then splits on @remInt#@ by a literal divisor,
-- applies a one-formal exit join in both alternatives (computed
-- word in the default arm, literal 0 in the zero arm), and the
-- join body narrows the word, writes one byte at @i@ and
-- tail-applies the worker at @i + 1@, must link
-- @ghcjvm\/rts\/ByteArrayOps.writeWord8Strip@ through the public
-- emitter ('lowerProductionArchive'), leaving the original worker
-- as the exact eager fallback.
--
-- * Regression (pre-fix reproducer on base 90f1d3205): no
--   @writeWord8Strip@ linkage exists in the tree, so every "+"
--   leg below fails on the base emitter while the "-" legs
--   already lower on the guest fallback.
-- * Positive: the exact production shape (divisor 251), the same
--   shape at divisor 7, both link the marker.
-- * Negative (declines never link the marker): a mask literal
--   differing from the divisor, a zero or negative divisor, a
--   write index other than the loop index, a next-index literal
--   other than one, a seed field with the wrong rep, swapped or
--   surplus recursive arguments, a next-index binder shadowing
--   the loop index, and either outer case binder (bound-case or
--   seed-case) carrying a live key (loop index / array) -- all
--   lower (or refuse) with no marker.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionByteStripCheck.hs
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
unitName = "main"; moduleName = "ByteStripCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
arg :: MstgIdent -> MstgArg
arg = MVarArg
op2 :: String -> MstgArg -> MstgArg -> MstgExpr
op2 name a1 a2 = MOp (MPrimOp name) [a1, a2] [MstgRep "int"] Nothing
defAlt :: MstgExpr -> MstgAlt
defAlt body = MstgAlt MDefaultAlt [] body
primCase :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
primCase s bd alts = MCase s bd (MPrimAlt (MstgRep "int")) alts
litA :: String -> MstgArg
litA n = MLitArg (NumberLit "int" n)
litAlt :: String -> MstgExpr -> MstgAlt
litAlt n body = MstgAlt (MLitAlt (NumberLit "int" n)) [] body
wId, iId :: MstgIdent
wId = loc "w" 70; iId = loc "i" 2
seedId, nId, arrId, joinId, dsId, yId :: MstgIdent
seedId = loc "seed" 80; nId = loc "n" 82; arrId = loc "arr" 84
joinId = loc "j" 83; dsId = loc "ds" 42; yId = loc "y" 41
xId, rrId, aId, bbId, cId, dId, eId :: MstgIdent
xId = loc "x" 44; rrId = loc "rr" 51; aId = loc "a" 60
bbId = loc "b" 61; cId = loc "c" 62; dId = loc "d" 63; eId = loc "e" 64
w46Id, w47Id :: MstgIdent
w46Id = loc "w46" 46; w47Id = loc "w47" 47
voidId, intTyId, intConId, unitConId :: MstgIdent
voidId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
intTyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "t" "Int" Nothing Nothing
intConId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "I#" Nothing Nothing
unitConId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(##)" Nothing Nothing

data Cfg = Cfg
  { cfgDiv :: String, cfgMask :: String, cfgWriteN :: Bool
  , cfgNext :: String, cfgYRep :: String, cfgRec :: Int
  , cfgLwIdx :: Bool, cfgWildArr :: Bool }
baseCfg :: Cfg
baseCfg = Cfg { cfgDiv = "251", cfgMask = "251", cfgWriteN = False
              , cfgNext = "1", cfgYRep = "int", cfgRec = 0
              , cfgLwIdx = False, cfgWildArr = False }

-- | Join body: narrow, write one byte at the loop index (or, in
-- the negative leg, at the bound), tail-apply at index + next.
joinBody :: Cfg -> MstgExpr
joinBody cfg = MCase
  (MOp (MPrimOp "int2Word#") [arg dsId] [MstgRep "word"] Nothing)
  (b "w46" ["word"] 46) (MPrimAlt (MstgRep "word"))
  [defAlt (MCase
    (MOp (MPrimOp "wordToWord8#") [arg w46Id] [MstgRep "word8"] Nothing)
    (b "w47" ["word8"] 47) (MPrimAlt (MstgRep "word8"))
    [defAlt writeCase])]
  where
    writeIx = if cfgWriteN cfg then arg nId else arg iId
    writeCase = MCase
      (MOp (MPrimOp "writeWord8Array#")
        [arg arrId, writeIx, arg w47Id, MVarArg voidId] [] Nothing)
      (b "s2" [] 48) (MMultiAlt 0)
      [MstgAlt (MDataAlt unitConId) [] tailExpr]
    tailExpr = primCase (op2 "+#" (arg iId) (litA (cfgNext cfg)))
      nxtB
      [defAlt (MApp wId appArgs)]
    nxtB = if cfgRec cfg == 3 then b "i" ["int"] 2 else b "s1" ["int"] 32
    appArgs = case cfgRec cfg of
      1 -> [MVarArg voidId, arg (binderIdent nxtB)]
      2 -> [arg (binderIdent nxtB), MVarArg voidId, arg (binderIdent nxtB)]
      _ -> [arg (binderIdent nxtB), MVarArg voidId]

-- | Negative-adjust chain in the rem default arm, ending by
-- applying the join directly to the computed word (the verified
-- production shape: the ds case binder is the join formal, inserted
-- by the exit-join inline at each application site).
negChain :: Cfg -> MstgExpr
negChain cfg =
  primCase (op2 "<#" (arg xId) (litA "0")) (b "a" ["int"] 60)
    [defAlt (primCase (op2 "andI#" (arg aId) (litA "1")) (b "b" ["int"] 61)
      [defAlt (primCase (op2 "-#" (litA "0") (arg bbId)) (b "c" ["int"] 62)
        [defAlt (primCase (op2 "andI#" (arg cId) (litA (cfgMask cfg)))
            (b "d" ["int"] 63)
          [defAlt (primCase (op2 "+#" (arg rrId) (arg dId)) (b "e" ["int"] 64)
            [defAlt (MApp joinId [arg eId])])])])])]
remCase :: Cfg -> MstgExpr
remCase cfg = primCase
  (op2 "remInt#" (arg xId) (litA (cfgDiv cfg))) (b "rr" ["int"] 51)
  [ defAlt (negChain cfg)
  , litAlt "0" (MApp joinId [litA "0"]) ]

workerBody :: Cfg -> MstgExpr
workerBody cfg =
  primCase (op2 ">=#" (arg iId) (arg nId)) lwB
    [ defAlt seedCase
    , litAlt "1" (MVar iId) ]
  where
    -- Negative legs: the outer binders carry a live key (the loop
    -- index / the array), capturing the uses the trial would replay.
    lwB = if cfgLwIdx cfg then b "i" ["int"] 2 else b "lv" ["int"] 31
    wildB = if cfgWildArr cfg then b "arr" ["lifted"] 84 else b "wild" ["lifted"] 40
    seedCase = MCase (MVar seedId) wildB
      (MAlgAlt intTyId)
      [MstgAlt (MDataAlt intConId) [b "y" [cfgYRep cfg] 41] addCase]
    addCase = primCase (op2 "+#" (arg iId) (arg yId)) (b "x" ["int"] 44)
      [defAlt (MLetNoEscape False [joinBind] (remCase cfg))]
    joinBind = MstgBind (MstgBinder joinId [MstgRep "lifted"] Nothing)
      (MClosure "jumped-to" "current" [wId, iId, arrId] [b "ds" ["int"] 42]
        (joinBody cfg) (Just [MstgRep "int"]) Nothing)

modOf :: Cfg -> MstgModule
modOf cfg = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon intConId intTyId 1 1 (FieldReps [MstgRep "int"])]
  , mstgTyCons = [MstgTyCon intTyId [(intConId, 1)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] outerArgs
        (MLetNoEscape True [workerBind] (MApp wId entryArgs))
        (Just [MstgRep "int"]) Nothing)
    workerBind = MstgBind (MstgBinder wId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "dont-care" [wId, arrId, seedId, nId]
        [b "i" ["int"] 2, b "void" [] 4] (workerBody cfg)
        (Just [MstgRep "int"]) Nothing)
    outerArgs = [b "i0" ["int"] 1, b "n" ["int"] 82
                , b "seed" ["lifted"] 80, b "arr" ["lifted"] 84]
    entryArgs = [arg (loc "i0" 1), MVarArg voidId]

hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = any (isInfixOf entry . BS.unpack . snd) (prodClasses prog)
  where
    bytes = map (fromIntegral . ord :: Char -> Word8) needle
    entry = [1, fromIntegral (length bytes `div` 256),
             fromIntegral (length bytes `mod` 256)] ++ bytes
hasMarker :: ProductionProgram -> Bool
hasMarker prog = hasUtf8 "writeWord8Strip" prog
  && hasUtf8 "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;JJJ[J)J" prog
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectFast :: String -> Cfg -> IO ()
expectFast label cfg = case lowerProductionArchive [modOf cfg] of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right (classes, _) -> unless (hasMarker (ProductionProgram moduleName classes))
    (failCheck (label ++ " emitted no writeWord8Strip linkage"))
expectGuest :: String -> Cfg -> IO ()
expectGuest label cfg = case lowerProductionArchive [modOf cfg] of
  Left why -> failCheck (label ++ " refused instead of guest fallback: " ++ why)
  Right (classes, _) -> unless (not (hasUtf8 "writeWord8Strip"
      (ProductionProgram moduleName classes)))
    (failCheck (label ++ " unexpectedly emitted writeWord8Strip linkage"))
-- | Refusal is also a correct outcome here (the deviation may make
-- the eager primop spine itself ill-laned); the marker must not link.
expectNoMarker :: String -> Cfg -> IO ()
expectNoMarker label cfg = case lowerProductionArchive [modOf cfg] of
  Left _ -> pure ()
  Right (classes, _) -> unless (not (hasUtf8 "writeWord8Strip"
      (ProductionProgram moduleName classes)))
    (failCheck (label ++ " unexpectedly emitted writeWord8Strip linkage"))

main :: IO ()
main = do
  -- (R)/(+): exact production shape links the marker (absent pre-fix).
  expectFast "+exact-251" baseCfg
  -- (+): the same family at another divisor.
  expectFast "+alt-divisor-7" baseCfg { cfgDiv = "7", cfgMask = "7" }
  -- (-): single-clause deviations lower on the guest fallback.
  expectGuest "-mask-mismatch" baseCfg { cfgMask = "250" }
  expectGuest "-zero-divisor" baseCfg { cfgDiv = "0", cfgMask = "0" }
  expectGuest "-negative-divisor" baseCfg { cfgDiv = "-251", cfgMask = "-251" }
  expectGuest "-write-at-bound" baseCfg { cfgWriteN = True }
  expectGuest "-next-literal-2" baseCfg { cfgNext = "2" }
  expectNoMarker "-seed-field-word" baseCfg { cfgYRep = "word" }
  expectNoMarker "-rec-args-swapped" baseCfg { cfgRec = 1 }
  expectNoMarker "-rec-args-surplus" baseCfg { cfgRec = 2 }
  expectNoMarker "-next-binder-shadow" baseCfg { cfgRec = 3 }
  -- (-)/(R): an outer binder carrying a live key captures the matched
  -- uses; the exact shape (above) still links, these never do.
  expectNoMarker "-outer-lw-shadow-idx" baseCfg { cfgLwIdx = True }
  expectNoMarker "-outer-wild-shadow-arr" baseCfg { cfgWildArr = True }
  putStrLn "JvmProductionByteStripCheck ok=13"
