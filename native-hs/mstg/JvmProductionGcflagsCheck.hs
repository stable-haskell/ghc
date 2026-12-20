-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the symbolic @RtsFlags@ GCFlags field reads
-- (slot flags243, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @T12870g@/@T12870h@ (reading @generations@ via
--   @getGCFlags@) and @stack004@ (reading @maxStkSize@) refused with
--   @production-rts: unknown import (base-4.22.0.0, GHC.RTS.Flags, ...)@
--   because the defining module was deferred out of the closure.
--   A second regression: the @read*@\/@index*@ primops take a
--   scaled element index, not a byte offset -- @generations@
--   (byte 84) is Word32 index 21, and treating 84 as the index
--   (byte 336) must refuse.
-- * Positive: the exact pinned GC_FLAGS peeks @readWord32OffAddr#@
--   at element index 21 (@generations@, byte 84) and 3
--   (@maxStkSize@, byte 12), the bool byte at 105 (@ringBell@,
--   Word8 x1), the double at element index 7 (@oldGenFactor@,
--   byte 56), the word at element index 18 (@heapBase@, byte
--   144), and the pointer at 0 (@statsFile@) over the
--   @RtsFlags@ data label emit the matching
--   @ghcjvm\\/rts\\/RtsFlags@ getter calls; a split offset
--   (@plusAddr#@ byte base 80 then Word32 index 1) and the
--   pre-existing trace-user byte at 392+11 emit the same calls
--   as the direct forms.
-- * Negative: a byte offset fed as an element index, off-by-one
--   element indices, negative and signed-overflow-laundering
--   indices (2^62+21 x4 would wrap to byte 84), a Word32 read of
--   the pointer field, a Word64 read of a Word field, Int64\/
--   Int32\/Int peeks over the symbolic carrier, wrong result
--   reps, a bad state token, a non-constant index, and the pure
--   @index*@ twins all refuse fail-closed.
--
-- Standalone (coordinator-run):
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionGcflagsCheck.hs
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
unitName = "main"; moduleName = "GcflagsCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
glob :: String -> String -> String -> String -> MstgIdent
glob u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
voidG, rwG :: MstgIdent
voidG = glob "ghc-internal" "GHC.Internal.Prim" "v" "void#"
rwG = glob "ghc-internal" "GHC.Internal.Prim" "v" "realWorld#"
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
va :: String -> Integer -> MstgArg
va n o = MVarArg (loc n o)
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
rtsFlagsLit :: MstgArg
rtsFlagsLit = MLitArg (LabelLit "RtsFlags" "data")
fId :: MstgIdent
fId = loc "f" 5
-- | @entry -> body@ at the given physical result reps.
mkMod :: [String] -> MstgExpr -> MstgModule
mkMod res body = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [b "s" ["void"] 99] body
        (Just (map MstgRep res)) Nothing)
-- | @case prim base idx state of MkSolo# f -> f@ (stateful read).
readMod :: String -> String -> MstgArg -> MstgArg -> MstgArg -> MstgModule
readMod prim rep base idx state = mkMod [rep] body
  where
    scrut = MOp (MPrimOp prim) [base, idx, state] [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 5] (MVar fId)]
p0Id :: MstgIdent
p0Id = loc "wild" 10
-- | @case plusAddr# base delta of wild -> body@ (byte-delta base).
addrCase :: MstgExpr -> MstgExpr -> MstgExpr
addrCase scrut body = MCase scrut (b "wild" ["addr"] 10) (MPrimAlt (MstgRep "addr"))
  [MstgAlt MDefaultAlt [] body]
plusAddr :: MstgArg -> String -> MstgExpr
plusAddr base delta = MOp (MPrimOp "plusAddr#") [base, intL delta]
  [MstgRep "addr"] Nothing
-- | Split form: @plusAddr#@ byte base, then a scaled element read.
splitMod :: String -> String -> String -> MstgArg -> MstgModule
splitMod prim rep byteBase idx = mkMod [rep]
  (addrCase (plusAddr rtsFlagsLit byteBase)
    (caseFromRead (MVarArg p0Id) idx))
  where
    caseFromRead base ix = MCase (MOp (MPrimOp prim) [base, ix, MVarArg voidG]
      [MstgRep rep] Nothing) (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 5] (MVar fId)]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> [String] -> MstgModule -> IO ()
expectCall label needles m = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
flagsCall :: String -> String -> [String]
flagsCall meth desc = ["ghcjvm/rts/RtsFlags", meth, desc]
main :: IO ()
main = do
  -- (+) generations element index 21 = byte 84 (T12870g/h) and
  -- maxStkSize index 3 = byte 12 (stack004): scaled, not bytes.
  expectCall "generations-idx21-void" (flagsCall "generations" "()I")
    (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (intL "21") (MVarArg voidG))
  expectCall "generations-idx21-realWorld" (flagsCall "generations" "()I")
    (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (intL "21") (MVarArg rwG))
  expectCall "maxStkSize-idx3" (flagsCall "gcMaxStkSizeWords" "()J")
    (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (intL "3") (MVarArg voidG))
  expectCall "giveStats-idx2" (flagsCall "gcGiveStats" "()J")
    (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (intL "2") (MVarArg voidG))
  -- (+) one field of every remaining pinned-unit family, scaled.
  expectCall "ringBell-105" (flagsCall "ringBell" "()Z")
    (readMod "readWord8OffAddr#" "word8" rtsFlagsLit (intL "105") (MVarArg voidG))
  expectCall "oldGenFactor-idx7"
    (flagsCall "gcOldGenFactor" "()D" ++ ["doubleToRawLongBits", "(D)J"])
    (readMod "readDoubleOffAddr#" "double" rtsFlagsLit (intL "7") (MVarArg voidG))
  expectCall "compactThreshold-idx12"
    (flagsCall "gcCompactThreshold" "()D" ++ ["doubleToRawLongBits", "(D)J"])
    (readMod "readDoubleOffAddr#" "double" rtsFlagsLit (intL "12") (MVarArg voidG))
  expectCall "heapBase-idx18" (flagsCall "gcHeapBase" "()J")
    (readMod "readWordOffAddr#" "word" rtsFlagsLit (intL "18") (MVarArg voidG))
  expectCall "idleGCDelay-idx14" (flagsCall "gcIdleGCDelayTime" "()J")
    (readMod "readWord64OffAddr#" "word64" rtsFlagsLit (intL "14") (MVarArg voidG))
  expectCall "statsFile-idx0" (flagsCall "gcStatsFileAddr" "()Lghcjvm/rts/Addr;")
    (readMod "readAddrOffAddr#" "addr" rtsFlagsLit (intL "0") (MVarArg voidG))
  -- (+) split offsets: plusAddr# byte base + scaled element index.
  expectCall "generations-split-80+idx1" (flagsCall "generations" "()I")
    (splitMod "readWord32OffAddr#" "word32" "80" (intL "1"))
  expectCall "oldGenFactor-split-48+idx1"
    (flagsCall "gcOldGenFactor" "()D" ++ ["doubleToRawLongBits", "(D)J"])
    (splitMod "readDoubleOffAddr#" "double" "48" (intL "1"))
  -- (+) pre-existing trace-user byte lane unchanged.
  expectCall "trace-user-403" ["ghcjvm/rts/TraceSink", "userTraceFlag", "()Z"]
    (readMod "readWord8OffAddr#" "word8" rtsFlagsLit (intL "403") (MVarArg voidG))
  -- (-) regression: a byte offset fed as an element index refuses
  -- (84 as Word32 index is byte 336; 56 as Double index is byte 448).
  expectLeft "generations-byte-as-index-84"
    (runMod (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (intL "84") (MVarArg voidG)))
    "unsupported RTS flag"
  expectLeft "oldGenFactor-byte-as-index-56"
    (runMod (readMod "readDoubleOffAddr#" "double" rtsFlagsLit (intL "56") (MVarArg voidG)))
    "unsupported RTS flag"
  -- (-) off-by-one element indices and wrong-primop offsets refuse.
  expectLeft "generations-idx20"
    (runMod (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (intL "20") (MVarArg voidG)))
    "unsupported RTS flag"
  expectLeft "generations-idx22"
    (runMod (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (intL "22") (MVarArg voidG)))
    "unsupported RTS flag"
  -- (-) negative and signed-overflow-laundering indices refuse:
  -- (2^62+21)*4 wraps to byte 84 and (2^61+14)*8 wraps to byte 112
  -- in Int64 arithmetic, but neither is a pinned field here.
  expectLeft "generations-negative-idx"
    (runMod (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (intL "-1") (MVarArg voidG)))
    "scaled index out of bounds"
  expectLeft "oldGenFactor-negative-idx"
    (runMod (readMod "readDoubleOffAddr#" "double" rtsFlagsLit (intL "-7") (MVarArg voidG)))
    "scaled index out of bounds"
  expectLeft "generations-overflow-launder"
    (runMod (readMod "readWord32OffAddr#" "word32" rtsFlagsLit
      (intL "4611686018427387925") (MVarArg voidG)))
    "scaled index out of bounds"
  expectLeft "idleGCDelay-overflow-launder"
    (runMod (readMod "readWord64OffAddr#" "word64" rtsFlagsLit
      (intL "2305843009213693966") (MVarArg voidG)))
    "scaled index out of bounds"
  expectLeft "word32-of-pointer-idx0"
    (runMod (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (intL "0") (MVarArg voidG)))
    "addr load carrier"
  expectLeft "word64-of-heapBase-idx18"
    (runMod (readMod "readWord64OffAddr#" "word64" rtsFlagsLit (intL "18") (MVarArg voidG)))
    "unsupported RTS flag"
  -- (-) no other peek over the symbolic carrier is admitted:
  -- no GC field is Int64 (RtsTime is Word64), and Int32\/Int
  -- spellings at a GC field index refuse fail-closed.
  expectLeft "int64-of-idleGCDelay-idx14"
    (runMod (readMod "readInt64OffAddr#" "int64" rtsFlagsLit (intL "14") (MVarArg voidG)))
    "unsupported RTS flag"
  expectLeft "int32-of-generations-idx21"
    (runMod (readMod "readInt32OffAddr#" "int32" rtsFlagsLit (intL "21") (MVarArg voidG)))
    "unsupported RTS flag"
  expectLeft "int-of-heapBase-idx18"
    (runMod (readMod "readIntOffAddr#" "int" rtsFlagsLit (intL "18") (MVarArg voidG)))
    "unsupported RTS flag"
  expectLeft "word8-off-by-one-402"
    (runMod (readMod "readWord8OffAddr#" "word8" rtsFlagsLit (intL "402") (MVarArg voidG)))
    "unsupported RTS flag byte offset"
  -- (-) wrong reps, bad state token, non-constant index, index twin.
  expectLeft "generations-wrong-reps"
    (runMod (readMod "readWord32OffAddr#" "word" rtsFlagsLit (intL "21") (MVarArg voidG)))
    "requires result reps"
  expectLeft "generations-bad-state"
    (runMod (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (intL "21") (va "sat" 11)))
    "RTS flag read requires constant Int# index, State#"
  expectLeft "generations-variable-index"
    (runMod (readMod "readWord32OffAddr#" "word32" rtsFlagsLit (va "sat" 11) (MVarArg voidG)))
    "RTS flag read requires constant Int# index, State#"
  expectLeft "generations-index-twin"
    (runMod (mkMod ["word32"]
      (MOp (MPrimOp "indexWord32OffAddr#") [rtsFlagsLit, intL "21"]
        [MstgRep "word32"] Nothing)))
    "unsupported RTS flag field offset for index addr load"
  putStrLn "JvmProductionGcflagsCheck: ok"
