-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the symbolic @RtsFlags@ trace-user byte read
-- (slot traceflagtests, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: probe22 staged @GHC.Internal.Debug.Trace.traceEventIO@
--   \/ @traceEvent@ (and the @traceMarker@ twins) failing with
--   @addr-math operand for plusAddr# must be a variable@, because the
--   pinned corpus starts from a @LabelLit "RtsFlags" "data"@ literal.
-- * Positive: the exact corpus nesting -- @MCase@ over
--   @plusAddr# (RtsFlags data) 392@, then @MCase@ over
--   @plusAddr# wild 11@, then @readWord8OffAddr# p 0 state@ -- emits
--   @TraceSink.userTraceFlag ()Z@ widened on the word lane. The
--   direct literal read at 403 and the 403+0 split emit the same call.
-- * Negative: off-by-one at either @plusAddr#@ step or at the read
--   index, the unsupported @392+0@ flag byte, a non-constant index, a
--   wrong result rep, a non-state token, and any escape of the field
--   address as an @eqAddr#@ operand all refuse fail-closed.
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
unitName = "main"; moduleName = "TraceflagtestsCheck"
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
p0Id, p1Id, fId :: MstgIdent
p0Id = loc "wild" 10; p1Id = loc "sat" 11; fId = loc "f" 5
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
-- | @case base of wild -> body@ (the @addr@ prim-case shape).
addrCase :: MstgExpr -> MstgBinder -> MstgExpr -> MstgExpr
addrCase scrut binder body = MCase scrut binder (MPrimAlt (MstgRep "addr"))
  [MstgAlt MDefaultAlt [] body]
plusAddr :: MstgArg -> String -> MstgExpr
plusAddr base delta = MOp (MPrimOp "plusAddr#") [base, intL delta]
  [MstgRep "addr"] Nothing
-- | @case readWord8OffAddr# base idx state of MkSolo# f -> f@.
readCase :: MstgArg -> MstgArg -> MstgArg -> String -> MstgExpr
readCase base idx state rep = MCase
  (MOp (MPrimOp "readWord8OffAddr#") [base, idx, state] [MstgRep rep] Nothing)
  (b "ds" [rep] 9) (MMultiAlt 1)
  [MstgAlt (MDataAlt soloCon) [b "f" [rep] 5] (MVar fId)]
-- | The exact corpus nesting: 392 to TraceFlags, then 11 to @user@.
traceMod :: String -> String -> MstgArg -> MstgArg -> MstgModule
traceMod d1 d2 idx state = mkMod ["word8"]
  (addrCase (plusAddr rtsFlagsLit d1) (b "wild" ["addr"] 10)
    (addrCase (plusAddr (MVarArg p0Id) d2) (b "sat" ["addr"] 11)
      (readCase (MVarArg p1Id) idx state "word8")))
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> IO ()
expectCall label m = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog)
    ["ghcjvm/rts/TraceSink", "userTraceFlag", "()Z"])
    (failCheck (label ++ " emitted no TraceSink.userTraceFlag call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
voidArg, rwArg, badState :: MstgArg
voidArg = MVarArg voidG; rwArg = MVarArg rwG; badState = va "sat" 11
main :: IO ()
main = do
  -- (+) regression/positive: exact 392+11 corpus nesting, both tokens.
  expectCall "traceflag-392+11-void" (traceMod "392" "11" (intL "0") voidArg)
  expectCall "traceflag-392+11-realWorld"
    (traceMod "392" "11" (intL "0") rwArg)
  -- (+) positive: split invariance (403+0) and the direct literal read.
  expectCall "traceflag-403+0" (traceMod "403" "0" (intL "0") voidArg)
  expectCall "traceflag-direct-403"
    (mkMod ["word8"] (readCase rtsFlagsLit (intL "403") voidArg "word8"))
  -- (-) off-by-one at the first step, the second step, and the read.
  expectLeft "off-by-one-391" (runMod (traceMod "391" "11" (intL "0") voidArg))
    "unsupported RTS flag byte offset"
  expectLeft "off-by-one-+10" (runMod (traceMod "392" "10" (intL "0") voidArg))
    "unsupported RTS flag byte offset"
  expectLeft "off-by-one-read1"
    (runMod (traceMod "392" "11" (intL "1") voidArg))
    "unsupported RTS flag byte offset"
  -- (-) the TraceFlags base byte itself is not the user flag.
  expectLeft "unsupported-flag-392+0"
    (runMod (traceMod "392" "0" (intL "0") voidArg))
    "unsupported RTS flag byte offset"
  -- (-) state token, non-constant index, and wrong result rep.
  expectLeft "bad-state" (runMod (traceMod "392" "11" (intL "0") badState))
    "RTS flag read requires constant Int# index, State# and Word8# result"
  expectLeft "variable-index" (runMod (traceMod "392" "11" badState voidArg))
    "RTS flag read requires constant Int# index, State# and Word8# result"
  expectLeft "wrong-reps" (runMod (mkMod ["word"]
    (addrCase (plusAddr rtsFlagsLit "392") (b "wild" ["addr"] 10)
      (addrCase (plusAddr (MVarArg p0Id) "11") (b "sat" ["addr"] 11)
        (readCase (MVarArg p1Id) (intL "0") voidArg "word")))))
    "RTS flag read requires constant Int# index, State# and Word8# result"
  -- (-) the field address must not escape as a value.
  expectLeft "field-address-escape" (runMod (mkMod ["int"]
    (addrCase (plusAddr rtsFlagsLit "392") (b "wild" ["addr"] 10)
      (addrCase (plusAddr (MVarArg p0Id) "11") (b "sat" ["addr"] 11)
        (MOp (MPrimOp "eqAddr#") [MVarArg p1Id, MVarArg p1Id]
          [MstgRep "int"] Nothing)))))
    "RTS flag address cannot escape as a value"
  putStrLn "JvmProductionTraceflagtestsCheck: ok"
