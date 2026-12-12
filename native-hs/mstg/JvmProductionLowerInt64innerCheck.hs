-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the Int64 straight-word lane in
-- 'JvmProductionLower' (slot int64inner, Goal 0037), through the
-- public emitter only: 'lowerProductionArchive'. No helper exports.
--
-- * Regression: probe28's exact refusals -- @plusInt64#@ in
--   @GHC.Internal.Int.$w$cmod@ and @subInt64#@ in @$w$cdiv@ --
--   recompute through the straight-word lane, which called
--   'lowerClosurePrimop' directly (its arity table has no
--   @Int64#@ arithmetic spellings) instead of 'lowerInt64Ops'.
--   The straight-thunk module below failed there before the fix.
-- * Positive: the straight recomputation emits @ladd@\/@lsub@;
--   a nullary jumped-to join (now @LJoin@ for every shape) whose
--   case arm is @plusInt64#@ emits @ladd@; @subInt64#@ as a word
--   case scrutinee emits @lsub@. All @result_reps [int64]@ over
--   two @int64@ operands, mirroring @Primops.sizedSpecs@ (signed
--   64-bit) and @SizedFamily@ (raw @ladd@\/@lsub@, width-64
--   narrowing is the identity).
-- * Negative: wrong declared reps (@[int]@) and wrong arity in
--   the straight thunk refuse with the int64 diagnostic (never
--   fall through to the closure table); the out-of-family
--   @quotRemInt64#@ stays fail-closed as unsupported.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLowerInt64innerCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import Data.Word (Word8)
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, modName :: String
unitName = "main"
modName = "Int64innerCheck"
top :: String -> MstgIdent
top name = MstgIdent (Just unitName) (Just modName) "v" name Nothing Nothing
xIdent, satIdent, jIdent, wildIdent, sIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)
satIdent = MstgIdent Nothing Nothing "v" "sat" Nothing (Just 1)
jIdent = MstgIdent Nothing Nothing "v" "$j" Nothing (Just 2)
wildIdent = MstgIdent Nothing Nothing "v" "wild1" Nothing (Just 3)
sIdent = MstgIdent Nothing Nothing "v" "$w$cdiv_sat" Nothing (Just 5)
binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing
lit64 :: String -> MstgArg
lit64 raw = MLitArg (NumberLit "int64" raw)
i64 :: [String] -> [MstgRep]
i64 = map MstgRep
entry :: MstgExpr -> MstgBind
entry body = MstgBind (binder (top "entry") ["int64"])
  (MClosure "reentrant" "dont-care" [] [binder xIdent ["int64"]] body
    (Just (i64 ["int64"])) Nothing)
mkMod :: MstgExpr -> MstgModule
mkMod body = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entry body]] }
-- | @let sat = prim x 1 in subInt64# sat 1@: @sat@ is a word thunk
-- recomputed straight-line at its @lowerWArg@ use.
straightMod :: String -> [String] -> Int -> MstgModule
straightMod prim decl arity = mkMod $
  MLetNoEscape False [satBind] tail
  where
    satArgs = case arity of
      1 -> [MVarArg xIdent]
      _ -> [MVarArg xIdent, lit64 "1"]
    satBind = MstgBind (binder satIdent ["int64"])
      (MClosure "updatable" "current" [xIdent] []
        (MOp (MPrimOp prim) satArgs (i64 decl) Nothing)
        (Just (i64 ["int64"])) Nothing)
    tail = MOp (MPrimOp "subInt64#") [MVarArg satIdent, lit64 "1"]
      (i64 ["int64"]) Nothing
-- | @$j = case x of _ -> plusInt64# wild1 x; 0 -> 0@ as a nullary
-- jumped-to join, entered by a nullary application (@$w$cmod@).
joinMod :: MstgModule
joinMod = mkMod $ MLetNoEscape False [jBind] (MApp jIdent [])
  where
    jBody = MCase (MVar xIdent) (binder wildIdent ["int64"])
      (MPrimAlt (MstgRep "int64"))
      [ MstgAlt MDefaultAlt []
          (MOp (MPrimOp "plusInt64#") [MVarArg wildIdent, MVarArg xIdent]
            (i64 ["int64"]) Nothing)
      , MstgAlt (MLitAlt (NumberLit "int64" "0")) []
          (MLit (NumberLit "int64" "0")) ]
    jBind = MstgBind (binder jIdent ["int64"])
      (MClosure "jumped-to" "current" [xIdent] [] jBody
        (Just (i64 ["int64"])) Nothing)
-- | @case subInt64# x 1 of 0 -> 0; _ -> s@ (@$w$cdiv@ scrutinee).
scrutMod :: MstgModule
scrutMod = mkMod $
  MCase (MOp (MPrimOp "subInt64#") [MVarArg xIdent, lit64 "1"]
      (i64 ["int64"]) Nothing)
    (binder sIdent ["int64"]) (MPrimAlt (MstgRep "int64"))
    [ MstgAlt (MLitAlt (NumberLit "int64" "0")) []
        (MLit (NumberLit "int64" "0"))
    , MstgAlt MDefaultAlt [] (MVar sIdent) ]
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram modName classes)
classBytes :: ProductionProgram -> [Word8]
classBytes prog = concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = do
  hPutStrLn stderr ("FAIL: " ++ msg)
  exitFailure
expectOp :: String -> MstgModule -> [Word8] -> IO ()
expectOp label m opBytes = case run m of
  Right prog -> unless (opBytes `isInfixOf` classBytes prog)
    (failCheck (label ++ " emitted without opcode sequence " ++ show opBytes))
  Left why -> failCheck (label ++ " refused: " ++ why)
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label m needle = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (R/+) straight-word recomputation: ladd (61) inside lsub (65).
  expectOp "straight plusInt64#" (straightMod "plusInt64#" ["int64"] 2) [0x61]
  expectOp "straight subInt64#" (straightMod "plusInt64#" ["int64"] 2) [0x65]
  -- (+/R) nullary jumped-to join arm: plusInt64# (@$w$cmod@ shape).
  expectOp "join plusInt64#" joinMod [0x61]
  -- (+/R) subInt64# as word-case scrutinee (@$w$cdiv@ shape), via
  -- the single-word lane.
  expectOp "scrutinee subInt64#" scrutMod [0x65]
  -- (-) wrong reps / arity in the straight thunk refuse int64-loud.
  expectLeft "straight plusInt64# reps"
    (straightMod "plusInt64#" ["int"] 2) "non-int64 result"
  expectLeft "straight plusInt64# arity"
    (straightMod "plusInt64#" ["int64"] 1) "int64 primop arity"
  -- (-) out-of-family spelling stays fail-closed, never approximated.
  expectLeft "straight quotRemInt64#"
    (straightMod "quotRemInt64#" ["int64"] 2) "unsupported primop"
  putStrLn "JvmProductionLowerInt64innerCheck: ok"
